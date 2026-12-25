//! Per-unit native code generation, content-addressed object caching, and parallel assembly.
//!
//! Instead of compiling an entire lowered `SProgram` into one monolithic `.s`/`.o` file on every
//! build or Template Haskell splice, the program's globals are partitioned into deterministic
//! per-module chunks (split at content-defined boundaries for large modules). Each chunk is
//! compiled into an independent ELF `.o` file with linker-resolved cross-unit symbols (`hs_e_*`,
//! `hs_r_*`, `hs_w_*`, `hs_s_*`, `hs_n_*`, `hs_c_*`, `hs_c0_*`, `hs_p_*`) plus a compact `.meta`
//! sidecar recording its bodies, selector thunks, constructor/primitive names, and unfiltered SRT
//! sets. Unchanged chunks are reused directly from `~/.cache/hsc/native-obj/<compiler_id>/`, and
//! only the small per-program `glue.o` (and any uncached chunks, in parallel) are assembled.

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use crate::core::{Alt, Core, Lit, TopBind};
use crate::driver::md5_hex;

use super::codegen::{self, GlobalAnalyzeInput, ProgramGlobalInfo, StaticBodyKind, WorkerSummary};
use super::stg::{Atom, Lowering, LoweringEnv, SAlt, SBind, SClosure, SExpr, SGlobal, SLit, SProgram};

/// Bump whenever the `.meta` binary format or unit-object ABI changes.
const CACHE_FORMAT_VERSION: u32 = 9;
const META_MAGIC: &[u8; 8] = b"HSCM0009";

/// Bump whenever the Core-level fast unit summary (`f-*.bin`) format or hashing inputs change.
const FAST_CACHE_FORMAT_VERSION: u32 = 2;
const FAST_MAGIC: &[u8; 8] = b"HSCF0002";

/// Implicit RTS/primop constructors whose `(tag, total)` and unboxed layout affect codegen even
/// when not syntactically mentioned in a unit's body.
const IMPLICIT_CONS: [&str; 7] = [
    "GHC.Num.Integer.IS",
    "Builtin.()",
    "Builtin.(,)",
    "Builtin.[]",
    "Builtin.:",
    "GHC.Types.False",
    "GHC.Types.True",
];

/// Static constructor jump-table metadata emitted by a unit and materialized in `glue.s` `.rodata`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ConSwitchMeta {
    /// Symbol prefix `hs_sw_<tag>_<idx>` (defines `_min`, `_span`, `_jt` in `glue.s`).
    pub prefix: String,
    /// Exported symbol in the unit's `.text` for the default/fail branch.
    pub default_sym: String,
    /// `(con_name, target_sym)` pairs in alternative order.
    pub entries: Vec<(String, String)>,
}

/// Metadata sidecar saved alongside each cached unit `.o` file so `glue.s` can assemble
/// whole-program tables (`hsc_body_table`, `hsc_caf_*`, `hsc_selectors`, `hsc_con_names`,
/// `hsc_prim_names`) without re-running codegen on cache hits.
#[derive(Clone, Debug)]
pub(crate) struct UnitMeta {
    /// Deduplicated global names referenced by `bodies` and `rets` SRT index lists.
    pub global_names: Vec<String>,
    /// Emitted bodies in exact `.text` address order: `(sym, debug_name, srt_name_indices)`.
    pub bodies: Vec<(String, String, Vec<u32>)>,
    /// Candidate SRT return points whose unfiltered set is smaller than their body's:
    /// `(sym, body_idx, srt_name_indices)`.
    pub rets: Vec<(String, u32, Vec<u32>)>,
    /// Single-capture selector thunks: `(body_sym, con_name, field_word)`.
    pub selectors: Vec<(String, String, u32)>,
    /// Constructor names referenced by this unit (for `hsc_con_names` and `hs_c_*`).
    pub cons: Vec<String>,
    /// Nullary constructor names referenced by this unit (for `hs_c0_*` in `glue.s`).
    pub nullary_cons: Vec<String>,
    /// Primitive names referenced by this unit (for `hsc_prim_names` and `hs_p_*`).
    pub prims: Vec<String>,
    /// Constructor jump tables (`>= 8` alts) materialized in `glue.s` `.rodata`.
    pub con_switches: Vec<ConSwitchMeta>,
}

// ----- canonical symbol mangling -----------------------------------------------------------

#[inline]
pub(crate) fn entry_sym(name: &str) -> String {
    format!("hs_e_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn fast_sym(name: &str) -> String {
    format!("hs_r_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn worker_sym(name: &str) -> String {
    format!("hs_w_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn slot_sym(name: &str) -> String {
    format!("hs_s_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn lit_sym(name: &str) -> String {
    format!("hs_n_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn con_sym(name: &str) -> String {
    format!("hs_c_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn con0_sym(name: &str) -> String {
    format!("hs_c0_{}", md5_hex(name.as_bytes()))
}

#[inline]
pub(crate) fn prim_sym(name: &str) -> String {
    format!("hs_p_{}", md5_hex(name.as_bytes()))
}

// ----- binary encoding for UnitMeta --------------------------------------------------------

struct BufW(Vec<u8>);

impl BufW {
    fn u8(&mut self, v: u8) {
        self.0.push(v);
    }
    fn bool(&mut self, v: bool) {
        self.u8(v as u8);
    }
    fn u32(&mut self, v: u32) {
        self.0.extend_from_slice(&v.to_le_bytes());
    }
    fn u64(&mut self, v: u64) {
        self.0.extend_from_slice(&v.to_le_bytes());
    }
    fn i64(&mut self, v: i64) {
        self.0.extend_from_slice(&v.to_le_bytes());
    }
    fn str(&mut self, s: &str) {
        self.u32(s.len() as u32);
        self.0.extend_from_slice(s.as_bytes());
    }
    fn u32_slice(&mut self, xs: &[u32]) {
        self.u32(xs.len() as u32);
        for &x in xs {
            self.u32(x);
        }
    }
    fn u8_slice(&mut self, xs: &[u8]) {
        self.u32(xs.len() as u32);
        self.0.extend_from_slice(xs);
    }
    fn bool_slice(&mut self, xs: &[bool]) {
        self.u32(xs.len() as u32);
        for &b in xs {
            self.bool(b);
        }
    }
    fn slit(&mut self, l: &SLit) {
        match l {
            SLit::Int(v) => {
                self.u8(0);
                self.i64(*v);
            }
            SLit::Double(d) => {
                self.u8(1);
                self.u64(d.to_bits());
            }
            SLit::Char(c) => {
                self.u8(2);
                self.u32(*c as u32);
            }
            SLit::Integer(s) => {
                self.u8(3);
                self.str(s);
            }
            SLit::Str(s) => {
                self.u8(4);
                self.str(s);
            }
            SLit::Addr(s) => {
                self.u8(5);
                self.str(s);
            }
            SLit::Frac(s) => {
                self.u8(6);
                self.str(s);
            }
        }
    }
}

struct BufR<'a> {
    bytes: &'a [u8],
    pos: usize,
}

impl<'a> BufR<'a> {
    fn take(&mut self, n: usize) -> Option<&'a [u8]> {
        let s = self.bytes.get(self.pos..self.pos + n)?;
        self.pos += n;
        Some(s)
    }
    fn u8(&mut self) -> Option<u8> {
        Some(self.take(1)?[0])
    }
    fn bool(&mut self) -> Option<bool> {
        match self.u8()? {
            0 => Some(false),
            1 => Some(true),
            _ => None,
        }
    }
    fn u32(&mut self) -> Option<u32> {
        Some(u32::from_le_bytes(self.take(4)?.try_into().ok()?))
    }
    fn u64(&mut self) -> Option<u64> {
        Some(u64::from_le_bytes(self.take(8)?.try_into().ok()?))
    }
    fn i64(&mut self) -> Option<i64> {
        Some(i64::from_le_bytes(self.take(8)?.try_into().ok()?))
    }
    fn str(&mut self) -> Option<String> {
        let n = self.u32()? as usize;
        std::str::from_utf8(self.take(n)?).ok().map(str::to_owned)
    }
    fn u32_vec(&mut self) -> Option<Vec<u32>> {
        let n = self.u32()? as usize;
        let mut out = Vec::with_capacity(n.min(1 << 16));
        for _ in 0..n {
            out.push(self.u32()?);
        }
        Some(out)
    }
    fn u8_vec(&mut self) -> Option<Vec<u8>> {
        let n = self.u32()? as usize;
        Some(self.take(n)?.to_vec())
    }
    fn bool_vec(&mut self) -> Option<Vec<bool>> {
        let n = self.u32()? as usize;
        let mut out = Vec::with_capacity(n.min(1 << 16));
        for _ in 0..n {
            out.push(self.bool()?);
        }
        Some(out)
    }
    fn str_vec(&mut self) -> Option<Vec<String>> {
        let n = self.u32()? as usize;
        let mut out = Vec::with_capacity(n.min(1 << 16));
        for _ in 0..n {
            out.push(self.str()?);
        }
        Some(out)
    }
    fn slit(&mut self) -> Option<SLit> {
        match self.u8()? {
            0 => Some(SLit::Int(self.i64()?)),
            1 => Some(SLit::Double(f64::from_bits(self.u64()?))),
            2 => Some(SLit::Char(char::from_u32(self.u32()?)?)),
            3 => Some(SLit::Integer(self.str()?)),
            4 => Some(SLit::Str(self.str()?)),
            5 => Some(SLit::Addr(self.str()?)),
            6 => Some(SLit::Frac(self.str()?)),
            _ => None,
        }
    }
}

impl UnitMeta {
    pub(crate) fn encode(&self) -> Vec<u8> {
        let mut w = BufW(Vec::with_capacity(1024));
        w.0.extend_from_slice(META_MAGIC);
        w.u32(CACHE_FORMAT_VERSION);

        w.u32(self.global_names.len() as u32);
        for s in &self.global_names {
            w.str(s);
        }
        w.u32(self.bodies.len() as u32);
        for (sym, name, srt) in &self.bodies {
            w.str(sym);
            w.str(name);
            w.u32_slice(srt);
        }
        w.u32(self.rets.len() as u32);
        for (sym, body_idx, srt) in &self.rets {
            w.str(sym);
            w.u32(*body_idx);
            w.u32_slice(srt);
        }
        w.u32(self.selectors.len() as u32);
        for (sym, con, field_word) in &self.selectors {
            w.str(sym);
            w.str(con);
            w.u32(*field_word);
        }
        w.u32(self.cons.len() as u32);
        for s in &self.cons {
            w.str(s);
        }
        w.u32(self.nullary_cons.len() as u32);
        for s in &self.nullary_cons {
            w.str(s);
        }
        w.u32(self.prims.len() as u32);
        for s in &self.prims {
            w.str(s);
        }
        w.u32(self.con_switches.len() as u32);
        for sw in &self.con_switches {
            w.str(&sw.prefix);
            w.str(&sw.default_sym);
            w.u32(sw.entries.len() as u32);
            for (con, sym) in &sw.entries {
                w.str(con);
                w.str(sym);
            }
        }
        w.0
    }

    pub(crate) fn decode(bytes: &[u8]) -> Option<Self> {
        let rest = bytes.strip_prefix(META_MAGIC)?;
        let mut r = BufR { bytes: rest, pos: 0 };
        if r.u32()? != CACHE_FORMAT_VERSION {
            return None;
        }
        let n_gn = r.u32()? as usize;
        let mut global_names = Vec::with_capacity(n_gn.min(1 << 16));
        for _ in 0..n_gn {
            global_names.push(r.str()?);
        }
        let n_bodies = r.u32()? as usize;
        let mut bodies = Vec::with_capacity(n_bodies.min(1 << 16));
        for _ in 0..n_bodies {
            let sym = r.str()?;
            let name = r.str()?;
            let srt = r.u32_vec()?;
            bodies.push((sym, name, srt));
        }
        let n_rets = r.u32()? as usize;
        let mut rets = Vec::with_capacity(n_rets.min(1 << 16));
        for _ in 0..n_rets {
            let sym = r.str()?;
            let body_idx = r.u32()?;
            let srt = r.u32_vec()?;
            rets.push((sym, body_idx, srt));
        }
        let n_sel = r.u32()? as usize;
        let mut selectors = Vec::with_capacity(n_sel.min(1 << 16));
        for _ in 0..n_sel {
            let sym = r.str()?;
            let con = r.str()?;
            let fw = r.u32()?;
            selectors.push((sym, con, fw));
        }
        let n_cons = r.u32()? as usize;
        let mut cons = Vec::with_capacity(n_cons.min(1 << 16));
        for _ in 0..n_cons {
            cons.push(r.str()?);
        }
        let n_ncons = r.u32()? as usize;
        let mut nullary_cons = Vec::with_capacity(n_ncons.min(1 << 16));
        for _ in 0..n_ncons {
            nullary_cons.push(r.str()?);
        }
        let n_prims = r.u32()? as usize;
        let mut prims = Vec::with_capacity(n_prims.min(1 << 16));
        for _ in 0..n_prims {
            prims.push(r.str()?);
        }
        let n_sw = r.u32()? as usize;
        let mut con_switches = Vec::with_capacity(n_sw.min(1 << 16));
        for _ in 0..n_sw {
            let prefix = r.str()?;
            let default_sym = r.str()?;
            let n_entries = r.u32()? as usize;
            let mut entries = Vec::with_capacity(n_entries.min(1 << 16));
            for _ in 0..n_entries {
                let con = r.str()?;
                let sym = r.str()?;
                entries.push((con, sym));
            }
            con_switches.push(ConSwitchMeta { prefix, default_sym, entries });
        }
        if r.pos != rest.len() {
            return None;
        }
        Some(Self { global_names, bodies, rets, selectors, cons, nullary_cons, prims, con_switches })
    }
}

// ----- Core-level fast unit summary sidecar (`f-<core_key>.bin`) ---------------------------

#[derive(Clone, Debug)]
enum FastStaticBody {
    Dynamic,
    Con0(String),
    Lit(SLit),
    GlobalAlias(String),
}

#[derive(Clone, Debug)]
struct FastGlobalSummary {
    closure_arity: u32,
    has_captures: bool,
    uses_closure: bool,
    can_reg_ptr: bool,
    once_fn: u64,
    once_worker: u64,
    static_body: FastStaticBody,
    worker: Option<WorkerSummary>,
    /// Indices into `FastUnitSummary::ref_names` for SRT collectability graph construction.
    mention_ref_indices: Vec<u32>,
}

/// Core-level sidecar stored at `f-<core_key>.bin` so warm builds can skip STG lowering,
/// single-entry thunk analysis, and STG hashing for unchanged units while soundly validating
/// cross-unit `once` masks and external ABI dependencies.
#[derive(Clone, Debug)]
struct FastUnitSummary {
    obj_key: String,
    expected_once_hash: String,
    expected_ext_abi_hash: String,
    ref_names: Vec<String>,
    ref_cons: Vec<String>,
    called_workers: Vec<String>,
    globals: Vec<FastGlobalSummary>,
}

impl FastUnitSummary {
    fn encode(&self) -> Vec<u8> {
        let mut w = BufW(Vec::with_capacity(1024));
        w.0.extend_from_slice(FAST_MAGIC);
        w.u32(FAST_CACHE_FORMAT_VERSION);
        w.u32(CACHE_FORMAT_VERSION);

        w.str(&self.obj_key);
        w.str(&self.expected_once_hash);
        w.str(&self.expected_ext_abi_hash);

        w.u32(self.ref_names.len() as u32);
        for s in &self.ref_names {
            w.str(s);
        }
        w.u32(self.ref_cons.len() as u32);
        for s in &self.ref_cons {
            w.str(s);
        }
        w.u32(self.called_workers.len() as u32);
        for s in &self.called_workers {
            w.str(s);
        }

        w.u32(self.globals.len() as u32);
        for g in &self.globals {
            w.u32(g.closure_arity);
            w.bool(g.has_captures);
            w.bool(g.uses_closure);
            w.bool(g.can_reg_ptr);
            w.u64(g.once_fn);
            w.u64(g.once_worker);
            match &g.static_body {
                FastStaticBody::Dynamic => w.u8(0),
                FastStaticBody::Con0(c) => {
                    w.u8(1);
                    w.str(c);
                }
                FastStaticBody::Lit(l) => {
                    w.u8(2);
                    w.slit(l);
                }
                FastStaticBody::GlobalAlias(t) => {
                    w.u8(3);
                    w.str(t);
                }
            }
            match &g.worker {
                None => w.u8(0),
                Some(ws) => {
                    w.u8(1);
                    w.u8_slice(&ws.raw);
                    w.bool(ws.ret_raw);
                    match &ws.ret_tuple {
                        None => w.u8(0),
                        Some(rt) => {
                            w.u8(1);
                            w.bool_slice(rt);
                        }
                    }
                    match &ws.ret_sum {
                        None => w.u8(0),
                        Some(rs) => {
                            w.u8(1);
                            w.u32(rs.len() as u32);
                            for v in rs {
                                w.bool_slice(v);
                            }
                        }
                    }
                    w.bool(ws.uses_closure);
                    w.bool(ws.reg_ptrs);
                }
            }
            w.u32_slice(&g.mention_ref_indices);
        }
        w.0
    }

    fn decode(bytes: &[u8]) -> Option<Self> {
        let rest = bytes.strip_prefix(FAST_MAGIC)?;
        let mut r = BufR { bytes: rest, pos: 0 };
        if r.u32()? != FAST_CACHE_FORMAT_VERSION || r.u32()? != CACHE_FORMAT_VERSION {
            return None;
        }
        let obj_key = r.str()?;
        let expected_once_hash = r.str()?;
        let expected_ext_abi_hash = r.str()?;
        let ref_names = r.str_vec()?;
        let ref_cons = r.str_vec()?;
        let called_workers = r.str_vec()?;

        let n_globals = r.u32()? as usize;
        let mut globals = Vec::with_capacity(n_globals.min(1 << 16));
        for _ in 0..n_globals {
            let closure_arity = r.u32()?;
            let has_captures = r.bool()?;
            let uses_closure = r.bool()?;
            let can_reg_ptr = r.bool()?;
            let once_fn = r.u64()?;
            let once_worker = r.u64()?;
            let static_body = match r.u8()? {
                0 => FastStaticBody::Dynamic,
                1 => FastStaticBody::Con0(r.str()?),
                2 => FastStaticBody::Lit(r.slit()?),
                3 => FastStaticBody::GlobalAlias(r.str()?),
                _ => return None,
            };
            let worker = match r.u8()? {
                0 => None,
                1 => {
                    let raw = r.u8_vec()?;
                    let ret_raw = r.bool()?;
                    let ret_tuple = match r.u8()? {
                        0 => None,
                        1 => Some(r.bool_vec()?),
                        _ => return None,
                    };
                    let ret_sum = match r.u8()? {
                        0 => None,
                        1 => {
                            let n_v = r.u32()? as usize;
                            let mut vs = Vec::with_capacity(n_v.min(16));
                            for _ in 0..n_v {
                                vs.push(r.bool_vec()?);
                            }
                            Some(vs)
                        }
                        _ => return None,
                    };
                    let uses_closure = r.bool()?;
                    let reg_ptrs = r.bool()?;
                    Some(WorkerSummary { raw, ret_raw, ret_tuple, ret_sum, uses_closure, reg_ptrs })
                }
                _ => return None,
            };
            let mention_ref_indices = r.u32_vec()?;
            if mention_ref_indices.iter().any(|&ri| (ri as usize) >= ref_names.len()) {
                return None;
            }
            globals.push(FastGlobalSummary {
                closure_arity,
                has_captures,
                uses_closure,
                can_reg_ptr,
                once_fn,
                once_worker,
                static_body,
                worker,
                mention_ref_indices,
            });
        }
        if r.pos != rest.len() {
            return None;
        }
        Some(Self {
            obj_key,
            expected_once_hash,
            expected_ext_abi_hash,
            ref_names,
            ref_cons,
            called_workers,
            globals,
        })
    }
}

// ----- deterministic unit partitioning -----------------------------------------------------

/// Extracts the owning module name of a qualified global binding (e.g. `GHC.Internal.Base.map` ->
/// `GHC.Internal.Base`, `GHC.Internal.Base..+.` -> `GHC.Internal.Base`).
fn module_of(name: &str) -> &str {
    let bytes = name.as_bytes();
    let mut end = 0usize;
    let mut seg_start = 0usize;
    let mut i = 0usize;
    while i < bytes.len() {
        if bytes[i] == b'.' {
            let seg = &name[seg_start..i];
            let valid_mod = !seg.is_empty()
                && seg.as_bytes()[0].is_ascii_uppercase()
                && seg.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'\'');
            if valid_mod {
                end = i;
                seg_start = i + 1;
                i += 1;
                continue;
            }
            break;
        }
        i += 1;
    }
    if end == 0 { "_root" } else { &name[..end] }
}

/// Fast deterministic 32-bit hash of a global name for content-defined chunk boundaries.
fn name_boundary_hash(name: &str) -> u32 {
    let mut h: u32 = 2166136261;
    for b in name.as_bytes() {
        h ^= *b as u32;
        h = h.wrapping_mul(16777619);
    }
    h
}

/// Shared deterministic partitioning by global name, used by both `partition_units` (STG) and
/// `build_objects_from_core` (Core) so unit boundaries match identically.
fn partition_units_by_names<'a>(n: usize, name_of: impl Fn(usize) -> &'a str) -> Vec<Vec<u32>> {
    let mut by_mod: BTreeMap<&'a str, Vec<u32>> = BTreeMap::new();
    for gi in 0..n {
        by_mod.entry(module_of(name_of(gi))).or_default().push(gi as u32);
    }
    let mut units = Vec::with_capacity(by_mod.len() * 2);
    for (_, mut gis) in by_mod {
        gis.sort_by(|&a, &b| name_of(a as usize).cmp(name_of(b as usize)));
        let mut cur: Vec<u32> = Vec::new();
        for gi in gis {
            if !cur.is_empty() && (name_boundary_hash(name_of(gi as usize)) & 63 == 0) {
                units.push(std::mem::take(&mut cur));
            }
            cur.push(gi);
        }
        if !cur.is_empty() {
            units.push(cur);
        }
    }
    units
}

/// Partitions `prog.globals` into deterministic per-module units. Large modules are further split
/// at content-defined name boundaries (average ~64 globals/chunk) so reaching a few new bindings
/// in a large library module (e.g. `GHC.Internal.Base` between two TH splices) only invalidates
/// the affected chunk(s) rather than the entire module.
pub(crate) fn partition_units(prog: &SProgram) -> Vec<Vec<u32>> {
    partition_units_by_names(prog.globals.len(), |i| prog.globals[i].name.as_str())
}

// ----- canonical content-addressed hashing -------------------------------------------------

struct Md5Hasher {
    ctx: [u8; 88],
}

impl Md5Hasher {
    fn new() -> Self {
        let mut ctx = [0u8; 88];
        crate::interp::md5::init(&mut ctx);
        Self { ctx }
    }
    fn bytes(&mut self, b: &[u8]) {
        crate::interp::md5::update(&mut self.ctx, b);
    }
    fn u8(&mut self, v: u8) {
        self.bytes(&[v]);
    }
    fn bool(&mut self, v: bool) {
        self.u8(v as u8);
    }
    fn u32(&mut self, v: u32) {
        self.bytes(&v.to_le_bytes());
    }
    fn u64(&mut self, v: u64) {
        self.bytes(&v.to_le_bytes());
    }
    fn i64(&mut self, v: i64) {
        self.bytes(&v.to_le_bytes());
    }
    fn str(&mut self, s: &str) {
        self.u32(s.len() as u32);
        self.bytes(s.as_bytes());
    }
    fn finish(mut self) -> String {
        crate::interp::md5::finish(&mut self.ctx)
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect()
    }
}

fn hash_slit(h: &mut Md5Hasher, l: &SLit) {
    match l {
        SLit::Int(v) => {
            h.u8(0);
            h.i64(*v);
        }
        SLit::Double(d) => {
            h.u8(1);
            h.u64(d.to_bits());
        }
        SLit::Char(c) => {
            h.u8(2);
            h.u32(*c as u32);
        }
        SLit::Integer(s) => {
            h.u8(3);
            h.str(s);
        }
        SLit::Str(s) => {
            h.u8(4);
            h.str(s);
        }
        SLit::Addr(s) => {
            h.u8(5);
            h.str(s);
        }
        SLit::Frac(s) => {
            h.u8(6);
            h.str(s);
        }
    }
}

fn hash_lit(h: &mut Md5Hasher, l: &Lit) {
    match l {
        Lit::Int(v) => {
            h.u8(0);
            h.i64(*v);
        }
        Lit::Double(d) => {
            h.u8(1);
            h.u64(d.to_bits());
        }
        Lit::Char(c) => {
            h.u8(2);
            h.u32(*c as u32);
        }
        Lit::Integer(s) => {
            h.u8(3);
            h.str(s);
        }
        Lit::Str(s) => {
            h.u8(4);
            h.str(s);
        }
        Lit::Addr(s) => {
            h.u8(5);
            h.str(s);
        }
        Lit::Frac(s) => {
            h.u8(6);
            h.str(s);
        }
    }
}

fn hash_atom(
    h: &mut Md5Hasher,
    a: &Atom,
    global_names: &[String],
    refs_globals: &mut HashSet<u32>,
) {
    match a {
        Atom::Slot(s) => {
            h.u8(0);
            h.u32(*s);
        }
        Atom::Free(f) => {
            h.u8(1);
            h.u32(*f);
        }
        Atom::Global(g) => {
            h.u8(2);
            refs_globals.insert(*g);
            h.str(&global_names[*g as usize]);
        }
        Atom::Lit(l) => {
            h.u8(3);
            hash_slit(h, l);
        }
    }
}

fn hash_expr(
    h: &mut Md5Hasher,
    e: &SExpr,
    global_names: &[String],
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    match e {
        SExpr::Atom(a) => {
            h.u8(0);
            hash_atom(h, a, global_names, refs_globals);
        }
        SExpr::App(f, args) => {
            h.u8(1);
            hash_atom(h, f, global_names, refs_globals);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
        SExpr::CallWorker(g, args) => {
            h.u8(2);
            refs_globals.insert(*g);
            h.str(&global_names[*g as usize]);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
        SExpr::Con(name, args) => {
            h.u8(3);
            refs_cons.insert(name.clone());
            h.str(name);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
        SExpr::Prim(name, args) => {
            h.u8(4);
            h.str(name);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
        SExpr::Let(binds, body) => {
            h.u8(5);
            h.u32(binds.len() as u32);
            for (s, b) in binds {
                h.u32(*s);
                match b {
                    SBind::Closure(c) => {
                        h.u8(0);
                        hash_closure(h, c, global_names, refs_globals, refs_cons);
                    }
                    SBind::Con(name, args) => {
                        h.u8(1);
                        refs_cons.insert(name.clone());
                        h.str(name);
                        h.u32(args.len() as u32);
                        for a in args {
                            hash_atom(h, a, global_names, refs_globals);
                        }
                    }
                    SBind::BoxRaw(r) => {
                        h.u8(2);
                        h.u32(*r);
                    }
                }
            }
            hash_expr(h, body, global_names, refs_globals, refs_cons);
        }
        SExpr::Case(scrut, bslot, alts) => {
            h.u8(6);
            hash_expr(h, scrut, global_names, refs_globals, refs_cons);
            h.u32(*bslot);
            h.u32(alts.len() as u32);
            for alt in alts {
                match alt {
                    SAlt::Con(name, slots, body) => {
                        h.u8(0);
                        refs_cons.insert(name.clone());
                        h.str(name);
                        h.u32(slots.len() as u32);
                        for &s in slots {
                            h.u32(s);
                        }
                        hash_expr(h, body, global_names, refs_globals, refs_cons);
                    }
                    SAlt::Lit(lit, body) => {
                        h.u8(1);
                        hash_lit(h, lit);
                        hash_expr(h, body, global_names, refs_globals, refs_cons);
                    }
                    SAlt::Default(body) => {
                        h.u8(2);
                        hash_expr(h, body, global_names, refs_globals, refs_cons);
                    }
                    SAlt::SumTag(tag, slots, body) => {
                        h.u8(3);
                        h.u8(*tag);
                        h.u32(slots.len() as u32);
                        for &s in slots {
                            h.u32(s);
                        }
                        hash_expr(h, body, global_names, refs_globals, refs_cons);
                    }
                }
            }
        }
        SExpr::Closure(c) => {
            h.u8(7);
            hash_closure(h, c, global_names, refs_globals, refs_cons);
        }
        SExpr::Fail(msg) => {
            h.u8(8);
            h.str(msg);
        }
        SExpr::Join(id, params, rhs, body) => {
            h.u8(9);
            h.u32(*id);
            h.u32(params.len() as u32);
            for &p in params {
                h.u32(p);
            }
            hash_expr(h, rhs, global_names, refs_globals, refs_cons);
            hash_expr(h, body, global_names, refs_globals, refs_cons);
        }
        SExpr::Jump(id, args) => {
            h.u8(10);
            h.u32(*id);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
        SExpr::SumRet(tag, args) => {
            h.u8(11);
            h.u8(*tag);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, global_names, refs_globals);
            }
        }
    }
}

fn hash_closure(
    h: &mut Md5Hasher,
    c: &SClosure,
    global_names: &[String],
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    h.u32(c.arity);
    h.u32(c.captures.len() as u32);
    for a in &c.captures {
        hash_atom(h, a, global_names, refs_globals);
    }
    h.u32(c.raw_captures);
    h.u32(c.nslots);
    h.u32(c.nraw);
    h.u32(c.raw_args.len() as u32);
    for &(a, r) in &c.raw_args {
        h.u32(a);
        h.u32(r);
    }
    h.u32(c.raw_free.len() as u32);
    for &(f, r) in &c.raw_free {
        h.u32(f);
        h.u32(r);
    }
    h.bool(c.ret_raw);
    match &c.ret_tuple {
        None => h.u8(0),
        Some(raw) => {
            h.u8(1);
            h.u32(raw.len() as u32);
            for &r in raw {
                h.bool(r);
            }
        }
    }
    match &c.ret_sum {
        None => h.u8(0),
        Some(variants) => {
            h.u8(1);
            h.u32(variants.len() as u32);
            for raw in variants {
                h.u32(raw.len() as u32);
                for &r in raw {
                    h.bool(r);
                }
            }
        }
    }
    h.bool(c.uses_closure);
    h.bool(c.single_entry);
    h.u64(c.whnf_params);
    hash_expr(h, &c.body, global_names, refs_globals, refs_cons);
}

fn hash_global(
    h: &mut Md5Hasher,
    gl: &SGlobal,
    global_names: &[String],
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    h.str(&gl.name);
    hash_closure(h, &gl.closure, global_names, refs_globals, refs_cons);
    match &gl.worker {
        None => h.u8(0),
        Some((wc, raw)) => {
            h.u8(1);
            hash_closure(h, wc, global_names, refs_globals, refs_cons);
            h.u32(raw.len() as u32);
            for &r in raw {
                h.bool(r);
            }
        }
    }
}

/// Hashes all external ABI metadata (Part 2 of `unit_cache_key`) into `h`. Shared identically
/// between `unit_cache_key` and `FastUnitSummary::expected_ext_abi_hash` validation.
fn hash_ext_abi_into(
    h: &mut Md5Hasher,
    sorted_refs: &[u32],
    sorted_cons: &[String],
    info: &ProgramGlobalInfo,
    con_raw: &HashMap<String, u32>,
    con_tags: &HashMap<String, (u8, u32)>,
) {
    h.u32(sorted_refs.len() as u32);
    for &gi in sorted_refs {
        let i = gi as usize;
        h.str(&info.global_names[i]);
        let (arity, ref target_sym, uc, ref fast_sym) = info.known_globals[i];
        h.u32(arity);
        h.str(target_sym);
        h.bool(uc);
        match fast_sym {
            None => h.u8(0),
            Some(fs) => {
                h.u8(1);
                h.str(fs);
            }
        }
        match info.global_error_arity[i] {
            None => h.u8(0),
            Some(ea) => {
                h.u8(1);
                h.u64(ea as u64);
            }
        }
        match info.nullary_globals.get(&gi) {
            None => h.u8(0),
            Some(lbl) => {
                h.u8(1);
                h.str(lbl);
            }
        }
        match info.static_lit_globals.get(&gi) {
            None => h.u8(0),
            Some(lit) => {
                h.u8(1);
                hash_slit(h, lit);
            }
        }
        match &info.workers[i] {
            None => h.u8(0),
            Some(w) => {
                h.u8(1);
                h.str(&w.label);
                h.u32(w.raw.len() as u32);
                for &r in &w.raw {
                    h.u8(r);
                }
                h.bool(w.ret_raw);
                match &w.ret_tuple {
                    None => h.u8(0),
                    Some(raw) => {
                        h.u8(1);
                        h.u32(raw.len() as u32);
                        for &r in raw {
                            h.bool(r);
                        }
                    }
                }
                match &w.ret_sum {
                    None => h.u8(0),
                    Some(variants) => {
                        h.u8(1);
                        h.u32(variants.len() as u32);
                        for raw in variants {
                            h.u32(raw.len() as u32);
                            for &r in raw {
                                h.bool(r);
                            }
                        }
                    }
                }
                h.bool(w.uses_closure);
                h.bool(w.reg_ptrs);
            }
        }
    }

    h.u32(sorted_cons.len() as u32);
    for c in sorted_cons {
        h.str(c);
        h.u32(con_raw.get(c).copied().unwrap_or(0));
        let (tag, total) = con_tags.get(c).copied().unwrap_or_else(|| super::stg::default_con_tag(c));
        h.u8(tag);
        h.u32(total);
    }
}

fn compute_ext_abi_hash(
    sorted_refs: &[u32],
    sorted_cons: &[String],
    info: &ProgramGlobalInfo,
    con_raw: &HashMap<String, u32>,
    con_tags: &HashMap<String, (u8, u32)>,
) -> String {
    let mut h = Md5Hasher::new();
    hash_ext_abi_into(&mut h, sorted_refs, sorted_cons, info, con_raw, con_tags);
    h.finish()
}

fn compute_once_hash(
    sorted_refs: &[u32],
    global_names: &[String],
    global_arities: &[u32],
    once_fn: &[u64],
    once_worker: &[u64],
) -> String {
    let mut h = Md5Hasher::new();
    h.u32(sorted_refs.len() as u32);
    for &gi in sorted_refs {
        let i = gi as usize;
        h.str(&global_names[i]);
        h.u32(global_arities[i]);
        h.u64(once_fn[i]);
        h.u64(once_worker[i]);
    }
    h.finish()
}

fn unit_cache_key_inner<'a>(
    get_global: impl Fn(usize) -> &'a SGlobal,
    global_names: &[String],
    con_raw: &HashMap<String, u32>,
    con_tags: &HashMap<String, (u8, u32)>,
    info: &ProgramGlobalInfo,
    unit_globals: &[u32],
    debug: bool,
) -> (String, Vec<u32>, Vec<String>) {
    let mut h = Md5Hasher::new();
    h.u32(CACHE_FORMAT_VERSION);
    h.bool(debug);
    h.u32(unit_globals.len() as u32);

    let mut refs_globals: HashSet<u32> = HashSet::default();
    let mut refs_cons: HashSet<String> = HashSet::default();
    for &gi in unit_globals {
        refs_globals.insert(gi);
        hash_global(&mut h, get_global(gi as usize), global_names, &mut refs_globals, &mut refs_cons);
    }

    let mut sorted_refs: Vec<u32> = refs_globals.into_iter().collect();
    sorted_refs.sort_by(|&a, &b| global_names[a as usize].cmp(&global_names[b as usize]));

    for c in IMPLICIT_CONS {
        refs_cons.insert(c.to_string());
    }
    let mut sorted_cons: Vec<String> = refs_cons.into_iter().collect();
    sorted_cons.sort();

    hash_ext_abi_into(&mut h, &sorted_refs, &sorted_cons, info, con_raw, con_tags);
    (h.finish(), sorted_refs, sorted_cons)
}

/// Computes the canonical content hash of one unit: independent of global indices or unrelated
/// modules, while incorporating every cross-global signature and constructor layout that affects
/// generated machine code.
pub(crate) fn unit_cache_key(
    prog: &SProgram,
    info: &ProgramGlobalInfo,
    unit_globals: &[u32],
    debug: bool,
) -> String {
    unit_cache_key_inner(
        |i| &prog.globals[i],
        &info.global_names,
        &prog.con_raw,
        &prog.con_tags,
        info,
        unit_globals,
        debug,
    )
    .0
}

// ----- Core-level content hashing (`core_unit_key`) ----------------------------------------

fn hash_core_and_collect<'a>(
    h: &mut Md5Hasher,
    e: &'a Core,
    mentioned_vars: &mut HashSet<&'a str>,
    mentioned_cons: &mut HashSet<&'a str>,
) {
    match e {
        Core::Var(v) => {
            h.u8(0);
            h.str(v);
            mentioned_vars.insert(v.as_str());
        }
        Core::Lit(l) => {
            h.u8(1);
            hash_lit(h, l);
        }
        Core::App(f, a) => {
            h.u8(2);
            hash_core_and_collect(h, f, mentioned_vars, mentioned_cons);
            hash_core_and_collect(h, a, mentioned_vars, mentioned_cons);
        }
        Core::Lam(x, b) => {
            h.u8(3);
            h.str(x);
            hash_core_and_collect(h, b, mentioned_vars, mentioned_cons);
        }
        Core::Let(bs, body) => {
            h.u8(4);
            h.u32(bs.len() as u32);
            for (n, r) in bs {
                h.str(n);
                hash_core_and_collect(h, r, mentioned_vars, mentioned_cons);
            }
            hash_core_and_collect(h, body, mentioned_vars, mentioned_cons);
        }
        Core::Case(s, b, alts) => {
            h.u8(5);
            hash_core_and_collect(h, s, mentioned_vars, mentioned_cons);
            h.str(b);
            h.u32(alts.len() as u32);
            for alt in alts {
                match alt {
                    Alt::Con(c, vs, body) => {
                        h.u8(0);
                        h.str(c);
                        mentioned_cons.insert(c.as_str());
                        h.u32(vs.len() as u32);
                        for v in vs {
                            h.str(v);
                        }
                        hash_core_and_collect(h, body, mentioned_vars, mentioned_cons);
                    }
                    Alt::Lit(l, body) => {
                        h.u8(1);
                        hash_lit(h, l);
                        hash_core_and_collect(h, body, mentioned_vars, mentioned_cons);
                    }
                    Alt::Default(body) => {
                        h.u8(2);
                        hash_core_and_collect(h, body, mentioned_vars, mentioned_cons);
                    }
                }
            }
        }
        Core::Con(c, args) => {
            h.u8(6);
            h.str(c);
            mentioned_cons.insert(c.as_str());
            h.u32(args.len() as u32);
            for a in args {
                hash_core_and_collect(h, a, mentioned_vars, mentioned_cons);
            }
        }
        Core::Prim(p, args) => {
            h.u8(7);
            h.str(p);
            h.u32(args.len() as u32);
            for a in args {
                hash_core_and_collect(h, a, mentioned_vars, mentioned_cons);
            }
        }
        Core::Fail(msg) => {
            h.u8(8);
            h.str(msg);
            if let Some((fn_name, _)) = super::fail_exception_call(msg) {
                mentioned_vars.insert(fn_name);
            }
        }
    }
}

fn hash_core_only(h: &mut Md5Hasher, e: &Core) {
    match e {
        Core::Var(v) => {
            h.u8(0);
            h.str(v);
        }
        Core::Lit(l) => {
            h.u8(1);
            hash_lit(h, l);
        }
        Core::App(f, a) => {
            h.u8(2);
            hash_core_only(h, f);
            hash_core_only(h, a);
        }
        Core::Lam(x, b) => {
            h.u8(3);
            h.str(x);
            hash_core_only(h, b);
        }
        Core::Let(bs, body) => {
            h.u8(4);
            h.u32(bs.len() as u32);
            for (n, r) in bs {
                h.str(n);
                hash_core_only(h, r);
            }
            hash_core_only(h, body);
        }
        Core::Case(s, b, alts) => {
            h.u8(5);
            hash_core_only(h, s);
            h.str(b);
            h.u32(alts.len() as u32);
            for alt in alts {
                match alt {
                    Alt::Con(c, vs, body) => {
                        h.u8(0);
                        h.str(c);
                        h.u32(vs.len() as u32);
                        for v in vs {
                            h.str(v);
                        }
                        hash_core_only(h, body);
                    }
                    Alt::Lit(l, body) => {
                        h.u8(1);
                        hash_lit(h, l);
                        hash_core_only(h, body);
                    }
                    Alt::Default(body) => {
                        h.u8(2);
                        hash_core_only(h, body);
                    }
                }
            }
        }
        Core::Con(c, args) => {
            h.u8(6);
            h.str(c);
            h.u32(args.len() as u32);
            for a in args {
                hash_core_only(h, a);
            }
        }
        Core::Prim(p, args) => {
            h.u8(7);
            h.str(p);
            h.u32(args.len() as u32);
            for a in args {
                hash_core_only(h, a);
            }
        }
        Core::Fail(msg) => {
            h.u8(8);
            h.str(msg);
        }
    }
}

fn collect_core_refs<'a>(
    e: &'a Core,
    mentioned_vars: &mut HashSet<&'a str>,
    mentioned_cons: &mut HashSet<&'a str>,
    caf_work: &mut Vec<&'a str>,
) {
    match e {
        Core::Var(v) => {
            if mentioned_vars.insert(v.as_str()) {
                caf_work.push(v.as_str());
            }
        }
        Core::Lit(_) => {}
        Core::App(f, a) => {
            collect_core_refs(f, mentioned_vars, mentioned_cons, caf_work);
            collect_core_refs(a, mentioned_vars, mentioned_cons, caf_work);
        }
        Core::Lam(_, b) => collect_core_refs(b, mentioned_vars, mentioned_cons, caf_work),
        Core::Let(bs, body) => {
            for (_, r) in bs {
                collect_core_refs(r, mentioned_vars, mentioned_cons, caf_work);
            }
            collect_core_refs(body, mentioned_vars, mentioned_cons, caf_work);
        }
        Core::Case(s, _, alts) => {
            collect_core_refs(s, mentioned_vars, mentioned_cons, caf_work);
            for alt in alts {
                match alt {
                    Alt::Con(c, _, body) => {
                        mentioned_cons.insert(c.as_str());
                        collect_core_refs(body, mentioned_vars, mentioned_cons, caf_work);
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        collect_core_refs(body, mentioned_vars, mentioned_cons, caf_work);
                    }
                }
            }
        }
        Core::Con(c, args) => {
            mentioned_cons.insert(c.as_str());
            for a in args {
                collect_core_refs(a, mentioned_vars, mentioned_cons, caf_work);
            }
        }
        Core::Prim(_, args) => {
            for a in args {
                collect_core_refs(a, mentioned_vars, mentioned_cons, caf_work);
            }
        }
        Core::Fail(msg) => {
            if let Some((fn_name, _)) = super::fail_exception_call(msg) {
                if mentioned_vars.insert(fn_name) {
                    caf_work.push(fn_name);
                }
            }
        }
    }
}

/// Canonical content hash of one unit directly from Core + `LoweringEnv` (before STG lowering).
/// Incorporates every `LoweringEnv` entry, constructor layout, tag, and env flag that can affect
/// `Lowering::lower_bind` or `unit_cache_key`.
fn core_unit_key(
    binds: &[TopBind],
    env: &LoweringEnv,
    unit_globals: &[u32],
    debug: bool,
    no_con_join: bool,
    no_thunk_once: bool,
) -> String {
    let mut h = Md5Hasher::new();
    h.u32(FAST_CACHE_FORMAT_VERSION);
    h.u32(CACHE_FORMAT_VERSION);
    h.bool(debug);
    h.bool(no_con_join);
    h.bool(no_thunk_once);
    h.u32(unit_globals.len() as u32);

    let mut mentioned_vars: HashSet<&str> = HashSet::default();
    let mut mentioned_cons: HashSet<&str> = HashSet::default();

    for &gi in unit_globals {
        let b = &binds[gi as usize];
        h.str(&b.name);
        mentioned_vars.insert(b.name.as_str());
        hash_core_and_collect(&mut h, &b.body, &mut mentioned_vars, &mut mentioned_cons);
    }

    // Transitive `env.caf_cons` closure so any CAF constructor inlined during SumRet lowering
    // also contributes its referenced globals and constructors.
    if !env.caf_cons.is_empty() {
        let mut caf_work: Vec<&str> = mentioned_vars.iter().copied().collect();
        let mut caf_seen: HashSet<&str> = HashSet::default();
        while let Some(v) = caf_work.pop() {
            if !caf_seen.insert(v) {
                continue;
            }
            if let Some(cc) = env.caf_cons.get(v) {
                mentioned_cons.insert(cc.con.as_str());
                for a in &cc.args {
                    collect_core_refs(a, &mut mentioned_vars, &mut mentioned_cons, &mut caf_work);
                }
                if let Some((ic, iargs)) = &cc.inner_con {
                    mentioned_cons.insert(ic.as_str());
                    for a in iargs {
                        collect_core_refs(a, &mut mentioned_vars, &mut mentioned_cons, &mut caf_work);
                    }
                }
            }
        }
    }

    // Hash every mentioned variable that exists in `env.index` along with all `LoweringEnv`
    // entries that `lower_bind` can inspect for it. Presence/absence in `env.index` is captured
    // because absent vars are excluded from this sorted sequence.
    let mut global_vars: Vec<&str> = mentioned_vars
        .into_iter()
        .filter(|&v| env.index.contains_key(v))
        .collect();
    global_vars.sort_unstable();
    h.u32(global_vars.len() as u32);
    for v in global_vars {
        h.str(v);
        match env.workers.get(v) {
            None => h.u8(0),
            Some(ws) => {
                h.u8(1);
                h.u32(ws.len() as u32);
                for &b in ws {
                    h.bool(b);
                }
            }
        }
        match env.worker_strict.get(v) {
            None => h.u8(0),
            Some(ws) => {
                h.u8(1);
                h.u32(ws.len() as u32);
                for &b in ws {
                    h.bool(b);
                }
            }
        }
        match env.whnf_params_map.get(v) {
            None => h.u8(0),
            Some(ws) => {
                h.u8(1);
                h.u32(ws.len() as u32);
                for &b in ws {
                    h.bool(b);
                }
            }
        }
        match env.numeric.params.get(v) {
            None => h.u8(0),
            Some(ps) => {
                h.u8(1);
                h.u32(ps.len() as u32);
                h.bytes(ps);
            }
        }
        match env.raw_returns.get(v) {
            None => h.u8(0),
            Some(&k) => {
                h.u8(1);
                h.u8(k);
            }
        }
        match env.pair_returns.get(v) {
            None => h.u8(0),
            Some(tr) => {
                h.u8(1);
                h.str(&tr.con);
                mentioned_cons.insert(tr.con.as_str());
                h.u32(tr.raw.len() as u32);
                h.bytes(&tr.raw);
            }
        }
        match env.sum_returns.get(v) {
            None => h.u8(0),
            Some(sr) => {
                h.u8(1);
                h.u32(sr.variants.len() as u32);
                for sv in &sr.variants {
                    h.str(&sv.con);
                    mentioned_cons.insert(sv.con.as_str());
                    h.u32(sv.arity as u32);
                    match &sv.inner_con {
                        None => h.u8(0),
                        Some((ic, iar)) => {
                            h.u8(1);
                            h.str(ic);
                            mentioned_cons.insert(ic.as_str());
                            h.u32(*iar as u32);
                        }
                    }
                    h.u32(sv.raw.len() as u32);
                    h.bytes(&sv.raw);
                }
            }
        }
        match env.caf_cons.get(v) {
            None => h.u8(0),
            Some(cc) => {
                h.u8(1);
                h.str(&cc.con);
                h.u32(cc.args.len() as u32);
                for a in &cc.args {
                    hash_core_only(&mut h, a);
                }
                match &cc.inner_con {
                    None => h.u8(0),
                    Some((ic, iargs)) => {
                        h.u8(1);
                        h.str(ic);
                        h.u32(iargs.len() as u32);
                        for a in iargs {
                            hash_core_only(&mut h, a);
                        }
                    }
                }
            }
        }
    }

    for c in IMPLICIT_CONS {
        mentioned_cons.insert(c);
    }
    let mut sorted_cons: Vec<&str> = mentioned_cons.into_iter().collect();
    sorted_cons.sort_unstable();
    h.u32(sorted_cons.len() as u32);
    for c in sorted_cons {
        h.str(c);
        match env.unboxed_cons.get(c) {
            None => h.u8(0),
            Some(uc) => {
                h.u8(1);
                h.u32(uc.arity as u32);
                h.u32(uc.raw_count);
                h.u32(uc.field_kinds.len() as u32);
                h.bytes(&uc.field_kinds);
                h.u32(uc.phys_to_core.len() as u32);
                for &idx in &uc.phys_to_core {
                    h.u32(idx as u32);
                }
            }
        }
        let (tag, total) = env.con_tags.get(c).copied().unwrap_or_else(|| super::stg::default_con_tag(c));
        h.u8(tag);
        h.u32(total);
    }

    h.finish()
}

// ----- assembly + caching driver -----------------------------------------------------------

pub(crate) fn assemble_file(asm_path: &Path, obj_path: &Path) -> Result<(), String> {
    let asm_str = asm_path.display().to_string();
    let obj_str = obj_path.display().to_string();
    match std::process::Command::new("as").args(["-o", &obj_str, &asm_str]).status() {
        Ok(st) if st.success() => Ok(()),
        Ok(_) => Err(format!("as -o {obj_str} {asm_str} failed")),
        Err(_) => {
            let st = std::process::Command::new("gcc")
                .args(["-c", &asm_str, "-o", &obj_str])
                .status()
                .map_err(|e| format!("gcc: {e}"))?;
            if st.success() {
                Ok(())
            } else {
                Err(format!("gcc -c {asm_str} -o {obj_str} failed"))
            }
        }
    }
}

/// Installs a freshly assembled unit `(o_tmp, m_tmp)` into the shared native-obj cache
/// without ever overwriting an already-installed `o_final` (which another concurrent `hsc`
/// link may be referencing via its matching `UnitMeta`).
fn install_cached_unit(
    o_tmp: &Path,
    m_tmp: &Path,
    o_final: PathBuf,
    m_final: &Path,
    o_local_fallback: PathBuf,
    meta: UnitMeta,
) -> Result<(PathBuf, UnitMeta), String> {
    if std::fs::hard_link(o_tmp, &o_final).is_ok() {
        let _ = std::fs::remove_file(o_tmp);
        if std::fs::hard_link(m_tmp, m_final).is_ok() {
            let _ = std::fs::remove_file(m_tmp);
        } else if std::fs::rename(m_tmp, m_final).is_err() {
            let _ = std::fs::remove_file(m_tmp);
        }
        return Ok((o_final, meta));
    }
    let _ = std::fs::remove_file(m_tmp);
    if o_final.is_file() {
        if let Some(existing_meta) =
            std::fs::read(m_final).ok().and_then(|b| UnitMeta::decode(&b))
        {
            let _ = std::fs::remove_file(o_tmp);
            return Ok((o_final, existing_meta));
        }
    }
    if std::fs::rename(o_tmp, &o_local_fallback).is_ok() {
        Ok((o_local_fallback, meta))
    } else if o_tmp.is_file() {
        Ok((o_tmp.to_path_buf(), meta))
    } else {
        Err(format!("failed to install cached unit {}", o_final.display()))
    }
}

pub(crate) fn native_cache_dir() -> Option<PathBuf> {
    if std::env::var_os("HSC_NO_NATIVE_CACHE").is_some() {
        return None;
    }
    crate::cache::sub_dir("native-obj")
}

fn next_tmp_seq() -> u64 {
    static SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// Ensures the cached `runtime.o` (`RUNTIME_ASM` + `hsc_charlike` + `main`) exists and returns its path.
fn ensure_runtime_obj(cache_dir: Option<&Path>, build_dir: &Path, debug: bool) -> Result<PathBuf, String> {
    let asm_text = codegen::runtime_asm(debug);
    let key = md5_hex(asm_text.as_bytes());
    let name = if debug { format!("runtime-dbg-{key}.o") } else { format!("runtime-{key}.o") };
    if let Some(cd) = cache_dir {
        let cached = cd.join(&name);
        if cached.is_file() {
            return Ok(cached);
        }
        let pid = std::process::id();
        let seq = next_tmp_seq();
        let asm_tmp = build_dir.join(format!("runtime-{pid}-{seq}.s"));
        let obj_tmp = cd.join(format!("{name}.tmp.{pid}.{seq}"));
        std::fs::write(&asm_tmp, &asm_text).map_err(|e| e.to_string())?;
        assemble_file(&asm_tmp, &obj_tmp)?;
        if !debug {
            let _ = std::fs::remove_file(&asm_tmp);
        }
        // Atomic install into cache; if another process raced us, either file is identical.
        if std::fs::rename(&obj_tmp, &cached).is_err() {
            let _ = std::fs::remove_file(&obj_tmp);
            if !cached.is_file() {
                return Err(format!("failed to install cached runtime object {}", cached.display()));
            }
        }
        return Ok(cached);
    }
    let asm_path = build_dir.join("runtime.s");
    let obj_path = build_dir.join("runtime.o");
    std::fs::write(&asm_path, &asm_text).map_err(|e| e.to_string())?;
    assemble_file(&asm_path, &obj_path)?;
    Ok(obj_path)
}

/// Builds (or reuses from disk cache) all object files for `prog`, returning them in the exact
/// linker order required by `hsc_body_table` / `hsc_code_end`:
/// `[unit_0.o, unit_1.o, ..., unit_N.o, glue.o, runtime.o]`.
pub(crate) fn build_objects(
    prog: &SProgram,
    build_dir: &Path,
    debug: bool,
) -> Result<(Vec<PathBuf>, usize, usize), String> {
    let cache_dir = native_cache_dir();
    let (info, units, keys, mut obj_paths, mut metas, misses, hits) = {
        let _t = crate::driver::timing::scope("native: probe");
        let info = codegen::analyze_program_globals(prog);
        let units = partition_units(prog);

        // Compute canonical content hashes and probe disk cache in parallel across units so
        // warm builds never serialize hashing or `.meta` decoding on a single core.
        let cache_ref = cache_dir.as_deref();
        let probed: Vec<Vec<(String, Option<(PathBuf, UnitMeta)>)>> =
            crate::pool::par_map_chunks(&units, 8, 16, |_, chunk| {
                let mut out = Vec::with_capacity(chunk.len());
                for ug in chunk {
                    let key = unit_cache_key(prog, &info, ug, debug);
                    let mut hit = None;
                    if let Some(cd) = cache_ref {
                        let o_path = cd.join(format!("u-{key}.o"));
                        let m_path = cd.join(format!("u-{key}.meta"));
                        if o_path.is_file() {
                            if let Ok(m_bytes) = std::fs::read(&m_path) {
                                if let Some(meta) = UnitMeta::decode(&m_bytes) {
                                    hit = Some((o_path, meta));
                                }
                            }
                        }
                    }
                    out.push((key, hit));
                }
                out
            });

        let mut keys: Vec<String> = Vec::with_capacity(units.len());
        let mut obj_paths: Vec<Option<PathBuf>> = Vec::with_capacity(units.len());
        let mut metas: Vec<Option<UnitMeta>> = Vec::with_capacity(units.len());
        let mut misses: Vec<usize> = Vec::new();
        let mut hits = 0usize;

        for (idx, (key, hit)) in probed.into_iter().flatten().enumerate() {
            keys.push(key);
            if let Some((o_path, meta)) = hit {
                obj_paths.push(Some(o_path));
                metas.push(Some(meta));
                hits += 1;
            } else {
                obj_paths.push(None);
                metas.push(None);
                misses.push(idx);
            }
        }
        (info, units, keys, obj_paths, metas, misses, hits)
    };

    let miss_count = misses.len();

    // Build cache misses + runtime.o in parallel using scoped threads.
    let runtime_obj = {
        let _t = crate::driver::timing::scope("native: units");
        let runtime_obj = ensure_runtime_obj(cache_dir.as_deref(), build_dir, debug)?;

        if !misses.is_empty() {
            let nthreads = crate::pool::num_threads(misses.len(), 2);
            let next = std::sync::atomic::AtomicUsize::new(0);
            let results: std::sync::Mutex<Vec<Result<(usize, PathBuf, UnitMeta), String>>> =
                std::sync::Mutex::new(Vec::with_capacity(misses.len()));
            let pid = std::process::id();
            let seq = next_tmp_seq();
            let cache_ref = cache_dir.as_deref();

            crate::pool::scope_run(nthreads, |_| loop {
                let pos = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let Some(&idx) = misses.get(pos) else { break };
                let key = &keys[idx];
                let tag = &key[..16];
                let res = (|| -> Result<(usize, PathBuf, UnitMeta), String> {
                    let (asm_text, meta) =
                        codegen::gen_unit(prog, &info, &units[idx], tag, debug);
                    let asm_path = build_dir.join(format!("u-{idx}-{tag}.s"));
                    std::fs::write(&asm_path, &asm_text).map_err(|e| e.to_string())?;
                    drop(asm_text);
                    let (final_obj, meta) = if let Some(cd) = cache_ref {
                        let o_final = cd.join(format!("u-{key}.o"));
                        let m_final = cd.join(format!("u-{key}.meta"));
                        let o_tmp = cd.join(format!("u-{key}.o.tmp.{pid}.{seq}.{idx}"));
                        let m_tmp = cd.join(format!("u-{key}.meta.tmp.{pid}.{seq}.{idx}"));
                        assemble_file(&asm_path, &o_tmp)?;
                        if !debug {
                            let _ = std::fs::remove_file(&asm_path);
                        }
                        let encoded = meta.encode();
                        std::fs::write(&m_tmp, &encoded).map_err(|e| e.to_string())?;
                        let o_local = build_dir.join(format!("u-{idx}-{tag}.o"));
                        install_cached_unit(&o_tmp, &m_tmp, o_final, &m_final, o_local, meta)?
                    } else {
                        let o_local = build_dir.join(format!("u-{idx}-{tag}.o"));
                        assemble_file(&asm_path, &o_local)?;
                        if !debug {
                            let _ = std::fs::remove_file(&asm_path);
                        }
                        (o_local, meta)
                    };
                    Ok((idx, final_obj, meta))
                })();
                results.lock().unwrap().push(res);
            });

            for r in results.into_inner().unwrap() {
                let (idx, path, meta) = r?;
                obj_paths[idx] = Some(path);
                metas[idx] = Some(meta);
            }
        }
        runtime_obj
    };

    // Collect ordered unit metadata and emit per-program `glue.o`.
    let glue_o = {
        let _t = crate::driver::timing::scope("native: glue");
        let ordered_metas: Vec<UnitMeta> = metas.into_iter().map(|m| m.expect("unit meta")).collect();
        let arities: Vec<u32> = prog.globals.iter().map(|g| g.closure.arity).collect();
        let view = super::glue_elf::GlueProgramView::from_program(prog, &info, &arities);
        super::glue_elf::write_glue_obj(&view, &info, &ordered_metas, build_dir, debug)?
    };

    let mut all_objs: Vec<PathBuf> = obj_paths.into_iter().map(|p| p.expect("unit obj")).collect();
    all_objs.push(glue_o);
    all_objs.push(runtime_obj);

    if std::env::var_os("HSC_DEBUG_CACHE").is_some()
        || std::env::var_os("HSC_TIME").is_some()
        || std::env::var_os("HSC_TIME_SPLICES").is_some()
    {
        eprintln!("native-cache: {} units ({hits} hits, {miss_count} misses)", units.len());
    }

    Ok((all_objs, hits, miss_count))
}

fn global_analyze_input_from_sglobal(gl: &SGlobal) -> GlobalAnalyzeInput {
    let has_captures = !gl.closure.captures.is_empty();
    let static_body = if gl.closure.arity == 0 && !has_captures {
        match &gl.closure.body {
            SExpr::Con(name, args) if args.is_empty() => StaticBodyKind::Con0(name.clone()),
            SExpr::Atom(Atom::Lit(l)) if codegen::static_literal_global_label(&gl.name, l).is_some() => {
                StaticBodyKind::Lit(l.clone())
            }
            SExpr::Atom(Atom::Global(target)) => StaticBodyKind::GlobalAlias(*target),
            _ => StaticBodyKind::Dynamic,
        }
    } else {
        StaticBodyKind::Dynamic
    };
    let worker = gl.worker.as_ref().map(|(wc, raw)| WorkerSummary {
        raw: codegen::worker_arg_kinds(wc, raw),
        ret_raw: wc.ret_raw,
        ret_tuple: wc.ret_tuple.clone(),
        ret_sum: wc.ret_sum.clone(),
        uses_closure: wc.uses_closure,
        reg_ptrs: codegen::can_reg_ptr(wc),
    });
    GlobalAnalyzeInput {
        name: gl.name.clone(),
        closure_arity: gl.closure.arity,
        has_captures,
        uses_closure: gl.closure.uses_closure,
        can_reg_ptr: codegen::can_reg_ptr(&gl.closure),
        static_body,
        worker,
        mentions: super::srt::global_mentions(gl),
    }
}

#[allow(clippy::too_many_arguments)]
fn summarize_unit(
    lowered: &[Option<SGlobal>],
    global_names: &[String],
    global_arities: &[u32],
    once_fn: &[u64],
    once_worker: &[u64],
    info: &ProgramGlobalInfo,
    env: &LoweringEnv,
    unit_globals: &[u32],
    obj_key: String,
    sorted_ref_gis: &[u32],
    sorted_cons: Vec<String>,
) -> FastUnitSummary {
    let ref_names: Vec<String> = sorted_ref_gis.iter().map(|&gi| global_names[gi as usize].clone()).collect();
    let ref_pos: HashMap<u32, u32> = sorted_ref_gis
        .iter()
        .enumerate()
        .map(|(pos, &gi)| (gi, pos as u32))
        .collect();

    let expected_once_hash =
        compute_once_hash(sorted_ref_gis, global_names, global_arities, once_fn, once_worker);
    let expected_ext_abi_hash =
        compute_ext_abi_hash(sorted_ref_gis, &sorted_cons, info, &env.con_raw, &env.con_tags);

    let mut cw_set: HashSet<u32> = HashSet::default();
    let mut globals = Vec::with_capacity(unit_globals.len());
    for &gi in unit_globals {
        let i = gi as usize;
        let gl = lowered[i].as_ref().expect("miss unit global must be lowered");
        codegen::collect_called_workers_one(gl, &mut cw_set);
        let has_captures = !gl.closure.captures.is_empty();
        let static_body = if gl.closure.arity == 0 && !has_captures {
            match &gl.closure.body {
                SExpr::Con(name, args) if args.is_empty() => FastStaticBody::Con0(name.clone()),
                SExpr::Atom(Atom::Lit(l))
                    if codegen::static_literal_global_label(&gl.name, l).is_some() =>
                {
                    FastStaticBody::Lit(l.clone())
                }
                SExpr::Atom(Atom::Global(target)) => {
                    FastStaticBody::GlobalAlias(global_names[*target as usize].clone())
                }
                _ => FastStaticBody::Dynamic,
            }
        } else {
            FastStaticBody::Dynamic
        };
        let worker = gl.worker.as_ref().map(|(wc, raw)| WorkerSummary {
            raw: codegen::worker_arg_kinds(wc, raw),
            ret_raw: wc.ret_raw,
            ret_tuple: wc.ret_tuple.clone(),
            ret_sum: wc.ret_sum.clone(),
            uses_closure: wc.uses_closure,
            reg_ptrs: codegen::can_reg_ptr(wc),
        });
        let mention_ref_indices: Vec<u32> = super::srt::global_mentions(gl)
            .into_iter()
            .map(|m| *ref_pos.get(&m).expect("SRT mention must appear in unit ref_names"))
            .collect();
        globals.push(FastGlobalSummary {
            closure_arity: gl.closure.arity,
            has_captures,
            uses_closure: gl.closure.uses_closure,
            can_reg_ptr: codegen::can_reg_ptr(&gl.closure),
            once_fn: once_fn[i],
            once_worker: once_worker[i],
            static_body,
            worker,
            mention_ref_indices,
        });
    }

    let mut called_workers: Vec<String> =
        cw_set.into_iter().map(|g| global_names[g as usize].clone()).collect();
    called_workers.sort();

    FastUnitSummary {
        obj_key,
        expected_once_hash,
        expected_ext_abi_hash,
        ref_names,
        ref_cons: sorted_cons,
        called_workers,
        globals,
    }
}

/// Core-level fast-path object builder: probes `f-<core_key>.bin` sidecar summaries directly
/// from Core + `LoweringEnv` so warm links skip STG lowering, single-entry thunk analysis, and
/// STG hashing for unchanged units while soundly validating cross-unit `once` masks and external
/// ABI dependencies via fixpoint demotion.
pub(crate) fn build_objects_from_core(
    binds: &[TopBind],
    env: &LoweringEnv,
    build_dir: &Path,
    debug: bool,
) -> Result<(Vec<PathBuf>, usize, usize), String> {
    let cache_dir = native_cache_dir()
        .expect("build_objects_from_core requires native_cache_dir().is_some()");
    build_objects_from_core_in(binds, env, &cache_dir, build_dir, debug)
}

pub(crate) fn build_objects_from_core_in(
    binds: &[TopBind],
    env: &LoweringEnv,
    cache_dir: &Path,
    build_dir: &Path,
    debug: bool,
) -> Result<(Vec<PathBuf>, usize, usize), String> {
    let no_con_join = std::env::var_os("HSC_NO_CON_JOIN").is_some();
    let no_thunk_once = std::env::var_os("HSC_NO_THUNK_ONCE").is_some();
    let prog_log = std::env::var_os("HSC_PROGRESS").is_some();
    let n = binds.len();
    let global_names: Vec<String> = binds.iter().map(|b| b.name.clone()).collect();

    let (
        units,
        unit_core_keys,
        unit_hits,
        mut lowered,
        info,
        global_arities,
        closure_arities,
        once_fn,
        once_worker,
        all_miss_gis,
        fast_hits,
    ) = {
        let _t = crate::driver::timing::scope("native: probe");
        let units = partition_units_by_names(n, |i| binds[i].name.as_str());

        let probed: Vec<Vec<(String, Option<(FastUnitSummary, PathBuf, UnitMeta)>)>> =
            crate::pool::par_map_chunks(&units, 8, 16, |_, chunk| {
                let mut out = Vec::with_capacity(chunk.len());
                for ug in chunk {
                    let core_key = core_unit_key(binds, env, ug, debug, no_con_join, no_thunk_once);
                    let mut hit = None;
                    let f_path = cache_dir.join(format!("f-{core_key}.bin"));
                    if let Ok(f_bytes) = std::fs::read(&f_path) {
                        if let Some(summary) = FastUnitSummary::decode(&f_bytes) {
                            if summary.globals.len() == ug.len() {
                                let o_path = cache_dir.join(format!("u-{}.o", summary.obj_key));
                                let m_path = cache_dir.join(format!("u-{}.meta", summary.obj_key));
                                if o_path.is_file() {
                                    if let Ok(m_bytes) = std::fs::read(&m_path) {
                                        if let Some(meta) = UnitMeta::decode(&m_bytes) {
                                            hit = Some((summary, o_path, meta));
                                        }
                                    }
                                }
                            }
                        }
                    }
                    out.push((core_key, hit));
                }
                out
            });

        let mut unit_core_keys: Vec<String> = Vec::with_capacity(units.len());
        let mut unit_hits: Vec<Option<(FastUnitSummary, PathBuf, UnitMeta)>> =
            Vec::with_capacity(units.len());
        for (ck, hit) in probed.into_iter().flatten() {
            unit_core_keys.push(ck);
            unit_hits.push(hit);
        }

        let mut lowered: Vec<Option<SGlobal>> = (0..n).map(|_| None).collect();
        let mut once_fn: Vec<u64> = vec![0; n];
        let mut once_worker: Vec<u64> = vec![0; n];
        let mut demotion_rounds = 0usize;

        let (info, global_arities, closure_arities, all_miss_gis) = loop {
            let mut newly_miss_gis: Vec<u32> = Vec::new();
            for (ui, ug) in units.iter().enumerate() {
                if unit_hits[ui].is_none() {
                    for &gi in ug {
                        if lowered[gi as usize].is_none() {
                            newly_miss_gis.push(gi);
                        }
                    }
                }
            }
            if !newly_miss_gis.is_empty() {
                let built: Vec<(u32, SGlobal)> =
                    if newly_miss_gis.len() >= 32 && crate::pool::max_threads() > 1 {
                        crate::pool::par_map_chunks(&newly_miss_gis, 16, 32, |_, chunk| {
                            chunk
                                .iter()
                                .map(|&gi| (gi, Lowering::lower_bind(&binds[gi as usize], env)))
                                .collect::<Vec<_>>()
                        })
                        .into_iter()
                        .flatten()
                        .collect()
                    } else {
                        newly_miss_gis
                            .iter()
                            .map(|&gi| (gi, Lowering::lower_bind(&binds[gi as usize], env)))
                            .collect()
                    };
                for (gi, gl) in built {
                    lowered[gi as usize] = Some(gl);
                }
            }

            let mut all_miss_gis: Vec<u32> = Vec::new();
            let mut closure_arities: Vec<u32> = vec![0; n];
            let mut global_arities: Vec<u32> = vec![0; n];
            let mut used_workers: HashSet<u32> = HashSet::default();
            let mut inputs_opt: Vec<Option<GlobalAnalyzeInput>> = (0..n).map(|_| None).collect();

            for (ui, ug) in units.iter().enumerate() {
                if let Some((summary, _, _)) = &unit_hits[ui] {
                    let ref_gis: Vec<Option<u32>> =
                        summary.ref_names.iter().map(|rn| env.index.get(rn).copied()).collect();
                    for cw in &summary.called_workers {
                        if let Some(&g) = env.index.get(cw) {
                            used_workers.insert(g);
                        }
                    }
                    for (&gi, gs) in ug.iter().zip(&summary.globals) {
                        let i = gi as usize;
                        closure_arities[i] = gs.closure_arity;
                        global_arities[i] = if gs.has_captures { 0 } else { gs.closure_arity };
                        once_fn[i] = if no_thunk_once { 0 } else { gs.once_fn };
                        once_worker[i] = if no_thunk_once { 0 } else { gs.once_worker };
                        let static_body = match &gs.static_body {
                            FastStaticBody::Dynamic => StaticBodyKind::Dynamic,
                            FastStaticBody::Con0(c) => StaticBodyKind::Con0(c.clone()),
                            FastStaticBody::Lit(l) => StaticBodyKind::Lit(l.clone()),
                            FastStaticBody::GlobalAlias(t) => env
                                .index
                                .get(t)
                                .copied()
                                .map_or(StaticBodyKind::Dynamic, StaticBodyKind::GlobalAlias),
                        };
                        let mentions: Vec<u32> = gs
                            .mention_ref_indices
                            .iter()
                            .filter_map(|&ri| ref_gis[ri as usize])
                            .collect();
                        inputs_opt[i] = Some(GlobalAnalyzeInput {
                            name: global_names[i].clone(),
                            closure_arity: gs.closure_arity,
                            has_captures: gs.has_captures,
                            uses_closure: gs.uses_closure,
                            can_reg_ptr: gs.can_reg_ptr,
                            static_body,
                            worker: gs.worker.clone(),
                            mentions,
                        });
                    }
                } else {
                    for &gi in ug {
                        let i = gi as usize;
                        let gl = lowered[i].as_ref().expect("miss unit must be lowered");
                        all_miss_gis.push(gi);
                        closure_arities[i] = gl.closure.arity;
                        global_arities[i] =
                            if gl.closure.captures.is_empty() { gl.closure.arity } else { 0 };
                        codegen::collect_called_workers_one(gl, &mut used_workers);
                        inputs_opt[i] = Some(global_analyze_input_from_sglobal(gl));
                    }
                }
            }

            if !no_thunk_once && !all_miss_gis.is_empty() {
                super::stg::solve_single_entry_partial(
                    &mut lowered,
                    &global_arities,
                    &mut once_fn,
                    &mut once_worker,
                    &all_miss_gis,
                );
            }

            let inputs: Vec<GlobalAnalyzeInput> =
                inputs_opt.into_iter().map(|x| x.expect("every global summarized")).collect();
            let info = codegen::analyze_program_globals_from_parts(
                &inputs,
                &env.index,
                &env.con_tags,
                &used_workers,
            );

            // Validate every remaining Hit unit's `expected_once_hash` and `expected_ext_abi_hash`
            // in parallel; demote any unit whose cross-unit assumptions changed.
            let hit_indices: Vec<usize> = unit_hits
                .iter()
                .enumerate()
                .filter_map(|(ui, h)| h.is_some().then_some(ui))
                .collect();
            let demoted: Vec<usize> = if hit_indices.len() >= 16 && crate::pool::max_threads() > 1 {
                crate::pool::par_map_chunks(&hit_indices, 8, 16, |_, chunk| {
                    let mut bad = Vec::new();
                    for &ui in chunk {
                        let (summary, _, _) = unit_hits[ui].as_ref().unwrap();
                        let valid = summary
                            .ref_names
                            .iter()
                            .map(|rn| env.index.get(rn).copied())
                            .collect::<Option<Vec<u32>>>()
                            .is_some_and(|ref_gis| {
                                compute_once_hash(
                                    &ref_gis,
                                    &global_names,
                                    &global_arities,
                                    &once_fn,
                                    &once_worker,
                                ) == summary.expected_once_hash
                                    && compute_ext_abi_hash(
                                        &ref_gis,
                                        &summary.ref_cons,
                                        &info,
                                        &env.con_raw,
                                        &env.con_tags,
                                    ) == summary.expected_ext_abi_hash
                            });
                        if !valid {
                            bad.push(ui);
                        }
                    }
                    bad
                })
                .into_iter()
                .flatten()
                .collect()
            } else {
                let mut bad = Vec::new();
                for &ui in &hit_indices {
                    let (summary, _, _) = unit_hits[ui].as_ref().unwrap();
                    let valid = summary
                        .ref_names
                        .iter()
                        .map(|rn| env.index.get(rn).copied())
                        .collect::<Option<Vec<u32>>>()
                        .is_some_and(|ref_gis| {
                            compute_once_hash(
                                &ref_gis,
                                &global_names,
                                &global_arities,
                                &once_fn,
                                &once_worker,
                            ) == summary.expected_once_hash
                                && compute_ext_abi_hash(
                                    &ref_gis,
                                    &summary.ref_cons,
                                    &info,
                                    &env.con_raw,
                                    &env.con_tags,
                                ) == summary.expected_ext_abi_hash
                        });
                    if !valid {
                        bad.push(ui);
                    }
                }
                bad
            };

            if demoted.is_empty() {
                break (info, global_arities, closure_arities, all_miss_gis);
            }
            for ui in demoted {
                unit_hits[ui] = None;
            }
            demotion_rounds += 1;
        };

        let fast_hits = unit_hits.iter().filter(|h| h.is_some()).count();
        if prog_log {
            eprintln!(
                "  fast-cache: {} units ({fast_hits} fast-hits, {} misses, {demotion_rounds} demotions)",
                units.len(),
                units.len() - fast_hits
            );
        }

        (
            units,
            unit_core_keys,
            unit_hits,
            lowered,
            info,
            global_arities,
            closure_arities,
            once_fn,
            once_worker,
            all_miss_gis,
            fast_hits,
        )
    };

    let mut obj_paths: Vec<Option<PathBuf>> = Vec::with_capacity(units.len());
    let mut metas: Vec<Option<UnitMeta>> = Vec::with_capacity(units.len());
    let mut miss_units: Vec<usize> = Vec::new();
    for (ui, hit) in unit_hits.into_iter().enumerate() {
        if let Some((_, o_path, meta)) = hit {
            obj_paths.push(Some(o_path));
            metas.push(Some(meta));
        } else {
            obj_paths.push(None);
            metas.push(None);
            miss_units.push(ui);
        }
    }

    let secondary_hits = std::sync::atomic::AtomicUsize::new(0);
    let assembled_misses = std::sync::atomic::AtomicUsize::new(0);

    let runtime_obj = {
        let _t = crate::driver::timing::scope("native: units");
        let runtime_obj = ensure_runtime_obj(Some(cache_dir), build_dir, debug)?;

        if !miss_units.is_empty() {
            if !no_thunk_once && !all_miss_gis.is_empty() {
                super::stg::apply_single_entry_marks(
                    &mut lowered,
                    &global_arities,
                    &once_fn,
                    &once_worker,
                    &all_miss_gis,
                );
            }

            let nthreads = crate::pool::num_threads(miss_units.len(), 2);
            let next = std::sync::atomic::AtomicUsize::new(0);
            let results: std::sync::Mutex<Vec<Result<(usize, PathBuf, UnitMeta), String>>> =
                std::sync::Mutex::new(Vec::with_capacity(miss_units.len()));
            let pid = std::process::id();
            let seq = next_tmp_seq();

            crate::pool::scope_run(nthreads, |_| loop {
                let pos = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let Some(&idx) = miss_units.get(pos) else { break };
                let res = (|| -> Result<(usize, PathBuf, UnitMeta), String> {
                    let (obj_key, sorted_ref_gis, sorted_cons) = unit_cache_key_inner(
                        |i| lowered[i].as_ref().expect("miss global lowered"),
                        &global_names,
                        &env.con_raw,
                        &env.con_tags,
                        &info,
                        &units[idx],
                        debug,
                    );
                    let o_final = cache_dir.join(format!("u-{obj_key}.o"));
                    let m_final = cache_dir.join(format!("u-{obj_key}.meta"));

                    let cached_meta = o_final
                        .is_file()
                        .then(|| std::fs::read(&m_final).ok().and_then(|b| UnitMeta::decode(&b)))
                        .flatten();
                    let (final_obj, meta) = if let Some(meta) = cached_meta {
                        secondary_hits.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        (o_final, meta)
                    } else {
                        assembled_misses.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        let tag = &obj_key[..16];
                        let (asm_text, meta) = codegen::gen_unit_from_slice(
                            &lowered,
                            &env.con_raw,
                            &env.con_tags,
                            &info,
                            &units[idx],
                            tag,
                            debug,
                        );
                        let asm_path = build_dir.join(format!("u-{idx}-{tag}.s"));
                        std::fs::write(&asm_path, &asm_text).map_err(|e| e.to_string())?;
                        drop(asm_text);
                        let o_tmp = cache_dir.join(format!("u-{obj_key}.o.tmp.{pid}.{seq}.{idx}"));
                        let m_tmp = cache_dir.join(format!("u-{obj_key}.meta.tmp.{pid}.{seq}.{idx}"));
                        assemble_file(&asm_path, &o_tmp)?;
                        if !debug {
                            let _ = std::fs::remove_file(&asm_path);
                        }
                        std::fs::write(&m_tmp, meta.encode()).map_err(|e| e.to_string())?;
                        let o_local = build_dir.join(format!("u-{idx}-{tag}.o"));
                        install_cached_unit(&o_tmp, &m_tmp, o_final, &m_final, o_local, meta)?
                    };

                    // Install Core-level fast summary sidecar `f-<core_key>.bin` atomically.
                    let summary = summarize_unit(
                        &lowered,
                        &global_names,
                        &global_arities,
                        &once_fn,
                        &once_worker,
                        &info,
                        env,
                        &units[idx],
                        obj_key,
                        &sorted_ref_gis,
                        sorted_cons,
                    );
                    let core_key = &unit_core_keys[idx];
                    let f_final = cache_dir.join(format!("f-{core_key}.bin"));
                    let f_tmp = cache_dir.join(format!("f-{core_key}.bin.tmp.{pid}.{seq}.{idx}"));
                    if std::fs::write(&f_tmp, summary.encode()).is_ok()
                        && std::fs::rename(&f_tmp, &f_final).is_err()
                    {
                        let _ = std::fs::remove_file(&f_tmp);
                    }

                    Ok((idx, final_obj, meta))
                })();
                results.lock().unwrap().push(res);
            });

            for r in results.into_inner().unwrap() {
                let (idx, path, meta) = r?;
                obj_paths[idx] = Some(path);
                metas[idx] = Some(meta);
            }
        }
        runtime_obj
    };

    let glue_o = {
        let _t = crate::driver::timing::scope("native: glue");
        let ordered_metas: Vec<UnitMeta> = metas.into_iter().map(|m| m.expect("unit meta")).collect();
        let view = super::glue_elf::GlueProgramView {
            global_names: &info.global_names,
            global_arities: &closure_arities,
            index: &env.index,
            con_tags: &env.con_tags,
            con_groups: &env.con_groups,
        };
        super::glue_elf::write_glue_obj(&view, &info, &ordered_metas, build_dir, debug)?
    };

    let mut all_objs: Vec<PathBuf> = obj_paths.into_iter().map(|p| p.expect("unit obj")).collect();
    all_objs.push(glue_o);
    all_objs.push(runtime_obj);

    let hits = fast_hits + secondary_hits.load(std::sync::atomic::Ordering::Relaxed);
    let miss_count = assembled_misses.load(std::sync::atomic::Ordering::Relaxed);

    if std::env::var_os("HSC_DEBUG_CACHE").is_some()
        || std::env::var_os("HSC_TIME").is_some()
        || std::env::var_os("HSC_TIME_SPLICES").is_some()
    {
        eprintln!("native-cache: {} units ({hits} hits, {miss_count} misses)", units.len());
    }

    Ok((all_objs, hits, miss_count))
}

#[cfg(test)]
mod tests {
    use crate::fx::FxHashMap as HashMap;

    use super::*;

    fn mk_closure(arity: u32, body: SExpr) -> SClosure {
        SClosure {
            arity,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: arity + 1,
            nraw: 0,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            ret_raw: false,
            ret_tuple: None,
            ret_sum: None,
            uses_closure: false,
            single_entry: false,
            whnf_params: 0,
            body,
        }
    }

    fn mk_prog(globals: Vec<SGlobal>, con_raw: HashMap<String, u32>) -> SProgram {
        let index = globals
            .iter()
            .enumerate()
            .map(|(i, g)| (g.name.clone(), i as u32))
            .collect();
        SProgram { globals, index, con_raw, con_tags: HashMap::default(), con_groups: Vec::new() }
    }

    #[test]
    fn unit_meta_encode_decode_roundtrip_and_rejects_corrupt() {
        let meta = UnitMeta {
            global_names: vec!["GHC.Internal.Base.map".into(), "Main.caf".into()],
            bodies: vec![
                ("hs_e_aaa".into(), "GHC.Internal.Base.map".into(), vec![0, 1]),
                ("hs_u_aaa_1".into(), "GHC.Internal.Base.map/go".into(), vec![1]),
            ],
            rets: vec![("hs_k_aaa_2".into(), 0, vec![0])],
            selectors: vec![("hs_u_aaa_3".into(), "Builtin.(,)".into(), 1)],
            cons: vec!["Builtin.(,)".into(), "Main.Box".into()],
            nullary_cons: vec!["Builtin.[]".into()],
            prims: vec!["+#".into(), "error#".into()],
            con_switches: vec![ConSwitchMeta {
                prefix: "hs_sw_aaa_0".into(),
                default_sym: "hs_sw_aaa_0_d".into(),
                entries: vec![("Main.C0".into(), "hs_sw_aaa_0_a0".into())],
            }],
        };
        let bytes = meta.encode();
        let decoded = UnitMeta::decode(&bytes).expect("valid meta decodes");
        assert_eq!(decoded.global_names, meta.global_names);
        assert_eq!(decoded.bodies, meta.bodies);
        assert_eq!(decoded.rets, meta.rets);
        assert_eq!(decoded.selectors, meta.selectors);
        assert_eq!(decoded.cons, meta.cons);
        assert_eq!(decoded.nullary_cons, meta.nullary_cons);
        assert_eq!(decoded.prims, meta.prims);
        assert_eq!(decoded.con_switches, meta.con_switches);

        // Reject truncated, wrong magic, wrong version, and trailing garbage.
        assert!(UnitMeta::decode(&bytes[..bytes.len() - 1]).is_none());
        let mut bad_magic = bytes.clone();
        bad_magic[0] = b'X';
        assert!(UnitMeta::decode(&bad_magic).is_none());
        let mut bad_ver = bytes.clone();
        bad_ver[8] = 99;
        assert!(UnitMeta::decode(&bad_ver).is_none());
        let mut trailing = bytes.clone();
        trailing.push(0);
        assert!(UnitMeta::decode(&trailing).is_none());
    }

    #[test]
    fn module_of_extracts_qualified_prefixes() {
        assert_eq!(module_of("GHC.Internal.Base.map"), "GHC.Internal.Base");
        assert_eq!(module_of("GHC.Internal.Base..+."), "GHC.Internal.Base");
        assert_eq!(module_of("Main.main"), "Main");
        assert_eq!(module_of("hsc$main"), "_root");
        assert_eq!(module_of("bare"), "_root");
    }

    #[test]
    fn partition_units_is_deterministic_and_isolates_modules() {
        let mk_base = || {
            let lit0 = SExpr::Atom(Atom::Lit(SLit::Int(0)));
            vec![
                SGlobal { name: "ModB.z".into(), closure: mk_closure(0, lit0.clone()), worker: None },
                SGlobal { name: "ModA.b".into(), closure: mk_closure(0, lit0.clone()), worker: None },
                SGlobal { name: "hsc$main".into(), closure: mk_closure(0, lit0.clone()), worker: None },
                SGlobal { name: "ModA.a".into(), closure: mk_closure(0, lit0), worker: None },
            ]
        };
        let base_prog = mk_prog(mk_base(), HashMap::default());
        let units1: Vec<Vec<String>> = partition_units(&base_prog)
            .into_iter()
            .map(|u| u.into_iter().map(|gi| base_prog.globals[gi as usize].name.clone()).collect())
            .collect();

        let mut ext_globals = mk_base();
        ext_globals.push(SGlobal {
            name: "ModC.extra".into(),
            closure: mk_closure(0, SExpr::Atom(Atom::Lit(SLit::Int(0)))),
            worker: None,
        });
        let ext_prog = mk_prog(ext_globals, HashMap::default());
        let units2: Vec<Vec<String>> = partition_units(&ext_prog)
            .into_iter()
            .map(|u| u.into_iter().map(|gi| ext_prog.globals[gi as usize].name.clone()).collect())
            .collect();

        for u in &units1 {
            assert!(units2.contains(u), "adding unrelated ModC altered unit {u:?}");
        }
        assert!(units2.contains(&vec!["ModC.extra".to_string()]));
    }

    #[test]
    fn unit_cache_key_is_index_independent_and_tracks_external_abi() {
        let make_pair = |g_arity: u32, box_raw: u32| {
            mk_prog(
                vec![
                    SGlobal {
                        name: "ModA.f".into(),
                        closure: mk_closure(
                            1,
                            SExpr::Con("Main.Box".into(), vec![Atom::Global(1), Atom::Slot(1)]),
                        ),
                        worker: None,
                    },
                    SGlobal {
                        name: "ModB.g".into(),
                        closure: mk_closure(g_arity, SExpr::Atom(Atom::Slot(1))),
                        worker: None,
                    },
                ],
                [("Main.Box".into(), box_raw)].into_iter().collect(),
            )
        };

        let p1 = make_pair(1, 0);
        let info1 = codegen::analyze_program_globals(&p1);
        let k1 = unit_cache_key(&p1, &info1, &[0], false);

        // Same ModA.f and ModB.g, shifted to different global indices with an unrelated global.
        let p2 = mk_prog(
            vec![
                SGlobal {
                    name: "Unrelated.u".into(),
                    closure: mk_closure(0, SExpr::Atom(Atom::Lit(SLit::Int(42)))),
                    worker: None,
                },
                SGlobal {
                    name: "ModB.g".into(),
                    closure: mk_closure(1, SExpr::Atom(Atom::Slot(1))),
                    worker: None,
                },
                SGlobal {
                    name: "ModA.f".into(),
                    closure: mk_closure(
                        1,
                        SExpr::Con("Main.Box".into(), vec![Atom::Global(1), Atom::Slot(1)]),
                    ),
                    worker: None,
                },
            ],
            [("Main.Box".into(), 0)].into_iter().collect(),
        );
        let info2 = codegen::analyze_program_globals(&p2);
        let k2 = unit_cache_key(&p2, &info2, &[2], false);
        assert_eq!(k1, k2, "reindexing globals or adding unrelated globals must preserve cache key");

        // Changing debug flag invalidates the key.
        assert_ne!(k1, unit_cache_key(&p1, &info1, &[0], true));

        // Changing referenced global ModB.g's arity invalidates ModA.f's key.
        let p3 = make_pair(2, 0);
        let info3 = codegen::analyze_program_globals(&p3);
        assert_ne!(k1, unit_cache_key(&p3, &info3, &[0], false));

        // Changing referenced constructor's unboxed field count invalidates ModA.f's key.
        let p4 = make_pair(1, 1);
        let info4 = codegen::analyze_program_globals(&p4);
        assert_ne!(k1, unit_cache_key(&p4, &info4, &[0], false));
    }

    #[test]
    fn gen_unit_and_gen_glue_emit_expected_cross_unit_symbols() {
        let prog = mk_prog(
            vec![
                SGlobal {
                    name: "ModA.id".into(),
                    closure: mk_closure(1, SExpr::Atom(Atom::Slot(1))),
                    worker: None,
                },
                SGlobal {
                    name: "Main.main".into(),
                    closure: mk_closure(
                        0,
                        SExpr::App(Atom::Global(0), vec![Atom::Lit(SLit::Int(7))]),
                    ),
                    worker: None,
                },
            ],
            HashMap::default(),
        );
        let info = codegen::analyze_program_globals(&prog);
        let units = partition_units(&prog);
        let mut metas = Vec::new();
        let mut asms = Vec::new();
        for (i, u) in units.iter().enumerate() {
            let (asm, meta) = codegen::gen_unit(&prog, &info, u, &format!("t{i:015x}"), false);
            asms.push(asm);
            metas.push(meta);
        }
        let all_unit_asm = asms.join("\n");
        assert!(all_unit_asm.contains(&entry_sym("ModA.id")));
        assert!(all_unit_asm.contains(&entry_sym("Main.main")));

        let glue = codegen::gen_glue(&prog, &info, &metas);
        for sym in ["hsc_table:", "hsc_globals:", "hsc_global_slots:", "hsc_body_table:", "hsc_code_end:"] {
            assert!(glue.contains(sym), "glue assembly missing {sym}");
        }
        assert!(glue.contains(&slot_sym("ModA.id")));
        assert!(glue.contains(&slot_sym("Main.main")));
    }

    #[test]
    fn fast_unit_summary_encode_decode_roundtrip_and_rejects_corrupt() {
        let summary = FastUnitSummary {
            obj_key: "0123456789abcdef0123456789abcdef".into(),
            expected_once_hash: "fedcba9876543210fedcba9876543210".into(),
            expected_ext_abi_hash: "11112222333344445555666677778888".into(),
            ref_names: vec!["ModA.f".into(), "ModB.g".into()],
            ref_cons: vec!["Builtin.[]".into(), "Main.Box".into()],
            called_workers: vec!["ModB.g".into()],
            globals: vec![
                FastGlobalSummary {
                    closure_arity: 2,
                    has_captures: false,
                    uses_closure: false,
                    can_reg_ptr: true,
                    once_fn: 0b10,
                    once_worker: 0b01,
                    static_body: FastStaticBody::Dynamic,
                    worker: Some(WorkerSummary {
                        raw: vec![0, 1],
                        ret_raw: true,
                        ret_tuple: Some(vec![false, true]),
                        ret_sum: Some(vec![vec![], vec![true]]),
                        uses_closure: false,
                        reg_ptrs: true,
                    }),
                    mention_ref_indices: vec![0, 1],
                },
                FastGlobalSummary {
                    closure_arity: 0,
                    has_captures: false,
                    uses_closure: false,
                    can_reg_ptr: false,
                    once_fn: 0,
                    once_worker: 0,
                    static_body: FastStaticBody::Con0("Builtin.[]".into()),
                    worker: None,
                    mention_ref_indices: vec![],
                },
                FastGlobalSummary {
                    closure_arity: 0,
                    has_captures: false,
                    uses_closure: false,
                    can_reg_ptr: false,
                    once_fn: 0,
                    once_worker: 0,
                    static_body: FastStaticBody::Lit(SLit::Int(42)),
                    worker: None,
                    mention_ref_indices: vec![],
                },
                FastGlobalSummary {
                    closure_arity: 0,
                    has_captures: false,
                    uses_closure: false,
                    can_reg_ptr: false,
                    once_fn: 0,
                    once_worker: 0,
                    static_body: FastStaticBody::GlobalAlias("ModB.g".into()),
                    worker: None,
                    mention_ref_indices: vec![1],
                },
            ],
        };
        let bytes = summary.encode();
        let decoded = FastUnitSummary::decode(&bytes).expect("valid summary decodes");
        assert_eq!(decoded.obj_key, summary.obj_key);
        assert_eq!(decoded.expected_once_hash, summary.expected_once_hash);
        assert_eq!(decoded.expected_ext_abi_hash, summary.expected_ext_abi_hash);
        assert_eq!(decoded.ref_names, summary.ref_names);
        assert_eq!(decoded.ref_cons, summary.ref_cons);
        assert_eq!(decoded.called_workers, summary.called_workers);
        assert_eq!(decoded.globals.len(), summary.globals.len());
        assert_eq!(decoded.globals[0].once_fn, 0b10);
        assert_eq!(decoded.globals[0].once_worker, 0b01);
        assert_eq!(decoded.globals[0].mention_ref_indices, vec![0, 1]);

        assert!(FastUnitSummary::decode(&bytes[..bytes.len() - 1]).is_none());
        let mut bad_magic = bytes.clone();
        bad_magic[0] = b'Z';
        assert!(FastUnitSummary::decode(&bad_magic).is_none());
        let mut trailing = bytes.clone();
        trailing.push(0);
        assert!(FastUnitSummary::decode(&trailing).is_none());

        // Reject out-of-bounds mention_ref_indices.
        let mut bad_ref = summary;
        bad_ref.globals[0].mention_ref_indices = vec![99];
        assert!(FastUnitSummary::decode(&bad_ref.encode()).is_none());
    }

    #[test]
    fn build_objects_from_core_matches_full_lowering_and_demotes_on_abi_change() {
        use crate::native::stg::NumericParams;

        let make_binds = |g_body: Core| -> Vec<TopBind> {
            // ModA.useG allocates a boxed local thunk `t = ModA.id x` and passes it to `ModB.g`,
            // so `ModA` depends on both `ModB.g`'s calling convention and `once_fn[ModB.g]`.
            let use_g = Core::Lam(
                "x".into(),
                Box::new(Core::Let(
                    vec![(
                        "t".into(),
                        Core::App(
                            Box::new(Core::Var("ModA.id".into())),
                            Box::new(Core::Var("x".into())),
                        ),
                    )],
                    Box::new(Core::App(
                        Box::new(Core::Var("ModB.g".into())),
                        Box::new(Core::Var("t".into())),
                    )),
                )),
            );
            vec![
                TopBind {
                    name: "ModA.id".into(),
                    body: Core::Lam("z".into(), Box::new(Core::Var("z".into()))),
                },
                TopBind { name: "ModA.useG".into(), body: use_g },
                TopBind { name: "ModA.nil".into(), body: Core::Con("Builtin.[]".into(), vec![]) },
                TopBind { name: "ModB.g".into(), body: g_body },
                TopBind {
                    name: "Main.main".into(),
                    body: Core::App(
                        Box::new(Core::Var("ModA.useG".into())),
                        Box::new(Core::Con("Builtin.[]".into(), vec![])),
                    ),
                },
            ]
        };

        let expected_unit_keys = |binds: &[TopBind], numeric: &NumericParams, debug: bool| -> Vec<String> {
            let prog = Lowering::program(binds, numeric);
            let info = codegen::analyze_program_globals(&prog);
            partition_units(&prog)
                .iter()
                .map(|u| unit_cache_key(&prog, &info, u, debug))
                .collect()
        };

        let pid = std::process::id();
        let seq = next_tmp_seq();
        let root = std::env::temp_dir().join(format!("hsc-fastcache-test-{pid}-{seq}"));
        let cache_dir = root.join("cache");
        let build1 = root.join("b1");
        let build2 = root.join("b2");
        let build3 = root.join("b3");
        let build4 = root.join("b4");
        for d in [&cache_dir, &build1, &build2, &build3, &build4] {
            std::fs::create_dir_all(d).unwrap();
        }

        let numeric = NumericParams::default();

        // Version 1: ModB.g = \y -> case y of a -> a (arity 1, y entered ONCE: once_fn = 1).
        let g_v1 = Core::Lam(
            "y".into(),
            Box::new(Core::Case(
                Box::new(Core::Var("y".into())),
                "a".into(),
                vec![Alt::Default(Core::Var("a".into()))],
            )),
        );
        let binds1 = make_binds(g_v1);
        let env1 = Lowering::prepare_env(&binds1, &numeric);
        let (objs1, hits1, misses1) =
            build_objects_from_core_in(&binds1, &env1, &cache_dir, &build1, false).unwrap();
        assert_eq!(hits1, 0);
        assert_eq!(misses1, 3); // Main, ModA, ModB

        // Verify emitted unit object keys match full Lowering::program + unit_cache_key identically.
        let exp1 = expected_unit_keys(&binds1, &numeric, false);
        let got1: Vec<String> = objs1[..3]
            .iter()
            .map(|p| {
                p.file_name()
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .strip_prefix("u-")
                    .unwrap()
                    .strip_suffix(".o")
                    .unwrap()
                    .to_string()
            })
            .collect();
        assert_eq!(got1, exp1, "cold fast-path unit keys must match full lowering");

        // Warm rebuild on identical program: 3/3 hits, 0 misses, identical unit objects.
        let (objs2, hits2, misses2) =
            build_objects_from_core_in(&binds1, &env1, &cache_dir, &build2, false).unwrap();
        assert_eq!(hits2, 3);
        assert_eq!(misses2, 0);
        assert_eq!(objs2[..3], objs1[..3]);

        // Version 2: ModB.g stores `y` in a pair `(y, y)` so `y` escapes / is used twice
        // (`once_fn[ModB.g]` flips from 1 to 0!). `ModA`'s Core didn't change, so `ModA` initially
        // hits `f-<core_key>.bin`, MUST be demoted by `expected_once_hash`, re-lowered with
        // `t.single_entry = false`, and produce the exact same unit key as fresh `Lowering::program`!
        let g_v2 = Core::Lam(
            "y".into(),
            Box::new(Core::Con(
                "Builtin.(,)".into(),
                vec![Core::Var("y".into()), Core::Var("y".into())],
            )),
        );
        let binds2 = make_binds(g_v2);
        let env2 = Lowering::prepare_env(&binds2, &numeric);
        let (objs3, hits3, misses3) =
            build_objects_from_core_in(&binds2, &env2, &cache_dir, &build3, false).unwrap();
        // Main stays a hit (ModA.useG's ABI/once did not change), while ModB (edited) and ModA
        // (demoted due to ModB.g once_fn flip) are rebuilt.
        assert_eq!(hits3, 1);
        assert_eq!(misses3, 2);
        let exp2 = expected_unit_keys(&binds2, &numeric, false);
        let got3: Vec<String> = objs3[..3]
            .iter()
            .map(|p| {
                p.file_name()
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .strip_prefix("u-")
                    .unwrap()
                    .strip_suffix(".o")
                    .unwrap()
                    .to_string()
            })
            .collect();
        assert_eq!(got3, exp2, "demoted unit keys must match fresh full lowering");
        assert_ne!(got3[1], got1[1], "ModA must get a new obj_key when ModB.g flips once_fn");

        // Warm rebuild of Version 2 with debug=true must miss cleanly (never reuse non-debug `.o`).
        let (_, hits4, misses4) =
            build_objects_from_core_in(&binds2, &env2, &cache_dir, &build4, true).unwrap();
        assert_eq!(hits4, 0);
        assert_eq!(misses4, 3);

        let _ = std::fs::remove_dir_all(&root);
    }
}
