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

use crate::fx::FxHashSet as HashSet;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use crate::core::Lit;
use crate::driver::md5_hex;

use super::codegen::{self, ProgramGlobalInfo};
use super::stg::{Atom, SAlt, SBind, SClosure, SExpr, SGlobal, SLit, SProgram};

/// Bump whenever the `.meta` binary format or unit-object ABI changes.
const CACHE_FORMAT_VERSION: u32 = 9;
const META_MAGIC: &[u8; 8] = b"HSCM0009";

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
    fn u32(&mut self, v: u32) {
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
    fn u32(&mut self) -> Option<u32> {
        Some(u32::from_le_bytes(self.take(4)?.try_into().ok()?))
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

/// Partitions `prog.globals` into deterministic per-module units. Large modules are further split
/// at content-defined name boundaries (average ~64 globals/chunk) so reaching a few new bindings
/// in a large library module (e.g. `GHC.Internal.Base` between two TH splices) only invalidates
/// the affected chunk(s) rather than the entire module.
pub(crate) fn partition_units(prog: &SProgram) -> Vec<Vec<u32>> {
    let mut by_mod: BTreeMap<&str, Vec<u32>> = BTreeMap::new();
    for (gi, gl) in prog.globals.iter().enumerate() {
        by_mod.entry(module_of(&gl.name)).or_default().push(gi as u32);
    }
    let mut units = Vec::with_capacity(by_mod.len() * 2);
    for (_, mut gis) in by_mod {
        gis.sort_by(|&a, &b| prog.globals[a as usize].name.cmp(&prog.globals[b as usize].name));
        let mut cur: Vec<u32> = Vec::new();
        for gi in gis {
            if !cur.is_empty() && (name_boundary_hash(&prog.globals[gi as usize].name) & 63 == 0) {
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
    prog: &SProgram,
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
            h.str(&prog.globals[*g as usize].name);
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
    prog: &SProgram,
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    match e {
        SExpr::Atom(a) => {
            h.u8(0);
            hash_atom(h, a, prog, refs_globals);
        }
        SExpr::App(f, args) => {
            h.u8(1);
            hash_atom(h, f, prog, refs_globals);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
            }
        }
        SExpr::CallWorker(g, args) => {
            h.u8(2);
            refs_globals.insert(*g);
            h.str(&prog.globals[*g as usize].name);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
            }
        }
        SExpr::Con(name, args) => {
            h.u8(3);
            refs_cons.insert(name.clone());
            h.str(name);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
            }
        }
        SExpr::Prim(name, args) => {
            h.u8(4);
            h.str(name);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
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
                        hash_closure(h, c, prog, refs_globals, refs_cons);
                    }
                    SBind::Con(name, args) => {
                        h.u8(1);
                        refs_cons.insert(name.clone());
                        h.str(name);
                        h.u32(args.len() as u32);
                        for a in args {
                            hash_atom(h, a, prog, refs_globals);
                        }
                    }
                    SBind::BoxRaw(r) => {
                        h.u8(2);
                        h.u32(*r);
                    }
                }
            }
            hash_expr(h, body, prog, refs_globals, refs_cons);
        }
        SExpr::Case(scrut, bslot, alts) => {
            h.u8(6);
            hash_expr(h, scrut, prog, refs_globals, refs_cons);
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
                        hash_expr(h, body, prog, refs_globals, refs_cons);
                    }
                    SAlt::Lit(lit, body) => {
                        h.u8(1);
                        hash_lit(h, lit);
                        hash_expr(h, body, prog, refs_globals, refs_cons);
                    }
                    SAlt::Default(body) => {
                        h.u8(2);
                        hash_expr(h, body, prog, refs_globals, refs_cons);
                    }
                    SAlt::SumTag(tag, slots, body) => {
                        h.u8(3);
                        h.u8(*tag);
                        h.u32(slots.len() as u32);
                        for &s in slots {
                            h.u32(s);
                        }
                        hash_expr(h, body, prog, refs_globals, refs_cons);
                    }
                }
            }
        }
        SExpr::Closure(c) => {
            h.u8(7);
            hash_closure(h, c, prog, refs_globals, refs_cons);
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
            hash_expr(h, rhs, prog, refs_globals, refs_cons);
            hash_expr(h, body, prog, refs_globals, refs_cons);
        }
        SExpr::Jump(id, args) => {
            h.u8(10);
            h.u32(*id);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
            }
        }
        SExpr::SumRet(tag, args) => {
            h.u8(11);
            h.u8(*tag);
            h.u32(args.len() as u32);
            for a in args {
                hash_atom(h, a, prog, refs_globals);
            }
        }
    }
}

fn hash_closure(
    h: &mut Md5Hasher,
    c: &SClosure,
    prog: &SProgram,
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    h.u32(c.arity);
    h.u32(c.captures.len() as u32);
    for a in &c.captures {
        hash_atom(h, a, prog, refs_globals);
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
    hash_expr(h, &c.body, prog, refs_globals, refs_cons);
}

fn hash_global(
    h: &mut Md5Hasher,
    gl: &SGlobal,
    prog: &SProgram,
    refs_globals: &mut HashSet<u32>,
    refs_cons: &mut HashSet<String>,
) {
    h.str(&gl.name);
    hash_closure(h, &gl.closure, prog, refs_globals, refs_cons);
    match &gl.worker {
        None => h.u8(0),
        Some((wc, raw)) => {
            h.u8(1);
            hash_closure(h, wc, prog, refs_globals, refs_cons);
            h.u32(raw.len() as u32);
            for &r in raw {
                h.bool(r);
            }
        }
    }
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
    let mut h = Md5Hasher::new();
    h.u32(CACHE_FORMAT_VERSION);
    h.bool(debug);
    h.u32(unit_globals.len() as u32);

    let mut refs_globals: HashSet<u32> = HashSet::default();
    let mut refs_cons: HashSet<String> = HashSet::default();
    for &gi in unit_globals {
        refs_globals.insert(gi);
        hash_global(&mut h, &prog.globals[gi as usize], prog, &mut refs_globals, &mut refs_cons);
    }

    // External metadata for every referenced global, sorted canonically by name.
    let mut sorted_refs: Vec<u32> = refs_globals.into_iter().collect();
    sorted_refs.sort_by(|&a, &b| prog.globals[a as usize].name.cmp(&prog.globals[b as usize].name));
    h.u32(sorted_refs.len() as u32);
    for gi in sorted_refs {
        let i = gi as usize;
        h.str(&prog.globals[i].name);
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
                hash_slit(&mut h, lit);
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

    // Constructor unboxed-field counts and dynamic pointer tags for every constructor mentioned
    // (plus implicit RTS/primop constructors whose `(tag, total)` affect codegen).
    for c in [
        "GHC.Num.Integer.IS",
        "Builtin.()",
        "Builtin.(,)",
        "Builtin.[]",
        "Builtin.:",
        "GHC.Types.False",
        "GHC.Types.True",
    ] {
        refs_cons.insert(c.to_string());
    }
    let mut sorted_cons: Vec<String> = refs_cons.into_iter().collect();
    sorted_cons.sort();
    h.u32(sorted_cons.len() as u32);
    for c in sorted_cons {
        h.str(&c);
        h.u32(prog.con_raw.get(&c).copied().unwrap_or(0));
        let (tag, total) = prog.con_tags.get(&c).copied().unwrap_or_else(|| super::stg::default_con_tag(&c));
        h.u8(tag);
        h.u32(total);
    }

    h.finish()
}

// ----- assembly + caching driver -----------------------------------------------------------

fn assemble_file(asm_path: &Path, obj_path: &Path) -> Result<(), String> {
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
                    let final_obj = if let Some(cd) = cache_ref {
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
                        // Rename `.o` first, then `.meta` (probes verify both exist and `.meta` decodes cleanly).
                        if std::fs::rename(&o_tmp, &o_final).is_err() {
                            let _ = std::fs::remove_file(&o_tmp);
                        }
                        if std::fs::rename(&m_tmp, &m_final).is_err() {
                            let _ = std::fs::remove_file(&m_tmp);
                        }
                        if o_final.is_file() {
                            o_final
                        } else {
                            return Err(format!("failed to install cached unit {}", o_final.display()));
                        }
                    } else {
                        let o_local = build_dir.join(format!("u-{idx}-{tag}.o"));
                        assemble_file(&asm_path, &o_local)?;
                        if !debug {
                            let _ = std::fs::remove_file(&asm_path);
                        }
                        o_local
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

    // Collect ordered unit metadata and generate + assemble per-program `glue.o`.
    let glue_o = {
        let _t = crate::driver::timing::scope("native: glue");
        let ordered_metas: Vec<UnitMeta> = metas.into_iter().map(|m| m.expect("unit meta")).collect();
        let glue_asm = codegen::gen_glue(prog, &info, &ordered_metas);
        let glue_s = build_dir.join("glue.s");
        let glue_o = build_dir.join("glue.o");
        std::fs::write(&glue_s, &glue_asm).map_err(|e| e.to_string())?;
        drop(glue_asm);
        assemble_file(&glue_s, &glue_o)?;
        if !debug {
            let _ = std::fs::remove_file(&glue_s);
        }
        glue_o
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
}
