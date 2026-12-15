//! Code generation: STG to x86-64 assembly (AT&T syntax).
//!
//! Registers (see NATIVE.md): `rbp` is the Haskell stack pointer, `r12`/`r13` the heap pointer and
//! its limit, `r14` the value or closure being entered, `rbx` the machine record. A body's frame is
//! `s` words: the closure (slot 0), the `a` arguments (slots 1..=a), then the locals. The arguments
//! of a call are pushed below the caller's continuation, so the callee's frame ends where its
//! continuation (a return address) begins. A return address's info (two words before it) gives the
//! kind and size of the frame directly above it, which is what the collector walks.
//!
//! A case pushes its return address below the current frame, whose info gives that frame's size.
//! Its scrutinee is usually simple (the lowering makes nested cases join points), but may be a
//! case itself (`seq`): that case's return address then sits below the outer one's, and its info
//! gives an empty frame (the collector reads the outer return address next).

use crate::fx::FxHashMap as HashMap;
use std::fmt::Write;

use super::stg::{
    is_ptr_eq_prim, Atom, SAlt, SBind, SClosure, SExpr, SLit, SProgram, MAX_REG_RAW_ARGS,
    MAX_STATIC_STR_LEN, RAW, RAW_CHAR, RAW_DOUBLE, RAW_MASK, UNUSED_SLOT,
};
use crate::core::Lit;

/// Header kinds (mirrors `machine::heap::kind`).
pub const CON: u8 = 1;
pub const INT: u8 = 2;
pub const DOUBLE: u8 = 3;
pub const CHAR: u8 = 4;
pub const FUN: u8 = 6;
pub const PAP: u8 = 7;
pub const THUNK: u8 = 8;
pub const IND: u8 = 9;
pub const REF: u8 = 11;
pub const ARRAY: u8 = 12;
pub const BYTES: u8 = 13;
pub const ADDR: u8 = 14;

/// Number of 64-bit words tracked in [`SafeSlots`] (`16 * 64 = 1024` pointer slots).
const SAFE_SLOTS_WORDS: usize = 16;
const SAFE_SLOTS_MAX: u32 = (SAFE_SLOTS_WORDS * 64) as u32;

/// Compact copyable bitset tracking local pointer slots known to hold 0 or a valid pointer.
#[derive(Clone, Copy, PartialEq, Eq)]
struct SafeSlots([u64; SAFE_SLOTS_WORDS]);

impl SafeSlots {
    const EMPTY: Self = Self([0; SAFE_SLOTS_WORDS]);
    const ALL: Self = Self([u64::MAX; SAFE_SLOTS_WORDS]);

    #[inline(always)]
    fn get(&self, k: u32) -> bool {
        k < SAFE_SLOTS_MAX && (self.0[(k / 64) as usize] & (1u64 << (k % 64))) != 0
    }

    #[inline(always)]
    fn set(&mut self, k: u32) {
        if k < SAFE_SLOTS_MAX {
            self.0[(k / 64) as usize] |= 1u64 << (k % 64);
        }
    }

    #[inline(always)]
    fn union_assign(&mut self, other: Self) {
        for i in 0..SAFE_SLOTS_WORDS {
            self.0[i] |= other.0[i];
        }
    }
}

/// Whether `l` is lowered to a static label (`leaq ...(%rip)`) with zero allocation and no GC.
fn is_static_slit(l: &SLit) -> bool {
    match l {
        SLit::Int(_) | SLit::Char(_) | SLit::Double(_) => true,
        SLit::Integer(s) => s.parse::<i64>().is_ok(),
        SLit::Str(s) => s.len() <= MAX_STATIC_STR_LEN,
        SLit::Addr(_) => true,
        SLit::Frac(_) => false,
    }
}

/// Frame kinds, as the collector reads them from the info of a return address.
pub mod frame {
    /// A body's frame. Its size word is `words | raw << 32`: the lowest `raw` of its `words` hold
    /// raw (unboxed) numbers, the rest pointers. The same encoding gives the words at the top of
    /// the stack that the runtime is told about (`mach::TOP`).
    ///
    /// A return pushed while the body already has words pushed (a nested case) gives size 0, or
    /// raw words only (`preserve_rcx`): only the body's own frame names its pointer words. The
    /// runtime's clean-stack barrier (`machine::CLEAN_DEPTH`) relies on this to tell a body's
    /// frame, which nothing writes while it is suspended, from a nested case's.
    pub const BODY: u64 = 1;

    /// The words of a body frame (or of the top of the stack), from its size word.
    pub fn words(size: u64) -> u64 {
        size & 0xffff_ffff
    }

    /// The raw (non-pointer) words at its low end.
    pub fn raw(size: u64) -> u64 {
        size >> 32
    }
    /// An update frame: the thunk being evaluated (one pointer).
    pub const UPDATE: u64 = 2;
    /// A catch frame: the handler (one pointer, the other word is unused).
    pub const CATCH: u64 = 3;
    /// An apply frame: a count word, then that many pointers.
    pub const APPLY: u64 = 4;
    /// The bottom of a stack segment: returns to the runtime.
    pub const STOP: u64 = 5;
    /// A mask frame: the masking state to put back (one word, not a pointer).
    pub const MASK: u64 = 6;
    /// A body's frame with a liveness mask: as `BODY`, but only the words whose bit is set in the
    /// mask word (at -24 from the return address) hold pointers; the others may be garbage (slots
    /// not written yet), so they need not be cleared before the call.
    pub const BODY_MAP: u64 = 7;
}

/// Machine record offsets (`machine::Machine` is `#[repr(C)]` with these fields).
pub mod mach {
    pub const HP: i64 = 0;
    pub const HPLIM: i64 = 8;
    pub const SP: i64 = 16;
    pub const TOP: i64 = 24;
    pub const GLOBALS: i64 = 32;
    pub const R1: i64 = 40;
    pub const NARGS: i64 = 48;
    pub const CODE: i64 = 56;
    pub const ARGS: i64 = 64;
    pub const TID: i64 = 192;
    pub const NURSERY_LO: i64 = 200;
    pub const NURSERY_LEN: i64 = 208;
    pub const REM_PTR: i64 = 216;
    pub const REM_END: i64 = 224;
    /// Where the generated code that last called the runtime (a `*_rt` stub) resumes.
    pub const RESUME: i64 = 248;
}

/// Where an expression's result goes.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Mode {
    /// Tail position: the body's frame is popped and the result goes to the continuation above it.
    Tail,
    /// A case scrutinee: the return address of the case is on top of the stack.
    Scrut,
}

/// The frame of the body being generated.
#[derive(Clone, Copy)]
struct Frame {
    /// Total slots: raw slots, locals, optional closure slot, and stack arguments.
    s: u32,
    /// The stack arguments.
    a: u32,
    /// The raw slots (unboxed numbers, at the frame's low end).
    r: u32,
    /// Whether slot 0 (the closure pointer) is present in the frame.
    has_closure: bool,
}

impl Frame {
    /// The offset, from the frame's base (its lowest address), of a slot. Raw slots come first,
    /// then the locals, the optional closure (slot 0) and the stack arguments (slots 1..=a).
    fn off(&self, k: u32) -> i64 {
        if k & RAW != 0 {
            return 8 * raw_idx(k) as i64;
        }
        let (s, a, r, k) = (self.s as i64, self.a as i64, self.r as i64, k as i64);
        if k == 0 {
            assert!(self.has_closure, "internal: slot 0 accessed in closure-less frame");
            8 * (s - a - 1)
        } else if k <= a {
            8 * (s - a + k - 1)
        } else {
            8 * (r + k - a - 1)
        }
    }

    /// The size word that describes the frame to the runtime (`frame::BODY`).
    fn size_word(&self) -> u64 {
        self.s as u64 | (self.r as u64) << 32
    }
}

/// Where the code of an expression stands relative to its frame.
#[derive(Clone, Copy)]
struct Pos {
    f: Frame,
    mode: Mode,
    /// Words pushed below the frame's base: one for a scrutinee's return address, more for arguments.
    pushed: i64,
}

impl Pos {
    /// The byte offset from `%rbp` of a slot.
    #[inline]
    fn slot_off(&self, k: u32) -> i64 {
        self.f.off(k) + 8 * self.pushed
    }

    /// The offset from the stack pointer of a slot.
    fn slot(&self, k: u32) -> String {
        format!("{}(%rbp)", self.slot_off(k))
    }
}

#[derive(Clone)]
enum RegPtrMode {
    /// Standard stack-argument convention (`f.a == c.arity`).
    None,
    /// Worker taking all `c.arity` pointer arguments directly in `CACHE_REGS[n_raw..]`.
    WorkerDirect,
    /// Top-level global with slow stack-arg entry `label:` falling through into register-arg entry.
    GlobalDual(String),
}

#[derive(Clone)]
pub(crate) struct WorkerInfo {
    pub(crate) label: String,
    pub(crate) raw: Vec<bool>,
    pub(crate) ret_raw: bool,
    pub(crate) ret_pair: Option<(bool, bool)>,
    pub(crate) uses_closure: bool,
    pub(crate) reg_ptrs: bool,
}

/// Header encoding for static multi-field constructor/address objects in `.data.rel.ro`.
enum StaticConHdr {
    Raw(u64),
    Sym { lo32: u32, hi_sym: String },
}

/// Whole-program global metadata computed once before partitioning into per-unit objects.
pub(crate) struct ProgramGlobalInfo {
    pub(crate) known_globals: Vec<(u32, String, bool, Option<String>)>,
    pub(crate) global_error_arity: Vec<Option<usize>>,
    pub(crate) nullary_globals: HashMap<u32, String>,
    pub(crate) nullary_cons: Vec<String>,
    pub(crate) static_lit_globals: HashMap<u32, SLit>,
    pub(crate) workers: Vec<Option<WorkerInfo>>,
    pub(crate) caf_coll: Vec<bool>,
    pub(crate) global_names: Vec<String>,
    pub(crate) entry_syms: Vec<String>,
    pub(crate) fast_syms: Vec<Option<String>>,
}

pub struct Gen {
    out: String,
    labels: u64,
    con_ids: HashMap<String, u32>,
    con_names: Vec<String>,
    /// Number of trailing unboxed raw words for constructors with unboxed strict primitive fields.
    con_raw: HashMap<String, u32>,
    /// Per-constructor 3-bit dynamic pointer tag `(tag_1based_capped_7, total_cons_in_tycon)`.
    con_tags: HashMap<String, (u8, u32)>,
    prim_ids: HashMap<String, u32>,
    prim_names: Vec<String>,
    /// Entry labels, fixed arities, `uses_closure`, and optional register-arg entry label in global order.
    known_globals: Vec<(u32, String, bool, Option<String>)>,
    /// Minimum argument count at which calling each global unconditionally diverges, if known.
    global_error_arity: Vec<Option<usize>>,
    /// Closure bodies still to generate: (label, closure, name for debugging, reg-ptr convention).
    pending: Vec<(String, SClosure, String, RegPtrMode)>,
    /// The bodies in the order they are emitted (their addresses increase): (label, name).
    body_names: Vec<(String, String)>,
    /// The name of the body being generated.
    current_name: String,
    /// HSC_ALLOC_SITES (at compile time): the constructor allocation sites counted, as
    /// "body constructor" (see `count_site`).
    sites: Vec<String>,
    /// Self-tail-loop metadata for the body being generated: `(entry_label, loop_label, stack_arity)`.
    current_self: Option<(String, String, u32)>,
    /// Bitmask of stack parameter slots (`1 << k`, `1 <= k <= arity`) in a self-looping function
    /// that are only ever passed as the ignored state argument of `readMutVar#`/`writeMutVar#`
    /// or `read*Array#`/`write*Array#`.
    self_dead_state_params: u64,
    /// Loop-invariant stack parameter slots whose heap tag (`BYTES` or `REF`) was verified/forced
    /// once in the self-loop pre-header so the loop body can omit per-iteration tag checks.
    loop_known_kinds: Vec<(u32, u8)>,
    /// Loop-varying or hoisted loop-invariant boxed stack parameter slots (`1 <= slot <= arity`)
    /// kept in `CACHE_REGS` across a self-loop's `.Lloop` back-edge: `(slot, reg, invariant)`.
    self_reg_ptr_args: Vec<(u32, &'static str, bool)>,
    /// Static objects (label, header, payload: a number or a label).
    statics: Vec<(String, u64, String)>,
    /// Multi-field static constructor objects emitted in `.data.rel.ro`: `(label, header, fields)`.
    rel_cons: Vec<(String, StaticConHdr, Vec<String>)>,
    /// Deduplicated static multi-field constructors, keyed by `(con_id, field_labels)`.
    static_cons: HashMap<(u32, Vec<String>), String>,
    /// Deduplicated static numeric/char/IS literal cells, keyed by `(header, payload_bits)`.
    static_cells: HashMap<(u64, u64), String>,
    /// Static `Addr#` literal objects, keyed by the label of their bytes.
    static_addrs: HashMap<String, String>,
    /// Shared static cells for constructors without fields, indexed by constructor ID.
    nullary_cons: HashMap<u32, String>,
    /// Global indices whose body is a nullary constructor or static literal (loaded directly via `leaq`).
    nullary_globals: HashMap<u32, String>,
    /// Global indices whose body is a static scalar literal (`Int`, `Char`, `Double`).
    static_lit_globals: HashMap<u32, SLit>,
    /// Boxed operand slots `(slot, kind)` tag-checked by the most recent `int_fast_path`.
    fast_checked_slots: Vec<(u32, u8)>,
    /// True when the preceding Case continuation left its 8-byte return slot on `(%rbp)` so the
    /// immediately following Case call overwrites `(%rbp)` in place instead of `addq $8; subq $8`.
    cont_reused: bool,
    /// Byte strings (label, bytes).
    strings: Vec<(String, Vec<u8>)>,
    /// Deduplicated byte strings.
    string_pool: HashMap<Vec<u8>, String>,
    /// The frame slots still used after the scrutinee being generated returns (innermost last).
    live: Vec<crate::fx::FxHashSet<u32>>,
    /// Static reference tables (`srt`): the collectable globals, by global index.
    caf_coll: Vec<bool>,
    /// The distinct sets, by id (id 0 is the empty set).
    caf_sets: Vec<super::srt::Set>,
    caf_ids: HashMap<super::srt::Set, u32>,
    /// The set id of each body, in the order of `body_names`.
    caf_body_ids: Vec<u32>,
    /// Return points whose set is smaller than their body's: (return label, set id).
    caf_rets: Vec<(String, u32)>,
    /// The body being generated: its tables and its whole set.
    caf_body: Option<super::srt::BodySrt>,
    caf_body_set: super::srt::Set,
    /// Like `live`: what the code after each enclosing scrutinee being generated may load.
    caf_cont: Vec<super::srt::Set>,
    /// What the code of the expression being generated, and what follows it, may load.
    caf_here: Option<super::srt::Set>,
    /// A global's entry label, to its worker's set (its entry's set includes it).
    caf_worker_sets: HashMap<String, super::srt::Set>,
    /// The slots each join point's code uses (a jump to it uses them).
    join_uses: HashMap<u32, crate::fx::FxHashSet<u32>>,
    /// The worker entries in program-global index order.
    workers: Vec<Option<WorkerInfo>>,
    /// The body being generated returns its result raw (see `stg::raw_returns`).
    ret_raw: bool,
    /// The body being generated returns a 2-field constructor unboxed in `(%r14, %rax)` (`(raw0, raw1)`).
    ret_pair: Option<(bool, bool)>,
    /// The raw slot an inline primitive's number goes to (a case binder kept unboxed).
    raw_dest: Option<u32>,
    /// Where an inline primitive's value goes when it is a case scrutinee computed in place.
    fast_done: Option<String>,
    /// The next primitive is a scrutinee whose fast path is already emitted: only the slow path.
    slow_only: bool,
    /// The static INT cells 0 and 1 (made when first used).
    bool_cells: Option<(String, String)>,
    /// The code labels and parameter slots of the join points generated so far.
    joins: HashMap<u32, (String, Vec<u32>)>,
    /// Raw slots whose numbers are in registers (see `CACHE_REGS`), oldest first.
    cache: Vec<Cached>,
    /// The raw slots each expression of the body being generated uses (sorted; by address).
    raw_uses: HashMap<*const SExpr, Vec<u32>>,
    /// Single-capture selector thunks `(label, con_id, field_word)` for GC short-circuiting.
    selectors: Vec<(String, u32, u32)>,
    /// Pointer slot count (`c.nslots`) of the closure currently being generated.
    cur_nslots: u32,
    /// Bitset of local pointer slots (`< SAFE_SLOTS_MAX`) guaranteed to hold 0 or a valid pointer on this path.
    safe_slots: SafeSlots,
    /// Boxed frame slots whose heap object kind (`INT`, `CHAR`, `REF`) or static nullary
    /// constructor address is known on this path.
    known_kind: HashMap<u32, KnownVal>,
    /// Known lower bounds `(raw_idx, min_val)` for raw `Int#` slots on the current path.
    known_min: Vec<(u32, i64)>,
    /// Suppresses `clear_dead` inside a scrutinee whose `BODY_MAP` excludes dead slots and whose
    /// continuation has no subsequent full-frame (`BODY`) GC point.
    skip_clear_dead: bool,
    /// Tiny 0-parameter join points inlined directly at their jump sites.
    inline_joins: HashMap<u32, std::rc::Rc<SExpr>>,
    /// Whether the most recent `int_fast_path` emitted any branch to its `slow` label.
    fast_slow_used: bool,
    /// Cache register holding `raw_dest` when `int_fast_path` completed without a slow path.
    fast_raw_reg: Option<&'static str>,
    /// One-shot hint: `%rax` already holds this pointer slot's value on entry to the next expr.
    rax_slot: Option<u32>,
    /// When `Some(s)`, `%rax` holds slot `s`'s value and its stack store was deferred because `s`
    /// is immediately consumed by an `int_fast_path` prim and dead afterwards; spill only on `slow`.
    deferred_rax_slot: Option<u32>,
    /// Whether the program references the static 0..255 ASCII `CHAR` table (`hsc_charlike`).
    uses_charlike: bool,
    /// Whether the program references the static -128..=1023 `INT` table (`hsc_intlike`).
    uses_intlike: bool,
    /// Cached label of static `nullAddr#` (`ADDR(0, 0)`) in `.data.rel.ro`.
    static_null_addr: Option<String>,
    /// PC-relative 32-bit `.rodata` lookup/jump tables `(label, entries)`.
    rodata_tables: Vec<(String, Vec<String>)>,
    /// 8-byte zero-initialized pointer slots in `.bss` (lazy unit-mode constructor jump tables).
    bss_ptrs: Vec<String>,
    /// Read-through shadow copies of raw `DOUBLE` slots held in `%xmm0` or `XMM_SHADOW_REGS`.
    /// Canonical values always live in `cache`/frame slots; cleared on labels, calls, and overwrites.
    xmm_shadow: Vec<(u32, &'static str)>,
    /// Out-of-line cold stubs (yield, GC, slow paths, failures) flushed after each closure body.
    cold_out: String,
    /// True when emitting an independent linkable unit `.o` file rather than a monolithic program.
    unit_mode: bool,
    /// Unique per-unit hex tag used to namespace `.globl` nested-closure and return-point symbols.
    unit_tag: String,
    /// Program global names indexed by global index (used in unit mode for `hs_s_*` and SRT metadata).
    unit_global_names: Vec<String>,
    /// Nullary constructor names referenced via `hs_c0_*` in unit mode.
    unit_nullary_cons: crate::fx::FxHashSet<String>,
    /// Single-capture selector thunks in unit mode: `(body_sym, con_name, field_word)`.
    unit_selectors: Vec<(String, String, u32)>,
    /// `.globl hs_k_*` aliases to local `.L...` return-point labels in unit mode.
    unit_ret_aliases: Vec<(String, String)>,
    /// `.globl hs_n_*` aliases to local static-literal labels in unit mode.
    unit_lit_aliases: Vec<(String, String)>,
    /// Emitted bodies in unit mode: `(sym, debug_name, unfiltered_srt_global_indices)`.
    unit_bodies: Vec<(String, String, Vec<u32>)>,
    /// Candidate SRT return points in unit mode: `(sym, body_idx, unfiltered_srt_global_indices)`.
    unit_rets: Vec<(String, u32, Vec<u32>)>,
}

/// Known static property of a boxed frame slot on the current control-flow path.
#[derive(Clone, PartialEq, Eq)]
enum KnownVal {
    /// Heap object header kind (`INT`, `CHAR`, `REF`).
    Kind(u8),
    /// Static `.rodata` nullary constructor label (deferred stack store).
    StaticCon(String),
    /// Null state-token pointer (`$0`, deferred stack store).
    Zero,
}

impl KnownVal {
    #[inline]
    fn is_deferred(&self) -> bool {
        matches!(self, KnownVal::StaticCon(_) | KnownVal::Zero)
    }
}

/// A raw slot's number held in a register; `dirty` when the slot itself may not have it yet.
#[derive(Clone, Copy)]
struct Cached {
    slot: u32,
    reg: &'static str,
    dirty: bool,
}

/// A raw operand: a register or an immediate.
#[derive(Clone, Copy)]
enum Src {
    Reg(&'static str),
    Imm(i64),
}

/// The registers that hold raw slots' numbers through straight-line arithmetic. They are
/// caller-saved and nothing else in a body keeps values in them across code it generates, so
/// they are stored back (`Gen::flush`) before any code that calls out, allocates or jumps to a
/// label reached from elsewhere.
const CACHE_REGS: [&str; 6] = ["%rsi", "%rdi", "%r8", "%r9", "%r10", "%r11"];

/// Caller-saved XMM registers holding read-through shadow copies of raw `Double` slots across
/// straight-line SSE2 arithmetic (avoiding GP<->XMM domain crossings on back-to-back FP ops).
const XMM_SHADOW_REGS: [&str; 6] = ["%xmm2", "%xmm3", "%xmm4", "%xmm5", "%xmm6", "%xmm7"];

/// The low byte of a cache or scratch register (for `setcc` / `movsbq` / `movzbq`).
fn byte_reg(r: &str) -> &'static str {
    match r {
        "%rax" => "%al",
        "%rcx" => "%cl",
        "%rdx" => "%dl",
        "%rsi" => "%sil",
        "%rdi" => "%dil",
        "%r8" => "%r8b",
        "%r9" => "%r9b",
        "%r10" => "%r10b",
        "%r11" => "%r11b",
        "%r14" => "%r14b",
        "%r15" => "%r15b",
        _ => panic!("internal: no byte register for {r}"),
    }
}

/// The low 16 bits of a cache or scratch register (for `movswq` / `movzwq`).
fn word_reg(r: &str) -> &'static str {
    match r {
        "%rcx" => "%cx",
        "%rsi" => "%si",
        "%rdi" => "%di",
        "%r8" => "%r8w",
        "%r9" => "%r9w",
        "%r10" => "%r10w",
        "%r11" => "%r11w",
        _ => panic!("internal: no 16-bit register for {r}"),
    }
}

/// The 32-bit part of a cache or scratch register.
fn low32(r: &str) -> &'static str {
    match r {
        "%rcx" => "%ecx",
        "%rsi" => "%esi",
        "%rdi" => "%edi",
        "%r8" => "%r8d",
        "%r9" => "%r9d",
        "%r10" => "%r10d",
        "%r11" => "%r11d",
        _ => panic!("internal: no 32-bit register for {r}"),
    }
}

/// The multiplier and shift that divide a signed 64-bit number by `d` (2 <= |d| < 2^62) with a
/// high multiplication (Hacker's Delight, 10-1): `q = (mulhi(m, n) + (n if d > 0 and m < 0) -
/// (n if d < 0 and m > 0)) >> s`, plus one when that is negative.
fn signed_magic(d: i64) -> (i64, u32) {
    // Unsigned 64-bit arithmetic, wrapping as in the reference.
    let two63: u64 = 1 << 63;
    let ad = d.unsigned_abs();
    let t = two63 + ((d as u64) >> 63);
    let anc = t - 1 - t % ad;
    let mut p = 63u32;
    let (mut q1, mut r1) = (two63 / anc, two63 - (two63 / anc) * anc);
    let (mut q2, mut r2) = (two63 / ad, two63 - (two63 / ad) * ad);
    loop {
        p += 1;
        q1 = q1.wrapping_mul(2);
        r1 = r1.wrapping_mul(2);
        if r1 >= anc {
            q1 = q1.wrapping_add(1);
            r1 = r1.wrapping_sub(anc);
        }
        q2 = q2.wrapping_mul(2);
        r2 = r2.wrapping_mul(2);
        if r2 >= ad {
            q2 = q2.wrapping_add(1);
            r2 = r2.wrapping_sub(ad);
        }
        let delta = ad - r2;
        if !(q1 < delta || (q1 == delta && r1 == 0)) {
            break;
        }
    }
    let m = q2.wrapping_add(1) as i64;
    let m = if d < 0 { m.wrapping_neg() } else { m };
    (m, p - 64)
}

/// A literal divisor that `signed_magic` handles.
fn magic_divisor(a: &Atom) -> Option<i64> {
    match a {
        Atom::Lit(SLit::Int(d)) if d.unsigned_abs() >= 2 && d.unsigned_abs() < 1 << 62 => Some(*d),
        _ => None,
    }
}

/// Whether `name args` with a raw binder is computed inline from raw numbers and literals alone,
/// with no slow path (no cell checks, no faulting division): see `Gen::raw_op`.
fn total_raw_op(name: &str, args: &[Atom]) -> bool {
    if let Some(d) = double_op(name) {
        let arity = if matches!(d, D::Bin(_) | D::Cmp(_)) { 2 } else { 1 };
        let in_int = d == D::IntToDouble;
        let num = |a: &Atom| match a {
            Atom::Slot(k) => k & RAW != 0,
            Atom::Lit(SLit::Double(_)) => !in_int,
            Atom::Lit(SLit::Int(_)) => in_int,
            _ => false,
        };
        return args.len() == arity && args.iter().all(num);
    }
    let Some(k) = int_op(name) else { return false };
    let arity = if matches!(
        k,
        K::Un(_) | K::Clz(_) | K::Ctz(_) | K::PopCnt(_) | K::ByteSwap(_) | K::Ord | K::Id | K::Chr | K::Narrow(..) | K::TagToEnum
    ) { 1 } else { 2 };
    let in_char = matches!(k, K::CharCmp(_) | K::Ord);
    let num = |a: &Atom| match a {
        Atom::Slot(k) => k & RAW != 0,
        Atom::Lit(SLit::Int(_)) => !in_char,
        Atom::Lit(SLit::Char(_)) => in_char,
        _ => false,
    };
    args.len() == arity
        && k != K::TagToEnum
        && args.iter().all(num)
        && (!matches!(k, K::Div(_)) || magic_divisor(&args[1]).is_some())
}

/// Whether `name args` is an inline pointer-equality comparison on two boxed pointer atoms.
fn is_ptr_eq_op(name: &str, args: &[Atom]) -> bool {
    is_ptr_eq_prim(name)
        && args.len() == 2
        && args.iter().all(|a| {
            matches!(a, Atom::Slot(k) if *k & RAW == 0) || matches!(a, Atom::Free(_) | Atom::Global(_))
        })
}

/// The inline `Int#`/`Word#`/`Char#` operations (see `Gen::int_fast_path`).
#[derive(PartialEq, Clone, Copy)]
enum K {
    Bin(&'static str),
    Cmp(&'static str),
    Shift(&'static str),
    Div(bool),
    Un(&'static str),
    Clz(u8),
    Ctz(u8),
    PopCnt(u8),
    ByteSwap(u8),
    CharCmp(&'static str),
    Ord,
    Id,
    Chr,
    Narrow(u8, bool),
    TagToEnum,
}

fn int_op(name: &str) -> Option<K> {
    Some(match name {
        "+#" => K::Bin("addq"), "-#" => K::Bin("subq"), "*#" => K::Bin("imulq"),
        "andI#" => K::Bin("andq"), "orI#" => K::Bin("orq"), "xorI#" => K::Bin("xorq"),
        "==#" => K::Cmp("sete"), "/=#" => K::Cmp("setne"), "<#" => K::Cmp("setl"),
        "<=#" => K::Cmp("setle"), ">#" => K::Cmp("setg"), ">=#" => K::Cmp("setge"),
        "uncheckedIShiftL#" => K::Shift("shlq"), "uncheckedIShiftRA#" => K::Shift("sarq"),
        "uncheckedIShiftRL#" => K::Shift("shrq"),
        "quotInt#" => K::Div(true), "remInt#" => K::Div(false),
        "negateInt#" => K::Un("negq"), "notI#" => K::Un("notq"),
        // Char# comparisons are on the (unsigned) code points.
        "eqChar#" => K::CharCmp("sete"), "neChar#" => K::CharCmp("setne"), "ltChar#" => K::CharCmp("setb"),
        "leChar#" => K::CharCmp("setbe"), "gtChar#" => K::CharCmp("seta"), "geChar#" => K::CharCmp("setae"),
        "ord#" => K::Ord, "chr#" => K::Chr,
        // Bool, as the runtime's primitive takes it.
        "tagToEnum#" => K::TagToEnum,
        // Word# shares Int#'s cells; its comparisons are unsigned.
        "plusWord#" => K::Bin("addq"), "minusWord#" => K::Bin("subq"), "timesWord#" => K::Bin("imulq"),
        "and#" => K::Bin("andq"), "or#" => K::Bin("orq"), "xor#" => K::Bin("xorq"),
        "eqWord#" => K::Cmp("sete"), "neWord#" => K::Cmp("setne"), "ltWord#" => K::Cmp("setb"),
        "leWord#" => K::Cmp("setbe"), "gtWord#" => K::Cmp("seta"), "geWord#" => K::Cmp("setae"),
        "uncheckedShiftL#" => K::Shift("shlq"), "uncheckedShiftRL#" => K::Shift("shrq"),
        "not#" => K::Un("notq"),
        "byteSwap#" | "byteSwap64#" => K::Un("bswapq"),
        "byteSwap16#" => K::ByteSwap(16),
        "byteSwap32#" => K::ByteSwap(32),
        "clz#" | "clz64#" => K::Clz(64),
        "clz8#" => K::Clz(8),
        "clz16#" => K::Clz(16),
        "clz32#" => K::Clz(32),
        "ctz#" | "ctz64#" => K::Ctz(64),
        "ctz8#" => K::Ctz(8),
        "ctz16#" => K::Ctz(16),
        "ctz32#" => K::Ctz(32),
        "popCnt#" | "popCnt64#" => K::PopCnt(64),
        "popCnt8#" => K::PopCnt(8),
        "popCnt16#" => K::PopCnt(16),
        "popCnt32#" => K::PopCnt(32),
        "int2Word#" | "word2Int#"
        | "wordToWord64#" | "word64ToWord#" | "int64ToWord64#" | "word64ToInt64#"
        | "intToInt64#" | "int64ToInt#" | "word8ToWord#" | "word16ToWord#" | "word32ToWord#"
        | "int8ToInt#" | "int16ToInt#" | "int32ToInt#" | "word8ToInt#" | "word16ToInt#"
        | "word32ToInt#" | "word64ToInt#" | "int64ToWord#" | "word64ToWord64#"
        | "int64ToInt64#" => K::Id,
        "intToInt8#" | "word8ToInt8#" | "int8ToInt8#" | "narrow8Int#" => K::Narrow(8, true),
        "intToInt16#" | "word16ToInt16#" | "int16ToInt16#" | "narrow16Int#" => K::Narrow(16, true),
        "intToInt32#" | "word32ToInt32#" | "int32ToInt32#" | "narrow32Int#" => K::Narrow(32, true),
        "wordToWord8#" | "int8ToWord8#" | "word8ToWord8#" | "narrow8Word#" => K::Narrow(8, false),
        "wordToWord16#" | "int16ToWord16#" | "word16ToWord16#" | "narrow16Word#" => K::Narrow(16, false),
        "wordToWord32#" | "int32ToWord32#" | "word32ToWord32#" | "narrow32Word#" => K::Narrow(32, false),
        _ => return None,
    })
}

/// The value a byte-array write stores, into `%rcx`.
fn g_write(g: &mut Gen, a: &Atom, p: Pos) {
    g.operand(a, p, "%rcx");
}

/// Addressing and element layout for inline `ByteArray#` / `OffAddr#` primops.
#[derive(Clone, Copy)]
struct BytesElem {
    load: &'static str,
    store: &'static str,
    scale: usize,
    on_addr: bool,
    val_kind: u8,
    width: usize,
}

impl BytesElem {
    fn base_kind(self) -> u8 {
        if self.on_addr { ADDR } else { BYTES }
    }

    fn mem_expr_from(self, base_reg: &str, idx_reg: &str) -> String {
        if self.on_addr {
            format!("({base_reg},{idx_reg},{})", self.scale)
        } else {
            format!("7({base_reg},{idx_reg},{})", self.scale)
        }
    }

    fn mem_expr(self, idx_reg: &str) -> String {
        self.mem_expr_from("%rax", idx_reg)
    }

    fn emit_load_from(self, g: &mut Gen, base_reg: &str, idx_reg: &str, dst: &str) {
        let mem = self.mem_expr_from(base_reg, idx_reg);
        if self.load == "movl" {
            g.emit(&format!("movl {mem}, {}", low32(dst)));
        } else {
            g.emit(&format!("{} {mem}, {dst}", self.load));
        }
    }

    fn emit_load(self, g: &mut Gen, idx_reg: &str, dst: &str) {
        self.emit_load_from(g, "%rax", idx_reg, dst);
    }

    fn val_lit_ok(self, l: &SLit) -> bool {
        matches!(
            (l, self.val_kind),
            (SLit::Int(_), INT) | (SLit::Char(_), CHAR) | (SLit::Double(_), DOUBLE)
        )
    }
}

/// Element load/store info for inline `index/read/write` on `ByteArray#` and `OffAddr#`.
fn bytes_elem_ops(rest: &str) -> Option<BytesElem> {
    let (elem, on_addr, unaligned) =
        if let Some(e) = rest.strip_prefix("Word8ArrayAs").and_then(|r| r.strip_suffix('#')) {
            (e, false, true)
        } else if let Some(e) = rest.strip_prefix("Word8OffAddrAs").and_then(|r| r.strip_suffix('#')) {
            (e, true, true)
        } else if let Some(e) = rest.strip_suffix("OffAddr#") {
            (e, true, false)
        } else if let Some(e) = rest.strip_suffix("Array#") {
            (e, false, false)
        } else {
            return None;
        };
    let (load, store, width, val_kind) = match elem {
        "Int" | "Int64" | "Word" | "Word64" => ("movq", "movq %rcx", 8, INT),
        "Int8" => ("movsbq", "movb %cl", 1, INT),
        "Word8" => ("movzbq", "movb %cl", 1, INT),
        "Int16" => ("movswq", "movw %cx", 2, INT),
        "Word16" => ("movzwq", "movw %cx", 2, INT),
        "Int32" => ("movslq", "movl %ecx", 4, INT),
        "Word32" => ("movl", "movl %ecx", 4, INT),
        "Char" => ("movzbq", "movb %cl", 1, CHAR),
        "WideChar" => ("movl", "movl %ecx", 4, CHAR),
        "Double" => ("movq", "movq %rcx", 8, DOUBLE),
        _ => return None,
    };
    let scale = if unaligned { 1 } else { width };
    Some(BytesElem { load, store, scale, on_addr, val_kind, width })
}

/// The inline `Double#` operations (see `Gen::double_fast_path`).
#[derive(PartialEq, Clone, Copy)]
enum D { Bin(&'static str), Cmp(DCmp), Sqrt, Negate, Abs, IntToDouble, DoubleToInt }

#[derive(PartialEq, Clone, Copy)]
enum DCmp { Eq, Ne, Lt, Le, Gt, Ge }

fn double_op(name: &str) -> Option<D> {
    Some(match name {
        "+##" => D::Bin("addsd"), "-##" => D::Bin("subsd"), "*##" => D::Bin("mulsd"), "/##" => D::Bin("divsd"),
        "==##" => D::Cmp(DCmp::Eq), "/=##" => D::Cmp(DCmp::Ne), "<##" => D::Cmp(DCmp::Lt),
        "<=##" => D::Cmp(DCmp::Le), ">##" => D::Cmp(DCmp::Gt), ">=##" => D::Cmp(DCmp::Ge),
        "sqrtDouble#" => D::Sqrt, "negateDouble#" => D::Negate, "fabsDouble#" => D::Abs,
        "int2Double#" => D::IntToDouble, "double2Int#" => D::DoubleToInt,
        _ => return None,
    })
}

/// The header word of an object: `kind | size << 8 | aux << 32`.
fn header(kind: u8, size: u64, aux: u64) -> u64 {
    kind as u64 | (size << 8) | (aux << 32)
}

/// Header bit set on single-capture selector thunks so GC only probes `SelectorTable` for them.
const SELECTOR_BIT: u64 = 1 << 31;

/// The header word of a `FUN` or `THUNK` closure: `kind | size:16 << 8 | raw_captures:7 << 24 | selector:1 << 31 | aux << 32`.
fn closure_header(kind: u8, size: u64, raw_captures: u64, aux: u64) -> u64 {
    debug_assert!(kind == FUN || kind == THUNK);
    debug_assert!(size < (1 << 16) && raw_captures < (1 << 7));
    kind as u64 | (size << 8) | (raw_captures << 24) | (aux << 32)
}

/// The header word of a `CON` object: `CON | size:16 << 8 | raw_fields:7 << 24 | id << 32`.
fn con_header(size: u64, raw_fields: u64, id: u64) -> u64 {
    debug_assert!(size < (1 << 16) && raw_fields <= size && raw_fields < (1 << 7));
    CON as u64 | (size << 8) | (raw_fields << 24) | (id << 32)
}

/// The words a closure occupies: its header, code word and captures (at least two).
fn closure_words(c: &SClosure) -> usize {
    (c.captures.len() + 2).max(2)
}

/// The heap words an `SBind` allocates (0 for static nullary constructors).
fn bind_words(b: &SBind) -> usize {
    match b {
        SBind::Closure(c) => closure_words(c),
        SBind::Con(_, args) if args.is_empty() => 0,
        SBind::Con(_, args) => (args.len() + 1).max(2),
        SBind::BoxRaw(_) => 2,
    }
}

/// Physical raw slot index (ignoring the `RAW`, `RAW_CHAR`, and `RAW_DOUBLE` tag bits).
fn raw_idx(k: u32) -> u32 {
    k & !RAW_MASK
}

/// Whether two frame slot identifiers refer to the same physical slot in `Gen::cache`
/// (distinguishing boxed pointer slots from raw slots, and normalizing raw tag bits).
#[inline]
fn same_cache_slot(a: u32, b: u32) -> bool {
    (a & RAW) == (b & RAW) && if a & RAW != 0 { raw_idx(a) == raw_idx(b) } else { a == b }
}

/// Boxed heap cell kind corresponding to a raw slot's tag bits.
fn raw_slot_kind(k: u32) -> u8 {
    if k & RAW_CHAR != 0 {
        CHAR
    } else if k & RAW_DOUBLE != 0 {
        DOUBLE
    } else {
        INT
    }
}

/// Whether an atom is a raw slot (an unboxed number).
fn is_raw(a: &Atom) -> bool {
    matches!(a, Atom::Slot(k) if k & RAW != 0)
}

/// The cell kind of a primitive's raw operands, when they are boxed for the runtime.
fn operand_kind(prim: &str, idx: usize, slot: u32) -> u8 {
    if slot & RAW_DOUBLE != 0 {
        DOUBLE
    } else if slot & RAW_CHAR != 0
        || matches!(prim, "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#" | "ord#")
        || (idx == 2 && prim.strip_prefix("write").and_then(bytes_elem_ops).is_some_and(|op| op.val_kind == CHAR))
    {
        CHAR
    } else {
        INT
    }
}

/// A slot use that stands for every slot (nothing may be cleared).
const ALL_LIVE: u32 = u32::MAX;

/// Marks an `emit_cold_eval_operand` store target as closure field `Free(i)` (`i | STORE_FREE`)
/// rather than a stack slot: the evaluated cell is written back into the closure (slot 0), so
/// later checks of the same captured variable find the direct cell instead of an `IND`.
const STORE_FREE: u32 = 1 << 27;

impl Gen {
    fn new() -> Gen {
        Gen {
            out: String::new(),
            labels: 0,
            con_ids: HashMap::default(),
            con_names: Vec::new(),
            con_raw: HashMap::default(),
            con_tags: HashMap::default(),
            prim_ids: HashMap::default(),
            prim_names: Vec::new(),
            known_globals: Vec::new(),
            global_error_arity: Vec::new(),
            pending: Vec::new(),
            body_names: Vec::new(),
            current_name: String::new(),
            sites: Vec::new(),
            current_self: None,
            self_dead_state_params: 0,
            loop_known_kinds: Vec::new(),
            self_reg_ptr_args: Vec::new(),
            statics: Vec::new(),
            rel_cons: Vec::new(),
            static_cons: HashMap::default(),
            static_cells: HashMap::default(),
            static_addrs: HashMap::default(),
            nullary_cons: HashMap::default(),
            nullary_globals: HashMap::default(),
            static_lit_globals: HashMap::default(),
            fast_checked_slots: Vec::new(),
            cont_reused: false,
            strings: Vec::new(),
            string_pool: HashMap::default(),
            joins: HashMap::default(),
            bool_cells: None,
            fast_done: None,
            slow_only: false,
            raw_dest: None,
            workers: Vec::new(),
            ret_raw: false,
            ret_pair: None,
            live: Vec::new(),
            caf_coll: Vec::new(),
            caf_sets: vec![super::srt::Set::from(Vec::new())],
            caf_ids: HashMap::default(),
            caf_body_ids: Vec::new(),
            caf_rets: Vec::new(),
            caf_body: None,
            caf_body_set: super::srt::Set::from(Vec::new()),
            caf_cont: Vec::new(),
            caf_here: None,
            caf_worker_sets: HashMap::default(),
            join_uses: HashMap::default(),
            cache: Vec::new(),
            raw_uses: HashMap::default(),
            selectors: Vec::new(),
            cur_nslots: 0,
            safe_slots: SafeSlots::ALL,
            known_kind: HashMap::default(),
            known_min: Vec::new(),
            skip_clear_dead: false,
            inline_joins: HashMap::default(),
            fast_slow_used: false,
            fast_raw_reg: None,
            rax_slot: None,
            deferred_rax_slot: None,
            uses_charlike: false,
            uses_intlike: false,
            static_null_addr: None,
            rodata_tables: Vec::new(),
            bss_ptrs: Vec::new(),
            xmm_shadow: Vec::new(),
            cold_out: String::new(),
            unit_mode: false,
            unit_tag: String::new(),
            unit_global_names: Vec::new(),
            unit_nullary_cons: crate::fx::FxHashSet::default(),
            unit_selectors: Vec::new(),
            unit_ret_aliases: Vec::new(),
            unit_lit_aliases: Vec::new(),
            unit_bodies: Vec::new(),
            unit_rets: Vec::new(),
        }
    }

    /// Stores a 64-bit constant word at `off(%rax)`, using a single 32-bit sign-extended
    /// immediate store when the value fits in `0..=i32::MAX` (saving `movabsq` + `%rcx`).
    #[inline]
    fn store_imm_at_rax(&mut self, val: u64, off: usize) {
        if val <= i32::MAX as u64 {
            let _ = writeln!(self.out, "    movq ${val}, {off}(%rax)");
        } else {
            let _ = writeln!(self.out, "    movabsq ${val}, %rcx");
            let _ = writeln!(self.out, "    movq %rcx, {off}(%rax)");
        }
    }

    /// Stores a `CON` object header at `off(%rax)`: uses a single immediate in monolithic mode
    /// or for fixed `RTS_CONS` IDs, and two 32-bit stores with a linker-resolved `hs_c_*` high
    /// half for non-`RTS_CONS` constructors in per-unit mode.
    fn store_con_header_at_rax(&mut self, id: u32, nfields: usize, raw_count: usize, off: usize) {
        if self.unit_mode && (id as usize) >= super::RTS_CONS.len() {
            let lo = CON as u32 | ((nfields as u32) << 8) | ((raw_count as u32) << 24);
            let sym = super::objcache::con_sym(&self.con_names[id as usize]);
            let _ = writeln!(self.out, "    movl ${lo}, {off}(%rax)");
            let _ = writeln!(self.out, "    movl ${sym}, {}(%rax)", off + 4);
        } else {
            self.store_imm_at_rax(con_header(nfields as u64, raw_count as u64, id as u64), off);
        }
    }

    #[inline]
    fn get_known_min(&self, a: &Atom) -> Option<i64> {
        match a {
            Atom::Lit(SLit::Int(v)) => Some(*v),
            Atom::Slot(s) if *s & RAW != 0 && *s & (RAW_CHAR | RAW_DOUBLE) == 0 => {
                let idx = raw_idx(*s);
                self.known_min.iter().find(|&&(k, _)| k == idx).map(|&(_, v)| v)
            }
            _ => None,
        }
    }

    #[inline]
    fn set_known_min(&mut self, slot: u32, min_val: Option<i64>) {
        if slot & RAW == 0 {
            return;
        }
        let idx = raw_idx(slot);
        self.known_min.retain(|&(k, _)| k != idx);
        if let Some(v) = min_val {
            if slot & (RAW_CHAR | RAW_DOUBLE) == 0 {
                self.known_min.push((idx, v));
            }
        }
    }

    #[inline]
    fn tighten_known_min(&mut self, slot: u32, min_val: i64) {
        if slot & RAW == 0 || slot & (RAW_CHAR | RAW_DOUBLE) != 0 {
            return;
        }
        let idx = raw_idx(slot);
        if let Some((_, cur)) = self.known_min.iter_mut().find(|(k, _)| *k == idx) {
            if min_val > *cur {
                *cur = min_val;
            }
        } else {
            self.known_min.push((idx, min_val));
        }
    }

    /// Resolves a direct literal or a top-level constant scalar literal global (e.g. `delta = 3`).
    #[inline]
    fn atom_lit<'a>(&'a self, a: &'a Atom) -> Option<&'a SLit> {
        match a {
            Atom::Lit(l) => Some(l),
            Atom::Global(g) => self.static_lit_globals.get(g),
            _ => None,
        }
    }

    /// Whether `e` unconditionally diverges via a pattern failure, `raise#`, or saturated call to
    /// a known error function (`error`, `indexError`, `patError`, etc.).
    fn is_cold_error(&self, e: &SExpr) -> bool {
        match e {
            SExpr::Fail(_) => true,
            SExpr::Prim(p, args) => p == "raise#" && args.len() == 1,
            SExpr::Atom(Atom::Global(g)) => {
                self.global_error_arity.get(*g as usize).and_then(|x| *x) == Some(0)
            }
            SExpr::App(Atom::Global(g), args) | SExpr::CallWorker(g, args) => self
                .global_error_arity
                .get(*g as usize)
                .and_then(|x| *x)
                .is_some_and(|min| args.len() >= min),
            SExpr::Let(_, body) | SExpr::Join(_, _, _, body) => self.is_cold_error(body),
            SExpr::Case(scrut, _, alts) => {
                self.is_cold_error(scrut)
                    || (!alts.is_empty()
                        && alts.iter().all(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                self.is_cold_error(b)
                            }
                        }))
            }
            _ => false,
        }
    }

    /// Emits cold assembly (GC/yield/slow/failure paths) into a separate buffer appended after
    /// the enclosing closure's hot body. Safe to nest: inner cold blocks append first, and
    /// per-path codegen state (`safe_slots`, `cache`, `known_kind`) is isolated from the hot path.
    fn emit_cold(&mut self, f: impl FnOnce(&mut Self)) {
        let saved = std::mem::take(&mut self.out);
        let saved_safe = self.safe_slots;
        let saved_cache = self.cache.clone();
        let saved_kind = self.known_kind.clone();
        let saved_xmm = std::mem::take(&mut self.xmm_shadow);
        f(self);
        self.safe_slots = saved_safe;
        self.cache = saved_cache;
        self.known_kind = saved_kind;
        self.xmm_shadow = saved_xmm;
        let chunk = std::mem::replace(&mut self.out, saved);
        self.cold_out.push_str(&chunk);
    }

    /// The write barrier after storing pointer `val` into heap object `obj` (registers): an
    /// object outside the nursery is checked out of line (`hsc_wb_slow`, which preserves every
    /// register) and remembered when `val` is in the nursery.
    fn write_barrier(&mut self, obj: &str, val: &str) {
        let old = self.label("barold");
        let done = self.label("bark");
        let scratch = ["%rdx", "%rax", "%rcx"]
            .into_iter()
            .find(|&r| r != obj && r != val)
            .expect("scratch reg for write_barrier");
        let _ = writeln!(self.out, "    movq {obj}, {scratch}");
        let _ = writeln!(self.out, "    subq {}(%rbx), {scratch}", mach::NURSERY_LO);
        let _ = writeln!(self.out, "    cmpq {}(%rbx), {scratch}", mach::NURSERY_LEN);
        let _ = writeln!(self.out, "    jae {old}");
        self.put_label(&done);
        let (obj, val) = (obj.to_string(), val.to_string());
        self.emit_cold(|g| {
            g.put_label(&old);
            // `hsc_wb_slow` takes the object in %rax and the pointer in %rcx.
            if obj == "%rax" && val == "%rcx" {
                g.emit("call hsc_wb_slow");
            } else {
                g.emit("pushq %rax");
                g.emit("pushq %rcx");
                g.emit(&format!("pushq {obj}"));
                g.emit(&format!("pushq {val}"));
                g.emit("popq %rcx");
                g.emit("popq %rax");
                g.emit("call hsc_wb_slow");
                g.emit("popq %rcx");
                g.emit("popq %rax");
            }
            let _ = writeln!(g.out, "    jmp {done}");
        });
    }

    /// Fast tag-only WHNF check for statically-typed primop operands (`INT`, `CHAR`, `DOUBLE`,
    /// `REF`, `ARRAY`, `BYTES`, `ADDR`): tag `0` (THUNK/IND/null) jumps to `eval_lbl`; non-zero
    /// tag falls straight through with zero memory loads (1 macro-fused uop on x86-64).
    fn emit_whnf_tag_check(&mut self, reg: &str, eval_lbl: &str) {
        let _ = writeln!(self.out, "    testb $7, {}", byte_reg(reg));
        let _ = writeln!(self.out, "    jz {eval_lbl}");
    }

    /// Checks that `reg` holds a tag-1 WHNF cell of `in_kind`, preserving `reg` unchanged.
    /// Uses `%rdx` when `reg == "%rax"` and `%rax` otherwise (never clobbers `%rcx` or cache regs).
    /// Jumps to `eval_lbl` if `(reg & 7) != 1`, and to `slow_lbl` if tag is 1 but kind != `in_kind`.
    fn emit_tag1_kind_check(&mut self, reg: &str, in_kind: u8, eval_lbl: &str, slow_lbl: &str) {
        let tmp = if reg == "%rax" { "%rdx" } else { "%rax" };
        let tmp_b = byte_reg(tmp);
        let _ = writeln!(self.out, "    leaq -1({reg}), {tmp}");
        let _ = writeln!(self.out, "    testb $7, {tmp_b}");
        let _ = writeln!(self.out, "    jnz {eval_lbl}");
        let _ = writeln!(self.out, "    cmpb ${in_kind}, ({tmp})");
        let _ = writeln!(self.out, "    jne {slow_lbl}");
    }

    /// Emits out-of-line IND-chasing and native `THUNK` evaluation (via `hsc_eval`) for a boxed
    /// operand currently in `reg` (one of `%rax`, `%rcx`, `%rdx`, or a cache reg). On success, `reg`
    /// holds the verified tagged `in_kind` heap cell (and if `store_slot` is `Some(s)`, the cell is
    /// written back to slot `s`) before jumping to `got_lbl`. When `preserve_rcx` is true, `%rcx`
    /// (holding an unboxed 64-bit value) is saved as an extra raw word in the `frame::BODY` stack
    /// frame across `hsc_eval` and restored on return.
    #[allow(clippy::too_many_arguments)]
    fn emit_cold_eval_operand(
        &mut self,
        eval_lbl: &str,
        got_lbl: &str,
        slow_lbl: &str,
        reg: &str,
        in_kind: u8,
        store_slot: Option<u32>,
        preserve_rcx: bool,
        cached: &[Cached],
        safe_snap: SafeSlots,
        p: Pos,
    ) {
        debug_assert!(!preserve_rcx || reg != "%rcx");
        let ind_lbl = self.label("opind");
        let chk_thk = self.label("opthk");
        let ret_lbl = self.label("opret");
        let base_size = if p.pushed == 0 { p.f.size_word() } else { 0 };
        let frame_size = if preserve_rcx {
            (frame::words(base_size) + 1) | ((frame::raw(base_size) + 1) << 32)
        } else {
            base_size
        };
        let cached = cached.to_vec();
        let reg_b = byte_reg(reg);
        self.emit_cold(|g| {
            g.safe_slots = safe_snap;
            g.put_label(eval_lbl);
            let _ = writeln!(g.out, "    testq {reg}, {reg}");
            let _ = writeln!(g.out, "    je {slow_lbl}");
            let _ = writeln!(g.out, "    testb $7, {reg_b}");
            let _ = writeln!(g.out, "    jnz {slow_lbl}");
            g.put_label(&ind_lbl);
            let _ = writeln!(g.out, "    cmpb ${IND}, ({reg})");
            let _ = writeln!(g.out, "    jne {chk_thk}");
            let _ = writeln!(g.out, "    movq 8({reg}), {reg}");
            let _ = writeln!(g.out, "    testq {reg}, {reg}");
            let _ = writeln!(g.out, "    je {slow_lbl}");
            let _ = writeln!(g.out, "    testb $7, {reg_b}");
            let _ = writeln!(g.out, "    jz {ind_lbl}");
            g.emit_tag1_kind_check(reg, in_kind, slow_lbl, slow_lbl);
            if let Some(i) = store_slot.filter(|s| s & STORE_FREE != 0).map(|s| s & !STORE_FREE) {
                // `%r14` is free here: the THUNK path below clobbers it too. The closure may be
                // old (promoted while it runs): the write barrier.
                let _ = writeln!(g.out, "    movq {}(%rbp), %r14", p.slot_off(0));
                let _ = writeln!(g.out, "    movq {reg}, {}(%r14)", 8 * (2 + i as i64));
                g.write_barrier("%r14", reg);
            } else if let Some(s) = store_slot {
                let _ = writeln!(g.out, "    movq {reg}, {}(%rbp)", p.slot_off(s));
                if let Some(c) = cached.iter().find(|c| c.slot == s && c.reg != reg) {
                    let _ = writeln!(g.out, "    movq {reg}, {}", c.reg);
                }
            }
            let _ = writeln!(g.out, "    jmp {got_lbl}");
            g.put_label(&chk_thk);
            let _ = writeln!(g.out, "    cmpb ${THUNK}, ({reg})");
            let _ = writeln!(g.out, "    jne {slow_lbl}");
            g.save_cache(&cached, p);
            g.zero_unsafe_slots(p, false);
            let _ = writeln!(g.out, "    movq {reg}, %r14");
            if preserve_rcx {
                g.emit("subq $16, %rbp");
                g.emit("movq %rcx, 8(%rbp)");
            } else {
                g.emit("subq $8, %rbp");
            }
            let _ = writeln!(g.out, "    leaq {ret_lbl}(%rip), %rcx");
            g.emit("movq %rcx, (%rbp)");
            g.emit("jmp hsc_enter_thunk");
            let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, frame_size);
            g.caf_ret_here(&ret_lbl);
            g.put_label(&ret_lbl);
            if preserve_rcx {
                g.emit("movq 8(%rbp), %rcx");
                g.emit("addq $16, %rbp");
            } else {
                g.emit("addq $8, %rbp");
            }
            g.reload_cache(&cached, p);
            g.emit_tag1_kind_check("%r14", in_kind, slow_lbl, slow_lbl);
            let _ = writeln!(g.out, "    movq %r14, {reg}");
            if let Some(i) = store_slot.filter(|s| s & STORE_FREE != 0).map(|s| s & !STORE_FREE) {
                // The closure slot may have been cleared as dead before the call.
                let skip = g.label("nofree");
                let _ = writeln!(g.out, "    movq {}(%rbp), {reg}", p.slot_off(0));
                let _ = writeln!(g.out, "    testq {reg}, {reg}");
                let _ = writeln!(g.out, "    je {skip}");
                let _ = writeln!(g.out, "    movq %r14, {}({reg})", 8 * (2 + i as i64));
                g.write_barrier(reg, "%r14");
                g.put_label(&skip);
                let _ = writeln!(g.out, "    movq %r14, {reg}");
            } else if let Some(s) = store_slot {
                let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(s));
                if let Some(c) = cached.iter().find(|c| c.slot == s && c.reg != reg) {
                    let _ = writeln!(g.out, "    movq %r14, {}", c.reg);
                }
            }
            let _ = writeln!(g.out, "    jmp {got_lbl}");
        });
    }

    #[inline]
    fn next_id(&mut self) -> u64 {
        self.labels += 1;
        self.labels
    }

    fn label(&mut self, prefix: &str) -> String {
        let id = self.next_id();
        format!(".L{prefix}{id}")
    }

    fn con_id(&mut self, name: &str) -> u32 {
        if let Some(&i) = self.con_ids.get(name) {
            return i;
        }
        let i = self.con_names.len() as u32;
        self.con_names.push(name.to_string());
        self.con_ids.insert(name.to_string(), i);
        i
    }

    /// Immediate operand for a constructor ID: numeric in monolithic mode or for fixed `RTS_CONS`,
    /// or a linker-resolved `hs_c_*` absolute symbol in per-unit mode.
    fn con_id_imm(&mut self, name: &str) -> String {
        let id = self.con_id(name);
        if self.unit_mode && (id as usize) >= super::RTS_CONS.len() {
            super::objcache::con_sym(name)
        } else {
            id.to_string()
        }
    }

    fn prim_id(&mut self, name: &str) -> u32 {
        if let Some(&i) = self.prim_ids.get(name) {
            return i;
        }
        let i = self.prim_names.len() as u32;
        self.prim_names.push(name.to_string());
        self.prim_ids.insert(name.to_string(), i);
        i
    }

    /// Immediate operand for a primitive ID: numeric in monolithic mode, or `hs_p_*` in per-unit mode.
    fn prim_id_imm(&mut self, name: &str) -> String {
        let id = self.prim_id(name);
        if self.unit_mode {
            super::objcache::prim_sym(name)
        } else {
            id.to_string()
        }
    }

    /// Loads global `g`'s live closure slot into `reg`: single RIP-relative load in unit mode,
    /// or indexed load from `m.globals` in monolithic mode.
    fn emit_load_global(&mut self, g: u32, reg: &str) {
        if self.unit_mode {
            let sym = super::objcache::slot_sym(&self.unit_global_names[g as usize]);
            let _ = writeln!(self.out, "    movq {sym}(%rip), {reg}");
        } else {
            let _ = writeln!(self.out, "    movq {}(%rbx), {reg}", mach::GLOBALS);
            let _ = writeln!(self.out, "    movq {}({reg}), {reg}", 8 * g as i64);
        }
    }

    fn emit(&mut self, line: &str) {
        if line.starts_with("call ") {
            self.xmm_shadow.clear();
        }
        self.out.push_str("    ");
        self.out.push_str(line);
        self.out.push('\n');
    }

    fn put_label(&mut self, l: &str) {
        self.xmm_shadow.clear();
        if self.unit_mode && l.starts_with("hs_") {
            self.out.push_str("    .globl ");
            self.out.push_str(l);
            self.out.push('\n');
        }
        self.out.push_str(l);
        self.out.push_str(":\n");
    }

    /// The id of a set of collectable globals in the program's tables.
    fn caf_id(&mut self, set: &super::srt::Set) -> u32 {
        if set.is_empty() {
            return 0;
        }
        if let Some(&id) = self.caf_ids.get(set) {
            return id;
        }
        let id = self.caf_sets.len() as u32;
        self.caf_sets.push(set.clone());
        self.caf_ids.insert(set.clone(), id);
        id
    }

    /// What the code after a return to a case with alternatives `alts` may load: theirs, and
    /// what follows the enclosing scrutinees being generated.
    fn caf_after(&mut self, alts: &[SAlt]) -> super::srt::Set {
        let coll = &self.caf_coll;
        let Some(body) = self.caf_body.as_mut() else { return self.caf_body_set.clone() };
        let own = body.alts(alts, coll);
        match self.caf_cont.last() {
            Some(outer) if !outer.is_empty() => super::srt::union(&own, outer).into(),
            _ => own,
        }
    }

    /// A scrutinee of a case with alternatives `alts` is being generated (see `live`).
    fn caf_push(&mut self, alts: &[SAlt]) {
        let set = self.caf_after(alts);
        self.caf_cont.push(set);
    }

    fn caf_pop(&mut self) {
        self.caf_cont.pop();
    }

    /// After a call to the runtime: the address it returns to gets the table of the expression
    /// being generated (`caf_here`), when smaller than its body's.
    fn caf_resume(&mut self) {
        let Some(set) = self.caf_here.clone() else { return };
        if set.len() < self.caf_body_set.len() {
            if self.unit_mode {
                let n = self.next_id();
                let sym = format!("hs_k_{}_{n}", self.unit_tag);
                self.put_label(&sym);
                let body_idx = self.unit_bodies.len() as u32;
                self.unit_rets.push((sym, body_idx, set.to_vec()));
            } else {
                let l = self.label("r");
                self.put_label(&l);
                let id = self.caf_id(&set);
                self.caf_rets.push((l, id));
            }
        }
    }

    /// A return point whose continuation is the rest of the expression being generated.
    fn caf_ret_here(&mut self, cont: &str) {
        let Some(set) = self.caf_here.clone() else { return };
        if set.len() < self.caf_body_set.len() {
            if self.unit_mode {
                let n = self.next_id();
                let sym = format!("hs_k_{}_{n}", self.unit_tag);
                self.unit_ret_aliases.push((sym.clone(), cont.to_string()));
                let body_idx = self.unit_bodies.len() as u32;
                self.unit_rets.push((sym, body_idx, set.to_vec()));
            } else {
                let id = self.caf_id(&set);
                self.caf_rets.push((cont.to_string(), id));
            }
        }
    }

    /// The return point `cont` of a case with alternatives `alts`: its table, when smaller than
    /// its body's (a return address not listed uses its body's).
    fn caf_ret(&mut self, cont: &str, alts: &[SAlt]) {
        let set = self.caf_after(alts);
        if set.len() < self.caf_body_set.len() {
            if self.unit_mode {
                let n = self.next_id();
                let sym = format!("hs_k_{}_{n}", self.unit_tag);
                self.unit_ret_aliases.push((sym.clone(), cont.to_string()));
                let body_idx = self.unit_bodies.len() as u32;
                self.unit_rets.push((sym, body_idx, set.to_vec()));
            } else {
                let id = self.caf_id(&set);
                self.caf_rets.push((cont.to_string(), id));
            }
        }
    }

    /// Generates the assembly of a whole program.
    pub fn program(prog: &SProgram) -> String {
        let mut g = Gen::new();
        g.con_raw = prog.con_raw.clone();
        g.con_tags = prog.con_tags.clone();
        g.out.reserve((prog.globals.len() * 1024).max(65536));
        for c in super::RTS_CONS {
            g.con_id(c);
        }
        let used_workers = collect_called_workers(prog);
        let can_reg_ptr = |c: &SClosure| -> bool {
            !c.uses_closure
                && c.arity >= 1
                && c.raw_args.iter().all(|(a, _)| *a == 0)
                && c.raw_free.is_empty()
                && c.raw_args.len() + c.arity as usize <= CACHE_REGS.len()
                && c.nslots <= 64
        };
        let mut global_labels = Vec::with_capacity(prog.globals.len());
        for (gi, gl) in prog.globals.iter().enumerate() {
            let l = g.label("g");
            global_labels.push(l.clone());
            // Register every entry before emitting bodies, including forward/mutual calls.
            let arity = if gl.closure.captures.is_empty() { gl.closure.arity } else { 0 };
            let fast_lbl = (arity > 0 && can_reg_ptr(&gl.closure)).then(|| g.label("rf"));
            g.known_globals.push((arity, l.clone(), gl.closure.uses_closure, fast_lbl.clone()));
            g.global_error_arity.push(crate::core::simplify::diverging_error_arity(&gl.name));
            if gl.closure.arity == 0 && gl.closure.captures.is_empty() {
                match &gl.closure.body {
                    SExpr::Con(name, args) if args.is_empty() => {
                        let id = g.con_id(name);
                        let lbl = g.nullary_con(id);
                        g.nullary_globals.insert(gi as u32, lbl);
                    }
                    SExpr::Atom(Atom::Lit(l)) => {
                        if let Some(lbl) = g.static_literal_label(l) {
                            g.nullary_globals.insert(gi as u32, lbl);
                            if matches!(l, SLit::Int(_) | SLit::Char(_) | SLit::Double(_)) {
                                g.static_lit_globals.insert(gi as u32, l.clone());
                            }
                        }
                    }
                    _ => {}
                }
            }
            let reg_mode = match fast_lbl {
                Some(fl) => RegPtrMode::GlobalDual(fl),
                None => RegPtrMode::None,
            };
            g.pending.push((l, gl.closure.clone(), gl.name.clone(), reg_mode));
            let worker = if used_workers.contains(&(gi as u32)) {
                gl.worker.as_ref().map(|(c, raw)| {
                    let wl = g.label("w");
                    let reg_ptrs = can_reg_ptr(c);
                    let w_mode = if reg_ptrs { RegPtrMode::WorkerDirect } else { RegPtrMode::None };
                    g.pending.push((wl.clone(), c.clone(), format!("{}/worker", gl.name), w_mode));
                    WorkerInfo {
                        label: wl,
                        raw: raw.clone(),
                        ret_raw: c.ret_raw,
                        ret_pair: c.ret_pair,
                        uses_closure: c.uses_closure,
                        reg_ptrs,
                    }
                })
            } else {
                None
            };
            g.workers.push(worker);
        }
        // Propagate static WHNF cells and known global function entries through zero-arity global
        // aliases (e.g. `$fMonoidAll = True`, `toUpper = toSimpleUpperCase`).
        loop {
            let mut changed = false;
            for (gi, gl) in prog.globals.iter().enumerate() {
                let key = gi as u32;
                if gl.closure.arity == 0 && gl.closure.captures.is_empty() {
                    if let SExpr::Atom(Atom::Global(target)) = &gl.closure.body {
                        if !g.nullary_globals.contains_key(&key) {
                            if let Some(lbl) = g.nullary_globals.get(target).cloned() {
                                g.nullary_globals.insert(key, lbl);
                                changed = true;
                            }
                        }
                        if !g.static_lit_globals.contains_key(&key) {
                            if let Some(lit) = g.static_lit_globals.get(target).cloned() {
                                g.static_lit_globals.insert(key, lit);
                                changed = true;
                            }
                        }
                        if g.known_globals[gi].0 == 0 {
                            let info = g.known_globals[*target as usize].clone();
                            if info.0 > 0 && !info.2 {
                                g.known_globals[gi] = info;
                                changed = true;
                            }
                        }
                        if g.global_error_arity[gi].is_none() {
                            if let Some(min) = g.global_error_arity[*target as usize] {
                                g.global_error_arity[gi] = Some(min);
                                changed = true;
                            }
                        }
                    }
                }
            }
            if !changed {
                break;
            }
        }
        // Static reference tables: which globals are collectable, and each global's worker set.
        {
            let permanent: Vec<u32> = super::runtime_globals(&prog.index).into_iter().map(|(_, i)| i).collect();
            let nullary = &g.nullary_globals;
            g.caf_coll = super::srt::collectable(prog, |gi| nullary.contains_key(&gi), &permanent);
            for (gi, gl) in prog.globals.iter().enumerate() {
                if let (Some((w, _)), Some(_)) = (&gl.worker, &g.workers[gi]) {
                    let (_, set) = super::srt::BodySrt::new(w, &g.caf_coll);
                    if !set.is_empty() {
                        g.caf_worker_sets.insert(global_labels[gi].clone(), set);
                    }
                }
            }
        }
        g.out.push_str("    .text\n");
        if std::env::var_os("HSC_DEBUG").is_some() {
            // Each runtime routine (a `hsc_` label) gets a type and size, for profilers.
            let mut current: Option<&str> = None;
            for line in RUNTIME_ASM.lines() {
                if let Some(name) = line.strip_suffix(':').filter(|n| n.starts_with("hsc_") && !n.contains(' ')) {
                    if let Some(prev) = current {
                        let _ = writeln!(g.out, "    .size {prev}, .-{prev}");
                    }
                    let _ = writeln!(g.out, "    .type {name}, @function");
                    current = Some(name);
                }
                g.out.push_str(line);
                g.out.push('\n');
            }
            if let Some(prev) = current {
                let _ = writeln!(g.out, "    .size {prev}, .-{prev}");
            }
        } else {
            g.out.push_str(RUNTIME_ASM);
        }
        // HSC_DEBUG: every body also gets a symbol named after its binding, for profilers.
        let symbols = std::env::var_os("HSC_DEBUG").is_some();
        let mut n = 0usize;
        while let Some((label, c, name, reg_mode)) = g.pending.pop() {
            if !c.raw_args.is_empty() {
                g.emit(".p2align 4");
            }
            let symbol = symbols.then(|| {
                n += 1;
                let clean: String = name.chars().map(|ch| if ch.is_ascii_alphanumeric() { ch } else { '_' }).collect();
                let sym = format!("hs_{clean}_{n}");
                let _ = writeln!(g.out, "    .type {sym}, @function\n{sym}:");
                sym
            });
            g.body_names.push((label.clone(), name.clone()));
            g.closure_code_with(&label, &c, &name, reg_mode);
            let set = g.caf_body_set.clone();
            let id = g.caf_id(&set);
            g.caf_body_ids.push(id);
            if let Some(sym) = symbol {
                let _ = writeln!(g.out, "    .size {sym}, .-{sym}");
            }
        }
        // The end of the bodies' code (a code address at or past it belongs to no body).
        g.out.push_str("hsc_code_end:\n");
        // Immutable tables in .rodata using 32-bit relative offsets (zero dynamic relocations).
        g.out.push_str("    .section .rodata\n    .p2align 3\n");
        g.out.push_str("hsc_globals:\n");
        for (gl, l) in prog.globals.iter().zip(&global_labels) {
            let kind = if gl.closure.arity > 0 { gl.closure.arity as i32 } else { -1 };
            let _ = writeln!(g.out, "    .long {kind}, {l} - hsc_globals");
        }
        if g.uses_charlike {
            let char_hdr = header(CHAR, 1, 0);
            g.out.push_str("    .p2align 3\nhsc_charlike:\n");
            for code in 0..256u64 {
                let _ = writeln!(g.out, "    .quad {char_hdr}, {code}");
            }
        }
        if g.uses_intlike {
            let int_hdr = header(INT, 1, 0);
            g.out.push_str("    .p2align 3\nhsc_intlike:\n");
            for val in INTLIKE_LO..=INTLIKE_HI {
                let _ = writeln!(g.out, "    .quad {int_hdr}, {}", val as u64);
            }
        }
        for (tbl, entries) in std::mem::take(&mut g.rodata_tables) {
            let _ = writeln!(g.out, "    .p2align 2\n{tbl}:");
            for entry in entries {
                let _ = writeln!(g.out, "    .long {entry}");
            }
        }

        // Partition static cells: pure integer-payload cells go in .rodata (zero relocations);
        // pointer-payload cells (static IS boxes) go in .data.rel.ro.
        let statics = std::mem::take(&mut g.statics);
        let mut rel_statics = Vec::new();
        g.out.push_str("    .p2align 3\n");
        for (l, h, w) in statics {
            if w.starts_with('.') {
                rel_statics.push((l, h, w));
            } else {
                let _ = writeln!(g.out, "{l}:\n    .quad {h}, {w}");
            }
        }
        for (l, bytes) in std::mem::take(&mut g.strings) {
            let _ = writeln!(g.out, "{l}:");
            if !bytes.is_empty() {
                g.out.push_str("    .ascii \"");
                escape_bytes(&bytes, &mut g.out);
                g.out.push_str("\"\n");
            }
        }
        let cons = std::mem::take(&mut g.con_names);
        g.out.push_str("    .p2align 2\nhsc_con_names:\n");
        let mut off = cons.len() * 8;
        for n in &cons {
            let _ = writeln!(g.out, "    .long {off}, {}", n.len());
            off += n.len();
        }
        for n in &cons {
            if !n.is_empty() {
                let _ = writeln!(g.out, "    .ascii \"{}\"", escape(n));
            }
        }
        g.out.push_str("hsc_con_tags:\n");
        for chunk in cons.chunks(32) {
            let row: Vec<String> = chunk.iter().map(|n| g.con_tag(n).to_string()).collect();
            let _ = writeln!(g.out, "    .byte {}", row.join(", "));
        }
        let prims = std::mem::take(&mut g.prim_names);
        g.out.push_str("    .p2align 2\nhsc_prim_names:\n");
        let mut off = prims.len() * 8;
        for n in &prims {
            let _ = writeln!(g.out, "    .long {off}, {}", n.len());
            off += n.len();
        }
        for n in &prims {
            if !n.is_empty() {
                let _ = writeln!(g.out, "    .ascii \"{}\"", escape(n));
            }
        }
        // The body table: entry addresses in increasing order, with their names (for diagnostics).
        // Each row is [code_off: i32, name_off: u32, name_len: u32] relative to `hsc_body_table`.
        g.out.push_str("    .p2align 2\n    .globl hsc_body_table\nhsc_body_table:\n");
        let bodies = std::mem::take(&mut g.body_names);
        let bodies_count = bodies.len();
        let mut off = bodies_count * 12;
        for (l, n) in &bodies {
            let _ = writeln!(g.out, "    .long {l} - hsc_body_table, {off}, {}", n.len());
            off += n.len();
        }
        for (_, n) in &bodies {
            if !n.is_empty() {
                let _ = writeln!(g.out, "    .ascii \"{}\"", escape(n));
            }
        }
        let _ = writeln!(g.out, "    .p2align 3\n    .globl hsc_nbodies\nhsc_nbodies:\n    .quad {bodies_count}");
        // HSC_ALLOC_SITES: the counted allocation sites, [count, then (name pointer, length) each],
        // and their counters (found by name at exit, `machine::alloc_census`).
        let sites = std::mem::take(&mut g.sites);
        if !sites.is_empty() {
            let _ = writeln!(g.out, "    .pushsection .data.rel.ro,\"aw\",@progbits\n    .p2align 3\n    .globl hsc_site_table\nhsc_site_table:\n    .quad {}", sites.len());
            for (i, n) in sites.iter().enumerate() {
                let _ = writeln!(g.out, "    .quad hsc_site_name{i}, {}", n.len());
            }
            for (i, n) in sites.iter().enumerate() {
                let _ = writeln!(g.out, "hsc_site_name{i}:\n    .ascii \"{}\"", escape(n));
            }
            g.out.push_str("    .popsection\n");
            let _ = writeln!(g.out, "    .pushsection .bss\n    .p2align 3\n    .globl hsc_site_counts\nhsc_site_counts:\n    .zero {n}\n    .globl hsc_site_upd\nhsc_site_upd:\n    .zero {n}\n    .popsection", n = 8 * sites.len());
        }
        // The bindings the runtime uses: [name_off: u32, name_len: u32, global_idx: u32].
        let rts: Vec<(&str, u32)> =
            super::runtime_globals(&prog.index);
        g.out.push_str("    .p2align 2\nhsc_rts_globals:\n");
        let mut off = rts.len() * 12;
        for (n, idx) in &rts {
            let _ = writeln!(g.out, "    .long {off}, {}, {idx}", n.len());
            off += n.len();
        }
        for (n, _) in &rts {
            if !n.is_empty() {
                let _ = writeln!(g.out, "    .ascii \"{}\"", escape(n));
            }
        }
        // Static reference tables (`machine::caf`): the sets as (offset, length) into the pool of
        // global indices; each body's set id (in body-table order); the return points with a
        // smaller set than their body's, as (code_off: i32 relative to `hsc_caf_rets`, set id);
        // and a bitmap of the collectable globals.
        let caf_sets = std::mem::take(&mut g.caf_sets);
        g.out.push_str("    .p2align 2\nhsc_caf_pool:\n");
        for set in &caf_sets {
            for chunk in set.chunks(16) {
                let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
                let _ = writeln!(g.out, "    .long {}", row.join(", "));
            }
        }
        g.out.push_str("    .p2align 2\nhsc_caf_sets:\n");
        let mut off = 0usize;
        for set in &caf_sets {
            let _ = writeln!(g.out, "    .long {off}, {}", set.len());
            off += set.len();
        }
        g.out.push_str("    .p2align 2\nhsc_caf_body:\n");
        let caf_body = std::mem::take(&mut g.caf_body_ids);
        assert_eq!(caf_body.len(), bodies_count, "internal: a body without its table");
        for chunk in caf_body.chunks(16) {
            let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
            let _ = writeln!(g.out, "    .long {}", row.join(", "));
        }
        g.out.push_str("    .p2align 2\nhsc_caf_rets:\n");
        let caf_rets = std::mem::take(&mut g.caf_rets);
        for (l, id) in &caf_rets {
            let _ = writeln!(g.out, "    .long {l} - hsc_caf_rets, {id}");
        }
        g.out.push_str("hsc_caf_coll:\n");
        for chunk in g.caf_coll.chunks(8 * 32) {
            let row: Vec<String> = chunk
                .chunks(8)
                .map(|bits| bits.iter().enumerate().fold(0u8, |b, (i, &on)| b | ((on as u8) << i)).to_string())
                .collect();
            let _ = writeln!(g.out, "    .byte {}", row.join(", "));
        }
        // Selector thunks: [code_off: i32, con_id: u32, field_word: u32] relative to `hsc_selectors`.
        let selectors = std::mem::take(&mut g.selectors);
        g.out.push_str("    .p2align 2\nhsc_selectors:\n");
        for (l, con_id, field_word) in &selectors {
            let _ = writeln!(g.out, "    .long {l} - hsc_selectors, {con_id}, {field_word}");
        }
        g.out.push_str("    .section .data.rel.ro,\"aw\",@progbits\n    .p2align 3\n");
        for (l, h, w) in rel_statics {
            let _ = writeln!(g.out, "{l}:\n    .quad {h}, {w}");
        }
        for (l, h, fields) in std::mem::take(&mut g.rel_cons) {
            match h {
                StaticConHdr::Raw(raw) => {
                    let _ = write!(g.out, "{l}:\n    .quad {raw}");
                    for f in fields {
                        let _ = write!(g.out, ", {f}");
                    }
                    g.out.push('\n');
                }
                StaticConHdr::Sym { lo32, hi_sym } => {
                    let _ = writeln!(g.out, "{l}:\n    .long {lo32}, {hi_sym}");
                    if !fields.is_empty() {
                        let _ = writeln!(g.out, "    .quad {}", fields.join(", "));
                    }
                }
            }
        }
        let main_index = prog.index.get("hsc$main")
            .or_else(|| prog.index.get(crate::core::MAIN_ENTRY))
            .or_else(|| prog.index.get("Main.main")).copied().unwrap_or(0);
        // The table the runtime reads (`machine::entry::NativeTable`).
        let _ = writeln!(
            g.out,
            "    .globl hsc_table\nhsc_table:\n    .quad hsc_globals, {}, hsc_con_names, {}, hsc_prim_names, {}, {}, hsc_body_table, {}, hsc_rts_globals, {}, hsc_selectors, {}, hsc_caf_pool, hsc_caf_sets, {}, hsc_caf_body, hsc_caf_rets, {}, hsc_caf_coll, hsc_code_end, 0, hsc_con_tags",
            prog.globals.len(),
            cons.len(),
            prims.len(),
            main_index,
            bodies_count,
            rts.len(),
            selectors.len(),
            caf_sets.len(),
            caf_rets.len()
        );
        g.out.push_str("    .section .note.GNU-stack,\"\",@progbits\n");
        g.out
    }

    /// Pure structural check for a single-capture selector thunk (`case Free(0) of Con [.., f_i, ..] -> f_i`).
    fn selector_match(c: &SClosure) -> Option<(&str, u32)> {
        if c.arity != 0 || c.captures.len() != 1 || c.raw_captures != 0 {
            return None;
        }
        let SExpr::Case(scrut, bslot, alts) = &c.body else {
            return None;
        };
        if *bslot & RAW != 0 || !matches!(scrut.as_ref(), SExpr::Atom(Atom::Free(0))) {
            return None;
        }
        let mut found: Option<(&str, u32)> = None;
        for alt in alts {
            match alt {
                SAlt::Con(con, fields, SExpr::Atom(Atom::Slot(s))) if *s & RAW == 0 => {
                    if let Some(pos) = fields.iter().position(|f| *f == *s) {
                        if found.is_some() {
                            return None;
                        }
                        found = Some((con.as_str(), (pos + 1) as u32));
                    }
                }
                SAlt::Default(_) => break,
                _ => {}
            }
        }
        found
    }

    /// Recognises a single-capture selector thunk (`case Free(0) of Con [.., f_i, ..] -> f_i`)
    /// so the garbage collector can short-circuit it when `Free(0)` is already evaluated.
    /// Returns `(con_name, con_id_imm, field_word)` (plus numeric `con_id` for monolithic mode).
    fn selector_info(&mut self, c: &SClosure) -> Option<(String, u32, String, u32)> {
        let (con, field_word) = Self::selector_match(c)?;
        let con_name = con.to_string();
        let con_id = self.con_id(&con_name);
        let con_imm = self.con_id_imm(&con_name);
        Some((con_name, con_id, con_imm, field_word))
    }

    /// Marks local pointer slot `k` as holding 0 or a valid heap pointer on the current path.
    #[inline]
    fn mark_slot_safe(&mut self, k: u32) {
        if k != UNUSED_SLOT && k & RAW == 0 && k < SAFE_SLOTS_MAX {
            self.safe_slots.set(k);
        }
    }

    /// Emits a jump to `hsc_apply_1` / `hsc_apply_2` (specialized fast entries) or generic
    /// `hsc_apply` with `%ecx = nargs`.
    fn emit_apply(&mut self, nargs: i64) {
        match nargs {
            1 => self.emit("jmp hsc_apply_1"),
            2 => self.emit("jmp hsc_apply_2"),
            n => {
                let _ = writeln!(self.out, "    movl ${n}, %ecx");
                self.emit("jmp hsc_apply");
            }
        }
    }

    /// Zeroes `count` contiguous 8-byte stack slots starting at `start_off(%rbp)` without
    /// clobbering any general-purpose register.
    fn emit_zero_slot_range(&mut self, start_off: i64, count: u32) {
        if count <= 8 {
            for i in 0..count as i64 {
                let _ = writeln!(self.out, "    movq $0, {}(%rbp)", start_off + 8 * i);
            }
            return;
        }
        let lbl = self.label("zlp");
        self.emit("pushq %rax");
        self.emit("pushq %rcx");
        if start_off == 0 {
            self.emit("movq %rbp, %rax");
        } else {
            let _ = writeln!(self.out, "    leaq {start_off}(%rbp), %rax");
        }
        let _ = writeln!(self.out, "    movl ${count}, %ecx");
        self.put_label(&lbl);
        self.emit("movq $0, (%rax)");
        self.emit("addq $8, %rax");
        self.emit("decl %ecx");
        let _ = writeln!(self.out, "    jnz {lbl}");
        self.emit("popq %rcx");
        self.emit("popq %rax");
    }

    /// Zeroes any local pointer slots not yet guaranteed initialized on this path, right before
    /// a GC-capable point (collection, yield, runtime call, or pushing a case return address).
    /// The liveness mask of this body's frame (`frame::BODY_MAP`) at a call: every pointer word
    /// except the local slots not written yet (`safe_slots`) and, when `dead_ok_live` is `Some`
    /// (guaranteed no subsequent full-frame `BODY` GC point), any pointer slot dead in the
    /// continuation. Returns `None` for a nested position or a frame of more than 64 words.
    fn frame_mask(&self, p: Pos, dead_ok_live: Option<&crate::fx::FxHashSet<u32>>) -> Option<u64> {
        if p.pushed != 0 || self.cur_nslots > 64 {
            return None;
        }
        let size = p.f.size_word();
        let (words, raw) = (frame::words(size), frame::raw(size));
        if words > 64 || words == 0 {
            return None;
        }
        let mut mask: u64 = if words == 64 { u64::MAX } else { (1u64 << words) - 1 };
        mask &= !((1u64 << raw) - 1);
        for k in (p.f.a + 1)..self.cur_nslots {
            if !self.safe_slots.get(k) {
                let w = p.f.off(k) / 8;
                mask &= !(1u64 << w);
            }
        }
        if let Some(live) = dead_ok_live {
            if !live.contains(&ALL_LIVE) {
                for k in 0..self.cur_nslots {
                    if k == 0 && !p.f.has_closure {
                        continue;
                    }
                    if !live.contains(&k) {
                        let w = p.f.off(k) / 8;
                        mask &= !(1u64 << w);
                    }
                }
            }
        }
        Some(mask)
    }

    fn zero_unsafe_slots(&mut self, p: Pos, mark_safe: bool) {
        if self.cur_nslots > SAFE_SLOTS_MAX {
            return;
        }
        let mut k = p.f.a + 1;
        while k < self.cur_nslots {
            if self.safe_slots.get(k) {
                k += 1;
                continue;
            }
            let start = k;
            while k < self.cur_nslots && !self.safe_slots.get(k) {
                if mark_safe {
                    self.safe_slots.set(k);
                }
                k += 1;
            }
            self.emit_zero_slot_range(p.slot_off(start), k - start);
        }
    }

    /// Removes any cached register entry for `k` without storing it (used when `k` is overwritten
    /// directly in the frame or cleared).
    #[inline]
    fn evict_slot(&mut self, k: u32) {
        if k != UNUSED_SLOT {
            if k & RAW != 0 {
                let idx = raw_idx(k);
                self.xmm_shadow.retain(|&(s, _)| raw_idx(s) != idx);
            }
            self.cache.retain(|c| !same_cache_slot(c.slot, k));
        }
    }

    /// Saves all cached registers (raw and boxed pointer) to their frame slots (for a cold
    /// call/GC that clobbers caller-saved registers), marking saved boxed pointer slots safe.
    fn save_cache(&mut self, cached: &[Cached], p: Pos) {
        for c in cached {
            let _ = writeln!(self.out, "    movq {}, {}(%rbp)", c.reg, p.slot_off(c.slot));
            if c.slot & RAW == 0 {
                self.mark_slot_safe(c.slot);
            }
        }
    }

    /// Reloads cached registers from their frame slots after a cold call/GC.
    fn reload_cache(&mut self, cached: &[Cached], p: Pos) {
        for c in cached {
            let _ = writeln!(self.out, "    movq {}(%rbp), {}", p.slot_off(c.slot), c.reg);
        }
    }

    /// Computes `safe_slots` at a non-inlined join label: `base_safe`, plus `params`, plus any
    /// boxed pointer slot cached at the join definition that is live in the join body (flushed
    /// before every non-inlined `Jump`).
    fn join_safe_slots(&self, base_safe: SafeSlots, cached: &[Cached], id: u32, params: &[u32]) -> SafeSlots {
        let mut safe = base_safe;
        for &s in params {
            if s != UNUSED_SLOT && s & RAW == 0 && s < SAFE_SLOTS_MAX {
                safe.set(s);
            }
        }
        if let Some(uses) = self.join_uses.get(&id) {
            for c in cached {
                if c.slot != UNUSED_SLOT
                    && c.slot & RAW == 0
                    && c.slot < SAFE_SLOTS_MAX
                    && (uses.contains(&c.slot) || uses.contains(&ALL_LIVE))
                {
                    safe.set(c.slot);
                }
            }
        }
        safe
    }

    /// Chases any `IND` chain in pointer slot `slot` and writes the direct cell back to the slot
    /// (emitted on cold slow paths so `known_kind` holds on both fast and slow continuations).
    fn chase_ind_slot(&mut self, slot: u32, p: Pos) {
        let off = p.slot_off(slot);
        let chk = self.label("ind");
        let done = self.label("ind_ok");
        let _ = writeln!(self.out, "    movq {off}(%rbp), %rax");
        self.put_label(&chk);
        self.emit("testb $7, %al");
        let _ = writeln!(self.out, "    jnz {done}");
        self.emit("testq %rax, %rax");
        let _ = writeln!(self.out, "    je {done}");
        let _ = writeln!(self.out, "    cmpb ${IND}, (%rax)");
        let _ = writeln!(self.out, "    jne {done}");
        self.emit("movq 8(%rax), %rax");
        let _ = writeln!(self.out, "    jmp {chk}");
        self.put_label(&done);
        let _ = writeln!(self.out, "    movq %rax, {off}(%rbp)");
    }

    /// Whether an atom can be loaded directly from `%r14` (closure captures), globals, or static
    /// `.rodata`/`.data.rel.ro` cells without a stack frame or runtime call.
    fn is_direct_thunk_atom(a: &Atom) -> bool {
        match a {
            Atom::Free(_) | Atom::Global(_) => true,
            Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_)) => true,
            Atom::Lit(SLit::Integer(s)) => s.parse::<i64>().is_ok(),
            _ => false,
        }
    }

    /// Loads a direct thunk atom into `reg` using `%r14` as the closure pointer (no stack frame).
    fn load_from_r14(&mut self, a: &Atom, reg: &str) {
        match a {
            Atom::Free(i) => {
                let _ = writeln!(self.out, "    movq {}(%r14), {reg}", 8 * (2 + *i as i64));
            }
            Atom::Global(g) => {
                if let Some(lbl) = self.nullary_globals.get(g) {
                    let _ = writeln!(self.out, "    leaq {lbl}(%rip), {reg}");
                } else {
                    self.emit_load_global(*g, reg);
                }
            }
            Atom::Lit(l) => {
                let lbl = self.static_literal_label(l).expect("direct thunk literal must be static");
                let _ = writeln!(self.out, "    leaq {lbl}(%rip), {reg}");
            }
            _ => unreachable!("non-direct thunk atom"),
        }
    }

    /// Frameless trampoline for 0-arity thunks whose body is a single direct application or worker
    /// call using only captured/global/static atoms: reads captures straight from `%r14`, pushes
    /// arguments below the update frame, and tail-jumps without allocating or sliding a frame.
    fn direct_thunk_tail_call(&mut self, label: &str, c: &SClosure) -> bool {
        if c.arity != 0
            || c.nraw != 0
            || !c.uses_closure
            || c.ret_raw
            || c.ret_pair.is_some()
            || !c.raw_free.is_empty()
        {
            return false;
        }
        match &c.body {
            SExpr::App(func, args)
                if Self::is_direct_thunk_atom(func) && args.iter().all(Self::is_direct_thunk_atom) =>
            {
                let direct = self
                    .known_global_entry(func, args.len())
                    .map(|(l, uc, rp)| (l.to_owned(), uc, rp));
                let n = args.len() as i64;
                self.put_label(label);
                if let Some((entry, false, true)) = direct {
                    for (i, a) in args.iter().enumerate() {
                        self.load_from_r14(a, CACHE_REGS[i]);
                    }
                    let _ = writeln!(self.out, "    jmp {entry}");
                    return true;
                }
                if n > 0 {
                    let _ = writeln!(self.out, "    subq ${}, %rbp", 8 * n);
                }
                for (i, a) in args.iter().enumerate() {
                    self.load_from_r14(a, "%rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", 8 * i as i64);
                }
                if direct.as_ref().is_none_or(|(_, uc, _)| *uc) {
                    self.load_from_r14(func, "%r14");
                }
                match direct {
                    Some((entry, _, _)) => {
                        let _ = writeln!(self.out, "    jmp {entry}");
                    }
                    None => {
                        self.emit_apply(n as i64);
                    }
                }
                true
            }
            SExpr::CallWorker(g, args) => {
                let Some(WorkerInfo {
                    label: entry,
                    raw: raw_pos,
                    ret_raw: false,
                    ret_pair: None,
                    uses_closure: uc,
                    reg_ptrs,
                }) = self.workers.get(*g as usize).cloned().flatten()
                else {
                    return false;
                };
                if raw_pos.len() != args.len() {
                    return false;
                }
                let mut reg_raw: Vec<i64> = Vec::new();
                let mut stack_args: Vec<(&Atom, bool)> = Vec::new();
                for (i, a) in args.iter().enumerate() {
                    if raw_pos[i] {
                        let v = match a {
                            Atom::Lit(SLit::Int(v)) => *v,
                            Atom::Lit(SLit::Char(ch)) => crate::syntax::lexer::char_code(*ch) as i64,
                            Atom::Lit(SLit::Double(d)) => d.to_bits() as i64,
                            _ => return false,
                        };
                        if reg_raw.len() < MAX_REG_RAW_ARGS {
                            reg_raw.push(v);
                        } else {
                            stack_args.push((a, true));
                        }
                    } else if Self::is_direct_thunk_atom(a) {
                        stack_args.push((a, false));
                    } else {
                        return false;
                    }
                }
                self.put_label(label);
                if reg_ptrs {
                    let ptr_base = reg_raw.len();
                    for (i, (a, _)) in stack_args.iter().enumerate() {
                        self.load_from_r14(a, CACHE_REGS[ptr_base + i]);
                    }
                    for (i, v) in reg_raw.into_iter().enumerate() {
                        let dst = CACHE_REGS[i];
                        if v == 0 {
                            let l32 = low32(dst);
                            let _ = writeln!(self.out, "    xorl {l32}, {l32}");
                        } else if i32::try_from(v).is_ok() {
                            let _ = writeln!(self.out, "    movq ${v}, {dst}");
                        } else {
                            let _ = writeln!(self.out, "    movabsq ${v}, {dst}");
                        }
                    }
                    let _ = writeln!(self.out, "    jmp {entry}");
                    return true;
                }
                let n = stack_args.len() as i64;
                if n > 0 {
                    let _ = writeln!(self.out, "    subq ${}, %rbp", 8 * n);
                }
                for (i, (a, is_raw_arg)) in stack_args.iter().enumerate() {
                    if *is_raw_arg {
                        let v = match a {
                            Atom::Lit(SLit::Int(v)) => *v,
                            Atom::Lit(SLit::Char(ch)) => crate::syntax::lexer::char_code(*ch) as i64,
                            Atom::Lit(SLit::Double(d)) => d.to_bits() as i64,
                            _ => unreachable!(),
                        };
                        if i32::try_from(v).is_ok() {
                            let _ = writeln!(self.out, "    movq ${v}, {}(%rbp)", 8 * i as i64);
                        } else {
                            let _ = writeln!(self.out, "    movabsq ${v}, %rcx");
                            let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", 8 * i as i64);
                        }
                    } else {
                        self.load_from_r14(a, "%rcx");
                        let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", 8 * i as i64);
                    }
                }
                if uc {
                    self.load_from_r14(&Atom::Global(*g), "%r14");
                }
                for (i, v) in reg_raw.into_iter().enumerate() {
                    let dst = CACHE_REGS[i];
                    if v == 0 {
                        let l32 = low32(dst);
                        let _ = writeln!(self.out, "    xorl {l32}, {l32}");
                    } else if i32::try_from(v).is_ok() {
                        let _ = writeln!(self.out, "    movq ${v}, {dst}");
                    } else {
                        let _ = writeln!(self.out, "    movabsq ${v}, {dst}");
                    }
                }
                let _ = writeln!(self.out, "    jmp {entry}");
                true
            }
            _ => false,
        }
    }

    /// Whether `e` is a strictly call-free, allocation-free, loop-free pure leaf expression
    /// rooted at a multi-alternative `Case` (e.g. `toSimpleUpperCase`, `fromEnum`).
    fn is_pure_leaf_case(e: &SExpr) -> bool {
        fn pure(e: &SExpr) -> bool {
            match e {
                SExpr::Atom(Atom::Lit(l)) => is_static_slit(l),
                SExpr::Atom(_) | SExpr::Fail(_) => true,
                SExpr::Con(_, args) => args.is_empty(),
                SExpr::Prim(name, args) => {
                    total_raw_op(name, args) || (name == "tagToEnum#" && args.len() == 1 && is_raw(&args[0]))
                }
                SExpr::Case(scrut, _, alts) => {
                    pure(scrut)
                        && alts.iter().all(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => pure(b),
                        })
                }
                _ => false,
            }
        }
        matches!(e, SExpr::Case(_, _, alts) if alts.len() >= 2) && pure(e)
    }

    /// Whether `e` only performs pure raw-register arithmetic/comparisons and returns a nullary
    /// constructor or static literal, and never exceeds `CACHE_REGS.len()` cached raw values along
    /// any path (so it executes completely frameless without ever spilling to the stack).
    fn is_pure_raw_leaf(&self, e: &SExpr, in_cache: usize, p: Pos) -> bool {
        if in_cache > CACHE_REGS.len() {
            return false;
        }
        if let Some((_, _, _, t_body, f_body)) = self.extract_two_way_cmp(e, p) {
            return self.is_pure_raw_leaf(t_body, in_cache, p)
                && self.is_pure_raw_leaf(f_body, in_cache, p);
        }
        match e {
            SExpr::Con(_, args) => args.is_empty(),
            SExpr::Atom(Atom::Global(g)) => self.nullary_globals.contains_key(g),
            SExpr::Atom(Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_))) => true,
            SExpr::Prim(name, args) => name == "tagToEnum#" && args.len() == 1 && is_raw(&args[0]),
            SExpr::Case(scrut, b, alts) => match scrut.as_ref() {
                SExpr::Prim(name, args)
                    if *b & RAW != 0
                        && total_raw_op(name, args)
                        && matches!(&alts[..], [SAlt::Default(_)]) =>
                {
                    let [SAlt::Default(body)] = &alts[..] else { unreachable!() };
                    let fused_tag = matches!(int_op(name), Some(K::Cmp(_) | K::CharCmp(_)))
                        && matches!(
                            body,
                            SExpr::Prim(p2, a2)
                                if p2 == "tagToEnum#" && matches!(&a2[..], [Atom::Slot(s)] if *s == *b)
                        );
                    let next_cache = if fused_tag { in_cache } else { in_cache + 1 };
                    self.is_pure_raw_leaf(body, next_cache, p)
                }
                SExpr::Atom(a) if is_raw(a) => {
                    let binds_new = *b & RAW != 0 && !matches!(a, Atom::Slot(s) if *s == *b);
                    let next_cache = if binds_new { in_cache + 1 } else { in_cache };
                    alts.iter().all(|alt| match alt {
                        SAlt::Lit(Lit::Int(_) | Lit::Char(_), body) | SAlt::Default(body) => {
                            self.is_pure_raw_leaf(body, next_cache, p)
                        }
                        _ => false,
                    })
                }
                _ => false,
            },
            _ => false,
        }
    }

    /// Computes a bitmask (`1 << k`, `1 <= k <= arity`) of stack parameter slots that are ONLY
    /// ever passed as the ignored state argument of `readMutVar#` / `writeMutVar#` (or never used),
    /// so self-tail-calls passing a deferred unit `StaticCon` do not need to rewrite the slot.
    fn find_dead_state_params(body: &SExpr, arity: u32) -> u64 {
        let cap = arity.min(63);
        if cap == 0 {
            return 0;
        }
        fn mark_atom(a: &Atom, cap: u32, non_state: &mut u64) {
            if let Atom::Slot(k) = a {
                if *k >= 1 && *k <= cap {
                    *non_state |= 1u64 << *k;
                }
            }
        }
        fn walk(e: &SExpr, cap: u32, non_state: &mut u64) {
            match e {
                SExpr::Atom(a) => mark_atom(a, cap, non_state),
                SExpr::App(f, args) => {
                    mark_atom(f, cap, non_state);
                    for a in args {
                        mark_atom(a, cap, non_state);
                    }
                }
                SExpr::CallWorker(_, args) | SExpr::Con(_, args) | SExpr::Jump(_, args) => {
                    for a in args {
                        mark_atom(a, cap, non_state);
                    }
                }
                SExpr::Prim(name, args) => {
                    let ignored_idx = match (name.as_str(), args.len()) {
                        ("readMutVar#", 2) => Some(1),
                        ("writeMutVar#", 3) => Some(2),
                        ("touch#", 2) => Some(1),
                        (n, 3) if n.strip_prefix("read").and_then(bytes_elem_ops).is_some() => Some(2),
                        (n, 4) if n.strip_prefix("write").and_then(bytes_elem_ops).is_some() => Some(3),
                        _ => None,
                    };
                    for (i, a) in args.iter().enumerate() {
                        if Some(i) != ignored_idx {
                            mark_atom(a, cap, non_state);
                        }
                    }
                }
                SExpr::Let(binds, body) => {
                    for (_, b) in binds {
                        for a in b.atoms() {
                            mark_atom(a, cap, non_state);
                        }
                    }
                    walk(body, cap, non_state);
                }
                SExpr::Case(scrut, _, alts) => {
                    walk(scrut, cap, non_state);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => walk(b, cap, non_state),
                        }
                    }
                }
                SExpr::Closure(cl) => {
                    for a in &cl.captures {
                        mark_atom(a, cap, non_state);
                    }
                }
                SExpr::Fail(_) => {}
                SExpr::Join(_, _, code, body) => {
                    walk(code, cap, non_state);
                    walk(body, cap, non_state);
                }
            }
        }
        let mut non_state = 0u64;
        walk(body, cap, &mut non_state);
        let all = ((1u64 << cap) - 1) << 1;
        all & !non_state
    }

    /// Finds loop-invariant stack parameter slots in a self-looping closure that are strictly
    /// demanded as `BYTES` (`read*Array#`/`write*Array#`/`index*Array#`) or `REF`
    /// (`readMutVar#`/`writeMutVar#`) on every non-error path from entry, so their heap-tag
    /// check can be hoisted once into the pre-header before `.Lloop`.
    fn find_hoistable_loop_kinds(&self, entry_label: &str, c: &SClosure) -> Vec<(u32, u8)> {
        if c.arity == 0 || c.nslots > 64 {
            return Vec::new();
        }
        let cap = c.arity.min(63);
        let mut written = 0u64;
        fn collect_writes(e: &SExpr, cap: u32, written: &mut u64) {
            fn mark(s: u32, cap: u32, written: &mut u64) {
                if s != UNUSED_SLOT && s & RAW == 0 && s >= 1 && s <= cap {
                    *written |= 1u64 << s;
                }
            }
            match e {
                SExpr::Let(binds, body) => {
                    for (s, _) in binds {
                        mark(*s, cap, written);
                    }
                    collect_writes(body, cap, written);
                }
                SExpr::Join(_, params, code, body) => {
                    for p in params {
                        mark(*p, cap, written);
                    }
                    collect_writes(code, cap, written);
                    collect_writes(body, cap, written);
                }
                SExpr::Case(scrut, bslot, alts) => {
                    mark(*bslot, cap, written);
                    collect_writes(scrut, cap, written);
                    for a in alts {
                        match a {
                            SAlt::Con(_, slots, b) => {
                                for s in slots {
                                    mark(*s, cap, written);
                                }
                                collect_writes(b, cap, written);
                            }
                            SAlt::Lit(_, b) | SAlt::Default(b) => collect_writes(b, cap, written),
                        }
                    }
                }
                _ => {}
            }
        }
        collect_writes(&c.body, cap, &mut written);
        let mut invariant = (((1u64 << cap) - 1) << 1) & !written;
        if invariant == 0 {
            return Vec::new();
        }
        fn check_self_calls(g: &Gen, entry_label: &str, self_arity: u32, cap: u32, e: &SExpr, inv: &mut u64) {
            match e {
                SExpr::App(func, args) => {
                    if g.known_global_entry(func, args.len()).is_some_and(|(l, _, _)| l == entry_label)
                        && args.len() == self_arity as usize
                    {
                        for k in 1..=cap {
                            if !matches!(args[(k - 1) as usize], Atom::Slot(s) if s == k) {
                                *inv &= !(1u64 << k);
                            }
                        }
                    }
                }
                SExpr::CallWorker(w, args) => {
                    if let Some(Some(WorkerInfo { label: l, raw: raw_pos, .. })) = g.workers.get(*w as usize) {
                        let mut reg_raw = 0usize;
                        let mut stack_args = Vec::new();
                        for (i, a) in args.iter().enumerate() {
                            if raw_pos.get(i).copied().unwrap_or(false) && reg_raw < MAX_REG_RAW_ARGS {
                                reg_raw += 1;
                            } else {
                                stack_args.push(a);
                            }
                        }
                        if l == entry_label && stack_args.len() == self_arity as usize {
                            for k in 1..=cap {
                                if !matches!(stack_args[(k - 1) as usize], Atom::Slot(s) if *s == k) {
                                    *inv &= !(1u64 << k);
                                }
                            }
                        }
                    }
                }
                SExpr::Let(_, body) => check_self_calls(g, entry_label, self_arity, cap, body, inv),
                SExpr::Join(_, _, code, body) => {
                    check_self_calls(g, entry_label, self_arity, cap, code, inv);
                    check_self_calls(g, entry_label, self_arity, cap, body, inv);
                }
                SExpr::Case(scrut, _, alts) => {
                    check_self_calls(g, entry_label, self_arity, cap, scrut, inv);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                check_self_calls(g, entry_label, self_arity, cap, b, inv);
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        check_self_calls(self, entry_label, c.arity, cap, &c.body, &mut invariant);
        if invariant == 0 {
            return Vec::new();
        }
        fn strictly_demands(g: &Gen, e: &SExpr, slot: u32, kind: u8) -> bool {
            match e {
                SExpr::Case(scrut, bslot, alts) => {
                    if let SExpr::Prim(name, args) = scrut.as_ref() {
                        if matches!(args.first(), Some(Atom::Slot(s)) if *s == slot) {
                            let is_bytes_or_addr = (kind == BYTES || kind == ADDR)
                                && ((name.strip_prefix("read").and_then(bytes_elem_ops).is_some_and(|op| op.base_kind() == kind) && args.len() == 3)
                                    || (name.strip_prefix("write").and_then(bytes_elem_ops).is_some_and(|op| op.base_kind() == kind) && args.len() == 4)
                                    || (name.strip_prefix("index").and_then(bytes_elem_ops).is_some_and(|op| op.base_kind() == kind) && args.len() == 2)
                                    || (kind == ADDR && name == "plusAddr#" && args.len() == 2));
                            let is_ref = kind == REF
                                && ((name == "readMutVar#" && args.len() == 2)
                                    || (name == "writeMutVar#" && args.len() == 3));
                            if is_bytes_or_addr || is_ref {
                                return true;
                            }
                        }
                        if kind == INT
                            && int_op(name).is_some_and(|op| !matches!(op, K::Ord | K::CharCmp(_)))
                        {
                            if let Some(pos) = args.iter().position(|a| matches!(a, Atom::Slot(s) if *s == slot)) {
                                if args[..pos].iter().all(|a| is_raw(a) || g.atom_lit(a).is_some()) {
                                    return true;
                                }
                            }
                        }
                    }
                    if *bslot == slot
                        || !matches!(scrut.as_ref(), SExpr::Prim(..) | SExpr::Atom(_) | SExpr::Con(..))
                    {
                        return false;
                    }
                    let mut saw_non_error = false;
                    for a in alts {
                        let (shadowed, body) = match a {
                            SAlt::Con(_, slots, b) => (slots.contains(&slot), b),
                            SAlt::Lit(_, b) | SAlt::Default(b) => (false, b),
                        };
                        if g.is_cold_error(body) {
                            continue;
                        }
                        saw_non_error = true;
                        if shadowed || !strictly_demands(g, body, slot, kind) {
                            return false;
                        }
                    }
                    saw_non_error
                }
                SExpr::Let(binds, body) => {
                    !binds.iter().any(|(s, _)| *s == slot) && strictly_demands(g, body, slot, kind)
                }
                SExpr::Join(_, _, _, body) => strictly_demands(g, body, slot, kind),
                _ => false,
            }
        }
        let mut out = Vec::new();
        for k in 1..=cap {
            if invariant & (1u64 << k) == 0 {
                continue;
            }
            if strictly_demands(self, &c.body, k, BYTES) {
                out.push((k, BYTES));
            } else if strictly_demands(self, &c.body, k, ADDR) {
                out.push((k, ADDR));
            } else if strictly_demands(self, &c.body, k, REF) {
                out.push((k, REF));
            } else if strictly_demands(self, &c.body, k, INT) {
                out.push((k, INT));
            }
        }
        out
    }

    /// Picks up to 2 loop-varying or hoisted loop-invariant boxed stack parameters
    /// (`1 <= slot <= arity`, with `reg_raw_args + ptr_args <= 4`) of a self-looping closure to
    /// keep in `CACHE_REGS` across the `.Lloop` back-edge, eliminating per-iteration stack spills
    /// and reloads. Returns `(slot, reg, invariant)`.
    fn find_self_reg_ptr_args(
        &self,
        entry_label: &str,
        c: &SClosure,
        hoisted: &[(u32, u8)],
    ) -> Vec<(u32, &'static str, bool)> {
        if c.arity == 0 || c.nslots > 64 || !c.raw_args.iter().all(|(a, _)| *a == 0) {
            return Vec::new();
        }
        let reg_raw_n = c.raw_args.len();
        let budget = 2usize.min(4usize.saturating_sub(reg_raw_n));
        if budget == 0 {
            return Vec::new();
        }
        let cap = c.arity.min(63);
        let mut written = 0u64;
        fn collect_writes(e: &SExpr, cap: u32, written: &mut u64) {
            fn mark(s: u32, cap: u32, written: &mut u64) {
                if s != UNUSED_SLOT && s & RAW == 0 && s >= 1 && s <= cap {
                    *written |= 1u64 << s;
                }
            }
            match e {
                SExpr::Let(binds, body) => {
                    for (s, _) in binds {
                        mark(*s, cap, written);
                    }
                    collect_writes(body, cap, written);
                }
                SExpr::Join(_, params, code, body) => {
                    for p in params {
                        mark(*p, cap, written);
                    }
                    collect_writes(code, cap, written);
                    collect_writes(body, cap, written);
                }
                SExpr::Case(scrut, bslot, alts) => {
                    mark(*bslot, cap, written);
                    collect_writes(scrut, cap, written);
                    for a in alts {
                        match a {
                            SAlt::Con(_, slots, b) => {
                                for s in slots {
                                    mark(*s, cap, written);
                                }
                                collect_writes(b, cap, written);
                            }
                            SAlt::Lit(_, b) | SAlt::Default(b) => collect_writes(b, cap, written),
                        }
                    }
                }
                _ => {}
            }
        }
        collect_writes(&c.body, cap, &mut written);
        let mut varying = 0u64;
        fn collect_varying(
            g: &Gen,
            entry_label: &str,
            self_arity: u32,
            cap: u32,
            e: &SExpr,
            varying: &mut u64,
        ) {
            match e {
                SExpr::App(func, args) => {
                    if g.known_global_entry(func, args.len()).is_some_and(|(l, _, _)| l == entry_label)
                        && args.len() == self_arity as usize
                    {
                        for k in 1..=cap {
                            if !matches!(args[(k - 1) as usize], Atom::Slot(s) if s == k) {
                                *varying |= 1u64 << k;
                            }
                        }
                    }
                }
                SExpr::CallWorker(w, args) => {
                    if let Some(Some(WorkerInfo { label: l, raw: raw_pos, .. })) = g.workers.get(*w as usize) {
                        let mut reg_raw = 0usize;
                        let mut stack_args = Vec::new();
                        for (i, a) in args.iter().enumerate() {
                            if raw_pos.get(i).copied().unwrap_or(false) && reg_raw < MAX_REG_RAW_ARGS {
                                reg_raw += 1;
                            } else {
                                stack_args.push(a);
                            }
                        }
                        if l == entry_label && stack_args.len() == self_arity as usize {
                            for k in 1..=cap {
                                if !matches!(stack_args[(k - 1) as usize], Atom::Slot(s) if *s == k) {
                                    *varying |= 1u64 << k;
                                }
                            }
                        }
                    }
                }
                SExpr::Let(_, body) => collect_varying(g, entry_label, self_arity, cap, body, varying),
                SExpr::Join(_, _, code, body) => {
                    collect_varying(g, entry_label, self_arity, cap, code, varying);
                    collect_varying(g, entry_label, self_arity, cap, body, varying);
                }
                SExpr::Case(scrut, _, alts) => {
                    collect_varying(g, entry_label, self_arity, cap, scrut, varying);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                collect_varying(g, entry_label, self_arity, cap, b, varying);
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        collect_varying(self, entry_label, c.arity, cap, &c.body, &mut varying);
        let mut uses = crate::fx::FxHashSet::default();
        self.slot_uses(&c.body, &mut uses);
        let mut out = Vec::new();
        for k in 1..=cap {
            if out.len() >= budget {
                break;
            }
            let bit = 1u64 << k;
            if varying & bit == 0
                || written & bit != 0
                || self.self_dead_state_params & bit != 0
                || hoisted.iter().any(|&(s, _)| s == k)
                || (!uses.contains(&k) && !uses.contains(&ALL_LIVE))
            {
                continue;
            }
            let reg = CACHE_REGS[reg_raw_n + out.len()];
            out.push((k, reg, false));
        }
        for &(k, _) in hoisted {
            if out.len() >= budget {
                break;
            }
            let bit = 1u64 << k;
            if k < 1
                || k > cap
                || written & bit != 0
                || varying & bit != 0
                || self.self_dead_state_params & bit != 0
                || (!uses.contains(&k) && !uses.contains(&ALL_LIVE))
            {
                continue;
            }
            let reg = CACHE_REGS[reg_raw_n + out.len()];
            out.push((k, reg, true));
        }
        out
    }

    /// Emits a frameless fast-exit before frame allocation and preemption check when a closure
    /// starts with a raw register comparison whose taken or untaken branch is a trivial leaf
    /// return (e.g. `fib`'s `n < 2 -> n`). Returns the remaining (non-leaf) branch to emit after
    /// the normal prologue so the comparison is not repeated.
    fn try_raw_cmp_fast_exit<'a>(&mut self, c: &'a SClosure, reg_ptrs: bool) -> Option<&'a SExpr> {
        if c.uses_closure
            || c.raw_args.is_empty()
            || !c.raw_free.is_empty()
            || !c.raw_args.iter().all(|(a, _)| *a == 0)
        {
            return None;
        }
        let SExpr::Case(scrut, tmp, outer_alts) = &c.body else { return None };
        if *tmp & RAW == 0 {
            return None;
        }
        let [SAlt::Default(SExpr::Case(inner_s, _, inner_alts))] = &outer_alts[..] else {
            return None;
        };
        if !matches!(inner_s.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == *tmp) {
            return None;
        }
        let SExpr::Prim(cmp_name, args) = scrut.as_ref() else { return None };
        let k @ (K::Cmp(set) | K::CharCmp(set)) = int_op(cmp_name)? else { return None };
        let is_char = matches!(k, K::CharCmp(_));
        if args.len() != 2 {
            return None;
        }
        let end = inner_alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(inner_alts.len(), |i| i + 1);
        let inner_alts = &inner_alts[..end];
        let (t_body, f_body) = match inner_alts {
            [SAlt::Lit(Lit::Int(1), t), SAlt::Default(f)]
            | [SAlt::Lit(Lit::Int(1), t), SAlt::Lit(Lit::Int(0), f), ..] => (t, f),
            [SAlt::Lit(Lit::Int(0), f), SAlt::Default(t)]
            | [SAlt::Lit(Lit::Int(0), f), SAlt::Lit(Lit::Int(1), t), ..] => (t, f),
            _ => return None,
        };
        let uses_tmp = |e: &SExpr| {
            self.raw_uses
                .get(&(e as *const SExpr))
                .is_none_or(|u| u.binary_search(tmp).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
        };
        if uses_tmp(t_body) || uses_tmp(f_body) {
            return None;
        }
        let reg_of = |slot: u32| -> Option<&'static str> {
            c.raw_args
                .iter()
                .position(|&(_, r)| raw_idx(r) == raw_idx(slot))
                .map(|i| CACHE_REGS[i])
        };
        let to_src = |a: &Atom| -> Option<Src> {
            match a {
                Atom::Slot(s) if *s & RAW != 0 => reg_of(*s).map(Src::Reg),
                Atom::Lit(SLit::Int(v)) if !is_char => Some(Src::Imm(*v)),
                Atom::Lit(SLit::Char(ch)) if is_char => Some(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64)),
                _ => None,
            }
        };
        let s0 = to_src(&args[0])?;
        let s1 = to_src(&args[1])?;
        let is_leaf = |e: &SExpr| -> bool {
            if c.ret_raw {
                match e {
                    SExpr::Atom(Atom::Slot(s)) if *s & RAW != 0 => reg_of(*s).is_some(),
                    SExpr::Atom(Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_))) => true,
                    _ => false,
                }
            } else {
                match e {
                    SExpr::Con(_, a) => a.is_empty(),
                    SExpr::Atom(Atom::Global(g)) => self.nullary_globals.contains_key(g),
                    SExpr::Atom(Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_))) => true,
                    _ => false,
                }
            }
        };
        let cc = &set[3..];
        let (leaf, jump_cc, cont_branch) = if is_leaf(t_body) {
            (t_body, cc, f_body)
        } else if is_leaf(f_body) {
            (f_body, Self::negate_cc(cc), t_body)
        } else {
            return None;
        };
        let (s0, s1, jump_cc) = match (s0, s1) {
            (Src::Imm(v), Src::Reg(r)) => (Src::Reg(r), Src::Imm(v), Self::flip_cc(jump_cc)),
            _ => (s0, s1, jump_cc),
        };
        let lhs = match s0 {
            Src::Reg(r) => r.to_string(),
            Src::Imm(_) => {
                self.mov_src(s0, "%rcx");
                "%rcx".to_string()
            }
        };
        if is_char {
            let t = match s1 {
                Src::Reg(r) => low32(r).to_string(),
                Src::Imm(v) => format!("${}", v as u32 as i32),
            };
            let l = if lhs == "%rcx" { "%ecx" } else { low32(&lhs) };
            self.emit(&format!("cmpl {t}, {l}"));
        } else if matches!(s1, Src::Imm(0)) {
            self.emit(&format!("testq {lhs}, {lhs}"));
        } else {
            let t = self.src_text(s1, "%rdx");
            self.emit(&format!("cmpq {t}, {lhs}"));
        }
        let fast_lbl = self.label("fast");
        let _ = writeln!(self.out, "    j{jump_cc} {fast_lbl}");
        let arity = c.arity;
        let ret_raw = c.ret_raw;
        self.emit_cold(|g| {
            g.put_label(&fast_lbl);
            if ret_raw {
                match leaf {
                    SExpr::Atom(Atom::Slot(s)) => {
                        let r = reg_of(*s).unwrap();
                        g.emit(&format!("movq {r}, %r14"));
                    }
                    SExpr::Atom(Atom::Lit(SLit::Int(v))) => g.mov_src(Src::Imm(*v), "%r14"),
                    SExpr::Atom(Atom::Lit(SLit::Char(ch))) => {
                        g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), "%r14")
                    }
                    SExpr::Atom(Atom::Lit(SLit::Double(d))) => g.mov_src(Src::Imm(d.to_bits() as i64), "%r14"),
                    _ => unreachable!(),
                }
            } else {
                match leaf {
                    SExpr::Con(name, _) => {
                        let id = g.con_id(name);
                        let lbl = g.nullary_con(id);
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    SExpr::Atom(Atom::Global(gid)) => {
                        let lbl = g.nullary_globals[gid].clone();
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    SExpr::Atom(Atom::Lit(l)) => {
                        let lbl = g.static_literal_label(l).expect("static literal");
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    _ => unreachable!(),
                }
            }
            if !reg_ptrs && arity > 0 {
                let _ = writeln!(g.out, "    addq ${}, %rbp", 8 * arity as i64);
            }
            g.emit("jmp *(%rbp)");
        });
        Some(cont_branch)
    }

    /// Emits a native hardware `call`/`ret` inner worker `.Ln*` for pure raw-only, allocation-free,
    /// multi-branch self-recursive workers (e.g. `fib`, `tak`, `ack`). Preserves exact GC safety
    /// (1 raw slot on `%rbp` holding entry `%rsp`) and preemption / async exception safety (cold
    /// `.Lyield` calls `hsc_yield` and unwinds `%rsp` back to `0(%rbp)` before `hsc_raise_pending`).
    fn try_emit_native_raw_self_rec(&mut self, label: &str, c: &SClosure) -> bool {
        if c.arity != 0
            || c.raw_args.is_empty()
            || c.raw_args.len() > 4
            || !c.raw_args.iter().all(|&(a, r)| a == 0 && r & RAW_DOUBLE == 0)
            || !c.ret_raw
            || c.ret_pair.is_some()
            || c.nslots != 1
            || c.uses_closure
            || !c.raw_free.is_empty()
            || c.nraw > 32
        {
            return false;
        }
        let Some(self_gi) = self.workers.iter().enumerate().find_map(|(i, w)| {
            w.as_ref().filter(|wi| wi.label == label).map(|_| i as u32)
        }) else {
            return false;
        };
        let arity = c.raw_args.len();
        let is_raw_int_atom = |a: &Atom| match a {
            Atom::Lit(SLit::Int(_) | SLit::Char(_)) => true,
            Atom::Slot(r) => *r & RAW != 0 && *r & RAW_DOUBLE == 0,
            _ => false,
        };
        fn validate(
            e: &SExpr,
            self_gi: u32,
            arity: usize,
            is_tail: bool,
            calls: &mut usize,
            non_tail_calls: &mut usize,
        ) -> bool {
            let is_atom_ok = |a: &Atom| match a {
                Atom::Lit(SLit::Int(_) | SLit::Char(_)) => true,
                Atom::Slot(r) => *r & RAW != 0 && *r & RAW_DOUBLE == 0,
                _ => false,
            };
            match e {
                SExpr::Atom(a) => is_atom_ok(a),
                SExpr::Prim(name, args) => {
                    let Some(k) = int_op(name) else { return false };
                    match k {
                        K::Bin(_) | K::Cmp(_) | K::CharCmp(_) => {
                            args.len() == 2 && args.iter().all(is_atom_ok)
                        }
                        K::Un(_) => args.len() == 1 && is_atom_ok(&args[0]),
                        _ => false,
                    }
                }
                SExpr::CallWorker(gi, args) => {
                    if *gi != self_gi || args.len() != arity || !args.iter().all(is_atom_ok) {
                        return false;
                    }
                    *calls += 1;
                    if !is_tail {
                        *non_tail_calls += 1;
                    }
                    true
                }
                SExpr::Case(scrut, bslot, alts) => {
                    if *bslot != UNUSED_SLOT && (*bslot & RAW == 0 || *bslot & RAW_DOUBLE != 0) {
                        return false;
                    }
                    if !validate(scrut, self_gi, arity, false, calls, non_tail_calls) {
                        return false;
                    }
                    !alts.is_empty()
                        && alts.iter().all(|a| match a {
                            SAlt::Lit(Lit::Int(_) | Lit::Char(_), b) | SAlt::Default(b) => {
                                validate(b, self_gi, arity, is_tail, calls, non_tail_calls)
                            }
                            _ => false,
                        })
                }
                _ => false,
            }
        }
        let mut calls = 0usize;
        let mut non_tail_calls = 0usize;
        if !validate(&c.body, self_gi, arity, true, &mut calls, &mut non_tail_calls)
            || calls < 2
            || non_tail_calls == 0
        {
            return false;
        }
        let _ = is_raw_int_atom;

        // Collect all raw slots live across any non-tail recursive call.
        let mut live_across = vec![false; c.nraw as usize];
        let mut all_live_bail = false;
        fn collect_live_across(
            e: &SExpr,
            raw_uses: &HashMap<*const SExpr, Vec<u32>>,
            live_across: &mut [bool],
            bail: &mut bool,
        ) {
            if let SExpr::Case(scrut, bslot, alts) = e {
                if matches!(scrut.as_ref(), SExpr::CallWorker(..)) {
                    for a in alts {
                        let b = match a {
                            SAlt::Lit(_, b) | SAlt::Default(b) => b,
                            _ => continue,
                        };
                        match raw_uses.get(&(b as *const SExpr)) {
                            Some(u) if u.binary_search(&ALL_LIVE).is_err() => {
                                for &r in u {
                                    if *bslot != UNUSED_SLOT && raw_idx(r) == raw_idx(*bslot) {
                                        continue;
                                    }
                                    let idx = raw_idx(r) as usize;
                                    if idx < live_across.len() {
                                        live_across[idx] = true;
                                    }
                                }
                            }
                            _ => {
                                *bail = true;
                                return;
                            }
                        }
                    }
                }
                collect_live_across(scrut, raw_uses, live_across, bail);
                for a in alts {
                    if let SAlt::Lit(_, b) | SAlt::Default(b) = a {
                        collect_live_across(b, raw_uses, live_across, bail);
                    }
                }
            }
        }
        collect_live_across(&c.body, &self.raw_uses, &mut live_across, &mut all_live_bail);
        if all_live_bail {
            return false;
        }
        let mut frame_slot: Vec<Option<usize>> = vec![None; c.nraw as usize];
        let mut frame_n = 0usize;
        for (idx, &live) in live_across.iter().enumerate() {
            if live {
                frame_slot[idx] = Some(frame_n);
                frame_n += 1;
            }
        }
        if frame_n > 16 {
            return false;
        }

        // Check for a call-free fast-exit comparison at top level before frame allocation & yield.
        let native_lbl = self.label("n");
        let mut body_to_emit = &c.body;
        let mut fast_exit: Option<(Src, Src, bool, &'static str, &SExpr)> = None;
        if let SExpr::Case(scrut, tmp, outer_alts) = &c.body {
            if *tmp & RAW != 0 {
                if let [SAlt::Default(SExpr::Case(inner_s, _, inner_alts))] = &outer_alts[..] {
                    if matches!(inner_s.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == *tmp) {
                        if let SExpr::Prim(cmp_name, args) = scrut.as_ref() {
                            if let Some(k @ (K::Cmp(set) | K::CharCmp(set))) = int_op(cmp_name) {
                                let is_char = matches!(k, K::CharCmp(_));
                                let end = inner_alts
                                    .iter()
                                    .position(|a| matches!(a, SAlt::Default(_)))
                                    .map_or(inner_alts.len(), |i| i + 1);
                                let branches = match &inner_alts[..end] {
                                    [SAlt::Lit(Lit::Int(1), t), SAlt::Default(f)]
                                    | [SAlt::Lit(Lit::Int(1), t), SAlt::Lit(Lit::Int(0), f), ..] => Some((t, f)),
                                    [SAlt::Lit(Lit::Int(0), f), SAlt::Default(t)]
                                    | [SAlt::Lit(Lit::Int(0), f), SAlt::Lit(Lit::Int(1), t), ..] => Some((t, f)),
                                    _ => None,
                                };
                                let uses_tmp = |e: &SExpr| {
                                    self.raw_uses
                                        .get(&(e as *const SExpr))
                                        .is_none_or(|u| u.binary_search(tmp).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
                                };
                                let reg_of_arg = |slot: u32| -> Option<&'static str> {
                                    c.raw_args
                                        .iter()
                                        .position(|&(_, r)| raw_idx(r) == raw_idx(slot))
                                        .map(|i| CACHE_REGS[i])
                                };
                                let to_src = |a: &Atom| -> Option<Src> {
                                    match a {
                                        Atom::Slot(s) if *s & RAW != 0 => reg_of_arg(*s).map(Src::Reg),
                                        Atom::Lit(SLit::Int(v)) if !is_char => Some(Src::Imm(*v)),
                                        Atom::Lit(SLit::Char(ch)) if is_char => {
                                            Some(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64))
                                        }
                                        _ => None,
                                    }
                                };
                                let is_leaf = |e: &SExpr| match e {
                                    SExpr::Atom(Atom::Slot(s)) if *s & RAW != 0 => reg_of_arg(*s).is_some(),
                                    SExpr::Atom(Atom::Lit(SLit::Int(_) | SLit::Char(_))) => true,
                                    _ => false,
                                };
                                if let (Some((t_body, f_body)), Some(s0), Some(s1)) =
                                    (branches, to_src(&args[0]), to_src(&args[1]))
                                {
                                    if !uses_tmp(t_body) && !uses_tmp(f_body) {
                                        let cc = &set[3..];
                                        if is_leaf(t_body) {
                                            fast_exit = Some((s0, s1, is_char, cc, t_body));
                                            body_to_emit = f_body;
                                        } else if is_leaf(f_body) {
                                            fast_exit = Some((s0, s1, is_char, Self::negate_cc(cc), f_body));
                                            body_to_emit = t_body;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }

        // Outer Haskell entry: save entry `%rsp` in a 1-raw-word `%rbp` slot, call `.Ln*`, return.
        self.emit("subq $8, %rbp");
        self.emit("movq %rsp, 0(%rbp)");
        let _ = writeln!(self.out, "    call {native_lbl}");
        self.emit("addq $8, %rbp");
        self.emit("jmp *(%rbp)");

        // Inner native `call`/`ret` entry.
        self.emit(".p2align 4");
        self.put_label(&native_lbl);
        if let Some((s0, s1, is_char, jump_cc, leaf)) = fast_exit {
            let (s0, s1, jump_cc) = match (s0, s1) {
                (Src::Imm(v), Src::Reg(r)) => (Src::Reg(r), Src::Imm(v), Self::flip_cc(jump_cc)),
                _ => (s0, s1, jump_cc),
            };
            let lhs = match s0 {
                Src::Reg(r) => r.to_string(),
                Src::Imm(_) => {
                    self.mov_src(s0, "%rcx");
                    "%rcx".to_string()
                }
            };
            if is_char {
                let t = match s1 {
                    Src::Reg(r) => low32(r).to_string(),
                    Src::Imm(v) => format!("${}", v as u32 as i32),
                };
                let l = if lhs == "%rcx" { "%ecx" } else { low32(&lhs) };
                self.emit(&format!("cmpl {t}, {l}"));
            } else if matches!(s1, Src::Imm(0)) {
                self.emit(&format!("testq {lhs}, {lhs}"));
            } else {
                let t = self.src_text(s1, "%rdx");
                self.emit(&format!("cmpq {t}, {lhs}"));
            }
            let fast_lbl = self.label("nfast");
            let _ = writeln!(self.out, "    j{jump_cc} {fast_lbl}");
            let raw_args = &c.raw_args;
            self.emit_cold(|g| {
                g.put_label(&fast_lbl);
                match leaf {
                    SExpr::Atom(Atom::Slot(s)) => {
                        let i = raw_args.iter().position(|&(_, r)| raw_idx(r) == raw_idx(*s)).unwrap();
                        let _ = writeln!(g.out, "    movq {}, %r14", CACHE_REGS[i]);
                    }
                    SExpr::Atom(Atom::Lit(SLit::Int(v))) => g.mov_src(Src::Imm(*v), "%r14"),
                    SExpr::Atom(Atom::Lit(SLit::Char(ch))) => {
                        g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), "%r14")
                    }
                    _ => unreachable!(),
                }
                g.emit("ret");
            });
        }

        // Preemption check with cold yield stub that preserves `%rsp` and restores it on async exc.
        let yield_lbl = self.label("nyield");
        let resume_lbl = self.label("nresume");
        let exc_lbl = self.label("nexc");
        self.emit("cmpb $0, hsc_preempt(%rip)");
        let _ = writeln!(self.out, "    jne {yield_lbl}");
        self.put_label(&resume_lbl);
        self.emit_cold(|g| {
            g.put_label(&yield_lbl);
            for i in 0..arity {
                let _ = writeln!(g.out, "    pushq {}", CACHE_REGS[i]);
            }
            g.emit("movq %r12, 0(%rbx)");
            // 1 total word, 1 raw word (saved `%rsp` at `0(%rbp)`), 0 pointer words.
            let _ = writeln!(g.out, "    movabsq ${}, %rax", (1u64 << 32) | 1u64);
            g.emit("movq %rax, 24(%rbx)");
            g.emit("movq %rbp, 16(%rbx)");
            let _ = writeln!(g.out, "    leaq {resume_lbl}(%rip), %r15");
            g.emit("movq %r15, 248(%rbx)");
            g.emit("movq %rbx, %rdi");
            g.emit("movq %rsp, %r15");
            g.emit("andq $-16, %rsp");
            g.emit("call hsc_yield");
            g.emit("movq %r15, %rsp");
            g.emit("movq 0(%rbx), %r12");
            g.emit("movq 8(%rbx), %r13");
            g.emit("testq %rax, %rax");
            let _ = writeln!(g.out, "    jnz {exc_lbl}");
            for i in (0..arity).rev() {
                let _ = writeln!(g.out, "    popq {}", CACHE_REGS[i]);
            }
            let _ = writeln!(g.out, "    jmp {resume_lbl}");
            g.put_label(&exc_lbl);
            g.emit("movq 0(%rbp), %rsp");
            g.emit("addq $8, %rbp");
            g.emit("jmp hsc_raise_pending");
        });

        if frame_n > 0 {
            let _ = writeln!(self.out, "    subq ${}, %rsp", 8 * frame_n);
        }

        #[derive(Clone)]
        struct NatState {
            reg_of: HashMap<u32, &'static str>,
            spilled: crate::fx::FxHashSet<u32>,
        }
        let mut init_state = NatState {
            reg_of: HashMap::default(),
            spilled: crate::fx::FxHashSet::default(),
        };
        for (i, &(_, r)) in c.raw_args.iter().enumerate() {
            init_state.reg_of.insert(raw_idx(r), CACHE_REGS[i]);
        }

        fn load_atom(
            g: &mut Gen,
            a: &Atom,
            dst: &str,
            st: &NatState,
            frame_slot: &[Option<usize>],
        ) {
            match a {
                Atom::Lit(SLit::Int(v)) => g.mov_src(Src::Imm(*v), dst),
                Atom::Lit(SLit::Char(ch)) => g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), dst),
                Atom::Slot(s) => {
                    let idx = raw_idx(*s);
                    if let Some(&r) = st.reg_of.get(&idx) {
                        if r != dst {
                            let _ = writeln!(g.out, "    movq {r}, {dst}");
                        }
                    } else if let Some(slot) = frame_slot[idx as usize] {
                        let _ = writeln!(g.out, "    movq {}(%rsp), {dst}", 8 * slot);
                    } else {
                        unreachable!("unspilled raw slot {idx}");
                    }
                }
                _ => unreachable!(),
            }
        }

        fn atom_operand(
            g: &mut Gen,
            a: &Atom,
            scratch: &str,
            st: &NatState,
            frame_slot: &[Option<usize>],
        ) -> String {
            match a {
                Atom::Lit(SLit::Int(v)) => {
                    if i32::try_from(*v).is_ok() {
                        format!("${v}")
                    } else {
                        g.mov_src(Src::Imm(*v), scratch);
                        scratch.to_string()
                    }
                }
                Atom::Lit(SLit::Char(ch)) => format!("${}", crate::syntax::lexer::char_code(*ch)),
                Atom::Slot(s) => {
                    let idx = raw_idx(*s);
                    if let Some(&r) = st.reg_of.get(&idx) {
                        r.to_string()
                    } else if let Some(slot) = frame_slot[idx as usize] {
                        format!("{}(%rsp)", 8 * slot)
                    } else {
                        unreachable!("unspilled raw slot {idx}");
                    }
                }
                _ => unreachable!(),
            }
        }

        fn spill_slot(g: &mut Gen, idx: u32, st: &mut NatState, frame_slot: &[Option<usize>]) {
            if let Some(slot) = frame_slot[idx as usize] {
                if !st.spilled.contains(&idx) {
                    if let Some(&r) = st.reg_of.get(&idx) {
                        let _ = writeln!(g.out, "    movq {r}, {}(%rsp)", 8 * slot);
                        st.spilled.insert(idx);
                    }
                }
            }
        }

        fn move_call_args(
            g: &mut Gen,
            args: &[Atom],
            st: &NatState,
            frame_slot: &[Option<usize>],
        ) {
            let k = args.len();
            // Check if any arg reads a CACHE_REGS[0..k] that another arg writes.
            let mut need_stage = false;
            for i in 0..k {
                if let Atom::Slot(s) = args[i] {
                    if let Some(&r) = st.reg_of.get(&raw_idx(s)) {
                        if CACHE_REGS[..k].iter().enumerate().any(|(j, &tr)| j != i && tr == r) {
                            need_stage = true;
                            break;
                        }
                    }
                }
            }
            if !need_stage {
                for (i, a) in args.iter().enumerate() {
                    load_atom(g, a, CACHE_REGS[i], st, frame_slot);
                }
            } else {
                const STAGE: [&str; 4] = ["%rax", "%rcx", "%rdx", "%r11"];
                for (i, a) in args.iter().enumerate() {
                    load_atom(g, a, STAGE[i], st, frame_slot);
                }
                for i in 0..k {
                    let _ = writeln!(g.out, "    movq {}, {}", STAGE[i], CACHE_REGS[i]);
                }
            }
        }

        fn emit_prim_to(
            g: &mut Gen,
            name: &str,
            args: &[Atom],
            dst: &str,
            st: &NatState,
            frame_slot: &[Option<usize>],
        ) {
            let k = int_op(name).expect("validated int_op");
            match k {
                K::Un(op) => {
                    load_atom(g, &args[0], dst, st, frame_slot);
                    let _ = writeln!(g.out, "    {op} {dst}");
                }
                K::Bin(op) => {
                    let commutative = matches!(op, "addq" | "imulq" | "andq" | "orq" | "xorq");
                    let rhs_in_dst = matches!(args[1], Atom::Slot(s) if st.reg_of.get(&raw_idx(s)) == Some(&dst));
                    let (a0, a1) = if commutative && rhs_in_dst { (&args[1], &args[0]) } else { (&args[0], &args[1]) };
                    if op == "imulq" {
                        let rhs_src = atom_operand(g, a1, "%rdx", st, frame_slot);
                        load_atom(g, a0, dst, st, frame_slot);
                        if rhs_src.starts_with('$') {
                            let _ = writeln!(g.out, "    imulq {rhs_src}, {dst}, {dst}");
                        } else {
                            let _ = writeln!(g.out, "    imulq {rhs_src}, {dst}");
                        }
                    } else {
                        let lhs_in_dst = matches!(a0, Atom::Slot(s) if st.reg_of.get(&raw_idx(*s)) == Some(&dst));
                        let a1_in_dst = matches!(a1, Atom::Slot(s) if st.reg_of.get(&raw_idx(*s)) == Some(&dst));
                        if a1_in_dst && !lhs_in_dst {
                            let _ = writeln!(g.out, "    movq {dst}, %rdx");
                            load_atom(g, a0, dst, st, frame_slot);
                            let _ = writeln!(g.out, "    {op} %rdx, {dst}");
                        } else {
                            let rhs_src = atom_operand(g, a1, "%rdx", st, frame_slot);
                            load_atom(g, a0, dst, st, frame_slot);
                            let _ = writeln!(g.out, "    {op} {rhs_src}, {dst}");
                        }
                    }
                }
                K::Cmp(set) | K::CharCmp(set) => {
                    let is_char = matches!(k, K::CharCmp(_));
                    load_atom(g, &args[0], "%rax", st, frame_slot);
                    let rhs = atom_operand(g, &args[1], "%rdx", st, frame_slot);
                    if is_char {
                        load_atom(g, &args[1], "%rdx", st, frame_slot);
                        g.emit("cmpl %edx, %eax");
                    } else if rhs == "$0" {
                        g.emit("testq %rax, %rax");
                    } else {
                        let _ = writeln!(g.out, "    cmpq {rhs}, %rax");
                    }
                    let _ = writeln!(g.out, "    {set} %al");
                    let _ = writeln!(g.out, "    movzbq %al, {dst}");
                }
                _ => unreachable!(),
            }
        }

        fn emit_epilogue(g: &mut Gen, frame_n: usize) {
            if frame_n > 0 {
                let _ = writeln!(g.out, "    addq ${}, %rsp", 8 * frame_n);
            }
            g.emit("ret");
        }

        #[allow(clippy::too_many_arguments)]
        fn emit_expr(
            g: &mut Gen,
            e: &SExpr,
            mut st: NatState,
            native_lbl: &str,
            frame_slot: &[Option<usize>],
            frame_n: usize,
        ) {
            // Fused comparison Case: Case(Prim(cmp), tmp, [Default(Case(Slot(tmp), _, [t, f]))])
            if let SExpr::Case(scrut, tmp, outer_alts) = e {
                if let [SAlt::Default(SExpr::Case(inner_s, _, inner_alts))] = &outer_alts[..] {
                    if *tmp != UNUSED_SLOT && matches!(inner_s.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == *tmp) {
                        if let SExpr::Prim(cmp_name, args) = scrut.as_ref() {
                            if let Some(k @ (K::Cmp(set) | K::CharCmp(set))) = int_op(cmp_name) {
                                let is_char = matches!(k, K::CharCmp(_));
                                let end = inner_alts
                                    .iter()
                                    .position(|a| matches!(a, SAlt::Default(_)))
                                    .map_or(inner_alts.len(), |i| i + 1);
                                let branches = match &inner_alts[..end] {
                                    [SAlt::Lit(Lit::Int(1), t), SAlt::Default(f)]
                                    | [SAlt::Lit(Lit::Int(1), t), SAlt::Lit(Lit::Int(0), f), ..] => Some((t, f)),
                                    [SAlt::Lit(Lit::Int(0), f), SAlt::Default(t)]
                                    | [SAlt::Lit(Lit::Int(0), f), SAlt::Lit(Lit::Int(1), t), ..] => Some((t, f)),
                                    _ => None,
                                };
                                let uses_tmp = |ex: &SExpr| {
                                    g.raw_uses
                                        .get(&(ex as *const SExpr))
                                        .is_none_or(|u| u.binary_search(tmp).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
                                };
                                if let Some((t_body, f_body)) = branches {
                                    if !uses_tmp(t_body) && !uses_tmp(f_body) {
                                        let cc = &set[3..];
                                        if is_char {
                                            load_atom(g, &args[0], "%rax", &st, frame_slot);
                                            load_atom(g, &args[1], "%rdx", &st, frame_slot);
                                            g.emit("cmpl %edx, %eax");
                                        } else {
                                            let lhs_reg = match &args[0] {
                                                Atom::Slot(s) => st.reg_of.get(&raw_idx(*s)).copied(),
                                                _ => None,
                                            };
                                            let lhs = if let Some(r) = lhs_reg {
                                                r.to_string()
                                            } else {
                                                load_atom(g, &args[0], "%rax", &st, frame_slot);
                                                "%rax".to_string()
                                            };
                                            let rhs = atom_operand(g, &args[1], "%rdx", &st, frame_slot);
                                            if rhs == "$0" {
                                                let _ = writeln!(g.out, "    testq {lhs}, {lhs}");
                                            } else {
                                                let _ = writeln!(g.out, "    cmpq {rhs}, {lhs}");
                                            }
                                        }
                                        let t_lbl = g.label("nt");
                                        let _ = writeln!(g.out, "    j{cc} {t_lbl}");
                                        emit_expr(g, f_body, st.clone(), native_lbl, frame_slot, frame_n);
                                        g.put_label(&t_lbl);
                                        emit_expr(g, t_body, st, native_lbl, frame_slot, frame_n);
                                        return;
                                    }
                                }
                            }
                        }
                    }
                }
            }
            match e {
                SExpr::Atom(a) => {
                    load_atom(g, a, "%r14", &st, frame_slot);
                    emit_epilogue(g, frame_n);
                }
                SExpr::Prim(name, args) => {
                    emit_prim_to(g, name, args, "%r14", &st, frame_slot);
                    emit_epilogue(g, frame_n);
                }
                SExpr::CallWorker(_, args) => {
                    move_call_args(g, args, &st, frame_slot);
                    if frame_n > 0 {
                        let _ = writeln!(g.out, "    addq ${}, %rsp", 8 * frame_n);
                    }
                    let _ = writeln!(g.out, "    jmp {native_lbl}");
                }
                SExpr::Case(scrut, bslot, alts) => {
                    if let [SAlt::Default(cont)] = &alts[..] {
                        match scrut.as_ref() {
                            SExpr::CallWorker(_, args) => {
                                // Spill all slots live in `cont` before the call.
                                let to_spill: Vec<u32> = {
                                    let live_in_cont = g.raw_uses.get(&(cont as *const SExpr));
                                    st.reg_of
                                        .keys()
                                        .copied()
                                        .filter(|&idx| {
                                            live_in_cont.is_none_or(|u| u.iter().any(|&r| raw_idx(r) == idx))
                                        })
                                        .collect()
                                };
                                for idx in to_spill {
                                    spill_slot(g, idx, &mut st, frame_slot);
                                }
                                move_call_args(g, args, &st, frame_slot);
                                let _ = writeln!(g.out, "    call {native_lbl}");
                                st.reg_of.clear();
                                if *bslot != UNUSED_SLOT {
                                    let bi = raw_idx(*bslot);
                                    st.reg_of.insert(bi, "%r14");
                                    st.spilled.remove(&bi);
                                }
                                emit_expr(g, cont, st, native_lbl, frame_slot, frame_n);
                                return;
                            }
                            SExpr::Prim(name, args) => {
                                if *bslot == UNUSED_SLOT {
                                    emit_expr(g, cont, st, native_lbl, frame_slot, frame_n);
                                    return;
                                }
                                let bi = raw_idx(*bslot);
                                // Prefer CACHE_REGS[0] if `cont` immediately passes `bslot` as arg 0 of a self-call.
                                let pref_arg0 = match cont {
                                    SExpr::CallWorker(_, cargs) => {
                                        matches!(cargs.first(), Some(Atom::Slot(s)) if raw_idx(*s) == bi)
                                    }
                                    SExpr::Case(sc, _, _) => match sc.as_ref() {
                                        SExpr::CallWorker(_, cargs) => {
                                            matches!(cargs.first(), Some(Atom::Slot(s)) if raw_idx(*s) == bi)
                                        }
                                        _ => false,
                                    },
                                    _ => false,
                                };
                                let dst: &'static str = if pref_arg0 {
                                    // Spill whatever currently sits in CACHE_REGS[0] if needed.
                                    if let Some((&holder, _)) = st.reg_of.iter().find(|&(_, &r)| r == CACHE_REGS[0]) {
                                        if holder != bi {
                                            spill_slot(g, holder, &mut st, frame_slot);
                                        }
                                    }
                                    CACHE_REGS[0]
                                } else {
                                    CACHE_REGS
                                        .iter()
                                        .copied()
                                        .find(|r| st.reg_of.values().all(|v| v != r))
                                        .unwrap_or_else(|| {
                                            // Spill a register with a frame slot to free it.
                                            let victim = st
                                                .reg_of
                                                .iter()
                                                .find(|&(&idx, _)| frame_slot[idx as usize].is_some())
                                                .map(|(&idx, &r)| (idx, r));
                                            if let Some((vidx, vreg)) = victim {
                                                spill_slot(g, vidx, &mut st, frame_slot);
                                                vreg
                                            } else {
                                                "%rcx"
                                            }
                                        })
                                };
                                emit_prim_to(g, name, args, dst, &st, frame_slot);
                                st.reg_of.retain(|_, &mut r| r != dst);
                                if dst != "%rcx" {
                                    st.reg_of.insert(bi, dst);
                                    st.spilled.remove(&bi);
                                } else if let Some(slot) = frame_slot[bi as usize] {
                                    let _ = writeln!(g.out, "    movq %rcx, {}(%rsp)", 8 * slot);
                                    st.spilled.insert(bi);
                                } else {
                                    st.reg_of.insert(bi, "%r14");
                                    let _ = writeln!(g.out, "    movq %rcx, %r14");
                                }
                                emit_expr(g, cont, st, native_lbl, frame_slot, frame_n);
                                return;
                            }
                            SExpr::Atom(a) => {
                                if *bslot != UNUSED_SLOT {
                                    let bi = raw_idx(*bslot);
                                    let dst = CACHE_REGS
                                        .iter()
                                        .copied()
                                        .find(|r| st.reg_of.values().all(|v| v != r))
                                        .unwrap_or("%r14");
                                    load_atom(g, a, dst, &st, frame_slot);
                                    st.reg_of.retain(|_, &mut r| r != dst);
                                    st.reg_of.insert(bi, dst);
                                    st.spilled.remove(&bi);
                                }
                                emit_expr(g, cont, st, native_lbl, frame_slot, frame_n);
                                return;
                            }
                            _ => {}
                        }
                    }
                    // General Case on raw scrutinee with Lit/Default alternatives.
                    match scrut.as_ref() {
                        SExpr::Atom(a) => load_atom(g, a, "%rax", &st, frame_slot),
                        SExpr::Prim(name, args) => emit_prim_to(g, name, args, "%rax", &st, frame_slot),
                        SExpr::CallWorker(_, args) => {
                            let live_keys: Vec<u32> = st.reg_of.keys().copied().collect();
                            for idx in live_keys {
                                spill_slot(g, idx, &mut st, frame_slot);
                            }
                            move_call_args(g, args, &st, frame_slot);
                            let _ = writeln!(g.out, "    call {native_lbl}");
                            st.reg_of.clear();
                            g.emit("movq %r14, %rax");
                        }
                        _ => unreachable!(),
                    }
                    if *bslot != UNUSED_SLOT {
                        let bi = raw_idx(*bslot);
                        if let Some(slot) = frame_slot[bi as usize] {
                            let _ = writeln!(g.out, "    movq %rax, {}(%rsp)", 8 * slot);
                            st.spilled.insert(bi);
                        }
                    }
                    let labels: Vec<String> = alts.iter().map(|_| g.label("na")).collect();
                    for (a, l) in alts.iter().zip(&labels) {
                        match a {
                            SAlt::Lit(Lit::Int(v), _) => {
                                if *v == 0 {
                                    g.emit("testq %rax, %rax");
                                } else if i32::try_from(*v).is_ok() {
                                    let _ = writeln!(g.out, "    cmpq ${v}, %rax");
                                } else {
                                    g.mov_src(Src::Imm(*v), "%rdx");
                                    g.emit("cmpq %rdx, %rax");
                                }
                                let _ = writeln!(g.out, "    je {l}");
                            }
                            SAlt::Lit(Lit::Char(ch), _) => {
                                let _ = writeln!(g.out, "    cmpl ${}, %eax", crate::syntax::lexer::char_code(*ch));
                                let _ = writeln!(g.out, "    je {l}");
                            }
                            SAlt::Default(_) => {
                                let _ = writeln!(g.out, "    jmp {l}");
                                break;
                            }
                            _ => unreachable!(),
                        }
                    }
                    for (a, l) in alts.iter().zip(&labels) {
                        let b = match a {
                            SAlt::Lit(_, b) | SAlt::Default(b) => b,
                            _ => continue,
                        };
                        g.put_label(l);
                        emit_expr(g, b, st.clone(), native_lbl, frame_slot, frame_n);
                    }
                }
                _ => unreachable!(),
            }
        }

        emit_expr(self, body_to_emit, init_state, &native_lbl, &frame_slot, frame_n);
        if !self.cold_out.is_empty() {
            self.out.push_str(&self.cold_out);
            self.cold_out.clear();
        }
        true
    }

    /// Emits a frameless ASCII/Latin-1 fast path before frame allocation and preemption check for
    /// 1-argument `Char` predicates shaped like `isSpace`:
    /// `case ord# c as uc of _ -> case cmp uc bound as b of _ -> case b of 1# -> pure_raw_leaf; _ -> slow`.
    fn try_ord_leaf_fast_exit(&mut self, c: &SClosure, f: Frame, reg_ptrs: bool) -> bool {
        if c.uses_closure
            || c.ret_raw
            || c.arity != 1
            || !c.raw_args.is_empty()
            || !c.raw_free.is_empty()
            || f.s <= f.a
        {
            return false;
        }
        let SExpr::Case(ord_scrut, uc, ord_alts) = &c.body else { return false };
        if *uc & RAW == 0 {
            return false;
        }
        let SExpr::Prim(ord_name, ord_args) = ord_scrut.as_ref() else { return false };
        if ord_name != "ord#" || !matches!(&ord_args[..], [Atom::Slot(1)]) {
            return false;
        }
        let [SAlt::Default(SExpr::Case(cmp_scrut, cb, cmp_alts))] = &ord_alts[..] else {
            return false;
        };
        if *cb & RAW == 0 {
            return false;
        }
        let SExpr::Prim(cmp_name, cmp_args) = cmp_scrut.as_ref() else { return false };
        let Some(K::Cmp(set)) = int_op(cmp_name) else { return false };
        let [Atom::Slot(uc2), Atom::Lit(SLit::Int(bound))] = &cmp_args[..] else {
            return false;
        };
        if *uc2 != *uc {
            return false;
        }
        let [SAlt::Default(SExpr::Case(b_scrut, _, inner_alts))] = &cmp_alts[..] else {
            return false;
        };
        if !matches!(b_scrut.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == *cb) {
            return false;
        }
        let end = inner_alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(inner_alts.len(), |i| i + 1);
        let (t_body, f_body) = match &inner_alts[..end] {
            [SAlt::Lit(Lit::Int(1), t), SAlt::Default(fb)]
            | [SAlt::Lit(Lit::Int(1), t), SAlt::Lit(Lit::Int(0), fb), ..] => (t, fb),
            [SAlt::Lit(Lit::Int(0), fb), SAlt::Default(t)]
            | [SAlt::Lit(Lit::Int(0), fb), SAlt::Lit(Lit::Int(1), t), ..] => (t, fb),
            _ => return false,
        };
        let uses_cb = |e: &SExpr| {
            self.raw_uses
                .get(&(e as *const SExpr))
                .is_none_or(|u| u.binary_search(cb).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
        };
        if uses_cb(t_body) || uses_cb(f_body) {
            return false;
        }
        let fast_p = Pos {
            f: Frame { s: if reg_ptrs { 0 } else { 1 }, a: if reg_ptrs { 0 } else { 1 }, r: 0, has_closure: false },
            mode: Mode::Tail,
            pushed: 0,
        };
        let cc = &set[3..];
        let (fast_branch, fail_cc) = if self.is_pure_raw_leaf(t_body, 1, fast_p) {
            (t_body, Self::negate_cc(cc))
        } else if self.is_pure_raw_leaf(f_body, 1, fast_p) {
            (f_body, cc)
        } else {
            return false;
        };
        let full_lbl = self.label("full");
        if reg_ptrs {
            self.emit("testb $7, %sil");
            let _ = writeln!(self.out, "    jz {full_lbl}");
            self.emit("movq 7(%rsi), %rcx");
            if *bound == 0 {
                self.emit("testq %rcx, %rcx");
            } else {
                let t = self.src_text(Src::Imm(*bound), "%rdx");
                self.emit(&format!("cmpq {t}, %rcx"));
            }
            let _ = writeln!(self.out, "    j{fail_cc} {full_lbl}");
            self.emit("movq %rcx, %rsi");
        } else {
            self.emit("movq 0(%rbp), %rax");
            self.emit("testb $7, %al");
            let _ = writeln!(self.out, "    jz {full_lbl}");
            self.emit("movq 7(%rax), %rsi");
            if *bound == 0 {
                self.emit("testq %rsi, %rsi");
            } else {
                let t = self.src_text(Src::Imm(*bound), "%rdx");
                self.emit(&format!("cmpq {t}, %rsi"));
            }
            let _ = writeln!(self.out, "    j{fail_cc} {full_lbl}");
        }
        self.cache.clear();
        self.cache_put(*uc, CACHE_REGS[0], true);
        self.expr(fast_branch, fast_p);
        self.cache.clear();
        self.known_kind.clear();
        self.put_label(&full_lbl);
        true
    }

    /// Emits a frameless fast-exit before frame allocation and preemption check when a closure
    /// scrutinizes a boxed parameter and has a nullary-constructor leaf branch (e.g. `Tree.Leaf`
    /// returning `0#` in `check`, or `[]` returning `Nothing`/`False`).
    ///
    /// When the closure takes a single boxed argument that is dead after the `Case`, this also
    /// evaluates `THUNK`/`IND` *before* allocating the frame (reusing `0(%rbp)` in place as the
    /// continuation with a 0-word `frame::BODY` descriptor), returning `Some(alts)` so the caller
    /// skips re-evaluating the scrutinee and jumps straight to `self.alts` with `%r14` ready.
    fn try_con_leaf_fast_exit<'a>(&mut self, c: &'a SClosure, f: Frame, reg_ptrs: bool) -> Option<&'a [SAlt]> {
        if c.uses_closure
            || c.arity == 0
            || (!reg_ptrs && !c.raw_args.is_empty())
            || !c.raw_free.is_empty()
            || f.s <= f.a
        {
            return None;
        }
        let SExpr::Case(scrut, bslot, alts) = &c.body else { return None };
        let SExpr::Atom(Atom::Slot(k)) = scrut.as_ref() else { return None };
        if *k & RAW != 0 || *k < 1 || *k > c.arity {
            return None;
        }
        let is_leaf = |e: &SExpr| -> bool {
            if c.ret_raw {
                matches!(e, SExpr::Atom(Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_))))
            } else {
                match e {
                    SExpr::Con(_, a) => a.is_empty(),
                    SExpr::Atom(Atom::Global(g)) => self.nullary_globals.contains_key(g),
                    SExpr::Atom(Atom::Lit(l)) => is_static_slit(l),
                    _ => false,
                }
            }
        };
        let mut found: Option<(&str, &SExpr)> = None;
        for alt in alts {
            match alt {
                SAlt::Con(name, fields, body) if fields.is_empty() && is_leaf(body) => {
                    found = Some((name.as_str(), body));
                    break;
                }
                SAlt::Default(_) => break,
                _ => {}
            }
        }
        let (con_name, leaf) = found?;
        let con_id = self.con_id_imm(con_name);
        let (con_tag, con_total) = self.con_tag_info(con_name);
        let unique_tag = self.con_tag_is_unique(con_name);
        let full_lbl = self.label("full");
        let fast_lbl = self.label("fast");
        let ret_raw = c.ret_raw;
        let arity = c.arity;
        let frameless_eval = c.arity == 1 && c.raw_args.is_empty() && *k == 1 && *bslot == UNUSED_SLOT && {
            let mut uses = crate::fx::FxHashSet::default();
            for a in alts {
                match a {
                    SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => self.slot_uses(b, &mut uses),
                }
            }
            !uses.contains(&1)
        };
        if frameless_eval {
            let eval_lbl = self.label("entry_eval");
            let thunk_lbl = self.label("entry_thunk");
            let cont_lbl = self.label("entry_k");
            let ready_lbl = self.label("entry_ready");
            if reg_ptrs {
                self.emit("movq %rsi, %r14");
            } else {
                self.emit("movq 0(%rbp), %r14");
            }
            self.emit("testb $7, %r14b");
            let _ = writeln!(self.out, "    jz {eval_lbl}");
            self.put_label(&ready_lbl);
            if con_total == 1 {
                let _ = writeln!(self.out, "    jmp {fast_lbl}");
            } else if con_total == 2 {
                let _ = writeln!(self.out, "    testb ${con_tag}, %r14b");
                let _ = writeln!(self.out, "    jnz {fast_lbl}");
            } else if unique_tag {
                self.emit("movl %r14d, %eax");
                self.emit("andl $7, %eax");
                let _ = writeln!(self.out, "    cmpl ${con_tag}, %eax");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            } else {
                let _ = writeln!(self.out, "    leaq -{con_tag}(%r14), %rax");
                self.emit("testb $7, %al");
                let _ = writeln!(self.out, "    jnz {full_lbl}");
                let _ = writeln!(self.out, "    cmpl ${con_id}, 4(%rax)");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            }
            self.put_label(&full_lbl);
            self.emit_cold(|g| {
                g.put_label(&fast_lbl);
                if ret_raw {
                    match leaf {
                        SExpr::Atom(Atom::Lit(SLit::Int(v))) => g.mov_src(Src::Imm(*v), "%r14"),
                        SExpr::Atom(Atom::Lit(SLit::Char(ch))) => {
                            g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), "%r14")
                        }
                        SExpr::Atom(Atom::Lit(SLit::Double(d))) => g.mov_src(Src::Imm(d.to_bits() as i64), "%r14"),
                        _ => unreachable!(),
                    }
                } else {
                    match leaf {
                        SExpr::Con(name, _) => {
                            let id = g.con_id(name);
                            let lbl = g.nullary_con(id);
                            g.emit(&format!("leaq {lbl}(%rip), %r14"));
                        }
                        SExpr::Atom(Atom::Global(gid)) => {
                            let lbl = g.nullary_globals[gid].clone();
                            g.emit(&format!("leaq {lbl}(%rip), %r14"));
                        }
                        SExpr::Atom(Atom::Lit(l)) => {
                            let lbl = g.static_literal_label(l).expect("static literal");
                            g.emit(&format!("leaq {lbl}(%rip), %r14"));
                        }
                        _ => unreachable!(),
                    }
                }
                if !reg_ptrs {
                    g.emit("addq $8, %rbp");
                }
                g.emit("jmp *(%rbp)");
                g.put_label(&eval_lbl);
                let _ = writeln!(g.out, "    cmpb ${THUNK}, (%r14)");
                let _ = writeln!(g.out, "    je {thunk_lbl}");
                let _ = writeln!(g.out, "    cmpb ${IND}, (%r14)");
                let _ = writeln!(g.out, "    jne {ready_lbl}");
                g.emit("movq 8(%r14), %r14");
                g.emit("testb $7, %r14b");
                let _ = writeln!(g.out, "    jnz {ready_lbl}");
                let _ = writeln!(g.out, "    jmp {eval_lbl}");
                g.put_label(&thunk_lbl);
                if reg_ptrs {
                    g.emit("subq $8, %rbp");
                }
                let _ = writeln!(g.out, "    leaq {cont_lbl}(%rip), %rax");
                g.emit("movq %rax, 0(%rbp)");
                g.emit("jmp hsc_enter_thunk");
                let _ = writeln!(g.out, "    .quad {}, 0", frame::BODY);
                g.caf_ret(&cont_lbl, alts);
                g.put_label(&cont_lbl);
                if reg_ptrs {
                    g.emit("addq $8, %rbp");
                }
                let _ = writeln!(g.out, "    jmp {ready_lbl}");
            });
            return Some(alts);
        }
        if reg_ptrs {
            let arg_reg = CACHE_REGS[c.raw_args.len() + (*k - 1) as usize];
            if con_total <= 2 {
                // Tag 0 (THUNK/IND) has bits 0 and 1 clear, so `testb $con_tag` is sound before eval.
                let _ = writeln!(self.out, "    testb ${con_tag}, {}", byte_reg(arg_reg));
                let _ = writeln!(self.out, "    jnz {fast_lbl}");
            } else if unique_tag {
                let _ = writeln!(self.out, "    movl {}, %eax", low32(arg_reg));
                self.emit("andl $7, %eax");
                let _ = writeln!(self.out, "    cmpl ${con_tag}, %eax");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            } else {
                let _ = writeln!(self.out, "    leaq -{con_tag}({arg_reg}), %rax");
                self.emit("testb $7, %al");
                let _ = writeln!(self.out, "    jnz {full_lbl}");
                let _ = writeln!(self.out, "    cmpl ${con_id}, 4(%rax)");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            }
        } else {
            let arg_off = 8 * (*k - 1) as i64;
            let _ = writeln!(self.out, "    movq {arg_off}(%rbp), %rax");
            if con_total <= 2 {
                let _ = writeln!(self.out, "    testb ${con_tag}, %al");
                let _ = writeln!(self.out, "    jnz {fast_lbl}");
            } else if unique_tag {
                self.emit("andl $7, %eax");
                let _ = writeln!(self.out, "    cmpl ${con_tag}, %eax");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            } else {
                let _ = writeln!(self.out, "    subq ${con_tag}, %rax");
                self.emit("testb $7, %al");
                let _ = writeln!(self.out, "    jnz {full_lbl}");
                let _ = writeln!(self.out, "    cmpl ${con_id}, 4(%rax)");
                let _ = writeln!(self.out, "    je {fast_lbl}");
            }
        }
        self.put_label(&full_lbl);
        self.emit_cold(|g| {
            g.put_label(&fast_lbl);
            if ret_raw {
                match leaf {
                    SExpr::Atom(Atom::Lit(SLit::Int(v))) => g.mov_src(Src::Imm(*v), "%r14"),
                    SExpr::Atom(Atom::Lit(SLit::Char(ch))) => {
                        g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), "%r14")
                    }
                    SExpr::Atom(Atom::Lit(SLit::Double(d))) => g.mov_src(Src::Imm(d.to_bits() as i64), "%r14"),
                    _ => unreachable!(),
                }
            } else {
                match leaf {
                    SExpr::Con(name, _) => {
                        let id = g.con_id(name);
                        let lbl = g.nullary_con(id);
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    SExpr::Atom(Atom::Global(gid)) => {
                        let lbl = g.nullary_globals[gid].clone();
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    SExpr::Atom(Atom::Lit(l)) => {
                        let lbl = g.static_literal_label(l).expect("static literal");
                        g.emit(&format!("leaq {lbl}(%rip), %r14"));
                    }
                    _ => unreachable!(),
                }
            }
            if !reg_ptrs {
                let _ = writeln!(g.out, "    addq ${}, %rbp", 8 * arity as i64);
            }
            g.emit("jmp *(%rbp)");
        });
        None
    }

    /// Whether `e` reads any `Atom::Free(_)` capture (requiring slot 0 to remain in the frame).
    fn expr_uses_free(e: &SExpr) -> bool {
        let atom_free = |a: &Atom| matches!(a, Atom::Free(_));
        match e {
            SExpr::Atom(a) => atom_free(a),
            SExpr::App(f, args) => atom_free(f) || args.iter().any(atom_free),
            SExpr::CallWorker(_, args) | SExpr::Con(_, args) | SExpr::Prim(_, args) | SExpr::Jump(_, args) => {
                args.iter().any(atom_free)
            }
            SExpr::Let(binds, body) => {
                binds.iter().any(|(_, b)| b.atoms().iter().any(atom_free)) || Self::expr_uses_free(body)
            }
            SExpr::Case(scrut, _, alts) => {
                Self::expr_uses_free(scrut)
                    || alts.iter().any(|a| match a {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => Self::expr_uses_free(b),
                    })
            }
            SExpr::Closure(c) => c.captures.iter().any(atom_free),
            SExpr::Fail(_) => false,
            SExpr::Join(_, _, code, body) => Self::expr_uses_free(code) || Self::expr_uses_free(body),
        }
    }

    /// Rule A for preemption elision: `!reaches_self` and call-free, non-looping WHNF-returning leaf
    /// (cannot call any function, enter any thunk, or loop).
    fn is_call_free_whnf_leaf(&self, e: &SExpr) -> bool {
        fn walk(g: &Gen, e: &SExpr, in_scrut: bool) -> bool {
            let static_atom = |a: &Atom| !matches!(a, Atom::Lit(l) if !is_static_slit(l));
            match e {
                SExpr::Con(_, args) => args.iter().all(static_atom),
                SExpr::Closure(c) => c.captures.iter().all(static_atom),
                SExpr::Fail(_) => true,
                SExpr::Atom(Atom::Lit(l)) => is_static_slit(l),
                SExpr::Atom(Atom::Slot(_) | Atom::Free(_)) => true,
                SExpr::Atom(Atom::Global(gid)) => g.nullary_globals.contains_key(gid),
                SExpr::Let(binds, body) => {
                    binds.iter().all(|(_, b)| b.atoms().iter().all(static_atom)) && walk(g, body, in_scrut)
                }
                SExpr::Prim(name, args) => {
                    total_raw_op(name, args)
                        || (name == "tagToEnum#" && args.len() == 1 && is_raw(&args[0]))
                }
                SExpr::Case(scrut, _, alts) => {
                    let scrut_ok = match scrut.as_ref() {
                        SExpr::Atom(a) if is_raw(a) => true,
                        _ => walk(g, scrut, true),
                    };
                    scrut_ok
                        && alts.iter().all(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => walk(g, b, in_scrut),
                        })
                }
                SExpr::Join(id, _, code, body) => {
                    count_jumps(code, *id) == 0 && walk(g, code, in_scrut) && walk(g, body, in_scrut)
                }
                SExpr::Jump(_, args) => args.iter().all(static_atom),
                SExpr::App(..) | SExpr::CallWorker(..) => false,
            }
        }
        walk(self, e, false)
    }

    /// Rule B for preemption elision: returns true if every path from entry to any tail self-call
    /// is guaranteed to execute at least one heap `alloc(...)` (which invokes `hsc_gc` ->
    /// `conc::safe_point` on nursery overflow, guaranteeing timely preemption and async exceptions).
    fn always_allocs_before_self(&self, entry_label: &str, self_arity: u32, body: &SExpr) -> bool {
        fn walk(
            g: &Gen,
            entry_label: &str,
            self_arity: u32,
            e: &SExpr,
            joins: &mut HashMap<u32, bool>,
        ) -> bool {
            match e {
                SExpr::App(func, args) => {
                    !(g.known_global_entry(func, args.len()).is_some_and(|(l, _, _)| l == entry_label)
                        && args.len() == self_arity as usize)
                }
                SExpr::CallWorker(w, args) => {
                    if let Some(Some(WorkerInfo { label: l, raw: raw_pos, .. })) = g.workers.get(*w as usize) {
                        let mut reg_raw = 0usize;
                        let mut stack_n = 0u32;
                        for i in 0..args.len() {
                            if raw_pos.get(i).copied().unwrap_or(false) && reg_raw < MAX_REG_RAW_ARGS {
                                reg_raw += 1;
                            } else {
                                stack_n += 1;
                            }
                        }
                        if l == entry_label && stack_n == self_arity {
                            return false;
                        }
                    }
                    true
                }
                SExpr::Jump(id, _) => joins.get(id).copied().unwrap_or(false),
                SExpr::Let(binds, body) => {
                    let mut local_static: HashMap<u32, String> = HashMap::default();
                    let mut allocs = false;
                    for (slot, b) in binds {
                        match b {
                            SBind::Con(name, args)
                                if args.is_empty()
                                    || g.is_static_con_args(name, args, &local_static) =>
                            {
                                local_static.insert(*slot, String::new());
                            }
                            _ => {
                                allocs = true;
                                break;
                            }
                        }
                    }
                    allocs || walk(g, entry_label, self_arity, body, joins)
                }
                SExpr::Join(id, _, code, body) => {
                    let ok = if count_jumps(code, *id) == 0 {
                        walk(g, entry_label, self_arity, code, joins)
                    } else {
                        false
                    };
                    joins.insert(*id, ok);
                    walk(g, entry_label, self_arity, body, joins)
                }
                SExpr::Case(scrut, bslot, alts) => {
                    if *bslot & RAW == 0 {
                        if let SExpr::Prim(name, args) = scrut.as_ref() {
                            let boxed_int_alloc = matches!(
                                int_op(name),
                                Some(
                                    K::Bin(_)
                                        | K::Un(_)
                                        | K::Shift(_)
                                        | K::Div(_)
                                        | K::Clz(_)
                                        | K::Ctz(_)
                                        | K::PopCnt(_)
                                        | K::ByteSwap(_)
                                        | K::Ord
                                )
                            ) && args.len() <= 2;
                            let boxed_dbl_alloc = matches!(
                                double_op(name),
                                Some(D::Bin(_) | D::Sqrt | D::Negate | D::Abs | D::IntToDouble)
                            );
                            if boxed_int_alloc || boxed_dbl_alloc {
                                return true;
                            }
                        }
                    }
                    alts.iter().all(|a| match a {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                            walk(g, entry_label, self_arity, b, joins)
                        }
                    })
                }
                _ => true,
            }
        }
        let mut joins = HashMap::default();
        walk(self, entry_label, self_arity, body, &mut joins)
    }

    /// Whether `body` can execute completely frameless (`f.s == f.a`, `f.r == 0`, `!has_closure`)
    /// with all raw values staying in `CACHE_REGS` (never spilling to stack slots):
    /// - A chain of total raw ops ending in a zero-stack-arg `CallWorker` (e.g. `build` thunks), or
    /// - A chain of total raw ops ending in a fused `Let(binds, Con)` (e.g. `build/worker`).
    fn is_frameless_raw_body(&self, body: &SExpr, arity: u32, in_cache: usize) -> bool {
        if in_cache > CACHE_REGS.len() {
            return false;
        }
        let non_alloc_atom = |a: &Atom| !matches!(a, Atom::Lit(l) if !is_static_slit(l));
        match body {
            SExpr::Case(scrut, b, alts) => {
                if let SExpr::Atom(Atom::Slot(s)) = scrut.as_ref() {
                    if *s & RAW != 0
                        && !alts.is_empty()
                        && alts.iter().all(|a| {
                            let Some(branch) = (match a {
                                SAlt::Lit(_, br) | SAlt::Default(br) => Some(br),
                                SAlt::Con(..) => None,
                            }) else {
                                return false;
                            };
                            let b_unused = *b == UNUSED_SLOT
                                || (*b & RAW != 0
                                    && self
                                        .raw_uses
                                        .get(&(branch as *const SExpr))
                                        .is_some_and(|u| u.binary_search(b).is_err() && u.binary_search(&ALL_LIVE).is_err()));
                            b_unused && self.is_frameless_raw_body(branch, arity, in_cache)
                        })
                    {
                        return true;
                    }
                }
                if *b & RAW == 0 || !matches!(&alts[..], [SAlt::Default(_)]) {
                    return false;
                }
                let (SExpr::Prim(name, args), [SAlt::Default(next)]) = (scrut.as_ref(), &alts[..]) else {
                    return false;
                };
                if !total_raw_op(name, args) {
                    return false;
                }
                let fused_cmp = matches!(int_op(name), Some(K::Cmp(_) | K::CharCmp(_)))
                    && matches!(next, SExpr::Case(s, _, _) if matches!(s.as_ref(), SExpr::Atom(Atom::Slot(k)) if *k == *b));
                let next_cache = if fused_cmp { in_cache } else { in_cache + 1 };
                self.is_frameless_raw_body(next, arity, next_cache)
            }
            SExpr::Atom(a) => {
                arity == 0
                    && non_alloc_atom(a)
                    && matches!(a, Atom::Free(_) | Atom::Global(_) | Atom::Lit(_))
            }
            SExpr::CallWorker(g, args) => {
                if arity != 0 {
                    return false;
                }
                let Some(Some(w)) = self.workers.get(*g as usize) else {
                    return false;
                };
                if w.raw.len() != args.len() {
                    return false;
                }
                let mut reg_raw = 0usize;
                for (i, a) in args.iter().enumerate() {
                    if w.raw[i] && reg_raw < MAX_REG_RAW_ARGS {
                        if !is_raw(a) && !matches!(a, Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_))) {
                            return false;
                        }
                        reg_raw += 1;
                    } else if w.reg_ptrs
                        && non_alloc_atom(a)
                        && matches!(a, Atom::Free(_) | Atom::Global(_) | Atom::Lit(_))
                    {
                        // Pointer arg loaded directly into CACHE_REGS[reg_raw..] without pushing on `%rbp`.
                    } else {
                        return false;
                    }
                }
                true
            }
            SExpr::Let(binds, let_body) => {
                let SExpr::Con(_, cargs) = let_body.as_ref() else {
                    return false;
                };
                if cargs.is_empty() {
                    return false;
                }
                let bind_slots: Vec<u32> = binds.iter().map(|(s, _)| *s).collect();
                let atom_ok = |a: &Atom| -> bool {
                    if !non_alloc_atom(a) {
                        return false;
                    }
                    match a {
                        Atom::Free(_) => false,
                        Atom::Slot(k) if *k & RAW != 0 => true,
                        Atom::Slot(k) => (*k >= 1 && *k <= arity) || bind_slots.contains(k),
                        Atom::Global(_) | Atom::Lit(_) => true,
                    }
                };
                binds.iter().all(|(_, b)| match b {
                    SBind::BoxRaw(r) => *r & RAW != 0,
                    _ => b.atoms().iter().all(atom_ok),
                }) && cargs.iter().all(atom_ok)
            }
            _ => false,
        }
    }

    /// Computes preferred `CACHE_REGS` assignments for `c.raw_free` entries by tracing dataflow
    /// through straight-line raw ops into a tail `CallWorker`'s register raw argument positions,
    /// eliminating register swaps (e.g. `build/worker/closure`).
    fn preferred_raw_free_regs(&self, raw_free: &[(u32, u32)], body: &SExpr) -> Vec<&'static str> {
        let mut origin: HashMap<u32, usize> = HashMap::default();
        for (i, &(_, raw)) in raw_free.iter().enumerate() {
            origin.insert(raw_idx(raw), i);
        }
        let mut cur = body;
        while let SExpr::Case(scrut, b, alts) = cur {
            if *b & RAW == 0 {
                break;
            }
            let (SExpr::Prim(name, args), [SAlt::Default(next)]) = (scrut.as_ref(), &alts[..]) else {
                break;
            };
            if !total_raw_op(name, args) {
                break;
            }
            let mut found = None;
            for a in args {
                if let Atom::Slot(s) = a {
                    if *s & RAW != 0 {
                        if let Some(&orig) = origin.get(&raw_idx(*s)) {
                            if found.is_none() {
                                found = Some(orig);
                            } else if found != Some(orig) {
                                found = None;
                                break;
                            }
                        }
                    }
                }
            }
            if let Some(orig) = found {
                origin.insert(raw_idx(*b), orig);
            }
            cur = next;
        }
        let mut assigned: Vec<Option<&'static str>> = vec![None; raw_free.len()];
        let mut used_regs: Vec<&'static str> = Vec::new();
        if let SExpr::CallWorker(g, args) = cur {
            if let Some(Some(w)) = self.workers.get(*g as usize) {
                let mut reg_i = 0usize;
                for (i, a) in args.iter().enumerate() {
                    if w.raw.get(i).copied().unwrap_or(false) && reg_i < MAX_REG_RAW_ARGS {
                        if let Atom::Slot(s) = a {
                            if *s & RAW != 0 {
                                if let Some(&orig) = origin.get(&raw_idx(*s)) {
                                    let target = CACHE_REGS[reg_i];
                                    if assigned[orig].is_none() && !used_regs.contains(&target) {
                                        assigned[orig] = Some(target);
                                        used_regs.push(target);
                                    }
                                }
                            }
                        }
                        reg_i += 1;
                    }
                }
            }
        }
        assigned
            .into_iter()
            .map(|r| {
                r.unwrap_or_else(|| {
                    let pick = CACHE_REGS
                        .iter()
                        .copied()
                        .find(|cand| !used_regs.contains(cand))
                        .expect("raw_free fits in CACHE_REGS");
                    used_regs.push(pick);
                    pick
                })
            })
            .collect()
    }

    /// Whether `e` executes only straight-line total arithmetic raw ops before unconditionally
    /// entering a `Case` whose scrutinee is an `App` or `CallWorker` (allowing the prologue to
    /// combine the frame allocation and the first continuation push into one `subq`).
    fn body_starts_with_call_case(mut e: &SExpr) -> bool {
        loop {
            match e {
                SExpr::Case(scrut, b, alts) => match scrut.as_ref() {
                    SExpr::CallWorker(..) | SExpr::App(..) => return true,
                    SExpr::Prim(name, args)
                        if *b & RAW != 0
                            && matches!(&alts[..], [SAlt::Default(_)])
                            && total_raw_op(name, args)
                            && !matches!(int_op(name), Some(K::Cmp(_) | K::CharCmp(_)))
                            && !matches!(double_op(name), Some(D::Cmp(_)))
                            && name != "remInt#"
                            && name != "uncheckedIShiftRA#" =>
                    {
                        let [SAlt::Default(next)] = &alts[..] else { unreachable!() };
                        e = next;
                    }
                    _ => return false,
                },
                _ => return false,
            }
        }
    }

    /// A closure's code: the prologue, then its expression in tail position.
    #[cfg(test)]
    fn closure_code(&mut self, label: &str, c: &SClosure, name: &str) {
        self.closure_code_with(label, c, name, RegPtrMode::None);
    }

    fn closure_code_with(&mut self, label: &str, c: &SClosure, name: &str, reg_mode: RegPtrMode) {
        let reg_ptrs_entry = !matches!(reg_mode, RegPtrMode::None);
        let eff_label = match &reg_mode {
            RegPtrMode::GlobalDual(fl) => fl.as_str(),
            _ => label,
        };
        self.current_name = name.to_string();
        self.cur_nslots = c.nslots;
        {
            let (body, mut set) = super::srt::BodySrt::new(c, &self.caf_coll);
            if let Some(w) = self.caf_worker_sets.get(label) {
                set = super::srt::union(&set, w).into();
            }
            self.caf_body = Some(body);
            self.caf_body_set = set;
            self.caf_cont.clear();
        }
        self.known_kind.clear();
        self.known_min.clear();
        self.skip_clear_dead = false;
        self.cont_reused = false;
        self.inline_joins.clear();
        self.rax_slot = None;
        self.deferred_rax_slot = None;
        self.cold_out.clear();
        self.self_dead_state_params = 0;
        self.loop_known_kinds.clear();
        self.self_reg_ptr_args.clear();
        let sel_info = self.selector_info(c);
        if let Some((ref con_name, con_id, _, field_word)) = sel_info {
            if self.unit_mode {
                self.unit_selectors.push((label.to_string(), con_name.clone(), field_word));
            } else {
                self.selectors.push((label.to_string(), con_id, field_word));
            }
        }
        if !reg_ptrs_entry && self.direct_thunk_tail_call(label, c) {
            self.current_self = None;
            return;
        }
        let mut has_closure = c.uses_closure;
        let ptr_slots = if has_closure { c.nslots } else { c.nslots - 1 };
        let mut f = Frame {
            s: ptr_slots + c.nraw,
            a: if reg_ptrs_entry { 0 } else { c.arity },
            r: c.nraw,
            has_closure,
        };
        self.ret_raw = c.ret_raw;
        self.ret_pair = c.ret_pair;
        let has_params = c.arity > 0 || !c.raw_args.is_empty();
        let (reaches_self, loop_written, loop_has_hot_zero) =
            if has_params && c.raw_args.iter().all(|(a, _)| *a == 0) {
                self.analyze_self_loop(eff_label, c.arity, &c.body)
            } else {
                (false, 0, false)
            };
        let loop_lbl = if reaches_self {
            let ll = self.label("loop");
            self.current_self = Some((eff_label.to_string(), ll.clone(), c.arity));
            self.self_dead_state_params = Self::find_dead_state_params(&c.body, c.arity);
            self.loop_known_kinds = self.find_hoistable_loop_kinds(eff_label, c);
            self.self_reg_ptr_args = self.find_self_reg_ptr_args(eff_label, c, &self.loop_known_kinds);
            Some(ll)
        } else {
            self.current_self = None;
            None
        };
        self.raw_uses.clear();
        let mut joins = HashMap::default();
        self.find_raw_uses(&c.body, &mut joins);
        match &reg_mode {
            RegPtrMode::GlobalDual(fast_lbl) => {
                self.put_label(label);
                for i in 0..c.arity {
                    let reg = CACHE_REGS[c.raw_args.len() + i as usize];
                    let _ = writeln!(self.out, "    movq {}(%rbp), {reg}", 8 * i as i64);
                }
                let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * c.arity as i64);
                self.put_label(fast_lbl);
            }
            _ => {
                self.put_label(label);
            }
        }
        if !reg_ptrs_entry && sel_info.is_none() && loop_lbl.is_none() && self.try_emit_native_raw_self_rec(label, c) {
            self.current_self = None;
            return;
        }
        // Frameless fast path for single-capture selector thunks (e.g. `fst`/`snd` in `break`):
        // if `Free(0)` is already the target `CON` (or 1-hop `IND` to it), extract the field and
        // tail-jump to `hsc_eval` without allocating a stack frame.
        if let Some((_, _, ref con_imm, field_word)) = sel_info {
            let sel_slow = self.label("sel_slow");
            let sel_chk = self.label("sel_chk");
            self.emit("movq 16(%r14), %rax");
            self.emit("testb $7, %al");
            let _ = writeln!(self.out, "    jnz {sel_chk}");
            self.emit("testq %rax, %rax");
            let _ = writeln!(self.out, "    je {sel_slow}");
            let _ = writeln!(self.out, "    cmpb ${IND}, (%rax)");
            let _ = writeln!(self.out, "    jne {sel_slow}");
            self.emit("movq 8(%rax), %rax");
            self.emit("testb $7, %al");
            let _ = writeln!(self.out, "    jz {sel_slow}");
            self.put_label(&sel_chk);
            self.emit("andq $-8, %rax");
            let _ = writeln!(self.out, "    cmpb ${CON}, (%rax)");
            let _ = writeln!(self.out, "    jne {sel_slow}");
            let _ = writeln!(self.out, "    cmpl ${con_imm}, 4(%rax)");
            let _ = writeln!(self.out, "    jne {sel_slow}");
            let _ = writeln!(self.out, "    movq {}(%rax), %r14", 8 * field_word as i64);
            self.emit("jmp hsc_eval");
            self.put_label(&sel_slow);
        }
        // Frameless fast-exits before frame allocation & preemption check.
        let mut body_to_emit = &c.body;
        let mut entry_eval_alts: Option<&[SAlt]> = None;
        if sel_info.is_none() && loop_lbl.is_none() && c.ret_pair.is_none() {
            if let Some(rest) = self.try_raw_cmp_fast_exit(c, reg_ptrs_entry) {
                body_to_emit = rest;
            } else if !self.try_ord_leaf_fast_exit(c, f, reg_ptrs_entry) {
                entry_eval_alts = self.try_con_leaf_fast_exit(c, f, reg_ptrs_entry);
            }
        }
        let skip_preempt = if reaches_self {
            self.always_allocs_before_self(eff_label, c.arity, body_to_emit)
        } else {
            (c.nslots == c.arity + 1 && c.nraw == 0 && !has_closure && Self::is_pure_leaf_case(body_to_emit))
                || self.is_call_free_whnf_leaf(body_to_emit)
        };
        // Frameless execution for closures whose hot body never touches local/raw stack slots
        // (e.g. raw-capture thunks tail-calling a worker, leaf thunks reading captures from `%r14`,
        // or fused Let+Con leaf allocators): on cold GC, `alloc` pushes/pops raw regs dynamically.
        let frameless = !reg_ptrs_entry
            && sel_info.is_none()
            && loop_lbl.is_none()
            && c.ret_pair.is_none()
            && entry_eval_alts.is_none()
            && (!has_params || skip_preempt)
            && c.raw_args.iter().all(|(a, _)| *a == 0)
            && c.raw_args.len() + c.raw_free.len() <= CACHE_REGS.len()
            && (c.arity == 0 || !Self::expr_uses_free(body_to_emit))
            && self.is_frameless_raw_body(body_to_emit, c.arity, c.raw_args.len() + c.raw_free.len());
        if frameless {
            has_closure = false;
            f = Frame { s: c.arity, a: c.arity, r: 0, has_closure: false };
            self.cur_nslots = c.arity + 1;
        }
        let pre_push_cont = !frameless
            && loop_lbl.is_none()
            && entry_eval_alts.is_none()
            && f.s > f.a
            && Self::body_starts_with_call_case(body_to_emit);
        let base_p = Pos { f, mode: Mode::Tail, pushed: 0 };
        let p = Pos { f, mode: Mode::Tail, pushed: if pre_push_cont { 1 } else { 0 } };
        if pre_push_cont {
            self.cont_reused = true;
        }
        // R1 is the closure (if used); stack arguments sit above the new frame.
        if f.s > f.a {
            let extra = if pre_push_cont { 1 } else { 0 };
            let _ = writeln!(self.out, "    subq ${}, %rbp", 8 * ((f.s - f.a) as i64 + extra));
        }
        if has_closure {
            let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(0));
        }
        if loop_lbl.is_some() {
            for &(free_idx, raw) in &c.raw_free {
                let off = 8 * (2 + free_idx) as i64;
                let _ = writeln!(self.out, "    movq {off}(%r14), %rcx");
                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", f.off(raw));
            }
        }
        let mut pre_safe = SafeSlots::EMPTY;
        let hoisted = self.loop_known_kinds.clone();
        let loop_reg_ptrs = self.self_reg_ptr_args.clone();
        if let Some(ll) = &loop_lbl {
            // Spill register-passed pointer parameters once in the loop pre-header so `pre_eval`
            // and GC always see valid stack slots for `1..=c.arity`, except loop-varying reg-ptrs
            // kept in their exact entry register when no `hoisted` pre-eval exists.
            if reg_ptrs_entry {
                for k in 1..=c.arity {
                    let reg = CACHE_REGS[c.raw_args.len() + (k - 1) as usize];
                    let stay_in_reg = hoisted.is_empty()
                        && loop_reg_ptrs.iter().any(|&(s, r, inv)| s == k && r == reg && !inv);
                    if !stay_in_reg {
                        let _ = writeln!(self.out, "    movq {reg}, {}(%rbp)", f.off(k));
                        pre_safe.set(k);
                    }
                }
            }
            // Hoist zeroing of cold local pointer slots never written on any path back to `.Lloop`
            // so loops with hot calls/GC points don't re-zero them on every iteration.
            if c.nslots <= 64 && loop_has_hot_zero {
                for k in (c.arity + 1)..c.nslots {
                    let bit = 1u64 << k;
                    if loop_written & bit == 0 {
                        let _ = writeln!(self.out, "    movq $0, {}(%rbp)", f.off(k));
                        pre_safe.set(k);
                    }
                }
            }
            for &(slot, _kind) in &hoisted {
                let pre_eval = self.label("pre_eval");
                let pre_ok = self.label("pre_ok");
                let pre_k = self.label("pre_k");
                let off = f.off(slot);
                let _ = writeln!(self.out, "    movq {off}(%rbp), %rax");
                self.emit("testb $7, %al");
                let _ = writeln!(self.out, "    jz {pre_eval}");
                self.put_label(&pre_ok);
                let raw_args = &c.raw_args;
                let nslots = c.nslots;
                let size = f.size_word();
                self.emit_cold(|g| {
                    g.put_label(&pre_eval);
                    for (i, &(_, raw)) in raw_args.iter().enumerate() {
                        let _ = writeln!(g.out, "    movq {}, {}(%rbp)", CACHE_REGS[i], f.off(raw));
                    }
                    for k in (f.a + 1)..nslots {
                        if !pre_safe.get(k) {
                            let _ = writeln!(g.out, "    movq $0, {}(%rbp)", f.off(k));
                        }
                    }
                    let _ = writeln!(g.out, "    movq {off}(%rbp), %r14");
                    g.emit("subq $8, %rbp");
                    let _ = writeln!(g.out, "    leaq {pre_k}(%rip), %rax");
                    g.emit("movq %rax, (%rbp)");
                    g.emit("jmp hsc_eval");
                    let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                    g.put_label(&pre_k);
                    g.emit("addq $8, %rbp");
                    let _ = writeln!(g.out, "    movq %r14, {off}(%rbp)");
                    for (i, &(_, raw)) in raw_args.iter().enumerate() {
                        let _ = writeln!(g.out, "    movq {}(%rbp), {}", f.off(raw), CACHE_REGS[i]);
                    }
                    let _ = writeln!(g.out, "    jmp {pre_ok}");
                });
            }
            for &(slot, reg, inv) in &loop_reg_ptrs {
                let already_in_reg = reg_ptrs_entry
                    && hoisted.is_empty()
                    && !inv
                    && CACHE_REGS.get(c.raw_args.len() + (slot - 1) as usize) == Some(&reg);
                if !already_in_reg {
                    let _ = writeln!(self.out, "    movq {}(%rbp), {reg}", f.off(slot));
                }
            }
            self.emit(".p2align 4");
            self.put_label(ll);
            self.known_min.clear();
            for &(slot, kind) in &hoisted {
                self.known_kind.insert(slot, KnownVal::Kind(kind));
            }
        }
        // For frames with <= SAFE_SLOTS_MAX pointer slots, local pointer slots are zeroed lazily
        // right before GC-capable points (and on cold slow paths) instead of eagerly on entry.
        if self.cur_nslots <= SAFE_SLOTS_MAX {
            self.safe_slots = pre_safe;
        } else {
            let count = self.cur_nslots.saturating_sub(f.a + 1);
            if count > 0 {
                self.emit_zero_slot_range(p.slot_off(f.a + 1), count);
            }
            self.safe_slots = SafeSlots::ALL;
        }
        // A worker's first `MAX_REG_RAW_ARGS` raw parameters arrive directly in `CACHE_REGS[0..]`
        // (`arg == 0`); any further ones arrive in stack argument slots and move to raw slots.
        self.cache.clear();
        let mut reg_idx = 0usize;
        for &(arg, raw) in &c.raw_args {
            if arg == 0 {
                self.cache_put(raw, CACHE_REGS[reg_idx], true);
                reg_idx += 1;
            } else {
                let r = if self.cache.len() < CACHE_REGS.len() { Some(self.fresh_reg(p, &[])) } else { None };
                match r {
                    Some(r) => {
                        let _ = writeln!(self.out, "    movq {}(%rbp), {r}", p.slot_off(arg));
                        self.cache_put(raw, r, true);
                    }
                    None => {
                        let _ = writeln!(self.out, "    movq {}(%rbp), %rcx", p.slot_off(arg));
                        let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(raw));
                    }
                }
                let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(arg));
            }
        }
        if loop_lbl.is_none() {
            let pref = if c.raw_args.is_empty() && c.raw_free.len() <= CACHE_REGS.len() {
                Some(self.preferred_raw_free_regs(&c.raw_free, body_to_emit))
            } else {
                None
            };
            for (idx, &(free_idx, raw)) in c.raw_free.iter().enumerate() {
                let off = 8 * (2 + free_idx) as i64;
                if let Some(ref regs) = pref {
                    let r = regs[idx];
                    let _ = writeln!(self.out, "    movq {off}(%r14), {r}");
                    self.cache_put(raw, r, true);
                } else if self.cache.len() < CACHE_REGS.len() {
                    let r = self.fresh_reg(p, &[]);
                    let _ = writeln!(self.out, "    movq {off}(%r14), {r}");
                    self.cache_put(raw, r, true);
                } else {
                    let _ = writeln!(self.out, "    movq {off}(%r14), %rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(raw));
                }
            }
        }
        if loop_lbl.is_some() {
            for &(slot, reg, inv) in &loop_reg_ptrs {
                self.cache_put(slot, reg, !inv);
            }
        } else if reg_ptrs_entry && entry_eval_alts.is_none() {
            for k in 1..=c.arity {
                self.cache_put(k, CACHE_REGS[c.raw_args.len() + (k - 1) as usize], true);
            }
        }
        // A function's entry is a preemption point (inline arithmetic has none, and every loop
        // goes through one): at the end of a time slice another thread runs, and an exception
        // thrown to this one is raised. Yield stub is emitted out-of-line in `cold_out`.
        // Call-free WHNF leaves (Rule A) and self-loops that allocate on every iteration before
        // recursing (Rule B, checked inside `hsc_gc`) skip the check safely.
        if has_params && !skip_preempt {
            let yield_lbl = self.label("yield");
            let resume_lbl = self.label("resume");
            self.emit("cmpb $0, hsc_preempt(%rip)");
            let _ = writeln!(self.out, "    jne {yield_lbl}");
            self.put_label(&resume_lbl);
            let cached = self.cache.clone();
            let preserve_r14_in_arg1 = entry_eval_alts.is_some();
            self.emit_cold(|g| {
                g.put_label(&yield_lbl);
                if pre_push_cont {
                    g.emit("addq $8, %rbp");
                }
                if preserve_r14_in_arg1 {
                    let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", f.off(1));
                    g.mark_slot_safe(1);
                }
                g.save_cache(&cached, base_p);
                g.zero_unsafe_slots(base_p, false);
                g.rt_call("hsc_yield", base_p, 0);
                g.reload_cache(&cached, base_p);
                if preserve_r14_in_arg1 {
                    let _ = writeln!(g.out, "    movq {}(%rbp), %r14", f.off(1));
                    if reg_ptrs_entry {
                        let _ = writeln!(g.out, "    movq $0, {}(%rbp)", f.off(1));
                    }
                }
                if pre_push_cont {
                    g.emit("subq $8, %rbp");
                }
                let _ = writeln!(g.out, "    jmp {resume_lbl}");
            });
        }
        if let Some(alts) = entry_eval_alts {
            if !reg_ptrs_entry {
                // Slot 1 may hold the `.Lentry_k` return address if the arg was a thunk; clear it
                // before dispatching on `%r14` (guaranteed WHNF and never read via slot 1).
                let _ = writeln!(self.out, "    movq $0, {}(%rbp)", f.off(1));
            }
            self.caf_here = None;
            self.alts(alts, UNUSED_SLOT, p, None);
        } else {
            self.expr(body_to_emit, p);
        }
        debug_assert!(!self.cont_reused, "unconsumed cont_reused in {}", self.current_name);
        if !self.cold_out.is_empty() {
            self.out.push_str(&self.cold_out);
            self.cold_out.clear();
        }
        self.current_self = None;
        self.self_dead_state_params = 0;
        self.loop_known_kinds.clear();
        self.self_reg_ptr_args.clear();
    }

    /// Leaves a WHNF value in R1 as the result of the expression.
    fn ret(&mut self, p: Pos) {
        match p.mode {
            Mode::Tail => {
                if p.f.s > 0 {
                    let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * p.f.s as i64);
                }
                self.emit("jmp *(%rbp)");
            }
            Mode::Scrut => self.emit("jmp *(%rbp)"),
        }
    }

    /// Evaluates the value in R1 (possibly a thunk) as the result of the expression.
    fn eval_result(&mut self, p: Pos) {
        if p.mode == Mode::Tail && p.f.s > 0 {
            let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * p.f.s as i64);
        }
        self.emit("jmp hsc_eval");
    }

    fn known_global_entry(&self, func: &Atom, nargs: usize) -> Option<(&str, bool, bool)> {
        let Atom::Global(index) = func else { return None };
        let (arity, entry, uses_closure, fast_lbl) = self.known_globals.get(*index as usize)?;
        if *arity > 0 && *arity as usize == nargs {
            if let Some(fl) = fast_lbl {
                Some((fl.as_str(), *uses_closure, true))
            } else {
                Some((entry.as_str(), *uses_closure, false))
            }
        } else {
            None
        }
    }

    fn known_global_slow_entry(&self, func: &Atom, nargs: usize) -> Option<(&str, bool)> {
        let Atom::Global(index) = func else { return None };
        let (arity, entry, uses_closure, _) = self.known_globals.get(*index as usize)?;
        (*arity > 0 && *arity as usize == nargs).then_some((entry.as_str(), *uses_closure))
    }

    /// Generates an expression. Only straight-line raw arithmetic, a case of a raw number, a
    /// tail call, and a worker call use the numbers cached in registers; anything else finds them
    /// in their slots. Every expression ends in a transfer of control, so nothing is cached after it.
    fn expr(&mut self, e: &SExpr, p: Pos) {
        // What the code from here may load: this expression's, and what follows the enclosing
        // scrutinees (the table of the runtime calls made while generating it, `caf_resume`).
        let saved_here = self.caf_here.take();
        if let Some(body) = self.caf_body.as_mut() {
            let own = body.node(e, &self.caf_coll);
            self.caf_here = Some(match self.caf_cont.last() {
                Some(outer) if !outer.is_empty() => super::srt::union(&own, outer).into(),
                _ => own,
            });
        }
        self.drop_dead(e, p);
        if !self.keeps_cache(e, p) {
            self.flush(p);
        }
        self.expr_node(e, p);
        self.cache.clear();
        self.caf_here = saved_here;
    }

    /// Records the frame slots (raw and boxed pointer) each expression in `e` uses (its own,
    /// and those of the join points it jumps to), answering `e`'s.
    fn find_raw_uses(&mut self, e: &SExpr, joins: &mut HashMap<u32, Vec<u32>>) -> Vec<u32> {
        let mut out: Vec<u32> = Vec::new();
        let atom = |a: &Atom, out: &mut Vec<u32>| {
            if let Atom::Slot(k) = a {
                out.push(*k);
            }
        };
        match e {
            SExpr::Atom(a) => atom(a, &mut out),
            SExpr::App(f, args) => {
                atom(f, &mut out);
                args.iter().for_each(|a| atom(a, &mut out));
            }
            SExpr::CallWorker(_, args) | SExpr::Con(_, args) | SExpr::Prim(_, args) => args.iter().for_each(|a| atom(a, &mut out)),
            SExpr::Let(binds, body) => {
                for (_, b) in binds {
                    if let SBind::BoxRaw(r) = b {
                        out.push(*r);
                    } else {
                        b.atoms().iter().for_each(|a| atom(a, &mut out));
                    }
                }
                out.extend(self.find_raw_uses(body, joins));
                out.retain(|&s| {
                    s == ALL_LIVE
                        || !binds.iter().any(|(bs, _)| *bs != UNUSED_SLOT && same_cache_slot(s, *bs))
                });
            }
            SExpr::Case(scrut, bslot, alts) => {
                let mut alt_uses = Vec::new();
                for a in alts {
                    match a {
                        SAlt::Con(_, slots, b) => {
                            let mut bu = self.find_raw_uses(b, joins);
                            if slots.iter().any(|&sl| sl != UNUSED_SLOT) {
                                bu.retain(|&s| {
                                    s == ALL_LIVE
                                        || !slots
                                            .iter()
                                            .any(|&sl| sl != UNUSED_SLOT && same_cache_slot(s, sl))
                                });
                            }
                            alt_uses.extend(bu);
                        }
                        SAlt::Lit(_, b) | SAlt::Default(b) => {
                            alt_uses.extend(self.find_raw_uses(b, joins));
                        }
                    }
                }
                if *bslot != UNUSED_SLOT {
                    alt_uses.retain(|&s| s == ALL_LIVE || !same_cache_slot(s, *bslot));
                }
                out.extend(alt_uses);
                out.extend(self.find_raw_uses(scrut, joins));
            }
            SExpr::Closure(c) => c.captures.iter().for_each(|a| atom(a, &mut out)),
            SExpr::Fail(_) => {}
            SExpr::Join(id, params, code, body) => {
                joins.insert(*id, Vec::new());
                let mut uses = self.find_raw_uses(code, joins);
                if !params.is_empty() {
                    uses.retain(|&s| {
                        s == ALL_LIVE
                            || !params.iter().any(|&p| p != UNUSED_SLOT && same_cache_slot(s, p))
                    });
                }
                joins.insert(*id, uses.clone());
                if !uses.is_empty() {
                    let mut reaching = crate::fx::FxHashSet::default();
                    reaching.insert(*id);
                    Self::propagate_join_uses(&mut self.raw_uses, code, &mut reaching, &uses);
                }
                out.extend(uses);
                out.extend(self.find_raw_uses(body, joins));
            }
            SExpr::Jump(id, args) => {
                args.iter().for_each(|a| atom(a, &mut out));
                // A join point defined outside the body (none should be): everything is live.
                match joins.get(id) {
                    Some(u) => out.extend(u.iter().copied()),
                    None => out.push(ALL_LIVE),
                }
            }
        }
        out.sort_unstable();
        out.dedup();
        self.raw_uses.insert(e as *const SExpr, out.clone());
        out
    }

    /// Linearly propagates a recursive join point's free slot uses along back-edge paths in `code`
    /// without re-traversing nested joins exponentially.
    fn propagate_join_uses(
        raw_uses: &mut HashMap<*const SExpr, Vec<u32>>,
        e: &SExpr,
        reaching: &mut crate::fx::FxHashSet<u32>,
        extra: &[u32],
    ) -> bool {
        if extra.is_empty() {
            return false;
        }
        let mut add_extra = extra;
        let filtered_buf: Vec<u32>;
        let reaches = match e {
            SExpr::Atom(_)
            | SExpr::App(..)
            | SExpr::CallWorker(..)
            | SExpr::Con(..)
            | SExpr::Prim(..)
            | SExpr::Closure(_)
            | SExpr::Fail(_) => false,
            SExpr::Jump(id, _) => reaching.contains(id),
            SExpr::Let(binds, body) => {
                let body_extra: &[u32] = if binds.iter().any(|(bs, _)| *bs != UNUSED_SLOT) {
                    filtered_buf = extra
                        .iter()
                        .copied()
                        .filter(|&s| {
                            s == ALL_LIVE
                                || !binds
                                    .iter()
                                    .any(|(bs, _)| *bs != UNUSED_SLOT && same_cache_slot(s, *bs))
                        })
                        .collect();
                    &filtered_buf
                } else {
                    extra
                };
                let r = !body_extra.is_empty()
                    && Self::propagate_join_uses(raw_uses, body, reaching, body_extra);
                if r {
                    add_extra = body_extra;
                }
                r
            }
            SExpr::Case(scrut, bslot, alts) => {
                let alt_extra: &[u32] = if *bslot != UNUSED_SLOT {
                    filtered_buf = extra
                        .iter()
                        .copied()
                        .filter(|&s| s == ALL_LIVE || !same_cache_slot(s, *bslot))
                        .collect();
                    &filtered_buf
                } else {
                    extra
                };
                let mut any_alt = false;
                if !alt_extra.is_empty() {
                    for a in alts {
                        match a {
                            SAlt::Con(_, slots, b) => {
                                let con_buf: Vec<u32>;
                                let con_extra: &[u32] = if slots.iter().any(|&sl| sl != UNUSED_SLOT) {
                                    con_buf = alt_extra
                                        .iter()
                                        .copied()
                                        .filter(|&s| {
                                            s == ALL_LIVE
                                                || !slots.iter().any(|&sl| {
                                                    sl != UNUSED_SLOT && same_cache_slot(s, sl)
                                                })
                                        })
                                        .collect();
                                    &con_buf
                                } else {
                                    alt_extra
                                };
                                if !con_extra.is_empty()
                                    && Self::propagate_join_uses(raw_uses, b, reaching, con_extra)
                                {
                                    any_alt = true;
                                }
                            }
                            SAlt::Lit(_, b) | SAlt::Default(b) => {
                                if Self::propagate_join_uses(raw_uses, b, reaching, alt_extra) {
                                    any_alt = true;
                                }
                            }
                        }
                    }
                }
                let in_scrut = Self::propagate_join_uses(raw_uses, scrut, reaching, extra);
                if any_alt && !in_scrut {
                    add_extra = alt_extra;
                }
                any_alt || in_scrut
            }
            SExpr::Join(id, params, code, body) => {
                if reaching.contains(id) {
                    return false;
                }
                let code_extra: &[u32] = if params.iter().any(|&p| p != UNUSED_SLOT) {
                    filtered_buf = extra
                        .iter()
                        .copied()
                        .filter(|&s| {
                            s == ALL_LIVE
                                || !params
                                    .iter()
                                    .any(|&p| p != UNUSED_SLOT && same_cache_slot(s, p))
                        })
                        .collect();
                    &filtered_buf
                } else {
                    extra
                };
                let in_code = !code_extra.is_empty()
                    && Self::propagate_join_uses(raw_uses, code, reaching, code_extra);
                if in_code {
                    reaching.insert(*id);
                }
                let in_body = Self::propagate_join_uses(raw_uses, body, reaching, extra);
                if in_code {
                    reaching.remove(id);
                }
                if in_code && !in_body {
                    add_extra = code_extra;
                }
                in_code || in_body
            }
        };
        if reaches && !add_extra.is_empty() {
            if let Some(u) = raw_uses.get_mut(&(e as *const SExpr)) {
                u.extend_from_slice(add_extra);
                u.sort_unstable();
                u.dedup();
            }
        }
        reaches
    }

    /// Whether slot `k` (raw or boxed pointer) may be used by `e` or by what follows it (for a
    /// scrutinee, the enclosing cases' alternatives).
    fn raw_live(&self, k: u32, e: &SExpr, p: Pos) -> bool {
        let Some(uses) = self.raw_uses.get(&(e as *const SExpr)) else { return true };
        if uses.binary_search(&k).is_ok() || uses.binary_search(&ALL_LIVE).is_ok() {
            return true;
        }
        p.mode == Mode::Scrut && self.live.last().is_none_or(|l| l.contains(&k) || l.contains(&ALL_LIVE))
    }

    /// Forgets the cached values that neither `e` nor what follows it uses.
    fn drop_dead(&mut self, e: &SExpr, p: Pos) {
        let cache = std::mem::take(&mut self.cache);
        self.cache = cache.into_iter().filter(|c| self.raw_live(c.slot, e, p)).collect();
    }

    /// Whether an expression's code reads or preserves cached values in `CACHE_REGS` (see `expr`).
    fn keeps_cache(&self, e: &SExpr, p: Pos) -> bool {
        let tail = p.mode == Mode::Tail;
        // Atoms that are loaded without calling the runtime.
        let plain = |a: &Atom| !matches!(a, Atom::Lit(l) if !is_static_slit(l));
        let no_rt_lit_alt = |alts: &[SAlt]| {
            !alts.iter().any(|a| {
                matches!(a, SAlt::Lit(l, _) if !matches!(l, Lit::Int(_) | Lit::Char(_) | Lit::Double(_)))
            })
        };
        match e {
            SExpr::Case(scrut, _, alts) => match scrut.as_ref() {
                SExpr::Prim(..) => no_rt_lit_alt(alts),
                SExpr::Atom(a) => {
                    is_raw(a)
                        || (matches!(a, Atom::Slot(_) | Atom::Free(_) | Atom::Global(_)) && no_rt_lit_alt(alts))
                }
                SExpr::CallWorker(_, args) => args.iter().all(plain),
                SExpr::App(f, args) => plain(f) && args.iter().all(plain),
                _ => false,
            },
            SExpr::Atom(Atom::Slot(k)) => *k & RAW != 0 || tail,
            SExpr::Atom(Atom::Free(_) | Atom::Global(_)) => tail,
            SExpr::Atom(Atom::Lit(l)) => {
                (tail && self.ret_raw && matches!(l, SLit::Int(_) | SLit::Char(_) | SLit::Double(_)))
                    || (tail && is_static_slit(l))
            }
            SExpr::App(f, args) => plain(f) && args.iter().all(plain),
            SExpr::CallWorker(_, args) => args.iter().all(plain),
            SExpr::Let(binds, _) => binds.iter().all(|(_, b)| b.atoms().iter().all(plain)),
            SExpr::Con(_, args) => args.iter().all(plain),
            SExpr::Closure(c) => c.captures.iter().all(plain),
            SExpr::Prim(name, args) => tail && name == "tagToEnum#" && args.len() == 1 && is_raw(&args[0]),
            SExpr::Join(..) => true,
            SExpr::Jump(id, args) => args.is_empty() && self.inline_joins.contains_key(id),
            _ => false,
        }
    }

    /// The register holding slot `k`'s value (raw or boxed pointer), if one does.
    fn cached(&self, k: u32) -> Option<&'static str> {
        self.cache.iter().find(|c| c.slot == k).map(|c| c.reg)
    }

    /// Stores the cached values their slots may not have yet, and forgets the registers.
    fn flush(&mut self, p: Pos) {
        for c in std::mem::take(&mut self.cache) {
            if c.dirty {
                self.emit(&format!("movq {}, {}", c.reg, p.slot(c.slot)));
                if c.slot & RAW == 0 {
                    self.mark_slot_safe(c.slot);
                }
            }
        }
    }

    /// In `Mode::Scrut`, stores only the dirty cached slots that are still live after the
    /// scrutinee returns, keeping the cache entries intact for argument moves.
    fn flush_live_raws(&mut self, p: Pos) {
        let live = self.live.last();
        let mut newly_safe = SafeSlots::EMPTY;
        for c in &mut self.cache {
            if c.dirty && live.is_none_or(|l| l.contains(&c.slot) || l.contains(&ALL_LIVE)) {
                let _ = writeln!(self.out, "    movq {}, {}(%rbp)", c.reg, p.slot_off(c.slot));
                if c.slot != UNUSED_SLOT && c.slot & RAW == 0 && c.slot < SAFE_SLOTS_MAX {
                    newly_safe.set(c.slot);
                }
                c.dirty = false;
            }
        }
        self.safe_slots.union_assign(newly_safe);
    }

    /// A cache register for a new value, none of `avoid`: a free one, or an evicted entry (preferring
    /// boxed pointers over raw numbers, oldest first, storing dirty entries to their stack slots).
    fn fresh_reg(&mut self, p: Pos, avoid: &[&str]) -> &'static str {
        if let Some(r) = CACHE_REGS.iter().find(|r| !avoid.contains(r) && self.cache.iter().all(|c| c.reg != **r)) {
            return r;
        }
        let i = self
            .cache
            .iter()
            .position(|c| c.slot & RAW == 0 && !avoid.contains(&c.reg))
            .or_else(|| self.cache.iter().position(|c| !avoid.contains(&c.reg)))
            .expect("internal: no cache register");
        let c = self.cache.remove(i);
        if c.dirty {
            self.emit(&format!("movq {}, {}", c.reg, p.slot(c.slot)));
            if c.slot & RAW == 0 {
                self.mark_slot_safe(c.slot);
            }
        }
        c.reg
    }

    /// Records that `reg` holds slot `k`'s value; `dirty` when the stack slot does not have it.
    fn cache_put(&mut self, k: u32, reg: &'static str, dirty: bool) {
        if dirty && k & RAW != 0 {
            let idx = raw_idx(k);
            self.xmm_shadow.retain(|&(s, _)| raw_idx(s) != idx);
            // A new value: a lower bound proved for the slot's previous value no longer holds.
            // Producers that know a bound for the new value set it after this.
            self.known_min.retain(|&(s, _)| s != idx);
        }
        self.cache.retain(|c| !same_cache_slot(c.slot, k) && c.reg != reg);
        self.cache.push(Cached { slot: k, reg, dirty });
    }

    /// A raw operand (a raw slot, kept in a cache register from now on, or a literal).
    fn raw_src(&mut self, a: &Atom, p: Pos, avoid: &[&str]) -> Src {
        match a {
            Atom::Slot(k) if k & RAW != 0 => {
                if let Some(i) = self.cache.iter().position(|c| c.slot == *k) {
                    // Used now: the last to be evicted.
                    let c = self.cache.remove(i);
                    self.cache.push(c);
                    return Src::Reg(c.reg);
                }
                let r = self.fresh_reg(p, avoid);
                self.emit(&format!("movq {}, {r}", p.slot(*k)));
                self.cache_put(*k, r, false);
                Src::Reg(r)
            }
            Atom::Lit(SLit::Int(v)) => Src::Imm(*v),
            Atom::Lit(SLit::Char(c)) => Src::Imm(crate::syntax::lexer::char_code(*c) as i64),
            Atom::Lit(SLit::Double(d)) => Src::Imm(d.to_bits() as i64),
            other => panic!("internal: raw operand {other:?}"),
        }
    }

    /// `movq src, dst` for a raw operand.
    fn mov_src(&mut self, s: Src, dst: &str) {
        match s {
            Src::Reg(r) => self.emit(&format!("movq {r}, {dst}")),
            Src::Imm(v) if i32::try_from(v).is_ok() => self.emit(&format!("movq ${v}, {dst}")),
            Src::Imm(v) => self.emit(&format!("movabsq ${v}, {dst}")),
        }
    }

    /// A raw operand as the source of a two-operand instruction (a large immediate goes through
    /// `scratch` first).
    fn src_text(&mut self, s: Src, scratch: &str) -> String {
        match s {
            Src::Reg(r) => r.to_string(),
            Src::Imm(v) if i32::try_from(v).is_ok() => format!("${v}"),
            Src::Imm(v) => {
                self.emit(&format!("movabsq ${v}, {scratch}"));
                scratch.to_string()
            }
        }
    }

    fn load_raw_xmm(&mut self, a: &Atom, p: Pos, xmm: &str) {
        match a {
            Atom::Slot(k) if *k & RAW != 0 => {
                if let Some(r) = self.cached(*k) {
                    self.emit(&format!("movq {r}, {xmm}"));
                } else {
                    self.emit(&format!("movsd {}, {xmm}", p.slot(*k)));
                }
            }
            _ => match self.atom_lit(a) {
                Some(SLit::Double(v)) => {
                    let bits = v.to_bits();
                    if bits == 0 {
                        self.emit(&format!("xorpd {xmm}, {xmm}"));
                    } else {
                        self.emit(&format!("movabsq ${}, %rdx", bits as i64));
                        self.emit(&format!("movq %rdx, {xmm}"));
                    }
                }
                _ => panic!("internal: raw double operand {a:?}"),
            },
        }
    }

    fn xmm_shadow_for(&self, a: &Atom, prefer_xmm0: bool) -> Option<&'static str> {
        let Atom::Slot(k) = a else { return None };
        if *k & RAW == 0 || raw_slot_kind(*k) != DOUBLE {
            return None;
        }
        let idx = raw_idx(*k);
        if prefer_xmm0 && self.xmm_shadow.iter().any(|&(s, r)| raw_idx(s) == idx && r == "%xmm0") {
            return Some("%xmm0");
        }
        if let Some(&(_, r)) = self.xmm_shadow.iter().find(|&&(s, r)| raw_idx(s) == idx && r != "%xmm0") {
            return Some(r);
        }
        self.xmm_shadow.iter().find(|&&(s, _)| raw_idx(s) == idx).map(|&(_, r)| r)
    }

    fn xmm_shadow_record_result(&mut self, dest: u32, after: &SExpr, p: Pos) {
        if dest & RAW == 0 || raw_slot_kind(dest) != DOUBLE || !self.raw_live(dest, after, p) {
            return;
        }
        let idx = raw_idx(dest);
        let xr = self
            .xmm_shadow
            .iter()
            .find(|&&(s, r)| raw_idx(s) == idx && r != "%xmm0")
            .map(|&(_, r)| r)
            .or_else(|| {
                XMM_SHADOW_REGS
                    .iter()
                    .copied()
                    .find(|&r| !self.xmm_shadow.iter().any(|&(_, used)| used == r))
            })
            .or_else(|| {
                self.xmm_shadow
                    .iter()
                    .find(|&&(s, r)| r != "%xmm0" && !self.raw_live(s, after, p))
                    .map(|&(_, r)| r)
            })
            .or_else(|| self.xmm_shadow.iter().find(|&&(_, r)| r != "%xmm0").map(|&(_, r)| r))
            .unwrap_or(XMM_SHADOW_REGS[0]);
        self.emit(&format!("movapd %xmm0, {xr}"));
        self.xmm_shadow.retain(|&(s, r)| raw_idx(s) != idx && r != xr && r != "%xmm0");
        self.xmm_shadow.push((dest, xr));
        self.xmm_shadow.push((dest, "%xmm0"));
    }

    fn load_raw_double_operands(
        &mut self,
        args: &[Atom],
        p: Pos,
        allow_same_xmm0: bool,
        allow_shadow_rhs: bool,
    ) -> (&'static str, bool) {
        let same_args = args.len() == 2 && args[0] == args[1];
        let hit0 = self.xmm_shadow_for(&args[0], true);
        let hit1 = args
            .get(1)
            .filter(|_| !same_args)
            .and_then(|a1| self.xmm_shadow_for(a1, false));
        if !same_args && hit1 == Some("%xmm0") && hit0 != Some("%xmm0") {
            self.emit("movapd %xmm0, %xmm1");
            match hit0 {
                Some(r) => self.emit(&format!("movapd {r}, %xmm0")),
                None => self.load_raw_xmm(&args[0], p, "%xmm0"),
            }
            return ("%xmm1", true);
        }
        let wrote_xmm0 = match hit0 {
            Some("%xmm0") => false,
            Some(r) => {
                self.emit(&format!("movapd {r}, %xmm0"));
                true
            }
            None => {
                self.load_raw_xmm(&args[0], p, "%xmm0");
                true
            }
        };
        let rhs = match args.get(1) {
            None => "%xmm1",
            Some(_) if same_args => {
                if allow_same_xmm0 {
                    "%xmm0"
                } else {
                    self.emit("movapd %xmm0, %xmm1");
                    "%xmm1"
                }
            }
            Some(_) if hit1.is_some() => {
                let r1 = hit1.unwrap();
                if allow_shadow_rhs && r1 != "%xmm0" {
                    r1
                } else {
                    self.emit(&format!("movapd {r1}, %xmm1"));
                    "%xmm1"
                }
            }
            Some(a1) => {
                self.load_raw_xmm(a1, p, "%xmm1");
                "%xmm1"
            }
        };
        (rhs, wrote_xmm0)
    }

    /// Emits `ucomisd` (with IEEE-754 NaN handling for `==`/`/=`) comparing `%xmm0` against `%xmm1`,
    /// returning the x86 condition code suffix (`"a"`, `"ae"`, or `"ne"`) that holds when true.
    fn emit_dcmp_flags(&mut self, c: DCmp) -> &'static str {
        self.emit_dcmp_flags_rhs(c, "%xmm1")
    }

    fn emit_dcmp_flags_rhs(&mut self, c: DCmp, rhs: &str) -> &'static str {
        match c {
            DCmp::Lt => { self.emit(&format!("ucomisd %xmm0, {rhs}")); "a" }
            DCmp::Le => { self.emit(&format!("ucomisd %xmm0, {rhs}")); "ae" }
            DCmp::Gt => { self.emit(&format!("ucomisd {rhs}, %xmm0")); "a" }
            DCmp::Ge => { self.emit(&format!("ucomisd {rhs}, %xmm0")); "ae" }
            DCmp::Eq | DCmp::Ne => {
                self.emit(&format!("ucomisd {rhs}, %xmm0"));
                if c == DCmp::Eq {
                    self.emit("sete %cl");
                    self.emit("setnp %dl");
                    self.emit("andb %dl, %cl");
                } else {
                    self.emit("setne %cl");
                    self.emit("setp %dl");
                    self.emit("orb %dl, %cl");
                }
                self.emit("testb %cl, %cl");
                "ne"
            }
        }
    }

    /// Compares two boxed pointer atoms (`reallyUnsafePtrEquality#`), setting x86-64 ZF iff equal.
    fn emit_ptr_eq_cmp(&mut self, a0: &Atom, a1: &Atom, p: Pos) {
        let lookup = |a: &Atom| match a {
            Atom::Slot(k)
                if *k & RAW == 0
                    && !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) =>
            {
                self.cached(*k)
            }
            _ => None,
        };
        let (c0, c1) = (lookup(a0), lookup(a1));
        let r0 = match c0 {
            Some(r) => r,
            None => {
                self.load(a0, p, "%rcx");
                "%rcx"
            }
        };
        let r1 = match c1 {
            Some(r) => r,
            None => {
                self.load(a1, p, "%rdx");
                "%rdx"
            }
        };
        self.emit(&format!("movq {r0}, %rax"));
        self.emit(&format!("xorq {r1}, %rax"));
        self.emit("testq $-8, %rax");
    }

    /// A total inline operation on raw numbers (`total_raw_op`) whose result goes to raw slot
    /// `dest`, kept in a cache register. Reuses a dead source register in place when possible.
    fn raw_op(&mut self, name: &str, args: &[Atom], dest: u32, after: &SExpr, p: Pos) {
        if is_ptr_eq_prim(name) {
            let mut avoid = Vec::new();
            for a in args {
                if let Atom::Slot(k) = a {
                    if *k & RAW == 0
                        && !self.known_kind.get(k).is_some_and(KnownVal::is_deferred)
                    {
                        if let Some(r) = self.cached(*k) {
                            avoid.push(r);
                        }
                    }
                }
            }
            let d = self.fresh_reg(p, &avoid);
            self.emit_ptr_eq_cmp(&args[0], &args[1], p);
            self.emit(&format!("sete {}", byte_reg(d)));
            self.emit(&format!("movzbl {}, {}", byte_reg(d), low32(d)));
            self.cache_put(dest, d, true);
            return;
        }
        if let Some(dk) = double_op(name) {
            let (rhs_xmm, wrote_xmm0) = if dk == D::IntToDouble {
                let s0 = self.raw_src(&args[0], p, &[]);
                match s0 {
                    Src::Reg(r) => self.emit(&format!("cvtsi2sdq {r}, %xmm0")),
                    Src::Imm(v) => {
                        self.mov_src(Src::Imm(v), "%rcx");
                        self.emit("cvtsi2sdq %rcx, %xmm0");
                    }
                }
                ("%xmm1", true)
            } else {
                self.load_raw_double_operands(
                    args,
                    p,
                    !matches!(dk, D::Cmp(_)),
                    matches!(dk, D::Bin(_) | D::Cmp(_)),
                )
            };
            if wrote_xmm0 || matches!(dk, D::Bin(_) | D::Sqrt | D::IntToDouble) {
                self.xmm_shadow.retain(|&(_, r)| r != "%xmm0");
            }
            let mut avoid: Vec<&str> = Vec::new();
            let mut dead_reg: Option<&'static str> = None;
            for a in args {
                if let Atom::Slot(sk) = a {
                    if let Some(r) = self.cached(*sk) {
                        if raw_idx(*sk) == raw_idx(dest) || !self.raw_live(*sk, after, p) {
                            if dead_reg.is_none() {
                                dead_reg = Some(r);
                            }
                        } else if !avoid.contains(&r) {
                            avoid.push(r);
                        }
                    }
                }
            }
            let d = dead_reg.unwrap_or_else(|| self.fresh_reg(p, &avoid));
            match dk {
                D::Bin(op) => {
                    self.emit(&format!("{op} {rhs_xmm}, %xmm0"));
                    self.emit(&format!("movq %xmm0, {d}"));
                }
                D::Sqrt => {
                    self.emit("sqrtsd %xmm0, %xmm0");
                    self.emit(&format!("movq %xmm0, {d}"));
                }
                D::Negate | D::Abs => {
                    self.emit(&format!("movq %xmm0, {d}"));
                    self.emit(&format!("{} $63, {d}", if dk == D::Negate { "btcq" } else { "btrq" }));
                }
                D::IntToDouble => {
                    self.emit(&format!("movq %xmm0, {d}"));
                }
                D::DoubleToInt => {
                    self.emit(&format!("cvttsd2siq %xmm0, {d}"));
                }
                D::Cmp(c) => {
                    let cc = self.emit_dcmp_flags_rhs(c, rhs_xmm);
                    self.emit(&format!("set{cc} {}", byte_reg(d)));
                    self.emit(&format!("movzbl {}, {}", byte_reg(d), low32(d)));
                }
            }
            self.set_known_min(dest, None);
            self.cache_put(dest, d, true);
            if matches!(dk, D::Bin(_) | D::Sqrt | D::IntToDouble) {
                self.xmm_shadow_record_result(dest, after, p);
            }
            return;
        }
        let k = int_op(name).expect("internal: not an inline operation");
        let min0 = self.get_known_min(&args[0]);
        let min1 = args.get(1).and_then(|a| self.get_known_min(a));
        let s0 = self.raw_src(&args[0], p, &[]);
        let r0 = match s0 { Src::Reg(r) => Some(r), Src::Imm(_) => None };
        let s1 = match args.get(1) {
            Some(a) => Some(self.raw_src(a, p, &r0.into_iter().collect::<Vec<_>>())),
            None => None,
        };
        let r1 = match s1 { Some(Src::Reg(r)) => Some(r), _ => None };
        let mut avoid: Vec<&str> = r0.into_iter().collect();
        if let Some(r) = r1 {
            avoid.push(r);
        }
        let mut dead0 = matches!(args[0], Atom::Slot(sk) if raw_idx(sk) == raw_idx(dest) || !self.raw_live(sk, after, p));
        let dead1 = matches!(args.get(1), Some(Atom::Slot(sk)) if raw_idx(*sk) == raw_idx(dest) || !self.raw_live(*sk, after, p));
        // If `args[0]` is live only *after* an immediately-following call scrutinee (e.g. `n` in
        // `fib (n - 1) + fib (n - 2)`), spill it to its stack slot now and update its register
        // (`%rsi`) in place instead of allocating a second register and copying back to `%rsi`.
        if !dead0 {
            if let (Atom::Slot(sk), Some(reg0)) = (&args[0], r0) {
                if *sk & RAW != 0 && args.get(1) != Some(&Atom::Slot(*sk)) {
                    if let SExpr::Case(scrut, _, _) = after {
                        if matches!(scrut.as_ref(), SExpr::CallWorker(..) | SExpr::App(..)) {
                            let scrut_uses_sk = self
                                .raw_uses
                                .get(&(scrut.as_ref() as *const SExpr))
                                .is_none_or(|u| u.binary_search(sk).is_ok() || u.binary_search(&ALL_LIVE).is_ok());
                            if !scrut_uses_sk {
                                if let Some(idx) = self.cache.iter().position(|c| same_cache_slot(c.slot, *sk)) {
                                    let entry = self.cache.remove(idx);
                                    if entry.dirty {
                                        self.emit(&format!("movq {reg0}, {}", p.slot(*sk)));
                                    }
                                    dead0 = true;
                                }
                            }
                        }
                    }
                }
            }
        }
        let d: &'static str;
        match k {
            K::Bin("subq") if matches!(s0, Src::Imm(0)) => {
                match s1.unwrap() {
                    Src::Reg(reg1) => {
                        d = if dead1 {
                            reg1
                        } else {
                            let dr = self.fresh_reg(p, &avoid);
                            self.emit(&format!("movq {reg1}, {dr}"));
                            dr
                        };
                        self.emit(&format!("negq {d}"));
                    }
                    Src::Imm(v) => {
                        d = self.fresh_reg(p, &avoid);
                        self.mov_src(Src::Imm(0i64.wrapping_sub(v)), d);
                    }
                }
            }
            K::Bin("imulq")
                if matches!((s0, s1), (Src::Reg(_), Some(Src::Imm(_))) | (Src::Imm(_), Some(Src::Reg(_)))) =>
            {
                let (reg, dead_r, v) = match (s0, s1) {
                    (Src::Reg(r), Some(Src::Imm(v))) => (r, dead0, v),
                    (Src::Imm(v), Some(Src::Reg(r))) => (r, dead1, v),
                    _ => unreachable!(),
                };
                d = if dead_r { reg } else { self.fresh_reg(p, &avoid) };
                match v {
                    0 => self.emit(&format!("xorl {}, {}", low32(d), low32(d))),
                    1 => {
                        if d != reg {
                            self.emit(&format!("movq {reg}, {d}"));
                        }
                    }
                    -1 => {
                        if d != reg {
                            self.emit(&format!("movq {reg}, {d}"));
                        }
                        self.emit(&format!("negq {d}"));
                    }
                    2 => {
                        if d == reg {
                            self.emit(&format!("addq {d}, {d}"));
                        } else {
                            self.emit(&format!("leaq ({reg},{reg}), {d}"));
                        }
                    }
                    3 => self.emit(&format!("leaq ({reg},{reg},2), {d}")),
                    5 => self.emit(&format!("leaq ({reg},{reg},4), {d}")),
                    9 => self.emit(&format!("leaq ({reg},{reg},8), {d}")),
                    v if v > 0 && (v as u64).is_power_of_two() => {
                        let sh = v.trailing_zeros();
                        if d != reg && matches!(v, 4 | 8) {
                            self.emit(&format!("leaq (,{reg},{v}), {d}"));
                        } else {
                            if d != reg {
                                self.emit(&format!("movq {reg}, {d}"));
                            }
                            self.emit(&format!("shlq ${sh}, {d}"));
                        }
                    }
                    v if i32::try_from(v).is_ok() => {
                        self.emit(&format!("imulq ${v}, {reg}, {d}"));
                    }
                    v => {
                        if d != reg {
                            self.emit(&format!("movq {reg}, {d}"));
                        }
                        let t = self.src_text(Src::Imm(v), "%rdx");
                        self.emit(&format!("imulq {t}, {d}"));
                    }
                }
            }
            K::Bin(op) => {
                let comm = matches!(op, "addq" | "imulq" | "andq" | "orq" | "xorq");
                if dead0 && r0.is_some() {
                    d = r0.unwrap();
                    let t = self.src_text(s1.unwrap(), "%rdx");
                    self.emit(&format!("{op} {t}, {d}"));
                } else if comm && dead1 && r1.is_some() {
                    d = r1.unwrap();
                    let t = self.src_text(s0, "%rdx");
                    self.emit(&format!("{op} {t}, {d}"));
                } else if op == "addq" && matches!((s0, s1), (Src::Reg(_), Some(Src::Imm(v))) if i32::try_from(v).is_ok()) {
                    let (Src::Reg(reg0), Some(Src::Imm(v))) = (s0, s1) else { unreachable!() };
                    d = self.fresh_reg(p, &avoid);
                    self.emit(&format!("leaq {v}({reg0}), {d}"));
                } else if op == "addq" && matches!((s0, s1), (Src::Imm(v), Some(Src::Reg(_))) if i32::try_from(v).is_ok()) {
                    let (Src::Imm(v), Some(Src::Reg(reg1))) = (s0, s1) else { unreachable!() };
                    d = self.fresh_reg(p, &avoid);
                    self.emit(&format!("leaq {v}({reg1}), {d}"));
                } else if op == "subq" && matches!((s0, s1), (Src::Reg(_), Some(Src::Imm(v))) if v.checked_neg().and_then(|n| i32::try_from(n).ok()).is_some()) {
                    let (Src::Reg(reg0), Some(Src::Imm(v))) = (s0, s1) else { unreachable!() };
                    d = self.fresh_reg(p, &avoid);
                    self.emit(&format!("leaq {}({reg0}), {d}", -v));
                } else if op == "addq" && matches!((s0, s1), (Src::Reg(_), Some(Src::Reg(_)))) {
                    let (Src::Reg(reg0), Some(Src::Reg(reg1))) = (s0, s1) else { unreachable!() };
                    d = self.fresh_reg(p, &avoid);
                    self.emit(&format!("leaq ({reg0},{reg1}), {d}"));
                } else if op == "imulq" && matches!((s0, s1), (Src::Reg(_), Some(Src::Imm(v))) if i32::try_from(v).is_ok()) {
                    let (Src::Reg(reg0), Some(Src::Imm(v))) = (s0, s1) else { unreachable!() };
                    d = self.fresh_reg(p, &avoid);
                    self.emit(&format!("imulq ${v}, {reg0}, {d}"));
                } else {
                    d = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, d);
                    let t = self.src_text(s1.unwrap(), "%rdx");
                    self.emit(&format!("{op} {t}, {d}"));
                }
            }
            K::Cmp(set) | K::CharCmp(set) => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else if dead1 && r1.is_some() {
                    r1.unwrap()
                } else {
                    self.fresh_reg(p, &avoid)
                };
                let lhs = match s0 {
                    Src::Reg(r) => r,
                    Src::Imm(_) => {
                        self.mov_src(s0, "%rcx");
                        "%rcx"
                    }
                };
                if matches!(k, K::CharCmp(_)) {
                    let t = match s1.unwrap() {
                        Src::Reg(r) => low32(r).to_string(),
                        Src::Imm(v) => format!("${}", v as u32 as i32),
                    };
                    let l32 = if lhs == "%rcx" { "%ecx" } else { low32(lhs) };
                    self.emit(&format!("cmpl {t}, {l32}"));
                } else if matches!(s1.unwrap(), Src::Imm(0)) {
                    self.emit(&format!("testq {lhs}, {lhs}"));
                } else {
                    let t = self.src_text(s1.unwrap(), "%rdx");
                    self.emit(&format!("cmpq {t}, {lhs}"));
                }
                self.emit(&format!("{set} {}", byte_reg(d)));
                self.emit(&format!("movzbl {}, {}", byte_reg(d), low32(d)));
            }
            K::Shift(op) => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else {
                    let dr = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, dr);
                    dr
                };
                match s1.unwrap() {
                    Src::Imm(v) => self.emit(&format!("{op} ${}, {d}", v & 63)),
                    Src::Reg(r) => {
                        self.emit(&format!("movq {r}, %rcx"));
                        self.emit(&format!("{op} %cl, {d}"));
                    }
                }
            }
            K::Div(quot) => {
                let Some(Src::Imm(dv)) = s1 else { panic!("internal: division by a variable inline") };
                d = if dead0 && r0.is_some() { r0.unwrap() } else { self.fresh_reg(p, &avoid) };
                let (m, sh) = signed_magic(dv);
                let n = match s0 {
                    Src::Reg(r) => r.to_string(),
                    Src::Imm(_) => {
                        self.mov_src(s0, "%rcx");
                        "%rcx".to_string()
                    }
                };
                self.emit(&format!("movabsq ${m}, %rax"));
                self.emit(&format!("imulq {n}"));
                if dv > 0 && m < 0 {
                    self.emit(&format!("addq {n}, %rdx"));
                } else if dv < 0 && m > 0 {
                    self.emit(&format!("subq {n}, %rdx"));
                }
                if sh > 0 {
                    self.emit(&format!("sarq ${sh}, %rdx"));
                }
                self.emit("movq %rdx, %rax");
                self.emit("shrq $63, %rax");
                self.emit("addq %rax, %rdx");
                if quot {
                    self.emit(&format!("movq %rdx, {d}"));
                } else {
                    match dv {
                        3 => self.emit("leaq (%rdx,%rdx,2), %rdx"),
                        5 => self.emit("leaq (%rdx,%rdx,4), %rdx"),
                        7 => {
                            self.emit("leaq (,%rdx,8), %rax");
                            self.emit("subq %rdx, %rax");
                            self.emit("movq %rax, %rdx");
                        }
                        9 => self.emit("leaq (%rdx,%rdx,8), %rdx"),
                        _ if i32::try_from(dv).is_ok() => self.emit(&format!("imulq ${dv}, %rdx")),
                        _ => {
                            self.emit(&format!("movabsq ${dv}, %rax"));
                            self.emit("imulq %rax, %rdx");
                        }
                    }
                    if n != d {
                        self.emit(&format!("movq {n}, {d}"));
                    }
                    self.emit(&format!("subq %rdx, {d}"));
                }
            }
            K::Un(op) => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else {
                    let dr = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, dr);
                    dr
                };
                self.emit(&format!("{op} {d}"));
            }
            K::Clz(w) | K::Ctz(w) | K::PopCnt(w) | K::ByteSwap(w) => match s0 {
                Src::Imm(v) => {
                    d = self.fresh_reg(p, &avoid);
                    let w32 = w as u32;
                    let x = if w == 64 { v as u64 } else { (v as u64) & ((1u64 << w32) - 1) };
                    let ans = match k {
                        K::Clz(_) => (x.leading_zeros() - (64 - w32)) as i64,
                        K::Ctz(_) => x.trailing_zeros().min(w32) as i64,
                        K::PopCnt(_) => x.count_ones() as i64,
                        K::ByteSwap(_) => (x.swap_bytes() >> (64 - w32)) as i64,
                        _ => unreachable!(),
                    };
                    self.mov_src(Src::Imm(ans), d);
                }
                Src::Reg(r) => {
                    d = if dead0 { r } else { self.fresh_reg(p, &avoid) };
                    self.emit_bitop(k, r, d);
                }
            },
            K::Ord | K::Id => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else {
                    let dr = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, dr);
                    dr
                };
            }
            K::Chr => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else {
                    let dr = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, dr);
                    dr
                };
                self.emit(&format!("movl {}, {}", low32(d), low32(d)));
            }
            K::Narrow(bits, signed) => {
                d = if dead0 && r0.is_some() {
                    r0.unwrap()
                } else {
                    let dr = self.fresh_reg(p, &avoid);
                    self.mov_src(s0, dr);
                    dr
                };
                self.emit_narrow(bits, signed, d);
            }
            K::TagToEnum => unreachable!("not total"),
        }
        // Overflow-sound lower-bound propagation for raw integer ops.
        let new_min = match (name, s0, s1) {
            ("-#", _, Some(Src::Imm(c))) if c >= 0 => min0.and_then(|m| m.checked_sub(c)),
            ("+#", _, Some(Src::Imm(c))) if c <= 0 => min0.and_then(|m| m.checked_add(c)),
            ("+#", Src::Imm(c), _) if c <= 0 => min1.and_then(|m| m.checked_add(c)),
            ("andI#", _, Some(Src::Imm(c))) | ("andI#", Src::Imm(c), _) if c >= 0 => Some(0),
            ("uncheckedIShiftRA#", _, Some(Src::Imm(c))) => {
                min0.filter(|&m| m >= 0).map(|m| m >> (c & 63))
            }
            ("ord#", _, _) => Some(0),
            _ => None,
        };
        self.cache_put(dest, d, true);
        self.set_known_min(dest, new_min);
    }

    /// Emits `Clz(w)` / `Ctz(w)` / `PopCnt(w)` / `ByteSwap(w)` from `src` into `dst` (clobbering
    /// `%rax` for `Clz`/`Ctz`).
    fn emit_bitop(&mut self, k: K, src: &str, dst: &str) {
        let zext = |g: &mut Self, w: u8, s: &str, d: &str| match w {
            8 => g.emit(&format!("movzbq {}, {d}", byte_reg(s))),
            16 => g.emit(&format!("movzwq {}, {d}", word_reg(s))),
            32 => g.emit(&format!("movl {}, {}", low32(s), low32(d))),
            64 => {}
            _ => unreachable!("unexpected bitop width {w}"),
        };
        match k {
            K::Clz(w) => {
                let operand = if w < 64 {
                    zext(self, w, src, dst);
                    dst
                } else {
                    src
                };
                let zero_val = (2 * w as u32) - 1;
                let xor_mask = (w as u32) - 1;
                self.emit(&format!("movl ${zero_val}, %eax"));
                self.emit(&format!("bsrq {operand}, {dst}"));
                self.emit(&format!("cmoveq %rax, {dst}"));
                self.emit(&format!("xorq ${xor_mask}, {dst}"));
            }
            K::Ctz(w) => {
                let operand = if w < 64 {
                    zext(self, w, src, dst);
                    dst
                } else {
                    src
                };
                self.emit(&format!("movl ${w}, %eax"));
                self.emit(&format!("bsfq {operand}, {dst}"));
                self.emit(&format!("cmoveq %rax, {dst}"));
            }
            K::PopCnt(w) => {
                let operand = if w < 64 {
                    zext(self, w, src, dst);
                    dst
                } else {
                    src
                };
                self.emit(&format!("popcntq {operand}, {dst}"));
            }
            K::ByteSwap(16) => {
                zext(self, 16, src, dst);
                self.emit(&format!("rolw $8, {}", word_reg(dst)));
            }
            K::ByteSwap(32) => {
                if src != dst {
                    self.emit(&format!("movl {}, {}", low32(src), low32(dst)));
                }
                self.emit(&format!("bswapl {}", low32(dst)));
            }
            _ => unreachable!("not a bitop"),
        }
    }

    /// Calls a leaf C symbol `sym` (no GC, no Haskell callbacks) with C arguments already staged
    /// in `(%r14 -> %rdi, %rax -> %rsi, %rdx -> %rdx)` (for `nargs` in 1..=3), preserving every
    /// active `CACHE_REGS` register in `save_regs` on `%rsp`, aligning `%rsp` to 16 bytes via
    /// `%r15`, leaving the C return value in `%rax`, and clearing `self.xmm_shadow`.
    fn emit_leaf_c_call(&mut self, sym: &str, nargs: usize, save_regs: &[&'static str]) {
        for &r in save_regs {
            let _ = writeln!(self.out, "    pushq {r}");
        }
        if nargs >= 1 {
            self.emit("movq %r14, %rdi");
        }
        if nargs >= 2 {
            self.emit("movq %rax, %rsi");
        }
        self.emit("movq %rsp, %r15");
        self.emit("andq $-16, %rsp");
        let _ = writeln!(self.out, "    call {sym}@PLT");
        self.emit("movq %r15, %rsp");
        for &r in save_regs.iter().rev() {
            let _ = writeln!(self.out, "    popq {r}");
        }
        self.xmm_shadow.clear();
    }

    /// Sign- or zero-extends the low `bits` (8, 16, or 32) of `reg` in place.
    fn emit_narrow(&mut self, bits: u8, signed: bool, reg: &str) {
        match (bits, signed) {
            (8, true) => self.emit(&format!("movsbq {}, {reg}", byte_reg(reg))),
            (16, true) => self.emit(&format!("movswq {}, {reg}", word_reg(reg))),
            (32, true) => self.emit(&format!("movslq {}, {reg}", low32(reg))),
            (8, false) => self.emit(&format!("movzbq {}, {reg}", byte_reg(reg))),
            (16, false) => self.emit(&format!("movzwq {}, {reg}", word_reg(reg))),
            (32, false) => self.emit(&format!("movl {}, {}", low32(reg), low32(reg))),
            _ => unreachable!("unexpected narrow width {bits}"),
        }
    }

    /// Resolves an `ADDR` cell pointer in `%rax` to its effective raw machine address in `%rax`,
    /// clobbering `%rcx`: `base != 0 ? base + 8 + off : off`.
    fn emit_resolve_addr_rax(&mut self) {
        self.emit("movq 7(%rax), %rcx");
        self.emit("movq 15(%rax), %rax");
        self.emit("andq $-8, %rcx");
        self.emit("leaq 8(%rcx,%rax), %rcx");
        self.emit("cmovneq %rcx, %rax");
    }

    /// Unboxes a `ccall:` integer argument in `%rax` (an `INT` cell, a 1-field raw-capture `CON`
    /// such as `I#`/`CInt`/`CSize`, or boxed 1-field `CON` wrappers around one) into its raw `i64`
    /// payload in `%rax`, clobbering `%rcx` only and jumping to `slow` on thunk/ind/unexpected kind.
    fn emit_unbox_ccall_int_rax(&mut self, slow: &str) {
        let lp = self.label("cci_lp");
        let done = self.label("cci_dn");
        let ok = self.label("cci_ok");
        let con_box1: u32 = (CON as u32) | (1 << 8);
        let con_raw1: u32 = (CON as u32) | (1 << 8) | (1 << 24);
        self.put_label(&lp);
        self.emit_whnf_tag_check("%rax", slow);
        self.emit("andq $-8, %rax");
        self.emit("movl (%rax), %ecx");
        let _ = writeln!(self.out, "    cmpl ${con_box1}, %ecx");
        let _ = writeln!(self.out, "    jne {done}");
        self.emit("movq 8(%rax), %rax");
        let _ = writeln!(self.out, "    jmp {lp}");
        self.put_label(&done);
        let _ = writeln!(self.out, "    cmpb ${INT}, %cl");
        let _ = writeln!(self.out, "    je {ok}");
        let _ = writeln!(self.out, "    cmpl ${con_raw1}, %ecx");
        let _ = writeln!(self.out, "    jne {slow}");
        self.put_label(&ok);
        self.emit("movq 8(%rax), %rax");
    }

    /// Unboxes a `ccall:` pointer argument in `%rax` (`Ptr`/`CString` 1-field `CON` wrapper,
    /// `ADDR`, or `BYTES`) into its raw C pointer in `%rax`, clobbering `%rcx` only and jumping
    /// to `slow` on thunk/ind/unexpected kind.
    fn emit_unbox_ccall_ptr_rax(&mut self, slow: &str) {
        let lp = self.label("ccp_lp");
        let done = self.label("ccp_dn");
        let chk_addr = self.label("ccp_addr");
        let ok = self.label("ccp_ok");
        let con_box1: u32 = (CON as u32) | (1 << 8);
        self.put_label(&lp);
        self.emit_whnf_tag_check("%rax", slow);
        self.emit("andq $-8, %rax");
        self.emit("movl (%rax), %ecx");
        let _ = writeln!(self.out, "    cmpl ${con_box1}, %ecx");
        let _ = writeln!(self.out, "    jne {done}");
        self.emit("movq 8(%rax), %rax");
        let _ = writeln!(self.out, "    jmp {lp}");
        self.put_label(&done);
        let _ = writeln!(self.out, "    cmpb ${BYTES}, %cl");
        let _ = writeln!(self.out, "    jne {chk_addr}");
        self.emit("addq $8, %rax");
        let _ = writeln!(self.out, "    jmp {ok}");
        self.put_label(&chk_addr);
        let _ = writeln!(self.out, "    cmpb ${ADDR}, %cl");
        let _ = writeln!(self.out, "    jne {slow}");
        self.emit("movq 8(%rax), %rcx");
        self.emit("movq 16(%rax), %rax");
        self.emit("andq $-8, %rcx");
        self.emit("leaq 8(%rcx,%rax), %rcx");
        self.emit("cmovneq %rcx, %rax");
        self.put_label(&ok);
    }

    /// Finishes a fused `case prim of Builtin.(,) s v -> body`: stores `s`/`v` on the fast path,
    /// emits the optional cold `slow` fallback that unpacks the returned pair, updates codegen
    /// state, and emits `body`.
    #[allow(clippy::too_many_arguments)]
    fn finish_fused_pair(
        &mut self,
        scrut: &SExpr,
        bslot: u32,
        alts: &[SAlt],
        slots: &[u32],
        body: &SExpr,
        p: Pos,
        sp: Pos,
        size: u64,
        saved_safe: SafeSlots,
        saved_cache: &[Cached],
        saved_kind: &HashMap<u32, KnownVal>,
        fast_kind: HashMap<u32, KnownVal>,
        skip_state: bool,
        val_reg: Option<&'static str>,
        val_known_kind: Option<KnownVal>,
        set_rax_slot: bool,
        slow: Option<String>,
        chase_slots: &[u32],
    ) {
        if !skip_state {
            let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
        }
        if slots[1] != UNUSED_SLOT {
            let reg = val_reg.expect("val_reg required when slots[1] is used");
            let _ = writeln!(self.out, "    movq {reg}, {}(%rbp)", p.slot_off(slots[1]));
        }
        let mut pair_post_cache = saved_cache.to_vec();
        if !skip_state {
            pair_post_cache.retain(|c| !same_cache_slot(c.slot, slots[0]));
        }
        if slots[1] != UNUSED_SLOT {
            pair_post_cache.retain(|c| !same_cache_slot(c.slot, slots[1]));
        }
        if let Some(slow) = slow {
            let body_lbl = self.label("fp_body");
            let cont = self.label("k");
            let live = self.case_live(alts, bslot, p);
            let pair_tag = self.con_tag("Builtin.(,)") as usize;
            let saved_kind_c = saved_kind.clone();
            let saved_cache_v = saved_cache.to_vec();
            let chase_v = chase_slots.to_vec();
            self.emit_cold(|g| {
                g.put_label(&slow);
                g.safe_slots = saved_safe;
                g.save_cache(&saved_cache_v, p);
                g.cache.clear();
                g.known_kind = saved_kind_c;
                g.zero_unsafe_slots(p, true);
                g.emit("subq $8, %rbp");
                let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                g.emit("movq %rax, (%rbp)");
                g.live.push(live.clone());
                g.caf_push(alts);
                g.slow_only = true;
                g.expr(scrut, sp);
                g.live.pop();
                g.caf_pop();
                let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                g.caf_ret(&cont, alts);
                g.put_label(&cont);
                g.emit("addq $8, %rbp");
                for &sl in &chase_v {
                    if live.contains(&sl) || live.contains(&ALL_LIVE) {
                        g.chase_ind_slot(sl, p);
                    }
                }
                g.reload_cache(&pair_post_cache, p);
                if !skip_state {
                    let _ = writeln!(g.out, "    movq {}(%r14), %rcx", 8 - pair_tag);
                    let _ = writeln!(g.out, "    movq %rcx, {}(%rbp)", p.slot_off(slots[0]));
                }
                if slots[1] != UNUSED_SLOT {
                    let _ = writeln!(g.out, "    movq {}(%r14), %rax", 16 - pair_tag);
                    let _ = writeln!(g.out, "    movq %rax, {}(%rbp)", p.slot_off(slots[1]));
                }
                let _ = writeln!(g.out, "    jmp {body_lbl}");
            });
            self.put_label(&body_lbl);
            self.cache = pair_post_cache;
        } else {
            if !skip_state {
                self.evict_slot(slots[0]);
            }
            if slots[1] != UNUSED_SLOT {
                self.evict_slot(slots[1]);
            }
        }
        self.safe_slots = saved_safe;
        self.known_kind = fast_kind;
        if !skip_state {
            self.mark_slot_safe(slots[0]);
            self.known_kind.remove(&slots[0]);
        }
        if slots[1] != UNUSED_SLOT {
            self.mark_slot_safe(slots[1]);
            if let Some(kv) = val_known_kind {
                self.known_kind.insert(slots[1], kv);
            } else {
                self.known_kind.remove(&slots[1]);
            }
            if set_rax_slot {
                self.rax_slot = Some(slots[1]);
            }
        }
        self.expr(body, p);
    }

    /// Finishes a fused state-only unit primop `case prim of _ -> body` (or `Builtin.() -> body`).
    #[allow(clippy::too_many_arguments)]
    fn finish_fused_unit(
        &mut self,
        scrut: &SExpr,
        bslot: u32,
        alts: &[SAlt],
        body: &SExpr,
        p: Pos,
        sp: Pos,
        size: u64,
        saved_safe: SafeSlots,
        saved_cache: &[Cached],
        saved_kind: &HashMap<u32, KnownVal>,
        post_cache: &[Cached],
        fast_kind: HashMap<u32, KnownVal>,
        slow: Option<String>,
        chase_slots: &[u32],
    ) {
        let mut uses = crate::fx::FxHashSet::default();
        self.slot_uses(body, &mut uses);
        let write_bslot = bslot != UNUSED_SLOT && uses.contains(&bslot);
        let defer_unit = write_bslot && p.mode == Mode::Tail && !expr_contains_jump(body);
        let unit_lbl = if write_bslot {
            let unit_id = self.con_id("Builtin.()");
            Some(self.nullary_con(unit_id))
        } else {
            None
        };
        if write_bslot && !defer_unit {
            let ul = unit_lbl.as_ref().unwrap();
            let _ = writeln!(self.out, "    leaq {ul}(%rip), %rcx");
            let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(bslot));
        }
        let wb_post_cache = if write_bslot { post_cache.to_vec() } else { saved_cache.to_vec() };
        if let Some(slow) = slow {
            let body_lbl = self.label("fu_body");
            let cont = self.label("k");
            let live = self.case_live(alts, bslot, p);
            let saved_kind_c = saved_kind.clone();
            let saved_cache_v = saved_cache.to_vec();
            let chase_v = chase_slots.to_vec();
            self.emit_cold(|g| {
                g.put_label(&slow);
                g.safe_slots = saved_safe;
                g.save_cache(&saved_cache_v, p);
                g.cache.clear();
                g.known_kind = saved_kind_c;
                g.zero_unsafe_slots(p, true);
                g.emit("subq $8, %rbp");
                let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                g.emit("movq %rax, (%rbp)");
                g.live.push(live.clone());
                g.caf_push(alts);
                g.slow_only = true;
                g.expr(scrut, sp);
                g.live.pop();
                g.caf_pop();
                let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                g.caf_ret(&cont, alts);
                g.put_label(&cont);
                g.emit("addq $8, %rbp");
                for &sl in &chase_v {
                    if live.contains(&sl) || live.contains(&ALL_LIVE) {
                        g.chase_ind_slot(sl, p);
                    }
                }
                g.reload_cache(&wb_post_cache, p);
                if write_bslot && !defer_unit {
                    let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(bslot));
                }
                let _ = writeln!(g.out, "    jmp {body_lbl}");
            });
            self.put_label(&body_lbl);
            self.cache = wb_post_cache;
        } else if write_bslot {
            self.evict_slot(bslot);
        }
        self.safe_slots = saved_safe;
        self.known_kind = fast_kind;
        if write_bslot {
            if defer_unit {
                self.known_kind.insert(bslot, KnownVal::StaticCon(unit_lbl.unwrap()));
            } else {
                self.mark_slot_safe(bslot);
                self.known_kind.remove(&bslot);
            }
        }
        self.expr(body, p);
    }

    /// Fuses hot state-passing primops and unsafe leaf C calls (`read/write/new[Small]Array#`,
    /// `newByteArray#`, `newMutVar#`, `unsafeFreeze/Thaw*#`, `seq#`, `copy*ByteArray*#`,
    /// `setByteArray#`, and unsafe `ccall:` `memcmp`/`strlen`/`memcpy`/`memmove`/`memset`) directly
    /// with their scrutinizing `case`, eliminating `Builtin.(,)` allocation and RTS calls.
    #[allow(clippy::too_many_arguments)]
    fn try_fuse_case_prim_extra(
        &mut self,
        scrut: &SExpr,
        name: &str,
        args: &[Atom],
        bslot: u32,
        alts: &[SAlt],
        p: Pos,
        sp: Pos,
        size: u64,
        saved_safe: SafeSlots,
        saved_cache: &[Cached],
        saved_kind: &HashMap<u32, KnownVal>,
        post_cache: &[Cached],
    ) -> bool {
        let non_alloc = |a: &Atom| {
            !is_raw(a)
                && match a {
                    Atom::Lit(l) => is_static_slit(l),
                    _ => true,
                }
        };
        let int_ok = |a: &Atom| !matches!(a, Atom::Lit(l) if !matches!(l, SLit::Int(_)));
        let is_known_int = |a: &Atom| {
            is_raw(a)
                || matches!(a, Atom::Lit(SLit::Int(_)))
                || matches!(a, Atom::Slot(s) if saved_kind.get(s) == Some(&KnownVal::Kind(INT)))
        };
        let is_known_kind = |a: &Atom, k: u8| {
            matches!(a, Atom::Slot(s) if saved_kind.get(s) == Some(&KnownVal::Kind(k)))
        };
        let record_slot = |kind_map: &mut HashMap<u32, KnownVal>, chase: &mut Vec<u32>, a: &Atom, k: u8| {
            if let Atom::Slot(s) = *a {
                if s & RAW == 0 && !chase.contains(&s) {
                    kind_map.insert(s, KnownVal::Kind(k));
                    chase.push(s);
                }
            }
        };

        // 1. Pair-returning primops: `case prim of Builtin.(,) s v -> body`.
        if let Some(SAlt::Con(c, slots, body)) = alts.first() {
            if c == "Builtin.(,)"
                && slots.len() == 2
                && slots[0] & RAW == 0
                && slots[1] & RAW == 0
                && !matches!(body, SExpr::Fail(_))
            {
                let mut uses = crate::fx::FxHashSet::default();
                self.slot_uses(body, &mut uses);
                if !uses.contains(&bslot) {
                    let free_blocked = !p.f.has_closure
                        && (args.iter().any(|a| matches!(a, Atom::Free(_))) || Self::expr_uses_free(body));

                    // 1a. `readArray#` / `readSmallArray#`
                    if matches!(name, "readArray#" | "readSmallArray#")
                        && args.len() == 3
                        && !is_raw(&args[0])
                        && !matches!(args[0], Atom::Lit(_))
                        && int_ok(&args[1])
                    {
                        let arr_known = is_known_kind(&args[0], ARRAY);
                        let idx_known = is_known_int(&args[1]);
                        let slow = (!arr_known || !idx_known).then(|| self.label("slow"));
                        let mut fast_kind = saved_kind.clone();
                        let mut chase = Vec::new();
                        record_slot(&mut fast_kind, &mut chase, &args[0], ARRAY);
                        record_slot(&mut fast_kind, &mut chase, &args[1], INT);
                        let arr_slot = match args[0] {
                            Atom::Slot(s) => Some((s, ARRAY)),
                            _ => None,
                        };
                        let skip_state =
                            slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, arr_slot, p);
                        let mut rax_has_arr = false;
                        if !arr_known {
                            let sl = slow.as_ref().unwrap();
                            self.load(&args[0], p, "%rax");
                            self.emit_whnf_tag_check("%rax", sl);
                            rax_has_arr = true;
                        }
                        if !idx_known {
                            let sl = slow.as_ref().unwrap();
                            self.load(&args[1], p, "%rax");
                            self.emit_whnf_tag_check("%rax", sl);
                            rax_has_arr = false;
                        }
                        let val_reg = if slots[1] != UNUSED_SLOT {
                            let idx_str = match &args[1] {
                                Atom::Slot(s) if *s & RAW != 0 => match self.cached(*s) {
                                    Some(r) => r,
                                    None => {
                                        self.operand(&args[1], p, "%rdx");
                                        "%rdx"
                                    }
                                },
                                _ => {
                                    self.operand(&args[1], p, "%rdx");
                                    "%rdx"
                                }
                            };
                            if !rax_has_arr {
                                self.load(&args[0], p, "%rax");
                            }
                            self.emit(&format!("movq 7(%rax,{idx_str},8), %rax"));
                            Some("%rax")
                        } else {
                            None
                        };
                        self.finish_fused_pair(
                            scrut,
                            bslot,
                            alts,
                            slots,
                            body,
                            p,
                            sp,
                            size,
                            saved_safe,
                            saved_cache,
                            saved_kind,
                            fast_kind,
                            skip_state,
                            val_reg,
                            None,
                            val_reg.is_some(),
                            slow,
                            &chase,
                        );
                        return true;
                    }

                    // 1b. `unsafeFreeze*#` / `unsafeThaw*#`
                    if matches!(
                        name,
                        "unsafeFreezeByteArray#"
                            | "unsafeThawByteArray#"
                            | "unsafeFreezeArray#"
                            | "unsafeThawArray#"
                            | "unsafeFreezeSmallArray#"
                            | "unsafeThawSmallArray#"
                    ) && args.len() == 2
                        && !is_raw(&args[0])
                        && !matches!(args[0], Atom::Lit(_))
                    {
                        let arr_kind = if name.contains("ByteArray") { BYTES } else { ARRAY };
                        let arr_known = is_known_kind(&args[0], arr_kind);
                        let slow = (!arr_known).then(|| self.label("slow"));
                        let mut fast_kind = saved_kind.clone();
                        let mut chase = Vec::new();
                        record_slot(&mut fast_kind, &mut chase, &args[0], arr_kind);
                        let arr_slot = match args[0] {
                            Atom::Slot(s) => Some((s, arr_kind)),
                            _ => None,
                        };
                        let skip_state =
                            slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, arr_slot, p);
                        if !arr_known || slots[1] != UNUSED_SLOT {
                            self.load(&args[0], p, "%rax");
                            if let Some(sl) = slow.as_ref() {
                                self.emit_whnf_tag_check("%rax", sl);
                            }
                        }
                        let val_reg = (slots[1] != UNUSED_SLOT).then_some("%rax");
                        self.finish_fused_pair(
                            scrut,
                            bslot,
                            alts,
                            slots,
                            body,
                            p,
                            sp,
                            size,
                            saved_safe,
                            saved_cache,
                            saved_kind,
                            fast_kind,
                            skip_state,
                            val_reg,
                            Some(KnownVal::Kind(arr_kind)),
                            val_reg.is_some(),
                            slow,
                            &chase,
                        );
                        return true;
                    }

                    // 1c. `seq#`
                    if name == "seq#" && args.len() == 2 && non_alloc(&args[0]) {
                        let already_whnf = matches!(args[0], Atom::Lit(_))
                            || matches!(&args[0], Atom::Slot(s) if saved_kind.contains_key(s));
                        let slow = (!already_whnf).then(|| self.label("slow"));
                        let fast_kind = saved_kind.clone();
                        let mut chase = Vec::new();
                        if let Atom::Slot(s) = args[0] {
                            if s & RAW == 0 {
                                chase.push(s);
                            }
                        }
                        let skip_state =
                            slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, None, p);
                        if !already_whnf || slots[1] != UNUSED_SLOT {
                            self.load(&args[0], p, "%rax");
                            if let Some(sl) = slow.as_ref() {
                                self.emit_whnf_tag_check("%rax", sl);
                            }
                        }
                        let val_known_kind = match &args[0] {
                            Atom::Slot(s) => match saved_kind.get(s) {
                                Some(KnownVal::Kind(k)) => Some(KnownVal::Kind(*k)),
                                _ => None,
                            },
                            _ => None,
                        };
                        let val_reg = (slots[1] != UNUSED_SLOT).then_some("%rax");
                        self.finish_fused_pair(
                            scrut,
                            bslot,
                            alts,
                            slots,
                            body,
                            p,
                            sp,
                            size,
                            saved_safe,
                            saved_cache,
                            saved_kind,
                            fast_kind,
                            skip_state,
                            val_reg,
                            val_known_kind,
                            val_reg.is_some(),
                            slow,
                            &chase,
                        );
                        return true;
                    }

                    // 1d. `newMutVar#` (no slow path needed)
                    if name == "newMutVar#" && args.len() == 2 && non_alloc(&args[0]) && !free_blocked {
                        let skip_state =
                            slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, None, p);
                        let val_reg = if slots[1] != UNUSED_SLOT {
                            self.alloc(2, p);
                            let _ = writeln!(self.out, "    movq ${}, (%rax)", header(REF, 1, 0));
                            self.load(&args[0], p, "%rcx");
                            self.emit("movq %rcx, 8(%rax)");
                            self.emit("incq %rax");
                            Some("%rax")
                        } else {
                            None
                        };
                        self.finish_fused_pair(
                            scrut,
                            bslot,
                            alts,
                            slots,
                            body,
                            p,
                            sp,
                            size,
                            saved_safe,
                            saved_cache,
                            saved_kind,
                            saved_kind.clone(),
                            skip_state,
                            val_reg,
                            Some(KnownVal::Kind(REF)),
                            val_reg.is_some(),
                            None,
                            &[],
                        );
                        return true;
                    }

                    // 1e. `newByteArray#` (0..=256 bytes: inline nursery bump-alloc)
                    if name == "newByteArray#" && args.len() == 2 && int_ok(&args[0]) && !free_blocked {
                        if let Atom::Lit(SLit::Int(n)) = args[0] {
                            if (0..=256).contains(&n) {
                                let n = n as usize;
                                let words = n.div_ceil(8);
                                let alloc_words = (1 + words).max(2);
                                let skip_state = slots[0] == UNUSED_SLOT
                                    || self.state_slot_unused(slots[0], body, None, p);
                                let val_reg = if slots[1] != UNUSED_SLOT {
                                    self.alloc(alloc_words, p);
                                    let hdr = header(BYTES, words as u64, n as u64);
                                    let _ = writeln!(self.out, "    movabsq ${hdr}, %rcx");
                                    self.emit("movq %rcx, (%rax)");
                                    if words <= 8 {
                                        if words > 0 {
                                            self.emit("xorl %edx, %edx");
                                            for i in 0..words {
                                                let _ = writeln!(self.out, "    movq %rdx, {}(%rax)", 8 * (i + 1));
                                            }
                                        }
                                    } else {
                                        let zlp = self.label("ba_z");
                                        self.emit("leaq 8(%rax), %rcx");
                                        let _ = writeln!(self.out, "    movl ${words}, %edx");
                                        self.put_label(&zlp);
                                        self.emit("movq $0, (%rcx)");
                                        self.emit("addq $8, %rcx");
                                        self.emit("decl %edx");
                                        let _ = writeln!(self.out, "    jnz {zlp}");
                                    }
                                    self.emit("incq %rax");
                                    Some("%rax")
                                } else {
                                    None
                                };
                                self.finish_fused_pair(
                                    scrut,
                                    bslot,
                                    alts,
                                    slots,
                                    body,
                                    p,
                                    sp,
                                    size,
                                    saved_safe,
                                    saved_cache,
                                    saved_kind,
                                    saved_kind.clone(),
                                    skip_state,
                                    val_reg,
                                    Some(KnownVal::Kind(BYTES)),
                                    val_reg.is_some(),
                                    None,
                                    &[],
                                );
                                return true;
                            }
                        } else {
                            let n_known = is_known_int(&args[0]);
                            let slow = self.label("slow");
                            let mut fast_kind = saved_kind.clone();
                            let mut chase = Vec::new();
                            record_slot(&mut fast_kind, &mut chase, &args[0], INT);
                            let skip_state =
                                slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, None, p);
                            if !n_known {
                                self.load(&args[0], p, "%rax");
                                self.emit_whnf_tag_check("%rax", &slow);
                            }
                            self.operand(&args[0], p, "%rcx");
                            self.emit("cmpq $256, %rcx");
                            let _ = writeln!(self.out, "    ja {slow}");
                            self.emit("leaq 7(%rcx), %rdx");
                            self.emit("shrq $3, %rdx");
                            self.emit("leaq 8(,%rdx,8), %rax");
                            self.emit("movl $16, %r14d");
                            self.emit("cmpq $16, %rax");
                            self.emit("cmovbq %r14, %rax");
                            self.emit("leaq (%r12,%rax), %r14");
                            self.emit("cmpq %r13, %r14");
                            let _ = writeln!(self.out, "    ja {slow}");
                            self.emit("movq %r12, %rax");
                            self.emit("movq %r14, %r12");
                            self.emit("shlq $32, %rcx");
                            self.emit("movq %rdx, %r14");
                            self.emit("shlq $8, %r14");
                            self.emit("orq %rcx, %r14");
                            let _ = writeln!(self.out, "    orq ${BYTES}, %r14");
                            self.emit("movq %r14, (%rax)");
                            let zlp = self.label("ba_z");
                            let zdn = self.label("ba_zdn");
                            self.emit("testq %rdx, %rdx");
                            let _ = writeln!(self.out, "    jz {zdn}");
                            self.emit("leaq 8(%rax), %rcx");
                            self.put_label(&zlp);
                            self.emit("movq $0, (%rcx)");
                            self.emit("addq $8, %rcx");
                            self.emit("decq %rdx");
                            let _ = writeln!(self.out, "    jnz {zlp}");
                            self.put_label(&zdn);
                            self.emit("incq %rax");
                            let val_reg = (slots[1] != UNUSED_SLOT).then_some("%rax");
                            self.finish_fused_pair(
                                scrut,
                                bslot,
                                alts,
                                slots,
                                body,
                                p,
                                sp,
                                size,
                                saved_safe,
                                saved_cache,
                                saved_kind,
                                fast_kind,
                                skip_state,
                                val_reg,
                                Some(KnownVal::Kind(BYTES)),
                                val_reg.is_some(),
                                Some(slow),
                                &chase,
                            );
                            return true;
                        }
                    }

                    // 1f. `newArray#` / `newSmallArray#` (0..=64 elements: inline nursery bump-alloc)
                    if matches!(name, "newArray#" | "newSmallArray#")
                        && args.len() == 3
                        && int_ok(&args[0])
                        && non_alloc(&args[1])
                        && !free_blocked
                    {
                        if let Atom::Lit(SLit::Int(n)) = args[0] {
                            if (0..=64).contains(&n) {
                                let n = n as usize;
                                let alloc_words = (1 + n).max(2);
                                let skip_state = slots[0] == UNUSED_SLOT
                                    || self.state_slot_unused(slots[0], body, None, p);
                                let val_reg = if slots[1] != UNUSED_SLOT {
                                    self.alloc(alloc_words, p);
                                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(ARRAY, n as u64, 0));
                                    if n > 0 {
                                        self.load(&args[1], p, "%rcx");
                                        if n <= 8 {
                                            for i in 0..n {
                                                let _ = writeln!(self.out, "    movq %rcx, {}(%rax)", 8 * (i + 1));
                                            }
                                        } else {
                                            let flp = self.label("arr_f");
                                            self.emit("leaq 8(%rax), %rdx");
                                            let _ = writeln!(self.out, "    movl ${n}, %r14d");
                                            self.put_label(&flp);
                                            self.emit("movq %rcx, (%rdx)");
                                            self.emit("addq $8, %rdx");
                                            self.emit("decl %r14d");
                                            let _ = writeln!(self.out, "    jnz {flp}");
                                        }
                                    }
                                    self.emit("incq %rax");
                                    Some("%rax")
                                } else {
                                    None
                                };
                                self.finish_fused_pair(
                                    scrut,
                                    bslot,
                                    alts,
                                    slots,
                                    body,
                                    p,
                                    sp,
                                    size,
                                    saved_safe,
                                    saved_cache,
                                    saved_kind,
                                    saved_kind.clone(),
                                    skip_state,
                                    val_reg,
                                    Some(KnownVal::Kind(ARRAY)),
                                    val_reg.is_some(),
                                    None,
                                    &[],
                                );
                                return true;
                            }
                        } else {
                            let n_known = is_known_int(&args[0]);
                            let slow = self.label("slow");
                            let mut fast_kind = saved_kind.clone();
                            let mut chase = Vec::new();
                            record_slot(&mut fast_kind, &mut chase, &args[0], INT);
                            let skip_state =
                                slots[0] == UNUSED_SLOT || self.state_slot_unused(slots[0], body, None, p);
                            if !n_known {
                                self.load(&args[0], p, "%rax");
                                self.emit_whnf_tag_check("%rax", &slow);
                            }
                            self.operand(&args[0], p, "%rdx");
                            self.emit("cmpq $64, %rdx");
                            let _ = writeln!(self.out, "    ja {slow}");
                            self.emit("leaq 8(,%rdx,8), %rax");
                            self.emit("movl $16, %r14d");
                            self.emit("cmpq $16, %rax");
                            self.emit("cmovbq %r14, %rax");
                            self.emit("leaq (%r12,%rax), %r14");
                            self.emit("cmpq %r13, %r14");
                            let _ = writeln!(self.out, "    ja {slow}");
                            self.emit("movq %r12, %rax");
                            self.emit("movq %r14, %r12");
                            self.emit("movq %rdx, %r14");
                            self.emit("shlq $8, %r14");
                            let _ = writeln!(self.out, "    orq ${ARRAY}, %r14");
                            self.emit("movq %r14, (%rax)");
                            let flp = self.label("arr_f");
                            let fdn = self.label("arr_fdn");
                            self.emit("testq %rdx, %rdx");
                            let _ = writeln!(self.out, "    jz {fdn}");
                            self.load(&args[1], p, "%rcx");
                            self.emit("leaq 8(%rax), %r14");
                            self.put_label(&flp);
                            self.emit("movq %rcx, (%r14)");
                            self.emit("addq $8, %r14");
                            self.emit("decq %rdx");
                            let _ = writeln!(self.out, "    jnz {flp}");
                            self.put_label(&fdn);
                            self.emit("incq %rax");
                            let val_reg = (slots[1] != UNUSED_SLOT).then_some("%rax");
                            self.finish_fused_pair(
                                scrut,
                                bslot,
                                alts,
                                slots,
                                body,
                                p,
                                sp,
                                size,
                                saved_safe,
                                saved_cache,
                                saved_kind,
                                fast_kind,
                                skip_state,
                                val_reg,
                                Some(KnownVal::Kind(ARRAY)),
                                val_reg.is_some(),
                                Some(slow),
                                &chase,
                            );
                            return true;
                        }
                    }

                    // 1g. Unsafe leaf `ccall:` / standard `<string.h>` `capi:` memory ops (`memcmp`,
                    // `strlen`, and unused-result `memcpy`/`memmove`/`memset`).
                    if !free_blocked
                        && !name.starts_with('!')
                        && (name.starts_with("ccall:")
                            || crate::ccall::parse_capi(name).is_some_and(|ca| {
                                !ca.value && (ca.header.is_empty() || ca.header == "string.h")
                            }))
                    {
                        if let Some((sig, ret, sym)) = crate::ccall::parse(name) {
                            let no_fp = sig.bytes().all(|b| b != b'd' && b != b'f');
                            let ptr_ok = |a: &Atom| {
                                !is_raw(a) && !matches!(a, Atom::Lit(l) if !matches!(l, SLit::Addr(_)))
                            };
                            let c_int_ok = |a: &Atom| {
                                !matches!(a, Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                            };
                            let save_regs: Vec<&'static str> =
                                saved_cache.iter().map(|c| c.reg).collect();
                            if no_fp
                                && sym == "memcmp"
                                && sig.len() == 3
                                && (args.len() == 3 || args.len() == 4)
                                && matches!(ret, 'w' | 'i')
                                && ptr_ok(&args[0])
                                && ptr_ok(&args[1])
                                && c_int_ok(&args[2])
                            {
                                let slow = self.label("slow");
                                let done = self.label("cc_dn");
                                let skip_state = slots[0] == UNUSED_SLOT
                                    || self.state_slot_unused(slots[0], body, None, p);
                                if is_raw(&args[2]) || matches!(args[2], Atom::Lit(SLit::Int(_))) {
                                    self.operand(&args[2], p, "%rdx");
                                } else {
                                    self.load(&args[2], p, "%rax");
                                    self.emit_unbox_ccall_int_rax(&slow);
                                    self.emit("movq %rax, %rdx");
                                }
                                if matches!(args[0], Atom::Lit(SLit::Addr(_))) {
                                    self.emit_load_resolved_addr_rax(&args[0], p);
                                } else {
                                    self.load(&args[0], p, "%rax");
                                    self.emit_unbox_ccall_ptr_rax(&slow);
                                }
                                self.emit("movq %rax, %r14");
                                if matches!(args[1], Atom::Lit(SLit::Addr(_))) {
                                    self.emit_load_resolved_addr_rax(&args[1], p);
                                } else {
                                    self.load(&args[1], p, "%rax");
                                    self.emit_unbox_ccall_ptr_rax(&slow);
                                }
                                self.emit("xorl %ecx, %ecx");
                                self.emit("testq %rdx, %rdx");
                                let _ = writeln!(self.out, "    jle {done}");
                                self.emit_leaf_c_call("memcmp", 3, &save_regs);
                                self.emit("movslq %eax, %rcx");
                                self.put_label(&done);
                                let val_reg = if slots[1] != UNUSED_SLOT {
                                    self.cache = saved_cache.to_vec();
                                    self.safe_slots = saved_safe;
                                    self.box_int_rcx(p);
                                    Some("%r14")
                                } else {
                                    None
                                };
                                self.finish_fused_pair(
                                    scrut,
                                    bslot,
                                    alts,
                                    slots,
                                    body,
                                    p,
                                    sp,
                                    size,
                                    saved_safe,
                                    saved_cache,
                                    saved_kind,
                                    saved_kind.clone(),
                                    skip_state,
                                    val_reg,
                                    Some(KnownVal::Kind(INT)),
                                    false,
                                    Some(slow),
                                    &[],
                                );
                                return true;
                            }
                            if no_fp
                                && sym == "strlen"
                                && sig.len() == 1
                                && (args.len() == 1 || args.len() == 2)
                                && matches!(ret, 'i' | 'w' | 'W')
                                && ptr_ok(&args[0])
                            {
                                let lit_addr = matches!(args[0], Atom::Lit(SLit::Addr(_)));
                                let slow = (!lit_addr).then(|| self.label("slow"));
                                let done = self.label("cc_dn");
                                let skip_state = slots[0] == UNUSED_SLOT
                                    || self.state_slot_unused(slots[0], body, None, p);
                                if lit_addr {
                                    self.emit_load_resolved_addr_rax(&args[0], p);
                                } else {
                                    self.load(&args[0], p, "%rax");
                                    self.emit_unbox_ccall_ptr_rax(slow.as_ref().unwrap());
                                }
                                self.emit("movq %rax, %r14");
                                self.emit("xorl %ecx, %ecx");
                                self.emit("testq %r14, %r14");
                                let _ = writeln!(self.out, "    je {done}");
                                self.emit_leaf_c_call("strlen", 1, &save_regs);
                                match ret {
                                    'w' => self.emit("movslq %eax, %rcx"),
                                    'W' => self.emit("movl %eax, %ecx"),
                                    _ => self.emit("movq %rax, %rcx"),
                                }
                                self.put_label(&done);
                                let val_reg = if slots[1] != UNUSED_SLOT {
                                    self.cache = saved_cache.to_vec();
                                    self.safe_slots = saved_safe;
                                    self.box_int_rcx(p);
                                    Some("%r14")
                                } else {
                                    None
                                };
                                self.finish_fused_pair(
                                    scrut,
                                    bslot,
                                    alts,
                                    slots,
                                    body,
                                    p,
                                    sp,
                                    size,
                                    saved_safe,
                                    saved_cache,
                                    saved_kind,
                                    saved_kind.clone(),
                                    skip_state,
                                    val_reg,
                                    Some(KnownVal::Kind(INT)),
                                    false,
                                    slow,
                                    &[],
                                );
                                return true;
                            }
                            if no_fp
                                && matches!(sym, "memcpy" | "memmove" | "memset")
                                && sig.len() == 3
                                && (args.len() == 3 || args.len() == 4)
                                && slots[1] == UNUSED_SLOT
                                && ptr_ok(&args[0])
                                && (if sym == "memset" { c_int_ok(&args[1]) } else { ptr_ok(&args[1]) })
                                && c_int_ok(&args[2])
                            {
                                let slow = self.label("slow");
                                let done = self.label("cc_dn");
                                let skip_state = slots[0] == UNUSED_SLOT
                                    || self.state_slot_unused(slots[0], body, None, p);
                                if is_raw(&args[2]) || matches!(args[2], Atom::Lit(SLit::Int(_))) {
                                    self.operand(&args[2], p, "%rdx");
                                } else {
                                    self.load(&args[2], p, "%rax");
                                    self.emit_unbox_ccall_int_rax(&slow);
                                    self.emit("movq %rax, %rdx");
                                }
                                if matches!(args[0], Atom::Lit(SLit::Addr(_))) {
                                    self.emit_load_resolved_addr_rax(&args[0], p);
                                } else {
                                    self.load(&args[0], p, "%rax");
                                    self.emit_unbox_ccall_ptr_rax(&slow);
                                }
                                self.emit("movq %rax, %r14");
                                if sym == "memset" {
                                    if is_raw(&args[1]) || matches!(args[1], Atom::Lit(SLit::Int(_))) {
                                        self.operand(&args[1], p, "%rax");
                                    } else {
                                        self.load(&args[1], p, "%rax");
                                        self.emit_unbox_ccall_int_rax(&slow);
                                    }
                                    self.emit("movzbl %al, %eax");
                                } else if matches!(args[1], Atom::Lit(SLit::Addr(_))) {
                                    self.emit_load_resolved_addr_rax(&args[1], p);
                                } else {
                                    self.load(&args[1], p, "%rax");
                                    self.emit_unbox_ccall_ptr_rax(&slow);
                                }
                                self.emit("testq %rdx, %rdx");
                                let _ = writeln!(self.out, "    jle {done}");
                                let c_sym = if sym == "memset" { "memset" } else { "memmove" };
                                self.emit_leaf_c_call(c_sym, 3, &save_regs);
                                self.put_label(&done);
                                self.finish_fused_pair(
                                    scrut,
                                    bslot,
                                    alts,
                                    slots,
                                    body,
                                    p,
                                    sp,
                                    size,
                                    saved_safe,
                                    saved_cache,
                                    saved_kind,
                                    saved_kind.clone(),
                                    skip_state,
                                    None,
                                    None,
                                    false,
                                    Some(slow),
                                    &[],
                                );
                                return true;
                            }
                        }
                    }
                }
            }
        }

        // 2. State-only unit primops: `case prim of _ -> body` or `Builtin.() -> body`.
        let unit_body = match &alts[..] {
            [SAlt::Default(body)] => Some(body),
            [SAlt::Con(c, slots, body)] if c == "Builtin.()" && slots.is_empty() => Some(body),
            _ => None,
        };
        if let Some(body) = unit_body {
            if !matches!(body, SExpr::Fail(_)) {
                let free_blocked = !p.f.has_closure
                    && (args.iter().any(|a| matches!(a, Atom::Free(_))) || Self::expr_uses_free(body));
                let save_regs: Vec<&'static str> = saved_cache.iter().map(|c| c.reg).collect();

                // 2a. `writeArray#` / `writeSmallArray#`
                if matches!(name, "writeArray#" | "writeSmallArray#")
                    && args.len() == 4
                    && !is_raw(&args[0])
                    && !matches!(args[0], Atom::Lit(_))
                    && int_ok(&args[1])
                    && non_alloc(&args[2])
                {
                    let arr_known = is_known_kind(&args[0], ARRAY);
                    let idx_known = is_known_int(&args[1]);
                    let slow = (!arr_known || !idx_known).then(|| self.label("slow"));
                    let mut fast_kind = saved_kind.clone();
                    let mut chase = Vec::new();
                    record_slot(&mut fast_kind, &mut chase, &args[0], ARRAY);
                    record_slot(&mut fast_kind, &mut chase, &args[1], INT);
                    let mut rax_has_arr = false;
                    if !arr_known {
                        let sl = slow.as_ref().unwrap();
                        self.load(&args[0], p, "%rax");
                        self.emit_whnf_tag_check("%rax", sl);
                        rax_has_arr = true;
                    }
                    if !idx_known {
                        let sl = slow.as_ref().unwrap();
                        self.load(&args[1], p, "%rax");
                        self.emit_whnf_tag_check("%rax", sl);
                        rax_has_arr = false;
                    }
                    let idx_str = match &args[1] {
                        Atom::Slot(s) if *s & RAW != 0 => match self.cached(*s) {
                            Some(r) => r,
                            None => {
                                self.operand(&args[1], p, "%rdx");
                                "%rdx"
                            }
                        },
                        _ => {
                            self.operand(&args[1], p, "%rdx");
                            "%rdx"
                        }
                    };
                    if !rax_has_arr {
                        self.load(&args[0], p, "%rax");
                    }
                    self.load(&args[2], p, "%rcx");
                    self.emit(&format!("movq %rcx, 7(%rax,{idx_str},8)"));
                    self.write_barrier("%rax", "%rcx");
                    self.finish_fused_unit(
                        scrut,
                        bslot,
                        alts,
                        body,
                        p,
                        sp,
                        size,
                        saved_safe,
                        saved_cache,
                        saved_kind,
                        post_cache,
                        fast_kind,
                        slow,
                        &chase,
                    );
                    return true;
                }

                // 2b. `copyByteArray#` / `copyMutableByteArray#` / `copyMutableByteArrayNonOverlapping#`
                if matches!(
                    name,
                    "copyByteArray#" | "copyMutableByteArray#" | "copyMutableByteArrayNonOverlapping#"
                ) && args.len() == 6
                    && !free_blocked
                    && !is_raw(&args[0])
                    && !matches!(args[0], Atom::Lit(_))
                    && int_ok(&args[1])
                    && !is_raw(&args[2])
                    && !matches!(args[2], Atom::Lit(_))
                    && int_ok(&args[3])
                    && int_ok(&args[4])
                {
                    let slow = self.label("slow");
                    let done = self.label("cp_dn");
                    let mut fast_kind = saved_kind.clone();
                    let mut chase = Vec::new();
                    for (idx, kind) in [(0, BYTES), (1, INT), (2, BYTES), (3, INT), (4, INT)] {
                        let known = if kind == INT {
                            is_known_int(&args[idx])
                        } else {
                            is_known_kind(&args[idx], kind)
                        };
                        if !known {
                            self.load(&args[idx], p, "%rax");
                            self.emit_whnf_tag_check("%rax", &slow);
                        }
                        record_slot(&mut fast_kind, &mut chase, &args[idx], kind);
                    }
                    self.operand(&args[4], p, "%rdx");
                    self.emit("testq %rdx, %rdx");
                    let _ = writeln!(self.out, "    jle {done}");
                    // Bounds-check src range [so, so + n] against src length.
                    self.operand(&args[1], p, "%rcx");
                    self.load(&args[0], p, "%rax");
                    self.emit("movq -1(%rax), %r14");
                    self.emit("shrq $32, %r14");
                    self.emit("cmpq %r14, %rcx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    self.emit("subq %rcx, %r14");
                    self.emit("cmpq %r14, %rdx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    // Bounds-check dst range [dof, dof + n] and stage dst_ptr in %r14.
                    self.operand(&args[3], p, "%rcx");
                    self.load(&args[2], p, "%rax");
                    self.emit("movq -1(%rax), %r14");
                    self.emit("shrq $32, %r14");
                    self.emit("cmpq %r14, %rcx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    self.emit("subq %rcx, %r14");
                    self.emit("cmpq %r14, %rdx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    self.emit("leaq 7(%rax,%rcx), %r14");
                    // Stage src_ptr in %rax and call memmove@PLT.
                    self.operand(&args[1], p, "%rcx");
                    self.load(&args[0], p, "%rax");
                    self.emit("leaq 7(%rax,%rcx), %rax");
                    self.emit_leaf_c_call("memmove", 3, &save_regs);
                    self.put_label(&done);
                    self.finish_fused_unit(
                        scrut,
                        bslot,
                        alts,
                        body,
                        p,
                        sp,
                        size,
                        saved_safe,
                        saved_cache,
                        saved_kind,
                        post_cache,
                        fast_kind,
                        Some(slow),
                        &chase,
                    );
                    return true;
                }

                // 2c. `copyByteArrayToAddr#` / `copyMutableByteArrayToAddr#`
                if matches!(name, "copyByteArrayToAddr#" | "copyMutableByteArrayToAddr#")
                    && args.len() == 5
                    && !free_blocked
                    && !is_raw(&args[0])
                    && !matches!(args[0], Atom::Lit(_))
                    && int_ok(&args[1])
                    && !is_raw(&args[2])
                    && !matches!(&args[2], Atom::Lit(l) if !matches!(l, SLit::Addr(_)))
                    && int_ok(&args[3])
                {
                    let arr_known = is_known_kind(&args[0], BYTES);
                    let so_known = is_known_int(&args[1]);
                    let dst_known = matches!(args[2], Atom::Lit(SLit::Addr(_)))
                        || is_known_kind(&args[2], ADDR);
                    let n_known = is_known_int(&args[3]);
                    let slow = (!arr_known || !so_known || !dst_known || !n_known)
                        .then(|| self.label("slow"));
                    let done = self.label("cp_dn");
                    let mut fast_kind = saved_kind.clone();
                    let mut chase = Vec::new();
                    if !arr_known {
                        self.load(&args[0], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    if !so_known {
                        self.load(&args[1], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    if !dst_known {
                        let sl = slow.as_ref().unwrap();
                        self.load(&args[2], p, "%rax");
                        self.emit_tag1_kind_check("%rax", ADDR, sl, sl);
                    }
                    if !n_known {
                        self.load(&args[3], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    record_slot(&mut fast_kind, &mut chase, &args[0], BYTES);
                    record_slot(&mut fast_kind, &mut chase, &args[1], INT);
                    record_slot(&mut fast_kind, &mut chase, &args[2], ADDR);
                    record_slot(&mut fast_kind, &mut chase, &args[3], INT);
                    self.operand(&args[3], p, "%rdx");
                    self.emit("testq %rdx, %rdx");
                    let _ = writeln!(self.out, "    jle {done}");
                    self.emit_load_resolved_addr_rax(&args[2], p);
                    self.emit("movq %rax, %r14");
                    self.operand(&args[1], p, "%rcx");
                    self.load(&args[0], p, "%rax");
                    self.emit("leaq 7(%rax,%rcx), %rax");
                    self.emit_leaf_c_call("memmove", 3, &save_regs);
                    self.put_label(&done);
                    self.finish_fused_unit(
                        scrut,
                        bslot,
                        alts,
                        body,
                        p,
                        sp,
                        size,
                        saved_safe,
                        saved_cache,
                        saved_kind,
                        post_cache,
                        fast_kind,
                        slow,
                        &chase,
                    );
                    return true;
                }

                // 2d. `copyAddrToByteArray#`
                if name == "copyAddrToByteArray#"
                    && args.len() == 5
                    && !free_blocked
                    && !is_raw(&args[0])
                    && !matches!(&args[0], Atom::Lit(l) if !matches!(l, SLit::Addr(_)))
                    && !is_raw(&args[1])
                    && !matches!(args[1], Atom::Lit(_))
                    && int_ok(&args[2])
                    && int_ok(&args[3])
                {
                    let src_known = matches!(args[0], Atom::Lit(SLit::Addr(_)))
                        || is_known_kind(&args[0], ADDR);
                    let arr_known = is_known_kind(&args[1], BYTES);
                    let dof_known = is_known_int(&args[2]);
                    let n_known = is_known_int(&args[3]);
                    let slow = (!src_known || !arr_known || !dof_known || !n_known)
                        .then(|| self.label("slow"));
                    let done = self.label("cp_dn");
                    let mut fast_kind = saved_kind.clone();
                    let mut chase = Vec::new();
                    if !src_known {
                        let sl = slow.as_ref().unwrap();
                        self.load(&args[0], p, "%rax");
                        self.emit_tag1_kind_check("%rax", ADDR, sl, sl);
                    }
                    if !arr_known {
                        self.load(&args[1], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    if !dof_known {
                        self.load(&args[2], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    if !n_known {
                        self.load(&args[3], p, "%rax");
                        self.emit_whnf_tag_check("%rax", slow.as_ref().unwrap());
                    }
                    record_slot(&mut fast_kind, &mut chase, &args[0], ADDR);
                    record_slot(&mut fast_kind, &mut chase, &args[1], BYTES);
                    record_slot(&mut fast_kind, &mut chase, &args[2], INT);
                    record_slot(&mut fast_kind, &mut chase, &args[3], INT);
                    self.operand(&args[3], p, "%rdx");
                    self.emit("testq %rdx, %rdx");
                    let _ = writeln!(self.out, "    jle {done}");
                    self.operand(&args[2], p, "%rcx");
                    self.load(&args[1], p, "%rax");
                    self.emit("leaq 7(%rax,%rcx), %r14");
                    self.emit_load_resolved_addr_rax(&args[0], p);
                    self.emit_leaf_c_call("memmove", 3, &save_regs);
                    self.put_label(&done);
                    self.finish_fused_unit(
                        scrut,
                        bslot,
                        alts,
                        body,
                        p,
                        sp,
                        size,
                        saved_safe,
                        saved_cache,
                        saved_kind,
                        post_cache,
                        fast_kind,
                        slow,
                        &chase,
                    );
                    return true;
                }

                // 2e. `setByteArray#`
                if name == "setByteArray#"
                    && args.len() == 5
                    && !free_blocked
                    && !is_raw(&args[0])
                    && !matches!(args[0], Atom::Lit(_))
                    && int_ok(&args[1])
                    && int_ok(&args[2])
                    && int_ok(&args[3])
                {
                    let slow = self.label("slow");
                    let done = self.label("set_dn");
                    let mut fast_kind = saved_kind.clone();
                    let mut chase = Vec::new();
                    for (idx, kind) in [(0, BYTES), (1, INT), (2, INT), (3, INT)] {
                        let known = if kind == INT {
                            is_known_int(&args[idx])
                        } else {
                            is_known_kind(&args[idx], kind)
                        };
                        if !known {
                            self.load(&args[idx], p, "%rax");
                            self.emit_whnf_tag_check("%rax", &slow);
                        }
                        record_slot(&mut fast_kind, &mut chase, &args[idx], kind);
                    }
                    self.operand(&args[2], p, "%rdx");
                    self.emit("testq %rdx, %rdx");
                    let _ = writeln!(self.out, "    jle {done}");
                    self.operand(&args[1], p, "%rcx");
                    self.load(&args[0], p, "%rax");
                    self.emit("movq -1(%rax), %r14");
                    self.emit("shrq $32, %r14");
                    self.emit("cmpq %r14, %rcx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    self.emit("subq %rcx, %r14");
                    self.emit("cmpq %r14, %rdx");
                    let _ = writeln!(self.out, "    ja {slow}");
                    self.emit("leaq 7(%rax,%rcx), %r14");
                    self.operand(&args[3], p, "%rax");
                    self.emit("movzbl %al, %eax");
                    self.emit_leaf_c_call("memset", 3, &save_regs);
                    self.put_label(&done);
                    self.finish_fused_unit(
                        scrut,
                        bslot,
                        alts,
                        body,
                        p,
                        sp,
                        size,
                        saved_safe,
                        saved_cache,
                        saved_kind,
                        post_cache,
                        fast_kind,
                        Some(slow),
                        &chase,
                    );
                    return true;
                }
            }
        }

        false
    }

    /// Extracts a two-way comparison-and-branch `case (a op b) as r of _ -> case r of 0# -> f; _ -> t`
    /// (or `1# -> t; _ -> f`) returning `(cc, is_char, args, true_body, false_body)` when `r` is dead.
    fn extract_two_way_cmp<'a>(
        &self,
        e: &'a SExpr,
        p: Pos,
    ) -> Option<(&'static str, bool, &'a [Atom], &'a SExpr, &'a SExpr)> {
        let SExpr::Case(scrut, bslot, alts) = e else { return None };
        if *bslot & RAW == 0 {
            return None;
        }
        let SExpr::Prim(name, args) = scrut.as_ref() else { return None };
        if args.len() != 2 {
            return None;
        }
        let (cc, is_char) = match int_op(name)? {
            K::Cmp(set) => (&set[3..], false),
            K::CharCmp(set) => (&set[3..], true),
            _ => return None,
        };
        let in_kind = if is_char { CHAR } else { INT };
        let lit_ok = |l: &SLit| matches!((l, in_kind), (SLit::Int(_), INT) | (SLit::Char(_), CHAR));
        if args.iter().any(|a| matches!(a, Atom::Lit(l) if !lit_ok(l))) {
            return None;
        }
        let [SAlt::Default(SExpr::Case(inner_scrut, _, inner_alts))] = &alts[..] else { return None };
        if !matches!(inner_scrut.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == *bslot) {
            return None;
        }
        let end = inner_alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(inner_alts.len(), |i| i + 1);
        let inner_alts = &inner_alts[..end];
        let body_of = |a: &SAlt| match a {
            SAlt::Lit(_, e) | SAlt::Default(e) | SAlt::Con(_, _, e) => e as *const SExpr,
        };
        let uses_b = inner_alts.iter().any(|a| {
            self.raw_uses
                .get(&body_of(a))
                .is_none_or(|u| u.binary_search(bslot).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
        });
        if uses_b || (p.mode == Mode::Scrut && self.live.last().is_none_or(|l| l.contains(bslot) || l.contains(&ALL_LIVE))) {
            return None;
        }
        match inner_alts {
            [SAlt::Lit(Lit::Int(0), f_body), SAlt::Default(t_body)]
            | [SAlt::Lit(Lit::Int(0), f_body), SAlt::Lit(Lit::Int(1), t_body), ..] => {
                Some((cc, is_char, args, t_body, f_body))
            }
            [SAlt::Lit(Lit::Int(1), t_body), SAlt::Default(f_body)]
            | [SAlt::Lit(Lit::Int(1), t_body), SAlt::Lit(Lit::Int(0), f_body), ..] => {
                Some((cc, is_char, args, t_body, f_body))
            }
            _ => None,
        }
    }

    fn negate_cc(cc: &'static str) -> &'static str {
        match cc {
            "e" => "ne", "ne" => "e", "l" => "ge", "le" => "g", "g" => "le", "ge" => "l",
            "b" => "ae", "be" => "a", "a" => "be", "ae" => "b",
            other => panic!("internal: condition {other}"),
        }
    }

    fn flip_cc(cc: &'static str) -> &'static str {
        match cc {
            "e" => "e", "ne" => "ne", "l" => "g", "g" => "l", "le" => "ge", "ge" => "le",
            "b" => "a", "a" => "b", "be" => "ae", "ae" => "be",
            other => panic!("internal: condition {other}"),
        }
    }

    /// Checks whether `branch` is a nested comparison on the same `(a0, a1)` pair (or swapped),
    /// returning `(cc2, t2, f2)` so both comparisons share a single `cmpq`/`cmpl`.
    fn nested_same_cmp<'a>(
        &self,
        branch: &'a SExpr,
        args: &[Atom],
        is_char: bool,
        p: Pos,
    ) -> Option<(&'static str, &'a SExpr, &'a SExpr)> {
        let (cc2, is_char2, args2, t2, f2) = self.extract_two_way_cmp(branch, p)?;
        if is_char2 != is_char {
            return None;
        }
        if args2[0] == args[0] && args2[1] == args[1] {
            Some((cc2, t2, f2))
        } else if args2[0] == args[1] && args2[1] == args[0] {
            Some((Self::flip_cc(cc2), t2, f2))
        } else {
            None
        }
    }

    /// Registers a join point: tiny 0-parameter joins with <= 2 jump sites are inlined at each
    /// jump (preserving cached raw registers across the jump), returning `None`; larger or
    /// parameterized joins receive an out-of-line label `Some(lbl)`.
    fn register_join(&mut self, id: u32, params: &[u32], code: &SExpr, jump_count: usize) -> Option<String> {
        let mut uses = crate::fx::FxHashSet::default();
        let mut local = HashMap::default();
        local.insert(id, crate::fx::FxHashSet::default());
        self.slot_uses_in(code, &mut uses, &mut local);
        for &p in params {
            if p & RAW != 0 {
                let pi = raw_idx(p);
                uses.retain(|&k| k == ALL_LIVE || k & RAW == 0 || raw_idx(k) != pi);
            } else {
                uses.remove(&p);
            }
        }
        self.join_uses.insert(id, uses);
        if params.is_empty() && jump_count <= 2 && sexpr_size(code) <= 32 && !has_join_jump_or_closure(code) {
            let rc = std::rc::Rc::new(code.clone());
            let mut dummy = HashMap::default();
            self.find_raw_uses(&rc, &mut dummy);
            self.inline_joins.insert(id, rc);
            return None;
        }
        let l = self.label("join");
        self.joins.insert(id, (l.clone(), params.to_vec()));
        Some(l)
    }

    /// Fuses single-bit mask chains (`(1 << (i & 63))` followed by bit-clear `w & ~m`, bit-set
    /// `w | m`, or bit-test `(w & m) /= 0`) into single x86-64 `btrq`/`btsq`/`btq` instructions.
    /// Register-destination `btq`/`btrq`/`btsq` mask the bit offset modulo 64 in hardware, so
    /// the explicit `andI# i 63#` and shift mask disappear along with their temporary registers.
    fn try_bit_op(&mut self, name: &str, args: &[Atom], b: u32, body: &SExpr, p: Pos) -> bool {
        fn slot_matches(a: &Atom, s: u32) -> bool {
            matches!(a, Atom::Slot(x) if *x & RAW != 0 && raw_idx(*x) == raw_idx(s))
        }
        fn other_operand<'a>(args: &'a [Atom], s: u32) -> Option<&'a Atom> {
            if args.len() != 2 {
                return None;
            }
            if slot_matches(&args[0], s) && !slot_matches(&args[1], s) {
                Some(&args[1])
            } else if slot_matches(&args[1], s) && !slot_matches(&args[0], s) {
                Some(&args[0])
            } else {
                None
            }
        }
        fn const_val(a: &Atom, consts: &[(u32, i64)]) -> Option<i64> {
            match a {
                Atom::Lit(SLit::Int(v)) => Some(*v),
                Atom::Slot(s) if *s & RAW != 0 => {
                    consts.iter().rev().find(|&&(cs, _)| raw_idx(cs) == raw_idx(*s)).map(|&(_, v)| v)
                }
                _ => None,
            }
        }
        fn skip_id_casts<'a>(
            mut cur: u32,
            mut e: &'a SExpr,
            dead: &mut Vec<u32>,
            consts: &mut Vec<(u32, i64)>,
        ) -> (u32, &'a SExpr) {
            while let SExpr::Case(scrut, next_b, alts) = e {
                let (SExpr::Prim(pname, pargs), [SAlt::Default(next)]) = (scrut.as_ref(), &alts[..]) else {
                    break;
                };
                if *next_b & RAW != 0
                    && matches!(pname.as_str(), "int2Word#" | "word2Int#")
                    && pargs.len() == 1
                {
                    if slot_matches(&pargs[0], cur) {
                        dead.push(cur);
                        cur = *next_b;
                        e = next;
                        continue;
                    }
                    if let Atom::Lit(SLit::Int(v)) = pargs[0] {
                        if raw_idx(*next_b) != raw_idx(cur) {
                            consts.push((*next_b, v));
                            dead.push(*next_b);
                            e = next;
                            continue;
                        }
                    }
                }
                break;
            }
            (cur, e)
        }
        let mut dead = Vec::new();
        let mut consts = Vec::new();
        let (bit_atom, mask_b, after_mask) = if matches!(name, "andI#" | "and#") && args.len() == 2 {
            let bit_a = if matches!(args[1], Atom::Lit(SLit::Int(63))) {
                &args[0]
            } else if matches!(args[0], Atom::Lit(SLit::Int(63))) {
                &args[1]
            } else {
                return false;
            };
            if !is_raw(bit_a) && !matches!(bit_a, Atom::Lit(SLit::Int(_))) {
                return false;
            }
            let (rem_slot, after_rem) = skip_id_casts(b, body, &mut dead, &mut consts);
            dead.push(rem_slot);
            let SExpr::Case(sh_scrut, b_mask, sh_alts) = after_rem else {
                return false;
            };
            let (SExpr::Prim(sh_name, sh_args), [SAlt::Default(next)]) = (sh_scrut.as_ref(), &sh_alts[..]) else {
                return false;
            };
            if *b_mask & RAW == 0
                || !matches!(sh_name.as_str(), "uncheckedShiftL#" | "uncheckedIShiftL#")
                || sh_args.len() != 2
                || const_val(&sh_args[0], &consts) != Some(1)
                || !slot_matches(&sh_args[1], rem_slot)
            {
                return false;
            }
            (bit_a, *b_mask, next)
        } else if matches!(name, "uncheckedShiftL#" | "uncheckedIShiftL#")
            && args.len() == 2
            && matches!(args[0], Atom::Lit(SLit::Int(1)))
        {
            match &args[1] {
                Atom::Slot(s) if *s & RAW != 0 => {}
                Atom::Lit(SLit::Int(v)) if (0..64).contains(v) => {}
                _ => return false,
            }
            (&args[1], b, body)
        } else {
            return false;
        };
        let (mask_slot, after_mask) = skip_id_casts(mask_b, after_mask, &mut dead, &mut consts);
        dead.push(mask_slot);
        let SExpr::Case(scrut1, b1, alts1) = after_mask else {
            return false;
        };
        let (SExpr::Prim(name1, args1), [SAlt::Default(next1)]) = (scrut1.as_ref(), &alts1[..]) else {
            return false;
        };
        if *b1 & RAW == 0 {
            return false;
        }
        let not_in_dead = |a: &Atom, dead: &[u32]| -> bool {
            matches!(a, Atom::Slot(s) if *s & RAW != 0 && !dead.iter().any(|d| raw_idx(*d) == raw_idx(*s)))
        };
        // Helper to emit `btrq` / `btsq` into a register for `word_atom`, reusing it if dead in `cont`.
        let emit_bit_mod = |g: &mut Self, op: &str, word_atom: &Atom, res_slot: u32, cont: &SExpr| {
            let bit_src = g.raw_src(bit_atom, p, &[]);
            let avoid_bit: &[&str] = match bit_src {
                Src::Reg(r) => &[r],
                Src::Imm(_) => &[],
            };
            let Src::Reg(word_reg) = g.raw_src(word_atom, p, avoid_bit) else {
                unreachable!()
            };
            let reuse = matches!(
                word_atom,
                Atom::Slot(ws) if raw_idx(*ws) == raw_idx(res_slot) || !g.raw_live(*ws, cont, p)
            );
            let dst = if reuse {
                word_reg
            } else {
                let avoid: Vec<&str> = match bit_src {
                    Src::Reg(br) if br != word_reg => vec![br, word_reg],
                    _ => vec![word_reg],
                };
                let d = g.fresh_reg(p, &avoid);
                g.emit(&format!("movq {word_reg}, {d}"));
                d
            };
            match bit_src {
                Src::Reg(br) => g.emit(&format!("{op} {br}, {dst}")),
                Src::Imm(v) => g.emit(&format!("{op} ${}, {dst}", v & 63)),
            }
            g.cache_put(res_slot, dst, true);
            g.expr(cont, p);
        };
        // 1. Bit clear: `not# mask` (or `xor# mask -1`) followed by `and# w not_mask` -> `btrq`.
        let is_not = (name1 == "not#" && args1.len() == 1 && slot_matches(&args1[0], mask_slot))
            || (matches!(name1.as_str(), "xor#" | "xorI#")
                && other_operand(args1, mask_slot).and_then(|a| const_val(a, &consts)) == Some(-1));
        if is_not {
            let (not_slot, after_not) = skip_id_casts(*b1, next1, &mut dead, &mut consts);
            dead.push(not_slot);
            if let SExpr::Case(scrut2, b_res, alts2) = after_not {
                if let (SExpr::Prim(name2, args2), [SAlt::Default(cont)]) = (scrut2.as_ref(), &alts2[..]) {
                    if *b_res & RAW != 0 && matches!(name2.as_str(), "and#" | "andI#") {
                        if let Some(word_atom) = other_operand(args2, not_slot) {
                            if not_in_dead(word_atom, &dead)
                                && dead
                                    .iter()
                                    .all(|&t| raw_idx(t) == raw_idx(*b_res) || !self.raw_live(t, cont, p))
                            {
                                emit_bit_mod(self, "btrq", word_atom, *b_res, cont);
                                return true;
                            }
                        }
                    }
                }
            }
            return false;
        }
        // 2. Bit set: `or# w mask` -> `btsq`.
        if matches!(name1.as_str(), "or#" | "orI#") {
            if let Some(word_atom) = other_operand(args1, mask_slot) {
                if not_in_dead(word_atom, &dead)
                    && dead
                        .iter()
                        .all(|&t| raw_idx(t) == raw_idx(*b1) || !self.raw_live(t, next1, p))
                {
                    emit_bit_mod(self, "btsq", word_atom, *b1, next1);
                    return true;
                }
            }
            return false;
        }
        // 3. Bit test + branch: `and# w mask` followed by comparison against 0 -> `btq` + `jc`/`jnc`.
        if matches!(name1.as_str(), "and#" | "andI#") {
            if let Some(word_atom) = other_operand(args1, mask_slot) {
                if !not_in_dead(word_atom, &dead) {
                    return false;
                }
                let (and_slot, mut cmp_expr) = skip_id_casts(*b1, next1, &mut dead, &mut consts);
                dead.push(and_slot);
                let mut peeled_joins: Vec<(u32, &[u32], &SExpr)> = Vec::new();
                while let SExpr::Join(id, params, code, next) = cmp_expr {
                    peeled_joins.push((*id, params.as_slice(), code.as_ref()));
                    cmp_expr = next.as_ref();
                }
                let branch = match cmp_expr {
                    SExpr::Case(c_scrut, b_cmp, c_alts) => {
                        match (c_scrut.as_ref(), &c_alts[..]) {
                            (SExpr::Prim(cname, cargs), [SAlt::Default(cmp_body)])
                                if *b_cmp & RAW != 0
                                    && matches!(cname.as_str(), "eqWord#" | "neWord#" | "==#" | "/=#")
                                    && other_operand(cargs, and_slot)
                                        .and_then(|a| const_val(a, &consts))
                                        == Some(0) =>
                            {
                                let mut inner = cmp_body;
                                while let SExpr::Join(id, params, code, next) = inner {
                                    peeled_joins.push((*id, params.as_slice(), code.as_ref()));
                                    inner = next.as_ref();
                                }
                                if let SExpr::Case(in_scrut, _, in_alts) = inner {
                                    if matches!(in_scrut.as_ref(), SExpr::Atom(a) if slot_matches(a, *b_cmp))
                                    {
                                        let end = in_alts
                                            .iter()
                                            .position(|a| matches!(a, SAlt::Default(_)))
                                            .map_or(in_alts.len(), |i| i + 1);
                                        let two = match &in_alts[..end] {
                                            [SAlt::Lit(Lit::Int(1), t), SAlt::Default(f)]
                                            | [SAlt::Lit(Lit::Int(1), t), SAlt::Lit(Lit::Int(0), f), ..] => {
                                                Some((t, f))
                                            }
                                            [SAlt::Lit(Lit::Int(0), f), SAlt::Default(t)]
                                            | [SAlt::Lit(Lit::Int(0), f), SAlt::Lit(Lit::Int(1), t), ..] => {
                                                Some((t, f))
                                            }
                                            _ => None,
                                        };
                                        two.map(|(t, f)| {
                                            let is_eq = matches!(cname.as_str(), "eqWord#" | "==#");
                                            let (nz, z) = if is_eq { (f, t) } else { (t, f) };
                                            (nz, z, inner, Some(*b_cmp))
                                        })
                                    } else {
                                        None
                                    }
                                } else {
                                    None
                                }
                            }
                            (SExpr::Atom(a), _) if slot_matches(a, and_slot) => {
                                let end = c_alts
                                    .iter()
                                    .position(|a| matches!(a, SAlt::Default(_)))
                                    .map_or(c_alts.len(), |i| i + 1);
                                match &c_alts[..end] {
                                    [SAlt::Lit(Lit::Int(0), z), SAlt::Default(nz)] => {
                                        Some((nz, z, cmp_expr, None))
                                    }
                                    _ => None,
                                }
                            }
                            _ => None,
                        }
                    }
                    _ => None,
                };
                if let Some((nz_body, z_body, dispatch_expr, extra_dead)) = branch {
                    if let Some(eb) = extra_dead {
                        dead.push(eb);
                    }
                    let all_dead = dead.iter().all(|&t| {
                        !self.raw_live(t, nz_body, p)
                            && !self.raw_live(t, z_body, p)
                            && peeled_joins.iter().all(|(_, _, code)| !self.raw_live(t, code, p))
                    });
                    if !all_dead {
                        return false;
                    }
                    let bit_src = self.raw_src(bit_atom, p, &[]);
                    let avoid_bit: &[&str] = match bit_src {
                        Src::Reg(r) => &[r],
                        Src::Imm(_) => &[],
                    };
                    let Src::Reg(word_reg) = self.raw_src(word_atom, p, avoid_bit) else {
                        return false;
                    };
                    match bit_src {
                        Src::Reg(br) => self.emit(&format!("btq {br}, {word_reg}")),
                        Src::Imm(v) => self.emit(&format!("btq ${}, {word_reg}", v & 63)),
                    }
                    let mut join_defs: Vec<(u32, String, &[u32], &SExpr)> = Vec::new();
                    for (idx, &(id, params, code)) in peeled_joins.iter().enumerate() {
                        let mut jcount = count_jumps(dispatch_expr, id);
                        for &(_, _, later) in &peeled_joins[idx + 1..] {
                            jcount += count_jumps(later, id);
                        }
                        if let Some(l) = self.register_join(id, params, code, jcount) {
                            join_defs.push((id, l, params, code));
                        }
                    }
                    let cold_hot = if self.is_cold_error(nz_body) && !self.is_cold_error(z_body) {
                        Some(("c", nz_body, z_body))
                    } else if self.is_cold_error(z_body) && !self.is_cold_error(nz_body) {
                        Some(("nc", z_body, nz_body))
                    } else {
                        None
                    };
                    let snapshot = self.cache.clone();
                    let safe_snap = self.safe_slots;
                    let kind_snap = self.known_kind.clone();
                    let min_snap = self.known_min.clone();
                    if let Some((cold_cc, cold_body, hot_body)) = cold_hot {
                        let cold_lbl = self.label("cold");
                        self.emit(&format!("j{cold_cc} {cold_lbl}"));
                        self.expr(hot_body, p);
                        self.emit_cold(|g| {
                            g.put_label(&cold_lbl);
                            g.cache = snapshot.clone();
                            g.safe_slots = safe_snap;
                            g.known_kind = kind_snap;
                            g.known_min = min_snap;
                            g.expr(cold_body, p);
                        });
                    } else {
                        let nz_lbl = self.label("alt");
                        self.emit(&format!("jc {nz_lbl}"));
                        self.expr(z_body, p);
                        self.put_label(&nz_lbl);
                        self.cache = snapshot.clone();
                        self.safe_slots = safe_snap;
                        self.known_kind = kind_snap;
                        self.known_min = min_snap;
                        self.expr(nz_body, p);
                    }
                    for (id, l, params, code) in join_defs.into_iter().rev() {
                        self.put_label(&l);
                        self.cache.clear();
                        self.safe_slots = self.join_safe_slots(safe_snap, &snapshot, id, params);
                        self.known_kind.clear();
                        self.known_min.clear();
                        if !self.loop_known_kinds.is_empty() {
                            let mut c_uses = crate::fx::FxHashSet::default();
                            self.slot_uses(code, &mut c_uses);
                            for &(s, k) in &self.loop_known_kinds {
                                if c_uses.contains(&s) || c_uses.contains(&ALL_LIVE) {
                                    self.known_kind.insert(s, KnownVal::Kind(k));
                                }
                            }
                        }
                        self.expr(code, p);
                    }
                    return true;
                }
            }
        }
        false
    }

    /// Evaluates a signed 64-bit integer comparison statically if `known_min` proves its outcome.
    fn eval_int_cmp_min(&self, name: &str, args: &[Atom]) -> Option<bool> {
        if args.len() != 2 {
            return None;
        }
        if let (Atom::Slot(s), Atom::Lit(SLit::Int(c))) = (&args[0], &args[1]) {
            if *s & RAW != 0 {
                if let Some(lo) = self.get_known_min(&Atom::Slot(*s)) {
                    return match name {
                        "<#" if lo >= *c => Some(false),
                        "<=#" if lo > *c => Some(false),
                        ">=#" if lo >= *c => Some(true),
                        ">#" if lo > *c => Some(true),
                        "==#" if lo > *c => Some(false),
                        "/=#" if lo > *c => Some(true),
                        _ => None,
                    };
                }
            }
        }
        if let (Atom::Lit(SLit::Int(c)), Atom::Slot(s)) = (&args[0], &args[1]) {
            if *s & RAW != 0 {
                if let Some(lo) = self.get_known_min(&Atom::Slot(*s)) {
                    return match name {
                        ">#" if lo >= *c => Some(false),
                        ">=#" if lo > *c => Some(false),
                        "<=#" if lo >= *c => Some(true),
                        "<#" if lo > *c => Some(true),
                        "==#" if lo > *c => Some(false),
                        "/=#" if lo > *c => Some(true),
                        _ => None,
                    };
                }
            }
        }
        None
    }

    /// Lower bound implied on a raw integer slot when signed int comparison `name(args)` has
    /// boolean result `truth`.
    fn int_cmp_arm_min(name: &str, args: &[Atom], truth: bool) -> Option<(u32, i64)> {
        if args.len() != 2 {
            return None;
        }
        if let (Atom::Slot(s), Atom::Lit(SLit::Int(c))) = (&args[0], &args[1]) {
            if *s & RAW != 0 {
                return match (name, truth) {
                    ("<#", false) | (">=#", true) | ("==#", true) => Some((*s, *c)),
                    ("<=#", false) | (">#", true) => c.checked_add(1).map(|v| (*s, v)),
                    _ => None,
                };
            }
        }
        if let (Atom::Lit(SLit::Int(c)), Atom::Slot(s)) = (&args[0], &args[1]) {
            if *s & RAW != 0 {
                return match (name, truth) {
                    (">#", false) | ("<=#", true) | ("==#", true) => Some((*s, *c)),
                    (">=#", false) | ("<#", true) => c.checked_add(1).map(|v| (*s, v)),
                    _ => None,
                };
            }
        }
        None
    }

    /// Whether `e1` and `e2` are structurally identical when occurrences of `Atom::Slot(s1)` in
    /// `e1` correspond to `Atom::Slot(s2)` in `e2` (and neither swaps with the other if `s1 != s2`).
    fn expr_alpha_eq(e1: &SExpr, e2: &SExpr, s1: u32, s2: u32) -> bool {
        fn atom_eq(a1: &Atom, a2: &Atom, s1: u32, s2: u32) -> bool {
            match (a1, a2) {
                (Atom::Slot(k1), Atom::Slot(k2)) => {
                    if *k1 == s1 {
                        *k2 == s2
                    } else if *k2 == s2 && s1 != s2 {
                        false
                    } else {
                        k1 == k2
                    }
                }
                _ => a1 == a2,
            }
        }
        fn atoms_eq(v1: &[Atom], v2: &[Atom], s1: u32, s2: u32) -> bool {
            v1.len() == v2.len() && v1.iter().zip(v2).all(|(a, b)| atom_eq(a, b, s1, s2))
        }
        fn bind_eq(b1: &SBind, b2: &SBind, s1: u32, s2: u32) -> bool {
            match (b1, b2) {
                (SBind::Con(n1, a1), SBind::Con(n2, a2)) => n1 == n2 && atoms_eq(a1, a2, s1, s2),
                (SBind::BoxRaw(r1), SBind::BoxRaw(r2)) => {
                    atom_eq(&Atom::Slot(*r1), &Atom::Slot(*r2), s1, s2)
                }
                _ => false,
            }
        }
        match (e1, e2) {
            (SExpr::Atom(a1), SExpr::Atom(a2)) => atom_eq(a1, a2, s1, s2),
            (SExpr::App(f1, a1), SExpr::App(f2, a2)) => {
                atom_eq(f1, f2, s1, s2) && atoms_eq(a1, a2, s1, s2)
            }
            (SExpr::CallWorker(g1, a1), SExpr::CallWorker(g2, a2)) => {
                g1 == g2 && atoms_eq(a1, a2, s1, s2)
            }
            (SExpr::Con(n1, a1), SExpr::Con(n2, a2)) => n1 == n2 && atoms_eq(a1, a2, s1, s2),
            (SExpr::Prim(n1, a1), SExpr::Prim(n2, a2)) => n1 == n2 && atoms_eq(a1, a2, s1, s2),
            (SExpr::Jump(j1, a1), SExpr::Jump(j2, a2)) => j1 == j2 && atoms_eq(a1, a2, s1, s2),
            (SExpr::Fail(m1), SExpr::Fail(m2)) => m1 == m2,
            (SExpr::Let(bs1, body1), SExpr::Let(bs2, body2)) => {
                bs1.len() == bs2.len()
                    && bs1
                        .iter()
                        .zip(bs2)
                        .all(|((k1, b1), (k2, b2))| k1 == k2 && bind_eq(b1, b2, s1, s2))
                    && Self::expr_alpha_eq(body1, body2, s1, s2)
            }
            (SExpr::Case(sc1, b1, alts1), SExpr::Case(sc2, b2, alts2)) => {
                b1 == b2
                    && alts1.len() == alts2.len()
                    && Self::expr_alpha_eq(sc1, sc2, s1, s2)
                    && *b1 != s1
                    && *b1 != s2
                    && alts1.iter().zip(alts2).all(|(a1, a2)| match (a1, a2) {
                        (SAlt::Con(n1, sl1, bd1), SAlt::Con(n2, sl2, bd2)) => {
                            n1 == n2
                                && sl1 == sl2
                                && !sl1.contains(&s1)
                                && !sl1.contains(&s2)
                                && Self::expr_alpha_eq(bd1, bd2, s1, s2)
                        }
                        (SAlt::Lit(l1, bd1), SAlt::Lit(l2, bd2)) => {
                            l1 == l2 && Self::expr_alpha_eq(bd1, bd2, s1, s2)
                        }
                        (SAlt::Default(bd1), SAlt::Default(bd2)) => {
                            Self::expr_alpha_eq(bd1, bd2, s1, s2)
                        }
                        _ => false,
                    })
            }
            (SExpr::Join(id1, p1, c1, bd1), SExpr::Join(id2, p2, c2, bd2)) => {
                id1 == id2
                    && p1 == p2
                    && !p1.contains(&s1)
                    && !p1.contains(&s2)
                    && Self::expr_alpha_eq(c1, c2, s1, s2)
                    && Self::expr_alpha_eq(bd1, bd2, s1, s2)
            }
            _ => false,
        }
    }

    /// A comparison whose result only a case on it then uses (`case a <# b of 1# -> x; _ -> y`),
    /// optionally wrapped in `SExpr::Join` bindings: a compare and conditional jumps, without the
    /// 0 or 1. Answers whether it applied.
    fn compare_and_branch(&mut self, name: &str, args: &[Atom], b: u32, body: &SExpr, p: Pos) -> bool {
        enum CmpKind {
            Int(&'static str, bool),
            Double(DCmp),
            PtrEq,
        }
        let cmp_kind = match int_op(name) {
            Some(K::Cmp(set)) => CmpKind::Int(set, false),
            Some(K::CharCmp(set)) => CmpKind::Int(set, true),
            _ => match double_op(name) {
                Some(D::Cmp(dc)) => CmpKind::Double(dc),
                _ if is_ptr_eq_op(name, args) => CmpKind::PtrEq,
                _ => return false,
            },
        };
        let is_int_cmp = matches!(cmp_kind, CmpKind::Int(..));
        let is_signed_int_cmp = matches!(cmp_kind, CmpKind::Int(_, false));
        let emit_cmp = |g: &mut Self| -> (&'static str, bool) {
            match cmp_kind {
                CmpKind::PtrEq => {
                    g.emit_ptr_eq_cmp(&args[0], &args[1], p);
                    ("e", false)
                }
                CmpKind::Double(dc) => {
                    let (rhs, wrote_xmm0) = g.load_raw_double_operands(args, p, false, true);
                    if wrote_xmm0 {
                        g.xmm_shadow.retain(|&(_, r)| r != "%xmm0");
                    }
                    (g.emit_dcmp_flags_rhs(dc, rhs), false)
                }
                CmpKind::Int(set, is_char) => {
                    let s0 = g.raw_src(&args[0], p, &[]);
                    let avoid: Vec<&str> = match s0 { Src::Reg(r) => vec![r], Src::Imm(_) => vec![] };
                    let s1 = g.raw_src(&args[1], p, &avoid);
                    let (s0, s1, cc, flipped) = match (s0, s1) {
                        (Src::Imm(v), Src::Reg(r)) => (Src::Reg(r), Src::Imm(v), Self::flip_cc(&set[3..]), true),
                        _ => (s0, s1, &set[3..], false),
                    };
                    let lhs = match s0 {
                        Src::Reg(r) => r.to_string(),
                        Src::Imm(_) => {
                            g.mov_src(s0, "%rcx");
                            "%rcx".to_string()
                        }
                    };
                    if is_char {
                        let t = match s1 {
                            Src::Reg(r) => low32(r).to_string(),
                            Src::Imm(v) => format!("${}", v as u32 as i32),
                        };
                        let l = if lhs == "%rcx" { "%ecx" } else { low32(&lhs) };
                        g.emit(&format!("cmpl {t}, {l}"));
                    } else if matches!(s1, Src::Imm(0)) {
                        g.emit(&format!("testq {lhs}, {lhs}"));
                    } else {
                        let t = g.src_text(s1, "%rdx");
                        g.emit(&format!("cmpq {t}, {lhs}"));
                    }
                    (cc, flipped)
                }
            }
        };
        // Direct fusion for `case (a cmp b) as r of _ -> tagToEnum# r`: emit `cmp` + `cmov` into
        // True/False without materializing 0/1 or spilling to the frame.
        if let SExpr::Prim(tn, targs) = body {
            if tn == "tagToEnum#"
                && targs.len() == 1
                && matches!(&targs[0], Atom::Slot(s) if *s == b)
                && !(p.mode == Mode::Scrut
                    && self.live.last().is_none_or(|l| l.contains(&b) || l.contains(&ALL_LIVE)))
            {
                if p.mode == Mode::Scrut && !self.cache.is_empty() {
                    self.flush_live_raws(p);
                }
                let (cc, _) = emit_cmp(self);
                let t_id = self.con_id("GHC.Types.True");
                let f_id = self.con_id("GHC.Types.False");
                let (t_lbl, f_lbl) = (self.nullary_con(t_id), self.nullary_con(f_id));
                self.emit(&format!("leaq {f_lbl}(%rip), %r14"));
                self.emit(&format!("leaq {t_lbl}(%rip), %rax"));
                self.emit(&format!("cmov{cc}q %rax, %r14"));
                self.ret(p);
                return true;
            }
        }
        let mut peeled_joins: Vec<(u32, &[u32], &SExpr)> = Vec::new();
        let mut cur = body;
        while let SExpr::Join(id, params, code, next) = cur {
            peeled_joins.push((*id, params.as_slice(), code.as_ref()));
            cur = next.as_ref();
        }
        let SExpr::Case(scrut, _, alts) = cur else { return false };
        if !matches!(scrut.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == b) {
            return false;
        }
        let end = alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(alts.len(), |i| i + 1);
        let alts = &alts[..end];
        let expr_uses_b = |e: &SExpr| {
            self.raw_uses
                .get(&(e as *const SExpr))
                .is_none_or(|u| u.binary_search(&b).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
        };
        let uses_b = peeled_joins.iter().any(|(_, _, code)| expr_uses_b(code))
            || alts.iter().any(|a| match a {
                SAlt::Lit(_, e) | SAlt::Default(e) | SAlt::Con(_, _, e) => expr_uses_b(e),
            });
        if uses_b || p.mode == Mode::Scrut && self.live.last().is_none_or(|l| l.contains(&b) || l.contains(&ALL_LIVE)) {
            return false;
        }
        if alts.iter().any(|a| matches!(a, SAlt::Lit(l, _) if !matches!(l, Lit::Int(_)))) || alts.iter().any(|a| matches!(a, SAlt::Con(..))) {
            return false;
        }
        let two_way = match alts {
            [SAlt::Lit(Lit::Int(0), f_body), SAlt::Default(t_body)]
            | [SAlt::Lit(Lit::Int(0), f_body), SAlt::Lit(Lit::Int(1), t_body), ..] => Some((t_body, f_body)),
            [SAlt::Lit(Lit::Int(1), t_body), SAlt::Default(f_body)]
            | [SAlt::Lit(Lit::Int(1), t_body), SAlt::Lit(Lit::Int(0), f_body), ..] => Some((t_body, f_body)),
            _ => None,
        };
        // Statically fold signed int comparisons proven by `known_min` (e.g. `idx <# 0#` after
        // `j >= 2` and `idx = j - 2`).
        if is_signed_int_cmp {
            if let (Some(outcome), Some((t_body, f_body))) = (self.eval_int_cmp_min(name, args), two_way) {
                let chosen = if outcome { t_body } else { f_body };
                let join_cache = self.cache.clone();
                let safe_snap = self.safe_slots;
                let mut join_defs: Vec<(u32, String, &[u32], &SExpr)> = Vec::new();
                for (idx, &(id, params, code)) in peeled_joins.iter().enumerate() {
                    let mut jcount = count_jumps(chosen, id);
                    for &(_, _, later) in &peeled_joins[idx + 1..] {
                        jcount += count_jumps(later, id);
                    }
                    if jcount > 0 {
                        if let Some(l) = self.register_join(id, params, code, jcount) {
                            join_defs.push((id, l, params, code));
                        }
                    }
                }
                self.expr(chosen, p);
                for (id, l, params, code) in join_defs.into_iter().rev() {
                    self.put_label(&l);
                    self.cache.clear();
                    self.safe_slots = self.join_safe_slots(safe_snap, &join_cache, id, params);
                    self.known_kind.clear();
                    self.known_min.clear();
                    if !self.loop_known_kinds.is_empty() {
                        let mut c_uses = crate::fx::FxHashSet::default();
                        self.slot_uses(code, &mut c_uses);
                        for &(s, k) in &self.loop_known_kinds {
                            if c_uses.contains(&s) || c_uses.contains(&ALL_LIVE) {
                                self.known_kind.insert(s, KnownVal::Kind(k));
                            }
                        }
                    }
                    self.expr(code, p);
                }
                return true;
            }
        }
        // Branchless `abs(x)`: `case x <# 0# of 1# -> case negateInt# x of nd -> k(nd); _ -> k(x)`
        // emits 3 branchless instructions (`movq`/`negq`/`cmovnsq` or `cmovsq`), bit-exact for all
        // `i64` including `0` and `i64::MIN`.
        if is_signed_int_cmp {
            if let Some((t_body, f_body)) = two_way {
                let abs_match = match (name, &args[0], &args[1]) {
                    ("<#" | "<=#", Atom::Slot(x), Atom::Lit(SLit::Int(0))) if *x & RAW != 0 => {
                        Some((*x, t_body, f_body))
                    }
                    (">#" | ">=#", Atom::Lit(SLit::Int(0)), Atom::Slot(x)) if *x & RAW != 0 => {
                        Some((*x, t_body, f_body))
                    }
                    (">=#" | ">#", Atom::Slot(x), Atom::Lit(SLit::Int(0))) if *x & RAW != 0 => {
                        Some((*x, f_body, t_body))
                    }
                    ("<=#" | "<#", Atom::Lit(SLit::Int(0)), Atom::Slot(x)) if *x & RAW != 0 => {
                        Some((*x, f_body, t_body))
                    }
                    _ => None,
                };
                if let Some((x_slot, neg_body, pos_body)) = abs_match {
                    if let SExpr::Case(n_scrut, nd, n_alts) = neg_body {
                        if *nd & RAW != 0 {
                            if let (SExpr::Prim(nop, nargs), [SAlt::Default(neg_cont)]) =
                                (n_scrut.as_ref(), &n_alts[..])
                            {
                                let is_neg = (nop == "negateInt#"
                                    && nargs.len() == 1
                                    && matches!(&nargs[0], Atom::Slot(s) if *s == x_slot))
                                    || (nop == "-#"
                                        && nargs.len() == 2
                                        && matches!(&nargs[0], Atom::Lit(SLit::Int(0)))
                                        && matches!(&nargs[1], Atom::Slot(s) if *s == x_slot));
                                if is_neg && Self::expr_alpha_eq(neg_cont, pos_body, *nd, x_slot) {
                                    let Src::Reg(rx) = self.raw_src(&Atom::Slot(x_slot), p, &[]) else {
                                        unreachable!()
                                    };
                                    let reuse = raw_idx(*nd) == raw_idx(x_slot)
                                        || (!self.raw_live(x_slot, neg_cont, p)
                                            && peeled_joins
                                                .iter()
                                                .all(|(_, _, code)| !self.raw_live(x_slot, code, p)));
                                    let dst = if reuse {
                                        self.emit(&format!("movq {rx}, %rcx"));
                                        self.emit("negq %rcx");
                                        self.emit(&format!("cmovnsq %rcx, {rx}"));
                                        rx
                                    } else {
                                        let d = self.fresh_reg(p, &[rx]);
                                        self.emit(&format!("movq {rx}, {d}"));
                                        self.emit(&format!("negq {d}"));
                                        self.emit(&format!("cmovsq {rx}, {d}"));
                                        d
                                    };
                                    self.cache_put(*nd, dst, true);
                                    // Note: abs(i64::MIN) == i64::MIN, so do not claim known_min >= 0.
                                    self.set_known_min(*nd, None);
                                    let join_cache = self.cache.clone();
                                    let safe_snap = self.safe_slots;
                                    let mut join_defs: Vec<(u32, String, &[u32], &SExpr)> = Vec::new();
                                    for (idx, &(id, params, code)) in peeled_joins.iter().enumerate() {
                                        let mut jcount = count_jumps(neg_cont, id);
                                        for &(_, _, later) in &peeled_joins[idx + 1..] {
                                            jcount += count_jumps(later, id);
                                        }
                                        if jcount > 0 {
                                            if let Some(l) = self.register_join(id, params, code, jcount) {
                                                join_defs.push((id, l, params, code));
                                            }
                                        }
                                    }
                                    self.expr(neg_cont, p);
                                    for (id, l, params, code) in join_defs.into_iter().rev() {
                                        self.put_label(&l);
                                        self.cache.clear();
                                        self.safe_slots =
                                            self.join_safe_slots(safe_snap, &join_cache, id, params);
                                        self.known_kind.clear();
                                        self.known_min.clear();
                                        if !self.loop_known_kinds.is_empty() {
                                            let mut c_uses = crate::fx::FxHashSet::default();
                                            self.slot_uses(code, &mut c_uses);
                                            for &(s, k) in &self.loop_known_kinds {
                                                if c_uses.contains(&s) || c_uses.contains(&ALL_LIVE) {
                                                    self.known_kind.insert(s, KnownVal::Kind(k));
                                                }
                                            }
                                        }
                                        self.expr(code, p);
                                    }
                                    return true;
                                }
                            }
                        }
                    }
                }
            }
        }
        let (cc, flipped) = emit_cmp(self);
        let negated = Self::negate_cc(cc);
        let join_cache = self.cache.clone();
        let mut join_defs: Vec<(u32, String, &[u32], &SExpr)> = Vec::new();
        for (idx, &(id, params, code)) in peeled_joins.iter().enumerate() {
            let mut jcount = count_jumps(cur, id);
            for &(_, _, later) in &peeled_joins[idx + 1..] {
                jcount += count_jumps(later, id);
            }
            if let Some(l) = self.register_join(id, params, code, jcount) {
                join_defs.push((id, l, params, code));
            }
        }
        let emit_joins = |g: &mut Self, safe_snap: SafeSlots| {
            for (id, l, params, code) in join_defs.into_iter().rev() {
                g.put_label(&l);
                g.cache.clear();
                g.safe_slots = g.join_safe_slots(safe_snap, &join_cache, id, params);
                g.known_kind.clear();
                g.known_min.clear();
                if !g.loop_known_kinds.is_empty() {
                    let mut c_uses = crate::fx::FxHashSet::default();
                    g.slot_uses(code, &mut c_uses);
                    for &(s, k) in &g.loop_known_kinds {
                        if c_uses.contains(&s) || c_uses.contains(&ALL_LIVE) {
                            g.known_kind.insert(s, KnownVal::Kind(k));
                        }
                    }
                }
                g.expr(code, p);
            }
        };
        let true_min = if is_signed_int_cmp { Self::int_cmp_arm_min(name, args, true) } else { None };
        let false_min = if is_signed_int_cmp { Self::int_cmp_arm_min(name, args, false) } else { None };
        // 3-way compare fusion: if the false (or true) branch immediately compares the same pair,
        // dispatch all three branches from this single `cmpq`/`cmpl`.
        if is_int_cmp {
            let is_char = matches!(cmp_kind, CmpKind::Int(_, true));
            let adjust = |c: &'static str| if flipped { Self::flip_cc(c) } else { c };
            if let Some((t1, f1)) = two_way {
                let fused = self
                    .nested_same_cmp(f1, args, is_char, p)
                    .map(|(cc2, t2, f2)| (cc, t1, adjust(cc2), t2, f2))
                    .or_else(|| {
                        self.nested_same_cmp(t1, args, is_char, p)
                            .map(|(cc2, t2, f2)| (negated, f1, adjust(cc2), t2, f2))
                    });
                if let Some((j1, b1, j2, b2, b3)) = fused {
                    let l1 = self.label("alt");
                    let l2 = self.label("alt");
                    self.emit(&format!("j{j1} {l1}"));
                    self.emit(&format!("j{j2} {l2}"));
                    let snapshot = self.cache.clone();
                    let safe_snap = self.safe_slots;
                    let kind_snap = self.known_kind.clone();
                    let min_snap = self.known_min.clone();
                    self.expr(b3, p);
                    self.put_label(&l1);
                    self.cache = snapshot.clone();
                    self.safe_slots = safe_snap;
                    self.known_kind = kind_snap.clone();
                    self.known_min = min_snap.clone();
                    self.expr(b1, p);
                    self.put_label(&l2);
                    self.cache = snapshot;
                    self.safe_slots = safe_snap;
                    self.known_kind = kind_snap;
                    self.known_min = min_snap;
                    self.expr(b2, p);
                    emit_joins(self, safe_snap);
                    return true;
                }
            }
        }
        if let Some((t_body, f_body)) = two_way {
            let cold_hot = if self.is_cold_error(t_body) && !self.is_cold_error(f_body) {
                Some((cc, t_body, f_body, true_min, false_min))
            } else if self.is_cold_error(f_body) && !self.is_cold_error(t_body) {
                Some((negated, f_body, t_body, false_min, true_min))
            } else {
                None
            };
            if let Some((cold_cc, cold_body, hot_body, cold_min, hot_min)) = cold_hot {
                let cold_lbl = self.label("cold");
                self.emit(&format!("j{cold_cc} {cold_lbl}"));
                let snapshot = self.cache.clone();
                let safe_snap = self.safe_slots;
                let kind_snap = self.known_kind.clone();
                let min_snap = self.known_min.clone();
                if let Some((s, v)) = hot_min {
                    self.tighten_known_min(s, v);
                }
                self.expr(hot_body, p);
                self.emit_cold(|g| {
                    g.put_label(&cold_lbl);
                    g.cache = snapshot;
                    g.safe_slots = safe_snap;
                    g.known_kind = kind_snap;
                    g.known_min = min_snap;
                    if let Some((s, v)) = cold_min {
                        g.tighten_known_min(s, v);
                    }
                    g.expr(cold_body, p);
                });
                emit_joins(self, safe_snap);
                return true;
            }
        }
        let labels: Vec<String> = alts.iter().map(|_| self.label("alt")).collect();
        let mut saw_zero = false;
        let mut saw_one = false;
        for (a, l) in alts.iter().zip(&labels) {
            match a {
                SAlt::Lit(Lit::Int(1), _) => {
                    saw_one = true;
                    self.emit(&format!("j{cc} {l}"));
                }
                SAlt::Lit(Lit::Int(0), _) => {
                    saw_zero = true;
                    self.emit(&format!("j{negated} {l}"));
                }
                _ => {}
            }
        }
        let snapshot = self.cache.clone();
        let safe_snap = self.safe_slots;
        let kind_snap = self.known_kind.clone();
        let min_snap = self.known_min.clone();
        match alts.last() {
            Some(SAlt::Default(body)) => {
                if saw_one && !saw_zero {
                    if let Some((s, v)) = false_min {
                        self.tighten_known_min(s, v);
                    }
                } else if saw_zero && !saw_one {
                    if let Some((s, v)) = true_min {
                        self.tighten_known_min(s, v);
                    }
                }
                self.expr(body, p);
            }
            _ => self.fail("Non-exhaustive patterns in case", p),
        }
        for (a, l) in alts.iter().zip(&labels) {
            if let SAlt::Lit(Lit::Int(v @ (0 | 1)), body) = a {
                self.put_label(l);
                self.cache = snapshot.clone();
                self.safe_slots = safe_snap;
                self.known_kind = kind_snap.clone();
                self.known_min = min_snap.clone();
                if let Some((s, mv)) = if *v == 1 { true_min } else { false_min } {
                    self.tighten_known_min(s, mv);
                }
                self.expr(body, p);
            }
        }
        emit_joins(self, safe_snap);
        true
    }

    /// A comparison with at least one boxed operand whose raw result is immediately branched on
    /// (`case a <# b as r of _ -> case r of 0# -> f; _ -> t`), optionally wrapped in `SExpr::Join`
    /// bindings: checks the boxed operand tags inline, compares payloads and branches directly
    /// without materializing 0/1 or spilling to the frame, with an out-of-line slow path for
    /// thunks/indirections.
    fn boxed_compare_and_branch(
        &mut self,
        name: &str,
        args: &[Atom],
        bslot: u32,
        alts: &[SAlt],
        p: Pos,
    ) -> bool {
        let Some(k @ (K::Cmp(set) | K::CharCmp(set))) = int_op(name) else { return false };
        let is_char = matches!(k, K::CharCmp(_));
        let in_kind = if is_char { CHAR } else { INT };
        let lit_ok = |l: &SLit| matches!((l, in_kind), (SLit::Int(_), INT) | (SLit::Char(_), CHAR));
        if args.len() != 2 || args.iter().any(|a| self.atom_lit(a).is_some_and(|l| !lit_ok(l))) {
            return false;
        }
        let [SAlt::Default(outer_body)] = alts else { return false };
        let mut peeled_joins: Vec<(u32, &[u32], &SExpr)> = Vec::new();
        let mut cur = outer_body;
        while let SExpr::Join(id, params, code, next) = cur {
            peeled_joins.push((*id, params.as_slice(), code.as_ref()));
            cur = next.as_ref();
        }
        let SExpr::Case(inner_scrut, _, inner_alts) = cur else { return false };
        if !matches!(inner_scrut.as_ref(), SExpr::Atom(Atom::Slot(s)) if *s == bslot) {
            return false;
        }
        let end = inner_alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(inner_alts.len(), |i| i + 1);
        let inner_alts = &inner_alts[..end];
        let expr_uses_b = |e: &SExpr| {
            self.raw_uses
                .get(&(e as *const SExpr))
                .is_none_or(|u| u.binary_search(&bslot).is_ok() || u.binary_search(&ALL_LIVE).is_ok())
        };
        let uses_b = peeled_joins.iter().any(|(_, _, code)| expr_uses_b(code))
            || inner_alts.iter().any(|a| match a {
                SAlt::Lit(_, e) | SAlt::Default(e) | SAlt::Con(_, _, e) => expr_uses_b(e),
            });
        if uses_b || (p.mode == Mode::Scrut && self.live.last().is_none_or(|l| l.contains(&bslot) || l.contains(&ALL_LIVE))) {
            return false;
        }
        if inner_alts.iter().any(|a| match a {
            SAlt::Lit(Lit::Int(0 | 1), _) | SAlt::Default(_) => false,
            _ => true,
        }) {
            return false;
        }
        let slow = self.label("slow");
        let mut emitted_slow = false;
        let mut newly_checked: Vec<u32> = Vec::new();
        let mut post_kind = self.known_kind.clone();
        let saved_cache = self.cache.clone();
        let saved_safe = self.safe_slots;
        let saved_kind = self.known_kind.clone();
        // Check tag and compare directly against cached raw registers, immediates, or boxed payloads.
        let lhs_reg: String = match &args[0] {
            Atom::Slot(k) if k & RAW != 0 => match self.cached(*k) {
                Some(r) => r.to_string(),
                None => {
                    self.operand(&args[0], p, "%rcx");
                    "%rcx".to_string()
                }
            },
            a if self.atom_lit(a).is_some() => {
                self.operand(a, p, "%rcx");
                "%rcx".to_string()
            }
            a => {
                let cached_ptr = match a {
                    Atom::Slot(s) if !post_kind.get(s).is_some_and(KnownVal::is_deferred) => self.cached(*s),
                    _ => None,
                };
                let already_known = matches!(a, Atom::Slot(s) if post_kind.get(s) == Some(&KnownVal::Kind(in_kind)));
                if already_known {
                    if let Some(r) = cached_ptr {
                        let _ = writeln!(self.out, "    movq 7({r}), %rcx");
                    } else {
                        self.operand(a, p, "%rcx");
                    }
                } else {
                    let store_slot = match a {
                        Atom::Slot(s)
                            if *s != 0 && !post_kind.get(s).is_some_and(KnownVal::is_deferred) =>
                        {
                            if !newly_checked.contains(s) {
                                newly_checked.push(*s);
                            }
                            post_kind.insert(*s, KnownVal::Kind(in_kind));
                            Some(*s)
                        }
                        _ => None,
                    };
                    let eval_lbl = self.label("opev");
                    let got_lbl = self.label("opgot");
                    let ptr_reg = if let Some(r) = cached_ptr {
                        r
                    } else {
                        self.load(a, p, "%rcx");
                        "%rcx"
                    };
                    self.emit_whnf_tag_check(ptr_reg, &eval_lbl);
                    self.put_label(&got_lbl);
                    let _ = writeln!(self.out, "    movq 7({ptr_reg}), %rcx");
                    self.emit_cold_eval_operand(
                        &eval_lbl,
                        &got_lbl,
                        &slow,
                        ptr_reg,
                        in_kind,
                        store_slot,
                        false,
                        &saved_cache,
                        saved_safe,
                        p,
                    );
                    emitted_slow = true;
                }
                "%rcx".to_string()
            }
        };
        let rhs_op: String = match &args[1] {
            Atom::Slot(k) if k & RAW != 0 => match self.cached(*k) {
                Some(r) => {
                    if is_char {
                        low32(r).to_string()
                    } else {
                        r.to_string()
                    }
                }
                None => {
                    self.operand(&args[1], p, "%rdx");
                    if is_char { "%edx".to_string() } else { "%rdx".to_string() }
                }
            },
            a if self.atom_lit(a).is_some() => match self.atom_lit(a) {
                Some(SLit::Int(v)) if !is_char && i32::try_from(*v).is_ok() => format!("${v}"),
                Some(SLit::Char(ch)) if is_char => {
                    format!("${}", crate::syntax::lexer::char_code(*ch) as u32 as i32)
                }
                _ => {
                    self.operand(a, p, "%rdx");
                    if is_char { "%edx".to_string() } else { "%rdx".to_string() }
                }
            },
            a => {
                let cached_ptr = match a {
                    Atom::Slot(s) if !post_kind.get(s).is_some_and(KnownVal::is_deferred) => self.cached(*s),
                    _ => None,
                };
                let already_known = matches!(a, Atom::Slot(s) if post_kind.get(s) == Some(&KnownVal::Kind(in_kind)));
                let ptr_reg = if let Some(r) = cached_ptr {
                    r
                } else {
                    self.load(a, p, "%rdx");
                    "%rdx"
                };
                if !already_known {
                    let store_slot = match a {
                        Atom::Slot(s)
                            if *s != 0 && !post_kind.get(s).is_some_and(KnownVal::is_deferred) =>
                        {
                            if !newly_checked.contains(s) {
                                newly_checked.push(*s);
                            }
                            post_kind.insert(*s, KnownVal::Kind(in_kind));
                            Some(*s)
                        }
                        _ => None,
                    };
                    let eval_lbl = self.label("opev");
                    let got_lbl = self.label("opgot");
                    self.emit_whnf_tag_check(ptr_reg, &eval_lbl);
                    self.put_label(&got_lbl);
                    self.emit_cold_eval_operand(
                        &eval_lbl,
                        &got_lbl,
                        &slow,
                        ptr_reg,
                        in_kind,
                        store_slot,
                        lhs_reg == "%rcx",
                        &saved_cache,
                        saved_safe,
                        p,
                    );
                    emitted_slow = true;
                }
                format!("7({ptr_reg})")
            }
        };
        if is_char {
            let l32 = if lhs_reg == "%rcx" { "%ecx" } else { low32(&lhs_reg) };
            self.emit(&format!("cmpl {rhs_op}, {l32}"));
        } else if rhs_op == "$0" {
            self.emit(&format!("testq {lhs_reg}, {lhs_reg}"));
        } else {
            self.emit(&format!("cmpq {rhs_op}, {lhs_reg}"));
        }
        let cc = &set[3..];
        let negated = Self::negate_cc(cc);
        let mut join_defs: Vec<(u32, String, &[u32], &SExpr)> = Vec::new();
        for (idx, &(id, params, code)) in peeled_joins.iter().enumerate() {
            let mut jcount = count_jumps(cur, id);
            for &(_, _, later) in &peeled_joins[idx + 1..] {
                jcount += count_jumps(later, id);
            }
            if let Some(l) = self.register_join(id, params, code, jcount) {
                join_defs.push((id, l, params, code));
            }
        }
        let emit_joins = |g: &mut Self| {
            for (id, l, params, code) in join_defs.into_iter().rev() {
                g.put_label(&l);
                g.cache.clear();
                g.safe_slots = g.join_safe_slots(saved_safe, &saved_cache, id, params);
                g.known_kind.clear();
                g.known_min.clear();
                g.expr(code, p);
            }
        };
        let saved_min = self.known_min.clone();

        // 3-way compare fusion: `if a < b then b1 else if a > b then b2 else b3` shares one cmpq.
        let two_way = match inner_alts {
            [SAlt::Lit(Lit::Int(0), f_body), SAlt::Default(t_body)]
            | [SAlt::Lit(Lit::Int(0), f_body), SAlt::Lit(Lit::Int(1), t_body), ..] => Some((t_body, f_body)),
            [SAlt::Lit(Lit::Int(1), t_body), SAlt::Default(f_body)]
            | [SAlt::Lit(Lit::Int(1), t_body), SAlt::Lit(Lit::Int(0), f_body), ..] => Some((t_body, f_body)),
            _ => None,
        };
        if let Some((t1, f1)) = two_way {
            let fused = self
                .nested_same_cmp(f1, args, is_char, p)
                .map(|(cc2, t2, f2)| (cc, 1i64, t1, cc2, t2, f2))
                .or_else(|| {
                    self.nested_same_cmp(t1, args, is_char, p)
                        .map(|(cc2, t2, f2)| (negated, 0i64, f1, cc2, t2, f2))
                });
            if let Some((j1, prim_v1, b1, j2, b2, b3)) = fused {
                let l1 = self.label("alt");
                let l2 = self.label("alt");
                let l3 = self.label("def");
                let _ = writeln!(self.out, "    j{j1} {l1}");
                let _ = writeln!(self.out, "    j{j2} {l2}");
                self.put_label(&l3);
                self.known_kind = post_kind.clone();
                self.known_min = saved_min.clone();
                self.expr(b3, p);
                self.put_label(&l1);
                self.cache = saved_cache.clone();
                self.safe_slots = saved_safe;
                self.known_kind = post_kind.clone();
                self.known_min = saved_min.clone();
                self.expr(b1, p);
                self.put_label(&l2);
                self.cache = saved_cache.clone();
                self.safe_slots = saved_safe;
                self.known_kind = post_kind.clone();
                self.known_min = saved_min;
                self.expr(b2, p);
                emit_joins(self);
                if emitted_slow {
                    let cont = self.label("k");
                    let live = self.case_live(alts, bslot, p);
                    self.emit_cold(|g| {
                        g.put_label(&slow);
                        g.safe_slots = saved_safe;
                        g.save_cache(&saved_cache, p);
                        g.cache.clear();
                        g.known_kind = saved_kind;
                        g.known_min.clear();
                        g.zero_unsafe_slots(p, true);
                        g.emit("subq $8, %rbp");
                        let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                        g.emit("movq %rax, (%rbp)");
                        let sp = Pos { f: p.f, mode: Mode::Scrut, pushed: p.pushed + 1 };
                        g.live.push(live.clone());
                        g.caf_push(alts);
                        g.slow_only = true;
                        g.prim(name, args, sp);
                        g.live.pop();
                        g.caf_pop();
                        let size = if p.pushed == 0 { p.f.size_word() } else { 0 };
                        let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                        g.caf_ret(&cont, alts);
                        g.put_label(&cont);
                        g.emit("addq $8, %rbp");
                        for &s in &newly_checked {
                            if live.contains(&s) || live.contains(&ALL_LIVE) {
                                g.chase_ind_slot(s, p);
                            }
                        }
                        g.reload_cache(&saved_cache, p);
                        g.cache = saved_cache;
                        g.emit("movq 7(%r14), %rcx");
                        let _ = writeln!(g.out, "    cmpq ${prim_v1}, %rcx");
                        let _ = writeln!(g.out, "    je {l1}");
                        g.operand(&args[0], p, "%rcx");
                        g.operand(&args[1], p, "%rdx");
                        g.emit(if is_char { "cmpl %edx, %ecx" } else { "cmpq %rdx, %rcx" });
                        let _ = writeln!(g.out, "    j{j2} {l2}");
                        let _ = writeln!(g.out, "    jmp {l3}");
                    });
                }
                return true;
            }
        }

        if let Some((t_body, f_body)) = two_way {
            let cold_hot = if self.is_cold_error(t_body) && !self.is_cold_error(f_body) {
                Some((cc, 1i64, t_body, f_body))
            } else if self.is_cold_error(f_body) && !self.is_cold_error(t_body) {
                Some((negated, 0i64, f_body, t_body))
            } else {
                None
            };
            if let Some((cold_cc, cold_val, cold_body, hot_body)) = cold_hot {
                let cold_lbl = self.label("cold");
                let hot_lbl = self.label("hot");
                let _ = writeln!(self.out, "    j{cold_cc} {cold_lbl}");
                self.put_label(&hot_lbl);
                self.known_kind = post_kind.clone();
                self.known_min = saved_min.clone();
                self.expr(hot_body, p);
                self.emit_cold(|g| {
                    g.put_label(&cold_lbl);
                    g.cache = saved_cache.clone();
                    g.safe_slots = saved_safe;
                    g.known_kind = post_kind.clone();
                    g.known_min = saved_min;
                    g.expr(cold_body, p);
                });
                emit_joins(self);
                if emitted_slow {
                    let cont = self.label("k");
                    let live = self.case_live(alts, bslot, p);
                    self.emit_cold(|g| {
                        g.put_label(&slow);
                        g.safe_slots = saved_safe;
                        g.save_cache(&saved_cache, p);
                        g.cache.clear();
                        g.known_kind = saved_kind;
                        g.known_min.clear();
                        g.zero_unsafe_slots(p, true);
                        g.emit("subq $8, %rbp");
                        let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                        g.emit("movq %rax, (%rbp)");
                        let sp = Pos { f: p.f, mode: Mode::Scrut, pushed: p.pushed + 1 };
                        g.live.push(live.clone());
                        g.caf_push(alts);
                        g.slow_only = true;
                        g.prim(name, args, sp);
                        g.live.pop();
                        g.caf_pop();
                        let size = if p.pushed == 0 { p.f.size_word() } else { 0 };
                        let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                        g.caf_ret(&cont, alts);
                        g.put_label(&cont);
                        g.emit("addq $8, %rbp");
                        for &s in &newly_checked {
                            if live.contains(&s) || live.contains(&ALL_LIVE) {
                                g.chase_ind_slot(s, p);
                            }
                        }
                        g.reload_cache(&saved_cache, p);
                        g.emit("movq 7(%r14), %rcx");
                        let _ = writeln!(g.out, "    cmpq ${cold_val}, %rcx");
                        let _ = writeln!(g.out, "    je {cold_lbl}");
                        let _ = writeln!(g.out, "    jmp {hot_lbl}");
                    });
                }
                return true;
            }
        }

        let labels: Vec<String> = inner_alts.iter().map(|_| self.label("alt")).collect();
        for (a, l) in inner_alts.iter().zip(&labels) {
            match a {
                SAlt::Lit(Lit::Int(1), _) => {
                    let _ = writeln!(self.out, "    j{cc} {l}");
                }
                SAlt::Lit(Lit::Int(0), _) => {
                    let _ = writeln!(self.out, "    j{negated} {l}");
                }
                _ => {}
            }
        }
        let def_lbl = self.label("def");
        self.put_label(&def_lbl);
        self.known_kind = post_kind.clone();
        self.known_min = saved_min.clone();
        match inner_alts.last() {
            Some(SAlt::Default(body)) => self.expr(body, p),
            _ => self.fail("Non-exhaustive patterns in case", p),
        }
        for (a, l) in inner_alts.iter().zip(&labels) {
            if let SAlt::Lit(Lit::Int(0 | 1), body) = a {
                self.put_label(l);
                self.cache = saved_cache.clone();
                self.safe_slots = saved_safe;
                self.known_kind = post_kind.clone();
                self.known_min = saved_min.clone();
                self.expr(body, p);
            }
        }
        emit_joins(self);
        if emitted_slow {
            // Cold slow path (emitted out-of-line): evaluate via runtime primitive, chase any IND
            // in live checked slots so `post_kind` holds identically on slow returns.
            let cont = self.label("k");
            let live = self.case_live(alts, bslot, p);
            self.emit_cold(|g| {
                g.put_label(&slow);
                g.safe_slots = saved_safe;
                g.save_cache(&saved_cache, p);
                g.cache.clear();
                g.known_kind = saved_kind;
                g.known_min.clear();
                g.zero_unsafe_slots(p, true);
                g.emit("subq $8, %rbp");
                let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                g.emit("movq %rax, (%rbp)");
                let sp = Pos { f: p.f, mode: Mode::Scrut, pushed: p.pushed + 1 };
                g.live.push(live.clone());
                g.caf_push(alts);
                g.slow_only = true;
                g.prim(name, args, sp);
                g.live.pop();
                g.caf_pop();
                let size = if p.pushed == 0 { p.f.size_word() } else { 0 };
                let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                g.caf_ret(&cont, alts);
                g.put_label(&cont);
                g.emit("addq $8, %rbp");
                for &s in &newly_checked {
                    if live.contains(&s) || live.contains(&ALL_LIVE) {
                        g.chase_ind_slot(s, p);
                    }
                }
                g.reload_cache(&saved_cache, p);
                g.emit("movq 7(%r14), %rcx");
                for (a, l) in inner_alts.iter().zip(&labels) {
                    if let SAlt::Lit(Lit::Int(v @ (0 | 1)), _) = a {
                        let _ = writeln!(g.out, "    cmpq ${v}, %rcx");
                        let _ = writeln!(g.out, "    je {l}");
                    }
                }
                let _ = writeln!(g.out, "    jmp {def_lbl}");
            });
        }
        true
    }

    /// Fuses `GHC.Classes.modInt#` specialized to a positive constant divisor `d > 0`:
    /// `c0 = (x <# 0#); r = (x remInt# d); nz = (r /=# 0#); b = (c0 andI# nz);`
    /// `s = (0# -# b); k = (s andI# d); res = (r +# k)` (with `c0` and `r` in either order).
    /// For power-of-2 `d`, emits `x & (d - 1)`; otherwise emits `remInt#` + 4-insn branchless
    /// sign-mask adjustment (`mov; sar $63; and $d; add`), or plain `remInt#` if `known_min(x) >= 0`.
    fn try_pos_mod_const(&mut self, name: &str, args: &[Atom], b: u32, body: &SExpr, p: Pos) -> bool {
        fn is_slot(a: &Atom, s: u32) -> bool {
            matches!(a, Atom::Slot(k) if *k & RAW != 0 && raw_idx(*k) == raw_idx(s))
        }
        fn is_int_lit(a: &Atom, v: i64) -> bool {
            matches!(a, Atom::Lit(SLit::Int(x)) if *x == v)
        }
        fn pair_matches(args: &[Atom], a: impl Fn(&Atom) -> bool, b: impl Fn(&Atom) -> bool) -> bool {
            args.len() == 2 && ((a(&args[0]) && b(&args[1])) || (a(&args[1]) && b(&args[0])))
        }
        fn is_lt_zero<'b>(n: &str, a: &'b [Atom]) -> Option<&'b Atom> {
            if a.len() != 2 {
                return None;
            }
            if n == "<#" && is_int_lit(&a[1], 0) {
                Some(&a[0])
            } else if n == ">#" && is_int_lit(&a[0], 0) {
                Some(&a[1])
            } else {
                None
            }
        }
        let (x_atom, d, c0_slot, r_slot, next2) = if let Some(x) = is_lt_zero(name, args) {
            let SExpr::Case(sc, r, alts) = body else { return false };
            let (SExpr::Prim(rn, rargs), [SAlt::Default(n2)]) = (sc.as_ref(), &alts[..]) else {
                return false;
            };
            if *r & RAW == 0 || rn != "remInt#" || rargs.len() != 2 || rargs[0] != *x {
                return false;
            }
            let Atom::Lit(SLit::Int(dv)) = rargs[1] else { return false };
            if dv <= 0 {
                return false;
            }
            (x, dv, b, *r, n2)
        } else if name == "remInt#" && args.len() == 2 {
            let Atom::Lit(SLit::Int(dv)) = args[1] else { return false };
            if dv <= 0 {
                return false;
            }
            let x = &args[0];
            let SExpr::Case(sc, c0, alts) = body else { return false };
            let (SExpr::Prim(ln, largs), [SAlt::Default(n2)]) = (sc.as_ref(), &alts[..]) else {
                return false;
            };
            if *c0 & RAW == 0 || is_lt_zero(ln, largs) != Some(x) {
                return false;
            }
            (x, dv, *c0, b, n2)
        } else {
            return false;
        };
        if !is_raw(x_atom) && !matches!(x_atom, Atom::Lit(SLit::Int(_))) {
            return false;
        }
        let SExpr::Case(sc3, nz, alts3) = next2 else { return false };
        let (SExpr::Prim(n3, a3), [SAlt::Default(next3)]) = (sc3.as_ref(), &alts3[..]) else {
            return false;
        };
        if *nz & RAW == 0 || n3 != "/=#" || !pair_matches(a3, |a| is_slot(a, r_slot), |a| is_int_lit(a, 0)) {
            return false;
        }
        let SExpr::Case(sc4, bv, alts4) = next3 else { return false };
        let (SExpr::Prim(n4, a4), [SAlt::Default(next4)]) = (sc4.as_ref(), &alts4[..]) else {
            return false;
        };
        if *bv & RAW == 0
            || n4 != "andI#"
            || !pair_matches(a4, |a| is_slot(a, c0_slot), |a| is_slot(a, *nz))
        {
            return false;
        }
        let SExpr::Case(sc5, sv, alts5) = next4 else { return false };
        let (SExpr::Prim(n5, a5), [SAlt::Default(next5)]) = (sc5.as_ref(), &alts5[..]) else {
            return false;
        };
        let is_neg_b = (n5 == "-#" && a5.len() == 2 && is_int_lit(&a5[0], 0) && is_slot(&a5[1], *bv))
            || (n5 == "negateInt#" && a5.len() == 1 && is_slot(&a5[0], *bv));
        if *sv & RAW == 0 || !is_neg_b {
            return false;
        }
        let SExpr::Case(sc6, kv, alts6) = next5 else { return false };
        let (SExpr::Prim(n6, a6), [SAlt::Default(next6)]) = (sc6.as_ref(), &alts6[..]) else {
            return false;
        };
        if *kv & RAW == 0
            || n6 != "andI#"
            || !pair_matches(a6, |a| is_slot(a, *sv), |a| is_int_lit(a, d))
        {
            return false;
        }
        let SExpr::Case(sc7, res, alts7) = next6 else { return false };
        let (SExpr::Prim(n7, a7), [SAlt::Default(cont)]) = (sc7.as_ref(), &alts7[..]) else {
            return false;
        };
        if *res & RAW == 0
            || n7 != "+#"
            || !pair_matches(a7, |a| is_slot(a, r_slot), |a| is_slot(a, *kv))
        {
            return false;
        }
        let dead = [c0_slot, r_slot, *nz, *bv, *sv, *kv];
        if !dead.iter().all(|&t| raw_idx(t) == raw_idx(*res) || !self.raw_live(t, cont, p)) {
            return false;
        }
        if (d as u64).is_power_of_two() {
            let mask_args = [x_atom.clone(), Atom::Lit(SLit::Int(d - 1))];
            self.raw_op("andI#", &mask_args, *res, cont, p);
        } else if self.get_known_min(x_atom).is_some_and(|m| m >= 0) {
            let rem_args = [x_atom.clone(), Atom::Lit(SLit::Int(d))];
            self.raw_op("remInt#", &rem_args, *res, cont, p);
        } else {
            let rem_args = [x_atom.clone(), Atom::Lit(SLit::Int(d))];
            self.raw_op("remInt#", &rem_args, *res, cont, p);
            let d_reg = self.cached(*res).expect("raw_op caches dest");
            self.emit(&format!("movq {d_reg}, %rcx"));
            self.emit("sarq $63, %rcx");
            let d_op = self.src_text(Src::Imm(d), "%rdx");
            self.emit(&format!("andq {d_op}, %rcx"));
            self.emit(&format!("addq %rcx, {d_reg}"));
        }
        self.set_known_min(*res, Some(0));
        self.expr(cont, p);
        true
    }

    /// Fuses `STUArray Bool` `unsafeWrite` bit read-modify-write:
    /// `widx = idx uncheckedIShiftRA# 6#` -> `readWordArray# arr widx s1` (known `BYTES`) ->
    /// bit clear (`btrq`) or set (`btsq`) at bit `idx & 63` -> `writeWordArray# arr widx new s2`.
    /// Emits 5-6 instructions using only `%rax`/`%rcx`/`%rdx` with zero `CACHE_REGS` spills.
    fn try_bit_array_rmw<'a>(&mut self, name: &str, args: &[Atom], b: u32, body: &'a SExpr, p: Pos) -> bool {
        if name != "uncheckedIShiftRA#"
            || args.len() != 2
            || !matches!(args[1], Atom::Lit(SLit::Int(6)))
        {
            return false;
        }
        let idx_atom = &args[0];
        if !is_raw(idx_atom) && !matches!(idx_atom, Atom::Lit(SLit::Int(_))) {
            return false;
        }
        let widx_slot = b;
        // 1. Match `readWordArray# arr widx s1` with known-BYTES `arr`.
        let SExpr::Case(r_scrut, r_bslot, r_alts) = body else { return false };
        let SExpr::Prim(r_name, r_args) = r_scrut.as_ref() else { return false };
        if r_name != "readWordArray#" || r_args.len() != 3 {
            return false;
        }
        let Atom::Slot(arr_s) = r_args[0] else { return false };
        if self.known_kind.get(&arr_s) != Some(&KnownVal::Kind(BYTES)) {
            return false;
        }
        if !matches!(r_args[1], Atom::Slot(ws) if ws & RAW != 0 && raw_idx(ws) == raw_idx(widx_slot)) {
            return false;
        }
        let ([SAlt::Con(r_con, r_slots, after_read)]
        | [SAlt::Con(r_con, r_slots, after_read), SAlt::Default(SExpr::Fail(_))]) = &r_alts[..]
        else {
            return false;
        };
        if r_con != "Builtin.(,)" || r_slots.len() != 2 {
            return false;
        }
        let s2_slot = r_slots[0];
        let old_slot = r_slots[1];
        if old_slot == UNUSED_SLOT || old_slot & RAW == 0 {
            return false;
        }

        // 2. Match bit-mask and bit-clear/bit-set expression on `old_slot` and `idx_atom`.
        let mut dead: Vec<u32> = vec![widx_slot, old_slot];
        let mut consts: Vec<(u32, i64)> = Vec::new();
        let mut idx_aliases: Vec<u32> = match idx_atom {
            Atom::Slot(s) => vec![*s],
            _ => Vec::new(),
        };
        let matches_idx = |a: &Atom, aliases: &[u32]| -> bool {
            if a == idx_atom {
                return true;
            }
            matches!(a, Atom::Slot(s) if *s & RAW != 0 && aliases.iter().any(|&k| raw_idx(k) == raw_idx(*s)))
        };
        fn slot_eq(a: &Atom, s: u32) -> bool {
            matches!(a, Atom::Slot(k) if *k & RAW != 0 && raw_idx(*k) == raw_idx(s))
        }
        let const_val = |a: &Atom, consts: &[(u32, i64)]| -> Option<i64> {
            match a {
                Atom::Lit(SLit::Int(v)) => Some(*v),
                Atom::Slot(s) if *s & RAW != 0 => {
                    consts.iter().rev().find(|&&(cs, _)| raw_idx(cs) == raw_idx(*s)).map(|&(_, v)| v)
                }
                _ => None,
            }
        };
        fn other_op<'b>(pargs: &'b [Atom], target: u32) -> Option<&'b Atom> {
            if pargs.len() != 2 {
                return None;
            }
            if slot_eq(&pargs[0], target) {
                Some(&pargs[1])
            } else if slot_eq(&pargs[1], target) {
                Some(&pargs[0])
            } else {
                None
            }
        }
        let skip_casts = |mut cur: Option<u32>,
                          mut e: &'a SExpr,
                          dead: &mut Vec<u32>,
                          consts: &mut Vec<(u32, i64)>,
                          aliases: &mut Vec<u32>|
         -> (Option<u32>, &'a SExpr) {
            while let SExpr::Case(sc, nb, alts) = e {
                let (SExpr::Prim(pn, pa), [SAlt::Default(nx)]) = (sc.as_ref(), &alts[..]) else {
                    break;
                };
                if *nb & RAW != 0 && matches!(pn.as_str(), "int2Word#" | "word2Int#") && pa.len() == 1 {
                    if let Some(c) = cur {
                        if slot_eq(&pa[0], c) {
                            dead.push(c);
                            cur = Some(*nb);
                            e = nx;
                            continue;
                        }
                    }
                    if matches_idx(&pa[0], aliases) {
                        aliases.push(*nb);
                        dead.push(*nb);
                        e = nx;
                        continue;
                    }
                    if let Atom::Lit(SLit::Int(v)) = pa[0] {
                        if cur.is_none_or(|c| raw_idx(*nb) != raw_idx(c)) {
                            consts.push((*nb, v));
                            dead.push(*nb);
                            e = nx;
                            continue;
                        }
                    }
                }
                break;
            }
            (cur, e)
        };
        let (_, cur_e) = skip_casts(None, after_read, &mut dead, &mut consts, &mut idx_aliases);
        let SExpr::Case(sc_and, b_and, alts_and) = cur_e else { return false };
        let (SExpr::Prim(n_and, a_and), [SAlt::Default(after_and)]) = (sc_and.as_ref(), &alts_and[..]) else {
            return false;
        };
        if *b_and & RAW == 0 {
            return false;
        }
        let (mask_b, after_mask) = if matches!(n_and.as_str(), "andI#" | "and#") && a_and.len() == 2 {
            let is_idx_and_63 = (matches_idx(&a_and[0], &idx_aliases) && const_val(&a_and[1], &consts) == Some(63))
                || (matches_idx(&a_and[1], &idx_aliases) && const_val(&a_and[0], &consts) == Some(63));
            if !is_idx_and_63 {
                return false;
            }
            let (rem_opt, after_rem) =
                skip_casts(Some(*b_and), after_and, &mut dead, &mut consts, &mut idx_aliases);
            let rem_slot = rem_opt.unwrap();
            dead.push(rem_slot);
            let SExpr::Case(sc_sh, b_sh, alts_sh) = after_rem else { return false };
            let (SExpr::Prim(n_sh, a_sh), [SAlt::Default(nx)]) = (sc_sh.as_ref(), &alts_sh[..]) else {
                return false;
            };
            if *b_sh & RAW == 0
                || !matches!(n_sh.as_str(), "uncheckedShiftL#" | "uncheckedIShiftL#")
                || a_sh.len() != 2
                || const_val(&a_sh[0], &consts) != Some(1)
                || !slot_eq(&a_sh[1], rem_slot)
            {
                return false;
            }
            (*b_sh, nx)
        } else if matches!(n_and.as_str(), "uncheckedShiftL#" | "uncheckedIShiftL#")
            && a_and.len() == 2
            && const_val(&a_and[0], &consts) == Some(1)
            && matches!(idx_atom, Atom::Lit(SLit::Int(v)) if const_val(&a_and[1], &consts) == Some(v & 63))
        {
            (*b_and, after_and)
        } else {
            return false;
        };
        let (mask_opt, after_mask) =
            skip_casts(Some(mask_b), after_mask, &mut dead, &mut consts, &mut idx_aliases);
        let mask_slot = mask_opt.unwrap();
        dead.push(mask_slot);
        let SExpr::Case(sc1, b1, alts1) = after_mask else { return false };
        let (SExpr::Prim(n1, a1), [SAlt::Default(nx1)]) = (sc1.as_ref(), &alts1[..]) else {
            return false;
        };
        if *b1 & RAW == 0 {
            return false;
        }
        let is_not = (n1 == "not#" && a1.len() == 1 && slot_eq(&a1[0], mask_slot))
            || (matches!(n1.as_str(), "xor#" | "xorI#")
                && other_op(a1, mask_slot).and_then(|a| const_val(a, &consts)) == Some(-1));
        let (bit_op, new_b, after_op) = if is_not {
            let (not_opt, after_not) =
                skip_casts(Some(*b1), nx1, &mut dead, &mut consts, &mut idx_aliases);
            let not_slot = not_opt.unwrap();
            dead.push(not_slot);
            let SExpr::Case(sc2, b2, alts2) = after_not else { return false };
            let (SExpr::Prim(n2, a2), [SAlt::Default(nx2)]) = (sc2.as_ref(), &alts2[..]) else {
                return false;
            };
            if *b2 & RAW == 0
                || !matches!(n2.as_str(), "and#" | "andI#")
                || !other_op(a2, not_slot).is_some_and(|a| slot_eq(a, old_slot))
            {
                return false;
            }
            ("btrq", *b2, nx2)
        } else if matches!(n1.as_str(), "or#" | "orI#")
            && other_op(a1, mask_slot).is_some_and(|a| slot_eq(a, old_slot))
        {
            ("btsq", *b1, nx1)
        } else {
            return false;
        };
        let (new_opt, after_new) =
            skip_casts(Some(new_b), after_op, &mut dead, &mut consts, &mut idx_aliases);
        let new_slot = new_opt.unwrap();
        dead.push(new_slot);

        // 3. Match `writeWordArray# arr widx new_slot s2`.
        let SExpr::Case(w_scrut, w_bslot, w_alts) = after_new else { return false };
        let (SExpr::Prim(w_name, w_args), [SAlt::Default(cont)]) = (w_scrut.as_ref(), &w_alts[..]) else {
            return false;
        };
        if w_name != "writeWordArray#"
            || w_args.len() != 4
            || matches!(cont, SExpr::Fail(_))
            || w_args[0] != r_args[0]
            || !matches!(w_args[1], Atom::Slot(ws) if ws & RAW != 0 && raw_idx(ws) == raw_idx(widx_slot))
            || !slot_eq(&w_args[2], new_slot)
        {
            return false;
        }
        // Check liveness of all eliminated raw and boxed binders in `cont`.
        if !dead.iter().all(|&t| !self.raw_live(t, cont, p)) {
            return false;
        }
        let mut cont_uses = crate::fx::FxHashSet::default();
        self.slot_uses(cont, &mut cont_uses);
        let outer_uses = |s: u32| -> bool {
            p.mode == Mode::Scrut
                && self.live.last().is_none_or(|l| l.contains(&s) || l.contains(&ALL_LIVE))
        };
        if *r_bslot != UNUSED_SLOT && (cont_uses.contains(r_bslot) || outer_uses(*r_bslot)) {
            return false;
        }
        if s2_slot != UNUSED_SLOT && (cont_uses.contains(&s2_slot) || outer_uses(s2_slot)) {
            return false;
        }
        let write_w_bslot =
            *w_bslot != UNUSED_SLOT && (cont_uses.contains(w_bslot) || outer_uses(*w_bslot));
        // Emit the fused 5-6 instruction bit RMW without spilling any CACHE_REGS.
        match idx_atom {
            Atom::Lit(SLit::Int(v)) => {
                let w = v >> 6;
                let bit = v & 63;
                let off = 7 + 8 * w;
                let arr_reg = if let Some(ar) = self.cached(arr_s) {
                    ar
                } else {
                    self.load(&Atom::Slot(arr_s), p, "%rax");
                    "%rax"
                };
                if i32::try_from(off).is_ok() {
                    let _ = writeln!(self.out, "    movq {off}({arr_reg}), %rcx");
                    let _ = writeln!(self.out, "    {bit_op} ${bit}, %rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {off}({arr_reg})");
                } else {
                    self.mov_src(Src::Imm(w), "%rdx");
                    let _ = writeln!(self.out, "    movq 7({arr_reg},%rdx,8), %rcx");
                    let _ = writeln!(self.out, "    {bit_op} ${bit}, %rcx");
                    let _ = writeln!(self.out, "    movq %rcx, 7({arr_reg},%rdx,8)");
                }
            }
            Atom::Slot(_) => {
                let Src::Reg(idx_reg) = self.raw_src(idx_atom, p, &[]) else { unreachable!() };
                let arr_reg = if let Some(ar) = self.cached(arr_s) {
                    ar
                } else {
                    self.load(&Atom::Slot(arr_s), p, "%rax");
                    "%rax"
                };
                let _ = writeln!(self.out, "    movq {idx_reg}, %rdx");
                self.emit("sarq $6, %rdx");
                let _ = writeln!(self.out, "    movq 7({arr_reg},%rdx,8), %rcx");
                let _ = writeln!(self.out, "    {bit_op} {idx_reg}, %rcx");
                let _ = writeln!(self.out, "    movq %rcx, 7({arr_reg},%rdx,8)");
            }
            _ => unreachable!(),
        }
        if write_w_bslot {
            let unit_id = self.con_id("Builtin.()");
            let unit_lbl = self.nullary_con(unit_id);
            self.evict_slot(*w_bslot);
            if p.mode == Mode::Tail && !expr_contains_jump(cont) {
                self.known_kind.insert(*w_bslot, KnownVal::StaticCon(unit_lbl));
            } else {
                let _ = writeln!(self.out, "    leaq {unit_lbl}(%rip), %rcx");
                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*w_bslot));
                self.mark_slot_safe(*w_bslot);
                self.known_kind.remove(w_bslot);
            }
        }
        self.expr(cont, p);
        true
    }

    fn expr_node(&mut self, e: &SExpr, p: Pos) {
        let rax_slot = self.rax_slot.take();
        let deferred_rax_slot = self.deferred_rax_slot.take();
        match e {
            // A worker returning raw: its result's number goes back in R1.
            SExpr::Atom(Atom::Slot(k)) if *k & RAW != 0 && p.mode == Mode::Tail && self.ret_raw => {
                let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                self.emit(&format!("movq {src}, %r14"));
                self.ret(p);
            }
            SExpr::Atom(Atom::Lit(l @ (SLit::Int(_) | SLit::Char(_) | SLit::Double(_)))) if p.mode == Mode::Tail && self.ret_raw => {
                let v = match l {
                    SLit::Int(i) => *i,
                    SLit::Char(c) => crate::syntax::lexer::char_code(*c) as i64,
                    SLit::Double(d) => d.to_bits() as i64,
                    _ => unreachable!(),
                };
                if v == 0 {
                    self.emit("xorl %r14d, %r14d");
                } else if i32::try_from(v).is_ok() {
                    let _ = writeln!(self.out, "    movq ${v}, %r14");
                } else {
                    let _ = writeln!(self.out, "    movabsq ${}, %r14", v as u64);
                }
                self.ret(p);
            }
            SExpr::Atom(a) if is_raw(a) => {
                // A raw number as a result: boxed once (ASCII chars use static `hsc_charlike`).
                let Atom::Slot(k) = a else { unreachable!() };
                if k & RAW_CHAR != 0 {
                    self.uses_charlike = true;
                    let slow_alloc = self.label("challoc");
                    let done = self.label("chdone");
                    let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit("cmpq $256, %rcx");
                    let _ = writeln!(self.out, "    jae {slow_alloc}");
                    self.emit("shlq $4, %rcx");
                    self.emit("leaq hsc_charlike+1(%rip), %r14");
                    self.emit("addq %rcx, %r14");
                    let _ = writeln!(self.out, "    jmp {done}");
                    self.put_label(&slow_alloc);
                    self.alloc(2, p);
                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(CHAR, 1, 0));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit("movq %rcx, 8(%rax)");
                    self.emit("leaq 1(%rax), %r14");
                    self.put_label(&done);
                    self.ret(p);
                } else if raw_slot_kind(*k) == INT {
                    self.uses_intlike = true;
                    let slow_alloc = self.label("ialloc");
                    let done = self.label("idone");
                    let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit(&format!("leaq {}(%rcx), %rdx", -INTLIKE_LO));
                    self.emit(&format!("cmpq ${INTLIKE_LEN}, %rdx"));
                    let _ = writeln!(self.out, "    jae {slow_alloc}");
                    self.emit("shlq $4, %rdx");
                    self.emit("leaq hsc_intlike+1(%rip), %r14");
                    self.emit("addq %rdx, %r14");
                    let _ = writeln!(self.out, "    jmp {done}");
                    self.put_label(&slow_alloc);
                    self.alloc(2, p);
                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(INT, 1, 0));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit("movq %rcx, 8(%rax)");
                    self.emit("leaq 1(%rax), %r14");
                    self.put_label(&done);
                    self.ret(p);
                } else {
                    self.alloc(2, p);
                    let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(raw_slot_kind(*k), 1, 0));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit("movq %rcx, 8(%rax)");
                    self.emit("leaq 1(%rax), %r14");
                    self.ret(p);
                }
            }
            SExpr::Atom(Atom::Global(g)) if self.nullary_globals.contains_key(g) => {
                let lbl = self.nullary_globals[g].clone();
                let _ = writeln!(self.out, "    leaq {lbl}(%rip), %r14");
                self.ret(p);
            }
            SExpr::Atom(Atom::Lit(l)) if is_static_slit(l) => {
                self.literal(l, p, "%r14");
                self.ret(p);
            }
            SExpr::Atom(a) => {
                self.load(a, p, "%r14");
                self.clear_dead(std::slice::from_ref(a), p);
                self.eval_result(p);
            }
            SExpr::CallWorker(g, args) => {
                let func = Atom::Global(*g);
                let worker = self.workers.get(*g as usize).cloned().flatten();
                assert!(worker.as_ref().is_some_and(|w| w.raw.len() == args.len()), "internal: no worker for call");
                self.call(&func, args, worker, p);
            }
            SExpr::App(func, args) => self.call(func, args, None, p),
            SExpr::Con(name, args) => {
                if p.mode == Mode::Tail {
                    if let Some((r0, r1)) = self.ret_pair {
                        assert_eq!(args.len(), 2, "internal: pair worker Con arity mismatch");
                        let load_field = |g: &mut Self, a: &Atom, is_raw_field: bool, dst: &str| {
                            if is_raw_field {
                                match a {
                                    Atom::Slot(k) if *k & RAW != 0 => {
                                        if let Some(r) = g.cached(*k) {
                                            if r != dst {
                                                g.emit(&format!("movq {r}, {dst}"));
                                            }
                                        } else {
                                            g.emit(&format!("movq {}, {dst}", p.slot(*k)));
                                        }
                                    }
                                    Atom::Lit(SLit::Int(v)) => g.mov_src(Src::Imm(*v), dst),
                                    Atom::Lit(SLit::Char(ch)) => {
                                        g.mov_src(Src::Imm(crate::syntax::lexer::char_code(*ch) as i64), dst);
                                    }
                                    Atom::Lit(SLit::Double(d)) => {
                                        g.mov_src(Src::Imm(d.to_bits() as i64), dst);
                                    }
                                    _ => panic!(
                                        "internal: non-raw atom in raw PairRet field in {}",
                                        g.current_name
                                    ),
                                }
                            } else {
                                g.load(a, p, dst);
                            }
                        };
                        load_field(self, &args[0], r0, "%r14");
                        load_field(self, &args[1], r1, "%rax");
                        self.ret(p);
                        return;
                    }
                }
                let id = self.con_id(name);
                let raw_count = self.con_raw_count(name);
                let boxed_count = args.len().saturating_sub(raw_count);
                let empty_static = HashMap::default();
                if args.is_empty() {
                    let label = self.nullary_con(id);
                    self.emit(&format!("leaq {label}(%rip), %r14"));
                } else if self.is_static_con_args(name, args, &empty_static) {
                    let fields: Vec<String> = args
                        .iter()
                        .enumerate()
                        .map(|(i, a)| {
                            self.static_con_field_word(a, i >= boxed_count, &empty_static)
                                .expect("checked static")
                        })
                        .collect();
                    let label = self.static_con_with_raw(id, raw_count, fields);
                    self.emit(&format!("leaq {label}(%rip), %r14"));
                } else {
                    self.alloc(1 + args.len(), p);
                    self.count_site("ret", name);
                    self.count_ret_to_update(p);
                    self.store_con_header_at_rax(id, args.len(), raw_count, 0);
                    for (i, a) in args.iter().enumerate() {
                        self.store_con_field(a, i >= boxed_count, 8 * (i + 1), &[], &empty_static, p);
                    }
                    let tag = self.con_tag(name);
                    let _ = writeln!(self.out, "    leaq {tag}(%rax), %r14");
                }
                self.ret(p);
            }
            SExpr::Prim(name, args) => self.prim(name, args, p),
            SExpr::Let(binds, body) => {
                let non_alloc = |a: &Atom| match a {
                    Atom::Lit(l) => is_static_slit(l),
                    _ => true,
                };
                // Resolve acyclic constant constructors in this batch to static `.data.rel.ro`
                // objects so constant lists/records allocate zero heap words.
                let mut local_static: HashMap<u32, String> = HashMap::default();
                let mut static_binds: Vec<Option<String>> = Vec::with_capacity(binds.len());
                for (slot, b) in binds {
                    if let SBind::Con(name, args) = b {
                        if self.is_static_con_args(name, args, &local_static) {
                            let id = self.con_id(name);
                            let raw_count = self.con_raw_count(name);
                            let boxed_count = args.len().saturating_sub(raw_count);
                            let lbl = if args.is_empty() {
                                self.nullary_con(id)
                            } else {
                                let fields: Vec<String> = args
                                    .iter()
                                    .enumerate()
                                    .map(|(i, a)| {
                                        self.static_con_field_word(a, i >= boxed_count, &local_static)
                                            .expect("checked static")
                                    })
                                    .collect();
                                self.static_con_with_raw(id, raw_count, fields)
                            };
                            local_static.insert(*slot, lbl.clone());
                            static_binds.push(Some(lbl));
                            continue;
                        }
                    }
                    static_binds.push(None);
                }
                let allow_con_shortcut = !(p.mode == Mode::Tail && self.ret_pair.is_some());
                let static_body_con = match body.as_ref() {
                    SExpr::Con(name, args)
                        if allow_con_shortcut && self.is_static_con_args(name, args, &local_static) =>
                    {
                        let id = self.con_id(name);
                        let raw_count = self.con_raw_count(name);
                        let boxed_count = args.len().saturating_sub(raw_count);
                        let lbl = if args.is_empty() {
                            self.nullary_con(id)
                        } else {
                            let fields: Vec<String> = args
                                .iter()
                                .enumerate()
                                .map(|(i, a)| {
                                    self.static_con_field_word(a, i >= boxed_count, &local_static)
                                        .expect("checked static")
                                })
                                .collect();
                            self.static_con_with_raw(id, raw_count, fields)
                        };
                        Some(lbl)
                    }
                    SExpr::Atom(Atom::Slot(s)) => local_static.get(s).cloned(),
                    _ => None,
                };
                let fuse_con = if static_body_con.is_some() || !allow_con_shortcut {
                    None
                } else {
                    match body.as_ref() {
                        SExpr::Con(name, args)
                            if !args.is_empty()
                                && binds.iter().zip(&static_binds).all(|((_, b), sb)| {
                                    sb.is_some() || b.atoms().iter().all(non_alloc)
                                })
                                && args.iter().all(non_alloc) =>
                        {
                            Some((name, args))
                        }
                        _ => None,
                    }
                };
                let total: usize = binds
                    .iter()
                    .zip(&static_binds)
                    .filter(|(_, sb)| sb.is_none())
                    .map(|((_, b), _)| bind_words(b))
                    .sum();
                let con_words = fuse_con.map_or(0, |(_, args)| (1 + args.len()).max(2));
                if total + con_words > 0 {
                    self.alloc(total + con_words, p);
                }
                // Static bindings only referenced by other static bindings in this batch need not
                // be stored into the stack frame. When `fuse_con` is active, NO binding in this
                // batch needs a stack-frame round-trip: every bound slot resolves directly via its
                // byte offset from `%rax` or `local_static`.
                let mut needed = crate::fx::FxHashSet::default();
                if static_body_con.is_none() && fuse_con.is_none() {
                    self.slot_uses(body, &mut needed);
                    for ((_, b), sb) in binds.iter().zip(&static_binds) {
                        if sb.is_none() {
                            for a in b.atoms() {
                                if let Atom::Slot(s) = a {
                                    needed.insert(*s);
                                }
                            }
                        }
                    }
                }
                let mut off = 0usize;
                let mut offs = Vec::with_capacity(binds.len());
                let mut let_offs: Vec<(u32, usize, u8)> = Vec::new();
                for ((slot, b), sb) in binds.iter().zip(&static_binds) {
                    self.evict_slot(*slot);
                    if let Some(lbl) = sb {
                        if fuse_con.is_none() && (needed.contains(slot) || needed.contains(&ALL_LIVE)) {
                            let _ = writeln!(self.out, "    leaq {lbl}(%rip), %rcx");
                            let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(*slot));
                            self.mark_slot_safe(*slot);
                        }
                        self.known_kind.remove(slot);
                        offs.push(0);
                    } else {
                        let tag: u8 = match b {
                            SBind::Closure(c) => if c.arity > 0 { c.arity.min(7) as u8 } else { 0 },
                            SBind::Con(name, _) => self.con_tag(name),
                            SBind::BoxRaw(_) => 1,
                        };
                        if fuse_con.is_some() {
                            let_offs.push((*slot, off, tag));
                        } else {
                            let disp = 8 * off + tag as usize;
                            if disp == 0 {
                                self.emit(&format!("movq %rax, {}", p.slot(*slot)));
                            } else {
                                self.emit(&format!("leaq {disp}(%rax), %rcx"));
                                self.emit(&format!("movq %rcx, {}", p.slot(*slot)));
                            }
                            self.mark_slot_safe(*slot);
                        }
                        offs.push(off);
                        off += bind_words(b);
                        match b {
                            SBind::BoxRaw(r) => {
                                self.known_kind.insert(*slot, KnownVal::Kind(raw_slot_kind(*r)));
                            }
                            _ => {
                                self.known_kind.remove(slot);
                            }
                        }
                    }
                }
                let empty_static: HashMap<u32, String> = HashMap::default();
                let static_map = if fuse_con.is_some() { &local_static } else { &empty_static };
                for (((_, b), sb), base) in binds.iter().zip(&static_binds).zip(offs) {
                    if sb.is_some() {
                        continue;
                    }
                    match b {
                        SBind::Closure(c) => self.fill_closure_let(c, base, &let_offs, static_map, p),
                        SBind::Con(_, args) if args.is_empty() => {}
                        SBind::Con(name, args) => {
                            self.count_site("let", name);
                            let id = self.con_id(name);
                            let raw_count = self.con_raw_count(name);
                            let boxed_count = args.len().saturating_sub(raw_count);
                            self.store_con_header_at_rax(id, args.len(), raw_count, 8 * base);
                            for (i, a) in args.iter().enumerate() {
                                self.store_con_field(a, i >= boxed_count, 8 * (base + 1 + i), &let_offs, static_map, p);
                            }
                        }
                        SBind::BoxRaw(r) => {
                            let hdr = header(raw_slot_kind(*r), 1, 0);
                            self.store_imm_at_rax(hdr, 8 * base);
                            if let Some(reg) = self.cached(*r) {
                                let _ = writeln!(self.out, "    movq {reg}, {}(%rax)", 8 * (base + 1));
                            } else {
                                let _ = writeln!(self.out, "    movq {}, %rdx", p.slot(*r));
                                let _ = writeln!(self.out, "    movq %rdx, {}(%rax)", 8 * (base + 1));
                            }
                        }
                    }
                }
                if let Some(lbl) = static_body_con {
                    let _ = writeln!(self.out, "    leaq {lbl}(%rip), %r14");
                    self.ret(p);
                } else if let Some((name, args)) = fuse_con {
                    self.count_site("ret", name);
                    self.count_ret_to_update(p);
                    let id = self.con_id(name);
                    let raw_count = self.con_raw_count(name);
                    let boxed_count = args.len().saturating_sub(raw_count);
                    self.store_con_header_at_rax(id, args.len(), raw_count, 8 * off);
                    for (i, a) in args.iter().enumerate() {
                        self.store_con_field(a, i >= boxed_count, 8 * (off + 1 + i), &let_offs, static_map, p);
                    }
                    let tag = self.con_tag(name);
                    let _ = writeln!(self.out, "    leaq {}(%rax), %r14", 8 * off + tag as usize);
                    self.ret(p);
                } else {
                    self.expr(body, p);
                }
            }
            // Case-of-Let with a primitive scrutinee: allocate the let-bindings first so the
            // primitive hits its direct fast path (e.g. `putMVar#`, `takeMVar#`, `writeMutVar#`)
            // without pushing an extra continuation frame or falling back to `hsc_prim_rt`.
            SExpr::Case(scrut, bslot, alts)
                if matches!(scrut.as_ref(), SExpr::Let(_, inner) if matches!(inner.as_ref(), SExpr::Prim(..))) =>
            {
                let SExpr::Let(binds, inner) = scrut.as_ref() else { unreachable!() };
                let floated = SExpr::Let(
                    binds.clone(),
                    Box::new(SExpr::Case(inner.clone(), *bslot, alts.clone())),
                );
                self.expr(&floated, p);
            }
            // An operation on raw numbers that cannot fail, for a raw binder: computed into a
            // register, with no return address or slow path.
            SExpr::Case(scrut, b, alts)
                if *b & RAW != 0
                    && matches!(&alts[..], [SAlt::Default(_)])
                    && matches!(scrut.as_ref(), SExpr::Prim(name, args) if total_raw_op(name, args) || is_ptr_eq_op(name, args)) =>
            {
                let (SExpr::Prim(name, args), [SAlt::Default(body)]) = (scrut.as_ref(), &alts[..]) else { unreachable!() };
                if !self.cont_reused {
                    if self.compare_and_branch(name, args, *b, body, p) {
                        return;
                    }
                    if self.try_pos_mod_const(name, args, *b, body, p) {
                        return;
                    }
                    if self.try_bit_array_rmw(name, args, *b, body, p) {
                        return;
                    }
                    if self.try_bit_op(name, args, *b, body, p) {
                        return;
                    }
                }
                self.raw_op(name, args, *b, body, p);
                self.expr(body, p);
            }
            SExpr::Case(scrut, _, alts) if matches!(scrut.as_ref(), SExpr::Atom(a) if is_raw(a)) => {
                // A case of a raw number: its literal alternatives compare the number itself (the
                // binder is unused, see `stg::raw_uses`). Each alternative starts with the
                // registers as they are here; the default one follows the comparisons.
                let SExpr::Atom(a) = scrut.as_ref() else { unreachable!() };
                if let Some(SAlt::Default(body)) = alts.first() {
                    // Only a default (a bang pattern): nothing to compare.
                    self.expr(body, p);
                    return;
                }
                let Src::Reg(r) = self.raw_src(a, p, &[]) else { unreachable!() };
                let end = alts.iter().position(|a| matches!(a, SAlt::Default(_))).map_or(alts.len(), |i| i + 1);
                let alts = &alts[..end];
                let labels: Vec<String> = alts.iter().map(|_| self.label("alt")).collect();
                let lit_count = alts.iter().filter(|a| matches!(a, SAlt::Lit(..))).count();
                if lit_count >= 8 {
                    let mut seen = crate::fx::set_with_capacity(lit_count);
                    let mut entries: Vec<(i64, &str)> = Vec::with_capacity(lit_count);
                    for (a, l) in alts.iter().zip(&labels) {
                        match a {
                            SAlt::Lit(lit, _) => {
                                let v = match lit {
                                    Lit::Int(i) => *i,
                                    Lit::Char(c) => crate::syntax::lexer::char_code(*c) as i64,
                                    other => panic!("internal: raw case on literal {other:?}"),
                                };
                                if seen.insert(v) {
                                    entries.push((v, l.as_str()));
                                }
                            }
                            SAlt::Default(_) => {}
                            SAlt::Con(..) => panic!("internal: raw case on a constructor"),
                        }
                    }
                    entries.sort_unstable_by_key(|&(v, _)| v);
                    let def_lbl = self.label("def");
                    self.emit_lit_bsearch(r, &entries, &def_lbl);
                    self.put_label(&def_lbl);
                } else {
                    for (a, l) in alts.iter().zip(&labels) {
                        match a {
                            SAlt::Lit(lit, _) => {
                                let v = match lit {
                                    Lit::Int(i) => *i,
                                    Lit::Char(c) => crate::syntax::lexer::char_code(*c) as i64,
                                    other => panic!("internal: raw case on literal {other:?}"),
                                };
                                let t = self.src_text(Src::Imm(v), "%rcx");
                                self.emit(&format!("cmpq {t}, {r}"));
                                self.emit(&format!("je {l}"));
                            }
                            SAlt::Default(_) => {}
                            SAlt::Con(..) => panic!("internal: raw case on a constructor"),
                        }
                    }
                }
                let snapshot = self.cache.clone();
                let safe_snap = self.safe_slots;
                let kind_snap = self.known_kind.clone();
                let min_snap = self.known_min.clone();
                match alts.last() {
                    Some(SAlt::Default(body)) => self.expr(body, p),
                    _ => self.fail("Non-exhaustive patterns in case", p),
                }
                for (a, l) in alts.iter().zip(&labels) {
                    if let SAlt::Lit(_, body) = a {
                        self.put_label(l);
                        self.cache = snapshot.clone();
                        self.safe_slots = safe_snap;
                        self.known_kind = kind_snap.clone();
                        self.known_min = min_snap.clone();
                        self.expr(body, p);
                    }
                }
            }
            SExpr::Case(scrut, bslot, alts) => {
                let raw_binder = *bslot & RAW != 0;
                if raw_binder {
                    if let SExpr::Prim(name, args) = scrut.as_ref() {
                        if self.boxed_compare_and_branch(name, args, *bslot, alts, p) {
                            return;
                        }
                    }
                }
                let saved_cache = self.cache.clone();
                let saved_safe = self.safe_slots;
                let saved_kind = self.known_kind.clone();
                // Zero-slow-path shortcuts when the scrutinee's heap kind is already proven on this path.
                match scrut.as_ref() {
                    SExpr::Atom(a @ Atom::Slot(s)) if self.known_kind.contains_key(s) => {
                        let known_k = self.known_kind[s].clone();
                        let need_r14 = raw_binder
                            || *bslot != UNUSED_SLOT
                            || !matches!(&alts[..], [SAlt::Default(_)]);
                        if need_r14 {
                            self.load(a, p, "%r14");
                        }
                        let need_fast_clear = p.mode == Mode::Scrut
                            || !alts.iter().all(|alt| {
                                let body = match alt {
                                    SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => b,
                                };
                                self.expr_gc_free_tail(body)
                                    || (p.pushed == 0 && self.expr_no_full_gc(body, p))
                            });
                        if need_fast_clear {
                            let live = self.case_live(alts, *bslot, p);
                            self.live.push(live);
                            self.caf_push(alts);
                            self.clear_dead(std::slice::from_ref(a), Pos { mode: Mode::Scrut, ..p });
                            self.live.pop();
                            self.caf_pop();
                        }
                        if raw_binder {
                            let r = self.fresh_reg(p, &[]);
                            let _ = writeln!(self.out, "    movq 7(%r14), {r}");
                            self.cache_put(*bslot, r, true);
                            self.set_known_min(*bslot, None);
                            let [SAlt::Default(body)] = &alts[..] else {
                                panic!("internal: raw binder with alternatives")
                            };
                            self.expr(body, p);
                        } else {
                            if *bslot != UNUSED_SLOT {
                                let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                                self.evict_slot(*bslot);
                                self.mark_slot_safe(*bslot);
                                self.known_kind.insert(*bslot, known_k);
                            }
                            self.alts(alts, *bslot, p, None);
                        }
                        return;
                    }
                    SExpr::Prim(name, args) if !raw_binder && !args.is_empty() => {
                        let known_ref_slot = match &args[0] {
                            Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(REF)) => Some(*s),
                            _ => None,
                        };
                        if let Some(mv_slot) = known_ref_slot {
                            let non_alloc = |a: &Atom| {
                                !is_raw(a)
                                    && match a {
                                        Atom::Lit(l) => is_static_slit(l),
                                        _ => true,
                                    }
                            };
                            if name == "readMutVar#" && args.len() == 2 {
                                if let Some(SAlt::Con(c, slots, body)) = alts.first() {
                                    if c == "Builtin.(,)" && slots.len() == 2 {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        if !uses.contains(bslot) {
                                            let skip_state = slots[0] == UNUSED_SLOT
                                                || self.state_slot_unused(slots[0], body, Some((mv_slot, REF)), p);
                                            let mv_reg = if let Some(r) = self.cached(mv_slot) {
                                                r
                                            } else {
                                                self.load(&args[0], p, "%rax");
                                                "%rax"
                                            };
                                            if !skip_state {
                                                self.evict_slot(slots[0]);
                                                if p.mode == Mode::Tail && !expr_contains_jump(body) {
                                                    self.known_kind.insert(slots[0], KnownVal::Zero);
                                                } else {
                                                    let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                    self.mark_slot_safe(slots[0]);
                                                    self.known_kind.remove(&slots[0]);
                                                }
                                            }
                                            if slots[1] != UNUSED_SLOT {
                                                let defer_val = p.mode == Mode::Tail
                                                    && match body {
                                                        SExpr::Case(inner_scrut, inner_bslot, inner_alts) => {
                                                            if let SExpr::Prim(pname, pargs) = inner_scrut.as_ref() {
                                                                let inner_raw = *inner_bslot != UNUSED_SLOT && *inner_bslot & RAW != 0;
                                                                let op_ok = matches!(int_op(pname), Some(K::Bin(_) | K::Cmp(_)))
                                                                    && pargs.len() == 2
                                                                    && matches!(&pargs[0], Atom::Slot(s) if *s == slots[1])
                                                                    && (is_raw(&pargs[1]) || matches!(self.atom_lit(&pargs[1]), Some(SLit::Int(_))))
                                                                    && (!inner_raw || CACHE_REGS.iter().any(|r| !self.cache.iter().any(|c| c.reg == *r)));
                                                                if op_ok {
                                                                    let mut inner_uses = crate::fx::FxHashSet::default();
                                                                    for a in inner_alts {
                                                                        match a {
                                                                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                                                                self.slot_uses(b, &mut inner_uses);
                                                                            }
                                                                        }
                                                                    }
                                                                    !inner_uses.contains(&slots[1])
                                                                } else {
                                                                    false
                                                                }
                                                            } else {
                                                                false
                                                            }
                                                        }
                                                        _ => false,
                                                    };
                                                let _ = writeln!(self.out, "    movq 7({mv_reg}), %rax");
                                                self.evict_slot(slots[1]);
                                                self.known_kind.remove(&slots[1]);
                                                if defer_val {
                                                    self.deferred_rax_slot = Some(slots[1]);
                                                } else {
                                                    let _ = writeln!(self.out, "    movq %rax, {}(%rbp)", p.slot_off(slots[1]));
                                                    self.mark_slot_safe(slots[1]);
                                                }
                                                self.rax_slot = Some(slots[1]);
                                            }
                                            self.expr(body, p);
                                            return;
                                        }
                                    }
                                }
                            } else if name == "writeMutVar#" && args.len() == 3 && non_alloc(&args[1]) {
                                if let [SAlt::Default(body)] = &alts[..] {
                                    if !matches!(body, SExpr::Fail(_)) {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        let mv_reg = if let Some(r) = self.cached(mv_slot) {
                                            r
                                        } else {
                                            self.load(&args[0], p, "%rax");
                                            "%rax"
                                        };
                                        let val_reg = match &args[1] {
                                            Atom::Slot(vs)
                                                if !self.known_kind.get(vs).is_some_and(KnownVal::is_deferred) =>
                                            {
                                                if let Some(r) = self.cached(*vs) {
                                                    r
                                                } else {
                                                    self.load(&args[1], p, "%rcx");
                                                    "%rcx"
                                                }
                                            }
                                            _ => {
                                                self.load(&args[1], p, "%rcx");
                                                "%rcx"
                                            }
                                        };
                                        let _ = writeln!(self.out, "    movq {val_reg}, 7({mv_reg})");
                                        self.write_barrier(mv_reg, val_reg);
                                        if *bslot != UNUSED_SLOT && uses.contains(bslot) {
                                            let unit_id = self.con_id("Builtin.()");
                                            let unit_lbl = self.nullary_con(unit_id);
                                            self.evict_slot(*bslot);
                                            if p.mode == Mode::Tail && !expr_contains_jump(body) {
                                                self.known_kind.insert(*bslot, KnownVal::StaticCon(unit_lbl));
                                            } else {
                                                let _ = writeln!(self.out, "    leaq {unit_lbl}(%rip), %rcx");
                                                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                                self.mark_slot_safe(*bslot);
                                                self.known_kind.remove(bslot);
                                            }
                                        }
                                        self.expr(body, p);
                                        return;
                                    }
                                }
                            }
                        }
                    }
                    _ => {}
                }
                let sp = Pos { f: p.f, mode: Mode::Scrut, pushed: p.pushed + 1 };
                let size = if p.pushed == 0 { p.f.size_word() } else { 0 };
                let mut post_cache = saved_cache.clone();
                if *bslot != UNUSED_SLOT {
                    post_cache.retain(|c| !same_cache_slot(c.slot, *bslot));
                }
                // Fast paths whose cold slow path lives in `cold_out` so the hot path falls straight through.
                match scrut.as_ref() {
                    SExpr::Atom(a @ (Atom::Slot(_) | Atom::Free(_) | Atom::Global(_))) => {
                        let ready = self.label("ready");
                        let slow_chk = self.label("chk");
                        let eval = self.label("eval");
                        let value = self.label("value");
                        let cont = self.label("k");
                        let non_null_scrut = raw_binder
                            || alts.iter().any(|alt| {
                                matches!(
                                    alt,
                                    SAlt::Con(..) | SAlt::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_), _)
                                )
                            });
                        self.load(a, p, "%r14");
                        // Tagged WHNF pointers (tag 1..7) fall straight through with zero memory loads;
                        // tag 0 catches THUNK, IND, and null (0, e.g. State# token).
                        self.emit("testb $7, %r14b");
                        let _ = writeln!(self.out, "    jz {slow_chk}");
                        self.put_label(&value);
                        let live = self.case_live(alts, *bslot, p);
                        if let Atom::Slot(s) = a {
                            if !live.contains(s) && !live.contains(&ALL_LIVE) {
                                post_cache.retain(|c| !same_cache_slot(c.slot, *s));
                            }
                        }
                        let need_fast_clear = p.mode == Mode::Scrut
                            || !alts.iter().all(|alt| {
                                let body = match alt {
                                    SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => b,
                                };
                                self.expr_gc_free_tail(body)
                            });
                        if need_fast_clear {
                            self.live.push(live.clone());
                            self.caf_push(alts);
                            self.clear_dead(std::slice::from_ref(a), Pos { mode: Mode::Scrut, ..p });
                            self.live.pop();
                            self.caf_pop();
                        }
                        let fast_kind = self.known_kind.clone();
                        // A live scrutinee slot gets the evaluated cell written back, so later uses
                        // (e.g. a strict constructor field after `case x of _ -> C x`) store the
                        // direct cell rather than an `IND` that every later reader must chase.
                        let write_back = match a {
                            Atom::Slot(s) if *s != 0 && s & RAW == 0 && (live.contains(s) || live.contains(&ALL_LIVE)) => Some(*s),
                            _ => None,
                        };
                        let wb_regs: Vec<&'static str> = match write_back {
                            Some(s) => self.cache.iter().filter(|c| c.slot == s).map(|c| c.reg).collect(),
                            None => Vec::new(),
                        };
                        let ind_set = self.label("indset");
                        self.emit_cold(|g| {
                            g.put_label(&slow_chk);
                            if !non_null_scrut {
                                g.emit("testq %r14, %r14");
                                let _ = writeln!(g.out, "    je {value}");
                            }
                            let _ = writeln!(g.out, "    cmpb ${THUNK}, (%r14)");
                            let _ = writeln!(g.out, "    je {eval}");
                            let _ = writeln!(g.out, "    cmpb ${IND}, (%r14)");
                            let _ = writeln!(g.out, "    jne {value}");
                            g.emit("movq 8(%r14), %r14");
                            g.emit("testb $7, %r14b");
                            if let Some(s) = write_back {
                                let _ = writeln!(g.out, "    jnz {ind_set}");
                                let _ = writeln!(g.out, "    jmp {slow_chk}");
                                g.put_label(&ind_set);
                                let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(s));
                                for r in &wb_regs {
                                    let _ = writeln!(g.out, "    movq %r14, {r}");
                                }
                                let _ = writeln!(g.out, "    jmp {value}");
                            } else {
                                let _ = writeln!(g.out, "    jnz {value}");
                                let _ = writeln!(g.out, "    jmp {slow_chk}");
                            }
                            g.put_label(&eval);
                            g.safe_slots = saved_safe;
                            g.save_cache(&saved_cache, p);
                            g.cache.clear();
                            g.known_kind = saved_kind;
                            g.zero_unsafe_slots(p, true);
                            g.emit("subq $8, %rbp");
                            let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                            g.emit("movq %rax, (%rbp)");
                            g.live.push(live);
                            g.caf_push(alts);
                            g.clear_dead(std::slice::from_ref(a), sp);
                            g.live.pop();
                            g.caf_pop();
                            g.emit("jmp hsc_enter_thunk");
                            let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                            g.caf_ret(&cont, alts);
                            g.put_label(&cont);
                            g.emit("addq $8, %rbp");
                            if let Some(s) = write_back {
                                let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(s));
                            }
                            g.reload_cache(&post_cache, p);
                            let _ = writeln!(g.out, "    jmp {ready}");
                        });
                        self.put_label(&ready);
                        self.cache = post_cache;
                        self.safe_slots = saved_safe;
                        self.known_kind = fast_kind;
                        if raw_binder {
                            let reg = self.fresh_reg(p, &[]);
                            let _ = writeln!(self.out, "    movq 7(%r14), {reg}");
                            self.cache_put(*bslot, reg, true);
                            let [SAlt::Default(body)] = &alts[..] else {
                                panic!("internal: raw binder with alternatives")
                            };
                            self.expr(body, p);
                            return;
                        }
                        if *bslot != UNUSED_SLOT {
                            let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                            self.evict_slot(*bslot);
                            self.mark_slot_safe(*bslot);
                            self.known_kind.remove(bslot);
                        }
                        self.alts(alts, *bslot, p, None);
                        return;
                    }
                    SExpr::Prim(name, args) => {
                        if !raw_binder && !args.is_empty() && !is_raw(&args[0]) && !matches!(args[0], Atom::Lit(_)) {
                            let non_alloc = |a: &Atom| {
                                !is_raw(a)
                                    && match a {
                                        Atom::Lit(l) => is_static_slit(l),
                                        _ => true,
                                    }
                            };
                            if name == "readMutVar#" && args.len() == 2 {
                                if let Some(SAlt::Con(c, slots, body)) = alts.first() {
                                    if c == "Builtin.(,)" && slots.len() == 2 {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        if !uses.contains(bslot) {
                                            let body_lbl = self.label("mv_body");
                                            let slow = self.label("slow");
                                            let cont = self.label("k");
                                            let live = self.case_live(alts, *bslot, p);
                                            let pair_tag = self.con_tag("Builtin.(,)") as usize;
                                            let mut fast_kind = saved_kind.clone();
                                            let mv_ref_slot = match args[0] {
                                                Atom::Slot(s) => {
                                                    fast_kind.insert(s, KnownVal::Kind(REF));
                                                    Some(s)
                                                }
                                                _ => None,
                                            };
                                            let skip_state = slots[0] == UNUSED_SLOT
                                                || self.state_slot_unused(slots[0], body, mv_ref_slot.map(|s| (s, REF)), p);
                                            self.load(&args[0], p, "%rax");
                                            self.emit_whnf_tag_check("%rax", &slow);
                                            if !skip_state {
                                                let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                            }
                                            if slots[1] != UNUSED_SLOT {
                                                self.emit("movq 7(%rax), %rax");
                                                let _ = writeln!(self.out, "    movq %rax, {}(%rbp)", p.slot_off(slots[1]));
                                            }
                                            let mut mv_post_cache = saved_cache.clone();
                                            if !skip_state {
                                                mv_post_cache.retain(|c| !same_cache_slot(c.slot, slots[0]));
                                            }
                                            if slots[1] != UNUSED_SLOT {
                                                mv_post_cache.retain(|c| !same_cache_slot(c.slot, slots[1]));
                                            }
                                            self.emit_cold(|g| {
                                                g.put_label(&slow);
                                                g.safe_slots = saved_safe;
                                                g.save_cache(&saved_cache, p);
                                                g.cache.clear();
                                                g.known_kind = saved_kind;
                                                g.zero_unsafe_slots(p, true);
                                                g.emit("subq $8, %rbp");
                                                let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                                                g.emit("movq %rax, (%rbp)");
                                                g.live.push(live.clone());
                                                g.caf_push(alts);
                                                g.slow_only = true;
                                                g.expr(scrut, sp);
                                                g.live.pop();
                                                g.caf_pop();
                                                let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                                                g.caf_ret(&cont, alts);
                                                g.put_label(&cont);
                                                g.emit("addq $8, %rbp");
                                                if let Some(rs) = mv_ref_slot {
                                                    if live.contains(&rs) || live.contains(&ALL_LIVE) {
                                                        g.chase_ind_slot(rs, p);
                                                    }
                                                }
                                                g.reload_cache(&mv_post_cache, p);
                                                if !skip_state {
                                                    let _ = writeln!(g.out, "    movq {}(%r14), %rcx", 8 - pair_tag);
                                                    let _ = writeln!(g.out, "    movq %rcx, {}(%rbp)", p.slot_off(slots[0]));
                                                }
                                                if slots[1] != UNUSED_SLOT {
                                                    let _ = writeln!(g.out, "    movq {}(%r14), %rax", 16 - pair_tag);
                                                    let _ = writeln!(g.out, "    movq %rax, {}(%rbp)", p.slot_off(slots[1]));
                                                }
                                                let _ = writeln!(g.out, "    jmp {body_lbl}");
                                            });
                                            self.put_label(&body_lbl);
                                            self.cache = mv_post_cache;
                                            self.safe_slots = saved_safe;
                                            self.known_kind = fast_kind;
                                            if !skip_state {
                                                self.mark_slot_safe(slots[0]);
                                                self.known_kind.remove(&slots[0]);
                                            }
                                            if slots[1] != UNUSED_SLOT {
                                                self.mark_slot_safe(slots[1]);
                                                self.known_kind.remove(&slots[1]);
                                                self.rax_slot = Some(slots[1]);
                                            }
                                            self.expr(body, p);
                                            return;
                                        }
                                    }
                                }
                            } else if name == "writeMutVar#" && args.len() == 3 && non_alloc(&args[1]) {
                                if let [SAlt::Default(body)] = &alts[..] {
                                    if !matches!(body, SExpr::Fail(_)) {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        let write_bslot = *bslot != UNUSED_SLOT && uses.contains(bslot);
                                        let defer_unit = write_bslot && p.mode == Mode::Tail && !expr_contains_jump(body);
                                        let unit_lbl = if write_bslot {
                                            let unit_id = self.con_id("Builtin.()");
                                            Some(self.nullary_con(unit_id))
                                        } else {
                                            None
                                        };
                                        let body_lbl = self.label("mv_body");
                                        let slow = self.label("slow");
                                        let cont = self.label("k");
                                        let live = self.case_live(alts, *bslot, p);
                                        let mut fast_kind = saved_kind.clone();
                                        let mv_ref_slot = match args[0] {
                                            Atom::Slot(s) => {
                                                fast_kind.insert(s, KnownVal::Kind(REF));
                                                Some(s)
                                            }
                                            _ => None,
                                        };
                                        self.load(&args[0], p, "%rax");
                                        self.emit_whnf_tag_check("%rax", &slow);
                                        self.load(&args[1], p, "%rcx");
                                        self.emit("movq %rcx, 7(%rax)");
                                        self.write_barrier("%rax", "%rcx");
                                        if write_bslot && !defer_unit {
                                            let ul = unit_lbl.as_ref().unwrap();
                                            let _ = writeln!(self.out, "    leaq {ul}(%rip), %rcx");
                                            let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                        }
                                        let wm_post_cache = if write_bslot {
                                            post_cache.clone()
                                        } else {
                                            saved_cache.clone()
                                        };
                                        self.emit_cold(|g| {
                                            g.put_label(&slow);
                                            g.safe_slots = saved_safe;
                                            g.save_cache(&saved_cache, p);
                                            g.cache.clear();
                                            g.known_kind = saved_kind;
                                            g.zero_unsafe_slots(p, true);
                                            g.emit("subq $8, %rbp");
                                            let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                                            g.emit("movq %rax, (%rbp)");
                                            g.live.push(live.clone());
                                            g.caf_push(alts);
                                            g.slow_only = true;
                                            g.expr(scrut, sp);
                                            g.live.pop();
                                            g.caf_pop();
                                            let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                                            g.caf_ret(&cont, alts);
                                            g.put_label(&cont);
                                            g.emit("addq $8, %rbp");
                                            if let Some(rs) = mv_ref_slot {
                                                if live.contains(&rs) || live.contains(&ALL_LIVE) {
                                                    g.chase_ind_slot(rs, p);
                                                }
                                            }
                                            g.reload_cache(&wm_post_cache, p);
                                            if write_bslot && !defer_unit {
                                                let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                                            }
                                            let _ = writeln!(g.out, "    jmp {body_lbl}");
                                        });
                                        self.put_label(&body_lbl);
                                        self.cache = wm_post_cache;
                                        self.safe_slots = saved_safe;
                                        self.known_kind = fast_kind;
                                        if write_bslot {
                                            if defer_unit {
                                                self.known_kind.insert(*bslot, KnownVal::StaticCon(unit_lbl.unwrap()));
                                            } else {
                                                self.mark_slot_safe(*bslot);
                                                self.known_kind.remove(bslot);
                                            }
                                        }
                                        self.expr(body, p);
                                        return;
                                    }
                                }
                            } else if name == "takeMVar#" && args.len() == 2 && non_alloc(&args[0]) {
                                if let Some(SAlt::Con(c, slots, body)) = alts.first() {
                                    if c == "Builtin.(,)"
                                        && slots.len() == 2
                                        && (slots[0] == UNUSED_SLOT || slots[0] & RAW == 0)
                                        && (slots[1] == UNUSED_SLOT || slots[1] & RAW == 0)
                                    {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        if !uses.contains(bslot) {
                                            self.flush(p);
                                            self.known_min.clear();
                                            self.zero_unsafe_slots(p, true);
                                            self.load(&args[0], p, "%rsi");
                                            self.rt_call("hsc_take_mvar", p, 1);
                                            let skip_state = slots[0] == UNUSED_SLOT
                                                || self.state_slot_unused(slots[0], body, None, p);
                                            if !skip_state {
                                                let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                self.mark_slot_safe(slots[0]);
                                                self.known_kind.remove(&slots[0]);
                                            }
                                            if slots[1] != UNUSED_SLOT {
                                                let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(slots[1]));
                                                self.mark_slot_safe(slots[1]);
                                                self.known_kind.remove(&slots[1]);
                                            }
                                            self.rax_slot = None;
                                            self.expr(body, p);
                                            return;
                                        }
                                    }
                                }
                            } else if name == "putMVar#" && args.len() == 3 && non_alloc(&args[0]) && non_alloc(&args[1]) {
                                let body_opt = match &alts[..] {
                                    [SAlt::Default(b)] => Some(b),
                                    [SAlt::Con(c, slots, b)] if c == "Builtin.()" && slots.is_empty() => Some(b),
                                    _ => None,
                                };
                                if let Some(body) = body_opt {
                                    if !matches!(body, SExpr::Fail(_)) {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        let write_bslot = *bslot != UNUSED_SLOT && uses.contains(bslot);
                                        let defer_unit = write_bslot && p.mode == Mode::Tail && !expr_contains_jump(body);
                                        let unit_lbl = if write_bslot {
                                            let unit_id = self.con_id("Builtin.()");
                                            Some(self.nullary_con(unit_id))
                                        } else {
                                            None
                                        };
                                        self.flush(p);
                                        self.known_min.clear();
                                        self.zero_unsafe_slots(p, true);
                                        self.load(&args[0], p, "%rsi");
                                        self.load(&args[1], p, "%rdx");
                                        self.rt_call("hsc_put_mvar", p, 2);
                                        if write_bslot {
                                            if defer_unit {
                                                self.known_kind.insert(*bslot, KnownVal::StaticCon(unit_lbl.unwrap()));
                                            } else {
                                                let ul = unit_lbl.as_ref().unwrap();
                                                let _ = writeln!(self.out, "    leaq {ul}(%rip), %rcx");
                                                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                                self.mark_slot_safe(*bslot);
                                                self.known_kind.remove(bslot);
                                            }
                                        }
                                        self.rax_slot = None;
                                        self.expr(body, p);
                                        return;
                                    }
                                }
                            } else if name == "touch#" && args.len() == 2 {
                                if let [SAlt::Default(body)] = &alts[..] {
                                    if !matches!(body, SExpr::Fail(_)) {
                                        let mut uses = crate::fx::FxHashSet::default();
                                        self.slot_uses(body, &mut uses);
                                        let write_bslot = *bslot != UNUSED_SLOT && uses.contains(bslot);
                                        let defer_unit = write_bslot && p.mode == Mode::Tail && !expr_contains_jump(body);
                                        if write_bslot {
                                            let unit_id = self.con_id("Builtin.()");
                                            let unit_lbl = self.nullary_con(unit_id);
                                            self.evict_slot(*bslot);
                                            if defer_unit {
                                                self.known_kind.insert(*bslot, KnownVal::StaticCon(unit_lbl));
                                            } else {
                                                let _ = writeln!(self.out, "    leaq {unit_lbl}(%rip), %rcx");
                                                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                                self.mark_slot_safe(*bslot);
                                                self.known_kind.remove(bslot);
                                            }
                                        }
                                        self.expr(body, p);
                                        return;
                                    }
                                }
                            } else if let Some(op) = name.strip_prefix("read").and_then(bytes_elem_ops) {
                                let base_lit_addr = op.on_addr && matches!(args[0], Atom::Lit(SLit::Addr(_)));
                                if args.len() == 3
                                    && (!matches!(args[0], Atom::Lit(_)) || base_lit_addr)
                                    && !is_raw(&args[0])
                                    && !matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                                {
                                    if let Some(SAlt::Con(c, slots, body)) = alts.first() {
                                        if c == "Builtin.(,)" && slots.len() == 2 {
                                            let mut uses = crate::fx::FxHashSet::default();
                                            self.slot_uses(body, &mut uses);
                                            if !uses.contains(bslot) {
                                                let base_kind = op.base_kind();
                                                let arr_known = base_lit_addr
                                                    || matches!(
                                                        &args[0],
                                                        Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(base_kind))
                                                    );
                                                let idx_known = is_raw(&args[1])
                                                    || matches!(args[1], Atom::Lit(_))
                                                    || matches!(
                                                        &args[1],
                                                        Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(INT))
                                                    );
                                                let slow_used = !arr_known || !idx_known;
                                                let mut fast_kind = saved_kind.clone();
                                                let arr_slot = match args[0] {
                                                    Atom::Slot(s) => {
                                                        fast_kind.insert(s, KnownVal::Kind(base_kind));
                                                        Some(s)
                                                    }
                                                    _ => None,
                                                };
                                                let idx_slot = match args[1] {
                                                    Atom::Slot(s) if s & RAW == 0 && Some(s) != arr_slot => {
                                                        fast_kind.insert(s, KnownVal::Kind(INT));
                                                        Some(s)
                                                    }
                                                    _ => None,
                                                };
                                                let body_lbl = if slow_used { Some(self.label("ba_body")) } else { None };
                                                let slow = if slow_used { Some(self.label("slow")) } else { None };
                                                let pair_tag = self.con_tag("Builtin.(,)") as usize;
                                                let mut rax_has_arr = false;
                                                if !arr_known {
                                                    let sl = slow.as_ref().unwrap();
                                                    self.load(&args[0], p, "%rax");
                                                    if base_kind == ADDR {
                                                        self.emit_tag1_kind_check("%rax", ADDR, sl, sl);
                                                    } else {
                                                        self.emit_whnf_tag_check("%rax", sl);
                                                    }
                                                    rax_has_arr = true;
                                                }
                                                if !idx_known {
                                                    let sl = slow.as_ref().unwrap();
                                                    self.load(&args[1], p, "%rax");
                                                    self.emit_whnf_tag_check("%rax", sl);
                                                    rax_has_arr = false;
                                                }
                                                let skip_state = slots[0] == UNUSED_SLOT
                                                    || self.state_slot_unused(
                                                        slots[0],
                                                        body,
                                                        arr_slot.map(|s| (s, base_kind)),
                                                        p,
                                                    );
                                                let val_slot = slots[1];
                                                let val_is_raw = val_slot != UNUSED_SLOT && val_slot & RAW != 0;
                                                let mut read_post_cache = saved_cache.clone();
                                                if !skip_state {
                                                    read_post_cache.retain(|c| !same_cache_slot(c.slot, slots[0]));
                                                }
                                                if val_slot != UNUSED_SLOT {
                                                    read_post_cache.retain(|c| !same_cache_slot(c.slot, val_slot));
                                                }
                                                let idx_cached = match &args[1] {
                                                    Atom::Slot(s) if *s & RAW != 0 => self.cached(*s),
                                                    _ => None,
                                                };
                                                let direct_reg = if val_is_raw {
                                                    if !slow_used {
                                                        let defer_state = !skip_state
                                                            && p.mode == Mode::Tail
                                                            && !expr_contains_jump(body);
                                                        if !skip_state && !defer_state {
                                                            let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                            self.evict_slot(slots[0]);
                                                        } else if defer_state {
                                                            self.evict_slot(slots[0]);
                                                        }
                                                        let idx_str = if let Some(r) = idx_cached {
                                                            r
                                                        } else {
                                                            self.operand(&args[1], p, "%rdx");
                                                            "%rdx"
                                                        };
                                                        let arr_cached = arr_slot.and_then(|s| self.cached(s));
                                                        self.evict_slot(val_slot);
                                                        let reg = if let (Atom::Slot(is), Some(r)) = (&args[1], idx_cached) {
                                                            if !self.raw_live(*is, body, p) {
                                                                self.evict_slot(*is);
                                                                r
                                                            } else if let Some(ar) = arr_cached {
                                                                self.fresh_reg(p, &[r, ar])
                                                            } else {
                                                                self.fresh_reg(p, &[r])
                                                            }
                                                        } else if let Some(ar) = arr_cached {
                                                            self.fresh_reg(p, &[ar])
                                                        } else {
                                                            self.fresh_reg(p, &[])
                                                        };
                                                        if op.on_addr {
                                                            if !rax_has_arr {
                                                                self.load(&args[0], p, "%rax");
                                                            }
                                                            self.emit_resolve_addr_rax();
                                                            op.emit_load(self, idx_str, reg);
                                                        } else {
                                                            let arr_reg = if rax_has_arr {
                                                                "%rax"
                                                            } else if let Some(ar) = arr_slot.and_then(|s| self.cached(s)) {
                                                                ar
                                                            } else {
                                                                self.load(&args[0], p, "%rax");
                                                                "%rax"
                                                            };
                                                            op.emit_load_from(self, arr_reg, idx_str, reg);
                                                        }
                                                        self.cache_put(val_slot, reg, true);
                                                        self.known_kind = fast_kind;
                                                        if defer_state {
                                                            self.known_kind.insert(slots[0], KnownVal::Zero);
                                                        } else if !skip_state {
                                                            self.mark_slot_safe(slots[0]);
                                                            self.known_kind.remove(&slots[0]);
                                                        }
                                                        self.expr(body, p);
                                                        return;
                                                    } else {
                                                        let reg = CACHE_REGS
                                                            .iter()
                                                            .copied()
                                                            .find(|r| !read_post_cache.iter().any(|c| c.reg == *r));
                                                        if !skip_state {
                                                            let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                        }
                                                        let idx_str = if let Some(r) = idx_cached {
                                                            r
                                                        } else {
                                                            self.operand(&args[1], p, "%rdx");
                                                            "%rdx"
                                                        };
                                                        if !rax_has_arr {
                                                            self.load(&args[0], p, "%rax");
                                                        }
                                                        if op.on_addr {
                                                            self.emit_resolve_addr_rax();
                                                        }
                                                        if let Some(reg) = reg {
                                                            op.emit_load(self, idx_str, reg);
                                                        } else {
                                                            let val_idx = raw_idx(val_slot);
                                                            self.xmm_shadow.retain(|&(s, _)| raw_idx(s) != val_idx);
                                                            op.emit_load(self, idx_str, "%rcx");
                                                            let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(val_slot));
                                                        }
                                                        reg
                                                    }
                                                } else if val_slot != UNUSED_SLOT {
                                                    if op.val_kind == CHAR && op.width == 1 {
                                                        // 1-byte Char always fits in static `hsc_charlike` (0..255): zero allocation.
                                                        self.uses_charlike = true;
                                                        let idx_str = if let Some(r) = idx_cached {
                                                            r
                                                        } else {
                                                            self.operand(&args[1], p, "%rdx");
                                                            "%rdx"
                                                        };
                                                        if !rax_has_arr {
                                                            self.load(&args[0], p, "%rax");
                                                        }
                                                        if op.on_addr {
                                                            self.emit_resolve_addr_rax();
                                                        }
                                                        op.emit_load(self, idx_str, "%rcx");
                                                        self.emit("shlq $4, %rcx");
                                                        self.emit("leaq hsc_charlike+1(%rip), %r14");
                                                        self.emit("addq %rcx, %r14");
                                                    } else if op.val_kind == INT && op.width == 1 {
                                                        // 1-byte Word8 (0..255) / Int8 (-128..127) always fits in static `hsc_intlike`: zero allocation.
                                                        self.uses_intlike = true;
                                                        let idx_str = if let Some(r) = idx_cached {
                                                            r
                                                        } else {
                                                            self.operand(&args[1], p, "%rdx");
                                                            "%rdx"
                                                        };
                                                        if !rax_has_arr {
                                                            self.load(&args[0], p, "%rax");
                                                        }
                                                        if op.on_addr {
                                                            self.emit_resolve_addr_rax();
                                                        }
                                                        op.emit_load(self, idx_str, "%rcx");
                                                        self.emit(&format!("addq ${}, %rcx", -INTLIKE_LO));
                                                        self.emit("shlq $4, %rcx");
                                                        self.emit("leaq hsc_intlike+1(%rip), %r14");
                                                        self.emit("addq %rcx, %r14");
                                                    } else {
                                                        // Boxed result: allocate only the 2-word INT/CHAR cell, skipping the 3-word pair.
                                                        self.alloc(2, p);
                                                        self.emit("movq %rax, %r14");
                                                        let idx_str = if let Some(r) = idx_cached {
                                                            r
                                                        } else {
                                                            self.operand(&args[1], p, "%rdx");
                                                            "%rdx"
                                                        };
                                                        self.load(&args[0], p, "%rax");
                                                        if op.on_addr {
                                                            self.emit_resolve_addr_rax();
                                                        }
                                                        op.emit_load(self, idx_str, "%rcx");
                                                        self.emit(&format!("movq ${}, (%r14)", header(op.val_kind, 1, 0)));
                                                        self.emit("movq %rcx, 8(%r14)");
                                                        self.emit("incq %r14");
                                                    }
                                                    if !skip_state {
                                                        let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                    }
                                                    let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(val_slot));
                                                    None
                                                } else {
                                                    if !skip_state {
                                                        let _ = writeln!(self.out, "    movq $0, {}(%rbp)", p.slot_off(slots[0]));
                                                    }
                                                    None
                                                };
                                                if slow_used {
                                                    let slow = slow.unwrap();
                                                    let body_lbl = body_lbl.unwrap();
                                                    let cont = self.label("k");
                                                    let live = self.case_live(alts, *bslot, p);
                                                    self.emit_cold(|g| {
                                                        g.put_label(&slow);
                                                        g.safe_slots = saved_safe;
                                                        g.save_cache(&saved_cache, p);
                                                        g.cache.clear();
                                                        g.known_kind = saved_kind;
                                                        g.zero_unsafe_slots(p, true);
                                                        g.emit("subq $8, %rbp");
                                                        let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                                                        g.emit("movq %rax, (%rbp)");
                                                        g.live.push(live.clone());
                                                        g.caf_push(alts);
                                                        g.slow_only = true;
                                                        g.expr(scrut, sp);
                                                        g.live.pop();
                                                        g.caf_pop();
                                                        let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                                                        g.caf_ret(&cont, alts);
                                                        g.put_label(&cont);
                                                        g.emit("addq $8, %rbp");
                                                        if let Some(aslot) = arr_slot {
                                                            if live.contains(&aslot) || live.contains(&ALL_LIVE) {
                                                                g.chase_ind_slot(aslot, p);
                                                            }
                                                        }
                                                        if let Some(islot) = idx_slot {
                                                            if live.contains(&islot) || live.contains(&ALL_LIVE) {
                                                                g.chase_ind_slot(islot, p);
                                                            }
                                                        }
                                                        g.reload_cache(&read_post_cache, p);
                                                        if !skip_state {
                                                            let _ = writeln!(g.out, "    movq {}(%r14), %rcx", 8 - pair_tag);
                                                            let _ = writeln!(g.out, "    movq %rcx, {}(%rbp)", p.slot_off(slots[0]));
                                                        }
                                                        if val_is_raw {
                                                            let _ = writeln!(g.out, "    movq {}(%r14), %rax", 16 - pair_tag);
                                                            if let Some(reg) = direct_reg {
                                                                let _ = writeln!(g.out, "    movq 7(%rax), {reg}");
                                                            } else {
                                                                g.emit("movq 7(%rax), %rcx");
                                                                let _ = writeln!(g.out, "    movq %rcx, {}", p.slot(val_slot));
                                                            }
                                                        } else if val_slot != UNUSED_SLOT {
                                                            let _ = writeln!(g.out, "    movq {}(%r14), %rax", 16 - pair_tag);
                                                            let _ = writeln!(g.out, "    movq %rax, {}(%rbp)", p.slot_off(val_slot));
                                                        }
                                                        let _ = writeln!(g.out, "    jmp {body_lbl}");
                                                    });
                                                    self.put_label(&body_lbl);
                                                    self.cache = read_post_cache;
                                                    if let Some(reg) = direct_reg {
                                                        self.cache_put(val_slot, reg, true);
                                                    }
                                                } else {
                                                    if !skip_state {
                                                        self.evict_slot(slots[0]);
                                                    }
                                                    if val_slot != UNUSED_SLOT {
                                                        self.evict_slot(val_slot);
                                                    }
                                                }
                                                self.safe_slots = saved_safe;
                                                self.known_kind = fast_kind;
                                                if !skip_state {
                                                    self.mark_slot_safe(slots[0]);
                                                    self.known_kind.remove(&slots[0]);
                                                }
                                                if val_slot != UNUSED_SLOT && !val_is_raw {
                                                    self.mark_slot_safe(val_slot);
                                                    self.known_kind.insert(val_slot, KnownVal::Kind(op.val_kind));
                                                }
                                                self.expr(body, p);
                                                return;
                                            }
                                        }
                                    }
                                }
                            } else if let Some(op) = name.strip_prefix("write").and_then(bytes_elem_ops) {
                                if args.len() == 4
                                    && !matches!(args[0], Atom::Lit(_))
                                    && !is_raw(&args[0])
                                    && !matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                                    && !matches!(&args[2], Atom::Lit(l) if !op.val_lit_ok(l))
                                {
                                    if let [SAlt::Default(body)] = &alts[..] {
                                        if !matches!(body, SExpr::Fail(_)) {
                                            let mut uses = crate::fx::FxHashSet::default();
                                            self.slot_uses(body, &mut uses);
                                            let write_bslot = *bslot != UNUSED_SLOT && uses.contains(bslot);
                                            let defer_unit =
                                                write_bslot && p.mode == Mode::Tail && !expr_contains_jump(body);
                                            let unit_lbl = if write_bslot {
                                                let unit_id = self.con_id("Builtin.()");
                                                Some(self.nullary_con(unit_id))
                                            } else {
                                                None
                                            };
                                            let base_kind = op.base_kind();
                                            let val_kind = op.val_kind;
                                            let arr_known = matches!(
                                                &args[0],
                                                Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(base_kind))
                                            );
                                            let idx_known = is_raw(&args[1])
                                                || matches!(args[1], Atom::Lit(_))
                                                || matches!(
                                                    &args[1],
                                                    Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(INT))
                                                );
                                            let val_known = is_raw(&args[2])
                                                || matches!(args[2], Atom::Lit(_))
                                                || matches!(
                                                    &args[2],
                                                    Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(val_kind))
                                                );
                                            let slow_used = !arr_known || !idx_known || !val_known;
                                            let mut fast_kind = saved_kind.clone();
                                            let arr_slot = match args[0] {
                                                Atom::Slot(s) => {
                                                    fast_kind.insert(s, KnownVal::Kind(base_kind));
                                                    Some(s)
                                                }
                                                _ => None,
                                            };
                                            let idx_slot = match args[1] {
                                                Atom::Slot(s) if s & RAW == 0 && Some(s) != arr_slot => {
                                                    fast_kind.insert(s, KnownVal::Kind(INT));
                                                    Some(s)
                                                }
                                                _ => None,
                                            };
                                            let val_slot_k = match args[2] {
                                                Atom::Slot(s)
                                                    if s & RAW == 0 && Some(s) != arr_slot && Some(s) != idx_slot =>
                                                {
                                                    fast_kind.insert(s, KnownVal::Kind(val_kind));
                                                    Some(s)
                                                }
                                                _ => None,
                                            };
                                            let body_lbl = if slow_used { Some(self.label("ba_body")) } else { None };
                                            let slow = if slow_used { Some(self.label("slow")) } else { None };
                                            let mut rax_has_arr = false;
                                            if !arr_known {
                                                let sl = slow.as_ref().unwrap();
                                                self.load(&args[0], p, "%rax");
                                                if base_kind == ADDR {
                                                    self.emit_tag1_kind_check("%rax", ADDR, sl, sl);
                                                } else {
                                                    self.emit_whnf_tag_check("%rax", sl);
                                                }
                                                rax_has_arr = true;
                                            }
                                            if !idx_known {
                                                let sl = slow.as_ref().unwrap();
                                                self.load(&args[1], p, "%rax");
                                                self.emit_whnf_tag_check("%rax", sl);
                                                rax_has_arr = false;
                                            }
                                            if !val_known {
                                                let sl = slow.as_ref().unwrap();
                                                self.load(&args[2], p, "%rax");
                                                self.emit_whnf_tag_check("%rax", sl);
                                                rax_has_arr = false;
                                            }
                                            let idx_str = match &args[1] {
                                                Atom::Slot(s) if *s & RAW != 0 => match self.cached(*s) {
                                                    Some(r) => r,
                                                    None => {
                                                        self.operand(&args[1], p, "%rdx");
                                                        "%rdx"
                                                    }
                                                },
                                                _ => {
                                                    self.operand(&args[1], p, "%rdx");
                                                    "%rdx"
                                                }
                                            };
                                            // Resolve base/ADDR into %rax BEFORE loading the value into %rcx
                                            // (ADDR resolution clobbers %rcx, while `operand(..., "%rcx")` preserves %rax/%rdx).
                                            if !rax_has_arr {
                                                self.load(&args[0], p, "%rax");
                                            }
                                            if op.on_addr {
                                                self.emit_resolve_addr_rax();
                                            }
                                            let direct_val = if op.store == "movq %rcx" {
                                                match &args[2] {
                                                    Atom::Slot(s) if *s & RAW != 0 => self.cached(*s),
                                                    _ => None,
                                                }
                                            } else {
                                                None
                                            };
                                            if direct_val.is_none() {
                                                self.operand(&args[2], p, "%rcx");
                                            }
                                            let mem = op.mem_expr(idx_str);
                                            if let Some(vr) = direct_val {
                                                self.emit(&format!("movq {vr}, {mem}"));
                                            } else {
                                                self.emit(&format!("{}, {mem}", op.store));
                                            }
                                            if write_bslot && !defer_unit {
                                                let ul = unit_lbl.as_ref().unwrap();
                                                let _ = writeln!(self.out, "    leaq {ul}(%rip), %rcx");
                                                let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                            }
                                            let wb_post_cache = if write_bslot {
                                                post_cache.clone()
                                            } else {
                                                saved_cache.clone()
                                            };
                                            if slow_used {
                                                let slow = slow.unwrap();
                                                let body_lbl = body_lbl.unwrap();
                                                let cont = self.label("k");
                                                let live = self.case_live(alts, *bslot, p);
                                                self.emit_cold(|g| {
                                                    g.put_label(&slow);
                                                    g.safe_slots = saved_safe;
                                                    g.save_cache(&saved_cache, p);
                                                    g.cache.clear();
                                                    g.known_kind = saved_kind;
                                                    g.zero_unsafe_slots(p, true);
                                                    g.emit("subq $8, %rbp");
                                                    let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                                                    g.emit("movq %rax, (%rbp)");
                                                    g.live.push(live.clone());
                                                    g.caf_push(alts);
                                                    g.slow_only = true;
                                                    g.expr(scrut, sp);
                                                    g.live.pop();
                                                    g.caf_pop();
                                                    let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                                                    g.caf_ret(&cont, alts);
                                                    g.put_label(&cont);
                                                    g.emit("addq $8, %rbp");
                                                    for slot_opt in [arr_slot, idx_slot, val_slot_k] {
                                                        if let Some(sl) = slot_opt {
                                                            if live.contains(&sl) || live.contains(&ALL_LIVE) {
                                                                g.chase_ind_slot(sl, p);
                                                            }
                                                        }
                                                    }
                                                    g.reload_cache(&wb_post_cache, p);
                                                    if write_bslot && !defer_unit {
                                                        let _ = writeln!(g.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                                                    }
                                                    let _ = writeln!(g.out, "    jmp {body_lbl}");
                                                });
                                                self.put_label(&body_lbl);
                                                self.cache = wb_post_cache;
                                            } else if write_bslot {
                                                self.evict_slot(*bslot);
                                            }
                                            self.safe_slots = saved_safe;
                                            self.known_kind = fast_kind;
                                            if write_bslot {
                                                if defer_unit {
                                                    self.known_kind.insert(*bslot, KnownVal::StaticCon(unit_lbl.unwrap()));
                                                } else {
                                                    self.mark_slot_safe(*bslot);
                                                    self.known_kind.remove(bslot);
                                                }
                                            }
                                            self.expr(body, p);
                                            return;
                                        }
                                    }
                                }
                            }
                        }
                        if !raw_binder
                            && self.try_fuse_case_prim_extra(
                                scrut,
                                name,
                                args,
                                *bslot,
                                alts,
                                p,
                                sp,
                                size,
                                saved_safe,
                                &saved_cache,
                                &saved_kind,
                                &post_cache,
                            )
                        {
                            return;
                        }
                        let ready = self.label("ready");
                        let slow = self.label("slow");
                        // Empty `fast_done` lets `int_fast_path` fall straight through to `ready`.
                        self.fast_done = Some(String::new());
                        self.raw_dest = raw_binder.then_some(*bslot);
                        self.fast_slow_used = false;
                        self.fast_raw_reg = None;
                        self.fast_checked_slots.clear();
                        self.rax_slot = rax_slot;
                        self.deferred_rax_slot = deferred_rax_slot;
                        let fast = self.int_fast_path(name, args, p, &slow);
                        self.rax_slot = None;
                        self.deferred_rax_slot = None;
                        self.raw_dest = None;
                        self.fast_done = None;
                        if fast {
                            let prim_out_kind = if !raw_binder {
                                if is_ptr_eq_prim(name)
                                    || matches!(
                                        name.as_str(),
                                        "eqAddr#"
                                            | "neAddr#"
                                            | "ltAddr#"
                                            | "leAddr#"
                                            | "gtAddr#"
                                            | "geAddr#"
                                            | "minusAddr#"
                                            | "addr2Int#"
                                            | "sizeofByteArray#"
                                            | "sizeofMutableByteArray#"
                                            | "sizeofArray#"
                                            | "sizeofMutableArray#"
                                            | "sizeofSmallArray#"
                                            | "sizeofSmallMutableArray#"
                                            | "compareByteArrays#"
                                            | "dataToTag#"
                                    )
                                {
                                    Some(INT)
                                } else if matches!(
                                    name.as_str(),
                                    "plusAddr#"
                                        | "nullAddr#"
                                        | "int2Addr#"
                                        | "byteArrayContents#"
                                        | "mutableByteArrayContents#"
                                ) {
                                    Some(ADDR)
                                } else if let Some(op) = name.strip_prefix("index").and_then(bytes_elem_ops) {
                                    Some(op.val_kind)
                                } else {
                                    int_op(name)
                                        .and_then(|k| match k {
                                            K::TagToEnum => None,
                                            K::Chr => Some(CHAR),
                                            _ => Some(INT),
                                        })
                                        .or_else(|| {
                                            double_op(name).map(|d| {
                                                if matches!(d, D::Cmp(_) | D::DoubleToInt) { INT } else { DOUBLE }
                                            })
                                        })
                                }
                            } else {
                                None
                            };
                            let slow_used = self.fast_slow_used;
                            let fast_reg = self.fast_raw_reg.take();
                            let checked_slots = std::mem::take(&mut self.fast_checked_slots);
                            if slow_used {
                                let cont = self.label("k");
                                let live = self.case_live(alts, *bslot, p);
                                self.emit_cold(|g| {
                                    g.put_label(&slow);
                                    g.safe_slots = saved_safe;
                                    if let Some(ds) = deferred_rax_slot {
                                        let _ = writeln!(g.out, "    movq %rax, {}(%rbp)", p.slot_off(ds));
                                        g.mark_slot_safe(ds);
                                    }
                                    g.save_cache(&saved_cache, p);
                                    g.cache.clear();
                                    g.known_kind = saved_kind.clone();
                                    g.zero_unsafe_slots(p, true);
                                    g.emit("subq $8, %rbp");
                                    let _ = writeln!(g.out, "    leaq {cont}(%rip), %rax");
                                    g.emit("movq %rax, (%rbp)");
                                    g.live.push(live.clone());
                                    g.caf_push(alts);
                                    g.slow_only = true;
                                    g.expr(scrut, sp);
                                    g.live.pop();
                                    g.caf_pop();
                                    let _ = writeln!(g.out, "    .quad {}, {}", frame::BODY, size);
                                    g.caf_ret(&cont, alts);
                                    g.put_label(&cont);
                                    g.emit("addq $8, %rbp");
                                    for &(s, _) in &checked_slots {
                                        if s != *bslot && (live.contains(&s) || live.contains(&ALL_LIVE)) {
                                            g.chase_ind_slot(s, p);
                                        }
                                    }
                                    g.reload_cache(&post_cache, p);
                                    if raw_binder {
                                        if let Some(reg) = fast_reg {
                                            let _ = writeln!(g.out, "    movq 7(%r14), {reg}");
                                        } else {
                                            g.emit("movq 7(%r14), %rcx");
                                            let _ = writeln!(g.out, "    movq %rcx, {}(%rbp)", p.slot_off(*bslot));
                                        }
                                    }
                                    let _ = writeln!(g.out, "    jmp {ready}");
                                });
                                self.put_label(&ready);
                                self.cache = post_cache;
                                if let Some(reg) = fast_reg {
                                    self.cache_put(*bslot, reg, true);
                                }
                                self.safe_slots = saved_safe;
                            } else if let Some(reg) = fast_reg {
                                self.cache_put(*bslot, reg, true);
                            } else {
                                self.cache = post_cache;
                                self.safe_slots = saved_safe;
                            }
                            self.known_kind = saved_kind;
                            for &(s, k) in &checked_slots {
                                if s != *bslot {
                                    self.known_kind.insert(s, KnownVal::Kind(k));
                                }
                            }
                            if raw_binder {
                                let [SAlt::Default(body)] = &alts[..] else {
                                    panic!("internal: raw binder with alternatives")
                                };
                                self.expr(body, p);
                                return;
                            }
                            // Fuse `case (x op y) as v of _ -> case writeMutVar# mv v s of _ -> body`
                            // when `mv` is already proven REF: write `%r14` straight into `7(%rax)`
                            // without a spill/reload round-trip through the frame.
                            if *bslot != UNUSED_SLOT {
                                if let [SAlt::Default(SExpr::Case(wscrut, wbslot, walts))] = &alts[..] {
                                    if let (
                                        SExpr::Prim(wname, wargs),
                                        [SAlt::Default(wbody)],
                                    ) = (wscrut.as_ref(), &walts[..])
                                    {
                                        if wname == "writeMutVar#"
                                            && wargs.len() == 3
                                            && !matches!(wbody, SExpr::Fail(_))
                                            && matches!(&wargs[0], Atom::Slot(mv) if self.known_kind.get(mv) == Some(&KnownVal::Kind(REF)))
                                            && matches!(&wargs[1], Atom::Slot(vs) if *vs == *bslot)
                                        {
                                            let mut uses = crate::fx::FxHashSet::default();
                                            self.slot_uses(wbody, &mut uses);
                                            let outer_uses_v = p.mode == Mode::Scrut
                                                && self.live.last().is_none_or(|l| l.contains(bslot) || l.contains(&ALL_LIVE));
                                            if uses.contains(bslot) || outer_uses_v {
                                                let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                                                self.evict_slot(*bslot);
                                                self.mark_slot_safe(*bslot);
                                                if let Some(k) = prim_out_kind {
                                                    self.known_kind.insert(*bslot, KnownVal::Kind(k));
                                                } else {
                                                    self.known_kind.remove(bslot);
                                                }
                                            }
                                            let mv_reg = match &wargs[0] {
                                                Atom::Slot(mv) => self.cached(*mv),
                                                _ => None,
                                            };
                                            let mv_reg = if let Some(r) = mv_reg {
                                                r
                                            } else {
                                                self.load(&wargs[0], p, "%rax");
                                                "%rax"
                                            };
                                            let _ = writeln!(self.out, "    movq %r14, 7({mv_reg})");
                                            self.write_barrier(mv_reg, "%r14");
                                            if *wbslot != UNUSED_SLOT && uses.contains(wbslot) {
                                                let unit_id = self.con_id("Builtin.()");
                                                let unit_lbl = self.nullary_con(unit_id);
                                                self.evict_slot(*wbslot);
                                                if p.mode == Mode::Tail && !expr_contains_jump(wbody) {
                                                    self.known_kind.insert(*wbslot, KnownVal::StaticCon(unit_lbl));
                                                } else {
                                                    let _ = writeln!(self.out, "    leaq {unit_lbl}(%rip), %rcx");
                                                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*wbslot));
                                                    self.mark_slot_safe(*wbslot);
                                                    self.known_kind.remove(wbslot);
                                                }
                                            }
                                            self.expr(wbody, p);
                                            return;
                                        }
                                    }
                                }
                                let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                                self.evict_slot(*bslot);
                                self.mark_slot_safe(*bslot);
                                if let Some(k) = prim_out_kind {
                                    self.known_kind.insert(*bslot, KnownVal::Kind(k));
                                } else {
                                    self.known_kind.remove(bslot);
                                }
                            }
                            self.alts(alts, *bslot, p, None);
                            return;
                        }
                    }
                    _ => {}
                }
                // General case scrutinee (no inline fast path).
                let reused_cont = std::mem::take(&mut self.cont_reused);
                let base_p = if reused_cont { Pos { pushed: p.pushed - 1, ..p } } else { p };
                let sp = Pos { f: p.f, mode: Mode::Scrut, pushed: base_p.pushed + 1 };
                let size = if base_p.pushed == 0 { base_p.f.size_word() } else { 0 };
                let cont = self.label("k");
                // What the alternatives (and, for a nested case, what follows it) still use.
                let live = self.case_live(alts, *bslot, base_p);
                if !self.cache.is_empty() {
                    if matches!(scrut.as_ref(), SExpr::CallWorker(..) | SExpr::App(..))
                        && self.keeps_cache(scrut, sp)
                    {
                        self.live.push(live.clone());
                        self.caf_push(alts);
                        self.flush_live_raws(p);
                        self.live.pop();
                        self.caf_pop();
                    } else {
                        self.flush(p);
                    }
                }
                // The slots not written yet are left out of the frame's liveness mask rather than
                // cleared (a frame of up to 64 words). Only for a scrutinee that writes no slot of
                // this frame itself (a call): the mask is fixed before the scrutinee runs.
                // When the continuation cannot trigger a full-frame GC (`BODY` frame), dead pointer
                // slots can also be omitted from the bitmap directly instead of storing `$0` into
                // the stack frame via `clear_dead`.
                let no_full_gc = base_p.mode == Mode::Tail
                    && base_p.pushed == 0
                    && alts.iter().all(|alt| {
                        let body = match alt {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => b,
                        };
                        self.expr_no_full_gc(body, base_p)
                    });
                let mask = if matches!(scrut.as_ref(), SExpr::App(..) | SExpr::CallWorker(..) | SExpr::Atom(_)) {
                    self.frame_mask(base_p, if no_full_gc { Some(&live) } else { None })
                } else {
                    None
                };
                if mask.is_none() {
                    self.zero_unsafe_slots(p, true);
                }
                // Push the return address (its frame is this body's, above it), or overwrite the
                // immediately-preceding continuation's return-address slot in place.
                if !reused_cont {
                    self.emit("subq $8, %rbp");
                }
                let _ = writeln!(self.out, "    leaq {cont}(%rip), %rax");
                self.emit("movq %rax, (%rbp)");
                self.live.push(live.clone());
                self.caf_push(alts);
                let prev_skip = self.skip_clear_dead;
                if mask.is_some() && no_full_gc {
                    self.skip_clear_dead = true;
                }
                self.expr(scrut, sp);
                self.skip_clear_dead = prev_skip;
                self.live.pop();
                self.caf_pop();
                // The info of the return address: its kind at -16 and the size of the frame above it
                // at -8. Control reaches the label only by a return, never by falling through. A case
                // in a scrutinee (nested) has the outer case's return address above it, not the
                // frame: its own frame is empty (the collector reads the outer one's next).
                if let Some(mask) = mask {
                    let _ = writeln!(self.out, "    .quad {mask}, {}, {}", frame::BODY_MAP, size);
                } else {
                    let _ = writeln!(self.out, "    .quad {}, {}", frame::BODY, size);
                }
                self.caf_ret(&cont, alts);
                self.put_label(&cont);
                let p = base_p;
                if raw_binder && self.returns_raw(scrut) {
                    let [SAlt::Default(body)] = &alts[..] else {
                        panic!("internal: raw binder with alternatives")
                    };
                    // Shortcut A: tail raw binary op returning directly from %r14 (e.g. `a +# b`
                    // after recursive `fib (n - 2)` or `size r`): combine `addq $8, %rbp` with
                    // the frame pop and operate directly into `%r14`.
                    if p.mode == Mode::Tail && self.ret_raw {
                        if let SExpr::Case(bscrut, res, balts) = body {
                            if *res & RAW != 0 {
                                if let (
                                    SExpr::Prim(op_name, op_args),
                                    [SAlt::Default(SExpr::Atom(Atom::Slot(ret_s)))],
                                ) = (bscrut.as_ref(), &balts[..])
                                {
                                    if *ret_s == *res
                                        && op_args.len() == 2
                                        && total_raw_op(op_name, op_args)
                                    {
                                        if let Some(K::Bin(ins)) = int_op(op_name) {
                                            let is_b0 = matches!(&op_args[0], Atom::Slot(s) if *s == *bslot);
                                            let is_b1 = matches!(&op_args[1], Atom::Slot(s) if *s == *bslot);
                                            if is_b0 || is_b1 {
                                                self.cache.clear();
                                                if is_b0 && is_b1 {
                                                    self.emit(&format!("{ins} %r14, %r14"));
                                                } else {
                                                    let other = if is_b0 { &op_args[1] } else { &op_args[0] };
                                                    let swapped_sub = is_b1 && ins == "subq";
                                                    if swapped_sub {
                                                        self.emit("negq %r14");
                                                    }
                                                    let actual_ins = if swapped_sub { "addq" } else { ins };
                                                    match other {
                                                        Atom::Slot(s2) if *s2 & RAW != 0 => {
                                                            let off = p.slot_off(*s2) + 8;
                                                            self.emit(&format!("{actual_ins} {off}(%rbp), %r14"));
                                                        }
                                                        Atom::Lit(SLit::Int(v)) => {
                                                            if i32::try_from(*v).is_ok() {
                                                                if actual_ins == "imulq" {
                                                                    self.emit(&format!("imulq ${v}, %r14, %r14"));
                                                                } else {
                                                                    self.emit(&format!("{actual_ins} ${v}, %r14"));
                                                                }
                                                            } else {
                                                                self.emit(&format!("movabsq ${v}, %rcx"));
                                                                self.emit(&format!("{actual_ins} %rcx, %r14"));
                                                            }
                                                        }
                                                        _ => unreachable!(),
                                                    }
                                                }
                                                let pop_bytes = 8 * (p.f.s as i64 + 1);
                                                let _ = writeln!(self.out, "    addq ${pop_bytes}, %rbp");
                                                self.emit("jmp *(%rbp)");
                                                return;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                let mut p_after = p;
                let mut reuse_cont = false;
                if raw_binder && self.returns_raw(scrut) && p.pushed == 0 {
                    let [SAlt::Default(body)] = &alts[..] else {
                        panic!("internal: raw binder with alternatives")
                    };
                    let mut cur = body;
                    loop {
                        match cur {
                            SExpr::Case(s2, b2, alts2)
                                if *b2 & RAW != 0
                                    && matches!(&alts2[..], [SAlt::Default(_)])
                                    && matches!(
                                        s2.as_ref(),
                                        SExpr::Prim(n, a)
                                            if matches!(int_op(n), Some(K::Bin(_) | K::Un(_)))
                                                && (total_raw_op(n, a)
                                                    || (a.len() == if matches!(int_op(n), Some(K::Un(_))) { 1 } else { 2 }
                                                        && a.iter().all(|x| {
                                                            self.atom_lit(x).is_none_or(|l| matches!(l, SLit::Int(_)))
                                                        })))
                                    ) =>
                            {
                                let [SAlt::Default(next)] = &alts2[..] else { unreachable!() };
                                cur = next;
                            }
                            SExpr::Case(s2, _, _)
                                if matches!(s2.as_ref(), SExpr::CallWorker(..) | SExpr::App(..)) =>
                            {
                                reuse_cont = true;
                                break;
                            }
                            _ => break,
                        }
                    }
                }
                if reuse_cont {
                    p_after = Pos { pushed: 1, ..p };
                    self.cont_reused = true;
                } else {
                    self.emit("addq $8, %rbp");
                }
                self.cache.clear();
                self.known_min.clear();
                self.known_kind = saved_kind;
                if !live.contains(&ALL_LIVE) {
                    self.known_kind.retain(|k, _| live.contains(k));
                }
                if let Some((_r0, _r1)) = self.returns_pair(scrut) {
                    let [SAlt::Con(_, slots, body)] = &alts[..] else {
                        panic!("internal: pair worker case must have single Con alt")
                    };
                    let [s0, s1] = [slots[0], slots[1]];
                    self.known_kind.remove(&s0);
                    self.known_kind.remove(&s1);
                    let mut reg_i = 0usize;
                    if s0 != UNUSED_SLOT {
                        let reg = CACHE_REGS[reg_i];
                        reg_i += 1;
                        let _ = writeln!(self.out, "    movq %r14, {reg}");
                        self.cache_put(s0, reg, true);
                    }
                    if s1 != UNUSED_SLOT {
                        let reg = CACHE_REGS[reg_i];
                        let _ = writeln!(self.out, "    movq %rax, {reg}");
                        self.cache_put(s1, reg, true);
                    }
                    self.expr(body, p);
                    return;
                }
                if raw_binder {
                    let [SAlt::Default(body)] = &alts[..] else {
                        panic!("internal: raw binder with alternatives")
                    };
                    if self.returns_raw(scrut) {
                        // Shortcut B: if `*bslot` is not read before the next call scrutinee (which
                        // will flush live raw registers anyway), store `%r14` directly into its
                        // stack slot so `CACHE_REGS[0]` (`%rsi`) stays free for preparing the call.
                        let mut cur = body;
                        let mut spilled_before_use = false;
                        loop {
                            match cur {
                                SExpr::Case(s2, b2, alts2)
                                    if *b2 & RAW != 0
                                        && matches!(&alts2[..], [SAlt::Default(_)])
                                        && matches!(s2.as_ref(), SExpr::Prim(n, a) if total_raw_op(n, a)) =>
                                {
                                    let SExpr::Prim(_, a) = s2.as_ref() else { unreachable!() };
                                    if a.iter().any(|x| matches!(x, Atom::Slot(sk) if *sk == *bslot)) {
                                        break;
                                    }
                                    let [SAlt::Default(next)] = &alts2[..] else { unreachable!() };
                                    cur = next;
                                }
                                SExpr::Case(s2, _, _)
                                    if matches!(s2.as_ref(), SExpr::CallWorker(..) | SExpr::App(..)) =>
                                {
                                    let s2_uses_b = self
                                        .raw_uses
                                        .get(&(s2.as_ref() as *const SExpr))
                                        .is_none_or(|u| u.binary_search(bslot).is_ok() || u.binary_search(&ALL_LIVE).is_ok());
                                    if !s2_uses_b {
                                        spilled_before_use = true;
                                    }
                                    break;
                                }
                                _ => break,
                            }
                        }
                        if spilled_before_use {
                            if self.raw_live(*bslot, body, p) {
                                let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p_after.slot_off(*bslot));
                            }
                        } else {
                            // A worker returning raw answered the number itself in %r14: keep it in
                            // a cache register so straight-line arithmetic reads it without spilling.
                            let reg = CACHE_REGS[0];
                            let _ = writeln!(self.out, "    movq %r14, {reg}");
                            self.cache_put(*bslot, reg, true);
                        }
                    } else if matches!(scrut.as_ref(), SExpr::Prim(..)) {
                        self.emit("movq 7(%r14), %rcx");
                        let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p_after.slot_off(*bslot));
                    } else {
                        let reg = self.fresh_reg(p_after, &[]);
                        let _ = writeln!(self.out, "    movq 7(%r14), {reg}");
                        self.cache_put(*bslot, reg, true);
                    }
                    self.expr(body, p_after);
                    return;
                }
                if *bslot != UNUSED_SLOT {
                    let _ = writeln!(self.out, "    movq %r14, {}(%rbp)", p.slot_off(*bslot));
                    self.mark_slot_safe(*bslot);
                    self.known_kind.remove(bslot);
                }
                self.alts(alts, *bslot, p, None);
            }
            SExpr::Closure(c) => {
                self.alloc(closure_words(c), p);
                self.fill_closure(c, 0, p);
                if c.arity > 0 {
                    let _ = writeln!(self.out, "    leaq {}(%rax), %r14", c.arity.min(7));
                } else {
                    self.emit("movq %rax, %r14");
                }
                self.ret(p);
            }
            SExpr::Fail(msg) => {
                self.fail(msg, p);
            }
            SExpr::Join(id, params, code, body) => {
                // Every expression ends in a transfer of control, so the join point's code follows
                // the body; jumps reach it in the same frame and mode. Tiny 0-param joins are
                // inlined directly at their jump sites to avoid flushing raw registers.
                let jcount = count_jumps(body, *id);
                let out_lbl = self.register_join(*id, params, code, jcount);
                let join_safe = self.safe_slots;
                let join_cache = self.cache.clone();
                self.expr(body, p);
                if let Some(l) = out_lbl {
                    self.put_label(&l);
                    self.cache.clear();
                    self.safe_slots = self.join_safe_slots(join_safe, &join_cache, *id, params);
                    self.known_kind.clear();
                    self.known_min.clear();
                    if !self.loop_known_kinds.is_empty() {
                        let mut c_uses = crate::fx::FxHashSet::default();
                        self.slot_uses(code, &mut c_uses);
                        for &(s, k) in &self.loop_known_kinds {
                            if c_uses.contains(&s) || c_uses.contains(&ALL_LIVE) {
                                self.known_kind.insert(s, KnownVal::Kind(k));
                            }
                        }
                    }
                    self.expr(code, p);
                }
            }
            SExpr::Jump(id, args) => {
                if args.is_empty() {
                    if let Some(code) = self.inline_joins.get(id).cloned() {
                        self.expr(&code, p);
                        return;
                    }
                }
                let (l, params) = self.joins[id].clone();
                // The parameters are fresh slots that no argument refers to.
                for (a, s) in args.iter().zip(&params) {
                    self.load(a, p, "%rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", p.slot_off(*s));
                }
                let _ = writeln!(self.out, "    jmp {l}");
            }
        }
    }

    /// Emits a binary search over sorted `(val, target_label)` pairs, comparing `reg` (never
    /// `%rcx`, which is scratch for 64-bit immediates) against each pivot and jumping to
    /// `default_lbl` on miss.
    fn emit_lit_bsearch(&mut self, reg: &str, entries: &[(i64, &str)], default_lbl: &str) {
        if entries.len() <= 4 {
            for &(v, lbl) in entries {
                let t = self.src_text(Src::Imm(v), "%rcx");
                self.emit(&format!("cmpq {t}, {reg}"));
                self.emit(&format!("je {lbl}"));
            }
            let _ = writeln!(self.out, "    jmp {default_lbl}");
            return;
        }
        let mid = entries.len() / 2;
        let (v, lbl) = entries[mid];
        let left_lbl = self.label("bs");
        let t = self.src_text(Src::Imm(v), "%rcx");
        self.emit(&format!("cmpq {t}, {reg}"));
        self.emit(&format!("je {lbl}"));
        let _ = writeln!(self.out, "    jl {left_lbl}");
        self.emit_lit_bsearch(reg, &entries[mid + 1..], default_lbl);
        self.put_label(&left_lbl);
        self.emit_lit_bsearch(reg, &entries[..mid], default_lbl);
    }

    /// Returns the `.rodata` label of a compile-time constant expression (safe for PC-relative
    /// `.rodata` lookup tables), or `None` if the expression is not a pure `.rodata` constant.
    fn rodata_static_expr(&mut self, e: &SExpr) -> Option<String> {
        match e {
            SExpr::Atom(Atom::Lit(l @ (SLit::Int(_) | SLit::Char(_) | SLit::Double(_)))) => {
                self.static_literal_label(l)
            }
            SExpr::Con(name, args) if args.is_empty() => {
                let id = self.con_id(name);
                Some(self.nullary_con(id))
            }
            _ => None,
        }
    }

    /// The alternatives of a case: the value is in R1 and in the binder slot `bslot`.
    fn alts(&mut self, alts: &[SAlt], bslot: u32, p: Pos, fast_body: Option<&str>) {
        // Single default alternative: fall straight through without a jump.
        if alts.len() == 1 {
            if let SAlt::Default(body) = &alts[0] {
                if let SExpr::Fail(msg) = body {
                    if bslot != UNUSED_SLOT {
                        let _ = writeln!(self.out, "    movq {}(%rbp), %rax", p.slot_off(bslot));
                        let _ = writeln!(self.out, "    movq %rax, {}(%rbx)", mach::R1);
                    } else {
                        let _ = writeln!(self.out, "    movq %r14, {}(%rbx)", mach::R1);
                    }
                    self.fail(msg, p);
                } else {
                    if let Some(fb) = fast_body {
                        self.put_label(fb);
                    }
                    self.expr(body, p);
                }
                return;
            }
        }
        let labels: Vec<String> = alts.iter().map(|_| self.label("alt")).collect();
        let mut skipped_alts = crate::fx::FxHashSet::default();
        let mut fail_lbl: Option<String> = None;
        let end = alts.iter().position(|a| matches!(a, SAlt::Default(_))).unwrap_or(alts.len());
        let all_int = end >= 8 && alts[..end].iter().all(|a| matches!(a, SAlt::Lit(Lit::Int(_), _)));
        let all_char = !all_int && end >= 8 && alts[..end].iter().all(|a| matches!(a, SAlt::Lit(Lit::Char(_), _)));
        let all_con = !all_int && !all_char && end >= 8 && alts[..end].iter().all(|a| matches!(a, SAlt::Con(..)));
        enum ConGuard {
            Tag(u8),
            Id(String),
        }
        let mut fallthrough_idx: Option<usize> = None;
        let mut other_con_guard: Option<(usize, String, ConGuard, String)> = None;
        let mut r14_untagged = false;
        if all_int || all_char {
            let has_def = end < alts.len();
            let def_lbl = if has_def { labels[end].clone() } else { self.label("fail") };
            if all_char {
                self.emit("movl 7(%r14), %eax");
            } else {
                self.emit("movq 7(%r14), %rax");
            }
            let mut seen = crate::fx::set_with_capacity(end);
            let mut entries: Vec<(i64, usize)> = Vec::with_capacity(end);
            for (idx, a) in alts[..end].iter().enumerate() {
                let v = match a {
                    SAlt::Lit(Lit::Int(i), _) => *i,
                    SAlt::Lit(Lit::Char(c), _) => crate::syntax::lexer::char_code(*c) as i64,
                    _ => unreachable!(),
                };
                if seen.insert(v) {
                    entries.push((v, idx));
                }
            }
            entries.sort_unstable_by_key(|&(v, _)| v);
            // Detect a dense leading range (e.g. `'a'..'z'` in `toSimpleUpperCase`) for O(1)
            // table lookup + single-branch early exit for all values below the table's base.
            let base = entries[0].0;
            let mut prefix_len = 0usize;
            if i32::try_from(base).is_ok() && base.checked_neg().and_then(|n| i32::try_from(n).ok()).is_some() {
                for (i, &(v, _)) in entries.iter().enumerate() {
                    let Some(span_u64) = v
                        .checked_sub(base)
                        .and_then(|d| u64::try_from(d).ok())
                        .and_then(|d| d.checked_add(1))
                    else {
                        break;
                    };
                    if span_u64 > 256 {
                        break;
                    }
                    let count = i + 1;
                    if count >= 8 && span_u64 as usize <= 2 * count {
                        prefix_len = count;
                    }
                }
            }
            if prefix_len >= 8 {
                let span = (entries[prefix_len - 1].0 - base + 1) as usize;
                let rest = &entries[prefix_len..];
                let miss_high = if rest.is_empty() { def_lbl.clone() } else { self.label("rest") };
                let _ = writeln!(self.out, "    cmpq ${base}, %rax");
                let _ = writeln!(self.out, "    jl {def_lbl}");
                if base == 0 {
                    self.emit("movq %rax, %rcx");
                } else {
                    let _ = writeln!(self.out, "    leaq {}(%rax), %rcx", -base);
                }
                let _ = writeln!(self.out, "    cmpq ${span}, %rcx");
                let _ = writeln!(self.out, "    jae {miss_high}");
                let static_vals: Option<Vec<String>> = if p.mode == Mode::Tail && !self.ret_raw && self.ret_pair.is_none() {
                    entries[..prefix_len]
                        .iter()
                        .map(|&(_, idx)| match &alts[idx] {
                            SAlt::Lit(_, body) => self.rodata_static_expr(body),
                            _ => None,
                        })
                        .collect()
                } else {
                    None
                };
                if let Some(vals) = static_vals {
                    let lut = self.label("lut");
                    let mut table = vec!["0".to_string(); span];
                    for (&(v, idx), target) in entries[..prefix_len].iter().zip(vals) {
                        table[(v - base) as usize] = format!("{target} - {lut}");
                        skipped_alts.insert(idx);
                    }
                    self.rodata_tables.push((lut.clone(), table));
                    let _ = writeln!(self.out, "    leaq {lut}(%rip), %rdx");
                    self.emit("movslq (%rdx,%rcx,4), %rcx");
                    if span > prefix_len {
                        self.emit("testq %rcx, %rcx");
                        let _ = writeln!(self.out, "    jz {def_lbl}");
                    }
                    self.emit("leaq (%rdx,%rcx), %r14");
                    self.ret(p);
                } else {
                    let jt = self.label("jt");
                    let jtb = self.label("jtb");
                    let mut table = vec![format!("{def_lbl} - {jtb}"); span];
                    for &(v, idx) in &entries[..prefix_len] {
                        table[(v - base) as usize] = format!("{} - {jtb}", labels[idx]);
                    }
                    self.rodata_tables.push((jt.clone(), table));
                    self.put_label(&jtb);
                    let _ = writeln!(self.out, "    leaq {jt}(%rip), %rdx");
                    self.emit("movslq (%rdx,%rcx,4), %rcx");
                    let _ = writeln!(self.out, "    leaq {jtb}(%rip), %rdx");
                    self.emit("addq %rcx, %rdx");
                    self.emit("jmp *%rdx");
                }
                if !rest.is_empty() {
                    self.put_label(&miss_high);
                    let rest_bsearch: Vec<(i64, &str)> =
                        rest.iter().map(|&(v, idx)| (v, labels[idx].as_str())).collect();
                    self.emit_lit_bsearch("%rax", &rest_bsearch, &def_lbl);
                }
            } else {
                let bsearch: Vec<(i64, &str)> =
                    entries.iter().map(|&(v, idx)| (v, labels[idx].as_str())).collect();
                self.emit_lit_bsearch("%rax", &bsearch, &def_lbl);
            }
            if !has_def {
                fail_lbl = Some(def_lbl);
            }
        } else if all_con {
            let has_def = end < alts.len();
            let def_lbl = if has_def { labels[end].clone() } else { self.label("fail") };
            self.emit("andq $-8, %r14");
            r14_untagged = true;
            if self.unit_mode {
                // Constructor IDs are linker-assigned symbols (`hs_c_*`) in unit mode: emit a
                // compact `.rodata` descriptor and lazily build an O(1) dense jump table once via
                // `hsc_con_switch_init` into a `.bss` pointer slot.
                self.xmm_shadow.clear();
                let sw_ptr = self.label("swptr");
                let sw_desc = self.label("swdesc");
                let sw_init = self.label("swinit");
                let sw_go = self.label("swgo");
                let jtb = self.label("jtb");
                let mut desc = Vec::with_capacity(2 + end * 2);
                desc.push(end.to_string());
                desc.push(format!("{def_lbl} - {jtb}"));
                for (idx, a) in alts[..end].iter().enumerate() {
                    let SAlt::Con(name, _, _) = a else { unreachable!() };
                    desc.push(self.con_id_imm(name));
                    desc.push(format!("{} - {jtb}", labels[idx]));
                }
                self.rodata_tables.push((sw_desc.clone(), desc));
                self.bss_ptrs.push(sw_ptr.clone());
                let _ = writeln!(self.out, "    movq {sw_ptr}(%rip), %rdx");
                self.emit("testq %rdx, %rdx");
                let _ = writeln!(self.out, "    jz {sw_init}");
                self.put_label(&sw_go);
                self.emit("movl 4(%r14), %eax");
                self.emit("subl 0(%rdx), %eax");
                self.emit("cmpl 4(%rdx), %eax");
                let _ = writeln!(self.out, "    jae {def_lbl}");
                self.emit("movslq 8(%rdx,%rax,4), %rcx");
                self.put_label(&jtb);
                let _ = writeln!(self.out, "    leaq {jtb}(%rip), %rdx");
                self.emit("addq %rcx, %rdx");
                self.emit("jmp *%rdx");
                self.emit_cold(|g| {
                    g.put_label(&sw_init);
                    g.emit("pushq %rsi");
                    g.emit("pushq %rdi");
                    g.emit("pushq %r8");
                    g.emit("pushq %r9");
                    g.emit("pushq %r10");
                    g.emit("pushq %r11");
                    g.emit("movq %rsp, %r15");
                    g.emit("andq $-16, %rsp");
                    let _ = writeln!(g.out, "    leaq {sw_desc}(%rip), %rdi");
                    let _ = writeln!(g.out, "    leaq {sw_ptr}(%rip), %rsi");
                    g.emit("call hsc_con_switch_init");
                    g.emit("movq %r15, %rsp");
                    g.emit("popq %r11");
                    g.emit("popq %r10");
                    g.emit("popq %r9");
                    g.emit("popq %r8");
                    g.emit("popq %rdi");
                    g.emit("popq %rsi");
                    g.emit("movq %rax, %rdx");
                    let _ = writeln!(g.out, "    jmp {sw_go}");
                });
            } else {
                let mut seen = crate::fx::set_with_capacity(end);
                let mut entries: Vec<(u32, usize)> = Vec::with_capacity(end);
                for (idx, a) in alts[..end].iter().enumerate() {
                    let SAlt::Con(name, _, _) = a else { unreachable!() };
                    let id = self.con_id(name);
                    if seen.insert(id) {
                        entries.push((id, idx));
                    }
                }
                entries.sort_unstable_by_key(|&(id, _)| id);
                let min_id = entries[0].0;
                let max_id = entries.last().unwrap().0;
                let span = (max_id - min_id) as usize + 1;
                self.emit("movl 4(%r14), %eax");
                if span <= 512 && span <= 4 * entries.len() {
                    if min_id != 0 {
                        let _ = writeln!(self.out, "    subl ${min_id}, %eax");
                    }
                    let _ = writeln!(self.out, "    cmpl ${span}, %eax");
                    let _ = writeln!(self.out, "    jae {def_lbl}");
                    let static_vals: Option<Vec<String>> = if fast_body.is_none()
                        && p.mode == Mode::Tail
                        && !self.ret_raw
                        && self.ret_pair.is_none()
                    {
                        entries
                            .iter()
                            .map(|&(_, idx)| match &alts[idx] {
                                SAlt::Con(_, slots, body) if slots.is_empty() => self.rodata_static_expr(body),
                                _ => None,
                            })
                            .collect()
                    } else {
                        None
                    };
                    if let Some(vals) = static_vals {
                        let lut = self.label("clut");
                        let mut table = vec!["0".to_string(); span];
                        for (&(id, idx), target) in entries.iter().zip(vals) {
                            table[(id - min_id) as usize] = format!("{target} - {lut}");
                            skipped_alts.insert(idx);
                        }
                        self.rodata_tables.push((lut.clone(), table));
                        let _ = writeln!(self.out, "    leaq {lut}(%rip), %rdx");
                        self.emit("movslq (%rdx,%rax,4), %rcx");
                        if span > entries.len() {
                            self.emit("testq %rcx, %rcx");
                            let _ = writeln!(self.out, "    jz {def_lbl}");
                        }
                        self.emit("leaq (%rdx,%rcx), %r14");
                        self.ret(p);
                    } else {
                        let jt = self.label("cjt");
                        let jtb = self.label("cjtb");
                        let mut table = vec![format!("{def_lbl} - {jtb}"); span];
                        for &(id, idx) in &entries {
                            table[(id - min_id) as usize] = format!("{} - {jtb}", labels[idx]);
                        }
                        self.rodata_tables.push((jt.clone(), table));
                        self.put_label(&jtb);
                        let _ = writeln!(self.out, "    leaq {jt}(%rip), %rdx");
                        self.emit("movslq (%rdx,%rax,4), %rcx");
                        let _ = writeln!(self.out, "    leaq {jtb}(%rip), %rdx");
                        self.emit("addq %rcx, %rdx");
                        self.emit("jmp *%rdx");
                    }
                } else {
                    let bsearch: Vec<(i64, &str)> =
                        entries.iter().map(|&(id, idx)| (id as i64, labels[idx].as_str())).collect();
                    self.emit_lit_bsearch("%rax", &bsearch, &def_lbl);
                }
            }
            if !has_def {
                fail_lbl = Some(def_lbl);
            }
        } else if let [SAlt::Con(name, _, _)] = alts {
            // Single-constructor match: invert to `jne fail` (cold) so alt 0 falls straight through.
            let (tag, total) = self.con_tag_info(name);
            if total == 1 {
                // Only constructor of a 1-con ADT (`(,)`, `I#`, `State`, etc.): zero tag check.
                fallthrough_idx = Some(0);
            } else {
                let fl = self.label("fail");
                if total == 2 {
                    let _ = writeln!(self.out, "    testb ${tag}, %r14b");
                    let _ = writeln!(self.out, "    jz {fl}");
                } else if self.con_tag_is_unique(name) {
                    self.emit("movl %r14d, %eax");
                    self.emit("andl $7, %eax");
                    let _ = writeln!(self.out, "    cmpl ${tag}, %eax");
                    let _ = writeln!(self.out, "    jne {fl}");
                } else {
                    self.emit("andq $-8, %r14");
                    r14_untagged = true;
                    let id = self.con_id_imm(name);
                    let _ = writeln!(self.out, "    cmpl ${id}, 4(%r14)");
                    let _ = writeln!(self.out, "    jne {fl}");
                }
                fail_lbl = Some(fl);
                fallthrough_idx = Some(0);
            }
        } else if let [SAlt::Con(name, _, b0), SAlt::Default(b1)] = alts {
            let (tag, total) = self.con_tag_info(name);
            if total == 1 {
                // Only constructor of a 1-con ADT: default is unreachable.
                fallthrough_idx = Some(0);
                skipped_alts.insert(1);
            } else {
                let cold_b0 = fast_body.is_none() && self.is_cold_error(b0) && !self.is_cold_error(b1);
                if total == 2 {
                    let _ = writeln!(self.out, "    testb ${tag}, %r14b");
                    if cold_b0 {
                        let _ = writeln!(self.out, "    jnz {}", labels[0]);
                        fallthrough_idx = Some(1);
                    } else {
                        let _ = writeln!(self.out, "    jz {}", labels[1]);
                        fallthrough_idx = Some(0);
                    }
                } else {
                    if self.con_tag_is_unique(name) {
                        self.emit("movl %r14d, %eax");
                        self.emit("andl $7, %eax");
                        let _ = writeln!(self.out, "    cmpl ${tag}, %eax");
                    } else {
                        self.emit("andq $-8, %r14");
                        r14_untagged = true;
                        let id = self.con_id_imm(name);
                        let _ = writeln!(self.out, "    cmpl ${id}, 4(%r14)");
                    }
                    if cold_b0 {
                        // Alt 0 is a cold error: branch to it so the hot default falls straight through.
                        let _ = writeln!(self.out, "    je {}", labels[0]);
                        fallthrough_idx = Some(1);
                    } else {
                        // Con + Default: invert to `jne default` so alt 0 falls straight through.
                        let _ = writeln!(self.out, "    jne {}", labels[1]);
                        fallthrough_idx = Some(0);
                    }
                }
            }
        } else if let Some((n0, s0, b0, n1, s1, b1)) = match alts {
            [SAlt::Con(n0, s0, b0), SAlt::Con(n1, s1, b1)] => Some((n0, s0, b0, n1, s1, b1)),
            [SAlt::Con(n0, s0, b0), SAlt::Con(n1, s1, b1), SAlt::Default(b2)] if self.is_cold_error(b2) => {
                Some((n0, s0, b0, n1, s1, b1))
            }
            _ => None,
        } {
            if n0 != n1 {
                let hot_idx = if fast_body.is_some() {
                    0
                } else if self.is_cold_error(b0) && !self.is_cold_error(b1) {
                    1
                } else if self.is_cold_error(b1) && !self.is_cold_error(b0) {
                    0
                } else if s1.len() > s0.len() {
                    1
                } else {
                    0
                };
                let other_idx = 1 - hot_idx;
                let (hot_name, other_name) = if hot_idx == 0 { (n0, n1) } else { (n1, n0) };
                let (hot_tag, hot_total) = self.con_tag_info(hot_name);
                let (other_tag, other_total) = self.con_tag_info(other_name);
                if hot_total == 2 && other_total == 2 && hot_tag != other_tag {
                    // Exhaustive 2-con ADT (`[]`/`:`, `Bool`, `Maybe`, `Either`): 1 macro-fused uop, no other guard!
                    let _ = writeln!(self.out, "    testb ${hot_tag}, %r14b");
                    let _ = writeln!(self.out, "    jz {}", labels[other_idx]);
                    fallthrough_idx = Some(hot_idx);
                    if alts.len() == 3 {
                        skipped_alts.insert(2);
                    }
                } else {
                    let chk_other = self.label("conchk");
                    let fail_target = if alts.len() == 3 {
                        labels[2].clone()
                    } else {
                        let fl = self.label("fail");
                        fail_lbl = Some(fl.clone());
                        fl
                    };
                    if self.con_tag_is_unique(hot_name) && self.con_tag_is_unique(other_name) {
                        self.emit("movl %r14d, %eax");
                        self.emit("andl $7, %eax");
                        let _ = writeln!(self.out, "    cmpl ${hot_tag}, %eax");
                        let _ = writeln!(self.out, "    jne {chk_other}");
                        fallthrough_idx = Some(hot_idx);
                        other_con_guard = Some((other_idx, chk_other, ConGuard::Tag(other_tag), fail_target));
                    } else {
                        self.emit("andq $-8, %r14");
                        r14_untagged = true;
                        let hot_id = self.con_id_imm(hot_name);
                        let other_id = self.con_id_imm(other_name);
                        let _ = writeln!(self.out, "    cmpl ${hot_id}, 4(%r14)");
                        let _ = writeln!(self.out, "    jne {chk_other}");
                        fallthrough_idx = Some(hot_idx);
                        other_con_guard = Some((other_idx, chk_other, ConGuard::Id(other_id), fail_target));
                    }
                }
            } else {
                let (tag, total) = self.con_tag_info(n0);
                if total == 1 {
                    fallthrough_idx = Some(0);
                    if alts.len() == 3 {
                        skipped_alts.insert(2);
                    }
                } else {
                    let fail_target = if alts.len() == 3 {
                        labels[2].clone()
                    } else {
                        let fl = self.label("fail");
                        fail_lbl = Some(fl.clone());
                        fl
                    };
                    if total == 2 {
                        let _ = writeln!(self.out, "    testb ${tag}, %r14b");
                        let _ = writeln!(self.out, "    jz {fail_target}");
                    } else if self.con_tag_is_unique(n0) {
                        self.emit("movl %r14d, %eax");
                        self.emit("andl $7, %eax");
                        let _ = writeln!(self.out, "    cmpl ${tag}, %eax");
                        let _ = writeln!(self.out, "    jne {fail_target}");
                    } else {
                        self.emit("andq $-8, %r14");
                        r14_untagged = true;
                        let id = self.con_id_imm(n0);
                        let _ = writeln!(self.out, "    cmpl ${id}, 4(%r14)");
                        let _ = writeln!(self.out, "    jne {fail_target}");
                    }
                    fallthrough_idx = Some(0);
                }
            }
        } else {
            let mut has_default = false;
            let has_lit = alts.iter().any(|a| matches!(a, SAlt::Lit(..)));
            let con_count = alts.iter().filter(|a| matches!(a, SAlt::Con(..))).count();
            let all_con_unique = !has_lit
                && con_count > 0
                && alts.iter().all(|a| match a {
                    SAlt::Con(n, _, _) => self.con_tag_is_unique(n),
                    SAlt::Default(_) => true,
                    _ => false,
                });
            // Check if all constructors of a small ADT (3..=7 cons) are exhaustively matched.
            let exhaustive_unique_last: Option<usize> = if all_con_unique && con_count == alts.len() && con_count <= 7 {
                let mut mask = 0u8;
                let mut total_opt: Option<u32> = None;
                let mut ok = true;
                for a in alts {
                    if let SAlt::Con(n, _, _) = a {
                        let (tag, total) = self.con_tag_info(n);
                        if total as usize != con_count || (mask & (1u8 << tag)) != 0 {
                            ok = false;
                            break;
                        }
                        if let Some(prev) = total_opt {
                            if prev != total {
                                ok = false;
                                break;
                            }
                        } else {
                            total_opt = Some(total);
                        }
                        mask |= 1u8 << tag;
                    }
                }
                if ok { Some(alts.len() - 1) } else { None }
            } else {
                None
            };
            let load_con_tag = !has_lit && !all_con_unique && con_count >= 2;
            if all_con_unique {
                self.emit("movl %r14d, %ecx");
                self.emit("andl $7, %ecx");
            } else if !has_lit && con_count > 0 {
                self.emit("andq $-8, %r14");
                r14_untagged = true;
                if load_con_tag {
                    self.emit("movl 4(%r14), %ecx");
                }
            }
            for (idx, (a, l)) in alts.iter().zip(&labels).enumerate() {
                match a {
                    SAlt::Con(name, _, _) => {
                        if all_con_unique {
                            if exhaustive_unique_last == Some(idx) {
                                fallthrough_idx = Some(idx);
                                has_default = true;
                                break;
                            }
                            let tag = self.con_tag(name);
                            let _ = writeln!(self.out, "    cmpl ${tag}, %ecx");
                            let _ = writeln!(self.out, "    je {l}");
                        } else if has_lit {
                            let next = self.label("con");
                            let id = self.con_id_imm(name);
                            self.emit("movq %r14, %rax");
                            self.emit("andq $-8, %rax");
                            let _ = writeln!(self.out, "    cmpb ${CON}, (%rax)");
                            let _ = writeln!(self.out, "    jne {next}");
                            let _ = writeln!(self.out, "    cmpl ${id}, 4(%rax)");
                            let _ = writeln!(self.out, "    je {l}");
                            self.put_label(&next);
                        } else {
                            let id = self.con_id_imm(name);
                            if load_con_tag {
                                let _ = writeln!(self.out, "    cmpl ${id}, %ecx");
                            } else {
                                let _ = writeln!(self.out, "    cmpl ${id}, 4(%r14)");
                            }
                            let _ = writeln!(self.out, "    je {l}");
                        }
                    }
                    SAlt::Lit(lit @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_)), _) => {
                        // A number or character: its kind and payload are compared inline.
                        let next = self.label("lit");
                        let (kind, payload, cmp) = match lit {
                            Lit::Int(i) => (INT, *i as u64, "cmpq %rcx, 7(%r14)"),
                            Lit::Char(c) => (CHAR, crate::syntax::lexer::char_code(*c) as u64, "cmpl %ecx, 7(%r14)"),
                            Lit::Double(d) => (DOUBLE, d.to_bits(), "cmpq %rcx, 7(%r14)"),
                            _ => unreachable!(),
                        };
                        if con_count > 0 {
                            self.emit_tag1_kind_check("%r14", kind, &next, &next);
                        }
                        let _ = writeln!(self.out, "    movabsq ${payload}, %rcx");
                        self.emit(cmp);
                        let _ = writeln!(self.out, "    je {l}");
                        if con_count > 0 {
                            self.put_label(&next);
                        }
                    }
                    SAlt::Lit(lit, _) => {
                        // The runtime compares the scrutinee with the literal's text (no allocation).
                        self.flush(p);
                        self.zero_unsafe_slots(p, true);
                        let (kind, text) = lit_text(lit);
                        let t = self.string_label(text.as_bytes());
                        let _ = writeln!(self.out, "    movq {}(%rbp), %rsi", p.slot_off(bslot));
                        let _ = writeln!(self.out, "    leaq {t}(%rip), %rdx");
                        let _ = writeln!(self.out, "    movl ${}, %ecx", text.len());
                        let _ = writeln!(self.out, "    movl ${kind}, %r8d");
                        self.rt_call("hsc_lit_matches", p, 4);
                        self.emit("testl %eax, %eax");
                        let _ = writeln!(self.out, "    jnz {l}");
                    }
                    SAlt::Default(_) => {
                        let _ = writeln!(self.out, "    jmp {l}");
                        has_default = true;
                        break;
                    }
                }
            }
            if !has_default {
                let fl = self.label("fail");
                let _ = writeln!(self.out, "    jmp {fl}");
                fail_lbl = Some(fl);
            }
        }
        let alt_cache = self.cache.clone();
        let alt_safe = self.safe_slots;
        let alt_kind = self.known_kind.clone();
        let alt_min = self.known_min.clone();
        if let Some(fl) = fail_lbl {
            let names: Vec<String> = alts
                .iter()
                .map(|a| match a {
                    SAlt::Con(n, _, _) => n.clone(),
                    SAlt::Lit(l, _) => format!("{:?}", l),
                    SAlt::Default(_) => "_".into(),
                })
                .collect();
            let fail_msg = format!("Non-exhaustive patterns in case [{}]", names.join(" | "));
            self.emit_cold(|g| {
                g.safe_slots = alt_safe;
                g.put_label(&fl);
                // Diagnostic: the scrutinee is left in the record for the failure's message.
                if bslot != UNUSED_SLOT {
                    let _ = writeln!(g.out, "    movq {}(%rbp), %rax", p.slot_off(bslot));
                    let _ = writeln!(g.out, "    movq %rax, {}(%rbx)", mach::R1);
                } else {
                    let _ = writeln!(g.out, "    movq %r14, {}(%rbx)", mach::R1);
                }
                g.fail(&fail_msg, p);
            });
        }
        let order: Vec<usize> = if let Some(fi) = fallthrough_idx {
            let mut o = Vec::with_capacity(alts.len());
            o.push(fi);
            o.extend((0..alts.len()).filter(|&i| i != fi));
            o
        } else {
            (0..alts.len()).collect()
        };
        for idx in order {
            if skipped_alts.contains(&idx) {
                continue;
            }
            let a = &alts[idx];
            let l = &labels[idx];
            if let SAlt::Default(SExpr::Fail(msg)) = a {
                self.emit_cold(|g| {
                    g.safe_slots = alt_safe;
                    g.put_label(l);
                    // Diagnostic: a pattern failure leaves the scrutinee in the record.
                    if bslot != UNUSED_SLOT {
                        let _ = writeln!(g.out, "    movq {}(%rbp), %rax", p.slot_off(bslot));
                        let _ = writeln!(g.out, "    movq %rax, {}(%rbx)", mach::R1);
                    } else {
                        let _ = writeln!(g.out, "    movq %r14, {}(%rbx)", mach::R1);
                    }
                    g.fail(msg, p);
                });
                continue;
            }
            let body = match a {
                SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => b,
            };
            let cold = Some(idx) != fallthrough_idx
                && !(idx == 0 && fast_body.is_some())
                && self.is_cold_error(body);
            let emit_alt = |g: &mut Self| {
                g.cache = alt_cache.clone();
                g.safe_slots = alt_safe;
                g.known_kind = alt_kind.clone();
                g.known_min = alt_min.clone();
                if let Some((oidx, ref chk_lbl, ref guard, ref fail_target)) = other_con_guard {
                    if idx == oidx {
                        g.put_label(chk_lbl);
                        match guard {
                            ConGuard::Tag(other_tag) => {
                                let _ = writeln!(g.out, "    cmpl ${other_tag}, %eax");
                            }
                            ConGuard::Id(other_id) => {
                                let _ = writeln!(g.out, "    cmpl ${other_id}, 4(%r14)");
                            }
                        }
                        let _ = writeln!(g.out, "    jne {fail_target}");
                    }
                }
                match a {
                    SAlt::Con(con_name, slots, body) => {
                        g.put_label(l);
                        let con_raw_count = g.con_raw_count(con_name);
                        let boxed_count = slots.len().saturating_sub(con_raw_count);
                        let tag_bias = if r14_untagged { 0 } else { g.con_tag(con_name) as usize };
                        for &s in slots {
                            g.evict_slot(s);
                            // The field is a new value: a bound proved for an earlier value of the
                            // same raw slot (an enclosing case on another constructor) is stale.
                            if s != UNUSED_SLOT {
                                g.set_known_min(s, None);
                            }
                        }
                        g.drop_dead(body, p);
                        for (i, s) in slots.iter().enumerate() {
                            if *s == UNUSED_SLOT {
                                continue;
                            }
                            let field_off = 8 * (i + 1) - tag_bias;
                            if *s & RAW != 0 {
                                if i >= boxed_count {
                                    // Unboxed strict primitive field stored directly as a raw word in CON.
                                    if fast_body.is_none()
                                        && g.raw_live(*s, body, p)
                                        && g.cache.len() + 1 < CACHE_REGS.len()
                                    {
                                        let reg = CACHE_REGS
                                            .iter()
                                            .copied()
                                            .find(|r| g.cache.iter().all(|c| c.reg != *r))
                                            .expect("cache.len() + 1 < CACHE_REGS.len()");
                                        let _ = writeln!(g.out, "    movq {field_off}(%r14), {reg}");
                                        g.cache_put(*s, reg, true);
                                    } else {
                                        let _ = writeln!(g.out, "    movq {field_off}(%r14), %rcx");
                                        let _ = writeln!(g.out, "    movq %rcx, {}", p.slot(*s));
                                        g.evict_slot(*s);
                                    }
                                } else {
                                    // Boxed primitive field (e.g. fused `readIntArray#` pair): unbox word 1.
                                    let _ = writeln!(g.out, "    movq {field_off}(%r14), %rcx");
                                    g.emit("movq 7(%rcx), %rcx");
                                    let _ = writeln!(g.out, "    movq %rcx, {}", p.slot(*s));
                                    g.evict_slot(*s);
                                }
                            } else if fast_body.is_none()
                                && g.raw_live(*s, body, p)
                                && g.cache.len() + 1 < CACHE_REGS.len()
                            {
                                let reg = CACHE_REGS
                                    .iter()
                                    .copied()
                                    .find(|r| g.cache.iter().all(|c| c.reg != *r))
                                    .expect("cache.len() + 1 < CACHE_REGS.len()");
                                let _ = writeln!(g.out, "    movq {field_off}(%r14), {reg}");
                                g.cache_put(*s, reg, true);
                                g.known_kind.remove(s);
                            } else {
                                let _ = writeln!(g.out, "    movq {field_off}(%r14), %rcx");
                                let _ = writeln!(g.out, "    movq %rcx, {}(%rbp)", p.slot_off(*s));
                                g.evict_slot(*s);
                                g.mark_slot_safe(*s);
                                g.known_kind.remove(s);
                            }
                        }
                        if idx == 0 {
                            if let Some(fb) = fast_body {
                                g.put_label(fb);
                            }
                        }
                        g.expr(body, p);
                    }
                    SAlt::Lit(_, body) | SAlt::Default(body) => {
                        g.put_label(l);
                        if idx == 0 {
                            if let Some(fb) = fast_body {
                                g.put_label(fb);
                            }
                        }
                        g.expr(body, p);
                    }
                }
            };
            if cold {
                self.emit_cold(emit_alt);
            } else {
                emit_alt(self);
            }
        }
    }

    /// A pattern-match failure: the runtime builds the exception (with the stack in its state at
    /// this point), and it is raised.
    fn fail(&mut self, msg: &str, p: Pos) {
        self.flush(p);
        self.zero_unsafe_slots(p, false);
        let l = self.string_label(msg.as_bytes());
        let _ = writeln!(self.out, "    leaq {l}(%rip), %rsi");
        let _ = writeln!(self.out, "    movl ${}, %edx", msg.len());
        self.emit_top(p);
        self.emit("jmp hsc_fail_rt");
    }

    /// Loads an atom into a register.
    fn load(&mut self, a: &Atom, p: Pos, reg: &str) {
        match a {
            Atom::Slot(k) if k & RAW != 0 => panic!("internal: raw slot {k:#x} used as a pointer in {}", self.current_name),
            Atom::Slot(k) => {
                if let Some(KnownVal::StaticCon(lbl)) = self.known_kind.get(k) {
                    let _ = writeln!(self.out, "    leaq {lbl}(%rip), {reg}");
                } else if matches!(self.known_kind.get(k), Some(KnownVal::Zero)) {
                    let _ = writeln!(self.out, "    movq $0, {reg}");
                } else if let Some(r) = self.cached(*k) {
                    if r != reg {
                        let _ = writeln!(self.out, "    movq {r}, {reg}");
                    }
                } else {
                    let _ = writeln!(self.out, "    movq {}(%rbp), {reg}", p.slot_off(*k));
                }
            }
            Atom::Free(i) => {
                if !p.f.has_closure {
                    let _ = writeln!(self.out, "    movq {}(%r14), {reg}", 8 * (2 + *i as i64));
                } else {
                    let _ = writeln!(self.out, "    movq {}(%rbp), {reg}", p.slot_off(0));
                    let _ = writeln!(self.out, "    movq {}({reg}), {reg}", 8 * (2 + *i as i64));
                }
            }
            Atom::Global(g) => {
                if let Some(lbl) = self.nullary_globals.get(g) {
                    let _ = writeln!(self.out, "    leaq {lbl}(%rip), {reg}");
                } else {
                    self.emit_load_global(*g, reg);
                }
            }
            Atom::Lit(l) => self.literal(l, p, reg),
        }
    }

    fn static_cell(&mut self, kind: u8, payload: u64) -> String {
        let hdr = header(kind, 1, 0);
        if let Some(lbl) = self.static_cells.get(&(hdr, payload)) {
            return lbl.clone();
        }
        let lbl = self.label("lit");
        self.statics.push((lbl.clone(), hdr, payload.to_string()));
        let tagged = format!("{lbl}+1");
        self.static_cells.insert((hdr, payload), tagged.clone());
        tagged
    }

    fn static_literal_label(&mut self, l: &SLit) -> Option<String> {
        Some(match l {
            SLit::Int(i) => self.static_cell(INT, *i as u64),
            SLit::Char(c) => {
                let code = crate::syntax::lexer::char_code(*c) as u64;
                if code < 256 {
                    self.uses_charlike = true;
                    format!("hsc_charlike+{}", 16 * code + 1)
                } else {
                    self.static_cell(CHAR, code)
                }
            }
            SLit::Double(d) => self.static_cell(DOUBLE, d.to_bits()),
            // An `Integer` that fits in an `Int` is `IS` of it: a static cell for both.
            SLit::Integer(s) => {
                let val = s.parse::<i64>().ok()? as u64;
                let id = self.con_id("GHC.Num.Integer.IS");
                let hdr = header(CON, 1, id as u64);
                if let Some(lbl) = self.static_cells.get(&(hdr, val)) {
                    lbl.clone()
                } else {
                    let small = self.static_cell(INT, val);
                    let lbl = self.label("lit");
                    self.statics.push((lbl.clone(), hdr, small));
                    let tagged = format!("{lbl}+1");
                    self.static_cells.insert((hdr, val), tagged.clone());
                    tagged
                }
            }
            // Short string literals are static lists of static CHAR cells in `.data.rel.ro`,
            // avoiding repeated `hsc_mk_literal` runtime calls and heap allocations in loops.
            SLit::Str(s) if s.len() <= MAX_STATIC_STR_LEN => {
                let nil_id = self.con_id("Builtin.[]");
                let cons_id = self.con_id("Builtin.:");
                let mut cur = self.nullary_con(nil_id);
                for c in s.chars().rev() {
                    let ch = self.static_literal_label(&SLit::Char(c)).expect("char literal is static");
                    cur = self.static_con(cons_id, vec![ch, cur]);
                }
                cur
            }
            // An `Addr#` literal is a static raw address (no array) of its bytes, NUL-terminated,
            // in read-only data, as in GHC: building it at run time cost a copy per evaluation.
            SLit::Addr(s) => {
                let mut bytes = addr_literal_bytes(s);
                bytes.push(0);
                let t = self.string_label(&bytes);
                if let Some(lbl) = self.static_addrs.get(&t) {
                    return Some(lbl.clone());
                }
                let lbl = self.label("addr");
                self.rel_cons.push((lbl.clone(), StaticConHdr::Raw(header(ADDR, 2, 0)), vec!["0".into(), t.clone()]));
                let tagged = format!("{lbl}+1");
                self.static_addrs.insert(t, tagged.clone());
                tagged
            }
            _ => return None,
        })
    }

    fn literal(&mut self, l: &SLit, p: Pos, reg: &str) {
        if let Some(lbl) = self.static_literal_label(l) {
            let _ = writeln!(self.out, "    leaq {lbl}(%rip), {reg}");
            return;
        }
        // Long strings, big integers, fractions and addresses: the runtime builds the object (the
        // call allocates, so the atom is loaded last).
        self.flush(p);
        self.zero_unsafe_slots(p, true);
        let (kind, text) = match l {
            SLit::Str(s) => (0u64, s.clone()),
            SLit::Integer(s) => (1, s.clone()),
            SLit::Frac(s) => (2, s.clone()),
            _ => unreachable!("numbers, characters and addresses are static"),
        };
        let bytes = text.into_bytes();
        let t = self.string_label(&bytes);
        let _ = writeln!(self.out, "    leaq {t}(%rip), %rsi");
        let _ = writeln!(self.out, "    movl ${}, %edx", bytes.len());
        let _ = writeln!(self.out, "    movl ${kind}, %ecx");
        self.rt_call("hsc_mk_literal", p, 3);
        if reg != "%rax" {
            let _ = writeln!(self.out, "    movq %rax, {reg}");
        }
    }

    fn nullary_con(&mut self, id: u32) -> String {
        let tag = self.con_tag(&self.con_names[id as usize]);
        if self.unit_mode {
            let name = self.con_names[id as usize].clone();
            self.unit_nullary_cons.insert(name.clone());
            return format!("{}+{tag}", super::objcache::con0_sym(&name));
        }
        if let Some(label) = self.nullary_cons.get(&id) {
            return label.clone();
        }
        let label = self.label("con");
        // A zero-field object still occupies two words, like every other native object.
        self.statics.push((label.clone(), header(CON, 0, id as u64), "0".into()));
        let tagged = format!("{label}+{tag}");
        self.nullary_cons.insert(id, tagged.clone());
        tagged
    }

    fn con_raw_count(&self, name: &str) -> usize {
        self.con_raw.get(name).copied().unwrap_or(0) as usize
    }

    #[inline]
    fn con_tag_info(&self, name: &str) -> (u8, u32) {
        self.con_tags
            .get(name)
            .copied()
            .unwrap_or_else(|| super::stg::default_con_tag(name))
    }

    #[inline]
    fn con_tag(&self, name: &str) -> u8 {
        self.con_tag_info(name).0
    }

    /// True when the constructor's 3-bit pointer tag uniquely identifies it within its ADT
    /// (i.e. tag is 1..=6, or tag == 7 and the ADT has at most 7 constructors).
    #[inline]
    fn con_tag_is_unique(&self, name: &str) -> bool {
        let (tag, total) = self.con_tag_info(name);
        total != u32::MAX && (tag < 7 || total <= 7)
    }

    fn static_con(&mut self, id: u32, fields: Vec<String>) -> String {
        self.static_con_with_raw(id, 0, fields)
    }

    fn static_con_with_raw(&mut self, id: u32, raw_count: usize, fields: Vec<String>) -> String {
        if fields.is_empty() {
            return self.nullary_con(id);
        }
        let key = (id, fields.clone());
        if let Some(lbl) = self.static_cons.get(&key) {
            return lbl.clone();
        }
        let lbl = self.label("scon");
        let tag = self.con_tag(&self.con_names[id as usize]);
        let hdr = if self.unit_mode && (id as usize) >= super::RTS_CONS.len() {
            let lo32 = CON as u32 | ((fields.len() as u32) << 8) | ((raw_count as u32) << 24);
            let hi_sym = super::objcache::con_sym(&self.con_names[id as usize]);
            StaticConHdr::Sym { lo32, hi_sym }
        } else {
            StaticConHdr::Raw(con_header(fields.len() as u64, raw_count as u64, id as u64))
        };
        self.rel_cons.push((lbl.clone(), hdr, fields));
        let tagged = format!("{lbl}+{tag}");
        self.static_cons.insert(key, tagged.clone());
        tagged
    }

    fn is_static_con_field(
        &self,
        a: &Atom,
        is_raw_field: bool,
        local_static: &HashMap<u32, String>,
    ) -> bool {
        if is_raw_field {
            matches!(a, Atom::Lit(SLit::Int(_) | SLit::Char(_) | SLit::Double(_)))
        } else {
            self.is_static_atom(a, local_static)
        }
    }

    fn static_con_field_word(
        &mut self,
        a: &Atom,
        is_raw_field: bool,
        local_static: &HashMap<u32, String>,
    ) -> Option<String> {
        if is_raw_field {
            match a {
                Atom::Lit(SLit::Int(v)) => Some(format!("{}", *v as u64)),
                Atom::Lit(SLit::Char(ch)) => {
                    Some(format!("{}", crate::syntax::lexer::char_code(*ch) as u64))
                }
                Atom::Lit(SLit::Double(d)) => Some(format!("{}", d.to_bits())),
                _ => None,
            }
        } else {
            self.static_atom_label(a, local_static)
        }
    }

    fn is_static_con_args(
        &self,
        name: &str,
        args: &[Atom],
        local_static: &HashMap<u32, String>,
    ) -> bool {
        let raw_count = self.con_raw_count(name);
        let boxed_count = args.len().saturating_sub(raw_count);
        args.iter()
            .enumerate()
            .all(|(i, a)| self.is_static_con_field(a, i >= boxed_count, local_static))
    }

    fn is_static_atom(&self, a: &Atom, local_static: &HashMap<u32, String>) -> bool {
        match a {
            Atom::Lit(l) => is_static_slit(l),
            Atom::Global(g) => self.nullary_globals.contains_key(g),
            Atom::Slot(s) => {
                local_static.contains_key(s)
                    || matches!(self.known_kind.get(s), Some(KnownVal::StaticCon(_)))
            }
            Atom::Free(_) => false,
        }
    }

    fn static_atom_label(&mut self, a: &Atom, local_static: &HashMap<u32, String>) -> Option<String> {
        match a {
            Atom::Lit(l) => self.static_literal_label(l),
            Atom::Global(g) => self.nullary_globals.get(g).cloned(),
            Atom::Slot(s) => local_static.get(s).cloned().or_else(|| match self.known_kind.get(s) {
                Some(KnownVal::StaticCon(lbl)) => Some(lbl.clone()),
                _ => None,
            }),
            Atom::Free(_) => None,
        }
    }

    fn string_label(&mut self, bytes: &[u8]) -> String {
        if let Some(l) = self.string_pool.get(bytes) {
            return l.clone();
        }
        let l = self.label("str");
        self.strings.push((l.clone(), bytes.to_vec()));
        self.string_pool.insert(bytes.to_vec(), l.clone());
        l
    }

    /// HSC_ALLOC_SITES=1 when compiling: counts each run of this constructor allocation in a
    /// counter of its own (`hsc_site_counts`), reported at exit with HSC_ALLOC_CENSUS. The
    /// counter's `incq` changes the flags: it is emitted where they are not live (after `alloc`).
    /// `how` is "ret" for a constructor the body returns, "let" for one it binds.
    fn count_site(&mut self, how: &str, con: &str) {
        static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        if !*ON.get_or_init(|| std::env::var_os("HSC_ALLOC_SITES").is_some()) {
            return;
        }
        let i = self.sites.len();
        self.sites.push(format!("{} {how} {con}", self.current_name));
        let _ = writeln!(self.out, "    incq hsc_site_counts+{}(%rip)", 8 * i);
    }

    /// HSC_ALLOC_SITES: for the site just counted, also counts the runs that return to an update
    /// frame (a thunk's), in `hsc_site_upd` (uses `%rcx` and the flags).
    fn count_ret_to_update(&mut self, p: Pos) {
        if self.sites.is_empty() || !std::env::var_os("HSC_ALLOC_SITES").is_some() {
            return;
        }
        if p.mode != Mode::Tail || p.pushed != 0 {
            return;
        }
        let i = self.sites.len() - 1;
        let skip = self.label("site");
        let _ = writeln!(self.out, "    leaq hsc_upd_ret(%rip), %rcx\n    cmpq %rcx, {}(%rbp)\n    jne {skip}\n    incq hsc_site_upd+{}(%rip)\n{skip}:", 8 * p.f.s as i64, 8 * i);
    }

    /// Allocates `words` words into %rax. A full heap calls the collector out-of-line in `cold_out`
    /// with the frame as it is, preserving any live `CACHE_REGS` across the cold GC path.
    fn alloc(&mut self, words: usize, p: Pos) {
        // Every object has at least two words (the collector relies on it).
        let words = words.max(2);
        let bytes = 8 * words;
        let gc_lbl = self.label("gc");
        let done_lbl = self.label("gc_done");
        self.emit("movq %r12, %rax");
        let _ = writeln!(self.out, "    addq ${bytes}, %r12");
        self.emit("cmpq %r13, %r12");
        let _ = writeln!(self.out, "    ja {gc_lbl}");
        self.put_label(&done_lbl);
        let cached = self.cache.clone();
        self.emit_cold(|g| {
            g.put_label(&gc_lbl);
            let _ = writeln!(g.out, "    subq ${bytes}, %r12");
            let frameless_raw = p.f.r == 0
                && p.pushed == 0
                && !cached.is_empty()
                && cached.iter().all(|c| c.slot & RAW != 0);
            if frameless_raw {
                // Frameless raw-body closure: push temporary raw spill slots on `%rbp` only on
                // the cold GC path, encoding `k` raw words in `mach::TOP` (`top = (s + k) | (k << 32)`).
                let k = cached.len();
                let _ = writeln!(g.out, "    subq ${}, %rbp", 8 * k);
                for (i, c) in cached.iter().enumerate() {
                    let _ = writeln!(g.out, "    movq {}, {}(%rbp)", c.reg, 8 * i);
                }
                let top: u64 = ((p.f.s as u64) + (k as u64)) | ((k as u64) << 32);
                let _ = writeln!(g.out, "    movl ${words}, %esi");
                let _ = writeln!(g.out, "    movabsq ${top}, %rax");
                g.emit("call hsc_gc_rt");
                g.caf_resume();
                for (i, c) in cached.iter().enumerate() {
                    let _ = writeln!(g.out, "    movq {}(%rbp), {}", 8 * i, c.reg);
                }
                let _ = writeln!(g.out, "    addq ${}, %rbp", 8 * k);
            } else {
                g.save_cache(&cached, p);
                g.zero_unsafe_slots(p, false);
                let _ = writeln!(g.out, "    movl ${words}, %esi");
                g.rt_call("hsc_gc", p, 1);
                g.reload_cache(&cached, p);
            }
            g.emit("movq %r12, %rax");
            let _ = writeln!(g.out, "    addq ${bytes}, %r12");
            let _ = writeln!(g.out, "    jmp {done_lbl}");
        });
    }

    /// Stores an atom into `dst_bytes(%rax)` while filling a fused `Let` allocation block.
    /// Bound slots in `let_offs` resolve directly via `%rax` (zero stack round-trips), and
    /// `local_static` entries load their static label directly.
    fn store_let_atom(
        &mut self,
        a: &Atom,
        dst_bytes: usize,
        let_offs: &[(u32, usize, u8)],
        local_static: &HashMap<u32, String>,
        p: Pos,
    ) {
        if let Atom::Slot(k) = a {
            if let Some(&(_, src_words, src_tag)) = let_offs.iter().find(|&&(s, _, _)| s == *k) {
                let disp = 8 * src_words + src_tag as usize;
                if disp == 0 {
                    let _ = writeln!(self.out, "    movq %rax, {dst_bytes}(%rax)");
                } else {
                    let _ = writeln!(self.out, "    leaq {disp}(%rax), %rdx");
                    let _ = writeln!(self.out, "    movq %rdx, {dst_bytes}(%rax)");
                }
                return;
            }
            if let Some(lbl) = local_static.get(k) {
                let _ = writeln!(self.out, "    leaq {lbl}(%rip), %rdx");
                let _ = writeln!(self.out, "    movq %rdx, {dst_bytes}(%rax)");
                return;
            }
            if *k & RAW != 0 {
                if let Some(r) = self.cached(*k) {
                    let _ = writeln!(self.out, "    movq {r}, {dst_bytes}(%rax)");
                } else {
                    let _ = writeln!(self.out, "    movq {}(%rbp), %rdx", p.slot_off(*k));
                    let _ = writeln!(self.out, "    movq %rdx, {dst_bytes}(%rax)");
                }
                return;
            }
            if !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) {
                if let Some(r) = self.cached(*k) {
                    let _ = writeln!(self.out, "    movq {r}, {dst_bytes}(%rax)");
                    return;
                }
            }
        }
        // Loaded through %rdx so %rax (the allocation block base) survives.
        self.load(a, p, "%rdx");
        let _ = writeln!(self.out, "    movq %rdx, {dst_bytes}(%rax)");
    }

    /// Stores a constructor field (raw unboxed primitive or boxed heap pointer) into `dst_bytes(%rax)`.
    fn store_con_field(
        &mut self,
        a: &Atom,
        is_raw_field: bool,
        dst_bytes: usize,
        let_offs: &[(u32, usize, u8)],
        local_static: &HashMap<u32, String>,
        p: Pos,
    ) {
        if is_raw_field {
            match a {
                Atom::Lit(SLit::Int(v)) => {
                    self.store_imm_at_rax(*v as u64, dst_bytes);
                    return;
                }
                Atom::Lit(SLit::Char(ch)) => {
                    self.store_imm_at_rax(crate::syntax::lexer::char_code(*ch) as u64, dst_bytes);
                    return;
                }
                Atom::Lit(SLit::Double(d)) => {
                    self.store_imm_at_rax(d.to_bits(), dst_bytes);
                    return;
                }
                Atom::Slot(k) if *k & RAW != 0 => {}
                _ => panic!("internal: non-raw atom in raw CON field in {}", self.current_name),
            }
        }
        self.store_let_atom(a, dst_bytes, let_offs, local_static, p);
    }

    /// Fills the closure at word `base` of the block in %rax; its body is generated separately.
    fn fill_closure(&mut self, c: &SClosure, base: usize, p: Pos) {
        let empty = HashMap::default();
        self.fill_closure_let(c, base, &[], &empty, p);
    }

    fn fill_closure_let(
        &mut self,
        c: &SClosure,
        base: usize,
        let_offs: &[(u32, usize, u8)],
        local_static: &HashMap<u32, String>,
        p: Pos,
    ) {
        let code = if self.unit_mode {
            let n = self.next_id();
            format!("hs_b_{}_{n}", self.unit_tag)
        } else {
            self.label("c")
        };
        self.pending.push((code.clone(), c.clone(), format!("{}/closure", self.current_name), RegPtrMode::None));
        let size = (c.captures.len() as u64 + 1).max(1);
        self.count_site(if c.arity > 0 { "fun" } else { "thunk" }, &format!("{}w", size + 1));
        let hdr = if c.arity > 0 {
            closure_header(FUN, size, c.raw_captures as u64, c.arity as u64)
        } else {
            let sel = if Self::selector_match(c).is_some() { SELECTOR_BIT } else { 0 };
            closure_header(THUNK, size, c.raw_captures as u64, 0) | sel
        };
        self.store_imm_at_rax(hdr, 8 * base);
        let _ = writeln!(self.out, "    leaq {code}(%rip), %rcx");
        let _ = writeln!(self.out, "    movq %rcx, {}(%rax)", 8 * (base + 1));
        for (i, cap) in c.captures.iter().enumerate() {
            self.store_let_atom(cap, 8 * (base + 2 + i), let_offs, local_static, p);
        }
    }

    /// `catch# io handler s`: a catch frame (handler) is pushed, then `io` is applied to the state
    /// token. Its normal return pops the frame; an exception unwinds to it.
    fn catch(&mut self, args: &[Atom], p: Pos) {
        self.load(&args[1], p, "%rdx");
        self.load(&args[0], p, "%r14");
        self.load(&args[2], p, "%r8");
        if p.mode == Mode::Tail && p.f.s > 0 {
            let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * p.f.s as i64);
        }
        self.emit("subq $16, %rbp");
        self.emit("leaq hsc_catch_ret(%rip), %rax");
        self.emit("movq %rax, (%rbp)");
        self.emit("movq %rdx, 8(%rbp)");
        self.emit("subq $8, %rbp");
        self.emit("movq %r8, (%rbp)");
        self.emit_apply(1);
    }

    /// A primitive: its arguments are copied into the machine's argument buffer (which the collector
    /// scans), then the runtime runs it; a zero answer raises the pending exception.
    fn prim(&mut self, name: &str, args: &[Atom], p: Pos) {
        if name == "catch#" && args.len() == 3 {
            self.catch(args, p);
            return;
        }
        if name == "putMVar#" && args.len() == 3 {
            let non_alloc = |a: &Atom| {
                !is_raw(a)
                    && match a {
                        Atom::Lit(l) => is_static_slit(l),
                        _ => true,
                    }
            };
            if non_alloc(&args[0]) && non_alloc(&args[1]) {
                let unit_id = self.con_id("Builtin.()");
                let unit_lbl = self.nullary_con(unit_id);
                self.flush(p);
                self.known_min.clear();
                self.zero_unsafe_slots(p, true);
                self.load(&args[0], p, "%rsi");
                self.load(&args[1], p, "%rdx");
                self.rt_call("hsc_put_mvar", p, 2);
                let _ = writeln!(self.out, "    leaq {unit_lbl}(%rip), %r14");
                self.ret(p);
                return;
            }
        }
        let slow = self.label("slow");
        let saved_safe = self.safe_slots;
        // A case scrutinee whose fast path was already emitted in place has only its slow path.
        self.fast_slow_used = false;
        self.fast_raw_reg = None;
        let fast = !std::mem::take(&mut self.slow_only) && self.int_fast_path(name, args, p, &slow);
        if fast {
            if self.fast_slow_used {
                self.emit_cold(|g| {
                    g.safe_slots = saved_safe;
                    g.put_label(&slow);
                    g.emit_prim_rt(name, args, p);
                });
            }
            return;
        }
        self.emit_prim_rt(name, args, p);
    }

    fn emit_prim_rt(&mut self, name: &str, args: &[Atom], p: Pos) {
        self.flush(p);
        self.zero_unsafe_slots(p, true);
        let id = self.prim_id_imm(name);
        for (i, a) in args.iter().enumerate() {
            if let Atom::Slot(k) = a {
                if k & RAW != 0 {
                    // A raw operand is boxed for the runtime (the arguments in the record are roots,
                    // so a collection here keeps those already stored).
                    self.alloc(2, p);
                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(operand_kind(name, i, *k), 1, 0));
                    let _ = writeln!(self.out, "    movq {}(%rbp), %rcx", p.slot_off(*k));
                    self.emit("movq %rcx, 8(%rax)");
                    self.emit("leaq 1(%rax), %rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbx)", mach::ARGS + 8 * i as i64);
                    continue;
                }
            }
            self.load(a, p, "%rdx");
            let _ = writeln!(self.out, "    movq %rdx, {}(%rbx)", mach::ARGS + 8 * i as i64);
        }
        let _ = writeln!(self.out, "    movl ${id}, %esi");
        let _ = writeln!(self.out, "    movl ${}, %edx", args.len());
        self.rt_call("hsc_prim", p, 2);
        self.ret(p);
    }

    /// A `Double#` operation on arguments that are already DOUBLE/INT cells, raw slots, or
    /// literals, computed inline with SSE2; THUNK/IND operands are evaluated natively out-of-line
    /// via `hsc_eval`, falling back to `slow` only on unexpected tags. When `self.raw_dest` is set,
    /// stores the raw unboxed result directly with zero allocation.
    fn double_fast_path(&mut self, k: D, args: &[Atom], p: Pos, slow: &str) -> bool {
        let arity = if matches!(k, D::Bin(_) | D::Cmp(_)) { 2 } else { 1 };
        let in_kind = if k == D::IntToDouble { INT } else { DOUBLE };
        let lit_ok = |l: &SLit| matches!((l, in_kind), (SLit::Double(_), DOUBLE) | (SLit::Int(_), INT));
        if args.len() != arity || args.iter().any(|a| self.atom_lit(a).is_some_and(|l| !lit_ok(l))) {
            return false;
        }
        if args.iter().any(|a| matches!(a, Atom::Slot(s) if *s & RAW != 0 && raw_slot_kind(*s) != in_kind)) {
            return false;
        }
        let dest = self.raw_dest;
        self.xmm_shadow.retain(|&(_, r)| r != "%xmm0");
        if let Some(d) = dest {
            let idx = raw_idx(d);
            self.xmm_shadow.retain(|&(s, _)| raw_idx(s) != idx);
        }
        let same_args = arity == 2 && args[0] == args[1];
        let needs_check = |idx: usize| -> bool {
            if idx == 1 && same_args {
                return false;
            }
            let a = &args[idx];
            !is_raw(a)
                && self.atom_lit(a).is_none()
                && !matches!(a, Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(in_kind)))
        };
        let store_slots = [
            match &args[0] {
                Atom::Slot(s) if *s != 0 && *s & RAW == 0 && !self.known_kind.get(s).is_some_and(KnownVal::is_deferred) => Some(*s),
                _ => None,
            },
            if arity == 2 {
                match &args[1] {
                    Atom::Slot(s) if *s != 0 && *s & RAW == 0 && !self.known_kind.get(s).is_some_and(KnownVal::is_deferred) => Some(*s),
                    _ => None,
                }
            } else {
                None
            },
        ];
        let chk0 = needs_check(0);
        let chk1 = arity == 2 && needs_check(1);
        let cached = self.cache.clone();
        let safe_snap = self.safe_slots;
        let have_xmm_lbl = (arity == 2 && chk0 && chk1 && store_slots[0].is_none())
            .then(|| self.label("have_xmm"));
        let mut rax_arg: Option<usize> = None;
        for idx in 0..arity {
            if !(if idx == 0 { chk0 } else { chk1 }) {
                continue;
            }
            let a = &args[idx];
            let store_slot = store_slots[idx];
            if let Some(s) = store_slot {
                if !self.fast_checked_slots.iter().any(|&(cs, _)| cs == s) {
                    self.fast_checked_slots.push((s, in_kind));
                }
            }
            self.load(a, p, "%rax");
            self.fast_slow_used = true;
            if idx == 0 && have_xmm_lbl.is_some() {
                let eval0 = self.label("opev");
                let got0_cold = self.label("opgotc");
                let eval01 = self.label("opev");
                let got01_cold = self.label("opgotc");
                let have_lbl = have_xmm_lbl.as_ref().unwrap().clone();
                let store1 = store_slots[1];
                self.emit_whnf_tag_check("%rax", &eval0);
                self.emit_cold_eval_operand(
                    &eval0, &got0_cold, slow, "%rax", in_kind, None, false, &cached, safe_snap, p,
                );
                self.emit_cold(|g| {
                    g.safe_slots = safe_snap;
                    g.put_label(&got0_cold);
                    g.emit("movq 7(%rax), %rcx");
                    g.load(&args[1], p, "%rax");
                    g.emit_whnf_tag_check("%rax", &eval01);
                    g.put_label(&got01_cold);
                    g.emit("movq %rcx, %xmm0");
                    g.emit("movsd 7(%rax), %xmm1");
                    let _ = writeln!(g.out, "    jmp {have_lbl}");
                });
                self.emit_cold_eval_operand(
                    &eval01, &got01_cold, slow, "%rax", in_kind, store1, true, &cached, safe_snap, p,
                );
            } else {
                let eval_lbl = self.label("opev");
                let got_lbl = self.label("opgot");
                self.emit_whnf_tag_check("%rax", &eval_lbl);
                self.put_label(&got_lbl);
                self.emit_cold_eval_operand(
                    &eval_lbl, &got_lbl, slow, "%rax", in_kind, store_slot, false, &cached, safe_snap, p,
                );
            }
            rax_arg = Some(idx);
        }
        let rax_holds_arg0 = rax_arg == Some(0);
        let rax_holds_arg1 = rax_arg == Some(1) || (rax_arg == Some(0) && same_args);
        // Load operands into %xmm0 (and %xmm1).
        let load_operands = |g: &mut Self, use_rax0: bool, use_rax1: bool| {
            if k == D::IntToDouble {
                if use_rax0 {
                    g.emit("cvtsi2sdq 7(%rax), %xmm0");
                } else {
                    match &args[0] {
                        Atom::Slot(s) if *s & RAW != 0 => {
                            let src = g.cached(*s).map(str::to_owned).unwrap_or_else(|| p.slot(*s));
                            g.emit(&format!("cvtsi2sdq {src}, %xmm0"));
                        }
                        a if matches!(g.atom_lit(a), Some(SLit::Int(_))) => {
                            let Some(SLit::Int(v)) = g.atom_lit(a).cloned() else { unreachable!() };
                            g.mov_src(Src::Imm(v), "%rcx");
                            g.emit("cvtsi2sdq %rcx, %xmm0");
                        }
                        a => {
                            g.load(a, p, "%rdx");
                            g.emit("cvtsi2sdq 7(%rdx), %xmm0");
                        }
                    }
                }
                return;
            }
            for (i, a) in args.iter().enumerate() {
                let x = if i == 0 { "%xmm0" } else { "%xmm1" };
                if i == 1 && same_args {
                    g.emit("movapd %xmm0, %xmm1");
                    continue;
                }
                let use_rax = if i == 0 { use_rax0 } else { use_rax1 };
                if use_rax {
                    g.emit(&format!("movsd 7(%rax), {x}"));
                } else {
                    match a {
                        Atom::Slot(s) if *s & RAW != 0 => g.load_raw_xmm(a, p, x),
                        a if matches!(g.atom_lit(a), Some(SLit::Double(_))) => g.load_raw_xmm(a, p, x),
                        a => {
                            g.load(a, p, "%rdx");
                            g.emit(&format!("movsd 7(%rdx), {x}"));
                        }
                    }
                }
            }
        };
        let apply_op = |g: &mut Self| match k {
            D::Bin(op) => g.emit(&format!("{op} %xmm1, %xmm0")),
            D::Sqrt => g.emit("sqrtsd %xmm0, %xmm0"),
            D::Negate | D::Abs => {
                g.emit("movq %xmm0, %rcx");
                g.emit(if k == D::Negate { "btcq $63, %rcx" } else { "btrq $63, %rcx" });
                g.emit("movq %rcx, %xmm0");
            }
            D::Cmp(_) | D::IntToDouble | D::DoubleToInt => {}
        };
        load_operands(self, rax_holds_arg0, rax_holds_arg1);
        if let Some(ref lbl) = have_xmm_lbl {
            self.put_label(lbl);
        }
        apply_op(self);
        if let D::Cmp(c) = k {
            let cond = self.emit_dcmp_flags(c);
            if let Some(d) = dest {
                let direct_reg = if !self.fast_slow_used {
                    Some(self.fresh_reg(p, &[]))
                } else {
                    CACHE_REGS.iter().copied().find(|r| !self.cache.iter().any(|c| c.reg == *r))
                };
                if let Some(reg) = direct_reg {
                    self.emit(&format!("set{cond} {}", byte_reg(reg)));
                    self.emit(&format!("movzbl {}, {}", byte_reg(reg), low32(reg)));
                    self.fast_raw_reg = Some(reg);
                } else {
                    self.emit(&format!("set{cond} %cl"));
                    self.emit("movzbl %cl, %ecx");
                    self.emit(&format!("movq %rcx, {}", p.slot(d)));
                }
            } else {
                let (zero, one) = self.bool_cells();
                self.emit(&format!("leaq {zero}(%rip), %r14"));
                self.emit(&format!("leaq {one}(%rip), %rax"));
                self.emit(&format!("cmov{cond}q %rax, %r14"));
            }
            self.fast_ret(p);
            return true;
        }
        if let Some(d) = dest {
            let direct_reg = if !self.fast_slow_used {
                Some(self.fresh_reg(p, &[]))
            } else {
                CACHE_REGS.iter().copied().find(|r| !self.cache.iter().any(|c| c.reg == *r))
            };
            if let Some(reg) = direct_reg {
                if k == D::DoubleToInt {
                    self.emit(&format!("cvttsd2siq %xmm0, {reg}"));
                } else {
                    self.emit(&format!("movq %xmm0, {reg}"));
                }
                self.fast_raw_reg = Some(reg);
            } else if k == D::DoubleToInt {
                self.emit("cvttsd2siq %xmm0, %rcx");
                self.emit(&format!("movq %rcx, {}", p.slot(d)));
            } else {
                self.emit(&format!("movsd %xmm0, {}", p.slot(d)));
            }
            self.fast_ret(p);
            return true;
        }
        let out_kind = if k == D::DoubleToInt { INT } else { DOUBLE };
        let gc_lbl = self.label("gc");
        let done_lbl = self.label("gc_done");
        self.emit("leaq 16(%r12), %rax");
        self.emit("cmpq %r13, %rax");
        let _ = writeln!(self.out, "    ja {gc_lbl}");
        self.put_label(&done_lbl);
        self.emit("movq %r12, %r14");
        self.emit("leaq 16(%r12), %r12");
        self.emit(&format!("movq ${}, (%r14)", header(out_kind, 1, 0)));
        if k == D::DoubleToInt {
            self.emit("cvttsd2siq %xmm0, %rcx");
            self.emit("movq %rcx, 8(%r14)");
        } else {
            self.emit("movsd %xmm0, 8(%r14)");
        }
        self.emit("incq %r14");
        let cached = self.cache.clone();
        let base_top = if p.pushed == 0 { p.f.size_word() } else { 0 };
        let saved_top = (frame::words(base_top) + 1) | ((frame::raw(base_top) + 1) << 32);
        self.emit_cold(|g| {
            g.put_label(&gc_lbl);
            g.save_cache(&cached, p);
            g.zero_unsafe_slots(p, false);
            g.emit("subq $8, %rbp");
            g.emit("movsd %xmm0, (%rbp)");
            g.emit("movl $2, %esi");
            let _ = writeln!(g.out, "    movabsq ${saved_top}, %rax");
            g.emit("call hsc_gc_rt");
                    g.caf_resume();
            g.emit("movsd (%rbp), %xmm0");
            g.emit("addq $8, %rbp");
            g.reload_cache(&cached, p);
            let _ = writeln!(g.out, "    jmp {done_lbl}");
        });
        self.fast_ret(p);
        true
    }

    /// Inline fast path for `reallyUnsafePtrEquality#` / `unsafePtrEquality#`: compares two boxed
    /// pointer atoms directly with `cmpq` without forcing them, allocating, or calling `hsc_prim`.
    fn ptr_eq_fast_path(&mut self, name: &str, args: &[Atom], p: Pos) -> bool {
        if !is_ptr_eq_op(name, args) {
            return false;
        }
        if self.raw_dest.is_some() {
            let mut avoid = Vec::new();
            for a in args {
                if let Atom::Slot(k) = a {
                    if *k & RAW == 0
                        && !self.known_kind.get(k).is_some_and(KnownVal::is_deferred)
                    {
                        if let Some(r) = self.cached(*k) {
                            avoid.push(r);
                        }
                    }
                }
            }
            let reg = self.fresh_reg(p, &avoid);
            self.emit_ptr_eq_cmp(&args[0], &args[1], p);
            self.emit(&format!("sete {}", byte_reg(reg)));
            self.emit(&format!("movzbl {}, {}", byte_reg(reg), low32(reg)));
            self.fast_raw_reg = Some(reg);
        } else {
            self.emit_ptr_eq_cmp(&args[0], &args[1], p);
            let (zero, one) = self.bool_cells();
            self.emit(&format!("leaq {zero}(%rip), %r14"));
            self.emit(&format!("leaq {one}(%rip), %rax"));
            self.emit("cmoveq %rax, %r14");
        }
        self.fast_ret(p);
        true
    }

    /// An `Int#` operation on arguments that are already INT cells, computed inline; otherwise (or
    /// when a division could fault) control goes to `slow`, the runtime's primitive. (Thread
    /// switches wait for a function's entry, see `closure_code`.) Answers whether the fast path
    /// was emitted.
    fn int_fast_path(&mut self, name: &str, args: &[Atom], p: Pos, slow: &str) -> bool {
        self.fast_checked_slots.clear();
        let rax_slot = self.rax_slot.take();
        let deferred_rax = self.deferred_rax_slot.take();
        if self.ptr_eq_fast_path(name, args, p) {
            return true;
        }
        if self.raw_dest.is_none() && self.mutvar_fast_path(name, args, p, slow) {
            return true;
        }
        if self.addr_touch_fast_path(name, args, p, slow) {
            return true;
        }
        if self.bytes_fast_path(name, args, p, slow) {
            return true;
        }
        if self.integer_fast_path(name, args, p, slow) {
            return true;
        }
        if let Some(k) = double_op(name) {
            return self.double_fast_path(k, args, p, slow);
        }
        let Some(k) = int_op(name) else { return false };
        let arity = if matches!(
            k,
            K::Un(_)
                | K::Clz(_)
                | K::Ctz(_)
                | K::PopCnt(_)
                | K::ByteSwap(_)
                | K::Ord
                | K::Id
                | K::Chr
                | K::Narrow(..)
                | K::TagToEnum
        ) { 1 } else { 2 };
        let (in_kind, out_kind) = match k {
            K::CharCmp(_) => (CHAR, INT),
            K::Ord => (CHAR, INT),
            K::Chr => (INT, CHAR),
            _ => (INT, INT),
        };
        let lit_ok = |l: &SLit| matches!((l, in_kind), (SLit::Int(_), INT) | (SLit::Char(_), CHAR));
        if args.len() != arity || args.iter().any(|a| self.atom_lit(a).is_some_and(|l| !lit_ok(l))) {
            return false;
        }
        // A raw destination (a case binder kept unboxed) takes the number itself.
        let dest = self.raw_dest;
        if dest.is_some() && k == K::TagToEnum {
            return false;
        }
        // Boxed operands must already be cells of the operand kind; raw ones are numbers.
        // When an operand is a THUNK or IND (common in unoptimised code and lazy data fields),
        // evaluate it natively out-of-line via `hsc_eval` instead of falling back to `hsc_prim`
        // (which enters Rust, reserves PRIM_SLACK, and runs a nested `hsc_enter_eval`).
        let same_args = arity == 2 && args[0] == args[1];
        let needs_check = |idx: usize| -> bool {
            if idx == 1 && same_args {
                return false;
            }
            let a = &args[idx];
            if is_raw(a) || self.atom_lit(a).is_some() {
                return false;
            }
            !matches!(a, Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(in_kind)))
        };
        let store_slots = [
            match &args[0] {
                Atom::Slot(s)
                    if *s != 0
                        && *s & RAW == 0
                        && deferred_rax != Some(*s)
                        && !self.known_kind.get(s).is_some_and(KnownVal::is_deferred) =>
                {
                    Some(*s)
                }
                _ => None,
            },
            if arity == 2 {
                match &args[1] {
                    Atom::Slot(s)
                        if *s != 0
                            && *s & RAW == 0
                            && !self.known_kind.get(s).is_some_and(KnownVal::is_deferred) =>
                    {
                        Some(*s)
                    }
                    _ => None,
                }
            } else {
                None
            },
        ];
        let chk0 = needs_check(0);
        let chk1 = arity == 2 && needs_check(1);
        let free_cache_reg = CACHE_REGS.iter().copied().find(|r| !self.cache.iter().any(|c| c.reg == *r));
        let has_free_cache_reg = free_cache_reg.is_some();
        let non_slot_eval_ok = matches!(k, K::Cmp(_) | K::CharCmp(_) | K::TagToEnum)
            || (dest.is_none() && (matches!(k, K::Bin(_)) || k == K::Id))
            || (dest.is_some() && !matches!(k, K::Div(_)) && has_free_cache_reg);
        let cold_both_ok = arity == 2
            && chk0
            && chk1
            && store_slots[0].is_none()
            && (matches!(k, K::Cmp(_) | K::CharCmp(_))
                || (dest.is_none() && matches!(k, K::Bin(_)))
                || (dest.is_some() && matches!(k, K::Bin(_) | K::Shift(_)) && has_free_cache_reg));
        let have_ops_lbl = cold_both_ok.then(|| self.label("have_ops"));
        let dest_reg_for_have_ops = if cold_both_ok && dest.is_some() && !matches!(k, K::Cmp(_) | K::CharCmp(_)) {
            free_cache_reg
        } else {
            None
        };
        let cached = self.cache.clone();
        let safe_snap = self.safe_slots;
        let mut rax_arg: Option<usize> = None;
        for idx in 0..arity {
            if !(if idx == 0 { chk0 } else { chk1 }) {
                continue;
            }
            let a = &args[idx];
            if !(idx == 0 && matches!(a, Atom::Slot(s) if rax_slot == Some(*s))) {
                self.load(a, p, "%rax");
            }
            let store_slot = store_slots[idx];
            if let Some(s) = store_slot {
                if !self.fast_checked_slots.iter().any(|&(cs, _)| cs == s) {
                    self.fast_checked_slots.push((s, in_kind));
                }
            }
            let is_last_check = idx == 1 || !chk1;
            let store_target = store_slot.or(match a {
                Atom::Free(i) if *i < STORE_FREE => Some(*i | STORE_FREE),
                _ => None,
            });
            let native_eval = store_target.is_some() || (is_last_check && non_slot_eval_ok);
            self.fast_slow_used = true;
            if idx == 0 && have_ops_lbl.is_some() {
                let eval0 = self.label("opev");
                let got0_cold = self.label("opgotc");
                let eval01 = self.label("opev");
                let got01_cold = self.label("opgotc");
                let have_lbl = have_ops_lbl.as_ref().unwrap().clone();
                let store1 = store_slots[1];
                self.emit_whnf_tag_check("%rax", &eval0);
                self.emit_cold_eval_operand(
                    &eval0, &got0_cold, slow, "%rax", in_kind, None, false, &cached, safe_snap, p,
                );
                self.emit_cold(|g| {
                    g.safe_slots = safe_snap;
                    g.put_label(&got0_cold);
                    g.emit("movq 7(%rax), %rcx");
                    g.load(&args[1], p, "%rax");
                    g.emit_whnf_tag_check("%rax", &eval01);
                    g.put_label(&got01_cold);
                    g.emit("movq 7(%rax), %rdx");
                    if let Some(reg) = dest_reg_for_have_ops {
                        g.emit(&format!("movq %rcx, {reg}"));
                    }
                    let _ = writeln!(g.out, "    jmp {have_lbl}");
                });
                self.emit_cold_eval_operand(
                    &eval01, &got01_cold, slow, "%rax", in_kind, store1, true, &cached, safe_snap, p,
                );
            } else if native_eval {
                let eval_lbl = self.label("opev");
                let got_lbl = self.label("opgot");
                self.emit_whnf_tag_check("%rax", &eval_lbl);
                self.put_label(&got_lbl);
                self.emit_cold_eval_operand(
                    &eval_lbl, &got_lbl, slow, "%rax", in_kind, store_target, false, &cached, safe_snap, p,
                );
            } else {
                self.emit_whnf_tag_check("%rax", slow);
            }
            rax_arg = Some(idx);
        }
        let rax_holds_arg0 = rax_arg == Some(0);
        let rax_holds_arg1 = rax_arg == Some(1) || (rax_arg == Some(0) && same_args);
        if matches!(k, K::Div(_)) {
            // A divisor of 0 or -1 takes the runtime's path (x86 faults on minBound / -1).
            self.operand(&args[1], p, "%rax");
            self.emit("leaq 1(%rax), %rcx");
            self.emit("cmpq $1, %rcx");
            self.emit(&format!("jbe {slow}"));
            self.fast_slow_used = true;
        }
        if k == K::TagToEnum {
            let t = self.con_id("GHC.Types.True");
            let f = self.con_id("GHC.Types.False");
            let (t, f) = (self.nullary_con(t), self.nullary_con(f));
            if rax_holds_arg0 {
                self.emit("movq 7(%rax), %rcx");
            } else {
                self.operand(&args[0], p, "%rcx");
            }
            self.emit("testq %rcx, %rcx");
            self.emit(&format!("leaq {f}(%rip), %r14"));
            self.emit(&format!("leaq {t}(%rip), %rax"));
            self.emit("cmovneq %rax, %r14");
            self.fast_ret(p);
            return true;
        }
        if k == K::Id && dest.is_none() && !is_raw(&args[0]) && !matches!(args[0], Atom::Lit(_)) {
            if rax_holds_arg0 {
                self.emit("movq %rax, %r14");
            } else {
                self.load(&args[0], p, "%r14");
            }
            self.fast_ret(p);
            return true;
        }
        if matches!(k, K::Cmp(_) | K::CharCmp(_)) {
            if rax_holds_arg0 && rax_holds_arg1 {
                self.emit("movq 7(%rax), %rcx");
                self.emit("movq %rcx, %rdx");
            } else if rax_holds_arg0 {
                self.emit("movq 7(%rax), %rcx");
                self.operand(&args[1], p, "%rdx");
            } else if rax_holds_arg1 {
                self.emit("movq 7(%rax), %rdx");
                self.operand(&args[0], p, "%rcx");
            } else {
                self.operand(&args[0], p, "%rcx");
                self.operand(&args[1], p, "%rdx");
            }
            if let Some(ref lbl) = have_ops_lbl {
                self.put_label(lbl);
            }
            let (cmp, set) = match k {
                K::Cmp(set) => ("cmpq %rdx, %rcx", set),
                K::CharCmp(set) => ("cmpl %edx, %ecx", set),
                _ => unreachable!(),
            };
            self.emit(cmp);
            if let Some(d) = dest {
                let direct_reg = if !self.fast_slow_used {
                    Some(self.fresh_reg(p, &[]))
                } else {
                    CACHE_REGS.iter().copied().find(|r| !self.cache.iter().any(|c| c.reg == *r))
                };
                if let Some(reg) = direct_reg {
                    self.emit(&format!("{set} {}", byte_reg(reg)));
                    self.emit(&format!("movzbl {}, {}", byte_reg(reg), low32(reg)));
                    self.fast_raw_reg = Some(reg);
                } else {
                    self.emit(&format!("{set} %cl"));
                    self.emit("movzbl %cl, %ecx");
                    self.emit(&format!("movq %rcx, {}", p.slot(d)));
                }
            } else {
                // A comparison answers one of two shared static cells: nothing is allocated.
                let (zero, one) = self.bool_cells();
                self.emit(&format!("leaq {zero}(%rip), %r14"));
                self.emit(&format!("leaq {one}(%rip), %rax"));
                let cmov = set.replacen("set", "cmov", 1);
                self.emit(&format!("{cmov}q %rax, %r14"));
            }
            self.fast_ret(p);
            return true;
        }
        // Boxed `chr#`: ASCII/Latin-1 code points return a static `hsc_charlike` cell with zero allocation.
        if k == K::Chr && dest.is_none() {
            self.uses_charlike = true;
            let slow_alloc = self.label("challoc");
            self.operand(&args[0], p, "%rcx");
            self.emit("movl %ecx, %ecx");
            self.emit("cmpq $256, %rcx");
            let _ = writeln!(self.out, "    jae {slow_alloc}");
            self.emit("shlq $4, %rcx");
            self.emit("leaq hsc_charlike+1(%rip), %r14");
            self.emit("addq %rcx, %r14");
            let fallthrough = self.fast_done.as_deref() == Some("");
            let chdone = fallthrough.then(|| self.label("chdone"));
            self.fast_ret(p);
            let saved_fast_done = self.fast_done.clone();
            if let Some(ref done) = chdone {
                self.fast_done = Some(done.clone());
            }
            self.emit_cold(|g| {
                g.put_label(&slow_alloc);
                g.alloc(2, p);
                g.emit("movq %rax, %r14");
                g.operand(&args[0], p, "%rcx");
                g.emit("movl %ecx, %ecx");
                g.emit(&format!("movq ${}, (%r14)", header(CHAR, 1, 0)));
                g.emit("movq %rcx, 8(%r14)");
                g.emit("incq %r14");
                g.fast_ret(p);
            });
            self.fast_done = saved_fast_done;
            if let Some(done) = chdone {
                self.put_label(&done);
            }
            return true;
        }
        // Boxed binary arithmetic: compute payload in `%rcx` BEFORE the heap check so we can
        // reuse `%rax` from the tag check and direct register/immediate `args[1]` without a second
        // reload; if GC triggers, recompute `%rcx` in the cold stub after GC moves boxed operands
        // (GC also short-circuits any IND chains on Free/Global operands).
        if dest.is_none() {
            if let K::Bin(op) = k {
                let emit_bin_rcx = |g: &mut Self, use_rax0: bool, use_rax1: bool, have_lbl: Option<&str>| {
                    let is_comm = matches!(op, "addq" | "imulq" | "andq" | "orq" | "xorq");
                    let lit0 = match g.atom_lit(&args[0]) {
                        Some(SLit::Int(v)) if i32::try_from(*v).is_ok() => Some(*v),
                        _ => None,
                    };
                    if use_rax0 && use_rax1 {
                        g.emit("movq 7(%rax), %rcx");
                        g.emit(&format!("{op} %rcx, %rcx"));
                        return;
                    }
                    if use_rax1 {
                        if is_comm && have_lbl.is_none() {
                            if let Some(v) = lit0 {
                                if op == "imulq" {
                                    g.emit(&format!("imulq ${v}, 7(%rax), %rcx"));
                                } else {
                                    g.emit("movq 7(%rax), %rcx");
                                    g.emit(&format!("{op} ${v}, %rcx"));
                                }
                                return;
                            }
                        }
                        g.emit("movq 7(%rax), %rdx");
                        g.operand(&args[0], p, "%rcx");
                        if let Some(lbl) = have_lbl {
                            g.put_label(lbl);
                        }
                        g.emit(&format!("{op} %rdx, %rcx"));
                        return;
                    }
                    if !use_rax0 && is_comm && lit0.is_some() && g.atom_lit(&args[1]).is_none() {
                        let v = lit0.unwrap();
                        if op == "imulq" {
                            if let Atom::Slot(sk) = &args[1] {
                                if *sk & RAW == 0
                                    && !g.known_kind.get(sk).is_some_and(KnownVal::is_deferred)
                                {
                                    if let Some(r1) = g.cached(*sk) {
                                        g.emit(&format!("imulq ${v}, 7({r1}), %rcx"));
                                        return;
                                    }
                                }
                            }
                        }
                        g.operand(&args[1], p, "%rcx");
                        g.emit(&format!("{op} ${v}, %rcx"));
                        return;
                    }
                    if use_rax0 {
                        g.emit("movq 7(%rax), %rcx");
                    } else {
                        g.operand(&args[0], p, "%rcx");
                    }
                    match &args[1] {
                        Atom::Slot(sk) if sk & RAW != 0 => {
                            if let Some(reg) = g.cached(*sk) {
                                g.emit(&format!("{op} {reg}, %rcx"));
                            } else {
                                g.emit(&format!("{op} {}, %rcx", p.slot(*sk)));
                            }
                        }
                        a if matches!(g.atom_lit(a), Some(SLit::Int(_))) => {
                            let Some(SLit::Int(v)) = g.atom_lit(a).cloned() else { unreachable!() };
                            if i32::try_from(v).is_ok() {
                                g.emit(&format!("{op} ${v}, %rcx"));
                            } else {
                                g.emit(&format!("movabsq ${v}, %rdx"));
                                g.emit(&format!("{op} %rdx, %rcx"));
                            }
                        }
                        Atom::Slot(sk)
                            if !g.known_kind.get(sk).is_some_and(KnownVal::is_deferred)
                                && g.cached(*sk).is_some() =>
                        {
                            let r1 = g.cached(*sk).unwrap();
                            g.emit(&format!("{op} 7({r1}), %rcx"));
                        }
                        a => {
                            g.load(a, p, "%rdx");
                            g.emit(&format!("{op} 7(%rdx), %rcx"));
                        }
                    }
                };
                emit_bin_rcx(self, rax_holds_arg0, rax_holds_arg1, have_ops_lbl.as_deref());
                if out_kind == INT {
                    self.box_int_rcx(p);
                } else {
                    let gc_lbl = self.label("gc");
                    let done_lbl = self.label("gc_done");
                    self.emit("movq %r12, %r14");
                    self.emit("addq $16, %r12");
                    self.emit("cmpq %r13, %r12");
                    let _ = writeln!(self.out, "    ja {gc_lbl}");
                    self.put_label(&done_lbl);
                    self.emit(&format!("movq ${}, (%r14)", header(out_kind, 1, 0)));
                    self.emit("movq %rcx, 8(%r14)");
                    self.emit("incq %r14");
                    let cached = self.cache.clone();
                    let base_top = if p.pushed == 0 { p.f.size_word() } else { 0 };
                    let saved_top = (frame::words(base_top) + 1) | ((frame::raw(base_top) + 1) << 32);
                    self.emit_cold(|g| {
                        g.put_label(&gc_lbl);
                        g.emit("subq $16, %r12");
                        g.save_cache(&cached, p);
                        g.zero_unsafe_slots(p, false);
                        g.emit("subq $8, %rbp");
                        g.emit("movq %rcx, (%rbp)");
                        g.emit("movl $2, %esi");
                        let _ = writeln!(g.out, "    movabsq ${saved_top}, %rax");
                        g.emit("call hsc_gc_rt");
                        g.caf_resume();
                        g.emit("movq (%rbp), %rcx");
                        g.emit("addq $8, %rbp");
                        g.reload_cache(&cached, p);
                        g.emit("movq %r12, %r14");
                        g.emit("addq $16, %r12");
                        let _ = writeln!(g.out, "    jmp {done_lbl}");
                    });
                }
                self.fast_ret(p);
                return true;
            }
        }
        // Raw destination: compute directly into a cache register (no stack spill/reload).
        // When a slow path exists, only pick an unused cache register so the slow continuation
        // can reload `post_cache` and write the result directly into the same register.
        if dest.is_some() && !matches!(k, K::Div(_)) {
            let direct_reg = if !self.fast_slow_used {
                let mut avoid: Vec<&str> = Vec::new();
                for a in args {
                    if let Atom::Slot(sk) = a {
                        if let Some(r) = self.cached(*sk) {
                            avoid.push(r);
                        }
                    }
                }
                Some(self.fresh_reg(p, &avoid))
            } else {
                free_cache_reg
            };
            if let Some(reg) = direct_reg {
                let lit0 = if arity == 2 {
                    match self.atom_lit(&args[0]) {
                        Some(SLit::Int(v)) if i32::try_from(*v).is_ok() => Some(*v),
                        _ => None,
                    }
                } else {
                    None
                };
                if rax_holds_arg0 && rax_holds_arg1 {
                    self.emit(&format!("movq 7(%rax), {reg}"));
                    match k {
                        K::Bin(op) => self.emit(&format!("{op} {reg}, {reg}")),
                        K::Shift(op) => {
                            self.emit(&format!("movq {reg}, %rcx"));
                            self.emit(&format!("{op} %cl, {reg}"));
                        }
                        _ => unreachable!(),
                    }
                } else if rax_holds_arg1 {
                    if let (K::Bin(op @ ("addq" | "imulq" | "andq" | "orq" | "xorq")), Some(v), None) =
                        (k, lit0, have_ops_lbl.as_ref())
                    {
                        if op == "imulq" {
                            self.emit(&format!("imulq ${v}, 7(%rax), {reg}"));
                        } else {
                            self.emit(&format!("movq 7(%rax), {reg}"));
                            self.emit(&format!("{op} ${v}, {reg}"));
                        }
                    } else {
                        self.emit("movq 7(%rax), %rdx");
                        self.operand(&args[0], p, reg);
                        if let Some(ref lbl) = have_ops_lbl {
                            self.put_label(lbl);
                        }
                        match k {
                            K::Bin(op) => self.emit(&format!("{op} %rdx, {reg}")),
                            K::Shift(op) => {
                                self.emit("movq %rdx, %rcx");
                                self.emit(&format!("{op} %cl, {reg}"));
                            }
                            _ => unreachable!(),
                        }
                    }
                } else if !rax_holds_arg0
                    && matches!(k, K::Bin("addq" | "imulq" | "andq" | "orq" | "xorq"))
                    && lit0.is_some()
                    && self.atom_lit(&args[1]).is_none()
                {
                    let K::Bin(op) = k else { unreachable!() };
                    let v = lit0.unwrap();
                    let mut done = false;
                    if op == "imulq" {
                        if let Atom::Slot(sk) = &args[1] {
                            if *sk & RAW == 0
                                && !self.known_kind.get(sk).is_some_and(KnownVal::is_deferred)
                            {
                                if let Some(r1) = self.cached(*sk) {
                                    self.emit(&format!("imulq ${v}, 7({r1}), {reg}"));
                                    done = true;
                                }
                            }
                        }
                    }
                    if !done {
                        self.operand(&args[1], p, reg);
                        self.emit(&format!("{op} ${v}, {reg}"));
                    }
                } else {
                    if rax_holds_arg0 {
                        self.emit(&format!("movq 7(%rax), {reg}"));
                    } else {
                        self.operand(&args[0], p, reg);
                    }
                    match k {
                        K::Bin(op) => match &args[1] {
                            Atom::Slot(sk) if sk & RAW != 0 => {
                                if let Some(r1) = self.cached(*sk) {
                                    self.emit(&format!("{op} {r1}, {reg}"));
                                } else {
                                    self.emit(&format!("{op} {}, {reg}", p.slot(*sk)));
                                }
                            }
                            a if matches!(self.atom_lit(a), Some(SLit::Int(_))) => {
                                let Some(SLit::Int(v)) = self.atom_lit(a).cloned() else { unreachable!() };
                                if i32::try_from(v).is_ok() {
                                    self.emit(&format!("{op} ${v}, {reg}"));
                                } else {
                                    self.emit(&format!("movabsq ${v}, %rdx"));
                                    self.emit(&format!("{op} %rdx, {reg}"));
                                }
                            }
                            Atom::Slot(sk)
                                if !self.known_kind.get(sk).is_some_and(KnownVal::is_deferred)
                                    && self.cached(*sk).is_some() =>
                            {
                                let r1 = self.cached(*sk).unwrap();
                                self.emit(&format!("{op} 7({r1}), {reg}"));
                            }
                            a => {
                                self.load(a, p, "%rdx");
                                self.emit(&format!("{op} 7(%rdx), {reg}"));
                            }
                        },
                        K::Shift(op) => match self.atom_lit(&args[1]) {
                            Some(SLit::Int(v)) => self.emit(&format!("{op} ${}, {reg}", v & 63)),
                            _ => {
                                self.operand(&args[1], p, "%rcx");
                                self.emit(&format!("{op} %cl, {reg}"));
                            }
                        },
                        K::Un(op) => self.emit(&format!("{op} {reg}")),
                        K::Clz(_) | K::Ctz(_) | K::PopCnt(_) | K::ByteSwap(_) => {
                            self.emit_bitop(k, reg, reg);
                        }
                        K::Ord | K::Id => {}
                        K::Chr => self.emit(&format!("movl {}, {}", low32(reg), low32(reg))),
                        K::Narrow(bits, signed) => self.emit_narrow(bits, signed, reg),
                        K::Div(_) | K::Cmp(_) | K::CharCmp(_) | K::TagToEnum => unreachable!(),
                    }
                }
                self.fast_raw_reg = Some(reg);
                self.fast_ret(p);
                return true;
            }
        }
        // A boxed non-INT result's cell is allocated first (GC may move boxed operands);
        // boxed INT results compute `%rcx` first and check static `hsc_intlike` via `box_int_rcx`.
        if dest.is_none() && out_kind != INT {
            self.alloc(2, p);
            self.emit("movq %rax, %r14");
        }
        self.operand(&args[0], p, "%rcx");
        if arity == 2 {
            self.operand(&args[1], p, "%rdx");
        }
        match k {
            K::Bin(op) => self.emit(&format!("{op} %rdx, %rcx")),
            K::Shift(op) => {
                self.emit("xchgq %rdx, %rcx");
                self.emit(&format!("{op} %cl, %rdx"));
                self.emit("movq %rdx, %rcx");
            }
            K::Div(quot) => {
                self.emit("movq %rcx, %rax");
                self.emit("movq %rdx, %rcx");
                self.emit("cqto");
                self.emit("idivq %rcx");
                self.emit(if quot { "movq %rax, %rcx" } else { "movq %rdx, %rcx" });
            }
            K::Un(op) => self.emit(&format!("{op} %rcx")),
            K::Clz(_) | K::Ctz(_) | K::PopCnt(_) | K::ByteSwap(_) => {
                self.emit_bitop(k, "%rcx", "%rcx");
            }
            K::Ord | K::Id => {}
            // The code point is the low 32 bits (as the runtime takes it).
            K::Chr => self.emit("movl %ecx, %ecx"),
            K::Narrow(bits, signed) => self.emit_narrow(bits, signed, "%rcx"),
            K::Cmp(_) | K::CharCmp(_) | K::TagToEnum => unreachable!("answered without allocating"),
        }
        match dest {
            Some(d) => self.emit(&format!("movq %rcx, {}", p.slot(d))),
            None if out_kind == INT => self.box_int_rcx(p),
            None => {
                self.emit(&format!("movq ${}, (%r14)", header(out_kind, 1, 0)));
                self.emit("movq %rcx, 8(%r14)");
                self.emit("incq %r14");
            }
        }
        self.fast_ret(p);
        true
    }

    /// Boxes the signed 64-bit integer in `%rcx` into `%r14`, returning a static `hsc_intlike`
    /// cell with zero allocation for values in `INTLIKE_LO..=INTLIKE_HI` (`-128..=255`).
    fn box_int_rcx(&mut self, p: Pos) {
        self.uses_intlike = true;
        let ialloc_lbl = self.label("ialloc");
        let gc_lbl = self.label("gc");
        let done_lbl = self.label("gc_done");
        let idone_lbl = self.label("idone");
        self.emit(&format!("leaq {}(%rcx), %rdx", -INTLIKE_LO));
        self.emit(&format!("cmpq ${INTLIKE_LEN}, %rdx"));
        let _ = writeln!(self.out, "    jae {ialloc_lbl}");
        self.emit("shlq $4, %rdx");
        self.emit("leaq hsc_intlike+1(%rip), %r14");
        self.emit("addq %rdx, %r14");
        let _ = writeln!(self.out, "    jmp {idone_lbl}");
        self.put_label(&ialloc_lbl);
        self.emit("movq %r12, %r14");
        self.emit("addq $16, %r12");
        self.emit("cmpq %r13, %r12");
        let _ = writeln!(self.out, "    ja {gc_lbl}");
        self.put_label(&done_lbl);
        self.emit(&format!("movq ${}, (%r14)", header(INT, 1, 0)));
        self.emit("movq %rcx, 8(%r14)");
        self.emit("incq %r14");
        self.put_label(&idone_lbl);
        let cached = self.cache.clone();
        self.emit_cold(|g| {
            g.put_label(&gc_lbl);
            g.emit("subq $16, %r12");
            let frameless_raw = p.f.r == 0
                && p.pushed == 0
                && !cached.is_empty()
                && cached.iter().all(|c| c.slot & RAW != 0);
            if frameless_raw {
                let k = cached.len() + 1;
                let _ = writeln!(g.out, "    subq ${}, %rbp", 8 * k);
                g.emit("movq %rcx, 0(%rbp)");
                for (i, c) in cached.iter().enumerate() {
                    let _ = writeln!(g.out, "    movq {}, {}(%rbp)", c.reg, 8 * (i + 1));
                }
                let top: u64 = ((p.f.s as u64) + (k as u64)) | ((k as u64) << 32);
                g.emit("movl $2, %esi");
                let _ = writeln!(g.out, "    movabsq ${top}, %rax");
                g.emit("call hsc_gc_rt");
                g.caf_resume();
                g.emit("movq 0(%rbp), %rcx");
                for (i, c) in cached.iter().enumerate() {
                    let _ = writeln!(g.out, "    movq {}(%rbp), {}", 8 * (i + 1), c.reg);
                }
                let _ = writeln!(g.out, "    addq ${}, %rbp", 8 * k);
            } else {
                let base_top = if p.pushed == 0 { p.f.size_word() } else { 0 };
                let saved_top = (frame::words(base_top) + 1) | ((frame::raw(base_top) + 1) << 32);
                g.save_cache(&cached, p);
                g.zero_unsafe_slots(p, false);
                g.emit("subq $8, %rbp");
                g.emit("movq %rcx, (%rbp)");
                g.emit("movl $2, %esi");
                let _ = writeln!(g.out, "    movabsq ${saved_top}, %rax");
                g.emit("call hsc_gc_rt");
                g.caf_resume();
                g.emit("movq (%rbp), %rcx");
                g.emit("addq $8, %rbp");
                g.reload_cache(&cached, p);
            }
            g.emit("movq %r12, %r14");
            g.emit("addq $16, %r12");
            let _ = writeln!(g.out, "    jmp {done_lbl}");
        });
    }

    /// A call: the ordinary entry of `func`, or (an exact call) a global's worker, which takes its
    /// first `MAX_REG_RAW_ARGS` raw parameters in `CACHE_REGS` and any further parameters on the stack.
    fn call(&mut self, func: &Atom, args: &[Atom], worker: Option<WorkerInfo>, p: Pos) {
        let mut direct = match &worker {
            Some(w) => Some((w.label.clone(), w.uses_closure, w.reg_ptrs)),
            None => self.known_global_entry(func, args.len()).map(|(l, uc, rp)| (l.to_owned(), uc, rp)),
        };
        let mut reg_raw_args: Vec<&Atom> = Vec::new();
        let mut stack_args: Vec<(&Atom, bool)> = Vec::new();
        if let Some(ref w) = worker {
            let raw_pos = &w.raw;
            for (i, a) in args.iter().enumerate() {
                if raw_pos.get(i).copied().unwrap_or(false) {
                    if reg_raw_args.len() < MAX_REG_RAW_ARGS {
                        reg_raw_args.push(a);
                    } else {
                        stack_args.push((a, true));
                    }
                } else {
                    stack_args.push((a, false));
                }
            }
        } else {
            for a in args {
                stack_args.push((a, false));
            }
        }

        let stack_n = stack_args.len() as i64;
        let is_self_loop = p.mode == Mode::Tail
            && p.pushed == 0
            && match (&direct, &self.current_self) {
                (Some((entry, _, _)), Some((self_entry, _, self_arity))) => {
                    entry == self_entry && stack_args.len() == *self_arity as usize
                }
                _ => false,
            };
        let mut callee_reg_ptrs = direct.as_ref().is_some_and(|(_, _, rp)| *rp);

        if p.mode == Mode::Tail
            && p.pushed == 0
            && (!callee_reg_ptrs || is_self_loop)
            && self.in_place_args(&stack_args, &reg_raw_args, is_self_loop, p)
        {
            if !is_self_loop && direct.as_ref().is_none_or(|(_, uc, _)| *uc) {
                self.load(func, p, "%r14");
                if direct.is_some() {
                    self.emit("andq $-8, %r14");
                }
            }
            // The stack arguments go straight to the top words of the frame, where the callee's
            // stack arguments live (none is read from a word another one replaces). Self-loop
            // register-resident pointer parameters skip the stack and join the parallel register transfer.
            let base = p.f.s as i64 - stack_n;
            let mut reg_ptr_args: Vec<&Atom> = Vec::new();
            for (i, (a, is_raw_arg)) in stack_args.iter().enumerate() {
                if is_self_loop && self.self_reg_ptr_args.iter().any(|&(s, _, _)| s == (i + 1) as u32) {
                    continue;
                }
                let dst = if is_self_loop {
                    p.slot((i + 1) as u32)
                } else {
                    format!("{}(%rbp)", 8 * (base + i as i64))
                };
                match a {
                    Atom::Slot(k) if k & RAW != 0 => match self.cached(*k) {
                        Some(r) => self.emit(&format!("movq {r}, {dst}")),
                        None if p.slot(*k) == dst => {}
                        None => {
                            self.emit(&format!("movq {}, %rcx", p.slot(*k)));
                            self.emit(&format!("movq %rcx, {dst}"));
                        }
                    },
                    Atom::Slot(k)
                        if is_self_loop
                            && i + 1 < 64
                            && (self.self_dead_state_params & (1u64 << (i + 1))) != 0
                            && self.known_kind.get(k).is_some_and(KnownVal::is_deferred) => {}
                    Atom::Global(g)
                        if is_self_loop
                            && i + 1 < 64
                            && (self.self_dead_state_params & (1u64 << (i + 1))) != 0
                            && self.nullary_globals.contains_key(g) => {}
                    Atom::Slot(k)
                        if matches!(self.known_kind.get(k), Some(KnownVal::Zero)) =>
                    {
                        self.emit(&format!("movq $0, {dst}"));
                    }
                    Atom::Slot(k)
                        if !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) =>
                    {
                        match self.cache.iter().find(|c| c.slot == *k) {
                            Some(c) if p.slot(*k) == dst && !c.dirty => {}
                            Some(c) => {
                                let r = c.reg;
                                self.emit(&format!("movq {r}, {dst}"));
                            }
                            None if p.slot(*k) == dst => {}
                            None => {
                                self.emit(&format!("movq {}, %rcx", p.slot(*k)));
                                self.emit(&format!("movq %rcx, {dst}"));
                            }
                        }
                    }
                    Atom::Lit(l @ (SLit::Int(_) | SLit::Char(_) | SLit::Double(_))) if *is_raw_arg => {
                        let v = match l {
                            SLit::Int(v) => *v,
                            SLit::Char(c) => crate::syntax::lexer::char_code(*c) as i64,
                            SLit::Double(d) => d.to_bits() as i64,
                            _ => unreachable!(),
                        };
                        if i32::try_from(v).is_ok() {
                            self.emit(&format!("movq ${v}, {dst}"));
                        } else {
                            self.emit(&format!("movabsq ${v}, %rcx"));
                            self.emit(&format!("movq %rcx, {dst}"));
                        }
                    }
                    _ => {
                        self.load(a, p, "%rcx");
                        self.emit(&format!("movq %rcx, {dst}"));
                    }
                }
            }
            if is_self_loop {
                for &(s, _, _) in &self.self_reg_ptr_args {
                    reg_ptr_args.push(stack_args[(s - 1) as usize].0);
                }
            }
            self.load_reg_args(&reg_raw_args, &reg_ptr_args, p);
            if is_self_loop {
                let loop_lbl = self.current_self.as_ref().unwrap().1.clone();
                let _ = writeln!(self.out, "    jmp {loop_lbl}");
                return;
            }
            if base != 0 {
                let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * base);
            }
            match direct {
                Some((entry, _, _)) => {
                    let _ = writeln!(self.out, "    jmp {entry}");
                }
                None => {
                    self.emit_apply(stack_n);
                }
            }
            return;
        }

        // Register-passed pointer arguments: pass all raw and pointer arguments in `CACHE_REGS`
        // directly without pushing onto `%rbp` (in both Tail and Scrut modes).
        if callee_reg_ptrs {
            let has_non_static = stack_args
                .iter()
                .any(|(a, is_raw_arg)| *is_raw_arg || is_raw(a) || matches!(a, Atom::Lit(l) if !is_static_slit(l)));
            if !has_non_static {
                if p.mode == Mode::Scrut && !self.cache.is_empty() {
                    self.flush_live_raws(p);
                }
                let ptr_args: Vec<&Atom> = stack_args.iter().map(|(a, _)| *a).collect();
                self.load_reg_args(&reg_raw_args, &ptr_args, p);
                if p.mode == Mode::Tail {
                    if p.f.s > 0 {
                        let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * p.f.s as i64);
                    }
                } else {
                    let mut used = vec![func.clone()];
                    used.extend(args.iter().cloned());
                    self.clear_dead(&used, p);
                }
                let (entry, _, _) = direct.unwrap();
                let _ = writeln!(self.out, "    jmp {entry}");
                return;
            }
            if worker.is_none() {
                // GlobalDual with a non-static literal argument: fall back to the stack-arg entry.
                direct = self
                    .known_global_slow_entry(func, args.len())
                    .map(|(l, uc)| (l.to_owned(), uc, false));
                callee_reg_ptrs = false;
            }
        }

        // Tail-call register staging: when `in_place_args` cannot overwrite the frame directly
        // (e.g. `stack_n > p.f.s` or overlapping/swapped stack arguments), stage arguments into
        // free scratch registers, adjust `%rbp` once, and store directly to the callee's arg slots.
        if p.mode == Mode::Tail && p.pushed == 0 && !is_self_loop && !callee_reg_ptrs && stack_n >= 1 {
            let need_func = direct.as_ref().is_none_or(|(_, uc, _)| *uc);
            let static_ptr = |a: &Atom| {
                !matches!(a, Atom::Slot(k) if *k & RAW != 0)
                    && !matches!(a, Atom::Lit(l) if !is_static_slit(l))
            };
            if stack_args.iter().all(|(a, is_raw_arg)| !*is_raw_arg && static_ptr(a))
                && (!need_func || static_ptr(func))
            {
                let clobbered = |r: &str| -> bool {
                    !reg_raw_args.is_empty()
                        && (r == "%rax" || CACHE_REGS[..reg_raw_args.len()].contains(&r))
                };
                let all_scratch = ["%rax", "%rdx", "%rcx", "%rsi", "%rdi", "%r8", "%r9", "%r10", "%r11"];
                let free_regs: Vec<&'static str> = all_scratch
                    .into_iter()
                    .filter(|r| !clobbered(r) && !self.cache.iter().any(|c| c.reg == *r))
                    .collect();
                let mut plan: Vec<(&Atom, Option<&'static str>)> = Vec::with_capacity(stack_args.len());
                let mut needed = 0usize;
                for &(a, _) in &stack_args {
                    let cached_reg = match a {
                        Atom::Slot(k) if !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) => {
                            self.cached(*k).filter(|r| !clobbered(r))
                        }
                        _ => None,
                    };
                    if cached_reg.is_none() {
                        needed += 1;
                    }
                    plan.push((a, cached_reg));
                }
                if needed <= free_regs.len() {
                    let mut fi = 0usize;
                    let mut arg_regs: Vec<&'static str> = Vec::with_capacity(plan.len());
                    for (a, cached_reg) in plan {
                        if let Some(r) = cached_reg {
                            arg_regs.push(r);
                        } else {
                            let r = free_regs[fi];
                            fi += 1;
                            self.load(a, p, r);
                            arg_regs.push(r);
                        }
                    }
                    if need_func {
                        self.load(func, p, "%r14");
                        if direct.is_some() {
                            self.emit("andq $-8, %r14");
                        }
                    }
                    self.load_reg_args(&reg_raw_args, &[], p);
                    let delta = 8 * (p.f.s as i64 - stack_n);
                    if delta > 0 {
                        let _ = writeln!(self.out, "    addq ${delta}, %rbp");
                    } else if delta < 0 {
                        let _ = writeln!(self.out, "    subq ${}, %rbp", -delta);
                    }
                    for (i, r) in arg_regs.iter().enumerate() {
                        let _ = writeln!(self.out, "    movq {r}, {}(%rbp)", 8 * i as i64);
                    }
                    match direct {
                        Some((entry, _, _)) => {
                            let _ = writeln!(self.out, "    jmp {entry}");
                        }
                        None => {
                            self.emit_apply(stack_n);
                        }
                    }
                    return;
                }
            }
        }

        if p.mode == Mode::Scrut && !self.cache.is_empty() {
            self.flush_live_raws(p);
        }
        if stack_n > 0 {
            let _ = writeln!(self.out, "    subq ${}, %rbp", 8 * stack_n);
        }
        let inner = Pos { pushed: p.pushed + stack_n, ..p };
        for (i, (a, is_raw_arg)) in stack_args.iter().enumerate() {
            if *is_raw_arg {
                match a {
                    Atom::Slot(k) if k & RAW != 0 => match self.cached(*k) {
                        Some(r) => {
                            let _ = writeln!(self.out, "    movq {r}, {}(%rbp)", 8 * i as i64);
                            continue;
                        }
                        None => self.emit(&format!("movq {}, %rcx", inner.slot(*k))),
                    },
                    Atom::Lit(SLit::Int(v)) => {
                        if i32::try_from(*v).is_ok() {
                            let _ = writeln!(self.out, "    movq ${v}, %rcx");
                        } else {
                            let _ = writeln!(self.out, "    movabsq ${v}, %rcx");
                        }
                    }
                    Atom::Lit(SLit::Char(c)) => {
                        let _ = writeln!(self.out, "    movq ${}, %rcx", crate::syntax::lexer::char_code(*c));
                    }
                    Atom::Lit(SLit::Double(d)) => {
                        let v = d.to_bits() as i64;
                        if i32::try_from(v).is_ok() {
                            let _ = writeln!(self.out, "    movq ${v}, %rcx");
                        } else {
                            let _ = writeln!(self.out, "    movabsq ${v}, %rcx");
                        }
                    }
                    other => panic!("internal: worker argument {other:?} is not raw"),
                }
            } else {
                if let Atom::Slot(k) = a {
                    if !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) {
                        if let Some(r) = self.cached(*k) {
                            let _ = writeln!(self.out, "    movq {r}, {}(%rbp)", 8 * i as i64);
                            continue;
                        }
                    }
                }
                self.load(a, inner, "%rcx");
            }
            let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", 8 * i as i64);
        }
        if direct.as_ref().is_none_or(|(_, uc, _)| *uc) {
            self.load(func, inner, "%r14");
            if direct.is_some() {
                self.emit("andq $-8, %r14");
            }
        }
        self.load_reg_args(&reg_raw_args, &[], inner);
        if callee_reg_ptrs {
            let n_raw = reg_raw_args.len();
            for i in 0..stack_args.len() {
                let _ = writeln!(self.out, "    movq {}(%rbp), {}", 8 * i as i64, CACHE_REGS[n_raw + i]);
            }
            if stack_n > 0 {
                let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * stack_n);
            }
            if p.mode == Mode::Tail {
                if p.f.s > 0 {
                    let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * p.f.s as i64);
                }
            } else {
                let mut used = vec![func.clone()];
                used.extend(args.iter().cloned());
                self.clear_dead(&used, p);
            }
            let (entry, _, _) = direct.unwrap();
            let _ = writeln!(self.out, "    jmp {entry}");
            return;
        }
        if p.mode == Mode::Tail {
            let s = p.f.s as i64;
            if s > 0 {
                // Highest first: the destination of an argument may be the source of a later one.
                for i in (0..stack_n).rev() {
                    let _ = writeln!(self.out, "    movq {}(%rbp), %rcx", 8 * i);
                    let _ = writeln!(self.out, "    movq %rcx, {}(%rbp)", 8 * (i + s));
                }
                let _ = writeln!(self.out, "    addq ${}, %rbp", 8 * s);
            }
        } else {
            let mut used = vec![func.clone()];
            used.extend(args.iter().cloned());
            self.clear_dead(&used, inner);
        }
        if let Some((entry, _, _)) = direct {
            let _ = writeln!(self.out, "    jmp {entry}");
        } else {
            self.emit_apply(stack_n);
        }
    }

    /// Moves register-passed raw arguments into `CACHE_REGS[0..raws.len()]` and self-loop
    /// register-resident pointer arguments into `CACHE_REGS[raws.len()..raws.len()+ptrs.len()]`
    /// using a single cycle-safe parallel register transfer (breaking cycles via `%rax`).
    fn load_reg_args(&mut self, raws: &[&Atom], ptrs: &[&Atom], p: Pos) {
        if raws.is_empty() && ptrs.is_empty() {
            return;
        }
        enum NonReg {
            Mem(i64),
            Imm(i64),
            StaticLbl(String),
            Free(Option<i64>, i64),
            Global(u32),
        }
        let mut reg_moves: Vec<(usize, &'static str)> = Vec::new();
        let mut non_reg: Vec<(usize, NonReg)> = Vec::new();
        for (i, a) in raws.iter().enumerate() {
            match a {
                Atom::Slot(k) if k & RAW != 0 => match self.cached(*k) {
                    Some(src_reg) => {
                        if src_reg != CACHE_REGS[i] {
                            reg_moves.push((i, src_reg));
                        }
                    }
                    None => non_reg.push((i, NonReg::Mem(p.slot_off(*k)))),
                },
                Atom::Lit(SLit::Int(v)) => non_reg.push((i, NonReg::Imm(*v))),
                Atom::Lit(SLit::Char(c)) => non_reg.push((i, NonReg::Imm(crate::syntax::lexer::char_code(*c) as i64))),
                Atom::Lit(SLit::Double(d)) => non_reg.push((i, NonReg::Imm(d.to_bits() as i64))),
                other => panic!("internal: worker raw argument {other:?} is not raw"),
            }
        }
        let ptr_base = raws.len();
        for (j, a) in ptrs.iter().enumerate() {
            let dst_idx = ptr_base + j;
            match a {
                Atom::Slot(k) if k & RAW != 0 => {
                    panic!("internal: raw slot {k:#x} used as loop pointer arg in {}", self.current_name)
                }
                Atom::Slot(k) => {
                    if let Some(KnownVal::StaticCon(lbl)) = self.known_kind.get(k) {
                        non_reg.push((dst_idx, NonReg::StaticLbl(lbl.clone())));
                    } else if matches!(self.known_kind.get(k), Some(KnownVal::Zero)) {
                        non_reg.push((dst_idx, NonReg::Imm(0)));
                    } else if let Some(src_reg) = self.cached(*k) {
                        if src_reg != CACHE_REGS[dst_idx] {
                            reg_moves.push((dst_idx, src_reg));
                        }
                    } else {
                        non_reg.push((dst_idx, NonReg::Mem(p.slot_off(*k))));
                    }
                }
                Atom::Free(fi) => {
                    let c_off = if p.f.has_closure { Some(p.slot_off(0)) } else { None };
                    non_reg.push((dst_idx, NonReg::Free(c_off, 8 * (2 + *fi as i64))));
                }
                Atom::Global(g) => {
                    if let Some(lbl) = self.nullary_globals.get(g) {
                        non_reg.push((dst_idx, NonReg::StaticLbl(lbl.clone())));
                    } else {
                        non_reg.push((dst_idx, NonReg::Global(*g)));
                    }
                }
                Atom::Lit(l) => {
                    let lbl = self
                        .static_literal_label(l)
                        .expect("internal: non-static literal in in-place loop reg arg");
                    non_reg.push((dst_idx, NonReg::StaticLbl(lbl)));
                }
            }
        }
        while !reg_moves.is_empty() {
            if let Some(pos) = reg_moves
                .iter()
                .position(|&(dst_idx, _)| !reg_moves.iter().any(|&(_, src)| src == CACHE_REGS[dst_idx]))
            {
                let (dst_idx, src) = reg_moves.remove(pos);
                let _ = writeln!(self.out, "    movq {src}, {}", CACHE_REGS[dst_idx]);
            } else {
                // Pure cycle(s): save one source in %rax to break the cycle.
                let cycle_src = reg_moves[0].1;
                let _ = writeln!(self.out, "    movq {cycle_src}, %rax");
                for &mut (_, ref mut src) in &mut reg_moves {
                    if *src == cycle_src {
                        *src = "%rax";
                    }
                }
            }
        }
        for (dst_idx, src) in non_reg {
            let dst = CACHE_REGS[dst_idx];
            match src {
                NonReg::Mem(off) => {
                    let _ = writeln!(self.out, "    movq {off}(%rbp), {dst}");
                }
                NonReg::Imm(0) => {
                    let l32 = low32(dst);
                    let _ = writeln!(self.out, "    xorl {l32}, {l32}");
                }
                NonReg::Imm(v) if i32::try_from(v).is_ok() => {
                    let _ = writeln!(self.out, "    movq ${v}, {dst}");
                }
                NonReg::Imm(v) => {
                    let _ = writeln!(self.out, "    movabsq ${v}, {dst}");
                }
                NonReg::StaticLbl(lbl) => {
                    let _ = writeln!(self.out, "    leaq {lbl}(%rip), {dst}");
                }
                NonReg::Free(Some(c_off), f_off) => {
                    let _ = writeln!(self.out, "    movq {c_off}(%rbp), {dst}");
                    let _ = writeln!(self.out, "    movq {f_off}({dst}), {dst}");
                }
                NonReg::Free(None, f_off) => {
                    let _ = writeln!(self.out, "    movq {f_off}(%r14), {dst}");
                }
                NonReg::Global(g) => {
                    self.emit_load_global(g, dst);
                }
            }
        }
    }

    /// Whether a tail call's stack arguments can be written straight over the top `n` words of the
    /// frame: no argument (stack, uncached register-raw, or uncached self-loop register-ptr) is
    /// read from a word that another stack argument overwrites, and none is a literal the runtime builds.
    fn in_place_args(
        &self,
        stack_args: &[(&Atom, bool)],
        reg_raw_args: &[&Atom],
        is_self_loop: bool,
        p: Pos,
    ) -> bool {
        let n = stack_args.len() as i64;
        let s = p.f.s as i64;
        if n > s {
            return false;
        }
        let is_reg_ptr_param = |i: usize| -> bool {
            is_self_loop && self.self_reg_ptr_args.iter().any(|&(ps, _, _)| ps == (i + 1) as u32)
        };
        let dst_off = |i: usize| -> i64 {
            if is_self_loop {
                p.f.off((i + 1) as u32)
            } else {
                8 * (s - n + i as i64)
            }
        };
        let written = |off: i64| -> bool {
            (0..stack_args.len()).any(|j| !is_reg_ptr_param(j) && dst_off(j) == off)
        };
        let stack_ok = stack_args.iter().enumerate().all(|(i, (a, _))| {
            let reg_ptr = is_reg_ptr_param(i);
            let own = dst_off(i);
            match a {
                Atom::Slot(k) if self.known_kind.get(k).is_some_and(KnownVal::is_deferred) => true,
                Atom::Slot(k) if self.cached(*k).is_some() => true,
                Atom::Slot(k) => {
                    let off = p.f.off(*k);
                    (!reg_ptr && off == own) || !written(off)
                }
                Atom::Free(_) => !p.f.has_closure || !written(p.f.off(0)),
                Atom::Global(_) => true,
                Atom::Lit(l) => is_static_slit(l),
            }
        });
        let raw_ok = reg_raw_args.iter().all(|a| match a {
            Atom::Slot(k) if k & RAW != 0 && self.cached(*k).is_none() => !written(p.f.off(*k)),
            _ => true,
        });
        stack_ok && raw_ok
    }

    /// Whether an expression's result is a raw number: an exact call of a worker returning raw,
    /// under the lets and argument evaluations that lowering wraps it in.
    fn returns_raw(&self, e: &SExpr) -> bool {
        match e {
            SExpr::CallWorker(g, _) => matches!(self.workers.get(*g as usize), Some(Some(WorkerInfo { ret_raw: true, .. }))),
            // The thunks of the call's arguments, and the evaluation of its raw arguments.
            SExpr::Let(_, body) => self.returns_raw(body),
            SExpr::Case(_, k, alts) if k & RAW != 0 => matches!(&alts[..], [SAlt::Default(b)] if self.returns_raw(b)),
            _ => false,
        }
    }

    /// Whether an expression is an exact call of a worker returning a 2-field constructor unboxed
    /// in `(%r14, %rax)`, returning its `(raw0, raw1)` convention.
    fn returns_pair(&self, e: &SExpr) -> Option<(bool, bool)> {
        match e {
            SExpr::CallWorker(g, _) => self
                .workers
                .get(*g as usize)
                .and_then(|w| w.as_ref())
                .and_then(|w| w.ret_pair),
            _ => None,
        }
    }

    /// `newMutVar#`, `readMutVar#`, and `writeMutVar#` inline: `newMutVar#` fuses the REF cell and
    /// state pair into one 5-word allocation; `readMutVar#` / `writeMutVar#` operate on an
    /// evaluated `MutVar#` (a REF cell), otherwise falling back to `slow`.
    fn mutvar_fast_path(&mut self, name: &str, args: &[Atom], p: Pos, slow: &str) -> bool {
        if name == "newMutVar#" && args.len() == 2 {
            if is_raw(&args[0]) || matches!(&args[0], Atom::Lit(l) if !is_static_slit(l)) {
                return false;
            }
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(5, p);
            self.emit("movq %rax, %r14");
            self.load(&args[0], p, "%rcx");
            self.emit(&format!("movq ${}, (%r14)", header(REF, 1, 0)));
            self.emit("movq %rcx, 8(%r14)");
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, 16(%r14)");
            self.emit("movq $0, 24(%r14)");
            self.emit("leaq 1(%r14), %rcx");
            self.emit("movq %rcx, 32(%r14)");
            self.emit(&format!("addq ${}, %r14", 16 + pair_tag as usize));
            self.fast_ret(p);
            return true;
        }
        let read = match (name, args.len()) {
            ("readMutVar#", 2) => true,
            ("writeMutVar#", 3) => false,
            _ => return false,
        };
        if args.iter().any(is_raw) || matches!(args[0], Atom::Lit(_)) {
            return false;
        }
        self.load(&args[0], p, "%rax");
        self.emit_whnf_tag_check("%rax", slow);
        self.fast_slow_used = true;
        if read {
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(3, p);
            self.count_site("ret", "Builtin.(,) of readMutVar#");
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, (%rax)");
            self.emit("movq $0, 8(%rax)");
            // The variable is loaded after the allocation, which may have moved it.
            self.load(&args[0], p, "%rcx");
            self.emit("movq 7(%rcx), %rcx");
            self.emit("movq %rcx, 16(%rax)");
            self.emit(&format!("leaq {pair_tag}(%rax), %r14"));
        } else {
            self.load(&args[1], p, "%rcx");
            self.emit("movq %rcx, 7(%rax)");
            self.write_barrier("%rax", "%rcx");
            let unit = self.con_id("Builtin.()");
            let cell = self.nullary_con(unit);
            self.emit(&format!("leaq {cell}(%rip), %r14"));
        }
        self.fast_ret(p);
        true
    }

    /// Stores a raw `Int#` result in `%rcx` into `self.raw_dest` (or boxes it into `%r14` via
    /// `box_int_rcx`) and returns via `fast_ret`.
    fn finish_int_rcx(&mut self, p: Pos) {
        if let Some(dest) = self.raw_dest {
            if !self.fast_slow_used {
                self.evict_slot(dest);
                let reg = self.fresh_reg(p, &[]);
                self.emit(&format!("movq %rcx, {reg}"));
                self.fast_raw_reg = Some(reg);
            } else {
                let reg = CACHE_REGS
                    .iter()
                    .copied()
                    .find(|r| !self.cache.iter().any(|c| c.reg == *r && !same_cache_slot(c.slot, dest)));
                if let Some(reg) = reg {
                    self.emit(&format!("movq %rcx, {reg}"));
                    self.fast_raw_reg = Some(reg);
                } else {
                    let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(dest));
                }
            }
        } else {
            self.box_int_rcx(p);
        }
        self.fast_ret(p);
    }

    /// Checks that boxed argument `a` is an evaluated WHNF (tag != 0), branching to `slow` otherwise.
    fn emit_fast_kind_check(&mut self, a: &Atom, kind: u8, p: Pos, slow: &str) {
        if is_raw(a)
            || matches!(a, Atom::Lit(_))
            || matches!(a, Atom::Slot(s) if self.known_kind.get(s) == Some(&KnownVal::Kind(kind)))
        {
            return;
        }
        let reg = match a {
            Atom::Slot(s)
                if *s & RAW == 0
                    && !self.known_kind.get(s).is_some_and(KnownVal::is_deferred) =>
            {
                if let Some(r) = self.cached(*s) {
                    r
                } else {
                    self.load(a, p, "%rax");
                    "%rax"
                }
            }
            _ => {
                self.load(a, p, "%rax");
                "%rax"
            }
        };
        if kind == ADDR {
            self.emit_tag1_kind_check(reg, ADDR, slow, slow);
        } else {
            self.emit_whnf_tag_check(reg, slow);
        }
        self.fast_slow_used = true;
        if let Atom::Slot(s) = *a {
            if s != 0
                && s & RAW == 0
                && !matches!(self.known_kind.get(&s), Some(KnownVal::StaticCon(_)))
                && !self.fast_checked_slots.iter().any(|&(cs, _)| cs == s)
            {
                self.fast_checked_slots.push((s, kind));
            }
        }
    }

    /// Resolves an `Addr#` atom (static literal or checked `ADDR` cell) to its effective raw
    /// address in `%rax`, clobbering `%rcx` (and preserving `%rdx`).
    fn emit_load_resolved_addr_rax(&mut self, a: &Atom, p: Pos) {
        if let Atom::Lit(SLit::Addr(s)) = a {
            let mut bytes = addr_literal_bytes(s);
            bytes.push(0);
            let t = self.string_label(&bytes);
            self.emit(&format!("leaq {t}(%rip), %rax"));
        } else {
            self.load(a, p, "%rax");
            self.emit_resolve_addr_rax();
        }
    }

    /// Static 3-word `nullAddr#` (`ADDR` cell with `base = 0, off = 0`) in `.data.rel.ro`.
    fn static_null_addr(&mut self) -> String {
        if let Some(lbl) = &self.static_null_addr {
            return lbl.clone();
        }
        let lbl = self.label("nulladdr");
        self.rel_cons.push((
            lbl.clone(),
            StaticConHdr::Raw(header(ADDR, 2, 0)),
            vec!["0".into(), "0".into()],
        ));
        let tagged = format!("{lbl}+1");
        self.static_null_addr = Some(tagged.clone());
        tagged
    }

    /// Inline `Addr#`, `ByteArray#`, `Array#`, `SmallArray#`, `touch#`, and `seq#` primops.
    fn addr_touch_fast_path(&mut self, name: &str, args: &[Atom], p: Pos, slow: &str) -> bool {
        // Int#-returning primops (support both `raw_dest.is_some()` and boxed destinations).
        let addr_cmp = match name {
            "eqAddr#" => Some("e"),
            "neAddr#" => Some("ne"),
            "ltAddr#" => Some("b"),
            "leAddr#" => Some("be"),
            "gtAddr#" => Some("a"),
            "geAddr#" => Some("ae"),
            _ => None,
        };
        if let Some(cc) = addr_cmp {
            if args.len() != 2
                || args.iter().any(|a| is_raw(a) || matches!(a, Atom::Lit(l) if !matches!(l, SLit::Addr(_))))
            {
                return false;
            }
            for a in args {
                if !matches!(a, Atom::Lit(SLit::Addr(_))) {
                    self.emit_fast_kind_check(a, ADDR, p, slow);
                }
            }
            self.emit_load_resolved_addr_rax(&args[0], p);
            self.emit("movq %rax, %rdx");
            self.emit_load_resolved_addr_rax(&args[1], p);
            self.emit("cmpq %rax, %rdx");
            if self.raw_dest.is_some() {
                self.emit(&format!("set{cc} %cl"));
                self.emit("movzbl %cl, %ecx");
                self.finish_int_rcx(p);
            } else {
                let (zero, one) = self.bool_cells();
                self.emit(&format!("leaq {zero}(%rip), %r14"));
                self.emit(&format!("leaq {one}(%rip), %rax"));
                self.emit(&format!("cmov{cc}q %rax, %r14"));
                self.fast_ret(p);
            }
            return true;
        }
        if name == "minusAddr#" && args.len() == 2 {
            if args.iter().any(|a| is_raw(a) || matches!(a, Atom::Lit(l) if !matches!(l, SLit::Addr(_)))) {
                return false;
            }
            for a in args {
                if !matches!(a, Atom::Lit(SLit::Addr(_))) {
                    self.emit_fast_kind_check(a, ADDR, p, slow);
                }
            }
            self.emit_load_resolved_addr_rax(&args[0], p);
            self.emit("movq %rax, %rdx");
            self.emit_load_resolved_addr_rax(&args[1], p);
            self.emit("movq %rdx, %rcx");
            self.emit("subq %rax, %rcx");
            self.finish_int_rcx(p);
            return true;
        }
        if name == "addr2Int#" && args.len() == 1 {
            if is_raw(&args[0]) || matches!(&args[0], Atom::Lit(l) if !matches!(l, SLit::Addr(_))) {
                return false;
            }
            if !matches!(args[0], Atom::Lit(SLit::Addr(_))) {
                self.emit_fast_kind_check(&args[0], ADDR, p, slow);
            }
            self.emit_load_resolved_addr_rax(&args[0], p);
            self.emit("movq %rax, %rcx");
            self.finish_int_rcx(p);
            return true;
        }
        if matches!(name, "sizeofByteArray#" | "sizeofMutableByteArray#") && args.len() == 1 {
            if is_raw(&args[0]) || matches!(args[0], Atom::Lit(_)) {
                return false;
            }
            self.emit_fast_kind_check(&args[0], BYTES, p, slow);
            self.load(&args[0], p, "%rax");
            self.emit("movq -1(%rax), %rcx");
            self.emit("shrq $32, %rcx");
            self.finish_int_rcx(p);
            return true;
        }
        if matches!(
            name,
            "sizeofArray#" | "sizeofMutableArray#" | "sizeofSmallArray#" | "sizeofSmallMutableArray#"
        ) && args.len() == 1
        {
            if is_raw(&args[0]) || matches!(args[0], Atom::Lit(_)) {
                return false;
            }
            self.emit_fast_kind_check(&args[0], ARRAY, p, slow);
            self.load(&args[0], p, "%rax");
            self.emit("movl -1(%rax), %ecx");
            self.emit("shrl $8, %ecx");
            self.finish_int_rcx(p);
            return true;
        }
        if name == "dataToTag#"
            && args.len() == 1
            && !self.con_tags.contains_key("Base.True")
            && !self.con_ids.contains_key("Base.True")
        {
            if is_raw(&args[0]) || matches!(args[0], Atom::Lit(_)) {
                return false;
            }
            self.load(&args[0], p, "%rax");
            self.emit_whnf_tag_check("%rax", slow);
            self.fast_slow_used = true;
            let true_id = self.con_id("GHC.Types.True");
            self.emit("andq $-8, %rax");
            let _ = writeln!(self.out, "    movabsq ${}, %rcx", header(CON, 0, true_id as u64));
            self.emit("cmpq %rcx, (%rax)");
            if self.raw_dest.is_some() {
                self.emit("sete %cl");
                self.emit("movzbl %cl, %ecx");
                self.finish_int_rcx(p);
            } else {
                let (zero, one) = self.bool_cells();
                self.emit(&format!("leaq {zero}(%rip), %r14"));
                self.emit(&format!("leaq {one}(%rip), %rax"));
                self.emit("cmoveq %rax, %r14");
                self.fast_ret(p);
            }
            return true;
        }
        if name == "compareByteArrays#" && args.len() == 5 {
            if is_raw(&args[0])
                || matches!(args[0], Atom::Lit(_))
                || is_raw(&args[2])
                || matches!(args[2], Atom::Lit(_))
                || matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                || matches!(&args[3], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                || matches!(&args[4], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                || (!p.f.has_closure && args.iter().any(|a| matches!(a, Atom::Free(_))))
            {
                return false;
            }
            self.emit_fast_kind_check(&args[0], BYTES, p, slow);
            self.emit_fast_kind_check(&args[1], INT, p, slow);
            self.emit_fast_kind_check(&args[2], BYTES, p, slow);
            self.emit_fast_kind_check(&args[3], INT, p, slow);
            self.emit_fast_kind_check(&args[4], INT, p, slow);
            let done_lbl = self.label("cmpba_done");
            self.operand(&args[4], p, "%rdx");
            self.emit("xorl %ecx, %ecx");
            self.emit("testq %rdx, %rdx");
            let _ = writeln!(self.out, "    jle {done_lbl}");
            self.operand(&args[1], p, "%rcx");
            self.load(&args[0], p, "%rax");
            self.emit("leaq 7(%rax,%rcx), %r14");
            self.operand(&args[3], p, "%rcx");
            self.load(&args[2], p, "%rax");
            self.emit("leaq 7(%rax,%rcx), %rax");
            let save_regs: Vec<&'static str> = self.cache.iter().map(|c| c.reg).collect();
            self.emit_leaf_c_call("memcmp", 3, &save_regs);
            self.emit("testl %eax, %eax");
            self.emit("setg %cl");
            self.emit("movzbl %cl, %ecx");
            self.emit("movq $-1, %rax");
            self.emit("cmovlq %rax, %rcx");
            self.put_label(&done_lbl);
            self.finish_int_rcx(p);
            return true;
        }

        // Remaining primops return boxed pointers (`()`, `Addr#`, `(# s, v #)`, or WHNF element).
        if self.raw_dest.is_some() {
            return false;
        }
        if name == "touch#" && args.len() == 2 {
            let unit = self.con_id("Builtin.()");
            let cell = self.nullary_con(unit);
            self.emit(&format!("leaq {cell}(%rip), %r14"));
            self.fast_ret(p);
            return true;
        }
        if name == "nullAddr#" && args.is_empty() {
            let lbl = self.static_null_addr();
            self.emit(&format!("leaq {lbl}(%rip), %r14"));
            self.fast_ret(p);
            return true;
        }
        if name == "plusAddr#" && args.len() == 2 {
            let base_lit_addr = matches!(args[0], Atom::Lit(SLit::Addr(_)));
            if (matches!(args[0], Atom::Lit(_)) && !base_lit_addr)
                || is_raw(&args[0])
                || matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
            {
                return false;
            }
            if !base_lit_addr {
                self.emit_fast_kind_check(&args[0], ADDR, p, slow);
            }
            self.emit_fast_kind_check(&args[1], INT, p, slow);
            // Allocate first: GC may move `args[0]` and its `base` pointer.
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.operand(&args[1], p, "%rdx");
            self.load(&args[0], p, "%rax");
            self.emit("movq 7(%rax), %rcx");
            self.emit("addq 15(%rax), %rdx");
            self.emit(&format!("movq ${}, (%r14)", header(ADDR, 2, 0)));
            self.emit("movq %rcx, 8(%r14)");
            self.emit("movq %rdx, 16(%r14)");
            self.emit("incq %r14");
            self.fast_ret(p);
            return true;
        }
        if name == "int2Addr#" && args.len() == 1 {
            if matches!(&args[0], Atom::Lit(l) if !matches!(l, SLit::Int(_))) {
                return false;
            }
            self.emit_fast_kind_check(&args[0], INT, p, slow);
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.operand(&args[0], p, "%rcx");
            self.emit(&format!("movq ${}, (%r14)", header(ADDR, 2, 0)));
            self.emit("movq $0, 8(%r14)");
            self.emit("movq %rcx, 16(%r14)");
            self.emit("incq %r14");
            self.fast_ret(p);
            return true;
        }
        if matches!(name, "byteArrayContents#" | "mutableByteArrayContents#") && args.len() == 1 {
            if is_raw(&args[0]) || matches!(args[0], Atom::Lit(_)) {
                return false;
            }
            self.emit_fast_kind_check(&args[0], BYTES, p, slow);
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.load(&args[0], p, "%rcx");
            self.emit(&format!("movq ${}, (%r14)", header(ADDR, 2, 0)));
            self.emit("movq %rcx, 8(%r14)");
            self.emit("movq $0, 16(%r14)");
            self.emit("incq %r14");
            self.fast_ret(p);
            return true;
        }
        if matches!(
            name,
            "unsafeFreezeByteArray#"
                | "unsafeThawByteArray#"
                | "unsafeFreezeArray#"
                | "unsafeThawArray#"
                | "unsafeFreezeSmallArray#"
                | "unsafeThawSmallArray#"
        ) && args.len() == 2
        {
            if is_raw(&args[0]) || matches!(args[0], Atom::Lit(_)) {
                return false;
            }
            let kind = if name.contains("ByteArray") { BYTES } else { ARRAY };
            self.emit_fast_kind_check(&args[0], kind, p, slow);
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, (%r14)");
            self.emit("movq $0, 8(%r14)");
            self.load(&args[0], p, "%rcx");
            self.emit("movq %rcx, 16(%r14)");
            self.emit(&format!("addq ${pair_tag}, %r14"));
            self.fast_ret(p);
            return true;
        }
        if name == "seq#" && args.len() == 2 {
            if is_raw(&args[0]) || matches!(&args[0], Atom::Lit(l) if !is_static_slit(l)) {
                return false;
            }
            let already_whnf = matches!(args[0], Atom::Lit(_))
                || matches!(&args[0], Atom::Slot(s) if self.known_kind.contains_key(s));
            if !already_whnf {
                self.load(&args[0], p, "%rax");
                self.emit("testb $7, %al");
                self.emit(&format!("jz {slow}"));
                self.fast_slow_used = true;
            }
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, (%r14)");
            self.emit("movq $0, 8(%r14)");
            self.load(&args[0], p, "%rcx");
            self.emit("movq %rcx, 16(%r14)");
            self.emit(&format!("addq ${pair_tag}, %r14"));
            self.fast_ret(p);
            return true;
        }
        if matches!(name, "indexArray#" | "indexSmallArray#") && args.len() == 2 {
            if is_raw(&args[0])
                || matches!(args[0], Atom::Lit(_))
                || matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
            {
                return false;
            }
            self.emit_fast_kind_check(&args[0], ARRAY, p, slow);
            self.emit_fast_kind_check(&args[1], INT, p, slow);
            self.operand(&args[1], p, "%rdx");
            self.load(&args[0], p, "%rax");
            self.emit("movq 7(%rax,%rdx,8), %r14");
            self.emit("testb $7, %r14b");
            self.emit(&format!("jz {slow}"));
            self.fast_slow_used = true;
            self.fast_ret(p);
            return true;
        }
        if matches!(name, "readArray#" | "readSmallArray#") && args.len() == 3 {
            if is_raw(&args[0])
                || matches!(args[0], Atom::Lit(_))
                || matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
            {
                return false;
            }
            self.emit_fast_kind_check(&args[0], ARRAY, p, slow);
            self.emit_fast_kind_check(&args[1], INT, p, slow);
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            self.operand(&args[1], p, "%rdx");
            self.load(&args[0], p, "%rax");
            self.emit("movq 7(%rax,%rdx,8), %rcx");
            self.emit(&format!("movabsq ${}, %rdx", header(CON, 2, pair as u64)));
            self.emit("movq %rdx, (%r14)");
            self.emit("movq $0, 8(%r14)");
            self.emit("movq %rcx, 16(%r14)");
            self.emit(&format!("addq ${pair_tag}, %r14"));
            self.fast_ret(p);
            return true;
        }
        if matches!(name, "writeArray#" | "writeSmallArray#") && args.len() == 4 {
            if is_raw(&args[0])
                || matches!(args[0], Atom::Lit(_))
                || matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                || is_raw(&args[2])
                || matches!(&args[2], Atom::Lit(l) if !is_static_slit(l))
            {
                return false;
            }
            self.emit_fast_kind_check(&args[0], ARRAY, p, slow);
            self.emit_fast_kind_check(&args[1], INT, p, slow);
            self.operand(&args[1], p, "%rdx");
            self.load(&args[0], p, "%rax");
            self.load(&args[2], p, "%rcx");
            self.emit("movq %rcx, 7(%rax,%rdx,8)");
            self.write_barrier("%rax", "%rcx");
            let unit = self.con_id("Builtin.()");
            let cell = self.nullary_con(unit);
            self.emit(&format!("leaq {cell}(%rip), %r14"));
            self.fast_ret(p);
            return true;
        }
        false
    }

    /// `index/read/write` on `ByteArray#` and `OffAddr#` (including unaligned `Word8ArrayAs*#` /
    /// `Word8OffAddrAs*#`) inline; otherwise control goes to `slow`, the runtime's primitive.
    fn bytes_fast_path(&mut self, name: &str, args: &[Atom], p: Pos, slow: &str) -> bool {
        let Some((access, elem)) = ["index", "read", "write"].iter().find_map(|a| name.strip_prefix(a).map(|r| (*a, r))) else {
            return false;
        };
        if self.raw_dest.is_some() && access != "index" {
            return false;
        }
        let Some(op) = bytes_elem_ops(elem) else {
            return false;
        };
        let arity = match access {
            "index" => 2,
            "read" => 3,
            _ => 4,
        };
        if args.len() != arity || is_raw(&args[0]) {
            return false;
        }
        let base_lit_addr = match &args[0] {
            Atom::Lit(SLit::Addr(s)) if op.on_addr => Some(s.as_str()),
            Atom::Lit(_) => return false,
            _ => None,
        };
        if matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_))) {
            return false;
        }
        if access == "write" && matches!(&args[2], Atom::Lit(l) if !op.val_lit_ok(l)) {
            return false;
        }
        let base_kind = op.base_kind();
        if base_lit_addr.is_none() {
            self.emit_fast_kind_check(&args[0], base_kind, p, slow);
        }
        let check_kinds: &[(&Atom, u8)] = if access == "write" {
            &[(&args[1], INT), (&args[2], op.val_kind)]
        } else {
            &[(&args[1], INT)]
        };
        for &(a, kind) in check_kinds {
            self.emit_fast_kind_check(a, kind, p, slow);
        }
        let element = |g: &mut Self| {
            g.operand(&args[1], p, "%rdx");
            if let Some(s) = base_lit_addr {
                let mut bytes = addr_literal_bytes(s);
                bytes.push(0);
                let t = g.string_label(&bytes);
                g.emit(&format!("leaq {t}(%rip), %rax"));
            } else {
                g.load(&args[0], p, "%rax");
                if op.on_addr {
                    g.emit_resolve_addr_rax();
                }
            }
        };
        if access == "write" {
            // Resolve base/ADDR into %rax before loading the value into %rcx.
            element(self);
            g_write(self, &args[2], p);
            self.emit(&format!("{}, {}", op.store, op.mem_expr("%rdx")));
            let unit = self.con_id("Builtin.()");
            let cell = self.nullary_con(unit);
            self.emit(&format!("leaq {cell}(%rip), %r14"));
            self.fast_ret(p);
            return true;
        }
        if let Some(dest) = self.raw_dest {
            let dest_idx = raw_idx(dest);
            self.xmm_shadow.retain(|&(s, _)| raw_idx(s) != dest_idx);
            if !self.fast_slow_used {
                element(self);
                self.evict_slot(dest);
                let reg = self.fresh_reg(p, &[]);
                op.emit_load(self, "%rdx", reg);
                self.fast_raw_reg = Some(reg);
            } else {
                let reg = CACHE_REGS
                    .iter()
                    .copied()
                    .find(|r| !self.cache.iter().any(|c| c.reg == *r && !same_cache_slot(c.slot, dest)));
                element(self);
                if let Some(reg) = reg {
                    op.emit_load(self, "%rdx", reg);
                    self.fast_raw_reg = Some(reg);
                } else {
                    op.emit_load(self, "%rdx", "%rcx");
                    let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(dest));
                }
            }
            self.fast_ret(p);
            return true;
        }
        if access == "index" && op.val_kind == CHAR && op.width == 1 {
            // 1-byte Char always fits in static `hsc_charlike` (0..255): zero allocation.
            self.uses_charlike = true;
            element(self);
            op.emit_load(self, "%rdx", "%rcx");
            self.emit("shlq $4, %rcx");
            self.emit("leaq hsc_charlike+1(%rip), %r14");
            self.emit("addq %rcx, %r14");
            self.fast_ret(p);
            return true;
        }
        if access == "index" && op.val_kind == INT && op.width == 1 {
            // 1-byte Word8 (0..255) / Int8 (-128..127) always fits in static `hsc_intlike`: zero allocation.
            self.uses_intlike = true;
            element(self);
            op.emit_load(self, "%rdx", "%rcx");
            self.emit(&format!("addq ${}, %rcx", -INTLIKE_LO));
            self.emit("shlq $4, %rcx");
            self.emit("leaq hsc_intlike+1(%rip), %r14");
            self.emit("addq %rcx, %r14");
            self.fast_ret(p);
            return true;
        }
        if access == "index" && op.val_kind == INT {
            // Multi-byte integer index loads (Int16/Int32/Int64/Word16/Word32/Word64): reuse
            // static `hsc_intlike` (-128..=1023) before heap-allocating a 2-word INT cell.
            element(self);
            op.emit_load(self, "%rdx", "%rcx");
            self.box_int_rcx(p);
            self.fast_ret(p);
            return true;
        }
        if access == "read" && op.width == 1 && (op.val_kind == CHAR || op.val_kind == INT) {
            // 1-byte read uses static `hsc_charlike`/`hsc_intlike`, allocating only the 3-word pair.
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.alloc(3, p);
            self.emit("movq %rax, %r14");
            element(self);
            op.emit_load(self, "%rdx", "%rcx");
            if op.val_kind == CHAR {
                self.uses_charlike = true;
                self.emit("shlq $4, %rcx");
                self.emit("leaq hsc_charlike+1(%rip), %rax");
                self.emit("addq %rcx, %rax");
            } else {
                self.uses_intlike = true;
                self.emit(&format!("addq ${}, %rcx", -INTLIKE_LO));
                self.emit("shlq $4, %rcx");
                self.emit("leaq hsc_intlike+1(%rip), %rax");
                self.emit("addq %rcx, %rax");
            }
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, (%r14)");
            self.emit("movq $0, 8(%r14)");
            self.emit("movq %rax, 16(%r14)");
            self.emit(&format!("addq ${pair_tag}, %r14"));
            self.fast_ret(p);
            return true;
        }
        // The result's cell (and for a read its pair with the state token) first: the allocation
        // may move the array/address.
        // The new object is held in %r14 (the result register; the cache registers may hold
        // raw operands, and `load` writes only its target).
        let words = if access == "read" { 5 } else { 2 };
        self.alloc(words, p);
        self.emit("movq %rax, %r14");
        element(self);
        op.emit_load(self, "%rdx", "%rcx");
        self.emit(&format!("movq ${}, (%r14)", header(op.val_kind, 1, 0)));
        self.emit("movq %rcx, 8(%r14)");
        if access == "read" {
            let pair = self.con_id("Builtin.(,)");
            let pair_tag = self.con_tag("Builtin.(,)");
            self.emit(&format!("movabsq ${}, %rcx", header(CON, 2, pair as u64)));
            self.emit("movq %rcx, 16(%r14)");
            self.emit("movq $0, 24(%r14)");
            self.emit("leaq 1(%r14), %rcx");
            self.emit("movq %rcx, 32(%r14)");
            self.emit(&format!("addq ${}, %r14", 16 + pair_tag as usize));
        } else {
            self.emit("incq %r14");
        }
        self.fast_ret(p);
        true
    }

    /// Inline small-`Integer` (`IS`) fast path for hot `Integer` arithmetic, comparisons, and
    /// `Int#` conversions: validates `IS` + `INT` tags inline and falls back to `slow` on big
    /// integers, unforced thunks, or signed 64-bit overflow.
    fn integer_fast_path(&mut self, name: &str, args: &[Atom], p: Pos, slow: &str) -> bool {
        let dest = self.raw_dest;
        if name == "intToInteger" {
            if args.len() != 1 || dest.is_some() {
                return false;
            }
            match &args[0] {
                Atom::Lit(SLit::Int(v)) => {
                    self.literal(&SLit::Integer(v.to_string()), p, "%r14");
                    self.fast_ret(p);
                    return true;
                }
                Atom::Lit(_) => return false,
                Atom::Slot(k) if *k & RAW != 0 => {
                    let is_id = self.con_id("GHC.Num.Integer.IS");
                    let is_tag = self.con_tag("GHC.Num.Integer.IS");
                    let hdr_is = header(CON, 1, is_id as u64);
                    self.alloc(4, p);
                    let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                    let _ = writeln!(self.out, "    movq ${}, (%rax)", header(INT, 1, 0));
                    let _ = writeln!(self.out, "    movq {src}, %rcx");
                    self.emit("movq %rcx, 8(%rax)");
                    let _ = writeln!(self.out, "    movabsq ${hdr_is}, %rcx");
                    self.emit("movq %rcx, 16(%rax)");
                    self.emit("leaq 1(%rax), %rcx");
                    self.emit("movq %rcx, 24(%rax)");
                    let _ = writeln!(self.out, "    leaq {}(%rax), %r14", 16 + is_tag as usize);
                    self.fast_ret(p);
                    return true;
                }
                _ => {
                    let is_id = self.con_id("GHC.Num.Integer.IS");
                    let is_tag = self.con_tag("GHC.Num.Integer.IS");
                    let hdr_is = header(CON, 1, is_id as u64);
                    self.load(&args[0], p, "%rax");
                    self.emit_whnf_tag_check("%rax", slow);
                    self.fast_slow_used = true;
                    self.alloc(2, p);
                    let _ = writeln!(self.out, "    movabsq ${hdr_is}, %rcx");
                    self.emit("movq %rcx, (%rax)");
                    self.load(&args[0], p, "%rdx");
                    self.emit("movq %rdx, 8(%rax)");
                    let _ = writeln!(self.out, "    leaq {is_tag}(%rax), %r14");
                    self.fast_ret(p);
                    return true;
                }
            }
        }

        enum IOp {
            Bin(&'static str, bool), // (insn, can_overflow)
            Neg,
            Abs,
            Signum,
            Cmp(&'static str),
            ToInt,
        }
        let op = match name {
            "integerAdd" => IOp::Bin("addq", true),
            "integerSub" => IOp::Bin("subq", true),
            "integerMul" => IOp::Bin("imulq", true),
            "integerAnd" => IOp::Bin("andq", false),
            "integerOr" => IOp::Bin("orq", false),
            "integerXor" => IOp::Bin("xorq", false),
            "integerNegate" => IOp::Neg,
            "integerAbs" => IOp::Abs,
            "integerSignum" => IOp::Signum,
            "integerEq" => IOp::Cmp("cmoveq"),
            "integerLt" => IOp::Cmp("cmovlq"),
            "integerLe" => IOp::Cmp("cmovleq"),
            "integerToInt" => IOp::ToInt,
            _ => return false,
        };
        let arity = match op {
            IOp::Neg | IOp::Abs | IOp::Signum | IOp::ToInt => 1,
            IOp::Bin(..) | IOp::Cmp(_) => 2,
        };
        if args.len() != arity || (dest.is_some() && !matches!(op, IOp::ToInt)) {
            return false;
        }
        let small_lit = |a: &Atom| match a {
            Atom::Lit(SLit::Integer(s)) => s.parse::<i64>().ok(),
            _ => None,
        };
        if args.iter().any(|a| is_raw(a) || (matches!(a, Atom::Lit(_)) && small_lit(a).is_none())) {
            return false;
        }
        let is_id = self.con_id("GHC.Num.Integer.IS");
        let is_tag = self.con_tag("GHC.Num.Integer.IS");
        let unique_is = self.con_tag_is_unique("GHC.Num.Integer.IS");
        let hdr_is = header(CON, 1, is_id as u64);

        // Validate every non-literal operand is an `IS` cell holding an evaluated `INT` cell.
        let mut need_hdr = !unique_is;
        for a in args {
            if small_lit(a).is_some() {
                continue;
            }
            if need_hdr {
                let _ = writeln!(self.out, "    movabsq ${hdr_is}, %rcx");
                need_hdr = false;
            }
            self.load(a, p, "%rax");
            if unique_is {
                let _ = writeln!(self.out, "    leaq -{is_tag}(%rax), %rdx");
                self.emit("testb $7, %dl");
                let _ = writeln!(self.out, "    jnz {slow}");
                self.emit("movq 8(%rdx), %rax");
            } else {
                let _ = writeln!(self.out, "    subq ${is_tag}, %rax");
                self.emit("testb $7, %al");
                let _ = writeln!(self.out, "    jnz {slow}");
                self.emit("cmpq %rcx, (%rax)");
                let _ = writeln!(self.out, "    jne {slow}");
                self.emit("movq 8(%rax), %rax");
            }
            self.emit_whnf_tag_check("%rax", slow);
            self.fast_slow_used = true;
        }

        if matches!(op, IOp::ToInt) {
            match small_lit(&args[0]) {
                Some(v) => match dest {
                    Some(d) => {
                        if i32::try_from(v).is_ok() {
                            let _ = writeln!(self.out, "    movq ${v}, {}", p.slot(d));
                        } else {
                            let _ = writeln!(self.out, "    movabsq ${}, %rcx", v as u64);
                            let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(d));
                        }
                    }
                    None => {
                        let lbl = self.static_cell(INT, v as u64);
                        let _ = writeln!(self.out, "    leaq {lbl}(%rip), %r14");
                    }
                },
                None => match dest {
                    // `%rax` already holds the validated tagged `INT` cell pointer from the check above.
                    Some(d) => {
                        self.emit("movq 7(%rax), %rcx");
                        let _ = writeln!(self.out, "    movq %rcx, {}", p.slot(d));
                    }
                    None => self.emit("movq %rax, %r14"),
                },
            }
            self.fast_ret(p);
            return true;
        }

        let load_val = |g: &mut Gen, a: &Atom, reg: &str| match small_lit(a) {
            Some(v) if i32::try_from(v).is_ok() => {
                let _ = writeln!(g.out, "    movq ${v}, {reg}");
            }
            Some(v) => {
                let _ = writeln!(g.out, "    movabsq ${}, {reg}", v as u64);
            }
            None => {
                g.load(a, p, reg);
                let _ = writeln!(g.out, "    movq {}({reg}), {reg}", 8 - is_tag as i64);
                let _ = writeln!(g.out, "    movq 7({reg}), {reg}");
            }
        };

        if matches!(op, IOp::Signum) {
            load_val(self, &args[0], "%rcx");
            let z = self.static_literal_label(&SLit::Integer("0".into())).expect("small static int");
            let pos = self.static_literal_label(&SLit::Integer("1".into())).expect("small static int");
            let neg = self.static_literal_label(&SLit::Integer("-1".into())).expect("small static int");
            self.emit("testq %rcx, %rcx");
            let _ = writeln!(self.out, "    leaq {z}(%rip), %r14");
            let _ = writeln!(self.out, "    leaq {pos}(%rip), %rax");
            self.emit("cmovgq %rax, %r14");
            let _ = writeln!(self.out, "    leaq {neg}(%rip), %rax");
            self.emit("cmovlq %rax, %r14");
            self.fast_ret(p);
            return true;
        }

        if let IOp::Cmp(cmov) = op {
            load_val(self, &args[0], "%rcx");
            match small_lit(&args[1]) {
                Some(v) if i32::try_from(v).is_ok() => {
                    let _ = writeln!(self.out, "    cmpq ${v}, %rcx");
                }
                _ => {
                    load_val(self, &args[1], "%rdx");
                    self.emit("cmpq %rdx, %rcx");
                }
            }
            let t = self.con_id("GHC.Types.True");
            let f = self.con_id("GHC.Types.False");
            let (t, f) = (self.nullary_con(t), self.nullary_con(f));
            let _ = writeln!(self.out, "    leaq {f}(%rip), %r14");
            let _ = writeln!(self.out, "    leaq {t}(%rip), %rax");
            let _ = writeln!(self.out, "    {cmov} %rax, %r14");
            self.fast_ret(p);
            return true;
        }

        // Arithmetic/bitwise (`Add`, `Sub`, `Mul`, `And`, `Or`, `Xor`, `Neg`, `Abs`): allocate
        // 4 words (INT + IS) before reloading operands so any GC moves them safely; on signed
        // overflow roll back `%r12` and fall back. Kept in %r14 so all `CACHE_REGS` survive intact.
        self.alloc(4, p);
        self.emit("movq %rax, %r14");
        load_val(self, &args[0], "%rcx");
        let can_overflow = match op {
            IOp::Bin(ins @ ("addq" | "subq" | "andq" | "orq" | "xorq"), ov) => {
                match small_lit(&args[1]) {
                    Some(v) if i32::try_from(v).is_ok() => {
                        let _ = writeln!(self.out, "    {ins} ${v}, %rcx");
                    }
                    _ => {
                        load_val(self, &args[1], "%rdx");
                        let _ = writeln!(self.out, "    {ins} %rdx, %rcx");
                    }
                }
                ov
            }
            IOp::Bin(ins, ov) => {
                load_val(self, &args[1], "%rdx");
                let _ = writeln!(self.out, "    {ins} %rdx, %rcx");
                ov
            }
            IOp::Neg => {
                self.emit("negq %rcx");
                true
            }
            IOp::Abs => {
                // `negq %rcx`: sets OF=1 iff input was `i64::MIN`; sets SF=1 iff input was > 0
                // (so `cmovsq %rdx, %rcx` restores the original positive value).
                self.emit("movq %rcx, %rdx");
                self.emit("negq %rcx");
                self.emit("cmovsq %rdx, %rcx");
                true
            }
            IOp::Cmp(_) | IOp::Signum | IOp::ToInt => unreachable!(),
        };
        if can_overflow {
            let ovf = self.label("iovf");
            let _ = writeln!(self.out, "    jo {ovf}");
            self.fast_slow_used = true;
            self.emit_cold(|g| {
                g.put_label(&ovf);
                g.emit("subq $32, %r12");
                let _ = writeln!(g.out, "    jmp {slow}");
            });
        }
        let _ = writeln!(self.out, "    movq ${}, (%r14)", header(INT, 1, 0));
        self.emit("movq %rcx, 8(%r14)");
        let _ = writeln!(self.out, "    movabsq ${hdr_is}, %rcx");
        self.emit("movq %rcx, 16(%r14)");
        self.emit("leaq 1(%r14), %rcx");
        self.emit("movq %rcx, 24(%r14)");
        self.emit(&format!("addq ${}, %r14", 16 + is_tag as usize));
        self.fast_ret(p);
        true
    }

    /// The number an operand of an inline primitive holds: a raw slot's, or a boxed cell's.
    fn operand(&mut self, a: &Atom, p: Pos, reg: &str) {
        match a {
            Atom::Slot(k) if k & RAW != 0 => {
                let src = self.cached(*k).map(str::to_owned).unwrap_or_else(|| p.slot(*k));
                self.emit(&format!("movq {src}, {reg}"));
                return;
            }
            Atom::Slot(k) if !self.known_kind.get(k).is_some_and(KnownVal::is_deferred) => {
                if let Some(r) = self.cached(*k) {
                    self.emit(&format!("movq 7({r}), {reg}"));
                    return;
                }
            }
            _ => match self.atom_lit(a) {
                Some(SLit::Int(v)) => {
                    let v = *v;
                    self.mov_src(Src::Imm(v), reg);
                    return;
                }
                Some(SLit::Char(c)) => {
                    self.emit(&format!("movq ${}, {reg}", crate::syntax::lexer::char_code(*c)));
                    return;
                }
                Some(SLit::Double(d)) => {
                    let bits = d.to_bits() as i64;
                    self.mov_src(Src::Imm(bits), reg);
                    return;
                }
                _ => {}
            },
        }
        self.load(a, p, reg);
        self.emit(&format!("movq 7({reg}), {reg}"));
    }

    /// The slots used after a case's scrutinee: by its alternatives (excluding `bslot` and any
    /// constructor pattern slots bound by each alternative) and, for a case in a scrutinee, by
    /// what follows the enclosing one.
    fn case_live(&self, alts: &[SAlt], bslot: u32, p: Pos) -> crate::fx::FxHashSet<u32> {
        let mut live = crate::fx::FxHashSet::default();
        for a in alts {
            match a {
                SAlt::Con(_, slots, b) => {
                    let mut a_uses = crate::fx::FxHashSet::default();
                    self.slot_uses(b, &mut a_uses);
                    for &sl in slots {
                        if sl != UNUSED_SLOT {
                            a_uses.retain(|&s| s == ALL_LIVE || !same_cache_slot(s, sl));
                        }
                    }
                    live.extend(a_uses);
                }
                SAlt::Lit(_, b) | SAlt::Default(b) => self.slot_uses(b, &mut live),
            }
        }
        if bslot != UNUSED_SLOT {
            live.retain(|&s| s == ALL_LIVE || !same_cache_slot(s, bslot));
        }
        if p.mode == Mode::Scrut {
            if let Some(outer) = self.live.last() {
                live.extend(outer.iter().copied());
            }
        }
        live
    }

    /// In a scrutinee (the frame stays while the callee runs), clears the frame slots among
    /// `atoms` that nothing uses after it returns, so that the frame does not keep what the
    /// callee no longer needs (a `forM_` chain of actions, say) alive.
    fn clear_dead(&mut self, atoms: &[Atom], p: Pos) {
        if p.mode != Mode::Scrut || self.skip_clear_dead {
            return;
        }
        let Some(live) = self.live.last() else { return };
        if live.contains(&ALL_LIVE) {
            return;
        }
        let mut dead: Vec<u32> = atoms
            .iter()
            .filter_map(|a| match a {
                Atom::Slot(k) if *k != 0 && k & RAW == 0 && !live.contains(k) => Some(*k),
                _ => None,
            })
            .collect();
        dead.sort_unstable();
        dead.dedup();
        for k in dead {
            if self.cur_nslots <= SAFE_SLOTS_MAX && k > p.f.a && !self.safe_slots.get(k) {
                self.evict_slot(k);
                self.known_kind.remove(&k);
                continue;
            }
            self.emit(&format!("movq $0, {}", p.slot(k)));
            self.evict_slot(k);
            self.mark_slot_safe(k);
            self.known_kind.remove(&k);
        }
    }

    /// Whether a tail-position expression neither allocates on the heap nor pushes a continuation
    /// frame on its fast path before popping the current frame (returning or tail-calling).
    fn expr_gc_free_tail(&self, e: &SExpr) -> bool {
        let static_atom = |a: &Atom| !matches!(a, Atom::Lit(l) if !is_static_slit(l));
        match e {
            SExpr::Atom(a) => {
                if is_raw(a) {
                    self.ret_raw
                } else if let Atom::Lit(l) = a {
                    self.ret_raw || is_static_slit(l)
                } else {
                    true
                }
            }
            SExpr::Con(_, args) => {
                args.is_empty() || (self.ret_pair.is_some() && args.iter().all(static_atom))
            }
            SExpr::App(_, args) | SExpr::CallWorker(_, args) => args.iter().all(static_atom),
            SExpr::Fail(_) => true,
            SExpr::Prim(name, args) => {
                name == "tagToEnum#"
                    || (!self.ret_raw && is_ptr_eq_op(name, args))
                    || (self.ret_raw && total_raw_op(name, args))
            }
            SExpr::Case(scrut, bslot, alts) => {
                let scrut_ok = match scrut.as_ref() {
                    SExpr::Atom(Atom::Slot(_) | Atom::Free(_) | Atom::Global(_)) => true,
                    SExpr::Prim(name, args) => {
                        *bslot & RAW != 0
                            && (total_raw_op(name, args)
                                || is_ptr_eq_op(name, args)
                                || int_op(name).is_some()
                                || double_op(name).is_some())
                    }
                    _ => false,
                };
                scrut_ok
                    && alts.iter().all(|alt| match alt {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                            self.expr_gc_free_tail(b)
                        }
                    })
            }
            SExpr::Join(_, _, code, body) => {
                self.expr_gc_free_tail(code) && self.expr_gc_free_tail(body)
            }
            SExpr::Jump(_, args) => args.iter().all(static_atom),
            SExpr::Let(..) | SExpr::Closure(_) => false,
        }
    }

    /// Whether a tail-position expression can never trigger a full-frame `frame::BODY` GC
    /// (neither via heap allocation nor via a cold thunk/prim slow path) before popping the
    /// current frame. Inner `Case(App/CallWorker)` continuations in frames of `<= 64` words
    /// use `frame::BODY_MAP` with their own live-slot bitmap, so dead pointer slots from an
    /// enclosing `Case` are never retained even without `clear_dead`.
    fn expr_no_full_gc(&self, e: &SExpr, p: Pos) -> bool {
        let static_atom = |a: &Atom| !matches!(a, Atom::Lit(l) if !is_static_slit(l));
        match e {
            SExpr::Atom(a) => {
                if is_raw(a) {
                    self.ret_raw
                } else if let Atom::Lit(l) = a {
                    self.ret_raw || is_static_slit(l)
                } else {
                    true
                }
            }
            SExpr::Con(_, args) => {
                args.is_empty() || (self.ret_pair.is_some() && args.iter().all(static_atom))
            }
            SExpr::App(_, args) | SExpr::CallWorker(_, args) => args.iter().all(static_atom),
            SExpr::Fail(_) => true,
            SExpr::Prim(name, args) => {
                name == "tagToEnum#"
                    || (!self.ret_raw && is_ptr_eq_op(name, args))
                    || (self.ret_raw && total_raw_op(name, args))
            }
            SExpr::Case(scrut, bslot, alts) => {
                let scrut_ok = match scrut.as_ref() {
                    SExpr::App(_, args) | SExpr::CallWorker(_, args) => {
                        p.f.s <= 64 && args.iter().all(static_atom)
                    }
                    SExpr::Atom(Atom::Slot(s)) => *s & RAW != 0,
                    SExpr::Prim(name, args) => {
                        *bslot & RAW != 0 && (total_raw_op(name, args) || is_ptr_eq_op(name, args))
                    }
                    _ => false,
                };
                scrut_ok
                    && alts.iter().all(|alt| match alt {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                            self.expr_no_full_gc(b, p)
                        }
                    })
            }
            SExpr::Join(_, _, code, body) => {
                self.expr_no_full_gc(code, p) && self.expr_no_full_gc(body, p)
            }
            SExpr::Jump(..) | SExpr::Let(..) | SExpr::Closure(_) => false,
        }
    }

    /// The frame slots an expression uses (including the code of the join points it jumps to).
    fn slot_uses(&self, e: &SExpr, out: &mut crate::fx::FxHashSet<u32>) {
        self.slot_uses_in(e, out, &mut HashMap::default());
    }

    /// `slot_uses`, with the uses of the join points defined inside the expression in `local`.
    fn slot_uses_in(
        &self,
        e: &SExpr,
        out: &mut crate::fx::FxHashSet<u32>,
        local: &mut HashMap<u32, crate::fx::FxHashSet<u32>>,
    ) {
        let atom = |a: &Atom, out: &mut crate::fx::FxHashSet<u32>| {
            match a {
                Atom::Slot(k) => {
                    out.insert(*k);
                }
                // A captured variable is read through the closure in slot 0.
                Atom::Free(_) => {
                    out.insert(0);
                }
                _ => {}
            }
        };
        match e {
            SExpr::Atom(a) => atom(a, out),
            SExpr::App(f, args) => {
                atom(f, out);
                args.iter().for_each(|a| atom(a, out));
            }
            SExpr::CallWorker(_, args) => args.iter().for_each(|a| atom(a, out)),
            SExpr::Con(_, args) | SExpr::Prim(_, args) => args.iter().for_each(|a| atom(a, out)),
            SExpr::Let(binds, body) => {
                let mut let_uses = crate::fx::FxHashSet::default();
                for (_, b) in binds {
                    if let SBind::BoxRaw(r) = b {
                        let_uses.insert(*r);
                    } else {
                        b.atoms().iter().for_each(|a| atom(a, &mut let_uses));
                    }
                }
                self.slot_uses_in(body, &mut let_uses, local);
                for (s, _) in binds {
                    let_uses.remove(s);
                }
                out.extend(let_uses);
            }
            SExpr::Case(s, bslot, alts) => {
                let mut alt_uses = crate::fx::FxHashSet::default();
                for a in alts {
                    match a {
                        SAlt::Con(_, slots, b) => {
                            let mut a_uses = crate::fx::FxHashSet::default();
                            self.slot_uses_in(b, &mut a_uses, local);
                            for &sl in slots {
                                if sl & RAW != 0 {
                                    let si = raw_idx(sl);
                                    a_uses.retain(|&k| k == ALL_LIVE || k & RAW == 0 || raw_idx(k) != si);
                                } else {
                                    a_uses.remove(&sl);
                                }
                            }
                            alt_uses.extend(a_uses);
                        }
                        SAlt::Lit(_, b) | SAlt::Default(b) => {
                            self.slot_uses_in(b, &mut alt_uses, local);
                        }
                    }
                }
                if *bslot & RAW != 0 {
                    let b_idx = raw_idx(*bslot);
                    alt_uses.retain(|&k| k == ALL_LIVE || k & RAW == 0 || raw_idx(k) != b_idx);
                } else if *bslot != UNUSED_SLOT {
                    alt_uses.remove(bslot);
                }
                out.extend(alt_uses);
                self.slot_uses_in(s, out, local);
            }
            SExpr::Closure(c) => c.captures.iter().for_each(|a| atom(a, out)),
            SExpr::Fail(_) => {}
            SExpr::Join(id, params, code, body) => {
                // Pre-seed empty uses so self-jumps inside `code` don't poison `ALL_LIVE`.
                local.insert(*id, crate::fx::FxHashSet::default());
                let mut uses = crate::fx::FxHashSet::default();
                self.slot_uses_in(code, &mut uses, local);
                for &p in params {
                    if p & RAW != 0 {
                        let pi = raw_idx(p);
                        uses.retain(|&k| k == ALL_LIVE || k & RAW == 0 || raw_idx(k) != pi);
                    } else {
                        uses.remove(&p);
                    }
                }
                out.extend(uses.iter().copied());
                local.insert(*id, uses);
                self.slot_uses_in(body, out, local);
            }
            SExpr::Jump(id, args) => {
                args.iter().for_each(|a| atom(a, out));
                match local.get(id).or_else(|| self.join_uses.get(id)) {
                    Some(u) => out.extend(u.iter().copied()),
                    // Not known (join points are lowered before their uses, so this should not
                    // happen): everything counts as live.
                    None => {
                        out.insert(ALL_LIVE);
                    }
                }
            }
        }
    }

    /// The end of an inline primitive: its value (in R1) is returned, or, for a case scrutinee
    /// computed in place, goes straight to the alternatives (falling through when `fast_done` is `""`).
    fn fast_ret(&mut self, p: Pos) {
        match self.fast_done.clone() {
            Some(l) if l.is_empty() => {}
            Some(l) => self.emit(&format!("jmp {l}")),
            None => self.ret(p),
        }
    }

    /// The static INT cells 0 and 1, shared by the inline comparisons.
    fn bool_cells(&mut self) -> (String, String) {
        if let Some(c) = &self.bool_cells {
            return c.clone();
        }
        let zero = self.static_cell(INT, 0);
        let one = self.static_cell(INT, 1);
        self.bool_cells = Some((zero.clone(), one.clone()));
        (zero, one)
    }

    /// Loads the frame's GC size word (`mach::TOP`) into `%rax` for an out-of-line runtime stub.
    fn emit_top(&mut self, p: Pos) {
        let top = if p.pushed == 0 { p.f.size_word() } else { 0 };
        if top == 0 {
            self.emit("xorl %eax, %eax");
        } else if top <= u32::MAX as u64 {
            let _ = writeln!(self.out, "    movl ${top}, %eax");
        } else {
            let _ = writeln!(self.out, "    movabsq ${top}, %rax");
        }
    }

    /// Calls an out-of-line runtime stub (`{name}_rt`) that saves HP/SP/TOP, aligns `%rsp`,
    /// calls `{name}` with `%rdi = %rbx`, and reloads HP/HPLIM.
    fn rt_call(&mut self, name: &str, p: Pos, nargs: usize) {
        let _ = nargs;
        self.emit_top(p);
        self.xmm_shadow.clear();
        let _ = writeln!(self.out, "    call {name}_rt");
        self.caf_resume();
    }

    /// Analyzes whether `body` can tail-loop back to `entry_label` (with `self_arity` stack args),
    /// returning `(reaches_self, written_ptr_slot_mask, loop_has_hot_zero)`:
    /// - `reaches_self`: at least one tail self-call exists.
    /// - `written_ptr_slot_mask`: bitmask of local pointer slots (< 64) written on any path that
    ///   can reach a tail self-call.
    /// - `loop_has_hot_zero`: at least one path to a tail self-call hits a hot `zero_unsafe_slots`
    ///   (e.g. a non-inline `Case` scrutinee call), making pre-loop hoisting worthwhile.
    fn analyze_self_loop(&self, entry_label: &str, self_arity: u32, body: &SExpr) -> (bool, u64, bool) {
        fn slot_bit(k: u32) -> u64 {
            if k != UNUSED_SLOT && k & RAW == 0 && k < 64 {
                1u64 << k
            } else {
                0
            }
        }
        fn all_ptr_writes(e: &SExpr) -> u64 {
            match e {
                SExpr::Let(binds, body) => {
                    let mut m = all_ptr_writes(body);
                    for (s, _) in binds {
                        m |= slot_bit(*s);
                    }
                    m
                }
                SExpr::Case(scrut, bslot, alts) => {
                    let mut m = slot_bit(*bslot) | all_ptr_writes(scrut);
                    for a in alts {
                        match a {
                            SAlt::Con(_, slots, b) => {
                                for s in slots {
                                    m |= slot_bit(*s);
                                }
                                m |= all_ptr_writes(b);
                            }
                            SAlt::Lit(_, b) | SAlt::Default(b) => m |= all_ptr_writes(b),
                        }
                    }
                    m
                }
                SExpr::Join(_, params, code, body) => {
                    let mut m = all_ptr_writes(code) | all_ptr_writes(body);
                    for p in params {
                        m |= slot_bit(*p);
                    }
                    m
                }
                _ => 0,
            }
        }
        fn is_non_static_slit(l: &SLit) -> bool {
            !is_static_slit(l)
        }
        fn walk(
            g: &Gen,
            entry_label: &str,
            self_arity: u32,
            e: &SExpr,
            joins: &mut HashMap<u32, (bool, u64, bool)>,
        ) -> (bool, u64, bool) {
            match e {
                SExpr::App(func, args) => {
                    if g.known_global_entry(func, args.len()).is_some_and(|(l, _, _)| l == entry_label)
                        && args.len() == self_arity as usize
                    {
                        (true, 0, false)
                    } else {
                        (false, 0, false)
                    }
                }
                SExpr::CallWorker(w, args) => {
                    if let Some(Some(WorkerInfo { label: l, raw: raw_pos, .. })) = g.workers.get(*w as usize) {
                        let mut reg_raw = 0usize;
                        let mut stack_n = 0u32;
                        for i in 0..args.len() {
                            if raw_pos.get(i).copied().unwrap_or(false) && reg_raw < MAX_REG_RAW_ARGS {
                                reg_raw += 1;
                            } else {
                                stack_n += 1;
                            }
                        }
                        if l == entry_label && stack_n == self_arity {
                            return (true, 0, false);
                        }
                    }
                    (false, 0, false)
                }
                SExpr::Jump(id, _) => joins.get(id).copied().unwrap_or((false, 0, false)),
                SExpr::Let(binds, body) => {
                    let (r, mut w, mut z) = walk(g, entry_label, self_arity, body, joins);
                    if r {
                        for (s, b) in binds {
                            w |= slot_bit(*s);
                            for a in b.atoms() {
                                if let Atom::Lit(l) = a {
                                    if is_non_static_slit(l) {
                                        z = true;
                                    }
                                }
                            }
                        }
                        (true, w, z)
                    } else {
                        (false, 0, false)
                    }
                }
                SExpr::Join(id, params, code, body) => {
                    let (cr, mut cw, cz) = walk(g, entry_label, self_arity, code, joins);
                    if cr {
                        for p in params {
                            cw |= slot_bit(*p);
                        }
                        if count_jumps(code, *id) > 0 {
                            cw |= all_ptr_writes(code);
                        }
                    }
                    joins.insert(*id, (cr, cw, cz));
                    walk(g, entry_label, self_arity, body, joins)
                }
                SExpr::Case(scrut, bslot, alts) => {
                    let mut reaches = false;
                    let mut written = 0u64;
                    let mut hot_zero = false;
                    for a in alts {
                        let (ar, aw, az) = match a {
                            SAlt::Con(_, slots, b) => {
                                let (ar, mut aw, az) = walk(g, entry_label, self_arity, b, joins);
                                if ar {
                                    for s in slots {
                                        aw |= slot_bit(*s);
                                    }
                                }
                                (ar, aw, az)
                            }
                            SAlt::Lit(lit, b) => {
                                let (ar, aw, az) = walk(g, entry_label, self_arity, b, joins);
                                let lit_hot = matches!(
                                    lit,
                                    Lit::Str(_) | Lit::Integer(_) | Lit::Frac(_) | Lit::Addr(_)
                                );
                                (ar, aw, az || lit_hot)
                            }
                            SAlt::Default(b) => walk(g, entry_label, self_arity, b, joins),
                        };
                        if ar {
                            reaches = true;
                            written |= aw;
                            hot_zero |= az;
                        }
                    }
                    if reaches {
                        written |= slot_bit(*bslot) | all_ptr_writes(scrut);
                        let scrut_hot = match scrut.as_ref() {
                            SExpr::App(..)
                            | SExpr::CallWorker(..)
                            | SExpr::Case(..)
                            | SExpr::Let(..)
                            | SExpr::Join(..) => true,
                            SExpr::Atom(Atom::Lit(l)) => is_non_static_slit(l),
                            _ => false,
                        };
                        (true, written, hot_zero || scrut_hot)
                    } else {
                        (false, 0, false)
                    }
                }
                _ => (false, 0, false),
            }
        }
        let mut joins = HashMap::default();
        walk(self, entry_label, self_arity, body, &mut joins)
    }

    /// Returns true if state-token slot `s0` bound by an inline `readMutVar#` or `read*Array#` /
    /// `read*OffAddr#` is never actually read at runtime in `body` (or outer scrutinee continuation):
    /// either unused, or only passed as the ignored state argument to an inline `touch#`,
    /// known-`REF` `readMutVar#` / `writeMutVar#`, or known-`BYTES`/`ADDR` `read*` / `write*`.
    fn state_slot_unused(&self, s0: u32, body: &SExpr, known_slot: Option<(u32, u8)>, p: Pos) -> bool {
        if p.mode == Mode::Scrut
            && self.live.last().is_none_or(|l| l.contains(&s0) || l.contains(&ALL_LIVE))
        {
            return false;
        }
        let non_alloc = |a: &Atom| {
            !is_raw(a)
                && match a {
                    Atom::Lit(l) => is_static_slit(l),
                    _ => true,
                }
        };
        let is_known_kind = |g: &Gen, a: &Atom, kslot: Option<(u32, u8)>, want: u8| -> bool {
            match a {
                Atom::Slot(r) => {
                    kslot == Some((*r, want)) || g.known_kind.get(r) == Some(&KnownVal::Kind(want))
                }
                _ => false,
            }
        };
        let is_known_int = |g: &Gen, a: &Atom, kslot: Option<(u32, u8)>| -> bool {
            is_raw(a)
                || matches!(a, Atom::Lit(SLit::Int(_)))
                || is_known_kind(g, a, kslot, INT)
        };
        fn check(
            g: &Gen,
            e: &SExpr,
            s0: u32,
            kslot: Option<(u32, u8)>,
            non_alloc: &dyn Fn(&Atom) -> bool,
            is_known_kind: &dyn Fn(&Gen, &Atom, Option<(u32, u8)>, u8) -> bool,
            is_known_int: &dyn Fn(&Gen, &Atom, Option<(u32, u8)>) -> bool,
        ) -> bool {
            let mut uses = crate::fx::FxHashSet::default();
            g.slot_uses(e, &mut uses);
            if !uses.contains(&s0) && !uses.contains(&ALL_LIVE) {
                return true;
            }
            match e {
                SExpr::Case(scrut, bslot, alts) => {
                    if let (SExpr::Prim(name, args), [SAlt::Default(inner)]) = (scrut.as_ref(), &alts[..]) {
                        if name == "touch#"
                            && args.len() == 2
                            && !matches!(inner, SExpr::Fail(_))
                            && !matches!(args[0], Atom::Slot(k) if k == s0)
                        {
                            if *bslot == s0 {
                                return true;
                            }
                            let next_k = if kslot.is_some_and(|(kr, _)| kr == *bslot) { None } else { kslot };
                            return check(g, inner, s0, next_k, non_alloc, is_known_kind, is_known_int);
                        }
                        if name == "writeMutVar#"
                            && args.len() == 3
                            && !matches!(inner, SExpr::Fail(_))
                            && is_known_kind(g, &args[0], kslot, REF)
                            && non_alloc(&args[1])
                            && !matches!(args[1], Atom::Slot(k) if k == s0)
                        {
                            if *bslot == s0 {
                                return true;
                            }
                            let next_k = if kslot.is_some_and(|(kr, _)| kr == *bslot) { None } else { kslot };
                            return check(g, inner, s0, next_k, non_alloc, is_known_kind, is_known_int);
                        }
                        if let Some(op) = name.strip_prefix("write").and_then(bytes_elem_ops) {
                            if args.len() == 4
                                && !matches!(inner, SExpr::Fail(_))
                                && is_known_kind(g, &args[0], kslot, op.base_kind())
                                && is_known_int(g, &args[1], kslot)
                                && (is_raw(&args[2])
                                    || matches!(&args[2], Atom::Lit(l) if op.val_lit_ok(l))
                                    || is_known_kind(g, &args[2], kslot, op.val_kind))
                                && !matches!(args[0], Atom::Slot(k) if k == s0)
                                && !matches!(args[1], Atom::Slot(k) if k == s0)
                                && !matches!(args[2], Atom::Slot(k) if k == s0)
                            {
                                if *bslot == s0 {
                                    return true;
                                }
                                let next_k = if kslot.is_some_and(|(kr, _)| kr == *bslot) { None } else { kslot };
                                return check(g, inner, s0, next_k, non_alloc, is_known_kind, is_known_int);
                            }
                        }
                    }
                    if let (SExpr::Prim(name, args), Some(SAlt::Con(c, slots, inner))) =
                        (scrut.as_ref(), alts.first())
                    {
                        let is_read_mv = name == "readMutVar#"
                            && args.len() == 2
                            && is_known_kind(g, &args[0], kslot, REF);
                        let is_read_ba = name
                            .strip_prefix("read")
                            .and_then(bytes_elem_ops)
                            .is_some_and(|op| {
                                args.len() == 3
                                    && is_known_kind(g, &args[0], kslot, op.base_kind())
                                    && is_known_int(g, &args[1], kslot)
                                    && !matches!(args[0], Atom::Slot(k) if k == s0)
                                    && !matches!(args[1], Atom::Slot(k) if k == s0)
                            });
                        if (is_read_mv || is_read_ba) && c == "Builtin.(,)" && slots.len() == 2 {
                            let mut inner_uses = crate::fx::FxHashSet::default();
                            g.slot_uses(inner, &mut inner_uses);
                            if !inner_uses.contains(bslot) {
                                if *bslot == s0 || slots.contains(&s0) {
                                    return true;
                                }
                                let next_k = if kslot.is_some_and(|(kr, _)| kr == *bslot || slots.contains(&kr)) {
                                    None
                                } else {
                                    kslot
                                };
                                return check(g, inner, s0, next_k, non_alloc, is_known_kind, is_known_int);
                            }
                        }
                    }
                    let mut s_uses = crate::fx::FxHashSet::default();
                    g.slot_uses(scrut, &mut s_uses);
                    if s_uses.contains(&s0) || s_uses.contains(&ALL_LIVE) {
                        return false;
                    }
                    let safe_scrut = matches!(
                        scrut.as_ref(),
                        SExpr::Prim(..)
                            | SExpr::Atom(_)
                            | SExpr::App(..)
                            | SExpr::CallWorker(..)
                            | SExpr::Con(..)
                    );
                    let after_scrut_k = if safe_scrut { kslot } else { None };
                    alts.iter().all(|a| {
                        if *bslot == s0 {
                            return true;
                        }
                        match a {
                            SAlt::Con(_, slots, b) => {
                                if slots.contains(&s0) {
                                    return true;
                                }
                                let nr = if after_scrut_k
                                    .is_some_and(|(kr, _)| kr == *bslot || slots.contains(&kr))
                                {
                                    None
                                } else {
                                    after_scrut_k
                                };
                                check(g, b, s0, nr, non_alloc, is_known_kind, is_known_int)
                            }
                            SAlt::Lit(_, b) | SAlt::Default(b) => {
                                let nr = if after_scrut_k.is_some_and(|(kr, _)| kr == *bslot) {
                                    None
                                } else {
                                    after_scrut_k
                                };
                                check(g, b, s0, nr, non_alloc, is_known_kind, is_known_int)
                            }
                        }
                    })
                }
                SExpr::Let(binds, inner) => {
                    let mut next_k = kslot;
                    for (s, b) in binds {
                        if b.atoms().iter().any(|a| matches!(a, Atom::Slot(k) if *k == s0)) {
                            return false;
                        }
                        if next_k.is_some_and(|(kr, _)| kr == *s) {
                            next_k = None;
                        }
                    }
                    if binds.iter().any(|(s, _)| *s == s0) {
                        return true;
                    }
                    check(g, inner, s0, next_k, non_alloc, is_known_kind, is_known_int)
                }
                SExpr::Join(_, _, code, inner) => {
                    let mut c_uses = crate::fx::FxHashSet::default();
                    g.slot_uses(code, &mut c_uses);
                    if c_uses.contains(&s0) || c_uses.contains(&ALL_LIVE) {
                        return false;
                    }
                    check(g, inner, s0, kslot, non_alloc, is_known_kind, is_known_int)
                }
                _ => false,
            }
        }
        check(self, body, s0, known_slot, &non_alloc, &is_known_kind, &is_known_int)
    }
}

fn sexpr_size(e: &SExpr) -> usize {
    match e {
        SExpr::Atom(_) | SExpr::Fail(_) | SExpr::Jump(_, _) => 1,
        SExpr::App(_, args) | SExpr::CallWorker(_, args) | SExpr::Con(_, args) | SExpr::Prim(_, args) => {
            1 + args.len()
        }
        SExpr::Closure(c) => 2 + c.captures.len(),
        SExpr::Let(binds, body) => 1 + binds.len() * 2 + sexpr_size(body),
        SExpr::Case(scrut, _, alts) => {
            1 + sexpr_size(scrut)
                + alts
                    .iter()
                    .map(|a| {
                        1 + match a {
                            SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => sexpr_size(b),
                        }
                    })
                    .sum::<usize>()
        }
        SExpr::Join(_, _, code, body) => 1 + sexpr_size(code) + sexpr_size(body),
    }
}

fn has_join_jump_or_closure(e: &SExpr) -> bool {
    match e {
        SExpr::Join(..) | SExpr::Jump(..) | SExpr::Closure(_) => true,
        SExpr::Let(binds, body) => {
            binds.iter().any(|(_, b)| matches!(b, SBind::Closure(_))) || has_join_jump_or_closure(body)
        }
        SExpr::Case(scrut, _, alts) => {
            has_join_jump_or_closure(scrut)
                || alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_join_jump_or_closure(b),
                })
        }
        _ => false,
    }
}

fn count_jumps(e: &SExpr, target: u32) -> usize {
    match e {
        SExpr::Jump(id, _) => usize::from(*id == target),
        SExpr::Let(_, body) => count_jumps(body, target),
        SExpr::Case(scrut, _, alts) => {
            count_jumps(scrut, target)
                + alts
                    .iter()
                    .map(|a| match a {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => count_jumps(b, target),
                    })
                    .sum::<usize>()
        }
        SExpr::Join(_, _, code, body) => count_jumps(code, target) + count_jumps(body, target),
        _ => 0,
    }
}

fn expr_contains_jump(e: &SExpr) -> bool {
    match e {
        SExpr::Jump(..) => true,
        SExpr::Let(_, body) => expr_contains_jump(body),
        SExpr::Case(scrut, _, alts) => {
            expr_contains_jump(scrut)
                || alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => expr_contains_jump(b),
                })
        }
        SExpr::Join(_, _, code, body) => expr_contains_jump(code) || expr_contains_jump(body),
        _ => false,
    }
}

/// Global indices whose worker is referenced by at least one `SExpr::CallWorker`.
fn collect_called_workers(prog: &SProgram) -> crate::fx::FxHashSet<u32> {
    fn walk(e: &SExpr, out: &mut crate::fx::FxHashSet<u32>) {
        match e {
            SExpr::CallWorker(g, _) => {
                out.insert(*g);
            }
            SExpr::Atom(_) | SExpr::App(..) | SExpr::Con(..) | SExpr::Prim(..) | SExpr::Fail(_) | SExpr::Jump(..) => {}
            SExpr::Let(binds, body) => {
                for (_, b) in binds {
                    if let SBind::Closure(c) = b {
                        walk(&c.body, out);
                    }
                }
                walk(body, out);
            }
            SExpr::Case(s, _, alts) => {
                walk(s, out);
                for a in alts {
                    match a {
                        SAlt::Con(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => walk(b, out),
                    }
                }
            }
            SExpr::Closure(c) => walk(&c.body, out),
            SExpr::Join(_, _, code, body) => {
                walk(code, out);
                walk(body, out);
            }
        }
    }
    let mut out = crate::fx::FxHashSet::default();
    for gl in &prog.globals {
        walk(&gl.closure.body, &mut out);
        if let Some((c, _)) = &gl.worker {
            walk(&c.body, &mut out);
        }
    }
    out
}

/// The bytes of an `Addr#` literal: its characters, when all are below 256 (as the interpreter
/// takes them), else its UTF-8.
fn addr_literal_bytes(text: &str) -> Vec<u8> {
    if text.chars().all(|c| (c as u32) < 256) {
        text.chars().map(|c| c as u32 as u8).collect()
    } else {
        text.as_bytes().to_vec()
    }
}

fn lit_text(l: &Lit) -> (u64, String) {
    match l {
        Lit::Int(i) => (0, i.to_string()),
        Lit::Char(c) => (1, crate::syntax::lexer::char_code(*c).to_string()),
        Lit::Integer(s) => (2, s.clone()),
        Lit::Double(d) => (3, d.to_bits().to_string()),
        Lit::Frac(s) => (4, s.clone()),
        Lit::Str(s) => (5, s.clone()),
        Lit::Addr(s) => (6, s.clone()),
    }
}

fn escape_bytes(bytes: &[u8], out: &mut String) {
    for &b in bytes {
        match b {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            0x20..=0x7e => out.push(b as char),
            _ => {
                let _ = write!(out, "\\{:03o}", b);
            }
        }
    }
}

fn escape(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    escape_bytes(s.as_bytes(), &mut out);
    out
}

fn can_reg_ptr(c: &SClosure) -> bool {
    !c.uses_closure
        && c.arity >= 1
        && c.raw_args.iter().all(|(a, _)| *a == 0)
        && c.raw_free.is_empty()
        && c.raw_args.len() + c.arity as usize <= CACHE_REGS.len()
        && c.nslots <= 64
}

/// Canonical cross-unit label for a zero-arity global whose body is a static literal, plus an
/// optional nullary constructor name that must be emitted in `glue.s` (for empty strings).
fn static_literal_global_label(name: &str, l: &SLit) -> Option<(String, Option<&'static str>)> {
    match l {
        SLit::Char(c) => {
            let code = crate::syntax::lexer::char_code(*c) as u64;
            if code < 256 {
                Some((format!("hsc_charlike+{}", 16 * code + 1), None))
            } else {
                Some((format!("{}+1", super::objcache::lit_sym(name)), None))
            }
        }
        SLit::Str(s) if s.is_empty() => {
            Some((format!("{}+1", super::objcache::con0_sym("Builtin.[]")), Some("Builtin.[]")))
        }
        SLit::Str(s) if s.len() <= MAX_STATIC_STR_LEN => {
            Some((format!("{}+2", super::objcache::lit_sym(name)), None))
        }
        SLit::Integer(s) => {
            s.parse::<i64>().ok()?;
            Some((format!("{}+1", super::objcache::lit_sym(name)), None))
        }
        SLit::Int(_) | SLit::Double(_) | SLit::Addr(_) => {
            Some((format!("{}+1", super::objcache::lit_sym(name)), None))
        }
        _ => None,
    }
}

/// Computes whole-program global metadata once before partitioning into independently compiled
/// and cached unit objects.
pub(crate) fn analyze_program_globals(prog: &SProgram) -> ProgramGlobalInfo {
    let used_workers = collect_called_workers(prog);
    let n = prog.globals.len();
    let mut known_globals = Vec::with_capacity(n);
    let mut global_error_arity = Vec::with_capacity(n);
    let mut nullary_globals: HashMap<u32, String> = HashMap::default();
    let mut nullary_con_set: crate::fx::FxHashSet<String> = crate::fx::FxHashSet::default();
    let mut nullary_cons: Vec<String> = Vec::new();
    let mut static_lit_globals: HashMap<u32, SLit> = HashMap::default();
    let mut workers = Vec::with_capacity(n);
    let mut global_names = Vec::with_capacity(n);
    let mut entry_syms = Vec::with_capacity(n);
    let mut fast_syms = Vec::with_capacity(n);

    for (gi, gl) in prog.globals.iter().enumerate() {
        let entry = super::objcache::entry_sym(&gl.name);
        let arity = if gl.closure.captures.is_empty() { gl.closure.arity } else { 0 };
        let fast = (arity > 0 && can_reg_ptr(&gl.closure)).then(|| super::objcache::fast_sym(&gl.name));
        global_names.push(gl.name.clone());
        entry_syms.push(entry.clone());
        fast_syms.push(fast.clone());
        known_globals.push((arity, entry, gl.closure.uses_closure, fast));
        global_error_arity.push(crate::core::simplify::diverging_error_arity(&gl.name));

        if gl.closure.arity == 0 && gl.closure.captures.is_empty() {
            match &gl.closure.body {
                SExpr::Con(name, args) if args.is_empty() => {
                    let tag = prog
                        .con_tags
                        .get(name)
                        .copied()
                        .unwrap_or_else(|| super::stg::default_con_tag(name))
                        .0;
                    let lbl = format!("{}+{tag}", super::objcache::con0_sym(name));
                    nullary_globals.insert(gi as u32, lbl);
                    if nullary_con_set.insert(name.clone()) {
                        nullary_cons.push(name.clone());
                    }
                }
                SExpr::Atom(Atom::Lit(l)) => {
                    if let Some((lbl, extra_con)) = static_literal_global_label(&gl.name, l) {
                        nullary_globals.insert(gi as u32, lbl);
                        if let Some(c) = extra_con {
                            if nullary_con_set.insert(c.to_string()) {
                                nullary_cons.push(c.to_string());
                            }
                        }
                        if matches!(l, SLit::Int(_) | SLit::Char(_) | SLit::Double(_)) {
                            static_lit_globals.insert(gi as u32, l.clone());
                        }
                    }
                }
                _ => {}
            }
        }

        let worker = if used_workers.contains(&(gi as u32)) {
            gl.worker.as_ref().map(|(c, raw)| {
                let wl = super::objcache::worker_sym(&gl.name);
                let reg_ptrs = can_reg_ptr(c);
                WorkerInfo {
                    label: wl,
                    raw: raw.clone(),
                    ret_raw: c.ret_raw,
                    ret_pair: c.ret_pair,
                    uses_closure: c.uses_closure,
                    reg_ptrs,
                }
            })
        } else {
            None
        };
        workers.push(worker);
    }

    // Propagate static WHNF cells and known global function entries through zero-arity global
    // aliases, mirroring `Gen::program`.
    loop {
        let mut changed = false;
        for (gi, gl) in prog.globals.iter().enumerate() {
            let key = gi as u32;
            if gl.closure.arity == 0 && gl.closure.captures.is_empty() {
                if let SExpr::Atom(Atom::Global(target)) = &gl.closure.body {
                    if !nullary_globals.contains_key(&key) {
                        if let Some(lbl) = nullary_globals.get(target).cloned() {
                            nullary_globals.insert(key, lbl);
                            changed = true;
                        }
                    }
                    if !static_lit_globals.contains_key(&key) {
                        if let Some(lit) = static_lit_globals.get(target).cloned() {
                            static_lit_globals.insert(key, lit);
                            changed = true;
                        }
                    }
                    if known_globals[gi].0 == 0 {
                        let info = known_globals[*target as usize].clone();
                        if info.0 > 0 && !info.2 {
                            known_globals[gi] = info;
                            changed = true;
                        }
                    }
                    if global_error_arity[gi].is_none() {
                        if let Some(min) = global_error_arity[*target as usize] {
                            global_error_arity[gi] = Some(min);
                            changed = true;
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    let permanent: Vec<u32> =
        super::runtime_globals(&prog.index).into_iter().map(|(_, i)| i).collect();
    let caf_coll = super::srt::collectable(prog, |gi| nullary_globals.contains_key(&gi), &permanent);

    ProgramGlobalInfo {
        known_globals,
        global_error_arity,
        nullary_globals,
        nullary_cons,
        static_lit_globals,
        workers,
        caf_coll,
        global_names,
        entry_syms,
        fast_syms,
    }
}

const INTLIKE_LO: i64 = -128;
const INTLIKE_HI: i64 = 1023;
const INTLIKE_LEN: u64 = (INTLIKE_HI - INTLIKE_LO + 1) as u64;

/// Generates the standalone runtime assembly (`RUNTIME_ASM` + `main` + `hsc_charlike` + `hsc_intlike`),
/// cached once per compiler build and linked after `glue.o`.
pub(crate) fn runtime_asm(debug: bool) -> String {
    let mut out = String::with_capacity(RUNTIME_ASM.len() + 16384);
    out.push_str("    .text\n");
    if debug {
        let mut current: Option<&str> = None;
        for line in RUNTIME_ASM.lines() {
            if let Some(name) =
                line.strip_suffix(':').filter(|n| n.starts_with("hsc_") && !n.contains(' '))
            {
                if let Some(prev) = current {
                    let _ = writeln!(out, "    .size {prev}, .-{prev}");
                }
                let _ = writeln!(out, "    .type {name}, @function");
                current = Some(name);
            }
            out.push_str(line);
            out.push('\n');
        }
        if let Some(prev) = current {
            let _ = writeln!(out, "    .size {prev}, .-{prev}");
        }
    } else {
        out.push_str(RUNTIME_ASM);
    }
    out.push_str(&super::program_main());
    let char_hdr = header(CHAR, 1, 0);
    out.push_str("    .section .rodata\n    .p2align 3\n    .globl hsc_charlike\nhsc_charlike:\n");
    for code in 0..256u64 {
        let _ = writeln!(out, "    .quad {char_hdr}, {code}");
    }
    let int_hdr = header(INT, 1, 0);
    out.push_str("    .p2align 3\n    .globl hsc_intlike\nhsc_intlike:\n");
    for val in INTLIKE_LO..=INTLIKE_HI {
        let _ = writeln!(out, "    .quad {int_hdr}, {}", val as u64);
    }
    out.push_str("    .section .note.GNU-stack,\"\",@progbits\n");
    out
}

/// Generates independent assembly and sidecar metadata for a single subset of globals.
pub(crate) fn gen_unit(
    prog: &SProgram,
    info: &ProgramGlobalInfo,
    unit_globals: &[u32],
    tag: &str,
    debug: bool,
) -> (String, super::objcache::UnitMeta) {
    let mut g = Gen::new();
    g.unit_mode = true;
    g.unit_tag = tag.to_string();
    g.unit_global_names = info.global_names.clone();
    g.con_raw = prog.con_raw.clone();
    g.con_tags = prog.con_tags.clone();
    g.known_globals = info.known_globals.clone();
    g.global_error_arity = info.global_error_arity.clone();
    g.nullary_globals = info.nullary_globals.clone();
    g.static_lit_globals = info.static_lit_globals.clone();
    g.workers = info.workers.clone();
    // Unfiltered SRT analysis: every global is treated as potentially collectable so cached
    // unit metadata stays valid across programs with different reachability/CAF sets.
    g.caf_coll = vec![true; prog.globals.len()];
    g.out.reserve((unit_globals.len() * 1024).max(16384));

    for c in super::RTS_CONS {
        g.con_id(c);
    }

    for &gi in unit_globals {
        let i = gi as usize;
        let gl = &prog.globals[i];
        let entry_sym = info.entry_syms[i].clone();
        if gl.closure.arity == 0 && gl.closure.captures.is_empty() {
            if let SExpr::Atom(Atom::Lit(l)) = &gl.closure.body {
                if let Some((target_sym, _)) = static_literal_global_label(&gl.name, l) {
                    let raw_target = target_sym.split('+').next().unwrap_or(&target_sym);
                    if raw_target.starts_with("hs_n_") {
                        let local_lbl = g
                            .static_literal_label(l)
                            .expect("static literal global must produce local label");
                        let raw_local = local_lbl.split('+').next().unwrap_or(&local_lbl).to_string();
                        g.unit_lit_aliases.push((raw_target.to_string(), raw_local));
                    }
                }
            }
        }
        let reg_mode = match &info.fast_syms[i] {
            Some(fl) => RegPtrMode::GlobalDual(fl.clone()),
            None => RegPtrMode::None,
        };
        g.pending.push((entry_sym.clone(), gl.closure.clone(), gl.name.clone(), reg_mode));
        if let (Some((wc, _)), Some(wi)) = (&gl.worker, &info.workers[i]) {
            let (_, wset) = super::srt::BodySrt::new(wc, &g.caf_coll);
            if !wset.is_empty() {
                g.caf_worker_sets.insert(entry_sym, wset);
            }
            let w_mode = if wi.reg_ptrs { RegPtrMode::WorkerDirect } else { RegPtrMode::None };
            g.pending.push((wi.label.clone(), wc.clone(), format!("{}/worker", gl.name), w_mode));
        }
    }

    g.out.push_str("    .text\n");
    let mut n = 0usize;
    while let Some((label, c, name, reg_mode)) = g.pending.pop() {
        if !c.raw_args.is_empty() {
            g.emit(".p2align 4");
        }
        let symbol = debug.then(|| {
            n += 1;
            let clean: String =
                name.chars().map(|ch| if ch.is_ascii_alphanumeric() { ch } else { '_' }).collect();
            let sym = format!("hs_{clean}_{tag}_{n}");
            let _ = writeln!(g.out, "    .type {sym}, @function\n{sym}:");
            sym
        });
        g.closure_code_with(&label, &c, &name, reg_mode);
        let set = g.caf_body_set.to_vec();
        g.unit_bodies.push((label, name, set));
        if let Some(sym) = symbol {
            let _ = writeln!(g.out, "    .size {sym}, .-{sym}");
        }
    }
    for (sym, target) in std::mem::take(&mut g.unit_ret_aliases) {
        let _ = writeln!(g.out, "    .globl {sym}\n    .set {sym}, {target}");
    }

    g.out.push_str("    .section .rodata\n");
    for (tbl, entries) in std::mem::take(&mut g.rodata_tables) {
        let _ = writeln!(g.out, "    .p2align 2\n{tbl}:");
        for entry in entries {
            let _ = writeln!(g.out, "    .long {entry}");
        }
    }
    let statics = std::mem::take(&mut g.statics);
    let mut rel_statics = Vec::new();
    if !statics.is_empty() {
        g.out.push_str("    .p2align 3\n");
    }
    for (l, h, w) in statics {
        if w.starts_with('.') {
            rel_statics.push((l, h, w));
        } else {
            let _ = writeln!(g.out, "{l}:\n    .quad {h}, {w}");
        }
    }
    for (l, bytes) in std::mem::take(&mut g.strings) {
        let _ = writeln!(g.out, "{l}:");
        if !bytes.is_empty() {
            g.out.push_str("    .ascii \"");
            escape_bytes(&bytes, &mut g.out);
            g.out.push_str("\"\n");
        }
    }

    let rel_cons = std::mem::take(&mut g.rel_cons);
    if !rel_statics.is_empty() || !rel_cons.is_empty() {
        g.out.push_str("    .section .data.rel.ro,\"aw\",@progbits\n    .p2align 3\n");
        for (l, h, w) in rel_statics {
            let _ = writeln!(g.out, "{l}:\n    .quad {h}, {w}");
        }
        for (l, h, fields) in rel_cons {
            match h {
                StaticConHdr::Raw(raw) => {
                    let _ = write!(g.out, "{l}:\n    .quad {raw}");
                    for f in fields {
                        let _ = write!(g.out, ", {f}");
                    }
                    g.out.push('\n');
                }
                StaticConHdr::Sym { lo32, hi_sym } => {
                    let _ = writeln!(g.out, "{l}:\n    .long {lo32}, {hi_sym}");
                    if !fields.is_empty() {
                        let _ = writeln!(g.out, "    .quad {}", fields.join(", "));
                    }
                }
            }
        }
    }
    let bss_ptrs = std::mem::take(&mut g.bss_ptrs);
    if !bss_ptrs.is_empty() {
        g.out.push_str("    .section .bss\n    .p2align 3\n");
        for lbl in bss_ptrs {
            let _ = writeln!(g.out, "{lbl}:\n    .quad 0");
        }
    }
    for (sym, target) in std::mem::take(&mut g.unit_lit_aliases) {
        let _ = writeln!(g.out, "    .globl {sym}\n    .set {sym}, {target}");
    }
    g.out.push_str("    .section .note.GNU-stack,\"\",@progbits\n");

    let mut meta_global_names: Vec<String> = Vec::new();
    let mut gi_to_local: HashMap<u32, u32> = HashMap::default();
    let mut intern_srt = |gis: &[u32]| -> Vec<u32> {
        gis.iter()
            .map(|&gi| {
                if let Some(&id) = gi_to_local.get(&gi) {
                    id
                } else {
                    let id = meta_global_names.len() as u32;
                    meta_global_names.push(info.global_names[gi as usize].clone());
                    gi_to_local.insert(gi, id);
                    id
                }
            })
            .collect()
    };

    let bodies = std::mem::take(&mut g.unit_bodies)
        .into_iter()
        .map(|(sym, name, srt)| {
            let mapped = intern_srt(&srt);
            (sym, name, mapped)
        })
        .collect();
    let rets = std::mem::take(&mut g.unit_rets)
        .into_iter()
        .map(|(sym, body_idx, srt)| {
            let mapped = intern_srt(&srt);
            (sym, body_idx, mapped)
        })
        .collect();
    let mut nullary_cons: Vec<String> = g.unit_nullary_cons.into_iter().collect();
    nullary_cons.sort();
    let cons: Vec<String> = g.con_names[super::RTS_CONS.len()..].to_vec();

    let meta = super::objcache::UnitMeta {
        global_names: meta_global_names,
        bodies,
        rets,
        selectors: std::mem::take(&mut g.unit_selectors),
        cons,
        nullary_cons,
        prims: std::mem::take(&mut g.prim_names),
    };
    (g.out, meta)
}

/// Generates the small per-program glue object (`hsc_table`, `hsc_globals`, `hsc_global_slots`,
/// `hsc_body_table`, `hsc_caf_*`, `hsc_selectors`, `hsc_con_names`, `hsc_prim_names`, `hs_c_*`,
/// `hs_c0_*`, `hs_p_*`, `hsc_code_end`) linking all ordered unit objects together.
pub(crate) fn gen_glue(
    prog: &SProgram,
    info: &ProgramGlobalInfo,
    metas: &[super::objcache::UnitMeta],
) -> String {
    let mut out = String::with_capacity((prog.globals.len() * 128).max(16384));

    // `glue.o` is linked immediately after the last unit `.o` and before `runtime.o`, so
    // `hsc_code_end` marks the exact upper bound of unit body code addresses.
    out.push_str("    .text\n    .globl hsc_code_end\nhsc_code_end:\n    nop\n");

    // Assign whole-program constructor IDs (with `RTS_CONS` fixed at `0..RTS_CONS.len()`).
    let mut con_ids: HashMap<String, u32> = HashMap::default();
    let mut cons: Vec<String> = Vec::new();
    let mut intern_con = |name: &str| -> u32 {
        if let Some(&id) = con_ids.get(name) {
            return id;
        }
        let id = cons.len() as u32;
        con_ids.insert(name.to_string(), id);
        cons.push(name.to_string());
        id
    };
    for &c in super::RTS_CONS {
        intern_con(c);
    }
    let mut all_nullary_cons: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    for c in &info.nullary_cons {
        intern_con(c);
        all_nullary_cons.insert(c.clone());
    }
    for meta in metas {
        for c in &meta.cons {
            intern_con(c);
        }
        for c in &meta.nullary_cons {
            intern_con(c);
            all_nullary_cons.insert(c.clone());
        }
        for (_, c, _) in &meta.selectors {
            intern_con(c);
        }
    }

    // Assign whole-program primitive IDs.
    let mut prim_ids: HashMap<String, u32> = HashMap::default();
    let mut prims: Vec<String> = Vec::new();
    for meta in metas {
        for p in &meta.prims {
            if !prim_ids.contains_key(p) {
                let id = prims.len() as u32;
                prim_ids.insert(p.clone(), id);
                prims.push(p.clone());
            }
        }
    }

    // Linker-resolved absolute symbols for constructor and primitive IDs.
    for (id, name) in cons.iter().enumerate() {
        let sym = super::objcache::con_sym(name);
        let _ = writeln!(out, "    .globl {sym}\n    .set {sym}, {id}");
    }
    for (id, name) in prims.iter().enumerate() {
        let sym = super::objcache::prim_sym(name);
        let _ = writeln!(out, "    .globl {sym}\n    .set {sym}, {id}");
    }

    out.push_str("    .section .rodata\n    .p2align 3\n");
    out.push_str("hsc_globals:\n");
    for (gl, entry_sym) in prog.globals.iter().zip(&info.entry_syms) {
        let kind = if gl.closure.arity > 0 { gl.closure.arity as i32 } else { -1 };
        let _ = writeln!(out, "    .long {kind}, {entry_sym} - hsc_globals");
    }

    // Static nullary constructor cells shared across all units (`hs_c0_*`).
    if !all_nullary_cons.is_empty() {
        out.push_str("    .p2align 3\n");
        for name in &all_nullary_cons {
            let id = con_ids[name];
            let sym = super::objcache::con0_sym(name);
            let hdr = header(CON, 0, id as u64);
            let _ = writeln!(out, "    .globl {sym}\n{sym}:\n    .quad {hdr}, 0");
        }
    }

    out.push_str("    .p2align 2\nhsc_con_names:\n");
    let mut off = cons.len() * 8;
    for n in &cons {
        let _ = writeln!(out, "    .long {off}, {}", n.len());
        off += n.len();
    }
    for n in &cons {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape(n));
        }
    }
    out.push_str("hsc_con_tags:\n");
    for chunk in cons.chunks(32) {
        let row: Vec<String> = chunk
            .iter()
            .map(|n| {
                prog.con_tags
                    .get(n)
                    .map(|&(t, _)| t)
                    .unwrap_or_else(|| super::stg::default_con_tag(n).0)
                    .to_string()
            })
            .collect();
        let _ = writeln!(out, "    .byte {}", row.join(", "));
    }

    out.push_str("    .p2align 2\nhsc_prim_names:\n");
    let mut off = prims.len() * 8;
    for n in &prims {
        let _ = writeln!(out, "    .long {off}, {}", n.len());
        off += n.len();
    }
    for n in &prims {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape(n));
        }
    }

    // Body table in exact linker order (`unit_0.o`, ..., `unit_N.o`).
    let bodies_count: usize = metas.iter().map(|m| m.bodies.len()).sum();
    out.push_str("    .p2align 2\n    .globl hsc_body_table\nhsc_body_table:\n");
    let mut off = bodies_count * 12;
    for meta in metas {
        for (sym, name, _) in &meta.bodies {
            let _ = writeln!(out, "    .long {sym} - hsc_body_table, {off}, {}", name.len());
            off += name.len();
        }
    }
    for meta in metas {
        for (_, name, _) in &meta.bodies {
            if !name.is_empty() {
                let _ = writeln!(out, "    .ascii \"{}\"", escape(name));
            }
        }
    }
    let _ = writeln!(
        out,
        "    .p2align 3\n    .globl hsc_nbodies\nhsc_nbodies:\n    .quad {bodies_count}"
    );

    // RTS globals table.
    let rts: Vec<(&str, u32)> =
        super::runtime_globals(&prog.index);
    out.push_str("    .p2align 2\nhsc_rts_globals:\n");
    let mut off = rts.len() * 12;
    for (n, idx) in &rts {
        let _ = writeln!(out, "    .long {off}, {}, {idx}", n.len());
        off += n.len();
    }
    for (n, _) in &rts {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape(n));
        }
    }

    // Filter per-unit unfiltered SRTs against this program's `info.caf_coll`.
    let empty_set: super::srt::Set = Vec::new().into();
    let mut caf_sets: Vec<super::srt::Set> = vec![empty_set.clone()];
    let mut caf_ids: HashMap<super::srt::Set, u32> = [(empty_set, 0)].into_iter().collect();
    let mut caf_id = |set: super::srt::Set| -> u32 {
        if let Some(&id) = caf_ids.get(&set) {
            return id;
        }
        let id = caf_sets.len() as u32;
        caf_ids.insert(set.clone(), id);
        caf_sets.push(set);
        id
    };
    let mut caf_body_ids: Vec<u32> = Vec::with_capacity(bodies_count);
    let mut caf_rets: Vec<(&str, u32)> = Vec::new();
    for meta in metas {
        let mapped: Vec<Option<u32>> = meta
            .global_names
            .iter()
            .map(|name| prog.index.get(name).copied().filter(|&gi| info.caf_coll[gi as usize]))
            .collect();
        let mut body_lens: Vec<usize> = Vec::with_capacity(meta.bodies.len());
        for (_, _, raw_srt) in &meta.bodies {
            let mut v: Vec<u32> = raw_srt.iter().filter_map(|&idx| mapped[idx as usize]).collect();
            v.sort_unstable();
            v.dedup();
            body_lens.push(v.len());
            let id = caf_id(v.into());
            caf_body_ids.push(id);
        }
        for (ret_sym, body_idx, raw_ret_srt) in &meta.rets {
            let mut v: Vec<u32> =
                raw_ret_srt.iter().filter_map(|&idx| mapped[idx as usize]).collect();
            v.sort_unstable();
            v.dedup();
            if v.len() < body_lens[*body_idx as usize] {
                let id = caf_id(v.into());
                caf_rets.push((ret_sym.as_str(), id));
            }
        }
    }

    out.push_str("    .p2align 2\nhsc_caf_pool:\n");
    for set in &caf_sets {
        for chunk in set.chunks(16) {
            let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
            let _ = writeln!(out, "    .long {}", row.join(", "));
        }
    }
    out.push_str("    .p2align 2\nhsc_caf_sets:\n");
    let mut off = 0usize;
    for set in &caf_sets {
        let _ = writeln!(out, "    .long {off}, {}", set.len());
        off += set.len();
    }
    out.push_str("    .p2align 2\nhsc_caf_body:\n");
    assert_eq!(caf_body_ids.len(), bodies_count, "internal: a body without its table");
    for chunk in caf_body_ids.chunks(16) {
        let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
        let _ = writeln!(out, "    .long {}", row.join(", "));
    }
    out.push_str("    .p2align 2\nhsc_caf_rets:\n");
    for (sym, id) in &caf_rets {
        let _ = writeln!(out, "    .long {sym} - hsc_caf_rets, {id}");
    }
    out.push_str("hsc_caf_coll:\n");
    for chunk in info.caf_coll.chunks(8 * 32) {
        let row: Vec<String> = chunk
            .chunks(8)
            .map(|bits| bits.iter().enumerate().fold(0u8, |b, (i, &on)| b | ((on as u8) << i)).to_string())
            .collect();
        let _ = writeln!(out, "    .byte {}", row.join(", "));
    }

    // Selector thunks across all units.
    let mut selector_count = 0usize;
    out.push_str("    .p2align 2\nhsc_selectors:\n");
    for meta in metas {
        for (sym, con_name, field_word) in &meta.selectors {
            let cid = con_ids[con_name];
            let _ = writeln!(out, "    .long {sym} - hsc_selectors, {cid}, {field_word}");
            selector_count += 1;
        }
    }

    // Per-global `.bss` slots referenced directly by symbol (`hs_s_*`) from unit code.
    out.push_str("    .section .bss\n    .p2align 3\nhsc_global_slots:\n");
    for gl in &prog.globals {
        let sym = super::objcache::slot_sym(&gl.name);
        let _ = writeln!(out, "    .globl {sym}\n{sym}:\n    .zero 8");
    }

    let main_index = prog
        .index
        .get("hsc$main")
        .or_else(|| prog.index.get(crate::core::MAIN_ENTRY))
        .or_else(|| prog.index.get("Main.main"))
        .copied()
        .unwrap_or(0);

    out.push_str("    .section .data.rel.ro,\"aw\",@progbits\n    .p2align 3\n");
    let _ = writeln!(
        out,
        "    .globl hsc_table\nhsc_table:\n    .quad hsc_globals, {}, hsc_con_names, {}, hsc_prim_names, {}, {}, hsc_body_table, {}, hsc_rts_globals, {}, hsc_selectors, {}, hsc_caf_pool, hsc_caf_sets, {}, hsc_caf_body, hsc_caf_rets, {}, hsc_caf_coll, hsc_code_end, hsc_global_slots, hsc_con_tags",
        prog.globals.len(),
        cons.len(),
        prims.len(),
        main_index,
        bodies_count,
        rts.len(),
        selector_count,
        caf_sets.len(),
        caf_rets.len(),
    );
    out.push_str("    .section .note.GNU-stack,\"\",@progbits\n");
    out
}

/// The runtime routines of generated code (see NATIVE.md for the protocols):
/// `hsc_eval`: evaluate R1 to WHNF and return it to the continuation on top of the stack;
/// `hsc_apply`: apply R1 to %rcx arguments on top of the stack, the continuation above them;
/// the update, apply and catch return addresses; the raise path; and the entry and exit with the
/// runtime. The call to the runtime's `hsc_apply_slow` returns an action in %eax:
/// 1 enter (m.code, with the stack and R1 set), 2 return R1, 3 apply again (m.nargs), 4 raise.
const RUNTIME_ASM: &str = r#"
    .globl hsc_enter
    .globl hsc_enter_eval
    .globl hsc_stop_ret
    .globl hsc_apply_ret
    .globl hsc_eval
    .globl hsc_enter_thunk
    .globl hsc_apply
    .globl hsc_apply_1
    .globl hsc_apply_2
    .globl hsc_raise_pending
    .globl hsc_mask_ret
    .globl hsc_upd_ret
    .globl hsc_catch_ret
    .globl hsc_wb_slow
    .globl hsc_gc_rt
    .globl hsc_yield_rt
    .globl hsc_prim_rt
    .globl hsc_take_mvar_rt
    .globl hsc_put_mvar_rt
    .globl hsc_fail_rt
    .globl hsc_lit_matches_rt
    .globl hsc_mk_literal_rt
hsc_enter_eval:
    pushq %rbx
    pushq %rbp
    pushq %r12
    pushq %r13
    pushq %r14
    pushq %r15
    movq %rdi, %rbx
    movq %rsi, %r14
    movq 16(%rbx), %rbp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    jmp hsc_eval
hsc_enter:
    pushq %rbx
    pushq %rbp
    pushq %r12
    pushq %r13
    pushq %r14
    pushq %r15
    movq %rdi, %rbx
    movq %rsi, %r14
    movq 16(%rbx), %rbp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    movq 48(%rbx), %rcx
    jmp hsc_apply
hsc_leave_ok:
    xorl %eax, %eax
    jmp hsc_leave
hsc_leave_exc:
    movl $1, %eax
hsc_leave:
    movq %r12, 0(%rbx)
    movq %r13, 8(%rbx)
    popq %r15
    popq %r14
    popq %r13
    popq %r12
    popq %rbp
    popq %rbx
    ret

hsc_eval:
    testb $7, %r14b
    jnz .Leval_void
    testq %r14, %r14
    je .Leval_void
    movzbl (%r14), %eax
    cmpb $8, %al
    jb .Leval_void
    je hsc_enter_thunk
    cmpb $9, %al
    je .Leval_ind
.Leval_void:
    jmp *(%rbp)
.Leval_ind:
    movq 8(%r14), %r14
    jmp hsc_eval
hsc_enter_thunk:
    cmpl $0, 4(%r14)
    jne .Leval_loop
    movq 8(%r14), %rdx
    movl 192(%rbx), %eax
    movl %eax, 4(%r14)
    subq $16, %rbp
    leaq hsc_upd_ret(%rip), %rcx
    movq %rcx, (%rbp)
    movq %r14, 8(%rbp)
    jmp *%rdx
.Leval_loop:
    movq %r14, 40(%rbx)
    movq %r12, 0(%rbx)
    movq %rbp, 16(%rbx)
    movq $0, 24(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_blackhole
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    movq 16(%rbx), %rbp
    movq 40(%rbx), %r14
    movq $0, 40(%rbx)
    testl %eax, %eax
    jz hsc_eval
    jmp hsc_raise_pending

    .p2align 4
    .quad 2, 1
hsc_upd_ret:
    movq 8(%rbp), %rcx
    movq 16(%rbp), %rdx
    movb $9, (%rcx)
    movq %r14, 8(%rcx)
    movq %rcx, %rax
    subq 200(%rbx), %rax
    cmpq 208(%rbx), %rax
    jae .Lupd_old
    addq $16, %rbp
    jmp *%rdx
.Lupd_old:
    movq %rcx, %rax
    movq %r14, %rcx
    call hsc_wb_slow
    addq $16, %rbp
    jmp *(%rbp)

    .p2align 4
hsc_apply_1:
    leaq -1(%r14), %rax
    testb $7, %al
    jnz .Lap1_not_exact
    movq %rax, %r14
    jmp *8(%rax)
.Lap1_not_exact:
    movl %r14d, %eax
    andl $7, %eax
    jz .Lap1_untagged
    cmpl $7, %eax
    je .Lap1_tag7
    subq %rax, %r14
.Lap1_under:
    leaq 24(%r12), %r9
    cmpq %r13, %r9
    ja .Lap1_slow
    movabsq $0x100000207, %rdx
    movq %rdx, (%r12)
    movq %r14, 8(%r12)
    movq (%rbp), %rax
    movq %rax, 16(%r12)
    addq $8, %rbp
    leaq 7(%r12), %r14
    movq %r9, %r12
    jmp *(%rbp)
.Lap1_tag7:
    subq $7, %r14
    movq (%r14), %rax
    cmpb $7, %al
    je .Lap1_pap
    cmpb $6, %al
    je .Lap1_under
    jmp .Lap1_slow
.Lap1_untagged:
    movq (%r14), %rax
    cmpb $9, %al
    je .Lap1_ind
    cmpb $8, %al
    je .Lap1_eval
.Lap1_slow:
    movl $1, %ecx
    jmp .Lap_slow
.Lap1_ind:
    movq 8(%r14), %r14
    jmp hsc_apply_1
.Lap1_eval:
    subq $16, %rbp
    leaq hsc_apply_ret(%rip), %rdx
    movq %rdx, (%rbp)
    movq $1, 8(%rbp)
    jmp hsc_enter_thunk
.Lap1_pap:
    movl $1, %ecx
    jmp .Lap_pap

    .p2align 4
hsc_apply_2:
    leaq -2(%r14), %rax
    testb $7, %al
    jnz .Lap2_not_exact
    movq %rax, %r14
    jmp *8(%rax)
.Lap2_not_exact:
    movl %r14d, %eax
    andl $7, %eax
    jz .Lap2_untagged
    cmpl $7, %eax
    je .Lap2_tag7
    subq %rax, %r14
    cmpl $1, %eax
    jne .Lap2_under
    movq 8(%r14), %rdx
    subq $16, %rbp
    movq 16(%rbp), %r9
    movq %r9, (%rbp)
    leaq hsc_apply_ret(%rip), %r9
    movq %r9, 8(%rbp)
    movq $1, 16(%rbp)
    jmp *%rdx
.Lap2_under:
    leaq 32(%r12), %r9
    cmpq %r13, %r9
    ja .Lap2_slow
    movabsq $0x200000307, %rdx
    movq %rdx, (%r12)
    movq %r14, 8(%r12)
    movq (%rbp), %rax
    movq 8(%rbp), %rdx
    movq %rax, 16(%r12)
    movq %rdx, 24(%r12)
    addq $16, %rbp
    leaq 7(%r12), %r14
    movq %r9, %r12
    jmp *(%rbp)
.Lap2_tag7:
    subq $7, %r14
    movq (%r14), %rax
    cmpb $7, %al
    je .Lap2_pap
    cmpb $6, %al
    je .Lap2_under
    jmp .Lap2_slow
.Lap2_untagged:
    movq (%r14), %rax
    cmpb $9, %al
    je .Lap2_ind
    cmpb $8, %al
    je .Lap2_eval
.Lap2_slow:
    movl $2, %ecx
    jmp .Lap_slow
.Lap2_ind:
    movq 8(%r14), %r14
    jmp hsc_apply_2
.Lap2_eval:
    subq $16, %rbp
    leaq hsc_apply_ret(%rip), %rdx
    movq %rdx, (%rbp)
    movq $2, 8(%rbp)
    jmp hsc_enter_thunk
.Lap2_pap:
    movl $2, %ecx
    jmp .Lap_pap

    .p2align 4
hsc_apply:
    movl %r14d, %eax
    andl $7, %eax
    jz .Lap_untagged
    cmpl $7, %eax
    je .Lap_tag7
    subq %rax, %r14
    cmpq %rcx, %rax
    jne .Lap_arity
    jmp *8(%r14)
.Lap_tag7:
    subq $7, %r14
    movq (%r14), %rax
    cmpb $7, %al
    je .Lap_pap
    cmpb $6, %al
    jne .Lap_slow
    shrq $32, %rax
    cmpq %rcx, %rax
    jne .Lap_arity
    jmp *8(%r14)
.Lap_fun_after_pap:
    movq (%r14), %rax
    shrq $32, %rax
    cmpq %rcx, %rax
    jne .Lap_arity
    jmp *8(%r14)
.Lap_untagged:
    movq (%r14), %rax
    cmpb $9, %al
    je .Lap_ind
    cmpb $8, %al
    je .Lap_eval
    jmp .Lap_slow
.Lap_arity:
    ja .Lap_under
    # Over-application (arity rax < rcx): the first rax arguments move down two words, and an
    # apply frame [hsc_apply_ret][count] holds the rest, which stay where they are.
    subq $16, %rbp
    cmpq $1, %rax
    jne .Lap_over_not1
    movq 8(%r14), %rdx
    movq 16(%rbp), %r9
    movq %r9, (%rbp)
    leaq hsc_apply_ret(%rip), %r9
    movq %r9, 8(%rbp)
    decq %rcx
    movq %rcx, 16(%rbp)
    jmp *%rdx
.Lap_over_not1:
    cmpq $2, %rax
    jne .Lap_over_multi
    movq 8(%r14), %rdx
    movq 16(%rbp), %r8
    movq 24(%rbp), %r9
    movq %r8, (%rbp)
    movq %r9, 8(%rbp)
    leaq hsc_apply_ret(%rip), %r9
    movq %r9, 16(%rbp)
    subq $2, %rcx
    movq %rcx, 24(%rbp)
    jmp *%rdx
.Lap_over_multi:
    xorl %r8d, %r8d
.Lap_over_copy:
    cmpq %rax, %r8
    jae .Lap_over_done
    movq 16(%rbp,%r8,8), %r9
    movq %r9, (%rbp,%r8,8)
    incq %r8
    jmp .Lap_over_copy
.Lap_over_done:
    leaq hsc_apply_ret(%rip), %r9
    movq %r9, (%rbp,%rax,8)
    subq %rax, %rcx
    movq %rcx, 8(%rbp,%rax,8)
    jmp *8(%r14)
.Lap_under:
    # Under-application (arity rax > rcx): allocate a PAP object inline when heap room permits,
    # falling back to hsc_apply_slow on GC or extreme argument counts.
    cmpq $1, %rcx
    jne .Lap_under_not1
    leaq 24(%r12), %r9
    cmpq %r13, %r9
    ja .Lap_slow
    movabsq $0x100000207, %rdx
    movq %rdx, (%r12)
    movq %r14, 8(%r12)
    movq (%rbp), %rax
    movq %rax, 16(%r12)
    addq $8, %rbp
    leaq 7(%r12), %r14
    movq %r9, %r12
    jmp *(%rbp)
.Lap_under_not1:
    cmpq $2, %rcx
    jne .Lap_under_multi
    leaq 32(%r12), %r9
    cmpq %r13, %r9
    ja .Lap_slow
    movabsq $0x200000307, %rdx
    movq %rdx, (%r12)
    movq %r14, 8(%r12)
    movq (%rbp), %rax
    movq 8(%rbp), %rdx
    movq %rax, 16(%r12)
    movq %rdx, 24(%r12)
    addq $16, %rbp
    leaq 7(%r12), %r14
    movq %r9, %r12
    jmp *(%rbp)
.Lap_under_multi:
    cmpq $0xfffffe, %rcx
    ja .Lap_slow
    leaq 16(%r12,%rcx,8), %r9
    cmpq %r13, %r9
    ja .Lap_slow
    movq %rcx, %rdx
    shlq $32, %rdx
    leaq 1(%rcx), %r8
    shlq $8, %r8
    orq %r8, %rdx
    orq $7, %rdx
    movq %rdx, (%r12)
    movq %r14, 8(%r12)
    xorl %r8d, %r8d
.Lap_under_copy:
    cmpq %rcx, %r8
    jae .Lap_under_done
    movq (%rbp,%r8,8), %rax
    movq %rax, 16(%r12,%r8,8)
    incq %r8
    jmp .Lap_under_copy
.Lap_under_done:
    leaq (%rbp,%rcx,8), %rbp
    leaq 7(%r12), %r14
    movq %r9, %r12
    jmp *(%rbp)
.Lap_pap:
    # A partial application: its held arguments go below the new ones, and its function (always a
    # FUN) is applied to all of them directly via `.Lap_fun_after_pap`.
    shrq $32, %rax
    cmpq $1, %rax
    jne .Lap_pap_not1
    subq $8, %rbp
    movq 16(%r14), %r9
    movq %r9, (%rbp)
    incq %rcx
    movq 8(%r14), %r14
    jmp .Lap_fun_after_pap
.Lap_pap_not1:
    cmpq $2, %rax
    jne .Lap_pap_not2
    subq $16, %rbp
    movq 16(%r14), %r8
    movq 24(%r14), %r9
    movq %r8, (%rbp)
    movq %r9, 8(%rbp)
    addq $2, %rcx
    movq 8(%r14), %r14
    jmp .Lap_fun_after_pap
.Lap_pap_not2:
    cmpq $3, %rax
    jne .Lap_pap_multi
    subq $24, %rbp
    movq 16(%r14), %r8
    movq 24(%r14), %r9
    movq 32(%r14), %rdx
    movq %r8, (%rbp)
    movq %r9, 8(%rbp)
    movq %rdx, 16(%rbp)
    addq $3, %rcx
    movq 8(%r14), %r14
    jmp .Lap_fun_after_pap
.Lap_pap_multi:
    leaq (,%rax,8), %r8
    subq %r8, %rbp
    xorl %r8d, %r8d
.Lap_pap_copy:
    cmpq %rax, %r8
    jae .Lap_pap_done
    movq 16(%r14,%r8,8), %r9
    movq %r9, (%rbp,%r8,8)
    incq %r8
    jmp .Lap_pap_copy
.Lap_pap_done:
    addq %rax, %rcx
    movq 8(%r14), %r14
    jmp .Lap_fun_after_pap
.Lap_ind:
    movq 8(%r14), %r14
    jmp hsc_apply
.Lap_eval:
    subq $16, %rbp
    leaq hsc_apply_ret(%rip), %rdx
    movq %rdx, (%rbp)
    movq %rcx, 8(%rbp)
    jmp hsc_enter_thunk
.Lap_slow:
    movq %r12, 0(%rbx)
    movq %rbp, 16(%rbx)
    movq %r14, 40(%rbx)
    movq %rcx, 48(%rbx)
    movq %rcx, 24(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_apply_slow
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    movq 16(%rbx), %rbp
    movq 40(%rbx), %r14
    movq $0, 40(%rbx)
    cmpl $1, %eax
    je .Lap_enter
    cmpl $2, %eax
    je .Lap_return
    cmpl $3, %eax
    je .Lap_again
    jmp hsc_raise_pending
.Lap_enter:
    movq 56(%rbx), %rax
    jmp *%rax
.Lap_return:
    jmp *(%rbp)
.Lap_again:
    movq 48(%rbx), %rcx
    jmp hsc_apply

    .p2align 4
    .quad 4, 0
hsc_apply_ret:
    movq 8(%rbp), %rcx
    addq $16, %rbp
    jmp hsc_apply

    .p2align 4
    .quad 3, 1
hsc_catch_ret:
    addq $16, %rbp
    jmp *(%rbp)

    .p2align 4
    .quad 6, 1
hsc_mask_ret:
    movq %r14, 40(%rbx)
    movq %r12, 0(%rbx)
    movq %rbp, 16(%rbx)
    movq $0, 24(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_mask_restore
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    movq 16(%rbx), %rbp
    movq 40(%rbx), %r14
    movq $0, 40(%rbx)
    testl %eax, %eax
    jnz hsc_raise_pending
    jmp *(%rbp)

    .p2align 4
    .quad 5, 2
hsc_stop_ret:
    movq %r14, 40(%rbx)
    jmp hsc_leave_ok

hsc_raise_pending:
    movq %r12, 0(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_unwind
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    movq 16(%rbx), %rbp
    movq 40(%rbx), %r14
    movq $0, 40(%rbx)
    cmpl $1, %eax
    je .Lraise_caught
    jmp hsc_leave_exc
.Lraise_caught:
    movq 48(%rbx), %rcx
    jmp hsc_apply

.Lrt_raise:
    addq $8, %rsp
    jmp hsc_raise_pending

# The write barrier's slow path: old object %rax was given pointer %rcx; it is remembered when
# %rcx is in the nursery. Every register is preserved (the flags are not).
# Note: %rax may carry a low 3-bit pointer tag; the remembered set stores untagged addresses.
hsc_wb_slow:
    pushq %rax
    pushq %rdx
    movq %rcx, %rdx
    subq 200(%rbx), %rdx
    cmpq 208(%rbx), %rdx
    jae .Lrem_same
    andq $-8, %rax
    movq 216(%rbx), %rdx
    cmpq -8(%rdx), %rax
    je .Lrem_same
    cmpq 224(%rbx), %rdx
    jae .Lrem_full
    movq %rax, (%rdx)
    addq $8, %rdx
    movq %rdx, 216(%rbx)
.Lrem_same:
    popq %rdx
    popq %rax
    ret
.Lrem_full:
    popq %rdx
    pushq %rcx
    pushq %rdx
    pushq %rsi
    pushq %rdi
    pushq %r8
    pushq %r9
    pushq %r10
    pushq %r11
    pushq %r15
    subq $32, %rsp
    movdqu %xmm0, (%rsp)
    movdqu %xmm1, 16(%rsp)
    movq %rsp, %r15
    andq $-16, %rsp
    movq %rbx, %rdi
    movq %rax, %rsi
    call hsc_remember
    movq %r15, %rsp
    movdqu (%rsp), %xmm0
    movdqu 16(%rsp), %xmm1
    addq $32, %rsp
    popq %r15
    popq %r11
    popq %r10
    popq %r9
    popq %r8
    popq %rdi
    popq %rsi
    popq %rdx
    popq %rcx
    popq %rax
    ret

hsc_gc_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_gc
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    testq %rax, %rax
    jnz .Lrt_raise
    ret

hsc_yield_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_yield
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    testq %rax, %rax
    jnz .Lrt_raise
    ret

hsc_prim_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_prim
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    testq %rax, %rax
    jz .Lrt_raise
    movq %rax, %r14
    ret

hsc_take_mvar_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_take_mvar
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    testq %rax, %rax
    jz .Lrt_raise
    movq %rax, %r14
    ret

hsc_put_mvar_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_put_mvar
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    testq %rax, %rax
    jz .Lrt_raise
    ret

hsc_fail_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_fail
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    jmp hsc_raise_pending

hsc_lit_matches_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_lit_matches
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    ret

hsc_mk_literal_rt:
    movq (%rsp), %r15
    movq %r15, 248(%rbx)
    movq %r12, 0(%rbx)
    movq %rax, 24(%rbx)
    movq %rbp, 16(%rbx)
    movq %rbx, %rdi
    movq %rsp, %r15
    andq $-16, %rsp
    call hsc_mk_literal
    movq %r15, %rsp
    movq 0(%rbx), %r12
    movq 8(%rbx), %r13
    ret

"#;

#[cfg(test)]
mod nullary_constructor_tests {
    use super::*;

    fn position(mode: Mode) -> Pos {
        Pos { f: Frame { s: 1, a: 0, r: 0, has_closure: true }, mode, pushed: 0 }
    }

    #[test]
    fn empty_constructors_share_static_cells_and_preserve_tags_in_both_modes() {
        let mut gen = Gen::new();
        gen.expr(&SExpr::Con("Test.A".into(), Vec::new()), position(Mode::Tail));
        gen.expr(&SExpr::Con("Test.B".into(), Vec::new()), position(Mode::Scrut));
        gen.expr(&SExpr::Con("Test.A".into(), Vec::new()), position(Mode::Scrut));
        assert_eq!(gen.statics.len(), 2);
        for name in ["Test.A", "Test.B"] {
            let id = gen.con_ids[name];
            let label = &gen.nullary_cons[&id];
            let base = label.split('+').next().unwrap();
            let cell = gen.statics.iter().find(|(l, _, _)| l == base).unwrap();
            assert_eq!((cell.1, cell.2.as_str()), (header(CON, 0, id as u64), "0"));
            assert!(gen.out.contains(&format!("leaq {label}(%rip), %r14")));
        }
        assert!(!gen.out.contains("hsc_gc"));
        assert!(!gen.out.contains("%r12"));
    }

    #[test]
    fn constructors_with_dynamic_fields_keep_heap_allocation() {
        let mut gen = Gen::new();
        gen.expr(&SExpr::Con("Test.Box".into(), vec![Atom::Slot(0)]), position(Mode::Tail));
        assert!(gen.nullary_cons.is_empty());
        assert!(gen.out.contains("ja .Lgc"));
        assert!(gen.cold_out.contains("hsc_gc"));
        assert!(gen.out.contains("movq %rdx, 8(%rax)"));
    }

    #[test]
    fn constant_constructors_emit_static_cells_without_heap_allocation() {
        let mut gen = Gen::new();
        // let s1 = [] ; s2 = "lo" : s1 in "ka" : s2
        let expr = SExpr::Let(
            vec![
                (1, SBind::Con("Builtin.[]".into(), Vec::new())),
                (2, SBind::Con("Builtin.:".into(), vec![Atom::Lit(SLit::Str("lo".into())), Atom::Slot(1)])),
            ],
            Box::new(SExpr::Con(
                "Builtin.:".into(),
                vec![Atom::Lit(SLit::Str("ka".into())), Atom::Slot(2)],
            )),
        );
        let pos = Pos { f: Frame { s: 3, a: 0, r: 0, has_closure: true }, mode: Mode::Tail, pushed: 0 };
        gen.expr(&expr, pos);
        assert!(!gen.out.contains("ja .Lgc"), "constant list should not allocate:\n{}", gen.out);
        assert!(!gen.out.contains("%r12"), "constant list should not touch heap pointer:\n{}", gen.out);
        assert!(gen.out.contains("leaq .Lscon"), "should load static cons label:\n{}", gen.out);
    }
}

#[cfg(test)]
mod known_global_call_tests {
    use super::*;
    use crate::native::stg::SGlobal;

    fn position(mode: Mode) -> Pos {
        Pos { f: Frame { s: 3, a: 2, r: 0, has_closure: true }, mode, pushed: if mode == Mode::Scrut { 1 } else { 0 } }
    }

    #[test]
    fn exact_global_calls_bypass_apply_in_both_return_modes() {
        for mode in [Mode::Tail, Mode::Scrut] {
            let mut gen = Gen::new();
            gen.known_globals.push((2, ".Lknown_entry".into(), false, None));
            gen.expr(&SExpr::App(Atom::Global(0), vec![Atom::Slot(1), Atom::Slot(2)]), position(mode));
            assert!(gen.out.ends_with("    jmp .Lknown_entry\n"));
            assert!(!gen.out.contains("jmp hsc_apply"));
            assert!(!gen.out.contains("%r14"));
        }
    }

    #[test]
    fn partial_overapplied_caf_and_local_calls_keep_generic_dispatch() {
        for (func, arity, nargs) in [
            (Atom::Global(0), 2, 1), (Atom::Global(0), 2, 3),
            (Atom::Global(0), 0, 1), (Atom::Slot(0), 2, 2), (Atom::Free(0), 2, 2),
        ] {
            let mut gen = Gen::new();
            gen.known_globals.push((arity, ".Lknown_entry".into(), true, None));
            let args = vec![Atom::Lit(SLit::Int(7)); nargs];
            gen.expr(&SExpr::App(func, args), position(Mode::Tail));
            let expected = match nargs {
                1 => "    jmp hsc_apply_1\n",
                2 => "    jmp hsc_apply_2\n",
                _ => "    jmp hsc_apply\n",
            };
            assert!(gen.out.ends_with(expected), "nargs={nargs}, out={}", gen.out);
        }
    }

    #[test]
    fn forward_and_mutual_entries_are_registered_before_body_generation() {
        let globals = vec![
            SGlobal { name: "Main.main".into(), closure: SClosure { arity: 1, captures: Vec::new(), raw_captures: 0, nslots: 2, nraw: 0, raw_args: Vec::new(), raw_free: Vec::new(), ret_raw: false, ret_pair: None, uses_closure: false, body: SExpr::App(Atom::Global(1), vec![Atom::Slot(1)]) }, worker: None },
            SGlobal { name: "Test.other".into(), closure: SClosure { arity: 1, captures: Vec::new(), raw_captures: 0, nslots: 2, nraw: 0, raw_args: Vec::new(), raw_free: Vec::new(), ret_raw: false, ret_pair: None, uses_closure: false, body: SExpr::App(Atom::Global(0), vec![Atom::Slot(1)]) }, worker: None },
        ];
        let index = [("Main.main".to_string(), 0), ("Test.other".to_string(), 1)].into_iter().collect();
        let asm = Gen::program(&SProgram { globals, index, con_raw: HashMap::default(), con_tags: HashMap::default() });
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        for row in table.lines().take(2) {
            let label = row.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
            let target = asm
                .split_once(&format!("{label}:\n"))
                .and_then(|(_, rest)| rest.lines().find(|l| l.starts_with(".Lrf")))
                .and_then(|l| l.strip_suffix(':'))
                .unwrap_or(label);
            assert!(asm.contains(&format!("jmp {target}\n")), "expected direct jmp to {target}:\n{asm}");
        }
    }

    #[test]
    fn worker_register_swap_breaks_cycle_and_loops_in_place() {
        // Worker takes 2 raw args in %rsi, %rdi and tail-calls itself swapping them.
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let worker_closure = SClosure {
            arity: 0,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: 1,
            nraw: 2,
            raw_args: vec![(0, r0), (0, r1)],
            raw_free: Vec::new(),
            ret_raw: true,
            ret_pair: None,
            uses_closure: false,
            body: SExpr::CallWorker(0, vec![Atom::Slot(r1), Atom::Slot(r0)]),
        };
        let globals = vec![SGlobal {
            name: "Test.swap".into(),
            closure: SClosure {
                arity: 2,
                captures: Vec::new(),
                raw_captures: 0,
                nslots: 3,
                nraw: 0,
                raw_args: Vec::new(),
                raw_free: Vec::new(),
                ret_raw: false,
                ret_pair: None,
                uses_closure: false,
                body: SExpr::Atom(Atom::Slot(1)),
            },
            worker: Some((worker_closure, vec![true, true])),
        }];
        let index = [("Test.swap".to_string(), 0)].into_iter().collect();
        let asm = Gen::program(&SProgram { globals, index, con_raw: HashMap::default(), con_tags: HashMap::default() });
        // Swaps %rsi and %rdi via %rax and jumps directly to .Lloop without stack ops.
        assert!(asm.contains("movq %rdi, %rax\n    movq %rsi, %rdi\n    movq %rax, %rsi\n"), "{asm}");
        assert!(asm.contains("jmp .Lloop"), "{asm}");
    }

    #[test]
    fn unreferenced_worker_body_is_not_emitted() {
        let r0 = RAW | 0;
        let worker_closure = SClosure {
            arity: 0,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: 1,
            nraw: 1,
            raw_args: vec![(0, r0)],
            raw_free: Vec::new(),
            ret_raw: false,
            ret_pair: None,
            uses_closure: false,
            body: SExpr::Atom(Atom::Lit(SLit::Int(999))),
        };
        let globals = vec![SGlobal {
            name: "Test.unused_worker".into(),
            closure: SClosure {
                arity: 1,
                captures: Vec::new(),
                raw_captures: 0,
                nslots: 2,
                nraw: 0,
                raw_args: Vec::new(),
                raw_free: Vec::new(),
                ret_raw: false,
                ret_pair: None,
                uses_closure: false,
                body: SExpr::Atom(Atom::Slot(1)),
            },
            worker: Some((worker_closure, vec![true])),
        }];
        let index = [("Test.unused_worker".to_string(), 0)].into_iter().collect();
        let asm = Gen::program(&SProgram { globals, index, con_raw: HashMap::default(), con_tags: HashMap::default() });
        assert!(!asm.contains("999"), "unreferenced worker body should not be emitted:\n{asm}");
    }

    #[test]
    fn multiway_literal_cases_use_binary_search_for_eight_or_more_alts() {
        let mut raw_alts: Vec<SAlt> = (0..10i64)
            .map(|i| SAlt::Lit(Lit::Int(i * 10), SExpr::Atom(Atom::Lit(SLit::Int(i + 100)))))
            .collect();
        raw_alts.push(SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(0)))));
        let raw_case = SExpr::Case(Box::new(SExpr::Atom(Atom::Slot(RAW | 0))), 1, raw_alts);
        let mut g = Gen::new();
        g.expr(&raw_case, Pos { f: Frame { s: 2, a: 0, r: 1, has_closure: true }, mode: Mode::Tail, pushed: 0 });
        assert!(g.out.contains("jl .Lbs"), "raw literal case >= 8 alts should binary-search:\n{}", g.out);

        let mut sparse_boxed_alts: Vec<SAlt> = (0..10u32)
            .map(|i| SAlt::Lit(Lit::Char(char::from_u32(0x100 + i * 10).unwrap()), SExpr::Atom(Atom::Lit(SLit::Int(i as i64)))))
            .collect();
        sparse_boxed_alts.push(SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(-1)))));
        let sparse_boxed_case = SExpr::Case(Box::new(SExpr::Atom(Atom::Slot(1))), 2, sparse_boxed_alts);
        let mut g2 = Gen::new();
        g2.expr(&sparse_boxed_case, Pos { f: Frame { s: 3, a: 1, r: 0, has_closure: true }, mode: Mode::Tail, pushed: 0 });
        assert!(g2.out.contains("jl .Lbs"), "sparse boxed char literal case >= 8 alts should binary-search:\n{}", g2.out);

        // Dense char range returning static literals uses an O(1) PC-relative .rodata LUT.
        let mut dense_alts: Vec<SAlt> = (0..26u8)
            .map(|i| SAlt::Lit(Lit::Char(char::from(b'a' + i)), SExpr::Atom(Atom::Lit(SLit::Char(char::from(b'A' + i))))))
            .collect();
        dense_alts.push(SAlt::Default(SExpr::Atom(Atom::Slot(1))));
        let dense_case = SExpr::Case(Box::new(SExpr::Atom(Atom::Slot(1))), UNUSED_SLOT, dense_alts);
        let mut gd = Gen::new();
        gd.expr(&dense_case, Pos { f: Frame { s: 2, a: 1, r: 0, has_closure: true }, mode: Mode::Tail, pushed: 0 });
        assert!(gd.out.contains(".Llut"), "dense char case should emit an O(1) LUT:\n{}", gd.out);
        assert!(
            gd.rodata_tables.iter().any(|(_, entries)| entries.iter().any(|e| e.contains("hsc_charlike+"))),
            "dense char LUT should point into hsc_charlike:\n{:?}",
            gd.rodata_tables,
        );

        // Fewer than 8 alts keeps linear dispatch.
        let small_alts = vec![
            SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(10)))),
            SAlt::Lit(Lit::Int(2), SExpr::Atom(Atom::Lit(SLit::Int(20)))),
            SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(0)))),
        ];
        let small_case = SExpr::Case(Box::new(SExpr::Atom(Atom::Slot(RAW | 0))), 1, small_alts);
        let mut g3 = Gen::new();
        g3.expr(&small_case, Pos { f: Frame { s: 2, a: 0, r: 1, has_closure: true }, mode: Mode::Tail, pushed: 0 });
        assert!(!g3.out.contains("jl .Lbs"), "small literal case should stay linear:\n{}", g3.out);
    }

    #[test]
    fn frameless_thunk_tail_call_avoids_frame_setup() {
        let thunk = SClosure {
            arity: 0,
            captures: vec![Atom::Slot(1), Atom::Slot(2)],
            raw_captures: 0,
            nslots: 1,
            nraw: 0,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            ret_raw: false,
            ret_pair: None,
            uses_closure: true,
            body: SExpr::App(Atom::Global(0), vec![Atom::Free(0), Atom::Free(1)]),
        };
        let mut g = Gen::new();
        g.known_globals = vec![(2, "hsc_g0".into(), false, None)];
        g.closure_code("T_thunk", &thunk, "T_thunk");
        assert!(g.out.contains("jmp hsc_g0"), "direct thunk should tail-jump to target global:\n{}", g.out);
        assert!(!g.out.contains("movq %r14, 0(%r13)"), "frameless thunk should not build a frame:\n{}", g.out);
    }

    #[test]
    fn ascii_chars_use_static_charlike_table() {
        let mut g = Gen::new();
        g.expr(
            &SExpr::Atom(Atom::Lit(SLit::Char('Z'))),
            Pos { f: Frame { s: 1, a: 0, r: 0, has_closure: false }, mode: Mode::Tail, pushed: 0 },
        );
        assert!(g.out.contains("hsc_charlike+"), "ASCII char literal should use hsc_charlike:\n{}", g.out);
        assert!(!g.out.contains("hsc_gc"), "ASCII char literal should not allocate:\n{}", g.out);
    }

    #[test]
    fn lazy_slot_zeroing_skips_prologue_zeroing_on_non_gc_leaf() {
        // Call-free WHNF leaf skips both prologue slot zeroing and the preempt check.
        let leaf = SClosure {
            arity: 1,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: 4,
            nraw: 0,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            ret_raw: false,
            ret_pair: None,
            uses_closure: false,
            body: SExpr::Atom(Atom::Slot(1)),
        };
        let mut g_leaf = Gen::new();
        g_leaf.closure_code("Leaf", &leaf, "Leaf");
        assert!(!g_leaf.out.contains("hsc_preempt"), "call-free WHNF leaf should skip preempt check:\n{}", g_leaf.out);
        assert!(!g_leaf.out.contains("movq $0,"), "call-free WHNF leaf should not zero local slots:\n{}", g_leaf.out);

        // Non-leaf with a tail call keeps hsc_preempt/hsc_yield_rt but lazily defers slot zeroing to the cold yield path.
        let non_leaf = SClosure {
            body: SExpr::App(Atom::Slot(1), vec![Atom::Slot(1)]),
            ..leaf
        };
        let mut g = Gen::new();
        g.closure_code("NonLeaf", &non_leaf, "NonLeaf");
        let (before_preempt, after_preempt) = g.out.split_once("hsc_preempt").expect("preempt check");
        let (_, body) = after_preempt.split_once("hsc_yield_rt").expect("yield call");
        assert!(!before_preempt.contains("movq $0,"), "prologue should not zero local slots:\n{}", g.out);
        assert!(!body.contains("movq $0,"), "hot body should not zero local slots:\n{}", g.out);
    }
}

#[cfg(test)]
mod liveness_tests {
    use super::*;

    fn case_of_call(alt_uses: Vec<Atom>) -> SExpr {
        // case f@1 x@2 of _ -> Con [alt_uses]
        SExpr::Case(
            Box::new(SExpr::App(Atom::Slot(1), vec![Atom::Slot(2)])),
            3,
            vec![SAlt::Default(SExpr::Con("Test.K".into(), alt_uses))],
        )
    }

    fn gen(e: &SExpr, mode: Mode) -> String {
        let mut g = Gen::new();
        g.expr(e, Pos { f: Frame { s: 4, a: 2, r: 0, has_closure: true }, mode, pushed: 0 });
        g.out
    }

    #[test]
    fn a_scrutinee_call_clears_the_slots_nothing_uses_after_it() {
        // Neither the function nor its argument is used by the alternative: both are cleared.
        let out = gen(&case_of_call(vec![Atom::Lit(SLit::Int(1))]), Mode::Tail);
        assert_eq!(out.matches("movq $0,").count(), 2, "{out}");
        // The argument is used afterwards: only the function's slot is cleared.
        let out = gen(&case_of_call(vec![Atom::Slot(2)]), Mode::Tail);
        assert_eq!(out.matches("movq $0,").count(), 1, "{out}");
    }

    #[test]
    fn tail_calls_and_the_closure_slot_are_left_alone() {
        let out = gen(&SExpr::App(Atom::Slot(1), vec![Atom::Slot(2)]), Mode::Tail);
        assert!(!out.contains("movq $0,"), "{out}");
        let e = SExpr::Case(
            Box::new(SExpr::App(Atom::Slot(0), vec![Atom::Slot(2)])),
            3,
            vec![SAlt::Default(SExpr::Con("Test.K".into(), vec![Atom::Slot(2)]))],
        );
        assert!(!gen(&e, Mode::Tail).contains("movq $0,"));
    }

    #[test]
    fn slots_a_join_point_uses_stay_live_across_a_jump() {
        // join j = Con [x@2] in case f@1 of _ -> jump j
        let e = SExpr::Join(
            7,
            Vec::new(),
            Box::new(SExpr::Con("Test.K".into(), vec![Atom::Slot(2)])),
            Box::new(SExpr::Case(
                Box::new(SExpr::App(Atom::Slot(1), vec![Atom::Slot(2)])),
                3,
                vec![SAlt::Default(SExpr::Jump(7, Vec::new()))],
            )),
        );
        let out = gen(&e, Mode::Tail);
        assert_eq!(out.matches("movq $0,").count(), 1, "{out}");
    }
}

#[cfg(test)]
mod magic_division {
    use super::signed_magic;

    /// The quotient as the generated code computes it (see `Gen::raw_op`).
    fn quot(n: i64, d: i64) -> i64 {
        let (m, s) = signed_magic(d);
        let mut q = ((m as i128 * n as i128) >> 64) as i64;
        if d > 0 && m < 0 {
            q = q.wrapping_add(n);
        } else if d < 0 && m > 0 {
            q = q.wrapping_sub(n);
        }
        q >>= s;
        q.wrapping_add(((q as u64) >> 63) as i64)
    }

    #[test]
    fn quotients_by_constants_match_division() {
        let mut ds: Vec<i64> = (2..300).chain([1000, 1000003, 1000000007, 6700417, 1 << 20, (1 << 40) + 1, (1 << 62) - 1]).collect();
        ds.extend(ds.clone().iter().map(|d| -d));
        let mut ns: Vec<i64> = vec![0, 1, -1, i64::MAX, i64::MIN, i64::MAX - 1, i64::MIN + 1, 1 << 62, -(1 << 62)];
        let mut x: u64 = 0x9e3779b97f4a7c15;
        for _ in 0..2000 {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            ns.push(x as i64);
            ns.push((x >> (x % 60)) as i64);
            ns.push(-((x >> (x % 60)) as i64));
        }
        for &d in &ds {
            for &n in &ns {
                assert_eq!(quot(n, d), n.wrapping_div(d), "{n} quot {d}");
            }
        }
    }
}

#[cfg(test)]
mod sprint6_codegen_tests {
    use super::*;
    use crate::core::Lit;
    use crate::native::stg::{Atom, SAlt, SBind, SClosure, SExpr, SGlobal, SLit, SProgram, RAW};
    use crate::fx::FxHashMap as HashMap;

    fn simple_closure(arity: u32, nslots: u32, nraw: u32, body: SExpr) -> SClosure {
        SClosure {
            arity,
            captures: Vec::new(),
            raw_captures: 0,
            nslots,
            nraw,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            body,
            ret_raw: false,
            ret_pair: None,
            uses_closure: false,
        }
    }

    fn make_prog(globals: Vec<SGlobal>) -> SProgram {
        let index: HashMap<String, u32> = globals
            .iter()
            .enumerate()
            .map(|(i, g)| (g.name.clone(), i as u32))
            .collect();
        SProgram { globals, index, con_raw: HashMap::default(), con_tags: HashMap::default() }
    }

    #[test]
    fn integer_fast_paths_emit_inline_is_ops_and_overflow_rollback() {
        let prog = make_prog(vec![
            SGlobal {
                name: "Test.add".into(),
                closure: simple_closure(
                    2,
                    3,
                    0,
                    SExpr::Prim("integerAdd".into(), vec![Atom::Slot(1), Atom::Slot(2)]),
                ),
                worker: None,
            },
            SGlobal {
                name: "Test.eq".into(),
                closure: simple_closure(
                    2,
                    3,
                    0,
                    SExpr::Prim("integerEq".into(), vec![Atom::Slot(1), Atom::Slot(2)]),
                ),
                worker: None,
            },
            SGlobal {
                name: "Test.toInt".into(),
                closure: simple_closure(
                    1,
                    2,
                    0,
                    SExpr::Prim("integerToInt".into(), vec![Atom::Slot(1)]),
                ),
                worker: None,
            },
        ]);
        let asm = Gen::program(&prog);
        assert!(asm.contains("addq %rdx, %rcx"), "expected inline addq for integerAdd:\n{asm}");
        assert!(asm.contains("jo .Liovf"), "expected out-of-line overflow branch for integerAdd:\n{asm}");
        assert!(asm.contains("subq $32, %r12"), "expected bump-pointer rollback on overflow:\n{asm}");
        assert!(asm.contains("cmoveq "), "expected inline comparison for integerEq:\n{asm}");
    }

    #[test]
    fn nullary_globals_propagate_through_aliases_and_static_literals() {
        // g0 = True; g1 = g0 (alias); g2 = 42# (static literal); g3 = g2 (alias); g4 = return g1; g5 = return g3
        let prog = make_prog(vec![
            SGlobal { name: "GHC.Types.True".into(), closure: simple_closure(0, 1, 0, SExpr::Con("GHC.Types.True".into(), vec![])), worker: None },
            SGlobal { name: "Test.aliasTrue".into(), closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Global(0))), worker: None },
            SGlobal { name: "Test.lit42".into(), closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Int(42)))), worker: None },
            SGlobal { name: "Test.aliasLit".into(), closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Global(2))), worker: None },
            SGlobal { name: "Test.useTrue".into(), closure: simple_closure(1, 2, 0, SExpr::Atom(Atom::Global(1))), worker: None },
            SGlobal { name: "Test.useLit".into(), closure: simple_closure(1, 2, 0, SExpr::Atom(Atom::Global(3))), worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let labels: Vec<&str> = table
            .lines()
            .take(6)
            .map(|r| r.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let g4_start = asm.find(&format!("{}:\n", labels[4])).expect("g4 label");
        let g4_end = asm[g4_start..].find("jmp *(%rbp)").expect("g4 ret");
        let g4 = &asm[g4_start..g4_start + g4_end];
        assert!(g4.contains("leaq .Lcon"), "expected direct static leaq for aliased True:\n{g4}");
        assert!(!g4.contains("hsc_eval"), "aliased True should not call hsc_eval:\n{g4}");
        let g5_start = asm.find(&format!("{}:\n", labels[5])).expect("g5 label");
        let g5_end = asm[g5_start..].find("jmp *(%rbp)").expect("g5 ret");
        let g5 = &asm[g5_start..g5_start + g5_end];
        assert!(g5.contains("leaq .Llit"), "expected direct static leaq for aliased literal:\n{g5}");
        assert!(!g5.contains("hsc_eval"), "aliased literal should not call hsc_eval:\n{g5}");
    }

    #[test]
    fn let_plus_con_fuses_into_single_heap_check() {
        // let a = Con2(x, y) in Con2(a, x) -> 3 + 3 = 6 words (48 bytes) in ONE hsc_gc_rt check.
        let body = SExpr::Let(
            vec![(3, SBind::Con("Builtin.:".into(), vec![Atom::Slot(1), Atom::Slot(2)]))],
            Box::new(SExpr::Con("Builtin.:".into(), vec![Atom::Slot(3), Atom::Slot(1)])),
        );
        let prog = make_prog(vec![SGlobal {
            name: "Test.pair".into(),
            closure: simple_closure(2, 4, 0, body),
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_ret = asm[g0_start..].find("jmp *(%rbp)").expect("g0 ret");
        let g0_hot = &asm[g0_start..g0_start + g0_ret];
        let g0_end = asm[g0_start..].find(".section .rodata").expect("rodata");
        let g0_all = &asm[g0_start..g0_start + g0_end];
        assert_eq!(g0_hot.matches("call hsc_gc_rt").count(), 0, "GC stub should be out-of-line:\n{g0_hot}");
        assert_eq!(g0_all.matches("call hsc_gc_rt").count(), 1, "expected single fused GC check:\n{g0_all}");
        assert!(g0_hot.contains("addq $48, %r12"), "expected 6-word (48-byte) combined bump:\n{g0_hot}");
    }

    #[test]
    fn boxed_compare_and_branch_avoids_materializing_bool_int() {
        // case (x <# y) as raw0 of _ -> case raw0 of 0# -> 10#; _ -> 20#
        let body = SExpr::Case(
            Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            RAW | 0,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(RAW | 0))),
                RAW | 1,
                vec![
                    SAlt::Lit(Lit::Int(0), SExpr::Atom(Atom::Lit(SLit::Int(10)))),
                    SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(20)))),
                ],
            ))],
        );
        let prog = make_prog(vec![SGlobal {
            name: "Test.cmp".into(),
            closure: simple_closure(2, 3, 2, body),
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0 = &asm[g0_start..asm[g0_start..].find("\n    .data").unwrap_or(asm.len() - g0_start) + g0_start];
        assert!(g0.contains("cmpq 7(%rdi), %rcx"), "expected inline boxed cmpq:\n{g0}");
        assert!(g0.contains("jge "), "expected direct conditional jump without setl:\n{g0}");
        assert!(!g0.contains("setl "), "should not materialize 0/1 with setl:\n{g0}");
    }

    #[test]
    fn boxed_compare_peels_join_and_fuses_three_way_comparison() {
        // case (x <# y) as raw0 of _ ->
        //   join j = 30# in
        //   case raw0 of
        //     1# -> 10#
        //     _  -> case (x ># y) as raw1 of _ ->
        //             case raw1 of
        //               1# -> 20#
        //               _  -> jump j
        let inner_gt = SExpr::Case(
            Box::new(SExpr::Prim(">#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            RAW | 1,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(RAW | 1))),
                RAW | 2,
                vec![
                    SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(20)))),
                    SAlt::Default(SExpr::Jump(7, vec![])),
                ],
            ))],
        );
        let body = SExpr::Case(
            Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            RAW | 0,
            vec![SAlt::Default(SExpr::Join(
                7,
                vec![],
                Box::new(SExpr::Atom(Atom::Lit(SLit::Int(30)))),
                Box::new(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(RAW | 0))),
                    RAW | 3,
                    vec![
                        SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(10)))),
                        SAlt::Default(inner_gt),
                    ],
                )),
            ))],
        );
        let prog = make_prog(vec![SGlobal {
            name: "Test.cmp3".into(),
            closure: simple_closure(2, 3, 4, body),
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        // One cmpq in the hot path followed directly by jl and jg (no second cmpq in hot path),
        // and the tiny 0-param join is inlined directly instead of emitting an out-of-line `.Ljoin`.
        let hot = g0.split("\n.Lslow").next().unwrap_or(g0);
        assert_eq!(hot.matches("cmpq 7(%rdi), %rcx").count(), 1, "expected single 3-way cmpq:\n{hot}");
        assert!(hot.contains("jl .Lalt") && hot.contains("jg .Lalt"), "expected fused jl + jg:\n{hot}");
        assert!(!g0.contains(".Ljoin"), "expected tiny 0-param join to be inlined:\n{g0}");
    }

    #[test]
    fn box_raw_fuses_with_con_into_single_heap_check() {
        // let b = BoxRaw(r0) in Con(":", [b, xs]) => 2 + 3 = 5 words (40 bytes) in one check.
        let r0 = RAW | 0;
        let body = SExpr::Let(
            vec![(2, SBind::BoxRaw(r0))],
            Box::new(SExpr::Con("Builtin.:".into(), vec![Atom::Slot(2), Atom::Slot(1)])),
        );
        let mut closure = simple_closure(1, 3, 1, body);
        closure.raw_args = vec![(0, r0)];
        let prog = make_prog(vec![SGlobal {
            name: "Test.boxcon".into(),
            closure,
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        assert!(g0.contains("addq $40, %r12"), "expected combined 5-word (40-byte) bump:\n{g0}");
        assert_eq!(g0.matches("call hsc_gc_rt").count(), 1, "expected single GC check:\n{g0}");
    }

    #[test]
    fn int_fast_path_fuses_directly_into_known_ref_write_mutvar() {
        // case readMutVar# mv s of (s1, x) -> case (x +# 1#) as v of _ -> case writeMutVar# mv v s1 of _ -> s1
        let body = SExpr::Case(
            Box::new(SExpr::Prim("readMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            UNUSED_SLOT,
            vec![SAlt::Con(
                "Builtin.(,)".into(),
                vec![3, 4],
                SExpr::Case(
                    Box::new(SExpr::Prim("+#".into(), vec![Atom::Slot(4), Atom::Lit(SLit::Int(1))])),
                    5,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Prim("writeMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(5), Atom::Slot(3)])),
                        6,
                        vec![SAlt::Default(SExpr::Atom(Atom::Slot(3)))],
                    ))],
                ),
            )],
        );
        let prog = make_prog(vec![SGlobal {
            name: "Test.incRef".into(),
            closure: simple_closure(2, 7, 0, body),
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        assert!(
            g0.contains("movq %r14, 7(%rsi)"),
            "expected direct %r14 store into known-REF MutVar:\n{g0}",
        );
        // Only the readMutVar# checks REF tag; writeMutVar# skips the second check.
        let hot = g0.split("\n.Lslow").next().unwrap_or(g0);
        assert_eq!(
            hot.matches("jz .Lslow").count(),
            1,
            "expected single REF tag check in hot path:\n{hot}",
        );
    }

    #[test]
    fn sprint9_loop_align_and_hoisted_cold_zeroing() {
        // Self-looping function that makes a scrutinee call on the hot loop path while keeping
        // a cold local pointer slot (slot 3) only written on the exit path:
        // loop x = case helper x of True -> loop x; _ -> let z = Con("T.K", [x]) in z
        let helper_body = SExpr::Con("GHC.Types.True".into(), vec![]);
        let loop_body = SExpr::Case(
            Box::new(SExpr::App(Atom::Global(1), vec![Atom::Slot(1)])),
            2,
            vec![
                SAlt::Con("GHC.Types.True".into(), vec![], SExpr::App(Atom::Global(0), vec![Atom::Slot(1)])),
                SAlt::Default(SExpr::Let(
                    vec![(3, SBind::Con("T.K".into(), vec![Atom::Slot(1)]))],
                    Box::new(SExpr::Atom(Atom::Slot(3))),
                )),
            ],
        );
        let prog = make_prog(vec![
            SGlobal { name: "Test.loop".into(), closure: simple_closure(1, 4, 0, loop_body), worker: None },
            SGlobal { name: "Test.helper".into(), closure: simple_closure(1, 2, 0, helper_body), worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start + 1..].find("\n.Lg").map(|i| i + 1).unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        let (before_loop, in_loop) = g0.split_once(".Lloop").expect("expected .Lloop");
        assert!(before_loop.contains(".p2align 4"), "expected .p2align 4 before .Lloop:\n{g0}");
        // Cold slot 3 (offset 16(%rbp) when f.a == 0) should be zeroed before .Lloop and not re-zeroed inside the hot loop.
        assert!(before_loop.contains("movq $0, 16(%rbp)"), "expected hoisted cold slot zeroing before .Lloop:\n{g0}");
        let before_call = in_loop.split("jmp .Lrf").next().unwrap_or(in_loop);
        assert_eq!(
            before_call.matches("movq $0, 16(%rbp)").count(),
            0,
            "cold slot should not be re-zeroed inside hot loop:\n{g0}",
        );
    }

    #[test]
    fn sprint9_dead_raw_source_reuse_and_testq_zero() {
        // \r0 -> case (r0 ==# 0#) of 1# -> 0# -# r0; _ -> r0 +# 1#
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let r2 = RAW | 2;
        let neg_branch = SExpr::Case(
            Box::new(SExpr::Prim("-#".into(), vec![Atom::Lit(SLit::Int(0)), Atom::Slot(r0)])),
            r2,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(r2)))],
        );
        let add_branch = SExpr::Case(
            Box::new(SExpr::Prim("+#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(1))])),
            r2,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(r2)))],
        );
        let body = SExpr::Case(
            Box::new(SExpr::Prim("==#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(0))])),
            r1,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(r1))),
                RAW | 3,
                vec![SAlt::Lit(Lit::Int(1), neg_branch), SAlt::Default(add_branch)],
            ))],
        );
        let mut closure = simple_closure(0, 1, 4, body);
        closure.raw_args = vec![(0, r0)];
        closure.ret_raw = true;
        let prog = make_prog(vec![SGlobal { name: "Test.rawopt".into(), closure, worker: None }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        assert!(g0.contains("testq %rsi, %rsi"), "expected testq for ==# 0#:\n{g0}");
        assert!(g0.contains("negq %rsi"), "expected in-place negq for 0# -# dead r0:\n{g0}");
        assert!(g0.contains("addq $1, %rsi"), "expected in-place addq for dead r0 +# 1#:\n{g0}");
    }

    #[test]
    fn sprint9_mutvar_rax_forwarding_and_dead_state_skip() {
        // case readMutVar# mv s of (s1, v) -> case (v +# r0) as v' of _ -> case writeMutVar# mv v' s1 of s2 -> s2
        let r0 = RAW | 0;
        let body = SExpr::Case(
            Box::new(SExpr::Prim("readMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            UNUSED_SLOT,
            vec![SAlt::Con(
                "Builtin.(,)".into(),
                vec![3, 4],
                SExpr::Case(
                    Box::new(SExpr::Prim("+#".into(), vec![Atom::Slot(4), Atom::Slot(r0)])),
                    5,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Prim("writeMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(5), Atom::Slot(3)])),
                        6,
                        vec![SAlt::Default(SExpr::Atom(Atom::Slot(6)))],
                    ))],
                ),
            )],
        );
        let mut closure = simple_closure(2, 7, 1, body);
        closure.raw_args = vec![(0, r0)];
        let prog = make_prog(vec![SGlobal { name: "Test.mvfwd".into(), closure, worker: None }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        let hot = g0.split("\n.Lyield").next().unwrap_or(g0);
        // readMutVar# loads *mv into %rax and int_fast_path checks cmpb $2 directly without reloading slot 4.
        assert!(hot.contains("movq 7(%rax), %rax"), "expected readMutVar# load into %rax:\n{hot}");
        assert!(hot.contains("movq 7(%rax), %rcx"), "expected int_fast_path payload read from forwarded %rax:\n{hot}");
        // Dead state slot 3 is never zeroed on the hot path.
        assert!(!hot.contains("movq $0,"), "expected dead state slot zero-store to be skipped:\n{hot}");
    }

    #[test]
    fn sprint9_direct_reg_raw_dest_with_slow_path() {
        // \c -> case ord# c as raw0 of _ -> raw0
        let r0 = RAW | 0;
        let body = SExpr::Case(
            Box::new(SExpr::Prim("ord#".into(), vec![Atom::Slot(1)])),
            r0,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(r0)))],
        );
        let mut closure = simple_closure(1, 2, 1, body);
        closure.ret_raw = true;
        let prog = make_prog(vec![SGlobal { name: "Test.ordreg".into(), closure, worker: None }]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g0_start = asm.find(&format!("{lbl}:\n")).expect("g0 label");
        let g0_end = asm[g0_start..].find(".section .rodata").unwrap_or(asm.len() - g0_start);
        let g0 = &asm[g0_start..g0_start + g0_end];
        let hot = g0.split("\n.Lyield").next().unwrap_or(g0);
        assert!(hot.contains("movq 7(%rax), %rdi"), "expected ord# to unbox straight from %rax into %rdi:\n{hot}");
        assert!(!hot.contains("movq %rcx, 0(%rbp)"), "expected no stack spill of raw_dest:\n{hot}");
    }

    #[test]
    fn sprint10_frameless_raw_cmp_fast_exit_and_direct_r14_cont_binop() {
        // Non-self-recursive worker calling helper worker 1 exercises STG-stack frameless fast exit
        // and direct-to-%r14 folded continuation binop:
        // \r0 -> case (r0 <# 2#) of 1# -> r0; _ -> case g_w (r0 -# 1#) as a of _ -> case g_w (r0 -# 2#) as b of _ -> a +# b
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let r2 = RAW | 2;
        let add_body = SExpr::Case(
            Box::new(SExpr::Prim("+#".into(), vec![Atom::Slot(r1), Atom::Slot(r2)])),
            r2,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(r2)))],
        );
        let second_call = SExpr::Case(
            Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(2))])),
            r2,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::CallWorker(1, vec![Atom::Slot(r2)])),
                r2,
                vec![SAlt::Default(add_body)],
            ))],
        );
        let first_call = SExpr::Case(
            Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(1))])),
            r1,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::CallWorker(1, vec![Atom::Slot(r1)])),
                r1,
                vec![SAlt::Default(second_call)],
            ))],
        );
        let body = SExpr::Case(
            Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(2))])),
            r2,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(r2))),
                RAW | 3,
                vec![SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Slot(r0))), SAlt::Default(first_call)],
            ))],
        );
        let mut worker = simple_closure(0, 1, 4, body);
        worker.raw_args = vec![(0, r0)];
        worker.ret_raw = true;
        let wrapper = simple_closure(1, 2, 0, SExpr::CallWorker(0, vec![Atom::Lit(SLit::Int(10))]));
        let mut helper_worker = simple_closure(0, 1, 1, SExpr::Atom(Atom::Slot(r0)));
        helper_worker.raw_args = vec![(0, r0)];
        helper_worker.ret_raw = true;
        let helper_wrapper = simple_closure(1, 2, 0, SExpr::CallWorker(1, vec![Atom::Lit(SLit::Int(1))]));
        let prog = make_prog(vec![
            SGlobal {
                name: "Test.f".into(),
                closure: wrapper,
                worker: Some((worker, vec![true])),
            },
            SGlobal {
                name: "Test.g".into(),
                closure: helper_wrapper,
                worker: Some((helper_worker, vec![true])),
            },
        ]);
        let asm = Gen::program(&prog);
        let w_pos = asm.find("\n.Lw3:\n").expect("Test.f worker label .Lw3");
        let w_end = asm[w_pos + 1..].find("\n.Lg1:\n").map(|i| i + 1).unwrap_or(asm.len() - w_pos);
        let w_asm = &asm[w_pos.saturating_sub(20)..w_pos + w_end];
        assert!(w_asm.contains(".p2align 4\n.Lw3:"), "expected .p2align 4 before worker:\n{w_asm}");
        let (before_sub, after_sub) = w_asm.split_once("subq $").expect("frame alloc");
        assert!(before_sub.contains("cmpq $2, %rsi"), "expected frameless cmpq before subq:\n{w_asm}");
        assert!(before_sub.contains("jl .Lfast"), "expected frameless fast exit jump:\n{w_asm}");
        assert!(!before_sub.contains("hsc_preempt"), "fast exit must precede preempt check:\n{w_asm}");
        // Direct-to-%r14 raw continuation binop folds continuation pop + frame pop.
        assert!(
            after_sub.contains("addq 16(%rbp), %r14") || after_sub.contains("addq 8(%rbp), %r14"),
            "expected direct-to-%r14 folded binop in second continuation:\n{w_asm}",
        );
        // Direct %r14 store in first continuation avoids moving %r14 through %rsi before the next call.
        assert!(!after_sub.contains("movq %r14, %rsi"), "expected direct %r14 store without %rsi bounce:\n{w_asm}");
    }

    #[test]
    fn native_raw_self_rec_uses_hardware_call_ret_and_frameless_fast_exit() {
        // Self-recursive raw Int# worker (fib) lowers to a hardware call/ret native worker (.Ln*).
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let r2 = RAW | 2;
        let add_body = SExpr::Case(
            Box::new(SExpr::Prim("+#".into(), vec![Atom::Slot(r1), Atom::Slot(r2)])),
            r2,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(r2)))],
        );
        let second_call = SExpr::Case(
            Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(2))])),
            r2,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::CallWorker(0, vec![Atom::Slot(r2)])),
                r2,
                vec![SAlt::Default(add_body)],
            ))],
        );
        let first_call = SExpr::Case(
            Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(1))])),
            r1,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::CallWorker(0, vec![Atom::Slot(r1)])),
                r1,
                vec![SAlt::Default(second_call)],
            ))],
        );
        let body = SExpr::Case(
            Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(2))])),
            r2,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(r2))),
                RAW | 3,
                vec![SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Slot(r0))), SAlt::Default(first_call)],
            ))],
        );
        let mut worker = simple_closure(0, 1, 4, body);
        worker.raw_args = vec![(0, r0)];
        worker.ret_raw = true;
        let wrapper = simple_closure(1, 2, 0, SExpr::CallWorker(0, vec![Atom::Lit(SLit::Int(10))]));
        let prog = make_prog(vec![SGlobal {
            name: "Test.fib".into(),
            closure: wrapper,
            worker: Some((worker, vec![true])),
        }]);
        let asm = Gen::program(&prog);
        let n_pos = asm.find("\n.Ln").expect("native self-rec worker label");
        let n_end = asm[n_pos + 1..].find("\n.Lg1:\n").map(|i| i + 1).unwrap_or(asm.len() - n_pos);
        let n_asm = &asm[n_pos..n_pos + n_end];
        let (before_preempt, after_preempt) = n_asm.split_once("hsc_preempt").expect("preempt check");
        assert!(before_preempt.contains("cmpq $2, %rsi"), "expected frameless cmpq before preempt:\n{n_asm}");
        assert!(before_preempt.contains("jl .Lnfast"), "expected frameless fast exit jump before preempt:\n{n_asm}");
        assert!(!before_preempt.contains("subq $"), "fast exit must precede native stack alloc:\n{n_asm}");
        let (_, after_sub) = after_preempt.split_once("subq $").expect("native stack alloc");
        assert!(after_sub.contains("call .Ln"), "expected hardware call for self-recursion:\n{n_asm}");
        assert!(after_sub.contains("    ret\n") || after_sub.contains("\tret\n"), "expected hardware ret:\n{n_asm}");
    }

    #[test]
    fn sprint10_ord_leaf_fast_exit_and_cmp_cmov_tag_to_enum() {
        // isSpace-shaped 1-arg Char predicate returning a nullary global True or tagToEnum# on fast path,
        // and calling a slow helper when uc > 887.
        let uc = RAW | 0;
        let cb = RAW | 1;
        let b1 = RAW | 2;
        let s = RAW | 3;
        let b2 = RAW | 4;
        let b3 = RAW | 5;
        let final_cmp = SExpr::Case(
            Box::new(SExpr::Prim("eqWord#".into(), vec![Atom::Slot(uc), Atom::Lit(SLit::Int(160))])),
            b3,
            vec![SAlt::Default(SExpr::Prim("tagToEnum#".into(), vec![Atom::Slot(b3)]))],
        );
        let range_check = SExpr::Case(
            Box::new(SExpr::Prim("minusWord#".into(), vec![Atom::Slot(uc), Atom::Lit(SLit::Int(9))])),
            s,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Prim("leWord#".into(), vec![Atom::Slot(s), Atom::Lit(SLit::Int(4))])),
                b2,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(b2))),
                    UNUSED_SLOT,
                    vec![
                        SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Global(0))),
                        SAlt::Default(final_cmp),
                    ],
                ))],
            ))],
        );
        let fast_leaf = SExpr::Case(
            Box::new(SExpr::Prim("eqWord#".into(), vec![Atom::Slot(uc), Atom::Lit(SLit::Int(32))])),
            b1,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(b1))),
                UNUSED_SLOT,
                vec![
                    SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Global(0))),
                    SAlt::Default(range_check),
                ],
            ))],
        );
        let slow_call = SExpr::App(Atom::Global(1), vec![Atom::Slot(1)]);
        let body = SExpr::Case(
            Box::new(SExpr::Prim("ord#".into(), vec![Atom::Slot(1)])),
            uc,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Prim("leWord#".into(), vec![Atom::Slot(uc), Atom::Lit(SLit::Int(887))])),
                cb,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(cb))),
                    UNUSED_SLOT,
                    vec![SAlt::Lit(Lit::Int(1), fast_leaf), SAlt::Default(slow_call)],
                ))],
            ))],
        );
        let prog = make_prog(vec![
            SGlobal {
                name: "GHC.Types.True".into(),
                closure: simple_closure(0, 1, 0, SExpr::Con("GHC.Types.True".into(), vec![])),
                worker: None,
            },
            SGlobal {
                name: "Test.slow".into(),
                closure: simple_closure(1, 2, 0, SExpr::Con("GHC.Types.False".into(), vec![])),
                worker: None,
            },
            SGlobal {
                name: "Test.isSpace".into(),
                closure: simple_closure(1, 3, 6, body),
                worker: None,
            },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl = table.lines().nth(2).unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g2_start = asm.find(&format!("{lbl}:\n")).expect("g2 label");
        let g2_end = asm[g2_start + 1..].find("\n.Lg").or_else(|| asm[g2_start + 1..].find("\n.section .rodata")).map(|i| i + 1).unwrap_or(asm.len() - g2_start);
        let g2 = &asm[g2_start..g2_start + g2_end];
        let (fast_part, slow_part) = g2.split_once("\n.Lfull").expect("expected frameless .Lfull label");
        assert!(!fast_part.contains("subq $"), "fast path must be frameless:\n{fast_part}");
        assert!(!fast_part.contains("hsc_preempt"), "fast path must skip preempt check:\n{fast_part}");
        assert!(fast_part.contains("cmpq $887, %rcx"), "expected range check on fast path:\n{fast_part}");
        assert!(fast_part.contains("cmoveq %rax, %r14"), "expected cmp+cmov tagToEnum# fusion:\n{fast_part}");
        assert!(!fast_part.contains("sete "), "tagToEnum# fusion should not emit setcc:\n{fast_part}");
        assert!(slow_part.contains("subq $"), "slow path should allocate frame:\n{slow_part}");
    }

    #[test]
    fn sprint10_pure_leaf_case_skips_preempt_and_dead_state_loop_skips_rewrite() {
        // 1. Pure leaf multi-alt case (e.g. toSimpleUpperCase) skips hsc_preempt.
        let leaf_body = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![
                SAlt::Lit(Lit::Char('a'), SExpr::Atom(Atom::Lit(SLit::Char('A')))),
                SAlt::Lit(Lit::Char('b'), SExpr::Atom(Atom::Lit(SLit::Char('B')))),
                SAlt::Default(SExpr::Atom(Atom::Slot(1))),
            ],
        );
        // 2. Self-recursive MutVar loop where state param (slot 2) is only passed to readMutVar#/writeMutVar#
        //    and self-call passes a nullary unit global (Global(0)).
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let loop_body = SExpr::Case(
            Box::new(SExpr::Prim("readMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            UNUSED_SLOT,
            vec![SAlt::Con(
                "Builtin.(,)".into(),
                vec![3, 4],
                SExpr::Case(
                    Box::new(SExpr::Prim("writeMutVar#".into(), vec![Atom::Slot(1), Atom::Slot(4), Atom::Slot(3)])),
                    5,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Prim("==#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(0))])),
                        r1,
                        vec![SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Atom(Atom::Slot(r1))),
                            UNUSED_SLOT,
                            vec![
                                SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Global(0))),
                                SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Int(1))])),
                                    r1,
                                    vec![SAlt::Default(SExpr::CallWorker(
                                        2,
                                        vec![Atom::Slot(r1), Atom::Slot(1), Atom::Global(0)],
                                    ))],
                                )),
                            ],
                        ))],
                    ))],
                ),
            )],
        );
        let mut loop_worker = simple_closure(2, 6, 2, loop_body);
        loop_worker.raw_args = vec![(0, r0)];
        let prog = make_prog(vec![
            SGlobal {
                name: "Builtin.()".into(),
                closure: simple_closure(0, 1, 0, SExpr::Con("Builtin.()".into(), vec![])),
                worker: None,
            },
            SGlobal {
                name: "Test.upper".into(),
                closure: simple_closure(1, 2, 0, leaf_body),
                worker: None,
            },
            SGlobal {
                name: "Test.mvloop".into(),
                closure: simple_closure(
                    3,
                    4,
                    0,
                    SExpr::CallWorker(2, vec![Atom::Lit(SLit::Int(10)), Atom::Slot(2), Atom::Slot(3)]),
                ),
                worker: Some((loop_worker, vec![true, false, false])),
            },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl1 = table.lines().nth(1).unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let g1_start = asm.find(&format!("{lbl1}:\n")).expect("g1 label");
        let g1_end = asm[g1_start + 1..].find("\n.Lg").or_else(|| asm[g1_start + 1..].find("\n.Lw")).map(|i| i + 1).unwrap_or(asm.len() - g1_start);
        let g1 = &asm[g1_start..g1_start + g1_end];
        assert!(!g1.contains("hsc_preempt"), "pure leaf multi-alt case should skip preempt check:\n{g1}");

        let w2_start = asm.find(".Lw").expect("worker label");
        let w2_end = asm[w2_start + 1..].find("\n.Lyield").map(|i| i + 1).unwrap_or(asm.len() - w2_start);
        let w2_hot = &asm[w2_start..w2_start + w2_end];
        assert!(w2_hot.contains(".Lloop"), "expected self-loop in worker:\n{w2_hot}");
        // Self-tail-call back to .Lloop should not rewrite the dead state param slot with .Lcon.
        let back_edge = w2_hot.split("jmp .Lloop").next().unwrap_or(w2_hot);
        assert!(!back_edge.contains("leaq .Lcon"), "dead state param should not be rewritten in self-loop:\n{w2_hot}");
    }

    #[test]
    fn int_fast_path_evaluates_thunk_operands_natively_out_of_line() {
        let add_slots = SGlobal {
            name: "Test.add".into(),
            closure: simple_closure(2, 3, 0, SExpr::Prim("+#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            worker: None,
        };
        let prog = make_prog(vec![add_slots]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl0 = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let start = asm.find(&format!("{lbl0}:\n")).expect("g0");
        let body = &asm[start..];
        assert!(body.contains(".Lopev"), "expected cold operand eval stub:\n{body}");
        assert!(
            body.contains("jmp hsc_enter_thunk"),
            "expected native hsc_enter_thunk in operand stub:\n{body}"
        );
        assert!(body.contains(".Lopret"), "expected operand eval continuation:\n{body}");
    }

    #[test]
    fn word_not_and_conversions_compile_inline() {
        let not_g = SGlobal {
            name: "Test.wnot".into(),
            closure: simple_closure(1, 2, 0, SExpr::Prim("not#".into(), vec![Atom::Slot(1)])),
            worker: None,
        };
        let i2w_g = SGlobal {
            name: "Test.i2w".into(),
            closure: simple_closure(1, 2, 0, SExpr::Prim("int2Word#".into(), vec![Atom::Slot(1)])),
            worker: None,
        };
        let prog = make_prog(vec![not_g, i2w_g]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl0 = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let lbl1 = table.lines().nth(1).unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let slice_fn = |lbl: &str| {
            let start = asm.find(&format!("{lbl}:\n")).expect("label");
            let end = asm[start + 1..]
                .find("\n    .p2align")
                .or_else(|| asm[start + 1..].find("\n.section"))
                .map(|i| start + 1 + i)
                .unwrap_or(asm.len());
            &asm[start..end]
        };
        let g0 = slice_fn(lbl0);
        let g1 = slice_fn(lbl1);
        assert!(g0.contains("notq"), "expected inline notq for not#:\n{g0}");
        assert!(g1.contains("movq %rax, %r14"), "expected zero-alloc return for boxed int2Word#:\n{g1}");
        let g1_hot = g1.split("\n.Lyield").next().unwrap_or(g1);
        assert!(!g1_hot.contains("hsc_gc"), "expected no allocation on hot path of boxed int2Word#:\n{g1_hot}");
    }

    #[test]
    fn fused_unboxed_read_write_word_array_avoids_allocation() {
        // Case(readWordArray# slot1 raw0 slot2, UNUSED, [(,) [slot3, raw1] ->
        //   Case(and# raw1 1#, raw2, [_ -> writeWordArray# slot1 raw0 raw2 slot3])])
        let mut c = simple_closure(
            2,
            4,
            3,
            SExpr::Case(
                Box::new(SExpr::Prim(
                    "readWordArray#".into(),
                    vec![Atom::Slot(1), Atom::Slot(RAW | 0), Atom::Slot(2)],
                )),
                UNUSED_SLOT,
                vec![SAlt::Con(
                    "Builtin.(,)".into(),
                    vec![3, RAW | 1],
                    SExpr::Case(
                        Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(RAW | 1), Atom::Lit(SLit::Int(1))])),
                        RAW | 2,
                        vec![SAlt::Default(SExpr::Prim(
                            "writeWordArray#".into(),
                            vec![Atom::Slot(1), Atom::Slot(RAW | 0), Atom::Slot(RAW | 2), Atom::Slot(3)],
                        ))],
                    ),
                )],
            ),
        );
        c.raw_args = vec![(0, RAW | 0)];
        let g = SGlobal { name: "Test.rw".into(), closure: c, worker: None };
        let prog = make_prog(vec![g]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbl0 = table.lines().next().unwrap().rsplit_once(',').unwrap().1.split_whitespace().next().unwrap();
        let start = asm.find(&format!("{lbl0}:\n")).expect("g0");
        let end = asm[start + 1..].find("\n.section").map(|i| start + 1 + i).unwrap_or(asm.len());
        let g0 = &asm[start..end];
        let hot = g0.split("\n.Lslow").next().unwrap_or(g0);
        // Hot path should perform a single BYTES tag check and zero heap allocations (no ja .Lgc).
        assert_eq!(hot.matches("jz .Lslow").count(), 1, "expected single BYTES check:\n{hot}");
        assert!(!hot.contains("ja .Lgc"), "expected zero heap allocation on hot path:\n{hot}");
        assert!(hot.contains("7(%rax,%rdx,8)"), "expected indexed word array load/store:\n{hot}");
    }

    #[test]
    fn static_short_string_literals_emit_static_cons_and_share_tails() {
        let g_empty = SGlobal {
            name: "Test.empty".into(),
            closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Str(String::new())))),
            worker: None,
        };
        let g_ka = SGlobal {
            name: "Test.ka".into(),
            closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Str("ka".into())))),
            worker: None,
        };
        let g_a = SGlobal {
            name: "Test.a".into(),
            closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Str("a".into())))),
            worker: None,
        };
        let long_s = "x".repeat(MAX_STATIC_STR_LEN + 1);
        let g_long = SGlobal {
            name: "Test.long".into(),
            closure: simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Str(long_s)))),
            worker: None,
        };
        let prog = make_prog(vec![g_empty, g_ka, g_a, g_long]);
        let asm = Gen::program(&prog);
        let rel = asm.split_once(".section .data.rel.ro").expect("rel.ro section").1;
        // "ka" and "a" share the 'a':[] cons cell, so only 2 static cons objects are emitted.
        assert_eq!(rel.matches(".Lscon").count(), 3, "2 label defs + 1 tail ref expected:\n{rel}");
        // Only the oversized string calls hsc_mk_literal.
        assert_eq!(
            asm.matches("call hsc_mk_literal_rt").count(),
            1,
            "only long string should call hsc_mk_literal_rt"
        );
    }

    #[test]
    fn addr_literals_are_static_raw_addresses() {
        // A function returning an `Addr#` literal (a table in a `where`) builds nothing at run
        // time: the literal is one static ADDR object of its NUL-terminated bytes, shared.
        let table = || SExpr::Atom(Atom::Lit(SLit::Addr("\u{1}\u{2}\u{c8}".into())));
        let prog = make_prog(vec![
            SGlobal { name: "Test.f".into(), closure: simple_closure(1, 2, 0, table()), worker: None },
            SGlobal { name: "Test.g".into(), closure: simple_closure(1, 2, 0, table()), worker: None },
        ]);
        let asm = Gen::program(&prog);
        assert!(!asm.contains("call hsc_mk_literal_rt"), "expected no runtime literal:\n{asm}");
        let rel = asm.split_once(".section .data.rel.ro").expect("rel.ro section").1;
        let hdr = header(ADDR, 2, 0);
        assert_eq!(rel.matches(&format!(".quad {hdr}, 0, .L")).count(), 1, "one shared static ADDR:\n{rel}");
        assert!(asm.contains(".ascii \"\\001\\002\\310\\000\""), "expected NUL-terminated bytes:\n{asm}");
    }

    #[test]
    fn cold_error_arms_move_out_of_line() {
        // Global 0: GHC.Internal.Err.error (arity 2, diverging).
        let err_g = SGlobal {
            name: "GHC.Internal.Err.error".into(),
            closure: simple_closure(2, 3, 0, SExpr::Fail("err".into())),
            worker: None,
        };
        // Global 1: raw compare_and_branch where False calls error and True returns raw0.
        let mut raw_cmp = simple_closure(
            0,
            1,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(RAW | 0), Atom::Lit(SLit::Int(10))])),
                RAW | 1,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(RAW | 1))),
                    UNUSED_SLOT,
                    vec![
                        SAlt::Lit(
                            Lit::Int(0),
                            SExpr::App(
                                Atom::Global(0),
                                vec![Atom::Lit(SLit::Int(0)), Atom::Lit(SLit::Int(1))],
                            ),
                        ),
                        SAlt::Default(SExpr::Prim(
                            "+#".into(),
                            vec![Atom::Slot(RAW | 0), Atom::Lit(SLit::Int(1))],
                        )),
                    ],
                ))],
            ),
        );
        raw_cmp.raw_args = vec![(0, RAW | 0)];
        raw_cmp.ret_raw = true;
        let g1 = SGlobal { name: "Test.raw_bounds".into(), closure: raw_cmp, worker: None };
        // Global 2: boxed_compare_and_branch where True calls error and False returns slot1.
        let boxed_cmp = simple_closure(
            1,
            2,
            1,
            SExpr::Case(
                Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(1), Atom::Lit(SLit::Int(0))])),
                RAW | 0,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(RAW | 0))),
                    UNUSED_SLOT,
                    vec![
                        SAlt::Lit(
                            Lit::Int(1),
                            SExpr::App(
                                Atom::Global(0),
                                vec![Atom::Lit(SLit::Int(0)), Atom::Lit(SLit::Int(1))],
                            ),
                        ),
                        SAlt::Default(SExpr::Atom(Atom::Slot(1))),
                    ],
                ))],
            ),
        );
        let g2 = SGlobal { name: "Test.boxed_bounds".into(), closure: boxed_cmp, worker: None };
        // Global 3: Con + Default where Con is cold error and Default is hot.
        let con_case = simple_closure(
            1,
            2,
            0,
            SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(1))),
                UNUSED_SLOT,
                vec![
                    SAlt::Con(
                        "Builtin.[]".into(),
                        vec![],
                        SExpr::App(
                            Atom::Global(0),
                            vec![Atom::Lit(SLit::Int(0)), Atom::Lit(SLit::Int(1))],
                        ),
                    ),
                    SAlt::Default(SExpr::Atom(Atom::Slot(1))),
                ],
            ),
        );
        let g3 = SGlobal { name: "Test.con_bounds".into(), closure: con_case, worker: None };
        let prog = make_prog(vec![err_g, g1, g2, g3]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(4)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let slice_fn = |lbl: &str| {
            let start = asm.find(&format!("{lbl}:\n")).expect("label");
            let end = lbls
                .iter()
                .filter_map(|other| {
                    if *other == lbl {
                        None
                    } else {
                        asm[start + 1..].find(&format!("\n{other}:\n")).map(|i| start + 1 + i)
                    }
                })
                .chain(asm[start + 1..].find("\n    .section").map(|i| start + 1 + i))
                .min()
                .unwrap_or(asm.len());
            &asm[start..end]
        };
        let err_lbl = lbls[0];
        let err_target = slice_fn(err_lbl)
            .lines()
            .find(|l| l.starts_with(".Lrf"))
            .and_then(|l| l.strip_suffix(':'))
            .unwrap_or(err_lbl);
        for (name, lbl) in [("raw", lbls[1]), ("boxed", lbls[2]), ("con", lbls[3])] {
            let body = slice_fn(lbl);
            let ret_pos = body
                .find("jmp *(%rbp)")
                .into_iter()
                .chain(body.find("jmp hsc_eval"))
                .min()
                .unwrap_or_else(|| panic!("{name}: missing ret:\n{body}"));
            let err_pos = body
                .find(&format!("jmp {err_target}"))
                .unwrap_or_else(|| panic!("{name}: missing err call:\n{body}"));
            assert!(
                ret_pos < err_pos,
                "{name}: expected hot path before cold error call:\n{body}"
            );
        }
    }

    #[test]
    fn native_eval_both_free_operands_in_int_double_and_boxed_cmp() {
        // Thunk closures capturing 2 free variables (Atom::Free(0), Atom::Free(1)) like `eval` in interp.
        let mk_thunk = |body: SExpr| {
            let mut c = simple_closure(0, 1, 0, body);
            c.uses_closure = true;
            c.captures = vec![Atom::Lit(SLit::Int(1)), Atom::Lit(SLit::Int(2))];
            c
        };
        let int_mul = SGlobal {
            name: "Test.int_mul".into(),
            closure: mk_thunk(SExpr::Prim("*#".into(), vec![Atom::Free(0), Atom::Free(1)])),
            worker: None,
        };
        let dbl_add = SGlobal {
            name: "Test.dbl_add".into(),
            closure: mk_thunk(SExpr::Prim("+##".into(), vec![Atom::Free(0), Atom::Free(1)])),
            worker: None,
        };
        let mut cmp_c = mk_thunk(SExpr::Case(
            Box::new(SExpr::Prim("<#".into(), vec![Atom::Free(0), Atom::Free(1)])),
            RAW | 0,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(RAW | 0))),
                UNUSED_SLOT,
                vec![
                    SAlt::Lit(Lit::Int(0), SExpr::Atom(Atom::Lit(SLit::Int(0)))),
                    SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(1)))),
                ],
            ))],
        ));
        cmp_c.nraw = 1;
        let boxed_cmp = SGlobal { name: "Test.boxed_cmp".into(), closure: cmp_c, worker: None };
        let prog = make_prog(vec![int_mul, dbl_add, boxed_cmp]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(3)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let slice_fn = |lbl: &str| {
            let start = asm.find(&format!("{lbl}:\n")).expect("label");
            let end = lbls
                .iter()
                .filter_map(|other| {
                    if *other == lbl {
                        None
                    } else {
                        asm[start + 1..].find(&format!("\n{other}:\n")).map(|i| start + 1 + i)
                    }
                })
                .chain(asm[start + 1..].find("\n    .section").map(|i| start + 1 + i))
                .min()
                .unwrap_or(asm.len());
            &asm[start..end]
        };
        for (name, lbl, marker) in [
            ("int_mul", lbls[0], ".Lhave_ops"),
            ("dbl_add", lbls[1], ".Lhave_xmm"),
            ("boxed_cmp", lbls[2], "cmpq 7(%rdx), %rcx"),
        ] {
            let body = slice_fn(lbl);
            assert!(body.contains(marker), "{name}: missing {marker}:\n{body}");
            // Both operand tag checks must branch to `.Lopev` (native eval) on untagged/thunk pointers.
            let hot = body.split("\n.Lopev").next().unwrap_or(body);
            assert!(
                hot.matches("jz .Lopev").count() >= 2,
                "{name}: expected native eval for both operands:\n{hot}"
            );
            // Second operand thunk eval preserves unboxed lhs in %rcx across hsc_eval.
            assert!(body.contains("movq %rcx, 8(%rbp)"), "{name}: expected %rcx raw stack save:\n{body}");
        }
    }

    #[test]
    fn raw_double_inline_sse2_and_zero_alloc_chain() {
        // Global 0: raw-double worker computing `if x <## 1.0 then x else sqrtDouble# (x *## x +## 1.0)`
        // returning raw Double# in %r14 with zero heap allocation or runtime calls.
        let r0 = RAW | RAW_DOUBLE | 0;
        let r1 = RAW | RAW_DOUBLE | 1;
        let r2 = RAW | RAW_DOUBLE | 2;
        let r_cmp = RAW | 3;
        let mut worker_c = simple_closure(
            0,
            1,
            4,
            SExpr::Case(
                Box::new(SExpr::Prim("<##".into(), vec![Atom::Slot(r0), Atom::Lit(SLit::Double(1.0))])),
                r_cmp,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(r_cmp))),
                    UNUSED_SLOT,
                    vec![
                        SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Slot(r0))),
                        SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim("*##".into(), vec![Atom::Slot(r0), Atom::Slot(r0)])),
                            r1,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Prim("+##".into(), vec![Atom::Slot(r1), Atom::Lit(SLit::Double(1.0))])),
                                r2,
                                vec![SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim("sqrtDouble#".into(), vec![Atom::Slot(r2)])),
                                    r1,
                                    vec![SAlt::Default(SExpr::Atom(Atom::Slot(r1)))],
                                ))],
                            ))],
                        )),
                    ],
                ))],
            ),
        );
        worker_c.raw_args = vec![(0, r0)];
        worker_c.ret_raw = true;
        // Global 1: boxed Double input -> raw_dest double_fast_path -> BoxRaw into DOUBLE cell.
        let mut boxed_c = simple_closure(
            1,
            2,
            1,
            SExpr::Case(
                Box::new(SExpr::Prim("+##".into(), vec![Atom::Slot(1), Atom::Lit(SLit::Double(2.5))])),
                r0,
                vec![SAlt::Default(SExpr::Atom(Atom::Slot(r0)))],
            ),
        );
        boxed_c.nraw = 1;
        let g0 = SGlobal { name: "Test.raw_dbl".into(), closure: worker_c, worker: None };
        let g1 = SGlobal { name: "Test.box_dbl".into(), closure: boxed_c, worker: None };
        let prog = make_prog(vec![g0, g1]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(2)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let slice_fn = |lbl: &str| {
            let start = asm.find(&format!("{lbl}:\n")).expect("label");
            let end = lbls
                .iter()
                .filter_map(|other| {
                    if *other == lbl {
                        None
                    } else {
                        asm[start + 1..].find(&format!("\n{other}:\n")).map(|i| start + 1 + i)
                    }
                })
                .chain(asm[start + 1..].find("\n    .section").map(|i| start + 1 + i))
                .min()
                .unwrap_or(asm.len());
            &asm[start..end]
        };
        let body0 = slice_fn(lbls[0]);
        let body1 = slice_fn(lbls[1]);
        // Worker uses fused ucomisd + mulsd %xmm0, %xmm0 + addsd + sqrtsd, with zero GC/prim calls.
        assert!(body0.contains("ucomisd"), "missing fused ucomisd:\n{body0}");
        assert!(body0.contains("mulsd %xmm0, %xmm0"), "missing same-arg square mulsd:\n{body0}");
        assert!(body0.contains("addsd"), "missing addsd:\n{body0}");
        assert!(body0.contains("sqrtsd %xmm0, %xmm0"), "missing sqrtsd:\n{body0}");
        assert!(!body0.contains("hsc_gc_rt"), "unexpected GC in raw double worker:\n{body0}");
        assert!(!body0.contains("hsc_prim"), "unexpected hsc_prim in raw double worker:\n{body0}");
        // Boxed-to-raw-to-boxed emits DOUBLE cell header tag, not INT.
        let double_hdr = format!("movq ${}, (%rax)", header(DOUBLE, 1, 0));
        assert!(body1.contains(&double_hdr), "expected DOUBLE header when boxing RAW_DOUBLE:\n{body1}");
    }

    #[test]
    fn case_fastpath_and_imm_cmp_flip_opts() {
        // Global 0: tail-recursive list walker `case xs of [] -> 0; (h:t) -> walk t`
        // Expects: no `testq %r14, %r14`, no `movq $0,` on hot path, and single `cmpl` falling through into `:`.
        let list_walk = simple_closure(
            1,
            4,
            0,
            SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(1))),
                UNUSED_SLOT,
                vec![
                    SAlt::Con("Builtin.[]".into(), vec![], SExpr::Atom(Atom::Lit(SLit::Int(0)))),
                    SAlt::Con(
                        "Builtin.:".into(),
                        vec![2, 3],
                        SExpr::App(Atom::Global(0), vec![Atom::Slot(3)]),
                    ),
                ],
            ),
        );
        // Global 1: raw worker comparing `2 ># x` and `0 ># x` (Imm LHS, Reg RHS).
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let mut imm_cmp = simple_closure(
            0,
            1,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim(">#".into(), vec![Atom::Lit(SLit::Int(2)), Atom::Slot(r0)])),
                r1,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Atom(Atom::Slot(r1))),
                    UNUSED_SLOT,
                    vec![
                        SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(10)))),
                        SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim(">#".into(), vec![Atom::Lit(SLit::Int(0)), Atom::Slot(r0)])),
                            r1,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Atom(Atom::Slot(r1))),
                                UNUSED_SLOT,
                                vec![
                                    SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(20)))),
                                    SAlt::Default(SExpr::Atom(Atom::Slot(r0))),
                                ],
                            ))],
                        )),
                    ],
                ))],
            ),
        );
        imm_cmp.raw_args = vec![(0, r0)];
        imm_cmp.ret_raw = true;
        let prog = make_prog(vec![
            SGlobal { name: "Test.walk".into(), closure: list_walk, worker: None },
            SGlobal { name: "Test.immcmp".into(), closure: imm_cmp, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(2)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let slice_fn = |lbl: &str| {
            let start = asm.find(&format!("{lbl}:\n")).expect("label");
            let end = lbls
                .iter()
                .filter_map(|other| {
                    if *other == lbl {
                        None
                    } else {
                        asm[start + 1..].find(&format!("\n{other}:\n")).map(|i| start + 1 + i)
                    }
                })
                .chain(asm[start + 1..].find("\n    .section").map(|i| start + 1 + i))
                .min()
                .unwrap_or(asm.len());
            &asm[start..end]
        };
        let walk_asm = slice_fn(lbls[0]);
        let walk_hot = walk_asm
            .split("\n.Lchk")
            .next()
            .unwrap_or(walk_asm)
            .split("\n.Lyield")
            .next()
            .unwrap_or(walk_asm);
        assert!(!walk_hot.contains("testq %r14, %r14"), "unexpected NULL check on Con case:\n{walk_hot}");
        assert!(!walk_hot.contains("movq $0,"), "unexpected clear_dead store on GC-free tail case:\n{walk_hot}");
        assert!(!walk_hot.contains("movl 4(%r14), %ecx"), "expected single-compare 2-way Con fall-through:\n{walk_hot}");
        assert!(walk_hot.contains("testb $2, %r14b"), "expected 1-uop tag check for hot `:` branch:\n{walk_hot}");
        assert!(walk_hot.contains("jz .Lalt"), "expected direct fall-through to hot `:` branch:\n{walk_hot}");

        let cmp_asm = slice_fn(lbls[1]);
        assert!(!cmp_asm.contains("movq $2, %rcx"), "expected flipped cmpq $2, reg:\n{cmp_asm}");
        assert!(!cmp_asm.contains("movq $0, %rcx"), "expected flipped testq reg, reg:\n{cmp_asm}");
        assert!(cmp_asm.contains("cmpq $2, %rsi"), "missing cmpq $2, %rsi:\n{cmp_asm}");
        assert!(cmp_asm.contains("testq %rsi, %rsi"), "missing testq %rsi, %rsi:\n{cmp_asm}");
    }

    #[test]
    fn loop_hoist_bytes_and_bit_ops() {
        // Worker loop: clear_loop(arr, s, i#, lim#)
        //   case readWordArray# arr (i# >> 6) s of (s1, w#) ->
        //     let w'# = w# `and#` ((1# `uncheckedShiftL#` (i# `andI#` 63#)) `xor#` -1#)
        //     case writeWordArray# arr (i# >> 6) w'# s1 of s2 ->
        //       case (i# <# lim#) of 1# -> clear_loop(arr, s2, i# + 1#, lim#); _ -> ()
        let r_i = RAW | 0;
        let r_lim = RAW | 1;
        let r_widx = RAW | 2;
        let r_w = RAW | 3;
        let r_rem = RAW | 4;
        let r_mask = RAW | 5;
        let r_not = RAW | 6;
        let r_w2 = RAW | 7;
        let r_cmp = RAW | 8;
        let r_next = RAW | 9;
        let mut clear_loop = simple_closure(
            2,
            5,
            10,
            SExpr::Case(
                Box::new(SExpr::Prim("uncheckedIShiftRA#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(6))])),
                r_widx,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim(
                        "readWordArray#".into(),
                        vec![Atom::Slot(1), Atom::Slot(r_widx), Atom::Slot(2)],
                    )),
                    UNUSED_SLOT,
                    vec![SAlt::Con(
                        "Builtin.(,)".into(),
                        vec![3, r_w],
                        SExpr::Case(
                            Box::new(SExpr::Prim("andI#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(63))])),
                            r_rem,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Prim(
                                    "uncheckedShiftL#".into(),
                                    vec![Atom::Lit(SLit::Int(1)), Atom::Slot(r_rem)],
                                )),
                                r_mask,
                                vec![SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim(
                                        "xor#".into(),
                                        vec![Atom::Slot(r_mask), Atom::Lit(SLit::Int(-1))],
                                    )),
                                    r_not,
                                    vec![SAlt::Default(SExpr::Case(
                                        Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_w), Atom::Slot(r_not)])),
                                        r_w2,
                                        vec![SAlt::Default(SExpr::Case(
                                            Box::new(SExpr::Prim(
                                                "writeWordArray#".into(),
                                                vec![Atom::Slot(1), Atom::Slot(r_widx), Atom::Slot(r_w2), Atom::Slot(3)],
                                            )),
                                            4,
                                            vec![SAlt::Default(SExpr::Case(
                                                Box::new(SExpr::Prim("<#".into(), vec![Atom::Slot(r_i), Atom::Slot(r_lim)])),
                                                r_cmp,
                                                vec![SAlt::Default(SExpr::Case(
                                                    Box::new(SExpr::Atom(Atom::Slot(r_cmp))),
                                                    UNUSED_SLOT,
                                                    vec![
                                                        SAlt::Lit(
                                                            Lit::Int(1),
                                                            SExpr::Case(
                                                                Box::new(SExpr::Prim(
                                                                    "+#".into(),
                                                                    vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(1))],
                                                                )),
                                                                r_next,
                                                                vec![SAlt::Default(SExpr::CallWorker(
                                                                    0,
                                                                    vec![
                                                                        Atom::Slot(1),
                                                                        Atom::Slot(4),
                                                                        Atom::Slot(r_next),
                                                                        Atom::Slot(r_lim),
                                                                    ],
                                                                ))],
                                                            ),
                                                        ),
                                                        SAlt::Default(SExpr::Con("Builtin.()".into(), vec![])),
                                                    ],
                                                ))],
                                            ))],
                                        ))],
                                    ))],
                                ))],
                            ))],
                        ),
                    )],
                ))],
            ),
        );
        clear_loop.raw_args = vec![(0, r_i), (0, r_lim)];

        // Bit-test loop: test_bit(arr, s, i#) -> 1# if bit set else 0#
        let mut test_bit = simple_closure(
            2,
            4,
            7,
            SExpr::Case(
                Box::new(SExpr::Prim("uncheckedIShiftRA#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(6))])),
                r_widx,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim(
                        "readWordArray#".into(),
                        vec![Atom::Slot(1), Atom::Slot(r_widx), Atom::Slot(2)],
                    )),
                    UNUSED_SLOT,
                    vec![SAlt::Con(
                        "Builtin.(,)".into(),
                        vec![3, r_w],
                        SExpr::Case(
                            Box::new(SExpr::Prim("andI#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(63))])),
                            r_rem,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Prim(
                                    "uncheckedShiftL#".into(),
                                    vec![Atom::Lit(SLit::Int(1)), Atom::Slot(r_rem)],
                                )),
                                r_mask,
                                vec![SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_w), Atom::Slot(r_mask)])),
                                    r_not,
                                    vec![SAlt::Default(SExpr::Case(
                                        Box::new(SExpr::Prim(
                                            "neWord#".into(),
                                            vec![Atom::Slot(r_not), Atom::Lit(SLit::Int(0))],
                                        )),
                                        r_w2,
                                        vec![SAlt::Default(SExpr::Case(
                                            Box::new(SExpr::Atom(Atom::Slot(r_w2))),
                                            UNUSED_SLOT,
                                            vec![
                                                SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(1)))),
                                                SAlt::Default(SExpr::Atom(Atom::Lit(SLit::Int(0)))),
                                            ],
                                        ))],
                                    ))],
                                ))],
                            ))],
                        ),
                    )],
                ))],
            ),
        );
        test_bit.raw_args = vec![(0, r_i)];
        test_bit.ret_raw = true;

        let wrapper = simple_closure(
            2,
            3,
            0,
            SExpr::CallWorker(
                0,
                vec![
                    Atom::Slot(1),
                    Atom::Slot(2),
                    Atom::Lit(SLit::Int(0)),
                    Atom::Lit(SLit::Int(100)),
                ],
            ),
        );
        let prog = make_prog(vec![
            SGlobal {
                name: "Test.clearLoop".into(),
                closure: wrapper,
                worker: Some((clear_loop, vec![false, false, true, true])),
            },
            SGlobal { name: "Test.testBit".into(), closure: test_bit, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let w_start = asm.find(".Lw").expect("worker label");
        let w_end = asm[w_start + 1..].find("\n.Lg").or_else(|| asm[w_start + 1..].find("\n    .section")).map(|i| w_start + 1 + i).unwrap_or(asm.len());
        let w_asm = &asm[w_start..w_end];
        let (pre_hdr, after_loop) = w_asm.split_once("\n.Lloop").expect("expected .Lloop");
        let loop_body = after_loop.split("\n.Lpre_eval").next().unwrap_or(after_loop).split("\n.Lyield").next().unwrap_or(after_loop);
        assert!(pre_hdr.contains("testb $7, %al"), "expected hoisted WHNF tag check in pre-header:\n{pre_hdr}");
        assert!(!loop_body.contains("jz .Lslow"), "unexpected per-iteration BYTES check inside loop:\n{loop_body}");
        assert!(loop_body.contains("btrq "), "expected fused btrq in clear_loop:\n{loop_body}");
        assert!(!loop_body.contains("shlq "), "unexpected shlq when btrq fused:\n{loop_body}");
        assert!(!loop_body.contains("movq $0,"), "unexpected dead state store inside loop:\n{loop_body}");

        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(2)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let tb_lbl = lbls[1];
        let tb_start = asm.find(&format!("{tb_lbl}:\n")).expect("testBit label");
        let tb_end = asm[tb_start + 1..]
            .find("\n.Lg")
            .into_iter()
            .chain(asm[tb_start + 1..].find("\n.Lw"))
            .chain(asm[tb_start + 1..].find("\n    .section"))
            .map(|i| tb_start + 1 + i)
            .min()
            .unwrap_or(asm.len());
        let tb_asm = &asm[tb_start..tb_end];
        assert!(tb_asm.contains("btq "), "expected fused btq in testBit:\n{tb_asm}");
        assert!(tb_asm.contains("jc "), "expected jc branch after btq:\n{tb_asm}");
        assert!(!tb_asm.contains("shlq "), "unexpected shlq when btq fused:\n{tb_asm}");
    }

    #[test]
    fn bit_ops_const_casts_and_recursive_join() {
        // Recursive SExpr::Join whose body performs `Data.Array.Base.bOOL_NOT_BIT` with explicit
        // `word2Int#` / `int2Word# 1#` / `int2Word# -1#` casts and compacted raw slot reuse
        // (`r_rem == r_mask == r_not == r_res`): self-jumps must not poison `ALL_LIVE`, and
        // `try_bit_op` must fuse the chain into a single `btrq`.
        let r_i = RAW | 0;
        let r_w = RAW | 1;
        let r_rem = RAW | 2;
        let r_rem_i = RAW | 2;
        let r_one = RAW | 3;
        let r_mask = RAW | 2;
        let r_m1 = RAW | 3;
        let r_not = RAW | 2;
        let r_res = RAW | 2;
        let join_code = SExpr::Case(
            Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(63))])),
            r_rem,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Prim("word2Int#".into(), vec![Atom::Slot(r_rem)])),
                r_rem_i,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim("int2Word#".into(), vec![Atom::Lit(SLit::Int(1))])),
                    r_one,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Prim(
                            "uncheckedShiftL#".into(),
                            vec![Atom::Slot(r_one), Atom::Slot(r_rem_i)],
                        )),
                        r_mask,
                        vec![SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim("int2Word#".into(), vec![Atom::Lit(SLit::Int(-1))])),
                            r_m1,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Prim("xor#".into(), vec![Atom::Slot(r_mask), Atom::Slot(r_m1)])),
                                r_not,
                                vec![SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_w), Atom::Slot(r_not)])),
                                    r_res,
                                    vec![SAlt::Default(SExpr::Case(
                                        Box::new(SExpr::Atom(Atom::Slot(r_res))),
                                        UNUSED_SLOT,
                                        vec![
                                            SAlt::Lit(Lit::Int(0), SExpr::Jump(1, vec![Atom::Slot(1)])),
                                            SAlt::Default(SExpr::Atom(Atom::Slot(r_res))),
                                        ],
                                    ))],
                                ))],
                            ))],
                        ))],
                    ))],
                ))],
            ))],
        );
        let mut c = simple_closure(
            3,
            4,
            4,
            SExpr::Join(1, vec![2], Box::new(join_code), Box::new(SExpr::Jump(1, vec![Atom::Slot(1)]))),
        );
        c.raw_args = vec![(0, r_i), (1, r_w)];
        c.ret_raw = true;

        // `btq` with a `SExpr::Join` between `neWord#` and the 1#/0# case (as in `when (p && ...)`).
        let bt_body = SExpr::Case(
            Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_i), Atom::Lit(SLit::Int(63))])),
            r_rem,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Prim(
                    "uncheckedShiftL#".into(),
                    vec![Atom::Lit(SLit::Int(1)), Atom::Slot(r_rem)],
                )),
                r_mask,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim("and#".into(), vec![Atom::Slot(r_w), Atom::Slot(r_mask)])),
                    r_not,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Prim(
                            "neWord#".into(),
                            vec![Atom::Slot(r_not), Atom::Lit(SLit::Int(0))],
                        )),
                        r_res,
                        vec![SAlt::Default(SExpr::Join(
                            9,
                            vec![2],
                            Box::new(SExpr::Atom(Atom::Lit(SLit::Int(7)))),
                            Box::new(SExpr::Case(
                                Box::new(SExpr::Atom(Atom::Slot(r_res))),
                                UNUSED_SLOT,
                                vec![
                                    SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Int(42)))),
                                    SAlt::Default(SExpr::Jump(9, vec![Atom::Slot(1)])),
                                ],
                            )),
                        ))],
                    ))],
                ))],
            ))],
        );
        let mut c_bt = simple_closure(3, 4, 4, bt_body);
        c_bt.raw_args = vec![(0, r_i), (1, r_w)];
        c_bt.ret_raw = true;

        let prog = make_prog(vec![
            SGlobal { name: "Test.joinBtr".into(), closure: c, worker: None },
            SGlobal { name: "Test.joinBt".into(), closure: c_bt, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let body = asm.split_once("\n.Lg").expect("body label").1;
        assert!(body.contains("btrq "), "expected fused btrq inside recursive Join:\n{body}");
        assert!(body.contains("btq "), "expected fused btq with peeled Join:\n{body}");
        assert!(!body.contains("shlq "), "unexpected shlq when btrq/btq fused:\n{body}");
    }

    #[test]
    fn case_atom_eval_stub_jumps_directly_to_hsc_enter_thunk() {
        // 1-arg leaf-fast-exit scrutinee emits a frameless `.Lentry_eval` stub jumping straight
        // to `hsc_enter_thunk`; general 2-arg `Case (Atom (Slot 1))` emits `.Leval` jumping
        // directly to `hsc_enter_thunk` without reloading Slot 1 over `%r14`.
        let body1 = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![
                SAlt::Con("Builtin.[]".into(), vec![], SExpr::Atom(Atom::Lit(SLit::Int(0)))),
                SAlt::Con("Builtin.:".into(), vec![2, 3], SExpr::Atom(Atom::Slot(2))),
            ],
        );
        let c1 = simple_closure(1, 4, 0, body1);
        let body2 = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![
                SAlt::Con("Builtin.[]".into(), vec![], SExpr::Atom(Atom::Slot(2))),
                SAlt::Con("Builtin.:".into(), vec![3, 4], SExpr::Atom(Atom::Slot(3))),
            ],
        );
        let c2 = simple_closure(2, 5, 0, body2);
        let prog = make_prog(vec![
            SGlobal { name: "Test.headOr0".into(), closure: c1, worker: None },
            SGlobal { name: "Test.headOrDef".into(), closure: c2, worker: None },
        ]);
        let asm = Gen::program(&prog);
        assert!(asm.contains("hsc_enter_thunk:\n"), "expected hsc_enter_thunk runtime entry");
        let (_, fn_asm) = asm.split_once("\n.Lg").expect("body label");
        let (_, entry_rest) = fn_asm.split_once("\n.Lentry_eval").expect("expected frameless 1-arg entry eval stub");
        let entry_stub = entry_rest.split_once("\n.Lentry_k").expect("expected entry continuation label").0;
        assert!(
            entry_stub.contains("jmp hsc_enter_thunk"),
            "expected frameless entry eval stub to jump directly to hsc_enter_thunk:\n{entry_stub}"
        );
        let (_, eval_rest) = fn_asm.split_once("\n.Leval").expect("expected cold thunk eval stub");
        let stub = eval_rest.split_once("\n.Lk").expect("expected continuation label").0;
        assert!(
            stub.contains("jmp hsc_enter_thunk"),
            "expected Case atom stub to jump directly to hsc_enter_thunk:\n{stub}"
        );
        assert!(
            !stub.contains("jmp hsc_eval"),
            "Case atom stub should not re-enter full hsc_eval:\n{stub}"
        );
    }

    #[test]
    fn boxed_ptr_cache_keeps_string_compare_loop_register_only() {
        // 2-arg boxed pointer self-recursive loop (`String` `compare` pattern): loop parameters
        // and unpacked `:` fields stay in `CACHE_REGS` with zero `(%rbp)` accesses in the hot
        // `.Lloop` body.
        let r_lt = RAW | 0;
        let r_gt = RAW | 1;
        let body = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![
                SAlt::Con(
                    "Builtin.[]".into(),
                    vec![],
                    SExpr::Case(
                        Box::new(SExpr::Atom(Atom::Slot(2))),
                        UNUSED_SLOT,
                        vec![
                            SAlt::Con("Builtin.[]".into(), vec![], SExpr::Con("GHC.Types.EQ".into(), vec![])),
                            SAlt::Con("Builtin.:".into(), vec![UNUSED_SLOT, UNUSED_SLOT], SExpr::Con("GHC.Types.LT".into(), vec![])),
                        ],
                    ),
                ),
                SAlt::Con(
                    "Builtin.:".into(),
                    vec![3, 4],
                    SExpr::Case(
                        Box::new(SExpr::Atom(Atom::Slot(2))),
                        UNUSED_SLOT,
                        vec![
                            SAlt::Con("Builtin.[]".into(), vec![], SExpr::Con("GHC.Types.GT".into(), vec![])),
                            SAlt::Con(
                                "Builtin.:".into(),
                                vec![5, 6],
                                SExpr::Case(
                                    Box::new(SExpr::Prim("ltChar#".into(), vec![Atom::Slot(3), Atom::Slot(5)])),
                                    r_lt,
                                    vec![SAlt::Default(SExpr::Case(
                                        Box::new(SExpr::Atom(Atom::Slot(r_lt))),
                                        UNUSED_SLOT,
                                        vec![
                                            SAlt::Lit(Lit::Int(1), SExpr::Con("GHC.Types.LT".into(), vec![])),
                                            SAlt::Default(SExpr::Case(
                                                Box::new(SExpr::Prim("gtChar#".into(), vec![Atom::Slot(3), Atom::Slot(5)])),
                                                r_gt,
                                                vec![SAlt::Default(SExpr::Case(
                                                    Box::new(SExpr::Atom(Atom::Slot(r_gt))),
                                                    UNUSED_SLOT,
                                                    vec![
                                                        SAlt::Lit(Lit::Int(1), SExpr::Con("GHC.Types.GT".into(), vec![])),
                                                        SAlt::Default(SExpr::App(
                                                            Atom::Global(0),
                                                            vec![Atom::Slot(4), Atom::Slot(6)],
                                                        )),
                                                    ],
                                                ))],
                                            )),
                                        ],
                                    ))],
                                ),
                            ),
                        ],
                    ),
                ),
            ],
        );
        let c = simple_closure(2, 7, 2, body);
        let prog = make_prog(vec![SGlobal { name: "Test.cmpStr".into(), closure: c, worker: None }]);
        let asm = Gen::program(&prog);
        let (_, fn_asm) = asm.split_once("\n.Lg").expect("body label");
        let (_, loop_rest) = fn_asm.split_once("\n.Lloop").expect("expected .Lloop");
        let (hot_loop, _) = loop_rest.split_once("jmp .Lloop").expect("expected backedge jmp .Lloop");
        assert!(
            !hot_loop.contains("(%rbp)"),
            "expected zero (%rbp) stack accesses in hot String compare .Lloop:\n{hot_loop}"
        );
    }

    #[test]
    fn boxed_ptr_cache_preserves_safe_slots_after_fast_raw_eviction() {
        // When all 6 CACHE_REGS are full (4 dirty boxed pointers + 2 raw ints) and a `!slow_used`
        // raw-dest `int_fast_path` calls `fresh_reg`, the evicted boxed pointer is spilled to its
        // stack slot and marked safe. Subsequent `zero_unsafe_slots` must NOT overwrite that slot
        // with `$0`.
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let r2 = RAW | 2;
        let body = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![SAlt::Con(
                "Test.Bin".into(),
                vec![2, 3, 4, 5],
                // Evaluate slot 3 as INT (`negateInt#`) -> populates r1 and marks slot 3 KnownVal::Kind(INT).
                SExpr::Case(
                    Box::new(SExpr::Prim("negateInt#".into(), vec![Atom::Slot(3)])),
                    r1,
                    vec![SAlt::Default(
                        // Now slot 3 is known INT, r1 is raw, r0 is raw (param), slots 2..5 are dirty ptrs (6 regs full!).
                        // `xorI#` with slot 3 (known INT) and r1 (raw) has `!slow_used` and calls `fresh_reg`,
                        // evicting dirty pointer slot 2 (`movq %rdi, 24(%rbp)`).
                        SExpr::Case(
                            Box::new(SExpr::Prim("xorI#".into(), vec![Atom::Slot(r1), Atom::Slot(3)])),
                            r2,
                            vec![SAlt::Default(
                                // Force a GC-capable call (`zero_unsafe_slots`) while slot 2 is still live.
                                SExpr::Case(
                                    Box::new(SExpr::App(Atom::Global(1), vec![Atom::Slot(r2), Atom::Slot(r0)])),
                                    6,
                                    vec![SAlt::Default(SExpr::Con(
                                        "Test.Pair".into(),
                                        vec![Atom::Slot(2), Atom::Slot(6)],
                                    ))],
                                ),
                            )],
                        ),
                    )],
                ),
            )],
        );
        let mut worker_c = simple_closure(1, 7, 3, body);
        worker_c.raw_args = vec![(0, r0)];
        let helper_c = simple_closure(2, 3, 0, SExpr::Atom(Atom::Slot(1)));
        let prog = make_prog(vec![
            SGlobal {
                name: "Test.f".into(),
                closure: simple_closure(2, 3, 0, SExpr::CallWorker(0, vec![Atom::Lit(SLit::Int(1)), Atom::Slot(2)])),
                worker: Some((worker_c, vec![true, false])),
            },
            SGlobal { name: "Test.h".into(), closure: helper_c, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let (_, fn_asm) = asm.split_once("\n.Lw").expect("worker label");
        let (hot_before_call, _) = fn_asm.split_once("jmp .Lg").expect("call to helper");
        let mut saw_spill = false;
        for line in hot_before_call.lines() {
            let trimmed = line.trim();
            if let Some(rest) = trimmed.strip_prefix("movq %") {
                if let Some((reg, dst)) = rest.split_once(", ") {
                    if ["rdi", "rsi", "r8", "r9", "r10", "r11"].contains(&reg) && dst.ends_with("(%rbp)") {
                        saw_spill = true;
                        let after_spill = &hot_before_call[hot_before_call.find(trimmed).unwrap() + trimmed.len()..];
                        let zero_instr = format!("movq $0, {dst}");
                        assert!(
                            !after_spill.contains(&zero_instr),
                            "spilled slot {dst} (from %{reg}) was overwritten with $0:\n{hot_before_call}"
                        );
                    }
                }
            }
        }
        assert!(saw_spill, "expected a cached pointer spill before the call:\n{hot_before_call}");
    }

    #[test]
    fn two_way_con_dispatch_falls_through_when_default_is_cold_error() {
        // Two constructor arms + a diverging `patError` default should dispatch the smaller
        // constructor with a single `je` and fall through into the larger constructor, emitting
        // `patError` out of line.
        let err_global = simple_closure(1, 2, 0, SExpr::Fail("patError".into()));
        let body = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(1))),
            UNUSED_SLOT,
            vec![
                SAlt::Con("Test.Tip".into(), vec![], SExpr::Atom(Atom::Lit(SLit::Int(0)))),
                SAlt::Con("Test.Bin".into(), vec![2, 3], SExpr::Atom(Atom::Slot(2))),
                SAlt::Default(SExpr::App(Atom::Global(0), vec![Atom::Lit(SLit::Int(1))])),
            ],
        );
        let c = simple_closure(1, 4, 0, body);
        let prog = make_prog(vec![
            SGlobal { name: "Control.Exception.Base.patError".into(), closure: err_global, worker: None },
            SGlobal { name: "Test.unboxTree".into(), closure: c, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let fn_lbl = table
            .lines()
            .nth(1)
            .unwrap()
            .rsplit_once(',')
            .unwrap()
            .1
            .split_whitespace()
            .next()
            .unwrap();
        let fn_start = asm.find(&format!("{fn_lbl}:\n")).expect("unboxTree label");
        let fn_end = asm[fn_start + 1..]
            .find("\n.Lg")
            .or_else(|| asm[fn_start + 1..].find("\n    .section"))
            .map(|i| fn_start + 1 + i)
            .unwrap_or(asm.len());
        let fn_asm = &asm[fn_start..fn_end];
        let hot = fn_asm.split("\n.Leval").next().unwrap_or(fn_asm);
        assert!(
            hot.contains("movq 8(%r14), %r14") || hot.contains("movq 8(%r14), %rsi"),
            "expected Bin arm to fall through directly in hot body:\n{hot}"
        );
        assert!(
            !hot.contains("patError"),
            "expected patError default to be emitted cold:\n{hot}"
        );
    }

    #[test]
    fn static_lit_globals_fold_into_immediates_and_propagate_checked_kind() {
        // Mirrors `Data.Map.balanceL`: top-level constant `delta = 3`, 5-field `Bin` unpacked
        // while `rs` (Slot 1) is live, computing `delta * rs`, comparing `ls > delta * rs`, and
        // reusing `rs` in `1 + rs` without a duplicate tag check or stack spill.
        let r_prod = RAW | 0;
        let r_cmp = RAW | 1;
        let delta_c = simple_closure(0, 1, 0, SExpr::Atom(Atom::Lit(SLit::Int(3))));
        let body = SExpr::Case(
            Box::new(SExpr::Atom(Atom::Slot(2))),
            UNUSED_SLOT,
            vec![
                SAlt::Con("Test.Tip".into(), vec![], SExpr::Atom(Atom::Slot(1))),
                SAlt::Con(
                    "Test.Bin".into(),
                    vec![3, 4, 5, 6, 7],
                    SExpr::Case(
                        Box::new(SExpr::Prim("*#".into(), vec![Atom::Global(0), Atom::Slot(1)])),
                        r_prod,
                        vec![SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim(">#".into(), vec![Atom::Slot(3), Atom::Slot(r_prod)])),
                            r_cmp,
                            vec![SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Atom(Atom::Slot(r_cmp))),
                                UNUSED_SLOT,
                                vec![
                                    SAlt::Lit(
                                        Lit::Int(1),
                                        SExpr::Con(
                                            "Test.Bin".into(),
                                            vec![Atom::Slot(3), Atom::Slot(4), Atom::Slot(5), Atom::Slot(6), Atom::Slot(7)],
                                        ),
                                    ),
                                    SAlt::Default(SExpr::Prim(
                                        "+#".into(),
                                        vec![Atom::Lit(SLit::Int(1)), Atom::Slot(1)],
                                    )),
                                ],
                            ))],
                        ))],
                    ),
                ),
            ],
        );
        let c = simple_closure(2, 8, 2, body);
        let prog = make_prog(vec![
            SGlobal { name: "Test.delta".into(), closure: delta_c, worker: None },
            SGlobal { name: "Test.balanceCheck".into(), closure: c, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let fn_lbl = table
            .lines()
            .nth(1)
            .unwrap()
            .rsplit_once(',')
            .unwrap()
            .1
            .split_whitespace()
            .next()
            .unwrap();
        let fn_start = asm.find(&format!("{fn_lbl}:\n")).expect("balanceCheck label");
        let fn_end = asm[fn_start + 1..]
            .find("\n.Lg")
            .or_else(|| asm[fn_start + 1..].find("\n    .section"))
            .map(|i| fn_start + 1 + i)
            .unwrap_or(asm.len());
        let fn_asm = &asm[fn_start..fn_end];
        let hot = fn_asm.split("\n.Lyield").next().unwrap_or(fn_asm);
        assert!(
            hot.contains("imulq $3, 7(%rax), "),
            "expected delta = 3 to fold into immediate 3-operand imulq into a free CACHE_REG:\n{hot}"
        );
        // Only 2 hot operand WHNF tag checks total (once for `rs` in `delta * rs`, once for `ls` in
        // `ls > prod`); `delta` needs 0 checks and `1 + rs` reuses `rs`'s propagated `known_kind`.
        let int_checks = hot.matches("jz .Lopev").count();
        assert_eq!(
            int_checks, 2,
            "expected exactly 2 hot INT tag checks (rs once, ls once), got {int_checks}:\n{hot}"
        );
    }

    #[test]
    fn raw_capture_thunk_emits_closure_header_and_zero_alloc_worker_tail_jump() {
        // Worker `Test.build(v#, d#)` allocates a raw-capture thunk capturing `(v#, d#)` that
        // computes `(2*v#, d#-1)` in CACHE_REGS and tail-jumps back to `Test.build/worker`.
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let mut thunk = simple_closure(
            0,
            1,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim("-#".into(), vec![Atom::Slot(r1), Atom::Lit(SLit::Int(1))])),
                r1,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim("*#".into(), vec![Atom::Lit(SLit::Int(2)), Atom::Slot(r0)])),
                    r0,
                    vec![SAlt::Default(SExpr::CallWorker(0, vec![Atom::Slot(r0), Atom::Slot(r1)]))],
                ))],
            ),
        );
        thunk.captures = vec![Atom::Slot(r0), Atom::Slot(r1)];
        thunk.raw_captures = 2;
        thunk.raw_free = vec![(0, r0), (1, r1)];

        let mut worker = simple_closure(0, 2, 2, SExpr::Closure(Box::new(thunk)));
        worker.raw_args = vec![(0, r0), (0, r1)];

        let entry = simple_closure(2, 3, 0, SExpr::Atom(Atom::Slot(1)));
        let caller = simple_closure(
            0,
            1,
            0,
            SExpr::CallWorker(0, vec![Atom::Lit(SLit::Int(1)), Atom::Lit(SLit::Int(10))]),
        );
        let prog = make_prog(vec![
            SGlobal { name: "Test.build".into(), closure: entry, worker: Some((worker, vec![true, true])) },
            SGlobal { name: "Main.main".into(), closure: caller, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let expected_hdr = closure_header(THUNK, 3, 2, 0);
        assert!(
            asm.contains(&format!("movq ${expected_hdr}, 0(%rax)"))
                || asm.contains(&format!("movabsq ${expected_hdr}, %rcx")),
            "expected THUNK closure_header with raw_captures=2:\n{asm}"
        );
        assert!(
            asm.contains("movb $9, (%rcx)"),
            "expected hsc_upd_ret to overwrite kind byte directly to IND"
        );
        assert_eq!(
            crate::machine::heap::size_of((expected_hdr & !0xff) | IND as u64 | (7u64 << 32)),
            3,
            "heap::size_of must mask kind::IND size to 16 bits"
        );
        // Locate the emitted child thunk label `.Lc...`.
        let c_start = asm.find("\n.Lc").expect("child thunk label") + 1;
        let c_end = asm[c_start + 1..]
            .find("\n.L")
            .or_else(|| asm[c_start + 1..].find("\n    .section"))
            .map(|i| c_start + 1 + i)
            .unwrap_or(asm.len());
        let thunk_asm = &asm[c_start..c_end];
        assert!(
            thunk_asm.contains("movq 16(%r14), ") && thunk_asm.contains("movq 24(%r14), "),
            "expected raw_free loads from closure tail:\n{thunk_asm}"
        );
        assert!(
            !thunk_asm.contains("hsc_gc") && !thunk_asm.contains("cmpq %r13"),
            "raw-capture thunk should not allocate or check heap:\n{thunk_asm}"
        );
        assert!(
            thunk_asm.contains("jmp .Lw"),
            "raw-capture thunk should tail-jump directly to worker:\n{thunk_asm}"
        );
    }

    #[test]
    fn pair_worker_returns_in_r14_rax_without_allocation_and_unpacks_into_cache_regs() {
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        // PairRet worker returning `(r0, Slot(1))` with `(raw0=true, raw1=false)`.
        let mut worker = simple_closure(
            1,
            2,
            1,
            SExpr::Con("Builtin.(,)".into(), vec![Atom::Slot(r0), Atom::Slot(1)]),
        );
        worker.raw_args = vec![(0, r0)];
        worker.ret_pair = Some((true, false));

        let entry = simple_closure(2, 3, 0, SExpr::Atom(Atom::Slot(1)));
        // Caller unpacks the pair worker call `(v, st)` and returns `v +# 1` boxed (or returns st).
        let caller = simple_closure(
            1,
            3,
            1,
            SExpr::Case(
                Box::new(SExpr::CallWorker(0, vec![Atom::Lit(SLit::Int(41)), Atom::Slot(1)])),
                UNUSED_SLOT,
                vec![SAlt::Con(
                    "Builtin.(,)".into(),
                    vec![r1, 2],
                    SExpr::Atom(Atom::Slot(2)),
                )],
            ),
        );
        let prog = make_prog(vec![
            SGlobal { name: "Test.mkPair".into(), closure: entry, worker: Some((worker, vec![true, false])) },
            SGlobal { name: "Main.main".into(), closure: caller, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let w_start = asm.find("\n.Lw").expect("worker label") + 1;
        let w_end = asm[w_start + 1..]
            .find("\n.Lf")
            .or_else(|| asm[w_start + 1..].find("\n    .section"))
            .map(|i| w_start + 1 + i)
            .unwrap_or(asm.len());
        let worker_asm = &asm[w_start..w_end];
        assert!(
            !worker_asm.contains("hsc_gc") && !worker_asm.contains("cmpq %r13"),
            "PairRet worker should return without allocating:\n{worker_asm}"
        );
        assert!(
            worker_asm.contains(", %r14") && worker_asm.contains(", %rax"),
            "PairRet worker should populate both %r14 and %rax:\n{worker_asm}"
        );
        // Caller continuation `.Lk...` should unpack %r14 and %rax directly into cache registers
        // without dereferencing a heap pair (`8(%r14)` / `16(%r14)`).
        let k_start = asm.find("\n.Lk").expect("continuation label") + 1;
        let k_end = asm[k_start + 1..]
            .find("\n.L")
            .or_else(|| asm[k_start + 1..].find("\n    .section"))
            .map(|i| k_start + 1 + i)
            .unwrap_or(asm.len());
        let cont_asm = &asm[k_start..k_end];
        assert!(
            cont_asm.contains("movq %r14, %rsi") && cont_asm.contains("movq %rax, %rdi"),
            "PairRet continuation should unpack %r14 and %rax into CACHE_REGS:\n{cont_asm}"
        );
        assert!(
            !cont_asm.contains("8(%r14)") && !cont_asm.contains("16(%r14)"),
            "PairRet continuation must not dereference heap pair fields:\n{cont_asm}"
        );
    }

    #[test]
    fn selector_thunk_sets_selector_header_bit() {
        let mut sel_thunk = simple_closure(
            0,
            3,
            0,
            SExpr::Case(
                Box::new(SExpr::Atom(Atom::Free(0))),
                UNUSED_SLOT,
                vec![SAlt::Con("Builtin.(,)".into(), vec![1, 2], SExpr::Atom(Atom::Slot(1)))],
            ),
        );
        sel_thunk.captures = vec![Atom::Slot(1)];
        sel_thunk.uses_closure = true;

        let mut ord_thunk = simple_closure(0, 1, 0, SExpr::Atom(Atom::Free(0)));
        ord_thunk.captures = vec![Atom::Slot(1)];
        ord_thunk.uses_closure = true;

        let main = simple_closure(
            1,
            4,
            0,
            SExpr::Let(
                vec![
                    (2, SBind::Closure(sel_thunk)),
                    (3, SBind::Closure(ord_thunk)),
                ],
                Box::new(SExpr::Con("Builtin.(,)".into(), vec![Atom::Slot(2), Atom::Slot(3)])),
            ),
        );
        let prog = make_prog(vec![SGlobal { name: "Main.main".into(), closure: main, worker: None }]);
        let asm = Gen::program(&prog);
        let sel_hdr = closure_header(THUNK, 2, 0, 0) | SELECTOR_BIT;
        let ord_hdr = closure_header(THUNK, 2, 0, 0);
        assert!(
            asm.contains(&format!("movabsq ${sel_hdr}, %rcx"))
                || asm.contains(&format!("movq ${sel_hdr}, ")),
            "selector thunk must emit SELECTOR_BIT header ({sel_hdr}):\n{asm}"
        );
        assert!(
            asm.contains(&format!("movabsq ${ord_hdr}, %rcx"))
                || asm.contains(&format!("movq ${ord_hdr}, ")),
            "ordinary 1-capture thunk must not emit SELECTOR_BIT header ({ord_hdr}):\n{asm}"
        );
    }

    #[test]
    fn inline_ptr_eq_emits_cmpq_without_ffi() {
        let r0 = RAW | 0;
        // 1. Fused branch: case reallyUnsafePtrEquality# x y as r of _ -> case r of 1# -> True; _ -> False
        let branch_body = SExpr::Case(
            Box::new(SExpr::Prim("reallyUnsafePtrEquality#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            r0,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Atom(Atom::Slot(r0))),
                UNUSED_SLOT,
                vec![
                    SAlt::Lit(Lit::Int(1), SExpr::Con("GHC.Types.True".into(), vec![])),
                    SAlt::Default(SExpr::Con("GHC.Types.False".into(), vec![])),
                ],
            ))],
        );
        // 2. Fused tagToEnum#: case reallyUnsafePtrEquality# x y as r of _ -> tagToEnum# r
        let tag_body = SExpr::Case(
            Box::new(SExpr::Prim("reallyUnsafePtrEquality#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            r0,
            vec![SAlt::Default(SExpr::Prim("tagToEnum#".into(), vec![Atom::Slot(r0)]))],
        );
        // 3. Direct boxed tail prim: reallyUnsafePtrEquality# x y
        let boxed_body = SExpr::Prim("reallyUnsafePtrEquality#".into(), vec![Atom::Slot(1), Atom::Slot(2)]);
        let prog = make_prog(vec![
            SGlobal { name: "Test.ptrBranch".into(), closure: simple_closure(2, 3, 1, branch_body), worker: None },
            SGlobal { name: "Test.ptrTag".into(), closure: simple_closure(2, 3, 1, tag_body), worker: None },
            SGlobal { name: "Test.ptrBoxed".into(), closure: simple_closure(2, 3, 0, boxed_body), worker: None },
        ]);
        let asm = Gen::program(&prog);
        let start = asm.find("\n.Lg").expect("generated function label");
        let end = asm[start..].find("hsc_code_end:").map(|i| start + i).unwrap_or(asm.len());
        let body = &asm[start..end];
        assert!(
            !body.contains("hsc_prim"),
            "pointer equality should be inlined without calling hsc_prim:\n{body}"
        );
        assert!(
            !body.contains("hsc_eval"),
            "pointer equality must not force its operands:\n{body}"
        );
        assert!(
            body.matches("testq $-8, ").count() >= 3,
            "expected tag-ignoring testq $-8 for all three pointer-equality patterns:\n{body}"
        );
        assert!(
            body.matches("cmoveq ").count() >= 2,
            "expected cmoveq for tagToEnum# and boxed pointer-equality patterns:\n{body}"
        );
    }

    #[test]
    fn bit_scans_and_byteswap_compile_inline() {
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let mk_raw_worker = |op: &str| {
            let mut c = simple_closure(
                0,
                1,
                2,
                SExpr::Case(
                    Box::new(SExpr::Prim(op.into(), vec![Atom::Slot(r0)])),
                    r1,
                    vec![SAlt::Default(SExpr::Atom(Atom::Slot(r1)))],
                ),
            );
            c.raw_args = vec![(0, r0)];
            c.ret_raw = true;
            c
        };
        let prog = make_prog(vec![
            SGlobal { name: "Test.clz".into(), closure: mk_raw_worker("clz#"), worker: None },
            SGlobal { name: "Test.ctz".into(), closure: mk_raw_worker("ctz#"), worker: None },
            SGlobal { name: "Test.bswap".into(), closure: mk_raw_worker("byteSwap#"), worker: None },
        ]);
        let asm = Gen::program(&prog);
        let start = asm.find("\n.Lg").expect("generated function label");
        let end = asm[start..].find("hsc_code_end:").map(|i| start + i).unwrap_or(asm.len());
        let body = &asm[start..end];
        assert!(!body.contains("hsc_prim"), "bit scans should not call hsc_prim:\n{body}");
        assert!(body.contains("bsrq "), "expected inline bsrq for clz#:\n{body}");
        assert!(body.contains("xorq $63, "), "expected xorq $63 for clz#:\n{body}");
        assert!(body.contains("bsfq "), "expected inline bsfq for ctz#:\n{body}");
        assert!(body.contains("bswapq "), "expected inline bswapq for byteSwap#:\n{body}");
    }

    #[test]
    fn sized_int_conversions_compile_inline() {
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let mk_raw_worker = |op: &str| {
            let mut c = simple_closure(
                0,
                1,
                2,
                SExpr::Case(
                    Box::new(SExpr::Prim(op.into(), vec![Atom::Slot(r0)])),
                    r1,
                    vec![SAlt::Default(SExpr::Atom(Atom::Slot(r1)))],
                ),
            );
            c.raw_args = vec![(0, r0)];
            c.ret_raw = true;
            c
        };
        let prog = make_prog(vec![
            SGlobal { name: "Test.i8".into(), closure: mk_raw_worker("intToInt8#"), worker: None },
            SGlobal { name: "Test.i16".into(), closure: mk_raw_worker("intToInt16#"), worker: None },
            SGlobal { name: "Test.i32".into(), closure: mk_raw_worker("intToInt32#"), worker: None },
            SGlobal { name: "Test.w8".into(), closure: mk_raw_worker("wordToWord8#"), worker: None },
            SGlobal { name: "Test.w16".into(), closure: mk_raw_worker("wordToWord16#"), worker: None },
            SGlobal { name: "Test.w32".into(), closure: mk_raw_worker("wordToWord32#"), worker: None },
            SGlobal { name: "Test.w8tow".into(), closure: mk_raw_worker("word8ToWord#"), worker: None },
        ]);
        let asm = Gen::program(&prog);
        let start = asm.find("\n.Lg").expect("generated function label");
        let end = asm[start..].find("hsc_code_end:").map(|i| start + i).unwrap_or(asm.len());
        let body = &asm[start..end];
        assert!(!body.contains("hsc_prim"), "sized int conversions should not call hsc_prim:\n{body}");
        assert!(body.contains("movsbq "), "expected movsbq for intToInt8#:\n{body}");
        assert!(body.contains("movswq "), "expected movswq for intToInt16#:\n{body}");
        assert!(body.contains("movslq "), "expected movslq for intToInt32#:\n{body}");
        assert!(body.contains("movzbq "), "expected movzbq for wordToWord8#:\n{body}");
        assert!(body.contains("movzwq "), "expected movzwq for wordToWord16#:\n{body}");
        assert!(body.contains("movl "), "expected 32-bit zero-extending movl for wordToWord32#:\n{body}");
    }

    #[test]
    fn touch_plus_addr_and_offaddr_ops_compile_inline() {
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        // 1. Fused touch# in Case should emit zero hsc_prim calls and return directly.
        let touch_body = SExpr::Case(
            Box::new(SExpr::Prim("touch#".into(), vec![Atom::Slot(1), Atom::Slot(2)])),
            UNUSED_SLOT,
            vec![SAlt::Default(SExpr::Atom(Atom::Slot(1)))],
        );
        // 2. plusAddr# with raw offset should inline ADDR allocation + offset add.
        let mut plus_closure = simple_closure(
            1,
            2,
            1,
            SExpr::Prim("plusAddr#".into(), vec![Atom::Slot(1), Atom::Slot(r0)]),
        );
        plus_closure.raw_args = vec![(1, r0)];
        // 3. Fused readWord8OffAddr# -> writeWideCharOffAddr# -> touch# sharing known ADDR kind.
        let mut rw_closure = simple_closure(
            2,
            5,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim(
                    "readWord8OffAddr#".into(),
                    vec![Atom::Slot(1), Atom::Slot(r0), Atom::Slot(2)],
                )),
                UNUSED_SLOT,
                vec![SAlt::Con(
                    "Builtin.(,)".into(),
                    vec![3, r1],
                    SExpr::Case(
                        Box::new(SExpr::Prim(
                            "writeWideCharOffAddr#".into(),
                            vec![Atom::Slot(1), Atom::Slot(r0), Atom::Slot(r1), Atom::Slot(3)],
                        )),
                        UNUSED_SLOT,
                        vec![SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim("touch#".into(), vec![Atom::Slot(1), Atom::Slot(3)])),
                            UNUSED_SLOT,
                            vec![SAlt::Default(SExpr::Con("Builtin.()".into(), vec![]))],
                        ))],
                    ),
                )],
            ),
        );
        rw_closure.raw_args = vec![(2, r0)];
        // 4. Boxed indexCharOffAddr# should use zero-alloc hsc_charlike lookup.
        let mut idx_char = simple_closure(
            1,
            2,
            1,
            SExpr::Prim("indexCharOffAddr#".into(), vec![Atom::Slot(1), Atom::Slot(r0)]),
        );
        idx_char.raw_args = vec![(1, r0)];

        let prog = make_prog(vec![
            SGlobal { name: "Test.touch".into(), closure: simple_closure(2, 3, 0, touch_body), worker: None },
            SGlobal { name: "Test.plusAddr".into(), closure: plus_closure, worker: None },
            SGlobal { name: "Test.rwOffAddr".into(), closure: rw_closure, worker: None },
            SGlobal { name: "Test.idxCharAddr".into(), closure: idx_char, worker: None },
        ]);
        let asm = Gen::program(&prog);
        let table = asm.split_once("hsc_globals:\n").unwrap().1;
        let lbls: Vec<&str> = table
            .lines()
            .take(4)
            .map(|l| l.rsplit_once(',').unwrap().1.split_whitespace().next().unwrap())
            .collect();
        let code_end = asm.find("hsc_code_end:").unwrap_or(asm.len());
        let mut starts: Vec<usize> = lbls
            .iter()
            .map(|lbl| asm.find(&format!("\n{lbl}:\n")).expect("function label") + 1)
            .collect();
        starts.push(code_end);
        starts.sort_unstable();
        let fn_slice = |lbl: &str| {
            let start = asm.find(&format!("\n{lbl}:\n")).expect("function label") + 1;
            let end = starts.iter().copied().find(|&p| p > start).unwrap_or(code_end);
            &asm[start..end]
        };
        // Check Test.touch has no hsc_prim at all.
        let touch_asm = fn_slice(lbls[0]);
        assert!(!touch_asm.contains("hsc_prim"), "touch# must not call hsc_prim:\n{touch_asm}");
        // Check Test.plusAddr allocates a 3-word ADDR cell inline.
        let plus_asm = fn_slice(lbls[1]);
        let addr_hdr = header(ADDR, 2, 0);
        assert!(
            plus_asm.contains(&format!("movq ${addr_hdr}, (%r14)")),
            "plusAddr# should allocate inline ADDR cell:\n{plus_asm}"
        );
        // Check Test.rwOffAddr resolves ADDR branchlessly, loads byte, stores 32-bit char, and only
        // checks ADDR kind once (shared across read + write).
        let rw_asm = fn_slice(lbls[2]);
        assert!(rw_asm.contains("cmovneq "), "expected branchless ADDR base resolution:\n{rw_asm}");
        assert!(rw_asm.contains("movzbq "), "expected inline byte load for readWord8OffAddr#:\n{rw_asm}");
        assert!(rw_asm.contains("movl "), "expected inline 32-bit store for writeWideCharOffAddr#:\n{rw_asm}");
        let rw_hot = rw_asm.split("\n.Lslow").next().unwrap_or(rw_asm);
        assert_eq!(
            rw_hot.matches(&format!("cmpb ${ADDR},")).count(),
            1,
            "second OffAddr# op on same slot should reuse known ADDR kind:\n{rw_asm}"
        );
        // Check Test.idxCharAddr uses hsc_charlike for zero-alloc 1-byte Char boxing.
        let idx_asm = fn_slice(lbls[3]);
        assert!(
            idx_asm.contains("hsc_charlike"),
            "indexCharOffAddr# should use static hsc_charlike table:\n{idx_asm}"
        );
    }

    #[test]
    fn index_int32_offaddr_uses_static_intlike_table() {
        let r0 = RAW | 0;
        let mut idx_i32 = simple_closure(
            1,
            2,
            1,
            SExpr::Prim("indexInt32OffAddr#".into(), vec![Atom::Slot(1), Atom::Slot(r0)]),
        );
        idx_i32.raw_args = vec![(1, r0)];
        let prog = make_prog(vec![SGlobal {
            name: "Test.idxInt32Addr".into(),
            closure: idx_i32,
            worker: None,
        }]);
        let asm = Gen::program(&prog);
        let start = asm.find("\n.Lg").expect("generated function label");
        let end = asm[start..].find("hsc_code_end:").map(|i| start + i).unwrap_or(asm.len());
        let body = &asm[start..end];
        let fast = body.split("\n.Lslow").next().unwrap_or(body);
        assert!(fast.contains("movslq "), "expected 32-bit sign-extending load:\n{fast}");
        assert!(fast.contains("hsc_intlike"), "indexInt32OffAddr# should reuse static hsc_intlike table:\n{fast}");
        assert!(!fast.contains("hsc_prim"), "indexInt32OffAddr# fast path must not call hsc_prim:\n{fast}");
    }

    #[test]
    fn xmm_shadow_reuses_xmm_registers_across_double_chain_and_cmp() {
        let rx = RAW | RAW_DOUBLE | 0;
        let ry = RAW | RAW_DOUBLE | 1;
        let rd = RAW | RAW_DOUBLE | 2;
        let rsq = RAW | RAW_DOUBLE | 3;
        let rcmp = RAW | 4;
        let rroot = RAW | RAW_DOUBLE | 5;
        let rres = RAW | RAW_DOUBLE | 6;
        // d = x -## y; sq = d *## d; if sq <## 1.0 then 0.0 else d +## sqrtDouble# sq
        let body = SExpr::Case(
            Box::new(SExpr::Prim("-##".into(), vec![Atom::Slot(rx), Atom::Slot(ry)])),
            rd,
            vec![SAlt::Default(SExpr::Case(
                Box::new(SExpr::Prim("*##".into(), vec![Atom::Slot(rd), Atom::Slot(rd)])),
                rsq,
                vec![SAlt::Default(SExpr::Case(
                    Box::new(SExpr::Prim("<##".into(), vec![Atom::Slot(rsq), Atom::Lit(SLit::Double(1.0))])),
                    rcmp,
                    vec![SAlt::Default(SExpr::Case(
                        Box::new(SExpr::Atom(Atom::Slot(rcmp))),
                        UNUSED_SLOT,
                        vec![
                            SAlt::Lit(Lit::Int(1), SExpr::Atom(Atom::Lit(SLit::Double(0.0)))),
                            SAlt::Default(SExpr::Case(
                                Box::new(SExpr::Prim("sqrtDouble#".into(), vec![Atom::Slot(rsq)])),
                                rroot,
                                vec![SAlt::Default(SExpr::Case(
                                    Box::new(SExpr::Prim("+##".into(), vec![Atom::Slot(rd), Atom::Slot(rroot)])),
                                    rres,
                                    vec![SAlt::Default(SExpr::Atom(Atom::Slot(rres)))],
                                ))],
                            )),
                        ],
                    ))],
                ))],
            ))],
        );
        let mut c = simple_closure(0, 1, 7, body);
        c.raw_args = vec![(0, rx), (0, ry)];
        c.ret_raw = true;
        let prog = make_prog(vec![SGlobal { name: "Test.dchain".into(), closure: c, worker: None }]);
        let asm = Gen::program(&prog);
        let start = asm.find("\n.Lg").expect("generated function label");
        let end = asm[start..].find("hsc_code_end:").map(|i| start + i).unwrap_or(asm.len());
        let fn_asm = &asm[start..end];
        assert!(fn_asm.contains("movapd %xmm0, %xmm2"), "expected shadow spill to %xmm2:\n{fn_asm}");
        assert!(fn_asm.contains("ucomisd %xmm0, %xmm1"), "expected fused ucomisd using live %xmm0:\n{fn_asm}");
        assert!(
            fn_asm.contains("ja ") && fn_asm.contains("sqrtsd %xmm0, %xmm0"),
            "expected zero-reload sqrtsd after fused ucomisd:\n{fn_asm}"
        );
        let sqrtsd_pos = fn_asm.find("sqrtsd %xmm0, %xmm0").unwrap();
        let between_cmp_and_sqrt = &fn_asm[fn_asm.find("ucomisd ").unwrap()..sqrtsd_pos];
        assert!(
            !between_cmp_and_sqrt.contains(", %xmm0"),
            "sqrtsd should reuse %xmm0 without reloading from GP/stack:\n{between_cmp_and_sqrt}"
        );
    }

    #[test]
    fn wave3a_bitops_data_to_tag_and_compare_byte_arrays_compile_inline() {
        let r0 = RAW | 0;
        let r1 = RAW | 1;
        let mut pop8 = simple_closure(
            0,
            1,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim("popCnt8#".into(), vec![Atom::Slot(r0)])),
                r1,
                vec![SAlt::Default(SExpr::Atom(Atom::Slot(r1)))],
            ),
        );
        pop8.raw_args = vec![(0, r0)];
        pop8.ret_raw = true;

        let mut clz8 = simple_closure(
            0,
            1,
            2,
            SExpr::Case(
                Box::new(SExpr::Prim("clz8#".into(), vec![Atom::Slot(r0)])),
                r1,
                vec![SAlt::Default(SExpr::Atom(Atom::Slot(r1)))],
            ),
        );
        clz8.raw_args = vec![(0, r0)];
        clz8.ret_raw = true;

        let dtt = simple_closure(1, 2, 0, SExpr::Prim("dataToTag#".into(), vec![Atom::Slot(1)]));

        let cmp_ba = simple_closure(
            2,
            3,
            0,
            SExpr::Prim(
                "compareByteArrays#".into(),
                vec![
                    Atom::Slot(1),
                    Atom::Lit(SLit::Int(0)),
                    Atom::Slot(2),
                    Atom::Lit(SLit::Int(0)),
                    Atom::Lit(SLit::Int(8)),
                ],
            ),
        );

        let iabs = simple_closure(
            1,
            2,
            0,
            SExpr::Prim("integerAbs".into(), vec![Atom::Slot(1)]),
        );

        let prog = make_prog(vec![
            SGlobal { name: "Test.pop8".into(), closure: pop8, worker: None },
            SGlobal { name: "Test.clz8".into(), closure: clz8, worker: None },
            SGlobal { name: "Test.dtt".into(), closure: dtt, worker: None },
            SGlobal { name: "Test.cmpBa".into(), closure: cmp_ba, worker: None },
            SGlobal { name: "Test.iabs".into(), closure: iabs, worker: None },
        ]);
        let asm = Gen::program(&prog);
        assert!(asm.contains("popcntq "), "popCnt8# should emit popcntq:\n{asm}");
        assert!(asm.contains("bsrq "), "clz8# should emit bsrq:\n{asm}");
        assert!(asm.contains("call memcmp@PLT"), "compareByteArrays# should call glibc memcmp@PLT:\n{asm}");
        assert!(asm.contains("negq "), "integerAbs should inline negq fast path:\n{asm}");
        assert!(asm.contains("cmoveq "), "dataToTag# should emit branchless cmoveq:\n{asm}");
    }

    #[test]
    fn wave3a_fused_array_bytearray_and_ccall_inline() {
        let const_ba = simple_closure(
            1,
            4,
            0,
            SExpr::Case(
                Box::new(SExpr::Prim("newByteArray#".into(), vec![Atom::Lit(SLit::Int(16)), Atom::Slot(1)])),
                UNUSED_SLOT,
                vec![SAlt::Con(
                    "Builtin.(,)".into(),
                    vec![2, 3],
                    SExpr::Case(
                        Box::new(SExpr::Prim(
                            "copyMutableByteArray#".into(),
                            vec![
                                Atom::Slot(3),
                                Atom::Lit(SLit::Int(0)),
                                Atom::Slot(3),
                                Atom::Lit(SLit::Int(4)),
                                Atom::Lit(SLit::Int(8)),
                                Atom::Slot(2),
                            ],
                        )),
                        UNUSED_SLOT,
                        vec![SAlt::Default(SExpr::Atom(Atom::Slot(3)))],
                    ),
                )],
            ),
        );

        let small_arr = simple_closure(
            2,
            6,
            0,
            SExpr::Case(
                Box::new(SExpr::Prim(
                    "newSmallArray#".into(),
                    vec![Atom::Lit(SLit::Int(4)), Atom::Slot(1), Atom::Slot(2)],
                )),
                UNUSED_SLOT,
                vec![SAlt::Con(
                    "Builtin.(,)".into(),
                    vec![3, 4],
                    SExpr::Case(
                        Box::new(SExpr::Prim(
                            "writeSmallArray#".into(),
                            vec![Atom::Slot(4), Atom::Lit(SLit::Int(1)), Atom::Slot(1), Atom::Slot(3)],
                        )),
                        UNUSED_SLOT,
                        vec![SAlt::Default(SExpr::Case(
                            Box::new(SExpr::Prim(
                                "readSmallArray#".into(),
                                vec![Atom::Slot(4), Atom::Lit(SLit::Int(1)), Atom::Slot(3)],
                            )),
                            UNUSED_SLOT,
                            vec![SAlt::Con("Builtin.(,)".into(), vec![UNUSED_SLOT, 5], SExpr::Atom(Atom::Slot(5)))],
                        ))],
                    ),
                )],
            ),
        );

        let c_strlen = simple_closure(
            2,
            4,
            0,
            SExpr::Case(
                Box::new(SExpr::Prim(
                    "ccall:i>i:strlen".into(),
                    vec![Atom::Slot(1), Atom::Slot(2)],
                )),
                UNUSED_SLOT,
                vec![SAlt::Con("Builtin.(,)".into(), vec![UNUSED_SLOT, 3], SExpr::Atom(Atom::Slot(3)))],
            ),
        );

        let prog = make_prog(vec![
            SGlobal { name: "Test.constBa".into(), closure: const_ba, worker: None },
            SGlobal { name: "Test.smallArr".into(), closure: small_arr, worker: None },
            SGlobal { name: "Test.cStrlen".into(), closure: c_strlen, worker: None },
        ]);
        let asm = Gen::program(&prog);
        assert!(asm.contains("call memmove@PLT"), "copyMutableByteArray# should inline memmove@PLT:\n{asm}");
        assert!(asm.contains("call strlen@PLT"), "ccall:strlen should inline strlen@PLT:\n{asm}");
        assert!(asm.contains("testq %r14, %r14"), "ccall:strlen must guard against NULL pointer:\n{asm}");
        assert!(asm.contains("hsc_wb_slow"), "writeSmallArray# must emit write barrier:\n{asm}");
    }
}



