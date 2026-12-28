//! Lowering of Core to STG: every lambda and every delayed expression becomes a closure with its
//! own frame slots and the variables it captures; variables are slots of the current frame, captured
//! free variables, or globals. Arguments and constructor fields are atoms (variables or literals);
//! anything else is allocated as a thunk.

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::core::{Alt, Core, Lit, TopBind};

/// A value that can be passed without evaluating it.
#[derive(Clone, Debug, PartialEq)]
pub enum Atom {
    /// A slot of the current frame (slot 0 is the closure itself).
    Slot(u32),
    /// A variable captured by the current closure.
    Free(u32),
    /// A top-level binding.
    Global(u32),
    /// A literal, materialised as a static object (or a string for `Str`).
    Lit(SLit),
}

#[derive(Clone, Debug, PartialEq)]
pub enum SLit {
    Int(i64),
    Double(f64),
    Char(char),
    Integer(String),
    Str(String),
    Addr(String),
    Frac(String),
}

/// Maximum byte length of a string literal emitted as static `Builtin.:`/`Builtin.[]` cells in
/// `.data.rel.ro` rather than constructed dynamically via `hsc_mk_literal`.
pub const MAX_STATIC_STR_LEN: usize = 128;

/// A heap object bound in `SExpr::Let`: a closure (function/thunk), a constructor allocated
/// directly in weak head normal form, or a boxed cell materialized from a raw slot.
#[derive(Clone, Debug)]
pub enum SBind {
    Closure(SClosure),
    Con(String, Vec<Atom>),
    BoxRaw(u32),
}

impl SBind {
    pub fn atoms(&self) -> &[Atom] {
        match self {
            SBind::Closure(c) => &c.captures,
            SBind::Con(_, args) => args,
            SBind::BoxRaw(_) => &[],
        }
    }
}

/// An expression of the body of a closure.
#[derive(Clone, Debug)]
pub enum SExpr {
    /// Evaluate an atom to weak head normal form and return it.
    Atom(Atom),
    /// Apply a function to atoms (evaluated when the function is), at its ordinary entry.
    App(Atom, Vec<Atom>),
    /// An exact call of a global's worker (see `workers`): its raw parameters' atoms are raw slots
    /// or number literals.
    CallWorker(u32, Vec<Atom>),
    /// Allocate a constructor and return it.
    Con(String, Vec<Atom>),
    /// Return a `SumRet` variant unboxed: 0-based `tag` in `%r14` and up to `MAX_SUM_FIELDS`
    /// payload words in `(%rax, %rdx, %rcx)`.
    SumRet(u8, Vec<Atom>),
    /// A primitive operation on (lazy) atoms.
    Prim(String, Vec<Atom>),
    /// Allocate closures and constructors into slots, then continue.
    Let(Vec<(u32, SBind)>, Box<SExpr>),
    /// Evaluate the scrutinee, bind it to a slot, select an alternative.
    Case(Box<SExpr>, u32, Vec<SAlt>),
    /// Allocate a closure and return it (a lambda in a strict position).
    Closure(Box<SClosure>),
    Fail(String),
    /// A join point `id` with its parameter slots and code, in scope in the body: it runs in the
    /// frame of the enclosing closure, and is reached only by jumps in tail position.
    Join(u32, Vec<u32>, Box<SExpr>, Box<SExpr>),
    /// Stores the atoms in the join point's parameter slots and continues at its code.
    Jump(u32, Vec<Atom>),
}

#[derive(Clone, Debug)]
pub enum SAlt {
    /// A constructor with its field slots.
    Con(String, Vec<u32>, SExpr),
    /// A `SumRet` variant matched by 0-based tag in `%r14`, unpacking payload words from
    /// `(%rax, %rdx, %rcx)` into `slots`.
    SumTag(u8, Vec<u32>, SExpr),
    Lit(Lit, SExpr),
    Default(SExpr),
}

/// Maximum number of non-FP raw worker arguments passed directly in `CACHE_REGS`.
pub const MAX_REG_RAW_ARGS: usize = 6;
/// Maximum number of raw `Double#` worker arguments passed directly in `XMM_CACHE_REGS`.
pub const MAX_REG_FP_ARGS: usize = 8;

/// Maximum number of fields in an unboxed multi-value worker return (`%r14`, `%rax`, `%rdx`, `%rcx`).
pub const MAX_TUPLE_RET: usize = 4;

/// Maximum number of variants in an unboxed `SumRet` worker return (`%r14` tag `0..variants.len()`).
pub const MAX_SUM_VARIANTS: usize = 4;
/// Maximum number of payload fields per variant in an unboxed `SumRet` worker return (`%rax`, `%rdx`, `%rcx`).
pub const MAX_SUM_FIELDS: usize = 3;

/// Unboxed 2..=4-field constructor return convention for a worker: field `i` is returned in
/// `RET_TUPLE_REGS[i]` (`%r14`, `%rax`, `%rdx`, `%rcx`), raw if `raw[i] != 0`, else boxed pointer,
/// avoiding heap allocation of the product on every return.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TupleRet {
    pub con: String,
    pub raw: Vec<u8>,
}

/// One variant of an unboxed `SumRet` worker return: 0-based tag in `%r14`, and up to
/// `MAX_SUM_FIELDS` payload words in `(%rax, %rdx, %rcx)` (raw if `raw[i] != 0`, else boxed).
/// When `inner_con` is `Some((ic, iar))`, the outer 1-field constructor wraps an `iar`-field
/// product constructor `ic` whose fields are returned directly in `(%rax, %rdx, %rcx)` without
/// allocating either constructor.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SumVariant {
    pub con: String,
    pub arity: usize,
    pub inner_con: Option<(String, usize)>,
    pub raw: Vec<u8>,
}

impl SumVariant {
    pub fn eff_arity(&self) -> usize {
        match &self.inner_con {
            Some((_, iar)) => *iar,
            None => self.arity,
        }
    }
}

/// Unboxed 2..=4-variant sum return convention for a worker (variants sorted canonically by `con`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SumRet {
    pub variants: Vec<SumVariant>,
}

/// A top-level zero-arity CAF binding whose RHS is a static/shared constructor application
/// (optionally wrapping a 1-level static 2..=3-field product constructor).
#[derive(Clone, Debug)]
pub(crate) struct CafCon {
    pub(crate) con: String,
    pub(crate) args: Vec<Core>,
    pub(crate) inner_con: Option<(String, Vec<Core>)>,
}

/// A closure: a function of `arity` stack arguments, or a thunk (arity 0), with its captured atoms.
#[derive(Clone, Debug)]
pub struct SClosure {
    /// Stack arguments (boxed parameters, plus any raw parameters beyond `MAX_REG_RAW_ARGS`).
    pub arity: u32,
    /// The atoms, in the enclosing frame, that are captured, in capture order: boxed pointer
    /// captures first, followed by `raw_captures` trailing raw (non-pointer) captures.
    pub captures: Vec<Atom>,
    /// Number of trailing words in `captures` that hold raw (unboxed) values skipped by GC.
    pub raw_captures: u32,
    /// The number of frame slots: slot 0 is the closure, then the stack arguments, then the locals.
    pub nslots: u32,
    /// The raw (unboxed) slots, numbered `RAW | i` (see `RAW`), apart from those.
    pub nraw: u32,
    /// A worker's raw parameters: `(arg_slot, raw_slot)`. `arg_slot == 0` means the raw parameter
    /// arrives directly in a cache register (`CACHE_REGS[i]` or `XMM_CACHE_REGS[i]`) rather than
    /// on the stack.
    pub raw_args: Vec<(u32, u32)>,
    /// Captured raw variables loaded from the closure's free-variable tail on entry:
    /// `(free_idx, raw_slot)`, where `free_idx >= captures.len() - raw_captures`.
    pub raw_free: Vec<(u32, u32)>,
    /// The body returns its (numeric) result raw in R1, not a pointer (see `raw_returns`).
    pub ret_raw: bool,
    /// The body returns a 2..=4-field constructor unboxed in `(%r14, %rax, %rdx, %rcx)`
    /// (see `tuple_returns`): entry `i` is `true` iff field `i` is returned raw.
    pub ret_tuple: Option<Vec<bool>>,
    /// The body returns a 2..=4-variant sum unboxed with 0-based tag in `%r14` and up to 3
    /// payload words in `(%rax, %rdx, %rcx)` (see `sum_returns`): entry `tag` lists per-field
    /// raw flags for variant `tag`.
    pub ret_sum: Option<Vec<Vec<bool>>>,
    /// Whether the body (or nested closure captures) ever reads slot 0 (`Slot(0)` or `Free(_)`).
    pub uses_closure: bool,
    /// Whether this local `arity == 0` thunk is provably entered at most once (non-updatable `THUNK_ONCE`).
    /// Always `false` for functions (`arity > 0`), top-level CAFs, and recursive/escaping/shared thunks.
    pub single_entry: bool,
    /// Bitmask of stack parameter slots `k` (`1 <= k <= 63`) guaranteed to already be in WHNF on
    /// every call to this closure (for non-escaping top-level functions), allowing loop pre-header
    /// WHNF checks (`find_hoistable_loop_kinds`) to hoist safely even when the loop may exit early.
    pub whnf_params: u64,
    pub body: SExpr,
}

/// The bit that marks a slot number as a raw slot: it holds an unboxed `Int#`/`Word#`/`Char#`/`Double#`
/// (a number, not a pointer), which the collector does not read.
pub const RAW: u32 = 1 << 31;

/// Lowering-only sentinel bit marking a raw slot allocated for a captured raw variable before
/// `closure_with` assigns it a final non-overlapping index above `Body::nraw`.
const RAW_FREE_TMP: u32 = 1 << 28;

/// Primitives whose result can be held raw: computed inline from raw or boxed operands.
pub const RAW_RESULT_PRIMS: &[&str] = &[
    "+#", "-#", "*#", "andI#", "orI#", "xorI#", "negateInt#", "notI#", "quotInt#", "remInt#",
    "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#", "==#", "/=#", "<#", "<=#",
    ">#", ">=#", "plusWord#", "minusWord#", "timesWord#", "quotWord#", "remWord#",
    "mulIntMayOflo#", "and#", "or#", "xor#", "eqWord#",
    "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#", "uncheckedShiftL#",
    "uncheckedShiftRL#", "not#",
    "clz#", "clz64#", "clz8#", "clz16#", "clz32#",
    "ctz#", "ctz64#", "ctz8#", "ctz16#", "ctz32#",
    "popCnt#", "popCnt64#", "popCnt8#", "popCnt16#", "popCnt32#",
    "byteSwap#", "byteSwap64#", "byteSwap16#", "byteSwap32#",
    "int2Word#", "word2Int#",
    "intToInt8#", "word8ToInt8#", "int8ToInt8#", "narrow8Int#",
    "intToInt16#", "word16ToInt16#", "int16ToInt16#", "narrow16Int#",
    "intToInt32#", "word32ToInt32#", "int32ToInt32#", "narrow32Int#",
    "wordToWord8#", "int8ToWord8#", "word8ToWord8#", "narrow8Word#",
    "wordToWord16#", "int16ToWord16#", "word16ToWord16#", "narrow16Word#",
    "wordToWord32#", "int32ToWord32#", "word32ToWord32#", "narrow32Word#",
    "wordToWord64#", "word64ToWord#", "int64ToWord64#", "word64ToInt64#", "intToInt64#",
    "int64ToInt#", "word8ToWord#", "word16ToWord#", "word32ToWord#", "int8ToInt#",
    "int16ToInt#", "int32ToInt#", "word8ToInt#", "word16ToInt#", "word32ToInt#",
    "word64ToInt#", "int64ToWord#", "word64ToWord64#", "int64ToInt64#",
    "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#",
    "ord#", "chr#",
    "+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##",
    "sqrtDouble#", "negateDouble#", "fabsDouble#", "int2Double#", "word2Double#", "double2Int#",
    "plusFloat#", "+#f", "minusFloat#", "-#f", "timesFloat#", "*#f", "divideFloat#", "/#f",
    "eqFloat#", "==#f", "neFloat#", "/=#f", "ltFloat#", "<#f", "leFloat#", "<=#f", "gtFloat#", ">#f",
    "geFloat#", ">=#f", "sqrtFloat#", "negateFloat#", "fabsFloat#",
    "int2Float#", "word2Float#", "float2Int#", "float2Double#", "double2Float#",
    "castDoubleToWord64#", "castWord64ToDouble#", "castFloatToWord32#", "castWord32ToFloat#",
    "reallyUnsafePtrEquality#", "reallyUnsafePtrEquality", "unsafePtrEquality#",
];

/// Pointer-equality primitives: take boxed pointers (without forcing them) and return raw `Int#` 0/1.
pub fn is_ptr_eq_prim(p: &str) -> bool {
    matches!(p, "reallyUnsafePtrEquality#" | "reallyUnsafePtrEquality" | "unsafePtrEquality#")
}

/// Primitives taking boxed pointer/array/addr/Integer operands (plus optional raw indices) that
/// return an inline `Int#`/`Word#` result supporting `raw_dest` in codegen. Kept separate from
/// `RAW_RESULT_PRIMS` so their pointer arguments are never treated as raw and they are never
/// speculated as total.
fn is_extra_raw_int_prim(p: &str) -> bool {
    matches!(
        p,
        "eqAddr#" | "neAddr#" | "ltAddr#" | "leAddr#" | "gtAddr#" | "geAddr#"
            | "minusAddr#" | "addr2Int#"
            | "sizeofByteArray#" | "sizeofMutableByteArray#"
            | "sizeofArray#" | "sizeofMutableArray#"
            | "sizeofSmallArray#" | "sizeofSmallMutableArray#"
            | "compareByteArrays#" | "dataToTag#"
            | "integerToInt" | "integerPopCount" | "integerLog2"
    )
}

/// `libm` transcendental `Double#`/`Float#` primitives compiled as direct leaf `@PLT` calls.
pub fn is_libm_prim(p: &str) -> bool {
    matches!(
        p,
        "**##" | "powerFloat#"
            | "expDouble#" | "expFloat#" | "expm1Double#" | "expm1Float#"
            | "logDouble#" | "logFloat#" | "log1pDouble#" | "log1pFloat#"
            | "sinDouble#" | "sinFloat#" | "cosDouble#" | "cosFloat#"
            | "tanDouble#" | "tanFloat#" | "asinDouble#" | "asinFloat#"
            | "acosDouble#" | "acosFloat#" | "atanDouble#" | "atanFloat#"
            | "sinhDouble#" | "sinhFloat#" | "coshDouble#" | "coshFloat#"
            | "tanhDouble#" | "tanhFloat#" | "asinhDouble#" | "asinhFloat#"
            | "acoshDouble#" | "acoshFloat#" | "atanhDouble#" | "atanhFloat#"
    )
}

/// Primitives supporting `raw_dest` with a `Double#` (`NUM_DOUBLE`) result outside `RAW_RESULT_PRIMS`
/// (never speculated as pure/total by `raw_op`).
fn is_extra_raw_double_prim(p: &str) -> bool {
    is_libm_prim(p) || matches!(p, "integerToDouble" | "integerEncodeDouble")
}

/// Whether `p` is a raw-result primitive (either directly in `RAW_RESULT_PRIMS` or a sized
/// `Int8..64#`/`Word8..64#` alias of one via `sized_alias`).
pub fn is_raw_result_prim(p: &str) -> bool {
    if RAW_RESULT_PRIMS.contains(&p) {
        return true;
    }
    if let Some((base, _)) = crate::interp::prims_ghc::sized_alias(p) {
        return RAW_RESULT_PRIMS.contains(&base);
    }
    false
}

/// Primitives that can take raw operands in every argument (those, and `tagToEnum#`).
fn raw_operand_prim(p: &str) -> bool {
    p == "tagToEnum#" || is_libm_prim(p) || (is_raw_result_prim(p) && !is_ptr_eq_prim(p))
}

/// Numeric result kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`) for an inline byte-array or
/// `OffAddr#` element suffix.
fn bytes_elem_num_kind(rest: &str) -> Option<u8> {
    let elem = if let Some(e) = rest.strip_prefix("Word8ArrayAs").and_then(|r| r.strip_suffix('#')) {
        e
    } else if let Some(e) = rest.strip_prefix("Word8OffAddrAs").and_then(|r| r.strip_suffix('#')) {
        e
    } else if let Some(e) = rest.strip_suffix("OffAddr#") {
        e
    } else if let Some(e) = rest.strip_suffix("Array#") {
        e
    } else {
        return None;
    };
    Some(match elem {
        "Int" | "Int64" | "Int8" | "Int16" | "Int32"
        | "Word" | "Word64" | "Word8" | "Word16" | "Word32" => NUM_INT,
        "Char" | "WideChar" => NUM_CHAR,
        "Double" | "Float" => NUM_DOUBLE,
        _ => return None,
    })
}

fn bytes_index_kind(p: &str) -> Option<u8> {
    p.strip_prefix("index").and_then(bytes_elem_num_kind)
}

fn bytes_read_kind(p: &str) -> Option<u8> {
    p.strip_prefix("read").and_then(bytes_elem_num_kind)
}

fn is_bytes_index_prim(p: &str) -> bool {
    bytes_index_kind(p).is_some()
}

fn is_bytes_write_prim(p: &str) -> bool {
    p.strip_prefix("write").and_then(bytes_elem_num_kind).is_some()
}

/// Numeric result kind (`NUM_DOUBLE` / `NUM_INT`) for unsafe `ccall:`/`capi:` primitives lowered
/// through the generic direct-call fast path in native codegen.
fn ccall_inline_raw_ret_kind(p: &str) -> Option<u8> {
    crate::ccall::inline_direct_sym(p)?;
    let (_, ret, _) = crate::ccall::parse(p)?;
    match ret {
        'd' | 'f' => Some(NUM_DOUBLE),
        'b' | 'B' | 'h' | 'H' | 'w' | 'W' | 'i' => Some(NUM_INT),
        _ => None,
    }
}

/// Numeric value-field kind for state-passing pair primitives (`(# State#, v #)`), covering both
/// `read*Array#`/`read*OffAddr#` and generic inline `ccall:`/`capi:` calls.
fn pair_prim_val_kind(p: &str, nargs: usize) -> Option<u8> {
    if nargs == 3 {
        if let Some(k) = bytes_read_kind(p) {
            return Some(k);
        }
    }
    ccall_inline_raw_ret_kind(p).filter(|_| {
        crate::ccall::parse(p)
            .is_some_and(|(sig, _, _)| nargs == sig.len() || nargs == sig.len() + 1)
    })
}

/// Returns the argument signature `sig` when `p` is an unsafe direct `ccall:`/`capi:` primitive
/// whose C arguments align 1-to-1 with `args[..sig.len()]` (rejecting safe/interruptible calls,
/// `"dynamic"`/`"wrapper"` imports, address-of `&sym` imports, and `capi value` imports).
fn ccall_direct_arg_sig(p: &str) -> Option<&str> {
    if crate::ccall::is_safe(p) {
        return None;
    }
    if crate::ccall::parse_capi(p).is_some_and(|ca| ca.value) {
        return None;
    }
    let (sig, _, sym) = crate::ccall::parse(p)?;
    if sym == "dynamic" || sym == "wrapper" || sym.starts_with("wrapper:") || sym.starts_with('&') {
        return None;
    }
    Some(sig)
}

/// Whether `ccall:`/`capi:` argument `idx` is a numeric C parameter that accepts a raw slot.
fn ccall_arg_accepts_raw(p: &str, idx: usize) -> bool {
    let Some(sig) = ccall_direct_arg_sig(p) else {
        return false;
    };
    sig.as_bytes()
        .get(idx)
        .is_some_and(|b| matches!(b, b'd' | b'f' | b'i' | b'w' | b'W' | b'h' | b'H' | b'b' | b'B'))
}

fn ccall_accepts_any_raw(p: &str) -> bool {
    let Some(sig) = ccall_direct_arg_sig(p) else {
        return false;
    };
    sig.bytes()
        .any(|b| matches!(b, b'd' | b'f' | b'i' | b'w' | b'W' | b'h' | b'H' | b'b' | b'B'))
}

/// Whether an unsafe `ccall:`/`capi:` primitive returns a guaranteed-WHNF value in field 1 of
/// `Builtin.(,)` (used by WHNF parameter analysis).
fn whnf_pair_prim_result(p: &str, nargs: usize) -> bool {
    if pair_prim_val_kind(p, nargs).is_some() {
        return true;
    }
    matches!(
        p,
        "newByteArray#"
            | "newPinnedByteArray#"
            | "newAlignedPinnedByteArray#"
            | "newArray#"
            | "newSmallArray#"
            | "newMutVar#"
            | "unsafeFreezeByteArray#"
            | "unsafeFreezeArray#"
            | "unsafeFreezeSmallArray#"
            | "unsafeThawArray#"
            | "unsafeThawSmallArray#"
            | "getSizeofMutableByteArray#"
            | "sameMutableByteArray#"
            | "sameMutableArray#"
            | "sameMutVar#"
    )
}

/// Guaranteed numeric kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`, or `0`) of operand `idx` of a
/// primitive `p` after `Core::Prim(p, args)` has been evaluated as a `Case` scrutinee.
fn prim_operand_num_kind(p: &str, idx: usize) -> u8 {
    let base = crate::interp::prims_ghc::sized_alias(p).map_or(p, |(b, _)| b);
    if matches!(
        base,
        "+#" | "-#" | "*#" | "andI#" | "orI#" | "xorI#" | "negateInt#" | "notI#"
            | "quotInt#" | "remInt#"
            | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#"
            | "==#" | "/=#" | "<#" | "<=#" | ">#" | ">=#"
            | "plusWord#" | "minusWord#" | "timesWord#" | "quotWord#" | "remWord#"
            | "mulIntMayOflo#" | "and#" | "or#" | "xor#" | "not#"
            | "eqWord#" | "neWord#" | "ltWord#" | "leWord#" | "gtWord#" | "geWord#"
            | "uncheckedShiftL#" | "uncheckedShiftRL#"
            | "clz#" | "clz64#" | "clz8#" | "clz16#" | "clz32#"
            | "ctz#" | "ctz64#" | "ctz8#" | "ctz16#" | "ctz32#"
            | "popCnt#" | "popCnt64#" | "popCnt8#" | "popCnt16#" | "popCnt32#"
            | "byteSwap#" | "byteSwap64#" | "byteSwap16#" | "byteSwap32#"
            | "int2Word#" | "word2Int#" | "int2Double#" | "word2Double#"
            | "int2Float#" | "word2Float#" | "chr#" | "intToInteger" | "int2Addr#"
            | "tagToEnum#"
            | "intToInt8#" | "word8ToInt8#" | "int8ToInt8#" | "narrow8Int#"
            | "intToInt16#" | "word16ToInt16#" | "int16ToInt16#" | "narrow16Int#"
            | "intToInt32#" | "word32ToInt32#" | "int32ToInt32#" | "narrow32Int#"
            | "wordToWord8#" | "int8ToWord8#" | "word8ToWord8#" | "narrow8Word#"
            | "wordToWord16#" | "int16ToWord16#" | "word16ToWord16#" | "narrow16Word#"
            | "wordToWord32#" | "int32ToWord32#" | "word32ToWord32#" | "narrow32Word#"
            | "wordToWord64#" | "word64ToWord#" | "int64ToWord64#" | "word64ToInt64#"
            | "intToInt64#" | "int64ToInt#" | "word8ToWord#" | "word16ToWord#"
            | "word32ToWord#" | "int8ToInt#" | "int16ToInt#" | "int32ToInt#"
            | "word8ToInt#" | "word16ToInt#" | "word32ToInt#" | "word64ToInt#"
            | "int64ToWord#" | "word64ToWord64#" | "int64ToInt64#"
            | "castWord64ToDouble#" | "castWord32ToFloat#"
    ) {
        return NUM_INT;
    }
    if matches!(base, "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#" | "ord#") {
        return NUM_CHAR;
    }
    if matches!(
        base,
        "+##" | "-##" | "*##" | "/##" | "**##"
            | "==##" | "/=##" | "<##" | "<=##" | ">##" | ">=##"
            | "sqrtDouble#" | "negateDouble#" | "fabsDouble#" | "double2Int#" | "double2Float#"
            | "expDouble#" | "expm1Double#" | "logDouble#" | "log1pDouble#"
            | "sinDouble#" | "cosDouble#" | "tanDouble#"
            | "asinDouble#" | "acosDouble#" | "atanDouble#"
            | "sinhDouble#" | "coshDouble#" | "tanhDouble#"
            | "asinhDouble#" | "acoshDouble#" | "atanhDouble#"
            | "plusFloat#" | "+#f" | "minusFloat#" | "-#f" | "timesFloat#" | "*#f"
            | "divideFloat#" | "/#f"
            | "eqFloat#" | "==#f" | "neFloat#" | "/=#f" | "ltFloat#" | "<#f"
            | "leFloat#" | "<=#f" | "gtFloat#" | ">#f" | "geFloat#" | ">=#f"
            | "sqrtFloat#" | "negateFloat#" | "fabsFloat#" | "float2Int#" | "float2Double#"
            | "castDoubleToWord64#" | "castFloatToWord32#"
    ) {
        return NUM_DOUBLE;
    }
    if idx == 1
        && (is_bytes_index_prim(p)
            || bytes_read_kind(p).is_some()
            || is_bytes_write_prim(p)
            || matches!(
                p,
                "indexArray#"
                    | "indexSmallArray#"
                    | "readArray#"
                    | "readSmallArray#"
                    | "writeArray#"
                    | "writeSmallArray#"
                    | "plusAddr#"
            ))
    {
        return NUM_INT;
    }
    if idx == 2 {
        if let Some(k) = p.strip_prefix("write").and_then(bytes_elem_num_kind) {
            return k;
        }
    }
    0
}

/// Whether argument `idx` of primitive `p` can be passed in a raw slot.
fn prim_arg_accepts_raw(p: &str, idx: usize) -> bool {
    raw_operand_prim(p)
        || (p == "plusAddr#" && idx == 1)
        || (matches!(
            p,
            "int2Addr#"
                | "newByteArray#"
                | "newArray#"
                | "newSmallArray#"
                | "intToInteger"
                | "decodeDouble_Int64#"
                | "integerDecodeDouble"
        ) && idx == 0)
        || (matches!(
            p,
            "indexArray#" | "indexSmallArray#" | "readArray#" | "readSmallArray#"
                | "writeArray#" | "writeSmallArray#"
                | "integerShiftL" | "integerShiftR" | "integerTestBit" | "integerEncodeDouble"
        ) && idx == 1)
        || (matches!(
            p,
            "copyByteArray#" | "copyMutableByteArray#" | "copyMutableByteArrayNonOverlapping#"
                | "compareByteArrays#"
        ) && matches!(idx, 1 | 3 | 4))
        || (matches!(p, "copyByteArrayToAddr#" | "copyMutableByteArrayToAddr#") && matches!(idx, 1 | 3))
        || (p == "copyAddrToByteArray#" && matches!(idx, 2 | 3))
        || (p == "setByteArray#" && matches!(idx, 1 | 2 | 3))
        || ((is_bytes_index_prim(p) || bytes_read_kind(p).is_some()) && idx == 1)
        || (is_bytes_write_prim(p) && (idx == 1 || idx == 2))
        || ccall_arg_accepts_raw(p, idx)
}

fn prim_accepts_any_raw(p: &str) -> bool {
    raw_operand_prim(p)
        || matches!(
            p,
            "plusAddr#" | "int2Addr#" | "newByteArray#" | "newArray#" | "newSmallArray#"
                | "intToInteger" | "decodeDouble_Int64#" | "integerDecodeDouble"
                | "integerShiftL" | "integerShiftR" | "integerTestBit" | "integerEncodeDouble"
                | "indexArray#" | "indexSmallArray#" | "readArray#" | "readSmallArray#"
                | "writeArray#" | "writeSmallArray#"
                | "copyByteArray#" | "copyMutableByteArray#" | "copyMutableByteArrayNonOverlapping#"
                | "compareByteArrays#"
                | "copyByteArrayToAddr#" | "copyMutableByteArrayToAddr#"
                | "copyAddrToByteArray#" | "setByteArray#"
        )
        || is_bytes_index_prim(p)
        || bytes_read_kind(p).is_some()
        || is_bytes_write_prim(p)
        || ccall_accepts_any_raw(p)
}

/// A raw slot holding a `Char#` (its boxed form is a CHAR cell).
pub const RAW_CHAR: u32 = 1 << 30;
/// A raw slot holding a `Double#` (64-bit IEEE-754 bit pattern; its boxed form is a DOUBLE cell).
pub const RAW_DOUBLE: u32 = 1 << 29;
/// Kind-tag bits on a raw slot (`RAW_CHAR | RAW_DOUBLE`).
pub const RAW_KIND_MASK: u32 = RAW_CHAR | RAW_DOUBLE;
/// All tag bits on a raw slot (`RAW | RAW_CHAR | RAW_DOUBLE`).
pub const RAW_MASK: u32 = RAW | RAW_CHAR | RAW_DOUBLE;

/// Sentinel slot index for an unused (dead) `Case` binder or `SAlt::Con` field.
/// High bits (`RAW`, `RAW_CHAR`, `RAW_DOUBLE`) are clear so `slot & RAW == 0` stays true.
pub const UNUSED_SLOT: u32 = 0x1fff_ffff;

/// Whether a Core application of `g` to `nargs` arguments is a known diverging error call.
fn is_diverging_call(g: &str, nargs: usize) -> bool {
    let Some((mod_name, base)) = g.rsplit_once('.') else { return false };
    if matches!(mod_name, "GHC.Internal.Ix" | "GHC.Ix") && base == "indexError" {
        return nargs >= 4;
    }
    if mod_name == "GHC.Prim" && base == "raise#" {
        return nargs >= 1;
    }
    let std_err_mod = matches!(
        mod_name,
        "GHC.Internal.Control.Exception.Base"
            | "Control.Exception.Base"
            | "GHC.Control.Exception.Base"
            | "GHC.Internal.Err"
            | "GHC.Err"
            | "Prelude"
    );
    if !std_err_mod {
        return false;
    }
    match base {
        "patError"
        | "irrefutPatError"
        | "recSelError"
        | "recConError"
        | "recUpdError"
        | "nonExhaustiveGuardsError"
        | "noMethodBindingError"
        | "absentError"
        | "typeError"
        | "errorWithoutStackTrace" => nargs >= 1,
        "error" => nargs >= 2,
        "undefined" => nargs >= 1,
        _ => false,
    }
}

/// The functions with a worker taking some parameters raw: by name, which parameters.
pub type Workers = HashMap<String, Vec<bool>>;

/// What the types say of each global function's parameters (in Core order, dictionaries
/// first): 0 not known to be a number, `NUM_INT` an `Int`/`Int#`/`Word`/`Word#`, `NUM_CHAR` a
/// `Char`/`Char#`, `NUM_DOUBLE` a `Double`/`Double#`. Core is untyped, so only these may be passed raw.
#[derive(Clone, Default, Debug)]
pub struct NumericParams {
    /// Each function's parameters' kinds.
    pub params: HashMap<String, Vec<u8>>,
    /// Functions whose result is a number when applied to all their parameters: their number of
    /// parameters (dictionaries included), and the result's kind.
    pub results: HashMap<String, (usize, u8)>,
    /// Bindings whose entire Haskell type scheme is monomorphic (no type variables or predicates),
    /// ensuring all return paths of a non-existential constructor have identical field types.
    pub monomorphic_ret: crate::fx::FxHashSet<String>,
    /// Constructor strict-field flags (`extract_strict_cons`), populated before `reachable` drops
    /// constructor wrappers.
    pub strict_cons: HashMap<String, Vec<bool>>,
    /// Per-constructor dynamic pointer tag `(tag_1based_capped_7, total_cons_in_tycon)` built from
    /// `tc::env::Env.tycons`.
    pub con_tags: HashMap<String, (u8, u32)>,
    /// Per-TyCon constructor lists (deterministic order) so `gen_glue` assigns contiguous `con_id`s
    /// to every ADT for dense O(1) static jump tables.
    pub con_groups: Vec<Vec<String>>,
}
pub const NUM_INT: u8 = 1;
pub const NUM_CHAR: u8 = 2;
pub const NUM_DOUBLE: u8 = 3;

/// Default `(tag, total_cons)` for well-known RTS constructors when `con_tags` is absent (e.g.
/// synthetic Core-only unit tests). Returns `(1, u32::MAX)` for unknown constructors so dispatch
/// falls back to full `con_id` checks.
#[inline]
pub fn default_con_tag(name: &str) -> (u8, u32) {
    match name {
        "Builtin.()" | "Builtin.(,)" | "Builtin.(,,)" | "GHC.Internal.Exception.ErrorCall"
        | "GHC.Internal.Real.:%" => (1, 1),
        "Builtin.[]" | "GHC.Types.False" | "GHC.Internal.Maybe.Nothing"
        | "Data.Maybe.Nothing" => (1, 2),
        "Builtin.:" | "GHC.Types.True" | "GHC.Internal.Maybe.Just"
        | "Data.Maybe.Just" => (2, 2),
        "GHC.Num.Integer.IS" | "GHC.Types.LT" => (1, 3),
        "GHC.Num.Integer.IP" | "GHC.Types.EQ" => (2, 3),
        "GHC.Num.Integer.IN" | "GHC.Types.GT" => (3, 3),
        _ => (1, u32::MAX),
    }
}

/// Physical heap layout for a data constructor whose strict primitive fields (`Int`/`Word`/`Char`/`Double`)
/// are stored unboxed as trailing raw words after its boxed pointer fields.
#[derive(Clone, Debug)]
pub(crate) struct UnboxedCon {
    pub(crate) arity: usize,
    /// Per original Core field index: `0` if boxed pointer, else `NUM_INT`/`NUM_CHAR`/`NUM_DOUBLE`.
    pub(crate) field_kinds: Vec<u8>,
    /// Physical word index -> original Core field index (boxed fields first, then raw fields).
    pub(crate) phys_to_core: Vec<usize>,
    /// Number of trailing raw words (`> 0`).
    pub(crate) raw_count: u32,
}

pub(crate) type UnboxedCons = HashMap<String, UnboxedCon>;

fn compute_unboxed_cons(binds: &[TopBind], numeric: &NumericParams) -> UnboxedCons {
    if std::env::var_os("HSC_NO_UNBOX_CON").is_some() {
        return HashMap::default();
    }
    let mut out: UnboxedCons = HashMap::default();
    for (name, strict_flags) in &numeric.strict_cons {
        if crate::native::RTS_CONS.contains(&name.as_str())
            || name.starts_with("Builtin.")
            || name.starts_with("GHC.Types.")
            || name.starts_with("GHC.Num.")
        {
            continue;
        }
        let Some(num_params) = numeric.params.get(name) else { continue };
        let arity = strict_flags.len();
        if arity == 0 || arity > 64 || num_params.len() != arity {
            continue;
        }
        let field_kinds: Vec<u8> = strict_flags
            .iter()
            .zip(num_params)
            .map(|(&strict, &k)| if strict { k } else { 0 })
            .collect();
        let raw_count = field_kinds.iter().filter(|&&k| k != 0).count() as u32;
        if raw_count == 0 || raw_count > 64 {
            continue;
        }
        let mut phys_to_core = Vec::with_capacity(arity);
        for (i, &k) in field_kinds.iter().enumerate() {
            if k == 0 {
                phys_to_core.push(i);
            }
        }
        for (i, &k) in field_kinds.iter().enumerate() {
            if k != 0 {
                phys_to_core.push(i);
            }
        }
        out.insert(name.clone(), UnboxedCon { arity, field_kinds, phys_to_core, raw_count });
    }
    // Infer additional unboxed numeric fields for non-escaping constructors whose fields are
    // provably WHNF (or total O(1) numeric primops on WHNF operands) at every construction site.
    infer_whnf_unboxed_cons(binds, numeric, &mut out);
    if out.is_empty() {
        return out;
    }
    // Verify every reachable construction and pattern match agrees on arity.
    fn check_arity<'a>(e: &'a Core, out: &UnboxedCons, bad: &mut HashSet<&'a str>) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                check_arity(f, out, bad);
                check_arity(a, out, bad);
            }
            Core::Lam(_, b) => check_arity(b, out, bad),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    check_arity(r, out, bad);
                }
                check_arity(body, out, bad);
            }
            Core::Case(s, _, alts) => {
                check_arity(s, out, bad);
                for a in alts {
                    match a {
                        Alt::Con(c, vars, b) => {
                            if out.get(c).is_some_and(|l| l.arity != vars.len()) {
                                bad.insert(c.as_str());
                            }
                            check_arity(b, out, bad);
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => check_arity(b, out, bad),
                    }
                }
            }
            Core::Con(c, args) => {
                if out.get(c).is_some_and(|l| l.arity != args.len()) {
                    bad.insert(c.as_str());
                }
                for a in args {
                    check_arity(a, out, bad);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    check_arity(a, out, bad);
                }
            }
        }
    }
    let bad_sets = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut bad: HashSet<&str> = HashSet::default();
        for b in chunk {
            check_arity(&b.body, &out, &mut bad);
        }
        bad
    });
    for bad in bad_sets {
        for c in bad {
            out.remove(c);
        }
    }
    out
}

fn is_total_raw_prim(p: &str) -> bool {
    matches!(
        p,
        "+#" | "-#" | "*#" | "andI#" | "orI#" | "xorI#" | "negateInt#" | "notI#"
            | "==#" | "/=#" | "<#" | "<=#" | ">#" | ">=#"
            | "plusWord#" | "minusWord#" | "timesWord#" | "and#" | "or#" | "xor#" | "not#"
            | "eqWord#" | "neWord#" | "ltWord#" | "leWord#" | "gtWord#" | "geWord#"
            | "clz#" | "clz64#" | "clz8#" | "clz16#" | "clz32#"
            | "ctz#" | "ctz64#" | "ctz8#" | "ctz16#" | "ctz32#"
            | "popCnt#" | "popCnt64#" | "popCnt8#" | "popCnt16#" | "popCnt32#"
            | "byteSwap#" | "byteSwap64#" | "byteSwap16#" | "byteSwap32#"
            | "int2Word#" | "word2Int#"
            | "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#" | "ord#"
            | "+##" | "-##" | "*##" | "/##" | "==##" | "/=##" | "<##" | "<=##" | ">##" | ">=##"
            | "sqrtDouble#" | "negateDouble#" | "fabsDouble#" | "int2Double#" | "word2Double#" | "double2Int#"
            | "plusFloat#" | "+#f" | "minusFloat#" | "-#f" | "timesFloat#" | "*#f" | "divideFloat#" | "/#f"
            | "eqFloat#" | "==#f" | "neFloat#" | "/=#f" | "ltFloat#" | "<#f" | "leFloat#" | "<=#f"
            | "gtFloat#" | ">#f" | "geFloat#" | ">=#f" | "sqrtFloat#" | "negateFloat#" | "fabsFloat#"
            | "int2Float#" | "word2Float#" | "float2Int#" | "float2Double#" | "double2Float#"
            | "castDoubleToWord64#" | "castWord64ToDouble#" | "castFloatToWord32#" | "castWord32ToFloat#"
    )
}

fn is_whnf_or_total_prim_ref(e: &Core, whnf: &crate::fx::FxHashSet<&str>) -> bool {
    match e {
        Core::Lit(_) | Core::Con(_, _) => true,
        Core::Var(v) => whnf.contains(v.as_str()),
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            is_whnf_or_total_prim_ref(&args[0], whnf)
        }
        Core::Prim(p, args) if is_total_raw_prim(p) => {
            args.iter().all(|a| is_whnf_or_total_prim_ref(a, whnf))
        }
        _ => false,
    }
}

fn build_unboxed_con(field_kinds: Vec<u8>) -> Option<UnboxedCon> {
    let arity = field_kinds.len();
    let raw_count = field_kinds.iter().filter(|&&k| k != 0).count() as u32;
    if arity == 0 || arity > 64 || raw_count == 0 || raw_count > 64 {
        return None;
    }
    let mut phys_to_core = Vec::with_capacity(arity);
    for (i, &k) in field_kinds.iter().enumerate() {
        if k == 0 {
            phys_to_core.push(i);
        }
    }
    for (i, &k) in field_kinds.iter().enumerate() {
        if k != 0 {
            phys_to_core.push(i);
        }
    }
    Some(UnboxedCon { arity, field_kinds, phys_to_core, raw_count })
}

fn infer_whnf_unboxed_cons(binds: &[TopBind], numeric: &NumericParams, out: &mut UnboxedCons) {
    let mut arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bodies: HashMap<&str, (Vec<&str>, &Core)> = crate::fx::map_with_capacity(binds.len());
    for b in binds {
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        arities.insert(b.name.as_str(), params.len());
        bodies.insert(b.name.as_str(), (params, cur));
    }

    let mut escaped: HashSet<&str> = HashSet::default();
    let mut has_non_self_caller: HashSet<&str> = HashSet::default();
    let mut con_seen: HashSet<&str> = HashSet::default();
    let mut con_bad_arity: HashSet<&str> = HashSet::default();

    #[allow(clippy::too_many_arguments)]
    fn scan<'a>(
        e: &'a Core,
        owner: &str,
        arities: &HashMap<&'a str, usize>,
        numeric: &NumericParams,
        shadowed: &mut HashMap<&'a str, usize>,
        escaped: &mut HashSet<&'a str>,
        has_non_self_caller: &mut HashSet<&'a str>,
        con_seen: &mut HashSet<&'a str>,
        con_bad_arity: &mut HashSet<&'a str>,
    ) {
        match e {
            Core::Lit(_) | Core::Fail(_) => {}
            Core::Var(v) => {
                if !shadowed.contains_key(v.as_str()) {
                    if arities.contains_key(v.as_str()) || numeric.params.contains_key(v.as_str()) {
                        escaped.insert(v.as_str());
                    }
                }
            }
            Core::App(_, _) => {
                let mut cur = e;
                let mut args = Vec::new();
                while let Core::App(f, a) = cur {
                    args.push(a.as_ref());
                    cur = f.as_ref();
                }
                args.reverse();
                if let Core::Var(g) = cur {
                    if !shadowed.contains_key(g.as_str()) {
                        if let Some(&arity) = arities.get(g.as_str()) {
                            if arity > 0 && args.len() == arity {
                                if g.as_str() != owner {
                                    has_non_self_caller.insert(g.as_str());
                                }
                                for a in args {
                                    scan(
                                        a,
                                        owner,
                                        arities,
                                        numeric,
                                        shadowed,
                                        escaped,
                                        has_non_self_caller,
                                        con_seen,
                                        con_bad_arity,
                                    );
                                }
                                return;
                            }
                        }
                    }
                }
                scan(
                    cur,
                    owner,
                    arities,
                    numeric,
                    shadowed,
                    escaped,
                    has_non_self_caller,
                    con_seen,
                    con_bad_arity,
                );
                for a in args {
                    scan(
                        a,
                        owner,
                        arities,
                        numeric,
                        shadowed,
                        escaped,
                        has_non_self_caller,
                        con_seen,
                        con_bad_arity,
                    );
                }
            }
            Core::Lam(p, body) => {
                *shadowed.entry(p.as_str()).or_insert(0) += 1;
                scan(body, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                if let Some(c) = shadowed.get_mut(p.as_str()) {
                    *c -= 1;
                    if *c == 0 {
                        shadowed.remove(p.as_str());
                    }
                }
            }
            Core::Let(lbs, body) => {
                for (n, _) in lbs {
                    *shadowed.entry(n.as_str()).or_insert(0) += 1;
                }
                for (_, r) in lbs {
                    scan(r, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                }
                scan(body, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                for (n, _) in lbs {
                    if let Some(c) = shadowed.get_mut(n.as_str()) {
                        *c -= 1;
                        if *c == 0 {
                            shadowed.remove(n.as_str());
                        }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                scan(s, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                *shadowed.entry(b.as_str()).or_insert(0) += 1;
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, body) => {
                            if let Some(np) = numeric.params.get(c.as_str()) {
                                if np.len() != vars.len() {
                                    con_bad_arity.insert(c.as_str());
                                }
                            }
                            for v in vars {
                                *shadowed.entry(v.as_str()).or_insert(0) += 1;
                            }
                            scan(body, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                            for v in vars {
                                if let Some(cnt) = shadowed.get_mut(v.as_str()) {
                                    *cnt -= 1;
                                    if *cnt == 0 {
                                        shadowed.remove(v.as_str());
                                    }
                                }
                            }
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            scan(body, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                        }
                    }
                }
                if let Some(c) = shadowed.get_mut(b.as_str()) {
                    *c -= 1;
                    if *c == 0 {
                        shadowed.remove(b.as_str());
                    }
                }
            }
            Core::Con(c, args) => {
                con_seen.insert(c.as_str());
                if let Some(np) = numeric.params.get(c.as_str()) {
                    if np.len() != args.len() {
                        con_bad_arity.insert(c.as_str());
                    }
                }
                for a in args {
                    scan(a, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    scan(a, owner, arities, numeric, shadowed, escaped, has_non_self_caller, con_seen, con_bad_arity);
                }
            }
        }
    }

    let scan_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut l_escaped: HashSet<&str> = HashSet::default();
        let mut l_has_non_self: HashSet<&str> = HashSet::default();
        let mut l_con_seen: HashSet<&str> = HashSet::default();
        let mut l_con_bad_arity: HashSet<&str> = HashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        for b in chunk {
            let (params, body) = &bodies[b.name.as_str()];
            shadowed.clear();
            for &p in params {
                *shadowed.entry(p).or_insert(0) += 1;
            }
            scan(
                body,
                b.name.as_str(),
                &arities,
                numeric,
                &mut shadowed,
                &mut l_escaped,
                &mut l_has_non_self,
                &mut l_con_seen,
                &mut l_con_bad_arity,
            );
        }
        (l_escaped, l_has_non_self, l_con_seen, l_con_bad_arity)
    });
    for (le, lh, lc, lb) in scan_parts {
        escaped.extend(le);
        has_non_self_caller.extend(lh);
        con_seen.extend(lc);
        con_bad_arity.extend(lb);
    }

    let cands: Vec<(&str, &[u8])> = numeric
        .params
        .iter()
        .filter_map(|(name, np)| {
            let n = name.as_str();
            if crate::native::RTS_CONS.contains(&n)
                || n.starts_with("Builtin.")
                || n.starts_with("GHC.Types.")
                || n.starts_with("GHC.Num.")
                || escaped.contains(n)
                || !con_seen.contains(n)
                || con_bad_arity.contains(n)
                || np.is_empty()
                || np.len() > 64
            {
                return None;
            }
            let already_all = out.get(n).is_some_and(|l| {
                l.arity == np.len() && np.iter().enumerate().all(|(i, &k)| k == 0 || l.field_kinds[i] != 0)
            });
            if already_all { None } else { Some((n, np.as_slice())) }
        })
        .collect();
    if cands.is_empty() {
        return;
    }

    fn push_strict_con_whnf_ref<'a>(
        con: &str,
        vars: &'a [String],
        numeric: &NumericParams,
        out: &UnboxedCons,
        whnf: &mut HashSet<&'a str>,
    ) -> (Vec<&'a str>, Vec<&'a str>) {
        let (removed, mut added) = push_con_alt_whnf_ref(con, vars, out, whnf);
        if let Some(flags) = numeric.strict_cons.get(con).filter(|f| f.len() == vars.len()) {
            for (i, v) in vars.iter().enumerate() {
                if flags[i] && !vars[i + 1..].iter().any(|u| u == v) && whnf.insert(v.as_str()) {
                    added.push(v.as_str());
                }
            }
        }
        if matches!(con, "GHC.Types.I#" | "GHC.Types.W#" | "GHC.Types.C#" | "GHC.Types.D#" | "GHC.Types.F#")
            && vars.len() == 1
        {
            if whnf.insert(vars[0].as_str()) {
                added.push(vars[0].as_str());
            }
        }
        (removed, added)
    }

    let cand_idx: HashMap<&str, usize> =
        cands.iter().enumerate().map(|(i, &(name, _))| (name, i)).collect();

    loop {
        let mut param_whnf: HashMap<&str, Vec<bool>> = HashMap::default();
        for b in binds {
            let f = b.name.as_str();
            let arity = arities[f];
            if arity > 0
                && !escaped.contains(f)
                && has_non_self_caller.contains(f)
                && !crate::native::RTS_GLOBALS.contains(&f)
                && f != "hsc$main"
                && f != "Main.main"
                && f != crate::core::MAIN_ENTRY
            {
                param_whnf.insert(f, vec![true; arity]);
            }
        }

        // Pass 1 (parallel): scan all bindings against initial all-true `param_whnf` to collect
        // initial falsifications; Pass 2 then closes any shrunk callers to the exact greatest
        // fixed point.
        #[allow(clippy::too_many_arguments)]
        fn check_calls_pass1<'a>(
            e: &'a Core,
            param_whnf_init: &HashMap<&'a str, Vec<bool>>,
            numeric: &NumericParams,
            out: &UnboxedCons,
            shadowed: &mut HashMap<&'a str, usize>,
            whnf: &mut HashSet<&'a str>,
            local_bad: &mut HashMap<&'a str, Vec<bool>>,
        ) {
            match e {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(_, _) => {
                    let mut cur = e;
                    let mut args = Vec::new();
                    while let Core::App(f, a) = cur {
                        args.push(a.as_ref());
                        cur = f.as_ref();
                    }
                    args.reverse();
                    if let Core::Var(g) = cur {
                        if !shadowed.contains_key(g.as_str()) {
                            if let Some((&gk, init_flags)) = param_whnf_init.get_key_value(g.as_str()) {
                                if args.len() == init_flags.len() {
                                    for (j, a) in args.iter().enumerate() {
                                        let still_true = local_bad
                                            .get(gk)
                                            .map_or(true, |fs| fs[j]);
                                        if still_true && !is_whnf_or_total_prim_ref(a, whnf) {
                                            let fs = local_bad
                                                .entry(gk)
                                                .or_insert_with(|| vec![true; init_flags.len()]);
                                            fs[j] = false;
                                        }
                                    }
                                    for a in args {
                                        check_calls_pass1(a, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                                    }
                                    return;
                                }
                            }
                        }
                    }
                    check_calls_pass1(cur, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    for a in args {
                        check_calls_pass1(a, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    }
                }
                Core::Lam(p, body) => {
                    let rem = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                    *shadowed.entry(p.as_str()).or_insert(0) += 1;
                    check_calls_pass1(body, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    if let Some(c) = shadowed.get_mut(p.as_str()) {
                        *c -= 1;
                        if *c == 0 {
                            shadowed.remove(p.as_str());
                        }
                    }
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Let(lbs, body) => {
                    let rem = push_shadow_whnf_ref(lbs.iter().map(|(n, _)| n.as_str()), whnf);
                    for (n, _) in lbs {
                        *shadowed.entry(n.as_str()).or_insert(0) += 1;
                    }
                    for (_, r) in lbs {
                        check_calls_pass1(r, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    }
                    let mut added = Vec::new();
                    for (n, r) in lbs {
                        if !lbs.iter().any(|(_, rhs)| free_mentions(rhs, n))
                            && is_whnf_or_total_prim_ref(r, whnf)
                            && whnf.insert(n.as_str())
                        {
                            added.push(n.as_str());
                        }
                    }
                    check_calls_pass1(body, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    pop_added_whnf_ref(added, whnf);
                    for (n, _) in lbs {
                        if let Some(c) = shadowed.get_mut(n.as_str()) {
                            *c -= 1;
                            if *c == 0 {
                                shadowed.remove(n.as_str());
                            }
                        }
                    }
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Case(s, b, alts) => {
                    check_calls_pass1(s, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    let added = push_case_whnf_ref(s, b, whnf);
                    *shadowed.entry(b.as_str()).or_insert(0) += 1;
                    for alt in alts {
                        match alt {
                            Alt::Con(c, vars, body) => {
                                let saved = push_strict_con_whnf_ref(c, vars, numeric, out, whnf);
                                for v in vars {
                                    *shadowed.entry(v.as_str()).or_insert(0) += 1;
                                }
                                check_calls_pass1(body, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                                for v in vars {
                                    if let Some(cnt) = shadowed.get_mut(v.as_str()) {
                                        *cnt -= 1;
                                        if *cnt == 0 {
                                            shadowed.remove(v.as_str());
                                        }
                                    }
                                }
                                pop_con_alt_whnf_ref(saved, whnf);
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => {
                                check_calls_pass1(body, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                            }
                        }
                    }
                    if let Some(c) = shadowed.get_mut(b.as_str()) {
                        *c -= 1;
                        if *c == 0 {
                            shadowed.remove(b.as_str());
                        }
                    }
                    pop_added_whnf_ref(added, whnf);
                }
                Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                    check_calls_pass1(&args[0], param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    let ins = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                    check_calls_pass1(&args[1], param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    if ins {
                        if let Core::Var(v) = &args[0] {
                            whnf.remove(v.as_str());
                        }
                    }
                }
                Core::Con(_, args) | Core::Prim(_, args) => {
                    for a in args {
                        check_calls_pass1(a, param_whnf_init, numeric, out, shadowed, whnf, local_bad);
                    }
                }
            }
        }

        // Greatest fixed point: shrink `param_whnf[g][j]` whenever any call passes a non-WHNF arg.
        // In `check_calls` for binding `b`, `whnf` only depends on `param_whnf[b]` (never on any
        // other function's `param_whnf`), so after pass 1 over all bindings we only need to
        // re-visit a binding `g` when `param_whnf[g]` itself shrinks.
        #[allow(clippy::too_many_arguments)]
        fn check_calls<'a>(
            e: &'a Core,
            numeric: &NumericParams,
            out: &UnboxedCons,
            shadowed: &mut HashMap<&'a str, usize>,
            whnf: &mut HashSet<&'a str>,
            param_whnf: &mut HashMap<&'a str, Vec<bool>>,
            worklist: &mut std::collections::VecDeque<&'a str>,
            in_worklist: &mut HashSet<&'a str>,
        ) {
            match e {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(_, _) => {
                    let mut cur = e;
                    let mut args = Vec::new();
                    while let Core::App(f, a) = cur {
                        args.push(a.as_ref());
                        cur = f.as_ref();
                    }
                    args.reverse();
                    if let Core::Var(g) = cur {
                        if !shadowed.contains_key(g.as_str()) {
                            if let Some((&gk, flags)) = param_whnf.get_key_value(g.as_str()) {
                                if args.len() == flags.len() {
                                    let mut shrunk = false;
                                    let flags = param_whnf.get_mut(gk).unwrap();
                                    for (j, a) in args.iter().enumerate() {
                                        if flags[j] && !is_whnf_or_total_prim_ref(a, whnf) {
                                            flags[j] = false;
                                            shrunk = true;
                                        }
                                    }
                                    if shrunk && in_worklist.insert(gk) {
                                        worklist.push_back(gk);
                                    }
                                    for a in args {
                                        check_calls(a, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                                    }
                                    return;
                                }
                            }
                        }
                    }
                    check_calls(cur, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    for a in args {
                        check_calls(a, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    }
                }
                Core::Lam(p, body) => {
                    let rem = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                    *shadowed.entry(p.as_str()).or_insert(0) += 1;
                    check_calls(body, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    if let Some(c) = shadowed.get_mut(p.as_str()) {
                        *c -= 1;
                        if *c == 0 {
                            shadowed.remove(p.as_str());
                        }
                    }
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Let(lbs, body) => {
                    let rem = push_shadow_whnf_ref(lbs.iter().map(|(n, _)| n.as_str()), whnf);
                    for (n, _) in lbs {
                        *shadowed.entry(n.as_str()).or_insert(0) += 1;
                    }
                    for (_, r) in lbs {
                        check_calls(r, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    }
                    let mut added = Vec::new();
                    for (n, r) in lbs {
                        if !lbs.iter().any(|(_, rhs)| free_mentions(rhs, n))
                            && is_whnf_or_total_prim_ref(r, whnf)
                            && whnf.insert(n.as_str())
                        {
                            added.push(n.as_str());
                        }
                    }
                    check_calls(body, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    pop_added_whnf_ref(added, whnf);
                    for (n, _) in lbs {
                        if let Some(c) = shadowed.get_mut(n.as_str()) {
                            *c -= 1;
                            if *c == 0 {
                                shadowed.remove(n.as_str());
                            }
                        }
                    }
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Case(s, b, alts) => {
                    check_calls(s, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    let added = push_case_whnf_ref(s, b, whnf);
                    *shadowed.entry(b.as_str()).or_insert(0) += 1;
                    for alt in alts {
                        match alt {
                            Alt::Con(c, vars, body) => {
                                let saved = push_strict_con_whnf_ref(c, vars, numeric, out, whnf);
                                for v in vars {
                                    *shadowed.entry(v.as_str()).or_insert(0) += 1;
                                }
                                check_calls(body, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                                for v in vars {
                                    if let Some(cnt) = shadowed.get_mut(v.as_str()) {
                                        *cnt -= 1;
                                        if *cnt == 0 {
                                            shadowed.remove(v.as_str());
                                        }
                                    }
                                }
                                pop_con_alt_whnf_ref(saved, whnf);
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => {
                                check_calls(body, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                            }
                        }
                    }
                    if let Some(c) = shadowed.get_mut(b.as_str()) {
                        *c -= 1;
                        if *c == 0 {
                            shadowed.remove(b.as_str());
                        }
                    }
                    pop_added_whnf_ref(added, whnf);
                }
                Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                    check_calls(&args[0], numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    let ins = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                    check_calls(&args[1], numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    if ins {
                        if let Core::Var(v) = &args[0] {
                            whnf.remove(v.as_str());
                        }
                    }
                }
                Core::Con(_, args) | Core::Prim(_, args) => {
                    for a in args {
                        check_calls(a, numeric, out, shadowed, whnf, param_whnf, worklist, in_worklist);
                    }
                }
            }
        }

        let pass1_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
            let mut local_bad: HashMap<&str, Vec<bool>> = HashMap::default();
            let mut shadowed: HashMap<&str, usize> = HashMap::default();
            let mut whnf: HashSet<&str> = HashSet::default();
            for b in chunk {
                let (params, body) = &bodies[b.name.as_str()];
                shadowed.clear();
                whnf.clear();
                let is_cand = param_whnf.contains_key(b.name.as_str());
                for &p in params {
                    *shadowed.entry(p).or_insert(0) += 1;
                    if is_cand {
                        whnf.insert(p);
                    }
                }
                check_calls_pass1(body, &param_whnf, numeric, out, &mut shadowed, &mut whnf, &mut local_bad);
            }
            local_bad
        });
        let mut worklist: std::collections::VecDeque<&str> = std::collections::VecDeque::new();
        let mut in_worklist: HashSet<&str> = HashSet::default();
        for part in pass1_parts {
            for (gk, lflags) in part {
                if let Some(flags) = param_whnf.get_mut(gk) {
                    let mut shrunk = false;
                    for (dst, src) in flags.iter_mut().zip(lflags) {
                        if *dst && !src {
                            *dst = false;
                            shrunk = true;
                        }
                    }
                    if shrunk && in_worklist.insert(gk) {
                        worklist.push_back(gk);
                    }
                }
            }
        }
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut whnf: HashSet<&str> = HashSet::default();
        while let Some(name) = worklist.pop_front() {
            in_worklist.remove(name);
            let (params, body) = &bodies[name];
            shadowed.clear();
            whnf.clear();
            let pflags = param_whnf.get(name).map(Vec::as_slice);
            for (i, &p) in params.iter().enumerate() {
                *shadowed.entry(p).or_insert(0) += 1;
                if pflags.is_some_and(|fs| fs[i]) {
                    whnf.insert(p);
                } else {
                    whnf.remove(p);
                }
            }
            check_calls(body, numeric, out, &mut shadowed, &mut whnf, &mut param_whnf, &mut worklist, &mut in_worklist);
        }

        // Check every `Core::Con(c, args)` for candidate constructors in parallel using the
        // converged `param_whnf`.
        fn check_cons<'a>(
            e: &'a Core,
            numeric: &NumericParams,
            out: &UnboxedCons,
            cand_idx: &HashMap<&str, usize>,
            whnf: &mut HashSet<&'a str>,
            field_ok: &mut [Vec<bool>],
        ) {
            match e {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(f, a) => {
                    check_cons(f, numeric, out, cand_idx, whnf, field_ok);
                    check_cons(a, numeric, out, cand_idx, whnf, field_ok);
                }
                Core::Lam(p, body) => {
                    let rem = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                    check_cons(body, numeric, out, cand_idx, whnf, field_ok);
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Let(lbs, body) => {
                    let rem = push_shadow_whnf_ref(lbs.iter().map(|(n, _)| n.as_str()), whnf);
                    for (_, r) in lbs {
                        check_cons(r, numeric, out, cand_idx, whnf, field_ok);
                    }
                    let mut added = Vec::new();
                    for (n, r) in lbs {
                        if !lbs.iter().any(|(_, rhs)| free_mentions(rhs, n))
                            && is_whnf_or_total_prim_ref(r, whnf)
                            && whnf.insert(n.as_str())
                        {
                            added.push(n.as_str());
                        }
                    }
                    check_cons(body, numeric, out, cand_idx, whnf, field_ok);
                    pop_added_whnf_ref(added, whnf);
                    pop_removed_whnf_ref(rem, whnf);
                }
                Core::Case(s, b, alts) => {
                    check_cons(s, numeric, out, cand_idx, whnf, field_ok);
                    let added = push_case_whnf_ref(s, b, whnf);
                    for alt in alts {
                        match alt {
                            Alt::Con(c, vars, body) => {
                                let saved = push_strict_con_whnf_ref(c, vars, numeric, out, whnf);
                                check_cons(body, numeric, out, cand_idx, whnf, field_ok);
                                pop_con_alt_whnf_ref(saved, whnf);
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => {
                                check_cons(body, numeric, out, cand_idx, whnf, field_ok);
                            }
                        }
                    }
                    pop_added_whnf_ref(added, whnf);
                }
                Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                    check_cons(&args[0], numeric, out, cand_idx, whnf, field_ok);
                    let ins = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                    check_cons(&args[1], numeric, out, cand_idx, whnf, field_ok);
                    if ins {
                        if let Core::Var(v) = &args[0] {
                            whnf.remove(v.as_str());
                        }
                    }
                }
                Core::Con(c, args) => {
                    if let Some(&idx) = cand_idx.get(c.as_str()) {
                        let ok = &mut field_ok[idx];
                        if ok.len() == args.len() {
                            for (i, a) in args.iter().enumerate() {
                                if ok[i] && !is_whnf_or_total_prim_ref(a, whnf) {
                                    ok[i] = false;
                                }
                            }
                        } else {
                            ok.fill(false);
                        }
                    }
                    for a in args {
                        check_cons(a, numeric, out, cand_idx, whnf, field_ok);
                    }
                }
                Core::Prim(_, args) => {
                    for a in args {
                        check_cons(a, numeric, out, cand_idx, whnf, field_ok);
                    }
                }
            }
        }

        let cons_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
            let mut local_ok: Vec<Vec<bool>> =
                cands.iter().map(|&(_, np)| np.iter().map(|&k| k != 0).collect()).collect();
            let mut whnf: HashSet<&str> = HashSet::default();
            for b in chunk {
                let (params, body) = &bodies[b.name.as_str()];
                whnf.clear();
                if let Some(fs) = param_whnf.get(b.name.as_str()) {
                    for (i, &p) in params.iter().enumerate() {
                        if fs[i] {
                            whnf.insert(p);
                        } else {
                            whnf.remove(p);
                        }
                    }
                }
                check_cons(body, numeric, out, &cand_idx, &mut whnf, &mut local_ok);
            }
            local_ok
        });
        let mut field_ok: Vec<Vec<bool>> =
            cands.iter().map(|&(_, np)| np.iter().map(|&k| k != 0).collect()).collect();
        for part in cons_parts {
            for (dst, src) in field_ok.iter_mut().zip(part) {
                for (d, s) in dst.iter_mut().zip(src) {
                    *d &= s;
                }
            }
        }

        let mut grew = false;
        for (ci, &(name, np)) in cands.iter().enumerate() {
            let ok = &field_ok[ci];
            let mut kinds = out
                .get(name)
                .map(|l| l.field_kinds.clone())
                .unwrap_or_else(|| vec![0u8; np.len()]);
            let mut this_grew = false;
            for i in 0..np.len() {
                if kinds[i] == 0 && ok[i] && np[i] != 0 {
                    kinds[i] = np[i];
                    this_grew = true;
                }
            }
            if this_grew {
                if let Some(layout) = build_unboxed_con(kinds) {
                    out.insert(name.to_string(), layout);
                    grew = true;
                }
            }
        }
        if !grew {
            break;
        }
    }
}

/// Raw slot tag bits for a numeric kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`).
pub fn raw_kind_bits(kind: u8) -> u32 {
    match kind {
        NUM_CHAR => RAW_CHAR,
        NUM_DOUBLE => RAW_DOUBLE,
        _ => 0,
    }
}

/// Numeric result kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`) of a primitive in `RAW_RESULT_PRIMS`
/// or `is_extra_raw_*_prim`.
pub fn raw_prim_result_kind(p: &str) -> Option<u8> {
    if p == "chr#" {
        Some(NUM_CHAR)
    } else if matches!(
        p,
        "+##" | "-##" | "*##" | "/##" | "sqrtDouble#" | "negateDouble#" | "fabsDouble#"
            | "int2Double#" | "word2Double#"
            | "plusFloat#" | "+#f" | "minusFloat#" | "-#f" | "timesFloat#" | "*#f"
            | "divideFloat#" | "/#f" | "sqrtFloat#" | "negateFloat#" | "fabsFloat#"
            | "int2Float#" | "word2Float#" | "float2Double#" | "double2Float#"
            | "castWord64ToDouble#" | "castWord32ToFloat#"
    ) || is_extra_raw_double_prim(p)
    {
        Some(NUM_DOUBLE)
    } else if is_raw_result_prim(p) || is_extra_raw_int_prim(p) {
        Some(NUM_INT)
    } else {
        None
    }
}

/// Numeric result kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`) of any primitive whose result is
/// guaranteed to be a numeric value (either raw or boxed). Superset of `raw_prim_result_kind`
/// for type/kind inference (not for deciding whether codegen emits an unboxed result directly).
pub fn prim_numeric_result_kind(p: &str) -> Option<u8> {
    if let Some(k) = raw_prim_result_kind(p).or_else(|| bytes_index_kind(p)) {
        return Some(k);
    }
    match p {
        "**##"
        | "powerFloat#"
        | "expDouble#"
        | "expFloat#"
        | "expm1Double#"
        | "expm1Float#"
        | "logDouble#"
        | "logFloat#"
        | "log1pDouble#"
        | "log1pFloat#"
        | "sinDouble#"
        | "sinFloat#"
        | "cosDouble#"
        | "cosFloat#"
        | "tanDouble#"
        | "tanFloat#"
        | "asinDouble#"
        | "asinFloat#"
        | "acosDouble#"
        | "acosFloat#"
        | "atanDouble#"
        | "atanFloat#"
        | "sinhDouble#"
        | "sinhFloat#"
        | "coshDouble#"
        | "coshFloat#"
        | "tanhDouble#"
        | "tanhFloat#"
        | "asinhDouble#"
        | "asinhFloat#"
        | "acoshDouble#"
        | "acoshFloat#"
        | "atanhDouble#"
        | "atanhFloat#"
        | "word2Double#"
        | "word2Float#"
        | "int2Float#"
        | "float2Double#"
        | "double2Float#"
        | "plusFloat#"
        | "+#f"
        | "minusFloat#"
        | "-#f"
        | "timesFloat#"
        | "*#f"
        | "divideFloat#"
        | "/#f"
        | "negateFloat#"
        | "fabsFloat#"
        | "sqrtFloat#"
        | "castWord64ToDouble#"
        | "castWord32ToFloat#" => Some(NUM_DOUBLE),
        "float2Int#"
        | "eqFloat#"
        | "==#f"
        | "neFloat#"
        | "/=#f"
        | "ltFloat#"
        | "<#f"
        | "leFloat#"
        | "<=#f"
        | "gtFloat#"
        | ">#f"
        | "geFloat#"
        | ">=#f"
        | "castDoubleToWord64#"
        | "castFloatToWord32#" => Some(NUM_INT),
        _ => None,
    }
}

/// Primitives in `is_raw_result_prim` that cannot trap (excludes integer division/remainder by zero).
fn total_raw_prim(p: &str) -> bool {
    let base = crate::interp::prims_ghc::sized_alias(p).map_or(p, |(b, _)| b);
    RAW_RESULT_PRIMS.contains(&base)
        && !matches!(base, "quotInt#" | "remInt#" | "quotWord#" | "remWord#")
}

/// Whether `e` is guaranteed to evaluate to WHNF without diverging or throwing an exception,
/// given that every variable in `whnf` is already in WHNF (or raw).
fn is_whnf_expr(e: &Core, whnf: &crate::fx::FxHashSet<String>) -> bool {
    match e {
        Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_) | Lit::Addr(_)) => true,
        Core::Var(v) => whnf.contains(v.as_str()),
        Core::Prim(p, args) if total_raw_prim(p) => args.iter().all(|a| is_whnf_expr(a, whnf)),
        Core::Prim(p, args) if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline") && args.len() == 1 => {
            is_whnf_expr(&args[0], whnf)
        }
        _ => false,
    }
}

/// Temporarily records the variables guaranteed to be in WHNF inside the alternatives of
/// `case scrut as binder of ...` and returns the newly-inserted names to remove on exit.
fn push_case_whnf(
    scrut: &Core,
    binder: &str,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> Vec<String> {
    let mut added = Vec::new();
    if !whnf.contains(binder) {
        whnf.insert(binder.to_string());
        added.push(binder.to_string());
    }
    match scrut {
        Core::Var(v) => {
            if !whnf.contains(v.as_str()) {
                whnf.insert(v.clone());
                added.push(v.clone());
            }
        }
        Core::Prim(p, args) if is_raw_result_prim(p) && !is_ptr_eq_prim(p) => {
            for a in args {
                if let Core::Var(v) = a {
                    if !whnf.contains(v.as_str()) {
                        whnf.insert(v.clone());
                        added.push(v.clone());
                    }
                }
            }
        }
        Core::Prim(p, args)
            if bytes_read_kind(p).is_some()
                || is_bytes_index_prim(p)
                || is_bytes_write_prim(p)
                || matches!(
                    p.as_str(),
                    "readArray#"
                        | "readSmallArray#"
                        | "writeArray#"
                        | "writeSmallArray#"
                        | "indexArray#"
                        | "indexSmallArray#"
                        | "readMutVar#"
                        | "writeMutVar#"
                        | "sizeofByteArray#"
                        | "sizeofMutableByteArray#"
                        | "sizeofArray#"
                        | "sizeofMutableArray#"
                        | "sizeofSmallArray#"
                        | "sizeofSmallMutableArray#"
                        | "getSizeofMutableByteArray#"
                        | "plusAddr#"
                ) =>
        {
            if let Some(Core::Var(v)) = args.first() {
                if !whnf.contains(v.as_str()) {
                    whnf.insert(v.clone());
                    added.push(v.clone());
                }
            }
            if !matches!(
                p.as_str(),
                "readMutVar#"
                    | "writeMutVar#"
                    | "sizeofByteArray#"
                    | "sizeofMutableByteArray#"
                    | "sizeofArray#"
                    | "sizeofMutableArray#"
                    | "sizeofSmallArray#"
                    | "sizeofSmallMutableArray#"
                    | "getSizeofMutableByteArray#"
            ) {
                if let Some(Core::Var(v)) = args.get(1) {
                    if !whnf.contains(v.as_str()) {
                        whnf.insert(v.clone());
                        added.push(v.clone());
                    }
                }
            }
        }
        _ => {}
    }
    added
}

/// Temporarily removes shadowed names from `whnf` and returns the entries that were present.
fn push_shadow_whnf<'a>(
    names: impl IntoIterator<Item = &'a str>,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> Vec<String> {
    let mut removed = Vec::new();
    for n in names {
        if let Some(old) = whnf.take(n) {
            removed.push(old);
        }
    }
    removed
}

fn pop_added_whnf(added: Vec<String>, whnf: &mut crate::fx::FxHashSet<String>) {
    for n in added {
        whnf.remove(&n);
    }
}

fn pop_removed_whnf(removed: Vec<String>, whnf: &mut crate::fx::FxHashSet<String>) {
    for n in removed {
        whnf.insert(n);
    }
}

/// Temporarily removes shadowed names from `raw_vars` (which holds no duplicates) and returns
/// the removed entries to restore on exit.
fn push_shadow_raw<'a>(
    names: impl IntoIterator<Item = &'a str>,
    raw_vars: &mut Vec<&'a str>,
) -> Vec<&'a str> {
    let mut removed = Vec::new();
    for n in names {
        if let Some(pos) = raw_vars.iter().position(|&v| v == n) {
            removed.push(raw_vars.swap_remove(pos));
        }
    }
    removed
}

fn pop_shadow_raw<'a>(removed: Vec<&'a str>, raw_vars: &mut Vec<&'a str>) {
    raw_vars.extend(removed);
}

fn remove_raw_var(name: &str, raw_vars: &mut Vec<&str>) {
    if let Some(pos) = raw_vars.iter().position(|&v| v == name) {
        raw_vars.swap_remove(pos);
    }
}

/// Whether any variable in `vars` occurs in `e` (shadowing ignored: conservative).
fn mentions_any(e: &Core, vars: &[&str]) -> bool {
    if vars.is_empty() {
        return false;
    }
    match e {
        Core::Var(v) => vars.contains(&v.as_str()),
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => mentions_any(f, vars) || mentions_any(a, vars),
        Core::Lam(_, b) => mentions_any(b, vars),
        Core::Let(binds, body) => {
            binds.iter().any(|(_, r)| mentions_any(r, vars)) || mentions_any(body, vars)
        }
        Core::Case(s, _, alts) => {
            mentions_any(s, vars)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions_any(b, vars),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions_any(a, vars)),
    }
}

/// Whether an exact call `g args` may invoke `g`'s worker given `strict_map` and the currently
/// known-WHNF variables: every non-strict raw parameter must receive a guaranteed-WHNF argument.
fn can_call_worker(
    g: &str,
    args: &[&Core],
    w: &Workers,
    strict_map: &Workers,
    whnf: &crate::fx::FxHashSet<String>,
) -> bool {
    let Some(raw) = w.get(g).filter(|r| r.len() == args.len()) else {
        return false;
    };
    let strict = strict_map.get(g);
    args.iter().enumerate().all(|(i, a)| {
        !raw[i] || strict.and_then(|s| s.get(i)).copied().unwrap_or(false) || is_whnf_expr(a, whnf)
    })
}

/// Temporarily removes shadowed pattern variables and adds unboxed raw pattern variables to `whnf`.
fn push_con_alt_whnf(
    con: &str,
    vars: &[String],
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> (Vec<String>, Vec<String>) {
    let removed = push_shadow_whnf(vars.iter().map(|v| v.as_str()), whnf);
    let mut added = Vec::new();
    if let Some(layout) = unboxed.get(con).filter(|l| l.arity == vars.len()) {
        for (i, v) in vars.iter().enumerate() {
            if layout.field_kinds[i] != 0 && !vars[i + 1..].iter().any(|u| u == v) {
                if whnf.insert(v.clone()) {
                    added.push(v.clone());
                }
            }
        }
    }
    (removed, added)
}

fn pop_con_alt_whnf(
    (removed, added): (Vec<String>, Vec<String>),
    whnf: &mut crate::fx::FxHashSet<String>,
) {
    pop_added_whnf(added, whnf);
    pop_removed_whnf(removed, whnf);
}

fn is_whnf_expr_ref(e: &Core, whnf: &crate::fx::FxHashSet<&str>) -> bool {
    match e {
        Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_) | Lit::Addr(_)) => true,
        Core::Var(v) => whnf.contains(v.as_str()),
        Core::Prim(p, args) if total_raw_prim(p) => args.iter().all(|a| is_whnf_expr_ref(a, whnf)),
        Core::Prim(p, args) if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline") && args.len() == 1 => {
            is_whnf_expr_ref(&args[0], whnf)
        }
        _ => false,
    }
}

fn push_case_whnf_ref<'a>(
    scrut: &'a Core,
    binder: &'a str,
    whnf: &mut crate::fx::FxHashSet<&'a str>,
) -> Vec<&'a str> {
    let mut added = Vec::new();
    if whnf.insert(binder) {
        added.push(binder);
    }
    match scrut {
        Core::Var(v) => {
            if whnf.insert(v.as_str()) {
                added.push(v.as_str());
            }
        }
        Core::Prim(p, args) if is_raw_result_prim(p) && !is_ptr_eq_prim(p) => {
            for a in args {
                if let Core::Var(v) = a {
                    if whnf.insert(v.as_str()) {
                        added.push(v.as_str());
                    }
                }
            }
        }
        Core::Prim(p, args)
            if bytes_read_kind(p).is_some()
                || is_bytes_index_prim(p)
                || is_bytes_write_prim(p)
                || matches!(
                    p.as_str(),
                    "readArray#"
                        | "readSmallArray#"
                        | "writeArray#"
                        | "writeSmallArray#"
                        | "indexArray#"
                        | "indexSmallArray#"
                        | "readMutVar#"
                        | "writeMutVar#"
                        | "sizeofByteArray#"
                        | "sizeofMutableByteArray#"
                        | "sizeofArray#"
                        | "sizeofMutableArray#"
                        | "sizeofSmallArray#"
                        | "sizeofSmallMutableArray#"
                        | "getSizeofMutableByteArray#"
                        | "plusAddr#"
                ) =>
        {
            if let Some(Core::Var(v)) = args.first() {
                if whnf.insert(v.as_str()) {
                    added.push(v.as_str());
                }
            }
            if !matches!(
                p.as_str(),
                "readMutVar#"
                    | "writeMutVar#"
                    | "sizeofByteArray#"
                    | "sizeofMutableByteArray#"
                    | "sizeofArray#"
                    | "sizeofMutableArray#"
                    | "sizeofSmallArray#"
                    | "sizeofSmallMutableArray#"
                    | "getSizeofMutableByteArray#"
            ) {
                if let Some(Core::Var(v)) = args.get(1) {
                    if whnf.insert(v.as_str()) {
                        added.push(v.as_str());
                    }
                }
            }
        }
        _ => {}
    }
    added
}

fn push_shadow_whnf_ref<'a>(
    names: impl IntoIterator<Item = &'a str>,
    whnf: &mut crate::fx::FxHashSet<&'a str>,
) -> Vec<&'a str> {
    if whnf.is_empty() {
        return Vec::new();
    }
    let mut removed = Vec::new();
    for n in names {
        if let Some(old) = whnf.take(n) {
            removed.push(old);
        }
    }
    removed
}

fn pop_added_whnf_ref<'a>(added: Vec<&'a str>, whnf: &mut crate::fx::FxHashSet<&'a str>) {
    for n in added {
        whnf.remove(n);
    }
}

fn pop_removed_whnf_ref<'a>(removed: Vec<&'a str>, whnf: &mut crate::fx::FxHashSet<&'a str>) {
    for n in removed {
        whnf.insert(n);
    }
}

fn push_con_alt_whnf_ref<'a>(
    con: &str,
    vars: &'a [String],
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<&'a str>,
) -> (Vec<&'a str>, Vec<&'a str>) {
    let removed = push_shadow_whnf_ref(vars.iter().map(|v| v.as_str()), whnf);
    let mut added = Vec::new();
    if let Some(layout) = unboxed.get(con).filter(|l| l.arity == vars.len()) {
        for (i, v) in vars.iter().enumerate() {
            if layout.field_kinds[i] != 0 && !vars[i + 1..].iter().any(|u| u == v) {
                if whnf.insert(v.as_str()) {
                    added.push(v.as_str());
                }
            }
        }
    }
    (removed, added)
}

fn pop_con_alt_whnf_ref<'a>(
    (removed, added): (Vec<&'a str>, Vec<&'a str>),
    whnf: &mut crate::fx::FxHashSet<&'a str>,
) {
    pop_added_whnf_ref(added, whnf);
    pop_removed_whnf_ref(removed, whnf);
}

fn can_call_worker_or_arity_ref(
    g: &str,
    args: &[&Core],
    arities: &HashMap<&str, usize>,
    w: &Workers,
    strict_map: &Workers,
    whnf: &crate::fx::FxHashSet<&str>,
) -> bool {
    if let Some(raw) = w.get(g) {
        if raw.len() != args.len() {
            return false;
        }
        let strict = strict_map.get(g);
        args.iter().enumerate().all(|(i, a)| {
            !raw[i] || strict.and_then(|s| s.get(i)).copied().unwrap_or(false) || is_whnf_expr_ref(a, whnf)
        })
    } else {
        arities.get(g).is_some_and(|&ar| ar == args.len())
    }
}

/// Whether every use of `x` in `e` can take it raw: as an operand of an inline primitive, as the
/// scrutinee of a case on literals (or bang-pattern default, aliasing its binder to the same raw
/// slot), as a raw argument of a worker call, as an unboxed constructor field, or as the body's
/// result (boxed once, when returned).
fn raw_uses(
    e: &Core,
    x: &str,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> bool {
    let mut raw_vars = vec![x];
    raw_uses_in_vars(e, &mut raw_vars, w, strict_map, unboxed, whnf, true, None)
}

#[derive(Clone, Copy)]
enum RetUnboxed<'a> {
    Tuple(&'a TupleRet),
    Sum(&'a SumRet),
}

fn raw_uses_with_unboxed(
    e: &Core,
    x: &str,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
    ret_unboxed: Option<RetUnboxed<'_>>,
) -> bool {
    let mut raw_vars = vec![x];
    raw_uses_in_vars(e, &mut raw_vars, w, strict_map, unboxed, whnf, true, ret_unboxed)
}

/// Whether an argument lowered via `atom()` can mention any raw variable in `raw_vars` without
/// boxing it in the enclosing body: constructors recurse into their fields (accepting raw vars
/// in unboxed fields), and any non-atomic expression (thunk or lambda) becomes a closure that
/// captures raw vars in its trailing raw-capture words.
fn raw_uses_atom_vars<'a>(
    a: &'a Core,
    raw_vars: &mut Vec<&'a str>,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> bool {
    if raw_vars.is_empty() {
        return true;
    }
    match a {
        Core::Var(v) => !raw_vars.contains(&v.as_str()),
        Core::Lit(_) | Core::Fail(_) => true,
        Core::Con(con, args) => {
            if let Some(layout) = unboxed.get(con).filter(|l| l.arity == args.len()) {
                args.iter().enumerate().all(|(i, sub)| {
                    if layout.field_kinds[i] != 0 {
                        matches!(sub, Core::Var(v) if raw_vars.contains(&v.as_str()))
                            || raw_uses_in_vars(sub, raw_vars, w, strict_map, unboxed, whnf, false, None)
                    } else {
                        raw_uses_atom_vars(sub, raw_vars, w, strict_map, unboxed, whnf)
                    }
                })
            } else {
                args.iter()
                    .all(|sub| raw_uses_atom_vars(sub, raw_vars, w, strict_map, unboxed, whnf))
            }
        }
        other => raw_uses_in_vars(other, raw_vars, w, strict_map, unboxed, whnf, true, None),
    }
}

/// `raw_uses` tracking a set of variables aliased to the same raw slot (e.g. `x` and case binders
/// from `case x of b -> ...`) in a single linear pass; `result` says whether `e` is in a result
/// position of the body. Elsewhere (inside a scrutinee, whose own results become a join point's
/// arguments, or an operand) a raw variable itself must not be the value.
fn raw_uses_in_vars<'a>(
    e: &'a Core,
    raw_vars: &mut Vec<&'a str>,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
    result: bool,
    ret_pair: Option<RetUnboxed<'_>>,
) -> bool {
    if raw_vars.is_empty() {
        return true;
    }
    match e {
        Core::Var(v) => !raw_vars.contains(&v.as_str()) || result,
        Core::Lit(_) | Core::Fail(_) => true,
        // An operand that is not an atom becomes a thunk, which can capture raw vars directly.
        Core::Prim(p, args) if prim_accepts_any_raw(p) => args.iter().enumerate().all(|(i, a)| {
            (prim_arg_accepts_raw(p, i)
                && matches!(a, Core::Var(v) if raw_vars.contains(&v.as_str())))
                || raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf)
        }),
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            let scrut_is_raw_var = matches!(&args[0], Core::Var(v) if raw_vars.contains(&v.as_str()));
            if !scrut_is_raw_var && mentions_any(&args[0], raw_vars) {
                return false;
            }
            if let Core::Var(v) = &args[0] {
                let inserted = !whnf.contains(v.as_str()) && whnf.insert(v.clone());
                let ok = raw_uses_in_vars(&args[1], raw_vars, w, strict_map, unboxed, whnf, result, ret_pair);
                if inserted {
                    whnf.remove(v.as_str());
                }
                ok
            } else {
                raw_uses_in_vars(&args[1], raw_vars, w, strict_map, unboxed, whnf, result, ret_pair)
            }
        }
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            raw_uses_in_vars(&args[0], raw_vars, w, strict_map, unboxed, whnf, result, ret_pair)
        }
        Core::Case(s, b, alts) if matches!(&**s, Core::Var(v) if raw_vars.contains(&v.as_str())) => {
            let added = push_case_whnf(s, b, whnf);
            let pushed_b = !raw_vars.contains(&b.as_str());
            if pushed_b {
                raw_vars.push(b.as_str());
            }
            let ok = alts.iter().all(|a| match a {
                Alt::Lit(Lit::Int(_) | Lit::Char(_), body) | Alt::Default(body) => {
                    raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair)
                }
                _ => false,
            });
            if pushed_b {
                remove_raw_var(b.as_str(), raw_vars);
            }
            pop_added_whnf(added, whnf);
            ok
        }
        Core::App(..) => {
            let (f, args) = spine(e);
            if let Core::Var(g) = f {
                if !raw_vars.contains(&g.as_str()) && is_diverging_call(g.as_str(), args.len()) {
                    return no_bad_raw_case_vars(e, raw_vars);
                }
                if can_call_worker(g.as_str(), &args, w, strict_map, whnf) {
                    let raw = &w[g.as_str()];
                    // A raw parameter's argument is evaluated in place (see `worker_call`); the others
                    // are lowered via `atom()` (non-atomic arguments become raw-capturing thunks).
                    return !raw_vars.contains(&g.as_str())
                        && args.iter().zip(raw).all(|(a, r)| match a {
                            Core::Var(v) if raw_vars.contains(&v.as_str()) => *r,
                            a if *r => raw_uses_in_vars(a, raw_vars, w, strict_map, unboxed, whnf, false, None),
                            a => raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf),
                        });
                }
            }
            // Otherwise the function and arguments are lowered via `atom()`.
            raw_uses_atom_vars(f, raw_vars, w, strict_map, unboxed, whnf)
                && args
                    .iter()
                    .all(|a| raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf))
        }
        Core::Lam(p, b) => {
            let rem_raw = push_shadow_raw(std::iter::once(p.as_str()), raw_vars);
            let ok = if raw_vars.is_empty() {
                true
            } else {
                let removed = push_shadow_whnf(std::iter::once(p.as_str()), whnf);
                let ok = raw_uses_in_vars(b, raw_vars, w, strict_map, unboxed, whnf, true, None);
                pop_removed_whnf(removed, whnf);
                ok
            };
            pop_shadow_raw(rem_raw, raw_vars);
            ok
        }
        Core::Let(binds, body) => {
            if result && is_join(binds, body) {
                let mut cur = &binds[0].1;
                let mut params = Vec::new();
                while let Core::Lam(p, inner) = cur {
                    params.push(p.as_str());
                    cur = inner;
                }
                let rem_raw_p = push_shadow_raw(params.iter().copied(), raw_vars);
                let code_ok = if raw_vars.is_empty() {
                    true
                } else {
                    let removed = push_shadow_whnf(params, whnf);
                    let ok = raw_uses_in_vars(cur, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair);
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw_p, raw_vars);
                if !code_ok {
                    return false;
                }
                let rem_raw_b = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
                let ok = if raw_vars.is_empty() {
                    true
                } else {
                    let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
                    let ok = raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair);
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw_b, raw_vars);
                ok
            } else {
                let rem_raw = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
                let ok = if raw_vars.is_empty() {
                    true
                } else {
                    let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
                    let binds_ok = binds.iter().all(|(_, r)| match r {
                        Core::Con(..) => raw_uses_atom_vars(r, raw_vars, w, strict_map, unboxed, whnf),
                        other => raw_uses_in_vars(other, raw_vars, w, strict_map, unboxed, whnf, true, None),
                    });
                    let ok = binds_ok
                        && raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair);
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw, raw_vars);
                ok
            }
        }
        Core::Case(s, b, alts) => {
            if !raw_uses_in_vars(s, raw_vars, w, strict_map, unboxed, whnf, false, None) {
                return false;
            }
            let rem_raw_b = push_shadow_raw(std::iter::once(b.as_str()), raw_vars);
            let ok = if raw_vars.is_empty() {
                true
            } else {
                let added = push_case_whnf(s, b, whnf);
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(con, vars, body) => {
                        let rem_raw_c = push_shadow_raw(vars.iter().map(|v| v.as_str()), raw_vars);
                        let ok = if raw_vars.is_empty() {
                            true
                        } else {
                            let saved = push_con_alt_whnf(con, vars, unboxed, whnf);
                            let ok = raw_uses_in_vars(
                                body, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair,
                            );
                            pop_con_alt_whnf(saved, whnf);
                            ok
                        };
                        pop_shadow_raw(rem_raw_c, raw_vars);
                        ok
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, result, ret_pair)
                    }
                });
                pop_added_whnf(added, whnf);
                ok
            };
            pop_shadow_raw(rem_raw_b, raw_vars);
            ok
        }
        Core::Prim(p, _) if p == "raise#" => no_bad_raw_case_vars(e, raw_vars),
        Core::Con(con, args) => {
            if result {
                match ret_pair {
                    Some(RetUnboxed::Tuple(pr)) if con == &pr.con && args.len() == pr.raw.len() => {
                        return args.iter().enumerate().all(|(i, a)| {
                            if pr.raw[i] != 0 {
                                matches!(a, Core::Var(v) if raw_vars.contains(&v.as_str()))
                                    || raw_uses_in_vars(a, raw_vars, w, strict_map, unboxed, whnf, false, None)
                            } else {
                                raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf)
                            }
                        });
                    }
                    Some(RetUnboxed::Sum(sr)) => {
                        if let Some(v) = sr.variants.iter().find(|v| v.con == *con && v.arity == args.len()) {
                            let fargs: Option<&'a [Core]> = match &v.inner_con {
                                None => Some(args.as_slice()),
                                Some((ic, iar)) => match peel_identity(&args[0]) {
                                    Core::Con(c2, iargs) if c2 == ic && iargs.len() == *iar => {
                                        Some(iargs.as_slice())
                                    }
                                    _ => None,
                                },
                            };
                            if let Some(fargs) = fargs {
                                return fargs.iter().enumerate().all(|(i, a)| {
                                    if v.raw[i] != 0 {
                                        matches!(a, Core::Var(var) if raw_vars.contains(&var.as_str()))
                                            || raw_uses_in_vars(a, raw_vars, w, strict_map, unboxed, whnf, false, None)
                                    } else {
                                        raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf)
                                    }
                                });
                            }
                        }
                    }
                    _ => {}
                }
            }
            raw_uses_atom_vars(e, raw_vars, w, strict_map, unboxed, whnf)
        }
        Core::Prim(p, args) => {
            if strict_integer_arity(p).is_some_and(|n| n == args.len()) {
                args.iter().all(|a| !mentions_any(a, raw_vars))
            } else {
                args.iter()
                    .all(|a| raw_uses_atom_vars(a, raw_vars, w, strict_map, unboxed, whnf))
            }
        }
    }
}

/// Whether `e` uses `x` (or any case binder aliased to `x` via `case x of b -> ...`) as a number:
/// an operand of an inline primitive, the scrutinee of a case with number or character literal
/// alternatives, or an unboxed constructor field.
fn numeric_use(e: &Core, x: &str, unboxed: &UnboxedCons) -> bool {
    let mut raw_vars = vec![x];
    numeric_use_vars(e, &mut raw_vars, unboxed)
}

fn numeric_use_vars<'a>(e: &'a Core, raw_vars: &mut Vec<&'a str>, unboxed: &UnboxedCons) -> bool {
    if raw_vars.is_empty() {
        return false;
    }
    match e {
        Core::Prim(p, args)
            if args.iter().enumerate().any(|(i, a)| {
                prim_arg_accepts_raw(p, i)
                    && matches!(a, Core::Var(v) if raw_vars.contains(&v.as_str()))
            }) =>
        {
            true
        }
        Core::Case(s, b, alts) if matches!(&**s, Core::Var(v) if raw_vars.contains(&v.as_str())) => {
            if alts.iter().any(|a| matches!(a, Alt::Lit(Lit::Int(_) | Lit::Char(_), _))) {
                return true;
            }
            let raw_case_ok = alts
                .iter()
                .all(|a| matches!(a, Alt::Lit(Lit::Int(_) | Lit::Char(_), _) | Alt::Default(_)));
            if raw_case_ok {
                let pushed_b = !raw_vars.contains(&b.as_str());
                if pushed_b {
                    raw_vars.push(b.as_str());
                }
                let found = alts.iter().any(|a| match a {
                    Alt::Lit(_, body) | Alt::Default(body) => numeric_use_vars(body, raw_vars, unboxed),
                    Alt::Con(..) => false,
                });
                if pushed_b {
                    remove_raw_var(b.as_str(), raw_vars);
                }
                found
            } else {
                let rem_b = push_shadow_raw(std::iter::once(b.as_str()), raw_vars);
                let found = !raw_vars.is_empty()
                    && alts.iter().any(|a| match a {
                        Alt::Con(_, vars, body) => {
                            let rem_c = push_shadow_raw(vars.iter().map(|v| v.as_str()), raw_vars);
                            let ok = numeric_use_vars(body, raw_vars, unboxed);
                            pop_shadow_raw(rem_c, raw_vars);
                            ok
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => numeric_use_vars(body, raw_vars, unboxed),
                    });
                pop_shadow_raw(rem_b, raw_vars);
                found
            }
        }
        Core::Con(con, args) => {
            if let Some(layout) = unboxed.get(con).filter(|l| l.arity == args.len()) {
                if args.iter().enumerate().any(|(i, a)| {
                    layout.field_kinds[i] != 0
                        && matches!(a, Core::Var(v) if raw_vars.contains(&v.as_str()))
                }) {
                    return true;
                }
            }
            args.iter().any(|a| numeric_use_vars(a, raw_vars, unboxed))
        }
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => numeric_use_vars(f, raw_vars, unboxed) || numeric_use_vars(a, raw_vars, unboxed),
        Core::Lam(p, b) => {
            let rem = push_shadow_raw(std::iter::once(p.as_str()), raw_vars);
            let ok = numeric_use_vars(b, raw_vars, unboxed);
            pop_shadow_raw(rem, raw_vars);
            ok
        }
        Core::Let(binds, body) => {
            let rem = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
            let ok = !raw_vars.is_empty()
                && (binds.iter().any(|(_, r)| numeric_use_vars(r, raw_vars, unboxed))
                    || numeric_use_vars(body, raw_vars, unboxed));
            pop_shadow_raw(rem, raw_vars);
            ok
        }
        Core::Case(s, b, alts) => {
            if numeric_use_vars(s, raw_vars, unboxed) {
                return true;
            }
            let rem_b = push_shadow_raw(std::iter::once(b.as_str()), raw_vars);
            let ok = !raw_vars.is_empty()
                && alts.iter().any(|a| match a {
                    Alt::Con(_, vars, body) => {
                        let rem_c = push_shadow_raw(vars.iter().map(|v| v.as_str()), raw_vars);
                        let ok = numeric_use_vars(body, raw_vars, unboxed);
                        pop_shadow_raw(rem_c, raw_vars);
                        ok
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => numeric_use_vars(body, raw_vars, unboxed),
                });
            pop_shadow_raw(rem_b, raw_vars);
            ok
        }
        Core::Prim(_, args) => args.iter().any(|a| numeric_use_vars(a, raw_vars, unboxed)),
    }
}

/// The workers that return their result raw: the type says the result of a full application
/// is a number, the body has exactly that many parameters, and no result is a constructor or a
/// function (each result is then a number to pass back as it is). Functions with no raw
/// parameters may also get a raw-returning worker (e.g. `size :: Tree -> Int`).
/// Seeds `whnf` from a function's `raw` and `whnf_params` flags in left-to-right parameter order,
/// removing shadowed names when a later parameter with the same name is neither raw nor WHNF.
fn init_param_whnf<'a, S>(
    name: &str,
    params: &[&'a str],
    raw: Option<&[bool]>,
    whnf_params: &HashMap<String, Vec<bool>>,
    whnf: &mut crate::fx::FxHashSet<S>,
) where
    S: From<&'a str> + Eq + std::hash::Hash + std::borrow::Borrow<str>,
{
    let wflags = whnf_params.get(name).map(Vec::as_slice);
    for (i, &p) in params.iter().enumerate() {
        let is_w = raw.and_then(|r| r.get(i)).copied().unwrap_or(false)
            || wflags.and_then(|fs| fs.get(i)).copied().unwrap_or(false);
        if is_w {
            whnf.insert(p.into());
        } else {
            whnf.remove(p);
        }
    }
}

fn raw_returns(
    binds: &[TopBind],
    w: &Workers,
    strict_map: &Workers,
    numeric: &NumericParams,
    whnf_params: &HashMap<String, Vec<bool>>,
) -> HashMap<String, u8> {
    // A result that is a call must be an exact call of another worker returning raw (so that a
    // tail call stays a jump: a call answering a boxed result would have to return here first).
    fn numeric_results<'a>(
        e: &'a Core,
        out: &HashMap<String, u8>,
        w_all: &Workers,
        strict_map: &Workers,
        whnf: &mut crate::fx::FxHashSet<String>,
        joins: &mut HashMap<&'a str, usize>,
    ) -> bool {
        match e {
            Core::Con(..) | Core::Lam(..) => false,
            Core::Lit(l) => matches!(l, Lit::Int(_) | Lit::Char(_) | Lit::Double(_)),
            Core::Var(_) | Core::Fail(_) => true,
            Core::App(..) => {
                let (f, args) = spine(e);
                matches!(
                    f,
                    Core::Var(g)
                        if joins.get(g.as_str()).is_some_and(|&ar| ar == args.len())
                            || is_diverging_call(g.as_str(), args.len())
                            || (out.contains_key(g.as_str())
                                && can_call_worker(g.as_str(), &args, w_all, strict_map, whnf))
                )
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                if let Core::Var(v) = &args[0] {
                    let inserted = !whnf.contains(v.as_str()) && whnf.insert(v.clone());
                    let ok = numeric_results(&args[1], out, w_all, strict_map, whnf, joins);
                    if inserted {
                        whnf.remove(v.as_str());
                    }
                    ok
                } else {
                    numeric_results(&args[1], out, w_all, strict_map, whnf, joins)
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                numeric_results(&args[0], out, w_all, strict_map, whnf, joins)
            }
            Core::Prim(..) => true,
            Core::Let(binds, body) => {
                let join_info = if is_join(binds, body) {
                    let mut cur = &binds[0].1;
                    let mut params = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        cur = inner;
                    }
                    let saved_j: Vec<(&str, Option<usize>)> =
                        params.iter().map(|&p| (p, joins.remove(p))).collect();
                    let removed = push_shadow_whnf(params.iter().copied(), whnf);
                    let ok = numeric_results(cur, out, w_all, strict_map, whnf, joins);
                    pop_removed_whnf(removed, whnf);
                    for (p, prev) in saved_j.into_iter().rev() {
                        if let Some(ar) = prev {
                            joins.insert(p, ar);
                        }
                    }
                    if !ok {
                        return false;
                    }
                    Some((binds[0].0.as_str(), params.len()))
                } else {
                    None
                };
                let saved_j: Vec<(&str, Option<usize>)> =
                    binds.iter().map(|(n, _)| (n.as_str(), joins.remove(n.as_str()))).collect();
                if let Some((jname, jarity)) = join_info {
                    joins.insert(jname, jarity);
                }
                let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
                let ok = numeric_results(body, out, w_all, strict_map, whnf, joins);
                pop_removed_whnf(removed, whnf);
                if let Some((jname, _)) = join_info {
                    joins.remove(jname);
                }
                for (n, prev) in saved_j.into_iter().rev() {
                    if let Some(ar) = prev {
                        joins.insert(n, ar);
                    }
                }
                ok
            }
            Core::Case(s, b, alts) => {
                let added = push_case_whnf(s, b, whnf);
                let prev_b = joins.remove(b.as_str());
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(_, vars, body) => {
                        let saved_j: Vec<(&str, Option<usize>)> =
                            vars.iter().map(|v| (v.as_str(), joins.remove(v.as_str()))).collect();
                        let removed = push_shadow_whnf(vars.iter().map(|v| v.as_str()), whnf);
                        let ok = numeric_results(body, out, w_all, strict_map, whnf, joins);
                        pop_removed_whnf(removed, whnf);
                        for (v, prev) in saved_j.into_iter().rev() {
                            if let Some(ar) = prev {
                                joins.insert(v, ar);
                            }
                        }
                        ok
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        numeric_results(body, out, w_all, strict_map, whnf, joins)
                    }
                });
                if let Some(ar) = prev_b {
                    joins.insert(b.as_str(), ar);
                }
                pop_added_whnf(added, whnf);
                ok
            }
        }
    }
    let mut out = HashMap::default();
    let mut w_all = w.clone();
    let mut bodies = Vec::new();
    for b in binds {
        let Some((n, kind)) = numeric.results.get(&b.name) else { continue };
        if *n == 0 {
            continue;
        }
        let mut params = Vec::new();
        let mut inner = &b.body;
        while let Core::Lam(p, next) = inner {
            params.push(p.as_str());
            inner = next;
        }
        if params.len() == *n {
            out.insert(b.name.clone(), *kind);
            w_all.entry(b.name.clone()).or_insert_with(|| vec![false; *n]);
            let mut init_whnf = crate::fx::FxHashSet::default();
            init_param_whnf(&b.name, &params, w.get(&b.name).map(Vec::as_slice), whnf_params, &mut init_whnf);
            bodies.push((b.name.as_str(), inner, init_whnf));
        }
    }
    // From every candidate, weakened until each claim holds.
    loop {
        let failing: Vec<&str> = bodies
            .iter_mut()
            .filter_map(|(name, inner, init_whnf)| {
                let mut joins = HashMap::default();
                (out.contains_key(*name)
                    && !numeric_results(inner, &out, &w_all, strict_map, init_whnf, &mut joins))
                .then_some(*name)
            })
            .collect();
        if failing.is_empty() {
            return out;
        }
        for name in failing {
            out.remove(name);
            if !w.contains_key(name) {
                w_all.remove(name);
            }
        }
    }
}

/// Workers that return a 2..=4-field constructor unboxed in `(%r14, %rax, %rdx, %rcx)` instead
/// of allocating the product on the heap. Any top-level function (`arity > 0`, not already
/// returning raw) whose non-bottom tail exits all construct the same 2..=4-field constructor `C`
/// (or tail-call peer tuple workers with the same `(C, arity)`) and that has at least one
/// unpacking `Case` caller gets a `TupleRet` worker. Fields that are already WHNF on every exit,
/// have a unique numeric kind, and are used numerically by callers are also returned raw.
fn tuple_returns(
    binds: &[TopBind],
    w: &Workers,
    strict_map: &Workers,
    raw_rets: &HashMap<String, u8>,
    numeric: &NumericParams,
    unboxed: &UnboxedCons,
    whnf_params: &HashMap<String, Vec<bool>>,
) -> HashMap<String, TupleRet> {
    let mut arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bodies: HashMap<&str, (&Core, Vec<&str>)> = crate::fx::map_with_capacity(binds.len());
    for b in binds {
        if raw_rets.contains_key(&b.name) {
            continue;
        }
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        if params.is_empty() {
            continue;
        }
        arities.insert(b.name.as_str(), params.len());
        bodies.insert(b.name.as_str(), (cur, params));
    }

    enum PairExit {
        Con(String, usize),
        Call(String),
    }

    #[allow(clippy::too_many_arguments)]
    fn collect_pair_exits<'a>(
        e: &'a Core,
        arities: &HashMap<&str, usize>,
        w: &Workers,
        strict_map: &Workers,
        unboxed: &UnboxedCons,
        whnf: &mut crate::fx::FxHashSet<&'a str>,
        shadowed: &mut HashMap<&'a str, usize>,
        joins: &mut HashMap<&'a str, usize>,
        out: &mut Vec<PairExit>,
    ) -> bool {
        match e {
            Core::Fail(_) => true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
            Core::Var(v) if joins.get(v.as_str()).is_some_and(|&ar| ar == 0) => true,
            Core::Con(con, args) if (2..=MAX_TUPLE_RET).contains(&args.len()) => {
                out.push(PairExit::Con(con.clone(), args.len()));
                true
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                match f {
                    Core::Fail(_) => true,
                    Core::Prim(p, pa) if p == "raise#" && pa.len() == 1 => true,
                    Core::Var(g) if joins.get(g.as_str()).is_some_and(|&ar| ar == args.len()) => true,
                    Core::Var(g) if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 => {
                        if is_diverging_call(g.as_str(), args.len()) {
                            true
                        } else if arities.get(g.as_str()).is_some_and(|&ar| ar == args.len())
                            && can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf)
                        {
                            out.push(PairExit::Call(g.clone()));
                            true
                        } else {
                            false
                        }
                    }
                    _ => false,
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                if let Core::Var(v) = &args[0] {
                    let inserted = whnf.insert(v.as_str());
                    let ok = collect_pair_exits(&args[1], arities, w, strict_map, unboxed, whnf, shadowed, joins, out);
                    if inserted {
                        whnf.remove(v.as_str());
                    }
                    ok
                } else {
                    collect_pair_exits(&args[1], arities, w, strict_map, unboxed, whnf, shadowed, joins, out)
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                collect_pair_exits(&args[0], arities, w, strict_map, unboxed, whnf, shadowed, joins, out)
            }
            Core::Let(bs, body) => {
                let join_info = if is_join(bs, body) {
                    let mut cur = &bs[0].1;
                    let mut params = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        *shadowed.entry(p.as_str()).or_default() += 1;
                        cur = inner;
                    }
                    let saved_j: Vec<(&str, Option<usize>)> =
                        params.iter().map(|&p| (p, joins.remove(p))).collect();
                    let removed = push_shadow_whnf_ref(params.iter().copied(), whnf);
                    let ok = collect_pair_exits(cur, arities, w, strict_map, unboxed, whnf, shadowed, joins, out);
                    pop_removed_whnf_ref(removed, whnf);
                    for (p, prev) in saved_j.into_iter().rev() {
                        if let Some(ar) = prev {
                            joins.insert(p, ar);
                        }
                    }
                    for p in &params {
                        *shadowed.get_mut(*p).unwrap() -= 1;
                    }
                    if !ok {
                        return false;
                    }
                    Some((bs[0].0.as_str(), params.len()))
                } else {
                    None
                };
                let saved_j: Vec<(&str, Option<usize>)> =
                    bs.iter().map(|(n, _)| (n.as_str(), joins.remove(n.as_str()))).collect();
                if let Some((jname, jarity)) = join_info {
                    joins.insert(jname, jarity);
                }
                for (n, _) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                }
                let removed = push_shadow_whnf_ref(bs.iter().map(|(n, _)| n.as_str()), whnf);
                let ok = collect_pair_exits(body, arities, w, strict_map, unboxed, whnf, shadowed, joins, out);
                pop_removed_whnf_ref(removed, whnf);
                if let Some((jname, _)) = join_info {
                    joins.remove(jname);
                }
                for (n, prev) in saved_j.into_iter().rev() {
                    if let Some(ar) = prev {
                        joins.insert(n, ar);
                    }
                }
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
                ok
            }
            Core::Case(s, b, alts) => {
                let added = push_case_whnf_ref(s, b, whnf);
                let prev_b = joins.remove(b.as_str());
                *shadowed.entry(b.as_str()).or_default() += 1;
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(con, vars, rhs) => {
                        let saved_j: Vec<(&str, Option<usize>)> =
                            vars.iter().map(|v| (v.as_str(), joins.remove(v.as_str()))).collect();
                        for v in vars {
                            *shadowed.entry(v.as_str()).or_default() += 1;
                        }
                        let saved = push_con_alt_whnf_ref(con, vars, unboxed, whnf);
                        let ok = collect_pair_exits(rhs, arities, w, strict_map, unboxed, whnf, shadowed, joins, out);
                        pop_con_alt_whnf_ref(saved, whnf);
                        for v in vars {
                            *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                        }
                        for (v, prev) in saved_j.into_iter().rev() {
                            if let Some(ar) = prev {
                                joins.insert(v, ar);
                            }
                        }
                        ok
                    }
                    Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                        collect_pair_exits(rhs, arities, w, strict_map, unboxed, whnf, shadowed, joins, out)
                    }
                });
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                if let Some(ar) = prev_b {
                    joins.insert(b.as_str(), ar);
                }
                pop_added_whnf_ref(added, whnf);
                ok
            }
            _ => false,
        }
    }

    let body_entries: Vec<(&str, &Core, &[&str])> =
        bodies.iter().map(|(&name, (body, params))| (name, *body, params.as_slice())).collect();
    let exit_parts = crate::pool::par_map_chunks(&body_entries, 64, 256, |_, chunk| {
        let mut local = Vec::new();
        let mut whnf = crate::fx::FxHashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut joins = HashMap::default();
        for &(name, body, params) in chunk {
            whnf.clear();
            shadowed.clear();
            joins.clear();
            for &p in params {
                *shadowed.entry(p).or_default() += 1;
            }
            init_param_whnf(name, params, w.get(name).map(Vec::as_slice), whnf_params, &mut whnf);
            let mut exits = Vec::new();
            if !collect_pair_exits(body, &arities, w, strict_map, unboxed, &mut whnf, &mut shadowed, &mut joins, &mut exits) {
                continue;
            }
            let mut con: Option<(String, usize)> = None;
            let mut conflict = false;
            for ex in &exits {
                if let PairExit::Con(c, ar) = ex {
                    match &con {
                        None => con = Some((c.clone(), *ar)),
                        Some((c0, ar0)) if c0 == c && *ar0 == *ar => {}
                        _ => {
                            conflict = true;
                            break;
                        }
                    }
                }
            }
            if !conflict && !exits.is_empty() {
                local.push((name.to_string(), exits, con));
            }
        }
        local
    });
    let mut fn_exits: HashMap<String, Vec<PairExit>> = HashMap::default();
    let mut pair_con: HashMap<String, Option<(String, usize)>> = HashMap::default();
    for part in exit_parts {
        for (name, exits, con) in part {
            fn_exits.insert(name.clone(), exits);
            pair_con.insert(name, con);
        }
    }

    // Fixed point for constructor (name, arity) consistency across tail calls.
    loop {
        let mut changed = false;
        let keys: Vec<String> = pair_con.keys().cloned().collect();
        for f in keys {
            let Some(mut con) = pair_con.get(&f).cloned() else { continue };
            let mut bad = false;
            for ex in &fn_exits[&f] {
                if let PairExit::Call(g) = ex {
                    let Some(g_con) = pair_con.get(g) else {
                        bad = true;
                        break;
                    };
                    if let Some(gc) = g_con {
                        match &con {
                            None => {
                                con = Some(gc.clone());
                                changed = true;
                            }
                            Some(c0) if c0 == gc => {}
                            _ => {
                                bad = true;
                                break;
                            }
                        }
                    }
                }
            }
            if bad {
                pair_con.remove(&f);
                changed = true;
            } else {
                pair_con.insert(f, con);
            }
        }
        if !changed {
            break;
        }
    }
    let mut pair_con: HashMap<String, (String, usize)> = pair_con
        .into_iter()
        .filter_map(|(k, v)| v.map(|c| (k, c)))
        .collect();
    if pair_con.is_empty() {
        return HashMap::default();
    }

    // Scan all call sites to find unpacking callers, non-unpacking callers (to avoid regressing
    // existing raw-parameter workers), and numeric uses of unpacked fields.
    let mut unpack_callers: HashMap<String, usize> = HashMap::default();
    let mut non_unpack_callers: HashMap<String, usize> = HashMap::default();
    let mut field_numeric_use: HashMap<String, Vec<bool>> = HashMap::default();

    #[allow(clippy::too_many_arguments)]
    fn scan_pair_calls<'a>(
        e: &'a Core,
        tail_fn: Option<&str>,
        pair_con: &HashMap<String, (String, usize)>,
        arities: &HashMap<&str, usize>,
        w: &Workers,
        strict_map: &Workers,
        unboxed: &UnboxedCons,
        whnf: &mut crate::fx::FxHashSet<&'a str>,
        shadowed: &mut HashMap<&'a str, usize>,
        unpack_callers: &mut HashMap<String, usize>,
        non_unpack_callers: &mut HashMap<String, usize>,
        field_numeric_use: &mut HashMap<String, Vec<bool>>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::Case(scrut, binder, alts) => {
                let mut flat_alts: Option<Vec<Alt>> = None;
                let mut handled = false;
                if let Core::App(..) = &**scrut {
                    let (f, args) = spine(scrut);
                    if let Core::Var(g) = f {
                        if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 {
                            if let Some((con, arity)) = pair_con.get(g.as_str()) {
                                if can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf) {
                                    flat_alts = flatten_case_alts(scrut, binder, alts);
                                    let eff_alts: &[Alt] = flat_alts.as_deref().unwrap_or(alts);
                                    if !alts_free_mention(eff_alts, binder) {
                                        let mut matching = None;
                                        for a in eff_alts {
                                            match a {
                                                Alt::Con(c, vars, rhs) if c == con && vars.len() == *arity => {
                                                    matching = Some((vars, rhs));
                                                    break;
                                                }
                                                Alt::Default(_) => break,
                                                _ => {}
                                            }
                                        }
                                        let others_ok = eff_alts.iter().all(|a| match a {
                                            Alt::Con(c, vars, _) if c == con && vars.len() == *arity => true,
                                            Alt::Con(c, _, _) if c != con => true,
                                            Alt::Default(_) => true,
                                            _ => false,
                                        });
                                        if let Some((vars, rhs)) = matching.filter(|_| others_ok) {
                                            handled = true;
                                            *unpack_callers.entry(g.clone()).or_default() += 1;
                                            let entry = field_numeric_use
                                                .entry(g.clone())
                                                .or_insert_with(|| vec![false; *arity]);
                                            for i in 0..*arity {
                                                if vars[i + 1..].iter().all(|v| v != &vars[i])
                                                    && numeric_use(rhs, &vars[i], unboxed)
                                                {
                                                    entry[i] = true;
                                                }
                                            }
                                            for a in args {
                                                scan_pair_calls(
                                                    a,
                                                    None,
                                                    pair_con,
                                                    arities,
                                                    w,
                                                    strict_map,
                                                    unboxed,
                                                    whnf,
                                                    shadowed,
                                                    unpack_callers,
                                                    non_unpack_callers,
                                                    field_numeric_use,
                                                );
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                if !handled {
                    scan_pair_calls(
                        scrut,
                        None,
                        pair_con,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        field_numeric_use,
                    );
                }
                let added = push_case_whnf_ref(scrut, binder, whnf);
                *shadowed.entry(binder.as_str()).or_default() += 1;
                if let Some(ref flat) = flat_alts {
                    let mut sub_whnf: crate::fx::FxHashSet<&str> = whnf.iter().copied().collect();
                    let mut sub_shadowed: HashMap<&str, usize> =
                        shadowed.iter().map(|(&k, &v)| (k, v)).collect();
                    for alt in flat {
                        match alt {
                            Alt::Con(con, vars, rhs) => {
                                for v in vars {
                                    *sub_shadowed.entry(v.as_str()).or_default() += 1;
                                }
                                let saved = push_con_alt_whnf_ref(con, vars, unboxed, &mut sub_whnf);
                                scan_pair_calls(
                                    rhs,
                                    tail_fn,
                                    pair_con,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    &mut sub_whnf,
                                    &mut sub_shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    field_numeric_use,
                                );
                                pop_con_alt_whnf_ref(saved, &mut sub_whnf);
                                for v in vars {
                                    *sub_shadowed.get_mut(v.as_str()).unwrap() -= 1;
                                }
                            }
                            Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                scan_pair_calls(
                                    rhs,
                                    tail_fn,
                                    pair_con,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    &mut sub_whnf,
                                    &mut sub_shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    field_numeric_use,
                                );
                            }
                        }
                    }
                } else {
                    for alt in alts {
                        match alt {
                            Alt::Con(con, vars, rhs) => {
                                for v in vars {
                                    *shadowed.entry(v.as_str()).or_default() += 1;
                                }
                                let saved = push_con_alt_whnf_ref(con, vars, unboxed, whnf);
                                scan_pair_calls(
                                    rhs,
                                    tail_fn,
                                    pair_con,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    whnf,
                                    shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    field_numeric_use,
                                );
                                pop_con_alt_whnf_ref(saved, whnf);
                                for v in vars {
                                    *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                                }
                            }
                            Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                scan_pair_calls(
                                    rhs,
                                    tail_fn,
                                    pair_con,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    whnf,
                                    shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    field_numeric_use,
                                );
                            }
                        }
                    }
                }
                *shadowed.get_mut(binder.as_str()).unwrap() -= 1;
                pop_added_whnf_ref(added, whnf);
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 {
                        if let Some(g_con) = pair_con.get(g.as_str()) {
                            let same_tail = tail_fn
                                .and_then(|tf| pair_con.get(tf))
                                .is_some_and(|tf_con| tf_con == g_con)
                                && can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf);
                            if !same_tail {
                                *non_unpack_callers.entry(g.clone()).or_default() += 1;
                            }
                        }
                    }
                } else {
                    scan_pair_calls(
                        f,
                        None,
                        pair_con,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        field_numeric_use,
                    );
                }
                for a in args {
                    scan_pair_calls(
                        a,
                        None,
                        pair_con,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        field_numeric_use,
                    );
                }
            }
            Core::Lam(p, body) => {
                *shadowed.entry(p.as_str()).or_default() += 1;
                let removed = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                scan_pair_calls(
                    body,
                    None,
                    pair_con,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    field_numeric_use,
                );
                pop_removed_whnf_ref(removed, whnf);
                *shadowed.get_mut(p.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                let is_j = is_join(bs, body);
                for (n, _) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                }
                let removed = push_shadow_whnf_ref(bs.iter().map(|(n, _)| n.as_str()), whnf);
                for (_, rhs) in bs {
                    if is_j {
                        let mut cur = rhs;
                        let mut params = Vec::new();
                        while let Core::Lam(p, inner) = cur {
                            params.push(p.as_str());
                            *shadowed.entry(p.as_str()).or_default() += 1;
                            cur = inner;
                        }
                        let prem = push_shadow_whnf_ref(params.iter().copied(), whnf);
                        scan_pair_calls(
                            cur,
                            tail_fn,
                            pair_con,
                            arities,
                            w,
                            strict_map,
                            unboxed,
                            whnf,
                            shadowed,
                            unpack_callers,
                            non_unpack_callers,
                            field_numeric_use,
                        );
                        pop_removed_whnf_ref(prem, whnf);
                        for p in params {
                            *shadowed.get_mut(p).unwrap() -= 1;
                        }
                    } else {
                        scan_pair_calls(
                            rhs,
                            None,
                            pair_con,
                            arities,
                            w,
                            strict_map,
                            unboxed,
                            whnf,
                            shadowed,
                            unpack_callers,
                            non_unpack_callers,
                            field_numeric_use,
                        );
                    }
                }
                scan_pair_calls(
                    body,
                    tail_fn,
                    pair_con,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    field_numeric_use,
                );
                pop_removed_whnf_ref(removed, whnf);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                scan_pair_calls(
                    &args[0],
                    None,
                    pair_con,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    field_numeric_use,
                );
                let inserted = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                scan_pair_calls(
                    &args[1],
                    tail_fn,
                    pair_con,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    field_numeric_use,
                );
                if inserted {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                scan_pair_calls(
                    &args[0],
                    tail_fn,
                    pair_con,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    field_numeric_use,
                );
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_pair_calls(
                        a,
                        None,
                        pair_con,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        field_numeric_use,
                    );
                }
            }
        }
    }

    let call_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut l_unpack: HashMap<String, usize> = HashMap::default();
        let mut l_non_unpack: HashMap<String, usize> = HashMap::default();
        let mut l_field_num: HashMap<String, Vec<bool>> = HashMap::default();
        let mut whnf = crate::fx::FxHashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut params = Vec::new();
        for b in chunk {
            whnf.clear();
            shadowed.clear();
            params.clear();
            let mut cur = &b.body;
            while let Core::Lam(p, inner) = cur {
                params.push(p.as_str());
                *shadowed.entry(p.as_str()).or_default() += 1;
                cur = inner;
            }
            init_param_whnf(&b.name, &params, w.get(&b.name).map(Vec::as_slice), whnf_params, &mut whnf);
            let tf = pair_con.contains_key(&b.name).then_some(b.name.as_str());
            scan_pair_calls(
                cur,
                tf,
                &pair_con,
                &arities,
                w,
                strict_map,
                unboxed,
                &mut whnf,
                &mut shadowed,
                &mut l_unpack,
                &mut l_non_unpack,
                &mut l_field_num,
            );
        }
        (l_unpack, l_non_unpack, l_field_num)
    });
    for (lu, lnu, lfn) in call_parts {
        for (k, v) in lu {
            *unpack_callers.entry(k).or_default() += v;
        }
        for (k, v) in lnu {
            *non_unpack_callers.entry(k).or_default() += v;
        }
        for (k, v) in lfn {
            let entry = field_numeric_use.entry(k).or_insert_with(|| vec![false; v.len()]);
            for (dst, src) in entry.iter_mut().zip(v) {
                *dst |= src;
            }
        }
    }

    // Drop existing raw-parameter workers whose non-unpacking callers outnumber unpacking
    // callers (for `UnboxedCon`s like `Data.Text.Unsafe.Iter`, keep `TupleRet` whenever
    // unpacking callers are at least as common as non-unpacking callers), and keep only
    // functions reachable from an unpacking caller via tail calls.
    pair_con.retain(|f, (con, _)| {
        if !w.contains_key(f) {
            return true;
        }
        let non_unpack = non_unpack_callers.get(f).copied().unwrap_or(0);
        if non_unpack == 0 {
            return true;
        }
        let unpack = unpack_callers.get(f).copied().unwrap_or(0);
        if unboxed.contains_key(con.as_str()) {
            unpack > 0 && unpack >= non_unpack
        } else {
            unpack > non_unpack
        }
    });
    loop {
        let before = pair_con.len();
        let valid: crate::fx::FxHashSet<String> = pair_con.keys().cloned().collect();
        pair_con.retain(|f, _| {
            fn_exits[f].iter().all(|ex| match ex {
                PairExit::Con(..) => true,
                PairExit::Call(g) => valid.contains(g),
            })
        });
        if pair_con.len() == before {
            break;
        }
    }
    let mut reachable: crate::fx::FxHashSet<String> = unpack_callers
        .into_keys()
        .filter(|f| pair_con.contains_key(f))
        .collect();
    loop {
        let mut added = Vec::new();
        for f in &reachable {
            for ex in &fn_exits[f] {
                if let PairExit::Call(g) = ex {
                    if pair_con.contains_key(g) && !reachable.contains(g) {
                        added.push(g.clone());
                    }
                }
            }
        }
        if added.is_empty() {
            break;
        }
        reachable.extend(added);
    }
    pair_con.retain(|f, _| reachable.contains(f));
    if pair_con.is_empty() {
        return HashMap::default();
    }

    // Propagate callers' numeric field uses forward along tail calls.
    loop {
        let mut changed = false;
        for (f, (_, arity)) in &pair_con {
            let Some(f_use) = field_numeric_use.get(f).cloned() else {
                continue;
            };
            if !f_use.iter().any(|&b| b) {
                continue;
            }
            for ex in &fn_exits[f] {
                if let PairExit::Call(g) = ex {
                    if pair_con.contains_key(g) {
                        let gu = field_numeric_use
                            .entry(g.clone())
                            .or_insert_with(|| vec![false; *arity]);
                        for i in 0..*arity {
                            if f_use[i] && !gu[i] {
                                gu[i] = true;
                                changed = true;
                            }
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    // Infer raw field kinds for `Builtin.(,)` pair workers (both monomorphic top-level functions
    // and lambda-lifted workers whose every non-recursive exit produces a consistent raw kind).
    fn infer_field_kind(
        e: &Core,
        field_idx: usize,
        monomorphic: bool,
        whnf: &crate::fx::FxHashSet<String>,
        var_kind: &HashMap<String, u8>,
        self_pair_vars: &HashMap<String, usize>,
        raw_rets: &HashMap<String, u8>,
    ) -> Option<u8> {
        if let Core::Var(v) = e {
            if self_pair_vars.get(v.as_str()) == Some(&field_idx) {
                return Some(0);
            }
        }
        if !is_whnf_expr(e, whnf) {
            return None;
        }
        match e {
            Core::Lit(Lit::Int(_)) => Some(NUM_INT),
            Core::Lit(Lit::Char(_)) => Some(NUM_CHAR),
            Core::Lit(Lit::Double(_)) => Some(NUM_DOUBLE),
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                infer_field_kind(&args[0], field_idx, monomorphic, whnf, var_kind, self_pair_vars, raw_rets)
            }
            Core::Prim(p, _) => raw_prim_result_kind(p),
            Core::Var(v) => match var_kind.get(v.as_str()).copied().unwrap_or(0) {
                0 if !monomorphic => None,
                k => Some(k),
            },
            _ => None,
        }
    }

    fn let_rhs_kind(e: &Core) -> u8 {
        match e {
            Core::Lit(Lit::Int(_)) => NUM_INT,
            Core::Lit(Lit::Char(_)) => NUM_CHAR,
            Core::Lit(Lit::Double(_)) => NUM_DOUBLE,
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                let_rhs_kind(&args[0])
            }
            Core::Prim(p, _) => prim_numeric_result_kind(p).unwrap_or(0),
            _ => 0,
        }
    }

    fn scrut_kind(
        s: &Core,
        var_kind: &HashMap<String, u8>,
        raw_rets: &HashMap<String, u8>,
    ) -> u8 {
        match s {
            Core::Lit(Lit::Int(_)) => NUM_INT,
            Core::Lit(Lit::Char(_)) => NUM_CHAR,
            Core::Lit(Lit::Double(_)) => NUM_DOUBLE,
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                scrut_kind(&args[0], var_kind, raw_rets)
            }
            Core::Prim(p, _) => prim_numeric_result_kind(p).unwrap_or(0),
            Core::Var(v) => var_kind.get(v.as_str()).copied().unwrap_or(0),
            Core::App(..) => {
                let (f, _) = spine(s);
                match f {
                    Core::Var(g) => raw_rets.get(g.as_str()).copied().unwrap_or(0),
                    _ => 0,
                }
            }
            _ => 0,
        }
    }

    #[derive(Clone, Copy)]
    enum FieldAcc {
        Unknown,
        Kind(u8),
        Invalid,
    }
    impl FieldAcc {
        fn merge(&mut self, k: Option<u8>) {
            match (*self, k) {
                (FieldAcc::Invalid, _) | (_, None) => *self = FieldAcc::Invalid,
                (cur, Some(0)) => *self = cur,
                (FieldAcc::Unknown, Some(k)) => *self = FieldAcc::Kind(k),
                (FieldAcc::Kind(k0), Some(k1)) if k0 == k1 => {}
                (FieldAcc::Kind(_), Some(_)) => *self = FieldAcc::Invalid,
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn scan_field_kinds(
        e: &Core,
        target_con: &str,
        self_fn: Option<(&str, usize)>,
        monomorphic: bool,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        whnf: &mut crate::fx::FxHashSet<String>,
        var_kind: &mut HashMap<String, u8>,
        self_pair_vars: &mut HashMap<String, usize>,
        raw_rets: &HashMap<String, u8>,
        acc: &mut [FieldAcc],
    ) {
        match e {
            Core::Con(con, args) if con == target_con && args.len() == acc.len() => {
                for (i, a) in args.iter().enumerate() {
                    acc[i].merge(infer_field_kind(
                        a,
                        i,
                        monomorphic,
                        whnf,
                        var_kind,
                        self_pair_vars,
                        raw_rets,
                    ));
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let inserted = matches!(&args[0], Core::Var(v) if !whnf.contains(v.as_str()) && whnf.insert(v.clone()));
                scan_field_kinds(
                    &args[1],
                    target_con,
                    self_fn,
                    monomorphic,
                    numeric,
                    unboxed,
                    whnf,
                    var_kind,
                    self_pair_vars,
                    raw_rets,
                    acc,
                );
                if inserted {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                scan_field_kinds(
                    &args[0],
                    target_con,
                    self_fn,
                    monomorphic,
                    numeric,
                    unboxed,
                    whnf,
                    var_kind,
                    self_pair_vars,
                    raw_rets,
                    acc,
                );
            }
            Core::Let(bs, body) => {
                if is_join(bs, body) {
                    let mut cur = &bs[0].1;
                    let mut params = Vec::new();
                    let mut saved_k = Vec::new();
                    let mut saved_sp = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        saved_k.push((p.clone(), var_kind.remove(p.as_str())));
                        saved_sp.push((p.clone(), self_pair_vars.remove(p.as_str())));
                        cur = inner;
                    }
                    let join_self_fn = self_fn.filter(|(sf, _)| !params.contains(sf));
                    let removed = push_shadow_whnf(params, whnf);
                    scan_field_kinds(
                        cur,
                        target_con,
                        join_self_fn,
                        monomorphic,
                        numeric,
                        unboxed,
                        whnf,
                        var_kind,
                        self_pair_vars,
                        raw_rets,
                        acc,
                    );
                    pop_removed_whnf(removed, whnf);
                    for (p, old) in saved_k.into_iter().rev() {
                        match old {
                            Some(k) => {
                                var_kind.insert(p, k);
                            }
                            None => {
                                var_kind.remove(p.as_str());
                            }
                        }
                    }
                    for (p, old) in saved_sp.into_iter().rev() {
                        match old {
                            Some(idx) => {
                                self_pair_vars.insert(p, idx);
                            }
                            None => {
                                self_pair_vars.remove(p.as_str());
                            }
                        }
                    }
                }
                let mut saved_k = Vec::new();
                let mut saved_sp = Vec::new();
                for (n, rhs) in bs {
                    saved_sp.push((n.clone(), self_pair_vars.remove(n.as_str())));
                    let k = if !free_mentions(rhs, n) { let_rhs_kind(rhs) } else { 0 };
                    let old = if k != 0 {
                        var_kind.insert(n.clone(), k)
                    } else {
                        var_kind.remove(n.as_str())
                    };
                    saved_k.push((n.clone(), old));
                }
                let body_self_fn = self_fn.filter(|(sf, _)| !bs.iter().any(|(n, _)| n == sf));
                let removed = push_shadow_whnf(bs.iter().map(|(n, _)| n.as_str()), whnf);
                scan_field_kinds(
                    body,
                    target_con,
                    body_self_fn,
                    monomorphic,
                    numeric,
                    unboxed,
                    whnf,
                    var_kind,
                    self_pair_vars,
                    raw_rets,
                    acc,
                );
                pop_removed_whnf(removed, whnf);
                for (n, old) in saved_k.into_iter().rev() {
                    match old {
                        Some(k) => {
                            var_kind.insert(n, k);
                        }
                        None => {
                            var_kind.remove(n.as_str());
                        }
                    }
                }
                for (n, old) in saved_sp.into_iter().rev() {
                    match old {
                        Some(idx) => {
                            self_pair_vars.insert(n, idx);
                        }
                        None => {
                            self_pair_vars.remove(n.as_str());
                        }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                let sk = scrut_kind(s, var_kind, raw_rets);
                let s_self_pair = match s.as_ref() {
                    Core::Var(v) => self_pair_vars.get(v.as_str()).copied(),
                    _ => None,
                };
                let is_self_call = if let Some((sf, arity)) = self_fn {
                    let (head, args) = spine(s);
                    matches!(head, Core::Var(g) if g == sf) && args.len() == arity
                } else {
                    false
                };
                let added = push_case_whnf(s, b, whnf);
                let prev_b = if sk != 0 {
                    var_kind.insert(b.clone(), sk)
                } else {
                    var_kind.remove(b.as_str())
                };
                let prev_sp_b = if let Some(idx) = s_self_pair {
                    self_pair_vars.insert(b.clone(), idx)
                } else {
                    self_pair_vars.remove(b.as_str())
                };
                let alt_self_fn = self_fn.filter(|(sf, _)| b != sf);
                let flat_alts = flatten_case_alts(s, b, alts);
                let eff_alts: &[Alt] = flat_alts.as_deref().unwrap_or(alts);
                for a in eff_alts {
                    match a {
                        Alt::Con(con, vars, rhs) => {
                            let con_params =
                                numeric.params.get(con.as_str()).filter(|np| np.len() == vars.len());
                            let bind_self_pair = is_self_call && con == target_con && vars.len() == acc.len();
                            let mut saved_k = Vec::new();
                            let mut saved_sp = Vec::new();
                            for (i, v) in vars.iter().enumerate() {
                                let k = con_params.and_then(|np| np.get(i).copied()).unwrap_or(0);
                                let old_k = if k != 0 {
                                    var_kind.insert(v.clone(), k)
                                } else {
                                    var_kind.remove(v.as_str())
                                };
                                saved_k.push((v.clone(), old_k));
                                let old_sp = if bind_self_pair {
                                    self_pair_vars.insert(v.clone(), i)
                                } else {
                                    self_pair_vars.remove(v.as_str())
                                };
                                saved_sp.push((v.clone(), old_sp));
                            }
                            let con_self_fn =
                                alt_self_fn.filter(|(sf, _)| !vars.iter().any(|v| v == sf));
                            let saved_whnf = push_con_alt_whnf(con, vars, unboxed, whnf);
                            scan_field_kinds(
                                rhs,
                                target_con,
                                con_self_fn,
                                monomorphic,
                                numeric,
                                unboxed,
                                whnf,
                                var_kind,
                                self_pair_vars,
                                raw_rets,
                                acc,
                            );
                            pop_con_alt_whnf(saved_whnf, whnf);
                            for (v, old) in saved_k.into_iter().rev() {
                                match old {
                                    Some(k) => {
                                        var_kind.insert(v, k);
                                    }
                                    None => {
                                        var_kind.remove(v.as_str());
                                    }
                                }
                            }
                            for (v, old) in saved_sp.into_iter().rev() {
                                match old {
                                    Some(idx) => {
                                        self_pair_vars.insert(v, idx);
                                    }
                                    None => {
                                        self_pair_vars.remove(v.as_str());
                                    }
                                }
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            scan_field_kinds(
                                rhs,
                                target_con,
                                alt_self_fn,
                                monomorphic,
                                numeric,
                                unboxed,
                                whnf,
                                var_kind,
                                self_pair_vars,
                                raw_rets,
                                acc,
                            );
                        }
                    }
                }
                match prev_b {
                    Some(k) => {
                        var_kind.insert(b.clone(), k);
                    }
                    None => {
                        var_kind.remove(b.as_str());
                    }
                }
                match prev_sp_b {
                    Some(idx) => {
                        self_pair_vars.insert(b.clone(), idx);
                    }
                    None => {
                        self_pair_vars.remove(b.as_str());
                    }
                }
                pop_added_whnf(added, whnf);
            }
            _ => {}
        }
    }

    let mut raw_fields: HashMap<String, Vec<u8>> = HashMap::default();
    for (f, (con, arity)) in &pair_con {
        let arity = *arity;
        let mut r = vec![0u8; arity];
        if let Some(layout) = unboxed.get(con.as_str()).filter(|l| l.arity == arity) {
            r = layout.field_kinds[..arity].to_vec();
        } else if let Some(used_num) = field_numeric_use.get(f).filter(|u| u.iter().any(|&b| b)) {
            let monomorphic = numeric.monomorphic_ret.contains(f);
            let (body, params) = &bodies[f.as_str()];
            let mut whnf = crate::fx::FxHashSet::default();
            let mut var_kind = HashMap::default();
            let mut self_pair_vars = HashMap::default();
            if let Some(raw) = w.get(f) {
                let pkinds = numeric.params.get(f);
                for (i, (p, &is_r)) in params.iter().zip(raw).enumerate() {
                    if is_r {
                        if let Some(k) = pkinds.and_then(|ks| ks.get(i).copied()).filter(|&k| k != 0) {
                            var_kind.insert((*p).to_string(), k);
                        } else {
                            var_kind.remove(*p);
                        }
                    } else {
                        var_kind.remove(*p);
                    }
                }
            }
            init_param_whnf(f, params, w.get(f).map(Vec::as_slice), whnf_params, &mut whnf);
            let self_fn = (!params.contains(&f.as_str())).then_some((f.as_str(), params.len()));
            let mut acc = vec![FieldAcc::Unknown; arity];
            scan_field_kinds(
                body,
                con,
                self_fn,
                monomorphic,
                numeric,
                unboxed,
                &mut whnf,
                &mut var_kind,
                &mut self_pair_vars,
                raw_rets,
                &mut acc,
            );
            for i in 0..arity {
                if used_num[i] {
                    if let FieldAcc::Kind(k) = acc[i] {
                        r[i] = k;
                    }
                }
            }
        }
        raw_fields.insert(f.clone(), r);
    }

    // Enforce identical raw-field conventions across peer tail calls.
    loop {
        let mut changed = false;
        for f in pair_con.keys() {
            let rf = raw_fields[f].clone();
            for ex in &fn_exits[f] {
                if let PairExit::Call(g) = ex {
                    let rg = raw_fields[g].clone();
                    for i in 0..rf.len() {
                        if rf[i] != rg[i] {
                            if rf[i] != 0 {
                                raw_fields.get_mut(f).unwrap()[i] = 0;
                                changed = true;
                            }
                            if rg[i] != 0 {
                                raw_fields.get_mut(g).unwrap()[i] = 0;
                                changed = true;
                            }
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    pair_con
        .into_iter()
        .map(|(f, (con, _))| {
            let raw = raw_fields.remove(&f).unwrap();
            (f, TupleRet { con, raw })
        })
        .collect()
}

fn peel_identity(mut e: &Core) -> &Core {
    while let Core::Prim(p, args) = e {
        if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 {
            e = &args[0];
        } else {
            break;
        }
    }
    e
}

/// Recognizes `Core::Let(bs, Con(con, [Var(v)]))` where `bs[idx]` is `(v, Con(ic, iargs))` with
/// `2..=MAX_SUM_FIELDS` fields, `v` is uniquely bound in `bs`, and `v` is not free in any RHS of `bs`.
fn peel_let_nested_con<'a>(
    bs: &'a [(String, Core)],
    body: &'a Core,
) -> Option<(&'a str, &'a str, &'a [Core], usize)> {
    let Core::Con(con, args) = peel_identity(body) else { return None };
    if args.len() != 1 {
        return None;
    }
    let Core::Var(v) = peel_identity(&args[0]) else { return None };
    let mut found = None;
    for (idx, (n, _)) in bs.iter().enumerate() {
        if n == v {
            if found.is_some() {
                return None;
            }
            found = Some(idx);
        }
    }
    let idx = found?;
    let Core::Con(ic, iargs) = peel_identity(&bs[idx].1) else { return None };
    if !(2..=MAX_SUM_FIELDS).contains(&iargs.len()) {
        return None;
    }
    if bs.iter().any(|(_, r)| free_mentions(r, v)) {
        return None;
    }
    Some((con.as_str(), ic.as_str(), iargs.as_slice(), idx))
}

enum ArgInnerCon<'a> {
    Direct(&'a str, &'a [Core]),
    Let(&'a [(String, Core)], &'a str, &'a [Core], Option<usize>),
    Caf(&'a str, &'a [Core]),
}

impl<'a> ArgInnerCon<'a> {
    fn con_arity(&self) -> (&'a str, usize) {
        match self {
            ArgInnerCon::Direct(ic, iargs)
            | ArgInnerCon::Let(_, ic, iargs, _)
            | ArgInnerCon::Caf(ic, iargs) => (*ic, iargs.len()),
        }
    }
}

/// Extracts a 1-level nested 2..=3-field product constructor from the single argument of a 1-arg
/// sum variant constructor (direct `Core::Con`, `Core::Let`-wrapped `Core::Con`, or static CAF).
fn extract_arg_inner_con<'a>(
    arg: &'a Core,
    caf_cons: &'a HashMap<String, CafCon>,
    is_unshadowed: impl Fn(&str) -> bool,
) -> Option<ArgInnerCon<'a>> {
    match peel_identity(arg) {
        Core::Con(ic, iargs) if (2..=MAX_SUM_FIELDS).contains(&iargs.len()) => {
            Some(ArgInnerCon::Direct(ic.as_str(), iargs.as_slice()))
        }
        Core::Let(bs, inner_body) if !is_join(bs, inner_body) => match peel_identity(inner_body) {
            Core::Con(ic, iargs) if (2..=MAX_SUM_FIELDS).contains(&iargs.len()) => {
                Some(ArgInnerCon::Let(bs.as_slice(), ic.as_str(), iargs.as_slice(), None))
            }
            Core::Var(v) => {
                let mut found = None;
                for (idx, (n, _)) in bs.iter().enumerate() {
                    if n == v {
                        if found.is_some() {
                            return None;
                        }
                        found = Some(idx);
                    }
                }
                let idx = found?;
                let Core::Con(ic, iargs) = peel_identity(&bs[idx].1) else { return None };
                if !(2..=MAX_SUM_FIELDS).contains(&iargs.len())
                    || bs.iter().any(|(_, r)| free_mentions(r, v))
                {
                    return None;
                }
                Some(ArgInnerCon::Let(bs.as_slice(), ic.as_str(), iargs.as_slice(), Some(idx)))
            }
            _ => None,
        },
        Core::Var(g) if is_unshadowed(g.as_str()) => {
            let caf = caf_cons.get(g.as_str())?;
            if (2..=MAX_SUM_FIELDS).contains(&caf.args.len()) {
                Some(ArgInnerCon::Caf(caf.con.as_str(), caf.args.as_slice()))
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Checks whether an inner `Case` on `outer_var` immediately destructures it as `(ic, iar)`
/// without escaping `outer_var` or `inner_binder`.
fn match_inner_case<'a>(
    inner_scrut: &Core,
    inner_binder: &str,
    inner_eff: &'a [Alt],
    outer_var: &str,
    ic: &str,
    iar: usize,
) -> Option<(&'a [String], &'a Core)> {
    let Core::Var(sv) = peel_identity(inner_scrut) else { return None };
    if sv != outer_var || alts_free_mention(inner_eff, inner_binder) {
        return None;
    }
    let mut matching = None;
    for a in inner_eff {
        match a {
            Alt::Con(c, ivars, irhs) if c == ic && ivars.len() == iar => {
                matching = Some((ivars.as_slice(), irhs));
                break;
            }
            Alt::Default(_) => break,
            _ => {}
        }
    }
    let others_ok = inner_eff.iter().all(|a| match a {
        Alt::Con(c, ivars, _) if c == ic && ivars.len() == iar => true,
        Alt::Con(c, _, _) if c != ic => true,
        Alt::Default(_) => true,
        _ => false,
    });
    let (ivars, irhs) = matching.filter(|_| others_ok)?;
    if inner_binder != outer_var
        && !ivars.iter().any(|v| v == outer_var)
        && free_mentions(irhs, outer_var)
    {
        return None;
    }
    Some((ivars, irhs))
}

/// Builds a map of top-level zero-arity CAF bindings whose RHS is a static/shared constructor
/// application (including simple `Core::Var` alias chains and 1-level static nested products).
fn build_caf_cons(binds: &[TopBind]) -> HashMap<String, CafCon> {
    let global_names: HashSet<&str> = binds.iter().map(|b| b.name.as_str()).collect();
    let is_static_caf_arg = |a: &Core| -> bool {
        match peel_identity(a) {
            Core::Var(g) => global_names.contains(g.as_str()),
            Core::Lit(Lit::Int(_) | Lit::Double(_) | Lit::Char(_) | Lit::Addr(_)) => true,
            Core::Lit(Lit::Integer(s)) => s.parse::<i64>().is_ok(),
            Core::Lit(Lit::Str(s)) => s.len() <= MAX_STATIC_STR_LEN,
            Core::Con(_, sub) => sub.is_empty(),
            _ => false,
        }
    };

    let mut caf_cons: HashMap<String, CafCon> = HashMap::default();
    let mut var_alias: HashMap<&str, &str> = HashMap::default();
    for b in binds {
        match peel_identity(&b.body) {
            Core::Con(con, args) => {
                if args.len() <= MAX_SUM_FIELDS && args.iter().all(is_static_caf_arg) {
                    caf_cons.insert(
                        b.name.clone(),
                        CafCon { con: con.clone(), args: args.clone(), inner_con: None },
                    );
                } else if args.len() == 1 {
                    if let Core::Con(ic, iargs) = peel_identity(&args[0]) {
                        if (2..=MAX_SUM_FIELDS).contains(&iargs.len())
                            && iargs.iter().all(is_static_caf_arg)
                        {
                            caf_cons.insert(
                                b.name.clone(),
                                CafCon {
                                    con: con.clone(),
                                    args: args.clone(),
                                    inner_con: Some((ic.clone(), iargs.clone())),
                                },
                            );
                        }
                    }
                }
            }
            Core::Var(target) => {
                var_alias.insert(b.name.as_str(), target.as_str());
            }
            _ => {}
        }
    }

    // Resolve acyclic simple `Core::Var` alias chains.
    for (&name, &first_target) in &var_alias {
        if caf_cons.contains_key(name) {
            continue;
        }
        let mut cur = first_target;
        for _ in 0..16 {
            if let Some(cc) = caf_cons.get(cur).cloned() {
                caf_cons.insert(name.to_string(), cc);
                break;
            }
            let Some(&next) = var_alias.get(cur) else { break };
            if next == name || next == cur {
                break;
            }
            cur = next;
        }
    }

    // Populate 1-level `inner_con` when a 1-arg static CAF wraps another 2..=3-arg static CAF.
    let inner_updates: Vec<(String, (String, Vec<Core>))> = caf_cons
        .iter()
        .filter_map(|(name, cc)| {
            if cc.inner_con.is_none() && cc.args.len() == 1 {
                if let Core::Var(g) = peel_identity(&cc.args[0]) {
                    if let Some(inner) = caf_cons.get(g.as_str()) {
                        if (2..=MAX_SUM_FIELDS).contains(&inner.args.len())
                            && inner.args.iter().all(is_static_caf_arg)
                        {
                            return Some((name.clone(), (inner.con.clone(), inner.args.clone())));
                        }
                    }
                }
            }
            None
        })
        .collect();
    for (name, ic) in inner_updates {
        if let Some(cc) = caf_cons.get_mut(&name) {
            cc.inner_con = Some(ic);
        }
    }

    caf_cons
}

/// Workers that return a 2..=4-variant sum constructor unboxed in `(%r14 = tag, %rax, %rdx, %rcx)`
/// instead of allocating the sum constructor (and optionally a 1-level nested 2..=3-field product
/// such as `Right (v, rest)` or `Just (x, s)`) on the heap. Mutually exclusive with `raw_returns`
/// and `tuple_returns`.
fn sum_returns(
    binds: &[TopBind],
    w: &Workers,
    strict_map: &Workers,
    raw_rets: &HashMap<String, u8>,
    pair_rets: &HashMap<String, TupleRet>,
    numeric: &NumericParams,
    unboxed: &UnboxedCons,
    caf_cons: &HashMap<String, CafCon>,
    whnf_params: &HashMap<String, Vec<bool>>,
) -> HashMap<String, SumRet> {
    if std::env::var_os("HSC_NO_SUM_RET").is_some() {
        return HashMap::default();
    }
    let mut arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut all_arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bodies: HashMap<&str, (&Core, Vec<&str>)> = crate::fx::map_with_capacity(binds.len());
    for b in binds {
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        if !params.is_empty() {
            all_arities.insert(b.name.as_str(), params.len());
        }
        if raw_rets.contains_key(&b.name) || pair_rets.contains_key(&b.name) {
            continue;
        }
        if params.is_empty() {
            continue;
        }
        arities.insert(b.name.as_str(), params.len());
        bodies.insert(b.name.as_str(), (cur, params));
    }

    #[derive(Clone, Debug, PartialEq, Eq)]
    enum InnerState {
        Flat(String, usize),
        Boxed,
    }
    impl InnerState {
        fn merge(&mut self, other: &InnerState) -> bool {
            match (&*self, other) {
                (InnerState::Flat(c1, a1), InnerState::Flat(c2, a2)) if c1 == c2 && a1 == a2 => false,
                (InnerState::Boxed, _) => false,
                _ => {
                    *self = InnerState::Boxed;
                    true
                }
            }
        }
    }

    #[derive(Clone, Debug, PartialEq, Eq)]
    struct CandVariant {
        con: String,
        arity: usize,
        inner: InnerState,
    }

    enum SumExit {
        Con {
            con: String,
            arity: usize,
            inner: InnerState,
        },
        Call(String),
    }

    #[allow(clippy::too_many_arguments)]
    fn collect_sum_exits<'a>(
        e: &'a Core,
        arities: &HashMap<&str, usize>,
        w: &Workers,
        strict_map: &Workers,
        unboxed: &UnboxedCons,
        caf_cons: &HashMap<String, CafCon>,
        whnf: &mut crate::fx::FxHashSet<&'a str>,
        shadowed: &mut HashMap<&'a str, usize>,
        joins: &mut HashMap<&'a str, usize>,
        out: &mut Vec<SumExit>,
    ) -> bool {
        match e {
            Core::Fail(_) => true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
            Core::Var(v) if joins.get(v.as_str()).is_some_and(|&ar| ar == 0) => true,
            Core::Var(v) if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 => {
                if let Some(caf) = caf_cons.get(v.as_str()) {
                    let inner = match &caf.inner_con {
                        Some((ic, ia)) if !unboxed.contains_key(caf.con.as_str()) => {
                            InnerState::Flat(ic.clone(), ia.len())
                        }
                        _ => InnerState::Boxed,
                    };
                    out.push(SumExit::Con { con: caf.con.clone(), arity: caf.args.len(), inner });
                    true
                } else {
                    false
                }
            }
            Core::Con(con, args) if args.len() <= MAX_SUM_FIELDS => {
                let inner = if args.len() == 1 && !unboxed.contains_key(con.as_str()) {
                    match extract_arg_inner_con(&args[0], caf_cons, |g| {
                        shadowed.get(g).copied().unwrap_or(0) == 0
                    }) {
                        Some(found) => {
                            let (ic, iar) = found.con_arity();
                            InnerState::Flat(ic.to_string(), iar)
                        }
                        None => InnerState::Boxed,
                    }
                } else {
                    InnerState::Boxed
                };
                out.push(SumExit::Con { con: con.clone(), arity: args.len(), inner });
                true
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                match f {
                    Core::Fail(_) => true,
                    Core::Prim(p, pa) if p == "raise#" && pa.len() == 1 => true,
                    Core::Var(g) if joins.get(g.as_str()).is_some_and(|&ar| ar == args.len()) => true,
                    Core::Var(g) if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 => {
                        if is_diverging_call(g.as_str(), args.len()) {
                            true
                        } else if arities.get(g.as_str()).is_some_and(|&ar| ar == args.len())
                            && can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf)
                        {
                            out.push(SumExit::Call(g.clone()));
                            true
                        } else {
                            false
                        }
                    }
                    _ => false,
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                if let Core::Var(v) = &args[0] {
                    let inserted = whnf.insert(v.as_str());
                    let ok = collect_sum_exits(
                        &args[1], arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                    );
                    if inserted {
                        whnf.remove(v.as_str());
                    }
                    ok
                } else {
                    collect_sum_exits(
                        &args[1], arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                    )
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                collect_sum_exits(
                    &args[0], arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                )
            }
            Core::Let(bs, body) => {
                if !is_join(bs, body) {
                    if let Some((con, ic, iargs, _)) = peel_let_nested_con(bs, body) {
                        let inner = if !unboxed.contains_key(con) {
                            InnerState::Flat(ic.to_string(), iargs.len())
                        } else {
                            InnerState::Boxed
                        };
                        out.push(SumExit::Con { con: con.to_string(), arity: 1, inner });
                        return true;
                    }
                }
                let join_info = if is_join(bs, body) {
                    let mut cur = &bs[0].1;
                    let mut params = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        *shadowed.entry(p.as_str()).or_default() += 1;
                        cur = inner;
                    }
                    let saved_j: Vec<(&str, Option<usize>)> =
                        params.iter().map(|&p| (p, joins.remove(p))).collect();
                    let removed = push_shadow_whnf_ref(params.iter().copied(), whnf);
                    let ok = collect_sum_exits(
                        cur, arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                    );
                    pop_removed_whnf_ref(removed, whnf);
                    for (p, prev) in saved_j.into_iter().rev() {
                        if let Some(ar) = prev {
                            joins.insert(p, ar);
                        }
                    }
                    for p in &params {
                        *shadowed.get_mut(*p).unwrap() -= 1;
                    }
                    if !ok {
                        return false;
                    }
                    Some((bs[0].0.as_str(), params.len()))
                } else {
                    None
                };
                let saved_j: Vec<(&str, Option<usize>)> =
                    bs.iter().map(|(n, _)| (n.as_str(), joins.remove(n.as_str()))).collect();
                if let Some((jname, jarity)) = join_info {
                    joins.insert(jname, jarity);
                }
                for (n, _) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                }
                let removed = push_shadow_whnf_ref(bs.iter().map(|(n, _)| n.as_str()), whnf);
                let ok = collect_sum_exits(
                    body, arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                );
                pop_removed_whnf_ref(removed, whnf);
                if let Some((jname, _)) = join_info {
                    joins.remove(jname);
                }
                for (n, prev) in saved_j.into_iter().rev() {
                    if let Some(ar) = prev {
                        joins.insert(n, ar);
                    }
                }
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
                ok
            }
            Core::Case(s, b, alts) => {
                let added = push_case_whnf_ref(s, b, whnf);
                let prev_b = joins.remove(b.as_str());
                *shadowed.entry(b.as_str()).or_default() += 1;
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(con, vars, rhs) => {
                        let saved_j: Vec<(&str, Option<usize>)> =
                            vars.iter().map(|v| (v.as_str(), joins.remove(v.as_str()))).collect();
                        for v in vars {
                            *shadowed.entry(v.as_str()).or_default() += 1;
                        }
                        let saved = push_con_alt_whnf_ref(con, vars, unboxed, whnf);
                        let ok = collect_sum_exits(
                            rhs, arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                        );
                        pop_con_alt_whnf_ref(saved, whnf);
                        for v in vars {
                            *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                        }
                        for (v, prev) in saved_j.into_iter().rev() {
                            if let Some(ar) = prev {
                                joins.insert(v, ar);
                            }
                        }
                        ok
                    }
                    Alt::Lit(_, rhs) | Alt::Default(rhs) => collect_sum_exits(
                        rhs, arities, w, strict_map, unboxed, caf_cons, whnf, shadowed, joins, out,
                    ),
                });
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                if let Some(ar) = prev_b {
                    joins.insert(b.as_str(), ar);
                }
                pop_added_whnf_ref(added, whnf);
                ok
            }
            _ => false,
        }
    }

    fn merge_variant_into(
        dst: &mut Vec<CandVariant>,
        con: &str,
        arity: usize,
        inner: &InnerState,
    ) -> Result<bool, ()> {
        if let Some(existing) = dst.iter_mut().find(|v| v.con == con) {
            if existing.arity != arity {
                return Err(());
            }
            Ok(existing.inner.merge(inner))
        } else {
            if dst.len() >= MAX_SUM_VARIANTS {
                return Err(());
            }
            dst.push(CandVariant { con: con.to_string(), arity, inner: inner.clone() });
            dst.sort_by(|a, b| a.con.cmp(&b.con));
            Ok(true)
        }
    }

    let body_entries: Vec<(&str, &Core, &[&str])> =
        bodies.iter().map(|(&name, (body, params))| (name, *body, params.as_slice())).collect();
    let exit_parts = crate::pool::par_map_chunks(&body_entries, 64, 256, |_, chunk| {
        let mut local = Vec::new();
        let mut whnf: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut joins = HashMap::default();
        for &(name, body, params) in chunk {
            whnf.clear();
            shadowed.clear();
            joins.clear();
            for &p in params {
                *shadowed.entry(p).or_default() += 1;
            }
            init_param_whnf(name, params, w.get(name).map(Vec::as_slice), whnf_params, &mut whnf);
            let mut exits = Vec::new();
            if !collect_sum_exits(
                body,
                &arities,
                w,
                strict_map,
                unboxed,
                caf_cons,
                &mut whnf,
                &mut shadowed,
                &mut joins,
                &mut exits,
            ) {
                continue;
            }
            if exits.is_empty() {
                continue;
            }
            let mut vars: Vec<CandVariant> = Vec::new();
            let mut bad = false;
            for ex in &exits {
                if let SumExit::Con { con, arity, inner } = ex {
                    if merge_variant_into(&mut vars, con, *arity, inner).is_err() {
                        bad = true;
                        break;
                    }
                }
            }
            if !bad {
                local.push((name.to_string(), exits, vars));
            }
        }
        local
    });

    let mut fn_exits: HashMap<String, Vec<SumExit>> = HashMap::default();
    let mut sum_vars: HashMap<String, Vec<CandVariant>> = HashMap::default();
    for part in exit_parts {
        for (name, exits, vars) in part {
            fn_exits.insert(name.clone(), exits);
            sum_vars.insert(name, vars);
        }
    }

    // Step 1 + 2: Directional fixed-point union (`f |= g` along `f -> g`), dropping any function
    // calling a non-candidate or exceeding `MAX_SUM_VARIANTS` / conflicting arities.
    loop {
        let mut changed = false;
        let keys: Vec<String> = sum_vars.keys().cloned().collect();
        for f in keys {
            let Some(mut fv) = sum_vars.get(&f).cloned() else { continue };
            let mut bad = false;
            for ex in &fn_exits[&f] {
                if let SumExit::Call(g) = ex {
                    let Some(gv) = sum_vars.get(g) else {
                        bad = true;
                        break;
                    };
                    for cv in gv {
                        match merge_variant_into(&mut fv, &cv.con, cv.arity, &cv.inner) {
                            Ok(true) => changed = true,
                            Ok(false) => {}
                            Err(()) => {
                                bad = true;
                                break;
                            }
                        }
                    }
                    if bad {
                        break;
                    }
                }
            }
            if bad {
                sum_vars.remove(&f);
                changed = true;
            } else {
                sum_vars.insert(f, fv);
            }
        }
        if !changed {
            break;
        }
    }

    // Step 3: Propagate caller variant sets downward to subset callees (e.g. a `{Left, Right}`
    // function tail-calling a `{Right}`-only helper), then enforce exact variant-set equality
    // across every remaining tail-call edge.
    loop {
        let mut changed = false;
        let keys: Vec<String> = sum_vars.keys().cloned().collect();
        for f in &keys {
            let Some(fv) = sum_vars.get(f).cloned() else { continue };
            if fv.len() < 2 {
                continue;
            }
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    if let Some(mut gv) = sum_vars.get(g).cloned() {
                        if gv != fv {
                            let mut ok = true;
                            let mut g_changed = false;
                            for cv in &fv {
                                match merge_variant_into(&mut gv, &cv.con, cv.arity, &cv.inner) {
                                    Ok(c) => g_changed |= c,
                                    Err(()) => {
                                        ok = false;
                                        break;
                                    }
                                }
                            }
                            if ok && g_changed {
                                sum_vars.insert(g.clone(), gv);
                                changed = true;
                            }
                        }
                    }
                }
            }
        }
        // Re-propagate upward so both ends converge on identical `InnerState` and variant sets.
        for f in &keys {
            let Some(mut fv) = sum_vars.get(f).cloned() else { continue };
            let mut bad = false;
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    let Some(gv) = sum_vars.get(g) else {
                        bad = true;
                        break;
                    };
                    for cv in gv {
                        match merge_variant_into(&mut fv, &cv.con, cv.arity, &cv.inner) {
                            Ok(true) => changed = true,
                            Ok(false) => {}
                            Err(()) => {
                                bad = true;
                                break;
                            }
                        }
                    }
                    if bad {
                        break;
                    }
                }
            }
            if bad {
                sum_vars.remove(f);
                changed = true;
            } else {
                sum_vars.insert(f.clone(), fv);
            }
        }
        if !changed {
            break;
        }
    }

    // Require 2..=MAX_SUM_VARIANTS distinct variants, at least one non-nullary variant (pure
    // nullary enums like Bool/Ordering already allocate zero heap words), and identical variant
    // layouts across every tail-call edge.
    sum_vars.retain(|_, vs| {
        (2..=MAX_SUM_VARIANTS).contains(&vs.len()) && vs.iter().any(|v| v.arity > 0)
    });
    loop {
        let before = sum_vars.len();
        let snapshot: HashMap<String, Vec<CandVariant>> = sum_vars.clone();
        sum_vars.retain(|f, fv| {
            fn_exits[f].iter().all(|ex| match ex {
                SumExit::Con { .. } => true,
                SumExit::Call(g) => snapshot.get(g) == Some(fv),
            })
        });
        if sum_vars.len() == before {
            break;
        }
    }
    if sum_vars.is_empty() {
        return HashMap::default();
    }

    // Step 4: Scan all call sites for unpacking callers, non-unpacking callers, 1-level inner-con
    // destructuring checks, and numeric uses of unpacked fields.
    let mut unpack_callers: HashMap<String, usize> = HashMap::default();
    let mut non_unpack_callers: HashMap<String, usize> = HashMap::default();
    let mut broken_inner: HashSet<(String, String)> = HashSet::default();
    let mut field_numeric_use: HashMap<(String, String), Vec<bool>> = HashMap::default();

    #[allow(clippy::too_many_arguments)]
    fn scan_sum_calls<'a>(
        e: &'a Core,
        tail_fn: Option<&str>,
        sum_vars: &HashMap<String, Vec<CandVariant>>,
        arities: &HashMap<&str, usize>,
        w: &Workers,
        strict_map: &Workers,
        unboxed: &UnboxedCons,
        whnf: &mut crate::fx::FxHashSet<&'a str>,
        shadowed: &mut HashMap<&'a str, usize>,
        unpack_callers: &mut HashMap<String, usize>,
        non_unpack_callers: &mut HashMap<String, usize>,
        broken_inner: &mut HashSet<(String, String)>,
        field_numeric_use: &mut HashMap<(String, String), Vec<bool>>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::Case(scrut, binder, alts) => {
                let mut handled = false;
                let mut flat_alts: Option<Vec<Alt>> = None;
                if let Core::App(..) = &**scrut {
                    let (f, args) = spine(scrut);
                    if let Core::Var(g) = f {
                        if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 {
                            if let Some(g_vars) = sum_vars.get(g.as_str()) {
                                if can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf) {
                                    flat_alts = flatten_case_alts(scrut, binder, alts);
                                    let eff_alts: &[Alt] = flat_alts.as_deref().unwrap_or(alts);
                                    if !alts_free_mention(eff_alts, binder) {
                                        let mut valid = true;
                                        let mut seen_tags = [false; MAX_SUM_VARIANTS];
                                        let mut matched_any = false;
                                        let mut matched_alts: Vec<(usize, &[String], &Core)> = Vec::new();
                                        for a in eff_alts {
                                            match a {
                                                Alt::Con(c, vars, rhs) => {
                                                    if let Some((tag, cv)) = g_vars.iter().enumerate().find(|(_, v)| &v.con == c) {
                                                        if vars.len() != cv.arity {
                                                            valid = false;
                                                            break;
                                                        }
                                                        if !seen_tags[tag] {
                                                            seen_tags[tag] = true;
                                                            matched_any = true;
                                                            matched_alts.push((tag, vars.as_slice(), rhs));
                                                        }
                                                    }
                                                }
                                                Alt::Default(_) => break,
                                                Alt::Lit(..) => {
                                                    valid = false;
                                                    break;
                                                }
                                            }
                                        }
                                        if valid && matched_any {
                                            handled = true;
                                            *unpack_callers.entry(g.clone()).or_default() += 1;
                                            for (tag, vars, rhs) in matched_alts {
                                                let cv = &g_vars[tag];
                                                match &cv.inner {
                                                    InnerState::Flat(ic, iar) => {
                                                        let outer_v = &vars[0];
                                                        if !free_mentions(rhs, outer_v) {
                                                            // Payload unused: compatible with flattening.
                                                        } else if let Core::Case(is, ib, ialts) = peel_identity(rhs) {
                                                            let iflat = flatten_case_alts(is, ib, ialts);
                                                            let ieff: &[Alt] = iflat.as_deref().unwrap_or(ialts);
                                                            if let Some((ivars, irhs)) =
                                                                match_inner_case(is, ib, ieff, outer_v, ic, *iar)
                                                            {
                                                                let entry = field_numeric_use
                                                                    .entry((g.clone(), cv.con.clone()))
                                                                    .or_insert_with(|| vec![false; *iar]);
                                                                for i in 0..*iar {
                                                                    if ivars[i + 1..].iter().all(|v| v != &ivars[i])
                                                                        && numeric_use(irhs, &ivars[i], unboxed)
                                                                    {
                                                                        entry[i] = true;
                                                                    }
                                                                }
                                                            } else {
                                                                broken_inner.insert((g.clone(), cv.con.clone()));
                                                            }
                                                        } else {
                                                            broken_inner.insert((g.clone(), cv.con.clone()));
                                                        }
                                                    }
                                                    InnerState::Boxed => {
                                                        if !vars.is_empty() {
                                                            let entry = field_numeric_use
                                                                .entry((g.clone(), cv.con.clone()))
                                                                .or_insert_with(|| vec![false; vars.len()]);
                                                            for i in 0..vars.len() {
                                                                if vars[i + 1..].iter().all(|v| v != &vars[i])
                                                                    && numeric_use(rhs, &vars[i], unboxed)
                                                                {
                                                                    entry[i] = true;
                                                                }
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                            for a in args {
                                                scan_sum_calls(
                                                    a,
                                                    None,
                                                    sum_vars,
                                                    arities,
                                                    w,
                                                    strict_map,
                                                    unboxed,
                                                    whnf,
                                                    shadowed,
                                                    unpack_callers,
                                                    non_unpack_callers,
                                                    broken_inner,
                                                    field_numeric_use,
                                                );
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                if !handled {
                    scan_sum_calls(
                        scrut,
                        None,
                        sum_vars,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        broken_inner,
                        field_numeric_use,
                    );
                }
                let added = push_case_whnf_ref(scrut, binder, whnf);
                *shadowed.entry(binder.as_str()).or_default() += 1;
                if let Some(ref flat) = flat_alts {
                    let mut sub_whnf: crate::fx::FxHashSet<&str> = whnf.iter().copied().collect();
                    let mut sub_shadowed: HashMap<&str, usize> = shadowed.iter().map(|(&k, &v)| (k, v)).collect();
                    for alt in flat {
                        match alt {
                            Alt::Con(con, vars, rhs) => {
                                for v in vars {
                                    *sub_shadowed.entry(v.as_str()).or_default() += 1;
                                }
                                let saved = push_con_alt_whnf_ref(con, vars, unboxed, &mut sub_whnf);
                                scan_sum_calls(
                                    rhs,
                                    tail_fn,
                                    sum_vars,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    &mut sub_whnf,
                                    &mut sub_shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    broken_inner,
                                    field_numeric_use,
                                );
                                pop_con_alt_whnf_ref(saved, &mut sub_whnf);
                                for v in vars {
                                    *sub_shadowed.get_mut(v.as_str()).unwrap() -= 1;
                                }
                            }
                            Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                scan_sum_calls(
                                    rhs,
                                    tail_fn,
                                    sum_vars,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    &mut sub_whnf,
                                    &mut sub_shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    broken_inner,
                                    field_numeric_use,
                                );
                            }
                        }
                    }
                } else {
                    for alt in alts {
                        match alt {
                            Alt::Con(con, vars, rhs) => {
                                for v in vars {
                                    *shadowed.entry(v.as_str()).or_default() += 1;
                                }
                                let saved = push_con_alt_whnf_ref(con, vars, unboxed, whnf);
                                scan_sum_calls(
                                    rhs,
                                    tail_fn,
                                    sum_vars,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    whnf,
                                    shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    broken_inner,
                                    field_numeric_use,
                                );
                                pop_con_alt_whnf_ref(saved, whnf);
                                for v in vars {
                                    *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                                }
                            }
                            Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                scan_sum_calls(
                                    rhs,
                                    tail_fn,
                                    sum_vars,
                                    arities,
                                    w,
                                    strict_map,
                                    unboxed,
                                    whnf,
                                    shadowed,
                                    unpack_callers,
                                    non_unpack_callers,
                                    broken_inner,
                                    field_numeric_use,
                                );
                            }
                        }
                    }
                }
                *shadowed.get_mut(binder.as_str()).unwrap() -= 1;
                pop_added_whnf_ref(added, whnf);
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 {
                        if let Some(g_vars) = sum_vars.get(g.as_str()) {
                            let same_tail = tail_fn
                                .and_then(|tf| sum_vars.get(tf))
                                .is_some_and(|tf_vars| tf_vars == g_vars)
                                && can_call_worker_or_arity_ref(g.as_str(), &args, arities, w, strict_map, whnf);
                            if !same_tail {
                                *non_unpack_callers.entry(g.clone()).or_default() += 1;
                            }
                        }
                    }
                } else {
                    scan_sum_calls(
                        f,
                        None,
                        sum_vars,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        broken_inner,
                        field_numeric_use,
                    );
                }
                for a in args {
                    scan_sum_calls(
                        a,
                        None,
                        sum_vars,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        broken_inner,
                        field_numeric_use,
                    );
                }
            }
            Core::Lam(p, body) => {
                *shadowed.entry(p.as_str()).or_default() += 1;
                let removed = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                scan_sum_calls(
                    body,
                    None,
                    sum_vars,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    broken_inner,
                    field_numeric_use,
                );
                pop_removed_whnf_ref(removed, whnf);
                *shadowed.get_mut(p.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                let is_j = is_join(bs, body);
                for (n, _) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                }
                let removed = push_shadow_whnf_ref(bs.iter().map(|(n, _)| n.as_str()), whnf);
                for (_, rhs) in bs {
                    if is_j {
                        let mut cur = rhs;
                        let mut params = Vec::new();
                        while let Core::Lam(p, inner) = cur {
                            params.push(p.as_str());
                            *shadowed.entry(p.as_str()).or_default() += 1;
                            cur = inner;
                        }
                        let prem = push_shadow_whnf_ref(params.iter().copied(), whnf);
                        scan_sum_calls(
                            cur,
                            tail_fn,
                            sum_vars,
                            arities,
                            w,
                            strict_map,
                            unboxed,
                            whnf,
                            shadowed,
                            unpack_callers,
                            non_unpack_callers,
                            broken_inner,
                            field_numeric_use,
                        );
                        pop_removed_whnf_ref(prem, whnf);
                        for p in params {
                            *shadowed.get_mut(p).unwrap() -= 1;
                        }
                    } else {
                        scan_sum_calls(
                            rhs,
                            None,
                            sum_vars,
                            arities,
                            w,
                            strict_map,
                            unboxed,
                            whnf,
                            shadowed,
                            unpack_callers,
                            non_unpack_callers,
                            broken_inner,
                            field_numeric_use,
                        );
                    }
                }
                scan_sum_calls(
                    body,
                    tail_fn,
                    sum_vars,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    broken_inner,
                    field_numeric_use,
                );
                pop_removed_whnf_ref(removed, whnf);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                scan_sum_calls(
                    &args[0],
                    None,
                    sum_vars,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    broken_inner,
                    field_numeric_use,
                );
                let inserted =
                    matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                scan_sum_calls(
                    &args[1],
                    tail_fn,
                    sum_vars,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    broken_inner,
                    field_numeric_use,
                );
                if inserted {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                scan_sum_calls(
                    &args[0],
                    tail_fn,
                    sum_vars,
                    arities,
                    w,
                    strict_map,
                    unboxed,
                    whnf,
                    shadowed,
                    unpack_callers,
                    non_unpack_callers,
                    broken_inner,
                    field_numeric_use,
                );
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_sum_calls(
                        a,
                        None,
                        sum_vars,
                        arities,
                        w,
                        strict_map,
                        unboxed,
                        whnf,
                        shadowed,
                        unpack_callers,
                        non_unpack_callers,
                        broken_inner,
                        field_numeric_use,
                    );
                }
            }
        }
    }

    let call_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut l_unpack: HashMap<String, usize> = HashMap::default();
        let mut l_non_unpack: HashMap<String, usize> = HashMap::default();
        let mut l_broken: HashSet<(String, String)> = HashSet::default();
        let mut l_field_num: HashMap<(String, String), Vec<bool>> = HashMap::default();
        let mut whnf: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut params = Vec::new();
        for b in chunk {
            whnf.clear();
            shadowed.clear();
            params.clear();
            let mut cur = &b.body;
            while let Core::Lam(p, inner) = cur {
                params.push(p.as_str());
                *shadowed.entry(p.as_str()).or_default() += 1;
                cur = inner;
            }
            init_param_whnf(&b.name, &params, w.get(&b.name).map(Vec::as_slice), whnf_params, &mut whnf);
            let tf = sum_vars.contains_key(&b.name).then_some(b.name.as_str());
            scan_sum_calls(
                cur,
                tf,
                &sum_vars,
                &arities,
                w,
                strict_map,
                unboxed,
                &mut whnf,
                &mut shadowed,
                &mut l_unpack,
                &mut l_non_unpack,
                &mut l_broken,
                &mut l_field_num,
            );
        }
        (l_unpack, l_non_unpack, l_broken, l_field_num)
    });
    for (lu, lnu, lb, lfn) in call_parts {
        for (k, v) in lu {
            *unpack_callers.entry(k).or_default() += v;
        }
        for (k, v) in lnu {
            *non_unpack_callers.entry(k).or_default() += v;
        }
        broken_inner.extend(lb);
        for (k, v) in lfn {
            let entry = field_numeric_use.entry(k).or_insert_with(|| vec![false; v.len()]);
            if entry.len() == v.len() {
                for (dst, src) in entry.iter_mut().zip(v) {
                    *dst |= src;
                }
            }
        }
    }

    // Drop existing raw-parameter workers whose non-unpacking callers are >= unpacking callers,
    // prune callers of dropped callees, and keep only functions reachable from an unpacking caller.
    sum_vars.retain(|f, _| {
        if !w.contains_key(f) {
            return true;
        }
        let non_unpack = non_unpack_callers.get(f).copied().unwrap_or(0);
        if non_unpack == 0 {
            return true;
        }
        let unpack = unpack_callers.get(f).copied().unwrap_or(0);
        unpack > non_unpack
    });
    loop {
        let before = sum_vars.len();
        let valid: HashSet<String> = sum_vars.keys().cloned().collect();
        sum_vars.retain(|f, _| {
            fn_exits[f].iter().all(|ex| match ex {
                SumExit::Con { .. } => true,
                SumExit::Call(g) => valid.contains(g),
            })
        });
        if sum_vars.len() == before {
            break;
        }
    }
    let mut reachable: HashSet<String> = unpack_callers
        .into_keys()
        .filter(|f| sum_vars.contains_key(f))
        .collect();
    loop {
        let mut added = Vec::new();
        for f in &reachable {
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    if sum_vars.contains_key(g) && !reachable.contains(g) {
                        added.push(g.clone());
                    }
                }
            }
        }
        if added.is_empty() {
            break;
        }
        reachable.extend(added);
    }
    sum_vars.retain(|f, _| reachable.contains(f));
    if sum_vars.is_empty() {
        return HashMap::default();
    }

    // Apply broken inner-con downgrades and synchronize `InnerState::Boxed` across all tail-call
    // edges so every peer uses the exact same flattening convention.
    for (f, con) in &broken_inner {
        if let Some(vs) = sum_vars.get_mut(f) {
            for v in vs {
                if &v.con == con && v.inner != InnerState::Boxed {
                    v.inner = InnerState::Boxed;
                    field_numeric_use.remove(&(f.clone(), con.clone()));
                }
            }
        }
    }
    loop {
        let mut changed = false;
        let keys: Vec<String> = sum_vars.keys().cloned().collect();
        for f in &keys {
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    let n = sum_vars[f].len();
                    for ti in 0..n {
                        let f_boxed = sum_vars[f][ti].inner == InnerState::Boxed;
                        let g_boxed = sum_vars[g][ti].inner == InnerState::Boxed;
                        if f_boxed != g_boxed {
                            let con = sum_vars[f][ti].con.clone();
                            if !f_boxed {
                                sum_vars.get_mut(f).unwrap()[ti].inner = InnerState::Boxed;
                                field_numeric_use.remove(&(f.clone(), con.clone()));
                                changed = true;
                            }
                            if !g_boxed {
                                sum_vars.get_mut(g).unwrap()[ti].inner = InnerState::Boxed;
                                field_numeric_use.remove(&(g.clone(), con));
                                changed = true;
                            }
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    // Propagate callers' numeric field uses bidirectionally across tail-call peers.
    loop {
        let mut changed = false;
        for (f, vs) in &sum_vars {
            for v in vs {
                let eff_ar = match &v.inner {
                    InnerState::Flat(_, iar) => *iar,
                    InnerState::Boxed => v.arity,
                };
                if eff_ar == 0 {
                    continue;
                }
                let f_key = (f.clone(), v.con.clone());
                for ex in &fn_exits[f] {
                    if let SumExit::Call(g) = ex {
                        if !sum_vars.contains_key(g) {
                            continue;
                        }
                        let g_key = (g.clone(), v.con.clone());
                        let f_use = field_numeric_use.get(&f_key).cloned();
                        let g_use = field_numeric_use.get(&g_key).cloned();
                        let f_has = f_use
                            .as_ref()
                            .is_some_and(|u| u.len() == eff_ar && u.iter().any(|&b| b));
                        let g_has = g_use
                            .as_ref()
                            .is_some_and(|u| u.len() == eff_ar && u.iter().any(|&b| b));
                        if !f_has && !g_has {
                            continue;
                        }
                        let mut merged = vec![false; eff_ar];
                        if let Some(fu) = &f_use {
                            if fu.len() == eff_ar {
                                for i in 0..eff_ar {
                                    merged[i] |= fu[i];
                                }
                            }
                        }
                        if let Some(gu) = &g_use {
                            if gu.len() == eff_ar {
                                for i in 0..eff_ar {
                                    merged[i] |= gu[i];
                                }
                            }
                        }
                        if f_use.as_deref() != Some(merged.as_slice()) {
                            field_numeric_use.insert(f_key.clone(), merged.clone());
                            changed = true;
                        }
                        if g_use.as_deref() != Some(merged.as_slice()) {
                            field_numeric_use.insert(g_key, merged);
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

    // Step 5: Compute sound per-variant raw field kinds.
    // For constructors in `unboxed`, use their proven `field_kinds`; otherwise infer raw kinds only
    // when callers use a field numerically and every exit across the tail-call group supplies a
    // WHNF value of a single numeric kind.
    #[derive(Clone, Copy, PartialEq, Eq)]
    enum SumFieldAcc {
        Unknown,
        Kind(u8),
        Invalid,
    }
    impl SumFieldAcc {
        fn merge_opt(&mut self, k: Option<u8>) {
            match (*self, k) {
                (SumFieldAcc::Invalid, _) | (_, None) => *self = SumFieldAcc::Invalid,
                (cur, Some(0)) => *self = cur,
                (SumFieldAcc::Unknown, Some(k)) => *self = SumFieldAcc::Kind(k),
                (SumFieldAcc::Kind(k0), Some(k1)) if k0 == k1 => {}
                (SumFieldAcc::Kind(_), Some(_)) => *self = SumFieldAcc::Invalid,
            }
        }
        fn merge_acc(&mut self, other: SumFieldAcc) -> bool {
            let next = match (*self, other) {
                (SumFieldAcc::Invalid, _) | (_, SumFieldAcc::Invalid) => SumFieldAcc::Invalid,
                (SumFieldAcc::Unknown, x) | (x, SumFieldAcc::Unknown) => x,
                (SumFieldAcc::Kind(k0), SumFieldAcc::Kind(k1)) if k0 == k1 => SumFieldAcc::Kind(k0),
                (SumFieldAcc::Kind(_), SumFieldAcc::Kind(_)) => SumFieldAcc::Invalid,
            };
            if next != *self {
                *self = next;
                true
            } else {
                false
            }
        }
    }

    fn infer_sum_field_kind(
        e: &Core,
        monomorphic: bool,
        whnf: &crate::fx::FxHashSet<String>,
        var_kind: &HashMap<String, u8>,
    ) -> Option<u8> {
        if !is_whnf_expr(e, whnf) {
            return None;
        }
        match peel_identity(e) {
            Core::Lit(Lit::Int(_)) => Some(NUM_INT),
            Core::Lit(Lit::Char(_)) => Some(NUM_CHAR),
            Core::Lit(Lit::Double(_)) => Some(NUM_DOUBLE),
            Core::Prim(p, _) => raw_prim_result_kind(p),
            Core::Var(v) => match var_kind.get(v.as_str()).copied().unwrap_or(0) {
                0 if !monomorphic => None,
                k => Some(k),
            },
            _ => None,
        }
    }

    fn sum_let_rhs_kind(e: &Core) -> u8 {
        match peel_identity(e) {
            Core::Lit(Lit::Int(_)) => NUM_INT,
            Core::Lit(Lit::Char(_)) => NUM_CHAR,
            Core::Lit(Lit::Double(_)) => NUM_DOUBLE,
            Core::Prim(p, _) => prim_numeric_result_kind(p).unwrap_or(0),
            _ => 0,
        }
    }

    fn sum_scrut_kind(
        s: &Core,
        var_kind: &HashMap<String, u8>,
        raw_rets: &HashMap<String, u8>,
        shadowed: &HashMap<String, usize>,
        all_arities: &HashMap<&str, usize>,
    ) -> u8 {
        let eff = peel_identity(s);
        match eff {
            Core::Lit(Lit::Int(_)) => NUM_INT,
            Core::Lit(Lit::Char(_)) => NUM_CHAR,
            Core::Lit(Lit::Double(_)) => NUM_DOUBLE,
            Core::Prim(p, _) => prim_numeric_result_kind(p).unwrap_or(0),
            Core::Var(v) => var_kind.get(v.as_str()).copied().unwrap_or(0),
            Core::App(..) => {
                let (f, args) = spine(eff);
                match f {
                    Core::Var(g)
                        if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0
                            && all_arities.get(g.as_str()) == Some(&args.len()) =>
                    {
                        raw_rets.get(g.as_str()).copied().unwrap_or(0)
                    }
                    _ => 0,
                }
            }
            _ => 0,
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn scan_sum_field_kinds(
        e: &Core,
        variants: &[CandVariant],
        monomorphic: bool,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        caf_cons: &HashMap<String, CafCon>,
        all_arities: &HashMap<&str, usize>,
        whnf: &mut crate::fx::FxHashSet<String>,
        shadowed: &mut HashMap<String, usize>,
        var_kind: &mut HashMap<String, u8>,
        raw_rets: &HashMap<String, u8>,
        acc: &mut [Vec<SumFieldAcc>],
    ) {
        let record = |tag: usize, fargs: &[Core], whnf: &crate::fx::FxHashSet<String>, var_kind: &HashMap<String, u8>, acc: &mut [Vec<SumFieldAcc>]| {
            for (i, a) in fargs.iter().enumerate() {
                acc[tag][i].merge_opt(infer_sum_field_kind(a, monomorphic, whnf, var_kind));
            }
        };
        match e {
            Core::Var(v) if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 => {
                if let Some(caf) = caf_cons.get(v.as_str()) {
                    if let Some((tag, cv)) = variants.iter().enumerate().find(|(_, cv)| cv.con == caf.con && cv.arity == caf.args.len()) {
                        let empty_whnf = crate::fx::FxHashSet::default();
                        let empty_vk = HashMap::default();
                        match &cv.inner {
                            InnerState::Boxed => record(tag, &caf.args, &empty_whnf, &empty_vk, acc),
                            InnerState::Flat(..) => {
                                if let Some((_, iargs)) = &caf.inner_con {
                                    record(tag, iargs, &empty_whnf, &empty_vk, acc);
                                }
                            }
                        }
                    }
                }
            }
            Core::Con(con, args) => {
                if let Some((tag, cv)) = variants.iter().enumerate().find(|(_, cv)| cv.con == *con && cv.arity == args.len()) {
                    match &cv.inner {
                        InnerState::Boxed => record(tag, args, whnf, var_kind, acc),
                        InnerState::Flat(..) => {
                            match extract_arg_inner_con(&args[0], caf_cons, |g| {
                                shadowed.get(g).copied().unwrap_or(0) == 0
                            }) {
                                Some(ArgInnerCon::Direct(_, iargs)) => {
                                    record(tag, iargs, whnf, var_kind, acc);
                                }
                                Some(ArgInnerCon::Caf(_, iargs)) => {
                                    let empty_whnf = crate::fx::FxHashSet::default();
                                    let empty_vk = HashMap::default();
                                    record(tag, iargs, &empty_whnf, &empty_vk, acc);
                                }
                                Some(ArgInnerCon::Let(bs, _, iargs, _)) => {
                                    let mut saved_k = Vec::new();
                                    for (n, rhs) in bs {
                                        let k = if !free_mentions(rhs, n) { sum_let_rhs_kind(rhs) } else { 0 };
                                        let old = if k != 0 {
                                            var_kind.insert(n.clone(), k)
                                        } else {
                                            var_kind.remove(n.as_str())
                                        };
                                        saved_k.push((n.clone(), old));
                                    }
                                    let removed = push_shadow_whnf(bs.iter().map(|(n, _)| n.as_str()), whnf);
                                    record(tag, iargs, whnf, var_kind, acc);
                                    pop_removed_whnf(removed, whnf);
                                    for (n, old) in saved_k.into_iter().rev() {
                                        match old {
                                            Some(k) => { var_kind.insert(n, k); }
                                            None => { var_kind.remove(n.as_str()); }
                                        }
                                    }
                                }
                                None => {
                                    for a in &mut acc[tag] {
                                        *a = SumFieldAcc::Invalid;
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let inserted =
                    matches!(&args[0], Core::Var(v) if !whnf.contains(v.as_str()) && whnf.insert(v.clone()));
                scan_sum_field_kinds(
                    &args[1], variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                );
                if inserted {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                scan_sum_field_kinds(
                    &args[0], variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                );
            }
            Core::Let(bs, body) => {
                if !is_join(bs, body) {
                    if let Some((con, ic, iargs, skip_idx)) = peel_let_nested_con(bs, body) {
                        if let Some((tag, cv)) = variants.iter().enumerate().find(|(_, cv)| {
                            cv.con == con && matches!(&cv.inner, InnerState::Flat(c2, iar) if c2 == ic && *iar == iargs.len())
                        }) {
                            let mut saved_k = Vec::new();
                            for (i, (n, rhs)) in bs.iter().enumerate() {
                                if i == skip_idx {
                                    continue;
                                }
                                let k = if !free_mentions(rhs, n) { sum_let_rhs_kind(rhs) } else { 0 };
                                let old = if k != 0 {
                                    var_kind.insert(n.clone(), k)
                                } else {
                                    var_kind.remove(n.as_str())
                                };
                                saved_k.push((n.clone(), old));
                            }
                            let removed = push_shadow_whnf(
                                bs.iter().enumerate().filter(|(i, _)| *i != skip_idx).map(|(_, (n, _))| n.as_str()),
                                whnf,
                            );
                            let _ = cv;
                            record(tag, iargs, whnf, var_kind, acc);
                            pop_removed_whnf(removed, whnf);
                            for (n, old) in saved_k.into_iter().rev() {
                                match old {
                                    Some(k) => { var_kind.insert(n, k); }
                                    None => { var_kind.remove(n.as_str()); }
                                }
                            }
                            return;
                        }
                    }
                }
                if is_join(bs, body) {
                    let mut cur = &bs[0].1;
                    let mut params = Vec::new();
                    let mut saved_k = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        *shadowed.entry(p.clone()).or_default() += 1;
                        saved_k.push((p.clone(), var_kind.remove(p.as_str())));
                        cur = inner;
                    }
                    let removed = push_shadow_whnf(params.iter().copied(), whnf);
                    scan_sum_field_kinds(
                        cur, variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                    );
                    pop_removed_whnf(removed, whnf);
                    for p in &params {
                        *shadowed.get_mut(*p).unwrap() -= 1;
                    }
                    for (p, old) in saved_k.into_iter().rev() {
                        match old {
                            Some(k) => { var_kind.insert(p, k); }
                            None => { var_kind.remove(p.as_str()); }
                        }
                    }
                }
                let mut saved_k = Vec::new();
                for (n, rhs) in bs {
                    *shadowed.entry(n.clone()).or_default() += 1;
                    let k = if !free_mentions(rhs, n) { sum_let_rhs_kind(rhs) } else { 0 };
                    let old = if k != 0 {
                        var_kind.insert(n.clone(), k)
                    } else {
                        var_kind.remove(n.as_str())
                    };
                    saved_k.push((n.clone(), old));
                }
                let removed = push_shadow_whnf(bs.iter().map(|(n, _)| n.as_str()), whnf);
                scan_sum_field_kinds(
                    body, variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                );
                pop_removed_whnf(removed, whnf);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
                for (n, old) in saved_k.into_iter().rev() {
                    match old {
                        Some(k) => { var_kind.insert(n, k); }
                        None => { var_kind.remove(n.as_str()); }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                let sk = sum_scrut_kind(s, var_kind, raw_rets, shadowed, all_arities);
                let added = push_case_whnf(s, b, whnf);
                *shadowed.entry(b.clone()).or_default() += 1;
                let prev_b = if sk != 0 {
                    var_kind.insert(b.clone(), sk)
                } else {
                    var_kind.remove(b.as_str())
                };
                let flat_alts = flatten_case_alts(s, b, alts);
                let eff_alts: &[Alt] = flat_alts.as_deref().unwrap_or(alts);
                for a in eff_alts {
                    match a {
                        Alt::Con(con, vars, rhs) => {
                            let con_params =
                                numeric.params.get(con.as_str()).filter(|np| np.len() == vars.len());
                            let mut saved_k = Vec::new();
                            for (i, v) in vars.iter().enumerate() {
                                *shadowed.entry(v.clone()).or_default() += 1;
                                let k = con_params.and_then(|np| np.get(i).copied()).unwrap_or(0);
                                let old_k = if k != 0 {
                                    var_kind.insert(v.clone(), k)
                                } else {
                                    var_kind.remove(v.as_str())
                                };
                                saved_k.push((v.clone(), old_k));
                            }
                            let saved_whnf = push_con_alt_whnf(con, vars, unboxed, whnf);
                            scan_sum_field_kinds(
                                rhs, variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                            );
                            pop_con_alt_whnf(saved_whnf, whnf);
                            for v in vars {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                            for (v, old) in saved_k.into_iter().rev() {
                                match old {
                                    Some(k) => { var_kind.insert(v, k); }
                                    None => { var_kind.remove(v.as_str()); }
                                }
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            scan_sum_field_kinds(
                                rhs, variants, monomorphic, numeric, unboxed, caf_cons, all_arities, whnf, shadowed, var_kind, raw_rets, acc,
                            );
                        }
                    }
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                match prev_b {
                    Some(k) => { var_kind.insert(b.clone(), k); }
                    None => { var_kind.remove(b.as_str()); }
                }
                pop_added_whnf(added, whnf);
            }
            _ => {}
        }
    }

    let mut fn_accs: HashMap<String, Vec<Vec<SumFieldAcc>>> = HashMap::default();
    for (f, vs) in &sum_vars {
        let mut acc: Vec<Vec<SumFieldAcc>> = vs
            .iter()
            .map(|v| {
                let eff_ar = match &v.inner {
                    InnerState::Flat(_, iar) => *iar,
                    InnerState::Boxed => v.arity,
                };
                vec![SumFieldAcc::Unknown; eff_ar]
            })
            .collect();
        let needs_scan = vs.iter().any(|v| {
            let unboxed_outer = matches!(v.inner, InnerState::Boxed)
                && unboxed
                    .get(v.con.as_str())
                    .is_some_and(|l| l.arity == v.arity);
            !unboxed_outer
                && field_numeric_use
                    .get(&(f.clone(), v.con.clone()))
                    .is_some_and(|u| u.iter().any(|&b| b))
        });
        if needs_scan {
            let monomorphic = numeric.monomorphic_ret.contains(f);
            let (body, params) = &bodies[f.as_str()];
            let mut whnf = crate::fx::FxHashSet::default();
            let mut shadowed: HashMap<String, usize> = HashMap::default();
            let mut var_kind = HashMap::default();
            for p in params {
                *shadowed.entry((*p).to_string()).or_default() += 1;
            }
            if let Some(raw) = w.get(f) {
                let pkinds = numeric.params.get(f);
                for (i, (p, &is_r)) in params.iter().zip(raw).enumerate() {
                    if is_r {
                        if let Some(k) = pkinds.and_then(|ks| ks.get(i).copied()).filter(|&k| k != 0) {
                            var_kind.insert((*p).to_string(), k);
                        } else {
                            var_kind.remove(*p);
                        }
                    } else {
                        var_kind.remove(*p);
                    }
                }
            }
            init_param_whnf(f, params, w.get(f).map(Vec::as_slice), whnf_params, &mut whnf);
            scan_sum_field_kinds(
                body,
                vs,
                monomorphic,
                numeric,
                unboxed,
                caf_cons,
                &all_arities,
                &mut whnf,
                &mut shadowed,
                &mut var_kind,
                raw_rets,
                &mut acc,
            );
        }
        fn_accs.insert(f.clone(), acc);
    }

    // Merge field-kind accumulators bidirectionally across tail-call peers.
    loop {
        let mut changed = false;
        for f in sum_vars.keys() {
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    let fa = fn_accs[f].clone();
                    let ga = fn_accs[g].clone();
                    for ti in 0..fa.len() {
                        for fi in 0..fa[ti].len() {
                            let mut merged = fa[ti][fi];
                            merged.merge_acc(ga[ti][fi]);
                            if fn_accs[f][ti][fi] != merged {
                                fn_accs.get_mut(f).unwrap()[ti][fi] = merged;
                                changed = true;
                            }
                            if fn_accs[g][ti][fi] != merged {
                                fn_accs.get_mut(g).unwrap()[ti][fi] = merged;
                                changed = true;
                            }
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    let mut raw_fields: HashMap<String, Vec<Vec<u8>>> = HashMap::default();
    for (f, vs) in &sum_vars {
        let acc = &fn_accs[f];
        let mut per_var = Vec::with_capacity(vs.len());
        for (ti, v) in vs.iter().enumerate() {
            let (eff_con, eff_ar) = match &v.inner {
                InnerState::Flat(ic, iar) => (ic.as_str(), *iar),
                InnerState::Boxed => (v.con.as_str(), v.arity),
            };
            let mut r = vec![0u8; eff_ar];
            if let Some(layout) = matches!(v.inner, InnerState::Boxed)
                .then(|| unboxed.get(eff_con).filter(|l| l.arity == eff_ar))
                .flatten()
            {
                r = layout.field_kinds[..eff_ar].to_vec();
            } else if let Some(used_num) = field_numeric_use.get(&(f.clone(), v.con.clone())) {
                if used_num.len() == eff_ar {
                    for i in 0..eff_ar {
                        if used_num[i] {
                            if let SumFieldAcc::Kind(k) = acc[ti][i] {
                                r[i] = k;
                            }
                        }
                    }
                }
            }
            per_var.push(r);
        }
        raw_fields.insert(f.clone(), per_var);
    }

    // Enforce identical per-variant raw conventions across all peer tail calls.
    loop {
        let mut changed = false;
        for f in sum_vars.keys() {
            let rf = raw_fields[f].clone();
            for ex in &fn_exits[f] {
                if let SumExit::Call(g) = ex {
                    let rg = raw_fields[g].clone();
                    for ti in 0..rf.len() {
                        for fi in 0..rf[ti].len() {
                            if rf[ti][fi] != rg[ti][fi] {
                                if rf[ti][fi] != 0 {
                                    raw_fields.get_mut(f).unwrap()[ti][fi] = 0;
                                    changed = true;
                                }
                                if rg[ti][fi] != 0 {
                                    raw_fields.get_mut(g).unwrap()[ti][fi] = 0;
                                    changed = true;
                                }
                            }
                        }
                    }
                }
            }
        }
        if !changed {
            break;
        }
    }

    sum_vars
        .into_iter()
        .map(|(f, vs)| {
            let raws = raw_fields.remove(&f).unwrap();
            let variants = vs
                .into_iter()
                .zip(raws)
                .map(|(cv, raw)| SumVariant {
                    con: cv.con,
                    arity: cv.arity,
                    inner_con: match cv.inner {
                        InnerState::Flat(ic, iar) => Some((ic, iar)),
                        InnerState::Boxed => None,
                    },
                    raw,
                })
                .collect();
            (f, SumRet { variants })
        })
        .collect()
}

/// The global functions given workers: a parameter is passed raw when its type says it is a number,
/// the body uses it as a number, every use takes it raw, and either the body certainly evaluates
/// it (strict parameter) or no strict numeric parameter exists / the function is self-recursive
/// (WHNF-guarded parameter, invoked only at call sites passing a guaranteed-WHNF argument).
pub fn workers(binds: &[TopBind], numeric: &NumericParams) -> Workers {
    let unboxed = compute_unboxed_cons(binds, numeric);
    let whnf_params = compute_whnf_params(binds, numeric, &unboxed);
    workers_with_strict(binds, numeric, &unboxed, &whnf_params).0
}

fn workers_with_strict(
    binds: &[TopBind],
    numeric: &NumericParams,
    unboxed: &UnboxedCons,
    whnf_params: &HashMap<String, Vec<bool>>,
) -> (Workers, Workers) {
    let mut w: Workers = HashMap::default();
    let mut strict_map: Workers = HashMap::default();
    let mut bodies: HashMap<&str, (Vec<&str>, &Core)> = HashMap::default();
    let init_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut local = Vec::new();
        for b in chunk {
            let Some(types) = numeric.params.get(&b.name) else { continue };
            let mut params = Vec::new();
            let mut cur = &b.body;
            while let Core::Lam(x, inner) = cur {
                params.push(x.as_str());
                cur = inner;
            }
            if params.is_empty() || !types.iter().take(params.len()).any(|k| *k != 0) {
                continue;
            }
            let evaluated = crate::core::simplify::certainly_evaluated(cur);
            // Core is untyped: a parameter is known to be an Int#/Word#/Char# only when the body
            // itself uses it as one (an identity like a newtype's constructor must stay boxed).
            // Both the types (a GADT match can refine a parameter's type in one alternative only) and
            // the body say it is a number.
            let strict_raw: Vec<bool> = params
                .iter()
                .enumerate()
                .map(|(i, p)| {
                    types.get(i).is_some_and(|k| *k != 0)
                        && evaluated.contains(*p)
                        && numeric_use(cur, p, unboxed)
                })
                .collect();
            let has_strict = strict_raw.iter().any(|r| *r);
            if has_strict && !mentions(cur, &b.name) {
                local.push((b.name.as_str(), strict_raw.clone(), strict_raw, params, cur));
            } else {
                // Allow WHNF-guarded raw parameters (e.g. `member`, `safe`, IO/ST loops like sieve's
                // bounds/step params that sit behind an earlier branch), invoked only at call sites
                // passing guaranteed-WHNF values for non-strict parameters.
                let whnf_raw: Vec<bool> = params
                    .iter()
                    .enumerate()
                    .map(|(i, p)| {
                        strict_raw[i]
                            || (types.get(i).is_some_and(|k| *k != 0)
                                && !evaluated.contains(*p)
                                && numeric_use(cur, p, unboxed))
                    })
                    .collect();
                if whnf_raw.iter().any(|r| *r) {
                    local.push((b.name.as_str(), strict_raw, whnf_raw, params, cur));
                }
            }
        }
        local
    });
    for part in init_parts {
        for (name, strict_raw, raw, params, cur) in part {
            strict_map.insert(name.to_string(), strict_raw);
            w.insert(name.to_string(), raw);
            bodies.insert(name, (params, cur));
        }
    }
    let mut callers: HashMap<&str, Vec<&str>> = HashMap::default();
    let mut worklist: std::collections::VecDeque<&str> = std::collections::VecDeque::new();
    let mut in_worklist: HashSet<&str> = HashSet::default();
    let mut names_buf: Vec<&str> = Vec::new();
    for (&fname, (_, body)) in &bodies {
        worklist.push_back(fname);
        in_worklist.insert(fname);
        names_buf.clear();
        crate::native::mentions(body, &mut names_buf);
        names_buf.sort_unstable();
        names_buf.dedup();
        for &callee in &names_buf {
            if bodies.contains_key(callee) {
                callers.entry(callee).or_default().push(fname);
            }
        }
    }
    let mut init_whnf = crate::fx::FxHashSet::default();
    while let Some(name) = worklist.pop_front() {
        in_worklist.remove(name);
        let Some(cur_raw) = w.get(name) else { continue };
        let (params, body) = &bodies[name];
        let mut raw = cur_raw.clone();
        init_whnf.clear();
        init_param_whnf(name, params, Some(&raw), whnf_params, &mut init_whnf);
        let mut shrunk = false;
        for (i, p) in params.iter().enumerate() {
            if raw[i]
                && !raw_uses(body, p, &w, &strict_map, unboxed, &mut init_whnf)
                && !(mentions(body, name)
                    && no_bad_raw_case(body, p)
                    && has_unboxed_recursive_path(body, p, name, &w, &strict_map, unboxed, &mut init_whnf))
            {
                raw[i] = false;
                shrunk = true;
            }
        }
        if shrunk {
            if raw.iter().any(|r| *r) {
                w.insert(name.to_string(), raw);
                if in_worklist.insert(name) {
                    worklist.push_back(name);
                }
            } else {
                w.remove(name);
                strict_map.remove(name);
            }
            if let Some(cs) = callers.get(name) {
                for &caller in cs {
                    if w.contains_key(caller) && in_worklist.insert(caller) {
                        worklist.push_back(caller);
                    }
                }
            }
        }
    }
    (w, strict_map)
}

/// Whether `e` never scrutinizes `x` (or any case binder aliased to `x` via `case x of b -> ...`)
/// with a `Case` whose alternatives cannot match a raw slot (anything other than `Int`/`Char`
/// literals or `Default`).
fn no_bad_raw_case(e: &Core, x: &str) -> bool {
    let mut raw_vars = vec![x];
    no_bad_raw_case_vars(e, &mut raw_vars)
}

fn no_bad_raw_case_vars<'a>(e: &'a Core, raw_vars: &mut Vec<&'a str>) -> bool {
    if raw_vars.is_empty() {
        return true;
    }
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => true,
        Core::App(f, a) => no_bad_raw_case_vars(f, raw_vars) && no_bad_raw_case_vars(a, raw_vars),
        Core::Lam(p, b) => {
            let rem = push_shadow_raw(std::iter::once(p.as_str()), raw_vars);
            let ok = no_bad_raw_case_vars(b, raw_vars);
            pop_shadow_raw(rem, raw_vars);
            ok
        }
        Core::Let(binds, body) => {
            let rem = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
            let ok = raw_vars.is_empty()
                || (binds.iter().all(|(_, r)| no_bad_raw_case_vars(r, raw_vars))
                    && no_bad_raw_case_vars(body, raw_vars));
            pop_shadow_raw(rem, raw_vars);
            ok
        }
        Core::Case(s, b, alts) => {
            let mut cur = s.as_ref();
            while let Core::Prim(p, args) = cur {
                if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 {
                    cur = &args[0];
                } else {
                    break;
                }
            }
            if matches!(cur, Core::Var(v) if raw_vars.contains(&v.as_str())) {
                let alts_ok = alts
                    .iter()
                    .all(|a| matches!(a, Alt::Lit(Lit::Int(_) | Lit::Char(_), _) | Alt::Default(_)));
                if !alts_ok {
                    return false;
                }
                let pushed_b = !raw_vars.contains(&b.as_str());
                if pushed_b {
                    raw_vars.push(b.as_str());
                }
                let ok = alts.iter().all(|a| match a {
                    Alt::Lit(_, body) | Alt::Default(body) => no_bad_raw_case_vars(body, raw_vars),
                    Alt::Con(..) => false,
                });
                if pushed_b {
                    remove_raw_var(b.as_str(), raw_vars);
                }
                ok
            } else {
                if !no_bad_raw_case_vars(s, raw_vars) {
                    return false;
                }
                let rem_b = push_shadow_raw(std::iter::once(b.as_str()), raw_vars);
                let ok = raw_vars.is_empty()
                    || alts.iter().all(|a| match a {
                        Alt::Con(_, vars, body) => {
                            let rem_c = push_shadow_raw(vars.iter().map(|v| v.as_str()), raw_vars);
                            let ok = no_bad_raw_case_vars(body, raw_vars);
                            pop_shadow_raw(rem_c, raw_vars);
                            ok
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => no_bad_raw_case_vars(body, raw_vars),
                    });
                pop_shadow_raw(rem_b, raw_vars);
                ok
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| no_bad_raw_case_vars(a, raw_vars)),
    }
}

/// Whether `e` contains an exact worker call to `target` along an evaluated path.
fn has_self_raw_call(
    e: &Core,
    target: &str,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> bool {
    match e {
        Core::App(..) => {
            let (f, args) = spine(e);
            matches!(f, Core::Var(g) if g == target && can_call_worker(g.as_str(), &args, w, strict_map, whnf))
        }
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            if let Core::Var(v) = &args[0] {
                let inserted = !whnf.contains(v.as_str()) && whnf.insert(v.clone());
                let ok = has_self_raw_call(&args[1], target, w, strict_map, unboxed, whnf);
                if inserted {
                    whnf.remove(v.as_str());
                }
                ok
            } else {
                has_self_raw_call(&args[1], target, w, strict_map, unboxed, whnf)
            }
        }
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            has_self_raw_call(&args[0], target, w, strict_map, unboxed, whnf)
        }
        Core::Let(binds, body) => {
            let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
            let ok = has_self_raw_call(body, target, w, strict_map, unboxed, whnf);
            pop_removed_whnf(removed, whnf);
            ok
        }
        Core::Case(s, b, alts) => {
            if has_self_raw_call(s, target, w, strict_map, unboxed, whnf) {
                return true;
            }
            let added = push_case_whnf(s, b, whnf);
            let ok = alts.iter().any(|a| match a {
                Alt::Con(con, vars, body) => {
                    let saved = push_con_alt_whnf(con, vars, unboxed, whnf);
                    let ok = has_self_raw_call(body, target, w, strict_map, unboxed, whnf);
                    pop_con_alt_whnf(saved, whnf);
                    ok
                }
                Alt::Lit(_, body) | Alt::Default(body) => {
                    has_self_raw_call(body, target, w, strict_map, unboxed, whnf)
                }
            });
            pop_added_whnf(added, whnf);
            ok
        }
        _ => false,
    }
}

/// Whether `e` keeps `x` unboxed along at least one recursive path back to `target` without
/// boxing `x` before the branch, allowing colder alternatives (e.g. constructing a solution in
/// backtracking search) to box `x` on demand via `SBind::BoxRaw`.
fn has_unboxed_recursive_path(
    e: &Core,
    x: &str,
    target: &str,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> bool {
    let mut raw_vars = vec![x];
    has_unboxed_recursive_path_vars(e, &mut raw_vars, target, w, strict_map, unboxed, whnf)
}

fn has_unboxed_recursive_path_vars<'a>(
    e: &'a Core,
    raw_vars: &mut Vec<&'a str>,
    target: &str,
    w: &Workers,
    strict_map: &Workers,
    unboxed: &UnboxedCons,
    whnf: &mut crate::fx::FxHashSet<String>,
) -> bool {
    if raw_vars.is_empty() {
        return false;
    }
    match e {
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            let scrut_is_raw_var = matches!(&args[0], Core::Var(v) if raw_vars.contains(&v.as_str()));
            if !scrut_is_raw_var && mentions_any(&args[0], raw_vars) {
                return false;
            }
            if let Core::Var(v) = &args[0] {
                let inserted = !whnf.contains(v.as_str()) && whnf.insert(v.clone());
                let ok = has_unboxed_recursive_path_vars(
                    &args[1], raw_vars, target, w, strict_map, unboxed, whnf,
                );
                if inserted {
                    whnf.remove(v.as_str());
                }
                ok
            } else {
                has_unboxed_recursive_path_vars(
                    &args[1], raw_vars, target, w, strict_map, unboxed, whnf,
                )
            }
        }
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            has_unboxed_recursive_path_vars(
                &args[0], raw_vars, target, w, strict_map, unboxed, whnf,
            )
        }
        Core::Let(binds, body) => {
            if is_join(binds, body) {
                let mut cur = &binds[0].1;
                let mut params = Vec::new();
                while let Core::Lam(p, inner) = cur {
                    params.push(p.as_str());
                    cur = inner;
                }
                let rem_raw_p = push_shadow_raw(params.iter().copied(), raw_vars);
                let code_ok = if raw_vars.is_empty() {
                    true
                } else {
                    let removed = push_shadow_whnf(params, whnf);
                    let ok = raw_uses_in_vars(cur, raw_vars, w, strict_map, unboxed, whnf, true, None);
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw_p, raw_vars);
                if !code_ok {
                    return false;
                }
                let rem_raw_b = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
                let ok = if raw_vars.is_empty() {
                    false
                } else {
                    let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
                    let ok = has_unboxed_recursive_path_vars(
                        body, raw_vars, target, w, strict_map, unboxed, whnf,
                    );
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw_b, raw_vars);
                ok
            } else {
                let rem_raw = push_shadow_raw(binds.iter().map(|(n, _)| n.as_str()), raw_vars);
                let ok = if raw_vars.is_empty() {
                    false
                } else {
                    let removed = push_shadow_whnf(binds.iter().map(|(n, _)| n.as_str()), whnf);
                    let binds_ok = binds.iter().all(|(_, r)| match r {
                        Core::Con(..) => raw_uses_atom_vars(r, raw_vars, w, strict_map, unboxed, whnf),
                        other => raw_uses_in_vars(other, raw_vars, w, strict_map, unboxed, whnf, true, None),
                    });
                    let ok = binds_ok
                        && (binds.iter().any(|(_, r)| {
                            !matches!(r, Core::Var(_) | Core::Lit(_) | Core::Con(..))
                                && numeric_use_vars(r, raw_vars, unboxed)
                                && has_self_raw_call(r, target, w, strict_map, unboxed, whnf)
                        }) || has_unboxed_recursive_path_vars(
                            body, raw_vars, target, w, strict_map, unboxed, whnf,
                        ));
                    pop_removed_whnf(removed, whnf);
                    ok
                };
                pop_shadow_raw(rem_raw, raw_vars);
                ok
            }
        }
        Core::Case(s, b, alts) => {
            let scrut_is_raw = matches!(&**s, Core::Var(v) if raw_vars.contains(&v.as_str()));
            if !scrut_is_raw && !raw_uses_in_vars(s, raw_vars, w, strict_map, unboxed, whnf, false, None) {
                return false;
            }
            if scrut_is_raw {
                let added = push_case_whnf(s, b, whnf);
                let pushed_b = !raw_vars.contains(&b.as_str());
                if pushed_b {
                    raw_vars.push(b.as_str());
                }
                let ok = alts.iter().any(|a| match a {
                    Alt::Lit(Lit::Int(_) | Lit::Char(_), body) | Alt::Default(body) => {
                        (raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, true, None)
                            && has_self_raw_call(body, target, w, strict_map, unboxed, whnf))
                            || has_unboxed_recursive_path_vars(
                                body, raw_vars, target, w, strict_map, unboxed, whnf,
                            )
                    }
                    _ => false,
                });
                if pushed_b {
                    remove_raw_var(b.as_str(), raw_vars);
                }
                pop_added_whnf(added, whnf);
                ok
            } else {
                let rem_b = push_shadow_raw(std::iter::once(b.as_str()), raw_vars);
                let ok = if raw_vars.is_empty() {
                    false
                } else {
                    let added = push_case_whnf(s, b, whnf);
                    let ok = alts.iter().any(|a| match a {
                        Alt::Con(con, vars, body) => {
                            let rem_c = push_shadow_raw(vars.iter().map(|v| v.as_str()), raw_vars);
                            let ok = if raw_vars.is_empty() {
                                false
                            } else {
                                let saved = push_con_alt_whnf(con, vars, unboxed, whnf);
                                let ok = (raw_uses_in_vars(
                                    body, raw_vars, w, strict_map, unboxed, whnf, true, None,
                                ) && has_self_raw_call(body, target, w, strict_map, unboxed, whnf))
                                    || has_unboxed_recursive_path_vars(
                                        body, raw_vars, target, w, strict_map, unboxed, whnf,
                                    );
                                pop_con_alt_whnf(saved, whnf);
                                ok
                            };
                            pop_shadow_raw(rem_c, raw_vars);
                            ok
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            (raw_uses_in_vars(body, raw_vars, w, strict_map, unboxed, whnf, true, None)
                                && has_self_raw_call(body, target, w, strict_map, unboxed, whnf))
                                || has_unboxed_recursive_path_vars(
                                    body, raw_vars, target, w, strict_map, unboxed, whnf,
                                )
                        }
                    });
                    pop_added_whnf(added, whnf);
                    ok
                };
                pop_shadow_raw(rem_b, raw_vars);
                ok
            }
        }
        Core::Con(_, args) => args.iter().any(|a| {
            !matches!(a, Core::Var(_) | Core::Lit(_) | Core::Con(..))
                && numeric_use_vars(a, raw_vars, unboxed)
                && raw_uses_in_vars(a, raw_vars, w, strict_map, unboxed, whnf, true, None)
                && has_self_raw_call(a, target, w, strict_map, unboxed, whnf)
        }),
        _ => false,
    }
}

/// A top-level binding: a closure with no captures (a function, or a CAF thunk).
pub struct SGlobal {
    pub name: String,
    pub closure: SClosure,
    /// The same function taking some parameters raw, for exact calls (see `workers`).
    pub worker: Option<(SClosure, Vec<bool>)>,
}

pub struct SProgram {
    pub globals: Vec<SGlobal>,
    pub index: HashMap<String, u32>,
    /// Number of trailing unboxed raw words in constructors with unboxed strict primitive fields.
    pub con_raw: HashMap<String, u32>,
    /// Per-constructor 3-bit dynamic pointer tag `(tag_1based_capped_7, total_cons_in_tycon)`.
    pub con_tags: HashMap<String, (u8, u32)>,
    /// Per-TyCon constructor lists so `gen_glue` assigns contiguous `con_id`s per ADT.
    pub con_groups: Vec<Vec<String>>,
}

/// Metadata for a join point in scope in a `Body`, including a bitmask of which parameters are
/// actually used in the join RHS so unused parameters (e.g. `matcher.rs` `()` failure continuations)
/// allocate neither parameter slots nor call-site arguments.
#[derive(Clone, Copy)]
struct JoinEntry {
    id: u32,
    arity: usize,
    used_mask: u64,
    /// Packed 2-bit numeric kind (`0` = boxed, `1` = `NUM_INT`, `2` = `NUM_CHAR`, `3` = `NUM_DOUBLE`)
    /// for each parameter index `i < 64`.
    raw_kinds: u128,
}

impl JoinEntry {
    #[inline]
    fn param_used(self, i: usize) -> bool {
        i >= 64 || (self.used_mask & (1u64 << i)) != 0
    }

    #[inline]
    fn param_raw_kind(self, i: usize) -> u8 {
        if i >= 64 {
            0
        } else {
            ((self.raw_kinds >> (i * 2)) & 3) as u8
        }
    }
}

/// The lowering state of one closure body being built.
struct Body {
    /// Local names bound in this body, to their slots.
    locals: HashMap<String, u32>,
    nslots: u32,
    /// Raw slots allocated.
    nraw: u32,
    /// Boxed captured names, to their index, with the outer variable each is copied from.
    captures: Vec<(String, Atom)>,
    /// Boxed captured names by index into `captures`.
    capture_index: HashMap<String, u32>,
    /// Raw captured names: `(name, outer_raw_atom, temporary_inner_raw_slot)`.
    raw_captures: Vec<(String, Atom, u32)>,
    /// Raw captured names by their temporary inner raw slot (`RAW | kind | RAW_FREE_TMP | idx`).
    raw_capture_index: HashMap<String, u32>,
    /// The join points in scope, to their id, source arity, and used-parameter mask.
    joins: HashMap<String, JoinEntry>,
    /// Objects for the non-atomic arguments of the operation being lowered in this body.
    pending: Vec<(u32, SBind)>,
    /// Variables known to be in WHNF (or raw) at the current point in this body.
    whnf: crate::fx::FxHashSet<String>,
    /// Where the expression being lowered is (see `Ctx`).
    ctx: Ctx,
    /// The kind of the raw result this body returns (a worker returning its number raw).
    ret_raw: Option<u8>,
    /// The unboxed tuple convention this body returns (a worker returning a 2..=4-field constructor in registers).
    ret_pair: Option<TupleRet>,
    /// The unboxed sum convention this body returns (a worker returning a 2..=4-variant sum in `%r14` + payload regs).
    ret_sum: Option<SumRet>,
}

/// Where an expression is lowered: its result returned from the body, a case scrutinee, or the
/// scrutinee of a case whose binder is raw (which takes a raw result as it is).
#[derive(Clone, Copy, PartialEq, Debug)]
enum Ctx {
    Tail,
    Scrut,
    RawScrut,
}

pub struct Lowering;

pub(crate) struct LoweringEnv {
    pub(crate) index: HashMap<String, u32>,
    /// The functions with workers (see `workers`).
    pub(crate) workers: Workers,
    /// For each worker, which raw parameters are certainly evaluated (vs WHNF-guarded).
    pub(crate) worker_strict: Workers,
    /// Whole-program parameters known to be passed in WHNF at every call site.
    pub(crate) whnf_params_map: HashMap<String, Vec<bool>>,
    /// The parameters the types say are numbers (see `NumericParams`).
    pub(crate) numeric: NumericParams,
    /// The workers that return their result raw, with its kind (see `raw_returns`).
    pub(crate) raw_returns: HashMap<String, u8>,
    /// The workers that return a 2..=4-field constructor unboxed in `(%r14, %rax, %rdx, %rcx)` (see `tuple_returns`).
    pub(crate) pair_returns: HashMap<String, TupleRet>,
    /// The workers that return a 2..=4-variant sum unboxed in `(%r14 = tag, %rax, %rdx, %rcx)` (see `sum_returns`).
    pub(crate) sum_returns: HashMap<String, SumRet>,
    /// Static zero-arity CAF constructor bindings eligible for unboxed `SumRet` exits.
    pub(crate) caf_cons: HashMap<String, CafCon>,
    /// Data constructors with unboxed strict primitive fields.
    pub(crate) unboxed_cons: UnboxedCons,
    /// Number of trailing raw words per unboxed constructor (`unboxed_cons` projection).
    pub(crate) con_raw: HashMap<String, u32>,
    /// Dynamic constructor pointer tags (`numeric.con_tags`).
    pub(crate) con_tags: HashMap<String, (u8, u32)>,
    /// Constructor sibling groups (`numeric.con_groups`).
    pub(crate) con_groups: Vec<Vec<String>>,
}

struct LoweringCtx<'a> {
    env: &'a LoweringEnv,
    /// The stack of bodies being lowered: the innermost is last.
    bodies: Vec<Body>,
    /// The next join point id (unique within the current top-level binding).
    next_join: u32,
}

impl std::ops::Deref for LoweringCtx<'_> {
    type Target = LoweringEnv;
    #[inline]
    fn deref(&self) -> &LoweringEnv {
        self.env
    }
}

impl Body {
    fn new() -> Body {
        // Slot 0 is the closure itself.
        Body {
            locals: HashMap::default(),
            nslots: 1,
            nraw: 0,
            captures: Vec::new(),
            capture_index: HashMap::default(),
            raw_captures: Vec::new(),
            raw_capture_index: HashMap::default(),
            joins: HashMap::default(),
            pending: Vec::new(),
            whnf: crate::fx::FxHashSet::default(),
            ctx: Ctx::Tail,
            ret_raw: None,
            ret_pair: None,
            ret_sum: None,
        }
    }

    fn fresh_slot(&mut self) -> u32 {
        let s = self.nslots;
        self.nslots += 1;
        s
    }
}

/// Infers sound numeric parameter and result kinds for specialized or eta-expanded top-level
/// functions that lack complete typechecker entries in `numeric` (such as `%dspec*`/`%spec*`
/// copies created by `simplify.rs`). Parameter kinds are inferred only for non-escaping functions
/// with at least one non-self caller whose every call passes a provably identical numeric kind.
fn infer_numeric_params(binds: &[TopBind], numeric: &mut NumericParams, unboxed: &UnboxedCons) {
    if std::env::var_os("HSC_NO_INFER_NUM").is_some() {
        return;
    }
    let mut arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bind_idx: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bodies: Vec<(Vec<&str>, &Core)> = Vec::with_capacity(binds.len());
    for (idx, b) in binds.iter().enumerate() {
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        arities.insert(b.name.as_str(), params.len());
        bind_idx.insert(b.name.as_str(), idx);
        bodies.push((params, cur));
    }

    let mut escaped: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
    let mut has_non_self_caller: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();

    #[allow(clippy::too_many_arguments)]
    fn find_escape<'a>(
        e: &'a Core,
        caller: &'a str,
        arities: &HashMap<&'a str, usize>,
        bind_idx: &HashMap<&'a str, usize>,
        shadowed: &mut HashMap<&'a str, usize>,
        escaped: &mut crate::fx::FxHashSet<&'a str>,
        has_non_self: &mut crate::fx::FxHashSet<&'a str>,
        callees: &mut Vec<usize>,
    ) {
        match e {
            Core::Var(v) => {
                if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 {
                    if let Some((&k, _)) = arities.get_key_value(v.as_str()) {
                        escaped.insert(k);
                    }
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 {
                        if let Some((&k, &ar)) = arities.get_key_value(g.as_str()) {
                            if ar > 0 && args.len() >= ar {
                                if k != caller {
                                    has_non_self.insert(k);
                                    if let Some(&gi) = bind_idx.get(k) {
                                        callees.push(gi);
                                    }
                                }
                            } else {
                                escaped.insert(k);
                            }
                            for a in args {
                                find_escape(a, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                            }
                            return;
                        }
                    }
                }
                find_escape(f, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                for a in args {
                    find_escape(a, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                }
            }
            Core::Lam(x, b) => {
                *shadowed.entry(x.as_str()).or_default() += 1;
                find_escape(b, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                *shadowed.get_mut(x.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                for (n, _) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                }
                for (_, r) in bs {
                    find_escape(r, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                }
                find_escape(body, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Case(s, b, alts) => {
                find_escape(s, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                *shadowed.entry(b.as_str()).or_default() += 1;
                for alt in alts {
                    match alt {
                        Alt::Con(_, vars, body) => {
                            for v in vars {
                                *shadowed.entry(v.as_str()).or_default() += 1;
                            }
                            find_escape(body, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                            for v in vars {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            find_escape(body, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                        }
                    }
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    find_escape(a, caller, arities, bind_idx, shadowed, escaped, has_non_self, callees);
                }
            }
        }
    }

    let escape_parts = crate::pool::par_map_chunks(binds, 64, 256, |base, chunk| {
        let mut l_escaped: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
        let mut l_has_non_self: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut chunk_callees: Vec<(usize, Vec<usize>)> = Vec::with_capacity(chunk.len());
        for (offset, b) in chunk.iter().enumerate() {
            shadowed.clear();
            let mut cs = Vec::new();
            find_escape(
                &b.body,
                b.name.as_str(),
                &arities,
                &bind_idx,
                &mut shadowed,
                &mut l_escaped,
                &mut l_has_non_self,
                &mut cs,
            );
            if !cs.is_empty() {
                cs.sort_unstable();
                cs.dedup();
                chunk_callees.push((base + offset, cs));
            }
        }
        (l_escaped, l_has_non_self, chunk_callees)
    });
    let mut callees_of: Vec<Vec<usize>> = vec![Vec::new(); binds.len()];
    let mut callers_of: Vec<Vec<usize>> = vec![Vec::new(); binds.len()];
    for (le, lh, cc) in escape_parts {
        escaped.extend(le);
        has_non_self_caller.extend(lh);
        for (caller_idx, cs) in cc {
            for &callee_idx in &cs {
                callers_of[callee_idx].push(caller_idx);
            }
            callees_of[caller_idx] = cs;
        }
    }

    fn safe_identity(p: &str) -> bool {
        matches!(p, "lazy" | "oneShot" | "inline" | "noinline")
    }

    fn lit_num_kind(l: &Lit) -> u8 {
        match l {
            Lit::Int(_) => NUM_INT,
            Lit::Char(_) => NUM_CHAR,
            Lit::Double(_) => NUM_DOUBLE,
            _ => 0,
        }
    }

    // Meet in the height-2 lattice: None (TOP / unconstrained) > Some(k != 0) > Some(0) (BOTTOM / boxed).
    fn merge_opt(acc: &mut Option<u8>, k: Option<u8>) {
        let Some(kv) = k else { return };
        if kv == 0 {
            *acc = Some(0);
            return;
        }
        match *acc {
            None => *acc = Some(kv),
            Some(prev) if prev == kv => {}
            Some(_) => *acc = Some(0),
        }
    }

    fn expr_kind_opt<'a>(
        e: &'a Core,
        env: &mut HashMap<&'a str, Option<u8>>,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        join_memo: &mut HashMap<usize, bool>,
    ) -> Option<u8> {
        let mut budget = 32usize;
        expr_kind_opt_bounded(e, env, numeric, unboxed, join_memo, &mut budget)
    }

    fn expr_kind_opt_bounded<'a>(
        e: &'a Core,
        env: &mut HashMap<&'a str, Option<u8>>,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        join_memo: &mut HashMap<usize, bool>,
        budget: &mut usize,
    ) -> Option<u8> {
        if *budget == 0 {
            return Some(0);
        }
        *budget -= 1;
        match e {
            Core::Fail(_) => None,
            Core::Lit(l) => Some(lit_num_kind(l)),
            Core::Var(v) => env.get(v.as_str()).copied().unwrap_or(Some(0)),
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => None,
            Core::Prim(p, args) if safe_identity(p) && args.len() == 1 => {
                expr_kind_opt_bounded(&args[0], env, numeric, unboxed, join_memo, budget)
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                expr_kind_opt_bounded(&args[1], env, numeric, unboxed, join_memo, budget)
            }
            Core::Prim(p, _) => Some(prim_numeric_result_kind(p).unwrap_or(0)),
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if !env.contains_key(g.as_str()) {
                        if is_diverging_call(g.as_str(), args.len()) {
                            return None;
                        }
                        if let Some(&(ar, k)) = numeric.results.get(g.as_str()) {
                            if args.len() == ar {
                                return Some(k);
                            }
                        }
                    }
                }
                Some(0)
            }
            Core::Let(bs, body) => {
                let is_j = bs.len() == 1
                    && (matches!(bs[0].1, Core::Lam(..)) || matches!(body.as_ref(), Core::Case(..)))
                    && is_join_memo(bs, body, join_memo);
                if bs.len() == 1 && !matches!(bs[0].1, Core::Lam(..)) && !is_j && !mentions(&bs[0].1, &bs[0].0) {
                    let rk = expr_kind_opt_bounded(&bs[0].1, env, numeric, unboxed, join_memo, budget);
                    let prev = env.insert(bs[0].0.as_str(), rk);
                    let res = expr_kind_opt_bounded(body, env, numeric, unboxed, join_memo, budget);
                    match prev {
                        Some(k) => { env.insert(bs[0].0.as_str(), k); }
                        None => { env.remove(bs[0].0.as_str()); }
                    }
                    res
                } else if is_j {
                    let mut acc = None;
                    let mut cur = &bs[0].1;
                    let mut jps = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        jps.push((p.as_str(), env.insert(p.as_str(), Some(0))));
                        cur = inner;
                    }
                    merge_opt(&mut acc, expr_kind_opt_bounded(cur, env, numeric, unboxed, join_memo, budget));
                    for (p, prev) in jps.into_iter().rev() {
                        match prev {
                            Some(k) => { env.insert(p, k); }
                            None => { env.remove(p); }
                        }
                    }
                    if acc == Some(0) {
                        return Some(0);
                    }
                    let prev_j = env.insert(bs[0].0.as_str(), Some(0));
                    let (jarity, _) = lambdas(&bs[0].1);
                    #[allow(clippy::too_many_arguments)]
                    fn walk_join_ek<'a>(
                        e: &'a Core,
                        jname: &str,
                        jarity: usize,
                        env: &mut HashMap<&'a str, Option<u8>>,
                        numeric: &NumericParams,
                        unboxed: &UnboxedCons,
                        join_memo: &mut HashMap<usize, bool>,
                        budget: &mut usize,
                        acc: &mut Option<u8>,
                    ) {
                        if *acc == Some(0) || *budget == 0 {
                            if *budget == 0 {
                                *acc = Some(0);
                            }
                            return;
                        }
                        *budget -= 1;
                        match e {
                            Core::Var(v) if v.as_str() == jname && jarity == 0 => {}
                            Core::App(..) => {
                                let (f, args) = spine(e);
                                if matches!(f, Core::Var(v) if v.as_str() == jname) && args.len() == jarity {
                                    return;
                                }
                                merge_opt(acc, expr_kind_opt_bounded(e, env, numeric, unboxed, join_memo, budget));
                            }
                            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                                walk_join_ek(&args[1], jname, jarity, env, numeric, unboxed, join_memo, budget, acc);
                            }
                            Core::Prim(p, args) if safe_identity(p) && args.len() == 1 => {
                                walk_join_ek(&args[0], jname, jarity, env, numeric, unboxed, join_memo, budget, acc);
                            }
                            Core::Case(s, b, alts) => {
                                let sk = expr_kind_opt_bounded(s, env, numeric, unboxed, join_memo, budget);
                                let prev_b = env.insert(b.as_str(), sk);
                                let br_kind = match s.as_ref() {
                                    Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                                    _ => None,
                                };
                                for alt in alts {
                                    if *acc == Some(0) {
                                        break;
                                    }
                                    match alt {
                                        Alt::Con(c, vars, rhs) => {
                                            let layout = unboxed.get(c.as_str()).filter(|l| l.arity == vars.len());
                                            let mut vs = Vec::with_capacity(vars.len());
                                            for (i, v) in vars.iter().enumerate() {
                                                let vk = if let Some(l) = layout {
                                                    l.field_kinds[i]
                                                } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                                    br_kind.unwrap_or(0)
                                                } else {
                                                    0
                                                };
                                                vs.push((v.as_str(), env.insert(v.as_str(), Some(vk))));
                                            }
                                            walk_join_ek(rhs, jname, jarity, env, numeric, unboxed, join_memo, budget, acc);
                                            for (v, prev) in vs.into_iter().rev() {
                                                match prev {
                                                    Some(k) => { env.insert(v, k); }
                                                    None => { env.remove(v); }
                                                }
                                            }
                                        }
                                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                            walk_join_ek(rhs, jname, jarity, env, numeric, unboxed, join_memo, budget, acc);
                                        }
                                    }
                                }
                                match prev_b {
                                    Some(k) => { env.insert(b.as_str(), k); }
                                    None => { env.remove(b.as_str()); }
                                }
                            }
                            _ => merge_opt(acc, expr_kind_opt_bounded(e, env, numeric, unboxed, join_memo, budget)),
                        }
                    }
                    walk_join_ek(body, bs[0].0.as_str(), jarity, env, numeric, unboxed, join_memo, budget, &mut acc);
                    match prev_j {
                        Some(k) => { env.insert(bs[0].0.as_str(), k); }
                        None => { env.remove(bs[0].0.as_str()); }
                    }
                    acc
                } else {
                    let mut saved = Vec::with_capacity(bs.len());
                    for (n, _) in bs {
                        saved.push((n.as_str(), env.insert(n.as_str(), Some(0))));
                    }
                    let res = expr_kind_opt_bounded(body, env, numeric, unboxed, join_memo, budget);
                    for (n, prev) in saved.into_iter().rev() {
                        match prev {
                            Some(k) => { env.insert(n, k); }
                            None => { env.remove(n); }
                        }
                    }
                    res
                }
            }
            Core::Case(s, b, alts) => {
                let sk = expr_kind_opt_bounded(s, env, numeric, unboxed, join_memo, budget);
                let mut op_updated: Vec<(&str, Option<u8>)> = Vec::new();
                if let Core::Prim(p, args) = s.as_ref() {
                    for (i, a) in args.iter().enumerate() {
                        if let Core::Var(v) = a {
                            let k = prim_operand_num_kind(p, i);
                            if k != 0 {
                                if let Some(&cur) = env.get(v.as_str()) {
                                    if cur.is_none() || cur == Some(0) {
                                        env.insert(v.as_str(), Some(k));
                                        op_updated.push((v.as_str(), cur));
                                    }
                                }
                            }
                        }
                    }
                }
                let prev_b = env.insert(b.as_str(), sk);
                let br_kind = match s.as_ref() {
                    Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                    _ => None,
                };
                let mut acc = None;
                for alt in alts {
                    if acc == Some(0) {
                        break;
                    }
                    match alt {
                        Alt::Con(c, vars, rhs) => {
                            let layout = unboxed.get(c.as_str()).filter(|l| l.arity == vars.len());
                            let mut vs = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                let vk = if let Some(l) = layout {
                                    l.field_kinds[i]
                                } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                    br_kind.unwrap_or(0)
                                } else {
                                    0
                                };
                                vs.push((v.as_str(), env.insert(v.as_str(), Some(vk))));
                            }
                            merge_opt(&mut acc, expr_kind_opt_bounded(rhs, env, numeric, unboxed, join_memo, budget));
                            for (v, prev) in vs.into_iter().rev() {
                                match prev {
                                    Some(k) => { env.insert(v, k); }
                                    None => { env.remove(v); }
                                }
                            }
                        }
                        Alt::Lit(lit, rhs) => {
                            let lk = lit_num_kind(lit);
                            let mut lit_ref: Option<(&str, Option<u8>)> = None;
                            let mut lit_b_ref: Option<Option<u8>> = None;
                            if lk != 0 {
                                if sk.is_none() || sk == Some(0) {
                                    lit_b_ref = env.insert(b.as_str(), Some(lk));
                                }
                                if let Core::Var(sv) = s.as_ref() {
                                    if sv.as_str() != b.as_str() {
                                        if let Some(&cur) = env.get(sv.as_str()) {
                                            if cur.is_none() || cur == Some(0) {
                                                env.insert(sv.as_str(), Some(lk));
                                                lit_ref = Some((sv.as_str(), cur));
                                            }
                                        }
                                    }
                                }
                            }
                            merge_opt(&mut acc, expr_kind_opt_bounded(rhs, env, numeric, unboxed, join_memo, budget));
                            if let Some((sv, old)) = lit_ref {
                                env.insert(sv, old);
                            }
                            if let Some(old_b) = lit_b_ref {
                                env.insert(b.as_str(), old_b);
                            }
                        }
                        Alt::Default(rhs) => {
                            merge_opt(&mut acc, expr_kind_opt_bounded(rhs, env, numeric, unboxed, join_memo, budget));
                        }
                    }
                }
                match prev_b {
                    Some(k) => { env.insert(b.as_str(), k); }
                    None => { env.remove(b.as_str()); }
                }
                for (v, old) in op_updated.into_iter().rev() {
                    env.insert(v, old);
                }
                acc
            }
            Core::Lam(..) | Core::Con(..) => Some(0),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn infer_ret_kind<'a>(
        e: &'a Core,
        self_name: &str,
        self_arity: usize,
        env: &mut HashMap<&'a str, Option<u8>>,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        join_memo: &mut HashMap<usize, bool>,
        acc: &mut Option<u8>,
    ) {
        if *acc == Some(0) {
            return;
        }
        match e {
            Core::Fail(_) => {}
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => {}
            Core::Prim(p, args) if safe_identity(p) && args.len() == 1 => {
                infer_ret_kind(&args[0], self_name, self_arity, env, numeric, unboxed, join_memo, acc);
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                infer_ret_kind(&args[1], self_name, self_arity, env, numeric, unboxed, join_memo, acc);
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if !env.contains_key(g.as_str()) {
                        if is_diverging_call(g.as_str(), args.len()) {
                            return;
                        }
                        if g.as_str() == self_name && args.len() == self_arity {
                            return;
                        }
                    }
                }
                merge_opt(acc, expr_kind_opt(e, env, numeric, unboxed, join_memo));
            }
            Core::Let(bs, body) => {
                let mut saved = Vec::with_capacity(bs.len());
                let is_j = bs.len() == 1 && is_join_memo(bs, body, join_memo);
                if is_j {
                    let mut cur = &bs[0].1;
                    let mut jps = Vec::new();
                    while let Core::Lam(p, inner) = cur {
                        jps.push((p.as_str(), env.insert(p.as_str(), Some(0))));
                        cur = inner;
                    }
                    infer_ret_kind(cur, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                    for (p, prev) in jps.into_iter().rev() {
                        match prev {
                            Some(k) => { env.insert(p, k); }
                            None => { env.remove(p); }
                        }
                    }
                }
                for (n, r) in bs {
                    let k = if bs.len() == 1 && !matches!(r, Core::Lam(..)) && !is_j && !mentions(r, n) {
                        expr_kind_opt(r, env, numeric, unboxed, join_memo)
                    } else {
                        Some(0)
                    };
                    saved.push((n.as_str(), env.insert(n.as_str(), k)));
                }
                if !is_j {
                    infer_ret_kind(body, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                } else {
                    // Join calls inside `body` jump to `bs[0]` already checked above; only non-join exits matter.
                    #[allow(clippy::too_many_arguments)]
                    fn walk_join_body<'a>(
                        e: &'a Core,
                        jname: &str,
                        jarity: usize,
                        self_name: &str,
                        self_arity: usize,
                        env: &mut HashMap<&'a str, Option<u8>>,
                        numeric: &NumericParams,
                        unboxed: &UnboxedCons,
                        join_memo: &mut HashMap<usize, bool>,
                        acc: &mut Option<u8>,
                    ) {
                        if *acc == Some(0) {
                            return;
                        }
                        match e {
                            Core::Var(v) if v.as_str() == jname && jarity == 0 => {}
                            Core::App(..) => {
                                let (f, args) = spine(e);
                                if matches!(f, Core::Var(v) if v.as_str() == jname) && args.len() == jarity {
                                    return;
                                }
                                infer_ret_kind(e, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                            }
                            Core::Case(s, b, alts) => {
                                let sk = expr_kind_opt(s, env, numeric, unboxed, join_memo);
                                let mut op_updated: Vec<(&str, Option<u8>)> = Vec::new();
                                if let Core::Prim(p, args) = s.as_ref() {
                                    for (i, a) in args.iter().enumerate() {
                                        if let Core::Var(v) = a {
                                            let k = prim_operand_num_kind(p, i);
                                            if k != 0 {
                                                if let Some(&cur) = env.get(v.as_str()) {
                                                    if cur.is_none() || cur == Some(0) {
                                                        env.insert(v.as_str(), Some(k));
                                                        op_updated.push((v.as_str(), cur));
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                                let prev_b = env.insert(b.as_str(), sk);
                                let br_kind = match s.as_ref() {
                                    Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                                    _ => None,
                                };
                                for alt in alts {
                                    match alt {
                                        Alt::Con(c, vars, rhs) => {
                                            let layout = unboxed.get(c.as_str()).filter(|l| l.arity == vars.len());
                                            let mut vs = Vec::with_capacity(vars.len());
                                            for (i, v) in vars.iter().enumerate() {
                                                let vk = if let Some(l) = layout {
                                                    l.field_kinds[i]
                                                } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                                    br_kind.unwrap_or(0)
                                                } else {
                                                    0
                                                };
                                                vs.push((v.as_str(), env.insert(v.as_str(), Some(vk))));
                                            }
                                            walk_join_body(rhs, jname, jarity, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                                            for (v, prev) in vs.into_iter().rev() {
                                                match prev {
                                                    Some(k) => { env.insert(v, k); }
                                                    None => { env.remove(v); }
                                                }
                                            }
                                        }
                                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                                            walk_join_body(rhs, jname, jarity, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                                        }
                                    }
                                }
                                match prev_b {
                                    Some(k) => { env.insert(b.as_str(), k); }
                                    None => { env.remove(b.as_str()); }
                                }
                                for (v, old) in op_updated.into_iter().rev() {
                                    env.insert(v, old);
                                }
                            }
                            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                                walk_join_body(&args[1], jname, jarity, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                            }
                            Core::Prim(p, args) if safe_identity(p) && args.len() == 1 => {
                                walk_join_body(&args[0], jname, jarity, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                            }
                            _ => infer_ret_kind(e, self_name, self_arity, env, numeric, unboxed, join_memo, acc),
                        }
                    }
                    let (jarity, _) = lambdas(&bs[0].1);
                    walk_join_body(body, bs[0].0.as_str(), jarity, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                }
                for (n, prev) in saved.into_iter().rev() {
                    match prev {
                        Some(k) => { env.insert(n, k); }
                        None => { env.remove(n); }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                let sk = expr_kind_opt(s, env, numeric, unboxed, join_memo);
                let mut op_updated: Vec<(&str, Option<u8>)> = Vec::new();
                if let Core::Prim(p, args) = s.as_ref() {
                    for (i, a) in args.iter().enumerate() {
                        if let Core::Var(v) = a {
                            let k = prim_operand_num_kind(p, i);
                            if k != 0 {
                                if let Some(&cur) = env.get(v.as_str()) {
                                    if cur.is_none() || cur == Some(0) {
                                        env.insert(v.as_str(), Some(k));
                                        op_updated.push((v.as_str(), cur));
                                    }
                                }
                            }
                        }
                    }
                }
                let prev_b = env.insert(b.as_str(), sk);
                let br_kind = match s.as_ref() {
                    Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                    _ => None,
                };
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, rhs) => {
                            let layout = unboxed.get(c.as_str()).filter(|l| l.arity == vars.len());
                            let mut vs = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                let vk = if let Some(l) = layout {
                                    l.field_kinds[i]
                                } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                    br_kind.unwrap_or(0)
                                } else {
                                    0
                                };
                                vs.push((v.as_str(), env.insert(v.as_str(), Some(vk))));
                            }
                            infer_ret_kind(rhs, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                            for (v, prev) in vs.into_iter().rev() {
                                match prev {
                                    Some(k) => { env.insert(v, k); }
                                    None => { env.remove(v); }
                                }
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            infer_ret_kind(rhs, self_name, self_arity, env, numeric, unboxed, join_memo, acc);
                        }
                    }
                }
                match prev_b {
                    Some(k) => { env.insert(b.as_str(), k); }
                    None => { env.remove(b.as_str()); }
                }
                for (v, old) in op_updated.into_iter().rev() {
                    env.insert(v, old);
                }
            }
            _ => merge_opt(acc, expr_kind_opt(e, env, numeric, unboxed, join_memo)),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn scan_call_kinds<'a>(
        e: &'a Core,
        caller: &'a str,
        caller_params: &[&'a str],
        env: &mut HashMap<&'a str, Option<u8>>,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        join_memo: &mut HashMap<usize, bool>,
        cand_idx: &HashMap<&str, (usize, usize)>,
        cands: &mut HashMap<usize, Vec<Option<u8>>>,
        called_cids: &mut crate::fx::FxHashSet<usize>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    if !env.contains_key(g.as_str()) {
                        if let Some(&(cid, ar)) = cand_idx.get(g.as_str()) {
                            if args.len() >= ar {
                                called_cids.insert(cid);
                                let mut arg_kinds: Vec<Option<u8>> = Vec::with_capacity(ar);
                                for (i, a) in args.iter().take(ar).enumerate() {
                                    if g.as_str() == caller
                                        && matches!(a, Core::Var(v) if caller_params.get(i).copied() == Some(v.as_str()))
                                    {
                                        arg_kinds.push(None);
                                    } else {
                                        arg_kinds.push(expr_kind_opt(a, env, numeric, unboxed, join_memo));
                                    }
                                }
                                let kinds = cands.entry(cid).or_insert_with(|| vec![None; ar]);
                                for (dst, k) in kinds.iter_mut().zip(arg_kinds) {
                                    if *dst != Some(0) {
                                        merge_opt(dst, k);
                                    }
                                }
                            }
                        }
                    }
                }
                scan_call_kinds(f, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                for a in args {
                    scan_call_kinds(a, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                }
            }
            Core::Lam(x, b) => {
                let prev = env.insert(x.as_str(), Some(0));
                scan_call_kinds(b, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                match prev {
                    Some(k) => { env.insert(x.as_str(), k); }
                    None => { env.remove(x.as_str()); }
                }
            }
            Core::Let(bs, body) => {
                let mut saved = Vec::with_capacity(bs.len());
                for (n, _) in bs {
                    saved.push((n.as_str(), env.insert(n.as_str(), Some(0))));
                }
                for (n, r) in bs {
                    scan_call_kinds(r, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                    if bs.len() == 1 && !matches!(r, Core::Lam(..)) && !mentions(r, n) {
                        let k = expr_kind_opt(r, env, numeric, unboxed, join_memo);
                        env.insert(n.as_str(), k);
                    }
                }
                scan_call_kinds(body, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                for (n, prev) in saved.into_iter().rev() {
                    match prev {
                        Some(k) => { env.insert(n, k); }
                        None => { env.remove(n); }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                scan_call_kinds(s, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                let sk = expr_kind_opt(s, env, numeric, unboxed, join_memo);
                let mut op_updated: Vec<(&str, Option<u8>)> = Vec::new();
                if let Core::Prim(p, args) = s.as_ref() {
                    for (i, a) in args.iter().enumerate() {
                        if let Core::Var(v) = a {
                            let k = prim_operand_num_kind(p, i);
                            if k != 0 {
                                if let Some(&cur) = env.get(v.as_str()) {
                                    if cur.is_none() || cur == Some(0) {
                                        env.insert(v.as_str(), Some(k));
                                        op_updated.push((v.as_str(), cur));
                                    }
                                }
                            }
                        }
                    }
                }
                let prev_b = env.insert(b.as_str(), sk);
                let br_kind = match s.as_ref() {
                    Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                    _ => None,
                };
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, rhs) => {
                            let layout = unboxed.get(c.as_str()).filter(|l| l.arity == vars.len());
                            let mut vs = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                let vk = if let Some(l) = layout {
                                    l.field_kinds[i]
                                } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                    br_kind.unwrap_or(0)
                                } else {
                                    0
                                };
                                vs.push((v.as_str(), env.insert(v.as_str(), Some(vk))));
                            }
                            scan_call_kinds(rhs, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                            for (v, prev) in vs.into_iter().rev() {
                                match prev {
                                    Some(k) => { env.insert(v, k); }
                                    None => { env.remove(v); }
                                }
                            }
                        }
                        Alt::Lit(lit, rhs) => {
                            let lk = lit_num_kind(lit);
                            let mut lit_ref: Option<(&str, Option<u8>)> = None;
                            let mut lit_b_ref: Option<Option<u8>> = None;
                            if lk != 0 {
                                if sk.is_none() || sk == Some(0) {
                                    lit_b_ref = env.insert(b.as_str(), Some(lk));
                                }
                                if let Core::Var(sv) = s.as_ref() {
                                    if sv.as_str() != b.as_str() {
                                        if let Some(&cur) = env.get(sv.as_str()) {
                                            if cur.is_none() || cur == Some(0) {
                                                env.insert(sv.as_str(), Some(lk));
                                                lit_ref = Some((sv.as_str(), cur));
                                            }
                                        }
                                    }
                                }
                            }
                            scan_call_kinds(rhs, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                            if let Some((sv, old)) = lit_ref {
                                env.insert(sv, old);
                            }
                            if let Some(old_b) = lit_b_ref {
                                env.insert(b.as_str(), old_b);
                            }
                        }
                        Alt::Default(rhs) => {
                            scan_call_kinds(rhs, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                        }
                    }
                }
                match prev_b {
                    Some(k) => { env.insert(b.as_str(), k); }
                    None => { env.remove(b.as_str()); }
                }
                for (v, old) in op_updated.into_iter().rev() {
                    env.insert(v, old);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_call_kinds(a, caller, caller_params, env, numeric, unboxed, join_memo, cand_idx, cands, called_cids);
                }
            }
        }
    }

    let mut ret_worklist: Vec<usize> = (0..binds.len())
        .filter(|&i| {
            let arity = bodies[i].0.len();
            arity > 0 && !numeric.results.get(&binds[i].name).is_some_and(|&(n, _)| n == arity)
        })
        .collect();
    let mut in_ret_worklist = vec![false; binds.len()];

    for _outer in 0..8 {
        let mut grew = false;
        // 1. Infer missing/eta-expanded numeric results from tail exits via a caller worklist.
        for _ret_round in 0..16 {
            if ret_worklist.is_empty() {
                break;
            }
            let batch = std::mem::take(&mut ret_worklist);
            for &i in &batch {
                in_ret_worklist[i] = false;
            }
            let res_parts: Vec<Vec<(usize, (usize, u8))>> = if batch.len() >= 128 {
                crate::pool::par_map_chunks(&batch, 64, 256, |_, chunk| {
                    let mut local = Vec::new();
                    let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                    let mut join_memo: HashMap<usize, bool> = HashMap::default();
                    for &idx in chunk {
                        let b = &binds[idx];
                        let (params, body) = &bodies[idx];
                        let arity = params.len();
                        if arity == 0 || numeric.results.get(&b.name).is_some_and(|&(n, _)| n == arity) {
                            continue;
                        }
                        env.clear();
                        join_memo.clear();
                        let pks = numeric.params.get(&b.name);
                        for (i, &p) in params.iter().enumerate() {
                            env.insert(p, Some(pks.and_then(|ks| ks.get(i).copied()).unwrap_or(0)));
                        }
                        let mut acc = None;
                        infer_ret_kind(body, b.name.as_str(), arity, &mut env, numeric, unboxed, &mut join_memo, &mut acc);
                        if let Some(k) = acc.filter(|&k| k != 0) {
                            local.push((idx, (arity, k)));
                        }
                    }
                    local
                })
            } else {
                let mut local = Vec::new();
                let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                let mut join_memo: HashMap<usize, bool> = HashMap::default();
                for &idx in &batch {
                    let b = &binds[idx];
                    let (params, body) = &bodies[idx];
                    let arity = params.len();
                    if arity == 0 || numeric.results.get(&b.name).is_some_and(|&(n, _)| n == arity) {
                        continue;
                    }
                    env.clear();
                    join_memo.clear();
                    let pks = numeric.params.get(&b.name);
                    for (i, &p) in params.iter().enumerate() {
                        env.insert(p, Some(pks.and_then(|ks| ks.get(i).copied()).unwrap_or(0)));
                    }
                    let mut acc = None;
                    infer_ret_kind(body, b.name.as_str(), arity, &mut env, numeric, unboxed, &mut join_memo, &mut acc);
                    if let Some(k) = acc.filter(|&k| k != 0) {
                        local.push((idx, (arity, k)));
                    }
                }
                vec![local]
            };
            let mut ret_grew = false;
            for part in res_parts {
                for (idx, res) in part {
                    numeric.results.insert(binds[idx].name.clone(), res);
                    ret_grew = true;
                    grew = true;
                    for &caller_idx in &callers_of[idx] {
                        let carity = bodies[caller_idx].0.len();
                        if carity > 0
                            && !in_ret_worklist[caller_idx]
                            && !numeric.results.get(&binds[caller_idx].name).is_some_and(|&(n, _)| n == carity)
                        {
                            in_ret_worklist[caller_idx] = true;
                            ret_worklist.push(caller_idx);
                        }
                    }
                }
            }
            if !ret_grew {
                break;
            }
        }

        // 2. Optimistic reachable greatest-fixed-point inference of numeric params for
        // non-escaping functions with unknown (`0`) entries. Handles arbitrary call-chain depth
        // and mutually recursive non-escaping helper clusters (e.g. lexer/parser state machines).
        let mut cand_names: Vec<(&str, usize, usize)> = Vec::new();
        let mut cand_idx: HashMap<&str, (usize, usize)> = HashMap::default();
        let mut is_cand_by_idx = vec![false; binds.len()];
        for (idx, b) in binds.iter().enumerate() {
            let f = b.name.as_str();
            let arity = bodies[idx].0.len();
            let is_cand = arity > 0
                && !escaped.contains(f)
                && has_non_self_caller.contains(f)
                && !crate::native::RTS_GLOBALS.contains(&f)
                && f != "hsc$main"
                && f != "Main.main"
                && f != crate::core::MAIN_ENTRY
                && match numeric.params.get(f) {
                    None => true,
                    Some(ks) => ks.len() < arity || ks.iter().take(arity).any(|&k| k == 0),
                };
            if is_cand {
                let cid = cand_names.len();
                cand_names.push((f, arity, idx));
                cand_idx.insert(f, (cid, arity));
                is_cand_by_idx[idx] = true;
            }
        }
        if !cand_names.is_empty() {
            // Only scan seed bindings that actually call at least one candidate function.
            let seed_indices: Vec<usize> = (0..binds.len())
                .filter(|&i| !is_cand_by_idx[i] && callees_of[i].iter().any(|&c| is_cand_by_idx[c]))
                .collect();

            // Locked prior kinds (`!= 0`) stay fixed; unknown (`0`) slots start at `None` (TOP).
            let locked: Vec<Vec<u8>> = cand_names
                .iter()
                .map(|&(f, ar, _)| {
                    let existing = numeric.params.get(f);
                    (0..ar)
                        .map(|i| existing.and_then(|ks| ks.get(i).copied()).unwrap_or(0))
                        .collect()
                })
                .collect();
            let mut param_state: Vec<Vec<Option<u8>>> = locked
                .iter()
                .map(|ks| ks.iter().map(|&k| if k != 0 { Some(k) } else { None }).collect())
                .collect();
            let mut reached = vec![false; cand_names.len()];
            let mut dirty: Vec<usize> = Vec::new();
            let mut in_dirty = vec![false; cand_names.len()];

            let apply_updates = |updates: Vec<(HashMap<usize, Vec<Option<u8>>>, crate::fx::FxHashSet<usize>)>,
                                 locked: &[Vec<u8>],
                                 param_state: &mut [Vec<Option<u8>>],
                                 reached: &mut [bool],
                                 dirty: &mut Vec<usize>,
                                 in_dirty: &mut [bool]| {
                for (local_cands, called) in updates {
                    for cid in called {
                        if !reached[cid] {
                            reached[cid] = true;
                            if !in_dirty[cid] {
                                in_dirty[cid] = true;
                                dirty.push(cid);
                            }
                        }
                    }
                    for (cid, kinds) in local_cands {
                        let st = &mut param_state[cid];
                        let lk = &locked[cid];
                        let mut changed = false;
                        for i in 0..st.len() {
                            if lk[i] != 0 || st[i] == Some(0) {
                                continue;
                            }
                            let before = st[i];
                            merge_opt(&mut st[i], kinds[i]);
                            if st[i] != before {
                                changed = true;
                            }
                        }
                        if changed && !in_dirty[cid] {
                            in_dirty[cid] = true;
                            dirty.push(cid);
                        }
                    }
                }
            };

            // Round 0: scan all seed bindings that reference at least one candidate.
            let seed_updates = if seed_indices.len() >= 128 {
                crate::pool::par_map_chunks(&seed_indices, 64, 256, |_, chunk| {
                    let mut local_cands: HashMap<usize, Vec<Option<u8>>> = HashMap::default();
                    let mut called: crate::fx::FxHashSet<usize> = crate::fx::FxHashSet::default();
                    let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                    let mut join_memo: HashMap<usize, bool> = HashMap::default();
                    for &idx in chunk {
                        let b = &binds[idx];
                        let (params, body) = &bodies[idx];
                        env.clear();
                        join_memo.clear();
                        let pks = numeric.params.get(&b.name);
                        for (i, &p) in params.iter().enumerate() {
                            env.insert(p, Some(pks.and_then(|ks| ks.get(i).copied()).unwrap_or(0)));
                        }
                        scan_call_kinds(
                            body,
                            b.name.as_str(),
                            params,
                            &mut env,
                            numeric,
                            unboxed,
                            &mut join_memo,
                            &cand_idx,
                            &mut local_cands,
                            &mut called,
                        );
                    }
                    (local_cands, called)
                })
            } else {
                let mut local_cands: HashMap<usize, Vec<Option<u8>>> = HashMap::default();
                let mut called: crate::fx::FxHashSet<usize> = crate::fx::FxHashSet::default();
                let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                let mut join_memo: HashMap<usize, bool> = HashMap::default();
                for &idx in &seed_indices {
                    let b = &binds[idx];
                    let (params, body) = &bodies[idx];
                    env.clear();
                    join_memo.clear();
                    let pks = numeric.params.get(&b.name);
                    for (i, &p) in params.iter().enumerate() {
                        env.insert(p, Some(pks.and_then(|ks| ks.get(i).copied()).unwrap_or(0)));
                    }
                    scan_call_kinds(
                        body,
                        b.name.as_str(),
                        params,
                        &mut env,
                        numeric,
                        unboxed,
                        &mut join_memo,
                        &cand_idx,
                        &mut local_cands,
                        &mut called,
                    );
                }
                vec![(local_cands, called)]
            };
            apply_updates(
                seed_updates,
                &locked,
                &mut param_state,
                &mut reached,
                &mut dirty,
                &mut in_dirty,
            );

            // Subsequent rounds: re-scan only candidates that became newly reached or whose
            // inferred parameter kinds refined/degraded since last scanned.
            let mut converged = dirty.is_empty();
            for _round in 0..64 {
                if dirty.is_empty() {
                    converged = true;
                    break;
                }
                let batch = std::mem::take(&mut dirty);
                for &cid in &batch {
                    in_dirty[cid] = false;
                }
                let batch_updates = if batch.len() >= 64 {
                    crate::pool::par_map_chunks(&batch, 32, 128, |_, chunk| {
                        let mut local_cands: HashMap<usize, Vec<Option<u8>>> = HashMap::default();
                        let mut called: crate::fx::FxHashSet<usize> = crate::fx::FxHashSet::default();
                        let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                        let mut join_memo: HashMap<usize, bool> = HashMap::default();
                        for &cid in chunk {
                            let idx = cand_names[cid].2;
                            let b = &binds[idx];
                            let (params, body) = &bodies[idx];
                            env.clear();
                            join_memo.clear();
                            let st = &param_state[cid];
                            for (i, &p) in params.iter().enumerate() {
                                env.insert(p, st[i]);
                            }
                            scan_call_kinds(
                                body,
                                b.name.as_str(),
                                params,
                                &mut env,
                                numeric,
                                unboxed,
                                &mut join_memo,
                                &cand_idx,
                                &mut local_cands,
                                &mut called,
                            );
                        }
                        (local_cands, called)
                    })
                } else {
                    let mut local_cands: HashMap<usize, Vec<Option<u8>>> = HashMap::default();
                    let mut called: crate::fx::FxHashSet<usize> = crate::fx::FxHashSet::default();
                    let mut env: HashMap<&str, Option<u8>> = HashMap::default();
                    let mut join_memo: HashMap<usize, bool> = HashMap::default();
                    for &cid in &batch {
                        let idx = cand_names[cid].2;
                        let b = &binds[idx];
                        let (params, body) = &bodies[idx];
                        env.clear();
                        join_memo.clear();
                        let st = &param_state[cid];
                        for (i, &p) in params.iter().enumerate() {
                            env.insert(p, st[i]);
                        }
                        scan_call_kinds(
                            body,
                            b.name.as_str(),
                            params,
                            &mut env,
                            numeric,
                            unboxed,
                            &mut join_memo,
                            &cand_idx,
                            &mut local_cands,
                            &mut called,
                        );
                    }
                    vec![(local_cands, called)]
                };
                apply_updates(
                    batch_updates,
                    &locked,
                    &mut param_state,
                    &mut reached,
                    &mut dirty,
                    &mut in_dirty,
                );
                if dirty.is_empty() {
                    converged = true;
                    break;
                }
            }

            if converged {
                for (cid, &(f, ar, idx)) in cand_names.iter().enumerate() {
                    if !reached[cid] {
                        continue;
                    }
                    let existing = numeric.params.get(f);
                    let mut merged: Vec<u8> = existing.cloned().unwrap_or_default();
                    merged.resize(ar, 0);
                    let mut any_new = false;
                    for (i, &slot) in param_state[cid].iter().enumerate() {
                        if merged[i] == 0 {
                            if let Some(k) = slot.filter(|&k| k != 0) {
                                merged[i] = k;
                                any_new = true;
                            }
                        }
                    }
                    if any_new {
                        numeric.params.insert(f.to_string(), merged);
                        grew = true;
                        if !in_ret_worklist[idx]
                            && !numeric.results.get(f).is_some_and(|&(n, _)| n == ar)
                        {
                            in_ret_worklist[idx] = true;
                            ret_worklist.push(idx);
                        }
                    }
                }
            }
        }
        if !grew {
            break;
        }
    }
}

/// Whole-program greatest-fixed-point analysis finding, for each non-escaping top-level function
/// `f`, which parameters `i` are guaranteed to already be in WHNF at every call site of `f`.
/// Also infers guaranteed-WHNF constructor fields for non-escaping constructors so unpacked fields
/// (e.g. `STUArray`'s `MutableByteArray#`) propagate WHNF knowledge into inner loops.
fn compute_whnf_params(
    binds: &[TopBind],
    numeric: &NumericParams,
    unboxed: &UnboxedCons,
) -> HashMap<String, Vec<bool>> {
    let mut arities: HashMap<&str, usize> = crate::fx::map_with_capacity(binds.len());
    let mut bodies: HashMap<&str, (Vec<&str>, &Core)> = crate::fx::map_with_capacity(binds.len());
    for b in binds {
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        arities.insert(b.name.as_str(), params.len());
        bodies.insert(b.name.as_str(), (params, cur));
    }

    #[inline]
    fn may_be_con_name(s: &str) -> bool {
        let base = match s.rsplit_once('.') {
            Some((_, b)) => b,
            None => s,
        };
        !matches!(base.as_bytes().first(), None | Some(b'a'..=b'z' | b'_'))
    }

    #[inline]
    fn push_shadow<'a>(shadowed: &mut HashMap<&'a str, usize>, name: &'a str, track: bool) -> bool {
        if track {
            *shadowed.entry(name).or_insert(0) += 1;
            true
        } else {
            false
        }
    }

    #[inline]
    fn pop_shadow(shadowed: &mut HashMap<&str, usize>, name: &str, tracked: bool) {
        if tracked {
            if let Some(c) = shadowed.get_mut(name) {
                *c -= 1;
                if *c == 0 {
                    shadowed.remove(name);
                }
            }
        }
    }

    let any_unqual_arity = arities.keys().any(|k| !k.contains('.'));
    let mut escaped: HashSet<&str> = HashSet::default();
    let mut has_non_self: HashSet<&str> = HashSet::default();
    let mut con_arity: HashMap<&str, usize> = HashMap::default();
    let mut con_bad: HashSet<&str> = HashSet::default();
    let mut con_users: HashMap<&str, Vec<&str>> = HashMap::default();

    #[inline]
    fn track_scan(x: &str, any_unqual_arity: bool, arities: &HashMap<&str, usize>) -> bool {
        ((any_unqual_arity || x.contains('.')) && arities.contains_key(x)) || may_be_con_name(x)
    }

    #[allow(clippy::too_many_arguments)]
    fn scan<'a>(
        e: &'a Core,
        owner: &'a str,
        any_unqual_arity: bool,
        arities: &HashMap<&'a str, usize>,
        shadowed: &mut HashMap<&'a str, usize>,
        escaped: &mut HashSet<&'a str>,
        has_non_self: &mut HashSet<&'a str>,
        con_arity: &mut HashMap<&'a str, usize>,
        con_bad: &mut HashSet<&'a str>,
        con_users: &mut HashMap<&'a str, Vec<&'a str>>,
    ) {
        match e {
            Core::Lit(_) | Core::Fail(_) => {}
            Core::Var(v) => {
                let vs = v.as_str();
                let is_top = (any_unqual_arity || vs.contains('.')) && arities.contains_key(vs);
                let is_con = may_be_con_name(vs);
                if (is_top || is_con) && (shadowed.is_empty() || !shadowed.contains_key(vs)) {
                    if is_top {
                        escaped.insert(vs);
                    }
                    if is_con {
                        con_bad.insert(vs);
                    }
                }
            }
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    let gs = g.as_str();
                    if (any_unqual_arity || gs.contains('.'))
                        && (shadowed.is_empty() || !shadowed.contains_key(gs))
                    {
                        if let Some((&gk, &ar)) = arities.get_key_value(gs) {
                            if ar > 0 && args.len() >= ar {
                                if gk != owner {
                                    has_non_self.insert(gk);
                                }
                                for a in args {
                                    scan(a, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                                }
                                return;
                            }
                            escaped.insert(gk);
                        }
                    }
                }
                scan(f, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                for a in args {
                    scan(a, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                }
            }
            Core::Lam(p, body) => {
                let tr = push_shadow(shadowed, p.as_str(), track_scan(p.as_str(), any_unqual_arity, arities));
                scan(body, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                pop_shadow(shadowed, p.as_str(), tr);
            }
            Core::Let(lbs, body) => {
                let mut trs = Vec::new();
                for (n, _) in lbs {
                    if push_shadow(shadowed, n.as_str(), track_scan(n.as_str(), any_unqual_arity, arities)) {
                        trs.push(n.as_str());
                    }
                }
                for (_, r) in lbs {
                    scan(r, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                }
                scan(body, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                for n in trs {
                    pop_shadow(shadowed, n, true);
                }
            }
            Core::Case(s, b, alts) => {
                scan(s, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                let tr_b = push_shadow(shadowed, b.as_str(), track_scan(b.as_str(), any_unqual_arity, arities));
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, body) => {
                            if !c.starts_with("Builtin.") && !crate::native::RTS_CONS.contains(&c.as_str()) {
                                let u = con_users.entry(c.as_str()).or_default();
                                if u.last().copied() != Some(owner) {
                                    u.push(owner);
                                }
                            }
                            let mut tr_v = Vec::new();
                            for v in vars {
                                if push_shadow(shadowed, v.as_str(), track_scan(v.as_str(), any_unqual_arity, arities)) {
                                    tr_v.push(v.as_str());
                                }
                            }
                            scan(body, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                            for v in tr_v {
                                pop_shadow(shadowed, v, true);
                            }
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            scan(body, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                        }
                    }
                }
                pop_shadow(shadowed, b.as_str(), tr_b);
            }
            Core::Con(c, args) => {
                if !may_be_con_name(c.as_str()) {
                    con_bad.insert(c.as_str());
                } else if let Some(&prev) = con_arity.get(c.as_str()) {
                    if prev != args.len() {
                        con_bad.insert(c.as_str());
                    }
                } else {
                    con_arity.insert(c.as_str(), args.len());
                }
                for a in args {
                    scan(a, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    scan(a, owner, any_unqual_arity, arities, shadowed, escaped, has_non_self, con_arity, con_bad, con_users);
                }
            }
        }
    }

    let scan_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut l_escaped = HashSet::default();
        let mut l_non_self = HashSet::default();
        let mut l_con_ar: HashMap<&str, usize> = HashMap::default();
        let mut l_con_bad = HashSet::default();
        let mut l_con_users: HashMap<&str, Vec<&str>> = HashMap::default();
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        for b in chunk {
            let (params, body) = &bodies[b.name.as_str()];
            shadowed.clear();
            for &p in params {
                push_shadow(&mut shadowed, p, track_scan(p, any_unqual_arity, &arities));
            }
            scan(
                body,
                b.name.as_str(),
                any_unqual_arity,
                &arities,
                &mut shadowed,
                &mut l_escaped,
                &mut l_non_self,
                &mut l_con_ar,
                &mut l_con_bad,
                &mut l_con_users,
            );
        }
        (l_escaped, l_non_self, l_con_ar, l_con_bad, l_con_users)
    });
    for (le, ln, lca, lcb, lcu) in scan_parts {
        escaped.extend(le);
        has_non_self.extend(ln);
        con_bad.extend(lcb);
        for (c, ar) in lca {
            if let Some(&prev) = con_arity.get(c) {
                if prev != ar {
                    con_bad.insert(c);
                }
            } else {
                con_arity.insert(c, ar);
            }
        }
        for (c, us) in lcu {
            con_users.entry(c).or_default().extend(us);
        }
    }

    let mut param_whnf: HashMap<&str, Vec<bool>> = HashMap::default();
    for b in binds {
        let f = b.name.as_str();
        let arity = arities[f];
        if arity > 0
            && !escaped.contains(f)
            && has_non_self.contains(f)
            && !crate::native::RTS_GLOBALS.contains(&f)
            && crate::core::foreign_export(f).is_none()
            && f != "hsc$main"
            && f != "Main.main"
            && f != crate::core::MAIN_ENTRY
        {
            param_whnf.insert(f, vec![true; arity]);
        }
    }
    if param_whnf.is_empty() {
        return HashMap::default();
    }
    let any_unqual_param = param_whnf.keys().any(|k| !k.contains('.'));

    let mut con_whnf: HashMap<&str, Vec<bool>> = HashMap::default();
    for (&c, &ar) in &con_arity {
        if ar > 0
            && !con_bad.contains(c)
            && !crate::native::RTS_CONS.contains(&c)
            && !c.starts_with("Builtin.")
        {
            con_whnf.insert(c, vec![true; ar]);
        }
    }

    fn is_strict_whnf_ref(e: &Core, whnf: &HashSet<&str>) -> bool {
        match e {
            Core::Lit(_) | Core::Con(_, _) | Core::Lam(_, _) => true,
            Core::Var(v) => whnf.contains(v.as_str()),
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                is_strict_whnf_ref(&args[0], whnf)
            }
            _ => false,
        }
    }

    fn push_alt_whnf_ref<'a>(
        scrut: &'a Core,
        con: &str,
        vars: &'a [String],
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        con_whnf: &HashMap<&str, Vec<bool>>,
        whnf: &mut HashSet<&'a str>,
    ) -> (Vec<&'a str>, Vec<&'a str>) {
        let (removed, mut added) = push_con_alt_whnf_ref(con, vars, unboxed, whnf);
        if let Some(flags) = numeric.strict_cons.get(con).filter(|f| f.len() == vars.len()) {
            for (i, v) in vars.iter().enumerate() {
                if flags[i] && !vars[i + 1..].iter().any(|u| u == v) && whnf.insert(v.as_str()) {
                    added.push(v.as_str());
                }
            }
        }
        if let Some(flags) = con_whnf.get(con).filter(|f| f.len() == vars.len()) {
            for (i, v) in vars.iter().enumerate() {
                if flags[i] && !vars[i + 1..].iter().any(|u| u == v) && whnf.insert(v.as_str()) {
                    added.push(v.as_str());
                }
            }
        }
        if matches!(con, "GHC.Types.I#" | "GHC.Types.W#" | "GHC.Types.C#" | "GHC.Types.D#" | "GHC.Types.F#")
            && vars.len() == 1
        {
            if whnf.insert(vars[0].as_str()) {
                added.push(vars[0].as_str());
            }
        }
        if con == "Builtin.(,)" && vars.len() == 2 {
            if let Core::Prim(p, args) = scrut {
                if whnf_pair_prim_result(p, args.len()) && whnf.insert(vars[1].as_str()) {
                    added.push(vars[1].as_str());
                }
            }
        }
        (removed, added)
    }

    #[inline]
    fn track_param(x: &str, any_unqual_param: bool, param_whnf: &HashMap<&str, Vec<bool>>) -> bool {
        (any_unqual_param || x.contains('.')) && param_whnf.contains_key(x)
    }

    // Pass 1 (parallel): scan every binding against the initial all-true `param_whnf`/`con_whnf`
    // and collect the exact `(g, j)` and `(c, i)` kills.
    #[allow(clippy::too_many_arguments)]
    fn check_pass1<'a>(
        e: &'a Core,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        any_unqual_param: bool,
        shadowed: &mut HashMap<&'a str, usize>,
        whnf: &mut HashSet<&'a str>,
        param_whnf: &HashMap<&'a str, Vec<bool>>,
        con_whnf: &HashMap<&'a str, Vec<bool>>,
        kill_param: &mut Vec<(&'a str, usize)>,
        kill_con: &mut Vec<(&'a str, usize)>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    let gs = g.as_str();
                    if (any_unqual_param || gs.contains('.'))
                        && (shadowed.is_empty() || !shadowed.contains_key(gs))
                    {
                        if let Some((&gk, flags)) = param_whnf.get_key_value(gs) {
                            if args.len() >= flags.len() {
                                for (j, a) in args.iter().take(flags.len()).enumerate() {
                                    if !is_strict_whnf_ref(a, whnf) {
                                        kill_param.push((gk, j));
                                    }
                                }
                                for a in args {
                                    check_pass1(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                                }
                                return;
                            }
                        }
                    }
                }
                check_pass1(f, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                for a in args {
                    check_pass1(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                }
            }
            Core::Lam(p, body) => {
                let rem = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                let tr = push_shadow(shadowed, p.as_str(), track_param(p.as_str(), any_unqual_param, param_whnf));
                check_pass1(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                pop_shadow(shadowed, p.as_str(), tr);
                pop_removed_whnf_ref(rem, whnf);
            }
            Core::Let(lbs, body) => {
                let rem = push_shadow_whnf_ref(lbs.iter().map(|(n, _)| n.as_str()), whnf);
                let mut trs = Vec::new();
                for (n, _) in lbs {
                    if push_shadow(shadowed, n.as_str(), track_param(n.as_str(), any_unqual_param, param_whnf)) {
                        trs.push(n.as_str());
                    }
                }
                for (_, r) in lbs {
                    check_pass1(r, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                }
                let mut added = Vec::new();
                for (n, r) in lbs {
                    if is_strict_whnf_ref(r, whnf)
                        && !lbs.iter().any(|(_, rhs)| free_mentions(rhs, n))
                        && whnf.insert(n.as_str())
                    {
                        added.push(n.as_str());
                    }
                }
                check_pass1(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                pop_added_whnf_ref(added, whnf);
                for n in trs {
                    pop_shadow(shadowed, n, true);
                }
                pop_removed_whnf_ref(rem, whnf);
            }
            Core::Case(s, b, alts) => {
                check_pass1(s, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                let added = push_case_whnf_ref(s, b.as_str(), whnf);
                let tr_b = push_shadow(shadowed, b.as_str(), track_param(b.as_str(), any_unqual_param, param_whnf));
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, body) => {
                            let saved = push_alt_whnf_ref(s, c, vars, numeric, unboxed, con_whnf, whnf);
                            let mut tr_v = Vec::new();
                            for v in vars {
                                if push_shadow(shadowed, v.as_str(), track_param(v.as_str(), any_unqual_param, param_whnf)) {
                                    tr_v.push(v.as_str());
                                }
                            }
                            check_pass1(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                            for v in tr_v {
                                pop_shadow(shadowed, v, true);
                            }
                            pop_con_alt_whnf_ref(saved, whnf);
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            check_pass1(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                        }
                    }
                }
                pop_shadow(shadowed, b.as_str(), tr_b);
                pop_added_whnf_ref(added, whnf);
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                check_pass1(&args[0], numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                let ins = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                check_pass1(&args[1], numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                if ins {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Con(c, args) => {
                if let Some((&ck, flags)) = con_whnf.get_key_value(c.as_str()) {
                    if flags.len() == args.len() {
                        for (i, a) in args.iter().enumerate() {
                            if !is_strict_whnf_ref(a, whnf) {
                                kill_con.push((ck, i));
                            }
                        }
                    }
                }
                for a in args {
                    check_pass1(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    check_pass1(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, kill_param, kill_con);
                }
            }
        }
    }

    let pass1_parts = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        let mut whnf: HashSet<&str> = HashSet::default();
        let mut kill_param: Vec<(&str, usize)> = Vec::new();
        let mut kill_con: Vec<(&str, usize)> = Vec::new();
        for b in chunk {
            let (params, body) = &bodies[b.name.as_str()];
            shadowed.clear();
            whnf.clear();
            let pflags = param_whnf.get(b.name.as_str()).map(Vec::as_slice);
            for (i, &p) in params.iter().enumerate() {
                push_shadow(&mut shadowed, p, track_param(p, any_unqual_param, &param_whnf));
                if pflags.is_some_and(|fs| fs[i]) {
                    whnf.insert(p);
                } else {
                    whnf.remove(p);
                }
            }
            check_pass1(
                body,
                numeric,
                unboxed,
                any_unqual_param,
                &mut shadowed,
                &mut whnf,
                &param_whnf,
                &con_whnf,
                &mut kill_param,
                &mut kill_con,
            );
        }
        (kill_param, kill_con)
    });

    let mut worklist: std::collections::VecDeque<&str> = std::collections::VecDeque::new();
    let mut in_worklist: HashSet<&str> = HashSet::default();
    for (kp, kc) in pass1_parts {
        for (g, j) in kp {
            if let Some(flags) = param_whnf.get_mut(g) {
                if flags[j] {
                    flags[j] = false;
                    if in_worklist.insert(g) {
                        worklist.push_back(g);
                    }
                }
            }
        }
        for (c, i) in kc {
            if let Some(flags) = con_whnf.get_mut(c) {
                if flags[i] {
                    flags[i] = false;
                    if let Some(users) = con_users.get(c) {
                        for &u in users {
                            if in_worklist.insert(u) {
                                worklist.push_back(u);
                            }
                        }
                    }
                }
            }
        }
    }

    // Worklist fixpoint: only re-check bindings whose own `param_whnf` or a scrutinized
    // `con_whnf` shrunk.
    #[allow(clippy::too_many_arguments)]
    fn check_wl<'a>(
        e: &'a Core,
        numeric: &NumericParams,
        unboxed: &UnboxedCons,
        any_unqual_param: bool,
        shadowed: &mut HashMap<&'a str, usize>,
        whnf: &mut HashSet<&'a str>,
        param_whnf: &mut HashMap<&'a str, Vec<bool>>,
        con_whnf: &mut HashMap<&'a str, Vec<bool>>,
        con_users: &HashMap<&'a str, Vec<&'a str>>,
        worklist: &mut std::collections::VecDeque<&'a str>,
        in_worklist: &mut HashSet<&'a str>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Core::Var(g) = f {
                    let gs = g.as_str();
                    if (any_unqual_param || gs.contains('.'))
                        && (shadowed.is_empty() || !shadowed.contains_key(gs))
                    {
                        if let Some((gk, flags)) = param_whnf.get_key_value(gs).map(|(k, _)| (*k, ()))
                            .and_then(|(gk, _)| param_whnf.get_mut(gk).map(|fs| (gk, fs)))
                        {
                            if args.len() >= flags.len() {
                                let mut shrunk = false;
                                for (j, a) in args.iter().take(flags.len()).enumerate() {
                                    if flags[j] && !is_strict_whnf_ref(a, whnf) {
                                        flags[j] = false;
                                        shrunk = true;
                                    }
                                }
                                if shrunk && in_worklist.insert(gk) {
                                    worklist.push_back(gk);
                                }
                                for a in args {
                                    check_wl(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                                }
                                return;
                            }
                        }
                    }
                }
                check_wl(f, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                for a in args {
                    check_wl(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                }
            }
            Core::Lam(p, body) => {
                let rem = push_shadow_whnf_ref(std::iter::once(p.as_str()), whnf);
                let tr = push_shadow(shadowed, p.as_str(), track_param(p.as_str(), any_unqual_param, param_whnf));
                check_wl(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                pop_shadow(shadowed, p.as_str(), tr);
                pop_removed_whnf_ref(rem, whnf);
            }
            Core::Let(lbs, body) => {
                let rem = push_shadow_whnf_ref(lbs.iter().map(|(n, _)| n.as_str()), whnf);
                let mut trs = Vec::new();
                for (n, _) in lbs {
                    if push_shadow(shadowed, n.as_str(), track_param(n.as_str(), any_unqual_param, param_whnf)) {
                        trs.push(n.as_str());
                    }
                }
                for (_, r) in lbs {
                    check_wl(r, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                }
                let mut added = Vec::new();
                for (n, r) in lbs {
                    if is_strict_whnf_ref(r, whnf)
                        && !lbs.iter().any(|(_, rhs)| free_mentions(rhs, n))
                        && whnf.insert(n.as_str())
                    {
                        added.push(n.as_str());
                    }
                }
                check_wl(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                pop_added_whnf_ref(added, whnf);
                for n in trs {
                    pop_shadow(shadowed, n, true);
                }
                pop_removed_whnf_ref(rem, whnf);
            }
            Core::Case(s, b, alts) => {
                check_wl(s, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                let added = push_case_whnf_ref(s, b.as_str(), whnf);
                let tr_b = push_shadow(shadowed, b.as_str(), track_param(b.as_str(), any_unqual_param, param_whnf));
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, body) => {
                            let saved = push_alt_whnf_ref(s, c, vars, numeric, unboxed, con_whnf, whnf);
                            let mut tr_v = Vec::new();
                            for v in vars {
                                if push_shadow(shadowed, v.as_str(), track_param(v.as_str(), any_unqual_param, param_whnf)) {
                                    tr_v.push(v.as_str());
                                }
                            }
                            check_wl(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                            for v in tr_v {
                                pop_shadow(shadowed, v, true);
                            }
                            pop_con_alt_whnf_ref(saved, whnf);
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            check_wl(body, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                        }
                    }
                }
                pop_shadow(shadowed, b.as_str(), tr_b);
                pop_added_whnf_ref(added, whnf);
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                check_wl(&args[0], numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                let ins = matches!(&args[0], Core::Var(v) if whnf.insert(v.as_str()));
                check_wl(&args[1], numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                if ins {
                    if let Core::Var(v) = &args[0] {
                        whnf.remove(v.as_str());
                    }
                }
            }
            Core::Con(c, args) => {
                if let Some((ck, flags)) = con_whnf.get_key_value(c.as_str()).map(|(k, _)| (*k, ()))
                    .and_then(|(ck, _)| con_whnf.get_mut(ck).map(|fs| (ck, fs)))
                {
                    if flags.len() == args.len() {
                        let mut shrunk = false;
                        for (i, a) in args.iter().enumerate() {
                            if flags[i] && !is_strict_whnf_ref(a, whnf) {
                                flags[i] = false;
                                shrunk = true;
                            }
                        }
                        if shrunk {
                            if let Some(users) = con_users.get(ck) {
                                for &u in users {
                                    if in_worklist.insert(u) {
                                        worklist.push_back(u);
                                    }
                                }
                            }
                        }
                    }
                }
                for a in args {
                    check_wl(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    check_wl(a, numeric, unboxed, any_unqual_param, shadowed, whnf, param_whnf, con_whnf, con_users, worklist, in_worklist);
                }
            }
        }
    }

    let mut shadowed: HashMap<&str, usize> = HashMap::default();
    let mut whnf: HashSet<&str> = HashSet::default();
    while let Some(name) = worklist.pop_front() {
        in_worklist.remove(name);
        let (params, body) = &bodies[name];
        shadowed.clear();
        whnf.clear();
        let pflags = param_whnf.get(name).map(Vec::as_slice);
        for (i, &p) in params.iter().enumerate() {
            push_shadow(&mut shadowed, p, track_param(p, any_unqual_param, &param_whnf));
            if pflags.is_some_and(|fs| fs[i]) {
                whnf.insert(p);
            } else {
                whnf.remove(p);
            }
        }
        check_wl(
            body,
            numeric,
            unboxed,
            any_unqual_param,
            &mut shadowed,
            &mut whnf,
            &mut param_whnf,
            &mut con_whnf,
            &con_users,
            &mut worklist,
            &mut in_worklist,
        );
    }

    param_whnf
        .into_iter()
        .filter(|(_, fs)| fs.iter().any(|&f| f))
        .map(|(k, fs)| (k.to_string(), fs))
        .collect()
}

impl Lowering {
    /// Runs the whole-program Core analyses (`unboxed_cons`, `infer_numeric_params`,
    /// `workers_with_strict`, `raw_returns`, `tuple_returns`, `sum_returns`, `caf_cons`) and
    /// returns the read-only environment used to lower individual top-level bindings.
    pub(crate) fn prepare_env(binds: &[TopBind], numeric: &NumericParams) -> LoweringEnv {
        let prog = std::env::var_os("HSC_PROGRESS").is_some();
        let mut t0 = std::time::Instant::now();
        let step = |label: &str, t0: &mut std::time::Instant| {
            if prog {
                eprintln!("  stg {label}: {:.3}s", t0.elapsed().as_secs_f64());
                *t0 = std::time::Instant::now();
            }
        };
        let index: HashMap<String, u32> = binds.iter().enumerate().map(|(i, b)| (b.name.clone(), i as u32)).collect();
        let no_workers = std::env::var_os("HSC_NO_WORKERS").is_some();
        let unboxed_cons = compute_unboxed_cons(binds, numeric);
        step("unboxed_cons", &mut t0);
        let mut numeric = numeric.clone();
        if !no_workers {
            infer_numeric_params(binds, &mut numeric, &unboxed_cons);
            step("infer_numeric_params", &mut t0);
        }
        let whnf_params_map = compute_whnf_params(binds, &numeric, &unboxed_cons);
        step("whnf_params", &mut t0);
        let (mut workers, mut worker_strict) = if no_workers {
            (HashMap::default(), HashMap::default())
        } else {
            workers_with_strict(binds, &numeric, &unboxed_cons, &whnf_params_map)
        };
        step("workers_with_strict", &mut t0);
        let con_raw: HashMap<String, u32> = unboxed_cons
            .iter()
            .map(|(k, v)| (k.clone(), v.raw_count))
            .collect();
        let mut raw_rets = HashMap::default();
        let mut pair_rets = HashMap::default();
        let mut sum_rets = HashMap::default();
        let mut caf_cons = HashMap::default();
        if !no_workers {
            raw_rets = raw_returns(binds, &workers, &worker_strict, &numeric, &whnf_params_map);
            step("raw_returns", &mut t0);
            for name in raw_rets.keys() {
                if !workers.contains_key(name) {
                    let n = numeric.results[name].0;
                    workers.insert(name.clone(), vec![false; n]);
                    worker_strict.insert(name.clone(), vec![false; n]);
                }
            }
            pair_rets = tuple_returns(
                binds,
                &workers,
                &worker_strict,
                &raw_rets,
                &numeric,
                &unboxed_cons,
                &whnf_params_map,
            );
            step("tuple_returns", &mut t0);
            caf_cons = build_caf_cons(binds);
            sum_rets = sum_returns(
                binds,
                &workers,
                &worker_strict,
                &raw_rets,
                &pair_rets,
                &numeric,
                &unboxed_cons,
                &caf_cons,
                &whnf_params_map,
            );
            step("sum_returns", &mut t0);
            if !pair_rets.is_empty() || !sum_rets.is_empty() {
                let arities: HashMap<&str, usize> = binds
                    .iter()
                    .map(|b| {
                        let mut n = 0usize;
                        let mut cur = &b.body;
                        while let Core::Lam(_, inner) = cur {
                            n += 1;
                            cur = inner;
                        }
                        (b.name.as_str(), n)
                    })
                    .collect();
                for name in pair_rets.keys().chain(sum_rets.keys()) {
                    if !workers.contains_key(name) {
                        let n = arities[name.as_str()];
                        workers.insert(name.clone(), vec![false; n]);
                        worker_strict.insert(name.clone(), vec![false; n]);
                    }
                }
            }
        }
        let con_tags = numeric.con_tags.clone();
        let con_groups = numeric.con_groups.clone();
        LoweringEnv {
            index,
            workers,
            worker_strict,
            whnf_params_map,
            numeric,
            raw_returns: raw_rets,
            pair_returns: pair_rets,
            sum_returns: sum_rets,
            caf_cons,
            unboxed_cons,
            con_raw,
            con_tags,
            con_groups,
        }
    }

    /// Lowers a single top-level binding using a prepared `LoweringEnv`.
    pub(crate) fn lower_bind(b: &TopBind, env: &LoweringEnv) -> SGlobal {
        let mut lw = LoweringCtx { env, bodies: Vec::new(), next_join: 0 };
        let whnf_flags = env.whnf_params_map.get(&b.name).map(Vec::as_slice);
        let closure = lw.closure_with(&b.body, None, None, None, None, whnf_flags);
        let worker = env.workers.get(&b.name).cloned().map(|raw| {
            lw.next_join = 0;
            let kinds = env.numeric.params.get(&b.name).cloned().unwrap_or_default();
            let ret = env.raw_returns.get(&b.name).copied();
            let ret_pair = env.pair_returns.get(&b.name).cloned();
            let ret_sum = env.sum_returns.get(&b.name).cloned();
            (lw.closure_with(&b.body, Some((&raw, &kinds)), ret, ret_pair, ret_sum, whnf_flags), raw)
        });
        SGlobal { name: b.name.clone(), closure, worker }
    }

    /// Lowers a whole program. Global names are the top-level bindings.
    pub fn program(binds: &[TopBind], numeric: &NumericParams) -> SProgram {
        let prog = std::env::var_os("HSC_PROGRESS").is_some();
        let env = Self::prepare_env(binds, numeric);
        let mut t0 = std::time::Instant::now();
        let mut globals: Vec<SGlobal> = crate::pool::par_map_chunks(binds, 32, 64, |_, chunk| {
            chunk.iter().map(|b| Self::lower_bind(b, &env)).collect::<Vec<SGlobal>>()
        })
        .into_iter()
        .flatten()
        .collect();
        if prog {
            eprintln!("  stg lower_globals: {:.3}s", t0.elapsed().as_secs_f64());
            t0 = std::time::Instant::now();
        }
        if std::env::var_os("HSC_NO_THUNK_ONCE").is_none() {
            mark_single_entry_thunks(&mut globals);
            if prog {
                eprintln!("  stg single_entry_thunks: {:.3}s", t0.elapsed().as_secs_f64());
            }
        }
        SProgram {
            globals,
            index: env.index,
            con_raw: env.con_raw,
            con_tags: env.con_tags,
            con_groups: env.con_groups,
        }
    }
}

impl LoweringCtx<'_> {

    /// The closure of a top-level or delayed expression: a lambda's parameters, or a thunk.
    fn closure_of(&mut self, e: &Core) -> SClosure {
        self.closure_with(e, None, None, None, None, None)
    }

    /// `closure_of`, with the parameters `raw` marks bound to raw slots (a worker): the first
    /// `MAX_REG_RAW_ARGS` raw parameters arrive in cache registers (`arg_slot == 0`), and any
    /// further ones arrive in stack argument slots.
    fn closure_with(
        &mut self,
        e: &Core,
        raw: Option<(&[bool], &[u8])>,
        ret_raw: Option<u8>,
        ret_pair: Option<TupleRet>,
        ret_sum: Option<SumRet>,
        whnf_flags: Option<&[bool]>,
    ) -> SClosure {
        let mut body = Body::new();
        // Variables already in WHNF in the enclosing body stay in WHNF whenever this closure runs.
        if let Some(outer) = self.bodies.last() {
            body.whnf = outer.whnf.clone();
        }
        body.ret_raw = ret_raw;
        body.ret_pair = ret_pair;
        body.ret_sum = ret_sum;
        self.bodies.push(body);
        let mut raw_args = Vec::new();
        let mut whnf_params = 0u64;
        let (arity, body_expr) = match e {
            Core::Lam(..) => {
                let mut params = Vec::new();
                let mut cur = e;
                while let Core::Lam(p, b) = cur {
                    params.push(p.clone());
                    cur = b;
                }
                let top = self.bodies.last_mut().expect("body");
                let mut stack_arity = 0u32;
                let mut reg_gp_raws = 0usize;
                let mut reg_fp_raws = 0usize;
                for (i, p) in params.iter().enumerate() {
                    if let Some((_, kinds)) = raw.filter(|(r, _)| r[i]) {
                        let kind = raw_kind_bits(kinds.get(i).copied().unwrap_or(0));
                        let r = RAW | kind | top.nraw;
                        top.nraw += 1;
                        top.locals.insert(p.clone(), r);
                        top.whnf.insert(p.clone());
                        let in_reg = if kind & RAW_DOUBLE != 0 {
                            if reg_fp_raws < MAX_REG_FP_ARGS {
                                reg_fp_raws += 1;
                                true
                            } else {
                                false
                            }
                        } else if reg_gp_raws < MAX_REG_RAW_ARGS {
                            reg_gp_raws += 1;
                            true
                        } else {
                            false
                        };
                        if in_reg {
                            raw_args.push((0, r));
                        } else {
                            let s = top.fresh_slot();
                            stack_arity += 1;
                            raw_args.push((s, r));
                        }
                    } else {
                        let s = top.fresh_slot();
                        stack_arity += 1;
                        let is_whnf_param = whnf_flags.and_then(|fs| fs.get(i)).copied().unwrap_or(false);
                        if s <= 63 && is_whnf_param {
                            whnf_params |= 1u64 << s;
                        }
                        top.locals.insert(p.clone(), s);
                        if is_whnf_param {
                            top.whnf.insert(p.clone());
                        } else {
                            top.whnf.remove(p);
                        }
                    }
                }
                (stack_arity, cur)
            }
            other => (0, other),
        };
        let mut body = self.strict(body_expr);
        let b = self.bodies.pop().expect("body");
        debug_assert!(b.pending.is_empty(), "internal: unconsumed pending bindings");
        let ptr_count = b.captures.len() as u32;
        let raw_count = b.raw_captures.len() as u32;
        let mut nraw = b.nraw;
        let mut captures: Vec<Atom> = b.captures.iter().map(|(_, a)| a.clone()).collect();
        let mut raw_free = Vec::with_capacity(b.raw_captures.len());
        if !b.raw_captures.is_empty() {
            let base = nraw;
            nraw += raw_count;
            let finalize = |s: &mut u32| {
                if *s & RAW != 0 && *s & RAW_FREE_TMP != 0 {
                    let idx = *s & !(RAW_MASK | RAW_FREE_TMP);
                    *s = RAW | (*s & RAW_KIND_MASK) | (base + idx);
                }
            };
            let finalize_atom = |a: &mut Atom| {
                if let Atom::Slot(s) = a {
                    finalize(s);
                }
            };
            rewrite_expr(&mut body, &finalize, &finalize_atom);
            for (idx, (_, outer, mut inner_r)) in b.raw_captures.into_iter().enumerate() {
                finalize(&mut inner_r);
                captures.push(outer);
                raw_free.push((ptr_count + idx as u32, inner_r));
            }
        }
        let uses_closure = !b.captures.is_empty() || expr_uses_closure(&body);
        let mut closure = SClosure {
            arity,
            captures,
            raw_captures: raw_count,
            nslots: b.nslots,
            nraw,
            raw_args,
            raw_free,
            ret_raw: b.ret_raw.is_some(),
            ret_tuple: b.ret_pair.as_ref().map(|p| p.raw.iter().map(|&k| k != 0).collect()),
            ret_sum: b.ret_sum.as_ref().map(|sr| {
                sr.variants
                    .iter()
                    .map(|v| v.raw.iter().map(|&k| k != 0).collect())
                    .collect()
            }),
            uses_closure,
            single_entry: false,
            whnf_params,
            body,
        };
        compact_raw_slots(&mut closure);
        compact_ptr_slots(&mut closure);
        closure
    }

    fn pending_len(&self) -> usize {
        self.bodies.last().expect("body").pending.len()
    }

    /// Boxes raw slot `r` in body `depth` by scheduling `SBind::BoxRaw(r)` on its pending list.
    fn box_raw_at(&mut self, depth: usize, r: u32) -> Atom {
        let b = &mut self.bodies[depth];
        if let Some((s, _)) = b.pending.iter().find(|(_, bind)| matches!(bind, SBind::BoxRaw(prev) if *prev == r)) {
            return Atom::Slot(*s);
        }
        let s = b.fresh_slot();
        b.pending.push((s, SBind::BoxRaw(r)));
        Atom::Slot(s)
    }

    /// Resolves a variable in the current body: a slot, a captured variable (captured now from
    /// the enclosing bodies), or a global.
    fn resolve(&mut self, name: &str) -> Atom {
        let depth = self.bodies.len() - 1;
        if let Some(a) = self.resolve_at(depth, name) {
            return a;
        }
        if let Some(&g) = self.index.get(name) {
            return Atom::Global(g);
        }
        panic!("internal: unbound variable {name} in lowering");
    }

    fn resolve_at(&mut self, depth: usize, name: &str) -> Option<Atom> {
        if let Some(&s) = self.bodies[depth].locals.get(name) {
            return Some(Atom::Slot(s));
        }
        if let Some(&i) = self.bodies[depth].capture_index.get(name) {
            return Some(Atom::Free(i));
        }
        if let Some(&r) = self.bodies[depth].raw_capture_index.get(name) {
            return Some(Atom::Slot(r));
        }
        if depth == 0 {
            return None;
        }
        // Capture from the enclosing body; raw slots are captured directly in the closure's
        // trailing raw-capture words (up to the 63-word 6-bit header limit; bit 30 is
        // THUNK_ONCE_BIT and bit 31 is SELECTOR_BIT) so thunks and lambdas avoid boxing/unboxing.
        let mut outer = self.resolve_at(depth - 1, name)?;
        if let Atom::Slot(r) = outer {
            if r & RAW != 0 {
                let b = &mut self.bodies[depth];
                if b.raw_captures.len() < 63
                    && b.captures.len() + b.raw_captures.len() + 1 < (1 << 16)
                {
                    let idx = b.raw_captures.len() as u32;
                    let inner_r = RAW | (r & RAW_KIND_MASK) | RAW_FREE_TMP | idx;
                    b.raw_captures.push((name.to_string(), outer, inner_r));
                    b.raw_capture_index.insert(name.to_string(), inner_r);
                    b.whnf.insert(name.to_string());
                    return Some(Atom::Slot(inner_r));
                }
                outer = self.box_raw_at(depth - 1, r);
            }
        }
        let b = &mut self.bodies[depth];
        let i = b.captures.len() as u32;
        b.captures.push((name.to_string(), outer));
        b.capture_index.insert(name.to_string(), i);
        Some(Atom::Free(i))
    }

    /// An expression evaluated in place (a case scrutinee, a body's result).
    /// The current body's position context.
    fn ctx(&self) -> Ctx {
        self.bodies.last().map_or(Ctx::Tail, |b| b.ctx)
    }

    fn set_ctx(&mut self, ctx: Ctx) -> Ctx {
        let b = self.bodies.last_mut().expect("body");
        std::mem::replace(&mut b.ctx, ctx)
    }

    /// Lowers `e` where `ctx` says (a scrutinee), restoring the context after.
    fn strict_in(&mut self, e: &Core, ctx: Ctx) -> SExpr {
        let prev = self.set_ctx(ctx);
        let out = self.strict(e);
        self.set_ctx(prev);
        out
    }

    /// The kind of the raw result returned from here, when the body returns raw and this is a
    /// result position.
    fn raw_result(&self) -> Option<u8> {
        let b = self.bodies.last()?;
        if b.ctx == Ctx::Tail { b.ret_raw } else { None }
    }

    /// Whether an exact call `g args` in the current body may invoke `g`'s worker.
    fn can_invoke_worker(&self, g: &str, args: &[&Core]) -> bool {
        if self.bodies.iter().any(|b| {
            b.locals.contains_key(g)
                || b.capture_index.contains_key(g)
                || b.raw_capture_index.contains_key(g)
        }) {
            return false;
        }
        let Some(body) = self.bodies.last() else { return false };
        can_call_worker(g, args, &self.workers, &self.worker_strict, &body.whnf)
    }

    /// The raw result kind of an exact call of a worker that returns raw.
    fn raw_call(&self, e: &Core) -> Option<u8> {
        let (f, args) = spine(e);
        let Core::Var(g) = f else { return None };
        if !self.can_invoke_worker(g.as_str(), &args) {
            return None;
        }
        self.raw_returns.get(g.as_str()).copied()
    }

    /// Whether `g` refers to an unshadowed top-level global binding.
    fn is_unshadowed_global(&self, g: &str) -> bool {
        self.index.contains_key(g)
            && !self.bodies.iter().any(|b| {
                b.locals.contains_key(g)
                    || b.capture_index.contains_key(g)
                    || b.raw_capture_index.contains_key(g)
                    || b.joins.contains_key(g)
            })
    }

    /// The unboxed pair convention of an exact call of a worker returning a 2..=4-field constructor.
    fn pair_call(&self, e: &Core) -> Option<TupleRet> {
        let (f, args) = spine(e);
        let Core::Var(g) = f else { return None };
        if !self.can_invoke_worker(g.as_str(), &args) {
            return None;
        }
        self.pair_returns.get(g.as_str()).cloned()
    }

    /// The unboxed sum convention of an exact call of a worker returning a 2..=4-variant sum.
    fn sum_call(&self, e: &Core) -> Option<SumRet> {
        let (f, args) = spine(e);
        let Core::Var(g) = f else { return None };
        if !self.can_invoke_worker(g.as_str(), &args) {
            return None;
        }
        self.sum_returns.get(g.as_str()).cloned()
    }

    /// Resolves a static CAF field argument (`is_static_caf_arg`) in global scope so local
    /// variables shadowing a global name cannot hijack expanded CAF fields.
    fn caf_atom(&mut self, a: &Core) -> Atom {
        match peel_identity(a) {
            Core::Var(g) => Atom::Global(
                *self
                    .env
                    .index
                    .get(g.as_str())
                    .unwrap_or_else(|| panic!("internal: unbound CAF global {g} in lowering")),
            ),
            Core::Lit(l @ (Lit::Int(_) | Lit::Double(_) | Lit::Char(_) | Lit::Addr(_))) => {
                Atom::Lit(slit(l))
            }
            Core::Lit(Lit::Integer(s)) if s.parse::<i64>().is_ok() => Atom::Lit(SLit::Integer(s.clone())),
            Core::Lit(Lit::Str(s)) if s.len() <= MAX_STATIC_STR_LEN => Atom::Lit(SLit::Str(s.clone())),
            Core::Con(con, sub) if sub.is_empty() => {
                let bind = self
                    .try_direct_con_bind(con, sub)
                    .unwrap_or_else(|| SBind::Con(con.clone(), Vec::new()));
                let b = self.bodies.last_mut().expect("body");
                let s = b.fresh_slot();
                b.pending.push((s, bind));
                Atom::Slot(s)
            }
            other => self.atom(other),
        }
    }

    /// Lowers a tail `SumRet` variant exit with 0-based `tag`, per-field raw kinds, and field args.
    fn lower_sum_ret(&mut self, tag: u8, raw_kinds: &[u8], fargs: &[Core], from_caf: bool) -> SExpr {
        debug_assert_eq!(raw_kinds.len(), fargs.len());
        if raw_kinds.iter().any(|&k| k != 0) {
            let mut evals: Vec<(u32, SExpr)> = Vec::new();
            let mut atoms: Vec<Option<Atom>> = vec![None; fargs.len()];
            for (i, a) in fargs.iter().enumerate() {
                if raw_kinds[i] == 0 {
                    continue;
                }
                let eff = peel_identity(a);
                let direct = match eff {
                    Core::Var(v) if !from_caf && self.is_direct_raw_var(v) => Some(self.resolve(v)),
                    Core::Lit(l @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => {
                        Some(Atom::Lit(slit(l)))
                    }
                    _ => None,
                };
                match direct {
                    Some(at) => atoms[i] = Some(at),
                    None => {
                        let scrut = if from_caf {
                            match eff {
                                Core::Var(g) => SExpr::Atom(Atom::Global(
                                    *self.env.index.get(g.as_str()).unwrap_or_else(|| {
                                        panic!("internal: unbound CAF global {g} in lowering")
                                    }),
                                )),
                                Core::Con(con, sub) if sub.is_empty() => {
                                    SExpr::Con(con.clone(), Vec::new())
                                }
                                Core::Lit(l) => SExpr::Atom(Atom::Lit(slit(l))),
                                other => self.strict_in(other, Ctx::RawScrut),
                            }
                        } else {
                            self.strict_in(a, Ctx::RawScrut)
                        };
                        let slot = self.bind_raw(&format!("sr%{}", self.next_join), raw_kinds[i]);
                        self.next_join += 1;
                        evals.push((slot, scrut));
                        atoms[i] = Some(Atom::Slot(slot));
                    }
                }
            }
            let mark = self.pending_len();
            let final_atoms: Vec<Atom> = fargs
                .iter()
                .zip(atoms)
                .map(|(a, at)| {
                    at.unwrap_or_else(|| if from_caf { self.caf_atom(a) } else { self.atom(a) })
                })
                .collect();
            let mut e = self.allocating(mark, SExpr::SumRet(tag, final_atoms));
            for (slot, scrut) in evals.into_iter().rev() {
                e = SExpr::Case(Box::new(scrut), slot, vec![SAlt::Default(e)]);
            }
            return e;
        }
        let mark = self.pending_len();
        let atoms: Vec<Atom> = fargs
            .iter()
            .map(|a| if from_caf { self.caf_atom(a) } else { self.atom(a) })
            .collect();
        self.allocating(mark, SExpr::SumRet(tag, atoms))
    }

    /// `case e as r of _ -> r` with a raw binder of the given kind: the number of `e` (unboxed,
    /// or taken raw from a worker returning raw), as the result of the case.
    fn through_raw(&mut self, e: SExpr, kind: u8) -> SExpr {
        let slot = self.bind_raw(&format!("r%{}", self.next_join), kind);
        self.next_join += 1;
        SExpr::Case(Box::new(e), slot, vec![SAlt::Default(SExpr::Atom(Atom::Slot(slot)))])
    }

    fn strict(&mut self, e: &Core) -> SExpr {
        // Only a call directly in a raw binder's scrutinee may answer raw: anything with
        // alternatives or bindings there is an ordinary scrutinee (no mix of raw and boxed results).
        let direct = matches!(e, Core::App(..) | Core::Var(_) | Core::Lit(_))
            || matches!(e, Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1);
        if self.ctx() == Ctx::RawScrut && !direct {
            return self.strict_in(e, Ctx::Scrut);
        }
        match e {
            Core::Var(v) => match self.join(v, 0) {
                Some(entry) => SExpr::Jump(entry.id, Vec::new()),
                None => {
                    if self.ctx() == Ctx::Tail && self.is_unshadowed_global(v) {
                        if let (Some(sr), Some(caf)) = (
                            self.bodies.last().and_then(|b| b.ret_sum.clone()),
                            self.caf_cons.get(v.as_str()).cloned(),
                        ) {
                            if let Some((tag, var)) = sr
                                .variants
                                .iter()
                                .enumerate()
                                .find(|(_, sv)| sv.con == caf.con && sv.arity == caf.args.len())
                            {
                                let fargs: Option<&[Core]> = match (&var.inner_con, &caf.inner_con) {
                                    (None, _) => Some(caf.args.as_slice()),
                                    (Some((ic, iar)), Some((cic, ciargs)))
                                        if ic == cic && *iar == ciargs.len() =>
                                    {
                                        Some(ciargs.as_slice())
                                    }
                                    _ => None,
                                };
                                if let Some(fargs) = fargs {
                                    return self.lower_sum_ret(tag as u8, &var.raw, fargs, true);
                                }
                            }
                        }
                    }
                    let a = self.resolve(v);
                    match self.raw_result() {
                        // A boxed variable as a raw result: evaluated, then its number returned.
                        Some(kind) if !matches!(a, Atom::Slot(k) if k & RAW != 0) => {
                            self.through_raw(SExpr::Atom(a), kind)
                        }
                        _ => SExpr::Atom(a),
                    }
                }
            },
            Core::Lit(l) => SExpr::Atom(Atom::Lit(slit(l))),
            Core::App(..) => {
                let (f, args) = spine(e);
                if let Some(entry) = match f { Core::Var(v) => self.join(v, args.len()), _ => None } {
                    let mut evals: Vec<(u32, SExpr)> = Vec::new();
                    let mut raw_atoms: Vec<Option<Atom>> = vec![None; args.len()];
                    for (i, a) in args.iter().enumerate() {
                        if !entry.param_used(i) {
                            continue;
                        }
                        let rkind = entry.param_raw_kind(i);
                        if rkind == 0 {
                            continue;
                        }
                        let direct = match a {
                            Core::Var(v) if self.direct_raw_var_kind(v) == Some(rkind) => {
                                Some(self.resolve(v))
                            }
                            Core::Lit(l @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => {
                                Some(Atom::Lit(slit(l)))
                            }
                            _ => None,
                        };
                        match direct {
                            Some(at) => raw_atoms[i] = Some(at),
                            None => {
                                let scrut = self.strict_in(a, Ctx::RawScrut);
                                let slot = self.bind_raw(&format!("jp%{}", self.next_join), rkind);
                                self.next_join += 1;
                                evals.push((slot, scrut));
                                raw_atoms[i] = Some(Atom::Slot(slot));
                            }
                        }
                    }
                    let mark = self.pending_len();
                    let aa = args
                        .iter()
                        .enumerate()
                        .filter(|&(i, _)| entry.param_used(i))
                        .map(|(i, a)| raw_atoms[i].clone().unwrap_or_else(|| self.atom(a)))
                        .collect();
                    let mut out = self.allocating(mark, SExpr::Jump(entry.id, aa));
                    for (slot, scrut) in evals.into_iter().rev() {
                        out = SExpr::Case(Box::new(scrut), slot, vec![SAlt::Default(out)]);
                    }
                    return out;
                }
                let mark = self.pending_len();
                let callee_raw = self.raw_call(e);
                let callee_pair = self.pair_call(e);
                let callee_sum = self.sum_call(e);
                let allow_worker = match (&callee_pair, &callee_sum) {
                    (Some(pr), _) => {
                        self.ctx() == Ctx::Tail
                            && self.bodies.last().and_then(|b| b.ret_pair.as_ref()) == Some(pr)
                    }
                    (_, Some(sr)) => {
                        self.ctx() == Ctx::Tail
                            && self.bodies.last().and_then(|b| b.ret_sum.as_ref()) == Some(sr)
                    }
                    (None, None) => true,
                };
                let call = match if allow_worker { self.worker_call(f, &args) } else { None } {
                    Some(call) => call,
                    None => {
                        let fa = self.atom(f);
                        let aa = args.iter().map(|a| self.atom(a)).collect();
                        self.allocating(mark, SExpr::App(fa, aa))
                    }
                };
                let raw_here = self.ctx() == Ctx::RawScrut || self.raw_result().is_some();
                let diverging = matches!(f, Core::Var(g) if is_diverging_call(g.as_str(), args.len()));
                match (callee_raw, self.raw_result()) {
                    // A raw result where a raw one is taken: passed on as it is.
                    (Some(_), _) if raw_here => call,
                    // A raw result where a boxed one is expected: boxed after the return. (No tail
                    // cycle passes through here: a worker returning raw tail-calls only others that
                    // do, see `raw_returns`.)
                    (Some(kind), _) => self.through_raw(call, kind),
                    // A diverging call never returns, so no unboxing continuation is needed.
                    (None, Some(_)) if diverging => call,
                    // A boxed result returned raw: unboxed after the return.
                    (None, Some(kind)) => self.through_raw(call, kind),
                    (None, None) => call,
                }
            }
            Core::Lam(..) => {
                let mark = self.pending_len();
                let c = self.closure_of(e);
                self.allocating(mark, SExpr::Closure(Box::new(c)))
            }
            Core::Let(binds, body) if is_join(binds, body) => {
                let (name, rhs) = &binds[0];
                let mut param_names: Vec<&str> = Vec::new();
                let mut code = rhs;
                while let Core::Lam(x, b) = code {
                    param_names.push(x.as_str());
                    code = b;
                }
                let arity = param_names.len();
                let mut used_mask: u64 = 0;
                for (i, &x) in param_names.iter().enumerate() {
                    let is_used = i >= 64
                        || (param_names[i + 1..].iter().all(|&u| u != x) && free_mentions(code, x));
                    if is_used && i < 64 {
                        used_mask |= 1u64 << i;
                    }
                }
                let raw_kinds = self.infer_join_raw_kinds(name, &param_names, used_mask, code, body);
                let mut saved_params: Vec<(String, Option<u32>, Option<JoinEntry>, bool)> = Vec::new();
                let mut params = Vec::new();
                for (i, &x) in param_names.iter().enumerate() {
                    let is_used = i >= 64 || (used_mask & (1u64 << i)) != 0;
                    if is_used {
                        let rkind = if i < 64 { ((raw_kinds >> (i * 2)) & 3) as u8 } else { 0 };
                        {
                            let top = self.bodies.last_mut().expect("body");
                            let was_whnf = top.whnf.contains(x);
                            saved_params.push((
                                x.to_string(),
                                top.locals.get(x).copied(),
                                top.joins.get(x).copied(),
                                was_whnf,
                            ));
                            if rkind != 0 {
                                top.whnf.insert(x.to_string());
                            } else {
                                top.whnf.remove(x);
                            }
                        }
                        if rkind != 0 {
                            params.push(self.bind_raw(x, rkind));
                        } else {
                            params.push(self.bind_local(x));
                        }
                    }
                }
                // `code` and `body` only transfer control in one direction (`body` -> `Jump` -> `code`),
                // and every local allocated inside `code` is dead in `body`, so `body` reuses the slot
                // range above `params` instead of stacking monotonically across deep matcher join chains.
                let (code_base, code_raw_base) = {
                    let top = self.bodies.last().expect("body");
                    (top.nslots, top.nraw)
                };
                let code = self.strict(code);
                let (code_top, code_raw_top) = {
                    let top = self.bodies.last().expect("body");
                    (top.nslots, top.nraw)
                };
                let id = self.next_join;
                self.next_join += 1;
                let removed_name = {
                    let top = self.bodies.last_mut().expect("body");
                    top.nslots = code_base;
                    top.nraw = code_raw_base;
                    for (x, prev_local, prev_join, was_whnf) in saved_params.into_iter().rev() {
                        match prev_local {
                            Some(s) => {
                                top.locals.insert(x.clone(), s);
                            }
                            None => {
                                top.locals.remove(&x);
                            }
                        }
                        match prev_join {
                            Some(j) => {
                                top.joins.insert(x.clone(), j);
                            }
                            None => {
                                top.joins.remove(&x);
                            }
                        }
                        if was_whnf {
                            top.whnf.insert(x);
                        } else {
                            top.whnf.remove(&x);
                        }
                    }
                    top.whnf.take(name)
                };
                let prev = self.bodies.last_mut().expect("body").joins.insert(
                    name.clone(),
                    JoinEntry { id, arity, used_mask, raw_kinds },
                );
                let body = self.strict(body);
                let top = self.bodies.last_mut().expect("body");
                top.nslots = top.nslots.max(code_top);
                top.nraw = top.nraw.max(code_raw_top);
                if let Some(n) = removed_name {
                    top.whnf.insert(n);
                }
                match prev {
                    Some(p) => top.joins.insert(name.clone(), p),
                    None => top.joins.remove(name),
                };
                SExpr::Join(id, params, Box::new(code), Box::new(body))
            }
            Core::Let(binds, body) => {
                if self.ctx() == Ctx::Tail {
                    if let Some(sr) = self.bodies.last().and_then(|b| b.ret_sum.clone()) {
                        if let Some((con, ic, iargs, skip_idx)) = peel_let_nested_con(binds, body) {
                            if let Some((tag, var)) = sr.variants.iter().enumerate().find(|(_, sv)| {
                                sv.con == con
                                    && sv.arity == 1
                                    && sv
                                        .inner_con
                                        .as_ref()
                                        .is_some_and(|(s, n)| s == ic && *n == iargs.len())
                            }) {
                                let kept: Vec<(String, Core)> = binds
                                    .iter()
                                    .enumerate()
                                    .filter(|&(i, _)| i != skip_idx)
                                    .map(|(_, kv)| kv.clone())
                                    .collect();
                                if kept.is_empty() {
                                    return self.lower_sum_ret(tag as u8, &var.raw, iargs, false);
                                }
                                let saved_locals: Vec<(String, Option<u32>, Option<JoinEntry>)> = kept
                                    .iter()
                                    .map(|(n, _)| {
                                        let b = self.bodies.last().expect("body");
                                        (
                                            n.clone(),
                                            b.locals.get(n).copied(),
                                            b.joins.get(n).copied(),
                                        )
                                    })
                                    .collect();
                                let removed = push_shadow_whnf(
                                    kept.iter().map(|(n, _)| n.as_str()),
                                    &mut self.bodies.last_mut().expect("body").whnf,
                                );
                                let bound = self.let_binds(&kept);
                                let ret = self.lower_sum_ret(tag as u8, &var.raw, iargs, false);
                                let b = self.bodies.last_mut().expect("body");
                                for (n, prev_local, prev_join) in saved_locals.into_iter().rev() {
                                    match prev_local {
                                        Some(s) => {
                                            b.locals.insert(n.clone(), s);
                                        }
                                        None => {
                                            b.locals.remove(&n);
                                        }
                                    }
                                    match prev_join {
                                        Some(j) => {
                                            b.joins.insert(n, j);
                                        }
                                        None => {
                                            b.joins.remove(&n);
                                        }
                                    }
                                }
                                pop_removed_whnf(removed, &mut b.whnf);
                                return SExpr::Let(bound, Box::new(ret));
                            }
                        }
                    }
                }
                let saved_locals: Vec<(String, Option<u32>, Option<JoinEntry>)> = binds
                    .iter()
                    .map(|(n, _)| {
                        let b = self.bodies.last().expect("body");
                        (
                            n.clone(),
                            b.locals.get(n).copied(),
                            b.joins.get(n).copied(),
                        )
                    })
                    .collect();
                let removed = push_shadow_whnf(
                    binds.iter().map(|(n, _)| n.as_str()),
                    &mut self.bodies.last_mut().expect("body").whnf,
                );
                let bound = self.let_binds(binds);
                let body = self.strict(body);
                let b = self.bodies.last_mut().expect("body");
                for (n, prev_local, prev_join) in saved_locals.into_iter().rev() {
                    match prev_local {
                        Some(s) => {
                            b.locals.insert(n.clone(), s);
                        }
                        None => {
                            b.locals.remove(&n);
                        }
                    }
                    match prev_join {
                        Some(j) => {
                            b.joins.insert(n, j);
                        }
                        None => {
                            b.joins.remove(&n);
                        }
                    }
                }
                pop_removed_whnf(removed, &mut b.whnf);
                SExpr::Let(bound, Box::new(body))
            }
            Core::Case(scrut, binder, alts) => {
                // A nested case in a scrutinee becomes a join point, and a let is floated out of
                // the scrutinee. (A scrutinee can still be a case made by `strict`, from `seq` and
                // its identities: codegen gives its return address an empty frame.)
                match scrut.as_ref() {
                    Core::Let(binds, body) => {
                        let inner = Core::Let(
                            binds.clone(),
                            Box::new(Core::Case(body.clone(), binder.clone(), alts.clone())),
                        );
                        return self.strict(&inner);
                    }
                    Core::Case(inner_s, inner_b, inner_alts) => {
                        if let [Alt::Default(inner_body)] = inner_alts.as_slice() {
                            if inner_b != binder && !alts_free_mention(alts, inner_b) {
                                let floated = Core::Case(
                                    inner_s.clone(),
                                    inner_b.clone(),
                                    vec![Alt::Default(Core::Case(
                                        Box::new(inner_body.clone()),
                                        binder.clone(),
                                        alts.clone(),
                                    ))],
                                );
                                return self.strict(&floated);
                            }
                        }
                        let tag = self.next_join;
                        self.next_join += 1;
                        let enclosing: Vec<String> = self
                            .bodies
                            .iter()
                            .flat_map(|b| b.locals.keys().cloned())
                            .collect();
                        let join = con_join_point(scrut, binder, alts, &self.unboxed_cons, &enclosing, tag)
                            .unwrap_or_else(|| join_point(scrut, binder, alts));
                        return self.strict(&join);
                    }
                    Core::Prim(name, args) => {
                        if let Some((new_args, evals)) = self.hoist_ccall_raw_args(name, args) {
                            let mut wrapped = Core::Case(
                                Box::new(Core::Prim(name.clone(), new_args)),
                                binder.clone(),
                                alts.clone(),
                            );
                            for (fresh, orig) in evals.into_iter().rev() {
                                wrapped = Core::Case(
                                    Box::new(orig),
                                    fresh,
                                    vec![Alt::Default(wrapped)],
                                );
                            }
                            return self.strict(&wrapped);
                        }
                    }
                    _ => {}
                }
                let scrut_core = scrut;
                if let Some(pr) = self.pair_call(scrut_core) {
                    let arity = pr.raw.len();
                    let flat_pair_alts = flatten_case_alts(scrut_core, binder, alts);
                    let pair_alts: &[Alt] = flat_pair_alts.as_deref().unwrap_or(alts);
                    if !alts_free_mention(pair_alts, binder) {
                        let mut matching = None;
                        for a in pair_alts {
                            match a {
                                Alt::Con(c, vars, body) if c == &pr.con && vars.len() == arity => {
                                    matching = Some((vars, body));
                                    break;
                                }
                                Alt::Default(_) => break,
                                _ => {}
                            }
                        }
                        let others_ok = pair_alts.iter().all(|a| match a {
                            Alt::Con(c, vars, _) if c == &pr.con && vars.len() == arity => true,
                            Alt::Con(c, _, _) if c != &pr.con => true,
                            Alt::Default(_) => true,
                            _ => false,
                        });
                        if let Some((vars, body)) = matching.filter(|_| others_ok) {
                            let (f, args) = spine(scrut_core);
                            if let Some((evals, pending_binds, call_expr)) = self.worker_call_parts(f, &args) {
                                let v_used: Vec<bool> = (0..arity)
                                    .map(|i| {
                                        vars[i + 1..].iter().all(|v| v != &vars[i])
                                            && free_mentions(body, &vars[i])
                                    })
                                    .collect();
                                let saved_locals: Vec<Option<u32>> = (0..arity)
                                    .map(|i| {
                                        if v_used[i] {
                                            self.bodies.last().expect("body").locals.get(&vars[i]).copied()
                                        } else {
                                            None
                                        }
                                    })
                                    .collect();
                                let removed_whnf = push_shadow_whnf(
                                    vars.iter().map(|v| v.as_str()),
                                    &mut self.bodies.last_mut().expect("body").whnf,
                                );
                                let mut slots = Vec::with_capacity(arity);
                                for i in 0..arity {
                                    let s = if v_used[i] {
                                        if pr.raw[i] != 0 {
                                            self.bodies.last_mut().expect("body").whnf.insert(vars[i].clone());
                                            self.bind_raw(&vars[i], pr.raw[i])
                                        } else {
                                            self.bind_local(&vars[i])
                                        }
                                    } else {
                                        UNUSED_SLOT
                                    };
                                    slots.push(s);
                                }
                                let lowered_body = self.strict(body);
                                let b = self.bodies.last_mut().expect("body");
                                for i in (0..arity).rev() {
                                    if v_used[i] {
                                        if pr.raw[i] != 0 {
                                            b.whnf.remove(&vars[i]);
                                        }
                                        match saved_locals[i] {
                                            Some(s) => {
                                                b.locals.insert(vars[i].clone(), s);
                                            }
                                            None => {
                                                b.locals.remove(&vars[i]);
                                            }
                                        }
                                    }
                                }
                                pop_removed_whnf(removed_whnf, &mut b.whnf);
                                let mut res = SExpr::Case(
                                    Box::new(call_expr),
                                    UNUSED_SLOT,
                                    vec![SAlt::Con(pr.con, slots, lowered_body)],
                                );
                                if !pending_binds.is_empty() {
                                    res = SExpr::Let(pending_binds, Box::new(res));
                                }
                                for (slot, ev_scrut) in evals.into_iter().rev() {
                                    res = SExpr::Case(Box::new(ev_scrut), slot, vec![SAlt::Default(res)]);
                                }
                                return res;
                            }
                        }
                    }
                }
                if let Some(sr) = self.sum_call(scrut_core) {
                    let flat_sum_alts = flatten_case_alts(scrut_core, binder, alts);
                    let sum_alts: &[Alt] = flat_sum_alts.as_deref().unwrap_or(alts);
                    if !alts_free_mention(sum_alts, binder) {
                        enum SumAltKind<'a> {
                            Tag {
                                tag: usize,
                                vars: &'a [String],
                                bind_vars: bool,
                                body: &'a Core,
                            },
                            Default(&'a Core),
                        }
                        let flat_inners: Vec<Option<Vec<Alt>>> = sum_alts
                            .iter()
                            .map(|a| {
                                if let Alt::Con(_, _, rhs) = a {
                                    if let Core::Case(is, ib, ialts) = peel_identity(rhs) {
                                        return flatten_case_alts(is, ib, ialts);
                                    }
                                }
                                None
                            })
                            .collect();
                        let mut covered = vec![false; sr.variants.len()];
                        let mut plans: Vec<SumAltKind<'_>> = Vec::with_capacity(sum_alts.len());
                        let mut valid = true;
                        let mut has_matching_con = false;
                        for (idx, a) in sum_alts.iter().enumerate() {
                            match a {
                                Alt::Con(c, vars, rhs) => {
                                    if let Some((tag, var)) = sr
                                        .variants
                                        .iter()
                                        .enumerate()
                                        .find(|(_, sv)| sv.con == *c)
                                    {
                                        if vars.len() != var.arity {
                                            valid = false;
                                            break;
                                        }
                                        if covered[tag] {
                                            continue;
                                        }
                                        covered[tag] = true;
                                        has_matching_con = true;
                                        match &var.inner_con {
                                            None => {
                                                plans.push(SumAltKind::Tag {
                                                    tag,
                                                    vars: vars.as_slice(),
                                                    bind_vars: true,
                                                    body: rhs,
                                                });
                                            }
                                            Some((ic, iar)) => {
                                                if !free_mentions(rhs, &vars[0]) {
                                                    plans.push(SumAltKind::Tag {
                                                        tag,
                                                        vars: &[],
                                                        bind_vars: false,
                                                        body: rhs,
                                                    });
                                                } else if let Core::Case(is, ib, ialts) = peel_identity(rhs) {
                                                    let inner_eff: &[Alt] =
                                                        flat_inners[idx].as_deref().unwrap_or(ialts);
                                                    if let Some((ivars, irhs)) = match_inner_case(
                                                        is,
                                                        ib,
                                                        inner_eff,
                                                        &vars[0],
                                                        ic,
                                                        *iar,
                                                    ) {
                                                        plans.push(SumAltKind::Tag {
                                                            tag,
                                                            vars: ivars,
                                                            bind_vars: true,
                                                            body: irhs,
                                                        });
                                                    } else {
                                                        valid = false;
                                                        break;
                                                    }
                                                } else {
                                                    valid = false;
                                                    break;
                                                }
                                            }
                                        }
                                    }
                                    // Unreachable constructor alt not in `sr.variants`: skip.
                                }
                                Alt::Default(rhs) => {
                                    if covered.iter().any(|&c| !c) {
                                        plans.push(SumAltKind::Default(rhs));
                                    }
                                    break;
                                }
                                Alt::Lit(..) => {
                                    valid = false;
                                    break;
                                }
                            }
                        }
                        if valid && has_matching_con && !plans.is_empty() {
                            let (f, args) = spine(scrut_core);
                            if let Some((evals, pending_binds, call_expr)) = self.worker_call_parts(f, &args) {
                                let (base, raw_base) = {
                                    let b = self.bodies.last().expect("body");
                                    (b.nslots, b.nraw)
                                };
                                let (mut top, mut raw_top) = (base, raw_base);
                                let mut lowered_alts = Vec::with_capacity(plans.len());
                                for plan in plans {
                                    {
                                        let b = self.bodies.last_mut().expect("body");
                                        b.nslots = base;
                                        b.nraw = raw_base;
                                    }
                                    let salt = match plan {
                                        SumAltKind::Tag { tag, vars, bind_vars, body } => {
                                            let var = &sr.variants[tag];
                                            let eff_arity = var.eff_arity();
                                            if !bind_vars || eff_arity == 0 {
                                                let slots = vec![UNUSED_SLOT; eff_arity];
                                                let lowered_body = self.strict(body);
                                                SAlt::SumTag(tag as u8, slots, lowered_body)
                                            } else {
                                                let v_used: Vec<bool> = (0..eff_arity)
                                                    .map(|i| {
                                                        vars[i + 1..].iter().all(|v| v != &vars[i])
                                                            && free_mentions(body, &vars[i])
                                                    })
                                                    .collect();
                                                let saved_locals: Vec<(Option<u32>, Option<JoinEntry>)> = (0..eff_arity)
                                                    .map(|i| {
                                                        if v_used[i] {
                                                            let b = self.bodies.last().expect("body");
                                                            (
                                                                b.locals.get(&vars[i]).copied(),
                                                                b.joins.get(&vars[i]).copied(),
                                                            )
                                                        } else {
                                                            (None, None)
                                                        }
                                                    })
                                                    .collect();
                                                let removed_whnf = push_shadow_whnf(
                                                    vars.iter().map(|v| v.as_str()),
                                                    &mut self.bodies.last_mut().expect("body").whnf,
                                                );
                                                let mut slots = Vec::with_capacity(eff_arity);
                                                for i in 0..eff_arity {
                                                    let s = if v_used[i] {
                                                        if var.raw[i] != 0 {
                                                            self.bodies
                                                                .last_mut()
                                                                .expect("body")
                                                                .whnf
                                                                .insert(vars[i].clone());
                                                            self.bind_raw(&vars[i], var.raw[i])
                                                        } else {
                                                            self.bind_local(&vars[i])
                                                        }
                                                    } else {
                                                        UNUSED_SLOT
                                                    };
                                                    slots.push(s);
                                                }
                                                let lowered_body = self.strict(body);
                                                let b = self.bodies.last_mut().expect("body");
                                                for i in (0..eff_arity).rev() {
                                                    if v_used[i] {
                                                        if var.raw[i] != 0 {
                                                            b.whnf.remove(&vars[i]);
                                                        }
                                                        match saved_locals[i].0 {
                                                            Some(s) => {
                                                                b.locals.insert(vars[i].clone(), s);
                                                            }
                                                            None => {
                                                                b.locals.remove(&vars[i]);
                                                            }
                                                        }
                                                        match saved_locals[i].1 {
                                                            Some(j) => {
                                                                b.joins.insert(vars[i].clone(), j);
                                                            }
                                                            None => {
                                                                b.joins.remove(&vars[i]);
                                                            }
                                                        }
                                                    }
                                                }
                                                pop_removed_whnf(removed_whnf, &mut b.whnf);
                                                SAlt::SumTag(tag as u8, slots, lowered_body)
                                            }
                                        }
                                        SumAltKind::Default(body) => SAlt::Default(self.strict(body)),
                                    };
                                    lowered_alts.push(salt);
                                    let b = self.bodies.last().expect("body");
                                    top = top.max(b.nslots);
                                    raw_top = raw_top.max(b.nraw);
                                }
                                let b = self.bodies.last_mut().expect("body");
                                b.nslots = top;
                                b.nraw = raw_top;
                                let mut res = SExpr::Case(Box::new(call_expr), UNUSED_SLOT, lowered_alts);
                                if !pending_binds.is_empty() {
                                    res = SExpr::Let(pending_binds, Box::new(res));
                                }
                                for (slot, ev_scrut) in evals.into_iter().rev() {
                                    res = SExpr::Case(Box::new(ev_scrut), slot, vec![SAlt::Default(res)]);
                                }
                                return res;
                            }
                        }
                    }
                }
                // The result of an inline primitive that is only used raw is kept unboxed.
                let cur_ret_pair = if self.ctx() == Ctx::Tail {
                    self.bodies.last().and_then(|b| b.ret_pair.clone())
                } else {
                    None
                };
                let cur_ret_sum = if self.ctx() == Ctx::Tail {
                    self.bodies.last().and_then(|b| b.ret_sum.clone())
                } else {
                    None
                };
                let ret_unboxed_raw_kind = if self.pair_call(scrut_core).is_none()
                    && self.sum_call(scrut_core).is_none()
                {
                    let find_in_args = |args: &[Core], raw: &[u8]| -> Option<u8> {
                        for (i, a) in args.iter().enumerate() {
                            if raw[i] != 0
                                && matches!(a, Core::Var(v) if v == binder)
                                && args
                                    .iter()
                                    .enumerate()
                                    .all(|(j, other)| j == i || !free_mentions(other, binder))
                            {
                                return Some(raw[i]);
                            }
                        }
                        None
                    };
                    if let Some(pr) = cur_ret_pair.as_ref() {
                        match &alts[..] {
                            [Alt::Default(Core::Con(c, args))]
                                if c == &pr.con && args.len() == pr.raw.len() =>
                            {
                                find_in_args(args, &pr.raw)
                            }
                            _ => None,
                        }
                    } else if let Some(sr) = cur_ret_sum.as_ref() {
                        match &alts[..] {
                            [Alt::Default(Core::Con(c, args))] => sr
                                .variants
                                .iter()
                                .find(|v| v.con == *c && v.arity == args.len())
                                .and_then(|v| match &v.inner_con {
                                    None => find_in_args(args, &v.raw),
                                    Some((ic, iar)) => match peel_identity(&args[0]) {
                                        Core::Con(ac, aargs)
                                            if ac == ic && aargs.len() == *iar =>
                                        {
                                            find_in_args(aargs, &v.raw)
                                        }
                                        _ => None,
                                    },
                                }),
                            _ => None,
                        }
                    } else {
                        None
                    }
                } else {
                    None
                };
                let cur_ret_unboxed = cur_ret_pair
                    .as_ref()
                    .map(RetUnboxed::Tuple)
                    .or_else(|| cur_ret_sum.as_ref().map(RetUnboxed::Sum));
                let raw_call = self.raw_call(scrut_core);
                let raw_eligible = matches!(
                    scrut_core.as_ref(),
                    Core::Prim(p, args)
                        if is_raw_result_prim(p)
                            || is_extra_raw_int_prim(p)
                            || is_extra_raw_double_prim(p)
                            || (is_bytes_index_prim(p)
                                && args.len() == 2
                                && (!matches!(args[0], Core::Lit(_))
                                    || (p.contains("OffAddr") && matches!(args[0], Core::Lit(Lit::Addr(_)))))
                                && !matches!(&args[1], Core::Lit(l) if !matches!(l, Lit::Int(_))))
                ) || raw_call.is_some()
                    || ret_unboxed_raw_kind.is_some();
                let raw = raw_eligible
                    && match &alts[..] {
                        [Alt::Default(body)] => {
                            let whnf = &mut self.bodies.last_mut().expect("body").whnf;
                            let added = push_case_whnf(scrut_core, binder, whnf);
                            let ok = raw_uses_with_unboxed(
                                body,
                                binder,
                                &self.env.workers,
                                &self.env.worker_strict,
                                &self.env.unboxed_cons,
                                whnf,
                                cur_ret_unboxed,
                            );
                            pop_added_whnf(added, whnf);
                            ok
                        }
                        _ => false,
                    };
                let raw_kind = match scrut_core.as_ref() {
                    Core::Prim(p, _) => raw_prim_result_kind(p)
                        .or_else(|| bytes_index_kind(p))
                        .or(ret_unboxed_raw_kind)
                        .unwrap_or(NUM_INT),
                    _ => raw_call.or(ret_unboxed_raw_kind).unwrap_or(NUM_INT),
                };
                let flat_alts = if !raw { flatten_case_alts(scrut_core, binder, alts) } else { None };
                let alts: &[Alt] = flat_alts.as_deref().unwrap_or(alts);
                // Temporaries allocated only to evaluate the scrutinee are dead once it returns.
                let (scrut_base, scrut_raw_base) = {
                    let b = self.bodies.last().expect("body");
                    (b.nslots, b.nraw)
                };
                let mut scrut = self.strict_in(scrut_core, if raw { Ctx::RawScrut } else { Ctx::Scrut });
                let (scrut_top, scrut_raw_top) = {
                    let b = self.bodies.last_mut().expect("body");
                    let t = (b.nslots, b.nraw);
                    b.nslots = scrut_base;
                    b.nraw = scrut_raw_base;
                    t
                };
                let mut box_scrut_wrap: Option<(u32, SBind)> = None;
                let scrut_raw_slot = match &scrut {
                    SExpr::Atom(Atom::Slot(r)) if r & RAW != 0 => {
                        let bad_raw_alt = alts.iter().any(|a| match a {
                            Alt::Con(..) => true,
                            Alt::Lit(l, _) => !matches!(l, Lit::Int(_) | Lit::Char(_)),
                            Alt::Default(_) => false,
                        });
                        if bad_raw_alt {
                            let tmp = self.bodies.last_mut().expect("body").fresh_slot();
                            box_scrut_wrap = Some((tmp, SBind::BoxRaw(*r)));
                            scrut = SExpr::Atom(Atom::Slot(tmp));
                            None
                        } else {
                            Some(*r)
                        }
                    }
                    _ => None,
                };
                let alias_free_scrut: Option<&str> = if scrut_raw_slot.is_none() && !raw {
                    match (&scrut, scrut_core.as_ref()) {
                        (SExpr::Atom(Atom::Free(_) | Atom::Slot(_)), Core::Var(sv))
                            if sv != binder
                                && !self.bodies.last().expect("body").whnf.contains(sv)
                                && alts_free_mention(alts, sv) =>
                        {
                            Some(sv.as_str())
                        }
                        _ => None,
                    }
                } else {
                    None
                };
                let needs_bslot = raw
                    || alias_free_scrut.is_some()
                    || alts_free_mention(alts, binder)
                    || alts.iter().any(|a| {
                        matches!(a, Alt::Lit(l, _) if !matches!(l, Lit::Int(_) | Lit::Char(_) | Lit::Double(_)))
                    });
                let mut saved_binder: Option<(Option<u32>, Option<JoinEntry>)> = None;
                let bslot = if let Some(r) = scrut_raw_slot {
                    // Codegen skips writing `bslot` when scrutinizing a raw atom; alias `binder`
                    // directly to the raw slot so any use in the alts reads (or boxes) `r`.
                    if alts_free_mention(alts, binder) {
                        let b = self.bodies.last_mut().expect("body");
                        saved_binder = Some((
                            b.locals.get(binder).copied(),
                            b.joins.get(binder).copied(),
                        ));
                        b.joins.remove(binder);
                        b.locals.insert(binder.clone(), r);
                    }
                    UNUSED_SLOT
                } else if raw {
                    let b = self.bodies.last().expect("body");
                    saved_binder = Some((
                        b.locals.get(binder).copied(),
                        b.joins.get(binder).copied(),
                    ));
                    self.bind_raw(binder, raw_kind)
                } else if needs_bslot {
                    let b = self.bodies.last().expect("body");
                    saved_binder = Some((
                        b.locals.get(binder).copied(),
                        b.joins.get(binder).copied(),
                    ));
                    self.bind_local(binder)
                } else {
                    UNUSED_SLOT
                };
                let saved_free_scrut: Option<(&str, Option<u32>, Option<JoinEntry>)> =
                    if let Some(sv) = alias_free_scrut {
                        if bslot != UNUSED_SLOT {
                            let b = self.bodies.last_mut().expect("body");
                            let prev = (sv, b.locals.get(sv).copied(), b.joins.get(sv).copied());
                            b.joins.remove(sv);
                            b.locals.insert(sv.to_string(), bslot);
                            Some(prev)
                        } else {
                            None
                        }
                    } else {
                        None
                    };
                let fused_bytes_read_kind = if !raw && bslot == UNUSED_SLOT {
                    match &scrut {
                        SExpr::Prim(p, args) => {
                            let bytes_k = if args.len() == 3
                                && (!matches!(args[0], Atom::Lit(_))
                                    || (p.contains("OffAddr") && matches!(args[0], Atom::Lit(SLit::Addr(_)))))
                                && !matches!(args[0], Atom::Slot(k) if k & RAW != 0)
                                && !matches!(&args[1], Atom::Lit(l) if !matches!(l, SLit::Int(_)))
                            {
                                bytes_read_kind(p)
                            } else {
                                None
                            };
                            bytes_k.or_else(|| {
                                ccall_inline_raw_ret_kind(p).filter(|_| {
                                    crate::ccall::parse(p).is_some_and(|(sig, _, _)| {
                                        (args.len() == sig.len() || args.len() == sig.len() + 1)
                                            && args[..sig.len()].iter().zip(sig.bytes()).all(|(a, cls)| {
                                                if matches!(cls, b'd' | b'f') {
                                                    !matches!(a, Atom::Lit(l) if !matches!(l, SLit::Double(_)))
                                                } else {
                                                    !matches!(
                                                        a,
                                                        Atom::Lit(l)
                                                            if !matches!(l, SLit::Int(_) | SLit::Char(_) | SLit::Addr(_))
                                                    )
                                                }
                                            })
                                    })
                                })
                            })
                        }
                        _ => None,
                    }
                } else {
                    None
                };
                // Only one alternative runs, so their locals share the slots after the binder: the
                // frame needs the largest alternative's, not their sum.
                let (base, raw_base) = {
                    let b = self.bodies.last().expect("body");
                    (b.nslots, b.nraw)
                };
                let (mut top, mut raw_top) = (scrut_top.max(base), scrut_raw_top.max(raw_base));
                let added_case_whnf = push_case_whnf(
                    scrut_core,
                    binder,
                    &mut self.bodies.last_mut().expect("body").whnf,
                );
                let mut lowered = Vec::with_capacity(alts.len());
                for (alt_idx, a) in alts.iter().enumerate() {
                    let saved_alt_whnf = {
                        let b = self.bodies.last_mut().expect("body");
                        b.nslots = base;
                        b.nraw = raw_base;
                        if let Alt::Con(con, vars, _) = a {
                            push_con_alt_whnf(con, vars, &self.env.unboxed_cons, &mut b.whnf)
                        } else {
                            (Vec::new(), Vec::new())
                        }
                    };
                    let lowered_alt = if let (Some(read_kind), 0) = (fused_bytes_read_kind, alt_idx) {
                        if let Alt::Con(name, vars, body) = a {
                            if name == "Builtin.(,)" && vars.len() == 2 && vars[0] != vars[1] {
                                let saved_v0 = {
                                    let b = self.bodies.last().expect("body");
                                    (b.locals.get(&vars[0]).copied(), b.joins.get(&vars[0]).copied())
                                };
                                let saved_v1 = {
                                    let b = self.bodies.last().expect("body");
                                    (b.locals.get(&vars[1]).copied(), b.joins.get(&vars[1]).copied())
                                };
                                let inserted_v1 = self
                                    .bodies
                                    .last_mut()
                                    .expect("body")
                                    .whnf
                                    .insert(vars[1].clone());
                                let val_raw = free_mentions(body, &vars[1])
                                    && raw_uses(
                                        body,
                                        &vars[1],
                                        &self.env.workers,
                                        &self.env.worker_strict,
                                        &self.env.unboxed_cons,
                                        &mut self.bodies.last_mut().expect("body").whnf,
                                    );
                                let s0 = if free_mentions(body, &vars[0]) {
                                    self.bind_local(&vars[0])
                                } else {
                                    UNUSED_SLOT
                                };
                                let s1 = if val_raw {
                                    self.bind_raw(&vars[1], read_kind)
                                } else if free_mentions(body, &vars[1]) {
                                    self.bind_local(&vars[1])
                                } else {
                                    UNUSED_SLOT
                                };
                                let alt_res = SAlt::Con(name.clone(), vec![s0, s1], self.strict(body));
                                let b = self.bodies.last_mut().expect("body");
                                if inserted_v1 {
                                    b.whnf.remove(&vars[1]);
                                }
                                if s1 != UNUSED_SLOT {
                                    match saved_v1.0 {
                                        Some(s) => { b.locals.insert(vars[1].clone(), s); }
                                        None => { b.locals.remove(&vars[1]); }
                                    }
                                    match saved_v1.1 {
                                        Some(j) => { b.joins.insert(vars[1].clone(), j); }
                                        None => { b.joins.remove(&vars[1]); }
                                    }
                                }
                                if s0 != UNUSED_SLOT {
                                    match saved_v0.0 {
                                        Some(s) => { b.locals.insert(vars[0].clone(), s); }
                                        None => { b.locals.remove(&vars[0]); }
                                    }
                                    match saved_v0.1 {
                                        Some(j) => { b.joins.insert(vars[0].clone(), j); }
                                        None => { b.joins.remove(&vars[0]); }
                                    }
                                }
                                alt_res
                            } else {
                                self.alt(a)
                            }
                        } else {
                            self.alt(a)
                        }
                    } else {
                        self.alt(a)
                    };
                    lowered.push(lowered_alt);
                    let b = self.bodies.last_mut().expect("body");
                    pop_con_alt_whnf(saved_alt_whnf, &mut b.whnf);
                    top = top.max(b.nslots);
                    raw_top = raw_top.max(b.nraw);
                }
                let b = self.bodies.last_mut().expect("body");
                pop_added_whnf(added_case_whnf, &mut b.whnf);
                if let Some((sv, prev_local, prev_join)) = saved_free_scrut {
                    match prev_local {
                        Some(s) => {
                            b.locals.insert(sv.to_string(), s);
                        }
                        None => {
                            b.locals.remove(sv);
                        }
                    }
                    match prev_join {
                        Some(j) => {
                            b.joins.insert(sv.to_string(), j);
                        }
                        None => {
                            b.joins.remove(sv);
                        }
                    }
                }
                if let Some((prev_local, prev_join)) = saved_binder {
                    match prev_local {
                        Some(s) => {
                            b.locals.insert(binder.clone(), s);
                        }
                        None => {
                            b.locals.remove(binder);
                        }
                    }
                    match prev_join {
                        Some(j) => {
                            b.joins.insert(binder.clone(), j);
                        }
                        None => {
                            b.joins.remove(binder);
                        }
                    }
                }
                b.nslots = top;
                b.nraw = raw_top;
                let case_expr = SExpr::Case(Box::new(scrut), bslot, lowered);
                match box_scrut_wrap {
                    Some(bind) => SExpr::Let(vec![bind], Box::new(case_expr)),
                    None => case_expr,
                }
            }
            Core::Con(name, args) => {
                if self.ctx() == Ctx::Tail {
                    if let Some(sr) = self.bodies.last().and_then(|b| b.ret_sum.clone()) {
                        if let Some((tag, var)) = sr
                            .variants
                            .iter()
                            .enumerate()
                            .find(|(_, sv)| sv.con == *name && sv.arity == args.len())
                        {
                            match &var.inner_con {
                                None => {
                                    return self.lower_sum_ret(tag as u8, &var.raw, args, false);
                                }
                                Some((ic, iar)) => {
                                    if let Some(aic) = extract_arg_inner_con(&args[0], &self.env.caf_cons, |g| {
                                        self.is_unshadowed_global(g)
                                    }) {
                                        let (aic_con, aic_ar) = aic.con_arity();
                                        if aic_con == ic.as_str() && aic_ar == *iar {
                                            match aic {
                                                ArgInnerCon::Direct(_, iargs) => {
                                                    return self.lower_sum_ret(tag as u8, &var.raw, iargs, false);
                                                }
                                                ArgInnerCon::Caf(_, iargs) => {
                                                    return self.lower_sum_ret(tag as u8, &var.raw, iargs, true);
                                                }
                                                ArgInnerCon::Let(bs, _, iargs, skip_idx) => {
                                                    let kept: Vec<(String, Core)> = bs
                                                        .iter()
                                                        .enumerate()
                                                        .filter(|&(i, _)| Some(i) != skip_idx)
                                                        .map(|(_, kv)| kv.clone())
                                                        .collect();
                                                    if kept.is_empty() {
                                                        return self.lower_sum_ret(tag as u8, &var.raw, iargs, false);
                                                    }
                                                    let saved_locals: Vec<(
                                                        String,
                                                        Option<u32>,
                                                        Option<JoinEntry>,
                                                    )> = kept
                                                        .iter()
                                                        .map(|(n, _)| {
                                                            let b = self.bodies.last().expect("body");
                                                            (
                                                                n.clone(),
                                                                b.locals.get(n).copied(),
                                                                b.joins.get(n).copied(),
                                                            )
                                                        })
                                                        .collect();
                                                    let removed = push_shadow_whnf(
                                                        kept.iter().map(|(n, _)| n.as_str()),
                                                        &mut self.bodies.last_mut().expect("body").whnf,
                                                    );
                                                    let bound = self.let_binds(&kept);
                                                    let ret = self.lower_sum_ret(tag as u8, &var.raw, iargs, false);
                                                    let b = self.bodies.last_mut().expect("body");
                                                    for (n, prev_local, prev_join) in saved_locals.into_iter().rev() {
                                                        match prev_local {
                                                            Some(s) => {
                                                                b.locals.insert(n.clone(), s);
                                                            }
                                                            None => {
                                                                b.locals.remove(&n);
                                                            }
                                                        }
                                                        match prev_join {
                                                            Some(j) => {
                                                                b.joins.insert(n, j);
                                                            }
                                                            None => {
                                                                b.joins.remove(&n);
                                                            }
                                                        }
                                                    }
                                                    pop_removed_whnf(removed, &mut b.whnf);
                                                    return SExpr::Let(bound, Box::new(ret));
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                let ret_pair = if self.ctx() == Ctx::Tail {
                    self.bodies
                        .last()
                        .and_then(|b| b.ret_pair.clone())
                        .filter(|pr| pr.con == *name && args.len() == pr.raw.len())
                } else {
                    None
                };
                if let Some(pr) = ret_pair.as_ref().filter(|pr| pr.raw.iter().any(|&k| k != 0)) {
                    let mut evals: Vec<(u32, SExpr)> = Vec::new();
                    let mut atoms: Vec<Option<Atom>> = vec![None; args.len()];
                    for (i, a) in args.iter().enumerate() {
                        if pr.raw[i] == 0 {
                            continue;
                        }
                        let direct = match a {
                            Core::Var(v) if self.is_direct_raw_var(v) => Some(self.resolve(v)),
                            Core::Lit(l @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => {
                                Some(Atom::Lit(slit(l)))
                            }
                            _ => None,
                        };
                        match direct {
                            Some(at) => atoms[i] = Some(at),
                            None => {
                                let scrut = self.strict_in(a, Ctx::RawScrut);
                                let slot = self.bind_raw(&format!("p%{}", self.next_join), pr.raw[i]);
                                self.next_join += 1;
                                evals.push((slot, scrut));
                                atoms[i] = Some(Atom::Slot(slot));
                            }
                        }
                    }
                    let mark = self.pending_len();
                    let final_atoms: Vec<Atom> = args
                        .iter()
                        .zip(atoms)
                        .map(|(a, at)| at.unwrap_or_else(|| self.atom(a)))
                        .collect();
                    let mut e = self.allocating(mark, SExpr::Con(name.clone(), final_atoms));
                    for (slot, scrut) in evals.into_iter().rev() {
                        e = SExpr::Case(Box::new(scrut), slot, vec![SAlt::Default(e)]);
                    }
                    return e;
                }
                if ret_pair.is_none() {
                    if let Some(layout) = self.unboxed_cons.get(name).filter(|l| l.arity == args.len()).cloned() {
                        let mut evals: Vec<(u32, SExpr)> = Vec::new();
                        let mut core_atoms: Vec<Option<Atom>> = vec![None; args.len()];
                        for (i, a) in args.iter().enumerate() {
                            let kind = layout.field_kinds[i];
                            if kind == 0 {
                                continue;
                            }
                            let direct = match a {
                                Core::Var(v) if self.is_direct_raw_var(v) => Some(self.resolve(v)),
                                Core::Lit(l @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => {
                                    Some(Atom::Lit(slit(l)))
                                }
                                _ => None,
                            };
                            match direct {
                                Some(at) => core_atoms[i] = Some(at),
                                None => {
                                    let scrut = self.strict_in(a, Ctx::RawScrut);
                                    let slot = self.bind_raw(&format!("u%{}", self.next_join), kind);
                                    self.next_join += 1;
                                    evals.push((slot, scrut));
                                    core_atoms[i] = Some(Atom::Slot(slot));
                                }
                            }
                        }
                        let mark = self.pending_len();
                        let resolved: Vec<Atom> = args
                            .iter()
                            .zip(core_atoms)
                            .map(|(a, at)| at.unwrap_or_else(|| self.atom(a)))
                            .collect();
                        let phys_atoms: Vec<Atom> =
                            layout.phys_to_core.iter().map(|&ci| resolved[ci].clone()).collect();
                        let mut e = self.allocating(mark, SExpr::Con(name.clone(), phys_atoms));
                        for (slot, scrut) in evals.into_iter().rev() {
                            e = SExpr::Case(Box::new(scrut), slot, vec![SAlt::Default(e)]);
                        }
                        return e;
                    }
                }
                let mark = self.pending_len();
                let atoms = args.iter().map(|a| self.atom(a)).collect();
                self.allocating(mark, SExpr::Con(name.clone(), atoms))
            }
            // `seq a b` evaluates a, then answers b; the identities answer their argument.
            Core::Prim(name, args) if name == "seq" && args.len() == 2 => {
                let (base, raw_base) = {
                    let b = self.bodies.last().expect("body");
                    (b.nslots, b.nraw)
                };
                let scrut = self.strict_in(&args[0], Ctx::Scrut);
                let (scrut_top, scrut_raw_top) = {
                    let b = self.bodies.last_mut().expect("body");
                    let t = (b.nslots, b.nraw);
                    b.nslots = base;
                    b.nraw = raw_base;
                    t
                };
                let inserted_seq_whnf = if let Core::Var(v) = &args[0] {
                    self.bodies.last_mut().expect("body").whnf.insert(v.clone())
                } else {
                    false
                };
                let body = self.strict(&args[1]);
                let b = self.bodies.last_mut().expect("body");
                if inserted_seq_whnf {
                    if let Core::Var(v) = &args[0] {
                        b.whnf.remove(v);
                    }
                }
                b.nslots = b.nslots.max(scrut_top);
                b.nraw = b.nraw.max(scrut_raw_top);
                SExpr::Case(Box::new(scrut), UNUSED_SLOT, vec![SAlt::Default(body)])
            }
            Core::Prim(name, args) if IDENTITY_PRIMS.contains(&name.as_str()) && args.len() == 1 => {
                self.strict(&args[0])
            }
            Core::Prim(name, args)
                if strict_integer_arity(name).is_some_and(|n| n == args.len()) =>
            {
                let mut new_args = args.to_vec();
                let mut evals: Vec<(String, Core)> = Vec::new();
                for (i, a) in new_args.iter_mut().enumerate() {
                    let ready = match a {
                        Core::Lit(Lit::Integer(s)) => s.parse::<i64>().is_ok(),
                        Core::Lit(Lit::Int(_)) if name == "intToInteger" => true,
                        Core::Var(v) => {
                            v.starts_with("ip%")
                                || (prim_arg_accepts_raw(name, i) && self.is_direct_raw_var(v))
                        }
                        _ => false,
                    };
                    if !ready {
                        let fresh = format!("ip%{}", self.next_join);
                        self.next_join += 1;
                        let orig = std::mem::replace(a, Core::Var(fresh.clone()));
                        evals.push((fresh, orig));
                    }
                }
                if !evals.is_empty() {
                    let mut wrapped = Core::Prim(name.clone(), new_args);
                    for (fresh, orig) in evals.into_iter().rev() {
                        wrapped = Core::Case(Box::new(orig), fresh, vec![Alt::Default(wrapped)]);
                    }
                    return self.strict(&wrapped);
                }
                let mark = self.pending_len();
                let atoms = args
                    .iter()
                    .enumerate()
                    .map(|(i, a)| {
                        if prim_arg_accepts_raw(name, i) {
                            self.raw_or_boxed_atom(a)
                        } else {
                            self.atom(a)
                        }
                    })
                    .collect();
                let prim = self.allocating(mark, SExpr::Prim(name.clone(), atoms));
                match self.raw_result() {
                    Some(kind) => self.through_raw(prim, raw_prim_result_kind(name).unwrap_or(kind)),
                    None => prim,
                }
            }
            Core::Prim(name, args) => {
                if let Some((new_args, evals)) = self.hoist_ccall_raw_args(name, args) {
                    let mut wrapped = Core::Prim(name.clone(), new_args);
                    for (fresh, orig) in evals.into_iter().rev() {
                        wrapped = Core::Case(
                            Box::new(orig),
                            fresh,
                            vec![Alt::Default(wrapped)],
                        );
                    }
                    return self.strict(&wrapped);
                }
                let mark = self.pending_len();
                let atoms = args
                    .iter()
                    .enumerate()
                    .map(|(i, a)| {
                        if prim_arg_accepts_raw(name, i) {
                            self.raw_or_boxed_atom(a)
                        } else {
                            self.atom(a)
                        }
                    })
                    .collect();
                let prim = self.allocating(mark, SExpr::Prim(name.clone(), atoms));
                match self.raw_result() {
                    // A primitive's result returned raw: its number (stored raw, or unboxed).
                    Some(kind) => self.through_raw(prim, raw_prim_result_kind(name).unwrap_or(kind)),
                    None => prim,
                }
            }
            Core::Fail(msg) => {
                if let Some((fn_name, arg)) = super::fail_exception_call(msg) {
                    if let Some(&g) = self.index.get(fn_name) {
                        return SExpr::App(Atom::Global(g), vec![Atom::Lit(SLit::Addr(arg))]);
                    }
                }
                SExpr::Fail(msg.clone())
            }
        }
    }

    /// Hoists non-atomic numeric arguments of an unsafe direct `ccall:`/`capi:` primitive into
    /// enclosing `Case` expressions so they evaluate directly into raw slots, while preserving
    /// exact left-to-right argument evaluation and wrapper-unboxing order.
    fn hoist_ccall_raw_args(
        &mut self,
        name: &str,
        args: &[Core],
    ) -> Option<(Vec<Core>, Vec<(String, Core)>)> {
        let sig = ccall_direct_arg_sig(name)?;
        if args.len() != sig.len() && args.len() != sig.len() + 1 {
            return None;
        }
        let mut new_args: Option<Vec<Core>> = None;
        let mut evals: Vec<(String, Core)> = Vec::new();
        for (i, a) in args.iter().take(sig.len()).enumerate() {
            match a {
                Core::Lit(_) => continue,
                Core::Var(v) if self.is_direct_raw_var(v) => continue,
                Core::Var(_) | Core::Con(_, _) | Core::Lam(_, _) => break,
                _ => {
                    if !ccall_arg_accepts_raw(name, i) {
                        break;
                    }
                    let buf = new_args.get_or_insert_with(|| args.to_vec());
                    let fresh = format!("cc%{}", self.next_join);
                    self.next_join += 1;
                    let orig = std::mem::replace(&mut buf[i], Core::Var(fresh.clone()));
                    // Only continue hoisting subsequent arguments when `orig` is a primitive
                    // guaranteed to return an unboxed value (never a 1-field wrapper whose
                    // field would only be forced later by `ccall` unboxing).
                    let unboxed_prim = matches!(
                        &orig,
                        Core::Prim(p, _)
                            if is_raw_result_prim(p)
                                || is_extra_raw_double_prim(p)
                                || is_bytes_index_prim(p)
                    );
                    evals.push((fresh, orig));
                    if !unboxed_prim {
                        break;
                    }
                }
            }
        }
        new_args.map(|na| (na, evals))
    }

    /// Whether `name` resolves to a raw slot in the current or an enclosing body (without mutating captures).
    fn is_direct_raw_var(&self, name: &str) -> bool {
        self.direct_raw_var_kind(name).is_some()
    }

    /// Numeric kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`) if `name` resolves to a raw slot in the
    /// current or an enclosing body (without mutating captures).
    fn direct_raw_var_kind(&self, name: &str) -> Option<u8> {
        #[inline]
        fn slot_kind(s: u32) -> u8 {
            if s & RAW_DOUBLE != 0 {
                NUM_DOUBLE
            } else if s & RAW_CHAR != 0 {
                NUM_CHAR
            } else {
                NUM_INT
            }
        }
        for b in self.bodies.iter().rev() {
            if let Some(&s) = b.locals.get(name) {
                return (s & RAW != 0).then(|| slot_kind(s));
            }
            if let Some(&s) = b.raw_capture_index.get(name) {
                return Some(slot_kind(s));
            }
            if b.capture_index.contains_key(name) {
                return None;
            }
        }
        None
    }

    /// Infers a packed 2-bit-per-param `raw_kinds` mask for a join point `name` (`arity <= 64`)
    /// when every jump call site in `body` supplies a uniform raw numeric kind (`NUM_INT`,
    /// `NUM_CHAR`, or `NUM_DOUBLE`) for parameter `i`, and either `code` strictly evaluates
    /// parameter `i` or every jump argument is already a WHNF numeric literal / raw variable.
    fn infer_join_raw_kinds(
        &self,
        name: &str,
        param_names: &[&str],
        used_mask: u64,
        code: &Core,
        body: &Core,
    ) -> u128 {
        if used_mask == 0 || param_names.is_empty() {
            return 0;
        }
        let n = param_names.len().min(64);
        let evaluated = crate::core::simplify::certainly_evaluated(code);
        let strict_param: Vec<bool> = (0..n)
            .map(|i| (used_mask & (1u64 << i)) != 0 && evaluated.contains(param_names[i]))
            .collect();
        let mut acc: Vec<Option<u8>> = vec![None; n];
        // Local bindings inside `body`: `name -> (num_kind, is_already_whnf)`.
        let mut local_info: HashMap<&str, (u8, bool)> = HashMap::default();

        fn merge_opt(dst: &mut Option<u8>, k: Option<u8>) {
            let Some(kv) = k else { return };
            if kv == 0 {
                *dst = Some(0);
                return;
            }
            match *dst {
                None => *dst = Some(kv),
                Some(prev) if prev == kv => {}
                Some(_) => *dst = Some(0),
            }
        }

        fn arg_kind<'a>(
            lower: &LoweringCtx<'_>,
            a: &'a Core,
            allow_eval: bool,
            local_info: &HashMap<&'a str, (u8, bool)>,
            depth: u8,
        ) -> Option<u8> {
            if depth > 12 {
                return Some(0);
            }
            match a {
                Core::Lit(Lit::Int(_)) => Some(NUM_INT),
                Core::Lit(Lit::Char(_)) => Some(NUM_CHAR),
                Core::Lit(Lit::Double(_)) => Some(NUM_DOUBLE),
                Core::Lit(_) => Some(0),
                Core::Fail(_) => if allow_eval { None } else { Some(0) },
                Core::Var(v) => {
                    if let Some(&(k, is_whnf)) = local_info.get(v.as_str()) {
                        if k != 0 && (allow_eval || is_whnf) {
                            Some(k)
                        } else {
                            Some(0)
                        }
                    } else if let Some(k) = lower.direct_raw_var_kind(v) {
                        Some(k)
                    } else {
                        Some(0)
                    }
                }
                Core::Prim(p, args) if p == "raise#" && args.len() == 1 => {
                    if allow_eval { None } else { Some(0) }
                }
                Core::Prim(p, args) if allow_eval && p == "seq" && args.len() == 2 => {
                    arg_kind(lower, &args[1], true, local_info, depth + 1)
                }
                Core::Prim(p, args)
                    if allow_eval
                        && matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                        && args.len() == 1 =>
                {
                    arg_kind(lower, &args[0], true, local_info, depth + 1)
                }
                Core::Prim(p, _) if allow_eval => Some(prim_numeric_result_kind(p).unwrap_or(0)),
                Core::App(..) if allow_eval => {
                    let (f, args) = spine(a);
                    if let Core::Var(g) = f {
                        if !local_info.contains_key(g.as_str()) {
                            if is_diverging_call(g.as_str(), args.len()) {
                                return None;
                            }
                            if let Some(k) = lower.raw_call(a) {
                                return Some(k);
                            }
                        }
                    }
                    Some(0)
                }
                _ => Some(0),
            }
        }

        #[allow(clippy::too_many_arguments)]
        fn walk<'a>(
            lower: &LoweringCtx<'_>,
            e: &'a Core,
            jname: &str,
            arity: usize,
            used_mask: u64,
            strict_param: &[bool],
            local_info: &mut HashMap<&'a str, (u8, bool)>,
            acc: &mut [Option<u8>],
        ) {
            match e {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) | Core::Lam(..) | Core::Con(..) => {}
                Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                    walk(lower, &args[1], jname, arity, used_mask, strict_param, local_info, acc);
                }
                Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                    walk(lower, &args[0], jname, arity, used_mask, strict_param, local_info, acc);
                }
                Core::Prim(..) => {}
                Core::App(..) => {
                    let (f, args) = spine(e);
                    if matches!(f, Core::Var(v) if v.as_str() == jname) && args.len() == arity {
                        for i in 0..acc.len() {
                            if (used_mask & (1u64 << i)) == 0 || acc[i] == Some(0) {
                                continue;
                            }
                            let k = arg_kind(lower, args[i], strict_param[i], local_info, 0);
                            merge_opt(&mut acc[i], k);
                        }
                    }
                }
                Core::Let(bs, inner) => {
                    if bs.iter().any(|(x, _)| x.as_str() == jname) {
                        return;
                    }
                    let is_j = is_join(bs, inner);
                    if is_j {
                        let mut cur = &bs[0].1;
                        let mut jps = Vec::new();
                        while let Core::Lam(p, next) = cur {
                            jps.push((p.as_str(), local_info.insert(p.as_str(), (0, false))));
                            cur = next;
                        }
                        walk(lower, cur, jname, arity, used_mask, strict_param, local_info, acc);
                        for (p, prev) in jps.into_iter().rev() {
                            match prev {
                                Some(v) => { local_info.insert(p, v); }
                                None => { local_info.remove(p); }
                            }
                        }
                    }
                    let mut saved = Vec::with_capacity(bs.len());
                    for (x, r) in bs {
                        let info = if bs.len() == 1 && !mentions(r, x) && !is_j {
                            let k = arg_kind(lower, r, true, local_info, 0).unwrap_or(0);
                            (k, false)
                        } else {
                            (0, false)
                        };
                        saved.push((x.as_str(), local_info.insert(x.as_str(), info)));
                    }
                    walk(lower, inner, jname, arity, used_mask, strict_param, local_info, acc);
                    for (x, prev) in saved.into_iter().rev() {
                        match prev {
                            Some(v) => { local_info.insert(x, v); }
                            None => { local_info.remove(x); }
                        }
                    }
                }
                Core::Case(s, b, alts) => {
                    let sk = arg_kind(lower, s, true, local_info, 0).unwrap_or(0);
                    let br_kind = match s.as_ref() {
                        Core::Prim(p, args) => pair_prim_val_kind(p, args.len()),
                        _ => None,
                    };
                    let prev_b = local_info.insert(b.as_str(), (sk, true));
                    for alt in alts {
                        match alt {
                            Alt::Con(c, vars, rhs) => {
                                if b.as_str() == jname || vars.iter().any(|v| v.as_str() == jname) {
                                    continue;
                                }
                                let layout = lower.unboxed_cons.get(c.as_str()).filter(|l| l.arity == vars.len());
                                let mut vs = Vec::with_capacity(vars.len());
                                for (i, v) in vars.iter().enumerate() {
                                    let vk = if let Some(l) = layout {
                                        l.field_kinds[i]
                                    } else if c == "Builtin.(,)" && vars.len() == 2 && i == 1 {
                                        br_kind.unwrap_or(0)
                                    } else {
                                        0
                                    };
                                    vs.push((v.as_str(), local_info.insert(v.as_str(), (vk, vk != 0))));
                                }
                                walk(lower, rhs, jname, arity, used_mask, strict_param, local_info, acc);
                                for (v, prev) in vs.into_iter().rev() {
                                    match prev {
                                        Some(val) => { local_info.insert(v, val); }
                                        None => { local_info.remove(v); }
                                    }
                                }
                            }
                            Alt::Lit(lit, rhs) => {
                                if b.as_str() == jname {
                                    continue;
                                }
                                let lk = match lit {
                                    Lit::Int(_) => NUM_INT,
                                    Lit::Char(_) => NUM_CHAR,
                                    Lit::Double(_) => NUM_DOUBLE,
                                    _ => 0,
                                };
                                let old_b = if lk != 0 && sk == 0 {
                                    local_info.insert(b.as_str(), (lk, true))
                                } else {
                                    None
                                };
                                walk(lower, rhs, jname, arity, used_mask, strict_param, local_info, acc);
                                if let Some(ob) = old_b {
                                    local_info.insert(b.as_str(), ob);
                                }
                            }
                            Alt::Default(rhs) => {
                                if b.as_str() == jname {
                                    continue;
                                }
                                walk(lower, rhs, jname, arity, used_mask, strict_param, local_info, acc);
                            }
                        }
                    }
                    match prev_b {
                        Some(v) => { local_info.insert(b.as_str(), v); }
                        None => { local_info.remove(b.as_str()); }
                    }
                }
            }
        }

        walk(self, body, name, param_names.len(), used_mask, &strict_param, &mut local_info, &mut acc);
        let mut mask: u128 = 0;
        for (i, slot) in acc.into_iter().enumerate() {
            if let Some(k) = slot.filter(|&k| k != 0) {
                mask |= (k as u128) << (i * 2);
            }
        }
        mask
    }

    /// Lowers a lazy `Core::Con(con, args)` as `SBind::Con` if all unboxed raw fields are already
    /// direct raw variables or numeric literals; returns `None` if evaluation/unboxing is required
    /// (in which case callers lower it as a lazy `SBind::Closure` thunk).
    fn try_direct_con_bind(&mut self, con: &str, args: &[Core]) -> Option<SBind> {
        let Some(layout) = self.unboxed_cons.get(con).filter(|l| l.arity == args.len()).cloned() else {
            let atoms: Vec<Atom> = args.iter().map(|a| self.atom(a)).collect();
            return Some(SBind::Con(con.to_string(), atoms));
        };
        let all_raw_direct = args.iter().enumerate().all(|(i, a)| {
            layout.field_kinds[i] == 0
                || match a {
                    Core::Var(v) => self.is_direct_raw_var(v),
                    Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_)) => true,
                    _ => false,
                }
        });
        if !all_raw_direct {
            return None;
        }
        let core_atoms: Vec<Atom> = args
            .iter()
            .enumerate()
            .map(|(i, a)| {
                if layout.field_kinds[i] != 0 {
                    match a {
                        Core::Var(v) => self.resolve(v),
                        Core::Lit(l) => Atom::Lit(slit(l)),
                        _ => unreachable!(),
                    }
                } else {
                    self.atom(a)
                }
            })
            .collect();
        let phys_atoms: Vec<Atom> = layout.phys_to_core.iter().map(|&ci| core_atoms[ci].clone()).collect();
        Some(SBind::Con(con.to_string(), phys_atoms))
    }

    /// Lowers the argument preparation and `SExpr::CallWorker` of an exact worker call, returning
    /// `(raw_arg_evals, pending_let_binds, call_worker)` so callers can wrap them outside an
    /// unpacking `SExpr::Case` for `PairRet` workers.
    fn worker_call_parts(
        &mut self,
        f: &Core,
        args: &[&Core],
    ) -> Option<(Vec<(u32, SExpr)>, Vec<(u32, SBind)>, SExpr)> {
        let Core::Var(g) = f else { return None };
        if !self.can_invoke_worker(g.as_str(), args) {
            return None;
        }
        let raw = self.workers.get(g.as_str())?.clone();
        let kinds = self.numeric.params.get(g.as_str()).cloned();
        let mut evals: Vec<(u32, SExpr)> = Vec::new();
        let mut atoms: Vec<Option<Atom>> = vec![None; args.len()];
        for (i, a) in args.iter().enumerate() {
            if !raw[i] {
                continue;
            }
            let direct = match a {
                Core::Var(v) if self.is_direct_raw_var(v) => Some(self.resolve(v)),
                Core::Lit(l @ (Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => Some(Atom::Lit(slit(l))),
                _ => None,
            };
            match direct {
                Some(at) => atoms[i] = Some(at),
                None => {
                    let scrut = self.strict_in(a, Ctx::RawScrut);
                    let kind = kinds.as_ref().and_then(|ks| ks.get(i).copied()).unwrap_or(NUM_INT);
                    let slot = self.bind_raw(&format!("w%{}", self.next_join), kind);
                    self.next_join += 1;
                    evals.push((slot, scrut));
                    atoms[i] = Some(Atom::Slot(slot));
                }
            }
        }
        let mark = self.pending_len();
        let Atom::Global(gi) = self.atom(f) else { return None };
        let aa: Vec<Atom> = args.iter().zip(atoms).map(|(a, at)| at.unwrap_or_else(|| self.atom(a))).collect();
        let pending_binds: Vec<(u32, SBind)> = self.bodies.last_mut().expect("body").pending.drain(mark..).collect();
        Some((evals, pending_binds, SExpr::CallWorker(gi, aa)))
    }

    /// An exact call of a function with a worker: each raw parameter's argument is a raw slot or a
    /// number literal, evaluated first (into a fresh raw slot) otherwise; every raw parameter is
    /// either strict or receives a guaranteed-WHNF argument (checked by `can_invoke_worker`).
    fn worker_call(&mut self, f: &Core, args: &[&Core]) -> Option<SExpr> {
        let (evals, pending_binds, mut e) = self.worker_call_parts(f, args)?;
        if !pending_binds.is_empty() {
            e = SExpr::Let(pending_binds, Box::new(e));
        }
        for (slot, scrut) in evals.into_iter().rev() {
            e = SExpr::Case(Box::new(scrut), slot, vec![SAlt::Default(e)]);
        }
        Some(e)
    }

    /// Wraps an operation with the allocations of the objects its arguments needed.
    fn allocating(&mut self, mark: usize, op: SExpr) -> SExpr {
        let b = self.bodies.last_mut().expect("body");
        if b.pending.len() == mark {
            return op;
        }
        let bindings: Vec<(u32, SBind)> = b.pending.drain(mark..).collect();
        SExpr::Let(bindings, Box::new(op))
    }

    /// The join point a variable names in the current body, when it is applied to `n` arguments.
    fn join(&self, name: &str, n: usize) -> Option<JoinEntry> {
        let b = self.bodies.last()?;
        b.joins.get(name).copied().filter(|j| j.arity == n)
    }

    /// Binds a name to a fresh raw slot of the given numeric kind (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`).
    fn bind_raw(&mut self, name: &str, kind: u8) -> u32 {
        let b = self.bodies.last_mut().expect("body");
        b.joins.remove(name);
        let s = RAW | raw_kind_bits(kind) | b.nraw;
        b.nraw += 1;
        b.locals.insert(name.to_string(), s);
        s
    }

    fn bind_local(&mut self, name: &str) -> u32 {
        let b = self.bodies.last_mut().expect("body");
        b.joins.remove(name);
        let s = b.fresh_slot();
        b.locals.insert(name.to_string(), s);
        s
    }

    /// Letrec bindings: slots are bound first (so the right-hand sides can refer to each other),
    /// then closures and direct constructors are lowered into one batched `SExpr::Let`.
    fn let_binds(&mut self, binds: &[(String, Core)]) -> Vec<(u32, SBind)> {
        let slots: Vec<u32> = binds.iter().map(|(n, _)| self.bind_local(n)).collect();
        let mark = self.pending_len();
        let mut out = Vec::with_capacity(binds.len());
        for (slot, (_, rhs)) in slots.into_iter().zip(binds) {
            if let Core::Con(con, args) = rhs {
                if let Some(bind) = self.try_direct_con_bind(con, args) {
                    out.push((slot, bind));
                    continue;
                }
            }
            out.push((slot, SBind::Closure(self.closure_of(rhs))));
        }
        let mut all: Vec<(u32, SBind)> = self.bodies.last_mut().expect("body").pending.drain(mark..).collect();
        all.extend(out);
        all
    }

    fn alt(&mut self, a: &Alt) -> SAlt {
        match a {
            Alt::Con(name, vars, body) => {
                let mut saved: Vec<(String, Option<u32>, Option<JoinEntry>)> = Vec::new();
                if let Some(layout) = self.unboxed_cons.get(name).filter(|l| l.arity == vars.len()).cloned() {
                    let core_slots: Vec<u32> = vars
                        .iter()
                        .enumerate()
                        .map(|(i, v)| {
                            if !free_mentions(body, v) || vars[i + 1..].iter().any(|u| u == v) {
                                UNUSED_SLOT
                            } else {
                                let b = self.bodies.last().expect("body");
                                saved.push((v.clone(), b.locals.get(v).copied(), b.joins.get(v).copied()));
                                if layout.field_kinds[i] != 0 {
                                    self.bind_raw(v, layout.field_kinds[i])
                                } else {
                                    self.bind_local(v)
                                }
                            }
                        })
                        .collect();
                    let phys_slots: Vec<u32> = layout.phys_to_core.iter().map(|&ci| core_slots[ci]).collect();
                    let res = SAlt::Con(name.clone(), phys_slots, self.strict(body));
                    let b = self.bodies.last_mut().expect("body");
                    for (v, prev_local, prev_join) in saved.into_iter().rev() {
                        match prev_local {
                            Some(s) => { b.locals.insert(v.clone(), s); }
                            None => { b.locals.remove(&v); }
                        }
                        match prev_join {
                            Some(j) => { b.joins.insert(v, j); }
                            None => { b.joins.remove(&v); }
                        }
                    }
                    return res;
                }
                let slots = vars
                    .iter()
                    .enumerate()
                    .map(|(i, v)| {
                        if free_mentions(body, v) && !vars[i + 1..].iter().any(|u| u == v) {
                            let b = self.bodies.last().expect("body");
                            saved.push((v.clone(), b.locals.get(v).copied(), b.joins.get(v).copied()));
                            self.bind_local(v)
                        } else {
                            UNUSED_SLOT
                        }
                    })
                    .collect();
                let res = SAlt::Con(name.clone(), slots, self.strict(body));
                let b = self.bodies.last_mut().expect("body");
                for (v, prev_local, prev_join) in saved.into_iter().rev() {
                    match prev_local {
                        Some(s) => { b.locals.insert(v.clone(), s); }
                        None => { b.locals.remove(&v); }
                    }
                    match prev_join {
                        Some(j) => { b.joins.insert(v, j); }
                        None => { b.joins.remove(&v); }
                    }
                }
                res
            }
            Alt::Lit(l, body) => SAlt::Lit(l.clone(), self.strict(body)),
            Alt::Default(body) => SAlt::Default(self.strict(body)),
        }
    }

    /// An operand for a primitive that can accept either a raw slot or a boxed atom.
    fn raw_or_boxed_atom(&mut self, e: &Core) -> Atom {
        match e {
            Core::Var(v) => self.resolve(v),
            other => self.atom(other),
        }
    }

    /// A boxed argument: a variable or literal is passed as it is (boxing a raw slot on demand);
    /// a constructor is allocated directly in WHNF (zero heap allocation for nullary constructors,
    /// exposing nested selector thunks); anything else becomes a closure.
    fn atom(&mut self, e: &Core) -> Atom {
        match e {
            Core::Var(v) => match self.resolve(v) {
                Atom::Slot(r) if r & RAW != 0 => {
                    let depth = self.bodies.len() - 1;
                    self.box_raw_at(depth, r)
                }
                other => other,
            },
            // Numbers, small Integers, characters, Addr# tables and short strings are static objects; the others are built when they are used.
            Core::Lit(l @ (Lit::Int(_) | Lit::Double(_) | Lit::Char(_) | Lit::Addr(_))) => Atom::Lit(slit(l)),
            Core::Lit(Lit::Integer(s)) if s.parse::<i64>().is_ok() => Atom::Lit(SLit::Integer(s.clone())),
            Core::Lit(Lit::Str(s)) if s.len() <= MAX_STATIC_STR_LEN => Atom::Lit(SLit::Str(s.clone())),
            Core::Con(con, args) => {
                if let Some(bind) = self.try_direct_con_bind(con, args) {
                    let b = self.bodies.last_mut().expect("body");
                    let s = b.fresh_slot();
                    b.pending.push((s, bind));
                    return Atom::Slot(s);
                }
                let c = self.closure_of(e);
                let b = self.bodies.last_mut().expect("body");
                let s = b.fresh_slot();
                b.pending.push((s, SBind::Closure(c)));
                Atom::Slot(s)
            }
            other => {
                // A delayed expression (or a lambda): a closure, allocated before the operation.
                let c = self.closure_of(other);
                let b = self.bodies.last_mut().expect("body");
                let s = b.fresh_slot();
                b.pending.push((s, SBind::Closure(c)));
                Atom::Slot(s)
            }
        }
    }
}

const COMPACT_SLOTS_MAX: usize = 4096;

#[derive(Clone)]
enum SlotBitSet {
    Small(u64),
    Large(Box<[u64]>),
}

impl SlotBitSet {
    #[inline]
    fn new(nwords: usize) -> Self {
        if nwords <= 1 {
            Self::Small(0)
        } else {
            Self::Large(vec![0u64; nwords].into_boxed_slice())
        }
    }

    fn full(n: usize) -> Self {
        let nwords = (n + 63) / 64;
        if nwords <= 1 {
            let mask = if n == 0 {
                0
            } else if n == 64 {
                u64::MAX
            } else {
                (1u64 << n) - 1
            };
            Self::Small(mask)
        } else {
            let mut words = vec![u64::MAX; nwords];
            let rem = n % 64;
            if rem != 0 {
                words[nwords - 1] = (1u64 << rem) - 1;
            }
            Self::Large(words.into_boxed_slice())
        }
    }

    #[inline]
    fn is_empty(&self) -> bool {
        match self {
            Self::Small(w) => *w == 0,
            Self::Large(ws) => ws.iter().all(|&w| w == 0),
        }
    }

    #[inline]
    fn set(&mut self, i: usize) {
        match self {
            Self::Small(w) => *w |= 1u64 << i,
            Self::Large(ws) => ws[i / 64] |= 1u64 << (i % 64),
        }
    }

    #[inline]
    fn clear(&mut self, i: usize) {
        match self {
            Self::Small(w) => *w &= !(1u64 << i),
            Self::Large(ws) => ws[i / 64] &= !(1u64 << (i % 64)),
        }
    }

    #[inline]
    fn contains(&self, i: usize) -> bool {
        match self {
            Self::Small(w) => (*w & (1u64 << i)) != 0,
            Self::Large(ws) => (ws[i / 64] & (1u64 << (i % 64))) != 0,
        }
    }

    #[inline]
    fn or_assign(&mut self, other: &Self) {
        match (self, other) {
            (Self::Small(a), Self::Small(b)) => *a |= *b,
            (Self::Large(a), Self::Large(b)) => {
                for (x, y) in a.iter_mut().zip(b.iter()) {
                    *x |= *y;
                }
            }
            _ => unreachable!("mismatched SlotBitSet widths"),
        }
    }

    #[inline]
    fn and_not_assign(&mut self, other: &Self) {
        match (self, other) {
            (Self::Small(a), Self::Small(b)) => *a &= !*b,
            (Self::Large(a), Self::Large(b)) => {
                for (x, y) in a.iter_mut().zip(b.iter()) {
                    *x &= !*y;
                }
            }
            _ => unreachable!("mismatched SlotBitSet widths"),
        }
    }

    #[inline]
    fn for_each(&self, mut f: impl FnMut(usize)) {
        match self {
            Self::Small(w) => {
                let mut rem = *w;
                while rem != 0 {
                    let bit = rem.trailing_zeros() as usize;
                    f(bit);
                    rem &= rem - 1;
                }
            }
            Self::Large(ws) => {
                for (wi, &w) in ws.iter().enumerate() {
                    let mut rem = w;
                    while rem != 0 {
                        let bit = rem.trailing_zeros() as usize;
                        f(wi * 64 + bit);
                        rem &= rem - 1;
                    }
                }
            }
        }
    }
}

struct FlatAdj {
    nwords: usize,
    words: Vec<u64>,
}

impl FlatAdj {
    fn new(n: usize, nwords: usize) -> Self {
        Self { nwords, words: vec![0u64; n * nwords] }
    }

    #[inline]
    fn interfere(&mut self, def: usize, live: &SlotBitSet) {
        let nw = self.nwords;
        let def_base = def * nw;
        let def_w = def / 64;
        let def_bit = 1u64 << (def % 64);
        match live {
            SlotBitSet::Small(w) => {
                let m = *w & !def_bit;
                if m == 0 {
                    return;
                }
                self.words[def_base] |= m;
                let mut rem = m;
                while rem != 0 {
                    let j = rem.trailing_zeros() as usize;
                    self.words[j * nw] |= def_bit;
                    rem &= rem - 1;
                }
            }
            SlotBitSet::Large(ws) => {
                for (wi, &w) in ws.iter().enumerate() {
                    let mut m = w;
                    if wi == def_w {
                        m &= !def_bit;
                    }
                    if m == 0 {
                        continue;
                    }
                    self.words[def_base + wi] |= m;
                    let mut rem = m;
                    while rem != 0 {
                        let j = wi * 64 + rem.trailing_zeros() as usize;
                        self.words[j * nw + def_w] |= def_bit;
                        rem &= rem - 1;
                    }
                }
            }
        }
    }

    #[inline]
    fn for_each_neighbor(&self, i: usize, mut f: impl FnMut(usize)) {
        let row = &self.words[i * self.nwords..(i + 1) * self.nwords];
        for (wi, &w) in row.iter().enumerate() {
            let mut rem = w;
            while rem != 0 {
                let bit = rem.trailing_zeros() as usize;
                f(wi * 64 + bit);
                rem &= rem - 1;
            }
        }
    }
}

fn greedy_color(
    n: usize,
    nwords: usize,
    active: &SlotBitSet,
    adj: &FlatAdj,
    priority: &[usize],
) -> (Vec<u32>, u32, bool) {
    let mut color = vec![u32::MAX; n];
    let mut max_color = 0u32;
    let mut colored_any = false;
    let mut used = vec![0u64; nwords];
    let mut assign = |i: usize| {
        if color[i] != u32::MAX {
            return;
        }
        used.fill(0);
        adj.for_each_neighbor(i, |j| {
            let c = color[j];
            if c != u32::MAX {
                let ci = c as usize;
                used[ci / 64] |= 1u64 << (ci % 64);
            }
        });
        let mut col = 0u32;
        for (wi, &w) in used.iter().enumerate() {
            if w != u64::MAX {
                col = (wi * 64) as u32 + (!w).trailing_zeros();
                break;
            }
        }
        color[i] = col;
        max_color = max_color.max(col);
        colored_any = true;
    };
    for &i in priority {
        assign(i);
    }
    for i in 0..n {
        if active.contains(i) {
            assign(i);
        }
    }
    (color, max_color, colored_any)
}

/// Compacts raw slot indices in `c` via backward liveness + interference-graph greedy coloring
/// so dead sequential raw temporaries reuse slots and shrink the frame size (e.g. `fib`: 7 -> 2).
fn compact_raw_slots(c: &mut SClosure) {
    let n = c.nraw as usize;
    if n <= 1 || n > COMPACT_SLOTS_MAX {
        return;
    }
    let nwords = (n + 63) / 64;
    let all_mask = SlotBitSet::full(n);
    let mut adj = FlatAdj::new(n, nwords);
    let mut active = SlotBitSet::new(nwords);

    let mark_atom = |a: &Atom, out: &mut SlotBitSet, active: &mut SlotBitSet| {
        if let Atom::Slot(s) = a {
            if *s & RAW != 0 {
                let idx = (*s & !RAW_MASK) as usize;
                out.set(idx);
                active.set(idx);
            }
        }
    };

    fn liveness(
        e: &SExpr,
        live_after: &SlotBitSet,
        nwords: usize,
        all_mask: &SlotBitSet,
        joins: &mut HashMap<u32, (SlotBitSet, SlotBitSet, Vec<usize>)>,
        adj: &mut FlatAdj,
        active: &mut SlotBitSet,
        mark_atom: &impl Fn(&Atom, &mut SlotBitSet, &mut SlotBitSet),
    ) -> SlotBitSet {
        match e {
            SExpr::Atom(a) => {
                let mut out = live_after.clone();
                mark_atom(a, &mut out, active);
                out
            }
            SExpr::App(f, args) => {
                let mut out = live_after.clone();
                mark_atom(f, &mut out, active);
                for a in args {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::CallWorker(_, args)
            | SExpr::Con(_, args)
            | SExpr::SumRet(_, args)
            | SExpr::Prim(_, args) => {
                let mut out = live_after.clone();
                for a in args {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::Let(binds, body) => {
                let mut body_in = liveness(body, live_after, nwords, all_mask, joins, adj, active, mark_atom);
                for (_, b) in binds {
                    match b {
                        SBind::BoxRaw(r) => {
                            let idx = (*r & !RAW_MASK) as usize;
                            body_in.set(idx);
                            active.set(idx);
                        }
                        _ => {
                            for a in b.atoms() {
                                mark_atom(a, &mut body_in, active);
                            }
                        }
                    }
                }
                body_in
            }
            SExpr::Case(scrut, bslot, alts) => {
                let mut alts_in = SlotBitSet::new(nwords);
                for a in alts {
                    let (con_slots, b) = match a {
                        SAlt::Con(_, slots, b) | SAlt::SumTag(_, slots, b) => (slots.as_slice(), b),
                        SAlt::Lit(_, b) | SAlt::Default(b) => (&[][..], b),
                    };
                    let mut branch_in = liveness(b, live_after, nwords, all_mask, joins, adj, active, mark_atom);
                    let mut con_def = SlotBitSet::new(nwords);
                    for &s in con_slots {
                        if s & RAW != 0 {
                            let d = (s & !RAW_MASK) as usize;
                            con_def.set(d);
                            active.set(d);
                        }
                    }
                    if !con_def.is_empty() {
                        let mut live_at_con = branch_in.clone();
                        live_at_con.or_assign(&con_def);
                        con_def.for_each(|d| adj.interfere(d, &live_at_con));
                        branch_in.and_not_assign(&con_def);
                    }
                    alts_in.or_assign(&branch_in);
                }
                if *bslot & RAW != 0 {
                    let d = (*bslot & !RAW_MASK) as usize;
                    active.set(d);
                    adj.interfere(d, &alts_in);
                    alts_in.clear(d);
                }
                liveness(scrut, &alts_in, nwords, all_mask, joins, adj, active, mark_atom)
            }
            SExpr::Closure(cl) => {
                let mut out = live_after.clone();
                for a in &cl.captures {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::Fail(_) => live_after.clone(),
            SExpr::Join(id, params, code, body) => {
                let mut code_in = liveness(code, live_after, nwords, all_mask, joins, adj, active, mark_atom);
                let mut param_set = SlotBitSet::new(nwords);
                let mut param_indices = Vec::new();
                for &p in params {
                    if p & RAW != 0 {
                        let d = (p & !RAW_MASK) as usize;
                        param_set.set(d);
                        active.set(d);
                        param_indices.push(d);
                    }
                }
                if !param_set.is_empty() {
                    let mut live_at_param = code_in.clone();
                    live_at_param.or_assign(&param_set);
                    param_set.for_each(|d| adj.interfere(d, &live_at_param));
                    code_in.and_not_assign(&param_set);
                }
                joins.insert(*id, (code_in, param_set, param_indices));
                liveness(body, live_after, nwords, all_mask, joins, adj, active, mark_atom)
            }
            SExpr::Jump(id, args) => {
                let mut u = SlotBitSet::new(nwords);
                for a in args {
                    mark_atom(a, &mut u, active);
                }
                if let Some((j_live, j_param_set, j_params)) = joins.get(id) {
                    if !j_params.is_empty() {
                        let mut live_at_jump = u.clone();
                        live_at_jump.or_assign(j_live);
                        live_at_jump.or_assign(j_param_set);
                        for &d in j_params {
                            adj.interfere(d, &live_at_jump);
                        }
                    }
                    u.or_assign(j_live);
                    u
                } else {
                    let mut out = all_mask.clone();
                    out.or_assign(&u);
                    out
                }
            }
        }
    }

    let empty = SlotBitSet::new(nwords);
    let mut joins = HashMap::default();
    let body_in = liveness(&c.body, &empty, nwords, &all_mask, &mut joins, &mut adj, &mut active, &mark_atom);
    let mut raw_entry = SlotBitSet::new(nwords);
    let mut priority = Vec::with_capacity(c.raw_args.len() + c.raw_free.len());
    for &(_, r) in c.raw_args.iter().chain(c.raw_free.iter()) {
        let d = (r & !RAW_MASK) as usize;
        raw_entry.set(d);
        active.set(d);
        priority.push(d);
    }
    if !raw_entry.is_empty() {
        let mut live_at_entry = body_in;
        live_at_entry.or_assign(&raw_entry);
        raw_entry.for_each(|d| adj.interfere(d, &live_at_entry));
    }

    let (color, max_color, colored_any) = greedy_color(n, nwords, &active, &adj, &priority);
    let new_nraw = if colored_any { max_color + 1 } else { 0 };
    if new_nraw >= c.nraw {
        return;
    }

    let remap = |s: &mut u32| {
        if *s & RAW != 0 {
            let idx = (*s & !RAW_MASK) as usize;
            let col = color[idx];
            debug_assert!(col != u32::MAX, "internal: uncolored raw slot {idx}");
            *s = RAW | (*s & RAW_KIND_MASK) | col;
        }
    };
    let remap_atom = |a: &mut Atom| {
        if let Atom::Slot(s) = a {
            remap(s);
        }
    };

    for (_, r) in &mut c.raw_args {
        remap(r);
    }
    for (_, r) in &mut c.raw_free {
        remap(r);
    }
    rewrite_expr(&mut c.body, &remap, &remap_atom);
    c.nraw = new_nraw;
}

/// Compacts local boxed pointer slot indices (`base..c.nslots`, where `base = c.arity + 1`) via
/// backward liveness + interference-graph greedy coloring so dead sequential `Let`/`Case`/`Join`
/// temporaries share stack slots, keeping frames small and avoiding large prologue zero-loops.
fn compact_ptr_slots(c: &mut SClosure) {
    let base = c.arity + 1;
    let n = c.nslots.saturating_sub(base) as usize;
    if n <= 1 || n > COMPACT_SLOTS_MAX {
        return;
    }
    let nslots = c.nslots;
    let nwords = (n + 63) / 64;
    let all_mask = SlotBitSet::full(n);
    let mut adj = FlatAdj::new(n, nwords);
    let mut active = SlotBitSet::new(nwords);

    let local_idx = |s: u32| -> Option<usize> {
        if s != UNUSED_SLOT && s & RAW == 0 && s >= base && s < nslots {
            Some((s - base) as usize)
        } else {
            None
        }
    };
    let mark_atom = |a: &Atom, out: &mut SlotBitSet, active: &mut SlotBitSet| {
        if let Atom::Slot(s) = a {
            if let Some(idx) = local_idx(*s) {
                out.set(idx);
                active.set(idx);
            }
        }
    };

    fn liveness(
        e: &SExpr,
        live_after: &SlotBitSet,
        nwords: usize,
        all_mask: &SlotBitSet,
        joins: &mut HashMap<u32, (SlotBitSet, SlotBitSet, Vec<usize>)>,
        adj: &mut FlatAdj,
        active: &mut SlotBitSet,
        local_idx: &impl Fn(u32) -> Option<usize>,
        mark_atom: &impl Fn(&Atom, &mut SlotBitSet, &mut SlotBitSet),
    ) -> SlotBitSet {
        match e {
            SExpr::Atom(a) => {
                let mut out = live_after.clone();
                mark_atom(a, &mut out, active);
                out
            }
            SExpr::App(f, args) => {
                let mut out = live_after.clone();
                mark_atom(f, &mut out, active);
                for a in args {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::CallWorker(_, args)
            | SExpr::Con(_, args)
            | SExpr::SumRet(_, args)
            | SExpr::Prim(_, args) => {
                let mut out = live_after.clone();
                for a in args {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::Let(binds, body) => {
                let mut body_in = liveness(body, live_after, nwords, all_mask, joins, adj, active, local_idx, mark_atom);
                let mut def_set = SlotBitSet::new(nwords);
                let mut rhs_uses = SlotBitSet::new(nwords);
                for (s, b) in binds {
                    if let Some(d) = local_idx(*s) {
                        def_set.set(d);
                        active.set(d);
                    }
                    for a in b.atoms() {
                        mark_atom(a, &mut rhs_uses, active);
                    }
                }
                // Codegen writes all LHS pointers before reading any RHS atoms (to support letrec),
                // so every LHS must interfere with `body_in`, all `rhs_uses`, and all sibling LHSes.
                if !def_set.is_empty() {
                    let mut live_at_def = body_in.clone();
                    live_at_def.or_assign(&rhs_uses);
                    live_at_def.or_assign(&def_set);
                    def_set.for_each(|d| adj.interfere(d, &live_at_def));
                    body_in.or_assign(&rhs_uses);
                    body_in.and_not_assign(&def_set);
                } else {
                    body_in.or_assign(&rhs_uses);
                }
                body_in
            }
            SExpr::Case(scrut, bslot, alts) => {
                let mut alts_in = SlotBitSet::new(nwords);
                for a in alts {
                    let (con_slots, b) = match a {
                        SAlt::Con(_, slots, b) | SAlt::SumTag(_, slots, b) => (slots.as_slice(), b),
                        SAlt::Lit(_, b) | SAlt::Default(b) => (&[][..], b),
                    };
                    let mut branch_in = liveness(b, live_after, nwords, all_mask, joins, adj, active, local_idx, mark_atom);
                    let mut con_def = SlotBitSet::new(nwords);
                    for &s in con_slots {
                        if let Some(d) = local_idx(s) {
                            con_def.set(d);
                            active.set(d);
                        }
                    }
                    if !con_def.is_empty() {
                        let mut live_at_con = branch_in.clone();
                        live_at_con.or_assign(&con_def);
                        con_def.for_each(|d| adj.interfere(d, &live_at_con));
                        branch_in.and_not_assign(&con_def);
                    }
                    alts_in.or_assign(&branch_in);
                }
                if let Some(d) = local_idx(*bslot) {
                    active.set(d);
                    adj.interfere(d, &alts_in);
                    alts_in.clear(d);
                }
                liveness(scrut, &alts_in, nwords, all_mask, joins, adj, active, local_idx, mark_atom)
            }
            SExpr::Closure(cl) => {
                let mut out = live_after.clone();
                for a in &cl.captures {
                    mark_atom(a, &mut out, active);
                }
                out
            }
            SExpr::Fail(_) => live_after.clone(),
            SExpr::Join(id, params, code, body) => {
                let mut code_in = liveness(code, live_after, nwords, all_mask, joins, adj, active, local_idx, mark_atom);
                let mut param_set = SlotBitSet::new(nwords);
                let mut param_indices = Vec::new();
                for &p in params {
                    if let Some(d) = local_idx(p) {
                        param_set.set(d);
                        active.set(d);
                        param_indices.push(d);
                    }
                }
                if !param_set.is_empty() {
                    let mut live_at_param = code_in.clone();
                    live_at_param.or_assign(&param_set);
                    param_set.for_each(|d| adj.interfere(d, &live_at_param));
                    code_in.and_not_assign(&param_set);
                }
                joins.insert(*id, (code_in, param_set, param_indices));
                liveness(body, live_after, nwords, all_mask, joins, adj, active, local_idx, mark_atom)
            }
            SExpr::Jump(id, args) => {
                let mut u = SlotBitSet::new(nwords);
                for a in args {
                    mark_atom(a, &mut u, active);
                }
                if let Some((j_live, j_param_set, j_params)) = joins.get(id) {
                    // `SExpr::Jump` copies `args` into `params` sequentially, so every join param
                    // must interfere with all jump args, all slots live into `code`, and each other.
                    if !j_params.is_empty() {
                        let mut live_at_jump = u.clone();
                        live_at_jump.or_assign(j_live);
                        live_at_jump.or_assign(j_param_set);
                        for &d in j_params {
                            adj.interfere(d, &live_at_jump);
                        }
                    }
                    u.or_assign(j_live);
                    u
                } else {
                    let mut out = all_mask.clone();
                    out.or_assign(&u);
                    out
                }
            }
        }
    }

    let empty = SlotBitSet::new(nwords);
    let mut joins = HashMap::default();
    let _ = liveness(
        &c.body,
        &empty,
        nwords,
        &all_mask,
        &mut joins,
        &mut adj,
        &mut active,
        &local_idx,
        &mark_atom,
    );

    let (color, max_color, colored_any) = greedy_color(n, nwords, &active, &adj, &[]);
    let new_nslots = base + if colored_any { max_color + 1 } else { 0 };
    if new_nslots >= c.nslots {
        return;
    }

    let remap = |s: &mut u32| {
        if let Some(idx) = local_idx(*s) {
            let col = color[idx];
            debug_assert!(col != u32::MAX, "internal: uncolored ptr slot {}", *s);
            *s = base + col;
        }
    };
    let remap_atom = |a: &mut Atom| {
        if let Atom::Slot(s) = a {
            remap(s);
        }
    };

    rewrite_expr(&mut c.body, &remap, &remap_atom);
    c.nslots = new_nslots;
}

fn rewrite_expr(e: &mut SExpr, remap: &impl Fn(&mut u32), remap_atom: &impl Fn(&mut Atom)) {
    match e {
        SExpr::Atom(a) => remap_atom(a),
        SExpr::App(f, args) => {
            remap_atom(f);
            args.iter_mut().for_each(remap_atom);
        }
        SExpr::CallWorker(_, args)
        | SExpr::Con(_, args)
        | SExpr::SumRet(_, args)
        | SExpr::Prim(_, args)
        | SExpr::Jump(_, args) => {
            args.iter_mut().for_each(remap_atom);
        }
        SExpr::Let(binds, body) => {
            for (s, b) in binds {
                remap(s);
                match b {
                    SBind::Closure(cl) => cl.captures.iter_mut().for_each(remap_atom),
                    SBind::Con(_, args) => args.iter_mut().for_each(remap_atom),
                    SBind::BoxRaw(r) => remap(r),
                }
            }
            rewrite_expr(body, remap, remap_atom);
        }
        SExpr::Case(scrut, bslot, alts) => {
            rewrite_expr(scrut, remap, remap_atom);
            remap(bslot);
            for a in alts {
                match a {
                    SAlt::Con(_, slots, b) | SAlt::SumTag(_, slots, b) => {
                        for s in slots {
                            remap(s);
                        }
                        rewrite_expr(b, remap, remap_atom);
                    }
                    SAlt::Lit(_, b) | SAlt::Default(b) => rewrite_expr(b, remap, remap_atom),
                }
            }
        }
        SExpr::Closure(cl) => cl.captures.iter_mut().for_each(remap_atom),
        SExpr::Fail(_) => {}
        SExpr::Join(_, params, code, body) => {
            for p in params {
                remap(p);
            }
            rewrite_expr(code, remap, remap_atom);
            rewrite_expr(body, remap, remap_atom);
        }
    }
}

/// Whether `e` (or the capture list of any nested closure it allocates) reads slot 0 or a free variable.
fn expr_uses_closure(e: &SExpr) -> bool {
    let atom = |a: &Atom| matches!(a, Atom::Slot(0) | Atom::Free(_));
    match e {
        SExpr::Atom(a) => atom(a),
        SExpr::App(f, args) => atom(f) || args.iter().any(atom),
        SExpr::CallWorker(_, args)
        | SExpr::Con(_, args)
        | SExpr::SumRet(_, args)
        | SExpr::Prim(_, args)
        | SExpr::Jump(_, args) => args.iter().any(atom),
        SExpr::Let(binds, body) => {
            binds.iter().any(|(_, b)| b.atoms().iter().any(atom)) || expr_uses_closure(body)
        }
        SExpr::Case(scrut, _, alts) => {
            expr_uses_closure(scrut)
                || alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                        expr_uses_closure(b)
                    }
                })
        }
        SExpr::Closure(c) => c.captures.iter().any(atom),
        SExpr::Fail(_) => false,
        SExpr::Join(_, _, code, body) => expr_uses_closure(code) || expr_uses_closure(body),
    }
}

/// Fuses `case (case ... of ... -> Con e1 .. en) as b of { Con x1 .. xn -> body; ... }` into
/// per-alternative multi-argument join points `let j_i = \used_vars -> body in ...`, eliminating
/// intermediate constructor heap allocations (e.g. `Iter`, `(,)`, `Maybe`, `Either`, `Reply`)
/// with zero code duplication. Any non-constructor leaves jump to a small fallback join point
/// that dispatches to the same `j_i` join points.
fn con_join_point(
    scrut: &Core,
    binder: &str,
    alts: &[Alt],
    unboxed_cons: &UnboxedCons,
    enclosing_locals: &[String],
    tag: u32,
) -> Option<Core> {
    if std::env::var_os("HSC_NO_CON_JOIN").is_some() || alts_free_mention(alts, binder) {
        return None;
    }
    let mut has_con_alt = false;
    for a in alts {
        let body = match a {
            Alt::Con(_, _, b) => {
                has_con_alt = true;
                b
            }
            Alt::Lit(_, b) | Alt::Default(b) => b,
        };
        // `is_join` peels all leading lambdas from a join RHS, so alt bodies that are lambdas
        // cannot be lowered as join points without changing their arity.
        if matches!(body, Core::Lam(..)) {
            return None;
        }
    }
    if !has_con_alt {
        return None;
    }

    fn match_alt(con: &str, arity: usize, alts: &[Alt]) -> Option<(usize, bool)> {
        let mut def = None;
        for (i, a) in alts.iter().enumerate() {
            match a {
                Alt::Con(c, vars, _) if c == con && vars.len() == arity => return Some((i, true)),
                Alt::Default(_) if def.is_none() => def = Some((i, false)),
                _ => {}
            }
        }
        def
    }

    fn match_nullary_con(con: &str, alts: &[Alt]) -> Option<usize> {
        alts.iter()
            .position(|a| matches!(a, Alt::Con(c, vars, _) if c == con && vars.is_empty()))
    }

    fn is_bottom_leaf(e: &Core) -> bool {
        match e {
            Core::Fail(_) => true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
            Core::App(..) => {
                let (f, args) = spine(e);
                matches!(f, Core::Var(g) if is_diverging_call(g.as_str(), args.len()))
            }
            _ => false,
        }
    }

    fn analyze(
        e: &Core,
        alts: &[Alt],
        shadowed: &mut Vec<String>,
        alt_uses: &mut [usize],
        con_leaves: &mut usize,
        fallback_uses: &mut usize,
    ) -> bool {
        if is_bottom_leaf(e) {
            return true;
        }
        match e {
            Core::Case(_, b, inner_alts) => {
                let saved = shadowed.len();
                shadowed.push(b.clone());
                let ok = inner_alts.iter().all(|a| match a {
                    Alt::Con(_, vs, body) => {
                        let s2 = shadowed.len();
                        shadowed.extend(vs.iter().cloned());
                        let r = analyze(body, alts, shadowed, alt_uses, con_leaves, fallback_uses);
                        shadowed.truncate(s2);
                        r
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        analyze(body, alts, shadowed, alt_uses, con_leaves, fallback_uses)
                    }
                });
                shadowed.truncate(saved);
                ok
            }
            Core::Let(bs, body) => {
                if is_join(bs, body) {
                    return false;
                }
                let saved = shadowed.len();
                for (x, _) in bs {
                    shadowed.push(x.clone());
                }
                let ok = analyze(body, alts, shadowed, alt_uses, con_leaves, fallback_uses);
                shadowed.truncate(saved);
                ok
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                analyze(&args[1], alts, shadowed, alt_uses, con_leaves, fallback_uses)
            }
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                analyze(&args[0], alts, shadowed, alt_uses, con_leaves, fallback_uses)
            }
            Core::Con(con, args) => {
                if let Some((idx, is_con)) = match_alt(con, args.len(), alts) {
                    alt_uses[idx] += 1;
                    if is_con {
                        *con_leaves += 1;
                    }
                } else {
                    *fallback_uses += 1;
                }
                true
            }
            Core::Var(con) if !shadowed.iter().any(|s| s == con) => {
                if let Some(idx) = match_nullary_con(con, alts) {
                    alt_uses[idx] += 1;
                    *con_leaves += 1;
                } else {
                    *fallback_uses += 1;
                }
                true
            }
            _ => {
                *fallback_uses += 1;
                true
            }
        }
    }

    let mut alt_uses = vec![0usize; alts.len()];
    let mut con_leaves = 0usize;
    let mut fallback_uses = 0usize;
    let mut shadowed_analyze = enclosing_locals.to_vec();
    if !analyze(scrut, alts, &mut shadowed_analyze, &mut alt_uses, &mut con_leaves, &mut fallback_uses) || con_leaves == 0 {
        return None;
    }

    fn is_head_strict_in(e: &Core, x: &str) -> bool {
        match e {
            Core::Var(v) => v == x,
            Core::Case(s, _, _) => is_head_strict_in(s, x),
            Core::Let(bs, body) => !bs.iter().any(|(b, _)| b == x) && is_head_strict_in(body, x),
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => is_head_strict_in(&args[0], x),
            Core::Prim(p, args)
                if !args.is_empty()
                    && matches!(
                        p.as_str(),
                        "+#" | "-#" | "*#" | "quotInt#" | "remInt#" | "andI#" | "orI#" | "xorI#"
                            | "notI#" | "negateInt#" | "==#" | "/=#" | "<#" | "<=#" | ">#" | ">=#"
                            | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#"
                            | "tagToEnum#" | "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#"
                            | "geChar#" | "ord#" | "chr#" | "plusWord#" | "minusWord#" | "timesWord#"
                            | "and#" | "or#" | "xor#" | "eqWord#" | "neWord#" | "ltWord#" | "leWord#"
                            | "gtWord#" | "geWord#" | "int2Word#" | "word2Int#" | "+##" | "-##" | "*##"
                            | "/##" | "==##" | "/=##" | "<##" | "<=##" | ">##" | ">=##"
                    ) =>
            {
                is_head_strict_in(&args[0], x)
            }
            _ => false,
        }
    }

    let mut used_cols: Vec<Vec<usize>> = Vec::with_capacity(alts.len());
    let mut strict_cols: Vec<Option<usize>> = Vec::with_capacity(alts.len());
    let mut j_names: Vec<Option<String>> = Vec::with_capacity(alts.len());
    for (i, a) in alts.iter().enumerate() {
        let active = alt_uses[i] > 0 || fallback_uses > 0;
        if !active {
            used_cols.push(Vec::new());
            strict_cols.push(None);
            j_names.push(None);
            continue;
        }
        let (cols, head_strict) = match a {
            Alt::Con(_, vars, rhs) => {
                let cs: Vec<usize> = vars
                    .iter()
                    .enumerate()
                    .filter_map(|(k, v)| {
                        (free_mentions(rhs, v) && !vars[k + 1..].iter().any(|u| u == v)).then_some(k)
                    })
                    .collect();
                if cs.len() > 8 {
                    return None;
                }
                let hs = cs.iter().copied().find(|&k| is_head_strict_in(rhs, &vars[k]));
                (cs, hs)
            }
            Alt::Lit(_, _) | Alt::Default(_) => (Vec::new(), None),
        };
        let jn = format!("{binder}%cj{tag}_{i}");
        if mentions(scrut, &jn) || alts_mention(alts, &jn) {
            return None;
        }
        used_cols.push(cols);
        strict_cols.push(head_strict);
        j_names.push(Some(jn));
    }

    let j_fb = format!("{binder}%cfb{tag}");
    let x_fb = format!("{binder}%cfx{tag}");
    if fallback_uses > 0
        && (mentions(scrut, &j_fb)
            || alts_mention(alts, &j_fb)
            || mentions(scrut, &x_fb)
            || alts_mention(alts, &x_fb))
    {
        return None;
    }

    #[allow(clippy::too_many_arguments)]
    fn rewrite(
        e: &Core,
        alts: &[Alt],
        shadowed: &mut Vec<String>,
        used_cols: &[Vec<usize>],
        strict_cols: &[Option<usize>],
        j_names: &[Option<String>],
        j_fb: &str,
        binder: &str,
        tag: u32,
        unboxed_cons: &UnboxedCons,
        leaf_id: &mut usize,
    ) -> Core {
        if is_bottom_leaf(e) {
            return e.clone();
        }
        match e {
            Core::Let(bs, body) => {
                let saved = shadowed.len();
                for (x, _) in bs {
                    shadowed.push(x.clone());
                }
                let out = Core::Let(
                    bs.clone(),
                    Box::new(rewrite(
                        body,
                        alts,
                        shadowed,
                        used_cols,
                        strict_cols,
                        j_names,
                        j_fb,
                        binder,
                        tag,
                        unboxed_cons,
                        leaf_id,
                    )),
                );
                shadowed.truncate(saved);
                out
            }
            Core::Case(s, b, inner_alts) => {
                let saved = shadowed.len();
                shadowed.push(b.clone());
                let new_alts = inner_alts
                    .iter()
                    .map(|a| match a {
                        Alt::Con(c, vs, body) => {
                            let s2 = shadowed.len();
                            shadowed.extend(vs.iter().cloned());
                            let nb = rewrite(
                                body,
                                alts,
                                shadowed,
                                used_cols,
                                strict_cols,
                                j_names,
                                j_fb,
                                binder,
                                tag,
                                unboxed_cons,
                                leaf_id,
                            );
                            shadowed.truncate(s2);
                            Alt::Con(c.clone(), vs.clone(), nb)
                        }
                        Alt::Lit(l, body) => Alt::Lit(
                            l.clone(),
                            rewrite(
                                body,
                                alts,
                                shadowed,
                                used_cols,
                                strict_cols,
                                j_names,
                                j_fb,
                                binder,
                                tag,
                                unboxed_cons,
                                leaf_id,
                            ),
                        ),
                        Alt::Default(body) => Alt::Default(rewrite(
                            body,
                            alts,
                            shadowed,
                            used_cols,
                            strict_cols,
                            j_names,
                            j_fb,
                            binder,
                            tag,
                            unboxed_cons,
                            leaf_id,
                        )),
                    })
                    .collect();
                shadowed.truncate(saved);
                Core::Case(s.clone(), b.clone(), new_alts)
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => Core::Prim(
                p.clone(),
                vec![
                    args[0].clone(),
                    rewrite(
                        &args[1],
                        alts,
                        shadowed,
                        used_cols,
                        strict_cols,
                        j_names,
                        j_fb,
                        binder,
                        tag,
                        unboxed_cons,
                        leaf_id,
                    ),
                ],
            ),
            Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => rewrite(
                &args[0],
                alts,
                shadowed,
                used_cols,
                strict_cols,
                j_names,
                j_fb,
                binder,
                tag,
                unboxed_cons,
                leaf_id,
            ),
            Core::Con(con, args) => {
                if let Some((idx, _)) = match_alt(con, args.len(), alts) {
                    let lid = *leaf_id;
                    *leaf_id += 1;
                    let jn = j_names[idx].as_ref().expect("active join");
                    let cols = &used_cols[idx];
                    let layout = unboxed_cons.get(con).filter(|l| l.arity == args.len());
                    let mut evals: Vec<(String, Core)> = Vec::new();
                    let mut head_strict_eval: Option<(String, Core)> = None;
                    let mut jump_args: Vec<Option<Core>> = vec![None; cols.len()];
                    for (k, arg) in args.iter().enumerate() {
                        let strict_raw = layout.is_some_and(|l| l.field_kinds[k] != 0);
                        let is_lit = matches!(arg, Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_) | Lit::Addr(_)));
                        let head_strict_thunk = strict_cols[idx] == Some(k)
                            && matches!(arg, Core::App(..) | Core::Prim(..) | Core::Case(..));
                        if let Some(pos) = cols.iter().position(|&c| c == k) {
                            if strict_raw && !is_lit {
                                let tmp = format!("{binder}%cf{tag}_{lid}_{k}");
                                evals.push((tmp.clone(), arg.clone()));
                                jump_args[pos] = Some(Core::Var(tmp));
                            } else if head_strict_thunk {
                                let tmp = format!("{binder}%cf{tag}_{lid}_{k}");
                                head_strict_eval = Some((tmp.clone(), arg.clone()));
                                jump_args[pos] = Some(Core::Var(tmp));
                            } else {
                                jump_args[pos] = Some(arg.clone());
                            }
                        } else if strict_raw && !is_lit {
                            let tmp = format!("{binder}%cu{tag}_{lid}_{k}");
                            evals.push((tmp, arg.clone()));
                        }
                    }
                    if let Some(hs) = head_strict_eval {
                        evals.push(hs);
                    }
                    let mut res = Core::Var(jn.clone());
                    for a in jump_args {
                        res = Core::App(Box::new(res), Box::new(a.expect("jump arg")));
                    }
                    for (tmp, ev) in evals.into_iter().rev() {
                        res = Core::Case(Box::new(ev), tmp, vec![Alt::Default(res)]);
                    }
                    return res;
                }
                let lid = *leaf_id;
                *leaf_id += 1;
                let v = format!("{j_fb}%v{lid}");
                Core::Case(
                    Box::new(e.clone()),
                    v.clone(),
                    vec![Alt::Default(Core::App(Box::new(Core::Var(j_fb.to_string())), Box::new(Core::Var(v))))],
                )
            }
            Core::Var(con) if !shadowed.iter().any(|s| s == con) => {
                if let Some(idx) = match_nullary_con(con, alts) {
                    let jn = j_names[idx].as_ref().expect("active join");
                    Core::Var(jn.clone())
                } else {
                    Core::App(Box::new(Core::Var(j_fb.to_string())), Box::new(e.clone()))
                }
            }
            other @ (Core::Var(_) | Core::Lit(_)) => {
                Core::App(Box::new(Core::Var(j_fb.to_string())), Box::new(other.clone()))
            }
            other => {
                let lid = *leaf_id;
                *leaf_id += 1;
                let v = format!("{j_fb}%v{lid}");
                Core::Case(
                    Box::new(other.clone()),
                    v.clone(),
                    vec![Alt::Default(Core::App(Box::new(Core::Var(j_fb.to_string())), Box::new(Core::Var(v))))],
                )
            }
        }
    }

    let mut leaf_id = 0usize;
    let mut shadowed_rewrite = enclosing_locals.to_vec();
    let mut out = rewrite(
        scrut,
        alts,
        &mut shadowed_rewrite,
        &used_cols,
        &strict_cols,
        &j_names,
        &j_fb,
        binder,
        tag,
        unboxed_cons,
        &mut leaf_id,
    );

    if fallback_uses > 0 {
        let fb_alts: Vec<Alt> = alts
            .iter()
            .enumerate()
            .map(|(i, a)| {
                let jn = j_names[i].as_ref().expect("active fallback join");
                match a {
                    Alt::Con(c, vars, _) => {
                        let mut call = Core::Var(jn.clone());
                        for &k in &used_cols[i] {
                            call = Core::App(Box::new(call), Box::new(Core::Var(vars[k].clone())));
                        }
                        Alt::Con(c.clone(), vars.clone(), call)
                    }
                    Alt::Lit(l, _) => Alt::Lit(l.clone(), Core::Var(jn.clone())),
                    Alt::Default(_) => Alt::Default(Core::Var(jn.clone())),
                }
            })
            .collect();
        let fb_rhs = Core::Lam(
            x_fb.clone(),
            Box::new(Core::Case(Box::new(Core::Var(x_fb)), binder.to_string(), fb_alts)),
        );
        out = Core::Let(vec![(j_fb, fb_rhs)], Box::new(out));
    }

    for i in (0..alts.len()).rev() {
        let Some(jn) = j_names[i].clone() else { continue };
        let rhs = match &alts[i] {
            Alt::Con(_, vars, body) => {
                let mut f = body.clone();
                for &k in used_cols[i].iter().rev() {
                    f = Core::Lam(vars[k].clone(), Box::new(f));
                }
                f
            }
            Alt::Lit(_, body) | Alt::Default(body) => body.clone(),
        };
        out = Core::Let(vec![(jn, rhs)], Box::new(out));
    }

    Some(out)
}

/// `case (case e of p -> r) of alts` as `let j = \x -> case x of alts in case e of p -> j r`: the
/// alternatives of the inner case end in calls of the join point `j`, so no case is a scrutinee.
fn join_point(scrut: &Core, binder: &str, alts: &[Alt]) -> Core {
    let j = format!("{binder}%join");
    let x = format!("{binder}%x");
    let body = Core::Case(Box::new(Core::Var(x.clone())), binder.to_string(), alts.to_vec());
    let join = Core::Lam(x, Box::new(body));
    let jumped = redirect(scrut, &j);
    Core::Let(vec![(j, join)], Box::new(jumped))
}

/// Replaces each result of `e` (the tail expressions of its cases and lets) with an application of
/// the join point `j` to it, preserving any inner join points by redirecting their bodies instead
/// of wrapping their tail calls (GHC's Case-of-Join rule).
fn redirect(e: &Core, j: &str) -> Core {
    let mut inner_joins: HashMap<&str, usize> = HashMap::default();
    redirect_with(e, j, &mut inner_joins)
}

fn redirect_with<'a>(e: &'a Core, j: &str, inner_joins: &mut HashMap<&'a str, usize>) -> Core {
    match e {
        Core::Let(binds, body) => {
            if is_join(binds, body) {
                let (jn, jrhs) = &binds[0];
                let (arity, code) = lambdas(jrhs);
                let mut params = Vec::with_capacity(arity);
                let mut cur = jrhs;
                while let Core::Lam(p, b) = cur {
                    params.push(p.as_str());
                    cur = b;
                }
                if jn != j && !params.iter().any(|&p| p == j) {
                    let saved_p: Vec<(&'a str, Option<usize>)> = params
                        .iter()
                        .map(|&p| (p, inner_joins.remove(p)))
                        .collect();
                    let new_code = redirect_with(code, j, inner_joins);
                    for (p, prev) in saved_p.into_iter().rev() {
                        if let Some(a) = prev {
                            inner_joins.insert(p, a);
                        }
                    }
                    let mut new_rhs = new_code;
                    for &p in params.iter().rev() {
                        new_rhs = Core::Lam(p.to_string(), Box::new(new_rhs));
                    }
                    let prev_j = inner_joins.insert(jn.as_str(), arity);
                    let new_body = redirect_with(body, j, inner_joins);
                    match prev_j {
                        Some(a) => {
                            inner_joins.insert(jn.as_str(), a);
                        }
                        None => {
                            inner_joins.remove(jn.as_str());
                        }
                    }
                    return Core::Let(vec![(jn.clone(), new_rhs)], Box::new(new_body));
                }
            }
            let saved: Vec<(&'a str, Option<usize>)> = binds
                .iter()
                .map(|(n, _)| (n.as_str(), inner_joins.remove(n.as_str())))
                .collect();
            let new_body = redirect_with(body, j, inner_joins);
            for (n, prev) in saved.into_iter().rev() {
                if let Some(a) = prev {
                    inner_joins.insert(n, a);
                }
            }
            Core::Let(binds.clone(), Box::new(new_body))
        }
        Core::Case(scrut, b, alts) => {
            let saved_b = inner_joins.remove(b.as_str());
            let new_alts = alts
                .iter()
                .map(|a| match a {
                    Alt::Con(c, vs, body) => {
                        let saved_vs: Vec<(&'a str, Option<usize>)> = vs
                            .iter()
                            .map(|v| (v.as_str(), inner_joins.remove(v.as_str())))
                            .collect();
                        let nb = redirect_with(body, j, inner_joins);
                        for (v, prev) in saved_vs.into_iter().rev() {
                            if let Some(a) = prev {
                                inner_joins.insert(v, a);
                            }
                        }
                        Alt::Con(c.clone(), vs.clone(), nb)
                    }
                    Alt::Lit(l, body) => Alt::Lit(l.clone(), redirect_with(body, j, inner_joins)),
                    Alt::Default(body) => Alt::Default(redirect_with(body, j, inner_joins)),
                })
                .collect();
            if let Some(a) = saved_b {
                inner_joins.insert(b.as_str(), a);
            }
            Core::Case(scrut.clone(), b.clone(), new_alts)
        }
        Core::Fail(_) => e.clone(),
        Core::Var(v) if inner_joins.get(v.as_str()) == Some(&0) => e.clone(),
        Core::App(..)
            if matches!(
                spine(e),
                (Core::Var(v), ref args) if inner_joins.get(v.as_str()) == Some(&args.len())
            ) =>
        {
            e.clone()
        }
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            Core::Prim(p.clone(), vec![args[0].clone(), redirect_with(&args[1], j, inner_joins)])
        }
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            Core::Prim(p.clone(), vec![redirect_with(&args[0], j, inner_joins)])
        }
        // The join point evaluates its argument at once, so a value that is not an atom is
        // evaluated here rather than passed as a thunk.
        other @ (Core::Var(_) | Core::Lit(_)) => Core::App(Box::new(Core::Var(j.to_string())), Box::new(other.clone())),
        other => {
            let x = format!("{j}%v");
            Core::Case(
                Box::new(other.clone()),
                x.clone(),
                vec![Alt::Default(Core::App(Box::new(Core::Var(j.to_string())), Box::new(Core::Var(x))))],
            )
        }
    }
}

/// Whether a let is lowered as a join point: one non-recursive binding all of whose uses in the
/// body are calls with as many arguments as it has parameters, in tail position.
fn is_join(binds: &[(String, Core)], body: &Core) -> bool {
    let mut memo = HashMap::default();
    is_join_memo(binds, body, &mut memo)
}

fn is_join_memo(binds: &[(String, Core)], body: &Core, memo: &mut HashMap<usize, bool>) -> bool {
    let [(name, rhs)] = binds else { return false };
    let key = binds.as_ptr() as usize;
    if let Some(&res) = memo.get(&key) {
        return res;
    }
    let res = !mentions(rhs, name) && tail_calls_memo(body, name, lambdas(rhs).0, memo);
    memo.insert(key, res);
    res
}

/// The leading parameters of an expression, and what is under them.
fn lambdas(e: &Core) -> (usize, &Core) {
    let mut n = 0;
    let mut cur = e;
    while let Core::Lam(_, b) = cur {
        n += 1;
        cur = b;
    }
    (n, cur)
}

const IDENTITY_PRIMS: [&str; 6] = ["unsafeCoerce", "unsafeCoerce#", "lazy", "oneShot", "inline", "noinline"];

/// Expected arity of `Integer` primitives whose arguments are strictly evaluated left-to-right.
fn strict_integer_arity(name: &str) -> Option<usize> {
    match name {
        "integerAdd" | "integerSub" | "integerMul" | "integerQuot" | "integerRem" | "integerDiv"
        | "integerMod" | "integerQuotRem" | "integerDivMod" | "integerEq" | "integerLt"
        | "integerLe" => Some(2),
        "integerNegate" | "integerAbs" | "integerSignum" | "integerToInt" | "intToInteger" => Some(1),
        _ => None,
    }
}

/// Whether every use of `j` in `e` is a call `j a1 .. an` in tail position (its arguments not
/// mentioning `j`). Tail positions are those `strict` lowers in the frame and mode of `e`: case
/// alternatives, let bodies, the code of join points, and the result of `seq` and identities.
fn tail_calls_memo(e: &Core, j: &str, n: usize, memo: &mut HashMap<usize, bool>) -> bool {
    match e {
        Core::Var(v) => v != j || n == 0,
        Core::Lit(_) | Core::Fail(_) => true,
        Core::App(..) => {
            let (f, args) = spine(e);
            match f {
                Core::Var(v) if v == j => args.len() == n && args.iter().all(|a| !mentions(a, j)),
                _ => !mentions(e, j),
            }
        }
        Core::Lam(x, b) => x == j || !mentions(b, j),
        Core::Let(binds, body) => {
            if binds.iter().any(|(x, _)| x == j) {
                return true;
            }
            if binds.iter().all(|(_, rhs)| !mentions(rhs, j)) {
                return tail_calls_memo(body, j, n, memo);
            }
            if !tail_calls_memo(body, j, n, memo) {
                return false;
            }
            if is_join_memo(binds, body, memo) {
                let (_, code) = lambdas(&binds[0].1);
                let shadowed = {
                    let mut cur = &binds[0].1;
                    let mut hit = false;
                    while let Core::Lam(x, b) = cur {
                        hit |= x == j;
                        cur = b;
                    }
                    hit
                };
                shadowed || tail_calls_memo(code, j, n, memo)
            } else {
                false
            }
        }
        Core::Case(scrut, binder, alts) => {
            !mentions(scrut, j)
                && (binder == j
                    || alts.iter().all(|a| match a {
                        Alt::Con(_, vars, b) => vars.iter().any(|v| v == j) || tail_calls_memo(b, j, n, memo),
                        Alt::Lit(_, b) | Alt::Default(b) => tail_calls_memo(b, j, n, memo),
                    }))
        }
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => !mentions(&args[0], j) && tail_calls_memo(&args[1], j, n, memo),
        Core::Prim(p, args) if IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => tail_calls_memo(&args[0], j, n, memo),
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| !mentions(a, j)),
    }
}

/// Whether a variable occurs in an expression (shadowing ignored: a conservative answer).
fn mentions(e: &Core, j: &str) -> bool {
    match e {
        Core::Var(v) => v == j,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => mentions(f, j) || mentions(a, j),
        Core::Lam(_, b) => mentions(b, j),
        Core::Let(binds, body) => binds.iter().any(|(_, r)| mentions(r, j)) || mentions(body, j),
        Core::Case(s, _, alts) => {
            mentions(s, j)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions(b, j),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions(a, j)),
    }
}

fn alts_mention(alts: &[Alt], v: &str) -> bool {
    alts.iter().any(|a| match a {
        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions(b, v),
    })
}

/// Whether `v` occurs free in `e` (respecting shadowing by `Lam`, `Let`, `Case`, and `Alt::Con`).
fn free_mentions(e: &Core, v: &str) -> bool {
    match e {
        Core::Var(x) => x == v,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => free_mentions(f, v) || free_mentions(a, v),
        Core::Lam(x, b) => x != v && free_mentions(b, v),
        Core::Let(binds, body) => {
            if binds.iter().any(|(n, _)| n == v) {
                false
            } else {
                binds.iter().any(|(_, r)| free_mentions(r, v)) || free_mentions(body, v)
            }
        }
        Core::Case(s, b, alts) => {
            free_mentions(s, v) || (b != v && alts_free_mention(alts, v))
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| free_mentions(a, v)),
    }
}

fn alts_free_mention(alts: &[Alt], v: &str) -> bool {
    alts.iter().any(|a| match a {
        Alt::Con(_, vars, b) => !vars.iter().any(|x| x == v) && free_mentions(b, v),
        Alt::Lit(_, b) | Alt::Default(b) => free_mentions(b, v),
    })
}

/// Flattens nested `Case` expressions on the same scrutinee inside a trailing `Alt::Default`,
/// e.g. `case x as cb1 of C1 -> e1; _ -> case x as cb2 of C2 -> e2; _ -> e3` becomes
/// `case x as cb1 of C1 -> e1; C2 -> e2; _ -> e3`.
fn flatten_case_alts(scrut: &Core, binder: &str, alts: &[Alt]) -> Option<Vec<Alt>> {
    let same_scrut = |inner: &Core| match inner {
        Core::Var(y) => y == binder || matches!(scrut, Core::Var(x) if y == x),
        _ => false,
    };
    let Some(Alt::Default(Core::Case(inner_scrut, b2, inner_alts))) = alts.last() else {
        return None;
    };
    if !same_scrut(inner_scrut)
        || (b2 != binder && alts_mention(inner_alts, b2))
        || inner_alts.is_empty()
    {
        return None;
    }
    // Preserve `[Default]` on `writeMutVar#` so codegen's inline MutVar fast path still matches.
    if alts.len() == 1 && matches!(scrut, Core::Prim(p, _) if p == "writeMutVar#") {
        return None;
    }
    if alts[..alts.len() - 1].iter().any(|a| matches!(a, Alt::Default(_))) {
        return None;
    }

    let mut out: Vec<Alt> = alts[..alts.len() - 1].to_vec();
    let mut cur_case: (&Core, &str, &[Alt]) = (inner_scrut, b2, inner_alts);
    let mut flattened = false;

    loop {
        let (is, ib, ialts) = cur_case;
        if !same_scrut(is) || (ib != binder && alts_mention(ialts, ib)) || ialts.is_empty() {
            out.push(Alt::Default(Core::Case(
                Box::new(is.clone()),
                ib.to_string(),
                ialts.to_vec(),
            )));
            break;
        }
        let has_early_default = ialts[..ialts.len() - 1].iter().any(|a| matches!(a, Alt::Default(_)));
        let overlaps = ialts.iter().any(|ia| match ia {
            Alt::Con(c, _, _) => out.iter().any(|oa| matches!(oa, Alt::Con(oc, _, _) if oc == c)),
            Alt::Lit(l, _) => out.iter().any(|oa| matches!(oa, Alt::Lit(ol, _) if ol == l)),
            Alt::Default(_) => false,
        });
        if has_early_default || overlaps {
            out.push(Alt::Default(Core::Case(
                Box::new(is.clone()),
                ib.to_string(),
                ialts.to_vec(),
            )));
            break;
        }
        flattened = true;
        match ialts.last() {
            Some(Alt::Default(Core::Case(ns, nb, nalts))) => {
                out.extend_from_slice(&ialts[..ialts.len() - 1]);
                cur_case = (ns, nb, nalts);
            }
            _ => {
                out.extend_from_slice(ialts);
                break;
            }
        }
    }

    flattened.then_some(out)
}

#[derive(Eq, Hash, PartialEq)]
enum EqLitKey {
    Int(i64),
    Char(char),
}

/// Extracts `(false_rhs, true_rhs)` from alternatives covering `GHC.Types.False` and `GHC.Types.True`.
fn extract_bool_con_alts(alts: &[Alt]) -> Option<(&Core, &Core)> {
    let mut false_rhs: Option<&Core> = None;
    let mut true_rhs: Option<&Core> = None;
    let mut saw_bool_con = false;
    for a in alts {
        match a {
            Alt::Con(c, vars, rhs) if c == "GHC.Types.False" && vars.is_empty() => {
                saw_bool_con = true;
                false_rhs.get_or_insert(rhs);
            }
            Alt::Con(c, vars, rhs) if c == "GHC.Types.True" && vars.is_empty() => {
                saw_bool_con = true;
                true_rhs.get_or_insert(rhs);
            }
            Alt::Default(rhs) => {
                false_rhs.get_or_insert(rhs);
                true_rhs.get_or_insert(rhs);
                break;
            }
            _ => return None,
        }
    }
    if saw_bool_con {
        Some((false_rhs?, true_rhs?))
    } else {
        None
    }
}

/// Builds `case arg of { 0# -> false_rhs; _ -> true_rhs }`, wrapping primitive/call scrutinees
/// in a raw-eligible `[Default(Case(Var(b_raw), ...))]` shell.
fn mk_tag_to_enum_case(arg: Core, b_prefix: &str, false_rhs: Core, true_rhs: Core) -> Core {
    let b_inner = format!("{b_prefix}%ti");
    let bool_alts = vec![Alt::Lit(Lit::Int(0), false_rhs), Alt::Default(true_rhs)];
    let needs_raw_wrapper =
        matches!(&arg, Core::Prim(p, _) if is_raw_result_prim(p)) || matches!(&arg, Core::App(..));
    if needs_raw_wrapper {
        let b_raw = format!("{b_prefix}%te");
        Core::Case(
            Box::new(arg),
            b_raw.clone(),
            vec![Alt::Default(Core::Case(Box::new(Core::Var(b_raw)), b_inner, bool_alts))],
        )
    } else {
        Core::Case(Box::new(arg), b_inner, bool_alts)
    }
}

/// Recognizes `GHC.Types.True` and `GHC.Types.False` represented either as nullary `Core::Con`
/// or as top-level `Core::Var`.
fn bool_const(e: &Core) -> Option<bool> {
    match e {
        Core::Con(c, args) if args.is_empty() && c == "GHC.Types.True" => Some(true),
        Core::Con(c, args) if args.is_empty() && c == "GHC.Types.False" => Some(false),
        Core::Var(v) if v == "GHC.Types.True" => Some(true),
        Core::Var(v) if v == "GHC.Types.False" => Some(false),
        _ => None,
    }
}

/// Rewrites `case tagToEnum# x of { False -> f; True -> t }` (and the two-step variant through a
/// case binder, optionally wrapped in a non-capturing join-point `Let`) into an unboxed `Int#`
/// case on `x` (`0# -> f; _ -> t`), eliminating `Bool` materialization and exposing comparisons
/// to `match_eq_step` and `compare_and_branch`.
fn rewrite_tag_to_enum_bool(e: &mut Core) {
    let Core::Case(scrut, b1, alts) = e else { return };
    let Core::Prim(p, args) = scrut.as_ref() else { return };
    if p != "tagToEnum#" || args.len() != 1 {
        return;
    }
    let matched = if let Some((f, t)) = extract_bool_con_alts(alts) {
        if !mentions(f, b1) && !mentions(t, b1) {
            Some((Vec::new(), f.clone(), t.clone()))
        } else {
            None
        }
    } else if let [Alt::Default(def_body)] = &alts[..] {
        // Peel any leading non-capturing `Let` bindings (e.g. join points created by Bool
        // Case-of-Case fusion) to reach `case b1 as b2 of { True -> t; False -> f }`.
        let mut let_layers: Vec<Vec<(String, Core)>> = Vec::new();
        let mut cur = def_body;
        let mut ok = true;
        while let Core::Let(binds, inner) = cur {
            if binds.iter().any(|(n, rhs)| n == b1 || mentions(rhs, b1)) {
                ok = false;
                break;
            }
            let_layers.push(binds.clone());
            cur = inner;
        }
        if ok {
            if let Core::Case(s2, b2, alts2) = cur {
                if matches!(s2.as_ref(), Core::Var(v) if v == b1) {
                    if let Some((f, t)) = extract_bool_con_alts(alts2) {
                        if !mentions(f, b1) && !mentions(t, b1) && !mentions(f, b2) && !mentions(t, b2) {
                            Some((let_layers, f.clone(), t.clone()))
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        }
    } else {
        None
    };
    let Some((let_layers, mut false_rhs, mut true_rhs)) = matched else { return };
    let arg = args[0].clone();
    let b_prefix = b1.clone();
    let mut outer_layers: Vec<Vec<(String, Core)>> = Vec::new();
    for binds in let_layers.into_iter().rev() {
        if !outer_layers.is_empty() {
            outer_layers.push(binds);
            continue;
        }
        let in_f = binds.iter().any(|(n, _)| mentions(&false_rhs, n));
        let in_t = binds.iter().any(|(n, _)| mentions(&true_rhs, n));
        match (in_f, in_t) {
            (false, true) => true_rhs = Core::Let(binds, Box::new(true_rhs)),
            (true, false) => false_rhs = Core::Let(binds, Box::new(false_rhs)),
            (false, false) => {}
            (true, true) => outer_layers.push(binds),
        }
    }
    let mut out = mk_tag_to_enum_case(arg, &b_prefix, false_rhs, true_rhs);
    for binds in outer_layers {
        out = Core::Let(binds, Box::new(out));
    }
    *e = out;
}

/// Checks whether `e` is a tree of `Case` expressions whose leaves are all `True`, `False`,
/// `tagToEnum#`, or `Fail`, with no inner binder capturing variables free in `f` or `t`.
fn check_bool_case_tree(e: &Core, f: &Core, t: &Core, true_uses: &mut usize, false_uses: &mut usize) -> bool {
    if let Some(val) = bool_const(e) {
        if val {
            *true_uses += 1;
        } else {
            *false_uses += 1;
        }
        return true;
    }
    match e {
        Core::Prim(p, args) if p == "tagToEnum#" && args.len() == 1 => {
            *true_uses += 1;
            *false_uses += 1;
            true
        }
        Core::Fail(_) => true,
        Core::Case(_, ib, alts) => {
            if mentions(f, ib) || mentions(t, ib) {
                return false;
            }
            alts.iter().all(|a| match a {
                Alt::Con(_, vars, body) => {
                    vars.iter().all(|v| !mentions(f, v) && !mentions(t, v))
                        && check_bool_case_tree(body, f, t, true_uses, false_uses)
                }
                Alt::Lit(_, body) | Alt::Default(body) => check_bool_case_tree(body, f, t, true_uses, false_uses),
            })
        }
        _ => false,
    }
}

/// Replaces leaves of a checked Bool case tree with `f_ref` / `t_ref`.
fn rewrite_bool_case_tree(e: Core, f_ref: &Core, t_ref: &Core, b_prefix: &str, counter: &mut usize) -> Core {
    if let Some(val) = bool_const(&e) {
        return if val { t_ref.clone() } else { f_ref.clone() };
    }
    match e {
        Core::Prim(p, mut args) if p == "tagToEnum#" && args.len() == 1 => {
            let n = *counter;
            *counter += 1;
            mk_tag_to_enum_case(args.remove(0), &format!("{b_prefix}%{n}"), f_ref.clone(), t_ref.clone())
        }
        Core::Fail(msg) => Core::Fail(msg),
        Core::Case(s, ib, alts) => Core::Case(
            s,
            ib,
            alts.into_iter()
                .map(|a| match a {
                    Alt::Con(c, vs, body) => {
                        Alt::Con(c, vs, rewrite_bool_case_tree(body, f_ref, t_ref, b_prefix, counter))
                    }
                    Alt::Lit(l, body) => Alt::Lit(l, rewrite_bool_case_tree(body, f_ref, t_ref, b_prefix, counter)),
                    Alt::Default(body) => Alt::Default(rewrite_bool_case_tree(body, f_ref, t_ref, b_prefix, counter)),
                })
                .collect(),
        ),
        other => other,
    }
}

/// Floats 1-alt `Case`-of-`Case` (`case (case s1 as r of _ -> e1) as b of alts` ->
/// `case s1 as r of _ -> case e1 as b of alts`) and fuses Bool `Case`-of-`Case` trees (e.g.
/// `&&` / `||` in guards) directly into branches with zero-allocation join points.
fn simplify_case_of_case(e: &mut Core) {
    // 1. Float 1-alt Default Case out of a Case scrutinee.
    let float_one_alt = match e {
        Core::Case(scrut, b, alts) => match scrut.as_ref() {
            Core::Case(s1, r, inner_alts)
                if matches!(&inner_alts[..], [Alt::Default(_)])
                    && r != b
                    && !alts_mention(alts, r)
                    && !matches!(s1.as_ref(), Core::Prim(p, _) if p == "writeMutVar#") =>
            {
                true
            }
            _ => false,
        },
        _ => false,
    };
    if float_one_alt {
        let Core::Case(scrut, b, alts) = std::mem::replace(e, Core::Fail(String::new())) else { unreachable!() };
        let Core::Case(s1, r, mut inner_alts) = *scrut else { unreachable!() };
        let Alt::Default(e1) = inner_alts.remove(0) else { unreachable!() };
        let mut inner = Core::Case(Box::new(e1), b, alts);
        if let Core::Case(is, ib, ialts) = &mut inner {
            if may_flatten_case(is, ialts) {
                if let Some(flat) = flatten_case_alts(is, ib, ialts) {
                    *ialts = flat;
                }
            }
        }
        simplify_case_of_case(&mut inner);
        rewrite_tag_to_enum_bool(&mut inner);
        *e = Core::Case(s1, r, vec![Alt::Default(inner)]);
        return;
    }

    // 2. Fuse Bool Case-of-Case when the inner Case tree only returns True/False/tagToEnum#.
    let fuse_bool = match e {
        Core::Case(scrut, b, alts) if matches!(scrut.as_ref(), Core::Case(..)) => {
            extract_bool_con_alts(alts).and_then(|(f, t)| {
                if mentions(f, b)
                    || mentions(t, b)
                    || matches!(f, Core::Lam(..))
                    || matches!(t, Core::Lam(..))
                {
                    return None;
                }
                let (mut t_uses, mut f_uses) = (0usize, 0usize);
                check_bool_case_tree(scrut, f, t, &mut t_uses, &mut f_uses)
                    .then(|| (f.clone(), t.clone(), f_uses, t_uses))
            })
        }
        _ => None,
    };
    if let Some((f, t, f_uses, t_uses)) = fuse_bool {
        let Core::Case(scrut, b, _) = std::mem::replace(e, Core::Fail(String::new())) else { unreachable!() };
        let is_tiny = |x: &Core| match x {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => true,
            Core::Con(_, args) => args.is_empty(),
            _ => false,
        };
        let jt_name = format!("{b}%jt");
        let jf_name = format!("{b}%jf");
        let bind_t = t_uses >= 2
            && !is_tiny(&t)
            && !mentions(&t, &jt_name)
            && !mentions(&f, &jt_name)
            && !mentions(&scrut, &jt_name);
        let bind_f = f_uses >= 2
            && !is_tiny(&f)
            && !mentions(&f, &jf_name)
            && !mentions(&t, &jf_name)
            && !mentions(&scrut, &jf_name);
        let t_ref = if bind_t { Core::Var(jt_name.clone()) } else { t.clone() };
        let f_ref = if bind_f { Core::Var(jf_name.clone()) } else { f.clone() };
        let mut counter = 0usize;
        let mut out = rewrite_bool_case_tree(*scrut, &f_ref, &t_ref, &b, &mut counter);
        if bind_f {
            out = Core::Let(vec![(jf_name, f)], Box::new(out));
        }
        if bind_t {
            out = Core::Let(vec![(jt_name, t)], Box::new(out));
        }
        *e = out;
    }
}

/// Whether `e` is a small pure expression safe to float into case alternatives without code bloat.
fn small_pure_rhs(e: &Core, budget: &mut usize) -> bool {
    if *budget == 0 {
        return false;
    }
    *budget -= 1;
    match e {
        Core::Var(_) | Core::Lit(_) => true,
        Core::App(f, a) => small_pure_rhs(f, budget) && small_pure_rhs(a, budget),
        Core::Con(_, args) => args.iter().all(|a| small_pure_rhs(a, budget)),
        Core::Prim(p, args) if is_raw_result_prim(p) => {
            args.iter().all(|a| small_pure_rhs(a, budget))
        }
        Core::Case(s, _, alts) if alts.len() <= 3 => {
            small_pure_rhs(s, budget)
                && alts.iter().all(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => small_pure_rhs(b, budget),
                })
        }
        _ => false,
    }
}

/// Whether floating `r = rhs` into `e` eliminates a thunk allocation on at least one branch
/// (either `e` does not use `r`, returns `r` directly in tail position, or is a `Case` whose
/// alternatives do).
fn alt_benefits_from_float(e: &Core, r: &str, rhs: &Core) -> bool {
    if !mentions(e, r) || matches!(e, Core::Var(v) if v == r) {
        return true;
    }
    if let Core::Case(s, b, alts) = e {
        if !mentions(s, r) && b != r && !mentions(rhs, b) {
            return alts.iter().any(|a| match a {
                Alt::Con(_, vars, body) => {
                    let sh = vars.iter().any(|v| v == r);
                    sh || (!vars.iter().any(|v| mentions(rhs, v)) && alt_benefits_from_float(body, r, rhs))
                }
                Alt::Lit(_, body) | Alt::Default(body) => alt_benefits_from_float(body, r, rhs),
            });
        }
    }
    false
}

/// Floats a small non-recursive `let r = rhs in case scrut of alts` into `alts` when at least one
/// alternative returns `r` directly (turning it into a tail call with zero thunk allocation) or
/// does not use `r`, preserving laziness and sharing in all other alternatives.
fn float_let_into_case(e: &mut Core) {
    let Core::Let(binds, body) = e else { return };
    let [(r, rhs)] = &binds[..] else { return };
    let Core::Case(scrut, binder, alts) = body.as_ref() else { return };
    if alts.is_empty()
        || mentions(rhs, r)
        || mentions(scrut, r)
        || binder == r
        || mentions(rhs, binder)
        || is_join(binds, body)
    {
        return;
    }
    let mut budget = 20usize;
    if !small_pure_rhs(rhs, &mut budget) {
        return;
    }
    let mut used_alts = 0usize;
    let mut has_benefit = false;
    for a in alts {
        let (shadowed, alt_body, capture) = match a {
            Alt::Con(_, vars, b) => {
                let sh = vars.iter().any(|v| v == r);
                let cap = !sh && mentions(b, r) && vars.iter().any(|v| mentions(rhs, v));
                (sh, b, cap)
            }
            Alt::Lit(_, b) | Alt::Default(b) => (false, b, false),
        };
        if capture {
            return;
        }
        if shadowed || !mentions(alt_body, r) {
            has_benefit = true;
        } else {
            used_alts += 1;
            if alt_benefits_from_float(alt_body, r, rhs) {
                has_benefit = true;
            }
        }
    }
    if !has_benefit || used_alts > 3 {
        return;
    }
    let r_owned = r.clone();
    let rhs_owned = rhs.clone();
    let scrut_owned = scrut.clone();
    let binder_owned = binder.clone();
    let new_alts: Vec<Alt> = alts
        .iter()
        .map(|a| {
            let transform = |b: &Core, shadowed: bool| -> Core {
                if shadowed || !mentions(b, &r_owned) {
                    b.clone()
                } else if matches!(b, Core::Var(v) if v == &r_owned) {
                    rhs_owned.clone()
                } else {
                    let mut wrapped = Core::Let(vec![(r_owned.clone(), rhs_owned.clone())], Box::new(b.clone()));
                    float_let_into_case(&mut wrapped);
                    wrapped
                }
            };
            match a {
                Alt::Con(c, vars, b) => {
                    let sh = vars.iter().any(|v| v == &r_owned);
                    Alt::Con(c.clone(), vars.clone(), transform(b, sh))
                }
                Alt::Lit(l, b) => Alt::Lit(l.clone(), transform(b, false)),
                Alt::Default(b) => Alt::Default(transform(b, false)),
            }
        })
        .collect();
    *e = Core::Case(scrut_owned, binder_owned, new_alts);
}

/// Extracts a single equality-comparison branch `case eqPrim x lit as b of 1# -> hit; _ -> miss`
/// (or the `0#` swapped polarity, or with an intermediate raw binder `case eqPrim x lit as b of _ -> case b of ...`).
fn match_eq_step(e: &Core) -> Option<(&str, Lit, bool, &Core, &Core, &str)> {
    let Core::Case(scrut, b1, alts) = e else { return None };
    let Core::Prim(p, args) = scrut.as_ref() else { return None };
    if args.len() != 2 {
        return None;
    }
    let (var, lit, is_char) = match (p.as_str(), &args[0], &args[1]) {
        ("eqChar#", Core::Var(x), Core::Lit(l @ Lit::Char(_)))
        | ("eqChar#", Core::Lit(l @ Lit::Char(_)), Core::Var(x)) => (x.as_str(), l.clone(), true),
        (
            "==#" | "eqWord#" | "eqWord8#" | "eqWord16#" | "eqWord32#" | "eqWord64#"
            | "eqInt8#" | "eqInt16#" | "eqInt32#" | "eqInt64#",
            Core::Var(x),
            Core::Lit(l @ Lit::Int(_)),
        )
        | (
            "==#" | "eqWord#" | "eqWord8#" | "eqWord16#" | "eqWord32#" | "eqWord64#"
            | "eqInt8#" | "eqInt16#" | "eqInt32#" | "eqInt64#",
            Core::Lit(l @ Lit::Int(_)),
            Core::Var(x),
        ) => (x.as_str(), l.clone(), false),
        _ => return None,
    };
    fn extract_bool_alts(alts: &[Alt]) -> Option<(&Core, &Core)> {
        match alts {
            [Alt::Lit(Lit::Int(1), hit), Alt::Default(miss)] => Some((hit, miss)),
            [Alt::Lit(Lit::Int(0), miss), Alt::Default(hit)] => Some((hit, miss)),
            _ => None,
        }
    }
    if let Some((hit, miss)) = extract_bool_alts(alts) {
        if !mentions(hit, b1) && !mentions(miss, b1) {
            return Some((var, lit, is_char, hit, miss, b1.as_str()));
        }
        return None;
    }
    if let [Alt::Default(Core::Case(s2, b2, alts2))] = &alts[..] {
        if matches!(s2.as_ref(), Core::Var(v) if v == b1) {
            if let Some((hit, miss)) = extract_bool_alts(alts2) {
                if !mentions(hit, b1)
                    && !mentions(miss, b1)
                    && !mentions(hit, b2)
                    && !mentions(miss, b2)
                {
                    return Some((var, lit, is_char, hit, miss, b1.as_str()));
                }
            }
        }
    }
    None
}

/// Whether flattening nested cases on `binder` is safe without destroying a 1-alt raw-eligible
/// case shell (`case rawPrim ... as r of _ -> case r of ...`).
fn may_flatten_case(scrut: &Core, alts: &[Alt]) -> bool {
    let raw_shell = matches!(alts, [Alt::Default(_)])
        && (matches!(scrut, Core::Prim(p, _) if is_raw_result_prim(p))
            || matches!(scrut, Core::App(..)));
    !raw_shell
}

/// Simplifies `tagToEnum#` Bool cases, collapses chained equality-comparison cases (`eqChar#`,
/// `==#`, `eqWord#`) and nested same-scrutinee `Case` chains into flat multi-way `Case`
/// expressions, and floats single-use tail `Let` bindings into `Case` alternatives before worker
/// analysis.
pub fn collapse_case_chains(binds: &mut [TopBind]) {
    fn rewrite_bools(e: &mut Core) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                rewrite_bools(f);
                rewrite_bools(a);
            }
            Core::Lam(_, b) => rewrite_bools(b),
            Core::Let(binds, body) => {
                for (_, r) in binds {
                    rewrite_bools(r);
                }
                rewrite_bools(body);
            }
            Core::Case(scrut, binder, alts) => {
                if may_flatten_case(scrut, alts) {
                    if let Some(flat) = flatten_case_alts(scrut, binder, alts) {
                        *alts = flat;
                    }
                }
                rewrite_bools(scrut);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => rewrite_bools(b),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    rewrite_bools(a);
                }
            }
        }
        if let Core::Case(scrut, binder, alts) = e {
            if may_flatten_case(scrut, alts) {
                if let Some(flat) = flatten_case_alts(scrut, binder, alts) {
                    *alts = flat;
                }
            }
            let already_whnf = matches!(scrut.as_ref(), Core::Con(..))
                || matches!(scrut.as_ref(), Core::Prim(p, args) if p == "tagToEnum#" && args.len() == 1);
            if already_whnf && matches!(&alts[..], [Alt::Default(Core::Var(v))] if v == binder) {
                let s = std::mem::replace(scrut.as_mut(), Core::Fail(String::new()));
                *e = s;
            }
        }
        simplify_case_of_case(e);
        rewrite_tag_to_enum_bool(e);
    }

    fn walk(e: &mut Core) {
        // Iteratively peel chains of >= 2 equality comparisons on the same variable (top-down so
        // earlier branches take precedence over shadowed duplicates).
        if let Some((var, first_lit, is_char, _, _, b1)) = match_eq_step(e) {
            let var_owned = var.to_string();
            let b_fresh = format!("{b1}%eq");
            let mut steps: Vec<(Lit, Core)> = Vec::new();
            let mut seen = crate::fx::FxHashSet::default();
            let mut cur_ref: &Core = e;
            let mut count = 0usize;
            while let Some((v, lit, ic, hit, miss, _)) = match_eq_step(cur_ref) {
                if v != var_owned || ic != is_char {
                    break;
                }
                count += 1;
                let key = match &lit {
                    Lit::Int(i) => EqLitKey::Int(*i),
                    Lit::Char(c) => EqLitKey::Char(*c),
                    _ => unreachable!(),
                };
                if seen.insert(key) {
                    steps.push((lit, hit.clone()));
                }
                cur_ref = miss;
            }
            let _ = first_lit;
            if count >= 2 {
                let mut alts: Vec<Alt> = steps.into_iter().map(|(l, h)| Alt::Lit(l, h)).collect();
                alts.push(Alt::Default(cur_ref.clone()));
                *e = Core::Case(Box::new(Core::Var(var_owned)), b_fresh, alts);
            }
        }
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                walk(f);
                walk(a);
            }
            Core::Lam(_, b) => walk(b),
            Core::Let(binds, body) => {
                for (_, r) in binds {
                    walk(r);
                }
                walk(body);
            }
            Core::Case(scrut, binder, alts) => {
                if matches!(scrut.as_ref(), Core::Var(_)) {
                    if let Some(flat) = flatten_case_alts(scrut, binder, alts) {
                        *alts = flat;
                    }
                }
                walk(scrut);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => walk(b),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    walk(a);
                }
            }
        }
        float_let_into_case(e);
    }
    crate::pool::par_for_each_chunk_mut(binds, 64, 128, |_, chunk| {
        for b in chunk {
            rewrite_bools(&mut b.body);
            walk(&mut b.body);
        }
    });
}

/// The head and arguments of an application spine.
fn spine(e: &Core) -> (&Core, Vec<&Core>) {
    let mut args = Vec::new();
    let mut cur = e;
    while let Core::App(f, a) = cur {
        args.push(a.as_ref());
        cur = f;
    }
    args.reverse();
    (cur, args)
}

fn slit(l: &Lit) -> SLit {
    match l {
        Lit::Integer(s) => SLit::Integer(s.clone()),
        Lit::Int(i) => SLit::Int(*i),
        Lit::Double(d) => SLit::Double(*d),
        Lit::Frac(s) => SLit::Frac(s.clone()),
        Lit::Char(c) => SLit::Char(*c),
        Lit::Str(s) => SLit::Str(s.clone()),
        Lit::Addr(s) => SLit::Addr(s.clone()),
    }
}

// ----- Single-entry (THUNK_ONCE) analysis ---------------------------------------------------

/// Upper bound on how many times a thunk stored in a slot or free variable may be entered
/// (or escape to an unknown consumer that could duplicate or share it).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ThunkUse {
    Zero = 0,
    Once = 1,
    Many = 2,
}

impl ThunkUse {
    #[inline]
    fn add(self, other: Self) -> Self {
        match (self, other) {
            (Self::Zero, x) | (x, Self::Zero) => x,
            _ => Self::Many,
        }
    }

    #[inline]
    fn max(self, other: Self) -> Self {
        if (self as u8) >= (other as u8) { self } else { other }
    }
}

const USE_FREE_TAG: u32 = 1 << 31;

/// Compact usage map for a closure's slots and free variables.
///
/// - For `nslots <= 64 && nfrees <= 64` (the vast majority of closures), uses four `u64` words on
///   the stack (`Zero = (0,0)`, `Once = (1,0)`, `Many = (1,1)` with invariant `many & !once == 0`),
///   requiring zero heap allocations and 2-instruction `add`/`max`/`promote`.
/// - For larger frames, stores only non-`Zero` entries sparsely in a `HashMap`, keeping traversal
///   cost `O(E)` instead of `O(E * nslots)`.
#[derive(Clone)]
enum UseVecs {
    Small {
        s_once: u64,
        s_many: u64,
        f_once: u64,
        f_many: u64,
    },
    Large(HashMap<u32, ThunkUse>),
}

impl UseVecs {
    #[inline]
    fn new(nslots: u32, nfrees: usize) -> Self {
        if nslots <= 64 && nfrees <= 64 {
            Self::Small { s_once: 0, s_many: 0, f_once: 0, f_many: 0 }
        } else {
            Self::Large(HashMap::default())
        }
    }

    #[inline]
    fn get_slot(&self, s: u32) -> ThunkUse {
        match self {
            Self::Small { s_once, s_many, .. } => {
                if s >= 64 {
                    return ThunkUse::Zero;
                }
                let bit = 1u64 << s;
                if (*s_many & bit) != 0 {
                    ThunkUse::Many
                } else if (*s_once & bit) != 0 {
                    ThunkUse::Once
                } else {
                    ThunkUse::Zero
                }
            }
            Self::Large(m) => m.get(&s).copied().unwrap_or(ThunkUse::Zero),
        }
    }

    #[inline]
    fn get_free(&self, f: usize) -> ThunkUse {
        match self {
            Self::Small { f_once, f_many, .. } => {
                if f >= 64 {
                    return ThunkUse::Zero;
                }
                let bit = 1u64 << f;
                if (*f_many & bit) != 0 {
                    ThunkUse::Many
                } else if (*f_once & bit) != 0 {
                    ThunkUse::Once
                } else {
                    ThunkUse::Zero
                }
            }
            Self::Large(m) => m.get(&(USE_FREE_TAG | (f as u32))).copied().unwrap_or(ThunkUse::Zero),
        }
    }

    #[inline]
    fn clear_slot(&mut self, s: u32) {
        match self {
            Self::Small { s_once, s_many, .. } => {
                if s < 64 {
                    let inv = !(1u64 << s);
                    *s_once &= inv;
                    *s_many &= inv;
                }
            }
            Self::Large(m) => {
                m.remove(&s);
            }
        }
    }

    #[inline]
    fn add_atom(&mut self, a: &Atom, u: ThunkUse) {
        if u == ThunkUse::Zero {
            return;
        }
        match (self, a) {
            (Self::Small { s_once, s_many, .. }, Atom::Slot(s)) => {
                if *s < 64 {
                    let bit = 1u64 << *s;
                    if u == ThunkUse::Many || (*s_once & bit) != 0 {
                        *s_many |= bit;
                    }
                    *s_once |= bit;
                }
            }
            (Self::Small { f_once, f_many, .. }, Atom::Free(f)) => {
                if *f < 64 {
                    let bit = 1u64 << *f;
                    if u == ThunkUse::Many || (*f_once & bit) != 0 {
                        *f_many |= bit;
                    }
                    *f_once |= bit;
                }
            }
            (Self::Large(m), Atom::Slot(s)) => {
                m.entry(*s).and_modify(|e| *e = e.add(u)).or_insert(u);
            }
            (Self::Large(m), Atom::Free(f)) => {
                m.entry(USE_FREE_TAG | *f).and_modify(|e| *e = e.add(u)).or_insert(u);
            }
            (_, Atom::Global(_) | Atom::Lit(_)) => {}
        }
    }

    #[inline]
    fn add_from(&mut self, other: &Self) {
        match (self, other) {
            (
                Self::Small { s_once: so1, s_many: sm1, f_once: fo1, f_many: fm1 },
                Self::Small { s_once: so2, s_many: sm2, f_once: fo2, f_many: fm2 },
            ) => {
                *sm1 |= *sm2 | (*so1 & *so2);
                *so1 |= *so2;
                *fm1 |= *fm2 | (*fo1 & *fo2);
                *fo1 |= *fo2;
            }
            (Self::Large(a), Self::Large(b)) => {
                for (&k, &v) in b {
                    a.entry(k).and_modify(|e| *e = e.add(v)).or_insert(v);
                }
            }
            _ => unreachable!("UseVecs variants always match within a closure"),
        }
    }

    #[inline]
    fn max_from(&mut self, other: &Self) {
        match (self, other) {
            (
                Self::Small { s_once: so1, s_many: sm1, f_once: fo1, f_many: fm1 },
                Self::Small { s_once: so2, s_many: sm2, f_once: fo2, f_many: fm2 },
            ) => {
                *so1 |= *so2;
                *sm1 |= *sm2;
                *fo1 |= *fo2;
                *fm1 |= *fm2;
            }
            (Self::Large(a), Self::Large(b)) => {
                for (&k, &v) in b {
                    a.entry(k).and_modify(|e| *e = e.max(v)).or_insert(v);
                }
            }
            _ => unreachable!("UseVecs variants always match within a closure"),
        }
    }

    #[inline]
    fn promote_nonzero_to_many(&mut self) {
        match self {
            Self::Small { s_once, s_many, f_once, f_many } => {
                *s_many = *s_once;
                *f_many = *f_once;
            }
            Self::Large(m) => {
                for v in m.values_mut() {
                    *v = ThunkUse::Many;
                }
            }
        }
    }
}

enum JoinUse {
    Recursive,
    NonRecursive {
        param_uses: Vec<ThunkUse>,
        env_uses: UseVecs,
    },
}

/// Primitives that strictly force their operands at most once and return a fresh primitive/numeric
/// result without ever storing or returning an unevaluated operand thunk.
fn is_once_prim(p: &str) -> bool {
    if is_ptr_eq_prim(p) {
        return false;
    }
    if is_raw_result_prim(p) || is_extra_raw_int_prim(p) || is_libm_prim(p) {
        return true;
    }
    matches!(
        p,
        "integerAdd"
            | "integerSub"
            | "integerMul"
            | "integerNegate"
            | "integerAbs"
            | "integerSignum"
            | "integerEq"
            | "integerNe"
            | "integerLe"
            | "integerLt"
            | "integerGe"
            | "integerGt"
            | "integerCompare"
            | "integerQuot"
            | "integerRem"
            | "integerDiv"
            | "integerMod"
            | "integerQuotRem"
            | "integerDivMod"
            | "integerAnd"
            | "integerOr"
            | "integerXor"
            | "integerShiftL"
            | "integerShiftR"
            | "integerTestBit"
            | "integerBit"
            | "integerGcd"
            | "integerEncodeDouble"
            | "integerToWord"
            | "integerToInt64"
            | "integerToWord64"
            | "integerToDouble"
            | "intToInteger"
            | "integerFromInt"
            | "integerFromWord"
            | "integerFromInt64"
            | "integerFromWord64"
            | "quotRemInt#"
            | "quotRemWord#"
            | "quotRemWord2#"
            | "plusWord2#"
            | "timesWord2#"
            | "subWordC#"
            | "addIntC#"
            | "subIntC#"
            | "decodeDouble_2Int#"
            | "decodeDouble_Int64#"
            | "decodeFloat_Int#"
    )
}

/// Whether `e` contains `SExpr::Jump(target_id, _)` within the current closure body (without
/// descending into nested closures, which cannot jump to outer join points).
fn expr_jumps_to(e: &SExpr, target_id: u32) -> bool {
    match e {
        SExpr::Jump(id, _) => *id == target_id,
        SExpr::Let(_, body) => expr_jumps_to(body, target_id),
        SExpr::Case(scrut, _, alts) => {
            expr_jumps_to(scrut, target_id)
                || alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                        expr_jumps_to(b, target_id)
                    }
                })
        }
        SExpr::Join(id, _, code, body) => {
            (*id != target_id) && (expr_jumps_to(code, target_id) || expr_jumps_to(body, target_id))
        }
        SExpr::Atom(_)
        | SExpr::App(..)
        | SExpr::CallWorker(..)
        | SExpr::Con(..)
        | SExpr::SumRet(..)
        | SExpr::Prim(..)
        | SExpr::Closure(_)
        | SExpr::Fail(_) => false,
    }
}

struct SingleEntryCtx<'a> {
    global_arities: &'a [u32],
    once_fn: &'a [u64],
    once_worker: &'a [u64],
    mark_thunks: bool,
    callees: Option<&'a mut Vec<u32>>,
}

fn analyze_closure_uses(c: &mut SClosure, ctx: &mut SingleEntryCtx<'_>) -> UseVecs {
    let nslots = c.nslots;
    let nfrees = c.captures.len();
    let mut joins: HashMap<u32, JoinUse> = HashMap::default();
    analyze_expr_uses(&mut c.body, nslots, nfrees, &mut joins, ctx)
}

fn analyze_expr_uses(
    e: &mut SExpr,
    nslots: u32,
    nfrees: usize,
    joins: &mut HashMap<u32, JoinUse>,
    ctx: &mut SingleEntryCtx<'_>,
) -> UseVecs {
    match e {
        SExpr::Atom(a) => {
            // `SExpr::Atom(a)` forces `a` to WHNF once and returns the WHNF result (never the thunk itself).
            let mut u = UseVecs::new(nslots, nfrees);
            u.add_atom(a, ThunkUse::Once);
            u
        }
        SExpr::App(f, args) => {
            let mut u = UseVecs::new(nslots, nfrees);
            if let Atom::Global(gi) = *f {
                let arity = ctx.global_arities.get(gi as usize).copied().unwrap_or(0) as usize;
                if arity > 0 && args.len() >= arity {
                    let mask = ctx.once_fn[gi as usize];
                    let mut has_var_arg = false;
                    for (i, a) in args.iter().enumerate() {
                        let au = if i < arity && i < 64 && ((mask >> i) & 1) != 0 {
                            if matches!(a, Atom::Slot(_) | Atom::Free(_)) {
                                has_var_arg = true;
                            }
                            ThunkUse::Once
                        } else {
                            ThunkUse::Many
                        };
                        u.add_atom(a, au);
                    }
                    if has_var_arg {
                        if let Some(callees) = ctx.callees.as_deref_mut() {
                            callees.push(gi);
                        }
                    }
                } else {
                    // Under-application (PAP) or unknown/CAF function: args may be shared/re-entered.
                    for a in args.iter() {
                        u.add_atom(a, ThunkUse::Many);
                    }
                }
            } else {
                // Calling an unknown function `f`: `f` itself is forced once, args are conservatively Many.
                u.add_atom(f, ThunkUse::Once);
                for a in args.iter() {
                    u.add_atom(a, ThunkUse::Many);
                }
            }
            u
        }
        SExpr::CallWorker(gi, args) => {
            let mut u = UseVecs::new(nslots, nfrees);
            let mask = ctx.once_worker[*gi as usize];
            let mut has_var_arg = false;
            for (i, a) in args.iter().enumerate() {
                let au = if i < 64 && ((mask >> i) & 1) != 0 {
                    if matches!(a, Atom::Slot(_) | Atom::Free(_)) {
                        has_var_arg = true;
                    }
                    ThunkUse::Once
                } else {
                    ThunkUse::Many
                };
                u.add_atom(a, au);
            }
            if has_var_arg {
                if let Some(callees) = ctx.callees.as_deref_mut() {
                    callees.push(*gi);
                }
            }
            u
        }
        SExpr::Con(_, args) | SExpr::SumRet(_, args) => {
            // Constructors (and unboxed sum returns) escape to callers who may extract fields multiple times.
            let mut u = UseVecs::new(nslots, nfrees);
            for a in args.iter() {
                u.add_atom(a, ThunkUse::Many);
            }
            u
        }
        SExpr::Prim(p, args) => {
            let mut u = UseVecs::new(nslots, nfrees);
            let au = if is_once_prim(p) { ThunkUse::Once } else { ThunkUse::Many };
            for a in args.iter() {
                u.add_atom(a, au);
            }
            u
        }
        SExpr::Closure(c) => {
            // Directly returned closure escapes; never single-entry and captures may be entered many times.
            let _ = analyze_closure_uses(c, ctx);
            let mut u = UseVecs::new(nslots, nfrees);
            for cap in &c.captures {
                u.add_atom(cap, ThunkUse::Many);
            }
            u
        }
        SExpr::Fail(_) => UseVecs::new(nslots, nfrees),
        SExpr::Case(scrut, bslot, alts) => {
            let mut u_scrut = analyze_expr_uses(scrut, nslots, nfrees, joins, ctx);
            let mut u_alts = UseVecs::new(nslots, nfrees);
            for alt in alts.iter_mut() {
                let mut u_alt = match alt {
                    SAlt::Con(_, slots, b) | SAlt::SumTag(_, slots, b) => {
                        let mut ua = analyze_expr_uses(b, nslots, nfrees, joins, ctx);
                        for &sl in slots.iter() {
                            ua.clear_slot(sl);
                        }
                        ua
                    }
                    SAlt::Lit(_, b) | SAlt::Default(b) => {
                        analyze_expr_uses(b, nslots, nfrees, joins, ctx)
                    }
                };
                u_alt.clear_slot(*bslot);
                u_alts.max_from(&u_alt);
            }
            u_scrut.add_from(&u_alts);
            u_scrut
        }
        SExpr::Join(id, params, code, body) => {
            let is_rec = expr_jumps_to(code, *id);
            if is_rec {
                let prev = joins.insert(*id, JoinUse::Recursive);
                let mut u_code = analyze_expr_uses(code, nslots, nfrees, joins, ctx);
                for &p in params.iter() {
                    u_code.clear_slot(p);
                }
                // Any outer slot/free var used inside a recursive join loop may be entered on every iteration.
                u_code.promote_nonzero_to_many();
                let mut u_body = analyze_expr_uses(body, nslots, nfrees, joins, ctx);
                u_body.add_from(&u_code);
                match prev {
                    Some(old) => { joins.insert(*id, old); }
                    None => { joins.remove(id); }
                }
                u_body
            } else {
                let mut u_code = analyze_expr_uses(code, nslots, nfrees, joins, ctx);
                let param_uses: Vec<ThunkUse> = params.iter().map(|&p| u_code.get_slot(p)).collect();
                for &p in params.iter() {
                    u_code.clear_slot(p);
                }
                let prev = joins.insert(
                    *id,
                    JoinUse::NonRecursive { param_uses, env_uses: u_code },
                );
                let u_body = analyze_expr_uses(body, nslots, nfrees, joins, ctx);
                match prev {
                    Some(old) => { joins.insert(*id, old); }
                    None => { joins.remove(id); }
                }
                u_body
            }
        }
        SExpr::Jump(id, args) => {
            if let Some(JoinUse::NonRecursive { param_uses, env_uses }) = joins.get(id) {
                let mut u = env_uses.clone();
                for (k, a) in args.iter().enumerate() {
                    let pu = param_uses.get(k).copied().unwrap_or(ThunkUse::Many);
                    u.add_atom(a, pu);
                }
                u
            } else {
                let mut u = UseVecs::new(nslots, nfrees);
                for a in args.iter() {
                    u.add_atom(a, ThunkUse::Many);
                }
                u
            }
        }
        SExpr::Let(binds, body) => {
            let mut u = analyze_expr_uses(body, nslots, nfrees, joins, ctx);
            let process_bind = |s: u32, bind: &mut SBind, cyclic: bool, u: &mut UseVecs, ctx: &mut SingleEntryCtx<'_>| {
                match bind {
                    SBind::Closure(c) => {
                        let inner = analyze_closure_uses(c, ctx);
                        let self_ref = inner.get_slot(0) != ThunkUse::Zero;
                        let is_once = c.arity == 0
                            && !cyclic
                            && !self_ref
                            && u.get_slot(s) != ThunkUse::Many;
                        if ctx.mark_thunks && is_once {
                            c.single_entry = true;
                        }
                        for (idx, cap) in c.captures.iter().enumerate() {
                            let cu = if is_once {
                                inner.get_free(idx)
                            } else {
                                ThunkUse::Many
                            };
                            u.add_atom(cap, cu);
                        }
                    }
                    SBind::Con(_, args) => {
                        for a in args.iter() {
                            u.add_atom(a, ThunkUse::Many);
                        }
                    }
                    SBind::BoxRaw(_) => {}
                }
            };

            if binds.len() == 1 {
                let (s, ref mut bind) = binds[0];
                let cyclic = bind.atoms().iter().any(|a| *a == Atom::Slot(s));
                process_bind(s, bind, cyclic, &mut u, ctx);
                u.clear_slot(s);
            } else {
                let k = binds.len();
                // Map group slot -> index in O(k) for large let-groups so dependency discovery is linear.
                let slot_map: Option<HashMap<u32, usize>> = if k > 8 {
                    let mut m = HashMap::with_capacity_and_hasher(k, Default::default());
                    for (idx, &(bs, _)) in binds.iter().enumerate() {
                        m.insert(bs, idx);
                    }
                    Some(m)
                } else {
                    None
                };
                let lookup_group = |t: u32| -> Option<usize> {
                    if let Some(m) = &slot_map {
                        m.get(&t).copied()
                    } else {
                        binds.iter().position(|(bs, _)| *bs == t)
                    }
                };
                // Check whether any binding in the group references another binding in the group.
                let has_internal_ref = binds.iter().any(|(_, b)| {
                    b.atoms().iter().any(|a| matches!(a, Atom::Slot(t) if lookup_group(*t).is_some()))
                });
                if !has_internal_ref {
                    for (s, bind) in binds.iter_mut() {
                        process_bind(*s, bind, false, &mut u, ctx);
                    }
                } else {
                    // Kahn topological order from consumers to producers: process a binding once
                    // every remaining binding in the group that references it has been processed.
                    // Any remaining nodes are part of (or captured by) a recursive cycle and must
                    // never be marked single-entry.
                    let mut in_deg = vec![0usize; k];
                    let mut deps: Vec<Vec<usize>> = vec![Vec::new(); k];
                    for i in 0..k {
                        for a in binds[i].1.atoms() {
                            if let Atom::Slot(t) = *a {
                                if let Some(j) = lookup_group(t) {
                                    if !deps[i].contains(&j) {
                                        deps[i].push(j);
                                        in_deg[j] += 1;
                                    }
                                }
                            }
                        }
                    }
                    let mut queue: Vec<usize> = (0..k).filter(|&i| in_deg[i] == 0).collect();
                    let mut processed = vec![false; k];
                    let mut head = 0usize;
                    while head < queue.len() {
                        let i = queue[head];
                        head += 1;
                        processed[i] = true;
                        let s = binds[i].0;
                        process_bind(s, &mut binds[i].1, false, &mut u, ctx);
                        for &j in &deps[i] {
                            in_deg[j] -= 1;
                            if in_deg[j] == 0 {
                                queue.push(j);
                            }
                        }
                    }
                    for i in 0..k {
                        if !processed[i] {
                            let s = binds[i].0;
                            process_bind(s, &mut binds[i].1, true, &mut u, ctx);
                        }
                    }
                }
                for (s, _) in binds.iter() {
                    u.clear_slot(*s);
                }
            }
            u
        }
    }
}

/// Maps each worker parameter index `i` (`0..raw_flags.len()`) to its boxed stack slot in `w`
/// (`None` if raw).
fn worker_param_slots(w: &SClosure, raw_flags: &[bool]) -> Vec<Option<u32>> {
    let mut out = Vec::with_capacity(raw_flags.len());
    let mut raw_idx = 0usize;
    let mut next_slot = 1u32;
    for &is_raw in raw_flags {
        if is_raw {
            let (arg_slot, _) = w.raw_args[raw_idx];
            raw_idx += 1;
            if arg_slot != 0 {
                debug_assert_eq!(arg_slot, next_slot);
                next_slot += 1;
            }
            out.push(None);
        } else {
            out.push(Some(next_slot));
            next_slot += 1;
        }
    }
    out
}

fn closure_once_param_mask(c: &mut SClosure, ctx: &mut SingleEntryCtx<'_>) -> u64 {
    if c.arity == 0 {
        return 0;
    }
    let uses = analyze_closure_uses(c, ctx);
    let mut mask = 0u64;
    let n = (c.arity as usize).min(64);
    for i in 0..n {
        if uses.get_slot((i + 1) as u32) != ThunkUse::Many {
            mask |= 1u64 << i;
        }
    }
    mask
}

fn worker_once_param_mask(w: &mut SClosure, raw_flags: &[bool], ctx: &mut SingleEntryCtx<'_>) -> u64 {
    let slots = worker_param_slots(w, raw_flags);
    if !slots.iter().take(64).any(|s| s.is_some()) {
        return 0;
    }
    let uses = analyze_closure_uses(w, ctx);
    let mut mask = 0u64;
    for (i, slot) in slots.into_iter().enumerate().take(64) {
        if let Some(s) = slot {
            if uses.get_slot(s) != ThunkUse::Many {
                mask |= 1u64 << i;
            }
        }
    }
    mask
}

/// Whole-program sound single-entry (`THUNK_ONCE`) analysis on lowered STG.
///
/// Computes the exact greatest fixed point of `once_fn` / `once_worker` (per-parameter bitmasks of
/// parameters guaranteed to be entered at most once without escaping) via a monotone-decreasing
/// worklist, then marks every provably single-entry local `arity == 0` thunk (`SBind::Closure`)
/// with `single_entry = true`.
fn mark_single_entry_thunks(globals: &mut [SGlobal]) {
    let n = globals.len();
    if n == 0 {
        return;
    }
    let global_arities: Vec<u32> = globals
        .iter()
        .map(|gl| if gl.closure.captures.is_empty() { gl.closure.arity } else { 0 })
        .collect();

    // Optimistic initialization: all boxed parameter bits start at 1 (Once) and monotonically
    // shrink to 0 (Many) until exact fixed-point convergence.
    let mut once_fn: Vec<u64> = global_arities
        .iter()
        .map(|&ar| {
            let k = (ar as usize).min(64);
            if k == 0 { 0 } else if k == 64 { u64::MAX } else { (1u64 << k) - 1 }
        })
        .collect();
    let mut once_worker: Vec<u64> = globals
        .iter()
        .map(|gl| {
            let Some((_, raw_flags)) = &gl.worker else { return 0 };
            let mut m = 0u64;
            for (i, &is_raw) in raw_flags.iter().enumerate().take(64) {
                if !is_raw {
                    m |= 1u64 << i;
                }
            }
            m
        })
        .collect();

    // Pass 1 (parallel): compute initial parameter masks and reverse caller graph.
    let first_pass: Vec<Vec<(u32, u64, u64, Vec<u32>)>> = crate::pool::par_for_each_chunk_mut_collect(
        globals,
        64,
        256,
        |base, chunk| {
            let mut out = Vec::with_capacity(chunk.len());
            for (offset, gl) in chunk.iter_mut().enumerate() {
                let gi = (base + offset) as u32;
                let mut callees = Vec::new();
                let mut ctx = SingleEntryCtx {
                    global_arities: &global_arities,
                    once_fn: &once_fn,
                    once_worker: &once_worker,
                    mark_thunks: false,
                    callees: Some(&mut callees),
                };
                let fn_mask = closure_once_param_mask(&mut gl.closure, &mut ctx);
                let w_mask = match &mut gl.worker {
                    Some((w, raw_flags)) => worker_once_param_mask(w, raw_flags, &mut ctx),
                    None => 0,
                };
                callees.sort_unstable();
                callees.dedup();
                out.push((gi, fn_mask, w_mask, callees));
            }
            out
        },
    );

    let mut callers: Vec<Vec<u32>> = vec![Vec::new(); n];
    let mut worklist: Vec<u32> = Vec::new();
    let mut in_queue = vec![false; n];

    for chunk in first_pass {
        for (gi, fn_mask, w_mask, callees) in chunk {
            let idx = gi as usize;
            let next_fn = once_fn[idx] & fn_mask;
            let next_w = once_worker[idx] & w_mask;
            if next_fn != once_fn[idx] || next_w != once_worker[idx] {
                once_fn[idx] = next_fn;
                once_worker[idx] = next_w;
                if !in_queue[idx] {
                    in_queue[idx] = true;
                    worklist.push(gi);
                }
            }
            // Only functions with at least one remaining once-param can shrink further.
            if once_fn[idx] != 0 || once_worker[idx] != 0 {
                for callee in callees {
                    callers[callee as usize].push(gi);
                }
            }
        }
    }

    // Seed callers of globals whose masks shrank in Pass 1.
    let initial_changed = std::mem::take(&mut worklist);
    in_queue.fill(false);
    for changed in initial_changed {
        for &caller in &callers[changed as usize] {
            let ci = caller as usize;
            if (once_fn[ci] != 0 || once_worker[ci] != 0) && !in_queue[ci] {
                in_queue[ci] = true;
                worklist.push(caller);
            }
        }
    }

    // Pass 2: monotone-decreasing worklist to exact fixed point.
    while let Some(gi) = worklist.pop() {
        let idx = gi as usize;
        in_queue[idx] = false;
        if once_fn[idx] == 0 && once_worker[idx] == 0 {
            continue;
        }
        let mut ctx = SingleEntryCtx {
            global_arities: &global_arities,
            once_fn: &once_fn,
            once_worker: &once_worker,
            mark_thunks: false,
            callees: None,
        };
        let fn_mask = if once_fn[idx] != 0 {
            closure_once_param_mask(&mut globals[idx].closure, &mut ctx)
        } else {
            0
        };
        let w_mask = if once_worker[idx] != 0 {
            match &mut globals[idx].worker {
                Some((w, raw_flags)) => worker_once_param_mask(w, raw_flags, &mut ctx),
                None => 0,
            }
        } else {
            0
        };
        let next_fn = once_fn[idx] & fn_mask;
        let next_w = once_worker[idx] & w_mask;
        if next_fn != once_fn[idx] || next_w != once_worker[idx] {
            once_fn[idx] = next_fn;
            once_worker[idx] = next_w;
            for &caller in &callers[idx] {
                let ci = caller as usize;
                if (once_fn[ci] != 0 || once_worker[ci] != 0) && !in_queue[ci] {
                    in_queue[ci] = true;
                    worklist.push(caller);
                }
            }
        }
    }

    // Pass 3 (parallel): mark provably single-entry local arity-0 thunks across all bodies.
    crate::pool::par_for_each_chunk_mut(globals, 64, 256, |_, chunk| {
        let mut ctx = SingleEntryCtx {
            global_arities: &global_arities,
            once_fn: &once_fn,
            once_worker: &once_worker,
            mark_thunks: true,
            callees: None,
        };
        for gl in chunk.iter_mut() {
            let _ = analyze_closure_uses(&mut gl.closure, &mut ctx);
            if let Some((w, _)) = &mut gl.worker {
                let _ = analyze_closure_uses(w, &mut ctx);
            }
        }
    });
}

/// Solves single-entry parameter masks (`once_fn`, `once_worker`) for the subset of lowered
/// globals in `miss_indices`, holding all other (cached-hit) globals' masks fixed as inputs.
/// Does NOT set `single_entry` on local thunks yet; call `apply_single_entry_marks` once the
/// outer fast-cache validation loop has converged.
pub(crate) fn solve_single_entry_partial(
    globals: &mut [Option<SGlobal>],
    global_arities: &[u32],
    once_fn: &mut [u64],
    once_worker: &mut [u64],
    miss_indices: &[u32],
) {
    let n = globals.len();
    if n == 0 || miss_indices.is_empty() {
        return;
    }

    // Optimistic initialization for miss globals only; hit globals keep their cached masks.
    for &gi in miss_indices {
        let idx = gi as usize;
        let k = (global_arities[idx] as usize).min(64);
        once_fn[idx] = if k == 0 { 0 } else if k == 64 { u64::MAX } else { (1u64 << k) - 1 };
        once_worker[idx] = match globals[idx].as_ref().and_then(|g| g.worker.as_ref()) {
            None => 0,
            Some((_, raw_flags)) => {
                let mut m = 0u64;
                for (i, &is_raw) in raw_flags.iter().enumerate().take(64) {
                    if !is_raw {
                        m |= 1u64 << i;
                    }
                }
                m
            }
        };
    }

    // Pass 1: compute initial parameter masks and reverse caller graph across miss globals.
    let first_pass: Vec<(u32, u64, u64, Vec<u32>)> = if miss_indices.len() >= 128 && crate::pool::max_threads() > 1 {
        crate::pool::par_for_each_chunk_mut_collect(globals, 64, 256, |base, chunk| {
            let mut out = Vec::new();
            for (offset, slot) in chunk.iter_mut().enumerate() {
                let Some(gl) = slot.as_mut() else { continue };
                let gi = (base + offset) as u32;
                let mut callees = Vec::new();
                let mut ctx = SingleEntryCtx {
                    global_arities,
                    once_fn,
                    once_worker,
                    mark_thunks: false,
                    callees: Some(&mut callees),
                };
                let fn_mask = closure_once_param_mask(&mut gl.closure, &mut ctx);
                let w_mask = match &mut gl.worker {
                    Some((w, raw_flags)) => worker_once_param_mask(w, raw_flags, &mut ctx),
                    None => 0,
                };
                callees.sort_unstable();
                callees.dedup();
                out.push((gi, fn_mask, w_mask, callees));
            }
            out
        })
        .into_iter()
        .flatten()
        .collect()
    } else {
        let mut out = Vec::with_capacity(miss_indices.len());
        for &gi in miss_indices {
            let gl = globals[gi as usize].as_mut().expect("miss global must be lowered");
            let mut callees = Vec::new();
            let mut ctx = SingleEntryCtx {
                global_arities,
                once_fn,
                once_worker,
                mark_thunks: false,
                callees: Some(&mut callees),
            };
            let fn_mask = closure_once_param_mask(&mut gl.closure, &mut ctx);
            let w_mask = match &mut gl.worker {
                Some((w, raw_flags)) => worker_once_param_mask(w, raw_flags, &mut ctx),
                None => 0,
            };
            callees.sort_unstable();
            callees.dedup();
            out.push((gi, fn_mask, w_mask, callees));
        }
        out
    };

    let mut callers: HashMap<u32, Vec<u32>> = HashMap::default();
    let mut initial_changed: Vec<u32> = Vec::new();
    for (gi, fn_mask, w_mask, callees) in first_pass {
        let idx = gi as usize;
        let next_fn = once_fn[idx] & fn_mask;
        let next_w = once_worker[idx] & w_mask;
        if next_fn != once_fn[idx] || next_w != once_worker[idx] {
            once_fn[idx] = next_fn;
            once_worker[idx] = next_w;
            initial_changed.push(gi);
        }
        if once_fn[idx] != 0 || once_worker[idx] != 0 {
            for callee in callees {
                callers.entry(callee).or_default().push(gi);
            }
        }
    }

    let mut worklist: Vec<u32> = Vec::new();
    let mut in_queue = vec![false; n];
    for changed in initial_changed {
        if let Some(cs) = callers.get(&changed) {
            for &caller in cs {
                let ci = caller as usize;
                if (once_fn[ci] != 0 || once_worker[ci] != 0) && !in_queue[ci] {
                    in_queue[ci] = true;
                    worklist.push(caller);
                }
            }
        }
    }

    // Pass 2: monotone-decreasing worklist over miss globals to exact fixed point.
    while let Some(gi) = worklist.pop() {
        let idx = gi as usize;
        in_queue[idx] = false;
        if once_fn[idx] == 0 && once_worker[idx] == 0 {
            continue;
        }
        let gl = globals[idx].as_mut().expect("worklist entry must be lowered miss global");
        let mut ctx = SingleEntryCtx {
            global_arities,
            once_fn,
            once_worker,
            mark_thunks: false,
            callees: None,
        };
        let fn_mask = if once_fn[idx] != 0 {
            closure_once_param_mask(&mut gl.closure, &mut ctx)
        } else {
            0
        };
        let w_mask = if once_worker[idx] != 0 {
            match &mut gl.worker {
                Some((w, raw_flags)) => worker_once_param_mask(w, raw_flags, &mut ctx),
                None => 0,
            }
        } else {
            0
        };
        let next_fn = once_fn[idx] & fn_mask;
        let next_w = once_worker[idx] & w_mask;
        if next_fn != once_fn[idx] || next_w != once_worker[idx] {
            once_fn[idx] = next_fn;
            once_worker[idx] = next_w;
            if let Some(cs) = callers.get(&gi) {
                for &caller in cs {
                    let ci = caller as usize;
                    if (once_fn[ci] != 0 || once_worker[ci] != 0) && !in_queue[ci] {
                        in_queue[ci] = true;
                        worklist.push(caller);
                    }
                }
            }
        }
    }
}

/// Applies converged `once_fn`/`once_worker` masks to mark provably single-entry local thunks
/// (`single_entry = true`) across all lowered miss globals.
pub(crate) fn apply_single_entry_marks(
    globals: &mut [Option<SGlobal>],
    global_arities: &[u32],
    once_fn: &[u64],
    once_worker: &[u64],
    miss_indices: &[u32],
) {
    if miss_indices.is_empty() {
        return;
    }
    if miss_indices.len() >= 128 && crate::pool::max_threads() > 1 {
        crate::pool::par_for_each_chunk_mut(globals, 64, 256, |_, chunk| {
            let mut ctx = SingleEntryCtx {
                global_arities,
                once_fn,
                once_worker,
                mark_thunks: true,
                callees: None,
            };
            for slot in chunk.iter_mut() {
                let Some(gl) = slot.as_mut() else { continue };
                let _ = analyze_closure_uses(&mut gl.closure, &mut ctx);
                if let Some((w, _)) = &mut gl.worker {
                    let _ = analyze_closure_uses(w, &mut ctx);
                }
            }
        });
    } else {
        let mut ctx = SingleEntryCtx {
            global_arities,
            once_fn,
            once_worker,
            mark_thunks: true,
            callees: None,
        };
        for &gi in miss_indices {
            let gl = globals[gi as usize].as_mut().expect("miss global must be lowered");
            let _ = analyze_closure_uses(&mut gl.closure, &mut ctx);
            if let Some((w, _)) = &mut gl.worker {
                let _ = analyze_closure_uses(w, &mut ctx);
            }
        }
    }
}

#[cfg(test)]
mod raw_slot_tests {
    use super::*;

    fn var(v: &str) -> Core {
        Core::Var(v.into())
    }

    fn prim(p: &str, args: Vec<Core>) -> Core {
        Core::Prim(p.into(), args)
    }

    /// Every parameter typed as an Int (the types themselves are not under test here).
    fn numeric_all(binds: &[TopBind]) -> NumericParams {
        NumericParams {
            params: binds.iter().map(|b| (b.name.clone(), vec![NUM_INT; 8])).collect(),
            results: HashMap::default(),
            ..Default::default()
        }
    }

    fn case(s: Core, b: &str, body: Core) -> Core {
        Core::Case(Box::new(s), b.into(), vec![Alt::Default(body)])
    }

    /// Lowers `Test.f = \x -> body` beside `Test.k`, a CAF (an unknown function value).
    fn lower(body: Core) -> SClosure {
        let binds = vec![
            TopBind { name: "Test.f".into(), body: Core::Lam("x".into(), Box::new(body)) },
            TopBind { name: "Test.k".into(), body: Core::Var("Test.k".into()) },
        ];
        Lowering::program(&binds, &numeric_all(&binds)).globals.remove(0).closure
    }

    #[test]
    fn a_result_used_only_by_inline_primitives_is_raw() {
        // case x +# 1# as y of _ -> y *# y
        let c = lower(case(prim("+#", vec![var("x"), Core::Lit(Lit::Int(1))]), "y", prim("*#", vec![var("y"), var("y")])));
        assert_eq!(c.nraw, 1);
        let SExpr::Case(_, b, _) = &c.body else { panic!("{:?}", c.body) };
        assert_ne!(b & RAW, 0);
    }

    #[test]
    fn a_literal_case_or_a_result_keeps_it_raw() {
        let lits = Core::Case(
            Box::new(var("y")),
            "z".into(),
            vec![Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(1))), Alt::Default(var("y"))],
        );
        let c = lower(case(prim("remInt#", vec![var("x"), Core::Lit(Lit::Int(4))]), "y", lits));
        assert_eq!(c.nraw, 1);
    }

    #[test]
    fn results_that_escape_stay_boxed() {
        // Passed to an unknown function, stored in a constructor, aliased case binder escaping to
        // an unknown function, or a result of a scrutinee (a join point's argument).
        let escapes = vec![
            Core::App(Box::new(var("Test.k")), Box::new(var("y"))),
            Core::Con("Test.K".into(), vec![var("y")]),
            Core::Case(
                Box::new(var("y")),
                "z".into(),
                vec![Alt::Default(Core::App(Box::new(var("Test.k")), Box::new(var("z"))))],
            ),
            Core::Case(
                Box::new(Core::Case(Box::new(var("x")), "u".into(), vec![Alt::Default(var("y"))])),
                "s".into(),
                vec![Alt::Default(var("s"))],
            ),
        ];
        for body in escapes {
            let c = lower(case(prim("+#", vec![var("x"), var("x")]), "y", body.clone()));
            assert_eq!(c.nraw, 0, "{body:?}");
        }
        // A case binder aliased to a raw scrutinee and returned in result position stays raw.
        let aliased_ret = Core::Case(Box::new(var("y")), "z".into(), vec![Alt::Default(var("z"))]);
        let c = lower(case(prim("+#", vec![var("x"), var("x")]), "y", aliased_ret));
        assert_eq!(c.nraw, 1);
        // Thunks capturing `y` raw keep `y` unboxed in the outer body and record a trailing raw capture.
        let raw_captured_thunks = vec![
            Core::Let(vec![("t".into(), prim("+#", vec![var("y"), var("y")]))], Box::new(Core::Con("Test.K".into(), vec![var("t")]))),
            Core::App(Box::new(var("Test.k")), Box::new(prim("+#", vec![var("y"), Core::Lit(Lit::Int(1))]))),
            Core::Case(
                Box::new(Core::Let(vec![("t".into(), prim("+#", vec![var("y"), var("y")]))], Box::new(var("t")))),
                "s".into(),
                vec![Alt::Default(var("s"))],
            ),
        ];
        for body in raw_captured_thunks {
            let c = lower(case(prim("+#", vec![var("x"), var("x")]), "y", body.clone()));
            assert_eq!(c.nraw, 1, "{body:?}");
        }
        // A join point runs in the same stack frame and does not capture `y`, so `y` stays raw.
        let join_body = Core::Let(vec![("t".into(), prim("+#", vec![var("y"), var("y")]))], Box::new(var("t")));
        let c = lower(case(prim("+#", vec![var("x"), var("x")]), "y", join_body));
        assert_eq!(c.nraw, 1);
    }

    #[test]
    fn strict_parameters_used_raw_get_a_worker() {
        // f x = case x ># 0# of 1# -> x; _ -> f (x +# 1#): x is evaluated and used raw.
        let body = Core::Case(
            Box::new(prim(">#", vec![var("x"), Core::Lit(Lit::Int(0))])),
            "c".into(),
            vec![Alt::Default(Core::Case(
                Box::new(var("c")),
                "d".into(),
                vec![
                    Alt::Lit(Lit::Int(1), var("x")),
                    Alt::Default(Core::App(Box::new(var("Test.f")), Box::new(prim("+#", vec![var("x"), Core::Lit(Lit::Int(1))])))),
                ],
            ))],
        );
        let binds = vec![TopBind { name: "Test.f".into(), body: Core::Lam("x".into(), Box::new(body)) }];
        let w = workers(&binds, &numeric_all(&binds));
        assert_eq!(w.get("Test.f"), Some(&vec![true]));
        let g = Lowering::program(&binds, &numeric_all(&binds)).globals.remove(0);
        let (worker, _) = g.worker.expect("a worker");
        assert_eq!(worker.raw_args.len(), 1);
    }

    #[test]
    fn a_parameter_the_types_do_not_make_a_number_gets_no_worker() {
        // A GADT match: `x` is a Char in one alternative only (its type is a variable).
        let body = Core::Case(
            Box::new(var("t")),
            "u".into(),
            vec![
                Alt::Con("Test.TChr".into(), vec![], case(prim("eqChar#", vec![var("x"), Core::Lit(Lit::Char('a'))]), "e", var("x"))),
                Alt::Con("Test.TStr".into(), vec![], var("x")),
            ],
        );
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam("t".into(), Box::new(Core::Lam("x".into(), Box::new(body)))),
        }];
        let untyped = NumericParams {
            params: [("Test.f".to_string(), vec![0, 0])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        assert!(workers(&binds, &untyped).is_empty());
    }

    #[test]
    fn a_parameter_not_used_as_a_number_gets_no_worker() {
        // A newtype's constructor (\x -> x) returns its evaluated parameter, of any type.
        let binds = vec![TopBind { name: "Test.K1".into(), body: Core::Lam("x".into(), Box::new(var("x"))) }];
        assert!(workers(&binds, &numeric_all(&binds)).is_empty());
    }

    #[test]
    fn nested_same_scrutinee_cases_flatten() {
        // case x as cb1 of A -> 1#; _ -> case x as cb2 of B -> 2#; _ -> case x as cb3 of C -> 3#; _ -> fail
        let inner3 = Core::Case(
            Box::new(var("x")),
            "cb3".into(),
            vec![Alt::Con("Test.C".into(), vec![], Core::Lit(Lit::Int(3))), Alt::Default(Core::Fail("no".into()))],
        );
        let inner2 = Core::Case(
            Box::new(var("x")),
            "cb2".into(),
            vec![Alt::Con("Test.B".into(), vec![], Core::Lit(Lit::Int(2))), Alt::Default(inner3)],
        );
        let outer = Core::Case(
            Box::new(var("x")),
            "cb1".into(),
            vec![Alt::Con("Test.A".into(), vec![], Core::Lit(Lit::Int(1))), Alt::Default(inner2)],
        );
        let c = lower(outer);
        let SExpr::Case(_, _, alts) = &c.body else { panic!("{:?}", c.body) };
        assert_eq!(alts.len(), 4);
        assert!(matches!(&alts[0], SAlt::Con(n, _, _) if n == "Test.A"));
        assert!(matches!(&alts[1], SAlt::Con(n, _, _) if n == "Test.B"));
        assert!(matches!(&alts[2], SAlt::Con(n, _, _) if n == "Test.C"));
        assert!(matches!(&alts[3], SAlt::Default(SExpr::Fail(_))));
    }

    #[test]
    fn nested_case_with_used_inner_binder_or_overlap_does_not_flatten() {
        // Inner binder `cb2` is referenced in inner alt body -> must not flatten.
        let inner_used = Core::Case(
            Box::new(var("x")),
            "cb2".into(),
            vec![Alt::Con("Test.B".into(), vec![], var("cb2")), Alt::Default(Core::Lit(Lit::Int(0)))],
        );
        let outer_used = Core::Case(
            Box::new(var("x")),
            "cb1".into(),
            vec![Alt::Con("Test.A".into(), vec![], Core::Lit(Lit::Int(1))), Alt::Default(inner_used)],
        );
        let c = lower(outer_used);
        let SExpr::Case(_, _, alts) = &c.body else { panic!("{:?}", c.body) };
        assert_eq!(alts.len(), 2);
        assert!(matches!(&alts[1], SAlt::Default(SExpr::Case(..))));

        // Overlapping constructor `Test.A` -> must not flatten.
        let inner_dup = Core::Case(
            Box::new(var("x")),
            "cb2".into(),
            vec![Alt::Con("Test.A".into(), vec![], Core::Lit(Lit::Int(2))), Alt::Default(Core::Lit(Lit::Int(0)))],
        );
        let outer_dup = Core::Case(
            Box::new(var("x")),
            "cb1".into(),
            vec![Alt::Con("Test.A".into(), vec![], Core::Lit(Lit::Int(1))), Alt::Default(inner_dup)],
        );
        let c2 = lower(outer_dup);
        let SExpr::Case(_, _, alts2) = &c2.body else { panic!("{:?}", c2.body) };
        assert_eq!(alts2.len(), 2);
        assert!(matches!(&alts2[1], SAlt::Default(SExpr::Case(..))));
    }

    #[test]
    fn collapse_case_chains_folds_eq_chains_and_deduplicates() {
        // case eqChar# c 'a' of 1# -> 1; _ -> case eqChar# c 'b' of 1# -> 2; _ -> case eqChar# c 'a' of 1# -> 9; _ -> 0
        let step3 = Core::Case(
            Box::new(prim("eqChar#", vec![var("c"), Core::Lit(Lit::Char('a'))])),
            "e3".into(),
            vec![Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(9))), Alt::Default(Core::Lit(Lit::Int(0)))],
        );
        let step2 = Core::Case(
            Box::new(prim("eqChar#", vec![var("c"), Core::Lit(Lit::Char('b'))])),
            "e2".into(),
            vec![Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(2))), Alt::Default(step3)],
        );
        let step1 = Core::Case(
            Box::new(prim("eqChar#", vec![var("c"), Core::Lit(Lit::Char('a'))])),
            "e1".into(),
            vec![Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(1))), Alt::Default(step2)],
        );
        let mut binds = vec![TopBind { name: "Test.f".into(), body: Core::Lam("c".into(), Box::new(step1)) }];
        collapse_case_chains(&mut binds);
        let Core::Lam(_, body) = &binds[0].body else { panic!("expected Lam") };
        let Core::Case(scrut, _, alts) = body.as_ref() else { panic!("expected flat Case, got {body:?}") };
        assert!(matches!(scrut.as_ref(), Core::Var(v) if v == "c"));
        assert_eq!(alts.len(), 3);
        assert!(matches!(&alts[0], Alt::Lit(Lit::Char('a'), Core::Lit(Lit::Int(1)))));
        assert!(matches!(&alts[1], Alt::Lit(Lit::Char('b'), Core::Lit(Lit::Int(2)))));
        assert!(matches!(&alts[2], Alt::Default(Core::Lit(Lit::Int(0)))));
    }

    #[test]
    fn zero_raw_param_function_can_get_raw_returning_worker() {
        // size t = case t of Tip -> 0#; Bin l r -> case size l as a of _ -> case size r as b of _ -> a +# b
        let body = Core::Case(
            Box::new(var("t")),
            "u".into(),
            vec![
                Alt::Con("Test.Tip".into(), vec![], Core::Lit(Lit::Int(0))),
                Alt::Con(
                    "Test.Bin".into(),
                    vec!["l".into(), "r".into()],
                    case(
                        Core::App(Box::new(var("Test.size")), Box::new(var("l"))),
                        "a",
                        case(
                            Core::App(Box::new(var("Test.size")), Box::new(var("r"))),
                            "b",
                            prim("+#", vec![var("a"), var("b")]),
                        ),
                    ),
                ),
            ],
        );
        let binds = vec![TopBind { name: "Test.size".into(), body: Core::Lam("t".into(), Box::new(body)) }];
        let numeric = NumericParams {
            params: [("Test.size".to_string(), vec![0])].into_iter().collect(),
            results: [("Test.size".to_string(), (1, NUM_INT))].into_iter().collect(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[0].worker.as_ref().expect("0-raw-param raw-returning worker");
        assert_eq!(raw, &vec![false]);
        assert!(worker.ret_raw);
        assert!(worker.raw_args.is_empty());
        // Recursive call inside worker uses CallWorker into a raw slot.
        let SExpr::Case(_, _, alts) = &worker.body else { panic!("{:?}", worker.body) };
        let SAlt::Con(_, _, bin_body) = &alts[1] else { panic!("{:?}", alts[1]) };
        let SExpr::Case(scrut, b, _) = bin_body else { panic!("{bin_body:?}") };
        assert!(matches!(scrut.as_ref(), SExpr::CallWorker(0, _)), "{scrut:?}");
        assert_ne!(b & RAW, 0);
    }

    #[test]
    fn whnf_guarded_worker_called_only_on_whnf_arguments() {
        // member k t = case t of Tip -> 0#; Bin x l r -> case k <# x of 1# -> member k l; _ -> member k r
        // `k` is NOT certainly evaluated (Tip doesn't touch `k`), so `member` gets a WHNF-guarded worker.
        let member_body = Core::Case(
            Box::new(var("t")),
            "u".into(),
            vec![
                Alt::Con("Test.Tip".into(), vec![], Core::Lit(Lit::Int(0))),
                Alt::Con(
                    "Test.Bin".into(),
                    vec!["x".into(), "l".into(), "r".into()],
                    case(
                        prim("<#", vec![var("k"), var("x")]),
                        "c",
                        Core::Case(
                            Box::new(var("c")),
                            "d".into(),
                            vec![
                                Alt::Lit(
                                    Lit::Int(1),
                                    Core::App(Box::new(Core::App(Box::new(var("Test.member")), Box::new(var("k")))), Box::new(var("l"))),
                                ),
                                Alt::Default(Core::App(
                                    Box::new(Core::App(Box::new(var("Test.member")), Box::new(var("k")))),
                                    Box::new(var("r")),
                                )),
                            ],
                        ),
                    ),
                ),
            ],
        );
        // Caller 1: `caller_lit t = member 7# t` -> literal 7# is WHNF -> CallWorker.
        let caller_lit = Core::Lam(
            "t".into(),
            Box::new(Core::App(
                Box::new(Core::App(Box::new(var("Test.member")), Box::new(Core::Lit(Lit::Int(7))))),
                Box::new(var("t")),
            )),
        );
        // Caller 2: `caller_lazy k t = member k t` -> unforced `k` -> must NOT call worker!
        let caller_lazy = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "t".into(),
                Box::new(Core::App(
                    Box::new(Core::App(Box::new(var("Test.member")), Box::new(var("k")))),
                    Box::new(var("t")),
                )),
            )),
        );
        // Caller 3: `caller_div k t = case k of _ -> member (k quotInt# 0#) t` -> quotInt# can trap -> boxed App!
        let caller_div = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "t".into(),
                Box::new(case(
                    var("k"),
                    "kb",
                    Core::App(
                        Box::new(Core::App(
                            Box::new(var("Test.member")),
                            Box::new(prim("quotInt#", vec![var("k"), Core::Lit(Lit::Int(0))])),
                        )),
                        Box::new(var("t")),
                    ),
                )),
            )),
        );
        let binds = vec![
            TopBind {
                name: "Test.member".into(),
                body: Core::Lam("k".into(), Box::new(Core::Lam("t".into(), Box::new(member_body)))),
            },
            TopBind { name: "Test.caller_lit".into(), body: caller_lit },
            TopBind { name: "Test.caller_lazy".into(), body: caller_lazy },
            TopBind { name: "Test.caller_div".into(), body: caller_div },
        ];
        let numeric = NumericParams {
            params: [("Test.member".to_string(), vec![NUM_INT, 0])].into_iter().collect(),
            results: [("Test.member".to_string(), (2, NUM_INT))].into_iter().collect(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[0].worker.as_ref().expect("WHNF-guarded worker");
        assert_eq!(raw, &vec![true, false]);
        assert!(worker.ret_raw);
        // caller_lit invokes worker (wrapped in through_raw to box the raw return).
        let SExpr::Case(scrut, _, _) = &prog.globals[1].closure.body else {
            panic!("expected through_raw Case, got {:?}", prog.globals[1].closure.body);
        };
        assert!(matches!(scrut.as_ref(), SExpr::CallWorker(0, _)), "{scrut:?}");
        // caller_lazy must stay a boxed App so `member undefined Tip` does not diverge.
        assert!(matches!(prog.globals[2].closure.body, SExpr::App(..)), "{:?}", prog.globals[2].closure.body);
        // caller_div must stay a boxed App because `quotInt#` can divide by zero.
        let SExpr::Case(_, _, alts) = &prog.globals[3].closure.body else { panic!("expected Case") };
        let SAlt::Default(div_body) = &alts[0] else { panic!("expected Default") };
        assert!(matches!(div_body, SExpr::Let(_, b) if matches!(b.as_ref(), SExpr::App(..))), "{div_body:?}");
    }

    #[test]
    fn small_integer_literals_are_static_atoms_and_strict_integer_prims_force_args() {
        // f x = integerAdd (integerAdd x 1) 2
        // Small i64 Integer literals should stay Atom::Lit(SLit::Integer) without wrapper thunks,
        // and the nested `integerAdd x 1` should be forced strictly via SExpr::Case (not thunked).
        let inner = prim("integerAdd", vec![var("x"), Core::Lit(Lit::Integer("1".into()))]);
        let outer = prim("integerAdd", vec![inner, Core::Lit(Lit::Integer("2".into()))]);
        let binds = vec![TopBind { name: "Test.f".into(), body: Core::Lam("x".into(), Box::new(outer)) }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        let SExpr::Case(scrut, _, alts) = &prog.globals[0].closure.body else {
            panic!("expected strict Case forcing nested integerAdd, got {:?}", prog.globals[0].closure.body);
        };
        let SExpr::Case(_, _, inner_alts) = scrut.as_ref() else {
            panic!("expected inner strict Case forcing x, got {scrut:?}");
        };
        assert!(
            matches!(&inner_alts[0], SAlt::Default(SExpr::Prim(p, args)) if p == "integerAdd" && matches!(&args[1], Atom::Lit(SLit::Integer(s)) if s == "1")),
            "expected inner integerAdd with static Integer literal, got {inner_alts:?}"
        );
        let SAlt::Default(SExpr::Prim(p, args)) = &alts[0] else {
            panic!("expected outer integerAdd prim, got {:?}", alts[0]);
        };
        assert_eq!(p, "integerAdd");
        assert!(matches!(&args[1], Atom::Lit(SLit::Integer(s)) if s == "2"), "{args:?}");
    }

    #[test]
    fn collapse_case_chains_fuses_bool_trees_and_preserves_raw_comparison_shells() {
        // 1. Matcher-style nested Bool Case-of-Case (`c /= q && d /= 0`) with Core::Var True/False:
        //    should fuse into raw comparison shells with zero `tagToEnum#` remaining.
        let inner_bool = Core::Case(
            Box::new(prim("/=#", vec![var("c"), var("q")])),
            "u1".into(),
            vec![Alt::Default(Core::Case(
                Box::new(prim("tagToEnum#", vec![var("u1")])),
                "b1".into(),
                vec![Alt::Default(Core::Case(
                    Box::new(Core::Case(
                        Box::new(var("b1")),
                        "cb1".into(),
                        vec![
                            Alt::Con(
                                "GHC.Types.True".into(),
                                vec![],
                                Core::Case(
                                    Box::new(prim("/=#", vec![var("d"), Core::Lit(Lit::Int(0))])),
                                    "u2".into(),
                                    vec![Alt::Default(prim("tagToEnum#", vec![var("u2")]))],
                                ),
                            ),
                            Alt::Default(Core::Case(
                                Box::new(var("b1")),
                                "cb2".into(),
                                vec![
                                    Alt::Con("GHC.Types.False".into(), vec![], var("GHC.Types.False")),
                                    Alt::Default(Core::Fail("&&".into())),
                                ],
                            )),
                        ],
                    )),
                    "bout".into(),
                    vec![
                        Alt::Con("GHC.Types.True".into(), vec![], Core::Lit(Lit::Int(10))),
                        Alt::Default(Core::Case(
                            Box::new(var("bout")),
                            "cb3".into(),
                            vec![
                                Alt::Con("GHC.Types.False".into(), vec![], Core::Lit(Lit::Int(20))),
                                Alt::Default(Core::Fail("&&".into())),
                            ],
                        )),
                    ],
                ))],
            ))],
        );
        // 2. Raw comparison shell (`case (n <# 2#) as r of _ -> case r of { 1# -> n; _ -> 0# }`):
        //    must NOT be flattened into a multi-alt Case on `<#` (which would lose raw binder).
        let raw_shell = case(
            prim("<#", vec![var("n"), Core::Lit(Lit::Int(2))]),
            "r",
            Core::Case(
                Box::new(var("r")),
                "rb".into(),
                vec![Alt::Lit(Lit::Int(1), var("n")), Alt::Default(Core::Lit(Lit::Int(0)))],
            ),
        );
        // 3. `let r = (case x ==# 0# of 1# -> 1; _ -> 2) in case flag of True -> Con r; _ -> r`:
        //    should float small Case RHS into alternatives, turning the Default branch into a tail Case.
        let small_case_rhs = Core::Case(
            Box::new(prim("==#", vec![var("x"), Core::Lit(Lit::Int(0))])),
            "eqb".into(),
            vec![Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(1))), Alt::Default(Core::Lit(Lit::Int(2)))],
        );
        let float_body = Core::Let(
            vec![("r".into(), small_case_rhs)],
            Box::new(Core::Case(
                Box::new(var("flag")),
                "fb".into(),
                vec![
                    Alt::Con("GHC.Types.True".into(), vec![], Core::Con("Test.K".into(), vec![var("r")])),
                    Alt::Default(var("r")),
                ],
            )),
        );
        let mut binds = vec![
            TopBind { name: "Test.f_bool".into(), body: inner_bool },
            TopBind { name: "Test.f_raw".into(), body: raw_shell },
            TopBind { name: "Test.f_float".into(), body: float_body },
        ];
        collapse_case_chains(&mut binds);
        fn has_tag_to_enum(e: &Core) -> bool {
            match e {
                Core::Prim(p, args) => p == "tagToEnum#" || args.iter().any(has_tag_to_enum),
                Core::App(f, a) => has_tag_to_enum(f) || has_tag_to_enum(a),
                Core::Lam(_, b) => has_tag_to_enum(b),
                Core::Let(bs, b) => bs.iter().any(|(_, r)| has_tag_to_enum(r)) || has_tag_to_enum(b),
                Core::Case(s, _, alts) => {
                    has_tag_to_enum(s)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_tag_to_enum(b),
                        })
                }
                Core::Con(_, args) => args.iter().any(has_tag_to_enum),
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            }
        }
        assert!(!has_tag_to_enum(&binds[0].body), "tagToEnum# should be eliminated: {:?}", binds[0].body);
        // Raw shell must remain `[Alt::Default(Case(Var(r), ...))]`.
        let Core::Case(_, _, ref raw_alts) = binds[1].body else { panic!("{:?}", binds[1].body) };
        assert!(matches!(&raw_alts[..], [Alt::Default(Core::Case(..))]), "raw shell was flattened: {raw_alts:?}");
        // Let with small Case RHS should have floated into the Case alternatives.
        let Core::Case(_, _, ref float_alts) = binds[2].body else {
            panic!("expected outer Case after float_let_into_case, got {:?}", binds[2].body);
        };
        assert!(matches!(&float_alts[1], Alt::Default(Core::Case(..))), "Default branch should inline small Case RHS: {:?}", float_alts[1]);
    }

    fn app(f: Core, a: Core) -> Core {
        Core::App(Box::new(f), Box::new(a))
    }

    #[test]
    fn cold_boxing_promotes_backtracking_loop_but_not_all_branch_boxing() {
        // 1. Backtracking loop (`go n q = case q ># n of 1# -> Nil; _ -> case flag of 0# -> go n (q +# 1#); _ -> Cons q (go n (q +# 1#))`):
        //    `n` and `q` stay unboxed on the recursive `0#` branch and box on demand (`SBind::BoxRaw`)
        //    on the cold `Cons` branch -> gets raw worker `[true, true]`.
        let step = app(app(var("Test.go"), var("n")), prim("+#", vec![var("q"), Core::Lit(Lit::Int(1))]));
        let cold_cons = Core::Con("Builtin.:".into(), vec![var("q"), step.clone()]);
        let go_body = Core::Lam(
            "n".into(),
            Box::new(Core::Lam(
                "q".into(),
                Box::new(case(
                    prim(">#", vec![var("q"), var("n")]),
                    "cmp",
                    Core::Case(
                        Box::new(var("cmp")),
                        "cb1".into(),
                        vec![
                            Alt::Lit(Lit::Int(1), Core::Con("Builtin.[]".into(), vec![])),
                            Alt::Default(Core::Case(
                                Box::new(var("Test.flag")),
                                "fb".into(),
                                vec![
                                    Alt::Lit(Lit::Int(0), step),
                                    Alt::Default(cold_cons),
                                ],
                            )),
                        ],
                    ),
                )),
            )),
        );
        // 2. Tree insert (`ins k t = case k <# 0# of 1# -> Node k (ins k t); _ -> Node k (ins k t)`):
        //    every branch boxes `k` into a constructor/thunk -> must NOT get a raw worker.
        let rec_node = Core::Con("Test.Node".into(), vec![var("k"), app(app(var("Test.ins"), var("k")), var("t"))]);
        let ins_body = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "t".into(),
                Box::new(case(
                    prim("<#", vec![var("k"), Core::Lit(Lit::Int(0))]),
                    "cmp2",
                    Core::Case(
                        Box::new(var("cmp2")),
                        "cb2".into(),
                        vec![
                            Alt::Lit(Lit::Int(1), rec_node.clone()),
                            Alt::Default(rec_node),
                        ],
                    ),
                )),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.flag".into(), body: Core::Lit(Lit::Int(0)) },
            TopBind { name: "Test.go".into(), body: go_body },
            TopBind { name: "Test.ins".into(), body: ins_body },
        ];
        let numeric = NumericParams {
            params: [
                ("Test.go".to_string(), vec![NUM_INT, NUM_INT]),
                ("Test.ins".to_string(), vec![NUM_INT, 0]),
            ]
            .into_iter()
            .collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (go_worker, go_raw) = prog.globals[1].worker.as_ref().expect("go should get raw worker");
        assert_eq!(go_raw, &vec![true, true]);
        fn has_box_raw(e: &SExpr) -> bool {
            match e {
                SExpr::Let(bs, b) => bs.iter().any(|(_, bind)| matches!(bind, SBind::BoxRaw(_))) || has_box_raw(b),
                SExpr::Case(s, _, alts) => {
                    has_box_raw(s)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_box_raw(b),
                        })
                }
                SExpr::Join(_, _, c, b) => has_box_raw(c) || has_box_raw(b),
                _ => false,
            }
        }
        assert!(has_box_raw(&go_worker.body), "expected SBind::BoxRaw on cold branch: {:?}", go_worker.body);
        assert!(prog.globals[2].worker.is_none(), "ins boxes on every branch and should not get raw worker");
    }

    #[test]
    fn compact_raw_slots_shrinks_sequential_fib_temporaries() {
        // fib n = case n <# 2# of 1# -> n; _ -> case fib (n -# 1#) of a -> case fib (n -# 2#) of b -> a +# b
        let fib_body = Core::Lam(
            "n".into(),
            Box::new(case(
                prim("<#", vec![var("n"), Core::Lit(Lit::Int(2))]),
                "c",
                Core::Case(
                    Box::new(var("c")),
                    "cb".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), var("n")),
                        Alt::Default(case(
                            prim("-#", vec![var("n"), Core::Lit(Lit::Int(1))]),
                            "n1",
                            case(
                                app(var("Test.fib"), var("n1")),
                                "a",
                                case(
                                    prim("-#", vec![var("n"), Core::Lit(Lit::Int(2))]),
                                    "n2",
                                    case(
                                        app(var("Test.fib"), var("n2")),
                                        "b",
                                        prim("+#", vec![var("a"), var("b")]),
                                    ),
                                ),
                            ),
                        )),
                    ],
                ),
            )),
        );
        let binds = vec![TopBind { name: "Test.fib".into(), body: fib_body }];
        let numeric = NumericParams {
            params: [("Test.fib".to_string(), vec![NUM_INT])].into_iter().collect(),
            results: [("Test.fib".to_string(), (1, NUM_INT))].into_iter().collect(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _) = prog.globals[0].worker.as_ref().expect("fib worker");
        assert!(worker.nraw <= 2, "expected compacted nraw <= 2 for fib, got {}", worker.nraw);
    }

    #[test]
    fn box_raw_at_deduplicates_pending_box_in_same_batch() {
        // go q n = case q <# 0# of 1# -> 0#; _ -> case n ==# 0# of 1# -> Pair q q; _ -> go (q +# 1#) (n -# 1#)
        // Hot path uses `q` raw, cold branch uses `q` twice in `Pair q q`: must emit only ONE `SBind::BoxRaw`.
        let inner = case(
            prim("==#", vec![var("n"), Core::Lit(Lit::Int(0))]),
            "c",
            Core::Case(
                Box::new(var("c")),
                "cb".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Con("Test.Pair".into(), vec![var("q"), var("q")])),
                    Alt::Default(case(
                        prim("+#", vec![var("q"), Core::Lit(Lit::Int(1))]),
                        "q1",
                        case(
                            prim("-#", vec![var("n"), Core::Lit(Lit::Int(1))]),
                            "n1",
                            app(app(var("Test.go"), var("q1")), var("n1")),
                        ),
                    )),
                ],
            ),
        );
        let go_body = Core::Lam(
            "q".into(),
            Box::new(Core::Lam(
                "n".into(),
                Box::new(case(
                    prim("<#", vec![var("q"), Core::Lit(Lit::Int(0))]),
                    "c0",
                    Core::Case(
                        Box::new(var("c0")),
                        "cb0".into(),
                        vec![Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))), Alt::Default(inner)],
                    ),
                )),
            )),
        );
        let binds = vec![TopBind { name: "Test.go".into(), body: go_body }];
        let numeric = NumericParams {
            params: [("Test.go".to_string(), vec![NUM_INT, NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _) = prog.globals[0].worker.as_ref().expect("go should get raw worker");
        fn count_box_raw(e: &SExpr) -> usize {
            match e {
                SExpr::Let(bs, b) => {
                    bs.iter().filter(|(_, bind)| matches!(bind, SBind::BoxRaw(_))).count() + count_box_raw(b)
                }
                SExpr::Case(s, _, alts) => {
                    count_box_raw(s)
                        + alts
                            .iter()
                            .map(|a| match a {
                                SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => count_box_raw(b),
                            })
                            .sum::<usize>()
                }
                SExpr::Join(_, _, c, b) => count_box_raw(c) + count_box_raw(b),
                _ => 0,
            }
        }
        assert_eq!(count_box_raw(&worker.body), 1, "expected deduplicated single SBind::BoxRaw: {:?}", worker.body);
    }

    #[test]
    fn is_join_handles_deeply_nested_lets_without_exponential_blowup() {
        let mut body = Core::Var("x39".into());
        for i in (1..40).rev() {
            let name = format!("x{i}");
            let prev = format!("x{}", i - 1);
            body = Core::Let(vec![(name, Core::Var(prev))], Box::new(body));
        }
        let binds = vec![("x0".to_string(), Core::Lit(Lit::Int(1)))];
        assert!(is_join(&binds, &body));
    }

    #[test]
    fn raw_bytearray_read_write_keeps_word_unboxed() {
        // \arr i s -> case readWordArray# arr i s of (s', w) ->
        //               case and# w 1# as w' of _ -> writeWordArray# arr i w' s'
        let body = Core::Lam(
            "arr".into(),
            Box::new(Core::Lam(
                "i".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Case(
                        Box::new(prim("readWordArray#", vec![var("arr"), var("i"), var("s")])),
                        "pair".into(),
                        vec![Alt::Con(
                            "Builtin.(,)".into(),
                            vec!["s1".into(), "w".into()],
                            case(
                                prim("and#", vec![var("w"), Core::Lit(Lit::Int(1))]),
                                "w1",
                                prim("writeWordArray#", vec![var("arr"), var("i"), var("w1"), var("s1")]),
                            ),
                        )],
                    )),
                )),
            )),
        );
        let binds = vec![TopBind { name: "Test.clearBit".into(), body }];
        let numeric = NumericParams {
            params: [("Test.clearBit".to_string(), vec![0, NUM_INT, 0])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _) = prog.globals[0].worker.as_ref().expect("clearBit should get raw-index worker");
        let SExpr::Case(scrut, bslot, alts) = &worker.body else {
            panic!("expected outer Case: {:?}", worker.body);
        };
        assert_eq!(*bslot, UNUSED_SLOT);
        let SExpr::Prim(p, args) = scrut.as_ref() else { panic!("expected readWordArray#") };
        assert_eq!(p, "readWordArray#");
        assert!(matches!(args[1], Atom::Slot(k) if k & RAW != 0), "index arg should be raw: {:?}", args);
        let SAlt::Con(c, slots, inner) = &alts[0] else { panic!("expected Builtin.(,) alt") };
        assert_eq!(c, "Builtin.(,)");
        assert!(slots[1] & RAW != 0, "readWordArray# value slot should be raw: {:?}", slots);
        let SExpr::Case(_, w1_slot, inner_alts) = inner else { panic!("expected inner Case") };
        assert!(w1_slot & RAW != 0, "and# result should stay raw");
        let SAlt::Default(SExpr::Prim(wp, wargs)) = &inner_alts[0] else { panic!("expected writeWordArray#") };
        assert_eq!(wp, "writeWordArray#");
        assert!(matches!(wargs[1], Atom::Slot(k) if k & RAW != 0));
        assert!(matches!(wargs[2], Atom::Slot(k) if k & RAW != 0));
    }

    #[test]
    fn cold_diverging_error_keeps_hot_index_unboxed() {
        // Test.f = \j -> case j -# 2# as i of
        //   _ -> case 0# <=# i as c of
        //     1# -> i +# 1#
        //     _  -> GHC.Internal.Err.error cs (Test.show i)
        let err_branch = app(
            app(var("GHC.Internal.Err.error"), var("cs")),
            app(var("Test.show"), var("i")),
        );
        let body = Core::Lam(
            "j".into(),
            Box::new(case(
                prim("-#", vec![var("j"), Core::Lit(Lit::Int(2))]),
                "i",
                Core::Case(
                    Box::new(prim("<=#", vec![Core::Lit(Lit::Int(0)), var("i")])),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), prim("+#", vec![var("i"), Core::Lit(Lit::Int(1))])),
                        Alt::Default(err_branch),
                    ],
                ),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.f".into(), body },
            TopBind { name: "Test.show".into(), body: Core::Lam("x".into(), Box::new(var("x"))) },
            TopBind { name: "GHC.Internal.Err.error".into(), body: Core::Lam("a".into(), Box::new(Core::Lam("b".into(), Box::new(Core::Fail("err".into()))))) },
            TopBind { name: "cs".into(), body: Core::Lit(Lit::Int(0)) },
        ];
        let numeric = NumericParams {
            params: [("Test.f".to_string(), vec![NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[0].worker.as_ref().expect("Test.f should get raw worker");
        assert_eq!(raw, &vec![true]);
        let SExpr::Case(_, i_slot, _) = &worker.body else {
            panic!("expected Case binding i: {:?}", worker.body);
        };
        assert!(i_slot & RAW != 0, "i = j -# 2# should remain raw despite cold error use: {:?}", worker.body);
    }

    #[test]
    fn mixed_strict_and_whnf_recursive_worker() {
        // Test.loop = \i step -> case 0# <=# i as c of
        //   1# -> Test.loop (i -# step) step
        //   _  -> i
        // `i` is certainly evaluated (strict), while `step` is behind the branch (WHNF-guarded).
        // Both should become raw in the worker, while callers with a WHNF `step` invoke the worker
        // and callers with an unforced thunk for `step` stay on the boxed entry.
        let loop_body = Core::Lam(
            "i".into(),
            Box::new(Core::Lam(
                "step".into(),
                Box::new(Core::Case(
                    Box::new(prim("<=#", vec![Core::Lit(Lit::Int(0)), var("i")])),
                    "c".into(),
                    vec![
                        Alt::Lit(
                            Lit::Int(1),
                            case(
                                prim("-#", vec![var("i"), var("step")]),
                                "next",
                                app(app(var("Test.loop"), var("next")), var("step")),
                            ),
                        ),
                        Alt::Default(var("i")),
                    ],
                )),
            )),
        );
        let caller_whnf = Core::Lam(
            "x".into(),
            Box::new(app(app(var("Test.loop"), var("x")), Core::Lit(Lit::Int(3)))),
        );
        let caller_lazy = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "t".into(),
                Box::new(app(app(var("Test.loop"), var("x")), var("t"))),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.loop".into(), body: loop_body },
            TopBind { name: "Test.whnfCall".into(), body: caller_whnf },
            TopBind { name: "Test.lazyCall".into(), body: caller_lazy },
        ];
        let numeric = NumericParams {
            params: [("Test.loop".to_string(), vec![NUM_INT, NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (_, raw) = prog.globals[0].worker.as_ref().expect("Test.loop should get worker");
        assert_eq!(raw, &vec![true, true], "both strict i and WHNF-guarded step should be raw");
        let has_worker_call = |e: &SExpr| -> bool {
            fn walk(e: &SExpr) -> bool {
                match e {
                    SExpr::CallWorker(0, _) => true,
                    SExpr::Case(s, _, alts) => walk(s) || alts.iter().any(|a| match a {
                        SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => walk(b),
                    }),
                    _ => false,
                }
            }
            walk(e)
        };
        assert!(
            has_worker_call(&prog.globals[1].closure.body),
            "WHNF call should invoke worker: {:?}",
            prog.globals[1].closure.body
        );
        assert!(
            !has_worker_call(&prog.globals[2].closure.body),
            "non-WHNF step must not invoke worker: {:?}",
            prog.globals[2].closure.body
        );
    }

    #[test]
    fn raw_double_chain_and_worker() {
        // f x acc = case x <=## 0.0 of 1# -> acc; _ -> f (x -## 1.0) (acc +## (x *## x))
        let f_body = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "acc".into(),
                Box::new(case(
                    prim("<=##", vec![var("x"), Core::Lit(Lit::Double(0.0))]),
                    "c",
                    Core::Case(
                        Box::new(var("c")),
                        "_".into(),
                        vec![
                            Alt::Lit(Lit::Int(1), var("acc")),
                            Alt::Default(case(
                                prim("*##", vec![var("x"), var("x")]),
                                "sq",
                                case(
                                    prim("+##", vec![var("acc"), var("sq")]),
                                    "acc2",
                                    case(
                                        prim("-##", vec![var("x"), Core::Lit(Lit::Double(1.0))]),
                                        "x2",
                                        app(app(var("Test.sumSq"), var("x2")), var("acc2")),
                                    ),
                                ),
                            )),
                        ],
                    ),
                )),
            )),
        );
        let caller = Core::Lam(
            "n".into(),
            Box::new(app(
                app(var("Test.sumSq"), var("n")),
                Core::Lit(Lit::Double(0.0)),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.sumSq".into(), body: f_body },
            TopBind { name: "Test.run".into(), body: caller },
        ];
        let numeric = NumericParams {
            params: [("Test.sumSq".to_string(), vec![NUM_DOUBLE, NUM_DOUBLE])].into_iter().collect(),
            results: [("Test.sumSq".to_string(), (2, NUM_DOUBLE))].into_iter().collect(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[0].worker.as_ref().expect("Test.sumSq should get worker");
        assert_eq!(raw, &vec![true, true], "both Double params should be raw");
        assert!(worker.ret_raw, "Double-returning worker should return raw");
        // Verify intermediate binders carry RAW_DOUBLE while comparison binder does not.
        fn collect_binders(e: &SExpr, out: &mut Vec<u32>) {
            if let SExpr::Case(s, b, alts) = e {
                out.push(*b);
                collect_binders(s, out);
                for a in alts {
                    match a {
                        SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => collect_binders(b, out),
                    }
                }
            }
        }
        let mut binders = Vec::new();
        collect_binders(&worker.body, &mut binders);
        assert!(
            binders.iter().any(|&b| b & RAW != 0 && b & RAW_DOUBLE != 0),
            "expected RAW_DOUBLE intermediate binders: {binders:#x?}"
        );
        assert!(
            binders.iter().any(|&b| b & RAW != 0 && b & RAW_DOUBLE == 0),
            "expected RAW int comparison binder: {binders:#x?}"
        );
    }

    #[test]
    fn raw_thunk_captures_enable_recursive_tree_builder_worker() {
        // build v d = case d ==# 0# of
        //   1# -> Node Leaf v Leaf
        //   _  -> Node (case d -# 1# of d1 -> case 2# *# v of v1 -> build v1 d1)
        //              v
        //              (case d -# 1# of d2 -> case 2# *# v of t -> case t +# 1# of v2 -> build v2 d2)
        let left_thunk = case(
            prim("-#", vec![var("d"), Core::Lit(Lit::Int(1))]),
            "d1",
            case(
                prim("*#", vec![Core::Lit(Lit::Int(2)), var("v")]),
                "v1",
                app(app(var("Test.build"), var("v1")), var("d1")),
            ),
        );
        let right_thunk = case(
            prim("-#", vec![var("d"), Core::Lit(Lit::Int(1))]),
            "d2",
            case(
                prim("*#", vec![Core::Lit(Lit::Int(2)), var("v")]),
                "t",
                case(
                    prim("+#", vec![var("t"), Core::Lit(Lit::Int(1))]),
                    "v2",
                    app(app(var("Test.build"), var("v2")), var("d2")),
                ),
            ),
        );
        let build_body = Core::Lam(
            "v".into(),
            Box::new(Core::Lam(
                "d".into(),
                Box::new(case(
                    prim("==#", vec![var("d"), Core::Lit(Lit::Int(0))]),
                    "eq",
                    Core::Case(
                        Box::new(var("eq")),
                        "cb".into(),
                        vec![
                            Alt::Lit(
                                Lit::Int(1),
                                Core::Con("Test.Node".into(), vec![var("Test.Leaf"), var("v"), var("Test.Leaf")]),
                            ),
                            Alt::Default(Core::Con(
                                "Test.Node".into(),
                                vec![left_thunk, var("v"), right_thunk],
                            )),
                        ],
                    ),
                )),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.Leaf".into(), body: Core::Con("Test.Leaf".into(), vec![]) },
            TopBind { name: "Test.build".into(), body: build_body },
        ];
        let numeric = NumericParams {
            params: [("Test.build".to_string(), vec![NUM_INT, NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            ..Default::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[1].worker.as_ref().expect("Test.build should get a worker");
        assert_eq!(raw, &vec![true, true], "both v and d should be unboxed");

        fn collect_thunks<'a>(e: &'a SExpr, out: &mut Vec<&'a SClosure>) {
            match e {
                SExpr::Let(bs, b) => {
                    for (_, bind) in bs {
                        if let SBind::Closure(cl) = bind {
                            out.push(cl);
                        }
                    }
                    collect_thunks(b, out);
                }
                SExpr::Case(s, _, alts) => {
                    collect_thunks(s, out);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => collect_thunks(b, out),
                        }
                    }
                }
                SExpr::Join(_, _, c, b) => {
                    collect_thunks(c, out);
                    collect_thunks(b, out);
                }
                _ => {}
            }
        }
        let mut thunks = Vec::new();
        collect_thunks(&worker.body, &mut thunks);
        assert_eq!(thunks.len(), 2, "expected 2 recursive child thunks");
        for th in thunks {
            assert_eq!(th.arity, 0);
            assert_eq!(th.raw_captures, 2, "child thunk should capture both v# and d# raw");
            assert_eq!(th.captures.len(), 2, "child thunk should have no boxed captures");
            assert_eq!(th.raw_free.len(), 2);
            assert!(!th.uses_closure, "raw-only child thunk should not save slot 0");
        }
    }

    #[test]
    fn pair_returns_unboxes_monomorphic_pair_field_and_guards_non_unpacking_calls() {
        let eval_body = Core::Lam(
            "e".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(var("e")),
                    "eb".into(),
                    vec![
                        Alt::Con(
                            "Test.Lit".into(),
                            vec!["n".into()],
                            case(
                                var("n"),
                                "r",
                                Core::Con("Builtin.(,)".into(), vec![var("r"), var("s")]),
                            ),
                        ),
                        Alt::Con(
                            "Test.Add".into(),
                            vec!["a".into(), "b".into()],
                            Core::Case(
                                Box::new(app(app(var("Test.eval"), var("a")), var("s"))),
                                "p1".into(),
                                vec![Alt::Con(
                                    "Builtin.(,)".into(),
                                    vec!["v1".into(), "s1".into()],
                                    Core::Case(
                                        Box::new(app(app(var("Test.eval"), var("b")), var("s1"))),
                                        "p2".into(),
                                        vec![Alt::Con(
                                            "Builtin.(,)".into(),
                                            vec!["v2".into(), "s2".into()],
                                            case(
                                                prim("+#", vec![var("v1"), var("v2")]),
                                                "r2",
                                                Core::Con("Builtin.(,)".into(), vec![var("r2"), var("s2")]),
                                            ),
                                        )],
                                    ),
                                )],
                            ),
                        ),
                    ],
                )),
            )),
        );
        let run_body = Core::Lam(
            "e".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(app(app(var("Test.eval"), var("e")), var("s"))),
                    "pm".into(),
                    vec![Alt::Con(
                        "Builtin.(,)".into(),
                        vec!["v".into(), "st".into()],
                        prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))]),
                    )],
                )),
            )),
        );
        let escape_body = Core::Lam(
            "e".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(app(app(var("Test.eval"), var("e")), var("s"))),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.eval".into(), body: eval_body },
            TopBind { name: "Test.run".into(), body: run_body },
            TopBind { name: "Test.escape".into(), body: escape_body },
        ];
        let numeric = NumericParams {
            params: [("Test.eval".to_string(), vec![0, 0])].into_iter().collect(),
            results: HashMap::default(),
            monomorphic_ret: ["Test.eval".to_string()].into_iter().collect(),
            strict_cons: HashMap::default(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, raw) = prog.globals[0].worker.as_ref().expect("Test.eval should get PairRet worker");
        assert_eq!(raw, &vec![false, false]);
        assert_eq!(worker.ret_tuple, Some(vec![true, false]), "field 0 should be returned raw, field 1 boxed");
        match &prog.globals[1].closure.body {
            SExpr::Case(scrut, bslot, alts) => {
                assert!(matches!(scrut.as_ref(), SExpr::CallWorker(0, _)), "expected CallWorker in run: {scrut:?}");
                assert_eq!(*bslot, UNUSED_SLOT);
                match &alts[..] {
                    [SAlt::Con(con, slots, _)] => {
                        assert_eq!(con, "Builtin.(,)");
                        assert_eq!(slots.len(), 2);
                        assert!(slots[0] & RAW != 0, "unpacked field 0 should be raw: {:x}", slots[0]);
                        assert_eq!(slots[1], UNUSED_SLOT);
                    }
                    other => panic!("expected single Con alt, got {other:?}"),
                }
            }
            other => panic!("expected Case(CallWorker) in run, got {other:?}"),
        }
        assert!(
            matches!(&prog.globals[2].closure.body, SExpr::App(Atom::Global(0), _)),
            "boxed closure of escape must call boxed App, got {:?}",
            prog.globals[2].closure.body
        );
    }

    #[test]
    fn pair_returns_unboxes_recursive_double_pair_through_default_case_shell_and_strict_con() {
        // go xs = case xs of
        //   [] -> (0.0##, 0.0##)
        //   x:rest -> case go rest as pb of
        //     _ -> case pb of
        //       (ax, ay) -> case x of
        //         P px py -> case ax +## px of ax' -> case ay +## py of ay' -> (ax', ay')
        let go_body = Core::Lam(
            "xs".into(),
            Box::new(Core::Case(
                Box::new(var("xs")),
                "xsb".into(),
                vec![
                    Alt::Con(
                        "Builtin.[]".into(),
                        vec![],
                        Core::Con("Builtin.(,)".into(), vec![Core::Lit(Lit::Double(0.0)), Core::Lit(Lit::Double(0.0))]),
                    ),
                    Alt::Con(
                        "Builtin.:".into(),
                        vec!["x".into(), "rest".into()],
                        Core::Case(
                            Box::new(app(var("Test.go"), var("rest"))),
                            "pb".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(var("pb")),
                                "pb2".into(),
                                vec![Alt::Con(
                                    "Builtin.(,)".into(),
                                    vec!["ax".into(), "ay".into()],
                                    Core::Case(
                                        Box::new(var("x")),
                                        "xb".into(),
                                        vec![Alt::Con(
                                            "Test.P".into(),
                                            vec!["px".into(), "py".into()],
                                            case(
                                                prim("+##", vec![var("ax"), var("px")]),
                                                "ax'",
                                                case(
                                                    prim("+##", vec![var("ay"), var("py")]),
                                                    "ay'",
                                                    Core::Con("Builtin.(,)".into(), vec![var("ax'"), var("ay'")]),
                                                ),
                                            ),
                                        )],
                                    ),
                                )],
                            ))],
                        ),
                    ),
                ],
            )),
        );
        let binds = vec![TopBind { name: "Test.go".into(), body: go_body }];
        let numeric = NumericParams {
            params: [("Test.P".to_string(), vec![NUM_DOUBLE, NUM_DOUBLE])].into_iter().collect(),
            results: HashMap::default(),
            monomorphic_ret: crate::fx::FxHashSet::default(),
            strict_cons: [("Test.P".to_string(), vec![true, true])].into_iter().collect(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _raw) = prog.globals[0].worker.as_ref().expect("Test.go should get raw Double TupleRet worker");
        assert_eq!(
            worker.ret_tuple,
            Some(vec![true, true]),
            "both Double pair fields should be returned raw even without monomorphic_ret and through 1-alt default shell"
        );
    }

    #[test]
    fn pair_returns_unboxes_two_field_unboxed_con_and_handles_join_points() {
        // `Test.iter s = let j = \c n -> Iter c n in case s of 0 -> j 'a' 1; _ -> j 'b' 2`
        // `Test.use s = case Test.iter s of Iter c n -> ord# c +# n`
        let j_rhs = Core::Lam(
            "c".into(),
            Box::new(Core::Lam(
                "n".into(),
                Box::new(Core::Con("Test.Iter".into(), vec![var("c"), var("n")])),
            )),
        );
        let iter_body = Core::Lam(
            "s".into(),
            Box::new(Core::Let(
                vec![("j".into(), j_rhs)],
                Box::new(Core::Case(
                    Box::new(var("s")),
                    "sb".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), app(app(var("j"), Core::Lit(Lit::Char('a'))), Core::Lit(Lit::Int(1)))),
                        Alt::Default(app(app(var("j"), Core::Lit(Lit::Char('b'))), Core::Lit(Lit::Int(2)))),
                    ],
                )),
            )),
        );
        let use_body = Core::Lam(
            "s".into(),
            Box::new(Core::Case(
                Box::new(app(var("Test.iter"), var("s"))),
                "ib".into(),
                vec![Alt::Con(
                    "Test.Iter".into(),
                    vec!["c".into(), "n".into()],
                    prim("+#", vec![prim("ord#", vec![var("c")]), var("n")]),
                )],
            )),
        );
        let binds = vec![
            TopBind { name: "Test.iter".into(), body: iter_body },
            TopBind { name: "Test.use".into(), body: use_body },
        ];
        let numeric = NumericParams {
            params: [("Test.Iter".to_string(), vec![NUM_CHAR, NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            monomorphic_ret: crate::fx::FxHashSet::default(),
            strict_cons: [("Test.Iter".to_string(), vec![true, true])].into_iter().collect(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _) = prog.globals[0].worker.as_ref().expect("Test.iter should get TupleRet worker");
        assert_eq!(
            worker.ret_tuple,
            Some(vec![true, true]),
            "2-field UnboxedCon Iter !Char !Int through a join point should return both fields raw in registers"
        );
    }

    #[test]
    fn tuple_returns_unboxes_3_and_4_field_products() {
        // Test.step x s = case x of 0 -> Triple 1 2.0 s; _ -> Triple 3 4.0 s
        // Test.use x s = case Test.step x s of Triple a b c -> (a +# 1, b +## 1.0, c)
        let step_body = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "xb".into(),
                    vec![
                        Alt::Lit(
                            Lit::Int(0),
                            Core::Con(
                                "Test.Triple".into(),
                                vec![Core::Lit(Lit::Int(1)), Core::Lit(Lit::Double(2.0)), var("s")],
                            ),
                        ),
                        Alt::Default(Core::Con(
                            "Test.Triple".into(),
                            vec![Core::Lit(Lit::Int(3)), Core::Lit(Lit::Double(4.0)), var("s")],
                        )),
                    ],
                )),
            )),
        );
        let use_body = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(app(app(var("Test.step"), var("x")), var("s"))),
                    "tb".into(),
                    vec![Alt::Con(
                        "Test.Triple".into(),
                        vec!["a".into(), "b".into(), "c".into()],
                        case(
                            prim("+#", vec![var("a"), Core::Lit(Lit::Int(1))]),
                            "a1",
                            case(
                                prim("+##", vec![var("b"), Core::Lit(Lit::Double(1.0))]),
                                "b1",
                                Core::Con("Builtin.(,,)".into(), vec![var("a1"), var("b1"), var("c")]),
                            ),
                        ),
                    )],
                )),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.step".into(), body: step_body },
            TopBind { name: "Test.use".into(), body: use_body },
        ];
        let numeric = NumericParams {
            params: HashMap::default(),
            results: HashMap::default(),
            monomorphic_ret: ["Test.step".to_string()].into_iter().collect(),
            strict_cons: HashMap::default(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        };
        let prog = Lowering::program(&binds, &numeric);
        let (worker, _) = prog.globals[0].worker.as_ref().expect("Test.step should get 3-field TupleRet worker");
        assert_eq!(
            worker.ret_tuple,
            Some(vec![true, true, false]),
            "3-field product should return raw Int#, raw Double#, boxed ptr in registers"
        );
        match &prog.globals[1].closure.body {
            SExpr::Case(scrut, bslot, alts) => {
                assert!(matches!(scrut.as_ref(), SExpr::CallWorker(0, _)));
                assert_eq!(*bslot, UNUSED_SLOT);
                match &alts[..] {
                    [SAlt::Con(con, slots, _)] => {
                        assert_eq!(con, "Test.Triple");
                        assert_eq!(slots.len(), 3);
                        assert!(slots[0] & RAW != 0 && slots[0] & RAW_DOUBLE == 0);
                        assert!(slots[1] & RAW != 0 && slots[1] & RAW_DOUBLE != 0);
                        assert!(slots[2] & RAW == 0 && slots[2] != UNUSED_SLOT);
                    }
                    other => panic!("expected 3-field Con alt, got {other:?}"),
                }
            }
            other => panic!("expected Case(CallWorker), got {other:?}"),
        }
    }

    #[test]
    fn con_join_point_fuses_case_of_case_constructor_without_allocating_con() {
        // `Test.f x = case (case x of 0 -> Iter 'a' 1; _ -> Iter 'b' 2) of Iter c n -> ord# c +# n`
        let inner = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Con("Test.Iter".into(), vec![Core::Lit(Lit::Char('a')), Core::Lit(Lit::Int(1))])),
                Alt::Default(Core::Con("Test.Iter".into(), vec![Core::Lit(Lit::Char('b')), Core::Lit(Lit::Int(2))])),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "ib".into(),
            vec![Alt::Con(
                "Test.Iter".into(),
                vec!["c".into(), "n".into()],
                prim("+#", vec![prim("ord#", vec![var("c")]), var("n")]),
            )],
        );
        let binds = vec![TopBind { name: "Test.f".into(), body: Core::Lam("x".into(), Box::new(outer)) }];
        let numeric = NumericParams {
            params: [("Test.Iter".to_string(), vec![NUM_CHAR, NUM_INT])].into_iter().collect(),
            results: HashMap::default(),
            monomorphic_ret: crate::fx::FxHashSet::default(),
            strict_cons: [("Test.Iter".to_string(), vec![true, true])].into_iter().collect(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        };
        let prog = Lowering::program(&binds, &numeric);
        fn has_con(e: &SExpr, target: &str) -> bool {
            match e {
                SExpr::Con(c, _) => c == target,
                SExpr::Let(bs, body) => {
                    bs.iter().any(|(_, b)| matches!(b, SBind::Con(c, _) if c == target)) || has_con(body, target)
                }
                SExpr::Case(s, _, alts) => {
                    has_con(s, target)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_con(b, target),
                        })
                }
                SExpr::Join(_, _, rhs, body) => has_con(rhs, target) || has_con(body, target),
                _ => false,
            }
        }
        assert!(
            !has_con(&prog.globals[0].closure.body, "Test.Iter"),
            "con_join_point should eliminate Test.Iter allocation in Case-of-Case, got: {:?}",
            prog.globals[0].closure.body
        );
    }

    #[test]
    fn infer_numeric_params_recovers_unannotated_helper_worker_and_raw_return() {
        // Non-escaping unannotated helper `Test.add1 x = x +# 1#` called with Int# by `Test.main`.
        let binds = vec![
            TopBind {
                name: "Test.add1".into(),
                body: Core::Lam("x".into(), Box::new(prim("+#", vec![var("x"), Core::Lit(Lit::Int(1))]))),
            },
            TopBind {
                name: "Test.main".into(),
                body: Core::Lam("y".into(), Box::new(app(var("Test.add1"), Core::Lit(Lit::Int(41))))),
            },
        ];
        let prog = Lowering::program(&binds, &NumericParams::default());
        let (worker, raw_params) = prog.globals[0]
            .worker
            .as_ref()
            .expect("unannotated non-escaping Int# helper should get raw worker via infer_numeric_params");
        assert_eq!(raw_params, &vec![true]);
        assert!(worker.ret_raw, "unannotated helper returning +# should return raw");
    }

    #[test]
    fn con_join_point_evaluates_head_strict_field_without_thunk() {
        // `Test.f x y = case (case x of 1 -> Just (y +# 1#); _ -> Nothing) of Just a -> a +# 2#; Nothing -> 0#`
        // `Just` is a polymorphic lazy constructor, yet the `Just a` join point is head-strict in `a`.
        // `con_join_point` must force `y +# 1#` eagerly before jumping rather than allocating a thunk.
        let inner = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Con("Data.Maybe.Just".into(), vec![prim("+#", vec![var("y"), Core::Lit(Lit::Int(1))])]),
                ),
                Alt::Default(Core::Con("Data.Maybe.Nothing".into(), vec![])),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "r".into(),
            vec![
                Alt::Con("Data.Maybe.Just".into(), vec!["a".into()], prim("+#", vec![var("a"), Core::Lit(Lit::Int(2))])),
                Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
            ],
        );
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam("x".into(), Box::new(Core::Lam("y".into(), Box::new(outer)))),
        }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        fn has_thunk(e: &SExpr) -> bool {
            match e {
                SExpr::Let(bs, body) => {
                    bs.iter().any(|(_, b)| matches!(b, SBind::Closure(c) if c.arity == 0)) || has_thunk(body)
                }
                SExpr::Case(s, _, alts) => {
                    has_thunk(s)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_thunk(b),
                        })
                }
                SExpr::Join(_, _, rhs, body) => has_thunk(rhs) || has_thunk(body),
                _ => false,
            }
        }
        assert!(
            !has_thunk(&prog.globals[0].closure.body),
            "head-strict field of Just should be evaluated before join jump without thunk allocation, got: {:?}",
            prog.globals[0].closure.body
        );
    }

    #[test]
    fn con_join_point_matches_nullary_con_var_without_fallback() {
        // Nullary constructors in Core are represented as `Core::Var("Data.Maybe.Nothing")`.
        // `con_join_point` must route them directly to the `Nothing` join point with no `j_fb`.
        let inner = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Con("Data.Maybe.Just".into(), vec![prim("+#", vec![var("y"), Core::Lit(Lit::Int(1))])]),
                ),
                Alt::Default(var("Data.Maybe.Nothing")),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "r".into(),
            vec![
                Alt::Con("Data.Maybe.Just".into(), vec!["a".into()], prim("+#", vec![var("a"), Core::Lit(Lit::Int(2))])),
                Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
            ],
        );
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam("x".into(), Box::new(Core::Lam("y".into(), Box::new(outer)))),
        }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        fn count_joins_and_fb(e: &SExpr, joins: &mut usize, has_fb_case: &mut bool) {
            match e {
                SExpr::Join(_, params, rhs, body) => {
                    *joins += 1;
                    if !params.is_empty() && matches!(rhs.as_ref(), SExpr::Case(s, _, _) if matches!(s.as_ref(), SExpr::Atom(Atom::Slot(_)))) {
                        *has_fb_case = true;
                    }
                    count_joins_and_fb(rhs, joins, has_fb_case);
                    count_joins_and_fb(body, joins, has_fb_case);
                }
                SExpr::Case(s, _, alts) => {
                    count_joins_and_fb(s, joins, has_fb_case);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                count_joins_and_fb(b, joins, has_fb_case);
                            }
                        }
                    }
                }
                SExpr::Let(_, body) => count_joins_and_fb(body, joins, has_fb_case),
                _ => {}
            }
        }
        let (mut joins, mut has_fb_case) = (0, false);
        count_joins_and_fb(&prog.globals[0].closure.body, &mut joins, &mut has_fb_case);
        assert_eq!(
            joins, 2,
            "expected only Just and Nothing joins (no j_fb), got {joins}: {:?}",
            prog.globals[0].closure.body
        );
        assert!(
            !has_fb_case,
            "nullary Core::Var(Nothing) should jump directly to Nothing join without fallback dispatch, got: {:?}",
            prog.globals[0].closure.body
        );
    }

    #[test]
    fn con_join_point_does_not_capture_sibling_var_for_let_field() {
        // Regression test: `Pair (let y = 10# in y +# 1#) y` inside a case-of-case where `Pair a b`
        // is head-strict in `a`. Eagerly forcing the `Core::Let` field would let `Lowering::strict`
        // float `let y = 10#` over the sibling jump argument `y` and capture it.
        let inner = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Con(
                        "Test.Pair".into(),
                        vec![
                            Core::Let(
                                vec![("y".into(), Core::Lit(Lit::Int(10)))],
                                Box::new(prim("+#", vec![var("y"), Core::Lit(Lit::Int(1))])),
                            ),
                            var("y"),
                        ],
                    ),
                ),
                Alt::Default(Core::Con(
                    "Test.Pair".into(),
                    vec![Core::Lit(Lit::Int(0)), Core::Lit(Lit::Int(0))],
                )),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "r".into(),
            vec![Alt::Con(
                "Test.Pair".into(),
                vec!["a".into(), "b".into()],
                prim("+#", vec![var("a"), var("b")]),
            )],
        );
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam("x".into(), Box::new(Core::Lam("y".into(), Box::new(outer)))),
        }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        // The `1#` branch must NOT float `let y = 10` over the `Jump` so `y` stays bound to param slot 2
        // (slot 0 = self, slot 1 = x, slot 2 = y).
        fn jump_uses_slot2(e: &SExpr) -> bool {
            match e {
                SExpr::Jump(_, args) => args.iter().any(|a| matches!(a, Atom::Slot(2))),
                SExpr::Join(_, _, rhs, body) => jump_uses_slot2(rhs) || jump_uses_slot2(body),
                SExpr::Case(s, _, alts) => {
                    jump_uses_slot2(s)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => jump_uses_slot2(b),
                        })
                }
                SExpr::Let(_, body) => jump_uses_slot2(body),
                _ => false,
            }
        }
        assert!(
            jump_uses_slot2(&prog.globals[0].closure.body),
            "sibling parameter y (slot 2) must not be captured by inner let y = 10, got: {:?}",
            prog.globals[0].closure.body
        );
    }

    #[test]
    fn con_join_point_respects_enclosing_shadowed_nullary_con_var() {
        // When an enclosing lambda parameter shadows `"Data.Maybe.Nothing"`, `con_join_point`
        // must NOT route `Core::Var("Data.Maybe.Nothing")` directly to the `Nothing` join point.
        let inner = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Con("Data.Maybe.Just".into(), vec![var("y")]),
                ),
                Alt::Default(var("Data.Maybe.Nothing")),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "r".into(),
            vec![
                Alt::Con("Data.Maybe.Just".into(), vec!["a".into()], prim("+#", vec![var("a"), Core::Lit(Lit::Int(2))])),
                Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
            ],
        );
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam(
                "Data.Maybe.Nothing".into(),
                Box::new(Core::Lam("x".into(), Box::new(Core::Lam("y".into(), Box::new(outer))))),
            ),
        }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        fn count_joins(e: &SExpr) -> usize {
            match e {
                SExpr::Join(_, _, rhs, body) => 1 + count_joins(rhs) + count_joins(body),
                SExpr::Case(s, _, alts) => {
                    count_joins(s)
                        + alts
                            .iter()
                            .map(|a| match a {
                                SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => count_joins(b),
                            })
                            .sum::<usize>()
                }
                SExpr::Let(_, body) => count_joins(body),
                _ => 0,
            }
        }
        // With `Data.Maybe.Nothing` shadowed by an enclosing lambda, fallback join `j_fb` MUST be emitted (3 joins).
        assert_eq!(
            count_joins(&prog.globals[0].closure.body),
            3,
            "shadowed nullary con var must fall back to j_fb (3 joins), got: {:?}",
            prog.globals[0].closure.body
        );
    }

    #[test]
    fn raw_uses_follows_nested_bang_case_binders() {
        let w = Workers::default();
        let unboxed = UnboxedCons::default();
        let mut whnf = crate::fx::FxHashSet::default();
        whnf.insert("x".into());

        // Nested bang-pattern aliasing: `case x of b1 -> case b1 of b2 -> b2 +## 1.0`
        let ok_expr = Core::Case(
            Box::new(var("x")),
            "b1".into(),
            vec![Alt::Default(Core::Case(
                Box::new(var("b1")),
                "b2".into(),
                vec![Alt::Default(prim("+##", vec![var("b2"), Core::Lit(Lit::Double(1.0))]))],
            ))],
        );
        assert!(raw_uses(&ok_expr, "x", &w, &w, &unboxed, &mut whnf));
        assert!(numeric_use(&ok_expr, "x", &unboxed));

        // Escaping aliased binder `b1` to an unknown function must be rejected.
        let bad_expr = Core::Case(
            Box::new(var("x")),
            "b1".into(),
            vec![Alt::Default(Core::App(Box::new(var("unknown")), Box::new(var("b1"))))],
        );
        assert!(!raw_uses(&bad_expr, "x", &w, &w, &unboxed, &mut whnf));

        // Shadowing `b1` while `x` is still live must still check `x`.
        let shadow_bad = Core::Case(
            Box::new(var("x")),
            "b1".into(),
            vec![Alt::Default(Core::Lam(
                "b1".into(),
                Box::new(Core::App(Box::new(var("unknown")), Box::new(var("x")))),
            ))],
        );
        assert!(!raw_uses(&shadow_bad, "x", &w, &w, &unboxed, &mut whnf));

        // Fused `readDoubleArray#` with `case v of v' -> v' +## 2.0` must bind `v` raw.
        let read_case = Core::Case(
            Box::new(prim(
                "readDoubleArray#",
                vec![var("arr"), Core::Lit(Lit::Int(0)), var("s")],
            )),
            "r".into(),
            vec![Alt::Con(
                "Builtin.(,)".into(),
                vec!["s1".into(), "v".into()],
                Core::Case(
                    Box::new(var("v")),
                    "v_bang".into(),
                    vec![Alt::Default(prim(
                        "+##",
                        vec![var("v_bang"), Core::Lit(Lit::Double(2.0))],
                    ))],
                ),
            )],
        );
        let binds = vec![TopBind {
            name: "Test.readAdd".into(),
            body: Core::Lam("arr".into(), Box::new(Core::Lam("s".into(), Box::new(read_case)))),
        }];
        let prog = Lowering::program(&binds, &NumericParams::default());
        let SExpr::Case(_, _, alts) = &prog.globals[0].closure.body else {
            panic!("expected outer Case");
        };
        let SAlt::Con(_, fields, _) = &alts[0] else {
            panic!("expected Con alt");
        };
        assert_ne!(
            fields[1] & (RAW | RAW_DOUBLE),
            0,
            "readDoubleArray# value aliased by bang-pattern case must be bound RAW_DOUBLE, got {:?}",
            fields[1]
        );
    }

    #[test]
    fn bang_pattern_double_param_and_transcendental_prim_get_raw_worker() {
        // Helper `go n wr wi` called with `cosDouble#` and `sinDouble#`, with bang-pattern
        // `case wr of wr' -> case wi of wi' -> ...` inside its body.
        let go_body = Core::Lam(
            "n".into(),
            Box::new(Core::Lam(
                "wr".into(),
                Box::new(Core::Lam(
                    "wi".into(),
                    Box::new(Core::Case(
                        Box::new(var("wr")),
                        "wr_b".into(),
                        vec![Alt::Default(Core::Case(
                            Box::new(var("wi")),
                            "wi_b".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(var("n")),
                                "n_b".into(),
                                vec![
                                    Alt::Lit(
                                        Lit::Int(0),
                                        prim("+##", vec![var("wr_b"), var("wi_b")]),
                                    ),
                                    Alt::Default(Core::App(
                                        Box::new(Core::App(
                                            Box::new(Core::App(
                                                Box::new(var("Test.go")),
                                                Box::new(prim("-#", vec![var("n_b"), Core::Lit(Lit::Int(1))])),
                                            )),
                                            Box::new(prim("*##", vec![var("wr_b"), var("wi_b")])),
                                        )),
                                        Box::new(prim("+##", vec![var("wi_b"), Core::Lit(Lit::Double(1.0))])),
                                    )),
                                ],
                            ))],
                        ))],
                    )),
                )),
            )),
        );
        let caller_body = Core::Lam(
            "a".into(),
            Box::new(Core::App(
                Box::new(Core::App(
                    Box::new(Core::App(
                        Box::new(var("Test.go")),
                        Box::new(Core::Lit(Lit::Int(10))),
                    )),
                    Box::new(prim("cosDouble#", vec![var("a")])),
                )),
                Box::new(prim("sinDouble#", vec![var("a")])),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.go".into(), body: go_body },
            TopBind { name: "Test.caller".into(), body: caller_body },
        ];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.caller".into(), vec![NUM_DOUBLE]);
        let prog = Lowering::program(&binds, &numeric);
        let go_global = prog.globals.iter().find(|g| g.name == "Test.go").unwrap();
        let (_, raw_flags) = go_global
            .worker
            .as_ref()
            .expect("Test.go should get a raw worker for bang-patterned n, wr, wi");
        assert_eq!(
            raw_flags,
            &vec![true, true, true],
            "all three params (Int, cosDouble#, sinDouble#) should be raw"
        );
    }

    #[test]
    fn int_to_integer_preserves_raw_int_arg_without_box_raw() {
        // f x = intToInteger (x +# 1#)
        let binds = vec![TopBind {
            name: "Test.f".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(prim(
                    "intToInteger",
                    vec![prim("+#", vec![var("x"), Core::Lit(Lit::Int(1))])],
                )),
            ),
        }];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.f".into(), vec![NUM_INT]);
        let prog = Lowering::program(&binds, &numeric);
        let f = prog.globals.iter().find(|g| g.name == "Test.f").unwrap();
        let (w_closure, _) = f.worker.as_ref().expect("Test.f should have a raw worker");
        fn has_box_raw(e: &SExpr) -> bool {
            match e {
                SExpr::Let(bs, b) => bs.iter().any(|(_, sb)| matches!(sb, SBind::BoxRaw(_))) || has_box_raw(b),
                SExpr::Case(s, _, alts) => {
                    has_box_raw(s)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_box_raw(b),
                        })
                }
                _ => false,
            }
        }
        fn has_raw_int_to_integer(e: &SExpr) -> bool {
            match e {
                SExpr::Prim(name, args) if name == "intToInteger" => {
                    matches!(args.as_slice(), [Atom::Slot(s)] if s & RAW != 0)
                }
                SExpr::Let(_, b) => has_raw_int_to_integer(b),
                SExpr::Case(_, _, alts) => alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => has_raw_int_to_integer(b),
                }),
                _ => false,
            }
        }
        assert!(
            !has_box_raw(&w_closure.body),
            "intToInteger on raw Int# must not emit SBind::BoxRaw: {:?}",
            w_closure.body
        );
        assert!(
            has_raw_int_to_integer(&w_closure.body),
            "intToInteger should receive raw slot directly: {:?}",
            w_closure.body
        );
    }

    #[test]
    fn sum_returns_unboxes_either_maybe_and_skips_nullary_enums() {
        let maybe_fn = TopBind {
            name: "Test.mb".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "bx".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                        Alt::Default(Core::Con(
                            "Data.Maybe.Just".into(),
                            vec![prim("+#", vec![var("bx"), Core::Lit(Lit::Int(1))])],
                        )),
                    ],
                )),
            ),
        };
        let bool_fn = TopBind {
            name: "Test.isZero".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "bx".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Builtin.True".into(), vec![])),
                        Alt::Default(Core::Con("Builtin.False".into(), vec![])),
                    ],
                )),
            ),
        };
        let caller = TopBind {
            name: "Test.use".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.mb"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con(
                            "Data.Maybe.Just".into(),
                            vec!["v".into()],
                            prim("+#", vec![var("v"), Core::Lit(Lit::Int(10))]),
                        ),
                    ],
                )),
            ),
        };
        let bool_caller = TopBind {
            name: "Test.useBool".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.isZero"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Builtin.True".into(), vec![], Core::Lit(Lit::Int(1))),
                        Alt::Con("Builtin.False".into(), vec![], Core::Lit(Lit::Int(0))),
                    ],
                )),
            ),
        };
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.mb".into(), vec![NUM_INT]);
        numeric.params.insert("Test.isZero".into(), vec![NUM_INT]);
        numeric.params.insert("Test.use".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useBool".into(), vec![NUM_INT]);
        let prog = Lowering::program(&[maybe_fn, bool_fn, caller, bool_caller], &numeric);

        let mb = prog.globals.iter().find(|g| g.name == "Test.mb").unwrap();
        let (mb_w, _) = mb.worker.as_ref().expect("Test.mb should get SumRet worker");
        assert_eq!(
            mb_w.ret_sum,
            Some(vec![vec![true], vec![]]),
            "Just (raw Int#) + Nothing should have ret_sum [[true], []], got {:?}",
            mb_w.ret_sum
        );

        let is_zero = prog.globals.iter().find(|g| g.name == "Test.isZero").unwrap();
        if let Some((bw, _)) = &is_zero.worker {
            assert_eq!(bw.ret_sum, None, "Pure nullary enum Bool must not get ret_sum");
        }

        let use_fn = prog.globals.iter().find(|g| g.name == "Test.use").unwrap();
        let (use_w, _) = use_fn.worker.as_ref().expect("Test.use should have worker");
        let mut inner = &use_w.body;
        while let SExpr::Case(s, _, alts) = inner {
            if matches!(s.as_ref(), SExpr::CallWorker(0, _)) {
                break;
            }
            if let [SAlt::Default(b)] = alts.as_slice() {
                inner = b;
            } else {
                break;
            }
        }
        match inner {
            SExpr::Case(scrut, _, alts) => {
                assert!(matches!(scrut.as_ref(), SExpr::CallWorker(0, _)), "expected CallWorker(0), got {scrut:?}");
                assert!(
                    alts.iter().any(|a| matches!(a, SAlt::SumTag(0, slots, _) if slots.len() == 1 && slots[0] & RAW != 0)),
                    "expected SumTag(0) with raw slot, got {alts:?}"
                );
                assert!(
                    alts.iter().any(|a| matches!(a, SAlt::SumTag(1, slots, _) if slots.is_empty())),
                    "expected SumTag(1) with 0 slots, got {alts:?}"
                );
            }
            other => panic!("expected Case(CallWorker, SumTag), got {other:?}"),
        }
    }

    #[test]
    fn sum_returns_flattens_nested_pair_and_static_caf_and_mutual_recursion() {
        let caf_err = TopBind {
            name: "Test.parseA%cf1".into(),
            body: Core::Con("Either.Left".into(), vec![Core::Lit(Lit::Str("err".into()))]),
        };
        let parse_a = TopBind {
            name: "Test.parseA".into(),
            body: Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(var("s")),
                    "bs".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), var("Test.parseA%cf1")),
                        Alt::Lit(Lit::Int(1), app(var("Test.parseB"), var("bs"))),
                        Alt::Default(Core::Con(
                            "Either.Right".into(),
                            vec![Core::Con("Builtin.(,)".into(), vec![var("bs"), var("bs")])],
                        )),
                    ],
                )),
            ),
        };
        let parse_b = TopBind {
            name: "Test.parseB".into(),
            body: Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.parseA"), var("s"))),
                    "res".into(),
                    vec![
                        Alt::Con("Either.Left".into(), vec!["e".into()], Core::Con("Either.Left".into(), vec![var("e")])),
                        Alt::Con(
                            "Either.Right".into(),
                            vec!["p".into()],
                            Core::Case(
                                Box::new(var("p")),
                                "bp".into(),
                                vec![Alt::Con(
                                    "Builtin.(,)".into(),
                                    vec!["v".into(), "rest".into()],
                                    Core::Con(
                                        "Either.Right".into(),
                                        vec![Core::Con("Builtin.(,)".into(), vec![var("v"), var("rest")])],
                                    ),
                                )],
                            ),
                        ),
                    ],
                )),
            ),
        };
        let escaper = TopBind {
            name: "Test.escape".into(),
            body: Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(var("s")),
                    "bs".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), var("Test.parseA%cf1")),
                        Alt::Default(Core::Con("Either.Right".into(), vec![var("bs")])),
                    ],
                )),
            ),
        };
        let escape_caller = TopBind {
            name: "Test.useEscape".into(),
            body: Core::Lam("s".into(), Box::new(app(var("Test.escape"), var("s")))),
        };
        let entry = TopBind {
            name: "Test.run".into(),
            body: Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.parseB"), var("s"))),
                    "r".into(),
                    vec![
                        Alt::Con("Either.Left".into(), vec!["e".into()], var("e")),
                        Alt::Con(
                            "Either.Right".into(),
                            vec!["p".into()],
                            Core::Case(
                                Box::new(var("p")),
                                "bp".into(),
                                vec![Alt::Con("Builtin.(,)".into(), vec!["v".into(), "_".into()], var("v"))],
                            ),
                        ),
                    ],
                )),
            ),
        };
        let prog = Lowering::program(
            &[caf_err, parse_a, parse_b, escaper, escape_caller, entry],
            &NumericParams::default(),
        );

        let pa = prog.globals.iter().find(|g| g.name == "Test.parseA").unwrap();
        let pb = prog.globals.iter().find(|g| g.name == "Test.parseB").unwrap();
        let (pa_w, _) = pa.worker.as_ref().expect("Test.parseA should get SumRet worker");
        let (pb_w, _) = pb.worker.as_ref().expect("Test.parseB should get SumRet worker");
        assert_eq!(
            pa_w.ret_sum,
            Some(vec![vec![false], vec![false, false]]),
            "parseA should flatten Right (v, rest) to 2 fields alongside Left 1 field"
        );
        assert_eq!(pb_w.ret_sum, pa_w.ret_sum, "mutually recursive parseA/parseB must share SumRet ABI");

        fn has_sum_ret(e: &SExpr, tag: u8, nfields: usize) -> bool {
            match e {
                SExpr::SumRet(t, args) => *t == tag && args.len() == nfields,
                SExpr::Let(_, b) => has_sum_ret(b, tag, nfields),
                SExpr::Case(_, _, alts) => alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                        has_sum_ret(b, tag, nfields)
                    }
                }),
                SExpr::Join(_, _, c, b) => has_sum_ret(c, tag, nfields) || has_sum_ret(b, tag, nfields),
                _ => false,
            }
        }
        assert!(
            has_sum_ret(&pa_w.body, 0, 1),
            "CAF exit Test.parseA%cf1 should lower to SumRet(0, [\"err\"]): {:?}",
            pa_w.body
        );
        assert!(
            has_sum_ret(&pa_w.body, 1, 2),
            "Right (bs, bs) should flatten to SumRet(1, [bs, bs]): {:?}",
            pa_w.body
        );

        let esc = prog.globals.iter().find(|g| g.name == "Test.escape").unwrap();
        assert!(
            esc.worker.as_ref().is_none_or(|(w, _)| w.ret_sum.is_none()),
            "escaping Test.escape with non-unpacking caller must NOT get ret_sum"
        );
    }

    #[test]
    fn sum_returns_flat_inner_unboxed_con_preserves_laziness() {
        // Soundness #1: `Just` is lazy, `Test.SP` has strict unboxed fields, and field 0 is
        // non-WHNF (`Core::Fail("boom")`). Flattening `Just (SP (error "boom") 1)` must NOT copy
        // `SP`'s `unboxed` field_kinds onto the flattened return; field 0 must stay boxed.
        let producer = TopBind {
            name: "Test.mk".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "bx".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                        Alt::Default(Core::Con(
                            "Data.Maybe.Just".into(),
                            vec![Core::Con(
                                "Test.SP".into(),
                                vec![Core::Fail("boom".into()), Core::Lit(Lit::Int(1))],
                            )],
                        )),
                    ],
                )),
            ),
        };
        let caller_ignore = TopBind {
            name: "Test.useTag".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.mk"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["_p".into()], Core::Lit(Lit::Int(42))),
                    ],
                )),
            ),
        };
        let caller_num = TopBind {
            name: "Test.useNum".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.mk"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con(
                            "Data.Maybe.Just".into(),
                            vec!["p".into()],
                            Core::Case(
                                Box::new(var("p")),
                                "bp".into(),
                                vec![Alt::Con(
                                    "Test.SP".into(),
                                    vec!["a".into(), "b".into()],
                                    prim("+#", vec![var("a"), var("b")]),
                                )],
                            ),
                        ),
                    ],
                )),
            ),
        };
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.mk".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useTag".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useNum".into(), vec![NUM_INT]);
        numeric.params.insert("Test.SP".into(), vec![NUM_INT, NUM_INT]);
        numeric.strict_cons.insert("Test.SP".into(), vec![true, true]);

        let prog = Lowering::program(&[producer, caller_ignore, caller_num], &numeric);
        let mk = prog.globals.iter().find(|g| g.name == "Test.mk").unwrap();
        let (mk_w, _) = mk.worker.as_ref().expect("Test.mk should get SumRet worker");
        assert_eq!(
            mk_w.ret_sum,
            Some(vec![vec![false, true], vec![]]),
            "flattened Just (SP (Fail boom) 1) must keep non-WHNF field 0 boxed and WHNF field 1 raw, got {:?}",
            mk_w.ret_sum
        );
    }

    #[test]
    fn sum_returns_caf_global_not_shadowed_by_worker_local() {
        // Soundness #2: a CAF references global `Test.g`, while a SumRet worker has a local
        // parameter also named `Test.g`. Neither field-kind inference nor lowering (both boxed
        // and unboxed-strict outer cons, and `ArgInnerCon::Caf`) may confuse the global with the
        // worker's local parameter.
        let global_g = TopBind {
            name: "Test.g".into(),
            body: prim("+#", vec![Core::Lit(Lit::Int(40)), Core::Lit(Lit::Int(2))]),
        };
        let caf_lazy = TopBind {
            name: "Test.cafLazy".into(),
            body: Core::Con("Data.Maybe.Just".into(), vec![var("Test.g")]),
        };
        let caf_pair = TopBind {
            name: "Test.cafPair".into(),
            body: Core::Con("Builtin.(,)".into(), vec![var("Test.g"), Core::Lit(Lit::Int(1))]),
        };
        let caf_strict = TopBind {
            name: "Test.cafStrict".into(),
            body: Core::Con("Test.SJust".into(), vec![var("Test.g")]),
        };
        let worker_lazy = TopBind {
            name: "Test.fLazy".into(),
            body: Core::Lam(
                "Test.g".into(),
                Box::new(Core::Case(
                    Box::new(var("Test.g")),
                    "bg".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), var("Test.cafLazy")),
                        Alt::Default(Core::Con("Data.Maybe.Nothing".into(), vec![])),
                    ],
                )),
            ),
        };
        let caller_lazy = TopBind {
            name: "Test.useLazy".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.fLazy"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            ),
        };
        let worker_pair = TopBind {
            name: "Test.fPair".into(),
            body: Core::Lam(
                "Test.g".into(),
                Box::new(Core::Case(
                    Box::new(var("Test.g")),
                    "bg".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Just".into(), vec![var("Test.cafPair")])),
                        Alt::Default(Core::Con("Data.Maybe.Nothing".into(), vec![])),
                    ],
                )),
            ),
        };
        let caller_pair = TopBind {
            name: "Test.usePair".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.fPair"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con(
                            "Data.Maybe.Just".into(),
                            vec!["p".into()],
                            Core::Case(
                                Box::new(var("p")),
                                "bp".into(),
                                vec![Alt::Con("Builtin.(,)".into(), vec!["a".into(), "b".into()], prim("+#", vec![var("a"), var("b")]))],
                            ),
                        ),
                    ],
                )),
            ),
        };
        let worker_strict = TopBind {
            name: "Test.fStrict".into(),
            body: Core::Lam(
                "Test.g".into(),
                Box::new(Core::Case(
                    Box::new(var("Test.g")),
                    "bg".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), var("Test.cafStrict")),
                        Alt::Default(Core::Con("Test.SNothing".into(), vec![])),
                    ],
                )),
            ),
        };
        let caller_strict = TopBind {
            name: "Test.useStrict".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.fStrict"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Test.SNothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Test.SJust".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            ),
        };

        let mut numeric = NumericParams::default();
        for name in ["Test.fLazy", "Test.useLazy", "Test.fPair", "Test.usePair", "Test.fStrict", "Test.useStrict"] {
            numeric.params.insert(name.into(), vec![NUM_INT]);
        }
        numeric.params.insert("Test.SJust".into(), vec![NUM_INT]);
        numeric.strict_cons.insert("Test.SJust".into(), vec![true]);

        let prog = Lowering::program(
            &[
                global_g,
                caf_lazy,
                caf_pair,
                caf_strict,
                worker_lazy,
                caller_lazy,
                worker_pair,
                caller_pair,
                worker_strict,
                caller_strict,
            ],
            &numeric,
        );
        let g_idx = prog.index["Test.g"];

        fn has_sum_ret_global(e: &SExpr, tag: u8, gi: u32) -> bool {
            match e {
                SExpr::SumRet(t, args) => *t == tag && args.iter().any(|a| matches!(a, Atom::Global(i) if *i == gi)),
                SExpr::Let(_, b) => has_sum_ret_global(b, tag, gi),
                SExpr::Case(_, _, alts) => alts.iter().any(|a| match a {
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                        has_sum_ret_global(b, tag, gi)
                    }
                }),
                SExpr::Join(_, _, c, b) => has_sum_ret_global(c, tag, gi) || has_sum_ret_global(b, tag, gi),
                _ => false,
            }
        }
        fn forces_global_into_raw(e: &SExpr, gi: u32) -> bool {
            match e {
                SExpr::Case(s, slot, alts) => {
                    (matches!(s.as_ref(), SExpr::Atom(Atom::Global(i)) if *i == gi) && *slot & RAW != 0)
                        || forces_global_into_raw(s, gi)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                forces_global_into_raw(b, gi)
                            }
                        })
                }
                SExpr::Let(_, b) => forces_global_into_raw(b, gi),
                SExpr::Join(_, _, c, b) => forces_global_into_raw(c, gi) || forces_global_into_raw(b, gi),
                _ => false,
            }
        }

        let fl = prog.globals.iter().find(|g| g.name == "Test.fLazy").unwrap();
        let (fl_w, _) = fl.worker.as_ref().expect("Test.fLazy should get SumRet worker");
        assert_eq!(
            fl_w.ret_sum,
            Some(vec![vec![false], vec![]]),
            "CAF global Test.g must not inherit WHNF/var_kind from shadowing local param Test.g"
        );
        assert!(
            has_sum_ret_global(&fl_w.body, 0, g_idx),
            "CAF exit must emit Atom::Global(Test.g), not local slot: {:?}",
            fl_w.body
        );

        let fp = prog.globals.iter().find(|g| g.name == "Test.fPair").unwrap();
        let (fp_w, _) = fp.worker.as_ref().expect("Test.fPair should get SumRet worker");
        assert_eq!(
            fp_w.ret_sum,
            Some(vec![vec![false, true], vec![]]),
            "ArgInnerCon::Caf must keep global Test.g boxed and literal 1 raw"
        );
        assert!(
            has_sum_ret_global(&fp_w.body, 0, g_idx),
            "ArgInnerCon::Caf exit must emit Atom::Global(Test.g), not local slot: {:?}",
            fp_w.body
        );

        let fs = prog.globals.iter().find(|g| g.name == "Test.fStrict").unwrap();
        let (fs_w, _) = fs.worker.as_ref().expect("Test.fStrict should get SumRet worker");
        assert_eq!(fs_w.ret_sum, Some(vec![vec![true], vec![]]));
        assert!(
            forces_global_into_raw(&fs_w.body, g_idx),
            "raw CAF field must force Atom::Global(Test.g) into a raw slot, not use shadowing local: {:?}",
            fs_w.body
        );
    }

    #[test]
    fn sum_returns_sum_scrut_kind_respects_shadowing_and_arity() {
        // Soundness #3: `sum_scrut_kind` must check that a `raw_rets` callee is unshadowed and
        // applied to its exact arity before assigning its numeric kind to the case binder.
        let add2 = TopBind {
            name: "Test.add2".into(),
            body: Core::Lam(
                "a".into(),
                Box::new(Core::Lam(
                    "b".into(),
                    Box::new(prim("+#", vec![var("a"), var("b")])),
                )),
            ),
        };
        // Under-applied `Test.add2 x` (1 arg != arity 2): returns a PAP, NOT an Int!
        let under = TopBind {
            name: "Test.fUnder".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.add2"), var("x"))),
                    "pap".into(),
                    vec![Alt::Default(Core::Case(
                        Box::new(var("x")),
                        "bx".into(),
                        vec![
                            Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                            Alt::Default(Core::Con("Data.Maybe.Just".into(), vec![var("pap")])),
                        ],
                    ))],
                )),
            ),
        };
        let use_under = TopBind {
            name: "Test.useUnder".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.fUnder"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            ),
        };
        // Shadowed local `Test.add2` applied to 2 args: NOT the global `Test.add2`!
        let shadowed = TopBind {
            name: "Test.fShadow".into(),
            body: Core::Lam(
                "Test.add2".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(Core::Case(
                        Box::new(app(app(var("Test.add2"), var("x")), Core::Lit(Lit::Int(1)))),
                        "res".into(),
                        vec![Alt::Default(Core::Case(
                            Box::new(var("x")),
                            "bx".into(),
                            vec![
                                Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                                Alt::Default(Core::Con("Data.Maybe.Just".into(), vec![var("res")])),
                            ],
                        ))],
                    )),
                )),
            ),
        };
        let use_shadowed = TopBind {
            name: "Test.useShadow".into(),
            body: Core::Lam(
                "f".into(),
                Box::new(Core::Lam(
                    "n".into(),
                    Box::new(Core::Case(
                        Box::new(app(app(var("Test.fShadow"), var("f")), var("n"))),
                        "r".into(),
                        vec![
                            Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                            Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                        ],
                    )),
                )),
            ),
        };
        // Positive control (+ Low #6 identity-prim fast path): unshadowed exact-arity `Test.add2 x 1`
        // SHOULD be inferred as NUM_INT.
        let exact = TopBind {
            name: "Test.fExact".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(app(app(var("Test.add2"), var("x")), Core::Lit(Lit::Int(1)))),
                    "res".into(),
                    vec![Alt::Default(Core::Case(
                        Box::new(var("x")),
                        "bx".into(),
                        vec![
                            Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                            Alt::Default(Core::Con(
                                "Data.Maybe.Just".into(),
                                vec![prim("noinline", vec![var("res")])],
                            )),
                        ],
                    ))],
                )),
            ),
        };
        let use_exact = TopBind {
            name: "Test.useExact".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.fExact"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            ),
        };

        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.add2".into(), vec![NUM_INT, NUM_INT]);
        numeric.results.insert("Test.add2".into(), (2, NUM_INT));
        numeric.params.insert("Test.fUnder".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useUnder".into(), vec![NUM_INT]);
        numeric.params.insert("Test.fShadow".into(), vec![0, NUM_INT]);
        numeric.params.insert("Test.useShadow".into(), vec![0, NUM_INT]);
        numeric.params.insert("Test.fExact".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useExact".into(), vec![NUM_INT]);

        let prog = Lowering::program(
            &[add2, under, use_under, shadowed, use_shadowed, exact, use_exact],
            &numeric,
        );

        let fu = prog.globals.iter().find(|g| g.name == "Test.fUnder").unwrap();
        let (fu_w, _) = fu.worker.as_ref().expect("Test.fUnder should have worker");
        assert_eq!(
            fu_w.ret_sum,
            Some(vec![vec![false], vec![]]),
            "under-applied raw_rets call must NOT mark Just field raw"
        );

        let fs = prog.globals.iter().find(|g| g.name == "Test.fShadow").unwrap();
        let (fs_w, _) = fs.worker.as_ref().expect("Test.fShadow should have worker");
        assert_eq!(
            fs_w.ret_sum,
            Some(vec![vec![false], vec![]]),
            "shadowed raw_rets call must NOT mark Just field raw"
        );

        let fe = prog.globals.iter().find(|g| g.name == "Test.fExact").unwrap();
        let (fe_w, _) = fe.worker.as_ref().expect("Test.fExact should have worker");
        assert_eq!(
            fe_w.ret_sum,
            Some(vec![vec![true], vec![]]),
            "unshadowed exact-arity raw_rets call SHOULD mark Just field raw"
        );
    }

    #[test]
    fn sum_returns_alt_shadowing_enclosing_join_restores_join_for_sibling() {
        // Soundness #4: in `case mb n of Just j -> j +# 2; Nothing -> j 10`, the pattern variable
        // `j` in `Just j` shadows the enclosing join point `j`. Lowering must restore `b.joins`
        // so the sibling `Nothing` branch still emits `SExpr::Jump`.
        let mb = TopBind {
            name: "Test.mb".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "bx".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                        Alt::Default(Core::Con("Data.Maybe.Just".into(), vec![var("bx")])),
                    ],
                )),
            ),
        };
        let caller = TopBind {
            name: "Test.useJoin".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Let(
                    vec![(
                        "j".into(),
                        Core::Lam("a".into(), Box::new(prim("+#", vec![var("a"), Core::Lit(Lit::Int(1))]))),
                    )],
                    Box::new(Core::Case(
                        Box::new(app(var("Test.mb"), var("n"))),
                        "r".into(),
                        vec![
                            Alt::Con(
                                "Data.Maybe.Just".into(),
                                vec!["j".into()],
                                prim("+#", vec![var("j"), Core::Lit(Lit::Int(2))]),
                            ),
                            Alt::Con(
                                "Data.Maybe.Nothing".into(),
                                vec![],
                                app(var("j"), Core::Lit(Lit::Int(10))),
                            ),
                        ],
                    )),
                )),
            ),
        };
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.mb".into(), vec![NUM_INT]);
        numeric.params.insert("Test.useJoin".into(), vec![NUM_INT]);

        let prog = Lowering::program(&[mb, caller], &numeric);
        let u = prog.globals.iter().find(|g| g.name == "Test.useJoin").unwrap();
        let (u_w, _) = u.worker.as_ref().expect("Test.useJoin should have worker");
        fn has_sum_tag_jump(e: &SExpr, tag: u8) -> bool {
            match e {
                SExpr::Case(_, _, alts) => alts.iter().any(|a| match a {
                    SAlt::SumTag(t, _, b) if *t == tag => matches!(b, SExpr::Jump(_, _)),
                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                        has_sum_tag_jump(b, tag)
                    }
                }),
                SExpr::Let(_, b) => has_sum_tag_jump(b, tag),
                SExpr::Join(_, _, c, b) => has_sum_tag_jump(c, tag) || has_sum_tag_jump(b, tag),
                _ => false,
            }
        }
        assert!(
            has_sum_tag_jump(&u_w.body, 1),
            "Nothing branch after shadowing Just j must still jump to enclosing join point: {:?}",
            u_w.body
        );
    }

    #[test]
    fn sum_returns_join_param_shadowing_peer_worker_and_bidirectional_numeric_use() {
        // Soundness #5 + Low #7:
        // - `Test.peerA` defines a join point whose parameter is named `Test.peerB`, then tail-calls
        //   the global peer SumRet worker `Test.peerB` in the join's body. Join lowering must
        //   restore `b.locals` so `Test.peerB x` still lowers to `SExpr::CallWorker`.
        // - Only `Test.peerB`'s direct caller uses `Just`'s field numerically while `Test.peerA`'s
        //   caller does not; bidirectional `field_numeric_use` propagation ensures BOTH peers get
        //   raw `Just` field `[true]` when all exits are WHNF.
        let peer_b = TopBind {
            name: "Test.peerB".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(var("x")),
                    "bx".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                        Alt::Default(Core::Con("Data.Maybe.Just".into(), vec![var("bx")])),
                    ],
                )),
            ),
        };
        let peer_a = TopBind {
            name: "Test.peerA".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Let(
                    vec![(
                        "j".into(),
                        Core::Lam(
                            "Test.peerB".into(),
                            Box::new(Core::Con("Data.Maybe.Just".into(), vec![var("Test.peerB")])),
                        ),
                    )],
                    Box::new(Core::Case(
                        Box::new(var("x")),
                        "bx".into(),
                        vec![
                            Alt::Lit(Lit::Int(0), app(var("j"), Core::Lit(Lit::Int(7)))),
                            Alt::Default(app(var("Test.peerB"), var("bx"))),
                        ],
                    )),
                )),
            ),
        };
        let use_a = TopBind {
            name: "Test.useA".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.peerA"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["_v".into()], Core::Lit(Lit::Int(1))),
                    ],
                )),
            ),
        };
        let use_b = TopBind {
            name: "Test.useB".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(app(var("Test.peerB"), var("n"))),
                    "r".into(),
                    vec![
                        Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            ),
        };

        let mut numeric = NumericParams::default();
        for name in ["Test.peerA", "Test.peerB", "Test.useA", "Test.useB"] {
            numeric.params.insert(name.into(), vec![NUM_INT]);
        }
        let prog = Lowering::program(&[peer_b, peer_a, use_a, use_b], &numeric);
        let peer_b_idx = prog.index["Test.peerB"];
        let pa = prog.globals.iter().find(|g| g.name == "Test.peerA").unwrap();
        let pb = prog.globals.iter().find(|g| g.name == "Test.peerB").unwrap();
        let (pa_w, _) = pa.worker.as_ref().expect("Test.peerA should get SumRet worker");
        let (pb_w, _) = pb.worker.as_ref().expect("Test.peerB should get SumRet worker");

        assert_eq!(
            pa_w.ret_sum,
            Some(vec![vec![false], vec![]]),
            "peerA join param Test.peerB is non-WHNF in join body so field stays boxed, matching peerB"
        );
        assert_eq!(pa_w.ret_sum, pb_w.ret_sum);

        fn has_call_worker(e: &SExpr, gi: u32) -> bool {
            match e {
                SExpr::CallWorker(i, _) => *i == gi,
                SExpr::Let(_, b) => has_call_worker(b, gi),
                SExpr::Case(s, _, alts) => {
                    has_call_worker(s, gi)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                has_call_worker(b, gi)
                            }
                        })
                }
                SExpr::Join(_, _, c, b) => has_call_worker(c, gi) || has_call_worker(b, gi),
                _ => false,
            }
        }
        assert!(
            has_call_worker(&pa_w.body, peer_b_idx),
            "join param named Test.peerB must NOT leak into join body and block CallWorker(Test.peerB): {:?}",
            pa_w.body
        );

        // Bidirectional propagation (#7): peerA's exit is WHNF (literal 7) and only peerB's caller
        // uses Just's field numerically -> both peerA and peerB should get [true].
        let prog2 = Lowering::program(
            &[
                TopBind {
                    name: "Test.peerB".into(),
                    body: Core::Lam(
                        "x".into(),
                        Box::new(Core::Case(
                            Box::new(var("x")),
                            "bx".into(),
                            vec![
                                Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Nothing".into(), vec![])),
                                Alt::Default(Core::Con(
                                    "Data.Maybe.Just".into(),
                                    vec![prim("+#", vec![var("bx"), Core::Lit(Lit::Int(1))])],
                                )),
                            ],
                        )),
                    ),
                },
                TopBind {
                    name: "Test.peerA".into(),
                    body: Core::Lam(
                        "x".into(),
                        Box::new(Core::Case(
                            Box::new(var("x")),
                            "bx".into(),
                            vec![
                                Alt::Lit(Lit::Int(0), Core::Con("Data.Maybe.Just".into(), vec![Core::Lit(Lit::Int(7))])),
                                Alt::Default(app(var("Test.peerB"), var("bx"))),
                            ],
                        )),
                    ),
                },
                TopBind {
                    name: "Test.useA".into(),
                    body: Core::Lam(
                        "n".into(),
                        Box::new(Core::Case(
                            Box::new(app(var("Test.peerA"), var("n"))),
                            "r".into(),
                            vec![
                                Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                                Alt::Con("Data.Maybe.Just".into(), vec!["_v".into()], Core::Lit(Lit::Int(1))),
                            ],
                        )),
                    ),
                },
                TopBind {
                    name: "Test.useB".into(),
                    body: Core::Lam(
                        "n".into(),
                        Box::new(Core::Case(
                            Box::new(app(var("Test.peerB"), var("n"))),
                            "r".into(),
                            vec![
                                Alt::Con("Data.Maybe.Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                                Alt::Con("Data.Maybe.Just".into(), vec!["v".into()], prim("+#", vec![var("v"), Core::Lit(Lit::Int(1))])),
                            ],
                        )),
                    ),
                },
            ],
            &numeric,
        );
        let pa2 = prog2.globals.iter().find(|g| g.name == "Test.peerA").unwrap();
        let pb2 = prog2.globals.iter().find(|g| g.name == "Test.peerB").unwrap();
        assert_eq!(
            pa2.worker.as_ref().unwrap().0.ret_sum,
            Some(vec![vec![true], vec![]]),
            "bidirectional field_numeric_use propagation must propagate from peerB back to peerA"
        );
        assert_eq!(pb2.worker.as_ref().unwrap().0.ret_sum, Some(vec![vec![true], vec![]]));
    }

    fn collect_thunk_single_entry_flags(e: &SExpr, out: &mut Vec<bool>) {
        match e {
            SExpr::Let(binds, body) => {
                for (_, b) in binds {
                    if let SBind::Closure(c) = b {
                        if c.arity == 0 {
                            out.push(c.single_entry);
                        }
                        collect_thunk_single_entry_flags(&c.body, out);
                    }
                }
                collect_thunk_single_entry_flags(body, out);
            }
            SExpr::Case(scrut, _, alts) => {
                collect_thunk_single_entry_flags(scrut, out);
                for a in alts {
                    match a {
                        SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                            collect_thunk_single_entry_flags(b, out);
                        }
                    }
                }
            }
            SExpr::Join(_, _, code, body) => {
                collect_thunk_single_entry_flags(code, out);
                collect_thunk_single_entry_flags(body, out);
            }
            SExpr::Closure(c) => collect_thunk_single_entry_flags(&c.body, out),
            _ => {}
        }
    }

    #[test]
    fn single_entry_thunk_positive_and_negative_cases() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let binds = vec![
            // Helper: consumer that uses its arg twice (NOT once-param)
            TopBind {
                name: "Test.dup".into(),
                body: Core::Lam("x".into(), Box::new(prim("+#", vec![var("x"), var("x")]))),
            },
            // Helper: once-param consumer (forces its arg at most once in one branch)
            TopBind {
                name: "Test.maybeUse".into(),
                body: Core::Lam(
                    "flag".into(),
                    Box::new(Core::Lam(
                        "x".into(),
                        Box::new(Core::Case(
                            Box::new(var("flag")),
                            "f".into(),
                            vec![
                                Alt::Con("Builtin.True".into(), vec![], prim("+#", vec![var("x"), Core::Lit(Lit::Int(1))])),
                                Alt::Con("Builtin.False".into(), vec![], Core::Lit(Lit::Int(0))),
                            ],
                        )),
                    )),
                ),
            },
            // Helper: recursive once-param consumer (threads lazy `x` to base case)
            TopBind {
                name: "Test.recOnce".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Lam(
                        "x".into(),
                        Box::new(Core::Case(
                            Box::new(prim("==#", vec![var("n"), Core::Lit(Lit::Int(0))])),
                            "c".into(),
                            vec![
                                Alt::Lit(Lit::Int(1), var("x")),
                                Alt::Default(app(
                                    app(var("Test.recOnce"), prim("-#", vec![var("n"), Core::Lit(Lit::Int(1))])),
                                    var("x"),
                                )),
                            ],
                        )),
                    )),
                ),
            },
            // Helper: recursive consumer that forces `x` every step (NOT once-param!)
            TopBind {
                name: "Test.recMany".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Lam(
                        "x".into(),
                        Box::new(Core::Case(
                            Box::new(prim("==#", vec![var("n"), Core::Lit(Lit::Int(0))])),
                            "c".into(),
                            vec![
                                Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                                Alt::Default(prim(
                                    "+#",
                                    vec![
                                        var("x"),
                                        app(
                                            app(var("Test.recMany"), prim("-#", vec![var("n"), Core::Lit(Lit::Int(1))])),
                                            var("x"),
                                        ),
                                    ],
                                )),
                            ],
                        )),
                    )),
                ),
            },
            // Helper: stores param in escaping constructor (NOT once-param!)
            TopBind {
                name: "Test.wrap".into(),
                body: Core::Lam("x".into(), Box::new(Core::Con("Data.Maybe.Just".into(), vec![var("x")]))),
            },
            // 1. Positive: thunk forced in only one branch of Case -> MUST be single_entry
            TopBind {
                name: "Test.posBranch".into(),
                body: Core::Lam(
                    "flag".into(),
                    Box::new(Core::Lam(
                        "a".into(),
                        Box::new(Core::Let(
                            vec![("t".into(), app(var("Test.dup"), var("a")))],
                            Box::new(Core::Case(
                                Box::new(var("flag")),
                                "f".into(),
                                vec![
                                    Alt::Con("Builtin.True".into(), vec![], prim("+#", vec![var("t"), Core::Lit(Lit::Int(1))])),
                                    Alt::Con("Builtin.False".into(), vec![], Core::Lit(Lit::Int(0))),
                                ],
                            )),
                        )),
                    )),
                ),
            },
            // 2. Positive: thunk passed to known once-param function -> MUST be single_entry
            TopBind {
                name: "Test.posOnceCall".into(),
                body: Core::Lam(
                    "flag".into(),
                    Box::new(Core::Lam(
                        "a".into(),
                        Box::new(app(
                            app(var("Test.maybeUse"), var("flag")),
                            app(var("Test.dup"), var("a")),
                        )),
                    )),
                ),
            },
            // 3. Positive: thunk passed to recursive once-param function -> MUST be single_entry
            TopBind {
                name: "Test.posRecOnce".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Lam(
                        "a".into(),
                        Box::new(app(
                            app(var("Test.recOnce"), var("n")),
                            app(var("Test.dup"), var("a")),
                        )),
                    )),
                ),
            },
            // 4. Negative: shared thunk `let x = ... in x + x` -> MUST NOT be single_entry
            TopBind {
                name: "Test.negShared".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Let(
                        vec![("x".into(), app(var("Test.dup"), var("a")))],
                        Box::new(prim("+#", vec![var("x"), var("x")])),
                    )),
                ),
            },
            // 5. Negative: thunk captured by lambda -> MUST NOT be single_entry
            TopBind {
                name: "Test.negLambda".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Let(
                        vec![
                            ("x".into(), app(var("Test.dup"), var("a"))),
                            ("f".into(), Core::Lam("y".into(), Box::new(prim("+#", vec![var("x"), var("y")])))),
                        ],
                        Box::new(Core::Case(
                            Box::new(app(var("f"), Core::Lit(Lit::Int(1)))),
                            "r1".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(app(var("f"), Core::Lit(Lit::Int(2)))),
                                "r2".into(),
                                vec![Alt::Default(prim("+#", vec![var("r1"), var("r2")]))],
                            ))],
                        )),
                    )),
                ),
            },
            // 6. Negative: thunk stored in constructor -> MUST NOT be single_entry
            TopBind {
                name: "Test.negCon".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Let(
                        vec![
                            ("x".into(), app(var("Test.dup"), var("a"))),
                            ("c".into(), Core::Con("Data.Maybe.Just".into(), vec![var("x")])),
                        ],
                        Box::new(Core::Case(
                            Box::new(var("c")),
                            "c1".into(),
                            vec![Alt::Con(
                                "Data.Maybe.Just".into(),
                                vec!["u".into()],
                                Core::Case(
                                    Box::new(var("c")),
                                    "c2".into(),
                                    vec![Alt::Con(
                                        "Data.Maybe.Just".into(),
                                        vec!["v".into()],
                                        prim("+#", vec![var("u"), var("v")]),
                                    )],
                                ),
                            )],
                        )),
                    )),
                ),
            },
            // 7. Negative: thunk passed to duplicating function -> MUST NOT be single_entry
            TopBind {
                name: "Test.negDupCall".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(app(var("Test.dup"), app(var("Test.dup"), var("a")))),
                ),
            },
            // 8. Negative: thunk passed to recursive multi-use function -> MUST NOT be single_entry
            TopBind {
                name: "Test.negRecMany".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Lam(
                        "a".into(),
                        Box::new(app(
                            app(var("Test.recMany"), var("n")),
                            app(var("Test.dup"), var("a")),
                        )),
                    )),
                ),
            },
            // 9. Negative: thunk passed to constructor-wrapping function -> MUST NOT be single_entry
            TopBind {
                name: "Test.negWrapCall".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(app(var("Test.wrap"), app(var("Test.dup"), var("a")))),
                ),
            },
            // 10. Negative: self-recursive thunk -> MUST NOT be single_entry (preserves blackhole)
            TopBind {
                name: "Test.negSelfRec".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Let(
                        vec![("x".into(), app(var("Test.dup"), var("x")))],
                        Box::new(var("x")),
                    )),
                ),
            },
            // 11. Negative: thunk used inside recursive join loop -> MUST NOT be single_entry
            TopBind {
                name: "Test.negRecJoin".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Lam(
                        "a".into(),
                        Box::new(Core::Let(
                            vec![("t".into(), app(var("Test.dup"), var("a")))],
                            Box::new(Core::Let(
                                vec![(
                                    "loop".into(),
                                    Core::Lam(
                                        "k".into(),
                                        Box::new(Core::Case(
                                            Box::new(prim("==#", vec![var("k"), Core::Lit(Lit::Int(0))])),
                                            "c".into(),
                                            vec![
                                                Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                                                Alt::Default(Core::Case(
                                                    Box::new(var("t")),
                                                    "tv".into(),
                                                    vec![Alt::Default(Core::Case(
                                                        Box::new(prim("-#", vec![var("k"), Core::Lit(Lit::Int(1))])),
                                                        "k1".into(),
                                                        vec![Alt::Default(app(var("loop"), var("k1")))],
                                                    ))],
                                                )),
                                            ],
                                        )),
                                    ),
                                )],
                                Box::new(app(var("loop"), var("n"))),
                            )),
                        )),
                    )),
                ),
            },
        ];

        let prog = Lowering::program(&binds, &NumericParams::default());
        let flags_of = |name: &str| -> Vec<bool> {
            let gl = prog.globals.iter().find(|g| g.name == name).unwrap();
            assert!(!gl.closure.single_entry, "top-level global {name} must never be single_entry");
            let mut out = Vec::new();
            collect_thunk_single_entry_flags(&gl.closure.body, &mut out);
            out
        };

        assert_eq!(flags_of("Test.posBranch"), vec![true], "branch-local thunk should be single_entry");
        assert_eq!(flags_of("Test.posOnceCall"), vec![true], "once-param arg thunk should be single_entry");
        assert_eq!(flags_of("Test.posRecOnce"), vec![true], "recursive once-param arg thunk should be single_entry");
        assert_eq!(flags_of("Test.negShared"), vec![false], "shared thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negLambda"), vec![false], "lambda-captured thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negCon"), vec![false], "constructor-stored thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negDupCall"), vec![false], "dup-arg thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negRecMany"), vec![false], "recMany-arg thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negWrapCall"), vec![false], "wrap-arg thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negSelfRec"), vec![false], "self-recursive thunk must NOT be single_entry");
        assert_eq!(flags_of("Test.negRecJoin"), vec![false], "recursive-join outer thunk must NOT be single_entry");
    }

    #[test]
    fn use_vecs_small_and_large_agree() {
        let mut s1 = UseVecs::new(16, 8);
        let mut l1 = UseVecs::new(100, 70);
        for u in [&mut s1, &mut l1] {
            u.add_atom(&Atom::Slot(2), ThunkUse::Once);
            u.add_atom(&Atom::Slot(5), ThunkUse::Once);
            u.add_atom(&Atom::Slot(5), ThunkUse::Once);
            u.add_atom(&Atom::Free(3), ThunkUse::Once);
        }
        let mut s2 = UseVecs::new(16, 8);
        let mut l2 = UseVecs::new(100, 70);
        for u in [&mut s2, &mut l2] {
            u.add_atom(&Atom::Slot(2), ThunkUse::Once);
            u.add_atom(&Atom::Slot(7), ThunkUse::Once);
            u.add_atom(&Atom::Free(3), ThunkUse::Many);
        }
        s1.max_from(&s2);
        l1.max_from(&l2);
        assert_eq!(s1.get_slot(2), ThunkUse::Once);
        assert_eq!(l1.get_slot(2), ThunkUse::Once);
        assert_eq!(s1.get_slot(5), ThunkUse::Many);
        assert_eq!(l1.get_slot(5), ThunkUse::Many);
        assert_eq!(s1.get_slot(7), ThunkUse::Once);
        assert_eq!(l1.get_slot(7), ThunkUse::Once);
        assert_eq!(s1.get_free(3), ThunkUse::Many);
        assert_eq!(l1.get_free(3), ThunkUse::Many);

        s1.add_from(&s2);
        l1.add_from(&l2);
        assert_eq!(s1.get_slot(2), ThunkUse::Many);
        assert_eq!(l1.get_slot(2), ThunkUse::Many);
        assert_eq!(s1.get_slot(7), ThunkUse::Many);
        assert_eq!(l1.get_slot(7), ThunkUse::Many);

        l1.add_atom(&Atom::Slot(95), ThunkUse::Once);
        l1.add_atom(&Atom::Free(68), ThunkUse::Once);
        assert_eq!(l1.get_slot(95), ThunkUse::Once);
        assert_eq!(l1.get_free(68), ThunkUse::Once);
        l1.promote_nonzero_to_many();
        assert_eq!(l1.get_slot(95), ThunkUse::Many);
        assert_eq!(l1.get_free(68), ThunkUse::Many);
        l1.clear_slot(95);
        assert_eq!(l1.get_slot(95), ThunkUse::Zero);
    }

    #[test]
    fn case_branch_overlay_keeps_200_alt_case_under_16_slots() {
        let mut alts = Vec::with_capacity(200);
        for i in 0..200 {
            let body = Core::Let(
                vec![
                    (format!("t1_{i}"), Core::Con("Test.Pair".into(), vec![var("a"), var("b")])),
                    (format!("t2_{i}"), Core::Con("Test.Pair".into(), vec![var(&format!("t1_{i}")), var("a")])),
                ],
                Box::new(Core::App(Box::new(var("Test.k")), Box::new(var(&format!("t2_{i}"))))),
            );
            alts.push(Alt::Con(format!("Test.C{i}"), vec!["a".into(), "b".into()], body));
        }
        let f = Core::Lam("x".into(), Box::new(Core::Case(Box::new(var("x")), "xb".into(), alts)));
        let binds = vec![
            TopBind { name: "Test.f".into(), body: f },
            TopBind { name: "Test.k".into(), body: Core::Var("Test.k".into()) },
        ];
        let prog = Lowering::program(&binds, &NumericParams::default());
        let c = &prog.globals[0].closure;
        assert!(
            c.nslots < 16,
            "200-alt Core::Case should overlay branch slots (< 16), got nslots={}",
            c.nslots
        );
    }

    #[test]
    fn matcher_join_chain_200_rows_drops_unit_params_and_overlays_slots() {
        std::thread::Builder::new()
            .stack_size(16 * 1024 * 1024)
            .spawn(|| {
                // Exact `matcher.rs` shape (`primOpTag` / large pattern matches):
                //   let k_0 = \u_0 -> (let k_1 = \u_1 -> ... in case x of C_1 -> rhs_1; _ -> k_1 ())
                //   in case x of C_0 -> rhs_0; _ -> k_0 ()
                let mut cur = Core::Lit(Lit::Int(999));
                for i in (0..200).rev() {
                    let k_name = format!("k_{i}");
                    let rhs = Core::Let(
                        vec![(format!("box_{i}"), Core::Con("Test.Box".into(), vec![var("a")]))],
                        Box::new(Core::App(Box::new(var("Test.k")), Box::new(var(&format!("box_{i}"))))),
                    );
                    let jump_call = Core::App(
                        Box::new(var(&k_name)),
                        Box::new(Core::Con("Builtin.()".into(), vec![])),
                    );
                    let branch = Core::Case(
                        Box::new(var("x")),
                        format!("cb_{i}"),
                        vec![
                            Alt::Con(format!("Test.C{i}"), vec!["a".into()], rhs),
                            Alt::Default(jump_call),
                        ],
                    );
                    cur = Core::Let(
                        vec![(k_name, Core::Lam(format!("u_{i}"), Box::new(cur)))],
                        Box::new(branch),
                    );
                }
                let binds = vec![
                    TopBind { name: "Test.primOpTag".into(), body: Core::Lam("x".into(), Box::new(cur)) },
                    TopBind { name: "Test.k".into(), body: Core::Var("Test.k".into()) },
                ];
                let prog = Lowering::program(&binds, &NumericParams::default());
                let c = &prog.globals[0].closure;
                assert!(
                    c.nslots < 16,
                    "200-row matcher join chain must stay under 16 slots, got nslots={}",
                    c.nslots
                );
                assert_eq!(c.nraw, 0);
                fn assert_zero_arg_jumps(e: &SExpr) {
                    match e {
                        SExpr::Jump(_, args) => assert!(args.is_empty(), "unused () join arg should be dropped"),
                        SExpr::Join(_, params, code, body) => {
                            assert!(params.is_empty(), "unused join param should be dropped");
                            assert_zero_arg_jumps(code);
                            assert_zero_arg_jumps(body);
                        }
                        SExpr::Case(s, _, alts) => {
                            assert_zero_arg_jumps(s);
                            for a in alts {
                                match a {
                                    SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                        assert_zero_arg_jumps(b);
                                    }
                                }
                            }
                        }
                        SExpr::Let(_, b) => assert_zero_arg_jumps(b),
                        _ => {}
                    }
                }
                assert_zero_arg_jumps(&c.body);
            })
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn compact_ptr_slots_shrinks_sequential_100_step_case_chain() {
        std::thread::Builder::new()
            .stack_size(16 * 1024 * 1024)
            .spawn(|| {
                // Sequential monadic chain: case (k x0) of x1 -> case (k x1) of x2 -> ... -> x100
                let mut cur = var("x100");
                for i in (0..100).rev() {
                    let prev = format!("x{i}");
                    let next = format!("x{}", i + 1);
                    cur = Core::Case(
                        Box::new(Core::App(Box::new(var("Test.k")), Box::new(var(&prev)))),
                        next,
                        vec![Alt::Default(cur)],
                    );
                }
                let binds = vec![
                    TopBind { name: "Test.chain".into(), body: Core::Lam("x0".into(), Box::new(cur)) },
                    TopBind { name: "Test.k".into(), body: Core::Var("Test.k".into()) },
                ];
                let prog = Lowering::program(&binds, &NumericParams::default());
                let c = &prog.globals[0].closure;
                assert!(
                    c.nslots < 16,
                    "100-step sequential Case chain should compact to < 16 slots, got nslots={}",
                    c.nslots
                );
            })
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn compact_ptr_slots_preserves_multi_param_jump_non_aliasing() {
        // Join point j(p1, p2) = k p1 p2 called with j a b where a, b are live locals:
        // p1 and p2 must not alias each other or a, b (Jump copies sequentially).
        let j_rhs = Core::Lam(
            "p1".into(),
            Box::new(Core::Lam(
                "p2".into(),
                Box::new(Core::App(
                    Box::new(Core::App(Box::new(var("Test.k")), Box::new(var("p1")))),
                    Box::new(var("p2")),
                )),
            )),
        );
        let jump_ab = Core::App(
            Box::new(Core::App(Box::new(var("j")), Box::new(var("a")))),
            Box::new(var("b")),
        );
        let jump_ba = Core::App(
            Box::new(Core::App(Box::new(var("j")), Box::new(var("b")))),
            Box::new(var("a")),
        );
        let body = Core::Case(
            Box::new(Core::App(Box::new(var("Test.k")), Box::new(var("x")))),
            "a".into(),
            vec![Alt::Default(Core::Case(
                Box::new(Core::App(Box::new(var("Test.k")), Box::new(var("y")))),
                "b".into(),
                vec![Alt::Default(Core::Case(
                    Box::new(var("x")),
                    "c".into(),
                    vec![
                        Alt::Con("GHC.Types.True".into(), vec![], jump_ab),
                        Alt::Default(jump_ba),
                    ],
                ))],
            ))],
        );
        let binds = vec![
            TopBind {
                name: "Test.f".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::Lam(
                        "y".into(),
                        Box::new(Core::Let(vec![("j".into(), j_rhs)], Box::new(body))),
                    )),
                ),
            },
            TopBind { name: "Test.k".into(), body: Core::Var("Test.k".into()) },
        ];
        let prog = Lowering::program(&binds, &NumericParams::default());
        let c = &prog.globals[0].closure;
        let SExpr::Join(_, params, _, body) = &c.body else {
            panic!("expected Join, got {:?}", c.body);
        };
        assert_eq!(params.len(), 2);
        assert_ne!(params[0], params[1]);
        fn check_jumps(e: &SExpr, params: &[u32]) {
            match e {
                SExpr::Jump(_, args) => {
                    for a in args {
                        if let Atom::Slot(s) = a {
                            assert!(
                                !params.contains(s),
                                "Jump arg slot {s} must not alias join params {params:?}"
                            );
                        }
                    }
                }
                SExpr::Case(s, _, alts) => {
                    check_jumps(s, params);
                    for a in alts {
                        match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                check_jumps(b, params);
                            }
                        }
                    }
                }
                SExpr::Let(_, b) => check_jumps(b, params),
                SExpr::Join(_, _, c, b) => {
                    check_jumps(c, params);
                    check_jumps(b, params);
                }
                _ => {}
            }
        }
        check_jumps(body, params);
    }

    #[test]
    fn whnf_params_propagate_to_worker_and_tuple_ret_calls() {
        // Test.inner takes (i, lim, s): strict in i, non-strict in lim (behind `i >= 10` branch),
        // returning `(s, ())`. Test.outer takes (lim, s), never forces `lim` itself, and unpacks
        // `Test.inner 0# lim s`. Test.entry passes literal `5#` (WHNF) to `Test.outer`:
        // `compute_whnf_params` proves `lim` is WHNF in `Test.outer`, which must allow
        // `Test.outer` to invoke `Test.inner`'s worker and keep `Test.inner` on `TupleRet`.
        let inner_body = Core::Lam(
            "i".into(),
            Box::new(Core::Lam(
                "lim".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Case(
                        Box::new(Core::Prim(">=#".into(), vec![var("i"), Core::Lit(Lit::Int(10))])),
                        "c".into(),
                        vec![
                            Alt::Lit(Lit::Int(1), Core::Con("Builtin.(,)".into(), vec![var("s"), Core::Con("Builtin.()".into(), vec![])])),
                            Alt::Default(Core::Case(
                                Box::new(Core::Prim("<#".into(), vec![var("i"), var("lim")])),
                                "b".into(),
                                vec![Alt::Default(Core::App(
                                    Box::new(Core::App(
                                        Box::new(Core::App(Box::new(var("Test.inner")), Box::new(Core::Prim("+#".into(), vec![var("i"), Core::Lit(Lit::Int(1))])))),
                                        Box::new(var("lim")),
                                    )),
                                    Box::new(var("s")),
                                ))],
                            )),
                        ],
                    )),
                )),
            )),
        );
        let outer_body = Core::Lam(
            "lim".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(Core::App(
                        Box::new(Core::App(
                            Box::new(Core::App(Box::new(var("Test.inner")), Box::new(Core::Lit(Lit::Int(0))))),
                            Box::new(var("lim")),
                        )),
                        Box::new(var("s")),
                    )),
                    "r".into(),
                    vec![Alt::Con("Builtin.(,)".into(), vec!["s1".into(), "u".into()], var("s1"))],
                )),
            )),
        );
        let entry_body = Core::Lam(
            "s".into(),
            Box::new(Core::App(
                Box::new(Core::App(Box::new(var("Test.outer")), Box::new(Core::Lit(Lit::Int(5))))),
                Box::new(var("s")),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.inner".into(), body: inner_body },
            TopBind { name: "Test.outer".into(), body: outer_body },
            TopBind { name: "Main.main".into(), body: entry_body },
        ];
        let numeric = NumericParams {
            params: [
                ("Test.inner".to_string(), vec![NUM_INT, NUM_INT, 0]),
                ("Test.outer".to_string(), vec![NUM_INT, 0]),
            ]
            .into_iter()
            .collect(),
            ..NumericParams::default()
        };
        let prog = Lowering::program(&binds, &numeric);
        let inner_w = prog.globals[0].worker.as_ref().expect("Test.inner should have a worker");
        assert!(inner_w.1[0] && inner_w.1[1], "Test.inner worker should unbox both i and lim: {:?}", inner_w.1);
        assert!(inner_w.0.ret_tuple.is_some(), "Test.inner worker must keep TupleRet when called from Test.outer");
        fn has_call_worker(e: &SExpr, target: u32) -> bool {
            match e {
                SExpr::CallWorker(g, _) => *g == target,
                SExpr::Case(s, _, alts) => {
                    has_call_worker(s, target)
                        || alts.iter().any(|a| match a {
                            SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => {
                                has_call_worker(b, target)
                            }
                        })
                }
                SExpr::Let(_, b) => has_call_worker(b, target),
                SExpr::Join(_, _, c, b) => has_call_worker(c, target) || has_call_worker(b, target),
                _ => false,
            }
        }
        assert!(
            has_call_worker(&prog.globals[1].closure.body, 0),
            "Test.outer should call Test.inner's worker directly, got {:?}",
            prog.globals[1].closure.body
        );
    }

    #[test]
    fn whnf_params_clears_shadowed_duplicate_param() {
        // `Test.shadow = \x x -> Test.sink x` receives WHNF `1#` for the first `x` and a
        // non-WHNF call `Test.mkThunk s` for the second (shadowing) `x`. The second non-WHNF
        // parameter must clear `x` from the WHNF set so `Test.sink` is NOT treated as receiving
        // a guaranteed-WHNF argument.
        let sink_body = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "flag".into(),
                Box::new(Core::Case(
                    Box::new(var("flag")),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                        Alt::Default(Core::Prim("+#".into(), vec![var("a"), Core::Lit(Lit::Int(1))])),
                    ],
                )),
            )),
        );
        let shadow_body = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "x".into(),
                Box::new(Core::App(
                    Box::new(Core::App(Box::new(var("Test.sink")), Box::new(var("x")))),
                    Box::new(Core::Lit(Lit::Int(0))),
                )),
            )),
        );
        let mk_thunk_body = Core::Lam(
            "u".into(),
            Box::new(Core::App(Box::new(var("Test.mkThunk")), Box::new(var("u")))),
        );
        let entry_body = Core::Lam(
            "u".into(),
            Box::new(Core::App(
                Box::new(Core::App(
                    Box::new(var("Test.shadow")),
                    Box::new(Core::Lit(Lit::Int(1))),
                )),
                Box::new(Core::App(Box::new(var("Test.mkThunk")), Box::new(var("u")))),
            )),
        );
        let binds = vec![
            TopBind { name: "Test.sink".into(), body: sink_body },
            TopBind { name: "Test.shadow".into(), body: shadow_body },
            TopBind { name: "Test.mkThunk".into(), body: mk_thunk_body },
            TopBind { name: "Main.main".into(), body: entry_body },
        ];
        let whnf = compute_whnf_params(&binds, &NumericParams::default(), &HashMap::default());
        assert_eq!(whnf.get("Test.shadow").map(Vec::as_slice), Some([true, false].as_slice()));
        assert!(
            whnf.get("Test.sink").is_none_or(|v| !v[0]),
            "shadowed duplicate param must not leak WHNF to Test.sink, got {:?}",
            whnf.get("Test.sink")
        );
    }

    #[test]
    fn whnf_params_excludes_foreign_export() {
        let exported = TopBind {
            name: "Test.$fexport:i>i:my_cb".into(),
            body: Core::Lam("x".into(), Box::new(Core::Prim("+#".into(), vec![var("x"), Core::Lit(Lit::Int(1))]))),
        };
        let caller = TopBind {
            name: "Main.main".into(),
            body: Core::App(Box::new(var("Test.$fexport:i>i:my_cb")), Box::new(Core::Lit(Lit::Int(42)))),
        };
        let whnf = compute_whnf_params(&[exported, caller], &NumericParams::default(), &HashMap::default());
        assert!(
            !whnf.contains_key("Test.$fexport:i>i:my_cb"),
            "foreign export entry must not assume WHNF params from Haskell callers"
        );
    }

    #[test]
    fn ccall_arg_accepts_raw_rejects_safe_dynamic_wrapper_and_addr() {
        assert!(ccall_arg_accepts_raw("ccall:dd>d:atan2", 0));
        assert!(ccall_arg_accepts_raw("ccall:dd>d:atan2", 1));
        assert!(!ccall_arg_accepts_raw("ccall:dd>d:atan2", 2));
        assert!(ccall_accepts_any_raw("ccall:dd>d:atan2"));

        assert!(!ccall_arg_accepts_raw("!ccall:dd>d:atan2", 0));
        assert!(!ccall_accepts_any_raw("!ccall:dd>d:atan2"));
        assert!(!ccall_arg_accepts_raw("!!ccall:dd>d:atan2", 0));

        assert!(!ccall_arg_accepts_raw("ccall:pd>d:dynamic", 1));
        assert!(!ccall_accepts_any_raw("ccall:pd>d:dynamic"));
        assert!(!ccall_arg_accepts_raw("ccall:p>p:wrapper", 0));
        assert!(!ccall_accepts_any_raw("ccall:d>d:&sym"));
        assert!(!ccall_arg_accepts_raw("ccall:d>d:&sym", 0));

        assert!(ccall_arg_accepts_raw("capi:d>d:my_fn:math.h", 0));
        assert!(!ccall_arg_accepts_raw("capi:d>d:my_val:math.h:value", 0));
        assert!(!ccall_accepts_any_raw("capi:d>d:my_val:math.h:value"));
    }

    #[test]
    fn ccall_hoist_preserves_left_to_right_arg_order_and_skips_dynamic() {
        fn top_is_prim(e: &SExpr, prim: &str) -> bool {
            match e {
                SExpr::Prim(p, _) => p == prim,
                SExpr::Let(_, b) => top_is_prim(b, prim),
                _ => false,
            }
        }
        // 1. `ccall:pd>d:foo` with non-WHNF pointer arg 0 (`Test.boom x`) followed by numeric
        //    arg 1 (`1.0 +## 2.0`): must NOT hoist arg 1 ahead of arg 0.
        let p_first = TopBind {
            name: "Test.pfirst".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Prim(
                    "ccall:pd>d:foo".into(),
                    vec![
                        Core::App(Box::new(var("Test.boom")), Box::new(var("x"))),
                        Core::Prim("+##".into(), vec![Core::Lit(Lit::Double(1.0)), Core::Lit(Lit::Double(2.0))]),
                    ],
                )),
            ),
        };
        // 2. `ccall:dd>d:dynamic` (FunPtr + double): must NOT hoist arg 0 or arg 1.
        let dyn_call = TopBind {
            name: "Test.dyn".into(),
            body: Core::Lam(
                "fp".into(),
                Box::new(Core::Prim(
                    "ccall:dd>d:dynamic".into(),
                    vec![
                        var("fp"),
                        Core::Prim("+##".into(), vec![Core::Lit(Lit::Double(1.0)), Core::Lit(Lit::Double(2.0))]),
                    ],
                )),
            ),
        };
        // 3. Direct unsafe `ccall:dd>d:atan2` with two raw-result prim args: MUST hoist both
        //    in left-to-right order (`+##` then `*##`).
        let both_num = TopBind {
            name: "Test.both".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Prim(
                    "ccall:dd>d:atan2".into(),
                    vec![
                        Core::Prim("+##".into(), vec![var("x"), Core::Lit(Lit::Double(1.0))]),
                        Core::Prim("*##".into(), vec![var("x"), Core::Lit(Lit::Double(2.0))]),
                    ],
                )),
            ),
        };
        let boom = TopBind { name: "Test.boom".into(), body: Core::Var("Test.boom".into()) };
        let prog = Lowering::program(&[p_first, dyn_call, both_num, boom], &NumericParams::default());

        assert!(
            top_is_prim(&prog.globals[0].closure.body, "ccall:pd>d:foo"),
            "must not hoist numeric arg 1 ahead of non-WHNF arg 0, got {:?}",
            prog.globals[0].closure.body
        );
        assert!(
            top_is_prim(&prog.globals[1].closure.body, "ccall:dd>d:dynamic"),
            "must not hoist args of foreign import dynamic, got {:?}",
            prog.globals[1].closure.body
        );
        let SExpr::Case(outer_s, _, outer_alts) = &prog.globals[2].closure.body else {
            panic!("expected outer hoisted Case for arg 0, got {:?}", prog.globals[2].closure.body);
        };
        assert!(matches!(outer_s.as_ref(), SExpr::Prim(p, _) if p == "+##"));
        let [SAlt::Default(SExpr::Case(inner_s, _, inner_alts))] = outer_alts.as_slice() else {
            panic!("expected inner hoisted Case for arg 1, got {:?}", outer_alts);
        };
        assert!(matches!(inner_s.as_ref(), SExpr::Prim(p, _) if p == "*##"));
        assert!(
            matches!(inner_alts.as_slice(), [SAlt::Default(b)] if top_is_prim(b, "ccall:dd>d:atan2")),
            "expected atan2 inside nested hoisted cases, got {:?}",
            inner_alts
        );
    }
}
