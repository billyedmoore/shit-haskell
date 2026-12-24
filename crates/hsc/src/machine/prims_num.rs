//! Numeric primitive operations: `Int#`, `Word#`, `Char#`, `Double#` and `Float#` (the GHC primop
//! names), the sized conversions, and the floating classifiers base imports. Each answers a new
//! object; a comparison answers an `Int#` 0 or 1.

use super::heap::{self, kind, Word};
use super::prims::{force_arg, int_value};
use super::Machine;
use crate::native::codegen::DOUBLE;

/// An `Int#` argument (forced).
fn i(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_arg(m, k)?;
    Some(m.heap_get(v, 1) as i64)
}

/// A `Word#` argument (forced): the same bits as its `Int#` representation.
fn w(m: &mut Machine, k: usize) -> Option<u64> {
    i(m, k).map(|x| x as u64)
}

/// A `Char#` argument (forced), as its code point.
fn c(m: &mut Machine, k: usize) -> Option<u32> {
    let v = force_arg(m, k)?;
    Some(m.heap_get(v, 1) as u32)
}

/// A `Double#` (or `Float#`) argument (forced).
fn d(m: &mut Machine, k: usize) -> Option<f64> {
    let v = force_arg(m, k)?;
    Some(f64::from_bits(m.heap_get(v, 1)))
}

/// A new `Double#` object.
#[inline(always)]
pub fn double_value(m: &mut Machine, x: f64) -> Word {
    let p = if m.hp + 16 <= m.hplim {
        let p = m.hp;
        m.hp = p + 16;
        p
    } else {
        m.alloc(2)
    };
    m.heap_set(p, heap::header(DOUBLE, 1, 0));
    m.heap_set(p + 8, x.to_bits());
    heap::tag_ptr(p, 1)
}

fn int(m: &mut Machine, x: i64) -> Word {
    int_value(m, x)
}

fn bool_int(m: &mut Machine, b: bool) -> Word {
    int_value(m, b as i64)
}

/// Fast `Word` argument with inline WHNF check and inline `IND` chasing.
#[inline(always)]
fn force_fast(m: &mut Machine, k: usize) -> Option<Word> {
    force_arg(m, k)
}

/// Fast `Int#` argument with inline WHNF check and inline `IND` chasing.
#[inline(always)]
fn i_fast(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_fast(m, k)?;
    Some(m.heap_get(v, 1) as i64)
}

#[inline(always)]
fn d_fast(m: &mut Machine, k: usize) -> Option<f64> {
    let v = force_fast(m, k)?;
    Some(f64::from_bits(m.heap_get(v, 1)))
}

#[inline(always)]
fn state_pair_fast(m: &mut Machine, v: Word) -> Word {
    super::prims::con2_id(m, super::prims::CON_PAIR, 0, v)
}

#[inline(always)]
fn raw_addr_forced(m: &Machine, a: Word) -> *mut u8 {
    let base = heap::untag(m.heap_get(a, 1));
    let off = m.heap_get(a, 2) as i64;
    if base == 0 {
        off as *mut u8
    } else {
        (base.wrapping_add(8) as i64).wrapping_add(off) as *mut u8
    }
}

/// Common binary Int operations, classified once under program-local primitive IDs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum IntOp { Add, Sub, Mul, Eq, Ne, Lt, Le, Gt, Ge }

impl IntOp {
    pub(super) fn classify(name: &str) -> Option<Self> {
        Some(match name {
            "+#" => Self::Add, "-#" => Self::Sub, "*#" => Self::Mul,
            "==#" => Self::Eq, "/=#" => Self::Ne, "<#" => Self::Lt,
            "<=#" => Self::Le, ">#" => Self::Gt, ">=#" => Self::Ge,
            _ => return None,
        })
    }

    #[inline(always)]
    fn eval(self, a: i64, b: i64) -> i64 {
        match self {
            Self::Add => a.wrapping_add(b), Self::Sub => a.wrapping_sub(b),
            Self::Mul => a.wrapping_mul(b), Self::Eq => (a == b) as i64,
            Self::Ne => (a != b) as i64, Self::Lt => (a < b) as i64,
            Self::Le => (a <= b) as i64, Self::Gt => (a > b) as i64,
            Self::Ge => (a >= b) as i64,
        }
    }

    #[inline]
    pub(super) fn run(self, m: &mut Machine) -> Word {
        // Preserve the ordinary path's evaluation order, including forcing both arguments.
        let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
        int_value(m, self.eval(a, b))
    }
}

/// Width/element discriminator carried alongside `NumOp` inside `PrimDispatch::Num`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Narrow {
    None,
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
    Char8,
    Char32,
    F32,
    F64,
    Addr,
}

impl Narrow {
    pub(crate) fn from_name(n: Option<&str>) -> Self {
        match n {
            None => Self::None,
            Some("narrow8Int#") => Self::I8,
            Some("narrow16Int#") => Self::I16,
            Some("narrow32Int#") => Self::I32,
            Some("narrow8Word#") => Self::U8,
            Some("narrow16Word#") => Self::U16,
            Some(_) => Self::U32,
        }
    }

    fn elem_from_name(elem: &str) -> Option<Self> {
        Some(match elem {
            "Char" => Self::Char8,
            "WideChar" => Self::Char32,
            "Int" | "Int64" => Self::I64,
            "Int8" => Self::I8,
            "Int16" => Self::I16,
            "Int32" => Self::I32,
            "Word" | "Word64" => Self::U64,
            "Word8" => Self::U8,
            "Word16" => Self::U16,
            "Word32" => Self::U32,
            "Double" => Self::F64,
            "Float" => Self::F32,
            "Addr" | "StablePtr" => Self::Addr,
            _ => return None,
        })
    }

    #[inline(always)]
    fn elem_width(self) -> i64 {
        match self {
            Self::I8 | Self::U8 | Self::Char8 => 1,
            Self::I16 | Self::U16 => 2,
            Self::I32 | Self::U32 | Self::Char32 | Self::F32 => 4,
            Self::I64 | Self::U64 | Self::F64 | Self::Addr | Self::None => 8,
        }
    }

    #[inline(always)]
    fn bit_width(self) -> u32 {
        match self {
            Self::U8 | Self::I8 => 8,
            Self::U16 | Self::I16 => 16,
            Self::U32 | Self::I32 => 32,
            _ => 64,
        }
    }

    #[inline(always)]
    fn apply(self, v: i64) -> i64 {
        match self {
            Self::I8 => v as i8 as i64,
            Self::I16 => v as i16 as i64,
            Self::I32 => v as i32 as i64,
            Self::U8 => v as u8 as i64,
            Self::U16 => v as u16 as i64,
            Self::U32 => v as u32 as i64,
            _ => v,
        }
    }
}

/// Pre-classified hot scalar/numeric/memory/control primitives dispatched directly from `hsc_prim`
/// without `PRIM_SLACK`, string matching, or recursive alias resolution.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NumOp {
    // Int# (used directly or as the base of sized Int8/16/32/64 aliases)
    AddInt,
    SubInt,
    MulInt,
    QuotInt,
    RemInt,
    AndInt,
    OrInt,
    XorInt,
    EqInt,
    NeInt,
    LtInt,
    LeInt,
    GtInt,
    GeInt,
    ShiftLInt,
    ShiftRAInt,
    ShiftRLInt,
    NegateInt,
    NotInt,
    Identity,
    Chr,
    // Pair / wide Int# & Word# arithmetic
    QuotRemInt,
    QuotRemWord,
    AddIntC,
    SubIntC,
    MulIntMayOflo,
    PlusWord2,
    TimesWord2,
    QuotRemWord2,
    TimesInt2,
    AddWordC,
    SubWordC,
    // Word#
    AddWord,
    SubWord,
    MulWord,
    QuotWord,
    RemWord,
    AndWord,
    OrWord,
    XorWord,
    EqWord,
    NeWord,
    LtWord,
    LeWord,
    GtWord,
    GeWord,
    ShiftLWord,
    ShiftRLWord,
    NotWord,
    PopCnt,
    Clz,
    Ctz,
    ByteSwap,
    BitReverse,
    // Char#
    EqChar,
    NeChar,
    LtChar,
    LeChar,
    GtChar,
    GeChar,
    // Double#
    AddD,
    SubD,
    MulD,
    DivD,
    EqD,
    NeD,
    LtD,
    LeD,
    GtD,
    GeD,
    NegD,
    AbsD,
    SqrtD,
    Int2Double,
    Word2Double,
    Double2Int,
    // Float# & bit casts
    AddF,
    SubF,
    MulF,
    DivF,
    EqF,
    NeF,
    LtF,
    LeF,
    GtF,
    GeF,
    NegF,
    AbsF,
    SqrtF,
    Float2Double,
    Double2Float,
    Int2Float,
    Word2Float,
    Float2Int,
    CastDoubleToWord64,
    CastWord64ToDouble,
    CastFloatToWord32,
    CastWord32ToFloat,
    // Element accesses on ByteArray# and Addr# (aligned & unaligned, width/type in `Narrow`)
    IndexByteArray,
    IndexByteArrayUnaligned,
    IndexOffAddr,
    IndexOffAddrUnaligned,
    ReadByteArray,
    ReadByteArrayUnaligned,
    ReadOffAddr,
    ReadOffAddrUnaligned,
    WriteByteArray,
    WriteByteArrayUnaligned,
    WriteOffAddr,
    WriteOffAddrUnaligned,
    // Atomic & memory helpers not covered by MemOp
    FetchAddIntArray,
    FetchSubIntArray,
    FetchAndIntArray,
    FetchNandIntArray,
    FetchOrIntArray,
    FetchXorIntArray,
    FetchAddWordAddr,
    FetchSubWordAddr,
    FetchAndWordAddr,
    FetchNandWordAddr,
    FetchOrWordAddr,
    FetchXorWordAddr,
    AtomicReadIntArray,
    AtomicWriteIntArray,
    AtomicReadWordAddr,
    AtomicWriteWordAddr,
    AtomicExchangeWordAddr,
    CasIntArray,
    AtomicCasWordAddr,
    CasArray,
    AtomicModifyMutVar2,
    AtomicModifyMutVar_,
    IsByteArrayPinned,
    SetAddrRange,
    NewAlignedPinnedByteArray,
    // Hot zero-alloc / control misc ops
    TagToEnum,
    DataToTag,
    PtrEq,
    NoOpUnit,
    UnsafeCoerce,
    RunRW,
    KeepAlive,
}

impl NumOp {
    /// Classifies a primitive name (including element accesses, atomics, `sized_alias` targets,
    /// bit ops, and narrowing conversions).
    pub(super) fn classify(name: &str) -> Option<(Self, Narrow)> {
        if let Some(op) = Self::classify_base(name) {
            return Some((op, Narrow::None));
        }
        // Sized bit ops (`popCnt8/16/32#`, `clz8/16/32#`, `ctz8/16/32#`, `byteSwap16/32#`, `bitReverse8/16/32/64#`).
        if let Some(pair) = Self::classify_sized_bit_op(name) {
            return Some(pair);
        }
        // Narrowing and identity conversions directly in `NumOp`.
        let narrow = match name {
            "intToInt8#" | "word8ToInt8#" | "int8ToInt8#" | "narrow8Int#" => Some(Narrow::I8),
            "intToInt16#" | "word16ToInt16#" | "int16ToInt16#" | "narrow16Int#" => Some(Narrow::I16),
            "intToInt32#" | "word32ToInt32#" | "int32ToInt32#" | "narrow32Int#" => Some(Narrow::I32),
            "wordToWord8#" | "int8ToWord8#" | "word8ToWord8#" | "narrow8Word#" => Some(Narrow::U8),
            "wordToWord16#" | "int16ToWord16#" | "word16ToWord16#" | "narrow16Word#" => Some(Narrow::U16),
            "wordToWord32#" | "int32ToWord32#" | "word32ToWord32#" | "narrow32Word#" => Some(Narrow::U32),
            "wordToWord64#" | "word64ToWord#" | "int64ToWord64#" | "word64ToInt64#" | "intToInt64#"
            | "int64ToInt#" | "word8ToWord#" | "word16ToWord#" | "word32ToWord#" | "int8ToInt#"
            | "int16ToInt#" | "int32ToInt#" | "word8ToInt#" | "word16ToInt#" | "word32ToInt#"
            | "word64ToInt#" | "int64ToWord#" | "word64ToWord64#" | "int64ToInt64#" => Some(Narrow::None),
            _ => None,
        };
        if let Some(n) = narrow {
            return Some((Self::Identity, n));
        }
        // Atomic CAS on byte arrays / addresses (width in `Narrow`).
        match name {
            "casIntArray#" | "casInt64Array#" => return Some((Self::CasIntArray, Narrow::I64)),
            "casInt32Array#" => return Some((Self::CasIntArray, Narrow::I32)),
            "casInt16Array#" => return Some((Self::CasIntArray, Narrow::I16)),
            "casInt8Array#" => return Some((Self::CasIntArray, Narrow::I8)),
            "atomicCasWordAddr#" | "atomicCasWord64Addr#" => return Some((Self::AtomicCasWordAddr, Narrow::U64)),
            "atomicCasWord32Addr#" => return Some((Self::AtomicCasWordAddr, Narrow::U32)),
            "atomicCasWord16Addr#" => return Some((Self::AtomicCasWordAddr, Narrow::U16)),
            "atomicCasWord8Addr#" => return Some((Self::AtomicCasWordAddr, Narrow::U8)),
            _ => {}
        }
        // Element accesses (`index/read/write` on `ByteArray#` / `Addr#`, aligned and unaligned)
        // that were not already classified into `MemOp` (notably `indexInt16OffAddr#`,
        // `indexInt32OffAddr#`, `indexInt8OffAddr#`, `indexWord32OffAddr#`, `indexInt*Array#`,
        // `indexWord8ArrayAs*#`, `indexWord8OffAddrAs*#`, `Float#`/`Double#` off-addr, etc.).
        if let Some(pair) = Self::classify_element_access(name) {
            return Some(pair);
        }
        if let Some(pair) = match name {
            "quotRemInt8#" => Some((Self::QuotRemInt, Narrow::I8)),
            "quotRemInt16#" => Some((Self::QuotRemInt, Narrow::I16)),
            "quotRemInt32#" => Some((Self::QuotRemInt, Narrow::I32)),
            _ => None,
        } {
            return Some(pair);
        }
        // Sized `Int8/16/32/64` and `Word8/16/32/64` aliases.
        if let Some((base, n)) = crate::interp::prims_ghc::sized_alias(name) {
            if let Some(op) = Self::classify_base(base) {
                return Some((op, Narrow::from_name(n)));
            }
        }
        None
    }

    fn classify_sized_bit_op(name: &str) -> Option<(Self, Narrow)> {
        Some(match name {
            "popCnt8#" => (Self::PopCnt, Narrow::U8),
            "popCnt16#" => (Self::PopCnt, Narrow::U16),
            "popCnt32#" => (Self::PopCnt, Narrow::U32),
            "clz8#" => (Self::Clz, Narrow::U8),
            "clz16#" => (Self::Clz, Narrow::U16),
            "clz32#" => (Self::Clz, Narrow::U32),
            "ctz8#" => (Self::Ctz, Narrow::U8),
            "ctz16#" => (Self::Ctz, Narrow::U16),
            "ctz32#" => (Self::Ctz, Narrow::U32),
            "byteSwap16#" => (Self::ByteSwap, Narrow::U16),
            "byteSwap32#" => (Self::ByteSwap, Narrow::U32),
            "bitReverse8#" => (Self::BitReverse, Narrow::U8),
            "bitReverse16#" => (Self::BitReverse, Narrow::U16),
            "bitReverse32#" => (Self::BitReverse, Narrow::U32),
            "bitReverse64#" => (Self::BitReverse, Narrow::None),
            _ => return None,
        })
    }

    fn classify_element_access(name: &str) -> Option<(Self, Narrow)> {
        let (access, rest) = if let Some(r) = name.strip_prefix("index") {
            (0u8, r)
        } else if let Some(r) = name.strip_prefix("read") {
            (1u8, r)
        } else if let Some(r) = name.strip_prefix("write") {
            (2u8, r)
        } else {
            return None;
        };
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
        let kind = Narrow::elem_from_name(elem)?;
        let op = match (access, on_addr, unaligned) {
            (0, false, false) => Self::IndexByteArray,
            (0, false, true) => Self::IndexByteArrayUnaligned,
            (0, true, false) => Self::IndexOffAddr,
            (0, true, true) => Self::IndexOffAddrUnaligned,
            (1, false, false) => Self::ReadByteArray,
            (1, false, true) => Self::ReadByteArrayUnaligned,
            (1, true, false) => Self::ReadOffAddr,
            (1, true, true) => Self::ReadOffAddrUnaligned,
            (2, false, false) => Self::WriteByteArray,
            (2, false, true) => Self::WriteByteArrayUnaligned,
            (2, true, false) => Self::WriteOffAddr,
            _ => Self::WriteOffAddrUnaligned,
        };
        Some((op, kind))
    }

    fn classify_base(name: &str) -> Option<Self> {
        Some(match name {
            "+#" => Self::AddInt,
            "-#" => Self::SubInt,
            "*#" => Self::MulInt,
            "quotInt#" => Self::QuotInt,
            "remInt#" => Self::RemInt,
            "andI#" => Self::AndInt,
            "orI#" => Self::OrInt,
            "xorI#" => Self::XorInt,
            "==#" => Self::EqInt,
            "/=#" => Self::NeInt,
            "<#" => Self::LtInt,
            "<=#" => Self::LeInt,
            ">#" => Self::GtInt,
            ">=#" => Self::GeInt,
            "uncheckedIShiftL#" => Self::ShiftLInt,
            "uncheckedIShiftRA#" => Self::ShiftRAInt,
            "uncheckedIShiftRL#" => Self::ShiftRLInt,
            "negateInt#" => Self::NegateInt,
            "notI#" | "not#" => Self::NotInt,
            "int2Word#" | "word2Int#" | "ord#" => Self::Identity,
            "chr#" => Self::Chr,
            "quotRemInt#" => Self::QuotRemInt,
            "quotRemWord#" => Self::QuotRemWord,
            "addIntC#" => Self::AddIntC,
            "subIntC#" => Self::SubIntC,
            "mulIntMayOflo#" => Self::MulIntMayOflo,
            "plusWord2#" => Self::PlusWord2,
            "timesWord2#" => Self::TimesWord2,
            "quotRemWord2#" => Self::QuotRemWord2,
            "timesInt2#" => Self::TimesInt2,
            "addWordC#" => Self::AddWordC,
            "subWordC#" => Self::SubWordC,
            "plusWord#" => Self::AddWord,
            "minusWord#" => Self::SubWord,
            "timesWord#" => Self::MulWord,
            "quotWord#" => Self::QuotWord,
            "remWord#" => Self::RemWord,
            "and#" => Self::AndWord,
            "or#" => Self::OrWord,
            "xor#" => Self::XorWord,
            "eqWord#" => Self::EqWord,
            "neWord#" => Self::NeWord,
            "ltWord#" => Self::LtWord,
            "leWord#" => Self::LeWord,
            "gtWord#" => Self::GtWord,
            "geWord#" => Self::GeWord,
            "uncheckedShiftL#" => Self::ShiftLWord,
            "uncheckedShiftRL#" => Self::ShiftRLWord,
            "not#w" => Self::NotWord,
            "popCnt#" | "popCnt64#" => Self::PopCnt,
            "clz#" | "clz64#" => Self::Clz,
            "ctz#" | "ctz64#" => Self::Ctz,
            "byteSwap#" | "byteSwap64#" => Self::ByteSwap,
            "bitReverse#" => Self::BitReverse,
            "eqChar#" => Self::EqChar,
            "neChar#" => Self::NeChar,
            "ltChar#" => Self::LtChar,
            "leChar#" => Self::LeChar,
            "gtChar#" => Self::GtChar,
            "geChar#" => Self::GeChar,
            "+##" => Self::AddD,
            "-##" => Self::SubD,
            "*##" => Self::MulD,
            "/##" => Self::DivD,
            "==##" => Self::EqD,
            "/=##" => Self::NeD,
            "<##" => Self::LtD,
            "<=##" => Self::LeD,
            ">##" => Self::GtD,
            ">=##" => Self::GeD,
            "negateDouble#" => Self::NegD,
            "fabsDouble#" => Self::AbsD,
            "sqrtDouble#" => Self::SqrtD,
            "int2Double#" => Self::Int2Double,
            "word2Double#" => Self::Word2Double,
            "double2Int#" => Self::Double2Int,
            "plusFloat#" | "+#f" => Self::AddF,
            "minusFloat#" | "-#f" => Self::SubF,
            "timesFloat#" | "*#f" => Self::MulF,
            "divideFloat#" | "/#f" => Self::DivF,
            "eqFloat#" | "==#f" => Self::EqF,
            "neFloat#" | "/=#f" => Self::NeF,
            "ltFloat#" | "<#f" => Self::LtF,
            "leFloat#" | "<=#f" => Self::LeF,
            "gtFloat#" | ">#f" => Self::GtF,
            "geFloat#" | ">=#f" => Self::GeF,
            "negateFloat#" => Self::NegF,
            "fabsFloat#" => Self::AbsF,
            "sqrtFloat#" => Self::SqrtF,
            "float2Double#" => Self::Float2Double,
            "double2Float#" => Self::Double2Float,
            "int2Float#" => Self::Int2Float,
            "word2Float#" => Self::Word2Float,
            "float2Int#" => Self::Float2Int,
            "castDoubleToWord64#" => Self::CastDoubleToWord64,
            "castWord64ToDouble#" => Self::CastWord64ToDouble,
            "castFloatToWord32#" => Self::CastFloatToWord32,
            "castWord32ToFloat#" => Self::CastWord32ToFloat,
            "fetchAddIntArray#" => Self::FetchAddIntArray,
            "fetchSubIntArray#" => Self::FetchSubIntArray,
            "fetchAndIntArray#" => Self::FetchAndIntArray,
            "fetchNandIntArray#" => Self::FetchNandIntArray,
            "fetchOrIntArray#" => Self::FetchOrIntArray,
            "fetchXorIntArray#" => Self::FetchXorIntArray,
            "fetchAddWordAddr#" => Self::FetchAddWordAddr,
            "fetchSubWordAddr#" => Self::FetchSubWordAddr,
            "fetchAndWordAddr#" => Self::FetchAndWordAddr,
            "fetchNandWordAddr#" => Self::FetchNandWordAddr,
            "fetchOrWordAddr#" => Self::FetchOrWordAddr,
            "fetchXorWordAddr#" => Self::FetchXorWordAddr,
            "atomicReadIntArray#" => Self::AtomicReadIntArray,
            "atomicWriteIntArray#" => Self::AtomicWriteIntArray,
            "atomicReadWordAddr#" => Self::AtomicReadWordAddr,
            "atomicWriteWordAddr#" => Self::AtomicWriteWordAddr,
            "atomicExchangeWordAddr#" => Self::AtomicExchangeWordAddr,
            "casArray#" | "casSmallArray#" => Self::CasArray,
            "atomicModifyMutVar2#" => Self::AtomicModifyMutVar2,
            "atomicModifyMutVar_#" => Self::AtomicModifyMutVar_,
            "isByteArrayPinned#" | "isMutableByteArrayPinned#" => Self::IsByteArrayPinned,
            "setAddrRange#" => Self::SetAddrRange,
            "newAlignedPinnedByteArray#" => Self::NewAlignedPinnedByteArray,
            "tagToEnum#" => Self::TagToEnum,
            "dataToTag#" => Self::DataToTag,
            "reallyUnsafePtrEquality#" | "reallyUnsafePtrEquality" | "unsafePtrEquality#" => Self::PtrEq,
            "noDuplicate#" | "touch#" | "realWorld#" | "proxy#" | "void#" | "labelThread#" => Self::NoOpUnit,
            "unsafeCoerce" | "unsafeCoerce#" | "coerce" | "lazy" | "oneShot" | "inline" | "noinline" => {
                Self::UnsafeCoerce
            }
            "runRW#" => Self::RunRW,
            "keepAlive#" => Self::KeepAlive,
            _ => return None,
        })
    }

    #[inline(always)]
    fn run_element_read<const ON_ADDR: bool, const UNALIGNED: bool, const IS_READ: bool>(
        elem: Narrow,
        m: &mut Machine,
    ) -> Word {
        if force_fast(m, 0).is_none() {
            return 0;
        }
        let Some(index) = i_fast(m, 1) else { return 0 };
        let target = m.args[0];
        let scale = if UNALIGNED { 1 } else { elem.elem_width() };
        let addr = if ON_ADDR {
            let base = heap::untag(m.heap_get(target, 1));
            let base_off = m.heap_get(target, 2) as i64;
            if base == 0 {
                base_off.wrapping_add(index.wrapping_mul(scale))
            } else {
                (base.wrapping_add(8) as i64).wrapping_add(base_off).wrapping_add(index.wrapping_mul(scale))
            }
        } else {
            (heap::untag(target).wrapping_add(8) as i64).wrapping_add(index.wrapping_mul(scale))
        };
        // Read bytes into a scalar before any allocation (which may trigger GC and move `target`).
        if IS_READ && m.hp + 48 > m.hplim {
            // Reserve up front for both the boxed element (max 3 words) and `state_pair` (3 words)
            // AFTER reading the bytes below.
            match elem {
                Narrow::I8 => {
                    let v = unsafe { *(addr as *const i8) as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::I16 => {
                    let v = unsafe { (addr as *const i16).read_unaligned() as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::I32 => {
                    let v = unsafe { (addr as *const i32).read_unaligned() as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::I64 | Narrow::None => {
                    let v = unsafe { (addr as *const i64).read_unaligned() };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::U8 => {
                    let v = unsafe { *(addr as *const u8) as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::U16 => {
                    let v = unsafe { (addr as *const u16).read_unaligned() as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::U32 => {
                    let v = unsafe { (addr as *const u32).read_unaligned() as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::U64 => {
                    let v = unsafe { (addr as *const u64).read_unaligned() as i64 };
                    m.reserve(6);
                    let r = int_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::Char8 => {
                    let v = unsafe { *(addr as *const u8) as u32 };
                    m.reserve(6);
                    let r = super::prims::char_code_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::Char32 => {
                    let v = unsafe { (addr as *const u32).read_unaligned() };
                    m.reserve(6);
                    let r = super::prims::char_code_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::F32 => {
                    let v = unsafe { f32::from_bits((addr as *const u32).read_unaligned()) as f64 };
                    m.reserve(6);
                    let r = double_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::F64 => {
                    let v = unsafe { f64::from_bits((addr as *const u64).read_unaligned()) };
                    m.reserve(6);
                    let r = double_value(m, v);
                    return state_pair_fast(m, r);
                }
                Narrow::Addr => {
                    let bits = unsafe { (addr as *const u64).read_unaligned() };
                    m.reserve(6);
                    let a = m.alloc(3);
                    m.heap_set(a, heap::header(kind::ADDR, 2, 0));
                    m.heap_set(a + 8, 0);
                    m.heap_set(a + 16, bits);
                    return state_pair_fast(m, heap::tag_ptr(a, 1));
                }
            }
        }
        // SAFETY: the element lies within the live byte array or address memory.
        let v = match elem {
            Narrow::I8 => int_value(m, unsafe { *(addr as *const i8) as i64 }),
            Narrow::I16 => int_value(m, unsafe { (addr as *const i16).read_unaligned() as i64 }),
            Narrow::I32 => int_value(m, unsafe { (addr as *const i32).read_unaligned() as i64 }),
            Narrow::I64 | Narrow::None => int_value(m, unsafe { (addr as *const i64).read_unaligned() }),
            Narrow::U8 => int_value(m, unsafe { *(addr as *const u8) as i64 }),
            Narrow::U16 => int_value(m, unsafe { (addr as *const u16).read_unaligned() as i64 }),
            Narrow::U32 => int_value(m, unsafe { (addr as *const u32).read_unaligned() as i64 }),
            Narrow::U64 => int_value(m, unsafe { (addr as *const u64).read_unaligned() as i64 }),
            Narrow::Char8 => super::prims::char_code_value(m, unsafe { *(addr as *const u8) as u32 }),
            Narrow::Char32 => super::prims::char_code_value(m, unsafe { (addr as *const u32).read_unaligned() }),
            Narrow::F32 => double_value(m, unsafe { f32::from_bits((addr as *const u32).read_unaligned()) as f64 }),
            Narrow::F64 => double_value(m, unsafe { f64::from_bits((addr as *const u64).read_unaligned()) }),
            Narrow::Addr => {
                let bits = unsafe { (addr as *const u64).read_unaligned() };
                let a = if m.hp + 24 <= m.hplim {
                    let p = m.hp;
                    m.hp = p + 24;
                    p
                } else {
                    m.alloc(3)
                };
                m.heap_set(a, heap::header(kind::ADDR, 2, 0));
                m.heap_set(a + 8, 0);
                m.heap_set(a + 16, bits);
                heap::tag_ptr(a, 1)
            }
        };
        if IS_READ { state_pair_fast(m, v) } else { v }
    }

    #[inline(always)]
    fn run_element_write<const ON_ADDR: bool, const UNALIGNED: bool>(elem: Narrow, m: &mut Machine) -> Word {
        if force_fast(m, 0).is_none() {
            return 0;
        }
        let Some(index) = i_fast(m, 1) else { return 0 };
        let Some(v) = force_fast(m, 2) else { return 0 };
        let target = m.args[0];
        let scale = if UNALIGNED { 1 } else { elem.elem_width() };
        let addr = if ON_ADDR {
            let base = heap::untag(m.heap_get(target, 1));
            let base_off = m.heap_get(target, 2) as i64;
            if base == 0 {
                base_off.wrapping_add(index.wrapping_mul(scale))
            } else {
                (base.wrapping_add(8) as i64).wrapping_add(base_off).wrapping_add(index.wrapping_mul(scale))
            }
        } else {
            (heap::untag(target).wrapping_add(8) as i64).wrapping_add(index.wrapping_mul(scale))
        };
        // SAFETY: caller ensures valid memory at the target address.
        unsafe {
            match elem {
                Narrow::I8 | Narrow::U8 | Narrow::Char8 => {
                    *(addr as *mut u8) = m.heap_get(v, 1) as u8;
                }
                Narrow::I16 | Narrow::U16 => {
                    (addr as *mut u16).write_unaligned(m.heap_get(v, 1) as u16);
                }
                Narrow::I32 | Narrow::U32 | Narrow::Char32 => {
                    (addr as *mut u32).write_unaligned(m.heap_get(v, 1) as u32);
                }
                Narrow::I64 | Narrow::U64 | Narrow::F64 | Narrow::None => {
                    (addr as *mut u64).write_unaligned(m.heap_get(v, 1));
                }
                Narrow::F32 => {
                    let bits = (f64::from_bits(m.heap_get(v, 1)) as f32).to_bits();
                    (addr as *mut u32).write_unaligned(bits);
                }
                Narrow::Addr => {
                    let bits = if heap::kind_of(m.heap_get(v, 0)) == kind::ADDR {
                        raw_addr_forced(m, v) as Word
                    } else {
                        m.heap_get(v, 1)
                    };
                    (addr as *mut u64).write_unaligned(bits);
                }
            }
        }
        super::prims_mem::unit(m)
    }

    #[inline]
    pub(super) fn run(self, narrow: Narrow, m: &mut Machine) -> Word {
        match self {
            // Hot element accesses (dominant in GHC's Alex/Happy tables & ByteString/Text).
            Self::IndexOffAddr => Self::run_element_read::<true, false, false>(narrow, m),
            Self::IndexOffAddrUnaligned => Self::run_element_read::<true, true, false>(narrow, m),
            Self::IndexByteArray => Self::run_element_read::<false, false, false>(narrow, m),
            Self::IndexByteArrayUnaligned => Self::run_element_read::<false, true, false>(narrow, m),
            Self::ReadOffAddr => Self::run_element_read::<true, false, true>(narrow, m),
            Self::ReadByteArray => Self::run_element_read::<false, false, true>(narrow, m),
            Self::WriteOffAddr => Self::run_element_write::<true, false>(narrow, m),
            Self::WriteByteArray => Self::run_element_write::<false, false>(narrow, m),

            Self::AddInt | Self::SubInt | Self::MulInt | Self::QuotInt | Self::RemInt
            | Self::AndInt | Self::OrInt | Self::XorInt
            | Self::EqInt | Self::NeInt | Self::LtInt | Self::LeInt | Self::GtInt | Self::GeInt
            | Self::ShiftLInt | Self::ShiftRAInt | Self::ShiftRLInt => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let r = match self {
                    Self::AddInt => a.wrapping_add(b),
                    Self::SubInt => a.wrapping_sub(b),
                    Self::MulInt => a.wrapping_mul(b),
                    Self::QuotInt => {
                        if b == 0 {
                            return 0;
                        }
                        a.wrapping_div(b)
                    }
                    Self::RemInt => {
                        if b == 0 {
                            return 0;
                        }
                        a.wrapping_rem(b)
                    }
                    Self::AndInt => a & b,
                    Self::OrInt => a | b,
                    Self::XorInt => a ^ b,
                    Self::EqInt => (a == b) as i64,
                    Self::NeInt => (a != b) as i64,
                    Self::LtInt => (a < b) as i64,
                    Self::LeInt => (a <= b) as i64,
                    Self::GtInt => (a > b) as i64,
                    Self::GeInt => (a >= b) as i64,
                    Self::ShiftLInt => a.wrapping_shl(b as u32),
                    Self::ShiftRAInt => a.wrapping_shr(b as u32),
                    _ => ((a as u64).wrapping_shr(b as u32)) as i64,
                };
                int_value(m, narrow.apply(r))
            }
            Self::AddWord | Self::SubWord | Self::MulWord | Self::QuotWord | Self::RemWord
            | Self::AndWord | Self::OrWord | Self::XorWord
            | Self::EqWord | Self::NeWord | Self::LtWord | Self::LeWord | Self::GtWord | Self::GeWord
            | Self::ShiftLWord | Self::ShiftRLWord => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let (a, b) = (a as u64, b as u64);
                let r = match self {
                    Self::AddWord => a.wrapping_add(b) as i64,
                    Self::SubWord => a.wrapping_sub(b) as i64,
                    Self::MulWord => a.wrapping_mul(b) as i64,
                    Self::QuotWord => {
                        if b == 0 {
                            return 0;
                        }
                        (a / b) as i64
                    }
                    Self::RemWord => {
                        if b == 0 {
                            return 0;
                        }
                        (a % b) as i64
                    }
                    Self::AndWord => (a & b) as i64,
                    Self::OrWord => (a | b) as i64,
                    Self::XorWord => (a ^ b) as i64,
                    Self::EqWord => (a == b) as i64,
                    Self::NeWord => (a != b) as i64,
                    Self::LtWord => (a < b) as i64,
                    Self::LeWord => (a <= b) as i64,
                    Self::GtWord => (a > b) as i64,
                    Self::GeWord => (a >= b) as i64,
                    Self::ShiftLWord => a.wrapping_shl(b as u32) as i64,
                    _ => a.wrapping_shr(b as u32) as i64,
                };
                int_value(m, narrow.apply(r))
            }
            Self::NegateInt | Self::NotInt | Self::Identity | Self::NotWord => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                let r = match self {
                    Self::NegateInt => a.wrapping_neg(),
                    Self::NotInt | Self::NotWord => !a,
                    _ => a,
                };
                int_value(m, narrow.apply(r))
            }
            Self::Chr => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                super::prims::char_code_value(m, a as u32)
            }
            Self::EqChar | Self::NeChar | Self::LtChar | Self::LeChar | Self::GtChar | Self::GeChar => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let (a, b) = (a as u32, b as u32);
                let t = match self {
                    Self::EqChar => a == b,
                    Self::NeChar => a != b,
                    Self::LtChar => a < b,
                    Self::LeChar => a <= b,
                    Self::GtChar => a > b,
                    _ => a >= b,
                };
                int_value(m, t as i64)
            }
            Self::TagToEnum => {
                let Some(n) = i_fast(m, 0) else { return 0 };
                super::prims::bool_value(n != 0)
            }
            Self::DataToTag => {
                let Some(v) = force_fast(m, 0) else { return 0 };
                let tag = crate::interp::prims::con_tag(m.con_name(v));
                int_value(m, tag)
            }
            Self::PtrEq => int_value(m, (heap::untag(m.args[0]) == heap::untag(m.args[1])) as i64),
            Self::NoOpUnit => super::prims_mem::unit(m),
            Self::UnsafeCoerce => force_fast(m, 0).unwrap_or(0),
            _ => self.run_cold(narrow, m),
        }
    }

    #[cold]
    #[inline(never)]
    fn run_cold(self, narrow: Narrow, m: &mut Machine) -> Word {
        match self {
            Self::ReadOffAddrUnaligned => Self::run_element_read::<true, true, true>(narrow, m),
            Self::ReadByteArrayUnaligned => Self::run_element_read::<false, true, true>(narrow, m),
            Self::WriteOffAddrUnaligned => Self::run_element_write::<true, true>(narrow, m),
            Self::WriteByteArrayUnaligned => Self::run_element_write::<false, true>(narrow, m),
            Self::QuotRemInt | Self::QuotRemWord => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                if b == 0 {
                    return 0;
                }
                let (q, r) = if matches!(self, Self::QuotRemInt) {
                    (narrow.apply(a.wrapping_div(b)), a.wrapping_rem(b))
                } else {
                    (((a as u64) / (b as u64)) as i64, ((a as u64) % (b as u64)) as i64)
                };
                if m.hp + 56 > m.hplim {
                    m.reserve(7);
                }
                let qv = int_value(m, q);
                let rv = int_value(m, r);
                con_pair(m, qv, rv)
            }
            Self::AddIntC | Self::SubIntC | Self::AddWordC | Self::SubWordC => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let (r, o) = match self {
                    Self::AddIntC => a.overflowing_add(b),
                    Self::SubIntC => a.overflowing_sub(b),
                    Self::AddWordC => {
                        let (r, c) = (a as u64).overflowing_add(b as u64);
                        (r as i64, c)
                    }
                    _ => {
                        let (r, c) = (a as u64).overflowing_sub(b as u64);
                        (r as i64, c)
                    }
                };
                if m.hp + 56 > m.hplim {
                    m.reserve(7);
                }
                let rv = int_value(m, r);
                let ov = int_value(m, o as i64);
                con_pair(m, rv, ov)
            }
            Self::MulIntMayOflo => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let r = (a as i128) * (b as i128);
                int_value(m, (r > i64::MAX as i128 || r < i64::MIN as i128) as i64)
            }
            Self::PlusWord2 | Self::TimesWord2 => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let p = if matches!(self, Self::TimesWord2) {
                    (a as u64 as u128) * (b as u64 as u128)
                } else {
                    (a as u64 as u128) + (b as u64 as u128)
                };
                if m.hp + 56 > m.hplim {
                    m.reserve(7);
                }
                let hi = int_value(m, (p >> 64) as i64);
                let lo = int_value(m, p as u64 as i64);
                con_pair(m, hi, lo)
            }
            Self::QuotRemWord2 => {
                let (Some(a), Some(b), Some(d)) = (i_fast(m, 0), i_fast(m, 1), i_fast(m, 2)) else {
                    return 0;
                };
                let d = d as u64 as u128;
                if d == 0 {
                    m.exc = m.error_value("divide by zero");
                    return 0;
                }
                let n = ((a as u64 as u128) << 64) | (b as u64 as u128);
                if m.hp + 56 > m.hplim {
                    m.reserve(7);
                }
                let q = int_value(m, (n / d) as u64 as i64);
                let r = int_value(m, (n % d) as u64 as i64);
                con_pair(m, q, r)
            }
            Self::TimesInt2 => {
                let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let p = (a as i128) * (b as i128);
                let (hi, lo) = ((p >> 64) as i64, p as u64 as i64);
                let needed = (hi != (lo >> 63)) as i64;
                if m.hp + 80 > m.hplim {
                    m.reserve(10);
                }
                let nv = int_value(m, needed);
                let hv = int_value(m, hi);
                let lv = int_value(m, lo);
                super::prims::con3_id(m, super::prims::CON_TRIPLE, nv, hv, lv)
            }
            Self::PopCnt | Self::Clz | Self::Ctz | Self::ByteSwap | Self::BitReverse => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                let w = narrow.bit_width();
                let x = if w == 64 { a as u64 } else { (a as u64) & ((1u64 << w) - 1) };
                let r = match self {
                    Self::PopCnt => x.count_ones() as i64,
                    Self::Clz => (x.leading_zeros() - (64 - w)) as i64,
                    Self::Ctz => x.trailing_zeros().min(w) as i64,
                    Self::ByteSwap => (x.swap_bytes() >> (64 - w)) as i64,
                    _ => (x.reverse_bits() >> (64 - w)) as i64,
                };
                int_value(m, r)
            }
            Self::AddD | Self::SubD | Self::MulD | Self::DivD => {
                let (Some(a), Some(b)) = (d_fast(m, 0), d_fast(m, 1)) else { return 0 };
                let x = match self {
                    Self::AddD => a + b,
                    Self::SubD => a - b,
                    Self::MulD => a * b,
                    _ => a / b,
                };
                double_value(m, x)
            }
            Self::EqD | Self::NeD | Self::LtD | Self::LeD | Self::GtD | Self::GeD => {
                let (Some(a), Some(b)) = (d_fast(m, 0), d_fast(m, 1)) else { return 0 };
                let t = match self {
                    Self::EqD => a == b,
                    Self::NeD => a != b,
                    Self::LtD => a < b,
                    Self::LeD => a <= b,
                    Self::GtD => a > b,
                    _ => a >= b,
                };
                int_value(m, t as i64)
            }
            Self::NegD | Self::AbsD | Self::SqrtD => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                let r = match self {
                    Self::NegD => -x,
                    Self::AbsD => x.abs(),
                    _ => x.sqrt(),
                };
                double_value(m, r)
            }
            Self::Int2Double => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, a as f64)
            }
            Self::Word2Double => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, (a as u64) as f64)
            }
            Self::Double2Int => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                int_value(m, crate::interp::prims_ghc::double_to_int(x))
            }
            Self::AddF | Self::SubF | Self::MulF | Self::DivF => {
                let (Some(a), Some(b)) = (d_fast(m, 0), d_fast(m, 1)) else { return 0 };
                let (a, b) = (a as f32, b as f32);
                let x = match self {
                    Self::AddF => a + b,
                    Self::SubF => a - b,
                    Self::MulF => a * b,
                    _ => a / b,
                };
                double_value(m, x as f64)
            }
            Self::EqF | Self::NeF | Self::LtF | Self::LeF | Self::GtF | Self::GeF => {
                let (Some(a), Some(b)) = (d_fast(m, 0), d_fast(m, 1)) else { return 0 };
                let (a, b) = (a as f32, b as f32);
                let t = match self {
                    Self::EqF => a == b,
                    Self::NeF => a != b,
                    Self::LtF => a < b,
                    Self::LeF => a <= b,
                    Self::GtF => a > b,
                    _ => a >= b,
                };
                int_value(m, t as i64)
            }
            Self::NegF | Self::AbsF | Self::SqrtF | Self::Float2Double | Self::Double2Float => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                let xf = x as f32;
                let rf = match self {
                    Self::NegF => -xf,
                    Self::AbsF => xf.abs(),
                    Self::SqrtF => xf.sqrt(),
                    _ => xf,
                };
                double_value(m, rf as f64)
            }
            Self::Int2Float => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, a as f32 as f64)
            }
            Self::Word2Float => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, (a as u64) as f32 as f64)
            }
            Self::Float2Int => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                int_value(m, crate::interp::prims_ghc::float_to_int(x as f32))
            }
            Self::CastDoubleToWord64 => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                int_value(m, x.to_bits() as i64)
            }
            Self::CastWord64ToDouble => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, f64::from_bits(a as u64))
            }
            Self::CastFloatToWord32 => {
                let Some(x) = d_fast(m, 0) else { return 0 };
                int_value(m, (x as f32).to_bits() as u64 as i64)
            }
            Self::CastWord32ToFloat => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                double_value(m, f32::from_bits(a as u32) as f64)
            }
            // Atomic fetch-op on IntArray# (args: arr, idx, val) and WordAddr# (args: addr, val)
            Self::FetchAddIntArray | Self::FetchSubIntArray | Self::FetchAndIntArray
            | Self::FetchNandIntArray | Self::FetchOrIntArray | Self::FetchXorIntArray => {
                let Some(v) = i_fast(m, 2) else { return 0 };
                let Some(idx) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = (heap::untag(m.args[0]).wrapping_add(8).wrapping_add((idx.wrapping_mul(8)) as Word)) as *mut u64;
                let vu = v as u64;
                let old = if super::smp::is_active() && (p as usize) % 8 == 0 {
                    // SAFETY: `p` is 8-byte aligned and valid per caller contract.
                    let a = unsafe { &*(p as *const std::sync::atomic::AtomicU64) };
                    match self {
                        Self::FetchAddIntArray => a.fetch_add(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchSubIntArray => a.fetch_sub(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchAndIntArray => a.fetch_and(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchNandIntArray => a.fetch_nand(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchOrIntArray => a.fetch_or(vu, std::sync::atomic::Ordering::SeqCst),
                        _ => a.fetch_xor(vu, std::sync::atomic::Ordering::SeqCst),
                    }
                } else {
                    // SAFETY: caller ensures valid memory at element offset `idx`.
                    let old = unsafe { p.read_unaligned() };
                    let new = match self {
                        Self::FetchAddIntArray => old.wrapping_add(vu),
                        Self::FetchSubIntArray => old.wrapping_sub(vu),
                        Self::FetchAndIntArray => old & vu,
                        Self::FetchNandIntArray => !(old & vu),
                        Self::FetchOrIntArray => old | vu,
                        _ => old ^ vu,
                    };
                    unsafe { p.write_unaligned(new) };
                    old
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, old as i64);
                state_pair_fast(m, r)
            }
            Self::FetchAddWordAddr | Self::FetchSubWordAddr | Self::FetchAndWordAddr
            | Self::FetchNandWordAddr | Self::FetchOrWordAddr | Self::FetchXorWordAddr => {
                let Some(v) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = raw_addr_forced(m, m.args[0]) as *mut u64;
                let vu = v as u64;
                let old = if super::smp::is_active() && (p as usize) % 8 == 0 {
                    // SAFETY: `p` is 8-byte aligned and valid per caller contract.
                    let a = unsafe { &*(p as *const std::sync::atomic::AtomicU64) };
                    match self {
                        Self::FetchAddWordAddr => a.fetch_add(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchSubWordAddr => a.fetch_sub(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchAndWordAddr => a.fetch_and(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchNandWordAddr => a.fetch_nand(vu, std::sync::atomic::Ordering::SeqCst),
                        Self::FetchOrWordAddr => a.fetch_or(vu, std::sync::atomic::Ordering::SeqCst),
                        _ => a.fetch_xor(vu, std::sync::atomic::Ordering::SeqCst),
                    }
                } else {
                    // SAFETY: caller ensures valid memory at `p`.
                    let old = unsafe { p.read_unaligned() };
                    let new = match self {
                        Self::FetchAddWordAddr => old.wrapping_add(vu),
                        Self::FetchSubWordAddr => old.wrapping_sub(vu),
                        Self::FetchAndWordAddr => old & vu,
                        Self::FetchNandWordAddr => !(old & vu),
                        Self::FetchOrWordAddr => old | vu,
                        _ => old ^ vu,
                    };
                    unsafe { p.write_unaligned(new) };
                    old
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, old as i64);
                state_pair_fast(m, r)
            }
            Self::AtomicReadIntArray => {
                let Some(idx) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = (heap::untag(m.args[0]).wrapping_add(8).wrapping_add((idx.wrapping_mul(8)) as Word)) as *const i64;
                let old = if super::smp::is_active() && (p as usize) % 8 == 0 {
                    unsafe { (*(p as *const std::sync::atomic::AtomicI64)).load(std::sync::atomic::Ordering::SeqCst) }
                } else {
                    // SAFETY: caller ensures valid memory at element offset `idx`.
                    unsafe { p.read_unaligned() }
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, old);
                state_pair_fast(m, r)
            }
            Self::AtomicWriteIntArray => {
                let Some(v) = i_fast(m, 2) else { return 0 };
                let Some(idx) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = (heap::untag(m.args[0]).wrapping_add(8).wrapping_add((idx.wrapping_mul(8)) as Word)) as *mut i64;
                if super::smp::is_active() && (p as usize) % 8 == 0 {
                    unsafe { (*(p as *const std::sync::atomic::AtomicI64)).store(v, std::sync::atomic::Ordering::SeqCst) };
                } else {
                    // SAFETY: caller ensures valid memory at element offset `idx`.
                    unsafe { p.write_unaligned(v) };
                }
                super::prims_mem::unit(m)
            }
            Self::AtomicReadWordAddr => {
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = raw_addr_forced(m, m.args[0]) as *const i64;
                let old = if super::smp::is_active() && (p as usize) % 8 == 0 {
                    unsafe { (*(p as *const std::sync::atomic::AtomicI64)).load(std::sync::atomic::Ordering::SeqCst) }
                } else {
                    unsafe { p.read_unaligned() }
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, old);
                state_pair_fast(m, r)
            }
            Self::AtomicWriteWordAddr => {
                let Some(v) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = raw_addr_forced(m, m.args[0]) as *mut i64;
                if super::smp::is_active() && (p as usize) % 8 == 0 {
                    unsafe { (*(p as *const std::sync::atomic::AtomicI64)).store(v, std::sync::atomic::Ordering::SeqCst) };
                } else {
                    unsafe { p.write_unaligned(v) };
                }
                super::prims_mem::unit(m)
            }
            Self::AtomicExchangeWordAddr => {
                let Some(v) = i_fast(m, 1) else { return 0 };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = raw_addr_forced(m, m.args[0]) as *mut i64;
                let old = if super::smp::is_active() && (p as usize) % 8 == 0 {
                    unsafe { (*(p as *const std::sync::atomic::AtomicI64)).swap(v, std::sync::atomic::Ordering::SeqCst) }
                } else {
                    let old = unsafe { p.read_unaligned() };
                    unsafe { p.write_unaligned(v) };
                    old
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, old);
                state_pair_fast(m, r)
            }
            Self::CasIntArray | Self::AtomicCasWordAddr => {
                let indexed = matches!(self, Self::CasIntArray);
                let width = narrow.elem_width() as usize;
                let k = if indexed { 2 } else { 1 };
                let (Some(old), Some(new)) = (i_fast(m, k), i_fast(m, k + 1)) else { return 0 };
                let idx = if indexed {
                    let Some(i) = i_fast(m, 1) else { return 0 };
                    i
                } else {
                    0
                };
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let p = if indexed {
                    (heap::untag(m.args[0]).wrapping_add(8).wrapping_add((idx.wrapping_mul(width as i64)) as Word)) as *mut u8
                } else {
                    raw_addr_forced(m, m.args[0])
                };
                let (old, new) = (old as u64, new as u64);
                let prev = if super::smp::is_active() && (p as usize) % width == 0 {
                    unsafe {
                        match width {
                            1 => {
                                let a = &*(p as *const std::sync::atomic::AtomicU8);
                                let cur = match a.compare_exchange(
                                    old as u8,
                                    new as u8,
                                    std::sync::atomic::Ordering::SeqCst,
                                    std::sync::atomic::Ordering::SeqCst,
                                ) {
                                    Ok(v) | Err(v) => v,
                                };
                                if indexed { cur as i8 as i64 } else { cur as i64 }
                            }
                            2 => {
                                let a = &*(p as *const std::sync::atomic::AtomicU16);
                                let cur = match a.compare_exchange(
                                    old as u16,
                                    new as u16,
                                    std::sync::atomic::Ordering::SeqCst,
                                    std::sync::atomic::Ordering::SeqCst,
                                ) {
                                    Ok(v) | Err(v) => v,
                                };
                                if indexed { cur as i16 as i64 } else { cur as i64 }
                            }
                            4 => {
                                let a = &*(p as *const std::sync::atomic::AtomicU32);
                                let cur = match a.compare_exchange(
                                    old as u32,
                                    new as u32,
                                    std::sync::atomic::Ordering::SeqCst,
                                    std::sync::atomic::Ordering::SeqCst,
                                ) {
                                    Ok(v) | Err(v) => v,
                                };
                                if indexed { cur as i32 as i64 } else { cur as i64 }
                            }
                            _ => {
                                let a = &*(p as *const std::sync::atomic::AtomicU64);
                                let cur = match a.compare_exchange(
                                    old,
                                    new,
                                    std::sync::atomic::Ordering::SeqCst,
                                    std::sync::atomic::Ordering::SeqCst,
                                ) {
                                    Ok(v) | Err(v) => v,
                                };
                                cur as i64
                            }
                        }
                    }
                } else {
                    unsafe {
                        match width {
                            1 => {
                                let cur = *p;
                                if cur == old as u8 {
                                    *p = new as u8;
                                }
                                if indexed { cur as i8 as i64 } else { cur as i64 }
                            }
                            2 => {
                                let cur = (p as *const u16).read_unaligned();
                                if cur == old as u16 {
                                    (p as *mut u16).write_unaligned(new as u16);
                                }
                                if indexed { cur as i16 as i64 } else { cur as i64 }
                            }
                            4 => {
                                let cur = (p as *const u32).read_unaligned();
                                if cur == old as u32 {
                                    (p as *mut u32).write_unaligned(new as u32);
                                }
                                if indexed { cur as i32 as i64 } else { cur as i64 }
                            }
                            _ => {
                                let cur = (p as *const u64).read_unaligned();
                                if cur == old {
                                    (p as *mut u64).write_unaligned(new);
                                }
                                cur as i64
                            }
                        }
                    }
                };
                if m.hp + 40 > m.hplim {
                    m.reserve(5);
                }
                let r = int_value(m, prev);
                state_pair_fast(m, r)
            }
            Self::CasArray => {
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                let Some(i) = i_fast(m, 1) else { return 0 };
                if m.hp + 64 > m.hplim {
                    m.reserve(8);
                }
                let (a, old, new) = (m.args[0], m.args[2], m.args[3]);
                let idx = i as usize;
                let (failed, v) = if super::smp::is_active() {
                    // SAFETY: `a` is a live 8-byte aligned mutable array; `1 + idx` is in bounds.
                    let slot = unsafe {
                        &*((heap::untag(a) as usize + 8 * (1 + idx)) as *const std::sync::atomic::AtomicU64)
                    };
                    let mut cur = slot.load(std::sync::atomic::Ordering::Acquire);
                    loop {
                        if heap::untag(cur) == heap::untag(old) {
                            match slot.compare_exchange_weak(
                                cur,
                                new,
                                std::sync::atomic::Ordering::AcqRel,
                                std::sync::atomic::Ordering::Acquire,
                            ) {
                                Ok(_) => {
                                    m.maybe_remember(a, new);
                                    break (false, new);
                                }
                                Err(actual) => cur = actual,
                            }
                        } else {
                            break (true, cur);
                        }
                    }
                } else {
                    let cur = m.heap_get(a, 1 + idx);
                    let failed = heap::untag(cur) != heap::untag(old);
                    let v = if !failed {
                        m.heap_write(a, 1 + idx, new);
                        new
                    } else {
                        cur
                    };
                    (failed, v)
                };
                let f = int_value(m, failed as i64);
                super::prims::con3_id(m, super::prims::CON_TRIPLE, 0, f, v)
            }
            Self::AtomicModifyMutVar2 => {
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                if super::smp::is_active() {
                    loop {
                        let r = m.args[0];
                        let old = m.heap_get_acquire(r, 1);
                        m.args[2] = old;
                        let f = m.args[1];
                        let Some(res) = m.apply_nested(f, &[old]) else {
                            m.args[2] = 0;
                            return 0;
                        };
                        m.args[3] = res;
                        if m.hp + 32 > m.hplim {
                            m.reserve(4);
                        }
                        let (r, old, res) = (m.args[0], m.args[2], m.args[3]);
                        let new_contents = m.heap_get(res, 1);
                        let slot = unsafe { &*((heap::untag(r) as usize + 8) as *const std::sync::atomic::AtomicU64) };
                        if slot
                            .compare_exchange(
                                old,
                                new_contents,
                                std::sync::atomic::Ordering::AcqRel,
                                std::sync::atomic::Ordering::Acquire,
                            )
                            .is_ok()
                        {
                            m.maybe_remember(r, new_contents);
                            m.args[2] = 0;
                            m.args[3] = 0;
                            return super::prims::con3_id(m, super::prims::CON_TRIPLE, 0, old, res);
                        }
                        m.args[2] = 0;
                        m.args[3] = 0;
                    }
                }
                loop {
                    let r = m.args[0];
                    let old = m.heap_get(r, 1);
                    m.args[2] = old;
                    let f = m.args[1];
                    let Some(res) = m.apply_nested(f, &[old]) else {
                        m.args[2] = 0;
                        return 0;
                    };
                    m.args[3] = res;
                    if m.hp + 32 > m.hplim {
                        m.reserve(4);
                    }
                    let (r, old, res) = (m.args[0], m.args[2], m.args[3]);
                    m.args[2] = 0;
                    m.args[3] = 0;
                    if m.heap_get(r, 1) == old {
                        let new_contents = m.heap_get(res, 1);
                        m.heap_write(r, 1, new_contents);
                        break super::prims::con3_id(m, super::prims::CON_TRIPLE, 0, old, res);
                    }
                }
            }
            Self::AtomicModifyMutVar_ => {
                if force_fast(m, 0).is_none() {
                    return 0;
                }
                if super::smp::is_active() {
                    loop {
                        let r = m.args[0];
                        let old = m.heap_get_acquire(r, 1);
                        m.args[2] = old;
                        let f = m.args[1];
                        let Some(new) = m.apply_nested(f, &[old]) else {
                            m.args[2] = 0;
                            return 0;
                        };
                        m.args[3] = new;
                        if m.hp + 32 > m.hplim {
                            m.reserve(4);
                        }
                        let (r, old, new) = (m.args[0], m.args[2], m.args[3]);
                        let slot = unsafe { &*((heap::untag(r) as usize + 8) as *const std::sync::atomic::AtomicU64) };
                        if slot
                            .compare_exchange(
                                old,
                                new,
                                std::sync::atomic::Ordering::AcqRel,
                                std::sync::atomic::Ordering::Acquire,
                            )
                            .is_ok()
                        {
                            m.maybe_remember(r, new);
                            m.args[2] = 0;
                            m.args[3] = 0;
                            return super::prims::con3_id(m, super::prims::CON_TRIPLE, 0, old, new);
                        }
                        m.args[2] = 0;
                        m.args[3] = 0;
                    }
                }
                loop {
                    let r = m.args[0];
                    let old = m.heap_get(r, 1);
                    m.args[2] = old;
                    let f = m.args[1];
                    let Some(new) = m.apply_nested(f, &[old]) else {
                        m.args[2] = 0;
                        return 0;
                    };
                    m.args[3] = new;
                    if m.hp + 32 > m.hplim {
                        m.reserve(4);
                    }
                    let (r, old, new) = (m.args[0], m.args[2], m.args[3]);
                    m.args[2] = 0;
                    m.args[3] = 0;
                    if m.heap_get(r, 1) == old {
                        m.heap_write(r, 1, new);
                        break super::prims::con3_id(m, super::prims::CON_TRIPLE, 0, old, new);
                    }
                }
            }
            Self::IsByteArrayPinned => {
                let Some(b) = force_fast(m, 0) else { return 0 };
                let pinned = if super::smp::is_active() {
                    super::smp::is_pinned(heap::untag(b))
                } else {
                    m.heap.is_pinned(b)
                };
                int_value(m, pinned as i64)
            }
            Self::SetAddrRange => {
                let (Some(n), Some(c)) = (i_fast(m, 1), i_fast(m, 2)) else { return 0 };
                let Some(a) = force_fast(m, 0) else { return 0 };
                if heap::kind_of(m.heap_get(a, 0)) == kind::ADDR {
                    let dst = raw_addr_forced(m, a);
                    unsafe { std::ptr::write_bytes(dst, c as u8, n.max(0) as usize) };
                }
                super::prims_mem::unit(m)
            }
            Self::NewAlignedPinnedByteArray => {
                let (Some(n), Some(align)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
                let b = m.alloc_pinned_bytes(n.max(0) as usize, align.max(1) as usize, true);
                super::prims_mem::state_pair_rooted(m, b)
            }
            Self::RunRW => {
                let Some(f) = force_fast(m, 0) else { return 0 };
                let Some(r) = m.apply_nested(f, &[0]) else { return 0 };
                if r != 0 && !heap::is_tagged(r) && matches!(heap::kind_of(m.heap_get_acquire(r, 0)), kind::THUNK | kind::IND) {
                    m.force(r).unwrap_or(0)
                } else {
                    r
                }
            }
            Self::KeepAlive => {
                let f = m.args[2];
                let Some(r) = m.apply_nested(f, &[0]) else { return 0 };
                if r != 0 && !heap::is_tagged(r) && matches!(heap::kind_of(m.heap_get_acquire(r, 0)), kind::THUNK | kind::IND) {
                    m.force(r).unwrap_or(0)
                } else {
                    r
                }
            }
            _ => unreachable!(),
        }
    }
}

/// Runs a numeric primitive, if `name` is one. The arguments are in the record.
pub fn run(m: &mut Machine, name: &str) -> Option<Word> {
    let r = match name {
        // ----- Int# -----
        "+#" | "-#" | "*#" | "quotInt#" | "remInt#" | "andI#" | "orI#" | "xorI#" | "==#" | "/=#" | "<#"
        | "<=#" | ">#" | ">=#" | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#" => {
            let (Some(a), Some(b)) = (i(m, 0), i(m, 1)) else { return Some(0) };
            match name {
                "+#" => int(m, a.wrapping_add(b)),
                "-#" => int(m, a.wrapping_sub(b)),
                "*#" => int(m, a.wrapping_mul(b)),
                "quotInt#" => {
                    if b == 0 {
                        return Some(0);
                    }
                    int(m, a.wrapping_div(b))
                }
                "remInt#" => {
                    if b == 0 {
                        return Some(0);
                    }
                    int(m, a.wrapping_rem(b))
                }
                "andI#" => int(m, a & b),
                "orI#" => int(m, a | b),
                "xorI#" => int(m, a ^ b),
                "==#" => bool_int(m, a == b),
                "/=#" => bool_int(m, a != b),
                "<#" => bool_int(m, a < b),
                "<=#" => bool_int(m, a <= b),
                ">#" => bool_int(m, a > b),
                ">=#" => bool_int(m, a >= b),
                "uncheckedIShiftL#" => int(m, a.wrapping_shl(b as u32)),
                "uncheckedIShiftRA#" => int(m, a.wrapping_shr(b as u32)),
                _ => int(m, ((a as u64).wrapping_shr(b as u32)) as i64),
            }
        }
        "timesWord2#" | "plusWord2#" | "quotRemWord2#" | "timesInt2#" | "addWordC#" | "subWordC#" => {
            let n = if name == "quotRemWord2#" { 3 } else { 2 };
            let mut ws = Vec::with_capacity(n);
            for k in 0..n {
                let Some(x) = w(m, k) else { return Some(0) };
                ws.push(x);
            }
            let Some(rs) = crate::interp::prims_ghc::wide_op(name, &ws) else {
                m.exc = m.error_value("divide by zero");
                return Some(0);
            };
            m.reserve(16);
            let objs: Vec<Word> = rs.into_iter().map(|r| int(m, r)).collect();
            if objs.len() == 3 {
                super::prims::con_value(m, "Builtin.(,,)", 3, &objs)
            } else {
                con_pair(m, objs[0], objs[1])
            }
        }
        "quotRemInt#" | "quotRemInt8#" | "quotRemInt16#" | "quotRemInt32#" | "quotRemWord#" => {
            let (Some(a), Some(b)) = (i(m, 0), i(m, 1)) else { return Some(0) };
            if b == 0 {
                return Some(0);
            }
            let (q, r) = match name {
                "quotRemInt#" => (a.wrapping_div(b), a.wrapping_rem(b)),
                "quotRemInt8#" => (a.wrapping_div(b) as i8 as i64, a.wrapping_rem(b)),
                "quotRemInt16#" => (a.wrapping_div(b) as i16 as i64, a.wrapping_rem(b)),
                "quotRemInt32#" => (a.wrapping_div(b) as i32 as i64, a.wrapping_rem(b)),
                _ => (((a as u64) / (b as u64)) as i64, ((a as u64) % (b as u64)) as i64),
            };
            let qv = int(m, q);
            let rv = int(m, r);
            con_pair(m, qv, rv)
        }
        "addIntC#" | "subIntC#" => {
            let (Some(a), Some(b)) = (i(m, 0), i(m, 1)) else { return Some(0) };
            let (r, o) = if name == "addIntC#" { a.overflowing_add(b) } else { a.overflowing_sub(b) };
            let rv = int(m, r);
            let ov = int(m, o as i64);
            con_pair(m, rv, ov)
        }
        "mulIntMayOflo#" => {
            let (Some(a), Some(b)) = (i(m, 0), i(m, 1)) else { return Some(0) };
            let r = (a as i128) * (b as i128);
            let flag = (r > i64::MAX as i128 || r < i64::MIN as i128) as i64;
            int(m, flag)
        }
        "negateInt#" | "notI#" | "not#" | "int2Word#" | "word2Int#" | "ord#" => {
            let Some(a) = i(m, 0) else { return Some(0) };
            match name {
                "negateInt#" => int(m, a.wrapping_neg()),
                "notI#" | "not#" => int(m, !a),
                "ord#" => int(m, a),
                _ => int(m, a),
            }
        }
        "chr#" => {
            let Some(a) = i(m, 0) else { return Some(0) };
            super::prims::char_code_value(m, a as u32)
        }
        // ----- Word# -----
        "plusWord#" | "minusWord#" | "timesWord#" | "quotWord#" | "remWord#" | "and#" | "or#" | "xor#"
        | "eqWord#" | "neWord#" | "ltWord#" | "leWord#" | "gtWord#" | "geWord#" | "uncheckedShiftL#"
        | "uncheckedShiftRL#" => {
            let (Some(a), Some(b)) = (w(m, 0), w(m, 1)) else { return Some(0) };
            match name {
                "plusWord#" => int(m, a.wrapping_add(b) as i64),
                "minusWord#" => int(m, a.wrapping_sub(b) as i64),
                "timesWord#" => int(m, a.wrapping_mul(b) as i64),
                "quotWord#" | "remWord#" => {
                    if b == 0 {
                        return Some(0);
                    }
                    int(m, if name == "quotWord#" { a / b } else { a % b } as i64)
                }
                "and#" => int(m, (a & b) as i64),
                "or#" => int(m, (a | b) as i64),
                "xor#" => int(m, (a ^ b) as i64),
                "eqWord#" => bool_int(m, a == b),
                "neWord#" => bool_int(m, a != b),
                "ltWord#" => bool_int(m, a < b),
                "leWord#" => bool_int(m, a <= b),
                "gtWord#" => bool_int(m, a > b),
                "geWord#" => bool_int(m, a >= b),
                "uncheckedShiftL#" => int(m, a.wrapping_shl(b as u32) as i64),
                _ => int(m, a.wrapping_shr(b as u32) as i64),
            }
        }
        "not#w" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, !a as i64)
        }
        "word2Double#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            double_value(m, a as f64)
        }
        "int2Double#" | "int2Float#" => {
            let Some(a) = i(m, 0) else { return Some(0) };
            let x = if name == "int2Float#" { a as f32 as f64 } else { a as f64 };
            double_value(m, x)
        }
        "double2Int#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            int(m, crate::interp::prims_ghc::double_to_int(x))
        }
        "float2Int#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            int(m, crate::interp::prims_ghc::float_to_int(x as f32))
        }
        n if crate::interp::prims_ghc::bit_op(n, 0).is_some() => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, crate::interp::prims_ghc::bit_op(n, a).unwrap_or(0))
        }
        "bitReverse#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, a.reverse_bits() as i64)
        }
        "byteSwap#" | "byteSwap64#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, a.swap_bytes() as i64)
        }
        "popCnt#" | "popCnt64#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, a.count_ones() as i64)
        }
        "clz#" | "clz64#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, a.leading_zeros() as i64)
        }
        "ctz#" | "ctz64#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            int(m, a.trailing_zeros() as i64)
        }
        // ----- Char# -----
        "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#" => {
            let (Some(a), Some(b)) = (c(m, 0), c(m, 1)) else { return Some(0) };
            match name {
                "eqChar#" => bool_int(m, a == b),
                "neChar#" => bool_int(m, a != b),
                "ltChar#" => bool_int(m, a < b),
                "leChar#" => bool_int(m, a <= b),
                "gtChar#" => bool_int(m, a > b),
                _ => bool_int(m, a >= b),
            }
        }
        // ----- Float# (the named primops; computed in f32 to preserve IEEE-754 single precision) -----
        "plusFloat#" | "minusFloat#" | "timesFloat#" | "divideFloat#" | "powerFloat#" => {
            let (Some(a), Some(b)) = (d(m, 0), d(m, 1)) else { return Some(0) };
            let (a, b) = (a as f32, b as f32);
            let x = match name {
                "plusFloat#" => a + b,
                "minusFloat#" => a - b,
                "timesFloat#" => a * b,
                "divideFloat#" => a / b,
                _ => a.powf(b),
            };
            double_value(m, x as f64)
        }
        "eqFloat#" | "neFloat#" | "ltFloat#" | "leFloat#" | "gtFloat#" | "geFloat#" => {
            let (Some(a), Some(b)) = (d(m, 0), d(m, 1)) else { return Some(0) };
            let (a, b) = (a as f32, b as f32);
            let t = match name {
                "eqFloat#" => a == b,
                "neFloat#" => a != b,
                "ltFloat#" => a < b,
                "leFloat#" => a <= b,
                "gtFloat#" => a > b,
                _ => a >= b,
            };
            bool_int(m, t)
        }
        "word2Float#" => {
            let Some(v) = force_arg(m, 0) else { return Some(0) };
            let w = m.heap_get(v, 1);
            double_value(m, w as f32 as f64)
        }
        // ----- Double# and Float# -----
        "+##" | "-##" | "*##" | "/##" | "**##" | "==##" | "/=##" | "<##" | "<=##" | ">##" | ">=##" | "+#f"
        | "-#f" | "*#f" | "/#f" | "==#f" | "/=#f" | "<#f" | "<=#f" | ">#f" | ">=#f" => {
            let (Some(a), Some(b)) = (d(m, 0), d(m, 1)) else { return Some(0) };
            let single = name.ends_with("#f");
            let base = name.trim_end_matches("#f").trim_end_matches("##");
            if single {
                let (a, b) = (a as f32, b as f32);
                match base {
                    "+" => double_value(m, (a + b) as f64),
                    "-" => double_value(m, (a - b) as f64),
                    "*" => double_value(m, (a * b) as f64),
                    "/" => double_value(m, (a / b) as f64),
                    "==" => bool_int(m, a == b),
                    "/=" => bool_int(m, a != b),
                    "<" => bool_int(m, a < b),
                    "<=" => bool_int(m, a <= b),
                    ">" => bool_int(m, a > b),
                    _ => bool_int(m, a >= b),
                }
            } else {
                let r = match base {
                    "+" => Some(a + b),
                    "-" => Some(a - b),
                    "*" => Some(a * b),
                    "/" => Some(a / b),
                    "**" => Some(a.powf(b)),
                    _ => None,
                };
                match r {
                    Some(x) => double_value(m, x),
                    None => {
                        let t = match base {
                            "==" => a == b,
                            "/=" => a != b,
                            "<" => a < b,
                            "<=" => a <= b,
                            ">" => a > b,
                            _ => a >= b,
                        };
                        bool_int(m, t)
                    }
                }
            }
        }
        "negateDouble#" | "negateFloat#" | "fabsDouble#" | "fabsFloat#" | "sqrtDouble#" | "sqrtFloat#"
        | "expDouble#" | "expFloat#" | "expm1Double#" | "expm1Float#" | "logDouble#" | "logFloat#"
        | "log1pDouble#" | "log1pFloat#" | "sinDouble#" | "sinFloat#" | "cosDouble#" | "cosFloat#"
        | "tanDouble#" | "tanFloat#" | "asinDouble#" | "asinFloat#" | "acosDouble#" | "acosFloat#"
        | "atanDouble#" | "atanFloat#" | "sinhDouble#" | "sinhFloat#" | "coshDouble#" | "coshFloat#"
        | "tanhDouble#" | "tanhFloat#" | "asinhDouble#" | "asinhFloat#" | "acoshDouble#"
        | "acoshFloat#" | "atanhDouble#" | "atanhFloat#" | "float2Double#" | "double2Float#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            let r = if name == "float2Double#" || name == "double2Float#" {
                (x as f32) as f64
            } else if name.ends_with("Float#") {
                let xf = x as f32;
                let op = name.trim_end_matches("Float#");
                let rf = match op {
                    "negate" => -xf,
                    "fabs" => xf.abs(),
                    "sqrt" => xf.sqrt(),
                    "exp" => xf.exp(),
                    "expm1" => xf.exp_m1(),
                    "log" => xf.ln(),
                    "log1p" => xf.ln_1p(),
                    "sin" => xf.sin(),
                    "cos" => xf.cos(),
                    "tan" => xf.tan(),
                    "asin" => xf.asin(),
                    "acos" => xf.acos(),
                    "atan" => xf.atan(),
                    "sinh" => xf.sinh(),
                    "cosh" => xf.cosh(),
                    "tanh" => xf.tanh(),
                    "asinh" => crate::interp::prims_ghc::libmf("asinh", xf),
                    "acosh" => crate::interp::prims_ghc::libmf("acosh", xf),
                    "atanh" => crate::interp::prims_ghc::libmf("atanh", xf),
                    _ => xf,
                };
                rf as f64
            } else {
                let op = name.trim_end_matches("Double#");
                match op {
                    "negate" => -x,
                    "fabs" => x.abs(),
                    "sqrt" => x.sqrt(),
                    "exp" => x.exp(),
                    "expm1" => x.exp_m1(),
                    "log" => x.ln(),
                    "log1p" => x.ln_1p(),
                    "sin" => x.sin(),
                    "cos" => x.cos(),
                    "tan" => x.tan(),
                    "asin" => x.asin(),
                    "acos" => x.acos(),
                    "atan" => x.atan(),
                    "sinh" => x.sinh(),
                    "cosh" => x.cosh(),
                    "tanh" => x.tanh(),
                    "asinh" => crate::interp::prims_ghc::libm("asinh", x),
                    "acosh" => crate::interp::prims_ghc::libm("acosh", x),
                    "atanh" => crate::interp::prims_ghc::libm("atanh", x),
                    _ => x,
                }
            };
            double_value(m, r)
        }
        "castDoubleToWord64#" | "castFloatToWord32#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            let bits = if name == "castFloatToWord32#" { (x as f32).to_bits() as u64 } else { x.to_bits() };
            int(m, bits as i64)
        }
        "castWord64ToDouble#" | "castWord32ToFloat#" => {
            let Some(a) = w(m, 0) else { return Some(0) };
            let x = if name == "castWord32ToFloat#" { f32::from_bits(a as u32) as f64 } else { f64::from_bits(a) };
            double_value(m, x)
        }
        "decodeDouble_Int64#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            let bits = x.to_bits();
            let (mant, exp) = if x == 0.0 {
                (0i64, 0i64)
            } else {
                let sign = if bits >> 63 == 1 { -1 } else { 1 };
                let e = ((bits >> 52) & 0x7ff) as i64;
                let frac = (bits & ((1u64 << 52) - 1)) as i64;
                let (mt, ex) = if e == 0 {
                    let z = (frac as u64).leading_zeros() as i64 - 11;
                    (frac << z, -1074 - z)
                } else {
                    (frac | (1 << 52), e - 1075)
                };
                (sign * mt, ex)
            };
            m.reserve(7);
            let mv = int(m, mant);
            let ev = int(m, exp);
            con_pair(m, mv, ev)
        }
        "decodeFloat_Int#" => {
            let Some(x) = d(m, 0) else { return Some(0) };
            let x = x as f32;
            let (mant, exp) = if x == 0.0 {
                (0i64, 0i64)
            } else {
                let bits = x.to_bits();
                let sign: i64 = if bits >> 31 == 1 { -1 } else { 1 };
                let e = ((bits >> 23) & 0xff) as i64;
                let frac = (bits & ((1u32 << 23) - 1)) as i64;
                let (mt, ex) = if e == 0 {
                    let z = (frac as u32).leading_zeros() as i64 - 8;
                    (frac << z, -149 - z)
                } else {
                    (frac | (1 << 23), e - 150)
                };
                (sign * mt, ex)
            };
            m.reserve(7);
            let mv = int(m, mant);
            let ev = int(m, exp);
            con_pair(m, mv, ev)
        }
        _ => return narrow(m, name),
    };
    Some(r)
}

/// Sized integer conversions: `intToInt8#` and friends, which truncate and sign- or zero-extend.
fn narrow(m: &mut Machine, name: &str) -> Option<Word> {
    // By the target type: a sized word zero-extends, a sized int sign-extends, and the
    // conversions to a full-width type keep the (already extended) value.
    let (bits, signed) = match name {
        "intToInt8#" | "word8ToInt8#" | "int8ToInt8#" | "narrow8Int#" => (8, true),
        "intToInt16#" | "word16ToInt16#" | "int16ToInt16#" | "narrow16Int#" => (16, true),
        "intToInt32#" | "word32ToInt32#" | "int32ToInt32#" | "narrow32Int#" => (32, true),
        "wordToWord8#" | "int8ToWord8#" | "word8ToWord8#" | "narrow8Word#" => (8, false),
        "wordToWord16#" | "int16ToWord16#" | "word16ToWord16#" | "narrow16Word#" => (16, false),
        "wordToWord32#" | "int32ToWord32#" | "word32ToWord32#" | "narrow32Word#" => (32, false),
        "wordToWord64#" | "word64ToWord#" | "int64ToWord64#" | "word64ToInt64#" | "intToInt64#"
        | "int64ToInt#" | "word8ToWord#" | "word16ToWord#" | "word32ToWord#" | "int8ToInt#"
        | "int16ToInt#" | "int32ToInt#" | "word8ToInt#" | "word16ToInt#" | "word32ToInt#"
        | "word64ToInt#" | "int64ToWord#" | "word64ToWord64#" | "int64ToInt64#" => (64, true),
        _ => return None,
    };
    let v = i(m, 0)?;
    let r = match (bits, signed) {
        (64, _) => v,
        (b, true) => (v << (64 - b)) >> (64 - b),
        (b, false) => ((v as u64) & ((1u64 << b) - 1)) as i64,
    };
    Some(int(m, r))
}

/// A pair (# a, b #) of two objects.
#[inline(always)]
pub fn con_pair(m: &mut Machine, a: Word, b: Word) -> Word {
    super::prims::con2_id(m, super::prims::CON_PAIR, a, b)
}

#[allow(dead_code)]
fn unused_kind() -> u8 {
    kind::INT
}

#[cfg(test)]
mod int_op_tests {
    use super::{IntOp, Narrow, NumOp};

    #[test]
    fn classification_is_exact_and_arithmetic_wraps() {
        assert_eq!(IntOp::classify("+#"), Some(IntOp::Add));
        for name in ["plusWord#", "plusInt64#", "ccall +#", "Test.+#", "quotInt#"] {
            assert_eq!(IntOp::classify(name), None);
        }
        assert_eq!(IntOp::Add.eval(i64::MAX, 1), i64::MIN);
        assert_eq!(IntOp::Sub.eval(i64::MIN, 1), i64::MAX);
        assert_eq!(IntOp::Mul.eval(i64::MAX, 2), -2);
        for (name, expected) in [("==#", 0), ("/=#", 1), ("<#", 1), ("<=#", 1), (">#", 0), (">=#", 0)] {
            assert_eq!(IntOp::classify(name).unwrap().eval(i64::MIN, i64::MAX), expected);
        }
    }

    #[test]
    fn num_op_stays_compact_and_classifies_hot_ghc_prims() {
        assert_eq!(std::mem::size_of::<NumOp>(), 1);
        assert_eq!(std::mem::size_of::<Narrow>(), 1);
        assert_eq!(NumOp::classify("indexInt16OffAddr#"), Some((NumOp::IndexOffAddr, Narrow::I16)));
        assert_eq!(NumOp::classify("indexInt32OffAddr#"), Some((NumOp::IndexOffAddr, Narrow::I32)));
        assert_eq!(NumOp::classify("indexInt8OffAddr#"), Some((NumOp::IndexOffAddr, Narrow::I8)));
        assert_eq!(NumOp::classify("indexWord32OffAddr#"), Some((NumOp::IndexOffAddr, Narrow::U32)));
        assert_eq!(NumOp::classify("indexWord8ArrayAsInt32#"), Some((NumOp::IndexByteArrayUnaligned, Narrow::I32)));
        assert_eq!(NumOp::classify("readWord8OffAddrAsWord16#"), Some((NumOp::ReadOffAddrUnaligned, Narrow::U16)));
        assert_eq!(NumOp::classify("writeInt16Array#"), Some((NumOp::WriteByteArray, Narrow::I16)));
        assert_eq!(NumOp::classify("fetchAddIntArray#"), Some((NumOp::FetchAddIntArray, Narrow::None)));
        assert_eq!(NumOp::classify("casInt32Array#"), Some((NumOp::CasIntArray, Narrow::I32)));
        assert_eq!(NumOp::classify("quotRemInt#"), Some((NumOp::QuotRemInt, Narrow::None)));
        assert_eq!(NumOp::classify("runRW#"), Some((NumOp::RunRW, Narrow::None)));
        assert_eq!(NumOp::classify("keepAlive#"), Some((NumOp::KeepAlive, Narrow::None)));
        assert_eq!(NumOp::classify("unknownPrim#"), None);
    }
}
