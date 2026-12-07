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
pub fn double_value(m: &mut Machine, x: f64) -> Word {
    let p = m.alloc(2);
    m.heap_set(p, heap::header(DOUBLE, 1, 0));
    m.heap_set(p + 8, x.to_bits());
    p
}

fn int(m: &mut Machine, x: i64) -> Word {
    int_value(m, x)
}

fn bool_int(m: &mut Machine, b: bool) -> Word {
    int_value(m, b as i64)
}

/// Fast `Int#` argument with inline WHNF check.
#[inline(always)]
fn i_fast(m: &mut Machine, k: usize) -> Option<i64> {
    let mut v = m.args[k];
    if matches!(heap::kind_of(m.heap_get(v, 0)), kind::THUNK | kind::IND) {
        v = force_arg(m, k)?;
    }
    Some(m.heap_get(v, 1) as i64)
}

#[inline(always)]
fn d_fast(m: &mut Machine, k: usize) -> Option<f64> {
    let mut v = m.args[k];
    if matches!(heap::kind_of(m.heap_get(v, 0)), kind::THUNK | kind::IND) {
        v = force_arg(m, k)?;
    }
    Some(f64::from_bits(m.heap_get(v, 1)))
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
        m.prim_failed = false;
        // Preserve the ordinary path's evaluation order, including forcing both arguments.
        let (Some(a), Some(b)) = (i_fast(m, 0), i_fast(m, 1)) else { return 0 };
        int_value(m, self.eval(a, b))
    }
}

/// Optional width narrowing applied to a `NumOp` result (for sized `Int8#`..`Word32#` primops).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Narrow {
    None,
    I8,
    I16,
    I32,
    U8,
    U16,
    U32,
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

    #[inline(always)]
    fn apply(self, v: i64) -> i64 {
        match self {
            Self::None => v,
            Self::I8 => v as i8 as i64,
            Self::I16 => v as i16 as i64,
            Self::I32 => v as i32 as i64,
            Self::U8 => v as u8 as i64,
            Self::U16 => v as u16 as i64,
            Self::U32 => v as u32 as i64,
        }
    }
}

/// Pre-classified hot scalar/numeric/control primitives dispatched directly from `hsc_prim`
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
    // Hot zero-alloc misc ops
    TagToEnum,
    DataToTag,
    PtrEq,
    NoOpUnit,
    UnsafeCoerce,
}

impl NumOp {
    /// Classifies a base primitive name (including `sized_alias` targets and narrowing conversions).
    pub(super) fn classify(name: &str) -> Option<(Self, Narrow)> {
        if let Some(op) = Self::classify_base(name) {
            return Some((op, Narrow::None));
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
        // Sized `Int8/16/32/64` and `Word8/16/32/64` aliases.
        if let Some((base, n)) = crate::interp::prims_ghc::sized_alias(name) {
            if let Some(op) = Self::classify_base(base) {
                return Some((op, Narrow::from_name(n)));
            }
        }
        None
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
            "tagToEnum#" => Self::TagToEnum,
            "dataToTag#" => Self::DataToTag,
            "reallyUnsafePtrEquality#" | "reallyUnsafePtrEquality" | "unsafePtrEquality#" => Self::PtrEq,
            "noDuplicate#" | "touch#" | "realWorld#" | "proxy#" | "void#" | "labelThread#" => Self::NoOpUnit,
            "unsafeCoerce" | "unsafeCoerce#" | "coerce" | "lazy" | "oneShot" | "inline" | "noinline" => {
                Self::UnsafeCoerce
            }
            _ => return None,
        })
    }

    #[inline]
    pub(super) fn run(self, narrow: Narrow, m: &mut Machine) -> Word {
        m.prim_failed = false;
        match self {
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
            Self::NegateInt | Self::NotInt | Self::Identity | Self::NotWord
            | Self::PopCnt | Self::Clz | Self::Ctz | Self::ByteSwap => {
                let Some(a) = i_fast(m, 0) else { return 0 };
                let r = match self {
                    Self::NegateInt => a.wrapping_neg(),
                    Self::NotInt | Self::NotWord => !a,
                    Self::Identity => a,
                    Self::PopCnt => (a as u64).count_ones() as i64,
                    Self::Clz => (a as u64).leading_zeros() as i64,
                    Self::Ctz => (a as u64).trailing_zeros() as i64,
                    _ => (a as u64).swap_bytes() as i64,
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
            Self::TagToEnum => {
                let Some(n) = i_fast(m, 0) else { return 0 };
                super::prims::bool_value(n != 0)
            }
            Self::DataToTag => {
                let mut v = m.args[0];
                if matches!(heap::kind_of(m.heap_get(v, 0)), kind::THUNK | kind::IND) {
                    let Some(fv) = force_arg(m, 0) else { return 0 };
                    v = fv;
                }
                let tag = crate::interp::prims::con_tag(m.con_name(v));
                int_value(m, tag)
            }
            Self::PtrEq => int_value(m, (m.args[0] == m.args[1]) as i64),
            Self::NoOpUnit => super::prims_mem::unit(m),
            Self::UnsafeCoerce => {
                let v = m.args[0];
                if matches!(heap::kind_of(m.heap_get(v, 0)), kind::THUNK | kind::IND) {
                    force_arg(m, 0).unwrap_or(0)
                } else {
                    v
                }
            }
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
        "quotRemInt#" | "quotRemWord#" => {
            let (Some(a), Some(b)) = (i(m, 0), i(m, 1)) else { return Some(0) };
            if b == 0 {
                return Some(0);
            }
            let (q, r) = if name == "quotRemInt#" {
                (a.wrapping_div(b), a.wrapping_rem(b))
            } else {
                (((a as u64) / (b as u64)) as i64, ((a as u64) % (b as u64)) as i64)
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
pub fn con_pair(m: &mut Machine, a: Word, b: Word) -> Word {
    super::prims::con_value(m, "Builtin.(,)", 2, &[a, b])
}

#[allow(dead_code)]
fn unused_kind() -> u8 {
    kind::INT
}

#[cfg(test)]
mod int_op_tests {
    use super::IntOp;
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
}
