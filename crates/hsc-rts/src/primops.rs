//! Primitive operations whose meaning both evaluators share (the interpreter's `prims_ghc` and
//! the native runtime's `machine::prims*`), so the two cannot drift apart.

/// Truncating conversion from `f64` to `i64` matching x86-64 `cvttsd2siq` (and GHC's `double2Int#`):
/// NaN, ±Inf, and out-of-range values yield `i64::MIN`.
pub fn double_to_int(x: f64) -> i64 {
    if !x.is_finite() || x < (i64::MIN as f64) || x >= 9223372036854775808.0 {
        i64::MIN
    } else {
        x as i64
    }
}

/// Truncating conversion from `f32` to `i64` matching x86-64 `cvttss2siq` (and GHC's `float2Int#`):
/// NaN, ±Inf, and out-of-range values yield `i64::MIN`.
pub fn float_to_int(x: f32) -> i64 {
    if !x.is_finite() || x < (i64::MIN as f32) || x >= 9223372036854775808.0f32 {
        i64::MIN
    } else {
        x as i64
    }
}

extern "C" {
    fn asinh(x: f64) -> f64;
    fn acosh(x: f64) -> f64;
    fn atanh(x: f64) -> f64;
    fn asinhf(x: f32) -> f32;
    fn acoshf(x: f32) -> f32;
    fn atanhf(x: f32) -> f32;
}

/// The C library's inverse hyperbolic functions, which GHC calls (Rust's own differ in the last bit).
pub fn libm(name: &str, x: f64) -> f64 {
    // SAFETY: pure functions of a double.
    unsafe {
        match name {
            "asinh" => asinh(x),
            "acosh" => acosh(x),
            _ => atanh(x),
        }
    }
}

/// Single-precision C library inverse hyperbolic functions matching GHC's `asinhFloat#`/`acoshFloat#`/`atanhFloat#`.
pub fn libmf(name: &str, x: f32) -> f32 {
    // SAFETY: pure functions of a float.
    unsafe {
        match name {
            "asinh" => asinhf(x),
            "acosh" => acoshf(x),
            _ => atanhf(x),
        }
    }
}

/// The double-word arithmetic primops (`timesWord2#`, `plusWord2#`, `quotRemWord2#`, `timesInt2#`,
/// `addWordC#`, `subWordC#`): their results, from their arguments as machine words.
pub fn wide_op(name: &str, args: &[u64]) -> Option<Vec<i64>> {
    let a = *args.first()?;
    let b = *args.get(1)?;
    Some(match name {
        "timesWord2#" => {
            let p = (a as u128) * (b as u128);
            vec![(p >> 64) as i64, p as u64 as i64]
        }
        "plusWord2#" => {
            let p = (a as u128) + (b as u128);
            vec![(p >> 64) as i64, p as u64 as i64]
        }
        "quotRemWord2#" => {
            let d = *args.get(2)? as u128;
            if d == 0 {
                return None;
            }
            let n = ((a as u128) << 64) | b as u128;
            vec![(n / d) as u64 as i64, (n % d) as u64 as i64]
        }
        "timesInt2#" => {
            let p = (a as i64 as i128) * (b as i64 as i128);
            let (hi, lo) = ((p >> 64) as i64, p as u64 as i64);
            let needed = hi != (lo >> 63);
            vec![needed as i64, hi, lo]
        }
        "addWordC#" => {
            let (r, c) = a.overflowing_add(b);
            vec![r as i64, c as i64]
        }
        "subWordC#" => {
            let (r, c) = a.overflowing_sub(b);
            vec![r as i64, c as i64]
        }
        _ => return None,
    })
}

/// The bit counts, byte swaps and bit reversals of the sized words (`popCnt32#` and the like).
pub fn bit_op(name: &str, a: u64) -> Option<i64> {
    let (op, w) = name.strip_suffix('#').and_then(|s| {
        let i = s.find(|c: char| c.is_ascii_digit())?;
        Some((&s[..i], s[i..].parse::<u32>().ok()?))
    })?;
    if ![8, 16, 32].contains(&w) && !(op == "bitReverse" && w == 64) {
        return None;
    }
    let x = if w == 64 { a } else { a & ((1u64 << w) - 1) };
    Some(match op {
        "popCnt" => x.count_ones() as i64,
        "clz" => (x.leading_zeros() - (64 - w)) as i64,
        "ctz" => x.trailing_zeros().min(w) as i64,
        "byteSwap" if w >= 16 => (x.swap_bytes() >> (64 - w)) as i64,
        "bitReverse" => (x.reverse_bits() >> (64 - w)) as i64,
        _ => return None,
    })
}

/// The Int64#, Word64# and sized (Int8# .. Word32#) operations: each is an Int# or Word# operation, with
/// the result narrowed to the width where that matters. Returns the base operation and the narrowing.
pub fn sized_alias(name: &str) -> Option<(&'static str, Option<&'static str>)> {
    let fixed: Option<&'static str> = match name {
        "and64#" => Some("and#"),
        "or64#" => Some("or#"),
        "xor64#" => Some("xor#"),
        "not64#" => Some("not#"),
        "plusInt64#" => Some("+#"),
        "subInt64#" => Some("-#"),
        "timesInt64#" => Some("*#"),
        "quotInt64#" => Some("quotInt#"),
        "remInt64#" => Some("remInt#"),
        "negateInt64#" => Some("negateInt#"),
        "eqInt64#" => Some("==#"),
        "neInt64#" => Some("/=#"),
        "ltInt64#" => Some("<#"),
        "leInt64#" => Some("<=#"),
        "gtInt64#" => Some(">#"),
        "geInt64#" => Some(">=#"),
        "uncheckedIShiftL64#" => Some("uncheckedIShiftL#"),
        "uncheckedIShiftRA64#" => Some("uncheckedIShiftRA#"),
        "uncheckedIShiftRL64#" => Some("uncheckedIShiftRL#"),
        "plusWord64#" => Some("plusWord#"),
        "subWord64#" => Some("minusWord#"),
        "timesWord64#" => Some("timesWord#"),
        "quotWord64#" => Some("quotWord#"),
        "remWord64#" => Some("remWord#"),
        "eqWord64#" => Some("eqWord#"),
        "neWord64#" => Some("neWord#"),
        "ltWord64#" => Some("ltWord#"),
        "leWord64#" => Some("leWord#"),
        "gtWord64#" => Some("gtWord#"),
        "geWord64#" => Some("geWord#"),
        "uncheckedShiftL64#" => Some("uncheckedShiftL#"),
        "uncheckedShiftRL64#" => Some("uncheckedShiftRL#"),
        "int64ToInt#" | "intToInt64#" | "int64ToWord64#" | "word64ToInt64#" => Some("word2Int#"),
        "word64ToWord#" | "wordToWord64#" => Some("int2Word#"),
        _ => None,
    };
    if fixed.is_some() {
        return fixed.map(|b| (b, None));
    }
    // Sized Int/Word operations: `plusInt8#` and friends narrow to their width.
    let width = |w: &str| match w {
        "8" => Some("narrow8Int#"),
        "16" => Some("narrow16Int#"),
        "32" => Some("narrow32Int#"),
        _ => None,
    };
    let wwidth = |w: &str| match w {
        "8" => Some("narrow8Word#"),
        "16" => Some("narrow16Word#"),
        "32" => Some("narrow32Word#"),
        _ => None,
    };
    let stem = name.strip_suffix('#')?;
    // `<op><Int|Word><width>`, parsed once (this runs for each such call the runtime gets).
    let (op, ty, w) = ["Int", "Word"].iter().find_map(|ty| {
        let i = stem.rfind(ty)?;
        let w = &stem[i + ty.len()..];
        matches!(w, "8" | "16" | "32" | "64").then_some((&stem[..i], *ty, w))
    })?;
    let int = ty == "Int";
    let small = w != "64";
    // `quotRem` on unsigned or 64-bit signed types: full-width results are always in range.
    // Signed small widths (`Int8#`/`Int16#`/`Int32#`) can overflow `minBound / -1` and must
    // narrow the quotient (handled explicitly below and in `base_sized_prims` / `prims_num`).
    if op == "quotRem" && (!int || !small) {
        return Some((if int { "quotRemInt#" } else { "quotRemWord#" }, None));
    }
    if !small {
        return None;
    }
    let arith = match op {
        "plus" => Some(if int { "+#" } else { "plusWord#" }),
        "sub" => Some(if int { "-#" } else { "minusWord#" }),
        "times" => Some(if int { "*#" } else { "timesWord#" }),
        "quot" => Some(if int { "quotInt#" } else { "quotWord#" }),
        "rem" => Some(if int { "remInt#" } else { "remWord#" }),
        _ => None,
    };
    if let Some(b) = arith {
        return Some((b, if int { width(w) } else { wwidth(w) }));
    }
    let cmp = match (op, int) {
        ("eq", true) => Some("==#"),
        ("ne", true) => Some("/=#"),
        ("lt", true) => Some("<#"),
        ("le", true) => Some("<=#"),
        ("gt", true) => Some(">#"),
        ("ge", true) => Some(">=#"),
        ("eq", false) => Some("eqWord#"),
        ("ne", false) => Some("neWord#"),
        ("lt", false) => Some("ltWord#"),
        ("le", false) => Some("leWord#"),
        ("gt", false) => Some("gtWord#"),
        ("ge", false) => Some("geWord#"),
        _ => None,
    };
    if let Some(b) = cmp {
        return Some((b, None));
    }
    // Bitwise operations and shifts on the sized words and ints.
    let bits = match (op, int) {
        ("and", false) => Some(("and#", wwidth(w))),
        ("or", false) => Some(("or#", wwidth(w))),
        ("xor", false) => Some(("xor#", wwidth(w))),
        ("not", false) => Some(("not#", wwidth(w))),
        ("uncheckedShiftL", false) => Some(("uncheckedShiftL#", wwidth(w))),
        ("uncheckedShiftRL", false) => Some(("uncheckedShiftRL#", wwidth(w))),
        ("uncheckedShiftL", true) => Some(("uncheckedIShiftL#", width(w))),
        ("uncheckedShiftRA", true) => Some(("uncheckedIShiftRA#", width(w))),
        _ => None,
    };
    if bits.is_some() {
        return bits;
    }
    if stem == "negateInt8" || stem == "negateInt16" || stem == "negateInt32" {
        return Some(("negateInt#", width(&stem["negateInt".len()..])));
    }
    None
}

/// A SmallArray# primitive's Array# twin (the same object in both runtimes). GHC.Prim imports
/// the twins directly; code compiled before it did names the small ones.
pub fn small_alias(name: &str) -> Option<&'static str> {
    Some(match name {
        "newSmallArray#" => "newArray#",
        "readSmallArray#" => "readArray#",
        "writeSmallArray#" => "writeArray#",
        "sizeofSmallArray#" => "sizeofArray#",
        "sizeofSmallMutableArray#" => "sizeofMutableArray#",
        "indexSmallArray#" => "indexArray#",
        "unsafeFreezeSmallArray#" => "unsafeFreezeArray#",
        "unsafeThawSmallArray#" => "unsafeThawArray#",
        "copySmallArray#" => "copyArray#",
        "copySmallMutableArray#" => "copyMutableArray#",
        "cloneSmallArray#" => "cloneArray#",
        "cloneSmallMutableArray#" => "cloneMutableArray#",
        "freezeSmallArray#" => "freezeArray#",
        "thawSmallArray#" => "thawArray#",
        _ => return None,
    })
}

/// The position of a constructor in its type, for `dataToTag#` (Bool only for now).
pub fn con_tag(name: &str) -> i64 {
    match name {
        "GHC.Types.False" | "Base.False" => 0,
        "GHC.Types.True" | "Base.True" => 1,
        _ => 0,
    }
}
