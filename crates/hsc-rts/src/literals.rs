//! The text of literals, as the front end leaves it and the back ends read it.

use crate::bigint::BigInt;

/// Where a surrogate code point (U+D800..U+DFFF) is kept in a literal's text: a Rust `char`
/// cannot hold one, so the first 2048 code points of plane 15 (private use, U+F0000..U+F07FF)
/// stand for them, and the back ends map them back (`char_code`) when they build a `Char`.
const SURROGATE_HOME: u32 = 0xF0000;

/// The character standing for a code point in a literal (see `SURROGATE_HOME`).
pub fn char_of_code(v: u32) -> Option<char> {
    if (0xD800..=0xDFFF).contains(&v) {
        return char::from_u32(v - 0xD800 + SURROGATE_HOME);
    }
    char::from_u32(v)
}

/// The code point a literal's character stands for (surrogates included).
pub fn char_code(c: char) -> u32 {
    let v = c as u32;
    if (SURROGATE_HOME..SURROGATE_HOME + 0x800).contains(&v) {
        v - SURROGATE_HOME + 0xD800
    } else {
        v
    }
}

/// The numerator and denominator of a fractional literal's text, in lowest terms.
pub fn ratio_parts(text: &str) -> (BigInt, BigInt) {
    let (neg, body) = match text.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, text),
    };
    let (mantissa, exp) = match body.split_once(['e', 'E']) {
        Some((m, e)) => (m, e.parse::<i64>().unwrap_or(0)),
        None => (body, 0),
    };
    let (int_digits, frac_digits) = match mantissa.split_once('.') {
        Some((i, f)) => (i, f),
        None => (mantissa, ""),
    };
    let digits = format!("{int_digits}{frac_digits}");
    let mut num = BigInt::parse(&digits).unwrap_or_else(BigInt::zero);
    let scale = exp - frac_digits.len() as i64;
    let mut den = BigInt::from_i64(1);
    if scale >= 0 {
        num = num.mul(&BigInt::pow10(scale as u32));
    } else {
        den = BigInt::pow10((-scale) as u32);
    }
    if neg {
        num = num.neg();
    }
    let g = num.gcd(&den);
    if !g.is_zero() && g != BigInt::from_i64(1) {
        num = num.quot_rem(&g).0;
        den = den.quot_rem(&g).0;
    }
    (num, den)
}
