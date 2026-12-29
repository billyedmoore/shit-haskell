//! Arbitrary-precision signed integers for `Integer`, in sign-magnitude form over
//! base-2^32 limbs. Only what the Prelude primitives need.

use std::cmp::Ordering;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BigInt {
    /// True for negative values; zero is never negative.
    neg: bool,
    /// Little-endian limbs, with no trailing zero limbs.
    mag: Vec<u32>,
}

fn trim(v: &mut Vec<u32>) {
    while v.last() == Some(&0) {
        v.pop();
    }
}

fn cmp_mag(a: &[u32], b: &[u32]) -> Ordering {
    if a.len() != b.len() {
        return a.len().cmp(&b.len());
    }
    for i in (0..a.len()).rev() {
        if a[i] != b[i] {
            return a[i].cmp(&b[i]);
        }
    }
    Ordering::Equal
}

fn add_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
    let mut out = Vec::with_capacity(a.len().max(b.len()) + 1);
    let mut carry = 0u64;
    for i in 0..a.len().max(b.len()) {
        let s = *a.get(i).unwrap_or(&0) as u64 + *b.get(i).unwrap_or(&0) as u64 + carry;
        out.push(s as u32);
        carry = s >> 32;
    }
    if carry > 0 {
        out.push(carry as u32);
    }
    out
}

/// `a - b` where `a >= b` in magnitude.
fn sub_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
    let mut out = Vec::with_capacity(a.len());
    let mut borrow = 0i64;
    for i in 0..a.len() {
        let mut d = a[i] as i64 - *b.get(i).unwrap_or(&0) as i64 - borrow;
        if d < 0 {
            d += 1 << 32;
            borrow = 1;
        } else {
            borrow = 0;
        }
        out.push(d as u32);
    }
    trim(&mut out);
    out
}

fn mul_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
    if a.is_empty() || b.is_empty() {
        return Vec::new();
    }
    // The shorter operand in the outer loop: a big number times a small one is one pass.
    let (long, short) = if a.len() >= b.len() { (a, b) } else { (b, a) };
    let mut out = vec![0u32; a.len() + b.len()];
    for (i, &x) in short.iter().enumerate() {
        let x = x as u64;
        let mut carry = 0u64;
        let row = &mut out[i..i + long.len()];
        for (o, &y) in row.iter_mut().zip(long) {
            let t = *o as u64 + x * y as u64 + carry;
            *o = t as u32;
            carry = t >> 32;
        }
        let mut k = i + long.len();
        while carry > 0 {
            let t = out[k] as u64 + carry;
            out[k] = t as u32;
            carry = t >> 32;
            k += 1;
        }
    }
    trim(&mut out);
    out
}

fn bit_len(a: &[u32]) -> usize {
    match a.last() {
        None => 0,
        Some(&top) => (a.len() - 1) * 32 + (32 - top.leading_zeros() as usize),
    }
}

fn shl_mag(a: &[u32], n: usize) -> Vec<u32> {
    if a.is_empty() {
        return Vec::new();
    }
    let (limbs, bits) = (n / 32, n % 32);
    let mut out = vec![0u32; limbs];
    let mut carry = 0u32;
    for &x in a {
        if bits == 0 {
            out.push(x);
        } else {
            out.push((x << bits) | carry);
            carry = x >> (32 - bits);
        }
    }
    if carry > 0 {
        out.push(carry);
    }
    trim(&mut out);
    out
}

/// Truncated division of magnitudes: Knuth's algorithm D (one quotient limb per step).
fn divrem_mag(a: &[u32], b: &[u32]) -> (Vec<u32>, Vec<u32>) {
    if cmp_mag(a, b) == Ordering::Less {
        return (Vec::new(), a.to_vec());
    }
    if b.len() == 1 {
        let d = b[0] as u64;
        let mut q = vec![0u32; a.len()];
        let mut rem = 0u64;
        for i in (0..a.len()).rev() {
            let cur = (rem << 32) | a[i] as u64;
            q[i] = (cur / d) as u32;
            rem = cur % d;
        }
        trim(&mut q);
        let mut r = vec![rem as u32];
        trim(&mut r);
        return (q, r);
    }
    let n = b.len();
    let m = a.len() - n;
    // Normalise: the divisor's top limb gets its top bit set.
    let s = b[n - 1].leading_zeros();
    let shl = |x: &[u32], extra: bool| -> Vec<u32> {
        let mut out = Vec::with_capacity(x.len() + 1);
        let mut carry = 0u32;
        for &w in x {
            out.push(if s == 0 { w } else { (w << s) | carry });
            carry = if s == 0 { 0 } else { w >> (32 - s) };
        }
        if extra {
            out.push(carry);
        }
        out
    };
    let vn = shl(b, false);
    let mut un = shl(a, true);
    let mut q = vec![0u32; m + 1];
    let top = vn[n - 1] as u64;
    let next = vn[n - 2] as u64;
    for j in (0..=m).rev() {
        let num = ((un[j + n] as u64) << 32) | un[j + n - 1] as u64;
        let mut qhat = num / top;
        let mut rhat = num % top;
        while qhat >= 1 << 32 || qhat * next > ((rhat << 32) | un[j + n - 2] as u64) {
            qhat -= 1;
            rhat += top;
            if rhat >= 1 << 32 {
                break;
            }
        }
        // Multiply and subtract qhat times the divisor.
        let mut k: i64 = 0;
        for i in 0..n {
            let p = qhat * vn[i] as u64;
            let t = un[i + j] as i64 - k - (p & 0xffff_ffff) as i64;
            un[i + j] = t as u32;
            k = (p >> 32) as i64 - (t >> 32);
        }
        let t = un[j + n] as i64 - k;
        un[j + n] = t as u32;
        q[j] = qhat as u32;
        if t < 0 {
            // qhat was one too large: add the divisor back.
            q[j] = q[j].wrapping_sub(1);
            let mut c = 0u64;
            for i in 0..n {
                let t = un[i + j] as u64 + vn[i] as u64 + c;
                un[i + j] = t as u32;
                c = t >> 32;
            }
            un[j + n] = un[j + n].wrapping_add(c as u32);
        }
    }
    // The remainder is the low n limbs, shifted back.
    let mut r: Vec<u32> = (0..n)
        .map(|i| if s == 0 { un[i] } else { (un[i] >> s) | (un[i + 1] << (32 - s)) })
        .collect();
    trim(&mut q);
    trim(&mut r);
    (q, r)
}

impl BigInt {
    pub fn zero() -> BigInt {
        BigInt {
            neg: false,
            mag: Vec::new(),
        }
    }

    /// A value from its magnitude as 64-bit limbs, least significant first (linear in the limbs).
    pub fn from_u64_limbs(neg: bool, limbs: &[u64]) -> BigInt {
        let mut mag: Vec<u32> = Vec::with_capacity(limbs.len() * 2);
        for &l in limbs {
            mag.push(l as u32);
            mag.push((l >> 32) as u32);
        }
        BigInt::from_parts(neg, mag)
    }

    fn from_parts(neg: bool, mut mag: Vec<u32>) -> BigInt {
        trim(&mut mag);
        let neg = neg && !mag.is_empty();
        BigInt { neg, mag }
    }

    pub fn from_i64(v: i64) -> BigInt {
        let neg = v < 0;
        let m = v.unsigned_abs();
        BigInt::from_parts(neg, vec![m as u32, (m >> 32) as u32])
    }

    pub fn from_u64(v: u64) -> BigInt {
        BigInt::from_parts(false, vec![v as u32, (v >> 32) as u32])
    }

    /// The value as an `i64`, wrapping modulo 2^64 like `fromInteger` for `Int`.
    pub fn to_i64_wrapping(&self) -> i64 {
        let lo = *self.mag.first().unwrap_or(&0) as u64;
        let hi = *self.mag.get(1).unwrap_or(&0) as u64;
        let m = lo | (hi << 32);
        if self.neg {
            (m as i64).wrapping_neg()
        } else {
            m as i64
        }
    }

    pub fn to_i64(&self) -> Option<i64> {
        if self.mag.len() > 2 {
            return None;
        }
        let m = self.to_i64_wrapping();
        let back = BigInt::from_i64(m);
        if back == *self {
            Some(m)
        } else {
            None
        }
    }

    pub fn is_neg(&self) -> bool {
        self.neg
    }

    pub fn is_zero(&self) -> bool {
        self.mag.is_empty()
    }

    /// Parses an optionally negative decimal literal.
    pub fn parse(s: &str) -> Option<BigInt> {
        let (neg, digits) = match s.strip_prefix('-') {
            Some(rest) => (true, rest),
            None => (false, s),
        };
        if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
            return None;
        }
        let mut mag: Vec<u32> = Vec::new();
        for chunk in digits.as_bytes().chunks(9) {
            let v: u64 = std::str::from_utf8(chunk).ok()?.parse().ok()?;
            let scale = 10u64.pow(chunk.len() as u32);
            // mag = mag * scale + v
            let mut carry = v;
            for limb in mag.iter_mut() {
                let t = *limb as u64 * scale + carry;
                *limb = t as u32;
                carry = t >> 32;
            }
            while carry > 0 {
                mag.push(carry as u32);
                carry >>= 32;
            }
        }
        Some(BigInt::from_parts(neg, mag))
    }

    pub fn to_decimal(&self) -> String {
        if self.mag.is_empty() {
            return "0".into();
        }
        // Nine digits at a time: the magnitude divided by 10^9 in place (a constant divisor, so
        // a multiplication), its top limb dropped when it becomes zero.
        const CHUNK: u64 = 1_000_000_000;
        let mut chunks = Vec::new();
        let mut cur = self.mag.clone();
        while !cur.is_empty() {
            let mut rem = 0u64;
            for limb in cur.iter_mut().rev() {
                let v = (rem << 32) | *limb as u64;
                *limb = (v / CHUNK) as u32;
                rem = v % CHUNK;
            }
            chunks.push(rem as u32);
            trim(&mut cur);
        }
        let mut s = String::new();
        if self.neg {
            s.push('-');
        }
        s.push_str(&chunks.last().expect("nonzero").to_string());
        for c in chunks.iter().rev().skip(1) {
            s.push_str(&format!("{c:09}"));
        }
        s
    }

    pub fn neg(&self) -> BigInt {
        BigInt::from_parts(!self.neg, self.mag.clone())
    }

    pub fn abs(&self) -> BigInt {
        BigInt::from_parts(false, self.mag.clone())
    }

    pub fn add(&self, o: &BigInt) -> BigInt {
        if self.neg == o.neg {
            return BigInt::from_parts(self.neg, add_mag(&self.mag, &o.mag));
        }
        match cmp_mag(&self.mag, &o.mag) {
            Ordering::Less => BigInt::from_parts(o.neg, sub_mag(&o.mag, &self.mag)),
            _ => BigInt::from_parts(self.neg, sub_mag(&self.mag, &o.mag)),
        }
    }

    pub fn sub(&self, o: &BigInt) -> BigInt {
        self.add(&o.neg())
    }

    pub fn mul(&self, o: &BigInt) -> BigInt {
        BigInt::from_parts(self.neg != o.neg, mul_mag(&self.mag, &o.mag))
    }

    /// Truncated division: quotient rounds toward zero, remainder has the dividend's sign.
    /// Panics on division by zero; callers check first.
    pub fn quot_rem(&self, o: &BigInt) -> (BigInt, BigInt) {
        let (q, r) = divrem_mag(&self.mag, &o.mag);
        (
            BigInt::from_parts(self.neg != o.neg, q),
            BigInt::from_parts(self.neg, r),
        )
    }

    /// Floored division, as `div` and `mod` in Haskell.
    pub fn div_mod(&self, o: &BigInt) -> (BigInt, BigInt) {
        let (q, r) = self.quot_rem(o);
        if !r.is_zero() && (r.neg != o.neg) {
            (q.sub(&BigInt::from_i64(1)), r.add(o))
        } else {
            (q, r)
        }
    }

    pub fn gcd(&self, o: &BigInt) -> BigInt {
        let mut a = self.abs();
        let mut b = o.abs();
        while !b.is_zero() {
            let (_, r) = a.quot_rem(&b);
            a = b;
            b = r;
        }
        a
    }

    pub fn pow10(n: u32) -> BigInt {
        let mut r = BigInt::from_i64(1);
        let ten = BigInt::from_i64(10);
        for _ in 0..n {
            r = r.mul(&ten);
        }
        r
    }

    /// Nearest IEEE-754 `f64` to `self * 2^exp`, rounded once (to nearest, ties to even).
    pub fn encode_f64(&self, exp: i64) -> f64 {
        let bits = bit_len(&self.mag);
        if bits == 0 {
            return 0.0;
        }
        let sign: u64 = if self.neg { 1u64 << 63 } else { 0 };
        let msb_exp: i128 = (bits as i128 - 1) + (exp as i128);
        if msb_exp > 1023 {
            return f64::from_bits(sign | f64::INFINITY.to_bits());
        }
        if msb_exp < -1075 {
            return f64::from_bits(sign);
        }
        let is_normal = msb_exp >= -1022;
        let prec: usize = if is_normal { 53 } else { (msb_exp + 1075) as usize };
        let keep_shift: i128 = (bits as i128) - (prec as i128);
        let mut mant: u64 = if keep_shift <= 0 {
            let lo = self.mag[0] as u64;
            let hi = self.mag.get(1).copied().unwrap_or(0) as u64;
            (lo | (hi << 32)) << ((-keep_shift) as u32)
        } else {
            let shift = keep_shift as usize;
            let kept = extract_top_u64(&self.mag, shift);
            let guard = bit_at(&self.mag, shift - 1);
            let sticky = any_low_bits(&self.mag, shift - 1);
            let round_up = guard && (sticky || (kept & 1) != 0);
            kept + u64::from(round_up)
        };
        if is_normal {
            let mut biased = (msb_exp + 1023) as u64;
            if mant == (1u64 << 53) {
                mant >>= 1;
                biased += 1;
            }
            if biased >= 0x7ff {
                return f64::from_bits(sign | f64::INFINITY.to_bits());
            }
            f64::from_bits(sign | (biased << 52) | (mant & ((1u64 << 52) - 1)))
        } else {
            // Subnormal (0..2^52 - 1), or carried up to 2^52 which is the smallest normal.
            f64::from_bits(sign | mant)
        }
    }

    /// Nearest IEEE-754 `f64`, rounded once (to nearest, ties to even).
    pub fn to_f64(&self) -> f64 {
        self.encode_f64(0)
    }

    pub fn cmp_value(&self, o: &BigInt) -> Ordering {
        match (self.neg, o.neg) {
            (false, true) => Ordering::Greater,
            (true, false) => Ordering::Less,
            (false, false) => cmp_mag(&self.mag, &o.mag),
            (true, true) => cmp_mag(&o.mag, &self.mag),
        }
    }
}

/// Whether bit `k` (0-indexed from LSB) of magnitude `a` is set.
#[inline]
fn bit_at(a: &[u32], k: usize) -> bool {
    let limb = k / 32;
    let bit = k % 32;
    (a.get(limb).copied().unwrap_or(0) >> bit) & 1 != 0
}

/// Whether any bit strictly below index `n` (i.e. bits `0..n`) of magnitude `a` is nonzero.
fn any_low_bits(a: &[u32], n: usize) -> bool {
    let full = n / 32;
    let rem = n % 32;
    if a.iter().take(full).any(|&l| l != 0) {
        return true;
    }
    if rem > 0 {
        if let Some(&limb) = a.get(full) {
            if limb & ((1u32 << rem) - 1) != 0 {
                return true;
            }
        }
    }
    false
}

/// Extracts `a >> shift` as a `u64`, assuming `bit_len(a) - shift <= 64`.
fn extract_top_u64(a: &[u32], shift: usize) -> u64 {
    let limb = shift / 32;
    let bit = shift % 32;
    let l0 = a.get(limb).copied().unwrap_or(0) as u64;
    let l1 = a.get(limb + 1).copied().unwrap_or(0) as u64;
    if bit == 0 {
        l0 | (l1 << 32)
    } else {
        let l2 = a.get(limb + 2).copied().unwrap_or(0) as u64;
        (l0 >> bit) | (l1 << (32 - bit)) | (l2 << (64 - bit))
    }
}

fn shl_mag_right(a: &[u32], n: usize) -> Vec<u32> {
    let (limbs, bits) = (n / 32, n % 32);
    let mut out: Vec<u32> = a.iter().skip(limbs).copied().collect();
    if bits > 0 {
        for i in 0..out.len() {
            let hi = out.get(i + 1).copied().unwrap_or(0);
            out[i] = (out[i] >> bits) | (hi << (32 - bits));
        }
    }
    trim(&mut out);
    out
}

/// Exposed for the shifting primitives.
pub fn shift_left(a: &BigInt, n: usize) -> BigInt {
    BigInt::from_parts(a.neg, shl_mag(&a.mag, n))
}

/// Two's-complement limbs of `a`, `len` limbs long (sign-extended).
fn twos(a: &BigInt, len: usize) -> Vec<u32> {
    let mut v: Vec<u32> = a.mag.clone();
    v.resize(len, 0);
    if a.neg {
        // -x = !(x - 1) for the magnitude x.
        let mut borrow = true;
        for limb in v.iter_mut() {
            if borrow {
                let (r, b) = limb.overflowing_sub(1);
                *limb = r;
                borrow = b;
            }
        }
        for limb in v.iter_mut() {
            *limb = !*limb;
        }
    }
    v
}

/// The value of two's-complement limbs.
fn from_twos(mut v: Vec<u32>) -> BigInt {
    let neg = v.last().is_some_and(|top| top & 0x8000_0000 != 0);
    if neg {
        for limb in v.iter_mut() {
            *limb = !*limb;
        }
        let mut carry = true;
        for limb in v.iter_mut() {
            if carry {
                let (r, c) = limb.overflowing_add(1);
                *limb = r;
                carry = c;
            }
        }
    }
    trim(&mut v);
    BigInt::from_parts(neg && !v.is_empty(), v)
}

/// Bitwise and, or, xor on arbitrary integers (two's complement, as GHC defines them).
pub fn bitwise(a: &BigInt, b: &BigInt, op: fn(u32, u32) -> u32) -> BigInt {
    let len = a.mag.len().max(b.mag.len()) + 1;
    let x = twos(a, len);
    let y = twos(b, len);
    from_twos(x.iter().zip(&y).map(|(p, q)| op(*p, *q)).collect())
}

/// Arithmetic shift right: floor division by 2^n.
pub fn shift_right(a: &BigInt, n: usize) -> BigInt {
    if n == 0 || a.mag.is_empty() {
        return a.clone();
    }
    let bits = bit_len(&a.mag);
    if n >= bits {
        return if a.neg { BigInt::from_i64(-1) } else { BigInt::zero() };
    }
    let mut q = shl_mag_right(&a.mag, n);
    if a.neg && any_low_bits(&a.mag, n) {
        q = add_mag(&q, &[1]);
    }
    BigInt::from_parts(a.neg, q)
}

/// The number of bits of the magnitude (0 for zero).
pub fn bit_length(a: &BigInt) -> usize {
    match a.mag.last() {
        None => 0,
        Some(top) => (a.mag.len() - 1) * 32 + (32 - top.leading_zeros() as usize),
    }
}

/// The number of 64-bit words of the magnitude.
pub fn limb64_count(a: &BigInt) -> usize {
    a.mag.len().div_ceil(2)
}

/// The i-th 64-bit word of the magnitude (0 beyond its end).
pub fn limb64(a: &BigInt, i: usize) -> u64 {
    let lo = a.mag.get(2 * i).copied().unwrap_or(0) as u64;
    let hi = a.mag.get(2 * i + 1).copied().unwrap_or(0) as u64;
    lo | (hi << 32)
}

/// `popCount` of an Integer, as GHC's `integerPopCount#`: the one bits of the magnitude,
/// negated for a negative value.
pub fn popcount(a: &BigInt) -> i64 {
    let n: i64 = a.mag.iter().map(|l| l.count_ones() as i64).sum();
    if a.neg { -n } else { n }
}

/// Whether bit `n` of the two's-complement value is set.
pub fn test_bit(a: &BigInt, n: usize) -> bool {
    let limb = n / 32;
    if limb >= a.mag.len() {
        return a.neg;
    }
    let b = (a.mag[limb] >> (n % 32)) & 1 != 0;
    if !a.neg {
        b
    } else if any_low_bits(&a.mag, n) {
        !b
    } else {
        b
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The previous binary long division, as the reference for algorithm D.
    fn divrem_binary(a: &[u32], b: &[u32]) -> (Vec<u32>, Vec<u32>) {
        if cmp_mag(a, b) == Ordering::Less {
            return (Vec::new(), a.to_vec());
        }
        let shift = bit_len(a) - bit_len(b);
        let mut divisor = shl_mag(b, shift);
        let mut rem = a.to_vec();
        let mut quot = vec![0u32; shift / 32 + 1];
        for s in (0..=shift).rev() {
            if cmp_mag(&rem, &divisor) != Ordering::Less {
                rem = sub_mag(&rem, &divisor);
                quot[s / 32] |= 1 << (s % 32);
            }
            shr1_mag(&mut divisor);
        }
        trim(&mut quot);
        (quot, rem)
    }

    fn shr1_mag(a: &mut Vec<u32>) {
        let mut carry = 0u32;
        for x in a.iter_mut().rev() {
            let new_carry = *x & 1;
            *x = (*x >> 1) | (carry << 31);
            carry = new_carry;
        }
        trim(a);
    }

    #[test]
    fn algorithm_d_matches_binary_division() {
        let mut x: u64 = 0x9e37_79b9_7f4a_7c15;
        let mut next = || {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x
        };
        // Limbs drawn from edge values and random ones, so normalisation, the qhat correction
        // and the add-back step are all exercised.
        let edges = [0u32, 1, 0x7fff_ffff, 0x8000_0000, 0xffff_fffe, 0xffff_ffff];
        let limb = |r: u64| if r % 3 == 0 { edges[(r >> 8) as usize % edges.len()] } else { (r >> 16) as u32 };
        for _ in 0..4000 {
            let la = 1 + (next() % 9) as usize;
            let lb = 1 + (next() % 6) as usize;
            let mut a: Vec<u32> = (0..la).map(|_| limb(next())).collect();
            let mut b: Vec<u32> = (0..lb).map(|_| limb(next())).collect();
            trim(&mut a);
            trim(&mut b);
            if b.is_empty() {
                continue;
            }
            assert_eq!(divrem_mag(&a, &b), divrem_binary(&a, &b), "{a:?} / {b:?}");
        }
    }

    #[test]
    fn decimal_roundtrip() {
        let s = "-123456789012345678901234567890";
        assert_eq!(BigInt::parse(s).unwrap().to_decimal(), s);
    }

    #[test]
    fn arithmetic() {
        let a = BigInt::parse("100000000000000000000").unwrap();
        let b = BigInt::parse("333333333").unwrap();
        assert_eq!(a.mul(&b).to_decimal(), "33333333300000000000000000000");
        let (q, r) = a.quot_rem(&b);
        assert_eq!(q.mul(&b).add(&r), a);
        let (dq, dr) = BigInt::from_i64(-7).div_mod(&BigInt::from_i64(2));
        assert_eq!((dq.to_i64(), dr.to_i64()), (Some(-4), Some(1)));
    }
}

#[cfg(test)]
mod bit_tests {
    use super::*;

    #[test]
    fn bitwise_matches_i64() {
        for &(x, y) in &[(12i64, 10i64), (-12, 10), (-7, -3), (5, -1)] {
            let a = BigInt::from_i64(x);
            let b = BigInt::from_i64(y);
            assert_eq!(bitwise(&a, &b, |p, q| p & q).to_i64(), Some(x & y));
            assert_eq!(bitwise(&a, &b, |p, q| p | q).to_i64(), Some(x | y));
            assert_eq!(bitwise(&a, &b, |p, q| p ^ q).to_i64(), Some(x ^ y));
        }
    }

    #[test]
    fn shifts_and_bits() {
        assert_eq!(shift_right(&BigInt::from_i64(-5), 1).to_i64(), Some(-3));
        assert_eq!(shift_right(&BigInt::from_i64(40), 3).to_i64(), Some(5));
        assert_eq!(bit_length(&BigInt::from_i64(1024)), 11);
        assert_eq!(popcount(&BigInt::from_i64(255)), 8);
        assert_eq!(popcount(&BigInt::from_i64(-255)), -8);
        assert!(test_bit(&BigInt::from_i64(-1), 100));
        assert!(!test_bit(&BigInt::from_i64(4), 0));
        assert!(test_bit(&BigInt::from_i64(4), 2));

        // Huge shifts & bit indices must be O(1) and exact.
        assert_eq!(shift_right(&BigInt::from_i64(42), 10_000_000), BigInt::zero());
        assert_eq!(shift_right(&BigInt::from_i64(-42), 10_000_000), BigInt::from_i64(-1));
        assert_eq!(shift_right(&BigInt::zero(), 10_000_000), BigInt::zero());
        assert!(!test_bit(&BigInt::from_i64(42), 10_000_000));
        assert!(test_bit(&BigInt::from_i64(-42), 10_000_000));

        // Multi-limb negative shift_right & test_bit across 32-bit limb boundaries.
        let p100 = shift_left(&BigInt::from_i64(1), 100);
        let neg_p100 = p100.neg();
        let neg_p100_minus_1 = neg_p100.sub(&BigInt::from_i64(1));
        let neg_p100_plus_1 = neg_p100.add(&BigInt::from_i64(1));
        assert_eq!(shift_right(&neg_p100, 100), BigInt::from_i64(-1));
        assert_eq!(shift_right(&neg_p100_minus_1, 100), BigInt::from_i64(-2));
        assert_eq!(shift_right(&neg_p100_plus_1, 100), BigInt::from_i64(-1));
        assert_eq!(shift_right(&neg_p100, 64), shift_left(&BigInt::from_i64(-1), 36));
        assert_eq!(shift_right(&neg_p100_minus_1, 64), shift_left(&BigInt::from_i64(-1), 36).sub(&BigInt::from_i64(1)));

        for x in [&p100, &neg_p100, &neg_p100_minus_1, &neg_p100_plus_1] {
            let limbs = twos(x, 6);
            for bit in 0..160 {
                let expected = (limbs[bit / 32] >> (bit % 32)) & 1 != 0;
                assert_eq!(test_bit(x, bit), expected, "bit {bit} mismatch");
            }
        }
    }

    #[test]
    fn to_f64_and_encode_f64_ieee_exact() {
        let pow2 = |n: usize| shift_left(&BigInt::from_i64(1), n);

        // Sticky-bit double-rounding test: 2^64 + 2^11 is exact tie (rounds to even = 2^64),
        // while 2^64 + 2^11 + 1 is strictly above tie (must round UP to next f64).
        let tie64 = pow2(64).add(&pow2(11));
        let above64 = tie64.add(&BigInt::from_i64(1));
        assert_eq!(tie64.to_f64().to_bits(), 0x43f0_0000_0000_0000);
        assert_eq!(above64.to_f64().to_bits(), 0x43f0_0000_0000_0001);
        assert_eq!(above64.neg().to_f64().to_bits(), 0xc3f0_0000_0000_0001);

        // Max-finite boundary: 2^1024 - 2^971 - 1 and 2^1024 - 2^970 - 1 must be finite MAX;
        // 2^1024 - 2^970 is exact tie to 2^1024 (odd mantissa -> rounds up to +Inf).
        let max_finite_below = pow2(1024).sub(&pow2(971)).sub(&BigInt::from_i64(1));
        let max_finite_top = pow2(1024).sub(&pow2(970)).sub(&BigInt::from_i64(1));
        let min_inf = pow2(1024).sub(&pow2(970));
        assert_eq!(max_finite_below.to_f64().to_bits(), f64::MAX.to_bits());
        assert_eq!(max_finite_top.to_f64().to_bits(), f64::MAX.to_bits());
        assert_eq!(min_inf.to_f64().to_bits(), f64::INFINITY.to_bits());
        assert_eq!(min_inf.neg().to_f64().to_bits(), f64::NEG_INFINITY.to_bits());

        // encode_f64 with huge mantissa + compensating negative exponent (no intermediate Inf!)
        assert_eq!(pow2(1024).encode_f64(-1024).to_bits(), 1.0f64.to_bits());
        assert_eq!(pow2(1088).add(&BigInt::from_i64(1)).encode_f64(-1088).to_bits(), 1.0f64.to_bits());
        assert_eq!(
            pow2(1088).add(&pow2(1035)).add(&BigInt::from_i64(1)).encode_f64(-1088).to_bits(),
            0x3ff0_0000_0000_0001
        );

        // Subnormal boundaries.
        assert_eq!(BigInt::from_i64(1).encode_f64(-1074).to_bits(), 1);
        assert_eq!(BigInt::from_i64(1).encode_f64(-1075).to_bits(), 0);
        assert_eq!(BigInt::from_i64(3).encode_f64(-1076).to_bits(), 1);
        assert_eq!(BigInt::from_i64(-1).encode_f64(-2000).to_bits(), 1u64 << 63);
        let half_min_normal = pow2(53).sub(&BigInt::from_i64(1));
        assert_eq!(half_min_normal.encode_f64(-1075).to_bits(), f64::MIN_POSITIVE.to_bits());
    }
}

/// `x * 2^e`, rounded once (to nearest, ties to even), as C's `ldexp`.
pub fn ldexp(x: f64, e: i64) -> f64 {
    if x == 0.0 || !x.is_finite() {
        return x;
    }
    let bits = x.to_bits();
    let neg = bits >> 63 == 1;
    let exp = ((bits >> 52) & 0x7ff) as i64;
    let frac = bits & ((1u64 << 52) - 1);
    // x = m * 2^q with m an integer below 2^53.
    let (m, q) = if exp == 0 { (frac, -1074) } else { (frac | (1 << 52), exp - 1075) };
    // Normalise m to exactly 53 bits.
    let shift = m.leading_zeros() as i64 - 11;
    let (m, q) = (m << shift, q - shift);
    let q = q.saturating_add(e.clamp(-1 << 20, 1 << 20));
    // The biased exponent of the result if normal: m * 2^q = 1.f * 2^(q + 52).
    let biased = q + 52 + 1023;
    let out = if biased >= 0x7ff {
        f64::INFINITY.to_bits()
    } else if biased >= 1 {
        ((biased as u64) << 52) | (m & ((1u64 << 52) - 1))
    } else {
        // Subnormal: the mantissa is m * 2^(q + 1074), rounded to nearest even.
        let drop = -(q + 1074);
        if drop > 54 {
            0
        } else {
            let kept = m >> drop;
            let rest = m & ((1u64 << drop) - 1);
            let half = 1u64 << (drop - 1);
            // A carry out of the fraction field makes the smallest normal number, as it should.
            if rest > half || (rest == half && kept & 1 == 1) { kept + 1 } else { kept }
        }
    };
    f64::from_bits(out | ((neg as u64) << 63))
}
