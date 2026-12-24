//! `Integer` primitives of the bignum stand-in. An `Integer` is an `IS` box (a machine word), or
//! `IP`/`IN` with a `BYTES` object of little-endian 64-bit magnitude limbs.
//!
//! Hot arithmetic and comparison operations execute directly on `i64` (for `IS`) or base-2^64
//! `u64` limbs (reading straight from the Haskell heap without allocating intermediate `Vec<u32>`
//! or `String` values).

use std::cmp::Ordering;

use super::heap::{self, kind, Word};
use super::prims::{
    bool_value, con1_id, force_arg, int_of, int_value, integer_of, integer_value, CON_IN, CON_IP,
    CON_IS,
};
use super::Machine;
use crate::interp::bigint::{
    bitwise, limb64, limb64_count, shift_left, shift_right, BigInt,
};

/// Pre-classified hot `Integer` primitives dispatched directly from `hsc_prim`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IntegerOp {
    Add,
    Sub,
    Mul,
    Quot,
    Rem,
    Div,
    Mod,
    QuotRem,
    DivMod,
    Negate,
    Abs,
    Signum,
    Eq,
    Lt,
    Le,
    ToInt,
    FromInt,
    And,
    Or,
    Xor,
    ShiftL,
    ShiftR,
    TestBit,
    PopCount,
    Log2,
    ToDouble,
    Gcd,
    DecodeDouble,
    EncodeDouble,
    BigNatSize,
    BigNatIndex,
}

impl IntegerOp {
    pub fn classify(name: &str) -> Option<Self> {
        Some(match name {
            "integerAdd" => Self::Add,
            "integerSub" => Self::Sub,
            "integerMul" => Self::Mul,
            "integerQuot" => Self::Quot,
            "integerRem" => Self::Rem,
            "integerDiv" => Self::Div,
            "integerMod" => Self::Mod,
            "integerQuotRem" => Self::QuotRem,
            "integerDivMod" => Self::DivMod,
            "integerNegate" => Self::Negate,
            "integerAbs" => Self::Abs,
            "integerSignum" => Self::Signum,
            "integerEq" => Self::Eq,
            "integerLt" => Self::Lt,
            "integerLe" => Self::Le,
            "integerToInt" => Self::ToInt,
            "intToInteger" => Self::FromInt,
            "integerAnd" => Self::And,
            "integerOr" => Self::Or,
            "integerXor" => Self::Xor,
            "integerShiftL" => Self::ShiftL,
            "integerShiftR" => Self::ShiftR,
            "integerTestBit" => Self::TestBit,
            "integerPopCount" => Self::PopCount,
            "integerLog2" => Self::Log2,
            "integerToDouble" => Self::ToDouble,
            "integerGcd" => Self::Gcd,
            "integerDecodeDouble" => Self::DecodeDouble,
            "integerEncodeDouble" => Self::EncodeDouble,
            "bigNatSize" => Self::BigNatSize,
            "bigNatIndex" => Self::BigNatIndex,
            _ => return None,
        })
    }

    #[inline]
    pub fn run(self, m: &mut Machine) -> Word {
        match self {
            Self::Add => op_add(m),
            Self::Sub => op_sub(m),
            Self::Mul => op_mul(m),
            Self::Quot => op_divop(m, DivKind::Quot),
            Self::Rem => op_divop(m, DivKind::Rem),
            Self::Div => op_divop(m, DivKind::Div),
            Self::Mod => op_divop(m, DivKind::Mod),
            Self::QuotRem => op_quotrem(m, false),
            Self::DivMod => op_quotrem(m, true),
            Self::Negate => op_negate(m),
            Self::Abs => op_abs(m),
            Self::Signum => op_signum(m),
            Self::Eq => op_cmp(m, CmpKind::Eq),
            Self::Lt => op_cmp(m, CmpKind::Lt),
            Self::Le => op_cmp(m, CmpKind::Le),
            Self::ToInt => op_to_int(m),
            Self::FromInt => op_from_int(m),
            Self::And => op_bitwise(m, 0),
            Self::Or => op_bitwise(m, 1),
            Self::Xor => op_bitwise(m, 2),
            Self::ShiftL => op_shift_l(m),
            Self::ShiftR => op_shift_r(m),
            Self::TestBit => op_test_bit(m),
            Self::PopCount => op_popcount(m),
            Self::Log2 => op_log2(m),
            Self::ToDouble => op_to_double(m),
            Self::Gcd => op_gcd(m),
            Self::DecodeDouble => op_decode_double(m),
            Self::EncodeDouble => op_encode_double(m),
            Self::BigNatSize => op_bignat_size(m),
            Self::BigNatIndex => op_bignat_index(m),
        }
        .unwrap_or(0)
    }
}

#[derive(Clone, Copy)]
enum DivKind {
    Quot,
    Rem,
    Div,
    Mod,
}

#[derive(Clone, Copy)]
enum CmpKind {
    Eq,
    Lt,
    Le,
}

// ----- Fast forcing & heap decoding -------------------------------------------------------------

/// Forces `m.args[k]` and its payload field (`INT` for `IS`, `BYTES` for `IP`/`IN`).
#[inline(always)]
fn force_integer_arg(m: &mut Machine, k: usize) -> Option<Word> {
    let mut v = m.args[k];
    if !heap::is_tagged(v) && matches!(heap::kind_of(m.heap_get_acquire(v, 0)), kind::THUNK | kind::IND) {
        v = force_arg(m, k)?;
    }
    let field = m.heap_get_acquire(v, 1);
    if !heap::is_tagged(field) && matches!(heap::kind_of(m.heap_get_acquire(field, 0)), kind::THUNK | kind::IND) {
        // Forcing the inner thunk updates it in place with an IND (and may move `v` via GC).
        let _ = m.force(field)?;
        v = m.args[k];
    }
    Some(v)
}

#[inline(always)]
fn follow_ind(m: &Machine, mut p: Word) -> Word {
    while !heap::is_tagged(p) && heap::kind_of(m.heap_get_acquire(p, 0)) == kind::IND {
        p = m.heap_get_acquire(p, 1);
    }
    p
}

/// Decoded view of an already-forced `Integer` on the heap (valid until the next GC).
#[derive(Clone, Copy)]
enum IntView {
    Small(i64),
    Big { neg: bool, bp: Word, len: usize },
}

#[inline(always)]
fn view_forced(m: &Machine, v: Word) -> IntView {
    let id = heap::aux_of(m.heap_get(v, 0));
    let field = follow_ind(m, m.heap_get(v, 1));
    if id == CON_IS {
        return IntView::Small(int_of(m, field));
    }
    let neg = id == CON_IN;
    let mut len = heap::size_of(m.heap_get(field, 0)) as usize;
    // SAFETY: `field` is a forced `BYTES` object with `len` 64-bit limb words.
    let ptr = unsafe { (heap::untag(field) as *const u64).add(1) };
    while len > 0 && unsafe { *ptr.add(len - 1) } == 0 {
        len -= 1;
    }
    if len == 0 {
        return IntView::Small(0);
    }
    if len == 1 {
        let w = unsafe { *ptr };
        if !neg && w <= i64::MAX as u64 {
            return IntView::Small(w as i64);
        }
        if neg && w <= (i64::MAX as u64) + 1 {
            return IntView::Small(0i64.wrapping_sub(w as i64));
        }
    }
    IntView::Big { neg, bp: field, len }
}

/// SAFETY: `bp` must be a valid `BYTES` object with at least `len` limb words, and no GC may occur
/// while the returned slice is alive.
#[inline(always)]
unsafe fn limbs_of<'a>(bp: Word, len: usize) -> &'a [u64] {
    std::slice::from_raw_parts((heap::untag(bp) as *const u64).add(1), len)
}

#[inline(always)]
fn is_value(m: &mut Machine, n: i64) -> Word {
    if let Some(p) = super::prims::cached_is(n) {
        return p;
    }
    if m.hp + 32 <= m.hplim {
        let iv = m.hp;
        let p = iv + 16;
        m.hp = p + 16;
        m.heap_set(iv, heap::header(kind::INT, 1, 0));
        m.heap_set(iv + 8, n as Word);
        m.heap_set(p, heap::header(kind::CON, 1, CON_IS));
        m.heap_set(p + 8, heap::tag_ptr(iv, 1));
        return heap::tag_ptr(p, 1);
    }
    m.reserve(4);
    let iv = int_value(m, n);
    con1_id(m, CON_IS, iv)
}

#[inline(always)]
fn small_sign_mag(n: i64) -> (bool, u64) {
    (n < 0, n.unsigned_abs())
}

/// Encodes a signed 128-bit value (magnitude + sign) as `IS`, `IP`, or `IN`.
#[inline]
fn encode_u128(m: &mut Machine, neg: bool, mag: u128) -> Word {
    if mag == 0 {
        return is_value(m, 0);
    }
    let lo = mag as u64;
    let hi = (mag >> 64) as u64;
    if hi == 0 {
        if !neg && lo <= i64::MAX as u64 {
            return is_value(m, lo as i64);
        }
        if neg && lo <= (i64::MAX as u64) + 1 {
            return is_value(m, 0i64.wrapping_sub(lo as i64));
        }
        m.reserve(6);
        let bp = m.alloc(2);
        m.heap_set(bp, heap::header(kind::BYTES, 1, 8));
        m.heap_set(bp + 8, lo);
        return con1_id(m, if neg { CON_IN } else { CON_IP }, heap::tag_ptr(bp, 1));
    }
    m.reserve(6);
    let bp = m.alloc(3);
    m.heap_set(bp, heap::header(kind::BYTES, 2, 16));
    m.heap_set(bp + 8, lo);
    m.heap_set(bp + 16, hi);
    con1_id(m, if neg { CON_IN } else { CON_IP }, heap::tag_ptr(bp, 1))
}

/// Encodes normalized base-2^64 magnitude limbs with sign `neg` on the Haskell heap.
fn encode_u64_limbs(m: &mut Machine, neg: bool, mut limbs: &[u64]) -> Word {
    while limbs.last() == Some(&0) {
        limbs = &limbs[..limbs.len() - 1];
    }
    if limbs.is_empty() {
        return is_value(m, 0);
    }
    if limbs.len() == 1 {
        let w = limbs[0];
        if !neg && w <= i64::MAX as u64 {
            return is_value(m, w as i64);
        }
        if neg && w <= (i64::MAX as u64) + 1 {
            return is_value(m, 0i64.wrapping_sub(w as i64));
        }
    }
    let words = limbs.len();
    m.reserve(words + 5);
    let bp = m.alloc(1 + words);
    m.heap_set(bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
    // SAFETY: `bp` was just allocated with `1 + words` words.
    unsafe {
        std::ptr::copy_nonoverlapping(limbs.as_ptr(), (bp as *mut u64).add(1), words);
    }
    con1_id(m, if neg { CON_IN } else { CON_IP }, heap::tag_ptr(bp, 1))
}

/// Forces both binary integer arguments; GC-safe because both are stored in `m.args[0..2]`.
#[inline(always)]
fn force_two(m: &mut Machine) -> Option<(IntView, IntView)> {
    let _ = force_integer_arg(m, 0)?;
    let vb = force_integer_arg(m, 1)?;
    let va = m.args[0];
    Some((view_forced(m, va), view_forced(m, vb)))
}

// ----- Base-2^64 magnitude arithmetic -----------------------------------------------------------

#[inline]
fn cmp_mag64(a: &[u64], b: &[u64]) -> Ordering {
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

fn add_mag64(a: &[u64], b: &[u64]) -> Vec<u64> {
    let (long, short) = if a.len() >= b.len() { (a, b) } else { (b, a) };
    let mut out = Vec::with_capacity(long.len() + 1);
    let mut carry = 0u64;
    for i in 0..short.len() {
        let (s1, c1) = long[i].overflowing_add(short[i]);
        let (s2, c2) = s1.overflowing_add(carry);
        out.push(s2);
        carry = (c1 as u64) + (c2 as u64);
    }
    for &x in &long[short.len()..] {
        let (s, c) = x.overflowing_add(carry);
        out.push(s);
        carry = c as u64;
    }
    if carry != 0 {
        out.push(carry);
    }
    out
}

/// `a - b` where `a >= b` in magnitude.
fn sub_mag64(a: &[u64], b: &[u64]) -> Vec<u64> {
    let mut out = Vec::with_capacity(a.len());
    let mut borrow = 0u64;
    for i in 0..b.len() {
        let (d1, b1) = a[i].overflowing_sub(b[i]);
        let (d2, b2) = d1.overflowing_sub(borrow);
        out.push(d2);
        borrow = (b1 as u64) + (b2 as u64);
    }
    for &x in &a[b.len()..] {
        let (d, b1) = x.overflowing_sub(borrow);
        out.push(d);
        borrow = b1 as u64;
    }
    while out.last() == Some(&0) {
        out.pop();
    }
    out
}

/// Adds `src * k` into `dst[..src.len()]` and returns the carry out.
#[inline(always)]
unsafe fn addmul_limb(dst: *mut u64, src: *const u64, len: usize, k: u64) -> u64 {
    let k128 = k as u128;
    let mut carry = 0u128;
    let mut i = 0usize;
    while i + 4 <= len {
        let t0 = (*dst.add(i) as u128) + (*src.add(i) as u128) * k128 + carry;
        *dst.add(i) = t0 as u64;
        let t1 = (*dst.add(i + 1) as u128) + (*src.add(i + 1) as u128) * k128 + (t0 >> 64);
        *dst.add(i + 1) = t1 as u64;
        let t2 = (*dst.add(i + 2) as u128) + (*src.add(i + 2) as u128) * k128 + (t1 >> 64);
        *dst.add(i + 2) = t2 as u64;
        let t3 = (*dst.add(i + 3) as u128) + (*src.add(i + 3) as u128) * k128 + (t2 >> 64);
        *dst.add(i + 3) = t3 as u64;
        carry = t3 >> 64;
        i += 4;
    }
    while i < len {
        let t = (*dst.add(i) as u128) + (*src.add(i) as u128) * k128 + carry;
        *dst.add(i) = t as u64;
        carry = t >> 64;
        i += 1;
    }
    carry as u64
}

/// Schoolbook `out[..a.len() + b.len()] = a * b` (caller provides zeroed `out`).
fn mul_schoolbook(a: &[u64], b: &[u64], out: &mut [u64]) {
    let (long, short) = if a.len() >= b.len() { (a, b) } else { (b, a) };
    let llen = long.len();
    for (i, &x) in short.iter().enumerate() {
        if x == 0 {
            continue;
        }
        // SAFETY: `out.len() >= i + llen + 1` and `long.len() == llen`.
        let mut carry = unsafe { addmul_limb(out.as_mut_ptr().add(i), long.as_ptr(), llen, x) };
        let mut k = i + llen;
        while carry != 0 {
            let (s, c) = out[k].overflowing_add(carry);
            out[k] = s;
            carry = c as u64;
            k += 1;
        }
    }
}

/// Schoolbook squaring `out[..2 * a.len()] = a * a` (caller provides zeroed `out`).
fn sqr_schoolbook(a: &[u64], out: &mut [u64]) {
    let n = a.len();
    // 1. Off-diagonal products `a[i] * a[j]` for `j > i`.
    for i in 0..n {
        let x = a[i];
        if x == 0 || i + 1 >= n {
            continue;
        }
        let rem = n - (i + 1);
        // SAFETY: `out` has `2 * n` words; `2 * i + 1 + rem = i + n < 2 * n`.
        let mut carry = unsafe {
            addmul_limb(out.as_mut_ptr().add(2 * i + 1), a.as_ptr().add(i + 1), rem, x)
        };
        let mut k = i + n;
        while carry != 0 {
            let (s, c) = out[k].overflowing_add(carry);
            out[k] = s;
            carry = c as u64;
            k += 1;
        }
    }
    // 2. Double the off-diagonal sum (`<< 1`).
    let mut bit = 0u64;
    for w in out.iter_mut().take(2 * n) {
        let next_bit = *w >> 63;
        *w = (*w << 1) | bit;
        bit = next_bit;
    }
    // 3. Add diagonal squares `a[i]^2` at positions `2*i` and `2*i + 1`.
    let mut carry = 0u64;
    for (i, &x) in a.iter().enumerate() {
        let sq = (x as u128) * (x as u128);
        let lo = sq as u64;
        let hi = (sq >> 64) as u64;
        let (s0, c0a) = out[2 * i].overflowing_add(lo);
        let (s0, c0b) = s0.overflowing_add(carry);
        out[2 * i] = s0;
        let c0 = (c0a as u64) + (c0b as u64);
        let (s1, c1a) = out[2 * i + 1].overflowing_add(hi);
        let (s1, c1b) = s1.overflowing_add(c0);
        out[2 * i + 1] = s1;
        carry = (c1a as u64) + (c1b as u64);
    }
}

/// Adds `src` into `dst` (with carry propagation); caller guarantees `dst` is wide enough.
#[inline]
fn add_into(dst: &mut [u64], src: &[u64]) {
    let mut carry = 0u64;
    for i in 0..src.len() {
        let (s1, c1) = dst[i].overflowing_add(src[i]);
        let (s2, c2) = s1.overflowing_add(carry);
        dst[i] = s2;
        carry = (c1 as u64) + (c2 as u64);
    }
    let mut k = src.len();
    while carry != 0 {
        let (s, c) = dst[k].overflowing_add(carry);
        dst[k] = s;
        carry = c as u64;
        k += 1;
    }
}

/// Subtracts `src` from `dst` (`dst >= src`).
#[inline]
fn sub_into(dst: &mut [u64], src: &[u64]) {
    let mut borrow = 0u64;
    for i in 0..src.len() {
        let (d1, b1) = dst[i].overflowing_sub(src[i]);
        let (d2, b2) = d1.overflowing_sub(borrow);
        dst[i] = d2;
        borrow = (b1 as u64) + (b2 as u64);
    }
    let mut k = src.len();
    while borrow != 0 {
        let (d, b) = dst[k].overflowing_sub(borrow);
        dst[k] = d;
        borrow = b as u64;
        k += 1;
    }
}

const KARATSUBA_CUTOFF: usize = 32;

fn mul_mag64_slice(mut a: &[u64], mut b: &[u64], out: &mut [u64]) {
    while a.last() == Some(&0) {
        a = &a[..a.len() - 1];
    }
    while b.last() == Some(&0) {
        b = &b[..b.len() - 1];
    }
    if a.is_empty() || b.is_empty() {
        return;
    }
    let same = a.as_ptr() == b.as_ptr() && a.len() == b.len();
    if a.len().min(b.len()) < KARATSUBA_CUTOFF {
        if same {
            sqr_schoolbook(a, out);
        } else {
            mul_schoolbook(a, b, out);
        }
        return;
    }
    // Split at half of the larger operand; when inputs are very unbalanced, split the larger one.
    let (long, short) = if a.len() >= b.len() { (a, b) } else { (b, a) };
    if long.len() >= 2 * short.len() {
        let chunk = short.len();
        let mut prod = vec![0u64; 2 * chunk];
        let mut pos = 0usize;
        while pos < long.len() {
            let end = (pos + chunk).min(long.len());
            let sub = &long[pos..end];
            let plen = sub.len() + short.len();
            prod[..plen].fill(0);
            mul_mag64_slice(sub, short, &mut prod[..plen]);
            add_into(&mut out[pos..], &prod[..plen]);
            pos = end;
        }
        return;
    }
    let m = long.len() / 2;
    let (a0, a1) = (&a[..m], &a[m..]);
    let (b0, b1) = (&b[..m], &b[m..]);
    // z0 = a0 * b0 (stored directly at out[..2*m])
    mul_mag64_slice(a0, b0, &mut out[..2 * m]);
    // z2 = a1 * b1 (stored directly at out[2*m..])
    let z2_len = a1.len() + b1.len();
    mul_mag64_slice(a1, b1, &mut out[2 * m..2 * m + z2_len]);
    // sa = a0 + a1, sb = b0 + b1
    let mut sa = vec![0u64; a0.len().max(a1.len()) + 1];
    sa[..a0.len()].copy_from_slice(a0);
    add_into(&mut sa, a1);
    while sa.last() == Some(&0) {
        sa.pop();
    }
    let mut z1 = if same {
        let mut z = vec![0u64; 2 * sa.len()];
        mul_mag64_slice(&sa, &sa, &mut z);
        z
    } else {
        let mut sb = vec![0u64; b0.len().max(b1.len()) + 1];
        sb[..b0.len()].copy_from_slice(b0);
        add_into(&mut sb, b1);
        while sb.last() == Some(&0) {
            sb.pop();
        }
        let mut z = vec![0u64; sa.len() + sb.len()];
        mul_mag64_slice(&sa, &sb, &mut z);
        z
    };
    // z1 = (a0 + a1)*(b0 + b1) - z0 - z2
    let mut z0_end = 2 * m;
    while z0_end > 0 && out[z0_end - 1] == 0 {
        z0_end -= 1;
    }
    if z0_end > 0 {
        sub_into(&mut z1, &out[..z0_end]);
    }
    let mut z2_end = z2_len;
    while z2_end > 0 && out[2 * m + z2_end - 1] == 0 {
        z2_end -= 1;
    }
    if z2_end > 0 {
        sub_into(&mut z1, &out[2 * m..2 * m + z2_end]);
    }
    let mut z1_len = z1.len();
    while z1_len > 0 && z1[z1_len - 1] == 0 {
        z1_len -= 1;
    }
    if z1_len > 0 {
        add_into(&mut out[m..], &z1[..z1_len]);
    }
}

fn mul_mag64(a: &[u64], b: &[u64]) -> Vec<u64> {
    if a.is_empty() || b.is_empty() {
        return Vec::new();
    }
    let mut out = vec![0u64; a.len() + b.len()];
    mul_mag64_slice(a, b, &mut out);
    while out.last() == Some(&0) {
        out.pop();
    }
    out
}

/// Hardware 128-by-64 unsigned division when `hi < d` (guaranteed no overflow).
#[inline(always)]
fn div_rem_u128_by_u64(hi: u64, lo: u64, d: u64) -> (u64, u64) {
    debug_assert!(hi < d);
    #[cfg(target_arch = "x86_64")]
    unsafe {
        let q: u64;
        let r: u64;
        // SAFETY: `hi < d` guarantees quotient fits in `u64` and `d > 0`.
        std::arch::asm!(
            "div {d}",
            d = in(reg) d,
            inout("rax") lo => q,
            inout("rdx") hi => r,
            options(pure, nomem, nostack),
        );
        (q, r)
    }
    #[cfg(not(target_arch = "x86_64"))]
    {
        let num = ((hi as u128) << 64) | (lo as u128);
        let d128 = d as u128;
        ((num / d128) as u64, (num % d128) as u64)
    }
}

/// Knuth Algorithm D core operating on caller-provided (possibly uninitialized) scratch buffers:
/// `un` needs `>= a.len() + 1` elements, `vn` needs `>= b.len()`, `q` needs `>= a.len() - b.len() + 1`.
/// Initializes `q[..q_len]` (quotient) and `un[..r_len]` (remainder) with leading zeros stripped,
/// returning `(q_len, r_len)`.
fn divrem_knuth_core(
    a: &[u64],
    b: &[u64],
    un: &mut [std::mem::MaybeUninit<u64>],
    vn: &mut [std::mem::MaybeUninit<u64>],
    q: &mut [std::mem::MaybeUninit<u64>],
) -> (usize, usize) {
    let n = b.len();
    let m = a.len() - n;
    debug_assert!(n >= 2 && un.len() >= a.len() + 1 && vn.len() >= n && q.len() >= m + 1);
    let up = un.as_mut_ptr().cast::<u64>();
    let vp = vn.as_mut_ptr().cast::<u64>();
    let qp = q.as_mut_ptr().cast::<u64>();
    let s = b[n - 1].leading_zeros();
    // SAFETY: caller guarantees `un`, `vn`, `q` have the required lengths; every element read
    // below is initialized first.
    unsafe {
        if s == 0 {
            std::ptr::copy_nonoverlapping(b.as_ptr(), vp, n);
            std::ptr::copy_nonoverlapping(a.as_ptr(), up, a.len());
            *up.add(a.len()) = 0;
        } else {
            let rs = 64 - s;
            let mut carry = 0u64;
            for i in 0..n {
                let w = *b.get_unchecked(i);
                *vp.add(i) = (w << s) | carry;
                carry = w >> rs;
            }
            carry = 0;
            for i in 0..a.len() {
                let w = *a.get_unchecked(i);
                *up.add(i) = (w << s) | carry;
                carry = w >> rs;
            }
            *up.add(a.len()) = carry;
        }
        let top_u64 = *vp.add(n - 1);
        let top = top_u64 as u128;
        let next = *vp.add(n - 2) as u128;
        for j in (0..=m).rev() {
            let u_hi = *up.add(j + n);
            let u_lo = *up.add(j + n - 1);
            let (mut qhat, mut rhat) = if u_hi == top_u64 {
                (u64::MAX as u128, (u_lo as u128) + top)
            } else {
                let (qh, rh) = div_rem_u128_by_u64(u_hi, u_lo, top_u64);
                (qh as u128, rh as u128)
            };
            let u_next = *up.add(j + n - 2) as u128;
            while rhat < (1u128 << 64) && qhat * next > ((rhat << 64) | u_next) {
                qhat -= 1;
                rhat += top;
            }
            // Multiply and subtract `qhat * vn` from `un[j..=j+n]`.
            let uj = up.add(j);
            let mut borrow = 0u64;
            let mut i = 0usize;
            while i + 4 <= n {
                let p0 = qhat * (*vp.add(i) as u128) + (borrow as u128);
                let (d0, b0) = (*uj.add(i)).overflowing_sub(p0 as u64);
                *uj.add(i) = d0;
                let bw0 = (p0 >> 64) as u64 + (b0 as u64);

                let p1 = qhat * (*vp.add(i + 1) as u128) + (bw0 as u128);
                let (d1, b1) = (*uj.add(i + 1)).overflowing_sub(p1 as u64);
                *uj.add(i + 1) = d1;
                let bw1 = (p1 >> 64) as u64 + (b1 as u64);

                let p2 = qhat * (*vp.add(i + 2) as u128) + (bw1 as u128);
                let (d2, b2) = (*uj.add(i + 2)).overflowing_sub(p2 as u64);
                *uj.add(i + 2) = d2;
                let bw2 = (p2 >> 64) as u64 + (b2 as u64);

                let p3 = qhat * (*vp.add(i + 3) as u128) + (bw2 as u128);
                let (d3, b3) = (*uj.add(i + 3)).overflowing_sub(p3 as u64);
                *uj.add(i + 3) = d3;
                borrow = (p3 >> 64) as u64 + (b3 as u64);
                i += 4;
            }
            while i < n {
                let p = qhat * (*vp.add(i) as u128) + (borrow as u128);
                let (d, b1) = (*uj.add(i)).overflowing_sub(p as u64);
                *uj.add(i) = d;
                borrow = (p >> 64) as u64 + (b1 as u64);
                i += 1;
            }
            let (d, underflow) = (*uj.add(n)).overflowing_sub(borrow);
            *uj.add(n) = d;
            if underflow {
                qhat -= 1;
                let mut carry = 0u64;
                for i in 0..n {
                    let (s1, c1) = (*uj.add(i)).overflowing_add(*vp.add(i));
                    let (s2, c2) = s1.overflowing_add(carry);
                    *uj.add(i) = s2;
                    carry = (c1 as u64) + (c2 as u64);
                }
                *uj.add(n) = (*uj.add(n)).wrapping_add(carry);
            }
            *qp.add(j) = qhat as u64;
        }
        if s != 0 {
            let rs = 64 - s;
            for i in 0..n {
                *up.add(i) = (*up.add(i) >> s) | (*up.add(i + 1) << rs);
            }
        }
        let mut q_len = m + 1;
        while q_len > 0 && *qp.add(q_len - 1) == 0 {
            q_len -= 1;
        }
        let mut r_len = n;
        while r_len > 0 && *up.add(r_len - 1) == 0 {
            r_len -= 1;
        }
        (q_len, r_len)
    }
}

/// Truncated division of non-empty base-2^64 magnitudes: Knuth's Algorithm D.
fn divrem_mag64(a: &[u64], b: &[u64]) -> (Vec<u64>, Vec<u64>) {
    debug_assert!(!b.is_empty() && *b.last().unwrap() != 0);
    if cmp_mag64(a, b) == Ordering::Less {
        return (Vec::new(), a.to_vec());
    }
    if b.len() == 1 {
        let d = b[0];
        let mut q = vec![0u64; a.len()];
        let mut rem = 0u64;
        for i in (0..a.len()).rev() {
            let (qi, ri) = div_rem_u128_by_u64(rem, a[i], d);
            q[i] = qi;
            rem = ri;
        }
        while q.last() == Some(&0) {
            q.pop();
        }
        let r = if rem == 0 { Vec::new() } else { vec![rem] };
        return (q, r);
    }
    let n = b.len();
    let m = a.len() - n;
    if a.len() + 1 <= 512 {
        let mut un = [std::mem::MaybeUninit::<u64>::uninit(); 512];
        let mut vn = [std::mem::MaybeUninit::<u64>::uninit(); 512];
        let mut q = [std::mem::MaybeUninit::<u64>::uninit(); 512];
        let (q_len, r_len) = divrem_knuth_core(a, b, &mut un, &mut vn, &mut q);
        // SAFETY: `divrem_knuth_core` initialized `q[..q_len]` and `un[..r_len]`.
        let (qv, rv) = unsafe {
            (
                std::slice::from_raw_parts(q.as_ptr().cast::<u64>(), q_len).to_vec(),
                std::slice::from_raw_parts(un.as_ptr().cast::<u64>(), r_len).to_vec(),
            )
        };
        (qv, rv)
    } else {
        let mut un = vec![std::mem::MaybeUninit::<u64>::uninit(); a.len() + 1];
        let mut vn = vec![std::mem::MaybeUninit::<u64>::uninit(); n];
        let mut q = vec![std::mem::MaybeUninit::<u64>::uninit(); m + 1];
        let (q_len, r_len) = divrem_knuth_core(a, b, &mut un, &mut vn, &mut q);
        // SAFETY: `divrem_knuth_core` initialized `q[..q_len]` and `un[..r_len]`.
        let (qv, rv) = unsafe {
            (
                std::slice::from_raw_parts(q.as_ptr().cast::<u64>(), q_len).to_vec(),
                std::slice::from_raw_parts(un.as_ptr().cast::<u64>(), r_len).to_vec(),
            )
        };
        (qv, rv)
    }
}

// ----- Direct heap-writing fast paths (zero Rust Vec allocation) --------------------------------

/// Multiplies a forced `Big` integer in `m.args[big_arg]` by a nonzero `u64` scalar, writing the
/// result directly onto the Haskell heap.
fn mul_big_by_u64(m: &mut Machine, big_arg: usize, out_neg: bool, big_len: usize, k: u64) -> Word {
    if k == 0 {
        return is_value(m, 0);
    }
    let max_words = big_len + 1;
    m.reserve(max_words + 6);
    // Re-read after possible GC in `reserve`.
    let v = m.args[big_arg];
    let src_bp = follow_ind(m, m.heap_get(v, 1));
    let saved_hp = m.hp;
    let dst_bp = m.alloc(1 + max_words);
    let k128 = k as u128;
    let mut carry = 0u64;
    // SAFETY: `src_bp` has `big_len` limbs; `dst_bp` was just allocated with `1 + max_words` words.
    unsafe {
        let src = (heap::untag(src_bp) as *const u64).add(1);
        let dst = (dst_bp as *mut u64).add(1);
        let mut i = 0usize;
        while i + 4 <= big_len {
            let p0 = (*src.add(i) as u128) * k128;
            let p1 = (*src.add(i + 1) as u128) * k128;
            let p2 = (*src.add(i + 2) as u128) * k128;
            let p3 = (*src.add(i + 3) as u128) * k128;
            let (s0, c0) = (p0 as u64).overflowing_add(carry);
            *dst.add(i) = s0;
            let (s1, c1a) = (p1 as u64).overflowing_add((p0 >> 64) as u64);
            let (s1, c1b) = s1.overflowing_add(c0 as u64);
            *dst.add(i + 1) = s1;
            let (s2, c2a) = (p2 as u64).overflowing_add((p1 >> 64) as u64);
            let (s2, c2b) = s2.overflowing_add((c1a | c1b) as u64);
            *dst.add(i + 2) = s2;
            let (s3, c3a) = (p3 as u64).overflowing_add((p2 >> 64) as u64);
            let (s3, c3b) = s3.overflowing_add((c2a | c2b) as u64);
            *dst.add(i + 3) = s3;
            carry = ((p3 >> 64) as u64).wrapping_add((c3a | c3b) as u64);
            i += 4;
        }
        while i < big_len {
            let t = (*src.add(i) as u128) * k128 + (carry as u128);
            *dst.add(i) = t as u64;
            carry = (t >> 64) as u64;
            i += 1;
        }
        let words = if carry != 0 {
            *dst.add(big_len) = carry;
            big_len + 1
        } else {
            // Reclaim the unused top limb word immediately (no other allocation intervened).
            m.hp -= 8;
            big_len
        };
        if words == 1 {
            let w = *dst;
            if !out_neg && w <= i64::MAX as u64 {
                m.hp = saved_hp;
                return is_value(m, w as i64);
            }
            if out_neg && w <= (i64::MAX as u64) + 1 {
                m.hp = saved_hp;
                return is_value(m, 0i64.wrapping_sub(w as i64));
            }
        }
        m.heap_set(dst_bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
    }
    con1_id(m, if out_neg { CON_IN } else { CON_IP }, heap::tag_ptr(dst_bp, 1))
}

/// Adds or subtracts a nonzero `u64` magnitude to/from a forced `Big` integer in `m.args[big_arg]`.
fn add_sub_big_u64(
    m: &mut Machine,
    big_arg: usize,
    big_neg: bool,
    big_len: usize,
    add_mag: bool,
    k: u64,
) -> Word {
    if k == 0 {
        // Result has same magnitude as `big_arg`, possibly negated.
        let v = m.args[big_arg];
        let bp = follow_ind(m, m.heap_get(v, 1));
        if big_neg == (heap::aux_of(m.heap_get(v, 0)) == CON_IN) {
            return v;
        }
        if big_len == 1 {
            let w = m.heap_get(bp, 1);
            if !big_neg && w <= i64::MAX as u64 {
                return is_value(m, w as i64);
            }
            if big_neg && w <= (i64::MAX as u64) + 1 {
                return is_value(m, 0i64.wrapping_sub(w as i64));
            }
        }
        m.reserve(4);
        let bp = follow_ind(m, m.heap_get(m.args[big_arg], 1));
        return con1_id(m, if big_neg { CON_IN } else { CON_IP }, bp);
    }
    let max_words = big_len + usize::from(add_mag);
    m.reserve(max_words + 6);
    let src_bp = follow_ind(m, m.heap_get(m.args[big_arg], 1));
    let saved_hp = m.hp;
    let dst_bp = m.alloc(1 + max_words);
    // SAFETY: `src_bp` has `big_len >= 1` limbs (`|big| > i64::MAX` or `|big| > 2^63`); `dst_bp` has `max_words`.
    let words = unsafe {
        let src = (heap::untag(src_bp) as *const u64).add(1);
        let dst = (dst_bp as *mut u64).add(1);
        if add_mag {
            let (s0, c0) = (*src).overflowing_add(k);
            *dst = s0;
            let mut carry = c0 as u64;
            for i in 1..big_len {
                let (s, c) = (*src.add(i)).overflowing_add(carry);
                *dst.add(i) = s;
                carry = c as u64;
            }
            if carry != 0 {
                *dst.add(big_len) = carry;
                big_len + 1
            } else {
                m.hp -= 8;
                big_len
            }
        } else {
            // Since `big` is normalized `Big`, `|big| > k` strictly when `k <= 2^63` unless
            // `big_len == 1 && src[0] == 2^63 && k == 2^63` (which produces 0!).
            let (d0, b0) = (*src).overflowing_sub(k);
            *dst = d0;
            let mut borrow = b0 as u64;
            for i in 1..big_len {
                let (d, b) = (*src.add(i)).overflowing_sub(borrow);
                *dst.add(i) = d;
                borrow = b as u64;
            }
            let mut w = big_len;
            while w > 0 && *dst.add(w - 1) == 0 {
                w -= 1;
            }
            if w < big_len {
                m.hp -= 8 * (big_len - w) as Word;
            }
            w
        }
    };
    if words == 0 {
        m.hp = saved_hp;
        return is_value(m, 0);
    }
    if words == 1 {
        let w = m.heap_get(dst_bp, 1);
        if !big_neg && w <= i64::MAX as u64 {
            m.hp = saved_hp;
            return is_value(m, w as i64);
        }
        if big_neg && w <= (i64::MAX as u64) + 1 {
            m.hp = saved_hp;
            return is_value(m, 0i64.wrapping_sub(w as i64));
        }
    }
    m.heap_set(dst_bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
    con1_id(m, if big_neg { CON_IN } else { CON_IP }, heap::tag_ptr(dst_bp, 1))
}

/// Fast single-limb `Big / Small` and `Big % Small` without allocating a Rust `Vec`.
fn divop_big_by_small(
    m: &mut Machine,
    a_neg: bool,
    a_len: usize,
    b: i64,
    kind: DivKind,
) -> Word {
    if b == 0 {
        m.exc = m.error_value("divide by zero");
        return 0;
    }
    let (b_neg, d) = small_sign_mag(b);
    let q_neg = a_neg != b_neg;
    match kind {
        DivKind::Rem | DivKind::Mod => {
            let src_bp = follow_ind(m, m.heap_get(m.args[0], 1));
            let mut rem = 0u64;
            // SAFETY: `src_bp` has `a_len` limbs; no GC occurs in this loop.
            unsafe {
                let src = (heap::untag(src_bp) as *const u64).add(1);
                for i in (0..a_len).rev() {
                    let (_, ri) = div_rem_u128_by_u64(rem, *src.add(i), d);
                    rem = ri;
                }
            }
            if rem == 0 {
                return is_value(m, 0);
            }
            if matches!(kind, DivKind::Mod) && q_neg {
                // `mod` adjusts remainder to `|b| - |r|` with sign `b_neg`.
                encode_u128(m, b_neg, (d - rem) as u128)
            } else {
                encode_u128(m, a_neg, rem as u128)
            }
        }
        DivKind::Quot | DivKind::Div => {
            m.reserve(a_len + 6);
            let src_bp = follow_ind(m, m.heap_get(m.args[0], 1));
            let saved_hp = m.hp;
            let dst_bp = m.alloc(1 + a_len);
            let mut rem = 0u64;
            // SAFETY: `src_bp` has `a_len` limbs; `dst_bp` has `1 + a_len` words.
            let mut words = unsafe {
                let src = (heap::untag(src_bp) as *const u64).add(1);
                let dst = (dst_bp as *mut u64).add(1);
                for i in (0..a_len).rev() {
                    let (qi, ri) = div_rem_u128_by_u64(rem, *src.add(i), d);
                    *dst.add(i) = qi;
                    rem = ri;
                }
                let mut w = a_len;
                while w > 0 && *dst.add(w - 1) == 0 {
                    w -= 1;
                }
                w
            };
            // `div` rounds toward -inf: if `rem != 0 && q_neg`, add 1 to quotient magnitude.
            if matches!(kind, DivKind::Div) && rem != 0 && q_neg {
                // Note: since `|q| = floor(|a| / d) <= |a|`, adding 1 cannot exceed `a_len` limbs
                // unless `d == 1`, in which case `rem == 0`!
                unsafe {
                    let dst = (dst_bp as *mut u64).add(1);
                    let mut carry = 1u64;
                    for i in 0..words {
                        let (s, c) = (*dst.add(i)).overflowing_add(carry);
                        *dst.add(i) = s;
                        carry = c as u64;
                        if carry == 0 {
                            break;
                        }
                    }
                    if carry != 0 {
                        *dst.add(words) = carry;
                        words += 1;
                    }
                }
            }
            if words < a_len {
                m.hp -= 8 * (a_len - words) as Word;
            }
            if words == 0 {
                m.hp = saved_hp;
                return is_value(m, 0);
            }
            if words == 1 {
                let w = m.heap_get(dst_bp, 1);
                if !q_neg && w <= i64::MAX as u64 {
                    m.hp = saved_hp;
                    return is_value(m, w as i64);
                }
                if q_neg && w <= (i64::MAX as u64) + 1 {
                    m.hp = saved_hp;
                    return is_value(m, 0i64.wrapping_sub(w as i64));
                }
            }
            m.heap_set(dst_bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
            con1_id(m, if q_neg { CON_IN } else { CON_IP }, heap::tag_ptr(dst_bp, 1))
        }
    }
}

// ----- Pre-classified operations ----------------------------------------------------------------

fn add_signed_big(m: &mut Machine, a_neg: bool, a: &[u64], b_neg: bool, b: &[u64]) -> (bool, Vec<u64>) {
    let _ = m;
    if a_neg == b_neg {
        (a_neg, add_mag64(a, b))
    } else {
        match cmp_mag64(a, b) {
            Ordering::Equal => (false, Vec::new()),
            Ordering::Greater => (a_neg, sub_mag64(a, b)),
            Ordering::Less => (b_neg, sub_mag64(b, a)),
        }
    }
}

#[inline]
fn op_add(m: &mut Machine) -> Option<Word> {
    let (a, b) = force_two(m)?;
    Some(match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => match x.checked_add(y) {
            Some(r) => is_value(m, r),
            None => {
                let r = (x as i128) + (y as i128);
                encode_u128(m, r < 0, r.unsigned_abs())
            }
        },
        (IntView::Big { neg, len, .. }, IntView::Small(y)) => {
            let (yn, ym) = small_sign_mag(y);
            add_sub_big_u64(m, 0, neg, len, neg == yn, ym)
        }
        (IntView::Small(x), IntView::Big { neg, len, .. }) => {
            let (xn, xm) = small_sign_mag(x);
            add_sub_big_u64(m, 1, neg, len, neg == xn, xm)
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            let (rn, res) = unsafe { add_signed_big(m, an, limbs_of(abp, alen), bn, limbs_of(bbp, blen)) };
            encode_u64_limbs(m, rn, &res)
        }
    })
}

#[inline]
fn op_sub(m: &mut Machine) -> Option<Word> {
    let (a, b) = force_two(m)?;
    Some(match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => match x.checked_sub(y) {
            Some(r) => is_value(m, r),
            None => {
                let r = (x as i128) - (y as i128);
                encode_u128(m, r < 0, r.unsigned_abs())
            }
        },
        (IntView::Big { neg, len, .. }, IntView::Small(y)) => {
            let (yn, ym) = small_sign_mag(y);
            // a - y = a + (-y)
            add_sub_big_u64(m, 0, neg, len, neg != yn, ym)
        }
        (IntView::Small(x), IntView::Big { neg, len, .. }) => {
            let (xn, xm) = small_sign_mag(x);
            // x - b = (-b) + x
            let b_neg_flipped = !neg;
            add_sub_big_u64(m, 1, b_neg_flipped, len, b_neg_flipped == xn, xm)
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            let (rn, res) = unsafe { add_signed_big(m, an, limbs_of(abp, alen), !bn, limbs_of(bbp, blen)) };
            encode_u64_limbs(m, rn, &res)
        }
    })
}

#[inline]
fn op_mul(m: &mut Machine) -> Option<Word> {
    let (a, b) = force_two(m)?;
    Some(match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => {
            let r = (x as i128) * (y as i128);
            if r >= i64::MIN as i128 && r <= i64::MAX as i128 {
                is_value(m, r as i64)
            } else {
                encode_u128(m, r < 0, r.unsigned_abs())
            }
        }
        (IntView::Big { neg, len, .. }, IntView::Small(y)) => {
            let (yn, ym) = small_sign_mag(y);
            mul_big_by_u64(m, 0, neg != yn, len, ym)
        }
        (IntView::Small(x), IntView::Big { neg, len, .. }) => {
            let (xn, xm) = small_sign_mag(x);
            mul_big_by_u64(m, 1, xn != neg, len, xm)
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            let total = alen + blen;
            if total <= 512 {
                let mut buf = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                // SAFETY: `total <= 512`; we zero `buf[..total]` before slicing it as `&mut [u64]`,
                // and no GC occurs while `limbs_of` slices are live.
                let out = unsafe {
                    let p = buf.as_mut_ptr().cast::<u64>();
                    std::ptr::write_bytes(p, 0, total);
                    let out = std::slice::from_raw_parts_mut(p, total);
                    mul_mag64_slice(limbs_of(abp, alen), limbs_of(bbp, blen), out);
                    &*out
                };
                encode_u64_limbs(m, an != bn, out)
            } else {
                let prod = unsafe { mul_mag64(limbs_of(abp, alen), limbs_of(bbp, blen)) };
                encode_u64_limbs(m, an != bn, &prod)
            }
        }
    })
}

fn op_divop(m: &mut Machine, kind: DivKind) -> Option<Word> {
    let (a, b) = force_two(m)?;
    Some(match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => {
            if y == 0 {
                m.exc = m.error_value("divide by zero");
                return Some(0);
            }
            if x == i64::MIN && y == -1 {
                return Some(match kind {
                    DivKind::Quot | DivKind::Div => encode_u128(m, false, 1u128 << 63),
                    DivKind::Rem | DivKind::Mod => is_value(m, 0),
                });
            }
            let r = match kind {
                DivKind::Quot => x / y,
                DivKind::Rem => x % y,
                DivKind::Div => {
                    let q = x / y;
                    let rem = x % y;
                    if rem != 0 && (x < 0) != (y < 0) { q - 1 } else { q }
                }
                DivKind::Mod => {
                    let rem = x % y;
                    if rem != 0 && (x < 0) != (y < 0) { rem + y } else { rem }
                }
            };
            is_value(m, r)
        }
        (IntView::Big { neg: an, len: alen, .. }, IntView::Small(y)) => {
            divop_big_by_small(m, an, alen, y, kind)
        }
        (IntView::Small(x), IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            // `|x| <= 2^63 <= |b|`: if `x == i64::MIN && b == +2^63`, `|x| == |b|`; otherwise `|x| < |b|`.
            if x == 0 {
                return Some(is_value(m, 0));
            }
            let (xn, xm) = small_sign_mag(x);
            let b_limbs = unsafe { limbs_of(bbp, blen) };
            let (q, r) = divrem_mag64(&[xm], b_limbs);
            finish_divop(m, xn, bn, b_limbs, &q, &r, kind)
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            let (a_limbs, b_limbs) = unsafe { (limbs_of(abp, alen), limbs_of(bbp, blen)) };
            if blen >= 2 && alen + 1 <= 512 && cmp_mag64(a_limbs, b_limbs) != Ordering::Less {
                let mut un = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let mut vn = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let mut q = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let (q_len, r_len) = divrem_knuth_core(a_limbs, b_limbs, &mut un, &mut vn, &mut q);
                // SAFETY: `q[..q_len]` and `un[..r_len]` are initialized on the Rust stack (GC-safe).
                let (qs, rs) = unsafe {
                    (
                        std::slice::from_raw_parts(q.as_ptr().cast::<u64>(), q_len),
                        std::slice::from_raw_parts(un.as_ptr().cast::<u64>(), r_len),
                    )
                };
                finish_divop(m, an, bn, b_limbs, qs, rs, kind)
            } else {
                let (q, r) = divrem_mag64(a_limbs, b_limbs);
                finish_divop(m, an, bn, b_limbs, &q, &r, kind)
            }
        }
    })
}

fn finish_divop(
    m: &mut Machine,
    a_neg: bool,
    b_neg: bool,
    b_limbs: &[u64],
    q: &[u64],
    r: &[u64],
    kind: DivKind,
) -> Word {
    let q_neg = a_neg != b_neg;
    match kind {
        DivKind::Quot => encode_u64_limbs(m, q_neg, q),
        DivKind::Rem => encode_u64_limbs(m, a_neg, r),
        DivKind::Div => {
            if !r.is_empty() && q_neg {
                let q1 = add_mag64(q, &[1]);
                encode_u64_limbs(m, true, &q1)
            } else {
                encode_u64_limbs(m, q_neg, q)
            }
        }
        DivKind::Mod => {
            if !r.is_empty() && q_neg {
                let r1 = sub_mag64(b_limbs, r);
                encode_u64_limbs(m, b_neg, &r1)
            } else {
                encode_u64_limbs(m, a_neg, r)
            }
        }
    }
}

/// Single-pass `integerQuotRem` / `integerDivMod` returning a `Builtin.(,)` pair `(q, r)`.
fn op_quotrem(m: &mut Machine, is_divmod: bool) -> Option<Word> {
    let (a, b) = force_two(m)?;
    Some(match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => {
            if y == 0 {
                m.exc = m.error_value("divide by zero");
                return Some(0);
            }
            if x == i64::MIN && y == -1 {
                m.reserve(14);
                let qv = encode_u128(m, false, 1u128 << 63);
                m.args[0] = qv;
                let rv = is_value(m, 0);
                m.args[1] = rv;
                m.reserve(3);
                return Some(super::prims_num::con_pair(m, m.args[0], m.args[1]));
            }
            let mut q = x / y;
            let mut r = x % y;
            if is_divmod && r != 0 && (x < 0) != (y < 0) {
                q -= 1;
                r += y;
            }
            m.reserve(14);
            let qv = is_value(m, q);
            let rv = is_value(m, r);
            super::prims_num::con_pair(m, qv, rv)
        }
        (IntView::Big { neg: an, len: alen, .. }, IntView::Small(y)) => {
            quotrem_big_by_small(m, an, alen, y, is_divmod)
        }
        (IntView::Small(x), IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            if x == 0 {
                m.reserve(12);
                let z = is_value(m, 0);
                return Some(super::prims_num::con_pair(m, z, z));
            }
            let (xn, xm) = small_sign_mag(x);
            let b_limbs = unsafe { limbs_of(bbp, blen) };
            let (q, r) = divrem_mag64(&[xm], b_limbs);
            finish_quotrem(m, xn, bn, b_limbs, &q, &r, is_divmod)
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            let (a_limbs, b_limbs) = unsafe { (limbs_of(abp, alen), limbs_of(bbp, blen)) };
            if alen <= 2 && blen <= 2 {
                return Some(quotrem_u128(m, an, mag_u128(a_limbs), bn, mag_u128(b_limbs), is_divmod));
            }
            if blen >= 2 && alen + 1 <= 512 && cmp_mag64(a_limbs, b_limbs) != Ordering::Less {
                let mut un = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let mut vn = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let mut q = [std::mem::MaybeUninit::<u64>::uninit(); 512];
                let (q_len, r_len) = divrem_knuth_core(a_limbs, b_limbs, &mut un, &mut vn, &mut q);
                // SAFETY: `q[..q_len]` and `un[..r_len]` are initialized on the Rust stack (GC-safe).
                let (qs, rs) = unsafe {
                    (
                        std::slice::from_raw_parts(q.as_ptr().cast::<u64>(), q_len),
                        std::slice::from_raw_parts(un.as_ptr().cast::<u64>(), r_len),
                    )
                };
                finish_quotrem(m, an, bn, b_limbs, qs, rs, is_divmod)
            } else {
                let (q, r) = divrem_mag64(a_limbs, b_limbs);
                finish_quotrem(m, an, bn, b_limbs, &q, &r, is_divmod)
            }
        }
    })
}

/// Fast single-pass `Big quotRem Small` / `Big divMod Small` without allocating a Rust `Vec`.
fn quotrem_big_by_small(
    m: &mut Machine,
    a_neg: bool,
    a_len: usize,
    b: i64,
    is_divmod: bool,
) -> Word {
    if b == 0 {
        m.exc = m.error_value("divide by zero");
        return 0;
    }
    let (b_neg, d) = small_sign_mag(b);
    let q_neg = a_neg != b_neg;
    m.reserve(a_len + 16);
    let src_bp = follow_ind(m, m.heap_get(m.args[0], 1));
    let saved_hp = m.hp;
    let dst_bp = m.alloc(1 + a_len);
    let mut rem = 0u64;
    // SAFETY: `src_bp` has `a_len` limbs; `dst_bp` has `1 + a_len` words.
    let mut words = unsafe {
        let src = (heap::untag(src_bp) as *const u64).add(1);
        let dst = (dst_bp as *mut u64).add(1);
        for i in (0..a_len).rev() {
            let (qi, ri) = div_rem_u128_by_u64(rem, *src.add(i), d);
            *dst.add(i) = qi;
            rem = ri;
        }
        let mut w = a_len;
        while w > 0 && *dst.add(w - 1) == 0 {
            w -= 1;
        }
        w
    };
    let (r_neg, r_u64) = if is_divmod && rem != 0 && q_neg {
        unsafe {
            let dst = (dst_bp as *mut u64).add(1);
            let mut carry = 1u64;
            for i in 0..words {
                let (s, c) = (*dst.add(i)).overflowing_add(carry);
                *dst.add(i) = s;
                carry = c as u64;
                if carry == 0 {
                    break;
                }
            }
            if carry != 0 {
                *dst.add(words) = carry;
                words += 1;
            }
        }
        (b_neg, d - rem)
    } else {
        (a_neg, rem)
    };
    if words < a_len {
        m.hp -= 8 * (a_len - words) as Word;
    }
    let qv = if words == 0 {
        m.hp = saved_hp;
        is_value(m, 0)
    } else if words == 1 {
        let w = m.heap_get(dst_bp, 1);
        if !q_neg && w <= i64::MAX as u64 {
            m.hp = saved_hp;
            is_value(m, w as i64)
        } else if q_neg && w <= (i64::MAX as u64) + 1 {
            m.hp = saved_hp;
            is_value(m, 0i64.wrapping_sub(w as i64))
        } else {
            m.heap_set(dst_bp, heap::header(kind::BYTES, 1, 8));
            con1_id(m, if q_neg { CON_IN } else { CON_IP }, heap::tag_ptr(dst_bp, 1))
        }
    } else {
        m.heap_set(dst_bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
        con1_id(m, if q_neg { CON_IN } else { CON_IP }, heap::tag_ptr(dst_bp, 1))
    };
    m.args[0] = qv;
    let rv = if r_u64 == 0 {
        is_value(m, 0)
    } else {
        encode_u128(m, r_neg, r_u64 as u128)
    };
    m.args[1] = rv;
    m.reserve(3);
    super::prims_num::con_pair(m, m.args[0], m.args[1])
}

fn finish_quotrem(
    m: &mut Machine,
    a_neg: bool,
    b_neg: bool,
    b_limbs: &[u64],
    q: &[u64],
    r: &[u64],
    is_divmod: bool,
) -> Word {
    let q_neg = a_neg != b_neg;
    let (qv, rv) = if is_divmod && !r.is_empty() && q_neg {
        let q1 = add_mag64(q, &[1]);
        let r1 = sub_mag64(b_limbs, r);
        let qv = encode_u64_limbs(m, true, &q1);
        m.args[0] = qv;
        let rv = encode_u64_limbs(m, b_neg, &r1);
        (m.args[0], rv)
    } else {
        let qv = encode_u64_limbs(m, q_neg, q);
        m.args[0] = qv;
        let rv = encode_u64_limbs(m, a_neg, r);
        (m.args[0], rv)
    };
    m.args[0] = qv;
    m.args[1] = rv;
    m.reserve(3);
    super::prims_num::con_pair(m, m.args[0], m.args[1])
}

/// `quotRem` / `divMod` of sign-magnitude values with non-zero 128-bit divisor: returns
/// `((q_neg, q_mag), (r_neg, r_mag))` with the same sign rules as `finish_quotrem`.
#[inline]
fn quotrem_u128_parts(an: bool, am: u128, bn: bool, bm: u128, is_divmod: bool) -> ((bool, u128), (bool, u128)) {
    let q_neg = an != bn;
    let (q, r) = (am / bm, am % bm);
    if is_divmod && r != 0 && q_neg {
        // |q| < 2^128 / 2^63 here (|b| >= 2^63 for a big divisor), so `q + 1` cannot overflow.
        ((true, q + 1), (bn, bm - r))
    } else {
        ((q_neg, q), (an, r))
    }
}

/// `quotRem` / `divMod` of two `Integer`s of at most two limbs each, as a `Builtin.(,)` pair.
fn quotrem_u128(m: &mut Machine, an: bool, am: u128, bn: bool, bm: u128, is_divmod: bool) -> Word {
    let ((qn, qm), (rn, rm)) = quotrem_u128_parts(an, am, bn, bm, is_divmod);
    let qv = encode_u128(m, qn, qm);
    m.args[0] = qv;
    let rv = encode_u128(m, rn, rm);
    m.args[1] = rv;
    m.reserve(3);
    super::prims_num::con_pair(m, m.args[0], m.args[1])
}

#[inline]
fn op_negate(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    Some(match view_forced(m, v) {
        IntView::Small(x) => match x.checked_neg() {
            Some(r) => is_value(m, r),
            None => encode_u128(m, false, 1u128 << 63),
        },
        IntView::Big { neg, bp, len } => {
            if !neg && len == 1 && m.heap_get(bp, 1) == (1u64 << 63) {
                return Some(is_value(m, i64::MIN));
            }
            m.reserve(4);
            let bp = follow_ind(m, m.heap_get(m.args[0], 1));
            con1_id(m, if !neg { CON_IN } else { CON_IP }, bp)
        }
    })
}

#[inline]
fn op_abs(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    Some(match view_forced(m, v) {
        IntView::Small(x) => match x.checked_abs() {
            Some(r) => is_value(m, r),
            None => encode_u128(m, false, 1u128 << 63),
        },
        IntView::Big { neg, .. } => {
            if !neg {
                v
            } else {
                m.reserve(4);
                let bp = follow_ind(m, m.heap_get(m.args[0], 1));
                con1_id(m, CON_IP, bp)
            }
        }
    })
}

#[inline]
fn op_signum(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    let s = match view_forced(m, v) {
        IntView::Small(x) => x.signum(),
        IntView::Big { neg, .. } => if neg { -1 } else { 1 },
    };
    Some(is_value(m, s))
}

#[inline]
fn op_cmp(m: &mut Machine, kind: CmpKind) -> Option<Word> {
    let (a, b) = force_two(m)?;
    let ord = match (a, b) {
        (IntView::Small(x), IntView::Small(y)) => x.cmp(&y),
        (IntView::Big { neg: an, .. }, IntView::Small(_)) => {
            if an { Ordering::Less } else { Ordering::Greater }
        }
        (IntView::Small(_), IntView::Big { neg: bn, .. }) => {
            if bn { Ordering::Greater } else { Ordering::Less }
        }
        (IntView::Big { neg: an, bp: abp, len: alen }, IntView::Big { neg: bn, bp: bbp, len: blen }) => {
            if an != bn {
                if an { Ordering::Less } else { Ordering::Greater }
            } else {
                let c = unsafe { cmp_mag64(limbs_of(abp, alen), limbs_of(bbp, blen)) };
                if an { c.reverse() } else { c }
            }
        }
    };
    let t = match kind {
        CmpKind::Eq => ord == Ordering::Equal,
        CmpKind::Lt => ord == Ordering::Less,
        CmpKind::Le => ord != Ordering::Greater,
    };
    Some(bool_value(t))
}

#[inline]
fn op_to_int(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    let n = match view_forced(m, v) {
        IntView::Small(x) => x,
        IntView::Big { neg, bp, .. } => {
            let low = m.heap_get(bp, 1) as i64;
            if neg { low.wrapping_neg() } else { low }
        }
    };
    Some(int_value(m, n))
}

#[inline]
fn op_from_int(m: &mut Machine) -> Option<Word> {
    let i = int_of_arg(m, 0)?;
    Some(is_value(m, i))
}

#[inline(always)]
fn view_to_bigint(v: IntView) -> BigInt {
    match v {
        IntView::Small(x) => BigInt::from_i64(x),
        IntView::Big { neg, bp, len } => {
            // SAFETY: caller holds `bp` forced with no intervening GC.
            let limbs = unsafe { limbs_of(bp, len) };
            BigInt::from_u64_limbs(neg, limbs)
        }
    }
}

#[inline]
fn op_bitwise(m: &mut Machine, kind: u8) -> Option<Word> {
    let (a, b) = force_two(m)?;
    if let (IntView::Small(x), IntView::Small(y)) = (a, b) {
        let r = match kind {
            0 => x & y,
            1 => x | y,
            _ => x ^ y,
        };
        return Some(is_value(m, r));
    }
    let ba = view_to_bigint(a);
    let bb = view_to_bigint(b);
    let r = match kind {
        0 => bitwise(&ba, &bb, |x, y| x & y),
        1 => bitwise(&ba, &bb, |x, y| x | y),
        _ => bitwise(&ba, &bb, |x, y| x ^ y),
    };
    Some(integer_value(m, r))
}

#[inline]
fn op_shift_l(m: &mut Machine) -> Option<Word> {
    let _ = force_integer_arg(m, 0)?;
    let n = int_of_arg(m, 1)?.max(0) as usize;
    let a = view_forced(m, m.args[0]);
    if let IntView::Small(x) = a {
        if x == 0 || n == 0 {
            return Some(is_value(m, x));
        }
        if n < 64 {
            let r = x.wrapping_shl(n as u32);
            if (r >> (n as u32)) == x {
                return Some(is_value(m, r));
            }
        }
        // The result fits in 128 bits: no BigInt.
        let (neg, mag) = small_sign_mag(x);
        let mag = mag as u128;
        if n < mag.leading_zeros() as usize {
            return Some(encode_u128(m, neg, mag << n));
        }
    }
    if let IntView::Big { neg, bp, len } = a {
        if len <= 2 {
            // SAFETY: `bp` is forced with `len` limbs; read before any allocation.
            let mag = mag_u128(unsafe { limbs_of(bp, len) });
            if n < mag.leading_zeros() as usize {
                return Some(encode_u128(m, neg, mag << n));
            }
        }
    }
    let ba = view_to_bigint(a);
    Some(integer_value(m, shift_left(&ba, n)))
}

#[inline]
fn op_shift_r(m: &mut Machine) -> Option<Word> {
    let _ = force_integer_arg(m, 0)?;
    let n = int_of_arg(m, 1)?.max(0) as usize;
    let a = view_forced(m, m.args[0]);
    if let IntView::Small(x) = a {
        let r = if n >= 63 {
            if x < 0 { -1 } else { 0 }
        } else {
            x >> (n as u32)
        };
        return Some(is_value(m, r));
    }
    if let IntView::Big { neg, bp, len } = a {
        if len <= 2 {
            // SAFETY: `bp` is forced with `len` limbs; read before any allocation.
            let mag = mag_u128(unsafe { limbs_of(bp, len) });
            let (rn, rm) = shift_right_u128(neg, mag, n);
            return Some(encode_u128(m, rn, rm));
        }
    }
    let ba = view_to_bigint(a);
    Some(integer_value(m, shift_right(&ba, n)))
}

#[inline]
fn op_test_bit(m: &mut Machine) -> Option<Word> {
    let _ = force_integer_arg(m, 0)?;
    let n = int_of_arg(m, 1)?.max(0) as usize;
    let a = view_forced(m, m.args[0]);
    Some(bool_value(match a {
        IntView::Small(x) => {
            if n >= 63 { x < 0 } else { ((x >> (n as u32)) & 1) != 0 }
        }
        // SAFETY: `bp` is forced with `len` limbs and nothing allocates here.
        IntView::Big { neg, bp, len } => test_bit_mag64(neg, unsafe { limbs_of(bp, len) }, n),
    }))
}

/// The magnitude of at most two 64-bit limbs.
#[inline(always)]
fn mag_u128(limbs: &[u64]) -> u128 {
    debug_assert!(limbs.len() <= 2);
    let lo = limbs.first().copied().unwrap_or(0) as u128;
    let hi = limbs.get(1).copied().unwrap_or(0) as u128;
    lo | (hi << 64)
}

/// `value >> n` rounding toward negative infinity (as `bigint::shift_right`), for a sign and a
/// non-zero 128-bit magnitude: returns the result's sign and magnitude.
#[inline]
fn shift_right_u128(neg: bool, mag: u128, n: usize) -> (bool, u128) {
    let bits = 128 - mag.leading_zeros() as usize;
    if n >= bits {
        return if neg { (true, 1) } else { (false, 0) };
    }
    let q = mag >> n;
    let low = n > 0 && mag & ((1u128 << n) - 1) != 0;
    (neg, if neg && low { q + 1 } else { q })
}

/// Bit `n` of the two's-complement form of a sign-magnitude value (as `bigint::test_bit`).
#[inline]
fn test_bit_mag64(neg: bool, limbs: &[u64], n: usize) -> bool {
    let i = n / 64;
    if i >= limbs.len() {
        return neg;
    }
    let sh = n % 64;
    let b = (limbs[i] >> sh) & 1 != 0;
    if !neg {
        return b;
    }
    let low = limbs[..i].iter().any(|&l| l != 0) || (sh > 0 && limbs[i] & ((1u64 << sh) - 1) != 0);
    if low { !b } else { b }
}

/// The nearest `f64` (ties to even, as `BigInt::to_f64`) of an `Integer` of at most two limbs.
#[inline(always)]
fn small_big_to_f64(neg: bool, limbs: &[u64]) -> f64 {
    let f = mag_u128(limbs) as f64;
    if neg { -f } else { f }
}

#[inline]
fn op_popcount(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    let r = match view_forced(m, v) {
        IntView::Small(x) => {
            let n = x.unsigned_abs().count_ones() as i64;
            if x < 0 { -n } else { n }
        }
        IntView::Big { neg, bp, len } => {
            // SAFETY: `bp` is forced and no GC happens in this loop.
            let n: i64 = unsafe { limbs_of(bp, len) }.iter().map(|l| l.count_ones() as i64).sum();
            if neg { -n } else { n }
        }
    };
    Some(int_value(m, r))
}

#[inline]
fn op_log2(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    let r = match view_forced(m, v) {
        IntView::Small(x) => {
            let mag = x.unsigned_abs();
            if mag == 0 { -1 } else { (63 - mag.leading_zeros()) as i64 }
        }
        IntView::Big { bp, len, .. } => {
            // SAFETY: `bp` is forced and `len >= 1` with non-zero top limb.
            let top = unsafe { *limbs_of(bp, len).get_unchecked(len - 1) };
            ((len - 1) * 64 + (63 - top.leading_zeros() as usize)) as i64
        }
    };
    Some(int_value(m, r))
}

#[inline]
fn op_to_double(m: &mut Machine) -> Option<Word> {
    let v = force_integer_arg(m, 0)?;
    let x = match view_forced(m, v) {
        IntView::Small(n) => n as f64,
        // SAFETY: `bp` is forced with `len` limbs and nothing allocates here.
        IntView::Big { neg, bp, len } if len <= 2 => small_big_to_f64(neg, unsafe { limbs_of(bp, len) }),
        other => view_to_bigint(other).to_f64(),
    };
    Some(super::prims_num::double_value(m, x))
}

#[inline]
fn gcd_u64(mut a: u64, mut b: u64) -> u64 {
    if a == 0 {
        return b;
    }
    if b == 0 {
        return a;
    }
    let shift = (a | b).trailing_zeros();
    a >>= a.trailing_zeros();
    loop {
        b >>= b.trailing_zeros();
        if a > b {
            std::mem::swap(&mut a, &mut b);
        }
        b -= a;
        if b == 0 {
            break;
        }
    }
    a << shift
}

#[inline]
fn op_gcd(m: &mut Machine) -> Option<Word> {
    let (a, b) = force_two(m)?;
    if let (IntView::Small(x), IntView::Small(y)) = (a, b) {
        let g = gcd_u64(x.unsigned_abs(), y.unsigned_abs());
        return Some(encode_u128(m, false, g as u128));
    }
    let ba = view_to_bigint(a);
    let bb = view_to_bigint(b);
    Some(integer_value(m, ba.gcd(&bb)))
}

#[inline]
fn op_decode_double(m: &mut Machine) -> Option<Word> {
    let v = force_arg(m, 0)?;
    let x = f64::from_bits(m.heap_get(v, 1));
    let (mant, exp) = if x == 0.0 {
        (0i64, 0i64)
    } else {
        let bits = x.to_bits();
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
    if m.hp + 80 > m.hplim {
        m.reserve(10);
    }
    let mv = is_value(m, mant);
    let ev = int_value(m, exp);
    Some(super::prims_num::con_pair(m, mv, ev))
}

#[inline]
fn op_encode_double(m: &mut Machine) -> Option<Word> {
    let _ = force_integer_arg(m, 0)?;
    let e = int_of_arg(m, 1)?;
    let x = match view_forced(m, m.args[0]) {
        IntView::Small(n) => crate::interp::bigint::ldexp(n as f64, e),
        // SAFETY: `bp` is forced with `len` limbs and nothing allocates here.
        IntView::Big { neg, bp, len } if len <= 2 => {
            crate::interp::bigint::ldexp(small_big_to_f64(neg, unsafe { limbs_of(bp, len) }), e)
        }
        other => crate::interp::bigint::ldexp(view_to_bigint(other).to_f64(), e),
    };
    Some(super::prims_num::double_value(m, x))
}

#[inline]
fn op_bignat_size(m: &mut Machine) -> Option<Word> {
    let bp = force_arg(m, 0)?;
    let words = heap::size_of(m.heap_get(bp, 0)) as i64;
    Some(int_value(m, words))
}

#[inline]
fn op_bignat_index(m: &mut Machine) -> Option<Word> {
    let _ = force_arg(m, 0)?;
    let i = int_of_arg(m, 1)?;
    let bp = m.args[0];
    let words = heap::size_of(m.heap_get(bp, 0)) as i64;
    let limb = if i >= 0 && i < words { m.heap_get(bp, 1 + i as usize) as i64 } else { 0 };
    Some(int_value(m, limb))
}

// ----- General fallback (and less-hot conversion primitives) ------------------------------------

/// An `Integer` argument, forced and decoded.
fn big(m: &mut Machine, k: usize) -> Option<BigInt> {
    let v = force_arg(m, k)?;
    integer_of(m, v)
}

#[inline(always)]
fn int_of_arg(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_arg(m, k)?;
    Some(m.heap_get(v, 1) as i64)
}

/// Runs an `Integer` primitive, if `name` is one.
pub fn run(m: &mut Machine, name: &str) -> Option<Word> {
    if let Some(op) = IntegerOp::classify(name) {
        return Some(op.run(m));
    }
    let r = match name {
        // A BigNat# is the limbs object of an `IP`: an Integer's magnitude, least significant first.
        "integerBigNat" => {
            let a = big(m, 0)?.abs();
            let words = limb64_count(&a);
            m.reserve(words + 2);
            let bp = m.alloc(1 + words);
            m.heap_set(bp, heap::header(kind::BYTES, words as u32, 8 * words as u32));
            for i in 0..words {
                m.heap_set(bp + 8 + 8 * i as Word, limb64(&a, i));
            }
            heap::tag_ptr(bp, 1)
        }
        "integerFromBigNat" => {
            let bp = force_arg(m, 0)?;
            let words = heap::size_of(m.heap_get(bp, 0)) as usize;
            let limbs: Vec<u64> = (0..words).map(|i| m.heap_get(bp, 1 + i)).collect();
            encode_u64_limbs(m, false, &limbs)
        }
        _ => return None,
    };
    Some(r)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn to_bigint(limbs: &[u64]) -> BigInt {
        BigInt::from_u64_limbs(false, limbs)
    }

    fn from_bigint(b: &BigInt) -> Vec<u64> {
        (0..limb64_count(b)).map(|i| limb64(b, i)).collect()
    }

    /// Sign/magnitude pairs of up to two limbs, including rounding-boundary values for `f64`.
    fn two_limb_cases() -> Vec<(bool, Vec<u64>)> {
        let mags: &[&[u64]] = &[
            &[1u64 << 63],
            &[(1u64 << 63) + 1],
            &[u64::MAX],
            &[0, 1],
            &[1, 1],
            &[u64::MAX, u64::MAX],
            &[0, 1u64 << 63],
            &[0x8000_0000_0000_0400, 0], // 2^63 + 2^10: an exact tie at 53 bits
            &[0x8000_0000_0000_0401, 0],
            &[0x8000_0000_0000_0c00, 0], // tie, odd kept mantissa: rounds up
            &[0, 0x0020_0000_0000_0001], // 2^117 + 2^64: sticky bits only in the low limb
            &[1, 0x0020_0000_0000_0000],
            &[0x1234_5678_9abc_def0, 0x0fed_cba9_8765_4321],
        ];
        let mut v = Vec::new();
        for m in mags {
            let mut limbs = m.to_vec();
            while limbs.last() == Some(&0) {
                limbs.pop();
            }
            v.push((false, limbs.clone()));
            v.push((true, limbs));
        }
        v
    }

    #[test]
    fn two_limb_bit_ops_match_bigint() {
        for (neg, limbs) in two_limb_cases() {
            let b = BigInt::from_u64_limbs(neg, &limbs);
            let mag = mag_u128(&limbs);
            for n in [0usize, 1, 2, 5, 10, 31, 32, 62, 63, 64, 65, 100, 116, 117, 118, 127, 128, 129, 200] {
                assert_eq!(
                    test_bit_mag64(neg, &limbs, n),
                    crate::interp::bigint::test_bit(&b, n),
                    "testBit {neg} {limbs:x?} {n}"
                );
                let (rn, rm) = shift_right_u128(neg, mag, n);
                let expect = shift_right(&b, n);
                assert_eq!(
                    BigInt::from_u64_limbs(rn, &[rm as u64, (rm >> 64) as u64]).cmp_value(&expect),
                    Ordering::Equal,
                    "shiftR {neg} {limbs:x?} {n}"
                );
            }
            assert_eq!(small_big_to_f64(neg, &limbs).to_bits(), b.to_f64().to_bits(), "toDouble {neg} {limbs:x?}");
        }
    }

    #[test]
    fn two_limb_quotrem_matches_bigint() {
        let cases = two_limb_cases();
        for (an, al) in &cases {
            let a = BigInt::from_u64_limbs(*an, al);
            for (bn, bl) in &cases {
                let b = BigInt::from_u64_limbs(*bn, bl);
                for is_divmod in [false, true] {
                    let ((qn, qm), (rn, rm)) = quotrem_u128_parts(*an, mag_u128(al), *bn, mag_u128(bl), is_divmod);
                    let (eq, er) = if is_divmod { a.div_mod(&b) } else { a.quot_rem(&b) };
                    let q = BigInt::from_u64_limbs(qn, &[qm as u64, (qm >> 64) as u64]);
                    let r = BigInt::from_u64_limbs(rn, &[rm as u64, (rm >> 64) as u64]);
                    assert_eq!(q.cmp_value(&eq), Ordering::Equal, "q {an} {al:x?} / {bn} {bl:x?} divmod={is_divmod}");
                    assert_eq!(r.cmp_value(&er), Ordering::Equal, "r {an} {al:x?} / {bn} {bl:x?} divmod={is_divmod}");
                }
            }
        }
    }

    #[test]
    fn base64_arithmetic_matches_bigint() {
        let cases: &[&[u64]] = &[
            &[1],
            &[u64::MAX],
            &[0, 1],
            &[u64::MAX, u64::MAX],
            &[1, 0, u64::MAX],
            &[0xffff_ffff_ffff_fffe, 0xffff_ffff_ffff_ffff, 0x8000_0000_0000_0000],
            &[0x1234_5678_9abc_def0, 0xfedc_ba98_7654_3210, 0x0000_0000_0000_0001, 0x7fff_ffff_ffff_ffff],
            &[0, 0, 0, 0, 1],
            // Classic Knuth D add-back trigger: dividend top == divisor top with large next limb.
            &[0, 0, 0x8000_0000_0000_0000, 0x7fff_ffff_ffff_ffff],
            &[1, u64::MAX, 0x8000_0000_0000_0000],
        ];
        for &a in cases {
            let ba = to_bigint(a);
            for &b in cases {
                let bb = to_bigint(b);
                assert_eq!(add_mag64(a, b), from_bigint(&ba.add(&bb)));
                assert_eq!(mul_mag64(a, b), from_bigint(&ba.mul(&bb)));
                if cmp_mag64(a, b) != Ordering::Less {
                    assert_eq!(sub_mag64(a, b), from_bigint(&ba.sub(&bb)));
                }
                let (q64, r64) = divrem_mag64(a, b);
                let (qb, rb) = ba.quot_rem(&bb);
                assert_eq!(q64, from_bigint(&qb), "quot mismatch for {a:?} / {b:?}");
                assert_eq!(r64, from_bigint(&rb), "rem mismatch for {a:?} / {b:?}");
            }
        }
    }

    #[test]
    fn base64_knuth_d_handles_factorial_and_powers_of_ten() {
        let mut fact = vec![1u64];
        for k in 2..=300u64 {
            fact = mul_mag64(&fact, &[k]);
        }
        let bfact = to_bigint(&fact);
        let mut p10 = vec![1_000_000_000u64];
        for _ in 0..5 {
            p10 = mul_mag64(&p10, &p10);
            let bp10 = to_bigint(&p10);
            let (q64, r64) = divrem_mag64(&fact, &p10);
            let (qb, rb) = bfact.quot_rem(&bp10);
            assert_eq!(q64, from_bigint(&qb));
            assert_eq!(r64, from_bigint(&rb));
        }
    }

    #[test]
    fn div_rem_u128_by_u64_edge_cases() {
        let divisors = [1u64, 2, 3, 10, 1_000_000_000, (1u64 << 63), (1u64 << 63) + 1, u64::MAX - 1, u64::MAX];
        let los = [0u64, 1, 0x1234_5678_9abc_def0, (1u64 << 63) - 1, 1u64 << 63, u64::MAX - 1, u64::MAX];
        for d in divisors {
            let his = [0u64, 1, d / 2, d - 1];
            for hi in his {
                if hi >= d {
                    continue;
                }
                for lo in los {
                    let num = ((hi as u128) << 64) | (lo as u128);
                    let expected_q = (num / (d as u128)) as u64;
                    let expected_r = (num % (d as u128)) as u64;
                    assert_eq!(
                        div_rem_u128_by_u64(hi, lo, d),
                        (expected_q, expected_r),
                        "mismatch for ({hi:#x}, {lo:#x}) / {d:#x}"
                    );
                }
            }
        }
    }
}
