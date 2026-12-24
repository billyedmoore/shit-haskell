//! Deterministic SplitMix64 PRNG keyed by `(seed, case_id)`.

#[derive(Clone, Debug)]
pub struct Rng {
    state: u64,
}

impl Rng {
    pub fn new(seed: u64, case_id: u64) -> Self {
        let mut r = Self {
            state: seed ^ case_id.wrapping_add(1).wrapping_mul(0x9E37_79B9_7F4A_7C15),
        };
        let _ = r.next_u64();
        r
    }

    pub fn next_u64(&mut self) -> u64 {
        self.state = self.state.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.state;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    pub fn range_i64(&mut self, lo: i64, hi: i64) -> i64 {
        debug_assert!(lo <= hi);
        let span = (hi - lo) as u64 + 1;
        lo + (self.next_u64() % span) as i64
    }

    pub fn range_usize(&mut self, lo: usize, hi: usize) -> usize {
        debug_assert!(lo <= hi);
        let span = (hi - lo + 1) as u64;
        lo + (self.next_u64() % span) as usize
    }

    /// Returns true with probability `num / den`.
    pub fn chance(&mut self, num: u64, den: u64) -> bool {
        (self.next_u64() % den) < num
    }

    pub fn pct(&mut self, p: u64) -> bool {
        self.chance(p, 100)
    }

    pub fn choose<'a, T>(&mut self, slice: &'a [T]) -> &'a T {
        let idx = (self.next_u64() as usize) % slice.len();
        &slice[idx]
    }

    pub fn weighted<T: Copy>(&mut self, items: &[(T, u64)]) -> T {
        let total: u64 = items.iter().map(|(_, w)| *w).sum();
        let mut r = self.next_u64() % total;
        for &(val, w) in items {
            if r < w {
                return val;
            }
            r -= w;
        }
        items[items.len() - 1].0
    }

    pub fn sample_unique<T: Clone>(&mut self, items: &[T], k: usize) -> Vec<T> {
        let mut pool: Vec<T> = items.to_vec();
        let n = k.min(pool.len());
        let mut out = Vec::with_capacity(n);
        for _ in 0..n {
            let idx = (self.next_u64() as usize) % pool.len();
            out.push(pool.remove(idx));
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn splitmix_is_deterministic_per_case() {
        let mut a = Rng::new(42, 123);
        let mut b = Rng::new(42, 123);
        for _ in 0..16 {
            assert_eq!(a.next_u64(), b.next_u64());
        }
        let mut c = Rng::new(42, 124);
        assert_ne!(Rng::new(42, 123).next_u64(), c.next_u64());
    }
}
