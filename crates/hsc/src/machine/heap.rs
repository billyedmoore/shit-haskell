//! The object model of the native machine: heap objects are runs of 64-bit words. Word 0 is the
//! header, `kind:8 | size:24 | aux:32`, where size counts the words after the header. Every value a
//! program can hold is a pointer to such an object; raw numbers are objects with a raw payload.
//!
//! The collector (`gc`) is a generational copying collector over a heap of blocks (below). Objects
//! move (all but large and pinned ones), so generated code keeps its live values only on the
//! Haskell stack, where the collector finds them.

use std::sync::{atomic::{AtomicU8, Ordering::Relaxed}, Arc};

/// Object kinds (the low byte of the header).
pub mod kind {
    pub const CON: u8 = 1;
    pub const INT: u8 = 2;
    pub const DOUBLE: u8 = 3;
    pub const CHAR: u8 = 4;
    pub const INTEGER: u8 = 5;
    pub const FUN: u8 = 6;
    pub const PAP: u8 = 7;
    pub const THUNK: u8 = 8;
    pub const IND: u8 = 9;
    pub const BLACKHOLE: u8 = 10;
    pub const REF: u8 = 11;
    pub const ARRAY: u8 = 12;
    pub const BYTES: u8 = 13;
    pub const ADDR: u8 = 14;
    pub const MVAR: u8 = 15;
    pub const TVAR: u8 = 16;
    /// A forwarding pointer left behind by parallel GC for a selector thunk whose target is tagged.
    pub const FORWARD_SELECTOR: u8 = 253;
    /// A forwarding pointer left behind by parallel GC for an indirection whose target is tagged.
    pub const FORWARD_IND: u8 = 254;
    /// A forwarding pointer left behind by the collector: word 1 is the new address.
    pub const FORWARD: u8 = 255;
}

/// A heap word, or a (possibly low-3-bit tagged) pointer to an object.
pub type Word = u64;

/// Low 3-bit dynamic pointer tag mask (all heap and static objects are 8-byte aligned).
/// Tag `0` = untagged/unknown/THUNK/IND/null; tags `1..=7` = guaranteed WHNF.
pub const TAG_MASK: Word = 7;

#[inline(always)]
pub const fn tag_of(p: Word) -> Word {
    p & TAG_MASK
}

#[inline(always)]
pub const fn untag(p: Word) -> Word {
    p & !TAG_MASK
}

#[inline(always)]
pub const fn tag_ptr(p: Word, tag: u8) -> Word {
    p | (tag as Word)
}

#[inline(always)]
pub const fn is_tagged(p: Word) -> bool {
    (p & TAG_MASK) != 0
}

/// Packs a header.
pub const fn header(kind: u8, size: u32, aux: u32) -> Word {
    debug_assert!(size < (1 << 24), "object too large");
    kind as u64 | ((size as u64) << 8) | ((aux as u64) << 32)
}

/// Header bit set on provably single-entry non-updatable thunks (`THUNK_ONCE`). Lives in bit 30
/// (byte 3, `0x40`), right below [`SELECTOR_BIT`] (bit 31), leaving `aux` bits `32..63` untouched
/// and keeping non-selector `THUNK_ONCE` headers within `i32::MAX` for single-immediate x86 stores.
pub const THUNK_ONCE_BIT: Word = 1 << 30;

/// Header bit set on single-capture selector thunks so the collector only probes `SelectorTable`
/// for actual selector thunks rather than every single-capture thunk. Lives in bit 31 (top bit of
/// the `raw_captures` byte, leaving `aux` bits `32..63` untouched for blackhole thread IDs).
pub const SELECTOR_BIT: Word = 1 << 31;

/// Packs a `FUN` or `THUNK` header whose trailing `raw_captures` free-variable words hold raw
/// (non-pointer) values skipped by the collector. For closures, bits `8..23` hold `size` (words
/// after the header, up to 65,535), bits `24..29` hold `raw_captures` (up to 63), bit `30` is
/// [`THUNK_ONCE_BIT`], and bit `31` is [`SELECTOR_BIT`]. When `raw_captures == 0`, this is
/// bit-for-bit identical to [`header`].
pub const fn closure_header(kind: u8, size: u32, raw_captures: u32, aux: u32) -> Word {
    debug_assert!(kind == kind::FUN || kind == kind::THUNK);
    debug_assert!(size < (1 << 16), "closure too large");
    debug_assert!(raw_captures < (1 << 6), "too many raw captures");
    debug_assert!(raw_captures <= size.saturating_sub(1), "raw captures exceed free vars");
    kind as u64 | ((size as u64) << 8) | ((raw_captures as u64) << 24) | ((aux as u64) << 32)
}

#[inline(always)]
pub fn kind_of(h: Word) -> u8 {
    (h & 0xff) as u8
}

/// The number of words after the header.
#[inline(always)]
pub fn size_of(h: Word) -> u32 {
    let k = kind_of(h) as u32;
    // CON (1), FUN (6), THUNK (8), IND (9) store a 16-bit size in bits 8..23.
    let narrow = k <= 9 && ((0x342u32 >> k) & 1) != 0;
    let mask = if narrow { 0xffff } else { 0xff_ffff };
    ((h >> 8) as u32) & mask
}

/// The number of trailing raw (non-pointer) words in a `CON`, `FUN`, or `THUNK` object.
#[inline(always)]
pub fn raw_captures_of(h: Word) -> usize {
    match kind_of(h) {
        // CON (1) stores a 7-bit raw-field count in bits 24..30.
        kind::CON => ((h >> 24) & 0x7f) as usize,
        // FUN (6) and THUNK (8) store a 6-bit raw-capture count in bits 24..29
        // (bit 30 is THUNK_ONCE_BIT, bit 31 is SELECTOR_BIT).
        kind::FUN | kind::THUNK => ((h >> 24) & 0x3f) as usize,
        _ => 0,
    }
}

#[inline(always)]
pub fn aux_of(h: Word) -> u32 {
    (h >> 32) as u32
}

/// The total number of words of an object, header included. Every object has at least two words,
/// so that a forwarding pointer or an indirection fits in place.
#[inline(always)]
pub fn total_words(h: Word) -> usize {
    (size_of(h) as usize + 1).max(2)
}

/// Pointer-field layout of an object: the word range of its pointer fields, given its header.
/// Returns (first field word index, count of pointer words). Words outside are raw.
#[inline(always)]
pub fn pointer_fields(h: Word) -> (usize, usize) {
    match kind_of(h) {
        // Boxed pointer fields come first, followed by `raw_captures` trailing raw words.
        // CON (1) stores a 16-bit size in bits 8..23 and a 7-bit raw-capture count in bits 24..30.
        kind::CON => {
            let n = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x7f) as usize;
            (1, n.saturating_sub(raw))
        }
        // word 1 is the code entry (raw); boxed pointer captures come first, followed by
        // `raw_captures` trailing raw words (bits 24..29; bit 30 = THUNK_ONCE_BIT, bit 31 = SELECTOR_BIT).
        kind::FUN | kind::THUNK => {
            let n = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x3f) as usize;
            (2, n.saturating_sub(1 + raw))
        }
        // ARRAY (12), REF (11), PAP (7) use the full 24-bit size with no trailing raw captures.
        kind::ARRAY | kind::REF | kind::PAP => (1, ((h >> 8) & 0xff_ffff) as usize),
        // IND, MVAR, TVAR, ADDR hold a single pointer in word 1.
        kind::IND | kind::MVAR | kind::TVAR | kind::ADDR => (1, 1),
        _ => (0, 0),
    }
}

// The heap is made of blocks: aligned runs of `BLOCK_BYTES` in one large reservation of address
// space (the region). Each block has a descriptor, found from any address in it by a subtraction
// and a shift (so it does not depend on the low bits of the address, where pointer tags would go):
// a flag byte saying what the block holds (`space`), and a count (`Region::used`). The young
// generation (the nursery and its two survivor spaces) is one contiguous group of blocks; the old
// generation is a list of blocks the collector fills one after another, and large objects have a
// group of blocks each.

/// The size of a block, as a power of two.
pub const BLOCK_SHIFT: u32 = 15;
pub const BLOCK_BYTES: usize = 1 << BLOCK_SHIFT;
pub const BLOCK_WORDS: usize = BLOCK_BYTES / 8;
/// Objects of more words than this are large: each has a block group of its own, which a
/// collection keeps where it is (it is marked and its fields scanned, never copied).
pub const LARGE_WORDS: usize = 1024;
/// Blocks of a chunk (2 MB, a huge page): fresh memory is handed out a chunk at a time.
const CHUNK_BLOCKS: u32 = 64;
pub(super) const CHUNK_BYTES: usize = CHUNK_BLOCKS as usize * BLOCK_BYTES;
/// The address space reserved for the heap: inaccessible until a chunk of it is handed out, so
/// it costs no memory or commit charge. Where the system refuses that much (`ulimit -v`, no
/// overcommit), the reservation is halved until it succeeds, down to `MIN_RESERVE_BYTES`.
const RESERVE_BYTES: usize = 64 << 30;
const MIN_RESERVE_BYTES: usize = 64 << 20;

/// The process's address space limit (`ulimit -v`), or `usize::MAX`.
pub fn address_space_limit() -> usize {
    #[cfg(target_os = "linux")]
    {
        extern "C" {
            fn getrlimit(resource: i32, rlim: *mut [u64; 2]) -> i32;
        }
        const RLIMIT_AS: i32 = 9;
        let mut r = [0u64; 2];
        // SAFETY: `r` is a `struct rlimit` (two 64-bit words) the call fills.
        if unsafe { getrlimit(RLIMIT_AS, &mut r) } == 0 && r[0] != u64::MAX {
            return r[0] as usize;
        }
    }
    usize::MAX
}

/// Address space in use by the process now (`/proc/self/statm`), or 0 if unknown.
fn address_space_used() -> usize {
    std::fs::read_to_string("/proc/self/statm")
        .ok()
        .and_then(|s| s.split_whitespace().next()?.parse::<usize>().ok())
        .map_or(0, |pages| pages * 4096)
}

/// Ends the program when the heap cannot grow, as GHC does on a heap overflow.
#[cold]
pub fn exhausted(why: &str) -> ! {
    eprintln!("hsc runtime: heap exhausted ({why})");
    std::process::exit(251)
}

/// What a block holds: the flag byte of its descriptor.
pub mod space {
    /// Not in use.
    pub const FREE: u8 = 0;
    /// A block of the old generation.
    pub const OLD: u8 = 1;
    /// A block of the old generation that the running major collection evacuates.
    pub const FROM: u8 = 2;
    /// The nursery and the two survivor spaces.
    pub const NURSERY: u8 = 3;
    pub const SURV0: u8 = 4;
    pub const SURV1: u8 = 5;
    /// A large object of the old generation.
    pub const LARGE: u8 = 6;
    /// A large object the running major collection has not reached yet.
    pub const LARGE_FROM: u8 = 7;
    /// A block of pinned objects (small byte arrays that never move), and one in which the
    /// running major collection has reached none yet.
    pub const PINNED: u8 = 8;
    pub const PINNED_FROM: u8 = 9;
}

#[cfg(unix)]
extern "C" {
    fn mmap(addr: *mut u8, len: usize, prot: i32, flags: i32, fd: i32, off: i64) -> *mut u8;
    fn munmap(addr: *mut u8, len: usize) -> i32;
    fn mprotect(addr: *mut u8, len: usize, prot: i32) -> i32;
}
#[cfg(target_os = "linux")]
extern "C" {
    fn madvise(addr: *mut u8, len: usize, advice: i32) -> i32;
}

/// Gives the kernel advice about whole pages `[lo, hi)` of the region.
fn advise(lo: Word, hi: Word, advice: i32) {
    #[cfg(target_os = "linux")]
    if hi > lo {
        // SAFETY: pages of the region's mapping, which stays mapped: the advice changes no
        // contents the heap relies on (huge pages, or pages of free blocks whose contents are dead).
        unsafe { madvise(lo as *mut u8, (hi - lo) as usize, advice) };
    }
    #[cfg(not(target_os = "linux"))]
    let _ = (lo, hi, advice);
}
const MADV_DONTNEED: i32 = 4;
const MADV_FREE: i32 = 8;
const MADV_HUGEPAGE: i32 = 14;

#[derive(Clone, Copy)]
struct FlagsPtr(*const AtomicU8);

// SAFETY: `FlagsPtr` always points into `Region::flags`, whose backing `Vec<AtomicU8>` is
// fixed-size for the lifetime of `Region` and only accessed via atomic `Relaxed` operations.
unsafe impl Send for FlagsPtr {}
unsafe impl Sync for FlagsPtr {}

/// The region: the blocks, their descriptors and the free ones.
pub struct Region {
    /// The first block's address (aligned to a chunk) and the bytes reserved.
    pub base: Word,
    pub bytes: Word,
    /// Each block's flag (`space`).
    pub(super) flags: Arc<Vec<AtomicU8>>,
    /// Direct pointer to `flags.as_ptr()`, avoiding `Arc -> Vec` double indirection in `flag()`.
    flags_ptr: FlagsPtr,
    /// Each block's count: the words in use of an old block, or the blocks of a group at the
    /// group's first block (a large object, the young generation).
    pub used: Vec<u32>,
    /// Whether the objects of a block (pinned blocks; a large object's first block) were asked
    /// for pinned (`isByteArrayPinned#`): never moving is not enough, as GHC tells them apart.
    pub pin: Vec<u8>,
    /// The free blocks as runs (first block, blocks), coalesced, below `top`.
    free: std::collections::BTreeMap<u32, u32>,
    /// Blocks in `free`.
    pub free_blocks: usize,
    /// The blocks never handed out start here.
    top: u32,
    /// The fresh single chunks handed out so far (the first stays on small pages).
    chunks: u32,
    /// End block index of the first small-paged chunk (0 if none yet); old-gen growth skips below
    /// this so promoted heap data gets 2 MB huge pages instead of 4 KB page faults / dTLB misses.
    pub(super) small_chunk_end: u32,
    /// The mapping, to unmap on drop.
    map: (usize, usize),
}

impl Region {
    pub fn new() -> Region {
        // Under an address space limit, a quarter of what is left stays for everything else
        // (malloc, thread stacks, the C library).
        let limit = address_space_limit();
        let want = if limit == usize::MAX {
            RESERVE_BYTES
        } else {
            let left = limit.saturating_sub(address_space_used()) / 4 * 3;
            RESERVE_BYTES.min(left / CHUNK_BYTES * CHUNK_BYTES).max(MIN_RESERVE_BYTES)
        };
        Self::with_reserve(want)
    }

    /// A region of at most `want` bytes (less if the system refuses that much).
    pub fn with_reserve(mut want: usize) -> Region {
        loop {
            want = (want / CHUNK_BYTES * CHUNK_BYTES).max(MIN_RESERVE_BYTES);
            let len = want + CHUNK_BYTES;
            let p = Self::map(len);
            if let Some(p) = p {
                let base = (p + CHUNK_BYTES - 1) & !(CHUNK_BYTES - 1);
                let blocks = want / BLOCK_BYTES;
                // Allocate via `vec![0u8; blocks]` (`calloc` / lazy zero pages) and reinterpret
                // as `Vec<AtomicU8>` (`AtomicU8` has the exact same layout and zero value as `u8`,
                // `space::FREE == 0`).
                const _: () = assert!(
                    std::mem::size_of::<AtomicU8>() == std::mem::size_of::<u8>()
                        && std::mem::align_of::<AtomicU8>() == std::mem::align_of::<u8>()
                        && space::FREE == 0
                );
                let mut raw_flags = vec![0u8; blocks];
                let flags = unsafe {
                    let ptr = raw_flags.as_mut_ptr() as *mut AtomicU8;
                    let len = raw_flags.len();
                    let cap = raw_flags.capacity();
                    std::mem::forget(raw_flags);
                    Vec::from_raw_parts(ptr, len, cap)
                };
                let flags = Arc::new(flags);
                let flags_ptr = FlagsPtr(flags.as_ptr());
                return Region {
                    base: base as Word,
                    bytes: want as Word,
                    flags,
                    flags_ptr,
                    used: Vec::new(),
                    pin: Vec::new(),
                    free: std::collections::BTreeMap::new(),
                    free_blocks: 0,
                    top: 0,
                    chunks: 0,
                    small_chunk_end: 0,
                    map: (p, len),
                };
            }
            if want <= MIN_RESERVE_BYTES {
                exhausted("cannot reserve address space for the heap");
            }
            want /= 2;
        }
    }

    /// Reserves `len` bytes of address space, inaccessible (`PROT_NONE`) and not committed.
    #[cfg(unix)]
    fn map(len: usize) -> Option<usize> {
        const PROT_NONE: i32 = 0;
        const MAP_PRIVATE: i32 = 2;
        #[cfg(target_os = "linux")]
        const MAP_ANON_NORESERVE: i32 = 0x20 | 0x4000;
        #[cfg(not(target_os = "linux"))]
        const MAP_ANON_NORESERVE: i32 = 0x1000;
        // SAFETY: a fresh anonymous mapping, at an address the kernel picks.
        let p = unsafe { mmap(std::ptr::null_mut(), len, PROT_NONE, MAP_PRIVATE | MAP_ANON_NORESERVE, -1, 0) };
        (p as isize != -1 && !p.is_null()).then_some(p as usize)
    }

    /// Makes `[lo, hi)` of the reservation usable (this is where memory is committed).
    #[cfg(unix)]
    fn commit(lo: Word, hi: Word) {
        const PROT_RW: i32 = 3;
        // SAFETY: whole pages of the reservation, which nothing has used yet.
        if unsafe { mprotect(lo as *mut u8, (hi - lo) as usize, PROT_RW) } != 0 {
            exhausted(&format!("the system refused {} MB more", (hi - lo) >> 20));
        }
    }

    #[cfg(not(unix))]
    fn commit(_lo: Word, _hi: Word) {}

    #[cfg(not(unix))]
    fn map(len: usize) -> Option<usize> {
        let layout = std::alloc::Layout::from_size_align(len, 4096).ok()?;
        // SAFETY: a non-zero size.
        let p = unsafe { std::alloc::alloc_zeroed(layout) };
        (!p.is_null()).then_some(p as usize)
    }

    /// The address of block `b`.
    #[inline(always)]
    pub fn addr(&self, b: u32) -> Word {
        self.base + ((b as Word) << BLOCK_SHIFT)
    }

    /// The block holding address `p`, if it is in the region (whatever its low bits).
    #[inline(always)]
    pub fn block_of(&self, p: Word) -> Option<u32> {
        let off = p.wrapping_sub(self.base);
        (off < self.bytes).then_some((off >> BLOCK_SHIFT) as u32)
    }

    /// The flag of the block holding `p` (`FREE` outside the region).
    #[inline(always)]
    pub fn flag(&self, p: Word) -> u8 {
        let off = p.wrapping_sub(self.base);
        if off < self.bytes {
            let b = (off >> BLOCK_SHIFT) as usize;
            debug_assert!(b < self.flags.len());
            // SAFETY: `self.flags_ptr` points to `self.flags`'s fixed-size buffer of
            // `(self.bytes as usize) >> BLOCK_SHIFT` elements (invariant of `with_reserve`).
            unsafe { (*self.flags_ptr.0.add(b)).load(Relaxed) }
        } else {
            space::FREE
        }
    }

    #[inline(always)]
    pub fn block_flag(&self, b: u32) -> u8 {
        self.flags[b as usize].load(Relaxed)
    }

    pub fn set_flags(&self, b: u32, n: u32, flag: u8) {
        for dst in &self.flags[b as usize..(b + n) as usize] {
            dst.store(flag, Relaxed);
        }
    }

    /// A group of `n` contiguous blocks (the lowest free run that fits, or fresh ones), given
    /// `flag`; its first block's count is `n`.
    pub fn alloc(&mut self, n: u32, flag: u8) -> u32 {
        self.alloc_with_thp(n, flag, true)
    }

    /// Like `alloc`, optionally skipping default `MADV_HUGEPAGE` advice when the caller advises
    /// subspaces individually.
    pub fn alloc_with_thp(&mut self, n: u32, flag: u8, thp: bool) -> u32 {
        self.alloc_from_with_thp(n, flag, 0, thp)
    }

    /// Allocates `n` contiguous blocks starting at or above `min_block`, falling back to fresh
    /// THP-advised chunks when no free run at or above `min_block` fits.
    pub fn alloc_from(&mut self, n: u32, flag: u8, min_block: u32) -> u32 {
        self.alloc_from_with_thp(n, flag, min_block, true)
    }

    fn alloc_from_with_thp(&mut self, n: u32, flag: u8, min_block: u32, thp: bool) -> u32 {
        let b = if min_block > 0 {
            if let Some((&ps, &pl)) = self.free.range(..min_block).next_back() {
                let end = ps + pl;
                if end >= min_block + n {
                    // Split the straddling run so blocks below `min_block` stay free and the
                    // lowest fit at or above `min_block` is reused rather than allocating fresh
                    // chunks.
                    self.free.insert(ps, min_block - ps);
                    let tail = end - (min_block + n);
                    if tail > 0 {
                        self.free.insert(min_block + n, tail);
                    }
                    self.free_blocks -= n as usize;
                    min_block
                } else {
                    self.alloc_from_range(n, min_block, thp)
                }
            } else {
                self.alloc_from_range(n, min_block, thp)
            }
        } else {
            self.alloc_from_range(n, 0, thp)
        };
        self.set_flags(b, n, flag);
        self.used[b as usize] = n;
        b
    }

    fn alloc_from_range(&mut self, n: u32, min_block: u32, thp: bool) -> u32 {
        let found = if min_block == 0 {
            if n == 1 {
                self.free.first_key_value().map(|(&s, _)| s)
            } else {
                self.free.iter().find(|&(_, &l)| l >= n).map(|(&s, _)| s)
            }
        } else if n == 1 {
            self.free.range(min_block..).next().map(|(&s, _)| s)
        } else {
            self.free.range(min_block..).find(|&(_, &l)| l >= n).map(|(&s, _)| s)
        };
        match found {
            Some(s) => {
                let l = self.free.remove(&s).expect("free run");
                if l > n {
                    self.free.insert(s + n, l - n);
                }
                self.free_blocks -= n as usize;
                s
            }
            None => self.fresh(n, thp),
        }
    }

    /// `n` blocks never handed out before, from whole chunks (the rest of the last chunk is free).
    fn fresh(&mut self, n: u32, thp: bool) -> u32 {
        let take = n.div_ceil(CHUNK_BLOCKS) * CHUNK_BLOCKS;
        if (self.top as usize + take as usize) * BLOCK_BYTES > self.bytes as usize {
            exhausted(&format!("{} MB reserved, all in use", self.bytes >> 20));
        }
        let b = self.top;
        self.top += take;
        self.used.resize(self.top as usize, 0);
        self.pin.resize(self.top as usize, 0);
        let (lo, hi) = (self.addr(b), self.addr(b + take));
        Self::commit(lo, hi);
        // Huge pages: streaming through multiple chunks or large multi-chunk allocations benefits
        // from 2 MB THPs, but advising the very first 2 MB chunk inflates RSS by ~2 MB and adds
        // 2 MB zero-page fault cost for small-heap programs.
        if thp {
            if take > CHUNK_BLOCKS || self.chunks > 0 {
                advise(lo, hi, MADV_HUGEPAGE);
            } else {
                self.small_chunk_end = b + take;
            }
            if take <= CHUNK_BLOCKS {
                self.chunks += 1;
            }
        }
        if take > n {
            self.release(b + n, take - n);
        }
        b
    }

    /// Frees the `n` blocks from `b`.
    pub fn release(&mut self, b: u32, n: u32) {
        self.set_flags(b, n, space::FREE);
        self.pin[b as usize..(b + n) as usize].fill(0);
        self.free_blocks += n as usize;
        let (mut s, mut l) = (b, n);
        if let Some((&ps, &pl)) = self.free.range(..s).next_back() {
            if ps + pl == s {
                self.free.remove(&ps);
                s = ps;
                l += pl;
            }
        }
        if let Some(&nl) = self.free.get(&(s + l)) {
            self.free.remove(&(s + l));
            l += nl;
        }
        self.free.insert(s, l);
    }

    /// Frees blocks given in any order (sorted here into runs).
    pub fn release_all(&mut self, mut blocks: Vec<u32>) {
        blocks.sort_unstable();
        let mut i = 0;
        while i < blocks.len() {
            let mut j = i + 1;
            while j < blocks.len() && blocks[j] == blocks[j - 1] + 1 {
                j += 1;
            }
            self.release(blocks[i], (j - i) as u32);
            i = j;
        }
    }

    /// Lets the kernel take back the pages of free blocks beyond `keep` blocks (the highest
    /// first), in whole chunks so that no huge page is split; kept until then, they are reused
    /// as they are, without a fault.
    pub fn trim(&mut self, keep: usize) {
        let mut excess = self.free_blocks.saturating_sub(keep);
        if excess < CHUNK_BLOCKS as usize {
            return;
        }
        let runs: Vec<(u32, u32)> = self.free.iter().rev().map(|(&s, &l)| (s, l)).collect();
        for (s, l) in runs {
            let lo = s.div_ceil(CHUNK_BLOCKS) * CHUNK_BLOCKS;
            let hi = (s + l) / CHUNK_BLOCKS * CHUNK_BLOCKS;
            if hi > lo {
                advise(self.addr(lo), self.addr(hi), MADV_FREE);
                excess = excess.saturating_sub((hi - lo) as usize);
                if excess == 0 {
                    break;
                }
            }
        }
    }

    /// Blocks handed out (in use or free) so far.
    pub fn touched_blocks(&self) -> usize {
        self.top as usize
    }

    /// An empty placeholder region (zero address space mapped) for SMP worker `Machine`s that
    /// share Cap 0's `Heap`.
    pub fn empty() -> Region {
        let flags = Arc::new(Vec::new());
        let flags_ptr = FlagsPtr(flags.as_ptr());
        Region {
            base: 0,
            bytes: 0,
            flags,
            flags_ptr,
            used: Vec::new(),
            pin: Vec::new(),
            free: std::collections::BTreeMap::new(),
            free_blocks: 0,
            top: 0,
            chunks: 0,
            small_chunk_end: 0,
            map: (0, 0),
        }
    }
}

impl Drop for Region {
    fn drop(&mut self) {
        if self.map.1 == 0 {
            return;
        }
        #[cfg(unix)]
        // SAFETY: the mapping made in `new`, which nothing refers to any more.
        unsafe {
            munmap(self.map.0 as *mut u8, self.map.1)
        };
        #[cfg(not(unix))]
        // SAFETY: the allocation made in `map`, with its layout.
        unsafe {
            std::alloc::dealloc(self.map.0 as *mut u8, std::alloc::Layout::from_size_align(self.map.1, 4096).unwrap())
        };
    }
}

impl Default for Region {
    fn default() -> Self {
        Self::new()
    }
}

/// The heap: the young generation (a nursery new objects are allocated in by bumping a pointer,
/// and two survivor spaces), the old generation as blocks, and large and pinned objects.
pub struct Heap {
    pub region: Region,
    /// The blocks of the old generation, in the order they were filled; the last is the one
    /// being filled (up to `old_free`, its end is `old_lim`).
    pub old: Vec<u32>,
    pub old_free: Word,
    pub old_lim: Word,
    /// The large objects (all in the old generation), and their blocks.
    pub large: Vec<Word>,
    pub large_blocks: usize,
    /// A major collection is due when the old generation grows past this many words.
    pub old_target: usize,
    /// The smallest target (the heap size asked for).
    pub min_old: usize,
    /// Collections so far.
    pub collections: u64,
    /// The blocks of objects that never move (pinned byte arrays, so that C code and raw
    /// addresses may refer to their bytes, and large unpinned ones, which GHC does not move
    /// either), in the order they were filled. Two are being filled, for pinned objects and for
    /// unpinned ones (`pinned_cur[pinned as usize]`: the next free address and the end, 0 when
    /// there is none). A major collection keeps a block while any object in it is reached, as
    /// GHC does. Large ones are large objects.
    pub pinned_blocks: Vec<u32>,
    pub pinned_cur: [(Word, Word); 2],
    /// Bytes of pinned objects allocated since the last collection (which triggers one when large).
    pub pinned_since_gc: usize,
    /// The live words after the last major collection.
    pub last_live: usize,
    /// Whether minor collections are made (otherwise every collection is major, and the
    /// nursery is only an allocation area).
    pub generational: bool,
    /// The young generation: `nursery_max` words of nursery at `nursery`, then the two survivor
    /// spaces of as many words (`young_words` in all).
    pub nursery: Word,
    pub young_words: usize,
    /// Minor collections so far.
    pub minor_collections: u64,
    /// The words of the nursery in use for allocation. `surv_cur` is the survivor space
    /// holding survivors (`surv_used` words).
    pub nursery_words: usize,
    pub surv_cur: usize,
    /// Live words in the active survivor space. Workers may leave gaps between their chunks.
    pub surv_used: usize,
    /// Cumulative nursery words allocated into the current unpromoted survivor cohort.
    pub surv_age_words: usize,
    /// Estimated evacuation work from the previous minor collection.
    pub last_minor_work: usize,
    /// Minor collections left that promote the nursery's survivors directly into the old space
    /// (ageing them in the survivor space did not pay: most of them were promoted anyway).
    pub direct_left: u32,
    /// The words reserved for the nursery (it grows up to this without moving).
    pub nursery_max: usize,
    /// Words promoted to old space solely via the remembered set since the last major GC.
    pub rem_promoted_since_major: usize,
    /// Threshold of remembered-set-only promotions before requesting a major GC to clear dead old
    /// objects causing generational nepotism; backs off when a triggered major GC finds mostly live
    /// old-gen data.
    pub nepotism_threshold: usize,
    /// Set when remembered-set-only promotions suggest generational nepotism from dead old objects.
    pub nepotism_major: bool,
    /// Whether the leading 2 MB of the young generation has been advised `MADV_HUGEPAGE`.
    /// Deferred until the first collection so low-allocation programs keep 4 KB pages.
    pub nursery_thp: bool,
    /// Whether the initial nursery size was capped below `NURSERY_WORDS` until the first GC
    /// upgrades the leading 2 MB to a huge page (limits startup 4 KB minor faults to ~32 pages).
    pub nursery_soft_start: bool,
    /// Temporary 2 MB nursery tail (`nursery + usual * 8`) touched when soft-start jumps `hp`
    /// to `nursery + 2 MB` for a full `usual`-word first cycle; dropped via `MADV_DONTNEED` on
    /// the first GC so `[0, 2 MB)` and `[usual, usual + 2 MB)` are never resident simultaneously.
    pub nursery_tail_trim: Word,
}

impl Heap {
    /// A heap whose old generation is collected once it holds more than `words` words (at the
    /// least). It has no young generation until `set_nursery`.
    pub fn new(words: usize) -> Heap {
        Heap {
            region: Region::new(),
            old: Vec::new(),
            old_free: 0,
            old_lim: 0,
            large: Vec::new(),
            large_blocks: 0,
            old_target: words,
            min_old: words,
            collections: 0,
            pinned_blocks: Vec::new(),
            pinned_cur: [(0, 0); 2],
            pinned_since_gc: 0,
            last_live: 0,
            generational: true,
            nursery: 0,
            young_words: 0,
            minor_collections: 0,
            nursery_words: 0,
            surv_cur: 0,
            surv_used: 0,
            surv_age_words: 0,
            last_minor_work: 0,
            direct_left: 0,
            nursery_max: 0,
            rem_promoted_since_major: 0,
            nepotism_threshold: 1 << 18,
            nepotism_major: false,
            nursery_thp: false,
            nursery_soft_start: false,
            nursery_tail_trim: 0,
        }
    }

    /// A placeholder heap with no mapped region, used by SMP worker capabilities whose
    /// allocations come from Cap 0's shared heap.
    pub fn empty() -> Heap {
        Heap {
            region: Region::empty(),
            old: Vec::new(),
            old_free: 0,
            old_lim: 0,
            large: Vec::new(),
            large_blocks: 0,
            old_target: 0,
            min_old: 0,
            collections: 0,
            pinned_blocks: Vec::new(),
            pinned_cur: [(0, 0); 2],
            pinned_since_gc: 0,
            last_live: 0,
            generational: true,
            nursery: 0,
            young_words: 0,
            minor_collections: 0,
            nursery_words: 0,
            surv_cur: 0,
            surv_used: 0,
            surv_age_words: 0,
            last_minor_work: 0,
            direct_left: 0,
            nursery_max: 0,
            rem_promoted_since_major: 0,
            nepotism_threshold: 1 << 18,
            nepotism_major: false,
            nursery_thp: false,
            nursery_soft_start: false,
            nursery_tail_trim: 0,
        }
    }

    /// Allocates an object that never moves, of `total` words (header included), whose second
    /// word (the data) is aligned to `align` bytes; it is zeroed and given header `h`. `pinned`
    /// says whether it reports itself pinned (`isByteArrayPinned#`).
    pub fn alloc_pinned(&mut self, total: usize, align: usize, h: Word, pinned: bool) -> Word {
        self.alloc_pinned_inner(total, align, h, pinned, true)
    }

    /// Like `alloc_pinned`, but leaves the object's payload uninitialized (zeroing only alignment
    /// filler words before the header). Used by `newByteArray#`/`newPinnedByteArray#` whose
    /// GHC primop contract leaves payload bytes undefined.
    pub fn alloc_pinned_uninit(&mut self, total: usize, align: usize, h: Word, pinned: bool) -> Word {
        self.alloc_pinned_inner(total, align, h, pinned, false)
    }

    fn alloc_pinned_inner(&mut self, total: usize, align: usize, h: Word, pinned: bool, zero_payload: bool) -> Word {
        let align = align.max(16).next_power_of_two() as Word;
        let bytes = (total.max(2) * 8) as Word;
        // The header sits just before an aligned data address.
        let place = |at: Word| ((at + 8 + align - 1) & !(align - 1)) - 8;
        if bytes + align > (BLOCK_BYTES / 4) as Word {
            // A large one is a large object. Its group has room for any alignment; the blocks
            // before and after the ones the object covers go back at once.
            let words = ((bytes + align) / 8) as usize;
            let (g, n) = self.large_group(words, space::LARGE);
            let p = place(g);
            let b0 = self.region.block_of(g).unwrap();
            let (first, last) = (self.region.block_of(p).unwrap(), self.region.block_of(p + bytes - 1).unwrap());
            if first > b0 {
                self.region.release(b0, first - b0);
            }
            if last + 1 < b0 + n as u32 {
                self.region.release(last + 1, b0 + n as u32 - last - 1);
            }
            let kept = last - first + 1;
            self.region.used[first as usize] = kept;
            self.region.pin[first as usize] = pinned as u8;
            self.large.push(p);
            self.large_blocks += kept as usize;
            // The trigger counts what the request needed (an alignment far beyond the size
            // takes that much address space until a collection frees the object).
            self.pinned_since_gc += (bytes + align) as usize;
            if zero_payload {
                Self::zero(p, p + bytes);
            }
            self.set_word(p, 0, h);
            return p;
        }
        let k = pinned as usize;
        let (mut free, mut lim) = self.pinned_cur[k];
        let mut p = place(free);
        if free == 0 || p + bytes > lim {
            if free != 0 {
                // The block being filled is full: its count is the words in use.
                let b = self.region.block_of(free - 8).unwrap();
                self.region.used[b as usize] = ((free - self.region.addr(b)) / 8) as u32;
            }
            let b = self.region.alloc(1, space::PINNED);
            self.region.pin[b as usize] = pinned as u8;
            self.pinned_blocks.push(b);
            free = self.region.addr(b);
            lim = free + BLOCK_BYTES as Word;
            p = place(free);
        }
        // The padding before the object reads as one-word fillers (zero words).
        if zero_payload {
            Self::zero(free, p + bytes);
        } else if p > free {
            Self::zero(free, p);
        }
        self.pinned_since_gc += (p + bytes - free) as usize;
        self.pinned_cur[k] = (p + bytes, lim);
        self.set_word(p, 0, h);
        p
    }

    /// Zeroes the words `[lo, hi)`.
    fn zero(lo: Word, hi: Word) {
        // SAFETY: callers pass a range of a block group just handed out to them.
        unsafe { std::ptr::write_bytes(lo as *mut u8, 0, (hi - lo) as usize) };
    }

    /// Makes the young generation room for a nursery of up to `max` words (`words` of it in use)
    /// and two empty survivor spaces of `max` words, in place of the one there was (whose
    /// objects must have been promoted). Pages never touched cost nothing.
    pub fn set_nursery(&mut self, words: usize, max: usize) {
        if self.young_words > 0 {
            let b = self.region.block_of(self.nursery).expect("young generation");
            self.region.release(b, (self.young_words / BLOCK_WORDS) as u32);
        }
        // The young generation takes at most a quarter of the reservation (which is small only
        // where address space is limited), leaving the rest to the old generation.
        let cap = (self.region.bytes as usize / 8 / 12 / BLOCK_WORDS).max(1) * BLOCK_WORDS;
        let max = max.div_ceil(BLOCK_WORDS) * BLOCK_WORDS;
        let max = max.min(cap);
        let per = (max / BLOCK_WORDS) as u32;
        let b = self.region.alloc_with_thp(3 * per, space::NURSERY, false);
        self.region.set_flags(b + per, per, space::SURV0);
        self.region.set_flags(b + 2 * per, per, space::SURV1);
        let base = self.region.addr(b);
        let sub_bytes = (max as Word) * 8;
        let chunk = CHUNK_BYTES as Word;
        if sub_bytes >= chunk {
            if self.minor_collections > 0 || self.collections > 0 {
                advise(base, base + 3 * sub_bytes, MADV_HUGEPAGE);
                self.nursery_thp = true;
            } else {
                // Keep only the leading 2 MB of the nursery on 4 KB pages until the first minor
                // collection so low-allocation programs avoid 2 MB zero-page faults and RSS bloat.
                // Both survivor spaces and any nursery tail above 2 MB get MADV_HUGEPAGE upfront:
                // untouched survivor pages cost 0 RSS, and programs that reach GC get instant 2 MB
                // THPs without 4 KB page-fault storms.
                advise(base + chunk, base + 3 * sub_bytes, MADV_HUGEPAGE);
                self.nursery_thp = false;
            }
        } else {
            self.nursery_thp = false;
        }
        self.nursery = base;
        self.young_words = 3 * max;
        self.nursery_max = max;
        self.nursery_words = words.min(max);
        self.surv_cur = 0;
        self.surv_used = 0;
        self.nursery_tail_trim = 0;
        self.surv_age_words = 0;
    }

    /// Promotes the evacuated leading 2 MB of the nursery from 4 KB pages to a 2 MB huge page
    /// right after the first collection: on Linux, `MADV_DONTNEED` leaves the leaf PTE page table
    /// installed in the PMD (blocking `do_huge_pmd_anonymous_page`), so we atomically replace the
    /// dead 2 MB VMA via `mmap(MAP_FIXED)` to free the PMD table before advising `MADV_HUGEPAGE`.
    /// Also drops the temporary 2 MB nursery tail (`nursery_tail_trim`) touched by the soft-start
    /// first cycle so Peak RSS never counts both `[0, 2 MB)` and `[usual, usual + 2 MB)`.
    pub fn enable_nursery_thp(&mut self) {
        if self.nursery_thp || self.nursery == 0 {
            return;
        }
        let chunk = CHUNK_BYTES as Word;
        let sub_bytes = (self.nursery_max as Word) * 8;
        if sub_bytes >= chunk {
            let mut promoted = true;
            #[cfg(target_os = "linux")]
            {
                const PROT_RW: i32 = 3;
                const MAP_PRIVATE_ANON_FIXED: i32 = 2 | 0x20 | 0x10;
                const MAP_FAILED: *mut u8 = !0usize as *mut u8;
                // SAFETY: the nursery has just been completely evacuated at a GC safepoint,
                // `[self.nursery, self.nursery + chunk)` is 2 MB-aligned within the region's
                // mapping, and `Drop for Region` unmaps the full reservation regardless of splits.
                let mapped = unsafe {
                    mmap(self.nursery as *mut u8, CHUNK_BYTES, PROT_RW, MAP_PRIVATE_ANON_FIXED, -1, 0)
                };
                if mapped == MAP_FAILED {
                    promoted = false;
                }
            }
            if promoted {
                advise(self.nursery, self.nursery + chunk, MADV_HUGEPAGE);
            }
            if self.nursery_tail_trim != 0 {
                let tail = self.nursery_tail_trim;
                self.nursery_tail_trim = 0;
                advise(tail, tail + chunk, MADV_DONTNEED);
            }
            self.nursery_thp = true;
        }
    }

    /// Resizes the active nursery after a minor collection that retained `surv` words, keeping it
    /// within `[floor, nursery_max]`. Under high survival (`> 25%` of the cohort allocation
    /// window), grows to at least `2×` the current nursery and `5×` the survivor volume (rounded
    /// up to 2 MB chunks) so a large working set reaches <= 20% survival in one step; shrinks
    /// toward `floor` when survival is very low (`< 3.125%`).
    pub fn adjust_nursery(&mut self, surv: usize, floor: usize) {
        const CHUNK_WORDS: usize = CHUNK_BYTES / 8;
        let words = self.nursery_words;
        let window = words.max(self.surv_age_words);
        if 4 * surv > window && words < self.nursery_max {
            let target = (5 * surv).next_multiple_of(CHUNK_WORDS).max(2 * words);
            self.nursery_words = target.min(self.nursery_max);
        } else if 32 * surv < words && words > floor {
            self.nursery_words = (words / 2).max(floor);
        }
    }

    /// The base address of survivor space `k`.
    #[inline(always)]
    pub fn surv_base(&self, k: usize) -> Word {
        self.nursery + ((self.nursery_max * (1 + k)) as Word) * 8
    }

    /// Whether `p` is an object that never moves: a pinned or a large one (as GHC reports large
    /// byte arrays pinned).
    pub fn is_pinned(&self, p: Word) -> bool {
        let Some(b) = self.region.block_of(p) else { return false };
        matches!(self.region.block_flag(b), space::PINNED | space::PINNED_FROM | space::LARGE | space::LARGE_FROM)
            && self.region.pin[b as usize] != 0
    }

    /// Whether `p` is an object address in the old generation (a large object included).
    #[inline(always)]
    pub fn contains(&self, p: Word) -> bool {
        matches!(self.region.flag(p), space::OLD | space::LARGE)
    }

    /// Words of the old generation (whole blocks, large objects included).
    pub fn old_words(&self) -> usize {
        (self.old.len() + self.large_blocks + self.pinned_blocks.len()) * BLOCK_WORDS
    }

    /// The end of the objects in old block `i` of `old`.
    #[inline(always)]
    pub fn old_end(&self, i: usize) -> Word {
        let b = self.old[i];
        if i + 1 == self.old.len() {
            self.old_free
        } else {
            self.region.addr(b) + (self.region.used[b as usize] as Word) * 8
        }
    }

    /// Words of objects in the old generation (large objects and pinned ones by their blocks).
    pub fn old_live_words(&self) -> usize {
        let small: usize = (0..self.old.len()).map(|i| ((self.old_end(i) - self.region.addr(self.old[i])) / 8) as usize).sum();
        small + (self.large_blocks + self.pinned_blocks.len()) * BLOCK_WORDS
    }

    /// Starts a new old block (after the one being filled, whose words in use are recorded).
    pub fn new_old_block(&mut self) {
        if let Some(&cur) = self.old.last() {
            self.region.used[cur as usize] = ((self.old_free - self.region.addr(cur)) / 8) as u32;
        }
        // Keep the very first startup old block (globals) in the small-paged chunk so
        // zero-GC programs pay no 2 MB THP RSS, while promoted old-gen blocks after startup or
        // collection allocate from 2 MB THP-advised chunks to avoid 4 KB page-fault storms and
        // L1 dTLB misses.
        let b = if !self.old.is_empty() || self.minor_collections > 0 || self.collections > 0 {
            let min_block = self.region.small_chunk_end;
            self.region.alloc_from(1, space::OLD, min_block)
        } else {
            self.region.alloc(1, space::OLD)
        };
        self.old.push(b);
        self.old_free = self.region.addr(b);
        self.old_lim = self.old_free + BLOCK_BYTES as Word;
    }

    /// A block group for a large object of `total` words (header included), flagged `flag`, and
    /// the number of its blocks.
    pub fn large_group(&mut self, total: usize, flag: u8) -> (Word, usize) {
        let n = total.div_ceil(BLOCK_WORDS);
        let b = self.region.alloc(n as u32, flag);
        (self.region.addr(b), n)
    }

    /// Allocates a large object of `total` words (header included), with header `h`. It is old
    /// from the start (as GHC allocates large objects): only a major collection frees it, so
    /// whatever refers to it needs no write barrier; the caller remembers it, since what it is
    /// filled with may be young.
    pub fn alloc_large(&mut self, total: usize, h: Word) -> Word {
        let (p, n) = self.large_group(total, space::LARGE);
        self.large.push(p);
        self.large_blocks += n;
        self.set_word(p, 0, h);
        p
    }

    /// Calls `f` with the address and header of each object of the old generation (the
    /// objects that never move included).
    pub fn for_each_old(&self, mut f: impl FnMut(Word, Word)) {
        for i in 0..self.old.len() {
            let (mut p, end) = (self.region.addr(self.old[i]), self.old_end(i));
            while p < end {
                let h = self.word(p, 0);
                // A zero word is the one-word filler a shrunk array leaves behind.
                if h == 0 {
                    p += 8;
                    continue;
                }
                f(p, h);
                p += (total_words(h) as Word) * 8;
            }
        }
        for &b in &self.pinned_blocks {
            let start = self.region.addr(b);
            let end = self.pinned_cur.iter().find(|&&(free, _)| free != 0 && self.region.block_of(free - 8) == Some(b)).map_or_else(|| start + (self.region.used[b as usize] as Word) * 8, |&(free, _)| free);
            let mut p = start;
            while p < end {
                let h = self.word(p, 0);
                if h == 0 {
                    p += 8;
                    continue;
                }
                f(p, h);
                p += (total_words(h) as Word) * 8;
            }
        }
        for &p in &self.large {
            f(p, self.word(p, 0));
        }
    }

    /// Reads word `i` of an object at pointer `p`.
    #[inline(always)]
    pub fn word(&self, p: Word, i: usize) -> Word {
        // SAFETY: callers pass pointers of live objects of this heap; the bounds are checked.
        unsafe { *((p as *const Word).add(i)) }
    }

    /// Writes word `i` of an object at pointer `p`.
    #[inline(always)]
    pub fn set_word(&self, p: Word, i: usize, v: Word) {
        // SAFETY: as for `word`; the write is within the object.
        unsafe { *((p as *mut Word).add(i)) = v }
    }

    /// Allocates an object of `total` words (header included) in the old generation, with the
    /// given header, returning its address (for building old objects directly, as tests do).
    pub fn try_alloc(&mut self, total: usize, h: Word) -> Option<Word> {
        let total = total.max(2);
        if total > LARGE_WORDS {
            return Some(self.alloc_large(total, h));
        }
        if self.old_free + (total as Word) * 8 > self.old_lim {
            self.new_old_block();
        }
        let p = self.old_free;
        self.old_free += (total as Word) * 8;
        self.set_word(p, 0, h);
        Some(p)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn header_round_trip() {
        let h = header(kind::FUN, 5, 3);
        assert_eq!(kind_of(h), kind::FUN);
        assert_eq!(size_of(h), 5);
        assert_eq!(aux_of(h), 3);
        assert_eq!(total_words(header(kind::INT, 0, 0)), 2);
    }

    #[test]
    fn closure_header_raw_captures() {
        assert_eq!(closure_header(kind::THUNK, 3, 0, 0), header(kind::THUNK, 3, 0));
        let h = closure_header(kind::THUNK, 4, 2, 7);
        assert_eq!(kind_of(h), kind::THUNK);
        assert_eq!(size_of(h), 4);
        assert_eq!(raw_captures_of(h), 2);
        assert_eq!(aux_of(h), 7);
        assert_eq!(total_words(h), 5);
        assert_eq!(pointer_fields(h), (2, 1));
        let h_raw_only = closure_header(kind::FUN, 3, 2, 1);
        assert_eq!(pointer_fields(h_raw_only), (2, 0));
        // Non-closure objects retain full 24-bit size.
        let big = header(kind::BYTES, 100_000, 0);
        assert_eq!(size_of(big), 100_000);
        assert_eq!(raw_captures_of(big), 0);
        // SELECTOR_BIT leaves kind, size, raw_captures, aux, and pointer_fields intact.
        let sel = closure_header(kind::THUNK, 2, 0, 0) | SELECTOR_BIT;
        assert_eq!(kind_of(sel), kind::THUNK);
        assert_eq!(size_of(sel), 2);
        assert_eq!(raw_captures_of(sel), 0);
        assert_eq!(aux_of(sel), 0);
        assert_eq!(total_words(sel), 3);
        assert_eq!(pointer_fields(sel), (2, 1));
        // THUNK_ONCE_BIT (alone and combined with SELECTOR_BIT and raw_captures) leaves all fields intact
        // and keeps non-selector THUNK_ONCE headers within i32::MAX.
        let once = closure_header(kind::THUNK, 4, 2, 0) | THUNK_ONCE_BIT;
        assert!(once <= i32::MAX as u64);
        assert_eq!(kind_of(once), kind::THUNK);
        assert_eq!(size_of(once), 4);
        assert_eq!(raw_captures_of(once), 2);
        assert_eq!(aux_of(once), 0);
        assert_eq!(total_words(once), 5);
        assert_eq!(pointer_fields(once), (2, 1));
        let sel_once = closure_header(kind::THUNK, 2, 0, 0) | SELECTOR_BIT | THUNK_ONCE_BIT;
        assert_eq!(kind_of(sel_once), kind::THUNK);
        assert_eq!(size_of(sel_once), 2);
        assert_eq!(raw_captures_of(sel_once), 0);
        assert_eq!(aux_of(sel_once), 0);
        assert_eq!(total_words(sel_once), 3);
        assert_eq!(pointer_fields(sel_once), (2, 1));
    }

    #[test]
    fn allocation_bumps_and_fills() {
        let mut heap = Heap::new(8);
        let a = heap.try_alloc(3, header(kind::CON, 2, 7)).unwrap();
        let b = heap.try_alloc(3, header(kind::CON, 2, 8)).unwrap();
        assert_eq!(heap.word(a, 0), header(kind::CON, 2, 7));
        assert_eq!(heap.word(b, 0), header(kind::CON, 2, 8));
        assert_eq!(b, a + 24);
        assert!(heap.contains(a) && heap.contains(b));
        assert!(!heap.contains(0) && !heap.contains(&heap as *const Heap as Word));
    }

    #[test]
    fn blocks_are_found_from_any_address_in_them_and_runs_coalesce() {
        let mut r = Region::new();
        let a = r.alloc(1, space::OLD);
        let g = r.alloc(5, space::LARGE);
        let p = r.addr(g) + 3 * BLOCK_BYTES as Word + 0x123;
        assert_eq!(r.block_of(p), Some(g + 3));
        assert_eq!(r.flag(p | 7), space::LARGE, "low (tag) bits do not matter");
        assert_eq!(r.flag(r.addr(a)), space::OLD);
        assert_eq!(r.flag(r.base.wrapping_sub(8)), space::FREE);
        assert_eq!(r.used[g as usize], 5);
        // Freed blocks are reused lowest first, and adjacent runs merge.
        let before = r.free_blocks;
        r.release(a, 1);
        r.release(g, 5);
        assert_eq!(r.free_blocks, before + 6);
        assert_eq!(r.alloc(6, space::OLD), a, "the freed runs merged into one");
        assert_eq!(r.touched_blocks(), CHUNK_BLOCKS as usize);
        // A group larger than a chunk comes from fresh chunks.
        let big = r.alloc(CHUNK_BLOCKS + 1, space::LARGE);
        assert!(big >= CHUNK_BLOCKS);
        assert_eq!(r.touched_blocks(), 3 * CHUNK_BLOCKS as usize);
    }

    #[test]
    fn a_small_reservation_works() {
        let mut r = Region::with_reserve(MIN_RESERVE_BYTES);
        assert_eq!(r.bytes as usize, MIN_RESERVE_BYTES);
        // All of it can be handed out (and written), a chunk at a time.
        let chunks = MIN_RESERVE_BYTES / CHUNK_BYTES;
        for _ in 0..chunks {
            let b = r.alloc(CHUNK_BLOCKS, space::OLD);
            // SAFETY: the group's last word, committed by `alloc`.
            unsafe { *((r.addr(b + CHUNK_BLOCKS) - 8) as *mut Word) = 1 };
        }
        assert_eq!(r.touched_blocks(), chunks * CHUNK_BLOCKS as usize);
    }

    #[test]
    fn old_objects_fill_block_after_block() {
        let mut heap = Heap::new(8);
        let mut ps = Vec::new();
        for i in 0..3 * BLOCK_WORDS / 5 {
            let p = heap.try_alloc(5, header(kind::CON, 4, i as u32)).unwrap();
            ps.push(p);
        }
        assert_eq!(heap.old.len(), 3, "objects do not straddle blocks");
        let mut seen = Vec::new();
        heap.for_each_old(|p, h| seen.push((p, aux_of(h))));
        assert_eq!(seen.len(), ps.len());
        assert!(seen.iter().enumerate().all(|(i, &(p, a))| p == ps[i] && a == i as u32));
        let big = heap.try_alloc(LARGE_WORDS + 1, header(kind::ARRAY, LARGE_WORDS as u32, 0)).unwrap();
        assert_eq!(heap.region.flag(big), space::LARGE);
        assert_eq!(heap.old_words(), 4 * BLOCK_WORDS);
    }

    #[test]
    fn alloc_from_splits_coalesced_run_straddling_min_block() {
        let mut r = Region::with_reserve(MIN_RESERVE_BYTES);
        // Chunk 0 (blocks 0..CHUNK_BLOCKS) is small-paged; chunk 1 (CHUNK_BLOCKS..2*CHUNK_BLOCKS) is THP.
        let b0 = r.alloc(1, space::OLD);
        assert_eq!(b0, 0);
        let min_b = r.small_chunk_end;
        assert_eq!(min_b, CHUNK_BLOCKS);
        let b1 = r.alloc_from(4, space::OLD, min_b);
        assert_eq!(b1, CHUNK_BLOCKS);
        let touched = r.touched_blocks();
        assert_eq!(touched, 2 * CHUNK_BLOCKS as usize);
        // Releasing b1 coalesces with the tail of chunk 0 into a single run starting at 1 < min_b.
        r.release(b1, 4);
        assert_eq!(r.free.get(&1), Some(&(2 * CHUNK_BLOCKS - 1)));
        // Allocating at or above min_b must split the straddling run instead of committing a 3rd chunk.
        let b2 = r.alloc_from(1, space::OLD, min_b);
        assert_eq!(b2, min_b);
        assert_eq!(r.touched_blocks(), touched);
        let b3 = r.alloc_from(3, space::OLD, min_b);
        assert_eq!(b3, min_b + 1);
        assert_eq!(r.touched_blocks(), touched);
        // Blocks below min_b remain free and reusable by unconstrained allocations.
        assert_eq!(r.alloc(1, space::OLD), 1);
    }

    #[test]
    fn adjust_nursery_scales_with_survivors_and_cohort_window() {
        let floor = 1 << 18; // 2 MB
        let init = 1 << 19;  // 4 MB
        let max = 1 << 21;   // 16 MB
        let mut heap = Heap::new(init);
        heap.set_nursery(init, max);

        // High survival (250K / 512K ≈ 48%) scales to 5 * surv rounded up to 2 MB chunks (10 MB).
        heap.surv_age_words = init;
        heap.adjust_nursery(250_000, floor);
        assert_eq!(heap.nursery_words, 5 * (CHUNK_BYTES / 8));

        // Very low survival shrinks toward floor and clamps at floor.
        heap.surv_age_words = 0;
        for _ in 0..4 {
            heap.adjust_nursery(0, floor);
        }
        assert_eq!(heap.nursery_words, floor);

        // Cohort allocation window prevents spurious growth when surv spans multiple small GCs.
        heap.nursery_words = init;
        heap.surv_age_words = 2 * init;
        heap.adjust_nursery(200_000, floor); // 4 * 200K = 800K <= 2 * 512K = 1024K
        assert_eq!(heap.nursery_words, init);

        // Moderate high survival (> 25% of window) at least doubles and never exceeds nursery_max.
        heap.surv_age_words = init;
        heap.adjust_nursery(150_000, floor); // 5 * 150K = 750K -> rounds to 4 * 256K = 8 MB
        assert_eq!(heap.nursery_words, 1 << 20);
        heap.surv_age_words = 1 << 20;
        heap.adjust_nursery(800_000, floor);
        assert_eq!(heap.nursery_words, max);
    }
}
