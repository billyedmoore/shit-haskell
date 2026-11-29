//! The object model of the native machine: heap objects are runs of 64-bit words. Word 0 is the
//! header, `kind:8 | size:24 | aux:32`, where size counts the words after the header. Every value a
//! program can hold is a pointer to such an object; raw numbers are objects with a raw payload.
//!
//! The collector (`gc`) is a copying collector over two semispaces. Objects move, so generated code
//! keeps its live values only on the Haskell stack, where the collector finds them.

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
    /// A forwarding pointer left behind by the collector: word 1 is the new address.
    pub const FORWARD: u8 = 255;
}

/// A heap word, or a pointer to an object (its address).
pub type Word = u64;

/// Packs a header.
pub const fn header(kind: u8, size: u32, aux: u32) -> Word {
    debug_assert!(size < (1 << 24), "object too large");
    kind as u64 | ((size as u64) << 8) | ((aux as u64) << 32)
}

/// Packs a `FUN` or `THUNK` header whose trailing `raw_captures` free-variable words hold raw
/// (non-pointer) values skipped by the collector. For closures, bits `8..23` hold `size` (words
/// after the header, up to 65,535) and bits `24..31` hold `raw_captures` (up to 255). When
/// `raw_captures == 0`, this is bit-for-bit identical to [`header`].
pub const fn closure_header(kind: u8, size: u32, raw_captures: u32, aux: u32) -> Word {
    debug_assert!(kind == kind::FUN || kind == kind::THUNK);
    debug_assert!(size < (1 << 16), "closure too large");
    debug_assert!(raw_captures < (1 << 8), "too many raw captures");
    debug_assert!(raw_captures <= size.saturating_sub(1), "raw captures exceed free vars");
    kind as u64 | ((size as u64) << 8) | ((raw_captures as u64) << 24) | ((aux as u64) << 32)
}

pub fn kind_of(h: Word) -> u8 {
    (h & 0xff) as u8
}

/// The number of words after the header.
pub fn size_of(h: Word) -> u32 {
    let k = kind_of(h);
    if k == kind::FUN || k == kind::THUNK {
        ((h >> 8) & 0xffff) as u32
    } else {
        ((h >> 8) & 0xff_ffff) as u32
    }
}

/// The number of trailing raw (non-pointer) free-variable words in a `FUN` or `THUNK` closure.
pub fn raw_captures_of(h: Word) -> usize {
    let k = kind_of(h);
    if k == kind::FUN || k == kind::THUNK {
        ((h >> 24) & 0xff) as usize
    } else {
        0
    }
}

pub fn aux_of(h: Word) -> u32 {
    (h >> 32) as u32
}

/// The total number of words of an object, header included. Every object has at least two words,
/// so that a forwarding pointer or an indirection fits in place.
pub fn total_words(h: Word) -> usize {
    (size_of(h) as usize + 1).max(2)
}

/// Pointer-field layout of an object: the word range of its pointer fields, given its header.
/// Returns (first field word index, count of pointer words). Words outside are raw.
pub fn pointer_fields(h: Word) -> (usize, usize) {
    let n = size_of(h) as usize;
    match kind_of(h) {
        kind::CON | kind::ARRAY | kind::REF => (1, n),
        // word 1 is the code entry (raw); boxed pointer captures come first, followed by
        // `raw_captures_of(h)` trailing raw words
        kind::FUN | kind::THUNK => (2, n.saturating_sub(1 + raw_captures_of(h))),
        // word 1 is the function object, the rest are its arguments
        kind::PAP => (1, n),
        kind::IND => (1, 1),
        // a variable holds one pointer (null when empty)
        kind::MVAR | kind::TVAR => (1, 1),
        kind::ADDR => (1, 1),
        _ => (0, 0),
    }
}

#[cfg(target_os = "linux")]
extern "C" {
    fn madvise(addr: *mut u8, len: usize, advice: i32) -> i32;
    fn sysconf(name: i32) -> i64;
}

/// A zeroed semispace of `words` words. On Linux a large one is backed by huge pages where the
/// kernel allows them on request: allocation streams through the whole space, and with 4 KB
/// pages its first pass is mostly page faults.
pub fn space(words: usize) -> Vec<Word> {
    #[allow(unused_mut)]
    let mut v: Vec<Word> = vec![0; words];
    #[cfg(target_os = "linux")]
    {
        const MADV_HUGEPAGE: i32 = 14;
        const HUGE: usize = 2 << 20;
        let bytes = words * 8;
        if bytes >= 3 * HUGE {
            let start = v.as_mut_ptr() as usize;
            // Leave the first 2 MB on 4 KB pages so small programs touching only a few KB at
            // startup do not pay a 2 MB huge-page zero-fault.
            let aligned = (start + 2 * HUGE - 1) & !(HUGE - 1);
            let end = (start + bytes) & !(HUGE - 1);
            if end > aligned {
                // SAFETY: a range inside the vector's allocation, which stays the allocator's to
                // free or reuse: the advice changes no contents and only affects how the kernel
                // backs those pages.
                unsafe { madvise(aligned as *mut u8, end - aligned, MADV_HUGEPAGE) };
            }
        }
    }
    v
}

/// Lets the kernel take back the pages of `space`, a spare semispace whose contents no longer
/// matter, when it needs memory (rather than swapping them out). Kept until then, they are reused
/// as they are, without a fault. Only a spare of a quarter of the machine's memory or more is
/// given up: the advice splits its huge pages, which costs a smaller heap more than it saves.
pub fn release(space: &mut [Word]) {
    #[cfg(target_os = "linux")]
    {
        const MADV_FREE: i32 = 8;
        const PAGE: usize = 4096;
        const SC_PHYS_PAGES: i32 = 85;
        // SAFETY: sysconf only reads a system setting.
        let ram = unsafe { sysconf(SC_PHYS_PAGES) }.max(0) as usize * PAGE;
        if ram == 0 || space.len() * 8 < ram / 4 {
            return;
        }
        let start = (space.as_mut_ptr() as usize + PAGE - 1) & !(PAGE - 1);
        let end = (space.as_mut_ptr() as usize + space.len() * 8) & !(PAGE - 1);
        if end > start {
            // SAFETY: whole pages inside the slice; MADV_FREE keeps the mapping valid (the pages
            // read back as zeros or their old contents), and nothing relies on the contents.
            unsafe { madvise(start as *mut u8, end - start, MADV_FREE) };
        }
    }
    #[cfg(not(target_os = "linux"))]
    let _ = space;
}

/// A heap with two semispaces. Allocation is by bumping `hp` towards `limit`.
pub struct Heap {
    /// The space objects are allocated in.
    pub from: Vec<Word>,
    /// The space the collector copies into (empty between collections).
    pub to: Vec<Word>,
    /// Next free word of `from`, as an index.
    pub hp: usize,
    /// Collections so far.
    pub collections: u64,
    /// Pinned objects (byte arrays the collector never moves, so that C code and raw addresses
    /// may refer to their bytes): each object's address and the block it was allocated in. They
    /// live outside the semispaces; a collection frees the ones it did not reach.
    pub pinned: std::collections::HashMap<Word, (usize, std::alloc::Layout)>,
    /// Bytes of pinned objects allocated since the last collection (which triggers one when large).
    pub pinned_since_gc: usize,
    /// The live words after the last collection (the next space is sized from it).
    pub last_live: usize,
    /// The nursery new objects are allocated in (empty when the heap is not generational, see
    /// `Machine::collect`); survivors of a minor collection are promoted into `from`.
    pub nursery: Vec<Word>,
    /// Minor collections so far.
    pub minor_collections: u64,
    /// The words of the nursery proper at the start of `nursery`; two survivor spaces of the
    /// same size follow it. `surv_cur` is the one holding survivors (`surv_used` words).
    pub nursery_words: usize,
    pub surv_cur: usize,
    pub surv_used: usize,
    /// Minor collections left that promote the nursery's survivors directly into the old space
    /// (ageing them in the survivor space did not pay: most of them were promoted anyway).
    pub direct_left: u32,
    /// The words reserved for the nursery (it grows up to this without moving).
    pub nursery_max: usize,
}

impl Heap {
    pub fn new(words: usize) -> Heap {
        Heap {
            from: space(words),
            to: Vec::new(),
            hp: 0,
            collections: 0,
            pinned: std::collections::HashMap::new(),
            pinned_since_gc: 0,
            last_live: 0,
            nursery: Vec::new(),
            minor_collections: 0,
            nursery_words: 0,
            surv_cur: 0,
            surv_used: 0,
            direct_left: 0,
            nursery_max: 0,
        }
    }

    /// Allocates a pinned object of `total` words (header included) whose second word (the data)
    /// is aligned to `align` bytes; it is zeroed and given header `h`.
    pub fn alloc_pinned(&mut self, total: usize, align: usize, h: Word) -> Word {
        let align = align.max(16).next_power_of_two();
        let size = (total.max(2) * 8 + align).max(16);
        let layout = std::alloc::Layout::from_size_align(size, align).expect("pinned layout");
        // SAFETY: the layout has a non-zero size.
        let block = unsafe { std::alloc::alloc_zeroed(layout) };
        if block.is_null() {
            std::alloc::handle_alloc_error(layout);
        }
        // The header sits just before an aligned data address.
        let p = block as usize + align - 8;
        self.pinned.insert(p as Word, (block as usize, layout));
        self.pinned_since_gc += size;
        self.set_word(p as Word, 0, h);
        p as Word
    }

    /// Makes the young space room for a nursery of up to `max` words (`words` of it in use)
    /// and two empty survivor spaces of `max` words. Pages never touched cost nothing.
    pub fn set_nursery(&mut self, words: usize, max: usize) {
        self.nursery = space(3 * max);
        self.nursery_max = max;
        self.nursery_words = words;
        self.surv_cur = 0;
        self.surv_used = 0;
    }

    /// The base address of survivor space `k`.
    pub fn surv_base(&self, k: usize) -> Word {
        self.nursery.as_ptr() as Word + ((self.nursery_max * (1 + k)) as Word) * 8
    }

    /// Whether `p` is a pinned object.
    pub fn is_pinned(&self, p: Word) -> bool {
        self.pinned.contains_key(&p)
    }

    /// The address of word `i` of the current space, as a pointer value.
    pub fn addr(&self, i: usize) -> Word {
        self.from.as_ptr() as Word + (i as Word) * 8
    }

    /// Whether `p` is an object address in the current space.
    pub fn contains(&self, p: Word) -> bool {
        let base = self.from.as_ptr() as Word;
        p >= base && p < base + (self.from.len() as Word) * 8
    }

    /// The word index of an address in the current space.
    pub fn index(&self, p: Word) -> usize {
        ((p - self.from.as_ptr() as Word) / 8) as usize
    }

    /// Reads word `i` of an object at pointer `p`.
    pub fn word(&self, p: Word, i: usize) -> Word {
        // SAFETY: callers pass pointers of live objects of this heap; the bounds are checked.
        unsafe { *((p as *const Word).add(i)) }
    }

    /// Writes word `i` of an object at pointer `p`.
    pub fn set_word(&self, p: Word, i: usize, v: Word) {
        // SAFETY: as for `word`; the write is within the object.
        unsafe { *((p as *mut Word).add(i)) = v }
    }

    /// Allocates an object of `total` words (header included) with the given header, returning its
    /// address, or None when the space is full (the caller collects and retries).
    pub fn try_alloc(&mut self, total: usize, h: Word) -> Option<Word> {
        if self.hp + total > self.from.len() {
            return None;
        }
        let p = self.addr(self.hp);
        self.hp += total;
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
    }

    #[test]
    fn allocation_bumps_and_fills() {
        let mut heap = Heap::new(8);
        let a = heap.try_alloc(3, header(kind::CON, 2, 7)).unwrap();
        let b = heap.try_alloc(3, header(kind::CON, 2, 8)).unwrap();
        assert_eq!(heap.word(a, 0), header(kind::CON, 2, 7));
        assert_eq!(heap.word(b, 0), header(kind::CON, 2, 8));
        assert!(heap.try_alloc(3, header(kind::CON, 2, 9)).is_none());
        assert!(heap.contains(a) && heap.contains(b));
    }
}
