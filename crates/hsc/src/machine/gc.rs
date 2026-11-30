//! The copying collector (Cheney's algorithm over blocks). A minor collection promotes the live
//! nursery objects into the old generation; a major one copies all live objects into fresh old
//! blocks and frees the old ones. Large objects stay in place: a major collection marks them
//! and scans their fields. The roots are updated to the new addresses.

use std::sync::atomic::{AtomicU8, Ordering::Relaxed};

#[path = "gc_parallel.rs"]
mod parallel;
#[path = "gc_parallel_pool.rs"]
mod pool;

use super::heap::{self, kind, space, Heap, Word, BLOCK_WORDS};

/// Header of an unevaluated single-capture thunk (the only thunks that can be selectors).
const THUNK1_HDR: Word = heap::header(kind::THUNK, 2, 0);

/// Open-addressed hash table mapping selector thunk code addresses to `(con_id, field_word)`,
/// where `field_word` is the 1-based word offset of the selected field in the constructor.
#[derive(Default)]
pub struct SelectorTable {
    /// `(code_addr, (con_id << 32) | field_word)`; `code_addr == 0` is an empty slot.
    slots: Vec<(Word, u64)>,
    mask: usize,
}

impl SelectorTable {
    pub fn new(entries: &[(Word, u32, u32)]) -> Self {
        if entries.is_empty() {
            return Self::default();
        }
        let cap = (entries.len() * 2).next_power_of_two().max(8);
        let mask = cap - 1;
        let mut slots = vec![(0 as Word, 0u64); cap];
        for &(code, con_id, field_word) in entries {
            if code == 0 {
                continue;
            }
            let packed = ((con_id as u64) << 32) | (field_word as u64);
            let mut idx = Self::hash(code) & mask;
            while slots[idx].0 != 0 && slots[idx].0 != code {
                idx = (idx + 1) & mask;
            }
            slots[idx] = (code, packed);
        }
        Self { slots, mask }
    }

    #[inline(always)]
    fn hash(code: Word) -> usize {
        (code.wrapping_mul(0x9e37_79b9_7f4a_7c15) >> 32) as usize
    }

    #[inline(always)]
    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    #[inline(always)]
    pub fn get(&self, code: Word) -> Option<(u32, u32)> {
        if self.slots.is_empty() {
            return None;
        }
        let mut idx = Self::hash(code) & self.mask;
        loop {
            // SAFETY: `idx <= self.mask < self.slots.len()` and the table is at most half full.
            let (k, v) = unsafe { *self.slots.get_unchecked(idx) };
            if k == code {
                return Some(((v >> 32) as u32, v as u32));
            }
            if k == 0 {
                return None;
            }
            idx = (idx + 1) & self.mask;
        }
    }
}

/// Where the objects of a block go in a collection: to the old generation, to a large object
/// or pinned block to mark in place, or nowhere (including addresses outside the heap).
const R_OLD: u8 = 1;
const R_LARGE: u8 = 2;
const R_PIN: u8 = 3;
const R_NONE: u8 = 4;

/// The old generation's size after a major collection, as a multiple of the live data
/// (HSC_GC_FACTOR, default 3): the next major collection comes when it has grown past that.
fn factor() -> usize {
    static F: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *F.get_or_init(|| std::env::var("HSC_GC_FACTOR").ok().and_then(|v| v.parse().ok()).filter(|&f| f >= 1).unwrap_or(3))
}

fn stats() -> bool {
    static STATS: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *STATS.get_or_init(|| std::env::var_os("HSC_GC_STATS").is_some())
}

/// Collects `heap` (a major collection), updating `roots` (the pointer words the caller holds).
pub fn collect(heap: &mut Heap, roots: &mut [Word], need: usize) {
    let empty = SelectorTable::default();
    let slots = slots_of(roots);
    unsafe { collect_with_selectors(heap, &slots, need, 0, &empty) };
}

/// The location of each word of `roots`, as the collector takes them.
pub fn slots_of(roots: &mut [Word]) -> Vec<*mut Word> {
    roots.iter_mut().map(|r| r as *mut Word).collect()
}

/// A major collection: everything reachable from `roots` (given by location, each a valid word
/// the caller holds, and updated in place) in the young and the old generation is copied into
/// fresh old blocks, and the blocks it was in are freed; large objects and pinned blocks are
/// marked and kept where they are, or freed. Selector thunks listed in `selectors` whose captured scrutinee is already
/// evaluated to the matching constructor are short-circuited (avoiding Wadler space leaks).
/// `need` is the request that triggered it (for the statistics).
///
/// # Safety
/// Root locations must be aligned, live words outside the heap, kept exclusively for the
/// collector until it returns. The mutator must be stopped.
pub(super) unsafe fn collect_with_selectors(
    heap: &mut Heap, roots: &[*mut Word], need: usize, nursery_used: usize, selectors: &SelectorTable,
) {
    let words = ((heap.old.len() + heap.large_blocks) * BLOCK_WORDS + nursery_used).max(roots.len());
    collect_major(heap, roots, need, selectors, parallel::workers_for(words));
}

unsafe fn collect_major(
    heap: &mut Heap, roots: &[*mut Word], need: usize, selectors: &SelectorTable, workers: usize,
) {
    let start = stats().then(std::time::Instant::now);
    // The old blocks, large objects and pinned blocks become the from-space.
    let from = std::mem::take(&mut heap.old);
    for &b in &from {
        heap.region.set_flags(b, 1, space::FROM);
    }
    heap.old_free = 0;
    heap.old_lim = 0;
    let from_large = std::mem::take(&mut heap.large);
    for &p in &from_large {
        let b = heap.region.block_of(p).expect("large object");
        let n = heap.region.used[b as usize];
        heap.region.set_flags(b, n, space::LARGE_FROM);
    }
    heap.large_blocks = 0;
    for &b in &heap.pinned_blocks {
        heap.region.set_flags(b, 1, space::PINNED_FROM);
    }
    let mut route = [R_NONE; 16];
    for f in [space::NURSERY, space::FROM] {
        route[f as usize] = R_OLD;
    }
    route[space::LARGE_FROM as usize] = R_LARGE;
    route[space::PINNED_FROM as usize] = R_PIN;
    let workers = pool::run(workers, |team| {
        let actual = team.len();
        if actual > 1 {
            parallel::copy(heap, roots, route, selectors, &[], team);
        } else {
            let mut c = Copier::<false>::new(heap, route, selectors);
            for &r in roots {
                *r = c.evacuate(*r);
            }
            c.scan();
            c.finish();
        }
        actual
    });
    heap.region.release_all(from);
    for p in from_large {
        let b = heap.region.block_of(p).expect("large object");
        if heap.region.block_flag(b) == space::LARGE_FROM {
            let n = heap.region.used[b as usize];
            heap.region.release(b, n);
        }
    }
    // The pinned blocks in which nothing was reached are freed.
    let mut dead = Vec::new();
    let region = &heap.region;
    heap.pinned_blocks.retain(|&b| {
        let live = region.block_flag(b) == space::PINNED;
        if !live {
            dead.push(b);
        }
        live
    });
    for cur in heap.pinned_cur.iter_mut() {
        if cur.0 != 0 && heap.region.flag(cur.0 - 8) != space::PINNED {
            // The block being filled went too.
            *cur = (0, 0);
        }
    }
    heap.region.release_all(dead);
    heap.pinned_since_gc = 0;
    let live = heap.old_live_words();
    heap.last_live = live;
    heap.last_minor_work = 0;
    heap.old_target = live.saturating_mul(factor()).max(heap.min_old);
    // The next cycle needs at most its growth and a copy of the live data: free blocks beyond
    // that are given back.
    heap.region.trim(heap.old_target / BLOCK_WORDS);
    heap.collections += 1;
    // HSC_GC_STATS: one line per collection.
    if let Some(start) = start {
        eprintln!(
            "gc {}: live {} words ({} large objects, {} pinned blocks), old target {} words, blocks touched {}, free {}, need {}, workers {}, elapsed_ns {}",
            heap.collections,
            live,
            heap.large.len(),
            heap.pinned_blocks.len(),
            heap.old_target,
            heap.region.touched_blocks(),
            heap.region.free_blocks,
            need,
            workers,
            start.elapsed().as_nanos()
        );
    }
}

/// Promotes the live nursery objects, returning the number of words copied.
/// Large and pinned objects stay where they are until a major collection.
///
/// # Safety
/// Roots follow the contract of `collect_with_selectors`. Remembered addresses are valid old
/// objects with writable fields.
pub(super) unsafe fn collect_minor(
    heap: &mut Heap,
    used: usize,
    roots: &[*mut Word],
    remembered: &[Word],
    selectors: &SelectorTable,
) -> usize {
    let estimate = heap.last_minor_work.max(roots.len()).max(remembered.len());
    collect_minor_with_workers(heap, used, roots, remembered, selectors, parallel::workers_for(estimate))
}

unsafe fn collect_minor_with_workers(
    heap: &mut Heap,
    used: usize,
    roots: &[*mut Word],
    remembered: &[Word],
    selectors: &SelectorTable,
    workers: usize,
) -> usize {
    let start = stats().then(std::time::Instant::now);
    // Parallel workers can fill and reorder the old tail block. Everything before it
    // stays put. Count just the blocks and large objects the collection could add to.
    let old_prefix = heap.old.len().saturating_sub(1);
    let tail_before = heap.old.last().map_or(0, |&b| ((heap.old_free - heap.region.addr(b)) / 8) as usize);
    let large_prefix = heap.large.len();
    let mut route = [R_NONE; 16];
    route[space::NURSERY as usize] = R_OLD;
    let workers = pool::run(workers, |team| {
        let actual = team.len();
        if actual > 1 {
            parallel::copy(heap, roots, route, selectors, remembered, team);
        } else {
            let mut c = Copier::<true>::new(heap, route, selectors);
            for &r in roots {
                *r = c.evacuate(*r);
            }
            for &obj in remembered {
                let o = obj as *mut Word;
                c.scan_object(o, *o);
            }
            c.scan();
            c.finish();
        }
        actual
    });
    let small: usize = heap.old.iter().enumerate().skip(old_prefix)
        .map(|(i, &b)| ((heap.old_end(i) - heap.region.addr(b)) / 8) as usize)
        .sum();
    let large: usize = heap.large[large_prefix..].iter().map(|&p| heap::total_words(heap.word(p, 0))).sum();
    let copied = small - tail_before + large;
    heap.last_minor_work = copied;
    heap.minor_collections += 1;
    if let Some(start) = start {
        eprintln!(
            "minor gc {}: promoted {} words, old {} of {} words, remembered {}, workers {}, elapsed_ns {}, nursery_words {}, nursery_used {}",
            heap.minor_collections,
            copied,
            heap.old_words(),
            heap.old_target,
            remembered.len(),
            workers,
            start.elapsed().as_nanos(),
            heap.nursery_words,
            used,
        );
    }
    copied
}

/// The state of a serial Cheney scan. Objects are copied into the current old block,
/// allocating a block when it fills.
struct Copier<'a, const MINOR: bool> {
    base: Word,
    bytes: Word,
    flags: *const AtomicU8,
    route: [u8; 16],
    nursery: Word,
    nursery_bytes: Word,
    old_free: Word,
    old_lim: Word,
    heap: &'a mut Heap,
    /// Large objects reached whose fields are not scanned yet.
    large_todo: Vec<Word>,
    /// Where the Cheney scan of the old blocks is: the index in `heap.old`, and the address
    /// (0: the start of that block).
    scan_at: (usize, Word),
    selectors: &'a SelectorTable,
}

impl<'a, const MINOR: bool> Copier<'a, MINOR> {
    fn new(
        heap: &'a mut Heap,
        route: [u8; 16],
        selectors: &'a SelectorTable,
    ) -> Self {
        let scan_at = if heap.old.is_empty() { (0, 0) } else { (heap.old.len() - 1, heap.old_free) };
        Copier {
            base: heap.region.base,
            bytes: heap.region.bytes,
            flags: heap.region.flags.as_ptr(),
            route,
            nursery: heap.nursery,
            nursery_bytes: (heap.nursery_max as Word) * 8,
            old_free: heap.old_free,
            old_lim: heap.old_lim,
            heap,
            large_todo: Vec::new(),
            scan_at,
            selectors,
        }
    }

    /// Hands the old generation's allocation state back to the heap.
    fn finish(self) {
        self.heap.old_free = self.old_free;
        self.heap.old_lim = self.old_lim;
    }

    /// Where the object at `v` goes (`R_*`).
    #[inline(always)]
    fn route(&self, v: Word) -> u8 {
        if MINOR {
            return if v.wrapping_sub(self.nursery) < self.nursery_bytes { R_OLD } else { R_NONE };
        }
        let off = v.wrapping_sub(self.base);
        if off < self.bytes {
            // SAFETY: the flags have one byte per block of the region, and `off` is inside it.
            self.route[(unsafe { (*self.flags.add((off >> heap::BLOCK_SHIFT) as usize)).load(Relaxed) } & 15) as usize]
        } else {
            R_NONE
        }
    }

    /// An object that stays where it is and has not been reached before: a large one is marked,
    /// and a pinned one marks its block.
    #[inline(always)]
    unsafe fn keep_in_place(&mut self, v: Word, r: u8) {
        if r == R_LARGE {
            self.mark_large(v);
        } else if r == R_PIN {
            self.pin(v);
        }
    }

    /// Copies the object `v` (if it is a pointer into the source space) into the destination,
    /// leaving a forwarding pointer in the source, and returns its new address. Anything else is
    /// unchanged. An indirection (an updated thunk) is replaced by what it points to.
    ///
    /// # Safety
    /// `v` is a valid pointer word; source objects lie wholly in their blocks.
    #[inline(always)]
    unsafe fn evacuate(&mut self, v: Word) -> Word {
        let r = self.route(v);
        if r > R_OLD {
            if r < R_NONE {
                self.keep_in_place(v, r);
            }
            return v;
        }
        let from = v as *mut Word;
        let h = *from;
        let k = heap::kind_of(h);
        if k == kind::FORWARD {
            return *from.add(1);
        }
        if k == kind::IND && *from.add(1) != v {
            return self.indirection(from);
        }
        if h == THUNK1_HDR && !self.selectors.is_empty() {
            if let Some(new_addr) = self.evacuate_selector(from) {
                return new_addr;
            }
        }
        self.copy_to(from, h)
    }

    #[inline(always)]
    unsafe fn copy_object(&mut self, from: *mut Word, h: Word) -> Word {
        let r = self.route(from as Word);
        assert!(r == R_OLD, "internal: copying a non-source object");
        self.copy_to(from, h)
    }

    #[inline(always)]
    unsafe fn copy_to(&mut self, from: *mut Word, h: Word) -> Word {
        let total = heap::total_words(h);
        let bytes = (total as Word) * 8;
        if total > heap::LARGE_WORDS {
            return self.copy_large(from, total);
        }
        if self.old_free + bytes > self.old_lim {
            self.next_block();
        }
        let at = self.old_free;
        self.old_free = at + bytes;
        let to = at as *mut Word;
        match total {
            2 => {
                *to = h;
                *to.add(1) = *from.add(1);
            }
            3 => {
                *to = h;
                *to.add(1) = *from.add(1);
                *to.add(2) = *from.add(2);
            }
            // Small objects are copied inline: a `memcpy` call costs more than the copy.
            4 => *(to as *mut [Word; 4]) = *(from as *const [Word; 4]),
            5 => *(to as *mut [Word; 5]) = *(from as *const [Word; 5]),
            6 => *(to as *mut [Word; 6]) = *(from as *const [Word; 6]),
            7 => *(to as *mut [Word; 7]) = *(from as *const [Word; 7]),
            8 => *(to as *mut [Word; 8]) = *(from as *const [Word; 8]),
            _ => std::ptr::copy_nonoverlapping(from, to, total),
        }
        *from = kind::FORWARD as Word;
        *from.add(1) = at;
        at
    }

    /// Starts a new old block for the copies.
    #[cold]
    #[inline(never)]
    fn next_block(&mut self) {
        self.heap.old_free = self.old_free;
        self.heap.new_old_block();
        self.old_free = self.heap.old_free;
        self.old_lim = self.heap.old_lim;
    }

    /// A large object (found in a young space) is copied into a block group of its own, where it
    /// stays from now on.
    #[cold]
    #[inline(never)]
    unsafe fn copy_large(&mut self, from: *mut Word, total: usize) -> Word {
        let (p, n) = self.heap.large_group(total, space::LARGE);
        std::ptr::copy_nonoverlapping(from, p as *mut Word, total);
        self.heap.large.push(p);
        self.heap.large_blocks += n;
        self.large_todo.push(p);
        *from = kind::FORWARD as Word;
        *from.add(1) = p;
        p
    }

    /// Marks the large object at `v` (not reached before in this collection): it joins the old
    /// generation's large objects, and its fields are to be scanned.
    #[cold]
    #[inline(never)]
    fn mark_large(&mut self, v: Word) {
        let b = self.heap.region.block_of(v).expect("large object");
        // (A large object starts in the first block of its group, at its start but for the
        // alignment of a pinned one.)
        let n = self.heap.region.used[b as usize];
        self.heap.region.set_flags(b, n, space::LARGE);
        self.heap.large.push(v);
        self.heap.large_blocks += n as usize;
        self.large_todo.push(v);
    }

    /// Evacuates the pointer fields of the object at `obj`.
    #[inline(always)]
    unsafe fn scan_object(&mut self, obj: *mut Word, h: Word) {
        let (first, count) = heap::pointer_fields(h);
        for i in first..first + count {
            let f = obj.add(i);
            *f = self.evacuate(*f);
        }
    }

    /// Cheney scan of the copies in allocation order and of the large objects reached.
    unsafe fn scan(&mut self) {
        loop {
            loop {
                let (i, mut p) = self.scan_at;
                if i >= self.heap.old.len() {
                    break;
                }
                if p == 0 {
                    p = self.heap.region.addr(self.heap.old[i]);
                }
                loop {
                    let end = if i + 1 == self.heap.old.len() {
                        self.old_free
                    } else {
                        self.heap.old_end(i)
                    };
                    if p >= end {
                        break;
                    }
                    let obj = p as *mut Word;
                    let h = *obj;
                    self.scan_object(obj, h);
                    p += (heap::total_words(h) as Word) * 8;
                }
                if i + 1 == self.heap.old.len() {
                    self.scan_at = (i, p);
                    break;
                }
                self.scan_at = (i + 1, 0);
            }
            if self.large_todo.is_empty() {
                break;
            }
            while let Some(p) = self.large_todo.pop() {
                let obj = p as *mut Word;
                self.scan_object(obj, *obj);
            }
        }
    }

    /// Short-circuits a chain of selector thunks (bounded depth, cycle-safe) when each thunk's
    /// captured scrutinee is already a matching `CON`. Returns `Some(new_addr)` if `from` was
    /// resolved and forwarded, or `None` to fall back to copying `from` normally.
    ///
    /// # Safety
    /// As for `evacuate`.
    #[inline(never)]
    unsafe fn evacuate_selector(&mut self, from: *mut Word) -> Option<Word> {
        let mut cur_ptr = from;
        let mut steps = 0u32;
        for _ in 0..16 {
            let code = *cur_ptr.add(1);
            let Some((con_id, field_word)) = self.selectors.get(code) else {
                break;
            };
            // Follow IND / FORWARD chains on the captured scrutinee pointer.
            let mut scrut = *cur_ptr.add(2);
            let mut matched: Option<Word> = None;
            for _ in 0..8 {
                if scrut == 0 {
                    break;
                }
                let sp = scrut as *const Word;
                let sh = *sp;
                let sk = heap::kind_of(sh);
                if sk == kind::FORWARD || (sk == kind::IND && *sp.add(1) != scrut) {
                    scrut = *sp.add(1);
                    continue;
                }
                if sk == kind::CON
                    && heap::aux_of(sh) == con_id
                    && field_word >= 1
                    && field_word <= heap::size_of(sh)
                {
                    matched = Some(*sp.add(field_word as usize));
                }
                break;
            }
            let Some(mut target) = matched else {
                break;
            };
            steps += 1;
            // Follow IND / FORWARD on the selected field (bounded to prevent IND cycles).
            let mut ind_ok = false;
            for _ in 0..8 {
                let r = self.route(target);
                if r > R_OLD {
                    self.keep_in_place(target, r);
                    *from = kind::FORWARD as Word;
                    *from.add(1) = target;
                    return Some(target);
                }
                let next_ptr = target as *mut Word;
                if next_ptr == from {
                    // Direct or indirect cycle back to `from`: preserve the thunk for blackholing.
                    return None;
                }
                let nh = *next_ptr;
                let nk = heap::kind_of(nh);
                if nk == kind::FORWARD {
                    let new_addr = *next_ptr.add(1);
                    *from = kind::FORWARD as Word;
                    *from.add(1) = new_addr;
                    return Some(new_addr);
                }
                if nk == kind::IND && *next_ptr.add(1) != target {
                    target = *next_ptr.add(1);
                    continue;
                }
                if nh == THUNK1_HDR {
                    cur_ptr = next_ptr;
                    ind_ok = true;
                    break;
                }
                let new_addr = self.copy_object(next_ptr, nh);
                *from = kind::FORWARD as Word;
                *from.add(1) = new_addr;
                return Some(new_addr);
            }
            if !ind_ok {
                return None;
            }
        }
        // Only forward if we resolved at least one selector and stopped cleanly (not at depth 16).
        if steps > 0 && steps < 16 && cur_ptr != from {
            let new_addr = self.copy_object(cur_ptr, *cur_ptr);
            *from = kind::FORWARD as Word;
            *from.add(1) = new_addr;
            return Some(new_addr);
        }
        None
    }

    /// A pinned object stays where it is (it holds no pointers): its block is marked live.
    #[cold]
    #[inline(never)]
    fn pin(&mut self, v: Word) {
        let b = self.heap.region.block_of(v).expect("pinned object");
        self.heap.region.set_flags(b, 1, space::PINNED);
    }

    /// An indirection at `from`: what it points to is evacuated, and it forwards there.
    ///
    /// # Safety
    /// As for `evacuate`.
    #[inline(never)]
    unsafe fn indirection(&mut self, from: *mut Word) -> Word {
        let new_addr = self.evacuate(*from.add(1));
        *from = kind::FORWARD as Word;
        *from.add(1) = new_addr;
        new_addr
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A cons cell list of `n` cells holding INT boxes, rooted at the head.
    fn build_list(heap: &mut Heap, n: usize) -> Word {
        let mut tail: Word = 0;
        for i in 0..n {
            let int = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
            heap.set_word(int, 1, i as Word);
            let cell = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
            heap.set_word(cell, 1, int);
            heap.set_word(cell, 2, tail);
            tail = cell;
        }
        tail
    }

    fn sum_list(heap: &Heap, mut p: Word) -> u64 {
        let mut total = 0;
        while p != 0 {
            let int = heap.word(p, 1);
            total += heap.word(int, 1);
            p = heap.word(p, 2);
        }
        total
    }

    #[test]
    fn collection_keeps_reachable_data_and_drops_garbage() {
        let mut heap = Heap::new(4096);
        let mut root = build_list(&mut heap, 50);
        // Garbage: a list nobody references.
        let _garbage = build_list(&mut heap, 500);
        let before = heap.old_live_words();
        let mut roots = [root];
        collect(&mut heap, &mut roots, 0);
        root = roots[0];
        assert_eq!(heap.old_live_words(), 50 * 5, "garbage was not reclaimed");
        assert!(before > 500 * 5);
        assert_eq!(sum_list(&heap, root), (0..50u64).sum());
        assert_eq!(heap.collections, 1);
    }

    /// Allocates a 2-field CON in the nursery at word `*at`.
    fn con_in(heap: &Heap, at: &mut usize, a: Word, b: Word) -> Word {
        let p = heap.nursery + (*at as Word) * 8;
        heap.set_word(p, 0, heap::header(kind::CON, 2, 1));
        heap.set_word(p, 1, a);
        heap.set_word(p, 2, b);
        *at += 3;
        p
    }

    #[test]
    fn minor_collection_promotes_roots_and_remembered_targets_once() {
        let mut heap = Heap::new(4096);
        heap.set_nursery(256, 256);
        // An old REF that points to a young cell (it was remembered by the write barrier).
        let old_ref = heap.try_alloc(2, heap::header(kind::REF, 1, 0)).unwrap();
        let mut at = 0;
        let leaf = con_in(&heap, &mut at, 0, 0);
        let kept = con_in(&heap, &mut at, leaf, 0);
        let rooted = con_in(&heap, &mut at, 0, 0);
        let _garbage = con_in(&heap, &mut at, 0, 0);
        heap.set_word(old_ref, 1, kept);
        let mut roots = [rooted];
        let promoted = unsafe { collect_minor(&mut heap, at, &slots_of(&mut roots), &[old_ref], &SelectorTable::default()) };
        let kept2 = heap.word(old_ref, 1);
        assert!(heap.contains(kept2) && heap.contains(heap.word(kept2, 1)));
        assert!(heap.contains(roots[0]));
        assert_eq!(promoted, 9, "three live cells, no garbage");

        let previous = roots;
        let promoted = unsafe { collect_minor(&mut heap, 0, &slots_of(&mut roots), &[], &SelectorTable::default()) };
        assert_eq!(promoted, 0);
        assert_eq!(roots, previous, "old objects stay in place during a minor collection");
    }

    #[test]
    fn promotion_fills_block_after_block_and_updates_old_references() {
        let mut heap = Heap::new(1 << 20);
        let cells = 3 * heap::BLOCK_WORDS / 3 + 100;
        heap.set_nursery(4 * cells, 4 * cells);
        // A list of `cells` cells in the nursery, rooted at its head: promoted directly, over
        // more than three blocks.
        let mut at = 0;
        let mut tail = 0;
        for i in 0..cells {
            tail = con_in(&heap, &mut at, i as Word, tail);
        }
        // An old object (remembered, though it points to nothing young yet).
        let old_ref = heap.try_alloc(2, heap::header(kind::REF, 1, 0)).unwrap();
        let mut roots = [tail];
        let promoted = unsafe { collect_minor(&mut heap, at, &slots_of(&mut roots), &[old_ref], &SelectorTable::default()) };
        assert_eq!(promoted, 3 * cells);
        assert!(heap.old.len() >= 4, "{} blocks", heap.old.len());
        let (mut p, mut n) = (roots[0], cells);
        while p != 0 {
            assert!(heap.contains(p));
            n -= 1;
            assert_eq!(heap.word(p, 1), n as Word);
            p = heap.word(p, 2);
        }
        assert_eq!(n, 0);
        // An old object and a new root share a young cell. They both point to its single copy.
        let mut at = 0;
        let young = con_in(&heap, &mut at, 7, 0);
        let rooted = con_in(&heap, &mut at, young, 0);
        heap.set_word(old_ref, 1, young);
        let mut roots = [rooted];
        let promoted = unsafe { collect_minor(&mut heap, at, &slots_of(&mut roots), &[old_ref], &SelectorTable::default()) };
        assert_eq!(promoted, 6);
        assert!(heap.contains(heap.word(old_ref, 1)));
        assert!(heap.contains(roots[0]));
        assert_eq!(heap.word(roots[0], 1), heap.word(old_ref, 1));
        let mut seen = 0;
        heap.for_each_old(|_, _| seen += 1);
        assert_eq!(seen, cells + 3);
    }

    #[test]
    fn large_objects_stay_in_place_and_are_freed_when_unreachable() {
        let mut heap = Heap::new(4096);
        heap.set_nursery(1024, 1024);
        let n = 3 * heap::BLOCK_WORDS;
        let int = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(int, 1, 5);
        // An old large array holding the INT in every slot, and a garbage one.
        let arr = heap.try_alloc(1 + n, heap::header(kind::ARRAY, n as u32, 0)).unwrap();
        for i in 0..n {
            heap.set_word(arr, 1 + i, int);
        }
        let dead = heap.try_alloc(1 + n, heap::header(kind::ARRAY, n as u32, 0)).unwrap();
        for i in 0..n {
            heap.set_word(dead, 1 + i, 0);
        }
        let free = heap.region.free_blocks;
        let mut roots = [arr];
        collect(&mut heap, &mut roots, 0);
        assert_eq!(roots[0], arr, "not moved");
        let int2 = heap.word(arr, 1);
        assert_ne!(int2, int);
        assert!((1..=n).all(|i| heap.word(arr, i) == int2) && heap.word(int2, 1) == 5);
        assert_eq!(heap.large, vec![arr]);
        assert_eq!(heap.region.flag(dead), heap::space::FREE);
        assert!(heap.region.free_blocks >= free + 4, "the garbage array's blocks are free");
        // A new large object is old at once, and remembered (as `Machine::alloc_object` does): a
        // minor collection scans it, promoting what it holds, and never frees it, even when it is
        // unreachable or reachable only from old objects the write barrier did not record (it
        // is not in the nursery).
        let mut at = 0;
        let cell = con_in(&heap, &mut at, 0, 0);
        let rooted = con_in(&heap, &mut at, 0, 0);
        let young = heap.alloc_large(1 + n, heap::header(kind::ARRAY, n as u32, 0));
        for i in 0..n {
            heap.set_word(young, 1 + i, cell);
        }
        heap.set_word(young, n, rooted);
        let lost = heap.alloc_large(1 + n, heap::header(kind::ARRAY, n as u32, 0));
        for i in 0..n {
            heap.set_word(lost, 1 + i, 0);
        }
        // An old REF pointing at it: storing a non-nursery value records nothing.
        let old_ref = heap.try_alloc(2, heap::header(kind::REF, 1, 0)).unwrap();
        heap.set_word(old_ref, 1, young);
        let mut roots = [rooted];
        let promoted = unsafe { collect_minor(&mut heap, at, &slots_of(&mut roots), &[young, lost], &SelectorTable::default()) };
        assert_eq!(promoted, 6);
        assert_eq!(heap.word(old_ref, 1), young);
        assert_eq!(heap.region.flag(young), heap::space::LARGE);
        assert_eq!(heap.region.flag(lost), heap::space::LARGE, "only a major collection frees it");
        let cell2 = heap.word(young, 1);
        assert!(heap.contains(cell2), "the referent was promoted");
        assert!((1..n).all(|i| heap.word(young, i) == cell2));
        assert_eq!(heap.word(young, n), roots[0]);
        assert!(heap.contains(roots[0]));
        // More minor collections leave it alone.
        for _ in 0..3 {
            unsafe { collect_minor(&mut heap, 0, &[], &[], &SelectorTable::default()) };
            assert_eq!(heap.region.flag(young), heap::space::LARGE);
        }
        assert_eq!(heap.large.len(), 3);
        // A major collection frees the unreachable one, and keeps the one the REF holds.
        let mut r = [old_ref, arr];
        collect(&mut heap, &mut r, 0);
        assert_eq!(heap.region.flag(lost), heap::space::FREE);
        assert_eq!(heap.word(r[0], 1), young);
        assert_eq!(heap.large.len(), 2);
        let young_root = heap.word(young, n);
        // A large object in the nursery is copied into a group of its own once.
        let small = heap::LARGE_WORDS + 10;
        let nb = heap.nursery;
        heap.set_word(nb, 0, heap::header(kind::ARRAY, (small - 1) as u32, 0));
        for i in 1..small {
            heap.set_word(nb, i, 0);
        }
        let mut roots = [nb, young, young_root, arr];
        collect(&mut heap, &mut roots, 0);
        assert!(heap.contains(roots[2]) && heap.word(roots[1], n) == roots[2]);
        assert_eq!(heap.region.flag(roots[0]), heap::space::LARGE);
        assert_eq!((roots[1], roots[3]), (young, arr), "large objects stay put");
        assert_eq!(heap.large.len(), 3);
        assert_eq!(heap.word(heap.word(roots[1], 1), 0), heap::header(kind::CON, 2, 1));
    }

    #[test]
    fn sharing_and_cycles_survive() {
        let mut heap = Heap::new(256);
        // A REF that points to itself.
        let r = heap.try_alloc(2, heap::header(kind::REF, 1, 0)).unwrap();
        heap.set_word(r, 1, r);
        let mut roots = [r];
        collect(&mut heap, &mut roots, 0);
        let r2 = roots[0];
        assert_eq!(heap.word(r2, 1), r2);
    }

    #[test]
    fn pinned_objects_stay_put_and_their_blocks_are_freed_when_nothing_in_them_is_reached() {
        let mut heap = Heap::new(4096);
        heap.set_nursery(1024, 1024);
        let bytes = |words: u32| heap::header(kind::BYTES, words, 8 * words);
        // Two blocks' worth of small pinned arrays, aligned variously.
        let mut ps = Vec::new();
        for i in 0..400 {
            let align = [16, 64, 256, 4096][i % 4];
            let p = heap.alloc_pinned(1 + 20, align, bytes(20), true);
            assert_eq!((p + 8) % align as Word, 0, "data aligned to {align}");
            assert!(heap.is_pinned(p) && !heap.contains(p));
            for w in 1..=20 {
                assert_eq!(heap.word(p, w), 0, "zeroed");
            }
            heap.set_word(p, 1, i as Word);
            ps.push(p);
        }
        let blocks = heap.pinned_blocks.clone();
        assert!(blocks.len() >= 3, "{} blocks", blocks.len());
        // Large pinned arrays: a large object, aligned (even beyond a block).
        let big = heap.alloc_pinned(1 + 5000, 16, bytes(5000), true);
        let huge = heap.alloc_pinned(1 + 100, 1 << 16, bytes(100), true);
        assert_eq!((big + 8) % 16, 0);
        assert_eq!((huge + 8) % (1 << 16), 0);
        assert_eq!(heap.region.flag(big), heap::space::LARGE);
        assert!(heap.is_pinned(huge));
        // Old objects refer to one array in the first block and one in the last; minor
        // collections leave everything alone.
        let first = ps[0];
        let last = *ps.last().unwrap();
        let holder = heap.try_alloc(4, heap::header(kind::CON, 3, 0)).unwrap();
        heap.set_word(holder, 1, first);
        heap.set_word(holder, 2, last);
        heap.set_word(holder, 3, huge);
        for _ in 0..2 {
            unsafe { collect_minor(&mut heap, 0, &[], &[], &SelectorTable::default()) };
        }
        assert_eq!(heap.pinned_blocks, blocks);
        let mut roots = [holder];
        collect(&mut heap, &mut roots, 0);
        let holder = roots[0];
        assert_eq!((heap.word(holder, 1), heap.word(holder, 2), heap.word(holder, 3)), (first, last, huge), "not moved");
        assert_eq!(heap.word(first, 1), 0);
        assert_eq!(heap.word(last, 1), 399);
        let kept: Vec<u32> = [first, last].iter().map(|&p| heap.region.block_of(p).unwrap()).collect();
        assert_eq!(heap.pinned_blocks, kept, "only the blocks with a live object are kept");
        for b in &blocks {
            if !kept.contains(b) {
                assert_eq!(heap.region.block_flag(*b), heap::space::FREE);
            }
        }
        assert_eq!(heap.region.flag(big), heap::space::FREE, "the unreached large one is freed");
        assert_eq!(heap.region.flag(huge), heap::space::LARGE);
        // Allocation goes on in the block being filled (kept: it holds `last`).
        let next = heap.alloc_pinned(3, 16, bytes(2), true);
        assert_eq!(heap.region.block_of(next), heap.region.block_of(last));
        // Nothing reached: every pinned block goes, and a new one is started.
        let mut none: [Word; 0] = [];
        collect(&mut heap, &mut none, 0);
        assert!(heap.pinned_blocks.is_empty() && heap.large.is_empty());
        let again = heap.alloc_pinned(3, 16, bytes(2), true);
        assert!(heap.is_pinned(again) && heap.pinned_blocks.len() == 1);
    }

    #[test]
    fn aligned_pinned_arrays_keep_only_their_blocks_and_say_whether_they_are_pinned() {
        let mut heap = Heap::new(4096);
        heap.set_nursery(1024, 1024);
        let bytes = |words: u32| heap::header(kind::BYTES, words, 8 * words);
        // A one-word array aligned to 1 MB: a group of 33 blocks is taken, 1 or 2 kept.
        let before = heap.region.free_blocks;
        let a = heap.alloc_pinned(2, 1 << 20, bytes(1), true);
        assert_eq!((a + 8) % (1 << 20), 0);
        let b = heap.region.block_of(a).unwrap();
        let kept = heap.region.used[b as usize] as usize;
        assert!(kept <= 2, "{kept} blocks kept");
        assert_eq!(heap.large_blocks, kept);
        assert!(heap.region.free_blocks + kept >= before, "the rest of the group went back");
        assert!(heap.pinned_since_gc >= 1 << 20, "the trigger counts the alignment asked for");
        // Pinned or not, as asked (the large ones and the ones in blocks).
        let u = heap.alloc_pinned(1 + 500, 16, bytes(500), false);
        let s = heap.alloc_pinned(1 + 4, 16, bytes(4), true);
        let lu = heap.alloc_pinned(1 + 2000, 16, bytes(2000), false);
        assert!(heap.is_pinned(a) && heap.is_pinned(s));
        assert!(!heap.is_pinned(u) && !heap.is_pinned(lu));
        assert_ne!(heap.region.block_of(u), heap.region.block_of(s), "pinned and unpinned ones fill different blocks");
        let ordinary = heap.try_alloc(1 + 2000, heap::header(kind::ARRAY, 2000, 0)).unwrap();
        assert!(!heap.is_pinned(ordinary), "a large object is not pinned");
        // They keep saying so after a major collection, and the walk of the old generation
        // finds the ones in blocks as well as the large ones.
        let mut roots = [a, u, s, lu, ordinary];
        collect(&mut heap, &mut roots, 0);
        assert_eq!(roots, [a, u, s, lu, ordinary], "nothing moved");
        assert!(heap.is_pinned(a) && heap.is_pinned(s) && !heap.is_pinned(u) && !heap.is_pinned(lu));
        let mut seen = Vec::new();
        heap.for_each_old(|p, _| seen.push(p));
        assert!([a, u, s, lu, ordinary].iter().all(|p| seen.contains(p)));
        // Freed blocks forget that they held pinned objects.
        let mut none: [Word; 0] = [];
        collect(&mut heap, &mut none, 0);
        assert!(heap.region.pin.iter().take(heap.region.touched_blocks()).all(|&x| x == 0));
    }

    #[test]
    fn parallel_major_preserves_sharing_and_reuses_the_team() {
        let mut heap = Heap::new(256);
        heap.set_nursery(64, 64);
        let depth = 6000;
        let tail = build_list(&mut heap, depth);
        let pinned = heap.alloc_pinned(3, 64, heap::header(kind::BYTES, 2, 16), true);
        let dead_pinned = heap.alloc_pinned(512, 32768, heap::header(kind::BYTES, 511, 4088), true);
        heap.set_word(pinned, 1, 77);
        let mut at = 0;
        let cycle = con_in(&heap, &mut at, tail, 0);
        heap.set_word(cycle, 2, cycle);
        let old_large = heap.alloc_large(8193, heap::header(kind::ARRAY, 8192, 0));
        let mut roots: Vec<_> = (0..64)
            .map(|_| build_list(&mut heap, 500))
            .collect();
        for i in 1..8193 {
            heap.set_word(old_large, i, [cycle, pinned, old_large][i % 3]);
        }
        for root in &mut roots {
            let obj = heap.try_alloc(3, heap::header(kind::CON, 2, 0)).unwrap();
            heap.set_word(obj, 1, *root);
            heap.set_word(obj, 2, old_large);
            *root = obj;
        }
        roots.push(old_large);
        for workers in [8, 2, 8, 4] {
            let mut slots = slots_of(&mut roots);
            // A root slot can be repeated across worker batches.
            slots.extend_from_within(..);
            unsafe { collect_major(&mut heap, &slots, 0, &SelectorTable::default(), workers) };
            assert_eq!(roots[64], old_large);
            assert_eq!(heap.word(pinned, 1), 77);
            assert_eq!(heap.word(old_large, 2), old_large);
            assert_eq!(heap.word(old_large, 1), pinned);
            let shared = heap.word(old_large, 6);
            assert_eq!(heap.word(shared, 2), shared);
            assert_eq!(sum_list(&heap, heap.word(shared, 1)), (0..depth as Word).sum());
            for i in 1..8193 {
                assert_eq!(heap.word(old_large, i), [shared, pinned, old_large][i % 3]);
            }
            for &root in &roots[..64] {
                assert_eq!(heap.word(root, 2), old_large);
                assert_eq!(sum_list(&heap, heap.word(root, 1)), (0..500).sum());
            }
            let mut small = 0;
            heap.for_each_old(|p, h| {
                if heap.region.flag(p) == space::OLD {
                    small += heap::total_words(h);
                }
            });
            assert_eq!(small, (depth + 64 * 500) * 5 + 65 * 3);
            assert_eq!(heap.large.len(), 1);
            assert_eq!(heap.pinned_blocks.len(), 1);
        }
        assert!(!heap.is_pinned(dead_pinned));
    }

    #[test]
    fn parallel_minor_promotes_shared_roots_and_deduplicates_remembered_objects() {
        let mut heap = Heap::new(256);
        heap.set_nursery(64, 64);
        let old = heap.alloc_large(2049, heap::header(kind::ARRAY, 2048, 0));
        let mut at = 0;
        let shared = con_in(&heap, &mut at, 7, 0);
        heap.set_word(shared, 2, shared);
        for i in 1..2049 {
            heap.set_word(old, i, shared);
        }
        let mut roots = vec![shared; 128];
        roots.extend((0..16).map(|i| con_in(&heap, &mut at, i, shared)));
        let selectors = SelectorTable::default();
        let copied = unsafe {
            collect_minor_with_workers(&mut heap, at, &slots_of(&mut roots), &[old; 32], &selectors, 8)
        };
        assert_eq!(copied, 17 * 3);
        let shared = roots[0];
        assert_eq!(heap.word(shared, 2), shared);
        assert!(roots[..128].iter().all(|&root| root == shared));
        assert!((1..2049).all(|i| heap.word(old, i) == shared));

        let previous = roots.clone();
        let copied = unsafe {
            collect_minor_with_workers(&mut heap, 0, &slots_of(&mut roots), &[], &selectors, 8)
        };
        assert_eq!(copied, 0);
        assert_eq!(roots, previous);
        assert!(heap.contains(roots[0]));
        assert!((1..2049).all(|i| heap.word(old, i) == roots[0]));
        for (i, &cell) in roots[128..].iter().enumerate() {
            assert!(heap.contains(cell));
            assert_eq!(heap.word(cell, 1), i as Word);
            assert_eq!(heap.word(cell, 2), roots[0]);
        }
    }

    #[test]
    fn selector_keeps_field_identity_after_scrutinee_is_forwarded() {
        let code = 0x1234_5678;
        let table = SelectorTable::new(&[(code, 1, 1)]);
        for workers in [1, 2, 8] {
            let mut heap = Heap::new(256);
            let mut roots = Vec::new();
            for i in 0..2048 {
                let value = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
                heap.set_word(value, 1, i);
                let pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
                heap.set_word(pair, 1, value);
                heap.set_word(pair, 2, 0);
                let selector = heap.try_alloc(3, THUNK1_HDR).unwrap();
                heap.set_word(selector, 1, code);
                heap.set_word(selector, 2, pair);
                // All worker batches start at a triple boundary. Each scrutinee is
                // already forwarded when the worker reaches its selector.
                roots.extend([pair, selector, value]);
            }
            let mut roots = roots.repeat(8);
            unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, workers) };
            for (i, slots) in roots.chunks_exact(3).enumerate() {
                let [pair, selector, value] = [slots[0], slots[1], slots[2]];
                assert_eq!(selector, value, "{workers} workers, selector {i}");
                assert_eq!(heap.word(pair, 1), value);
                assert_eq!(heap.word(value, 1), (i % 2048) as Word);
            }
        }
    }

    #[test]
    fn competing_selectors_keep_the_identity_of_an_ordinary_thunk_field() {
        let code = 0x1234_5678;
        let ordinary_code = 0x8765_4321;
        let table = SelectorTable::new(&[(code, 1, 1)]);
        for workers in [1, 2, 8] {
            for _ in 0..24 {
                let mut heap = Heap::new(256);
                let mut batch = Vec::new();
                for (fields, field_first) in [(2, false), (2048, true)] {
                    let value = heap.try_alloc(3, THUNK1_HDR).unwrap();
                    heap.set_word(value, 1, ordinary_code);
                    heap.set_word(value, 2, 0);
                    let pair = heap.try_alloc(fields + 1, heap::header(kind::CON, fields as u32, 1)).unwrap();
                    heap.set_word(pair, 1, value);
                    for i in 2..=fields {
                        heap.set_word(pair, i, 0);
                    }
                    let group = batch.len();
                    for _ in 0..128 {
                        let selector = heap.try_alloc(3, THUNK1_HDR).unwrap();
                        heap.set_word(selector, 1, code);
                        heap.set_word(selector, 2, pair);
                        batch.extend([selector, pair, value]);
                    }
                    if field_first {
                        batch[group..].rotate_right(1);
                    }
                }
                // Workers start on the same batch, racing to reach the same selectors as
                // well as distinct selectors over each shared constructor and field.
                let mut roots = batch.repeat(workers);
                unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, workers) };
                for batch in roots.chunks_exact(2 * 128 * 3) {
                    for slots in batch[..128 * 3].chunks_exact(3) {
                        assert_eq!(slots[0], slots[2], "{workers} workers, selector visited first");
                        assert_eq!(heap.word(slots[1], 1), slots[2]);
                        assert_eq!(heap.word(slots[2], 1), ordinary_code);
                    }
                    for slots in batch[128 * 3..].chunks_exact(3) {
                        assert_eq!(slots[1], slots[0], "{workers} workers, field visited first");
                        assert_eq!(heap.word(slots[2], 1), slots[0]);
                        assert_eq!(heap.word(slots[0], 1), ordinary_code);
                    }
                }
            }
        }
    }

    #[test]
    fn selector_terminal_identity_matches_serial_gc() {
        fn collect_chain(depth: usize, self_indirection: bool, target_first: bool, workers: usize) -> bool {
            let mut heap = Heap::new(256);
            let con = heap::header(kind::CON, 1, 1);
            let header = if self_indirection { heap::header(kind::IND, 1, 0) } else { con };
            let target = heap.try_alloc(2, header).unwrap();
            heap.set_word(target, 1, if self_indirection { target } else { 0 });
            let code = 0x1234_5678;
            let table = SelectorTable::new(&[(code, 1, 1)]);
            let mut selector = target;
            for _ in 0..depth {
                let pair = heap.try_alloc(2, con).unwrap();
                heap.set_word(pair, 1, selector);
                selector = heap.try_alloc(3, THUNK1_HDR).unwrap();
                heap.set_word(selector, 1, code);
                heap.set_word(selector, 2, pair);
            }
            let mut roots = if target_first { [target, selector] } else { [selector, target] };
            // Repeated batches give each worker both roots.
            let slots = slots_of(&mut roots).repeat(8);
            unsafe { collect_major(&mut heap, &slots, 0, &table, workers) };
            if self_indirection {
                let moved = roots[usize::from(!target_first)];
                assert_eq!(heap.word(moved, 1), moved);
            }
            roots[0] == roots[1]
        }

        for (depth, self_indirection, target_first, expected) in [
            (15, false, false, true),
            (16, false, false, true),
            (17, false, false, false),
            (1, true, false, true),
            (1, true, true, true),
        ] {
            let serial = collect_chain(depth, self_indirection, target_first, 1);
            assert_eq!(serial, expected, "serial selector chain of length {depth}");
            assert_eq!(collect_chain(depth, self_indirection, target_first, 8), serial,
                "parallel selector chain of length {depth}");
        }
    }

    #[test]
    fn parallel_major_resolves_selectors_and_preserves_cycles() {
        let mut heap = Heap::new(256);
        let value = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(value, 1, 31);
        let pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        let dead = build_list(&mut heap, 500);
        heap.set_word(pair, 1, value);
        heap.set_word(pair, 2, dead);
        let code = 0x1234_5678;
        let selector = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(selector, 1, code);
        heap.set_word(selector, 2, pair);
        let cycle = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
        let cycle2 = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
        heap.set_word(cycle, 1, cycle2);
        heap.set_word(cycle2, 1, cycle);
        let mut roots = [selector, value, cycle, cycle2].repeat(128);
        let table = SelectorTable::new(&[(code, 1, 1)]);
        unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, 8) };
        assert_eq!(heap.word(roots[0], 1), 31);
        for chunk in roots.chunks_exact(4) {
            assert_eq!(chunk[0], roots[0]);
            assert_eq!(chunk[1], roots[0]);
            assert_eq!(heap::kind_of(heap.word(chunk[2], 0)), kind::IND);
            assert_eq!(heap::kind_of(heap.word(chunk[3], 0)), kind::IND);
        }
        assert!(heap.old_live_words() <= 6, "dead selector fields were collected");
    }

    #[test]
    fn many_blocks_are_copied_and_the_old_ones_freed() {
        let mut heap = Heap::new(64);
        let root = build_list(&mut heap, 20 * heap::BLOCK_WORDS / 5);
        let _garbage = build_list(&mut heap, 20 * heap::BLOCK_WORDS / 5);
        let blocks = heap.old.len();
        assert!(blocks >= 40);
        let mut roots = [root];
        collect(&mut heap, &mut roots, 1000);
        assert!(heap.old.len() <= blocks / 2 + 1, "{} blocks", heap.old.len());
        assert_eq!(heap.old_target, 3 * heap.old_live_words());
        assert_eq!(sum_list(&heap, roots[0]), (0..(20 * heap::BLOCK_WORDS / 5) as u64).sum());
        assert!(heap.region.free_blocks >= blocks / 2);
        // Again: the freed blocks are reused.
        let touched = heap.region.touched_blocks();
        collect(&mut heap, &mut roots, 0);
        assert_eq!(heap.region.touched_blocks(), touched);
        assert_eq!(sum_list(&heap, roots[0]), (0..(20 * heap::BLOCK_WORDS / 5) as u64).sum());
    }

    #[test]
    fn indirections_are_shortened_and_shared_objects_copied_once() {
        let mut heap = Heap::new(4096);
        let int = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(int, 1, 42);
        // A chain of three indirections to the INT, and one that points to itself.
        let mut ind = int;
        for _ in 0..3 {
            let i = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
            heap.set_word(i, 1, ind);
            ind = i;
        }
        let selfish = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
        heap.set_word(selfish, 1, selfish);
        // A pair holding the chain twice, and the INT also as a root of its own.
        let pair = heap.try_alloc(3, heap::header(kind::CON, 2, 0)).unwrap();
        heap.set_word(pair, 1, ind);
        heap.set_word(pair, 2, ind);
        let mut roots = [pair, int, selfish, ind];
        collect(&mut heap, &mut roots, 0);
        let (pair, int, selfish, ind) = (roots[0], roots[1], roots[2], roots[3]);
        assert_eq!(ind, int, "an indirection root goes straight to its value");
        assert_eq!(heap.word(pair, 1), int);
        assert_eq!(heap.word(pair, 2), int);
        assert_eq!(heap.word(int, 1), 42);
        assert_eq!(heap.word(selfish, 1), selfish);
        // The pair, the INT and the self-indirection: 7 words, nothing copied twice.
        assert_eq!(heap.old_live_words(), 7);
    }

    #[test]
    fn selector_thunk_short_circuits_and_drops_dead_pair_half() {
        let mut heap = Heap::new(4096);
        let kept = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(kept, 1, 99);
        let dead_list = build_list(&mut heap, 200);
        // Pair (kept, dead_list) with con_id = 1.
        let pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        heap.set_word(pair, 1, kept);
        heap.set_word(pair, 2, dead_list);
        // Two chained selector thunks: outer selects field 1 of inner_pair, inner_pair selects field 1 of outer_pair.
        let outer_pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        heap.set_word(outer_pair, 1, pair);
        heap.set_word(outer_pair, 2, dead_list);
        let sel_code: Word = 0x1000_0000;
        let inner_sel = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(inner_sel, 1, sel_code);
        heap.set_word(inner_sel, 2, outer_pair);
        let outer_sel = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(outer_sel, 1, sel_code);
        heap.set_word(outer_sel, 2, inner_sel);

        let table = SelectorTable::new(&[(sel_code, 1, 1)]);
        // Wait: outer_sel captures inner_sel (a THUNK, not a CON yet), so let's test direct selector
        // on `pair` (resolved in 1 step) and chained `sel2 -> sel1 -> kept` where `pair` holds `sel1`.
        let sel1 = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(sel1, 1, sel_code);
        heap.set_word(sel1, 2, pair);
        let pair2 = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        heap.set_word(pair2, 1, sel1);
        heap.set_word(pair2, 2, dead_list);
        let sel2 = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(sel2, 1, sel_code);
        heap.set_word(sel2, 2, pair2);

        let _ = outer_sel;
        let mut roots = [sel2];
        unsafe { collect_with_selectors(&mut heap, &slots_of(&mut roots), 0, 0, &table) };
        let r = roots[0];
        assert_eq!(heap::kind_of(heap.word(r, 0)), kind::INT);
        assert_eq!(heap.word(r, 1), 99);
        // Only the 2-word INT remains live: both pairs, both selector thunks, and the 200-element list were reclaimed!
        assert_eq!(heap.old_live_words(), 2);
    }

    #[test]
    fn selector_thunk_cycles_and_mismatched_cons_are_preserved() {
        let mut heap = Heap::new(4096);
        let sel_code: Word = 0x2000_0000;
        // Self-cycle: `a = fst (a, 1)`.
        let one = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(one, 1, 1);
        let cyc_pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        let cyc_sel = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(cyc_sel, 1, sel_code);
        heap.set_word(cyc_sel, 2, cyc_pair);
        heap.set_word(cyc_pair, 1, cyc_sel);
        heap.set_word(cyc_pair, 2, one);
        // Constructor mismatch: selector expects con_id = 1, scrutinee has con_id = 7.
        let wrong_con = heap.try_alloc(3, heap::header(kind::CON, 2, 7)).unwrap();
        heap.set_word(wrong_con, 1, one);
        heap.set_word(wrong_con, 2, one);
        let wrong_sel = heap.try_alloc(3, THUNK1_HDR).unwrap();
        heap.set_word(wrong_sel, 1, sel_code);
        heap.set_word(wrong_sel, 2, wrong_con);

        let table = SelectorTable::new(&[(sel_code, 1, 1)]);
        let mut roots = [cyc_sel, wrong_sel];
        unsafe { collect_with_selectors(&mut heap, &slots_of(&mut roots), 0, 0, &table) };
        assert_eq!(heap::kind_of(heap.word(roots[0], 0)), kind::THUNK);
        assert_eq!(heap::kind_of(heap.word(roots[1], 0)), kind::THUNK);
    }

    #[test]
    fn closure_raw_captures_are_preserved_verbatim_across_gc() {
        let mut heap = Heap::new(4096);
        let boxed = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        heap.set_word(boxed, 1, 777);
        // Allocate a THUNK with 1 boxed capture + 2 trailing raw captures (total 5 words).
        // Put `boxed` itself (a real in-heap address!) as one of the raw words to verify GC does
        // NOT rewrite trailing raw captures as pointers.
        let hdr = heap::closure_header(kind::THUNK, 4, 2, 0);
        let thunk = heap.try_alloc(5, hdr).unwrap();
        heap.set_word(thunk, 1, 0x1234_5678);
        heap.set_word(thunk, 2, boxed);
        heap.set_word(thunk, 3, boxed); // raw word matching a heap address — must stay verbatim
        heap.set_word(thunk, 4, 0xdead_beef_cafe_babe);

        let mut roots = [thunk];
        collect(&mut heap, &mut roots, 0);
        let moved = roots[0];
        assert_ne!(moved, thunk);
        assert_eq!(heap.word(moved, 0), hdr);
        assert_eq!(heap.word(moved, 1), 0x1234_5678);
        let moved_boxed = heap.word(moved, 2);
        assert_ne!(moved_boxed, boxed);
        assert_eq!(heap.word(moved_boxed, 1), 777);
        assert_eq!(heap.word(moved, 3), boxed);
        assert_eq!(heap.word(moved, 4), 0xdead_beef_cafe_babe);
    }
}
