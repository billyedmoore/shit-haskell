//! The copying collector (Cheney's algorithm over blocks). A minor collection copies the live young
//! objects into a survivor space or the old generation's blocks; a major one copies everything
//! live into fresh old blocks and frees the old ones. Large objects are never copied: they are
//! marked and their fields scanned. The roots are updated to the new addresses. Object layouts
//! come from the headers (`heap::pointer_fields`); which space an address is in comes from its
//! block's flag (`heap::space`).

use std::sync::atomic::{AtomicU8, Ordering::Relaxed};

#[path = "gc_parallel.rs"]
mod parallel;
#[path = "gc_parallel_pool.rs"]
mod pool;

use super::caf::{Cafs, Notes};
use super::heap::{self, kind, space, Heap, Word, BLOCK_WORDS};

/// The CAF part of a major collection (see `caf`): the tables, the globals' slots, and the code
/// addresses known to be able to run (return addresses on the stacks, resume addresses).
pub(super) struct CafRun<'a> {
    pub cafs: &'a mut Cafs,
    pub globals: *mut Word,
    pub codes: Vec<Word>,
}

/// The copiers' access to a collection's `Cafs` (parallel workers take `Shared::caf_lock`).
#[derive(Clone, Copy)]
pub(super) struct CafRef {
    pub cafs: *mut Cafs,
    pub globals: *mut Word,
}

// SAFETY: the collection owns the `Cafs` and the globals table while it runs; workers use them
// only under the lock.
unsafe impl Send for CafRef {}
unsafe impl Sync for CafRef {}

/// Header of an unevaluated single-capture thunk (used in unit tests).
#[cfg(test)]
const THUNK1_HDR: Word = heap::header(kind::THUNK, 2, 0);

/// Header of an unevaluated single-capture selector thunk (tagged with [`heap::SELECTOR_BIT`]).
pub(super) const SELECTOR_THUNK_HDR: Word = heap::header(kind::THUNK, 2, 0) | heap::SELECTOR_BIT;

/// Whether `h` is an unevaluated single-capture selector thunk (ignoring [`heap::THUNK_ONCE_BIT`]).
#[inline(always)]
pub(super) fn is_selector_thunk_hdr(h: Word) -> bool {
    (h & !heap::THUNK_ONCE_BIT) == SELECTOR_THUNK_HDR
}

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

/// Where the objects of a block go in a collection: what `Copier::route` answers for a block's
/// flag. To the survivor space, to the old generation, a large object or a pinned block to mark,
/// or nowhere (the block is not collected); `OUT` is an address outside the region.
const R_SURV: u8 = 0;
const R_OLD: u8 = 1;
const R_LARGE: u8 = 2;
const R_PIN: u8 = 3;
const R_NONE: u8 = 4;
const R_OUT: u8 = 5;

/// Address-range router for minor collections: nursery (`[0, span)`) and source survivor
/// (`[surv_from_off, surv_from_off + span)`) sit consecutively at `nursery`, so every old, large,
/// pinned, static, or null pointer is rejected in one subtract-and-compare without touching the
/// block-flag table.
#[derive(Clone, Copy, Default)]
pub(super) struct MinorRoute {
    nursery: Word,
    span: Word,
    young_end: Word,
    surv_from_off: Word,
    nursery_route: u8,
    surv_route: u8,
}

impl MinorRoute {
    pub(super) fn new(nursery: Word, span: Word, surv_cur: usize, direct: bool, promote_surv: bool) -> Self {
        let surv_from_off = if surv_cur == 0 { span } else { 2 * span };
        Self {
            nursery,
            span,
            young_end: surv_from_off + span,
            surv_from_off,
            nursery_route: if direct { R_OLD } else { R_SURV },
            surv_route: if promote_surv { R_OLD } else { R_SURV },
        }
    }

    #[inline(always)]
    pub(super) fn route(&self, v: Word) -> u8 {
        let y = v.wrapping_sub(self.nursery);
        if y >= self.young_end {
            return R_NONE;
        }
        if y < self.span {
            self.nursery_route
        } else if y >= self.surv_from_off {
            self.surv_route
        } else {
            R_NONE
        }
    }
}

/// Minimum nursery words a survivor cohort must age through before promotion to old space,
/// preventing premature promotion when the starting nursery is smaller than 8 MB.
const TENURE_WORDS: usize = 1 << 20;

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
    unsafe { collect_with_selectors(heap, &slots, need, 0, &empty, None) };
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
    caf: Option<CafRun<'_>>,
) {
    let words = ((heap.old.len() + heap.large_blocks) * BLOCK_WORDS + heap.surv_used + nursery_used).max(roots.len());
    collect_major(heap, roots, need, selectors, parallel::workers_for(words), caf);
}

/// With `caf`, the slots of the collectable globals are evacuated only when the code of
/// something reached lists them (`Cafs::reach`), and the rest are reset after.
unsafe fn collect_major(
    heap: &mut Heap, roots: &[*mut Word], need: usize, selectors: &SelectorTable, workers: usize,
    mut caf: Option<CafRun<'_>>,
) {
    let start = stats().then(std::time::Instant::now);
    let old_before_major = heap.old_live_words();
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
    for f in [space::NURSERY, space::SURV0, space::SURV1, space::FROM] {
        route[f as usize] = R_OLD;
    }
    route[space::LARGE_FROM as usize] = R_LARGE;
    route[space::PINNED_FROM as usize] = R_PIN;
    // The slots of the globals the known code lists are roots too; the copiers add those
    // listed by the code of the functions and thunks they scan as they go.
    let mut extra: Vec<*mut Word> = Vec::new();
    if let Some(c) = caf.as_mut() {
        c.cafs.begin();
        let codes = std::mem::take(&mut c.codes);
        c.cafs.prefetch_rets(&codes);
        for code in codes {
            c.cafs.reach(code, c.globals, &mut extra);
        }
    }
    let caf_ref = caf.as_mut().map(|c| CafRef { cafs: &mut *c.cafs as *mut Cafs, globals: c.globals });
    let workers = pool::run(workers, |team| {
        let actual = team.len();
        if actual > 1 {
            let mut batch = (roots, extra);
            loop {
                let result = parallel::copy::<false>(
                    heap,
                    batch.0,
                    &batch.1,
                    route,
                    MinorRoute::default(),
                    selectors,
                    parallel::Young::default(),
                    &team,
                    caf_ref,
                );
                // (Only the code of a large function or thunk, rare, leaves slots for a round.)
                if result.late.is_empty() {
                    break;
                }
                batch = (&[], result.late.into_iter().map(|s| s as *mut Word).collect());
            }
        } else {
            let mut c = Copier::new(heap, route, MinorRoute::default(), (0, 0), selectors);
            if let Some(r) = caf_ref {
                c.caf = Some((r, Notes::default()));
            }
            for &r in roots.iter().chain(extra.iter()) {
                let old = *r;
                let new = c.evacuate::<false, true>(old);
                if new != old {
                    *r = new;
                }
            }
            c.scan::<false>(&mut Vec::new(), (0, 0));
            c.finish();
        }
        actual
    });
    if let Some(c) = caf.as_mut() {
        c.cafs.reset_dead(heap, c.globals);
        if stats() {
            eprintln!(
                "gc {}: globals kept {}, reset {}, code lookups {}",
                heap.collections + 1, c.cafs.kept, c.cafs.reset, c.cafs.lookups.load(Relaxed)
            );
        }
    }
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
    let was_nepotism = std::mem::take(&mut heap.nepotism_major);
    heap.last_live = live;
    heap.last_minor_work = 0;
    heap.surv_age_words = 0;
    heap.rem_promoted_since_major = 0;
    heap.old_target = live.saturating_mul(factor()).max(heap.min_old);
    if was_nepotism && 2 * live >= old_before_major {
        heap.nepotism_threshold = heap.nepotism_threshold.saturating_mul(2).max(heap.old_target);
    } else {
        heap.nepotism_threshold = (1 << 18).max(live.saturating_mul(2));
    }
    // The next cycle needs at most its growth and a copy of the live data: free blocks beyond
    // that are given back.
    heap.region.trim(heap.old_target / BLOCK_WORDS);
    heap.collections += 1;
    heap.enable_nursery_thp();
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

/// A minor collection. Live objects in the nursery (`used` words of it in use) move to the other
/// survivor space; live objects in the current survivor space, having survived a collection
/// there, are promoted into the old generation (after its last object), as are the nursery's
/// when `heap.direct_left` says so, and what old objects refer to. The roots are the stack's and
/// so on, and the `remembered` old objects; the old objects left pointing into the young
/// generation are pushed to `still_young`. Large and pinned objects are not freed (only a major
/// collection knows which are unreachable).
/// Answers the number of live words in the new survivor space.
///
/// # Safety
/// Roots follow the contract of `collect_with_selectors`. Remembered addresses are valid old
/// objects with writable fields.
pub(super) unsafe fn collect_minor(
    heap: &mut Heap,
    used: usize,
    roots: &[*mut Word],
    remembered: &[Word],
    still_young: &mut Vec<Word>,
    selectors: &SelectorTable,
) -> usize {
    let estimate = heap.last_minor_work.max(roots.len()).max(remembered.len());
    let workers = parallel::workers_for(estimate);
    collect_minor_with_workers(heap, used, roots, remembered, still_young, selectors, workers)
}

unsafe fn collect_minor_with_workers(
    heap: &mut Heap,
    used: usize,
    roots: &[*mut Word],
    remembered: &[Word],
    still_young: &mut Vec<Word>,
    selectors: &SelectorTable,
    workers: usize,
) -> usize {
    let direct = heap.direct_left > 0;
    // When soft-start jumped `hp` to `nursery + 2 MB` to bypass 4 KB pages, `used` includes that
    // skipped ~2 MB gap; measure actual allocation volume capped at `nursery_words`.
    let alloc_words = if heap.nursery_tail_trim != 0 {
        used.min(heap.nursery_words)
    } else {
        used
    };
    let promote_surv = direct
        || heap.surv_used == 0
        || alloc_words < (1 << 18)
        || alloc_words >= TENURE_WORDS
        || heap.surv_age_words >= TENURE_WORDS
        || used.saturating_add(heap.surv_used) > heap.nursery_max;
    let cur = heap.surv_cur;
    let (cur_flag, to_flag) = if cur == 0 { (space::SURV0, space::SURV1) } else { (space::SURV1, space::SURV0) };
    let mut route = [R_NONE; 16];
    route[space::NURSERY as usize] = if direct { R_OLD } else { R_SURV };
    route[cur_flag as usize] = if promote_surv { R_OLD } else { R_SURV };
    route[to_flag as usize] = R_NONE;
    let to = heap.surv_base(1 - cur);
    let span = (heap.nursery_max as Word) * 8;
    let minor = MinorRoute::new(heap.nursery, span, cur, direct, promote_surv);
    let young = (heap.nursery, (heap.young_words as Word) * 8);
    let start = stats().then(std::time::Instant::now);
    let start_words = start.map_or(0, |_| heap.old_live_words());
    let surv = (to, to + span);
    // Approximate the promotions from the old space footprint without walking blocks.
    let old_words = |h: &Heap| h.old_words() - ((h.old_lim - h.old_free) / 8) as usize;
    let old_before = old_words(heap);
    let (surv, workers, rem_promoted) = pool::run(workers, |team| {
        let actual = team.len();
        if actual > 1 {
            let young = parallel::Young { survivor: surv, bounds: young, remembered };
            let result = parallel::copy::<true>(heap, roots, &[], route, minor, selectors, young, &team, None);
            still_young.extend(result.remembered);
            return (result.words, actual, result.rem_promoted);
        }
        let mut c = Copier::new(heap, route, minor, surv, selectors);
        if direct {
            for &r in roots {
                let old = *r;
                let new = c.evacuate::<true, true>(old);
                if new != old {
                    *r = new;
                }
            }
        } else {
            for &r in roots {
                let old = *r;
                let new = c.evacuate::<true, false>(old);
                if new != old {
                    *r = new;
                }
            }
        }
        // The remembered objects are old: what they reach is promoted eagerly. Drain the old
        // scan queue right after scanning `remembered` so we can measure how many words were
        // promoted through old-gen references (generational nepotism) without perturbing
        // root-evacuation aging order.
        let rem_promoted = if remembered.is_empty() {
            0
        } else {
            let old_before_rem = c.heap.old_words() - ((c.old_lim - c.old_free) / 8) as usize;
            if c.surv_free == to {
                for &obj in remembered {
                    let o = obj as *mut Word;
                    c.scan_object::<true, true, false>(o, *o, young);
                }
                c.scan_old::<true, false>(still_young, young);
            } else {
                for &obj in remembered {
                    let o = obj as *mut Word;
                    if c.scan_object::<true, true, true>(o, *o, young).1 {
                        still_young.push(obj);
                    }
                }
                c.scan_old::<true, true>(still_young, young);
            }
            let old_after_rem = c.heap.old_words() - ((c.old_lim - c.old_free) / 8) as usize;
            old_after_rem.saturating_sub(old_before_rem)
        };
        c.scan::<true>(still_young, young);
        let words = ((c.surv_free - to) / 8) as usize;
        c.finish();
        (words, actual, rem_promoted)
    });
    heap.last_minor_work = surv + old_words(heap).saturating_sub(old_before);
    heap.minor_collections += 1;
    heap.enable_nursery_thp();
    heap.surv_age_words = if surv == 0 || direct {
        0
    } else if promote_surv {
        alloc_words
    } else {
        heap.surv_age_words.saturating_add(alloc_words)
    };
    if remembered.len() >= 256 {
        heap.rem_promoted_since_major = heap.rem_promoted_since_major.saturating_add(rem_promoted);
        if heap.rem_promoted_since_major >= heap.nepotism_threshold {
            heap.nepotism_major = true;
        }
    }
    // When most of the nursery survives (a program building a large structure), ageing it in
    // the survivor space only copies it twice: the next collection promotes it directly.
    let window = if promote_surv { alloc_words } else { heap.surv_age_words };
    if direct {
        heap.direct_left -= 1;
    } else if 2 * surv > window && window >= (1 << 20) {
        heap.direct_left = 1;
    }
    if let Some(start) = start {
        let old = heap.old_live_words();
        eprintln!(
            "minor gc {}: survivors {} words, promoted {} words, old {} of {} words, remembered {} -> {}, workers {}, elapsed_ns {}",
            heap.minor_collections,
            surv,
            old - start_words,
            heap.old_words(),
            heap.old_target,
            remembered.len(),
            still_young.len(),
            workers,
            start.elapsed().as_nanos()
        );
    }
    surv
}

/// The state of one collection. Objects go to the survivor space (from `surv_free`, up to
/// `surv_lim`) or to the old generation's last block (from `old_free`, up to `old_lim`; a new
/// block is started when it is full), as `route` says for the flag of the block they are in.
struct Copier<'a> {
    base: Word,
    bytes: Word,
    flags: *const AtomicU8,
    route: [u8; 16],
    minor: MinorRoute,
    surv_start: Word,
    surv_free: Word,
    surv_lim: Word,
    /// Where the Cheney scan of the survivor space is (it starts at the space's start).
    surv_scan: Word,
    old_free: Word,
    old_lim: Word,
    heap: &'a mut Heap,
    /// Large objects reached whose fields are not scanned yet.
    large_todo: Vec<Word>,
    /// Where the Cheney scan of the old blocks is: the index in `heap.old`, and the address
    /// (0: the start of that block).
    scan_at: (usize, Word),
    selectors: &'a SelectorTable,
    /// In a major collection that collects CAFs: the tables, and the code already looked up.
    caf: Option<(CafRef, Notes)>,
}

impl<'a> Copier<'a> {
    fn new(
        heap: &'a mut Heap,
        route: [u8; 16],
        minor: MinorRoute,
        surv: (Word, Word),
        selectors: &'a SelectorTable,
    ) -> Copier<'a> {
        let scan_at = if heap.old.is_empty() { (0, 0) } else { (heap.old.len() - 1, heap.old_free) };
        Copier {
            base: heap.region.base,
            bytes: heap.region.bytes,
            flags: heap.region.flags.as_ptr(),
            route,
            minor,
            surv_start: surv.0,
            surv_free: surv.0,
            surv_lim: surv.1,
            surv_scan: surv.0,
            old_free: heap.old_free,
            old_lim: heap.old_lim,
            heap,
            large_todo: Vec::new(),
            scan_at,
            selectors,
            caf: None,
        }
    }

    /// Hands the old generation's allocation state back to the heap.
    fn finish(self) {
        self.heap.old_free = self.old_free;
        self.heap.old_lim = self.old_lim;
    }

    /// Where the object at `v` goes (`R_*`).
    #[inline(always)]
    fn route<const MINOR: bool>(&self, v: Word) -> u8 {
        if MINOR {
            return self.minor.route(v);
        }
        let off = v.wrapping_sub(self.base);
        if off < self.bytes {
            // SAFETY: the flags have one byte per block of the region, and `off` is inside it.
            self.route[(unsafe { (*self.flags.add((off >> heap::BLOCK_SHIFT) as usize)).load(Relaxed) } & 15) as usize]
        } else {
            R_OUT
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
    unsafe fn evacuate<const MINOR: bool, const FORCE_OLD: bool>(&mut self, v: Word) -> Word {
        let mut tag = heap::tag_of(v);
        let raw = heap::untag(v);
        let mut r = self.route::<MINOR>(raw);
        if r > R_OLD {
            if !MINOR && r < R_NONE {
                self.keep_in_place(raw, r);
            }
            return v;
        }
        let mut from = raw as *mut Word;
        let mut h = *from;
        let k = heap::kind_of(h);
        if k == kind::FORWARD {
            return (*from.add(1)) | tag;
        }
        let mut ind_origin: *mut Word = std::ptr::null_mut();
        if k == kind::IND {
            // Fast path for the common 1-hop IND -> value indirection without an out-of-line call.
            let next = *from.add(1);
            let next_tag = heap::tag_of(next);
            let next_raw = heap::untag(next);
            if next_raw != raw {
                let nr = self.route::<MINOR>(next_raw);
                if nr > R_OLD {
                    if !MINOR && nr < R_NONE {
                        self.keep_in_place(next_raw, nr);
                    }
                    *from = kind::FORWARD as Word;
                    *from.add(1) = next;
                    return next;
                }
                let nf = next_raw as *mut Word;
                let nh = *nf;
                let nk = heap::kind_of(nh);
                if nk == kind::FORWARD {
                    let to = (*nf.add(1)) | next_tag;
                    *from = kind::FORWARD as Word;
                    *from.add(1) = to;
                    return to;
                }
                if nk != kind::IND && !is_selector_thunk_hdr(nh) {
                    ind_origin = from;
                    from = nf;
                    h = nh;
                    r = nr;
                    tag = next_tag;
                } else {
                    return self.indirection::<MINOR, FORCE_OLD>(raw, r, from, h);
                }
            }
        } else if is_selector_thunk_hdr(h) {
            if let Some(new_addr) = self.evacuate_selector::<MINOR, FORCE_OLD>(from) {
                return new_addr;
            }
        }
        let to = self.copy_to::<FORCE_OLD>(r, from, h) | tag;
        if !ind_origin.is_null() {
            *ind_origin = kind::FORWARD as Word;
            *ind_origin.add(1) = to;
        }
        to
    }

    #[inline(always)]
    unsafe fn copy_object<const MINOR: bool, const FORCE_OLD: bool>(&mut self, from: *mut Word, h: Word) -> Word {
        let r = self.route::<MINOR>(from as Word);
        assert!(r <= R_OLD, "internal: copying a non-source object");
        self.copy_to::<FORCE_OLD>(r, from, h)
    }

    #[inline(always)]
    unsafe fn copy_to<const FORCE_OLD: bool>(&mut self, r: u8, from: *mut Word, h: Word) -> Word {
        let total = heap::total_words(h);
        if total > 8 {
            return self.copy_to_big::<FORCE_OLD>(r, from, total);
        }
        let bytes = (total as Word) * 8;
        let at = if !FORCE_OLD && r == R_SURV {
            let at = self.surv_free;
            debug_assert!(at + bytes <= self.surv_lim, "internal: collector out of room");
            self.surv_free = at + bytes;
            at
        } else {
            if self.old_free + bytes > self.old_lim {
                self.next_block();
            }
            let at = self.old_free;
            self.old_free = at + bytes;
            at
        };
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
            _ => std::hint::unreachable_unchecked(),
        }
        *from = kind::FORWARD as Word;
        *from.add(1) = at;
        at
    }

    /// Out-of-line copy path for objects larger than 8 words (including large objects).
    #[cold]
    #[inline(never)]
    unsafe fn copy_to_big<const FORCE_OLD: bool>(&mut self, r: u8, from: *mut Word, total: usize) -> Word {
        let bytes = (total as Word) * 8;
        let at = if !FORCE_OLD && r == R_SURV {
            let at = self.surv_free;
            assert!(at + bytes <= self.surv_lim, "internal: collector out of room");
            self.surv_free = at + bytes;
            at
        } else {
            if total > heap::LARGE_WORDS {
                return self.copy_large(from, total);
            }
            if self.old_free + bytes > self.old_lim {
                self.next_block();
            }
            let at = self.old_free;
            self.old_free = at + bytes;
            at
        };
        std::ptr::copy_nonoverlapping(from, at as *mut Word, total);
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

    /// Evacuates the pointer fields of the object at `obj`; returns `(total_words, keep_young)`
    /// where `keep_young` is whether any pointer field points into `young` afterwards.
    #[inline(always)]
    unsafe fn scan_object<const MINOR: bool, const FORCE_OLD: bool, const CHECK_YOUNG: bool>(
        &mut self,
        obj: *mut Word,
        h: Word,
        young: (Word, Word),
    ) -> (usize, bool) {
        let k = heap::kind_of(h);
        if k == kind::CON {
            let size = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x7f) as usize;
            let ptrs = size.saturating_sub(raw);
            let total = (size + 1).max(2);
            if ptrs == 2 {
                let f1 = obj.add(1);
                let f2 = obj.add(2);
                let o1 = *f1;
                let o2 = *f2;
                let n1 = self.evacuate::<MINOR, FORCE_OLD>(o1);
                if n1 != o1 {
                    *f1 = n1;
                }
                let n2 = self.evacuate::<MINOR, FORCE_OLD>(o2);
                if n2 != o2 {
                    *f2 = n2;
                }
                let keep = CHECK_YOUNG
                    && (n1.wrapping_sub(young.0) < young.1 || n2.wrapping_sub(young.0) < young.1);
                return (total, keep);
            }
            if ptrs == 0 {
                return (total, false);
            }
            if ptrs == 1 {
                let f1 = obj.add(1);
                let o1 = *f1;
                let n1 = self.evacuate::<MINOR, FORCE_OLD>(o1);
                if n1 != o1 {
                    *f1 = n1;
                }
                let keep = CHECK_YOUNG && n1.wrapping_sub(young.0) < young.1;
                return (total, keep);
            }
            let mut keep = false;
            for i in 1..=ptrs {
                let f = obj.add(i);
                let old = *f;
                let new = self.evacuate::<MINOR, FORCE_OLD>(old);
                if new != old {
                    *f = new;
                }
                if CHECK_YOUNG {
                    keep |= new.wrapping_sub(young.0) < young.1;
                }
            }
            return (total, keep);
        }
        if k <= kind::CHAR {
            // INT (2), DOUBLE (3), CHAR (4): no pointer fields, never a CAF carrier.
            let total = (((h >> 8) & 0xff_ffff) as usize + 1).max(2);
            return (total, false);
        }
        if k == kind::FUN || k == kind::THUNK {
            if !MINOR {
                if let Some((r, notes)) = self.caf.as_mut() {
                    if let Some(code) = notes.fresh(h, obj) {
                        let r = *r;
                        self.reach(r, code);
                    }
                }
            }
            let size = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x3f) as usize;
            let ptrs = size.saturating_sub(1 + raw);
            let total = (size + 1).max(2);
            if ptrs == 0 {
                return (total, false);
            }
            if ptrs == 1 {
                let f1 = obj.add(2);
                let o1 = *f1;
                let n1 = self.evacuate::<MINOR, FORCE_OLD>(o1);
                if n1 != o1 {
                    *f1 = n1;
                }
                let keep = CHECK_YOUNG && n1.wrapping_sub(young.0) < young.1;
                return (total, keep);
            }
            if ptrs == 2 {
                let f1 = obj.add(2);
                let f2 = obj.add(3);
                let o1 = *f1;
                let o2 = *f2;
                let n1 = self.evacuate::<MINOR, FORCE_OLD>(o1);
                if n1 != o1 {
                    *f1 = n1;
                }
                let n2 = self.evacuate::<MINOR, FORCE_OLD>(o2);
                if n2 != o2 {
                    *f2 = n2;
                }
                let keep = CHECK_YOUNG
                    && (n1.wrapping_sub(young.0) < young.1 || n2.wrapping_sub(young.0) < young.1);
                return (total, keep);
            }
            let mut keep = false;
            for i in 2..2 + ptrs {
                let f = obj.add(i);
                let old = *f;
                let new = self.evacuate::<MINOR, FORCE_OLD>(old);
                if new != old {
                    *f = new;
                }
                if CHECK_YOUNG {
                    keep |= new.wrapping_sub(young.0) < young.1;
                }
            }
            return (total, keep);
        }
        let (first, count) = heap::pointer_fields(h);
        let total = heap::total_words(h);
        let mut keep = false;
        for i in first..first + count {
            let f = obj.add(i);
            let old = *f;
            let new = self.evacuate::<MINOR, FORCE_OLD>(old);
            if new != old {
                *f = new;
            }
            if CHECK_YOUNG {
                keep |= new.wrapping_sub(young.0) < young.1;
            }
        }
        (total, keep)
    }

    /// The code `code` can run: the slots of the globals its table lists and that were not
    /// kept yet are evacuated.
    #[cold]
    #[inline(never)]
    unsafe fn reach(&mut self, r: CafRef, code: Word) {
        let mut slots = Vec::new();
        (*r.cafs).reach(code, r.globals, &mut slots);
        for slot in slots {
            let old = *slot;
            let new = self.evacuate::<false, true>(old);
            if new != old {
                *slot = new;
            }
        }
    }

    /// Cheney scan: the objects copied (in the order they were copied: the survivor space and
    /// the old blocks) and the large objects marked give up their pointers, which may copy more
    /// objects. Objects in the old generation left pointing into `young` are pushed to
    /// `still_young`.
    unsafe fn scan<const MINOR: bool>(&mut self, still_young: &mut Vec<Word>, young: (Word, Word)) {
        loop {
            let mut progressed = false;
            if MINOR {
                while self.surv_scan < self.surv_free {
                    progressed = true;
                    let obj = self.surv_scan as *mut Word;
                    let h = *obj;
                    let (words, _) = self.scan_object::<true, false, false>(obj, h, (0, 0));
                    self.surv_scan += (words as Word) * 8;
                }
            }
            // What old objects reach is promoted.
            let old_prog = if !MINOR {
                self.scan_old::<false, false>(still_young, young)
            } else if self.surv_free == self.surv_start {
                self.scan_old::<true, false>(still_young, young)
            } else {
                self.scan_old::<true, true>(still_young, young)
            };
            if old_prog {
                progressed = true;
            }
            while let Some(p) = self.large_todo.pop() {
                progressed = true;
                let obj = p as *mut Word;
                if self.scan_object::<MINOR, true, MINOR>(obj, *obj, young).1 {
                    still_young.push(p);
                }
            }
            if !progressed {
                break;
            }
        }
    }

    unsafe fn scan_old<const MINOR: bool, const CHECK_YOUNG: bool>(
        &mut self,
        still_young: &mut Vec<Word>,
        young: (Word, Word),
    ) -> bool {
        let mut progressed = false;
        let (mut i, mut p0) = self.scan_at;
        while i < self.heap.old.len() {
            let mut p = if p0 != 0 {
                let start = p0;
                p0 = 0;
                start
            } else {
                self.heap.region.addr(self.heap.old[i])
            };
            if i + 1 < self.heap.old.len() {
                let b = self.heap.old[i];
                let end = self.heap.region.addr(b) + (self.heap.region.used[b as usize] as Word) * 8;
                while p < end {
                    progressed = true;
                    let obj = p as *mut Word;
                    let h = *obj;
                    let (words, keep) = self.scan_object::<MINOR, true, CHECK_YOUNG>(obj, h, young);
                    if CHECK_YOUNG && keep {
                        still_young.push(p);
                    }
                    p += (words as Word) * 8;
                }
                i += 1;
            } else {
                while i + 1 == self.heap.old.len() && p < self.old_free {
                    progressed = true;
                    let obj = p as *mut Word;
                    let h = *obj;
                    let (words, keep) = self.scan_object::<MINOR, true, CHECK_YOUNG>(obj, h, young);
                    if CHECK_YOUNG && keep {
                        still_young.push(p);
                    }
                    p += (words as Word) * 8;
                }
                if i + 1 == self.heap.old.len() {
                    self.scan_at = (i, p);
                    return progressed;
                }
                let b = self.heap.old[i];
                let end = self.heap.region.addr(b) + (self.heap.region.used[b as usize] as Word) * 8;
                while p < end {
                    progressed = true;
                    let obj = p as *mut Word;
                    let h = *obj;
                    let (words, keep) = self.scan_object::<MINOR, true, CHECK_YOUNG>(obj, h, young);
                    if CHECK_YOUNG && keep {
                        still_young.push(p);
                    }
                    p += (words as Word) * 8;
                }
                i += 1;
            }
        }
        self.scan_at = (i, p0);
        progressed
    }

    /// Short-circuits a chain of selector thunks (bounded depth, cycle-safe) when each thunk's
    /// captured scrutinee is already a matching `CON`. Returns `Some(new_addr)` if `from` was
    /// resolved and forwarded, or `None` to fall back to copying `from` normally.
    ///
    /// # Safety
    /// As for `evacuate`.
    #[inline(never)]
    unsafe fn evacuate_selector<const MINOR: bool, const FORCE_OLD: bool>(&mut self, from: *mut Word) -> Option<Word> {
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
                let scrut_raw = heap::untag(scrut);
                let sp = scrut_raw as *const Word;
                let sh = *sp;
                let sk = heap::kind_of(sh);
                if sk == kind::FORWARD || (sk == kind::IND && heap::untag(*sp.add(1)) != scrut_raw) {
                    scrut = *sp.add(1);
                    continue;
                }
                if sk == kind::CON
                    && heap::aux_of(sh) == con_id
                    && field_word >= 1
                    && field_word <= heap::size_of(sh).saturating_sub(heap::raw_captures_of(sh) as u32)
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
                let t_tag = heap::tag_of(target);
                let t_raw = heap::untag(target);
                let r = self.route::<MINOR>(t_raw);
                if r > R_OLD {
                    if !MINOR && r < R_NONE {
                        self.keep_in_place(t_raw, r);
                    }
                    *from = kind::FORWARD as Word;
                    *from.add(1) = target;
                    return Some(target);
                }
                let next_ptr = t_raw as *mut Word;
                if next_ptr == from {
                    // Direct or indirect cycle back to `from`: preserve the thunk for blackholing.
                    return None;
                }
                let nh = *next_ptr;
                let nk = heap::kind_of(nh);
                if nk == kind::FORWARD {
                    let new_addr = (*next_ptr.add(1)) | t_tag;
                    *from = kind::FORWARD as Word;
                    *from.add(1) = new_addr;
                    return Some(new_addr);
                }
                if nk == kind::IND && heap::untag(*next_ptr.add(1)) != t_raw {
                    target = *next_ptr.add(1);
                    continue;
                }
                if is_selector_thunk_hdr(nh) {
                    cur_ptr = next_ptr;
                    ind_ok = true;
                    break;
                }
                let new_addr = self.copy_object::<MINOR, FORCE_OLD>(next_ptr, nh) | t_tag;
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
            let new_addr = self.copy_object::<MINOR, FORCE_OLD>(cur_ptr, *cur_ptr);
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

    /// Follows a bounded chain of indirections without recursion, forwarding `origin_ptr`
    /// to the resolved target so subsequent references hit `FORWARD` in one step. Falls back
    /// to copying `origin_ptr` on self-cycles, loops, or chains exceeding 16 hops.
    ///
    /// # Safety
    /// As for `evacuate`.
    #[cold]
    #[inline(never)]
    unsafe fn indirection<const MINOR: bool, const FORCE_OLD: bool>(
        &mut self,
        origin: Word,
        origin_r: u8,
        origin_ptr: *mut Word,
        origin_h: Word,
    ) -> Word {
        let mut v = origin;
        let mut from = origin_ptr;
        for _ in 0..16 {
            let next = *from.add(1);
            let next_tag = heap::tag_of(next);
            let next_raw = heap::untag(next);
            if next_raw == v || next_raw == origin {
                return self.copy_to::<FORCE_OLD>(origin_r, origin_ptr, origin_h);
            }
            let nr = self.route::<MINOR>(next_raw);
            if nr > R_OLD {
                if !MINOR && nr < R_NONE {
                    self.keep_in_place(next_raw, nr);
                }
                *origin_ptr = kind::FORWARD as Word;
                *origin_ptr.add(1) = next;
                return next;
            }
            let nf = next_raw as *mut Word;
            let nh = *nf;
            let nk = heap::kind_of(nh);
            if nk == kind::FORWARD {
                let to = (*nf.add(1)) | next_tag;
                *origin_ptr = kind::FORWARD as Word;
                *origin_ptr.add(1) = to;
                return to;
            }
            v = next_raw;
            from = nf;
            if nk != kind::IND {
                let to = if is_selector_thunk_hdr(nh) {
                    self.evacuate_selector::<MINOR, FORCE_OLD>(from)
                        .unwrap_or_else(|| self.copy_to::<FORCE_OLD>(nr, from, nh))
                } else {
                    self.copy_to::<FORCE_OLD>(nr, from, nh) | next_tag
                };
                *origin_ptr = kind::FORWARD as Word;
                *origin_ptr.add(1) = to;
                return to;
            }
        }
        self.copy_to::<FORCE_OLD>(origin_r, origin_ptr, origin_h)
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

    /// The CAFs of a major collection: a global is kept when the code of something kept
    /// (a thunk root, a function in a kept global's value, a listed return point) lists it, and
    /// the slot of one nothing lists gets a fresh start-up thunk.
    #[test]
    fn cafs_are_kept_through_the_code_that_lists_them_and_the_rest_reset() {
        use crate::machine::caf::{Cafs, Raw};
        // One buffer holds the "code" (only its addresses matter: three bodies, then the end)
        // and the tables with 32-bit offsets to it, near each other as in a program.
        let mut buf: Vec<u32> = vec![0; 64];
        let at = |i: usize, buf: &Vec<u32>| buf.as_ptr() as Word + 4 * i as Word;
        let code = at(48, &buf);
        let (body0, body1, body2, end) = (code, code + 16, code + 32, code + 48);
        // The body table (3 rows at 0), the return points (1 row at 12), the globals' start-up
        // entries (5 rows at 16).
        for (k, b) in [body0, body1, body2].into_iter().enumerate() {
            buf[3 * k] = b.wrapping_sub(at(0, &buf)) as u32;
        }
        let rows = at(0, &buf);
        // Sets: 1 = {g0}, 2 = {g1}, 3 = {g3}. Body 0 lists g0, body 1 g1, body 2 nothing; the
        // return point at body2 + 8 lists g3.
        let pool: Vec<u32> = vec![0, 1, 3];
        let sets: Vec<[u32; 2]> = vec![[0, 0], [0, 1], [1, 1], [2, 1]];
        let body_ids: Vec<u32> = vec![1, 2, 0];
        buf[12] = (body2 + 8).wrapping_sub(at(12, &buf)) as u32;
        buf[13] = 3;
        // Globals g0..g4 are collectable CAFs, start-up code: body 2.
        for g in 0..5 {
            buf[16 + 2 * g] = -1i32 as u32;
            buf[17 + 2 * g] = body2.wrapping_sub(at(16, &buf)) as u32;
        }
        let bodies = rows as *const [u32; 3];
        let rets = at(12, &buf) as *const [u32; 2];
        let starts = at(16, &buf) as *const [i32; 2];
        let coll: Vec<u8> = vec![0b11111];
        for (workers, with_ret) in [(1, false), (4, false), (1, true), (4, true)] {
            let raw = Raw {
                pool: pool.as_ptr(),
                sets: sets.as_ptr(),
                nsets: sets.len(),
                body: body_ids.as_ptr(),
                bodies,
                nbodies: 3,
                rets,
                nrets: 1,
                coll: coll.as_ptr(),
                code_end: end,
                globals: starts,
                nglobals: 5,
            };
            let mut cafs = Cafs::new(raw);
            assert!(cafs.on);
            let mut heap = Heap::new(256);
            heap.set_nursery(64, 64);
            // The globals' values: g0 a list, g1 a constructor holding a function of body 0, g2
            // and g4 lists, g3 a list.
            let mut globals: Vec<Word> = vec![0; 5];
            globals[0] = build_list(&mut heap, 10);
            let fun = heap.try_alloc(2, heap::header(kind::FUN, 1, 1)).unwrap();
            heap.set_word(fun, 1, body0);
            let con = heap.try_alloc(2, heap::header(kind::CON, 1, 3)).unwrap();
            heap.set_word(con, 1, fun);
            globals[1] = con;
            globals[2] = build_list(&mut heap, 20);
            globals[3] = build_list(&mut heap, 30);
            globals[4] = build_list(&mut heap, 40);
            // The root: a thunk of body 1.
            let thunk = heap.try_alloc(3, heap::header(kind::THUNK, 2, 0)).unwrap();
            heap.set_word(thunk, 1, body1);
            heap.set_word(thunk, 2, 0);
            let mut roots = vec![thunk];
            let slots = slots_of(&mut roots);
            let codes = if with_ret { vec![body2 + 8, 0, end] } else { vec![0, end] };
            let run = CafRun { cafs: &mut cafs, globals: globals.as_mut_ptr(), codes };
            unsafe { collect_major(&mut heap, &slots, 0, &SelectorTable::default(), workers, Some(run)) };
            assert_eq!(sum_list(&heap, globals[0]), (0..10).sum());
            assert_eq!(heap.word(heap.word(globals[1], 1), 1), body0);
            for g in [2, 4] {
                assert_eq!(heap.word(globals[g], 0), heap::header(kind::THUNK, 1, 0), "global {g}");
                assert_eq!(heap.word(globals[g], 1), body2);
            }
            if with_ret {
                assert_eq!(sum_list(&heap, globals[3]), (0..30).sum());
                assert_eq!((cafs.kept, cafs.reset), (3, 2));
            } else {
                assert_eq!(heap.word(globals[3], 0), heap::header(kind::THUNK, 1, 0));
                assert_eq!((cafs.kept, cafs.reset), (2, 3));
            }
            assert_eq!(heap.word(roots[0], 1), body1);
        }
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
    fn minor_collection_ages_then_promotes_and_keeps_remembered_targets() {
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
        let mut still = Vec::new();
        let surv = unsafe { collect_minor(&mut heap, 0, &slots_of(&mut roots), &[old_ref], &mut still, &SelectorTable::default()) };
        // The remembered object's referents are promoted eagerly (into the old space); the
        // rooted cell ages in the survivor space; the garbage is gone.
        let kept2 = heap.word(old_ref, 1);
        assert!(heap.contains(kept2) && heap.contains(heap.word(kept2, 1)), "eagerly promoted");
        assert_eq!(surv, 3, "only the rooted cell is in the survivor space");
        assert!(roots[0].wrapping_sub(heap.surv_base(1)) < 256 * 8, "rooted cell aged");
        assert!(still.is_empty(), "nothing old points into the young space");
        // The next minor collection promotes the aged cell.
        heap.surv_cur = 1;
        heap.surv_used = surv;
        let mut still = Vec::new();
        let surv = unsafe { collect_minor(&mut heap, 0, &slots_of(&mut roots), &[], &mut still, &SelectorTable::default()) };
        assert_eq!(surv, 0);
        assert!(heap.contains(roots[0]), "aged cell promoted");
    }

    #[test]
    fn promotion_fills_block_after_block_and_old_objects_left_young_are_remembered() {
        let mut heap = Heap::new(1 << 20);
        let cells = 3 * heap::BLOCK_WORDS / 3 + 100;
        heap.set_nursery(4 * cells, 4 * cells);
        heap.direct_left = 1;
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
        let mut still = Vec::new();
        unsafe { collect_minor(&mut heap, 0, &slots_of(&mut roots), &[old_ref], &mut still, &SelectorTable::default()) };
        assert!(heap.old.len() >= 4, "{} blocks", heap.old.len());
        let (mut p, mut n) = (roots[0], cells);
        while p != 0 {
            assert!(heap.contains(p));
            n -= 1;
            assert_eq!(heap.word(p, 1), n as Word);
            p = heap.word(p, 2);
        }
        assert_eq!(n, 0);
        // Now an old object points to a young cell, and a root to another that refers to the
        // first: the first is promoted (an old object reached it), the second ages, and the old
        // object left pointing at nothing young is forgotten.
        let mut at = 0;
        let young = con_in(&heap, &mut at, 7, 0);
        let aging = con_in(&heap, &mut at, young, 0);
        heap.set_word(old_ref, 1, young);
        let mut roots = [aging];
        let mut still = Vec::new();
        unsafe { collect_minor(&mut heap, 6, &slots_of(&mut roots), &[old_ref], &mut still, &SelectorTable::default()) };
        assert!(still.is_empty());
        assert!(heap.contains(heap.word(old_ref, 1)));
        assert!(!heap.contains(roots[0]), "aged in the survivor space");
        assert_eq!(heap.word(roots[0], 1), heap.word(old_ref, 1));
        let mut seen = 0;
        heap.for_each_old(|_, _| seen += 1);
        assert_eq!(seen, cells + 2);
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
        let aged = con_in(&heap, &mut at, 0, 0);
        let young = heap.alloc_large(1 + n, heap::header(kind::ARRAY, n as u32, 0));
        for i in 0..n {
            heap.set_word(young, 1 + i, cell);
        }
        heap.set_word(young, n, aged);
        let lost = heap.alloc_large(1 + n, heap::header(kind::ARRAY, n as u32, 0));
        for i in 0..n {
            heap.set_word(lost, 1 + i, 0);
        }
        // An old REF pointing at it: storing a non-nursery value records nothing.
        let old_ref = heap.try_alloc(2, heap::header(kind::REF, 1, 0)).unwrap();
        heap.set_word(old_ref, 1, young);
        let mut roots = [aged];
        let mut still = Vec::new();
        unsafe { collect_minor(&mut heap, 6, &slots_of(&mut roots), &[young, lost], &mut still, &SelectorTable::default()) };
        assert_eq!(heap.word(old_ref, 1), young);
        assert_eq!(heap.region.flag(young), heap::space::LARGE);
        assert_eq!(heap.region.flag(lost), heap::space::LARGE, "only a major collection frees it");
        let cell2 = heap.word(young, 1);
        assert!(heap.contains(cell2), "the referent was promoted");
        assert!((1..n).all(|i| heap.word(young, i) == cell2));
        assert_eq!(heap.word(young, n), roots[0]);
        assert!(roots[0].wrapping_sub(heap.surv_base(1)) < 4096 * 8, "the rooted cell aged");
        assert_eq!(still, vec![young], "the large object refers to a young one");
        // More minor collections leave it alone.
        for _ in 0..3 {
            unsafe { collect_minor(&mut heap, 0, &[], &[], &mut Vec::new(), &SelectorTable::default()) };
            assert_eq!(heap.region.flag(young), heap::space::LARGE);
        }
        assert_eq!(heap.large.len(), 3);
        // A major collection frees the unreachable one, and keeps the one the REF holds.
        heap.surv_cur = 1;
        heap.surv_used = 0;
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
            unsafe { collect_minor(&mut heap, 0, &[], &[], &mut Vec::new(), &SelectorTable::default()) };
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
            unsafe { collect_major(&mut heap, &slots, 0, &SelectorTable::default(), workers, None) };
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
    fn parallel_minor_ages_survivors_and_tracks_duplicate_remembered_objects() {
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
        let mut still = Vec::new();
        let selectors = SelectorTable::default();
        let used = unsafe {
            collect_minor_with_workers(&mut heap, at, &slots_of(&mut roots), &[old; 32],
                &mut still, &selectors, 8)
        };
        assert!((16 * 3..=17 * 3).contains(&used));
        let shared = roots[0];
        assert_eq!(heap.word(shared, 2), shared);
        assert!(roots[..128].iter().all(|&root| root == shared));
        assert!((1..2049).all(|i| heap.word(old, i) == shared));
        if heap.contains(shared) {
            assert!(still.is_empty());
        } else {
            assert_eq!(still, [old]);
        }

        heap.surv_cur = 1;
        heap.surv_used = used;
        let mut retained = Vec::new();
        let used = unsafe {
            collect_minor_with_workers(&mut heap, 0, &slots_of(&mut roots), &still,
                &mut retained, &selectors, 8)
        };
        assert_eq!(used, 0);
        assert!(retained.is_empty());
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
                let selector = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
                heap.set_word(selector, 1, code);
                heap.set_word(selector, 2, pair);
                // All worker batches start at a triple boundary. Each scrutinee is
                // already forwarded when the worker reaches its selector.
                roots.extend([pair, selector, value]);
            }
            let mut roots = roots.repeat(8);
            unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, workers, None) };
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
                        let selector = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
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
                unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, workers, None) };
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
                selector = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
                heap.set_word(selector, 1, code);
                heap.set_word(selector, 2, pair);
            }
            let mut roots = if target_first { [target, selector] } else { [selector, target] };
            // Repeated batches give each worker both roots.
            let slots = slots_of(&mut roots).repeat(8);
            unsafe { collect_major(&mut heap, &slots, 0, &table, workers, None) };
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
        let selector = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(selector, 1, code);
        heap.set_word(selector, 2, pair);
        let cycle = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
        let cycle2 = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
        heap.set_word(cycle, 1, cycle2);
        heap.set_word(cycle2, 1, cycle);
        let mut roots = [selector, value, cycle, cycle2].repeat(128);
        let table = SelectorTable::new(&[(code, 1, 1)]);
        unsafe { collect_major(&mut heap, &slots_of(&mut roots), 0, &table, 8, None) };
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
        let inner_sel = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(inner_sel, 1, sel_code);
        heap.set_word(inner_sel, 2, outer_pair);
        let outer_sel = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(outer_sel, 1, sel_code);
        heap.set_word(outer_sel, 2, inner_sel);

        let table = SelectorTable::new(&[(sel_code, 1, 1)]);
        // Wait: outer_sel captures inner_sel (a THUNK, not a CON yet), so let's test direct selector
        // on `pair` (resolved in 1 step) and chained `sel2 -> sel1 -> kept` where `pair` holds `sel1`.
        let sel1 = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(sel1, 1, sel_code);
        heap.set_word(sel1, 2, pair);
        let pair2 = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
        heap.set_word(pair2, 1, sel1);
        heap.set_word(pair2, 2, dead_list);
        let sel2 = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(sel2, 1, sel_code);
        heap.set_word(sel2, 2, pair2);

        let _ = outer_sel;
        let mut roots = [sel2];
        unsafe { collect_with_selectors(&mut heap, &slots_of(&mut roots), 0, 0, &table, None) };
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
        let cyc_sel = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(cyc_sel, 1, sel_code);
        heap.set_word(cyc_sel, 2, cyc_pair);
        heap.set_word(cyc_pair, 1, cyc_sel);
        heap.set_word(cyc_pair, 2, one);
        // Constructor mismatch: selector expects con_id = 1, scrutinee has con_id = 7.
        let wrong_con = heap.try_alloc(3, heap::header(kind::CON, 2, 7)).unwrap();
        heap.set_word(wrong_con, 1, one);
        heap.set_word(wrong_con, 2, one);
        let wrong_sel = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
        heap.set_word(wrong_sel, 1, sel_code);
        heap.set_word(wrong_sel, 2, wrong_con);

        let table = SelectorTable::new(&[(sel_code, 1, 1)]);
        let mut roots = [cyc_sel, wrong_sel];
        unsafe { collect_with_selectors(&mut heap, &slots_of(&mut roots), 0, 0, &table, None) };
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

    #[test]
    fn thunk_once_preserved_and_selector_shortcut_across_gc() {
        for workers in [1, 2] {
            let mut heap = Heap::new(4096);
            let boxed = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
            heap.set_word(boxed, 1, 999);
            // THUNK_ONCE with 1 boxed capture + 2 trailing raw captures: THUNK_ONCE_BIT must stay set,
            // boxed capture must be evacuated, and raw captures must stay verbatim.
            let once_hdr = heap::closure_header(kind::THUNK, 4, 2, 0) | heap::THUNK_ONCE_BIT;
            let thunk = heap.try_alloc(5, once_hdr).unwrap();
            heap.set_word(thunk, 1, 0x1111_2222);
            heap.set_word(thunk, 2, boxed);
            heap.set_word(thunk, 3, boxed); // raw word matching heap address — must stay verbatim
            heap.set_word(thunk, 4, 0xfeed_face_1234_5678);

            // Also test a THUNK_ONCE selector thunk is still shortcutted by GC.
            let con_hdr = heap::header(kind::CON, 2, 42);
            let pair = heap.try_alloc(3, con_hdr).unwrap();
            heap.set_word(pair, 1, boxed);
            heap.set_word(pair, 2, boxed);
            let sel_code = 0x5555_6666;
            let sel_once_hdr = SELECTOR_THUNK_HDR | heap::THUNK_ONCE_BIT;
            let sel = heap.try_alloc(3, sel_once_hdr).unwrap();
            heap.set_word(sel, 1, sel_code);
            heap.set_word(sel, 2, pair);
            let selectors = SelectorTable::new(&[(sel_code, 42, 1)]);

            let mut roots = [thunk, sel];
            let ptrs: Vec<*mut Word> = roots.iter_mut().map(|r| r as *mut Word).collect();
            unsafe { collect_major(&mut heap, &ptrs, 0, &selectors, workers, None) };
            let moved_thunk = roots[0];
            assert_ne!(moved_thunk, thunk, "workers={workers}");
            assert_eq!(heap.word(moved_thunk, 0), once_hdr, "workers={workers}");
            assert_eq!(heap.word(moved_thunk, 1), 0x1111_2222, "workers={workers}");
            let moved_boxed = heap.word(moved_thunk, 2);
            assert_ne!(moved_boxed, boxed, "workers={workers}");
            assert_eq!(heap.word(moved_boxed, 1), 999, "workers={workers}");
            assert_eq!(heap.word(moved_thunk, 3), boxed, "workers={workers}");
            assert_eq!(heap.word(moved_thunk, 4), 0xfeed_face_1234_5678, "workers={workers}");
            // Selector THUNK_ONCE was shortcutted directly to the moved `boxed` Int!
            assert_eq!(roots[1], moved_boxed, "workers={workers}");
        }
    }

    #[test]
    fn minor_route_matches_young_layout() {
        let mut heap = Heap::new(4096);
        heap.set_nursery(4096, 4096);
        let span = (heap.nursery_max as Word) * 8;
        let nursery = heap.nursery;
        let surv0 = heap.surv_base(0);
        let surv1 = heap.surv_base(1);
        let old = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
        for (surv_cur, direct, promote_surv) in [
            (0, false, true),
            (0, true, true),
            (0, false, false),
            (1, false, true),
            (1, true, true),
            (1, false, false),
        ] {
            let r = MinorRoute::new(nursery, span, surv_cur, direct, promote_surv);
            let want_nursery = if direct { R_OLD } else { R_SURV };
            let want_surv = if promote_surv { R_OLD } else { R_SURV };
            assert_eq!(r.route(nursery), want_nursery);
            assert_eq!(r.route(nursery + span - 8), want_nursery);
            assert_eq!(r.route(surv0), if surv_cur == 0 { want_surv } else { R_NONE });
            assert_eq!(r.route(surv0 + span - 8), if surv_cur == 0 { want_surv } else { R_NONE });
            assert_eq!(r.route(surv1), if surv_cur == 1 { want_surv } else { R_NONE });
            assert_eq!(r.route(surv1 + span - 8), if surv_cur == 1 { want_surv } else { R_NONE });
            assert_eq!(r.route(old), R_NONE);
            assert_eq!(r.route(0), R_NONE);
            assert_eq!(r.route(nursery.wrapping_sub(8)), R_NONE);
            assert_eq!(r.route(surv1 + span), R_NONE);
        }
    }

    #[test]
    fn deferred_tenuring_keeps_young_cohort_until_tenure_words() {
        for workers in [1, 4] {
            let init = 1 << 19; // 4 MB
            let max = 1 << 20;  // 8 MB
            let mut heap = Heap::new(1 << 20);
            heap.set_nursery(init, max);
            let mut at = 0;
            let cell = con_in(&heap, &mut at, 11, 22);
            let mut roots = [cell];
            let mut still = Vec::new();
            let selectors = SelectorTable::default();

            // GC 1 (4 MB allocated): cell moves from nursery to surv1; surv_age_words = 4 MB.
            let surv1 = unsafe {
                collect_minor_with_workers(&mut heap, init, &slots_of(&mut roots), &[], &mut still, &selectors, workers)
            };
            heap.surv_cur = 1;
            heap.surv_used = surv1;
            assert_eq!(surv1, 3);
            assert_eq!(heap.surv_age_words, init);
            assert!(!heap.contains(roots[0]), "cell stays young after first 4 MB GC");

            // GC 2 (another 4 MB allocated): surv_age_words (4 MB) < TENURE_WORDS (8 MB),
            // so cell stays in survivor space (surv0) instead of promoting prematurely.
            let surv2 = unsafe {
                collect_minor_with_workers(&mut heap, init, &slots_of(&mut roots), &[], &mut still, &selectors, workers)
            };
            heap.surv_cur = 0;
            heap.surv_used = surv2;
            assert_eq!(surv2, 3);
            assert_eq!(heap.surv_age_words, 2 * init);
            assert!(!heap.contains(roots[0]), "cell stays young until cohort reaches TENURE_WORDS");
            assert_eq!(heap.word(roots[0], 1), 11);
            assert_eq!(heap.word(roots[0], 2), 22);

            // GC 3: surv_age_words (8 MB) >= TENURE_WORDS -> cell promotes to old space.
            let surv3 = unsafe {
                collect_minor_with_workers(&mut heap, init, &slots_of(&mut roots), &[], &mut still, &selectors, workers)
            };
            heap.surv_cur = 1;
            heap.surv_used = surv3;
            assert_eq!(surv3, 0);
            assert_eq!(heap.surv_age_words, 0);
            assert!(heap.contains(roots[0]), "cell promotes once cohort reaches TENURE_WORDS");
            assert_eq!(heap.word(roots[0], 1), 11);
            assert_eq!(heap.word(roots[0], 2), 22);
        }
    }

    #[test]
    fn indirection_chains_lassos_and_selector_bridges_work_serial_and_parallel() {
        for workers in [1, 8] {
            let mut heap = Heap::new(256);
            // 6-, 7-, and 8-word constructors to exercise inline copy arms.
            let mut big_objs = Vec::new();
            for total in [6u32, 7, 8] {
                let fields = total - 1;
                let con = heap.try_alloc(total as usize, heap::header(kind::CON, fields, total)).unwrap();
                for f in 1..=fields {
                    let v = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
                    heap.set_word(v, 1, (total * 100 + f) as Word);
                    heap.set_word(con, f as usize, v);
                }
                // Wrap in a 3-hop IND chain.
                let mut cur = con;
                for _ in 0..3 {
                    let ind = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
                    heap.set_word(ind, 1, cur);
                    cur = ind;
                }
                big_objs.push(cur);
            }
            // IND -> selector thunk -> value.
            let val = heap.try_alloc(2, heap::header(kind::INT, 1, 0)).unwrap();
            heap.set_word(val, 1, 12345);
            let pair = heap.try_alloc(3, heap::header(kind::CON, 2, 1)).unwrap();
            heap.set_word(pair, 1, val);
            heap.set_word(pair, 2, 0);
            let sel_code: Word = 0x3333_0000;
            let sel = heap.try_alloc(3, SELECTOR_THUNK_HDR).unwrap();
            heap.set_word(sel, 1, sel_code);
            heap.set_word(sel, 2, pair);
            let ind_to_sel = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
            heap.set_word(ind_to_sel, 1, sel);
            // Lasso into a 2-cycle: entry -> a -> b -> a.
            let cyc_a = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
            let cyc_b = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
            let lasso = heap.try_alloc(2, heap::header(kind::IND, 1, 0)).unwrap();
            heap.set_word(cyc_a, 1, cyc_b);
            heap.set_word(cyc_b, 1, cyc_a);
            heap.set_word(lasso, 1, cyc_a);

            let table = SelectorTable::new(&[(sel_code, 1, 1)]);
            let mut roots = [big_objs[0], big_objs[1], big_objs[2], ind_to_sel, val, lasso].repeat(64);
            let slots = slots_of(&mut roots);
            unsafe { collect_major(&mut heap, &slots, 0, &table, workers, None) };
            for chunk in roots.chunks_exact(6) {
                for (idx, total) in [6u32, 7, 8].into_iter().enumerate() {
                    let obj = chunk[idx];
                    assert_eq!(obj, roots[idx], "workers={workers} shared CON {total}");
                    assert_eq!(heap::kind_of(heap.word(obj, 0)), kind::CON);
                    assert_eq!(heap::size_of(heap.word(obj, 0)), total - 1);
                    for f in 1..total {
                        let field_int = heap.word(obj, f as usize);
                        assert_eq!(heap.word(field_int, 1), (total * 100 + f) as Word);
                    }
                }
                assert_eq!(chunk[3], roots[4], "workers={workers} IND->selector resolves to val");
                assert_eq!(heap.word(chunk[3], 1), 12345);
                assert_eq!(heap::kind_of(heap.word(chunk[5], 0)), kind::IND, "workers={workers} lasso stays IND");
            }
        }
    }
}
