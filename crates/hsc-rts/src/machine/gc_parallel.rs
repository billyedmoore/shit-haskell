//! Parallel evacuation for major and minor collections. Each worker bump-allocates and scans its own
//! current old block and survivor chunk. The queue shares unscanned ranges, with exactly one scanner per field.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, AtomicU8, AtomicUsize, Ordering::*};
use std::sync::{Condvar, Mutex, OnceLock};

use super::{heap, kind, pool, space, CafRef, Heap, MinorRoute, Notes, SelectorTable, Word};
use super::{is_selector_thunk_hdr, R_LARGE, R_NONE, R_OLD, R_PIN, SELECTOR_THUNK_HDR};

pub(super) fn workers_for(words: usize) -> usize {
    static LIMIT: OnceLock<usize> = OnceLock::new();
    const WORDS_PER_WORKER: usize = 128 * 1024;
    let limit = *LIMIT.get_or_init(|| {
        std::env::var("HSC_GC_THREADS").ok()
            .and_then(|v| v.parse::<usize>().ok())
            .map(|n| n.clamp(1, 64))
            .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, |n| n.get().min(8)))
    });
    (words / WORDS_PER_WORKER).clamp(1, limit)
}

/// A source header is replaced by CLAIMED, then by a forwarding word. In the parallel
/// collector the source payload stays immutable, even while a selector examines it.
const CLAIMED: Word = Word::MAX;

fn forwarding(to: Word) -> Word {
    // Native user addresses fit in 56 bits, including on x86-64 with five-level paging.
    debug_assert!(to <= Word::MAX >> 8 && to & 7 == 0);
    (to << 8) | kind::FORWARD as Word
}

fn forwarding_alias(to: Word, fkind: u8) -> Word {
    debug_assert!(to <= Word::MAX >> 8);
    debug_assert!(fkind == kind::FORWARD_IND || fkind == kind::FORWARD_SELECTOR);
    (to << 8) | fkind as Word
}

#[derive(Clone, Copy)]
enum Scan {
    Objects { start: Word, end: Word, old: bool },
    Fields { object: Word, start: Word, count: usize, defer: bool },
}

struct Work {
    queue: VecDeque<Scan>,
    /// Workers processing roots, scanning, or holding an unpublished part of their block.
    active: usize,
    /// Workers currently sleeping on `Shared::ready`.
    waiters: usize,
}

struct Shared<'a> {
    heap: Mutex<&'a mut Heap>,
    flags: &'a [AtomicU8],
    base: Word,
    bytes: Word,
    route: [u8; 16],
    minor: MinorRoute,
    selectors: &'a SelectorTable,
    work: Mutex<Work>,
    /// Lock-free mirror of `Work::waiters` so active workers skip mutex acquisition when
    /// no peer is idle.
    waiters: AtomicUsize,
    ready: Condvar,
    workers: usize,
    surv_next: AtomicU64,
    surv_end: Word,
    young: (Word, Word),
    survivors: Mutex<Survivors>,
    /// A major collection collecting CAFs: the code of the functions and thunks scanned is
    /// looked up (`Cafs::reach_parallel` lock-free, or `Cafs::reach` under `caf_lock` when tracing)
    /// and the slots it lists are evacuated.
    caf: Option<CafRef>,
    caf_lock: Mutex<()>,
}

#[derive(Default)]
pub(super) struct Survivors {
    pub words: usize,
    pub rem_promoted: usize,
    pub remembered: Vec<Word>,
    deferred: Vec<(Word, Word)>,
    /// Slots of globals listed by the code of large functions or thunks: roots for one more
    /// copy (as addresses).
    pub late: Vec<Word>,
    /// Whether any large object was split across field ranges (the only way `remembered` can
    /// receive duplicate object addresses across workers).
    had_large_split: bool,
}

#[derive(Clone, Copy, Default)]
struct Range {
    scan: Word,
    free: Word,
    limit: Word,
}

impl Range {
    fn new(start: Word, limit: Word) -> Self {
        Self { scan: start, free: start, limit }
    }

    #[inline(always)]
    fn reserve(&mut self, bytes: Word) -> Option<Word> {
        let addr = self.free;
        if addr + bytes > self.limit {
            return None;
        }
        self.free += bytes;
        Some(addr)
    }

    fn share_pending(&mut self, shared: &Shared<'_>, old: bool) {
        if self.scan < self.free {
            shared.offer(Scan::Objects { start: self.scan, end: self.free, old });
            self.scan = self.free;
        }
    }

    /// Share roughly the first half of the pending range on an exact object boundary,
    /// leaving the second half for the local worker so it continues scanning without
    /// immediately reacquiring the work-queue mutex.
    #[cold]
    unsafe fn share_half(&mut self, shared: &Shared<'_>, old: bool) {
        let pending = self.free - self.scan;
        let target = self.scan + (pending >> 1);
        let mut mid = self.scan;
        while mid < target {
            let h = *(mid as *const Word);
            mid += 8 * heap::total_words(h) as Word;
        }
        if mid > self.scan && mid < self.free {
            shared.offer(Scan::Objects { start: self.scan, end: mid, old });
            self.scan = mid;
        }
    }
}

impl Shared<'_> {
    fn offer(&self, scan: Scan) {
        let wake = {
            let mut work = self.work.lock().unwrap();
            work.queue.push_back(scan);
            work.waiters > 0
        };
        if wake {
            self.ready.notify_one();
        }
    }

    /// Called only after completing all local work. The last idle worker establishes
    /// termination: there is nobody left who could publish more to an empty queue.
    fn take(&self) -> Option<Scan> {
        let mut work = self.work.lock().unwrap();
        work.active -= 1;
        loop {
            if let Some(scan) = work.queue.pop_front() {
                work.active += 1;
                return Some(scan);
            }
            if work.active == 0 {
                self.ready.notify_all();
                return None;
            }
            work.waiters += 1;
            self.waiters.fetch_add(1, Relaxed);
            work = self.ready.wait(work).unwrap();
            self.waiters.fetch_sub(1, Relaxed);
            work.waiters -= 1;
        }
    }

    #[inline(always)]
    fn route<const MINOR: bool>(&self, addr: Word) -> u8 {
        if MINOR {
            return self.minor.route(addr);
        }
        let offset = addr.wrapping_sub(self.base);
        if offset >= self.bytes {
            return R_NONE;
        }
        // SAFETY: the flag table covers the whole reservation.
        let flag = unsafe { self.flags.get_unchecked((offset >> heap::BLOCK_SHIFT) as usize) };
        self.route[flag.load(Relaxed) as usize]
    }
}

/// Root slots can be repeated (e.g. by different stack walks). All accesses during the job
/// are atomic, and evacuating a value that was already updated in place returns that value.
struct Roots<'a>(&'a [*mut Word], &'a [*mut Word]);

// SAFETY: copy requires that the slots are writable, aligned and outside the heap, with
// no external accesses for the duration of the collection. The pointer list is immutable.
unsafe impl Sync for Roots<'_> {}

impl Roots<'_> {
    unsafe fn visit<const MINOR: bool>(&self, worker: &mut Worker<'_, '_>, id: usize) {
        for roots in [self.0, self.1] {
            let chunk = roots.len().div_ceil(worker.shared.workers);
            let start = (id * chunk).min(roots.len());
            let end = (start + chunk).min(roots.len());
            for &slot in &roots[start..end] {
                let slot = AtomicU64::from_ptr(slot);
                let old = slot.load(Relaxed);
                let new = worker.evacuate::<MINOR>(old, false);
                if new != old {
                    slot.store(new, Relaxed);
                }
            }
        }
    }
}

#[derive(Default)]
pub(super) struct Young<'a> {
    pub survivor: (Word, Word),
    pub bounds: (Word, Word),
    pub remembered: &'a [Word],
}

/// # Safety
/// The mutator is stopped. Root slots satisfy the contract on Roots. All in-heap pointers
/// refer to whole objects. The routes target disjoint from- and to-spaces. Remembered
/// objects are old and writable.
pub(super) unsafe fn copy<const MINOR: bool>(
    heap: &mut Heap,
    roots: &[*mut Word],
    extra: &[*mut Word],
    route: [u8; 16],
    minor: MinorRoute,
    selectors: &SelectorTable,
    young: Young<'_>,
    team: &pool::Team<'_>,
    caf: Option<CafRef>,
) -> Survivors {
    let workers = team.len();
    let flags = heap.region.flags.clone();
    // Worker 0 can finish filling the previously current old block. Detach it so each
    // worker can append its blocks under the same lock, including this block once spent.
    let old_tail = heap.old.pop().map(|b| (b, Range::new(heap.old_free, heap.old_lim)));
    let shared = Shared {
        base: heap.region.base,
        bytes: heap.region.bytes,
        flags: flags.as_slice(),
        route,
        minor,
        selectors,
        heap: Mutex::new(heap),
        work: Mutex::new(Work { queue: VecDeque::new(), active: workers, waiters: 0 }),
        waiters: AtomicUsize::new(0),
        ready: Condvar::new(),
        workers,
        surv_next: AtomicU64::new(young.survivor.0),
        surv_end: young.survivor.1,
        young: young.bounds,
        survivors: Mutex::new(Survivors::default()),
        caf,
        caf_lock: Mutex::new(()),
    };
    let mut remembered = young.remembered.to_vec();
    // The write barrier only removes adjacent duplicates. A field must have one scanner.
    remembered.sort_unstable();
    remembered.dedup();
    let roots = Roots(roots, extra);
    team.work(&|id| {
        let (block, old) = if id == 0 { old_tail.unwrap_or_default() } else { Default::default() };
        let mut worker = Worker {
            shared: &shared,
            block,
            old,
            survivor: Range::default(),
            result: Survivors::default(),
            notes: caf.map(|_| Notes::default()),
        };
        roots.visit::<MINOR>(&mut worker, id);
        let chunk = remembered.len().div_ceil(workers);
        let start = (id * chunk).min(remembered.len());
        for &obj in &remembered[start..(start + chunk).min(remembered.len())] {
            let h = *(obj as *const Word);
            let (first, count) = heap::pointer_fields(h);
            let defer = worker.defer_fields(h);
            if count > 512 {
                worker.share_large(obj, h, defer);
            } else if defer {
                worker.scan_fields::<MINOR, MINOR, true>(obj, obj + 8 * first as Word, count, true);
            } else {
                worker.scan_fields::<MINOR, MINOR, false>(obj, obj + 8 * first as Word, count, true);
            }
        }
        worker.work::<MINOR>();
        worker.seal_block();
        let mut survivors = shared.survivors.lock().unwrap();
        survivors.words += worker.result.words;
        survivors.rem_promoted += worker.result.rem_promoted;
        survivors.remembered.append(&mut worker.result.remembered);
        survivors.deferred.append(&mut worker.result.deferred);
        survivors.had_large_split |= worker.result.had_large_split;
    });
    let mut result = shared.survivors.into_inner().unwrap();
    for (slot, value) in result.deferred.drain(..) {
        *(slot as *mut Word) = value;
    }
    // Different ranges of one large array can each have surviving young pointers.
    if result.had_large_split {
        result.remembered.sort_unstable();
        result.remembered.dedup();
    }
    result
}

struct Worker<'s, 'h> {
    shared: &'s Shared<'h>,
    block: u32,
    old: Range,
    survivor: Range,
    result: Survivors,
    notes: Option<Notes>,
}

impl Worker<'_, '_> {
    unsafe fn work<const MINOR: bool>(&mut self) {
        loop {
            while self.survivor.scan < self.survivor.free || self.old.scan < self.old.free {
                while self.survivor.scan < self.survivor.free {
                    let obj = self.survivor.scan;
                    let h = *(obj as *const Word);
                    self.survivor.scan += 8 * heap::total_words(h) as Word;
                    self.scan_object::<MINOR, false>(obj, h);
                    if self.survivor.free - self.survivor.scan >= 8 * 1024
                        && self.shared.waiters.load(Relaxed) > 0
                    {
                        self.survivor.share_half(self.shared, false);
                    }
                }
                while self.old.scan < self.old.free {
                    let obj = self.old.scan;
                    let h = *(obj as *const Word);
                    self.old.scan += 8 * heap::total_words(h) as Word;
                    self.scan_object::<MINOR, true>(obj, h);
                    // Only lock and split our pending frontier when another worker is idle.
                    if self.old.free - self.old.scan >= 8 * 1024
                        && self.shared.waiters.load(Relaxed) > 0
                    {
                        self.old.share_half(self.shared, true);
                    }
                }
            }
            let Some(scan) = self.shared.take() else { break };
            match scan {
                Scan::Objects { mut start, end, old } => {
                    if old {
                        while start < end {
                            let h = *(start as *const Word);
                            self.scan_object::<MINOR, true>(start, h);
                            start += 8 * heap::total_words(h) as Word;
                        }
                    } else {
                        while start < end {
                            let h = *(start as *const Word);
                            self.scan_object::<MINOR, false>(start, h);
                            start += 8 * heap::total_words(h) as Word;
                        }
                    }
                }
                Scan::Fields { object, start, count, defer } => {
                    if defer {
                        self.scan_fields::<MINOR, MINOR, true>(object, start, count, true);
                    } else {
                        self.scan_fields::<MINOR, MINOR, false>(object, start, count, true);
                    }
                }
            }
        }
    }

    #[inline(always)]
    unsafe fn evacuate<const MINOR: bool>(&mut self, addr: Word, force_old: bool) -> Word {
        let tag = heap::tag_of(addr);
        let raw = heap::untag(addr);
        let route = self.shared.route::<MINOR>(raw);
        if route > R_OLD {
            if !MINOR && (route == R_LARGE || route == R_PIN) {
                self.mark(raw, route);
            }
            return addr;
        }
        let header = AtomicU64::from_ptr(raw as *mut Word);
        let h = header.load(Acquire);
        let k = heap::kind_of(h);
        if k >= kind::FORWARD_SELECTOR {
            return Self::forwarded(header, h, tag);
        }
        if k == kind::IND || is_selector_thunk_hdr(h) {
            if let Some(to) = self.shortcut::<MINOR>(raw, h, force_old) {
                let fkind = if k == kind::IND { kind::FORWARD_IND } else { kind::FORWARD_SELECTOR };
                return match header.compare_exchange(h, forwarding_alias(to, fkind), AcqRel, Acquire) {
                    Ok(_) => to,
                    Err(actual) => Self::forwarded(header, actual, tag),
                };
            }
        }
        let from_rem = MINOR && force_old && route != R_OLD;
        self.copy_object(raw, header, h, route == R_OLD || force_old, from_rem) | tag
    }

    #[inline(always)]
    fn forwarded(header: &AtomicU64, h: Word, tag: Word) -> Word {
        let h = if h == CLAIMED { Self::wait_published(header) } else { h };
        if heap::kind_of(h) == kind::FORWARD {
            (h >> 8) | tag
        } else {
            // FORWARD_IND / FORWARD_SELECTOR already encode the tagged target address.
            h >> 8
        }
    }

    #[cold]
    #[inline(never)]
    fn wait_published(header: &AtomicU64) -> Word {
        for _ in 0..64 {
            std::hint::spin_loop();
            let h = header.load(Acquire);
            if h != CLAIMED {
                return h;
            }
        }
        loop {
            std::thread::yield_now();
            let h = header.load(Acquire);
            if h != CLAIMED {
                return h;
            }
        }
    }

    /// Recover the source layout without following GC shortcuts. The destination of
    /// a real copy has the original header, and an alias records its own original kind.
    #[inline(always)]
    unsafe fn original_header<const MINOR: bool>(&self, addr: Word) -> Word {
        let object = addr as *mut Word;
        if self.shared.route::<MINOR>(addr) > R_OLD {
            return *object;
        }
        let header = AtomicU64::from_ptr(object);
        let raw = header.load(Acquire);
        let h = if raw == CLAIMED { Self::wait_published(header) } else { raw };
        let k = heap::kind_of(h);
        if k < kind::FORWARD_SELECTOR {
            return h;
        }
        match k {
            kind::FORWARD_IND => heap::header(kind::IND, 1, 0),
            kind::FORWARD_SELECTOR => SELECTOR_THUNK_HDR,
            _ => *((h >> 8) as *const Word),
        }
    }

    /// Resolve against original fields and headers even when another worker has
    /// evacuated them. Only evacuate the terminal object after checking the chain.
    #[cold]
    unsafe fn shortcut<const MINOR: bool>(&mut self, origin: Word, mut h: Word, force_old: bool) -> Option<Word> {
        let mut addr = origin;
        // Classify the object reached on the last step. Like the serial collector,
        // stop at the limit if another selector would need to be examined.
        for steps in 0..=16 {
            let next = match heap::kind_of(h) {
                kind::IND => {
                    let target = *((addr + 8) as *const Word);
                    (heap::untag(target) != addr).then_some(target)
                }
                kind::THUNK if is_selector_thunk_hdr(h) => {
                    if steps == 16 {
                        return None;
                    }
                    self.selector_field::<MINOR>(addr)
                }
                _ => None,
            };
            let Some(next) = next else {
                if addr == origin {
                    return None;
                }
                // A failed selector lookup after a successful step ends the chain
                // at that thunk, including ordinary single-capture thunks.
                let header = AtomicU64::from_ptr(addr as *mut Word);
                let route = self.shared.route::<MINOR>(addr);
                let from_rem = MINOR && force_old && route != R_OLD;
                return Some(self.copy_object(addr, header, h, route == R_OLD || force_old, from_rem));
            };
            let next_tag = heap::tag_of(next);
            let next_raw = heap::untag(next);
            if steps == 16 || next_raw == origin || next_raw == addr || next > Word::MAX >> 8 {
                return None;
            }
            let route = self.shared.route::<MINOR>(next_raw);
            if route > R_OLD {
                if !MINOR && (route == R_LARGE || route == R_PIN) {
                    self.mark(next_raw, route);
                }
                return Some(next);
            }
            if next_tag != 0 {
                // Tagged pointer is guaranteed WHNF (never IND or selector thunk): evacuate directly.
                return Some(self.evacuate::<MINOR>(next, force_old));
            }
            addr = next_raw;
            h = self.original_header::<MINOR>(addr);
        }
        None
    }

    unsafe fn selector_field<const MINOR: bool>(&self, addr: Word) -> Option<Word> {
        let (con, field) = self.shared.selectors.get(*((addr + 8) as *const Word))?;
        let mut scrutinee = *((addr + 16) as *const Word);
        for _ in 0..8 {
            if scrutinee == 0 {
                break;
            }
            let raw = heap::untag(scrutinee);
            let object = raw as *const Word;
            let h = self.original_header::<MINOR>(raw);
            match heap::kind_of(h) {
                kind::IND => scrutinee = *object.add(1),
                kind::CON => {
                    let boxed = heap::size_of(h).saturating_sub(heap::raw_captures_of(h) as u32);
                    if heap::aux_of(h) == con && (1..=boxed).contains(&field) {
                        return Some(*object.add(field as usize));
                    }
                    break;
                }
                _ => break,
            }
        }
        None
    }

    #[inline]
    unsafe fn copy_object(&mut self, addr: Word, header: &AtomicU64, h: Word, old: bool, from_rem: bool) -> Word {
        // Claim before reserving bytes. A losing worker consumes no to-space, and a winner
        // publishes before it can scan any child. In particular it never waits on a claim.
        if let Err(actual) = header.compare_exchange(h, CLAIMED, AcqRel, Acquire) {
            return Self::forwarded(header, actual, 0);
        }
        let words = heap::total_words(h);
        let bytes = 8 * words as Word;
        let survivor = if old { None } else {
            self.survivor.reserve(bytes).or_else(|| self.next_survivor(bytes))
        };
        let to = if let Some(to) = survivor {
            self.result.words += words;
            to
        } else if words > heap::LARGE_WORDS {
            if from_rem {
                self.result.rem_promoted += words;
            }
            return self.copy_large(addr, header, h, words);
        } else {
            if from_rem {
                self.result.rem_promoted += words;
            }
            self.old.reserve(bytes).unwrap_or_else(|| {
                self.next_block();
                self.old.reserve(bytes).expect("object fits into a fresh block")
            })
        };
        let dst = to as *mut Word;
        *dst = h;
        let src = (addr as *const Word).add(1);
        match words {
            2 => *dst.add(1) = *src,
            3 => *(dst.add(1) as *mut [Word; 2]) = *(src as *const [Word; 2]),
            4 => *(dst.add(1) as *mut [Word; 3]) = *(src as *const [Word; 3]),
            5 => *(dst.add(1) as *mut [Word; 4]) = *(src as *const [Word; 4]),
            6 => *(dst.add(1) as *mut [Word; 5]) = *(src as *const [Word; 5]),
            7 => *(dst.add(1) as *mut [Word; 6]) = *(src as *const [Word; 6]),
            8 => *(dst.add(1) as *mut [Word; 7]) = *(src as *const [Word; 7]),
            _ => std::ptr::copy_nonoverlapping(src, dst.add(1), words - 1),
        }
        header.store(forwarding(to), Release);
        to
    }

    #[cold]
    #[inline(never)]
    unsafe fn copy_large(&mut self, addr: Word, header: &AtomicU64, h: Word, words: usize) -> Word {
        let to = {
            let mut heap = self.shared.heap.lock().unwrap();
            let (p, n) = heap.large_group(words, space::LARGE);
            heap.large.push(p);
            heap.large_blocks += n;
            p
        };
        let dst = to as *mut Word;
        *dst = h;
        std::ptr::copy_nonoverlapping((addr as *const Word).add(1), dst.add(1), words - 1);
        header.store(forwarding(to), Release);
        self.share_large(to, h, false);
        to
    }

    #[cold]
    fn next_survivor(&mut self, bytes: Word) -> Option<Word> {
        self.survivor.share_pending(self.shared, false);
        // Chunks reduce contention. Any object too large for the space left is promoted.
        // Only initialized ranges are scanned, so an unused tail needs no filler object.
        let chunk = bytes.max(16 * 1024);
        let start = self.shared.surv_next.load(Relaxed);
        if start + bytes > self.shared.surv_end {
            return None;
        }
        let start = self.shared.surv_next.fetch_add(chunk, Relaxed);
        if start + bytes > self.shared.surv_end {
            return None;
        }
        self.survivor = Range::new(start, (start + chunk).min(self.shared.surv_end));
        self.survivor.reserve(bytes)
    }

    #[cold]
    fn next_block(&mut self) {
        self.old.share_pending(self.shared, true);
        let mut heap = self.shared.heap.lock().unwrap();
        self.seal_block_locked(&mut heap);
        let min_block = heap.region.small_chunk_end;
        self.block = heap.region.alloc_from(1, space::OLD, min_block);
        let start = heap.region.addr(self.block);
        self.old = Range::new(start, start + heap::BLOCK_BYTES as Word);
    }

    fn seal_block(&mut self) {
        if self.old.limit != 0 {
            let mut heap = self.shared.heap.lock().unwrap();
            self.seal_block_locked(&mut heap);
        }
    }

    fn seal_block_locked(&mut self, heap: &mut Heap) {
        if self.old.limit != 0 {
            let used = ((self.old.free - heap.region.addr(self.block)) / 8) as u32;
            heap.region.used[self.block as usize] = used;
            heap.old.push(self.block);
            heap.old_free = self.old.free;
            heap.old_lim = self.old.limit;
        }
    }

    #[cold]
    unsafe fn mark(&mut self, addr: Word, route: u8) {
        let b = ((addr - self.shared.base) >> heap::BLOCK_SHIFT) as usize;
        let flag = &self.shared.flags[b];
        if route == R_PIN {
            let _ = flag.compare_exchange(space::PINNED_FROM, space::PINNED, Relaxed, Relaxed);
        } else if flag.compare_exchange(space::LARGE_FROM, space::LARGE, Relaxed, Relaxed).is_ok() {
            {
                let mut heap = self.shared.heap.lock().unwrap();
                let n = heap.region.used[b];
                heap.region.set_flags(b as u32 + 1, n - 1, space::LARGE);
                heap.large.push(addr);
                heap.large_blocks += n as usize;
            }
            let h = *(addr as *const Word);
            self.share_large(addr, h, self.defer_fields(h));
        }
    }

    // The payloads of in-place constructors and indirections must stay readable
    // as they were before evacuation until every selector has been resolved.
    fn defer_fields(&self, h: Word) -> bool {
        !self.shared.selectors.is_empty() && matches!(heap::kind_of(h), kind::CON | kind::IND)
    }

    fn share_large(&mut self, addr: Word, h: Word, defer: bool) {
        self.result.had_large_split = true;
        if let Some(r) = self.shared.caf {
            if matches!(heap::kind_of(h), kind::FUN | kind::THUNK) {
                // SAFETY: a function or thunk has its code in word 1.
                let mut slots = Vec::new();
                unsafe {
                    let code = *((addr + 8) as *const Word);
                    if (*r.cafs).tracing() {
                        let _held = self.shared.caf_lock.lock().unwrap();
                        (*r.cafs).reach(code, r.globals, &mut slots);
                    } else {
                        (*r.cafs).reach_parallel(code, r.globals, &mut slots);
                    }
                }
                if !slots.is_empty() {
                    self.shared.survivors.lock().unwrap().late.extend(slots.into_iter().map(|s| s as Word));
                }
            }
        }
        let (first, count) = heap::pointer_fields(h);
        let chunk = count.div_ceil(4 * self.shared.workers).max(512);
        for offset in (0..count).step_by(chunk) {
            self.shared.offer(Scan::Fields {
                object: addr,
                start: addr + 8 * (first + offset) as Word,
                count: chunk.min(count - offset),
                defer,
            });
        }
    }

    #[inline(always)]
    unsafe fn scan_object<const MINOR: bool, const OLD: bool>(&mut self, addr: Word, h: Word) {
        let k = heap::kind_of(h);
        if k == kind::CON {
            let size = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x7f) as usize;
            let ptrs = size.saturating_sub(raw);
            if ptrs == 0 {
                return;
            }
            if MINOR && OLD {
                self.scan_fields::<true, true, false>(addr, addr + 8, ptrs, true);
            } else {
                self.scan_fields::<MINOR, false, false>(addr, addr + 8, ptrs, OLD);
            }
            return;
        }
        if k <= kind::CHAR {
            // INT (2), DOUBLE (3), CHAR (4): no pointer fields, never a CAF carrier.
            return;
        }
        if k == kind::FUN || k == kind::THUNK {
            if !MINOR {
                if let Some(n) = self.notes.as_mut() {
                    if let Some(code) = n.fresh(h, addr as *const Word) {
                        self.reach(code);
                    }
                }
            }
            let size = ((h >> 8) & 0xffff) as usize;
            let raw = ((h >> 24) & 0x3f) as usize;
            let ptrs = size.saturating_sub(1 + raw);
            if ptrs == 0 {
                return;
            }
            if MINOR && OLD {
                self.scan_fields::<true, true, false>(addr, addr + 16, ptrs, true);
            } else {
                self.scan_fields::<MINOR, false, false>(addr, addr + 16, ptrs, OLD);
            }
            return;
        }
        let (first, count) = heap::pointer_fields(h);
        if count == 0 {
            return;
        }
        if MINOR && OLD {
            self.scan_fields::<true, true, false>(addr, addr + 8 * first as Word, count, true);
        } else {
            self.scan_fields::<MINOR, false, false>(addr, addr + 8 * first as Word, count, OLD);
        }
    }

    /// The code `code` can run: the slots of the globals its table lists that were not kept yet
    /// are evacuated (each by the one worker that marked it kept).
    #[cold]
    #[inline(never)]
    unsafe fn reach(&mut self, code: Word) {
        let Some(r) = self.shared.caf else { return };
        let mut slots = Vec::new();
        if (*r.cafs).tracing() {
            let _held = self.shared.caf_lock.lock().unwrap();
            (*r.cafs).reach(code, r.globals, &mut slots);
        } else {
            (*r.cafs).reach_parallel(code, r.globals, &mut slots);
        }
        for slot in slots {
            let slot = AtomicU64::from_ptr(slot);
            let old = slot.load(Relaxed);
            let new = self.evacuate::<false>(old, false);
            if new != old {
                slot.store(new, Relaxed);
            }
        }
    }

    #[inline(always)]
    unsafe fn scan_fields<const MINOR: bool, const CHECK_YOUNG: bool, const DEFER: bool>(
        &mut self,
        object: Word,
        start: Word,
        count: usize,
        old: bool,
    ) {
        let young_lo = self.shared.young.0;
        let young_len = self.shared.young.1;
        let at = start as *mut Word;
        if !DEFER && count == 1 {
            let from = *at;
            let to = self.evacuate::<MINOR>(from, old);
            if to != from {
                *at = to;
            }
            if CHECK_YOUNG && to.wrapping_sub(young_lo) < young_len {
                self.result.remembered.push(object);
            }
            return;
        }
        if !DEFER && count == 2 {
            let from0 = *at;
            let to0 = self.evacuate::<MINOR>(from0, old);
            if to0 != from0 {
                *at = to0;
            }
            let from1 = *at.add(1);
            let to1 = self.evacuate::<MINOR>(from1, old);
            if to1 != from1 {
                *at.add(1) = to1;
            }
            if CHECK_YOUNG
                && (to0.wrapping_sub(young_lo) < young_len
                    || to1.wrapping_sub(young_lo) < young_len)
            {
                self.result.remembered.push(object);
            }
            return;
        }
        let mut keep = false;
        for i in 0..count {
            let slot = at.add(i);
            let from = *slot;
            let to = self.evacuate::<MINOR>(from, old);
            if to != from {
                if !DEFER {
                    *slot = to;
                } else {
                    self.result.deferred.push((slot as Word, to));
                }
            }
            if CHECK_YOUNG {
                keep |= to.wrapping_sub(young_lo) < young_len;
            }
        }
        if CHECK_YOUNG && keep {
            self.result.remembered.push(object);
        }
    }
}
