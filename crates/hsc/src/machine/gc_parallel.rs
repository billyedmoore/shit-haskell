//! Parallel evacuation for major and minor collections. Each worker bump-allocates and scans its own
//! current old block and survivor chunk. The queue shares unscanned ranges, with exactly one scanner per field.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, AtomicU8, Ordering::*};
use std::sync::{Condvar, Mutex, OnceLock};

use super::{heap, kind, pool, space, Heap, SelectorTable, Word};
use super::{R_LARGE, R_NONE, R_OLD, R_PIN, THUNK1_HDR};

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
    debug_assert!(to <= Word::MAX >> 8);
    (to << 8) | kind::FORWARD as Word
}

#[derive(Clone, Copy)]
enum Scan {
    Objects { start: Word, end: Word, old: bool },
    Fields { object: Word, start: Word, count: usize },
}

struct Work {
    queue: VecDeque<Scan>,
    /// Workers processing roots, scanning, or holding an unpublished part of their block.
    active: usize,
}

struct Shared<'a> {
    heap: Mutex<&'a mut Heap>,
    flags: &'a [AtomicU8],
    base: Word,
    bytes: Word,
    route: [u8; 16],
    selectors: &'a SelectorTable,
    work: Mutex<Work>,
    ready: Condvar,
    workers: usize,
    surv_next: AtomicU64,
    surv_end: Word,
    young: (Word, Word),
    survivors: Mutex<Survivors>,
}

#[derive(Default)]
pub(super) struct Survivors {
    pub words: usize,
    pub remembered: Vec<Word>,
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
}

impl Shared<'_> {
    fn offer(&self, scan: Scan) {
        self.work.lock().unwrap().queue.push_back(scan);
        self.ready.notify_one();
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
            work = self.ready.wait(work).unwrap();
        }
    }

    #[inline]
    fn route(&self, addr: Word) -> u8 {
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
struct Roots<'a>(&'a [*mut Word]);

// SAFETY: copy requires that the slots are writable, aligned and outside the heap, with
// no external accesses for the duration of the collection. The pointer list is immutable.
unsafe impl Sync for Roots<'_> {}

impl Roots<'_> {
    unsafe fn visit(&self, worker: &mut Worker<'_, '_>, id: usize) {
        let chunk = self.0.len().div_ceil(worker.shared.workers);
        let start = (id * chunk).min(self.0.len());
        let end = (start + chunk).min(self.0.len());
        for &slot in &self.0[start..end] {
            let slot = AtomicU64::from_ptr(slot);
            slot.store(worker.evacuate(slot.load(Relaxed), false), Relaxed);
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
pub(super) unsafe fn copy(
    heap: &mut Heap,
    roots: &[*mut Word],
    route: [u8; 16],
    selectors: &SelectorTable,
    young: Young<'_>,
    team: pool::Team<'_>,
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
        selectors,
        heap: Mutex::new(heap),
        work: Mutex::new(Work { queue: VecDeque::new(), active: workers }),
        ready: Condvar::new(),
        workers,
        surv_next: AtomicU64::new(young.survivor.0),
        surv_end: young.survivor.1,
        young: young.bounds,
        survivors: Mutex::new(Survivors::default()),
    };
    let mut remembered = young.remembered.to_vec();
    // The write barrier only removes adjacent duplicates. A field must have one scanner.
    remembered.sort_unstable();
    remembered.dedup();
    let roots = Roots(roots);
    team.work(&|id| {
        let (block, old) = if id == 0 { old_tail.unwrap_or_default() } else { Default::default() };
        let mut worker = Worker {
            shared: &shared,
            block,
            old,
            survivor: Range::default(),
            result: Survivors::default(),
        };
        roots.visit(&mut worker, id);
        let chunk = remembered.len().div_ceil(workers);
        let start = (id * chunk).min(remembered.len());
        for &obj in &remembered[start..(start + chunk).min(remembered.len())] {
            let h = *(obj as *const Word);
            if heap::pointer_fields(h).1 > 512 {
                worker.share_large(obj, h);
            } else {
                worker.scan_object(obj, h, true);
            }
        }
        worker.work();
        worker.seal_block();
        let mut survivors = shared.survivors.lock().unwrap();
        survivors.words += worker.result.words;
        survivors.remembered.append(&mut worker.result.remembered);
    });
    let mut result = shared.survivors.into_inner().unwrap();
    // Different ranges of one large array can each have surviving young pointers.
    result.remembered.sort_unstable();
    result.remembered.dedup();
    result
}

struct Worker<'s, 'h> {
    shared: &'s Shared<'h>,
    block: u32,
    old: Range,
    survivor: Range,
    result: Survivors,
}

impl Worker<'_, '_> {
    unsafe fn work(&mut self) {
        loop {
            while self.survivor.scan < self.survivor.free || self.old.scan < self.old.free {
                while self.survivor.scan < self.survivor.free {
                    let obj = self.survivor.scan;
                    let h = *(obj as *const Word);
                    self.survivor.scan += 8 * heap::total_words(h) as Word;
                    self.scan_object(obj, h, false);
                }
                while self.old.scan < self.old.free {
                    let obj = self.old.scan;
                    let h = *(obj as *const Word);
                    self.old.scan += 8 * heap::total_words(h) as Word;
                    self.scan_object(obj, h, true);
                    // Share a wide frontier even when it hasn't filled a block yet.
                    if self.old.free - self.old.scan >= 1024 * 8 {
                        self.old.share_pending(self.shared, true);
                    }
                }
            }
            let Some(scan) = self.shared.take() else { break };
            match scan {
                Scan::Objects { mut start, end, old } => {
                    while start < end {
                        let h = *(start as *const Word);
                        self.scan_object(start, h, old);
                        start += 8 * heap::total_words(h) as Word;
                    }
                }
                Scan::Fields { object, start, count } => self.scan_fields(object, start, count, true),
            }
        }
    }

    #[inline]
    unsafe fn evacuate(&mut self, addr: Word, force_old: bool) -> Word {
        let route = self.shared.route(addr);
        if route > R_OLD {
            if route == R_LARGE || route == R_PIN {
                self.mark(addr, route);
            }
            return addr;
        }
        let header = AtomicU64::from_ptr(addr as *mut Word);
        let h = header.load(Acquire);
        if heap::kind_of(h) == kind::FORWARD {
            return Self::forwarded(header, h);
        }
        if heap::kind_of(h) == kind::IND || h == THUNK1_HDR {
            if let Some(to) = self.shortcut(addr, h, force_old) {
                return match header.compare_exchange(h, forwarding(to), AcqRel, Acquire) {
                    Ok(_) => to,
                    Err(actual) => Self::forwarded(header, actual),
                };
            }
        }
        self.copy_object(addr, header, h, route == R_OLD || force_old)
    }

    fn forwarded(header: &AtomicU64, mut h: Word) -> Word {
        if h == CLAIMED {
            for _ in 0..64 {
                std::hint::spin_loop();
                h = header.load(Acquire);
                if h != CLAIMED {
                    return h >> 8;
                }
            }
            while h == CLAIMED {
                std::thread::yield_now();
                h = header.load(Acquire);
            }
        }
        h >> 8
    }

    /// Try to skip a bounded chain of indirections and selectors. No source is claimed
    /// while following pointers, so cycles cannot deadlock workers.
    #[cold]
    unsafe fn shortcut(&mut self, origin: Word, mut h: Word, force_old: bool) -> Option<Word> {
        let mut addr = origin;
        for _ in 0..16 {
            let next = match heap::kind_of(h) {
                kind::IND => *((addr + 8) as *const Word),
                kind::THUNK if h == THUNK1_HDR => {
                    match self.selector_field(addr) {
                        Some(target) => target,
                        None => break,
                    }
                }
                _ => break,
            };
            if next == origin || next == addr || next > Word::MAX >> 8 {
                return None;
            }
            let route = self.shared.route(next);
            if route > R_OLD {
                if route == R_LARGE || route == R_PIN {
                    self.mark(next, route);
                }
                return Some(next);
            }
            addr = next;
            let header = AtomicU64::from_ptr(addr as *mut Word);
            h = header.load(Acquire);
            if heap::kind_of(h) == kind::FORWARD {
                return Some(Self::forwarded(header, h));
            }
            if heap::kind_of(h) != kind::IND && h != THUNK1_HDR {
                return Some(self.copy_object(addr, header, h, route == R_OLD || force_old));
            }
        }
        // Preserve the original object when a chain cannot be resolved within the bound.
        None
    }

    unsafe fn selector_field(&self, addr: Word) -> Option<Word> {
        let (con, field) = self.shared.selectors.get(*((addr + 8) as *const Word))?;
        let mut scrutinee = *((addr + 16) as *const Word);
        for _ in 0..8 {
            if scrutinee == 0 {
                break;
            }
            let mut object = scrutinee as *mut Word;
            let h = if self.shared.route(scrutinee) <= R_OLD {
                let header = AtomicU64::from_ptr(object);
                let h = header.load(Acquire);
                if heap::kind_of(h) == kind::FORWARD {
                    scrutinee = Self::forwarded(header, h);
                    if scrutinee == 0 {
                        break;
                    }
                    // The forwarding header publishes the destination's initialized header.
                    object = scrutinee as *mut Word;
                    *object
                } else {
                    h
                }
            } else {
                // Static and in-place objects have stable headers during collection.
                *object
            };
            let read_field = |index| {
                let slot = object.add(index);
                if scrutinee.wrapping_sub(self.shared.base) < self.shared.bytes {
                    // A scanner can update a copied or in-place object's fields. Acquire
                    // also observes initialization of any destination the scanner stored.
                    AtomicU64::from_ptr(slot).load(Acquire)
                } else {
                    // Static objects can be in read-only memory and are never scanned.
                    *slot
                }
            };
            match heap::kind_of(h) {
                kind::IND => scrutinee = read_field(1),
                kind::CON if heap::aux_of(h) == con && (1..=heap::size_of(h)).contains(&field) => {
                    return Some(read_field(field as usize));
                }
                _ => break,
            }
        }
        None
    }

    #[inline]
    unsafe fn copy_object(&mut self, addr: Word, header: &AtomicU64, h: Word, old: bool) -> Word {
        // Claim before reserving bytes. A losing worker consumes no to-space, and a winner
        // publishes before it can scan any child. In particular it never waits on a claim.
        if let Err(actual) = header.compare_exchange(h, CLAIMED, AcqRel, Acquire) {
            return Self::forwarded(header, actual);
        }
        let words = heap::total_words(h);
        let bytes = 8 * words as Word;
        let survivor = if old { None } else {
            self.survivor.reserve(bytes).or_else(|| self.next_survivor(bytes))
        };
        let (to, large) = if let Some(to) = survivor {
            self.result.words += words;
            (to, false)
        } else if words > heap::LARGE_WORDS {
            let mut heap = self.shared.heap.lock().unwrap();
            let (p, n) = heap.large_group(words, space::LARGE);
            heap.large.push(p);
            heap.large_blocks += n;
            (p, true)
        } else {
            let to = self.old.reserve(bytes).unwrap_or_else(|| {
                self.next_block();
                self.old.reserve(bytes).expect("object fits into a fresh block")
            });
            (to, false)
        };
        let dst = to as *mut Word;
        *dst = h;
        let src = (addr as *const Word).add(1);
        match words {
            2 => *dst.add(1) = *src,
            3 => *(dst.add(1) as *mut [Word; 2]) = *(src as *const [Word; 2]),
            4 => *(dst.add(1) as *mut [Word; 3]) = *(src as *const [Word; 3]),
            5 => *(dst.add(1) as *mut [Word; 4]) = *(src as *const [Word; 4]),
            _ => std::ptr::copy_nonoverlapping(src, dst.add(1), words - 1),
        }
        header.store(forwarding(to), Release);
        if large {
            self.share_large(to, h);
        }
        to
    }

    #[cold]
    fn next_survivor(&mut self, bytes: Word) -> Option<Word> {
        self.survivor.share_pending(self.shared, false);
        // Chunks reduce contention. Any object too large for the space left is promoted.
        // Only initialized ranges are scanned, so an unused tail needs no filler object.
        let chunk = bytes.max(8 * 1024);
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
        self.seal_block();
        let mut heap = self.shared.heap.lock().unwrap();
        self.block = heap.region.alloc(1, space::OLD);
        let start = heap.region.addr(self.block);
        self.old = Range::new(start, start + heap::BLOCK_BYTES as Word);
    }

    fn seal_block(&mut self) {
        if self.old.limit != 0 {
            let mut heap = self.shared.heap.lock().unwrap();
            let used = ((self.old.free - heap.region.addr(self.block)) / 8) as u32;
            heap.region.used[self.block as usize] = used;
            heap.old.push(self.block);
            heap.old_free = self.old.free;
            heap.old_lim = self.old.limit;
        }
    }

    #[cold]
    unsafe fn mark(&self, addr: Word, route: u8) {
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
            self.share_large(addr, *(addr as *const Word));
        }
    }

    fn share_large(&self, addr: Word, h: Word) {
        let (first, count) = heap::pointer_fields(h);
        let chunk = count.div_ceil(4 * self.shared.workers).max(512);
        for offset in (0..count).step_by(chunk) {
            self.shared.offer(Scan::Fields {
                object: addr,
                start: addr + 8 * (first + offset) as Word,
                count: chunk.min(count - offset),
            });
        }
    }

    #[inline]
    unsafe fn scan_object(&mut self, addr: Word, h: Word, old: bool) {
        let (first, count) = heap::pointer_fields(h);
        self.scan_fields(addr, addr + 8 * first as Word, count, old);
    }

    #[inline]
    unsafe fn scan_fields(&mut self, object: Word, start: Word, count: usize, old: bool) {
        let young = if old { self.shared.young.1 } else { 0 };
        let at = start as *mut Word;
        let mut keep = false;
        for i in 0..count {
            let slot = AtomicU64::from_ptr(at.add(i));
            let to = self.evacuate(slot.load(Relaxed), old);
            slot.store(to, Release);
            keep |= to.wrapping_sub(self.shared.young.0) < young;
        }
        if keep {
            self.result.remembered.push(object);
        }
    }
}
