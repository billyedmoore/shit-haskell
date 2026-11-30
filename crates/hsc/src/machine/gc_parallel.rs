//! Parallel evacuation for major collections. Each worker bump-allocates and scans its own
//! current block. The queue shares unscanned ranges, with exactly one scanner per field.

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
    Objects { start: Word, end: Word },
    Fields { start: Word, count: usize },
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
            slot.store(worker.evacuate(slot.load(Relaxed)), Relaxed);
        }
    }
}

/// # Safety
/// The mutator is stopped. Root slots satisfy the contract on Roots. All in-heap pointers
/// refer to whole objects, and the route sends all movable objects to fresh old blocks.
pub(super) unsafe fn copy(
    heap: &mut Heap,
    roots: &[*mut Word],
    route: [u8; 16],
    selectors: &SelectorTable,
    team: pool::Team<'_>,
) {
    let workers = team.len();
    let flags = heap.region.flags.clone();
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
    };
    let roots = Roots(roots);
    team.work(&|id| {
        let mut worker = Worker { shared: &shared, block: 0, scan: 0, free: 0, limit: 0 };
        roots.visit(&mut worker, id);
        loop {
            while worker.scan < worker.free {
                let obj = worker.scan;
                let h = *(obj as *const Word);
                worker.scan += 8 * heap::total_words(h) as Word;
                worker.scan_object(obj, h);
                // Share a wide frontier even when it hasn't filled a block yet.
                if worker.free - worker.scan >= 1024 * 8 {
                    worker.share_pending();
                }
            }
            let Some(scan) = shared.take() else { break };
            match scan {
                Scan::Objects { mut start, end } => {
                    while start < end {
                        let h = *(start as *const Word);
                        worker.scan_object(start, h);
                        start += 8 * heap::total_words(h) as Word;
                    }
                }
                Scan::Fields { start, count } => worker.scan_fields(start, count),
            }
        }
        worker.seal_block();
    });
}

struct Worker<'s, 'h> {
    shared: &'s Shared<'h>,
    block: u32,
    scan: Word,
    free: Word,
    limit: Word,
}

impl Worker<'_, '_> {
    #[inline]
    unsafe fn evacuate(&mut self, addr: Word) -> Word {
        let route = self.shared.route(addr);
        if route != R_OLD {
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
            if let Some(to) = self.shortcut(addr, h) {
                return match header.compare_exchange(h, forwarding(to), AcqRel, Acquire) {
                    Ok(_) => to,
                    Err(actual) => Self::forwarded(header, actual),
                };
            }
        }
        self.copy_object(addr, header, h)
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

    /// Try to skip a bounded chain of indirections and selectors. Never read a to-space
    /// payload, or one in an in-place object, as its scanner may be rewriting fields.
    /// No source is claimed while following pointers, so cycles cannot deadlock workers.
    #[cold]
    unsafe fn shortcut(&mut self, origin: Word, mut h: Word) -> Option<Word> {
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
            if next == origin || next == addr {
                return None;
            }
            let route = self.shared.route(next);
            if route != R_OLD {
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
                return Some(self.copy_object(addr, header, h));
            }
        }
        // Preserve the original object when a chain cannot be resolved within the bound.
        None
    }

    unsafe fn selector_field(&self, addr: Word) -> Option<Word> {
        let (con, field) = self.shared.selectors.get(*((addr + 8) as *const Word))?;
        let mut scrutinee = *((addr + 16) as *const Word);
        for _ in 0..8 {
            if self.shared.route(scrutinee) != R_OLD {
                return None;
            }
            let h = AtomicU64::from_ptr(scrutinee as *mut Word).load(Relaxed);
            if heap::kind_of(h) == kind::IND {
                scrutinee = *((scrutinee + 8) as *const Word);
            } else {
                return (heap::kind_of(h) == kind::CON
                    && heap::aux_of(h) == con && (1..=heap::size_of(h)).contains(&field))
                    .then(|| *((scrutinee as *const Word).add(field as usize)));
            }
        }
        None
    }

    #[inline]
    unsafe fn copy_object(&mut self, addr: Word, header: &AtomicU64, h: Word) -> Word {
        // Claim before reserving bytes. A losing worker consumes no to-space, and a winner
        // publishes before it can scan any child. In particular it never waits on a claim.
        if let Err(actual) = header.compare_exchange(h, CLAIMED, AcqRel, Acquire) {
            return Self::forwarded(header, actual);
        }
        let words = heap::total_words(h);
        let large = words > heap::LARGE_WORDS;
        let to = if large {
            let mut heap = self.shared.heap.lock().unwrap();
            let (p, n) = heap.large_group(words, space::LARGE);
            heap.large.push(p);
            heap.large_blocks += n;
            p
        } else {
            let bytes = 8 * words as Word;
            if self.free + bytes > self.limit {
                self.next_block();
            }
            let to = self.free;
            self.free += bytes;
            to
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
    fn next_block(&mut self) {
        self.share_pending();
        self.seal_block();
        let mut heap = self.shared.heap.lock().unwrap();
        self.block = heap.region.alloc(1, space::OLD);
        self.free = heap.region.addr(self.block);
        self.scan = self.free;
        self.limit = self.free + heap::BLOCK_BYTES as Word;
    }

    fn seal_block(&mut self) {
        if self.limit != 0 {
            let mut heap = self.shared.heap.lock().unwrap();
            let used = ((self.free - heap.region.addr(self.block)) / 8) as u32;
            heap.region.used[self.block as usize] = used;
            heap.old.push(self.block);
            heap.old_free = self.free;
            heap.old_lim = self.limit;
        }
    }

    fn share_pending(&mut self) {
        if self.scan < self.free {
            self.shared.offer(Scan::Objects { start: self.scan, end: self.free });
            self.scan = self.free;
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
                start: addr + 8 * (first + offset) as Word,
                count: chunk.min(count - offset),
            });
        }
    }

    #[inline]
    unsafe fn scan_object(&mut self, addr: Word, h: Word) {
        let (first, count) = heap::pointer_fields(h);
        self.scan_fields(addr + 8 * first as Word, count);
    }

    #[inline]
    unsafe fn scan_fields(&mut self, start: Word, count: usize) {
        let at = start as *mut Word;
        for i in 0..count {
            let slot = at.add(i);
            *slot = self.evacuate(*slot);
        }
    }
}
