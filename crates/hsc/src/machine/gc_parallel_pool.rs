//! Parked GC helpers. The thread requesting a collection also does a share of the work.
//!
//! Uses a lock-free atomic epoch dispatch with a short spin-before-park window (so back-to-back
//! parallel phases inside a single GC avoid kernel `futex` round-trips) and targeted per-worker
//! `Thread::unpark` (so smaller collections never wake idle helpers beyond `wanted`).

use std::cell::UnsafeCell;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Condvar, Mutex, OnceLock};
use std::thread::Thread;

type Job<'a> = &'a (dyn Fn(usize) + Sync);

/// Maximum number of helper threads in the pool (total team size up to `MAX_HELPERS + 1`).
const MAX_HELPERS: usize = 64;

/// Short spin window before parking, long enough to bridge back-to-back phases inside one GC
/// without burning CPU between collections.
const WORKER_SPIN_ITERS: u32 = 256;
const MAIN_SPIN_ITERS: u32 = 512;

#[repr(align(64))]
struct HelperSlot {
    parked: AtomicBool,
    thread: OnceLock<Thread>,
}

impl HelperSlot {
    fn new() -> Self {
        Self { parked: AtomicBool::new(false), thread: OnceLock::new() }
    }
}

#[derive(Default)]
struct SpawnState {
    started: usize,
    spawn_failed: bool,
}

struct Pool {
    // Different test heaps can collect concurrently. In the runtime only one mutator runs.
    submit: Mutex<()>,
    spawn: Mutex<SpawnState>,
    started: AtomicUsize,
    // Packed `(epoch << 8) | helpers`, updated under `submit` so workers observe the epoch
    // and participating helper count atomically without cross-epoch skew.
    dispatch: AtomicU64,
    pending: AtomicUsize,
    main_waiting: AtomicBool,
    done_mu: Mutex<()>,
    done_cv: Condvar,
    job: UnsafeCell<Option<Job<'static>>>,
    slots: Box<[HelperSlot]>,
}

// SAFETY: `job` is only mutated by the holder of `submit` while `pending == 0` (before advancing
// `dispatch` with `SeqCst` and after observing `pending == 0` with `Acquire`/`SeqCst`), and workers
// only read `job` after observing the incremented epoch in `dispatch` and before decrementing `pending`.
unsafe impl Sync for Pool {}

impl Pool {
    fn new() -> Self {
        let slots = (0..MAX_HELPERS).map(|_| HelperSlot::new()).collect::<Vec<_>>().into_boxed_slice();
        Self {
            submit: Mutex::new(()),
            spawn: Mutex::new(SpawnState::default()),
            started: AtomicUsize::new(0),
            dispatch: AtomicU64::new(0),
            pending: AtomicUsize::new(0),
            main_waiting: AtomicBool::new(false),
            done_mu: Mutex::new(()),
            done_cv: Condvar::new(),
            job: UnsafeCell::new(None),
            slots,
        }
    }

    fn ensure_workers(&'static self, workers: usize) -> usize {
        let need_helpers = (workers - 1).min(MAX_HELPERS);
        let cur = self.started.load(Ordering::Acquire);
        if cur >= need_helpers {
            return need_helpers + 1;
        }
        let mut s = self.spawn.lock().unwrap();
        let initial_epoch = self.dispatch.load(Ordering::Acquire) >> 8;
        while s.started < need_helpers && !s.spawn_failed {
            let id = s.started + 1;
            // The helper inherits the mask at creation, before it can run a signal handler.
            let builder = std::thread::Builder::new()
                .name(format!("hsc-gc-{id}"))
                .stack_size(512 << 10);
            match crate::signals::with_all_blocked(|| {
                builder.spawn(move || self.worker(id, initial_epoch))
            }) {
                Ok(handle) => {
                    let _ = self.slots[id - 1].thread.set(handle.thread().clone());
                    s.started = id;
                    self.started.store(id, Ordering::Release);
                }
                // E.g. an address-space or thread limit. Keep using the helpers that started.
                Err(_) => s.spawn_failed = true,
            }
        }
        need_helpers.min(s.started) + 1
    }

    fn worker(&self, id: usize, mut seen: u64) {
        let _abort = AbortOnUnwind;
        let slot = &self.slots[id - 1];
        loop {
            // Fast spin window for back-to-back phases within the same GC.
            let mut got_work = false;
            for _ in 0..WORKER_SPIN_ITERS {
                let d = self.dispatch.load(Ordering::Acquire);
                let cur = d >> 8;
                if cur != seen {
                    seen = cur;
                    if id <= (d & 0xff) as usize {
                        got_work = true;
                        break;
                    }
                }
                std::hint::spin_loop();
            }
            if !got_work {
                // Slow path: park with Dekker SeqCst barrier against `work()`'s dispatch store.
                loop {
                    slot.parked.store(true, Ordering::SeqCst);
                    let d = self.dispatch.load(Ordering::SeqCst);
                    let cur = d >> 8;
                    if cur != seen {
                        seen = cur;
                        if id <= (d & 0xff) as usize {
                            slot.parked.store(false, Ordering::Relaxed);
                            break;
                        }
                    }
                    std::thread::park();
                    slot.parked.store(false, Ordering::Relaxed);
                    let d = self.dispatch.load(Ordering::Acquire);
                    let cur = d >> 8;
                    if cur != seen {
                        seen = cur;
                        if id <= (d & 0xff) as usize {
                            break;
                        }
                    }
                }
            }

            {
                // SAFETY: `dispatch` Acquire/SeqCst synchronizes with `work()` writing `job`.
                let job = unsafe { (*self.job.get()).expect("GC job") };
                job(id);
            }

            if self.pending.fetch_sub(1, Ordering::SeqCst) == 1
                && self.main_waiting.load(Ordering::SeqCst)
            {
                let _g = self.done_mu.lock().unwrap();
                self.done_cv.notify_one();
            }
        }
    }
}

pub(super) struct Team<'a> {
    pool: Option<&'a Pool>,
    len: usize,
}

pub(super) fn run<T>(workers: usize, collect: impl FnOnce(Team<'_>) -> T) -> T {
    if workers <= 1 {
        return collect(Team { pool: None, len: 1 });
    }
    static POOL: OnceLock<(u32, Pool)> = OnceLock::new();
    let pid = std::process::id();
    let (owner, pool) = POOL.get_or_init(|| (pid, Pool::new()));
    // forkProcess can continue running Haskell in the child. An inherited pool has no
    // helper threads there and its locks may have been held at the moment of the fork.
    if *owner != pid {
        return collect(Team { pool: None, len: 1 });
    }
    let _submit = pool.submit.lock().unwrap();
    let len = pool.ensure_workers(workers);
    collect(Team { pool: Some(pool), len })
}

impl Team<'_> {
    pub(super) fn len(&self) -> usize {
        self.len
    }

    pub(super) fn work(&self, job: Job<'_>) {
        if self.len <= 1 {
            job(0);
            return;
        }
        let pool = self.pool.expect("parallel team");
        // An unwinding worker could strand peers waiting for its GC work or a forwarding header.
        // A half-evacuated heap cannot continue.
        let _abort = AbortOnUnwind;
        let helpers = self.len - 1;
        // SAFETY: `submit` excludes other jobs, and every worker drops its copy of this
        // reference before `pending` reaches zero. This function waits before returning.
        unsafe {
            *pool.job.get() = Some(std::mem::transmute::<Job<'_>, Job<'static>>(job));
        }
        pool.pending.store(helpers, Ordering::Relaxed);
        let next_epoch = (pool.dispatch.load(Ordering::Relaxed) >> 8) + 1;
        pool.dispatch.store((next_epoch << 8) | (helpers as u64), Ordering::SeqCst);

        // Targeted wakeups: only unpark helpers `1..=helpers` that are currently parked.
        for slot in &pool.slots[..helpers] {
            if slot.parked.load(Ordering::SeqCst) {
                if let Some(t) = slot.thread.get() {
                    t.unpark();
                }
            }
        }

        job(0);

        let mut spins = 0u32;
        while pool.pending.load(Ordering::Acquire) != 0 {
            if spins < MAIN_SPIN_ITERS {
                std::hint::spin_loop();
                spins += 1;
            } else {
                pool.main_waiting.store(true, Ordering::SeqCst);
                if pool.pending.load(Ordering::SeqCst) != 0 {
                    let mut g = pool.done_mu.lock().unwrap();
                    while pool.pending.load(Ordering::Acquire) != 0 {
                        g = pool.done_cv.wait(g).unwrap();
                    }
                }
                pool.main_waiting.store(false, Ordering::Relaxed);
                break;
            }
        }
        // SAFETY: all helpers have completed and observed `pending` drop to 0.
        unsafe {
            *pool.job.get() = None;
        }
    }
}

struct AbortOnUnwind;

impl Drop for AbortOnUnwind {
    fn drop(&mut self) {
        if std::thread::panicking() {
            std::process::abort();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pool_runs_varying_team_sizes_and_park_wake_cycles() {
        for &workers in &[1usize, 2, 4, 8, 2, 1, 6, 3] {
            run(workers, |team| {
                assert_eq!(team.len(), workers);
                for round in 0..8 {
                    let hits = AtomicUsize::new(0);
                    let mask = AtomicUsize::new(0);
                    team.work(&|id| {
                        hits.fetch_add(1, Ordering::Relaxed);
                        mask.fetch_or(1usize << id, Ordering::Relaxed);
                        if round == 7 && id > 0 {
                            std::thread::sleep(std::time::Duration::from_millis(1));
                        }
                    });
                    assert_eq!(hits.load(Ordering::Relaxed), workers);
                    assert_eq!(mask.load(Ordering::Relaxed), (1usize << workers) - 1);
                }
            });
            // Let workers park between runs to exercise both spinning and parked wakeups.
            std::thread::sleep(std::time::Duration::from_millis(2));
        }
    }
}
