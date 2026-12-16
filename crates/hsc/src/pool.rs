//! Persistent worker thread pool with 256 MiB stacks for Core/STG passes.
//!
//! Spawning scoped OS threads with 256 MiB stacks on every Core/STG pass incurs repeated
//! `clone` + `mmap` + `munmap` overhead across dozens of passes per compile. This module
//! keeps a process-wide pool of worker threads alive so parallel passes have near-zero
//! dispatch overhead while preserving the 256 MiB stack guarantee required by deep ASTs.

use std::any::Any;
use std::cell::Cell;
use std::panic::{self, AssertUnwindSafe};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Condvar, Mutex, OnceLock};

const WORKER_STACK_SIZE: usize = 256 << 20;

thread_local! {
    /// True while executing inside a pool worker so nested parallel calls run sequentially
    /// instead of deadlocking on the pool's dispatch lock.
    static IN_POOL_WORKER: Cell<bool> = const { Cell::new(false) };
}

/// Configured maximum number of parallel worker threads (`HSC_SIMPLIFY_THREADS` or cores, clamped).
pub fn max_threads() -> usize {
    if let Ok(v) = std::env::var("HSC_SIMPLIFY_THREADS") {
        if let Ok(n) = v.parse::<usize>() {
            return n.clamp(1, 16);
        }
    }
    std::thread::available_parallelism()
        .map_or(1, |n| n.get())
        .clamp(1, 8)
}

/// Number of worker threads to use for a parallel loop over `work_len` items.
pub fn num_threads(work_len: usize, min_work: usize) -> usize {
    if work_len < min_work {
        return 1;
    }
    max_threads().min(work_len)
}

struct Job {
    /// Erased pointer to the caller's `&(dyn Fn(usize) + Sync)`.
    /// Valid for the entire duration of `scope_run`, which waits until `remaining == 0`.
    func: *const (dyn Fn(usize) + Sync),
    active_workers: usize,
    generation: u64,
}

// SAFETY: `Job::func` points to a `Sync` closure that outlives the job's execution.
unsafe impl Send for Job {}

struct PoolState {
    generation: u64,
    job: Option<Job>,
    remaining: usize,
    panic: Option<Box<dyn Any + Send>>,
}

struct WorkerPool {
    dispatch_lock: Mutex<()>,
    state: Mutex<PoolState>,
    work_cv: Condvar,
    done_cv: Condvar,
    n_workers: usize,
}

impl WorkerPool {
    fn new(n_workers: usize) -> &'static Self {
        let pool: &'static Self = Box::leak(Box::new(Self {
            dispatch_lock: Mutex::new(()),
            state: Mutex::new(PoolState {
                generation: 0,
                job: None,
                remaining: 0,
                panic: None,
            }),
            work_cv: Condvar::new(),
            done_cv: Condvar::new(),
            n_workers,
        }));
        for worker_id in 0..n_workers {
            std::thread::Builder::new()
                .name(format!("hsc-worker-{worker_id}"))
                .stack_size(WORKER_STACK_SIZE)
                .spawn(move || pool.worker_loop(worker_id))
                .expect("spawn hsc pool worker");
        }
        pool
    }

    fn worker_loop(&'static self, worker_id: usize) {
        IN_POOL_WORKER.with(|c| c.set(true));
        let mut last_gen: u64 = 0;
        loop {
            let func_ptr = {
                let mut st = self.state.lock().unwrap_or_else(|e| e.into_inner());
                loop {
                    if let Some(ref job) = st.job {
                        if job.generation != last_gen {
                            last_gen = job.generation;
                            if worker_id < job.active_workers {
                                break job.func;
                            }
                        }
                    }
                    st = self.work_cv.wait(st).unwrap_or_else(|e| e.into_inner());
                }
            };
            // SAFETY: `scope_run` keeps the referent alive until `remaining` reaches 0.
            let res = panic::catch_unwind(AssertUnwindSafe(|| unsafe { (*func_ptr)(worker_id) }));
            let mut discarded_panic = None;
            {
                let mut st = self.state.lock().unwrap_or_else(|e| e.into_inner());
                if let Err(payload) = res {
                    if st.panic.is_none() {
                        st.panic = Some(payload);
                    } else {
                        discarded_panic = Some(payload);
                    }
                }
                st.remaining -= 1;
                if st.remaining == 0 {
                    self.done_cv.notify_one();
                }
            }
            drop(discarded_panic);
        }
    }

    fn scope_run<F: Fn(usize) + Sync>(&'static self, nworkers: usize, f: &F) {
        let active = nworkers.min(self.n_workers);
        if active <= 1 || IN_POOL_WORKER.with(|c| c.get()) {
            f(0);
            return;
        }
        let _dispatch = self.dispatch_lock.lock().unwrap_or_else(|e| e.into_inner());
        let erased: &(dyn Fn(usize) + Sync) = f;
        // Erase the lifetime of `erased` to `'static` strictly for the duration of this call;
        // we wait unconditionally until `remaining == 0` and clear `st.job = None` before returning.
        let func_ptr: *const (dyn Fn(usize) + Sync) = unsafe {
            std::mem::transmute::<*const (dyn Fn(usize) + Sync), *const (dyn Fn(usize) + Sync)>(
                erased as *const _,
            )
        };
        let panic_payload = {
            let mut st = self.state.lock().unwrap_or_else(|e| e.into_inner());
            st.generation += 1;
            let gen = st.generation;
            st.job = Some(Job {
                func: func_ptr,
                active_workers: active,
                generation: gen,
            });
            st.remaining = active;
            st.panic = None;
            self.work_cv.notify_all();
            while st.remaining > 0 {
                st = self.done_cv.wait(st).unwrap_or_else(|e| e.into_inner());
            }
            st.job = None;
            st.panic.take()
        };
        if let Some(payload) = panic_payload {
            panic::resume_unwind(payload);
        }
    }
}

fn global_pool() -> &'static WorkerPool {
    static POOL: OnceLock<&'static WorkerPool> = OnceLock::new();
    *POOL.get_or_init(|| {
        // Pool size is fixed at first use; respect `HSC_SIMPLIFY_THREADS` if set (up to 16).
        let cap = max_threads().max(1);
        WorkerPool::new(cap)
    })
}

/// Runs `f(worker_id)` across `nworkers` persistent 256 MiB-stack worker threads.
/// Falls back to running `f(0)` on the current thread when `nworkers <= 1` or called
/// recursively from inside a pool worker.
pub fn scope_run<F: Fn(usize) + Sync>(nworkers: usize, f: F) {
    if nworkers <= 1 || IN_POOL_WORKER.with(|c| c.get()) {
        f(0);
        return;
    }
    global_pool().scope_run(nworkers, &f);
}

/// Processes `slice` in dynamic chunks of `chunk_size`, calling `f(base_idx, chunk)`.
pub fn par_for_each_chunk_mut<T: Send, F>(
    slice: &mut [T],
    chunk_size: usize,
    min_work: usize,
    f: F,
) where
    F: Fn(usize, &mut [T]) + Sync,
{
    let chunk_size = chunk_size.max(1);
    let nchunks = slice.len().div_ceil(chunk_size);
    let nthreads = num_threads(slice.len(), min_work).min(nchunks);
    if nthreads <= 1 {
        for (ci, chunk) in slice.chunks_mut(chunk_size).enumerate() {
            f(ci * chunk_size, chunk);
        }
        return;
    }
    let chunks = Mutex::new(slice.chunks_mut(chunk_size).enumerate());
    scope_run(nthreads, |_| loop {
        let next = chunks.lock().unwrap().next();
        let Some((ci, chunk)) = next else { break };
        f(ci * chunk_size, chunk);
    });
}

/// Processes `slice` in dynamic chunks of `chunk_size`, returning each chunk's result in
/// deterministic chunk order.
pub fn par_for_each_chunk_mut_collect<T: Send, R: Send, F>(
    slice: &mut [T],
    chunk_size: usize,
    min_work: usize,
    f: F,
) -> Vec<R>
where
    F: Fn(usize, &mut [T]) -> R + Sync,
{
    let chunk_size = chunk_size.max(1);
    let nchunks = slice.len().div_ceil(chunk_size);
    let nthreads = num_threads(slice.len(), min_work).min(nchunks);
    if nthreads <= 1 {
        return slice
            .chunks_mut(chunk_size)
            .enumerate()
            .map(|(ci, chunk)| f(ci * chunk_size, chunk))
            .collect();
    }
    let chunks = Mutex::new(slice.chunks_mut(chunk_size).enumerate());
    let results: Vec<Mutex<Option<R>>> = (0..nchunks).map(|_| Mutex::new(None)).collect();
    scope_run(nthreads, |_| loop {
        let next = chunks.lock().unwrap().next();
        let Some((ci, chunk)) = next else { break };
        let r = f(ci * chunk_size, chunk);
        *results[ci].lock().unwrap() = Some(r);
    });
    results
        .into_iter()
        .map(|slot| slot.into_inner().unwrap().unwrap())
        .collect()
}

/// Maps read-only `slice` in dynamic chunks of `chunk_size`, returning results in
/// deterministic chunk order.
pub fn par_map_chunks<'a, T: Sync, R: Send, F>(
    slice: &'a [T],
    chunk_size: usize,
    min_work: usize,
    f: F,
) -> Vec<R>
where
    F: Fn(usize, &'a [T]) -> R + Sync,
{
    let chunk_size = chunk_size.max(1);
    let nchunks = slice.len().div_ceil(chunk_size);
    let nthreads = num_threads(slice.len(), min_work).min(nchunks);
    if nthreads <= 1 {
        return slice
            .chunks(chunk_size)
            .enumerate()
            .map(|(ci, chunk)| f(ci * chunk_size, chunk))
            .collect();
    }
    let next_chunk = AtomicUsize::new(0);
    let results: Vec<Mutex<Option<R>>> = (0..nchunks).map(|_| Mutex::new(None)).collect();
    scope_run(nthreads, |_| loop {
        let ci = next_chunk.fetch_add(1, Ordering::Relaxed);
        if ci >= nchunks {
            break;
        }
        let start = ci * chunk_size;
        let end = (start + chunk_size).min(slice.len());
        let r = f(start, &slice[start..end]);
        *results[ci].lock().unwrap() = Some(r);
    });
    results
        .into_iter()
        .map(|slot| slot.into_inner().unwrap().unwrap())
        .collect()
}

/// Fallible dynamic-chunk parallel map over `slice` (stops claiming new chunks on first error).
pub fn par_try_for_each_chunk_mut<T: Send, E: Send, F>(
    slice: &mut [T],
    chunk_size: usize,
    min_work: usize,
    f: F,
) -> Result<(), E>
where
    F: Fn(usize, &mut [T]) -> Result<(), E> + Sync,
{
    let chunk_size = chunk_size.max(1);
    let nchunks = slice.len().div_ceil(chunk_size);
    let nthreads = num_threads(slice.len(), min_work).min(nchunks);
    if nthreads <= 1 {
        for (ci, chunk) in slice.chunks_mut(chunk_size).enumerate() {
            f(ci * chunk_size, chunk)?;
        }
        return Ok(());
    }
    let chunks = Mutex::new(slice.chunks_mut(chunk_size).enumerate());
    let first_err: Mutex<Option<E>> = Mutex::new(None);
    scope_run(nthreads, |_| loop {
        if first_err.lock().unwrap().is_some() {
            break;
        }
        let next = chunks.lock().unwrap().next();
        let Some((ci, chunk)) = next else { break };
        if let Err(e) = f(ci * chunk_size, chunk) {
            let mut slot = first_err.lock().unwrap();
            if slot.is_none() {
                *slot = Some(e);
            }
            break;
        }
    });
    match first_err.into_inner().unwrap() {
        Some(e) => Err(e),
        None => Ok(()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn par_map_and_mut_deterministic_order() {
        let mut data: Vec<usize> = (0..500).collect();
        par_for_each_chunk_mut(&mut data, 13, 1, |base, chunk| {
            for (i, x) in chunk.iter_mut().enumerate() {
                assert_eq!(*x, base + i);
                *x = (*x) * 3 + 1;
            }
        });
        let mapped: Vec<usize> = par_map_chunks(&data, 17, 1, |_base, chunk| chunk.iter().sum::<usize>());
        let expected: Vec<usize> = data.chunks(17).map(|c| c.iter().sum()).collect();
        assert_eq!(mapped, expected);
    }

    #[test]
    fn nested_par_does_not_deadlock() {
        let mut outer: Vec<Vec<usize>> = (0..32).map(|i| vec![i; 16]).collect();
        par_for_each_chunk_mut(&mut outer, 4, 1, |_base, chunk| {
            for inner in chunk {
                par_for_each_chunk_mut(inner, 4, 1, |_b2, c2| {
                    for x in c2 {
                        *x += 1;
                    }
                });
            }
        });
        for (i, v) in outer.iter().enumerate() {
            assert!(v.iter().all(|&x| x == i + 1));
        }
    }

    #[test]
    fn panic_in_worker_propagates_cleanly() {
        let res = panic::catch_unwind(|| {
            let data: Vec<usize> = (0..128).collect();
            let _ = par_map_chunks(&data, 8, 1, |base, _chunk| {
                if base == 32 {
                    panic!("expected worker panic");
                }
                base
            });
        });
        assert!(res.is_err());
        // Pool remains healthy for subsequent jobs.
        let data: Vec<usize> = (0..128).collect();
        let sums = par_map_chunks(&data, 16, 1, |_, c| c.iter().sum::<usize>());
        assert_eq!(sums.iter().sum::<usize>(), (0..128).sum::<usize>());
    }
}
