//! Parked GC helpers. The thread requesting a collection also does a share of the work.

use std::sync::{Condvar, Mutex, OnceLock};

type Job<'a> = &'a (dyn Fn(usize) + Sync);

#[derive(Default)]
struct State {
    epoch: u64,
    job: Option<Job<'static>>,
    pending: usize,
    wanted: usize,
    started: usize,
    spawn_failed: bool,
}

#[derive(Default)]
struct Pool {
    // Different test heaps can collect concurrently. In the runtime only one mutator runs.
    submit: Mutex<()>,
    state: Mutex<State>,
    start: Condvar,
    done: Condvar,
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
    let (owner, pool) = POOL.get_or_init(|| (pid, Pool::default()));
    // forkProcess can continue running Haskell in the child. An inherited pool has no
    // helper threads there and its locks may have been held at the moment of the fork.
    if *owner != pid {
        return collect(Team { pool: None, len: 1 });
    }
    let _submit = pool.submit.lock().unwrap();
    let len = {
        let mut s = pool.state.lock().unwrap();
        while s.started + 1 < workers && !s.spawn_failed {
            let id = s.started + 1;
            // The helper inherits the mask at creation, before it can run a signal handler.
            let builder = std::thread::Builder::new()
                .name(format!("hsc-gc-{id}"))
                .stack_size(512 << 10);
            match crate::signals::with_all_blocked(|| builder.spawn(move || pool.worker(id))) {
                Ok(_) => s.started += 1,
                // E.g. an address-space or thread limit. Keep using the helpers that started.
                Err(_) => s.spawn_failed = true,
            }
        }
        workers.min(s.started + 1)
    };
    collect(Team { pool: Some(pool), len })
}

impl Team<'_> {
    pub(super) fn len(&self) -> usize {
        self.len
    }

    pub(super) fn work(&self, job: Job<'_>) {
        let pool = self.pool.expect("parallel team");
        // An unwinding worker could strand peers waiting for its GC work or a forwarding header.
        // A half-evacuated heap cannot continue.
        let _abort = AbortOnUnwind;
        {
            let mut s = pool.state.lock().unwrap();
            // SAFETY: submit excludes other jobs, and every worker drops its copy of this
            // reference before pending reaches zero. This function waits before returning.
            s.job = Some(unsafe { std::mem::transmute::<Job<'_>, Job<'static>>(job) });
            s.wanted = self.len - 1;
            s.pending = s.wanted;
            s.epoch = s.epoch.wrapping_add(1);
            pool.start.notify_all();
        }
        job(0);
        let mut s = pool.state.lock().unwrap();
        while s.pending != 0 {
            s = pool.done.wait(s).unwrap();
        }
        s.job = None;
    }
}

impl Pool {
    fn worker(&self, id: usize) {
        let _abort = AbortOnUnwind;
        let mut seen = 0;
        let mut s = self.state.lock().unwrap();
        loop {
            while s.epoch == seen || id > s.wanted {
                s = self.start.wait(s).unwrap();
            }
            seen = s.epoch;
            {
                let job = s.job.expect("GC job");
                drop(s);
                job(id);
            }
            s = self.state.lock().unwrap();
            s.pending -= 1;
            if s.pending == 0 {
                self.done.notify_one();
            }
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
