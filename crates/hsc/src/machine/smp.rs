//! Multi-core SMP runtime (`-threaded`, `+RTS -N[k]`, `HSC_CAPABILITIES`).
//!
//! Single-core programs (`num_caps == 1`, the default) never activate this module (`SMP_ACTIVE`
//! stays `false`) and run on `conc.rs`'s zero-lock single-OS-thread coroutine scheduler with zero
//! regression.
//!
//! When `num_caps > 1`:
//! - Each capability `0..N-1` runs on its own OS thread with its own `Machine` register block,
//!   private remembered-set buffer (`rem_buf`), and nursery TLAB carved atomically from Cap 0's
//!   shared nursery.
//! - Unstarted `forkIO` threads go into a shared `unstarted` queue so any idle capability pulls
//!   and homes them on its own OS thread; `forkOn#` pins directly to `cap % num_caps`. Once a
//!   coroutine starts executing on a capability, it stays homed on that capability (since its C
//!   stack holds its capability's `*mut Machine`).
//! - Stop-the-world GC coordinates all capabilities via a lock-free `GC_REQUESTED` flag and
//!   `gc_mu` / `gc_cv`. Idle capabilities and capabilities waiting on blocking operations mark
//!   themselves parked (`active_caps -= 1`) before blocking so GC never deadlocks.
//! - `MVar#` operations serialize under `sched_mu`. `STM` transactions execute optimistically in
//!   parallel using per-thread buffered write-sets (`stm_log`) and read-sets (`stm_reads`) with
//!   atomic validate-and-commit under `sched_mu`.
//! - Strict lock hierarchy (never acquire an earlier lock while holding a later one):
//!   `gc_mu` -> (never held across GC or other locks) | `sched_mu` | `meta_mu` | `heap_mu`.

use std::collections::{HashMap, VecDeque};
use std::ffi::CStr;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock};
use std::time::{Duration, Instant};

use super::conc::{
    self, hsc_coro_start, hsc_coro_swap, hsc_enter, hsc_stop_ret, interrupt_value, CStack, Ctx,
    Interrupt, Job, State, Waiter, Why, FORK_C_STACK, FORK_STACK_WORDS, WAIT_PUTTER, WAIT_READER,
    WAIT_TAKER,
};
use super::heap::{self, kind, Word};
use super::prims::{force_arg, int_of, int_value};
use super::prims_mem::{state_pair, state_pair_rooted, unit};
use super::{Machine, NURSERY_MIN_WORDS, NURSERY_WORDS, NURSERY_MAX_WORDS};
use crate::sched::{IntMap, Tid, PREEMPT};

/// Read directly by generated code (`cmpb $0, hsc_smp_active(%rip)` in `hsc_enter_thunk`).
/// Zero when running single-core; 1 when SMP multi-core mode is active.
#[export_name = "hsc_smp_active"]
pub static SMP_ACTIVE: AtomicBool = AtomicBool::new(false);

/// Whether the binary was compiled with `-threaded` or started with `num_caps > 1`.
pub static RTS_THREADED: AtomicBool = AtomicBool::new(false);

/// Lock-free fast-path flag checked at safepoints before acquiring `gc_mu`.
static GC_REQUESTED: AtomicBool = AtomicBool::new(false);

/// Number of enabled capabilities (for `forkOn#` modulo and `getNumCapabilities`).
static ENABLED_CAPS: AtomicUsize = AtomicUsize::new(1);

/// Monotonic MVar key generator shared across all capabilities in SMP mode.
static NEXT_MVAR_KEY: AtomicU32 = AtomicU32::new(1);

/// Default TLAB chunk size in 64-bit words (64 KB).
const TLAB_WORDS: usize = 8192;

/// Parsed RTS startup options.
pub struct RtsConfig {
    pub num_caps: usize,
    pub threaded: bool,
}

/// Parses compile-time `-with-rtsopts`, `HSC_CAPABILITIES`, and CLI `+RTS ... -RTS` options.
/// Strips `+RTS ... -RTS` (and `--RTS`) from `argv` via `ccall::set_program_args_raw` when present.
pub fn parse_rts_opts(compile_threaded: bool, default_opts_cstr: *const u8) -> RtsConfig {
    let mut num_caps: Option<usize> = None;

    let parse_flag = |arg: &str, caps: &mut Option<usize>| {
        if let Some(rest) = arg.strip_prefix("-N") {
            if rest.is_empty() {
                let n = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(1);
                *caps = Some(n.max(1));
            } else if let Ok(n) = rest.parse::<usize>() {
                *caps = Some(n.max(1));
            }
        }
    };

    // 1. Compile-time `-with-rtsopts=...`
    if !default_opts_cstr.is_null() {
        // SAFETY: `default_opts_cstr` is a NUL-terminated static C string from `rts_cfg.o` or weak stub.
        if let Ok(s) = unsafe { CStr::from_ptr(default_opts_cstr as *const std::ffi::c_char) }.to_str() {
            for tok in s.split_whitespace() {
                parse_flag(tok, &mut num_caps);
            }
        }
    }

    // 2. Environment variable `HSC_CAPABILITIES`
    if let Ok(val) = std::env::var("HSC_CAPABILITIES") {
        if let Ok(n) = val.trim().parse::<usize>() {
            num_caps = Some(n.max(1));
        }
    }

    // 3. Command-line `+RTS ... -RTS`
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStringExt;
        let raw_args: Vec<Vec<u8>> = std::env::args_os().map(|a| a.into_vec()).collect();
        let mut filtered: Vec<Vec<u8>> = Vec::with_capacity(raw_args.len());
        let mut in_rts = false;
        let mut stop_rts = false;
        let mut saw_rts = false;
        for (idx, a) in raw_args.into_iter().enumerate() {
            if idx == 0 {
                filtered.push(a);
                continue;
            }
            if !stop_rts {
                if !in_rts && a == b"--RTS" {
                    stop_rts = true;
                    saw_rts = true;
                    continue;
                }
                if !in_rts && a == b"+RTS" {
                    in_rts = true;
                    saw_rts = true;
                    continue;
                }
                if in_rts && a == b"-RTS" {
                    in_rts = false;
                    continue;
                }
                if in_rts {
                    if let Ok(s) = std::str::from_utf8(&a) {
                        parse_flag(s, &mut num_caps);
                    }
                    continue;
                }
            }
            filtered.push(a);
        }
        if saw_rts {
            crate::ccall::set_program_args_raw(filtered);
        }
    }

    let n = num_caps.unwrap_or(1).max(1);
    let threaded = compile_threaded || n > 1;
    RTS_THREADED.store(threaded, Ordering::Release);
    ENABLED_CAPS.store(n, Ordering::Release);
    crate::ccall::set_num_capabilities_globals(n as u32);
    RtsConfig { num_caps: n, threaded }
}

#[inline(always)]
pub fn is_active() -> bool {
    SMP_ACTIVE.load(Ordering::Relaxed)
}

#[inline(always)]
pub fn is_threaded() -> bool {
    RTS_THREADED.load(Ordering::Relaxed) || is_active()
}

#[inline(always)]
pub fn gc_requested() -> bool {
    GC_REQUESTED.load(Ordering::Acquire)
}

#[inline(always)]
pub fn enabled_capabilities() -> usize {
    ENABLED_CAPS.load(Ordering::Acquire).max(1)
}

/// Per-capability state. `machine` is a heap-allocated `Machine` owned for the process lifetime
/// (Cap 0's `Machine` is the initial `Box<Machine>` passed into `init`).
struct CapState {
    cap_id: usize,
    /// Pointer to this capability's `Machine` (never null; stable address).
    machine: *mut Machine,
    /// Currently loaded Haskell thread ID on this capability, or 0 when idle / parked with `Ctx` saved.
    cur: AtomicU64,
    /// Saved C stack pointer of this capability's idle scheduler loop (`worker_cap_main` or `cap0_idle_main`).
    sched_sp: AtomicUsize,
    /// Idle coroutine C stack for Cap 0 (workers use their OS thread stack directly).
    _idle_stack: Option<CStack>,
}

// SAFETY: `CapState::machine` is mutated exclusively by its owning OS thread while ACTIVE,
// or by the single GC leader during STW when `active_caps == 0`.
unsafe impl Send for CapState {}
unsafe impl Sync for CapState {}

/// Stop-the-world GC coordinator state (protected by `gc_mu`).
struct GcCoord {
    gc_in_progress: bool,
    active_caps: usize,
    epoch: u64,
}

/// Shared runtime metadata (`stable`, `weaks`, `named`) protected by `meta_mu`.
pub struct SharedMeta {
    pub stable: Vec<Word>,
    pub weaks: Vec<crate::ccall::WeakState>,
    pub named: HashMap<String, Word>,
}

/// One Haskell thread in SMP mode.
struct SmpThread {
    sp: usize,
    cstack: Option<CStack>,
    hstack: Option<CStack>,
    ctx: Ctx,
    /// `true` whenever this thread is NOT currently loaded in any capability's `Machine`.
    suspended: bool,
    state: State,
    /// `None` while sitting in `unstarted`; `Some(c)` once claimed by cap `c` or pinned by `forkOn#`.
    home_cap: Option<usize>,
    /// 0 unmasked, 1 masked uninterruptibly, 2 masked interruptibly.
    mask: u8,
    has_interrupt_state: bool,
    interrupted: bool,
    handoff: Word,
    has_handoff: bool,
    pending: VecDeque<(Word, Option<Tid>)>,
    marker: Option<Why>,
    os_thread: u64,
    interruptible: bool,
}

impl SmpThread {
    fn new(sp: usize, cstack: Option<CStack>, hstack: Option<CStack>, mask: u8, home_cap: Option<usize>) -> Self {
        SmpThread {
            sp,
            cstack,
            hstack,
            ctx: Ctx::empty(),
            suspended: true,
            state: State::Ready,
            home_cap,
            mask,
            has_interrupt_state: false,
            interrupted: false,
            handoff: 0,
            has_handoff: false,
            pending: VecDeque::new(),
            marker: None,
            os_thread: 0,
            interruptible: false,
        }
    }
}

/// Global SMP scheduler state (protected by `sched_mu`).
struct SmpSched {
    threads: IntMap<Tid, Box<SmpThread>>,
    next_id: Tid,
    /// Unstarted `forkIO` threads with `home_cap == None`; any idle cap may pull and home them.
    unstarted: VecDeque<Tid>,
    /// Per-capability FIFO queues of runnable threads already homed on cap `c`.
    cap_runq: Vec<VecDeque<Tid>>,
    /// Per-capability idle indicator (`true` iff cap `c` currently has no running thread).
    cap_idle: Vec<bool>,
    /// Monotonic generation bumped on every wakeup/spawn to avoid lost wakeups on `sched_cv`.
    gen: u64,
    /// MVar waiter queues by MVar key.
    mvar_waiters: IntMap<u64, VecDeque<Waiter>>,
    /// STM retry waiters.
    stm_waiters: VecDeque<Tid>,
    /// Threads sleeping in `delay#`.
    sleepers: Vec<(Instant, Tid)>,
    /// Threads currently executing a safe foreign call on a worker OS thread.
    in_foreign: usize,
    /// Returned foreign-call completions (`conc::Job` pushes here and signals `sched_cv`).
    returned: Arc<(Mutex<Vec<Tid>>, Condvar)>,
    /// Dead C/Haskell stacks waiting to be unmapped once no longer executing on them.
    dead_stacks: Vec<CStack>,
}

impl SmpSched {
    fn new(num_caps: usize) -> Self {
        let mut threads = IntMap::default();
        // Thread 1 (main) starts running on Cap 0.
        let mut main_t = Box::new(SmpThread::new(0, None, None, 0, Some(0)));
        main_t.suspended = false;
        threads.insert(1, main_t);

        let mut cap_idle = vec![true; num_caps];
        cap_idle[0] = false;

        SmpSched {
            threads,
            next_id: 2,
            unstarted: VecDeque::new(),
            cap_runq: (0..num_caps).map(|_| VecDeque::new()).collect(),
            cap_idle,
            gen: 0,
            mvar_waiters: IntMap::default(),
            stm_waiters: VecDeque::new(),
            sleepers: Vec::new(),
            in_foreign: 0,
            returned: Arc::new((Mutex::new(Vec::new()), Condvar::new())),
            dead_stacks: Vec::new(),
        }
    }

    fn ensure_cap_slots(&mut self, num_caps: usize) {
        while self.cap_runq.len() < num_caps {
            self.cap_runq.push(VecDeque::new());
            self.cap_idle.push(true);
        }
    }

    fn push_ready_tid(&mut self, tid: Tid) {
        let home = self.threads.get(&tid).and_then(|t| t.home_cap);
        match home {
            Some(c) => {
                if c < self.cap_runq.len() {
                    self.cap_runq[c].push_back(tid);
                } else {
                    self.cap_runq[0].push_back(tid);
                }
            }
            None => self.unstarted.push_back(tid),
        }
        self.gen = self.gen.wrapping_add(1);
    }

    fn wake(&mut self, tid: Tid, handoff: Option<Word>) {
        let Some(th) = self.threads.get_mut(&tid) else { return };
        th.state = State::Ready;
        if let Some(v) = handoff {
            th.handoff = v;
            th.has_handoff = true;
        } else {
            th.handoff = 0;
            th.has_handoff = false;
        }
        self.push_ready_tid(tid);
    }

    fn may_block(&self, tid: Tid) -> bool {
        let Some(t) = self.threads.get(&tid) else { return false };
        if t.marker.is_some() || t.interrupted {
            return false;
        }
        if !t.pending.is_empty() && t.mask != 1 {
            return false;
        }
        true
    }

    fn mark_interrupted_if_pending(&mut self, tid: Tid) {
        if let Some(t) = self.threads.get_mut(&tid) {
            if !t.pending.is_empty() && t.mask != 1 {
                t.interrupted = true;
                t.has_interrupt_state = true;
            }
        }
    }

    fn take_returned(&mut self) -> bool {
        if self.in_foreign == 0 {
            return false;
        }
        let back: Vec<Tid> = std::mem::take(&mut *self.returned.0.lock().unwrap_or_else(|e| e.into_inner()));
        let mut woke = false;
        for tid in back {
            self.in_foreign = self.in_foreign.saturating_sub(1);
            if let Some(th) = self.threads.get_mut(&tid) {
                th.state = State::Ready;
                self.push_ready_tid(tid);
                woke = true;
            }
        }
        woke
    }

    fn wake_due(&mut self) -> bool {
        let mut woke = self.take_returned();
        if self.sleepers.is_empty() {
            return woke;
        }
        let now = Instant::now();
        let mut due: Vec<(Instant, Tid)> = Vec::new();
        self.sleepers.retain(|s| {
            if s.0 <= now {
                due.push(*s);
                false
            } else {
                true
            }
        });
        if !due.is_empty() {
            due.sort_by_key(|s| s.0);
            for (_, t) in due {
                self.wake(t, None);
                woke = true;
            }
        }
        woke
    }

    fn has_work_for_cap(&self, cap: usize) -> bool {
        !self.cap_runq[cap].is_empty()
            || (!self.unstarted.is_empty() && cap < enabled_capabilities())
    }

    fn pick_for_cap(&mut self, cap: usize) -> Option<Tid> {
        if let Some(t) = self.cap_runq[cap].pop_front() {
            return Some(t);
        }
        if cap < enabled_capabilities() {
            if let Some(t) = self.unstarted.pop_front() {
                if let Some(th) = self.threads.get_mut(&t) {
                    th.home_cap = Some(cap);
                }
                return Some(t);
            }
        }
        None
    }

    fn push_mvar_waiter(&mut self, key: u64, tid: Tid, kind: u8, value: Word, front: bool) {
        let q = self.mvar_waiters.entry(key).or_default();
        let w = Waiter { tid, kind, value };
        if front {
            q.push_front(w);
        } else {
            q.push_back(w);
        }
    }

    fn pop_mvar_waiter(&mut self, key: u64) -> Option<Waiter> {
        let q = self.mvar_waiters.get_mut(&key)?;
        let w = q.pop_front();
        if q.is_empty() {
            self.mvar_waiters.remove(&key);
        }
        w
    }

    fn front_mvar_kind(&self, key: u64) -> u8 {
        self.mvar_waiters.get(&key).and_then(|q| q.front()).map_or(0, |w| w.kind)
    }

    fn remove_mvar_waiter(&mut self, key: u64, tid: Tid) {
        if let Some(q) = self.mvar_waiters.get_mut(&key) {
            q.retain(|w| w.tid != tid);
            if q.is_empty() {
                self.mvar_waiters.remove(&key);
            }
        }
    }

    fn unblock(&mut self, tid: Tid, why: Why) {
        match why {
            Why::Foreign => return,
            Why::MVar(key) | Why::MVarRead(key) => self.remove_mvar_waiter(key, tid),
            Why::Stm => self.stm_waiters.retain(|w| *w != tid),
            Why::Delay => self.sleepers.retain(|(_, w)| *w != tid),
            Why::Throw(target) => {
                if let Some(th) = self.threads.get_mut(&target) {
                    th.pending.retain(|(_, from)| *from != Some(tid));
                }
            }
        }
        if let Some(th) = self.threads.get_mut(&tid) {
            th.state = State::Ready;
            self.push_ready_tid(tid);
        }
    }

    fn wake_thrower(&mut self, s: Tid, target: Tid) {
        if self.threads.get(&s).is_some_and(|t| t.state == State::Blocked(Why::Throw(target))) {
            self.wake(s, None);
        }
    }

    fn all_idle_and_empty(&self) -> bool {
        self.cap_idle.iter().all(|&b| b)
            && self.unstarted.is_empty()
            && self.cap_runq.iter().all(|q| q.is_empty())
            && self.in_foreign == 0
            && self.sleepers.is_empty()
            && !crate::signals::pending()
    }

    fn resurrect(&mut self) -> bool {
        let mut found: Vec<(Tid, Why)> = self
            .threads
            .iter()
            .filter_map(|(&id, t)| match t.state {
                State::Blocked(why @ (Why::MVar(_) | Why::MVarRead(_) | Why::Stm)) => Some((id, why)),
                _ => None,
            })
            .collect();
        if found.is_empty() {
            found = self
                .threads
                .iter()
                .filter_map(|(&id, t)| match t.state {
                    State::Blocked(Why::Foreign) | State::Ready => None,
                    State::Blocked(why) => Some((id, why)),
                })
                .collect();
        }
        found.sort_by_key(|(id, _)| (*id == 1, std::cmp::Reverse(*id)));
        if let Some((id, why)) = found.into_iter().next() {
            self.unblock(id, why);
            if let Some(t) = self.threads.get_mut(&id) {
                t.marker = Some(why);
                t.has_interrupt_state = true;
            }
            return true;
        }
        false
    }

    fn next_sleep_timeout(&self) -> Option<Duration> {
        let first = self.sleepers.iter().map(|s| s.0).min()?;
        Some(first.saturating_duration_since(Instant::now()))
    }

    fn interrupt(&mut self, tid: Tid) -> Option<Interrupt> {
        let t = self.threads.get_mut(&tid)?;
        if !t.has_interrupt_state {
            return None;
        }
        if let Some(why) = t.marker.take() {
            t.interrupted = false;
            t.handoff = 0;
            t.has_handoff = false;
            t.has_interrupt_state = !t.pending.is_empty();
            return Some(if why == Why::Stm {
                Interrupt::BlockedOnSTM
            } else {
                Interrupt::BlockedOnMVar
            });
        }
        let forced = std::mem::take(&mut t.interrupted);
        if t.pending.is_empty() {
            t.has_interrupt_state = false;
            return None;
        }
        if !(t.mask == 0 || forced) {
            return None;
        }
        let (exc, from) = t.pending.pop_front()?;
        t.handoff = 0;
        t.has_handoff = false;
        t.has_interrupt_state = !t.pending.is_empty();
        if let Some(s) = from {
            self.wake_thrower(s, tid);
        }
        Some(Interrupt::Exception(exc))
    }

    fn status(&self, tid: Tid) -> (i64, i64, i64) {
        let Some(t) = self.threads.get(&tid) else {
            return (16, 0, 0); // ThreadFinished
        };
        let status = match t.state {
            State::Ready => 0,
            State::Blocked(Why::MVar(_)) => 1,
            State::Blocked(Why::MVarRead(_)) => 14,
            State::Blocked(Why::Stm) => 6,
            State::Blocked(Why::Delay) => 5,
            State::Blocked(Why::Throw(_)) => 12,
            State::Blocked(Why::Foreign) => 10,
        };
        let cap = t.home_cap.unwrap_or(0) as i64;
        (status, cap, 0)
    }

    fn roots(&mut self, out: &mut Vec<*mut Word>, mut codes: Option<&mut Vec<Word>>) {
        for t in self.threads.values_mut() {
            if t.suspended {
                t.ctx.roots(out, codes.as_deref_mut());
            }
            for (v, _) in t.pending.iter_mut() {
                out.push(v as *mut Word);
            }
            if t.has_handoff {
                out.push(&mut t.handoff as *mut Word);
            }
        }
        for q in self.mvar_waiters.values_mut() {
            for w in q.iter_mut() {
                if w.kind == WAIT_PUTTER {
                    out.push(&mut w.value as *mut Word);
                }
            }
        }
    }
}

/// Global SMP runtime singleton.
pub struct SmpRuntime {
    /// All capability records (only extended under STW when `active_caps == 0`).
    caps: std::cell::UnsafeCell<Vec<Box<CapState>>>,
    /// Number of capabilities created so far.
    num_caps: AtomicUsize,
    /// Atomic nursery TLAB bump pointer and limit (bytes, within Cap 0's `heap.nursery`).
    nursery_next: AtomicU64,
    nursery_end: AtomicU64,
    /// STW GC barrier lock and condvar.
    gc_mu: Mutex<GcCoord>,
    gc_cv: Condvar,
    /// Global scheduler lock and condvar.
    sched_mu: Mutex<SmpSched>,
    sched_cv: Condvar,
    /// Shared metadata (`stable`, `weaks`, `named`).
    meta_mu: Mutex<SharedMeta>,
    /// Lock for concurrent old-gen `alloc_large`, `alloc_pinned`, and `is_pinned` on Cap 0's heap.
    heap_mu: Mutex<()>,
    /// Reusable buffer for merging per-cap remembered sets during minor GC.
    merged_rem: std::cell::UnsafeCell<Vec<Word>>,
}

// SAFETY: `caps` and `merged_rem` are only mutably accessed during STW GC when `active_caps == 0`;
// individual `CapState`s are read-only by index while mutators run.
unsafe impl Send for SmpRuntime {}
unsafe impl Sync for SmpRuntime {}

static SMP_RT: OnceLock<SmpRuntime> = OnceLock::new();

#[inline(always)]
fn rt() -> &'static SmpRuntime {
    SMP_RT.get().expect("internal: SMP runtime not initialized")
}

impl SmpRuntime {
    /// Returns `&CapState` for `cap_id` (valid while mutators run because `caps` is only grown during STW).
    #[inline(always)]
    fn cap(&self, cap_id: usize) -> &CapState {
        // SAFETY: `caps` is only mutated during STW when `active_caps == 0`.
        unsafe { &*(&*self.caps.get())[cap_id] }
    }

    #[inline(always)]
    fn cap0_machine(&self) -> *mut Machine {
        self.cap(0).machine
    }

    /// TLAB size scaled to nursery and capability count.
    #[inline(always)]
    fn tlab_words(&self) -> usize {
        let end = self.nursery_end.load(Ordering::Relaxed);
        let n = self.num_caps.load(Ordering::Relaxed).max(1);
        // SAFETY: `cap0` is valid for process lifetime; reading `nursery_words` is advisory.
        let nwords = unsafe { (*self.cap0_machine()).heap.nursery_words };
        let _ = end;
        (nwords / (n * 4)).clamp(1024, TLAB_WORDS)
    }
}

/// Initializes the SMP runtime with `num_caps` capabilities (Cap 0 is the calling OS thread).
/// Must be called on Cap 0 before any threads are forked (or from `setNumCapabilities` while single-threaded).
pub fn init(cap0: &mut Machine, num_caps: usize) {
    let num_caps = num_caps.max(2);
    cap0.cap_id = 0;
    cap0.disarm_clean();

    // Ensure the nursery has comfortable room for `num_caps` TLABs.
    let min_nursery = (num_caps * TLAB_WORDS * 4).min(cap0.heap.nursery_max);
    if cap0.heap.nursery_words < min_nursery {
        cap0.heap.nursery_words = min_nursery;
    }

    // Move Cap 0's `stable`, `weaks`, `named` into shared metadata.
    let meta = SharedMeta {
        stable: std::mem::take(&mut cap0.stable),
        weaks: std::mem::take(&mut cap0.weaks),
        named: cap0.named.take().unwrap_or_default(),
    };

    // Build Cap 0 idle coroutine stack (used if a forked thread finishes on Cap 0 while Thread 1 is blocked).
    let idle_stack = CStack::new(4 << 20).expect("cannot allocate Cap 0 idle stack");
    let idle_sp = (idle_stack.top() & !15) - 72;
    let words = [0, 0, cap0_idle_main as usize, 0, 0, 0, hsc_coro_start as usize];
    for (i, w) in words.iter().enumerate() {
        // SAFETY: fresh CStack top.
        unsafe { *((idle_sp + 8 * i) as *mut usize) = *w };
    }

    let nursery_cur = cap0.hp;
    let nursery_end = cap0.heap.nursery + (cap0.heap.nursery_words as Word) * 8;

    let mut caps: Vec<Box<CapState>> = Vec::with_capacity(num_caps);
    caps.push(Box::new(CapState {
        cap_id: 0,
        machine: cap0 as *mut Machine,
        cur: AtomicU64::new(cap0.tid),
        sched_sp: AtomicUsize::new(idle_sp),
        _idle_stack: Some(idle_stack),
    }));

    for c in 1..num_caps {
        let worker = Box::into_raw(Machine::new_worker(cap0, c));
        caps.push(Box::new(CapState {
            cap_id: c,
            machine: worker,
            cur: AtomicU64::new(0),
            sched_sp: AtomicUsize::new(0),
            _idle_stack: None,
        }));
    }

    let runtime = SmpRuntime {
        caps: std::cell::UnsafeCell::new(caps),
        num_caps: AtomicUsize::new(num_caps),
        nursery_next: AtomicU64::new(nursery_cur),
        nursery_end: AtomicU64::new(nursery_end),
        gc_mu: Mutex::new(GcCoord { gc_in_progress: false, active_caps: 1, epoch: 0 }),
        gc_cv: Condvar::new(),
        sched_mu: Mutex::new(SmpSched::new(num_caps)),
        sched_cv: Condvar::new(),
        meta_mu: Mutex::new(meta),
        heap_mu: Mutex::new(()),
        merged_rem: std::cell::UnsafeCell::new(Vec::new()),
    };

    let _ = SMP_RT.set(runtime);
    ENABLED_CAPS.store(num_caps, Ordering::Release);
    RTS_THREADED.store(true, Ordering::Release);
    crate::ccall::set_num_capabilities_globals(num_caps as u32);

    // Give Cap 0 its initial TLAB from the remaining nursery.
    cap0.hp = 0;
    cap0.hplim = 0;
    let _ = refill_tlab(cap0, 1024);

    // Activate SMP mode BEFORE spawning worker threads.
    SMP_ACTIVE.store(true, Ordering::SeqCst);

    // Start the 20ms preemption ticker so time-slicing works on every cap.
    conc::ensure_ticker();

    // Spawn worker OS threads for caps 1..num_caps.
    for c in 1..num_caps {
        spawn_worker_thread(c);
    }
}

fn spawn_worker_thread(cap_id: usize) {
    let _ = std::thread::Builder::new()
        .name(format!("hsc-cap-{cap_id}"))
        .stack_size(8 << 20)
        .spawn(move || worker_cap_main(cap_id));
}

/// Dynamic `setNumCapabilities(n)` implementation.
pub fn set_num_capabilities(m: &mut Machine, n: usize) {
    let n = n.max(1);
    if !is_active() {
        if n > 1 && !m.conc.multi() {
            init(m, n);
        } else {
            ENABLED_CAPS.store(n, Ordering::Release);
            crate::ccall::set_enabled_capabilities_global(n as u32);
        }
        return;
    }

    let rt = rt();
    let cur_total = rt.num_caps.load(Ordering::Acquire);
    if n <= cur_total {
        ENABLED_CAPS.store(n, Ordering::Release);
        crate::ccall::set_enabled_capabilities_global(n as u32);
        return;
    }

    // Need to add new worker capabilities: stop the world cleanly so `rt.caps` can grow safely.
    let mut newly_spawned: Vec<usize> = Vec::new();
    {
        let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
        while g.gc_in_progress {
            g.active_caps -= 1;
            if g.active_caps == 0 {
                rt.gc_cv.notify_all();
            }
            while g.gc_in_progress {
                g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
            }
            g.active_caps += 1;
        }
        let cur_total = rt.num_caps.load(Ordering::Acquire);
        if n > cur_total {
            g.gc_in_progress = true;
            GC_REQUESTED.store(true, Ordering::Release);
            PREEMPT.store(true, Ordering::Release);
            g.active_caps -= 1;
            while g.active_caps > 0 {
                g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
            }
            drop(g);

            // World is stopped! Safely grow `caps` and `sched`.
            {
                let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
                sched.ensure_cap_slots(n);
                // SAFETY: world is stopped (`active_caps == 0`), exclusive access to `rt.caps`.
                let caps = unsafe { &mut *rt.caps.get() };
                let cap0 = unsafe { &*caps[0].machine };
                for c in caps.len()..n {
                    let worker = Box::into_raw(Machine::new_worker(cap0, c));
                    caps.push(Box::new(CapState {
                        cap_id: c,
                        machine: worker,
                        cur: AtomicU64::new(0),
                        sched_sp: AtomicUsize::new(0),
                        _idle_stack: None,
                    }));
                    newly_spawned.push(c);
                }
                rt.num_caps.store(n, Ordering::Release);
                ENABLED_CAPS.store(n, Ordering::Release);
                crate::ccall::set_num_capabilities_globals(n as u32);
            }

            let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
            g.gc_in_progress = false;
            g.epoch += 1;
            GC_REQUESTED.store(false, Ordering::Release);
            g.active_caps += 1;
            rt.gc_cv.notify_all();
        } else {
            ENABLED_CAPS.store(n, Ordering::Release);
            crate::ccall::set_enabled_capabilities_global(n as u32);
        }
    }
    for c in newly_spawned {
        spawn_worker_thread(c);
    }
}

/// Resets SMP state in the child process after `fork()`.
pub fn after_fork(m: &mut Machine) {
    if !is_active() {
        return;
    }
    // In a forked child, only the calling OS thread exists; disable SMP and fall back to single-core.
    SMP_ACTIVE.store(false, Ordering::SeqCst);
    GC_REQUESTED.store(false, Ordering::SeqCst);
    ENABLED_CAPS.store(1, Ordering::SeqCst);
    crate::ccall::set_num_capabilities_globals(1);
    let _ = m;
}

// ============================================================================
// TLAB Allocation & Stop-The-World GC
// ============================================================================

/// Atomically carves a fresh nursery TLAB for `m` of at least `need_words` words.
/// Returns `true` on success, `false` if the shared nursery is exhausted.
pub fn refill_tlab(m: &mut Machine, need_words: usize) -> bool {
    let rt = rt();
    let min_bytes = (need_words.max(2) as Word) * 8;
    let want_bytes = (need_words.max(rt.tlab_words()) as Word) * 8;
    let end = rt.nursery_end.load(Ordering::Acquire);
    loop {
        let cur = rt.nursery_next.load(Ordering::Relaxed);
        let avail = end.saturating_sub(cur);
        if avail < min_bytes {
            return false;
        }
        let take = avail.min(want_bytes);
        if rt
            .nursery_next
            .compare_exchange_weak(cur, cur + take, Ordering::AcqRel, Ordering::Relaxed)
            .is_ok()
        {
            m.hp = cur;
            m.hplim = cur + take;
            return true;
        }
    }
}

/// Called by an ACTIVE capability when it notices `GC_REQUESTED` is set.
#[cold]
pub fn enter_safepoint() {
    let rt = rt();
    let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
    if !g.gc_in_progress {
        return;
    }
    g.active_caps -= 1;
    if g.active_caps == 0 {
        rt.gc_cv.notify_all();
    }
    while g.gc_in_progress {
        g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
    }
    g.active_caps += 1;
}

/// Transitions an ACTIVE capability to PARKED before blocking on `sched_cv`.
fn enter_parked() {
    let rt = rt();
    let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
    g.active_caps -= 1;
    if g.gc_in_progress && g.active_caps == 0 {
        rt.gc_cv.notify_all();
    }
}

/// Transitions a PARKED capability back to ACTIVE after waking (waiting if STW GC is running).
fn leave_parked() {
    let rt = rt();
    let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
    while g.gc_in_progress {
        g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
    }
    g.active_caps += 1;
}

/// Ensures `m` has room for `need` words (or performs a forced major GC if `m.force_major`).
/// First tries lock-free TLAB refill unless `force_major` is set; on exhaustion triggers STW GC.
pub fn collect(m: &mut Machine, need: usize) {
    let force_major = std::mem::take(&mut m.force_major);
    loop {
        if !force_major && !gc_requested() && refill_tlab(m, need) {
            return;
        }
        let rt = rt();
        let did_lead = {
            let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
            if g.gc_in_progress {
                g.active_caps -= 1;
                if g.active_caps == 0 {
                    rt.gc_cv.notify_all();
                }
                while g.gc_in_progress {
                    g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
                }
                g.active_caps += 1;
                false
            } else {
                g.gc_in_progress = true;
                GC_REQUESTED.store(true, Ordering::Release);
                PREEMPT.store(true, Ordering::Release);
                g.active_caps -= 1;
                while g.active_caps > 0 {
                    g = rt.gc_cv.wait(g).unwrap_or_else(|e| e.into_inner());
                }
                drop(g);

                // World is stopped! Run collection across all capabilities and suspended threads.
                smp_collect(rt, m.cap_id, need, force_major);

                let mut g = rt.gc_mu.lock().unwrap_or_else(|e| e.into_inner());
                g.gc_in_progress = false;
                g.epoch += 1;
                GC_REQUESTED.store(false, Ordering::Release);
                g.active_caps += 1;
                rt.gc_cv.notify_all();
                true
            }
        };

        if m.hp.saturating_add((need.max(2) as Word) * 8) <= m.hplim {
            if !force_major || did_lead {
                return;
            }
        }
        if refill_tlab(m, need) && (!force_major || did_lead) {
            return;
        }
        // If we were a follower and `force_major` or `need` still wasn't satisfied, loop to lead GC.
    }
}

/// Runs stop-the-world GC while `active_caps == 0` (all other caps parked or stopped at `gc_cv`).
fn smp_collect(rt: &SmpRuntime, leader_cap: usize, need: usize, force_major: bool) {
    let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
    let mut meta = rt.meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    let _heap_guard = rt.heap_mu.lock().unwrap_or_else(|e| e.into_inner());

    // SAFETY: world is stopped (`active_caps == 0`).
    let caps = unsafe { &mut *rt.caps.get() };
    let num_caps = caps.len();
    let cap0: &mut Machine = unsafe { &mut *caps[0].machine };

    // Lazily load selector table on Cap 0 once.
    if !cap0.selectors_loaded {
        cap0.selectors_loaded = true;
        let (raw, count) = cap0.selectors_raw;
        if !raw.is_null() && count > 0 {
            let sel_base = raw as usize;
            let entries: Vec<(Word, u32, u32)> = (0..count)
                .map(|i| {
                    // SAFETY: `selectors_raw` points to immutable `.rodata` emitted by codegen.
                    let [code_off, con_id, field_word] = unsafe { *raw.add(i) };
                    let code = sel_base.wrapping_add_signed(code_off as i32 as isize) as Word;
                    (code, con_id, field_word)
                })
                .collect();
            cap0.selectors = super::gc::SelectorTable::new(&entries);
        }
    }

    // Disarm any clean-stack barrier on all caps.
    for c in caps.iter() {
        // SAFETY: world is stopped.
        unsafe { (*c.machine).disarm_clean() };
    }

    let generational = cap0.heap.generational;
    let nursery_next = rt.nursery_next.load(Ordering::Relaxed);
    let used = (nursery_next.saturating_sub(cap0.heap.nursery) / 8) as usize;
    let budget = (cap0.heap.old_target * 8).max(64 << 20);
    let major = !generational
        || force_major
        || std::mem::take(&mut cap0.force_major)
        || cap0.heap.nepotism_major
        || cap0.heap.pinned_since_gc > budget
        || need > cap0.heap.nursery_max / 2
        || cap0.heap.old_words() + cap0.heap.surv_used >= cap0.heap.old_target;

    let cafs = major && cap0.cafs.on;
    let mut codes: Vec<Word> = Vec::new();
    let mut locs = std::mem::take(&mut cap0.root_buf);
    locs.clear();

    // 1. Globals (major GC only; global closures live in old-gen).
    if major {
        for i in 0..cap0.prog.nglobals {
            if cafs && cap0.cafs.is_collectable(i) {
                continue;
            }
            // SAFETY: globals table has `nglobals` slots.
            locs.push(unsafe { cap0.globals.add(i) });
        }
    }

    // 2. Shared metadata (`stable`, `named`).
    for s in meta.stable.iter_mut() {
        locs.push(s as *mut Word);
    }
    for v in meta.named.values_mut() {
        locs.push(v as *mut Word);
    }

    // 3. Active capability `Machine`s (only caps currently hosting a running thread: `cur != 0`).
    for c in caps.iter() {
        if c.cur.load(Ordering::Relaxed) == 0 {
            continue;
        }
        // SAFETY: world is stopped; cap `c` holds a live running thread whose `Ctx` is in `cm`.
        let cm: &mut Machine = unsafe { &mut *c.machine };
        if cafs {
            codes.push(cm.resume);
            codes.extend_from_slice(&cm.resume_stack);
        }
        for a in cm.args.iter_mut() {
            locs.push(a as *mut Word);
        }
        for saved in cm.saved_args.iter_mut() {
            for a in saved.iter_mut() {
                locs.push(a as *mut Word);
            }
        }
        locs.push(&mut cm.r1 as *mut Word);
        locs.push(&mut cm.exc as *mut Word);
        for (t, v) in cm.stm_log.iter_mut() {
            locs.push(t as *mut Word);
            locs.push(v as *mut Word);
        }
        for (t, v) in cm.stm_reads.iter_mut() {
            locs.push(t as *mut Word);
            locs.push(v as *mut Word);
        }
        super::stack_roots_codes(cm.sp, cm.top, &mut locs, cafs.then_some(&mut codes));
    }

    // 4. Suspended threads, pending async exceptions, MVar handoffs, and MVar putter values.
    sched.roots(&mut locs, cafs.then_some(&mut codes));

    let cur = cap0.heap.surv_cur;
    let mut still_young = std::mem::take(&mut cap0.still_young_buf);
    still_young.clear();
    let words = cap0.heap.nursery_words;

    if !major {
        // Merge per-cap remembered sets.
        // SAFETY: world is stopped.
        let merged = unsafe { &mut *rt.merged_rem.get() };
        merged.clear();
        for c in caps.iter() {
            // SAFETY: world is stopped.
            let cm: &Machine = unsafe { &*c.machine };
            let n = cm.rem_count();
            if n > 1 {
                merged.extend_from_slice(&cm.rem_buf[1..n]);
            }
        }
        if merged.len() > 1 {
            merged.sort_unstable();
            merged.dedup();
        }
        // SAFETY: world is stopped; all roots and remembered sets are gathered.
        let surv = unsafe {
            super::gc::collect_minor(&mut cap0.heap, used, &locs, merged, &mut still_young, &cap0.selectors)
        };
        cap0.heap.surv_cur = 1 - cur;
        cap0.heap.surv_used = surv;
        let floor = NURSERY_MIN_WORDS
            .max(4 * cap0.prog.nglobals + (1 << 14))
            .max((num_caps * TLAB_WORDS * 2).min(cap0.heap.nursery_max));
        if 4 * surv > words && 2 * words <= cap0.heap.nursery_max {
            cap0.heap.nursery_words = 2 * words;
        } else if 32 * surv < words && words / 2 >= floor {
            cap0.heap.nursery_words = words / 2;
        }
    } else {
        let caf = cafs.then(|| super::gc::CafRun {
            cafs: &mut cap0.cafs,
            globals: cap0.globals,
            codes: std::mem::take(&mut codes),
        });
        // SAFETY: world is stopped; all roots are gathered.
        unsafe {
            super::gc::collect_with_selectors(&mut cap0.heap, &locs, need, used, &cap0.selectors, caf);
        }
        cap0.heap.surv_used = 0;
        still_young.clear();
    }

    // Rebuild Cap 0's remembered set from `still_young`, and clear worker caps' remembered sets.
    let need_rem = 1 + still_young.len();
    if need_rem > cap0.rem_buf.len() {
        cap0.rem_buf.resize(need_rem.next_power_of_two(), 0);
        cap0.rem_end = cap0.rem_buf.as_ptr() as Word + (cap0.rem_buf.len() as Word) * 8;
    }
    let mut rem_n = 1usize;
    let mut prev: Word = 0;
    for &obj in &still_young {
        if obj != prev {
            cap0.rem_buf[rem_n] = obj;
            rem_n += 1;
            prev = obj;
        }
    }
    cap0.rem_ptr = cap0.rem_buf.as_mut_ptr() as Word + (rem_n as Word) * 8;
    for c in caps.iter().skip(1) {
        // SAFETY: world is stopped.
        let cm: &mut Machine = unsafe { &mut *c.machine };
        cm.rem_ptr = cm.rem_buf.as_mut_ptr() as Word + 8;
    }
    if still_young.capacity() > 4 * still_young.len().max(1 << 14) {
        still_young.shrink_to(2 * still_young.len());
    }
    cap0.still_young_buf = still_young;

    // Resize nursery if needed.
    if generational {
        let len = cap0.heap.nursery_max;
        let usual = NURSERY_WORDS
            .max(4 * cap0.prog.nglobals + (1 << 14))
            .max(num_caps * TLAB_WORDS * 4);
        let usual_max = usual.max(NURSERY_MAX_WORDS);
        if (need > len / 2 || (len > usual_max && need <= usual / 2)) && cap0.heap.surv_used == 0 {
            if need > len / 2 {
                let want = (2 * need).next_power_of_two();
                cap0.heap.set_nursery(want, want);
            } else {
                cap0.heap.set_nursery(usual, usual_max);
            }
        }
    } else {
        let want = (2 * cap0.heap.last_live).max(cap0.heap.min_old).max(2 * need);
        if want > cap0.heap.nursery_max {
            cap0.heap.set_nursery(want, want);
        }
        cap0.heap.nursery_words = cap0.heap.nursery_max;
    }

    if 2 * need > cap0.heap.nursery_words {
        cap0.heap.nursery_words = (2 * need).next_power_of_two().min(cap0.heap.nursery_max);
    }

    if locs.capacity() > 4 * locs.len().max(1 << 16) {
        locs.shrink_to(2 * locs.len());
    }
    cap0.root_buf = locs;

    // Reset shared nursery bump allocator and broadcast updated `nursery_lo` / `nursery_len`.
    let nbase = cap0.heap.nursery;
    let nend = nbase + (cap0.heap.nursery_words as Word) * 8;
    let (nlo, nlen) = if generational {
        (nbase, (cap0.heap.young_words as Word) * 8)
    } else {
        (0, Word::MAX)
    };
    let mut bump = nbase;
    let tlab_bytes = ((cap0.heap.nursery_words / (num_caps * 4)).clamp(1024, TLAB_WORDS) as Word) * 8;

    // First carve a TLAB for the requesting cap with at least `need` words.
    let leader_need_bytes = (need.max(2) as Word) * 8;
    let leader_take = leader_need_bytes.max(tlab_bytes).min(nend.saturating_sub(bump));
    let leader_hp = bump;
    bump += leader_take;

    for c in caps.iter() {
        // SAFETY: world is stopped.
        let cm: &mut Machine = unsafe { &mut *c.machine };
        cm.nursery_lo = nlo;
        cm.nursery_len = nlen;
        cm.resv = 0;
        if c.cap_id == leader_cap {
            cm.hp = leader_hp;
            cm.hplim = leader_hp + leader_take;
        } else {
            let avail = nend.saturating_sub(bump);
            let take = avail.min(tlab_bytes);
            if take >= 16 {
                cm.hp = bump;
                cm.hplim = bump + take;
                bump += take;
            } else {
                cm.hp = 0;
                cm.hplim = 0;
            }
        }
    }
    rt.nursery_next.store(bump, Ordering::Release);
    rt.nursery_end.store(nend, Ordering::Release);

    // Free any dead C/Haskell stacks accumulated from finished threads.
    sched.dead_stacks.clear();
}

// ============================================================================
// Thread-Safe Heap & Metadata Helpers (Old-gen Large/Pinned, Stable/Weaks/Named)
// ============================================================================

/// Allocates a large object in Cap 0's shared old generation under `heap_mu`.
pub fn alloc_large(m: &mut Machine, words: usize, may_hold_young: bool) -> Word {
    let rt = rt();
    let p = {
        let _g = rt.heap_mu.lock().unwrap_or_else(|e| e.into_inner());
        // SAFETY: protected by `heap_mu` (and GC holds `heap_mu` during STW).
        let cap0 = unsafe { &mut *rt.cap0_machine() };
        cap0.heap.alloc_large(words, 0)
    };
    if may_hold_young {
        m.remember(p);
    }
    let floor = m.resv.max(m.hp).min(m.hplim);
    m.hplim = m.hplim.saturating_sub((words as Word) * 8).max(floor);
    p
}

/// Allocates a pinned byte array in Cap 0's shared heap under `heap_mu`.
pub fn alloc_pinned_bytes(m: &mut Machine, n: usize, align: usize, pinned: bool) -> Word {
    let rt = rt();
    let need_gc = {
        let _g = rt.heap_mu.lock().unwrap_or_else(|e| e.into_inner());
        let cap0 = unsafe { &*rt.cap0_machine() };
        let budget = (cap0.heap.old_target * 8).max(64 << 20);
        cap0.heap.pinned_since_gc > budget
    };
    if need_gc {
        collect(m, 0);
    }
    let words = n.div_ceil(8);
    let _g = rt.heap_mu.lock().unwrap_or_else(|e| e.into_inner());
    let cap0 = unsafe { &mut *rt.cap0_machine() };
    heap::tag_ptr(
        cap0.heap
            .alloc_pinned(1 + words, align, heap::header(kind::BYTES, words as u32, n as u32), pinned),
        1,
    )
}

/// Checks whether `p` is pinned in Cap 0's shared heap under `heap_mu`.
pub fn is_pinned(p: Word) -> bool {
    let rt = rt();
    let _g = rt.heap_mu.lock().unwrap_or_else(|e| e.into_inner());
    let cap0 = unsafe { &*rt.cap0_machine() };
    cap0.heap.is_pinned(p)
}

pub fn make_stable_ptr(v: Word) -> usize {
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    if meta.stable.is_empty() {
        meta.stable.push(0);
    }
    meta.stable.push(v);
    meta.stable.len() - 1
}

pub fn deref_stable_ptr(idx: usize) -> Word {
    if idx == 0 {
        return 0;
    }
    let meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    meta.stable.get(idx).copied().unwrap_or(0)
}

pub fn free_stable_ptr(idx: usize) {
    if idx == 0 {
        return;
    }
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(s) = meta.stable.get_mut(idx) {
        *s = 0;
    }
}

pub fn alloc_weak() -> u32 {
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    let id = meta.weaks.len() as u32;
    meta.weaks.push(Default::default());
    id
}

pub fn is_weak_dead(m: &Machine, w: Word) -> bool {
    let h = m.heap_get(w, 0);
    let i = heap::aux_of(h) as usize;
    if heap::kind_of(h) != kind::REF || heap::size_of(h) != 2 {
        return false;
    }
    let meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    meta.weaks.get(i).is_some_and(|s| s.dead)
}

pub fn add_weak_c_finalizer(m: &Machine, w: Word, entry: (u64, u64, bool, u64)) -> i64 {
    let h = m.heap_get(w, 0);
    let i = heap::aux_of(h) as usize;
    if heap::kind_of(h) != kind::REF || heap::size_of(h) != 2 {
        return 0;
    }
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    match meta.weaks.get_mut(i) {
        Some(s) if !s.dead => {
            s.c_finalizers.push(entry);
            1
        }
        _ => 0,
    }
}

pub fn finalize_weak(m: &Machine, w: Word) -> Option<Vec<(u64, u64, bool, u64)>> {
    let h = m.heap_get(w, 0);
    let i = heap::aux_of(h) as usize;
    if heap::kind_of(h) != kind::REF || heap::size_of(h) != 2 {
        return None;
    }
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    meta.weaks.get_mut(i).and_then(|s| s.finalize())
}

pub fn get_or_set_named(name: &str, given: Word) -> Word {
    let mut meta = rt().meta_mu.lock().unwrap_or_else(|e| e.into_inner());
    let stored = meta.named.get(name).copied().unwrap_or(0);
    if stored == 0 {
        meta.named.insert(name.to_string(), given);
        given
    } else {
        stored
    }
}

// ============================================================================
// Capability Worker Loop & Coroutine Switching
// ============================================================================

/// Entry point for worker capability OS threads (`1..N-1`).
/// Starts PARKED (not counted in `active_caps`); only becomes ACTIVE when running a Haskell thread.
fn worker_cap_main(cap_id: usize) -> ! {
    crate::signals::block_all();
    let rt = rt();
    let cap = rt.cap(cap_id);
    let mp = cap.machine;
    // Register thread-local `CURRENT` machine pointer for this capability OS thread.
    // SAFETY: `mp` is owned exclusively by this worker OS thread.
    super::set_current(unsafe { &mut *mp });

    loop {
        // Wait while PARKED until work arrives for this capability.
        let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        loop {
            sched.wake_due();
            if sched.has_work_for_cap(cap_id) {
                break;
            }
            if sched.all_idle_and_empty() && sched.resurrect() {
                rt.sched_cv.notify_all();
                continue;
            }
            if let Some(wait) = sched.next_sleep_timeout() {
                let (g, _) = rt
                    .sched_cv
                    .wait_timeout(sched, wait.min(Duration::from_millis(10)))
                    .unwrap_or_else(|e| e.into_inner());
                sched = g;
            } else {
                sched = rt.sched_cv.wait(sched).unwrap_or_else(|e| e.into_inner());
            }
        }
        drop(sched);

        // Transition PARKED -> ACTIVE (waits if STW GC is in progress).
        leave_parked();

        // Try to claim and run a ready thread on this capability.
        let next_sp = {
            let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            sched.dead_stacks.clear();
            sched.wake_due();
            if let Some(next) = sched.pick_for_cap(cap_id) {
                sched.cap_idle[cap_id] = false;
                let th = sched.threads.get_mut(&next).expect("ready thread missing");
                th.suspended = false;
                // SAFETY: this cap is ACTIVE and owns `mp`.
                th.ctx.restore_from(unsafe { &mut *mp }, next);
                cap.cur.store(next, Ordering::Release);
                Some(th.sp)
            } else {
                None
            }
        };

        if let Some(to_sp) = next_sp {
            let mut my_sp: usize = 0;
            cap.sched_sp.store(0, Ordering::Relaxed);
            // Save our `sched_sp` pointer address so `exit_thread_smp` can swap back here.
            // Wait: `hsc_coro_swap` writes `rsp` into `&mut my_sp` — store it directly into `cap.sched_sp`!
            let save_ptr = cap.sched_sp.as_ptr();
            let _ = &mut my_sp;
            // SAFETY: switches from worker OS stack into the Haskell coroutine, returning here when
            // a coroutine exits and no other runnable thread exists on this cap.
            unsafe { hsc_coro_swap(save_ptr, to_sp) };
            // Returned from a finished coroutine: `cap.cur` is 0 and `cap_idle[cap_id]` is true!
        }

        // Transition ACTIVE -> PARKED before looping to wait on `sched_cv`.
        enter_parked();
    }
}

/// Idle coroutine on Cap 0: entered ONLY when a forked thread finishes on Cap 0 while Thread 1
/// is still blocked and Cap 0 has no other ready thread.
extern "C" fn cap0_idle_main(_arg: usize) -> ! {
    let rt = rt();
    let cap = rt.cap(0);
    let mp = cap.machine;
    loop {
        // We arrive here ACTIVE with `cap.cur == 0` and `cap_idle[0] == true`.
        let next_sp = {
            let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            sched.dead_stacks.clear();
            sched.wake_due();
            if let Some(next) = sched.pick_for_cap(0) {
                sched.cap_idle[0] = false;
                let th = sched.threads.get_mut(&next).expect("ready thread missing");
                th.suspended = false;
                th.ctx.restore_from(unsafe { &mut *mp }, next);
                cap.cur.store(next, Ordering::Release);
                Some(th.sp)
            } else {
                None
            }
        };
        if let Some(to_sp) = next_sp {
            unsafe { hsc_coro_swap(cap.sched_sp.as_ptr(), to_sp) };
            continue;
        }

        // No work for Cap 0: park cleanly while waiting on `sched_cv`.
        let (gen, timeout) = {
            let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            sched.wake_due();
            if sched.has_work_for_cap(0) {
                continue;
            }
            if sched.all_idle_and_empty() {
                if sched.resurrect() {
                    rt.sched_cv.notify_all();
                    continue;
                }
                std::process::exit(1);
            }
            (sched.gen, sched.next_sleep_timeout())
        };
        enter_parked();
        {
            let sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            if sched.gen == gen && !sched.has_work_for_cap(0) {
                if let Some(wait) = timeout {
                    let _ = rt.sched_cv.wait_timeout(sched, wait.min(Duration::from_millis(10)));
                } else {
                    let _ = rt.sched_cv.wait_timeout(sched, Duration::from_millis(10));
                }
            }
        }
        leave_parked();
    }
}

/// Switches the current capability from its running thread (`me`) to the next ready thread
/// (or parks in-place until a thread becomes ready for this capability).
/// Caller MUST have already marked `me` as Blocked or pushed `me` to `cap_runq[cap]` (or yielded).
#[inline(never)]
pub fn switch(mp: *mut Machine) {
    let rt = rt();
    let (cap_id, me) = unsafe {
        let m = &*mp;
        (m.cap_id, m.tid)
    };
    let cap = rt.cap(cap_id);

    // Save `me`'s registers into its `SmpThread.ctx` and mark it suspended (`cap.cur = 0`).
    let me_sp_ptr: *mut usize = {
        let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.dead_stacks.clear();
        let th = sched.threads.get_mut(&me).expect("current thread missing");
        th.ctx.save_into(unsafe { &mut *mp });
        th.suspended = true;
        cap.cur.store(0, Ordering::Release);
        &mut th.sp as *mut usize
    };

    loop {
        if crate::signals::pending() && cap_id == 0 {
            // Wake `me` or handle signals on Cap 0 after resuming; check below.
        }
        let (next_opt, gen, timeout, signal_wake) = {
            let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            sched.wake_due();
            if let Some(next) = sched.pick_for_cap(cap_id) {
                sched.cap_idle[cap_id] = false;
                let th = sched.threads.get_mut(&next).expect("ready thread missing");
                th.suspended = false;
                th.ctx.restore_from(unsafe { &mut *mp }, next);
                cap.cur.store(next, Ordering::Release);
                (Some((next, th.sp)), 0, None, false)
            } else if crate::signals::pending() && cap_id == 0 {
                // Temporarily resume `me` to spawn signal handler thread, then re-switch.
                let th = sched.threads.get_mut(&me).expect("current thread missing");
                th.suspended = false;
                th.ctx.restore_from(unsafe { &mut *mp }, me);
                cap.cur.store(me, Ordering::Release);
                (None, 0, None, true)
            } else {
                sched.cap_idle[cap_id] = true;
                if sched.all_idle_and_empty() {
                    if sched.resurrect() {
                        rt.sched_cv.notify_all();
                        continue;
                    }
                    std::process::exit(1);
                }
                (None, sched.gen, sched.next_sleep_timeout(), false)
            }
        };

        if signal_wake {
            unsafe { conc::start_signal_handlers(&mut *mp) };
            // Re-save `me` and continue picking.
            let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            let th = sched.threads.get_mut(&me).expect("current thread missing");
            th.ctx.save_into(unsafe { &mut *mp });
            th.suspended = true;
            cap.cur.store(0, Ordering::Release);
            continue;
        }

        if let Some((next, next_sp)) = next_opt {
            if next != me {
                // SAFETY: swaps C stack from `me` to `next`; when `me` is later resumed, its `Ctx`
                // has already been restored into `mp` and `cap.cur == me`.
                unsafe { hsc_coro_swap(me_sp_ptr, next_sp) };
            }
            return;
        }

        // No work for this cap: transition ACTIVE -> PARKED, wait on `sched_cv`, then PARKED -> ACTIVE.
        enter_parked();
        {
            let sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            if sched.gen == gen && !sched.has_work_for_cap(cap_id) {
                if let Some(wait) = timeout {
                    let _ = rt.sched_cv.wait_timeout(sched, wait.min(Duration::from_millis(10)));
                } else {
                    let _ = rt.sched_cv.wait_timeout(sched, Duration::from_millis(10));
                }
            }
        }
        leave_parked();
    }
}

/// Body of every forked Haskell thread in SMP mode.
extern "C" fn coro_main_smp(tid: usize) -> ! {
    let tid = tid as Tid;
    let mp = super::current();
    let action = unsafe {
        let m = &mut *mp;
        let a = m.args[0];
        m.args[0] = 0;
        m.prim_nargs = 0;
        // Push state token below the stop frame that `fork` placed at `m.sp`.
        let sp = m.sp - 8;
        m.stack_store(sp, 0);
        m.sp = sp;
        m.nargs = 1;
        a
    };
    // A thread killed before it first runs does nothing.
    let killed_early = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.interrupt(tid).is_some()
    };
    if !killed_early {
        // SAFETY: runs the forked IO action on this thread's Haskell stack.
        let _ = unsafe { hsc_enter(mp, action) };
    }
    exit_thread_smp(mp, tid);
}

/// Finishes `tid` on its current capability and swaps to the next ready thread (or idle stack).
fn exit_thread_smp(mp: *mut Machine, tid: Tid) -> ! {
    let rt = rt();
    let cap_id = unsafe { (*mp).cap_id };
    let cap = rt.cap(cap_id);

    let to_sp = {
        let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(mut finished) = sched.threads.remove(&tid) {
            // Keep stacks alive until after `hsc_coro_swap` leaves `cstack`.
            if let Some(st) = finished.cstack.take() {
                sched.dead_stacks.push(st);
            }
            if let Some(st) = finished.hstack.take() {
                sched.dead_stacks.push(st);
            }
            let mut woke_any = false;
            for (_, from) in finished.pending {
                if let Some(f) = from {
                    sched.wake_thrower(f, tid);
                    woke_any = true;
                }
            }
            if woke_any {
                rt.sched_cv.notify_all();
            }
        }
        cap.cur.store(0, Ordering::Release);
        sched.wake_due();
        if let Some(next) = sched.pick_for_cap(cap_id) {
            sched.cap_idle[cap_id] = false;
            let th = sched.threads.get_mut(&next).expect("ready thread missing");
            th.suspended = false;
            th.ctx.restore_from(unsafe { &mut *mp }, next);
            cap.cur.store(next, Ordering::Release);
            th.sp
        } else {
            sched.cap_idle[cap_id] = true;
            // Wake another thread / idle loop if deadlock check may now be needed.
            if sched.all_idle_and_empty() {
                rt.sched_cv.notify_all();
            }
            cap.sched_sp.load(Ordering::Acquire)
        }
    };

    let mut discard_sp: usize = 0;
    // SAFETY: never returns; `discard_sp` is on the dying C stack which will be freed on the next turn.
    unsafe { hsc_coro_swap(&mut discard_sp as *mut usize, to_sp) };
    unreachable!("exited SMP coroutine resumed");
}

// ============================================================================
// Safepoints, Preemption, Masking, Fork, Delay, Yield, ThrowTo, Status
// ============================================================================

/// SMP slow-path safepoint called when `PREEMPT` is set.
/// Checks STW GC request FIRST (even inside `stm_depth > 0`!), and never clears `PREEMPT`
/// while `GC_REQUESTED` is still set.
#[cold]
pub fn safe_point_slow(mp: *mut Machine) -> bool {
    if gc_requested() {
        enter_safepoint();
    }
    // SAFETY: this cap is ACTIVE and owns `mp`.
    let m = unsafe { &mut *mp };
    if m.stm_depth > 0 {
        return false;
    }
    if !gc_requested() {
        PREEMPT.store(false, Ordering::Relaxed);
    }
    if m.cap_id == 0 && crate::signals::pending() {
        conc::start_signal_handlers(m);
    }
    let should_switch = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.wake_due();
        let cap_id = m.cap_id;
        if sched.has_work_for_cap(cap_id) {
            let tid = m.tid;
            sched.push_ready_tid(tid);
            true
        } else {
            false
        }
    };
    if should_switch {
        switch(mp);
    }
    check(unsafe { &mut *mp })
}

/// Checks for any pending async exception / deadlock marker for the running thread.
pub fn check(m: &mut Machine) -> bool {
    let intr = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.interrupt(m.tid)
    };
    match intr {
        Some(i) => {
            m.exc = interrupt_value(m, i);
            true
        }
        None => false,
    }
}

pub fn mask(m: &Machine) -> u8 {
    let sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
    sched.threads.get(&m.tid).map_or(0, |t| t.mask)
}

pub fn set_mask(m: &Machine, state: u8) {
    let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(t) = sched.threads.get_mut(&m.tid) {
        t.mask = state;
    }
}

/// `fork#` (`target_cap = None`) and `forkOn#` (`target_cap = Some(cap)`).
pub fn fork(m: &mut Machine, action_arg_idx: usize, target_cap: Option<usize>) -> Word {
    m.reserve(16);
    let action = m.args[action_arg_idx];
    let (Some(cstack), Some(hstack)) = (CStack::new(FORK_C_STACK), CStack::new(FORK_STACK_WORDS * 8)) else {
        m.exc = m.error_value("cannot create a thread");
        return 0;
    };

    // Place a valid stop frame at the top of the new Haskell stack so GC can walk it even before start.
    let htop = hstack.top() as Word;
    let stop_sp = htop - 24;
    // SAFETY: fresh Haskell stack mapping.
    unsafe {
        *(stop_sp as *mut Word) = hsc_stop_ret as usize as Word;
        *((stop_sp + 8) as *mut Word) = 0;
        *((stop_sp + 16) as *mut Word) = 0;
    }

    let c_sp = (cstack.top() & !15) - 72;
    let home = target_cap.map(|c| c % enabled_capabilities());

    let id = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        let id = sched.next_id;
        sched.next_id += 1;

        let words = [0, 0, coro_main_smp as usize, id as usize, 0, 0, hsc_coro_start as usize];
        for (i, w) in words.iter().enumerate() {
            // SAFETY: fresh C stack top.
            unsafe { *((c_sp + 8 * i) as *mut usize) = *w };
        }

        let parent_mask = sched.threads.get(&m.tid).map_or(0, |t| t.mask);
        let mut th = Box::new(SmpThread::new(c_sp, Some(cstack), Some(hstack), parent_mask, home));
        th.ctx.sp = stop_sp;
        th.ctx.top = 0;
        th.ctx.args[0] = action;
        th.ctx.args_len = 1;
        sched.threads.insert(id, th);
        sched.push_ready_tid(id);
        rt().sched_cv.notify_all();
        id
    };

    let t = int_value(m, id as i64);
    state_pair(m, t)
}

pub fn yield_cur(mp: *mut Machine) -> Word {
    {
        let m = unsafe { &*mp };
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.wake_due();
        sched.push_ready_tid(m.tid);
    }
    switch(mp);
    let m = unsafe { &mut *mp };
    if check(m) {
        return 0;
    }
    unit(m)
}

pub fn delay(mp: *mut Machine, micros: u64) -> Word {
    let blocked = {
        let m = unsafe { &*mp };
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        if !sched.may_block(m.tid) {
            sched.mark_interrupted_if_pending(m.tid);
            false
        } else {
            sched.sleepers.push((Instant::now() + Duration::from_micros(micros), m.tid));
            if let Some(t) = sched.threads.get_mut(&m.tid) {
                t.state = State::Blocked(Why::Delay);
            }
            true
        }
    };
    if blocked {
        switch(mp);
    }
    let m = unsafe { &mut *mp };
    if check(m) {
        return 0;
    }
    unit(m)
}

pub fn thread_status(m: &mut Machine, tid: Tid) -> Word {
    let (status, cap, locked) = {
        let sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.status(tid)
    };
    m.reserve(16);
    let s = int_value(m, status);
    let c = int_value(m, cap);
    let l = int_value(m, locked);
    super::prims::con_value(m, "Builtin.(,,,)", 4, &[0, s, c, l])
}

pub fn throw_to(mp: *mut Machine) -> Word {
    let blocked = unsafe {
        let m = &mut *mp;
        let Some(t) = force_arg(m, 0) else { return 0 };
        let target = int_of(m, t) as Tid;
        let exc = m.args[1];
        if target == m.tid {
            m.exc = exc;
            return 0;
        }
        let me = m.tid;
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.take_returned();
        let Some(t) = sched.threads.get_mut(&target) else {
            return unit(m);
        };
        let target_blocked = match t.state {
            State::Blocked(why) => Some(why),
            State::Ready => None,
        };
        if t.mask == 0 || (t.mask == 2 && target_blocked.is_some()) {
            t.pending.push_back((exc, None));
            t.has_interrupt_state = true;
            if target_blocked == Some(Why::Foreign) && t.interruptible && t.os_thread != 0 {
                conc::kill_foreign_os_thread(t.os_thread);
            }
            if let Some(why) = target_blocked {
                t.interrupted = true;
                sched.unblock(target, why);
                rt().sched_cv.notify_all();
            } else {
                // Target may be actively executing on another capability: poke PREEMPT.
                PREEMPT.store(true, Ordering::Release);
            }
            false
        } else if !sched.may_block(me) {
            sched.mark_interrupted_if_pending(me);
            false
        } else {
            if let Some(t) = sched.threads.get_mut(&target) {
                t.pending.push_back((exc, Some(me)));
                t.has_interrupt_state = true;
            }
            if let Some(mth) = sched.threads.get_mut(&me) {
                mth.state = State::Blocked(Why::Throw(target));
            }
            true
        }
    };
    if blocked {
        switch(mp);
    }
    let m = unsafe { &mut *mp };
    if check(m) {
        return 0;
    }
    unit(m)
}

// ============================================================================
// SMP Blackhole Waiting
// ============================================================================

/// Waits for a blackholed thunk (`m.r1`) being evaluated on another thread/capability.
/// Returns `0` to re-enter `m.r1`, or `1` with exception in `m.exc`.
pub fn blackhole(mp: *mut Machine) -> i32 {
    let mut spins: u32 = 0;
    loop {
        if gc_requested() {
            enter_safepoint();
        }
        let (owner, me) = unsafe {
            let m = &mut *mp;
            let h = m.heap_get_acquire(m.r1, 0);
            if heap::kind_of(h) != kind::THUNK || heap::aux_of(h) == 0 {
                return 0;
            }
            (heap::aux_of(h) as Word, m.tid)
        };
        if owner == me {
            let m = unsafe { &mut *mp };
            m.exc = m.error_value("<<loop>>");
            return 1;
        }
        if spins < 64 {
            spins += 1;
            std::hint::spin_loop();
            continue;
        }
        // Yield to another ready thread on this cap if one exists; otherwise yield CPU briefly.
        let has_other = {
            let m = unsafe { &*mp };
            let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
            sched.wake_due();
            if sched.has_work_for_cap(m.cap_id) {
                sched.push_ready_tid(m.tid);
                true
            } else {
                false
            }
        };
        if has_other {
            spins = 0;
            switch(mp);
        } else {
            if check(unsafe { &mut *mp }) {
                return 1;
            }
            std::thread::yield_now();
        }
        if check(unsafe { &mut *mp }) {
            return 1;
        }
    }
}

// ============================================================================
// SMP Safe Foreign Calls
// ============================================================================

/// Offloads a safe foreign call to `conc::WORKERS` while releasing this capability to run
/// other Haskell threads (or park cleanly so STW GC never blocks on C syscalls).
pub fn foreign_call<R>(m: &mut Machine, interruptible: bool, call: impl FnOnce() -> R) -> R {
    if super::entry::HAS_FOREIGN_EXPORTS.load(Ordering::Relaxed) {
        return call();
    }
    let Some(w) = conc::take_worker() else { return call() };
    let mp: *mut Machine = m;
    let me = m.tid;
    let mut call = Some(call);
    let mut result: Option<R> = None;
    let mut errno: i32 = 0;

    let returned = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(th) = sched.threads.get_mut(&me) {
            th.state = State::Blocked(Why::Foreign);
            th.interruptible = interruptible;
            th.os_thread = w.os_thread;
        }
        sched.in_foreign += 1;
        sched.returned.clone()
    };

    // Wrap the completion notifier so worker completion also wakes `rt().sched_cv`!
    let job = Job {
        run: conc::run_call_of(&call, &result),
        a: &mut call as *mut _ as usize,
        b: &mut result as *mut _ as usize,
        tid: me,
        errno: &mut errno,
        interruptible,
        returned,
    };

    // Note: worker threads notify `returned.1`; wait loop in `switch` wakes every <=10ms or via
    // a dedicated wakeup hook — let's ALSO wake `sched_cv` directly from the worker!
    if w.jobs.send(job).is_err() {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.in_foreign = sched.in_foreign.saturating_sub(1);
        if let Some(th) = sched.threads.get_mut(&me) {
            th.state = State::Ready;
        }
        return call.take().unwrap()();
    }

    switch(mp);
    conc::set_errno(errno);
    result.expect("internal: foreign call returned without a result")
}

/// Called by `conc` worker thread after completing a `Job` so idle SMP capabilities wake immediately.
pub fn notify_foreign_done() {
    if let Some(rt) = SMP_RT.get() {
        let mut sched = rt.sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        sched.gen = sched.gen.wrapping_add(1);
        rt.sched_cv.notify_all();
    }
}

// ============================================================================
// SMP MVar Operations
// ============================================================================

pub fn next_mvar_key() -> u32 {
    NEXT_MVAR_KEY.fetch_add(1, Ordering::Relaxed)
}

#[inline(always)]
fn mvar_key(m: &Machine, mv: Word) -> u64 {
    heap::aux_of(m.heap_get(mv, 0)) as u64
}

fn smp_take_full_locked(m: &mut Machine, sched: &mut SmpSched, mv: Word, key: u64) -> Word {
    let v = m.heap_get_acquire(mv, 1);
    let mut woke = false;
    match sched.pop_mvar_waiter(key) {
        Some(w) if w.kind == WAIT_PUTTER => {
            m.heap_write_release(mv, 1, w.value);
            sched.wake(w.tid, None);
            woke = true;
        }
        Some(w) => {
            sched.push_mvar_waiter(key, w.tid, w.kind, w.value, true);
            m.heap_write_release(mv, 1, 0);
        }
        None => m.heap_write_release(mv, 1, 0),
    }
    if woke {
        rt().sched_cv.notify_all();
    }
    v
}

fn smp_put_empty_locked(m: &mut Machine, sched: &mut SmpSched, mv: Word, key: u64, v: Word) {
    let mut woke = false;
    while sched.front_mvar_kind(key) == WAIT_READER {
        if let Some(w) = sched.pop_mvar_waiter(key) {
            sched.wake(w.tid, Some(v));
            woke = true;
        }
    }
    match sched.pop_mvar_waiter(key) {
        Some(w) if w.kind == WAIT_TAKER => {
            sched.wake(w.tid, Some(v));
            woke = true;
        }
        Some(w) => {
            sched.push_mvar_waiter(key, w.tid, w.kind, w.value, true);
            m.heap_write_release(mv, 1, v);
        }
        None => m.heap_write_release(mv, 1, v),
    }
    if woke {
        rt().sched_cv.notify_all();
    }
}

/// Core SMP `takeMVar`: returns `Some(val)` on success, or `None` with exception in `m.exc`.
pub fn take_mvar_val(mp: *mut Machine, mv: Word) -> Option<Word> {
    let me = unsafe { (*mp).tid };
    let (res, blocked) = {
        let m = unsafe { &mut *mp };
        let key = mvar_key(m, mv);
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        if m.heap_get_acquire(mv, 1) != 0 {
            (Some(smp_take_full_locked(m, &mut sched, mv, key)), false)
        } else if !sched.may_block(me) {
            sched.mark_interrupted_if_pending(me);
            (None, false)
        } else {
            sched.push_mvar_waiter(key, me, WAIT_TAKER, 0, false);
            if let Some(th) = sched.threads.get_mut(&me) {
                th.state = State::Blocked(Why::MVar(key));
            }
            (None, true)
        }
    };
    if let Some(v) = res {
        return Some(v);
    }
    if blocked {
        switch(mp);
    }
    let m = unsafe { &mut *mp };
    if check(m) {
        return None;
    }
    let v = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        let th = sched.threads.get_mut(&me).expect("thread missing");
        let v = th.handoff;
        th.handoff = 0;
        th.has_handoff = false;
        v
    };
    Some(v)
}

/// Core SMP `putMVar`: returns `true` on success, `false` with exception in `m.exc`.
pub fn put_mvar_ok(mp: *mut Machine, mv: Word, val: Word) -> bool {
    let me = unsafe { (*mp).tid };
    let (done, blocked) = {
        let m = unsafe { &mut *mp };
        let key = mvar_key(m, mv);
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        if m.heap_get_acquire(mv, 1) == 0 {
            smp_put_empty_locked(m, &mut sched, mv, key, val);
            (true, false)
        } else if !sched.may_block(me) {
            sched.mark_interrupted_if_pending(me);
            (false, false)
        } else {
            sched.push_mvar_waiter(key, me, WAIT_PUTTER, val, false);
            if let Some(th) = sched.threads.get_mut(&me) {
                th.state = State::Blocked(Why::MVar(key));
            }
            (false, true)
        }
    };
    if done {
        return true;
    }
    if blocked {
        switch(mp);
    }
    let m = unsafe { &mut *mp };
    !check(m)
}

/// Core SMP `readMVar`: returns `Some(val)` on success, or `None` with exception in `m.exc`.
pub fn read_mvar_val(mp: *mut Machine, mv: Word) -> Option<Word> {
    let me = unsafe { (*mp).tid };
    let (res, blocked) = {
        let m = unsafe { &mut *mp };
        let key = mvar_key(m, mv);
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        let v = m.heap_get_acquire(mv, 1);
        if v != 0 {
            (Some(v), false)
        } else if !sched.may_block(me) {
            sched.mark_interrupted_if_pending(me);
            (None, false)
        } else {
            sched.push_mvar_waiter(key, me, WAIT_READER, 0, true);
            if let Some(th) = sched.threads.get_mut(&me) {
                th.state = State::Blocked(Why::MVarRead(key));
            }
            (None, true)
        }
    };
    if let Some(v) = res {
        return Some(v);
    }
    if blocked {
        switch(mp);
    }
    let m = unsafe { &mut *mp };
    if check(m) {
        return None;
    }
    let v = {
        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
        let th = sched.threads.get_mut(&me).expect("thread missing");
        let v = th.handoff;
        th.handoff = 0;
        th.has_handoff = false;
        v
    };
    Some(v)
}

pub fn try_take_mvar(m: &mut Machine, mv: Word) -> Option<Word> {
    let key = mvar_key(m, mv);
    let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
    if m.heap_get_acquire(mv, 1) != 0 {
        Some(smp_take_full_locked(m, &mut sched, mv, key))
    } else {
        None
    }
}

pub fn try_put_mvar(m: &mut Machine, mv: Word, val: Word) -> bool {
    let key = mvar_key(m, mv);
    let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
    if m.heap_get_acquire(mv, 1) == 0 {
        smp_put_empty_locked(m, &mut sched, mv, key, val);
        true
    } else {
        false
    }
}

// ============================================================================
// SMP Optimistic Buffered STM (with Opacity Validation)
// ============================================================================

/// `readTVar#` inside an SMP transaction: checks buffered writes, then prior reads,
/// then performs acquire load + opacity check.
pub fn read_tvar(m: &mut Machine, tv: Word) -> Word {
    let tv_raw = heap::untag(tv);
    // 1. Check buffered write-set (most recent write wins).
    for &(t, v) in m.stm_log.iter().rev() {
        if heap::untag(t) == tv_raw {
            return state_pair_rooted(m, v);
        }
    }
    // 2. Check existing read-set for snapshot consistency.
    for &(t, v) in m.stm_reads.iter() {
        if heap::untag(t) == tv_raw {
            return state_pair_rooted(m, v);
        }
    }
    // 3. Acquire load from heap + validate prior reads (opacity: prevents zombie loops).
    let v = m.heap_get_acquire(tv, 1);
    for &(t, expected) in m.stm_reads.iter() {
        if m.heap_get_acquire(t, 1) != expected {
            m.stm_abort = true;
            m.exc = unit(m);
            return 0;
        }
    }
    if m.stm_depth > 0 {
        m.stm_reads.push((tv, v));
    }
    state_pair_rooted(m, v)
}

/// `writeTVar#` inside an SMP transaction: buffers the write in `m.stm_log`.
pub fn write_tvar(m: &mut Machine, tv: Word, v: Word) -> Word {
    if m.stm_depth > 0 {
        m.stm_log.push((tv, v));
    } else {
        m.heap_write_release(tv, 1, v);
    }
    unit(m)
}

fn take_retry(m: &mut Machine) -> bool {
    if std::mem::take(&mut m.stm_retry) {
        m.exc = 0;
        m.prim_failed = false;
        true
    } else {
        false
    }
}

fn take_abort(m: &mut Machine) -> bool {
    if std::mem::take(&mut m.stm_abort) {
        m.exc = 0;
        m.prim_failed = false;
        true
    } else {
        false
    }
}

/// `atomically#` in SMP mode: runs optimistically in parallel, validates & commits under `sched_mu`.
pub fn atomically(mp: *mut Machine) -> Option<Word> {
    loop {
        let action_after = unsafe {
            let m = &mut *mp;
            let log_mark = m.stm_log.len();
            let reads_mark = m.stm_reads.len();
            m.stm_depth += 1;
            let f = m.args[0];
            let r = m.apply_nested(f, &[0]);
            m.stm_depth -= 1;
            match r {
                Some(v) => {
                    if m.stm_depth > 0 {
                        // Nested transaction: keep buffered writes/reads for outermost commit.
                        return Some(v);
                    }
                    // Outermost commit: validate read-set and publish write-set atomically under `sched_mu`.
                    let committed = {
                        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
                        let valid = m
                            .stm_reads
                            .iter()
                            .all(|&(tv, expected)| m.heap_get_acquire(tv, 1) == expected);
                        if valid {
                            let wrote = !m.stm_log.is_empty();
                            // Take ownership temporarily or iterate by index to call `heap_write_release`.
                            for i in 0..m.stm_log.len() {
                                let (tv, new_v) = m.stm_log[i];
                                m.heap_write_release(tv, 1, new_v);
                            }
                            if wrote {
                                while let Some(t) = sched.stm_waiters.pop_front() {
                                    sched.wake(t, None);
                                }
                                rt().sched_cv.notify_all();
                            }
                            true
                        } else {
                            false
                        }
                    };
                    m.stm_log.truncate(log_mark);
                    m.stm_reads.truncate(reads_mark);
                    if committed {
                        return Some(v);
                    }
                    // Validation conflict: retry transaction immediately!
                    0u8
                }
                None if take_abort(m) => {
                    m.stm_log.truncate(log_mark);
                    m.stm_reads.truncate(reads_mark);
                    if m.stm_depth > 0 {
                        m.stm_abort = true;
                        m.prim_failed = true;
                        return None;
                    }
                    0u8 // Conflict detected during readTVar#: retry immediately!
                }
                None if take_retry(m) => {
                    m.stm_log.truncate(log_mark);
                    if m.stm_depth > 0 {
                        m.stm_retry = true;
                        m.prim_failed = true;
                        return None;
                    }
                    // Outermost retry#: validate read-set under `sched_mu` before blocking to prevent lost wakeup!
                    let me = m.tid;
                    let blocked = {
                        let mut sched = rt().sched_mu.lock().unwrap_or_else(|e| e.into_inner());
                        let still_current = m
                            .stm_reads
                            .iter()
                            .all(|&(tv, expected)| m.heap_get_acquire(tv, 1) == expected);
                        if !still_current {
                            false // A TVar already changed! Re-run immediately.
                        } else if !sched.may_block(me) {
                            sched.mark_interrupted_if_pending(me);
                            false
                        } else {
                            sched.stm_waiters.push_back(me);
                            if let Some(th) = sched.threads.get_mut(&me) {
                                th.state = State::Blocked(Why::Stm);
                            }
                            true
                        }
                    };
                    m.stm_reads.truncate(reads_mark);
                    if blocked { 1u8 } else { 2u8 }
                }
                None => {
                    m.stm_log.truncate(log_mark);
                    if m.stm_depth == 0 {
                        m.stm_reads.truncate(reads_mark);
                    }
                    return None;
                }
            }
        };
        if action_after == 1 {
            switch(mp);
        }
        if action_after != 0 {
            let m = unsafe { &mut *mp };
            if check(m) {
                return Some(0);
            }
        }
    }
}
