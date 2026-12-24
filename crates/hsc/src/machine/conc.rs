//! Concurrency in the native runtime: Haskell threads, `MVar#`, masking, asynchronous exceptions
//! and transactions over `TVar#`, implemented as a single-OS-thread coroutine scheduler.
//!
//! Every Haskell thread is a coroutine on the one OS thread that runs Haskell code, with a C stack
//! and a Haskell stack of its own; the heap, the globals and the machine record are shared. A
//! thread switches only inside the runtime (a primitive, the wait for a thunk another thread
//! evaluates): its registers in the record are saved in its context, the C stacks are swapped
//! (`hsc_coro_swap`, a few instructions instead of an OS thread's sleep and wake-up), and the
//! registers are put back when it runs again; while it waits the collector finds its roots through
//! that context. A safe foreign call runs on a worker OS thread while the caller is blocked, so
//! that the other threads go on (as GHC's runtime does).
//!
//! Single-threaded programs allocate zero scheduler/coroutine heap state at startup. For
//! multi-threaded `MVar#` workloads, each low MVar key stores its front waiter in a compact 16-byte
//! slot and the runnable queue keeps its front thread in a 1-slot register (`next_ready`), avoiding
//! `VecDeque` traffic and large struct copies on the common 2-thread handoff path.
//!
//! A transaction runs without giving way to other threads, writing its variables in place and
//! keeping the old contents in a log: `retry#` and exceptions undo the writes.

use std::collections::VecDeque;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Condvar, Mutex, Once};
use std::time::{Duration, Instant};

use super::heap::{self, kind, Word};
use super::prims::{force_arg, int_of, int_value};
use super::prims_mem::{state_pair, unit};
use super::{Machine, ARG_SLOTS};
use crate::sched::{IntMap, Tid, PREEMPT};

// The generated code takes the machine record by pointer and reads only its leading words (see
// `Machine`); the heap inside it is never touched from assembly.
#[allow(improper_ctypes)]
extern "C" {
    pub(super) fn hsc_enter(m: *mut Machine, closure: Word) -> i32;
    pub(super) fn hsc_stop_ret();
    fn hsc_mask_ret();
}

// The switch between coroutines: `hsc_coro_swap(save, to)` keeps the callee-saved registers on
// the current stack, stores its pointer in `*save` and continues on the stack `to` (saved the same
// way). A new coroutine's stack starts with registers whose return goes to `hsc_coro_start`, which
// calls the function in r13 with the argument in r12.
std::arch::global_asm!(
    ".text",
    ".p2align 4",
    ".globl hsc_coro_swap",
    "hsc_coro_swap:",
    "push rbp",
    "push rbx",
    "push r12",
    "push r13",
    "push r14",
    "push r15",
    "mov [rdi], rsp",
    "mov rsp, rsi",
    "pop r15",
    "pop r14",
    "pop r13",
    "pop r12",
    "pop rbx",
    "pop rbp",
    "ret",
    ".p2align 4",
    ".globl hsc_coro_start",
    "hsc_coro_start:",
    "mov rdi, r12",
    "call r13",
    "ud2",
);

extern "C" {
    pub(super) fn hsc_coro_swap(save: *mut usize, to: usize);
    pub(super) fn hsc_coro_start();
    fn mmap(addr: *mut u8, len: usize, prot: i32, flags: i32, fd: i32, off: i64) -> *mut u8;
    fn munmap(addr: *mut u8, len: usize) -> i32;
    fn mprotect(addr: *mut u8, len: usize, prot: i32) -> i32;
    fn __errno_location() -> *mut i32;
    fn pthread_self() -> u64;
    fn pthread_kill(thread: u64, sig: i32) -> i32;
}

/// A stack of a coroutine (its C stack, or its Haskell stack): reserved, committed by the kernel
/// on use (so that many threads cost little), with a guard page at its low end.
pub struct CStack {
    base: *mut u8,
    len: usize,
}

impl CStack {
    pub(super) fn new(len: usize) -> Option<CStack> {
        const PROT_RW: i32 = 3;
        const FLAGS: i32 = 0x02 | 0x20 | 0x4000 | 0x20000; // private, anonymous, no reserve, stack
        // SAFETY: a fresh anonymous mapping.
        let base = unsafe { mmap(std::ptr::null_mut(), len, PROT_RW, FLAGS, -1, 0) };
        if base.is_null() || base as isize == -1 {
            return None;
        }
        // SAFETY: the lowest page of the mapping becomes the guard.
        unsafe { mprotect(base, 4096, 0) };
        Some(CStack { base, len })
    }

    pub(super) fn top(&self) -> usize {
        self.base as usize + self.len
    }
}

impl Drop for CStack {
    fn drop(&mut self) {
        // SAFETY: the mapping made in `new`, no longer in use.
        unsafe { munmap(self.base, self.len) };
    }
}

/// Number of low `MVar` keys kept in a direct-indexed 16-byte single-waiter table.
const INLINE_WAITS: usize = 1024;

const WAIT_NONE: u8 = 0;
pub(super) const WAIT_TAKER: u8 = 1;
pub(super) const WAIT_READER: u8 = 2;
pub(super) const WAIT_PUTTER: u8 = 3;

/// Compact 16-byte front waiter slot for low `MVar` keys (`tid == 0` means empty).
#[derive(Clone, Copy)]
struct FastWaiter {
    tid: u32,
    kind: u8,
    has_more: bool,
    value: Word,
}

impl FastWaiter {
    const EMPTY: Self = Self { tid: 0, kind: WAIT_NONE, has_more: false, value: 0 };
}

/// Overflow waiter entry for multi-waiter queues or high `MVar` keys.
#[derive(Clone, Copy)]
pub(super) struct Waiter {
    pub(super) tid: Tid,
    pub(super) kind: u8,
    pub(super) value: Word,
}

/// What a blocked thread waits for.
#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) enum Why {
    MVar(u64),
    MVarRead(u64),
    Stm,
    Delay,
    Throw(Tid),
    Foreign,
    Blackhole,
}

#[derive(Clone, Copy, PartialEq)]
pub(super) enum State {
    Ready,
    Blocked(Why),
}

pub(super) enum Interrupt {
    Exception(Word),
    BlockedOnMVar,
    BlockedOnSTM,
    NonTermination,
}

/// Unified thread + coroutine record (boxed for stable `sp` address across `hsc_coro_swap`).
struct ThreadCoro {
    sp: usize,
    stack: Option<CStack>,
    ctx: Ctx,
    suspended: bool,
    state: State,
    /// 0 unmasked, 1 masked uninterruptibly, 2 masked interruptibly (as `getMaskingState#`).
    mask: u8,
    /// Fast flag: true whenever `marker.is_some() || interrupted || !pending.is_empty()`.
    has_interrupt_state: bool,
    interrupted: bool,
    /// Value handed over by an `MVar` wakeup (GC root while `has_handoff` is true).
    handoff: Word,
    has_handoff: bool,
    pending: VecDeque<(Word, Option<Tid>)>,
    marker: Option<Why>,
    os_thread: u64,
    interruptible: bool,
}

impl ThreadCoro {
    fn new(sp: usize, stack: Option<CStack>, mask: u8) -> Self {
        ThreadCoro {
            sp,
            stack,
            ctx: Ctx::empty(),
            suspended: false,
            state: State::Ready,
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

static TICKER: Once = Once::new();

pub(super) fn ensure_ticker() {
    TICKER.call_once(|| {
        let slice = Duration::from_millis(SLICE_MS);
        let builder = std::thread::Builder::new().name("hsc-ticker".into());
        let _ = crate::signals::with_all_blocked(|| {
            builder.spawn(move || loop {
                std::thread::sleep(slice);
                PREEMPT.store(true, Ordering::Relaxed);
            })
        });
    });
}

/// Unified coroutine + thread scheduler for the native runtime.
/// Starts with zero heap allocations for single-threaded programs.
pub struct Conc {
    cur: Tid,
    next_id: Tid,
    live_threads: usize,
    /// Thread 1's masking state before `threads` is lazily populated.
    main_mask: u8,
    /// Fast 1-slot front of the runnable queue (`0` = empty; invariant: if 0 then `runq` is empty).
    next_ready: u32,
    runq: VecDeque<Tid>,
    threads: Vec<Option<Box<ThreadCoro>>>,
    dead: Vec<CStack>,
    next_key: u64,
    inline_waits: Vec<FastWaiter>,
    extra_waits: IntMap<u64, VecDeque<Waiter>>,
    sleepers: Vec<(Instant, Tid)>,
    stm_waiters: VecDeque<Tid>,
    in_foreign: usize,
    returned: Option<Arc<(Mutex<Vec<Tid>>, Condvar)>>,
    signal_wake: bool,
}

impl Default for Conc {
    fn default() -> Self {
        Self::new()
    }
}

impl Conc {
    pub fn new() -> Self {
        crate::signals::init();
        Conc {
            cur: 1,
            next_id: 2,
            live_threads: 1,
            main_mask: 0,
            next_ready: 0,
            runq: VecDeque::new(),
            threads: Vec::new(),
            dead: Vec::new(),
            next_key: 1,
            inline_waits: Vec::new(),
            extra_waits: IntMap::default(),
            sleepers: Vec::new(),
            stm_waiters: VecDeque::new(),
            in_foreign: 0,
            returned: None,
            signal_wake: false,
        }
    }

    #[inline(always)]
    fn ensure_main(&mut self) {
        if self.threads.is_empty() {
            self.threads = vec![None, Some(Box::new(ThreadCoro::new(0, None, self.main_mask)))];
        }
    }

    #[inline(always)]
    fn thread_ref(&self, id: Tid) -> Option<&ThreadCoro> {
        self.threads.get(id as usize).and_then(|o| o.as_deref())
    }

    #[inline(always)]
    fn thread_mut(&mut self, id: Tid) -> Option<&mut ThreadCoro> {
        self.threads.get_mut(id as usize).and_then(|o| o.as_deref_mut())
    }

    #[inline(always)]
    fn me_mut(&mut self) -> &mut ThreadCoro {
        self.ensure_main();
        self.threads[self.cur as usize]
            .as_deref_mut()
            .expect("the running thread is in the table")
    }

    #[inline(always)]
    pub(super) fn multi(&self) -> bool {
        self.live_threads > 1
    }

    #[inline(always)]
    pub(super) fn mask(&self) -> u8 {
        if self.threads.is_empty() {
            self.main_mask
        } else {
            self.thread_ref(self.cur).map_or(0, |t| t.mask)
        }
    }

    #[inline(always)]
    pub(super) fn next_key(&self) -> u64 {
        self.next_key
    }

    #[inline(always)]
    fn set_mask(&mut self, mask: u8) {
        if self.threads.is_empty() {
            self.main_mask = mask;
        } else {
            self.me_mut().mask = mask;
        }
    }

    #[inline(always)]
    fn key(&mut self) -> u64 {
        let k = self.next_key;
        self.next_key += 1;
        k
    }

    #[inline(always)]
    fn push_ready(&mut self, tid: Tid) {
        if self.next_ready == 0 {
            self.next_ready = tid as u32;
        } else {
            self.runq.push_back(tid);
        }
    }

    #[inline(always)]
    fn pop_ready(&mut self) -> Option<Tid> {
        let first = self.next_ready;
        if first == 0 {
            return None;
        }
        if self.runq.is_empty() {
            self.next_ready = 0;
        } else {
            self.next_ready = self.runq.pop_front().unwrap() as u32;
        }
        Some(first as Tid)
    }

    #[inline(always)]
    fn has_ready(&self) -> bool {
        self.next_ready != 0
    }

    fn spawn(&mut self, sp: usize, stack: CStack) -> Tid {
        self.ensure_main();
        TICKER.call_once(|| {
            let slice = Duration::from_millis(SLICE_MS);
            let builder = std::thread::Builder::new().name("hsc-ticker".into());
            let _ = crate::signals::with_all_blocked(|| {
                builder.spawn(move || loop {
                    std::thread::sleep(slice);
                    PREEMPT.store(true, Ordering::Relaxed);
                })
            });
        });
        let id = self.next_id;
        assert!(id <= u32::MAX as Tid, "thread id overflow");
        self.next_id += 1;
        let mask = self.me_mut().mask;
        let idx = id as usize;
        if self.threads.len() <= idx {
            self.threads.resize_with(idx + 1, || None);
        }
        self.threads[idx] = Some(Box::new(ThreadCoro::new(sp, Some(stack), mask)));
        self.live_threads += 1;
        self.push_ready(id);
        id
    }

    /// Resets single-core scheduler state in a forked child process transitioning out of SMP mode.
    pub(super) fn reset_for_fork_child(&mut self, cur: Tid, mask: u8, next_key: u64) {
        self.cur = cur;
        self.next_id = cur.saturating_add(1).max(2);
        self.live_threads = 1;
        self.main_mask = mask;
        self.next_ready = 0;
        self.runq.clear();
        self.threads.clear();
        if cur != 1 {
            let idx = cur as usize;
            self.threads.resize_with(idx + 1, || None);
            self.threads[idx] = Some(Box::new(ThreadCoro::new(0, None, mask)));
        }
        self.dead.clear();
        self.next_key = next_key.max(1);
        self.inline_waits.clear();
        self.extra_waits.clear();
        self.sleepers.clear();
        self.stm_waiters.clear();
        self.in_foreign = 0;
        self.returned = None;
        self.signal_wake = false;
    }

    fn only_current(&mut self) {
        let me = self.cur as usize;
        for (i, slot) in self.threads.iter_mut().enumerate() {
            if i != me {
                *slot = None;
            }
        }
        self.live_threads = if self.threads.is_empty() {
            1
        } else {
            usize::from(self.thread_ref(self.cur).is_some())
        };
        self.next_ready = 0;
        self.runq.clear();
        self.sleepers.clear();
        self.inline_waits.clear();
        self.extra_waits.clear();
        self.stm_waiters.clear();
        self.in_foreign = 0;
        if let Some(r) = self.returned.as_ref() {
            r.0.lock().unwrap_or_else(|e| e.into_inner()).clear();
        }
    }

    #[inline(always)]
    fn may_block(&mut self) -> bool {
        let t = self.me_mut();
        if t.has_interrupt_state && !t.pending.is_empty() && t.mask != 1 {
            t.interrupted = true;
            return false;
        }
        true
    }

    #[inline(always)]
    fn front_kind(&self, key: u64) -> u8 {
        let idx = key as usize;
        if idx < INLINE_WAITS {
            if idx < self.inline_waits.len() {
                let w = &self.inline_waits[idx];
                if w.tid != 0 { w.kind } else { WAIT_NONE }
            } else {
                WAIT_NONE
            }
        } else {
            self.extra_waits
                .get(&key)
                .and_then(|q| q.front())
                .map_or(WAIT_NONE, |w| w.kind)
        }
    }

    #[inline(always)]
    fn pop_waiter(&mut self, key: u64) -> Option<Waiter> {
        let idx = key as usize;
        if idx < INLINE_WAITS {
            let w = self.inline_waits.get_mut(idx)?;
            let tid = w.tid;
            if tid == 0 {
                return None;
            }
            let out = Waiter { tid: tid as Tid, kind: w.kind, value: w.value };
            if !w.has_more {
                w.tid = 0;
                w.value = 0;
                return Some(out);
            }
            self.promote_extra_waiter(key, idx);
            Some(out)
        } else {
            self.pop_extra_waiter(key)
        }
    }

    #[cold]
    fn promote_extra_waiter(&mut self, key: u64, idx: usize) {
        let next = if let Some(q) = self.extra_waits.get_mut(&key) {
            let n = q.pop_front();
            let empty = q.is_empty();
            if empty {
                self.extra_waits.remove(&key);
            }
            (n, !empty)
        } else {
            (None, false)
        };
        let w = &mut self.inline_waits[idx];
        match next {
            (Some(n), has_more) => {
                *w = FastWaiter { tid: n.tid as u32, kind: n.kind, has_more, value: n.value };
            }
            (None, _) => {
                *w = FastWaiter::EMPTY;
            }
        }
    }

    #[cold]
    fn pop_extra_waiter(&mut self, key: u64) -> Option<Waiter> {
        let q = self.extra_waits.get_mut(&key)?;
        let w = q.pop_front();
        if q.is_empty() {
            self.extra_waits.remove(&key);
        }
        w
    }

    #[inline]
    fn push_waiter(&mut self, key: u64, tid: Tid, kind: u8, value: Word, front: bool) {
        let idx = key as usize;
        if idx < INLINE_WAITS {
            if self.inline_waits.len() <= idx {
                self.inline_waits.resize(idx + 1, FastWaiter::EMPTY);
            }
            let w = &mut self.inline_waits[idx];
            if w.tid == 0 {
                *w = FastWaiter { tid: tid as u32, kind, has_more: false, value };
            } else if front {
                let old = Waiter { tid: w.tid as Tid, kind: w.kind, value: w.value };
                *w = FastWaiter { tid: tid as u32, kind, has_more: true, value };
                self.extra_waits.entry(key).or_default().push_front(old);
            } else {
                w.has_more = true;
                self.extra_waits
                    .entry(key)
                    .or_default()
                    .push_back(Waiter { tid, kind, value });
            }
        } else {
            let q = self.extra_waits.entry(key).or_default();
            let w = Waiter { tid, kind, value };
            if front { q.push_front(w); } else { q.push_back(w); }
        }
    }

    fn remove_waiter(&mut self, key: u64, tid: Tid) {
        let idx = key as usize;
        if idx < INLINE_WAITS {
            if idx >= self.inline_waits.len() {
                return;
            }
            let has_more = self.inline_waits[idx].has_more;
            if has_more {
                if let Some(q) = self.extra_waits.get_mut(&key) {
                    q.retain(|w| w.tid != tid);
                    if q.is_empty() {
                        self.extra_waits.remove(&key);
                        self.inline_waits[idx].has_more = false;
                    }
                } else {
                    self.inline_waits[idx].has_more = false;
                }
            }
            if self.inline_waits[idx].tid == tid as u32 {
                if self.inline_waits[idx].has_more {
                    self.promote_extra_waiter(key, idx);
                } else {
                    self.inline_waits[idx] = FastWaiter::EMPTY;
                }
            }
        } else if let Some(q) = self.extra_waits.get_mut(&key) {
            q.retain(|w| w.tid != tid);
            if q.is_empty() {
                self.extra_waits.remove(&key);
            }
        }
    }

    #[inline]
    fn enqueue(&mut self, key: u64, kind: u8, value: Word, front: bool) -> bool {
        if !self.may_block() {
            return false;
        }
        let me = self.cur;
        self.push_waiter(key, me, kind, value, front);
        self.me_mut().state = State::Blocked(if kind == WAIT_READER {
            Why::MVarRead(key)
        } else {
            Why::MVar(key)
        });
        true
    }

    #[inline(always)]
    fn wake(&mut self, t: Tid, handoff: Option<Word>) {
        if let Some(th) = self.thread_mut(t) {
            th.state = State::Ready;
            if let Some(v) = handoff {
                th.handoff = v;
                th.has_handoff = true;
            } else {
                th.handoff = 0;
                th.has_handoff = false;
            }
            self.push_ready(t);
        }
    }

    #[inline(always)]
    fn take_handoff(&mut self) -> Word {
        let t = self.me_mut();
        let v = t.handoff;
        t.handoff = 0;
        t.has_handoff = false;
        v
    }

    fn yield_cur(&mut self) {
        self.ensure_main();
        self.wake_due();
        let me = self.cur;
        self.push_ready(me);
    }

    fn preempt(&mut self) -> bool {
        self.wake_due();
        if !self.has_ready() {
            return false;
        }
        let me = self.cur;
        self.push_ready(me);
        true
    }

    fn sleep_cur(&mut self, micros: u64) -> bool {
        if !self.may_block() {
            return false;
        }
        let me = self.cur;
        self.sleepers.push((Instant::now() + Duration::from_micros(micros), me));
        self.me_mut().state = State::Blocked(Why::Delay);
        true
    }

    fn stm_block(&mut self) -> bool {
        if !self.may_block() {
            return false;
        }
        let me = self.cur;
        self.stm_waiters.push_back(me);
        self.me_mut().state = State::Blocked(Why::Stm);
        true
    }

    fn stm_wake_all(&mut self) {
        while let Some(t) = self.stm_waiters.pop_front() {
            self.wake(t, None);
        }
    }

    fn unblock(&mut self, t: Tid, why: Why) {
        match why {
            Why::Foreign => return,
            Why::MVar(key) | Why::MVarRead(key) => self.remove_waiter(key, t),
            Why::Stm => self.stm_waiters.retain(|w| *w != t),
            Why::Delay => self.sleepers.retain(|(_, w)| *w != t),
            Why::Throw(target) => {
                if let Some(th) = self.thread_mut(target) {
                    th.pending.retain(|(_, from)| *from != Some(t));
                }
            }
            Why::Blackhole => {}
        }
        if let Some(th) = self.thread_mut(t) {
            th.state = State::Ready;
            self.push_ready(t);
        }
    }

    fn throw_to(&mut self, target: Tid, exc: Word) -> bool {
        self.ensure_main();
        self.take_returned();
        let me = self.cur;
        let Some(t) = self.thread_mut(target) else { return false };
        let blocked = match t.state {
            State::Blocked(why) => Some(why),
            State::Ready => None,
        };
        if t.mask == 0 || (t.mask == 2 && blocked.is_some()) {
            t.pending.push_back((exc, None));
            t.has_interrupt_state = true;
            if blocked == Some(Why::Foreign) && t.interruptible && t.os_thread != 0 {
                // SAFETY: the OS thread exists while its Haskell thread is in the call.
                unsafe { pthread_kill(t.os_thread, crate::signals::SIGPIPE) };
            }
            if let Some(why) = blocked {
                t.interrupted = true;
                self.unblock(target, why);
            }
            return false;
        }
        if !self.may_block() {
            return false;
        }
        if let Some(t) = self.thread_mut(target) {
            t.pending.push_back((exc, Some(me)));
            t.has_interrupt_state = true;
        }
        self.me_mut().state = State::Blocked(Why::Throw(target));
        true
    }

    #[inline(always)]
    fn interrupt(&mut self) -> Option<Interrupt> {
        if self.threads.is_empty() {
            return None;
        }
        let t = self.threads[self.cur as usize].as_deref_mut()?;
        if !t.has_interrupt_state {
            return None;
        }
        self.interrupt_slow()
    }

    #[cold]
    fn interrupt_slow(&mut self) -> Option<Interrupt> {
        let me = self.cur;
        let t = self.me_mut();
        if let Some(why) = t.marker.take() {
            t.interrupted = false;
            t.handoff = 0;
            t.has_handoff = false;
            t.has_interrupt_state = !t.pending.is_empty();
            return Some(match why {
                Why::Stm => Interrupt::BlockedOnSTM,
                Why::Blackhole => Interrupt::NonTermination,
                _ => Interrupt::BlockedOnMVar,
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
            self.wake_thrower(s, me);
        }
        Some(Interrupt::Exception(exc))
    }

    fn wake_thrower(&mut self, s: Tid, target: Tid) {
        if self.thread_ref(s).is_some_and(|t| t.state == State::Blocked(Why::Throw(target))) {
            self.wake(s, None);
        }
    }

    fn status(&self, t: Tid) -> i64 {
        if self.threads.is_empty() {
            return if t == 1 { 0 } else { 16 };
        }
        match self.thread_ref(t).map(|t| t.state) {
            None => 16,
            Some(State::Ready) => 0,
            Some(State::Blocked(Why::MVar(_))) => 1,
            Some(State::Blocked(Why::MVarRead(_))) => 14,
            Some(State::Blocked(Why::Stm)) => 6,
            Some(State::Blocked(Why::Delay)) => 5,
            Some(State::Blocked(Why::Throw(_))) => 12,
            Some(State::Blocked(Why::Foreign)) => 10,
            Some(State::Blocked(Why::Blackhole)) => 2,
        }
    }

    #[inline(always)]
    fn take_returned(&mut self) {
        if self.in_foreign == 0 {
            return;
        }
        self.take_returned_slow();
    }

    #[cold]
    fn take_returned_slow(&mut self) {
        let Some(ret) = self.returned.as_ref() else { return };
        let back: Vec<Tid> = std::mem::take(&mut *ret.0.lock().unwrap_or_else(|e| e.into_inner()));
        for t in back {
            self.in_foreign = self.in_foreign.saturating_sub(1);
            if let Some(th) = self.thread_mut(t) {
                th.state = State::Ready;
                self.push_ready(t);
            }
        }
    }

    #[inline]
    fn wake_due(&mut self) {
        self.take_returned();
        if self.sleepers.is_empty() {
            return;
        }
        self.wake_due_slow();
    }

    #[cold]
    fn wake_due_slow(&mut self) {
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
        due.sort_by_key(|s| s.0);
        for (_, t) in due {
            self.wake(t, None);
        }
    }

    fn resurrect(&mut self) {
        let mut found: Vec<(Tid, Why)> = self
            .threads
            .iter()
            .enumerate()
            .filter_map(|(id, slot)| match slot.as_deref()?.state {
                State::Blocked(why @ (Why::MVar(_) | Why::MVarRead(_) | Why::Stm)) => Some((id as Tid, why)),
                _ => None,
            })
            .collect();
        if found.is_empty() {
            found = self
                .threads
                .iter()
                .enumerate()
                .filter_map(|(id, slot)| match slot.as_deref()?.state {
                    State::Blocked(Why::Foreign) => None,
                    State::Blocked(why) => Some((id as Tid, why)),
                    State::Ready => None,
                })
                .collect();
        }
        // Resurrect one blocked thread at a time, preferring non-main and most-recently-spawned
        // child threads first. Waking every blocked thread at once also injects a deadlock
        // exception into a parent waiting on a child (e.g. `async`'s `withAsync`/`waitCatch`),
        // even though waking the child alone lets it catch the exception and unblock the parent
        // cleanly. If the remaining threads are still deadlocked after this thread runs,
        // `next_slow` will call `resurrect` again for the next blocked thread.
        found.sort_by_key(|(id, _)| (*id == 1, std::cmp::Reverse(*id)));
        if let Some((id, why)) = found.into_iter().next() {
            self.unblock(id, why);
            if let Some(t) = self.thread_mut(id) {
                t.marker = Some(why);
                t.has_interrupt_state = true;
            }
        }
    }

    #[inline(always)]
    fn pick_next(&mut self) -> Tid {
        if self.in_foreign == 0 && self.sleepers.is_empty() {
            if let Some(t) = self.pop_ready() {
                self.cur = t;
                return t;
            }
        }
        let t = self.next_slow();
        self.cur = t;
        t
    }

    #[cold]
    fn next_slow(&mut self) -> Tid {
        loop {
            self.wake_due();
            if let Some(t) = self.pop_ready() {
                return t;
            }
            if crate::signals::pending() && self.thread_ref(self.cur).is_some() {
                self.signal_wake = true;
                return self.cur;
            }
            let first = self.sleepers.iter().map(|s| s.0).min();
            if self.in_foreign > 0 {
                if let Some(ret) = self.returned.as_ref() {
                    let (list, cv) = &**ret;
                    let guard = list.lock().unwrap_or_else(|e| e.into_inner());
                    if guard.is_empty() {
                        match first {
                            Some(t) => {
                                let wait = t.saturating_duration_since(Instant::now());
                                drop(cv.wait_timeout(guard, wait));
                            }
                            None => {
                                drop(cv.wait_timeout(guard, Duration::from_millis(10)));
                            }
                        }
                    }
                }
                continue;
            }
            if let Some(first) = first {
                let now = Instant::now();
                if first > now {
                    std::thread::sleep((first - now).min(Duration::from_millis(10)));
                }
                continue;
            }
            self.resurrect();
            if !self.has_ready() {
                std::process::exit(1);
            }
        }
    }

    fn finish_pick(&mut self) -> Tid {
        let me = self.cur;
        if let Some(mut t) = self.threads.get_mut(me as usize).and_then(Option::take) {
            self.live_threads -= 1;
            if let Some(st) = t.stack.take() {
                self.dead.push(st);
            }
            for (_, from) in t.pending {
                if let Some(f) = from {
                    self.wake_thrower(f, me);
                }
            }
        }
        self.pick_next()
    }

    fn foreign_begin(&mut self, interruptible: bool, os_thread: u64) -> Arc<(Mutex<Vec<Tid>>, Condvar)> {
        let t = self.me_mut();
        t.state = State::Blocked(Why::Foreign);
        t.interruptible = interruptible;
        t.os_thread = os_thread;
        self.in_foreign += 1;
        self.returned
            .get_or_insert_with(|| Arc::new((Mutex::new(Vec::new()), Condvar::new())))
            .clone()
    }

    /// Roots of every suspended thread's context and scheduler-held values, for the collector.
    pub fn roots(&mut self, out: &mut Vec<*mut Word>, mut codes: Option<&mut Vec<Word>>) {
        if self.threads.is_empty() && self.inline_waits.is_empty() && self.extra_waits.is_empty() {
            return;
        }
        for slot in self.threads.iter_mut() {
            if let Some(c) = slot.as_deref_mut() {
                if c.suspended {
                    c.ctx.roots(out, codes.as_deref_mut());
                }
                for (v, _) in c.pending.iter_mut() {
                    out.push(v as *mut Word);
                }
                if c.has_handoff {
                    out.push(&mut c.handoff as *mut Word);
                }
            }
        }
        for w in self.inline_waits.iter_mut() {
            if w.tid != 0 && w.kind == WAIT_PUTTER {
                out.push(&mut w.value as *mut Word);
            }
        }
        for q in self.extra_waits.values_mut() {
            for w in q.iter_mut() {
                if w.kind == WAIT_PUTTER {
                    out.push(&mut w.value as *mut Word);
                }
            }
        }
    }
}

/// What a new coroutine starts with.
struct Start {
    mp: *mut Machine,
    id: Tid,
    slot: usize,
    /// Its Haskell stack.
    stack: CStack,
}

/// The body of a forked thread's coroutine: it runs the action and ends the thread.
extern "C" fn coro_main(arg: usize) {
    // SAFETY: `fork` made the argument; this coroutine runs with the machine to itself.
    unsafe {
        let Start { mp, id, slot, stack } = *Box::from_raw(arg as *mut Start);
        (*mp).conc.dead.clear();
        {
            let m = &mut *mp;
            let action = std::mem::replace(&mut m.stable[slot], 0);
            m.tid = id;
            m.prim_nargs = 0;
            m.saved_args.clear();
            m.resume_stack.clear();
            m.resume = 0;
            m.stm_log.clear();
            m.stm_depth = 0;
            m.stm_retry = false;
            m.exc = 0;
            m.prim_failed = false;
            m.top = 0;
            // [state token][stop frame with no outer stack]
            let end = stack.top() as Word;
            let a = end - 24;
            m.stack_store(a, hsc_stop_ret as usize as Word);
            m.stack_store(a + 8, 0);
            m.stack_store(a + 16, 0);
            m.stack_store(a - 8, 0);
            m.sp = a - 8;
            m.nargs = 1;
            // A thread killed before it first runs does nothing.
            if m.conc.interrupt().is_none() {
                // An exception the thread does not handle ends it (forkIO's handler reports it).
                let _ = hsc_enter(mp, action);
            }
        }
        drop(stack);
        let conc = &mut (*mp).conc;
        let next = conc.finish_pick();
        let to = match conc.thread_ref(next) {
            Some(c) => c.sp,
            None => panic!("internal: thread {next} has no coroutine"),
        };
        let mut gone = 0usize;
        hsc_coro_swap(&mut gone, to);
        unreachable!("a finished thread ran again");
    }
}

/// A job for a worker: a function of two words, and where to say it is done.
pub(super) struct Job {
    pub(super) run: unsafe fn(usize, usize),
    pub(super) a: usize,
    pub(super) b: usize,
    pub(super) tid: Tid,
    pub(super) errno: *mut i32,
    pub(super) interruptible: bool,
    pub(super) returned: Arc<(Mutex<Vec<Tid>>, Condvar)>,
}

// SAFETY: the words point into the stack of a coroutine blocked until the job is done.
unsafe impl Send for Job {}

/// An idle worker OS thread for safe foreign calls.
#[derive(Clone)]
pub(super) struct Worker {
    pub(super) jobs: std::sync::mpsc::Sender<Job>,
    pub(super) os_thread: u64,
}

static WORKERS: Mutex<Vec<Worker>> = Mutex::new(Vec::new());

/// An idle worker, or a new one.
fn worker() -> Option<Worker> {
    if let Some(w) = WORKERS.lock().unwrap_or_else(|e| e.into_inner()).pop() {
        return Some(w);
    }
    new_worker()
}

pub(super) fn take_worker() -> Option<Worker> {
    worker()
}

pub(super) fn kill_foreign_os_thread(os_thread: u64) {
    // SAFETY: the OS thread exists while its Haskell thread is in the foreign call.
    unsafe { pthread_kill(os_thread, crate::signals::SIGPIPE) };
}

pub(super) fn set_errno(errno: i32) {
    // SAFETY: `__errno_location` returns the calling thread's errno slot.
    unsafe { *__errno_location() = errno };
}

fn new_worker() -> Option<Worker> {
    let (tx, rx) = std::sync::mpsc::channel::<Job>();
    let (idt, idr) = std::sync::mpsc::channel::<u64>();
    let me = tx.clone();
    let builder = std::thread::Builder::new()
        .name("hsc-foreign".into())
        .stack_size(FORK_C_STACK);
    crate::signals::with_all_blocked(|| {
        builder.spawn(move || {
            // SAFETY: no arguments.
            let os_thread = unsafe { pthread_self() };
            let _ = idt.send(os_thread);
            let back = Worker { jobs: me, os_thread };
            while let Ok(job) = rx.recv() {
                if job.interruptible {
                    crate::signals::set_foreign_wakeup_blocked(false);
                }
                // SAFETY: the caller is blocked until the job is done (see `foreign_call`).
                unsafe {
                    (job.run)(job.a, job.b);
                    *job.errno = *__errno_location();
                }
                if job.interruptible {
                    crate::signals::set_foreign_wakeup_blocked(true);
                }
                // Back in the pool only once the caller is told (an exception thrown to the caller
                // until then may still signal this OS thread).
                let (list, cv) = &*job.returned;
                list.lock().unwrap_or_else(|e| e.into_inner()).push(job.tid);
                cv.notify_all();
                if super::smp::is_active() {
                    super::smp::notify_foreign_done();
                }
                WORKERS.lock().unwrap_or_else(|e| e.into_inner()).push(back.clone());
            }
        })
    })
    .ok()?;
    let os_thread = idr.recv().ok()?;
    Some(Worker { jobs: tx, os_thread })
}

/// In the child of a `fork`: only the running thread exists, and no worker OS thread.
pub fn after_fork(m: &mut Machine) {
    super::smp::after_fork(m);
    m.conc.only_current();
    clear_workers_after_fork();
}

/// Clears the foreign-call OS worker pool in a forked child process.
pub fn clear_workers_after_fork() {
    WORKERS.lock().unwrap_or_else(|e| e.into_inner()).clear();
}

/// Holds the `WORKERS` pool lock across `fork()` so no foreign worker thread holds it in the child,
/// and clears stale worker handles if `f()` returns `0` (child process).
pub(super) fn lock_workers_for_fork(f: impl FnOnce() -> i32) -> i32 {
    let mut workers = WORKERS.lock().unwrap_or_else(|e| e.into_inner());
    let pid = f();
    if pid == 0 {
        workers.clear();
    }
    pid
}

/// Runs the call in `*a` (an `Option<F>`) and leaves its result in `*b` (an `Option<R>`).
unsafe fn run_call<F: FnOnce() -> R, R>(a: usize, b: usize) {
    let f = (*(a as *mut Option<F>)).take().expect("internal: a foreign call ran twice");
    *(b as *mut Option<R>) = Some(f());
}

/// Words of the Haskell stack of a forked thread (reserved; the kernel commits it on use).
pub(super) const FORK_STACK_WORDS: usize = 1 << 26;
/// The C stack of a forked thread: nested evaluations of the runtime use it.
pub(super) const FORK_C_STACK: usize = 512 << 20;
/// The time slice of the native threads, in milliseconds.
pub const SLICE_MS: u64 = 20;

/// The registers of a thread that waits for its turn.
pub(super) struct Ctx {
    pub(super) sp: Word,
    pub(super) top: Word,
    pub(super) r1: Word,
    pub(super) nargs: Word,
    pub(super) code: Word,
    pub(super) args: [Word; ARG_SLOTS],
    pub(super) args_len: usize,
    pub(super) exc: Word,
    pub(super) saved_args: Vec<[Word; ARG_SLOTS]>,
    pub(super) prim_failed: bool,
    pub(super) stm_log: Vec<(Word, Word)>,
    pub(super) stm_reads: Vec<(Word, Word)>,
    pub(super) stm_depth: u32,
    pub(super) stm_retry: bool,
    pub(super) stm_abort: bool,
    /// Where the thread's generated code resumes, and the outer resume addresses of its nested
    /// runs (code that can still run, for `caf`).
    pub(super) resume: Word,
    pub(super) resume_stack: Vec<Word>,
}

impl Ctx {
    pub(super) fn empty() -> Ctx {
        Ctx {
            sp: 0,
            top: 0,
            r1: 0,
            nargs: 0,
            code: 0,
            args: [0; ARG_SLOTS],
            args_len: 0,
            exc: 0,
            saved_args: Vec::new(),
            prim_failed: false,
            stm_log: Vec::new(),
            stm_reads: Vec::new(),
            stm_depth: 0,
            stm_retry: false,
            stm_abort: false,
            resume: 0,
            resume_stack: Vec::new(),
        }
    }

    #[inline(always)]
    pub(super) fn save_into(&mut self, m: &mut Machine) {
        // The barrier is the running thread's: other threads' stacks are walked whole.
        if m.clean_slot != 0 {
            m.disarm_clean();
        }
        self.sp = m.sp;
        self.top = m.top;
        self.r1 = m.r1;
        self.nargs = m.nargs;
        self.code = m.code;
        self.exc = m.exc;
        self.prim_failed = m.prim_failed;
        self.stm_depth = m.stm_depth;
        self.stm_retry = m.stm_retry;
        self.stm_abort = m.stm_abort;
        self.resume = m.resume;
        if !m.resume_stack.is_empty() || !self.resume_stack.is_empty() {
            std::mem::swap(&mut self.resume_stack, &mut m.resume_stack);
        }
        if !m.saved_args.is_empty() || !self.saved_args.is_empty() {
            std::mem::swap(&mut self.saved_args, &mut m.saved_args);
            self.args_len = ARG_SLOTS;
            self.args = m.args;
        } else {
            let k = m.prim_nargs;
            self.args_len = k;
            match k {
                0 => {}
                1 => self.args[0] = m.args[0],
                2 => {
                    self.args[0] = m.args[0];
                    self.args[1] = m.args[1];
                }
                3 => {
                    self.args[0] = m.args[0];
                    self.args[1] = m.args[1];
                    self.args[2] = m.args[2];
                }
                _ => self.args[..k].copy_from_slice(&m.args[..k]),
            }
        }
        if !m.stm_log.is_empty() || !self.stm_log.is_empty() {
            std::mem::swap(&mut self.stm_log, &mut m.stm_log);
        }
        if !m.stm_reads.is_empty() || !self.stm_reads.is_empty() {
            std::mem::swap(&mut self.stm_reads, &mut m.stm_reads);
        }
        // Clear root fields left in `m` so an idle capability skipped by STW GC cannot retain
        // stale pre-GC pointers across a later restore of a thread with smaller `args_len`.
        m.args = [0; ARG_SLOTS];
        m.prim_nargs = 0;
        m.r1 = 0;
        m.exc = 0;
        m.resume = 0;
    }

    #[inline(always)]
    pub(super) fn restore_from(&mut self, m: &mut Machine, tid: Tid) {
        m.sp = self.sp;
        m.top = self.top;
        m.r1 = self.r1;
        m.nargs = self.nargs;
        m.code = self.code;
        m.exc = self.exc;
        m.prim_failed = self.prim_failed;
        m.stm_depth = self.stm_depth;
        m.stm_retry = self.stm_retry;
        m.stm_abort = self.stm_abort;
        m.resume = self.resume;
        if !self.resume_stack.is_empty() || !m.resume_stack.is_empty() {
            std::mem::swap(&mut m.resume_stack, &mut self.resume_stack);
        }
        m.tid = tid;
        let k = self.args_len;
        m.prim_nargs = k;
        match k {
            0 => {}
            1 => m.args[0] = self.args[0],
            2 => {
                m.args[0] = self.args[0];
                m.args[1] = self.args[1];
            }
            3 => {
                m.args[0] = self.args[0];
                m.args[1] = self.args[1];
                m.args[2] = self.args[2];
            }
            _ => m.args[..k].copy_from_slice(&self.args[..k]),
        }
        if k < ARG_SLOTS {
            m.args[k..].fill(0);
        }
        if !self.saved_args.is_empty() || !m.saved_args.is_empty() {
            std::mem::swap(&mut m.saved_args, &mut self.saved_args);
        }
        if !self.stm_log.is_empty() || !m.stm_log.is_empty() {
            std::mem::swap(&mut m.stm_log, &mut self.stm_log);
        }
        if !self.stm_reads.is_empty() || !m.stm_reads.is_empty() {
            std::mem::swap(&mut m.stm_reads, &mut self.stm_reads);
        }
    }

    /// The heap pointers of the context, for the collector (and, with `codes`, the code
    /// addresses it can resume at: its frames' return addresses and resume addresses).
    pub(super) fn roots(&mut self, out: &mut Vec<*mut Word>, codes: Option<&mut Vec<Word>>) {
        if let Some(c) = codes {
            c.push(self.resume);
            c.extend_from_slice(&self.resume_stack);
            super::stack_roots_codes(self.sp, self.top, out, Some(c));
        } else {
            super::stack_roots(self.sp, self.top, out);
        }
        for a in self.args[..self.args_len].iter_mut() {
            out.push(a);
        }
        for saved in self.saved_args.iter_mut() {
            for a in saved.iter_mut() {
                out.push(a);
            }
        }
        out.push(&mut self.r1);
        out.push(&mut self.exc);
        for (t, v) in self.stm_log.iter_mut() {
            out.push(t);
            out.push(v);
        }
        for (t, v) in self.stm_reads.iter_mut() {
            out.push(t);
            out.push(v);
        }
    }
}

/// Runs a safe foreign call: when other threads exist, on a worker OS thread while this one is
/// blocked and the others run (errno comes back with the result).
pub fn foreign_call<R>(m: &mut Machine, interruptible: bool, call: impl FnOnce() -> R) -> R {
    if super::smp::is_active() {
        return super::smp::foreign_call(m, interruptible, call);
    }
    // C code that calls a foreign export must run on the machine's thread.
    if !m.conc.multi() || super::entry::HAS_FOREIGN_EXPORTS.load(std::sync::atomic::Ordering::Relaxed) {
        return call();
    }
    let Some(w) = worker() else { return call() };
    let mp: *mut Machine = m;
    let mut call = Some(call);
    let mut result: Option<R> = None;
    let mut errno: i32 = 0;
    // SAFETY: the job's words point at `call` and `result`, which live until this thread runs
    // again: it is blocked until the worker has finished with them.
    unsafe {
        let returned = (*mp).conc.foreign_begin(interruptible, w.os_thread);
        let job = Job {
            run: run_call_of(&call, &result),
            a: &mut call as *mut _ as usize,
            b: &mut result as *mut _ as usize,
            tid: (*mp).conc.cur,
            errno: &mut errno,
            interruptible,
            returned,
        };
        if w.jobs.send(job).is_err() {
            panic!("internal: a foreign-call worker is gone");
        }
        switch(mp);
        *__errno_location() = errno;
    }
    result.expect("internal: a foreign call came back without its result")
}

/// `run_call` for the types of these two places.
pub(super) fn run_call_of<F: FnOnce() -> R, R>(_: &Option<F>, _: &Option<R>) -> unsafe fn(usize, usize) {
    run_call::<F, R>
}

/// Swaps from `me` to `next` directly (caller already updated `m.conc.cur = next` and verified
/// `me != next` and both exist in `m.conc.threads`).
#[inline(always)]
unsafe fn swap_coro(mp: *mut Machine, me: Tid, next: Tid) {
    let (me_coro, to) = {
        let m = &mut *mp;
        let to = match m.conc.threads.get(next as usize).and_then(|o| o.as_deref()) {
            Some(c) => c.sp,
            None => panic!("internal: thread {next} has no coroutine"),
        };
        let me_coro: *mut ThreadCoro = m.conc.threads[me as usize]
            .as_deref_mut()
            .expect("internal: current thread has no coroutine");
        (*me_coro).ctx.save_into(m);
        (*me_coro).suspended = true;
        (me_coro, to)
    };
    hsc_coro_swap(std::ptr::addr_of_mut!((*me_coro).sp), to);
    let m = &mut *mp;
    if !m.conc.dead.is_empty() {
        m.conc.dead.clear();
    }
    (*me_coro).suspended = false;
    (*me_coro).ctx.restore_from(m, me);
}

/// Gives the turn to the next thread (the running one has been queued or blocked in the
/// scheduler) and returns when this one has it again, with its registers back.
///
/// The machine is only reached through the pointer: other threads change it meanwhile.
#[inline(never)]
pub fn switch(mp: *mut Machine) {
    if super::smp::is_active() {
        super::smp::switch(mp);
        return;
    }
    // SAFETY: the caller holds the baton; the machine outlives every thread.
    unsafe {
        (*mp).conc.ensure_main();
        loop {
            if crate::signals::pending() {
                start_signal_handlers(&mut *mp);
            }
            let me = (*mp).conc.cur;
            let next = (*mp).conc.pick_next();
            if next != me {
                swap_coro(mp, me, next);
            }
            if !std::mem::take(&mut (*mp).conc.signal_wake) {
                break;
            }
        }
    }
}

/// Signals have arrived: a thread runs their Haskell handlers (`hscRunPendingSignals`).
pub fn start_signal_handlers(m: &mut Machine) {
    if super::smp::is_active() {
        super::smp::spawn_signal_handlers(m);
        return;
    }
    if !crate::signals::pending() {
        return;
    }
    crate::signals::taken();
    let Some(g) = m.rts_global("GHC.Internal.Conc.Signal.hscRunPendingSignals") else { return };
    if let Some(action) = m.force(g) {
        fork(m, action);
    }
}

/// The exception for what the scheduler tells this thread to raise.
#[cold]
pub(super) fn interrupt_value(m: &mut Machine, i: Interrupt) -> Word {
    let library = |m: &mut Machine, name: &str, text: &str| {
        if let Some(g) = m.rts_global(name) {
            if let Some(v) = m.force(g) {
                m.prim_failed = false;
                return v;
            }
        }
        m.error_value(text)
    };
    match i {
        Interrupt::Exception(e) => e,
        Interrupt::BlockedOnMVar => library(
            m,
            "GHC.Internal.IO.Exception.blockedIndefinitelyOnMVar",
            "thread blocked indefinitely in an MVar operation",
        ),
        Interrupt::BlockedOnSTM => library(
            m,
            "GHC.Internal.IO.Exception.blockedIndefinitelyOnSTM",
            "thread blocked indefinitely in an STM transaction",
        ),
        Interrupt::NonTermination => m.error_value("<<loop>>"),
    }
}

/// Raises in `exc` what waits for this thread, if anything; answers whether it did.
#[inline(always)]
pub fn check(m: &mut Machine) -> bool {
    if super::smp::is_active() {
        return super::smp::check(m);
    }
    match m.conc.interrupt() {
        Some(i) => {
            m.exc = interrupt_value(m, i);
            true
        }
        None => false,
    }
}

/// The preemption point at the start of every primitive: at the end of a time slice another
/// thread runs. Answers true when an exception for this thread is raised (in `exc`) instead.
#[inline(always)]
pub fn safe_point(mp: *mut Machine) -> bool {
    if !PREEMPT.load(Ordering::Relaxed) {
        return false;
    }
    safe_point_slow(mp)
}

#[cold]
fn safe_point_slow(mp: *mut Machine) -> bool {
    if super::smp::is_active() {
        return super::smp::safe_point_slow(mp);
    }
    // SAFETY: the caller passes the machine; no reference to it is held across `switch`.
    unsafe {
        if (*mp).stm_depth > 0 {
            return false;
        }
        PREEMPT.store(false, Ordering::Relaxed);
        start_signal_handlers(&mut *mp);
        if (*mp).conc.preempt() {
            switch(mp);
        }
        check(&mut *mp)
    }
}

/// A thunk under evaluation was entered (its header's aux is the evaluating thread). The same
/// thread: an infinite loop. Another thread: this one waits until the thunk is updated. Returns 0
/// to evaluate `r1` again, 1 with the exception in `exc`.
#[no_mangle]
pub extern "C" fn hsc_blackhole(mp: *mut Machine) -> i32 {
    if super::smp::is_active() {
        return super::smp::blackhole(mp);
    }
    loop {
        // SAFETY: generated code passes the machine; the reference ends before `switch`.
        let (owner, me) = unsafe {
            let m = &mut *mp;
            let h = m.heap_get(m.r1, 0);
            if heap::kind_of(h) != kind::THUNK || heap::aux_of(h) == 0 {
                return 0;
            }
            (heap::aux_of(h) as Word, m.tid)
        };
        if owner == me {
            // SAFETY: as above.
            let m = unsafe { &mut *mp };
            m.exc = m.error_value("<<loop>>");
            return 1;
        }
        // SAFETY: as above.
        unsafe { (*mp).conc.yield_cur() };
        switch(mp);
        // SAFETY: as above.
        if check(unsafe { &mut *mp }) {
            return 1;
        }
    }
}

/// Runs `f` on the state token with a masking state, and puts the state back afterwards (an
/// exception that waited for the thread to unmask is raised at once).
fn with_mask(m: &mut Machine, state: u8) -> Option<Word> {
    let smp = super::smp::is_active();
    let old = if smp { super::smp::mask(m) } else { m.conc.mask() };
    let f = m.args[0];
    if old == state {
        return m.apply_nested(f, &[0]);
    }
    if smp {
        super::smp::set_mask(m, state);
    } else {
        m.conc.set_mask(state);
    }
    if state == 0 && check(m) {
        if smp {
            super::smp::set_mask(m, old);
        } else {
            m.conc.set_mask(old);
        }
        return Some(0);
    }
    let r = m.apply_nested(f, &[0]);
    if smp {
        super::smp::set_mask(m, old);
    } else {
        m.conc.set_mask(old);
    }
    if old == 0 && r.is_some() && check(m) {
        return Some(0);
    }
    r
}

/// The return of a mask frame `[hsc_mask_ret][saved state]` (pushed under a catch handler that
/// runs masked): the state of the `catch#` is back. Returns 1 when an exception that waited for
/// the thread to unmask is raised (in `exc`), else 0 to return `r1` to the frame above.
#[no_mangle]
pub extern "C" fn hsc_mask_restore(mp: *mut Machine) -> i32 {
    // SAFETY: generated code passes the machine, with sp at the frame.
    let m = unsafe { &mut *mp };
    let saved = m.stack_load(m.sp + 8) as u8;
    m.sp += 16;
    m.top = 0;
    if super::smp::is_active() {
        super::smp::set_mask(m, saved);
    } else {
        m.conc.set_mask(saved);
    }
    (saved == 0 && check(m)) as i32
}

/// Unwinding reached a catch frame: the handler runs masked. When the thread was unmasked, a mask
/// frame takes the catch frame's place and puts the state back when the handler returns; answers
/// whether it did (the handler's arguments then go below it).
pub fn mask_for_handler(m: &mut Machine, frame_at: Word) -> bool {
    let smp = super::smp::is_active();
    let cur = if smp { super::smp::mask(m) } else { m.conc.mask() };
    if cur != 0 {
        return false;
    }
    if smp {
        super::smp::set_mask(m, 2);
    } else {
        m.conc.set_mask(2);
    }
    m.stack_store(frame_at, hsc_mask_ret as usize as Word);
    m.stack_store(frame_at + 8, 0);
    true
}

/// The mask frame's saved state, when unwinding passes it.
pub fn unwind_mask(m: &mut Machine, saved: Word) {
    if super::smp::is_active() {
        super::smp::set_mask(m, saved as u8);
    } else {
        m.conc.set_mask(saved as u8);
    }
}

/// Starts a Haskell thread: a coroutine that runs when the scheduler gives it the turn.
fn fork(m: &mut Machine, action: Word) -> Word {
    let (Some(stack), Some(hstack)) = (CStack::new(FORK_C_STACK), CStack::new(FORK_STACK_WORDS * 8)) else {
        m.exc = m.error_value("cannot create a thread");
        return 0;
    };
    let id = m.conc.next_id;
    // The action waits in the stable table until the thread starts (it is a root there).
    m.stable.push(action);
    let slot = m.stable.len() - 1;
    let start = Box::into_raw(Box::new(Start { mp: m, id, slot, stack: hstack })) as usize;
    // The registers `hsc_coro_swap` takes back first: r15, r14, r13 (the function), r12 (its
    // argument), rbx, rbp, then the return to `hsc_coro_start`, which finds the stack aligned.
    let sp = (stack.top() & !15) - 72;
    let words = [0, 0, coro_main as usize, start, 0, 0, hsc_coro_start as usize];
    for (i, w) in words.iter().enumerate() {
        // SAFETY: the top of the new stack, below its end.
        unsafe { *((sp + 8 * i) as *mut usize) = *w };
    }
    let spawned = m.conc.spawn(sp, stack);
    debug_assert_eq!(spawned, id);
    let t = int_value(m, id as i64);
    state_pair(m, t)
}

/// The key of an `MVar` object (its header's aux).
#[inline(always)]
fn key_of(m: &Machine, mv: Word) -> u64 {
    heap::aux_of(m.heap_get(mv, 0)) as u64
}

/// Takes the contents of a full `MVar` `mv`; the first thread waiting to put, if any, puts.
#[inline(always)]
fn take_full_mv(m: &mut Machine, mv: Word, key: u64) -> Word {
    let mv = heap::untag(mv);
    let v = m.heap_get(mv, 1);
    m.heap_set(mv + 8, 0);
    if m.conc.front_kind(key) == WAIT_PUTTER {
        if let Some(w) = m.conc.pop_waiter(key) {
            m.heap_write(mv, 1, w.value);
            m.conc.wake(w.tid, None);
        }
    }
    v
}

/// Takes the contents of a full `MVar` (argument 0); the first thread waiting to put, if any, puts.
fn take_full(m: &mut Machine) -> Option<Word> {
    let mv = m.args[0];
    if m.heap_get(mv, 1) == 0 {
        return None;
    }
    let key = key_of(m, mv);
    Some(take_full_mv(m, mv, key))
}

/// Puts into an empty `MVar` `mv`: the waiting readers see the value, the first taker takes it.
#[inline(always)]
fn put_empty_mv(m: &mut Machine, mv: Word, key: u64, v: Word) {
    let idx = key as usize;
    if idx < m.conc.inline_waits.len() {
        let w = &mut m.conc.inline_waits[idx];
        let tid = w.tid;
        if tid == 0 {
            m.heap_write(mv, 1, v);
            return;
        }
        if !w.has_more && w.kind == WAIT_TAKER {
            w.tid = 0;
            w.value = 0;
            m.conc.wake(tid as Tid, Some(v));
            return;
        }
    }
    put_empty_mv_slow(m, mv, key, v);
}

#[cold]
fn put_empty_mv_slow(m: &mut Machine, mv: Word, key: u64, v: Word) {
    loop {
        match m.conc.pop_waiter(key) {
            Some(w) if w.kind == WAIT_READER => m.conc.wake(w.tid, Some(v)),
            Some(w) => {
                m.conc.wake(w.tid, Some(v));
                return;
            }
            None => {
                m.heap_write(mv, 1, v);
                return;
            }
        }
    }
}

/// Puts into an empty `MVar` (argument 0): the waiting readers see the value, the first taker takes it.
fn put_empty(m: &mut Machine, v: Word) {
    let mv = m.args[0];
    let key = key_of(m, mv);
    put_empty_mv(m, mv, key, v);
}

/// Waits in the queue of the `MVar` with queue key `key`. Answers the value handed over, or None
/// with the exception raised in `exc`.
#[inline]
fn wait_key(mp: *mut Machine, key: u64, kind_: u8, value: Word) -> Option<Word> {
    // Fast path for uncontended blocking when another thread is immediately ready (e.g. ping-pong).
    // SAFETY: machine is owned by the running thread until `swap_coro`.
    unsafe {
        let m = &mut *mp;
        let idx = key as usize;
        if m.conc.next_ready != 0
            && m.conc.in_foreign == 0
            && m.conc.sleepers.is_empty()
            && idx < INLINE_WAITS
            && !crate::signals::pending()
        {
            let me = m.conc.cur;
            let me_ok = m
                .conc
                .threads
                .get(me as usize)
                .and_then(|o| o.as_deref())
                .is_some_and(|t| !t.has_interrupt_state);
            if me_ok {
                if m.conc.inline_waits.len() <= idx {
                    m.conc.inline_waits.resize(idx + 1, FastWaiter::EMPTY);
                }
                let slot = &mut m.conc.inline_waits[idx];
                if slot.tid == 0 {
                    *slot = FastWaiter { tid: me as u32, kind: kind_, has_more: false, value };
                    m.conc.threads[me as usize].as_deref_mut().unwrap().state =
                        State::Blocked(if kind_ == WAIT_READER {
                            Why::MVarRead(key)
                        } else {
                            Why::MVar(key)
                        });
                    let next = m.conc.pop_ready().unwrap();
                    m.conc.cur = next;
                    if next != me {
                        swap_coro(mp, me, next);
                    }
                    let m = &mut *mp;
                    if !m.conc.signal_wake {
                        let me_ref = m.conc.threads[me as usize].as_deref_mut().unwrap();
                        if !me_ref.has_interrupt_state {
                            let v = me_ref.handoff;
                            me_ref.handoff = 0;
                            me_ref.has_handoff = false;
                            return Some(v);
                        }
                    } else {
                        m.conc.signal_wake = false;
                        start_signal_handlers(m);
                        switch(mp);
                    }
                    let m = &mut *mp;
                    if check(m) {
                        return None;
                    }
                    return Some(m.conc.take_handoff());
                }
            }
        }
    }
    wait_key_slow(mp, key, kind_, value)
}

#[cold]
fn wait_key_slow(mp: *mut Machine, key: u64, kind_: u8, value: Word) -> Option<Word> {
    // SAFETY: the reference ends before `switch`.
    let blocked = unsafe {
        let m = &mut *mp;
        m.conc.enqueue(key, kind_, value, kind_ == WAIT_READER)
    };
    if blocked {
        switch(mp);
    }
    // SAFETY: this thread has the turn again.
    let m = unsafe { &mut *mp };
    if check(m) {
        return None;
    }
    Some(m.conc.take_handoff())
}

/// Waits in the queue of the `MVar` in argument 0. Answers the value handed over, or None with the
/// exception raised in `exc`.
fn wait(mp: *mut Machine, kind_: u8, value: Word) -> Option<Word> {
    // SAFETY: reading the queue key before blocking.
    let key = unsafe {
        let m = &*mp;
        key_of(m, m.args[0])
    };
    wait_key(mp, key, kind_, value)
}

/// Direct native entry for `takeMVar#` when the caller immediately unpacks `(# s', v #)`:
/// returns `v` directly (no `Builtin.(,)` pair allocation, no `prim_dispatch` lookup, and no
/// `m.args`/`Ctx.args` traffic when `mv` is already an `MVAR` and no preemption is pending), or 0
/// with an exception raised in `m.exc`.
#[no_mangle]
pub extern "C" fn hsc_take_mvar(mp: *mut Machine, mv: Word) -> Word {
    if !PREEMPT.load(Ordering::Relaxed) && !super::smp::is_active() {
        // SAFETY: machine is owned by the running thread until `wait_key` switches.
        let m = unsafe { &mut *mp };
        if mv != 0 {
            let h = m.heap_get(mv, 0);
            if heap::kind_of(h) == kind::MVAR {
                let v = m.heap_get(mv, 1);
                let key = heap::aux_of(h) as u64;
                if v != 0 {
                    return take_full_mv(m, mv, key);
                }
                return wait_key(mp, key, WAIT_TAKER, 0).unwrap_or(0);
            }
        }
    }
    hsc_take_mvar_slow(mp, mv)
}

#[cold]
fn hsc_take_mvar_slow(mp: *mut Machine, mv: Word) -> Word {
    // Preemption pending, SMP active, or `mv` is a thunk/indirection: root `mv` in `m.args[0]`.
    let (saved0, prev_nargs) = unsafe {
        let m = &mut *mp;
        let s0 = m.args[0];
        let prev = m.prim_nargs;
        m.args[0] = mv;
        m.prim_nargs = prev.max(1);
        (s0, prev)
    };
    let r = if safe_point(mp) {
        0
    } else {
        // SAFETY: this thread has the turn.
        let m = unsafe { &mut *mp };
        match force_mvar(m) {
            None => 0,
            Some(mv_now) => {
                if super::smp::is_active() {
                    super::smp::take_mvar_val(mp, mv_now).unwrap_or(0)
                } else {
                    let v = m.heap_get(mv_now, 1);
                    let key = key_of(m, mv_now);
                    if v != 0 {
                        take_full_mv(m, mv_now, key)
                    } else {
                        wait_key(mp, key, WAIT_TAKER, 0).unwrap_or(0)
                    }
                }
            }
        }
    };
    // SAFETY: restore caller's `m.args[0]` and `m.prim_nargs`.
    unsafe {
        let m = &mut *mp;
        m.args[0] = saved0;
        m.prim_nargs = prev_nargs;
    }
    r
}

/// Direct native entry for `putMVar#` when the caller ignores or statically materialises `()`:
/// returns 1 on success, or 0 with an exception raised in `m.exc`.
#[no_mangle]
pub extern "C" fn hsc_put_mvar(mp: *mut Machine, mv: Word, val: Word) -> Word {
    if !PREEMPT.load(Ordering::Relaxed) && !super::smp::is_active() {
        // SAFETY: machine is owned by the running thread until `wait_key` switches.
        let m = unsafe { &mut *mp };
        if mv != 0 {
            let h = m.heap_get(mv, 0);
            if heap::kind_of(h) == kind::MVAR {
                let key = heap::aux_of(h) as u64;
                if m.heap_get(mv, 1) == 0 {
                    put_empty_mv(m, mv, key, val);
                    return 1;
                }
                return wait_key(mp, key, WAIT_PUTTER, val).is_some() as Word;
            }
        }
    }
    hsc_put_mvar_slow(mp, mv, val)
}

#[cold]
fn hsc_put_mvar_slow(mp: *mut Machine, mv: Word, val: Word) -> Word {
    // Preemption pending, SMP active, or `mv` is a thunk/indirection: root `mv` and `val` in `m.args[0..2]`.
    let (saved0, saved1, prev_nargs) = unsafe {
        let m = &mut *mp;
        let s0 = m.args[0];
        let s1 = m.args[1];
        let prev = m.prim_nargs;
        m.args[0] = mv;
        m.args[1] = val;
        m.prim_nargs = prev.max(2);
        (s0, s1, prev)
    };
    let ok = if safe_point(mp) {
        false
    } else {
        // SAFETY: this thread has the turn.
        let m = unsafe { &mut *mp };
        match force_mvar(m) {
            None => false,
            Some(mv_now) => {
                let v = m.args[1];
                if super::smp::is_active() {
                    super::smp::put_mvar_ok(mp, mv_now, v)
                } else {
                    let key = key_of(m, mv_now);
                    if m.heap_get(mv_now, 1) == 0 {
                        put_empty_mv(m, mv_now, key, v);
                        true
                    } else {
                        wait_key(mp, key, WAIT_PUTTER, v).is_some()
                    }
                }
            }
        }
    };
    // SAFETY: restore caller's `m.args[0..2]` and `m.prim_nargs`.
    unsafe {
        let m = &mut *mp;
        m.args[0] = saved0;
        m.args[1] = saved1;
        m.prim_nargs = prev_nargs;
    }
    ok as Word
}

fn triple(m: &mut Machine, flag: i64, v: Word) -> Word {
    let f = int_value(m, flag);
    super::prims::con_value(m, "Builtin.(,,)", 3, &[0, f, v])
}

/// `throwTo`: raises an exception in another thread; waits for it when the target is masked.
fn throw_to(mp: *mut Machine) -> Word {
    if super::smp::is_active() {
        return super::smp::throw_to(mp);
    }
    // SAFETY: the reference ends before `switch`.
    let blocked = unsafe {
        let m = &mut *mp;
        let Some(t) = force_arg(m, 0) else { return 0 };
        let target = int_of(m, t) as Tid;
        let exc = m.args[1];
        if target == m.tid {
            m.exc = exc;
            return 0;
        }
        m.conc.throw_to(target, exc)
    };
    if blocked {
        switch(mp);
    }
    // SAFETY: this thread has the turn again.
    let m = unsafe { &mut *mp };
    if check(m) {
        return 0;
    }
    unit(m)
}

/// Undoes the writes of the running transaction made after a mark.
fn rollback(m: &mut Machine, mark: usize) {
    if super::smp::is_active() {
        m.stm_log.truncate(mark);
        return;
    }
    while m.stm_log.len() > mark {
        if let Some((tv, old)) = m.stm_log.pop() {
            m.heap_write(tv, 1, old);
        }
    }
}

/// Clears a failure that was a `retry#`; answers whether it was one.
fn take_retry(m: &mut Machine) -> bool {
    if std::mem::take(&mut m.stm_retry) {
        m.exc = 0;
        m.prim_failed = false;
        true
    } else {
        false
    }
}

/// `atomically#`: runs a transaction until it commits.
fn atomically(mp: *mut Machine) -> Option<Word> {
    if super::smp::is_active() {
        return super::smp::atomically(mp);
    }
    loop {
        // SAFETY: the reference ends before `switch`.
        let blocked = unsafe {
            let m = &mut *mp;
            let mark = m.stm_log.len();
            m.stm_depth += 1;
            let f = m.args[0];
            let r = m.apply_nested(f, &[0]);
            m.stm_depth -= 1;
            match r {
                Some(v) => {
                    let wrote = m.stm_log.len() > mark;
                    m.stm_log.truncate(mark);
                    if wrote {
                        m.conc.stm_wake_all();
                    }
                    return Some(v);
                }
                None if take_retry(m) => {
                    rollback(m, mark);
                    if m.stm_depth > 0 {
                        // A transaction inside a transaction: the outer one retries.
                        m.stm_retry = true;
                        m.prim_failed = true;
                        return None;
                    }
                    m.conc.stm_block()
                }
                None => {
                    rollback(m, mark);
                    return None;
                }
            }
        };
        if blocked {
            switch(mp);
        }
        // SAFETY: this thread has the turn again.
        let m = unsafe { &mut *mp };
        if check(m) {
            return Some(0);
        }
    }
}

/// Pre-classified hot concurrency primitives dispatched directly from `hsc_prim`.
#[derive(Clone, Copy)]
pub enum ConcOp {
    TakeMVar,
    PutMVar,
    ReadMVar,
    TryTakeMVar,
    TryPutMVar,
}

#[inline(always)]
fn force_mvar(m: &mut Machine) -> Option<Word> {
    let mv = m.args[0];
    if mv != 0 && heap::kind_of(m.heap_get_acquire(mv, 0)) == kind::MVAR {
        return Some(mv);
    }
    force_arg(m, 0)
}

impl ConcOp {
    pub fn classify(name: &str) -> Option<Self> {
        Some(match name {
            "takeMVar#" => Self::TakeMVar,
            "putMVar#" => Self::PutMVar,
            "readMVar#" => Self::ReadMVar,
            "tryTakeMVar#" => Self::TryTakeMVar,
            "tryPutMVar#" => Self::TryPutMVar,
            _ => return None,
        })
    }

    #[inline]
    pub fn run_fast(self, mp: *mut Machine) -> Word {
        // SAFETY: machine is owned by the running thread until `wait` switches.
        let m = unsafe { &mut *mp };
        let smp = super::smp::is_active();
        match self {
            Self::TakeMVar => {
                let Some(mv) = force_mvar(m) else { return 0 };
                let v = if smp {
                    match super::smp::take_mvar_val(mp, mv) {
                        Some(v) => v,
                        None => return 0,
                    }
                } else {
                    let v = m.heap_get(mv, 1);
                    if v != 0 {
                        let key = key_of(m, mv);
                        take_full_mv(m, mv, key)
                    } else {
                        match wait(mp, WAIT_TAKER, 0) {
                            Some(v) => v,
                            None => return 0,
                        }
                    }
                };
                // SAFETY: this thread has the turn.
                let m = unsafe { &mut *mp };
                super::prims_mem::state_pair_rooted(m, v)
            }
            Self::PutMVar => {
                let Some(mv) = force_mvar(m) else { return 0 };
                let v = m.args[1];
                if smp {
                    if !super::smp::put_mvar_ok(mp, mv, v) {
                        return 0;
                    }
                } else {
                    let key = key_of(m, mv);
                    if m.heap_get(mv, 1) != 0 {
                        if wait_key(mp, key, WAIT_PUTTER, v).is_none() {
                            return 0;
                        }
                    } else {
                        put_empty_mv(m, mv, key, v);
                    }
                }
                // SAFETY: this thread has the turn.
                let m = unsafe { &mut *mp };
                unit(m)
            }
            Self::ReadMVar => {
                let Some(mv) = force_mvar(m) else { return 0 };
                let v = if smp {
                    match super::smp::read_mvar_val(mp, mv) {
                        Some(v) => v,
                        None => return 0,
                    }
                } else {
                    match m.heap_get(mv, 1) {
                        0 => match wait(mp, WAIT_READER, 0) {
                            Some(v) => v,
                            None => return 0,
                        },
                        v => v,
                    }
                };
                // SAFETY: this thread has the turn.
                let m = unsafe { &mut *mp };
                super::prims_mem::state_pair_rooted(m, v)
            }
            Self::TryTakeMVar => {
                m.reserve(16);
                let Some(mv) = force_mvar(m) else { return 0 };
                let res = if smp { super::smp::try_take_mvar(m, mv) } else { take_full(m) };
                match res {
                    Some(v) => triple(m, 1, v),
                    None => triple(m, 0, 0),
                }
            }
            Self::TryPutMVar => {
                m.reserve(16);
                let Some(mv) = force_mvar(m) else { return 0 };
                let ok = if smp {
                    let v = m.args[1];
                    super::smp::try_put_mvar(m, mv, v)
                } else {
                    let ok = m.heap_get(mv, 1) == 0;
                    if ok {
                        let v = m.args[1];
                        put_empty(m, v);
                    }
                    ok
                };
                let f = int_value(m, ok as i64);
                state_pair(m, f)
            }
        }
    }
}

/// Runs a primitive of this family, if `name` is one.
pub fn run(m: &mut Machine, name: &str) -> Option<Word> {
    let mp = m as *mut Machine;
    let smp = super::smp::is_active();
    let r = match name {
        // ----- threads (a ThreadId# is the thread's number) -----
        "fork#" => {
            if smp {
                super::smp::fork(m, 0, None)
            } else {
                let f = m.args[0];
                fork(m, f)
            }
        }
        "forkOn#" => {
            if smp {
                let cap_v = force_arg(m, 0)?;
                let cap = int_of(m, cap_v).max(0) as usize;
                super::smp::fork(m, 1, Some(cap))
            } else {
                let f = m.args[1];
                fork(m, f)
            }
        }
        "myThreadId#" => {
            let me = m.tid as i64;
            let t = int_value(m, me);
            state_pair(m, t)
        }
        "yield#" => {
            if smp {
                super::smp::yield_cur(mp)
            } else {
                m.conc.yield_cur();
                switch(mp);
                // SAFETY: this thread has the turn again.
                let m = unsafe { &mut *mp };
                if check(m) {
                    return Some(0);
                }
                unit(m)
            }
        }
        "delay#" => {
            let t = force_arg(m, 0)?;
            let micros = int_of(m, t).max(0) as u64;
            if smp {
                super::smp::delay(mp, micros)
            } else {
                if m.conc.sleep_cur(micros) {
                    switch(mp);
                }
                // SAFETY: this thread has the turn again.
                let m = unsafe { &mut *mp };
                if check(m) {
                    return Some(0);
                }
                unit(m)
            }
        }
        "killThread#" => throw_to(mp),
        "waitRead#" | "waitWrite#" => {
            let t = force_arg(m, 0)?;
            let fd = int_of(m, t) as i32;
            let write = name == "waitWrite#";
            loop {
                // SAFETY: the machine is re-derived after every switch.
                let m = unsafe { &mut *mp };
                if crate::sched::fd_ready(fd, write) {
                    break;
                }
                if smp {
                    if super::smp::delay(mp, 1000) == 0 {
                        return Some(0);
                    }
                } else {
                    if m.conc.sleep_cur(1000) {
                        switch(mp);
                    }
                    // SAFETY: as above.
                    if check(unsafe { &mut *mp }) {
                        return Some(0);
                    }
                }
            }
            // SAFETY: as above.
            unit(unsafe { &mut *mp })
        }
        "threadStatus#" => {
            let t = force_arg(m, 0)?;
            let tid = int_of(m, t) as Tid;
            if smp {
                super::smp::thread_status(m, tid)
            } else {
                let status = m.conc.status(tid);
                m.reserve(16);
                let s = int_value(m, status);
                let z = int_value(m, 0);
                super::prims::con_value(m, "Builtin.(,,,)", 4, &[0, s, z, z])
            }
        }
        "isCurrentThreadBound#" => {
            let z = int_value(m, 0);
            state_pair(m, z)
        }

        // ----- masking -----
        "maskAsyncExceptions#" => with_mask(m, 2)?,
        "maskUninterruptible#" => with_mask(m, 1)?,
        "unmaskAsyncExceptions#" => with_mask(m, 0)?,
        "getMaskingState#" => {
            let state = if smp { super::smp::mask(m) as i64 } else { m.conc.mask() as i64 };
            let v = int_value(m, state);
            state_pair(m, v)
        }

        // ----- MVar# (the header's aux is the key of its queue in the scheduler) -----
        "newMVar#" => {
            let key = if smp { super::smp::next_mvar_key() } else { m.conc.key() as u32 };
            let r = m.alloc(2);
            m.heap_set(r, heap::header(kind::MVAR, 1, key));
            m.heap_set(r + 8, 0);
            state_pair(m, heap::tag_ptr(r, 1))
        }
        "takeMVar#" => {
            let mv = force_arg(m, 0)?;
            let v = if smp {
                match super::smp::take_mvar_val(mp, mv) {
                    Some(v) => v,
                    None => return Some(0),
                }
            } else {
                match take_full(m) {
                    Some(v) => v,
                    None => match wait(mp, WAIT_TAKER, 0) {
                        Some(v) => v,
                        None => return Some(0),
                    },
                }
            };
            // SAFETY: this thread has the turn.
            let m = unsafe { &mut *mp };
            // Other threads may have run meanwhile and used up the reserved room.
            super::prims_mem::state_pair_rooted(m, v)
        }
        "readMVar#" => {
            let mv = force_arg(m, 0)?;
            let v = if smp {
                match super::smp::read_mvar_val(mp, mv) {
                    Some(v) => v,
                    None => return Some(0),
                }
            } else {
                match m.heap_get(mv, 1) {
                    0 => match wait(mp, WAIT_READER, 0) {
                        Some(v) => v,
                        None => return Some(0),
                    },
                    v => v,
                }
            };
            // SAFETY: this thread has the turn.
            let m = unsafe { &mut *mp };
            // Other threads may have run meanwhile and used up the reserved room.
            super::prims_mem::state_pair_rooted(m, v)
        }
        "putMVar#" => {
            let mv = force_arg(m, 0)?;
            let v = m.args[1];
            if smp {
                if !super::smp::put_mvar_ok(mp, mv, v) {
                    return Some(0);
                }
            } else if m.heap_get(mv, 1) != 0 {
                if wait(mp, WAIT_PUTTER, v).is_none() {
                    return Some(0);
                }
            } else {
                put_empty(m, v);
            }
            // SAFETY: this thread has the turn.
            let m = unsafe { &mut *mp };
            unit(m)
        }
        "tryTakeMVar#" => {
            let mv = force_arg(m, 0)?;
            let res = if smp { super::smp::try_take_mvar(m, mv) } else { take_full(m) };
            match res {
                Some(v) => triple(m, 1, v),
                None => triple(m, 0, 0),
            }
        }
        "tryReadMVar#" => {
            let mv = force_arg(m, 0)?;
            let v = if smp { m.heap_get_acquire(mv, 1) } else { m.heap_get(mv, 1) };
            match v {
                0 => triple(m, 0, 0),
                v => triple(m, 1, v),
            }
        }
        "tryPutMVar#" => {
            let mv = force_arg(m, 0)?;
            let ok = if smp {
                let v = m.args[1];
                super::smp::try_put_mvar(m, mv, v)
            } else {
                let ok = m.heap_get(mv, 1) == 0;
                if ok {
                    let v = m.args[1];
                    put_empty(m, v);
                }
                ok
            };
            let f = int_value(m, ok as i64);
            state_pair(m, f)
        }
        "isEmptyMVar#" => {
            let mv = force_arg(m, 0)?;
            let v = if smp { m.heap_get_acquire(mv, 1) } else { m.heap_get(mv, 1) };
            let empty = (v == 0) as i64;
            let v = int_value(m, empty);
            state_pair(m, v)
        }

        // ----- transactions (a TVar# is a reference object) -----
        "newTVar#" => {
            let v = m.args[0];
            let r = m.alloc(2);
            m.heap_set(r, heap::header(kind::REF, 1, 0));
            m.heap_set(r + 8, v);
            state_pair(m, heap::tag_ptr(r, 1))
        }
        "readTVar#" => {
            let tv = force_arg(m, 0)?;
            if smp {
                super::smp::read_tvar(m, tv)
            } else {
                let v = m.heap_get(tv, 1);
                state_pair(m, v)
            }
        }
        "readTVarIO#" => {
            let tv = force_arg(m, 0)?;
            let v = if smp { m.heap_get_acquire(tv, 1) } else { m.heap_get(tv, 1) };
            state_pair(m, v)
        }
        "writeTVar#" => {
            let tv = force_arg(m, 0)?;
            let v = m.args[1];
            if smp {
                super::smp::write_tvar(m, tv, v)
            } else {
                let old = m.heap_get(tv, 1);
                if m.stm_depth > 0 {
                    m.stm_log.push((tv, old));
                }
                m.heap_write(tv, 1, v);
                unit(m)
            }
        }
        "atomically#" => atomically(mp)?,
        "retry#" => {
            m.stm_retry = true;
            let u = unit(m);
            m.exc = u;
            0
        }
        // catchRetry# a b s: when the first alternative retries, its writes are undone and the second runs.
        "catchRetry#" => {
            let mark = m.stm_log.len();
            let a = m.args[0];
            match m.apply_nested(a, &[0]) {
                Some(v) => v,
                None if m.stm_abort => return None,
                None if take_retry(m) => {
                    rollback(m, mark);
                    if smp && !super::smp::validate_stm_reads(m) {
                        m.stm_abort = true;
                        m.prim_failed = true;
                        return None;
                    }
                    let b = m.args[1];
                    m.apply_nested(b, &[0])?
                }
                None => return None,
            }
        }
        // catchSTM# a h s: an exception undoes the writes of the action, and the handler runs.
        "catchSTM#" => {
            let mark = m.stm_log.len();
            let a = m.args[0];
            match m.apply_nested(a, &[0]) {
                Some(v) => v,
                None if m.stm_retry || m.stm_abort => return None,
                None => {
                    rollback(m, mark);
                    if smp && !super::smp::validate_stm_reads(m) {
                        m.exc = 0;
                        m.stm_abort = true;
                        m.prim_failed = true;
                        return None;
                    }
                    let exc = std::mem::replace(&mut m.exc, 0);
                    m.prim_failed = false;
                    let h = m.args[1];
                    m.apply_nested(h, &[exc, 0])?
                }
            }
        }
        _ => return None,
    };
    Some(r)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::signals::{current_mask, with_all_blocked};

    #[test]
    fn fast_waiter_fifo_reader_priority_and_removal() {
        let mut c = Conc::new();
        assert_eq!(c.front_kind(1), WAIT_NONE);
        c.push_waiter(1, 2, WAIT_TAKER, 0, false);
        c.push_waiter(1, 3, WAIT_TAKER, 0, false);
        c.push_waiter(1, 4, WAIT_READER, 0, true);
        assert_eq!(c.front_kind(1), WAIT_READER);
        let w1 = c.pop_waiter(1).unwrap();
        assert_eq!((w1.tid, w1.kind), (4, WAIT_READER));
        c.remove_waiter(1, 2);
        let w2 = c.pop_waiter(1).unwrap();
        assert_eq!((w2.tid, w2.kind), (3, WAIT_TAKER));
        assert!(c.pop_waiter(1).is_none());
        assert_eq!(c.front_kind(1), WAIT_NONE);
    }

    #[test]
    fn fast_runqueue_preserves_fifo() {
        let mut c = Conc::new();
        assert_eq!(c.pop_ready(), None);
        c.push_ready(2);
        assert_eq!(c.pop_ready(), Some(2));
        assert_eq!(c.pop_ready(), None);
        c.push_ready(2);
        c.push_ready(3);
        c.push_ready(4);
        assert_eq!(c.pop_ready(), Some(2));
        assert_eq!(c.pop_ready(), Some(3));
        assert_eq!(c.pop_ready(), Some(4));
        assert_eq!(c.pop_ready(), None);
    }

    #[test]
    fn foreign_worker_starts_with_blocked_signals() {
        let original = current_mask();
        let blocked = with_all_blocked(|| Ok(current_mask())).unwrap();
        let worker = new_worker().unwrap();
        assert_eq!(current_mask(), original);

        let mut call = Some(current_mask);
        let mut result = None;
        let mut errno = 0;
        let returned = Arc::new((Mutex::new(Vec::new()), Condvar::new()));
        // The job borrows the stack slots until it signals completion below.
        let job = Job {
            run: run_call_of(&call, &result),
            a: &mut call as *mut _ as usize,
            b: &mut result as *mut _ as usize,
            tid: 0,
            errno: &mut errno,
            interruptible: false,
            returned: returned.clone(),
        };
        assert!(worker.jobs.send(job).is_ok());
        let (list, cv) = &*returned;
        drop(cv.wait_while(list.lock().unwrap(), |list| list.is_empty()).unwrap());
        assert_eq!(result, Some(blocked));
    }
}
