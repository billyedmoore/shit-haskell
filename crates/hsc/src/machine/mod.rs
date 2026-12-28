//! The native machine's runtime: the machine record that generated code runs against, the stack
//! walk the collector uses, and the runtime entry points that generated code calls.
//!
//! The record's first words are read and written by generated code; their offsets are fixed by
//! `native::codegen::mach` (see NATIVE.md).

pub mod caf;
pub mod conc;
pub mod entry;
pub mod gc;
pub mod heap;
pub mod prims;
pub mod prims_ffi;
pub mod prims_integer;
pub mod prims_misc;
pub mod prims_mem;
pub mod prims_num;
pub mod smp;

use std::cell::Cell as StdCell;

use heap::{kind, Heap, Word};

/// Words of the Haskell stack per thread: a large reserve, committed by the kernel on use.
const STACK_WORDS: usize = 1 << 26;
/// Words of the old generation at start (the first major collection comes when it is full).
const HEAP_WORDS: usize = 1 << 22;
/// Words of the starting nursery (4 MB); grows up to `NURSERY_MAX_WORDS` under survival and
/// shrinks down to `NURSERY_MIN_WORDS` (2 MB, cache-resident) when survival is very low.
const NURSERY_WORDS: usize = 1 << 19;
const NURSERY_MIN_WORDS: usize = 1 << 18;
/// The nursery grows up to this while many of its objects survive (a program building a large
/// structure), so that it is not copied in small steps; it shrinks back when few survive.
const NURSERY_MAX_WORDS: usize = 1 << 22;
/// Entries of the remembered set's buffer at start (it grows when full).
const REM_WORDS: usize = 1 << 8;
/// Argument slots of the record (primitive operations take their arguments here).
pub const ARG_SLOTS: usize = 16;

// Generated code writes `resume` at this offset (`native::codegen::mach::RESUME`).
const _: () = assert!(std::mem::offset_of!(Machine, resume) == crate::native::codegen::mach::RESUME as usize);

/// The machine record. The first fields are the layout generated code uses.
#[repr(C)]
pub struct Machine {
    /// Next free heap address.
    pub hp: Word,
    /// The end of the heap.
    pub hplim: Word,
    /// The Haskell stack pointer, saved on entering the runtime.
    pub sp: Word,
    /// The number of pointer words at the top of the stack (the innermost frame), for the collector.
    pub top: Word,
    /// The global closures (roots).
    pub globals: *mut Word,
    /// The value being returned or entered.
    pub r1: Word,
    /// The number of arguments of an application.
    pub nargs: Word,
    /// The code to enter after an application slow path.
    pub code: Word,
    /// The arguments of a primitive operation (roots).
    pub args: [Word; ARG_SLOTS],
    /// The number of the running Haskell thread (generated code marks the thunks it evaluates).
    pub tid: Word,
    /// The nursery's address range `[nursery_lo, nursery_lo + nursery_len)`: an object outside it
    /// that is given a pointer into it is remembered (the write barrier). When the heap is not
    /// generational the range is `[0, Word::MAX)`, so the barrier never fires.
    pub nursery_lo: Word,
    pub nursery_len: Word,
    /// The remembered set's buffer: the next entry, and its end (`rem_buf`).
    pub rem_ptr: Word,
    pub rem_end: Word,
    /// The clean-stack barrier (`hsc_clean_ret`): the return-address slot it replaced, or 0, and
    /// the return address it replaced. The frames deeper than that slot refer to old objects
    /// only, so a minor collection does not walk them (read by `hsc_clean_ret` at fixed offsets).
    pub clean_slot: Word,
    pub clean_ret: Word,
    /// Where the generated code that last called the runtime resumes (written by the `*_rt`
    /// stubs, `mach::RESUME`): code that can still run, for the collection of CAFs (`caf`).
    pub resume: Word,
    // Runtime-only state from here on.
    /// The resume addresses of the code waiting on nested runs (`force`, `apply_nested`).
    pub resume_stack: Vec<Word>,
    /// The collection of CAFs: the program's tables and the state of a collection.
    pub cafs: caf::Cafs,
    /// The next collection is a major one (`performMajorGC`).
    pub force_major: bool,
    /// The remembered set: old objects that may point into the nursery (roots of a minor
    /// collection), filled from `rem_buf`'s start up to `rem_ptr`.
    pub rem_buf: Vec<Word>,
    pub heap: Heap,
    /// The Haskell stack: `stack_base..stack_top` words, growing down from the top.
    pub stack: Vec<Word>,
    /// The exception being raised (a pointer), if any.
    pub exc: Word,
    /// The tables of the program.
    pub prog: Program,
    /// Constructor name -> id, lazily populated on first non-RTS lookup.
    pub con_ids: Option<std::collections::HashMap<&'static str, u32>>,
    /// Extra roots the runtime keeps (stable pointers and similar), by index.
    pub stable: Vec<Word>,
    /// Stable name table: `(target_object, stable_name_int_box)` pairs, updated by GC.
    pub stable_names: Vec<(Word, Word)>,
    /// The weak pointers' states, by the index in a weak object's header (see `prims_misc`).
    pub weaks: Vec<crate::ccall::WeakState>,
    /// Unified coroutine + thread scheduler (zero heap allocations for single-threaded programs).
    pub conc: conc::Conc,
    /// Number of active primitive arguments in `args` (saved across coroutine switches).
    pub prim_nargs: usize,
    /// The writes of the running transaction: each variable with its contents before.
    pub stm_log: Vec<(Word, Word)>,
    /// The transactions the running thread is in.
    pub stm_depth: u32,
    /// Set when a nested run failed because of `retry#` rather than an exception.
    pub stm_retry: bool,
    /// The per-name pointer slots of the RTS (`getOrSet…`), lazily allocated on first use.
    pub named: Option<std::collections::HashMap<String, Word>>,
    /// The global closures (the GC roots `globals` points to).
    pub global_vec: Vec<Word>,
    /// The bindings the runtime uses (`NativeTable::rts`), scanned lazily on cold paths.
    pub rts_raw: (*const [u32; 3], usize),
    /// The program's name, lazily computed when reporting errors.
    pub prog_name: Option<String>,
    /// The bodies of the program in address order, with their names (for diagnostics).
    pub bodies: entry::DiagnosticBodies,
    /// The argument slots of the primitive operations that are waiting on a nested evaluation.
    pub saved_args: Vec<[Word; ARG_SLOTS]>,
    /// Set when a nested evaluation a primitive made raised: the primitive answers the exception.
    pub prim_failed: bool,
    /// Lazily classified dispatch entry per program-local primitive ID (2 bytes each).
    pub(super) prim_dispatch: Vec<PrimDispatch>,
    /// How each C call primitive ran the first time (lazily sized on first C call).
    pub(super) ccall_plans: Vec<prims::CPlan>,
    /// Selector thunks (`code_addr -> (con_id, field_word)`) built lazily on first GC.
    pub selectors: gc::SelectorTable,
    pub(super) selectors_raw: (*const [u32; 3], usize),
    pub(super) selectors_loaded: bool,
    /// The root locations of the last collection (the buffer is reused).
    root_buf: Vec<*mut Word>,
    /// Old objects still pointing into the young generation after a minor collection (reused).
    still_young_buf: Vec<Word>,
    /// The end of the room the last `reserve` made in the nursery (allocating a large object
    /// lowers `hplim`, but never below it).
    resv: Word,
    /// HSC_ALLOC_CENSUS: the large objects allocated since the last collection.
    new_large: Vec<Word>,
    /// Large C stack lazily allocated for thread 1 only when nested runtime recursion gets deep.
    pub(super) big_cstack: Option<conc::CStack>,
    /// Whether thread 1 is currently executing on `big_cstack`.
    pub(super) on_big_cstack: bool,
    /// Capability index (0 in single-core mode, 0..N-1 in SMP mode).
    pub cap_id: usize,
    /// Read-set `(tvar, observed_val)` for optimistic STM transactions in SMP mode.
    pub stm_reads: Vec<(Word, Word)>,
    /// Set when an SMP STM transaction detected a read-set conflict during `readTVar#`.
    pub stm_abort: bool,
}

/// Cached dispatch target for one program-local primitive ID (classified on first call).
#[derive(Clone, Copy)]
pub(super) enum PrimDispatch {
    Unclassified,
    Conc(conc::ConcOp),
    Int(prims_num::IntOp),
    Integer(prims_integer::IntegerOp),
    Mem(prims_mem::MemOp),
    Num(prims_num::NumOp, prims_num::Narrow),
    Ordinary(u8),
    CCall,
}

/// The tables the generated program provides (see `native::codegen`).
/// Name tables are read directly from `.rodata` on demand so startup does zero decoding.
#[derive(Clone, Copy)]
pub struct Program {
    pub nglobals: usize,
    pub con_names: *const [u32; 2],
    pub con_tags: *const u8,
    pub ncons: usize,
    pub prim_names: *const [u32; 2],
    pub nprims: usize,
}

impl Program {
    #[inline]
    pub fn con_name(&self, i: usize) -> &'static str {
        if i >= self.ncons || self.con_names.is_null() {
            return "";
        }
        // SAFETY: `con_names` points to immutable `.rodata` entries emitted by codegen.
        unsafe { entry::name_at(self.con_names, i) }
    }

    #[inline(always)]
    pub fn con_tag(&self, i: u32) -> u8 {
        let idx = i as usize;
        if self.con_tags.is_null() {
            return prims::RTS_CON_TAGS.get(idx).copied().unwrap_or(1);
        }
        if idx >= self.ncons {
            return 1;
        }
        // SAFETY: `con_tags` points to immutable `.rodata` bytes of length `ncons`.
        unsafe { *self.con_tags.add(idx) }
    }

    #[inline]
    pub fn prim_name(&self, i: usize) -> &'static str {
        if i >= self.nprims || self.prim_names.is_null() {
            return "";
        }
        // SAFETY: `prim_names` points to immutable `.rodata` entries emitted by codegen.
        unsafe { entry::name_at(self.prim_names, i) }
    }
}

thread_local! {
    /// The machine of the running thread, for runtime entry points that need it without a pointer.
    static CURRENT: StdCell<usize> = const { StdCell::new(0) };
}

impl Machine {
    /// A machine with the program's tables and the global closures allocated.
    pub fn new(prog: Program) -> Box<Machine> {
        // HSC_HEAP_WORDS: the initial heap (a small one makes collections frequent, for testing).
        let words = std::env::var("HSC_HEAP_WORDS").ok().and_then(|v| v.parse().ok()).unwrap_or(HEAP_WORDS);
        // At least room for the program's global closures and some slack, whatever was asked.
        let words = words.max(4 * prog.nglobals + (1 << 14));
        // The Haskell stack comes first: the heap's reservation takes what address space is left
        // where it is limited.
        let stack = vec![0 as Word; STACK_WORDS];
        let mut heap = Heap::new(words);
        // HSC_NURSERY_WORDS: the nursery (0: not generational, every collection is major and
        // the nursery, of the heap's size, is only where objects are allocated). New objects
        // are allocated there; a minor collection promotes the survivors into the old generation.
        let nursery_env: Option<usize> = std::env::var("HSC_NURSERY_WORDS").ok().and_then(|v| v.parse().ok());
        let nursery = nursery_env.unwrap_or(NURSERY_WORDS);
        heap.generational = nursery > 0;
        if heap.generational {
            // Room for the global closures (allocated before the first collection).
            let floor = 4 * prog.nglobals + (1 << 14);
            let n = nursery.max(floor);
            // When using the default nursery, soft-start at `floor` (~128 KB = ~32 x 4 KB pages):
            // low-allocation programs never touch a 2 MB THP, while allocating programs jump `hp`
            // directly into the THP-advised nursery tail (`nursery + 2 MB`) without an extra GC.
            // Only enable soft-start when `floor < CHUNK_BYTES / 8` (2 MB): programs with large
            // global tables already allocate past `nursery + 2 MB` before the first collection, so
            // jumping `hp` to `nursery + 2 MB` would rewind `hp` backwards over live objects.
            let chunk_words = heap::CHUNK_BYTES / 8;
            let use_soft = nursery_env.is_none() && !alloc_census::on() && floor < chunk_words && floor < n;
            let initial = if use_soft { floor } else { n };
            heap.set_nursery(initial, n.max(NURSERY_MAX_WORDS));
            heap.nursery_soft_start = use_soft;
        } else {
            heap.set_nursery(words, words);
        }
        let base = heap.nursery;
        let limit = base + (heap.nursery_words as Word) * 8;
        let (nursery_lo, nursery_len) =
            if heap.generational { (base, (heap.young_words as Word) * 8) } else { (0, Word::MAX) };
        let mut rem_buf: Vec<Word> = vec![0; REM_WORDS];
        let rem_ptr = rem_buf.as_mut_ptr() as Word + 8;
        let rem_end = rem_buf.as_ptr() as Word + (REM_WORDS as Word) * 8;
        let nprims = prog.nprims;
        // `prims::con_value` takes the runtime's constructors' ids from their position.
        #[cfg(debug_assertions)]
        for (i, c) in crate::native::RTS_CONS.iter().enumerate() {
            debug_assert_eq!(
                (i < prog.ncons).then(|| prog.con_name(i)),
                Some(*c),
                "internal: runtime constructor {c} out of place"
            );
        }
        let mut m = Box::new(Machine {
            hp: base,
            hplim: limit,
            sp: 0,
            top: 0,
            globals: std::ptr::null_mut(),
            r1: 0,
            nargs: 0,
            code: 0,
            args: [0; ARG_SLOTS],
            nursery_lo,
            nursery_len,
            rem_ptr,
            rem_end,
            clean_slot: 0,
            clean_ret: 0,
            resume: 0,
            resume_stack: Vec::new(),
            cafs: caf::Cafs::default(),
            force_major: false,
            rem_buf,
            heap,
            stack: Vec::new(),
            exc: 0,
            prog,
            con_ids: None,
            stable: vec![0],
            stable_names: Vec::new(),
            weaks: Vec::new(),
            tid: 1,
            conc: conc::Conc::new(),
            prim_nargs: 0,
            stm_log: Vec::new(),
            stm_depth: 0,
            stm_retry: false,
            named: None,
            global_vec: Vec::new(),
            rts_raw: (std::ptr::null(), 0),
            prog_name: None,
            saved_args: Vec::new(),
            prim_failed: false,
            prim_dispatch: vec![PrimDispatch::Unclassified; nprims],
            ccall_plans: Vec::new(),
            selectors: gc::SelectorTable::default(),
            selectors_raw: (std::ptr::null(), 0),
            selectors_loaded: false,
            root_buf: Vec::new(),
            still_young_buf: Vec::new(),
            bodies: entry::DiagnosticBodies::default(),
            resv: 0,
            new_large: Vec::new(),
            big_cstack: None,
            on_big_cstack: false,
            cap_id: 0,
            stm_reads: Vec::new(),
            stm_abort: false,
        });
        m.stack = stack;
        m.sp = m.stack.as_mut_ptr() as Word + (STACK_WORDS as Word) * 8;
        set_current(&mut *m);
        m
    }

    /// Creates a worker capability `Machine` sharing Cap 0's immutable tables, global slots, and
    /// heap address space, with its own private remembered-set buffer and zero-cost empty `Heap`.
    pub fn new_worker(cap0: &Machine, cap_id: usize) -> Box<Machine> {
        let mut rem_buf: Vec<Word> = vec![0; REM_WORDS];
        let rem_ptr = rem_buf.as_mut_ptr() as Word + 8;
        let rem_end = rem_buf.as_ptr() as Word + (REM_WORDS as Word) * 8;
        let mut empty_heap = Heap::empty();
        empty_heap.generational = cap0.heap.generational;
        let nprims = cap0.prog.nprims;
        Box::new(Machine {
            hp: 0,
            hplim: 0,
            sp: 0,
            top: 0,
            globals: cap0.globals,
            r1: 0,
            nargs: 0,
            code: 0,
            args: [0; ARG_SLOTS],
            nursery_lo: cap0.nursery_lo,
            nursery_len: cap0.nursery_len,
            rem_ptr,
            rem_end,
            clean_slot: 0,
            clean_ret: 0,
            resume: 0,
            resume_stack: Vec::new(),
            cafs: caf::Cafs::default(),
            force_major: false,
            rem_buf,
            heap: empty_heap,
            stack: Vec::new(),
            exc: 0,
            prog: cap0.prog,
            con_ids: None,
            stable: Vec::new(),
            stable_names: Vec::new(),
            weaks: Vec::new(),
            tid: 0,
            conc: conc::Conc::new(),
            prim_nargs: 0,
            stm_log: Vec::new(),
            stm_depth: 0,
            stm_retry: false,
            named: None,
            global_vec: Vec::new(),
            rts_raw: cap0.rts_raw,
            prog_name: None,
            saved_args: Vec::new(),
            prim_failed: false,
            prim_dispatch: vec![PrimDispatch::Unclassified; nprims],
            ccall_plans: Vec::new(),
            selectors: gc::SelectorTable::default(),
            selectors_raw: cap0.selectors_raw,
            selectors_loaded: true,
            root_buf: Vec::new(),
            still_young_buf: Vec::new(),
            bodies: cap0.bodies,
            resv: 0,
            new_large: Vec::new(),
            big_cstack: None,
            on_big_cstack: false,
            cap_id,
            stm_reads: Vec::new(),
            stm_abort: false,
        })
    }

    /// Clears all per-thread GC-root fields on this `Machine` (used in SMP mode when a thread
    /// exits or a capability transitions to idle so stale pre-GC pointers are never retained).
    pub fn clear_thread_roots(&mut self) {
        self.r1 = 0;
        self.exc = 0;
        self.args = [0; ARG_SLOTS];
        self.prim_nargs = 0;
        self.saved_args.clear();
        self.stm_log.clear();
        self.stm_reads.clear();
        self.stm_depth = 0;
        self.stm_retry = false;
        self.stm_abort = false;
        self.prim_failed = false;
        self.resume = 0;
        self.resume_stack.clear();
        self.sp = 0;
        self.top = 0;
        self.stable.clear();
        self.stable_names.clear();
    }

    /// Lazily resolves the executable's basename for runtime error messages.
    pub fn prog_name(&mut self) -> &str {
        self.prog_name.get_or_insert_with(|| {
            std::env::args()
                .next()
                .and_then(|a| std::path::Path::new(&a).file_name().map(|s| s.to_string_lossy().into_owned()))
                .unwrap_or_else(|| "main".into())
        })
    }

    /// Classifies primitive `id` on first use and caches its dispatch target.
    #[inline]
    pub(super) fn classify_prim(&mut self, id: usize) -> PrimDispatch {
        let name = self.prog.prim_name(id);
        let d = if let Some(op) = conc::ConcOp::classify(name) {
            PrimDispatch::Conc(op)
        } else if let Some(op) = prims_num::IntOp::classify(name) {
            PrimDispatch::Int(op)
        } else if let Some(op) = prims_integer::IntegerOp::classify(name) {
            PrimDispatch::Integer(op)
        } else if let Some(op) = prims_mem::MemOp::classify(name) {
            PrimDispatch::Mem(op)
        } else if let Some((op, narrow)) = prims_num::NumOp::classify(name) {
            PrimDispatch::Num(op, narrow)
        } else if prims::ordinary_name(name).is_some() || crate::ccall::parse(name).is_none() {
            PrimDispatch::Ordinary(0)
        } else {
            PrimDispatch::CCall
        };
        self.prim_dispatch[id] = d;
        d
    }

    /// Lazily resolves a non-RTS constructor name to its program ID.
    pub fn lookup_con_id(&mut self, name: &str) -> Option<u32> {
        let ncons = self.prog.ncons;
        let map = self.con_ids.get_or_insert_with(|| {
            let mut m = std::collections::HashMap::with_capacity(ncons);
            for i in 0..ncons {
                m.insert(self.prog.con_name(i), i as u32);
            }
            m
        });
        map.get(name).copied()
    }

    /// Allocates `words` words without collecting (the heap has room at start-up).
    pub fn alloc_no_gc(&mut self, words: usize) -> Word {
        let p = self.hp;
        self.hp += (words as Word) * 8;
        assert!(self.hp <= self.hplim, "heap exhausted at start-up");
        p
    }

    /// The index of the remembered set's next entry in `rem_buf` (the entries are `1..`; entry 0
    /// is a sentinel, so the barrier can compare an object with the last one recorded).
    pub fn rem_count(&self) -> usize {
        ((self.rem_ptr - self.rem_buf.as_ptr() as Word) / 8) as usize
    }

    /// Records object `obj` in the remembered set (it may hold pointers into the nursery).
    pub fn remember(&mut self, obj: Word) {
        let obj = heap::untag(obj);
        let n = self.rem_count();
        if self.rem_buf[n - 1] == obj {
            return;
        }
        if n == self.rem_buf.len() {
            self.rem_buf.resize(2 * n, 0);
            self.rem_end = self.rem_buf.as_ptr() as Word + (self.rem_buf.len() as Word) * 8;
        }
        self.rem_buf[n] = obj;
        self.rem_ptr = self.rem_buf.as_ptr() as Word + ((n + 1) as Word) * 8;
    }

    /// Write barrier helper for an already-written pointer field `v` inside `obj`.
    #[inline(always)]
    pub fn maybe_remember(&mut self, obj: Word, v: Word) {
        let obj = heap::untag(obj);
        if obj.wrapping_sub(self.nursery_lo) >= self.nursery_len
            && v.wrapping_sub(self.nursery_lo) < self.nursery_len
        {
            self.remember(obj);
        }
    }

    /// Writes pointer field `i` of object `obj`, which may be an old object (a mutation, not
    /// the initialisation of a new object): the write barrier remembers it when `v` is young.
    pub fn heap_write(&mut self, obj: Word, i: usize, v: Word) {
        let obj = heap::untag(obj);
        // SAFETY: callers pass live objects and a field index within them.
        unsafe { *((obj as *mut Word).add(i)) = v };
        if obj.wrapping_sub(self.nursery_lo) >= self.nursery_len
            && v.wrapping_sub(self.nursery_lo) < self.nursery_len
        {
            self.remember(obj);
        }
    }

    /// Atomically writes pointer field `i` of `obj` with Release ordering and runs the write barrier.
    #[inline(always)]
    pub fn heap_write_release(&mut self, obj: Word, i: usize, v: Word) {
        let obj = heap::untag(obj);
        // SAFETY: callers pass live 8-byte aligned heap objects and a valid field index.
        unsafe {
            let slot = &*((obj as *const std::sync::atomic::AtomicU64).add(i));
            slot.store(v, std::sync::atomic::Ordering::Release);
        }
        if obj.wrapping_sub(self.nursery_lo) >= self.nursery_len
            && v.wrapping_sub(self.nursery_lo) < self.nursery_len
        {
            self.remember(obj);
        }
    }

    /// Writes a heap word at an address.
    pub fn heap_set(&mut self, p: Word, v: Word) {
        // SAFETY: callers pass addresses of objects in the current heap space.
        unsafe { *(heap::untag(p) as *mut Word) = v }
    }

    /// Reads word `i` of the object at `p` (word 0 is its header).
    pub fn heap_get(&self, p: Word, i: usize) -> Word {
        // SAFETY: callers pass addresses of objects in the current heap space.
        unsafe { *((heap::untag(p) as *const Word).add(i)) }
    }

    /// Atomically reads word `i` of the object at `p` with Acquire ordering.
    #[inline(always)]
    pub fn heap_get_acquire(&self, p: Word, i: usize) -> Word {
        // SAFETY: callers pass live 8-byte aligned heap objects and a valid field index.
        unsafe {
            let slot = &*((heap::untag(p) as *const std::sync::atomic::AtomicU64).add(i));
            slot.load(std::sync::atomic::Ordering::Acquire)
        }
    }

    /// Reads a stack word at an address.
    pub fn stack_load(&self, a: Word) -> Word {
        // SAFETY: the addresses come from the stack walk and the frame layout.
        unsafe { *(a as *const Word) }
    }

    /// Writes a stack word at an address.
    pub fn stack_store(&mut self, a: Word, v: Word) {
        // SAFETY: as for `stack_load`.
        unsafe { *(a as *mut Word) = v }
    }

    /// An exception value for a failure the runtime reports (a constructor with the message).
    /// It is the library's own value: `NonTermination` for a computation that depends on itself, and
    /// otherwise an `ErrorCall` with the message, as a `SomeException`.
    pub fn error_value(&mut self, msg: &str) -> Word {
        if msg == "<<loop>>" {
            if let Some(g) = self.rts_global("GHC.Internal.Control.Exception.Base.nonTerminationException") {
                if let Some(v) = self.force(g) {
                    return v;
                }
            }
        }
        if self.rts_global("GHC.Internal.Exception.errorCallException").is_some() {
            // The text is built first: the function is read after the allocation (which may collect).
            let text = prims::string_list(self, msg);
            let f = self.rts_global("GHC.Internal.Exception.errorCallException").unwrap_or(0);
            if let Some(v) = self.apply_nested(f, &[text]) {
                return v;
            }
        }
        // A program without the library: a bare constructor.
        self.exc = 0;
        self.prim_failed = false;
        let p = self.alloc(2);
        let id = self.lookup_con_id("GHC.Internal.Exception.ErrorCall").unwrap_or(0);
        self.heap_set(p, heap::header(kind::CON, 0, id));
        heap::tag_ptr(p, 1)
    }

    /// Whether the program has foreign exports (they are in the runtime's table of globals).
    pub fn has_foreign_exports(&self) -> bool {
        let (ptr, count) = self.rts_raw;
        let base = ptr as *const u8;
        (0..count).any(|i| {
            // SAFETY: `rts_raw` points to immutable `.rodata` entries emitted by codegen.
            let [off, len, _] = unsafe { *ptr.add(i) };
            let name = unsafe { std::slice::from_raw_parts(base.add(off as usize), len as usize) };
            std::str::from_utf8(name).is_ok_and(|n| crate::core::foreign_export(n).is_some())
        })
    }

    /// A binding the runtime uses, if the program has it.
    pub fn rts_global(&self, name: &str) -> Option<Word> {
        let (ptr, count) = self.rts_raw;
        if ptr.is_null() || count == 0 {
            return None;
        }
        let base = ptr as *const u8;
        let target = name.as_bytes();
        for i in 0..count {
            // SAFETY: `rts_raw` points to immutable `.rodata` entries emitted by codegen.
            let [off, len, idx] = unsafe { *ptr.add(i) };
            if len as usize == target.len() {
                let bytes = unsafe { std::slice::from_raw_parts(base.add(off as usize), len as usize) };
                if bytes == target {
                    // SAFETY: `self.globals` has `self.prog.nglobals` slots initialized in `entry::run`.
                    return Some(unsafe { *self.globals.add(idx as usize) });
                }
            }
        }
        None
    }

    /// The name of the constructor of an evaluated object.
    pub fn con_name(&self, p: Word) -> &str {
        let id = heap::aux_of(self.heap_get(p, 0)) as usize;
        self.prog.con_name(id)
    }

    /// Whether a scrutinee (evaluated) matches a literal pattern given as text, by kind.
    pub fn literal_matches(&self, scrut: Word, text: &str, lit_kind: u64) -> bool {
        let h = self.heap_get(scrut, 0);
        match (lit_kind, heap::kind_of(h)) {
            (0, kind::INT) => text.parse::<i64>().ok() == Some(self.heap_get(scrut, 1) as i64),
            (1, kind::CHAR) => text.parse::<u32>().ok() == Some(self.heap_get(scrut, 1) as u32),
            (3, kind::DOUBLE) => text.parse::<u64>().ok() == Some(self.heap_get(scrut, 1)),
            _ => false,
        }
    }

    /// Allocates `words` words (header included), collecting when the heap is full. The caller
    /// keeps the stack state (`sp`, `top`) current, and the record's arguments are roots.
    /// Makes room for `words` more words in one collection at most, so that a run of allocations
    /// that follows cannot collect and move the objects already built in it.
    pub fn reserve(&mut self, words: usize) {
        let bytes = (words as Word) * 8;
        if self.hp + bytes > self.hplim {
            self.collect(words);
        }
        self.resv = self.hp + bytes;
    }

    /// `reserve` for one object of `words` words (header included) allocated with
    /// `alloc_object`, and `extra` more words of other objects allocated after it.
    pub fn reserve_object(&mut self, words: usize, extra: usize) {
        self.reserve(if words > heap::LARGE_WORDS { extra } else { words + extra });
    }

    /// Allocates one object of `words` words (header included). A large one gets blocks of its
    /// own in the old generation (it is never copied, and only a major collection frees it). It
    /// is remembered, as an old object that may be filled with young ones. It does not use up
    /// the room `reserve` made, but counts against the nursery's, so that a program allocating
    /// many soon collects (and the old generation's growth soon makes that a major one).
    pub fn alloc_object(&mut self, words: usize, may_hold_young: bool) -> Word {
        if words <= heap::LARGE_WORDS {
            return self.alloc(words);
        }
        if smp::is_active() {
            return smp::alloc_large(self, words, may_hold_young);
        }
        let p = self.heap.alloc_large(words, 0);
        if may_hold_young {
            self.remember(p);
        }
        if alloc_census::on() {
            self.new_large.push(p);
        }
        let floor = self.resv.max(self.hp).min(self.hplim);
        self.hplim = self.hplim.saturating_sub((words as Word) * 8).max(floor);
        p
    }

    pub fn alloc(&mut self, words: usize) -> Word {
        let bytes = (words.max(2) as Word) * 8;
        if self.hp + bytes > self.hplim {
            self.collect(words);
        }
        let p = self.hp;
        self.hp += bytes;
        p
    }

    /// Allocates a byte array of `n` bytes that never moves, its data aligned to `align`
    /// (zeroed), reporting itself pinned or not (`pinned`); a collection is due when many such
    /// bytes were allocated since the last.
    pub fn alloc_pinned_bytes(&mut self, n: usize, align: usize, pinned: bool) -> Word {
        if smp::is_active() {
            return smp::alloc_pinned_bytes(self, n, align, pinned);
        }
        let budget = (self.heap.old_target * 8).max(64 << 20);
        if self.heap.pinned_since_gc > budget {
            self.collect(0);
        }
        let words = n.div_ceil(8);
        if alloc_census::on() {
            alloc_census::pinned(n);
        }
        heap::tag_ptr(
            self.heap
                .alloc_pinned_uninit(1 + words, align, heap::header(kind::BYTES, words as u32, n as u32), pinned),
            1,
        )
    }

    /// Collects the heap, with every root the machine holds.
    pub fn collect(&mut self, need: usize) {
        if smp::is_active() {
            smp::collect(self, need);
            return;
        }
        // Soft-start fast path: when the default nursery started capped at ~128 KB on 4 KB pages
        // and the program allocates past that without needing a real GC, jump `hp` directly to
        // `nursery + 2 MB` (already `MADV_HUGEPAGE`-advised) and restore the full default nursery
        // budget. All earlier objects in `[nursery, nursery + 144 KB)` remain valid `space::NURSERY`
        // objects evacuated on the first real collection, avoiding premature minor GCs and
        // premature old-gen promotion.
        let generational = self.heap.generational;
        let budget = (self.heap.old_target * 8).max(64 << 20);
        if self.heap.nursery_soft_start
            && generational
            && !self.force_major
            && !self.heap.nepotism_major
            && self.heap.pinned_since_gc <= budget
            && self.heap.old_words() + self.heap.surv_used < self.heap.old_target
        {
            let chunk_words = heap::CHUNK_BYTES / 8;
            let usual = NURSERY_WORDS.max(4 * self.prog.nglobals + (1 << 14));
            let jump_hp = self.heap.nursery + (chunk_words as Word) * 8;
            if self.hp <= jump_hp && chunk_words + usual <= self.heap.nursery_max && need <= usual {
                self.heap.nursery_soft_start = false;
                self.heap.nursery_words = usual;
                self.heap.nursery_tail_trim = self.heap.nursery + (usual as Word) * 8;
                self.hp = jump_hp;
                self.hplim = self.hp + (usual as Word) * 8;
                self.resv = 0;
                return;
            }
        }
        if !self.selectors_loaded {
            self.selectors_loaded = true;
            let (raw, count) = self.selectors_raw;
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
                self.selectors = gc::SelectorTable::new(&entries);
            }
        }
        let used = ((self.hp - self.heap.nursery) / 8) as usize;
        // A major collection when the old generation may outgrow its target with this one's
        // promotions, when much was pinned (only a major collection frees pinned objects), and
        // for a request larger than the nursery (which empties the survivors too, so that the
        // young generation can be resized below).
        let major = !generational
            || std::mem::take(&mut self.force_major)
            || self.heap.nepotism_major
            || self.heap.pinned_since_gc > budget
            || need > self.heap.nursery_max / 2
            || self.heap.old_words() + self.heap.surv_used >= self.heap.old_target;
        // A major collection keeps a collectable global only while code that can run lists it
        // (`caf`): their slots are not roots, and the code addresses that can run are gathered.
        let cafs = major && self.cafs.on;
        let mut codes: Vec<Word> = Vec::new();
        // Roots: the globals, the record's arguments and registers, the exception, the stable
        // pointers, and the stack (walked from sp, last).
        // The buffer is kept between collections: a deep stack gives millions of roots.
        let mut locs = std::mem::take(&mut self.root_buf);
        locs.clear();
        // Global closures are allocated directly in the old generation (at startup in `entry::run`
        // and on CAF reset in `caf::reset_dead`), and updating a CAF thunk triggers the write
        // barrier, so global slots never point to young objects and only major collections need
        // to scan them.
        if major {
            for i in 0..self.prog.nglobals {
                if cafs && self.cafs.is_collectable(i) {
                    continue;
                }
                // SAFETY: the globals table has one slot per global, allocated with the machine.
                locs.push(unsafe { self.globals.add(i) });
            }
        }
        if cafs {
            codes.push(self.resume);
            codes.extend_from_slice(&self.resume_stack);
        }
        for a in self.args.iter_mut() {
            locs.push(a as *mut Word);
        }
        for saved in self.saved_args.iter_mut() {
            for a in saved.iter_mut() {
                locs.push(a as *mut Word);
            }
        }
        locs.push(&mut self.r1 as *mut Word);
        locs.push(&mut self.exc as *mut Word);
        for s in self.stable.iter_mut() {
            locs.push(s as *mut Word);
        }
        for (obj, sn) in self.stable_names.iter_mut() {
            locs.push(obj as *mut Word);
            locs.push(sn as *mut Word);
        }
        for (t, v) in self.stm_log.iter_mut() {
            locs.push(t as *mut Word);
            locs.push(v as *mut Word);
        }
        self.conc.roots(&mut locs, cafs.then_some(&mut codes));
        if let Some(named) = self.named.as_mut() {
            for v in named.values_mut() {
                locs.push(v as *mut Word);
            }
        }
        // In a generational heap, the frames below the barrier (`clean_slot`) are not walked.
        // After the collection, the barrier moves up to the first of the places the walk found
        // below which every slot it walked refers to an old object.
        let (old_slot, old_ret) = (self.clean_slot, self.clean_ret);
        let mut split = Split { depth: CLEAN_DEPTH, last: 0, places: Vec::new() };
        let stack_start = locs.len();
        stack_walk(self.sp, self.top, &mut locs, old_slot, (0, 0), generational.then_some(&mut split), cafs.then_some(&mut codes));
        let stack_end = locs.len();
        let new_slot;
        // A shallow stack gets no barrier: walking it costs little.
        if old_slot == 0 && stack_end - stack_start < CLEAN_MIN_SLOTS {
            split.places.clear();
        }
        // The slots from here to the stack's end are the ones below the shallowest place.
        let below = split.places.first().map_or(stack_end, |&(_, at)| at);
        // The collector updates the root locations in place.
        let roots = &locs[..];
        if alloc_census::on() {
            // The nursery holds every small object allocated since the last collection.
            alloc_census::tally(self, self.heap.nursery, self.hp);
            for p in std::mem::take(&mut self.new_large) {
                let total = heap::total_words(self.heap_get(p, 0)) as Word;
                alloc_census::tally(self, p, p + 8 * total);
            }
        }
        let cur = self.heap.surv_cur;
        let to_surv = (self.heap.surv_base(1 - cur), self.heap.nursery_max);
        let mut still_young = std::mem::take(&mut self.still_young_buf);
        still_young.clear();
        if !major {
            // The mutator is stopped and the buffer is rebuilt only after collection returns.
            let rem_end = self.rem_count();
            let rem_len = if rem_end > 33 {
                let s = &mut self.rem_buf[1..rem_end];
                s.sort_unstable();
                let mut w = 1usize;
                for r in 1..s.len() {
                    if s[r] != s[w - 1] {
                        s[w] = s[r];
                        w += 1;
                    }
                }
                w
            } else {
                rem_end - 1
            };
            let remembered = &self.rem_buf[1..1 + rem_len];
            // SAFETY: roots are live, writable slots outside the heap. The write barrier
            // recorded live old objects in the remembered set, and the mutator is stopped.
            let surv = unsafe {
                gc::collect_minor(&mut self.heap, used, roots, remembered, &mut still_young, &self.selectors)
            };
            self.heap.surv_cur = 1 - cur;
            self.heap.surv_used = surv;
            let floor = NURSERY_MIN_WORDS.max(4 * self.prog.nglobals + (1 << 14));
            if self.heap.nursery_soft_start {
                self.heap.nursery_soft_start = false;
                let usual = NURSERY_WORDS.max(4 * self.prog.nglobals + (1 << 14));
                self.heap.nursery_words = usual.min(self.heap.nursery_max);
            } else {
                self.heap.adjust_nursery(surv, floor);
            }
            // The young objects are the survivors now (the nursery is empty): the slots
            // from `first` to the stack's end (deepest last) refer to none of them. Only
            // the slots below the shallowest place are looked at.
            let (lo, bytes) = (to_surv.0, (to_surv.1 as Word) * 8);
            let mut first = stack_end;
            // SAFETY: each location is a live slot the collector was given.
            while first > below && unsafe { *locs[first - 1] }.wrapping_sub(lo) >= bytes {
                first -= 1;
            }
            new_slot = split.places.iter().find(|&&(_, at)| at >= first).map_or(0, |&(slot, _)| slot);
        } else {
            // A major collection walks the whole stack, the frames below the barrier too.
            if old_slot != 0 {
                stack_walk(old_slot, 0, &mut locs, 0, (old_slot, old_ret), None, cafs.then_some(&mut codes));
            }
            let caf = cafs.then(|| gc::CafRun { cafs: &mut self.cafs, globals: self.globals, codes: std::mem::take(&mut codes) });
            // SAFETY: the mutator is stopped and all root locations are live, writable slots
            // outside the heap for the duration of the collection.
            unsafe { gc::collect_with_selectors(&mut self.heap, &locs, need, used, &self.selectors, caf) };
            if let Some(t) = self.cafs.trace.as_ref() {
                for &(g, code) in t {
                    eprintln!("caf keep {} via {} ({code:#x})", self.body_name(self.cafs.global_code(g)), self.body_name(code));
                }
            }
            if self.heap.nursery_soft_start {
                self.heap.nursery_soft_start = false;
                let usual = NURSERY_WORDS.max(4 * self.prog.nglobals + (1 << 14));
                self.heap.nursery_words = usual.min(self.heap.nursery_max);
            }
            self.heap.surv_used = 0;
            still_young.clear();
            // Every object is old now.
            new_slot = split.places.first().map_or(0, |&(slot, _)| slot);
        }
        // Bulk-rebuild the remembered set from `still_young` (entry 0 is the sentinel 0),
        // skipping adjacent duplicates as `remember` does, without per-entry pointer arithmetic.
        let need_rem = 1 + still_young.len();
        if need_rem > self.rem_buf.len() {
            self.rem_buf.resize(need_rem.next_power_of_two(), 0);
            self.rem_end = self.rem_buf.as_ptr() as Word + (self.rem_buf.len() as Word) * 8;
        }
        let mut rem_n = 1usize;
        let mut prev: Word = 0;
        for &obj in &still_young {
            if obj != prev {
                self.rem_buf[rem_n] = obj;
                rem_n += 1;
                prev = obj;
            }
        }
        self.rem_ptr = self.rem_buf.as_mut_ptr() as Word + (rem_n as Word) * 8;
        if still_young.capacity() > 4 * still_young.len().max(1 << 14) {
            still_young.shrink_to(2 * still_young.len());
        }
        self.still_young_buf = still_young;
        if generational {
            // The nursery is empty now: resized (survivors are promoted first) for a request
            // larger than it, and back to its usual size once such an object has been promoted.
            let len = self.heap.nursery_max;
            let usual = NURSERY_WORDS.max(4 * self.prog.nglobals + (1 << 14));
            let usual_max = usual.max(NURSERY_MAX_WORDS);
            if (need > len / 2 || (len > usual_max && need <= usual / 2)) && self.heap.surv_used == 0 {
                if need > len / 2 {
                    let want = (2 * need).next_power_of_two();
                    self.heap.set_nursery(want, want);
                } else {
                    self.heap.set_nursery(usual, usual_max);
                }
            }
        } else {
            // The allocation area is twice the live data, as the semispaces were.
            let want = (2 * self.heap.last_live).max(self.heap.min_old).max(2 * need);
            if want > self.heap.nursery_max {
                self.heap.set_nursery(want, want);
            }
            self.heap.nursery_words = self.heap.nursery_max;
        }
        // Given back once the stack is much shallower than at its deepest.
        if locs.capacity() > 4 * locs.len().max(1 << 16) {
            locs.shrink_to(2 * locs.len());
        }
        self.root_buf = locs;
        if new_slot != 0 {
            // The barrier moves up: every slot below the new place refers to an old object.
            self.disarm_clean();
            // SAFETY: a return-address slot of this stack, found by the walk.
            unsafe {
                let s = new_slot as *mut Word;
                self.clean_ret = *s;
                *s = hsc_clean_ret as usize as Word;
            }
            self.clean_slot = new_slot;
        }
        if 2 * need > self.heap.nursery_words {
            self.heap.nursery_words = (2 * need).next_power_of_two().min(self.heap.nursery_max);
        }
        self.hp = self.heap.nursery;
        self.hplim = self.hp + (self.heap.nursery_words as Word) * 8;
        self.resv = 0;
        if generational {
            self.nursery_lo = self.hp;
            self.nursery_len = (self.heap.young_words as Word) * 8;
        }
        if std::env::var_os("HSC_GC_CENSUS").is_some() {
            self.census();
        }
        assert!(self.hp + (need as Word) * 8 <= self.hplim, "heap exhausted");
    }

    /// HSC_GC_CENSUS: the live objects by kind, and the functions, thunks and constructors by
    /// code or name (printed after each collection, for finding space leaks).
    fn census(&self) {
        let mut kinds: std::collections::HashMap<u8, (usize, usize)> = std::collections::HashMap::new();
        let mut codes: std::collections::HashMap<String, (usize, usize)> = std::collections::HashMap::new();
        self.heap.for_each_old(|p, h| {
            let total = heap::total_words(h);
            let e = kinds.entry(heap::kind_of(h)).or_default();
            e.0 += 1;
            e.1 += total;
            let key = match heap::kind_of(h) {
                kind::FUN | kind::THUNK => format!("{} {}", if heap::kind_of(h) == kind::FUN { "fun" } else { "thunk" }, self.body_name(self.heap_get(p, 1))),
                kind::CON => format!("con {}", self.con_name(p)),
                kind::PAP => format!("pap of {} args", heap::size_of(h).saturating_sub(1)),
                _ => String::new(),
            };
            if !key.is_empty() {
                let c = codes.entry(key).or_default();
                c.0 += 1;
                c.1 += total;
            }
        });
        // HSC_GC_RETAINER=<name>: the chain of objects that retain one object of that name.
        if let Some(want) = std::env::var_os("HSC_GC_RETAINER").map(|v| v.to_string_lossy().into_owned()) {
            let name_of = |p: Word| -> String {
                let h = self.heap_get(p, 0);
                match heap::kind_of(h) {
                    kind::FUN | kind::THUNK => format!("{} {}", if heap::kind_of(h) == kind::FUN { "fun" } else { "thunk" }, self.body_name(self.heap_get(p, 1))),
                    kind::CON => format!("con {}", self.con_name(p)),
                    k => format!("kind {k}"),
                }
            };
            let mut parent: std::collections::HashMap<Word, Word> = std::collections::HashMap::new();
            let mut target = None;
            self.heap.for_each_old(|p, h| {
                let (first, count) = heap::pointer_fields(h);
                for f in first..first + count {
                    let v = heap::untag(self.heap_get(p, f));
                    if self.heap.contains(v) {
                        parent.entry(v).or_insert(p);
                    }
                }
                if target.is_none() && name_of(p).contains(&want) {
                    target = Some(p);
                }
            });
            let mut cur = target;
            let mut seen = std::collections::HashSet::new();
            let mut chain = Vec::new();
            while let Some(c) = cur {
                if !seen.insert(c) {
                    chain.push(format!("(cycle back to {})", name_of(c)));
                    break;
                }
                chain.push(name_of(c));
                cur = parent.get(&c).copied();
            }
            eprintln!("  retainer chain of {} objects; its first 12 and last 25:", chain.len());
            for c in chain.iter().take(12) {
                eprintln!("  retained by: {c}");
            }
            eprintln!("  ...");
            for c in chain.iter().skip(chain.len().saturating_sub(25)) {
                eprintln!("  retained by: {c}");
            }
        }
        let mut ks: Vec<_> = kinds.into_iter().collect();
        ks.sort_by_key(|(_, (_, w))| std::cmp::Reverse(*w));
        for (k, (n, w)) in ks {
            eprintln!("  kind {k}: {n} objects, {w} words");
        }
        let mut cs: Vec<_> = codes.into_iter().collect();
        cs.sort_by_key(|(_, (_, w))| std::cmp::Reverse(*w));
        for (c, (n, w)) in cs.into_iter().take(20) {
            eprintln!("  {c}: {n} objects, {w} words");
        }
        let stack_top = self.stack.as_ptr() as Word + (self.stack.len() as Word) * 8;
        eprintln!("  stack: {} words", stack_top.saturating_sub(self.sp) / 8);
        // The frames on the stack, by kind and body.
        let mut frames: std::collections::HashMap<String, usize> = std::collections::HashMap::new();
        let mut p = self.sp + 8 * crate::native::codegen::frame::words(self.top);
        loop {
            let ret = self.ret_at(p);
            if ret == 0 {
                break;
            }
            let fkind = frame_word(ret, 16);
            let size = crate::native::codegen::frame::words(frame_word(ret, 8));
            p += 8;
            use crate::native::codegen::frame;
            let what = match fkind {
                frame::BODY | frame::BODY_MAP | frame::BODY_MAP256 => {
                    p += 8 * size;
                    "body"
                }
                frame::UPDATE => {
                    let t = unsafe { *(p as *const Word) };
                    p += 8;
                    let h = unsafe { *(t as *const Word) };
                    let name = if heap::kind_of(h) == kind::THUNK {
                        self.body_name(unsafe { *((t + 8) as *const Word) })
                    } else {
                        format!("kind {}", heap::kind_of(h))
                    };
                    *frames.entry(format!("update of {name}")).or_default() += 1;
                    continue;
                }
                frame::CATCH | frame::MASK => {
                    p += 8;
                    "catch/mask"
                }
                frame::APPLY => {
                    let n = unsafe { *(p as *const Word) };
                    p += 8 * (1 + n);
                    "apply"
                }
                _ => break,
            };
            *frames.entry(format!("{what} {}", self.body_name(ret))).or_default() += 1;
        }
        let mut fs: Vec<_> = frames.into_iter().collect();
        fs.sort_by_key(|(_, n)| std::cmp::Reverse(*n));
        for (f, n) in fs.into_iter().take(12) {
            eprintln!("  frame {f}: {n}");
        }
    }

    /// The bodies of the frames on the stack, innermost first (for diagnostics).
    pub fn stack_bodies(&self) -> Vec<String> {
        let mut out = Vec::new();
        let mut p = self.sp + 8 * crate::native::codegen::frame::words(self.top);
        for _ in 0..64 {
            let ret = self.ret_at(p);
            if ret == 0 {
                break;
            }
            out.push(self.body_name(ret));
            let fkind = frame_word(ret, 16);
            let size = crate::native::codegen::frame::words(frame_word(ret, 8));
            p += 8;
            match fkind {
                crate::native::codegen::frame::BODY
                | crate::native::codegen::frame::BODY_MAP
                | crate::native::codegen::frame::BODY_MAP256 => p += 8 * size,
                crate::native::codegen::frame::UPDATE => p += 8,
                crate::native::codegen::frame::CATCH | crate::native::codegen::frame::MASK => p += 8,
                crate::native::codegen::frame::APPLY => {
                    let n = unsafe { *(p as *const Word) };
                    p += 8 * (1 + n);
                }
                _ => break,
            }
        }
        out
    }
}

/// The pointer slots of the Haskell stack: the innermost `top` words, then every frame above
/// A word of a return address's frame metadata, `back` bytes before it (the kind at 16, the size at
/// 8, a liveness mask at 24..48). Code labels are not 8-byte aligned, so the read is unaligned.
pub(crate) fn frame_word(ret: Word, back: Word) -> Word {
    // SAFETY: every return address on the stack is preceded by its frame's metadata words.
    unsafe { ((ret - back) as *const Word).read_unaligned() }
}

/// the return addresses (see `native::codegen::frame`). A stop frame links to the outer stack.
pub fn stack_roots(sp: Word, top: Word, out: &mut Vec<*mut Word>) {
    stack_walk(sp, top, out, 0, (0, 0), None, None);
}

/// As `stack_roots`, also pushing every frame's return address to `codes`.
pub fn stack_roots_codes(sp: Word, top: Word, out: &mut Vec<*mut Word>, codes: Option<&mut Vec<Word>>) {
    stack_walk(sp, top, out, 0, (0, 0), None, codes);
}

/// Words of the stack, at least, above the clean-stack barrier and between its places, and that
/// it moves down by when a return reaches it: moving it far, not by a frame, keeps returns
/// through it rare (one frame at a time, a stack popped and pushed again between collections
/// made the program slower).
const CLEAN_DEPTH: Word = 512;

/// Pointer slots, at least, that the walk of a stack with no barrier finds for one to be put on
/// it: on a shallower stack the walk costs little, and the barrier's work would not pay.
const CLEAN_MIN_SLOTS: usize = 1024;

/// Places for the clean-stack barrier, found by `stack_walk`, shallowest first: return-address
/// slots whose frame above is a body's frame with pointer words, `depth` words or more apart
/// (the first `depth` words or more down; `last`: the depth of the last), each with the index in
/// the walk's output of the first pointer slot below it.
struct Split {
    depth: Word,
    last: Word,
    places: Vec<(Word, usize)>,
}

// The clean-stack barrier: `Machine::collect` puts `hsc_clean_ret` in place of the return address
// at `clean_slot` (saved in `clean_ret`). The frames below that slot refer to old objects only
// and stay so until control returns to them, as a frame's words are written only by its own
// body. The return comes here (with rbp at the slot): the return address goes back, and the
// barrier moves down `CLEAN_DEPTH` words or more, to below a body's own frame (not a nested
// case's, of no pointer words: a body writes its frame while those are pushed); at a stop
// frame or the end of the stack it goes. Every register is kept (the flags
// are not). Its kind word is 0, which no frame has: every stack walker must take the barrier
// away first (or stop at it), as they all do.
std::arch::global_asm!(
    ".text",
    ".p2align 4",
    ".quad 0, 0",
    ".globl hsc_clean_ret",
    "hsc_clean_ret:",
    "push rax",
    "push rcx",
    "push rdx",
    "mov rax, [rbx + {ret}]",
    "mov [rbp], rax",
    "mov rcx, rbp",
    // rcx: a return-address slot, rax: its return address.
    ".Lclean_frame:",
    "mov rdx, [rax - 16]",
    "cmp rdx, 1",
    "je .Lclean_body",
    "cmp rdx, 7",
    "je .Lclean_body",
    "cmp rdx, 8",
    "je .Lclean_body",
    "cmp rdx, 4",
    "je .Lclean_apply",
    "cmp rdx, 2",
    "je .Lclean_word",
    "cmp rdx, 3",
    "je .Lclean_word",
    "cmp rdx, 6",
    "je .Lclean_word",
    "jmp .Lclean_off",
    ".Lclean_word:",
    "add rcx, 16",
    "jmp .Lclean_next",
    ".Lclean_apply:",
    "mov rdx, [rcx + 8]",
    "lea rcx, [rcx + 8*rdx + 16]",
    ".Lclean_next:",
    "mov rax, [rcx]",
    "test rax, rax",
    "jz .Lclean_off",
    "jmp .Lclean_frame",
    ".Lclean_body:",
    "mov rdx, [rax - 8]",
    "mov eax, edx",
    "shr rdx, 32",
    // A frame with pointer words (words > raw): the body's own; one of raw words only is a
    // nested case's, above its body's frame.
    "cmp rax, rdx",
    "lea rcx, [rcx + 8*rax + 8]",
    "jbe .Lclean_next",
    // At least `CLEAN_DEPTH` words down (so that returns rarely come here).
    "mov rdx, rcx",
    "sub rdx, rbp",
    "cmp rdx, {chunk}",
    "jb .Lclean_next",
    "mov rax, [rcx]",
    "test rax, rax",
    "jz .Lclean_off",
    "mov [rbx + {ret}], rax",
    "lea rax, [rip + hsc_clean_ret]",
    "mov [rcx], rax",
    "mov [rbx + {slot}], rcx",
    "jmp .Lclean_done",
    ".Lclean_off:",
    "mov qword ptr [rbx + {slot}], 0",
    ".Lclean_done:",
    "pop rdx",
    "pop rcx",
    "pop rax",
    "jmp [rbp]",
    slot = const std::mem::offset_of!(Machine, clean_slot),
    ret = const std::mem::offset_of!(Machine, clean_ret),
    chunk = const 8 * CLEAN_DEPTH,
);

extern "C" {
    fn hsc_clean_ret();
}

impl Machine {
    /// Takes the clean-stack barrier away (its slot gets its return address back): the next
    /// collection walks the whole stack. For what walks or unwinds the stack, and before the
    /// running thread's stack is put aside.
    pub fn disarm_clean(&mut self) {
        if self.clean_slot != 0 {
            // SAFETY: the slot is a return-address slot of the running thread's stack.
            unsafe { *(self.clean_slot as *mut Word) = self.clean_ret };
            self.clean_slot = 0;
        }
    }

    /// The return address at stack slot `p`, the barrier's replaced one at its slot.
    fn ret_at(&self, p: Word) -> Word {
        if p == self.clean_slot && p != 0 {
            return self.clean_ret;
        }
        // SAFETY: the caller walks this machine's stack.
        unsafe { *(p as *const Word) }
    }
}

/// As `stack_roots`, stopping at the return-address slot `stop` (when not 0), and with the return
/// address `real.1` in place of the one at slot `real.0`. With `split`, places for the barrier are
/// looked for.
fn stack_walk(
    sp: Word, top: Word, out: &mut Vec<*mut Word>, stop: Word, real: (Word, Word), mut split: Option<&mut Split>,
    mut codes: Option<&mut Vec<Word>>,
) {
    use crate::native::codegen::frame;
    let mut p = sp;
    let mut top = top;
    // The words walked, and whether the last frame was a body's frame with pointer words.
    let mut depth: Word = 0;
    let mut sized = false;
    // The last frames walked (return address, kind, size, position), for a report of where a
    // frame went wrong: a ring of a few, since stacks can be millions of frames deep.
    const TRAIL: usize = 32;
    let mut trail = [(0 as Word, 0 as Word, 0 as Word, 0 as Word); TRAIL];
    let mut walked = 0usize;
    let first_top = top;
    loop {
        // The raw words at the low end of the top region are not pointers.
        for i in 0..frame::words(top) {
            if i >= frame::raw(top) {
                out.push(p as *mut Word);
            }
            p += 8;
        }
        depth += frame::words(top);
        if p == stop {
            break;
        }
        let ret = if p == real.0 { real.1 } else { unsafe { *(p as *const Word) } };
        if ret == 0 {
            break;
        }
        if let Some(c) = codes.as_deref_mut() {
            c.push(ret);
        }
        if let Some(s) = split.as_deref_mut() {
            if sized && depth >= s.last + s.depth {
                s.places.push((p, out.len()));
                s.last = depth;
            }
        }
        let fkind = frame_word(ret, 16);
        let size = frame_word(ret, 8);
        if !(1..=8).contains(&fkind) {
            eprintln!("hsc: bad frame at {p:#x} (sp {sp:#x}, top {first_top}): word {ret:#x} (stack_roots is at {:#x}); the last frames before it, innermost first:", stack_roots as usize);
            for i in walked.saturating_sub(TRAIL)..walked {
                let (r, k, n, at) = trail[i % TRAIL];
                eprintln!("  ret {r:#x} kind {k} size {n} at {at:#x}");
            }
        }
        trail[walked % TRAIL] = (ret, fkind, size, p);
        walked += 1;
        let at = p;
        p += 8;
        top = 0;
        sized = matches!(fkind, frame::BODY | frame::BODY_MAP | frame::BODY_MAP256)
            && frame::words(size) > frame::raw(size);
        match fkind {
            frame::STOP => {
                let outer_sp = unsafe { *(p as *const Word) };
                let outer_top = unsafe { *((p + 8) as *const Word) };
                if outer_sp == 0 {
                    break;
                }
                p = outer_sp;
                top = outer_top;
            }
            frame::BODY => {
                for i in frame::raw(size)..frame::words(size) {
                    out.push((p + 8 * i) as *mut Word);
                }
                p += 8 * frame::words(size);
            }
            frame::BODY_MAP => {
                let mut mask = frame_word(ret, 24);
                while mask != 0 {
                    let i = mask.trailing_zeros() as u64;
                    out.push((p + 8 * i) as *mut Word);
                    mask &= mask - 1;
                }
                p += 8 * frame::words(size);
            }
            frame::BODY_MAP256 => {
                let raw = frame::raw(size);
                let words = frame::words(size);
                let nwords = ((words.saturating_sub(raw) + 63) / 64).min(4);
                for w in 0..nwords {
                    let mut mask = frame_word(ret, 24 + 8 * w);
                    while mask != 0 {
                        let bit = mask.trailing_zeros() as u64;
                        let idx = raw + 64 * w + bit;
                        out.push((p + 8 * idx) as *mut Word);
                        mask &= mask - 1;
                    }
                }
                p += 8 * words;
            }
            frame::UPDATE => {
                out.push(p as *mut Word);
                p += 8;
            }
            frame::MASK => {
                // The saved masking state: not a pointer.
                p += 8;
            }
            frame::CATCH => {
                // The handler; the frame above the return address is that one word.
                out.push(p as *mut Word);
                p += 8;
            }
            frame::APPLY => {
                let n = unsafe { *(p as *const Word) };
                out.push(p as *mut Word);
                for i in 0..n {
                    out.push((p + 8 + 8 * i) as *mut Word);
                }
                p += 8 * (1 + n);
            }
            other => panic!("internal: unknown frame kind {other} on the stack"),
        }
        if fkind != frame::STOP {
            depth += (p - at) / 8;
        }
    }
}

/// Makes a machine the one of the running OS thread.
pub fn set_current(m: *mut Machine) {
    CURRENT.with(|c| c.set(m as usize));
}

/// The machine of the running thread.
pub fn current() -> *mut Machine {
    CURRENT.with(|c| c.get()) as *mut Machine
}

/// HSC_ALLOC_CENSUS: every object allocated, by kind and by code or constructor, printed at exit
/// (for finding avoidable allocation). Each collection first walks the nursery, which holds
/// every small object allocated since the last one, dead or alive (an updated thunk is an `IND` of
/// the thunk's size, its code gone), and the large objects allocated since (in blocks of their
/// own). Pinned byte arrays are allocated in blocks of their own and counted apart;
/// the objects of the last nursery (after the last collection) are not counted.
mod alloc_census {
    use super::heap::{self, kind, Word};
    use super::Machine;
    use std::collections::HashMap;
    use std::sync::{Mutex, OnceLock};

    struct Census {
        /// (kind, code / constructor id / size) -> (name, objects, words)
        rows: HashMap<(u8, u64), (String, u64, u64)>,
        /// pinned byte arrays: objects, bytes
        pinned: (u64, u64),
    }

    static CENSUS: Mutex<Option<Census>> = Mutex::new(None);

    pub fn on() -> bool {
        static ON: OnceLock<bool> = OnceLock::new();
        *ON.get_or_init(|| std::env::var_os("HSC_ALLOC_CENSUS").is_some())
    }

    extern "C" {
        fn atexit(f: extern "C" fn()) -> i32;
    }

    /// The census, started (and its report registered to run at exit) on first use.
    fn census(guard: &mut Option<Census>) -> &mut Census {
        guard.get_or_insert_with(|| {
            // SAFETY: registers a plain function to run at process exit.
            unsafe { atexit(report) };
            Census { rows: HashMap::new(), pinned: (0, 0) }
        })
    }

    /// Counts the objects in `[lo, hi)`.
    pub fn tally(m: &Machine, lo: Word, hi: Word) {
        let mut guard = CENSUS.lock().unwrap();
        let c = census(&mut guard);
        let mut p = lo;
        while p < hi {
            // SAFETY: the nursery below hp is a run of whole objects.
            let h = unsafe { *(p as *const Word) };
            // A zero word is the one-word filler a shrunk array leaves behind.
            if h == 0 {
                p += 8;
                continue;
            }
            let k = heap::kind_of(h);
            let total = heap::total_words(h);
            let key = match k {
                kind::FUN | kind::THUNK => unsafe { *((p + 8) as *const Word) },
                kind::CON => heap::aux_of(h) as u64,
                // A partial application, by its function's code.
                kind::PAP => {
                    let f = heap::untag(unsafe { *((p + 8) as *const Word) });
                    let fh = unsafe { *(f as *const Word) };
                    if heap::kind_of(fh) == kind::FUN {
                        unsafe { *((f + 8) as *const Word) }
                    } else {
                        0
                    }
                }
                0 | 17..=254 => {
                    let e = c.rows.entry((0, 0)).or_insert_with(|| ("bad header: walk stopped".into(), 0, 0));
                    e.1 += 1;
                    e.2 += (hi - p) / 8;
                    break;
                }
                _ => heap::size_of(h) as u64,
            };
            let e = c.rows.entry((k, key)).or_insert_with(|| {
                let name = match k {
                    kind::FUN => format!("fun {}", m.body_name(key)),
                    kind::THUNK => format!("thunk {}", m.body_name(key)),
                    kind::CON => format!("con {}", m.prog.con_name(key as usize)),
                    kind::PAP => format!("pap of {} ({} words)", m.body_name(key), heap::size_of(h) + 1),
                    kind::IND => format!("updated thunk of {} words", key + 1),
                    _ => format!("kind {k} of {} words", key + 1),
                };
                (name, 0, 0)
            });
            e.1 += 1;
            e.2 += total as u64;
            p += 8 * total as Word;
        }
    }

    /// Counts a pinned byte array of `bytes` bytes.
    pub fn pinned(bytes: usize) {
        let mut guard = CENSUS.lock().unwrap();
        let c = census(&mut guard);
        c.pinned.0 += 1;
        c.pinned.1 += bytes as u64;
    }

    extern "C" fn report() {
        let guard = CENSUS.lock().unwrap();
        let Some(c) = guard.as_ref() else { return };
        let mut by_kind: HashMap<u8, (u64, u64)> = HashMap::new();
        for (&(k, _), &(_, n, w)) in &c.rows {
            let e = by_kind.entry(k).or_default();
            e.0 += n;
            e.1 += w;
        }
        let all: u64 = by_kind.values().map(|e| e.1).sum();
        eprintln!("allocation census: {all} words ({} MB) in the nursery, {} pinned byte arrays of {} MB", all * 8 >> 20, c.pinned.0, c.pinned.1 >> 20);
        let mut ks: Vec<_> = by_kind.into_iter().collect();
        ks.sort_by_key(|(_, (_, w))| std::cmp::Reverse(*w));
        for (k, (n, w)) in ks {
            eprintln!("  kind {k}: {n} objects, {w} words");
        }
        let mut rows: Vec<_> = c.rows.values().collect();
        rows.sort_by_key(|r| std::cmp::Reverse(r.2));
        let top = std::env::var("HSC_ALLOC_CENSUS").ok().and_then(|v| v.parse().ok()).unwrap_or(40);
        for (name, n, w) in rows.into_iter().take(top.max(1)) {
            eprintln!("  {w} words, {n} objects: {name}");
        }
        sites(top.max(1));
    }

    extern "C" {
        fn dlsym(handle: *mut std::ffi::c_void, symbol: *const std::ffi::c_char) -> *mut std::ffi::c_void;
    }

    /// The allocation sites (constructors and closures) a program compiled with HSC_ALLOC_SITES=1 counted
    /// (`hsc_site_table`, `hsc_site_counts`, from the code generator's `count_site`), most first.
    fn sites(top: usize) {
        // SAFETY: looks up the program's own exported symbols (null handle: the default scope).
        let (table, counts, upd) = unsafe {
            let find = |n: &std::ffi::CStr| dlsym(std::ptr::null_mut(), n.as_ptr()) as *const u64;
            (find(c"hsc_site_table"), find(c"hsc_site_counts"), find(c"hsc_site_upd"))
        };
        if table.is_null() || counts.is_null() || upd.is_null() {
            return;
        }
        // SAFETY: the table is `[n, (name pointer, length) * n]` and the counters `[u64; n]`.
        let mut rows: Vec<(u64, u64, String)> = unsafe {
            let n = *table as usize;
            (0..n)
                .map(|i| {
                    let name = std::slice::from_raw_parts(*table.add(1 + 2 * i) as *const u8, *table.add(2 + 2 * i) as usize);
                    (*counts.add(i), *upd.add(i), String::from_utf8_lossy(name).into_owned())
                })
                .collect()
        };
        rows.sort_by(|a, b| b.0.cmp(&a.0));
        let all: u64 = rows.iter().map(|r| r.0).sum();
        eprintln!("allocation sites: {all} objects");
        for (n, u, name) in rows.into_iter().take(top) {
            eprintln!("  {n} objects ({u} to an update frame): {name}");
        }
    }
}

fn kind_is_whnf(k: u8) -> bool {
    !matches!(k, kind::THUNK | kind::IND | kind::FORWARD)
}

pub fn is_whnf(h: Word) -> bool {
    kind_is_whnf(heap::kind_of(h))
}

#[cfg(test)]
mod nursery_soft_start_tests {
    use super::*;

    /// Builds a valid 4-byte-aligned `.rodata`-style `con_names` table containing `RTS_CONS` so
    /// `Machine::new` satisfies its debug constructor-order assertion without unaligned reads.
    fn rts_con_names_table() -> (Vec<u32>, usize) {
        let cons = crate::native::RTS_CONS;
        let header_bytes = cons.len() * 8;
        let mut words = vec![0u32; cons.len() * 2];
        let mut bytes: Vec<u8> = Vec::new();
        for (i, &name) in cons.iter().enumerate() {
            let off = (header_bytes + bytes.len()) as u32;
            let len = name.len() as u32;
            words[i * 2] = off;
            words[i * 2 + 1] = len;
            bytes.extend_from_slice(name.as_bytes());
        }
        for chunk in bytes.chunks(4) {
            let mut b = [0u8; 4];
            b[..chunk.len()].copy_from_slice(chunk);
            words.push(u32::from_ne_bytes(b));
        }
        (words, cons.len())
    }

    fn make_machine(nglobals: usize) -> (Box<Machine>, Vec<u32>) {
        let (table, ncons) = rts_con_names_table();
        let prog = Program {
            nglobals,
            con_names: table.as_ptr() as *const [u32; 2],
            con_tags: std::ptr::null(),
            ncons,
            prim_names: std::ptr::null(),
            nprims: 0,
        };
        let mut m = Machine::new(prog);
        m.global_vec = vec![0; nglobals];
        m.globals = m.global_vec.as_mut_ptr();
        m.sp -= 8;
        m.stack_store(m.sp, 0);
        (m, table)
    }

    #[test]
    fn large_nglobals_disables_nursery_soft_start_and_preserves_live_cells() {
        // Exact 2 MB boundary: 61,440 globals => floor = 262,144 words == CHUNK_BYTES / 8.
        {
            let (m_boundary, _table) = make_machine(61_440);
            assert!(
                !m_boundary.heap.nursery_soft_start,
                "soft-start must be disabled when floor == 2 MB"
            );
        }

        // 70,000 globals => floor = 296,384 words (~2.26 MB), strictly between CHUNK_BYTES (2 MB)
        // and NURSERY_WORDS (4 MB). Previously soft-start engaged and rewound `hp` back to
        // `nursery + 2 MB`, overwriting live objects allocated in `[nursery + 2 MB, nursery + floor)`.
        let (mut m, _table) = make_machine(70_000);
        assert!(
            !m.heap.nursery_soft_start,
            "soft-start must be disabled when floor >= 2 MB"
        );
        let chunk_end = m.heap.nursery + heap::CHUNK_BYTES as Word;
        assert!(m.hplim > chunk_end);

        // Advance `hp` past `nursery + 2 MB`, allocate a live INT cell there, and keep it rooted.
        m.hp = chunk_end + 64;
        let cell = m.alloc(2);
        let sentinel: Word = 0x1234_5678_9abc_def0;
        m.heap_set(cell, heap::header(kind::INT, 1, 0));
        m.heap_set(cell + 8, sentinel);
        let orig = heap::tag_ptr(cell, 1);
        m.args[0] = orig;

        // Trigger collection at `hplim`: must evacuate live cell rather than rewinding `hp` over it.
        m.hp = m.hplim;
        m.collect(16);

        let moved = m.args[0];
        assert_ne!(moved, orig, "live cell must be evacuated out of the nursery");
        assert_eq!(heap::tag_of(moved), 1);
        assert_eq!(m.heap_get(moved, 0), heap::header(kind::INT, 1, 0));
        assert_eq!(m.heap_get(moved, 1), sentinel);
    }

    #[test]
    fn small_nglobals_soft_start_jumps_forward_and_keeps_earlier_cells() {
        let (mut m, _table) = make_machine(1_000);
        assert!(
            m.heap.nursery_soft_start,
            "soft-start should stay enabled when floor < 2 MB"
        );
        let chunk_end = m.heap.nursery + heap::CHUNK_BYTES as Word;
        assert!(m.hplim < chunk_end);

        let cell = m.alloc(2);
        let sentinel: Word = 0x0fed_cba9_8765_4321;
        m.heap_set(cell, heap::header(kind::INT, 1, 0));
        m.heap_set(cell + 8, sentinel);
        m.args[0] = heap::tag_ptr(cell, 1);
        m.reserve(4);
        assert_ne!(m.resv, 0);

        // First overflow uses soft-start fast path: jumps `hp` forward to `nursery + 2 MB`
        // without collecting or overwriting `cell`, and clears `resv`.
        m.hp = m.hplim;
        let before = m.hp;
        m.collect(16);
        assert!(!m.heap.nursery_soft_start);
        assert_eq!(m.hp, chunk_end);
        assert!(m.hp >= before);
        assert_eq!(m.resv, 0);
        assert_eq!(m.heap_get(m.args[0], 1), sentinel);

        // Allocate a second live cell after the jump, then overflow again to run a real minor GC
        // and verify both pre-jump and post-jump cells evacuate cleanly.
        let cell2 = m.alloc(2);
        let sentinel2: Word = 0x1122_3344_5566_7788;
        m.heap_set(cell2, heap::header(kind::INT, 1, 0));
        m.heap_set(cell2 + 8, sentinel2);
        m.args[1] = heap::tag_ptr(cell2, 1);

        m.hp = m.hplim;
        m.collect(16);
        assert_eq!(m.hp, m.heap.nursery);
        assert_eq!(m.heap.nursery_tail_trim, 0);
        assert_eq!(m.heap_get(m.args[0], 0), heap::header(kind::INT, 1, 0));
        assert_eq!(m.heap_get(m.args[0], 1), sentinel);
        assert_eq!(m.heap_get(m.args[1], 0), heap::header(kind::INT, 1, 0));
        assert_eq!(m.heap_get(m.args[1], 1), sentinel2);
    }
}
