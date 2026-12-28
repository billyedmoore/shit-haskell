//! A lazy interpreter for resolved code (see `code`). Thunks and closures share cells;
//! frames hold the slots of one function invocation, so evaluation never looks up
//! names.

pub use hsc_rts::bigint;
pub mod code;
pub mod conc;
pub mod gc;
pub mod prims;
pub mod prims_conc;
pub mod prims_ghc;
pub mod ffi;
pub use hsc_rts::md5;

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use crate::core::{Lit, TopBind};
use bigint::BigInt;
use code::{Acc, CAlt, Code, LamInfo, ThunkInfo};

pub type Cell = Rc<RefCell<Thunk>>;

/// The slots of one function invocation (or thunk evaluation), and its captures.
pub struct Frame {
    pub slots: Vec<Cell>,
    pub free: Rc<Vec<Cell>>,
}

pub enum Thunk {
    Pending(&'static ThunkInfo, Rc<Vec<Cell>>),
    Done(Value),
    /// Not yet initialised (a recursive binding); forcing it is an infinite loop.
    Blackhole,
    /// Evaluation raised a synchronous exception; forcing it again raises the same one.
    Raise(Rc<RtError>),
    /// Under evaluation by the given thread; re-entering it from that thread is an infinite
    /// loop, while another thread waits for it.
    Busy(i64),
}

#[derive(Clone)]
pub enum Value {
    Int(i64),
    Integer(Rc<BigInt>),
    Double(f64),
    /// A character by its code point (surrogates included, as GHC's Char allows).
    Char(u32),
    Con(Rc<ConVal>),
    Fun(Rc<FunVal>),
    /// A mutable reference (`IORef`): the cell it currently holds.
    Ref(Rc<RefCell<Cell>>),
    /// An immutable boxed vector (the cells are never reassigned after construction).
    Vec(Rc<RefCell<Vec<Cell>>>),
    /// An `Addr#`: a byte buffer and an offset into it. The buffer is shared with the byte arrays
    /// it is taken from (`mutableByteArrayContents#`), so a pointer sees the array's writes.
    Addr(Rc<RefCell<Vec<u8>>>, usize),
    /// A mutable byte array (`MutableByteArray#`, and `ByteArray#` once frozen).
    Bytes(ByteArray),
    /// An `MVar`: empty, or holding a cell.
    MVar(Rc<RefCell<Option<Cell>>>),
}

#[derive(Clone)]
pub struct ByteArray {
    pub(crate) data: Rc<RefCell<Vec<u8>>>,
    // GHC 9.12 distinguishes explicit pinning from weak pinning of large objects.
    pub(crate) pinned: bool,
}

impl Value {
    pub(crate) fn byte_array(data: Vec<u8>, pinned: bool) -> Self {
        Self::Bytes(ByteArray { data: Rc::new(RefCell::new(data)), pinned })
    }
}

pub struct ConVal {
    pub name: &'static str,
    pub args: Vec<Cell>,
}

pub struct FunVal {
    pub info: &'static LamInfo,
    pub free: Rc<Vec<Cell>>,
}

#[derive(Clone)]
pub enum RtError {
    /// A pattern-match failure or other compiler-generated failure.
    Fail(String),
    /// `error` called by the program.
    Error(String),
    /// `error` called by the program, with the call site (a backtrace frame).
    ErrorLoc(String, String),
    /// Exit with a status code.
    Exit(i32),
    /// A Haskell exception, as a `SomeException` value.
    Thrown(Value),
    /// An asynchronous exception (from `throwTo`), delivered at a safe point.
    Async(Value),
    /// `retry#`: the transaction running undoes its writes and waits for another to commit.
    Retry,
}

impl std::fmt::Debug for RtError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RtError::Fail(s) => f.debug_tuple("Fail").field(s).finish(),
            RtError::Error(s) => f.debug_tuple("Error").field(s).finish(),
            RtError::ErrorLoc(s, loc) => f.debug_tuple("ErrorLoc").field(s).field(loc).finish(),
            RtError::Exit(c) => f.debug_tuple("Exit").field(c).finish(),
            RtError::Thrown(_) => f.write_str("Thrown(<value>)"),
            RtError::Async(_) => f.write_str("Async(<value>)"),
            RtError::Retry => f.write_str("Retry"),
        }
    }
}

pub type RR = Result<Value, RtError>;

pub struct Runtime {
    /// Top-level cells, indexed as in `index`.
    pub cells: Vec<Cell>,
    pub index: HashMap<String, u32>,
    pub prog_name: String,
    /// The stable pointers: a StablePtr# is the index of its cell here (0 is no pointer).
    pub stable: RefCell<Vec<Option<Cell>>>,
    /// Stable name table: `(target_cell, stable_name_cell)` pairs for `makeStableName#`.
    pub stable_names: RefCell<Vec<(Cell, Cell)>>,
    /// The weak pointers' states, by the index a weak value carries (see `prims_ghc`).
    pub weaks: RefCell<Vec<crate::ccall::WeakState>>,
    /// The constructor of `Ratio` in this program: the mini Prelude's or the real base's.
    pub ratio_con: &'static str,
    /// The RTS's named pointer slots (`getOrSet…Store`), by name.
    pub ffi_slots: RefCell<std::collections::HashMap<String, Value>>,
    /// Shared `Thunk::Blackhole` placeholder for uninitialised frame slots.
    placeholder: Cell,
    /// Shared empty capture list for closures and thunks with zero free variables.
    empty_free: Rc<Vec<Cell>>,
    /// Cycle-collecting garbage collector for this runtime.
    pub(crate) gc: gc::Gc,
}

#[inline]
fn count_cell_alloc() {
    let budget = BUDGET.with(|b| b.get());
    if budget != usize::MAX {
        let n = ALLOCATED.with(|a| {
            let next = a.get() + 1;
            a.set(next);
            next
        });
        if n == budget {
            // The caller (a splice too costly for the interpreter) runs it another way.
            std::panic::panic_any(BudgetExceeded);
        }
    }
}

pub(super) fn new_cell(t: Thunk) -> Cell {
    count_cell_alloc();
    Rc::new(RefCell::new(t))
}

thread_local! {
    static ALLOCATED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static BUDGET: std::cell::Cell<usize> = const { std::cell::Cell::new(usize::MAX) };
}

/// The panic payload of an evaluation that allocated more cells than `track_cells` allows.
pub struct BudgetExceeded;

/// Caps the number of cells this thread may allocate; allocating more than `budget` cells
/// panics with `BudgetExceeded`. Cycle reclamation itself is handled by `Runtime`'s collector.
pub fn track_cells(budget: usize) {
    ALLOCATED.with(|a| a.set(0));
    BUDGET.with(|b| b.set(budget));
}

/// Resets the thread's cell allocation budget set by `track_cells`.
pub fn free_tracked() {
    ALLOCATED.with(|a| a.set(0));
    BUDGET.with(|b| b.set(usize::MAX));
}

/// The C code the running program may call that this process has not loaded (a splice's
/// packages' C sources and capi wrappers): built and loaded at the first call of a C function the
/// process lacks (`load_pending_c_code`). Process-wide: threads the program forks call C too.
static PENDING_C: std::sync::Mutex<Option<Vec<(std::path::PathBuf, Vec<String>)>>> = std::sync::Mutex::new(None);

/// The C code whose library failed to build, by its sources: not tried again for each splice.
static FAILED_C: std::sync::Mutex<Vec<Vec<(std::path::PathBuf, Vec<String>)>>> = std::sync::Mutex::new(Vec::new());

/// Sets the C code the running program may call (see `PENDING_C`); `None` forgets it.
pub fn set_pending_c_code(sources: Option<Vec<(std::path::PathBuf, Vec<String>)>>) {
    let sources = sources.filter(|s| !FAILED_C.lock().unwrap_or_else(|e| e.into_inner()).contains(s));
    *PENDING_C.lock().unwrap_or_else(|e| e.into_inner()) = sources;
}

/// Builds the pending C code into a shared library and loads it into the process, once:
/// answers whether something was loaded (the caller then looks its symbol up again).
pub(crate) fn load_pending_c_code() -> bool {
    let Some(sources) = PENDING_C.lock().unwrap_or_else(|e| e.into_inner()).take() else { return false };
    let lib = match crate::driver::c_sources_library(&sources) {
        Ok(Some(lib)) => lib,
        Ok(None) => return false,
        Err(e) => {
            eprintln!("hsc: cannot build the C code the splices call: {e}");
            FAILED_C.lock().unwrap_or_else(|e| e.into_inner()).push(sources);
            return false;
        }
    };
    match crate::ccall::load(&lib.display().to_string()) {
        Ok(()) => true,
        Err(e) => {
            eprintln!("hsc: cannot load {}: {e}", lib.display());
            false
        }
    }
}

impl Runtime {
    /// Empties the top-level cells (and the stable pointers and RTS slots), so that the
    /// reference cycles through them (recursive bindings, the closures that mention them) are
    /// freed when the runtime is dropped: a Template Haskell splice's runtime would otherwise
    /// stay in memory for the rest of the compilation.
    pub fn break_cycles(&self) {
        for c in &self.cells {
            if let Ok(mut t) = c.try_borrow_mut() {
                *t = Thunk::Blackhole;
            }
        }
        self.stable.borrow_mut().clear();
        self.ffi_slots.borrow_mut().clear();
        self.gc.break_all();
    }

    /// Runs a cycle-collection pass now and returns the number of unreachable nodes reclaimed.
    pub fn collect_garbage(&self) -> usize {
        self.gc.collect()
    }

    /// Returns current cycle-collector statistics for this runtime.
    pub fn gc_stats(&self) -> gc::GcStats {
        self.gc.stats()
    }

    /// Sets the minimum mutable-allocation threshold between automatic collections.
    pub fn set_gc_threshold(&self, threshold: usize) {
        self.gc.set_threshold(threshold);
    }

    /// Allocates a mutable thunk cell (`Pending` or `Blackhole`) and registers it with the GC.
    pub(super) fn new_thunk(&self, t: Thunk) -> Cell {
        let c = new_cell(t);
        self.gc.register_cell(&c);
        c
    }

    /// Allocates a mutable reference (`IORef` / `TVar`) and registers it with the GC.
    pub(super) fn new_ref(&self, cell: Cell) -> Value {
        let r = Rc::new(RefCell::new(cell));
        self.gc.register_ref(&r);
        Value::Ref(r)
    }

    /// Allocates a boxed array (`Array#` / `MutableArray#`) and registers it with the GC.
    pub(super) fn new_vec(&self, cells: Vec<Cell>) -> Value {
        let v = Rc::new(RefCell::new(cells));
        self.gc.register_vec(&v);
        Value::Vec(v)
    }

    /// Allocates an `MVar#` and registers it with the GC.
    pub(super) fn new_mvar(&self, cell: Option<Cell>) -> Value {
        let m = Rc::new(RefCell::new(cell));
        self.gc.register_mvar(&m);
        Value::MVar(m)
    }

    #[inline]
    fn blank_frame(&self, nslots: u32, free: Rc<Vec<Cell>>) -> Frame {
        Frame {
            slots: vec![self.placeholder.clone(); nslots as usize],
            free,
        }
    }

    #[inline]
    fn capture_free(&self, captures: &[Acc], frame: &Frame) -> Rc<Vec<Cell>> {
        if captures.is_empty() {
            self.empty_free.clone()
        } else {
            Rc::new(captures.iter().map(|a| self.access(*a, frame)).collect())
        }
    }

    #[inline]
    fn clear_dead_slots(&self, frame: &mut Frame, clear_limit: u32, live_slots: &[u32], uses_free: bool) {
        let limit = (clear_limit as usize).min(frame.slots.len());
        for s in 0..limit {
            if !live_slots.contains(&(s as u32)) {
                frame.slots[s] = self.placeholder.clone();
            }
        }
        if !uses_free && !frame.free.is_empty() {
            frame.free = self.empty_free.clone();
        }
    }

    /// Compiles the program and creates a cell for each top-level binding. Top-level
    /// code is a constant: each binding is evaluated at most once, on first use.
    pub fn new(binds: Vec<TopBind>, prog_name: String) -> Runtime {
        let prog_has_real_base = binds.iter().any(|b| b.name.starts_with("GHC.Internal.Real."));
        let t0 = std::time::Instant::now();
        let prog = code::compile_program(binds);
        if std::env::var_os("HSC_TIME_SPLICES").is_some() {
            eprintln!("interpreter code compiled in {:?}", t0.elapsed());
        }
        let empty_free: Rc<Vec<Cell>> = Rc::new(Vec::new());
        let placeholder = Rc::new(RefCell::new(Thunk::Blackhole));
        let mut cells = Vec::with_capacity(prog.bodies.len());
        for info in prog.bodies {
            let info: &'static ThunkInfo = Box::leak(Box::new(info));
            cells.push(new_cell(Thunk::Pending(info, empty_free.clone())));
        }
        let gc = gc::Gc::new();
        gc.set_globals(&cells, &placeholder);
        Runtime {
            cells,
            index: prog.index,
            prog_name,
            stable: RefCell::new(vec![None]),
            stable_names: RefCell::new(Vec::new()),
            weaks: RefCell::new(Vec::new()),
            ffi_slots: RefCell::new(std::collections::HashMap::new()),
            ratio_con: if prog_has_real_base { "GHC.Internal.Real.:%" } else { "Base.:%" },
            placeholder,
            empty_free,
            gc,
        }
    }

    pub fn global(&self, name: &str) -> Option<Cell> {
        self.index.get(name).map(|i| self.cells[*i as usize].clone())
    }

    #[inline]
    fn access(&self, acc: Acc, frame: &Frame) -> Cell {
        match acc {
            Acc::Local(i) => frame.slots[i as usize].clone(),
            Acc::Free(i) => frame.free[i as usize].clone(),
            Acc::Global(i) => self.cells[i as usize].clone(),
        }
    }

    pub fn force(&self, cell: &Cell) -> RR {
        enum Step {
            Ret(Value),
            Run(&'static ThunkInfo, Rc<Vec<Cell>>),
            Wait,
        }
        loop {
            let me = conc::current_thread_id();
            let step = {
                let mut t = cell.borrow_mut();
                match &*t {
                    Thunk::Done(v) => Step::Ret(v.clone()),
                    Thunk::Blackhole => return Err(RtError::Error("<<loop>>".into())),
                    Thunk::Raise(e) => return Err((**e).clone()),
                    Thunk::Busy(owner) if *owner == me => {
                        return Err(RtError::Error("<<loop>>".into()))
                    }
                    Thunk::Busy(_) => Step::Wait,
                    Thunk::Pending(info, free) => {
                        let (info, free) = (*info, free.clone());
                        *t = Thunk::Busy(me);
                        Step::Run(info, free)
                    }
                }
            };
            match step {
                Step::Ret(v) => return Ok(v),
                Step::Wait => {
                    conc::yield_now();
                    if let Some(i) = conc::interrupt() {
                        return Err(prims_conc::interrupt_error(self, i));
                    }
                }
                Step::Run(info, free) => {
                    // Only retain `free` for thunk restoration if another thread or an STM
                    // transaction could interrupt this evaluation and re-force a shared cell.
                    let backup = if Rc::strong_count(cell) > 1
                        && (conc::in_stm() || conc::multi_threaded())
                    {
                        Some(free.clone())
                    } else {
                        None
                    };
                    let frame = self.blank_frame(info.nslots, free);
                    return match self.eval(&info.body, frame) {
                        Ok(v) => {
                            *cell.borrow_mut() = Thunk::Done(v.clone());
                            Ok(v)
                        }
                        Err(e @ (RtError::Async(_) | RtError::Exit(_) | RtError::Retry)) => {
                            // Interrupted, not failed: restore the thunk when another caller may retry it.
                            if let Some(saved_free) = backup {
                                *cell.borrow_mut() = Thunk::Pending(info, saved_free);
                            } else {
                                *cell.borrow_mut() = Thunk::Blackhole;
                            }
                            Err(e)
                        }
                        Err(e) => {
                            *cell.borrow_mut() = Thunk::Raise(Rc::new(e.clone()));
                            Err(e)
                        }
                    };
                }
            }
        }
    }

    /// The cell for an expression: shared for variables, a value for literals/lambdas, and a
    /// flat suspended thunk otherwise.
    fn delay(&self, code: &'static Code, frame: &Frame) -> Cell {
        match code {
            Code::Var(acc) => self.access(*acc, frame),
            Code::Char(c) => new_cell(Thunk::Done(Value::Char(crate::syntax::lexer::char_code(*c)))),
            Code::Integer(b) => new_cell(Thunk::Done(prims::integer_con((**b).clone()))),
            Code::Int(i) => new_cell(Thunk::Done(Value::Int(*i))),
            Code::Double(d) => new_cell(Thunk::Done(Value::Double(*d))),
            Code::Lam(info) => new_cell(Thunk::Done(Value::Fun(Rc::new(FunVal {
                info,
                free: self.capture_free(&info.captures, frame),
            })))),
            Code::Thunk(info) => {
                let free = self.capture_free(&info.captures, frame);
                self.new_thunk(Thunk::Pending(info, free))
            }
            _ => unreachable!("unexpected non-thunk code in delay: {code:?}"),
        }
    }

    /// Evaluates code to weak head normal form. Calls and `let`/`case` continuations in
    /// tail position loop rather than recurse, so tail-recursive programs run in
    /// constant Rust stack.
    pub fn eval(&self, code: &'static Code, mut frame: Frame) -> RR {
        if conc::stack_exhausted() {
            return Err(RtError::Error("stack overflow".into()));
        }
        let mut code = code;
        'outer: loop {
            if self.gc.needs_collect() {
                self.gc.collect();
            }
            if let Some(i) = conc::safe_point() {
                return Err(prims_conc::interrupt_error(self, i));
            }
            match code {
                Code::Var(acc) => {
                    let cell = self.access(*acc, &frame);
                    drop(frame);
                    return self.force(&cell);
                }
                Code::Integer(b) => return Ok(prims::integer_con((**b).clone())),
                Code::Int(i) => return Ok(Value::Int(*i)),
                Code::Double(d) => return Ok(Value::Double(*d)),
                Code::Frac(s) => return Ok(Value::Double(s.parse().unwrap_or(0.0))),
                Code::Char(c) => return Ok(Value::Char(crate::syntax::lexer::char_code(*c))),
                Code::Str(s) => return Ok(string_value(s)),
                Code::Addr(bytes) => return Ok(Value::Addr(Rc::new(RefCell::new((**bytes).clone())), 0)),
                Code::App(f, a) => {
                    let arg = self.delay(a, &frame);
                    let fv = match &**f {
                        Code::Var(acc) => {
                            let fcell = self.access(*acc, &frame);
                            drop(frame);
                            self.force(&fcell)?
                        }
                        _ => self.eval(f, frame)?,
                    };
                    match fv {
                        Value::Fun(fun) => {
                            let info: &'static LamInfo = fun.info;
                            frame = self.blank_frame(info.nslots, fun.free.clone());
                            frame.slots[0] = arg;
                            code = &info.body;
                        }
                        _ => return Err(RtError::Fail("internal: application of a non-function".into())),
                    }
                }
                Code::Lam(info) => {
                    let free = self.capture_free(&info.captures, &frame);
                    return Ok(Value::Fun(Rc::new(FunVal { info, free })));
                }
                Code::Thunk(info) => {
                    let free = self.capture_free(&info.captures, &frame);
                    frame = self.blank_frame(info.nslots, free);
                    code = &info.body;
                }
                Code::Let(binds, body) => {
                    let mut deferred: Vec<(Cell, &'static Code)> = Vec::with_capacity(binds.len());
                    for (slot, bound) in binds {
                        let cell = match bound {
                            Code::Char(c) => {
                                new_cell(Thunk::Done(Value::Char(crate::syntax::lexer::char_code(*c))))
                            }
                            Code::Integer(b) => new_cell(Thunk::Done(prims::integer_con((**b).clone()))),
                            Code::Int(i) => new_cell(Thunk::Done(Value::Int(*i))),
                            Code::Double(d) => new_cell(Thunk::Done(Value::Double(*d))),
                            _ => {
                                let c = self.new_thunk(Thunk::Blackhole);
                                deferred.push((c.clone(), bound));
                                c
                            }
                        };
                        frame.slots[*slot as usize] = cell;
                    }
                    for (cell, bound) in deferred {
                        match bound {
                            Code::Lam(info) => {
                                let free = self.capture_free(&info.captures, &frame);
                                *cell.borrow_mut() =
                                    Thunk::Done(Value::Fun(Rc::new(FunVal { info, free })));
                            }
                            Code::Thunk(info) => {
                                let free = self.capture_free(&info.captures, &frame);
                                *cell.borrow_mut() = Thunk::Pending(info, free);
                            }
                            _ => unreachable!("unexpected non-thunk code in let: {bound:?}"),
                        }
                    }
                    code = body;
                }
                Code::Case {
                    scrut,
                    bslot,
                    alts,
                    live_slots,
                    uses_free,
                    clear_limit,
                } => {
                    let v = match &**scrut {
                        Code::Var(acc) => {
                            let cell = self.access(*acc, &frame);
                            self.clear_dead_slots(&mut frame, *clear_limit, live_slots, *uses_free);
                            self.force(&cell)?
                        }
                        Code::Prim(name, args) if name != "ratioLit" => {
                            let cells: Vec<Cell> =
                                args.iter().map(|a| self.delay(a, &frame)).collect();
                            self.clear_dead_slots(&mut frame, *clear_limit, live_slots, *uses_free);
                            prims::call(self, name, &cells)?
                        }
                        _ => {
                            let nslots = frame.slots.len();
                            let saved_slots: Vec<(u32, Cell)> = live_slots
                                .iter()
                                .map(|&s| (s, frame.slots[s as usize].clone()))
                                .collect();
                            let saved_free = if *uses_free {
                                frame.free.clone()
                            } else {
                                self.empty_free.clone()
                            };
                            let v = self.eval(scrut, frame)?;
                            let mut next_slots = vec![self.placeholder.clone(); nslots];
                            for (s, c) in saved_slots {
                                next_slots[s as usize] = c;
                            }
                            frame = Frame {
                                slots: next_slots,
                                free: saved_free,
                            };
                            v
                        }
                    };
                    if *bslot != u32::MAX {
                        frame.slots[*bslot as usize] = new_cell(Thunk::Done(v.clone()));
                    }
                    for alt in alts {
                        match alt {
                            CAlt::Con(name, slots, body) => {
                                if let Value::Con(c) = &v {
                                    if c.name == *name {
                                        for (slot, cell) in slots.iter().zip(&c.args) {
                                            if *slot != u32::MAX {
                                                frame.slots[*slot as usize] = cell.clone();
                                            }
                                        }
                                        code = body;
                                        continue 'outer;
                                    }
                                }
                            }
                            CAlt::Lit(l, body) => {
                                if lit_matches(self, &v, l)? {
                                    code = body;
                                    continue 'outer;
                                }
                            }
                            CAlt::Default(body) => {
                                code = body;
                                continue 'outer;
                            }
                        }
                    }
                    return Err(RtError::Fail("Non-exhaustive patterns in case".into()));
                }
                Code::Con(name, args) => {
                    let cells: Vec<Cell> = args.iter().map(|a| self.delay(a, &frame)).collect();
                    return Ok(Value::Con(Rc::new(ConVal { name, args: cells })));
                }
                Code::Prim(name, args) => {
                    if name == "ratioLit" {
                        if let [Code::Frac(s)] = args.as_slice() {
                            return Ok(prims::ratio_literal(s, self.ratio_con));
                        }
                    }
                    let cells: Vec<Cell> = args.iter().map(|a| self.delay(a, &frame)).collect();
                    drop(frame);
                    return prims::call(self, name, &cells);
                }
                Code::Fail(msg) => return Err(RtError::Fail(msg.clone())),
            }
        }
    }

    pub fn apply(&self, f: Value, arg: Cell) -> RR {
        match f {
            Value::Fun(fun) => {
                let info = fun.info;
                let mut frame = self.blank_frame(info.nslots, fun.free.clone());
                frame.slots[0] = arg;
                self.eval(&info.body, frame)
            }
            _ => Err(RtError::Fail("internal: application of a non-function".into())),
        }
    }

    /// Forces a Haskell list of characters into a Rust string.
    pub fn force_string(&self, cell: &Cell) -> Result<String, RtError> {
        let mut out = String::new();
        let mut cur = self.force(cell)?;
        loop {
            match cur {
                Value::Con(c) if c.name == "Builtin.:" => {
                    match self.force(&c.args[0])? {
                        Value::Char(ch) => out.push(char::from_u32(ch).unwrap_or('\u{fffd}')),
                        _ => return Err(RtError::Fail("internal: string of non-characters".into())),
                    }
                    cur = self.force(&c.args[1])?;
                }
                _ => return Ok(out),
            }
        }
    }
}

impl Drop for Runtime {
    fn drop(&mut self) {
        self.break_cycles();
    }
}

pub fn lit_value(l: &Lit) -> RR {
    Ok(match l {
        Lit::Integer(s) => prims::integer_con(BigInt::parse(s).ok_or_else(|| RtError::Fail("bad integer literal".into()))?),
        Lit::Frac(s) => Value::Double(s.parse().unwrap_or(0.0)),
        Lit::Int(i) => Value::Int(*i),
        Lit::Double(d) => Value::Double(*d),
        Lit::Char(c) => Value::Char(crate::syntax::lexer::char_code(*c)),
        Lit::Str(s) => string_value(s),
        Lit::Addr(s) => Value::Addr(
            Rc::new(RefCell::new(s.chars().map(|c| c as u32 as u8).chain(std::iter::once(0)).collect())),
            0,
        ),
    })
}

/// A Haskell string value: a fully built list of characters.
pub fn string_value(s: &str) -> Value {
    let mut v = Value::Con(Rc::new(ConVal {
        name: "Builtin.[]",
        args: vec![],
    }));
    for ch in s.chars().rev() {
        v = Value::Con(Rc::new(ConVal {
            name: "Builtin.:",
            args: vec![new_cell(Thunk::Done(Value::Char(crate::syntax::lexer::char_code(ch)))), new_cell(Thunk::Done(v))],
        }));
    }
    v
}

fn lit_matches(rt: &Runtime, v: &Value, l: &Lit) -> Result<bool, RtError> {
    Ok(match (v, l) {
        (Value::Char(a), Lit::Char(b)) => *a == crate::syntax::lexer::char_code(*b),
        (Value::Int(a), Lit::Int(b)) => a == b,
        (Value::Int(a), Lit::Integer(s)) => s.parse::<i64>().ok() == Some(*a),
        (v, Lit::Integer(s)) => match prims::integer_from_value(rt, v)? {
            Some(a) => BigInt::parse(s).is_some_and(|b| a == b),
            None => false,
        },
        _ => false,
    })
}

/// Runs `Main.main`, returning the process exit code.
pub fn run_main(rt: &Runtime) -> i32 {
    conc::set_runtime(rt);
    let Some(main_cell) = rt.global(crate::core::MAIN_ENTRY).or_else(|| rt.global("Main.main")) else {
        eprintln!("{}: The IO action ‘main’ is not defined in module ‘Main’", rt.prog_name);
        return 1;
    };
    let result = (|| -> Result<(), RtError> {
        // With the real base loaded, main runs under its top handler, as GHC's compiled main does:
        // uncaught exceptions are reported by the library and the standard handles are flushed.
        let main_io = match rt.global("GHC.Internal.TopHandler.runMainIO") {
            Some(run_main_io) => {
                let f = rt.force(&run_main_io)?;
                rt.apply(f, main_cell.clone())?
            }
            None => rt.force(&main_cell)?,
        };
        let io = main_io;
        // `main :: IO ()` is `IO (State# RealWorld -> (# State# RealWorld, () #))`.
        let run = match io {
            other_io @ Value::Con(_) | other_io @ Value::Fun(_) => other_io,
            _ => return Err(RtError::Fail("internal: main is not an IO action".into())),
        };
        let unit = new_cell(Thunk::Done(unit_value()));
        rt.apply(run, unit)?;
        Ok(())
    })();
    let code = match result {
        Ok(()) => 0,
        Err(RtError::Exit(code)) => code,
        Err(RtError::ErrorLoc(msg, site)) => {
            prims::flush_stdout();
            eprintln!(
                "{}: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n\n{}\n\nHasCallStack backtrace:\n  {}\n",
                rt.prog_name, msg, site
            );
            1
        }
        Err(RtError::Error(msg)) | Err(RtError::Fail(msg)) => {
            prims::flush_stdout();
            eprintln!("{}: {}", rt.prog_name, msg);
            1
        }
        Err(RtError::Retry) => {
            prims::flush_stdout();
            eprintln!("{}: internal: retry outside a transaction", rt.prog_name);
            1
        }
        Err(RtError::Thrown(exc)) | Err(RtError::Async(exc)) => {
            prims::flush_stdout();
            let text = uncaught_text(rt, &exc).unwrap_or_else(|| String::from("uncaught exception"));
            eprintln!("{}: {}", rt.prog_name, text);
            1
        }
    };
    // hs_exit in GHC flushes the Haskell standard handles; so does the library's flush, if loaded.
    if let Some(flush) = rt.global("GHC.Internal.TopHandler.flushStdHandles") {
        if let Ok(io) = rt.force(&flush) {
            let _ = rt.apply(io, new_cell(Thunk::Done(unit_value())));
        }
    }
    prims::flush_stdout();
    code
}

/// The text of an uncaught exception: the library's `displayException` of the wrapped exception,
/// applied through the wrapper's dictionary (a `SomeException` is `dict, context, exception`).
pub fn uncaught_text(rt: &Runtime, exc: &Value) -> Option<String> {
    let Value::Con(c) = exc else { return None };
    if c.args.len() != 3 {
        return None;
    }
    let display = rt.force(&rt.global("GHC.Internal.Exception.Type.displayException")?).ok()?;
    let method = rt.apply(display, c.args[0].clone()).ok()?;
    let text = rt.apply(method, c.args[2].clone()).ok()?;
    rt.force_string(&new_cell(Thunk::Done(text))).ok()
}

pub fn bool_value(b: bool) -> Value {
    Value::Con(Rc::new(ConVal {
        name: if b { "GHC.Types.True" } else { "GHC.Types.False" },
        args: vec![],
    }))
}

pub fn unit_value() -> Value {
    Value::Con(Rc::new(ConVal {
        name: "Builtin.()",
        args: vec![],
    }))
}

pub fn con_value(name: &'static str, args: Vec<Value>) -> Value {
    Value::Con(Rc::new(ConVal {
        name,
        args: args.into_iter().map(|v| new_cell(Thunk::Done(v))).collect(),
    }))
}
