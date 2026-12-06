//! Cycle-collecting garbage collector for the interpreter's reference-counted heap.
//!
//! Acyclic garbage is reclaimed immediately by `Rc`. Reference cycles — recursive local closures
//! capturing their own cell, let-bound thunks referring back to their frame, or cyclic `IORef` /
//! `Array` / `MVar` graphs — are reclaimed during evaluation by trial deletion (Bacon–Rajan /
//! Python-style cycle collection):
//!
//! 1. Only interior-mutable containers that can participate in a cycle (`Thunk::Pending` /
//!    `Thunk::Blackhole` cells, `Value::Ref`, `Value::Vec`, `Value::MVar`) are registered via
//!    `Weak` pointers at allocation time. Immutable `Thunk::Done` cells, `ConVal`, `FunVal`,
//!    `Rc<Vec<Cell>>`, and `RtError` are discovered automatically by traversing from the
//!    registered mutable roots.
//! 2. During a collection pass (triggered at `eval` safe points or `performGC`), we build the
//!    forward-closed subgraph `S` reachable from live registered nodes, skipping permanently rooted
//!    top-level global cells (`Runtime::cells`).
//! 3. For every node `v` in `S`, we compute `gc_rc[v] = Rc::strong_count(v) - 1 - in_deg_S(v)`.
//!    Any node with `gc_rc > 0` has an external reference (from any OS thread's Rust stack,
//!    `Runtime`, `Sched`, `STM_LOG`, `th.rs`, or a skipped global cell).
//! 4. Marking transitively from `{v in S : gc_rc[v] > 0}` identifies every reachable node. All
//!    unmarked nodes in `S` are provably unreachable cycles and garbage reachable from them.
//! 5. Clearing the interior-mutable fields of unmarked nodes breaks every cycle cleanly (without
//!    deep recursive `Drop`), and dropping the node list frees all reclaimed memory immediately.

use std::cell::{Cell as StdCell, RefCell};
use std::collections::{HashMap, HashSet};
use std::hash::BuildHasherDefault;
use std::rc::{Rc, Weak};

use crate::sched::IntHash;

use super::{Cell, ConVal, FunVal, RtError, Thunk, Value};

type PtrMap<V> = HashMap<usize, V, BuildHasherDefault<IntHash>>;
type PtrSet = HashSet<usize, BuildHasherDefault<IntHash>>;

/// Minimum number of mutable-object allocations between automatic collections.
const MIN_GC_THRESHOLD: usize = 65_536;

/// Summary statistics of the interpreter's cycle collector.
#[derive(Clone, Copy, Debug, Default)]
pub struct GcStats {
    /// Number of collection cycles completed.
    pub collections: usize,
    /// Total heap nodes reclaimed across all collection cycles.
    pub reclaimed: usize,
    /// Number of tracked mutable objects currently registered.
    pub live_tracked: usize,
}

enum GcNode {
    Cell(Cell),
    FreeVec(Rc<Vec<Cell>>),
    Con(Rc<ConVal>),
    Fun(Rc<FunVal>),
    Err(Rc<RtError>),
    Ref(Rc<RefCell<Cell>>),
    Vec(Rc<RefCell<Vec<Cell>>>),
    MVar(Rc<RefCell<Option<Cell>>>),
}

impl GcNode {
    #[inline]
    fn ptr(&self) -> usize {
        match self {
            GcNode::Cell(r) => Rc::as_ptr(r) as usize,
            GcNode::FreeVec(r) => Rc::as_ptr(r) as usize,
            GcNode::Con(r) => Rc::as_ptr(r) as usize,
            GcNode::Fun(r) => Rc::as_ptr(r) as usize,
            GcNode::Err(r) => Rc::as_ptr(r) as usize,
            GcNode::Ref(r) => Rc::as_ptr(r) as usize,
            GcNode::Vec(r) => Rc::as_ptr(r) as usize,
            GcNode::MVar(r) => Rc::as_ptr(r) as usize,
        }
    }

    #[inline]
    fn strong_count(&self) -> usize {
        match self {
            GcNode::Cell(r) => Rc::strong_count(r),
            GcNode::FreeVec(r) => Rc::strong_count(r),
            GcNode::Con(r) => Rc::strong_count(r),
            GcNode::Fun(r) => Rc::strong_count(r),
            GcNode::Err(r) => Rc::strong_count(r),
            GcNode::Ref(r) => Rc::strong_count(r),
            GcNode::Vec(r) => Rc::strong_count(r),
            GcNode::MVar(r) => Rc::strong_count(r),
        }
    }
}

/// Whether a `Value` contains zero outgoing references to GC-tracked heap objects.
#[inline]
fn is_leaf_value(v: &Value) -> bool {
    match v {
        Value::Int(_)
        | Value::Integer(_)
        | Value::Double(_)
        | Value::Char(_)
        | Value::Addr(_, _)
        | Value::Bytes(_) => true,
        Value::Con(c) => c.args.is_empty(),
        Value::Fun(f) => f.free.is_empty(),
        Value::Ref(_) | Value::Vec(_) | Value::MVar(_) => false,
    }
}

/// Whether a `Thunk` is immutable and has zero outgoing references, so it can never participate
/// in a cycle and no longer needs to be tracked.
#[inline]
fn is_immutable_leaf_thunk(t: &Thunk) -> bool {
    match t {
        Thunk::Done(v) => is_leaf_value(v),
        Thunk::Raise(e) => !matches!(&**e, RtError::Thrown(_) | RtError::Async(_)),
        Thunk::Pending(_, _) | Thunk::Blackhole | Thunk::Busy(_) => false,
    }
}

#[inline]
fn push_value_children(v: &Value, out: &mut Vec<GcNode>) {
    match v {
        Value::Con(c) => out.push(GcNode::Con(c.clone())),
        Value::Fun(f) => out.push(GcNode::Fun(f.clone())),
        Value::Ref(r) => out.push(GcNode::Ref(r.clone())),
        Value::Vec(v) => out.push(GcNode::Vec(v.clone())),
        Value::MVar(m) => out.push(GcNode::MVar(m.clone())),
        Value::Int(_)
        | Value::Integer(_)
        | Value::Double(_)
        | Value::Char(_)
        | Value::Addr(_, _)
        | Value::Bytes(_) => {}
    }
}

/// Appends every outgoing `Rc` edge of `node` (preserving multiplicity) into `out`.
/// Returns `false` if an interior `RefCell` is currently mutably borrowed elsewhere.
fn push_children(node: &GcNode, out: &mut Vec<GcNode>) -> bool {
    match node {
        GcNode::Cell(c) => {
            let Ok(t) = c.try_borrow() else {
                return false;
            };
            match &*t {
                Thunk::Pending(_, free) => {
                    if !free.is_empty() {
                        out.push(GcNode::FreeVec(free.clone()));
                    }
                }
                Thunk::Done(v) => push_value_children(v, out),
                Thunk::Raise(e) => out.push(GcNode::Err(e.clone())),
                Thunk::Blackhole | Thunk::Busy(_) => {}
            }
        }
        GcNode::FreeVec(v) => {
            for c in v.iter() {
                out.push(GcNode::Cell(c.clone()));
            }
        }
        GcNode::Con(c) => {
            for arg in &c.args {
                out.push(GcNode::Cell(arg.clone()));
            }
        }
        GcNode::Fun(f) => {
            if !f.free.is_empty() {
                out.push(GcNode::FreeVec(f.free.clone()));
            }
        }
        GcNode::Err(e) => match &**e {
            RtError::Thrown(v) | RtError::Async(v) => push_value_children(v, out),
            RtError::Fail(_)
            | RtError::Error(_)
            | RtError::ErrorLoc(_, _)
            | RtError::Exit(_)
            | RtError::Retry => {}
        },
        GcNode::Ref(r) => {
            let Ok(c) = r.try_borrow() else {
                return false;
            };
            out.push(GcNode::Cell(c.clone()));
        }
        GcNode::Vec(v) => {
            let Ok(cells) = v.try_borrow() else {
                return false;
            };
            for c in cells.iter() {
                out.push(GcNode::Cell(c.clone()));
            }
        }
        GcNode::MVar(m) => {
            let Ok(opt) = m.try_borrow() else {
                return false;
            };
            if let Some(c) = opt.as_ref() {
                out.push(GcNode::Cell(c.clone()));
            }
        }
    }
    true
}

struct GcInner {
    cells: Vec<Weak<RefCell<Thunk>>>,
    refs: Vec<Weak<RefCell<Cell>>>,
    vecs: Vec<Weak<RefCell<Vec<Cell>>>>,
    mvars: Vec<Weak<RefCell<Option<Cell>>>>,
    /// Permanently rooted top-level cells (`Runtime::cells` and `placeholder`), skipped during GC.
    globals: PtrSet,
    allocs_since_gc: usize,
    threshold: usize,
    min_threshold: usize,
    collecting: bool,
    collections: usize,
    reclaimed: usize,
}

/// Per-`Runtime` cycle collector state.
pub struct Gc {
    needs_gc: StdCell<bool>,
    inner: RefCell<GcInner>,
}

impl Gc {
    pub fn new() -> Self {
        let min_threshold = std::env::var("HSC_GC_THRESHOLD")
            .ok()
            .and_then(|v| v.parse::<usize>().ok())
            .filter(|&n| n > 0)
            .unwrap_or(MIN_GC_THRESHOLD);
        Gc {
            needs_gc: StdCell::new(false),
            inner: RefCell::new(GcInner {
                cells: Vec::new(),
                refs: Vec::new(),
                vecs: Vec::new(),
                mvars: Vec::new(),
                globals: PtrSet::default(),
                allocs_since_gc: 0,
                threshold: min_threshold,
                min_threshold,
                collecting: false,
                collections: 0,
                reclaimed: 0,
            }),
        }
    }

    /// Records the addresses of permanently rooted global cells (and the blank-frame placeholder)
    /// so collection passes skip them and their permanent CAF subgraphs.
    pub fn set_globals(&self, cells: &[Cell], placeholder: &Cell) {
        let mut g = self.inner.borrow_mut();
        g.globals.reserve(cells.len() + 1);
        for c in cells {
            g.globals.insert(Rc::as_ptr(c) as usize);
        }
        g.globals.insert(Rc::as_ptr(placeholder) as usize);
    }

    /// Sets the minimum allocation threshold between automatic collections.
    pub fn set_threshold(&self, threshold: usize) {
        let t = threshold.max(1);
        let mut g = self.inner.borrow_mut();
        g.min_threshold = t;
        g.threshold = t;
        if g.allocs_since_gc >= g.threshold {
            self.needs_gc.set(true);
        }
    }

    /// Fast check for the `eval` loop: true when enough allocations have occurred to trigger GC.
    #[inline(always)]
    pub fn needs_collect(&self) -> bool {
        self.needs_gc.get()
    }

    #[inline]
    pub fn register_cell(&self, cell: &Cell) {
        let mut g = self.inner.borrow_mut();
        g.cells.push(Rc::downgrade(cell));
        g.allocs_since_gc += 1;
        if g.allocs_since_gc >= g.threshold {
            self.needs_gc.set(true);
        }
    }

    #[inline]
    pub fn register_ref(&self, r: &Rc<RefCell<Cell>>) {
        let mut g = self.inner.borrow_mut();
        g.refs.push(Rc::downgrade(r));
        g.allocs_since_gc += 1;
        if g.allocs_since_gc >= g.threshold {
            self.needs_gc.set(true);
        }
    }

    #[inline]
    pub fn register_vec(&self, v: &Rc<RefCell<Vec<Cell>>>) {
        let mut g = self.inner.borrow_mut();
        g.vecs.push(Rc::downgrade(v));
        g.allocs_since_gc += 1;
        if g.allocs_since_gc >= g.threshold {
            self.needs_gc.set(true);
        }
    }

    #[inline]
    pub fn register_mvar(&self, m: &Rc<RefCell<Option<Cell>>>) {
        let mut g = self.inner.borrow_mut();
        g.mvars.push(Rc::downgrade(m));
        g.allocs_since_gc += 1;
        if g.allocs_since_gc >= g.threshold {
            self.needs_gc.set(true);
        }
    }

    /// Returns current collector statistics (first pruning already-dead weak entries).
    pub fn stats(&self) -> GcStats {
        let mut g = self.inner.borrow_mut();
        g.cells.retain(|w| w.strong_count() > 0);
        g.refs.retain(|w| w.strong_count() > 0);
        g.vecs.retain(|w| w.strong_count() > 0);
        g.mvars.retain(|w| w.strong_count() > 0);
        GcStats {
            collections: g.collections,
            reclaimed: g.reclaimed,
            live_tracked: g.cells.len() + g.refs.len() + g.vecs.len() + g.mvars.len(),
        }
    }

    /// Runs a full cycle-collection pass. Returns the number of unreachable nodes reclaimed.
    #[cold]
    pub fn collect(&self) -> usize {
        self.needs_gc.set(false);
        let Ok(mut g) = self.inner.try_borrow_mut() else {
            return 0;
        };
        if g.collecting {
            return 0;
        }
        g.collecting = true;
        let reclaimed = collect_inner(&mut g);
        g.collecting = false;
        reclaimed
    }

    /// Unconditionally empties every live tracked mutable object so that all remaining cycles are
    /// freed when the `Runtime` is torn down.
    pub fn break_all(&self) {
        self.needs_gc.set(false);
        let Ok(mut g) = self.inner.try_borrow_mut() else {
            return;
        };
        let cells = std::mem::take(&mut g.cells);
        let refs = std::mem::take(&mut g.refs);
        let vecs = std::mem::take(&mut g.vecs);
        let mvars = std::mem::take(&mut g.mvars);
        drop(g);

        let dummy = Rc::new(RefCell::new(Thunk::Blackhole));
        for w in cells {
            if let Some(c) = w.upgrade() {
                if let Ok(mut t) = c.try_borrow_mut() {
                    *t = Thunk::Blackhole;
                }
            }
        }
        for w in refs {
            if let Some(r) = w.upgrade() {
                if let Ok(mut slot) = r.try_borrow_mut() {
                    *slot = dummy.clone();
                }
            }
        }
        for w in vecs {
            if let Some(v) = w.upgrade() {
                if let Ok(mut items) = v.try_borrow_mut() {
                    items.clear();
                }
            }
        }
        for w in mvars {
            if let Some(m) = w.upgrade() {
                if let Ok(mut opt) = m.try_borrow_mut() {
                    *opt = None;
                }
            }
        }
    }
}

impl Drop for Gc {
    fn drop(&mut self) {
        self.break_all();
    }
}

fn collect_inner(g: &mut GcInner) -> usize {
    let est = g.cells.len() + g.refs.len() + g.vecs.len() + g.mvars.len();
    if est == 0 {
        g.allocs_since_gc = 0;
        g.threshold = g.min_threshold;
        g.collections += 1;
        return 0;
    }

    let mut nodes: Vec<GcNode> = Vec::with_capacity(est);
    let mut index: PtrMap<u32> = PtrMap::with_capacity_and_hasher(est, BuildHasherDefault::default());

    let insert_root = |node: GcNode, nodes: &mut Vec<GcNode>, index: &mut PtrMap<u32>| {
        let ptr = node.ptr();
        if !index.contains_key(&ptr) {
            let id = nodes.len() as u32;
            index.insert(ptr, id);
            nodes.push(node);
        }
    };

    // Pass 1a: compact dead weak pointers and seed `nodes` with all live tracked mutable objects.
    let mut aborted = false;
    g.cells.retain(|w| {
        if aborted {
            return w.strong_count() > 0;
        }
        let Some(c) = w.upgrade() else {
            return false;
        };
        match c.try_borrow() {
            Ok(t) => {
                if is_immutable_leaf_thunk(&t) {
                    return false;
                }
            }
            Err(_) => {
                // A cell is currently mutably borrowed; abort safely without mutating anything.
                aborted = true;
                return true;
            }
        }
        insert_root(GcNode::Cell(c), &mut nodes, &mut index);
        true
    });
    if aborted {
        g.allocs_since_gc = 0;
        return 0;
    }

    g.refs.retain(|w| {
        let Some(r) = w.upgrade() else {
            return false;
        };
        insert_root(GcNode::Ref(r), &mut nodes, &mut index);
        true
    });
    g.vecs.retain(|w| {
        let Some(v) = w.upgrade() else {
            return false;
        };
        insert_root(GcNode::Vec(v), &mut nodes, &mut index);
        true
    });
    g.mvars.retain(|w| {
        let Some(m) = w.upgrade() else {
            return false;
        };
        insert_root(GcNode::MVar(m), &mut nodes, &mut index);
        true
    });

    if nodes.is_empty() {
        g.allocs_since_gc = 0;
        g.threshold = g.min_threshold;
        g.collections += 1;
        return 0;
    }

    // Pass 1b: BFS expansion to build the forward-closed subgraph `S` and its edge list.
    // Permanently rooted global cells are skipped (not added to `S`), so any edges from globals
    // into `S` remain unsubtracted and keep their targets rooted.
    let mut edge_start: Vec<u32> = Vec::with_capacity(nodes.len() * 2 + 1);
    let mut edges: Vec<u32> = Vec::with_capacity(nodes.len() * 3);
    let mut scratch: Vec<GcNode> = Vec::with_capacity(16);

    let mut i = 0;
    while i < nodes.len() {
        edge_start.push(edges.len() as u32);
        scratch.clear();
        if !push_children(&nodes[i], &mut scratch) {
            // A `RefCell` in `S` is currently mutably borrowed; abort safely.
            g.allocs_since_gc = 0;
            return 0;
        }
        for child in scratch.drain(..) {
            if let GcNode::Cell(ref c) = child {
                if g.globals.contains(&(Rc::as_ptr(c) as usize)) {
                    continue;
                }
            }
            let ptr = child.ptr();
            let target = match index.get(&ptr) {
                Some(&id) => id,
                None => {
                    let id = nodes.len() as u32;
                    index.insert(ptr, id);
                    nodes.push(child);
                    id
                }
            };
            edges.push(target);
        }
        i += 1;
    }
    edge_start.push(edges.len() as u32);

    // Pass 2: trial deletion — subtract every internal edge in `S` from each node's strong count.
    // `nodes` holds exactly one strong `Rc` per entry, and `scratch` is empty.
    let n = nodes.len();
    let mut gc_rc: Vec<usize> = Vec::with_capacity(n);
    for node in &nodes {
        gc_rc.push(node.strong_count() - 1);
    }
    for &target in &edges {
        let t = target as usize;
        debug_assert!(gc_rc[t] > 0, "GC refcount underflow for node {t}");
        gc_rc[t] = gc_rc[t].saturating_sub(1);
    }

    // Pass 3: mark every node in `S` reachable from an external root (`gc_rc > 0`).
    let mut alive = vec![false; n];
    let mut work: Vec<u32> = Vec::new();
    for (idx, &rc) in gc_rc.iter().enumerate() {
        if rc > 0 {
            alive[idx] = true;
            work.push(idx as u32);
        }
    }
    while let Some(u) = work.pop() {
        let start = edge_start[u as usize] as usize;
        let end = edge_start[u as usize + 1] as usize;
        for &v in &edges[start..end] {
            if !alive[v as usize] {
                alive[v as usize] = true;
                work.push(v);
            }
        }
    }

    // Pass 4: break all cycles by clearing every unmarked interior-mutable node, then drop `nodes`.
    let dummy_cell = Rc::new(RefCell::new(Thunk::Blackhole));
    let mut dead_count = 0usize;
    for (idx, node) in nodes.iter().enumerate() {
        if !alive[idx] {
            dead_count += 1;
            match node {
                GcNode::Cell(c) => {
                    if let Ok(mut t) = c.try_borrow_mut() {
                        *t = Thunk::Blackhole;
                    }
                }
                GcNode::Ref(r) => {
                    if let Ok(mut slot) = r.try_borrow_mut() {
                        *slot = dummy_cell.clone();
                    }
                }
                GcNode::Vec(v) => {
                    if let Ok(mut items) = v.try_borrow_mut() {
                        items.clear();
                    }
                }
                GcNode::MVar(m) => {
                    if let Ok(mut opt) = m.try_borrow_mut() {
                        *opt = None;
                    }
                }
                GcNode::FreeVec(_) | GcNode::Con(_) | GcNode::Fun(_) | GcNode::Err(_) => {}
            }
        }
    }
    drop(nodes);
    drop(dummy_cell);

    // Pass 5: drop weak pointers for newly freed objects and adapt the next threshold.
    g.cells.retain(|w| w.strong_count() > 0);
    g.refs.retain(|w| w.strong_count() > 0);
    g.vecs.retain(|w| w.strong_count() > 0);
    g.mvars.retain(|w| w.strong_count() > 0);

    let live_tracked = g.cells.len() + g.refs.len() + g.vecs.len() + g.mvars.len();
    g.allocs_since_gc = 0;
    g.threshold = (live_tracked.saturating_mul(2)).max(g.min_threshold);
    g.collections += 1;
    g.reclaimed += dead_count;
    dead_count
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::{Alt, Core, Lit, TopBind};
    use crate::interp::{BudgetExceeded, ConVal, Runtime, RtError, Thunk, Value};

    fn var(s: &str) -> Core {
        Core::Var(s.into())
    }
    fn int(n: i64) -> Core {
        Core::Lit(Lit::Int(n))
    }
    fn app(f: Core, a: Core) -> Core {
        Core::App(Box::new(f), Box::new(a))
    }
    fn lam(x: &str, body: Core) -> Core {
        Core::Lam(x.into(), Box::new(body))
    }
    fn prim(name: &str, args: Vec<Core>) -> Core {
        Core::Prim(name.into(), args)
    }
    fn let_rec(binds: Vec<(&str, Core)>, body: Core) -> Core {
        Core::Let(binds.into_iter().map(|(n, c)| (n.into(), c)).collect(), Box::new(body))
    }
    fn if_zero(x: &str, then_e: Core, else_e: Core) -> Core {
        Core::Case(
            Box::new(prim("==#", vec![var(x), int(0)])),
            "_c".into(),
            vec![Alt::Lit(Lit::Int(1), then_e), Alt::Default(else_e)],
        )
    }

    #[test]
    fn reclaims_recursive_local_closure_cycles() {
        // top: \n -> let go = \k -> if k == 0 then 0 else go (k - 1) in go n
        // outer: \m -> if m == 0 then 42 else seq (top 10) (outer (m - 1))
        let top = lam(
            "n",
            let_rec(
                vec![(
                    "go",
                    lam(
                        "k",
                        if_zero("k", int(0), app(var("go"), prim("-#", vec![var("k"), int(1)]))),
                    ),
                )],
                app(var("go"), var("n")),
            ),
        );
        let outer = lam(
            "m",
            if_zero(
                "m",
                int(42),
                prim(
                    "seq",
                    vec![
                        app(var("Main.top"), int(10)),
                        app(var("Main.outer"), prim("-#", vec![var("m"), int(1)])),
                    ],
                ),
            ),
        );
        let rt = Runtime::new(
            vec![
                TopBind { name: "Main.top".into(), body: top },
                TopBind { name: "Main.outer".into(), body: outer },
            ],
            "test".into(),
        );
        rt.set_gc_threshold(512);
        let f = rt.force(&rt.global("Main.outer").unwrap()).unwrap();
        let res = rt.apply(f, Rc::new(RefCell::new(Thunk::Done(Value::Int(2000))))).unwrap();
        assert!(matches!(res, Value::Int(42)));
        let stats_before_final = rt.gc_stats();
        assert!(stats_before_final.collections > 0, "automatic GC should have run");
        assert!(stats_before_final.reclaimed > 1000, "should have reclaimed recursive closure cycles");
        rt.collect_garbage();
        let stats_after = rt.gc_stats();
        assert!(
            stats_after.live_tracked < 64,
            "live tracked objects should be tiny after collection, got {}",
            stats_after.live_tracked
        );
    }

    #[test]
    fn reclaims_mutually_recursive_closures() {
        // mk: \n -> let even = \k -> if k == 0 then 1 else odd (k - 1)
        //               odd  = \k -> if k == 0 then 0 else even (k - 1)
        //           in even n
        let mk = lam(
            "n",
            let_rec(
                vec![
                    (
                        "even",
                        lam("k", if_zero("k", int(1), app(var("odd"), prim("-#", vec![var("k"), int(1)])))),
                    ),
                    (
                        "odd",
                        lam("k", if_zero("k", int(0), app(var("even"), prim("-#", vec![var("k"), int(1)])))),
                    ),
                ],
                app(var("even"), var("n")),
            ),
        );
        let rt = Runtime::new(vec![TopBind { name: "Main.mk".into(), body: mk }], "test".into());
        rt.set_gc_threshold(256);
        let f = rt.force(&rt.global("Main.mk").unwrap()).unwrap();
        for i in 0..500 {
            let v = rt.apply(f.clone(), Rc::new(RefCell::new(Thunk::Done(Value::Int(i % 20))))).unwrap();
            let expected = if (i % 20) % 2 == 0 { 1 } else { 0 };
            assert!(matches!(v, Value::Int(x) if x == expected));
        }
        rt.collect_garbage();
        assert_eq!(rt.gc_stats().live_tracked, 0);
        assert!(rt.gc_stats().reclaimed > 500);
    }

    #[test]
    fn reclaims_cyclic_data_knot() {
        // Main.takeSum: \n -> let xs = 1 : xs in sumN n xs
        // sumN: \n -> \ys -> if n == 0 then 0 else case ys of (h:t) -> h + sumN (n - 1) t
        let sum_n = lam(
            "n",
            lam(
                "ys",
                if_zero(
                    "n",
                    int(0),
                    Core::Case(
                        Box::new(var("ys")),
                        "_s".into(),
                        vec![Alt::Con(
                            "Builtin.:".into(),
                            vec!["h".into(), "t".into()],
                            prim(
                                "+#",
                                vec![
                                    var("h"),
                                    app(app(var("Main.sumN"), prim("-#", vec![var("n"), int(1)])), var("t")),
                                ],
                            ),
                        )],
                    ),
                ),
            ),
        );
        let take_sum = lam(
            "n",
            let_rec(
                vec![("xs", Core::Con("Builtin.:".into(), vec![int(1), var("xs")]))],
                app(app(var("Main.sumN"), var("n")), var("xs")),
            ),
        );
        let rt = Runtime::new(
            vec![
                TopBind { name: "Main.sumN".into(), body: sum_n },
                TopBind { name: "Main.takeSum".into(), body: take_sum },
            ],
            "test".into(),
        );
        rt.set_gc_threshold(128);
        let f = rt.force(&rt.global("Main.takeSum").unwrap()).unwrap();
        for _ in 0..200 {
            let v = rt.apply(f.clone(), Rc::new(RefCell::new(Thunk::Done(Value::Int(10))))).unwrap();
            assert!(matches!(v, Value::Int(10)));
        }
        rt.collect_garbage();
        assert_eq!(rt.gc_stats().live_tracked, 0);
        assert!(rt.gc_stats().reclaimed > 200);
    }

    #[test]
    fn reclaims_cyclic_ioref_vec_mvar() {
        let rt = Runtime::new(Vec::new(), "test".into());

        // 1. Direct & indirect IORef cycle
        let weak_ref = {
            let placeholder = Rc::new(RefCell::new(Thunk::Done(Value::Int(0))));
            let Value::Ref(r) = rt.new_ref(placeholder) else { unreachable!() };
            let con = Value::Con(Rc::new(ConVal {
                name: "Just",
                args: vec![Rc::new(RefCell::new(Thunk::Done(Value::Ref(r.clone()))))],
            }));
            *r.borrow_mut() = Rc::new(RefCell::new(Thunk::Done(con)));
            Rc::downgrade(&r)
        };
        assert_eq!(weak_ref.strong_count(), 1, "cycle should keep IORef alive before GC");
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_ref.strong_count(), 0, "GC should reclaim cyclic IORef");

        // 2. Cyclic Array (Value::Vec)
        let weak_vec = {
            let Value::Vec(v) = rt.new_vec(Vec::new()) else { unreachable!() };
            v.borrow_mut().push(Rc::new(RefCell::new(Thunk::Done(Value::Vec(v.clone())))));
            Rc::downgrade(&v)
        };
        assert_eq!(weak_vec.strong_count(), 1);
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_vec.strong_count(), 0, "GC should reclaim cyclic Vec");

        // 3. Cyclic MVar (Value::MVar)
        let weak_mvar = {
            let Value::MVar(m) = rt.new_mvar(None) else { unreachable!() };
            *m.borrow_mut() = Some(Rc::new(RefCell::new(Thunk::Done(Value::MVar(m.clone())))));
            Rc::downgrade(&m)
        };
        assert_eq!(weak_mvar.strong_count(), 1);
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_mvar.strong_count(), 0, "GC should reclaim cyclic MVar");

        assert_eq!(rt.gc_stats().live_tracked, 0);
    }

    #[test]
    fn reclaims_cyclic_raised_exception() {
        let rt = Runtime::new(Vec::new(), "test".into());
        let weak_cell = {
            let c = rt.new_thunk(Thunk::Blackhole);
            let exc_val = Value::Con(Rc::new(ConVal { name: "Exc", args: vec![c.clone()] }));
            *c.borrow_mut() = Thunk::Raise(Rc::new(RtError::Thrown(exc_val)));
            // While rooted, forcing raises the exception cleanly even across GC.
            rt.collect_garbage();
            assert!(matches!(rt.force(&c), Err(RtError::Thrown(_))));
            Rc::downgrade(&c)
        };
        assert_eq!(weak_cell.strong_count(), 1);
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_cell.strong_count(), 0);
    }

    #[test]
    fn preserves_externally_rooted_cycles() {
        let rt = Runtime::new(Vec::new(), "test".into());

        // Root held ONLY via Value::Con (an immutable wrapper around a mutable cyclic cell).
        let c = rt.new_thunk(Thunk::Blackhole);
        let con = Rc::new(ConVal {
            name: "Pair",
            args: vec![Rc::new(RefCell::new(Thunk::Done(Value::Int(99)))), c.clone()],
        });
        *c.borrow_mut() = Thunk::Done(Value::Con(con.clone()));
        let weak_c = Rc::downgrade(&c);
        drop(c); // Only `con` on our Rust stack roots the cycle!

        // Multiple GC passes must NOT touch `c` while `con` is alive on the stack.
        for _ in 0..3 {
            rt.collect_garbage();
            assert_eq!(weak_c.strong_count(), 1);
            let forced = rt.force(&con.args[1]).unwrap();
            match forced {
                Value::Con(inner) => {
                    assert_eq!(inner.name, "Pair");
                    assert!(matches!(rt.force(&inner.args[0]).unwrap(), Value::Int(99)));
                }
                _ => panic!("rooted cyclic cell was corrupted by GC"),
            }
        }

        // Once `con` is dropped, the cycle must be collected.
        drop(con);
        assert_eq!(weak_c.strong_count(), 1, "still cyclic before GC");
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_c.strong_count(), 0, "must be collected after external root drops");
    }

    #[test]
    fn preserves_stable_ptr_roots_until_freed() {
        let rt = Runtime::new(Vec::new(), "test".into());
        let (stable_idx, weak_c) = {
            let c = rt.new_thunk(Thunk::Blackhole);
            let con = Value::Con(Rc::new(ConVal {
                name: "Loop",
                args: vec![c.clone(), Rc::new(RefCell::new(Thunk::Done(Value::Int(777))))],
            }));
            *c.borrow_mut() = Thunk::Done(con);
            let mut table = rt.stable.borrow_mut();
            table.push(Some(c.clone()));
            (table.len() - 1, Rc::downgrade(&c))
        };

        // Rooted by `rt.stable`: must survive GC intact.
        rt.collect_garbage();
        assert_eq!(weak_c.strong_count(), 2); // `rt.stable` + self-cycle
        let cell = rt.stable.borrow()[stable_idx].clone().unwrap();
        match rt.force(&cell).unwrap() {
            Value::Con(k) => assert!(matches!(rt.force(&k.args[1]).unwrap(), Value::Int(777))),
            _ => panic!("stable-rooted cyclic cell was corrupted"),
        }
        drop(cell);

        // Free stable pointer: cycle is now unreachable and must be collected.
        rt.stable.borrow_mut()[stable_idx] = None;
        assert_eq!(weak_c.strong_count(), 1);
        assert!(rt.collect_garbage() > 0);
        assert_eq!(weak_c.strong_count(), 0);
    }

    #[test]
    fn aggressive_gc_threshold_stress_test() {
        // Compute sum of 1..=500 via local recursive functions building a lazy list and strictly
        // folding it, with GC triggering every 8 allocations!
        let work = lam(
            "n",
            let_rec(
                vec![
                    (
                        "build",
                        lam(
                            "i",
                            if_zero(
                                "i",
                                Core::Con("Builtin.[]".into(), vec![]),
                                Core::Con(
                                    "Builtin.:".into(),
                                    vec![var("i"), app(var("build"), prim("-#", vec![var("i"), int(1)]))],
                                ),
                            ),
                        ),
                    ),
                    (
                        "fold",
                        lam(
                            "acc",
                            lam(
                                "xs",
                                Core::Case(
                                    Box::new(var("xs")),
                                    "_f".into(),
                                    vec![
                                        Alt::Con(
                                            "Builtin.:".into(),
                                            vec!["h".into(), "t".into()],
                                            Core::Case(
                                                Box::new(prim("+#", vec![var("acc"), var("h")])),
                                                "acc1".into(),
                                                vec![Alt::Default(app(
                                                    app(var("fold"), var("acc1")),
                                                    var("t"),
                                                ))],
                                            ),
                                        ),
                                        Alt::Default(var("acc")),
                                    ],
                                ),
                            ),
                        ),
                    ),
                ],
                app(app(var("fold"), int(0)), app(var("build"), var("n"))),
            ),
        );
        let rt = Runtime::new(vec![TopBind { name: "Main.work".into(), body: work }], "test".into());
        rt.set_gc_threshold(8);
        let f = rt.force(&rt.global("Main.work").unwrap()).unwrap();
        let res = rt.apply(f, Rc::new(RefCell::new(Thunk::Done(Value::Int(500))))).unwrap();
        assert!(matches!(res, Value::Int(125250)));
        assert!(rt.gc_stats().collections >= 20);
        rt.collect_garbage();
        assert_eq!(rt.gc_stats().live_tracked, 0);
    }

    #[test]
    fn budget_exceeded_cleans_up_cycles_on_unwind() {
        let loop_fn = lam(
            "n",
            let_rec(
                vec![(
                    "go",
                    lam("k", if_zero("k", int(0), app(var("go"), prim("-#", vec![var("k"), int(1)])))),
                )],
                app(var("go"), var("n")),
            ),
        );
        crate::interp::track_cells(200);
        let weak_probe: Rc<RefCell<Option<Weak<RefCell<Thunk>>>>> = Rc::new(RefCell::new(None));
        let probe_clone = weak_probe.clone();
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || {
            let rt = Runtime::new(vec![TopBind { name: "Main.loop".into(), body: loop_fn }], "test".into());
            // Create a cyclic cell before hitting the budget.
            let c = rt.new_thunk(Thunk::Blackhole);
            let con = Value::Con(Rc::new(ConVal { name: "C", args: vec![c.clone()] }));
            *c.borrow_mut() = Thunk::Done(con);
            *probe_clone.borrow_mut() = Some(Rc::downgrade(&c));
            drop(c);
            let f = rt.force(&rt.global("Main.loop").unwrap()).unwrap();
            let _ = rt.apply(f, Rc::new(RefCell::new(Thunk::Done(Value::Int(10_000)))));
        }));
        crate::interp::free_tracked();
        assert!(res.err().is_some_and(|p| p.is::<BudgetExceeded>()));
        let w = weak_probe.borrow().as_ref().unwrap().clone();
        assert_eq!(w.strong_count(), 0, "Runtime::drop must break cycles even on BudgetExceeded unwind");
    }

    #[test]
    fn streaming_lazy_list_runs_in_bounded_memory() {
        // Streaming consumer over a lazily generated list of 50,000 elements via recursive local
        // closures: verifies flat thunks + dead-slot clearing + cycle GC keep live heap tiny.
        let stream_sum = lam(
            "n",
            let_rec(
                vec![
                    (
                        "enumFromTo",
                        lam(
                            "i",
                            Core::Case(
                                Box::new(prim(">#", vec![var("i"), var("n")])),
                                "_c".into(),
                                vec![
                                    Alt::Lit(Lit::Int(1), Core::Con("Builtin.[]".into(), vec![])),
                                    Alt::Default(Core::Con(
                                        "Builtin.:".into(),
                                        vec![var("i"), app(var("enumFromTo"), prim("+#", vec![var("i"), int(1)]))],
                                    )),
                                ],
                            ),
                        ),
                    ),
                    (
                        "lenAcc",
                        lam(
                            "acc",
                            lam(
                                "xs",
                                Core::Case(
                                    Box::new(var("xs")),
                                    "_s".into(),
                                    vec![
                                        Alt::Con(
                                            "Builtin.:".into(),
                                            vec!["_h".into(), "t".into()],
                                            Core::Case(
                                                Box::new(prim("+#", vec![var("acc"), int(1)])),
                                                "acc1".into(),
                                                vec![Alt::Default(app(app(var("lenAcc"), var("acc1")), var("t")))],
                                            ),
                                        ),
                                        Alt::Default(var("acc")),
                                    ],
                                ),
                            ),
                        ),
                    ),
                ],
                app(app(var("lenAcc"), int(0)), app(var("enumFromTo"), int(1))),
            ),
        );
        let rt = Runtime::new(
            vec![TopBind { name: "Main.streamSum".into(), body: stream_sum }],
            "test".into(),
        );
        rt.set_gc_threshold(4096);
        let f = rt.force(&rt.global("Main.streamSum").unwrap()).unwrap();
        let res = rt.apply(f, Rc::new(RefCell::new(Thunk::Done(Value::Int(50_000))))).unwrap();
        assert!(matches!(res, Value::Int(50_000)));
        // Even BEFORE explicit final collection, live tracked objects must stay O(1) (tiny),
        // proving neither consumed list cells nor dead frame slots accumulate.
        let stats_mid = rt.gc_stats();
        assert!(
            stats_mid.live_tracked < 1024,
            "streaming 50k elements should keep live_tracked bounded, got {}",
            stats_mid.live_tracked
        );
        rt.collect_garbage();
        assert_eq!(rt.gc_stats().live_tracked, 0);
    }
}
