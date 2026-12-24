//! Static reference tables: which collectable globals (CAFs, and functions whose code can reach
//! one) the code of a body, or the code after a return point, may still load. The collector
//! (`machine::caf`) keeps a CAF's value only while some live object, frame or running code has it
//! in its table; see `target/realworld/notes/caf-gc.md`.

use crate::fx::FxHashMap as HashMap;
use std::rc::Rc;

use super::stg::{Atom, SAlt, SBind, SClosure, SExpr, SGlobal, SProgram};

/// A set of global indices, sorted, without repeats.
pub type Set = Rc<[u32]>;

/// Deduplicated, sorted global indices mentioned anywhere in `gl` (closure or worker).
pub(crate) fn global_mentions(gl: &SGlobal) -> Vec<u32> {
    let mut refs = Vec::new();
    closure_mentions(&gl.closure, &mut refs);
    if let Some((w, _)) = &gl.worker {
        closure_mentions(w, &mut refs);
    }
    refs.sort_unstable();
    refs.dedup();
    refs
}

/// Core graph reachability for `collectable`, parameterized by per-global arities and
/// deduplicated mention lists so the fast-path unit cache can compute identical collectability
/// without materializing `SGlobal`s for cache-hit units.
pub(crate) fn collectable_from_mentions(
    n: usize,
    arities: &[u32],
    all_refs: &[Vec<u32>],
    is_static: impl Fn(u32) -> bool,
    permanent: &[u32],
) -> Vec<bool> {
    let mut is_perm = vec![false; n];
    for &p in permanent {
        if (p as usize) < n {
            is_perm[p as usize] = true;
        }
    }
    let mut users: Vec<Vec<u32>> = vec![Vec::new(); n];
    let mut out = vec![false; n];
    let mut work = Vec::new();
    for gi in 0..n {
        for &r in &all_refs[gi] {
            if (r as usize) < n {
                users[r as usize].push(gi as u32);
            }
        }
        let caf = arities[gi] == 0 && !is_static(gi as u32);
        if caf && !is_perm[gi] {
            out[gi] = true;
            work.push(gi as u32);
        }
    }
    while let Some(g) = work.pop() {
        for &u in &users[g as usize] {
            let ui = u as usize;
            if !out[ui] && !is_perm[ui] {
                out[ui] = true;
                work.push(u);
            }
        }
    }
    out
}

/// The globals whose slots the collector may reset: CAFs (arity-0 globals that are not static
/// cells, `is_static`) and the functions whose code mentions a collectable global, directly or
/// through other globals. The runtime's own globals (`permanent`) are always roots, so they are
/// never collectable and reaching them needs no table entry.
pub fn collectable(prog: &SProgram, is_static: impl Fn(u32) -> bool, permanent: &[u32]) -> Vec<bool> {
    let n = prog.globals.len();
    let all_refs: Vec<Vec<u32>> = if n >= 512 && crate::pool::max_threads() > 1 {
        crate::pool::par_map_chunks(&prog.globals, 64, 256, |_, chunk| {
            chunk.iter().map(global_mentions).collect::<Vec<_>>()
        })
        .into_iter()
        .flatten()
        .collect()
    } else {
        prog.globals.iter().map(global_mentions).collect()
    };
    let arities: Vec<u32> = prog.globals.iter().map(|gl| gl.closure.arity).collect();
    collectable_from_mentions(n, &arities, &all_refs, is_static, permanent)
}

/// Every global a closure mentions, nested closures included.
fn closure_mentions(c: &SClosure, out: &mut Vec<u32>) {
    atoms_mentions(&c.captures, out);
    expr_mentions(&c.body, out);
}

fn atoms_mentions(atoms: &[Atom], out: &mut Vec<u32>) {
    for a in atoms {
        if let Atom::Global(g) = a {
            out.push(*g);
        }
    }
}

fn expr_mentions(e: &SExpr, out: &mut Vec<u32>) {
    match e {
        SExpr::Atom(a) => atoms_mentions(std::slice::from_ref(a), out),
        SExpr::App(f, args) => {
            atoms_mentions(std::slice::from_ref(f), out);
            atoms_mentions(args, out);
        }
        SExpr::CallWorker(g, args) => {
            out.push(*g);
            atoms_mentions(args, out);
        }
        SExpr::Con(_, args) | SExpr::SumRet(_, args) | SExpr::Prim(_, args) | SExpr::Jump(_, args) => {
            atoms_mentions(args, out)
        }
        SExpr::Let(binds, body) => {
            for (_, b) in binds {
                match b {
                    SBind::Closure(c) => closure_mentions(c, out),
                    SBind::Con(_, args) => atoms_mentions(args, out),
                    SBind::BoxRaw(_) => {}
                }
            }
            expr_mentions(body, out);
        }
        SExpr::Case(s, _, alts) => {
            expr_mentions(s, out);
            for a in alts {
                expr_mentions(alt_body(a), out);
            }
        }
        SExpr::Closure(c) => closure_mentions(c, out),
        SExpr::Fail(_) => {}
        SExpr::Join(_, _, rhs, body) => {
            expr_mentions(rhs, out);
            expr_mentions(body, out);
        }
    }
}

fn alt_body(a: &SAlt) -> &SExpr {
    match a {
        SAlt::Con(_, _, b) | SAlt::SumTag(_, _, b) | SAlt::Lit(_, b) | SAlt::Default(b) => b,
    }
}

/// The union of sorted sets.
pub fn union(a: &[u32], b: &[u32]) -> Vec<u32> {
    let mut v = Vec::with_capacity(a.len() + b.len());
    let (mut i, mut j) = (0, 0);
    while i < a.len() && j < b.len() {
        match a[i].cmp(&b[j]) {
            std::cmp::Ordering::Less => {
                v.push(a[i]);
                i += 1;
            }
            std::cmp::Ordering::Greater => {
                v.push(b[j]);
                j += 1;
            }
            std::cmp::Ordering::Equal => {
                v.push(a[i]);
                i += 1;
                j += 1;
            }
        }
    }
    v.extend_from_slice(&a[i..]);
    v.extend_from_slice(&b[j..]);
    v
}

fn set_of(mut v: Vec<u32>) -> Set {
    v.sort_unstable();
    v.dedup();
    v.into()
}

/// The tables of one body being generated: the collectable globals of its join points (closed
/// over jumps) and, memoised, of its case alternatives and nested closures.
#[derive(Default)]
pub struct BodySrt {
    joins: HashMap<u32, Set>,
    /// By the address of an alternatives slice.
    memo: HashMap<usize, Set>,
    /// By the address of a nested closure.
    closures: HashMap<usize, Set>,
    /// By the address of a compound expression.
    nodes: HashMap<usize, Set>,
}

impl BodySrt {
    /// The tables of the body of `c`, and the set of the whole body.
    pub fn new(c: &SClosure, coll: &[bool]) -> (BodySrt, Set) {
        let mut s = BodySrt::default();
        // Join points: the globals of each right-hand side (D) and the join points it jumps to
        // (E), then closed over E.
        let mut direct: HashMap<u32, Vec<u32>> = HashMap::default();
        let mut jumps: HashMap<u32, Vec<u32>> = HashMap::default();
        s.joins_of(&c.body, None, coll, &mut direct, &mut jumps);
        if !direct.is_empty() {
            let ids: Vec<u32> = direct.keys().copied().collect();
            let mut sets: HashMap<u32, Vec<u32>> = direct.into_iter().map(|(k, v)| (k, set_of(v).to_vec())).collect();
            loop {
                let mut changed = false;
                for &j in &ids {
                    let Some(targets) = jumps.get(&j) else { continue };
                    let mut acc = sets[&j].clone();
                    for t in targets {
                        if let Some(ts) = sets.get(t) {
                            acc = union(&acc, ts);
                        }
                    }
                    if acc.len() != sets[&j].len() {
                        sets.insert(j, acc);
                        changed = true;
                    }
                }
                if !changed {
                    break;
                }
            }
            s.joins = sets.into_iter().map(|(k, v)| (k, v.into())).collect();
        }
        let mut all = Vec::new();
        s.expr(&c.body, coll, &mut all);
        (s, set_of(all))
    }

    /// The globals of a nested closure's code (its own body's set).
    fn closure(&mut self, c: &SClosure, coll: &[bool]) -> Set {
        let key = c as *const SClosure as usize;
        if let Some(v) = self.closures.get(&key) {
            return v.clone();
        }
        let (_, set) = BodySrt::new(c, coll);
        self.closures.insert(key, set.clone());
        set
    }

    fn joins_of(
        &mut self,
        e: &SExpr,
        cur: Option<u32>,
        coll: &[bool],
        direct: &mut HashMap<u32, Vec<u32>>,
        jumps: &mut HashMap<u32, Vec<u32>>,
    ) {
        let add = |out: &mut HashMap<u32, Vec<u32>>, atoms: &[Atom]| {
            if let Some(j) = cur {
                let d = out.entry(j).or_default();
                for a in atoms {
                    if let Atom::Global(g) = a {
                        if coll.get(*g as usize).copied().unwrap_or(false) {
                            d.push(*g);
                        }
                    }
                }
            }
        };
        match e {
            SExpr::Atom(a) => add(direct, std::slice::from_ref(a)),
            SExpr::App(f, args) => {
                add(direct, std::slice::from_ref(f));
                add(direct, args);
            }
            SExpr::CallWorker(g, args) => {
                add(direct, &[Atom::Global(*g)]);
                add(direct, args);
            }
            SExpr::Con(_, args) | SExpr::SumRet(_, args) | SExpr::Prim(_, args) => add(direct, args),
            SExpr::Jump(j, args) => {
                add(direct, args);
                if let Some(c) = cur {
                    jumps.entry(c).or_default().push(*j);
                }
            }
            SExpr::Let(binds, body) => {
                for (_, b) in binds {
                    match b {
                        SBind::Closure(c) => {
                            add(direct, &c.captures);
                            let set = self.closure(c, coll);
                            if let Some(j) = cur {
                                direct.entry(j).or_default().extend_from_slice(&set);
                            }
                        }
                        SBind::Con(_, args) => add(direct, args),
                        SBind::BoxRaw(_) => {}
                    }
                }
                self.joins_of(body, cur, coll, direct, jumps);
            }
            SExpr::Case(s, _, alts) => {
                self.joins_of(s, cur, coll, direct, jumps);
                for a in alts {
                    self.joins_of(alt_body(a), cur, coll, direct, jumps);
                }
            }
            SExpr::Closure(c) => {
                add(direct, &c.captures);
                let set = self.closure(c, coll);
                if let Some(j) = cur {
                    direct.entry(j).or_default().extend_from_slice(&set);
                }
            }
            SExpr::Fail(_) => {}
            SExpr::Join(j, _, rhs, body) => {
                direct.entry(*j).or_default();
                self.joins_of(rhs, Some(*j), coll, direct, jumps);
                self.joins_of(body, cur, coll, direct, jumps);
            }
        }
    }

    fn atoms(atoms: &[Atom], coll: &[bool], out: &mut Vec<u32>) {
        for a in atoms {
            if let Atom::Global(g) = a {
                if coll.get(*g as usize).copied().unwrap_or(false) {
                    out.push(*g);
                }
            }
        }
    }

    /// Pushes the collectable globals the code of `e` may load (repeats allowed).
    pub fn expr(&mut self, e: &SExpr, coll: &[bool], out: &mut Vec<u32>) {
        match e {
            SExpr::Let(..) | SExpr::Case(..) | SExpr::Join(..) => {
                let set = self.node(e, coll);
                out.extend_from_slice(&set);
            }
            _ => self.direct(e, coll, out),
        }
    }

    /// The collectable globals the code of `e` may load (memoised for compound expressions).
    pub fn node(&mut self, e: &SExpr, coll: &[bool]) -> Set {
        let key = e as *const SExpr as usize;
        if let Some(v) = self.nodes.get(&key) {
            return v.clone();
        }
        let mut out = Vec::new();
        self.direct(e, coll, &mut out);
        let set = set_of(out);
        if matches!(e, SExpr::Let(..) | SExpr::Case(..) | SExpr::Join(..)) {
            self.nodes.insert(key, set.clone());
        }
        set
    }

    fn direct(&mut self, e: &SExpr, coll: &[bool], out: &mut Vec<u32>) {
        match e {
            SExpr::Atom(a) => Self::atoms(std::slice::from_ref(a), coll, out),
            SExpr::App(f, args) => {
                Self::atoms(std::slice::from_ref(f), coll, out);
                Self::atoms(args, coll, out);
            }
            SExpr::CallWorker(g, args) => {
                Self::atoms(&[Atom::Global(*g)], coll, out);
                Self::atoms(args, coll, out);
            }
            SExpr::Con(_, args) | SExpr::SumRet(_, args) | SExpr::Prim(_, args) => {
                Self::atoms(args, coll, out)
            }
            SExpr::Jump(j, args) => {
                Self::atoms(args, coll, out);
                if let Some(s) = self.joins.get(j) {
                    out.extend_from_slice(s);
                }
            }
            SExpr::Let(binds, body) => {
                for (_, b) in binds {
                    match b {
                        SBind::Closure(c) => {
                            Self::atoms(&c.captures, coll, out);
                            let set = self.closure(c, coll);
                            out.extend_from_slice(&set);
                        }
                        SBind::Con(_, args) => Self::atoms(args, coll, out),
                        SBind::BoxRaw(_) => {}
                    }
                }
                self.expr(body, coll, out);
            }
            SExpr::Case(s, _, alts) => {
                self.expr(s, coll, out);
                let set = self.alts(alts, coll);
                out.extend_from_slice(&set);
            }
            SExpr::Closure(c) => {
                Self::atoms(&c.captures, coll, out);
                let set = self.closure(c, coll);
                out.extend_from_slice(&set);
            }
            SExpr::Fail(_) => {}
            // The right-hand side runs only by a jump, which adds its set.
            SExpr::Join(_, _, _, body) => self.expr(body, coll, out),
        }
    }

    /// The collectable globals the code of some case alternatives may load.
    pub fn alts(&mut self, alts: &[SAlt], coll: &[bool]) -> Set {
        let key = alts.as_ptr() as usize;
        if let Some(v) = self.memo.get(&key) {
            return v.clone();
        }
        let mut out = Vec::new();
        for a in alts {
            self.expr(alt_body(a), coll, &mut out);
        }
        let set = set_of(out);
        self.memo.insert(key, set.clone());
        set
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::native::stg::SGlobal;

    fn clo(arity: u32, body: SExpr) -> SClosure {
        SClosure {
            arity,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: arity + 2,
            nraw: 0,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            ret_raw: false,
            ret_tuple: None,
            ret_sum: None,
            uses_closure: false,
            single_entry: false,
            whnf_params: 0,
            body,
        }
    }

    fn prog(globals: Vec<SClosure>) -> SProgram {
        SProgram {
            globals: globals.into_iter().enumerate().map(|(i, c)| SGlobal { name: format!("M.g{i}"), closure: c, worker: None }).collect(),
            index: HashMap::default(),
            con_raw: HashMap::default(),
            con_tags: HashMap::default(),
            con_groups: Vec::new(),
        }
    }

    #[test]
    fn collectable_globals_are_cafs_and_what_reaches_them() {
        // g0 = CAF; g1 x = g0; g2 x = g1 x; g3 x = x (reaches nothing); g4 = static; g5 = rts CAF.
        let p = prog(vec![
            clo(0, SExpr::App(Atom::Global(3), vec![Atom::Lit(super::super::stg::SLit::Int(1))])),
            clo(1, SExpr::Atom(Atom::Global(0))),
            clo(1, SExpr::App(Atom::Global(1), vec![Atom::Slot(1)])),
            clo(1, SExpr::Atom(Atom::Slot(1))),
            clo(0, SExpr::Con("Builtin.[]".into(), vec![])),
            clo(0, SExpr::Atom(Atom::Global(2))),
        ]);
        let c = collectable(&p, |g| g == 4, &[5]);
        assert_eq!(c, vec![true, true, true, false, false, false]);
    }

    #[test]
    fn return_point_sets_follow_alternatives_and_join_points() {
        // \x -> join j = g2 in case f x of { A -> g1; B -> jump j }
        let alts = vec![
            SAlt::Con("A".into(), vec![], SExpr::Atom(Atom::Global(1))),
            SAlt::Con("B".into(), vec![], SExpr::Jump(7, vec![])),
        ];
        let body = SExpr::Join(
            7,
            vec![],
            Box::new(SExpr::Atom(Atom::Global(2))),
            Box::new(SExpr::Case(Box::new(SExpr::App(Atom::Global(0), vec![Atom::Slot(1)])), 2, alts)),
        );
        let c = clo(1, body);
        let coll = vec![true, true, true];
        let (mut s, all) = BodySrt::new(&c, &coll);
        assert_eq!(&*all, &[0, 1, 2]);
        let SExpr::Join(_, _, _, b) = &c.body else { unreachable!() };
        let SExpr::Case(_, _, alts) = b.as_ref() else { unreachable!() };
        assert_eq!(&*s.alts(alts, &coll), &[1, 2]);
    }
}
