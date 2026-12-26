//! Types, predicates, schemes, and unification with levels for generalisation.

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::rc::Rc;

pub const ARROW: &str = "Builtin.->";
pub const LIST: &str = "Builtin.[]";
pub const FUN: &str = "GHC.Prim.FUN";
pub const MULT_ONE: &str = "GHC.Types.'One";
pub const MULT_MANY: &str = "GHC.Types.'Many";
pub const KIND_SIG: &str = "Builtin.::";

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Ty {
    /// A type constructor by global name.
    Con(String),
    /// An application. The parts are shared: a type is copied often (a unification variable's
    /// solution, each pruning), and a large one (a derived `Rep`) must not be copied whole.
    App(Rc<Ty>, Rc<Ty>),
    /// A unification variable.
    Meta(u32),
    /// A rigid type variable from a signature; the id makes it unique.
    Skol(u32, String),
    /// A quantified variable of a scheme, by index.
    Gen(u32),
    /// A constrained type in argument position, `C a => t` (rank-N): a value of it is a
    /// function of the dictionaries of its predicates.
    Qual(Vec<Pred>, Rc<Ty>),
    /// A variable bound by a nested `forall` (rank-N), by a unique id.
    Bound(u32),
    /// A nested `forall ids. preds => t`: a polymorphic type, instantiated where it is used
    /// and skolemised where it is checked against.
    Forall(Vec<u32>, Vec<Pred>, Rc<Ty>),
    /// A visible dependent quantifier `forall id -> t` (`RequiredTypeArguments`): takes an
    /// explicit type argument in term position (erased at runtime).
    ForallVis(u32, Rc<Ty>),
}

impl Ty {
    pub(super) fn first_polymorphic_component(&self) -> Option<&Ty> {
        match self {
            Ty::Forall(ids, preds, _) if !ids.is_empty() || !preds.is_empty() => Some(self),
            Ty::ForallVis(..) => Some(self),
            Ty::Qual(preds, _) if !preds.is_empty() => Some(self),
            Ty::Forall(_, _, body) | Ty::Qual(_, body) => body.first_polymorphic_component(),
            Ty::App(f, a) => f.first_polymorphic_component().or_else(|| a.first_polymorphic_component()),
            _ => None,
        }
    }

    pub fn con(name: &str) -> Ty {
        Ty::Con(name.to_string())
    }

    pub fn app(f: Ty, a: Ty) -> Ty {
        Ty::App(Rc::new(f), Rc::new(a))
    }

    pub fn apps(head: Ty, args: Vec<Ty>) -> Ty {
        args.into_iter().fold(head, Ty::app)
    }

    pub fn fun(a: Ty, b: Ty) -> Ty {
        Ty::app(Ty::app(Ty::con(ARROW), a), b)
    }

    /// Function arrow with explicit multiplicity `a %m -> b`.
    /// Canonicalises `'Many` to the built-in `ARROW` for zero overhead on unrestricted code.
    pub fn mult_fun(m: Ty, a: Ty, b: Ty) -> Ty {
        if m.is_mult_many() {
            Ty::fun(a, b)
        } else {
            Ty::app(Ty::app(Ty::app(Ty::con(FUN), m), a), b)
        }
    }

    pub fn is_mult_one(&self) -> bool {
        matches!(self, Ty::Con(c) if c == MULT_ONE)
    }

    pub fn is_mult_many(&self) -> bool {
        matches!(self, Ty::Con(c) if c == MULT_MANY)
    }

    pub fn funs(args: Vec<Ty>, res: Ty) -> Ty {
        args.into_iter().rev().fold(res, |acc, a| Ty::fun(a, acc))
    }

    pub fn list(a: Ty) -> Ty {
        Ty::app(Ty::con(LIST), a)
    }

    /// The constructor of an `n`-tuple: unit for 0, `(,)` for 2, and so on.
    pub fn tuple_con(n: usize) -> String {
        if n == 0 {
            "Builtin.()".to_string()
        } else if n == 1 {
            "Builtin.(1)".to_string()
        } else {
            format!("Builtin.({})", ",".repeat(n - 1))
        }
    }

    pub fn tuple(elems: Vec<Ty>) -> Ty {
        let n = elems.len();
        Ty::apps(Ty::Con(Ty::tuple_con(n)), elems)
    }

    /// Splits `a -> b` or `a %m -> b`.
    pub fn as_fun(&self) -> Option<(&Ty, &Ty)> {
        if let Ty::App(f, b) = self {
            if let Ty::App(arrow, a) = f.as_ref() {
                if matches!(arrow.as_ref(), Ty::Con(c) if c == ARROW) {
                    return Some((a, b));
                }
                if let Ty::App(fun_con, _) = arrow.as_ref() {
                    if matches!(fun_con.as_ref(), Ty::Con(c) if c == FUN) {
                        return Some((a, b));
                    }
                }
            }
        }
        None
    }

    /// Splits `a -> b` (multiplicity `'Many`) or `a %m -> b` (multiplicity `m`).
    pub fn as_fun_mult(&self) -> Option<(Ty, &Ty, &Ty)> {
        let (m, a, b) = self.as_fun_mult_opt()?;
        Some((m.cloned().unwrap_or_else(|| Ty::con(MULT_MANY)), a, b))
    }

    /// Zero-allocation variant of `as_fun_mult`: returns `None` for standard `->` (`'Many`)
    /// and `Some(m)` for an explicit `FUN m a b` arrow.
    #[inline]
    pub fn as_fun_mult_opt(&self) -> Option<(Option<&Ty>, &Ty, &Ty)> {
        if let Ty::App(f, b) = self {
            if let Ty::App(arrow, a) = f.as_ref() {
                if matches!(arrow.as_ref(), Ty::Con(c) if c == ARROW) {
                    return Some((None, a, b));
                }
                if let Ty::App(fun_con, m) = arrow.as_ref() {
                    if matches!(fun_con.as_ref(), Ty::Con(c) if c == FUN) {
                        return Some((Some(m.as_ref()), a, b));
                    }
                }
            }
        }
        None
    }

    /// A kind-annotated type `(t :: k)`, used to preserve applied data-kind annotations
    /// (e.g. `Method_CustomMethod s :: Method f t`) across type family reduction.
    pub fn kind_sig(ty: Ty, kind: Ty) -> Ty {
        Ty::app(Ty::app(Ty::con(KIND_SIG), ty), kind)
    }

    /// Splits a kind-annotated type `(t :: k)`.
    pub fn as_kind_sig(&self) -> Option<(&Ty, &Ty)> {
        if let Ty::App(f, k) = self {
            if let Ty::App(tag, t) = f.as_ref() {
                if **tag == Ty::con(KIND_SIG) {
                    return Some((t, k));
                }
            }
        }
        None
    }

    /// Strips any outer `(t :: k)` kind-annotation wrappers.
    pub fn strip_kind_sig(&self) -> &Ty {
        let mut cur = self;
        while let Some((inner, _)) = cur.as_kind_sig() {
            cur = inner;
        }
        cur
    }

    /// Outermost head of a type application chain (transparent to `(t :: k)` wrappers),
    /// without allocating a `Vec` of arguments.
    pub fn spine_head(&self) -> &Ty {
        let mut t = self;
        loop {
            if let Some((inner, _)) = t.as_kind_sig() {
                t = inner;
                continue;
            }
            if let Ty::App(f, _) = t {
                t = f;
            } else {
                return t;
            }
        }
    }

    /// Head and arguments of a type application chain (transparent to `(t :: k)` wrappers).
    pub fn split_apps(&self) -> (&Ty, Vec<&Ty>) {
        let mut args = Vec::new();
        let mut t = self;
        loop {
            if let Some((inner, _)) = t.as_kind_sig() {
                t = inner;
                continue;
            }
            if let Ty::App(f, a) = t {
                args.push(a.as_ref());
                t = f;
            } else {
                break;
            }
        }
        args.reverse();
        (t, args)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Pred {
    pub class: String,
    pub args: Vec<Ty>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Scheme {
    pub nvars: u32,
    /// Names of the quantified variables, for messages.
    pub names: Vec<String>,
    /// Indices of specified variables in visible type application order.
    pub visible: Vec<u32>,
    pub preds: Vec<Pred>,
    pub ty: Ty,
    /// Quantified variable indices statically known to have lifted kind `Type`.
    pub lifted_vars: Vec<u32>,
}

impl Scheme {
    pub fn mono(ty: Ty) -> Scheme {
        Scheme {
            nvars: 0,
            names: Vec::new(),
            visible: Vec::new(),
            preds: Vec::new(),
            ty,
            lifted_vars: Vec::new(),
        }
    }

    /// Polymorphic error scheme (`forall a. a`) assigned to failed unsigned bindings so
    /// downstream uses do not trigger cascading secondary type errors.
    pub fn error() -> Scheme {
        Scheme {
            nvars: 1,
            names: vec!["a".into()],
            visible: Vec::new(),
            preds: Vec::new(),
            ty: Ty::Gen(0),
            lifted_vars: Vec::new(),
        }
    }
}

/// Substitutes `Gen(i)` by `args[i]` throughout a type.
pub fn subst_gen(t: &Ty, args: &[Ty]) -> Ty {
    match t {
        Ty::Gen(i) => args.get(*i as usize).cloned().unwrap_or(Ty::Gen(*i)),
        Ty::App(f, a) => {
            let (f2, a2) = (subst_gen_rc(f, args), subst_gen_rc(a, args));
            if matches!(f2.as_ref(), Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                Ty::con(ARROW)
            } else {
                Ty::App(f2, a2)
            }
        }
        Ty::Qual(ps, b) => Ty::Qual(ps.iter().map(|p| subst_gen_pred(p, args)).collect(), subst_gen_rc(b, args)),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids.clone(),
            ps.iter().map(|p| subst_gen_pred(p, args)).collect(),
            subst_gen_rc(b, args),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, subst_gen_rc(b, args)),
        other => other.clone(),
    }
}

/// Substitute a shared part without rebuilding branches that contain no replaced
/// variables. Types are immutable; each instantiation still supplies fresh metas.
fn subst_gen_rc(t: &Rc<Ty>, args: &[Ty]) -> Rc<Ty> {
    match &**t {
        Ty::Con(_) | Ty::Meta(_) | Ty::Skol(..) | Ty::Bound(_) => t.clone(),
        Ty::Gen(i) if args.get(*i as usize).is_none() => t.clone(),
        Ty::App(f, a) => {
            let (f2, a2) = (subst_gen_rc(f, args), subst_gen_rc(a, args));
            if matches!(f2.as_ref(), Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                Rc::new(Ty::con(ARROW))
            } else if Rc::ptr_eq(f, &f2) && Rc::ptr_eq(a, &a2) {
                t.clone()
            } else {
                Rc::new(Ty::App(f2, a2))
            }
        }
        _ => Rc::new(subst_gen(t, args)),
    }
}

/// Replaces the bound variables `ids` of a nested `forall` by `tys`.
pub fn subst_bound(t: &Ty, ids: &[u32], tys: &[Ty]) -> Ty {
    match t {
        Ty::Bound(i) => match ids.iter().position(|x| x == i) {
            Some(k) => tys[k].clone(),
            None => t.clone(),
        },
        Ty::App(f, a) => {
            let f2 = subst_bound(f, ids, tys);
            let a2 = subst_bound(a, ids, tys);
            if matches!(&f2, Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                Ty::con(ARROW)
            } else {
                Ty::app(f2, a2)
            }
        }
        Ty::Qual(ps, b) => Ty::Qual(ps.iter().map(|p| subst_bound_pred(p, ids, tys)).collect(), Rc::new(subst_bound(b, ids, tys))),
        Ty::Forall(is, ps, b) => {
            // An inner quantifier of the same variable shadows it (a synonym's `forall`, expanded
            // twice in one type, binds the same variable twice).
            if ids.iter().any(|i| is.contains(i)) {
                let (ids2, tys2): (Vec<u32>, Vec<Ty>) =
                    ids.iter().zip(tys).filter(|(i, _)| !is.contains(i)).map(|(i, t)| (*i, t.clone())).unzip();
                return Ty::Forall(
                    is.clone(),
                    ps.iter().map(|p| subst_bound_pred(p, &ids2, &tys2)).collect(),
                    Rc::new(subst_bound(b, &ids2, &tys2)),
                );
            }
            Ty::Forall(is.clone(), ps.iter().map(|p| subst_bound_pred(p, ids, tys)).collect(), Rc::new(subst_bound(b, ids, tys)))
        }
        Ty::ForallVis(i, b) => {
            if ids.contains(i) {
                let (ids2, tys2): (Vec<u32>, Vec<Ty>) =
                    ids.iter().zip(tys).filter(|(x, _)| *x != i).map(|(x, t)| (*x, t.clone())).unzip();
                return Ty::ForallVis(*i, Rc::new(subst_bound(b, &ids2, &tys2)));
            }
            Ty::ForallVis(*i, Rc::new(subst_bound(b, ids, tys)))
        }
        other => other.clone(),
    }
}

pub fn subst_bound_pred(p: &Pred, ids: &[u32], tys: &[Ty]) -> Pred {
    Pred {
        class: p.class.clone(),
        args: p.args.iter().map(|a| subst_bound(a, ids, tys)).collect(),
    }
}

pub fn subst_gen_pred(p: &Pred, args: &[Ty]) -> Pred {
    let out = Pred {
        class: p.class.clone(),
        args: p.args.iter().map(|t| subst_gen(t, args)).collect(),
    };
    // A constraint variable instantiated with a class application is that class's predicate.
    if out.class == super::convert::CONSTRAINT_VAR && out.args.len() == 1 {
        let (head, cargs) = out.args[0].split_apps();
        if let Ty::Con(c) = head {
            return Pred { class: c.clone(), args: cargs.into_iter().cloned().collect() };
        }
    }
    out
}

/// Undo record for mutations to outer metas made while a recovery scope is active.
enum MetaUndo {
    Subst(u32, Option<Ty>),
    Level(u32, u32),
    Name(u32),
    Poison(u32),
}

/// Snapshot of `Metas` lengths and undo trail position for a recovery scope.
pub struct MetasCheckpoint {
    metas_len: usize,
    trail_len: usize,
}

/// The unification variables of the checker, with their levels. Rigid variables can
/// be bound locally (`skol_binds`) while checking a GADT alternative, which refines them.
#[derive(Default)]
pub struct Metas {
    pub subst: Vec<Option<Ty>>,
    pub levels: Vec<u32>,
    /// Optional user-written name hint for each unification variable, used in diagnostics.
    pub names: Vec<Option<String>>,
    pub skolems: u32,
    pub skol_binds: HashMap<u32, Ty>,
    /// User-written names of variables bound by nested `forall`s, by bound id.
    pub bound_names: HashMap<u32, String>,
    /// The global names of the type families in scope (see `unify_refine`).
    pub families: std::collections::HashSet<String>,
    /// Unification variables originating from instantiating a failed (poisoned) binding's error
    /// scheme; used to suppress cascading ambiguity errors on downstream constraints.
    pub poisoned_metas: HashSet<u32>,
    /// Lightweight undo trail active only while one or more recovery scopes are open.
    trail: Vec<MetaUndo>,
    /// Stack of `subst.len()` marks for active recovery scopes; only mutations to metas
    /// below the innermost mark need undo records because newer metas are truncated on rollback.
    trail_marks: Vec<usize>,
    /// Metas assigned via `set_subst` while one or more alternative scopes are open.
    pub(super) subst_log: Vec<u32>,
    /// Nesting depth of active alternative scopes recording writes in `subst_log`.
    pub(super) subst_log_depth: u32,
}

#[derive(Debug, PartialEq)]
pub enum UnifyError {
    Mismatch,
    Occurs(u32, Ty),
}

impl Metas {
    pub fn fresh(&mut self, level: u32) -> Ty {
        self.subst.push(None);
        self.levels.push(level);
        self.names.push(None);
        Ty::Meta(self.subst.len() as u32 - 1)
    }

    pub fn fresh_named(&mut self, level: u32, name: impl Into<String>) -> Ty {
        let name = name.into();
        self.subst.push(None);
        self.levels.push(level);
        self.names.push((!name.is_empty()).then_some(name));
        Ty::Meta(self.subst.len() as u32 - 1)
    }

    pub fn fresh_skolem(&mut self, name: &str) -> Ty {
        self.skolems += 1;
        Ty::Skol(self.skolems, name.to_string())
    }

    /// Skolemises bound variables of a nested `forall`, preserving user-written names when known.
    pub fn skolemise_bound(&mut self, ids: &[u32]) -> Vec<Ty> {
        ids.iter()
            .enumerate()
            .map(|(k, id)| {
                let name = self.bound_names.get(id).cloned().unwrap_or_else(|| gen_name(k as u32));
                self.fresh_skolem(&name)
            })
            .collect()
    }

    /// Instantiates bound variables of a nested `forall` with fresh metas carrying their name hints.
    pub fn instantiate_bound(&mut self, ids: &[u32], level: u32) -> Vec<Ty> {
        ids.iter()
            .map(|id| match self.bound_names.get(id).cloned() {
                Some(name) => self.fresh_named(level, name),
                None => self.fresh(level),
            })
            .collect()
    }

    /// Resolves the outermost meta chain of a type (and locally refined rigid variables).
    pub fn prune(&self, t: &Ty) -> Ty {
        let mut cur = t.clone();
        loop {
            match &cur {
                Ty::Meta(i) => match &self.subst[*i as usize] {
                    Some(next) => cur = next.clone(),
                    None => break,
                },
                Ty::Skol(id, _) => match self.skol_binds.get(id) {
                    Some(next) => cur = next.clone(),
                    None => break,
                },
                _ => break,
            }
        }
        cur
    }

    /// Resolves only the outermost meta chain, leaving `Ty::Skol` intact even when locally refined.
    pub fn prune_metas(&self, t: &Ty) -> Ty {
        let mut cur = t.clone();
        while let Ty::Meta(i) = &cur {
            match &self.subst[*i as usize] {
                Some(next) => cur = next.clone(),
                None => break,
            }
        }
        cur
    }

    /// Fully substitutes all solved metas and refined rigid variables.
    pub fn zonk(&self, t: &Ty) -> Ty {
        self.zonk_inner(t)
    }

    fn zonk_inner(&self, t: &Ty) -> Ty {
        match t {
            Ty::Meta(i) => match &self.subst[*i as usize] {
                Some(s) => self.zonk(s),
                None => t.clone(),
            },
            Ty::Skol(id, _) => match self.skol_binds.get(id) {
                Some(s) => self.zonk(s),
                None => t.clone(),
            },
            Ty::App(f, a) => {
                let (f2, a2) = (self.zonk_rc(f), self.zonk_rc(a));
                if matches!(f2.as_ref(), Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                    Ty::con(ARROW)
                } else {
                    Ty::App(f2, a2)
                }
            }
            Ty::Qual(ps, b) => Ty::Qual(ps.iter().map(|p| self.zonk_pred(p)).collect(), Rc::new(self.zonk(b))),
            Ty::Forall(ids, ps, b) => Ty::Forall(
                ids.clone(),
                ps.iter().map(|p| self.zonk_pred(p)).collect(),
                Rc::new(self.zonk(b)),
            ),
            Ty::ForallVis(id, b) => Ty::ForallVis(*id, Rc::new(self.zonk(b))),
            other => other.clone(),
        }
    }

    /// A shared part zonked: the same part when nothing in it is solved, so that zonking a large
    /// type that is already zonked copies nothing.
    fn zonk_rc(&self, t: &Rc<Ty>) -> Rc<Ty> {
        match &**t {
            Ty::Con(_) | Ty::Gen(_) | Ty::Bound(_) => t.clone(),
            Ty::Meta(i) if self.subst[*i as usize].is_none() => t.clone(),
            Ty::Skol(id, _) if !self.skol_binds.contains_key(id) => t.clone(),
            Ty::App(f, a) => {
                let (f2, a2) = (self.zonk_rc(f), self.zonk_rc(a));
                if matches!(f2.as_ref(), Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                    Rc::new(Ty::con(ARROW))
                } else if Rc::ptr_eq(&f2, f) && Rc::ptr_eq(&a2, a) {
                    t.clone()
                } else {
                    Rc::new(Ty::App(f2, a2))
                }
            }
            _ => Rc::new(self.zonk_inner(t)),
        }
    }

    pub fn zonk_pred(&self, p: &Pred) -> Pred {
        Pred {
            class: p.class.clone(),
            args: p.args.iter().map(|t| self.zonk(t)).collect(),
        }
    }

    /// Unsolved metas occurring in a type.
    pub fn free_metas(&self, t: &Ty, out: &mut Vec<u32>) {
        match t {
            Ty::Meta(i) => match &self.subst[*i as usize] {
                Some(s) => self.free_metas(s, out),
                None => {
                    if !out.contains(i) {
                        out.push(*i);
                    }
                }
            },
            Ty::App(f, a) => {
                self.free_metas(f, out);
                self.free_metas(a, out);
            }
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                for p in ps {
                    for a in &p.args {
                        self.free_metas(a, out);
                    }
                }
                self.free_metas(b, out);
            }
            Ty::ForallVis(_, b) => self.free_metas(b, out),
            _ => {}
        }
    }

    /// Zonks solved metas and refines ONLY rigid variables listed in `local_skols` through
    /// `skol_binds`, leaving outer rigid variables intact.
    pub fn zonk_local_skols(&self, t: &Ty, local_skols: &[u32]) -> Ty {
        self.zonk_local_skols_depth(t, local_skols, 0)
    }

    fn zonk_local_skols_depth(&self, t: &Ty, local_skols: &[u32], depth: u32) -> Ty {
        if depth > 64 {
            return t.clone();
        }
        match t {
            Ty::Meta(i) => match &self.subst[*i as usize] {
                Some(s) => self.zonk_local_skols_depth(s, local_skols, depth + 1),
                None => t.clone(),
            },
            Ty::Skol(id, _) if local_skols.contains(id) => match self.skol_binds.get(id) {
                Some(s) => self.zonk_local_skols_depth(s, local_skols, depth + 1),
                None => t.clone(),
            },
            Ty::App(f, a) => {
                let f2 = self.zonk_local_skols_depth(f, local_skols, depth);
                let a2 = self.zonk_local_skols_depth(a, local_skols, depth);
                if matches!(&f2, Ty::Con(c) if c == FUN) && a2.is_mult_many() {
                    Ty::con(ARROW)
                } else {
                    Ty::app(f2, a2)
                }
            }
            Ty::Qual(ps, b) => Ty::Qual(
                ps.iter()
                    .map(|p| Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.zonk_local_skols_depth(a, local_skols, depth)).collect(),
                    })
                    .collect(),
                Rc::new(self.zonk_local_skols_depth(b, local_skols, depth)),
            ),
            Ty::Forall(ids, ps, b) => Ty::Forall(
                ids.clone(),
                ps.iter()
                    .map(|p| Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.zonk_local_skols_depth(a, local_skols, depth)).collect(),
                    })
                    .collect(),
                Rc::new(self.zonk_local_skols_depth(b, local_skols, depth)),
            ),
            Ty::ForallVis(id, b) => Ty::ForallVis(*id, Rc::new(self.zonk_local_skols_depth(b, local_skols, depth))),
            other => other.clone(),
        }
    }

    /// Returns the first skolem id in `skols` occurring syntactically in `t` (without following
    /// `subst` or `skol_binds`).
    pub fn find_skol_in_raw(t: &Ty, skols: &[u32]) -> Option<u32> {
        match t {
            Ty::Skol(id, _) if skols.contains(id) => Some(*id),
            Ty::App(f, a) => Self::find_skol_in_raw(f, skols).or_else(|| Self::find_skol_in_raw(a, skols)),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => ps
                .iter()
                .flat_map(|p| &p.args)
                .find_map(|a| Self::find_skol_in_raw(a, skols))
                .or_else(|| Self::find_skol_in_raw(b, skols)),
            Ty::ForallVis(_, b) => Self::find_skol_in_raw(b, skols),
            _ => None,
        }
    }

    /// Returns the first skolem id in `skols` occurring in `t` following only meta substitutions
    /// (`subst`), without following `skol_binds`.
    pub fn find_skol_in_metas_only(&self, t: &Ty, skols: &[u32]) -> Option<u32> {
        match self.prune_metas(t) {
            Ty::Skol(id, _) if skols.contains(&id) => Some(id),
            Ty::App(f, a) => self
                .find_skol_in_metas_only(&f, skols)
                .or_else(|| self.find_skol_in_metas_only(&a, skols)),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => ps
                .iter()
                .flat_map(|p| &p.args)
                .find_map(|a| self.find_skol_in_metas_only(a, skols))
                .or_else(|| self.find_skol_in_metas_only(&b, skols)),
            Ty::ForallVis(_, b) => self.find_skol_in_metas_only(&b, skols),
            _ => None,
        }
    }

    pub fn unify(&mut self, a: &Ty, b: &Ty) -> Result<(), UnifyError> {
        let a = self.prune(a);
        let b = self.prune(b);
        match (&a, &b) {
            (Ty::Meta(i), Ty::Meta(j)) if i == j => return Ok(()),
            (Ty::Meta(i), t) | (t, Ty::Meta(i)) => {
                if let Some((inner, _)) = t.as_kind_sig() {
                    if self.prune(inner) == Ty::Meta(*i) {
                        return Ok(());
                    }
                }
                return self.bind(*i, t);
            }
            _ => {}
        }
        match (a.as_kind_sig(), b.as_kind_sig()) {
            (Some((x, k1)), Some((y, k2))) => {
                self.unify(x, y)?;
                return self.unify(k1, k2);
            }
            (Some((x, _)), None) => return self.unify(x, &b),
            (None, Some((y, _))) => return self.unify(&a, y),
            (None, None) => {}
        }
        match (&a, &b) {
            (Ty::Con(x), Ty::Con(y)) if x == y => Ok(()),
            (Ty::Skol(x, _), Ty::Skol(y, _)) if x == y => Ok(()),
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                self.unify(f1, f2)?;
                self.unify(a1, a2)
            }
            (Ty::Con(c), Ty::App(f, m)) | (Ty::App(f, m), Ty::Con(c))
                if c == ARROW && matches!(self.prune(f), Ty::Con(fc) if fc == FUN) =>
            {
                self.unify(m, &Ty::con(MULT_MANY))
            }
            (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) if i1.len() == i2.len() && p1.len() == p2.len() => {
                // Alpha-equivalence: both bodies over the same fresh rigid variables.
                let sk = self.skolemise_bound(i1);
                let x = subst_bound(b1, i1, &sk);
                let y = subst_bound(b2, i2, &sk);
                self.unify(&x, &y)
            }
            (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) => {
                let sk = self.skolemise_bound(&[*i1]);
                let x = subst_bound(b1, &[*i1], &sk);
                let y = subst_bound(b2, &[*i2], &sk);
                self.unify(&x, &y)
            }
            (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) if p1.len() == p2.len() => {
                for (x, y) in p1.iter().zip(p2) {
                    if x.class != y.class || x.args.len() != y.args.len() {
                        return Err(UnifyError::Mismatch);
                    }
                    for (u, v) in x.args.iter().zip(&y.args) {
                        self.unify(u, v)?;
                    }
                }
                self.unify(b1, b2)
            }
            _ => Err(UnifyError::Mismatch),
        }
    }

    /// Unification for matching a constructor's result type against a scrutinee: an
    /// unbound rigid variable is refined to the other side, for the rest of the alternative.
    pub fn unify_refine(&mut self, a: &Ty, b: &Ty) -> Result<(), UnifyError> {
        self.unify_refine_collecting(a, b, &mut Vec::new())
    }

    pub fn unify_refine_collecting(&mut self, a: &Ty, b: &Ty, fam_eqs: &mut Vec<(Ty, Ty)>) -> Result<(), UnifyError> {
        let a = self.prune(a);
        let b = self.prune(b);
        match (a.as_kind_sig(), b.as_kind_sig()) {
            (Some((x, k1)), Some((y, k2))) => {
                self.unify_refine_collecting(x, y, fam_eqs)?;
                return self.unify_refine_collecting(k1, k2, fam_eqs);
            }
            (Some((x, _)), None) => return self.unify_refine_collecting(x, &b, fam_eqs),
            (None, Some((y, _))) => return self.unify_refine_collecting(&a, y, fam_eqs),
            (None, None) => {}
        }
        // An unknown equal to a family application is that application (a pattern variable's
        // type `IdGhcP p` in a field `XRec (GhcPass p) (IdP (GhcPass p))`).
        if let (Ty::Meta(_), _) | (_, Ty::Meta(_)) = (&a, &b) {
            return self.unify(&a, &b);
        }
        // A rigid variable equal to an irreducible family application stands for it (`g ~ F a`).
        // Any remaining stuck family equality (`FoldRequired mods ~ 'False` from matching `SFalse`
        // against `SBool (FoldRequired mods)`) is returned to the caller so GADT pattern matching
        // can add it as a local given equality.
        if self.is_family_app(&a) || self.is_family_app(&b) {
            match (&a, &b) {
                (Ty::Skol(x, _), t) | (t, Ty::Skol(x, _)) if !self.is_family_app(&Ty::Skol(*x, String::new())) => {
                    // Not to a type containing it (`b ~ Body b GhcPs`): that is no refinement.
                    if !matches!(t, Ty::Skol(..)) && !self.skol_in(*x, t) {
                        self.skol_binds.insert(*x, t.clone());
                    }
                }
                _ => {}
            }
            fam_eqs.push((a, b));
            return Ok(());
        }
        match (&a, &b) {
            (Ty::Skol(x, _), Ty::Skol(y, _)) if x == y => return Ok(()),
            (Ty::Skol(x, _), Ty::Skol(y, _)) => {
                // Refine the newer (inner/existential) skolem to the older (outer) one so
                // an existential skolem from a pattern branch cannot escape to an outer type.
                let (from, to) = if x > y { (*x, b.clone()) } else { (*y, a.clone()) };
                if !self.skol_in(from, &to) {
                    self.skol_binds.insert(from, to);
                }
                return Ok(());
            }
            // An unknown type is determined by the other side, not refined around.
            (Ty::Meta(_), _) | (_, Ty::Meta(_)) => return self.unify(&a, &b),
            (Ty::Skol(x, _), t) | (t, Ty::Skol(x, _)) => {
                if !self.skol_in(*x, t) {
                    self.skol_binds.insert(*x, t.clone());
                }
                return Ok(());
            }
            _ => {}
        }
        match (&a, &b) {
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                self.unify_refine_collecting(f1, f2, fam_eqs)?;
                self.unify_refine_collecting(a1, a2, fam_eqs)
            }
            (Ty::Con(c), Ty::App(f, m)) | (Ty::App(f, m), Ty::Con(c))
                if c == ARROW && matches!(self.prune(f), Ty::Con(fc) if fc == FUN) =>
            {
                self.unify_refine_collecting(m, &Ty::con(MULT_MANY), fam_eqs)
            }
            _ => self.unify(&a, &b),
        }
    }

    /// Whether rigid variable `x` occurs in `t` (through the substitutions).
    fn skol_in(&self, x: u32, t: &Ty) -> bool {
        let r = self.skol_in_(x, t);
        if r && std::env::var_os("HSC_DEBUG_SKOL").is_some() {
            eprintln!("skolem {x} not refined to {t:?}");
        }
        r
    }

    fn skol_in_(&self, x: u32, t: &Ty) -> bool {
        match self.prune(t) {
            Ty::Skol(y, _) => y == x,
            Ty::App(f, a) => self.skol_in_(x, &f) || self.skol_in_(x, &a),
            Ty::Qual(preds, body) | Ty::Forall(_, preds, body) =>
                self.skol_in_(x, &body) || preds.iter().flat_map(|p| &p.args).any(|arg| self.skol_in_(x, arg)),
            Ty::ForallVis(_, body) => self.skol_in_(x, &body),
            _ => false,
        }
    }

    fn is_family_app(&self, t: &Ty) -> bool {
        matches!(t.split_apps().0, Ty::Con(c) if self.families.contains(c))
    }

    pub fn checkpoint(&mut self) -> MetasCheckpoint {
        let metas_len = self.subst.len();
        self.trail_marks.push(metas_len);
        MetasCheckpoint {
            metas_len,
            trail_len: self.trail.len(),
        }
    }

    pub fn commit(&mut self, cp: MetasCheckpoint) {
        let popped = self.trail_marks.pop();
        debug_assert_eq!(popped, Some(cp.metas_len));
        if self.trail_marks.is_empty() {
            self.trail.clear();
        }
    }

    pub fn rollback(&mut self, cp: MetasCheckpoint) {
        let popped = self.trail_marks.pop();
        debug_assert_eq!(popped, Some(cp.metas_len));
        while self.trail.len() > cp.trail_len {
            match self.trail.pop().unwrap() {
                MetaUndo::Subst(i, prev) => self.subst[i as usize] = prev,
                MetaUndo::Level(i, prev) => self.levels[i as usize] = prev,
                MetaUndo::Name(i) => self.names[i as usize] = None,
                MetaUndo::Poison(i) => {
                    self.poisoned_metas.remove(&i);
                }
            }
        }
        self.subst.truncate(cp.metas_len);
        self.levels.truncate(cp.metas_len);
        self.names.truncate(cp.metas_len);
        if !self.poisoned_metas.is_empty() {
            self.poisoned_metas.retain(|&m| (m as usize) < cp.metas_len);
        }
    }

    pub fn set_subst(&mut self, i: u32, val: Option<Ty>) {
        let has_val = val.is_some();
        let prev = std::mem::replace(&mut self.subst[i as usize], val);
        if self.subst_log_depth > 0 && has_val {
            self.subst_log.push(i);
        }
        if let Some(&limit) = self.trail_marks.last() {
            if (i as usize) < limit {
                self.trail.push(MetaUndo::Subst(i, prev));
            }
        }
    }

    pub fn set_level(&mut self, i: u32, level: u32) {
        let prev = std::mem::replace(&mut self.levels[i as usize], level);
        if prev != level {
            if let Some(&limit) = self.trail_marks.last() {
                if (i as usize) < limit {
                    self.trail.push(MetaUndo::Level(i, prev));
                }
            }
        }
    }

    pub fn poison(&mut self, i: u32) {
        if self.poisoned_metas.insert(i) {
            if let Some(&limit) = self.trail_marks.last() {
                if (i as usize) < limit {
                    self.trail.push(MetaUndo::Poison(i));
                }
            }
        }
    }

    pub fn clear_poisoned(&mut self) {
        self.poisoned_metas.clear();
        self.trail.clear();
        self.trail_marks.clear();
    }

    fn bind(&mut self, i: u32, t: &Ty) -> Result<(), UnifyError> {
        let mut metas = Vec::new();
        self.free_metas(t, &mut metas);
        if metas.contains(&i) {
            return Err(UnifyError::Occurs(i, t.clone()));
        }
        let level = self.levels[i as usize];
        if !self.poisoned_metas.is_empty() && self.poisoned_metas.contains(&i) {
            for &m in &metas {
                self.poison(m);
            }
        }
        for m in metas {
            if self.levels[m as usize] > level {
                self.set_level(m, level);
            }
        }
        // Preserve a user-written name hint when unifying a named meta with an unnamed one.
        if let Ty::Meta(j) = t {
            if self.names[*j as usize].is_none() {
                if let Some(name) = self.names[i as usize].clone() {
                    self.names[*j as usize] = Some(name);
                    if let Some(&limit) = self.trail_marks.last() {
                        if (*j as usize) < limit {
                            self.trail.push(MetaUndo::Name(*j));
                        }
                    }
                }
            }
        }
        self.set_subst(i, Some(t.clone()));
        Ok(())
    }

    /// Whether `t` mentions any unsolved unification variable originating from a failed binding.
    pub fn has_poisoned_meta(&self, t: &Ty) -> bool {
        if self.poisoned_metas.is_empty() {
            return false;
        }
        match self.prune(t) {
            Ty::Meta(m) => self.poisoned_metas.contains(&m),
            Ty::App(f, a) => self.has_poisoned_meta(&f) || self.has_poisoned_meta(&a),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                self.has_poisoned_meta(&b)
                    || ps.iter().any(|p| p.args.iter().any(|a| self.has_poisoned_meta(a)))
            }
            Ty::ForallVis(_, b) => self.has_poisoned_meta(&b),
            _ => false,
        }
    }

    /// Instantiates a scheme's quantified variables with fresh metas at `level`.
    pub fn instantiate(&mut self, s: &Scheme, level: u32) -> (Ty, Vec<Pred>, Vec<Ty>) {
        let args: Vec<Ty> = (0..s.nvars)
            .map(|i| match s.names.get(i as usize) {
                Some(name) if !name.is_empty() => self.fresh_named(level, name),
                _ => self.fresh(level),
            })
            .collect();
        let ty = subst_gen(&s.ty, &args);
        let preds = s.preds.iter().map(|p| subst_gen_pred(p, &args)).collect();
        (ty, preds, args)
    }
}

/// Assigns consistent, collision-free display names to rigid, unification, and bound
/// variables across all types and predicates shown in one diagnostic.
pub(crate) struct TyNamer {
    skols: HashMap<u32, String>,
    metas: HashMap<u32, String>,
    bounds: HashMap<u32, String>,
    gens: Vec<String>,
}

struct TyNameCollector {
    skols: Vec<(u32, String)>,
    metas: Vec<u32>,
    bounds: Vec<u32>,
}

impl TyNameCollector {
    fn new() -> Self {
        Self { skols: Vec::new(), metas: Vec::new(), bounds: Vec::new() }
    }

    fn collect_ty(&mut self, m: &Metas, t: &Ty) {
        match m.prune(t) {
            Ty::Meta(id) => self.metas.push(id),
            Ty::Skol(id, name) => self.skols.push((id, name)),
            Ty::Bound(id) => self.bounds.push(id),
            Ty::App(f, a) => {
                self.collect_ty(m, &f);
                self.collect_ty(m, &a);
            }
            Ty::Qual(ps, b) => {
                for p in &ps {
                    self.collect_pred(m, p);
                }
                self.collect_ty(m, &b);
            }
            Ty::Forall(ids, ps, b) => {
                self.bounds.extend(ids);
                for p in &ps {
                    self.collect_pred(m, p);
                }
                self.collect_ty(m, &b);
            }
            Ty::ForallVis(id, b) => {
                self.bounds.push(id);
                self.collect_ty(m, &b);
            }
            Ty::Con(_) | Ty::Gen(_) => {}
        }
    }

    fn collect_pred(&mut self, m: &Metas, p: &Pred) {
        for a in &p.args {
            self.collect_ty(m, a);
        }
    }

    fn finish(self, m: &Metas, gens: Vec<String>) -> TyNamer {
        let mut used: HashSet<String> = self.skols.iter().map(|(_, n)| n.clone()).collect();
        for g in &gens {
            if !g.is_empty() {
                used.insert(g.clone());
            }
        }
        let mut skol_first = HashMap::new();
        let mut skols = HashMap::new();
        for (id, name) in self.skols {
            if skols.contains_key(&id) {
                continue;
            }
            if *skol_first.entry(name.clone()).or_insert(id) == id {
                skols.insert(id, name);
            } else {
                let distinct = (1..)
                    .map(|i| format!("{name}{i}"))
                    .find(|n| used.insert(n.clone()))
                    .unwrap();
                skols.insert(id, distinct);
            }
        }
        let mut metas = HashMap::new();
        for id in self.metas {
            if metas.contains_key(&id) {
                continue;
            }
            let base = m
                .names
                .get(id as usize)
                .and_then(|n| n.as_deref())
                .filter(|n| !n.is_empty())
                .unwrap_or("t");
            let name = (0..)
                .map(|i| format!("{base}{i}"))
                .find(|n| used.insert(n.clone()))
                .unwrap();
            metas.insert(id, name);
        }
        let mut bounds = HashMap::new();
        let mut letter = 0u32;
        for id in self.bounds {
            if bounds.contains_key(&id) {
                continue;
            }
            let name = match m.bound_names.get(&id).filter(|n| !n.is_empty()) {
                Some(base) if used.insert(base.clone()) => base.clone(),
                Some(base) => (1..)
                    .map(|i| format!("{base}{i}"))
                    .find(|n| used.insert(n.clone()))
                    .unwrap(),
                None => loop {
                    let cand = gen_name(letter);
                    letter += 1;
                    if used.insert(cand.clone()) {
                        break cand;
                    }
                },
            };
            bounds.insert(id, name);
        }
        TyNamer { skols, metas, bounds, gens }
    }
}

impl TyNamer {
    pub(crate) fn for_types(m: &Metas, tys: &[&Ty]) -> Self {
        let mut c = TyNameCollector::new();
        for t in tys {
            c.collect_ty(m, t);
        }
        c.finish(m, Vec::new())
    }

    pub(crate) fn for_pred(m: &Metas, p: &Pred) -> Self {
        let mut c = TyNameCollector::new();
        c.collect_pred(m, p);
        c.finish(m, Vec::new())
    }

    pub(crate) fn for_scheme(m: &Metas, s: &Scheme) -> Self {
        let mut c = TyNameCollector::new();
        for p in &s.preds {
            c.collect_pred(m, p);
        }
        c.collect_ty(m, &s.ty);
        c.finish(m, s.names.clone())
    }

    pub(crate) fn meta_name(&self, id: u32) -> String {
        self.metas.get(&id).cloned().unwrap_or_else(|| format!("t{id}"))
    }

    pub(crate) fn show_ty(&self, m: &Metas, t: &Ty, qualified: bool) -> String {
        self.show_ty_prec(m, t, 0, qualified)
    }

    fn show_context(&self, m: &Metas, preds: &[Pred], qualified: bool) -> String {
        match preds {
            [] => String::new(),
            [p] => format!("{} => ", self.show_pred(m, p, qualified)),
            _ => {
                let parts: Vec<String> = preds.iter().map(|p| self.show_pred(m, p, qualified)).collect();
                format!("({}) => ", parts.join(", "))
            }
        }
    }

    fn show_ty_prec(&self, m: &Metas, t: &Ty, prec: u8, qualified: bool) -> String {
        let t = m.prune(t);
        if let Some((inner, _)) = t.as_kind_sig() {
            return self.show_ty_prec(m, inner, prec, qualified);
        }
        match &t {
            Ty::Forall(ids, preds, body) => {
                let mut s = String::new();
                if !ids.is_empty() {
                    let vars: Vec<String> = ids
                        .iter()
                        .map(|id| self.bounds.get(id).cloned().unwrap_or_else(|| gen_name(*id)))
                        .collect();
                    s.push_str(&format!("forall {}. ", vars.join(" ")));
                }
                s.push_str(&self.show_context(m, preds, qualified));
                s.push_str(&self.show_ty_prec(m, body, 0, qualified));
                return if prec > 0 { format!("({s})") } else { s };
            }
            Ty::ForallVis(id, body) => {
                let v = self.bounds.get(id).cloned().unwrap_or_else(|| gen_name(*id));
                let s = format!("forall {v} -> {}", self.show_ty_prec(m, body, 0, qualified));
                return if prec > 0 { format!("({s})") } else { s };
            }
            Ty::Qual(preds, body) => {
                let s = format!("{}{}", self.show_context(m, preds, qualified), self.show_ty_prec(m, body, 0, qualified));
                return if prec > 0 { format!("({s})") } else { s };
            }
            _ => {}
        }
        if let Some((mult, a, b)) = t.as_fun_mult() {
            let mult = m.prune(&mult);
            let arrow = if mult.is_mult_many() {
                "->".to_string()
            } else if mult.is_mult_one() {
                "%1 ->".to_string()
            } else {
                format!("%{} ->", self.show_ty_prec(m, &mult, 2, qualified))
            };
            let s = format!("{} {} {}", self.show_ty_prec(m, a, 1, qualified), arrow, self.show_ty_prec(m, b, 0, qualified));
            return if prec > 0 { format!("({s})") } else { s };
        }
        let mut app_args: Vec<Ty> = Vec::new();
        let mut head = t;
        loop {
            head = m.prune(&head);
            if let Some((inner, _)) = head.as_kind_sig() {
                head = inner.clone();
                continue;
            }
            if let Ty::App(f, a) = head {
                app_args.push((*a).clone());
                head = (*f).clone();
            } else {
                break;
            }
        }
        app_args.reverse();
        let args: Vec<&Ty> = app_args.iter().collect();
        match &head {
            Ty::Con(c) if c == LIST && args.len() == 1 => format!("[{}]", self.show_ty_prec(m, args[0], 0, qualified)),
            Ty::Con(c) if tuple_arity(c) == Some(args.len()) && args.len() >= 2 => {
                let parts: Vec<String> = args.iter().map(|a| self.show_ty_prec(m, a, 0, qualified)).collect();
                format!("({})", parts.join(", "))
            }
            _ => {
                let mut s = match &head {
                    Ty::Con(c) if qualified && !c.starts_with("Builtin.") => c.clone(),
                    Ty::Con(c) => unqualify(c).to_string(),
                    Ty::Meta(i) => self.metas.get(i).cloned().unwrap_or_else(|| format!("t{i}")),
                    Ty::Skol(id, name) => self.skols.get(id).cloned().unwrap_or_else(|| name.clone()),
                    Ty::Gen(i) => self.gens.get(*i as usize).filter(|n| !n.is_empty()).cloned().unwrap_or_else(|| gen_name(*i)),
                    Ty::Bound(i) => self.bounds.get(i).cloned().unwrap_or_else(|| gen_name(*i)),
                    Ty::Forall(..) | Ty::ForallVis(..) | Ty::Qual(..) => self.show_ty_prec(m, &head, 2, qualified),
                    Ty::App(..) => unreachable!("loop peels all applications"),
                };
                for a in &args {
                    s.push(' ');
                    s.push_str(&self.show_ty_prec(m, a, 2, qualified));
                }
                if prec > 1 && !args.is_empty() {
                    format!("({s})")
                } else {
                    s
                }
            }
        }
    }

    pub(crate) fn show_pred(&self, m: &Metas, p: &Pred, qualified: bool) -> String {
        if unqualify(&p.class) == "~" && p.args.len() == 2 {
            return format!(
                "{} ~ {}",
                self.show_ty_prec(m, &p.args[0], 0, qualified),
                self.show_ty_prec(m, &p.args[1], 0, qualified),
            );
        }
        let mut s = if qualified && !p.class.starts_with("Builtin.") {
            p.class.clone()
        } else {
            unqualify(&p.class).to_string()
        };
        for a in &p.args {
            s.push(' ');
            s.push_str(&self.show_ty_prec(m, a, 2, qualified));
        }
        s
    }
}

/// Renders a type the way GHC does in messages: unqualified names, `[a]`, `(a, b)`.
pub fn show_ty(m: &Metas, t: &Ty) -> String {
    let namer = TyNamer::for_types(m, &[t]);
    namer.show_ty(m, t, false)
}

pub(super) fn show_ty_qualified(m: &Metas, t: &Ty) -> String {
    let namer = TyNamer::for_types(m, &[t]);
    namer.show_ty(m, t, true)
}

/// Renders a pair of types under one shared variable naming context, qualifying type constructors
/// when distinct types would otherwise render identically.
pub(super) fn show_ty_pair(m: &Metas, first: &Ty, second: &Ty) -> (String, String) {
    let namer = TyNamer::for_types(m, &[first, second]);
    let a = namer.show_ty(m, first, false);
    let b = namer.show_ty(m, second, false);
    if a == b {
        (namer.show_ty(m, first, true), namer.show_ty(m, second, true))
    } else {
        (a, b)
    }
}

/// Renders `(actual, expected, sub_actual, sub_expected)` under one shared variable naming context.
pub(super) fn show_mismatch_types(
    m: &Metas, actual: &Ty, expected: &Ty, sub_a: &Ty, sub_e: &Ty,
) -> (String, String, String, String) {
    let namer = TyNamer::for_types(m, &[actual, expected, sub_a, sub_e]);
    let (a, e) = (namer.show_ty(m, actual, false), namer.show_ty(m, expected, false));
    let (sa, se) = (namer.show_ty(m, sub_a, false), namer.show_ty(m, sub_e, false));
    if a == e || sa == se {
        (
            namer.show_ty(m, actual, true),
            namer.show_ty(m, expected, true),
            namer.show_ty(m, sub_a, true),
            namer.show_ty(m, sub_e, true),
        )
    } else {
        (a, e, sa, se)
    }
}

/// Finds the deepest mismatched argument pair when `actual` and `expected` share the same
/// outermost head and arity (e.g. `Maybe Int` vs `Maybe Bool` -> `Some((Int, Bool))`),
/// returning `None` for top-level mismatches (e.g. `Int` vs `Bool`, `Maybe Int` vs `IO Int`).
pub(super) fn find_mismatch(m: &Metas, actual: &Ty, expected: &Ty) -> Option<(Ty, Ty)> {
    let a = m.prune(actual);
    let e = m.prune(expected);
    if let (Some((xa, ka)), Some((xe, ke))) = (a.as_kind_sig(), e.as_kind_sig()) {
        let (zxa, zxe) = (m.zonk(xa), m.zonk(xe));
        if zxa != zxe {
            return Some(find_mismatch(m, &zxa, &zxe).unwrap_or((zxa, zxe)));
        }
        let (zka, zke) = (m.zonk(ka), m.zonk(ke));
        if zka != zke {
            return Some(find_mismatch(m, &zka, &zke).unwrap_or((zka, zke)));
        }
        return None;
    }
    let (ha, args_a) = a.split_apps();
    let (he, args_e) = e.split_apps();
    if !args_a.is_empty() && args_a.len() == args_e.len() && m.prune(ha) == m.prune(he) {
        for (xa, xe) in args_a.iter().zip(args_e.iter()) {
            let za = m.zonk(xa);
            let ze = m.zonk(xe);
            if za != ze {
                return Some(find_mismatch(m, &za, &ze).unwrap_or((za, ze)));
            }
        }
    }
    None
}

pub fn show_pred(m: &Metas, p: &Pred) -> String {
    show_pred_with_names(m, p, false)
}

/// Renders a polymorphic scheme using its user-written quantified type variable names.
pub fn show_scheme(m: &Metas, s: &Scheme) -> String {
    let namer = TyNamer::for_scheme(m, s);
    format!("{}{}", namer.show_context(m, &s.preds, false), namer.show_ty(m, &s.ty, false))
}

pub(crate) fn show_pred_with_names(m: &Metas, p: &Pred, qualified: bool) -> String {
    let namer = TyNamer::for_pred(m, p);
    namer.show_pred(m, p, qualified)
}

/// Renders a predicate and the display names of the listed unification variables under one shared
/// naming context, for ambiguous type variable diagnostics.
pub(super) fn show_pred_and_metas(m: &Metas, p: &Pred, metas: &[u32]) -> (String, Vec<String>) {
    let namer = TyNamer::for_pred(m, p);
    let pred = namer.show_pred(m, p, false);
    let vars = metas.iter().map(|&id| namer.meta_name(id)).collect();
    (pred, vars)
}

/// Arity of a built-in tuple constructor name such as `Builtin.(,,)`.
pub fn tuple_arity(name: &str) -> Option<usize> {
    let inner = name.strip_prefix("Builtin.(")?.strip_suffix(')')?;
    if !inner.is_empty() && inner.chars().all(|c| c == ',') {
        Some(inner.len() + 1)
    } else {
        None
    }
}

pub fn unqualify(name: &str) -> &str {
    // Qualified names are `Module.name`; operators may contain dots, so split at the
    // last dot that is followed by a non-empty name and preceded by a module segment.
    let bytes = name.as_bytes();
    let mut split = None;
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i].is_ascii_uppercase() {
            let mut j = i;
            while j < bytes.len() && (bytes[j].is_ascii_alphanumeric() || bytes[j] == b'_' || bytes[j] == b'\'') {
                j += 1;
            }
            if j < bytes.len() && bytes[j] == b'.' && j + 1 < bytes.len() {
                split = Some(j);
                i = j + 1;
                continue;
            }
        }
        break;
    }
    match split {
        Some(j) => &name[j + 1..],
        None => name,
    }
}

pub(super) fn gen_name(i: u32) -> String {
    let letters = b"abcdefghijklmnopqrstuvwxyz";
    if (i as usize) < letters.len() {
        (letters[i as usize] as char).to_string()
    } else {
        format!("t{i}")
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", show_ty(&Metas::default(), self))
    }
}

#[cfg(test)]
mod substitution_sharing_tests {
    use super::*;

    #[test]
    fn shared_closed_parts_do_not_share_instantiation_variables() {
        let fixed = Rc::new(Ty::app(Ty::con("Closed"), Ty::con("Payload")));
        let scheme = Scheme {
            nvars: 1, names: vec!["a".into()], visible: vec![0], preds: Vec::new(),
            ty: Ty::App(fixed.clone(), Rc::new(Ty::Gen(0))),
            lifted_vars: Vec::new(),
        };
        let mut metas = Metas::default();
        let (first, _, first_args) = metas.instantiate(&scheme, 0);
        let (second, _, second_args) = metas.instantiate(&scheme, 0);
        let (Ty::App(f1, a1), Ty::App(f2, a2)) = (&first, &second) else { panic!("application") };
        assert!(Rc::ptr_eq(&fixed, f1) && Rc::ptr_eq(&fixed, f2));
        assert_ne!(first_args, second_args);
        metas.unify(a1, &Ty::con("Int")).unwrap();
        assert_eq!(metas.zonk(a1), Ty::con("Int"));
        assert_eq!(metas.zonk(a2), second_args[0]);
        assert!(matches!(scheme.ty, Ty::App(_, ref a) if **a == Ty::Gen(0)));
    }

    #[test]
    fn empty_substitution_still_canonicalizes_nested_constraint_variables() {
        let qualified = Ty::Qual(
            vec![Pred {
                class: super::super::convert::CONSTRAINT_VAR.into(),
                args: vec![Ty::app(Ty::con("C"), Ty::con("T"))],
            }],
            Rc::new(Ty::con("Result")),
        );
        let input = Ty::app(Ty::con("Wrapper"), qualified);
        let expected = Ty::app(Ty::con("Wrapper"), Ty::Qual(
            vec![Pred { class: "C".into(), args: vec![Ty::con("T")] }], Rc::new(Ty::con("Result")),
        ));
        assert_eq!(subst_gen(&input, &[]), expected);
        let quantified = Ty::app(Ty::con("Wrapper"), Ty::Forall(
            vec![9], vec![Pred {
                class: super::super::convert::CONSTRAINT_VAR.into(),
                args: vec![Ty::app(Ty::con("C"), Ty::con("T"))],
            }], Rc::new(Ty::Bound(9)),
        ));
        let expected = Ty::app(Ty::con("Wrapper"), Ty::Forall(
            vec![9], vec![Pred { class: "C".into(), args: vec![Ty::con("T")] }], Rc::new(Ty::Bound(9)),
        ));
        assert_eq!(subst_gen(&quantified, &[]), expected);
        let missing = Ty::app(Ty::con("Wrapper"), Ty::Gen(7));
        assert_eq!(subst_gen(&missing, &[Ty::con("Unused")]), missing);
    }
}

#[cfg(test)]
mod diagnostic_pretty_tests {
    use super::*;

    #[test]
    fn meta_names_use_user_hints_and_avoid_raw_internal_ids() {
        let mut metas = Metas::default();
        // Advance counter to simulate a large module with many prior unification variables.
        for _ in 0..1500 {
            metas.fresh(0);
        }
        let item_scheme = Scheme {
            nvars: 2,
            names: vec!["key".into(), "val".into()],
            visible: vec![0, 1],
            preds: vec![Pred { class: "M.D".into(), args: vec![Ty::Gen(0), Ty::Gen(1)] }],
            ty: Ty::tuple(vec![Ty::Gen(0), Ty::Gen(1)]),
            lifted_vars: Vec::new(),
        };
        let (_, preds, args) = metas.instantiate(&item_scheme, 0);
        let ids: Vec<u32> = args.iter().map(|t| match t { Ty::Meta(i) => *i, _ => unreachable!() }).collect();
        let (pred_str, vars) = show_pred_and_metas(&metas, &preds[0], &ids);
        assert_eq!(pred_str, "D key0 val0");
        assert_eq!(vars, vec!["key0", "val0"]);

        // Propagate hint when unifying a named meta with an unnamed meta.
        let unnamed = metas.fresh(0);
        metas.unify(&args[0], &unnamed).unwrap();
        assert_eq!(show_ty(&metas, &unnamed), "key0");

        // Anonymous metas render as t0, t1 instead of t1503.
        let anon1 = metas.fresh(0);
        let anon2 = metas.fresh(0);
        assert_eq!(show_ty(&metas, &Ty::fun(anon1, anon2)), "t0 -> t1");
    }

    #[test]
    fn nested_forall_and_qual_render_with_user_names() {
        let mut metas = Metas::default();
        metas.bound_names.insert(42, "item".into());
        let ty = Ty::Forall(
            vec![42],
            vec![Pred { class: "GHC.Show.Show".into(), args: vec![Ty::Bound(42)] }],
            Rc::new(Ty::fun(Ty::Bound(42), Ty::con("GHC.Base.String"))),
        );
        assert_eq!(show_ty(&metas, &ty), "forall item. Show item => item -> String");

        let sks = metas.skolemise_bound(&[42]);
        assert_eq!(show_ty(&metas, &sks[0]), "item");
    }

    #[test]
    fn find_mismatch_only_descends_into_matching_outer_constructors() {
        let metas = Metas::default();
        let maybe_int = Ty::app(Ty::con("Maybe"), Ty::con("Int"));
        let maybe_bool = Ty::app(Ty::con("Maybe"), Ty::con("Bool"));
        let io_int = Ty::app(Ty::con("IO"), Ty::con("Int"));

        assert_eq!(find_mismatch(&metas, &maybe_int, &maybe_bool), Some((Ty::con("Int"), Ty::con("Bool"))));
        assert_eq!(find_mismatch(&metas, &maybe_int, &io_int), None);
        assert_eq!(find_mismatch(&metas, &Ty::con("Int"), &Ty::con("Bool")), None);
    }

    #[test]
    fn meta_naming_avoids_colliding_with_in_scope_skolem() {
        let mut metas = Metas::default();
        let sk = metas.fresh_skolem("a0");
        let m = metas.fresh_named(0, "a");
        assert_eq!(show_ty(&metas, &Ty::fun(sk, m)), "a0 -> a1");
    }

    #[test]
    fn show_scheme_uses_user_written_quantified_names() {
        let metas = Metas::default();
        let s = Scheme {
            nvars: 1,
            names: vec!["item".into()],
            visible: vec![0],
            preds: vec![Pred { class: "Main.Box".into(), args: vec![Ty::Gen(0)] }],
            ty: Ty::fun(Ty::Gen(0), Ty::con("GHC.Types.Int")),
            lifted_vars: Vec::new(),
        };
        assert_eq!(show_scheme(&metas, &s), "Box item => item -> Int");
    }

    #[test]
    fn metas_undo_trail_nested_rollback_and_commit() {
        let mut metas = Metas::default();
        let m0 = metas.fresh(2);
        let m1 = metas.fresh(3);
        let (Ty::Meta(id0), Ty::Meta(id1)) = (&m0, &m1) else { unreachable!() };
        let (id0, id1) = (*id0, *id1);
        metas.poison(id1);

        let outer = metas.checkpoint();
        let m_outer = metas.fresh(1);
        let Ty::Meta(id_outer) = m_outer else { unreachable!() };
        // Mutating a meta created inside outer should not push to trail.
        metas.set_subst(id_outer, Some(Ty::con("A")));
        assert!(metas.trail.is_empty());

        // Inner scope commits: mutations to outer metas stay on trail until outer finishes.
        let inner_ok = metas.checkpoint();
        metas.unify(&m0, &Ty::con("Int")).unwrap();
        metas.set_level(id0, 0);
        metas.poison(id0);
        let m_inner_ok = metas.fresh(2);
        let Ty::Meta(id_inner_ok) = m_inner_ok else { unreachable!() };
        metas.poison(id_inner_ok);
        metas.commit(inner_ok);
        assert_eq!(metas.prune(&m0), Ty::con("Int"));
        assert!(metas.poisoned_metas.contains(&id0));
        assert!(metas.poisoned_metas.contains(&id_inner_ok));

        // Second inner scope rolls back: restores state to post-inner_ok.
        let inner_err = metas.checkpoint();
        metas.set_subst(id0, Some(Ty::con("Bool")));
        metas.set_subst(id_outer, Some(Ty::con("B")));
        let m_inner_err = metas.fresh(2);
        let Ty::Meta(id_inner_err) = m_inner_err else { unreachable!() };
        metas.poison(id_inner_err);
        metas.rollback(inner_err);
        assert_eq!(metas.prune(&m0), Ty::con("Int"));
        assert_eq!(metas.prune(&m_outer), Ty::con("A"));
        assert_eq!(metas.subst.len(), id_inner_ok as usize + 1);
        assert!(!metas.poisoned_metas.contains(&id_inner_err));
        assert!(metas.poisoned_metas.contains(&id1));

        // Outer rollback restores everything to before outer.
        metas.rollback(outer);
        assert_eq!(metas.subst.len(), 2);
        assert_eq!(metas.levels[id0 as usize], 2);
        assert_eq!(metas.subst[id0 as usize], None);
        assert!(!metas.poisoned_metas.contains(&id0));
        assert!(metas.poisoned_metas.contains(&id1));
        assert!(!metas.poisoned_metas.contains(&id_inner_ok));
        assert!(metas.trail.is_empty());
        assert!(metas.trail_marks.is_empty());
    }
}
