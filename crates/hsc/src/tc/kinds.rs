//! Kind checking and polymorphic kind inference for declarations and signatures.
//!
//! Kinds include `Type` (`Kind::Star`, canonical for `TYPE ('BoxedRep 'Lifted)`),
//! kind constructors (`TYPE`, `CONSTRAINT`, `Constraint`, `RuntimeRep`, `Symbol`,
//! `Natural`, `Char`, promoted types/constructors), kind applications (`TYPE r`,
//! `Maybe a`), kind arrows, unification metas, generalised variables (`Gen`), and
//! nested `forall` binders (`Forall` / `Bound`).
//!
//! Under `PolyKinds` (default in GHC2021), unsolved kind metas on declarations are
//! generalised in left-to-right order of appearance (respecting explicit `forall`
//! binder order when given). Under `NoPolyKinds`, unsolved metas default to `Type`.

use std::collections::HashMap;
use std::rc::Rc;

use super::convert::global_tycon_name;
use super::types::{unqualify, Ty, ARROW, LIST};
use super::{Checker, TcError, TR};
use crate::syntax::ast::{ClassDecl, ConDecl, ConFields, DataDecl, Decl, InstDecl, Lit, Loc, QName, TyVarBind, Type, TypeEquation};

#[derive(Clone, Debug, PartialEq)]
pub enum Kind {
    /// `Type` (canonical form of `TYPE ('BoxedRep 'Lifted)`).
    Star,
    /// A kind constructor (`GHC.Prim.TYPE`, `GHC.Types.Constraint`, `GHC.Types.Symbol`,
    /// `GHC.Num.Integer.Natural`, `GHC.Types.RuntimeRep`, `GHC.Types.'IntRep`, ...).
    Con(String),
    /// Kind application (`TYPE r`, `Maybe a`, `'BoxedRep 'Lifted`, ...).
    App(Rc<Kind>, Rc<Kind>),
    /// Function arrow in kinds (`k1 -> k2`).
    Arr(Rc<Kind>, Rc<Kind>),
    /// Unification variable during kind inference.
    Meta(u32),
    /// A generalised kind variable of a declaration's kind (0-based index).
    Gen(u32),
    /// A nested `forall k1 .. kn. body` in a kind.
    Forall(Vec<u32>, Rc<Kind>),
    /// A variable bound by an enclosing `Kind::Forall`.
    Bound(u32),
}

pub fn arr(a: Kind, b: Kind) -> Kind {
    Kind::Arr(Rc::new(a), Rc::new(b))
}

pub fn lifted_rep() -> Kind {
    Kind::App(
        Rc::new(Kind::Con("GHC.Types.'BoxedRep".into())),
        Rc::new(Kind::Con("GHC.Types.'Lifted".into())),
    )
}

pub fn is_lifted_rep(k: &Kind) -> bool {
    match k {
        Kind::Con(n) => matches!(n.as_str(), "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep"),
        Kind::App(f, a) => {
            matches!(f.as_ref(), Kind::Con(n) if n == "GHC.Types.'BoxedRep")
                && matches!(a.as_ref(), Kind::Con(n) if n == "GHC.Types.'Lifted")
        }
        _ => false,
    }
}

pub fn kapp(f: Kind, a: Kind) -> Kind {
    match &f {
        Kind::Con(n) if n == "GHC.Prim.TYPE" && is_lifted_rep(&a) => Kind::Star,
        Kind::Con(n) if n == "GHC.Prim.CONSTRAINT" && is_lifted_rep(&a) => {
            Kind::Con("GHC.Types.Constraint".into())
        }
        _ => Kind::App(Rc::new(f), Rc::new(a)),
    }
}

pub fn canonical_kind_con(name: &str) -> Kind {
    match name {
        "GHC.Types.Type" | "Data.Kind.Type" | "*" | "★" => Kind::Star,
        "GHC.Types.TYPE" | "GHC.Prim.TYPE" => Kind::Con("GHC.Prim.TYPE".into()),
        "GHC.Types.CONSTRAINT" | "GHC.Prim.CONSTRAINT" => Kind::Con("GHC.Prim.CONSTRAINT".into()),
        "GHC.Types.Constraint" | "Data.Kind.Constraint" => Kind::Con("GHC.Types.Constraint".into()),
        "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep" => lifted_rep(),
        "GHC.Types.UnliftedRep" | "GHC.Types.'UnliftedRep" => Kind::App(
            Rc::new(Kind::Con("GHC.Types.'BoxedRep".into())),
            Rc::new(Kind::Con("GHC.Types.'Unlifted".into())),
        ),
        "GHC.Types.UnliftedType" => Kind::App(
            Rc::new(Kind::Con("GHC.Prim.TYPE".into())),
            Rc::new(Kind::App(
                Rc::new(Kind::Con("GHC.Types.'BoxedRep".into())),
                Rc::new(Kind::Con("GHC.Types.'Unlifted".into())),
            )),
        ),
        "GHC.Types.ZeroBitRep" | "GHC.Types.'ZeroBitRep" => Kind::App(
            Rc::new(Kind::Con("GHC.Types.'TupleRep".into())),
            Rc::new(Kind::Con("Builtin.'[]".into())),
        ),
        "GHC.Types.ZeroBitType" => Kind::App(
            Rc::new(Kind::Con("GHC.Prim.TYPE".into())),
            Rc::new(Kind::App(
                Rc::new(Kind::Con("GHC.Types.'TupleRep".into())),
                Rc::new(Kind::Con("Builtin.'[]".into())),
            )),
        ),
        "GHC.Internal.TypeNats.Nat"
        | "GHC.Internal.TypeLits.Nat"
        | "GHC.TypeNats.Nat"
        | "GHC.TypeLits.Nat"
        | "GHC.Num.Natural.Natural"
        | "GHC.Internal.Bignum.Natural.Natural" => Kind::Con("GHC.Num.Integer.Natural".into()),
        "GHC.Internal.TypeLits.Symbol" | "GHC.TypeLits.Symbol" => Kind::Con("GHC.Types.Symbol".into()),
        "GHC.Types.List" => Kind::Con(LIST.into()),
        _ => Kind::Con(name.to_string()),
    }
}

/// Returns the canonical runtime representation name (`"BoxedRep Lifted"`, `"BoxedRep Unlifted"`,
/// `"IntRep"`, `"WordRep"`, ...) if `k` is a concrete `TYPE <rep>` kind (including `Kind::Star`
/// for `Type = TYPE ('BoxedRep 'Lifted)`), or `None` if `k` is representation-polymorphic or
/// not a `TYPE` kind.
pub fn runtime_rep_of_kind(k: &Kind) -> Option<String> {
    match k {
        Kind::Star => Some("BoxedRep Lifted".into()),
        Kind::Con(c) => match c.as_str() {
            "GHC.Types.Type" | "Data.Kind.Type" | "*" | "★" => Some("BoxedRep Lifted".into()),
            "GHC.Types.UnliftedType" => Some("BoxedRep Unlifted".into()),
            "GHC.Types.ZeroBitType" => Some("ZeroBitRep".into()),
            _ => None,
        },
        Kind::App(f, r)
            if matches!(f.as_ref(), Kind::Con(n) if n == "GHC.Prim.TYPE" || n == "GHC.Types.TYPE") =>
        {
            if is_lifted_rep(r) {
                return Some("BoxedRep Lifted".into());
            }
            match r.as_ref() {
                Kind::Con(n) => {
                    let bare = unqualify(n).trim_start_matches('\'');
                    Some(match bare {
                        "LiftedRep" => "BoxedRep Lifted".to_string(),
                        "UnliftedRep" => "BoxedRep Unlifted".to_string(),
                        "ZeroBitRep" => "ZeroBitRep".to_string(),
                        other => other.to_string(),
                    })
                }
                Kind::App(b, l) => match (b.as_ref(), l.as_ref()) {
                    (Kind::Con(bn), Kind::Con(ln))
                        if unqualify(bn).trim_start_matches('\'') == "BoxedRep" =>
                    {
                        Some(format!("BoxedRep {}", unqualify(ln).trim_start_matches('\'')))
                    }
                    (Kind::Con(bn), Kind::Con(ln))
                        if unqualify(bn).trim_start_matches('\'') == "TupleRep" && ln == "Builtin.'[]" =>
                    {
                        Some("ZeroBitRep".into())
                    }
                    _ => None,
                },
                _ => None,
            }
        }
        _ => None,
    }
}

/// Number of distinct top-level generic kind variables (`Gen(0)..Gen(n-1)`) in a kind.
pub fn count_gens(k: &Kind) -> usize {
    fn go(k: &Kind, max: &mut Option<u32>) {
        match k {
            Kind::Gen(g) => *max = Some(max.map_or(*g, |m| m.max(*g))),
            Kind::Arr(a, b) | Kind::App(a, b) => {
                go(a, max);
                go(b, max);
            }
            Kind::Forall(_, body) => go(body, max),
            _ => {}
        }
    }
    let mut max = None;
    go(k, &mut max);
    max.map_or(0, |m| m as usize + 1)
}

/// Splits a kind into its arrow parameter kinds and final result kind (peeling top-level `Forall`).
pub fn split_arrows(k: &Kind) -> (Vec<Kind>, Kind) {
    let mut params = Vec::new();
    let mut cur = k;
    loop {
        match cur {
            Kind::Forall(_, body) => cur = body,
            Kind::Arr(a, b) => {
                params.push((**a).clone());
                cur = b;
            }
            other => return (params, other.clone()),
        }
    }
}

/// Splits a kind application chain into head and arguments.
pub fn split_apps(mut k: &Kind) -> (&Kind, Vec<&Kind>) {
    let mut args = Vec::new();
    while let Kind::App(f, a) = k {
        args.push(a.as_ref());
        k = f;
    }
    args.reverse();
    (k, args)
}

/// Returns whether a kind still contains any unsolved unification meta.
pub fn has_meta(k: &Kind) -> bool {
    match k {
        Kind::Meta(_) => true,
        Kind::Arr(a, b) | Kind::App(a, b) => has_meta(a) || has_meta(b),
        Kind::Forall(_, body) => has_meta(body),
        _ => false,
    }
}

/// Converts a concrete `Kind` into a checker `Ty` for `Typeable` evidence generation.
pub fn kind_to_ty(k: &Kind) -> Ty {
    match k {
        Kind::Star => Ty::con("GHC.Types.Type"),
        Kind::Con(c) if c == "GHC.Types.Constraint" => Ty::app(
            Ty::con("GHC.Prim.CONSTRAINT"),
            Ty::app(Ty::con("GHC.Types.'BoxedRep"), Ty::con("GHC.Types.'Lifted")),
        ),
        Kind::Con(c) => Ty::Con(c.clone()),
        Kind::Arr(a, b) => Ty::fun(kind_to_ty(a), kind_to_ty(b)),
        Kind::App(f, a) => Ty::app(kind_to_ty(f), kind_to_ty(a)),
        Kind::Forall(_, body) => kind_to_ty(body),
        Kind::Meta(_) | Kind::Gen(_) | Kind::Bound(_) => Ty::con("GHC.Types.Type"),
    }
}

pub fn show(k: &Kind) -> String {
    match k {
        Kind::Star => "*".into(),
        Kind::Con(n) => unqualify(n).to_string(),
        Kind::App(f, a) => {
            let r = match a.as_ref() {
                Kind::Arr(..) | Kind::App(..) | Kind::Forall(..) => format!("({})", show(a)),
                _ => show(a),
            };
            format!("{} {r}", show(f))
        }
        Kind::Arr(a, b) => {
            let l = if matches!(**a, Kind::Arr(..) | Kind::Forall(..)) {
                format!("({})", show(a))
            } else {
                show(a)
            };
            format!("{l} -> {}", show(b))
        }
        Kind::Meta(m) => format!("k{m}"),
        Kind::Gen(g) => format!("k{g}"),
        Kind::Bound(b) => format!("b{b}"),
        Kind::Forall(vs, body) => {
            let binders = vs.iter().map(|v| format!("b{v}")).collect::<Vec<_>>().join(" ");
            format!("forall {binders}. {}", show(body))
        }
    }
}

/// The kinds of type constructors, and the metas of the kind checker.
#[derive(Clone, Default)]
pub struct KindEnv {
    pub tycons: super::env::EnvMap<Kind>,
    metas: Vec<Option<Kind>>,
    bound_counter: u32,
    /// Metas standing for user-written kind variables (`r` in `(a :: TYPE r)`): generalised,
    /// never defaulted by `default_reps`.
    user_metas: Vec<u32>,
}

impl KindEnv {
    pub fn fresh(&mut self) -> Kind {
        self.metas.push(None);
        Kind::Meta(self.metas.len() as u32 - 1)
    }

    fn fresh_bound(&mut self) -> u32 {
        self.bound_counter += 1;
        self.bound_counter
    }

    /// A kind with its solved variables substituted (unsolved ones are `Type`): what is saved
    /// for a module in the module cache, and what `NoPolyKinds` defaults to.
    pub fn resolve(&self, k: &Kind) -> Kind {
        match self.normalize_head(k) {
            Kind::Arr(a, b) => Kind::Arr(Rc::new(self.resolve(&a)), Rc::new(self.resolve(&b))),
            Kind::App(f, a) => {
                let f = self.resolve(&f);
                // An unsolved representation defaults as GHC does: `TYPE r` and `CONSTRAINT r`
                // to `LiftedRep`, `BoxedRep l` to `Lifted` (not to `Type`, which is ill-kinded there).
                let a = match (&f, self.prune(&a)) {
                    (Kind::Con(n), Kind::Meta(_)) if n == "GHC.Prim.TYPE" || n == "GHC.Prim.CONSTRAINT" => lifted_rep(),
                    (Kind::Con(n), Kind::Meta(_)) if n == "GHC.Types.'BoxedRep" => Kind::Con("GHC.Types.'Lifted".into()),
                    _ => self.resolve(&a),
                };
                kapp(f, a)
            }
            Kind::Forall(vs, body) => Kind::Forall(vs, Rc::new(self.resolve(&body))),
            Kind::Meta(_) => Kind::Star,
            other => other,
        }
    }

    fn prune(&self, k: &Kind) -> Kind {
        let mut cur = k.clone();
        while let Kind::Meta(m) = cur {
            match &self.metas[m as usize] {
                Some(next) => cur = next.clone(),
                None => break,
            }
        }
        cur
    }

    fn is_lifted_rep_pruned(&self, k: &Kind) -> bool {
        match self.prune(k) {
            Kind::Con(n) => matches!(n.as_str(), "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep"),
            Kind::App(f, a) => {
                matches!(self.prune(&f), Kind::Con(n) if n == "GHC.Types.'BoxedRep")
                    && matches!(self.prune(&a), Kind::Con(n) if n == "GHC.Types.'Lifted")
            }
            _ => false,
        }
    }

    fn normalize_head(&self, k: &Kind) -> Kind {
        let k = self.prune(k);
        if let Kind::App(ref f, ref a) = k {
            match self.prune(f) {
                Kind::Con(ref n) if n == "GHC.Prim.TYPE" && self.is_lifted_rep_pruned(a) => {
                    return Kind::Star;
                }
                Kind::Con(ref n) if n == "GHC.Prim.CONSTRAINT" && self.is_lifted_rep_pruned(a) => {
                    return Kind::Con("GHC.Types.Constraint".into());
                }
                _ => {}
            }
        }
        k
    }

    fn is_type_kind(&self, k: &Kind) -> bool {
        match self.normalize_head(k) {
            Kind::Star => true,
            Kind::App(f, _) => matches!(self.prune(&f), Kind::Con(n) if n == "GHC.Prim.TYPE"),
            _ => false,
        }
    }

    fn is_constraint_kind(&self, k: &Kind) -> bool {
        match self.normalize_head(k) {
            Kind::Con(n) if n == "GHC.Types.Constraint" => true,
            Kind::App(f, _) => matches!(self.prune(&f), Kind::Con(n) if n == "GHC.Prim.CONSTRAINT"),
            _ => false,
        }
    }

    fn subst_bound(k: &Kind, map: &[(u32, Kind)]) -> Kind {
        match k {
            Kind::Bound(b) => map.iter().find(|(id, _)| id == b).map_or_else(|| k.clone(), |(_, v)| v.clone()),
            Kind::Arr(a, b) => arr(Self::subst_bound(a, map), Self::subst_bound(b, map)),
            Kind::App(f, a) => kapp(Self::subst_bound(f, map), Self::subst_bound(a, map)),
            Kind::Forall(vs, body) => {
                let filtered: Vec<(u32, Kind)> = map.iter().filter(|(id, _)| !vs.contains(id)).cloned().collect();
                Kind::Forall(vs.clone(), Rc::new(Self::subst_bound(body, &filtered)))
            }
            _ => k.clone(),
        }
    }

    pub fn instantiate_forall(&mut self, k: &Kind) -> Kind {
        let mut cur = self.normalize_head(k);
        while let Kind::Forall(vs, body) = cur {
            let subst: Vec<(u32, Kind)> = vs.iter().map(|&id| (id, self.fresh())).collect();
            cur = self.normalize_head(&Self::subst_bound(&body, &subst));
        }
        cur
    }

    pub fn unify(&mut self, a: &Kind, b: &Kind) -> Result<(), ()> {
        let a = self.normalize_head(a);
        let b = self.normalize_head(b);
        match (&a, &b) {
            (Kind::Meta(x), Kind::Meta(y)) if x == y => Ok(()),
            (Kind::Meta(x), t) | (t, Kind::Meta(x)) => {
                if occurs(&self.zonk(t), *x) {
                    return Err(());
                }
                self.metas[*x as usize] = Some(t.clone());
                Ok(())
            }
            (Kind::Star, Kind::Star) => Ok(()),
            (Kind::Star, Kind::App(f, r)) | (Kind::App(f, r), Kind::Star)
                if matches!(self.prune(f), Kind::Con(ref n) if n == "GHC.Prim.TYPE") =>
            {
                let lifted = lifted_rep();
                self.unify(r, &lifted)
            }
            (Kind::Con(c), Kind::App(f, r)) | (Kind::App(f, r), Kind::Con(c))
                if c == "GHC.Types.Constraint"
                    && matches!(self.prune(f), Kind::Con(ref n) if n == "GHC.Prim.CONSTRAINT") =>
            {
                let lifted = lifted_rep();
                self.unify(r, &lifted)
            }
            (Kind::Con(x), Kind::Con(y)) if x == y => Ok(()),
            (Kind::Gen(x), Kind::Gen(y)) if x == y => Ok(()),
            (Kind::Bound(x), Kind::Bound(y)) if x == y => Ok(()),
            (Kind::Arr(a1, b1), Kind::Arr(a2, b2)) => {
                self.unify(a1, a2)?;
                self.unify(b1, b2)
            }
            (Kind::App(f1, a1), Kind::App(f2, a2)) => {
                self.unify(f1, f2)?;
                self.unify(a1, a2)
            }
            (Kind::Forall(vs1, b1), Kind::Forall(vs2, b2)) if vs1.len() == vs2.len() => {
                let fresh: Vec<Kind> = (0..vs1.len()).map(|_| self.fresh()).collect();
                let s1: Vec<(u32, Kind)> = vs1.iter().copied().zip(fresh.iter().cloned()).collect();
                let s2: Vec<(u32, Kind)> = vs2.iter().copied().zip(fresh).collect();
                let body1 = Self::subst_bound(b1, &s1);
                let body2 = Self::subst_bound(b2, &s2);
                self.unify(&body1, &body2)
            }
            (Kind::Forall(vs, body), other) | (other, Kind::Forall(vs, body)) => {
                let subst: Vec<(u32, Kind)> = vs.iter().map(|&id| (id, self.fresh())).collect();
                let inst = Self::subst_bound(body, &subst);
                self.unify(&inst, other)
            }
            _ => Err(()),
        }
    }

    pub fn zonk(&self, k: &Kind) -> Kind {
        match self.normalize_head(k) {
            Kind::Arr(a, b) => Kind::Arr(self.zonk_rc(&a), self.zonk_rc(&b)),
            Kind::App(f, a) => {
                let (f2, a2) = (self.zonk_rc(&f), self.zonk_rc(&a));
                match f2.as_ref() {
                    Kind::Con(n) if n == "GHC.Prim.TYPE" && is_lifted_rep(&a2) => Kind::Star,
                    Kind::Con(n) if n == "GHC.Prim.CONSTRAINT" && is_lifted_rep(&a2) => {
                        Kind::Con("GHC.Types.Constraint".into())
                    }
                    _ => Kind::App(f2, a2),
                }
            }
            Kind::Forall(vs, body) => Kind::Forall(vs, self.zonk_rc(&body)),
            other => other,
        }
    }

    /// Keep closed arrow tails shared; solved metas are observed anew on every walk.
    fn zonk_rc(&self, k: &Rc<Kind>) -> Rc<Kind> {
        match &**k {
            Kind::Star | Kind::Gen(_) | Kind::Bound(_) | Kind::Con(_) => k.clone(),
            Kind::Meta(m) if self.metas[*m as usize].is_none() => k.clone(),
            Kind::Arr(a, b) => {
                let (a2, b2) = (self.zonk_rc(a), self.zonk_rc(b));
                if Rc::ptr_eq(a, &a2) && Rc::ptr_eq(b, &b2) {
                    k.clone()
                } else {
                    Rc::new(Kind::Arr(a2, b2))
                }
            }
            Kind::App(f, a) => {
                let (f2, a2) = (self.zonk_rc(f), self.zonk_rc(a));
                match f2.as_ref() {
                    Kind::Con(n) if n == "GHC.Prim.TYPE" && is_lifted_rep(&a2) => Rc::new(Kind::Star),
                    Kind::Con(n) if n == "GHC.Prim.CONSTRAINT" && is_lifted_rep(&a2) => {
                        Rc::new(Kind::Con("GHC.Types.Constraint".into()))
                    }
                    _ if Rc::ptr_eq(f, &f2) && Rc::ptr_eq(a, &a2) => k.clone(),
                    _ => Rc::new(Kind::App(f2, a2)),
                }
            }
            Kind::Forall(vs, body) => {
                let b2 = self.zonk_rc(body);
                if Rc::ptr_eq(body, &b2) {
                    k.clone()
                } else {
                    Rc::new(Kind::Forall(vs.clone(), b2))
                }
            }
            _ => Rc::new(self.zonk(k)),
        }
    }

    /// Replaces unsolved metas by generic kind variables, in order of appearance.
    /// Callers can pre-seed `map` with explicit `forall` binder metas (filtered to
    /// unsolved metas that actually appear) to fix their order.
    /// GHC never generalises an inferred kind over a representation: unsolved `r` in
    /// `TYPE r`/`CONSTRAINT r` becomes `LiftedRep` and `l` in `BoxedRep l` becomes `Lifted`.
    /// Metas in `keep` (user-written kind variables) are left polymorphic.
    fn default_reps(&mut self, k: &Kind, keep: &[u32]) {
        match k {
            Kind::App(f, a) => {
                if let (Kind::Con(n), Kind::Meta(m)) = (self.prune(f), self.prune(a)) {
                    if !keep.contains(&m) {
                        let v = match n.as_str() {
                            "GHC.Prim.TYPE" | "GHC.Prim.CONSTRAINT" => Some(lifted_rep()),
                            "GHC.Types.'BoxedRep" => Some(Kind::Con("GHC.Types.'Lifted".into())),
                            _ => None,
                        };
                        if let Some(v) = v {
                            self.metas[m as usize] = Some(v);
                            return;
                        }
                    }
                }
                self.default_reps(f, keep);
                self.default_reps(a, keep);
            }
            Kind::Arr(a, b) => {
                self.default_reps(a, keep);
                self.default_reps(b, keep);
            }
            Kind::Forall(_, body) => self.default_reps(body, keep),
            _ => {}
        }
    }

    pub fn generalise(&mut self, k: &Kind, map: &mut Vec<u32>) -> Kind {
        match self.normalize_head(k) {
            Kind::Meta(m) => {
                let idx = match map.iter().position(|x| *x == m) {
                    Some(i) => i,
                    None => {
                        map.push(m);
                        map.len() - 1
                    }
                };
                Kind::Gen(idx as u32)
            }
            Kind::Arr(a, b) => {
                let a2 = self.generalise(&a, map);
                arr(a2, self.generalise(&b, map))
            }
            Kind::App(f, a) => {
                let f2 = self.generalise(&f, map);
                let a2 = self.generalise(&a, map);
                kapp(f2, a2)
            }
            Kind::Forall(vs, body) => Kind::Forall(vs, Rc::new(self.generalise(&body, map))),
            other => other,
        }
    }

    /// Generalises `k`, placing any unsolved metas from `explicit_order` that appear in `k`
    /// first, followed by any remaining unsolved metas in left-to-right order of appearance.
    fn generalise_with_order(&mut self, k: &Kind, explicit_order: &[u32]) -> Kind {
        let keep: Vec<u32> = explicit_order
            .iter()
            .chain(self.user_metas.iter())
            .filter_map(|&m| match self.prune(&Kind::Meta(m)) {
                Kind::Meta(pm) => Some(pm),
                _ => None,
            })
            .collect();
        self.default_reps(&self.zonk(k), &keep);
        let zonked = self.zonk(k);
        let mut map = Vec::new();
        for &m in explicit_order {
            if let Kind::Meta(pm) = self.prune(&Kind::Meta(m)) {
                if occurs(&zonked, pm) && !map.contains(&pm) {
                    map.push(pm);
                }
            }
        }
        self.generalise(&zonked, &mut map)
    }

    /// Instantiates generic kind variables with fresh metas.
    pub fn instantiate(&mut self, k: &Kind, args: &mut Vec<Kind>) -> Kind {
        match k {
            Kind::Gen(g) => {
                while args.len() <= *g as usize {
                    let m = self.fresh();
                    args.push(m);
                }
                args[*g as usize].clone()
            }
            Kind::Arr(a, b) => {
                let a2 = self.instantiate(a, args);
                arr(a2, self.instantiate(b, args))
            }
            Kind::App(f, a) => {
                let f2 = self.instantiate(f, args);
                let a2 = self.instantiate(a, args);
                kapp(f2, a2)
            }
            Kind::Forall(vs, body) => Kind::Forall(vs.clone(), Rc::new(self.instantiate(body, args))),
            other => other.clone(),
        }
    }
}

fn occurs(k: &Kind, m: u32) -> bool {
    match k {
        Kind::Meta(x) => *x == m,
        Kind::Arr(a, b) | Kind::App(a, b) => occurs(a, m) || occurs(b, m),
        Kind::Forall(_, body) => occurs(body, m),
        _ => false,
    }
}

#[cfg(test)]
mod sharing_tests {
    use super::*;

    #[test]
    fn zonking_shares_unchanged_tails_and_observes_later_solutions() {
        let mut env = KindEnv::default();
        let meta = env.fresh();
        let left = Rc::new(meta.clone());
        let tail = Rc::new(arr(Kind::Star, Kind::Star));
        let kind = Kind::Arr(left.clone(), tail.clone());
        let Kind::Arr(before, before_tail) = env.zonk(&kind) else { panic!() };
        assert!(Rc::ptr_eq(&before, &left));
        assert!(Rc::ptr_eq(&before_tail, &tail));
        env.unify(&meta, &Kind::Star).unwrap();
        let Kind::Arr(after, after_tail) = env.zonk(&kind) else { panic!() };
        assert_eq!(*after, Kind::Star);
        assert!(Rc::ptr_eq(&after_tail, &tail));
        assert_eq!(*before, meta, "solving does not mutate shared kind nodes");
        let unsolved = env.fresh();
        assert_eq!(env.resolve(&unsolved), Kind::Star);
        assert_eq!(env.zonk(&unsolved), unsolved);
    }

    #[test]
    fn generic_kind_instantiations_remain_independent_and_ordered() {
        let mut env = KindEnv::default();
        let generic = Rc::new(Kind::Gen(0));
        let scheme = Kind::Arr(generic.clone(), generic);
        let first = env.instantiate(&scheme, &mut Vec::new());
        let second = env.instantiate(&scheme, &mut Vec::new());
        let (Kind::Arr(a, b), Kind::Arr(c, d)) = (first, second) else { panic!() };
        assert_eq!(a, b);
        assert_eq!(c, d);
        assert_ne!(a, c);
        env.unify(&a, &Kind::Star).unwrap();
        assert!(matches!(env.prune(&c), Kind::Meta(_)));
        env.unify(&c, &arr(Kind::Star, Kind::Star)).unwrap();
        assert_eq!(env.prune(&b), Kind::Star);
        assert_eq!(env.prune(&d), arr(Kind::Star, Kind::Star));
        let (x, y) = (env.fresh(), env.fresh());
        let mut names = Vec::new();
        assert_eq!(env.generalise(&arr(y.clone(), x.clone()), &mut names), arr(Kind::Gen(0), Kind::Gen(1)));
        let (Kind::Meta(x), Kind::Meta(y)) = (x, y) else { panic!() };
        assert_eq!(names, [y, x]);
    }

    #[test]
    fn shared_arrows_retain_occurs_checks_and_kind_mismatches() {
        let mut env = KindEnv::default();
        let variable = env.fresh();
        assert!(env.unify(&variable, &arr(variable.clone(), Kind::Star)).is_err());
        assert_eq!(env.prune(&variable), variable);
        assert!(env.unify(&Kind::Star, &arr(Kind::Star, Kind::Star)).is_err());
        assert!(env.unify(&variable, &variable).is_ok());
    }

    #[test]
    fn type_rep_and_lifted_star_unify() {
        let mut env = KindEnv::default();
        let r = env.fresh();
        let type_r = kapp(Kind::Con("GHC.Prim.TYPE".into()), r.clone());
        env.unify(&type_r, &Kind::Star).unwrap();
        assert_eq!(env.zonk(&r), lifted_rep());
        assert_eq!(env.zonk(&type_r), Kind::Star);
        let int_rep = kapp(Kind::Con("GHC.Prim.TYPE".into()), Kind::Con("GHC.Types.'IntRep".into()));
        assert!(env.unify(&int_rep, &Kind::Star).is_err());
    }

    #[test]
    fn distinct_concrete_runtime_reps_never_unify() {
        let mut env = KindEnv::default();
        let type_con = || Kind::Con("GHC.Prim.TYPE".into());
        let lifted = kapp(type_con(), lifted_rep());
        let lifted_syn = kapp(type_con(), canonical_kind_con("GHC.Types.LiftedRep"));
        let unlifted = kapp(type_con(), canonical_kind_con("GHC.Types.UnliftedRep"));
        let unlifted_type = canonical_kind_con("GHC.Types.UnliftedType");
        assert_eq!(lifted, Kind::Star);
        assert_eq!(lifted_syn, Kind::Star);
        assert_eq!(unlifted, unlifted_type);

        let concrete = [
            ("BoxedRep Lifted", Kind::Star),
            ("BoxedRep Unlifted", unlifted),
            ("IntRep", kapp(type_con(), Kind::Con("GHC.Types.'IntRep".into()))),
            ("WordRep", kapp(type_con(), Kind::Con("GHC.Types.'WordRep".into()))),
            ("Int64Rep", kapp(type_con(), Kind::Con("GHC.Types.'Int64Rep".into()))),
            ("Word64Rep", kapp(type_con(), Kind::Con("GHC.Types.'Word64Rep".into()))),
            ("AddrRep", kapp(type_con(), Kind::Con("GHC.Types.'AddrRep".into()))),
            ("FloatRep", kapp(type_con(), Kind::Con("GHC.Types.'FloatRep".into()))),
            ("DoubleRep", kapp(type_con(), Kind::Con("GHC.Types.'DoubleRep".into()))),
        ];
        for (i, (name_i, k_i)) in concrete.iter().enumerate() {
            assert_eq!(runtime_rep_of_kind(k_i).as_deref(), Some(*name_i));
            assert!(env.unify(k_i, k_i).is_ok());
            for (j, (_, k_j)) in concrete.iter().enumerate() {
                if i != j {
                    assert!(env.unify(k_i, k_j).is_err(), "expected {name_i} not to unify with index {j}");
                }
            }
        }
        // Polymorphic TYPE r has no concrete rep.
        let poly = kapp(type_con(), Kind::Gen(0));
        assert_eq!(runtime_rep_of_kind(&poly), None);
    }
}

/// Environment of type variables in a declaration: name to kind.
type TyVars = HashMap<String, Kind>;

/// Local data constructors in the module currently being kind-checked, so promoted data
/// constructors can be kind-checked before `env.datacons` is populated.
pub(super) type LocalCons<'a> = HashMap<String, (&'a DataDecl, &'a ConDecl)>;

fn is_wired_in_kind(full: &str) -> bool {
    if let Some(prim) = full.strip_prefix("GHC.Prim.") {
        if super::UNLIFTED_PRIM_TYCONS.iter().any(|(n, _)| *n == prim) {
            return true;
        }
    }
    matches!(
        full,
        "Builtin.()"
            | "Builtin.[]"
            | "Builtin.->"
            | "Builtin.~"
            | "Builtin.~~"
            | "GHC.Types.->"
            | "GHC.Types.~"
            | "GHC.Types.~~"
            | "GHC.Types.Any"
            | "GHC.Prim.TYPE"
            | "GHC.Types.TYPE"
            | "GHC.Prim.CONSTRAINT"
            | "GHC.Types.CONSTRAINT"
            | "GHC.Prim.FUN"
            | "GHC.Prim.Proxy#"
            | "GHC.Prim.State#"
            | "GHC.Prim.Int#"
            | "GHC.Prim.Word#"
            | "GHC.Prim.Int8#"
            | "GHC.Prim.Word8#"
            | "GHC.Prim.Int16#"
            | "GHC.Prim.Word16#"
            | "GHC.Prim.Int32#"
            | "GHC.Prim.Word32#"
            | "GHC.Prim.Int64#"
            | "GHC.Prim.Word64#"
            | "GHC.Prim.Float#"
            | "GHC.Prim.Double#"
            | "GHC.Prim.Char#"
            | "GHC.Prim.Addr#"
    )
}

fn kind_constructor_locations(ty: &Type, locations: &mut Vec<(String, Loc)>) {
    match ty {
        Type::Con(name, loc) => locations.push((global_tycon_name(name), *loc)),
        Type::App(f, a) | Type::Fun(f, a) => {
            kind_constructor_locations(f, locations);
            kind_constructor_locations(a, locations);
        }
        Type::MultFun(m, f, a) => {
            kind_constructor_locations(m, locations);
            kind_constructor_locations(f, locations);
            kind_constructor_locations(a, locations);
        }
        Type::Sig(body, _) | Type::Forall { body, .. } | Type::Qual(_, body) => {
            kind_constructor_locations(body, locations);
        }
        Type::List(elem, _) => kind_constructor_locations(elem, locations),
        Type::Tuple(elems, _) => {
            for elem in elems {
                kind_constructor_locations(elem, locations);
            }
        }
        _ => {}
    }
}

fn is_kind_primitive(name: &str) -> bool {
    if name == ARROW || name.starts_with('#') || unqualify(name).starts_with('\'') {
        return true;
    }
    name.strip_prefix("GHC.Types.").or_else(|| name.strip_prefix("GHC.Prim.")).is_some_and(|name| {
        matches!(name, "Type" | "Constraint" | "TYPE" | "CONSTRAINT" | "RuntimeRep" | "Levity" | "Multiplicity" | "VecCount" | "VecElem")
    })
}

fn kind_for_diagnostic(ty: &Ty) -> Ty {
    let Ty::App(constructor, argument) = ty else { return ty.clone() };
    if matches!(constructor.as_ref(), Ty::Con(name) if matches!(name.as_str(), "GHC.Types.TYPE" | "GHC.Prim.TYPE")) {
        let lifted = match argument.as_ref() {
            Ty::Con(name) => matches!(name.as_str(), "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep"),
            Ty::App(rep, levity) => {
                matches!(rep.as_ref(), Ty::Con(name) if name == "GHC.Types.'BoxedRep")
                    && matches!(levity.as_ref(), Ty::Con(name) if name == "GHC.Types.'Lifted")
            }
            _ => false,
        };
        if lifted {
            return Ty::con("GHC.Types.Type");
        }
    }
    Ty::app(kind_for_diagnostic(constructor), kind_for_diagnostic(argument))
}

fn lit_kind_con(l: &Lit) -> String {
    match l {
        Lit::Int(s) => format!("#{s}"),
        Lit::Str(s) => format!("#{s:?}"),
        Lit::Char(c) => format!("#{c:?}"),
        Lit::Frac(s) => format!("#{s}"),
        Lit::Prim(p) => format!("#{p:?}"),
    }
}

fn strip_promoted_tick(full: &str) -> Option<String> {
    match full.rfind('.') {
        Some(i) => full[i + 1..].strip_prefix('\'').map(|bare| format!("{}.{bare}", &full[..i])),
        None => full.strip_prefix('\'').map(str::to_string),
    }
}

fn split_type_arrows(mut t: &Type) -> (Vec<&TyVarBind>, Vec<&Type>, &Type) {
    let mut binders = Vec::new();
    let mut args = Vec::new();
    loop {
        match t {
            Type::Forall { binders: bs, body, .. } => {
                binders.extend(bs.iter());
                t = body;
            }
            Type::Fun(a, b) | Type::MultFun(_, a, b) => {
                args.push(a.as_ref());
                t = b;
            }
            _ => break,
        }
    }
    (binders, args, t)
}

struct PendingData<'a> {
    dd: &'a DataDecl,
    vars: TyVars,
    kvars: TyVars,
    has_sig: bool,
    rep_res_k: Option<Kind>,
}

/// If `t` is a data family representation type application (`R:... a b ...`) defined in `module`,
/// returns its unqualified constructor name (`R:...`).
fn data_rep_head<'a>(mut t: &'a Type, module: &str) -> Option<&'a str> {
    loop {
        match t {
            Type::App(f, _) | Type::Sig(f, _) => t = f,
            Type::Con(q, _)
                if q.name.starts_with("R:")
                    && q.qual.as_deref().is_none_or(|m| m == module) =>
            {
                return Some(q.name.as_str());
            }
            _ => return None,
        }
    }
}

struct PendingSyn<'a> {
    rhs: &'a Type,
    loc: Loc,
    vars: TyVars,
    kvars: TyVars,
    res_k: Kind,
    has_sig: bool,
}

struct PendingClass<'a> {
    cd: &'a ClassDecl,
    vars: TyVars,
    kvars: TyVars,
}

struct PendingFamily<'a> {
    full: String,
    equations: &'a [TypeEquation],
    has_sig: bool,
}

impl Checker {
    pub(super) fn warn_kind_constructors(&mut self, kinds: &[Type]) {
        for kind in kinds {
            let Ok(ty) = self.convert_type(kind, &mut Vec::new()) else { continue };
            let ty = kind_for_diagnostic(&ty);
            let mut locations = Vec::new();
            kind_constructor_locations(kind, &mut locations);
            let mut head = kind;
            while let Type::App(f, _) = head {
                head = f;
            }
            let expansion = if let Type::Con(alias, _) = head {
                self.env.synonyms.contains_key(&global_tycon_name(alias))
                    .then(|| format!("\n‘{}’ expands to ‘{}’ here.", alias.name, self.show(&ty)))
            } else {
                None
            };
            self.warn_kind_type(&ty, kind.loc(), &mut locations, expansion.as_deref().unwrap_or(""));
        }
    }

    fn warn_kind_type(&mut self, ty: &Ty, loc: Loc, locations: &mut Vec<(String, Loc)>, expansion: &str) {
        let (head, args) = ty.split_apps();
        match head {
            Ty::Con(name) if !is_kind_primitive(name) => {
                let site = locations.iter().position(|(candidate, _)| candidate == name)
                    .map_or(loc, |index| locations.remove(index).1);
                let shown = self.show(ty);
                self.warnings.push((
                    site,
                    format!("Using ‘{shown}’ as a kind requires DataKinds{expansion}"),
                    crate::diagnostic::Warning::DataKindsTypeConstructors,
                ));
            }
            Ty::Forall(_, _, body) | Ty::ForallVis(_, body) | Ty::Qual(_, body) => self.warn_kind_type(body, loc, locations, expansion),
            _ => {}
        }
        for arg in args {
            self.warn_kind_type(arg, loc, locations, expansion);
        }
    }

    fn kind_err<T>(&self, loc: Loc, msg: String) -> TR<T> {
        Err(TcError { loc, msg })
    }

    /// Converts a checker `Ty` (such as a synonym RHS or constructor scheme) into a `Kind`,
    /// substituting `Ty::Gen(i)` via `gen_args` (allocating fresh metas if needed).
    fn kind_from_ty(&mut self, ty: &Ty, gen_args: &mut Vec<Kind>) -> Kind {
        match ty {
            Ty::Con(c) => canonical_kind_con(c),
            Ty::Gen(i) => {
                while gen_args.len() <= *i as usize {
                    let m = self.kinds.fresh();
                    gen_args.push(m);
                }
                gen_args[*i as usize].clone()
            }
            Ty::App(f, a) => {
                if let Some((x, y)) = ty.as_fun() {
                    let kx = self.kind_from_ty(x, gen_args);
                    let ky = self.kind_from_ty(y, gen_args);
                    return arr(kx, ky);
                }
                let kf = self.kind_from_ty(f, gen_args);
                let ka = self.kind_from_ty(a, gen_args);
                kapp(kf, ka)
            }
            Ty::ForallVis(_, body) => {
                let arg_k = self.kinds.fresh();
                let body_k = self.kind_from_ty(body, gen_args);
                arr(arg_k, body_k)
            }
            Ty::Qual(_, body) | Ty::Forall(_, _, body) => self.kind_from_ty(body, gen_args),
            Ty::Meta(_) | Ty::Skol(..) | Ty::Bound(_) => self.kinds.fresh(),
        }
    }

    /// Promoted kind of a data constructor `Mod.'Con` (or builtin promoted constructor).
    fn promoted_con_kind(&mut self, name: &str, local_cons: &LocalCons<'_>) -> Option<Kind> {
        // Builtin promoted constructors: `'[]`, `':`, `'()`, `'(,)`, ...
        if name == "Builtin.'[]" {
            let a = self.kinds.fresh();
            return Some(kapp(Kind::Con(LIST.into()), a));
        }
        if name == "Builtin.':" {
            let a = self.kinds.fresh();
            let list_a = kapp(Kind::Con(LIST.into()), a.clone());
            return Some(arr(a, arr(list_a.clone(), list_a)));
        }
        if name == "Builtin.'()" {
            return Some(Kind::Con("Builtin.()".into()));
        }
        if let Some(inner) = name.strip_prefix("Builtin.'(").and_then(|r| r.strip_suffix(')')) {
            if !inner.is_empty() && inner.chars().all(|c| c == ',') {
                let n = inner.len() + 1;
                let vars: Vec<Kind> = (0..n).map(|_| self.kinds.fresh()).collect();
                let res = vars.iter().cloned().fold(Kind::Con(Ty::tuple_con(n)), kapp);
                return Some(vars.into_iter().rev().fold(res, |acc, v| arr(v, acc)));
            }
        }
        let value_key = match strip_promoted_tick(name) {
            Some(k) => k,
            None => match local_cons.get(name).copied() {
                Some((dd, _)) if dd.type_data => name.to_string(),
                _ => return None,
            },
        };
        if let Some(dc) = self.env.datacons.get(&value_key).cloned() {
            let mut gen_args = Vec::new();
            return Some(self.kind_from_ty(&dc.scheme.ty, &mut gen_args));
        }
        if let Some((dd, cd)) = local_cons.get(&value_key).copied() {
            let mut kvars = HashMap::new();
            let mut bound = Vec::new();
            let mut order = Vec::new();
            let res = match &cd.gadt_result {
                Some(r) => self.kind_from_type_full(r, &mut kvars, &mut bound, false, &mut order),
                None => {
                    let head = Kind::Con(format!("{}.{}", self.module, dd.name));
                    dd.tyvars.iter().fold(head, |acc, tv| {
                        let kv = kvars.entry(tv.name.clone()).or_insert_with(|| self.kinds.fresh()).clone();
                        kapp(acc, kv)
                    })
                }
            };
            let fields: Vec<Kind> = match &cd.fields {
                ConFields::Positional(fs) => fs
                    .iter()
                    .map(|f| self.kind_from_type_full(&f.ty, &mut kvars, &mut bound, false, &mut order))
                    .collect(),
                ConFields::Record(groups) => groups
                    .iter()
                    .flat_map(|(ns, f)| {
                        let fk = self.kind_from_type_full(&f.ty, &mut kvars, &mut bound, false, &mut order);
                        std::iter::repeat_n(fk, ns.len())
                    })
                    .collect(),
            };
            return Some(fields.into_iter().rev().fold(res, |acc, f| arr(f, acc)));
        }
        None
    }

    /// The kind of a type, unifying as needed.
    fn kind_of(&mut self, t: &Type, vars: &mut TyVars, kvars: &mut TyVars, local_cons: &LocalCons<'_>, loc: Loc) -> TR<Kind> {
        match t {
            Type::Var(name, _) => match vars.get(name) {
                Some(k) => Ok(k.clone()),
                None => {
                    let k = self.kinds.fresh();
                    vars.insert(name.clone(), k.clone());
                    Ok(k)
                }
            },
            Type::Con(q, _) => {
                if q.qual.is_none() && q.name.starts_with('?') {
                    let a = self.kinds.fresh();
                    return Ok(arr(a, Kind::Con("GHC.Types.Constraint".into())));
                }
                let name = global_tycon_name(q);
                if let Some(k) = self.kinds.tycons.get(&name).cloned() {
                    let mut args = Vec::new();
                    return Ok(self.kinds.instantiate(&k, &mut args));
                }
                if let Some(k) = self.promoted_con_kind(&name, local_cons) {
                    return Ok(k);
                }
                Ok(self.kinds.fresh())
            }
            Type::App(f, a) => {
                let kf = self.kind_of(f, vars, kvars, local_cons, loc)?;
                let kf = self.kinds.instantiate_forall(&kf);
                let expects_constraint = matches!(
                    self.kinds.prune(&kf),
                    Kind::Arr(ref arg_k, _) if self.kinds.is_constraint_kind(arg_k)
                );
                let ka = if expects_constraint
                    && (matches!(a.as_ref(), Type::Tuple(..))
                        || matches!(a.as_ref(), Type::Con(q, _) if global_tycon_name(q) == "Builtin.()"))
                {
                    self.expect_constraint(a, vars, kvars, local_cons, loc)?;
                    Kind::Con("GHC.Types.Constraint".into())
                } else {
                    self.kind_of(a, vars, kvars, local_cons, loc)?
                };
                let r = self.kinds.fresh();
                let expected = arr(ka, r.clone());
                if self.kinds.unify(&kf, &expected).is_err() {
                    let shown = show(&self.kinds.zonk(&kf));
                    let head = type_head_name(t);
                    return self.kind_err(
                        loc,
                        format!("Expected kind ‘{}’, but ‘{head}’ has kind ‘{shown}’", show(&expected)),
                    );
                }
                Ok(r)
            }
            Type::Fun(a, b) => {
                self.expect_type(a, vars, kvars, local_cons, loc)?;
                self.expect_type(b, vars, kvars, local_cons, loc)?;
                Ok(Kind::Star)
            }
            Type::MultFun(m, a, b) => {
                let km = self.kind_of(m, vars, kvars, local_cons, loc)?;
                let mult_k = Kind::Con("GHC.Types.Multiplicity".into());
                if self.kinds.unify(&km, &mult_k).is_err() {
                    let shown = show(&self.kinds.zonk(&km));
                    let head = type_head_name(m);
                    return self.kind_err(
                        loc,
                        format!("Expected kind ‘Multiplicity’, but ‘{head}’ has kind ‘{shown}’"),
                    );
                }
                self.expect_type(a, vars, kvars, local_cons, loc)?;
                self.expect_type(b, vars, kvars, local_cons, loc)?;
                Ok(Kind::Star)
            }
            Type::List(e, _) => {
                let k = self.kind_of(e, vars, kvars, local_cons, loc)?;
                if !self.is_family_kind(&k) && self.kinds.unify(&k, &Kind::Star).is_err() {
                    let shown = show(&self.kinds.zonk(&k));
                    let head = type_head_name(e);
                    return self.kind_err(
                        loc,
                        format!("Expected a lifted type ‘Type’, but ‘{head}’ has kind ‘{shown}’"),
                    );
                }
                Ok(Kind::Star)
            }
            Type::Tuple(ts, _) => {
                if ts.is_empty() {
                    return Ok(Kind::Star);
                }
                let mut ks = Vec::with_capacity(ts.len());
                for x in ts {
                    ks.push(self.kind_of(x, vars, kvars, local_cons, loc)?);
                }
                if ks.iter().any(|k| self.kinds.is_constraint_kind(k)) {
                    let c = Kind::Con("GHC.Types.Constraint".into());
                    for (x, k) in ts.iter().zip(&ks) {
                        if !self.kinds.is_constraint_kind(k) && self.kinds.unify(k, &c).is_err() {
                            let shown = show(&self.kinds.zonk(k));
                            let head = type_head_name(x);
                            return self.kind_err(loc, format!("Expected a constraint, but ‘{head}’ has kind ‘{shown}’"));
                        }
                    }
                    return Ok(c);
                }
                for (x, k) in ts.iter().zip(&ks) {
                    self.check_is_type_kind(x, k, loc)?;
                }
                Ok(Kind::Star)
            }
            Type::Forall { binders, body, .. } => {
                let mut saved_vars = Vec::with_capacity(binders.len());
                let mut saved_kvars = Vec::with_capacity(binders.len());
                for b in binders {
                    let k = match &b.kind {
                        Some(tk) => self.kind_from_type_in_scope(tk, kvars),
                        None => self.kinds.fresh(),
                    };
                    saved_vars.push((b.name.clone(), vars.insert(b.name.clone(), k)));
                    if !kvars.contains_key(&b.name) {
                        let km = self.kinds.fresh();
                        saved_kvars.push((b.name.clone(), kvars.insert(b.name.clone(), km)));
                    }
                }
                let res = self.kind_of(body, vars, kvars, local_cons, loc);
                for (name, old) in saved_vars.into_iter().rev() {
                    match old {
                        Some(v) => { vars.insert(name, v); }
                        None => { vars.remove(&name); }
                    }
                }
                for (name, old) in saved_kvars.into_iter().rev() {
                    match old {
                        Some(v) => { kvars.insert(name, v); }
                        None => { kvars.remove(&name); }
                    }
                }
                let kb = res?;
                if self.kinds.is_constraint_kind(&kb) {
                    Ok(Kind::Con("GHC.Types.Constraint".into()))
                } else if matches!(self.kinds.prune(&kb), Kind::Meta(_)) {
                    Ok(kb)
                } else {
                    self.check_is_type_kind(body, &kb, loc)?;
                    Ok(Kind::Star)
                }
            }
            Type::Qual(ctx, body) => {
                for c in ctx {
                    self.expect_constraint(c, vars, kvars, local_cons, loc)?;
                }
                let kb = self.kind_of(body, vars, kvars, local_cons, loc)?;
                if self.kinds.is_constraint_kind(&kb) {
                    Ok(Kind::Con("GHC.Types.Constraint".into()))
                } else if matches!(self.kinds.prune(&kb), Kind::Meta(_)) {
                    Ok(kb)
                } else {
                    self.check_is_type_kind(body, &kb, loc)?;
                    Ok(Kind::Star)
                }
            }
            Type::Sig(t, k) => {
                let ks = self.kind_from_type_in_scope(k, kvars);
                // Allow `() :: Constraint` and `(a, b) :: Constraint` (constraint tuples share syntax with tuples).
                if self.kinds.is_constraint_kind(&ks)
                    && (matches!(&**t, Type::Tuple(..))
                        || matches!(&**t, Type::Con(q, _) if global_tycon_name(q) == "Builtin.()"))
                {
                    self.expect_constraint(t, vars, kvars, local_cons, loc)?;
                    return Ok(ks);
                }
                let kt = self.kind_of(t, vars, kvars, local_cons, loc)?;
                if self.kinds.unify(&kt, &ks).is_err() {
                    return self.kind_err(loc, "Kind mismatch in a kind signature".into());
                }
                Ok(kt)
            }
            Type::Lit(l, _) => Ok(match l {
                Lit::Int(_) => Kind::Con("GHC.Num.Integer.Natural".into()),
                Lit::Str(_) => Kind::Con("GHC.Types.Symbol".into()),
                Lit::Char(_) => Kind::Con("GHC.Types.Char".into()),
                _ => self.kinds.fresh(),
            }),
            Type::Wild(_) | Type::Splice(..) | Type::OpChain(..) => Ok(self.kinds.fresh()),
        }
    }

    fn check_is_type_kind(&mut self, t: &Type, k: &Kind, loc: Loc) -> TR<()> {
        if self.kinds.is_type_kind(k) {
            return Ok(());
        }
        // A still-unknown kind only has to be *some* `TYPE r` (e.g. an unlifted `a` in
        // `a -> State# s -> ...`); `r` defaults to `LiftedRep` if nothing else fixes it.
        if matches!(self.kinds.prune(k), Kind::Meta(_)) {
            let r = self.kinds.fresh();
            let type_r = Kind::App(Rc::new(Kind::Con("GHC.Prim.TYPE".into())), Rc::new(r));
            if self.kinds.unify(k, &type_r).is_ok() {
                return Ok(());
            }
        }
        if self.kinds.unify(k, &Kind::Star).is_err() {
            let shown = show(&self.kinds.zonk(k));
            let head = type_head_name(t);
            let msg = if shown.contains("->") {
                format!("Expected a type, but ‘{head}’ has kind ‘{shown}’\n‘{head}’ needs more type arguments here.")
            } else {
                format!("Expected a type, but ‘{head}’ has kind ‘{shown}’")
            };
            let type_loc = t.loc();
            return self.kind_err(if type_loc.line == 0 { loc } else { type_loc }, msg);
        }
        Ok(())
    }

    fn expect_type(&mut self, t: &Type, vars: &mut TyVars, kvars: &mut TyVars, local_cons: &LocalCons<'_>, loc: Loc) -> TR<()> {
        let k = self.kind_of(t, vars, kvars, local_cons, loc)?;
        self.check_is_type_kind(t, &k, loc)
    }

    fn expect_constraint(&mut self, c: &Type, vars: &mut TyVars, kvars: &mut TyVars, local_cons: &LocalCons<'_>, loc: Loc) -> TR<()> {
        if let Type::Tuple(ts, _) = c {
            for x in ts {
                self.expect_constraint(x, vars, kvars, local_cons, loc)?;
            }
            return Ok(());
        }
        if matches!(c, Type::Con(q, _) if global_tycon_name(q) == "Builtin.()") {
            return Ok(());
        }
        let k = self.kind_of(c, vars, kvars, local_cons, loc)?;
        if self.kinds.is_constraint_kind(&k) {
            return Ok(());
        }
        // Unify meta constraint variables (e.g. `data Dict c where Dict :: c => Dict c`) with
        // `Constraint`, while tolerating `Star` from legacy/unannotated open type families.
        if matches!(self.kinds.prune(&k), Kind::Meta(_)) {
            let _ = self.kinds.unify(&k, &Kind::Con("GHC.Types.Constraint".into()));
        }
        Ok(())
    }

    /// Converts a kind annotation in an existing `kvars` scope (not at top-level signature).
    pub(super) fn kind_from_type_in_scope(&mut self, t: &Type, kvars: &mut HashMap<String, Kind>) -> Kind {
        let mut bound = Vec::new();
        let mut order = Vec::new();
        self.kind_from_type_full(t, kvars, &mut bound, false, &mut order)
    }

    /// Converts a kind written in a signature or annotation into a `Kind`.
    ///
    /// - `top_level`: top-level `forall k1 .. kn.` binds `kvars` and records their metas in
    ///   `explicit_order`; nested `forall`s under arrows become `Kind::Forall` / `Kind::Bound`.
    /// - Type synonyms (`Type`, `LiftedRep`, `Nat`, `UnliftedType`, user kind synonyms) are
    ///   expanded through `self.env.synonyms`.
    fn kind_from_type_full(
        &mut self,
        t: &Type,
        kvars: &mut HashMap<String, Kind>,
        bound: &mut Vec<(String, u32)>,
        top_level: bool,
        explicit_order: &mut Vec<u32>,
    ) -> Kind {
        match t {
            Type::Forall { binders, body, visible: true, .. } => {
                let mut arg_kinds = Vec::with_capacity(binders.len());
                for b in binders {
                    let arg_k = match &b.kind {
                        Some(k) => self.kind_from_type_full(k, kvars, bound, false, explicit_order),
                        None => self.kinds.fresh(),
                    };
                    arg_kinds.push(arg_k);
                }
                let body_k = self.kind_from_type_full(body, kvars, bound, false, explicit_order);
                arg_kinds.into_iter().rev().fold(body_k, |acc, ka| arr(ka, acc))
            }
            Type::Forall { binders, body, .. } => {
                if top_level {
                    for b in binders {
                        let k = match kvars.get(&b.name) {
                            Some(existing) => existing.clone(),
                            None => {
                                let m = self.kinds.fresh();
                                kvars.insert(b.name.clone(), m.clone());
                                if let Kind::Meta(id) = m {
                                    self.kinds.user_metas.push(id);
                                }
                                m
                            }
                        };
                        if let Kind::Meta(id) = k {
                            if !explicit_order.contains(&id) {
                                explicit_order.push(id);
                            }
                        }
                    }
                    self.kind_from_type_full(body, kvars, bound, true, explicit_order)
                } else {
                    let mut ids = Vec::with_capacity(binders.len());
                    let mark = bound.len();
                    for b in binders {
                        let id = self.kinds.fresh_bound();
                        ids.push(id);
                        bound.push((b.name.clone(), id));
                    }
                    let inner = self.kind_from_type_full(body, kvars, bound, false, explicit_order);
                    bound.truncate(mark);
                    Kind::Forall(ids, Rc::new(inner))
                }
            }
            Type::Fun(a, b) | Type::MultFun(_, a, b) => {
                let ka = self.kind_from_type_full(a, kvars, bound, false, explicit_order);
                let kb = self.kind_from_type_full(b, kvars, bound, false, explicit_order);
                arr(ka, kb)
            }
            Type::Var(n, _) => {
                if let Some((_, id)) = bound.iter().rev().find(|(name, _)| name == n) {
                    return Kind::Bound(*id);
                }
                if let Some(k) = kvars.get(n) {
                    return k.clone();
                }
                let k = self.kinds.fresh();
                kvars.insert(n.clone(), k.clone());
                if let Kind::Meta(id) = k {
                    self.kinds.user_metas.push(id);
                }
                k
            }
            Type::Con(q, _) => {
                let name = global_tycon_name(q);
                if let Some(syn) = self.env.synonyms.get(&name).cloned() {
                    if syn.nparams == 0 {
                        let mut gen_args = Vec::new();
                        return self.kind_from_ty(&syn.rhs, &mut gen_args);
                    }
                }
                canonical_kind_con(&name)
            }
            Type::App(..) => {
                let mut args = Vec::new();
                let mut head = t;
                while let Type::App(f, a) = head {
                    args.push(a.as_ref());
                    head = f;
                }
                args.reverse();
                let arg_kinds: Vec<Kind> = args
                    .into_iter()
                    .map(|a| self.kind_from_type_full(a, kvars, bound, false, explicit_order))
                    .collect();
                if let Type::Con(q, _) = head {
                    let name = global_tycon_name(q);
                    if let Some(syn) = self.env.synonyms.get(&name).cloned() {
                        let n = syn.nparams as usize;
                        if arg_kinds.len() >= n {
                            let mut gen_args = arg_kinds[..n].to_vec();
                            let base = self.kind_from_ty(&syn.rhs, &mut gen_args);
                            return arg_kinds[n..].iter().cloned().fold(base, kapp);
                        }
                    }
                }
                let hk = self.kind_from_type_full(head, kvars, bound, false, explicit_order);
                arg_kinds.into_iter().fold(hk, kapp)
            }
            Type::List(e, _) => {
                let ke = self.kind_from_type_full(e, kvars, bound, false, explicit_order);
                kapp(Kind::Con(LIST.into()), ke)
            }
            Type::Tuple(ts, _) => {
                if ts.is_empty() {
                    Kind::Con("Builtin.()".into())
                } else {
                    let elems: Vec<Kind> = ts
                        .iter()
                        .map(|x| self.kind_from_type_full(x, kvars, bound, false, explicit_order))
                        .collect();
                    elems.into_iter().fold(Kind::Con(Ty::tuple_con(ts.len())), kapp)
                }
            }
            Type::Sig(inner, _) => self.kind_from_type_full(inner, kvars, bound, top_level, explicit_order),
            Type::Qual(_, body) => self.kind_from_type_full(body, kvars, bound, false, explicit_order),
            Type::Lit(l, _) => Kind::Con(lit_kind_con(l)),
            Type::Wild(_) | Type::Splice(..) | Type::OpChain(..) => self.kinds.fresh(),
        }
    }

    /// Whether `k` is headed by a type family (whose kind reduction is not evaluated during
    /// kind checking, so concrete kind equality/arity checks should not reject it).
    fn is_family_kind(&self, k: &Kind) -> bool {
        let k = self.kinds.normalize_head(k);
        match split_apps(&k).0 {
            Kind::Con(name) => self.env.families.contains_key(name),
            _ => false,
        }
    }

    /// Infers kinds for all type constructors, synonyms, classes, and type/data families
    /// declared in a module in dependency SCC order (generalising each SCC before checking
    /// dependent declarations), then checks top-level value signatures.
    pub fn check_kinds(&mut self, decls: &[Decl]) -> TR<()> {
        // Pass 0: collect standalone kind signatures and local data constructors.
        let mut sigs: HashMap<String, &Type> = HashMap::new();
        let mut local_cons: LocalCons<'_> = HashMap::new();
        let mut type_decl_indices: Vec<usize> = Vec::new();
        let mut name_to_node: HashMap<String, usize> = HashMap::new();
        let mut data_rep_eqs: HashMap<String, (&QName, &TypeEquation, Option<&InstDecl>)> = HashMap::new();
        for (idx, d) in decls.iter().enumerate() {
            match d {
                Decl::KindSig { name, kind, .. } => {
                    sigs.insert(name.clone(), kind);
                }
                Decl::Data(dd) => {
                    let node = type_decl_indices.len();
                    type_decl_indices.push(idx);
                    name_to_node.insert(dd.name.clone(), node);
                    for c in &dd.cons {
                        local_cons.insert(format!("{}.{}", self.module, c.name), (dd, c));
                        name_to_node.insert(format!("'{}", c.name), node);
                        if dd.type_data {
                            name_to_node.insert(c.name.clone(), node);
                        }
                    }
                }
                Decl::TypeSyn { name, .. } | Decl::TypeFamily { name, .. } => {
                    let node = type_decl_indices.len();
                    type_decl_indices.push(idx);
                    name_to_node.insert(name.clone(), node);
                }
                Decl::Class(cd) => {
                    let node = type_decl_indices.len();
                    type_decl_indices.push(idx);
                    name_to_node.insert(cd.name.clone(), node);
                    for sub in &cd.decls {
                        if let Decl::TypeFamily { name, .. } = sub {
                            name_to_node.insert(name.clone(), node);
                        }
                    }
                }
                Decl::TypeInstance { name, equation, .. } => {
                    if let Some(rep) = data_rep_head(&equation.rhs, &self.module) {
                        data_rep_eqs.insert(rep.to_string(), (name, equation, None));
                    }
                }
                Decl::Instance(id) => {
                    for sub in &id.decls {
                        if let Decl::TypeInstance { name, equation, .. } = sub {
                            if let Some(rep) = data_rep_head(&equation.rhs, &self.module) {
                                data_rep_eqs.insert(rep.to_string(), (name, equation, Some(id)));
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        // Build dependency graph among this module's type-level declarations and compute
        // Tarjan SCCs in dependency-first topological order.
        let mut edges: Vec<Vec<usize>> = vec![Vec::new(); type_decl_indices.len()];
        for (node, &decl_idx) in type_decl_indices.iter().enumerate() {
            let mut deps = Vec::new();
            collect_decl_type_deps(&decls[decl_idx], &self.module, &sigs, &name_to_node, &mut deps);
            if let Decl::Data(dd) = &decls[decl_idx] {
                if let Some((fam, eq, opt_inst)) = data_rep_eqs.get(&dd.name) {
                    let fam_ty = Type::Con((*fam).clone(), eq.loc);
                    collect_type_deps(&fam_ty, &self.module, &name_to_node, &mut deps);
                    for arg in &eq.args {
                        collect_type_deps(arg, &self.module, &name_to_node, &mut deps);
                    }
                    if let Some(id) = opt_inst {
                        for tv in &id.binders {
                            if let Some(k) = &tv.kind {
                                collect_type_deps(k, &self.module, &name_to_node, &mut deps);
                            }
                        }
                        for c in &id.context {
                            collect_type_deps(c, &self.module, &name_to_node, &mut deps);
                        }
                        collect_type_deps(&id.head, &self.module, &name_to_node, &mut deps);
                    }
                }
            }
            deps.sort_unstable();
            deps.dedup();
            edges[node] = deps;
        }
        let sccs = tarjan_scc(&edges);

        // Process each SCC: Pass 1 (register initial kinds) -> Pass 2 (check bodies/equations)
        // -> Pass 3 (generalise/default this SCC's kinds before dependent SCCs use them).
        for scc in sccs {
            let mut pending_data: Vec<PendingData<'_>> = Vec::new();
            let mut pending_syns: Vec<PendingSyn<'_>> = Vec::new();
            let mut pending_classes: Vec<PendingClass<'_>> = Vec::new();
            let mut pending_families: Vec<PendingFamily<'_>> = Vec::new();
            // (full_name, explicit_order) for declarations that still need generalisation/defaulting.
            let mut to_generalise: Vec<(String, Vec<u32>)> = Vec::new();

            for node in scc {
                let d = &decls[type_decl_indices[node]];
                match d {
                    Decl::Data(dd) => {
                        let full = format!("{}.{}", self.module, dd.name);
                        if is_wired_in_kind(&full) {
                            continue;
                        }
                        let mut vars: TyVars = HashMap::new();
                        let mut kvars: TyVars = HashMap::new();
                        let mut explicit_order: Vec<u32> = Vec::new();
                        let mut bound = Vec::new();
                        if let Some(sig) = sigs.get(&dd.name) {
                            let sig_kind = self.kind_from_type_full(sig, &mut kvars, &mut bound, true, &mut explicit_order);
                            let general = self.kinds.generalise_with_order(&sig_kind, &explicit_order);
                            self.kinds.tycons.insert(full, general);
                            let mut rest = Some(sig_kind);
                            let mut arity_err = false;
                            for tv in &dd.tyvars {
                                let from_sig = match rest.take().map(|rk| self.kinds.instantiate_forall(&rk)) {
                                    Some(Kind::Arr(a, r)) => {
                                        rest = Some((*r).clone());
                                        Some((*a).clone())
                                    }
                                    Some(other) => {
                                        let is_open_meta = matches!(other, Kind::Meta(m) if !self.kinds.user_metas.contains(&m));
                                        if !is_open_meta && !self.is_family_kind(&other) {
                                            arity_err = true;
                                        }
                                        None
                                    }
                                    None => {
                                        arity_err = true;
                                        None
                                    }
                                };
                                let k = match (&tv.kind, from_sig) {
                                    (Some(tk), Some(sk)) => {
                                        let ak = self.kind_from_type_in_scope(tk, &mut kvars);
                                        if !self.is_family_kind(&ak)
                                            && !self.is_family_kind(&sk)
                                            && self.kinds.unify(&ak, &sk).is_err()
                                        {
                                            let expected = show(&self.kinds.zonk(&sk));
                                            let actual = show(&self.kinds.zonk(&ak));
                                            self.record_error(TcError {
                                                loc: dd.loc,
                                                msg: format!(
                                                    "Kind mismatch in the data type declaration for ‘{}’: expected ‘{expected}’, got ‘{actual}’",
                                                    dd.name
                                                ),
                                            });
                                        }
                                        ak
                                    }
                                    (Some(tk), None) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    (None, Some(k)) => k,
                                    (None, None) => self.kinds.fresh(),
                                };
                                vars.insert(tv.name.clone(), k);
                            }
                            if arity_err {
                                self.record_error(TcError {
                                    loc: dd.loc,
                                    msg: format!(
                                        "Too many type parameters in the data type declaration for ‘{}’",
                                        dd.name
                                    ),
                                });
                            } else if let Some(rem) = rest {
                                let rem = self.kinds.instantiate_forall(&rem);
                                // H98 constructors bind all type parameters in the header, so the
                                // remaining kind after peeling `dd.tyvars` must already be a type kind.
                                // GADT and empty data declarations may leave trailing index arguments
                                // in the signature, so peel remaining arrows to check the final result.
                                let has_h98_cons = dd.cons.iter().any(|c| c.gadt_result.is_none());
                                let check_k = if has_h98_cons {
                                    rem
                                } else {
                                    let mut cur = rem;
                                    loop {
                                        match self.kinds.instantiate_forall(&cur) {
                                            Kind::Arr(_, r) => cur = (*r).clone(),
                                            other => break other,
                                        }
                                    }
                                };
                                let is_open_meta = matches!(check_k, Kind::Meta(m) if !self.kinds.user_metas.contains(&m));
                                if !self.kinds.is_type_kind(&check_k)
                                    && !is_open_meta
                                    && !self.is_family_kind(&check_k)
                                {
                                    let shown = show(&self.kinds.zonk(&check_k));
                                    self.record_error(TcError {
                                        loc: dd.loc,
                                        msg: format!(
                                            "Expected a type, but found something with kind ‘{shown}’ in the data type declaration for ‘{}’",
                                            dd.name
                                        ),
                                    });
                                }
                            }
                            pending_data.push(PendingData { dd, vars, kvars, has_sig: true, rep_res_k: None });
                        } else {
                            let (res_k, rep_res_k) = if let Some(ksig) = &dd.kind_sig {
                                let (binders, _arrows, ret) = split_type_arrows(ksig);
                                for b in binders {
                                    let m = self.kinds.fresh();
                                    kvars.insert(b.name.clone(), m.clone());
                                    if let Kind::Meta(id) = m {
                                        explicit_order.push(id);
                                    }
                                }
                                (self.kind_from_type_in_scope(ret, &mut kvars), None)
                            } else if data_rep_eqs.contains_key(&dd.name) {
                                let m = self.kinds.fresh();
                                (m.clone(), Some(m))
                            } else {
                                (Kind::Star, None)
                            };
                            let mut params = Vec::with_capacity(dd.tyvars.len());
                            for tv in &dd.tyvars {
                                let k = match &tv.kind {
                                    Some(tk) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    None => self.kinds.fresh(),
                                };
                                vars.insert(tv.name.clone(), k.clone());
                                params.push(k);
                            }
                            let kind = params.into_iter().rev().fold(res_k, |acc, p| arr(p, acc));
                            let has_cusk = self.poly_kinds
                                && !data_rep_eqs.contains_key(&dd.name)
                                && dd.tyvars.iter().all(|tv| tv.kind.is_some())
                                && (dd.kind_sig.is_some() || (self.cusks && !dd.tyvars.is_empty()));
                            if has_cusk {
                                let general = self.kinds.generalise_with_order(&kind, &explicit_order);
                                self.kinds.tycons.insert(full, general);
                                pending_data.push(PendingData { dd, vars, kvars, has_sig: true, rep_res_k });
                            } else {
                                self.kinds.tycons.insert(full.clone(), kind);
                                to_generalise.push((full, explicit_order));
                                pending_data.push(PendingData { dd, vars, kvars, has_sig: false, rep_res_k });
                            }
                        }
                    }
                    Decl::TypeSyn { name, tyvars, rhs, loc, .. } => {
                        let full = format!("{}.{name}", self.module);
                        if is_wired_in_kind(&full) {
                            continue;
                        }
                        let mut vars: TyVars = HashMap::new();
                        let mut kvars: TyVars = HashMap::new();
                        let mut explicit_order: Vec<u32> = Vec::new();
                        let mut bound = Vec::new();
                        if let Some(sig) = sigs.get(name) {
                            let sig_kind = self.kind_from_type_full(sig, &mut kvars, &mut bound, true, &mut explicit_order);
                            let general = self.kinds.generalise_with_order(&sig_kind, &explicit_order);
                            self.kinds.tycons.insert(full, general);
                            let mut rest = Some(sig_kind);
                            let mut arity_err = false;
                            for tv in tyvars {
                                let from_sig = match rest.take().map(|rk| self.kinds.instantiate_forall(&rk)) {
                                    Some(Kind::Arr(a, r)) => {
                                        rest = Some((*r).clone());
                                        Some((*a).clone())
                                    }
                                    Some(other) => {
                                        let is_open_meta = matches!(other, Kind::Meta(m) if !self.kinds.user_metas.contains(&m));
                                        if !is_open_meta && !self.is_family_kind(&other) {
                                            arity_err = true;
                                        }
                                        None
                                    }
                                    None => {
                                        arity_err = true;
                                        None
                                    }
                                };
                                let k = match (&tv.kind, from_sig) {
                                    (Some(tk), Some(sk)) => {
                                        let ak = self.kind_from_type_in_scope(tk, &mut kvars);
                                        if !self.is_family_kind(&ak)
                                            && !self.is_family_kind(&sk)
                                            && self.kinds.unify(&ak, &sk).is_err()
                                        {
                                            let expected = show(&self.kinds.zonk(&sk));
                                            let actual = show(&self.kinds.zonk(&ak));
                                            self.record_error(TcError {
                                                loc: *loc,
                                                msg: format!(
                                                    "Kind mismatch in the type synonym declaration for ‘{name}’: expected ‘{expected}’, got ‘{actual}’"
                                                ),
                                            });
                                        }
                                        ak
                                    }
                                    (Some(tk), None) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    (None, Some(k)) => k,
                                    (None, None) => self.kinds.fresh(),
                                };
                                vars.insert(tv.name.clone(), k);
                            }
                            if arity_err {
                                self.record_error(TcError {
                                    loc: *loc,
                                    msg: format!(
                                        "Too many type parameters in the type synonym declaration for ‘{name}’"
                                    ),
                                });
                            }
                            let res_k = rest.unwrap_or_else(|| self.kinds.fresh());
                            pending_syns.push(PendingSyn {
                                rhs,
                                loc: *loc,
                                vars,
                                kvars,
                                res_k,
                                has_sig: !arity_err,
                            });
                        } else {
                            let mut params = Vec::with_capacity(tyvars.len());
                            for tv in tyvars {
                                let k = match &tv.kind {
                                    Some(tk) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    None => self.kinds.fresh(),
                                };
                                vars.insert(tv.name.clone(), k.clone());
                                params.push(k);
                            }
                            let res_k = self.kinds.fresh();
                            let kind = params.into_iter().rev().fold(res_k.clone(), |acc, p| arr(p, acc));
                            self.kinds.tycons.insert(full.clone(), kind);
                            to_generalise.push((full, explicit_order));
                            pending_syns.push(PendingSyn { rhs, loc: *loc, vars, kvars, res_k, has_sig: false });
                        }
                    }
                    Decl::Class(cd) => {
                        let full = format!("{}.{}", self.module, cd.name);
                        let mut vars: TyVars = HashMap::new();
                        let mut kvars: TyVars = HashMap::new();
                        let mut explicit_order: Vec<u32> = Vec::new();
                        let mut bound = Vec::new();
                        if !is_wired_in_kind(&full) {
                            if let Some(sig) = sigs.get(&cd.name) {
                                let sig_kind = self.kind_from_type_full(sig, &mut kvars, &mut bound, true, &mut explicit_order);
                                let general = self.kinds.generalise_with_order(&sig_kind, &explicit_order);
                                self.kinds.tycons.insert(full, general);
                                let mut rest = Some(sig_kind);
                                let mut arity_err = false;
                                for tv in &cd.tyvars {
                                    let from_sig = match rest.take().map(|rk| self.kinds.instantiate_forall(&rk)) {
                                        Some(Kind::Arr(a, r)) => {
                                            rest = Some((*r).clone());
                                            Some((*a).clone())
                                        }
                                        Some(other) => {
                                            let is_open_meta = matches!(other, Kind::Meta(m) if !self.kinds.user_metas.contains(&m));
                                            if !is_open_meta && !self.is_family_kind(&other) {
                                                arity_err = true;
                                            }
                                            None
                                        }
                                        None => {
                                            arity_err = true;
                                            None
                                        }
                                    };
                                    let k = match (&tv.kind, from_sig) {
                                        (Some(tk), Some(sk)) => {
                                            let ak = self.kind_from_type_in_scope(tk, &mut kvars);
                                            if !self.is_family_kind(&ak)
                                                && !self.is_family_kind(&sk)
                                                && self.kinds.unify(&ak, &sk).is_err()
                                            {
                                                let expected = show(&self.kinds.zonk(&sk));
                                                let actual = show(&self.kinds.zonk(&ak));
                                                self.record_error(TcError {
                                                    loc: cd.loc,
                                                    msg: format!(
                                                        "Kind mismatch in the class declaration for ‘{}’: expected ‘{expected}’, got ‘{actual}’",
                                                        cd.name
                                                    ),
                                                });
                                            }
                                            ak
                                        }
                                        (Some(tk), None) => self.kind_from_type_in_scope(tk, &mut kvars),
                                        (None, Some(k)) => k,
                                        (None, None) => self.kinds.fresh(),
                                    };
                                    vars.insert(tv.name.clone(), k);
                                }
                                if arity_err {
                                    self.record_error(TcError {
                                        loc: cd.loc,
                                        msg: format!(
                                            "Too many type parameters in the class declaration for ‘{}’",
                                            cd.name
                                        ),
                                    });
                                } else if let Some(rem) = rest {
                                    let rem = self.kinds.instantiate_forall(&rem);
                                    let is_open_meta = matches!(rem, Kind::Meta(m) if !self.kinds.user_metas.contains(&m));
                                    if !self.kinds.is_constraint_kind(&rem)
                                        && !is_open_meta
                                        && !self.is_family_kind(&rem)
                                    {
                                        let shown = show(&self.kinds.zonk(&rem));
                                        self.record_error(TcError {
                                            loc: cd.loc,
                                            msg: format!(
                                                "Expected a constraint, but found something with kind ‘{shown}’ in the class declaration for ‘{}’",
                                                cd.name
                                            ),
                                        });
                                    }
                                }
                            } else {
                                let mut params = Vec::with_capacity(cd.tyvars.len());
                                for tv in &cd.tyvars {
                                    let k = match &tv.kind {
                                        Some(tk) => self.kind_from_type_in_scope(tk, &mut kvars),
                                        None => self.kinds.fresh(),
                                    };
                                    vars.insert(tv.name.clone(), k.clone());
                                    params.push(k);
                                }
                                let kind = params
                                    .into_iter()
                                    .rev()
                                    .fold(Kind::Con("GHC.Types.Constraint".into()), |acc, p| arr(p, acc));
                                self.kinds.tycons.insert(full.clone(), kind);
                                to_generalise.push((full, explicit_order));
                            }
                        } else {
                            for tv in &cd.tyvars {
                                let k = match &tv.kind {
                                    Some(tk) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    None => self.kinds.fresh(),
                                };
                                vars.insert(tv.name.clone(), k);
                            }
                        }
                        // Associated type families inside the class share the class parameters' kinds.
                        for sub in &cd.decls {
                            if let Decl::TypeFamily { name, params, result_kind, equations, .. } = sub {
                                let ffull = format!("{}.{name}", self.module);
                                if is_wired_in_kind(&ffull) {
                                    continue;
                                }
                                let mut fkvars = kvars.clone();
                                let mut forder = Vec::new();
                                let mut fbound = Vec::new();
                                if let Some(sig) = sigs.get(name) {
                                    let sk = self.kind_from_type_full(sig, &mut fkvars, &mut fbound, true, &mut forder);
                                    let general = self.kinds.generalise_with_order(&sk, &forder);
                                    self.kinds.tycons.insert(ffull, general);
                                } else {
                                    let mut pks = Vec::with_capacity(params.len());
                                    for p in params {
                                        let pk = match &p.kind {
                                            Some(tk) => self.kind_from_type_in_scope(tk, &mut fkvars),
                                            None => match vars.get(&p.name) {
                                                Some(ck) => ck.clone(),
                                                None => Kind::Star,
                                            },
                                        };
                                        pks.push(pk);
                                    }
                                    let rk = match result_kind {
                                        Some(rk) => self.kind_from_type_in_scope(rk, &mut fkvars),
                                        None => Kind::Star,
                                    };
                                    let fkind = pks.into_iter().rev().fold(rk, |acc, p| arr(p, acc));
                                    self.kinds.tycons.insert(ffull.clone(), fkind);
                                    to_generalise.push((ffull.clone(), forder));
                                    if let Some(eqs) = equations {
                                        pending_families.push(PendingFamily { full: ffull, equations: eqs, has_sig: false });
                                    }
                                }
                            }
                        }
                        pending_classes.push(PendingClass { cd, vars, kvars });
                    }
                    Decl::TypeFamily { name, params, result_kind, equations, .. } => {
                        let full = format!("{}.{name}", self.module);
                        if is_wired_in_kind(&full) {
                            continue;
                        }
                        let mut kvars: TyVars = HashMap::new();
                        let mut explicit_order: Vec<u32> = Vec::new();
                        let mut bound = Vec::new();
                        if let Some(sig) = sigs.get(name) {
                            let sig_kind = self.kind_from_type_full(sig, &mut kvars, &mut bound, true, &mut explicit_order);
                            let general = self.kinds.generalise_with_order(&sig_kind, &explicit_order);
                            self.kinds.tycons.insert(full.clone(), general);
                            if let Some(eqs) = equations {
                                pending_families.push(PendingFamily { full, equations: eqs, has_sig: true });
                            }
                        } else {
                            let closed = equations.is_some();
                            let mut pks = Vec::with_capacity(params.len());
                            for p in params {
                                let pk = match &p.kind {
                                    Some(tk) => self.kind_from_type_in_scope(tk, &mut kvars),
                                    // GHC rule: open type/data families default unannotated params & result to `*`;
                                    // closed type families infer them from their equations.
                                    None if closed => self.kinds.fresh(),
                                    None => Kind::Star,
                                };
                                pks.push(pk);
                            }
                            let rk = match result_kind {
                                Some(rk) => self.kind_from_type_in_scope(rk, &mut kvars),
                                None if closed => self.kinds.fresh(),
                                None => Kind::Star,
                            };
                            let fkind = pks.into_iter().rev().fold(rk, |acc, p| arr(p, acc));
                            // Open type/data families have no equations here, and closed families whose
                            // header annotates every parameter and result kind have a complete kind
                            // (CUSK), enabling polymorphic kind recursion (e.g. `Defined (f _) = Defined f`).
                            let has_cusk = !closed
                                || (params.iter().all(|p| p.kind.is_some()) && result_kind.is_some());
                            if has_cusk {
                                let final_kind = if self.poly_kinds {
                                    self.kinds.generalise_with_order(&fkind, &explicit_order)
                                } else {
                                    self.kinds.resolve(&fkind)
                                };
                                self.kinds.tycons.insert(full.clone(), final_kind);
                                if let Some(eqs) = equations {
                                    pending_families.push(PendingFamily { full, equations: eqs, has_sig: true });
                                }
                            } else {
                                self.kinds.tycons.insert(full.clone(), fkind);
                                to_generalise.push((full.clone(), explicit_order));
                                if let Some(eqs) = equations {
                                    pending_families.push(PendingFamily { full, equations: eqs, has_sig: false });
                                }
                            }
                        }
                    }
                    _ => {}
                }
            }

            // Pass 2: check bodies of Data, TypeSyn, Class, and closed TypeFamily declarations in this SCC.
            for mut pd in pending_data {
                // Data family representation types (`R:...`) inherit parameter and result kinds
                // from their family equation (`F args = R:... vars`) and enclosing class instance
                // header/context; otherwise phantom parameters default to `Type` under NoPolyKinds.
                if let Some((fam, eq, opt_inst)) = data_rep_eqs.get(&pd.dd.name) {
                    let fam_ty = Type::Con((*fam).clone(), eq.loc);
                    if let Ok(mut fk) = self.kind_of(&fam_ty, &mut pd.vars, &mut pd.kvars, &local_cons, eq.loc) {
                        let mut args_ok = true;
                        for arg in &eq.args {
                            match self.kind_of(arg, &mut pd.vars, &mut pd.kvars, &local_cons, eq.loc) {
                                Ok(ka) => {
                                    fk = self.kinds.instantiate_forall(&fk);
                                    let rest = self.kinds.fresh();
                                    let fk_before = self.kinds.prune(&fk);
                                    let ka_before = self.kinds.prune(&ka);
                                    if !self.is_family_kind(&fk_before) && !self.is_family_kind(&ka_before) {
                                        if self.kinds.unify(&fk, &arr(ka.clone(), rest.clone())).is_err() {
                                            let msg = match self.kinds.prune(&fk_before) {
                                                Kind::Arr(want_arg, _) => format!(
                                                    "Expected kind ‘{}’, but ‘{}’ has kind ‘{}’",
                                                    show(&self.kinds.zonk(&want_arg)),
                                                    type_head_name(arg),
                                                    show(&self.kinds.zonk(&ka)),
                                                ),
                                                _ => format!(
                                                    "Kind mismatch in data family instance for ‘{}’: ‘{}’ has kind ‘{}’, cannot apply to ‘{}’ of kind ‘{}’",
                                                    fam.name,
                                                    fam.name,
                                                    show(&self.kinds.zonk(&fk_before)),
                                                    type_head_name(arg),
                                                    show(&self.kinds.zonk(&ka)),
                                                ),
                                            };
                                            self.record_error(TcError { loc: arg.loc(), msg });
                                            args_ok = false;
                                            break;
                                        }
                                    } else {
                                        let _ = self.kinds.unify(&fk, &arr(ka, rest.clone()));
                                    }
                                    fk = rest;
                                }
                                Err(err) => {
                                    self.record_error(err);
                                    args_ok = false;
                                    break;
                                }
                            }
                        }
                        if args_ok {
                            if let Ok(krhs) = self.kind_of(&eq.rhs, &mut pd.vars, &mut pd.kvars, &local_cons, eq.loc) {
                                let lhs = self.kinds.instantiate_forall(&krhs);
                                let rhs = self.kinds.instantiate_forall(&fk);
                                if pd.dd.kind_sig.is_some()
                                    && !self.is_family_kind(&lhs)
                                    && !self.is_family_kind(&rhs)
                                    && self.kinds.unify(&lhs, &rhs).is_err()
                                {
                                    self.record_error(TcError {
                                        loc: eq.loc,
                                        msg: format!(
                                            "Kind mismatch in data family instance for ‘{}’: expected ‘{}’, got ‘{}’",
                                            fam.name,
                                            show(&self.kinds.zonk(&rhs)),
                                            show(&self.kinds.zonk(&lhs)),
                                        ),
                                    });
                                } else {
                                    let _ = self.kinds.unify(&lhs, &rhs);
                                }
                            }
                        }
                    }
                    if let Some(id) = opt_inst {
                        let mut ivars = pd.vars.clone();
                        let mut ikvars = pd.kvars.clone();
                        for tv in &id.binders {
                            if let Some(tk) = &tv.kind {
                                let ak = self.kind_from_type_in_scope(tk, &mut ikvars);
                                if let Some(prev) = ivars.get(&tv.name).cloned() {
                                    let _ = self.kinds.unify(&prev, &ak);
                                } else {
                                    ivars.insert(tv.name.clone(), ak);
                                }
                            }
                        }
                        let _ = self.expect_constraint(&id.head, &mut ivars, &mut ikvars, &local_cons, id.loc);
                        for ctx in &id.context {
                            let _ = self.expect_constraint(ctx, &mut ivars, &mut ikvars, &local_cons, id.loc);
                        }
                    }
                    if let Some(ref rk) = pd.rep_res_k {
                        if matches!(self.kinds.zonk(rk), Kind::Meta(_)) {
                            let _ = self.kinds.unify(rk, &Kind::Star);
                        }
                    }
                }
                for ctx in &pd.dd.context {
                    if let Err(err) = self.expect_constraint(ctx, &mut pd.vars, &mut pd.kvars, &local_cons, pd.dd.loc) {
                        self.record_error(err);
                    }
                }
                let res = if pd.has_sig {
                    // For a datatype with a standalone/complete kind signature, constructors see
                    // fresh copies of header parameters if H98; GADT constructors bind their own.
                    let mut h98_vars = pd.vars.clone();
                    for tv in &pd.dd.tyvars {
                        h98_vars.entry(tv.name.clone()).or_insert_with(|| self.kinds.fresh());
                    }
                    self.check_data_fields(pd.dd, &mut h98_vars, &mut pd.kvars, &local_cons, true)
                } else {
                    self.check_data_fields(pd.dd, &mut pd.vars, &mut pd.kvars, &local_cons, false)
                };
                if let Err(err) = res {
                    self.record_error(err);
                }
                if pd.dd.type_data {
                    for c in &pd.dd.cons {
                        let full_con = format!("{}.{}", self.module, c.name);
                        if let Some(ck) = self.promoted_con_kind(&full_con, &local_cons) {
                            let general = if self.poly_kinds {
                                self.kinds.generalise(&ck, &mut Vec::new())
                            } else {
                                self.kinds.resolve(&ck)
                            };
                            self.kinds.tycons.insert(full_con, general);
                        }
                    }
                }
            }
            for mut ps in pending_syns {
                if ps.has_sig
                    && self.kinds.is_constraint_kind(&ps.res_k)
                    && (matches!(ps.rhs, Type::Tuple(..))
                        || matches!(ps.rhs, Type::Con(q, _) if global_tycon_name(q) == "Builtin.()"))
                {
                    if let Err(err) = self.expect_constraint(ps.rhs, &mut ps.vars, &mut ps.kvars, &local_cons, ps.loc) {
                        self.record_error(err);
                    }
                    continue;
                }
                match self.kind_of(ps.rhs, &mut ps.vars, &mut ps.kvars, &local_cons, ps.loc) {
                    Ok(kr) => {
                        if !ps.has_sig {
                            let _ = self.kinds.unify(&kr, &ps.res_k);
                        } else {
                            let lhs = self.kinds.instantiate_forall(&kr);
                            let rhs = self.kinds.instantiate_forall(&ps.res_k);
                            if !self.is_family_kind(&lhs)
                                && !self.is_family_kind(&rhs)
                                && self.kinds.unify(&lhs, &rhs).is_err()
                            {
                                let expected = show(&self.kinds.zonk(&rhs));
                                let actual = show(&self.kinds.zonk(&lhs));
                                self.record_error(TcError {
                                    loc: ps.loc,
                                    msg: format!(
                                        "Kind mismatch in type synonym declaration: expected ‘{expected}’, got ‘{actual}’"
                                    ),
                                });
                            }
                        }
                    }
                    Err(err) => self.record_error(err),
                }
            }
            for mut pc in pending_classes {
                if let Err(err) = self.check_class_kinds(pc.cd, &mut pc.vars, &mut pc.kvars, &local_cons) {
                    self.record_error(err);
                }
            }
            for pf in pending_families {
                if let Err(err) = self.check_family_equations(&pf.full, pf.equations, pf.has_sig, &local_cons) {
                    self.record_error(err);
                }
            }

            // Pass 3: generalise (PolyKinds) or default to `*` (NoPolyKinds) this SCC's inferred kinds.
            for (name, explicit_order) in to_generalise {
                if let Some(k) = self.kinds.tycons.get(&name).cloned() {
                    let final_kind = if self.poly_kinds {
                        self.kinds.generalise_with_order(&k, &explicit_order)
                    } else {
                        self.kinds.resolve(&k)
                    };
                    self.kinds.tycons.insert(name, final_kind);
                }
            }
        }

        // Pass 3.5: open & associated type family instance equations must match their family's kind.
        // (Data family instances were already checked via `data_rep_eqs` in Pass 2.)
        let open_insts: Vec<(&QName, &TypeEquation, Option<&InstDecl>)> = decls
            .iter()
            .flat_map(|d| match d {
                Decl::TypeInstance { name, equation, .. } => vec![(name, equation, None)],
                Decl::Instance(id) => id
                    .decls
                    .iter()
                    .filter_map(|sub| match sub {
                        Decl::TypeInstance { name, equation, .. } => Some((name, equation, Some(id))),
                        _ => None,
                    })
                    .collect(),
                _ => Vec::new(),
            })
            .collect();
        for (fam, eq, opt_inst) in open_insts {
            if data_rep_head(&eq.rhs, &self.module).is_some() {
                continue;
            }
            let fam_full = global_tycon_name(fam);
            let Some(base_kind) = self.kinds.tycons.get(&fam_full).cloned() else {
                continue;
            };
            let mut evars: TyVars = HashMap::new();
            let mut ekvars: TyVars = HashMap::new();
            if let Some(id) = opt_inst {
                for tv in &id.binders {
                    if let Some(tk) = &tv.kind {
                        let ak = self.kind_from_type_in_scope(tk, &mut ekvars);
                        evars.insert(tv.name.clone(), ak);
                    }
                }
            }
            let mut fk = self.kinds.instantiate(&base_kind, &mut Vec::new());
            let mut args_ok = true;
            for arg in &eq.args {
                match self.kind_of(arg, &mut evars, &mut ekvars, &local_cons, eq.loc) {
                    Ok(ka) => {
                        fk = self.kinds.instantiate_forall(&fk);
                        let rest = self.kinds.fresh();
                        let fk_before = self.kinds.prune(&fk);
                        let ka_before = self.kinds.prune(&ka);
                        if !self.is_family_kind(&fk_before) && !self.is_family_kind(&ka_before) {
                            if self.kinds.unify(&fk, &arr(ka.clone(), rest.clone())).is_err() {
                                let msg = match self.kinds.prune(&fk_before) {
                                    Kind::Arr(want_arg, _) => format!(
                                        "Expected kind ‘{}’, but ‘{}’ has kind ‘{}’",
                                        show(&self.kinds.zonk(&want_arg)),
                                        type_head_name(arg),
                                        show(&self.kinds.zonk(&ka)),
                                    ),
                                    _ => format!(
                                        "Kind mismatch in type family instance for ‘{}’: expected ‘{} -> _’, got ‘{}’",
                                        fam.name,
                                        show(&self.kinds.zonk(&ka)),
                                        show(&self.kinds.zonk(&fk_before)),
                                    ),
                                };
                                self.record_error(TcError { loc: arg.loc(), msg });
                                args_ok = false;
                                break;
                            }
                        } else {
                            let _ = self.kinds.unify(&fk, &arr(ka, rest.clone()));
                        }
                        fk = rest;
                    }
                    Err(err) => {
                        self.record_error(err);
                        args_ok = false;
                        break;
                    }
                }
            }
            if args_ok {
                match self.kind_of(&eq.rhs, &mut evars, &mut ekvars, &local_cons, eq.loc) {
                    Ok(krhs) => {
                        let lhs = self.kinds.instantiate_forall(&krhs);
                        let rhs = self.kinds.instantiate_forall(&fk);
                        if !self.is_family_kind(&lhs)
                            && !self.is_family_kind(&rhs)
                            && self.kinds.unify(&lhs, &rhs).is_err()
                        {
                            self.record_error(TcError {
                                loc: eq.loc,
                                msg: format!(
                                    "Kind mismatch in type family instance for ‘{}’: expected ‘{}’, got ‘{}’",
                                    fam.name,
                                    show(&self.kinds.zonk(&rhs)),
                                    show(&self.kinds.zonk(&lhs)),
                                ),
                            });
                        }
                    }
                    Err(err) => self.record_error(err),
                }
            }
        }

        // Pass 4: top-level value signatures must have a type kind (`Type` or `TYPE r`).
        for d in decls {
            if let Decl::Sig { names, ty, loc } = d {
                let mut vars: TyVars = HashMap::new();
                let mut kvars: TyVars = HashMap::new();
                if let Err(err) = self.expect_type(ty, &mut vars, &mut kvars, &local_cons, *loc) {
                    self.record_error(err);
                    self.bad_sig_names.extend(names.iter().cloned());
                }
            }
        }
        Ok(())
    }

    fn check_data_fields(
        &mut self,
        dd: &DataDecl,
        vars: &mut TyVars,
        kvars: &mut TyVars,
        local_cons: &LocalCons<'_>,
        has_sig: bool,
    ) -> TR<()> {
        for c in &dd.cons {
            // GADT constructors bind their own type variables independently of the data header.
            let mut cvars = if c.gadt_result.is_some() { HashMap::new() } else { vars.clone() };
            let mut ckvars = if c.gadt_result.is_some() { HashMap::new() } else { kvars.clone() };
            for e in &c.exist {
                let k = match &e.kind {
                    Some(tk) => self.kind_from_type_in_scope(tk, &mut ckvars),
                    None => self.kinds.fresh(),
                };
                cvars.insert(e.name.clone(), k);
            }
            for ctx in &c.context {
                self.expect_constraint(ctx, &mut cvars, &mut ckvars, local_cons, c.loc)?;
            }
            match &c.fields {
                ConFields::Positional(fs) => {
                    for f in fs {
                        if let Some(m) = &f.mult {
                            let km = self.kind_of(m, &mut cvars, &mut ckvars, local_cons, c.loc)?;
                            let mult_k = Kind::Con("GHC.Types.Multiplicity".into());
                            if self.kinds.unify(&km, &mult_k).is_err() {
                                let shown = show(&self.kinds.zonk(&km));
                                let head = type_head_name(m);
                                return self.kind_err(
                                    c.loc,
                                    format!("Expected kind ‘Multiplicity’, but ‘{head}’ has kind ‘{shown}’"),
                                );
                            }
                        }
                        self.expect_type(&f.ty, &mut cvars, &mut ckvars, local_cons, c.loc)?;
                    }
                }
                ConFields::Record(groups) => {
                    for (_, f) in groups {
                        if let Some(m) = &f.mult {
                            let km = self.kind_of(m, &mut cvars, &mut ckvars, local_cons, c.loc)?;
                            let mult_k = Kind::Con("GHC.Types.Multiplicity".into());
                            if self.kinds.unify(&km, &mult_k).is_err() {
                                let shown = show(&self.kinds.zonk(&km));
                                let head = type_head_name(m);
                                return self.kind_err(
                                    c.loc,
                                    format!("Expected kind ‘Multiplicity’, but ‘{head}’ has kind ‘{shown}’"),
                                );
                            }
                        }
                        self.expect_type(&f.ty, &mut cvars, &mut ckvars, local_cons, c.loc)?;
                    }
                }
            }
            if let Some(r) = &c.gadt_result {
                self.expect_type(r, &mut cvars, &mut ckvars, local_cons, c.loc)?;
            }
            if dd.newtype && !dd.type_data && (has_sig || dd.kind_sig.is_some()) {
                let single_field = match &c.fields {
                    ConFields::Positional(fs) if fs.len() == 1 => Some(&fs[0].ty),
                    ConFields::Record(groups) if groups.len() == 1 && groups[0].0.len() == 1 => Some(&groups[0].1.ty),
                    _ => None,
                };
                if let Some(f_ty) = single_field {
                    let fk = self.kind_of(f_ty, &mut cvars, &mut ckvars, local_cons, c.loc)?;
                    let res_k = if let Some(r) = &c.gadt_result {
                        Some(self.kind_of(r, &mut cvars, &mut ckvars, local_cons, c.loc)?)
                    } else {
                        let full = format!("{}.{}", self.module, dd.name);
                        self.kinds.tycons.get(&full).cloned().and_then(|mut dk| {
                            dk = self.kinds.instantiate(&dk, &mut Vec::new());
                            for _ in 0..dd.tyvars.len() {
                                dk = self.kinds.instantiate_forall(&dk);
                                match dk {
                                    Kind::Arr(_, r) => dk = (*r).clone(),
                                    _ => return None,
                                }
                            }
                            Some(self.kinds.instantiate_forall(&dk))
                        })
                    };
                    if let Some(res_k) = res_k {
                        let is_erased_unboxed_tuple =
                            (matches!(f_ty, Type::Tuple(..))
                                || matches!(f_ty, Type::Con(q, _) if q.name == "()"))
                                && matches!(
                                    self.kinds.zonk(&res_k),
                                    Kind::App(ref f, ref r)
                                        if matches!(f.as_ref(), Kind::Con(c) if c == "GHC.Prim.TYPE" || c == "GHC.Types.TYPE")
                                            && matches!(r.as_ref(), Kind::App(rf, _) if matches!(rf.as_ref(), Kind::Con(rc) if rc.ends_with("TupleRep")))
                                );
                        if !is_erased_unboxed_tuple
                            && !self.is_family_kind(&fk)
                            && !self.is_family_kind(&res_k)
                            && self.kinds.unify(&fk, &res_k).is_err()
                        {
                            return self.kind_err(
                                c.loc,
                                format!(
                                    "Expected a type of kind ‘{}’, but ‘{}’ has kind ‘{}’",
                                    show(&self.kinds.zonk(&res_k)),
                                    type_head_name(f_ty),
                                    show(&self.kinds.zonk(&fk)),
                                ),
                            );
                        }
                    }
                }
            }
        }
        Ok(())
    }

    fn check_class_kinds(&mut self, cd: &ClassDecl, vars: &mut TyVars, kvars: &mut TyVars, local_cons: &LocalCons<'_>) -> TR<()> {
        for c in &cd.context {
            self.expect_constraint(c, vars, kvars, local_cons, cd.loc)?;
        }
        for d in &cd.decls {
            if let Decl::Sig { ty, loc, .. } | Decl::DefaultSig { ty, loc, .. } = d {
                let mut mvars = vars.clone();
                let mut mkvars = kvars.clone();
                self.expect_type(ty, &mut mvars, &mut mkvars, local_cons, *loc)?;
            }
        }
        Ok(())
    }

    /// Kind-checks a multiplicity annotation (from `let %m ...`) against `GHC.Types.Multiplicity`.
    pub(super) fn check_mult_kind(&mut self, m: &Type, loc: Loc) -> TR<()> {
        let mut vars = HashMap::new();
        let mut kvars = HashMap::new();
        let local_cons = HashMap::new();
        let km = self.kind_of(m, &mut vars, &mut kvars, &local_cons, loc)?;
        let mult_k = Kind::Con("GHC.Types.Multiplicity".into());
        if self.kinds.unify(&km, &mult_k).is_err() {
            let shown = show(&self.kinds.zonk(&km));
            let head = type_head_name(m);
            return self.kind_err(
                loc,
                format!("Expected kind ‘Multiplicity’, but ‘{head}’ has kind ‘{shown}’"),
            );
        }
        Ok(())
    }

    /// Looks up the polymorphic kind of a type constructor or promoted data constructor.
    pub(super) fn lookup_tycon_kind(&mut self, c: &str) -> Option<Kind> {
        if let Some(k) = self.kinds.tycons.get(c).cloned() {
            return Some(k);
        }
        let empty = HashMap::new();
        if let Some(k) = self.promoted_con_kind(c, &empty) {
            return Some(self.kinds.generalise(&k, &mut Vec::new()));
        }
        None
    }

    pub(super) fn ty_to_kind(&self, ty: &Ty) -> Option<Kind> {
        let ty = self.metas.zonk(ty);
        if let Some((inner, _)) = ty.as_kind_sig() {
            return self.ty_to_kind(inner);
        }
        if let Some((a, b)) = ty.as_fun() {
            return Some(arr(self.ty_to_kind(a)?, self.ty_to_kind(b)?));
        }
        match &ty {
            Ty::Con(c) => {
                if matches!(c.as_str(), "*" | "Type" | "GHC.Types.Type" | "Data.Kind.Type" | "GHC.Types.*") {
                    Some(Kind::Star)
                } else {
                    Some(Kind::Con(c.clone()))
                }
            }
            Ty::App(f, a) => Some(Kind::App(Rc::new(self.ty_to_kind(f)?), Rc::new(self.ty_to_kind(a)?))),
            _ => None,
        }
    }

    /// Infers the kind of a checker `Ty`, instantiating poly-kinded constructors and unifying
    /// across applications. Used when generating kind arguments for `Typeable` evidence.
    pub(super) fn infer_ty_kind(&mut self, ty: &Ty, skol_kinds: &mut HashMap<u32, Kind>) -> Kind {
        let ty = self.metas.zonk(ty);
        if let Some((inner, k)) = ty.as_kind_sig() {
            let inferred = self.infer_ty_kind(inner, skol_kinds);
            if let Some(explicit) = self.ty_to_kind(k) {
                let _ = self.kinds.unify(&inferred, &explicit);
                return self.kinds.zonk(&inferred);
            }
            return inferred;
        }
        match &ty {
            Ty::Con(c) => {
                if let Some(rest) = c.strip_prefix('#') {
                    return if rest.starts_with('"') {
                        Kind::Con("GHC.Types.Symbol".into())
                    } else if rest.starts_with('\'') {
                        Kind::Con("GHC.Types.Char".into())
                    } else {
                        Kind::Con("GHC.Num.Integer.Natural".into())
                    };
                }
                if let Some(k) = self.lookup_tycon_kind(c) {
                    return self.kinds.instantiate(&k, &mut Vec::new());
                }
                self.kinds.fresh()
            }
            Ty::App(f, a) => {
                if let Some((x, y)) = ty.as_fun() {
                    let _ = self.infer_ty_kind(x, skol_kinds);
                    let _ = self.infer_ty_kind(y, skol_kinds);
                    return Kind::Star;
                }
                let kf = self.infer_ty_kind(f, skol_kinds);
                let kf = self.kinds.instantiate_forall(&kf);
                let ka = self.infer_ty_kind(a, skol_kinds);
                let r = self.kinds.fresh();
                let _ = self.kinds.unify(&kf, &arr(ka, r.clone()));
                r
            }
            Ty::Skol(id, _) => {
                if let Some(k) = skol_kinds.get(id) {
                    return k.clone();
                }
                for (cls, kname) in [
                    ("GHC.Internal.TypeLits.KnownSymbol", "GHC.Types.Symbol"),
                    ("GHC.Internal.TypeNats.KnownNat", "GHC.Num.Integer.Natural"),
                    ("GHC.Internal.TypeLits.KnownChar", "GHC.Types.Char"),
                ] {
                    let pred = super::types::Pred { class: cls.into(), args: vec![ty.clone()] };
                    if self.find_given(&pred).is_some() {
                        let k = Kind::Con(kname.into());
                        skol_kinds.insert(*id, k.clone());
                        return k;
                    }
                }
                let k = self.kinds.fresh();
                skol_kinds.insert(*id, k.clone());
                k
            }
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                self.infer_pred_kinds(ps, skol_kinds);
                let _ = self.infer_ty_kind(b, skol_kinds);
                Kind::Star
            }
            Ty::ForallVis(_, b) => {
                let _ = self.infer_ty_kind(b, skol_kinds);
                Kind::Star
            }
            Ty::Meta(_) | Ty::Gen(_) | Ty::Bound(_) => self.kinds.fresh(),
        }
    }

    pub(super) fn infer_pred_kinds(&mut self, preds: &[super::types::Pred], skol_kinds: &mut HashMap<u32, Kind>) {
        for p in preds {
            if let Some(ck) = self.lookup_tycon_kind(&p.class) {
                let mut cur = self.kinds.instantiate(&ck, &mut Vec::new());
                for a in &p.args {
                    cur = self.kinds.instantiate_forall(&cur);
                    let ka = self.infer_ty_kind(a, skol_kinds);
                    let rest = self.kinds.fresh();
                    let _ = self.kinds.unify(&cur, &arr(ka, rest.clone()));
                    cur = rest;
                }
            } else {
                for a in &p.args {
                    let _ = self.infer_ty_kind(a, skol_kinds);
                }
            }
        }
    }

    /// Infers structural kind tags for skolem variables from how they are used in `tys` and
    /// `preds` (e.g. `f` applied to `x` or passed to `f :@@: (x ':&&: xs)` gets kind `->:_`),
    /// recording any non-wildcard tags not already explicitly annotated in `self.skol_kinds`
    /// (or refining an existing tag containing `_` when the inferred tag is strictly more specific).
    pub(super) fn infer_skol_kinds_from_sig(&mut self, tys: &[&Ty], preds: &[super::types::Pred], skolems: &[Ty]) {
        let mut targets: Vec<u32> = Vec::new();
        let mut inferred: HashMap<u32, Kind> = HashMap::new();
        for s in skolems {
            if let Ty::Skol(id, _) = s {
                match self.skol_kinds.get(id) {
                    None => targets.push(*id),
                    Some(existing) => {
                        if existing.contains('_') {
                            targets.push(*id);
                        }
                        if let Some(k_ty) = self.skol_kind_tys.get(id).cloned() {
                            if let Some(k) = self.ty_to_kind(&k_ty) {
                                inferred.insert(*id, k);
                            }
                        }
                    }
                }
            }
        }
        if targets.is_empty() {
            return;
        }
        for t in tys {
            let _ = self.infer_ty_kind(t, &mut inferred);
        }
        self.infer_pred_kinds(preds, &mut inferred);
        for id in targets {
            if let Some(k) = inferred.get(&id) {
                let z = self.kinds.zonk(k);
                if let Some(tag) = self.kind_to_tag(&z) {
                    if tag != "_" {
                        match self.skol_kinds.get(&id) {
                            None => {
                                self.skol_kinds.insert(id, tag);
                            }
                            Some(old) if old != &tag && super::families::kind_at_least_as_general(old, &tag) => {
                                self.skol_kinds.insert(id, tag);
                            }
                            Some(_) => {}
                        }
                    }
                }
            }
        }
    }

    /// Infers the kind of a `Kind` expression (for nested poly-kinded constructors in `KindRep`).
    pub(super) fn kind_of_kind(&mut self, k: &Kind) -> Kind {
        match k {
            Kind::Star => Kind::Star,
            Kind::Con(c) => {
                if let Some(rest) = c.strip_prefix('#') {
                    return if rest.starts_with('"') {
                        Kind::Con("GHC.Types.Symbol".into())
                    } else if rest.starts_with('\'') {
                        Kind::Con("GHC.Types.Char".into())
                    } else {
                        Kind::Con("GHC.Num.Integer.Natural".into())
                    };
                }
                if let Some(ck) = self.lookup_tycon_kind(c) {
                    return self.kinds.instantiate(&ck, &mut Vec::new());
                }
                self.kinds.fresh()
            }
            Kind::App(f, a) => {
                let kf = self.kind_of_kind(f);
                let kf = self.kinds.instantiate_forall(&kf);
                let ka = self.kind_of_kind(a);
                let r = self.kinds.fresh();
                let _ = self.kinds.unify(&kf, &arr(ka, r.clone()));
                r
            }
            Kind::Arr(_, _) | Kind::Forall(_, _) => Kind::Star,
            Kind::Meta(_) | Kind::Gen(_) | Kind::Bound(_) => self.kinds.fresh(),
        }
    }

    /// Infers the kind of an AST type when it carries an explicit kind signature
    /// (e.g. `Proxy :: Bool -> Type`, `'Nothing :: Maybe Int`), so `Typeable` can
    /// recover kind arguments that `convert_type` erases.
    pub(super) fn ast_type_kind_hint(&mut self, t: &Type) -> Option<Kind> {
        fn has_sig(t: &Type) -> bool {
            match t {
                Type::Sig(..) => true,
                Type::App(f, a) | Type::Fun(f, a) => has_sig(f) || has_sig(a),
                Type::MultFun(m, f, a) => has_sig(m) || has_sig(f) || has_sig(a),
                Type::List(e, _) => has_sig(e),
                Type::Tuple(ts, _) => ts.iter().any(has_sig),
                Type::Forall { body, .. } | Type::Qual(_, body) => has_sig(body),
                _ => false,
            }
        }
        if !has_sig(t) {
            return None;
        }
        let mut vars = HashMap::new();
        let mut kvars = HashMap::new();
        let local_cons = HashMap::new();
        let k = self.kind_of(t, &mut vars, &mut kvars, &local_cons, t.loc()).ok()?;
        Some(self.kinds.zonk(&k))
    }

    fn check_family_equations(&mut self, full: &str, equations: &[TypeEquation], has_sig: bool, local_cons: &LocalCons<'_>) -> TR<()> {
        let Some(base_kind) = self.kinds.tycons.get(full).cloned() else {
            return Ok(());
        };
        for eq in equations {
            let mut evars: TyVars = HashMap::new();
            let mut ekvars: TyVars = HashMap::new();
            let mut fk = if has_sig {
                self.kinds.instantiate(&base_kind, &mut Vec::new())
            } else {
                base_kind.clone()
            };
            for arg in &eq.args {
                let ka = self.kind_of(arg, &mut evars, &mut ekvars, local_cons, eq.loc)?;
                fk = self.kinds.instantiate_forall(&fk);
                let rest = self.kinds.fresh();
                let _ = self.kinds.unify(&fk, &arr(ka, rest.clone()));
                fk = rest;
            }
            let krhs = self.kind_of(&eq.rhs, &mut evars, &mut ekvars, local_cons, eq.loc)?;
            let _ = self.kinds.unify(&krhs, &fk);
        }
        Ok(())
    }

    pub(super) fn build_local_cons<'a>(&self, decls: &'a [Decl]) -> LocalCons<'a> {
        let mut local_cons: LocalCons<'a> = HashMap::new();
        for d in decls {
            if let Decl::Data(dd) = d {
                for c in &dd.cons {
                    local_cons.insert(format!("{}.{}", self.module, c.name), (dd, c));
                }
            }
        }
        local_cons
    }

    /// Infers the pattern variable kinds and the family's implicit kind parameter instantiations
    /// for a type/data family equation from the family's declared kind and the equation's
    /// arguments and right-hand side. Returns `(var_kinds_by_name, implicit_kinds)` as
    /// structural kind tags.
    pub(super) fn infer_family_equation_kinds(
        &mut self,
        family_name: &str,
        args: &[Type],
        rhs: &Type,
        loc: Loc,
        local_cons: &LocalCons<'_>,
    ) -> (HashMap<String, String>, Vec<Option<String>>) {
        let Some(base_kind) = self.kinds.tycons.get(family_name).cloned() else {
            return (HashMap::new(), Vec::new());
        };
        let mut kv_args = Vec::new();
        let mut fk = self.kinds.instantiate(&base_kind, &mut kv_args);
        let mut evars: TyVars = HashMap::new();
        let mut ekvars: TyVars = HashMap::new();
        for arg in args {
            fk = self.kinds.instantiate_forall(&fk);
            let rest = self.kinds.fresh();
            let ka = self
                .kind_of(arg, &mut evars, &mut ekvars, local_cons, loc)
                .unwrap_or_else(|_| self.kinds.fresh());
            let _ = self.kinds.unify(&fk, &arr(ka, rest.clone()));
            fk = rest;
        }
        if let Ok(krhs) = self.kind_of(rhs, &mut evars, &mut ekvars, local_cons, loc) {
            let fk = self.kinds.instantiate_forall(&fk);
            let krhs = self.kinds.instantiate_forall(&krhs);
            let _ = self.kinds.unify(&krhs, &fk);
        }
        let mut var_kinds = HashMap::new();
        for (v, k) in evars {
            let z = self.kinds.zonk(&k);
            if let Some(tag) = self.kind_to_tag(&z) {
                var_kinds.insert(v, tag);
            }
        }
        let implicit_kinds: Vec<Option<String>> = kv_args
            .iter()
            .map(|k| {
                let z = self.kinds.zonk(k);
                self.kind_to_tag(&z)
            })
            .collect();
        let implicit_kinds = if implicit_kinds.iter().any(Option::is_some) {
            implicit_kinds
        } else {
            Vec::new()
        };
        (var_kinds, implicit_kinds)
    }
}

fn type_head_name(t: &Type) -> String {
    match t {
        Type::Con(q, _) => q.name.clone(),
        Type::App(f, _) => type_head_name(f),
        Type::Var(v, _) => v.clone(),
        _ => "type".into(),
    }
}

fn collect_type_deps(
    t: &Type,
    module: &str,
    name_to_node: &HashMap<String, usize>,
    deps: &mut Vec<usize>,
) {
    use crate::syntax::ast::TypeOpItem;
    match t {
        Type::Con(q, _) => {
            if q.qual.is_none() || q.qual.as_deref() == Some(module) {
                if let Some(&n) = name_to_node.get(&q.name) {
                    deps.push(n);
                } else if !q.name.starts_with('\'') {
                    if let Some(&n) = name_to_node.get(&format!("'{}", q.name)) {
                        deps.push(n);
                    }
                }
            }
        }
        Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
            collect_type_deps(a, module, name_to_node, deps);
            collect_type_deps(b, module, name_to_node, deps);
        }
        Type::MultFun(m, a, b) => {
            collect_type_deps(m, module, name_to_node, deps);
            collect_type_deps(a, module, name_to_node, deps);
            collect_type_deps(b, module, name_to_node, deps);
        }
        Type::List(e, _) => collect_type_deps(e, module, name_to_node, deps),
        Type::Tuple(ts, _) => {
            for x in ts {
                collect_type_deps(x, module, name_to_node, deps);
            }
        }
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &b.kind {
                    collect_type_deps(k, module, name_to_node, deps);
                }
            }
            collect_type_deps(body, module, name_to_node, deps);
        }
        Type::Qual(ctx, body) => {
            for c in ctx {
                collect_type_deps(c, module, name_to_node, deps);
            }
            collect_type_deps(body, module, name_to_node, deps);
        }
        Type::OpChain(items, _) => {
            for item in items {
                match item {
                    TypeOpItem::Operand(x) => collect_type_deps(x, module, name_to_node, deps),
                    TypeOpItem::Op(q, _) => {
                        if q.qual.is_none() || q.qual.as_deref() == Some(module) {
                            if let Some(&n) = name_to_node.get(&q.name) {
                                deps.push(n);
                            }
                        }
                    }
                }
            }
        }
        Type::Var(..) | Type::Lit(..) | Type::Wild(..) | Type::Splice(..) => {}
    }
}

fn collect_decl_type_deps(
    d: &Decl,
    module: &str,
    sigs: &HashMap<String, &Type>,
    name_to_node: &HashMap<String, usize>,
    deps: &mut Vec<usize>,
) {
    match d {
        Decl::Data(dd) => {
            if let Some(sig) = sigs.get(&dd.name) {
                collect_type_deps(sig, module, name_to_node, deps);
            }
            for tv in &dd.tyvars {
                if let Some(k) = &tv.kind {
                    collect_type_deps(k, module, name_to_node, deps);
                }
            }
            if let Some(ks) = &dd.kind_sig {
                collect_type_deps(ks, module, name_to_node, deps);
            }
            for c in &dd.context {
                collect_type_deps(c, module, name_to_node, deps);
            }
            for con in &dd.cons {
                for e in &con.exist {
                    if let Some(k) = &e.kind {
                        collect_type_deps(k, module, name_to_node, deps);
                    }
                }
                for c in &con.context {
                    collect_type_deps(c, module, name_to_node, deps);
                }
                match &con.fields {
                    ConFields::Positional(fs) => {
                        for f in fs {
                            collect_type_deps(&f.ty, module, name_to_node, deps);
                        }
                    }
                    ConFields::Record(groups) => {
                        for (_, f) in groups {
                            collect_type_deps(&f.ty, module, name_to_node, deps);
                        }
                    }
                }
                if let Some(r) = &con.gadt_result {
                    collect_type_deps(r, module, name_to_node, deps);
                }
            }
        }
        Decl::TypeSyn { name, tyvars, rhs, .. } => {
            if let Some(sig) = sigs.get(name) {
                collect_type_deps(sig, module, name_to_node, deps);
            }
            for tv in tyvars {
                if let Some(k) = &tv.kind {
                    collect_type_deps(k, module, name_to_node, deps);
                }
            }
            collect_type_deps(rhs, module, name_to_node, deps);
        }
        Decl::Class(cd) => {
            if let Some(sig) = sigs.get(&cd.name) {
                collect_type_deps(sig, module, name_to_node, deps);
            }
            for tv in &cd.tyvars {
                if let Some(k) = &tv.kind {
                    collect_type_deps(k, module, name_to_node, deps);
                }
            }
            for c in &cd.context {
                collect_type_deps(c, module, name_to_node, deps);
            }
            for sub in &cd.decls {
                match sub {
                    Decl::Sig { ty, .. } | Decl::DefaultSig { ty, .. } => {
                        collect_type_deps(ty, module, name_to_node, deps);
                    }
                    Decl::TypeFamily { .. } => {
                        collect_decl_type_deps(sub, module, sigs, name_to_node, deps);
                    }
                    _ => {}
                }
            }
        }
        Decl::TypeFamily { name, params, result_kind, equations, .. } => {
            if let Some(sig) = sigs.get(name) {
                collect_type_deps(sig, module, name_to_node, deps);
            }
            for p in params {
                if let Some(k) = &p.kind {
                    collect_type_deps(k, module, name_to_node, deps);
                }
            }
            if let Some(rk) = result_kind {
                collect_type_deps(rk, module, name_to_node, deps);
            }
            if let Some(eqs) = equations {
                for eq in eqs {
                    for a in &eq.args {
                        collect_type_deps(a, module, name_to_node, deps);
                    }
                    collect_type_deps(&eq.rhs, module, name_to_node, deps);
                }
            }
        }
        _ => {}
    }
}

/// Computes strongly connected components of a dependency graph in dependency-first order:
/// if `u` has an edge to `v` (`u` depends on `v`), then `v`'s SCC appears before `u`'s SCC.
fn tarjan_scc(edges: &[Vec<usize>]) -> Vec<Vec<usize>> {
    struct State<'a> {
        edges: &'a [Vec<usize>],
        index: usize,
        indices: Vec<Option<usize>>,
        lowlink: Vec<usize>,
        on_stack: Vec<bool>,
        stack: Vec<usize>,
        sccs: Vec<Vec<usize>>,
    }
    fn strongconnect(v: usize, st: &mut State<'_>) {
        st.indices[v] = Some(st.index);
        st.lowlink[v] = st.index;
        st.index += 1;
        st.stack.push(v);
        st.on_stack[v] = true;

        for &w in &st.edges[v] {
            if st.indices[w].is_none() {
                strongconnect(w, st);
                st.lowlink[v] = st.lowlink[v].min(st.lowlink[w]);
            } else if st.on_stack[w] {
                st.lowlink[v] = st.lowlink[v].min(st.indices[w].unwrap());
            }
        }

        if st.lowlink[v] == st.indices[v].unwrap() {
            let mut scc = Vec::new();
            loop {
                let w = st.stack.pop().unwrap();
                st.on_stack[w] = false;
                scc.push(w);
                if w == v {
                    break;
                }
            }
            st.sccs.push(scc);
        }
    }

    let n = edges.len();
    let mut st = State {
        edges,
        index: 0,
        indices: vec![None; n],
        lowlink: vec![0; n],
        on_stack: vec![false; n],
        stack: Vec::new(),
        sccs: Vec::new(),
    };
    for v in 0..n {
        if st.indices[v].is_none() {
            strongconnect(v, &mut st);
        }
    }
    st.sccs
}

