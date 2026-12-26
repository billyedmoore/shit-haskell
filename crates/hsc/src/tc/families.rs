//! Type families: reduction of family applications, and deferral of equalities that are
//! stuck on unsolved variables.

use super::env::{FamEqn, FamilyInfo};
use super::types::{subst_gen, Metas, Ty};
use super::{Checker, TR};
use crate::syntax::ast::{Loc, TyVarBind, Type};

#[derive(Debug, PartialEq)]
pub(super) enum Match {
    Yes,
    No,
    /// Not decidable yet: an unsolved variable or a rigid variable is in the way.
    Stuck,
}

/// One-way matching of an equation pattern against a zonked type.
pub(super) fn match_pat(pat: &Ty, t: &Ty, sub: &mut Vec<Option<Ty>>) -> Match {
    match_pat_with(pat, t, sub, &|_| false)
}

/// `match_pat`, with the parts of `t` that `stuck` says may still reduce (type family
/// applications) neither matching nor apart from a pattern other than a variable.
pub(super) fn match_pat_with(pat: &Ty, t: &Ty, sub: &mut Vec<Option<Ty>>, stuck: &dyn Fn(&Ty) -> bool) -> Match {
    if !matches!(pat, Ty::Gen(_)) && stuck(t.strip_kind_sig()) {
        return Match::Stuck;
    }
    if let Ty::Gen(i) = pat {
        let i = *i as usize;
        return match &sub[i] {
            Some(prev) => {
                let p0 = prev.strip_kind_sig();
                let t0 = t.strip_kind_sig();
                if p0 == t0 {
                    Match::Yes
                } else if is_rigid_ground(p0, stuck) && is_rigid_ground(t0, stuck) {
                    // A repeated variable bound to two different types without variables or
                    // unreduced type family applications (`a == a` at 'User and 'System):
                    // the equation does not match.
                    Match::No
                } else {
                    Match::Stuck
                }
            }
            None => {
                sub[i] = Some(t.clone());
                Match::Yes
            }
        };
    }
    match (pat.as_kind_sig(), t.as_kind_sig()) {
        (Some((p, kp)), Some((a, ka))) => {
            let r1 = match_pat_with(p, a, sub, stuck);
            if r1 == Match::No {
                return Match::No;
            }
            let r2 = match_pat_with(kp, ka, sub, stuck);
            return match (r1, r2) {
                (_, Match::No) => Match::No,
                (Match::Yes, Match::Yes) => Match::Yes,
                _ => Match::Stuck,
            };
        }
        (Some((p, _)), None) => return match_pat_with(p, t, sub, stuck),
        (None, Some((a, _))) => return match_pat_with(pat, a, sub, stuck),
        (None, None) => {}
    }
    match (pat, t) {
        (_, Ty::Meta(_)) | (_, Ty::Skol(..)) | (_, Ty::Gen(_)) => Match::Stuck,
        (Ty::Con(a), Ty::Con(b)) => {
            if a == b {
                Match::Yes
            } else {
                Match::No
            }
        }
        (Ty::App(f1, a1), Ty::App(f2, a2)) => {
            let r1 = match_pat_with(f1, f2, sub, stuck);
            if r1 == Match::No {
                return Match::No;
            }
            let r2 = match_pat_with(a1, a2, sub, stuck);
            match (r1, r2) {
                (_, Match::No) => Match::No,
                (Match::Yes, Match::Yes) => Match::Yes,
                _ => Match::Stuck,
            }
        }
        (Ty::Con(a), Ty::App(f, m))
            if a == super::types::ARROW && matches!(f.as_ref(), Ty::Con(fc) if fc == super::types::FUN) =>
        {
            match_pat_with(&Ty::con(super::types::MULT_MANY), m, sub, stuck)
        }
        (Ty::App(f, m), Ty::Con(b))
            if b == super::types::ARROW && matches!(f.as_ref(), Ty::Con(fc) if fc == super::types::FUN) =>
        {
            match_pat_with(m, &Ty::con(super::types::MULT_MANY), sub, stuck)
        }
        _ => Match::No,
    }
}

/// A family equation's pattern with each wildcard `_` replaced by a variable of its own.
fn name_wildcards(t: &Type, n: &mut usize) -> Type {
    match t {
        Type::Wild(l) => {
            *n += 1;
            Type::Var(format!("_wild{n}"), *l)
        }
        Type::App(f, a) => Type::App(Box::new(name_wildcards(f, n)), Box::new(name_wildcards(a, n))),
        Type::Fun(f, a) => Type::Fun(Box::new(name_wildcards(f, n)), Box::new(name_wildcards(a, n))),
        Type::MultFun(m, f, a) => Type::MultFun(
            Box::new(name_wildcards(m, n)),
            Box::new(name_wildcards(f, n)),
            Box::new(name_wildcards(a, n)),
        ),
        Type::List(e, l) => Type::List(Box::new(name_wildcards(e, n)), *l),
        Type::Tuple(ts, l) => Type::Tuple(ts.iter().map(|x| name_wildcards(x, n)).collect(), *l),
        Type::Sig(x, k) => Type::Sig(Box::new(name_wildcards(x, n)), k.clone()),
        other => other.clone(),
    }
}

/// A type with no unification variables, rigid variables, or unreduced type family applications:
/// two different ones never become equal.
fn is_rigid_ground(t: &Ty, stuck: &dyn Fn(&Ty) -> bool) -> bool {
    if stuck(t) {
        return false;
    }
    match t {
        Ty::Con(_) => true,
        Ty::App(f, a) => is_rigid_ground(f, stuck) && is_rigid_ground(a, stuck),
        _ => false,
    }
}

impl Checker {
    /// The representation type of a data family applied to fewer arguments than its arity: the
    /// right-hand side of the first equation whose leading arguments match. (A data instance's
    /// representation is a data type, so the partial application names it.)
    pub(super) fn partial_family_rep(&self, t: &Ty) -> Option<String> {
        let (head, args) = t.split_apps();
        let Ty::Con(name) = head else {
            return None;
        };
        let info = self.env.families.get(name)?;
        if args.len() >= info.arity {
            return None;
        }
        let args: Vec<Ty> = args.into_iter().cloned().collect();
        for eqn in &info.equations {
            let mut sub: Vec<Option<Ty>> = vec![None; eqn.nvars as usize];
            let matched = eqn.args.iter().zip(&args).all(|(p, a)| matches!(match_pat(p, a, &mut sub), Match::Yes));
            if matched {
                if let Ty::Con(rep) = eqn.rhs.split_apps().0 {
                    return Some(rep.clone());
                }
            }
        }
        None
    }

    /// The family at the head of a type application, if it is saturated.
    pub(super) fn family_app(&self, t: &Ty) -> Option<(String, Vec<Ty>)> {
        let (head, args) = t.split_apps();
        let Ty::Con(name) = head else {
            return None;
        };
        let info = self.env.families.get(name)?;
        if args.len() < info.arity {
            return None;
        }
        Some((name.clone(), args.into_iter().cloned().collect()))
    }

    /// A family applied to fewer arguments than its arity reduces when an equation's right-hand side
    /// ends in the missing arguments: `F p1 .. pk` with `F p1 .. pk q = R x q` is `R x`. This is how a
    /// data family's representation is named by a partial application.
    fn partial_family_reduce(&self, t: &Ty) -> Option<Ty> {
        let (head, args) = t.split_apps();
        let Ty::Con(name) = head else {
            return None;
        };
        let info = self.env.families.get(name)?;
        // Closed type families can never be partially reduced: skipping an earlier equation
        // (because an argument is still an unnormalized type family application or the earlier
        // equation's RHS does not end in the missing arguments) to match a later equation is unsound.
        if info.closed || args.len() >= info.arity {
            return None;
        }
        if args.is_empty() && info.equations.len() > 1 {
            return None;
        }
        let args: Vec<Ty> = args.into_iter().map(|a| self.metas.zonk(a)).collect();
        let extra = info.arity - args.len();
        // (A class's default for an associated type is for its full applications.)
        for eqn in info.equations.iter().filter(|e| !e.default) {
            if eqn.args.len() != info.arity {
                continue;
            }
            // Do not eta-reduce across a kind-annotated trailing argument (its kind is not known
            // until the argument is supplied), and verify any leading argument kind annotations.
            if eqn.kinds.iter().skip(args.len()).any(|k| k.is_some()) {
                continue;
            }
            let leading_kinds_ok = eqn
                .kinds
                .iter()
                .take(args.len())
                .zip(&args)
                .enumerate()
                .all(|(k, (want, a))| match want {
                    Some(want) => self
                        .kind_name_of(a)
                        .or_else(|| self.family_param_kind_tag(name, k))
                        .is_some_and(|have| same_kind(&have, want)),
                    None => true,
                });
            if !leading_kinds_ok {
                continue;
            }
            let mut sub: Vec<Option<Ty>> = vec![None; eqn.nvars as usize];
            let leading_match = eqn.args[..args.len()]
                .iter()
                .zip(&args)
                .all(|(p, a)| matches!(match_pat(p, a, &mut sub), Match::Yes));
            if !leading_match {
                continue;
            }
            let trailing = &eqn.args[args.len()..];
            if !trailing.iter().all(|p| matches!(p, Ty::Gen(_))) {
                continue;
            }
            let (rhs_head, rhs_args) = eqn.rhs.split_apps();
            if rhs_args.len() < extra {
                continue;
            }
            let split = rhs_args.len() - extra;
            if !rhs_args[split..].iter().zip(trailing).all(|(r, p)| **r == *p) {
                continue;
            }
            // The rest of the right-hand side must not mention the missing arguments
            // (`XRec (GhcPass p) a = Located (Anno a) a` is no `Located (Anno _)` partly applied).
            let missing: Vec<u32> = trailing.iter().filter_map(|p| if let Ty::Gen(i) = p { Some(*i) } else { None }).collect();
            if rhs_args[..split].iter().any(|a| missing.iter().any(|&i| mentions_gen(a, i))) {
                continue;
            }
            let mut rebuilt = rhs_head.clone();
            for a in &rhs_args[..split] {
                rebuilt = Ty::app(rebuilt, (*a).clone());
            }
            let vals: Vec<Ty> = sub.into_iter().map(|x| x.unwrap_or_else(|| Ty::con("Builtin.()"))).collect();
            return Some(super::types::subst_gen(&rebuilt, &vals));
        }
        None
    }

    /// The type-level arithmetic and comparisons GHC computes itself (GHC.TypeNats, GHC.TypeLits),
    /// on literal arguments as well as GHC's built-in reflexive and algebraic identities.
    fn builtin_family(&self, name: &str, args: &[Ty], use_givens: bool) -> Option<Ty> {
        let occ = name.rsplit_once('.').map(|(m, o)| (m, o))?;
        let (module, op) = occ;
        if !module.starts_with("GHC.Internal.TypeNats")
            && !module.starts_with("GHC.Internal.TypeLits")
            && !module.starts_with("GHC.TypeNats")
            && !module.starts_with("GHC.TypeLits")
        {
            return None;
        }
        let args: Vec<Ty> = args.iter().map(|a| self.normalize_with(a, use_givens)).collect();
        let lit = |t: &Ty| -> Option<String> {
            match t.strip_kind_sig() {
                Ty::Con(c) => c.strip_prefix('#').map(str::to_string),
                _ => None,
            }
        };
        let nat = |t: &Ty| -> Option<u128> { lit(t)?.parse().ok() };
        let sym = |t: &Ty| -> Option<String> {
            let l = lit(t)?;
            let inner = l.strip_prefix('"')?.strip_suffix('"')?;
            if inner.contains('\\') {
                return None;
            }
            Some(inner.to_string())
        };
        let chr = |t: &Ty| -> Option<char> {
            let l = lit(t)?;
            let inner = l.strip_prefix('\'')?.strip_suffix('\'')?;
            let mut cs = inner.chars();
            let c = cs.next()?;
            if cs.next().is_some() {
                return None;
            }
            Some(c)
        };
        let nat_ty = |n: u128| Ty::Con(format!("#{n}"));
        let ordering = |o: std::cmp::Ordering| {
            Ty::Con(
                match o {
                    std::cmp::Ordering::Less => "GHC.Types.'LT",
                    std::cmp::Ordering::Equal => "GHC.Types.'EQ",
                    std::cmp::Ordering::Greater => "GHC.Types.'GT",
                }
                .to_string(),
            )
        };
        let two = || -> Option<(u128, u128)> { Some((nat(args.first()?)?, nat(args.get(1)?)?)) };
        let pair = || -> Option<(&Ty, &Ty)> { Some((args.first()?, args.get(1)?)) };
        Some(match op {
            "+" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_add(b)?)
                } else if nat(x) == Some(0) {
                    y.clone()
                } else if nat(y) == Some(0) {
                    x.clone()
                } else {
                    return None;
                }
            }
            "*" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_mul(b)?)
                } else if nat(x) == Some(0) || nat(y) == Some(0) {
                    nat_ty(0)
                } else if nat(x) == Some(1) {
                    y.clone()
                } else if nat(y) == Some(1) {
                    x.clone()
                } else {
                    return None;
                }
            }
            "^" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_pow(u32::try_from(b).ok()?)?)
                } else if nat(y) == Some(0) || nat(x) == Some(1) {
                    nat_ty(1)
                } else if nat(y) == Some(1) {
                    x.clone()
                } else {
                    return None;
                }
            }
            "-" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_sub(b)?)
                } else if nat(y) == Some(0) {
                    x.clone()
                } else {
                    return None;
                }
            }
            "Div" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_div(b)?)
                } else if nat(y) == Some(1) {
                    x.clone()
                } else {
                    return None;
                }
            }
            "Mod" => {
                let (_x, y) = pair()?;
                if let Some((a, b)) = two() {
                    nat_ty(a.checked_rem(b)?)
                } else if nat(y) == Some(1) {
                    nat_ty(0)
                } else {
                    return None;
                }
            }
            "Log2" => {
                let a = nat(args.first()?)?;
                if a == 0 {
                    return None;
                }
                nat_ty(u128::from(127 - a.leading_zeros()))
            }
            "CmpNat" => {
                let (x, y) = pair()?;
                if let Some((a, b)) = two() {
                    ordering(a.cmp(&b))
                } else if eq_ignoring_kind_sigs(x, y) {
                    ordering(std::cmp::Ordering::Equal)
                } else {
                    return None;
                }
            }
            "CmpSymbol" => {
                let (x, y) = pair()?;
                if let (Some(a), Some(b)) = (sym(x), sym(y)) {
                    ordering(a.cmp(&b))
                } else if eq_ignoring_kind_sigs(x, y) {
                    ordering(std::cmp::Ordering::Equal)
                } else {
                    return None;
                }
            }
            "CmpChar" => {
                let (x, y) = pair()?;
                if let (Some(a), Some(b)) = (chr(x), chr(y)) {
                    ordering(a.cmp(&b))
                } else if eq_ignoring_kind_sigs(x, y) {
                    ordering(std::cmp::Ordering::Equal)
                } else {
                    return None;
                }
            }
            "AppendSymbol" => {
                let (x, y) = pair()?;
                if let (Some(a), Some(b)) = (sym(x), sym(y)) {
                    Ty::Con(format!("#{:?}", a + &b))
                } else if sym(x).as_deref() == Some("") {
                    y.clone()
                } else if sym(y).as_deref() == Some("") {
                    x.clone()
                } else {
                    return None;
                }
            }
            "ConsSymbol" => Ty::Con(format!("#{:?}", format!("{}{}", chr(args.first()?)?, sym(args.get(1)?)?))),
            "CharToNat" => nat_ty(u128::from(chr(args.first()?)? as u32)),
            "NatToChar" => Ty::Con(format!("#{:?}", char::from_u32(u32::try_from(nat(args.first()?)?).ok()?)?)),
            _ => return None,
        })
    }

    /// The kind of a type, as a structural kind tag, when it is plain from the type: a skolem's
    /// recorded annotation, a promoted constructor's data type, a literal's Natural/Symbol/Char,
    /// a class's Constraint/arrow kind, or a type constructor's Type/arrow kind.
    pub(super) fn kind_name_of(&self, t: &Ty) -> Option<String> {
        let t = self.metas.zonk(t);
        if let Some((_, k)) = t.as_kind_sig() {
            return Some(self.ty_to_kind_tag(k));
        }
        let (head, args) = t.split_apps();
        if let Ty::Skol(id, _) = head {
            let mut k = self.skol_kinds.get(id)?.as_str();
            for _ in 0..args.len() {
                k = k.strip_prefix("->:")?;
            }
            return Some(k.to_string());
        }
        let Ty::Con(c) = head else { return None };
        if let Some(lit) = c.strip_prefix('#') {
            return Some(if lit.starts_with('"') { "Symbol" } else if lit.starts_with('\'') { "Char" } else { "Natural" }.into());
        }
        if let Some(tag) = promoted_builtin_kind_tag(c, args.len()) {
            return Some(tag);
        }
        if let Some((m, occ)) = c.rsplit_once('.') {
            if let Some(con) = occ.strip_prefix('\'') {
                let d = self.env.datacons.get(&format!("{m}.{con}"))?;
                let mut ty = &d.scheme.ty;
                while let Ty::Forall(_, _, b) | Ty::Qual(_, b) = ty {
                    ty = b;
                }
                let mut consumed = 0usize;
                while consumed < d.arity {
                    if let Some((_, res)) = ty.as_fun() {
                        ty = res;
                        consumed += 1;
                    } else {
                        break;
                    }
                }
                let mut k = self.ty_to_kind_tag(ty);
                if args.len() < consumed {
                    for _ in 0..(consumed - args.len()) {
                        k = format!("->:{k}");
                    }
                }
                return Some(k);
            }
        }
        if let Some(info) = self.env.families.get(c) {
            if args.len() == info.arity {
                if let Some((m, op)) = c.rsplit_once('.') {
                    if m.starts_with("GHC.Internal.TypeNats")
                        || m.starts_with("GHC.Internal.TypeLits")
                        || m.starts_with("GHC.TypeNats")
                        || m.starts_with("GHC.TypeLits")
                    {
                        return match op {
                            "+" | "*" | "^" | "-" | "Div" | "Mod" | "Log2" | "CharToNat" => {
                                Some("Natural".into())
                            }
                            "AppendSymbol" | "ConsSymbol" => Some("Symbol".into()),
                            "NatToChar" => Some("Char".into()),
                            "CmpNat" | "CmpSymbol" | "CmpChar" => Some("GHC.Types.Ordering".into()),
                            _ => None,
                        };
                    }
                    if (m == "GHC.Internal.Data.Type.Ord" || m == "Data.Type.Ord") && op == "Compare" {
                        return Some("GHC.Types.Ordering".into());
                    }
                }
            }
            return None;
        }
        if let Some(info) = self.env.classes.get(c) {
            let n = info.nparams as usize;
            if args.len() <= n {
                let mut k = "GHC.Types.Constraint".to_string();
                for _ in 0..(n - args.len()) {
                    k = format!("->:{k}");
                }
                return Some(k);
            }
        }
        let arity = if c == super::types::LIST {
            Some(1)
        } else if c.starts_with("Builtin.(") {
            Some(c.matches(',').count() + usize::from(c != "Builtin.()"))
        } else {
            self.env.tycons.get(c).map(|i| i.arity)
        };
        match arity {
            Some(n) if args.len() <= n => {
                let mut k = "Type".to_string();
                for _ in 0..(n - args.len()) {
                    k = format!("->:{k}");
                }
                Some(k)
            }
            _ => None,
        }
    }

    /// Structural kind tag of the `k`-th parameter of a type family from its declared kind.
    /// Used when an argument's own kind tag is unknown or only partially known (e.g. an
    /// unannotated skolem in `ValidFloat eb sb`), while poly-kinded parameters (`Kind::Gen`)
    /// return `None` so kind-indexed equations stay stuck.
    fn family_param_kind_tag(&self, family: &str, k: usize) -> Option<String> {
        let fk = self.kinds.tycons.get(family)?;
        let (param_kinds, _) = super::kinds::split_arrows(fk);
        let pk = param_kinds.get(k)?;
        self.kind_to_tag(pk)
    }

    /// Infers structural kind tags for each parameter of a type family from its declared
    /// polymorphic kind combined with the known kinds of the supplied arguments (e.g. for
    /// `(f :: k) :@@: (tys :: LoT k)`, knowing `tys :: LoT Type` fixes `k = Type` and thus
    /// `f :: Type` even when `f` is an unsolved metavariable application `f0 x0`).
    fn infer_family_param_kind_tags(&self, family: &str, args: &[Ty]) -> Vec<Option<String>> {
        let Some(fk) = self.kinds.tycons.get(family) else {
            return Vec::new();
        };
        let (param_kinds, _) = super::kinds::split_arrows(fk);
        let mut env = std::collections::HashMap::new();
        for (pk, arg) in param_kinds.iter().zip(args) {
            if let Some(have) = self.var_kind_name(arg) {
                self.bind_kind_vars_from_tag(pk, &have, &mut env);
            }
        }
        param_kinds
            .iter()
            .map(|pk| self.kind_to_tag_with_env(pk, &env))
            .collect()
    }

    /// Infers the structural kind tag of a type family (or constructor) `c` applied to `args`,
    /// binding polymorphic kind variables from the arguments' known kinds (e.g. `TailLoT x`
    /// where `TailLoT :: LoT (k -> k') -> LoT k'` and `x :: LoT (Type -> Type)` has kind
    /// `LoT Type`).
    pub(super) fn infer_applied_tycon_kind_tag(&self, c: &str, args: &[&Ty]) -> Option<String> {
        use super::kinds::Kind;
        let fk = self.kinds.tycons.get(c)?;
        let (param_kinds, res_kind) = super::kinds::split_arrows(fk);
        let mut env = std::collections::HashMap::new();
        for (pk, arg) in param_kinds.iter().zip(args) {
            if let Some(have) = self.var_kind_name(arg) {
                self.bind_kind_vars_from_tag(pk, &have, &mut env);
            }
        }
        if args.len() <= param_kinds.len() {
            let mut rem = res_kind;
            for pk in param_kinds[args.len()..].iter().rev() {
                rem = Kind::Arr(std::rc::Rc::new(pk.clone()), std::rc::Rc::new(rem));
            }
            self.kind_to_tag_with_env(&rem, &env)
        } else {
            let mut cur = self.kind_to_tag_with_env(&res_kind, &env)?;
            for _ in 0..(args.len() - param_kinds.len()) {
                cur = cur.strip_prefix("->:")?.to_string();
            }
            if cur == "_" { None } else { Some(cur) }
        }
    }

    fn bind_kind_vars_from_tag(
        &self,
        pat: &super::kinds::Kind,
        have: &str,
        env: &mut std::collections::HashMap<u32, String>,
    ) {
        use super::kinds::Kind;
        if have == "_" {
            return;
        }
        match pat {
            Kind::Gen(g) | Kind::Bound(g) => {
                let replace = env
                    .get(g)
                    .is_none_or(|prev| kind_at_least_as_general(prev, have) && prev != have);
                if replace {
                    env.insert(*g, have.to_string());
                }
            }
            Kind::Forall(_, b) => self.bind_kind_vars_from_tag(b, have, env),
            Kind::Arr(_, b) => {
                if let Some(tb) = have.strip_prefix("->:") {
                    self.bind_kind_vars_from_tag(b, tb, env);
                }
            }
            Kind::App(..) => {
                let (head, kargs) = super::kinds::split_apps(pat);
                let Kind::Con(c) = head else { return };
                let Some(head_tag) = (if is_arrow_con(c) {
                    Some(super::types::ARROW.to_string())
                } else if is_fun_con(c) {
                    Some(super::types::FUN.to_string())
                } else {
                    self.generative_kind_con(c)
                }) else {
                    return;
                };
                let Some(parts) = split_kind_app(have) else { return };
                if parts.len() == kargs.len() + 1 && same_kind(parts[0], &head_tag) {
                    for (ka, ta) in kargs.into_iter().zip(&parts[1..]) {
                        self.bind_kind_vars_from_tag(ka, ta, env);
                    }
                }
            }
            Kind::Star | Kind::Con(_) | Kind::Meta(_) => {}
        }
    }

    fn kind_to_tag_with_env(
        &self,
        k: &super::kinds::Kind,
        env: &std::collections::HashMap<u32, String>,
    ) -> Option<String> {
        use super::kinds::Kind;
        match k {
            Kind::Star => Some("Type".into()),
            Kind::Con(c) => self.generative_kind_con(c),
            Kind::Arr(_, b) => {
                Some(format!("->:{}", self.kind_to_tag_with_env(b, env).unwrap_or_else(|| "_".into())))
            }
            Kind::Forall(_, b) => self.kind_to_tag_with_env(b, env),
            Kind::Gen(g) | Kind::Bound(g) => env.get(g).cloned(),
            Kind::App(..) => {
                if let Some(rep) = super::kinds::runtime_rep_of_kind(k) {
                    if rep == "BoxedRep Lifted" {
                        return Some("Type".into());
                    }
                }
                let (head, args) = super::kinds::split_apps(k);
                let Kind::Con(c) = head else { return None };
                let is_type_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.TYPE"
                        | "GHC.Types.TYPE"
                        | "GHC.Internal.Types.TYPE"
                        | "GHC.Internal.Prim.TYPE"
                );
                let is_constraint_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.CONSTRAINT"
                        | "GHC.Types.CONSTRAINT"
                        | "GHC.Internal.Types.CONSTRAINT"
                        | "GHC.Internal.Prim.CONSTRAINT"
                );
                if is_constraint_lev && args.len() == 1 {
                    if super::kinds::is_lifted_rep(args[0]) {
                        return Some("GHC.Types.Constraint".into());
                    }
                    return None;
                }
                if is_type_lev && super::kinds::runtime_rep_of_kind(k).is_none() {
                    return None;
                }
                let head_tag = if is_arrow_con(c) {
                    super::types::ARROW.to_string()
                } else if is_fun_con(c) {
                    super::types::FUN.to_string()
                } else {
                    self.generative_kind_con(c)?
                };
                let rendered: Vec<String> = args
                    .into_iter()
                    .map(|a| self.kind_to_tag_with_env(a, env).unwrap_or_else(|| "_".into()))
                    .collect();
                flatten_kind_app(head_tag, rendered, false)
            }
            Kind::Meta(_) => None,
        }
    }

    /// Infers kind-match evidence for pattern variable `var_idx` against `want` by walking
    /// `pat` top-down from its contextual kind `ctx_kind` (starting from the family's inferred
    /// parameter kind). Any promoted data constructor or type constructor in `pat` whose
    /// parameter kind already guarantees `want` (e.g. `(:&:) :: Atom d Constraint -> ...`)
    /// proves that a well-kinded matching argument has kind `want`.
    fn match_var_kind_in_pat(
        &self,
        pat: &Ty,
        ctx_kind: Option<&str>,
        var_idx: usize,
        want: &str,
    ) -> Option<Match> {
        let p = pat.strip_kind_sig();
        if let Ty::Gen(i) = p {
            if *i as usize == var_idx {
                return ctx_kind.filter(|pk| *pk != "_").map(|pk| match_kind(pk, want));
            }
            return None;
        }
        let (head, pargs) = p.split_apps();
        let Ty::Con(c) = head else {
            return None;
        };
        if pargs.is_empty() {
            return None;
        }
        let mut best: Option<Match> = None;
        let mut consider = |m: Option<Match>| -> Option<Match> {
            match m {
                Some(Match::No) => Some(Match::No),
                Some(Match::Yes) => {
                    best = Some(Match::Yes);
                    None
                }
                _ => None,
            }
        };
        if let Some((m, occ)) = c.rsplit_once('.') {
            if let Some(con) = occ.strip_prefix('\'') {
                if let Some(dc) = self.env.datacons.get(&format!("{m}.{con}")) {
                    let mut ty = &dc.scheme.ty;
                    while let Ty::Forall(_, _, b) | Ty::Qual(_, b) = ty {
                        ty = b;
                    }
                    let mut param_tys = Vec::with_capacity(dc.arity);
                    while param_tys.len() < dc.arity {
                        if let Some((arg_ty, res)) = ty.as_fun() {
                            param_tys.push(arg_ty);
                            ty = res;
                        } else {
                            break;
                        }
                    }
                    for (pa, pty) in pargs.iter().zip(param_tys.iter()) {
                        let tag = self.ty_to_kind_tag(pty);
                        let child_ctx = (tag != "_").then_some(tag.as_str());
                        if let Some(no) = consider(self.match_var_kind_in_pat(pa, child_ctx, var_idx, want)) {
                            return Some(no);
                        }
                    }
                    return best;
                }
            }
        }
        if let Some(fk) = self.kinds.tycons.get(c) {
            let (param_kinds, res_kind) = super::kinds::split_arrows(fk);
            let mut env = std::collections::HashMap::new();
            if let Some(ck) = ctx_kind {
                self.bind_kind_vars_from_tag(&res_kind, ck, &mut env);
            }
            for (pa, pk) in pargs.iter().zip(param_kinds.iter()) {
                let tag = self.kind_to_tag_with_env(pk, &env);
                if let Some(no) = consider(self.match_var_kind_in_pat(pa, tag.as_deref(), var_idx, want)) {
                    return Some(no);
                }
            }
        }
        best
    }

    /// One reduction step at the head of `t`, if it is a family application that can reduce.
    pub(super) fn reduce_head(&self, t: &Ty) -> Option<Ty> {
        self.reduce_head_with(t, true)
    }

    fn reduce_head_with(&self, t: &Ty, use_givens: bool) -> Option<Ty> {
        let r = self.reduce_head_once(t, use_givens);
        // A rigid variable equal to an application (see `skol_apps`) may match as that.
        if r.is_none() && !self.skol_apps.is_empty() {
            if let Some((name, args)) = self.family_app(t) {
                let expanded: Vec<Ty> = args.iter().map(|a| self.expand_skol_apps(&self.metas.zonk(a))).collect();
                if expanded != args {
                    return self.reduce_head_once(&Ty::apps(Ty::con(&name), expanded), use_givens);
                }
            }
        }
        r
    }

    fn reduce_head_once(&self, t: &Ty, use_givens: bool) -> Option<Ty> {
        let Some((name, args)) = self.family_app(t) else {
            return self.partial_family_reduce(t);
        };
        if let Some(r) = self.builtin_family(&name, &args, use_givens) {
            return Some(r);
        }
        let info: &FamilyInfo = self.env.families.get(&name)?;
        let arity = info.arity;
        // A closed family's equations are tried in order: an argument's unreduced type family
        // application (`Alt (HasFieldPred n l) r` against `Alt ('Just a) _`) may still match, so
        // it is stuck there rather than apart (a later equation would be chosen wrongly).
        let args: Vec<Ty> = args.iter().map(|a| self.metas.zonk(a)).collect();
        let type_family_app = |t: &Ty| {
            let (head, args) = t.split_apps();
            matches!(head, Ty::Con(c) if self.env.families.get(c).is_some_and(|f| !f.data && args.len() <= f.arity) && !self.is_data_family(c))
        };
        // A class's defaults come after the instances' own equations, and only when none of
        // those might still match: an argument not known yet, a type variable (its instance may
        // define the type: `SumEncoding a` stays as it is), or a family application not reduced
        // yet (it may still become one an instance's equation matches). A data family
        // application is generative, as decided as a constructor's (vector's `EqTest (Vector a)`).
        let class_param = |k: usize| info.assoc_params.as_ref().is_none_or(|ps| ps.get(k).is_some_and(|p| p.is_some()));
        let mut undecided = args[..arity.min(args.len())].iter().enumerate().any(|(k, a)| match a.split_apps().0 {
            Ty::Meta(_) => true,
            // Only a class parameter picks the instance (`F Int x` with `type F a b = b`).
            Ty::Skol(..) | Ty::Gen(_) | Ty::Bound(_) => class_param(k),
            Ty::Con(c) => self.env.families.contains_key(c) && !self.is_data_family(c),
            _ => false,
        });
        let mut inferred_param_kinds: Option<Vec<Option<String>>> = None;
        let mut stuck_earlier: Vec<&FamEqn> = Vec::new();
        for eqn in info.equations.iter().filter(|e| !e.default).chain(info.equations.iter().filter(|e| e.default)) {
            if eqn.default && undecided {
                return None;
            }
            let FamEqn { nvars, args: pats, rhs, kinds, .. } = eqn;
            if args.len() < pats.len() {
                continue;
            }
            let mut sub: Vec<Option<Ty>> = vec![None; *nvars as usize];
            let mut result = Match::Yes;
            for (k, (p, a)) in pats.iter().zip(&args[..pats.len()]).enumerate() {
                // A pattern annotated with a kind matches arguments of that kind only.
                if let Some(Some(want)) = kinds.get(k) {
                    let param_tag = inferred_param_kinds
                        .get_or_insert_with(|| self.infer_family_param_kind_tags(&name, &args))
                        .get(k)
                        .and_then(|o| o.as_deref());
                    let fallback = || match param_tag {
                        Some(pk) => match_kind(pk, want),
                        None => Match::Stuck,
                    };
                    let matched = match self.kind_name_of(a) {
                        Some(have) => match match_kind(&have, want) {
                            Match::Stuck => fallback(),
                            other => other,
                        },
                        None => fallback(),
                    };
                    match matched {
                        Match::Yes => {}
                        Match::No => {
                            result = Match::No;
                            break;
                        }
                        Match::Stuck => result = Match::Stuck,
                    }
                }
                let r = match_pat_with(p, a, &mut sub, &type_family_app);
                match r {
                    Match::Yes => {}
                    Match::No => {
                        result = Match::No;
                        break;
                    }
                    Match::Stuck => result = Match::Stuck,
                }
            }
            // A variable whose kind the equation/instance fixes matches types of that kind only
            // (`MkLink (sym :> sub)` with `sym :: Symbol` is not `MkLink (QueryParam' .. :> sub)`,
            // and `f :@@: _ = f` with `f :: Type` must not match `f :: a -> b` or polymorphic `f :: k`).
            if matches!(result, Match::Yes) {
                let kind_refined_closed = info.closed && !eqn.implicit_kinds.is_empty();
                for (var_idx, (k, t)) in eqn.var_kinds.iter().zip(&sub).enumerate() {
                    if let (Some(want), Some(t)) = (k, t) {
                        let mut param_match = || -> Option<Match> {
                            let param_tags = inferred_param_kinds
                                .get_or_insert_with(|| self.infer_family_param_kind_tags(&name, &args));
                            let mut best: Option<Match> = None;
                            for (pos, p) in pats.iter().enumerate() {
                                let pk = param_tags.get(pos).and_then(|o| o.as_deref());
                                match self.match_var_kind_in_pat(p, pk, var_idx, want) {
                                    Some(Match::No) => return Some(Match::No),
                                    Some(Match::Yes) => best = Some(Match::Yes),
                                    _ => {}
                                }
                            }
                            best
                        };
                        match self.var_kind_name(t) {
                            Some(have) => match match_kind(&have, want) {
                                Match::Yes => {}
                                Match::No => {
                                    result = Match::No;
                                    break;
                                }
                                Match::Stuck => match param_match() {
                                    Some(Match::Yes) => {}
                                    Some(Match::No) => {
                                        result = Match::No;
                                        break;
                                    }
                                    _ if kind_refined_closed => result = Match::Stuck,
                                    _ => {}
                                },
                            },
                            None => match param_match() {
                                Some(Match::Yes) => {}
                                Some(Match::No) => {
                                    result = Match::No;
                                    break;
                                }
                                _ if kind_refined_closed => result = Match::Stuck,
                                _ => {}
                            },
                        }
                    }
                }
            }
            if std::env::var_os("HSC_DEBUG_FAM").is_some() {
                eprintln!("family {name}: {pats:?} against {args:?}: {result:?}");
            }
            match result {
                Match::Yes => {
                    // GHC coincident overlap for closed type families: a stuck earlier equation
                    // only blocks `eqn` if it is incompatible with `eqn` (their LHSs unify with an
                    // MGU under which their RHSs differ). Compatible earlier equations (e.g.
                    // `Concat '[] '[] = '[]` before `Concat '[] ys = ys`) never block `eqn`.
                    if info.closed
                        && !stuck_earlier.iter().all(|prev| fam_eqns_compatible(prev, eqn))
                    {
                        return None;
                    }
                    if std::env::var_os("HSC_DEBUG_FAM").is_some() && sub.iter().any(|x| x.is_none()) {
                        eprintln!("family {name}: unbound pattern variable in {pats:?} for {args:?}");
                    }
                    let vals: Vec<Ty> = sub.into_iter().map(|x| x.unwrap_or(Ty::con("Builtin.?"))).collect();
                    let body = subst_gen(rhs, &vals);
                    let extra: Vec<Ty> = args[pats.len()..].to_vec();
                    return Some(Ty::apps(body, extra));
                }
                Match::Stuck if info.closed => {
                    stuck_earlier.push(eqn);
                    continue;
                }
                Match::Stuck => {
                    undecided = true;
                    continue;
                }
                Match::No => continue,
            }
        }
        // A data instance's representation (`R:HappyFamily21_1 a`, what `HappyFamily (Maybe a)`
        // reduces to) also matches type family equations written against its family application
        // (`type RepK (HappyFamily (Maybe a)) = ...`), matching `find_instance_checked`.
        if !info.data
            && self.env.families.values().any(|f| f.data)
            && args.iter().any(has_data_fam_rep)
        {
            let fam_args: Vec<Ty> = args.iter().map(|a| self.family_form(a)).collect();
            if fam_args != args {
                if let Some(res) = self.reduce_head_once(&Ty::apps(Ty::Con(name.clone()), fam_args), use_givens) {
                    return Some(res);
                }
            }
        }
        // Reflexive `Compare a a ~ 'EQ` for `Data.Type.Ord.Compare` when the arguments are
        // structurally equal and their kind is unknown or one of the built-in comparable kinds
        // (`Nat`/`Natural`, `Symbol`, `Char`). User-defined `Compare` instances for custom kinds
        // have already been tried in the equation loop above.
        if (name == "GHC.Internal.Data.Type.Ord.Compare" || name == "Data.Type.Ord.Compare") && args.len() >= 2 {
            let a0 = self.normalize_with(&args[0], use_givens);
            let a1 = self.normalize_with(&args[1], use_givens);
            if eq_ignoring_kind_sigs(&a0, &a1)
                && self.kind_name_of(&a0).is_none_or(|k| {
                    k == "_"
                        || is_builtin_natural_kind_con(&k)
                        || is_builtin_symbol_kind_con(&k)
                        || is_builtin_char_kind_con(&k)
                })
            {
                return Some(Ty::apps(Ty::Con("GHC.Types.'EQ".into()), args[2..].to_vec()));
            }
        }
        None
    }

    /// One reduction of a constraint family application (its arguments normalised first): the
    /// constraints it stands for, before they reduce further themselves. The wanted and the given
    /// side agree on these, so the evidence is the tuple of their dictionaries.
    pub(super) fn constraint_family_parts(&self, class: &str, args: &[Ty]) -> Option<Vec<super::types::Pred>> {
        let applied = Ty::apps(Ty::con(class), args.iter().map(|a| self.normalize(a)).collect());
        let reduced = self.reduce_head(&applied)?;
        Some(super::convert::ty_to_preds(&self.metas.zonk(&reduced)))
    }

    /// Reduces every reducible family application in a type, to a fixed point.
    pub fn normalize(&self, t: &Ty) -> Ty {
        self.normalize_with(t, true)
    }

    fn normalize_with(&self, t: &Ty, use_givens: bool) -> Ty {
        let t = self.metas.zonk(t);
        self.normalize_zonked_with(&t, 0, use_givens)
    }

    fn normalize_zonked(&self, t: &Ty, depth: usize) -> Ty {
        self.normalize_zonked_with(t, depth, true)
    }

    fn normalize_zonked_with(&self, t: &Ty, depth: usize, use_givens: bool) -> Ty {
        let rc = std::rc::Rc::new(t.clone());
        (*self.normalize_rc_with(&rc, depth, use_givens)).clone()
    }

    /// Whether the head of a type's application spine is a type family (or the type is one).
    fn family_headed(&self, t: &Ty) -> bool {
        matches!(t.spine_head(), Ty::Con(c) if self.env.families.contains_key(c))
    }

    /// `normalize_zonked_with` on a shared part: the same part when nothing in it reduces, so that a
    /// large type without families is neither copied nor compared.
    fn normalize_rc_with(&self, t: &std::rc::Rc<Ty>, depth: usize, use_givens: bool) -> std::rc::Rc<Ty> {
        use std::rc::Rc;
        if depth > 200 {
            return t.clone();
        }
        let headed = self.family_headed(t);
        if headed {
            if let Some(r) = self.reduce_head_with(t, use_givens) {
                return self.normalize_rc_with(&Rc::new(self.metas.zonk(&r)), depth + 1, use_givens);
            }
        }
        let n = match &**t {
            Ty::App(f, a) => {
                let (f2, a2) = (
                    self.normalize_rc_with(f, depth + 1, use_givens),
                    self.normalize_rc_with(a, depth + 1, use_givens),
                );
                if Rc::ptr_eq(&f2, f) && Rc::ptr_eq(&a2, a) {
                    t.clone()
                } else {
                    // With its arguments reduced, the application itself may reduce now
                    // (`IfM (Nothing ||? Nothing) c d`).
                    let n = Rc::new(Ty::App(f2, a2));
                    if headed {
                        if let Some(r) = self.reduce_head_with(&n, use_givens) {
                            return self.normalize_rc_with(&Rc::new(self.metas.zonk(&r)), depth + 1, use_givens);
                        }
                    }
                    n
                }
            }
            Ty::Forall(ids, ps, b) => {
                let ps2: Vec<super::types::Pred> = ps
                    .iter()
                    .map(|p| super::types::Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.normalize_zonked_with(a, depth + 1, use_givens)).collect(),
                    })
                    .collect();
                let b2 = self.normalize_rc_with(b, depth + 1, use_givens);
                if ps2 == *ps && Rc::ptr_eq(&b2, b) {
                    t.clone()
                } else {
                    Rc::new(Ty::Forall(ids.clone(), ps2, b2))
                }
            }
            Ty::ForallVis(id, b) => {
                let b2 = self.normalize_rc_with(b, depth + 1, use_givens);
                if Rc::ptr_eq(&b2, b) {
                    t.clone()
                } else {
                    Rc::new(Ty::ForallVis(*id, b2))
                }
            }
            Ty::Qual(ps, b) => {
                let ps2: Vec<super::types::Pred> = ps
                    .iter()
                    .map(|p| super::types::Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.normalize_zonked_with(a, depth + 1, use_givens)).collect(),
                    })
                    .collect();
                let b2 = self.normalize_rc_with(b, depth + 1, use_givens);
                if ps2 == *ps && Rc::ptr_eq(&b2, b) {
                    t.clone()
                } else {
                    Rc::new(Ty::Qual(ps2, b2))
                }
            }
            _ => t.clone(),
        };
        // A stuck family application that a given equality names (`Weights_ (Rep a) ~ L c` in a
        // context) stands for the other side.
        if use_givens && headed && !self.givens.is_empty() && self.family_app(&n).is_some() {
            if let Some(r) = self.given_family_equality(&n) {
                return self.normalize_rc_with(&Rc::new(r), depth + 1, use_givens);
            }
        }
        n
    }

    /// The other side of a given equality one of whose sides is the family application `t`.
    fn given_family_equality(&self, t: &Ty) -> Option<Ty> {
        if self.givens.is_empty() {
            return None;
        }
        // Compared with the applications rigid variables equal contracted (see `skol_apps`).
        let contracted = !self.skol_apps.is_empty();
        let t_buf;
        let t = if contracted {
            t_buf = self.contract_skol_apps(t);
            &t_buf
        } else {
            t
        };
        // Fast zero-allocation pass: return immediately on a direct non-family rewrite (or
        // direct shrinking family rewrite, which `normalize` will continue reducing). Only run
        // transitive BFS if `t` matches a non-shrinking family-to-family given equality (e.g.
        // `V a ~ V b` and `V a ~ V2` with `V b < V a`).
        let mut direct_neighbors: Vec<Ty> = Vec::new();
        let mut best_fam: Option<Ty> = None;
        for g in self.givens.iter().rev() {
            if !super::solve::is_eq_class(&g.pred.class) || g.pred.args.len() != 2 {
                continue;
            }
            let (mut a, mut b) = (self.metas.zonk(&g.pred.args[0]), self.metas.zonk(&g.pred.args[1]));
            if contracted {
                a = self.contract_skol_apps(&a);
                b = self.contract_skol_apps(&b);
            }
            if eq_ignoring_kind_sigs(&a, &b) {
                continue;
            }
            let other = if eq_ignoring_kind_sigs(&a, t) {
                &b
            } else if eq_ignoring_kind_sigs(&b, t) {
                &a
            } else {
                continue;
            };
            let mut rhs = if self.has_family(other) {
                self.normalize_zonked_with(other, 0, false)
            } else {
                other.clone()
            };
            if contracted {
                rhs = self.contract_skol_apps(&rhs);
            }
            if eq_ignoring_kind_sigs(&rhs, t) || contains_ty(&rhs, t) {
                continue;
            }
            if self.family_app(&rhs).is_none() {
                return Some(rhs);
            }
            if (ty_size(&rhs), &rhs) < (ty_size(t), t) {
                let better = match &best_fam {
                    None => true,
                    Some(prev) => (ty_size(&rhs), &rhs) < (ty_size(prev), prev),
                };
                if better {
                    best_fam = Some(rhs);
                }
            } else if direct_neighbors.len() < 16
                && !direct_neighbors.iter().any(|v| eq_ignoring_kind_sigs(v, other))
            {
                direct_neighbors.push(other.clone());
            }
        }
        if best_fam.is_some() || direct_neighbors.is_empty() {
            return best_fam;
        }
        let mut edges: Vec<(Ty, Ty)> = Vec::new();
        for g in self.givens.iter().rev() {
            if !super::solve::is_eq_class(&g.pred.class) || g.pred.args.len() != 2 {
                continue;
            }
            let (mut a, mut b) = (self.metas.zonk(&g.pred.args[0]), self.metas.zonk(&g.pred.args[1]));
            if contracted {
                a = self.contract_skol_apps(&a);
                b = self.contract_skol_apps(&b);
            }
            if !eq_ignoring_kind_sigs(&a, &b) {
                edges.push((a, b));
            }
        }
        if edges.len() < 2 {
            return None;
        }
        let mut visited: Vec<Ty> = Vec::with_capacity(direct_neighbors.len() + 1);
        visited.push(t.clone());
        let mut queue = std::collections::VecDeque::new();
        for n in direct_neighbors {
            visited.push(n.clone());
            queue.push_back(n);
        }
        while let Some(cur) = queue.pop_front() {
            for (a, b) in &edges {
                let other = if eq_ignoring_kind_sigs(a, &cur) {
                    b
                } else if eq_ignoring_kind_sigs(b, &cur) {
                    a
                } else {
                    continue;
                };
                if !visited.iter().any(|v| eq_ignoring_kind_sigs(v, other)) {
                    if visited.len() < 32 {
                        visited.push(other.clone());
                        queue.push_back(other.clone());
                    }
                }
                let mut rhs = if self.has_family(other) {
                    self.normalize_zonked_with(other, 0, false)
                } else {
                    other.clone()
                };
                if contracted {
                    rhs = self.contract_skol_apps(&rhs);
                }
                if eq_ignoring_kind_sigs(&rhs, t) || contains_ty(&rhs, t) {
                    continue;
                }
                if self.family_app(&rhs).is_none() {
                    return Some(rhs);
                }
                if (ty_size(&rhs), &rhs) < (ty_size(t), t) {
                    let better = match &best_fam {
                        None => true,
                        Some(prev) => (ty_size(&rhs), &rhs) < (ty_size(prev), prev),
                    };
                    if better {
                        best_fam = Some(rhs);
                    }
                }
            }
        }
        best_fam
    }

    /// Whether a (normalised) type still contains a family application.
    pub fn has_family(&self, t: &Ty) -> bool {
        if self.family_app(t).is_some() {
            return true;
        }
        match t {
            Ty::App(f, a) => self.has_family(f) || self.has_family(a),
            Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
                self.has_family(b) || ps.iter().any(|p| p.args.iter().any(|a| self.has_family(a)))
            }
            Ty::ForallVis(_, b) => self.has_family(b),
            _ => false,
        }
    }

    /// Whether a (normalised) type still contains a stuck closed type family application.
    pub(super) fn has_closed_family(&self, t: &Ty) -> bool {
        if let Some((name, _)) = self.family_app(t) {
            if self.env.families.get(&name).is_some_and(|f| f.closed && !f.data) {
                return true;
            }
        }
        match t {
            Ty::App(f, a) => self.has_closed_family(f) || self.has_closed_family(a),
            Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
                self.has_closed_family(b) || ps.iter().any(|p| p.args.iter().any(|a| self.has_closed_family(a)))
            }
            Ty::ForallVis(_, b) => self.has_closed_family(b),
            _ => false,
        }
    }

    /// Retries deferred equalities whose families can now reduce.
    pub fn retry_deferred(&mut self) -> TR<()> {
        let mut errs = Vec::new();
        self.retry_deferred_collecting(&mut errs);
        if !errs.is_empty() {
            let mut it = errs.into_iter();
            let first = it.next().unwrap();
            for e in it {
                self.record_error(e);
            }
            return Err(first);
        }
        Ok(())
    }

    /// Normalises the arguments of an equality given's side under the current givens without
    /// rewriting the root application by a given equality (so `G1: F (G a) ~ b` rewrites to
    /// `F (H a) ~ b` under `G2: G a ~ H a`, rather than collapsing `G1` into `b ~ b`).
    pub(super) fn normalize_eq_side(&self, t: &Ty) -> Ty {
        let z = self.metas.zonk(t);
        let (head, args) = z.split_apps();
        if args.is_empty() {
            return z;
        }
        let head2 = match head {
            Ty::Con(_) => head.clone(),
            other => self.normalize_zonked(other, 0),
        };
        let args2: Vec<Ty> = args.into_iter().map(|a| self.normalize_zonked(a, 0)).collect();
        let rebuilt = Ty::apps(head2, args2);
        if self.family_headed(&rebuilt) {
            if let Some(r) = self.reduce_head(&rebuilt) {
                return self.normalize_zonked(&self.metas.zonk(&r), 0);
            }
        }
        rebuilt
    }

    /// Retries deferred equalities, accumulating any unification errors into `errs` instead of
    /// stopping at the first failure.
    pub(super) fn retry_deferred_collecting(&mut self, errs: &mut Vec<super::TcError>) {
        if self.deferred_eqs.is_empty() {
            return;
        }
        for _ in 0..8 {
            if self.deferred_eqs.is_empty() {
                break;
            }
            let pending = std::mem::take(&mut self.deferred_eqs);
            let mut progress = false;
            for eq in pending {
                let has_local = !eq.givens.is_empty();
                let givens_mark = self.givens.len();
                let saved_skol = if has_local {
                    Some((
                        self.metas.skol_binds.clone(),
                        self.skol_kinds.clone(),
                        self.skol_kind_tys.clone(),
                    ))
                } else {
                    None
                };
                if has_local {
                    for p in &eq.givens {
                        self.add_given(super::Given {
                            pred: p.clone(),
                            ev: crate::core::Core::Con("Builtin.()".into(), vec![]),
                        });
                    }
                }
                let a2 = self.normalize(&eq.lhs);
                let b2 = self.normalize(&eq.rhs);
                if eq_ignoring_kind_sigs(&a2, &b2) {
                    progress = true;
                } else {
                    if std::env::var_os("HSC_DEBUG_DEFER").is_some() {
                        eprintln!(
                            "deferred: {} ~ {}  now  {} ~ {}",
                            self.show(&eq.lhs),
                            self.show(&eq.rhs),
                            self.show(&a2),
                            self.show(&b2)
                        );
                    }
                    // Unchanged since it was deferred: still stuck (only new information can help).
                    if a2 == eq.lhs && b2 == eq.rhs {
                        self.deferred_eqs.push(eq);
                    } else {
                        self.loc = eq.loc;
                        let before_len = self.deferred_eqs.len();
                        let res = if self.has_family(&a2) || self.has_family(&b2) {
                            // Still stuck, but an injective family can improve it (`SyntaxExprGhc t ~
                            // SyntaxExprGhc p` gives `t ~ p`); what stays stuck is deferred again.
                            self.unify_fam(&a2, &b2)
                        } else {
                            self.unify_at_raw(&a2, &b2)
                        };
                        if has_local {
                            for d in &mut self.deferred_eqs[before_len..] {
                                if d.givens.is_empty() {
                                    d.givens = eq.givens.clone();
                                }
                            }
                        }
                        if let Err(err) = res {
                            errs.push(err);
                        } else if self.deferred_eqs.len() == before_len {
                            progress = true;
                        }
                    }
                }
                if let Some((skol_binds, skol_kinds, skol_kind_tys)) = saved_skol {
                    self.givens.truncate(givens_mark);
                    self.metas.skol_binds = skol_binds;
                    self.skol_kinds = skol_kinds;
                    self.skol_kind_tys = skol_kind_tys;
                }
            }
            if !progress {
                break;
            }
        }
    }

    /// Registers a family from its declaration.
    pub fn register_family(&mut self, name: &str, arity: usize, closed: bool, data: bool) {
        self.metas.families.insert(name.to_string());
        // A SOURCE consumer may already have extended an open family declared in the
        // boot interface. Completing the declaration must retain those equations.
        if !closed && self.env.families.get(name).is_some_and(|f| !f.closed && f.arity == arity && f.data == data) {
            return;
        }
        self.env.families.insert(
            name.to_string(),
            FamilyInfo {
                arity,
                data,
                closed,
                equations: Vec::new(),
                injective: Vec::new(),
                assoc_params: None, assoc_class: None,
            },
        );
    }

    /// Validates that an associated family instance matches its enclosing class instance head,
    /// and rejects standalone top-level instances for associated families.
    pub fn check_assoc_instance_head(
        &mut self,
        name: &str,
        inst: Option<(&[TyVarBind], &[&Type])>,
        eq_args: &[Type],
        default: bool,
        loc: Loc,
    ) -> TR<()> {
        self.loc = loc;
        let Some(family) = self.env.families.get(name) else {
            return Ok(());
        };
        let Some(assoc_params) = family.assoc_params.clone() else {
            return Ok(());
        };
        let short_name = super::types::unqualify(name);
        let Some((binders, inst_args)) = inst else {
            if default {
                return Ok(());
            }
            return self.err(format!(
                "Associated family ‘{short_name}’ cannot have a standalone top-level instance\nDefine it inside an instance of its class instead."
            ));
        };
        let mut tvs: Vec<String> = binders.iter().map(|b| b.name.clone()).collect();
        let mut head_tys = Vec::with_capacity(inst_args.len());
        for a in inst_args {
            head_tys.push(self.convert_type(a, &mut tvs)?);
        }
        let mut wild = 0usize;
        let named_eq_args: Vec<Type> = eq_args.iter().map(|a| name_wildcards(a, &mut wild)).collect();
        let wild_start = tvs.len();
        let mut eq_tys = Vec::with_capacity(named_eq_args.len());
        for a in &named_eq_args {
            eq_tys.push(self.convert_type(a, &mut tvs)?);
        }
        let wild_gens: std::collections::HashSet<u32> = tvs
            .iter()
            .enumerate()
            .skip(wild_start)
            .filter(|(_, n)| n.starts_with("_wild"))
            .map(|(i, _)| i as u32)
            .collect();
        for (fam_pos, class_pos) in assoc_params.iter().enumerate() {
            let Some(cpos) = *class_pos else { continue };
            let (Some(inst_ty), Some(eq_ty)) = (head_tys.get(cpos), eq_tys.get(fam_pos)) else {
                continue;
            };
            if !assoc_arg_matches(inst_ty, eq_ty, &wild_gens) {
                return self.err(format!(
                    "Type indexes of associated family ‘{short_name}’ do not match class instance head\nExpected ‘{}’, got ‘{}’.",
                    self.show(inst_ty),
                    self.show(eq_ty),
                ));
            }
        }
        Ok(())
    }

    /// Adds an equation to a family, converting its patterns and right-hand side.
    pub fn add_family_equation(&mut self, name: &str, args: &[Type], rhs: &Type, loc: Loc) -> TR<()> {
        self.add_family_equation_as(name, args, rhs, loc, false)
    }

    /// An equation, `default` for a class's default of an associated type (see `FamEqn`).
    pub fn add_family_equation_as(&mut self, name: &str, args: &[Type], rhs: &Type, loc: Loc, default: bool) -> TR<()> {
        self.add_family_equation_kinded(name, args, rhs, loc, default, &std::collections::HashMap::new(), Vec::new())
    }

    /// An equation whose variables have the kinds `var_kinds` gives by name (those its instance
    /// fixes, see `FamEqn::var_kinds`) and whose family's implicit kind parameters have
    /// `implicit_kinds` (see `FamEqn::implicit_kinds`).
    pub fn add_family_equation_kinded(
        &mut self,
        name: &str,
        args: &[Type],
        rhs: &Type,
        loc: Loc,
        default: bool,
        var_kinds: &std::collections::HashMap<String, String>,
        implicit_kinds: Vec<Option<String>>,
    ) -> TR<()> {
        self.loc = loc;
        let Some(family) = self.env.families.get(name) else {
            return self.err(format!("‘{}’ is not a type family", super::types::unqualify(name)));
        };
        let (arity, data) = (family.arity, family.data);
        let short_name = super::types::unqualify(name);
        if default {
            let mut binders = std::collections::HashSet::new();
            for arg in args {
                let mut pattern = arg;
                while let Type::Sig(inner, _) = pattern {
                    pattern = inner;
                }
                match pattern {
                    Type::Wild(_) => {}
                    Type::Var(var, _) if binders.insert(var) => {}
                    _ => {
                        self.loc = arg.loc();
                        return self.err(format!(
                            "The default equation for ‘{short_name}’ requires distinct type variables on its left-hand side"
                        ));
                    }
                }
            }
        }
        let mut tvs = Vec::new();
        let mut pats = Vec::with_capacity(args.len());
        let mut kinds = Vec::with_capacity(args.len());
        // A wildcard in a pattern (`_ == _ = 'False`) is a variable of its own.
        let mut wild = 0usize;
        let args: Vec<Type> = args.iter().map(|a| name_wildcards(a, &mut wild)).collect();
        for a in &args {
            pats.push(self.convert_type(a, &mut tvs)?);
            kinds.push(self.annotated_kind_name(a));
        }
        let mut rhs_ty = self.convert_type(rhs, &mut tvs)?;
        let data_instance = matches!(rhs_ty.split_apps().0, Ty::Con(c) if super::types::unqualify(c).starts_with("R:"));
        if data_instance != data {
            let declaration = if data { "data family" } else { "type family" };
            let instance = if data_instance { "data instance" } else { "type instance" };
            return self.err(format!("The {instance} for ‘{short_name}’ conflicts with its {declaration} declaration"));
        }
        if !data && pats.len() != arity {
            return self.err(format!(
                "Wrong number of arguments in the equation for type family ‘{short_name}’\nThe declaration expects {arity}. This equation supplies {}.",
                pats.len()
            ));
        }
        if data && pats.len() < arity {
            return self.err(format!(
                "Wrong number of arguments in the data instance for ‘{short_name}’\nThe declaration expects at least {arity}. This instance supplies {}.",
                pats.len()
            ));
        }
        for (arg, pat) in args.iter().zip(&pats) {
            if let Some(application) = self.type_family_application(pat) {
                self.loc = arg.loc();
                return self.err(format!(
                    "The type family application ‘{}’ cannot appear on the left-hand side of an equation for ‘{short_name}’",
                    self.show(application)
                ));
            }
        }
        // An instance with more arguments than the family's parameters (`data family F a :: Type
        // -> Type` with `data instance F X b = ..`): the extra variables are eta-reduced away, as
        // GHC does, so that `F X` reduces on its own (`F X b = R b` becomes `F X = R`).
        while pats.len() > arity {
            let Some(Ty::Gen(i)) = pats.last().cloned() else { break };
            let Ty::App(f, a) = rhs_ty.clone() else { break };
            let mentions = |t: &Ty| mentions_gen(t, i);
            if *a != Ty::Gen(i) || mentions(&f) || pats[..pats.len() - 1].iter().any(|p| mentions(p)) {
                break;
            }
            pats.pop();
            kinds.pop();
            rhs_ty = (*f).clone();
        }
        let var_kinds: Vec<Option<String>> = tvs
            .iter()
            .map(|v| {
                var_kinds.get(v).and_then(|k| {
                    let s = self.sanitize_kind_tag(k);
                    (s != "_").then_some(s)
                })
            })
            .collect();
        let var_kinds = if var_kinds.iter().any(Option::is_some) { var_kinds } else { Vec::new() };
        let implicit_kinds: Vec<Option<String>> = implicit_kinds
            .into_iter()
            .map(|k| {
                k.and_then(|s| {
                    let s = self.sanitize_kind_tag(&s);
                    (s != "_").then_some(s)
                })
            })
            .collect();
        let implicit_kinds = if implicit_kinds.iter().any(Option::is_some) { implicit_kinds } else { Vec::new() };
        let implicit_kinds_compatible = |existing: &FamEqn| -> bool {
            existing.implicit_kinds.iter().zip(&implicit_kinds).all(|(a, b)| match (a, b) {
                (Some(ka), Some(kb)) => {
                    let ka = self.sanitize_kind_tag(ka);
                    let kb = self.sanitize_kind_tag(kb);
                    same_kind(&ka, &kb)
                }
                _ => true,
            })
        };
        let pat_kinds_compatible = |existing: &FamEqn, subst: &std::collections::HashMap<u32, Ty>| -> bool {
            let mut gen_kinds: std::collections::HashMap<u32, String> = std::collections::HashMap::new();
            let pairs = existing
                .var_kinds
                .iter()
                .enumerate()
                .map(|(i, k)| (i as u32, k))
                .chain(var_kinds.iter().enumerate().map(|(i, k)| (existing.nvars + i as u32, k)));
            for (var, want) in pairs {
                let Some(want) = want.as_deref() else { continue };
                let want = self.sanitize_kind_tag(want);
                if want == "_" {
                    continue;
                }
                let bound = apply_pat_subst(&Ty::Gen(var), subst);
                if let Ty::Gen(root) = bound {
                    if let Some(prev) = gen_kinds.get(&root) {
                        if !same_kind(prev, &want) {
                            return false;
                        }
                    } else {
                        gen_kinds.insert(root, want);
                    }
                } else if self.var_kind_name(&bound).is_some_and(|have| !same_kind(&have, &want)) {
                    return false;
                }
            }
            true
        };
        if let Some(info) = self.env.families.get(name) {
            if data {
                let new_rep = rhs_rep_head(&rhs_ty);
                for existing in &info.equations {
                    if new_rep.is_some() && new_rep == rhs_rep_head(&existing.rhs) {
                        continue;
                    }
                    if !implicit_kinds_compatible(existing) {
                        continue;
                    }
                    if let Some(subst) = self.patterns_unifier(&existing.args, &existing.kinds, existing.nvars, &pats, &kinds) {
                        if pat_kinds_compatible(existing, &subst) {
                            return self.err(format!("Conflicting family instance declarations for ‘{short_name}’"));
                        }
                    }
                }
            } else if !info.closed && !default {
                for existing in &info.equations {
                    if existing.default {
                        continue;
                    }
                    if !implicit_kinds_compatible(existing) {
                        continue;
                    }
                    if let Some(subst) = self.patterns_unifier(&existing.args, &existing.kinds, existing.nvars, &pats, &kinds) {
                        if !pat_kinds_compatible(existing, &subst) {
                            continue;
                        }
                        let old_rhs = apply_pat_subst(&existing.rhs, &subst);
                        let new_rhs = apply_pat_subst(&shift_gen(&rhs_ty, existing.nvars), &subst);
                        if old_rhs != new_rhs {
                            return self.err(format!("Conflicting family instance declarations for ‘{short_name}’"));
                        }
                    }
                }
            }
            if !data && !default && !info.injective.is_empty() {
                self.check_equation_injectivity(
                    name,
                    short_name,
                    info,
                    &pats,
                    &rhs_ty,
                    &implicit_kinds_compatible,
                    &pat_kinds_compatible,
                )?;
            }
        }
        let eqn = FamEqn {
            nvars: tvs.len() as u32,
            args: pats,
            rhs: rhs_ty,
            kinds,
            default,
            var_kinds,
            implicit_kinds,
        };
        if let Some(info) = self.env.families.get_mut(name) {
            info.equations.push(eqn);
        }
        Ok(())
    }

    /// Validates that a new equation for an injective type family satisfies GHC's
    /// `TypeFamilyDependencies` rules:
    /// 1. RHS cannot be headed by a type synonym family application.
    /// 2. If RHS is a bare type variable, every injective LHS argument must be a bare type variable.
    /// 3. Every type variable appearing in an injective LHS position must appear in an injective
    ///    position in the RHS.
    /// 4. If the RHS unifies with an earlier equation's RHS under substitution `S`, then `S` must
    ///    make all injective LHS arguments equal (unless shadowed by an earlier equation in a
    ///    closed type family).
    #[allow(clippy::too_many_arguments)]
    fn check_equation_injectivity(
        &self,
        _name: &str,
        short_name: &str,
        info: &FamilyInfo,
        pats: &[Ty],
        rhs: &Ty,
        implicit_kinds_compatible: &dyn Fn(&FamEqn) -> bool,
        pat_kinds_compatible: &dyn Fn(&FamEqn, &std::collections::HashMap<u32, Ty>) -> bool,
    ) -> TR<()> {
        let rhs_bare = rhs.strip_kind_sig();
        let (rhs_head, _) = rhs_bare.split_apps();
        if matches!(rhs_head, Ty::Con(c) if self.env.families.get(c).is_some_and(|f| !f.data)) {
            return self.err(format!(
                "Type family equation violates the family's injectivity annotation for ‘{short_name}’\nRHS of injective type family equation cannot be a type family application."
            ));
        }
        if matches!(rhs_bare, Ty::Gen(_)) {
            for &pos in &info.injective {
                if let Some(p) = pats.get(pos) {
                    if !matches!(p.strip_kind_sig(), Ty::Gen(_)) {
                        return self.err(format!(
                            "Type family equation violates the family's injectivity annotation for ‘{short_name}’\nRHS is a bare type variable, so injective LHS patterns must be bare type variables."
                        ));
                    }
                }
            }
        }
        // Every type variable in an injective LHS argument must be determined by the RHS.
        let mut rhs_inj_vars = std::collections::HashSet::new();
        self.collect_injective_gens(rhs_bare, &mut rhs_inj_vars);
        for &pos in &info.injective {
            if let Some(p) = pats.get(pos) {
                let mut lhs_vars = std::collections::HashSet::new();
                collect_all_gens(p, &mut lhs_vars);
                if lhs_vars.iter().any(|v| !rhs_inj_vars.contains(v)) {
                    return self.err(format!(
                        "Type family equation violates the family's injectivity annotation for ‘{short_name}’\nType variable in injective LHS position is not determined by the RHS."
                    ));
                }
            }
        }
        // Pairwise check against all existing equations.
        let mut fresh_wild = info.equations.iter().map(|e| e.nvars).max().unwrap_or(0) + 1000;
        for existing in &info.equations {
            if existing.default || !implicit_kinds_compatible(existing) {
                continue;
            }
            let shifted_rhs = shift_gen(rhs, existing.nvars);
            let mut subst = std::collections::HashMap::new();
            if !self.unify_rhs_injective(&existing.rhs, &shifted_rhs, &mut subst, &mut fresh_wild) {
                continue;
            }
            if !pat_kinds_compatible(existing, &subst) {
                continue;
            }
            let injective_lhs_equal = info.injective.iter().all(|&pos| {
                let Some(old_p) = existing.args.get(pos) else { return true };
                let Some(new_p) = pats.get(pos) else { return true };
                let old_inst = apply_pat_subst(old_p, &subst);
                let new_inst = apply_pat_subst(&shift_gen(new_p, existing.nvars), &subst);
                old_inst.strip_kind_sig() == new_inst.strip_kind_sig()
            });
            if injective_lhs_equal {
                continue;
            }
            if info.closed {
                // In a closed family, if an earlier equation matches the instantiated new LHS,
                // then this equation is unreachable on those inputs and cannot violate injectivity.
                let new_lhs_inst: Vec<Ty> = pats
                    .iter()
                    .map(|p| apply_pat_subst(&shift_gen(p, existing.nvars), &subst))
                    .collect();
                let shadowed = info.equations.iter().any(|earlier| {
                    if earlier.default || earlier.args.len() != new_lhs_inst.len() {
                        return false;
                    }
                    let mut msub = vec![None; earlier.nvars as usize];
                    earlier.args.iter().zip(&new_lhs_inst).all(|(ep, arg)| {
                        matches!(match_pat(ep, arg, &mut msub), Match::Yes)
                    })
                });
                if shadowed {
                    continue;
                }
            }
            return self.err(format!(
                "Type family equation violates the family's injectivity annotation for ‘{short_name}’"
            ));
        }
        Ok(())
    }

    fn collect_injective_gens(&self, t: &Ty, out: &mut std::collections::HashSet<u32>) {
        let t = t.strip_kind_sig();
        match t {
            Ty::Gen(g) => {
                out.insert(*g);
            }
            Ty::App(..) => {
                let (head, args) = t.split_apps();
                if let Ty::Con(c) = head.strip_kind_sig() {
                    if let Some(fam) = self.env.families.get(c) {
                        if !fam.data {
                            for &pos in &fam.injective {
                                if let Some(a) = args.get(pos) {
                                    self.collect_injective_gens(a, out);
                                }
                            }
                            return;
                        }
                    }
                }
                self.collect_injective_gens(head, out);
                for a in args {
                    self.collect_injective_gens(a, out);
                }
            }
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                for p in ps {
                    for a in &p.args {
                        self.collect_injective_gens(a, out);
                    }
                }
                self.collect_injective_gens(b, out);
            }
            Ty::ForallVis(_, b) => self.collect_injective_gens(b, out),
            _ => {}
        }
    }

    fn unify_rhs_injective(
        &self,
        a: &Ty,
        b: &Ty,
        subst: &mut std::collections::HashMap<u32, Ty>,
        fresh: &mut u32,
    ) -> bool {
        let a = deref_pat(a, subst);
        let b = deref_pat(b, subst);
        let a0 = a.strip_kind_sig();
        let b0 = b.strip_kind_sig();
        if a0 == b0 {
            return true;
        }
        let is_non_data_fam = |t: &Ty| -> bool {
            matches!(t.split_apps().0.strip_kind_sig(), Ty::Con(c) if self.env.families.get(c).is_some_and(|f| !f.data))
        };
        if is_non_data_fam(a0) || is_non_data_fam(b0) {
            // A stuck type synonym family call could reduce to anything; treat conservatively as unifiable.
            if let Ty::Gen(v) = a0 {
                let w = Ty::Gen(*fresh);
                *fresh += 1;
                subst.insert(*v, w);
            } else if let Ty::Gen(v) = b0 {
                let w = Ty::Gen(*fresh);
                *fresh += 1;
                subst.insert(*v, w);
            }
            return true;
        }
        match (a0, b0) {
            (Ty::Gen(v), t) | (t, Ty::Gen(v)) => {
                if occurs_pat(*v, t, subst) {
                    false
                } else {
                    subst.insert(*v, t.clone());
                    true
                }
            }
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                self.unify_rhs_injective(f1, f2, subst, fresh)
                    && self.unify_rhs_injective(a1, a2, subst, fresh)
            }
            (Ty::Con(c1), Ty::Con(c2)) => c1 == c2,
            (Ty::Con(c), Ty::App(f, m)) | (Ty::App(f, m), Ty::Con(c))
                if c == super::types::ARROW
                    && matches!(deref_pat(f, subst).strip_kind_sig(), Ty::Con(fc) if fc == super::types::FUN) =>
            {
                self.unify_rhs_injective(m, &Ty::con(super::types::MULT_MANY), subst, fresh)
            }
            _ => false,
        }
    }

    /// Find a type synonym family in a pattern. Data families can appear in patterns.
    fn type_family_application<'t>(&self, t: &'t Ty) -> Option<&'t Ty> {
        let (head, args) = t.split_apps();
        if matches!(head, Ty::Con(name) if self.env.families.get(name).is_some_and(|family| !family.data)) {
            return Some(t);
        }
        args.into_iter().find_map(|arg| self.type_family_application(arg))
    }
}

fn collect_all_gens(t: &Ty, out: &mut std::collections::HashSet<u32>) {
    match t {
        Ty::Gen(g) => {
            out.insert(*g);
        }
        Ty::App(f, a) => {
            collect_all_gens(f, out);
            collect_all_gens(a, out);
        }
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            for p in ps {
                for a in &p.args {
                    collect_all_gens(a, out);
                }
            }
            collect_all_gens(b, out);
        }
        Ty::ForallVis(_, b) => collect_all_gens(b, out),
        _ => {}
    }
}

fn rhs_rep_head(t: &Ty) -> Option<&str> {
    match t.split_apps().0 {
        Ty::Con(c) if super::types::unqualify(c).starts_with("R:") => Some(c.as_str()),
        _ => None,
    }
}

fn assoc_arg_matches(inst_ty: &Ty, eq_ty: &Ty, wild_gens: &std::collections::HashSet<u32>) -> bool {
    if let Ty::Gen(g) = eq_ty {
        if wild_gens.contains(g) {
            return matches!(inst_ty, Ty::Gen(_));
        }
    }
    match (inst_ty, eq_ty) {
        (Ty::App(f1, a1), Ty::App(f2, a2)) => assoc_arg_matches(f1, f2, wild_gens) && assoc_arg_matches(a1, a2, wild_gens),
        _ => inst_ty == eq_ty,
    }
}

fn shift_gen(t: &Ty, shift: u32) -> Ty {
    match t {
        Ty::Gen(g) => Ty::Gen(g + shift),
        Ty::App(f, a) => Ty::app(shift_gen(f, shift), shift_gen(a, shift)),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| shift_gen(a, shift)).collect(),
                })
                .collect(),
            std::rc::Rc::new(shift_gen(b, shift)),
        ),
        Ty::Forall(vs, ps, b) => Ty::Forall(
            vs.clone(),
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| shift_gen(a, shift)).collect(),
                })
                .collect(),
            std::rc::Rc::new(shift_gen(b, shift)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, std::rc::Rc::new(shift_gen(b, shift))),
        other => other.clone(),
    }
}

fn deref_pat(t: &Ty, subst: &std::collections::HashMap<u32, Ty>) -> Ty {
    let mut cur = t.clone();
    while let Ty::Gen(v) = cur {
        let Some(next) = subst.get(&v) else { break };
        cur = next.clone();
    }
    cur
}

fn occurs_pat(v: u32, t: &Ty, subst: &std::collections::HashMap<u32, Ty>) -> bool {
    match deref_pat(t, subst) {
        Ty::Gen(w) => w == v,
        Ty::App(f, a) => occurs_pat(v, &f, subst) || occurs_pat(v, &a, subst),
        _ => false,
    }
}

fn unify_pat(a: &Ty, b: &Ty, subst: &mut std::collections::HashMap<u32, Ty>) -> bool {
    let a = deref_pat(a, subst);
    let b = deref_pat(b, subst);
    if a == b {
        return true;
    }
    match (&a, &b) {
        (Ty::Gen(v), t) | (t, Ty::Gen(v)) => {
            if occurs_pat(*v, t, subst) {
                false
            } else {
                subst.insert(*v, t.clone());
                true
            }
        }
        (Ty::App(f1, a1), Ty::App(f2, a2)) => unify_pat(f1, f2, subst) && unify_pat(a1, a2, subst),
        (Ty::Con(c1), Ty::Con(c2)) => c1 == c2,
        (Ty::Con(c), Ty::App(f, m)) | (Ty::App(f, m), Ty::Con(c))
            if c == super::types::ARROW
                && matches!(deref_pat(f, subst), Ty::Con(fc) if fc == super::types::FUN) =>
        {
            unify_pat(m, &Ty::con(super::types::MULT_MANY), subst)
        }
        _ => false,
    }
}

impl Checker {
    fn patterns_unifier(
        &self,
        old_args: &[Ty],
        old_kinds: &[Option<String>],
        old_nvars: u32,
        new_args: &[Ty],
        new_kinds: &[Option<String>],
    ) -> Option<std::collections::HashMap<u32, Ty>> {
        let n = old_args.len().min(new_args.len());
        for i in 0..n {
            if let (Some(k1), Some(k2)) = (
                old_kinds.get(i).and_then(|k| k.as_deref()),
                new_kinds.get(i).and_then(|k| k.as_deref()),
            ) {
                let k1 = self.sanitize_kind_tag(k1);
                let k2 = self.sanitize_kind_tag(k2);
                if !same_kind(&k1, &k2) {
                    return None;
                }
            }
        }
        let mut subst = std::collections::HashMap::new();
        for i in 0..n {
            let shifted = shift_gen(&new_args[i], old_nvars);
            if !unify_pat(&old_args[i], &shifted, &mut subst) {
                return None;
            }
        }
        Some(subst)
    }

    /// Converts a kind constructor name to a generative kind tag, returning `None` for type
    /// families, unexpanded type synonyms, and raw arrow constructors (which are not generative
    /// standalone kind tags).
    pub(super) fn generative_kind_con(&self, c: &str) -> Option<String> {
        if self.env.families.contains_key(c) {
            return None;
        }
        let norm = normalize_kind_con(c);
        if norm == "Type" || norm == "GHC.Types.Constraint" {
            return Some(norm);
        }
        if is_arrow_con(c) || is_fun_con(c) || self.env.synonyms.contains_key(c) {
            return None;
        }
        Some(norm)
    }

    /// Replaces any non-generative kind constructor (type family or unexpanded synonym) inside a
    /// structural kind tag with `"_"`.
    pub(super) fn sanitize_kind_tag(&self, tag: &str) -> String {
        if tag == "_" || tag == "->" {
            return tag.to_string();
        }
        if let Some(tail) = tag.strip_prefix("->:") {
            return format!("->:{}", self.sanitize_kind_tag(tail));
        }
        if let Some(parts) = split_kind_app(tag) {
            let h = self.sanitize_kind_tag(parts[0]);
            if h == "_" {
                return "_".into();
            }
            let args: Vec<String> = parts[1..].iter().map(|p| self.sanitize_kind_tag(p)).collect();
            return flatten_kind_app(h, args, false).unwrap_or_else(|| "_".into());
        }
        self.generative_kind_con(tag).unwrap_or_else(|| "_".into())
    }

    /// A structural kind tag from an explicit kind annotation `(p :: k)`: concrete generative
    /// constructors keep their global name (`GHC.Types.Constraint`), arrow kinds encode their
    /// spine (`k -> Constraint` is `"->:GHC.Types.Constraint"`, `k1 -> k2 -> k3` is `"->:->:_"`),
    /// and applied kinds encode head and arguments (`Method f Request` is `"@(Method _ 'Request)"`).
    /// Type families and unexpanded synonyms yield `None` (or `"_"` inside compound tags).
    pub(super) fn annotated_kind_name(&self, t: &Type) -> Option<String> {
        let Type::Sig(_, k) = t else { return None };
        fn go(tc: &Checker, k: &Type, allow_partial_arrow: bool) -> Option<String> {
            match k {
                Type::Con(q, _) => {
                    let name = super::convert::global_tycon_name(q);
                    if tc.env.families.contains_key(&name) {
                        return None;
                    }
                    let norm = normalize_kind_con(&name);
                    if norm == "Type" || norm == "GHC.Types.Constraint" {
                        return Some(norm);
                    }
                    if is_arrow_con(&name) {
                        return allow_partial_arrow.then(|| super::types::ARROW.to_string());
                    }
                    if is_fun_con(&name) {
                        return allow_partial_arrow.then(|| super::types::FUN.to_string());
                    }
                    if let Some(syn) = tc.env.synonyms.get(&name) {
                        if syn.nparams == 0 {
                            let tag = tc.ty_to_kind_tag_inner(&syn.rhs, allow_partial_arrow);
                            return (tag != "_").then_some(tag);
                        }
                        return None;
                    }
                    Some(norm)
                }
                Type::Fun(_, res) | Type::MultFun(_, _, res) => {
                    let tail = go(tc, res, false).unwrap_or_else(|| "_".into());
                    Some(format!("->:{tail}"))
                }
                Type::App(..) => {
                    let mut cur = k;
                    let mut args = Vec::new();
                    loop {
                        match cur {
                            Type::App(f, a) => {
                                args.push(a.as_ref());
                                cur = f.as_ref();
                            }
                            Type::Sig(inner, _) => cur = inner.as_ref(),
                            _ => break,
                        }
                    }
                    args.reverse();
                    let h = go(tc, cur, true)?;
                    let rendered: Vec<String> = args
                        .into_iter()
                        .map(|a| go(tc, a, false).unwrap_or_else(|| "_".into()))
                        .collect();
                    flatten_kind_app(h, rendered, allow_partial_arrow)
                }
                Type::List(e, _) => {
                    Some(format!("@(Builtin.[] {})", go(tc, e, false).unwrap_or_else(|| "_".into())))
                }
                Type::Tuple(ts, _) if !ts.is_empty() => {
                    let con = format!("Builtin.({})", ",".repeat(ts.len() - 1));
                    let rendered: Vec<String> = ts
                        .iter()
                        .map(|a| go(tc, a, false).unwrap_or_else(|| "_".into()))
                        .collect();
                    Some(format!("@({con} {})", rendered.join(" ")))
                }
                Type::Sig(inner, _) => go(tc, inner, allow_partial_arrow),
                _ => None,
            }
        }
        go(self, k, false)
    }

    fn ty_to_kind_tag_inner(&self, t: &Ty, allow_partial_arrow: bool) -> String {
        let mut cur = t;
        let mut args = Vec::new();
        loop {
            match cur {
                Ty::Forall(_, _, b) | Ty::Qual(_, b) => cur = b.as_ref(),
                Ty::ForallVis(_, b) if args.is_empty() => {
                    return format!("->:{}", self.ty_to_kind_tag(b));
                }
                Ty::ForallVis(_, b) => cur = b.as_ref(),
                _ => {
                    if let Some((inner, _)) = cur.as_kind_sig() {
                        cur = inner;
                    } else if args.is_empty() && cur.as_fun().is_some() {
                        let (_, res) = cur.as_fun().unwrap();
                        return format!("->:{}", self.ty_to_kind_tag(res));
                    } else if let Ty::App(f, a) = cur {
                        args.push(a.as_ref());
                        cur = f.as_ref();
                    } else {
                        break;
                    }
                }
            }
        }
        args.reverse();
        if let Ty::Con(c) = cur {
            if args.len() == 1 {
                let is_type_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.TYPE" | "GHC.Types.TYPE" | "GHC.Internal.Types.TYPE" | "GHC.Internal.Prim.TYPE"
                );
                let is_constraint_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.CONSTRAINT"
                        | "GHC.Types.CONSTRAINT"
                        | "GHC.Internal.Types.CONSTRAINT"
                        | "GHC.Internal.Prim.CONSTRAINT"
                );
                if is_type_lev || is_constraint_lev {
                    if let Some(rep) = ty_lifted_rep(args[0]) {
                        if rep {
                            return if is_type_lev {
                                "Type".into()
                            } else {
                                "GHC.Types.Constraint".into()
                            };
                        }
                    } else {
                        return "_".into();
                    }
                }
            }
        }
        let head_tag = match cur {
            Ty::Con(c) => {
                if (allow_partial_arrow || !args.is_empty()) && is_arrow_con(c) {
                    super::types::ARROW.to_string()
                } else if (allow_partial_arrow || !args.is_empty()) && is_fun_con(c) {
                    super::types::FUN.to_string()
                } else {
                    self.generative_kind_con(c).unwrap_or_else(|| "_".into())
                }
            }
            _ => "_".into(),
        };
        if args.is_empty() {
            head_tag
        } else if head_tag == "_" {
            "_".into()
        } else {
            let rendered: Vec<String> = args.into_iter().map(|a| self.ty_to_kind_tag(a)).collect();
            flatten_kind_app(head_tag, rendered, allow_partial_arrow).unwrap_or_else(|| "_".into())
        }
    }

    pub(super) fn ty_to_kind_tag(&self, t: &Ty) -> String {
        self.ty_to_kind_tag_inner(t, false)
    }

    /// Converts a resolved `Kind` into a structural kind tag (`None` for polymorphic metas/vars
    /// or non-generative heads such as type families and unexpanded synonyms).
    pub(super) fn kind_to_tag(&self, k: &super::kinds::Kind) -> Option<String> {
        use super::kinds::Kind;
        match k {
            Kind::Star => Some("Type".into()),
            Kind::Con(c) => self.generative_kind_con(c),
            Kind::Arr(_, b) => Some(format!("->:{}", self.kind_to_tag(b).unwrap_or_else(|| "_".into()))),
            Kind::Forall(_, b) => self.kind_to_tag(b),
            Kind::App(..) => {
                if let Some(rep) = super::kinds::runtime_rep_of_kind(k) {
                    if rep == "BoxedRep Lifted" {
                        return Some("Type".into());
                    }
                }
                let mut cur = k;
                let mut args = Vec::new();
                while let Kind::App(f, a) = cur {
                    args.push(a.as_ref());
                    cur = f.as_ref();
                }
                args.reverse();
                let Kind::Con(c) = cur else { return None };
                let is_type_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.TYPE"
                        | "GHC.Types.TYPE"
                        | "GHC.Internal.Types.TYPE"
                        | "GHC.Internal.Prim.TYPE"
                );
                let is_constraint_lev = matches!(
                    c.as_str(),
                    "GHC.Prim.CONSTRAINT"
                        | "GHC.Types.CONSTRAINT"
                        | "GHC.Internal.Types.CONSTRAINT"
                        | "GHC.Internal.Prim.CONSTRAINT"
                );
                if is_constraint_lev && args.len() == 1 {
                    if super::kinds::is_lifted_rep(args[0]) {
                        return Some("GHC.Types.Constraint".into());
                    }
                    return None;
                }
                if is_type_lev && super::kinds::runtime_rep_of_kind(k).is_none() {
                    return None;
                }
                let head = if is_arrow_con(c) {
                    super::types::ARROW.to_string()
                } else if is_fun_con(c) {
                    super::types::FUN.to_string()
                } else {
                    self.generative_kind_con(c)?
                };
                let rendered: Vec<String> = args
                    .into_iter()
                    .map(|a| self.kind_to_tag(a).unwrap_or_else(|| "_".into()))
                    .collect();
                flatten_kind_app(head, rendered, false)
            }
            Kind::Meta(_) | Kind::Gen(_) | Kind::Bound(_) => None,
        }
    }
}

/// Structural kind tag of a built-in promoted data constructor (`'[]`, `':`, `'()`, `'(,)`, ...)
/// applied to `nargs` type arguments.
pub(super) fn promoted_builtin_kind_tag(c: &str, nargs: usize) -> Option<String> {
    if c == "Builtin.'[]" {
        return (nargs == 0).then(|| "@(Builtin.[] _)".into());
    }
    if c == "Builtin.':" {
        return (nargs <= 2).then(|| format!("{}@(Builtin.[] _)", "->:".repeat(2 - nargs)));
    }
    if c == "Builtin.'()" {
        return (nargs == 0).then(|| "Builtin.()".into());
    }
    if let Some(inner) = c.strip_prefix("Builtin.'(").and_then(|r| r.strip_suffix(')')) {
        if !inner.is_empty() && inner.chars().all(|ch| ch == ',') {
            let n = inner.len() + 1;
            if nargs <= n {
                let con = format!("Builtin.({})", ",".repeat(n - 1));
                let wilds = vec!["_"; n].join(" ");
                return Some(format!("{}@({con} {wilds})", "->:".repeat(n - nargs)));
            }
        }
    }
    None
}

fn is_arrow_con(name: &str) -> bool {
    name == super::types::ARROW || name == "GHC.Types.->" || name == "->"
}

fn is_fun_con(name: &str) -> bool {
    name == super::types::FUN || name == "Builtin.FUN"
}

fn flatten_kind_app(h: String, rendered: Vec<String>, allow_partial_arrow: bool) -> Option<String> {
    let mut head = h;
    let mut all_args = Vec::new();
    while let Some(parts) = split_kind_app(&head) {
        let new_head = parts[0].to_string();
        let mut rest: Vec<String> = parts[1..].iter().map(|s| (*s).to_string()).collect();
        rest.extend(all_args);
        all_args = rest;
        head = new_head;
    }
    all_args.extend(rendered);
    if head == "_" || head.starts_with("->:") {
        return None;
    }
    if is_arrow_con(&head) {
        if all_args.len() == 2 {
            return Some(format!("->:{}", all_args.last().unwrap()));
        }
        return (allow_partial_arrow && all_args.len() < 2).then(|| {
            if all_args.is_empty() {
                super::types::ARROW.to_string()
            } else {
                format!("@({} {})", super::types::ARROW, all_args.join(" "))
            }
        });
    }
    if is_fun_con(&head) {
        if all_args.len() == 3 {
            return Some(format!("->:{}", all_args.last().unwrap()));
        }
        return (allow_partial_arrow && all_args.len() < 3).then(|| {
            if all_args.is_empty() {
                super::types::FUN.to_string()
            } else {
                format!("@({} {})", super::types::FUN, all_args.join(" "))
            }
        });
    }
    if matches!(
        head.as_str(),
        "GHC.Prim.TYPE" | "GHC.Types.TYPE" | "GHC.Internal.Types.TYPE" | "GHC.Internal.Prim.TYPE"
    ) && all_args.len() == 1
        && is_lifted_rep_kind_tag(&all_args[0])
    {
        return Some("Type".into());
    }
    if matches!(
        head.as_str(),
        "GHC.Prim.CONSTRAINT"
            | "GHC.Types.CONSTRAINT"
            | "GHC.Internal.Types.CONSTRAINT"
            | "GHC.Internal.Prim.CONSTRAINT"
    ) && all_args.len() == 1
        && is_lifted_rep_kind_tag(&all_args[0])
    {
        return Some("GHC.Types.Constraint".into());
    }
    if all_args.is_empty() {
        Some(head)
    } else {
        Some(format!("@({head} {})", all_args.join(" ")))
    }
}

fn is_lifted_rep_kind_tag(tag: &str) -> bool {
    let bare = tag.rsplit('.').next().unwrap_or(tag).trim_start_matches('\'');
    if bare == "LiftedRep" {
        return true;
    }
    if let Some(parts) = split_kind_app(tag) {
        if parts.len() == 2 {
            let b = parts[0].rsplit('.').next().unwrap_or(parts[0]).trim_start_matches('\'');
            let l = parts[1].rsplit('.').next().unwrap_or(parts[1]).trim_start_matches('\'');
            return b == "BoxedRep" && l == "Lifted";
        }
    }
    false
}

fn apply_pat_subst(t: &Ty, subst: &std::collections::HashMap<u32, Ty>) -> Ty {
    match deref_pat(t, subst) {
        Ty::App(f, a) => {
            let f = apply_pat_subst(&f, subst);
            let a = apply_pat_subst(&a, subst);
            if matches!(&f, Ty::Con(c) if c == super::types::FUN) && a.is_mult_many() {
                Ty::con(super::types::ARROW)
            } else {
                Ty::app(f, a)
            }
        }
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| apply_pat_subst(a, subst)).collect(),
                })
                .collect(),
            std::rc::Rc::new(apply_pat_subst(&b, subst)),
        ),
        Ty::Forall(vs, ps, b) => Ty::Forall(
            vs,
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| apply_pat_subst(a, subst)).collect(),
                })
                .collect(),
            std::rc::Rc::new(apply_pat_subst(&b, subst)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(id, std::rc::Rc::new(apply_pat_subst(&b, subst))),
        other => other,
    }
}

fn is_builtin_type_kind_con(name: &str) -> bool {
    matches!(
        name,
        "Type"
            | "*"
            | "★"
            | "GHC.Types.Type"
            | "Data.Kind.Type"
            | "GHC.Types.*"
            | "Builtin.Type"
            | "Builtin.*"
            | "GHC.Exts.Type"
            | "GHC.Internal.Types.Type"
            | "GHC.Internal.Types.*"
    )
}

fn is_builtin_constraint_kind_con(name: &str) -> bool {
    matches!(
        name,
        "Constraint"
            | "GHC.Types.Constraint"
            | "Data.Kind.Constraint"
            | "Builtin.Constraint"
            | "GHC.Exts.Constraint"
            | "GHC.Internal.Types.Constraint"
    )
}

fn normalize_kind_con(name: &str) -> String {
    if is_builtin_constraint_kind_con(name) {
        "GHC.Types.Constraint".into()
    } else if is_builtin_type_kind_con(name) {
        "Type".into()
    } else {
        name.to_string()
    }
}

/// Checks whether a `RuntimeRep` type argument to `TYPE`/`CONSTRAINT` is known to be lifted
/// (`Some(true)`), another concrete representation (`Some(false)`), or polymorphic (`None`).
fn ty_lifted_rep(t: &Ty) -> Option<bool> {
    let t = t.strip_kind_sig();
    let (head, args) = t.split_apps();
    let Ty::Con(c) = head else {
        return None;
    };
    let occ = super::types::unqualify(c);
    let occ = occ.strip_prefix('\'').unwrap_or(occ);
    if occ == "LiftedRep" && args.is_empty() {
        return Some(true);
    }
    if occ == "BoxedRep" && args.len() == 1 {
        let arg = args[0].strip_kind_sig();
        if let Ty::Con(lev) = arg {
            let lo = super::types::unqualify(lev);
            let lo = lo.strip_prefix('\'').unwrap_or(lo);
            return Some(lo == "Lifted");
        }
        return None;
    }
    Some(false)
}

fn split_kind_app(s: &str) -> Option<Vec<&str>> {
    let inner = s.strip_prefix("@(")?.strip_suffix(')')?;
    let mut parts = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (i, ch) in inner.char_indices() {
        match ch {
            '(' => depth += 1,
            ')' => depth = depth.saturating_sub(1),
            ' ' if depth == 0 => {
                if i > start {
                    parts.push(&inner[start..i]);
                }
                start = i + 1;
            }
            _ => {}
        }
    }
    if start < inner.len() {
        parts.push(&inner[start..]);
    }
    (!parts.is_empty()).then_some(parts)
}

/// Whether a type mentions the quantified variable `Gen(i)`.
pub(super) fn mentions_gen(t: &Ty, i: u32) -> bool {
    match t {
        Ty::Gen(j) => *j == i,
        Ty::App(f, a) => mentions_gen(f, i) || mentions_gen(a, i),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            ps.iter().any(|p| p.args.iter().any(|a| mentions_gen(a, i))) || mentions_gen(b, i)
        }
        Ty::ForallVis(_, b) => mentions_gen(b, i),
        _ => false,
    }
}

/// Unused helper kept for symmetry with `Metas` users.
#[allow(dead_code)]
fn zonk_with(m: &Metas, t: &Ty) -> Ty {
    m.zonk(t)
}

/// Whether two kind tags are compatible (Type is named in several modules, arrow spines
/// `"->:..."` and applied kinds `"@(K a1 ...)"` match componentwise with `"_"` standing for a
/// polymorphic kind variable).
/// Three-way directional kind matching for type family patterns: a wildcard `_` in `want`
/// matches anything, whereas `_` in `have` against a concrete `want` is `Match::Stuck`
/// (not `Match::Yes`, so an earlier closed-family equation does not fire prematurely).
pub(super) fn match_kind(have: &str, want: &str) -> Match {
    if want == "_" {
        return Match::Yes;
    }
    if have == "_" {
        return Match::Stuck;
    }
    if let (Some(ta), Some(tb)) = (have.strip_prefix("->:"), want.strip_prefix("->:")) {
        return match_kind(ta, tb);
    }
    if (have == "->" && want.starts_with("->:")) || (want == "->" && have.starts_with("->:")) {
        return Match::Yes;
    }
    if have.starts_with("->:") || want.starts_with("->:") {
        return Match::No;
    }
    match (split_kind_app(have), split_kind_app(want)) {
        (Some(pa), Some(pb)) => {
            if pa.len() != pb.len() {
                return Match::No;
            }
            let mut res = Match::Yes;
            for (x, y) in pa.iter().zip(pb) {
                match match_kind(x, y) {
                    Match::Yes => {}
                    Match::No => return Match::No,
                    Match::Stuck => res = Match::Stuck,
                }
            }
            return res;
        }
        (Some(_), None) | (None, Some(_)) => return Match::No,
        (None, None) => {}
    }
    if same_kind(have, want) { Match::Yes } else { Match::No }
}

/// Whether structural kind tag `general` is at least as general as `spec`: wildcards (`"_"`) in
/// `general` match anything in `spec`, whereas wildcards in `spec` only match wildcards in `general`.
pub(super) fn kind_at_least_as_general(general: &str, spec: &str) -> bool {
    if general == "_" || general == spec {
        return true;
    }
    if spec == "_" {
        return false;
    }
    if let (Some(tg), Some(ts)) = (general.strip_prefix("->:"), spec.strip_prefix("->:")) {
        return kind_at_least_as_general(tg, ts);
    }
    if general == "->" && spec.starts_with("->:") {
        return true;
    }
    if spec == "->" && general.starts_with("->:") {
        return general == "->:_";
    }
    if general.starts_with("->:") || spec.starts_with("->:") {
        return false;
    }
    match (split_kind_app(general), split_kind_app(spec)) {
        (Some(pg), Some(ps)) => {
            return pg.len() == ps.len() && pg.iter().zip(ps).all(|(g, s)| kind_at_least_as_general(g, s));
        }
        (Some(_), None) | (None, Some(_)) => return false,
        (None, None) => {}
    }
    same_kind(general, spec)
}

/// Whether two structural kind tags denote the same kind specificity (neither strictly more
/// polymorphic than the other).
pub(super) fn exact_same_kind(a: &str, b: &str) -> bool {
    a == b || (kind_at_least_as_general(a, b) && kind_at_least_as_general(b, a))
}

pub(super) fn same_kind(a: &str, b: &str) -> bool {
    if a == b || b == "_" || a == "_" {
        return true;
    }
    if let (Some(ta), Some(tb)) = (a.strip_prefix("->:"), b.strip_prefix("->:")) {
        return same_kind(ta, tb);
    }
    if a == "->" && b.starts_with("->:") {
        return true;
    }
    if b == "->" && a.starts_with("->:") {
        return true;
    }
    if a.starts_with("->:") || b.starts_with("->:") {
        return false;
    }
    match (split_kind_app(a), split_kind_app(b)) {
        (Some(pa), Some(pb)) => {
            return pa.len() == pb.len() && pa.iter().zip(pb).all(|(x, y)| same_kind(x, y));
        }
        (Some(_), None) | (None, Some(_)) => return false,
        (None, None) => {}
    }
    if is_builtin_type_kind_con(a) || is_builtin_type_kind_con(b) {
        return is_builtin_type_kind_con(a) && is_builtin_type_kind_con(b);
    }
    if is_builtin_constraint_kind_con(a) || is_builtin_constraint_kind_con(b) {
        return is_builtin_constraint_kind_con(a) && is_builtin_constraint_kind_con(b);
    }
    if is_builtin_natural_kind_con(a) || is_builtin_natural_kind_con(b) {
        return is_builtin_natural_kind_con(a) && is_builtin_natural_kind_con(b);
    }
    if is_builtin_symbol_kind_con(a) || is_builtin_symbol_kind_con(b) {
        return is_builtin_symbol_kind_con(a) && is_builtin_symbol_kind_con(b);
    }
    if is_builtin_char_kind_con(a) || is_builtin_char_kind_con(b) {
        return is_builtin_char_kind_con(a) && is_builtin_char_kind_con(b);
    }
    let base = |k: &str| k.rsplit('.').next().unwrap_or(k).to_string();
    // Natural is also written Nat; literals answer the short names.
    let norm = |k: &str| match base(k).as_str() {
        "Nat" => "Natural".to_string(),
        other => other.to_string(),
    };
    if !a.contains('.') || !b.contains('.') {
        return norm(a) == norm(b);
    }
    a == b
}

fn is_builtin_natural_kind_con(name: &str) -> bool {
    matches!(
        name,
        "Nat"
            | "Natural"
            | "GHC.Internal.TypeNats.Nat"
            | "GHC.Internal.TypeLits.Nat"
            | "GHC.TypeNats.Nat"
            | "GHC.TypeLits.Nat"
            | "GHC.Num.Natural.Natural"
            | "GHC.Internal.Bignum.Natural.Natural"
            | "GHC.Num.Integer.Natural"
            | "GHC.Natural.Natural"
    )
}

fn is_builtin_symbol_kind_con(name: &str) -> bool {
    matches!(
        name,
        "Symbol"
            | "GHC.Types.Symbol"
            | "GHC.Internal.TypeLits.Symbol"
            | "GHC.TypeLits.Symbol"
    )
}

fn is_builtin_char_kind_con(name: &str) -> bool {
    matches!(name, "Char" | "GHC.Types.Char" | "GHC.Internal.Types.Char")
}

/// Structural equality of normalized types ignoring kind-signature wrappers (`(t :: k)`).
pub(super) fn eq_ignoring_kind_sigs(a: &Ty, b: &Ty) -> bool {
    if std::ptr::eq(a, b) {
        return true;
    }
    let a = a.strip_kind_sig();
    let b = b.strip_kind_sig();
    if std::ptr::eq(a, b) {
        return true;
    }
    match (a, b) {
        (Ty::App(f1, x1), Ty::App(f2, x2)) => {
            (std::rc::Rc::ptr_eq(f1, f2) || eq_ignoring_kind_sigs(f1, f2))
                && (std::rc::Rc::ptr_eq(x1, x2) || eq_ignoring_kind_sigs(x1, x2))
        }
        (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) => {
            p1.len() == p2.len()
                && p1.iter().zip(p2).all(|(x, y)| {
                    x.class == y.class
                        && x.args.len() == y.args.len()
                        && x.args.iter().zip(&y.args).all(|(u, v)| eq_ignoring_kind_sigs(u, v))
                })
                && eq_ignoring_kind_sigs(b1, b2)
        }
        (Ty::Forall(v1, p1, b1), Ty::Forall(v2, p2, b2)) => {
            v1 == v2
                && p1.len() == p2.len()
                && p1.iter().zip(p2).all(|(x, y)| {
                    x.class == y.class
                        && x.args.len() == y.args.len()
                        && x.args.iter().zip(&y.args).all(|(u, v)| eq_ignoring_kind_sigs(u, v))
                })
                && eq_ignoring_kind_sigs(b1, b2)
        }
        (Ty::ForallVis(v1, b1), Ty::ForallVis(v2, b2)) => v1 == v2 && eq_ignoring_kind_sigs(b1, b2),
        _ => a == b,
    }
}

/// Whether `t` occurs in `outer` (ignoring kind-signature wrappers).
fn contains_ty(outer: &Ty, t: &Ty) -> bool {
    eq_ignoring_kind_sigs(outer, t)
        || match outer.strip_kind_sig() {
            Ty::App(f, x) => contains_ty(f, t) || contains_ty(x, t),
            _ => false,
        }
}

/// Whether `t` mentions any data-family representation constructor (`R:...`).
fn has_data_fam_rep(t: &Ty) -> bool {
    match t {
        Ty::Con(c) => c.contains("R:"),
        Ty::App(f, x) => has_data_fam_rep(f) || has_data_fam_rep(x),
        _ => false,
    }
}

fn ty_size(t: &Ty) -> usize {
    match t {
        Ty::App(f, x) => 1 + ty_size(f) + ty_size(x),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            1 + ty_size(b) + ps.iter().flat_map(|p| &p.args).map(ty_size).sum::<usize>()
        }
        Ty::ForallVis(_, b) => 1 + ty_size(b),
        _ => 1,
    }
}

/// GHC coincident-overlap compatibility between two closed type family equations:
/// returns `true` iff either their LHS patterns do not unify (genuinely apart) or
/// their LHS patterns unify with an MGU `σ` under which `σ(a.rhs) == σ(b.rhs)`.
fn fam_eqns_compatible(a: &FamEqn, b: &FamEqn) -> bool {
    if a.args.len() != b.args.len() {
        return false;
    }
    let shift = a.nvars;
    let total = (a.nvars as usize).saturating_add(b.nvars as usize);
    let mut subst: Vec<Option<Ty>> = vec![None; total];

    fn shift_gen(t: &Ty, offset: u32) -> Ty {
        match t.strip_kind_sig() {
            Ty::Gen(i) => Ty::Gen(i + offset),
            Ty::App(f, x) => Ty::app(shift_gen(f, offset), shift_gen(x, offset)),
            other => other.clone(),
        }
    }

    fn apply_sub(t: &Ty, subst: &[Option<Ty>]) -> Ty {
        match t.strip_kind_sig() {
            Ty::Gen(i) => match subst.get(*i as usize).and_then(|o| o.as_ref()) {
                Some(bound) => apply_sub(bound, subst),
                None => Ty::Gen(*i),
            },
            Ty::App(f, x) => Ty::app(apply_sub(f, subst), apply_sub(x, subst)),
            other => other.clone(),
        }
    }

    fn occurs(var: u32, t: &Ty, subst: &[Option<Ty>]) -> bool {
        match t.strip_kind_sig() {
            Ty::Gen(i) if *i == var => true,
            Ty::Gen(i) => subst.get(*i as usize).and_then(|o| o.as_ref()).is_some_and(|b| occurs(var, b, subst)),
            Ty::App(f, x) => occurs(var, f, subst) || occurs(var, x, subst),
            _ => false,
        }
    }

    /// Returns `Some(true)` if unified, `Some(false)` if genuinely apart (clash/occurs),
    /// `None` if an unsupported/complex node prevented a sound decision.
    fn unify_pat(x: &Ty, y: &Ty, subst: &mut [Option<Ty>]) -> Option<bool> {
        let x = apply_sub(x, subst);
        let y = apply_sub(y, subst);
        if eq_ignoring_kind_sigs(&x, &y) {
            return Some(true);
        }
        match (&x, &y) {
            (Ty::Gen(i), t) | (t, Ty::Gen(i)) => {
                if occurs(*i, t, subst) {
                    return Some(false);
                }
                let idx = *i as usize;
                if idx >= subst.len() {
                    return None;
                }
                subst[idx] = Some(t.clone());
                Some(true)
            }
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                if !unify_pat(f1, f2, subst)? {
                    return Some(false);
                }
                unify_pat(a1, a2, subst)
            }
            // `->` is `FUN 'Many`, so it is NOT apart from `FUN m` (or `f m`).
            (Ty::Con(a), Ty::App(..)) if a == super::types::ARROW => {
                let expanded = Ty::app(Ty::con(super::types::FUN), Ty::con(super::types::MULT_MANY));
                unify_pat(&expanded, &y, subst)
            }
            (Ty::App(..), Ty::Con(b)) if b == super::types::ARROW => {
                let expanded = Ty::app(Ty::con(super::types::FUN), Ty::con(super::types::MULT_MANY));
                unify_pat(&x, &expanded, subst)
            }
            (Ty::Con(c1), Ty::Con(c2)) => Some(c1 == c2),
            (Ty::Con(_), Ty::App(..)) | (Ty::App(..), Ty::Con(_)) => Some(false),
            _ => None,
        }
    }

    for (pa, pb) in a.args.iter().zip(&b.args) {
        let pb_shifted = shift_gen(pb, shift);
        match unify_pat(pa, &pb_shifted, &mut subst) {
            Some(true) => {}
            Some(false) => return true, // genuinely apart -> compatible
            None => return false,       // conservative fallback
        }
    }
    let rhs_a = apply_sub(&a.rhs, &subst);
    let rhs_b = apply_sub(&shift_gen(&b.rhs, shift), &subst);
    eq_ignoring_kind_sigs(&rhs_a, &rhs_b)
}

