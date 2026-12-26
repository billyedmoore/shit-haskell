//! Maranget pattern-matrix exhaustiveness and redundancy checking.
//!
//! Checks `case` expressions, `\case`, function equations, multi-way `if`,
//! lambdas, pattern bindings, irrefutable (`~`) patterns, and record updates,
//! emitting GHC-style diagnostics under `-Wincomplete-patterns`,
//! `-Wincomplete-uni-patterns`, `-Woverlapping-patterns`, and
//! `-Wincomplete-record-updates`.

use std::collections::{HashMap, HashSet};

use super::expr::{boxing_types, is_boxing_con, qkey};
use super::types::{subst_gen, unqualify, Metas, Pred, Ty, ARROW, LIST};
use super::Checker;
use crate::diagnostic::Warning;
use crate::syntax::ast::{Alt as AstAlt, Body, Clause, Decl, Expr, Lit, Loc, Pat, Rhs, Stmt};

/// Maximum number of missing pattern witnesses shown before `...`.
const MAX_SHOWN_WITNESSES: usize = 4;
/// Recursion depth limit to prevent exponential blowup on pathological matches.
const MAX_DEPTH: usize = 24;
/// Maximum recursion depth for checking strict-field inhabitation.
const MAX_INHABIT_DEPTH: usize = 4;
/// Per-match total step budget shared across `is_useful`, `uncovered`, `type_shape`,
/// and `is_uninhabited_type`, bailing out conservatively if exhausted.
const MAX_MATCH_STEPS: usize = 8_192;

/// Whether `t` mentions any unification variable originating from a failed (poisoned) binding,
/// checked before pruning so even metas later unified via `Scheme::error()` are recognised.
pub(crate) fn touches_poisoned_meta(metas: &Metas, t: &Ty) -> bool {
    if metas.poisoned_metas.is_empty() {
        return false;
    }
    match t {
        Ty::Meta(m) => {
            if metas.poisoned_metas.contains(m) {
                return true;
            }
            if let Some(sub) = metas.subst.get(*m as usize).and_then(|s| s.as_ref()) {
                touches_poisoned_meta(metas, sub)
            } else {
                false
            }
        }
        Ty::App(f, a) => touches_poisoned_meta(metas, f) || touches_poisoned_meta(metas, a),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            touches_poisoned_meta(metas, b)
                || ps
                    .iter()
                    .any(|p| p.args.iter().any(|a| touches_poisoned_meta(metas, a)))
        }
        Ty::ForallVis(_, b) => touches_poisoned_meta(metas, b),
        _ => false,
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CaseContext {
    Case,
    LamCase,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UniContext {
    Lambda,
    PatBind,
    LazyPat,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum LitKey {
    Int(String),
    Frac(String),
    Char(char),
    Str(String),
    Prim(String),
}

#[derive(Clone, Debug)]
enum MPat {
    /// Matches any value (variable, wildcard, or outer lazy pattern).
    Wild,
    /// Constructor application with global constructor key and positional sub-patterns.
    Con { key: String, args: Vec<MPat> },
    /// Literal pattern from an infinite domain (exact duplicates still overlap).
    Lit(LitKey),
    /// Refutable pattern whose domain cannot be proven exhaustive (e.g. refutable view pattern).
    /// Unlike `Opaque`, it does NOT suppress incomplete-pattern warnings.
    NonCovering,
    /// Pattern synonym match preserving its global key, expanded pattern, and whether all
    /// argument sub-patterns are syntactically irrefutable (for COMPLETE pragma checking).
    PatSyn { key: String, inner: Box<MPat>, irref_args: bool },
    /// Conservative opaque pattern (e.g. OverloadedLists on non-list type, splices) that
    /// suppresses incomplete-pattern warnings while still being made redundant by a wildcard.
    Opaque,
}

#[derive(Clone, Debug)]
enum Witness {
    Wild,
    Con { key: String, args: Vec<Witness> },
}

#[derive(Clone, Debug)]
struct InhabitedCon {
    key: String,
    arity: usize,
    field_tys: Vec<Ty>,
    next_refs: HashMap<u32, Ty>,
}

enum TypeShape {
    /// A finite (possibly empty) set of inhabited constructors for this scrutinee type.
    Adt(Vec<InhabitedCon>),
    /// An infinite or opaque domain (Int/Char/String literals, primitives, functions,
    /// type variables, stuck type families, etc.).
    Infinite,
}

/// Pure, side-effect-free local unifier for checking GADT constructor inhabitation
/// without mutating `Checker::metas`.
struct PatUnifier<'a> {
    checker: &'a Checker,
    gen_subst: Vec<Option<Ty>>,
    skol_refs: HashMap<u32, Ty>,
    meta_refs: HashMap<u32, Ty>,
}

impl<'a> PatUnifier<'a> {
    fn new(checker: &'a Checker, nvars: u32, skol_refs: &HashMap<u32, Ty>) -> Self {
        Self {
            checker,
            gen_subst: vec![None; nvars as usize],
            skol_refs: skol_refs.clone(),
            meta_refs: HashMap::new(),
        }
    }

    fn resolve_shallow(&self, ty: &Ty) -> Ty {
        let mut cur = self.checker.metas.prune(ty);
        for _ in 0..64 {
            match cur {
                Ty::Gen(i) if (i as usize) < self.gen_subst.len() => {
                    if let Some(sub) = &self.gen_subst[i as usize] {
                        cur = self.checker.metas.prune(sub);
                        continue;
                    }
                }
                Ty::Skol(id, _) => {
                    if let Some(sub) = self.skol_refs.get(&id) {
                        cur = self.checker.metas.prune(sub);
                        continue;
                    }
                }
                Ty::Meta(id) => {
                    if let Some(sub) = self.meta_refs.get(&id) {
                        cur = self.checker.metas.prune(sub);
                        continue;
                    }
                }
                _ => {}
            }
            break;
        }
        cur
    }

    /// Peels a `Ty::App` spine iteratively, resolving variables at each head node.
    fn peel_apps_shallow(&self, ty: &Ty) -> (Ty, Vec<Ty>) {
        let mut args = Vec::new();
        let mut cur = self.resolve_shallow(ty);
        while let Ty::App(f, a) = cur {
            args.push((*a).clone());
            cur = self.resolve_shallow(&f);
        }
        args.reverse();
        (cur, args)
    }

    fn resolve_deep(&self, ty: &Ty, depth: usize) -> Ty {
        if depth > 64 {
            return ty.clone();
        }
        let (head, args) = self.peel_apps_shallow(ty);
        let rhead = match head {
            Ty::Qual(ps, b) => Ty::Qual(
                ps.iter()
                    .map(|p| super::types::Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.resolve_deep(a, depth + 1)).collect(),
                    })
                    .collect(),
                std::rc::Rc::new(self.resolve_deep(&b, depth + 1)),
            ),
            Ty::Forall(ids, ps, b) => Ty::Forall(
                ids,
                ps.iter()
                    .map(|p| super::types::Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|a| self.resolve_deep(a, depth + 1)).collect(),
                    })
                    .collect(),
                std::rc::Rc::new(self.resolve_deep(&b, depth + 1)),
            ),
            Ty::ForallVis(id, b) => Ty::ForallVis(id, std::rc::Rc::new(self.resolve_deep(&b, depth + 1))),
            other => other,
        };
        if args.is_empty() {
            rhead
        } else {
            let rargs = args.iter().map(|a| self.resolve_deep(a, depth + 1)).collect();
            Ty::apps(rhead, rargs)
        }
    }

    fn gen_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        let (head, args) = self.peel_apps_shallow(ty);
        if matches!(head, Ty::Gen(i) if i == target) {
            return true;
        }
        args.iter().any(|a| self.gen_occurs(target, a, depth + 1))
    }

    fn skol_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        let (head, args) = self.peel_apps_shallow(ty);
        if matches!(head, Ty::Skol(id, _) if id == target) {
            return true;
        }
        args.iter().any(|a| self.skol_occurs(target, a, depth + 1))
    }

    fn meta_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        let (head, args) = self.peel_apps_shallow(ty);
        if matches!(head, Ty::Meta(id) if id == target) {
            return true;
        }
        args.iter().any(|a| self.meta_occurs(target, a, depth + 1))
    }

    /// Weak-head normalizes `ty` and peels its application spine `(head, args)` in O(spine_len),
    /// avoiding O(N^2) deep normalization on wide `Ty::App` spines.
    fn whnf_spine(&self, ty: &Ty) -> (Ty, Vec<Ty>) {
        let mut cur = ty.clone();
        for _ in 0..32 {
            let (head, args) = self.peel_apps_shallow(&cur);
            if let Ty::Con(name) = &head {
                if let Some(syn) = self.checker.env.synonyms.get(name) {
                    let n = syn.nparams as usize;
                    if args.len() >= n {
                        let expanded = subst_gen(&syn.rhs, &args[..n]);
                        cur = Ty::apps(expanded, args[n..].to_vec());
                        continue;
                    }
                }
                if self.checker.env.families.contains_key(name) {
                    let resolved_args: Vec<Ty> = args.iter().map(|a| self.resolve_deep(a, 0)).collect();
                    let rebuilt = Ty::apps(head, resolved_args);
                    let reduced = self.checker.normalize(&rebuilt);
                    if reduced != rebuilt {
                        cur = reduced;
                        continue;
                    }
                    return self.peel_apps_shallow(&rebuilt);
                }
            }
            return (head, args);
        }
        self.peel_apps_shallow(&cur)
    }

    fn unify(&mut self, a: &Ty, b: &Ty) -> bool {
        self.unify_depth(a, b, 0)
    }

    fn unify_depth(&mut self, a: &Ty, b: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return true;
        }
        let (ha, args_a) = self.whnf_spine(a);
        let (hb, args_b) = self.whnf_spine(b);

        // Stuck type-family applications are conservatively considered potentially unifiable.
        if matches!(&ha, Ty::Con(c) if self.checker.env.families.contains_key(c))
            || matches!(&hb, Ty::Con(c) if self.checker.env.families.contains_key(c))
        {
            return true;
        }

        // Conservative for rank-N / polymorphic types so we never falsely prune a branch.
        if matches!(
            (&ha, &hb),
            (Ty::Forall(..), _)
                | (_, Ty::Forall(..))
                | (Ty::ForallVis(..), _)
                | (_, Ty::ForallVis(..))
                | (Ty::Qual(..), _)
                | (_, Ty::Qual(..))
                | (Ty::Bound(_), _)
                | (_, Ty::Bound(_))
        ) {
            return true;
        }

        // Bare variable on left side.
        if args_a.is_empty() {
            match &ha {
                Ty::Gen(i) if (*i as usize) < self.gen_subst.len() => {
                    if args_b.is_empty() && matches!(&hb, Ty::Gen(j) if j == i) {
                        return true;
                    }
                    let tb = if args_b.is_empty() { hb } else { Ty::apps(hb, args_b) };
                    if self.gen_occurs(*i, &tb, 0) {
                        return false;
                    }
                    self.gen_subst[*i as usize] = Some(tb);
                    return true;
                }
                Ty::Meta(i) => {
                    if args_b.is_empty() && matches!(&hb, Ty::Meta(j) if j == i) {
                        return true;
                    }
                    let tb = if args_b.is_empty() { hb } else { Ty::apps(hb, args_b) };
                    if self.meta_occurs(*i, &tb, 0) {
                        return false;
                    }
                    self.meta_refs.insert(*i, tb);
                    return true;
                }
                Ty::Skol(x, _) => {
                    if args_b.is_empty() {
                        if let Ty::Skol(y, _) = &hb {
                            if x == y {
                                return true;
                            }
                            let (from, to) = if x > y { (*x, hb) } else { (*y, ha) };
                            if self.skol_occurs(from, &to, 0) {
                                return false;
                            }
                            self.skol_refs.insert(from, to);
                            return true;
                        }
                    }
                    let tb = if args_b.is_empty() { hb } else { Ty::apps(hb, args_b) };
                    if self.skol_occurs(*x, &tb, 0) {
                        return false;
                    }
                    self.skol_refs.insert(*x, tb);
                    return true;
                }
                _ => {}
            }
        }

        // Bare variable on right side.
        if args_b.is_empty() {
            match &hb {
                Ty::Gen(i) if (*i as usize) < self.gen_subst.len() => {
                    let ta = if args_a.is_empty() { ha } else { Ty::apps(ha, args_a) };
                    if self.gen_occurs(*i, &ta, 0) {
                        return false;
                    }
                    self.gen_subst[*i as usize] = Some(ta);
                    return true;
                }
                Ty::Meta(i) => {
                    let ta = if args_a.is_empty() { ha } else { Ty::apps(ha, args_a) };
                    if self.meta_occurs(*i, &ta, 0) {
                        return false;
                    }
                    self.meta_refs.insert(*i, ta);
                    return true;
                }
                Ty::Skol(x, _) => {
                    let ta = if args_a.is_empty() { ha } else { Ty::apps(ha, args_a) };
                    if self.skol_occurs(*x, &ta, 0) {
                        return false;
                    }
                    self.skol_refs.insert(*x, ta);
                    return true;
                }
                _ => {}
            }
        }

        // Equal-length spines: match heads, then pairwise arguments iteratively.
        if args_a.len() == args_b.len() {
            let head_ok = match (&ha, &hb) {
                (Ty::Con(x), Ty::Con(y)) => same_tycon_name(x, y),
                (Ty::Gen(i), Ty::Gen(j)) if i == j => true,
                _ if !args_a.is_empty() => self.unify_depth(&ha, &hb, depth + 1),
                _ => false,
            };
            if !head_ok {
                return false;
            }
            for (x, y) in args_a.iter().zip(&args_b) {
                if !self.unify_depth(x, y, depth + 1) {
                    return false;
                }
            }
            return true;
        }

        // Different spine lengths (higher-kinded variable head, e.g. `f a ~ Either Int Bool`).
        let (short_h, short_args, long_h, long_args) = if args_a.len() < args_b.len() {
            (ha, args_a, hb, args_b)
        } else {
            (hb, args_b, ha, args_a)
        };
        let short_is_bindable = matches!(short_h, Ty::Gen(i) if (i as usize) < self.gen_subst.len())
            || matches!(short_h, Ty::Meta(_) | Ty::Skol(..));
        if short_is_bindable {
            let split = long_args.len() - short_args.len();
            let long_prefix = Ty::apps(long_h, long_args[..split].to_vec());
            if !self.unify_depth(&short_h, &long_prefix, depth + 1) {
                return false;
            }
            for (x, y) in short_args.iter().zip(&long_args[split..]) {
                if !self.unify_depth(x, y, depth + 1) {
                    return false;
                }
            }
            return true;
        }

        false
    }
}

fn same_tycon_name(a: &str, b: &str) -> bool {
    if a == b {
        return true;
    }
    fn canon(s: &str) -> &str {
        match s {
            "GHC.Types.List" => LIST,
            "GHC.Types.->" => ARROW,
            _ => s,
        }
    }
    canon(a) == canon(b)
}

fn expand_head_synonym(checker: &Checker, ty: &Ty, depth: usize) -> Ty {
    if depth > 32 {
        return ty.clone();
    }
    let (head, args) = ty.split_apps();
    if let Ty::Con(name) = head {
        if let Some(syn) = checker.env.synonyms.get(name) {
            if args.len() >= syn.nparams as usize {
                let n = syn.nparams as usize;
                let sub_args: Vec<Ty> = args[..n].iter().map(|t| (*t).clone()).collect();
                let mut expanded = subst_gen(&syn.rhs, &sub_args);
                for extra in &args[n..] {
                    expanded = Ty::app(expanded, (*extra).clone());
                }
                return expand_head_synonym(checker, &expanded, depth + 1);
            }
        }
    }
    ty.clone()
}

fn apply_skol_refs(checker: &Checker, ty: &Ty, refs: &HashMap<u32, Ty>, depth: usize) -> Ty {
    if depth > 64 {
        return ty.clone();
    }
    let mut args = Vec::new();
    let mut cur = checker.metas.prune(ty);
    while let Ty::App(f, a) = cur {
        args.push((*a).clone());
        cur = checker.metas.prune(&f);
    }
    args.reverse();
    let rhead = match cur {
        Ty::Skol(id, _) => match refs.get(&id) {
            Some(sub) => apply_skol_refs(checker, sub, refs, depth + 1),
            None => cur,
        },
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| apply_skol_refs(checker, a, refs, depth + 1)).collect(),
                })
                .collect(),
            std::rc::Rc::new(apply_skol_refs(checker, &b, refs, depth + 1)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids,
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| apply_skol_refs(checker, a, refs, depth + 1)).collect(),
                })
                .collect(),
            std::rc::Rc::new(apply_skol_refs(checker, &b, refs, depth + 1)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(id, std::rc::Rc::new(apply_skol_refs(checker, &b, refs, depth + 1))),
        other => other,
    };
    if args.is_empty() {
        rhead
    } else {
        let rargs = args.iter().map(|a| apply_skol_refs(checker, a, refs, depth + 1)).collect();
        Ty::apps(rhead, rargs)
    }
}

fn strip_poly_wrappers(ty: &Ty) -> &Ty {
    let mut cur = ty;
    loop {
        match cur {
            Ty::Forall(_, _, body) | Ty::ForallVis(_, body) | Ty::Qual(_, body) => cur = body,
            _ => return cur,
        }
    }
}

/// Replaces any remaining unbound `Ty::Gen(i)` (existential type variables of a constructor)
/// with fresh synthetic skolem IDs so they cannot collide with another constructor's `Gen`s.
fn skolemize_remaining_gens(ty: &Ty, base_id: &mut u32, map: &mut HashMap<u32, Ty>) -> Ty {
    match ty {
        Ty::Gen(i) => map
            .entry(*i)
            .or_insert_with(|| {
                *base_id += 1;
                Ty::Skol(*base_id, format!("ex{i}"))
            })
            .clone(),
        Ty::App(f, a) => Ty::app(
            skolemize_remaining_gens(f, base_id, map),
            skolemize_remaining_gens(a, base_id, map),
        ),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| skolemize_remaining_gens(a, base_id, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(skolemize_remaining_gens(b, base_id, map)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids.clone(),
            ps.iter()
                .map(|p| super::types::Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| skolemize_remaining_gens(a, base_id, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(skolemize_remaining_gens(b, base_id, map)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, std::rc::Rc::new(skolemize_remaining_gens(b, base_id, map))),
        other => other.clone(),
    }
}

struct PatChecker<'a> {
    checker: &'a Checker,
    /// Counter for synthetic existential skolem IDs (high range to avoid real skolems).
    exist_id: u32,
    /// Remaining work budget for this match; once 0, algorithms bail out conservatively.
    steps_left: usize,
    /// Memoized results of `is_uninhabited_type` keyed by `(resolved_ty, inhabit_depth)`.
    uninhabited_cache: HashMap<(Ty, usize), bool>,
    /// Whether `-Wincomplete-uni-patterns` is enabled (needed to decide if nested `~p` need types).
    check_uni: bool,
    /// Collected warnings to emit after checking finishes.
    out_warnings: Vec<(Loc, String, Warning)>,
}

impl<'a> PatChecker<'a> {
    fn new(checker: &'a Checker) -> Self {
        Self {
            checker,
            exist_id: checker.metas.skolems.saturating_add(1_000_000),
            steps_left: MAX_MATCH_STEPS,
            uninhabited_cache: HashMap::new(),
            check_uni: checker
                .warning_options
                .level(Warning::IncompleteUniPatterns)
                .is_some(),
            out_warnings: Vec::new(),
        }
    }

    #[inline]
    fn consume_step(&mut self) -> bool {
        if self.steps_left == 0 {
            return false;
        }
        self.steps_left -= 1;
        true
    }

    fn resolve_ty(&self, ty: &Ty, refs: &HashMap<u32, Ty>) -> Ty {
        let base = if refs.is_empty() {
            ty.clone()
        } else {
            apply_skol_refs(self.checker, ty, refs, 0)
        };
        let norm = self.checker.normalize(&base);
        expand_head_synonym(self.checker, &norm, 0)
    }

    /// Returns whether `ty` (under `refs`) resolves to `[Char]` (`String`).
    fn is_string_ty(&self, ty: &Ty, refs: &HashMap<u32, Ty>) -> bool {
        let resolved = self.resolve_ty(ty, refs);
        let inner = strip_poly_wrappers(&resolved);
        let (Ty::Con(c), args) = inner.split_apps() else {
            return false;
        };
        if !same_tycon_name(c, LIST) || args.len() != 1 {
            return false;
        }
        let elem = self.resolve_ty(args[0], refs);
        matches!(
            strip_poly_wrappers(&elem),
            Ty::Con(ch) if matches!(ch.as_str(), "GHC.Types.Char" | "GHC.Internal.Types.Char")
        )
    }

    /// Returns whether converting `pat` needs resolved field types for nested sub-patterns
    /// (for nested `~p` under `-Wincomplete-uni-patterns`, or nested `Pat::List`/`Lit::Str`
    /// under `OverloadedLists`/`OverloadedStrings`).
    fn pat_needs_field_tys(&self, pat: &Pat) -> bool {
        if self.check_uni && pat_has_lazy(pat) {
            return true;
        }
        if self.checker.overloaded_lists && pat_has_list(pat) {
            return true;
        }
        if self.checker.overloaded_strings && pat_has_str_lit(pat) {
            return true;
        }
        false
    }

    /// Checks whether a constructor `con_key` can produce a value of `scrut_ty` under `refs`.
    /// Returns its instantiated field types and updated skolem refinements if inhabited.
    fn con_inhabits(
        &mut self,
        con_key: &str,
        scrut_ty: &Ty,
        refs: &HashMap<u32, Ty>,
        inhabit_depth: usize,
    ) -> Option<InhabitedCon> {
        // 1-element unboxed tuple `(# x #)` (`"Builtin.(1)"`) is absent from `env.datacons`.
        if con_key == "Builtin.(1)" {
            if matches!(scrut_ty, Ty::Con(c) if c.is_empty()) {
                return Some(InhabitedCon {
                    key: "Builtin.(1)".to_string(),
                    arity: 1,
                    field_tys: vec![Ty::Con(String::new())],
                    next_refs: refs.clone(),
                });
            }
            let res_ty = Ty::app(Ty::con("Builtin.(1)"), Ty::Gen(0));
            let mut u = PatUnifier::new(self.checker, 1, refs);
            if !u.unify(&res_ty, scrut_ty) {
                return None;
            }
            let mut exist_map = HashMap::new();
            let deep = u.resolve_deep(&Ty::Gen(0), 0);
            let field_ty = skolemize_remaining_gens(&deep, &mut self.exist_id, &mut exist_map);
            return Some(InhabitedCon {
                key: "Builtin.(1)".to_string(),
                arity: 1,
                field_tys: vec![field_ty],
                next_refs: u.skol_refs,
            });
        }

        let con = self.checker.env.datacons.get(con_key)?;
        let mut arg_tys = Vec::with_capacity(con.arity);
        let mut cur = &con.scheme.ty;
        for _ in 0..con.arity {
            let (a, r) = cur.as_fun()?;
            arg_tys.push(a.clone());
            cur = r;
        }
        let res_ty = cur.clone();

        let mut u = PatUnifier::new(self.checker, con.scheme.nvars, refs);
        if !u.unify(&res_ty, scrut_ty) {
            return None;
        }
        for pred in &con.scheme.preds {
            if !self.check_con_pred(&mut u, pred, 0) {
                return None;
            }
        }

        let mut exist_map = HashMap::new();
        let resolved_fields: Vec<Ty> = arg_tys
            .iter()
            .map(|t| {
                let deep = u.resolve_deep(t, 0);
                skolemize_remaining_gens(&deep, &mut self.exist_id, &mut exist_map)
            })
            .collect();
        let next_refs = u.skol_refs;

        // A constructor with a strict field whose type has zero inhabited constructors
        // (e.g. `data S = S !Void | Ok Int`) cannot be constructed in Haskell.
        if inhabit_depth < MAX_INHABIT_DEPTH {
            for (i, fty) in resolved_fields.iter().enumerate() {
                if con.strict.get(i) == Some(&true)
                    && self.is_uninhabited_type(fty, &next_refs, inhabit_depth + 1)
                {
                    return None;
                }
            }
        }

        Some(InhabitedCon {
            key: con_key.to_string(),
            arity: con.arity,
            field_tys: resolved_fields,
            next_refs,
        })
    }

    /// Checks whether a constructor's existential constraint `pred` is satisfiable under the
    /// current pattern unifier `u`. Returns `false` if it is directly contradictory (`TypeError`,
    /// `Unsatisfiable`, or an unsatisfiable equality) or reduces to one through a constraint
    /// family such as `GHC.Internal.TypeError.Assert` (used by `GHC.TypeNats.(<=)`).
    fn check_con_pred(&self, u: &mut PatUnifier<'_>, pred: &Pred, depth: usize) -> bool {
        if depth > 8 {
            return true;
        }
        if is_eq_pred(&pred.class) && pred.args.len() == 2 {
            return u.unify(&pred.args[0], &pred.args[1]);
        }
        if is_insoluble_constraint_class(&pred.class) {
            return false;
        }
        if pred.class == "Builtin.()" && pred.args.is_empty() {
            return true;
        }
        if pred.class.starts_with("Builtin.(") && pred.class.ends_with(')') {
            for arg in &pred.args {
                let resolved = u.resolve_deep(arg, 0);
                let norm = self.checker.normalize(&resolved);
                let (h, args) = norm.strip_kind_sig().split_apps();
                if let Ty::Con(c) = h {
                    let sub = Pred {
                        class: c.clone(),
                        args: args.into_iter().cloned().collect(),
                    };
                    if !self.check_con_pred(u, &sub, depth + 1) {
                        return false;
                    }
                }
            }
            return true;
        }
        if self.checker.env.families.contains_key(&pred.class) {
            let resolved_args: Vec<Ty> = pred.args.iter().map(|a| u.resolve_deep(a, 0)).collect();
            let norm = self.checker.normalize(&Ty::apps(Ty::con(&pred.class), resolved_args));
            let (h, args) = norm.strip_kind_sig().split_apps();
            if let Ty::Con(c) = h {
                if c != &pred.class {
                    let sub = Pred {
                        class: c.clone(),
                        args: args.into_iter().cloned().collect(),
                    };
                    return self.check_con_pred(u, &sub, depth + 1);
                }
            }
        }
        true
    }

    fn is_uninhabited_type(&mut self, ty: &Ty, refs: &HashMap<u32, Ty>, inhabit_depth: usize) -> bool {
        if touches_poisoned_meta(&self.checker.metas, ty) {
            return false;
        }
        let resolved = self.resolve_ty(ty, refs);
        if touches_poisoned_meta(&self.checker.metas, &resolved) {
            return false;
        }
        let inner = strip_poly_wrappers(&resolved);
        let cache_key = (inner.clone(), inhabit_depth);
        if let Some(&cached) = self.uninhabited_cache.get(&cache_key) {
            return cached;
        }
        if !self.consume_step() {
            return false;
        }
        let (head, _) = inner.split_apps();
        let Ty::Con(tc_name) = head else {
            self.uninhabited_cache.insert(cache_key, false);
            return false;
        };
        if tc_name == "Builtin.(1)" || is_opaque_tycon(self.checker, tc_name) {
            self.uninhabited_cache.insert(cache_key, false);
            return false;
        }
        let Some(info) = self.checker.env.tycons.get(tc_name) else {
            self.uninhabited_cache.insert(cache_key, false);
            return false;
        };
        if info.cons.is_empty() {
            let empty = is_empty_adt(self.checker, tc_name);
            self.uninhabited_cache.insert(cache_key, empty);
            return empty;
        }
        let cons = info.cons.clone();
        let mut any_inhabited = false;
        for ck in &cons {
            if ck != "Builtin.(1)" && !self.checker.env.datacons.contains_key(ck) {
                // Data declaration failed earlier during multi-error recovery: assume inhabited.
                return false;
            }
            if !self.consume_step() {
                // Conservative bailout on budget exhaustion: assume inhabited.
                return false;
            }
            if self.con_inhabits(ck, inner, refs, inhabit_depth).is_some() {
                any_inhabited = true;
                break;
            }
        }
        let res = !any_inhabited;
        if self.steps_left > 0 {
            self.uninhabited_cache.insert(cache_key, res);
        }
        res
    }

    /// Computes the `TypeShape` of `ty` for a pattern column.
    /// `col_con_key` is a constructor key appearing in this column (if any), which both
    /// enables constructor splitting for boxed primitives (`Int`/`I#`) and provides a
    /// safe fallback when `ty` is an unreduced type family or unknown view-pattern result.
    fn type_shape(
        &mut self,
        ty: &Ty,
        refs: &HashMap<u32, Ty>,
        col_con_key: Option<&str>,
    ) -> TypeShape {
        if touches_poisoned_meta(&self.checker.metas, ty) {
            return TypeShape::Infinite;
        }
        let resolved = self.resolve_ty(ty, refs);
        if touches_poisoned_meta(&self.checker.metas, &resolved) {
            return TypeShape::Infinite;
        }
        let inner = strip_poly_wrappers(&resolved);
        let (head, _) = inner.split_apps();
        if let Ty::Con(tc_name) = head {
            if tc_name == "Builtin.(1)" {
                return TypeShape::Adt(
                    self.con_inhabits("Builtin.(1)", inner, refs, 0)
                        .into_iter()
                        .collect(),
                );
            }
            if !tc_name.is_empty() && !is_opaque_tycon(self.checker, tc_name) {
                if let Some(info) = self.checker.env.tycons.get(tc_name) {
                    if info.cons.is_empty() {
                        return if is_empty_adt(self.checker, tc_name) {
                            TypeShape::Adt(Vec::new())
                        } else {
                            TypeShape::Infinite
                        };
                    }
                    // Boxed primitives (Int/Char/Word/Double/Float/Int8..64/Word8..64) and
                    // Integer/Natural behave as infinite literal domains unless a pattern
                    // explicitly matches their internal constructor(s) (`I#`, `C#`, `IS`, ...).
                    if col_con_key.is_none() && is_literal_backed_tycon(tc_name, &info.cons) {
                        return TypeShape::Infinite;
                    }
                    let cons = info.cons.clone();
                    let mut inhabited = Vec::with_capacity(cons.len());
                    for con_key in &cons {
                        if con_key != "Builtin.(1)" && !self.checker.env.datacons.contains_key(con_key) {
                            // Data declaration failed earlier during multi-error recovery: bail out.
                            return TypeShape::Infinite;
                        }
                        if !self.consume_step() {
                            // Never return a partial constructor list on budget exhaustion.
                            return TypeShape::Infinite;
                        }
                        if let Some(ic) = self.con_inhabits(con_key, inner, refs, 0) {
                            inhabited.push(ic);
                        }
                    }
                    return TypeShape::Adt(inhabited);
                }
            }
        }
        // Fallback when `ty` is an unreduced type family (e.g. `XRec pass0 (Ty pass0)`) or
        // unknown view-pattern return type, yet column 0 matches a known constructor.
        if let Some(ck) = col_con_key {
            if ck == "Builtin.(1)" {
                return TypeShape::Adt(vec![InhabitedCon {
                    key: "Builtin.(1)".to_string(),
                    arity: 1,
                    field_tys: vec![Ty::Con(String::new())],
                    next_refs: refs.clone(),
                }]);
            }
            if let Some(dcon) = self.checker.env.datacons.get(ck) {
                let tc_name = dcon.tycon.clone();
                if !is_opaque_tycon(self.checker, &tc_name) {
                    if let Some(info) = self.checker.env.tycons.get(&tc_name) {
                        if !info.cons.is_empty()
                            && !is_literal_backed_tycon(&tc_name, &info.cons)
                            && (info.cons.len() == 1 || !is_gadt_tycon(self.checker, &tc_name))
                        {
                            let cons = info.cons.clone();
                            let inhabited = cons
                                .into_iter()
                                .filter_map(|con_key| {
                                    let c = self.checker.env.datacons.get(&con_key)?;
                                    Some(InhabitedCon {
                                        key: con_key,
                                        arity: c.arity,
                                        field_tys: vec![Ty::Con(String::new()); c.arity],
                                        next_refs: refs.clone(),
                                    })
                                })
                                .collect();
                            return TypeShape::Adt(inhabited);
                        }
                    }
                }
            }
        }
        TypeShape::Infinite
    }

    /// Returns the single boxing constructor key for `ty` if `ty` is a boxed primitive
    /// (such as `Int` -> `GHC.Types.I#`), so `Lit` and `I#` patterns in the same column
    /// can be normalized together.
    fn single_boxing_con(&self, ty: &Ty, refs: &HashMap<u32, Ty>) -> Option<String> {
        let resolved = self.resolve_ty(ty, refs);
        let inner = strip_poly_wrappers(&resolved);
        let Ty::Con(tc_name) = inner.split_apps().0 else {
            return None;
        };
        let info = self.checker.env.tycons.get(tc_name)?;
        if info.cons.len() == 1 && is_boxing_con(&info.cons[0]) {
            Some(info.cons[0].clone())
        } else {
            None
        }
    }

    fn canonical_con_key(&self, key: &str) -> String {
        if is_boxing_con(key) {
            if let Some((_, boxed)) = boxing_types(key) {
                if let Some(first) = self.checker.env.tycons.get(boxed).and_then(|t| t.cons.first()) {
                    return first.clone();
                }
            }
        }
        key.to_string()
    }

    /// Converts a surface AST `Pat` into an `MPat`, also checking any nested `~p`
    /// irrefutable patterns for `-Wincomplete-uni-patterns`.
    fn convert_pat(&mut self, pat: &Pat, ty: &Ty, refs: &HashMap<u32, Ty>) -> MPat {
        match pat {
            Pat::Var(..) | Pat::Wild(_) => MPat::Wild,
            Pat::As(_, sub, _) | Pat::Bang(sub, _) | Pat::Sig(sub, _, _) => {
                self.convert_pat(sub, ty, refs)
            }
            Pat::Lazy(sub, loc) => {
                if !self.checker.pat_warnings_suppressed_at(*loc) {
                    self.check_lazy_inner(sub, ty, refs, *loc);
                }
                MPat::Wild
            }
            Pat::Lit(lit, _) => self.convert_lit(lit, false, ty, refs),
            Pat::NegLit(lit, _) => self.convert_lit(lit, true, ty, refs),
            Pat::Tuple(ps, _) => {
                let key = Ty::tuple_con(ps.len());
                let field_tys = if self.pat_needs_field_tys(pat) {
                    let resolved = self.resolve_ty(ty, refs);
                    let inner = strip_poly_wrappers(&resolved);
                    self.con_inhabits(&key, inner, refs, 0)
                        .map(|ic| (ic.field_tys, ic.next_refs))
                } else {
                    None
                };
                let args = match field_tys {
                    Some((ftys, next_refs)) if ftys.len() == ps.len() => ps
                        .iter()
                        .zip(&ftys)
                        .map(|(p, ft)| self.convert_pat(p, ft, &next_refs))
                        .collect(),
                    _ => ps
                        .iter()
                        .map(|p| self.convert_pat(p, &Ty::Con(String::new()), refs))
                        .collect(),
                };
                MPat::Con { key, args }
            }
            Pat::List(ps, _) => {
                let need_resolve = self.checker.overloaded_lists || self.pat_needs_field_tys(pat);
                let std_list_elem = if need_resolve {
                    let resolved = self.resolve_ty(ty, refs);
                    let inner = strip_poly_wrappers(&resolved);
                    match inner.split_apps() {
                        (Ty::Con(c), args) if same_tycon_name(c, LIST) && args.len() == 1 => {
                            Some(args[0].clone())
                        }
                        _ => None,
                    }
                } else {
                    None
                };
                if self.checker.overloaded_lists && std_list_elem.is_none() {
                    // OverloadedLists desugars through `toList` (a view pattern) on non-list types.
                    return MPat::Opaque;
                }
                let elem_ty = std_list_elem.unwrap_or_else(|| Ty::Con(String::new()));
                let mut acc = MPat::Con {
                    key: "Builtin.[]".to_string(),
                    args: Vec::new(),
                };
                for p in ps.iter().rev() {
                    let mp = self.convert_pat(p, &elem_ty, refs);
                    acc = MPat::Con {
                        key: "Builtin.:".to_string(),
                        args: vec![mp, acc],
                    };
                }
                acc
            }
            Pat::Con(q, args, _) => {
                let raw_key = self.checker.resolve_key(&qkey(q));
                let key = self.canonical_con_key(&raw_key);
                let val_args: Vec<&Pat> = args.iter().filter(|p| !matches!(p, Pat::TyArg(..))).collect();
                let info = if self.pat_needs_field_tys(pat) {
                    let resolved = self.resolve_ty(ty, refs);
                    let inner = strip_poly_wrappers(&resolved);
                    self.con_inhabits(&key, inner, refs, 0)
                } else {
                    None
                };
                let margs = match info {
                    Some(ic) if ic.field_tys.len() == val_args.len() => val_args
                        .iter()
                        .zip(&ic.field_tys)
                        .map(|(p, ft)| self.convert_pat(p, ft, &ic.next_refs))
                        .collect(),
                    _ => val_args
                        .iter()
                        .map(|p| self.convert_pat(p, &Ty::Con(String::new()), refs))
                        .collect(),
                };
                MPat::Con { key, args: margs }
            }
            Pat::Rec { con, fields, .. } => {
                let raw_key = self.checker.resolve_key(&qkey(con));
                let key = self.canonical_con_key(&raw_key);
                let Some(dcon) = self.checker.env.datacons.get(&key) else {
                    return MPat::Opaque;
                };
                let arity = dcon.arity;
                let field_names = dcon.fields.clone();
                let info = if self.pat_needs_field_tys(pat) {
                    let resolved = self.resolve_ty(ty, refs);
                    let inner = strip_poly_wrappers(&resolved);
                    self.con_inhabits(&key, inner, refs, 0)
                } else {
                    None
                };
                let (ftys, next_refs) = match info {
                    Some(ic) if ic.field_tys.len() == arity => (ic.field_tys, ic.next_refs),
                    _ => (vec![Ty::Con(String::new()); arity], refs.clone()),
                };
                let mut margs = vec![MPat::Wild; arity];
                for (fname, sub) in fields {
                    if let Some(pos) = field_names.iter().position(|o| o == &fname.name) {
                        if pos < arity {
                            margs[pos] = match sub {
                                Some(p) => self.convert_pat(p, &ftys[pos], &next_refs),
                                None => MPat::Wild,
                            };
                        }
                    }
                }
                MPat::Con { key, args: margs }
            }
            Pat::View(_, sub, _) => {
                let _ = self.convert_pat(sub, &Ty::Con(String::new()), refs);
                if is_irrefutable_pat(self.checker, sub) {
                    MPat::Wild
                } else {
                    MPat::NonCovering
                }
            }
            Pat::PatSyn(q, inner, irref_args, _) => {
                let key = self.checker.resolve_key(&qkey(q));
                let inner_mp = self.convert_pat(inner, ty, refs);
                MPat::PatSyn {
                    key,
                    inner: Box::new(inner_mp),
                    irref_args: *irref_args,
                }
            }
            Pat::Or(alts, _) => {
                if alts.iter().any(|a| is_irrefutable_pat(self.checker, a)) {
                    for a in alts {
                        let _ = self.convert_pat(a, ty, refs);
                    }
                    MPat::Wild
                } else {
                    for a in alts {
                        let _ = self.convert_pat(a, ty, refs);
                    }
                    MPat::Opaque
                }
            }
            Pat::TyArg(..) | Pat::EmbType(..) => MPat::Wild,
            Pat::OpChain(..) | Pat::Splice(..) => MPat::Opaque,
        }
    }

    /// Expands any `Pat::Or` alternatives in a row of patterns into a list of `MPat` rows
    /// (capped at 64 rows to avoid combinatorial blowup) so exhaustiveness and redundancy
    /// checks accurately cover or-patterns.
    fn convert_row_alts(&mut self, pats: &[Pat], tys: &[Ty], refs: &HashMap<u32, Ty>) -> Vec<Vec<MPat>> {
        if !pats.iter().any(pat_has_or) {
            return vec![pats.iter().zip(tys).map(|(p, t)| self.convert_pat(p, t, refs)).collect()];
        }
        let mut rows: Vec<Vec<MPat>> = vec![Vec::with_capacity(pats.len())];
        for (p, t) in pats.iter().zip(tys) {
            let expanded = expand_pat_or(p, 64);
            let mpats: Vec<MPat> = expanded.iter().map(|ep| self.convert_pat(ep, t, refs)).collect();
            let mut next = Vec::new();
            for r in &rows {
                for mp in &mpats {
                    if next.len() >= 64 {
                        break;
                    }
                    let mut nr = r.clone();
                    nr.push(mp.clone());
                    next.push(nr);
                }
            }
            rows = next;
        }
        rows
    }

    fn convert_lit(&self, lit: &Lit, negative: bool, ty: &Ty, refs: &HashMap<u32, Ty>) -> MPat {
        match lit {
            Lit::Int(s) => MPat::Lit(LitKey::Int(canon_int_lit(s, negative))),
            Lit::Frac(s) => MPat::Lit(LitKey::Frac(canon_frac_lit(s, negative))),
            Lit::Char(c) => MPat::Lit(LitKey::Char(*c)),
            Lit::Str(s) => {
                let expand_as_list = s.chars().count() <= 16
                    && (!self.checker.overloaded_strings || self.is_string_ty(ty, refs));
                if expand_as_list {
                    let mut acc = MPat::Con {
                        key: "Builtin.[]".to_string(),
                        args: Vec::new(),
                    };
                    for c in s.chars().rev() {
                        acc = MPat::Con {
                            key: "Builtin.:".to_string(),
                            args: vec![MPat::Lit(LitKey::Char(c)), acc],
                        };
                    }
                    acc
                } else {
                    MPat::Lit(LitKey::Str(s.clone()))
                }
            }
            Lit::Prim(p) => MPat::Lit(LitKey::Prim(format!("{}{p:?}", if negative { "-" } else { "" }))),
        }
    }

    fn check_lazy_inner(&mut self, sub: &Pat, ty: &Ty, refs: &HashMap<u32, Ty>, loc: Loc) {
        let mpat = self.convert_pat(sub, ty, refs);
        if !self.check_uni {
            return;
        }
        let matrix = vec![vec![mpat]];
        let tys = vec![ty.clone()];
        let witnesses = self.uncovered(&matrix, &tys, refs, MAX_SHOWN_WITNESSES + 1, 0);
        if !witnesses.is_empty() {
            let msg = self.format_incomplete(&tys, &witnesses, "an irrefutable pattern");
            self.out_warnings.push((loc, msg, Warning::IncompleteUniPatterns));
        }
    }

    /// Maranget's `U(P, q)`: is pattern vector `q` useful given preceding rows `P`?
    fn is_useful(
        &mut self,
        matrix: &[Vec<MPat>],
        q: &[MPat],
        tys: &[Ty],
        refs: &HashMap<u32, Ty>,
        depth: usize,
    ) -> bool {
        if q.is_empty() {
            return matrix.is_empty();
        }
        if matrix.is_empty() {
            return true;
        }
        if depth > MAX_DEPTH || !self.consume_step() {
            return true;
        }

        // Unwrap any PatSyn in q[0]; for Wild, check COMPLETE sets before unwrapping matrix.
        if let MPat::PatSyn { inner, .. } = &q[0] {
            let mut q2 = q.to_vec();
            q2[0] = unwrap_patsyn(inner).clone();
            return self.is_useful(matrix, &q2, tys, refs, depth);
        }

        if matches!(&q[0], MPat::Wild)
            && !self.checker.env.complete_sets.is_empty()
            && matrix.iter().any(|r| matches!(&r[0], MPat::PatSyn { .. }))
        {
            if let Some(members) = self.covered_complete_set(matrix, &tys[0], refs) {
                for m in &members {
                    let spec_p = self.specialize_complete_member(matrix, m);
                    if self.is_useful(&spec_p, &q[1..], &tys[1..], refs, depth + 1) {
                        return true;
                    }
                }
                return false;
            }
        }

        // Unwrap PatSyn in column 0 of matrix for standard constructor/literal/default matching.
        let unwrapped_matrix;
        let matrix = if matrix.iter().any(|r| matches!(&r[0], MPat::PatSyn { .. })) {
            unwrapped_matrix = unwrap_col0_patsyn(matrix);
            unwrapped_matrix.as_slice()
        } else {
            matrix
        };

        // Only query `single_boxing_con` (which resolves `tys[0]`) when column 0 actually
        // mixes a boxing constructor (`I#`, `C#`, ...) with a bare `Lit`.
        let has_box_con = matches!(&q[0], MPat::Con { key, .. } if is_boxing_con(key))
            || matrix
                .iter()
                .any(|r| matches!(&r[0], MPat::Con { key, .. } if is_boxing_con(key)));
        let has_lit = matches!(&q[0], MPat::Lit(_))
            || matrix.iter().any(|r| matches!(&r[0], MPat::Lit(_)));
        let (matrix_owned, q_owned);
        let (matrix, q) = if has_box_con && has_lit {
            if let Some(box_con) = self.single_boxing_con(&tys[0], refs) {
                let uses_box = matches!(&q[0], MPat::Con { key, .. } if key == &box_con)
                    || matrix
                        .iter()
                        .any(|r| matches!(&r[0], MPat::Con { key, .. } if key == &box_con));
                if uses_box {
                    matrix_owned = lift_box_lits_matrix(matrix, &box_con);
                    q_owned = lift_box_lits_row(q, &box_con);
                    (matrix_owned.as_slice(), q_owned.as_slice())
                } else {
                    (matrix, q)
                }
            } else {
                (matrix, q)
            }
        } else {
            (matrix, q)
        };

        match &q[0] {
            MPat::Con { key, args } => {
                let spec_p = specialize_con(matrix, key, args.len());
                if spec_p.is_empty() {
                    return true;
                }
                let resolved = self.resolve_ty(&tys[0], refs);
                let inner = strip_poly_wrappers(&resolved);
                let (field_tys, next_refs) = match self.con_inhabits(key, inner, refs, 0) {
                    Some(ic) if ic.field_tys.len() == args.len() => (ic.field_tys, ic.next_refs),
                    // Conservative fallback: do not mark a typechecked pattern redundant
                    // if we couldn't compute its field types.
                    _ => (vec![Ty::Con(String::new()); args.len()], refs.clone()),
                };
                let mut spec_q = Vec::with_capacity(args.len() + q.len() - 1);
                spec_q.extend(args.iter().cloned());
                spec_q.extend(q[1..].iter().cloned());
                let mut spec_tys = Vec::with_capacity(field_tys.len() + tys.len() - 1);
                spec_tys.extend(field_tys);
                spec_tys.extend(tys[1..].iter().cloned());
                self.is_useful(&spec_p, &spec_q, &spec_tys, &next_refs, depth + 1)
            }
            MPat::Lit(lit) => {
                let spec_p = specialize_lit(matrix, lit);
                self.is_useful(&spec_p, &q[1..], &tys[1..], refs, depth + 1)
            }
            MPat::Opaque | MPat::NonCovering => {
                let def_p = default_matrix(matrix);
                self.is_useful(&def_p, &q[1..], &tys[1..], refs, depth + 1)
            }
            MPat::PatSyn { .. } => unreachable!("unwrapped above"),
            MPat::Wild => {
                let col_con_key = matrix.iter().find_map(|r| match &r[0] {
                    MPat::Con { key, .. } => Some(key.as_str()),
                    _ => None,
                });
                // When no constructor appears in column 0, `seen` is empty so `complete` is
                // guaranteed false; skip `type_shape` and go straight to `default_matrix`.
                if col_con_key.is_none() {
                    let def_p = default_matrix(matrix);
                    return self.is_useful(&def_p, &q[1..], &tys[1..], refs, depth + 1);
                }
                match self.type_shape(&tys[0], refs, col_con_key) {
                    TypeShape::Adt(cons) if !cons.is_empty() => {
                        let seen: HashSet<&str> = matrix
                            .iter()
                            .filter_map(|r| match &r[0] {
                                MPat::Con { key, .. } => Some(key.as_str()),
                                _ => None,
                            })
                            .collect();
                        let complete = cons.iter().all(|c| seen.contains(c.key.as_str()));
                        if complete {
                            for c in &cons {
                                let spec_p = specialize_con(matrix, &c.key, c.arity);
                                let mut spec_q = Vec::with_capacity(c.arity + q.len() - 1);
                                spec_q.extend(std::iter::repeat_n(MPat::Wild, c.arity));
                                spec_q.extend(q[1..].iter().cloned());
                                let mut spec_tys = Vec::with_capacity(c.arity + tys.len() - 1);
                                spec_tys.extend(c.field_tys.iter().cloned());
                                spec_tys.extend(tys[1..].iter().cloned());
                                if self.is_useful(&spec_p, &spec_q, &spec_tys, &c.next_refs, depth + 1) {
                                    return true;
                                }
                            }
                            false
                        } else {
                            let def_p = default_matrix(matrix);
                            self.is_useful(&def_p, &q[1..], &tys[1..], refs, depth + 1)
                        }
                    }
                    // Empty ADT (`Void`) or Infinite type: a lazy wildcard `_` is useful
                    // iff the remaining columns are useful against `D(P)`.
                    TypeShape::Adt(_) | TypeShape::Infinite => {
                        let def_p = default_matrix(matrix);
                        self.is_useful(&def_p, &q[1..], &tys[1..], refs, depth + 1)
                    }
                }
            }
        }
    }

    /// Computes up to `limit` uncovered witness vectors for matrix `matrix` over `tys`.
    fn uncovered(
        &mut self,
        matrix: &[Vec<MPat>],
        tys: &[Ty],
        refs: &HashMap<u32, Ty>,
        limit: usize,
        depth: usize,
    ) -> Vec<Vec<Witness>> {
        if limit == 0 {
            return Vec::new();
        }
        if tys.is_empty() {
            return if matrix.is_empty() {
                vec![Vec::new()]
            } else {
                Vec::new()
            };
        }
        if depth > MAX_DEPTH || !self.consume_step() {
            return Vec::new();
        }
        // Short-circuit: an all-Wild row covers every value in all remaining columns.
        if matrix
            .iter()
            .any(|r| r.iter().all(|p| matches!(unwrap_patsyn(p), MPat::Wild)))
        {
            return Vec::new();
        }
        // Conservative: when column 0 contains an Opaque pattern (OverloadedLists on a non-list
        // type, splice), or its type comes from a failed/poisoned binding, we cannot prove that
        // column 0 leaves values uncovered. Note: `MPat::NonCovering` (e.g. refutable view
        // patterns) intentionally does NOT suppress incomplete warnings.
        if matrix
            .iter()
            .any(|r| matches!(unwrap_patsyn(&r[0]), MPat::Opaque))
            || touches_poisoned_meta(&self.checker.metas, &tys[0])
        {
            return Vec::new();
        }

        // Check `{-# COMPLETE ... #-}` sets when column 0 uses at least one pattern synonym.
        if !self.checker.env.complete_sets.is_empty()
            && matrix.iter().any(|r| matches!(&r[0], MPat::PatSyn { .. }))
        {
            if let Some(members) = self.covered_complete_set(matrix, &tys[0], refs) {
                let mut out = Vec::new();
                for m in members {
                    if out.len() >= limit {
                        break;
                    }
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    let rem = limit - out.len();
                    let spec_p = self.specialize_complete_member(matrix, &m);
                    let tail_wits = self.uncovered(&spec_p, &tys[1..], refs, rem, depth + 1);
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    for tw in tail_wits {
                        let mut row = Vec::with_capacity(1 + tw.len());
                        row.push(Witness::Con {
                            key: m.clone(),
                            args: Vec::new(),
                        });
                        row.extend(tw);
                        out.push(row);
                        if out.len() >= limit {
                            break;
                        }
                    }
                }
                return out;
            }
        }

        // Unwrap any PatSyn in column 0 to its expanded underlying pattern for normal checking.
        let unwrapped_matrix;
        let matrix = if matrix.iter().any(|r| matches!(&r[0], MPat::PatSyn { .. })) {
            unwrapped_matrix = unwrap_col0_patsyn(matrix);
            unwrapped_matrix.as_slice()
        } else {
            matrix
        };

        // Lift bare `Lit` patterns only when column 0 has both a boxing constructor and a Lit.
        let has_box_con = matrix
            .iter()
            .any(|r| matches!(&r[0], MPat::Con { key, .. } if is_boxing_con(key)));
        let has_lit = matrix.iter().any(|r| matches!(&r[0], MPat::Lit(_)));
        let matrix_owned;
        let matrix = if has_box_con && has_lit {
            if let Some(box_con) = self.single_boxing_con(&tys[0], refs) {
                if matrix
                    .iter()
                    .any(|r| matches!(&r[0], MPat::Con { key, .. } if key == &box_con))
                {
                    matrix_owned = lift_box_lits_matrix(matrix, &box_con);
                    matrix_owned.as_slice()
                } else {
                    matrix
                }
            } else {
                matrix
            }
        } else {
            matrix
        };

        let col_con_key = matrix.iter().find_map(|r| match &r[0] {
            MPat::Con { key, .. } => Some(key.as_str()),
            _ => None,
        });
        let col_has_con = col_con_key.is_some();

        // Fast path: when matrix is non-empty and column 0 has no constructors (only Wild / Lit),
        // avoid calling `type_shape` and go straight to `default_matrix` + recurse.
        if !matrix.is_empty() && !col_has_con {
            let def_p = default_matrix(matrix);
            return self
                .uncovered(&def_p, &tys[1..], refs, limit, depth + 1)
                .into_iter()
                .map(|mut w| {
                    w.insert(0, Witness::Wild);
                    w
                })
                .collect();
        }

        match self.type_shape(&tys[0], refs, col_con_key) {
            TypeShape::Adt(cons) => {
                if cons.is_empty() {
                    // Empty / uninhabited type (e.g. `Void` or `EqT Int Bool`):
                    // An empty match (`case v of {}`) is exhaustive.
                    if matrix.is_empty() {
                        return Vec::new();
                    }
                    // Otherwise (e.g. `f :: Void -> Bool -> Int; f _ True = 1`),
                    // lazy `Void` values can still reach later columns via `D(P)`.
                    let def_p = default_matrix(matrix);
                    return self
                        .uncovered(&def_p, &tys[1..], refs, limit, depth + 1)
                        .into_iter()
                        .map(|mut w| {
                            w.insert(0, Witness::Wild);
                            w
                        })
                        .collect();
                }

                if matrix.is_empty() {
                    if depth == 0 {
                        // Top-level empty case on an inhabited ADT: list missing constructors.
                        return cons
                            .iter()
                            .take(limit)
                            .map(|c| {
                                let mut row = Vec::with_capacity(tys.len());
                                row.push(Witness::Con {
                                    key: c.key.clone(),
                                    args: vec![Witness::Wild; c.arity],
                                });
                                row.extend(std::iter::repeat_n(Witness::Wild, tys.len() - 1));
                                row
                            })
                            .collect();
                    }
                    return vec![vec![Witness::Wild; tys.len()]];
                }

                let seen: HashSet<&str> = matrix
                    .iter()
                    .filter_map(|r| match &r[0] {
                        MPat::Con { key, .. } => Some(key.as_str()),
                        _ => None,
                    })
                    .collect();
                let mut out = Vec::new();

                // 1. Missing constructors (not matched in column 0): uncovered wherever `D(P)` is.
                let def_p = default_matrix(matrix);
                for c in &cons {
                    if out.len() >= limit {
                        break;
                    }
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    if seen.contains(c.key.as_str()) {
                        continue;
                    }
                    let rem = limit - out.len();
                    let tail_wits = self.uncovered(&def_p, &tys[1..], &c.next_refs, rem, depth + 1);
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    for tw in tail_wits {
                        let mut row = Vec::with_capacity(1 + tw.len());
                        row.push(Witness::Con {
                            key: c.key.clone(),
                            args: vec![Witness::Wild; c.arity],
                        });
                        row.extend(tw);
                        out.push(row);
                        if out.len() >= limit {
                            break;
                        }
                    }
                }

                // 2. Seen constructors: check whether their sub-patterns + remaining columns are covered.
                for c in &cons {
                    if out.len() >= limit {
                        break;
                    }
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    if !seen.contains(c.key.as_str()) {
                        continue;
                    }
                    let rem = limit - out.len();
                    let spec_p = specialize_con(matrix, &c.key, c.arity);
                    let mut spec_tys = Vec::with_capacity(c.arity + tys.len() - 1);
                    spec_tys.extend(c.field_tys.iter().cloned());
                    spec_tys.extend(tys[1..].iter().cloned());
                    let sub_wits = self.uncovered(&spec_p, &spec_tys, &c.next_refs, rem, depth + 1);
                    if self.steps_left == 0 {
                        return Vec::new();
                    }
                    for sw in sub_wits {
                        let (field_wits, rest_wits) = sw.split_at(c.arity);
                        let mut row = Vec::with_capacity(1 + rest_wits.len());
                        row.push(Witness::Con {
                            key: c.key.clone(),
                            args: field_wits.to_vec(),
                        });
                        row.extend_from_slice(rest_wits);
                        out.push(row);
                        if out.len() >= limit {
                            break;
                        }
                    }
                }
                out
            }
            TypeShape::Infinite => {
                // Conservative: if `type_shape` fell back to `Infinite` (e.g. an unreduced
                // type family returning a GADT, or step budget exhaustion) while column 0
                // matches concrete constructors, do NOT drop all `MPat::Con` rows and falsely
                // claim `_` is unmatched.
                if col_has_con {
                    return Vec::new();
                }
                // Since `D(P) ⊆ S(l, P)` for every literal `l` and the domain is infinite,
                // uncovered values are completely characterized by `D(P)` with `_` in column 0.
                let def_p = default_matrix(matrix);
                self.uncovered(&def_p, &tys[1..], refs, limit, depth + 1)
                    .into_iter()
                    .map(|mut w| {
                        w.insert(0, Witness::Wild);
                        w
                    })
                    .collect()
            }
        }
    }

    /// Runs redundancy + exhaustiveness checking over a sequence of rows `(pats, rhs, loc)`.
    fn check_rows(
        &mut self,
        rows: &[(&[Pat], &Rhs, Loc)],
        tys: &[Ty],
        match_loc: Loc,
        context_desc: &str,
        incomplete_flag: Warning,
    ) {
        let check_overlap = self
            .checker
            .warning_options
            .level(Warning::OverlappingPatterns)
            .is_some();
        let check_incomplete = self.checker.warning_options.level(incomplete_flag).is_some();
        let check_uni = self
            .checker
            .warning_options
            .level(Warning::IncompleteUniPatterns)
            .is_some();
        if !check_overlap && !check_incomplete && !check_uni {
            return;
        }

        let refs = HashMap::new();
        let mut covered: Vec<Vec<MPat>> = Vec::with_capacity(rows.len());

        for (pats, rhs, row_loc) in rows {
            let expanded_rows = self.convert_row_alts(pats, tys, &refs);
            let useful = expanded_rows
                .iter()
                .any(|mpats| self.is_useful(&covered, mpats, tys, &refs, 0));
            if !useful {
                if check_overlap {
                    let msg = format!("Pattern match is redundant\nIn {context_desc}");
                    self.out_warnings.push((*row_loc, msg, Warning::OverlappingPatterns));
                }
                continue;
            }

            match &rhs.body {
                Body::Plain(_) => {
                    covered.extend(expanded_rows);
                }
                Body::Guarded(alts) => {
                    let mut guard_covered = false;
                    let mut guard_refined: Vec<Vec<MPat>> = Vec::new();
                    for (stmts, expr) in alts {
                        if guard_covered {
                            if check_overlap {
                                let gloc = first_guard_loc(stmts, expr.loc(), *row_loc);
                                let msg = format!("Pattern match is redundant\nIn {context_desc}");
                                self.out_warnings.push((gloc, msg, Warning::OverlappingPatterns));
                            }
                            continue;
                        }
                        if is_unconditional_guard(self.checker, stmts) {
                            guard_covered = true;
                        } else if expanded_rows.len() == 1 {
                            if let Some(refined) =
                                self.guard_refined_row(pats, &expanded_rows[0], tys, stmts, &refs)
                            {
                                guard_refined.push(refined);
                            }
                        }
                    }
                    if guard_covered {
                        covered.extend(expanded_rows);
                    } else {
                        covered.extend(guard_refined);
                    }
                }
            }
        }

        if check_incomplete {
            let witnesses = self.uncovered(&covered, tys, &refs, MAX_SHOWN_WITNESSES + 1, 0);
            if !witnesses.is_empty() {
                let msg = if tys.is_empty() {
                    format!(
                        "Pattern match(es) are non-exhaustive\nIn {context_desc}:\n    Guards do not cover entire pattern space"
                    )
                } else {
                    self.format_incomplete(tys, &witnesses, context_desc)
                };
                self.out_warnings.push((match_loc, msg, incomplete_flag));
            }
        }
    }

    /// When a guarded alternative consists solely of unconditional guards and pattern-guard
    /// bindings `pat <- param` targeting distinct wildcard parameter columns of the row,
    /// returns the refined pattern row covered by that guard alternative (e.g.
    /// `literal s | Left a <- s = ... | Right b <- s = ...`).
    fn guard_refined_row(
        &mut self,
        pats: &[Pat],
        mpats: &[MPat],
        tys: &[Ty],
        stmts: &[Stmt],
        refs: &HashMap<u32, Ty>,
    ) -> Option<Vec<MPat>> {
        let mut param_cols: HashMap<&str, usize> = HashMap::new();
        for (col, (p, mp)) in pats.iter().zip(mpats).enumerate() {
            if matches!(mp, MPat::Wild) {
                if let Some(name) = param_var_name(p) {
                    param_cols.insert(name, col);
                }
            }
        }
        if param_cols.is_empty() {
            return None;
        }
        let mut refined = mpats.to_vec();
        let mut refined_any = false;
        let mut used_cols: HashSet<usize> = HashSet::new();
        for stmt in stmts {
            match stmt {
                Stmt::Let { decls, .. } => {
                    for d in decls {
                        remove_decl_bound_names(d, &mut param_cols);
                    }
                }
                Stmt::Expr { expr, .. } => {
                    if !is_always_true_expr(expr) {
                        return None;
                    }
                }
                Stmt::Bind { pat, expr, .. } => {
                    if is_irrefutable_pat(self.checker, pat) {
                        remove_pat_bound_names(pat, &mut param_cols);
                    } else if let Some(col) = expr_param_col(expr, &param_cols) {
                        if !used_cols.insert(col) {
                            return None;
                        }
                        refined[col] = self.convert_pat(pat, &tys[col], refs);
                        refined_any = true;
                        remove_pat_bound_names(pat, &mut param_cols);
                    } else {
                        return None;
                    }
                }
            }
        }
        refined_any.then_some(refined)
    }

    fn format_incomplete(&self, tys: &[Ty], witnesses: &[Vec<Witness>], context_desc: &str) -> String {
        let all_known = tys.iter().all(|t| !matches!(t, Ty::Con(n) if n.is_empty()));
        let header = if all_known {
            let type_list: Vec<String> = tys
                .iter()
                .map(|t| format!("‘{}’", self.checker.show(&self.checker.metas.zonk(t))))
                .collect();
            format!("Patterns of type {} not matched:", type_list.join(", "))
        } else {
            "Patterns not matched:".to_string()
        };
        let truncated = witnesses.len() > MAX_SHOWN_WITNESSES;
        let shown: Vec<String> = witnesses
            .iter()
            .take(MAX_SHOWN_WITNESSES)
            .map(|row| format_witness_row(row))
            .collect();

        if shown.len() == 1 && !truncated {
            format!(
                "Pattern match(es) are non-exhaustive\nIn {context_desc}: {header} {}",
                shown[0]
            )
        } else {
            let mut msg = format!(
                "Pattern match(es) are non-exhaustive\nIn {context_desc}:\n    {header}"
            );
            for w in &shown {
                msg.push_str(&format!("\n        {w}"));
            }
            if truncated {
                msg.push_str("\n        ...");
            }
            msg
        }
    }

    /// Returns the members of a `{-# COMPLETE ... #-}` set that is fully covered (with
    /// irrefutable argument sub-patterns) in column 0 of `matrix` and compatible with `ty`.
    fn covered_complete_set(
        &mut self,
        matrix: &[Vec<MPat>],
        ty: &Ty,
        refs: &HashMap<u32, Ty>,
    ) -> Option<Vec<String>> {
        let mut covered: HashSet<String> = HashSet::new();
        for row in matrix {
            let mut cur = &row[0];
            while let MPat::PatSyn { key, inner, irref_args } = cur {
                if *irref_args {
                    covered.insert(key.clone());
                    covered.insert(self.checker.resolve_key(key));
                }
                cur = inner;
            }
            if let MPat::Con { key, args } = cur {
                if args.iter().all(|a| matches!(unwrap_patsyn(a), MPat::Wild)) {
                    covered.insert(key.clone());
                    covered.insert(self.checker.resolve_key(key));
                }
            }
        }
        if covered.is_empty() {
            return None;
        }
        let resolved_tc = {
            let resolved = self.resolve_ty(ty, refs);
            let inner = strip_poly_wrappers(&resolved);
            match inner.split_apps().0 {
                Ty::Con(tc) if !tc.is_empty() => Some(tc.clone()),
                _ => None,
            }
        };
        for (members, opt_tycon) in &self.checker.env.complete_sets {
            if members.is_empty() {
                continue;
            }
            if let Some(target_tc) = opt_tycon {
                if let Some(actual_tc) = &resolved_tc {
                    if !same_tycon_name(actual_tc, target_tc)
                        && self.checker.resolve_key(actual_tc) != self.checker.resolve_key(target_tc)
                    {
                        continue;
                    }
                }
            }
            if members
                .iter()
                .all(|m| covered.contains(m) || covered.contains(&self.checker.resolve_key(m)))
            {
                return Some(members.clone());
            }
        }
        None
    }

    fn specialize_complete_member(&self, matrix: &[Vec<MPat>], member: &str) -> Vec<Vec<MPat>> {
        let resolved_member = self.checker.resolve_key(member);
        let mut out = Vec::new();
        for row in matrix {
            if matches!(unwrap_patsyn(&row[0]), MPat::Wild) {
                out.push(row[1..].to_vec());
                continue;
            }
            let mut cur = &row[0];
            let mut matched = false;
            while let MPat::PatSyn { key, inner, irref_args } = cur {
                if *irref_args && (key == member || self.checker.resolve_key(key) == resolved_member) {
                    matched = true;
                    break;
                }
                cur = inner;
            }
            if !matched {
                if let MPat::Con { key, args } = cur {
                    if (key == member || self.checker.resolve_key(key) == resolved_member)
                        && args.iter().all(|a| matches!(unwrap_patsyn(a), MPat::Wild))
                    {
                        matched = true;
                    }
                }
            }
            if matched {
                out.push(row[1..].to_vec());
            }
        }
        out
    }
}

fn unwrap_patsyn(mut p: &MPat) -> &MPat {
    while let MPat::PatSyn { inner, .. } = p {
        p = inner;
    }
    p
}

fn unwrap_col0_patsyn(matrix: &[Vec<MPat>]) -> Vec<Vec<MPat>> {
    matrix
        .iter()
        .map(|row| {
            let mut r = row.clone();
            if matches!(&r[0], MPat::PatSyn { .. }) {
                r[0] = unwrap_patsyn(&r[0]).clone();
            }
            r
        })
        .collect()
}

fn is_opaque_tycon(checker: &Checker, tc_name: &str) -> bool {
    tc_name == ARROW
        || tc_name == "GHC.Types.->"
        || tc_name.starts_with("GHC.Prim.")
        || matches!(
            tc_name,
            "GHC.Types.Any"
                | "GHC.Types.Symbol"
                | "GHC.Types.Nat"
                | "GHC.Types.Type"
                | "GHC.Types.Constraint"
                | "GHC.Types.RuntimeRep"
                | "GHC.Types.Levity"
                | "GHC.Types.Multiplicity"
        )
        || checker.env.families.contains_key(tc_name)
        || checker.env.classes.contains_key(tc_name)
}

fn is_empty_adt(checker: &Checker, tc_name: &str) -> bool {
    if checker
        .env
        .tycons
        .get(tc_name)
        .is_some_and(|t| t.is_boot_abstract)
    {
        return false;
    }
    checker
        .env
        .data_decls
        .get(tc_name)
        .is_some_and(|(_, dd)| !dd.newtype && dd.cons.is_empty())
}

fn is_literal_backed_tycon(tc_name: &str, cons: &[String]) -> bool {
    if cons.len() == 1 && is_boxing_con(&cons[0]) {
        return true;
    }
    matches!(
        tc_name,
        "GHC.Num.Integer.Integer"
            | "GHC.Num.Integer.Natural"
            | "GHC.Num.Natural.Natural"
            | "GHC.Integer.Type.Integer"
            | "GHC.Natural.Natural"
    )
}

fn lift_box_lits_row(row: &[MPat], box_con: &str) -> Vec<MPat> {
    let mut out = row.to_vec();
    if let Some(MPat::Lit(l)) = out.first().cloned() {
        out[0] = MPat::Con {
            key: box_con.to_string(),
            args: vec![MPat::Lit(l)],
        };
    }
    out
}

fn lift_box_lits_matrix(matrix: &[Vec<MPat>], box_con: &str) -> Vec<Vec<MPat>> {
    matrix.iter().map(|r| lift_box_lits_row(r, box_con)).collect()
}

fn specialize_con(matrix: &[Vec<MPat>], con_key: &str, arity: usize) -> Vec<Vec<MPat>> {
    let mut out = Vec::new();
    for row in matrix {
        match &row[0] {
            MPat::Con { key, args } if key == con_key && args.len() == arity => {
                let mut r = Vec::with_capacity(arity + row.len() - 1);
                r.extend(args.iter().cloned());
                r.extend(row[1..].iter().cloned());
                out.push(r);
            }
            MPat::Wild => {
                let mut r = Vec::with_capacity(arity + row.len() - 1);
                r.extend(std::iter::repeat_n(MPat::Wild, arity));
                r.extend(row[1..].iter().cloned());
                out.push(r);
            }
            _ => {}
        }
    }
    out
}

fn specialize_lit(matrix: &[Vec<MPat>], lit: &LitKey) -> Vec<Vec<MPat>> {
    let mut out = Vec::new();
    for row in matrix {
        match &row[0] {
            MPat::Lit(l) if l == lit => out.push(row[1..].to_vec()),
            MPat::Wild => out.push(row[1..].to_vec()),
            _ => {}
        }
    }
    out
}

fn default_matrix(matrix: &[Vec<MPat>]) -> Vec<Vec<MPat>> {
    let mut out = Vec::new();
    for row in matrix {
        if matches!(&row[0], MPat::Wild) {
            out.push(row[1..].to_vec());
        }
    }
    out
}

fn is_eq_pred(class: &str) -> bool {
    matches!(
        class,
        "Builtin.~" | "GHC.Types.~" | "Builtin.~~" | "GHC.Types.~~" | "GHC.Prim.~#"
    )
}

fn is_insoluble_constraint_class(class: &str) -> bool {
    class == "TypeError"
        || class.ends_with(".TypeError")
        || class == "GHC.Internal.TypeError.Unsatisfiable"
        || class == "GHC.TypeError.Unsatisfiable"
}

fn is_gadt_tycon(checker: &Checker, tc_name: &str) -> bool {
    let Some(info) = checker.env.tycons.get(tc_name) else {
        return false;
    };
    for ck in &info.cons {
        let Some(con) = checker.env.datacons.get(ck) else {
            continue;
        };
        if con.scheme.preds.iter().any(|p| is_eq_pred(&p.class)) {
            return true;
        }
        let mut cur = &con.scheme.ty;
        for _ in 0..con.arity {
            if let Some((_, r)) = cur.as_fun() {
                cur = r;
            }
        }
        let (_, args) = cur.split_apps();
        let mut seen = Vec::new();
        for a in args {
            match a {
                Ty::Gen(g) if !seen.contains(g) => seen.push(*g),
                _ => return true,
            }
        }
    }
    false
}

fn is_irrefutable_pat(checker: &Checker, pat: &Pat) -> bool {
    match pat {
        Pat::Var(..) | Pat::Wild(_) | Pat::Lazy(..) | Pat::TyArg(..) | Pat::EmbType(..) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::PatSyn(_, sub, _, _)
        | Pat::View(_, sub, _) => is_irrefutable_pat(checker, sub),
        Pat::Tuple(ps, _) => ps.iter().all(|p| is_irrefutable_pat(checker, p)),
        Pat::Or(ps, _) => ps.iter().any(|p| is_irrefutable_pat(checker, p)),
        Pat::Con(q, args, _) => {
            let key = checker.resolve_key(&qkey(q));
            let single = checker
                .env
                .datacons
                .get(&key)
                .and_then(|d| checker.env.tycons.get(&d.tycon))
                .is_some_and(|t| t.cons.len() == 1);
            single && args.iter().all(|a| is_irrefutable_pat(checker, a))
        }
        Pat::Rec { con, fields, .. } => {
            let key = checker.resolve_key(&qkey(con));
            let single = checker
                .env
                .datacons
                .get(&key)
                .and_then(|d| checker.env.tycons.get(&d.tycon))
                .is_some_and(|t| t.cons.len() == 1);
            single
                && fields
                    .iter()
                    .all(|(_, sub)| sub.as_ref().is_none_or(|p| is_irrefutable_pat(checker, p)))
        }
        _ => false,
    }
}

fn is_unconditional_guard(checker: &Checker, stmts: &[Stmt]) -> bool {
    stmts.iter().all(|s| match s {
        Stmt::Let { .. } => true,
        Stmt::Expr { expr, .. } => is_always_true_expr(expr),
        Stmt::Bind { pat, .. } => is_irrefutable_pat(checker, pat),
    })
}

fn param_var_name(pat: &Pat) -> Option<&str> {
    match pat {
        Pat::Var(v, _) => Some(v.as_str()),
        Pat::As(v, _, _) => Some(v.as_str()),
        Pat::Bang(inner, _) | Pat::Lazy(inner, _) | Pat::Sig(inner, _, _) | Pat::PatSyn(_, inner, _, _) => {
            param_var_name(inner)
        }
        _ => None,
    }
}

fn expr_param_col(expr: &Expr, param_cols: &HashMap<&str, usize>) -> Option<usize> {
    match expr {
        Expr::Sig(inner, _, _) => expr_param_col(inner, param_cols),
        Expr::Var(q, _) if q.qual.is_none() => param_cols.get(q.name.as_str()).copied(),
        _ => None,
    }
}

fn remove_pat_bound_names(pat: &Pat, param_cols: &mut HashMap<&str, usize>) {
    match pat {
        Pat::Var(v, _) => {
            param_cols.remove(v.as_str());
        }
        Pat::As(v, inner, _) => {
            param_cols.remove(v.as_str());
            remove_pat_bound_names(inner, param_cols);
        }
        Pat::Bang(inner, _)
        | Pat::Lazy(inner, _)
        | Pat::Sig(inner, _, _)
        | Pat::PatSyn(_, inner, _, _)
        | Pat::View(_, inner, _) => {
            remove_pat_bound_names(inner, param_cols);
        }
        Pat::Con(_, args, _) | Pat::Tuple(args, _) | Pat::List(args, _) => {
            for a in args {
                remove_pat_bound_names(a, param_cols);
            }
        }
        Pat::Rec { fields, .. } => {
            for (f, sub) in fields {
                if let Some(p) = sub {
                    remove_pat_bound_names(p, param_cols);
                } else {
                    param_cols.remove(f.name.as_str());
                }
            }
        }
        _ => {}
    }
}

fn remove_decl_bound_names(decl: &Decl, param_cols: &mut HashMap<&str, usize>) {
    match decl {
        Decl::Fun { name, .. } => {
            param_cols.remove(name.as_str());
        }
        Decl::PatBind { pat, .. } => remove_pat_bound_names(pat, param_cols),
        Decl::MultBind { decl, .. } => remove_decl_bound_names(decl, param_cols),
        Decl::Many(ds) => {
            for d in ds {
                remove_decl_bound_names(d, param_cols);
            }
        }
        _ => {}
    }
}

fn is_always_true_expr(expr: &Expr) -> bool {
    match expr {
        Expr::Sig(inner, _, _) => is_always_true_expr(inner),
        Expr::Con(q, _) => {
            q.name == "True"
                && matches!(
                    q.qual.as_deref(),
                    None | Some("GHC.Types" | "GHC.Internal.Types" | "GHC.Internal.Base" | "Base" | "Prelude")
                )
        }
        Expr::Var(q, _) => {
            q.name == "otherwise"
                && matches!(
                    q.qual.as_deref(),
                    None | Some("GHC.Internal.Base" | "GHC.Base" | "Base" | "Prelude")
                )
        }
        _ => false,
    }
}

fn first_guard_loc(stmts: &[Stmt], expr_loc: Loc, fallback: Loc) -> Loc {
    match stmts.first() {
        Some(Stmt::Bind { loc, .. } | Stmt::Let { loc, .. } | Stmt::Expr { loc, .. }) if loc.line > 0 => *loc,
        _ if expr_loc.line > 0 => expr_loc,
        _ => fallback,
    }
}

fn canon_int_lit(digits: &str, negative: bool) -> String {
    let trimmed = digits.trim_start_matches('0');
    if trimmed.is_empty() {
        "0".to_string()
    } else if negative {
        format!("-{trimmed}")
    } else {
        trimmed.to_string()
    }
}

fn canon_frac_lit(text: &str, negative: bool) -> String {
    if negative {
        format!("-{text}")
    } else {
        text.to_string()
    }
}

fn format_witness_row(row: &[Witness]) -> String {
    if row.len() == 1 {
        format_witness(&row[0], false)
    } else {
        row.iter()
            .map(|w| format_witness(w, true))
            .collect::<Vec<_>>()
            .join(" ")
    }
}

fn format_witness(w: &Witness, need_parens: bool) -> String {
    match w {
        Witness::Wild => "_".to_string(),
        Witness::Con { key, args } => {
            if key == "Builtin.[]" && args.is_empty() {
                return "[]".to_string();
            }
            if key == "Builtin.()" && args.is_empty() {
                return "()".to_string();
            }
            if key == "Builtin.(1)" && args.len() == 1 {
                return format!("(# {} #)", format_witness(&args[0], false));
            }
            if key == "Builtin.:" && args.len() == 2 {
                // Collect a cons chain `a : b : ... : tail`.
                let mut elems = vec![&args[0]];
                let mut tail = &args[1];
                while let Witness::Con { key: k, args: a } = tail {
                    if k == "Builtin.:" && a.len() == 2 {
                        elems.push(&a[0]);
                        tail = &a[1];
                    } else {
                        break;
                    }
                }
                if matches!(tail, Witness::Con { key: k, args: a } if k == "Builtin.[]" && a.is_empty()) {
                    let parts: Vec<String> = elems.iter().map(|e| format_witness(e, false)).collect();
                    return format!("[{}]", parts.join(", "));
                }
                let mut parts: Vec<String> = elems.iter().map(|e| format_witness(e, true)).collect();
                parts.push(format_witness(tail, true));
                return format!("({})", parts.join(":"));
            }
            if key.starts_with("Builtin.(,") && key.ends_with(')') {
                let parts: Vec<String> = args.iter().map(|a| format_witness(a, false)).collect();
                return format!("({})", parts.join(", "));
            }
            if let Some(rest) = key.strip_prefix("Builtin.(#_").and_then(|s| s.strip_suffix("#)")) {
                if let Some((idx_s, n_s)) = rest.split_once('|') {
                    if let (Ok(idx), Ok(n)) = (idx_s.parse::<usize>(), n_s.parse::<usize>()) {
                        let inner = args.first().map(|a| format_witness(a, false)).unwrap_or_else(|| "_".into());
                        let mut slots = Vec::with_capacity(n);
                        for i in 0..n {
                            if i == idx {
                                slots.push(inner.clone());
                            } else {
                                slots.push(String::new());
                            }
                        }
                        return format!("(# {} #)", slots.join(" | "));
                    }
                }
            }
            let name = unqualify(key);
            if args.is_empty() {
                return name.to_string();
            }
            if name.starts_with(':') && args.len() == 2 {
                let s = format!(
                    "{} {name} {}",
                    format_witness(&args[0], true),
                    format_witness(&args[1], true)
                );
                return if need_parens { format!("({s})") } else { s };
            }
            let arg_str: Vec<String> = args.iter().map(|a| format_witness(a, true)).collect();
            let s = format!("{name} {}", arg_str.join(" "));
            if need_parens {
                format!("({s})")
            } else {
                s
            }
        }
    }
}

fn pat_has_lazy(pat: &Pat) -> bool {
    match pat {
        Pat::Lazy(..) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::PatSyn(_, sub, _, _)
        | Pat::View(_, sub, _) => pat_has_lazy(sub),
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Con(_, ps, _) | Pat::Or(ps, _) => {
            ps.iter().any(pat_has_lazy)
        }
        Pat::Rec { fields, .. } => fields
            .iter()
            .any(|(_, sub)| sub.as_ref().is_some_and(pat_has_lazy)),
        Pat::OpChain(items, _) => items.iter().any(|item| match item {
            crate::syntax::ast::PatOpItem::Operand(p) => pat_has_lazy(p),
            crate::syntax::ast::PatOpItem::Op(..) => false,
        }),
        _ => false,
    }
}

fn pat_has_or(pat: &Pat) -> bool {
    match pat {
        Pat::Or(..) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::PatSyn(_, sub, _, _)
        | Pat::View(_, sub, _)
        | Pat::Lazy(sub, _) => pat_has_or(sub),
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Con(_, ps, _) => ps.iter().any(pat_has_or),
        Pat::Rec { fields, .. } => fields
            .iter()
            .any(|(_, sub)| sub.as_ref().is_some_and(pat_has_or)),
        _ => false,
    }
}

fn expand_pat_or(pat: &Pat, cap: usize) -> Vec<Pat> {
    if !pat_has_or(pat) {
        return vec![pat.clone()];
    }
    match pat {
        Pat::Or(alts, _) => {
            let mut out = Vec::new();
            for a in alts {
                for ep in expand_pat_or(a, cap) {
                    if out.len() >= cap {
                        return out;
                    }
                    out.push(ep);
                }
            }
            out
        }
        Pat::Con(q, ps, loc) => {
            let mut acc: Vec<Vec<Pat>> = vec![Vec::with_capacity(ps.len())];
            for p in ps {
                let subs = expand_pat_or(p, cap);
                let mut next = Vec::new();
                for r in &acc {
                    for s in &subs {
                        if next.len() >= cap {
                            break;
                        }
                        let mut nr = r.clone();
                        nr.push(s.clone());
                        next.push(nr);
                    }
                }
                acc = next;
            }
            acc.into_iter().map(|args| Pat::Con(q.clone(), args, *loc)).collect()
        }
        Pat::Tuple(ps, loc) => {
            let mut acc: Vec<Vec<Pat>> = vec![Vec::with_capacity(ps.len())];
            for p in ps {
                let subs = expand_pat_or(p, cap);
                let mut next = Vec::new();
                for r in &acc {
                    for s in &subs {
                        if next.len() >= cap {
                            break;
                        }
                        let mut nr = r.clone();
                        nr.push(s.clone());
                        next.push(nr);
                    }
                }
                acc = next;
            }
            acc.into_iter().map(|args| Pat::Tuple(args, *loc)).collect()
        }
        Pat::As(v, sub, loc) => expand_pat_or(sub, cap)
            .into_iter()
            .map(|s| Pat::As(v.clone(), Box::new(s), *loc))
            .collect(),
        Pat::Bang(sub, loc) => expand_pat_or(sub, cap)
            .into_iter()
            .map(|s| Pat::Bang(Box::new(s), *loc))
            .collect(),
        Pat::Sig(sub, ty, loc) => expand_pat_or(sub, cap)
            .into_iter()
            .map(|s| Pat::Sig(Box::new(s), ty.clone(), *loc))
            .collect(),
        Pat::PatSyn(c, sub, irref, loc) => expand_pat_or(sub, cap)
            .into_iter()
            .map(|s| Pat::PatSyn(c.clone(), Box::new(s), *irref, *loc))
            .collect(),
        _ => vec![pat.clone()],
    }
}

fn pat_has_list(pat: &Pat) -> bool {
    match pat {
        Pat::List(..) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::PatSyn(_, sub, _, _)
        | Pat::View(_, sub, _)
        | Pat::Lazy(sub, _) => pat_has_list(sub),
        Pat::Tuple(ps, _) | Pat::Con(_, ps, _) | Pat::Or(ps, _) => ps.iter().any(pat_has_list),
        Pat::Rec { fields, .. } => fields
            .iter()
            .any(|(_, sub)| sub.as_ref().is_some_and(pat_has_list)),
        Pat::OpChain(items, _) => items.iter().any(|item| match item {
            crate::syntax::ast::PatOpItem::Operand(p) => pat_has_list(p),
            crate::syntax::ast::PatOpItem::Op(..) => false,
        }),
        _ => false,
    }
}

fn pat_has_str_lit(pat: &Pat) -> bool {
    match pat {
        Pat::Lit(Lit::Str(_), _) | Pat::NegLit(Lit::Str(_), _) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::PatSyn(_, sub, _, _)
        | Pat::View(_, sub, _)
        | Pat::Lazy(sub, _) => pat_has_str_lit(sub),
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Con(_, ps, _) | Pat::Or(ps, _) => {
            ps.iter().any(pat_has_str_lit)
        }
        Pat::Rec { fields, .. } => fields
            .iter()
            .any(|(_, sub)| sub.as_ref().is_some_and(pat_has_str_lit)),
        Pat::OpChain(items, _) => items.iter().any(|item| match item {
            crate::syntax::ast::PatOpItem::Operand(p) => pat_has_str_lit(p),
            crate::syntax::ast::PatOpItem::Op(..) => false,
        }),
        _ => false,
    }
}

/// Extracts the outermost strict constructor key matched by `pat`, if any.
/// Used to record lightweight `var -> constructor` facts for `-Wincomplete-record-updates`.
pub(crate) fn pat_head_con(checker: &Checker, pat: &Pat) -> Option<String> {
    match pat {
        Pat::As(_, sub, _) | Pat::Bang(sub, _) | Pat::Sig(sub, _, _) | Pat::PatSyn(_, sub, _, _) => {
            pat_head_con(checker, sub)
        }
        Pat::Con(q, _, _) => Some(checker.resolve_key(&qkey(q))),
        Pat::Rec { con, .. } => Some(checker.resolve_key(&qkey(con))),
        _ => None,
    }
}

fn pat_subpats_irrefutable(checker: &Checker, pat: &Pat) -> bool {
    match pat {
        Pat::As(_, sub, _) | Pat::Bang(sub, _) | Pat::Sig(sub, _, _) | Pat::PatSyn(_, sub, _, _) => {
            pat_subpats_irrefutable(checker, sub)
        }
        Pat::Con(_, args, _) => args.iter().all(|a| is_irrefutable_pat(checker, a)),
        Pat::Rec { fields, .. } => fields
            .iter()
            .all(|(_, sub)| sub.as_ref().is_none_or(|p| is_irrefutable_pat(checker, p))),
        _ => false,
    }
}

/// Checks whether a `Decl::Fun` was synthesized by the parser as a field selector for a
/// record pattern synonym (`pattern P { f } = ...`).
pub(crate) fn is_patsyn_selector(clauses: &[Clause]) -> bool {
    clauses.len() == 1
        && matches!(
            &clauses[0].rhs.body,
            Body::Plain(Expr::Var(q, _)) if q.qual.is_none() && q.name.starts_with("sel%x")
        )
}

/// Checks whether a `case` expression was synthesized by `rename::patsyn_update` for a
/// bidirectional record pattern-synonym update.
pub(crate) fn is_patsyn_update_case(alts: &[AstAlt]) -> bool {
    alts.len() == 1
        && matches!(&alts[0].pat, Pat::As(name, _, _) if name.starts_with("$psupd%"))
}

fn display_fun_name(name: &str) -> Option<String> {
    let short = unqualify(name).split('%').next().unwrap_or(name);
    if short == "$sig" {
        return None;
    }
    if let Some(method) = short.strip_prefix("$dm") {
        return Some(method.to_string());
    }
    if let Some(method) = short.strip_suffix("@inst") {
        return Some(method.to_string());
    }
    if short.starts_with('$') {
        return None;
    }
    Some(short.to_string())
}

/// Checks whether a `case` expression is compiler-generated by `do`, `RebindableSyntax` `do`,
/// list comprehension, or deferred-clause desugaring.
pub(crate) fn is_synthetic_case_scrut(scrut: &Expr) -> bool {
    match scrut {
        Expr::Var(q, _) => {
            q.qual.is_none()
                && (q.name.starts_with("$dox%")
                    || q.name.starts_with("$lcx%")
                    || q.name.starts_with("$dfx%")
                    || q.name.starts_with("do%"))
        }
        Expr::Tuple(elems, _) => {
            !elems.is_empty()
                && elems.iter().all(|el| {
                    matches!(
                        el,
                        Some(Expr::Var(q, _)) if q.qual.is_none() && q.name.starts_with("$dfx%")
                    )
                })
        }
        _ => false,
    }
}

/// Checks whether a synthetic `case` scrutinee comes from `do`-block or list-comprehension
/// desugaring (where nested `~p` irrefutable patterns still need checking).
pub(crate) fn is_do_or_comp_scrut(scrut: &Expr) -> bool {
    matches!(
        scrut,
        Expr::Var(q, _)
            if q.qual.is_none()
                && (q.name.starts_with("$dox%")
                    || q.name.starts_with("$lcx%")
                    || q.name.starts_with("do%"))
    )
}

impl Checker {
    #[inline]
    fn pat_warnings_suppressed(&self) -> bool {
        self.suppress_pat_warnings || self.speculative
    }

    #[inline]
    fn pat_warnings_suppressed_at(&self, loc: Loc) -> bool {
        self.pat_warnings_suppressed() || loc.line == 0 || self.th_splice_locs.contains(&loc)
    }

    /// Checks exhaustiveness and redundancy of function equations (`fun_clauses`).
    pub(crate) fn check_clauses_exhaustiveness(&mut self, clauses: &[Clause], arg_tys: &[Ty], name: &str) {
        if clauses.is_empty()
            || self.pat_warnings_suppressed_at(clauses[0].loc)
            || is_patsyn_selector(clauses)
            || arg_tys.iter().any(|t| touches_poisoned_meta(&self.metas, t))
        {
            return;
        }
        let check_overlap = self
            .warning_options
            .level(Warning::OverlappingPatterns)
            .is_some();
        let check_incomplete = self
            .warning_options
            .level(Warning::IncompletePatterns)
            .is_some();
        let check_uni = self
            .warning_options
            .level(Warning::IncompleteUniPatterns)
            .is_some();
        if !check_overlap && !check_incomplete && !check_uni {
            return;
        }
        if !check_incomplete
            && !check_uni
            && clauses.len() == 1
            && matches!(clauses[0].rhs.body, Body::Plain(_))
        {
            return;
        }
        let Some(display) = display_fun_name(name) else {
            return;
        };
        if clauses[0].loc.line == 0 {
            return;
        }
        // For 0-argument bindings, only guarded bindings need guard checking.
        if arg_tys.is_empty()
            && clauses.iter().all(|c| matches!(c.rhs.body, Body::Plain(_)))
        {
            return;
        }
        let filtered: Vec<Vec<Pat>> = if clauses
            .iter()
            .any(|c| c.pats.iter().any(|p| matches!(p, Pat::TyArg(..))))
        {
            clauses
                .iter()
                .map(|c| {
                    c.pats
                        .iter()
                        .filter(|p| !matches!(p, Pat::TyArg(..)))
                        .cloned()
                        .collect()
                })
                .collect()
        } else {
            Vec::new()
        };
        let rows: Vec<(&[Pat], &Rhs, Loc)> = if filtered.is_empty() {
            clauses
                .iter()
                .map(|c| (c.pats.as_slice(), &c.rhs, c.loc))
                .collect()
        } else {
            clauses
                .iter()
                .zip(&filtered)
                .map(|(c, pats)| (pats.as_slice(), &c.rhs, c.loc))
                .collect()
        };
        let ctx_desc = format!("an equation for ‘{display}’");
        let mut pc = PatChecker::new(self);
        pc.check_rows(
            &rows,
            arg_tys,
            clauses[0].loc,
            &ctx_desc,
            Warning::IncompletePatterns,
        );
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks exhaustiveness and redundancy of `case` or `\case` alternatives.
    pub(crate) fn check_case_exhaustiveness(
        &mut self,
        alts: &[AstAlt],
        scrut_ty: &Ty,
        loc: Loc,
        ctx: CaseContext,
    ) {
        if self.pat_warnings_suppressed_at(loc)
            || touches_poisoned_meta(&self.metas, scrut_ty)
        {
            return;
        }
        let check_overlap = self
            .warning_options
            .level(Warning::OverlappingPatterns)
            .is_some();
        let check_incomplete = self
            .warning_options
            .level(Warning::IncompletePatterns)
            .is_some();
        let check_uni = self
            .warning_options
            .level(Warning::IncompleteUniPatterns)
            .is_some();
        if !check_overlap && !check_incomplete && !check_uni {
            return;
        }
        if !check_incomplete
            && !check_uni
            && alts.len() <= 1
            && alts.first().is_none_or(|a| matches!(a.rhs.body, Body::Plain(_)))
        {
            return;
        }
        let rows: Vec<(&[Pat], &Rhs, Loc)> = alts
            .iter()
            .map(|a| (std::slice::from_ref(&a.pat), &a.rhs, a.loc))
            .collect();
        let ctx_desc = match ctx {
            CaseContext::Case => "a case alternative",
            CaseContext::LamCase => "a \\case alternative",
        };
        let mut pc = PatChecker::new(self);
        pc.check_rows(
            &rows,
            std::slice::from_ref(scrut_ty),
            loc,
            ctx_desc,
            Warning::IncompletePatterns,
        );
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks a synthetic `case` generated from a bidirectional record pattern-synonym update,
    /// classifying any non-exhaustiveness under `-Wincomplete-record-updates`.
    pub(crate) fn check_patsyn_update(
        &mut self,
        scrut_var: Option<&str>,
        alts: &[AstAlt],
        scrut_ty: &Ty,
        loc: Loc,
    ) {
        if self.pat_warnings_suppressed_at(loc)
            || touches_poisoned_meta(&self.metas, scrut_ty)
        {
            return;
        }
        if self
            .warning_options
            .level(Warning::IncompleteRecordUpdates)
            .is_none()
        {
            return;
        }
        let Some(Pat::As(_, inner, _)) = alts.first().map(|a| &a.pat) else {
            return;
        };
        if let Some(known) = scrut_var.and_then(|v| self.lookup_known_con(v)) {
            if pat_head_con(self, inner).as_deref() == Some(known)
                && pat_subpats_irrefutable(self, inner)
            {
                return;
            }
        }
        let refs = HashMap::new();
        let mut pc = PatChecker::new(self);
        let mpat = pc.convert_pat(inner, scrut_ty, &refs);
        let matrix = vec![vec![mpat]];
        let witnesses = pc.uncovered(
            &matrix,
            std::slice::from_ref(scrut_ty),
            &refs,
            MAX_SHOWN_WITNESSES + 1,
            0,
        );
        if !witnesses.is_empty() {
            let msg = pc.format_incomplete(
                std::slice::from_ref(scrut_ty),
                &witnesses,
                "a record update",
            );
            pc.out_warnings
                .push((loc, msg, Warning::IncompleteRecordUpdates));
        }
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks nested `~p` irrefutable patterns inside a pattern whose outer match is synthetic
    /// (such as a `do`-block or list-comprehension generator).
    pub(crate) fn check_nested_lazy_pats(&mut self, pat: &Pat, ty: &Ty) {
        if self.pat_warnings_suppressed()
            || self.warning_options.level(Warning::IncompleteUniPatterns).is_none()
            || !pat_has_lazy(pat)
            || touches_poisoned_meta(&self.metas, ty)
        {
            return;
        }
        let refs = HashMap::new();
        let mut pc = PatChecker::new(self);
        let _ = pc.convert_pat(pat, ty, &refs);
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks a lambda's parameter patterns (`-Wincomplete-uni-patterns`).
    pub(crate) fn check_uni_patterns(&mut self, pats: &[Pat], arg_tys: &[Ty], loc: Loc, ctx: UniContext) {
        if self.pat_warnings_suppressed_at(loc)
            || pats.is_empty()
            || arg_tys.iter().any(|t| touches_poisoned_meta(&self.metas, t))
        {
            return;
        }
        if self.warning_options.level(Warning::IncompleteUniPatterns).is_none() {
            return;
        }
        let refs = HashMap::new();
        let mut pc = PatChecker::new(self);
        let mpats: Vec<MPat> = pats
            .iter()
            .zip(arg_tys)
            .map(|(p, t)| pc.convert_pat(p, t, &refs))
            .collect();
        let matrix = vec![mpats];
        let witnesses = pc.uncovered(&matrix, arg_tys, &refs, MAX_SHOWN_WITNESSES + 1, 0);
        if !witnesses.is_empty() {
            let ctx_desc = match ctx {
                UniContext::Lambda => "a lambda abstraction",
                UniContext::PatBind => "a pattern binding",
                UniContext::LazyPat => "an irrefutable pattern",
            };
            let msg = pc.format_incomplete(arg_tys, &witnesses, ctx_desc);
            pc.out_warnings.push((loc, msg, Warning::IncompleteUniPatterns));
        }
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks a pattern binding (`let p = e` / top-level `p = e`).
    pub(crate) fn check_pat_bind(&mut self, pat: &Pat, rhs: &Rhs, ty: &Ty, loc: Loc) {
        if self.pat_warnings_suppressed_at(loc)
            || touches_poisoned_meta(&self.metas, ty)
        {
            return;
        }
        let check_overlap = self
            .warning_options
            .level(Warning::OverlappingPatterns)
            .is_some();
        let check_uni = self
            .warning_options
            .level(Warning::IncompleteUniPatterns)
            .is_some();
        if !check_overlap && !check_uni {
            return;
        }
        if !check_uni && matches!(rhs.body, Body::Plain(_)) {
            return;
        }
        let rows = vec![(std::slice::from_ref(pat), rhs, loc)];
        let mut pc = PatChecker::new(self);
        pc.check_rows(
            &rows,
            std::slice::from_ref(ty),
            loc,
            "a pattern binding",
            Warning::IncompleteUniPatterns,
        );
        self.warnings.extend(pc.out_warnings);
    }

    /// Checks a multi-way `if` expression for redundant and non-exhaustive guards.
    pub(crate) fn check_multi_if(&mut self, alts: &[(Vec<Stmt>, Expr)], loc: Loc) {
        if self.pat_warnings_suppressed_at(loc) {
            return;
        }
        let check_overlap = self
            .warning_options
            .level(Warning::OverlappingPatterns)
            .is_some();
        let check_incomplete = self
            .warning_options
            .level(Warning::IncompletePatterns)
            .is_some();
        if !check_overlap && !check_incomplete {
            return;
        }
        let mut covered = false;
        for (stmts, expr) in alts {
            if covered {
                if check_overlap {
                    let gloc = first_guard_loc(stmts, expr.loc(), loc);
                    self.warnings.push((
                        gloc,
                        "Pattern match is redundant\nIn a multi-way if alternative".to_string(),
                        Warning::OverlappingPatterns,
                    ));
                }
                continue;
            }
            if is_unconditional_guard(self, stmts) {
                covered = true;
            }
        }
        if !covered && check_incomplete {
            self.warnings.push((
                loc,
                "Pattern match(es) are non-exhaustive\nIn a multi-way if alternative:\n    Guards do not cover entire pattern space".to_string(),
                Warning::IncompletePatterns,
            ));
        }
    }

    /// Checks a record update `e { f = v }` for constructors missing the updated fields
    /// (`-Wincomplete-record-updates`).
    pub(crate) fn check_rec_upd(
        &mut self,
        scrut_ty: &Ty,
        matched_cons: &[String],
        scrut_var: Option<&str>,
        loc: Loc,
    ) {
        if self.pat_warnings_suppressed_at(loc)
            || touches_poisoned_meta(&self.metas, scrut_ty)
        {
            return;
        }
        if self
            .warning_options
            .level(Warning::IncompleteRecordUpdates)
            .is_none()
        {
            return;
        }
        if let Some(known) = scrut_var.and_then(|v| self.lookup_known_con(v)) {
            if matched_cons.iter().any(|m| m == known) {
                return;
            }
        }
        let refs = HashMap::new();
        let mut pc = PatChecker::new(self);
        let TypeShape::Adt(inhabited) =
            pc.type_shape(scrut_ty, &refs, matched_cons.first().map(|s| s.as_str()))
        else {
            return;
        };
        let missing: Vec<Vec<Witness>> = inhabited
            .into_iter()
            .filter(|c| !matched_cons.iter().any(|m| m == &c.key))
            .take(MAX_SHOWN_WITNESSES + 1)
            .map(|c| {
                vec![Witness::Con {
                    key: c.key,
                    args: vec![Witness::Wild; c.arity],
                }]
            })
            .collect();
        if !missing.is_empty() {
            let msg = pc.format_incomplete(
                std::slice::from_ref(scrut_ty),
                &missing,
                "a record update",
            );
            self.warnings
                .push((loc, msg, Warning::IncompleteRecordUpdates));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::WarningOptions;
    use crate::syntax::ast::{DataDecl, QName};
    use crate::tc::types::Scheme;

    fn q(m: &str, n: &str) -> QName {
        QName {
            qual: Some(m.into()),
            name: n.into(),
        }
    }

    fn loc(line: u32) -> Loc {
        Loc { line, col: 1 }
    }

    fn plain_rhs() -> Rhs {
        Rhs {
            body: Body::Plain(Expr::Wild(loc(1))),
            wheres: Vec::new(),
        }
    }

    fn guarded_rhs(guards: Vec<Stmt>) -> Rhs {
        Rhs {
            body: Body::Guarded(
                guards
                    .into_iter()
                    .map(|g| (vec![g], Expr::Wild(loc(1))))
                    .collect(),
            ),
            wheres: Vec::new(),
        }
    }

    fn setup_checker() -> Checker {
        let mut tc = Checker::new();
        tc.warning_options = WarningOptions::default();
        tc.warning_options.apply("-Wall");

        // Bool
        let bool_ty = Ty::con("GHC.Types.Bool");
        tc.env.tycons.insert(
            "GHC.Types.Bool".into(),
            crate::tc::env::TyConInfo {
                arity: 0,
                cons: vec!["GHC.Types.False".into(), "GHC.Types.True".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con("GHC.Types.False", "GHC.Types.Bool", 0, Scheme::mono(bool_ty.clone()), vec![], false, vec![]);
        tc.add_con("GHC.Types.True", "GHC.Types.Bool", 1, Scheme::mono(bool_ty.clone()), vec![], false, vec![]);

        // Int
        tc.env.tycons.insert(
            "GHC.Types.Int".into(),
            crate::tc::env::TyConInfo {
                arity: 0,
                cons: vec!["GHC.Types.I#".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con(
            "GHC.Types.I#",
            "GHC.Types.Int",
            0,
            Scheme::mono(Ty::fun(Ty::con("GHC.Prim.Int#"), Ty::con("GHC.Types.Int"))),
            vec![],
            false,
            vec![],
        );

        // Color = Red | Green | Blue
        let color_ty = Ty::con("M.Color");
        tc.env.tycons.insert(
            "M.Color".into(),
            crate::tc::env::TyConInfo {
                arity: 0,
                cons: vec!["M.Red".into(), "M.Green".into(), "M.Blue".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con("M.Red", "M.Color", 0, Scheme::mono(color_ty.clone()), vec![], false, vec![]);
        tc.add_con("M.Green", "M.Color", 1, Scheme::mono(color_ty.clone()), vec![], false, vec![]);
        tc.add_con("M.Blue", "M.Color", 2, Scheme::mono(color_ty.clone()), vec![], false, vec![]);

        // Maybe a = Nothing | Just a
        let maybe_a = Ty::app(Ty::con("M.Maybe"), Ty::Gen(0));
        tc.env.tycons.insert(
            "M.Maybe".into(),
            crate::tc::env::TyConInfo {
                arity: 1,
                cons: vec!["M.Nothing".into(), "M.Just".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con(
            "M.Nothing",
            "M.Maybe",
            0,
            Scheme { nvars: 1, names: vec!["a".into()], visible: vec![0], preds: vec![], ty: maybe_a.clone(), lifted_vars: vec![] },
            vec![],
            false,
            vec![],
        );
        tc.add_con(
            "M.Just",
            "M.Maybe",
            1,
            Scheme { nvars: 1, names: vec!["a".into()], visible: vec![0], preds: vec![], ty: Ty::fun(Ty::Gen(0), maybe_a), lifted_vars: vec![] },
            vec![],
            false,
            vec![],
        );

        // data Void
        tc.env.tycons.insert(
            "M.Void".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec![], is_boot_abstract: false },
        );
        tc.env.data_decls.insert(
            "M.Void".into(),
            (
                "M".into(),
                DataDecl {
                    newtype: false,
                    type_data: false,
                    context: vec![],
                    name: "Void".into(),
                    tyvars: vec![],
                    erased_kind_variables: vec![],
                    kind_sig: None,
                    cons: vec![],
                    deriving: vec![],
                    loc: loc(1),
                },
            ),
        );

        // data Expr a where EInt :: Int -> Expr Int; EBool :: Bool -> Expr Bool
        tc.env.tycons.insert(
            "M.Expr".into(),
            crate::tc::env::TyConInfo {
                arity: 1,
                cons: vec!["M.EInt".into(), "M.EBool".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con(
            "M.EInt",
            "M.Expr",
            0,
            Scheme::mono(Ty::fun(Ty::con("GHC.Types.Int"), Ty::app(Ty::con("M.Expr"), Ty::con("GHC.Types.Int")))),
            vec![],
            false,
            vec![],
        );
        tc.add_con(
            "M.EBool",
            "M.Expr",
            1,
            Scheme::mono(Ty::fun(bool_ty.clone(), Ty::app(Ty::con("M.Expr"), bool_ty.clone()))),
            vec![],
            false,
            vec![],
        );

        // data Rec = RA { x :: Int } | RB
        let rec_ty = Ty::con("M.Rec");
        tc.env.tycons.insert(
            "M.Rec".into(),
            crate::tc::env::TyConInfo {
                arity: 0,
                cons: vec!["M.RA".into(), "M.RB".into()],
                is_boot_abstract: false,
            },
        );
        tc.add_con(
            "M.RA",
            "M.Rec",
            0,
            Scheme::mono(Ty::fun(Ty::con("GHC.Types.Int"), rec_ty.clone())),
            vec!["x".into()],
            false,
            vec![false],
        );
        tc.add_con("M.RB", "M.Rec", 1, Scheme::mono(rec_ty), vec![], false, vec![]);

        tc
    }

    #[test]
    fn incomplete_adt_case_reports_missing_constructor() {
        let mut tc = setup_checker();
        let alts = vec![
            AstAlt { pat: Pat::Con(q("M", "Red"), vec![], loc(2)), rhs: plain_rhs(), loc: loc(2) },
            AstAlt { pat: Pat::Con(q("M", "Green"), vec![], loc(3)), rhs: plain_rhs(), loc: loc(3) },
        ];
        tc.check_case_exhaustiveness(&alts, &Ty::con("M.Color"), loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::IncompletePatterns);
        assert!(tc.warnings[0].1.contains("Patterns of type ‘Color’ not matched: Blue"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn exhaustive_gadt_match_has_zero_warnings() {
        let mut tc = setup_checker();
        let scrut = Ty::app(Ty::con("M.Expr"), Ty::con("GHC.Types.Int"));
        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "EInt"), vec![Pat::Wild(loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &scrut, loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "unexpected warnings: {:?}", tc.warnings);
    }

    #[test]
    fn polymorphic_gadt_match_reports_missing_branch() {
        let mut tc = setup_checker();
        let sk = tc.metas.fresh_skolem("a");
        let scrut = Ty::app(Ty::con("M.Expr"), sk);
        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "EInt"), vec![Pat::Wild(loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &scrut, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::IncompletePatterns);
        assert!(tc.warnings[0].1.contains("EBool _"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn empty_case_on_void_is_exhaustive() {
        let mut tc = setup_checker();
        tc.check_case_exhaustiveness(&[], &Ty::con("M.Void"), loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "unexpected warnings: {:?}", tc.warnings);
    }

    #[test]
    fn overlapping_and_redundant_patterns_detected() {
        let mut tc = setup_checker();
        let clauses = vec![
            Clause { pats: vec![Pat::Con(q("M", "Red"), vec![], loc(1))], rhs: plain_rhs(), loc: loc(1), end: loc(1) },
            Clause { pats: vec![Pat::Wild(loc(2))], rhs: plain_rhs(), loc: loc(2), end: loc(2) },
            Clause { pats: vec![Pat::Con(q("M", "Blue"), vec![], loc(3))], rhs: plain_rhs(), loc: loc(3), end: loc(3) },
        ];
        tc.check_clauses_exhaustiveness(&clauses, &[Ty::con("M.Color")], "M.f");
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].0, loc(3));
        assert_eq!(tc.warnings[0].2, Warning::OverlappingPatterns);
        assert!(tc.warnings[0].1.contains("Pattern match is redundant"));
    }

    #[test]
    fn guards_do_not_falsely_cover_or_overlap() {
        let mut tc = setup_checker();
        let cond = Stmt::Expr { expr: Expr::Var(q("M", "p"), loc(1)), loc: loc(1) };
        let otherwise = Stmt::Expr { expr: Expr::Var(q("GHC.Internal.Base", "otherwise"), loc(2)), loc: loc(2) };

        // Guarded without otherwise + fallback equation -> exhaustive, no overlap.
        let clauses = vec![
            Clause { pats: vec![Pat::Wild(loc(1))], rhs: guarded_rhs(vec![cond.clone()]), loc: loc(1), end: loc(1) },
            Clause { pats: vec![Pat::Wild(loc(2))], rhs: plain_rhs(), loc: loc(2), end: loc(2) },
        ];
        tc.check_clauses_exhaustiveness(&clauses, &[Ty::con("GHC.Types.Int")], "M.g");
        assert!(tc.warnings.is_empty(), "unexpected warnings: {:?}", tc.warnings);

        // Guarded with otherwise followed by another equation -> second equation redundant.
        let clauses2 = vec![
            Clause { pats: vec![Pat::Wild(loc(1))], rhs: guarded_rhs(vec![cond, otherwise]), loc: loc(1), end: loc(2) },
            Clause { pats: vec![Pat::Wild(loc(3))], rhs: plain_rhs(), loc: loc(3), end: loc(3) },
        ];
        tc.check_clauses_exhaustiveness(&clauses2, &[Ty::con("GHC.Types.Int")], "M.h");
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::OverlappingPatterns);
        assert_eq!(tc.warnings[0].0, loc(3));
    }

    #[test]
    fn uni_patterns_and_record_updates_emit_expected_warnings() {
        let mut tc = setup_checker();
        let maybe_int = Ty::app(Ty::con("M.Maybe"), Ty::con("GHC.Types.Int"));
        tc.check_uni_patterns(
            &[Pat::Con(q("M", "Just"), vec![Pat::Var("x".into(), loc(1))], loc(1))],
            &[maybe_int],
            loc(1),
            UniContext::Lambda,
        );
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::IncompleteUniPatterns);
        assert!(tc.warnings[0].1.contains("Nothing"));

        tc.warnings.clear();
        tc.check_rec_upd(&Ty::con("M.Rec"), &["M.RA".to_string()], None, loc(5));
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::IncompleteRecordUpdates);
        assert!(tc.warnings[0].1.contains("RB"));

        // With known_con = M.RA, updating rx emits zero warnings.
        tc.warnings.clear();
        tc.known_cons.push(("r%1".to_string(), "M.RA".to_string()));
        tc.check_rec_upd(&Ty::con("M.Rec"), &["M.RA".to_string()], Some("r%1"), loc(6));
        assert!(tc.warnings.is_empty(), "expected known_con to suppress warning: {:?}", tc.warnings);
    }

    #[test]
    fn list_witness_formats_concisely() {
        let mut tc = setup_checker();
        let list_int = Ty::list(Ty::con("GHC.Types.Int"));
        let clauses = vec![
            Clause { pats: vec![Pat::List(vec![], loc(1))], rhs: plain_rhs(), loc: loc(1), end: loc(1) },
            Clause { pats: vec![Pat::List(vec![Pat::Wild(loc(2))], loc(2))], rhs: plain_rhs(), loc: loc(2), end: loc(2) },
        ];
        tc.check_clauses_exhaustiveness(&clauses, &[list_int], "M.len");
        assert_eq!(tc.warnings.len(), 1);
        assert!(tc.warnings[0].1.contains("(_:_:_)"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn nested_constructors_report_exact_missing_witness() {
        let mut tc = setup_checker();
        let maybe_bool = Ty::app(Ty::con("M.Maybe"), Ty::con("GHC.Types.Bool"));
        let nested = Ty::app(Ty::con("M.Maybe"), maybe_bool);
        let alts = vec![
            AstAlt { pat: Pat::Con(q("M", "Nothing"), vec![], loc(1)), rhs: plain_rhs(), loc: loc(1) },
            AstAlt {
                pat: Pat::Con(q("M", "Just"), vec![Pat::Con(q("M", "Nothing"), vec![], loc(2))], loc(2)),
                rhs: plain_rhs(),
                loc: loc(2),
            },
            AstAlt {
                pat: Pat::Con(
                    q("M", "Just"),
                    vec![Pat::Con(q("M", "Just"), vec![Pat::Con(q("GHC.Types", "True"), vec![], loc(3))], loc(3))],
                    loc(3),
                ),
                rhs: plain_rhs(),
                loc: loc(3),
            },
        ];
        tc.check_case_exhaustiveness(&alts, &nested, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert!(tc.warnings[0].1.contains("Just (Just False)"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn strict_void_field_is_pruned_but_lazy_void_field_is_not() {
        let mut tc = setup_checker();
        let ws_ty = Ty::con("M.WrapStrict");
        tc.env.tycons.insert(
            "M.WrapStrict".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec!["M.WS".into(), "M.SAlive".into()], is_boot_abstract: false },
        );
        tc.add_con("M.WS", "M.WrapStrict", 0, Scheme::mono(Ty::fun(Ty::con("M.Void"), ws_ty.clone())), vec![], false, vec![true]);
        tc.add_con("M.SAlive", "M.WrapStrict", 1, Scheme::mono(Ty::fun(Ty::con("GHC.Types.Int"), ws_ty.clone())), vec![], false, vec![false]);

        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "SAlive"), vec![Pat::Wild(loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &ws_ty, loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "strict !Void branch should be pruned: {:?}", tc.warnings);

        let wl_ty = Ty::con("M.WrapLazy");
        tc.env.tycons.insert(
            "M.WrapLazy".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec!["M.WL".into(), "M.LAlive".into()], is_boot_abstract: false },
        );
        tc.add_con("M.WL", "M.WrapLazy", 0, Scheme::mono(Ty::fun(Ty::con("M.Void"), wl_ty.clone())), vec![], false, vec![false]);
        tc.add_con("M.LAlive", "M.WrapLazy", 1, Scheme::mono(Ty::fun(Ty::con("GHC.Types.Int"), wl_ty.clone())), vec![], false, vec![false]);

        let alts2 = vec![AstAlt {
            pat: Pat::Con(q("M", "LAlive"), vec![Pat::Wild(loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts2, &wl_ty, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert!(tc.warnings[0].1.contains("WL _"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn boot_abstract_data_in_strict_field_is_not_pruned() {
        let mut tc = setup_checker();
        tc.env.tycons.insert(
            "M.BootAbs".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec![], is_boot_abstract: true },
        );
        tc.env.data_decls.insert(
            "M.BootAbs".into(),
            (
                "M".into(),
                DataDecl {
                    newtype: false,
                    type_data: false,
                    context: vec![],
                    name: "BootAbs".into(),
                    tyvars: vec![],
                    erased_kind_variables: vec![],
                    kind_sig: None,
                    cons: vec![],
                    deriving: vec![],
                    loc: loc(1),
                },
            ),
        );
        let bar_ty = Ty::con("M.Bar");
        tc.env.tycons.insert(
            "M.Bar".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec!["M.MkBar".into(), "M.MkOther".into()], is_boot_abstract: false },
        );
        tc.add_con("M.MkBar", "M.Bar", 0, Scheme::mono(Ty::fun(Ty::con("M.BootAbs"), bar_ty.clone())), vec![], false, vec![true]);
        tc.add_con("M.MkOther", "M.Bar", 1, Scheme::mono(bar_ty.clone()), vec![], false, vec![]);

        // Matching both MkBar and MkOther has zero warnings (MkBar is NOT flagged redundant).
        let alts = vec![
            AstAlt { pat: Pat::Con(q("M", "MkBar"), vec![Pat::Wild(loc(2))], loc(2)), rhs: plain_rhs(), loc: loc(2) },
            AstAlt { pat: Pat::Con(q("M", "MkOther"), vec![], loc(3)), rhs: plain_rhs(), loc: loc(3) },
        ];
        tc.check_case_exhaustiveness(&alts, &bar_ty, loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "boot abstract strict field must not be pruned: {:?}", tc.warnings);

        // Matching only MkOther reports MkBar _.
        let alts2 = vec![AstAlt { pat: Pat::Con(q("M", "MkOther"), vec![], loc(3)), rhs: plain_rhs(), loc: loc(3) }];
        tc.check_case_exhaustiveness(&alts2, &bar_ty, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert!(tc.warnings[0].1.contains("MkBar _"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn unboxed_singleton_tuple_is_exhaustive_and_checks_inner() {
        let mut tc = setup_checker();
        let u1_bool = Ty::tuple(vec![Ty::con("GHC.Types.Bool")]);

        // (# x #) is exhaustive.
        let alts = vec![AstAlt {
            pat: Pat::Tuple(vec![Pat::Var("x".into(), loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &u1_bool, loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "unexpected warnings for (# x #): {:?}", tc.warnings);

        // (# True #) misses (# False #).
        let alts2 = vec![AstAlt {
            pat: Pat::Tuple(vec![Pat::Con(q("GHC.Types", "True"), vec![], loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts2, &u1_bool, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        assert!(tc.warnings[0].1.contains("(# False #)"), "{}", tc.warnings[0].1);
    }

    #[test]
    fn overloaded_lists_and_strings_keep_standard_list_and_string_precision() {
        let mut tc = setup_checker();
        tc.overloaded_lists = true;
        tc.overloaded_strings = true;

        // Standard [Int] under OverloadedLists: `[]` and `(_:_)` is exhaustive; `[x]` is incomplete.
        let list_int = Ty::list(Ty::con("GHC.Types.Int"));
        let clauses = vec![
            Clause { pats: vec![Pat::List(vec![], loc(1))], rhs: plain_rhs(), loc: loc(1), end: loc(1) },
            Clause {
                pats: vec![Pat::Con(q("Builtin", ":"), vec![Pat::Wild(loc(2)), Pat::Wild(loc(2))], loc(2))],
                rhs: plain_rhs(),
                loc: loc(2),
                end: loc(2),
            },
        ];
        tc.check_clauses_exhaustiveness(&clauses, &[list_int.clone()], "M.f");
        assert!(tc.warnings.is_empty(), "unexpected warnings: {:?}", tc.warnings);

        // Non-list custom IsList type under OverloadedLists: Pat::List becomes Opaque -> no false warning.
        let custom_seq = Ty::con("M.MySeq");
        let clauses_custom = vec![Clause {
            pats: vec![Pat::List(vec![Pat::Wild(loc(1))], loc(1))],
            rhs: plain_rhs(),
            loc: loc(1),
            end: loc(1),
        }];
        tc.check_clauses_exhaustiveness(&clauses_custom, &[custom_seq], "M.g");
        assert!(tc.warnings.is_empty(), "expected conservative Opaque handling: {:?}", tc.warnings);

        // Standard [Char] under OverloadedStrings expands "" to Builtin.[], so "" + (_:_) is exhaustive.
        let string_ty = Ty::list(Ty::con("GHC.Types.Char"));
        let clauses_str = vec![
            Clause { pats: vec![Pat::Lit(Lit::Str(String::new()), loc(1))], rhs: plain_rhs(), loc: loc(1), end: loc(1) },
            Clause {
                pats: vec![Pat::Con(q("Builtin", ":"), vec![Pat::Wild(loc(2)), Pat::Wild(loc(2))], loc(2))],
                rhs: plain_rhs(),
                loc: loc(2),
                end: loc(2),
            },
        ];
        tc.check_clauses_exhaustiveness(&clauses_str, &[string_ty], "M.h");
        assert!(tc.warnings.is_empty(), "String under OverloadedStrings should expand: {:?}", tc.warnings);
    }

    #[test]
    fn view_patterns_and_stuck_gadt_families_do_not_false_positive() {
        let mut tc = setup_checker();

        // Refutable view pattern without fallback -> warns IncompletePatterns (matches GHC).
        let alts_view = vec![AstAlt {
            pat: Pat::View(Box::new(Expr::Wild(loc(2))), Box::new(Pat::Con(q("M", "Just"), vec![Pat::Wild(loc(2))], loc(2))), loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts_view, &Ty::con("GHC.Types.Int"), loc(1), CaseContext::Case);
        assert!(
            tc.warnings.iter().any(|w| w.2 == Warning::IncompletePatterns),
            "refutable view pattern without fallback should warn IncompletePatterns: {:?}",
            tc.warnings
        );
        tc.warnings.clear();

        // Stuck type family returning a GADT (Expr): type_shape falls back to Infinite,
        // and column 0 has MPat::Con(EInt) -> do not claim `_` is unmatched.
        tc.env.families.insert(
            "M.StuckFam".into(),
            crate::tc::env::FamilyInfo {
                arity: 1,
                data: false,
                closed: false,
                equations: Vec::new(),
                injective: Vec::new(),
                assoc_params: None,
                assoc_class: None,
            },
        );
        let stuck_ty = Ty::app(Ty::con("M.StuckFam"), tc.metas.fresh_skolem("k"));
        let alts_fam = vec![AstAlt {
            pat: Pat::Con(q("M", "EInt"), vec![Pat::Wild(loc(2))], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts_fam, &stuck_ty, loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "stuck type family returning GADT should not false-positive: {:?}", tc.warnings);
    }

    #[test]
    fn large_adt_multi_column_hits_budget_without_false_positives_or_hang() {
        let mut tc = setup_checker();
        let big_ty = Ty::con("M.Big48");
        let cons: Vec<String> = (1..=48).map(|i| format!("M.B{i}")).collect();
        tc.env.tycons.insert(
            "M.Big48".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: cons.clone(), is_boot_abstract: false },
        );
        for (i, c) in cons.iter().enumerate() {
            tc.add_con(c, "M.Big48", i, Scheme::mono(big_ty.clone()), vec![], false, vec![]);
        }
        // 48 clauses matching diagonal (Bi, Bi, Bi) plus wildcard fallback: must finish fast with 0 warnings.
        let mut clauses: Vec<Clause> = cons
            .iter()
            .enumerate()
            .map(|(i, _)| {
                let cname = format!("B{}", i + 1);
                Clause {
                    pats: vec![
                        Pat::Con(q("M", &cname), vec![], loc(i as u32 + 1)),
                        Pat::Con(q("M", &cname), vec![], loc(i as u32 + 1)),
                        Pat::Con(q("M", &cname), vec![], loc(i as u32 + 1)),
                    ],
                    rhs: plain_rhs(),
                    loc: loc(i as u32 + 1),
                    end: loc(i as u32 + 1),
                }
            })
            .collect();
        clauses.push(Clause {
            pats: vec![Pat::Wild(loc(100)), Pat::Wild(loc(100)), Pat::Wild(loc(100))],
            rhs: plain_rhs(),
            loc: loc(100),
            end: loc(100),
        });
        tc.check_clauses_exhaustiveness(&clauses, &[big_ty.clone(), big_ty.clone(), big_ty], "M.big");
        assert!(tc.warnings.is_empty(), "large ADT should not emit false positives: {:?}", tc.warnings);
    }

    #[test]
    fn wide_128_arg_type_spine_unifies_iteratively() {
        let tc = setup_checker();
        let mut lhs = Ty::con("M.Wide");
        let mut rhs = Ty::con("M.Wide");
        for i in 0..128 {
            lhs = Ty::app(lhs, Ty::Gen(i));
            rhs = Ty::app(rhs, Ty::con("GHC.Types.Int"));
        }
        let refs = HashMap::new();
        let mut u = PatUnifier::new(&tc, 128, &refs);
        assert!(u.unify(&lhs, &rhs), "128-arg spine should unify without hitting depth limit");
    }

    #[test]
    fn more_than_four_witnesses_truncates_with_ellipsis() {
        let mut tc = setup_checker();
        let big_ty = Ty::con("M.Six");
        let cons: Vec<String> = (1..=6).map(|i| format!("M.C{i}")).collect();
        tc.env.tycons.insert(
            "M.Six".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: cons.clone(), is_boot_abstract: false },
        );
        for (i, c) in cons.iter().enumerate() {
            tc.add_con(c, "M.Six", i, Scheme::mono(big_ty.clone()), vec![], false, vec![]);
        }
        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "C1"), vec![], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &big_ty, loc(1), CaseContext::Case);
        assert_eq!(tc.warnings.len(), 1);
        let msg = &tc.warnings[0].1;
        assert!(msg.contains("C2") && msg.contains("C5") && msg.contains("..."), "{msg}");
        assert!(!msg.contains("C6"), "{msg}");
    }

    #[test]
    fn warning_options_suppress_pattern_warnings() {
        let mut tc = setup_checker();
        tc.warning_options.apply("-Wno-incomplete-patterns");
        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "Red"), vec![], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &Ty::con("M.Color"), loc(1), CaseContext::Case);
        assert!(tc.warnings.is_empty(), "expected warning suppressed: {:?}", tc.warnings);
    }

    #[test]
    fn poisoned_meta_bails_out_without_warnings() {
        let mut tc = setup_checker();
        let m_unsolved = tc.metas.fresh(0);
        let Ty::Meta(id_unsolved) = m_unsolved else { unreachable!() };
        tc.metas.poison(id_unsolved);

        let m_unified = tc.metas.fresh(0);
        let Ty::Meta(id_unified) = m_unified else { unreachable!() };
        tc.metas.poison(id_unified);
        tc.metas.unify(&m_unified, &Ty::con("M.Color")).unwrap();

        let refs = HashMap::new();
        {
            let mut pc = PatChecker::new(&tc);
            assert!(matches!(
                pc.type_shape(&m_unsolved, &refs, Some("M.Red")),
                TypeShape::Infinite
            ));
            assert!(matches!(
                pc.type_shape(&m_unified, &refs, Some("M.Red")),
                TypeShape::Infinite
            ));
            assert!(!pc.is_uninhabited_type(&m_unsolved, &refs, 0));
            assert!(!pc.is_uninhabited_type(&m_unified, &refs, 0));
        }

        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "Red"), vec![], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.check_case_exhaustiveness(&alts, &m_unsolved, loc(1), CaseContext::Case);
        tc.check_case_exhaustiveness(&alts, &m_unified, loc(1), CaseContext::Case);
        tc.check_case_exhaustiveness(&[], &m_unsolved, loc(1), CaseContext::Case);
        tc.check_rec_upd(&m_unified, &["M.RA".to_string()], None, loc(3));
        tc.check_uni_patterns(
            &[Pat::Con(q("M", "Red"), vec![], loc(4))],
            &[m_unified],
            loc(4),
            UniContext::Lambda,
        );
        assert!(
            tc.warnings.is_empty(),
            "poisoned metas should not emit bogus pattern warnings: {:?}",
            tc.warnings
        );
    }

    #[test]
    fn speculative_mode_suppresses_pattern_warnings() {
        let mut tc = setup_checker();
        let alts = vec![AstAlt {
            pat: Pat::Con(q("M", "Red"), vec![], loc(2)),
            rhs: plain_rhs(),
            loc: loc(2),
        }];
        tc.with_speculative(|tc| {
            tc.check_case_exhaustiveness(&alts, &Ty::con("M.Color"), loc(1), CaseContext::Case);
        });
        assert!(tc.warnings.is_empty(), "speculative checks should not emit warnings: {:?}", tc.warnings);
    }

    #[test]
    fn failed_data_decl_missing_datacons_treated_as_infinite_not_empty() {
        let mut tc = setup_checker();
        tc.env.tycons.insert(
            "M.Broken".into(),
            crate::tc::env::TyConInfo {
                arity: 0,
                cons: vec!["M.BrokenCon".into()],
                is_boot_abstract: false,
            },
        );
        let broken_ty = Ty::con("M.Broken");
        let refs = HashMap::new();
        let mut pc = PatChecker::new(&tc);
        assert!(matches!(pc.type_shape(&broken_ty, &refs, None), TypeShape::Infinite));
        assert!(!pc.is_uninhabited_type(&broken_ty, &refs, 0));
    }

    #[test]
    fn recovery_scope_rolls_back_known_cons_and_warnings() {
        let mut tc = setup_checker();
        tc.known_cons.push(("outer%1".into(), "M.RA".into()));
        let res: crate::tc::TR<()> = tc.with_recovery_scope(|tc| {
            tc.known_cons.push(("inner%2".into(), "M.RA".into()));
            tc.check_rec_upd(&Ty::con("M.Rec"), &["M.RA".to_string()], None, loc(5));
            assert_eq!(tc.warnings.len(), 1);
            tc.err("boom")
        });
        assert!(res.is_err());
        assert_eq!(tc.known_cons, vec![("outer%1".to_string(), "M.RA".to_string())]);
        assert!(tc.warnings.is_empty(), "warnings from failed recovery scope should roll back");
    }
}
