//! Maranget pattern-matrix exhaustiveness and redundancy checking.
//!
//! Checks `case` expressions, `\case`, function equations, multi-way `if`,
//! lambdas, pattern bindings, irrefutable (`~`) patterns, and record updates,
//! emitting GHC-style diagnostics under `-Wincomplete-patterns`,
//! `-Wincomplete-uni-patterns`, `-Woverlapping-patterns`, and
//! `-Wincomplete-record-updates`.

use std::collections::{HashMap, HashSet};

use super::expr::{boxing_types, qkey};
use super::types::{subst_gen, unqualify, Ty, ARROW, LIST};
use super::Checker;
use crate::diagnostic::Warning;
use crate::syntax::ast::{Alt as AstAlt, Body, Clause, Expr, Lit, Loc, Pat, Rhs, Stmt};

/// Maximum number of missing pattern witnesses shown before `...`.
const MAX_SHOWN_WITNESSES: usize = 4;
/// Recursion depth limit to prevent exponential blowup on pathological matches.
const MAX_DEPTH: usize = 24;
/// Maximum recursion depth for checking strict-field inhabitation.
const MAX_INHABIT_DEPTH: usize = 4;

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
    /// Non-exhaustive opaque pattern (e.g. refutable view pattern, OverloadedLists).
    /// Does not contribute to covering later patterns, but is still made redundant
    /// by an earlier wildcard.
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

    fn resolve_deep(&self, ty: &Ty, depth: usize) -> Ty {
        if depth > 64 {
            return ty.clone();
        }
        match self.resolve_shallow(ty) {
            Ty::App(f, a) => Ty::app(self.resolve_deep(&f, depth + 1), self.resolve_deep(&a, depth + 1)),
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
            other => other,
        }
    }

    fn gen_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        match self.resolve_shallow(ty) {
            Ty::Gen(i) => i == target,
            Ty::App(f, a) => self.gen_occurs(target, &f, depth + 1) || self.gen_occurs(target, &a, depth + 1),
            _ => false,
        }
    }

    fn skol_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        match self.resolve_shallow(ty) {
            Ty::Skol(id, _) => id == target,
            Ty::App(f, a) => self.skol_occurs(target, &f, depth + 1) || self.skol_occurs(target, &a, depth + 1),
            _ => false,
        }
    }

    fn meta_occurs(&self, target: u32, ty: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return false;
        }
        match self.resolve_shallow(ty) {
            Ty::Meta(id) => id == target,
            Ty::App(f, a) => self.meta_occurs(target, &f, depth + 1) || self.meta_occurs(target, &a, depth + 1),
            _ => false,
        }
    }

    fn is_family_headed(&self, ty: &Ty) -> bool {
        matches!(ty.split_apps().0, Ty::Con(c) if self.checker.env.families.contains_key(c))
    }

    fn normalize_ty(&self, ty: &Ty) -> Ty {
        let deep = self.resolve_deep(ty, 0);
        let norm = self.checker.normalize(&deep);
        expand_head_synonym(self.checker, &norm, 0)
    }

    fn unify(&mut self, a: &Ty, b: &Ty) -> bool {
        self.unify_depth(a, b, 0)
    }

    fn unify_depth(&mut self, a: &Ty, b: &Ty, depth: usize) -> bool {
        if depth > 64 {
            return true;
        }
        let a = self.normalize_ty(a);
        let b = self.normalize_ty(b);

        // Stuck type-family applications are conservatively considered potentially unifiable.
        if self.is_family_headed(&a) || self.is_family_headed(&b) {
            return true;
        }

        match (&a, &b) {
            (Ty::Gen(i), Ty::Gen(j)) if i == j => true,
            (Ty::Gen(i), t) | (t, Ty::Gen(i)) if (*i as usize) < self.gen_subst.len() => {
                if self.gen_occurs(*i, t, 0) {
                    return false;
                }
                self.gen_subst[*i as usize] = Some(t.clone());
                true
            }
            (Ty::Meta(i), Ty::Meta(j)) if i == j => true,
            (Ty::Meta(i), t) | (t, Ty::Meta(i)) => {
                if self.meta_occurs(*i, t, 0) {
                    return false;
                }
                self.meta_refs.insert(*i, t.clone());
                true
            }
            (Ty::Skol(x, _), Ty::Skol(y, _)) if x == y => true,
            (Ty::Skol(x, _), Ty::Skol(y, _)) => {
                let (from, to) = if x > y { (*x, b.clone()) } else { (*y, a.clone()) };
                if self.skol_occurs(from, &to, 0) {
                    return false;
                }
                self.skol_refs.insert(from, to);
                true
            }
            (Ty::Skol(x, _), t) | (t, Ty::Skol(x, _)) => {
                if self.skol_occurs(*x, t, 0) {
                    return false;
                }
                self.skol_refs.insert(*x, t.clone());
                true
            }
            (Ty::Con(x), Ty::Con(y)) => same_tycon_name(x, y),
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                self.unify_depth(f1, f2, depth + 1) && self.unify_depth(a1, a2, depth + 1)
            }
            // Conservative for rank-N/polymorphic types so we never falsely prune a branch.
            (Ty::Forall(..), _)
            | (_, Ty::Forall(..))
            | (Ty::Qual(..), _)
            | (_, Ty::Qual(..))
            | (Ty::Bound(_), _)
            | (_, Ty::Bound(_)) => true,
            _ => false,
        }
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
    let cur = checker.metas.prune(ty);
    match cur {
        Ty::Skol(id, _) => match refs.get(&id) {
            Some(sub) => apply_skol_refs(checker, sub, refs, depth + 1),
            None => cur,
        },
        Ty::App(f, a) => Ty::app(
            apply_skol_refs(checker, &f, refs, depth + 1),
            apply_skol_refs(checker, &a, refs, depth + 1),
        ),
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
        other => other,
    }
}

fn strip_poly_wrappers(ty: &Ty) -> &Ty {
    let mut cur = ty;
    loop {
        match cur {
            Ty::Forall(_, _, body) | Ty::Qual(_, body) => cur = body,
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
        other => other.clone(),
    }
}

struct PatChecker<'a> {
    checker: &'a Checker,
    /// Counter for synthetic existential skolem IDs (high range to avoid real skolems).
    exist_id: u32,
    /// Collected warnings to emit after checking finishes.
    out_warnings: Vec<(Loc, String, Warning)>,
}

impl<'a> PatChecker<'a> {
    fn new(checker: &'a Checker) -> Self {
        Self {
            checker,
            exist_id: checker.metas.skolems.saturating_add(1_000_000),
            out_warnings: Vec::new(),
        }
    }

    fn resolve_ty(&self, ty: &Ty, refs: &HashMap<u32, Ty>) -> Ty {
        let with_refs = apply_skol_refs(self.checker, ty, refs, 0);
        let norm = self.checker.normalize(&with_refs);
        expand_head_synonym(self.checker, &norm, 0)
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
            if matches!(
                pred.class.as_str(),
                "Builtin.~" | "GHC.Types.~" | "Builtin.~~" | "GHC.Types.~~"
            ) && pred.args.len() == 2
            {
                if !u.unify(&pred.args[0], &pred.args[1]) {
                    return None;
                }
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

    fn is_uninhabited_type(&mut self, ty: &Ty, refs: &HashMap<u32, Ty>, inhabit_depth: usize) -> bool {
        let resolved = self.resolve_ty(ty, refs);
        let inner = strip_poly_wrappers(&resolved);
        let (head, _) = inner.split_apps();
        let Ty::Con(tc_name) = head else { return false };
        if is_opaque_tycon(self.checker, tc_name) {
            return false;
        }
        let Some(info) = self.checker.env.tycons.get(tc_name) else {
            return false;
        };
        if info.cons.is_empty() {
            return is_empty_adt(self.checker, tc_name);
        }
        let cons = info.cons.clone();
        !cons
            .iter()
            .any(|ck| self.con_inhabits(ck, inner, refs, inhabit_depth).is_some())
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
        let resolved = self.resolve_ty(ty, refs);
        let inner = strip_poly_wrappers(&resolved);
        let (head, _) = inner.split_apps();
        if let Ty::Con(tc_name) = head {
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
        if info.cons.len() == 1 && boxing_types(&info.cons[0]).is_some() {
            Some(info.cons[0].clone())
        } else {
            None
        }
    }

    fn canonical_con_key(&self, key: &str) -> String {
        if let Some((_, boxed)) = boxing_types(key) {
            if let Some(first) = self.checker.env.tycons.get(boxed).and_then(|t| t.cons.first()) {
                return first.clone();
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
                self.check_lazy_inner(sub, ty, refs, *loc);
                MPat::Wild
            }
            Pat::Lit(lit, _) => self.convert_lit(lit, false),
            Pat::NegLit(lit, _) => self.convert_lit(lit, true),
            Pat::Tuple(ps, _) => {
                let key = Ty::tuple_con(ps.len());
                let resolved = self.resolve_ty(ty, refs);
                let inner = strip_poly_wrappers(&resolved);
                let field_tys = self
                    .con_inhabits(&key, inner, refs, 0)
                    .map(|ic| (ic.field_tys, ic.next_refs));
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
                if self.checker.overloaded_lists {
                    // OverloadedLists desugars through `toList` (a view pattern).
                    return MPat::Opaque;
                }
                let resolved = self.resolve_ty(ty, refs);
                let inner = strip_poly_wrappers(&resolved);
                let elem_ty = match inner.split_apps() {
                    (Ty::Con(c), args) if same_tycon_name(c, LIST) && args.len() == 1 => {
                        args[0].clone()
                    }
                    _ => Ty::Con(String::new()),
                };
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
                let resolved = self.resolve_ty(ty, refs);
                let inner = strip_poly_wrappers(&resolved);
                let info = self.con_inhabits(&key, inner, refs, 0);
                let margs = match info {
                    Some(ic) if ic.field_tys.len() == args.len() => args
                        .iter()
                        .zip(&ic.field_tys)
                        .map(|(p, ft)| self.convert_pat(p, ft, &ic.next_refs))
                        .collect(),
                    _ => args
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
                let resolved = self.resolve_ty(ty, refs);
                let inner = strip_poly_wrappers(&resolved);
                let info = self.con_inhabits(&key, inner, refs, 0);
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
                if is_irrefutable_pat(self.checker, sub) {
                    let _ = self.convert_pat(sub, &Ty::Con(String::new()), refs);
                    MPat::Wild
                } else {
                    MPat::Opaque
                }
            }
            Pat::OpChain(..) | Pat::Splice(..) => MPat::Opaque,
        }
    }

    fn convert_lit(&self, lit: &Lit, negative: bool) -> MPat {
        match lit {
            Lit::Int(s) => MPat::Lit(LitKey::Int(canon_int_lit(s, negative))),
            Lit::Frac(s) => MPat::Lit(LitKey::Frac(canon_frac_lit(s, negative))),
            Lit::Char(c) => MPat::Lit(LitKey::Char(*c)),
            Lit::Str(s) => {
                if !self.checker.overloaded_strings && s.chars().count() <= 16 {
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
        if self.checker.warning_options.level(Warning::IncompleteUniPatterns).is_none() {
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
        if depth > MAX_DEPTH {
            return true;
        }

        // If column 0 is a boxed primitive (`Int`/`I#`, etc.) and any row or `q`
        // uses its boxing constructor, lift bare `Lit` patterns in column 0 to `Con(box_con, [Lit])`.
        let (matrix_owned, q_owned);
        let (matrix, q) = if let Some(box_con) = self.single_boxing_con(&tys[0], refs) {
            let uses_box = matches!(&q[0], MPat::Con { key, .. } if key == &box_con)
                || matrix.iter().any(|r| matches!(&r[0], MPat::Con { key, .. } if key == &box_con));
            if uses_box {
                matrix_owned = lift_box_lits_matrix(matrix, &box_con);
                q_owned = lift_box_lits_row(q, &box_con);
                (matrix_owned.as_slice(), q_owned.as_slice())
            } else {
                (matrix, q)
            }
        } else {
            (matrix, q)
        };

        match &q[0] {
            MPat::Con { key, args } => {
                let resolved = self.resolve_ty(&tys[0], refs);
                let inner = strip_poly_wrappers(&resolved);
                let (field_tys, next_refs) = match self.con_inhabits(key, inner, refs, 0) {
                    Some(ic) if ic.field_tys.len() == args.len() => (ic.field_tys, ic.next_refs),
                    // Conservative fallback: do not mark a typechecked pattern redundant
                    // if we couldn't compute its field types.
                    _ => (vec![Ty::Con(String::new()); args.len()], refs.clone()),
                };
                let spec_p = specialize_con(matrix, key, args.len());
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
            MPat::Opaque => {
                let def_p = default_matrix(matrix);
                self.is_useful(&def_p, &q[1..], &tys[1..], refs, depth + 1)
            }
            MPat::Wild => {
                let col_con_key = matrix.iter().find_map(|r| match &r[0] {
                    MPat::Con { key, .. } => Some(key.as_str()),
                    _ => None,
                });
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
        if depth > MAX_DEPTH {
            return Vec::new();
        }

        // Lift bare `Lit` patterns when column 0 also uses a single boxing constructor (`I#`).
        let matrix_owned;
        let matrix = if let Some(box_con) = self.single_boxing_con(&tys[0], refs) {
            if matrix.iter().any(|r| matches!(&r[0], MPat::Con { key, .. } if key == &box_con)) {
                matrix_owned = lift_box_lits_matrix(matrix, &box_con);
                matrix_owned.as_slice()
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

                if !col_has_con {
                    // Column 0 contains only Wild / Lit / Opaque: don't spuriously split ADTs.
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
                    if seen.contains(c.key.as_str()) {
                        continue;
                    }
                    let rem = limit - out.len();
                    let tail_wits = self.uncovered(&def_p, &tys[1..], &c.next_refs, rem, depth + 1);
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
                    if !seen.contains(c.key.as_str()) {
                        continue;
                    }
                    let rem = limit - out.len();
                    let spec_p = specialize_con(matrix, &c.key, c.arity);
                    let mut spec_tys = Vec::with_capacity(c.arity + tys.len() - 1);
                    spec_tys.extend(c.field_tys.iter().cloned());
                    spec_tys.extend(tys[1..].iter().cloned());
                    let sub_wits = self.uncovered(&spec_p, &spec_tys, &c.next_refs, rem, depth + 1);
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
            let mpats: Vec<MPat> = pats
                .iter()
                .zip(tys)
                .map(|(p, t)| self.convert_pat(p, t, &refs))
                .collect();

            let useful = self.is_useful(&covered, &mpats, tys, &refs, 0);
            if !useful {
                if check_overlap {
                    let msg = format!("Pattern match is redundant\nIn {context_desc}");
                    self.out_warnings.push((*row_loc, msg, Warning::OverlappingPatterns));
                }
                continue;
            }

            match &rhs.body {
                Body::Plain(_) => {
                    covered.push(mpats);
                }
                Body::Guarded(alts) => {
                    let mut guard_covered = false;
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
                        }
                    }
                    if guard_covered {
                        covered.push(mpats);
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
    checker
        .env
        .data_decls
        .get(tc_name)
        .is_some_and(|(_, dd)| !dd.newtype && dd.cons.is_empty())
}

fn is_literal_backed_tycon(tc_name: &str, cons: &[String]) -> bool {
    if cons.len() == 1 && boxing_types(&cons[0]).is_some() {
        return true;
    }
    matches!(
        tc_name,
        "GHC.Num.Integer.Integer"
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
        Pat::Var(..) | Pat::Wild(_) | Pat::Lazy(..) => true,
        Pat::As(_, sub, _)
        | Pat::Bang(sub, _)
        | Pat::Sig(sub, _, _)
        | Pat::View(_, sub, _) => is_irrefutable_pat(checker, sub),
        Pat::Tuple(ps, _) => ps.iter().all(|p| is_irrefutable_pat(checker, p)),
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

/// Checks whether a `case` expression is compiler-generated by `do`, list comprehension,
/// or deferred-clause desugaring.
pub(crate) fn is_synthetic_case_scrut(scrut: &Expr) -> bool {
    match scrut {
        Expr::Var(q, _) => {
            q.qual.is_none()
                && (q.name.starts_with("$dox%")
                    || q.name.starts_with("$lcx%")
                    || q.name.starts_with("$dfx%"))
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
        Expr::Var(q, _) if q.qual.is_none() && (q.name.starts_with("$dox%") || q.name.starts_with("$lcx%"))
    )
}

impl Checker {
    /// Checks exhaustiveness and redundancy of function equations (`fun_clauses`).
    pub(crate) fn check_clauses_exhaustiveness(&mut self, clauses: &[Clause], arg_tys: &[Ty], name: &str) {
        if self.suppress_pat_warnings || clauses.is_empty() {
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
        let rows: Vec<(&[Pat], &Rhs, Loc)> = clauses
            .iter()
            .map(|c| (c.pats.as_slice(), &c.rhs, c.loc))
            .collect();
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
        if self.suppress_pat_warnings || loc.line == 0 {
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

    /// Checks nested `~p` irrefutable patterns inside a pattern whose outer match is synthetic
    /// (such as a `do`-block or list-comprehension generator).
    pub(crate) fn check_nested_lazy_pats(&mut self, pat: &Pat, ty: &Ty) {
        if self.suppress_pat_warnings
            || self.warning_options.level(Warning::IncompleteUniPatterns).is_none()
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
        if self.suppress_pat_warnings || loc.line == 0 || pats.is_empty() {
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
        if self.suppress_pat_warnings || loc.line == 0 {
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
        if self.suppress_pat_warnings || loc.line == 0 {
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
    pub(crate) fn check_rec_upd(&mut self, scrut_ty: &Ty, matched_cons: &[String], loc: Loc) {
        if self.suppress_pat_warnings || loc.line == 0 {
            return;
        }
        if self
            .warning_options
            .level(Warning::IncompleteRecordUpdates)
            .is_none()
        {
            return;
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
            },
        );
        tc.add_con(
            "M.Nothing",
            "M.Maybe",
            0,
            Scheme { nvars: 1, names: vec!["a".into()], visible: vec![0], preds: vec![], ty: maybe_a.clone() },
            vec![],
            false,
            vec![],
        );
        tc.add_con(
            "M.Just",
            "M.Maybe",
            1,
            Scheme { nvars: 1, names: vec!["a".into()], visible: vec![0], preds: vec![], ty: Ty::fun(Ty::Gen(0), maybe_a) },
            vec![],
            false,
            vec![],
        );

        // data Void
        tc.env.tycons.insert(
            "M.Void".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: vec![] },
        );
        tc.env.data_decls.insert(
            "M.Void".into(),
            (
                "M".into(),
                DataDecl {
                    newtype: false,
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
        tc.check_rec_upd(&Ty::con("M.Rec"), &["M.RA".to_string()], loc(5));
        assert_eq!(tc.warnings.len(), 1);
        assert_eq!(tc.warnings[0].2, Warning::IncompleteRecordUpdates);
        assert!(tc.warnings[0].1.contains("RB"));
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
            crate::tc::env::TyConInfo { arity: 0, cons: vec!["M.WS".into(), "M.SAlive".into()] },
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
            crate::tc::env::TyConInfo { arity: 0, cons: vec!["M.WL".into(), "M.LAlive".into()] },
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
    fn more_than_four_witnesses_truncates_with_ellipsis() {
        let mut tc = setup_checker();
        let big_ty = Ty::con("M.Six");
        let cons: Vec<String> = (1..=6).map(|i| format!("M.C{i}")).collect();
        tc.env.tycons.insert(
            "M.Six".into(),
            crate::tc::env::TyConInfo { arity: 0, cons: cons.clone() },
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
}
