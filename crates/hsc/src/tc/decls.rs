//! Module-level declarations: types, constructors, classes, instances, foreign imports.

use std::collections::{HashMap, HashSet};

use super::bind::explicit_binders;
use super::convert::{global_tycon_name, tvar_index, visible_signature_vars};
use super::env::{ClassInfo, InstInfo, OverlapMode, Synonym, TyConInfo};
use super::types::{subst_gen, subst_gen_pred, Pred, Scheme, Ty};
use super::{count_args, Checker, Given, TcError, TcErrors, Wanted, TR};
use crate::core::{Alt, Core, TopBind};
use crate::syntax::ast::{ClassDecl, ConDecl, ConFields, DataDecl, Decl, InstDecl, Loc, Minimal, Module, QName, Type};

impl Checker {
    /// Compare quantified heads independently of each registration path's variable order.
    fn alpha_heads(a: &[Ty], b: &[Ty], lr: &mut HashMap<u32, u32>, rl: &mut HashMap<u32, u32>) -> bool {
        fn same(a: &Ty, b: &Ty, lr: &mut HashMap<u32, u32>, rl: &mut HashMap<u32, u32>) -> bool {
            match (a, b) {
                (Ty::Gen(i), Ty::Gen(j)) => {
                    if let Some(old) = lr.get(i) {
                        return old == j;
                    }
                    if rl.contains_key(j) {
                        return false;
                    }
                    lr.insert(*i, *j);
                    rl.insert(*j, *i);
                    true
                }
                (Ty::App(f, x), Ty::App(g, y)) => same(f, g, lr, rl) && same(x, y, lr, rl),
                _ => a == b,
            }
        }
        a.len() == b.len() && a.iter().zip(b).all(|(x, y)| same(x, y, lr, rl))
    }

    /// Whether two instances' variables (paired by `lr`) have the same kinds. Instances
    /// registered without kinds (derived ones) agree with any.
    fn same_var_kinds(a: &[Option<String>], b: &[Option<String>], lr: &HashMap<u32, u32>) -> bool {
        a.is_empty() || b.is_empty() || lr.iter().all(|(i, j)| match (a.get(*i as usize).cloned().flatten(), b.get(*j as usize).cloned().flatten()) {
            (Some(x), Some(y)) => super::families::exact_same_kind(&x, &y),
            (None, None) => true,
            _ => false,
        })
    }

    /// The kind of each instance variable, as the class's and the context's kinds and the
    /// head's kind annotations fix it (see `InstInfo::var_kinds`).
    pub(super) fn instance_var_kinds(
        &mut self,
        class: &str,
        head: &[Ty],
        ctx: &[Pred],
        nvars: usize,
        args: &[&Type],
        binders: &[crate::syntax::ast::TyVarBind],
        tvs: &[String],
    ) -> Vec<Option<String>> {
        self.instance_var_kinds_and_reps(class, head, ctx, nvars, args, binders, tvs).0
    }

    /// Computes both `InstInfo::var_kinds` and concrete `RuntimeRep` names (`"BoxedRep Lifted"`,
    /// `"BoxedRep Unlifted"`, `"IntRep"`, ...) for each instance variable.
    fn instance_var_kinds_and_reps(
        &mut self,
        class: &str,
        head: &[Ty],
        ctx: &[Pred],
        nvars: usize,
        args: &[&Type],
        binders: &[crate::syntax::ast::TyVarBind],
        tvs: &[String],
    ) -> (Vec<Option<String>>, Vec<Option<String>>) {
        use super::kinds::Kind;
        let skolems: Vec<Ty> = (0..nvars).map(|_| self.metas.fresh_skolem("ik")).collect();
        let metas: Vec<Kind> = (0..nvars).map(|_| self.kinds.fresh()).collect();
        let mut skol_kinds = HashMap::new();
        for (s, k) in skolems.iter().zip(&metas) {
            if let Ty::Skol(id, _) = s {
                skol_kinds.insert(*id, k.clone());
            }
        }
        let preds = std::iter::once((class, head)).chain(ctx.iter().map(|p| (p.class.as_str(), p.args.as_slice())));
        for (cls, args) in preds {
            if self.env.classes.contains_key(cls) || self.kinds.tycons.contains_key(cls) {
                let t = args.iter().fold(Ty::con(cls), |f, a| Ty::app(f, super::types::subst_gen(a, &skolems)));
                let _ = self.infer_ty_kind(&t, &mut skol_kinds);
            } else {
                for a in args {
                    let _ = self.infer_ty_kind(&super::types::subst_gen(a, &skolems), &mut skol_kinds);
                }
            }
        }
        fn name(tc: &Checker, k: &Kind) -> Option<String> {
            // Non-lifted `TYPE rep` kinds (`TYPE 'IntRep`, `UnliftedType`, ...) are tracked by
            // `var_reps` / `InstInfo::kinds` using canonical `RuntimeRep` names.
            if let Some(rep) = super::kinds::runtime_rep_of_kind(k) {
                return (rep == "BoxedRep Lifted").then(|| "Type".into());
            }
            tc.kind_to_tag(k)
        }
        // Explicit annotations: `(arr :: a -> b) :> sub`, `forall (s :: Symbol).`.
        fn annotated<'t>(t: &'t Type, tvs: &[String], out: &mut Vec<(usize, &'t Type)>) {
            match t {
                Type::Sig(inner, k) => {
                    if let Type::Var(v, _) = inner.as_ref() {
                        if let Some(i) = tvs.iter().position(|x| x == v) {
                            out.push((i, k));
                        }
                    }
                    annotated(inner, tvs, out);
                }
                Type::App(f, a) | Type::Fun(f, a) => {
                    annotated(f, tvs, out);
                    annotated(a, tvs, out);
                }
                Type::MultFun(m, f, a) => {
                    annotated(m, tvs, out);
                    annotated(f, tvs, out);
                    annotated(a, tvs, out);
                }
                Type::List(e, _) => annotated(e, tvs, out),
                Type::Tuple(ts, _) => ts.iter().for_each(|t| annotated(t, tvs, out)),
                Type::OpChain(items, _) => items.iter().for_each(|i| {
                    if let crate::syntax::ast::TypeOpItem::Operand(t) = i {
                        annotated(t, tvs, out)
                    }
                }),
                _ => {}
            }
        }
        let mut sigs = Vec::new();
        for b in binders {
            if let (Some(k), Some(i)) = (&b.kind, tvs.iter().position(|x| *x == b.name)) {
                sigs.push((i, k));
            }
        }
        for a in args {
            annotated(a, tvs, &mut sigs);
        }
        for (i, k) in sigs {
            if i < nvars {
                let k = self.kind_from_type_in_scope(k, &mut HashMap::new());
                let _ = self.kinds.unify(&metas[i], &k);
            }
        }
        // The arguments of a function type are types (`C (a -> b)`).
        fn arrow_args(t: &Ty, out: &mut Vec<u32>) {
            if let Some((x, y)) = t.as_fun() {
                for v in [x, y] {
                    if let Ty::Gen(i) = v {
                        out.push(*i);
                    }
                }
            }
            if let Ty::App(f, x) = t {
                arrow_args(f, out);
                arrow_args(x, out);
            }
        }
        let mut lifted = Vec::new();
        head.iter().chain(ctx.iter().flat_map(|p| p.args.iter())).for_each(|t| arrow_args(t, &mut lifted));
        for i in lifted {
            if let Some(m) = metas.get(i as usize) {
                let z = self.kinds.zonk(m);
                if name(self, &z).is_none() && super::kinds::runtime_rep_of_kind(&z).is_none() {
                    let _ = self.kinds.unify(m, &Kind::Star);
                }
            }
        }
        let var_kinds = metas.iter().map(|k| name(self, &self.kinds.zonk(k))).collect();
        let var_reps = metas
            .iter()
            .map(|k| super::kinds::runtime_rep_of_kind(&self.kinds.zonk(k)))
            .collect();
        (var_kinds, var_reps)
    }

    fn instance_reps(&self, head: &[Ty], kinds: &[Option<String>]) -> Vec<Option<String>> {
        head.iter().enumerate().map(|(i, t)| self.rep_of_type(t).or_else(|| kinds.get(i).cloned().flatten())).collect()
    }

    fn prior_instance(
        &self,
        class: &str,
        head: &[Ty],
        kinds: &[Option<String>],
        var_kinds: &[Option<String>],
        ctx: &[Pred],
        declared: &HashMap<String, Option<Loc>>,
    ) -> Option<usize> {
        let prefix = format!("{}.$f", self.module);
        let reps = self.instance_reps(head, kinds);
        self.env.instances.position(class, |old| {
            let mut lr = HashMap::new();
            let mut rl = HashMap::new();
            old.dict.starts_with(&prefix)
                && !declared.contains_key(&old.dict)
                && self.instance_reps(&old.head, &old.kinds) == reps
                && Self::alpha_heads(&old.head, head, &mut lr, &mut rl)
                && old.ctx.len() == ctx.len()
                && old.ctx.iter().zip(ctx).all(|(a, b)| a.class == b.class && Self::alpha_heads(&a.args, &b.args, &mut lr, &mut rl))
                && Self::same_var_kinds(&old.var_kinds, var_kinds, &lr)
        })
    }

    fn check_duplicate_instance(
        &self,
        class: &str,
        head: &[Ty],
        kinds: &[Option<String>],
        var_kinds: &[Option<String>],
        declared: &HashMap<String, Option<Loc>>,
    ) -> TR<()> {
        let reps = self.instance_reps(head, kinds);
        let duplicate = self.env.instances.for_class(class).find(|old| {
            let mut lr = HashMap::new();
            // The implementation may repeat an instance declared in its own boot interface;
            // unboxed-head instances are tracked as `None` in `declared` so they do not collide
            // with boxed instances that share the same erased representation.
            declared.get(&old.dict).copied().flatten().is_some()
                && self.instance_reps(&old.head, &old.kinds) == reps
                && Self::alpha_heads(&old.head, head, &mut lr, &mut HashMap::new())
                // Heads that differ only in the kinds of their variables are different instances.
                && Self::same_var_kinds(&old.var_kinds, var_kinds, &lr)
        });
        if let Some(previous) = duplicate.and_then(|old| declared.get(&old.dict).copied().flatten()) {
            let head = Pred { class: class.into(), args: head.to_vec() };
            return self.err(format!(
                "Duplicate instance declaration for ‘{}’\nThe previous declaration is at line {}, column {}.",
                self.show_pred(&head), previous.line, previous.col
            ));
        }
        Ok(())
    }

    /// Checks GHC's functional dependency consistency condition (`[GHC-46208]`):
    /// for each fundep `from -> to` of `class` and every existing instance `old`,
    /// if the `from` arguments of `old` and the new instance unify under MGU `θ`
    /// (with kind-compatible variables), then their `to` arguments must also unify under `θ`.
    fn check_fundep_consistency(
        &self,
        class: &str,
        head: &[Ty],
        nvars: u32,
        kinds: &[Option<String>],
        var_kinds: &[Option<String>],
        replacing_dict: Option<&str>,
    ) -> TR<()> {
        let Some(info) = self.env.classes.get(class) else {
            return Ok(());
        };
        if info.fundeps.is_empty() {
            return Ok(());
        }
        fn max_gen_plus_one(t: &Ty) -> u32 {
            match t {
                Ty::Gen(i) => i + 1,
                Ty::App(f, a) => max_gen_plus_one(f).max(max_gen_plus_one(a)),
                _ => 0,
            }
        }
        fn shift_gens(t: &Ty, offset: u32) -> Ty {
            match t {
                Ty::Gen(i) => Ty::Gen(i + offset),
                Ty::App(f, a) => Ty::app(shift_gens(f, offset), shift_gens(a, offset)),
                _ => t.clone(),
            }
        }
        fn resolve_gen(t: &Ty, subst: &[Option<Ty>]) -> Ty {
            let mut cur = t.strip_kind_sig();
            while let Ty::Gen(v) = cur {
                if let Some(Some(next)) = subst.get(*v as usize) {
                    cur = next.strip_kind_sig();
                } else {
                    break;
                }
            }
            cur.clone()
        }
        fn occurs_gen(v: u32, t: &Ty, subst: &[Option<Ty>]) -> bool {
            match resolve_gen(t, subst) {
                Ty::Gen(w) => w == v,
                Ty::App(f, a) => occurs_gen(v, &f, subst) || occurs_gen(v, &a, subst),
                _ => false,
            }
        }
        fn is_family_app(t: &Ty, env: &super::env::Env) -> bool {
            matches!(t.strip_kind_sig().split_apps().0, Ty::Con(c) if env.families.get(c).is_some_and(|f| !f.data))
        }
        fn unify_fundep_ty(a: &Ty, b: &Ty, subst: &mut [Option<Ty>], env: &super::env::Env) -> bool {
            let a = resolve_gen(a, subst);
            let b = resolve_gen(b, subst);
            if a == b {
                return true;
            }
            if is_family_app(&a, env) || is_family_app(&b, env) {
                return true;
            }
            match (&a, &b) {
                (Ty::Gen(v), _) => {
                    if occurs_gen(*v, &b, subst) {
                        return false;
                    }
                    if let Some(slot) = subst.get_mut(*v as usize) {
                        *slot = Some(b);
                    }
                    true
                }
                (_, Ty::Gen(v)) => {
                    if occurs_gen(*v, &a, subst) {
                        return false;
                    }
                    if let Some(slot) = subst.get_mut(*v as usize) {
                        *slot = Some(a);
                    }
                    true
                }
                (Ty::App(f1, x1), Ty::App(f2, x2)) => {
                    unify_fundep_ty(f1, f2, subst, env) && unify_fundep_ty(x1, x2, subst, env)
                }
                _ => false,
            }
        }
        let kind_opt_compat = |a: Option<&Option<String>>, b: Option<&Option<String>>| -> bool {
            match (a.and_then(|x| x.as_deref()), b.and_then(|x| x.as_deref())) {
                (Some(x), Some(y)) => match (x.strip_prefix("kind:"), y.strip_prefix("kind:")) {
                    (Some(kx), Some(ky)) => super::families::same_kind(kx, ky),
                    _ => x == y,
                },
                _ => true,
            }
        };
        let n2 = nvars.max(head.iter().map(max_gen_plus_one).max().unwrap_or(0)) as usize;
        for old in self.env.instances.for_class(class) {
            if !self.is_instance_visible(old)
                || replacing_dict.is_some_and(|d| old.dict == d)
                || old.head.len() != head.len()
            {
                continue;
            }
            let n1 = old.nvars.max(old.head.iter().map(max_gen_plus_one).max().unwrap_or(0)) as usize;
            let total_vars = n1 + n2;
            let shifted_new: Vec<Ty> = head.iter().map(|t| shift_gens(t, n1 as u32)).collect();
            for (from, to) in &info.fundeps {
                if from.iter().any(|&i| i >= head.len() || !kind_opt_compat(old.kinds.get(i), kinds.get(i))) {
                    continue;
                }
                if to.iter().any(|&j| j >= head.len()) {
                    continue;
                }
                let mut subst: Vec<Option<Ty>> = vec![None; total_vars];
                if !from.iter().all(|&i| unify_fundep_ty(&old.head[i], &shifted_new[i], &mut subst, &self.env)) {
                    continue;
                }
                // Check whether kind-distinct variables make the `from` unification impossible
                // (e.g., `KnownNat n => Reifies n Integer` vs `KnownSymbol n => Reifies n String`).
                let mut root_kinds: HashMap<u32, &str> = HashMap::new();
                let mut var_kinds_compat = true;
                for v in 0..total_vars {
                    let kv = if v < n1 {
                        old.var_kinds.get(v).and_then(|k| k.as_deref())
                    } else {
                        var_kinds.get(v - n1).and_then(|k| k.as_deref())
                    };
                    let Some(kv) = kv else { continue };
                    match resolve_gen(&Ty::Gen(v as u32), &subst) {
                        Ty::Gen(w) => {
                            if let Some(&prev) = root_kinds.get(&w) {
                                if !super::families::same_kind(prev, kv) {
                                    var_kinds_compat = false;
                                    break;
                                }
                            } else {
                                root_kinds.insert(w, kv);
                            }
                        }
                        other => {
                            if self.var_kind_name(&other).is_some_and(|have| !super::families::same_kind(&have, kv)) {
                                var_kinds_compat = false;
                                break;
                            }
                        }
                    }
                }
                if !var_kinds_compat {
                    continue;
                }
                if !to.iter().all(|&j| unify_fundep_ty(&old.head[j], &shifted_new[j], &mut subst, &self.env)) {
                    let old_pred = Pred { class: class.into(), args: old.head.clone() };
                    let new_pred = Pred { class: class.into(), args: head.to_vec() };
                    return self.err(format!(
                        "Functional dependencies conflict between instance declarations:\n  instance {}\n  instance {}",
                        self.show_pred(&old_pred),
                        self.show_pred(&new_pred),
                    ));
                }
            }
        }
        Ok(())
    }

    /// Checks GHC's functional dependency coverage condition (`[GHC-21572]`):
    /// without `UndecidableInstances`, every type variable free in the `to` arguments of a
    /// fundep `from -> to` must appear in the `from` arguments; with `UndecidableInstances`,
    /// variables determined transitively through equalities and fundeps in the instance context
    /// satisfy the liberal coverage condition.
    fn check_fundep_coverage(
        &self,
        class: &str,
        head: &[Ty],
        ctx: &[Pred],
        ast_args: &[&Type],
        binders: &[crate::syntax::ast::TyVarBind],
        tvs: &[String],
    ) -> TR<()> {
        let Some(info) = self.env.classes.get(class) else {
            return Ok(());
        };
        if info.fundeps.is_empty() {
            return Ok(());
        }
        fn collect_gens(t: &Ty, out: &mut std::collections::HashSet<u32>) {
            match t {
                Ty::Gen(v) => {
                    out.insert(*v);
                }
                Ty::App(f, a) => {
                    collect_gens(f, out);
                    collect_gens(a, out);
                }
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                    for p in ps {
                        for a in &p.args {
                            collect_gens(a, out);
                        }
                    }
                    collect_gens(b, out);
                }
                Ty::ForallVis(_, b) => collect_gens(b, out),
                _ => {}
            }
        }
        fn collect_ast_tvs(t: &Type, tvs: &[String], out: &mut std::collections::HashSet<u32>) {
            use crate::syntax::ast::TypeOpItem;
            match t {
                Type::Var(v, _) => {
                    if let Some(idx) = tvs.iter().position(|n| n == v) {
                        out.insert(idx as u32);
                    }
                }
                Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
                    collect_ast_tvs(a, tvs, out);
                    collect_ast_tvs(b, tvs, out);
                }
                Type::MultFun(a, m, b) => {
                    collect_ast_tvs(a, tvs, out);
                    collect_ast_tvs(m, tvs, out);
                    collect_ast_tvs(b, tvs, out);
                }
                Type::List(inner, _) => collect_ast_tvs(inner, tvs, out),
                Type::Tuple(ts, _) => {
                    for x in ts {
                        collect_ast_tvs(x, tvs, out);
                    }
                }
                Type::Forall { binders, body, .. } => {
                    for b in binders {
                        if let Some(k) = &b.kind {
                            collect_ast_tvs(k, tvs, out);
                        }
                    }
                    collect_ast_tvs(body, tvs, out);
                }
                Type::Qual(ps, body) => {
                    for p in ps {
                        collect_ast_tvs(p, tvs, out);
                    }
                    collect_ast_tvs(body, tvs, out);
                }
                Type::OpChain(items, _) => {
                    for item in items {
                        if let TypeOpItem::Operand(x) = item {
                            collect_ast_tvs(x, tvs, out);
                        }
                    }
                }
                Type::Con(..) | Type::Lit(..) | Type::Wild(_) | Type::Splice(..) => {}
            }
        }
        fn is_eq_class(c: &str) -> bool {
            super::solve::is_eq_class(c)
                || matches!(
                    c,
                    "~" | "~~"
                        | "GHC.Types.~"
                        | "GHC.Types.~~"
                        | "Data.Type.Equality.~"
                        | "GHC.Internal.Data.Type.Equality.~"
                        | "GHC.Prim.~#"
                        | "GHC.Types.Coercible"
                        | "Data.Coerce.Coercible"
                        | "GHC.Internal.Data.Coerce.Coercible"
                )
        }
        for (from, to) in &info.fundeps {
            if from.iter().any(|&i| i >= head.len()) || to.iter().any(|&j| j >= head.len()) {
                continue;
            }
            let mut lhs_vars = std::collections::HashSet::new();
            for &i in from {
                collect_gens(&head[i], &mut lhs_vars);
                if let Some(ast_arg) = ast_args.get(i) {
                    collect_ast_tvs(ast_arg, tvs, &mut lhs_vars);
                }
            }
            // Close lhs_vars under explicit kind annotations on instance `forall` binders
            // (a type variable `a :: k` occurring in `from` also determines its kind variable `k`).
            loop {
                let before = lhs_vars.len();
                for b in binders {
                    if let Some(k) = &b.kind {
                        if let Some(idx) = tvs.iter().position(|n| n == &b.name) {
                            if lhs_vars.contains(&(idx as u32)) {
                                collect_ast_tvs(k, tvs, &mut lhs_vars);
                            }
                        }
                    }
                }
                if lhs_vars.len() == before {
                    break;
                }
            }
            let mut rhs_vars = std::collections::HashSet::new();
            for &j in to {
                collect_gens(&head[j], &mut rhs_vars);
            }
            if rhs_vars.is_subset(&lhs_vars) {
                continue;
            }
            if !self.undecidable_instances {
                let pred = Pred { class: class.into(), args: head.to_vec() };
                return self.err(format!(
                    "Illegal instance declaration for ‘{}’:\n  The coverage condition fails in class ‘{}’\n  (Use UndecidableInstances to permit liberal coverage)",
                    self.show_pred(&pred),
                    super::types::unqualify(class),
                ));
            }
            // Liberal coverage: close `known` under superclasses, equalities, and context fundeps.
            let mut all_ctx: Vec<Pred> = ctx.to_vec();
            let mut cursor = 0;
            while cursor < all_ctx.len() && all_ctx.len() < 128 {
                let p = all_ctx[cursor].clone();
                cursor += 1;
                if let Some(ci) = self.env.classes.get(&p.class) {
                    if p.args.len() >= ci.nparams as usize {
                        for sup in &ci.supers {
                            let inst_sup = Pred {
                                class: sup.class.clone(),
                                args: sup.args.iter().map(|a| super::types::subst_gen(a, &p.args)).collect(),
                            };
                            if !all_ctx.contains(&inst_sup) {
                                all_ctx.push(inst_sup);
                            }
                        }
                    }
                }
            }
            let mut known = lhs_vars;
            loop {
                let before = known.len();
                for p in &all_ctx {
                    if is_eq_class(&p.class) && p.args.len() >= 2 {
                        let mut v1 = std::collections::HashSet::new();
                        let mut v2 = std::collections::HashSet::new();
                        collect_gens(&p.args[p.args.len() - 2], &mut v1);
                        collect_gens(&p.args[p.args.len() - 1], &mut v2);
                        if v1.is_subset(&known) {
                            known.extend(v2.iter().copied());
                        }
                        if v2.is_subset(&known) {
                            known.extend(v1.iter().copied());
                        }
                    }
                    if let Some(ci) = self.env.classes.get(&p.class) {
                        for (pf, pt) in &ci.fundeps {
                            if pf.iter().any(|&i| i >= p.args.len()) || pt.iter().any(|&j| j >= p.args.len()) {
                                continue;
                            }
                            let mut pf_vars = std::collections::HashSet::new();
                            for &i in pf {
                                collect_gens(&p.args[i], &mut pf_vars);
                            }
                            if pf_vars.is_subset(&known) {
                                for &j in pt {
                                    collect_gens(&p.args[j], &mut known);
                                }
                            }
                        }
                    }
                }
                if known.len() == before {
                    break;
                }
            }
            if !rhs_vars.is_subset(&known) {
                let pred = Pred { class: class.into(), args: head.to_vec() };
                return self.err(format!(
                    "Illegal instance declaration for ‘{}’:\n  The liberal coverage condition fails in class ‘{}’",
                    self.show_pred(&pred),
                    super::types::unqualify(class),
                ));
            }
        }
        Ok(())
    }

    fn fresh_derived_dict(&mut self, strategy: &str, class: &str, tycon: &str) -> String {
        loop {
            let counter = self.dict_counter;
            self.dict_counter += 1;
            let name = format!("{}.$f{strategy}{}{tycon}_{counter}", self.module, super::types::unqualify(class));
            if !self.env.instances.has_dict(&name) { return name; }
        }
    }

    /// A single compatible implementation can supply a boot dictionary whose kind was
    /// not fixed during checking, adapting its context for prior SOURCE callers. Don't
    /// cache this completion until kind and dictionary-context equivalence is established.
    pub(crate) fn complete_boot_instances(&mut self, boot: &[InstInfo], binds: &mut Vec<TopBind>) -> TR<bool> {
        let names: std::collections::HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
        let mut certain = true;
        for old in boot {
            if names.contains(&old.dict) {
                continue;
            }
            let candidates: Vec<InstInfo> = self
                .env
                .instances
                .for_class(&old.class)
                .filter(|i| {
                    names.contains(&i.dict) && {
                        let mut lr = HashMap::new();
                        let mut rl = HashMap::new();
                        Self::alpha_heads(&old.head, &i.head, &mut lr, &mut rl)
                            && self
                                .instance_reps(&old.head, &old.kinds)
                                .iter()
                                .zip(self.instance_reps(&i.head, &i.kinds))
                                .all(|(a, b)| match (a, b) {
                                    (Some(x), Some(y)) => match (x.strip_prefix("kind:"), y.strip_prefix("kind:")) {
                                        (Some(kx), Some(ky)) => super::families::same_kind(kx, ky),
                                        _ => *x == y,
                                    },
                                    _ => true,
                                })
                    }
                })
                .cloned()
                .collect();
            if candidates.len() != 1 {
                return self.err(format!("Cannot complete SOURCE instance ‘{}’: implementation is ambiguous or missing", old.dict));
            }
            // The implementation may request a different, solvable context (GND uses
            // Eq [a] where the boot declaration exposes Eq a). Build evidence from
            // the boot caller's arguments instead of aliasing incompatible functions.
            let actual = &candidates[0];
            let mut lr = HashMap::new();
            let mut rl = HashMap::new();
            Self::alpha_heads(&old.head, &actual.head, &mut lr, &mut rl);
            let skolems: Vec<_> = (0..old.nvars).map(|_| self.metas.fresh_skolem("boot")).collect();
            let actual_vars: Vec<_> =
                (0..actual.nvars).map(|i| rl.get(&i).and_then(|j| skolems.get(*j as usize)).cloned().unwrap_or_else(|| self.meta())).collect();
            let params: Vec<_> = old.ctx.iter().map(|_| self.fresh_name("bootd")).collect();
            let givens = self.givens.len();
            let refinements = self.metas.skol_binds.clone();
            let applications = self.skol_apps.clone();
            let deferred = std::mem::take(&mut self.deferred_eqs);
            for (p, name) in old.ctx.iter().zip(&params) {
                self.add_given(Given { pred: super::types::subst_gen_pred(p, &skolems), ev: Core::Var(name.clone()) });
            }
            let mut body = Core::Var(actual.dict.clone());
            let mut wanted = Vec::new();
            for p in &actual.ctx {
                let ev = self.fresh_name("bootw");
                wanted.push(Wanted { pred: super::types::subst_gen_pred(p, &actual_vars), ev: ev.clone(), loc: self.loc, origin: super::WantedOrigin::Other });
                body = Core::App(Box::new(body), Box::new(Core::Var(ev)));
            }
            let solved = self.solve(wanted).and_then(|solved| {
                self.retry_deferred()?;
                if !self.deferred_eqs.is_empty() {
                    return self.err(format!("Cannot complete SOURCE instance ‘{}’: unresolved context equality", old.dict));
                }
                Ok(solved)
            });
            self.givens.truncate(givens);
            self.metas.skol_binds = refinements;
            self.skol_apps = applications;
            self.deferred_eqs = deferred;
            let (evidence, residual) = solved?;
            if !residual.is_empty() {
                return self.err(format!("Cannot complete SOURCE instance ‘{}’: implementation context is not implied by its boot declaration", old.dict));
            }
            body = Core::Let(evidence, Box::new(body));
            for p in params.into_iter().rev() {
                body = Core::Lam(p, Box::new(body));
            }
            binds.push(TopBind { name: old.dict.clone(), body });
            if let Some(i) = self.env.instances.position(&old.class, |i| i.dict == old.dict) {
                self.env.instances.remove(i);
            }
            certain = false;
        }
        Ok(certain)
    }

    /// Checks a renamed module and returns its Core bindings. The environment is
    /// extended with everything the module defines.
    pub fn check_module(&mut self, m: &Module) -> Result<Vec<TopBind>, TcErrors> {
        self.check_module_with_main(m, None)
    }

    pub(crate) fn check_module_with_main(&mut self, m: &Module, main: Option<(&str, &str, Loc)>) -> Result<Vec<TopBind>, TcErrors> {
        self.module = m.name.clone();
        self.coercions.clear();
        self.lifted_checks.clear();
        // Equalities a previous module left stuck are of no use to this one.
        self.deferred_eqs.clear();
        self.closed_locals.clear();
        self.known_cons.clear();
        self.vars.retain(|k, _| k.contains('.') || !k.contains('%'));
        self.dict_counter = 0;
        self.counter = crate::core::module_name_base(&m.name, self.boot) + (1 << 23);
        self.numeric_defaults = None;
        self.warnings.clear();
        self.errors.clear();
        self.poisoned_vars.clear();
        self.bad_sig_names.clear();
        self.metas.clear_poisoned();
        self.out.clear();
        self.inferred_unsafe = false;
        self.visible_cons = m.visible_cons.clone();
        let decls = &m.decls;

        // 0. Check synonym cycles, register families and synonyms so kind checking can expand
        // type synonyms in kind annotations (`Type`, `LiftedRep`, `Nat`, `UnliftedType`, ...).
        check_type_synonym_cycles(&m.name, decls).map_err(TcErrors::from)?;

        // Register COMPLETE pragmas so patcheck sees them both locally and across modules.
        for d in decls {
            if let Decl::Complete { cons, tycon, .. } = d {
                let members: Vec<String> = cons.iter().map(|(q, _)| global_tycon_name(q)).collect();
                let tc = tycon.as_ref().map(|(q, _)| global_tycon_name(q));
                if !self.env.complete_sets.iter().any(|(m, t)| *m == members && *t == tc) {
                    self.env.complete_sets.push((members, tc));
                }
            }
        }

        // Type families: declared first, so that equations and uses can refer to them.
        let mut family_decls: Vec<(&Decl, Option<&ClassDecl>)> = Vec::new();
        for d in decls {
            match d {
                Decl::TypeFamily { .. } => family_decls.push((d, None)),
                Decl::Class(cd) => {
                    family_decls.extend(cd.decls.iter().filter(|x| matches!(x, Decl::TypeFamily { .. })).map(|x| (x, Some(cd))))
                }
                _ => {}
            }
        }
        for (d, owner) in &family_decls {
            if let Decl::TypeFamily { name, params, equations, data, injective, .. } = d {
                let key = format!("{}.{name}", self.module);
                self.register_family(&key, params.len(), equations.is_some(), *data);
                let positions: Vec<usize> =
                    params.iter().enumerate().filter(|(_, p)| injective.contains(&p.name)).map(|(i, _)| i).collect();
                let assoc_params = owner.map(|cd| {
                    params
                        .iter()
                        .map(|p| cd.tyvars.iter().position(|cv| cv.name == p.name))
                        .collect()
                });
                if let Some(f) = self.env.families.get_mut(&key) {
                    f.injective = positions;
                    f.assoc_params = assoc_params;
                    f.assoc_class = owner.map(|cd| format!("{}.{}", self.module, cd.name));
                }
            }
        }

        // 1. Type synonyms and type constructors. A synonym may mention one declared after it, so the
        // right-hand sides are converted again until nothing changes (a chain has at most one
        // link per synonym).
        let synonym_decls: Vec<&Decl> = decls.iter().filter(|d| matches!(d, Decl::TypeSyn { .. })).collect();
        let mut failed_syns: HashSet<String> = HashSet::new();
        for _ in 0..=synonym_decls.len() {
            let mut changed = false;
            for d in &synonym_decls {
                if let Decl::TypeSyn { name, tyvars, rhs, loc, .. } = d {
                    let key = format!("{}.{name}", self.module);
                    if failed_syns.contains(&key) {
                        continue;
                    }
                    self.loc = *loc;
                    let mut tvs: Vec<String> = tyvars.iter().map(|t| t.name.clone()).collect();
                    let rhs_ty = match self.convert_type(rhs, &mut tvs) {
                        Ok(t) => t,
                        Err(e) => {
                            failed_syns.insert(key);
                            self.record_error(e);
                            continue;
                        }
                    };
                    let syn = Synonym { nparams: tyvars.len() as u32, rhs: rhs_ty };
                    let same = self.env.synonyms.get(&key).is_some_and(|old| old.rhs == syn.rhs && old.nparams == syn.nparams);
                    if !same {
                        changed = true;
                        self.env.synonyms.insert(key, syn);
                    }
                }
            }
            if !changed {
                break;
            }
        }
        if let Err(e) = self.check_kinds(decls) {
            self.record_error(e);
        }
        self.warn_kind_constructors(&m.kind_annotations);
        for d in decls {
            if let Decl::Data(dd) = d {
                if dd.type_data {
                    self.env.tycons.insert(
                        format!("{}.{}", self.module, dd.name),
                        TyConInfo { arity: dd.tyvars.len(), is_boot_abstract: false, cons: vec![] },
                    );
                    for c in &dd.cons {
                        let arity = match &c.fields {
                            ConFields::Positional(fs) => fs.len(),
                            ConFields::Record(gs) => gs.iter().map(|(ns, _)| ns.len()).sum(),
                        };
                        self.env.tycons.insert(
                            format!("{}.{}", self.module, c.name),
                            TyConInfo { arity, is_boot_abstract: false, cons: vec![] },
                        );
                    }
                } else {
                    let cons: Vec<String> = dd.cons.iter().map(|c| format!("{}.{}", self.module, c.name)).collect();
                    self.env.tycons.insert(
                        format!("{}.{}", self.module, dd.name),
                        TyConInfo {
                            arity: dd.tyvars.len(),
                            is_boot_abstract: self.boot && cons.is_empty(),
                            cons,
                        },
                    );
                }
            } else if let Decl::RoleAnnotation { name, roles, .. } = d {
                let key = match &name.qual {
                    Some(m) => format!("{m}.{}", name.name),
                    None => format!("{}.{}", self.module, name.name),
                };
                self.env.tycon_roles.insert(key, roles.clone());
            }
        }

        // Equations: closed families in order, then the instances of open families.
        let local_cons = self.build_local_cons(decls);
        for (d, _) in &family_decls {
            if let Decl::TypeFamily { name, equations: Some(eqs), .. } = d {
                let key = format!("{}.{name}", self.module);
                for e in eqs {
                    // A closed family's equations are written with its own name.
                    let _ = name;
                    let (var_kinds, implicit_kinds) =
                        self.infer_family_equation_kinds(&key, &e.args, &e.rhs, e.loc, &local_cons);
                    if let Err(err) = self.add_family_equation_kinded(
                        &key,
                        &e.args,
                        &e.rhs,
                        e.loc,
                        false,
                        &var_kinds,
                        implicit_kinds,
                    ) {
                        self.record_error(err);
                    }
                }
            }
        }
        // Instances' equations, and classes' defaults for their associated types (tried last).
        let mut instance_eqs: Vec<(&Decl, bool, Option<&InstDecl>)> = Vec::new();
        for d in decls {
            match d {
                Decl::TypeInstance { .. } => instance_eqs.push((d, false, None)),
                Decl::Instance(id) => {
                    instance_eqs.extend(id.decls.iter().filter(|x| matches!(x, Decl::TypeInstance { .. })).map(|x| (x, false, Some(id))))
                }
                Decl::Class(cd) => {
                    instance_eqs.extend(cd.decls.iter().filter(|x| matches!(x, Decl::TypeInstance { .. })).map(|x| (x, true, None)))
                }
                _ => {}
            }
        }
        for (d, default, inst) in instance_eqs {
            if let Decl::TypeInstance { name, equation, .. } = d {
                let key = global_tycon_name(name);
                if self.env.families.get(&key).is_some_and(|family| family.closed) {
                    self.record_error(TcError {
                        loc: equation.loc,
                        msg: format!(
                            "Closed type family ‘{}’ cannot have a separate instance\nPut the equation inside the family’s ‘where’ block.",
                            name.name,
                        ),
                    });
                    continue;
                }
                let inst_parts = inst.and_then(|id| instance_head_parts(&id.head).map(|(_, args)| (id.binders.as_slice(), args)));
                let inst_ref = inst_parts.as_ref().map(|(bs, args)| (*bs, args.as_slice()));
                if let Err(e) = self.check_assoc_instance_head(&key, inst_ref, &equation.args, default, equation.loc) {
                    self.record_error(e);
                    continue;
                }
                let (mut var_kinds, implicit_kinds) =
                    self.infer_family_equation_kinds(&key, &equation.args, &equation.rhs, equation.loc, &local_cons);
                if let Some(id) = inst {
                    for (v, k) in self.assoc_var_kinds(id) {
                        var_kinds.entry(v).or_insert(k);
                    }
                }
                if let Err(e) = self.add_family_equation_kinded(
                    &key,
                    &equation.args,
                    &equation.rhs,
                    equation.loc,
                    default,
                    &var_kinds,
                    implicit_kinds,
                ) {
                    self.record_error(e);
                }
            }
        }

        // 2. Data constructors and field selectors.
        let mut derived: Vec<Decl> = Vec::new();
        // The declaration each instance derived in a `deriving` clause is for.
        let mut derived_from: Vec<DataDecl> = Vec::new();
        for d in decls {
            if let Decl::Data(dd) = d {
                if dd.type_data {
                    if let Err((loc, msg)) = dd.validate_type_data() {
                        self.record_error(TcError { loc, msg });
                    }
                    continue;
                }
                if let Err(e) = self.data_decl(dd) {
                    self.record_error(e);
                    continue;
                }
                self.env.data_decls.insert(
                    format!("{}.{}", self.module, dd.name),
                    (self.module.clone(), dd.clone()),
                );
                match self.derive_instances(dd) {
                    Ok(insts) => {
                        derived_from.extend(insts.iter().map(|_| dd.clone()));
                        derived.extend(insts);
                    }
                    Err(e) => self.record_error(e),
                }
            }
        }

        // 3. Classes: dictionary layout, selectors, and default-method names.
        let mut class_decls: Vec<&ClassDecl> = Vec::new();
        let mut failed_classes: HashSet<String> = HashSet::new();
        for d in decls {
            if let Decl::Class(cd) = d {
                match self.class_header(cd) {
                    Ok(()) => class_decls.push(cd),
                    Err(e) => {
                        failed_classes.insert(format!("{}.{}", self.module, cd.name));
                        self.record_error(e);
                    }
                }
            }
        }
        if !self.undecidable_superclasses {
            if let Err(e) = self.check_superclass_cycles(&class_decls) {
                self.record_error(e);
            }
        }
        if !self.allow_ambiguous_types && self.user_module && !self.boot {
            for cd in &class_decls {
                for d in &cd.decls {
                    if let Decl::Sig { names, ty, loc } = d {
                        if super::bind::type_has_wildcard(ty) {
                            continue;
                        }
                        for name in names {
                            let mkey = format!("{}.{name}", self.module);
                            if let Some(scheme) = self.env.values.get(&mkey).cloned() {
                                if let Err(e) = self.check_signature_ambiguity(&scheme, ty, *loc) {
                                    self.record_error(e);
                                }
                            }
                        }
                    }
                }
            }
        }
        // Validate `type role` annotations against inferred roles: annotations may strengthen
        // (Phantom -> Representational -> Nominal) but never weaken an inferred role.
        for d in decls {
            if let Decl::RoleAnnotation { name, roles, loc } = d {
                let key = match &name.qual {
                    Some(m) => format!("{m}.{}", name.name),
                    None => format!("{}.{}", self.module, name.name),
                };
                if let Err(e) = self.check_role_annotation(&key, &name.name, roles, *loc) {
                    self.record_error(e);
                }
            }
        }
        // Newtype deriving and standalone deriving, once this module's classes are known.
        let mut instance_locs = HashMap::new();
        let mut pending_newtypes = Vec::new();
        for d in decls {
            if let Decl::Data(dd) = d {
                if dd.type_data || !self.env.data_decls.contains_key(&format!("{}.{}", self.module, dd.name)) {
                    continue;
                }
                if let Err(e) = self.register_newtype_deriving(dd, None, &mut instance_locs, &mut pending_newtypes) {
                    self.record_error(e);
                }
            }
        }
        for d in decls {
            if let Decl::Deriving(sd) = d {
                self.loc = sd.loc;
                match self.standalone_derive(sd, &mut instance_locs, &mut pending_newtypes) {
                    Ok(mut instances) => {
                        for decl in &mut instances {
                            if let Decl::Instance(id) = decl {
                                id.unboxed_head = sd.unboxed_head;
                                id.loc = sd.loc;
                            }
                        }
                        derived.extend(instances);
                    }
                    Err(e) => self.record_error(e),
                }
            }
        }
        // The associated type equations of derived instances (`Rep T` of a derived Generic).
        for d in &derived {
            if let Decl::Instance(id) = d {
                for x in &id.decls {
                    if let Decl::TypeInstance { name, equation, .. } = x {
                        if let Err(e) = self.add_family_equation(&global_tycon_name(name), &equation.args, &equation.rhs, equation.loc) {
                            self.record_error(e);
                        }
                    }
                }
            }
        }

        // 4. Foreign imports.
        for d in decls {
            if let Decl::Foreign { import: true, prim, entity, name, ty, loc } = d {
                self.loc = *loc;
                if let Err(e) = self.foreign_import(name, entity.as_deref(), ty, *prim) {
                    self.record_error(e);
                    let key = format!("{}.{name}", self.module);
                    self.vars.insert(key.clone(), Scheme::error());
                    self.poisoned_vars.insert(key);
                }
            }
        }

        // 5. Instance headers, visible before any body is checked.
        let mut all_insts: Vec<(InstDecl, String)> = Vec::new();
        let mut derived_insts: Vec<(usize, DataDecl, bool)> = Vec::new();
        for d in decls {
            if let Decl::Instance(id) = d {
                if let Some((Type::Con(q, _), _)) = instance_head_parts(&id.head) {
                    if failed_classes.contains(&global_tycon_name(q)) {
                        continue;
                    }
                }
                match self.instance_header(id, &mut instance_locs) {
                    Ok(Some(dict)) => all_insts.push((id.clone(), dict)),
                    Ok(None) => {}
                    Err(e) => self.record_error(e),
                }
            }
        }
        for (i, d) in derived.iter().enumerate() {
            if let Decl::Instance(id) = d {
                if let Some((Type::Con(q, _), _)) = instance_head_parts(&id.head) {
                    if failed_classes.contains(&global_tycon_name(q)) {
                        continue;
                    }
                }
                let before = self.env.instances.len();
                match self.instance_header(id, &mut instance_locs) {
                    Ok(Some(dict)) => {
                        all_insts.push((id.clone(), dict));
                        if let Some(dd) = derived_from.get(i).filter(|_| self.env.instances.len() > before) {
                            let anyclass = id.overlap.as_deref() == Some(super::derive::DERIVED_ANYCLASS_MARK);
                            derived_insts.push((self.env.instances.len() - 1, dd.clone(), anyclass));
                        }
                    }
                    Ok(None) => {}
                    Err(e) => self.record_error(e),
                }
            }
        }
        self.reduce_derived_contexts(&derived_insts);
        if let Some(Decl::Default { types, loc }) = decls.iter().find(|d| matches!(d, Decl::Default { .. })) {
            if let Err(e) = self.check_default_types(types, *loc) {
                self.record_error(e);
            }
        }
        // 5b. Required constraints from pattern synonym signatures (`pattern P :: req => ... -> res`).
        for d in decls {
            if let Decl::PatSynSig { names, ty, loc } = d {
                self.register_patsyn_req(names, ty, *loc);
            }
        }
        // 6. Top-level values.
        let is_rule = |d: &Decl| matches!(d, Decl::Fun { name, .. } if name.starts_with(crate::rename::RULE_PREFIX));
        let value_decls: Vec<Decl> = decls
            .iter()
            .filter(|d| matches!(d, Decl::Fun { .. } | Decl::PatBind { .. } | Decl::Sig { .. }) && !is_rule(d))
            .cloned()
            .collect();
        let rule_decls: Vec<Decl> = decls.iter().filter(|d| is_rule(d)).cloned().collect();
        if self.boot {
            // A boot file declares types only: each signature is the value's scheme.
            for d in &value_decls {
                if let Decl::Sig { names, ty, loc } = d {
                    if names.iter().all(|n| self.bad_sig_names.contains(n)) {
                        continue;
                    }
                    self.loc = *loc;
                    match self.sig_scheme(ty, &[]) {
                        Ok(scheme) => {
                            for n in names {
                                if !self.bad_sig_names.contains(n) {
                                    self.env.values.insert(format!("{}.{n}", self.module), scheme.clone());
                                }
                            }
                        }
                        Err(e) => self.record_error(e),
                    }
                }
            }
        } else {
            let t_binds = std::time::Instant::now();
            let mut binds = match self.infer_binds(&value_decls, true) {
                Ok(b) => b,
                Err(e) => {
                    self.record_error(e);
                    Vec::new()
                }
            };
            // Rewrite rules, each on its own: one that does not check (or leaves constraints to
            // the module's) is left out, as GHC would reject it but no result depends on it.
            for d in &rule_decls {
                let loc = self.loc;
                let res = self.with_speculative(|tc| {
                    tc.with_recovery_scope(|tc| {
                        let b = tc.infer_binds(std::slice::from_ref(d), true)?;
                        if tc.wanted.is_empty() {
                            Ok(b)
                        } else {
                            Err(TcError { loc, msg: "constraints left".into() })
                        }
                    })
                });
                match res {
                    Ok(b) => binds.extend(b),
                    Err(e) => {
                        if let Decl::Fun { name, .. } = d {
                            self.vars.remove(&format!("{}.{name}", self.module));
                            if std::env::var_os("HSC_DEBUG_RULES").is_some() {
                                eprintln!("rule {} in {} not checked: {}", name, self.module, e.msg);
                            }
                        }
                    }
                }
                self.loc = loc;
            }
            if std::env::var_os("HSC_TIME_TC").is_some() && t_binds.elapsed().as_millis() >= 200 {
                eprintln!("tc {}: top-level values: {} ms", self.module, t_binds.elapsed().as_millis());
            }
            // Evidence that ends up at top level (`d%12` of an ungeneralised group) is named
            // after the module, like everything at top level (see `top_binds_from_evidence`).
            let prefix = format!("{}.", self.module);
            let map: HashMap<String, String> = binds
                .iter()
                .filter(|(n, _)| !n.starts_with(&prefix) && !n.contains('.'))
                .map(|(n, _)| (n.clone(), format!("{prefix}ev%{n}")))
                .collect();
            if !map.is_empty() {
                for (name, body) in binds.iter_mut() {
                    crate::core::rename_vars(body, &map);
                    if let Some(n) = map.get(name.as_str()) {
                        *name = n.clone();
                    }
                }
                for b in self.out.iter_mut() {
                    crate::core::rename_vars(&mut b.body, &map);
                }
            }
            for (name, body) in binds {
                self.out.push(TopBind { name, body });
            }
        }

        // 7. Class default methods and 8. instance bodies: a boot file has none.
        if !self.boot {
            for cd in &class_decls {
                if let Err(e) = self.with_recovery_scope(|tc| tc.class_defaults(cd)) {
                    self.record_error(e);
                }
            }
            for pending in pending_newtypes {
                if let Err(e) = self.with_recovery_scope(|tc| tc.standalone_newtype_body(pending)) {
                    self.record_error(e);
                }
            }
            let slow = std::env::var_os("HSC_TIME_TC").is_some();
            for (id, dict) in &all_insts {
                let t = std::time::Instant::now();
                if let Err(e) = self.with_recovery_scope(|tc| tc.instance_body(id, dict)) {
                    self.record_error(e);
                }
                if slow && t.elapsed().as_millis() >= 200 {
                    eprintln!("tc {}: instance {:?}: {} ms", self.module, id.head, t.elapsed().as_millis());
                }
            }
        }

        // Foreign exports: C-callable entries into this module's code (see `foreign_export`).
        // ghc-internal's exports are entries of GHC's RTS (`forkOS_entry`), which hsc's runtime
        // does not call.
        if !self.boot && !self.module.starts_with("GHC.Internal.") {
            for d in decls {
                if let Decl::Foreign { import: false, entity, name, ty, loc, .. } = d {
                    self.loc = *loc;
                    if let Err(e) = self.with_recovery_scope(|tc| tc.foreign_export(name, entity.as_deref(), ty)) {
                        self.record_error(e);
                    }
                }
            }
        }

        // Check the entry action before defaulting, so e.g. the monomorphic binding
        // `main = pure ()` fixes its applicative to IO.
        if let Some((key, name, loc)) = main {
            self.loc = loc;
            if !self.poisoned_vars.contains(key) {
                match self.lookup_var(key) {
                    None => {
                        self.record_error(TcError {
                            loc,
                            msg: format!("The IO action ‘{name}’ is not defined in module ‘{}’", m.name),
                        });
                    }
                    Some(scheme) => {
                        let (body, ty) = self.inst_var(key, &scheme, loc);
                        let expected = Ty::app(Ty::con("GHC.Types.IO"), self.meta());
                        match self.unify_at(&ty, &expected) {
                            Ok(()) => {
                                if key != "Main.main" || !scheme.preds.is_empty() {
                                    self.out.push(TopBind { name: crate::core::MAIN_ENTRY.into(), body });
                                }
                            }
                            Err(mut err) => {
                                err.msg.push_str(&format!("\nWhen checking the type of the IO action ‘{name}’"));
                                self.record_error(err);
                            }
                        }
                    }
                }
            }
        }

        // 9. Remaining constraints at top level: defaulting, then error.
        let wanted = std::mem::take(&mut self.wanted);
        let wanted: Vec<_> = wanted
            .into_iter()
            .filter(|w| !self.pred_mentions_poisoned_meta(&w.pred))
            .collect();
        match self.solve(wanted) {
            Ok((binds, residual)) => {
                self.top_binds_from_evidence(binds);
                match self.default_residual(residual) {
                    Ok(residual) => {
                        for w in &residual {
                            if self.pred_mentions_poisoned_meta(&w.pred) {
                                continue;
                            }
                            if let Err(e) = self.ambiguity_error::<()>(w) {
                                self.record_error(e);
                            }
                        }
                    }
                    Err(e) => self.record_error(e),
                }
            }
            Err(e) => self.record_error(e),
        }

        self.check_lifted_instantiations();

        if !self.errors.is_empty() {
            self.out.clear();
            return Err(TcErrors(self.take_errors()));
        }

        // 10. Publish this module's schemes to the global environment.
        let prefix = format!("{}.", self.module);
        let publish: Vec<(String, Scheme)> = self
            .vars
            .iter()
            .filter(|(k, _)| k.starts_with(&prefix))
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();
        for (k, v) in publish {
            self.env.values.insert(k, v);
        }
        // GHC's desugarer patches these magic definitions: the equality proof is the constructor
        // (its source is self-referential), and unsafeCoerce# is the identity.
        if self.module == "GHC.Internal.Unsafe.Coerce" {
            for b in self.out.iter_mut() {
                if b.name == "GHC.Internal.Unsafe.Coerce.unsafeEqualityProof" {
                    b.body = Core::Con("GHC.Internal.Unsafe.Coerce.UnsafeRefl".into(), vec![]);
                } else if b.name == "GHC.Internal.Unsafe.Coerce.unsafeCoerce#" {
                    b.body = Core::Lam("uc%".into(), Box::new(Core::Var("uc%".into())));
                }
            }
        }
        Ok(std::mem::take(&mut self.out))
    }

    fn data_decl(&mut self, dd: &DataDecl) -> TR<()> {
        self.loc = dd.loc;
        let tycon = format!("{}.{}", self.module, dd.name);
        let tvs: Vec<String> = dd.tyvars.iter().map(|t| t.name.clone()).collect();
        let n = tvs.len() as u32;
        let mut head_tvs = tvs.clone();
        let mut head_args: Vec<Ty> = Vec::with_capacity(dd.tyvars.len());
        for (i, tv) in dd.tyvars.iter().enumerate() {
            let arg = Ty::Gen(i as u32);
            let arg = match &tv.kind {
                Some(k) if super::convert::is_applied_data_kind(k) => {
                    let before = head_tvs.len();
                    let k_ty = self.convert_type(k, &mut head_tvs)?;
                    if head_tvs.len() == before {
                        Ty::kind_sig(arg, k_ty)
                    } else {
                        head_tvs.truncate(before);
                        arg
                    }
                }
                _ => arg,
            };
            head_args.push(arg);
        }
        let result_head = Ty::apps(Ty::Con(tycon.clone()), head_args);

        // Field types per constructor, with occurrence names of record fields and field multiplicities.
        let mut per_con: Vec<(String, Vec<String>, Vec<Ty>, Scheme, Vec<Ty>)> = Vec::new();
        let mut record_fields = HashMap::new();
        for (tag, c) in dd.cons.iter().enumerate() {
            self.loc = c.loc;
            let mut vars = head_tvs.clone();
            for e in &c.exist {
                tvar_index(&mut vars, &e.name);
            }
            let mut field_tys = Vec::new();
            let mut field_mults = Vec::new();
            let mut has_non_one_mult = false;
            let mut occs = Vec::new();
            match &c.fields {
                ConFields::Positional(fs) => {
                    for f in fs {
                        field_tys.push(self.convert_type(&f.ty, &mut vars)?);
                        let m = match &f.mult {
                            Some(mt) => self.convert_type(mt, &mut vars)?,
                            None => Ty::con(super::types::MULT_ONE),
                        };
                        if !m.is_mult_one() {
                            has_non_one_mult = true;
                        }
                        field_mults.push(m);
                    }
                }
                ConFields::Record(groups) => {
                    for (names, f) in groups {
                        let t = self.convert_type(&f.ty, &mut vars)?;
                        let m = match &f.mult {
                            Some(mt) => self.convert_type(mt, &mut vars)?,
                            None => Ty::con(super::types::MULT_ONE),
                        };
                        if !m.is_mult_one() {
                            has_non_one_mult = true;
                        }
                        for nm in names {
                            // In an ordinary datatype the constructors share the header's
                            // type variables. Repeated field labels must give the same type.
                            if c.gadt_result.is_none() && c.exist.is_empty() {
                                if let Some((first_con, first_ty)) = record_fields.get(nm) {
                                    let a = self.normalize(first_ty);
                                    let b = self.normalize(&t);
                                    if simple_record_type(&a, n) && simple_record_type(&b, n) && a != b {
                                        let field = crate::rename::iface::field_label(nm);
                                        return self.err(format!(
                                            "Constructors ‘{first_con}’ and ‘{}’ give different types for field ‘{field}’\n‘{first_con}’ uses ‘{}’, while ‘{}’ uses ‘{}’.",
                                            c.name, self.show(&a), c.name, self.show(&b)
                                        ));
                                    }
                                } else {
                                    record_fields.insert(nm.clone(), (c.name.as_str(), t.clone()));
                                }
                            }
                            occs.push(nm.clone());
                            field_tys.push(t.clone());
                            field_mults.push(m.clone());
                        }
                    }
                }
            }
            if dd.newtype && has_non_one_mult {
                return Err(TcError {
                    loc: c.loc,
                    msg: format!(
                        "A newtype constructor must be linear\nIn the definition of data constructor ‘{}’",
                        c.name
                    ),
                });
            }
            if dd.newtype && !self.unlifted_newtypes {
                if let Some(ft) = field_tys.first() {
                    let norm_ft = self.normalize(ft);
                    let (fhead, _) = norm_ft.split_apps();
                    let is_unlifted = matches!(
                        fhead,
                        Ty::Con(n) if Self::is_ffi_unlifted_scalar(n)
                            || Self::is_ffi_unlifted_arg_only(n)
                            || n.starts_with("Builtin.(#")
                            || n.ends_with('#')
                    );
                    if is_unlifted {
                        return Err(TcError {
                            loc: dd.loc,
                            msg: format!(
                                "Newtype ‘{}’ wraps an unlifted type ‘{}’; enable UnliftedNewtypes",
                                dd.name,
                                self.show(&norm_ft)
                            ),
                        });
                    }
                }
            }
            if !has_non_one_mult {
                field_mults.clear();
            }
            let res = match &c.gadt_result {
                Some(t) => {
                    let mut result = self.convert_type(t, &mut vars)?;
                    let (head, args) = result.split_apps();
                    // A data-family instance has a synthetic representation name. Its
                    // constructor returns the public family application instead.
                    if !dd.name.starts_with("R:") && !matches!(head, Ty::Con(name) if name == &tycon) {
                        let parent = Ty::Con(tycon.clone());
                        let expected = self.show(&parent);
                        let (expected, actual) = if expected == self.show(head) {
                            let show = |ty| super::types::show_ty_qualified(&self.metas, ty);
                            (show(&parent), show(&result))
                        } else {
                            (expected, self.show(&result))
                        };
                        return Err(TcError {
                            loc: t.loc(),
                            msg: format!(
                                "Constructor ‘{}’ must return its parent type\nExpected a result headed by ‘{expected}’\nActual result: ‘{actual}’",
                                c.name
                            ),
                        });
                    }
                    let mut gadt_vks: Vec<(String, Type)> = Vec::new();
                    for b in &c.exist {
                        if let Some(k) = &b.kind {
                            if !gadt_vks.iter().any(|(n, _)| n == &b.name) {
                                gadt_vks.push((b.name.clone(), k.clone()));
                            }
                        }
                    }
                    super::bind::sig_var_kinds_of(t, &mut gadt_vks);
                    gadt_vks.retain(|(_, k)| super::convert::is_applied_data_kind(k));
                    if !gadt_vks.is_empty() && !args.is_empty() {
                        let head_owned = head.clone();
                        let mut new_args: Vec<Ty> = args.into_iter().cloned().collect();
                        let mut changed = false;
                        for (vname, k_ast) in gadt_vks {
                            if let Some(gen_idx) = vars.iter().position(|v| v == &vname) {
                                let k_ty = self.convert_type(&k_ast, &mut vars)?;
                                for a in &mut new_args {
                                    if matches!(a, Ty::Gen(i) if *i == gen_idx as u32) {
                                        *a = Ty::kind_sig(a.clone(), k_ty.clone());
                                        changed = true;
                                    }
                                }
                            }
                        }
                        if changed {
                            result = Ty::apps(head_owned, new_args);
                        }
                    }
                    result
                }
                None => result_head.clone(),
            };
            let mut preds = Vec::new();
            for ctx in &c.context {
                preds.extend(self.convert_context_item(ctx, &mut vars)?);
            }
            let name = format!("{}.{}", self.module, c.name);
            let visible_names = if c.gadt_result.is_some() { super::derive::con_free_vars(c) } else { vars.clone() };
            let visible = visible_names.iter()
                .filter(|name| !c.exist.iter().any(|binder| binder.inferred && binder.name.as_str() == name.as_str()))
                .filter_map(|name| vars.iter().position(|var| var == name).map(|i| i as u32))
                .collect();
            let scheme = Scheme {
                nvars: vars.len() as u32,
                names: vars,
                visible,
                preds,
                ty: Ty::funs(field_tys.clone(), res),
                lifted_vars: Vec::new(),
            };
            per_con.push((name, occs, field_tys, scheme, field_mults));
            let _ = tag;
        }

        for (tag, (name, occs, _, scheme, field_mults)) in per_con.iter().enumerate() {
            let strict = strict_flags(dd, tag);
            self.add_con_with_mults(name, &tycon, tag, scheme.clone(), occs.clone(), dd.newtype, strict, field_mults.clone());
            for (pos, f) in occs.iter().enumerate() {
                let key = format!("{}.{f}", self.module);
                self.env.fields.get_or_insert_default(key).push((name.clone(), pos));
            }
        }

        // Field selectors: one per distinct field name.
        let mut seen: Vec<String> = Vec::new();
        for (_, occs, _, _, _) in &per_con {
            for (pos, f) in occs.iter().enumerate() {
                if seen.contains(f) {
                    continue;
                }
                seen.push(f.clone());
                let sel = format!("{}.{f}", self.module);
                let r = self.fresh_name("rec");
                let b = self.fresh_name("rb");
                let mut alts = Vec::new();
                for (cname, cocc, _, cscheme, _) in per_con.iter() {
                    if let Some(p) = cocc.iter().position(|o| o == f) {
                        // The constructor's context dictionaries come before its fields.
                        let ndicts = cscheme.preds.len();
                        let arity = cocc.len();
                        let vars: Vec<String> = (0..ndicts + arity).map(|_| self.fresh_name("sf")).collect();
                        alts.push(Alt::Con(cname.clone(), vars.clone(), Core::Var(vars[ndicts + p].clone())));
                    }
                }
                alts.push(Alt::Default(Core::Fail(format!("No match in record selector {f}"))));
                let body = if dd.newtype {
                    // A newtype selector is the identity on the erased value.
                    Core::Lam(r.clone(), Box::new(Core::Var(r)))
                } else {
                    Core::Lam(r.clone(), Box::new(Core::Case(Box::new(Core::Var(r)), b, alts)))
                };
                self.out.push(TopBind {
                    name: sel.clone(),
                    body,
                });
                let _ = pos;
                let (ci, field_ty) = per_con
                    .iter()
                    .enumerate()
                    .find_map(|(ci, (_, occs, tys, _, _))| occs.iter().position(|o| o == f).map(|p| (ci, tys[p].clone())))
                    .expect("field occurs in some constructor");
                let owners = per_con.iter().filter(|(_, occs, _, _, _)| occs.contains(f)).count();
                let scheme = if dd.cons[ci].gadt_result.is_some() && owners == 1 {
                    // A field of one GADT constructor is over that constructor's own variables, and
                    // its argument is that constructor's result (dejafu's `wsSetup :: Program (WithSetup x) n a -> ModelConc n x`).
                    let cscheme = &per_con[ci].3;
                    let mut res = &cscheme.ty;
                    for _ in 0..per_con[ci].2.len() {
                        res = match res.as_fun() {
                            Some((_, r)) => r,
                            None => res,
                        };
                    }
                    Scheme {
                        nvars: cscheme.nvars,
                        names: cscheme.names.clone(),
                        visible: (0..cscheme.nvars).collect(),
                        preds: Vec::new(),
                        ty: Ty::fun(res.clone(), field_ty),
                        lifted_vars: Vec::new(),
                    }
                } else {
                    Scheme {
                        nvars: head_tvs.len() as u32,
                        names: head_tvs.clone(),
                        visible: (0..n).collect(),
                        preds: Vec::new(),
                        ty: Ty::fun(result_head.clone(), field_ty),
                        lifted_vars: Vec::new(),
                    }
                };
                self.env.values.insert(sel.clone(), scheme);
                self.vars.insert(
                    sel,
                    self.env.values[&format!("{}.{f}", self.module)].clone(),
                );
            }
        }
        Ok(())
    }

    fn check_default_types(&mut self, types: &[Type], loc: Loc) -> TR<()> {
        let num = if self.env.classes.contains_key("GHC.Internal.Num.Num") { "GHC.Internal.Num.Num" } else { "Base.Num" };
        let string = "GHC.Internal.Data.String.IsString";
        let mut classes = vec![num];
        if self.overloaded_strings {
            classes.push(string);
        }
        classes.retain(|class| self.env.classes.contains_key(*class));

        let mut defaults = Vec::with_capacity(types.len());
        for t in types {
            self.loc = t.loc();
            let mut vars = Vec::new();
            let ty = self.convert_type(t, &mut vars)?;
            if let Some(var) = vars.first() {
                return self.err(format!("Type variable ‘{var}’ is not in scope in this default declaration"));
            }
            let ty = self.normalize(&ty);
            if !self.extended_default_rules && !classes.is_empty() && !classes.iter().any(|class| {
                self.find_instance(&Pred { class: (*class).into(), args: vec![ty.clone()] }).is_some()
            }) {
                self.loc = loc;
                let names: Vec<_> = classes.iter().map(|class| format!("‘{}’", super::types::unqualify(class))).collect();
                return self.err(format!("The default type ‘{}’ is not an instance of {}", self.show(&ty), names.join(" or ")));
            }
            defaults.push(ty);
        }
        self.numeric_defaults = Some(defaults);
        Ok(())
    }

    fn check_superclass_cycles(&self, decls: &[&ClassDecl]) -> TR<()> {
        let keys: Vec<_> = decls.iter().map(|cd| format!("{}.{}", self.module, cd.name)).collect();
        let names: HashMap<_, _> = keys.iter().enumerate().map(|(index, key)| (key.as_str(), index)).collect();
        let mut edges = vec![Vec::new(); decls.len()];
        for (index, name) in keys.iter().enumerate() {
            let Some(info) = self.env.classes.get(name) else { continue };
            for pred in &info.supers {
                if pred.class == super::convert::CONSTRAINT_VAR || self.env.families.contains_key(&pred.class) {
                    let cd = decls[index];
                    let dependency = if pred.class == super::convert::CONSTRAINT_VAR {
                        "a type variable".into()
                    } else {
                        format!("type family ‘{}’", super::types::unqualify(&pred.class))
                    };
                    return Err(TcError {
                        loc: cd.loc,
                        msg: format!(
                            "Potential superclass cycle for ‘{}’ through {dependency}\nEnable UndecidableSuperClasses to permit this constraint.",
                            cd.name
                        ),
                    });
                }
                if let Some(other) = names.get(pred.class.as_str()) {
                    edges[index].push(*other);
                }
            }
        }
        if let Some(group) = cyclic_components(&edges).next() {
            let first = decls[group[0]];
            let classes: Vec<_> = group.iter().map(|&i| format!("‘{}’", decls[i].name)).collect();
            return Err(TcError {
                loc: first.loc,
                msg: format!(
                    "Superclass cycle involving {}\nEnable UndecidableSuperClasses to permit cyclic superclass constraints.",
                    classes.join(", ")
                ),
            });
        }
        Ok(())
    }

    fn class_header(&mut self, cd: &ClassDecl) -> TR<()> {
        self.loc = cd.loc;
        let class_key = format!("{}.{}", self.module, cd.name);
        let class_vars: Vec<String> = cd.tyvars.iter().map(|t| t.name.clone()).collect();
        let nparams = class_vars.len() as u32;
        let mut tvs = class_vars.clone();
        let mut supers = Vec::new();
        // A superclass may be a quantified constraint (`class (forall a. Eq a => Eq (f a)) => Eq1 f`).
        for c in &cd.context {
            supers.extend(self.convert_context_item(c, &mut tvs)?);
        }
        let class_pred = Pred {
            class: class_key.clone(),
            args: (0..nparams).map(Ty::Gen).collect(),
        };

        let class_scope = crate::syntax::ast::TyVarBind::declaration_scope(&cd.tyvars, &cd.erased_kind_variables);
        let class_kind_vars: Vec<String> = class_scope
            .iter()
            .filter(|v| !class_vars.contains(v))
            .cloned()
            .collect();
        let mut methods: Vec<(String, Scheme)> = Vec::new();
        for d in &cd.decls {
            if let Decl::Sig { names, ty, loc } = d {
                self.loc = *loc;
                self.check_signature_scope(ty, &class_scope)?;
                for name in names {
                    let mut mtvs = class_vars.clone();
                    let kind_start = mtvs.len();
                    mtvs.extend(class_kind_vars.iter().cloned());
                    let fixed_count = mtvs.len();
                    let (own_preds, mty) = self.sig_parts(ty, &mut mtvs)?;
                    let mut preds = vec![class_pred.clone()];
                    preds.extend(own_preds);
                    let mut visible: Vec<u32> = (kind_start..fixed_count).map(|i| i as u32).collect();
                    visible.extend(0..nparams);
                    visible.extend(
                        visible_signature_vars(ty, &mtvs, fixed_count)
                            .into_iter()
                            .filter(|&i| i as usize >= fixed_count),
                    );
                    let key = format!("{}.{name}", self.module);
                    methods.push((
                        key,
                        Scheme {
                            nvars: mtvs.len() as u32,
                            visible,
                            names: mtvs,
                            preds,
                            ty: mty,
                            lifted_vars: Vec::new(),
                        },
                    ));
                }
            }
        }

        let dict_con = format!("{}.D:{}", self.module, cd.name);
        let nfields = supers.len() + methods.len();
        let mut defaults = HashMap::new();
        for d in &cd.decls {
            if let Decl::Fun { name, .. } = d {
                defaults.insert(format!("{}.{name}", self.module), format!("{}.$dm{name}", self.module));
            }
        }
        let required = methods.iter()
            .filter(|(key, _)| !defaults.contains_key(key))
            .map(|(key, _)| super::types::unqualify(key));
        let minimal = if let Some((formula, loc)) = &cd.minimal {
            if let Some((name, loc)) = formula.unknown_method(&|occ| {
                occ == "()" || methods.iter().any(|(key, _)| super::types::unqualify(key) == occ)
            }) {
                return Err(TcError {
                    loc,
                    msg: format!("‘{name}’ is not a method of class ‘{}’", cd.name),
                });
            }
            if !self.boot {
                let omitted: Vec<_> = required
                    .filter(|method| formula.is_met(&|name| name != *method))
                    .map(|method| format!("‘{method}’"))
                    .collect();
                if !omitted.is_empty() {
                    self.warnings.push((
                        *loc,
                        format!(
                            "The MINIMAL pragma for ‘{}’ allows omitting methods without defaults\nRequire these methods in each alternative: {}.",
                            cd.name, omitted.join(", ")
                        ),
                        crate::diagnostic::Warning::IncompleteMinimal,
                    ));
                }
            }
            formula.clone()
        } else {
            Minimal::All(required.map(|method| Minimal::Method(method.into(), cd.loc)).collect())
        };
        // The dictionary constructor, and a selector for each method.
        self.env.tycons.insert(
            class_key.clone(),
            TyConInfo {
                arity: nparams as usize,
                cons: vec![dict_con.clone()],
                is_boot_abstract: false,
            },
        );
        for (i, (mkey, scheme)) in methods.iter().enumerate() {
            let d = self.fresh_name("dict");
            let b = self.fresh_name("mb");
            let vars: Vec<String> = (0..nfields).map(|_| self.fresh_name("mf")).collect();
            let field = Core::Var(vars[supers.len() + i].clone());
            self.out.push(TopBind {
                name: mkey.clone(),
                body: Core::Lam(
                    d.clone(),
                    Box::new(Core::Case(
                        Box::new(Core::Var(d)),
                        b,
                        vec![Alt::Con(dict_con.clone(), vars, field)],
                    )),
                ),
            });
            self.env.values.insert(mkey.clone(), scheme.clone());
        }
        let position = |n: &str| class_vars.iter().position(|v| v == n);
        let fundeps: Vec<(Vec<usize>, Vec<usize>)> = cd
            .fundeps
            .iter()
            .map(|(from, to)| {
                (
                    from.iter().filter_map(|n| position(n)).collect(),
                    to.iter().filter_map(|n| position(n)).collect(),
                )
            })
            .collect();
        // Default signatures, each as a scheme over the class parameters.
        let mut default_schemes: HashMap<String, Scheme> = HashMap::new();
        for d in &cd.decls {
            if let Decl::DefaultSig { names, ty, loc } = d {
                self.loc = *loc;
                self.check_signature_scope(ty, &class_scope)?;
                for name in names {
                    let mkey = format!("{}.{name}", self.module);
                    let Some((_, method_scheme)) = methods.iter().find(|(k, _)| *k == mkey) else {
                        return Err(TcError {
                            loc: *loc,
                            msg: format!(
                                "The default type signature for ‘{name}’ lacks an accompanying binding in class ‘{}’",
                                cd.name
                            ),
                        });
                    };
                    let mut mtvs = class_vars.clone();
                    let kind_start = mtvs.len();
                    mtvs.extend(class_kind_vars.iter().cloned());
                    let fixed_count = mtvs.len();
                    let (own_preds, mty) = self.sig_parts(ty, &mut mtvs)?;
                    let mut preds = vec![class_pred.clone()];
                    preds.extend(own_preds);
                    let mut visible: Vec<u32> = (kind_start..fixed_count).map(|i| i as u32).collect();
                    visible.extend(0..nparams);
                    visible.extend(
                        visible_signature_vars(ty, &mtvs, fixed_count)
                            .into_iter()
                            .filter(|&i| i as usize >= fixed_count),
                    );
                    let def_scheme = Scheme {
                        nvars: mtvs.len() as u32,
                        visible,
                        names: mtvs,
                        preds,
                        ty: mty,
                        lifted_vars: Vec::new(),
                    };
                    self.check_default_sig_matches(name, fixed_count as u32, method_scheme, &def_scheme, *loc)?;
                    default_schemes.insert(mkey, def_scheme);
                }
            }
        }
        let info = ClassInfo {
            name: class_key.clone(),
            nparams,
            supers,
            methods,
            defaults,
            default_schemes,
            dict_con,
            fundeps,
            minimal,
        };
        self.add_class_info(info);
        Ok(())
    }

    /// Checks that a `default` signature's body type matches the class method's body type
    /// (modulo alpha-equivalence of method-local quantified variables and type family reduction),
    /// while permitting a different (typically stronger) context on the default signature.
    fn check_default_sig_matches(
        &mut self,
        method_name: &str,
        fixed_count: u32,
        method: &Scheme,
        default: &Scheme,
        loc: Loc,
    ) -> TR<()> {
        let cp = self.metas.checkpoint();
        let class_skols: Vec<Ty> = (0..fixed_count)
            .map(|i| {
                let n = method.names.get(i as usize).map(String::as_str).unwrap_or("a");
                self.metas.fresh_skolem(n)
            })
            .collect();
        let check_dir = |tc: &mut Self, poly: &Scheme, target: &Scheme| -> bool {
            let sub_cp = tc.metas.checkpoint();
            let mut poly_args = class_skols.clone();
            for i in fixed_count..poly.nvars {
                let n = poly.names.get(i as usize).map(String::as_str).unwrap_or("t");
                poly_args.push(tc.metas.fresh_named(tc.level, n));
            }
            let mut target_args = class_skols.clone();
            for i in fixed_count..target.nvars {
                let n = target.names.get(i as usize).map(String::as_str).unwrap_or("t");
                target_args.push(tc.metas.fresh_skolem(n));
            }
            let peel = |tc: &mut Self, mut t: Ty, as_skol: bool| -> Ty {
                loop {
                    t = tc.normalize(&t);
                    match t {
                        Ty::Forall(ids, _, body) => {
                            let vars: Vec<Ty> = if as_skol {
                                tc.metas.skolemise_bound(&ids)
                            } else {
                                tc.metas.instantiate_bound(&ids, tc.level)
                            };
                            t = super::types::subst_bound(&body, &ids, &vars);
                        }
                        Ty::Qual(_, body) => {
                            t = (*body).clone();
                        }
                        _ => return t,
                    }
                }
            };
            let p_ty = subst_gen(&poly.ty, &poly_args);
            let t_ty = subst_gen(&target.ty, &target_args);
            let p_norm = peel(tc, p_ty, false);
            let t_norm = peel(tc, t_ty, true);
            let ok = tc.metas.unify(&p_norm, &t_norm).is_ok();
            tc.metas.rollback(sub_cp);
            ok
        };
        let ok = check_dir(self, method, default) && check_dir(self, default, method);
        self.metas.rollback(cp);
        if !ok {
            return Err(TcError {
                loc,
                msg: format!(
                    "The default type signature for ‘{method_name}’ does not match the method's type\n  Method type:  {}\n  Default type: {}",
                    self.show(&method.ty),
                    self.show(&default.ty),
                ),
            });
        }
        Ok(())
    }

    /// Default method implementations: `$dm<m> = \dict -> \own-dicts -> body`.
    fn class_defaults(&mut self, cd: &ClassDecl) -> TR<()> {
        // GADT refinements made inside the declaration end with it.
        let refinements = self.metas.skol_binds.clone();
        let r = self.with_application_scope(|tc| tc.class_defaults_body(cd));
        self.metas.skol_binds = refinements;
        r
    }

    fn class_defaults_body(&mut self, cd: &ClassDecl) -> TR<()> {
        let class_key = format!("{}.{}", self.module, cd.name);
        let info = self.class(&class_key).cloned().expect("class registered");
        let class_scope = crate::syntax::ast::TyVarBind::declaration_scope(&cd.tyvars, &cd.erased_kind_variables);
        let class_kind_vars: Vec<String> = class_scope
            .iter()
            .filter(|v| !cd.tyvars.iter().any(|tv| &tv.name == *v))
            .cloned()
            .collect();
        for d in &cd.decls {
            if let Decl::Fun { name, clauses, loc } = d {
                if let Err(e) = self.with_recovery_scope(|tc| {
                    tc.loc = *loc;
                    let mkey = format!("{}.{name}", tc.module);
                    let scheme = match info.default_schemes.get(&mkey) {
                        Some(s) => s.clone(),
                        None => info
                            .methods
                            .iter()
                            .find(|(k, _)| *k == mkey)
                            .map(|(_, s)| s.clone())
                            .ok_or_else(|| TcError {
                                loc: *loc,
                                msg: format!("‘{name}’ is not a method of class ‘{}’", cd.name),
                            })?,
                    };
                    let dm = format!("{}.$dm{name}", tc.module);
                    let has_default_signature = info.default_schemes.contains_key(&mkey);
                    let signature = cd.decls.iter().find_map(|decl| match decl {
                        Decl::DefaultSig { names, ty, .. } if has_default_signature && names.contains(name) => Some(ty),
                        Decl::Sig { names, ty, .. } if !has_default_signature && names.contains(name) => Some(ty),
                        _ => None,
                    });
                    // The class parameters, class kind variables, and the chosen signature's explicit binders are in scope.
                    let scoped_binders = info.nparams as usize + class_kind_vars.len() + signature.map_or(0, explicit_binders);
                    let mut kvs = class_kind_vars.clone();
                    let mut vks = Vec::new();
                    if let Some(sig) = signature {
                        super::bind::kind_vars_of(sig, false, &mut kvs);
                        super::bind::sig_var_kinds_of(sig, &mut vks);
                    }
                    if !kvs.is_empty() {
                        tc.sig_kind_vars.insert(dm.clone(), kvs);
                    }
                    if !vks.is_empty() {
                        tc.sig_var_kinds.insert(dm.clone(), vks);
                    }
                    let core = tc.check_method(clauses, &scheme, &dm, *loc, scoped_binders)?;
                    tc.out.push(TopBind { name: dm.clone(), body: core });
                    if let Some(p) = cd.inlines.iter().find(|p| p.name.qual.is_none() && p.name.name == *name) {
                        let marker = crate::rename::inline_marker_name(
                            tc.out.len(),
                            &dm,
                            p.inline,
                            p.activation,
                            Some(clauses[0].value_arity()),
                        );
                        tc.out.push(TopBind {
                            name: format!("{}.{marker}", tc.module),
                            body: Core::Lit(crate::core::Lit::Char('i')),
                        });
                    }
                    Ok(())
                }) {
                    self.record_error(e);
                }
            }
        }
        Ok(())
    }

    /// Checks a method implementation against its full scheme. The class predicate is
    /// the first predicate, so the result takes the class dictionary first.
    fn check_method(
        &mut self, clauses: &[crate::syntax::ast::Clause], scheme: &Scheme, name: &str, loc: Loc, scoped_binders: usize,
    ) -> TR<Core> {
        let binds = self.check_signed(name, clauses, scheme, loc, scoped_binders)?;
        Ok(binds.into_iter().next().expect("one binding").1)
    }

    /// How a foreign result of this type is turned into a Haskell value: a `Bool` tests the raw
    /// answer against zero, a one-field box (CInt, Word8, ...) wraps it, and anything else (Int,
    /// Double, the identity boxes) is the raw value already. Newtypes around the type are followed.
    fn ffi_result_kind(&self, ty: &Ty) -> Option<FfiResult> {
        let mut t = ty.clone();
        for _ in 0..8 {
            let (head, raw_args) = t.split_apps();
            let Ty::Con(name) = head.clone() else { return None };
            let app_args: Vec<Ty> = raw_args.into_iter().cloned().collect();
            if name == "GHC.Types.Bool" {
                return Some(FfiResult::Bool);
            }
            let info = self.env.tycons.get(&name)?;
            if info.cons.len() != 1 {
                return None;
            }
            let dc = self.env.datacons.get(&info.cons[0])?;
            if dc.newtype {
                if dc.scheme.nvars as usize != app_args.len() {
                    return None;
                }
                let field = dc.scheme.ty.as_fun()?.0;
                t = if dc.scheme.nvars == 0 {
                    field.clone()
                } else {
                    super::types::subst_gen(field, &app_args)
                };
                continue;
            }
            if dc.arity != 1 || !dc.scheme.preds.is_empty() || crate::tc::expr::is_boxing_con(&info.cons[0]) {
                return None;
            }
            return Some(FfiResult::Box(info.cons[0].clone()));
        }
        None
    }

    fn ffi_wrap(&mut self, kind: FfiResult, raw: Core) -> Core {
        match kind {
            FfiResult::Box(con) => Core::Con(con, vec![raw]),
            FfiResult::Bool => {
                let b = self.fresh_name("fb");
                Core::Case(
                    Box::new(raw),
                    b,
                    vec![
                        Alt::Lit(crate::core::Lit::Int(0), Core::Con("GHC.Types.False".into(), vec![])),
                        Alt::Default(Core::Con("GHC.Types.True".into(), vec![])),
                    ],
                )
            }
        }
    }

    /// The C class of a foreign argument or result type (see `crate::ccall`): newtypes and one-field
    /// boxes are followed to the primitive type, whose width and signedness give the letter.
    fn ffi_class(&self, ty: &Ty) -> char {
        let mut t = ty.clone();
        for _ in 0..12 {
            let (head, raw_args) = t.split_apps();
            let Ty::Con(name) = head.clone() else { return 'i' };
            let app_args: Vec<Ty> = raw_args.into_iter().cloned().collect();
            let prim = match name.as_str() {
                "GHC.Prim.Int8#" => Some('b'),
                "GHC.Prim.Word8#" => Some('B'),
                "GHC.Prim.Int16#" => Some('h'),
                "GHC.Prim.Word16#" => Some('H'),
                "GHC.Prim.Int32#" => Some('w'),
                "GHC.Prim.Word32#" | "GHC.Prim.Char#" => Some('W'),
                "GHC.Prim.Addr#" => Some('p'),
                "GHC.Prim.Double#" => Some('d'),
                "GHC.Prim.Float#" => Some('f'),
                "Builtin.()" => Some('v'),
                "GHC.Types.Bool" => Some('w'),
                _ => None,
            };
            if let Some(c) = prim {
                return c;
            }
            let Some(info) = self.env.tycons.get(&name) else { return 'i' };
            if info.cons.len() != 1 {
                return 'i';
            }
            let Some(dc) = self.env.datacons.get(&info.cons[0]) else { return 'i' };
            if dc.arity != 1 {
                return 'i';
            }
            match dc.scheme.ty.as_fun() {
                Some((field, _)) => {
                    t = if dc.scheme.nvars != 0 && dc.scheme.nvars as usize == app_args.len() {
                        super::types::subst_gen(field, &app_args)
                    } else {
                        field.clone()
                    };
                }
                None => return 'i',
            }
        }
        'i'
    }

    /// Follows type synonyms and `newtype` wrappers (never regular `data` types) to expose the
    /// underlying representation type for FFI type validation.
    fn ffi_unwrap_newtypes(&self, ty: &Ty) -> Ty {
        let mut t = ty.clone();
        for _ in 0..16 {
            t = self.normalize(&t);
            let (head, raw_args) = t.split_apps();
            let Ty::Con(name) = head.clone() else { return t };
            if Self::is_ffi_io(&name) {
                return t;
            }
            let app_args: Vec<Ty> = raw_args.into_iter().cloned().collect();
            let Some(info) = self.env.tycons.get(&name) else { return t };
            if info.cons.len() != 1 {
                return t;
            }
            let Some(dc) = self.env.datacons.get(&info.cons[0]) else { return t };
            if !dc.newtype || dc.arity != 1 || dc.scheme.nvars as usize != app_args.len() {
                return t;
            }
            let Some((field, _)) = dc.scheme.ty.as_fun() else { return t };
            t = if dc.scheme.nvars == 0 {
                field.clone()
            } else {
                super::types::subst_gen(field, &app_args)
            };
        }
        t
    }

    fn is_ffi_boxed_basic(name: &str) -> bool {
        matches!(
            name,
            "GHC.Types.Char"
                | "GHC.Types.Int"
                | "GHC.Types.Word"
                | "GHC.Types.Float"
                | "GHC.Types.Double"
                | "GHC.Types.Bool"
                | "GHC.Internal.Int.Int8"
                | "GHC.Internal.Int.Int16"
                | "GHC.Internal.Int.Int32"
                | "GHC.Internal.Int.Int64"
                | "GHC.Int.Int8"
                | "GHC.Int.Int16"
                | "GHC.Int.Int32"
                | "GHC.Int.Int64"
                | "GHC.Internal.Word.Word8"
                | "GHC.Internal.Word.Word16"
                | "GHC.Internal.Word.Word32"
                | "GHC.Internal.Word.Word64"
                | "GHC.Word.Word8"
                | "GHC.Word.Word16"
                | "GHC.Word.Word32"
                | "GHC.Word.Word64"
                | "GHC.Internal.Ptr.Ptr"
                | "GHC.Internal.Ptr.FunPtr"
                | "GHC.Ptr.Ptr"
                | "GHC.Ptr.FunPtr"
                | "GHC.Internal.Stable.StablePtr"
                | "GHC.Stable.StablePtr"
                | "Base.Int"
                | "Base.Char"
                | "Base.Double"
                | "Base.Float"
                | "Base.Bool"
        )
    }

    fn is_ffi_unlifted_scalar(name: &str) -> bool {
        matches!(
            name,
            "GHC.Prim.Char#"
                | "GHC.Prim.Int#"
                | "GHC.Prim.Word#"
                | "GHC.Prim.Int8#"
                | "GHC.Prim.Int16#"
                | "GHC.Prim.Int32#"
                | "GHC.Prim.Int64#"
                | "GHC.Prim.Word8#"
                | "GHC.Prim.Word16#"
                | "GHC.Prim.Word32#"
                | "GHC.Prim.Word64#"
                | "GHC.Prim.Float#"
                | "GHC.Prim.Double#"
                | "GHC.Prim.Addr#"
                | "GHC.Prim.StablePtr#"
        )
    }

    fn is_ffi_unlifted_arg_only(name: &str) -> bool {
        matches!(
            name,
            "GHC.Prim.ByteArray#"
                | "GHC.Prim.MutableByteArray#"
                | "GHC.Prim.Array#"
                | "GHC.Prim.MutableArray#"
                | "GHC.Prim.SmallArray#"
                | "GHC.Prim.SmallMutableArray#"
                | "GHC.Prim.ArrayArray#"
                | "GHC.Prim.MutableArrayArray#"
                | "GHC.Prim.MutVar#"
                | "GHC.Prim.MVar#"
                | "GHC.Prim.IOPort#"
                | "GHC.Prim.TVar#"
                | "GHC.Prim.ThreadId#"
                | "GHC.Prim.Weak#"
                | "GHC.Prim.StableName#"
                | "GHC.Prim.State#"
        )
    }

    fn is_ffi_unit(name: &str) -> bool {
        matches!(name, "Builtin.()" | "GHC.Tuple.()" | "GHC.Tuple.Prim.()")
    }

    fn is_ffi_io(name: &str) -> bool {
        matches!(name, "GHC.Types.IO" | "GHC.Internal.Types.IO")
    }

    fn is_ffi_ptr(name: &str) -> bool {
        matches!(name, "GHC.Internal.Ptr.Ptr" | "GHC.Ptr.Ptr")
    }

    fn is_ffi_funptr(name: &str) -> bool {
        matches!(name, "GHC.Internal.Ptr.FunPtr" | "GHC.Ptr.FunPtr")
    }

    fn check_ffi_arg(&self, ty: &Ty, allow_unlifted_heap: bool) -> TR<()> {
        let t = self.ffi_unwrap_newtypes(ty);
        let (head, _) = t.split_apps();
        if let Ty::Con(name) = head {
            if Self::is_ffi_boxed_basic(name) {
                return Ok(());
            }
            if Self::is_ffi_unlifted_scalar(name) || (allow_unlifted_heap && Self::is_ffi_unlifted_arg_only(name)) {
                if self.unlifted_ffi_types {
                    return Ok(());
                }
                return self.err(format!(
                    "Unacceptable argument type in foreign declaration:\n  ‘{}’ cannot be marshalled in a foreign call without UnliftedFFITypes",
                    super::types::unqualify(name)
                ));
            }
            return self.err(format!(
                "Unacceptable argument type in foreign declaration:\n  ‘{}’ cannot be marshalled in a foreign call",
                super::types::unqualify(name)
            ));
        }
        self.err("Unacceptable argument type in foreign declaration")
    }

    fn check_ffi_result_val(&self, ty: &Ty) -> TR<()> {
        let t = self.ffi_unwrap_newtypes(ty);
        let (head, _) = t.split_apps();
        if let Ty::Con(name) = head {
            if Self::is_ffi_unit(name) || Self::is_ffi_boxed_basic(name) {
                return Ok(());
            }
            if Self::is_ffi_unlifted_scalar(name) {
                if self.unlifted_ffi_types {
                    return Ok(());
                }
                return self.err(format!(
                    "Unacceptable result type in foreign declaration:\n  ‘{}’ cannot be marshalled in a foreign call without UnliftedFFITypes",
                    super::types::unqualify(name)
                ));
            }
            return self.err(format!(
                "Unacceptable result type in foreign declaration:\n  ‘{}’ cannot be marshalled in a foreign call",
                super::types::unqualify(name)
            ));
        }
        self.err("Unacceptable result type in foreign declaration")
    }

    fn check_ffi_result(&self, ty: &Ty) -> TR<()> {
        let t = self.ffi_unwrap_newtypes(ty);
        let (head, args) = t.split_apps();
        if let Ty::Con(name) = head {
            if Self::is_ffi_io(name) && args.len() == 1 {
                return self.check_ffi_result_val(args[0]);
            }
            if name.starts_with("Builtin.(#") && self.unlifted_ffi_types {
                return Ok(());
            }
        }
        self.check_ffi_result_val(&t)
    }

    fn check_ffi_fun_type(&self, ty: &Ty, allow_unlifted_heap: bool) -> TR<()> {
        let mut cur = self.ffi_unwrap_newtypes(ty);
        while let Some((a, r)) = cur.as_fun() {
            self.check_ffi_arg(a, allow_unlifted_heap)?;
            cur = self.ffi_unwrap_newtypes(r);
        }
        self.check_ffi_result(&cur)
    }

    fn ffi_types_equiv(&self, a: &Ty, b: &Ty) -> bool {
        let a = self.ffi_unwrap_newtypes(a);
        let b = self.ffi_unwrap_newtypes(b);
        match (&a, &b) {
            (Ty::Con(x), Ty::Con(y)) => x == y,
            (Ty::Gen(x), Ty::Gen(y)) => x == y,
            (Ty::App(f1, a1), Ty::App(f2, a2)) => self.ffi_types_equiv(f1, f2) && self.ffi_types_equiv(a1, a2),
            _ => a == b,
        }
    }

    /// `foreign export ccall "sym" f :: T`: the binding `M.$fexport:<args>><result>:<sym>` (see
    /// `crate::core::foreign_export`) takes the C arguments as the runtime gives a C call's raw
    /// results (boxed here like a foreign import's result) and applies `f` to them, and the state
    /// token for an IO type. The program's link makes the C function `sym` that runs it.
    fn foreign_export(&mut self, key: &str, entity: Option<&str>, ty: &Type) -> TR<()> {
        let loc = self.loc;
        let scheme = self.sig_scheme(ty, &[])?;
        if !scheme.preds.is_empty() {
            return self.err("Unacceptable type in foreign export: constraints are not allowed");
        }
        let Some(var_scheme) = self.lookup_var(key) else {
            return self.err(format!("The foreign export names ‘{}’, which is not defined", super::types::unqualify(key)));
        };
        let metas: Vec<Ty> = (0..scheme.nvars).map(|_| self.meta()).collect();
        let declared = self.normalize(&super::types::subst_gen(&scheme.ty, &metas));
        let (fun, actual) = self.inst_var(key, &var_scheme, loc);
        self.unify_at(&actual, &declared).map_err(|mut err| {
            err.msg.push_str(&format!("\nWhen checking the foreign export of ‘{}’", super::types::unqualify(key)));
            err
        })?;
        self.check_ffi_fun_type(&declared, false)?;
        let mut arg_tys = Vec::new();
        let mut result = declared.clone();
        while let Some((a, r)) = result.as_fun() {
            arg_tys.push(a.clone());
            result = self.normalize(r);
        }
        let io = matches!(result.split_apps().0, Ty::Con(c) if c == "GHC.Types.IO");
        let value_ty = if io { result.split_apps().1.first().map(|t| (*t).clone()) } else { Some(result.clone()) };
        let args: String = arg_tys.iter().map(|a| self.ffi_class(a)).collect();
        let ret = value_ty.as_ref().map(|v| self.ffi_class(v)).unwrap_or('v');
        let symbol = entity
            .and_then(|e| e.split_whitespace().filter(|w| !w.ends_with(".h") && *w != "static").last())
            .map(str::to_string)
            .unwrap_or_else(|| super::types::unqualify(key).to_string());
        if !symbol.chars().all(|c| c.is_ascii_alphanumeric() || c == '_') || symbol.starts_with(|c: char| c.is_ascii_digit()) {
            return self.err(format!("The foreign export ‘{symbol}’ is not a C identifier"));
        }
        let params: Vec<String> = (0..arg_tys.len()).map(|_| self.fresh_name("fx")).collect();
        let mut call = fun;
        for (p, a) in params.iter().zip(&arg_tys) {
            let arg = match self.ffi_result_kind(a) {
                Some(kind) => self.ffi_wrap(kind, Core::Var(p.clone())),
                None => Core::Var(p.clone()),
            };
            call = Core::App(Box::new(call), Box::new(arg));
        }
        let mut lams = params;
        if io {
            let s = self.fresh_name("fs");
            call = Core::App(Box::new(call), Box::new(Core::Var(s.clone())));
            lams.push(s);
        }
        for p in lams.iter().rev() {
            call = Core::Lam(p.clone(), Box::new(call));
        }
        let io_mark = if io { "!" } else { "" };
        let name = format!("{}.{}{args}>{ret}{io_mark}:{symbol}", self.module, crate::core::FOREIGN_EXPORT_PREFIX);
        self.out.push(TopBind { name, body: call });
        Ok(())
    }

    fn foreign_import(&mut self, name: &str, entity: Option<&str>, ty: &Type, is_prim: bool) -> TR<()> {
        let scheme = self.sig_scheme(ty, &[])?;
        let body = scheme.ty.clone();
        let key = format!("{}.{name}", self.module);
        // The C entity: an optional `static`, an optional header (`HsBase.h`), then the symbol.
        let capi = entity.is_some_and(|e| e.split_whitespace().any(|w| w == "%capi"));
        // A safe call is marked with a leading `!`: the runtime lets other threads run during it.
        let safe = !entity.is_some_and(|e| e.split_whitespace().any(|w| w == "%unsafe"));
        let interruptible = entity.is_some_and(|e| e.split_whitespace().any(|w| w == "%interruptible"));
        let header = entity
            .and_then(|e| e.split_whitespace().find(|w| w.ends_with(".h")).map(str::to_string))
            .unwrap_or_default();
        // Only capi recognizes the marker before a symbol. A bare `value` can be
        // the symbol itself.
        let value = capi && entity.is_some_and(|e| {
            let mut words = e.split_whitespace().rev();
            words.next().is_some_and(|symbol| !symbol.starts_with('&')) && words.next() == Some("value")
        });
        if value && (!scheme.preds.is_empty() || self.normalize(&body).as_fun().is_some()) {
            self.loc = ty.loc();
            return self.err(format!(
                "The C value import ‘{name}’ cannot have a function type\nRemove ‘value’ to import a function, or declare the type of the C value."
            ));
        }
        let prim = entity
            .and_then(|e| {
                e.split_whitespace()
                    .filter(|w| *w != "static" && *w != "%capi" && *w != "%unsafe" && *w != "%interruptible" && !w.ends_with(".h"))
                    .last()
                    .map(str::to_string)
            })
            .unwrap_or_else(|| name.to_string());
        let arity = count_args(&body);
        // An IO result is a function of the state token, which the primitive takes last and
        // answers with the (# state, result #) pair, like the other IO primitives.
        let mut result = body.clone();
        for _ in 0..arity {
            if let Some((_, r)) = result.as_fun() {
                result = r.clone();
            }
        }
        let io = matches!(result.split_apps().0, Ty::Con(c) if c == "GHC.Types.IO");
        // Safe Haskell FFI check: only IO-returning imports, `&addr :: Ptr/FunPtr`, and
        // `wrapper` with an IO callback are allowed in Safe mode (and keep Safe Inference safe).
        let norm_body = self.normalize(&body);
        let mut norm_result = norm_body.clone();
        while let Some((_, r)) = norm_result.as_fun() {
            norm_result = self.normalize(r);
        }
        let norm_io = matches!(norm_result.split_apps().0, Ty::Con(c) if c == "GHC.Types.IO");
        let is_wrapper = entity.is_some_and(|e| {
            e.split_whitespace().filter(|w| !w.starts_with('%')).eq(["wrapper"])
        });
        let ffi_safe = if is_prim {
            false
        } else if prim.starts_with('&') {
            matches!(norm_body.split_apps().0, Ty::Con(c) if c == "GHC.Internal.Ptr.Ptr" || c == "GHC.Internal.Ptr.FunPtr")
        } else if is_wrapper {
            if !norm_io {
                false
            } else if let Some((cb, _)) = norm_body.as_fun() {
                let mut cb_res = self.normalize(cb);
                while let Some((_, r)) = cb_res.as_fun() {
                    cb_res = self.normalize(r);
                }
                matches!(cb_res.split_apps().0, Ty::Con(c) if c == "GHC.Types.IO")
            } else {
                false
            }
        } else {
            norm_io
        };
        if !ffi_safe {
            match self.safe_mode {
                crate::syntax::extensions::SafeMode::Safe => {
                    self.loc = ty.loc();
                    return self.err(
                        "Unacceptable result type in foreign declaration\nSafe Haskell is on, all FFI imports must be in the IO monad."
                    );
                }
                crate::syntax::extensions::SafeMode::None => {
                    self.inferred_unsafe = true;
                }
                crate::syntax::extensions::SafeMode::Trustworthy
                | crate::syntax::extensions::SafeMode::Unsafe => {}
            }
        }
        let is_dynamic = entity.is_some_and(|e| {
            e.split_whitespace().filter(|w| !w.starts_with('%')).eq(["dynamic"])
        });
        if !is_prim {
            self.loc = ty.loc();
            if !scheme.preds.is_empty() {
                return self.err("Unacceptable type in foreign declaration: constraints are not allowed");
            }
            if prim.starts_with('&') {
                let unwrapped = self.ffi_unwrap_newtypes(&body);
                let ok = unwrapped.as_fun().is_none()
                    && matches!(unwrapped.split_apps().0, Ty::Con(c) if Self::is_ffi_ptr(c) || Self::is_ffi_funptr(c) || (self.unlifted_ffi_types && c == "GHC.Prim.Addr#"));
                if !ok {
                    return self.err("Unacceptable type in foreign declaration: address import must have type Ptr a or FunPtr a");
                }
            } else if is_wrapper {
                let unwrapped = self.ffi_unwrap_newtypes(&body);
                let Some((cb_ty, res_ty)) = unwrapped.as_fun() else {
                    return self.err("Unacceptable type in foreign declaration: wrapper import must have type (ft -> IO (FunPtr ft))");
                };
                let res_u = self.ffi_unwrap_newtypes(res_ty);
                let (res_head, res_args) = res_u.split_apps();
                let Some(inner) = (matches!(res_head, Ty::Con(c) if Self::is_ffi_io(c)) && res_args.len() == 1).then(|| res_args[0]) else {
                    return self.err("Unacceptable type in foreign declaration: wrapper import must return IO (FunPtr ft)");
                };
                let inner_u = self.ffi_unwrap_newtypes(inner);
                let (fp_head, fp_args) = inner_u.split_apps();
                let Some(fp_ty) = (matches!(fp_head, Ty::Con(c) if Self::is_ffi_funptr(c)) && fp_args.len() == 1).then(|| fp_args[0]) else {
                    return self.err("Unacceptable type in foreign declaration: wrapper import must return IO (FunPtr ft)");
                };
                if !self.ffi_types_equiv(cb_ty, fp_ty) {
                    return self.err("Unacceptable type in foreign declaration: wrapper callback type does not match FunPtr target");
                }
                self.check_ffi_fun_type(cb_ty, false)?;
            } else if is_dynamic {
                let unwrapped = self.ffi_unwrap_newtypes(&body);
                let Some((arg0, rest)) = unwrapped.as_fun() else {
                    return self.err("Unacceptable type in foreign declaration: dynamic import must have type (FunPtr ft -> ft)");
                };
                let arg0_u = self.ffi_unwrap_newtypes(arg0);
                let (fp_head, fp_args) = arg0_u.split_apps();
                let Some(fp_ty) = (matches!(fp_head, Ty::Con(c) if Self::is_ffi_funptr(c)) && fp_args.len() == 1).then(|| fp_args[0]) else {
                    return self.err("Unacceptable type in foreign declaration: dynamic import first argument must be a FunPtr");
                };
                if !self.ffi_types_equiv(fp_ty, rest) {
                    return self.err("Unacceptable type in foreign declaration: dynamic import FunPtr target does not match result function type");
                }
                self.check_ffi_fun_type(fp_ty, false)?;
            } else {
                self.check_ffi_fun_type(&body, true)?;
            }
        } else if !self.module.starts_with("GHC.") && self.module != "Builtin" && self.module != "Base" {
            self.loc = ty.loc();
            if !self.ghc_foreign_import_prim {
                return self.err("The ‘prim’ calling convention requires GHCForeignImportPrim");
            }
            if !scheme.preds.is_empty() {
                return self.err("Unacceptable type in foreign declaration: constraints are not allowed");
            }
            let is_unlifted_prim_ty = |t: &Ty| -> bool {
                let u = self.ffi_unwrap_newtypes(t);
                let (head, _) = u.split_apps();
                matches!(
                    head,
                    Ty::Con(n) if Self::is_ffi_unlifted_scalar(n)
                        || Self::is_ffi_unlifted_arg_only(n)
                        || n.starts_with("Builtin.(#")
                        || n.ends_with('#')
                )
            };
            let mut cur = self.ffi_unwrap_newtypes(&body);
            while let Some((a, r)) = cur.as_fun() {
                if !is_unlifted_prim_ty(a) {
                    return self.err(format!(
                        "Unacceptable argument type in foreign import prim:\n  ‘{}’ is not an unlifted type",
                        self.show(a)
                    ));
                }
                cur = self.ffi_unwrap_newtypes(r);
            }
            if !is_unlifted_prim_ty(&cur) {
                return self.err(format!(
                    "Unacceptable result type in foreign import prim:\n  ‘{}’ is not an unlifted type",
                    self.show(&cur)
                ));
            }
        }
        let total = arity + usize::from(io);
        let params: Vec<String> = (0..total).map(|_| self.fresh_name("fa")).collect();
        let mut args: Vec<Core> = params.iter().map(|p| Core::Var(p.clone())).collect();
        // The primitive answers with the raw machine value; a boxed result type (CInt, Word8,
        // ...) wraps it in its one-field constructor, inside the IO pair when there is one.
        let value_ty = if io {
            result.split_apps().1.first().map(|t| (*t).clone())
        } else {
            Some(result.clone())
        };
        // A C result is raw: a Bool, or a box around one, is made here. A runtime primitive
        // already answers with Haskell values.
        let boxed = if is_prim { None } else { value_ty.clone().and_then(|t| self.ffi_result_kind(&t)) };
        // A C call carries its signature, for the runtimes' generic call (`crate::ccall`).
        let prim = if is_prim {
            prim
        } else if is_wrapper {
            let cb_ty = norm_body
                .as_fun()
                .map(|(cb, _)| self.normalize(cb))
                .unwrap_or_else(|| Ty::con("Builtin.()"));
            let mut cb_arg_tys = Vec::new();
            let mut cb_cur = cb_ty;
            while let Some((a, r)) = cb_cur.as_fun() {
                cb_arg_tys.push(a.clone());
                cb_cur = self.normalize(r);
            }
            let cb_io = matches!(cb_cur.split_apps().0, Ty::Con(c) if c == "GHC.Types.IO");
            let cb_val_ty = if cb_io {
                cb_cur.split_apps().1.first().map(|t| (*t).clone())
            } else {
                Some(cb_cur.clone())
            };
            let cb_args_sig: String = cb_arg_tys.iter().map(|a| self.ffi_class(a)).collect();
            let cb_ret_sig = cb_val_ty.as_ref().map(|v| self.ffi_class(v)).unwrap_or('v');
            if !args.is_empty() {
                let cb_params: Vec<String> = (0..cb_arg_tys.len()).map(|_| self.fresh_name("wx")).collect();
                let mut cb_call = args[0].clone();
                for (p, a) in cb_params.iter().zip(&cb_arg_tys) {
                    let arg = match self.ffi_result_kind(a) {
                        Some(kind) => self.ffi_wrap(kind, Core::Var(p.clone())),
                        None => Core::Var(p.clone()),
                    };
                    cb_call = Core::App(Box::new(cb_call), Box::new(arg));
                }
                let mut cb_lams = cb_params;
                if cb_io {
                    let s = self.fresh_name("ws");
                    cb_call = Core::App(Box::new(cb_call), Box::new(Core::Var(s.clone())));
                    cb_lams.push(s);
                }
                for p in cb_lams.iter().rev() {
                    cb_call = Core::Lam(p.clone(), Box::new(cb_call));
                }
                args[0] = cb_call;
            }
            let io_flag = if cb_io { "1" } else { "0" };
            format!("ccall:{cb_args_sig}>{cb_ret_sig}:wrapper:{io_flag}")
        } else {
            let mut arg_tys = Vec::new();
            let mut t = body.clone();
            for _ in 0..arity {
                if let Some((a, r)) = t.as_fun() {
                    arg_tys.push(a.clone());
                    t = r.clone();
                }
            }
            let args: String = arg_tys
                .iter()
                .map(|a| match self.ffi_class(a) {
                    c @ ('d' | 'f') => c,
                    _ => 'i',
                })
                .collect();
            let ret = value_ty.as_ref().map(|v| self.ffi_class(v)).unwrap_or('v');
            let mark = if !safe || value || prim.starts_with('&') {
                ""
            } else if interruptible {
                "!!"
            } else {
                "!"
            };
            if capi {
                // The arguments keep their C classes (pointers apart), for the C wrapper.
                let full: String = arg_tys.iter().map(|a| self.ffi_class(a)).collect();
                format!("{mark}capi:{full}>{ret}:{prim}:{header}:{}", if value { "value" } else { "" })
            } else {
                format!("{mark}ccall:{args}>{ret}:{prim}")
            }
        };
        // The runtime answers a C call with the (# state, value #) pair; a pure call takes the value.
        let call = Core::Prim(prim, args);
        let call = if !io && !is_prim {
            let (s, v, r) = (self.fresh_name("fs"), self.fresh_name("fv"), self.fresh_name("fr"));
            Core::Case(
                Box::new(call),
                r,
                vec![Alt::Con("Builtin.(,)".into(), vec![s, v.clone()], Core::Var(v))],
            )
        } else {
            call
        };
        let call = match (io, boxed) {
            (_, None) => call,
            (false, Some(kind)) => self.ffi_wrap(kind, call),
            (true, Some(kind)) => {
                let (s, v, r) = (self.fresh_name("fs"), self.fresh_name("fv"), self.fresh_name("fr"));
                let inner = self.ffi_wrap(kind, Core::Var(v.clone()));
                Core::Case(
                    Box::new(call),
                    r,
                    vec![Alt::Con(
                        "Builtin.(,)".into(),
                        vec![s.clone(), v],
                        Core::Con("Builtin.(,)".into(), vec![Core::Var(s), inner]),
                    )],
                )
            }
        };
        let mut core = call;
        for p in params.iter().rev() {
            core = Core::Lam(p.clone(), Box::new(core));
        }
        self.out.push(TopBind { name: key.clone(), body: core });
        self.env.values.insert(key.clone(), scheme.clone());
        self.vars.insert(key, scheme);
        Ok(())
    }

    /// The kinds an instance fixes for its variables, by name (see `instance_var_kinds`), for its
    /// associated type equations. Empty when the head or context cannot be read yet.
    fn assoc_var_kinds(&mut self, id: &InstDecl) -> HashMap<String, String> {
        let mut out = HashMap::new();
        let Some((Type::Con(q, _), args)) = instance_head_parts(&id.head) else { return out };
        // The class may be declared later in the module: its kinds are then not used, the
        // context's still are.
        let class = global_tycon_name(q);
        let loc = self.loc;
        let mut tvs: Vec<String> = id.binders.iter().map(|b| b.name.clone()).collect();
        let mut head = Vec::new();
        for a in &args {
            let Ok(t) = self.convert_type(a, &mut tvs) else { self.loc = loc; return out };
            head.push(t);
        }
        let mut ctx = Vec::new();
        for c in &id.context {
            let Ok(ps) = self.convert_context_item(c, &mut tvs) else { self.loc = loc; return out };
            ctx.extend(ps);
        }
        let kinds = self.instance_var_kinds(&class, &head, &ctx, tvs.len(), &args, &id.binders, &tvs);
        for (v, k) in tvs.iter().zip(kinds) {
            if let Some(k) = k {
                out.insert(v.clone(), k);
            }
        }
        self.loc = loc;
        out
    }

    /// Registers an instance: its context, head and dictionary name.
    fn instance_header(&mut self, id: &InstDecl, declared: &mut HashMap<String, Option<Loc>>) -> TR<Option<String>> {
        self.loc = id.loc;
        let (class_name, args) = instance_head_parts(&id.head).ok_or_else(|| TcError {
            loc: id.loc,
            msg: "Malformed instance head".into(),
        })?;
        let class = match class_name {
            Type::Con(q, _) => global_tycon_name(q),
            _ => return self.err("Malformed instance head"),
        };
        let derived = super::derive::is_derived(id);
        let Some(info) = self.env.classes.get(&class) else {
            if derived {
                // A derived instance of a class this library does not provide.
                return Ok(None);
            }
            return self.err(format!("‘{}’ is not a class", super::types::unqualify(&class)));
        };
        if args.len() != info.nparams as usize {
            return self.err(format!(
                "Instance of ‘{}’ expects {} class parameters, but the head supplies {}",
                super::types::unqualify(&class), info.nparams, args.len()
            ));
        }
        let mut tvs: Vec<_> = id.binders.iter().map(|binder| binder.name.clone()).collect();
        let mut head = Vec::new();
        for a in &args {
            if !derived && !self.type_synonym_instances {
                let mut head = *a;
                loop {
                    match head {
                        Type::App(f, _) | Type::Sig(f, _) => head = f,
                        _ => break,
                    }
                }
                if let Type::Con(q, loc) = head {
                    if self.env.synonyms.contains_key(&global_tycon_name(q)) {
                        return Err(TcError {
                            loc: *loc,
                            msg: format!(
                                "Type synonym ‘{}’ is not allowed in this instance head\nEnable TypeSynonymInstances to permit it.",
                                q.name
                            ),
                        });
                    }
                }
            }
            // A head may name a data family instance: it is the representation type then.
            let converted = self.convert_type(a, &mut tvs)?;
            if !derived {
                if let Some(tf) = self.first_type_synonym_family(&converted) {
                    return Err(TcError {
                        loc: a.loc(),
                        msg: format!(
                            "Illegal type synonym family application ‘{}’ in instance",
                            super::types::unqualify(&tf)
                        ),
                    });
                }
            }
            let normalized = self.normalize(&converted);
            if contains_polytype(&normalized) {
                return Err(TcError {
                    loc: a.loc(),
                    msg: format!(
                        "A polymorphic type is not allowed in the head of an instance of ‘{}’",
                        super::types::unqualify(&class)
                    ),
                });
            }
            if !derived && !self.flexible_instances && !standard_instance_argument(&normalized) {
                return Err(TcError {
                    loc: a.loc(),
                    msg: format!(
                        "Illegal instance type ‘{}’\nUse a type constructor applied to distinct type variables, or enable FlexibleInstances.",
                        self.show(&normalized)
                    ),
                });
            }
            head.push(normalized);
        }
        let mut ctx = Vec::new();
        // An instance's context may hold quantified constraints (`(forall a. Show a => Show (m a))
        // => Show (T m)`): they are wanted where the instance is used and given in its methods.
        for c in &id.context {
            ctx.extend(self.convert_context_item(c, &mut tvs)?);
        }
        // A module can be registered twice (first as a boot file, then for real): the same instance
        // keeps its dictionary name, so that what was compiled against the first still refers to it.
        let (var_kinds, var_reps) =
            self.instance_var_kinds_and_reps(&class, &head, &ctx, tvs.len(), &args, &id.binders, &tvs);
        let kinds = self.head_arg_kinds(&class, &args, &head, &var_reps);
        // Unboxed tuples share the internal representation of boxed tuples. Their
        // erased types do not establish that two source instance heads are equal.
        let earlier = if id.unboxed_head {
            None
        } else {
            self.check_duplicate_instance(&class, &head, &kinds, &var_kinds, declared)?;
            let earlier = self.prior_instance(&class, &head, &kinds, &var_kinds, &ctx, declared);
            let replacing_dict = earlier.map(|i| self.env.instances[i].dict.clone());
            self.check_fundep_consistency(
                &class,
                &head,
                tvs.len() as u32,
                &kinds,
                &var_kinds,
                replacing_dict.as_deref(),
            )?;
            self.check_fundep_coverage(&class, &head, &ctx, &args, &id.binders, &tvs)?;
            earlier
        };
        let dict = match earlier {
            Some(i) => self.env.instances.remove(i).dict,
            None => {
                // The boot interface may reserve a name for a later instance (two
                // representation-indexed heads can have the same readable prefix).
                loop {
                    self.dict_counter += 1;
                    let name = format!("{}.$f{}{}_{}", self.module, super::types::unqualify(&class),
                        head.iter().map(head_name).collect::<String>(), self.dict_counter);
                    if !self.env.instances.has_dict(&name) { break name; }
                }
            }
        };
        declared.insert(dict.clone(), if id.unboxed_head { None } else { Some(id.loc) });
        let overlap = if id.unboxed_head {
            // Unboxed tuples erase to boxed tuples in the type checker; mark
            // unboxed-head instances incoherent so they do not conflict with
            // boxed tuple instances during boxed constraint solving.
            OverlapMode::Incoherent
        } else {
            match id.overlap.as_deref() {
                Some("OVERLAPPABLE") => OverlapMode::Overlappable,
                Some("OVERLAPPING") => OverlapMode::Overlapping,
                Some("OVERLAPS") => OverlapMode::Overlaps,
                Some("INCOHERENT") => OverlapMode::Incoherent,
                _ if self.incoherent_instances => OverlapMode::Incoherent,
                _ if self.overlapping_instances => OverlapMode::Overlaps,
                _ => OverlapMode::None,
            }
        };
        let is_orphan = InstInfo::compute_is_orphan(&dict, &class, &head, &kinds, Some(&self.env.families));
        if !derived && is_orphan {
            self.warnings.push((
                id.loc,
                format!("Orphan instance: instance {}", super::types::unqualify(&class)),
                crate::diagnostic::Warning::Orphans,
            ));
        }
        self.env.instances.push(InstInfo {
            class,
            nvars: tvs.len() as u32,
            ctx,
            head,
            dict: dict.clone(),
            kinds,
            var_kinds,
            is_safe_compiled: self.safe_mode == crate::syntax::extensions::SafeMode::Safe,
            overlap,
            is_orphan,
        });
        Ok(Some(dict))
    }

    /// The contexts of the instances derived in `deriving` clauses, as GHC infers them: the class
    /// at each field's type, reduced through the instances to constraints on type variables
    /// (`deriving Eq` of a newtype of `[Range v]` needs what `Eq (Range v)` needs; `deriving Show`
    /// of a type with an `FL p wX wY` field reduces `Show (FL p wX wY)` to `Show2 p`).
    ///
    /// Derived instances in a module may refer to each other recursively, so we compute the least
    /// fixpoint starting from empty contexts (with fallback to the initial `field_context` guess if
    /// an instance cannot be reduced), and recompute `var_kinds` from the final inferred context.
    fn reduce_derived_contexts(&mut self, insts: &[(usize, DataDecl, bool)]) {
        #[derive(Clone, Copy, PartialEq, Eq)]
        enum Mode {
            Anyclass,
            Value,
            Ctor,
            Skip,
        }
        let mut modes: Vec<Mode> = Vec::with_capacity(insts.len());
        let mut fallbacks: Vec<(Vec<Pred>, Vec<Option<String>>)> = Vec::with_capacity(insts.len());
        let mut failed: Vec<bool> = vec![false; insts.len()];

        for (idx, _dd, anyclass) in insts {
            let inst = &self.env.instances[*idx];
            let short = super::types::unqualify(&inst.class);
            let mode = if *anyclass {
                Mode::Anyclass
            } else if matches!(short, "Eq" | "Ord" | "Show" | "Read" | "Data" | "Bounded" | "Ix" | "Lift")
                && inst.head.len() == 1
            {
                Mode::Value
            } else if matches!(short, "Functor" | "Foldable" | "Traversable") && inst.head.len() == 1 {
                Mode::Ctor
            } else {
                Mode::Skip
            };
            modes.push(mode);
            fallbacks.push((inst.ctx.clone(), inst.var_kinds.clone()));
        }

        // Start all reducible derived instances from bottom (empty context, head-only var_kinds)
        // so mutually recursive types converge to the minimal fixpoint and poly-kinded phantom
        // parameters are not wrongly pinned to `Type` by the initial guessed context.
        for ((idx, _, _), &mode) in insts.iter().zip(&modes) {
            if mode != Mode::Skip {
                let inst = self.env.instances[*idx].clone();
                let vk = self.instance_var_kinds(&inst.class, &inst.head, &[], inst.nvars as usize, &[], &[], &[]);
                self.env.instances.set_context_and_var_kinds(*idx, Vec::new(), vk);
            }
        }

        for _round in 0..16 {
            let mut changed = false;
            for (pos, (idx, dd, _)) in insts.iter().enumerate() {
                if failed[pos] || modes[pos] == Mode::Skip {
                    continue;
                }
                let inst = self.env.instances[*idx].clone();
                let ctx = match modes[pos] {
                    Mode::Anyclass => self.anyclass_context(&inst),
                    Mode::Value => self.derived_context(&inst, dd),
                    Mode::Ctor => self
                        .derived_ctor_context(&inst, dd)
                        .or_else(|| self.reduce_derived_preds_from(&inst, &fallbacks[pos].0)),
                    Mode::Skip => None,
                };
                match ctx {
                    Some(ctx) => {
                        if ctx != inst.ctx {
                            self.env.instances.set_context(*idx, ctx);
                            changed = true;
                        }
                    }
                    None => {
                        failed[pos] = true;
                        let (fb_ctx, fb_vk) = fallbacks[pos].clone();
                        if fb_ctx != inst.ctx {
                            changed = true;
                        }
                        self.env.instances.set_context_and_var_kinds(*idx, fb_ctx, fb_vk);
                    }
                }
            }
            if !changed {
                break;
            }
        }

        // Recompute `var_kinds` from the final inferred context.
        for (pos, (idx, _, _)) in insts.iter().enumerate() {
            if failed[pos] || modes[pos] == Mode::Skip {
                continue;
            }
            let inst = self.env.instances[*idx].clone();
            let var_kinds = self.instance_var_kinds(
                &inst.class,
                &inst.head,
                &inst.ctx,
                inst.nvars as usize,
                &[],
                &[],
                &[],
            );
            self.env.instances.set_context_and_var_kinds(*idx, inst.ctx, var_kinds);
        }
    }

    /// The context GHC infers for a DeriveAnyClass instance: the class's superclasses and the
    /// extra constraints of its default signatures (if any), at the instance head, reduced to
    /// constraints on the type's variables (`NFData1 (Validation e)` needs `NFData e`, and a
    /// class with no superclasses or default signatures derives an empty context `()`).
    fn anyclass_context(&mut self, inst: &InstInfo) -> Option<Vec<Pred>> {
        let info = self.env.classes.get(&inst.class)?.clone();
        let np = info.nparams as usize;
        if inst.head.len() != np {
            return None;
        }
        fn gens_below(t: &Ty, n: usize) -> bool {
            match t {
                Ty::Gen(i) => (*i as usize) < n,
                Ty::App(f, a) => gens_below(f, n) && gens_below(a, n),
                Ty::Qual(..) | Ty::Forall(..) | Ty::ForallVis(..) => false,
                _ => true,
            }
        }
        let mut methods: Vec<&String> = info.default_schemes.keys().collect();
        methods.sort();
        let mut wanted: Vec<Pred> = Vec::new();
        for p in &info.supers {
            let p = super::types::subst_gen_pred(p, &inst.head);
            if p.class != super::solve::QUANTIFIED_CLASS {
                wanted.push(p);
                continue;
            }
            // A quantified superclass (`forall a. NFData a => NFData (f a)`): its head, with the
            // bound variables as fresh ones, needs what its context gives plus what the type needs.
            let Some(Ty::Forall(ids, ctx, head)) = p.args.first() else { return None };
            let fresh: Vec<Ty> = (0..ids.len()).map(|k| Ty::Gen(inst.nvars + k as u32)).collect();
            let head = self.normalize(&super::types::subst_bound(head, ids, &fresh));
            let (Ty::Con(class), args) = head.split_apps() else { return None };
            let args: Vec<Ty> = args.into_iter().cloned().collect();
            let class = class.clone();
            let ctx: Vec<Pred> = ctx.iter().map(|c| self.normalize_pred(&super::types::subst_bound_pred(c, ids, &fresh))).collect();
            let need = self.reduce_wanted_context(inst, vec![Pred { class, args }])?;
            for n in need {
                if ctx.contains(&n) {
                    continue;
                }
                if n.args.iter().any(|t| !gens_below(t, inst.nvars as usize)) {
                    return None;
                }
                wanted.push(n);
            }
        }
        // A default signature's constraints, with the method's own variables as fresh ones
        // (`(Generic a, GWalk m (Rep a), Monad m)`): what they need of the type's variables. A
        // constraint left on the method's own variables is one the method itself asks for.
        for m in methods {
            let scheme = &info.default_schemes[m];
            let fresh = (np..scheme.nvars as usize).map(|k| Ty::Gen(inst.nvars + (k - np) as u32));
            let args: Vec<Ty> = inst.head.iter().cloned().chain(fresh).collect();
            let own: Vec<Pred> = scheme.preds.iter().skip(1).map(|p| self.normalize_pred(&super::types::subst_gen_pred(p, &args))).collect();
            if own.iter().any(|p| p.class == super::solve::QUANTIFIED_CLASS || !p.args.iter().all(|t| gens_below(t, usize::MAX))) {
                return None;
            }
            for n in self.reduce_wanted_context(inst, own.clone())? {
                if n.args.iter().all(|t| gens_below(t, inst.nvars as usize)) {
                    wanted.push(n);
                } else if !own.contains(&n) {
                    return None;
                }
            }
        }
        let wanted = wanted.iter().map(|p| self.normalize_pred(p)).collect();
        self.reduce_wanted_context(inst, wanted)
    }

    fn normalize_pred(&mut self, p: &Pred) -> Pred {
        Pred { class: p.class.clone(), args: p.args.iter().map(|t| self.normalize(t)).collect() }
    }

    fn ty_mentions_gen(ty: &Ty, target: u32) -> bool {
        match ty.strip_kind_sig() {
            Ty::Gen(i) => *i == target,
            Ty::App(f, a) => Self::ty_mentions_gen(f, target) || Self::ty_mentions_gen(a, target),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                Self::ty_mentions_gen(b, target)
                    || ps.iter().any(|p| p.args.iter().any(|a| Self::ty_mentions_gen(a, target)))
            }
            Ty::ForallVis(_, b) => Self::ty_mentions_gen(b, target),
            _ => false,
        }
    }

    fn ty_gens_below(ty: &Ty, n: u32) -> bool {
        match ty.strip_kind_sig() {
            Ty::Gen(i) => *i < n,
            Ty::App(f, a) => Self::ty_gens_below(f, n) && Self::ty_gens_below(a, n),
            Ty::Bound(_) | Ty::Meta(_) | Ty::Qual(..) | Ty::Forall(..) | Ty::ForallVis(..) => false,
            _ => true,
        }
    }

    /// Unboxed primitive field types handled directly by stock `Eq`/`Ord`/`Show` without a
    /// typeclass instance on the unboxed type itself.
    fn is_unboxed_prim_handled(short_class: &str, ty: &Ty) -> bool {
        let Ty::Con(c) = ty.strip_kind_sig() else {
            return false;
        };
        match short_class {
            "Eq" | "Ord" => matches!(
                c.as_str(),
                "GHC.Prim.Int#"
                    | "GHC.Prim.Int8#"
                    | "GHC.Prim.Int16#"
                    | "GHC.Prim.Int32#"
                    | "GHC.Prim.Int64#"
                    | "GHC.Prim.Word#"
                    | "GHC.Prim.Word8#"
                    | "GHC.Prim.Word16#"
                    | "GHC.Prim.Word32#"
                    | "GHC.Prim.Word64#"
                    | "GHC.Prim.Char#"
                    | "GHC.Prim.Addr#"
                    | "GHC.Prim.Double#"
                    | "GHC.Prim.Float#"
            ),
            "Show" => matches!(
                c.as_str(),
                "GHC.Prim.Int#"
                    | "GHC.Prim.Word#"
                    | "GHC.Prim.Char#"
                    | "GHC.Prim.Double#"
                    | "GHC.Prim.Float#"
            ),
            _ => false,
        }
    }

    /// Maps a constructor's field types and context predicates into the derived instance's
    /// `Ty::Gen` numbering: `0..head_arity` are the datatype's parameters (in header order),
    /// and any existential variables get indices `>= head_arity`.
    ///
    /// For constructor classes (`drop_last == true`), `head_arity == inst.nvars + 1` where
    /// `Ty::Gen(inst.nvars)` is the last parameter; GADT constructors whose last result argument
    /// is not a bare variable return `Some(None)` so the caller skips the constructor.
    fn con_fields_and_givens(
        &mut self,
        dd: &DataDecl,
        c: &ConDecl,
        head_arity: usize,
        drop_last: bool,
    ) -> Option<Option<(Vec<Ty>, Vec<Pred>)>> {
        if let Some(res_ast) = &c.gadt_result {
            if dd.name.starts_with("R:") {
                return None;
            }
            let mut con_tvs: Vec<String> = Vec::new();
            let res_ty = self.convert_type(res_ast, &mut con_tvs).ok()?;
            let res_ty = self.normalize(&res_ty);
            let (_, res_args) = res_ty.strip_kind_sig().split_apps();
            if res_args.len() != head_arity {
                return None;
            }
            if drop_last {
                let last_arg = res_args.last()?.strip_kind_sig();
                let Ty::Gen(last_v) = last_arg else {
                    return Some(None);
                };
                if res_args[..head_arity - 1].iter().any(|a| Self::ty_mentions_gen(a, *last_v)) {
                    return None;
                }
            }
            let mut sub_map: HashMap<u32, Ty> = HashMap::new();
            for (i, arg) in res_args.iter().enumerate() {
                if let Ty::Gen(v) = arg.strip_kind_sig() {
                    sub_map.entry(*v).or_insert(Ty::Gen(i as u32));
                }
            }
            let mut raw_ctx = Vec::new();
            for pred_ast in &c.context {
                raw_ctx.extend(self.convert_context_item(pred_ast, &mut con_tvs).ok()?);
            }
            let mut raw_fields = Vec::new();
            for ft_ast in super::derive::field_types(c) {
                raw_fields.push(self.convert_type(&ft_ast, &mut con_tvs).ok()?);
            }
            let mut next_exist = head_arity as u32;
            let subst: Vec<Ty> = (0..con_tvs.len() as u32)
                .map(|v| {
                    sub_map.get(&v).cloned().unwrap_or_else(|| {
                        let g = Ty::Gen(next_exist);
                        next_exist += 1;
                        g
                    })
                })
                .collect();
            let fields: Vec<Ty> = raw_fields
                .iter()
                .map(|t| self.normalize(&subst_gen(t, &subst)))
                .collect();
            let givens: Vec<Pred> = raw_ctx
                .iter()
                .map(|p| self.normalize_pred(&subst_gen_pred(p, &subst)))
                .collect();
            Some(Some((fields, givens)))
        } else {
            if dd.tyvars.len() != head_arity {
                return None;
            }
            let mut tvs: Vec<String> = dd.tyvars.iter().map(|tv| tv.name.clone()).collect();
            for e in &c.exist {
                if !tvs.contains(&e.name) {
                    tvs.push(e.name.clone());
                }
            }
            let mut givens = Vec::new();
            for pred_ast in &c.context {
                for p in self.convert_context_item(pred_ast, &mut tvs).ok()? {
                    givens.push(self.normalize_pred(&p));
                }
            }
            let mut fields = Vec::new();
            for ft_ast in super::derive::field_types(c) {
                let ty = self.convert_type(&ft_ast, &mut tvs).ok()?;
                fields.push(self.normalize(&ty));
            }
            Some(Some((fields, givens)))
        }
    }

    fn derived_context(&mut self, inst: &InstInfo, dd: &DataDecl) -> Option<Vec<Pred>> {
        let head_arity = inst.nvars as usize;
        let short = super::types::unqualify(&inst.class);
        // `Read`, `Bounded`, and `Ix` construct values of the datatype, so a constructor's
        // context is wanted rather than given when deriving them.
        let constructs_value = matches!(short, "Read" | "Bounded" | "Ix");
        let this = Pred { class: inst.class.clone(), args: inst.head.clone() };
        let mut out: Vec<Pred> = Vec::new();
        let mut stack = vec![this];

        for c in &dd.cons {
            let Some((fields, con_ctx)) = self.con_fields_and_givens(dd, c, head_arity, false)? else {
                continue;
            };
            let mut local_givens = Vec::new();
            let mut con_wanted = Vec::new();
            if constructs_value {
                con_wanted.extend(con_ctx);
            } else {
                for g in &con_ctx {
                    self.superclass_closure(g, &mut local_givens, 0);
                }
            }
            for ty in fields {
                if Self::is_unboxed_prim_handled(short, &ty) {
                    continue;
                }
                con_wanted.push(Pred { class: inst.class.clone(), args: vec![ty] });
            }
            let mut con_out = Vec::new();
            for w in con_wanted {
                self.reduce_derived_pred(w, &local_givens, &mut stack, &mut con_out, 0)?;
            }
            for p in con_out {
                if !p.args.iter().all(|t| Self::ty_gens_below(t, inst.nvars)) {
                    return None;
                }
                if !out.contains(&p) {
                    out.push(p);
                }
            }
        }
        // `Data` has `Typeable` as a superclass: every parameter must be Typeable (a phantom one
        // included), unless its `Data` constraint implies it.
        if short == "Data" {
            for i in 0..inst.nvars {
                let p = Pred {
                    class: super::solve::TYPEABLE_CLASS.into(),
                    args: vec![Ty::Gen(i)],
                };
                if !out.contains(&p) {
                    out.push(p);
                }
            }
        }
        self.prune_implied_preds(&mut out);
        Some(out)
    }

    fn collect_ctor_wanted(ty: &Ty, last_gen: u32, class: &str, out: &mut Vec<Pred>) {
        let ty = ty.strip_kind_sig();
        if !Self::ty_mentions_gen(ty, last_gen) {
            return;
        }
        match ty {
            Ty::Gen(i) if *i == last_gen => return,
            Ty::Qual(_, body) | Ty::Forall(_, _, body) | Ty::ForallVis(_, body) => {
                Self::collect_ctor_wanted(body, last_gen, class, out);
                return;
            }
            _ => {}
        }
        if let Some((a, b)) = ty.as_fun() {
            Self::collect_ctor_wanted(a, last_gen, class, out);
            Self::collect_ctor_wanted(b, last_gen, class, out);
            return;
        }
        let (head, args) = ty.split_apps();
        if let Ty::Con(c) = head.strip_kind_sig() {
            if c == super::types::LIST && args.len() == 1 {
                Self::collect_ctor_wanted(args[0], last_gen, class, out);
                return;
            }
            if c.starts_with("Builtin.(") && args.len() >= 2 {
                for a in args {
                    Self::collect_ctor_wanted(a, last_gen, class, out);
                }
                return;
            }
        }
        if let Ty::App(g, arg) = ty {
            if !Self::ty_mentions_gen(g, last_gen) && Self::ty_mentions_gen(arg, last_gen) {
                out.push(Pred { class: class.to_string(), args: vec![(**g).clone()] });
                Self::collect_ctor_wanted(arg, last_gen, class, out);
            }
        }
    }

    fn derived_ctor_context(&mut self, inst: &InstInfo, dd: &DataDecl) -> Option<Vec<Pred>> {
        let head_arity = inst.nvars as usize + 1;
        let last_gen = inst.nvars;
        let this = Pred { class: inst.class.clone(), args: inst.head.clone() };
        let mut out: Vec<Pred> = Vec::new();
        let mut stack = vec![this];

        for c in &dd.cons {
            let Some((fields, con_ctx)) = self.con_fields_and_givens(dd, c, head_arity, true)? else {
                continue;
            };
            let mut local_givens = Vec::new();
            for g in &con_ctx {
                self.superclass_closure(g, &mut local_givens, 0);
            }
            let mut con_wanted = Vec::new();
            for ty in &fields {
                Self::collect_ctor_wanted(ty, last_gen, &inst.class, &mut con_wanted);
            }
            let mut con_out = Vec::new();
            for w in con_wanted {
                self.reduce_derived_pred(w, &local_givens, &mut stack, &mut con_out, 0)?;
            }
            for p in con_out {
                if !p.args.iter().all(|t| Self::ty_gens_below(t, inst.nvars)) {
                    return None;
                }
                if !out.contains(&p) {
                    out.push(p);
                }
            }
        }
        self.prune_implied_preds(&mut out);
        Some(out)
    }

    /// Drops any constraint in `out` already implied by another constraint's superclasses.
    fn prune_implied_preds(&self, out: &mut Vec<Pred>) {
        let mut implied = Vec::new();
        for (i, p) in out.iter().enumerate() {
            if implied.contains(p) {
                continue;
            }
            let mut closure = Vec::new();
            self.superclass_closure(p, &mut closure, 0);
            for q in closure.into_iter().skip(1) {
                if q != *p && out.iter().enumerate().any(|(j, o)| j != i && *o == q) && !implied.contains(&q) {
                    implied.push(q);
                }
            }
        }
        out.retain(|p| !implied.contains(p));
    }

    /// The context of a derived instance: what `wanted` reduces to, over the instance's own
    /// variables, leaving out what another constraint implies through its superclasses.
    fn reduce_wanted_context(&mut self, inst: &InstInfo, wanted: Vec<Pred>) -> Option<Vec<Pred>> {
        let this = Pred { class: inst.class.clone(), args: inst.head.clone() };
        let mut out: Vec<Pred> = Vec::new();
        let mut stack = vec![this];
        for w in wanted {
            self.reduce_derived_pred(w, &[], &mut stack, &mut out, 0)?;
        }
        self.prune_implied_preds(&mut out);
        Some(out)
    }

    fn reduce_derived_preds_from(&mut self, inst: &InstInfo, initial: &[Pred]) -> Option<Vec<Pred>> {
        let this = Pred { class: inst.class.clone(), args: inst.head.clone() };
        let mut out: Vec<Pred> = Vec::new();
        let mut stack = vec![this];
        for w in initial.iter().cloned() {
            self.reduce_derived_pred(w, &[], &mut stack, &mut out, 0)?;
        }
        self.prune_implied_preds(&mut out);
        Some(out)
    }

    fn reduce_derived_pred(
        &mut self,
        p: Pred,
        local_givens: &[Pred],
        stack: &mut Vec<Pred>,
        out: &mut Vec<Pred>,
        depth: usize,
    ) -> Option<()> {
        if depth > 40 {
            return None;
        }
        if super::solve::is_eq_class(&p.class)
            && p.args.len() == 2
            && p.args[0].strip_kind_sig() == p.args[1].strip_kind_sig()
        {
            return Some(());
        }
        if local_givens.contains(&p) {
            return Some(());
        }
        // An instance being derived needs nothing more of itself (a recursive type).
        if stack.contains(&p) {
            return Some(());
        }
        // `Typeable` has no instances to look up (the solver builds its evidence): an application
        // needs its parts' (`Typeable 'L` of a field `Bias 'L (OMap k v)` needs nothing).
        if p.class == super::solve::TYPEABLE_CLASS && p.args.len() == 1 {
            match p.args[0].strip_kind_sig() {
                Ty::Gen(_) => {
                    if !out.contains(&p) {
                        out.push(p);
                    }
                    return Some(());
                }
                Ty::Con(_) => return Some(()),
                Ty::App(f, a) => {
                    let f = (**f).clone();
                    let a = (**a).clone();
                    self.reduce_derived_pred(Pred { class: p.class.clone(), args: vec![f] }, local_givens, stack, out, depth + 1)?;
                    self.reduce_derived_pred(Pred { class: p.class.clone(), args: vec![a] }, local_givens, stack, out, depth + 1)?;
                    return Some(());
                }
                _ => return None,
            }
        }
        let head_is_var = |t: &Ty| {
            let mut h = t.strip_kind_sig();
            while let Ty::App(f, _) = h {
                h = f.strip_kind_sig();
            }
            matches!(h, Ty::Gen(_))
        };
        if p.args.iter().all(head_is_var) {
            if !out.contains(&p) {
                out.push(p);
            }
            return Some(());
        }
        // Built-in literal classes (`KnownNat 5`, `KnownSymbol "foo"`, `KnownChar 'a'`) have
        // compiler-synthesized evidence and need no context.
        if self.known_literal_evidence(&p).is_some() {
            return Some(());
        }
        let (_, subs) = self.find_instance(&p)?;
        stack.push(p);
        for s in subs {
            let s = Pred { class: s.class.clone(), args: s.args.iter().map(|t| self.normalize(&self.metas.zonk(t))).collect() };
            self.reduce_derived_pred(s, local_givens, stack, out, depth + 1)?;
        }
        stack.pop();
        Some(())
    }

    /// Check that a caller of the class method can use the instance signature.
    /// The returned wrapper supplies its dictionaries in the order it expects.
    fn instance_signature_adapter(
        &mut self, method: &str, supplied: &Scheme, required: &Scheme, instance_vars: &[String], loc: Loc,
    ) -> TR<impl FnOnce(Core) -> Core> {
        let binder_names = |names: &[String]| {
            let mut used: HashSet<_> = instance_vars.iter().chain(names).cloned().collect();
            names.iter().map(|name| {
                if instance_vars.contains(name) {
                    (1..).map(|i| format!("{name}{i}")).find(|n| used.insert(n.clone())).unwrap()
                } else {
                    name.clone()
                }
            }).collect::<Vec<_>>()
        };
        let class_names = binder_names(&required.names);
        let givens = self.givens.len();
        let refinements = self.metas.skol_binds.clone();
        let kinds = self.skol_kinds.clone();
        let kind_tys = self.skol_kind_tys.clone();
        let coercions = self.coercions.len();
        let deferred = std::mem::take(&mut self.deferred_eqs);
        let result = self.with_speculative(|tc| tc.with_application_scope(|tc| {
            tc.loc = loc;
            let skolems: Vec<_> = class_names.iter().map(|name| tc.metas.fresh_skolem(name)).collect();
            let mut params: Vec<_> = required.preds.iter().map(|_| tc.fresh_name("imd")).collect();
            for (pred, name) in required.preds.iter().zip(&params) {
                tc.add_given(Given { pred: subst_gen_pred(pred, &skolems), ev: Core::Var(name.clone()) });
            }
            let mut recorded = Vec::new();
            let mut peeled_skols = Vec::new();
            let mut extra_givens = Vec::new();
            let expected = tc.peel_polymorphic(
                subst_gen(&required.ty, &skolems),
                &mut params,
                &mut extra_givens,
                &mut recorded,
                &mut peeled_skols,
            );
            for (pred, name) in extra_givens {
                tc.add_given(Given { pred, ev: Core::Var(name) });
            }
            let (mut actual, mut preds, _) = tc.metas.instantiate(supplied, tc.level);
            loop {
                match tc.metas.prune(&actual) {
                    Ty::Forall(ids, ps, body) => {
                        let args = tc.metas.instantiate_bound(&ids, tc.level);
                        preds.extend(ps.iter().map(|p| super::types::subst_bound_pred(p, &ids, &args)));
                        actual = super::types::subst_bound(&body, &ids, &args);
                    }
                    Ty::Qual(ps, body) => {
                        preds.extend(ps);
                        actual = (*body).clone();
                    }
                    _ => break,
                }
            }
            tc.unify_at(&actual, &expected)?;
            let wanted: Vec<_> = preds.into_iter().map(|pred| Wanted {
                pred, ev: tc.fresh_name("imw"), loc, origin: super::WantedOrigin::Other,
            }).collect();
            let args: Vec<_> = wanted.iter().map(|w| Core::Var(w.ev.clone())).collect();
            let (evidence, residual) = tc.solve_allowing_unsolved(wanted)?;
            if let Some(w) = residual.first() {
                let pred = tc.metas_zonk_pred(&w.pred);
                return tc.err(format!("Could not deduce ‘{}’ from the class method and instance contexts", tc.show_pred(&pred)));
            }
            tc.retry_deferred()?;
            if let Some(eq) = tc.deferred_eqs.first() {
                let (a, b) = tc.show_type_pair(&eq.lhs, &eq.rhs);
                return tc.err(format!("Could not establish the type equality ‘{a} ~ {b}’"));
            }
            Ok((params, evidence, args))
        }));
        self.givens.truncate(givens);
        self.metas.skol_binds = refinements;
        self.skol_kinds = kinds;
        self.skol_kind_tys = kind_tys;
        self.coercions.truncate(coercions);
        self.deferred_eqs = deferred;
        let (params, evidence, args) = result.map_err(|error| {
            let qualified = |t| super::types::show_ty_qualified(&self.metas, t);
            let qualify_type = self.show(&supplied.ty) == self.show(&required.ty)
                && qualified(&supplied.ty) != qualified(&required.ty);
            let qualify_context = supplied.preds != required.preds
                && supplied.preds.iter().map(|p| self.show_pred(p)).eq(required.preds.iter().map(|p| self.show_pred(p)));
            let mut show = |scheme: &Scheme, names: &[String]| {
                let vars: Vec<_> = names.iter().map(|name| self.metas.fresh_skolem(name)).collect();
                let ty = subst_gen(&scheme.ty, &vars);
                let body = if qualify_type { super::types::show_ty_qualified(&self.metas, &ty) } else { self.show(&ty) };
                let display = Scheme {
                    preds: scheme.preds.iter().map(|p| subst_gen_pred(p, &vars)).collect(),
                    ..scheme.clone()
                };
                self.show_signature(&display, &body, qualify_context, Some(names))
            };
            let instance = show(supplied, &binder_names(&supplied.names));
            let class = show(required, &class_names);
            TcError {
                loc,
                msg: format!(
                    "Instance signature for ‘{method}’ is not general enough\n{}\nInstance signature: {instance}\nRequired by class:  {class}",
                    error.msg,
                ),
            }
        })?;
        Ok(move |body| {
            let body = args.into_iter().fold(body, |body, arg| Core::App(Box::new(body), Box::new(arg)));
            let body = super::expr::wrap_let(evidence, body);
            params.into_iter().rev().fold(body, |body, name| Core::Lam(name, Box::new(body)))
        })
    }

    /// Builds the dictionary for an instance and checks its methods.
    fn instance_body(&mut self, id: &InstDecl, dict: &str) -> TR<()> {
        // GADT refinements made inside the declaration end with it.
        let refinements = self.metas.skol_binds.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_suppress = self.suppress_pat_warnings;
        if super::derive::is_derived(id) {
            self.suppress_pat_warnings = true;
        }
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let r = self.with_application_scope(|tc| tc.instance_body_body(id, dict));
        self.suppress_pat_warnings = saved_suppress;
        self.metas.skol_binds = refinements;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        r
    }

    fn instance_body_body(&mut self, id: &InstDecl, dict: &str) -> TR<()> {
        self.loc = id.loc;
        if super::derive::is_derived(id) {
            let known = {
                let (class_name, _) = instance_head_parts(&id.head).expect("validated");
                matches!(class_name, Type::Con(q, _) if self.env.classes.contains_key(&global_tycon_name(q)))
            };
            if !known {
                return Ok(());
            }
        }
        let (class_name, args) = instance_head_parts(&id.head).expect("validated by header");
        let class = match class_name {
            Type::Con(q, _) => global_tycon_name(q),
            _ => unreachable!("validated by header"),
        };
        // Collect the type variable names in the same order the header numbered them so they
        // scope over the methods.
        let mut tvs: Vec<_> = id.binders.iter().map(|binder| binder.name.clone()).collect();
        let mut head_check = Vec::new();
        for a in &args {
            let converted = self.convert_type(a, &mut tvs)?;
            head_check.push(self.normalize(&converted));
        }
        // The variables only the context mentions (`gs` of `(gs ~ F opts) => C opts`) come after
        // the head's, as the header numbered them: they scope over the methods too.
        for c in &id.context {
            let _ = self.convert_context_item(c, &mut tvs);
        }
        let inst = self
            .env
            .instances
            .for_class(&class)
            .rev()
            .find(|i| i.dict == dict)
            .cloned()
            .ok_or_else(|| TcError {
                loc: id.loc,
                msg: format!("Could not resolve the instance for ‘{}’", self.show_pred(&Pred { class: class.clone(), args: head_check })),
            })?;
        let info = self.class(&class).cloned().expect("class registered");
        if id.overlap.as_deref() != Some(super::derive::DERIVED_MARK) {
            let implemented = |method: &str| {
                id.decls.iter().any(|decl| matches!(decl, Decl::Fun { name, .. } if name == method))
            };
            if let Some(missing) = info.minimal.missing_methods(&implemented, false) {
                let instance = self.show_pred(&Pred { class: class.clone(), args: inst.head.clone() });
                self.warnings.push((
                    id.head.loc(),
                    format!("Incomplete instance ‘{instance}’\nImplement {missing}."),
                    crate::diagnostic::Warning::MissingMethods,
                ));
            }
        }

        // Skolemise the instance variables (named as in the source); the context is given.
        let saved_skol_binds = self.metas.skol_binds.clone();
        let saved_skol_apps = self.skol_apps.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let names: Vec<String> =
            (0..inst.nvars as usize).map(|i| tvs.get(i).cloned().unwrap_or_else(|| format!("i{i}"))).collect();
        let skolems: Vec<Ty> = names.iter().map(|n| self.metas.fresh_skolem(n)).collect();
        let head: Vec<Ty> = inst.head.iter().map(|t| subst_gen(t, &skolems)).collect();
        for (a, h) in args.iter().zip(&head) {
            if let (Some(kname), Ty::Skol(sk_id, _)) = (self.annotated_kind_name(a), h) {
                self.skol_kinds.insert(*sk_id, kname);
            }
        }
        for b in &id.binders {
            if let Some(k) = &b.kind {
                if let Some(idx) = tvs.iter().position(|n| n == &b.name) {
                    if let Some(Ty::Skol(sk_id, _)) = skolems.get(idx) {
                        let sig = Type::Sig(Box::new(Type::Var(b.name.clone(), id.loc)), Box::new(k.clone()));
                        if let Some(kname) = self.annotated_kind_name(&sig) {
                            self.skol_kinds.entry(*sk_id).or_insert(kname);
                        }
                    }
                }
            }
        }
        for (vk, sk) in inst.var_kinds.iter().zip(&skolems) {
            if let (Some(kname), Ty::Skol(sk_id, _)) = (vk, sk) {
                self.skol_kinds.entry(*sk_id).or_insert_with(|| kname.clone());
            }
        }
        let ctx: Vec<Pred> = inst
            .ctx
            .iter()
            .map(|p| Pred {
                class: p.class.clone(),
                args: p.args.iter().map(|t| subst_gen(t, &skolems)).collect(),
            })
            .collect();
        let head_refs: Vec<&Ty> = head.iter().collect();
        self.infer_skol_kinds_from_sig(&head_refs, &ctx, &skolems);
        let dparams: Vec<String> = ctx.iter().map(|_| self.fresh_name("di")).collect();
        let givens_len = self.givens.len();
        // Kind variables mentioned in kind annotations on instance binders, context, or head
        // (e.g. `instance (TraversableFC (t :: (l -> Type) -> (k -> Type))) => ...`) also scope
        // over InstanceSigs and method bodies under ScopedTypeVariables.
        let mut inst_kind_vars: Vec<String> = Vec::new();
        for b in &id.binders {
            if let Some(k) = &b.kind {
                super::bind::kind_vars_of(k, true, &mut inst_kind_vars);
            }
        }
        for c in &id.context {
            super::bind::kind_vars_of(c, false, &mut inst_kind_vars);
        }
        super::bind::kind_vars_of(&id.head, false, &mut inst_kind_vars);
        inst_kind_vars.retain(|v| !tvs.contains(v));
        let inst_kind_skolems: Vec<(String, Ty)> = inst_kind_vars
            .iter()
            .map(|n| (n.clone(), self.metas.fresh_skolem(n)))
            .collect();
        // The instance head's variables scope over its methods.
        let scope_len = self.scoped.len();
        if self.scoped_type_variables {
            for (n, sk) in tvs.iter().zip(&skolems) {
                self.scoped.push((n.clone(), sk.clone()));
            }
            for (n, sk) in &inst_kind_skolems {
                self.scoped.push((n.clone(), sk.clone()));
            }
        }
        for (p, d) in ctx.iter().zip(&dparams) {
            self.add_given(Given {
                pred: p.clone(),
                ev: Core::Var(d.clone()),
            });
        }

        let this = self.fresh_name("this");
        // Superclass dictionaries.
        let mut super_binds: Vec<(String, Core)> = Vec::new();
        let mut super_vars: Vec<Core> = Vec::new();
        let outer_wanted = std::mem::take(&mut self.wanted);
        for sup in &info.supers {
            let p = super::types::subst_gen_pred(sup, &head);
            let ev = self.fresh_name("sd");
            self.wanted.push(Wanted {
                pred: p,
                ev: ev.clone(),
                loc: id.loc,
                origin: super::WantedOrigin::Superclass,
            });
            super_vars.push(Core::Var(ev));
        }
        let super_wanted = std::mem::replace(&mut self.wanted, outer_wanted);
        let (sb, residual) = match self.solve(super_wanted) {
            Ok(res) => res,
            Err(e) => {
                self.record_error(e);
                (Vec::new(), Vec::new())
            }
        };
        super_binds.extend(sb);
        for w in &residual {
            let p = self.metas_zonk_pred(&w.pred);
            self.record_error(TcError {
                loc: w.loc,
                msg: format!("No instance for ‘{}’ arising from the superclasses of an instance declaration", self.show_pred(&p)),
            });
        }

        // Methods.
        let mut fields: Vec<Core> = super_vars;
        let mut method_binds: Vec<(String, Core)> = Vec::new();
        let mut method_inlines = Vec::new();
        // What the defaults need is solved here, while the instance context is given.
        let outer_wanted = std::mem::take(&mut self.wanted);
        for (mkey, mscheme) in &info.methods {
            let occ = super::types::unqualify(mkey).to_string();
            let impl_decl = id.decls.iter().find_map(|d| match d {
                Decl::Fun { name, clauses, loc } if *name == occ => Some((clauses, *loc)),
                _ => None,
            });
            let inst_sig = id.decls.iter().find_map(|d| match d {
                Decl::Sig { names, ty, .. } if names.iter().any(|n| n == &occ) => Some(ty),
                _ => None,
            });
            let field_idx = fields.len();
            let field_res = self.with_recovery_scope(|tc| -> TR<Core> {
                match impl_decl {
                    Some((clauses, loc)) => {
                        let sch = instantiate_method(mscheme, info.nparams, &head);
                        let method_key = format!("{}.{occ}@inst", tc.module);
                        let core = if let Some(sig_ty) = inst_sig {
                            // The instance head's variables scope over an instance signature even
                            // without ScopedTypeVariables (tasty-discover, Haskell2010).
                            let sig_scope = tc.scoped.len();
                            if !tc.scoped_type_variables {
                                for (n, sk) in tvs.iter().zip(&skolems) {
                                    tc.scoped.push((n.clone(), sk.clone()));
                                }
                                for (n, sk) in &inst_kind_skolems {
                                    tc.scoped.push((n.clone(), sk.clone()));
                                }
                            }
                            let inst_sch = tc.sig_scheme(sig_ty, &[]);
                            tc.scoped.truncate(sig_scope);
                            let inst_sch = inst_sch?;
                            let mut kvs = Vec::new();
                            super::bind::kind_vars_of(sig_ty, false, &mut kvs);
                            tc.sig_kind_vars.insert(method_key.clone(), kvs);
                            let mut vks = Vec::new();
                            super::bind::sig_var_kinds_of(sig_ty, &mut vks);
                            if vks.is_empty() {
                                tc.sig_var_kinds.remove(&method_key);
                            } else {
                                tc.sig_var_kinds.insert(method_key.clone(), vks);
                            }
                            let adapt = tc.instance_signature_adapter(&occ, &inst_sch, &sch, &tvs, sig_ty.loc())?;
                            adapt(tc.check_method(clauses, &inst_sch, &method_key, loc, explicit_binders(sig_ty))?)
                        } else {
                            // The key is shared by every instance of the method in this module.
                            tc.sig_kind_vars.remove(&method_key);
                            tc.sig_var_kinds.remove(&method_key);
                            tc.check_method(clauses, &sch, &method_key, loc, 0)?
                        };
                        let name = tc.fresh_name("mi");
                        if let Some(p) = id.inlines.iter().find(|p| p.name.qual.is_none() && p.name.name == occ) {
                            method_inlines.push((field_idx, name.clone(), p, clauses[0].value_arity()));
                        }
                        method_binds.push((name.clone(), core));
                        Ok(Core::Var(name))
                    }
                    None => match info.defaults.get(mkey) {
                        Some(dm) => {
                            // A default with its own context gets those dictionaries at this instance.
                            let mut core = Core::App(Box::new(Core::Var(dm.clone())), Box::new(Core::Var(this.clone())));
                            // The method's own dictionaries (`Monad f` of `m1 :: Monad f => ..`) are
                            // parameters of the dictionary field, passed on to the default.
                            let mut own: Vec<String> = mscheme.preds.iter().skip(1).map(|_| tc.fresh_name("dm")).collect();
                            if let Some(ds) = info.default_schemes.get(mkey) {
                                // The default's own context is solved at the method's type: its
                                // variables rigid, its own dictionaries given (basement's `default
                                // scale :: (Enum n, IsNatural n) => ..` for `scale :: IsNatural n =>
                                // ..`: `Enum n` is a superclass of the given `IsNatural n`).
                                let mut margs: Vec<Ty> = head.clone();
                                for i in info.nparams..mscheme.nvars {
                                    let name = mscheme.names.get(i as usize).cloned().unwrap_or_else(|| "m".into());
                                    margs.push(tc.metas.fresh_skolem(&name));
                                }
                                let mark = tc.givens.len();
                                let saved_skol_binds = tc.metas.skol_binds.clone();
                                let saved_skol_apps = tc.skol_apps.clone();
                                let saved_skol_kinds = tc.skol_kinds.clone();
                                let saved_skol_kind_tys = tc.skol_kind_tys.clone();
                                let mut method_preds: Vec<Pred> = Vec::new();
                                for (q, d) in mscheme.preds.iter().skip(1).zip(&own) {
                                    let pred = super::types::subst_gen_pred(q, &margs);
                                    method_preds.push(pred.clone());
                                    tc.add_given(super::Given { pred, ev: Core::Var(d.clone()) });
                                }
                                // A class method signature may hide `Pred =>` / `forall` inside a
                                // type synonym (`mscheme.ty = Ty::Qual(..)`): peel them after
                                // `mscheme.preds[1..]` to match `inst_var` and `check_method`.
                                let mut recorded = Vec::new();
                                let mut peeled_skols = Vec::new();
                                let mut extra_givens = Vec::new();
                                let mty = tc.peel_polymorphic(
                                    super::types::subst_gen(&mscheme.ty, &margs),
                                    &mut own,
                                    &mut extra_givens,
                                    &mut recorded,
                                    &mut peeled_skols,
                                );
                                for (pred, d) in extra_givens {
                                    method_preds.push(pred.clone());
                                    tc.add_given(super::Given { pred, ev: Core::Var(d) });
                                }
                                let mut default_skols: Vec<Ty> = margs.iter().skip(info.nparams as usize).cloned().collect();
                                default_skols.extend(peeled_skols.iter().cloned());
                                tc.infer_skol_kinds_from_sig(&[&mty], &method_preds, &default_skols);
                                let mut dargs: Vec<Ty> = head.clone();
                                while dargs.len() < ds.nvars as usize {
                                    dargs.push(tc.metas.fresh(tc.level));
                                }
                                let mut dty = super::types::subst_gen(&ds.ty, &dargs);
                                let mut extra_dpreds = Vec::new();
                                loop {
                                    match tc.metas.prune(&dty) {
                                        Ty::Forall(ids, preds, body) => {
                                            let args = tc.metas.instantiate_bound(&ids, tc.level);
                                            extra_dpreds.extend(
                                                preds.iter().map(|p| super::types::subst_bound_pred(p, &ids, &args)),
                                            );
                                            dty = super::types::subst_bound(&body, &ids, &args);
                                        }
                                        Ty::Qual(preds, body) => {
                                            extra_dpreds.extend(preds);
                                            dty = (*body).clone();
                                        }
                                        _ => break,
                                    }
                                }
                                if let Err(e) = tc.unify_at(&dty, &mty) {
                                    tc.givens.truncate(mark);
                                    tc.metas.skol_binds = saved_skol_binds;
                                    tc.skol_apps = saved_skol_apps;
                                    tc.skol_kinds = saved_skol_kinds;
                                    tc.skol_kind_tys = saved_skol_kind_tys;
                                    return Err(e);
                                }
                                let mut wanted = Vec::new();
                                for pred in ds
                                    .preds
                                    .iter()
                                    .skip(1)
                                    .map(|p| super::types::subst_gen_pred(p, &dargs))
                                    .chain(extra_dpreds)
                                {
                                    let ev = tc.fresh_name("dd");
                                    wanted.push(super::Wanted { pred, ev: ev.clone(), loc: id.loc, origin: super::WantedOrigin::UseOf(occ.clone()) });
                                    core = Core::App(Box::new(core), Box::new(Core::Var(ev)));
                                }
                                let solved = tc.solve(wanted);
                                tc.givens.truncate(mark);
                                tc.metas.skol_binds = saved_skol_binds;
                                tc.skol_apps = saved_skol_apps;
                                tc.skol_kinds = saved_skol_kinds;
                                tc.skol_kind_tys = saved_skol_kind_tys;
                                let (binds, residual) = solved?;
                                // What the method's context does not give is the instance's to give.
                                tc.wanted.extend(residual);
                                core = super::expr::wrap_let(binds, core);
                            }
                            if own.is_empty() || !info.default_schemes.contains_key(mkey) {
                                // A default without its own signature takes the method's dictionaries itself.
                                Ok(core)
                            } else {
                                Ok(own.into_iter().rev().fold(core, |acc, d| Core::Lam(d, Box::new(acc))))
                            }
                        }
                        // Exception types are identified by their type name, which stands in for Typeable.
                        None if occ == "exceptionTypeTag" => {
                            let name = inst.head.first().map(head_name).unwrap_or_default();
                            Ok(Core::Lam(
                                "tag%".into(),
                                Box::new(Core::Lit(crate::core::Lit::Str(name))),
                            ))
                        }
                        None => Ok(Core::Fail(format!(
                            "No instance nor default method for class operation {occ}"
                        ))),
                    },
                }
            });
            let field = match field_res {
                Ok(f) => f,
                Err(e) => {
                    self.record_error(e);
                    Core::Fail(format!("Type error in instance method {occ}"))
                }
            };
            fields.push(field);
        }
        let default_wanted = std::mem::replace(&mut self.wanted, outer_wanted);
        match self.solve(default_wanted) {
            Ok((mut db, mut residual)) => {
                // A variable that a coercion relates to an instance skolem is that type, solved while
                // the instance's context is still given (containers' `sconcat = coerce intersections`).
                if !residual.is_empty() && !self.coercions.is_empty() {
                    fn mentions_skolem(t: &Ty, skolems: &[Ty]) -> bool {
                        match t {
                            Ty::Skol(..) => skolems.contains(t),
                            Ty::App(f, a) => mentions_skolem(f, skolems) || mentions_skolem(a, skolems),
                            _ => false,
                        }
                    }
                    let mut fixed_nom = false;
                    for w in &residual {
                        let p = self.metas_zonk_pred(&w.pred);
                        let mut ms = Vec::new();
                        for a in &p.args {
                            self.metas.free_metas(a, &mut ms);
                        }
                        for m in ms {
                            if matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                                if let Some(t) = self.coercible_partner_nominal(m) {
                                    if mentions_skolem(&t, &skolems) || !self.has_metas(&t) {
                                        self.metas.set_subst(m, Some(t));
                                        fixed_nom = true;
                                    }
                                }
                            }
                        }
                    }
                    if fixed_nom {
                        match self.solve(residual) {
                            Ok((more, rest)) => {
                                db.extend(more);
                                residual = rest;
                            }
                            Err(e) => {
                                self.record_error(e);
                                residual = Vec::new();
                            }
                        }
                    }
                    let mut fixed = false;
                    for w in &residual {
                        let p = self.metas_zonk_pred(&w.pred);
                        let mut ms = Vec::new();
                        for a in &p.args {
                            self.metas.free_metas(a, &mut ms);
                        }
                        for m in ms {
                            if matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                                if let Some(t) = self.coercible_partner(m) {
                                    if mentions_skolem(&t, &skolems) {
                                        self.metas.set_subst(m, Some(t));
                                        fixed = true;
                                    }
                                }
                            }
                        }
                    }
                    if fixed {
                        match self.solve(residual) {
                            Ok((more, rest)) => {
                                db.extend(more);
                                residual = rest;
                            }
                            Err(e) => {
                                self.record_error(e);
                                residual = Vec::new();
                            }
                        }
                    }
                }
                method_binds.extend(db);
                self.wanted.extend(residual);
            }
            Err(e) => {
                self.record_error(e);
            }
        }
        self.metas.skol_binds = saved_skol_binds;
        self.skol_apps = saved_skol_apps;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        self.scoped.truncate(scope_len);
        self.givens.truncate(givens_len);

        let emit_inline_marker = |out: &mut Vec<TopBind>, module: &str, target: &str, inline, act, arity| {
            let marker = crate::rename::inline_marker_name(out.len(), target, inline, act, arity);
            out.push(TopBind { name: format!("{module}.{marker}"), body: Core::Lit(crate::core::Lit::Char('i')) });
        };

        if dparams.is_empty() {
            // A constant dictionary: its methods and superclass dictionaries are top-level
            // bindings, so that calls through the dictionary can be resolved statically.
            let mut fields = fields;
            for field in fields.iter_mut() {
                crate::core::rename_var(field, &this, &inst.dict);
            }
            // At top level they are named after the dictionary (so after its module), not by
            // this compilation's counter: a module loaded from the cache keeps its names.
            let mut binds: Vec<(String, Core)> = super_binds.into_iter().chain(method_binds).collect();
            let renames: Vec<(String, String)> = binds.iter().map(|(n, _)| (n.clone(), format!("{}%{n}", inst.dict))).collect();
            for (old, new) in &renames {
                for field in fields.iter_mut() {
                    crate::core::rename_var(field, old, new);
                }
                for (_, body) in binds.iter_mut() {
                    crate::core::rename_var(body, old, new);
                }
            }
            for ((_, body), (_, new)) in binds.into_iter().zip(renames) {
                self.out.push(TopBind { name: new, body });
            }
            for (_, mi_name, p, arity) in method_inlines {
                let target = format!("{}%{mi_name}", inst.dict);
                emit_inline_marker(&mut self.out, &self.module, &target, p.inline, p.activation, Some(arity));
            }
            self.out.push(TopBind {
                name: inst.dict.clone(),
                body: Core::Con(info.dict_con.clone(), fields),
            });
            return Ok(());
        }
        let mut fields = fields;
        let mut bindings = super_binds;
        bindings.extend(method_binds);
        // Bind non-atom dictionary fields (default methods) so the dictionary constructor
        // holds atoms only and `local_known` cancels selectors after inlining the dictionary.
        for f in fields.iter_mut() {
            if !matches!(f, Core::Var(_)) {
                let name = self.fresh_name("dm");
                let rhs = std::mem::replace(f, Core::Var(name.clone()));
                bindings.push((name, rhs));
            }
        }
        let dict_body = Core::Con(info.dict_con.clone(), fields);
        bindings.push((this.clone(), dict_body));
        let dict_core = Core::Let(bindings, Box::new(Core::Var(this)));
        let core = dparams.into_iter().rev().fold(dict_core, |acc, d| Core::Lam(d, Box::new(acc)));
        self.out.push(TopBind {
            name: inst.dict.clone(),
            body: core,
        });
        if let Some((_, _, first, _)) = method_inlines.first() {
            if method_inlines.iter().all(|(_, _, p, _)| p.inline) {
                emit_inline_marker(&mut self.out, &self.module, &inst.dict, true, first.activation, None);
            }
        }
        for (index, _, p, arity) in method_inlines {
            let target = crate::rename::inline_field_target(&inst.dict, index);
            emit_inline_marker(&mut self.out, &self.module, &target, p.inline, p.activation, Some(arity));
        }

        Ok(())
    }

    /// Newtype deriving: the dictionary of the derived class at the representation type
    /// serves as the dictionary of the newtype, because newtypes are erased at run time.
    fn register_newtype_deriving(
        &mut self,
        dd: &DataDecl,
        standalone: Option<(&Type, &[Type], &str)>,
        declared: &mut HashMap<String, Option<Loc>>,
        pending: &mut Vec<PendingNewtypeBody>,
    ) -> TR<()> {
        use crate::syntax::ast::Strategy;
        fn ty_has_gen(ty: &Ty) -> bool {
            match ty {
                Ty::Gen(_) => true,
                Ty::App(f, x) => ty_has_gen(f) || ty_has_gen(x),
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                    ty_has_gen(b) || ps.iter().any(|p| p.args.iter().any(ty_has_gen))
                }
                Ty::ForallVis(_, b) => ty_has_gen(b),
                _ => false,
            }
        }
        self.loc = dd.loc;
        // The representation of a newtype (its one field), for newtype deriving.
        let newtype_field: Option<Type> = match (dd.newtype, dd.cons.first()) {
            (true, Some(c)) => match &c.fields {
                ConFields::Positional(fs) if fs.len() == 1 => Some(fs[0].ty.clone()),
                ConFields::Record(groups) if groups.len() == 1 && groups[0].0.len() == 1 => Some(groups[0].1.ty.clone()),
                _ => None,
            },
            _ => None,
        };
        for d in &dd.deriving {
            // DerivingVia: the instance is the class's dictionary at the via type (a type of the
            // same representation), for a data type as for a newtype.
            if let Some(via) = &d.via {
                let mut via_inner = via;
                while let Type::Sig(t, _) | Type::Forall { body: t, .. } = via_inner {
                    via_inner = t;
                }
                for cls in &d.classes {
                    let mut cls_inner = cls;
                    while let Type::Sig(t, _) | Type::Forall { body: t, .. } = cls_inner {
                        cls_inner = t;
                    }
                    // A class applied to its leading arguments (`MVector MVector`): the
                    // instance is at those, with the derived type last.
                    let mut pre_args: Vec<&Type> = Vec::new();
                    while let Type::App(f, x) = cls_inner {
                        pre_args.insert(0, x);
                        cls_inner = f;
                    }
                    let cls_name = match cls_inner {
                        Type::Con(q, _) => global_tycon_name(q),
                        _ => continue,
                    };
                    if !self.env.classes.contains_key(&cls_name) {
                        continue;
                    }
                    let (tvs_len, head, ctx, deferred_rep) = if let Some((sd_arg, sd_ctx, _)) = standalone {
                        let mut tvs = Vec::new();
                        let converted = self.convert_type(sd_arg, &mut tvs)?;
                        let head = self.normalize(&converted);
                        let mut args = Vec::new();
                        for t in &pre_args {
                            let t = self.convert_type(t, &mut tvs)?;
                            args.push(self.normalize(&t));
                        }
                        let rep = self.convert_type(via_inner, &mut tvs)?;
                        let mut ctx = Vec::new();
                        for c in sd_ctx {
                            ctx.extend(self.convert_context_item(c, &mut tvs)?);
                        }
                        let mut rep_args = args.clone();
                        rep_args.push(rep);
                        args.push(head);
                        let rep_pred = Pred { class: cls_name.clone(), args: rep_args };
                        (tvs.len(), args, ctx, Some(rep_pred))
                    } else {
                        let eta = self.constructor_class_arity(&cls_name);
                        let kept: Vec<String> = dd.tyvars.iter().map(|t| t.name.clone()).take(dd.tyvars.len().saturating_sub(eta)).collect();
                        let mut tvs = kept.clone();
                        let mut args = Vec::new();
                        for t in &pre_args {
                            let t = self.convert_type(t, &mut tvs)?;
                            args.push(self.normalize(&t));
                        }
                        let rep = self.convert_type(via_inner, &mut tvs)?;
                        let head_args: Vec<Ty> = (0..kept.len() as u32).map(Ty::Gen).collect();
                        let head = Ty::apps(Ty::Con(format!("{}.{}", self.module, dd.name)), head_args);
                        let mut rep_args = args.clone();
                        rep_args.push(rep);
                        args.push(head);
                        let rep_pred = Pred { class: cls_name.clone(), args: rep_args };
                        if rep_pred.args.iter().any(ty_has_gen) {
                            (tvs.len(), args, vec![rep_pred], None)
                        } else {
                            (tvs.len(), args, Vec::new(), Some(rep_pred))
                        }
                    };
                    self.check_duplicate_instance(&cls_name, &head, &[], &[], declared)?;
                    let earlier = self.prior_instance(&cls_name, &head, &[], &[], &ctx, declared);
                    let replacing_dict = earlier.map(|i| self.env.instances[i].dict.clone());
                    self.check_fundep_consistency(&cls_name, &head, tvs_len as u32, &[], &[], replacing_dict.as_deref())?;
                    let dict = match earlier {
                        Some(i) => { self.dict_counter += 1; self.env.instances.remove(i).dict },
                        None => self.fresh_derived_dict("Via", &cls_name, &dd.name),
                    };
                    declared.insert(dict.clone(), Some(dd.loc));
                    let is_orphan = InstInfo::compute_is_orphan(&dict, &cls_name, &head, &[], Some(&self.env.families));
                    self.env.instances.push(InstInfo {
                        class: cls_name.clone(),
                        nvars: tvs_len as u32,
                        ctx: ctx.clone(),
                        head: head.clone(),
                        dict: dict.clone(),
                        kinds: Vec::new(),
                        var_kinds: Vec::new(),
                        is_safe_compiled: self.safe_mode == crate::syntax::extensions::SafeMode::Safe,
                        overlap: if self.overlapping_instances { OverlapMode::Overlaps } else { OverlapMode::None },
                        is_orphan,
                    });
                    let rep_args = deferred_rep.as_ref().map_or_else(|| ctx[0].args.clone(), |p| p.args.clone());
                    self.derive_assoc_types(&cls_name, &head, &rep_args, tvs_len as u32);
                    let rep_pred = deferred_rep.unwrap_or_else(|| ctx[0].clone());
                    pending.push(PendingNewtypeBody {
                        dict,
                        class: cls_name,
                        head,
                        nvars: tvs_len as u32,
                        ctx,
                        rep_pred,
                        check_coercible: true,
                        loc: dd.loc,
                    });
                }
                continue;
            }
            let Some(field_ty) = newtype_field.clone() else { continue };
            for cls in &d.classes {
                let mut cls_con = cls;
                while let Type::Sig(f, _) | Type::Forall { body: f, .. } | Type::App(f, _) = cls_con {
                    cls_con = f;
                }
                let (short, is_builtin_typeable) = match cls_con {
                    Type::Con(q, _) => (q.name.clone(), super::derive::is_typeable_qname(&self.module, q)),
                    _ => continue,
                };
                // Typeable is solved directly by the compiler; never route default `deriving Typeable`
                // on a newtype through GeneralizedNewtypeDeriving.
                if is_builtin_typeable && d.strategy.is_none() {
                    continue;
                }
                // Generic, Generic1, Data and Lift are derived stock for a newtype too, as GHC does
                // without a strategy. When both GeneralizedNewtypeDeriving and DeriveAnyClass are
                // enabled, unannotated non-stock classes default to DeriveAnyClass.
                let via_newtype = d.strategy == Some(Strategy::Newtype)
                    || (d.strategy.is_none()
                        && !super::derive::stock_or_anyclass_for_newtype(
                            self.newtype_deriving,
                            self.derive_anyclass,
                            &short,
                            dd,
                        ));
                if !via_newtype || d.strategy == Some(Strategy::Anyclass) {
                    continue;
                }
                // A class applied to its leading arguments (`FilterableWithIndex i`): the instance
                // is at those, with the derived type last.
                let mut pre_args: Vec<Type> = Vec::new();
                let mut cls_head = cls;
                loop {
                    match cls_head {
                        Type::Sig(f, _) | Type::Forall { body: f, .. } => cls_head = f,
                        Type::App(f, x) => {
                            pre_args.insert(0, (**x).clone());
                            cls_head = f;
                        }
                        _ => break,
                    }
                }
                let cls_name = match cls_head {
                    Type::Con(q, _) => {
                        let raw = global_tycon_name(q);
                        if self.env.classes.contains_key(&raw) {
                            raw
                        } else {
                            let resolved = self.resolve_type(&raw);
                            if self.env.classes.contains_key(&resolved) {
                                resolved
                            } else {
                                continue;
                            }
                        }
                    }
                    _ => continue,
                };
                // Constructor classes (Functor, Monad, ...) are derived for the type without
                // its last parameter, so the representation loses its last argument too.
                let eta = self.constructor_class_arity(&cls_name);
                if eta > dd.tyvars.len() {
                    continue;
                }
                let kept: Vec<String> = dd.tyvars.iter().map(|t| t.name.clone()).take(dd.tyvars.len() - eta).collect();
                // The representation without the dropped parameters (`bi a b` is `bi` for a
                // Bifunctor), which it must end in.
                // A type synonym is expanded first when it hides the parameters
                // (config-ini's `StParser s a = ExceptT String ((->) s) a`).
                let eta_reduce = |mut rep_ast: Type| -> Option<Type> {
                    for tv in dd.tyvars.iter().rev().take(eta) {
                        match super::derive::desugar_top_app(&rep_ast) {
                            Type::App(g, arg) => {
                                let mut a = arg.as_ref();
                                while let Type::Sig(inner, _) = a {
                                    a = inner;
                                }
                                if matches!(a, Type::Var(v, _) if *v == tv.name)
                                    && !super::derive::mentions(&g, &tv.name)
                                {
                                    rep_ast = *g;
                                } else {
                                    return None;
                                }
                            }
                            _ => return None,
                        }
                    }
                    Some(rep_ast)
                };
                // A synonym left partially applied by the reduction (`StParser Int`) is expanded.
                let partial_synonym = |t: &Type| {
                    let (mut head, mut nargs) = (t, 0);
                    while let Type::App(f, _) = head {
                        head = f;
                        nargs += 1;
                    }
                    matches!(head, Type::Con(q, _) if self.env.synonyms.get(&self.resolve_type(&super::expr::qkey(q))).is_some_and(|s| (s.nparams as usize) > nargs))
                };
                let Some(rep_ast) = eta_reduce(field_ty.clone())
                    .filter(|t| !partial_synonym(t))
                    .or_else(|| eta_reduce(super::derive::expand_synonyms(self, &field_ty, 0)))
                else {
                    continue;
                };
                let (tvs_len, heads, ctx, deferred_rep) = if let Some((sd_arg, sd_ctx, defining)) = standalone {
                    let saved_mod = std::mem::replace(&mut self.module, defining.to_string());
                    let mut rep_tvs = kept.clone();
                    let rep_template_res = self.convert_type(&rep_ast, &mut rep_tvs);
                    self.module = saved_mod;
                    let rep_template = rep_template_res?;
                    let mut tvs = Vec::new();
                    let converted = self.convert_type(sd_arg, &mut tvs)?;
                    let head = self.normalize(&converted);
                    let mut pre: Vec<Ty> = Vec::with_capacity(pre_args.len());
                    for t in &pre_args {
                        pre.push(self.convert_type(t, &mut tvs)?);
                    }
                    let head_app_args: Vec<Ty> = head.split_apps().1.into_iter().cloned().collect();
                    let rep = if head_app_args.len() >= kept.len() {
                        let base = subst_gen(&rep_template, &head_app_args[..kept.len()]);
                        Ty::apps(base, head_app_args[kept.len()..].to_vec())
                    } else {
                        let mut sub_args = head_app_args;
                        while sub_args.len() < kept.len() {
                            let idx = tvs.len() as u32;
                            tvs.push(format!("$gnd{idx}"));
                            sub_args.push(Ty::Gen(idx));
                        }
                        subst_gen(&rep_template, &sub_args)
                    };
                    let mut ctx = Vec::new();
                    for c in sd_ctx {
                        ctx.extend(self.convert_context_item(c, &mut tvs)?);
                    }
                    let mut ctx_args = pre.clone();
                    ctx_args.push(rep);
                    let rep_pred = Pred { class: cls_name.clone(), args: ctx_args };
                    let mut heads = pre;
                    heads.push(head);
                    (tvs.len(), heads, ctx, Some(rep_pred))
                } else {
                    let mut tvs = kept.clone();
                    let rep = self.convert_type(&rep_ast, &mut tvs)?;
                    let mut pre: Vec<Ty> = Vec::with_capacity(pre_args.len());
                    for t in &pre_args {
                        pre.push(self.convert_type(t, &mut tvs)?);
                    }
                    let head_args: Vec<Ty> = (0..kept.len() as u32).map(Ty::Gen).collect();
                    let head = Ty::apps(Ty::Con(format!("{}.{}", self.module, dd.name)), head_args);
                    let mut ctx_args = pre.clone();
                    ctx_args.push(rep);
                    let mut heads = pre;
                    heads.push(head);
                    let rep_pred = Pred { class: cls_name.clone(), args: ctx_args };
                    if rep_pred.args.iter().any(ty_has_gen) {
                        (tvs.len(), heads, vec![rep_pred], None)
                    } else {
                        (tvs.len(), heads, Vec::new(), Some(rep_pred))
                    }
                };
                self.check_duplicate_instance(&cls_name, &heads, &[], &[], declared)?;
                let earlier = self.prior_instance(&cls_name, &heads, &[], &[], &ctx, declared);
                let replacing_dict = earlier.map(|i| self.env.instances[i].dict.clone());
                self.check_fundep_consistency(&cls_name, &heads, tvs_len as u32, &[], &[], replacing_dict.as_deref())?;
                let dict = match earlier {
                    Some(i) => { self.dict_counter += 1; self.env.instances.remove(i).dict },
                    None => self.fresh_derived_dict("GND", &cls_name, &dd.name),
                };
                declared.insert(dict.clone(), Some(dd.loc));
                let is_orphan = InstInfo::compute_is_orphan(&dict, &cls_name, &heads, &[], Some(&self.env.families));
                self.env.instances.push(InstInfo {
                    class: cls_name.clone(),
                    nvars: tvs_len as u32,
                    ctx: ctx.clone(),
                    head: heads.clone(),
                    dict: dict.clone(),
                    kinds: Vec::new(),
                    var_kinds: Vec::new(),
                    is_safe_compiled: self.safe_mode == crate::syntax::extensions::SafeMode::Safe,
                    overlap: if self.overlapping_instances { OverlapMode::Overlaps } else { OverlapMode::None },
                    is_orphan,
                });
                let rep_args = deferred_rep.as_ref().map_or_else(|| ctx[0].args.clone(), |p| p.args.clone());
                self.derive_assoc_types(&cls_name, &heads, &rep_args, tvs_len as u32);
                let rep_pred = deferred_rep.unwrap_or_else(|| ctx[0].clone());
                pending.push(PendingNewtypeBody {
                    dict,
                    class: cls_name,
                    head: heads,
                    nvars: tvs_len as u32,
                    ctx,
                    rep_pred,
                    check_coercible: standalone.is_some(),
                    loc: dd.loc,
                });
            }
        }
        Ok(())
    }

    fn first_type_synonym_family(&self, ty: &Ty) -> Option<String> {
        match ty.strip_kind_sig() {
            Ty::Con(c) => self.env.families.get(c).is_some_and(|f| !f.data).then(|| c.clone()),
            Ty::App(f, a) => self.first_type_synonym_family(f).or_else(|| self.first_type_synonym_family(a)),
            Ty::Forall(_, _, b) | Ty::ForallVis(_, b) | Ty::Qual(_, b) => self.first_type_synonym_family(b),
            _ => None,
        }
    }

    fn register_patsyn_req(&mut self, names: &[String], ty: &Type, loc: Loc) {
        fn collect_gens(ty: &Ty, out: &mut HashSet<u32>) {
            match ty {
                Ty::Gen(i) => { out.insert(*i); }
                Ty::App(f, a) => { collect_gens(f, out); collect_gens(a, out); }
                Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
                    for p in ps {
                        for a in &p.args {
                            collect_gens(a, out);
                        }
                    }
                    collect_gens(b, out);
                }
                Ty::ForallVis(_, b) => collect_gens(b, out),
                _ => {}
            }
        }
        let mut cur = ty;
        let mut tvs: Vec<String> = Vec::new();
        if let Type::Forall { binders, body, .. } = cur {
            for b in binders {
                if !tvs.contains(&b.name) {
                    tvs.push(b.name.clone());
                }
            }
            cur = body;
        }
        let Type::Qual(req_cs, after_req) = cur else { return };
        let req_cs: Vec<&Type> = req_cs
            .iter()
            .filter(|c| !matches!(c, Type::Con(q, _) if q.name == "()") && !matches!(c, Type::Tuple(v, _) if v.is_empty()))
            .collect();
        if req_cs.is_empty() {
            return;
        }
        let mut body = after_req.as_ref();
        loop {
            match body {
                Type::Forall { body: b, .. } | Type::Qual(_, b) | Type::Fun(_, b) | Type::MultFun(_, _, b) => {
                    body = b;
                }
                _ => break,
            }
        }
        let saved_loc = self.loc;
        self.loc = loc;
        let mut preds = Vec::new();
        let mut ok = true;
        for c in req_cs {
            match self.convert_context_item(c, &mut tvs) {
                Ok(ps) => preds.extend(ps),
                Err(_) => {
                    ok = false;
                    break;
                }
            }
        }
        let res_ty = if ok { self.convert_type(body, &mut tvs).ok() } else { None };
        self.loc = saved_loc;
        let Some(res_ty) = res_ty else { return };
        let mut res_gens = HashSet::new();
        collect_gens(&res_ty, &mut res_gens);
        preds.retain(|p| {
            let mut pg = HashSet::new();
            for a in &p.args {
                collect_gens(a, &mut pg);
            }
            pg.is_subset(&res_gens)
        });
        if preds.is_empty() {
            return;
        }
        let scheme = Scheme {
            nvars: tvs.len() as u32,
            preds,
            ty: res_ty,
            names: tvs,
            visible: Vec::new(),
            lifted_vars: Vec::new(),
        };
        for name in names {
            self.env.patsyn_req.insert(format!("{}.{name}", self.module), scheme.clone());
        }
    }

    /// The associated type instances of a newtype-derived or via-derived instance: each of the
    /// class's associated type families at the instance head is that family at the
    /// representation (`Model Int = Model (SelfModel Int)`, vector's tests), as GHC derives them.
    fn derive_assoc_types(&mut self, class: &str, head: &[Ty], rep: &[Ty], nvars: u32) {
        let families: Vec<(String, Vec<Option<usize>>)> = self
            .env
            .families
            .iter()
            .filter(|(_, f)| !f.data && f.assoc_class.as_deref() == Some(class))
            .filter_map(|(name, f)| Some((name.clone(), f.assoc_params.clone()?)))
            .collect();
        for (name, params) in families {
            // A parameter the instance does not supply leaves the equation unknown.
            if params.iter().flatten().any(|&i| i >= head.len() || i >= rep.len()) {
                continue;
            }
            let mut extra = nvars;
            let mut lhs = Vec::with_capacity(params.len());
            let mut rhs = Vec::with_capacity(params.len());
            for p in &params {
                match p.and_then(|i| Some((head.get(i)?, rep.get(i)?))) {
                    Some((h, r)) => {
                        lhs.push(h.clone());
                        rhs.push(r.clone());
                    }
                    None => {
                        lhs.push(Ty::Gen(extra));
                        rhs.push(Ty::Gen(extra));
                        extra += 1;
                    }
                }
            }
            // The family not at the derived type (`F x` of `deriving (C Bool)`) is no equation.
            if lhs == rhs {
                continue;
            }
            let eqn = super::env::FamEqn {
                nvars: extra,
                kinds: vec![None; lhs.len()],
                args: lhs,
                rhs: Ty::apps(Ty::Con(name.clone()), rhs),
                default: false,
                var_kinds: Vec::new(),
                implicit_kinds: Vec::new(),
            };
            if let Some(info) = self.env.families.get_mut(&name) {
                if !info.equations.iter().any(|q| q.args == eqn.args && q.rhs == eqn.rhs) {
                    info.equations.push(eqn);
                }
            }
        }
    }

    /// Emits the dictionary body for a `deriving newtype` / `deriving via` instance by solving
    /// its representation constraint from the instance context and, when the class has
    /// superclasses, assembling a fresh dictionary whose superclass slots use the derived
    /// type's own superclass instances rather than the representation's.
    fn standalone_newtype_body(&mut self, pending: PendingNewtypeBody) -> TR<()> {
        self.loc = pending.loc;
        let skolems: Vec<Ty> = (0..pending.nvars)
            .map(|i| self.metas.fresh_skolem(&format!("nt{i}")))
            .collect();
        let params: Vec<String> = (0..pending.ctx.len()).map(|_| self.fresh_name("gd")).collect();
        let givens_len = self.givens.len();
        for (p, d) in pending.ctx.iter().zip(&params) {
            let pred = super::types::subst_gen_pred(p, &skolems);
            self.add_given(Given { pred, ev: Core::Var(d.clone()) });
        }
        if pending.check_coercible {
            if let (Some(head_last), Some(rep_last)) = (pending.head.last(), pending.rep_pred.args.last()) {
                let eta = self.constructor_class_arity(&pending.class);
                let extra: Vec<Ty> = (0..eta)
                    .map(|i| self.metas.fresh_skolem(&format!("vk{i}")))
                    .collect();
                let lhs = Ty::apps(subst_gen(head_last, &skolems), extra.clone());
                let rhs = Ty::apps(subst_gen(rep_last, &skolems), extra);
                let coerce_pred = Pred {
                    class: "GHC.Types.Coercible".into(),
                    args: vec![rhs.clone(), lhs.clone()],
                };
                let cev = self.fresh_name("nc");
                let coerce_ok = self.with_speculative(|tc| {
                    tc.with_recovery_scope(|tc| {
                        let (_, res) = tc.solve(vec![Wanted {
                            pred: coerce_pred,
                            ev: cev,
                            loc: pending.loc,
                            origin: super::WantedOrigin::Other,
                        }])?;
                        if res.is_empty() {
                            Ok(())
                        } else {
                            Err(TcError { loc: pending.loc, msg: String::new() })
                        }
                    })
                });
                if coerce_ok.is_err() {
                    self.givens.truncate(givens_len);
                    let r_show = self.show(&rhs);
                    let l_show = self.show(&lhs);
                    return Err(TcError {
                        loc: pending.loc,
                        msg: format!(
                            "Couldn't match representation of type ‘{r_show}’ with that of ‘{l_show}’\n  arising from the ‘deriving’ clause for ‘{}’",
                            super::types::unqualify(&pending.class),
                        ),
                    });
                }
            }
        }
        let wanted_pred = super::types::subst_gen_pred(&pending.rep_pred, &skolems);
        let ev = self.fresh_name("nd");
        let outer_wanted = std::mem::take(&mut self.wanted);
        let solved = self.solve(vec![Wanted {
            pred: wanted_pred,
            ev: ev.clone(),
            loc: pending.loc,
            origin: super::WantedOrigin::Other,
        }]);
        self.wanted = outer_wanted;
        let (binds, residual) = match solved {
            Ok(res) => res,
            Err(e) => {
                self.givens.truncate(givens_len);
                return Err(e);
            }
        };
        if let Some(w) = residual.first() {
            self.givens.truncate(givens_len);
            let p = self.metas_zonk_pred(&w.pred);
            return Err(TcError {
                loc: w.loc,
                msg: format!(
                    "No instance for ‘{}’ arising from a ‘deriving’ clause",
                    self.show_pred(&p)
                ),
            });
        }

        let cls_info = self.env.classes.get(&pending.class).cloned();
        let mut dict_expr = Core::Var(ev.clone());
        if let Some(info) = cls_info {
            if info.nparams as usize == pending.head.len()
                && info.nparams as usize == pending.rep_pred.args.len()
            {
                let rep_head_skols: Vec<Ty> =
                    pending.rep_pred.args.iter().map(|t| subst_gen(t, &skolems)).collect();
                let target_head_skols: Vec<Ty> =
                    pending.head.iter().map(|t| subst_gen(t, &skolems)).collect();
                let open_given = self.has_open_coercible_given();
                for (mname, mscheme) in &info.methods {
                    if (mscheme.nvars as usize) < (info.nparams as usize) {
                        continue;
                    }
                    let m_extra = mscheme.nvars as usize - info.nparams as usize;
                    let mskols: Vec<Ty> = (0..m_extra)
                        .map(|i| self.metas.fresh_skolem(&format!("nm{i}")))
                        .collect();
                    let mut rep_sub = rep_head_skols.clone();
                    let mut head_sub = target_head_skols.clone();
                    rep_sub.extend(mskols.iter().cloned());
                    head_sub.extend(mskols);
                    let mut rep_mty = subst_gen(&mscheme.ty, &rep_sub);
                    let mut head_mty = subst_gen(&mscheme.ty, &head_sub);
                    if mscheme.preds.len() > 1 {
                        let rep_ps: Vec<Pred> = mscheme.preds[1..]
                            .iter()
                            .map(|p| super::types::subst_gen_pred(p, &rep_sub))
                            .collect();
                        let head_ps: Vec<Pred> = mscheme.preds[1..]
                            .iter()
                            .map(|p| super::types::subst_gen_pred(p, &head_sub))
                            .collect();
                        rep_mty = Ty::Qual(rep_ps, std::rc::Rc::new(rep_mty));
                        head_mty = Ty::Qual(head_ps, std::rc::Rc::new(head_mty));
                    }
                    let ok = match self.check_coercible(&rep_mty, &head_mty) {
                        super::solve::CoerceResult::Solved => true,
                        super::solve::CoerceResult::Defer => open_given,
                        super::solve::CoerceResult::Fail(_) => false,
                    };
                    if !ok {
                        self.givens.truncate(givens_len);
                        let r_show = self.show(&rep_mty);
                        let l_show = self.show(&head_mty);
                        return Err(TcError {
                            loc: pending.loc,
                            msg: format!(
                                "Couldn't match representation of type ‘{r_show}’ with that of ‘{l_show}’\n  arising from the coercion of the method ‘{}’ in the ‘deriving’ clause for ‘{}’",
                                super::types::unqualify(mname),
                                super::types::unqualify(&pending.class),
                            ),
                        });
                    }
                }
            }
            let nsupers = info.supers.len();
            let nmethods = info.methods.len();
            let total_fields = nsupers + nmethods;
            if nsupers > 0 && info.nparams as usize == pending.head.len() {
                let head_skolems: Vec<Ty> = pending.head.iter().map(|t| subst_gen(t, &skolems)).collect();
                let mut fields: Vec<Core> = Vec::with_capacity(total_fields);
                for (sup_idx, sup) in info.supers.iter().enumerate() {
                    let sup_pred = super::types::subst_gen_pred(sup, &head_skolems);
                    let sup_ev = self.fresh_name("nsup");
                    let sup_res = self.with_speculative(|tc| {
                        tc.with_recovery_scope(|tc| {
                            let (sup_binds, sup_res_list) = tc.solve(vec![Wanted {
                                pred: sup_pred,
                                ev: sup_ev.clone(),
                                loc: pending.loc,
                                origin: super::WantedOrigin::Other,
                            }])?;
                            if sup_res_list.is_empty() {
                                Ok(sup_binds)
                            } else {
                                Err(TcError { loc: pending.loc, msg: String::new() })
                            }
                        })
                    });
                    match sup_res {
                        Ok(sup_binds) => {
                            fields.push(super::expr::wrap_let(sup_binds, Core::Var(sup_ev)));
                        }
                        Err(_) => {
                            let mut fresh = || self.fresh_name("ns");
                            fields.push(super::select_field(
                                Core::Var(ev.clone()),
                                &info.dict_con,
                                total_fields,
                                sup_idx,
                                &mut fresh,
                            ));
                        }
                    }
                }
                for m_idx in 0..nmethods {
                    let mut fresh = || self.fresh_name("nm");
                    fields.push(super::select_field(
                        Core::Var(ev.clone()),
                        &info.dict_con,
                        total_fields,
                        nsupers + m_idx,
                        &mut fresh,
                    ));
                }
                dict_expr = Core::Con(info.dict_con, fields);
            }
        }

        self.givens.truncate(givens_len);
        let mut body = super::expr::wrap_let(binds, dict_expr);
        for p in params.into_iter().rev() {
            body = Core::Lam(p, Box::new(body));
        }
        self.out.push(TopBind { name: pending.dict, body });
        Ok(())
    }

    /// Generated instances for `deriving` clauses; see `derive`.
    fn derive_instances(&mut self, dd: &DataDecl) -> TR<Vec<Decl>> {
        super::derive::derive_instances(self, dd)
    }

    /// `deriving instance C (T ..)`: the stock instance for `T`, generated from its declaration
    /// (possibly in another module, whose names are then resolved in that module).
    /// The data type that a data family instance type reduces to, if it is one.
    fn family_representation(&mut self, t: &Type) -> Option<String> {
        let mut tvs = Vec::new();
        let ty = self.convert_type(t, &mut tvs).ok()?;
        let reduced = self.normalize(&ty);
        if let Some(rep) = self.partial_family_rep(&reduced) {
            return self.env.data_decls.contains_key(&rep).then_some(rep);
        }
        match reduced.split_apps().0 {
            Ty::Con(c) if self.env.data_decls.contains_key(c) => Some(c.clone()),
            _ => None,
        }
    }

    /// Checks that a standalone deriving instance head is well-kinded and fully saturated to
    /// `Constraint` (rejecting e.g. `deriving instance Ord Wrap` where `Wrap :: k -> *`, `[GHC-83865]`).
    fn check_standalone_head_kind(&mut self, sd: &crate::syntax::ast::StandaloneDeriving) -> TR<()> {
        use super::kinds::{show as show_kind, Kind};
        if sd.unboxed_head {
            return Ok(());
        }
        let mut tvs = Vec::new();
        let ty = self.convert_type(&sd.head, &mut tvs)?;
        let (head_con, _) = ty.split_apps();
        let Ty::Con(cls_name) = head_con else {
            return Ok(());
        };
        if !self.env.classes.contains_key(cls_name) || self.lookup_tycon_kind(cls_name).is_none() {
            return Ok(());
        }
        let mut ctx_preds = Vec::new();
        for c in &sd.context {
            if let Ok(ps) = self.convert_context_item(c, &mut tvs) {
                ctx_preds.extend(ps);
            }
        }
        let skolems: Vec<Ty> = (0..tvs.len()).map(|_| self.metas.fresh_skolem("sdk")).collect();
        let mut skol_kinds: HashMap<u32, Kind> = HashMap::new();
        for p in &ctx_preds {
            if self.env.classes.contains_key(&p.class) || self.kinds.tycons.contains_key(&p.class) {
                let t = p.args.iter().fold(Ty::con(&p.class), |f, a| Ty::app(f, subst_gen(a, &skolems)));
                let _ = self.infer_ty_kind(&t, &mut skol_kinds);
            }
        }
        let inst_ty = subst_gen(&ty, &skolems);
        let res_k = self.check_ty_kind(&inst_ty, &mut skol_kinds, sd.loc)?;
        let pruned = self.kinds.zonk(&res_k);
        let is_constraint = matches!(&pruned, Kind::Con(c) if c == "GHC.Types.Constraint" || c == "Constraint")
            || matches!(&pruned, Kind::App(f, _) if matches!(f.as_ref(), Kind::Con(c) if c == "GHC.Prim.CONSTRAINT" || c == "GHC.Types.CONSTRAINT"));
        if !is_constraint {
            let constraint_k = Kind::Con("GHC.Types.Constraint".into());
            if self.kinds.unify(&res_k, &constraint_k).is_err() {
                let shown = show_kind(&self.kinds.zonk(&res_k));
                return Err(TcError {
                    loc: sd.loc,
                    msg: format!(
                        "Kind mismatch in standalone deriving instance ‘{}’: expected kind ‘Constraint’, but got ‘{shown}’",
                        self.show(&ty)
                    ),
                });
            }
        }
        Ok(())
    }

    fn check_ty_kind(&mut self, ty: &Ty, skol_kinds: &mut HashMap<u32, super::kinds::Kind>, loc: Loc) -> TR<super::kinds::Kind> {
        use super::kinds::{show as show_kind, Kind};
        let ty = self.metas.zonk(ty);
        if let Some((inner, k)) = ty.as_kind_sig() {
            let inferred = self.check_ty_kind(inner, skol_kinds, loc)?;
            if let Some(explicit) = self.ty_to_kind(k) {
                if self.kinds.unify(&inferred, &explicit).is_err() {
                    let shown_inferred = show_kind(&self.kinds.zonk(&inferred));
                    let shown_explicit = show_kind(&self.kinds.zonk(&explicit));
                    return Err(TcError {
                        loc,
                        msg: format!(
                            "Kind mismatch in standalone deriving instance: expected kind ‘{shown_explicit}’, but ‘{}’ has kind ‘{shown_inferred}’",
                            self.show(inner)
                        ),
                    });
                }
                return Ok(self.kinds.zonk(&inferred));
            }
            return Ok(inferred);
        }
        match &ty {
            Ty::Con(c) => {
                if let Some(rest) = c.strip_prefix('#') {
                    return Ok(if rest.starts_with('"') {
                        Kind::Con("GHC.Types.Symbol".into())
                    } else if rest.starts_with('\'') {
                        Kind::Con("GHC.Types.Char".into())
                    } else {
                        Kind::Con("GHC.Num.Integer.Natural".into())
                    });
                }
                if let Some(k) = self.lookup_tycon_kind(c) {
                    return Ok(self.kinds.instantiate(&k, &mut Vec::new()));
                }
                Ok(self.kinds.fresh())
            }
            Ty::App(f, a) => {
                if let Some((x, y)) = ty.as_fun() {
                    let kx = self.check_ty_kind(x, skol_kinds, loc)?;
                    let ky = self.check_ty_kind(y, skol_kinds, loc)?;
                    for (arg_ty, arg_k) in [(x, kx), (y, ky)] {
                        let p = self.kinds.zonk(&arg_k);
                        let is_ty = matches!(&p, Kind::Star)
                            || matches!(&p, Kind::App(hf, _) if matches!(hf.as_ref(), Kind::Con(c) if c == "GHC.Prim.TYPE" || c == "GHC.Types.TYPE"));
                        if !is_ty && self.kinds.unify(&arg_k, &Kind::Star).is_err() {
                            let shown = show_kind(&self.kinds.zonk(&arg_k));
                            return Err(TcError {
                                loc,
                                msg: format!(
                                    "Expected a type, but ‘{}’ has kind ‘{shown}’",
                                    self.show(arg_ty)
                                ),
                            });
                        }
                    }
                    return Ok(Kind::Star);
                }
                let kf = self.check_ty_kind(f, skol_kinds, loc)?;
                let kf = self.kinds.instantiate_forall(&kf);
                let ka = self.check_ty_kind(a, skol_kinds, loc)?;
                let r = self.kinds.fresh();
                let expected = Kind::Arr(std::rc::Rc::new(ka.clone()), std::rc::Rc::new(r.clone()));
                if self.kinds.unify(&kf, &expected).is_err() {
                    let shown_f = show_kind(&self.kinds.zonk(&kf));
                    let shown_a = show_kind(&self.kinds.zonk(&ka));
                    return Err(TcError {
                        loc,
                        msg: format!(
                            "Kind mismatch in standalone deriving instance: cannot apply ‘{}’ (kind ‘{shown_f}’) to ‘{}’ (kind ‘{shown_a}’)",
                            self.show(f),
                            self.show(a)
                        ),
                    });
                }
                Ok(r)
            }
            Ty::Skol(id, _) => {
                if let Some(k) = skol_kinds.get(id) {
                    return Ok(k.clone());
                }
                let k = self.kinds.fresh();
                skol_kinds.insert(*id, k.clone());
                Ok(k)
            }
            Ty::Qual(_, _) | Ty::Forall(_, _, _) | Ty::ForallVis(_, _) => Ok(Kind::Star),
            Ty::Meta(_) | Ty::Gen(_) | Ty::Bound(_) => Ok(self.kinds.fresh()),
        }
    }

    fn standalone_derive(
        &mut self,
        sd: &crate::syntax::ast::StandaloneDeriving,
        declared: &mut HashMap<String, Option<Loc>>,
        pending: &mut Vec<PendingNewtypeBody>,
    ) -> TR<Vec<Decl>> {
        use crate::syntax::ast::{Deriving, Strategy, Type};
        let (cls, arg) = match &sd.head {
            Type::App(c, a) => (c.as_ref().clone(), a.as_ref().clone()),
            _ => return self.err("Malformed standalone deriving declaration"),
        };
        // Typeable instances are built directly by the constraint solver for every type
        // constructor; explicit `deriving instance Typeable T` / `deriving stock instance Typeable T`
        // declarations are accepted as no-ops (matching GHC).
        if matches!(sd.strategy, None | Some(Strategy::Stock))
            && sd.via.is_none()
            && matches!(&cls, Type::Con(q, _) if super::derive::is_typeable_qname(&self.module, q))
        {
            return Ok(Vec::new());
        }
        self.check_standalone_head_kind(sd)?;
        let mut head = &arg;
        while let Type::App(f, _) = head {
            head = f;
        }
        let tycon = match head {
            Type::Con(q, _) => match &q.qual {
                Some(m) => format!("{m}.{}", q.name),
                None => format!("{}.{}", self.module, q.name),
            },
            Type::Tuple(elems, _) => format!("Builtin.({})", ",".repeat(elems.len().saturating_sub(1))),
            // Lists are built in: their Generic instances are derived from a declaration written
            // here; their other instances are written in the libraries.
            Type::List(..) => {
                if !matches!(&cls, Type::Con(q, _) if q.name == "Generic" || q.name == "Generic1") {
                    return Ok(Vec::new());
                }
                "Builtin.[]".to_string()
            }
            // Unboxed tuples and sums: only Template Haskell's `Lift` derives instances for them,
            // which need Template Haskell to be used.
            _ if !matches!(&cls, Type::Con(q, _) if super::derive::is_stock(&q.name)) => return Ok(Vec::new()),
            _ => return self.err("Malformed standalone deriving declaration"),
        };
        // Unit and tuples are built in: their declaration is written here, so the stock
        // instance is generated for them as for any type. Lists keep their instances in Base.
        if let Some(occ) = tycon.strip_prefix("Builtin.") {
            use crate::syntax::ast::{ConDecl, ConFields, Field, Loc, TyVarBind};
            if occ == "[]" {
                let at = Loc { line: 0, col: 0 };
                let a = crate::syntax::ast::Type::Var("a".into(), at);
                let con = |name: &str, fields: Vec<Field>, infix: bool| ConDecl {
                    name: name.to_string(),
                    exist: Vec::new(),
                    context: Vec::new(),
                    fields: ConFields::Positional(fields),
                    gadt_result: None,
                    gadt_forall: false,
                    infix,
                    loc: at,
                };
                let synthetic = DataDecl {
                    newtype: false,
                    type_data: false,
                    context: Vec::new(),
                    name: "[]".to_string(),
                    tyvars: vec![TyVarBind { name: "a".into(), kind: None, inferred: false }],
                    kind_sig: None,
                    erased_kind_variables: Vec::new(),
                    cons: vec![
                        con("[]", Vec::new(), false),
                        con(
                            ":",
                            vec![
                                Field { ty: a.clone(), strict: false, mult: None },
                                Field { ty: crate::syntax::ast::Type::List(Box::new(a), at), strict: false, mult: None },
                            ],
                            true,
                        ),
                    ],
                    deriving: vec![Deriving { loc: sd.loc, strategy: sd.strategy.clone(), classes: vec![cls], via: None }],
                    loc: sd.loc,
                };
                let here = std::mem::replace(&mut self.module, "Builtin".to_string());
                let derived = self.derive_instances(&synthetic);
                self.module = here;
                return Ok(derived?
                    .into_iter()
                    .map(|d| match d {
                        Decl::Instance(mut id) => {
                            id.context = sd.context.clone();
                            id.head = sd.head.clone();
                            Decl::Instance(id)
                        }
                        other => other,
                    })
                    .collect());
            }
            if !(occ == "()" || occ.starts_with("(,")) {
                return Ok(Vec::new());
            }
            let arity = if occ == "()" { 0 } else { occ.matches(',').count() + 1 };
            let tyvars: Vec<TyVarBind> = (0..arity)
                .map(|i| TyVarBind { name: format!("t{i}"), kind: None, inferred: false })
                .collect();
            let field_types: Vec<Field> = (0..arity)
                .map(|i| Field {
                    ty: crate::syntax::ast::Type::Var(format!("t{i}"), Loc { line: 0, col: 0 }),
                    strict: false,
                    mult: None,
                })
                .collect();
            let synthetic = DataDecl {
                newtype: false,
                type_data: false,
                context: Vec::new(),
                name: occ.to_string(),
                tyvars,
                kind_sig: None,
                erased_kind_variables: Vec::new(),
                cons: vec![ConDecl {
                    name: occ.to_string(),
                    exist: Vec::new(),
                    context: Vec::new(),
                    fields: ConFields::Positional(field_types),
                    gadt_result: None,
                    gadt_forall: false,
                    infix: false,
                    loc: Loc { line: 0, col: 0 },
                }],
                deriving: vec![Deriving { loc: sd.loc, strategy: sd.strategy.clone(), classes: vec![cls], via: sd.via.clone() }],
                loc: sd.loc,
            };
            let via_newtype = if sd.via.is_some() {
                self.register_newtype_deriving(&synthetic, Some((&arg, &sd.context, "Builtin")), declared, pending)
            } else {
                Ok(())
            };
            let here = std::mem::replace(&mut self.module, "Builtin".to_string());
            let derived = via_newtype.and_then(|_| self.derive_instances(&synthetic));
            self.module = here;
            return Ok(derived?
                .into_iter()
                .map(|d| match d {
                    Decl::Instance(mut id) => {
                        id.context = sd.context.clone();
                        id.head = sd.head.clone();
                        Decl::Instance(id)
                    }
                    other => other,
                })
                .collect());
        }
        // A data family instance: the declaration is the representation type the family reduces to.
        let tycon = if self.env.data_decls.contains_key(&tycon) {
            tycon
        } else {
            self.family_representation(&arg).unwrap_or(tycon)
        };
        let Some((defining, dd)) = self.env.data_decls.get(&tycon).cloned() else {
            return self.err(format!("Cannot derive an instance for ‘{}’: its declaration is not known", super::types::unqualify(&tycon)));
        };
        let synthetic = DataDecl {
            deriving: vec![Deriving { loc: sd.loc, strategy: sd.strategy.clone(), classes: vec![cls], via: sd.via.clone() }],
            loc: sd.loc,
            ..dd
        };
        // A newtype's class instance by newtype deriving (no generated code).
        let via_newtype = self.register_newtype_deriving(&synthetic, Some((&arg, &sd.context, &defining)), declared, pending);
        // The constructors and the instance head are named in the declaring module.
        let here = std::mem::replace(&mut self.module, defining);
        let derived = via_newtype.and_then(|_| self.derive_instances(&synthetic));
        self.module = here;
        // A standalone deriving declaration states its own context and head; the inferred ones
        // of a stock deriving clause do not apply.
        Ok(derived?
            .into_iter()
            .map(|d| match d {
                Decl::Instance(mut id) => {
                    id.context = sd.context.clone();
                    id.head = sd.head.clone();
                    Decl::Instance(id)
                }
                other => other,
            })
            .collect())
    }
    /// Validates a `type role T r1 ... rn` declaration against inferred roles:
    /// `Phantom < Representational < Nominal`; an explicit role cannot weaken an inferred role.
    fn check_role_annotation(
        &self,
        key: &str,
        short_name: &str,
        roles: &[crate::syntax::ast::Role],
        loc: Loc,
    ) -> TR<()> {
        use crate::syntax::ast::Role;
        let rank = |r: Role| -> u8 {
            match r {
                Role::Phantom => 0,
                Role::Representational => 1,
                Role::Nominal => 2,
                Role::Infer => 3,
            }
        };
        let show_role = |r: Role| -> &'static str {
            match r {
                Role::Phantom => "phantom",
                Role::Representational => "representational",
                Role::Nominal => "nominal",
                Role::Infer => "_",
            }
        };
        // Abstract datatypes in `.hs-boot` files may declare any role (checked against `.hs`).
        if let Some(tc) = self.env.tycons.get(key) {
            if tc.is_boot_abstract {
                return Ok(());
            }
        }
        let is_class_or_family = self.env.classes.contains_key(key) || self.env.families.contains_key(key);
        for (idx, &decl_role) in roles.iter().enumerate() {
            if decl_role == Role::Infer {
                continue;
            }
            let inferred = if is_class_or_family {
                Role::Nominal
            } else {
                let mut visiting = HashSet::new();
                visiting.insert((key.to_string(), idx));
                self.infer_tycon_param_role(key, idx, &mut visiting)
            };
            if rank(decl_role) < rank(inferred) {
                return Err(TcError {
                    loc,
                    msg: format!(
                        "Role mismatch on variable {} of ‘{short_name}’:\n  Annotation says {} but role {} is required",
                        idx + 1,
                        show_role(decl_role),
                        show_role(inferred),
                    ),
                });
            }
        }
        Ok(())
    }
}

struct PendingNewtypeBody {
    dict: String,
    class: String,
    head: Vec<Ty>,
    nvars: u32,
    ctx: Vec<Pred>,
    rep_pred: Pred,
    check_coercible: bool,
    loc: Loc,
}

fn check_type_synonym_cycles(module: &str, decls: &[Decl]) -> TR<()> {
    let synonyms: Vec<_> = decls.iter().filter_map(|decl| match decl {
        Decl::TypeSyn { name, rhs, loc, .. } => Some((name.as_str(), rhs, *loc)),
        _ => None,
    }).collect();
    if synonyms.is_empty() {
        return Ok(());
    }
    let names: HashMap<_, _> = synonyms.iter().enumerate().map(|(i, (name, _, _))| (*name, i)).collect();
    fn dependencies(ty: &Type, module: &str, names: &HashMap<&str, usize>, out: &mut Vec<usize>) {
        let mut add = |ty: &Type| dependencies(ty, module, names, out);
        match ty {
            Type::Con(q, _) if q.qual.as_deref() == Some(module) => {
                if let Some(&index) = names.get(q.name.as_str()) {
                    out.push(index);
                }
            }
            Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
                add(a);
                add(b);
            }
            Type::MultFun(m, a, b) => {
                add(m);
                add(a);
                add(b);
            }
            Type::List(t, _) => add(t),
            Type::Tuple(ts, _) => ts.iter().for_each(add),
            Type::Qual(ctx, body) => {
                ctx.iter().for_each(&mut add);
                add(body);
            }
            Type::Forall { binders, body, .. } => {
                binders.iter().filter_map(|b| b.kind.as_ref()).for_each(&mut add);
                add(body);
            }
            _ => {}
        }
    }
    let edges: Vec<_> = synonyms.iter().map(|(_, rhs, _)| {
        let mut refs = Vec::new();
        dependencies(rhs, module, &names, &mut refs);
        refs.sort_unstable();
        refs.dedup();
        refs
    }).collect();
    if let Some(group) = cyclic_components(&edges).next() {
        let mut msg = "Cycle in type synonym declarations".to_string();
        for &index in &group {
            let (name, _, loc) = synonyms[index];
            msg.push_str(&format!("\n‘{name}’ is declared at line {}, column {}.", loc.line, loc.col));
        }
        return Err(TcError { loc: synonyms[group[0]].2, msg });
    }
    Ok(())
}

fn cyclic_components(edges: &[Vec<usize>]) -> impl Iterator<Item = Vec<usize>> + '_ {
    super::bind::tarjan(edges.len(), edges).into_iter().filter_map(|mut group| {
        if group.len() == 1 && !edges[group[0]].contains(&group[0]) {
            return None;
        }
        group.sort_unstable();
        Some(group)
    })
}

fn standard_instance_argument(ty: &Ty) -> bool {
    let (head, args) = ty.strip_kind_sig().split_apps();
    let mut seen = std::collections::HashSet::new();
    matches!(head, Ty::Con(_))
        && args.iter().all(|arg| matches!(arg.strip_kind_sig(), Ty::Gen(id) if seen.insert(*id)))
}

fn contains_polytype(ty: &Ty) -> bool {
    match ty {
        Ty::Qual(..) | Ty::Forall(..) | Ty::ForallVis(..) => true,
        Ty::App(f, a) => contains_polytype(f) || contains_polytype(a),
        _ => false,
    }
}

fn simple_record_type(ty: &Ty, parameters: u32) -> bool {
    match ty {
        Ty::Con(_) => true,
        Ty::Gen(i) => *i < parameters,
        Ty::App(f, a) => simple_record_type(f, parameters) && simple_record_type(a, parameters),
        _ => false,
    }
}

/// Classes whose parameter has kind `Type -> Type`, derived for a newtype's constructor.
impl Checker {
    /// How many arguments a class's (last) parameter takes, when it is a type constructor
    /// (1 for Functor or Contravariant, 2 for Bifunctor): what a method's type applies it to, or
    /// what a superclass's parameter takes.
    fn constructor_class_arity(&self, cls: &str) -> usize {
        fn applied(t: &Ty, p: u32) -> usize {
            match t {
                Ty::App(f, a) => {
                    let (head, args) = t.split_apps();
                    let here = if matches!(head, Ty::Gen(g) if *g == p) { args.len() } else { 0 };
                    here.max(applied(f, p)).max(applied(a, p))
                }
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                    ps.iter().flat_map(|q| q.args.iter()).map(|x| applied(x, p)).max().unwrap_or(0).max(applied(b, p))
                }
                Ty::ForallVis(_, b) => applied(b, p),
                _ => 0,
            }
        }
        let mut seen = std::collections::HashSet::new();
        let mut todo = vec![cls.to_string()];
        while let Some(c) = todo.pop() {
            if !seen.insert(c.clone()) {
                continue;
            }
            if let Some(ck) = self.kinds.tycons.get(&c) {
                let (params, _) = super::kinds::split_arrows(ck);
                if let Some(last) = params.last() {
                    let k_arity = super::kinds::split_arrows(last).0.len();
                    if k_arity > 0 {
                        return k_arity;
                    }
                }
            }
            if let Some(info) = self.env.classes.get(&c) {
                let p = info.nparams.saturating_sub(1);
                let n = info.methods.iter().map(|(_, m)| applied(&m.ty, p)).max().unwrap_or(0);
                if n > 0 {
                    return n;
                }
                for sup in &info.supers {
                    if sup.args.last() == Some(&Ty::Gen(p)) {
                        todo.push(sup.class.clone());
                    }
                }
            }
            if is_constructor_class(&c) {
                return 1;
            }
        }
        if let Some(ck) = self.kinds.tycons.get(cls) {
            let (params, _) = super::kinds::split_arrows(ck);
            if let Some(target_param) = params.last() {
                return super::kinds::split_arrows(target_param).0.len();
            }
        }
        0
    }
}

fn is_constructor_class(cls: &str) -> bool {
    let short = super::types::unqualify(cls);
    matches!(
        short,
        "Functor" | "Applicative" | "Monad" | "Foldable" | "Traversable" | "Alternative" | "MonadIO"
            | "MonadFail" | "MonadPlus" | "MonadFix"
    )
}

/// The strictness of each field of the constructor with the given position.
impl Minimal {
    fn unknown_method(&self, known: &impl Fn(&str) -> bool) -> Option<(&str, Loc)> {
        match self {
            Self::Method(name, loc) => (!known(name)).then_some((name, *loc)),
            Self::All(items) | Self::Any(items) => items.iter().find_map(|item| item.unknown_method(known)),
        }
    }

    fn is_met(&self, present: &impl Fn(&str) -> bool) -> bool {
        match self {
            Self::Method(name, _) => present(name),
            Self::All(items) => items.iter().all(|item| item.is_met(present)),
            Self::Any(items) => items.iter().any(|item| item.is_met(present)),
        }
    }

    fn missing_methods(&self, present: &impl Fn(&str) -> bool, nested: bool) -> Option<String> {
        let (items, separator) = match self {
            Self::Method(name, _) => return (!present(name)).then(|| format!("‘{name}’")),
            Self::All(items) => (
                items.iter().filter_map(|item| item.missing_methods(present, true)).collect::<Vec<_>>(),
                " and ",
            ),
            Self::Any(items) => (
                items.iter().map(|item| item.missing_methods(present, true)).collect::<Option<Vec<_>>>()?,
                " or ",
            ),
        };
        match items.len() {
            0 => None,
            1 => items.into_iter().next(),
            _ if nested => Some(format!("({})", items.join(separator))),
            _ => Some(items.join(separator)),
        }
    }
}

fn strict_flags(dd: &DataDecl, tag: usize) -> Vec<bool> {
    match dd.cons.get(tag).map(|c| &c.fields) {
        Some(ConFields::Positional(fs)) => fs.iter().map(|f| f.strict).collect(),
        Some(ConFields::Record(groups)) => groups
            .iter()
            .flat_map(|(ns, f)| std::iter::repeat_n(f.strict, ns.len()))
            .collect(),
        None => Vec::new(),
    }
}

/// Splits an instance head `C t1 .. tn` into the class and argument types.
fn instance_head_parts(head: &Type) -> Option<(&Type, Vec<&Type>)> {
    let mut args = Vec::new();
    let mut t = head;
    while let Type::App(f, a) = t {
        args.push(a.as_ref());
        t = f;
    }
    args.reverse();
    Some((t, args))
}

fn head_name(t: &Ty) -> String {
    let (h, _) = t.split_apps();
    match h {
        Ty::Con(c) => super::types::unqualify(c).chars().filter(|c| c.is_alphanumeric()).collect(),
        _ => String::new(),
    }
}

/// Specialises a method's scheme to an instance: the class parameters are replaced by
/// the instance head, and the remaining variables are renumbered from zero.
pub fn instantiate_method(mscheme: &Scheme, nparams: u32, head: &[Ty]) -> Scheme {
    let mut args: Vec<Ty> = head.to_vec();
    let own = mscheme.nvars.saturating_sub(nparams);
    for i in 0..own {
        args.push(Ty::Gen(i));
    }
    let ty = subst_gen(&mscheme.ty, &args);
    // The first predicate is the class itself; it is provided by the instance.
    let preds = mscheme
        .preds
        .iter()
        .skip(1)
        .map(|p| Pred {
            class: p.class.clone(),
            args: p.args.iter().map(|t| subst_gen(t, &args)).collect(),
        })
        .collect();
    Scheme {
        nvars: own,
        names: mscheme.names.iter().skip(nparams as usize).cloned().collect(),
        visible: mscheme.visible.iter().filter_map(|index| index.checked_sub(nparams)).collect(),
        preds,
        ty,
        lifted_vars: mscheme.lifted_vars.iter().filter_map(|index| index.checked_sub(nparams)).collect(),
    }
}


/// How a foreign import's raw result becomes its Haskell value.
#[derive(Clone)]
enum FfiResult {
    Bool,
    Box(String),
}

impl Checker {
    /// The runtime representation or structural kind a kind annotation names (`(a :: TYPE 'IntRep)`,
    /// `(a :: Type)`, `(p :: Constraint)`, `(p :: k -> Constraint)`).
    /// `annotated_rep` of each instance head argument, except kinds annotated on a bare
    /// variable (`(s :: Name)`): `InstInfo::var_kinds` holds those, with synonyms expanded.
    fn head_arg_kinds(
        &mut self,
        class: &str,
        args: &[&Type],
        head: &[Ty],
        var_reps: &[Option<String>],
    ) -> Vec<Option<String>> {
        let class_params = self
            .kinds
            .tycons
            .get(class)
            .map(|k| super::kinds::split_arrows(k).0)
            .unwrap_or_default();
        args.iter()
            .enumerate()
            .map(|(i, a)| {
                if let Some(rep) = self.annotated_rep(a) {
                    let bare_var = matches!(a, Type::Sig(v, _) if matches!(v.as_ref(), Type::Var(..)));
                    if !(bare_var && rep.starts_with("kind:")) {
                        return Some(rep);
                    }
                }
                // Also pick up a concrete RuntimeRep fixed by a `forall (a :: TYPE rep).` binder
                // or context equality (`Int# ~ a => HasHeapRep a`). Only populate `"BoxedRep Lifted"`
                // when the class parameter itself is representation-polymorphic (`TYPE r`), so
                // ordinary lifted classes keep `None` (preserving boot-instance compatibility).
                if let Some(Ty::Gen(v)) = head.get(i) {
                    if let Some(Some(rep)) = var_reps.get(*v as usize) {
                        let class_param_is_rep_poly = class_params.get(i).is_some_and(|pk| {
                            matches!(
                                pk,
                                super::kinds::Kind::App(f, r)
                                    if matches!(f.as_ref(), super::kinds::Kind::Con(n) if n == "GHC.Prim.TYPE" || n == "GHC.Types.TYPE")
                                        && matches!(
                                            r.as_ref(),
                                            super::kinds::Kind::Gen(_)
                                                | super::kinds::Kind::Meta(_)
                                                | super::kinds::Kind::Bound(_)
                                        )
                            )
                        });
                        if rep != "BoxedRep Lifted" || class_param_is_rep_poly {
                            return Some(rep.clone());
                        }
                    }
                }
                None
            })
            .collect()
    }

    fn annotated_rep(&mut self, t: &Type) -> Option<String> {
        let Type::Sig(_, k) = t else { return None };
        fn last(q: &QName) -> String {
            q.name.trim_start_matches('\'').to_string()
        }
        let rep = match k.as_ref() {
            Type::Var(..) => None,
            Type::Con(q, _) if last(q) == "Type" || q.name == "*" || q.name == "★" => {
                let full = global_tycon_name(q);
                if matches!(
                    full.as_str(),
                    "GHC.Types.Type" | "Data.Kind.Type" | "*" | "★" | "Builtin.*" | "Builtin.Type"
                ) || !self.env.synonyms.contains_key(&full)
                {
                    Some("BoxedRep Lifted".into())
                } else {
                    let resolved = self.kind_from_type_in_scope(k, &mut HashMap::new());
                    let zonked = self.kinds.zonk(&resolved);
                    super::kinds::runtime_rep_of_kind(&zonked)
                }
            }
            Type::Con(q, _) if last(q) == "UnliftedType" => Some("BoxedRep Unlifted".into()),
            Type::Con(q, _) if last(q) == "ZeroBitType" => Some("ZeroBitRep".into()),
            Type::App(f, r) if matches!(f.as_ref(), Type::Con(q, _) if last(q) == "TYPE") => match r.as_ref() {
                Type::Var(..) => None,
                Type::Con(q, _) => {
                    let full = global_tycon_name(q);
                    if self.env.synonyms.contains_key(&full) {
                        let resolved = self.kind_from_type_in_scope(k, &mut HashMap::new());
                        let zonked = self.kinds.zonk(&resolved);
                        super::kinds::runtime_rep_of_kind(&zonked)
                    } else {
                        Some(match last(q).as_str() {
                            "LiftedRep" => "BoxedRep Lifted".to_string(),
                            "UnliftedRep" => "BoxedRep Unlifted".to_string(),
                            "ZeroBitRep" => "ZeroBitRep".to_string(),
                            other => other.to_string(),
                        })
                    }
                }
                Type::App(b, l) => match (b.as_ref(), l.as_ref()) {
                    (Type::Con(b, _), Type::Con(l, _)) if last(b) == "BoxedRep" => {
                        Some(format!("BoxedRep {}", last(l)))
                    }
                    _ => {
                        let resolved = self.kind_from_type_in_scope(k, &mut HashMap::new());
                        let zonked = self.kinds.zonk(&resolved);
                        super::kinds::runtime_rep_of_kind(&zonked)
                    }
                },
                _ => None,
            },
            _ => {
                let resolved = self.kind_from_type_in_scope(k, &mut HashMap::new());
                let zonked = self.kinds.zonk(&resolved);
                super::kinds::runtime_rep_of_kind(&zonked)
            }
        };
        rep.or_else(|| self.annotated_kind_name(t).map(|kn| format!("kind:{kn}")))
    }
}

#[cfg(test)]
mod boot_dictionary_tests {
    use super::*;

    #[test]
    fn deriving_names_do_not_replace_a_boot_dictionary_of_another_class() {
        for strategy in ["GND", "Via"] {
            let mut tc = Checker::new();
            tc.module = "A".into();
            tc.dict_counter = 1;
            // The ordinary class GNDScore (or ViaScore) shares the derived-name prefix.
            let reserved = format!("A.$f{strategy}ScoreN_1");
            tc.env.instances.push(InstInfo {
                class: format!("A.{strategy}Score"), nvars: 0, ctx: Vec::new(),
                head: vec![Ty::con("A.N")], dict: reserved.clone(), kinds: Vec::new(), var_kinds: Vec::new(),
                is_safe_compiled: false, overlap: OverlapMode::None, is_orphan: false,
            });
            let fresh = tc.fresh_derived_dict(strategy, "A.Score", "N");
            assert_eq!(fresh, format!("A.$f{strategy}ScoreN_2"));
            assert!(tc.env.instances.has_dict(&reserved));
        }
    }
}

#[cfg(test)]
mod multi_error_tests {
    use super::*;
    use std::collections::BTreeMap;

    fn check_source(src: &str) -> Result<Vec<TopBind>, Vec<TcError>> {
        let full = format!("{{-# LANGUAGE NoImplicitPrelude #-}}\nmodule Test where\n{src}\n");
        let (parsed, exts) = crate::syntax::parse_module_source(&full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.check_module(&renamed).map_err(|es| es.0)
    }

    #[test]
    fn reports_three_independent_top_level_type_mismatches() {
        let errs = check_source(
            r#"
data A = A
data B = B
data C = C
f :: A
f = B
g :: B
g = C
h :: C
h = A
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 3, "expected 3 errors, got: {errs:#?}");
        assert!(errs[0].msg.contains("‘f’"), "first error should mention f: {}", errs[0].msg);
        assert!(errs[1].msg.contains("‘g’"), "second error should mention g: {}", errs[1].msg);
        assert!(errs[2].msg.contains("‘h’"), "third error should mention h: {}", errs[2].msg);
        assert!(errs[0].loc.line < errs[1].loc.line && errs[1].loc.line < errs[2].loc.line);
    }

    #[test]
    fn reports_two_independent_missing_instances_in_one_binding_and_across_bindings() {
        let errs = check_source(
            r#"
data A = A
data B = B
data Pair x y = Pair x y
class Cls a where
  op :: a -> a
both :: Pair A B
both = Pair (op A) (op B)
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 2, "expected 2 missing-instance errors in one binding, got: {errs:#?}");
        assert!(errs.iter().any(|e| e.msg.contains("Cls A")), "missing Cls A: {errs:#?}");
        assert!(errs.iter().any(|e| e.msg.contains("Cls B")), "missing Cls B: {errs:#?}");

        let errs_sep = check_source(
            r#"
data A = A
data B = B
class Cls a where
  op :: a -> a
x :: A
x = op A
y :: B
y = op B
"#,
        )
        .unwrap_err();
        assert_eq!(errs_sep.len(), 2, "expected 2 missing-instance errors across bindings, got: {errs_sep:#?}");
        assert!(errs_sep[0].msg.contains("Cls A"));
        assert!(errs_sep[1].msg.contains("Cls B"));
    }

    #[test]
    fn signed_binding_error_does_not_cascade_to_valid_downstream_binding() {
        let errs = check_source(
            r#"
data A = A
data B = B
idA :: A -> A
idA x = x
bad :: A
bad = B
good :: A
good = idA bad
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 1, "expected exactly 1 error (no cascade), got: {errs:#?}");
        assert!(errs[0].msg.contains("‘bad’"), "unexpected error: {}", errs[0].msg);
    }

    #[test]
    fn unsigned_binding_error_does_not_cascade_to_valid_downstream_bindings() {
        let errs = check_source(
            r#"
data A = A
data B = B
class Cls a where
  op :: a -> A
takesA :: A -> A
takesA x = x
takesB :: B -> B
takesB x = x
bad = takesA B
good1 :: A
good1 = takesA bad
good2 :: B
good2 = takesB bad
good3 = op bad
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 1, "expected exactly 1 error (no cascade from unsigned bad), got: {errs:#?}");
        assert!(errs[0].msg.contains("‘bad’") || errs[0].msg.contains("Couldn't match"), "unexpected error: {}", errs[0].msg);
    }

    #[test]
    fn reports_multiple_bad_instances_and_multiple_bad_methods_in_one_instance() {
        let errs = check_source(
            r#"
data A = A
data B = B
class Two a where
  m1 :: a -> A
  m2 :: a -> B
instance Two A where
  m1 _ = B
  m2 _ = A
instance Two B where
  m1 _ = B
  m2 _ = B
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 3, "expected 3 method errors across 2 instances, got: {errs:#?}");
        assert!(errs[0].msg.contains("‘m1’"));
        assert!(errs[1].msg.contains("‘m2’"));
        assert!(errs[2].msg.contains("‘m1’"));
    }

    #[test]
    fn reports_missing_superclass_and_bad_method_in_same_instance() {
        let errs = check_source(
            r#"
data A = A
data B = B
class Sup a where
  supOp :: a -> a
class Sup a => Sub a where
  subOp :: a -> A
instance Sub A where
  subOp _ = B
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 2, "expected superclass error + method error, got: {errs:#?}");
        assert!(errs.iter().any(|e| e.msg.contains("Sup A")), "missing Sup A error: {errs:#?}");
        assert!(errs.iter().any(|e| e.msg.contains("‘subOp’")), "missing subOp error: {errs:#?}");
    }

    #[test]
    fn valid_module_succeeds_with_zero_errors() {
        let binds = check_source(
            r#"
data A = A
data B = B
class Cls a where
  op :: a -> A
  op _ = A
instance Cls A where
  op x = x
instance Cls B
good1 :: A
good1 = op A
good2 = op B
"#,
        )
        .expect("valid module should succeed with 0 errors");
        assert!(!binds.is_empty());
    }

    #[test]
    fn deduplicates_and_caps_errors() {
        let mut tc = Checker::new();
        let dup = TcError { loc: Loc { line: 3, col: 5 }, msg: "same".into() };
        tc.record_error(dup.clone());
        tc.record_error(dup);
        assert_eq!(tc.errors.len(), 1);
        for i in 0..(super::super::MAX_ERRORS + 20) {
            tc.record_error(TcError { loc: Loc { line: i as u32 + 10, col: 1 }, msg: format!("err {i}") });
        }
        assert_eq!(tc.errors.len(), super::super::MAX_ERRORS);
    }

    fn check_source_with_checker(src: &str) -> (Checker, Result<Vec<TopBind>, Vec<TcError>>) {
        let full = format!("{{-# LANGUAGE NoImplicitPrelude #-}}\nmodule Test where\n{src}\n");
        let (parsed, exts) = crate::syntax::parse_module_source(&full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        let res = tc.check_module(&renamed).map_err(|es| es.0);
        (tc, res)
    }

    #[test]
    fn failed_speculative_rule_does_not_corrupt_monomorphic_binding_or_leak_env_values() {
        let (tc, res) = check_source_with_checker(
            r#"
data A = A
data B = B
class Cls a where
  mk :: a
instance Cls A where
  mk = A
takesB :: B -> B
takesB b = b
x = mk
{-# RULES "bad" takesB x = A #-}
class Use a where
  use :: a -> A
instance Use A where
  use _ = x
"#,
        );
        let binds = res.expect("discarded RULES pragma must not corrupt a valid module");
        assert!(!binds.is_empty());
        assert!(
            tc.env.values.keys().all(|k| !k.contains(crate::rename::RULE_PREFIX)),
            "discarded rule leaked into env.values: {:?}",
            tc.env.values.keys().collect::<Vec<_>>(),
        );
        assert!(
            tc.warnings.is_empty(),
            "discarded rule should not leak warnings: {:?}",
            tc.warnings,
        );
    }

    #[test]
    fn failed_binding_unifying_outer_monomorphic_meta_does_not_cascade() {
        let errs = check_source(
            r#"
data A = A
data B = B
class Cls a where
  mk :: a
instance Cls A where
  mk = A
takesA :: A -> A
takesA a = a
takesB :: B -> B
takesB b = b
x = mk
bad :: A
bad = takesB x
good :: A
good = takesA x
"#,
        )
        .unwrap_err();
        assert_eq!(errs.len(), 1, "expected exactly 1 error (no cascade to good), got: {errs:#?}");
        assert!(errs[0].msg.contains("‘bad’"), "unexpected error: {}", errs[0].msg);
    }
}

