//! Expression and pattern checking, with elaboration to Core.

use std::collections::HashMap;

use super::types::{subst_gen, subst_gen_pred, Pred, Scheme, Ty, MULT_MANY, MULT_ONE};
use super::usage::{PatUsageTree, Usage, UsageEnv};
use super::{Checker, TR, Wanted};
use crate::core::matcher::{compile_body, compile_rows, CBody, CGuard, CPat, Row};
use crate::core::{Alt, Core, Lit as CLit};
use crate::syntax::ast::{Alt as AstAlt, Body, Clause, Decl, Expr, Lit, Loc, Pat, QName, Rhs, Stmt, Type};

/// The qualified key of a renamed name: `M.x` for globals, the unique name for locals.
fn display_qname_tc(q: &QName) -> String {
    let base = q.name.split('%').next().unwrap_or(&q.name);
    match &q.qual {
        Some(m) if !m.starts_with('%') => format!("{m}.{base}"),
        _ => base.to_string(),
    }
}

pub fn qkey(q: &QName) -> String {
    match &q.qual {
        Some(m) => format!("{m}.{}", q.name),
        None => q.name.clone(),
    }
}

/// One parameter slot in a function clause or lambda: either a runtime value parameter or an
/// erased visible type parameter (`forall a -> ...`, `RequiredTypeArguments`).
pub(super) enum ParamSlot {
    Val(Ty),
    VisTy(Ty),
}

fn prelude(name: &str, loc: Loc) -> Expr {
    Expr::Var(
        QName {
            qual: Some(super::PRELUDE_MODULE.into()),
            name: name.into(),
        },
        loc,
    )
}

fn var(name: &str, loc: Loc) -> Expr {
    Expr::Var(QName::unqual(name), loc)
}

fn app(f: Expr, a: Expr) -> Expr {
    Expr::App(Box::new(f), Box::new(a))
}

fn lam1(p: Pat, body: Expr, loc: Loc) -> Expr {
    Expr::Lam(vec![p], Box::new(body), loc)
}

fn scrut_var_key(e: &Expr) -> Option<String> {
    match e {
        Expr::Var(q, _) => Some(qkey(q)),
        Expr::Sig(inner, _, _) => scrut_var_key(inner),
        _ => None,
    }
}

impl Checker {
    /// Checks an expression against a known type.
    pub fn check(&mut self, e: &Expr, ty: &Ty) -> TR<Core> {
        self.check_with_ty_binders(e, ty, &[])
    }

    pub(super) fn check_with_ty_binders(&mut self, e: &Expr, ty: &Ty, outer_ty_skols: &[Ty]) -> TR<Core> {
        let mut cur = self.metas.prune(ty);
        let mut all_preds = Vec::new();
        let mut peeled = false;
        let mut recorded_skols = Vec::new();
        let mut local_skols: Vec<(u32, String)> = Vec::new();
        let mut peeled_skols: Vec<Ty> = outer_ty_skols.to_vec();
        let meta_mark = self.metas.subst.len();
        loop {
            match cur {
                Ty::Forall(ids, preds, body) => {
                    peeled = true;
                    let sk = self.metas.skolemise_bound(&ids);
                    for s in &sk {
                        if let Ty::Skol(id, name) = s {
                            local_skols.push((*id, name.clone()));
                        }
                    }
                    peeled_skols.extend(sk.iter().cloned());
                    for p in &preds {
                        let ps = super::types::subst_bound_pred(p, &ids, &sk);
                        for a in &ps.args {
                            self.record_skol_kind_sigs(a, &mut recorded_skols);
                        }
                        all_preds.push(ps);
                    }
                    cur = self.metas.prune(&super::types::subst_bound(&body, &ids, &sk));
                    self.record_skol_kind_sigs(&cur, &mut recorded_skols);
                }
                Ty::Qual(preds, body) => {
                    peeled = true;
                    all_preds.extend(preds);
                    cur = self.metas.prune(&body);
                }
                other => {
                    cur = other;
                    break;
                }
            }
        }
        if peeled {
            let subst_log_mark = self.metas.subst_log.len();
            if !local_skols.is_empty() {
                self.metas.subst_log_depth += 1;
            }
            let res = self.check_qual_arg(
                e,
                &all_preds,
                &cur,
                &peeled_skols,
                &local_skols,
                meta_mark,
                subst_log_mark,
            );
            if !local_skols.is_empty() {
                self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
                if self.metas.subst_log_depth == 0 {
                    self.metas.subst_log.clear();
                }
            }
            for id in &recorded_skols {
                self.skol_kind_tys.remove(id);
                if res.is_err() {
                    self.skol_kinds.remove(id);
                }
            }
            return res;
        }
        // Under DeepSubsumption (Haskell2010), checking a non-lambda expression against a
        // function type whose result is polymorphic/constrained (`a -> forall b. C b => b -> r`,
        // e.g. `GenericQ (GenericQ r)`) deeply skolemises through arrows so inner givens (`Data b`)
        // are in scope while checking the expression (e.g. `genericQuery `extQ` ...`) and inner
        // result types are monomorphic (`a -> b -> r`).
        if self.deep_subsumption
            && !matches!(
                e,
                Expr::Lam(..)
                    | Expr::LamCase(..)
                    | Expr::If(..)
                    | Expr::MultiIf(..)
                    | Expr::Case(..)
                    | Expr::Wild(_)
            )
            && !matches!(e, Expr::Let(decls, ..) if !decls.iter().any(|d| matches!(d, Decl::IPBind { .. })))
            && !matches!(e, Expr::Var(q, _) if q.qual.as_deref() == Some(crate::rename::EXPR_HOLE))
            && self.has_deep_skol(&cur)
        {
            return self.check_deep_skol(e, &cur, &peeled_skols);
        }
        let ty = &cur;
        // The expected type reaches the alternatives, so that a GADT match can refine it there.
        match e {
            Expr::Wild(loc) => self.report_hole("_", *loc, Some(ty)),
            Expr::Var(q, loc) if q.qual.as_deref() == Some(crate::rename::EXPR_HOLE) =>
                self.report_hole(&q.name, *loc, Some(ty)),
            Expr::If(c, t, f, loc) => self.check_if(c, t, f, ty, *loc),
            Expr::MultiIf(alts, loc) => self.check_multi_if_expr(alts, ty, *loc),
            Expr::Case(scrut, alts, loc) => self.check_case(scrut, alts, ty, *loc),
            // `\case` against a function type: its argument and result types reach the
            // alternatives (a GADT or data-family pattern needs them).
            Expr::LamCase(alts, loc) if self.metas.zonk(ty).as_fun().is_some() => {
                self.loc = *loc;
                let zt = self.metas.zonk(ty);
                let (mult, a, r) = zt
                    .as_fun_mult()
                    .map(|(m, a, r)| (m, a.clone(), r.clone()))
                    .expect("a function type");
                let x = self.fresh_name("lc");
                let rows = self.check_lam_case_rows(alts, &a, &r, &mult)?;
                self.check_case_exhaustiveness(alts, &a, *loc, super::patcheck::CaseContext::LamCase);
                let mut fresh = |b: &str| self.fresh_name(b);
                let matched = compile_rows(
                    std::slice::from_ref(&x),
                    &rows,
                    Core::Fail("Non-exhaustive patterns in \\case".into()),
                    &mut fresh,
                );
                Ok(Core::Lam(x, Box::new(matched)))
            }
            Expr::Let(decls, body, loc) if !decls.iter().any(|d| matches!(d, Decl::IPBind { .. })) => {
                self.loc = *loc;
                let known_mark = self.known_cons.len();
                let res = self.check_let(decls, body, ty, &peeled_skols);
                self.known_cons.truncate(known_mark);
                res
            }
            Expr::App(..) => Ok(self.infer_spine(e, Some(ty))?.0),
            Expr::List(elems, loc) if self.impredicative_types && !self.overloaded_lists => {
                let zt = self.metas.zonk(ty);
                if let Ty::App(head, elem_ty) = zt.strip_kind_sig() {
                    if matches!(head.strip_kind_sig(), Ty::Con(c) if c == super::types::LIST) {
                        self.loc = *loc;
                        let mut cores = Vec::with_capacity(elems.len());
                        for el in elems {
                            cores.push(self.check(el, elem_ty)?);
                        }
                        let mut core = Core::Con("Builtin.[]".into(), vec![]);
                        for c in cores.into_iter().rev() {
                            core = Core::Con("Builtin.:".into(), vec![c, core]);
                        }
                        return Ok(core);
                    }
                }
                let (core, inferred) = self.infer(e)?;
                self.unify_at(&inferred, ty)?;
                Ok(core)
            }
            Expr::LeftSection(arg, op, loc) => Ok(self.infer_left_section(arg, op, *loc, Some(ty))?.0),
            Expr::RightSection(op, arg, loc) => Ok(self.infer_right_section(op, arg, *loc, Some(ty))?.0),
            // A record construction against its expected type: the result type is known before
            // the fields are checked, so that a field's family type can reduce.
            Expr::RecCon { con, fields, loc, .. } if self.env.datacons.contains_key(&qkey(con)) => {
                self.loc = *loc;
                let (core, t) = self.infer_rec_con_at(con, fields, *loc, Some(ty))?;
                self.unify_at(ty, &t)?;
                Ok(core)
            }
            Expr::RecUpd(e, fields, loc) => {
                self.loc = *loc;
                let (core, t) = self.infer_rec_upd_at(e, fields, *loc, Some(ty))?;
                if self.deep_subsumption {
                    self.subsume(core, &t, ty)
                } else {
                    self.unify_at(&t, ty)?;
                    Ok(core)
                }
            }
            // A comprehension or do-block is checked at its expected type, so that the refinement
            // of a generator's/bind's GADT pattern reaches the rest of the block.
            Expr::ListComp(body, branches, loc) if branches.len() == 1 => {
                self.loc = *loc;
                let desugared = self.desugar_comp(body, &branches[0], *loc);
                self.check(&desugared, ty)
            }
            Expr::Do(stmts, loc) => {
                self.loc = *loc;
                if self.applicative_do {
                    if let Some(e) = applicative_do(stmts, *loc) {
                        return self.check(&e, ty);
                    }
                }
                let desugared = self.desugar_do(stmts, *loc)?;
                self.check(&desugared, ty)
            }
            Expr::Lam(pats, body, loc) => Ok(self.lambda_with_ty_binders(pats, body, *loc, Some(ty), &peeled_skols)?.0),
            _ => {
                let (c, t) = self.infer(e)?;
                if self.deep_subsumption {
                    self.subsume(c, &t, ty)
                } else {
                    self.unify_at(&t, ty)?;
                    Ok(c)
                }
            }
        }
    }

    fn check_if(&mut self, c: &Expr, t: &Expr, f: &Expr, res_ty: &Ty, loc: Loc) -> TR<Core> {
        self.loc = loc;
        let bool_ty = self.bool_ty();
        let (cc, ct, cf) = if self.usage_depth > 0 {
            let (cc, u_c) = self.with_usage_scope(|tc| tc.check(c, &bool_ty))?;
            let (ct, u_t) = self.with_usage_scope(|tc| tc.check(t, res_ty))?;
            let (cf, u_f) = self.with_usage_scope(|tc| tc.check(f, res_ty))?;
            self.cur_usage.add_assign(u_c);
            self.cur_usage.add_assign(UsageEnv::sup(u_t, u_f));
            (cc, ct, cf)
        } else {
            let cc = self.check(c, &bool_ty)?;
            let ct = self.check(t, res_ty)?;
            let cf = self.check(f, res_ty)?;
            (cc, ct, cf)
        };
        let b = self.fresh_name("if");
        Ok(Core::Case(
            Box::new(cc),
            b,
            vec![
                Alt::Con(crate::core::matcher::TRUE.into(), vec![], ct),
                Alt::Default(cf),
            ],
        ))
    }

    fn check_multi_if_expr(&mut self, alts: &[(Vec<Stmt>, Expr)], res_ty: &Ty, loc: Loc) -> TR<Core> {
        self.loc = loc;
        let cgs = self.guard_alts(alts, res_ty)?;
        self.check_multi_if(alts, loc);
        let body = CBody::Guards(cgs);
        let mut fresh = |b: &str| self.fresh_name(b);
        Ok(compile_body(&body, Core::Fail("Non-exhaustive guards in multi-way if".into()), &mut fresh))
    }

    fn check_case(&mut self, scrut: &Expr, alts: &[AstAlt], res_ty: &Ty, loc: Loc) -> TR<Core> {
        self.loc = loc;
        let sv = scrut_var_key(scrut);
        let (cs, ts, rows) = if self.usage_depth > 0 {
            let ((cs, ts), mut u_scrut) = self.with_usage_scope(|tc| tc.infer(scrut))?;
            let (rows, alts_usage, scrut_use) = self.alt_rows_usage(alts, &ts, res_ty, sv.as_deref(), None)?;
            u_scrut.scale_by(&scrut_use);
            self.cur_usage.add_assign(u_scrut);
            self.cur_usage.add_assign(alts_usage);
            (cs, ts, rows)
        } else {
            let (cs, ts) = self.infer(scrut)?;
            let rows = self.alt_rows(alts, &ts, res_ty, sv.as_deref())?;
            (cs, ts, rows)
        };
        let s = self.fresh_name("scrut");
        if super::patcheck::is_patsyn_update_case(alts) {
            self.check_patsyn_update(sv.as_deref(), alts, &ts, loc);
        } else if !super::patcheck::is_synthetic_case_scrut(scrut) {
            self.check_case_exhaustiveness(alts, &ts, loc, super::patcheck::CaseContext::Case);
        } else if super::patcheck::is_do_or_comp_scrut(scrut) {
            if let Some(first) = alts.first() {
                self.check_nested_lazy_pats(&first.pat, &ts);
            }
        }
        let mut fresh = |b: &str| self.fresh_name(b);
        let matched = compile_rows(
            std::slice::from_ref(&s),
            &rows,
            Core::Fail("Non-exhaustive patterns in case".into()),
            &mut fresh,
        );
        Ok(self.bind_scrutinee(&ts, s, cs, matched))
    }

    fn check_lam_case_rows(&mut self, alts: &[AstAlt], arg_ty: &Ty, res_ty: &Ty, mult: &Ty) -> TR<Vec<Row>> {
        let track = !self.is_mult_many_pruned(mult);
        if !track && self.usage_depth == 0 {
            return self.alt_rows(alts, arg_ty, res_ty, None);
        }
        let ((rows, alts_usage, _), _) = self.with_tracking_usage(track, |tc| {
            tc.alt_rows_usage(alts, arg_ty, res_ty, None, Some(mult))
        })?;
        if self.usage_depth > 0 {
            self.cur_usage.add_assign(alts_usage);
        }
        Ok(rows)
    }

    fn with_pat_bind_scope<T>(&mut self, f: impl FnOnce(&mut Self) -> TR<T>) -> TR<T> {
        let prev = self.in_pat_bind;
        self.in_pat_bind = true;
        let res = f(self);
        self.in_pat_bind = prev;
        res
    }

    fn check_let(&mut self, decls: &[Decl], body: &Expr, ty: &Ty, outer_ty_skols: &[Ty]) -> TR<Core> {
        let has_mult = decls.iter().any(|d| matches!(d, Decl::MultBind { .. }));
        if self.usage_depth > 0 || has_mult {
            let (binds, local_usages) = self.with_pat_bind_scope(|tc| tc.infer_binds_usage(decls, false))?;
            let track_mult = local_usages.iter().any(|g| {
                g.mult.as_ref().is_some_and(|m| !self.is_mult_many_pruned(m))
                    || g.binder_mults.iter().any(|(_, m, _)| !self.is_mult_many_pruned(m))
            });
            let (cb, mut body_u) = self.with_tracking_usage(track_mult, |tc| {
                tc.check_with_ty_binders(body, ty, outer_ty_skols)
            })?;
            self.resolve_local_usages(local_usages, &mut body_u)?;
            if self.usage_depth > 0 {
                self.cur_usage.add_assign(body_u);
            }
            return Ok(self.wrap_let_forcing(binds, cb));
        }
        let (mut binds, deferred) = self.infer_local_deferring(decls)?;
        let cb = self.check_with_ty_binders(body, ty, outer_ty_skols)?;
        binds.extend(self.finish_deferred(deferred)?);
        Ok(self.wrap_let_forcing(binds, cb))
    }

    fn infer_let(&mut self, decls: &[Decl], body: &Expr) -> TR<(Core, Ty)> {
        let has_mult = decls.iter().any(|d| matches!(d, Decl::MultBind { .. }));
        if self.usage_depth > 0 || has_mult {
            let (binds, local_usages) = self.with_pat_bind_scope(|tc| tc.infer_binds_usage(decls, false))?;
            let track_mult = local_usages.iter().any(|g| {
                g.mult.as_ref().is_some_and(|m| !self.is_mult_many_pruned(m))
                    || g.binder_mults.iter().any(|(_, m, _)| !self.is_mult_many_pruned(m))
            });
            let ((cb, tb), mut body_u) = self.with_tracking_usage(track_mult, |tc| tc.infer(body))?;
            self.resolve_local_usages(local_usages, &mut body_u)?;
            if self.usage_depth > 0 {
                self.cur_usage.add_assign(body_u);
            }
            return Ok((self.wrap_let_forcing(binds, cb), tb));
        }
        let (mut binds, deferred) = self.infer_local_deferring(decls)?;
        let (cb, tb) = self.infer(body)?;
        binds.extend(self.finish_deferred(deferred)?);
        Ok((self.wrap_let_forcing(binds, cb), tb))
    }

    fn type_has_poly(&self, ty: &Ty) -> bool {
        match self.metas.prune(ty) {
            Ty::Forall(..) | Ty::ForallVis(..) | Ty::Qual(..) => true,
            Ty::App(f, a) => self.type_has_poly(&f) || self.type_has_poly(&a),
            _ => false,
        }
    }

    fn needs_deep_subsumption(&self, actual: &Ty, expected: &Ty) -> bool {
        let act = self.metas.prune(actual);
        let exp = self.metas.prune(expected);
        if matches!(act, Ty::Forall(..) | Ty::ForallVis(..) | Ty::Qual(..))
            || matches!(exp, Ty::Forall(..) | Ty::ForallVis(..) | Ty::Qual(..))
        {
            return true;
        }
        if let Some((et1, et2)) = exp.as_fun() {
            if self.type_has_poly(et1) || self.type_has_poly(et2) {
                return true;
            }
            if let Some((at1, at2)) = act.as_fun() {
                return self.type_has_poly(at1) || self.type_has_poly(at2);
            }
        }
        false
    }

    /// Checks that none of the freshly skolemised higher-rank `local_skols` escaped into any
    /// meta-variable allocated before `meta_mark` (recorded in `subst_log[subst_log_mark..]`).
    /// Must be called while local `skol_binds` are still active so equality givens (e.g. `s ~ Int`)
    /// or reducing type families that eliminate `s` are resolved and written back.
    fn check_rankn_skol_escape(
        &mut self,
        local_skols: &[(u32, String)],
        meta_mark: usize,
        subst_log_mark: usize,
    ) -> TR<()> {
        if local_skols.is_empty() {
            return Ok(());
        }
        let local_ids: Vec<u32> = local_skols.iter().map(|(id, _)| *id).collect();
        let log_start = subst_log_mark.min(self.metas.subst_log.len());
        let mut written: Vec<u32> = self.metas.subst_log[log_start..]
            .iter()
            .copied()
            .filter(|&m| (m as usize) < meta_mark)
            .collect();
        written.sort_unstable();
        written.dedup();
        for m in written {
            if self.flex_kinds.contains(&m) || self.metas.subst[m as usize].is_none() {
                continue;
            }
            let mut z = self.metas.zonk_local_skols(&Ty::Meta(m), &local_ids);
            if super::types::Metas::find_skol_in_raw(&z, &local_ids).is_some()
                && self.mentions_family(&z)
            {
                let z_norm = self.normalize(&z);
                if super::types::Metas::find_skol_in_raw(&z_norm, &local_ids).is_none() {
                    z = z_norm;
                }
            }
            if let Some(sk_id) = super::types::Metas::find_skol_in_raw(&z, &local_ids) {
                let name = local_skols
                    .iter()
                    .find(|(id, _)| *id == sk_id)
                    .map(|(_, n)| n.as_str())
                    .unwrap_or("s");
                let actual = self.show(&z);
                return Err(super::TcError {
                    loc: self.loc,
                    msg: format!(
                        "Couldn't match expected type with actual type ‘{actual}’\n  because type variable ‘{name}’ would escape its scope\n  ‘{name}’ is a rigid type variable bound by a higher-rank type"
                    ),
                });
            }
            if self.metas.find_skol_in_metas_only(&Ty::Meta(m), &local_ids).is_some() {
                self.metas.set_subst(m, Some(z));
            }
        }
        Ok(())
    }

    /// Deep subsumption (Haskell2010 / `DeepSubsumption`): eta-expands functions when either
    /// side has higher-rank polymorphism or constraints, instantiating/skolemising as needed.
    fn subsume(&mut self, core: Core, actual: &Ty, expected: &Ty) -> TR<Core> {
        let exp = self.metas.prune(expected);
        if matches!(exp, Ty::Forall(..) | Ty::Qual(..)) {
            let mut cur = exp;
            let mut all_preds = Vec::new();
            let mut recorded_skols = Vec::new();
            let mut local_skols: Vec<(u32, String)> = Vec::new();
            let meta_mark = self.metas.subst.len();
            loop {
                match cur {
                    Ty::Forall(ids, preds, body) => {
                        let sk = self.metas.skolemise_bound(&ids);
                        for s in &sk {
                            if let Ty::Skol(id, name) = s {
                                local_skols.push((*id, name.clone()));
                            }
                        }
                        for p in &preds {
                            let ps = super::types::subst_bound_pred(p, &ids, &sk);
                            for a in &ps.args {
                                self.record_skol_kind_sigs(a, &mut recorded_skols);
                            }
                            all_preds.push(ps);
                        }
                        cur = self.metas.prune(&super::types::subst_bound(&body, &ids, &sk));
                        self.record_skol_kind_sigs(&cur, &mut recorded_skols);
                    }
                    Ty::Qual(preds, body) => {
                        all_preds.extend(preds);
                        cur = self.metas.prune(&body);
                    }
                    other => {
                        cur = other;
                        break;
                    }
                }
            }
            let subst_log_mark = self.metas.subst_log.len();
            if !local_skols.is_empty() {
                self.metas.subst_log_depth += 1;
            }
            let dparams: Vec<String> = all_preds.iter().map(|_| self.fresh_name("dq")).collect();
            let givens_len = self.givens.len();
            let saved_skol_binds = self.metas.skol_binds.clone();
            for (p, d) in all_preds.iter().zip(&dparams) {
                self.add_given(super::Given { pred: p.clone(), ev: Core::Var(d.clone()) });
            }
            let outer = std::mem::take(&mut self.wanted);
            let res = self.subsume(core, actual, &cur);
            let inner = std::mem::replace(&mut self.wanted, outer);
            let inner_core = match res {
                Ok(c) => c,
                Err(e) => {
                    self.givens.truncate(givens_len);
                    self.metas.skol_binds = saved_skol_binds;
                    if !local_skols.is_empty() {
                        self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
                        if self.metas.subst_log_depth == 0 {
                            self.metas.subst_log.clear();
                        }
                    }
                    for id in &recorded_skols {
                        self.skol_kind_tys.remove(id);
                        self.skol_kinds.remove(id);
                    }
                    return Err(e);
                }
            };
            let under: Vec<(Pred, Core)> = all_preds
                .iter()
                .cloned()
                .zip(dparams.iter().map(|d| Core::Var(d.clone())))
                .collect();
            let (inner, deferred) = self.defer_under(inner, &under, false);
            let solved = self.solve(inner).and_then(|res| {
                self.check_rankn_skol_escape(&local_skols, meta_mark, subst_log_mark)?;
                Ok(res)
            });
            self.givens.truncate(givens_len);
            self.metas.skol_binds = saved_skol_binds;
            if !local_skols.is_empty() {
                self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
                if self.metas.subst_log_depth == 0 {
                    self.metas.subst_log.clear();
                }
            }
            for id in &recorded_skols {
                self.skol_kind_tys.remove(id);
                if solved.is_err() {
                    self.skol_kinds.remove(id);
                }
            }
            let (mut binds, residual) = solved?;
            binds.extend(deferred);
            self.wanted.extend(residual);
            let wrapped = wrap_let(binds, inner_core);
            return Ok(dparams.into_iter().rev().fold(wrapped, |b, d| Core::Lam(d, Box::new(b))));
        }
        let act = self.metas.prune(actual);
        if matches!(act, Ty::Forall(..) | Ty::Qual(..)) {
            let mut cur = act;
            let mut c = core;
            let loc = self.loc;
            loop {
                match cur {
                    Ty::Forall(ids, preds, body) => {
                        let ms: Vec<Ty> = ids.iter().map(|_| self.metas.fresh(self.level)).collect();
                        let ps: Vec<Pred> = preds.iter().map(|p| super::types::subst_bound_pred(p, &ids, &ms)).collect();
                        c = self.apply_dicts(c, ps, loc);
                        cur = self.metas.prune(&super::types::subst_bound(&body, &ids, &ms));
                    }
                    Ty::Qual(preds, body) => {
                        c = self.apply_dicts(c, preds, loc);
                        cur = self.metas.prune(&body);
                    }
                    other => {
                        cur = other;
                        break;
                    }
                }
            }
            return self.subsume(c, &cur, &exp);
        }
        if let (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) = (&act, &exp) {
            let mut recorded_skols = Vec::new();
            let meta_mark = self.metas.subst.len();
            let sk = self.metas.skolemise_bound(&[*i1])[0].clone();
            let mut local_skols = Vec::new();
            if let Ty::Skol(id, name) = &sk {
                local_skols.push((*id, name.clone()));
            }
            let subst_log_mark = self.metas.subst_log.len();
            if !local_skols.is_empty() {
                self.metas.subst_log_depth += 1;
            }
            let x = self.metas.prune(&super::types::subst_bound(b1, &[*i1], std::slice::from_ref(&sk)));
            let y = self.metas.prune(&super::types::subst_bound(b2, &[*i2], std::slice::from_ref(&sk)));
            self.record_skol_kind_sigs(&x, &mut recorded_skols);
            self.record_skol_kind_sigs(&y, &mut recorded_skols);
            let res = self.subsume(core, &x, &y).and_then(|c| {
                self.check_rankn_skol_escape(&local_skols, meta_mark, subst_log_mark)?;
                Ok(c)
            });
            if !local_skols.is_empty() {
                self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
                if self.metas.subst_log_depth == 0 {
                    self.metas.subst_log.clear();
                }
            }
            for id in &recorded_skols {
                self.skol_kind_tys.remove(id);
                if res.is_err() {
                    self.skol_kinds.remove(id);
                }
            }
            return res;
        }
        if let Some((et1, et2)) = exp.as_fun() {
            let et1 = et1.clone();
            let et2 = et2.clone();
            if let Some((at1, at2)) = act.as_fun() {
                let at1 = at1.clone();
                let at2 = at2.clone();
                if self.type_has_poly(&et1)
                    || self.type_has_poly(&et2)
                    || self.type_has_poly(&at1)
                    || self.type_has_poly(&at2)
                {
                    let x = self.fresh_name("ds");
                    let arg = self.subsume(Core::Var(x.clone()), &et1, &at1)?;
                    let applied = Core::App(Box::new(core), Box::new(arg));
                    let body = self.subsume(applied, &at2, &et2)?;
                    return Ok(Core::Lam(x, Box::new(body)));
                }
            } else if matches!(act, Ty::Meta(_))
                && (self.type_has_poly(&et1) || self.type_has_poly(&et2))
            {
                let at1 = self.metas.fresh(self.level);
                let at2 = self.metas.fresh(self.level);
                self.unify_at(&act, &Ty::fun(at1.clone(), at2.clone()))?;
                let x = self.fresh_name("ds");
                let arg = self.subsume(Core::Var(x.clone()), &et1, &at1)?;
                let applied = Core::App(Box::new(core), Box::new(arg));
                let body = self.subsume(applied, &at2, &et2)?;
                return Ok(Core::Lam(x, Box::new(body)));
            }
        }
        self.unify_at(&act, &exp)?;
        Ok(core)
    }

    /// A `let`: the bindings of an unlifted type (`s2 = poke p w s1 :: State# s`) are evaluated
    /// before the body, in order, as GHC evaluates them; the others stay lazy.
    fn wrap_let_forcing(&mut self, binds: Vec<(String, Core)>, body: Core) -> Core {
        let unlifted: Vec<String> = binds
            .iter()
            .filter(|(n, _)| !n.starts_with(STRICT_BIND))
            .filter(|(n, _)| {
                // Only a state token carries an effect; other unlifted values are pure.
                self.vars.get(n).cloned().is_some_and(|s| {
                    s.nvars == 0
                        && s.preds.is_empty()
                        && matches!(self.metas.zonk(&s.ty).split_apps().0, Ty::Con(c) if c == "GHC.Prim.State#")
                })
            })
            .map(|(n, _)| n.clone())
            .collect();
        if unlifted.is_empty() {
            return wrap_let(binds, body);
        }
        // Scheduled by their dependencies: the lazy bindings that need no unlifted one not yet
        // bound form a `let`, then each unlifted one whose dependencies are bound is `case rhs of
        // n -> ..`, and so on.
        let names: std::collections::HashSet<String> = binds.iter().map(|(n, _)| n.clone()).collect();
        let deps: std::collections::HashMap<String, Vec<String>> = binds
            .iter()
            .map(|(n, rhs)| {
                let mut out = Vec::new();
                crate::native::mentions(rhs, &mut out);
                let ds: Vec<String> = out.into_iter().filter(|m| names.contains(*m) && *m != n.as_str()).map(str::to_string).collect();
                (n.clone(), ds)
            })
            .collect();
        enum Step {
            Lazy(Vec<(String, Core)>),
            Strict(String, Core),
        }
        let mut remaining = binds;
        let mut steps: Vec<Step> = Vec::new();
        let mut bound: std::collections::HashSet<String> = std::collections::HashSet::new();
        while !remaining.is_empty() {
            // The lazy bindings that do not need an unbound unlifted one, directly or through others.
            let mut blocked: std::collections::HashSet<String> =
                remaining.iter().filter(|(n, _)| unlifted.contains(n)).map(|(n, _)| n.clone()).collect();
            loop {
                let more: Vec<String> = remaining
                    .iter()
                    .filter(|(n, _)| !blocked.contains(n) && deps[n].iter().any(|d| blocked.contains(d)))
                    .map(|(n, _)| n.clone())
                    .collect();
                if more.is_empty() {
                    break;
                }
                blocked.extend(more);
            }
            let (ready, rest): (Vec<_>, Vec<_>) = remaining.into_iter().partition(|(n, _)| !blocked.contains(n));
            remaining = rest;
            if !ready.is_empty() {
                bound.extend(ready.iter().map(|(n, _)| n.clone()));
                steps.push(Step::Lazy(ready));
            }
            // The unlifted bindings whose dependencies are all bound now.
            let mut progressed = false;
            let mut i = 0;
            while i < remaining.len() {
                let n = remaining[i].0.clone();
                if unlifted.contains(&n) && deps[&n].iter().all(|d| bound.contains(d)) {
                    let (n, rhs) = remaining.remove(i);
                    bound.insert(n.clone());
                    steps.push(Step::Strict(n, rhs));
                    progressed = true;
                } else {
                    i += 1;
                }
            }
            if !progressed && !remaining.is_empty() {
                // A cycle through an unlifted binding: left lazy.
                steps.push(Step::Lazy(std::mem::take(&mut remaining)));
            }
        }
        let mut body = body;
        for st in steps.into_iter().rev() {
            body = match st {
                Step::Strict(n, rhs) => Core::Case(Box::new(rhs), n, vec![Alt::Default(body)]),
                Step::Lazy(bs) => wrap_let(bs, body),
            };
        }
        body
    }

    /// Binds a case scrutinee to its variable. A scrutinee of an unlifted type (`State#`, `Int#`, ...)
    /// is evaluated first, even when the alternatives only bind it: the primitive it comes from has
    /// its effect when it is run, as in GHC. A lifted scrutinee stays lazy.
    fn bind_scrutinee(&mut self, ts: &Ty, s: String, cs: Core, body: Core) -> Core {
        if self.is_unlifted(ts) {
            Core::Case(Box::new(cs), s, vec![crate::core::Alt::Default(body)])
        } else {
            Core::Let(vec![(s, cs)], Box::new(body))
        }
    }

    /// A lambda. With an expected type its parameters and body are checked against the parts of
    /// that type, so that a GADT pattern refines the known types rather than fixing new ones.
    fn lambda(&mut self, pats: &[Pat], body: &Expr, loc: Loc, expected: Option<&Ty>) -> TR<(Core, Ty)> {
        self.lambda_with_ty_binders(pats, body, loc, expected, &[])
    }

    pub(super) fn lambda_with_ty_binders(
        &mut self,
        pats: &[Pat],
        body: &Expr,
        loc: Loc,
        expected: Option<&Ty>,
        outer_ty_skols: &[Ty],
    ) -> TR<(Core, Ty)> {
        let mut recorded_skols = Vec::new();
        let res = self.with_application_scope(|tc| {
            tc.lambda_body(pats, body, loc, expected, &mut recorded_skols, outer_ty_skols)
        });
        for id in &recorded_skols {
            self.skol_kind_tys.remove(id);
            if res.is_err() {
                self.skol_kinds.remove(id);
            }
        }
        res
    }

    fn lambda_body(
        &mut self,
        pats: &[Pat],
        body: &Expr,
        loc: Loc,
        expected: Option<&Ty>,
        recorded_skols: &mut Vec<u32>,
        outer_ty_skols: &[Ty],
    ) -> TR<(Core, Ty)> {
        self.loc = loc;
        let val_count = pats.iter().filter(|p| !matches!(p, Pat::TyArg(..))).count();
        let mut slots: Vec<ParamSlot> = Vec::with_capacity(val_count);
        let mut arg_tys: Vec<Ty> = Vec::with_capacity(val_count);
        let mut arg_mults: Vec<Ty> = Vec::with_capacity(val_count);
        let mut slot_skols: Vec<Vec<Ty>> = vec![Vec::new(); val_count + 1];
        slot_skols[0].extend_from_slice(outer_ty_skols);
        let mut rest: Option<Ty> = expected.cloned();
        // A polymorphic or constrained type between the parameters (`\a b -> ..` at
        // `a -> forall b. C b => b -> r`): its variables are rigid in the body and its dictionaries
        // are parameters of the lambda at that place. Visible type parameters (`forall a -> ...`)
        // are erased at runtime and do not bind a value lambda.
        let mut binders: Vec<Option<usize>> = Vec::new();
        let mut dict_names: Vec<String> = Vec::new();
        let mut given_dicts: Vec<(Pred, String)> = Vec::new();
        let mut val_idx = 0usize;
        let mut has_vis_ty = false;
        for k in 0..val_count {
            if let Some(t) = rest.take() {
                let before = dict_names.len();
                let mut names = Vec::new();
                let t = self.peel_polymorphic(
                    t,
                    &mut names,
                    &mut given_dicts,
                    recorded_skols,
                    &mut slot_skols[k],
                );
                dict_names.extend(names);
                for _ in before..dict_names.len() {
                    binders.push(None);
                }
                rest = Some(t);
            }
            if let Some(Ty::ForallVis(id, body)) = rest.as_ref().map(|t| self.metas.prune(t)) {
                let sk = self.metas.skolemise_bound(&[id])[0].clone();
                let next = super::types::subst_bound(&body, &[id], std::slice::from_ref(&sk));
                self.record_skol_kind_sigs(&next, recorded_skols);
                slots.push(ParamSlot::VisTy(sk));
                rest = Some(next);
                has_vis_ty = true;
                continue;
            }
            binders.push(Some(val_idx));
            val_idx += 1;
            let split = rest.as_ref().and_then(|t| {
                self.metas.prune(t).as_fun_mult().map(|(m, x, y)| (m, x.clone(), y.clone()))
            });
            let (m, a, r) = match split {
                Some(p) => p,
                None => {
                    let m = if self.linear_types || self.usage_depth > 0 {
                        self.fresh_mult_meta()
                    } else {
                        Ty::con(MULT_MANY)
                    };
                    let x = self.meta();
                    let y = self.meta();
                    if let Some(t) = &rest {
                        self.unify_at(t, &Ty::mult_fun(m.clone(), x.clone(), y.clone()))?;
                    }
                    (m, x, y)
                }
            };
            arg_mults.push(m);
            arg_tys.push(a.clone());
            slots.push(ParamSlot::Val(a));
            rest = Some(r);
        }
        // And one after the last parameter: the body is checked at its rigid instance.
        if !pats.is_empty() {
            if let Some(t) = rest.take() {
                let before = dict_names.len();
                let mut names = Vec::new();
                let t = self.peel_polymorphic(
                    t,
                    &mut names,
                    &mut given_dicts,
                    recorded_skols,
                    &mut slot_skols[val_count],
                );
                dict_names.extend(names);
                for _ in before..dict_names.len() {
                    binders.push(None);
                }
                rest = Some(t);
            }
        }
        let mark = self.alt_begin();
        let track_args = arg_mults.iter().any(|m| !self.is_mult_many_pruned(m));
        let lam_res = self.with_tracking_usage(track_args, |tc| {
            let (cpats, pat_trees, trailing_ty) = tc.check_pats_with_ty_binders(
                pats,
                &slots,
                &slot_skols,
                track_args || tc.usage_depth > 0,
            )?;
            let givens_len = tc.givens.len();
            for (p, d) in &given_dicts {
                tc.add_given(super::Given { pred: p.clone(), ev: Core::Var(d.clone()) });
            }
            let outer = if given_dicts.is_empty() { None } else { Some(std::mem::take(&mut tc.wanted)) };
            let trailing_skols = &slot_skols[val_count][trailing_ty..];
            let body_res = match &rest {
                Some(r) => tc.check_with_ty_binders(body, r, trailing_skols).map(|c| (c, r.clone())),
                None => tc.infer(body),
            };
            let (cbody, tbody) = match body_res {
                Ok(x) => x,
                Err(e) => {
                    if let Some(outer) = outer {
                        tc.wanted = outer;
                    }
                    tc.givens.truncate(givens_len);
                    return Err(e);
                }
            };
            let cbody = match outer {
                Some(outer) => {
                    let inner = std::mem::replace(&mut tc.wanted, outer);
                    let (binds, residual) = tc.solve(inner)?;
                    tc.wanted.extend(residual);
                    wrap_let(binds, cbody)
                }
                None => cbody,
            };
            tc.givens.truncate(givens_len);
            Ok((cpats, pat_trees, cbody, tbody))
        });
        let ((mut cpats, pat_trees, cbody, tbody), mut body_usage) = match lam_res {
            Ok(x) => x,
            Err(e) => {
                self.alt_abort(mark);
                return Err(e);
            }
        };
        if track_args || self.usage_depth > 0 {
            for (pt, m) in pat_trees.iter().zip(&arg_mults).rev() {
                if !self.is_mult_many_pruned(m) {
                    let actual = pt.consume(&mut body_usage, &self.metas);
                    self.check_sub_usage(actual, m, pt.loc(), pt.binder_name())?;
                } else {
                    let mut bound = Vec::new();
                    pt.collect_bound(&mut bound);
                    body_usage.remove_vars(&bound);
                }
            }
            if self.usage_depth > 0 {
                self.cur_usage.add_assign(body_usage);
            }
        }
        let cbody = match self.alt_end_pats(mark, &mut cpats, CBody::Expr(cbody))? {
            CBody::Expr(c) => c,
            other => {
                let mut fresh = |b: &str| self.fresh_name(b);
                compile_body(&other, Core::Fail("guard".into()), &mut fresh)
            }
        };
        let val_arg_count = arg_tys.len();
        let scruts: Vec<String> = (0..val_arg_count).map(|_| self.fresh_name("arg")).collect();
        let matched = if val_arg_count == 0 {
            cbody
        } else {
            let val_pats_owned: Vec<Pat>;
            let val_pats_slice: &[Pat] = if !has_vis_ty && val_count == pats.len() {
                pats
            } else {
                let mut slot_idx = 0usize;
                val_pats_owned = pats
                    .iter()
                    .filter(|p| {
                        if matches!(p, Pat::TyArg(..)) {
                            return false;
                        }
                        let keep = matches!(slots.get(slot_idx), Some(ParamSlot::Val(_)));
                        slot_idx += 1;
                        keep
                    })
                    .cloned()
                    .collect();
                &val_pats_owned
            };
            self.check_uni_patterns(val_pats_slice, &arg_tys, loc, super::patcheck::UniContext::Lambda);
            let rows = vec![Row {
                pats: cpats,
                body: CBody::Expr(cbody),
            }];
            let fail = Core::Fail("Non-exhaustive patterns in lambda".into());
            let mut fresh = |b: &str| self.fresh_name(b);
            compile_rows(&scruts, &rows, fail, &mut fresh)
        };
        let mut core = matched;
        let has_one_shot = self.module != "GHC.Magic" && self.vars.contains_key("GHC.Magic.oneShot");
        let mut dicts = dict_names.iter().rev();
        for b in binders.iter().rev() {
            let (name, is_state) = match b {
                Some(k) => (
                    scruts[*k].clone(),
                    has_one_shot
                        && matches!(
                            self.metas.zonk(&arg_tys[*k]).split_apps().0,
                            Ty::Con(c) if c == "GHC.Prim.State#"
                        ),
                ),
                None => (dicts.next().cloned().unwrap_or_default(), false),
            };
            core = Core::Lam(name, Box::new(core));
            if is_state {
                core = Core::App(Box::new(Core::Var("GHC.Magic.oneShot".into())), Box::new(core));
            }
        }
        let fn_ty = if has_vis_ty {
            expected.cloned().unwrap_or_else(|| {
                arg_mults
                    .into_iter()
                    .zip(arg_tys)
                    .rev()
                    .fold(tbody, |acc, (m, a)| Ty::mult_fun(m, a, acc))
            })
        } else {
            arg_mults
                .into_iter()
                .zip(arg_tys)
                .rev()
                .fold(tbody, |acc, (m, a)| Ty::mult_fun(m, a, acc))
        };
        Ok((core, fn_ty))
    }

    /// An application spine `f a1 .. an`: the head is inferred and each argument is checked
    /// against its parameter type. With an expected type, the result is unified with it before
    /// the arguments are checked, so that their constraints are solved at the known type.
    /// Returns the Core and the result type.
    fn infer_spine(&mut self, e: &Expr, expected: Option<&Ty>) -> TR<(Core, Ty)> {
        let mut spine: Vec<&Expr> = Vec::new();
        let mut head = e;
        while let Expr::App(f, a) = head {
            spine.push(a.as_ref());
            head = f.as_ref();
        }
        spine.reverse();
        self.infer_app_spine(head, spine, expected)
    }

    fn infer_app_spine<'a>(
        &mut self,
        mut head: &'a Expr,
        mut spine: Vec<&'a Expr>,
        expected: Option<&Ty>,
    ) -> TR<(Core, Ty)> {
        // `f $ x` is `f x`, as GHC types and desugars it: no thunk for the argument of `$`, and
        // `f` may be polymorphic (`runST $ do ..`). Under `LinearTypes`, `($) :: (a -> b) -> a -> b`
        // requires the arrow taking `spine[1]` (at index `dollar_idx`) to have multiplicity `Many`,
        // and scales both the entire `spine[0]` expression and `spine[1]` by `Many`.
        let mut dollar_idx: Option<usize> = None;
        if let Expr::Var(q, _) = head {
            if spine.len() >= 2 && qkey(q) == "GHC.Internal.Base.$" {
                let fn_expr = spine.remove(0);
                // Peel `fn_expr` unless it is itself a `$` application (so nested `(f $ a) $ b`
                // preserves the inner `$` boundary).
                let mut fn_args: Vec<&Expr> = Vec::new();
                let mut fn_head = fn_expr;
                while let Expr::App(f, a) = fn_head {
                    fn_args.push(a.as_ref());
                    fn_head = f.as_ref();
                }
                let inner_is_dollar = matches!(fn_head, Expr::Var(q2, _) if fn_args.len() >= 2 && qkey(q2) == "GHC.Internal.Base.$");
                let force = self.linear_types || self.usage_depth > 0;
                if inner_is_dollar {
                    head = fn_expr;
                    dollar_idx = force.then_some(0);
                } else {
                    fn_args.reverse();
                    let k = fn_args.len();
                    fn_args.extend(spine);
                    head = fn_head;
                    spine = fn_args;
                    dollar_idx = force.then_some(k);
                }
            }
        }
        let track_usage = self.usage_depth > 0;
        let ((mut core, mut tf), u_head) = if track_usage {
            self.with_usage_scope(|tc| tc.infer(head))?
        } else {
            (self.infer(head)?, UsageEnv::empty())
        };
        let mut val_spine: Vec<(usize, &Expr)> = Vec::with_capacity(spine.len());
        let mut val_dollar_idx: Option<usize> = None;
        let mut params = Vec::with_capacity(spine.len());
        let mut mults: Vec<Option<Ty>> = if track_usage { Vec::with_capacity(spine.len()) } else { Vec::new() };
        // Dictionaries of polymorphic results met in the middle of the spine: (number of value
        // arguments applied before them, predicates).
        let mut mid_dicts: Vec<(usize, Vec<Pred>)> = Vec::new();
        for arg_idx in 0..spine.len() {
            // A polymorphic result applied to further arguments (`unPut p k` with a rank-N field) is
            // instantiated first.
            let mut found: Vec<Pred> = Vec::new();
            loop {
                match self.metas.prune(&tf) {
                    Ty::Forall(ids, ps, body) => {
                        let args = self.metas.instantiate_bound(&ids, self.level);
                        found.extend(ps.iter().map(|p| super::types::subst_bound_pred(p, &ids, &args)));
                        tf = super::types::subst_bound(&body, &ids, &args);
                    }
                    // A constrained result (a field `Render doc => Renderer doc -> Int -> doc`)
                    // takes its dictionaries before the next argument.
                    Ty::Qual(ps, body) => {
                        found.extend(ps);
                        tf = (*body).clone();
                    }
                    _ => break,
                }
            }
            if !found.is_empty() {
                mid_dicts.push((params.len(), found));
            }
            if let Ty::ForallVis(id, body) = self.metas.prune(&tf) {
                let ty_arg = self.expr_to_visible_type_arg(spine[arg_idx])?;
                tf = super::types::subst_bound(&body, &[id], std::slice::from_ref(&ty_arg));
                continue;
            }
            let force_many = dollar_idx == Some(arg_idx);
            if force_many {
                val_dollar_idx = Some(val_spine.len());
            }
            let (mult, arg, res) = match self.metas.prune(&tf).as_fun_mult_opt() {
                Some((m, x, y)) => {
                    if force_many {
                        if let Some(m) = m {
                            self.unify_at(m, &Ty::con(MULT_MANY))?;
                        }
                    }
                    let m_owned = if track_usage { m.cloned() } else { None };
                    (m_owned, x.clone(), y.clone())
                }
                None => {
                    let x = self.meta();
                    let y = self.meta();
                    let (m_owned, expected_fun) = if (self.linear_types || track_usage) && !force_many {
                        let m = self.fresh_mult_meta();
                        let f = Ty::mult_fun(m.clone(), x.clone(), y.clone());
                        (if track_usage { Some(m) } else { None }, f)
                    } else {
                        (None, Ty::fun(x.clone(), y.clone()))
                    };
                    if let Err(err) = self.unify_at(&tf, &expected_fun) {
                        let result = self.normalize(&tf);
                        if matches!(result.split_apps().0, Ty::Con(c) if !self.env.families.contains_key(c)) {
                            if let Expr::Var(q, _) | Expr::Con(q, _) = head {
                                let name = q.name.split('%').next().unwrap_or(&q.name);
                                let used = arg_idx;
                                let word = if used == 1 { "argument" } else { "arguments" };
                                let supplied = spine.len();
                                let ty = self.show(&result);
                                return Err(super::TcError { loc: head.loc(), msg: format!(
                                    "Too many arguments for ‘{name}’\nThis call supplies {supplied}. After {used} {word}, the type is ‘{ty}’."
                                ) });
                            }
                        }
                        return Err(err);
                    }
                    (m_owned, x, y)
                }
            };
            if track_usage {
                mults.push(mult);
            }
            val_spine.push((arg_idx, spine[arg_idx]));
            params.push(arg);
            tf = res;
        }
        // A result of a polymorphic type (a rank-N field, `unQ q`) is instantiated where it is used.
        let mut pending_dicts: Vec<Pred> = Vec::new();
        loop {
            match self.metas.prune(&tf) {
                Ty::Forall(ids, ps, body) => {
                    let args = self.metas.instantiate_bound(&ids, self.level);
                    pending_dicts.extend(ps.iter().map(|p| super::types::subst_bound_pred(p, &ids, &args)));
                    tf = super::types::subst_bound(&body, &ids, &args);
                }
                Ty::Qual(ps, body) if !spine.is_empty() => {
                    pending_dicts.extend(ps);
                    tf = (*body).clone();
                }
                _ => break,
            }
        }
        let call_loc = self.loc;
        let defer_subsume = self.deep_subsumption
            && expected.is_some_and(|ty| self.needs_deep_subsumption(&tf, ty));
        // Unifying a result that mentions a type family (`PatchId ?p`) with an unbound meta
        // before checking value arguments can prematurely bind that meta to the stuck family
        // application, creating an occurs-under-family cycle when an argument later determines `?p`.
        let defer_result_unify = !defer_subsume
            && !val_spine.is_empty()
            && expected.is_some_and(|ty| {
                matches!(self.metas.prune(ty).strip_kind_sig(), Ty::Meta(_))
                    && self.mentions_family(&tf)
            });
        if let Some(ty) = expected {
            if !defer_subsume && !defer_result_unify {
                self.unify_at(&tf, ty)?;
            }
        }
        // Lambdas are checked after the other arguments: their parameter types are often fixed
        // by those, and a GADT pattern in a lambda must not fix them first.
        // An argument checked under dictionaries (`(Throws e => IO a) -> (e -> IO a) -> ..`) comes
        // last: its dictionaries' types are often fixed by the other arguments, and its wanted
        // constraints are solved by them when it is checked.
        let constrained = |tc: &Self, p: &Ty| {
            let mut cur = tc.metas.prune(p);
            loop {
                match cur {
                    Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                        if !ps.is_empty() {
                            return true;
                        }
                        cur = tc.metas.prune(&b);
                    }
                    Ty::ForallVis(_, b) => cur = tc.metas.prune(&b),
                    other if tc.deep_subsumption => match other.as_fun() {
                        Some((_, res)) => cur = tc.metas.prune(res),
                        None => return false,
                    },
                    _ => return false,
                }
            }
        };
        let mut checked: Vec<Option<Core>> = (0..val_spine.len()).map(|_| None).collect();
        let mut arg_usages: Vec<Option<UsageEnv>> = if track_usage {
            (0..val_spine.len()).map(|_| None).collect()
        } else {
            Vec::new()
        };
        for pass in 0..3 {
            if pass > 0 && checked.iter().all(Option::is_some) {
                break;
            }
            if pass == 2 {
                // Functional dependencies from earlier arguments (`Dict \\ f \\ g` where
                // `HasDict c e | e -> c`) may determine a constraint variable before a constrained
                // argument (`c => r`) is checked under it.
                self.improve_pending_wanteds()?;
            }
            for (i, ((orig_idx, a), p)) in val_spine.iter().zip(&params).enumerate() {
                let rank = if constrained(self, p) {
                    2
                } else if self.is_deferred_arg(a) {
                    1
                } else {
                    0
                };
                if rank == pass && checked[i].is_none() {
                    let check_one = |tc: &mut Self| {
                        tc.check_arg(a, p).map_err(|mut err| {
                            if let Expr::Var(q, _) | Expr::Con(q, _) = head {
                                let name = q.name.split('%').next().unwrap_or(&q.name);
                                if !name.starts_with('$') {
                                    err.msg.push_str(&format!("\nIn argument {} of ‘{name}’", orig_idx + 1));
                                }
                            }
                            err
                        })
                    };
                    if track_usage {
                        let (c, u) = self.with_usage_scope(check_one)?;
                        checked[i] = Some(c);
                        arg_usages[i] = Some(u);
                    } else {
                        checked[i] = Some(check_one(self)?);
                    }
                }
            }
        }
        if track_usage {
            if let Some(didx) = val_dollar_idx {
                let mut fn_usage = u_head;
                for (u_opt, mult) in arg_usages.iter_mut().take(didx).zip(&mults) {
                    if let Some(mut u_arg) = u_opt.take() {
                        match mult {
                            Some(m) => u_arg.scale_by_ty(&self.metas, m),
                            None => u_arg.scale_by(&Usage::Many),
                        }
                        fn_usage.add_assign(u_arg);
                    }
                }
                fn_usage.scale_by(&Usage::Many);
                self.cur_usage.add_assign(fn_usage);
                for (i, (u_opt, mult)) in arg_usages.into_iter().zip(&mults).enumerate().skip(didx) {
                    if let Some(mut u_arg) = u_opt {
                        if i == didx {
                            u_arg.scale_by(&Usage::Many);
                        } else {
                            match mult {
                                Some(m) => u_arg.scale_by_ty(&self.metas, m),
                                None => u_arg.scale_by(&Usage::Many),
                            }
                        }
                        self.cur_usage.add_assign(u_arg);
                    }
                }
            } else {
                self.cur_usage.add_assign(u_head);
                for (u_opt, mult) in arg_usages.into_iter().zip(&mults) {
                    if let Some(mut u_arg) = u_opt {
                        match mult {
                            Some(m) => u_arg.scale_by_ty(&self.metas, m),
                            None => u_arg.scale_by(&Usage::Many),
                        }
                        self.cur_usage.add_assign(u_arg);
                    }
                }
            }
        }
        // An argument of an unlifted type is evaluated before the call, as in GHC: the primitive it
        // comes from has its effect then. It is bound by a case around the application.
        let mut eager: Vec<(String, Core)> = Vec::new();
        let loc0 = self.loc;
        for (i, (c, p)) in checked.into_iter().flatten().zip(&params).enumerate() {
            while let Some(pos) = mid_dicts.iter().position(|(k, _)| *k == i) {
                let (_, ps) = mid_dicts.remove(pos);
                core = self.apply_dicts(core, ps, loc0);
            }
            let c = if !matches!(c, Core::Var(_) | Core::Lit(_)) && self.is_unlifted(p) {
                let v = self.fresh_name("u");
                eager.push((v.clone(), c));
                Core::Var(v)
            } else {
                c
            };
            core = Core::App(Box::new(core), Box::new(c));
        }
        for (_, ps) in mid_dicts {
            core = self.apply_dicts(core, ps, loc0);
        }
        for (v, c) in eager.into_iter().rev() {
            core = Core::Case(Box::new(c), v, vec![crate::core::Alt::Default(core)]);
        }
        let loc = self.loc;
        let core = self.apply_dicts(core, pending_dicts, loc);
        if defer_subsume {
            if let Some(ty) = expected {
                let core = self.subsume(core, &tf, ty)?;
                return Ok((core, ty.clone()));
            }
        }
        if defer_result_unify {
            if let Some(ty) = expected {
                self.loc = call_loc;
                self.unify_at(&tf, ty)?;
            }
        }
        Ok((core, tf))
    }

    /// A left operator section `(e \`op\`)`: typed identically to the partial application `op e`
    /// so rank-N parameters of `op` and expected types propagate into `e`.
    fn infer_left_section(
        &mut self,
        arg: &Expr,
        op: &QName,
        loc: Loc,
        expected: Option<&Ty>,
    ) -> TR<(Core, Ty)> {
        self.loc = loc;
        let head = if boxing_types(&self.resolve_key(&qkey(op))).is_some() {
            Expr::Con(op.clone(), loc)
        } else {
            Expr::Var(op.clone(), loc)
        };
        let (core, ty) = self.infer_app_spine(&head, vec![arg], expected)?;
        if !self.postfix_operators {
            let a = self.meta();
            let b = self.meta();
            self.unify_at(&ty, &Ty::fun(a, b))?;
        }
        Ok((core, ty))
    }

    /// A right operator section `(\`op\` e)`: infers `op`, peels its first two arrow parameters
    /// (instantiating any intermediate quantifiers/constraints), propagates `expected` if given,
    /// and checks `e` against the second parameter type so rank-N second parameters work.
    fn infer_right_section(
        &mut self,
        op: &QName,
        e: &Expr,
        loc: Loc,
        expected: Option<&Ty>,
    ) -> TR<(Core, Ty)> {
        self.loc = loc;
        let track_usage = self.usage_depth > 0;
        let ((mut cf, mut tf), u_f) = if track_usage {
            self.with_usage_scope(|tc| tc.infer_op(op, loc))?
        } else {
            (self.infer_op(op, loc)?, UsageEnv::empty())
        };
        let mut dicts1: Vec<Pred> = Vec::new();
        loop {
            match self.metas.prune(&tf) {
                Ty::Forall(ids, ps, body) => {
                    let args = self.metas.instantiate_bound(&ids, self.level);
                    dicts1.extend(
                        ps.iter()
                            .map(|p| super::types::subst_bound_pred(p, &ids, &args)),
                    );
                    tf = super::types::subst_bound(&body, &ids, &args);
                }
                Ty::Qual(ps, body) => {
                    dicts1.extend(ps);
                    tf = (*body).clone();
                }
                _ => break,
            }
        }
        cf = self.apply_dicts(cf, dicts1, loc);
        let (m1, x, mut tf2) = match self.metas.prune(&tf).as_fun_mult_opt() {
            Some((m, a, b)) => (
                m.cloned().unwrap_or_else(|| Ty::con(MULT_MANY)),
                a.clone(),
                b.clone(),
            ),
            None => {
                let x = self.meta();
                let y = self.meta();
                let m1 = if self.linear_types || track_usage {
                    self.fresh_mult_meta()
                } else {
                    Ty::con(MULT_MANY)
                };
                self.unify_at(&tf, &Ty::mult_fun(m1.clone(), x.clone(), y.clone()))?;
                (m1, x, y)
            }
        };
        let mut dicts2: Vec<Pred> = Vec::new();
        loop {
            match self.metas.prune(&tf2) {
                Ty::Forall(ids, ps, body) => {
                    let args = self.metas.instantiate_bound(&ids, self.level);
                    dicts2.extend(
                        ps.iter()
                            .map(|p| super::types::subst_bound_pred(p, &ids, &args)),
                    );
                    tf2 = super::types::subst_bound(&body, &ids, &args);
                }
                Ty::Qual(ps, body) => {
                    dicts2.extend(ps);
                    tf2 = (*body).clone();
                }
                _ => break,
            }
        }
        let (m2, param2, res) = match self.metas.prune(&tf2).as_fun_mult_opt() {
            Some((m, a, b)) => (
                m.cloned().unwrap_or_else(|| Ty::con(MULT_MANY)),
                a.clone(),
                b.clone(),
            ),
            None => {
                let a = self.meta();
                let r = self.meta();
                let m2 = if self.linear_types || track_usage {
                    self.fresh_mult_meta()
                } else {
                    Ty::con(MULT_MANY)
                };
                self.unify_at(&tf2, &Ty::mult_fun(m2.clone(), a.clone(), r.clone()))?;
                (m2, a, r)
            }
        };
        let sec_ty = Ty::mult_fun(m1, x, res);
        let defer_subsume = self.deep_subsumption
            && expected.is_some_and(|ty| self.needs_deep_subsumption(&sec_ty, ty));
        let defer_result_unify = !defer_subsume
            && expected.is_some_and(|ty| {
                matches!(self.metas.prune(ty).strip_kind_sig(), Ty::Meta(_))
                    && self.mentions_family(&sec_ty)
            });
        if let Some(ty) = expected {
            if !defer_subsume && !defer_result_unify {
                self.unify_at(&sec_ty, ty)?;
            }
        }
        let (ce, mut u_e) = if track_usage {
            self.with_usage_scope(|tc| tc.check_arg(e, &param2))?
        } else {
            (self.check_arg(e, &param2)?, UsageEnv::empty())
        };
        if track_usage {
            u_e.scale_by_ty(&self.metas, &m2);
            self.cur_usage.add_assign(u_f);
            self.cur_usage.add_assign(u_e);
        }
        let xv = self.fresh_name("sx");
        let ev = self.fresh_name("se");
        let app1 = Core::App(Box::new(cf), Box::new(Core::Var(xv.clone())));
        let app1 = self.apply_dicts(app1, dicts2, loc);
        let body = Core::App(Box::new(app1), Box::new(Core::Var(ev.clone())));
        let core = if !matches!(ce, Core::Var(_) | Core::Lit(_)) && self.is_unlifted(&param2) {
            Core::Case(
                Box::new(ce),
                ev,
                vec![Alt::Default(Core::Lam(xv, Box::new(body)))],
            )
        } else {
            Core::Let(vec![(ev, ce)], Box::new(Core::Lam(xv, Box::new(body))))
        };
        if defer_subsume {
            if let Some(ty) = expected {
                self.loc = loc;
                let core = self.subsume(core, &sec_ty, ty)?;
                return Ok((core, ty.clone()));
            }
        }
        if defer_result_unify {
            if let Some(ty) = expected {
                self.loc = loc;
                self.unify_at(&sec_ty, ty)?;
            }
        }
        Ok((core, sec_ty))
    }

    /// Converts a term-syntax expression passed to a visible `forall a -> ...` parameter
    /// (`RequiredTypeArguments`) into its corresponding checker type (T2T conversion).
    fn expr_to_visible_type_arg(&mut self, e: &Expr) -> TR<Ty> {
        let loc = e.loc();
        self.loc = loc;
        match e {
            Expr::Var(q, loc) => {
                if q.qual.as_deref() == Some(crate::rename::SCOPED_TYVAR) {
                    if let Some((_, id, kind)) =
                        self.bound_scope.iter().rev().find(|(n, _, _)| n == &q.name)
                    {
                        return Ok(match kind {
                            Some(k) => Ty::kind_sig(Ty::Bound(*id), k.clone()),
                            None => Ty::Bound(*id),
                        });
                    }
                    if let Some((_, t)) = self.scoped.iter().rev().find(|(n, _)| n == &q.name) {
                        return Ok(t.clone());
                    }
                    return Err(super::TcError {
                        loc: *loc,
                        msg: format!("Not in scope: type variable ‘{}’", q.name),
                    });
                }
                if q.qual.is_none() {
                    if let Some((_, t)) =
                        self.visible_ty_binders.iter().rev().find(|(n, _)| n == &q.name)
                    {
                        return Ok(t.clone());
                    }
                }
                Err(super::TcError {
                    loc: *loc,
                    msg: format!(
                        "Term variable ‘{}’ cannot be used as a type argument",
                        display_qname_tc(q)
                    ),
                })
            }
            Expr::Con(q, loc) => self.con_to_visible_type_arg(q, *loc, &[]),
            Expr::App(..) => {
                let mut args: Vec<&Expr> = Vec::new();
                let mut head = e;
                while let Expr::App(f, a) = head {
                    args.push(a.as_ref());
                    head = f.as_ref();
                }
                args.reverse();
                let mut arg_tys = Vec::with_capacity(args.len());
                for a in args {
                    arg_tys.push(self.expr_to_visible_type_arg(a)?);
                }
                if let Expr::Con(q, loc) = head {
                    self.con_to_visible_type_arg(q, *loc, &arg_tys)
                } else {
                    let h = self.expr_to_visible_type_arg(head)?;
                    Ok(Ty::apps(h, arg_tys))
                }
            }
            Expr::Lit(l, _) => Ok(Ty::Con(match l {
                Lit::Int(s) => format!("#{s}"),
                Lit::Str(s) => format!("#{s:?}"),
                Lit::Char(c) => format!("#{c:?}"),
                Lit::Frac(s) => format!("#{s}"),
                Lit::Prim(p) => format!("#{p:?}"),
            })),
            Expr::Wild(_) => Ok(self.meta()),
            Expr::List(xs, _) => {
                let mut acc = Ty::Con("Builtin.'[]".into());
                for x in xs.iter().rev() {
                    let elem = self.expr_to_visible_type_arg(x)?;
                    acc = Ty::apps(Ty::Con("Builtin.':".into()), vec![elem, acc]);
                }
                Ok(acc)
            }
            Expr::Tuple(xs, loc) => {
                let mut elems = Vec::with_capacity(xs.len());
                for x in xs {
                    let Some(elem) = x else {
                        return Err(super::TcError {
                            loc: *loc,
                            msg: "Tuple section cannot be used as a type argument".into(),
                        });
                    };
                    elems.push(self.expr_to_visible_type_arg(elem)?);
                }
                Ok(Ty::tuple(elems))
            }
            Expr::Sig(inner, kind, _) => {
                let inner_ty = self.expr_to_visible_type_arg(inner)?;
                if !matches!(inner.as_ref(), Expr::Var(..))
                    && super::convert::is_applied_data_kind(kind)
                {
                    let k = self.convert_type(kind, &mut Vec::new())?;
                    Ok(Ty::kind_sig(inner_ty, k))
                } else {
                    Ok(inner_ty)
                }
            }
            Expr::EmbType(t, _) => self.visible_type_argument(t),
            _ => Err(super::TcError {
                loc,
                msg: "Illegal term expression in required type argument".into(),
            }),
        }
    }

    fn con_to_visible_type_arg(&mut self, q: &QName, loc: Loc, arg_tys: &[Ty]) -> TR<Ty> {
        self.loc = loc;
        if let Some(rest) = q.qual.as_deref().and_then(|m| m.strip_prefix(crate::rename::TYPE_CON_REF)) {
            let name = if rest.is_empty() {
                q.name.clone()
            } else {
                format!("{rest}.{}", q.name)
            };
            if name == super::types::FUN && !arg_tys.is_empty() {
                return Ok(if arg_tys[0].is_mult_many() {
                    Ty::apps(Ty::con(super::types::ARROW), arg_tys[1..].to_vec())
                } else {
                    Ty::apps(Ty::con(super::types::FUN), arg_tys.to_vec())
                });
            }
            return self.apply_synonym(&name, arg_tys, &mut Vec::new());
        }
        let key = qkey(q);
        let resolved = self.resolve_type(&key);
        if resolved == "Builtin.[]" && arg_tys.is_empty() {
            return Ok(Ty::Con("Builtin.'[]".into()));
        }
        if resolved == "Builtin.()"
            || resolved == "Builtin.[]"
            || super::types::tuple_arity(&resolved).is_some()
            || self.env.tycons.contains_key(&resolved)
            || self.env.synonyms.contains_key(&resolved)
            || self.env.families.contains_key(&resolved)
            || self.env.classes.contains_key(&resolved)
        {
            return self.apply_synonym(&resolved, arg_tys, &mut Vec::new());
        }
        if key == "Builtin.:" {
            return Ok(Ty::apps(Ty::Con("Builtin.':".into()), arg_tys.to_vec()));
        }
        let val_key = self.resolve_key(&key);
        if self.env.datacons.contains_key(&val_key) || val_key.starts_with("Builtin.") {
            let promoted = match val_key.rsplit_once('.') {
                Some((m, c)) => format!("{m}.'{c}"),
                None => format!("'{val_key}"),
            };
            return Ok(Ty::apps(Ty::Con(promoted), arg_tys.to_vec()));
        }
        Err(super::TcError {
            loc,
            msg: format!("Not in scope: type constructor or class ‘{}’", display_qname_tc(q)),
        })
    }

    /// Whether an argument should be checked after plain sibling arguments so they can fix its
    /// expected type first (lambdas, `\case`, and GADT-refining `case` expressions).
    fn is_deferred_arg(&self, a: &Expr) -> bool {
        match a {
            Expr::Lam(..) | Expr::LamCase(..) => true,
            Expr::Case(_, alts, _) => alts.iter().any(|alt| self.pat_has_gadt_refinement(&alt.pat)),
            _ => false,
        }
    }

    /// Whether a type is known to be unlifted (`State#`, `Int#`, ...): its values are never thunks.
    fn is_unlifted(&self, t: &Ty) -> bool {
        let head = self.metas.zonk(t);
        matches!(head.split_apps().0, Ty::Con(c) if c.ends_with('#'))
    }

    /// Checks an argument against its parameter type. A polymorphic or constrained parameter
    /// is checked under its rigid variables and dictionaries.
    fn check_arg(&mut self, a: &Expr, arg: &Ty) -> TR<Core> {
        self.check(a, arg)
    }

    /// Infers the type of an expression, producing Core.
    pub fn infer(&mut self, e: &Expr) -> TR<(Core, Ty)> {
        self.loc = e.loc();
        match e {
            Expr::Var(q, loc) if q.qual.as_deref() == Some(crate::rename::EXPR_HOLE) =>
                self.report_hole(&q.name, *loc, None),
            Expr::Var(q, loc) if q.qual.as_deref() == Some(crate::rename::SCOPED_TYVAR) => {
                Err(super::TcError {
                    loc: *loc,
                    msg: format!("Illegal term-level use of the type variable ‘{}’", q.name),
                })
            }
            Expr::Var(q, loc)
                if q.qual.is_none()
                    && self.visible_ty_binders.iter().any(|(n, _)| n == &q.name) =>
            {
                Err(super::TcError {
                    loc: *loc,
                    msg: format!(
                        "Illegal term-level use of the type variable ‘{}’",
                        display_qname_tc(q)
                    ),
                })
            }
            Expr::Var(q, loc) => {
                self.loc = *loc;
                let key = self.resolve_key(&qkey(q));
                let scheme = self
                    .lookup_var(&key)
                    .ok_or_else(|| super::TcError {
                        loc: *loc,
                        msg: format!("Variable not in scope: {}", display_qname_tc(q)),
                    })?;
                let (core, ty) = self.inst_var(&key, &scheme, *loc);
                Ok((core, ty))
            }
            Expr::Con(q, loc)
                if q.qual
                    .as_deref()
                    .is_some_and(|m| m.starts_with(crate::rename::TYPE_CON_REF)) =>
            {
                Err(super::TcError {
                    loc: *loc,
                    msg: format!("Data constructor not in scope: {}", q.name),
                })
            }
            Expr::Con(q, loc) => {
                self.loc = *loc;
                let key = self.resolve_key(&qkey(q));
                if let Some((prim, boxed)) = boxing_types(&key) {
                    // I#, D#, C#: boxing is the identity on the runtime representation.
                    let f = Core::Lam("box%".into(), Box::new(Core::Var("box%".into())));
                    let m = if self.linear_types || self.usage_depth > 0 {
                        self.fresh_mult_meta()
                    } else {
                        Ty::con(MULT_MANY)
                    };
                    return Ok((f, Ty::mult_fun(m, Ty::con(prim), Ty::con(boxed))));
                }
                let scheme = self.lookup_var(&key).ok_or_else(|| super::TcError {
                    loc: *loc,
                    msg: format!("Data constructor not in scope: {}", display_qname_tc(q)),
                })?;
                Ok(self.inst_var(&key, &scheme, *loc))
            }
            Expr::Lit(l, loc) => {
                self.loc = *loc;
                self.infer_lit(l)
            }
            Expr::App(..) => self.infer_spine(e, None),
            Expr::TyApp(..) => {
                // `f @T1 @T2`: the explicit types instantiate the leading quantified variables.
                let mut tys: Vec<&Type> = Vec::new();
                let mut head = e;
                while let Expr::TyApp(f, t, _) = head {
                    tys.push(t);
                    head = f;
                }
                tys.reverse();
                let (q, loc) = match head {
                    Expr::Var(q, loc) | Expr::Con(q, loc) => (q, *loc),
                    _ => {
                        return self.err("Visible type application is supported only on variables and constructors")
                    }
                };
                self.loc = loc;
                let key = self.resolve_key(&qkey(q));
                let scheme = self.lookup_var(&key).ok_or_else(|| super::TcError {
                    loc,
                    msg: format!("Variable not in scope: {}", display_qname_tc(q)),
                })?;
                let explicit = tys.iter().map(|t| self.visible_type_argument(t)).collect::<TR<Vec<_>>>()?;
                // A rank-N variable (a lambda-bound `k :: forall s. ...`) takes the rest at its
                // inner `forall`s, instantiated at the use.
                let available = scheme.visible.len() + self.inner_forall_arity(&scheme.ty);
                if let Some(extra) = tys.get(available) {
                    let occ = super::types::unqualify(&key);
                    let binders: Vec<_> = (0..scheme.nvars).map(|i| {
                        let name = self.show(&Ty::Gen(i));
                        if scheme.visible.contains(&i) { name } else { format!("{{{name}}}") }
                    }).collect();
                    let ty = self.show_signature(&scheme, &self.show(&scheme.ty), false, Some(&binders));
                    let msg = if available == 0 {
                        format!("‘{occ}’ has no type variables available for visible type application")
                    } else {
                        let argument = if available == 1 { "argument" } else { "arguments" };
                        format!("‘{occ}’ accepts only {available} visible type {argument}")
                    };
                    return Err(super::TcError { loc: extra.loc(), msg: format!("{msg}\nType: {ty}") });
                }
                let mark = self.wanted.len();
                let res = self.inst_var_explicit(&key, &scheme, loc, &explicit);
                let hint_sites: Vec<(String, &Type)> = scheme
                    .preds
                    .iter()
                    .zip(self.wanted[mark.min(self.wanted.len())..].iter())
                    .filter_map(|(pred_template, w)| {
                        if pred_template.class == super::solve::TYPEABLE_CLASS && pred_template.args.len() == 1 {
                            if let Ty::Gen(v) = pred_template.args[0] {
                                let pos = scheme.visible.iter().position(|&idx| idx == v)?;
                                let ast_ty = *tys.get(pos)?;
                                return Some((w.ev.clone(), ast_ty));
                            }
                        }
                        None
                    })
                    .collect();
                for (ev, ast_ty) in hint_sites {
                    if let Some(k) = self.ast_type_kind_hint(ast_ty) {
                        self.typeable_kind_hints.insert(ev, k);
                    }
                }
                Ok(res)
            }
            Expr::OpChain(_, loc) => {
                self.loc = *loc;
                self.err("internal: unresolved operator chain")
            }
            Expr::Lam(pats, body, loc) => self.lambda(pats, body, *loc, None),
            Expr::Splice(true, e, loc) => {
                // `$$(e)` in a typed quotation: `e :: Code m t` stands for a `t`. Outside one, it
                // is a typed splice that has run (the type of its result): `e :: Code Q t`.
                self.loc = *loc;
                let (_, te) = self.infer(e)?;
                let m = self.quote_monads.last().cloned().unwrap_or_else(|| Ty::con("GHC.Internal.TH.Syntax.Q"));
                let t = self.meta();
                self.unify_at(&te, &Ty::apps(Ty::con("GHC.Internal.TH.Syntax.Code"), vec![m, t.clone()]))?;
                Ok((Core::Fail("hsc: Template Haskell splices cannot be run yet".into()), t))
            }
            Expr::Splice(false, _, loc) => {
                self.loc = *loc;
                self.err("Template Haskell splices are not supported yet")
            }
            Expr::NameQuote(_, _, loc) | Expr::QuoteType(_, loc) | Expr::QuotePat(_, loc) | Expr::QuoteDecls(_, loc) => {
                self.loc = *loc;
                self.err("internal: a quotation reached the type checker")
            }
            Expr::Quote(kind, body, loc) => {
                // A quotation has the type GHC gives it: `Quote m => m Exp` (or `m [Dec]`, `m Type`,
                // `m Pat`), and `Quote m => Code m t` for a typed quotation of an expression of type
                // `t`. Running Template Haskell code is not supported yet: the value is an error.
                self.loc = *loc;
                const TH: &str = "GHC.Internal.TH.Syntax";
                if self.env.classes.get(&format!("{TH}.Quote")).is_none() {
                    return self.err("Template Haskell quotations need GHC.Internal.TH.Syntax (import Language.Haskell.TH.Syntax)");
                }
                let m = self.meta();
                let ev = self.fresh_name("quote");
                self.wanted.push(super::Wanted {
                    pred: super::types::Pred { class: format!("{TH}.Quote"), args: vec![m.clone()] },
                    ev,
                    loc: *loc,
                    origin: super::WantedOrigin::Quote,
                });
                let ty = match (*kind, body) {
                    ('T', Some(b)) => {
                        self.quote_monads.push(m.clone());
                        let r = self.infer(b);
                        self.quote_monads.pop();
                        let (_, t) = r?;
                        Ty::apps(Ty::con(&format!("{TH}.Code")), vec![m, t])
                    }
                    ('e', Some(b)) => {
                        // An untyped quotation's body is not type-checked by GHC either; its names
                        // are resolved.
                        let _ = b;
                        Ty::app(m, Ty::con(&format!("{TH}.Exp")))
                    }
                    ('d', _) => Ty::app(m, Ty::list(Ty::con(&format!("{TH}.Dec")))),
                    ('t', _) => Ty::app(m, Ty::con(&format!("{TH}.Type"))),
                    _ => Ty::app(m, Ty::con(&format!("{TH}.Pat"))),
                };
                Ok((Core::Fail("hsc: Template Haskell quotations cannot be run yet".into()), ty))
            }
            Expr::IPVar(name, loc) => {
                // An implicit parameter is a wanted constraint whose evidence is its value.
                self.loc = *loc;
                let t = self.meta();
                let ev = self.fresh_name("ip");
                self.wanted.push(super::Wanted {
                    pred: super::types::Pred { class: format!("?{name}"), args: vec![t.clone()] },
                    ev: ev.clone(),
                    loc: *loc,
                    origin: super::WantedOrigin::ImplicitParam(name.clone()),
                });
                Ok((Core::Var(ev), t))
            }
            Expr::Let(decls, body, loc) if decls.iter().any(|d| matches!(d, Decl::IPBind { .. })) => {
                // `let ?x = e in body`: the bindings are givens for the body.
                self.loc = *loc;
                let mut bindings: Vec<(String, Core)> = Vec::new();
                let mut givens: Vec<super::Given> = Vec::new();
                for d in decls {
                    if let Decl::IPBind { name, expr, loc } = d {
                        self.loc = *loc;
                        let (ce, te) = self.infer(expr)?;
                        let ev = self.fresh_name("ip");
                        bindings.push((ev.clone(), ce));
                        givens.push(super::Given {
                            pred: super::types::Pred { class: format!("?{name}"), args: vec![te] },
                            ev: Core::Var(ev),
                        });
                    }
                }
                let givens_len = self.givens.len();
                self.givens.extend(givens);
                let outer = std::mem::take(&mut self.wanted);
                let r = self.infer(body);
                let inner = std::mem::replace(&mut self.wanted, outer);
                let (cb, tb) = match r {
                    Ok(x) => x,
                    Err(e) => {
                        self.givens.truncate(givens_len);
                        return Err(e);
                    }
                };
                let (ev_binds, residual) = self.solve(inner)?;
                self.wanted.extend(residual);
                self.givens.truncate(givens_len);
                Ok((wrap_let(bindings, wrap_let(ev_binds, cb)), tb))
            }
            Expr::Let(decls, body, loc) => {
                self.loc = *loc;
                let known_mark = self.known_cons.len();
                let res = self.infer_let(decls, body);
                self.known_cons.truncate(known_mark);
                res
            }
            Expr::If(c, t, f, loc) => {
                self.loc = *loc;
                let bool_ty = self.bool_ty();
                let (cc, ct, tt, cf) = if self.usage_depth > 0 {
                    let (cc, u_c) = self.with_usage_scope(|tc| tc.check(c, &bool_ty))?;
                    let ((ct, tt), u_t) = self.with_usage_scope(|tc| tc.infer(t))?;
                    let (cf, u_f) = self.with_usage_scope(|tc| tc.check(f, &tt))?;
                    self.cur_usage.add_assign(u_c);
                    self.cur_usage.add_assign(UsageEnv::sup(u_t, u_f));
                    (cc, ct, tt, cf)
                } else {
                    let cc = self.check(c, &bool_ty)?;
                    let (ct, tt) = self.infer(t)?;
                    let cf = self.check(f, &tt)?;
                    (cc, ct, tt, cf)
                };
                let b = self.fresh_name("if");
                Ok((
                    Core::Case(
                        Box::new(cc),
                        b,
                        vec![
                            Alt::Con(crate::core::matcher::TRUE.into(), vec![], ct),
                            Alt::Default(cf),
                        ],
                    ),
                    tt,
                ))
            }
            Expr::MultiIf(alts, loc) => {
                let r = self.meta();
                let core = self.check_multi_if_expr(alts, &r, *loc)?;
                Ok((core, r))
            }
            Expr::Case(scrut, alts, loc) => {
                let r = self.meta();
                let core = self.check_case(scrut, alts, &r, *loc)?;
                Ok((core, r))
            }
            Expr::LamCase(alts, loc) => {
                self.loc = *loc;
                let mult = if self.linear_types || self.usage_depth > 0 {
                    self.fresh_mult_meta()
                } else {
                    Ty::con(MULT_MANY)
                };
                let a = self.meta();
                let r = self.meta();
                let x = self.fresh_name("lc");
                let rows = self.check_lam_case_rows(alts, &a, &r, &mult)?;
                self.check_case_exhaustiveness(alts, &a, *loc, super::patcheck::CaseContext::LamCase);
                let mut fresh = |b: &str| self.fresh_name(b);
                let matched = compile_rows(
                    std::slice::from_ref(&x),
                    &rows,
                    Core::Fail("Non-exhaustive patterns in \\case".into()),
                    &mut fresh,
                );
                Ok((Core::Lam(x, Box::new(matched)), Ty::mult_fun(mult, a, r)))
            }
            Expr::Do(stmts, loc) => {
                self.loc = *loc;
                if self.applicative_do {
                    if let Some(e) = applicative_do(stmts, *loc) {
                        return self.infer(&e);
                    }
                }
                let desugared = self.desugar_do(stmts, *loc)?;
                self.infer(&desugared)
            }
            Expr::Tuple(elems, loc) => {
                self.loc = *loc;
                if elems.iter().all(|e| e.is_some()) {
                    let mut cores = Vec::with_capacity(elems.len());
                    let mut tys = Vec::with_capacity(elems.len());
                    for e in elems.iter().flatten() {
                        let (c, t) = self.infer(e)?;
                        cores.push(c);
                        tys.push(t);
                    }
                    // A component of an unlifted type (the `State#` of `(# copy# .. s, () #)`) is
                    // evaluated when the tuple is built, as GHC evaluates unlifted expressions: it
                    // is where the primitive has its effect.
                    let mut eager: Vec<(String, Core)> = Vec::new();
                    for (c, t) in cores.iter_mut().zip(&tys) {
                        if !matches!(c, Core::Var(_) | Core::Lit(_)) && self.is_unlifted(t) {
                            let v = self.fresh_name("ut");
                            eager.push((v.clone(), std::mem::replace(c, Core::Var(v))));
                        }
                    }
                    let name = Ty::tuple_con(elems.len());
                    let mut core = Core::Con(name, cores);
                    for (v, c) in eager.into_iter().rev() {
                        core = Core::Case(Box::new(c), v, vec![crate::core::Alt::Default(core)]);
                    }
                    Ok((core, Ty::tuple(tys)))
                } else {
                    // A tuple section: the holes become lambda parameters.
                    let mut params = Vec::new();
                    let mut items = Vec::with_capacity(elems.len());
                    for el in elems {
                        match el {
                            Some(x) => items.push(Some(x.clone())),
                            None => {
                                let name = self.fresh_name("ts");
                                params.push(Pat::Var(name.clone(), *loc));
                                items.push(Some(var(&name, *loc)));
                            }
                        }
                    }
                    let body = Expr::Tuple(items, *loc);
                    self.infer(&Expr::Lam(params, Box::new(body), *loc))
                }
            }
            Expr::List(elems, loc) => {
                self.loc = *loc;
                let elem = self.meta();
                let cores = if self.overloaded_lists && self.usage_depth > 0 {
                    let (cs, mut u_elems) = self.with_usage_scope(|tc| {
                        let mut cs = Vec::with_capacity(elems.len());
                        for e in elems {
                            cs.push(tc.check(e, &elem)?);
                        }
                        Ok(cs)
                    })?;
                    u_elems.scale_by(&Usage::Many);
                    self.cur_usage.add_assign(u_elems);
                    cs
                } else {
                    let mut cs = Vec::with_capacity(elems.len());
                    for e in elems {
                        cs.push(self.check(e, &elem)?);
                    }
                    cs
                };
                let n = cores.len();
                let mut core = Core::Con("Builtin.[]".into(), vec![]);
                for c in cores.into_iter().rev() {
                    core = Core::Con("Builtin.:".into(), vec![c, core]);
                }
                if self.overloaded_lists {
                    // `fromListN n [..]` at any IsList type.
                    let (f, fty) = self.lookup_inst("GHC.Internal.IsList.fromListN")?;
                    let (len_ty, rest) = split_fun_ty(&fty);
                    let (list_ty, res) = split_fun_ty(&rest);
                    self.unify_at(&len_ty, &Ty::con("GHC.Types.Int"))?;
                    self.unify_at(&list_ty, &Ty::list(elem))?;
                    // A boxed `Int` is its raw value in Core (`I#` is erased), so the length is a
                    // plain literal: an `I#` constructor here would be a real box.
                    let len = Core::Lit(CLit::Int(n as i64));
                    return Ok((Core::App(Box::new(Core::App(Box::new(f), Box::new(len))), Box::new(core)), res));
                }
                Ok((core, Ty::list(elem)))
            }
            Expr::ArithSeq { from, then, to, loc } => {
                self.loc = *loc;
                let (name, args) = match (then, to) {
                    (None, None) => ("enumFrom", vec![from.as_ref().clone()]),
                    (Some(t), None) => ("enumFromThen", vec![from.as_ref().clone(), t.as_ref().clone()]),
                    (None, Some(t)) => ("enumFromTo", vec![from.as_ref().clone(), t.as_ref().clone()]),
                    (Some(t), Some(u)) => (
                        "enumFromThenTo",
                        vec![from.as_ref().clone(), t.as_ref().clone(), u.as_ref().clone()],
                    ),
                };
                let call = args.into_iter().fold(prelude(name, *loc), app);
                if self.overloaded_lists {
                    let (seq, seq_ty) = if self.usage_depth > 0 {
                        let (res, mut u_seq) = self.with_usage_scope(|tc| tc.infer(&call))?;
                        u_seq.scale_by(&Usage::Many);
                        self.cur_usage.add_assign(u_seq);
                        res
                    } else {
                        self.infer(&call)?
                    };
                    let (f, fty) = self.lookup_inst("GHC.Internal.IsList.fromList")?;
                    let (list_ty, res) = split_fun_ty(&fty);
                    self.unify_at(&list_ty, &seq_ty)?;
                    return Ok((Core::App(Box::new(f), Box::new(seq)), res));
                }
                self.infer(&call)
            }
            Expr::ListComp(body, branches, loc) => {
                self.loc = *loc;
                if branches.len() != 1 {
                    let desugared = self.desugar_parallel_comp(body, branches, *loc);
                    return self.infer(&desugared);
                }
                let desugared = self.desugar_comp(body, &branches[0], *loc);
                self.infer(&desugared)
            }
            Expr::LeftSection(e, op, loc) => self.infer_left_section(e, op, *loc, None),
            Expr::RightSection(op, e, loc) => self.infer_right_section(op, e, *loc, None),
            Expr::RecCon {
                con,
                fields,
                loc,
                ..
            } => {
                self.loc = *loc;
                self.infer_rec_con(con, fields, *loc)
            }
            Expr::RecUpd(e, fields, loc) => {
                self.loc = *loc;
                self.infer_rec_upd_at(e, fields, *loc, None)
            }
            Expr::Sig(e, t, loc) => {
                self.loc = *loc;
                let partial_via_let = t.first_wildcard(self.named_wildcards).is_some_and(|(w, _)| {
                    w != "_" || matches!(t, Type::Qual(..) | Type::Forall { .. })
                });
                let scheme = if partial_via_let {
                    None
                } else {
                    Some(self.sig_scheme(t, &[])?)
                };
                if partial_via_let
                    || scheme
                        .as_ref()
                        .is_some_and(|sc| sc.nvars != 0 || !sc.preds.is_empty())
                {
                    // `(e :: forall a. C a => t)` is `let v :: forall a. C a => t; v = e in v`.
                    let v = self.fresh_name("$sig");
                    let binding = crate::syntax::ast::Decl::Fun {
                        name: v.clone(),
                        clauses: vec![crate::syntax::ast::Clause {
                            pats: Vec::new(),
                            rhs: crate::syntax::ast::Rhs {
                                body: crate::syntax::ast::Body::Plain((**e).clone()),
                                wheres: Vec::new(),
                            },
                            loc: *loc,
                            end: *loc,
                        }],
                        loc: *loc,
                    };
                    let sig = crate::syntax::ast::Decl::Sig {
                        names: vec![v.clone()],
                        ty: t.clone(),
                        loc: *loc,
                    };
                    let body = Expr::Var(QName::unqual(v), *loc);
                    return self.infer(&Expr::Let(vec![sig, binding], Box::new(body), *loc));
                }
                let scheme = scheme.expect("non-partial scheme");
                let mark = self.wanted.len();
                let c = self.check(e, &scheme.ty)?;
                if let Type::App(head, inner) = t {
                    if let Type::Con(q, _) = head.as_ref() {
                        if matches!(q.name.as_str(), "TypeRep" | "Proxy") {
                            if let Some(k) = self.ast_type_kind_hint(inner) {
                                let evs: Vec<String> = self.wanted[mark.min(self.wanted.len())..]
                                    .iter()
                                    .filter(|w| w.pred.class == super::solve::TYPEABLE_CLASS)
                                    .map(|w| w.ev.clone())
                                    .collect();
                                for ev in evs {
                                    self.typeable_kind_hints.entry(ev).or_insert_with(|| k.clone());
                                }
                            }
                        }
                    }
                }
                Ok((c, scheme.ty))
            }
            Expr::Wild(loc) => self.report_hole("_", *loc, None),
            Expr::AsPat(_, _, loc)
            | Expr::LazyPat(_, loc)
            | Expr::BangPat(_, loc)
            | Expr::ViewPat(_, _, loc)
            | Expr::OrPat(_, loc) => {
                self.loc = *loc;
                self.err("Pattern syntax in expression context")
            }
            Expr::QDo(_, _, loc) => {
                self.loc = *loc;
                self.err("internal: qualified do reached the type checker")
            }
            Expr::EmbType(_, loc) => {
                self.loc = *loc;
                self.err("Illegal type expression in term position")
            }
        }
    }

    fn report_hole<T>(&mut self, name: &str, loc: Loc, ty: Option<&Ty>) -> TR<T> {
        self.loc = loc;
        if let Some(ty) = ty {
            self.err(format!("Found hole: {name} :: {}", self.show(ty)))
        } else {
            self.err(format!("Found hole: {name}"))
        }
    }

    /// Instantiates a variable's scheme, creating wanted evidence for its predicates.
    pub fn inst_var(&mut self, name: &str, scheme: &Scheme, loc: Loc) -> (Core, Ty) {
        self.inst_var_explicit(name, scheme, loc, &[])
    }

    /// Instantiates a variable's scheme; the leading quantified variables take the explicit
    /// types given by visible type application, the rest are fresh unification variables.
    /// Checks an argument of a constrained (rank-N) parameter type: its predicates are
    /// givens, and the argument becomes a function of their dictionaries.
    fn check_qual_arg(
        &mut self,
        a: &Expr,
        preds: &[Pred],
        body: &Ty,
        outer_ty_skols: &[Ty],
        local_skols: &[(u32, String)],
        meta_mark: usize,
        subst_log_mark: usize,
    ) -> TR<Core> {
        self.with_application_scope(|tc| {
            tc.check_qual_arg_body(a, preds, body, outer_ty_skols, local_skols, meta_mark, subst_log_mark)
        })
    }

    fn check_qual_arg_body(
        &mut self,
        a: &Expr,
        preds: &[Pred],
        body: &Ty,
        outer_ty_skols: &[Ty],
        local_skols: &[(u32, String)],
        meta_mark: usize,
        subst_log_mark: usize,
    ) -> TR<Core> {
        let dparams: Vec<String> = preds.iter().map(|_| self.fresh_name("dq")).collect();
        let givens_len = self.givens.len();
        let saved_skol_binds = self.metas.skol_binds.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let outer_deferred = std::mem::take(&mut self.deferred_eqs);
        let outer_wanted = std::mem::take(&mut self.wanted);

        let result = (|| -> TR<Core> {
            for (p, d) in preds.iter().zip(&dparams) {
                self.add_given(super::Given { pred: p.clone(), ev: Core::Var(d.clone()) });
            }
            let local_eq_givens: Vec<Pred> = self.givens[givens_len..]
                .iter()
                .filter(|g| super::solve::is_eq_class(&g.pred.class) && g.pred.args.len() == 2)
                .map(|g| g.pred.clone())
                .collect();
            // Checked against the parameter type (a lambda takes its argument types from it).
            // When the expected type is an unsolved meta under local equality givens (e.g.
            // `trial r1 l \\ apSingleHas` or `flip (trial \\ apSingleHas) l`), check into a fresh
            // meta and normalise it while the local givens are in scope, flattening any still-stuck
            // meta-bearing family applications into scoped deferred equalities.
            let body_is_meta = !local_eq_givens.is_empty() && matches!(self.metas.prune(body), Ty::Meta(_));
            let ca = if body_is_meta {
                let inner_ty = self.meta();
                let ca = self.check_with_ty_binders(a, &inner_ty, outer_ty_skols)?;
                let norm = self.normalize(&inner_ty);
                let flattened = self.flatten_meta_families(&norm, &local_eq_givens, a.loc());
                self.unify_at(&flattened, body)?;
                ca
            } else {
                self.check_with_ty_binders(a, body, outer_ty_skols)?
            };
            let inner = std::mem::take(&mut self.wanted);
            // A dictionary whose type is not known yet (`tryChecked $ tryChecked $ act`, its exception
            // types fixed by later uses of the result): the wanteds it may solve wait, as implications
            // `preds => wanted` solved with the enclosing binding's (see `defer_under`).
            let under: Vec<(Pred, Core)> = preds.iter().cloned().zip(dparams.iter().map(|d| Core::Var(d.clone()))).collect();
            let (inner, deferred) = self.defer_under(inner, &under, false);
            let (mut binds, residual) = self.solve(inner)?;
            binds.extend(deferred);
            // A wanted whose type is not known yet that one of these givens about a rigid variable
            // might solve (`Read t0` under `Read (f a)`, `t0` fixed by a later use of the result:
            // dependent-sum's `has'`) waits as the implication `preds => wanted`: once its type is
            // known, the given solves it, not an instance outside (where `a` is not in scope).
            for w in residual {
                let local_given = w.pred.class != super::solve::QUANTIFIED_CLASS
                    && self.pred_has_metas(&w.pred)
                    && preds.iter().any(|g| {
                        g.args.iter().any(|t| super::bind::mentions_skolem(&self.metas.zonk(t))) && self.pred_could_unify(g, &w.pred)
                    });
                if !local_given {
                    self.wanted.push(w);
                    continue;
                }
                let head = Ty::apps(Ty::con(&w.pred.class), w.pred.args.clone());
                let ev = self.fresh_name("qd");
                let pred = Pred { class: super::solve::QUANTIFIED_CLASS.into(), args: vec![Ty::Forall(Vec::new(), preds.to_vec(), std::rc::Rc::new(head))] };
                self.wanted.push(Wanted { pred, ev: ev.clone(), loc: w.loc, origin: w.origin });
                let applied = dparams.iter().fold(Core::Var(ev), |f, d| Core::App(Box::new(f), Box::new(Core::Var(d.clone()))));
                binds.push((w.ev, applied));
            }
            if !local_eq_givens.is_empty() && !self.deferred_eqs.is_empty() {
                for eq in &mut self.deferred_eqs {
                    if eq.givens.is_empty() {
                        eq.givens = local_eq_givens.clone();
                    } else {
                        for p in &local_eq_givens {
                            if !eq.givens.contains(p) {
                                eq.givens.push(p.clone());
                            }
                        }
                    }
                }
                self.retry_deferred()?;
            }
            self.check_rankn_skol_escape(local_skols, meta_mark, subst_log_mark)?;
            let mut core = wrap_let(binds, ca);
            for d in dparams.into_iter().rev() {
                core = Core::Lam(d, Box::new(core));
            }
            Ok(core)
        })();

        self.givens.truncate(givens_len);
        self.metas.skol_binds = saved_skol_binds;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        let inner_wanted = std::mem::replace(&mut self.wanted, outer_wanted);
        let inner_deferred = std::mem::replace(&mut self.deferred_eqs, outer_deferred);
        if result.is_ok() {
            self.wanted.extend(inner_wanted);
            self.deferred_eqs.extend(inner_deferred);
        }
        result
    }

    /// True if `ty` has a `Forall` or `Qual` behind one or more function arrows (`a -> forall b. ...`).
    fn has_deep_skol(&self, ty: &Ty) -> bool {
        let mut cur = self.metas.prune(ty);
        let mut saw_arrow = false;
        loop {
            match cur {
                Ty::Forall(..) | Ty::Qual(..) => return saw_arrow,
                _ => {
                    let next = match cur.as_fun() {
                        Some((_, res)) => self.metas.prune(res),
                        None => return false,
                    };
                    saw_arrow = true;
                    cur = next;
                }
            }
        }
    }

    /// Deeply skolemises `ty` through function arrows under `DeepSubsumption`, bringing inner
    /// dictionaries into scope as givens while checking `e` against the monomorphised function type
    /// (`a -> b -> r`), then wraps the resulting Core term so value arguments and inner dictionary
    /// abstractions appear in the order `ty` specifies (`\x -> \d -> (let binds in ca) x`).
    fn check_deep_skol(&mut self, e: &Expr, ty: &Ty, outer_ty_skols: &[Ty]) -> TR<Core> {
        enum DeepStep {
            ValArg(String),
            Dicts(Vec<String>),
        }

        let mut cur = self.metas.prune(ty);
        let mut val_args: Vec<(Option<Ty>, Ty)> = Vec::new();
        let mut steps: Vec<DeepStep> = Vec::new();
        let mut all_preds: Vec<Pred> = Vec::new();
        let mut all_dparams: Vec<String> = Vec::new();
        let mut recorded_skols: Vec<u32> = Vec::new();
        let mut local_skols: Vec<(u32, String)> = Vec::new();
        let mut peeled_skols: Vec<Ty> = outer_ty_skols.to_vec();
        let meta_mark = self.metas.subst.len();
        loop {
            match cur {
                Ty::Forall(ids, preds, body) => {
                    let sk = self.metas.skolemise_bound(&ids);
                    for s in &sk {
                        if let Ty::Skol(id, name) = s {
                            local_skols.push((*id, name.clone()));
                        }
                    }
                    peeled_skols.extend(sk.iter().cloned());
                    let mut ds = Vec::with_capacity(preds.len());
                    for p in &preds {
                        let ps = super::types::subst_bound_pred(p, &ids, &sk);
                        for a in &ps.args {
                            self.record_skol_kind_sigs(a, &mut recorded_skols);
                        }
                        let d = self.fresh_name("dq");
                        all_preds.push(ps);
                        all_dparams.push(d.clone());
                        ds.push(d);
                    }
                    if !ds.is_empty() {
                        steps.push(DeepStep::Dicts(ds));
                    }
                    cur = self.metas.prune(&super::types::subst_bound(&body, &ids, &sk));
                    self.record_skol_kind_sigs(&cur, &mut recorded_skols);
                }
                Ty::Qual(preds, body) => {
                    let mut ds = Vec::with_capacity(preds.len());
                    for p in preds {
                        let d = self.fresh_name("dq");
                        all_preds.push(p);
                        all_dparams.push(d.clone());
                        ds.push(d);
                    }
                    if !ds.is_empty() {
                        steps.push(DeepStep::Dicts(ds));
                    }
                    cur = self.metas.prune(&body);
                }
                other => {
                    if self.has_deep_skol(&other) {
                        if let Some((m, a, r)) = other
                            .as_fun_mult_opt()
                            .map(|(m, a, r)| (m.cloned(), a.clone(), r.clone()))
                        {
                            let x = self.fresh_name("ds");
                            val_args.push((m, a));
                            steps.push(DeepStep::ValArg(x));
                            cur = self.metas.prune(&r);
                            continue;
                        }
                    }
                    cur = other;
                    break;
                }
            }
        }
        let mono_ty = val_args.into_iter().rev().fold(cur, |acc, (m, a)| match m {
            Some(mult) => Ty::mult_fun(mult, a, acc),
            None => Ty::fun(a, acc),
        });
        let subst_log_mark = self.metas.subst_log.len();
        if !local_skols.is_empty() {
            self.metas.subst_log_depth += 1;
        }

        let res = self.with_application_scope(|tc| {
            let givens_len = tc.givens.len();
            let saved_skol_binds = tc.metas.skol_binds.clone();
            let saved_skol_kinds = tc.skol_kinds.clone();
            let saved_skol_kind_tys = tc.skol_kind_tys.clone();
            let outer_deferred = std::mem::take(&mut tc.deferred_eqs);
            let outer_wanted = std::mem::take(&mut tc.wanted);

            let result = (|| -> TR<Core> {
                for (p, d) in all_preds.iter().zip(&all_dparams) {
                    tc.add_given(super::Given { pred: p.clone(), ev: Core::Var(d.clone()) });
                }
                let local_eq_givens: Vec<Pred> = tc.givens[givens_len..]
                    .iter()
                    .filter(|g| super::solve::is_eq_class(&g.pred.class) && g.pred.args.len() == 2)
                    .map(|g| g.pred.clone())
                    .collect();
                let ca = tc.check_with_ty_binders(e, &mono_ty, &peeled_skols)?;
                let inner = std::mem::take(&mut tc.wanted);
                let under: Vec<(Pred, Core)> = all_preds
                    .iter()
                    .cloned()
                    .zip(all_dparams.iter().map(|d| Core::Var(d.clone())))
                    .collect();
                let (inner, deferred) = tc.defer_under(inner, &under, false);
                let (mut binds, residual) = tc.solve(inner)?;
                binds.extend(deferred);
                for w in residual {
                    let local_given = w.pred.class != super::solve::QUANTIFIED_CLASS
                        && tc.pred_has_metas(&w.pred)
                        && all_preds.iter().any(|g| {
                            g.args.iter().any(|t| super::bind::mentions_skolem(&tc.metas.zonk(t)))
                                && tc.pred_could_unify(g, &w.pred)
                        });
                    if !local_given {
                        tc.wanted.push(w);
                        continue;
                    }
                    let head = Ty::apps(Ty::con(&w.pred.class), w.pred.args.clone());
                    let ev = tc.fresh_name("qd");
                    let pred = Pred {
                        class: super::solve::QUANTIFIED_CLASS.into(),
                        args: vec![Ty::Forall(Vec::new(), all_preds.clone(), std::rc::Rc::new(head))],
                    };
                    tc.wanted.push(Wanted { pred, ev: ev.clone(), loc: w.loc, origin: w.origin });
                    let applied = all_dparams
                        .iter()
                        .fold(Core::Var(ev), |f, d| Core::App(Box::new(f), Box::new(Core::Var(d.clone()))));
                    binds.push((w.ev, applied));
                }
                if !local_eq_givens.is_empty() && !tc.deferred_eqs.is_empty() {
                    for eq in &mut tc.deferred_eqs {
                        if eq.givens.is_empty() {
                            eq.givens = local_eq_givens.clone();
                        } else {
                            for p in &local_eq_givens {
                                if !eq.givens.contains(p) {
                                    eq.givens.push(p.clone());
                                }
                            }
                        }
                    }
                    tc.retry_deferred()?;
                }
                tc.check_rankn_skol_escape(&local_skols, meta_mark, subst_log_mark)?;
                let mut core = wrap_let(binds, ca);
                if !all_dparams.is_empty() {
                    for step in &steps {
                        if let DeepStep::ValArg(x) = step {
                            core = Core::App(Box::new(core), Box::new(Core::Var(x.clone())));
                        }
                    }
                    for step in steps.into_iter().rev() {
                        match step {
                            DeepStep::ValArg(x) => {
                                core = Core::Lam(x, Box::new(core));
                            }
                            DeepStep::Dicts(ds) => {
                                for d in ds.into_iter().rev() {
                                    core = Core::Lam(d, Box::new(core));
                                }
                            }
                        }
                    }
                }
                Ok(core)
            })();

            tc.givens.truncate(givens_len);
            tc.metas.skol_binds = saved_skol_binds;
            tc.skol_kinds = saved_skol_kinds;
            tc.skol_kind_tys = saved_skol_kind_tys;
            let inner_wanted = std::mem::replace(&mut tc.wanted, outer_wanted);
            let inner_deferred = std::mem::replace(&mut tc.deferred_eqs, outer_deferred);
            if result.is_ok() {
                tc.wanted.extend(inner_wanted);
                tc.deferred_eqs.extend(inner_deferred);
            }
            result
        });
        if !local_skols.is_empty() {
            self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
            if self.metas.subst_log_depth == 0 {
                self.metas.subst_log.clear();
            }
        }

        for id in &recorded_skols {
            self.skol_kind_tys.remove(id);
            if res.is_err() {
                self.skol_kinds.remove(id);
            }
        }
        res
    }

    /// Replaces stuck family applications that still contain unsolved metas (or are equated to
    /// another family application by `givens`) with fresh metas paired with scoped deferred
    /// equalities under `givens`, so outer applications can fix the metas and discharge the family
    /// equalities under the local givens later.
    fn flatten_meta_families(&mut self, t: &Ty, givens: &[Pred], loc: Loc) -> Ty {
        let in_local_eq = self.family_app(t).is_some()
            && givens.iter().any(|p| {
                p.args.len() == 2
                    && (self.metas.zonk(&p.args[0]) == *t || self.metas.zonk(&p.args[1]) == *t)
            });
        match t {
            Ty::App(..) if self.family_app(t).is_some() && (self.has_metas(t) || in_local_eq) => {
                let m = self.meta();
                self.deferred_eqs.push(super::DeferredEq {
                    lhs: t.clone(),
                    rhs: m.clone(),
                    loc,
                    givens: givens.to_vec(),
                });
                m
            }
            Ty::App(f, a) => {
                let f2 = self.flatten_meta_families(f, givens, loc);
                let a2 = self.flatten_meta_families(a, givens, loc);
                Ty::app(f2, a2)
            }
            other => other.clone(),
        }
    }

    /// The wanteds of an argument checked under dictionaries `preds` (evidence in `under`) that
    /// wait for those dictionaries' types: a wanted of known type of the class of a given whose type
    /// has unknown parts, and an implication that itself waits. Each becomes an implication `preds => wanted`
    /// pushed to the enclosing wanteds, and its evidence that implication's applied to that evidence.
    /// Answers the wanteds solved now and the evidence bindings of those that wait.
    pub(super) fn defer_under(&mut self, inner: Vec<Wanted>, under: &[(Pred, Core)], class_vars_only: bool) -> (Vec<Wanted>, Vec<(String, Core)>) {
        fn collect_skols(t: &Ty, out: &mut Vec<u32>) {
            match t {
                Ty::Skol(id, _) => {
                    if !out.contains(id) {
                        out.push(*id);
                    }
                }
                Ty::App(f, x) => {
                    collect_skols(f, out);
                    collect_skols(x, out);
                }
                Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
                    for p in ps {
                        for a in &p.args {
                            collect_skols(a, out);
                        }
                    }
                    collect_skols(b, out);
                }
                Ty::ForallVis(_, b) => collect_skols(b, out),
                _ => {}
            }
        }
        let preds: Vec<Pred> = under.iter().map(|(p, _)| p.clone()).collect();
        let has_open_coercible_given = self.has_open_coercible_or_eq_given();
        let mut open: Vec<String> = preds
            .iter()
            .filter(|p| !class_vars_only && p.args.iter().any(|a| self.has_metas(a)))
            .map(|p| p.class.clone())
            .collect();
        let local_coercible_given = preds
            .iter()
            .any(|p| self.pred_has_coercible_or_eq_super(p));
        if has_open_coercible_given
            && local_coercible_given
            && !open.iter().any(|c| c == "GHC.Types.Coercible")
        {
            open.push("GHC.Types.Coercible".into());
        }
        // A constraint variable whose class is not known yet (`Dict c a` matched before `c` is
        // decided by a later argument): any wanted over its types waits for it, including one
        // whose types are unknown in the same places (`Show (g0 x)` under `c0 (g0 x)`), and any
        // `Coercible` wanted mentioning a skolem from `c0 x y` (`flip trans_NP coerce Proxy`).
        let mut any_metas: Vec<u32> = Vec::new();
        let mut any_skols: Vec<u32> = Vec::new();
        let mut any_open = false;
        for p in &preds {
            let z = self.metas_zonk_pred(p);
            if z.class == super::convert::CONSTRAINT_VAR && z.args.len() == 1 && matches!(z.args[0].split_apps().0, Ty::Meta(_)) {
                any_open = true;
                self.metas.free_metas(&z.args[0], &mut any_metas);
                collect_skols(&z.args[0], &mut any_skols);
            }
        }
        if open.is_empty() && !any_open && !local_coercible_given {
            return (inner, Vec::new());
        }
        let mut now = Vec::new();
        let mut binds = Vec::new();
        for w in inner {
            let quantified = w.pred.class == super::solve::QUANTIFIED_CLASS;
            // A wanted whose own type is not known yet is solved now as before (from these givens,
            // or generalised): `foo y = withShow (show y) y` without a signature wants `Show t` of
            // the given `Show t`. Only a known one (`Throws RootUpdated`) waits for the givens.
            let waits = if quantified {
                self.quantified_waits(&w.pred)
            } else {
                let mut wm = Vec::new();
                for a in &w.pred.args {
                    self.metas.free_metas(a, &mut wm);
                }
                let coercible_shares_open_skol = any_open
                    && !any_skols.is_empty()
                    && w.pred.class == "GHC.Types.Coercible"
                    && {
                        let mut ws = Vec::new();
                        for a in &w.pred.args {
                            collect_skols(&self.metas.zonk(a), &mut ws);
                        }
                        ws.iter().any(|s| any_skols.contains(s))
                    };
                (open.contains(&w.pred.class) && wm.is_empty())
                    || (local_coercible_given
                        && w.pred.class == "GHC.Types.Coercible"
                        && (has_open_coercible_given || !wm.is_empty()))
                    || coercible_shares_open_skol
                    || (any_open
                        && w.pred.class != super::convert::CONSTRAINT_VAR
                        && !wm.is_empty()
                        && wm.iter().all(|m| any_metas.contains(m)))
            };
            if !waits {
                now.push(w);
                continue;
            }
            if !quantified && w.pred.class == "GHC.Types.Coercible" && w.pred.args.len() == 2 {
                self.coercions.push((w.pred.args[0].clone(), w.pred.args[1].clone()));
            }
            let (ctx, head) = match self.metas.zonk(&w.pred.args[0]) {
                Ty::Forall(ids, c, h) if quantified && ids.is_empty() => {
                    (preds.iter().cloned().chain(c.iter().cloned()).collect::<Vec<_>>(), (*h).clone())
                }
                _ if quantified => {
                    now.push(w);
                    continue;
                }
                _ => (preds.to_vec(), Ty::apps(Ty::con(&w.pred.class), w.pred.args.clone())),
            };
            let ev = self.fresh_name("qd");
            let pred = Pred { class: super::solve::QUANTIFIED_CLASS.into(), args: vec![Ty::Forall(Vec::new(), ctx, std::rc::Rc::new(head))] };
            self.wanted.push(Wanted { pred, ev: ev.clone(), loc: w.loc, origin: w.origin });
            let applied = under.iter().fold(Core::Var(ev), |f, (_, d)| Core::App(Box::new(f), Box::new(d.clone())));
            binds.push((w.ev, applied));
        }
        (now, binds)
    }

    /// The number of variables of the `forall`s a (rank-N) type has after its outer
    /// quantifiers and contexts, which visible type application may instantiate.
    fn inner_forall_arity(&self, ty: &Ty) -> usize {
        let mut n = 0;
        let mut cur = self.metas.prune(ty);
        loop {
            match cur {
                Ty::Qual(_, body) => cur = self.metas.prune(&body),
                Ty::Forall(ids, _, body) => {
                    n += ids.len();
                    cur = self.metas.prune(&body);
                }
                _ => return n,
            }
        }
    }

    pub fn inst_var_explicit(&mut self, name: &str, scheme: &Scheme, loc: Loc, explicit: &[Ty]) -> (Core, Ty) {
        self.inst_var_with_origin(name, scheme, loc, explicit, super::WantedOrigin::UseOf(name.to_string()))
    }

    fn inst_var_with_origin(
        &mut self, name: &str, scheme: &Scheme, loc: Loc, explicit: &[Ty], origin: super::WantedOrigin,
    ) -> (Core, Ty) {
        self.record_var_usage(name);
        let mut args: Vec<Ty> = (0..scheme.nvars)
            .map(|i| match scheme.names.get(i as usize) {
                Some(n) if !n.is_empty() => self.metas.fresh_named(self.level, n),
                _ => self.metas.fresh(self.level),
            })
            .collect();
        if !self.poisoned_vars.is_empty() && self.poisoned_vars.contains(name) {
            for arg in &args {
                if let Ty::Meta(m) = arg {
                    self.metas.poison(*m);
                }
            }
        }
        for (&index, ty) in scheme.visible.iter().zip(explicit) {
            args[index as usize] = ty.clone();
        }
        for &index in &scheme.lifted_vars {
            if let Some(arg) = args.get(index as usize) {
                self.lifted_checks.push((arg.clone(), loc));
            }
        }
        let mut inner_explicit = explicit.get(scheme.visible.len()..).unwrap_or(&[]);
        let ty = subst_gen(&scheme.ty, &args);
        let ty = if self.env.datacons.contains_key(name) {
            self.wrap_datacon_mults(name, ty, &args)
        } else {
            ty
        };
        // `coerce :: a -> b` (a primitive, its `Coercible a b` not checked): the two types are
        // kept to resolve a variable otherwise ambiguous (see `coercible_partner`).
        if name == "GHC.Prim.coerce" {
            if let Some((a, b)) = ty.as_fun() {
                self.coercions.push((a.clone(), b.clone()));
            }
        }
        let preds: Vec<Pred> = scheme.preds.iter().map(|p| subst_gen_pred(p, &args)).collect();
        let mut core = Core::Var(name.to_string());
        for p in preds {
            let ev = self.fresh_name("d");
            if p.class == "?callStack" {
                // The call pushes its frame onto the enclosing stack when the wanted is solved.
                self.callsites.insert(ev.clone(), (super::types::unqualify(name).to_string(), loc));
            }
            self.wanted.push(Wanted {
                pred: p,
                ev: ev.clone(),
                loc,
                origin: origin.clone(),
            });
            core = Core::App(Box::new(core), Box::new(Core::Var(ev)));
        }
        // A variable whose type is constrained (a rank-N parameter) takes the dictionaries now.
        let mut ty = ty;
        loop {
            match self.metas.prune(&ty) {
                Ty::Qual(ps, body) => {
                    core = self.apply_dicts_with_origin(core, ps, loc, &origin);
                    ty = (*body).clone();
                }
                Ty::Forall(ids, ps, body) => {
                    // A polymorphic variable: instantiated at every use.
                    let mut args = self.metas.instantiate_bound(&ids, self.level);
                    let n = inner_explicit.len().min(args.len());
                    args[..n].clone_from_slice(&inner_explicit[..n]);
                    inner_explicit = &inner_explicit[n..];
                    let ps: Vec<Pred> = ps.iter().map(|p| super::types::subst_bound_pred(p, &ids, &args)).collect();
                    core = self.apply_dicts_with_origin(core, ps, loc, &origin);
                    ty = super::types::subst_bound(&body, &ids, &args);
                }
                _ => break,
            }
        }
        (core, ty)
    }

    /// Applies a Core expression to the dictionaries of predicates, requesting them as wanted.
    fn apply_dicts(&mut self, core: Core, preds: Vec<Pred>, loc: Loc) -> Core {
        self.apply_dicts_with_origin(core, preds, loc, &super::WantedOrigin::Other)
    }

    fn apply_dicts_with_origin(
        &mut self, mut core: Core, preds: Vec<Pred>, loc: Loc, origin: &super::WantedOrigin,
    ) -> Core {
        for p in preds {
            let ev = self.fresh_name("d");
            self.wanted.push(Wanted { pred: p, ev: ev.clone(), loc, origin: origin.clone() });
            core = Core::App(Box::new(core), Box::new(Core::Var(ev)));
        }
        core
    }

    fn infer_op(&mut self, op: &QName, loc: Loc) -> TR<(Core, Ty)> {
        let key = self.resolve_key(&qkey(op));
        let scheme = self.lookup_var(&key).ok_or_else(|| super::TcError {
            loc,
            msg: format!("Variable not in scope: {}", display_qname_tc(op)),
        })?;
        Ok(self.inst_var(&key, &scheme, loc))
    }

    fn infer_lit(&mut self, l: &Lit) -> TR<(Core, Ty)> {
        match l {
            Lit::Int(s) => {
                let (fi, fty) = self.lookup_inst_with_origin("Base.fromInteger", super::WantedOrigin::Literal(s.clone()))?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::con("GHC.Num.Integer.Integer"))?;
                Ok((Core::App(Box::new(fi), Box::new(Core::Lit(CLit::Integer(s.clone())))), res))
            }
            Lit::Frac(s) => {
                let (fr, fty) = self.lookup_inst_with_origin("Base.fromRational", super::WantedOrigin::Literal(s.clone()))?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::apps(Ty::Con(self.resolve_type("Base.Ratio")), vec![Ty::con("GHC.Num.Integer.Integer")]))?;
                let lit = Core::Prim("ratioLit".into(), vec![Core::Lit(CLit::Frac(s.clone()))]);
                Ok((Core::App(Box::new(fr), Box::new(lit)), res))
            }
            Lit::Char(c) => Ok((Core::Lit(CLit::Char(*c)), Ty::con("GHC.Types.Char"))),
            Lit::Str(s) if self.overloaded_strings => {
                // OverloadedStrings: `fromString "s"` at any IsString type.
                let (fs, fty) = self.lookup_inst_with_origin(
                    "GHC.Internal.Data.String.fromString",
                    super::WantedOrigin::Literal(format!("{s:?}")),
                )?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::list(Ty::con("GHC.Types.Char")))?;
                Ok((Core::App(Box::new(fs), Box::new(Core::Lit(CLit::Str(s.clone())))), res))
            }
            Lit::Str(s) => Ok((Core::Lit(CLit::Str(s.clone())), Ty::list(Ty::con("GHC.Types.Char")))),
            Lit::Prim(p) => {
                let (core, ty) = prim_lit(p, false);
                Ok((core, Ty::con(ty)))
            }
        }
    }

    /// Looks up a Prelude function and instantiates it (the caller adds the wanteds).
    fn lookup_inst(&mut self, name: &str) -> TR<(Core, Ty)> {
        let name = self.resolve_key(name);
        let origin = super::WantedOrigin::UseOf(name.clone());
        self.lookup_inst_with_origin(&name, origin)
    }

    fn lookup_inst_with_origin(&mut self, name: &str, origin: super::WantedOrigin) -> TR<(Core, Ty)> {
        let name = self.resolve_key(name);
        let name = name.as_str();
        let scheme = self.lookup_var(name).ok_or_else(|| super::TcError {
            loc: self.loc,
            msg: format!("internal: {name} is not defined in the Prelude"),
        })?;
        Ok(self.inst_var_with_origin(name, &scheme, self.loc, &[], origin))
    }

    /// Checks a list of patterns against types, binding their variables.
    pub fn check_pats(&mut self, pats: &[Pat], tys: &[Ty]) -> TR<Vec<CPat>> {
        let mut out = Vec::with_capacity(pats.len());
        for (p, t) in pats.iter().zip(tys) {
            out.push(self.check_pat(p, t)?);
        }
        Ok(out)
    }

    /// Checks a list of patterns and, when `track` is true, builds their `PatUsageTree`s.
    pub fn check_pats_usage(&mut self, pats: &[Pat], tys: &[Ty], track: bool) -> TR<(Vec<CPat>, Vec<PatUsageTree>)> {
        let mut out = Vec::with_capacity(pats.len());
        let mut trees = if track { Vec::with_capacity(pats.len()) } else { Vec::new() };
        for (p, t) in pats.iter().zip(tys) {
            let (cp, tree) = self.check_pat_usage(p, t, track)?;
            out.push(cp);
            if let Some(tr) = tree {
                trees.push(tr);
            }
        }
        Ok((out, trees))
    }

    /// Binds one invisible `@t` / `@(t :: k)` / `@_` type binder to the corresponding rigid
    /// skolem `sk` in `self.scoped`.
    pub(super) fn bind_invis_ty_arg(
        &mut self,
        ast_ty: &Type,
        loc: Loc,
        sk: &Ty,
        seen_ty_binders: &mut Vec<String>,
    ) -> TR<()> {
        self.loc = loc;
        let inner = match ast_ty {
            Type::Sig(inner, kind) => {
                // Bind any newly introduced kind variables in `@(a :: k)` into `self.scoped`,
                // and check against a known rigid kind if one was recorded for `sk`.
                let free = self.sig_scheme(kind, &[])?.names;
                for name in free {
                    if !self.scoped.iter().any(|(n, _)| *n == name) {
                        let m = self.meta();
                        self.scoped.push((name, m));
                    }
                }
                let scheme = self.sig_scheme(kind, &[])?;
                let (k_ty, _, _) = self.metas.instantiate(&scheme, self.level);
                if let Ty::Skol(sk_id, _) = self.metas.prune(sk) {
                    if let Some(actual_k) = self.skol_kind_tys.get(&sk_id).cloned() {
                        self.unify_at(&k_ty, &actual_k)?;
                    } else if let Some(actual_tag) = self.skol_kinds.get(&sk_id).cloned() {
                        let exp_tag = self.ty_to_kind_tag(&k_ty);
                        if actual_tag != "_" && exp_tag != "_" && actual_tag != exp_tag {
                            return self.err(format!(
                                "Couldn't match kind ‘{}’ with ‘{}’",
                                super::types::unqualify(&actual_tag),
                                super::types::unqualify(&exp_tag)
                            ));
                        }
                    }
                }
                inner.as_ref()
            }
            _ => ast_ty,
        };
        match inner {
            Type::Var(name, _) => {
                if seen_ty_binders.iter().any(|n| n == name) {
                    return self.err(format!("Conflicting definitions for ‘{name}’"));
                }
                seen_ty_binders.push(name.clone());
                self.scoped.push((name.clone(), sk.clone()));
                Ok(())
            }
            Type::Wild(_) => Ok(()),
            _ => self.err("An invisible type binder must be a type variable or ‘_’"),
        }
    }

    /// Binds a visible type argument pattern (`f a x = ...` or `f (n :: Nat) = ...` for
    /// `forall a -> ...`) into both `self.scoped` (for type-level uses like `@n` or `Proxy n`)
    /// and `self.visible_ty_binders` (for term-syntax required type arguments like `g n`).
    fn bind_vis_ty_arg(
        &mut self,
        p: &Pat,
        sk: &Ty,
        seen_ty_binders: &mut Vec<String>,
    ) -> TR<()> {
        match p {
            Pat::Wild(_) => Ok(()),
            Pat::Var(v, loc) => {
                self.loc = *loc;
                let src = v.split('%').next().unwrap_or(v);
                if seen_ty_binders.iter().any(|n| n == src) {
                    return self.err(format!("Conflicting definitions for ‘{src}’"));
                }
                seen_ty_binders.push(src.to_string());
                self.scoped.push((src.to_string(), sk.clone()));
                self.visible_ty_binders.push((v.clone(), sk.clone()));
                Ok(())
            }
            Pat::Sig(inner, kind, loc) => {
                self.loc = *loc;
                let free = self.sig_scheme(kind, &[])?.names;
                for name in free {
                    if !self.scoped.iter().any(|(n, _)| *n == name) {
                        let m = self.meta();
                        self.scoped.push((name, m));
                    }
                }
                let scheme = self.sig_scheme(kind, &[])?;
                let (k_ty, _, _) = self.metas.instantiate(&scheme, self.level);
                if let Ty::Skol(sk_id, _) = self.metas.prune(sk) {
                    if let Some(actual_k) = self.skol_kind_tys.get(&sk_id).cloned() {
                        self.unify_at(&k_ty, &actual_k)?;
                    } else if let Some(actual_tag) = self.skol_kinds.get(&sk_id).cloned() {
                        let exp_tag = self.ty_to_kind_tag(&k_ty);
                        if actual_tag != "_" && exp_tag != "_" && actual_tag != exp_tag {
                            return self.err(format!(
                                "Couldn't match kind ‘{}’ with ‘{}’",
                                super::types::unqualify(&actual_tag),
                                super::types::unqualify(&exp_tag)
                            ));
                        }
                    }
                }
                self.bind_vis_ty_arg(inner, sk, seen_ty_binders)
            }
            Pat::EmbType(t, tloc) => {
                self.bind_invis_ty_arg(t, *tloc, sk, seen_ty_binders)?;
                let inner = match t {
                    Type::Sig(inner, _) => inner.as_ref(),
                    _ => t,
                };
                if let Type::Var(v, _) = inner {
                    self.visible_ty_binders.push((v.clone(), sk.clone()));
                }
                Ok(())
            }
            _ => self.err("A visible type binder must be a type variable or ‘_’"),
        }
    }

    /// Checks a pattern list that may interleave invisible `@t` type binders (`Pat::TyArg`),
    /// visible type binders (`ParamSlot::VisTy`), and value patterns (`ParamSlot::Val`).
    /// Returns the compiled value patterns, optional usage trees, and the number of type
    /// binders consumed from the trailing slot (`slot_skols[slots.len()]`).
    pub(super) fn check_pats_with_ty_binders(
        &mut self,
        pats: &[Pat],
        slots: &[ParamSlot],
        slot_skols: &[Vec<Ty>],
        track: bool,
    ) -> TR<(Vec<CPat>, Vec<PatUsageTree>, usize)> {
        let val_len = slots.iter().filter(|s| matches!(s, ParamSlot::Val(_))).count();
        let mut out = Vec::with_capacity(val_len);
        let mut trees = if track { Vec::with_capacity(val_len) } else { Vec::new() };
        let mut slot_idx = 0usize;
        let mut ty_idx = 0usize;
        let mut seen_ty_binders = Vec::new();
        for p in pats {
            match p {
                Pat::TyArg(t, tloc) => {
                    let Some(sk) = slot_skols.get(slot_idx).and_then(|s| s.get(ty_idx)) else {
                        self.loc = *tloc;
                        return self.err(
                            "Invisible type binder does not correspond to a specified ‘forall’ in the type signature",
                        );
                    };
                    self.bind_invis_ty_arg(t, *tloc, sk, &mut seen_ty_binders)?;
                    ty_idx += 1;
                }
                _ => {
                    match &slots[slot_idx] {
                        ParamSlot::VisTy(sk) => {
                            self.bind_vis_ty_arg(p, sk, &mut seen_ty_binders)?;
                        }
                        ParamSlot::Val(t) => {
                            let (cp, tree) = self.check_pat_usage(p, t, track)?;
                            out.push(cp);
                            if let Some(tr) = tree {
                                trees.push(tr);
                            }
                        }
                    }
                    slot_idx += 1;
                    ty_idx = 0;
                }
            }
        }
        let trailing_ty = if slot_idx == slots.len() { ty_idx } else { 0 };
        Ok((out, trees, trailing_ty))
    }

    /// Builds the view function `\qp -> qp d1 .. dn` that instantiates a constrained value before
    /// an inner pattern matches on it, solving its dictionaries immediately so they are bound in
    /// the view rather than after the pattern's existential givens.
    fn constrained_pat_view(&mut self, preds: Vec<Pred>) -> TR<Core> {
        let v = self.fresh_name("qp");
        let loc = self.loc;
        let saved = std::mem::take(&mut self.wanted);
        let body = self.apply_dicts(Core::Var(v.clone()), preds, loc);
        let pat_wanted = std::mem::replace(&mut self.wanted, saved);
        let (binds, residual) = self.solve(pat_wanted)?;
        self.wanted.extend(residual);
        let lam = Core::Lam(v, Box::new(body));
        Ok(if binds.is_empty() { lam } else { Core::Let(binds, Box::new(lam)) })
    }

    /// Checks a pattern against a type, binding its variables with monomorphic types.
    pub fn check_pat(&mut self, p: &Pat, ty: &Ty) -> TR<CPat> {
        Ok(self.check_pat_usage(p, ty, false)?.0)
    }

    /// Checks a top-level / `let` / `where` pattern binding in its own isolated alternative scope.
    /// Existential rigid variables and local GADT equalities/givens introduced by the pattern
    /// cannot escape into the variables bound by the pattern or into enclosing meta-variables.
    fn check_pat_bind_root(&mut self, p: &Pat, ty: &Ty, track: bool) -> TR<(CPat, Option<PatUsageTree>)> {
        let mark = self.alt_begin();
        let res = self.check_pat_usage(p, ty, track);
        let (mut cpat, tree) = match res {
            Ok(pair) => pair,
            Err(e) => {
                self.alt_abort(mark);
                return Err(e);
            }
        };
        if self.existential_skols.len() > mark.existentials {
            let local_skols = self.existential_skols[mark.existentials..].to_vec();
            let local_ids: Vec<u32> = local_skols.iter().map(|(id, _, _)| *id).collect();
            for (v, vloc) in crate::rename::pat_vars(p) {
                if let Some(scheme) = self.vars.get(&v).cloned() {
                    let mut z = self.metas.zonk_local_skols(&scheme.ty, &local_ids);
                    if super::types::Metas::find_skol_in_raw(&z, &local_ids).is_some() && self.mentions_family(&z) {
                        let z_norm = self.normalize(&z);
                        if super::types::Metas::find_skol_in_raw(&z_norm, &local_ids).is_none() {
                            z = z_norm;
                        }
                    }
                    if let Some(sk_id) = super::types::Metas::find_skol_in_raw(&z, &local_ids) {
                        let (_, name, sk_loc) = local_skols
                            .iter()
                            .find(|(id, _, _)| *id == sk_id)
                            .cloned()
                            .unwrap();
                        let actual = self.show(&z);
                        self.alt_abort(mark);
                        return Err(super::TcError {
                            loc: vloc,
                            msg: format!(
                                "Couldn't match expected type with actual type ‘{actual}’\n  because type variable ‘{name}’ would escape its scope in pattern binding ‘{}’\n  ‘{name}’ is a rigid type variable bound by a pattern at {}:{}",
                                super::types::unqualify(&v),
                                sk_loc.line,
                                sk_loc.col,
                            ),
                        });
                    }
                    if self.metas.find_skol_in_metas_only(&scheme.ty, &local_ids).is_some() {
                        self.vars.insert(v, Scheme::mono(z));
                    }
                }
            }
        }
        if self.alt_introduced(&mark) {
            let binds = self.alt_end_binds(mark)?;
            if !binds.is_empty() {
                wrap_cpat_needed_binds(&mut cpat, &binds);
            }
        } else {
            self.alt_merge(mark);
        }
        Ok((cpat, tree))
    }

    /// Checks a pattern against a type, optionally building a `PatUsageTree` for linear usage checking.
    pub fn check_pat_usage(&mut self, p: &Pat, ty: &Ty, track: bool) -> TR<(CPat, Option<PatUsageTree>)> {
        if self.in_pat_bind && !matches!(p, Pat::Var(..) | Pat::Wild(_)) {
            return self.check_pat_bind_root(p, ty, track);
        }
        // A structured pattern against a polymorphic or constrained type instantiates it
        // (`runST (ST s) = ..`, `rnf (Sub Dict) = ()`).
        if !matches!(p, Pat::Var(..) | Pat::Wild(_)) {
            match self.metas.prune(ty) {
                Ty::Forall(ids, preds, body) => {
                    let args = self.metas.instantiate_bound(&ids, self.level);
                    let inst = super::types::subst_bound(&body, &ids, &args);
                    if preds.is_empty() {
                        return self.check_pat_usage(p, &inst, track);
                    }
                    let ps: Vec<Pred> = preds.iter().map(|q| super::types::subst_bound_pred(q, &ids, &args)).collect();
                    let view = self.constrained_pat_view(ps)?;
                    let (inner, tree) = self.check_pat_usage(p, &inst, track)?;
                    return Ok((CPat::View(view, Box::new(inner)), tree));
                }
                Ty::Qual(preds, body) => {
                    let view = self.constrained_pat_view(preds)?;
                    let (inner, tree) = self.check_pat_usage(p, &body, track)?;
                    return Ok((CPat::View(view, Box::new(inner)), tree));
                }
                _ => {}
            }
        }
        match p {
            Pat::Var(name, loc) => {
                self.check_fixed_runtime_rep_binder(ty, *loc)?;
                self.vars.insert(name.clone(), Scheme::mono(ty.clone()));
                let tree = track.then(|| PatUsageTree::Var {
                    name: name.clone(),
                    loc: *loc,
                });
                Ok((CPat::Var(name.clone()), tree))
            }
            Pat::Wild(loc) => {
                self.check_fixed_runtime_rep_binder(ty, *loc)?;
                let tree = track.then_some(PatUsageTree::Wild { loc: *loc });
                Ok((CPat::Wild, tree))
            }
            Pat::Lit(l, loc) => {
                self.loc = *loc;
                let cp = self.lit_pat(l, false, ty)?;
                let tree = track.then(|| PatUsageTree::Many {
                    bound: Vec::new(),
                    loc: *loc,
                });
                Ok((cp, tree))
            }
            Pat::NegLit(l, loc) => {
                self.loc = *loc;
                let cp = self.lit_pat(l, true, ty)?;
                let tree = track.then(|| PatUsageTree::Many {
                    bound: Vec::new(),
                    loc: *loc,
                });
                Ok((cp, tree))
            }
            Pat::Con(q, args, loc) => {
                self.loc = *loc;
                let key = self.resolve_key(&qkey(q));
                let mut ty_args: Vec<(&Type, Loc)> = Vec::new();
                let mut val_args: Vec<&Pat> = Vec::new();
                for a in args {
                    match a {
                        Pat::TyArg(t, tloc) => ty_args.push((t, *tloc)),
                        other => val_args.push(other),
                    }
                }
                if let (Some((prim, boxed)), 1) = (boxing_types(&key), val_args.len()) {
                    if !ty_args.is_empty() {
                        self.loc = ty_args[0].1;
                        return self.err(format!(
                            "‘{}’ has no type variables available for type application in pattern",
                            super::types::unqualify(&key)
                        ));
                    }
                    self.unify_at(ty, &Ty::con(boxed))?;
                    let (inner, inner_tree) = self.check_pat_usage(val_args[0], &Ty::con(prim), track)?;
                    let tree = inner_tree.map(|t| PatUsageTree::Con {
                        fields: vec![(Ty::con(MULT_ONE), t)],
                        loc: *loc,
                    });
                    return Ok((CPat::Bang(Box::new(inner)), tree));
                }
                let (arg_tys, dict_pats, field_mults) =
                    self.con_pattern_types(&key, val_args.len(), ty, &ty_args)?;
                let has_dicts = !dict_pats.is_empty();
                let newtype = self.env.datacons.get(&key).is_some_and(|d| d.newtype);
                let w_start = self.wanted.len();
                let mut arg_pats = Vec::with_capacity(val_args.len());
                let mut arg_trees = if track { Vec::with_capacity(val_args.len()) } else { Vec::new() };
                for (a, t) in val_args.iter().zip(&arg_tys) {
                    let (ap, at) = self.check_pat_usage(a, t, track)?;
                    arg_pats.push(ap);
                    if let Some(tr) = at {
                        arg_trees.push(tr);
                    }
                }
                if has_dicts && self.wanted.len() > w_start {
                    let pat_wanted = self.wanted.split_off(w_start);
                    let (binds, residual) = self.solve(pat_wanted)?;
                    self.wanted.extend(residual);
                    if !binds.is_empty() {
                        for p in &mut arg_pats {
                            wrap_cpat_binds(p, &binds);
                        }
                    }
                }
                let tree = if track {
                    Some(PatUsageTree::Con {
                        fields: field_mults.into_iter().zip(arg_trees).collect(),
                        loc: *loc,
                    })
                } else {
                    None
                };
                let mut subs = dict_pats;
                subs.extend(arg_pats);
                if newtype {
                    // Newtypes are erased: matching the constructor matches its field.
                    return Ok((subs.pop().expect("newtype has one field"), tree));
                }
                Ok((CPat::Con(key, subs), tree))
            }
            Pat::Rec { con, fields, loc, .. } => {
                self.loc = *loc;
                let key = qkey(con);
                let occs = self
                    .env
                    .datacons
                    .get(&key)
                    .map(|d| d.fields.clone())
                    .unwrap_or_default();
                // A constructor without field names (`C{}` on a positional one) has its arity.
                let n = if occs.is_empty() {
                    self.env.datacons.get(&key).map(|d| d.arity).unwrap_or(0)
                } else {
                    occs.len()
                };
                let mut args: Vec<Pat> = (0..n).map(|_| Pat::Wild(*loc)).collect();
                // The sub-patterns start with the context dictionaries, so a field's position among
                // them is offset by their number.
                let ndicts = self.env.datacons.get(&key).map(|d| d.scheme.preds.len()).unwrap_or(0);
                // The context dictionaries are bound first: a field's pattern may need them
                // (`T{v = 0}` at `forall a. (Eq a, Num a) => T { v :: a }`).
                let mut order: Vec<usize> = (0..ndicts).collect();
                for (f, sub) in fields {
                    let pos = occs.iter().position(|o| *o == f.name).ok_or_else(|| super::TcError {
                        loc: *loc,
                        msg: format!("Constructor ‘{}’ does not have field ‘{}’", con.name, f.name),
                    })?;
                    args[pos] = match sub {
                        Some(p) => p.clone(),
                        None => Pat::Var(f.name.clone(), *loc),
                    };
                    order.push(pos + ndicts);
                }
                let (checked, tree) = self.check_pat_usage(&Pat::Con(con.clone(), args, *loc), ty, track)?;
                // Matching follows the order in which the fields are written.
                let cpat = match checked {
                    CPat::Con(name, subs) => CPat::Ordered(name, subs, order),
                    other => other,
                };
                Ok((cpat, tree))
            }
            Pat::Tuple(ps, loc) => {
                self.loc = *loc;
                let tys: Vec<Ty> = ps.iter().map(|_| self.meta()).collect();
                self.unify_at(&Ty::tuple(tys.clone()), ty)?;
                let mut subs = Vec::with_capacity(ps.len());
                let mut sub_trees = if track { Vec::with_capacity(ps.len()) } else { Vec::new() };
                for (p, t) in ps.iter().zip(&tys) {
                    let (cp, tr) = self.check_pat_usage(p, t, track)?;
                    subs.push(cp);
                    if let Some(tr) = tr {
                        sub_trees.push(tr);
                    }
                }
                let tree = if track {
                    Some(PatUsageTree::Con {
                        fields: sub_trees.into_iter().map(|t| (Ty::con(MULT_ONE), t)).collect(),
                        loc: *loc,
                    })
                } else {
                    None
                };
                Ok((CPat::Con(Ty::tuple_con(ps.len()), subs), tree))
            }
            Pat::List(ps, loc) => {
                self.loc = *loc;
                let elem = self.meta();
                if self.overloaded_lists {
                    // `toList -> [..]` at any IsList type.
                    let (f, fty) = self.lookup_inst("GHC.Internal.IsList.toList")?;
                    let (arg, res) = split_fun_ty(&fty);
                    self.unify_at(&arg, ty)?;
                    self.unify_at(&res, &Ty::list(elem.clone()))?;
                    let mut subs = Vec::with_capacity(ps.len());
                    for p in ps {
                        subs.push(self.check_pat(p, &elem)?);
                    }
                    let mut core = CPat::Con("Builtin.[]".into(), vec![]);
                    for s in subs.into_iter().rev() {
                        core = CPat::Con("Builtin.:".into(), vec![s, core]);
                    }
                    let tree = track.then(|| PatUsageTree::Many {
                        bound: crate::rename::pat_vars(p).into_iter().map(|(v, _)| v).collect(),
                        loc: *loc,
                    });
                    return Ok((CPat::View(f, Box::new(core)), tree));
                }
                self.unify_at(&Ty::list(elem.clone()), ty)?;
                let mut subs = Vec::with_capacity(ps.len());
                let mut sub_trees = if track { Vec::with_capacity(ps.len()) } else { Vec::new() };
                for p in ps {
                    let (cp, tr) = self.check_pat_usage(p, &elem, track)?;
                    subs.push(cp);
                    if let Some(tr) = tr {
                        sub_trees.push(tr);
                    }
                }
                let mut core = CPat::Con("Builtin.[]".into(), vec![]);
                for s in subs.into_iter().rev() {
                    core = CPat::Con("Builtin.:".into(), vec![s, core]);
                }
                let tree = if track {
                    Some(PatUsageTree::Con {
                        fields: sub_trees.into_iter().map(|t| (Ty::con(MULT_ONE), t)).collect(),
                        loc: *loc,
                    })
                } else {
                    None
                };
                Ok((core, tree))
            }
            Pat::As(name, sub, loc) => {
                self.vars.insert(name.clone(), Scheme::mono(ty.clone()));
                if let Some(con_key) = super::patcheck::pat_head_con(self, sub) {
                    self.known_cons.push((name.clone(), con_key));
                }
                let inner = self.check_pat(sub, ty)?;
                let tree = track.then(|| {
                    let mut bound = vec![name.clone()];
                    bound.extend(crate::rename::pat_vars(sub).into_iter().map(|(v, _)| v));
                    PatUsageTree::Many { bound, loc: *loc }
                });
                Ok((CPat::As(name.clone(), Box::new(inner)), tree))
            }
            Pat::Lazy(sub, loc) => {
                // Lazy (~) patterns cannot introduce existential variables (checked in
                // `con_pattern_types`) and cannot leak GADT equalities or given dictionaries
                // into the enclosing RHS (matching GHC 9.12.2).
                let mark = self.alt_begin();
                self.lazy_pat_depth += 1;
                let inner_res = self.check_pat(sub, ty);
                self.lazy_pat_depth -= 1;
                let mut inner = match inner_res {
                    Ok(cp) => cp,
                    Err(e) => {
                        self.alt_abort(mark);
                        return Err(e);
                    }
                };
                if self.alt_introduced(&mark) {
                    let binds = self.alt_end_binds(mark)?;
                    if !binds.is_empty() {
                        wrap_cpat_needed_binds(&mut inner, &binds);
                    }
                } else {
                    self.alt_merge(mark);
                }
                let tree = track.then(|| PatUsageTree::Many {
                    bound: crate::rename::pat_vars(sub).into_iter().map(|(v, _)| v).collect(),
                    loc: *loc,
                });
                Ok((CPat::Lazy(Box::new(inner)), tree))
            }
            Pat::Bang(sub, loc) => {
                let (inner, inner_tree) = self.check_pat_usage(sub, ty, track)?;
                let tree = inner_tree.map(|t| PatUsageTree::Bang {
                    inner: Box::new(t),
                    loc: *loc,
                });
                Ok((CPat::Bang(Box::new(inner)), tree))
            }
            Pat::Sig(sub, t, loc) => {
                self.loc = *loc;
                // ScopedTypeVariables: a type variable the pattern signature mentions for the
                // first time is bound by it, to a fresh type, for the rest of the binding.
                let free = self.sig_scheme(t, &[])?.names;
                for name in free {
                    if !self.scoped.iter().any(|(n, _)| *n == name) {
                        let m = self.meta();
                        self.scoped.push((name, m));
                    }
                }
                let scheme = self.sig_scheme(t, &[])?;
                let (sty, _, _) = self.metas.instantiate(&scheme, self.level);
                self.unify_at(&sty, ty)?;
                self.check_pat_usage(sub, ty, track)
            }
            Pat::View(e, sub, loc) => {
                self.loc = *loc;
                let m = if self.linear_types || self.usage_depth > 0 {
                    self.fresh_mult_meta()
                } else {
                    Ty::con(MULT_MANY)
                };
                let r = self.meta();
                let ce = self.check(e, &Ty::mult_fun(m.clone(), ty.clone(), r.clone()))?;
                let (inner, inner_tree) = self.check_pat_usage(sub, &r, track)?;
                let tree = inner_tree.map(|t| PatUsageTree::View {
                    mult: m,
                    inner: Box::new(t),
                    loc: *loc,
                });
                Ok((CPat::View(ce, Box::new(inner)), tree))
            }
            Pat::Or(alts, loc) => {
                self.loc = *loc;
                let mut calts = Vec::with_capacity(alts.len());
                for alt in alts {
                    let givens_mark = self.givens.len();
                    let (cp, _) = self.check_pat_usage(alt, ty, false)?;
                    self.givens.truncate(givens_mark);
                    calts.push(cp);
                }
                Ok((CPat::Or(calts), track.then_some(PatUsageTree::Wild { loc: *loc })))
            }
            Pat::TyArg(_, loc) => {
                self.loc = *loc;
                self.err("Illegal invisible type pattern in this position")
            }
            Pat::EmbType(_, loc) => {
                self.loc = *loc;
                self.err("Illegal visible type pattern in this position")
            }
            Pat::PatSyn(cq, inner, _, loc) => {
                let key = self.resolve_key(&qkey(cq));
                if let Some(scheme) = self.env.patsyn_req.get(&key).cloned() {
                    let (res_ty, preds, _) = self.metas.instantiate(&scheme, self.level);
                    let saved = self.loc;
                    self.loc = *loc;
                    let unified = self.unify_at(&res_ty, ty).is_ok();
                    self.loc = saved;
                    if unified {
                        for pred in preds {
                            let ev = self.fresh_name("ps");
                            self.wanted.push(Wanted {
                                pred,
                                ev,
                                loc: *loc,
                                origin: super::WantedOrigin::Other,
                            });
                        }
                    }
                }
                self.check_pat_usage(inner, ty, track)
            }
            Pat::OpChain(..) => self.err("internal: unresolved pattern operator"),
            Pat::Splice(..) => self.err("internal: unexpanded pattern splice"),
        }
    }

    /// Whether `con` is a GADT constructor (either its result type constrains/repeats type
    /// parameters or its context carries an equality predicate).
    fn is_gadt_con(con: &super::env::DataCon) -> bool {
        if con.scheme.preds.iter().any(|p| super::solve::is_eq_class(&p.class)) {
            return true;
        }
        let mut res = &con.scheme.ty;
        for _ in 0..con.arity {
            match res.as_fun() {
                Some((_, r)) => res = r,
                None => return false,
            }
        }
        let (_, args) = res.strip_kind_sig().split_apps();
        let mut seen = std::collections::HashSet::new();
        for a in args {
            match a.strip_kind_sig() {
                Ty::Gen(i) if seen.insert(*i) => {}
                _ => return true,
            }
        }
        false
    }

    /// The field types and field multiplicities of a constructor pattern, after unifying its result
    /// type with the scrutinee type. Variables the scrutinee does not determine are existential:
    /// they become rigid. Context dictionaries are bound by pattern variables and become givens.
    fn con_pattern_types(
        &mut self,
        key: &str,
        n: usize,
        ty: &Ty,
        ty_args: &[(&Type, Loc)],
    ) -> TR<(Vec<Ty>, Vec<CPat>, Vec<Ty>)> {
        let con = self.env.datacons.get(key).cloned().ok_or_else(|| super::TcError {
            loc: self.loc,
            msg: format!("Data constructor not in scope: {}", super::types::unqualify(key)),
        })?;
        if con.arity != n {
            return self.err(format!(
                "The constructor ‘{}’ should have {} argument{}, but has been given {}",
                super::types::unqualify(key),
                con.arity,
                if con.arity == 1 { "" } else { "s" },
                n
            ));
        }
        let (cty, preds, vars) = self.metas.instantiate(&con.scheme, self.level);
        let mut arg_tys = Vec::with_capacity(n);
        let mut cur = cty;
        for _ in 0..n {
            let split = self.metas.prune(&cur).as_fun().map(|(a, r)| (a.clone(), r.clone()));
            match split {
                Some((a, r)) => {
                    arg_tys.push(a);
                    cur = r;
                }
                None => return self.err("internal: constructor type is not a function"),
            }
        }
        // Collect metas actually referenced by this constructor's fields, context, or result
        // before refinement so unused phantom type-head parameters on GADT constructors
        // (`MkInt :: MyInt -> GInt MyInt`, `Refl :: Eq a a`) are not misclassified as existentials.
        let mut con_used_metas = Vec::new();
        for a in &arg_tys {
            self.metas.free_metas(a, &mut con_used_metas);
        }
        for p in &preds {
            for a in &p.args {
                self.metas.free_metas(a, &mut con_used_metas);
            }
        }
        self.metas.free_metas(&cur, &mut con_used_metas);
        // Refinement: the result type may be more specific than the scrutinee (GADTs). Families
        // are reduced first, so that a reducible family application refines like its value.
        // A data instance's constructor against an unknown applied (`t r` for `V Any`): the unknown
        // is the family (see `align_data_families`).
        // (Without families on either side, none of this applies, and it would copy both types.)
        let families = !self.metas.skol_binds.is_empty() || self.mentions_family(&cur) || self.mentions_family(ty);
        if families && self.env.families.values().any(|f| !f.equations.is_empty()) {
            let (c0, t0) = (self.metas.zonk(&cur), self.metas.zonk(ty));
            let _ = self.align_data_families(&c0, &t0, 0, false)?;
        }
        let (cur_n, ty_n) = if families { (self.normalize(&cur), self.normalize(ty)) } else { (cur.clone(), ty.clone()) };
        let refinements = self.metas.skol_binds.len();
        let mut fam_eqs = Vec::new();
        let is_gadt = Self::is_gadt_con(&con);
        let mut inaccessible = false;
        let same_head = if is_gadt {
            let cur_p = self.metas.prune(&cur_n);
            let ty_p = self.metas.prune(&ty_n);
            let (h1, a1) = cur_p.strip_kind_sig().split_apps();
            let (h2, a2) = ty_p.strip_kind_sig().split_apps();
            match (h1.strip_kind_sig(), h2.strip_kind_sig()) {
                (Ty::Con(c1), Ty::Con(c2)) => c1 == c2 && a1.len() == a2.len(),
                _ => false,
            }
        } else {
            false
        };
        if same_head {
            let cp = self.metas.checkpoint();
            let saved_skol_binds = self.metas.skol_binds.clone();
            if let Err(err) = self.metas.unify_refine_collecting(&cur_n, &ty_n, &mut fam_eqs) {
                let detail = self.format_unify_error(&cur, ty, err).msg;
                self.metas.rollback(cp);
                self.metas.skol_binds = saved_skol_binds;
                fam_eqs.clear();
                inaccessible = true;
                self.warnings.push((
                    self.loc,
                    format!(
                        "Inaccessible code in a pattern with constructor ‘{}’\n{detail}",
                        super::types::unqualify(key)
                    ),
                    crate::diagnostic::Warning::InaccessibleCode,
                ));
            } else {
                self.metas.commit(cp);
            }
        } else if let Err(err) = self.metas.unify_refine_collecting(&cur_n, &ty_n, &mut fam_eqs) {
            return Err(self.format_unify_error(&cur, ty, err));
        }
        let mut kind_refined = false;
        if !inaccessible {
            self.refine_gadt_skol_kinds(&cur_n, &ty_n, &mut kind_refined)?;
        }
        if inaccessible && !self.in_pat_bind {
            self.add_given(super::Given {
                pred: Pred {
                    class: super::solve::UNSATISFIABLE_CLASS.into(),
                    args: vec![Ty::con("#\"Inaccessible GADT branch\"")],
                },
                ev: Core::Fail("inaccessible GADT branch".into()),
            });
        }
        // A refinement can make a family given reduce to more equalities.
        if !inaccessible && (self.metas.skol_binds.len() != refinements || kind_refined) {
            self.attach_skol_kind_sigs()?;
            self.refine_family_givens();
        }
        // A scrutinee type stuck on a family of unknowns (`XRec pass (HsType pass)` in a local
        // function without a signature) is not refined: its equality with the pattern's type
        // waits as a wanted, as GHC has it.
        let deferred_from = self.deferred_eqs.len();
        if self.has_family(&ty_n) && self.has_metas(&self.metas.zonk(&ty_n)) {
            self.unify_at(&cur_n, &ty_n)?;
        }
        // Variables that do not occur in the scrutinee type are existential: rigid.
        // Use the pre-refinement scrutinee types (`ty_n` and `ty`) rather than `zonk(ty)` so
        // GADT refinements written to `skol_binds` above (e.g. `a ~ Maybe b` for
        // `MkG :: forall b. b -> G (Maybe b)` matched against `G a`) do not expose
        // constructor-local type variables (`b`) as scrutinee metas.
        let mut scrut_metas = Vec::new();
        self.metas.free_metas(&ty_n, &mut scrut_metas);
        self.metas.free_metas(ty, &mut scrut_metas);
        for eq in self.deferred_eqs[deferred_from.min(self.deferred_eqs.len())..].to_vec() {
            self.metas.free_metas(&self.metas.zonk(&eq.lhs), &mut scrut_metas);
            self.metas.free_metas(&self.metas.zonk(&eq.rhs), &mut scrut_metas);
        }
        for (idx, v) in vars.iter().enumerate() {
            if let Ty::Meta(m) = self.metas.prune(v) {
                if !scrut_metas.contains(&m) && con_used_metas.contains(&m) {
                    if self.lazy_pat_depth > 0 {
                        return self.err(format!(
                            "An existential or GADT data constructor ‘{}’ cannot be used inside a lazy (~) pattern",
                            super::types::unqualify(key)
                        ));
                    }
                    let name = con
                        .scheme
                        .names
                        .get(idx)
                        .filter(|n| !n.is_empty())
                        .cloned()
                        .or_else(|| self.metas.names.get(m as usize).and_then(|n| n.clone()))
                        .unwrap_or_else(|| super::types::gen_name(idx as u32));
                    let sk = self.metas.fresh_skolem(&name);
                    if let Ty::Skol(sk_id, _) = &sk {
                        self.existential_skols.push((*sk_id, name, self.loc));
                    }
                    self.metas.set_subst(m, Some(sk));
                }
            }
        }
        // GADT matches against a rigid type-family scrutinee (`SFalse :: SBool 'False` matched
        // against `SBool (FoldRequired mods)`) produce local given equalities so `If (FoldRequired
        // mods) ...` reduces inside the branch.
        let mut added_fam_given = false;
        for (a, b) in fam_eqs {
            let za = self.metas.zonk(&a);
            let zb = self.metas.zonk(&b);
            if za != zb && !self.has_metas(&za) && !self.has_metas(&zb) {
                self.add_given(super::Given {
                    pred: Pred {
                        class: super::solve::EQ_CLASS.into(),
                        args: vec![za, zb],
                    },
                    ev: Core::Con("Builtin.()".into(), vec![]),
                });
                added_fam_given = true;
            }
        }
        if added_fam_given {
            self.refine_family_givens();
        }
        if !ty_args.is_empty() {
            let saved_loc = self.loc;
            if ty_args.len() > con.scheme.visible.len() {
                let occ = super::types::unqualify(key);
                let available = con.scheme.visible.len();
                self.loc = ty_args[available].1;
                let msg = if available == 0 {
                    format!("‘{occ}’ has no type variables available for type application in pattern")
                } else {
                    let argument = if available == 1 { "argument" } else { "arguments" };
                    format!("‘{occ}’ accepts only {available} visible type {argument} in pattern")
                };
                return self.err(msg);
            }
            for (&var_idx, &(ast_ty, tloc)) in con.scheme.visible.iter().zip(ty_args.iter()) {
                self.loc = tloc;
                let mut actual = self.metas.prune(&vars[var_idx as usize]);
                // A phantom existential variable not referenced by fields/context/result becomes
                // rigid when explicitly bound by an `@t` pattern.
                if let Ty::Meta(m) = actual {
                    if !scrut_metas.contains(&m) {
                        if self.lazy_pat_depth > 0 {
                            return self.err(format!(
                                "An existential or GADT data constructor ‘{}’ cannot be used inside a lazy (~) pattern",
                                super::types::unqualify(key)
                            ));
                        }
                        let name = con
                            .scheme
                            .names
                            .get(var_idx as usize)
                            .filter(|n| !n.is_empty())
                            .cloned()
                            .or_else(|| self.metas.names.get(m as usize).and_then(|n| n.clone()))
                            .unwrap_or_else(|| super::types::gen_name(var_idx));
                        let sk = self.metas.fresh_skolem(&name);
                        if let Ty::Skol(sk_id, _) = &sk {
                            self.existential_skols.push((*sk_id, name, tloc));
                        }
                        self.metas.set_subst(m, Some(sk.clone()));
                        actual = sk;
                    }
                }
                match ast_ty {
                    Type::Wild(_) => {}
                    Type::Var(name, _) => {
                        if let Some((_, existing)) = self.scoped.iter().rev().find(|(n, _)| n == name).cloned() {
                            self.unify_at(&existing, &actual)?;
                        } else {
                            self.scoped.push((name.clone(), actual));
                        }
                    }
                    Type::Sig(inner, kind) if matches!(inner.as_ref(), Type::Wild(_) | Type::Var(..)) => {
                        let free = self.sig_scheme(kind, &[])?.names;
                        for name in free {
                            if !self.scoped.iter().any(|(n, _)| *n == name) {
                                let m = self.meta();
                                self.scoped.push((name, m));
                            }
                        }
                        let scheme = self.sig_scheme(kind, &[])?;
                        let (k_ty, _, _) = self.metas.instantiate(&scheme, self.level);
                        if let Ty::Skol(sk_id, _) = self.metas.prune(&actual) {
                            if let Some(actual_k) = self.skol_kind_tys.get(&sk_id).cloned() {
                                self.unify_at(&k_ty, &actual_k)?;
                            } else if let Some(actual_tag) = self.skol_kinds.get(&sk_id).cloned() {
                                let exp_tag = self.ty_to_kind_tag(&k_ty);
                                if actual_tag != "_" && exp_tag != "_" && actual_tag != exp_tag {
                                    return self.err(format!(
                                        "Couldn't match kind ‘{}’ with ‘{}’",
                                        super::types::unqualify(&actual_tag),
                                        super::types::unqualify(&exp_tag)
                                    ));
                                }
                            }
                        }
                        if let Type::Var(name, _) = inner.as_ref() {
                            if let Some((_, existing)) = self.scoped.iter().rev().find(|(n, _)| n == name).cloned() {
                                self.unify_at(&existing, &actual)?;
                            } else {
                                self.scoped.push((name.clone(), actual));
                            }
                        }
                    }
                    other => {
                        let free = self.sig_scheme(other, &[])?.names;
                        for name in free {
                            if !self.scoped.iter().any(|(n, _)| *n == name) {
                                let m = self.meta();
                                self.scoped.push((name, m));
                            }
                        }
                        let scheme = self.sig_scheme(other, &[])?;
                        let (pat_ty, _, _) = self.metas.instantiate(&scheme, self.level);
                        self.unify_at(&pat_ty, &actual)?;
                    }
                }
            }
            self.loc = saved_loc;
        }
        let mut dict_pats = Vec::with_capacity(preds.len());
        for p in preds {
            let dv = self.fresh_name("dx");
            self.add_given(super::Given {
                pred: p,
                ev: Core::Var(dv.clone()),
            });
            dict_pats.push(CPat::Var(dv));
        }
        let field_mults = if con.field_mults.len() == n {
            con.field_mults.iter().map(|m| subst_gen(m, &vars)).collect()
        } else {
            vec![Ty::con(MULT_ONE); n]
        };
        Ok((arg_tys, dict_pats, field_mults))
    }

    /// A literal pattern: a predicate `\x -> x == lit` used as a test.
    fn lit_pat(&mut self, l: &Lit, negative: bool, ty: &Ty) -> TR<CPat> {
        let loc = self.loc;
        if let Lit::Prim(p) = l {
            // A primitive literal is compared directly: its type has no `Eq` instance.
            let (core, tyname) = prim_lit(p, negative);
            self.unify_at(&Ty::con(tyname), ty)?;
            let Core::Lit(l) = core else { unreachable!("prim_lit yields a literal") };
            return Ok(CPat::Lit(l));
        }
        let x = self.fresh_name("lx");
        let (lit_core, eq_ty, num_needed) = match l {
            Lit::Prim(_) => unreachable!("handled above"),
            Lit::Int(s) => {
                let origin = if negative { format!("-{s}") } else { s.clone() };
                let (fi, fty) = self.lookup_inst_with_origin("Base.fromInteger", super::WantedOrigin::Literal(origin))?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::con("GHC.Num.Integer.Integer"))?;
                self.unify_at(&res, ty)?;
                let mut lit = Core::App(Box::new(fi), Box::new(Core::Lit(CLit::Integer(s.clone()))));
                if negative {
                    let (neg, nty) = self.lookup_inst("Base.negate")?;
                    let (narg, nres) = split_fun_ty(&nty);
                    self.unify_at(&narg, ty)?;
                    self.unify_at(&nres, ty)?;
                    lit = Core::App(Box::new(neg), Box::new(lit));
                }
                (lit, ty.clone(), true)
            }
            Lit::Frac(s) => {
                let origin = if negative { format!("-{s}") } else { s.clone() };
                let (fr, fty) = self.lookup_inst_with_origin("Base.fromRational", super::WantedOrigin::Literal(origin))?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::apps(Ty::Con(self.resolve_type("Base.Ratio")), vec![Ty::con("GHC.Num.Integer.Integer")]))?;
                self.unify_at(&res, ty)?;
                let raw = Core::Prim("ratioLit".into(), vec![Core::Lit(CLit::Frac(s.clone()))]);
                let mut lit = Core::App(Box::new(fr), Box::new(raw));
                if negative {
                    let (neg, nty) = self.lookup_inst("Base.negate")?;
                    let (narg, nres) = split_fun_ty(&nty);
                    self.unify_at(&narg, ty)?;
                    self.unify_at(&nres, ty)?;
                    lit = Core::App(Box::new(neg), Box::new(lit));
                }
                (lit, ty.clone(), true)
            }
            Lit::Char(c) => {
                self.unify_at(&Ty::con("GHC.Types.Char"), ty)?;
                return Ok(CPat::Lit(CLit::Char(*c)));
            }
            Lit::Str(s) if self.overloaded_strings => {
                let (fs, fty) = self.lookup_inst_with_origin(
                    "GHC.Internal.Data.String.fromString",
                    super::WantedOrigin::Literal(format!("{s:?}")),
                )?;
                let (arg, res) = split_fun_ty(&fty);
                self.unify_at(&arg, &Ty::list(Ty::con("GHC.Types.Char")))?;
                self.unify_at(&res, ty)?;
                (Core::App(Box::new(fs), Box::new(Core::Lit(CLit::Str(s.clone())))), ty.clone(), false)
            }
            Lit::Str(s) => {
                let str_ty = Ty::list(Ty::con("GHC.Types.Char"));
                self.unify_at(&str_ty, ty)?;
                if s.chars().count() <= 8 {
                    let mut pat = CPat::Con("Builtin.[]".into(), vec![]);
                    for c in s.chars().rev() {
                        pat = CPat::Con("Builtin.:".into(), vec![CPat::Lit(CLit::Char(c)), pat]);
                    }
                    return Ok(pat);
                }
                (Core::Lit(CLit::Str(s.clone())), str_ty, false)
            }
        };
        // Equality: `==` from an Eq dictionary for the scrutinee type.
        let (eq, eq_fty) = self.lookup_inst("GHC.Classes.==")?;
        let (eq_arg, _) = split_fun_ty(&eq_fty);
        self.unify_at(&eq_arg, &eq_ty)?;
        let _ = num_needed;
        let test = Core::Lam(
            x.clone(),
            Box::new(Core::App(
                Box::new(Core::App(Box::new(eq), Box::new(Core::Var(x)))),
                Box::new(lit_core),
            )),
        );
        let _ = loc;
        Ok(CPat::Test(test))
    }

    /// Splits a constructor's scheme into its field types and result type arguments, returning the
    /// indices of result arguments that perform GADT refinement (non-variable index, kind-sig
    /// index, or repeated type variable).
    fn con_gadt_info<'a>(&'a self, q: &QName) -> Option<ConGadtInfo<'a>> {
        let key = self.resolve_key(&qkey(q));
        let con = self.env.datacons.get(&key)?;
        let mut cur = &con.scheme.ty;
        let mut field_tys = Vec::with_capacity(con.arity);
        for _ in 0..con.arity {
            let (a, r) = cur.as_fun()?;
            field_tys.push(a);
            cur = r;
        }
        let (res_head, res_args) = cur.strip_kind_sig().split_apps();
        let mut gen_counts: HashMap<u32, usize> = HashMap::new();
        for arg in &res_args {
            if let Ty::Gen(g) = arg {
                *gen_counts.entry(*g).or_insert(0) += 1;
            }
        }
        let mut refined = Vec::new();
        for (i, arg) in res_args.iter().enumerate() {
            match arg {
                Ty::Gen(g) if gen_counts.get(g).copied().unwrap_or(0) == 1 => {}
                _ => refined.push(i),
            }
        }
        Some(ConGadtInfo {
            field_tys,
            res_head,
            res_args,
            refined,
            fields: &con.fields,
        })
    }

    /// Whether `pat` (or any nested sub-pattern) matches a GADT-refining constructor.
    pub(super) fn pat_has_gadt_refinement(&self, pat: &Pat) -> bool {
        match pat {
            Pat::Con(q, args, _) => {
                self.con_gadt_info(q).is_some_and(|info| !info.refined.is_empty())
                    || args.iter().any(|a| self.pat_has_gadt_refinement(a))
            }
            Pat::Rec { con, fields, .. } => {
                self.con_gadt_info(con).is_some_and(|info| !info.refined.is_empty())
                    || fields.iter().any(|(_, p)| p.as_ref().is_some_and(|p| self.pat_has_gadt_refinement(p)))
            }
            Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => ps.iter().any(|p| self.pat_has_gadt_refinement(p)),
            Pat::Bang(s, _) | Pat::Lazy(s, _) | Pat::As(_, s, _) | Pat::Sig(s, _, _) | Pat::View(_, s, _) | Pat::PatSyn(_, s, _, _) => {
                self.pat_has_gadt_refinement(s)
            }
            _ => false,
        }
    }

    /// Whether `pat` (or any nested sub-pattern) matches a constructor that introduces local
    /// GADT equalities or class constraints (either via GADT result refinement or constructor
    /// context predicates such as `Refl :: (a ~ b) => a :~: b`).
    fn pat_may_introduce_constraints(&self, pat: &Pat) -> bool {
        match pat {
            Pat::Con(q, args, _) => {
                let key = self.resolve_key(&qkey(q));
                let con_has_preds = self.env.datacons.get(&key).is_some_and(|c| !c.scheme.preds.is_empty());
                con_has_preds
                    || self.con_gadt_info(q).is_some_and(|info| !info.refined.is_empty())
                    || args.iter().any(|a| self.pat_may_introduce_constraints(a))
            }
            Pat::Rec { con, fields, .. } => {
                let key = self.resolve_key(&qkey(con));
                let con_has_preds = self.env.datacons.get(&key).is_some_and(|c| !c.scheme.preds.is_empty());
                con_has_preds
                    || self.con_gadt_info(con).is_some_and(|info| !info.refined.is_empty())
                    || fields.iter().any(|(_, p)| p.as_ref().is_some_and(|p| self.pat_may_introduce_constraints(p)))
            }
            Pat::Tuple(ps, _) | Pat::List(ps, _) => ps.iter().any(|p| self.pat_may_introduce_constraints(p)),
            Pat::Bang(s, _) | Pat::Lazy(s, _) | Pat::As(_, s, _) | Pat::Sig(s, _, _) | Pat::View(_, s, _) | Pat::PatSyn(_, s, _, _) => {
                self.pat_may_introduce_constraints(s)
            }
            _ => false,
        }
    }

    /// Pre-shapes an unbound scrutinee meta-variable to the general type application `T ?a1 .. ?an`
    /// of a GADT-refining pattern so index equalities (such as `NilFL :: FL p wX wX`) are captured
    /// by temporary skolems as local equalities rather than equating `?wX` and `?wY` globally.
    fn preshape_gadt_scrutinee(&mut self, pat: &Pat, scrut_ty: &Ty) {
        if !self.pat_has_gadt_refinement(pat) {
            return;
        }
        let zscrut = self.metas.zonk(scrut_ty);
        let zscrut_stripped = zscrut.strip_kind_sig();
        match pat {
            Pat::Bang(s, _) | Pat::Lazy(s, _) | Pat::As(_, s, _) | Pat::PatSyn(_, s, _, _) => {
                self.preshape_gadt_scrutinee(s, &zscrut);
            }
            // Do not pre-shape beneath an explicit pattern type signature.
            Pat::Sig(..) => {}
            Pat::Tuple(ps, _) => {
                if let Ty::Meta(m) = zscrut_stripped {
                    let level = self.metas.levels.get(*m as usize).copied().unwrap_or(self.level);
                    let elems: Vec<Ty> = (0..ps.len()).map(|_| self.metas.fresh(level)).collect();
                    let _ = self.metas.unify(&Ty::Meta(*m), &Ty::tuple(elems));
                }
                let z2 = self.metas.zonk(&zscrut);
                let (head, s_args) = z2.strip_kind_sig().split_apps();
                if matches!(head, Ty::Con(c) if c == &Ty::tuple_con(ps.len())) && s_args.len() == ps.len() {
                    let arg_tys: Vec<Ty> = s_args.into_iter().cloned().collect();
                    for (p, t) in ps.iter().zip(&arg_tys) {
                        self.preshape_gadt_scrutinee(p, t);
                    }
                }
            }
            Pat::List(ps, _) => {
                if let Ty::Meta(m) = zscrut_stripped {
                    let level = self.metas.levels.get(*m as usize).copied().unwrap_or(self.level);
                    let elem = self.metas.fresh(level);
                    let _ = self.metas.unify(&Ty::Meta(*m), &Ty::list(elem));
                }
                let z2 = self.metas.zonk(&zscrut);
                let (head, s_args) = z2.strip_kind_sig().split_apps();
                if matches!(head, Ty::Con(c) if c == super::types::LIST) && s_args.len() == 1 {
                    let elem_ty = s_args[0].clone();
                    for p in ps {
                        self.preshape_gadt_scrutinee(p, &elem_ty);
                    }
                }
            }
            Pat::Con(q, args, _) => {
                let Some(info) = self.con_gadt_info(q) else { return };
                let res_head = info.res_head.clone();
                let res_args: Vec<Ty> = info.res_args.into_iter().cloned().collect();
                let field_tys: Vec<Ty> = info.field_tys.into_iter().cloned().collect();
                if let Ty::Meta(m) = zscrut_stripped {
                    if let Ty::Con(c) = &res_head {
                        if !self.env.families.contains_key(c) && !res_args.is_empty() {
                            let level = self.metas.levels.get(*m as usize).copied().unwrap_or(self.level);
                            let fresh_args: Vec<Ty> = (0..res_args.len()).map(|_| self.metas.fresh(level)).collect();
                            let _ = self.metas.unify(&Ty::Meta(*m), &Ty::apps(res_head.clone(), fresh_args));
                        }
                    }
                }
                let val_args: Vec<&Pat> = args.iter().filter(|a| !matches!(a, Pat::TyArg(..))).collect();
                if val_args.iter().any(|a| self.pat_has_gadt_refinement(a)) {
                    let z2 = self.metas.zonk(&zscrut);
                    let (_, s_args) = z2.strip_kind_sig().split_apps();
                    if !val_args.is_empty() && val_args.len() == field_tys.len() && res_args.len() == s_args.len() {
                        let mut gen_map = HashMap::new();
                        for (ra, sa) in res_args.iter().zip(s_args) {
                            if let Ty::Gen(g) = ra.strip_kind_sig() {
                                gen_map.insert(*g, sa.clone());
                            }
                        }
                        for (sub_p, ft) in val_args.into_iter().zip(&field_tys) {
                            let inst_ft = subst_gens_map(ft, &gen_map);
                            self.preshape_gadt_scrutinee(sub_p, &inst_ft);
                        }
                    }
                }
            }
            Pat::Rec { con, fields, .. } => {
                let Some(info) = self.con_gadt_info(con) else { return };
                let res_head = info.res_head.clone();
                let res_args: Vec<Ty> = info.res_args.into_iter().cloned().collect();
                let field_tys: Vec<Ty> = info.field_tys.into_iter().cloned().collect();
                let con_fields: Vec<String> = info.fields.to_vec();
                if let Ty::Meta(m) = zscrut_stripped {
                    if let Ty::Con(c) = &res_head {
                        if !self.env.families.contains_key(c) && !res_args.is_empty() {
                            let level = self.metas.levels.get(*m as usize).copied().unwrap_or(self.level);
                            let fresh_args: Vec<Ty> = (0..res_args.len()).map(|_| self.metas.fresh(level)).collect();
                            let _ = self.metas.unify(&Ty::Meta(*m), &Ty::apps(res_head.clone(), fresh_args));
                        }
                    }
                }
                if fields.iter().any(|(_, p)| p.as_ref().is_some_and(|p| self.pat_has_gadt_refinement(p))) {
                    let z2 = self.metas.zonk(&zscrut);
                    let (_, s_args) = z2.strip_kind_sig().split_apps();
                    if res_args.len() == s_args.len() {
                        let mut gen_map = HashMap::new();
                        for (ra, sa) in res_args.iter().zip(s_args) {
                            if let Ty::Gen(g) = ra.strip_kind_sig() {
                                gen_map.insert(*g, sa.clone());
                            }
                        }
                        for (fname, sub_pat) in fields {
                            if let Some(sub_p) = sub_pat {
                                let fkey = qkey(fname);
                                if let Some(idx) = con_fields
                                    .iter()
                                    .position(|cf| cf == &fkey || cf.ends_with(&format!(".{}", fname.name)))
                                {
                                    if let Some(ft) = field_tys.get(idx) {
                                        let inst_ft = subst_gens_map(ft, &gen_map);
                                        self.preshape_gadt_scrutinee(sub_p, &inst_ft);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }

    /// Collects unbound metas in `scrut_ty` at argument positions refined by GADT constructors in
    /// `pat` (including inside tuples, lists, constructors, and records).
    fn collect_gadt_refined_metas(&self, pat: &Pat, scrut_ty: &Ty, out: &mut Vec<u32>) {
        let zscrut = self.metas.zonk(scrut_ty);
        let zscrut_stripped = zscrut.strip_kind_sig();
        match pat {
            Pat::Bang(s, _) | Pat::Lazy(s, _) | Pat::As(_, s, _) | Pat::PatSyn(_, s, _, _) => {
                self.collect_gadt_refined_metas(s, &zscrut, out);
            }
            // Do not pre-skolemize metas beneath an explicit pattern type signature
            // (e.g. `case ttypeEqT of Just (Refl :: a :~: b) -> ...`): the signature itself
            // determines the scrutinee's type parameters before GADT matching refines them.
            Pat::Sig(..) => {}
            Pat::Tuple(ps, _) => {
                let (head, s_args) = zscrut_stripped.split_apps();
                if matches!(head, Ty::Con(c) if c == &Ty::tuple_con(ps.len())) && s_args.len() == ps.len() {
                    for (p, t) in ps.iter().zip(s_args) {
                        self.collect_gadt_refined_metas(p, t, out);
                    }
                }
            }
            Pat::List(ps, _) => {
                let (head, s_args) = zscrut_stripped.split_apps();
                if matches!(head, Ty::Con(c) if c == "Builtin.[]") && s_args.len() == 1 {
                    for p in ps {
                        self.collect_gadt_refined_metas(p, s_args[0], out);
                    }
                }
            }
            Pat::Con(q, args, _) => {
                if let Some(info) = self.con_gadt_info(q) {
                    let (_, s_args) = zscrut_stripped.split_apps();
                    for pos in info.refined {
                        if let Some(Ty::Meta(m)) = s_args.get(pos).map(|t| t.strip_kind_sig()) {
                            if !out.contains(m) {
                                out.push(*m);
                            }
                        }
                    }
                    let val_args: Vec<&Pat> = args.iter().filter(|a| !matches!(a, Pat::TyArg(..))).collect();
                    if !val_args.is_empty()
                        && val_args.len() == info.field_tys.len()
                        && info.res_args.len() == s_args.len()
                    {
                        let mut gen_map = HashMap::new();
                        for (ra, sa) in info.res_args.iter().zip(s_args) {
                            if let Ty::Gen(g) = ra.strip_kind_sig() {
                                gen_map.insert(*g, sa.clone());
                            }
                        }
                        for (sub_p, ft) in val_args.into_iter().zip(info.field_tys) {
                            let inst_ft = subst_gens_map(ft, &gen_map);
                            self.collect_gadt_refined_metas(sub_p, &inst_ft, out);
                        }
                    }
                }
            }
            Pat::Rec { con, fields, .. } => {
                if let Some(info) = self.con_gadt_info(con) {
                    let (_, s_args) = zscrut_stripped.split_apps();
                    for pos in info.refined {
                        if let Some(Ty::Meta(m)) = s_args.get(pos).map(|t| t.strip_kind_sig()) {
                            if !out.contains(m) {
                                out.push(*m);
                            }
                        }
                    }
                    if info.res_args.len() == s_args.len() {
                        let mut gen_map = HashMap::new();
                        for (ra, sa) in info.res_args.iter().zip(s_args) {
                            if let Ty::Gen(g) = ra.strip_kind_sig() {
                                gen_map.insert(*g, sa.clone());
                            }
                        }
                        for (fname, sub_pat) in fields {
                            if let Some(sub_p) = sub_pat {
                                let fkey = qkey(fname);
                                if let Some(idx) = info
                                    .fields
                                    .iter()
                                    .position(|cf| cf == &fkey || cf.ends_with(&format!(".{}", fname.name)))
                                {
                                    if let Some(ft) = info.field_tys.get(idx) {
                                        let inst_ft = subst_gens_map(ft, &gen_map);
                                        self.collect_gadt_refined_metas(sub_p, &inst_ft, out);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }

    /// Pre-shapes unbound scrutinee metas and temporarily skolemizes unbound metas at GADT-refined
    /// index positions so GADT index equalities stay local to the current alternative/clause.
    pub(super) fn begin_gadt_temp_skols(&mut self, pats: &[Pat], tys: &[Ty]) -> GadtTempSkolScope {
        let mut temp_skols: Vec<(u32, u32)> = Vec::new();
        for (pat, ty) in pats.iter().filter(|p| !matches!(p, Pat::TyArg(..))).zip(tys) {
            self.preshape_gadt_scrutinee(pat, ty);
        }
        let subst_before = self.metas.subst.len();
        let wanted_before = self.wanted.len();
        let deferred_before = self.deferred_eqs.len();
        let coercions_before = self.coercions.len();
        let mut subst_log_before = 0usize;
        let mut metas = Vec::new();
        for (pat, ty) in pats.iter().filter(|p| !matches!(p, Pat::TyArg(..))).zip(tys) {
            self.collect_gadt_refined_metas(pat, ty, &mut metas);
        }
        for m in metas {
            if !temp_skols.iter().any(|&(k, _)| k == m) {
                let sk_ty = self.metas.fresh_skolem("g");
                if let Ty::Skol(sk_id, _) = sk_ty {
                    self.metas.set_subst(m, Some(sk_ty));
                    temp_skols.push((m, sk_id));
                }
            }
        }
        if !temp_skols.is_empty() {
            subst_log_before = self.metas.subst_log.len();
            self.metas.subst_log_depth += 1;
        }
        GadtTempSkolScope {
            temp_skols,
            subst_before,
            wanted_before,
            deferred_before,
            coercions_before,
            subst_log_before,
        }
    }

    /// Restores temporary GADT skolems opened by `begin_gadt_temp_skols`, rewriting references in
    /// outer metas, wanteds, deferred equalities, and coercions back to the original metas.
    pub(super) fn end_gadt_temp_skols(&mut self, scope: GadtTempSkolScope) {
        let GadtTempSkolScope {
            temp_skols,
            subst_before,
            wanted_before,
            deferred_before,
            coercions_before,
            subst_log_before,
        } = scope;
        if temp_skols.is_empty() {
            return;
        }
        let log_start = subst_log_before.min(self.metas.subst_log.len());
        let mut written_outer: Vec<u32> = self.metas.subst_log[log_start..]
            .iter()
            .copied()
            .filter(|&m| (m as usize) < subst_before)
            .collect();
        written_outer.sort_unstable();
        written_outer.dedup();
        self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
        if self.metas.subst_log_depth == 0 {
            self.metas.subst_log.clear();
        }
        for &(m, _) in &temp_skols {
            self.metas.set_subst(m, None);
        }
        for m in written_outer {
            if let Some(t) = self.metas.subst.get(m as usize).and_then(|s| s.as_ref()).cloned() {
                let unsk = unskolemize_ty(&t, &temp_skols);
                if unsk != t {
                    self.metas.set_subst(m, Some(unsk));
                }
            }
        }
        let subst_start = subst_before.min(self.metas.subst.len());
        for idx in subst_start..self.metas.subst.len() {
            if let Some(t) = self.metas.subst[idx].clone() {
                let unsk = unskolemize_ty(&t, &temp_skols);
                if unsk != t {
                    self.metas.set_subst(idx as u32, Some(unsk));
                }
            }
        }
        let wanted_start = wanted_before.min(self.wanted.len());
        for w in &mut self.wanted[wanted_start..] {
            for arg in &mut w.pred.args {
                *arg = unskolemize_ty(arg, &temp_skols);
            }
        }
        let deferred_start = deferred_before.min(self.deferred_eqs.len());
        for eq in &mut self.deferred_eqs[deferred_start..] {
            eq.lhs = unskolemize_ty(&eq.lhs, &temp_skols);
            eq.rhs = unskolemize_ty(&eq.rhs, &temp_skols);
            for g in &mut eq.givens {
                for arg in &mut g.args {
                    *arg = unskolemize_ty(arg, &temp_skols);
                }
            }
        }
        let coercions_start = coercions_before.min(self.coercions.len());
        for (a, b) in &mut self.coercions[coercions_start..] {
            *a = unskolemize_ty(a, &temp_skols);
            *b = unskolemize_ty(b, &temp_skols);
        }
    }

    /// Checks the alternatives of a `case`, returning one row per alternative.
    fn alt_rows(&mut self, alts: &[AstAlt], scrut_ty: &Ty, res: &Ty, scrut_var: Option<&str>) -> TR<Vec<Row>> {
        Ok(self.alt_rows_usage(alts, scrut_ty, res, scrut_var, None)?.0)
    }

    /// Checks the alternatives of a `case` or `\case`, returning rows along with the merged
    /// free-variable usage environment and scrutinee usage when `self.usage_depth > 0`.
    fn alt_rows_usage(
        &mut self,
        alts: &[AstAlt],
        scrut_ty: &Ty,
        res: &Ty,
        scrut_var: Option<&str>,
        lam_mult: Option<&Ty>,
    ) -> TR<(Vec<Row>, UsageEnv, Usage)> {
        if alts.is_empty() {
            return Ok((Vec::new(), UsageEnv::bottom(), Usage::one()));
        }
        // Functional dependencies from the scrutinee (`case evidence d of Dict -> r` where
        // `HasDict c e | e -> c`) may determine the scrutinee's type before matching opens a
        // local solver scope for an existential/GADT pattern.
        if !self.wanted.is_empty() && self.has_metas(scrut_ty) {
            self.improve_pending_wanteds()?;
        }
        // When a `case`/`\case` mixes GADT-refining and non-refining alternatives (e.g.
        // `GNil`, `GUnit`, `GMany` in GHC's `detRenameGraph`, or `(IsClientNot, SMethod_Exit)`
        // with `_ -> False` in `lsp`'s `allowedMethod`), check non-refining branches first so they
        // establish the polymorphic scrutinee and result types, and temporarily skolemize unbound
        // metas at GADT-refined index positions so refinement stays local.
        let is_refined: Vec<bool> =
            alts.iter().map(|a| self.pat_has_gadt_refinement(&a.pat)).collect();
        let has_refined = is_refined.iter().any(|&r| r);
        let has_plain = is_refined.iter().any(|&r| !r);
        let order: Vec<usize> = if has_refined && has_plain {
            (0..alts.len())
                .filter(|&i| !is_refined[i])
                .chain((0..alts.len()).filter(|&i| is_refined[i]))
                .collect()
        } else {
            (0..alts.len()).collect()
        };
        let track = self.usage_depth > 0;
        let mut rows: Vec<Option<Row>> = vec![None; alts.len()];
        let mut merged_usage: Option<UsageEnv> = None;
        let mut merged_scrut: Option<Usage> = None;
        for idx in order {
            let a = &alts[idx];
            self.loc = a.loc;
            let temp_scope = if is_refined[idx] {
                Some(self.begin_gadt_temp_skols(std::slice::from_ref(&a.pat), std::slice::from_ref(scrut_ty)))
            } else {
                None
            };
            let row_res = if track {
                self.with_usage_scope(|tc| {
                    let mark = tc.alt_begin();
                    let body_res = (|| -> TR<(CPat, CBody, Usage)> {
                        let (pat, pat_tree) = tc.check_pat_usage(&a.pat, scrut_ty, true)?;
                        if let Some(sv) = scrut_var {
                            if let Some(con_key) = super::patcheck::pat_head_con(tc, &a.pat) {
                                tc.known_cons.push((sv.to_string(), con_key));
                            }
                        }
                        let pre_rhs_metas = tc.collect_unbound_unsigned_metas();
                        let body = tc.rhs_body(&a.rhs, res)?;
                        tc.check_gadt_untouchable(&mark, &pre_rhs_metas, a.loc)?;
                        let su = if let Some(pt) = pat_tree {
                            if let Some(m) = lam_mult {
                                if !tc.is_mult_many_pruned(m) {
                                    let actual = pt.consume(&mut tc.cur_usage, &tc.metas);
                                    tc.check_sub_usage(actual, m, pt.loc(), pt.binder_name())?;
                                } else {
                                    let mut bound = Vec::new();
                                    pt.collect_bound(&mut bound);
                                    tc.cur_usage.remove_vars(&bound);
                                }
                                Usage::one()
                            } else {
                                pt.consume_case_scrut(&mut tc.cur_usage, &tc.metas)
                            }
                        } else {
                            Usage::one()
                        };
                        Ok((pat, body, su))
                    })();
                    let (mut pat, body, su) = match body_res {
                        Ok(v) => v,
                        Err(e) => {
                            tc.alt_abort(mark);
                            return Err(e);
                        }
                    };
                    let body = tc.alt_end_pats(mark, std::slice::from_mut(&mut pat), body)?;
                    Ok((Row { pats: vec![pat], body }, su))
                })
            } else {
                (|| -> TR<((Row, Usage), UsageEnv)> {
                    let mark = self.alt_begin();
                    let body_res = (|| -> TR<(CPat, CBody)> {
                        let pat = self.check_pat(&a.pat, scrut_ty)?;
                        if let Some(sv) = scrut_var {
                            if let Some(con_key) = super::patcheck::pat_head_con(self, &a.pat) {
                                self.known_cons.push((sv.to_string(), con_key));
                            }
                        }
                        let pre_rhs_metas = self.collect_unbound_unsigned_metas();
                        let body = self.rhs_body(&a.rhs, res)?;
                        self.check_gadt_untouchable(&mark, &pre_rhs_metas, a.loc)?;
                        Ok((pat, body))
                    })();
                    let (mut pat, body) = match body_res {
                        Ok(v) => v,
                        Err(e) => {
                            self.alt_abort(mark);
                            return Err(e);
                        }
                    };
                    let body = self.alt_end_pats(mark, std::slice::from_mut(&mut pat), body)?;
                    Ok(((Row { pats: vec![pat], body }, Usage::one()), UsageEnv::empty()))
                })()
            };
            if let Some(scope) = temp_scope {
                self.end_gadt_temp_skols(scope);
            }
            let ((row, su), alt_u) = row_res?;
            rows[idx] = Some(row);
            if track {
                merged_usage = Some(match merged_usage {
                    None => alt_u,
                    Some(prev) => UsageEnv::sup(prev, alt_u),
                });
                merged_scrut = Some(match merged_scrut {
                    None => su,
                    Some(prev) => Usage::sup(prev, su),
                });
            }
        }
        Ok((
            rows.into_iter().map(|r| r.expect("every alt checked")).collect(),
            merged_usage.unwrap_or_else(UsageEnv::empty),
            merged_scrut.unwrap_or_else(Usage::one),
        ))
    }

    /// Checks a right-hand side. `where` bindings scope over guards and bodies.
    pub fn rhs_body(&mut self, rhs: &Rhs, ty: &Ty) -> TR<CBody> {
        self.rhs_body_with_ty_binders(rhs, ty, &[])
    }

    pub(super) fn rhs_body_with_ty_binders(
        &mut self,
        rhs: &Rhs,
        ty: &Ty,
        outer_ty_skols: &[Ty],
    ) -> TR<CBody> {
        // ImplicitParams: `where ?x = e` gives the right-hand side a binding for `?x`.
        if rhs.wheres.iter().any(|d| matches!(d, Decl::IPBind { .. })) {
            let mark = self.alt_begin();
            let ip_res = (|| -> TR<(Vec<(String, Core)>, CBody)> {
                let mut binds: Vec<(String, Core)> = Vec::new();
                for d in &rhs.wheres {
                    if let Decl::IPBind { name, expr, loc } = d {
                        self.loc = *loc;
                        let (ce, te) = self.infer(expr)?;
                        let ev = self.fresh_name("ip");
                        binds.push((ev.clone(), ce));
                        self.add_given(super::Given {
                            pred: super::types::Pred { class: format!("?{name}"), args: vec![te] },
                            ev: Core::Var(ev),
                        });
                    }
                }
                let others: Vec<Decl> = rhs.wheres.iter().filter(|d| !matches!(d, Decl::IPBind { .. })).cloned().collect();
                let inner =
                    self.rhs_body_with_ty_binders(&Rhs { body: rhs.body.clone(), wheres: others }, ty, outer_ty_skols)?;
                Ok((binds, inner))
            })();
            let (binds, inner) = match ip_res {
                Ok(v) => v,
                Err(e) => {
                    self.alt_abort(mark);
                    return Err(e);
                }
            };
            let body = self.alt_end(mark, inner)?;
            return Ok(CBody::Where(binds, Box::new(body)));
        }
        let has_mult = rhs.wheres.iter().any(|d| matches!(d, Decl::MultBind { .. }));
        if !rhs.wheres.is_empty() && (self.usage_depth > 0 || has_mult) {
            let (wheres, local_usages) = self.with_pat_bind_scope(|tc| tc.infer_binds_usage(&rhs.wheres, false))?;
            let track_mult = local_usages.iter().any(|g| {
                g.mult.as_ref().is_some_and(|m| !self.is_mult_many_pruned(m))
                    || g.binder_mults.iter().any(|(_, m, _)| !self.is_mult_many_pruned(m))
            });
            let (body, mut body_u) = self.with_tracking_usage(track_mult, |tc| match &rhs.body {
                Body::Plain(e) => Ok(CBody::Expr(tc.check_with_ty_binders(e, ty, outer_ty_skols)?)),
                Body::Guarded(alts) => Ok(CBody::Guards(tc.guard_alts(alts, ty)?)),
            })?;
            self.resolve_local_usages(local_usages, &mut body_u)?;
            if self.usage_depth > 0 {
                self.cur_usage.add_assign(body_u);
            }
            return Ok(if wheres.is_empty() {
                body
            } else {
                CBody::Where(wheres, Box::new(body))
            });
        }
        let (mut wheres, deferred) = if rhs.wheres.is_empty() {
            (Vec::new(), Vec::new())
        } else {
            self.infer_local_deferring(&rhs.wheres)?
        };
        let body = match &rhs.body {
            Body::Plain(e) => CBody::Expr(self.check_with_ty_binders(e, ty, outer_ty_skols)?),
            Body::Guarded(alts) => CBody::Guards(self.guard_alts(alts, ty)?),
        };
        wheres.extend(self.finish_deferred(deferred)?);
        Ok(if wheres.is_empty() {
            body
        } else {
            CBody::Where(wheres, Box::new(body))
        })
    }

    fn guard_alts(&mut self, alts: &[(Vec<Stmt>, Expr)], ty: &Ty) -> TR<Vec<(Vec<CGuard>, Core)>> {
        let has_mult_let = alts.iter().any(|(conds, _)| {
            conds.iter().any(|s| {
                matches!(s, Stmt::Let { decls, .. } if decls.iter().any(|d| matches!(d, Decl::MultBind { .. })))
            })
        });
        // When the expected result type still contains unsolved metas, check alternatives without
        // GADT/equality-introducing pattern guards first (e.g. `| otherwise = rawVals` before
        // `| Just Refl <- testEquality ... = ...`), so the unrefined branch determines outer metas
        // rather than letting a local equality bind them to a refined type.
        let order: Vec<usize> = if alts.len() > 1 && self.has_metas(ty) {
            let mut non_gadt = Vec::with_capacity(alts.len());
            let mut gadt = Vec::new();
            for (i, (conds, _)) in alts.iter().enumerate() {
                let has_gadt = conds.iter().any(|s| {
                    matches!(s, Stmt::Bind { pat, .. } if self.pat_may_introduce_constraints(pat))
                });
                if has_gadt {
                    gadt.push(i);
                } else {
                    non_gadt.push(i);
                }
            }
            non_gadt.extend(gadt);
            non_gadt
        } else {
            (0..alts.len()).collect()
        };
        let track = self.usage_depth > 0 || has_mult_let;
        if !track {
            let mut slots: Vec<Option<(Vec<CGuard>, Core)>> = vec![None; alts.len()];
            for idx in order {
                let (conds, e) = &alts[idx];
                let mut gs = Vec::with_capacity(conds.len());
                // A pattern guard whose pattern gives constraints (`| Dict <- d`) scopes them over
                // the guards after it and the body: their evidence is bound right after it.
                let mut scopes: Vec<(super::AltMark, usize)> = Vec::new();
                let alt_res = (|| -> TR<Core> {
                    for s in conds {
                        if let Stmt::Bind { pat, expr, loc } = s {
                            self.loc = *loc;
                            let (ce, te) = self.infer(expr)?;
                            let mark = self.alt_begin();
                            let cp = match self.check_pat(pat, &te) {
                                Ok(cp) => cp,
                                Err(err) => {
                                    self.alt_abort(mark);
                                    return Err(err);
                                }
                            };
                            gs.push(CGuard::Pat(cp, ce));
                            if self.alt_introduced(&mark) {
                                scopes.push((mark, gs.len()));
                            } else {
                                self.alt_merge(mark);
                            }
                            continue;
                        }
                        gs.push(self.guard(s)?);
                    }
                    self.check(e, ty)
                })();
                let c = match alt_res {
                    Ok(c) => c,
                    Err(err) => {
                        while let Some((mark, _)) = scopes.pop() {
                            self.alt_abort(mark);
                        }
                        return Err(err);
                    }
                };
                while let Some((mark, pos)) = scopes.pop() {
                    let binds = match self.alt_end_binds(mark) {
                        Ok(binds) => binds,
                        Err(err) => {
                            while let Some((m, _)) = scopes.pop() {
                                self.alt_abort(m);
                            }
                            return Err(err);
                        }
                    };
                    if !binds.is_empty() {
                        if let CGuard::Pat(cp, _) = &mut gs[pos - 1] {
                            wrap_cpat_needed_binds(cp, &binds);
                        }
                        gs.insert(pos, CGuard::Let(binds));
                    }
                }
                slots[idx] = Some((gs, c));
            }
            return Ok(slots.into_iter().map(Option::unwrap).collect());
        }

        enum GuardUsage {
            Bool(UsageEnv),
            Bind { bound: Vec<String>, expr_u: UsageEnv },
            Let(Vec<super::usage::LocalGroupUsage>),
        }

        let mut slots: Vec<Option<(Vec<CGuard>, Core)>> = vec![None; alts.len()];
        let mut merged_usage: Option<UsageEnv> = None;
        for idx in order {
            let (conds, e) = &alts[idx];
            let ((gs, c), alt_u) = self.with_tracking_usage(has_mult_let, |tc| {
                let mut gs = Vec::with_capacity(conds.len());
                let mut scopes: Vec<(super::AltMark, usize)> = Vec::new();
                let mut g_usages: Vec<GuardUsage> = Vec::with_capacity(conds.len());
                let alt_res = (|| -> TR<(Core, UsageEnv)> {
                    for s in conds {
                        match s {
                            Stmt::Bind { pat, expr, loc } => {
                                tc.loc = *loc;
                                let ((ce, te), mut u_e) = tc.with_usage_scope(|tc| tc.infer(expr))?;
                                // Pattern guards always scale their scrutinee by `Many` in GHC 9.12.2.
                                u_e.scale_by(&Usage::Many);
                                let mark = tc.alt_begin();
                                let cp = match tc.check_pat(pat, &te) {
                                    Ok(cp) => cp,
                                    Err(err) => {
                                        tc.alt_abort(mark);
                                        return Err(err);
                                    }
                                };
                                gs.push(CGuard::Pat(cp, ce));
                                if tc.alt_introduced(&mark) {
                                    scopes.push((mark, gs.len()));
                                } else {
                                    tc.alt_merge(mark);
                                }
                                let bound = crate::rename::pat_vars(pat).into_iter().map(|(v, _)| v).collect();
                                g_usages.push(GuardUsage::Bind { bound, expr_u: u_e });
                            }
                            Stmt::Expr { expr, loc } => {
                                tc.loc = *loc;
                                let b = tc.bool_ty();
                                let (cb, mut u_b) = tc.with_usage_scope(|tc| tc.check(expr, &b))?;
                                // Boolean guards always scale their condition by `Many` in GHC 9.12.2.
                                u_b.scale_by(&Usage::Many);
                                gs.push(CGuard::Bool(cb));
                                g_usages.push(GuardUsage::Bool(u_b));
                            }
                            Stmt::Let { decls, loc } => {
                                tc.loc = *loc;
                                let (binds, local_usages) = tc.with_pat_bind_scope(|tc| tc.infer_binds_usage(decls, false))?;
                                gs.push(CGuard::Let(binds));
                                g_usages.push(GuardUsage::Let(local_usages));
                            }
                        }
                    }
                    let (c, mut body_u) = tc.with_usage_scope(|tc| tc.check(e, ty))?;
                    for gu in g_usages.into_iter().rev() {
                        match gu {
                            GuardUsage::Bool(u) => body_u.add_assign(u),
                            GuardUsage::Bind { bound, expr_u } => {
                                body_u.remove_vars(&bound);
                                body_u.add_assign(expr_u);
                            }
                            GuardUsage::Let(local_usages) => {
                                tc.resolve_local_usages(local_usages, &mut body_u)?;
                            }
                        }
                    }
                    Ok((c, body_u))
                })();
                let (c, body_u) = match alt_res {
                    Ok(v) => v,
                    Err(err) => {
                        while let Some((mark, _)) = scopes.pop() {
                            tc.alt_abort(mark);
                        }
                        return Err(err);
                    }
                };
                while let Some((mark, pos)) = scopes.pop() {
                    let binds = match tc.alt_end_binds(mark) {
                        Ok(binds) => binds,
                        Err(err) => {
                            while let Some((m, _)) = scopes.pop() {
                                tc.alt_abort(m);
                            }
                            return Err(err);
                        }
                    };
                    if !binds.is_empty() {
                        if let CGuard::Pat(cp, _) = &mut gs[pos - 1] {
                            wrap_cpat_needed_binds(cp, &binds);
                        }
                        gs.insert(pos, CGuard::Let(binds));
                    }
                }
                tc.cur_usage.add_assign(body_u);
                Ok((gs, c))
            })?;
            slots[idx] = Some((gs, c));
            merged_usage = Some(match merged_usage {
                None => alt_u,
                Some(prev) => UsageEnv::sup(prev, alt_u),
            });
        }
        if self.usage_depth > 0 {
            if let Some(u) = merged_usage {
                self.cur_usage.add_assign(u);
            }
        }
        Ok(slots.into_iter().map(Option::unwrap).collect())
    }

    fn guard(&mut self, s: &Stmt) -> TR<CGuard> {
        match s {
            Stmt::Expr { expr, loc } => {
                self.loc = *loc;
                let b = self.bool_ty();
                Ok(CGuard::Bool(self.check(expr, &b)?))
            }
            Stmt::Bind { pat, expr, loc } => {
                self.loc = *loc;
                let (ce, te) = self.infer(expr)?;
                let cp = self.check_pat(pat, &te)?;
                Ok(CGuard::Pat(cp, ce))
            }
            Stmt::Let { decls, loc } => {
                self.loc = *loc;
                Ok(CGuard::Let(self.infer_local(decls)?))
            }
        }
    }

    // ----- desugaring to AST ------------------------------------------------

    fn desugar_do(&mut self, stmts: &[Stmt], loc: Loc) -> TR<Expr> {
        let Some((first, rest)) = stmts.split_first() else {
            self.loc = loc;
            return self.err("Empty 'do' block");
        };
        if rest.is_empty() {
            return match first {
                Stmt::Expr { expr, .. } => Ok(expr.clone()),
                Stmt::Bind { loc, .. } | Stmt::Let { loc, .. } => {
                    self.loc = *loc;
                    self.err("The last statement in a 'do' block must be an expression")
                }
            };
        }
        match first {
            Stmt::Expr { expr, loc } => {
                let r = self.desugar_do(rest, loc.clone())?;
                Ok(app(app(prelude(">>", *loc), expr.clone()), r))
            }
            Stmt::Bind { pat, expr, loc } => {
                let r = self.desugar_do(rest, *loc)?;
                let lam = if self.irrefutable(pat) {
                    lam1(pat.clone(), r, *loc)
                } else {
                    let x = self.fresh_name("$dox");
                    let msg = format!("Pattern match failure in `do' block at {}:{}", loc.line, loc.col);
                    let fail_call = app(prelude("fail", *loc), Expr::Lit(Lit::Str(msg), *loc));
                    let case = Expr::Case(
                        Box::new(var(&x, *loc)),
                        vec![
                            AstAlt {
                                pat: pat.clone(),
                                rhs: plain_rhs(r),
                                loc: *loc,
                            },
                            AstAlt {
                                pat: Pat::Wild(*loc),
                                rhs: plain_rhs(fail_call),
                                loc: *loc,
                            },
                        ],
                        *loc,
                    );
                    lam1(Pat::Var(x, *loc), case, *loc)
                };
                Ok(app(app(prelude(">>=", *loc), expr.clone()), lam))
            }
            Stmt::Let { decls, loc } => {
                let r = self.desugar_do(rest, *loc)?;
                Ok(Expr::Let(decls.clone(), Box::new(r), *loc))
            }
        }
    }

    /// Patterns that cannot fail, and so need no `fail` in a `do` block.
    fn irrefutable(&self, p: &Pat) -> bool {
        match p {
            Pat::Var(..) | Pat::Wild(_) | Pat::Lazy(..) | Pat::TyArg(..) => true,
            Pat::Bang(sub, _)
            | Pat::Sig(sub, _, _)
            | Pat::As(_, sub, _)
            | Pat::PatSyn(_, sub, _, _)
            | Pat::View(_, sub, _) => self.irrefutable(sub),
            Pat::Tuple(ps, _) => ps.iter().all(|p| self.irrefutable(p)),
            Pat::Or(ps, _) => ps.iter().any(|p| self.irrefutable(p)),
            Pat::Rec { con, fields, .. } => {
                let single = self
                    .env
                    .datacons
                    .get(&qkey(con))
                    .and_then(|d| self.env.tycons.get(&d.tycon))
                    .is_some_and(|t| t.cons.len() == 1);
                single
                    && fields
                        .iter()
                        .all(|(_, sub)| sub.as_ref().is_none_or(|p| self.irrefutable(p)))
            }
            Pat::Con(q, args, _) => {
                let single = self
                    .env
                    .datacons
                    .get(&qkey(q))
                    .and_then(|d| self.env.tycons.get(&d.tycon))
                    .is_some_and(|t| t.cons.len() == 1);
                single && args.iter().all(|a| self.irrefutable(a))
            }
            _ => false,
        }
    }

    /// A parallel comprehension `[e | qs1 | qs2 | ..]` (ParallelListComp): each branch is the
    /// list of the variables it binds, the lists are zipped, and `e` is drawn from the zip
    /// (`[e | ((x1, ..), ((y1, ..), ..)) <- zip [(x1, ..) | qs1] (zip [(y1, ..) | qs2] ..)]`).
    fn desugar_parallel_comp(&mut self, body: &Expr, branches: &[Vec<Stmt>], loc: Loc) -> Expr {
        let mut lists: Vec<(Pat, Expr)> = Vec::new();
        for b in branches {
            let mut vars: Vec<String> = Vec::new();
            for st in b {
                match st {
                    Stmt::Bind { pat, .. } => vars.extend(crate::rename::pat_vars(pat).into_iter().map(|(v, _)| v)),
                    Stmt::Let { decls, .. } => {
                        for d in decls {
                            let inner = match d {
                                Decl::MultBind { decl, .. } => decl.as_ref(),
                                other => other,
                            };
                            match inner {
                                Decl::Fun { name, .. } => vars.push(name.clone()),
                                Decl::PatBind { pat, .. } => {
                                    vars.extend(crate::rename::pat_vars(pat).into_iter().map(|(v, _)| v))
                                }
                                _ => {}
                            }
                        }
                    }
                    Stmt::Expr { .. } => {}
                }
            }
            let pat = match vars.as_slice() {
                [one] => Pat::Var(one.clone(), loc),
                _ => Pat::Tuple(vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc),
            };
            let tuple = match vars.as_slice() {
                [one] => var(one, loc),
                _ => Expr::Tuple(vars.iter().map(|v| Some(var(v, loc))).collect(), loc),
            };
            let list = self.desugar_comp(&tuple, b, loc);
            lists.push((pat, list));
        }
        let Some((mut pat, mut list)) = lists.pop() else {
            return Expr::List(vec![], loc);
        };
        while let Some((p, l)) = lists.pop() {
            list = app(app(prelude("zip", loc), l), list);
            pat = Pat::Tuple(vec![p, pat], loc);
        }
        self.desugar_comp(body, &[Stmt::Bind { pat, expr: list, loc }], loc)
    }

    /// `[e | quals]`, as GHC desugars it: `build (\c n -> T[e | quals] c n)` with
    /// `T[e | ] c r = c e r`, `T[e | b, Q] c r = if b then T[e | Q] c r else r`,
    /// `T[e | let ds, Q] c r = let ds in T[e | Q] c r` and
    /// `T[e | p <- l, Q] c r = foldr (\x acc -> case x of p -> T[e | Q] c acc; _ -> acc) r l`,
    /// so that a comprehension fuses with what consumes it and its generators (no `++`). Where
    /// `build` is not defined yet (the first base modules), `c` and `n` are `(:)` and `[]`.
    fn desugar_comp(&mut self, body: &Expr, quals: &[Stmt], loc: Loc) -> Expr {
        let build = self.resolve_key("Base.build");
        if self.lookup_var(&build).is_none() {
            let cons = Expr::Con(QName { qual: Some(crate::rename::BUILTIN.into()), name: ":".into() }, loc);
            return self.comp_fold(body, quals, &cons, Expr::List(vec![], loc), loc);
        }
        let c = self.fresh_name("lcc");
        let n = self.fresh_name("lcn");
        let inner = self.comp_fold(body, quals, &var(&c, loc), var(&n, loc), loc);
        app(prelude("build", loc), Expr::Lam(vec![Pat::Var(c, loc), Pat::Var(n, loc)], Box::new(inner), loc))
    }

    /// `T[body | quals] cons rest` (see `desugar_comp`).
    fn comp_fold(&mut self, body: &Expr, quals: &[Stmt], cons: &Expr, rest: Expr, loc: Loc) -> Expr {
        let Some((first, more)) = quals.split_first() else {
            return app(app(cons.clone(), body.clone()), rest);
        };
        match first {
            Stmt::Expr { expr, loc: l } => {
                let tail = self.comp_fold(body, more, cons, rest.clone(), loc);
                Expr::If(Box::new(expr.clone()), Box::new(tail), Box::new(rest), *l)
            }
            Stmt::Let { decls, loc: l } => {
                let tail = self.comp_fold(body, more, cons, rest, loc);
                Expr::Let(decls.clone(), Box::new(tail), *l)
            }
            Stmt::Bind { pat, expr, loc: l } => {
                // A fresh name for each (a comprehension in another's qualifiers has its own).
                let x = self.fresh_name("$lcx");
                let acc = self.fresh_name("lcacc");
                let tail = self.comp_fold(body, more, cons, var(&acc, *l), loc);
                let case = Expr::Case(
                    Box::new(var(&x, *l)),
                    vec![
                        AstAlt { pat: pat.clone(), rhs: plain_rhs(tail), loc: *l },
                        AstAlt { pat: Pat::Wild(*l), rhs: plain_rhs(var(&acc, *l)), loc: *l },
                    ],
                    *l,
                );
                let step = Expr::Lam(vec![Pat::Var(x, *l), Pat::Var(acc, *l)], Box::new(case), *l);
                app(app(app(prelude("foldr", *l), step), rest), expr.clone())
            }
        }
    }

    fn infer_rec_upd_at(
        &mut self,
        e: &Expr,
        fields: &[(QName, Option<Expr>)],
        loc: Loc,
        expected: Option<&Ty>,
    ) -> TR<(Core, Ty)> {
        if !fields.iter().any(|(f, _)| f.qual.as_deref() == Some("%Ambig")) {
            return self.infer_rec_upd(e, fields, loc, expected);
        }
        let tycon_of = |tc: &Checker, t: &Ty| -> Option<String> {
            let norm = tc.normalize(t);
            match norm.split_apps().0 {
                Ty::Con(c) => Some(c.clone()),
                _ => None,
            }
        };
        let mut pre: Option<(String, Core)> = None;
        let tycon = match expected.and_then(|t| tycon_of(self, t)) {
            Some(tc) => tc,
            None => {
                let (ce, te) = self.infer(e)?;
                let Some(tc) = tycon_of(self, &te) else {
                    return self.err("Ambiguous record update: unable to determine the record type from context");
                };
                let tmp = self.fresh_name("ru");
                self.vars.insert(tmp.clone(), Scheme::mono(te));
                pre = Some((tmp, ce));
                tc
            }
        };
        let mut resolved: Vec<(QName, Option<Expr>)> = Vec::with_capacity(fields.len());
        for (f, v) in fields {
            if f.qual.as_deref() == Some("%Ambig") {
                let mut found: Option<QName> = None;
                for cand in f.name.split('\x1f') {
                    let belongs = self.env.fields.get(cand).is_some_and(|owners| {
                        owners
                            .iter()
                            .any(|(con_key, _)| self.env.datacons.get(con_key).is_some_and(|dc| dc.tycon == tycon))
                    });
                    if belongs {
                        if found.is_some() {
                            if let Some((tmp, _)) = &pre {
                                self.vars.remove(tmp);
                            }
                            return self.err("Ambiguous record update field");
                        }
                        found = Some(split_qualified(cand));
                    }
                }
                let Some(q) = found else {
                    if let Some((tmp, _)) = &pre {
                        self.vars.remove(tmp);
                    }
                    return self.err(format!("No constructor of ‘{tycon}’ has all these fields"));
                };
                resolved.push((q, v.clone()));
            } else {
                resolved.push((f.clone(), v.clone()));
            }
        }
        let target = match &pre {
            Some((tmp, _)) => var(tmp, loc),
            None => e.clone(),
        };
        let res = self.infer_rec_upd(&target, &resolved, loc, expected);
        if let Some((tmp, ce)) = pre {
            self.vars.remove(&tmp);
            let (core, ty) = res?;
            Ok((Core::Let(vec![(tmp, ce)], Box::new(core)), ty))
        } else {
            res
        }
    }

    fn infer_rec_upd(
        &mut self,
        e: &Expr,
        fields: &[(QName, Option<Expr>)],
        loc: Loc,
        expected: Option<&Ty>,
    ) -> TR<(Core, Ty)> {
        // Constructors that have every updated field.
        let mut cons: Option<Vec<String>> = None;
        for (f, _) in fields {
            let key = qkey(f);
            let owners: Vec<String> = self
                .env
                .fields
                .get(&key)
                .map(|v| v.iter().map(|(c, _)| c.clone()).collect())
                .unwrap_or_default();
            cons = Some(match cons {
                None => owners,
                Some(prev) => prev.into_iter().filter(|c| owners.contains(c)).collect(),
            });
        }
        let cons = cons.unwrap_or_default();
        if cons.is_empty() {
            return self.err("No constructor has all these fields");
        }
        // The new values go straight into the constructor applications (only one alternative
        // runs), so that a field of a rank-N type is checked against its polymorphic type.
        let new_values: Vec<(String, Expr)> = fields
            .iter()
            .map(|(f, v)| (f.name.clone(), v.clone().unwrap_or_else(|| var(&f.name, loc))))
            .collect();
        let mut alts = Vec::new();
        for con_key in &cons {
            let con = self.env.datacons.get(con_key).cloned().ok_or_else(|| super::TcError {
                loc,
                msg: "internal: missing constructor".into(),
            })?;
            let vars: Vec<String> = (0..con.arity).map(|_| self.fresh_name("uf")).collect();
            let mut args: Vec<Expr> = vars.iter().map(|v| var(v, loc)).collect();
            for (occ, value) in &new_values {
                if let Some(pos) = con.fields.iter().position(|o| o == occ) {
                    args[pos] = value.clone();
                }
            }
            let con_expr = Expr::Con(split_qualified(con_key), loc);
            let body = args.into_iter().fold(con_expr, app);
            let pat = Pat::Con(
                split_qualified(con_key),
                vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect(),
                loc,
            );
            alts.push(AstAlt {
                pat,
                rhs: plain_rhs(body),
                loc,
            });
        }
        self.loc = loc;
        // Propagate the expected result type into each constructor alternative so the
        // reconstructed result type (e.g. `ModIface_ phase`) is unified before checking updated
        // field RHS expressions (e.g. a GADT `case` whose branches refine `phase`).
        let r = expected.cloned().unwrap_or_else(|| self.meta());
        let s = self.fresh_name("scrut");
        let (cs, ts, rows) = if self.usage_depth > 0 {
            let ((cs, ts), mut u_rec) = self.with_usage_scope(|tc| tc.infer(e))?;
            // Record updates always consume the updated record at multiplicity `Many` in GHC 9.12.2.
            u_rec.scale_by(&Usage::Many);
            let (rows, alts_usage, _) = self.alt_rows_usage(&alts, &ts, &r, None, None)?;
            self.cur_usage.add_assign(u_rec);
            self.cur_usage.add_assign(alts_usage);
            (cs, ts, rows)
        } else {
            let (cs, ts) = self.infer(e)?;
            let rows = self.alt_rows(&alts, &ts, &r, None)?;
            (cs, ts, rows)
        };
        let sv = scrut_var_key(e);
        self.check_rec_upd(&ts, &cons, sv.as_deref(), loc);
        let mut fresh = |b: &str| self.fresh_name(b);
        let matched = compile_rows(
            std::slice::from_ref(&s),
            &rows,
            Core::Fail("Non-exhaustive patterns in record update".into()),
            &mut fresh,
        );
        Ok((self.bind_scrutinee(&ts, s, cs, matched), r))
    }

    fn infer_rec_con(&mut self, con: &QName, fields: &[(QName, Option<Expr>)], loc: Loc) -> TR<(Core, Ty)> {
        self.infer_rec_con_at(con, fields, loc, None)
    }

    fn infer_rec_con_at(&mut self, con: &QName, fields: &[(QName, Option<Expr>)], loc: Loc, expected: Option<&Ty>) -> TR<(Core, Ty)> {
        let key = qkey(con);
        let info = self.env.datacons.get(&key).cloned().ok_or_else(|| super::TcError {
            loc,
            msg: format!("Data constructor not in scope: {}", display_qname_tc(con)),
        })?;
        // The constructor is instantiated like a plain constructor reference, so its context
        // dictionaries are passed (as wanteds) ahead of the fields, as the wrapper expects.
        let (con_core, cty) = self.inst_var(&key, &info.scheme, loc);
        let mut arg_tys = Vec::new();
        let mut arg_mults = Vec::new();
        let mut cur = cty;
        for _ in 0..info.arity {
            let (m, a, r) = match self.metas.prune(&cur).as_fun_mult() {
                Some((m, a, r)) => (m, a.clone(), r.clone()),
                None => return self.err("internal: constructor type"),
            };
            arg_mults.push(m);
            arg_tys.push(a);
            cur = r;
        }
        if let Some(t) = expected {
            self.unify_at(t, &cur)?;
        }
        let mut supplied: Vec<(usize, Expr)> = Vec::with_capacity(fields.len());
        for (f, value) in fields {
            let pos = info.fields.iter().position(|o| *o == f.name).ok_or_else(|| super::TcError {
                loc,
                msg: format!("Constructor ‘{}’ does not have field ‘{}’", con.name, f.name),
            })?;
            let value = match value {
                Some(v) => v.clone(),
                None => var(&f.name, loc),
            };
            supplied.push((pos, value));
        }
        let mut args: Vec<Option<Core>> = vec![None; info.arity];
        for deferred_pass in [false, true] {
            for (pos, value) in &supplied {
                if self.is_deferred_arg(value) != deferred_pass {
                    continue;
                }
                // A field of a rank-N type is checked like a constructor argument of that type.
                if self.usage_depth > 0 {
                    let (c, mut u_f) = self.with_usage_scope(|tc| tc.check_arg(value, &arg_tys[*pos]))?;
                    u_f.scale_by_ty(&self.metas, &arg_mults[*pos]);
                    self.cur_usage.add_assign(u_f);
                    args[*pos] = Some(c);
                } else {
                    args[*pos] = Some(self.check_arg(value, &arg_tys[*pos])?);
                }
            }
        }
        let missing_fields = args.iter().enumerate().filter_map(|(i, arg)| arg.is_none().then_some(i));
        let field_name = |i: usize| info.fields.get(i).map_or_else(
                || format!("argument {}", i + 1),
                |field| format!("‘{}’", crate::rename::iface::field_label(field)),
            );
        let missing_strict: Vec<_> = missing_fields.clone().filter(|&i| info.strict.get(i) == Some(&true))
            .map(|i| format!("{} :: {}", field_name(i), self.show(&arg_tys[i]))).collect();
        if !missing_strict.is_empty() {
            return Err(super::TcError {
                loc,
                msg: format!("Record construction for ‘{}’ must supply its strict fields\nMissing: {}", con.name, missing_strict.join(", ")),
            });
        }
        let missing_lazy: Vec<_> = missing_fields.map(field_name).collect();
        if !missing_lazy.is_empty() {
            self.warnings.push((loc, format!("Fields left uninitialized in ‘{}’: {}", con.name, missing_lazy.join(", ")),
                crate::diagnostic::Warning::MissingFields));
        }
        let core = args.into_iter().enumerate().fold(con_core, |acc, (i, a)| {
            let a = a.unwrap_or_else(|| {
                Core::Fail(format!(
                    "Missing field in record construction {}",
                    info.fields.get(i).cloned().unwrap_or_default()
                ))
            });
            Core::App(Box::new(acc), Box::new(a))
        });
        Ok((core, cur))
    }

    /// Elaborates a group of local bindings (a `let` or `where`).
    pub fn infer_local(&mut self, decls: &[Decl]) -> TR<Vec<(String, Core)>> {
        self.with_pat_bind_scope(|tc| tc.infer_binds(decls, false))
    }

    /// Local bindings, with those whose type the body determines left for later (see
    /// `finish_deferred`): under MonoLocalBinds a binding that is not closed has a monomorphic
    /// type, and one that is a `case` (a GADT match, whose alternatives refine its type
    /// differently: ghc-lib-parser's `x = case ghcPass @p of GhcPs -> noAnn; ..`) is checked
    /// after its use fixes that type, as GHC's untouchable variables have it.
    pub fn infer_local_deferring(&mut self, decls: &[Decl]) -> TR<(Vec<(String, Core)>, Vec<Deferred>)> {
        if !self.mono_local_binds {
            return Ok((self.infer_local(decls)?, Vec::new()));
        }
        let mut sig_of: HashMap<String, Type> = HashMap::new();
        for d in decls {
            if let Decl::Sig { names, ty, .. } = d {
                for n in names {
                    sig_of.insert(n.clone(), ty.clone());
                }
            }
        }
        // Which declarations wait (by position), and as what.
        let candidate = |d: &Decl| -> Option<Deferred> {
            match d {
                Decl::Fun { name, clauses, loc } => {
                    if sig_of.contains_key(name)
                        || clauses.iter().any(|c| c.pats.iter().any(|p| matches!(p, Pat::TyArg(..))))
                    {
                        return None;
                    }
                    if let [c] = clauses.as_slice() {
                        if let Body::Plain(e @ Expr::Case(..)) = &c.rhs.body {
                            if c.pats.is_empty() && c.rhs.wheres.is_empty() && !self.is_closed_rhs(e) {
                                return Some(Deferred::Var(name.clone(), e.clone(), Ty::Con(String::new())));
                            }
                        }
                    }
                    // A function that mentions a scoped type variable (`pp_implicit ext = .. case
                    // ghcPass @p of ..`): checked as a `\case`-like lambda over its clauses, only
                    // when its clauses actually contain branching/constructor patterns that may
                    // benefit from an outer expected type (plain helpers like `g i = f (idx l i)`
                    // must be inferred eagerly so GADT `case` branches in the body see their type).
                    let arity = clauses.first()?.pats.len();
                    if arity > 0
                        && clauses.iter().all(|c| c.pats.len() == arity)
                        && clauses_need_deferral(clauses)
                        && self.clauses_not_closed(name, clauses)
                    {
                        return Some(Deferred::Fun {
                            name: name.clone(),
                            expr: clauses_lambda(clauses, *loc),
                            clauses: clauses.clone(),
                            ty: Ty::Con(String::new()),
                            loc: *loc,
                        });
                    }
                    None
                }
                // A pattern binding of a `case` (`(rm_fun, check_fun) = case lookup_mode of ..`),
                // its variables simple and any signature monomorphic.
                Decl::PatBind { pat, rhs, loc } => {
                    let Body::Plain(e @ Expr::Case(..)) = &rhs.body else { return None };
                    if self.is_closed_rhs(e) || !simple_pattern(pat) {
                        return None;
                    }
                    let vars: Vec<String> = crate::rename::pat_vars(pat).into_iter().map(|(v, _)| v).collect();
                    if vars.iter().any(|v| matches!(sig_of.get(v), Some(Type::Forall { .. }) | Some(Type::Qual(..)))) {
                        return None;
                    }
                    Some(Deferred::Pat { pat: pat.clone(), rhs: rhs.clone(), vars: vars.into_iter().map(|v| (v, Ty::Con(String::new()))).collect(), loc: *loc })
                }
                _ => None,
            }
        };
        let defined = |x: &Deferred| -> Vec<String> {
            match x {
                Deferred::Var(n, ..) => vec![n.clone()],
                Deferred::Fun { name, .. } => vec![name.clone()],
                Deferred::Pat { vars, .. } => vars.iter().map(|(v, _)| v.clone()).collect(),
            }
        };
        // A binding the others use is checked with them.
        let others: Vec<Decl> = decls.iter().filter(|d| candidate(d).is_none()).cloned().collect();
        let used = super::bind::decls_referenced_names(&others);
        let mut deferred: Vec<Deferred> = Vec::new();
        let mut rest: Vec<Decl> = Vec::new();
        let mut deferred_names: Vec<String> = Vec::new();
        for d in decls {
            match candidate(d) {
                Some(x)
                    if matches!(x, Deferred::Fun { .. })
                        || !defined(&x).iter().any(|n| used.contains(n)) =>
                {
                    deferred_names.extend(defined(&x));
                    deferred.push(x);
                }
                _ => rest.push(d.clone()),
            }
        }
        // The signatures of deferred pattern variables are used here, not by the others.
        rest.retain(|d| !matches!(d, Decl::Sig { names, .. } if names.iter().all(|n| deferred_names.contains(n))));
        for x in deferred.iter_mut() {
            match x {
                Deferred::Var(n, _, t) => {
                    *t = self.meta();
                    self.vars.insert(n.clone(), Scheme::mono(t.clone()));
                }
                Deferred::Fun { name, ty, .. } => {
                    *ty = self.meta();
                    self.vars.insert(name.clone(), Scheme::mono(ty.clone()));
                }
                Deferred::Pat { vars, .. } => {
                    for (v, t) in vars.iter_mut() {
                        *t = self.meta();
                        if let Some(sig) = sig_of.get(v) {
                            let sc = self.sig_scheme(sig, &[])?;
                            if sc.nvars == 0 && sc.preds.is_empty() {
                                self.unify_at(&sc.ty, t)?;
                            }
                        }
                        self.vars.insert(v.clone(), Scheme::mono(t.clone()));
                    }
                }
            }
        }
        let binds = self.infer_local(&rest)?;
        Ok((binds, deferred))
    }

    /// The names of the scoped type variables in scope.
    pub(super) fn scoped_names(&self) -> Vec<String> {
        self.scoped.iter().map(|(n, _)| n.clone()).collect()
    }

    /// Whether a name is a local variable of the enclosing scope that is not closed.
    pub(super) fn open_local(&self, n: &str) -> bool {
        n.contains('%') && self.vars.contains_key(n) && !self.closed_locals.contains(n)
    }

    /// Whether a binding's right-hand side is closed (MonoLocalBinds): it mentions no local of
    /// the enclosing scope that is not closed, and no scoped type variable.
    fn is_closed_rhs(&self, e: &Expr) -> bool {
        let names = super::bind::referenced_names(e);
        !names.iter().any(|n| self.open_local(n)) && !mentions_type_var(e, &self.scoped_names())
    }

    /// Whether a local function is not closed (MonoLocalBinds): it mentions a scoped type
    /// variable, or a local variable of the enclosing scope that is not itself closed
    /// (ghc-lib-parser's `fixAssign stmt = case stmt of ..`, mentioning `platform`).
    fn clauses_not_closed(&self, name: &str, clauses: &[Clause]) -> bool {
        let scoped = self.scoped_names();
        if clauses.iter().any(|c| rhs_mentions_scoped(&c.rhs, &scoped)) {
            return true;
        }
        let mut names = std::collections::HashSet::new();
        for c in clauses {
            names.extend(super::bind::referenced_names(&Expr::Case(
                Box::new(Expr::Wild(Loc::default())),
                vec![AstAlt { pat: Pat::Wild(Loc::default()), rhs: c.rhs.clone(), loc: Loc::default() }],
                Loc::default(),
            )));
        }
        names.iter().any(|n| n != name && self.open_local(n))
    }

    /// Checks the deferred bindings (see `infer_local_deferring`) at the types their uses gave.
    pub fn finish_deferred(&mut self, deferred: Vec<Deferred>) -> TR<Vec<(String, Core)>> {
        let mut out = Vec::new();
        for x in deferred {
            match x {
                Deferred::Var(n, e, t) => {
                    let core = self.check(&e, &t)?;
                    out.push((n, core));
                }
                Deferred::Fun { name, expr, clauses, ty, loc } => {
                    self.loc = loc;
                    let core = self.check(&expr, &ty)?;
                    if !super::patcheck::touches_poisoned_meta(&self.metas, &ty) {
                        let arity = clauses.first().map_or(0, |c| c.pats.len());
                        let mut arg_tys = Vec::with_capacity(arity);
                        let mut cur = self.metas.zonk(&ty);
                        for _ in 0..arity {
                            loop {
                                match cur {
                                    Ty::Forall(_, _, body) | Ty::Qual(_, body) => cur = (*body).clone(),
                                    _ => break,
                                }
                            }
                            if let Some((a, r)) = cur.as_fun() {
                                arg_tys.push(a.clone());
                                cur = r.clone();
                            } else {
                                break;
                            }
                        }
                        if arg_tys.len() == arity {
                            self.check_clauses_exhaustiveness(&clauses, &arg_tys, &name);
                        }
                    }
                    out.push((name, core));
                }
                Deferred::Pat { pat, rhs, vars, loc } => {
                    self.loc = loc;
                    // The pattern first, its variables at their types, then the right-hand side
                    // against the pattern's type.
                    let t = self.meta();
                    let cpat = self.with_pat_bind_scope(|tc| tc.check_pat(&pat, &t))?;
                    for (v, vt) in &vars {
                        let bound = self.vars[v].ty.clone();
                        self.unify_at(&bound, vt)?;
                    }
                    let body = self.rhs_body(&rhs, &t)?;
                    self.check_pat_bind(&pat, &rhs, &t, loc);
                    let s = self.fresh_name("pb");
                    let mut fresh = |b: &str| self.fresh_name(b);
                    let rhs_core = compile_body(&body, Core::Fail("Non-exhaustive guards in pattern binding".into()), &mut fresh);
                    out.push((s.clone(), rhs_core));
                    for (v, _) in &vars {
                        let extract = compile_rows(
                            std::slice::from_ref(&s),
                            &[Row { pats: vec![cpat.clone()], body: CBody::Expr(Core::Var(v.clone())) }],
                            Core::Fail("Irrefutable pattern failed".into()),
                            &mut fresh,
                        );
                        out.push((v.clone(), extract));
                    }
                }
            }
        }
        Ok(out)
    }
}

/// The boxing constructors of unboxed types (`I#` and friends), which are identities here.
/// The unboxed and boxed types of a boxing constructor such as `I#` (`Int#`, `Int`).
pub fn boxing_types(key: &str) -> Option<(&'static str, &'static str)> {
    Some(match key {
        "GHC.Internal.Int.I8#" => ("GHC.Prim.Int8#", "GHC.Internal.Int.Int8"),
        "GHC.Internal.Int.I16#" => ("GHC.Prim.Int16#", "GHC.Internal.Int.Int16"),
        "GHC.Internal.Int.I32#" => ("GHC.Prim.Int32#", "GHC.Internal.Int.Int32"),
        "GHC.Internal.Int.I64#" => ("GHC.Prim.Int64#", "GHC.Internal.Int.Int64"),
        "GHC.Internal.Word.W8#" => ("GHC.Prim.Word8#", "GHC.Internal.Word.Word8"),
        "GHC.Internal.Word.W16#" => ("GHC.Prim.Word16#", "GHC.Internal.Word.Word16"),
        "GHC.Internal.Word.W32#" => ("GHC.Prim.Word32#", "GHC.Internal.Word.Word32"),
        "GHC.Internal.Word.W64#" => ("GHC.Prim.Word64#", "GHC.Internal.Word.Word64"),
        _ => match key.rsplit_once('.').map_or(key, |(_, n)| n) {
            "I#" if key.ends_with("I#") => ("GHC.Prim.Int#", "GHC.Types.Int"),
            "W#" if key.ends_with("W#") => ("GHC.Prim.Word#", "GHC.Types.Word"),
            "D#" if key.ends_with("D#") => ("GHC.Prim.Double#", "GHC.Types.Double"),
            "F#" if key.ends_with("F#") => ("GHC.Prim.Float#", "GHC.Types.Float"),
            "C#" if key.ends_with("C#") => ("GHC.Prim.Char#", "GHC.Types.Char"),
            _ => return None,
        },
    })
}

pub fn is_boxing_con(key: &str) -> bool {
    matches!(
        key,
        "GHC.Exts.I#" | "GHC.Exts.D#" | "GHC.Exts.C#" | "GHC.Exts.W#" | "GHC.Exts.F#"
            | "GHC.Types.I#" | "GHC.Types.D#" | "GHC.Types.C#" | "GHC.Types.W#" | "GHC.Types.F#"
            | "GHC.Internal.Int.I8#" | "GHC.Internal.Int.I16#" | "GHC.Internal.Int.I32#" | "GHC.Internal.Int.I64#"
            | "GHC.Internal.Word.W8#" | "GHC.Internal.Word.W16#" | "GHC.Internal.Word.W32#" | "GHC.Internal.Word.W64#"
    )
}

/// Splits a function type, assuming it is one.
fn split_fun_ty(t: &Ty) -> (Ty, Ty) {
    match t.as_fun() {
        Some((a, r)) => (a.clone(), r.clone()),
        None => (t.clone(), t.clone()),
    }
}

fn plain_rhs(e: Expr) -> Rhs {
    Rhs {
        body: Body::Plain(e),
        wheres: Vec::new(),
    }
}

/// Splits a qualified key `M.x` back into a renamed name.
fn split_qualified(key: &str) -> QName {
    let u = super::types::unqualify(key);
    let m = &key[..key.len() - u.len()];
    if m.is_empty() {
        QName::unqual(key)
    } else {
        QName {
            qual: Some(m.trim_end_matches('.').to_string()),
            name: u.to_string(),
        }
    }
}

/// Prefix of the alias of a banged pattern binding: the body forces these before running.
pub const STRICT_BIND: &str = "strict%";

pub fn wrap_let(binds: Vec<(String, Core)>, body: Core) -> Core {
    if binds.is_empty() {
        return body;
    }
    let forced: Vec<String> = binds
        .iter()
        .filter(|(n, _)| n.starts_with(STRICT_BIND))
        .map(|(n, _)| n.clone())
        .collect();
    let mut body = body;
    for n in forced.into_iter().rev() {
        body = Core::Case(Box::new(Core::Var(n.clone())), format!("{n}!"), vec![Alt::Default(body)]);
    }
    Core::Let(binds, Box::new(body))
}

/// A MagicHash literal as Core, with the name of its primitive type (from GHC.Prim).
pub fn prim_lit(p: &crate::syntax::token::PrimLit, negative: bool) -> (Core, &'static str) {
    use crate::syntax::token::PrimLit;
    let sign = if negative { "-" } else { "" };
    let parse_signed = |s: &str| -> i128 {
        let text = if negative {
            if let Some(rest) = s.strip_prefix('-') {
                rest.to_string()
            } else {
                format!("-{s}")
            }
        } else {
            s.to_string()
        };
        text.parse::<i128>().unwrap_or(0)
    };
    let parse_unsigned = |s: &str| -> u64 {
        parse_signed(s) as u64
    };
    match p {
        PrimLit::Int(s) => (Core::Lit(CLit::Int(parse_signed(s) as i64)), "GHC.Prim.Int#"),
        PrimLit::Word(s) => (Core::Lit(CLit::Int(parse_unsigned(s) as i64)), "GHC.Prim.Word#"),
        PrimLit::Int8(s) => (Core::Lit(CLit::Int(parse_signed(s) as i8 as i64)), "GHC.Prim.Int8#"),
        PrimLit::Word8(s) => (Core::Lit(CLit::Int(parse_unsigned(s) as u8 as i64)), "GHC.Prim.Word8#"),
        PrimLit::Int16(s) => (Core::Lit(CLit::Int(parse_signed(s) as i16 as i64)), "GHC.Prim.Int16#"),
        PrimLit::Word16(s) => (Core::Lit(CLit::Int(parse_unsigned(s) as u16 as i64)), "GHC.Prim.Word16#"),
        PrimLit::Int32(s) => (Core::Lit(CLit::Int(parse_signed(s) as i32 as i64)), "GHC.Prim.Int32#"),
        PrimLit::Word32(s) => (Core::Lit(CLit::Int(parse_unsigned(s) as u32 as i64)), "GHC.Prim.Word32#"),
        PrimLit::Int64(s) => (Core::Lit(CLit::Int(parse_signed(s) as i64)), "GHC.Prim.Int64#"),
        PrimLit::Word64(s) => (Core::Lit(CLit::Int(parse_unsigned(s) as i64)), "GHC.Prim.Word64#"),
        PrimLit::Float(s) => (Core::Lit(CLit::Double(format!("{sign}{s}").parse().unwrap_or(0.0))), "GHC.Prim.Float#"),
        PrimLit::Double(s) => (Core::Lit(CLit::Double(format!("{sign}{s}").parse().unwrap_or(0.0))), "GHC.Prim.Double#"),
        PrimLit::Char(c) => (Core::Lit(CLit::Char(*c)), "GHC.Prim.Char#"),
        PrimLit::Str(s) => (Core::Lit(CLit::Addr(s.clone())), "GHC.Prim.Addr#"),
    }
}

/// Whether an expression has a scoped type variable (one of `scoped`, in scope from an
/// enclosing signature) in a visible type application or an annotation, anywhere inside it:
/// the binding is then not closed. Variables a nested `forall` binds are not scoped ones.
fn ty_has_var_scoped(t: &Type, scoped: &[String], bound: &mut Vec<String>) -> bool {
    match t {
        Type::Var(v, _) => scoped.contains(v) && !bound.contains(v),
        Type::App(a, b) | Type::Fun(a, b) => ty_has_var_scoped(a, scoped, bound) || ty_has_var_scoped(b, scoped, bound),
        Type::MultFun(m, a, b) => {
            ty_has_var_scoped(m, scoped, bound)
                || ty_has_var_scoped(a, scoped, bound)
                || ty_has_var_scoped(b, scoped, bound)
        }
        Type::List(a, _) => ty_has_var_scoped(a, scoped, bound),
        Type::Tuple(ts, _) => ts.iter().any(|x| ty_has_var_scoped(x, scoped, bound)),
        Type::Forall { binders: bs, body: b, .. } => {
            let mark = bound.len();
            bound.extend(bs.iter().map(|x| x.name.clone()));
            let r = ty_has_var_scoped(b, scoped, bound);
            bound.truncate(mark);
            r
        }
        Type::Qual(ctx, b) => ctx.iter().any(|c| ty_has_var_scoped(c, scoped, bound)) || ty_has_var_scoped(b, scoped, bound),
        Type::Sig(a, _) => ty_has_var_scoped(a, scoped, bound),
        _ => false,
    }
}

fn mentions_type_var(e: &Expr, scoped: &[String]) -> bool {
    let ty = |t: &Type| ty_has_var_scoped(t, scoped, &mut Vec::new());
    let ex = |x: &Expr| mentions_type_var(x, scoped);
    let stmt = |s: &Stmt| match s {
        Stmt::Bind { expr, .. } | Stmt::Expr { expr, .. } => ex(expr),
        Stmt::Let { decls, .. } => decls.iter().any(|d| decl_mentions_type_var(d, scoped)),
    };
    match e {
        Expr::Var(q, _) if q.qual.as_deref() == Some(crate::rename::SCOPED_TYVAR) => {
            scoped.iter().any(|s| s == &q.name)
        }
        Expr::TyApp(f, t, _) => ty(t) || ex(f),
        Expr::Sig(x, t, _) => ty(t) || ex(x),
        Expr::App(f, x) => ex(f) || ex(x),
        Expr::OpChain(items, _) => items.iter().any(|i| matches!(i, crate::syntax::ast::OpItem::Operand(x) if ex(x))),
        Expr::Lam(_, b, _) => ex(b),
        Expr::Let(ds, b, _) => ds.iter().any(|d| decl_mentions_type_var(d, scoped)) || ex(b),
        Expr::If(c, t, f, _) => ex(c) || ex(t) || ex(f),
        Expr::MultiIf(alts, _) => alts.iter().any(|(conds, x)| conds.iter().any(stmt) || ex(x)),
        Expr::Case(s, alts, _) => ex(s) || alts.iter().any(|a| rhs_mentions_scoped(&a.rhs, scoped)),
        Expr::LamCase(alts, _) => alts.iter().any(|a| rhs_mentions_scoped(&a.rhs, scoped)),
        Expr::Do(ss, _) | Expr::QDo(_, ss, _) => ss.iter().any(stmt),
        Expr::Tuple(xs, _) => xs.iter().flatten().any(ex),
        Expr::List(xs, _) => xs.iter().any(ex),
        Expr::LeftSection(x, _, _) | Expr::RightSection(_, x, _) => ex(x),
        Expr::RecCon { fields, .. } => fields.iter().any(|(_, v)| v.as_ref().is_some_and(ex)),
        Expr::RecUpd(x, fields, _) => ex(x) || fields.iter().any(|(_, v)| v.as_ref().is_some_and(ex)),
        _ => false,
    }
}

fn decl_mentions_type_var(d: &Decl, scoped: &[String]) -> bool {
    match d {
        Decl::Fun { clauses, .. } => clauses.iter().any(|c| rhs_mentions_scoped(&c.rhs, scoped)),
        Decl::PatBind { rhs, .. } => rhs_mentions_scoped(rhs, scoped),
        Decl::MultBind { mult, decl, .. } => {
            ty_has_var_scoped(mult, scoped, &mut Vec::new()) || decl_mentions_type_var(decl, scoped)
        }
        _ => false,
    }
}

/// Whether a right-hand side mentions a scoped type variable (see `mentions_type_var`).
pub(super) fn rhs_mentions_scoped(r: &Rhs, scoped: &[String]) -> bool {
    let body = match &r.body {
        Body::Plain(e) => mentions_type_var(e, scoped),
        Body::Guarded(gs) => gs.iter().any(|(conds, e)| {
            conds.iter().any(|s| match s {
                Stmt::Bind { expr, .. } | Stmt::Expr { expr, .. } => mentions_type_var(expr, scoped),
                Stmt::Let { decls, .. } => decls.iter().any(|d| decl_mentions_type_var(d, scoped)),
            }) || mentions_type_var(e, scoped)
        }),
    };
    body || r.wheres.iter().any(|d| decl_mentions_type_var(d, scoped))
}

/// A function's clauses as one lambda: `\x1 .. xn -> case (x1, .., xn) of` the clauses (one
/// argument: no tuple).
fn clauses_lambda(clauses: &[Clause], loc: Loc) -> Expr {
    let n = clauses[0].pats.len();
    let names: Vec<String> = (0..n).map(|i| format!("$dfx%{i}")).collect();
    let scrut = if n == 1 {
        var(&names[0], loc)
    } else {
        Expr::Tuple(names.iter().map(|v| Some(var(v, loc))).collect(), loc)
    };
    let alts = clauses
        .iter()
        .map(|c| AstAlt {
            pat: if n == 1 { c.pats[0].clone() } else { Pat::Tuple(c.pats.clone(), c.loc) },
            rhs: c.rhs.clone(),
            loc: c.loc,
        })
        .collect();
    Expr::Lam(names.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), Box::new(Expr::Case(Box::new(scrut), alts, loc)), loc)
}

fn pat_is_simple_defer(p: &Pat) -> bool {
    match p {
        Pat::Var(..) | Pat::Wild(..) => true,
        Pat::Tuple(ps, _) => ps.iter().all(pat_is_simple_defer),
        Pat::Lazy(q, ..) | Pat::Bang(q, ..) | Pat::As(_, q, ..) | Pat::Sig(q, ..) | Pat::PatSyn(_, q, ..) => pat_is_simple_defer(q),
        Pat::Con(q, ps, _) if q.name == "()" && ps.is_empty() => true,
        _ => false,
    }
}

fn expr_has_branch(e: &Expr) -> bool {
    match e {
        Expr::Case(..) | Expr::LamCase(..) | Expr::If(..) | Expr::MultiIf(..) | Expr::Do(..) | Expr::QDo(..) => true,
        Expr::App(f, x) => expr_has_branch(f) || expr_has_branch(x),
        Expr::OpChain(items, _) => items
            .iter()
            .any(|i| matches!(i, crate::syntax::ast::OpItem::Operand(x) if expr_has_branch(x))),
        Expr::Lam(pats, b, _) => !pats.iter().all(pat_is_simple_defer) || expr_has_branch(b),
        Expr::Let(ds, b, _) => {
            ds.iter().any(|d| match d {
                Decl::Fun { clauses, .. } => clauses_need_deferral(clauses),
                Decl::PatBind { rhs, .. } => match &rhs.body {
                    Body::Plain(e) => expr_has_branch(e),
                    Body::Guarded(_) => true,
                },
                _ => false,
            }) || expr_has_branch(b)
        }
        Expr::TyApp(f, _, _) | Expr::Sig(f, _, _) => expr_has_branch(f),
        Expr::Tuple(xs, _) => xs.iter().flatten().any(expr_has_branch),
        Expr::List(xs, _) => xs.iter().any(expr_has_branch),
        Expr::LeftSection(x, _, _) | Expr::RightSection(_, x, _) => expr_has_branch(x),
        Expr::RecCon { fields, .. } => fields.iter().any(|(_, v)| v.as_ref().is_some_and(expr_has_branch)),
        Expr::RecUpd(x, fields, _) => expr_has_branch(x) || fields.iter().any(|(_, v)| v.as_ref().is_some_and(expr_has_branch)),
        _ => false,
    }
}

/// Whether a local function's clauses contain branching or constructor/GADT patterns that may
/// benefit from deferring until an outer expected type is known.
fn clauses_need_deferral(clauses: &[Clause]) -> bool {
    if clauses.len() > 1 {
        return true;
    }
    clauses.iter().any(|c| {
        !c.pats.iter().all(pat_is_simple_defer)
            || !c.rhs.wheres.is_empty()
            || match &c.rhs.body {
                Body::Plain(e) => expr_has_branch(e),
                Body::Guarded(_) => true,
            }
    })
}

/// Saved state for temporary skolemization of unbound GADT-refined scrutinee metas while
/// checking a single GADT-refining alternative or function clause.
pub(super) struct GadtTempSkolScope {
    temp_skols: Vec<(u32, u32)>,
    subst_before: usize,
    wanted_before: usize,
    deferred_before: usize,
    coercions_before: usize,
    subst_log_before: usize,
}

struct ConGadtInfo<'a> {
    field_tys: Vec<&'a Ty>,
    res_head: &'a Ty,
    res_args: Vec<&'a Ty>,
    refined: Vec<usize>,
    fields: &'a [String],
}

fn subst_gens_map(t: &Ty, map: &HashMap<u32, Ty>) -> Ty {
    match t {
        Ty::Gen(g) => map.get(g).cloned().unwrap_or_else(|| t.clone()),
        Ty::App(f, a) => Ty::app(subst_gens_map(f, map), subst_gens_map(a, map)),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| subst_gens_map(a, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(subst_gens_map(b, map)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids.clone(),
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| subst_gens_map(a, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(subst_gens_map(b, map)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, std::rc::Rc::new(subst_gens_map(b, map))),
        _ => t.clone(),
    }
}

fn unskolemize_ty(t: &Ty, map: &[(u32, u32)]) -> Ty {
    match t {
        Ty::Skol(id, _) => map
            .iter()
            .find(|&&(_, sk)| sk == *id)
            .map(|&(m, _)| Ty::Meta(m))
            .unwrap_or_else(|| t.clone()),
        Ty::App(f, a) => Ty::app(unskolemize_ty(f, map), unskolemize_ty(a, map)),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| unskolemize_ty(a, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(unskolemize_ty(b, map)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids.clone(),
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| unskolemize_ty(a, map)).collect(),
                })
                .collect(),
            std::rc::Rc::new(unskolemize_ty(b, map)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, std::rc::Rc::new(unskolemize_ty(b, map))),
        _ => t.clone(),
    }
}

/// A binding deferred until its use has given its type (see `infer_local_deferring`).
pub enum Deferred {
    /// A variable and the type its uses gave it.
    Var(String, Expr, Ty),
    /// A multi-clause local function checked as a lambda over its clauses.
    Fun { name: String, expr: Expr, clauses: Vec<Clause>, ty: Ty, loc: Loc },
    /// A pattern binding, with its variables' types.
    Pat { pat: Pat, rhs: Rhs, vars: Vec<(String, Ty)>, loc: Loc },
}

/// A pattern of variables, tuples and laziness only (a banged binding is forced before the body,
/// so it is not deferred).
fn simple_pattern(p: &Pat) -> bool {
    match p {
        Pat::Var(..) | Pat::Wild(..) => true,
        Pat::Tuple(ps, _) => ps.iter().all(simple_pattern),
        Pat::Lazy(q, ..) => simple_pattern(q),
        _ => false,
    }
}

/// ApplicativeDo for a block of independent statements ending in `pure e` or `return e` (with
/// or without `$`): `(\p1 .. pn -> e) <$> e1 <*> .. <*> en`, which needs only Applicative (one
/// statement: only Functor). Other blocks are desugared with `>>=` as usual.
fn applicative_do(stmts: &[Stmt], loc: Loc) -> Option<Expr> {
    let (last, init) = stmts.split_last()?;
    let Stmt::Expr { expr: last, .. } = last else { return None };
    let body = returned(last)?;
    if init.is_empty() {
        return None;
    }
    let mut pats = Vec::new();
    let mut actions = Vec::new();
    let mut bound: Vec<String> = Vec::new();
    // `let`s that use no bound variable go around the whole expression.
    let mut lets: Vec<Vec<Decl>> = Vec::new();
    for st in init {
        let (pat, action) = match st {
            Stmt::Bind { pat, expr, .. } => (pat.clone(), expr.clone()),
            Stmt::Expr { expr, loc } => (Pat::Wild(*loc), expr.clone()),
            Stmt::Let { decls, .. } => {
                let used = super::bind::decls_referenced_names(decls);
                if bound.iter().any(|b| used.contains(b)) {
                    return None;
                }
                lets.push(decls.clone());
                continue;
            }
        };
        // A refutable pattern would need MonadFail; a later action using a bound variable, Monad.
        if !irrefutable_simple(&pat) {
            return None;
        }
        let used = super::bind::referenced_names(&action);
        if bound.iter().any(|b| used.contains(b)) {
            return None;
        }
        bound.extend(crate::rename::pat_vars(&pat).into_iter().map(|(v, _)| v));
        pats.push(pat);
        actions.push(action);
    }
    let global = |n: &str| Expr::Var(QName { qual: Some("GHC.Internal.Base".into()), name: n.into() }, loc);
    let f = Expr::Lam(pats, Box::new(body), loc);
    let first = actions.first()?.clone();
    let mut acc = app(app(global("fmap"), f), first);
    for a in &actions[1..] {
        acc = app(app(global("<*>"), acc), a.clone());
    }
    for decls in lets.into_iter().rev() {
        acc = Expr::Let(decls, Box::new(acc), loc);
    }
    Some(acc)
}

/// The `e` of `pure e`, `return e`, `pure $ e` or `return $ e`.
fn returned(e: &Expr) -> Option<Expr> {
    // The base library's `pure` and `return` (and `$`), not a module's own.
    let base = |q: &QName| q.qual.as_deref().is_some_and(|m| m.starts_with("GHC.Internal.") || m == "GHC.Base");
    let is_ret = |f: &Expr| matches!(f, Expr::Var(q, _) if (q.name == "pure" || q.name == "return") && base(q));
    match e {
        Expr::App(f, x) if is_ret(f) => Some((**x).clone()),
        // `pure $ e`, its operator resolved.
        Expr::App(f, x) if matches!(f.as_ref(), Expr::App(d, r) if matches!(d.as_ref(), Expr::Var(q, _) if q.name == "$" && base(q)) && is_ret(r)) => {
            Some((**x).clone())
        }
        Expr::OpChain(items, _) => match items.as_slice() {
            [crate::syntax::ast::OpItem::Operand(f), crate::syntax::ast::OpItem::Op(op, _), crate::syntax::ast::OpItem::Operand(x)]
                if is_ret(f) && op.name == "$" =>
            {
                Some(x.clone())
            }
            _ => None,
        },
        _ => None,
    }
}

/// A pattern ApplicativeDo takes: a variable, a wildcard or a lazy pattern. A strict pattern
/// (a tuple) is matched with `>>=`, as in GHC, which would otherwise make the program lazier.
fn irrefutable_simple(p: &Pat) -> bool {
    matches!(p, Pat::Var(..) | Pat::Wild(..) | Pat::Lazy(..))
}

/// Wraps pattern-scoped evidence bindings (e.g. from an existential constructor's dictionaries)
/// around every `Core` expression embedded in nested literal tests or view patterns.
fn wrap_cpat_binds(pat: &mut CPat, binds: &[(String, Core)]) {
    match pat {
        CPat::Test(e) => {
            let inner = std::mem::replace(e, Core::Var(String::new()));
            *e = wrap_let(binds.to_vec(), inner);
        }
        CPat::View(e, inner) => {
            let view = std::mem::replace(e, Core::Var(String::new()));
            *e = wrap_let(binds.to_vec(), view);
            wrap_cpat_binds(inner, binds);
        }
        CPat::As(_, p) | CPat::Bang(p) | CPat::Lazy(p) => wrap_cpat_binds(p, binds),
        CPat::Con(_, ps) | CPat::Ordered(_, ps, _) | CPat::Or(ps) => {
            for p in ps {
                wrap_cpat_binds(p, binds);
            }
        }
        CPat::Wild | CPat::Var(_) | CPat::Lit(_) => {}
    }
}

/// Wraps around each expression embedded in a pattern (view functions, literal tests) the
/// evidence bindings it refers to, directly or through other bindings. An alternative's
/// constraints are solved at its end, with the givens of all its patterns; a view instantiating a
/// constrained argument (`run Ctx{..} (Flight f)`, `Flight` at `forall b. Monoid b => ..`) may
/// need a dictionary that only an earlier pattern's given provides, bound there rather than in
/// the body only.
pub(super) fn wrap_cpat_needed_binds(pat: &mut CPat, binds: &[(String, Core)]) {
    let wrap = |e: &mut Core| {
        let needed = needed_binds(e, binds);
        if !needed.is_empty() {
            let inner = std::mem::replace(e, Core::Var(String::new()));
            *e = wrap_let(needed, inner);
        }
    };
    match pat {
        CPat::Test(e) => wrap(e),
        CPat::View(e, inner) => {
            wrap(e);
            wrap_cpat_needed_binds(inner, binds);
        }
        CPat::As(_, p) | CPat::Bang(p) | CPat::Lazy(p) => wrap_cpat_needed_binds(p, binds),
        CPat::Con(_, ps) | CPat::Ordered(_, ps, _) | CPat::Or(ps) => {
            for p in ps {
                wrap_cpat_needed_binds(p, binds);
            }
        }
        CPat::Wild | CPat::Var(_) | CPat::Lit(_) => {}
    }
}

/// The bindings of `binds` that `e` refers to, transitively, in their original order.
fn needed_binds(e: &Core, binds: &[(String, Core)]) -> Vec<(String, Core)> {
    fn names<'a>(c: &'a Core, out: &mut Vec<&'a str>) {
        match c {
            Core::Var(v) => out.push(v),
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                names(f, out);
                names(a, out);
            }
            Core::Lam(_, b) => names(b, out),
            Core::Let(bs, b) => {
                for (_, r) in bs {
                    names(r, out);
                }
                names(b, out);
            }
            Core::Case(s, _, alts) => {
                names(s, out);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => names(b, out),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    names(a, out);
                }
            }
        }
    }
    let mut keep = vec![false; binds.len()];
    let mut todo: Vec<&str> = Vec::new();
    names(e, &mut todo);
    while let Some(v) = todo.pop() {
        if let Some(i) = binds.iter().position(|(n, _)| n == v) {
            if !keep[i] {
                keep[i] = true;
                names(&binds[i].1, &mut todo);
            }
        }
    }
    binds.iter().zip(keep).filter(|(_, k)| *k).map(|(b, _)| b.clone()).collect()
}
