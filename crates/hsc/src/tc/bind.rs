//! Binding groups: dependency analysis, generalisation, and checking against signatures.

use std::collections::{HashMap, HashSet};

use super::expr::{qkey, wrap_let, STRICT_BIND};
use super::types::{subst_gen, Pred, Scheme, Ty};
use super::{Checker, Given, TcError, Wanted, WantedOrigin, TR};
use crate::core::matcher::{compile_body, compile_rows, CBody, Row};
use crate::core::Core;
use crate::syntax::ast::{Alt, Body, Clause, Decl, Expr, Loc, Pat, Rhs, Stmt, Type};

enum Kind<'d> {
    Fun(&'d [Clause]),
    Pat { pat: Pat, rhs: Rhs },
}

struct Item<'d> {
    /// Binder keys defined by this item.
    keys: Vec<String>,
    /// The occurrence name, for messages.
    occ: String,
    kind: Kind<'d>,
    loc: Loc,
    /// Whether the item has a type signature.
    signed: bool,
    /// A partial type signature (containing `_` or unbound `_name` wildcards) checked during inference.
    partial_sig: Option<(Type, Loc)>,
    /// Explicit multiplicity annotation from `let %m ...`, if any.
    mult: Option<Ty>,
}

/// Only the outer syntactically visible `forall` binds variables in the body.
pub(super) fn explicit_binders(ty: &Type) -> usize {
    match ty {
        Type::Forall { binders, parenthesized: false, visible: false, .. } => binders.len(),
        _ => 0,
    }
}

impl Checker {
    /// Elaborates a binding group. For top-level groups, names are qualified with the
    /// module, and the returned bindings are global.
    pub fn infer_binds(&mut self, decls: &[Decl], top: bool) -> TR<Vec<(String, Core)>> {
        Ok(self.infer_binds_usage(decls, top)?.0)
    }

    /// Elaborates a binding group, also returning per-group `LocalGroupUsage` entries
    /// when checking local bindings under active linear usage tracking or `%m` bindings.
    pub fn infer_binds_usage(
        &mut self,
        decls: &[Decl],
        top: bool,
    ) -> TR<(Vec<(String, Core)>, Vec<super::usage::LocalGroupUsage>)> {
        let module = self.module.clone();
        let key_of = |name: &str| {
            if top {
                format!("{module}.{name}")
            } else {
                name.to_string()
            }
        };

        let recover = top && !self.speculative;

        // Signatures, by occurrence name.
        let mut sigs: HashMap<String, Scheme> = HashMap::new();
        let mut partial_sigs: HashMap<String, (Type, Loc)> = HashMap::new();
        let mut sig_types: HashMap<String, crate::syntax::ast::Type> = HashMap::new();
        let mut bad_sigs: HashSet<String> = HashSet::new();
        if recover && !self.bad_sig_names.is_empty() {
            for n in self.bad_sig_names.iter().cloned().collect::<Vec<_>>() {
                let key = key_of(&n);
                self.vars.insert(key.clone(), Scheme::error());
                self.poisoned_vars.insert(key);
                bad_sigs.insert(n);
            }
        }
        for d in decls {
            if let Decl::Sig { names, ty, .. } = d {
                for n in names {
                    sig_types.insert(n.clone(), ty.clone());
                }
            }
        }
        for d in decls {
            if let Decl::Sig { names, ty, loc } = d {
                if recover && names.iter().all(|n| bad_sigs.contains(n)) {
                    continue;
                }
                self.loc = *loc;
                if ty.first_wildcard(self.named_wildcards).is_some() {
                    if let Err(err) = self.check_signature_scope(ty, &[]) {
                        if recover {
                            self.record_error(err);
                            for n in names {
                                let key = key_of(n);
                                self.vars.insert(key.clone(), Scheme::error());
                                self.poisoned_vars.insert(key);
                                bad_sigs.insert(n.clone());
                            }
                            continue;
                        } else {
                            return Err(err);
                        }
                    }
                    for n in names {
                        if !bad_sigs.contains(n) {
                            partial_sigs.insert(n.clone(), (ty.clone(), *loc));
                        }
                    }
                    continue;
                }
                let scheme = if recover {
                    match self.sig_scheme(ty, &[]) {
                        Ok(s) => s,
                        Err(err) => {
                            self.record_error(err);
                            for n in names {
                                let key = key_of(n);
                                self.vars.insert(key.clone(), Scheme::error());
                                self.poisoned_vars.insert(key);
                                bad_sigs.insert(n.clone());
                            }
                            continue;
                        }
                    }
                } else {
                    self.sig_scheme(ty, &[])?
                };
                if !self.allow_ambiguous_types
                    && self.user_module
                    && !self.boot
                    && names.iter().all(|n| !n.starts_with('$') && !n.starts_with('_'))
                    && !type_has_wildcard(ty)
                {
                    if let Err(err) = self.check_signature_ambiguity(&scheme, ty, *loc) {
                        if recover {
                            self.record_error(err);
                            for n in names {
                                let key = key_of(n);
                                self.vars.insert(key.clone(), Scheme::error());
                                self.poisoned_vars.insert(key);
                                bad_sigs.insert(n.clone());
                            }
                            continue;
                        } else {
                            return Err(err);
                        }
                    }
                }
                let mut kvs = Vec::new();
                kind_vars_of(ty, false, &mut kvs);
                let mut vks = Vec::new();
                sig_var_kinds_of(ty, &mut vks);
                // A local binding with a closed signature (one not mentioning an enclosing scoped
                // type variable) is closed (MonoLocalBinds).
                if !top && !mentions_skolem(&scheme.ty) && !scheme.preds.iter().any(|p| p.args.iter().any(mentions_skolem)) {
                    self.closed_locals.extend(names.iter().cloned());
                }
                for n in names {
                    if bad_sigs.contains(n) {
                        continue;
                    }
                    let key = if top { format!("{module}.{n}") } else { n.clone() };
                    self.sig_kind_vars.insert(key.clone(), kvs.clone());
                    if !vks.is_empty() {
                        self.sig_var_kinds.insert(key, vks.clone());
                    }
                    sigs.insert(n.clone(), scheme.clone());
                }
            }
        }

        let mut items: Vec<Item> = Vec::new();
        for d in decls {
            let (inner, mult_opt) = match d {
                Decl::MultBind { mult, decl, loc } => {
                    self.loc = *loc;
                    let mty = self.visible_type_argument(mult)?;
                    self.check_mult_kind(mult, *loc)?;
                    (decl.as_ref(), Some(mty))
                }
                other => (other, None),
            };
            match inner {
                Decl::Fun { name, clauses, loc } => {
                    if recover && bad_sigs.contains(name) {
                        continue;
                    }
                    items.push(Item {
                        keys: vec![key_of(name)],
                        occ: name.clone(),
                        kind: Kind::Fun(clauses),
                        loc: *loc,
                        signed: sigs.contains_key(name),
                        partial_sig: partial_sigs.get(name).cloned(),
                        mult: mult_opt,
                    });
                }
                Decl::PatBind { pat, rhs, loc } => {
                    if recover && !bad_sigs.is_empty() {
                        let raw_vars = crate::rename::pat_vars(pat);
                        if raw_vars.iter().any(|(v, _)| bad_sigs.contains(v)) {
                            for (v, _) in raw_vars {
                                let key = key_of(&v);
                                self.vars.insert(key.clone(), Scheme::error());
                                self.poisoned_vars.insert(key);
                            }
                            continue;
                        }
                    }
                    // A variable of the pattern with a monomorphic signature (`w :: Word; !w = e`)
                    // gets its type there.
                    let pat = annotate_pat(pat, &|v: &str| {
                        sigs.get(v).filter(|sc| sc.nvars == 0).and_then(|_| sig_types.get(v).cloned())
                    });
                    let pat = if top { qualify_pat(&pat, &module) } else { pat };
                    let mut keys = Vec::new();
                    crate::rename::pat_vars(&pat)
                        .into_iter()
                        .for_each(|(v, _)| keys.push(v));
                    items.push(Item {
                        keys,
                        occ: String::new(),
                        kind: Kind::Pat {
                            pat,
                            rhs: rhs.clone(),
                        },
                        loc: *loc,
                        signed: false,
                        partial_sig: None,
                        mult: mult_opt,
                    });
                }
                _ => {}
            }
        }

        let has_linear_mult_bind = !top
            && items
                .iter()
                .any(|it| it.mult.as_ref().is_some_and(|m| !self.is_mult_many_pruned(m)));
        let track_local = !top && (self.usage_depth > 0 || has_linear_mult_bind);

        // Signed functions are in scope at their declared type before any inference.
        for it in &items {
            if it.signed {
                let scheme = sigs[&it.occ].clone();
                self.vars.insert(it.keys[0].clone(), scheme);
            }
        }

        let all_binders: HashSet<&str> = if track_local {
            items
                .iter()
                .flat_map(|it| it.keys.iter().map(String::as_str))
                .collect()
        } else {
            HashSet::new()
        };

        // Dependency graph among the unsigned items.
        let unsigned: Vec<usize> = (0..items.len()).filter(|&i| !items[i].signed).collect();
        let mut owner: HashMap<String, usize> = HashMap::new();
        for (pos, &i) in unsigned.iter().enumerate() {
            for k in &items[i].keys {
                owner.insert(k.clone(), pos);
            }
        }
        let mut edges: Vec<Vec<usize>> = vec![Vec::new(); unsigned.len()];
        let mut unsigned_refs: Vec<Vec<String>> = if track_local {
            vec![Vec::new(); unsigned.len()]
        } else {
            Vec::new()
        };
        for (pos, &i) in unsigned.iter().enumerate() {
            let mut refs = HashSet::new();
            match &items[i].kind {
                Kind::Fun(clauses) => clauses.iter().for_each(|c| collect_clause(c, &mut refs)),
                Kind::Pat { pat, rhs } => {
                    collect_pat(pat, &mut refs);
                    collect_rhs(rhs, &mut refs);
                }
            }
            for r in refs {
                if let Some(&target) = owner.get(&r) {
                    if !edges[pos].contains(&target) {
                        edges[pos].push(target);
                    }
                }
                if track_local && all_binders.contains(r.as_str()) {
                    unsigned_refs[pos].push(r);
                }
            }
        }

        let mut out = Vec::new();
        let mut local_usages = Vec::new();
        for scc in tarjan(unsigned.len(), &edges) {
            let syntactically_rec = scc.len() > 1 || edges[scc[0]].contains(&scc[0]);
            let group: Vec<&Item> = scc.iter().map(|&p| &items[unsigned[p]]).collect();
            // Compiler-generated Template Haskell metadata tables (`hsc'reifyTable`, `hsc'setup`)
            // can contain tens of thousands of plain String/list literals; disabling overloaded
            // literals avoids generating tens of thousands of redundant IsString/IsList constraints.
            let synthetic_th = group.len() == 1 && matches!(group[0].occ.as_str(), "hsc'reifyTable" | "hsc'setup");
            let saved = (self.overloaded_strings, self.overloaded_lists, self.suppress_pat_warnings);
            if synthetic_th {
                self.overloaded_strings = false;
                self.overloaded_lists = false;
                self.suppress_pat_warnings = true;
            }
            let res = if recover {
                self.with_recovery_scope(|tc| tc.infer_scc(&group, false))
            } else {
                self.infer_scc(&group, track_local)
            };
            if synthetic_th {
                self.overloaded_strings = saved.0;
                self.overloaded_lists = saved.1;
                self.suppress_pat_warnings = saved.2;
            }
            match res {
                Ok((binds, lu)) => {
                    out.extend(binds);
                    if let Some(mut lu) = lu {
                        lu.syntactically_rec = syntactically_rec;
                        for &p in &scc {
                            for r in &unsigned_refs[p] {
                                if !lu.syntactic_refs.contains(r) {
                                    lu.syntactic_refs.push(r.clone());
                                }
                            }
                        }
                        local_usages.push(lu);
                    }
                }
                Err(err) if recover => {
                    self.record_error(err);
                    // Poison every binder in the failed unsigned group with `forall a. a` so
                    // downstream bindings using them do not suffer cascading type errors.
                    for it in &group {
                        for k in &it.keys {
                            self.vars.insert(k.clone(), Scheme::error());
                            self.poisoned_vars.insert(k.clone());
                        }
                    }
                }
                Err(err) => return Err(err),
            }
        }
        for it in &items {
            if let (true, Kind::Fun(clauses)) = (it.signed, &it.kind) {
                let scheme = sigs[&it.occ].clone();
                let scoped_binders = explicit_binders(&sig_types[&it.occ]);
                let res = if recover {
                    self.with_recovery_scope(|tc| {
                        tc.check_signed(&it.keys[0], clauses, &scheme, it.loc, scoped_binders)
                            .map(|b| (b, super::usage::UsageEnv::empty()))
                    })
                } else if track_local {
                    self.with_tracking_usage(true, |tc| {
                        tc.check_signed(&it.keys[0], clauses, &scheme, it.loc, scoped_binders)
                    })
                } else {
                    self.check_signed(&it.keys[0], clauses, &scheme, it.loc, scoped_binders)
                        .map(|b| (b, super::usage::UsageEnv::empty()))
                };
                match res {
                    Ok((binds, rhs_usage)) => {
                        out.extend(binds);
                        if track_local {
                            let mut refs = HashSet::new();
                            clauses.iter().for_each(|c| collect_clause(c, &mut refs));
                            let syntactically_rec = it.keys.iter().any(|k| refs.contains(k));
                            let syntactic_refs: Vec<String> = refs
                                .into_iter()
                                .filter(|r| all_binders.contains(r.as_str()))
                                .collect();
                            let binder_mults = it
                                .mult
                                .as_ref()
                                .map(|m| it.keys.iter().map(|k| (k.clone(), m.clone(), it.loc)).collect())
                                .unwrap_or_default();
                            local_usages.push(super::usage::LocalGroupUsage {
                                binders: it.keys.clone(),
                                mult: it.mult.clone(),
                                binder_mults,
                                pat_tree: None,
                                lazy_pat: false,
                                syntactically_rec,
                                syntactic_refs,
                                rhs_usage,
                                loc: it.loc,
                            });
                        }
                    }
                    Err(err) if recover => {
                        // Declared Scheme already remains in `self.vars`; just record the error.
                        self.record_error(err);
                    }
                    Err(err) => return Err(err),
                }
            }
        }
        Ok((out, local_usages))
    }

    /// Infers a strongly connected group of unsigned bindings, and generalises it.
    fn infer_scc(
        &mut self,
        items: &[&Item],
        track_local: bool,
    ) -> TR<(Vec<(String, Core)>, Option<super::usage::LocalGroupUsage>)> {
        let mult_mark = self.mult_metas.len();
        // MonoLocalBinds: a local group that is not closed (it mentions a variable of the
        // enclosing scope, or a scoped type variable) is not generalised; its constraints are the
        // enclosing binding's (ghc-lib-parser's `addUnpackedness`, whose `noAnn` only the
        // enclosing body determines).
        let not_closed = self.mono_local_binds && items.iter().all(|it| it.keys.iter().all(|k| !k.contains('.') || k.contains('%'))) && {
            let own: Vec<&String> = items.iter().flat_map(|it| it.keys.iter()).collect();
            let scoped = self.scoped_names();
            items.iter().any(|it| {
                let mut names = HashSet::new();
                let mut tyvar = false;
                match &it.kind {
                    Kind::Fun(clauses) => {
                        for c in clauses.iter() {
                            collect_clause(c, &mut names);
                            tyvar |= super::expr::rhs_mentions_scoped(&c.rhs, &scoped);
                        }
                    }
                    Kind::Pat { rhs, .. } => {
                        collect_rhs(rhs, &mut names);
                        tyvar |= super::expr::rhs_mentions_scoped(rhs, &scoped);
                    }
                }
                tyvar || names.iter().any(|n| !own.contains(&n) && self.open_local(n))
            })
        };
        if self.mono_local_binds && !not_closed {
            for it in items {
                self.closed_locals.extend(it.keys.iter().cloned());
            }
        }
        let outer_level = self.level;
        self.level += 1;
        let outer_wanted = std::mem::take(&mut self.wanted);
        let outer_deferred = std::mem::take(&mut self.deferred_eqs);
        let givens_mark = self.givens.len();
        let saved_skol_binds = self.metas.skol_binds.clone();

        let mut mono: Vec<(String, Ty)> = Vec::new();
        for it in items {
            for k in &it.keys {
                let t = self.meta();
                self.vars.insert(k.clone(), Scheme::mono(t.clone()));
                mono.push((k.clone(), t));
            }
        }
        let mono_of = |k: &str| mono.iter().find(|(n, _)| n == k).expect("binder").1.clone();

        let mut qskols: Vec<(u32, String)> = Vec::new();
        let mut partial_givens: Vec<(Pred, String)> = Vec::new();
        let mut partial_scoped_map: HashMap<String, Vec<(String, Ty)>> = HashMap::new();
        let mut has_partial = false;
        let mut has_partial_extra = false;
        let mut has_partial_no_extra = false;

        for it in items {
            if let Some((psig_ty, psig_loc)) = &it.partial_sig {
                has_partial = true;
                let inst = match self.instantiate_partial_sig(psig_ty, *psig_loc) {
                    Ok(v) => v,
                    Err(e) => {
                        self.givens.truncate(givens_mark);
                        self.metas.skol_binds = saved_skol_binds;
                        self.wanted = outer_wanted;
                        self.deferred_eqs = outer_deferred;
                        self.level = outer_level;
                        return Err(e);
                    }
                };
                if inst.extra_constraints {
                    has_partial_extra = true;
                } else {
                    has_partial_no_extra = true;
                }
                qskols.extend(inst.skols);
                for p in inst.preds {
                    let dg = self.fresh_name("dg");
                    self.add_given(Given {
                        pred: p.clone(),
                        ev: Core::Var(dg.clone()),
                    });
                    partial_givens.push((p, dg));
                }
                self.loc = *psig_loc;
                if let Err(e) = self.unify_at(&mono_of(&it.keys[0]), &inst.ty) {
                    self.givens.truncate(givens_mark);
                    self.metas.skol_binds = saved_skol_binds;
                    self.wanted = outer_wanted;
                    self.deferred_eqs = outer_deferred;
                    self.level = outer_level;
                    return Err(e);
                }
                if !inst.scoped.is_empty() {
                    partial_scoped_map.insert(it.keys[0].clone(), inst.scoped);
                }
            }
        }

        let mut single_pat_tree: Option<super::usage::PatUsageTree> = None;
        let mut single_lazy_pat = false;
        let unsigned_mark = self.unsigned_bind_tys.len();
        if !not_closed {
            for (_, t) in &mono {
                self.unsigned_bind_tys.push(t.clone());
            }
        }
        let body_res = self.with_tracking_usage(track_local, |tc| {
            let mut cores: Vec<(String, Core)> = Vec::new();
            for it in items {
                tc.loc = it.loc;
                match &it.kind {
                    Kind::Fun(clauses) => {
                        let key = it.keys[0].clone();
                        let ty = mono_of(&key);
                        let scope_mark = tc.scoped.len();
                        if let Some(extra) = partial_scoped_map.get(&key) {
                            tc.scoped.extend(extra.iter().cloned());
                        }
                        let core = tc.fun_clauses(clauses, &ty, &it.occ);
                        tc.scoped.truncate(scope_mark);
                        let core = core?;
                        if outer_level > 0 && clauses.iter().all(|c| c.pats.is_empty()) {
                            tc.check_fixed_runtime_rep_binder(&ty, it.loc)?;
                        }
                        cores.push((key, core));
                    }
                    Kind::Pat { pat, rhs } => {
                        let t = tc.meta();
                        let body = tc.rhs_body(rhs, &t)?;
                        let is_strict = matches!(pat, Pat::Bang(..));
                        let (cpat, pat_tree) = if track_local && is_strict && items.len() == 1 {
                            tc.check_pat_usage(pat, &t, true)?
                        } else {
                            (tc.check_pat(pat, &t)?, None)
                        };
                        if track_local && items.len() == 1 {
                            if is_strict {
                                single_pat_tree = pat_tree;
                            } else if !matches!(pat, Pat::Var(..)) {
                                single_lazy_pat = true;
                            }
                        }
                        for k in &it.keys {
                            let bound = tc.vars[k].ty.clone();
                            tc.unify_at(&bound, &mono_of(k))?;
                        }
                        tc.check_pat_bind(pat, rhs, &t, it.loc);
                        let s = tc.fresh_name("pb");
                        let mut fresh = |b: &str| tc.fresh_name(b);
                        let rhs_core = compile_body(&body, Core::Fail("Non-exhaustive guards in pattern binding".into()), &mut fresh);
                        cores.push((s.clone(), rhs_core));
                        // A banged pattern binding is evaluated before the body: its alias is forced
                        // by `wrap_let`, which is what makes `let !(# s, () #) = io s0` run its effect.
                        if is_strict {
                            cores.push((format!("{STRICT_BIND}{s}"), Core::Var(s.clone())));
                        }
                        for k in &it.keys {
                            let extract = compile_rows(
                                std::slice::from_ref(&s),
                                &[Row {
                                    pats: vec![cpat.clone()],
                                    body: CBody::Expr(Core::Var(k.clone())),
                                }],
                                Core::Fail("Irrefutable pattern failed".into()),
                                &mut fresh,
                            );
                            cores.push((k.clone(), extract));
                        }
                    }
                }
            }
            Ok(cores)
        });
        self.unsigned_bind_tys.truncate(unsigned_mark);
        let (cores, rhs_usage) = match body_res {
            Ok(v) => v,
            Err(e) => {
                self.givens.truncate(givens_mark);
                self.metas.skol_binds = saved_skol_binds;
                self.wanted = outer_wanted;
                self.deferred_eqs = outer_deferred;
                self.level = outer_level;
                return Err(e);
            }
        };
        let local_usage = if track_local {
            let mut binder_mults = Vec::new();
            for it in items {
                if let Some(m) = &it.mult {
                    for k in &it.keys {
                        binder_mults.push((k.clone(), m.clone(), it.loc));
                    }
                }
            }
            Some(super::usage::LocalGroupUsage {
                binders: items.iter().flat_map(|it| it.keys.iter().cloned()).collect(),
                mult: items.iter().find_map(|it| it.mult.clone()),
                binder_mults,
                pat_tree: single_pat_tree,
                lazy_pat: single_lazy_pat,
                syntactically_rec: items.len() > 1,
                syntactic_refs: Vec::new(),
                rhs_usage,
                loc: items.first().map_or(self.loc, |it| it.loc),
            })
        } else {
            None
        };

        let wanteds = std::mem::replace(&mut self.wanted, outer_wanted);

        // Solved at the group's own level: types the solver makes (a functional dependency's
        // improvement) belong to the group and can be generalised (Cabal's `tmpDir = targetDir
        // </> makeRelativePathEx ..`).
        let solved = if has_partial_extra && !qskols.is_empty() {
            self.solve_allowing_unsolved(wanteds)
        } else {
            self.solve(wanteds)
        };
        self.level = outer_level;
        let (mut ev_binds, residual) = match solved {
            Ok(v) => v,
            Err(e) => {
                self.givens.truncate(givens_mark);
                self.metas.skol_binds = saved_skol_binds;
                self.deferred_eqs = outer_deferred;
                return Err(e);
            }
        };
        // Implications still waiting for the types of this group's own variables give their
        // heads back as ordinary constraints, to be generalised (or defaulted) as before.
        let (released, mut residual) = self.release_waiting(residual, Some(outer_level));
        ev_binds.extend(released);
        if let Err(e) = self.retry_deferred() {
            self.givens.truncate(givens_mark);
            self.metas.skol_binds = saved_skol_binds;
            self.deferred_eqs = outer_deferred;
            return Err(e);
        }
        self.givens.truncate(givens_mark);
        if !qskols.is_empty() {
            self.metas.skol_binds = saved_skol_binds;
        }
        let inner_deferred = std::mem::replace(&mut self.deferred_eqs, outer_deferred);
        if !self.metas.poisoned_metas.is_empty() {
            residual.retain(|w| {
                if self.pred_mentions_poisoned_meta(&w.pred) {
                    ev_binds.push((w.ev.clone(), Core::Fail("poisoned".into())));
                    false
                } else {
                    true
                }
            });
        }

        // Default unsolved multiplicity metas created by this binding group to `'Many`
        // before generalisation (GHC 9.12.2: `let f = MkT` defaults to `a -> T a`),
        // while preserving metas referenced solely in `local_usage.rhs_usage` (e.g.
        // `let y = Just x in y` or `let xs = x : xs in xs`) for the enclosing binder's
        // usage check.
        let mut preserve_mults = Vec::new();
        if let Some(lu) = &local_usage {
            lu.rhs_usage.collect_mult_metas(&self.metas, &mut preserve_mults);
            if !preserve_mults.is_empty() {
                let mut mono_metas = Vec::new();
                for (_, t) in &mono {
                    self.metas.free_metas(t, &mut mono_metas);
                }
                preserve_mults.retain(|m| !mono_metas.contains(m));
            }
        }
        self.default_mult_metas(mult_mark, Some(outer_level), &preserve_mults);

        // (With NoMonomorphismRestriction a variable binding is generalised too.)
        let restricted = not_closed
            || (!has_partial_extra
                && items.iter().any(|it| match &it.kind {
                    Kind::Pat { .. } => true,
                    Kind::Fun(clauses) => self.monomorphism_restriction && clauses.first().is_some_and(|c| c.value_arity() == 0),
                }));

        // Metas of the group's types that are local to it can be generalised.
        let mut qmetas: Vec<u32> = Vec::new();
        for (_, t) in &mono {
            let mut ms = Vec::new();
            self.metas.free_metas(t, &mut ms);
            for m in ms {
                if self.metas.levels[m as usize] > outer_level && !qmetas.contains(&m) {
                    qmetas.push(m);
                }
            }
        }

        // Local deferred type-family equalities (with no local givens) can be quantified into
        // the binding's inferred scheme (`PatchId p ~ PatchInfo => ...`) whenever generalisation
        // is allowed (`!restricted`), rather than pinning `p` monomorphic and floating `Ident p`
        // out of a rank-2 argument like darcs' `MatchFun tm`.
        let mut candidate_deferred: Vec<(Ty, Ty, super::DeferredEq)> = Vec::new();
        for eq in inner_deferred {
            let lhs = self.normalize(&self.metas.zonk(&eq.lhs));
            let rhs = self.normalize(&self.metas.zonk(&eq.rhs));
            if super::families::eq_ignoring_kind_sigs(&lhs, &rhs)
                || self.metas.has_poisoned_meta(&lhs)
                || self.metas.has_poisoned_meta(&rhs)
            {
                continue;
            }
            if !restricted && eq.givens.is_empty() {
                candidate_deferred.push((lhs, rhs, eq));
            } else {
                self.deferred_eqs.push(super::DeferredEq { lhs, rhs, loc: eq.loc, givens: eq.givens });
            }
        }

        // A group that is not closed is not generalised (MonoLocalBinds), and a variable in an
        // outer or non-quantifiable deferred equality is not either: the equality would lose it.
        {
            let mut pinned: Vec<u32> = Vec::new();
            if not_closed {
                pinned.extend(qmetas.iter().copied());
            }
            for eq in &self.deferred_eqs {
                self.metas.free_metas(&self.metas.zonk(&eq.lhs), &mut pinned);
                self.metas.free_metas(&self.metas.zonk(&eq.rhs), &mut pinned);
            }
            for m in pinned {
                if qmetas.contains(&m) {
                    self.metas.set_level(m, outer_level);
                    qmetas.retain(|x| *x != m);
                }
            }
        }

        // The generalised variables grow through the constraints (both class predicates and
        // quantifiable deferred equalities): a variable of the group only a constraint on a
        // generalised one mentions is generalised too (`e` of `MonadReader (Environment e) m`,
        // `m` being generalised), as GHC's growThetaTyVars does.
        let mut eq_metas: Vec<Vec<u32>> = Vec::new();
        if !restricted {
            let pred_metas: Vec<(Vec<u32>, bool)> = residual
                .iter()
                .map(|w| {
                    let p = self.metas_zonk_pred(&w.pred);
                    let mut ms = Vec::new();
                    for a in &p.args {
                        self.metas.free_metas(a, &mut ms);
                    }
                    let has_sk = !qskols.is_empty() && p.args.iter().any(|a| ty_mentions_skol_ids(a, &qskols));
                    (ms, has_sk)
                })
                .collect();
            let mut eq_sks: Vec<bool> = Vec::new();
            eq_metas = candidate_deferred
                .iter()
                .map(|(lhs, rhs, _)| {
                    let mut ms = Vec::new();
                    self.metas.free_metas(lhs, &mut ms);
                    self.metas.free_metas(rhs, &mut ms);
                    eq_sks.push(
                        !qskols.is_empty()
                            && (ty_mentions_skol_ids(lhs, &qskols) || ty_mentions_skol_ids(rhs, &qskols)),
                    );
                    ms
                })
                .collect();
            loop {
                let mut grew = false;
                for (ms, has_sk) in pred_metas.iter().map(|(m, s)| (m, *s)).chain(eq_metas.iter().zip(eq_sks.iter().copied())) {
                    if has_sk || ms.iter().any(|m| qmetas.contains(m)) {
                        for m in ms {
                            if self.metas.levels[*m as usize] > outer_level && !qmetas.contains(m) {
                                qmetas.push(*m);
                                grew = true;
                            }
                        }
                    }
                }
                if !grew {
                    break;
                }
            }
        }

        let mut quantified: Vec<Wanted> = Vec::new();
        let mut floated: Vec<Wanted> = Vec::new();
        for w in residual {
            let p = self.metas_zonk_pred(&w.pred);
            let mut ms = Vec::new();
            for a in &p.args {
                self.metas.free_metas(a, &mut ms);
            }
            let mentions_qskol = !qskols.is_empty() && p.args.iter().any(|a| ty_mentions_skol_ids(a, &qskols));
            if restricted && !mentions_qskol {
                if std::env::var_os("HSC_DEBUG_MR").is_some() {
                    eprintln!("monomorphism restriction keeps {} for {:?}", self.show_pred(&p), items.iter().map(|i| i.keys.clone()).collect::<Vec<_>>());
                }
                // The monomorphism restriction: constrained variables are not generalised.
                // Only lower metas created inside this group — never promote an outer-scope
                // meta upward, which would let an enclosing binding unsoundly generalise it.
                for m in &ms {
                    if self.metas.levels[*m as usize] > outer_level {
                        self.metas.set_level(*m, outer_level);
                    }
                    qmetas.retain(|x| x != m);
                }
                floated.push(w);
            } else if mentions_qskol || ms.iter().any(|m| qmetas.contains(m)) {
                if has_partial_no_extra {
                    return Err(TcError {
                        loc: w.loc,
                        msg: format!(
                            "No instance for ‘{}’\n    (add an extra-constraints wildcard ‘_ =>’ to the partial type signature to infer it)",
                            self.show_pred(&p)
                        ),
                    });
                }
                // A constraint on a generalised variable is quantified, even when it also mentions
                // variables of the enclosing scope (`MArray a e m` with `a`, `e` from outside), as
                // GHC does.
                quantified.push(w);
            } else {
                for m in &ms {
                    if self.metas.levels[*m as usize] > outer_level {
                        self.metas.set_level(*m, outer_level);
                    }
                    qmetas.retain(|x| x != m);
                }
                floated.push(w);
            }
        }
        self.wanted.extend(floated);

        let mut quantified_eqs: Vec<Pred> = Vec::new();
        for ((lhs, rhs, eq), ms) in candidate_deferred.into_iter().zip(eq_metas) {
            let mentions_qskol = !qskols.is_empty()
                && (ty_mentions_skol_ids(&lhs, &qskols) || ty_mentions_skol_ids(&rhs, &qskols));
            if mentions_qskol || ms.iter().any(|m| qmetas.contains(m)) {
                quantified_eqs.push(Pred {
                    class: super::solve::EQ_CLASS.into(),
                    args: vec![lhs, rhs],
                });
            } else {
                for m in &ms {
                    if self.metas.levels[*m as usize] > outer_level {
                        self.metas.set_level(*m, outer_level);
                    }
                    qmetas.retain(|x| x != m);
                }
                self.deferred_eqs.push(super::DeferredEq { lhs, rhs, loc: eq.loc, givens: eq.givens });
            }
        }

        // Quantified predicates become dictionary parameters (explicit partial-sig givens first).
        let mut qpreds: Vec<Pred> = Vec::new();
        let mut dparams: Vec<String> = Vec::new();
        let mut ev_map: Vec<(String, Core)> = Vec::new();
        for (p, dg) in partial_givens {
            qpreds.push(self.metas_zonk_pred(&p));
            dparams.push(dg);
        }
        for w in quantified {
            let p = self.metas_zonk_pred(&w.pred);
            let idx = match qpreds.iter().position(|q| *q == p) {
                Some(i) => i,
                None => {
                    qpreds.push(p);
                    dparams.push(self.fresh_name("dq"));
                    qpreds.len() - 1
                }
            };
            ev_map.push((w.ev, Core::Var(dparams[idx].clone())));
        }
        for p in quantified_eqs {
            let p = self.metas_zonk_pred(&p);
            if !qpreds.contains(&p) {
                qpreds.push(p);
                dparams.push(self.fresh_name("dq"));
            }
        }

        let gen = |t: &Ty, metas: &Metas| -> Ty {
            if qskols.is_empty() {
                generalise_ty(metas, t, &qmetas)
            } else {
                generalise_ty_with_skols(metas, t, &qskols, &qmetas)
            }
        };
        let mut used_names = std::collections::HashSet::new();
        let mut names = Vec::with_capacity(qskols.len() + qmetas.len());
        for (_, base) in &qskols {
            let name = if used_names.insert(base.clone()) {
                base.clone()
            } else {
                (1..)
                    .map(|i| format!("{base}{i}"))
                    .find(|n| used_names.insert(n.clone()))
                    .unwrap()
            };
            names.push(name);
        }
        let mut next_letter = 0u32;
        for &m in &qmetas {
            let hint = self
                .metas
                .names
                .get(m as usize)
                .and_then(|n| n.as_deref())
                .filter(|n| !n.is_empty() && !n.starts_with('_'));
            let name = match hint {
                Some(base) if used_names.insert(base.to_string()) => base.to_string(),
                Some(base) => (1..)
                    .map(|i| format!("{base}{i}"))
                    .find(|n| used_names.insert(n.clone()))
                    .unwrap(),
                None => loop {
                    let cand = super::types::gen_name(next_letter);
                    next_letter += 1;
                    if used_names.insert(cand.clone()) {
                        break cand;
                    }
                },
            };
            names.push(name);
        }
        let debug_groups = std::env::var_os("HSC_DEBUG_GROUPS").is_some();
        let group_poisoned = !self.metas.poisoned_metas.is_empty()
            && qmetas.iter().any(|m| self.metas.poisoned_metas.contains(m));
        let visible_vars: Vec<u32> = if has_partial && !qskols.is_empty() {
            (0..qskols.len() as u32).collect()
        } else {
            Vec::new()
        };
        for (k, t) in &mono {
            let is_poisoned = group_poisoned || self.metas.has_poisoned_meta(t);
            let ty = gen(t, &self.metas);
            if debug_groups {
                eprintln!("group {:?}: {k} :: {} (quantified {})", mono.iter().map(|(n, _)| n.as_str()).collect::<Vec<_>>(), self.show(&self.metas.zonk(t)), qskols.len() + qmetas.len());
            }
            let preds: Vec<Pred> = qpreds
                .iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| gen(a, &self.metas)).collect(),
                })
                .collect();
            self.vars.insert(
                k.clone(),
                Scheme {
                    nvars: (qskols.len() + qmetas.len()) as u32,
                    names: names.clone(),
                    visible: visible_vars.clone(),
                    preds,
                    ty,
                    lifted_vars: Vec::new(),
                },
            );
            if is_poisoned {
                self.poisoned_vars.insert(k.clone());
            }
        }

        let mut ev_binds = ev_binds;
        ev_binds.extend(ev_map);
        if qpreds.is_empty() {
            let mut all = cores;
            all.extend(ev_binds);
            return Ok((all, local_usage));
        }
        // Dictionary abstraction: each binder becomes a function of the dictionaries,
        // whose body is a local recursive group with monomorphic recursion.
        let mut group = cores.clone();
        group.extend(ev_binds);
        let mut out = Vec::with_capacity(cores.len() + 1);
        // A large group is built once, as a tuple of its members that each member selects from
        // (GHC's AbsBinds): a copy of the group in every member is quadratic in the group's size
        // (ShellCheck's parser, a `NoMonomorphismRestriction` group of dozens of parsers).
        let group_size: usize = group.iter().map(|(_, c)| core_nodes(c)).sum();
        if cores.len() > 1 && cores.len() <= GROUP_TUPLE_MAX * GROUP_TUPLE_MAX && group_size * (cores.len() - 1) > SHARED_GROUP_MIN {
            let members: Vec<String> = cores.iter().map(|(k, _)| k.clone()).collect();
            let grp = format!("{}$grp", members[0]);
            if debug_groups {
                eprintln!("shared group {grp}: {} members, {group_size} nodes", members.len());
            }
            // Up to GROUP_TUPLE_MAX members, one tuple; more, a tuple of tuples of that many.
            let chunks: Vec<&[String]> = if members.len() <= GROUP_TUPLE_MAX {
                vec![&members[..]]
            } else {
                members.chunks(GROUP_TUPLE_MAX).collect()
            };
            let tuple_of = |xs: Vec<Core>| if xs.len() == 1 { xs.into_iter().next().unwrap() } else { Core::Con(Ty::tuple_con(xs.len()), xs) };
            let inner: Vec<Core> = chunks.iter().map(|c| tuple_of(c.iter().map(|k| Core::Var(k.clone())).collect())).collect();
            let body = Core::Let(group, Box::new(tuple_of(inner)));
            let lam = dparams.iter().rev().fold(body, |acc, d| Core::Lam(d.clone(), Box::new(acc)));
            out.push((grp.clone(), lam));
            // `case e of (f0, .., fn) -> fi`, or `e` itself for a one-element "tuple".
            let select = |e: Core, n: usize, i: usize, k: &str, level: usize| -> Core {
                if n == 1 {
                    return e;
                }
                let fields: Vec<String> = (0..n).map(|j| format!("{k}$sel{level}_{j}")).collect();
                let pick = Core::Var(fields[i].clone());
                Core::Case(Box::new(e), format!("{k}$t{level}"), vec![crate::core::Alt::Con(Ty::tuple_con(n), fields, pick)])
            };
            for (ci, chunk) in chunks.iter().enumerate() {
                for (i, k) in chunk.iter().enumerate() {
                    let call = dparams.iter().fold(Core::Var(grp.clone()), |acc, d| Core::App(Box::new(acc), Box::new(Core::Var(d.clone()))));
                    let sel = select(select(call, chunks.len(), ci, k, 0), chunk.len(), i, k, 1);
                    let lam = dparams.iter().rev().fold(sel, |acc, d| Core::Lam(d.clone(), Box::new(acc)));
                    out.push((k.clone(), lam));
                }
            }
            return Ok((out, local_usage));
        }
        for (k, _) in &cores {
            let body = Core::Let(group.clone(), Box::new(Core::Var(k.clone())));
            let lam = dparams.iter().rev().fold(body, |acc, d| Core::Lam(d.clone(), Box::new(acc)));
            out.push((k.clone(), lam));
        }
        Ok((out, local_usage))
    }

    /// Checks a binding with a signature: its type variables are rigid, and its
    /// predicates are givens for the body.
    pub(super) fn check_signed(
        &mut self, key: &str, clauses: &[Clause], scheme: &Scheme, loc: Loc, scoped_binders: usize,
    ) -> TR<Vec<(String, Core)>> {
        // GADT refinements made by the binding's patterns end with it.
        let refinements = self.metas.skol_binds.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let outer_flex = std::mem::take(&mut self.flex_kinds);
        let r = self.with_application_scope(|tc| tc.check_signed_body(key, clauses, scheme, loc, scoped_binders));
        self.flex_kinds = outer_flex;
        self.metas.skol_binds = refinements;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        r
    }

    fn check_signed_body(
        &mut self, key: &str, clauses: &[Clause], scheme: &Scheme, loc: Loc, scoped_binders: usize,
    ) -> TR<Vec<(String, Core)>> {
        self.loc = loc;
        let outer_level = self.level;
        self.level += 1;
        // Kind variables (`k`, `k1`, `rep`, ...) are not tracked by kind inference, so they are
        // flexible here rather than rigid: a kind-polymorphic signature is then not refused.
        // A variable that the type or the context mentions is a type variable, whatever its name.
        fn has_gen(t: &Ty, i: u32) -> bool {
            match t {
                Ty::Gen(j) => *j == i,
                Ty::App(f, x) => has_gen(f, i) || has_gen(x, i),
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => has_gen(b, i) || ps.iter().any(|p| p.args.iter().any(|a| has_gen(a, i))),
                Ty::ForallVis(_, b) => has_gen(b, i),
                _ => false,
            }
        }
        fn has_gen_outside_kind_erased(t: &Ty, i: u32, inside_erased: bool) -> bool {
            match t {
                Ty::Gen(j) => *j == i && !inside_erased,
                Ty::App(..) => {
                    let (head, args) = t.split_apps();
                    let erased_head = matches!(
                        head,
                        Ty::Con(c)
                            if matches!(
                                super::types::unqualify(c),
                                "TypeRep" | "TYPE" | "CONSTRAINT"
                            )
                    );
                    if has_gen_outside_kind_erased(head, i, inside_erased) {
                        return true;
                    }
                    args.iter().any(|a| has_gen_outside_kind_erased(a, i, inside_erased || erased_head))
                }
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                    has_gen_outside_kind_erased(b, i, inside_erased)
                        || ps.iter().any(|p| p.args.iter().any(|a| has_gen_outside_kind_erased(a, i, inside_erased)))
                }
                Ty::ForallVis(_, b) => has_gen_outside_kind_erased(b, i, inside_erased),
                _ => false,
            }
        }
        let is_ghc_internal = !self.user_module && self.module.starts_with("GHC.");
        let skolems: Vec<Ty> = scheme
            .names
            .iter()
            .take(scheme.nvars as usize)
            .enumerate()
            .map(|(i, n)| {
                let used = has_gen(&scheme.ty, i as u32) || scheme.preds.iter().any(|p| p.args.iter().any(|a| has_gen(a, i as u32)));
                // Signature variables — including kind-only index variables such as `d` in
                // `forall (d :: Dir) (m :: Method d). SMethod m -> ...` — are rigid skolems so
                // GADT refinements go through `skol_binds` and cannot escape as unbound metas.
                // Only GHC.* internal library definitions (e.g. `typeRepKind :: TypeRep (a :: k) -> TypeRep k`
                // in `GHC.Internal.Data.Typeable.Internal`, where `TypeRep`'s invisible kind argument is
                // erased) get flexible kind metas for conventionally named kind variables that never appear
                // outside `TypeRep`/`TYPE`/`CONSTRAINT` arguments.
                let in_kind = self.sig_kind_vars.get(key).is_some_and(|kv| kv.contains(n));
                let outside_erased = used
                    && (has_gen_outside_kind_erased(&scheme.ty, i as u32, false)
                        || scheme
                            .preds
                            .iter()
                            .any(|p| p.args.iter().any(|a| has_gen_outside_kind_erased(a, i as u32, false))));
                if is_ghc_internal && is_kind_var_name(n) && (!used || (in_kind && !outside_erased)) {
                    let m = self.metas.fresh_named(self.level, n);
                    if let Ty::Meta(i) = m {
                        self.flex_kinds.push(i);
                    }
                    m
                } else {
                    self.metas.fresh_skolem(n)
                }
            })
            .collect();
        if let Some(vks) = self.sig_var_kinds.get(key).cloned() {
            let mut tvs: Vec<String> = scheme.names.iter().take(scheme.nvars as usize).cloned().collect();
            let mut vals = skolems.clone();
            for (var_name, k_ast) in vks {
                let Some(sk_id) = scheme
                    .names
                    .iter()
                    .take(scheme.nvars as usize)
                    .zip(&skolems)
                    .find_map(|(n, s)| match s {
                        Ty::Skol(id, _) if n == &var_name => Some(*id),
                        _ => None,
                    })
                else {
                    continue;
                };
                if let Ok(k_raw) = self.convert_type(&k_ast, &mut tvs) {
                    while vals.len() < tvs.len() {
                        let name = &tvs[vals.len()];
                        vals.push(self.metas.fresh_skolem(name));
                    }
                    let k_ty = subst_gen(&k_raw, &vals);
                    self.skol_kinds.insert(sk_id, self.ty_to_kind_tag(&k_ty));
                    let is_type_rep_kind = matches!(
                        k_ty.split_apps(),
                        (Ty::Con(c), args)
                            if args.len() == 1
                                && matches!(
                                    c.as_str(),
                                    "GHC.Prim.TYPE"
                                        | "GHC.Types.TYPE"
                                        | "GHC.Exts.TYPE"
                                        | "GHC.Internal.Types.TYPE"
                                        | "GHC.Internal.Prim.TYPE"
                                )
                    );
                    if super::convert::is_applied_data_kind(&k_ast) || is_type_rep_kind {
                        self.skol_kind_tys.insert(sk_id, k_ty);
                    }
                }
            }
        }
        let ty = subst_gen(&scheme.ty, &skolems);
        let preds: Vec<Pred> = scheme
            .preds
            .iter()
            .map(|p| Pred {
                class: p.class.clone(),
                args: p.args.iter().map(|a| subst_gen(a, &skolems)).collect(),
            })
            .collect();
        self.infer_skol_kinds_from_sig(&[&ty], &preds, &skolems);
        let dparams: Vec<String> = preds.iter().map(|_| self.fresh_name("dg")).collect();
        let givens_len = self.givens.len();
        for (p, d) in preds.iter().zip(&dparams) {
            self.add_given(Given {
                pred: p.clone(),
                ev: Core::Var(d.clone()),
            });
        }
        let scope_mark = self.scoped.len();
        if self.scoped_type_variables {
            for (n, sk) in scheme.names.iter().zip(&skolems).take(scoped_binders) {
                self.scoped.push((n.clone(), sk.clone()));
            }
        }
        let outer_wanted = std::mem::take(&mut self.wanted);
        let mult_mark = self.mult_metas.len();
        // The variables made while checking the body (only those may take this signature's types).
        let first_meta = self.metas.subst.len() as u32;
        let visible_skolems: Vec<Ty> = scheme
            .visible
            .iter()
            .filter_map(|&idx| skolems.get(idx as usize).cloned())
            .collect();
        let body = self.fun_clauses_with_ty_binders(clauses, &ty, key, &visible_skolems);
        self.scoped.truncate(scope_mark);
        let body = body?;
        let mut preserve_mults = Vec::new();
        if self.usage_depth > 0 {
            self.cur_usage.collect_mult_metas(&self.metas, &mut preserve_mults);
        }
        self.default_mult_metas(mult_mark, Some(outer_level), &preserve_mults);
        let wanted = std::mem::replace(&mut self.wanted, outer_wanted);
        self.level = outer_level;

        let (mut ev_binds, mut residual) = self.solve(wanted)?;
        // A variable that a coercion relates to a type of this signature is that type, solved
        // under the signature's givens (containers' `sconcat = coerce intersections`: its `Ord t`
        // is the given `Ord a`; pqueue's `mapMaybeWithKey = coerce q_mapMaybeWithKey`: `k0` is
        // `Down k` under nominal `MinPQueue` even though `k0` also faces `k` under `->`).
        // Resolve nominal positions first and re-solve before falling back to representational ones.
        let mut fixed_nom = false;
        for w in &residual {
            let p = self.metas_zonk_pred(&w.pred);
            let mut ms = Vec::new();
            for a in &p.args {
                self.metas.free_metas(a, &mut ms);
            }
            for m in ms {
                if m < first_meta || !matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                    continue;
                }
                if let Some(t) = self.coercible_partner_nominal(m) {
                    if mentions(&t, &skolems) || !self.has_metas(&t) {
                        self.metas.set_subst(m, Some(t));
                        fixed_nom = true;
                    }
                }
            }
        }
        if fixed_nom {
            let (more, rest) = self.solve(residual)?;
            ev_binds.extend(more);
            residual = rest;
        }
        let mut fixed = false;
        for w in &residual {
            let p = self.metas_zonk_pred(&w.pred);
            let mut ms = Vec::new();
            for a in &p.args {
                self.metas.free_metas(a, &mut ms);
            }
            for m in ms {
                if m < first_meta || !matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                    continue;
                }
                if let Some(t) = self.coercible_partner(m) {
                    if mentions(&t, &skolems) {
                        self.metas.set_subst(m, Some(t));
                        fixed = true;
                    }
                }
            }
        }
        if fixed {
            let (more, rest) = self.solve(residual)?;
            ev_binds.extend(more);
            residual = rest;
        }
        let mut skolem_errs = Vec::new();
        for w in residual {
            let p = self.metas_zonk_pred(&w.pred);
            if p.class == "GHC.Types.Coercible" {
                let has_skol = p.args.iter().any(|a| mentions(a, &skolems));
                let has_meta = p.args.iter().any(|a| self.has_metas(a));
                let stuck_skol = has_skol
                    && !has_meta
                    && !self.pred_mentions_poisoned_meta(&p)
                    && !self.has_open_coercible_given();
                if !stuck_skol {
                    ev_binds.push((w.ev, Core::Con("Builtin.()".into(), vec![])));
                    continue;
                }
            }
            if self.pred_mentions_poisoned_meta(&p) {
                ev_binds.push((w.ev, Core::Fail("poisoned".into())));
                continue;
            }
            let mentions_skolem = p.args.iter().any(|a| mentions(a, &skolems));
            if mentions_skolem {
                skolem_errs.push(super::TcError {
                    loc: w.loc,
                    msg: format!(
                        "Could not deduce ‘{}’ {}\nfrom the context of the type signature for ‘{}’",
                        self.show_pred(&p),
                        w.origin.describe(),
                        super::types::unqualify(key)
                    ),
                });
                continue;
            }
            self.wanted.push(w);
        }
        self.retry_deferred()?;
        let mut remaining_deferred = Vec::new();
        for eq in std::mem::take(&mut self.deferred_eqs) {
            let a = self.normalize(&eq.lhs);
            let b = self.normalize(&eq.rhs);
            if super::families::eq_ignoring_kind_sigs(&a, &b) {
                continue;
            }
            if !eq.givens.is_empty() {
                if let Ty::Meta(m) = self.metas.prune(&b) {
                    if self.metas.unify(&Ty::Meta(m), &a).is_ok() {
                        continue;
                    }
                }
            }
            if !self.has_insoluble_given()
                && !self.metas.has_poisoned_meta(&a)
                && !self.metas.has_poisoned_meta(&b)
                && (self.has_closed_family(&a) || self.has_closed_family(&b))
                && (mentions(&a, &skolems) || mentions(&b, &skolems))
            {
                let (sa, sb) = self.show_type_pair(&a, &b);
                skolem_errs.push(super::TcError {
                    loc: eq.loc,
                    msg: format!("Couldn't match type ‘{sa}’ with ‘{sb}’"),
                });
                continue;
            }
            remaining_deferred.push(super::DeferredEq { lhs: a, rhs: b, loc: eq.loc, givens: eq.givens });
        }
        self.deferred_eqs = remaining_deferred;
        self.givens.truncate(givens_len);
        if !skolem_errs.is_empty() {
            let mut it = skolem_errs.into_iter();
            let first = it.next().unwrap();
            for e in it {
                self.record_error(e);
            }
            return Err(first);
        }

        let inner = wrap_let(ev_binds, body);
        let core = dparams.into_iter().rev().fold(inner, |acc, d| Core::Lam(d, Box::new(acc)));
        Ok(vec![(key.to_string(), core)])
    }

    /// Core for a function's clauses against a type. Zero-argument bindings are values.
    /// The expression for a pattern-match failure over these clauses: GHC's `patError` with the
    /// source span of the clauses and the construct, where the library provides it.
    pub fn pattern_failure(&self, clauses: &[Clause], construct: &str) -> Core {
        let (first, last) = (clauses.first().map(|c| c.loc), clauses.last().map(|c| c.end));
        let (Some(start), Some(end)) = (first, last) else {
            return Core::Fail(format!("Non-exhaustive patterns in {construct}"));
        };
        let span = source_span(&self.source_name, start, end);
        let message = format!("{span}|{construct}");
        if self.env.values.contains_key("GHC.Internal.Control.Exception.Base.patError") {
            let raise = Core::Var("GHC.Internal.Control.Exception.Base.patError".into());
            Core::App(Box::new(raise), Box::new(Core::Lit(crate::core::Lit::Addr(message))))
        } else {
            Core::Fail(format!("Non-exhaustive patterns in {construct}"))
        }
    }

    /// Peels the quantifiers and contexts off a type: each variable becomes rigid and each
    /// predicate a dictionary parameter (appended to `binders`, its predicate to `given_dicts`).
    /// Peeled rigid skolems are appended to `peeled_skols` in quantifier order.
    /// Answers the type under them.
    pub(super) fn peel_polymorphic(
        &mut self,
        mut cur: Ty,
        binders: &mut Vec<String>,
        given_dicts: &mut Vec<(Pred, String)>,
        recorded: &mut Vec<u32>,
        peeled_skols: &mut Vec<Ty>,
    ) -> Ty {
        loop {
            match self.metas.prune(&cur) {
                Ty::Forall(ids, preds, body) => {
                    let sk = self.metas.skolemise_bound(&ids);
                    peeled_skols.extend(sk.iter().cloned());
                    for p in &preds {
                        let d = self.fresh_name("dq");
                        let ps = super::types::subst_bound_pred(p, &ids, &sk);
                        for a in &ps.args {
                            self.record_skol_kind_sigs(a, recorded);
                        }
                        given_dicts.push((ps, d.clone()));
                        binders.push(d);
                    }
                    cur = super::types::subst_bound(&body, &ids, &sk);
                    self.record_skol_kind_sigs(&cur, recorded);
                }
                Ty::Qual(preds, body) => {
                    for p in &preds {
                        let d = self.fresh_name("dq");
                        given_dicts.push((p.clone(), d.clone()));
                        binders.push(d);
                    }
                    cur = (*body).clone();
                }
                _ => return cur,
            }
        }
    }

    pub fn fun_clauses(&mut self, clauses: &[Clause], ty: &Ty, name: &str) -> TR<Core> {
        self.fun_clauses_with_ty_binders(clauses, ty, name, &[])
    }

    pub(super) fn fun_clauses_with_ty_binders(
        &mut self,
        clauses: &[Clause],
        ty: &Ty,
        name: &str,
        outer_ty_skols: &[Ty],
    ) -> TR<Core> {
        let err_mark = self.errors.len();
        let mut recorded_skols = Vec::new();
        let res = self.with_application_scope(|tc| {
            tc.fun_clauses_body(clauses, ty, name, &mut recorded_skols, outer_ty_skols)
        });
        for id in &recorded_skols {
            self.skol_kind_tys.remove(id);
            if res.is_err() {
                self.skol_kinds.remove(id);
            }
        }
        match res {
            Ok(core) => Ok(core),
            Err(mut err) => {
                let name = super::types::unqualify(name).split('%').next().unwrap_or(name);
                let ctx = if name == "$sig" {
                    Some("\nIn an expression type signature".to_string())
                } else if let Some(method) = name.strip_prefix("$dm") {
                    Some(format!("\nIn the default equation for ‘{method}’"))
                } else if let Some(method) = name.strip_suffix("@inst") {
                    Some(format!("\nIn an instance method for ‘{method}’"))
                } else if !name.starts_with('$') {
                    Some(format!("\nIn an equation for ‘{name}’"))
                } else {
                    None
                };
                if let Some(ctx) = ctx {
                    err.msg.push_str(&ctx);
                    for secondary in &mut self.errors[err_mark..] {
                        secondary.msg.push_str(&ctx);
                    }
                }
                Err(err)
            }
        }
    }

    fn fun_clauses_body(
        &mut self,
        clauses: &[Clause],
        ty: &Ty,
        name: &str,
        recorded_skols: &mut Vec<u32>,
        outer_ty_skols: &[Ty],
    ) -> TR<Core> {
        let arity = clauses.first().map(Clause::value_arity).unwrap_or(0);
        if arity == 0 {
            let clause = clauses.first().expect("at least one clause");
            self.loc = clause.loc;
            // A polymorphic or constrained type (`x :: GenericQ Int` with its forall inside the
            // synonym): the body is checked at its rigid instance, with its dictionaries given.
            let mut binders = Vec::new();
            let mut given_dicts = Vec::new();
            let mut slot0_skols: Vec<Ty> = outer_ty_skols.to_vec();
            let ty = self.peel_polymorphic(
                ty.clone(),
                &mut binders,
                &mut given_dicts,
                recorded_skols,
                &mut slot0_skols,
            );
            let givens_len = self.givens.len();
            for (p, d) in &given_dicts {
                self.add_given(Given { pred: p.clone(), ev: Core::Var(d.clone()) });
            }
            let scope_mark = self.scoped.len();
            let outer = if given_dicts.is_empty() { None } else { Some(std::mem::take(&mut self.wanted)) };
            let body_res = (|| -> TR<CBody> {
                let mut ty_idx = 0usize;
                let mut seen_ty_binders = Vec::new();
                for p in &clause.pats {
                    if let Pat::TyArg(t, tloc) = p {
                        let Some(sk) = slot0_skols.get(ty_idx) else {
                            self.loc = *tloc;
                            return self.err(
                                "Invisible type binder does not correspond to a specified ‘forall’ in the type signature",
                            );
                        };
                        self.bind_invis_ty_arg(t, *tloc, sk, &mut seen_ty_binders)?;
                        ty_idx += 1;
                    }
                }
                self.rhs_body_with_ty_binders(&clause.rhs, &ty, &slot0_skols[ty_idx..])
            })();
            self.scoped.truncate(scope_mark);
            let body = match body_res {
                Ok(b) => b,
                Err(e) => {
                    if let Some(outer) = outer {
                        self.wanted = outer;
                    }
                    self.givens.truncate(givens_len);
                    return Err(e);
                }
            };
            self.check_clauses_exhaustiveness(clauses, &[], name);
            let mut fresh = |b: &str| self.fresh_name(b);
            let mut core = compile_body(
                &body,
                Core::Fail(format!("Non-exhaustive guards in {}", super::types::unqualify(name))),
                &mut fresh,
            );
            if let Some(outer) = outer {
                let inner = std::mem::replace(&mut self.wanted, outer);
                let (binds, residual) = self.solve(inner)?;
                self.wanted.extend(residual);
                core = wrap_let(binds, core);
            }
            self.givens.truncate(givens_len);
            return Ok(binders.into_iter().rev().fold(core, |acc, s| Core::Lam(s, Box::new(acc))));
        }
        let mut slots: Vec<super::expr::ParamSlot> = Vec::with_capacity(arity);
        let mut arg_tys = Vec::with_capacity(arity);
        let mut arg_mults: Vec<Option<Ty>> = Vec::with_capacity(arity);
        let mut slot_skols: Vec<Vec<Ty>> = vec![Vec::new(); arity + 1];
        slot_skols[0].extend_from_slice(outer_ty_skols);
        let mut cur = ty.clone();
        let mut scruts: Vec<String> = Vec::with_capacity(arity);
        // The lambdas of the function in order: its value arguments, and the dictionaries of a
        // polymorphic or constrained type met between them (`f g x` at `A -> forall a. C a => a -> B`
        // takes the dictionary before `x`), whose variables are rigid in the clauses. Visible
        // type arguments (`forall a -> ...`) are erased at runtime and do not bind a lambda.
        let mut binders: Vec<String> = Vec::with_capacity(arity);
        let mut given_dicts: Vec<(Pred, String)> = Vec::new();
        for k in 0..arity {
            cur = self.peel_polymorphic(cur, &mut binders, &mut given_dicts, recorded_skols, &mut slot_skols[k]);
            if let Ty::ForallVis(id, body) = self.metas.prune(&cur) {
                let sk = self.metas.skolemise_bound(&[id])[0].clone();
                cur = super::types::subst_bound(&body, &[id], std::slice::from_ref(&sk));
                self.record_skol_kind_sigs(&cur, recorded_skols);
                slots.push(super::expr::ParamSlot::VisTy(sk));
                continue;
            }
            let scrut = self.fresh_name("arg");
            scruts.push(scrut.clone());
            binders.push(scrut);
            let split = self
                .metas
                .prune(&cur)
                .as_fun_mult_opt()
                .map(|(m, a, r)| (m.cloned(), a.clone(), r.clone()));
            let (m, a, r) = match split {
                Some(p) => p,
                None => {
                    let a = self.meta();
                    let r = self.meta();
                    self.unify_at(&cur, &Ty::fun(a.clone(), r.clone()))?;
                    (None, a, r)
                }
            };
            arg_mults.push(m);
            arg_tys.push(a.clone());
            slots.push(super::expr::ParamSlot::Val(a));
            cur = r;
        }
        // A polymorphic or constrained result after the arguments: the same (the body is checked at
        // its rigid instance, with its dictionaries given).
        cur = self.peel_polymorphic(cur, &mut binders, &mut given_dicts, recorded_skols, &mut slot_skols[arity]);
        let res = cur;
        let givens_len = self.givens.len();
        for (p, d) in &given_dicts {
            self.add_given(Given { pred: p.clone(), ev: Core::Var(d.clone()) });
        }
        let outer = if given_dicts.is_empty() { None } else { Some(std::mem::take(&mut self.wanted)) };
        let track_args = arg_mults
            .iter()
            .any(|m| m.as_ref().is_some_and(|m| !self.is_mult_many_pruned(m)));
        let active_usage = track_args || self.usage_depth > 0;
        let is_refined: Vec<bool> = clauses
            .iter()
            .map(|c| c.pats.iter().any(|p| self.pat_has_gadt_refinement(p)))
            .collect();
        let has_refined = is_refined.iter().any(|&r| r);
        let has_plain = is_refined.iter().any(|&r| !r);
        let order: Vec<usize> = if has_refined && has_plain {
            (0..clauses.len())
                .filter(|&i| !is_refined[i])
                .chain((0..clauses.len()).filter(|&i| is_refined[i]))
                .collect()
        } else {
            (0..clauses.len()).collect()
        };
        let mut rows: Vec<Option<Row>> = vec![None; clauses.len()];
        let mut clauses_usage: Option<super::usage::UsageEnv> = None;
        for idx in order {
            let c = &clauses[idx];
            self.loc = c.loc;
            let temp_scope = if is_refined[idx] {
                Some(self.begin_gadt_temp_skols(&c.pats, &arg_tys))
            } else {
                None
            };
            let clause_res: TR<(Row, Option<super::usage::UsageEnv>)> = if active_usage {
                let mark = self.alt_begin();
                let res_clause = self.with_tracking_usage(track_args, |tc| {
                    let (pats, pat_trees, trailing_ty) =
                        tc.check_pats_with_ty_binders(&c.pats, &slots, &slot_skols, true)?;
                    let pre_rhs_metas = tc.collect_unbound_unsigned_metas();
                    let body = tc.rhs_body_with_ty_binders(&c.rhs, &res, &slot_skols[arity][trailing_ty..])?;
                    tc.check_gadt_untouchable(&mark, &pre_rhs_metas, c.loc)?;
                    Ok((pats, pat_trees, body))
                });
                match res_clause {
                    Ok(((mut pats, pat_trees, body), mut clause_u)) => {
                        match self.alt_end_pats(mark, &mut pats, body) {
                            Ok(body) => {
                                let mut usage_res = Ok(());
                                for (tree, mult) in pat_trees.iter().zip(&arg_mults).rev() {
                                    let actual = tree.consume(&mut clause_u, &self.metas);
                                    if let Some(m) = mult {
                                        if let Err(e) = self.check_sub_usage(actual, m, tree.loc(), tree.binder_name()) {
                                            usage_res = Err(e);
                                            break;
                                        }
                                    }
                                }
                                usage_res.map(|()| (Row { pats, body }, Some(clause_u)))
                            }
                            Err(e) => Err(e),
                        }
                    }
                    Err(e) => {
                        self.alt_abort(mark);
                        Err(e)
                    }
                }
            } else {
                let mark = self.alt_begin();
                let res_clause = (|| -> TR<_> {
                    let (pats, _, trailing_ty) =
                        self.check_pats_with_ty_binders(&c.pats, &slots, &slot_skols, false)?;
                    let pre_rhs_metas = self.collect_unbound_unsigned_metas();
                    let body = self.rhs_body_with_ty_binders(&c.rhs, &res, &slot_skols[arity][trailing_ty..])?;
                    self.check_gadt_untouchable(&mark, &pre_rhs_metas, c.loc)?;
                    Ok((pats, body))
                })();
                match res_clause {
                    Ok((mut pats, body)) => {
                        self.alt_end_pats(mark, &mut pats, body).map(|body| (Row { pats, body }, None))
                    }
                    Err(e) => {
                        self.alt_abort(mark);
                        Err(e)
                    }
                }
            };
            if let Some(scope) = temp_scope {
                self.end_gadt_temp_skols(scope);
            }
            let (row, clause_u) = match clause_res {
                Ok(v) => v,
                Err(e) => {
                    if let Some(outer) = outer {
                        self.wanted = outer;
                    }
                    self.givens.truncate(givens_len);
                    return Err(e);
                }
            };
            if let Some(clause_u) = clause_u {
                clauses_usage = Some(match clauses_usage {
                    None => clause_u,
                    Some(prev) => super::usage::UsageEnv::sup(prev, clause_u),
                });
            }
            for m in self.flex_kinds.clone() {
                self.metas.set_subst(m, None);
            }
            rows[idx] = Some(row);
        }
        let rows: Vec<Row> = rows.into_iter().map(|r| r.expect("every clause checked")).collect();
        if self.usage_depth > 0 {
            if let Some(u) = clauses_usage {
                self.cur_usage.add_assign(u);
            }
        }
        let val_clauses: Option<Vec<Clause>> =
            if slots.iter().any(|s| matches!(s, super::expr::ParamSlot::VisTy(_))) {
                Some(
                    clauses
                        .iter()
                        .map(|c| {
                            let mut slot_idx = 0usize;
                            let mut vpats = Vec::with_capacity(arg_tys.len());
                            for p in &c.pats {
                                if matches!(p, Pat::TyArg(..)) {
                                    continue;
                                }
                                if matches!(slots.get(slot_idx), Some(super::expr::ParamSlot::Val(_))) {
                                    vpats.push(p.clone());
                                }
                                slot_idx += 1;
                            }
                            Clause { pats: vpats, rhs: c.rhs.clone(), loc: c.loc, end: c.end }
                        })
                        .collect(),
                )
            } else {
                None
            };
        let exh_clauses = val_clauses.as_deref().unwrap_or(clauses);
        self.check_clauses_exhaustiveness(exh_clauses, &arg_tys, name);
        let failure = self.pattern_failure(
            clauses,
            &format!("function {}", super::types::unqualify(name)),
        );
        let mut fresh = |b: &str| self.fresh_name(b);
        let mut matched = compile_rows(&scruts, &rows, failure, &mut fresh);
        // What the clauses need of those dictionaries is solved while they are given.
        if let Some(outer) = outer {
            let inner = std::mem::replace(&mut self.wanted, outer);
            let (binds, residual) = self.solve(inner)?;
            self.wanted.extend(residual);
            matched = wrap_let(binds, matched);
        }
        self.givens.truncate(givens_len);
        Ok(binders.into_iter().rev().fold(matched, |acc, s| Core::Lam(s, Box::new(acc))))
    }

    /// Instantiates a partial type signature at the current inference level:
    /// - `_` (and unbound `_name` under `NamedWildCards`) in the context marks `extra_constraints`
    /// - Anonymous `_` in the type gets a distinct fresh meta
    /// - Each unbound `_name` (under `NamedWildCards`) gets one shared fresh meta
    /// - Ordinary type variables (and explicitly `forall`-bound variables) become rigid skolems
    ///   returned in `skols` to be generalised back into the inferred scheme.
    fn instantiate_partial_sig(&mut self, t: &Type, loc: Loc) -> TR<PartialSigInst> {
        let saved_loc = self.loc;
        let saved_scoped = self.scoped.clone();
        self.loc = loc;

        let outer_scoped_count = explicit_binders(t);
        let mut explicit_forall: Vec<String> = Vec::new();
        let mut explicit_ctx: Vec<&Type> = Vec::new();
        let mut extra_constraints = false;
        let mut cur = t;
        loop {
            match cur {
                Type::Forall { binders, body, visible: false, .. } => {
                    for b in binders {
                        explicit_forall.push(b.name.clone());
                    }
                    self.scoped.retain(|(n, _)| !binders.iter().any(|b| b.name == *n));
                    cur = body;
                }
                Type::Qual(ctx, body) => {
                    for c in ctx {
                        let is_extra = matches!(c, Type::Wild(_))
                            || (self.named_wildcards
                                && matches!(c, Type::Var(n, _) if n.starts_with('_') && !explicit_forall.contains(n)));
                        if is_extra {
                            extra_constraints = true;
                        } else {
                            explicit_ctx.push(c);
                        }
                    }
                    cur = body;
                }
                _ => break,
            }
        }

        let mut tvs: Vec<String> = Vec::new();
        for n in &explicit_forall {
            super::convert::tvar_index(&mut tvs, n);
        }
        let res = (|| -> TR<(Vec<Pred>, Ty)> {
            let mut raw_preds = Vec::new();
            for c in explicit_ctx {
                raw_preds.extend(self.convert_context_item(c, &mut tvs)?);
            }
            let raw_ty = self.convert_type(cur, &mut tvs)?;
            Ok((raw_preds, raw_ty))
        })();
        self.scoped = saved_scoped;
        self.loc = saved_loc;
        let (raw_preds, raw_ty) = res?;

        let mut vals: Vec<Ty> = Vec::with_capacity(tvs.len());
        let mut skols: Vec<(u32, String)> = Vec::new();
        let mut scoped: Vec<(String, Ty)> = Vec::new();
        for (i, name) in tvs.iter().enumerate() {
            let is_named_wild =
                self.named_wildcards && name.starts_with('_') && !explicit_forall.contains(name);
            if is_named_wild {
                let m = self.metas.fresh_named(self.level, name);
                if self.scoped_type_variables {
                    scoped.push((name.clone(), m.clone()));
                }
                vals.push(m);
            } else {
                let sk = self.metas.fresh_skolem(name);
                if let Ty::Skol(id, _) = &sk {
                    skols.push((*id, name.clone()));
                }
                if self.scoped_type_variables && i < outer_scoped_count {
                    scoped.push((name.clone(), sk.clone()));
                }
                vals.push(sk);
            }
        }

        let ty = subst_gen(&raw_ty, &vals);
        let preds = raw_preds
            .into_iter()
            .map(|p| Pred {
                class: p.class,
                args: p.args.iter().map(|a| subst_gen(a, &vals)).collect(),
            })
            .collect();
        Ok(PartialSigInst {
            ty,
            preds,
            extra_constraints,
            skols,
            scoped,
        })
    }
}

struct PartialSigInst {
    ty: Ty,
    preds: Vec<Pred>,
    extra_constraints: bool,
    skols: Vec<(u32, String)>,
    scoped: Vec<(String, Ty)>,
}

use super::types::Metas;

/// Replaces the listed metas with generic variables, in list order.
fn generalise_ty(metas: &Metas, t: &Ty, qmetas: &[u32]) -> Ty {
    let p = metas.prune(t);
    if let Some((m, a, b)) = p.as_fun_mult() {
        let gm = generalise_ty(metas, &m, qmetas);
        let ga = generalise_ty(metas, a, qmetas);
        let gb = generalise_ty(metas, b, qmetas);
        return Ty::mult_fun(gm, ga, gb);
    }
    match p {
        Ty::Meta(m) => match qmetas.iter().position(|q| *q == m) {
            Some(i) => Ty::Gen(i as u32),
            None => Ty::Meta(m),
        },
        Ty::App(f, a) => Ty::app(generalise_ty(metas, &f, qmetas), generalise_ty(metas, &a, qmetas)),
        Ty::ForallVis(id, b) => Ty::ForallVis(id, std::rc::Rc::new(generalise_ty(metas, &b, qmetas))),
        other => other,
    }
}

/// Replaces the listed partial-signature skolems (`0..qskols.len()`) and metas
/// (`qskols.len()..`) with generic variables.
fn generalise_ty_with_skols(metas: &Metas, t: &Ty, qskols: &[(u32, String)], qmetas: &[u32]) -> Ty {
    let p = metas.prune(t);
    if let Some((m, a, b)) = p.as_fun_mult() {
        let gm = generalise_ty_with_skols(metas, &m, qskols, qmetas);
        let ga = generalise_ty_with_skols(metas, a, qskols, qmetas);
        let gb = generalise_ty_with_skols(metas, b, qskols, qmetas);
        return Ty::mult_fun(gm, ga, gb);
    }
    match p {
        Ty::Skol(id, name) => match qskols.iter().position(|(s, _)| *s == id) {
            Some(i) => Ty::Gen(i as u32),
            None => Ty::Skol(id, name),
        },
        Ty::Meta(m) => match qmetas.iter().position(|q| *q == m) {
            Some(i) => Ty::Gen((qskols.len() + i) as u32),
            None => Ty::Meta(m),
        },
        Ty::App(f, a) => Ty::app(
            generalise_ty_with_skols(metas, &f, qskols, qmetas),
            generalise_ty_with_skols(metas, &a, qskols, qmetas),
        ),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|pr| Pred {
                    class: pr.class.clone(),
                    args: pr.args.iter().map(|a| generalise_ty_with_skols(metas, a, qskols, qmetas)).collect(),
                })
                .collect(),
            std::rc::Rc::new(generalise_ty_with_skols(metas, &b, qskols, qmetas)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids,
            ps.iter()
                .map(|pr| Pred {
                    class: pr.class.clone(),
                    args: pr.args.iter().map(|a| generalise_ty_with_skols(metas, a, qskols, qmetas)).collect(),
                })
                .collect(),
            std::rc::Rc::new(generalise_ty_with_skols(metas, &b, qskols, qmetas)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(id, std::rc::Rc::new(generalise_ty_with_skols(metas, &b, qskols, qmetas))),
        other => other,
    }
}

fn ty_mentions_skol_ids(t: &Ty, qskols: &[(u32, String)]) -> bool {
    match t {
        Ty::Skol(id, _) => qskols.iter().any(|(s, _)| s == id),
        Ty::App(f, a) => ty_mentions_skol_ids(f, qskols) || ty_mentions_skol_ids(a, qskols),
        Ty::ForallVis(_, b) => ty_mentions_skol_ids(b, qskols),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            ty_mentions_skol_ids(b, qskols) || ps.iter().any(|p| p.args.iter().any(|a| ty_mentions_skol_ids(a, qskols)))
        }
        _ => false,
    }
}

fn mentions(t: &Ty, skolems: &[Ty]) -> bool {
    match t {
        Ty::Skol(..) => skolems.contains(t),
        Ty::App(f, a) => mentions(f, skolems) || mentions(a, skolems),
        Ty::ForallVis(_, b) => mentions(b, skolems),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            mentions(b, skolems) || ps.iter().any(|p| p.args.iter().any(|a| mentions(a, skolems)))
        }
        _ => false,
    }
}

/// Rewrites the variables of a top-level pattern binding to their qualified names.
fn qualify_pat(p: &Pat, module: &str) -> Pat {
    let q = |v: &str| format!("{module}.{v}");
    match p {
        Pat::Var(v, l) => Pat::Var(q(v), *l),
        Pat::As(v, sub, l) => Pat::As(q(v), Box::new(qualify_pat(sub, module)), *l),
        Pat::Con(c, ps, l) => Pat::Con(c.clone(), ps.iter().map(|x| qualify_pat(x, module)).collect(), *l),
        Pat::Tuple(ps, l) => Pat::Tuple(ps.iter().map(|x| qualify_pat(x, module)).collect(), *l),
        Pat::List(ps, l) => Pat::List(ps.iter().map(|x| qualify_pat(x, module)).collect(), *l),
        Pat::Or(ps, l) => Pat::Or(ps.iter().map(|x| qualify_pat(x, module)).collect(), *l),
        Pat::Lazy(sub, l) => Pat::Lazy(Box::new(qualify_pat(sub, module)), *l),
        Pat::Bang(sub, l) => Pat::Bang(Box::new(qualify_pat(sub, module)), *l),
        Pat::Sig(sub, t, l) => Pat::Sig(Box::new(qualify_pat(sub, module)), t.clone(), *l),
        Pat::View(e, sub, l) => Pat::View(e.clone(), Box::new(qualify_pat(sub, module)), *l),
        Pat::PatSyn(c, sub, irref, l) => Pat::PatSyn(c.clone(), Box::new(qualify_pat(sub, module)), *irref, *l),
        Pat::Rec { con, fields, dotdot, loc } => Pat::Rec {
            con: con.clone(),
            fields: fields
                .iter()
                .map(|(f, s)| (f.clone(), s.as_ref().map(|x| qualify_pat(x, module))))
                .collect(),
            dotdot: *dotdot,
            loc: *loc,
        },
        other => other.clone(),
    }
}

/// Strongly connected components, dependencies first (Tarjan's algorithm).
pub(super) fn tarjan(n: usize, edges: &[Vec<usize>]) -> Vec<Vec<usize>> {
    struct St {
        index: Vec<Option<usize>>,
        low: Vec<usize>,
        on: Vec<bool>,
        stack: Vec<usize>,
        next: usize,
        out: Vec<Vec<usize>>,
    }
    fn visit(v: usize, edges: &[Vec<usize>], s: &mut St) {
        s.index[v] = Some(s.next);
        s.low[v] = s.next;
        s.next += 1;
        s.stack.push(v);
        s.on[v] = true;
        for &w in &edges[v] {
            match s.index[w] {
                None => {
                    visit(w, edges, s);
                    s.low[v] = s.low[v].min(s.low[w]);
                }
                Some(iw) if s.on[w] => s.low[v] = s.low[v].min(iw),
                _ => {}
            }
        }
        if Some(s.low[v]) == s.index[v] {
            let mut comp = Vec::new();
            loop {
                let w = s.stack.pop().expect("stack");
                s.on[w] = false;
                comp.push(w);
                if w == v {
                    break;
                }
            }
            comp.sort_unstable();
            s.out.push(comp);
        }
    }
    let mut s = St {
        index: vec![None; n],
        low: vec![0; n],
        on: vec![false; n],
        stack: Vec::new(),
        next: 0,
        out: Vec::new(),
    };
    for v in 0..n {
        if s.index[v].is_none() {
            visit(v, edges, &mut s);
        }
    }
    s.out
}

// ----- free variables, for dependency analysis ------------------------------

/// The names an expression refers to (over-approximated: bound ones too).
pub fn referenced_names(e: &Expr) -> HashSet<String> {
    let mut out = HashSet::new();
    collect_expr(e, &mut out);
    out
}

/// The names declarations refer to (over-approximated).
pub fn decls_referenced_names(ds: &[Decl]) -> HashSet<String> {
    let mut out = HashSet::new();
    ds.iter().for_each(|d| collect_decl(d, &mut out));
    out
}

fn collect_clause(c: &Clause, out: &mut HashSet<String>) {
    c.pats.iter().for_each(|p| collect_pat(p, out));
    collect_rhs(&c.rhs, out);
}

fn collect_rhs(rhs: &Rhs, out: &mut HashSet<String>) {
    rhs.wheres.iter().for_each(|d| collect_decl(d, out));
    match &rhs.body {
        Body::Plain(e) => collect_expr(e, out),
        Body::Guarded(alts) => {
            for (stmts, e) in alts {
                stmts.iter().for_each(|s| collect_stmt(s, out));
                collect_expr(e, out);
            }
        }
    }
}

fn collect_decl(d: &Decl, out: &mut HashSet<String>) {
    match d {
        Decl::Fun { clauses, .. } => clauses.iter().for_each(|c| collect_clause(c, out)),
        Decl::PatBind { pat, rhs, .. } => {
            collect_pat(pat, out);
            collect_rhs(rhs, out);
        }
        Decl::MultBind { decl, .. } => collect_decl(decl, out),
        _ => {}
    }
}

fn collect_stmt(s: &Stmt, out: &mut HashSet<String>) {
    match s {
        Stmt::Bind { pat, expr, .. } => {
            collect_pat(pat, out);
            collect_expr(expr, out);
        }
        Stmt::Let { decls, .. } => decls.iter().for_each(|d| collect_decl(d, out)),
        Stmt::Expr { expr, .. } => collect_expr(expr, out),
    }
}

fn collect_alt(a: &Alt, out: &mut HashSet<String>) {
    collect_pat(&a.pat, out);
    collect_rhs(&a.rhs, out);
}

fn collect_pat(p: &Pat, out: &mut HashSet<String>) {
    match p {
        Pat::View(e, sub, _) => {
            collect_expr(e, out);
            collect_pat(sub, out);
        }
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => ps.iter().for_each(|x| collect_pat(x, out)),
        Pat::As(_, sub, _) | Pat::Lazy(sub, _) | Pat::Bang(sub, _) | Pat::Sig(sub, _, _) | Pat::PatSyn(_, sub, _, _) => collect_pat(sub, out),
        Pat::Rec { fields, .. } => {
            for (_, s) in fields {
                if let Some(s) = s {
                    collect_pat(s, out);
                }
            }
        }
        _ => {}
    }
}

fn collect_expr(e: &Expr, out: &mut HashSet<String>) {
    match e {
        Expr::Var(q, _) => {
            out.insert(qkey(q));
        }
        Expr::IPVar(..) => {}
        Expr::Con(..) | Expr::Lit(..) | Expr::Wild(_) | Expr::Quote(_, None, _) | Expr::NameQuote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..) => {}
        Expr::Quote(_, Some(b), _) | Expr::Splice(_, b, _) => collect_expr(b, out),
        Expr::App(f, a) => {
            collect_expr(f, out);
            collect_expr(a, out);
        }
        Expr::TyApp(e, _, _) | Expr::Sig(e, _, _) | Expr::AsPat(_, e, _) | Expr::LazyPat(e, _) | Expr::BangPat(e, _) => {
            collect_expr(e, out)
        }
        Expr::ViewPat(f, p, _) => {
            collect_expr(f, out);
            collect_expr(p, out);
        }
        Expr::OrPat(alts, _) => {
            for a in alts {
                collect_expr(a, out);
            }
        }
        Expr::OpChain(items, _) => {
            for it in items {
                match it {
                    crate::syntax::ast::OpItem::Operand(x) => collect_expr(x, out),
                    crate::syntax::ast::OpItem::Op(q, _) => {
                        out.insert(qkey(q));
                    }
                    crate::syntax::ast::OpItem::Neg(_) => {}
                }
            }
        }
        Expr::Lam(pats, body, _) => {
            pats.iter().for_each(|p| collect_pat(p, out));
            collect_expr(body, out);
        }
        Expr::Let(decls, body, _) => {
            decls.iter().for_each(|d| collect_decl(d, out));
            collect_expr(body, out);
        }
        Expr::If(c, t, f, _) => {
            collect_expr(c, out);
            collect_expr(t, out);
            collect_expr(f, out);
        }
        Expr::MultiIf(alts, _) => {
            for (stmts, e) in alts {
                stmts.iter().for_each(|s| collect_stmt(s, out));
                collect_expr(e, out);
            }
        }
        Expr::Case(s, alts, _) => {
            collect_expr(s, out);
            alts.iter().for_each(|a| collect_alt(a, out));
        }
        Expr::LamCase(alts, _) => alts.iter().for_each(|a| collect_alt(a, out)),
        Expr::Do(stmts, _) | Expr::QDo(_, stmts, _) => stmts.iter().for_each(|s| collect_stmt(s, out)),
        Expr::Tuple(elems, _) => elems.iter().flatten().for_each(|x| collect_expr(x, out)),
        Expr::List(elems, _) => elems.iter().for_each(|x| collect_expr(x, out)),
        Expr::ArithSeq { from, then, to, .. } => {
            collect_expr(from, out);
            if let Some(t) = then {
                collect_expr(t, out);
            }
            if let Some(t) = to {
                collect_expr(t, out);
            }
        }
        Expr::ListComp(e, branches, _) => {
            collect_expr(e, out);
            for b in branches {
                b.iter().for_each(|s| collect_stmt(s, out));
            }
        }
        Expr::LeftSection(e, op, _) | Expr::RightSection(op, e, _) => {
            out.insert(qkey(op));
            collect_expr(e, out);
        }
        Expr::RecCon { fields, .. } => {
            for (f, v) in fields {
                match v {
                    Some(x) => collect_expr(x, out),
                    None => {
                        out.insert(f.name.clone());
                    }
                }
            }
        }
        Expr::RecUpd(e, fields, _) => {
            collect_expr(e, out);
            for (f, v) in fields {
                match v {
                    Some(x) => collect_expr(x, out),
                    None => {
                        out.insert(f.name.clone());
                    }
                }
            }
        }
        Expr::EmbType(..) => {}
    }
}

/// Names conventionally given to kind and representation variables in the libraries.
/// The type variables a source type uses in kinds: in `(t :: k)`, in the kinds of `forall`
/// binders, and as arguments of `TYPE`.
pub(super) fn kind_vars_of(t: &crate::syntax::ast::Type, in_kind: bool, out: &mut Vec<String>) {
    use crate::syntax::ast::{Type, TypeOpItem};
    match t {
        Type::Var(v, _) => {
            if in_kind && !out.contains(v) {
                out.push(v.clone());
            }
        }
        Type::App(f, x) => {
            let under_type = matches!(f.as_ref(), Type::Con(q, _) if q.name == "TYPE" || q.name == "CONSTRAINT");
            kind_vars_of(f, in_kind, out);
            kind_vars_of(x, in_kind || under_type, out);
        }
        Type::Fun(a, b) => {
            kind_vars_of(a, in_kind, out);
            kind_vars_of(b, in_kind, out);
        }
        Type::MultFun(m, a, b) => {
            kind_vars_of(m, in_kind, out);
            kind_vars_of(a, in_kind, out);
            kind_vars_of(b, in_kind, out);
        }
        Type::List(e, _) => kind_vars_of(e, in_kind, out),
        Type::Tuple(ts, _) => ts.iter().for_each(|x| kind_vars_of(x, in_kind, out)),
        Type::Forall { binders: binds, body, .. } => {
            for b in binds {
                if let Some(k) = &b.kind {
                    kind_vars_of(k, true, out);
                }
            }
            kind_vars_of(body, in_kind, out);
        }
        Type::Qual(ctx, body) => {
            ctx.iter().for_each(|x| kind_vars_of(x, in_kind, out));
            kind_vars_of(body, in_kind, out);
        }
        Type::Sig(t, k) => {
            kind_vars_of(t, in_kind, out);
            kind_vars_of(k, true, out);
        }
        Type::OpChain(items, _) => {
            for it in items {
                if let TypeOpItem::Operand(x) = it {
                    kind_vars_of(x, in_kind, out);
                }
            }
        }
        _ => {}
    }
}

/// Collects explicit variable kind annotations (`forall (m :: Method f t)` or `(m :: Method f t)`)
/// from a signature type.
pub(super) fn sig_var_kinds_of(t: &crate::syntax::ast::Type, out: &mut Vec<(String, crate::syntax::ast::Type)>) {
    use crate::syntax::ast::{Type, TypeOpItem};
    match t {
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &b.kind {
                    if !out.iter().any(|(n, _)| n == &b.name) {
                        out.push((b.name.clone(), k.clone()));
                    }
                }
            }
            sig_var_kinds_of(body, out);
        }
        Type::Qual(ctx, body) => {
            for x in ctx {
                sig_var_kinds_of(x, out);
            }
            sig_var_kinds_of(body, out);
        }
        Type::Sig(inner, k) => {
            if let Type::Var(v, _) = inner.as_ref() {
                if !out.iter().any(|(n, _)| n == v) {
                    out.push((v.clone(), k.as_ref().clone()));
                }
            }
            sig_var_kinds_of(inner, out);
        }
        Type::App(f, x) => {
            sig_var_kinds_of(f, out);
            sig_var_kinds_of(x, out);
        }
        Type::Fun(a, b) => {
            sig_var_kinds_of(a, out);
            sig_var_kinds_of(b, out);
        }
        Type::MultFun(m, a, b) => {
            sig_var_kinds_of(m, out);
            sig_var_kinds_of(a, out);
            sig_var_kinds_of(b, out);
        }
        Type::List(e, _) => sig_var_kinds_of(e, out),
        Type::Tuple(ts, _) => ts.iter().for_each(|x| sig_var_kinds_of(x, out)),
        Type::OpChain(items, _) => {
            for it in items {
                if let TypeOpItem::Operand(x) = it {
                    sig_var_kinds_of(x, out);
                }
            }
        }
        _ => {}
    }
}

fn is_kind_var_name(n: &str) -> bool {
    let digits = |rest: &str| rest.chars().all(|c| c.is_ascii_digit());
    match n.chars().next() {
        Some('k') => digits(&n[1..]),
        Some('r') => n == "rep" || n == "rr" || (n.len() > 1 && digits(&n[1..])),
        _ => false,
    }
}

/// A source span as GHC prints it: `file:line:col`, `file:line:col1-col2` on one line, and
/// `file:(line1,col1)-(line2,col2)` across lines (the end column is inclusive).
pub fn source_span(file: &str, start: Loc, end: Loc) -> String {
    if start.line == end.line {
        if start.col == end.col {
            format!("{file}:{}:{}", start.line, start.col)
        } else {
            format!("{file}:{}:{}-{}", start.line, start.col, end.col)
        }
    } else {
        format!("{file}:({},{})-({},{})", start.line, start.col, end.line, end.col)
    }
}

/// A pattern with its signed variables annotated (`Pat::Sig`).
fn annotate_pat(p: &Pat, sig: &dyn Fn(&str) -> Option<crate::syntax::ast::Type>) -> Pat {
    match p {
        Pat::Var(v, loc) => match sig(v) {
            Some(t) => Pat::Sig(Box::new(p.clone()), t, *loc),
            None => p.clone(),
        },
        Pat::Bang(inner, loc) => Pat::Bang(Box::new(annotate_pat(inner, sig)), *loc),
        Pat::Lazy(inner, loc) => Pat::Lazy(Box::new(annotate_pat(inner, sig)), *loc),
        Pat::Tuple(ps, loc) => Pat::Tuple(ps.iter().map(|x| annotate_pat(x, sig)).collect(), *loc),
        Pat::Con(q, ps, loc) => Pat::Con(q.clone(), ps.iter().map(|x| annotate_pat(x, sig)).collect(), *loc),
        other => other.clone(),
    }
}

/// Whether a type mentions a rigid type variable (an enclosing scoped one, in a signature).
pub(super) fn mentions_skolem(t: &Ty) -> bool {
    match t {
        Ty::Skol(..) => true,
        Ty::App(f, x) => mentions_skolem(f) || mentions_skolem(x),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => mentions_skolem(b) || ps.iter().any(|p| p.args.iter().any(mentions_skolem)),
        Ty::ForallVis(_, b) => mentions_skolem(b),
        _ => false,
    }
}

/// The group size (nodes, summed over the members, times the members less one) above which a
/// dictionary-abstracted recursive group is shared through a tuple instead of copied per member.
const SHARED_GROUP_MIN: usize = 4000;

/// The members of one tuple of a shared group (GHC's tuples stop at 64).
const GROUP_TUPLE_MAX: usize = 62;

/// The nodes of a Core expression.
fn core_nodes(e: &Core) -> usize {
    use crate::core::Alt;
    1 + match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => 0,
        Core::App(f, a) => core_nodes(f) + core_nodes(a),
        Core::Lam(_, b) => core_nodes(b),
        Core::Let(bs, b) => bs.iter().map(|(_, c)| core_nodes(c)).sum::<usize>() + core_nodes(b),
        Core::Case(s, _, alts) => {
            core_nodes(s)
                + alts
                    .iter()
                    .map(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => core_nodes(b),
                    })
                    .sum::<usize>()
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().map(core_nodes).sum(),
    }
}

pub(super) fn type_has_wildcard(t: &Type) -> bool {
    t.first_wildcard(true).is_some()
}

fn collect_ast_type_vars(t: &Type, out: &mut Vec<String>) {
    match t {
        Type::Var(v, _) => out.push(v.clone()),
        Type::App(f, a) | Type::Fun(f, a) | Type::Sig(f, a) => {
            collect_ast_type_vars(f, out);
            collect_ast_type_vars(a, out);
        }
        Type::MultFun(m, f, a) => {
            collect_ast_type_vars(m, out);
            collect_ast_type_vars(f, out);
            collect_ast_type_vars(a, out);
        }
        Type::List(e, _) => collect_ast_type_vars(e, out),
        Type::Tuple(ts, _) => {
            for e in ts {
                collect_ast_type_vars(e, out);
            }
        }
        Type::Qual(cs, b) => {
            for c in cs {
                collect_ast_type_vars(c, out);
            }
            collect_ast_type_vars(b, out);
        }
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &b.kind {
                    collect_ast_type_vars(k, out);
                }
            }
            collect_ast_type_vars(body, out);
        }
        Type::OpChain(items, _) => {
            for it in items {
                if let crate::syntax::ast::TypeOpItem::Operand(inner) = it {
                    collect_ast_type_vars(inner, out);
                }
            }
        }
        _ => {}
    }
}

fn collect_kind_deps(t: &Type, deps: &mut Vec<(String, String)>) {
    match t {
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &b.kind {
                    let mut kvs = Vec::new();
                    collect_ast_type_vars(k, &mut kvs);
                    for kv in kvs {
                        deps.push((b.name.clone(), kv));
                    }
                }
            }
            collect_kind_deps(body, deps);
        }
        Type::Qual(_, b) => collect_kind_deps(b, deps),
        _ => {}
    }
}

impl Checker {
    /// GHC's self-subsumption ambiguity check (`NoAllowAmbiguousTypes`):
    /// Skolemize `scheme` to rigid `skolems` with given `ctx[skolems]`, instantiate `scheme`
    /// with fresh metas `metas` and wanted `ctx[metas]`, unify `ty[metas] ~ ty[skolems]`, and
    /// solve wanteds + deferred equalities. If unification fails or any wanted / deferred equality
    /// remains unsolved (e.g., an unconstrained variable under a non-injective type family or an
    /// unreferenced constrained variable), the signature is ambiguous.
    pub(super) fn check_signature_ambiguity(&mut self, scheme: &Scheme, ast_ty: &Type, loc: Loc) -> TR<()> {
        if scheme.nvars == 0 {
            return Ok(());
        }
        // Custom type errors / Unsatisfiable constraints intentionally reject or discharge calls.
        if scheme.preds.iter().any(|p| {
            let c = super::types::unqualify(&p.class);
            c == "TypeError" || c == "Unsatisfiable"
        }) {
            return Ok(());
        }
        let mut kind_deps = Vec::new();
        collect_kind_deps(ast_ty, &mut kind_deps);
        let mut ambiguous_msg: Option<String> = None;
        let _ = self.with_speculative(|tc| {
            tc.with_recovery_scope(|tc| -> TR<()> {
                tc.loc = loc;
                tc.level += 1;
                let skolems: Vec<Ty> = (0..scheme.nvars as usize)
                    .map(|i| {
                        let name = scheme.names.get(i).map(String::as_str).unwrap_or("a");
                        tc.metas.fresh_skolem(name)
                    })
                    .collect();
                let metas: Vec<Ty> = (0..scheme.nvars as usize)
                    .map(|i| {
                        let name = scheme.names.get(i).map(String::as_str).unwrap_or("a");
                        tc.metas.fresh_named(tc.level, name)
                    })
                    .collect();
                for p in &scheme.preds {
                    let gpred = super::types::subst_gen_pred(p, &skolems);
                    let ev = tc.fresh_name("ag");
                    tc.add_given(Given { pred: gpred, ev: Core::Var(ev) });
                }
                let ty_s = subst_gen(&scheme.ty, &skolems);
                let ty_m = subst_gen(&scheme.ty, &metas);
                let mut extra_wanteds: Vec<Wanted> = Vec::new();
                if tc.unify_ambig_types(&ty_m, &ty_s, loc, &mut extra_wanteds).is_err() {
                    ambiguous_msg = Some(format!(
                        "Ambiguous type variable in signature ‘{}’\n  (Use AllowAmbiguousTypes to allow ambiguous types)",
                        tc.show_scheme(scheme),
                    ));
                    return Err(TcError { loc, msg: String::new() });
                }
                // Propagate PolyKinds kind dependencies: if `a :: k` is determined (`a_m ~ a_s`),
                // then its kind variable `k` is also determined (`k_m ~ k_s`).
                if !kind_deps.is_empty() {
                    let mut changed = true;
                    while changed {
                        changed = false;
                        for (vname, kname) in &kind_deps {
                            let Some(vi) = scheme.names.iter().position(|n| n == vname) else { continue };
                            let Some(ki) = scheme.names.iter().position(|n| n == kname) else { continue };
                            if tc.metas.prune(&metas[vi]) == skolems[vi] && tc.metas.prune(&metas[ki]) != skolems[ki] {
                                if tc.unify_at(&metas[ki], &skolems[ki]).is_ok() {
                                    changed = true;
                                }
                            }
                        }
                    }
                }
                // If every quantified variable is already uniquely determined by the body type
                // (and kind dependencies), every wanted `P[metas]` is identical to given `P[skolems]`.
                if metas.iter().enumerate().all(|(i, m)| tc.metas.prune(m) == skolems[i]) && extra_wanteds.is_empty() {
                    return Err(TcError { loc, msg: String::new() });
                }
                let mut wanteds: Vec<Wanted> = scheme
                    .preds
                    .iter()
                    .map(|p| Wanted {
                        pred: super::types::subst_gen_pred(p, &metas),
                        ev: tc.fresh_name("aw"),
                        loc,
                        origin: WantedOrigin::Other,
                    })
                    .collect();
                wanteds.extend(extra_wanteds);
                let solve_res = tc.solve(wanteds).and_then(|(binds, mut residual)| {
                    if !residual.is_empty() && !tc.coercions.is_empty() {
                        let mut progress = false;
                        for m_ty in &metas {
                            if let Ty::Meta(m) = tc.metas.prune(m_ty) {
                                if let Some(t) = tc.coercible_partner_nominal(m) {
                                    tc.metas.set_subst(m, Some(t));
                                    progress = true;
                                }
                            }
                        }
                        if progress {
                            let (_, rest) = tc.solve(residual)?;
                            residual = rest;
                        }
                    }
                    Ok((binds, residual))
                });
                match solve_res {
                    Err(_) => {
                        ambiguous_msg = Some(format!(
                            "Ambiguous type variable in signature ‘{}’\n  (Use AllowAmbiguousTypes to allow ambiguous types)",
                            tc.show_scheme(scheme),
                        ));
                    }
                    Ok((_, residual)) => {
                        if let Some(w) = residual.first() {
                            let p = tc.metas_zonk_pred(&w.pred);
                            ambiguous_msg = Some(format!(
                                "Ambiguous type variable arising from a use of ‘{}’ in type signature\n  (Use AllowAmbiguousTypes to allow ambiguous types)",
                                tc.show_pred(&p),
                            ));
                        } else {
                            let stuck = tc.deferred_eqs.iter().find(|eq| {
                                let l = tc.normalize(&eq.lhs);
                                let r = tc.normalize(&eq.rhs);
                                l.strip_kind_sig() != r.strip_kind_sig()
                            });
                            if let Some(eq) = stuck {
                                let l = tc.normalize(&eq.lhs);
                                let r = tc.normalize(&eq.rhs);
                                ambiguous_msg = Some(format!(
                                    "Couldn't match type ‘{}’ with ‘{}’\n  The type signature is ambiguous (use AllowAmbiguousTypes to allow ambiguous types)",
                                    tc.show(&l),
                                    tc.show(&r),
                                ));
                            }
                        }
                    }
                }
                // Always roll back speculative state.
                Err(TcError { loc, msg: String::new() })
            })
        });
        if let Some(msg) = ambiguous_msg {
            return Err(TcError { loc, msg });
        }
        Ok(())
    }

    fn unify_ambig_types(
        &mut self,
        a: &Ty,
        b: &Ty,
        loc: Loc,
        wanteds: &mut Vec<Wanted>,
    ) -> TR<()> {
        match (a, b) {
            (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) if i1.len() == i2.len() => {
                let inner_skols: Vec<Ty> = (0..i1.len())
                    .map(|k| self.metas.fresh_skolem(&format!("as{k}")))
                    .collect();
                let ps1: Vec<Pred> = p1.iter().map(|p| super::types::subst_bound_pred(p, i1, &inner_skols)).collect();
                let ps2: Vec<Pred> = p2.iter().map(|p| super::types::subst_bound_pred(p, i2, &inner_skols)).collect();
                if ps1.len() == ps2.len() {
                    for (q1, q2) in ps1.iter().zip(&ps2) {
                        if q1.class == q2.class && q1.args.len() == q2.args.len() {
                            for (u, v) in q1.args.iter().zip(&q2.args) {
                                let _ = self.unify_at(u, v);
                            }
                        }
                    }
                }
                for gp in ps2 {
                    let ev = self.fresh_name("ag");
                    self.add_given(Given { pred: gp, ev: Core::Var(ev) });
                }
                for wp in ps1 {
                    wanteds.push(Wanted {
                        pred: wp,
                        ev: self.fresh_name("aw"),
                        loc,
                        origin: WantedOrigin::Other,
                    });
                }
                let nb1 = super::types::subst_bound(b1, i1, &inner_skols);
                let nb2 = super::types::subst_bound(b2, i2, &inner_skols);
                self.unify_ambig_types(&nb1, &nb2, loc, wanteds)
            }
            (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) => {
                let sk = self.metas.fresh_skolem("av");
                let nb1 = super::types::subst_bound(b1, &[*i1], std::slice::from_ref(&sk));
                let nb2 = super::types::subst_bound(b2, &[*i2], std::slice::from_ref(&sk));
                self.unify_ambig_types(&nb1, &nb2, loc, wanteds)
            }
            (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) => {
                if p1.len() == p2.len() {
                    for (q1, q2) in p1.iter().zip(p2) {
                        if q1.class == q2.class && q1.args.len() == q2.args.len() {
                            for (u, v) in q1.args.iter().zip(&q2.args) {
                                let _ = self.unify_at(u, v);
                            }
                        }
                    }
                }
                for p in p2 {
                    let ev = self.fresh_name("ag");
                    self.add_given(Given { pred: p.clone(), ev: Core::Var(ev) });
                }
                for p in p1 {
                    wanteds.push(Wanted {
                        pred: p.clone(),
                        ev: self.fresh_name("aw"),
                        loc,
                        origin: WantedOrigin::Other,
                    });
                }
                self.unify_ambig_types(b1, b2, loc, wanteds)
            }
            _ => {
                if let (Some((a1, a2)), Some((b1, b2))) = (a.as_fun(), b.as_fun()) {
                    // Contravariant argument position, covariant result position.
                    self.unify_ambig_types(b1, a1, loc, wanteds)?;
                    self.unify_ambig_types(a2, b2, loc, wanteds)
                } else {
                    self.unify_at(a, b)
                }
            }
        }
    }
}
