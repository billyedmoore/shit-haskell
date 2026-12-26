//! Conversion of renamed syntactic types into checker types and schemes.

use super::types::{Pred, Scheme, Ty};
use super::{Checker, TcError, TR};
use crate::syntax::ast::{Lit, QName, Type};

/// The global name of a renamed type-level name, e.g. `Prelude.Int` or `Builtin.[]`.
pub fn global_tycon_name(q: &QName) -> String {
    match &q.qual {
        Some(m) => format!("{m}.{}", q.name),
        None => q.name.clone(),
    }
}

impl Checker {
    /// A visible type argument uses enclosing binders and its own wildcards.
    pub(super) fn visible_type_argument(&mut self, arg: &Type) -> TR<Ty> {
        let mut wildcards = Vec::new();
        if let Some((name, loc)) = arg.first_unbound_variable(|name, _| {
            if self.scoped.iter().any(|(binder, _)| binder == name)
                || self.bound_scope.iter().any(|(binder, _, _)| binder == name)
            {
                return true;
            }
            if self.named_wildcards && name.starts_with('_') {
                if !wildcards.iter().any(|wildcard| wildcard == name) {
                    wildcards.push(name.to_owned());
                }
                return true;
            }
            false
        }) {
            return Err(TcError { loc, msg: format!("Not in scope: type variable ‘{name}’") });
        }

        let mark = self.scoped.len();
        for name in wildcards {
            let wildcard = self.metas.fresh_named(self.level, &name);
            self.scoped.push((name, wildcard));
        }
        let loc = std::mem::replace(&mut self.loc, arg.loc());
        let saved_impredicative = std::mem::replace(&mut self.impredicative_types, true);
        let ty = self.convert_type(arg, &mut Vec::new());
        self.impredicative_types = saved_impredicative;
        self.scoped.truncate(mark);
        self.loc = loc;
        let ty = ty?;
        if !self.impredicative_types {
            if let Some(poly) = ty.first_polymorphic_component() {
                let what = match poly {
                    Ty::Forall(ids, _, _) if !ids.is_empty() => "polymorphic",
                    Ty::ForallVis(..) => "polymorphic",
                    _ => "qualified",
                };
                return Err(TcError {
                    loc: arg.loc(),
                    msg: format!("A {what} visible type argument requires ImpredicativeTypes"),
                });
            }
        }
        Ok(ty)
    }

    /// True if `ty` is a polymorphic/qualified value type (not a quantified constraint),
    /// which cannot appear as a type constructor/list/tuple argument without `ImpredicativeTypes`.
    fn is_impredicative_arg(&self, ty: &Ty) -> bool {
        let t = ty.strip_kind_sig();
        let is_poly = match t {
            Ty::Forall(ids, preds, _) => !ids.is_empty() || !preds.is_empty(),
            Ty::ForallVis(..) => true,
            Ty::Qual(preds, _) => !preds.is_empty(),
            _ => false,
        };
        if !is_poly {
            return false;
        }
        let mut inner = t;
        loop {
            inner = inner.strip_kind_sig();
            match inner {
                Ty::Forall(_, _, b) | Ty::ForallVis(_, b) | Ty::Qual(_, b) => inner = b,
                _ => break,
            }
        }
        let (head, args) = inner.split_apps();
        match head {
            Ty::Con(c) => !(self.env.classes.contains_key(c)
                || super::solve::is_eq_class(c)
                || c == "GHC.Types.Coercible"
                || c == "Builtin.()"
                || c.starts_with("Builtin.Tuple")
                || self.env.families.get(c).is_some_and(|f| !f.data)),
            Ty::Gen(_) | Ty::Bound(_) | Ty::Skol(..) if !args.is_empty() => false,
            _ => true,
        }
    }

    /// Converts a type. Type variables are looked up in (or appended to) `tvs`, so that
    /// the caller decides how they are quantified.
    pub fn convert_type(&mut self, t: &Type, tvs: &mut Vec<String>) -> TR<Ty> {
        Ok(match t {
            Type::Var(name, _) => {
                if let Some((_, id, kind)) = self.bound_scope.iter().rev().find(|(n, _, _)| n == name) {
                    return Ok(match kind {
                        Some(k) => Ty::kind_sig(Ty::Bound(*id), k.clone()),
                        None => Ty::Bound(*id),
                    });
                }
                if let Some((_, t)) = self.scoped.iter().rev().find(|(n, _)| n == name) {
                    return Ok(t.clone());
                }
                Ty::Gen(tvar_index(tvs, name))
            }
            Type::Con(q, _) => self.apply_synonym(&global_tycon_name(q), &[], tvs)?,
            Type::App(..) => {
                // Collect the application spine so that synonyms see all their arguments.
                let mut args = Vec::new();
                let mut head = t;
                while let Type::App(f, a) = head {
                    args.push(a.as_ref());
                    head = f;
                }
                args.reverse();
                // A variable head is met first: quantified variables are ordered left to right
                // (`requiringDict :: (c a => r) -> ..` takes `@c` first, barbies' `bpureC`).
                let var_head = match head {
                    Type::Var(..) => Some(self.convert_type(head, tvs)?),
                    _ => None,
                };
                let mut arg_tys = Vec::with_capacity(args.len());
                for a in &args {
                    arg_tys.push(self.convert_type(a, tvs)?);
                }
                if !self.impredicative_types {
                    let allow_poly_args = match head {
                        Type::Con(q, _) => {
                            let name = global_tycon_name(q);
                            name == super::types::ARROW
                                || name == super::types::FUN
                                || self.env.synonyms.contains_key(&name)
                        }
                        _ => false,
                    };
                    if !allow_poly_args {
                        for (a_ast, a_ty) in args.iter().zip(&arg_tys) {
                            if self.is_impredicative_arg(a_ty) {
                                return Err(TcError {
                                    loc: a_ast.loc(),
                                    msg: "Illegal polymorphic type in type argument\nEnable ImpredicativeTypes to permit impredicative polymorphism.".into(),
                                });
                            }
                        }
                    }
                }
                if let Some(h) = var_head {
                    return Ok(Ty::apps(h, arg_tys));
                }
                match head {
                    // GHC's arrow `FUN m a b`: canonicalise `FUN 'Many` to `ARROW`, preserving
                    // non-`Many` multiplicities (`'One`, multiplicity variables, etc.).
                    Type::Con(q, _) if global_tycon_name(q) == super::types::FUN && !arg_tys.is_empty() => {
                        if arg_tys[0].is_mult_many() {
                            Ty::apps(Ty::con(super::types::ARROW), arg_tys[1..].to_vec())
                        } else {
                            Ty::apps(Ty::con(super::types::FUN), arg_tys)
                        }
                    }
                    Type::Con(q, _) => self.apply_synonym(&global_tycon_name(q), &arg_tys, tvs)?,
                    other => {
                        let h = self.convert_type(other, tvs)?;
                        Ty::apps(h, arg_tys)
                    }
                }
            }
            Type::Fun(a, b) => Ty::fun(self.convert_type(a, tvs)?, self.convert_type(b, tvs)?),
            Type::MultFun(m, a, b) => {
                let a = self.convert_type(a, tvs)?;
                let m = self.convert_type(m, tvs)?;
                let b = self.convert_type(b, tvs)?;
                Ty::mult_fun(m, a, b)
            }
            Type::List(e, loc) => {
                let et = self.convert_type(e, tvs)?;
                if !self.impredicative_types && self.is_impredicative_arg(&et) {
                    return Err(TcError {
                        loc: *loc,
                        msg: "Illegal polymorphic type in list element type\nEnable ImpredicativeTypes to permit impredicative polymorphism.".into(),
                    });
                }
                Ty::list(et)
            }
            Type::Tuple(ts, loc) => {
                let mut elems = Vec::with_capacity(ts.len());
                for x in ts {
                    let et = self.convert_type(x, tvs)?;
                    if !self.impredicative_types && self.is_impredicative_arg(&et) {
                        return Err(TcError {
                            loc: *loc,
                            msg: "Illegal polymorphic type in tuple element type\nEnable ImpredicativeTypes to permit impredicative polymorphism.".into(),
                        });
                    }
                    elems.push(et);
                }
                Ty::tuple(elems)
            }
            Type::Sig(t, kind) => {
                let inner = self.convert_type(t, tvs)?;
                if !matches!(t.as_ref(), Type::Var(..))
                    && (is_applied_data_kind(kind) || matches!(kind.as_ref(), Type::Fun(..)))
                {
                    let k = self.convert_type(kind, tvs)?;
                    Ty::kind_sig(inner, k)
                } else {
                    inner
                }
            }
            Type::Lit(l, _) => Ty::Con(match l {
                Lit::Int(s) => format!("#{s}"),
                Lit::Str(s) => format!("#{s:?}"),
                Lit::Char(c) => format!("#{c:?}"),
                Lit::Frac(s) => format!("#{s}"),
                Lit::Prim(p) => format!("#{p:?}"),
            }),
            Type::Wild(_) | Type::Splice(..) => self.meta(),
            // A nested forall is approximated by quantifying its variables at the
            // enclosing signature. This accepts rank-N programs whose uses are
            // instantiation-compatible, such as `runST`, without checking them rank-N.
            Type::Forall { binders, body, visible, .. } => {
                // A nested polymorphic type (or visible dependent forall): its variables are bound here, not by the signature.
                let mut ids = Vec::with_capacity(binders.len());
                let mark = self.bound_scope.len();
                for b in binders {
                    let kind_ty = match &b.kind {
                        Some(k) if is_applied_data_kind(k) => match self.convert_type(k, tvs) {
                            Ok(kt) => Some(kt),
                            Err(e) => {
                                self.bound_scope.truncate(mark);
                                return Err(e);
                            }
                        },
                        _ => None,
                    };
                    self.bound_counter += 1;
                    ids.push(self.bound_counter);
                    self.metas.bound_names.insert(self.bound_counter, b.name.clone());
                    self.bound_scope.push((b.name.clone(), self.bound_counter, kind_ty));
                }
                let inner = self.convert_type(body, tvs);
                self.bound_scope.truncate(mark);
                let inner = inner?;
                if *visible {
                    ids.into_iter().rev().fold(inner, |acc, id| Ty::ForallVis(id, std::rc::Rc::new(acc)))
                } else {
                    match inner {
                        Ty::Qual(preds, t) => Ty::Forall(ids, preds, t),
                        other => Ty::Forall(ids, Vec::new(), std::rc::Rc::new(other)),
                    }
                }
            }
            // A constrained type nested in a signature (rank-N): see `Ty::Qual`.
            Type::Qual(ctx, body) => {
                let mut preds = Vec::with_capacity(ctx.len());
                for c in ctx {
                    preds.extend(self.convert_context_item(c, tvs)?);
                }
                let body = self.convert_type(body, tvs)?;
                match body {
                    Ty::Qual(more, inner) => {
                        preds.extend(more);
                        if preds.is_empty() {
                            (*inner).clone()
                        } else {
                            Ty::Qual(preds, inner)
                        }
                    }
                    other => {
                        if preds.is_empty() {
                            other
                        } else {
                            Ty::Qual(preds, std::rc::Rc::new(other))
                        }
                    }
                }
            }
            Type::OpChain(..) => return self.err("internal: unresolved type operator"),
        })
    }

    /// Expands a type synonym when fully applied; otherwise builds the application.
    pub(super) fn apply_synonym(&mut self, name: &str, args: &[Ty], _tvs: &mut Vec<String>) -> TR<Ty> {
        // GHC.Types defines `(->)` as `FUN 'Many`; here it is the built-in arrow.
        if name == "GHC.Types.->" {
            return Ok(Ty::apps(Ty::con(super::types::ARROW), args.to_vec()));
        }
        if let Some(commas) = name.strip_prefix("Builtin.(#").and_then(|s| s.strip_suffix("#)")) {
            if !commas.is_empty() && commas.bytes().all(|b| b == b',') {
                return Ok(Ty::apps(Ty::Con(Ty::tuple_con(commas.len() + 1)), args.to_vec()));
            }
        }
        if let Some(syn) = self.env.synonyms.get(name).cloned() {
            let n = syn.nparams as usize;
            if args.len() >= n {
                let expanded = super::types::subst_gen(&syn.rhs, &args[..n]);
                let expanded = Ty::apps(expanded, args[n..].to_vec());
                // LiberalTypeSynonyms: an unsaturated synonym passed as an argument
                // (`Traversal_ WithCommonOptions`) may be saturated by the expansion.
                if self.liberal_type_synonyms && args[..n].iter().any(|a| self.mentions_synonym(a)) {
                    return Ok(self.expand_saturated(&expanded, 0));
                }
                return Ok(expanded);
            }
            if !self.liberal_type_synonyms {
                let plural = if n == 1 { "" } else { "s" };
                return self.err(format!(
                    "The type synonym ‘{}’ should have {n} argument{plural}, but has been given {}",
                    super::types::unqualify(name),
                    args.len()
                ));
            }
        }
        Ok(Ty::apps(Ty::Con(name.to_string()), args.to_vec()))
    }

    fn mentions_synonym(&self, t: &Ty) -> bool {
        match t {
            Ty::Con(n) => self.env.synonyms.contains_key(n),
            Ty::App(f, a) => self.mentions_synonym(f) || self.mentions_synonym(a),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                ps.iter().any(|p| p.args.iter().any(|a| self.mentions_synonym(a))) || self.mentions_synonym(b)
            }
            Ty::ForallVis(_, b) => self.mentions_synonym(b),
            _ => false,
        }
    }

    /// Expands every fully applied synonym in a type.
    fn expand_saturated(&self, t: &Ty, depth: usize) -> Ty {
        let preds = |ps: &Vec<Pred>| -> Vec<Pred> {
            ps.iter()
                .map(|p| Pred { class: p.class.clone(), args: p.args.iter().map(|a| self.expand_saturated(a, depth)).collect() })
                .collect()
        };
        match t {
            Ty::App(..) | Ty::Con(_) => {
                let (head, args) = t.split_apps();
                let args: Vec<Ty> = args.into_iter().map(|a| self.expand_saturated(a, depth)).collect();
                if let Ty::Con(name) = head {
                    if let Some(syn) = self.env.synonyms.get(name) {
                        let n = syn.nparams as usize;
                        if args.len() >= n && depth < 64 {
                            let e = Ty::apps(super::types::subst_gen(&syn.rhs, &args[..n]), args[n..].to_vec());
                            return self.expand_saturated(&e, depth + 1);
                        }
                    }
                }
                Ty::apps(head.clone(), args)
            }
            Ty::Qual(ps, b) => Ty::Qual(preds(ps), std::rc::Rc::new(self.expand_saturated(b, depth))),
            Ty::Forall(ids, ps, b) => Ty::Forall(ids.clone(), preds(ps), std::rc::Rc::new(self.expand_saturated(b, depth))),
            Ty::ForallVis(id, b) => Ty::ForallVis(*id, std::rc::Rc::new(self.expand_saturated(b, depth))),
            other => other.clone(),
        }
    }

    /// Converts one item of a context into predicates: a class constraint, an implicit
    /// parameter, or a constraint synonym, which may stand for several.
    pub fn convert_context_item(&mut self, t: &Type, tvs: &mut Vec<String>) -> TR<Vec<Pred>> {
        // QuantifiedConstraints: `forall x. ctx => C t` or `ctx => C t` in a context is a
        // predicate holding that polymorphic/implication type (see `solve::QUANTIFIED_CLASS`).
        if let Type::Forall { .. } | Type::Qual(..) = t {
            let ty = match self.convert_type(t, tvs)? {
                f @ Ty::Forall(..) => f,
                Ty::Qual(preds, body) => Ty::Forall(Vec::new(), preds, body),
                other => Ty::Forall(Vec::new(), Vec::new(), std::rc::Rc::new(other)),
            };
            return Ok(vec![Pred { class: super::solve::QUANTIFIED_CLASS.to_string(), args: vec![ty] }]);
        }
        let mut head = t;
        while let Type::App(f, _) = head {
            head = f;
        }
        let synonym = matches!(head, Type::Con(q, _) if !q.name.starts_with('?') && self.env.synonyms.contains_key(&global_tycon_name(q)));
        let preds = if synonym {
            ty_to_preds(&self.convert_type(t, tvs)?)
        } else {
            vec![self.convert_pred(t, tvs)?]
        };
        for pred in &preds {
            if pred.class != "Builtin.()" && self.env.data_decls.contains_key(&pred.class) {
                return Err(TcError {
                    loc: t.loc(),
                    msg: format!("Expected a constraint, but ‘{}’ is a type", self.show_pred(pred)),
                });
            }
            if let Some(info) = self.class(&pred.class) {
                if pred.args.len() != info.nparams as usize {
                    let n = info.nparams;
                    let plural = if n == 1 { "" } else { "s" };
                    return Err(TcError {
                        loc: t.loc(),
                        msg: format!(
                            "Class ‘{}’ expects {n} type argument{plural}, but has been given {}",
                            super::types::unqualify(&pred.class), pred.args.len()
                        ),
                    });
                }
            }
        }
        Ok(preds)
    }

    /// Converts a context item such as `Show a` into a predicate.
    pub fn convert_pred(&mut self, t: &Type, tvs: &mut Vec<String>) -> TR<Pred> {
        let mut args = Vec::new();
        let mut head = t;
        while let Type::App(f, a) = head {
            args.push(a.as_ref());
            head = f;
        }
        args.reverse();
        let class = match head {
            // ImplicitParams: `?x t` is the constraint named by the parameter.
            Type::Con(q, _) if q.name.starts_with('?') => q.name.clone(),
            Type::Con(q, _) => global_tycon_name(q),
            // ConstraintKinds: a constraint variable `c` (or `c a`) is a predicate on its type.
            Type::Var(..) => {
                let ty = self.convert_type(t, tvs)?;
                return Ok(Pred { class: CONSTRAINT_VAR.to_string(), args: vec![ty] });
            }
            _ => return self.err("Malformed class constraint"),
        };
        let mut tys = Vec::with_capacity(args.len());
        for a in args {
            tys.push(self.convert_type(a, tvs)?);
        }
        Ok(Pred { class, args: tys })
    }

    /// Splits a signature into its predicates and body, collecting type variables.
    pub fn sig_parts(&mut self, t: &Type, tvs: &mut Vec<String>) -> TR<(Vec<Pred>, Ty)> {
        // A signature's own `forall` binds its variables afresh: an enclosing scoped variable of
        // the same name (`go :: forall p. ..` inside `f :: forall p. ..`) is shadowed.
        let saved = self.scoped.clone();
        let r = self.sig_parts_in(t, tvs);
        self.scoped = saved;
        r
    }

    fn sig_parts_in(&mut self, t: &Type, tvs: &mut Vec<String>) -> TR<(Vec<Pred>, Ty)> {
        let mut preds = Vec::new();
        let mut cur = t;
        loop {
            match cur {
                Type::Forall { binders, body, visible: false, .. } => {
                    self.scoped.retain(|(n, _)| !binders.iter().any(|b| b.name == *n));
                    for b in binders {
                        tvar_index(tvs, &b.name);
                    }
                    for b in binders {
                        if let Some(k) = &b.kind {
                            if is_applied_data_kind(k) {
                                let idx = tvar_index(tvs, &b.name);
                                let kt = self.convert_type(k, tvs)?;
                                self.scoped.push((b.name.clone(), Ty::kind_sig(Ty::Gen(idx), kt)));
                            }
                        }
                    }
                    cur = body;
                }
                Type::Qual(ctx, body) => {
                    for c in ctx {
                        preds.extend(self.convert_context_item(c, tvs)?);
                    }
                    cur = body;
                }
                other => {
                    let ty = self.convert_type(other, tvs)?;
                    return Ok((preds, ty));
                }
            }
        }
    }

    pub(super) fn check_signature_scope(&self, t: &Type, fixed: &[String]) -> TR<()> {
        if matches!(t, Type::Forall { parenthesized: false, visible: false, .. }) {
            let in_scope = |name: &str, outer_binder_kind: bool| {
                fixed.iter().any(|binder| binder == name)
                    || self.scoped.iter().any(|(binder, _)| binder == name)
                    || self.bound_scope.iter().any(|(binder, _, _)| binder == name)
                    || (self.named_wildcards && !outer_binder_kind && name.starts_with('_'))
            };
            if let Some((name, loc)) = t.first_unbound_variable(in_scope) {
                return Err(TcError {
                    loc,
                    msg: format!("Not in scope: type variable ‘{name}’\nBind it before using it in this explicitly quantified type."),
                });
            }
        }
        Ok(())
    }

    /// The scheme of a signature. Free type variables are quantified in order of appearance.
    pub fn sig_scheme(&mut self, t: &Type, fixed: &[String]) -> TR<Scheme> {
        self.check_signature_scope(t, fixed)?;
        let mut tvs: Vec<String> = fixed.to_vec();
        let (preds, ty) = self.sig_parts(t, &mut tvs)?;
        let lifted_vars = if self.module == "GHC.Prim" {
            Vec::new()
        } else {
            compute_lifted_sig_vars(t, &tvs, fixed.len(), &self.kinds.tycons)
        };
        Ok(Scheme {
            nvars: tvs.len() as u32,
            visible: visible_signature_vars(t, &tvs, fixed.len()),
            names: tvs,
            preds,
            ty,
            lifted_vars,
        })
    }
}

fn is_lifted_type_kind_ast(k: &Type) -> bool {
    match k {
        Type::Con(q, _) => matches!(q.name.as_str(), "*" | "Type"),
        _ => false,
    }
}

fn collect_ast_type_vars(t: &Type, out: &mut std::collections::HashSet<String>) {
    match t {
        Type::Var(v, _) => { out.insert(v.clone()); }
        Type::App(f, a) | Type::Fun(f, a) => {
            collect_ast_type_vars(f, out);
            collect_ast_type_vars(a, out);
        }
        Type::MultFun(m, a, b) => {
            collect_ast_type_vars(m, out);
            collect_ast_type_vars(a, out);
            collect_ast_type_vars(b, out);
        }
        Type::List(x, _) => collect_ast_type_vars(x, out),
        Type::Tuple(xs, _) => {
            for x in xs { collect_ast_type_vars(x, out); }
        }
        Type::Sig(a, k) => {
            collect_ast_type_vars(a, out);
            collect_ast_type_vars(k, out);
        }
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &b.kind { collect_ast_type_vars(k, out); }
            }
            collect_ast_type_vars(body, out);
        }
        Type::Qual(ctx, body) => {
            for c in ctx { collect_ast_type_vars(c, out); }
            collect_ast_type_vars(body, out);
        }
        Type::OpChain(items, _) => {
            for item in items {
                if let crate::syntax::ast::TypeOpItem::Operand(x) = item {
                    collect_ast_type_vars(x, out);
                }
            }
        }
        _ => {}
    }
}

fn tycon_params_all_star(name: &str, tycons: &super::env::EnvMap<super::kinds::Kind>) -> bool {
    let Some(mut k) = tycons.get(name).cloned() else { return false };
    while let super::kinds::Kind::Forall(_, body) = k {
        k = (*body).clone();
    }
    while let super::kinds::Kind::Arr(arg, res) = k {
        if !matches!(*arg, super::kinds::Kind::Star) {
            return false;
        }
        k = (*res).clone();
    }
    true
}

fn compute_lifted_sig_vars(
    t: &Type,
    tvs: &[String],
    fixed: usize,
    tycons: &super::env::EnvMap<super::kinds::Kind>,
) -> Vec<u32> {
    let mut arrow_vars = std::collections::HashSet::new();
    let mut unsafe_vars = std::collections::HashSet::new();
    fn mark_ctx(
        c: &Type,
        unsafe_vars: &mut std::collections::HashSet<String>,
        tycons: &super::env::EnvMap<super::kinds::Kind>,
    ) {
        let mut head = c;
        let mut args = Vec::new();
        while let Type::App(f, a) = head {
            args.push(a.as_ref());
            head = f;
        }
        match head {
            Type::Con(q, _) => {
                let key = global_tycon_name(q);
                let safe = !matches!(
                    q.name.as_str(),
                    "~" | "~~" | "~#" | "Coercible" | "Typeable" | "KnownNat" | "KnownSymbol" | "KnownChar"
                ) && tycon_params_all_star(&key, tycons);
                if !safe {
                    for a in args { collect_ast_type_vars(a, unsafe_vars); }
                }
            }
            _ => collect_ast_type_vars(c, unsafe_vars),
        }
    }
    fn walk(
        t: &Type,
        in_arrow: bool,
        arrow_vars: &mut std::collections::HashSet<String>,
        unsafe_vars: &mut std::collections::HashSet<String>,
        tycons: &super::env::EnvMap<super::kinds::Kind>,
    ) {
        match t {
            Type::Var(v, _) => {
                if in_arrow { arrow_vars.insert(v.clone()); }
            }
            Type::Fun(a, b) => {
                walk(a, true, arrow_vars, unsafe_vars, tycons);
                walk(b, true, arrow_vars, unsafe_vars, tycons);
            }
            Type::MultFun(m, a, b) => {
                collect_ast_type_vars(m, unsafe_vars);
                walk(a, true, arrow_vars, unsafe_vars, tycons);
                walk(b, true, arrow_vars, unsafe_vars, tycons);
            }
            Type::List(x, _) => walk(x, true, arrow_vars, unsafe_vars, tycons),
            Type::Tuple(xs, _) => {
                for x in xs { walk(x, true, arrow_vars, unsafe_vars, tycons); }
            }
            Type::Sig(a, k) => {
                collect_ast_type_vars(a, unsafe_vars);
                collect_ast_type_vars(k, unsafe_vars);
            }
            Type::Forall { binders, body, .. } => {
                for b in binders {
                    if let Some(k) = &b.kind {
                        if !is_lifted_type_kind_ast(k) {
                            unsafe_vars.insert(b.name.clone());
                        }
                        collect_ast_type_vars(k, unsafe_vars);
                    }
                }
                walk(body, in_arrow, arrow_vars, unsafe_vars, tycons);
            }
            Type::Qual(ctx, body) => {
                for c in ctx { mark_ctx(c, unsafe_vars, tycons); }
                walk(body, in_arrow, arrow_vars, unsafe_vars, tycons);
            }
            Type::App(..) => {
                let mut head = t;
                let mut args = Vec::new();
                while let Type::App(f, a) = head {
                    args.push(a.as_ref());
                    head = f;
                }
                args.reverse();
                match head {
                    Type::Con(q, _) if q.name == "->" => {
                        for a in args { walk(a, true, arrow_vars, unsafe_vars, tycons); }
                    }
                    Type::Con(q, _) if q.name == "FUN" => {
                        if let Some((m, rest)) = args.split_first() {
                            collect_ast_type_vars(m, unsafe_vars);
                            for a in rest { walk(a, true, arrow_vars, unsafe_vars, tycons); }
                        }
                    }
                    Type::Con(q, _) => {
                        let key = global_tycon_name(q);
                        let rep_poly = q.name.starts_with("(#")
                            || matches!(
                                q.name.as_str(),
                                "Proxy" | "Typeable" | "TypeRep" | "TYPE" | "CONSTRAINT"
                                    | "~" | "~~" | "~#" | "Coercible" | "SRuntimeRep"
                            )
                            || !tycon_params_all_star(&key, tycons);
                        if rep_poly {
                            for a in args { collect_ast_type_vars(a, unsafe_vars); }
                        } else {
                            for a in args { walk(a, false, arrow_vars, unsafe_vars, tycons); }
                        }
                    }
                    _ => {
                        collect_ast_type_vars(head, unsafe_vars);
                        for a in args { collect_ast_type_vars(a, unsafe_vars); }
                    }
                }
            }
            Type::OpChain(items, _) => {
                for item in items {
                    if let crate::syntax::ast::TypeOpItem::Operand(x) = item {
                        collect_ast_type_vars(x, unsafe_vars);
                    }
                }
            }
            _ => {}
        }
    }
    walk(t, false, &mut arrow_vars, &mut unsafe_vars, tycons);
    (fixed..tvs.len())
        .filter(|&i| arrow_vars.contains(&tvs[i]) && !unsafe_vars.contains(&tvs[i]))
        .map(|i| i as u32)
        .collect()
}

/// Quantified variables introduced by a signature can be supplied unless braced.
pub(super) fn visible_signature_vars(t: &Type, vars: &[String], fixed: usize) -> Vec<u32> {
    let mut inferred = Vec::new();
    let mut current = t;
    loop {
        match current {
            Type::Forall { binders, body, visible: false, .. } => {
                inferred.extend(binders.iter().filter(|binder| binder.inferred).map(|binder| &binder.name));
                current = body;
            }
            Type::Qual(_, body) => current = body,
            _ => break,
        }
    }
    vars.iter().enumerate().filter_map(|(index, name)| {
        (index < fixed || !inferred.contains(&name)).then_some(index as u32)
    }).collect()
}

/// The index of a type variable name, appending it if new.
pub fn tvar_index(tvs: &mut Vec<String>, name: &str) -> u32 {
    if let Some(i) = tvs.iter().position(|n| n == name) {
        return i as u32;
    }
    tvs.push(name.to_string());
    (tvs.len() - 1) as u32
}

/// The predicates of a converted constraint type: a class application, a tuple of
/// constraints, or nothing for `()`.
pub fn ty_to_preds(t: &Ty) -> Vec<Pred> {
    let t = t.strip_kind_sig();
    let (head, args) = t.split_apps();
    match head {
        Ty::Con(c) if c == "()" || c == "Builtin.()" => Vec::new(),
        Ty::Con(c) if super::types::tuple_arity(c) == Some(args.len()) && args.len() >= 2 => {
            args.iter().flat_map(|a| ty_to_preds(a)).collect()
        }
        Ty::Con(c) => vec![Pred { class: c.clone(), args: args.into_iter().cloned().collect() }],
        Ty::Forall(..) => vec![Pred {
            class: super::solve::QUANTIFIED_CLASS.into(),
            args: vec![t.clone()],
        }],
        Ty::Qual(ps, b) => vec![Pred {
            class: super::solve::QUANTIFIED_CLASS.into(),
            args: vec![Ty::Forall(Vec::new(), ps.clone(), b.clone())],
        }],
        _ => vec![Pred {
            class: CONSTRAINT_VAR.into(),
            args: vec![t.clone()],
        }],
    }
}

/// The class name of a predicate that is a constraint variable (see `convert_pred`).
pub const CONSTRAINT_VAR: &str = "%constraint";

/// Whether `k` is a concrete applied data kind (e.g. `Method f Request`), excluding `TYPE r`.
pub(super) fn is_applied_data_kind(k: &Type) -> bool {
    let Type::App(..) = k else { return false };
    let mut cur = k;
    while let Type::App(f, _) = cur {
        cur = f;
    }
    matches!(cur, Type::Con(q, _) if !matches!(q.name.as_str(), "TYPE" | "CONSTRAINT" | "Type" | "Constraint"))
}
