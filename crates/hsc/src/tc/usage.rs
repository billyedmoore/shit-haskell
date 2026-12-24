//! Multiplicity and linear usage tracking (`LinearTypes`, GHC 9.12.2 semantics).
//!
//! Usage counts form a semiring over `{Zero, Join(ms), Many}` where `Join([])` is `One`
//! (`GHC.Types.'One`) and `Join([m1, m2, ...])` is the join `m1 ⊔ m2 ⊔ ...` of multiplicity
//! terms (skolems, metas, or type-family applications of kind `Multiplicity`).
//!
//! On the 99.9% non-linear fast path (`Checker::usage_depth == 0`), no `UsageEnv` maps or
//! `PatUsageTree`s are allocated.

use std::collections::HashMap;

use crate::syntax::ast::Loc;

use super::types::{Metas, Ty, MULT_MANY, MULT_ONE};
use super::{Checker, TcError, TR};

/// Multiplicity usage of a single local variable.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Usage {
    /// Not used at all.
    Zero,
    /// Join of multiplicity factors (`[]` denotes `'One`).
    Join(Vec<Ty>),
    /// Used unrestrictedly (`'Many`, including `1 + 1`).
    Many,
}

impl Usage {
    /// Linear usage (`'One`).
    pub fn one() -> Self {
        Self::Join(Vec::new())
    }

    /// Converts a multiplicity `Ty` to a `Usage`.
    pub fn from_mult(metas: &Metas, m: &Ty) -> Self {
        let p = metas.prune(m);
        if p.is_mult_one() {
            Self::one()
        } else if p.is_mult_many() {
            Self::Many
        } else {
            Self::Join(vec![p])
        }
    }

    /// Sequential / additive combination (`u1 + u2`): using a variable in both subexpressions.
    pub fn add(a: Self, b: Self) -> Self {
        match (a, b) {
            (Self::Zero, u) | (u, Self::Zero) => u,
            // Any two non-zero usages sum to `Many`.
            _ => Self::Many,
        }
    }

    /// Branch supremum (`u1 ⊔ u2`): used in one branch of `case`/`if`/clauses.
    pub fn sup(a: Self, b: Self) -> Self {
        match (a, b) {
            (Self::Zero, Self::Zero) => Self::Zero,
            (Self::Zero, _) | (_, Self::Zero) => Self::Many,
            (Self::Many, _) | (_, Self::Many) => Self::Many,
            (Self::Join(mut xs), Self::Join(ys)) => {
                for y in ys {
                    if !xs.contains(&y) {
                        xs.push(y);
                    }
                }
                Self::Join(xs)
            }
        }
    }

    /// Multiplicative scaling (`factor * u`).
    /// On non-zero multiplicities `{One, Many}`, `*` coincides with `⊔`.
    pub fn scale(factor: &Self, u: &Self) -> Self {
        match (factor, u) {
            (Self::Zero, _) | (_, Self::Zero) => Self::Zero,
            (Self::Many, _) | (_, Self::Many) => Self::Many,
            (Self::Join(xs), Self::Join(ys)) => {
                let mut out = xs.clone();
                for y in ys {
                    if !out.contains(y) {
                        out.push(y.clone());
                    }
                }
                Self::Join(out)
            }
        }
    }

    /// Whether this usage is identically `'One`.
    pub fn is_one(&self) -> bool {
        matches!(self, Self::Join(ms) if ms.is_empty())
    }
}

/// Usage environment mapping local variable keys to their accumulated usages.
///
/// When `bottom == true` (from an empty `case v of {}`), any variable absent from `map`
/// has usage `Bottom` (which satisfies every multiplicity constraint).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct UsageEnv {
    pub map: HashMap<String, Usage>,
    pub bottom: bool,
}

impl UsageEnv {
    pub fn empty() -> Self {
        Self {
            map: HashMap::new(),
            bottom: false,
        }
    }

    pub fn bottom() -> Self {
        Self {
            map: HashMap::new(),
            bottom: true,
        }
    }

    /// Records a single (`One`) occurrence of `var`.
    pub fn add_one(&mut self, var: &str) {
        if let Some(u) = self.map.get_mut(var) {
            *u = Usage::add(u.clone(), Usage::one());
        } else {
            self.map.insert(var.to_string(), Usage::one());
        }
    }

    /// Adds `other` into `self` (`self = self + other`).
    pub fn add_assign(&mut self, other: Self) {
        self.bottom = self.bottom || other.bottom;
        for (k, u) in other.map {
            if let Some(existing) = self.map.get_mut(&k) {
                *existing = Usage::add(existing.clone(), u);
            } else {
                self.map.insert(k, u);
            }
        }
    }

    /// Scales every entry in `self` by `factor`.
    pub fn scale_by(&mut self, factor: &Usage) {
        match factor {
            Usage::Zero => {
                self.map.clear();
                self.bottom = false;
            }
            Usage::Join(ms) if ms.is_empty() => {
                // Scaling by `One` is the identity (preserves `bottom`).
            }
            Usage::Many | Usage::Join(_) => {
                // Scaling by `Many` or a multiplicity variable cannot guarantee evaluation of `bottom`.
                self.bottom = false;
                for u in self.map.values_mut() {
                    *u = Usage::scale(factor, u);
                }
            }
        }
    }

    /// Scales `self` by a multiplicity `Ty`.
    pub fn scale_by_ty(&mut self, metas: &Metas, mult: &Ty) {
        let factor = Usage::from_mult(metas, mult);
        self.scale_by(&factor);
    }

    /// Branch supremum (`a ⊔ b`), respecting `Bottom`.
    pub fn sup(a: Self, mut b: Self) -> Self {
        let mut out = HashMap::with_capacity(a.map.len().max(b.map.len()));
        for (k, ua) in a.map {
            if let Some(ub) = b.map.remove(&k) {
                out.insert(k, Usage::sup(ua, ub));
            } else if b.bottom {
                // sup(ua, Bottom) = ua
                out.insert(k, ua);
            } else {
                // sup(ua, Zero)
                let s = Usage::sup(ua, Usage::Zero);
                if s != Usage::Zero {
                    out.insert(k, s);
                }
            }
        }
        for (k, ub) in b.map {
            if a.bottom {
                // sup(Bottom, ub) = ub
                out.insert(k, ub);
            } else {
                let s = Usage::sup(Usage::Zero, ub);
                if s != Usage::Zero {
                    out.insert(k, s);
                }
            }
        }
        Self {
            map: out,
            bottom: a.bottom && b.bottom,
        }
    }

    /// Removes `var` from `self`, returning `None` for `Bottom` and `Some(Usage::Zero)` if absent.
    pub fn take_var(&mut self, var: &str) -> Option<Usage> {
        match self.map.remove(var) {
            Some(u) => Some(u),
            None if self.bottom => None,
            None => Some(Usage::Zero),
        }
    }

    /// Removes `var` without inspecting its usage (for unrestricted binders).
    pub fn remove_vars(&mut self, vars: &[String]) {
        for v in vars {
            self.map.remove(v);
        }
    }

    /// Collects all unsolved meta IDs referenced inside `Usage::Join` entries of `self`.
    pub fn collect_mult_metas(&self, metas: &Metas, out: &mut Vec<u32>) {
        for u in self.map.values() {
            if let Usage::Join(terms) = u {
                for t in terms {
                    metas.free_metas(t, out);
                }
            }
        }
    }
}

/// Usage tree mirroring a checked pattern, used to compute the usage demanded on the
/// matched scrutinee / parameter from the body's `UsageEnv`.
#[derive(Clone, Debug)]
pub enum PatUsageTree {
    /// Simple variable pattern `x`.
    Var { name: String, loc: Loc },
    /// Wildcard pattern `_` (always demands `Many`, even on `Bottom`).
    Wild { loc: Loc },
    /// Pattern that always demands `Many` (literals, as-patterns `x@p`, lazy `~p`),
    /// along with all variable keys bound inside it so they are removed from the body env.
    Many { bound: Vec<String>, loc: Loc },
    /// Bang pattern `!p` (same multiplicity behavior as `p`).
    Bang { inner: Box<PatUsageTree>, loc: Loc },
    /// Constructor / tuple / list / record pattern with `(field_mult, sub_tree)` pairs.
    Con {
        fields: Vec<(Ty, PatUsageTree)>,
        loc: Loc,
    },
    /// View pattern `e -> sub` where `e :: a %mult -> b`.
    View {
        mult: Ty,
        inner: Box<PatUsageTree>,
        loc: Loc,
    },
}

impl PatUsageTree {
    pub fn loc(&self) -> Loc {
        match self {
            Self::Var { loc, .. }
            | Self::Wild { loc }
            | Self::Many { loc, .. }
            | Self::Bang { loc, .. }
            | Self::Con { loc, .. }
            | Self::View { loc, .. } => *loc,
        }
    }

    /// Primary variable name for diagnostic messages, if this is a plain (or banged) variable.
    pub fn binder_name(&self) -> Option<&str> {
        match self {
            Self::Var { name, .. } => Some(name.as_str()),
            Self::Bang { inner, .. } => inner.binder_name(),
            _ => None,
        }
    }

    /// Collects every variable key bound by this pattern tree.
    pub fn collect_bound(&self, out: &mut Vec<String>) {
        match self {
            Self::Var { name, .. } => out.push(name.clone()),
            Self::Wild { .. } => {}
            Self::Many { bound, .. } => out.extend(bound.iter().cloned()),
            Self::Bang { inner, .. } | Self::View { inner, .. } => inner.collect_bound(out),
            Self::Con { fields, .. } => {
                for (_, sub) in fields {
                    sub.collect_bound(out);
                }
            }
        }
    }

    /// Consumes this pattern's bound variables from `env`, returning the usage demanded
    /// on the matched value (`None` represents `Bottom`, only possible for a variable/bang-var
    /// when `env.bottom` is true).
    pub fn consume(&self, env: &mut UsageEnv, metas: &Metas) -> Option<Usage> {
        match self {
            Self::Var { name, .. } => env.take_var(name),
            Self::Wild { .. } => Some(Usage::Many),
            Self::Many { bound, .. } => {
                env.remove_vars(bound);
                Some(Usage::Many)
            }
            Self::Bang { inner, .. } => inner.consume(env, metas),
            Self::View { mult, inner, .. } => {
                let sub_u = inner.consume(env, metas)?;
                let m = Usage::from_mult(metas, mult);
                match sub_u {
                    Usage::Zero => Some(Usage::Many),
                    u => Some(Usage::scale(&m, &u)),
                }
            }
            Self::Con { fields, .. } => {
                // Matching a constructor always evaluates the scrutinee once (`One`),
                // plus any constraints imposed by its sub-patterns relative to each field's multiplicity.
                let mut scrut_use = Usage::one();
                for (field_mult, sub) in fields.iter().rev() {
                    let sub_u = sub.consume(env, metas);
                    let w = metas.prune(field_mult);
                    if w.is_mult_many() {
                        // Unrestricted field (`Ur x`): imposes no constraint on scrutinee multiplicity.
                        continue;
                    }
                    let Some(u) = sub_u else {
                        // `Bottom` satisfies `Bottom <= scrut * w`.
                        continue;
                    };
                    if w.is_mult_one() {
                        match u {
                            Usage::Zero | Usage::Many => {
                                scrut_use = Usage::Many;
                            }
                            Usage::Join(ms) => {
                                scrut_use = Usage::scale(&scrut_use, &Usage::Join(ms));
                            }
                        }
                    } else {
                        // General field multiplicity `w` (variable/meta): we need `u <= scrut * w`.
                        match u {
                            Usage::Zero | Usage::Many => {
                                scrut_use = Usage::Many;
                            }
                            Usage::Join(ms) => {
                                for f in ms {
                                    let fp = metas.prune(&f);
                                    if fp.is_mult_one() || fp == w {
                                        continue;
                                    }
                                    if fp.is_mult_many() {
                                        scrut_use = Usage::Many;
                                    } else {
                                        scrut_use = Usage::scale(&scrut_use, &Usage::Join(vec![fp]));
                                    }
                                }
                            }
                        }
                    }
                }
                Some(scrut_use)
            }
        }
    }

    /// Consumes a `case` scrutinee pattern: promotes `Bottom` to `One` and `Zero` to `Many`,
    /// because `case` always scrutinizes at multiplicity `>= One`.
    pub fn consume_case_scrut(&self, env: &mut UsageEnv, metas: &Metas) -> Usage {
        match self.consume(env, metas) {
            None => Usage::one(),
            Some(Usage::Zero) => Usage::Many,
            Some(u) => u,
        }
    }
}

impl Checker {
    /// Creates a fresh multiplicity unification variable (kind `GHC.Types.Multiplicity`)
    /// and records it in `self.mult_metas` so unsolved ones default to `'Many`.
    pub(super) fn fresh_mult_meta(&mut self) -> Ty {
        let m = self.metas.fresh_named(self.level, "p");
        if let Ty::Meta(id) = m {
            self.mult_metas.push(id);
        }
        m
    }

    /// Defaults any unsolved multiplicity metas in `self.mult_metas[from..]` whose level is
    /// strictly greater than `min_level` (or all in `from..` when `min_level` is `None`) to `'Many`,
    /// except metas listed in `preserve` (e.g. constructor field multiplicities still referenced
    /// in a local binding's pending `UsageEnv`), whose level is demoted to `min_level` so they
    /// are neither generalized nor prematurely defaulted before enclosing usage checks run.
    pub(super) fn default_mult_metas(
        &mut self,
        from: usize,
        min_level: Option<u32>,
        preserve: &[u32],
    ) {
        if from >= self.mult_metas.len() {
            return;
        }
        let many = Ty::con(MULT_MANY);
        let mut keep = Vec::new();
        for id in self.mult_metas.drain(from..) {
            let pruned = self.metas.prune(&Ty::Meta(id));
            if let Ty::Meta(cur) = pruned {
                if preserve.contains(&cur) {
                    if let Some(lvl) = min_level {
                        if self.metas.levels[cur as usize] > lvl {
                            self.metas.levels[cur as usize] = lvl;
                        }
                    }
                    keep.push(cur);
                    continue;
                }
                let should_default = match min_level {
                    Some(lvl) => self.metas.levels[cur as usize] > lvl,
                    None => true,
                };
                if should_default {
                    self.metas.set_subst(cur, Some(many.clone()));
                } else {
                    keep.push(cur);
                }
            }
        }
        self.mult_metas.extend(keep);
    }

    /// Returns whether `m` (after pruning) is statically known to be `GHC.Types.'Many`.
    pub(super) fn is_mult_many_pruned(&self, m: &Ty) -> bool {
        self.metas.prune(m).is_mult_many()
    }

    /// Records a `One` usage of `key` if usage tracking is active and `key` is a local variable.
    #[inline]
    pub(super) fn record_var_usage(&mut self, key: &str) {
        if self.usage_depth > 0 && !key.contains('.') {
            self.cur_usage.add_one(key);
        }
    }

    /// Runs `f` with a fresh `cur_usage` if `self.usage_depth > 0`, restoring the outer `cur_usage`
    /// afterward and returning the usage collected during `f`.
    /// When `self.usage_depth == 0`, runs `f` directly with zero allocations.
    pub(super) fn with_usage_scope<T>(&mut self, f: impl FnOnce(&mut Self) -> TR<T>) -> TR<(T, UsageEnv)> {
        if self.usage_depth == 0 {
            return Ok((f(self)?, UsageEnv::empty()));
        }
        let saved = std::mem::take(&mut self.cur_usage);
        let res = f(self);
        let collected = std::mem::replace(&mut self.cur_usage, saved);
        Ok((res?, collected))
    }

    /// Like `with_usage_scope`, additionally incrementing `usage_depth` when `track` is true.
    pub(super) fn with_tracking_usage<T>(&mut self, track: bool, f: impl FnOnce(&mut Self) -> TR<T>) -> TR<(T, UsageEnv)> {
        if !track && self.usage_depth == 0 {
            return Ok((f(self)?, UsageEnv::empty()));
        }
        let saved = std::mem::take(&mut self.cur_usage);
        if track {
            self.usage_depth += 1;
        }
        let res = f(self);
        if track {
            self.usage_depth -= 1;
        }
        let collected = std::mem::replace(&mut self.cur_usage, saved);
        Ok((res?, collected))
    }

    /// Enforces `actual <= expected` for a binder/parameter at `loc`.
    pub(super) fn check_sub_usage(
        &mut self,
        actual: Option<Usage>,
        expected: &Ty,
        loc: Loc,
        binder: Option<&str>,
    ) -> TR<()> {
        let Some(actual) = actual else {
            // `Bottom` satisfies any multiplicity.
            return Ok(());
        };
        let exp = self.metas.prune(expected);
        if exp.is_mult_many() {
            return Ok(());
        }
        match actual {
            Usage::Zero | Usage::Many => {
                let many = Ty::con(MULT_MANY);
                self.unify_mult(&many, &exp, loc, binder, matches!(actual, Usage::Zero))
            }
            Usage::Join(ms) => {
                for m in ms {
                    let mp = self.metas.prune(&m);
                    let exp_now = self.metas.prune(&exp);
                    if exp_now.is_mult_many() {
                        return Ok(());
                    }
                    if mp.is_mult_one() || mp == exp_now {
                        continue;
                    }
                    self.unify_mult(&mp, &exp_now, loc, binder, false)?;
                }
                Ok(())
            }
        }
    }

    fn unify_mult(
        &mut self,
        actual_m: &Ty,
        expected_m: &Ty,
        loc: Loc,
        binder: Option<&str>,
        unused: bool,
    ) -> TR<()> {
        self.loc = loc;
        let res = if !self.env.families.is_empty()
            && (self.mentions_family(actual_m) || self.mentions_family(expected_m))
        {
            self.unify_at(actual_m, expected_m)
        } else {
            self.metas.unify(actual_m, expected_m).map_err(|_| TcError {
                loc,
                msg: String::new(),
            })
        };
        match res {
            Ok(()) => Ok(()),
            Err(_) => {
                let (a_raw, e_raw) = self.show_type_pair(actual_m, expected_m);
                let a = a_raw.strip_prefix('\'').unwrap_or(&a_raw);
                let e = e_raw.strip_prefix('\'').unwrap_or(&e_raw);
                let detail = match binder {
                    Some(name) => {
                        let occ = name.split('%').next().unwrap_or(name);
                        if unused {
                            format!("\n  Linear variable ‘{occ}’ is not used (expected multiplicity ‘{e}’)")
                        } else {
                            format!("\n  arising from multiplicity of ‘{occ}’")
                        }
                    }
                    None => String::new(),
                };
                Err(TcError {
                    loc,
                    msg: format!("Couldn't match type ‘{a}’ with ‘{e}’{detail}"),
                })
            }
        }
    }

    /// Instantiates a data constructor's field multiplicities for a constructor reference:
    /// `'One` fields receive fresh multiplicity metas (invisible to VTA) when `LinearTypes`
    /// or usage tracking is active, matching GHC 9.12.2's DataCon wrapper rule.
    pub(super) fn wrap_datacon_mults(&mut self, dc_key: &str, ty: Ty, inst_args: &[Ty]) -> Ty {
        let Some(dc) = self.env.datacons.get(dc_key) else {
            return ty;
        };
        let arity = dc.arity;
        if arity == 0 {
            return ty;
        }
        let has_explicit = !dc.field_mults.is_empty();
        if !self.linear_types && self.usage_depth == 0 && !has_explicit {
            return ty;
        }
        let field_mults: Vec<(bool, Ty)> = if has_explicit {
            dc.field_mults
                .iter()
                .map(|m| (m.is_mult_one(), super::types::subst_gen(m, inst_args)))
                .collect()
        } else {
            vec![(true, Ty::con(MULT_ONE)); arity]
        };
        if field_mults.len() != arity {
            return ty;
        }
        // Peel the constructor's `arity` arrows and rebuild with wrapper multiplicities.
        let mut params = Vec::with_capacity(arity);
        let mut cur = ty.clone();
        for _ in 0..arity {
            let pruned = self.metas.prune(&cur);
            let Some((_, a, r)) = pruned.as_fun_mult() else {
                return ty;
            };
            params.push(a.clone());
            cur = r.clone();
        }
        let mut result = cur;
        for (a, (raw_is_one, fm)) in params.into_iter().zip(field_mults).rev() {
            let p = self.metas.prune(&fm);
            let m = if raw_is_one && p.is_mult_one() {
                if self.linear_types || self.usage_depth > 0 {
                    self.fresh_mult_meta()
                } else {
                    Ty::con(MULT_MANY)
                }
            } else {
                p
            };
            result = Ty::mult_fun(m, a, result);
        }
        result
    }

    /// Resolves a list of local `let`/`where` binding groups against `body_usage`, enforcing
    /// explicit `%m` annotations and scaling each binding group's RHS usages by how the body
    /// (and later bindings) use its binders.
    pub(super) fn resolve_local_usages(
        &mut self,
        mut pending: Vec<LocalGroupUsage>,
        body_usage: &mut UsageEnv,
    ) -> TR<()> {
        while !pending.is_empty() {
            let mut g = take_next_local_group(&mut pending);

            if g.lazy_pat {
                // Lazy non-variable pattern binding `let (x, y) = rhs`: always demands `Many`.
                body_usage.remove_vars(&g.binders);
                g.rhs_usage.remove_vars(&g.binders);
                if !g.binder_mults.is_empty() {
                    for (b, m, loc) in &g.binder_mults {
                        self.check_sub_usage(Some(Usage::Many), m, *loc, Some(b))?;
                    }
                } else if let Some(m) = &g.mult {
                    self.check_sub_usage(Some(Usage::Many), m, g.loc, None)?;
                }
                g.rhs_usage.scale_by(&Usage::Many);
                body_usage.add_assign(g.rhs_usage);
                continue;
            }

            if let Some(pat_tree) = &g.pat_tree {
                // Strict pattern binding (`let !pat = rhs` or `let %m !pat = rhs`).
                let used_self = g
                    .binders
                    .iter()
                    .fold(false, |acc, b| g.rhs_usage.map.remove(b).is_some() || acc);
                let is_self_rec = g.syntactically_rec || used_self;
                let pat_u = pat_tree.consume(body_usage, &self.metas);
                if let Some(m) = &g.mult {
                    let total_u = if is_self_rec { Some(Usage::Many) } else { pat_u };
                    self.check_sub_usage(total_u, m, g.loc, pat_tree.binder_name())?;
                    g.rhs_usage.scale_by_ty(&self.metas, m);
                } else if is_self_rec {
                    g.rhs_usage.scale_by(&Usage::Many);
                } else {
                    let factor = match pat_u {
                        None => Usage::one(),
                        Some(Usage::Zero) => Usage::Many,
                        Some(u) => u,
                    };
                    g.rhs_usage.scale_by(&factor);
                }
                body_usage.add_assign(g.rhs_usage);
                continue;
            }

            if g.binders.len() == 1 {
                let v = &g.binders[0];
                let u_body = body_usage.take_var(v);
                let u_self = g.rhs_usage.map.remove(v);
                let is_self_rec = g.syntactically_rec || u_self.is_some();
                if let Some(m) = &g.mult {
                    let total_u = if is_self_rec {
                        // Any self-recursive binding demands `Many` in GHC 9.12.2.
                        Some(Usage::Many)
                    } else {
                        u_body
                    };
                    self.check_sub_usage(total_u, m, g.loc, Some(v))?;
                    g.rhs_usage.scale_by_ty(&self.metas, m);
                } else if is_self_rec {
                    // Self-recursive bindings can force their RHS arbitrarily many times, so
                    // any captured free linear variable is used at multiplicity `Many`.
                    g.rhs_usage.scale_by(&Usage::Many);
                } else {
                    let factor = u_body.unwrap_or(Usage::Zero);
                    g.rhs_usage.scale_by(&factor);
                }
                body_usage.add_assign(g.rhs_usage);
                continue;
            }

            // Multi-binder SCC: every multi-binder group reaching this branch is a mutually
            // recursive SCC (non-recursive multi-binder patterns are handled above by `lazy_pat`
            // or `pat_tree`). Unconditionally apply GHC 9.12.2's `Rec` rule even when internal
            // references occurred inside dead inner `let`s and vanished from `rhs_usage`:
            // every binder demands `Many`, and all captured free variables are scaled by `Many`.
            body_usage.remove_vars(&g.binders);
            g.rhs_usage.remove_vars(&g.binders);
            if !g.binder_mults.is_empty() {
                for (b, m, loc) in &g.binder_mults {
                    self.check_sub_usage(Some(Usage::Many), m, *loc, Some(b))?;
                }
            } else if let Some(m) = &g.mult {
                self.check_sub_usage(
                    Some(Usage::Many),
                    m,
                    g.loc,
                    g.binders.first().map(String::as_str),
                )?;
            }
            g.rhs_usage.scale_by(&Usage::Many);
            body_usage.add_assign(g.rhs_usage);
        }
        Ok(())
    }
}

/// Returns indices of a sink SCC in `used_by` (no edge from any node in the returned SCC
/// leaves the SCC, so no outside pending group references any binder in the returned SCC).
fn find_sink_scc(used_by: &[Vec<usize>]) -> Vec<usize> {
    struct State<'a> {
        adj: &'a [Vec<usize>],
        index: usize,
        indices: Vec<Option<usize>>,
        lowlink: Vec<usize>,
        on_stack: Vec<bool>,
        stack: Vec<usize>,
        first_scc: Option<Vec<usize>>,
    }

    fn dfs(v: usize, st: &mut State<'_>) {
        let idx = st.index;
        st.index += 1;
        st.indices[v] = Some(idx);
        st.lowlink[v] = idx;
        st.stack.push(v);
        st.on_stack[v] = true;

        for &w in &st.adj[v] {
            if st.first_scc.is_some() {
                return;
            }
            if st.indices[w].is_none() {
                dfs(w, st);
                if st.first_scc.is_some() {
                    return;
                }
                st.lowlink[v] = st.lowlink[v].min(st.lowlink[w]);
            } else if st.on_stack[w] {
                st.lowlink[v] = st.lowlink[v].min(st.indices[w].unwrap());
            }
        }

        if st.lowlink[v] == idx {
            let mut scc = Vec::new();
            while let Some(w) = st.stack.pop() {
                st.on_stack[w] = false;
                scc.push(w);
                if w == v {
                    break;
                }
            }
            st.first_scc = Some(scc);
        }
    }

    let n = used_by.len();
    let mut st = State {
        adj: used_by,
        index: 0,
        indices: vec![None; n],
        lowlink: vec![0; n],
        on_stack: vec![false; n],
        stack: Vec::new(),
        first_scc: None,
    };
    for v in 0..n {
        if st.indices[v].is_none() {
            dfs(v, &mut st);
            if let Some(scc) = st.first_scc {
                return scc;
            }
        }
    }
    unreachable!("non-empty graph always has a sink SCC")
}

/// Returns whether `consumer` depends on any binder defined by `producer`, either via live
/// `rhs_usage` or via a syntactic reference (e.g. inside a dead inner `let`).
fn group_references(consumer: &LocalGroupUsage, producer: &LocalGroupUsage) -> bool {
    producer.binders.iter().any(|b| {
        consumer.rhs_usage.map.contains_key(b)
            || consumer.syntactic_refs.iter().any(|r| r == b)
    })
}

/// Removes and returns the next local binding group to resolve:
/// - Prefer any sink group (one whose binders are not referenced by any other pending group).
/// - Otherwise, `pending` has a cycle (e.g. mutual recursion involving a signed local binding);
///   extract a sink SCC in the `used_by` graph (no group outside the SCC references any binder in
///   the SCC) and merge its members into a single cyclic `LocalGroupUsage`.
fn take_next_local_group(pending: &mut Vec<LocalGroupUsage>) -> LocalGroupUsage {
    if let Some(idx) = pending.iter().rposition(|g| {
        !pending
            .iter()
            .any(|other| !std::ptr::eq(g, other) && group_references(other, g))
    }) {
        return pending.remove(idx);
    }

    let n = pending.len();
    let mut used_by: Vec<Vec<usize>> = vec![Vec::new(); n];
    for j in 0..n {
        for i in 0..n {
            if i != j && group_references(&pending[i], &pending[j]) {
                used_by[j].push(i);
            }
        }
    }
    let mut scc = find_sink_scc(&used_by);
    scc.sort_unstable();
    let mut parts: Vec<LocalGroupUsage> = scc
        .into_iter()
        .rev()
        .map(|i| pending.remove(i))
        .collect();
    parts.reverse();

    let mut iter = parts.into_iter();
    let first = iter.next().expect("non-empty SCC");
    let mut merged = LocalGroupUsage {
        binders: Vec::new(),
        mult: None,
        binder_mults: Vec::new(),
        pat_tree: None,
        lazy_pat: false,
        syntactically_rec: true,
        syntactic_refs: Vec::new(),
        rhs_usage: UsageEnv::empty(),
        loc: first.loc,
    };
    for part in std::iter::once(first).chain(iter) {
        if !part.binder_mults.is_empty() {
            merged.binder_mults.extend(part.binder_mults);
        } else if let Some(m) = &part.mult {
            for b in &part.binders {
                merged.binder_mults.push((b.clone(), m.clone(), part.loc));
            }
        }
        if merged.mult.is_none() {
            merged.mult = part.mult;
        }
        merged.lazy_pat |= part.lazy_pat;
        merged.binders.extend(part.binders);
        merged.rhs_usage.add_assign(part.rhs_usage);
    }
    merged
}

/// Recorded usage info for one local binding group inside a `let` or `where`.
#[derive(Clone, Debug)]
pub struct LocalGroupUsage {
    /// Binder keys introduced by this group.
    pub binders: Vec<String>,
    /// Explicit multiplicity annotation from `let %m ...`, if any.
    pub mult: Option<Ty>,
    /// Per-binder explicit multiplicity annotations `(binder_key, mult, loc)` across the SCC.
    pub binder_mults: Vec<(String, Ty, Loc)>,
    /// Pattern usage tree for strict pattern bindings (`let !pat = rhs`).
    pub pat_tree: Option<PatUsageTree>,
    /// True for lazy non-variable pattern bindings (`let (x, y) = rhs`), which always scale by `Many`.
    pub lazy_pat: bool,
    /// True when the group is syntactically recursive (even if the self-reference is inside a dead `let`).
    pub syntactically_rec: bool,
    /// Sibling local binder keys referenced syntactically by this group's RHS/patterns.
    pub syntactic_refs: Vec<String>,
    /// Free-variable usage accumulated while checking the group's RHS(es).
    pub rhs_usage: UsageEnv,
    pub loc: Loc,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn usage_semiring_laws() {
        let one = Usage::one();
        let m = Usage::Join(vec![Ty::Skol(1, "m".into())]);
        let n = Usage::Join(vec![Ty::Skol(2, "n".into())]);

        // Addition
        assert_eq!(Usage::add(Usage::Zero, one.clone()), one);
        assert_eq!(Usage::add(one.clone(), Usage::Zero), one);
        assert_eq!(Usage::add(one.clone(), one.clone()), Usage::Many);
        assert_eq!(Usage::add(m.clone(), one.clone()), Usage::Many);
        assert_eq!(Usage::add(m.clone(), m.clone()), Usage::Many);

        // Supremum
        assert_eq!(Usage::sup(Usage::Zero, Usage::Zero), Usage::Zero);
        assert_eq!(Usage::sup(Usage::Zero, one.clone()), Usage::Many);
        assert_eq!(Usage::sup(one.clone(), one.clone()), one);
        assert_eq!(Usage::sup(one.clone(), m.clone()), m);
        assert_eq!(
            Usage::sup(m.clone(), n.clone()),
            Usage::Join(vec![Ty::Skol(1, "m".into()), Ty::Skol(2, "n".into())])
        );

        // Scaling
        assert_eq!(Usage::scale(&Usage::Zero, &Usage::Many), Usage::Zero);
        assert_eq!(Usage::scale(&one, &m), m);
        assert_eq!(Usage::scale(&m, &m), m);
        assert_eq!(Usage::scale(&Usage::Many, &one), Usage::Many);
    }

    #[test]
    fn usage_env_sup_with_bottom() {
        let mut branch1 = UsageEnv::empty();
        branch1.add_one("x%1");

        let mut branch2 = UsageEnv::bottom();
        branch2.add_one("v%2");

        let merged = UsageEnv::sup(branch1, branch2);
        assert!(!merged.bottom);
        assert_eq!(merged.map.get("x%1"), Some(&Usage::one()));
        assert_eq!(merged.map.get("v%2"), Some(&Usage::Many));
    }

    #[test]
    fn pat_tree_ur_vs_linear_pair() {
        let metas = Metas::default();
        let loc = Loc::default();

        // Ur x -> (x, x): field mult is Many, so scrutinee usage is One.
        let ur_pat = PatUsageTree::Con {
            fields: vec![(
                Ty::con(MULT_MANY),
                PatUsageTree::Var { name: "x%1".into(), loc },
            )],
            loc,
        };
        let mut env = UsageEnv::empty();
        env.add_one("x%1");
        env.add_one("x%1");
        assert_eq!(ur_pat.consume(&mut env, &metas), Some(Usage::one()));
        assert!(env.map.is_empty());

        // (x, y) -> x: linear second field unused -> scrutinee usage is Many.
        let pair_pat = PatUsageTree::Con {
            fields: vec![
                (Ty::con(MULT_ONE), PatUsageTree::Var { name: "x%1".into(), loc }),
                (Ty::con(MULT_ONE), PatUsageTree::Var { name: "y%2".into(), loc }),
            ],
            loc,
        };
        let mut env2 = UsageEnv::empty();
        env2.add_one("x%1");
        assert_eq!(pair_pat.consume(&mut env2, &metas), Some(Usage::Many));
    }

    #[test]
    fn check_sub_usage_solves_and_rejects() {
        let mut tc = Checker::new();
        let loc = Loc::default();
        let one = Ty::con(MULT_ONE);
        let many = Ty::con(MULT_MANY);
        let sk_m = tc.metas.fresh_skolem("m");

        // One <= One, One <= Many, One <= m
        assert!(tc.check_sub_usage(Some(Usage::one()), &one, loc, Some("x")).is_ok());
        assert!(tc.check_sub_usage(Some(Usage::one()), &many, loc, Some("x")).is_ok());
        assert!(tc.check_sub_usage(Some(Usage::one()), &sk_m, loc, Some("x")).is_ok());

        // Bottom <= One
        assert!(tc.check_sub_usage(None, &one, loc, Some("x")).is_ok());

        // Zero/Many <= One rejected
        assert!(tc.check_sub_usage(Some(Usage::Zero), &one, loc, Some("x")).is_err());
        assert!(tc.check_sub_usage(Some(Usage::Many), &one, loc, Some("x")).is_err());

        // Zero/Many <= m rejected
        assert!(tc.check_sub_usage(Some(Usage::Many), &sk_m, loc, Some("x")).is_err());

        // m <= m accepted, m <= One rejected
        assert!(tc.check_sub_usage(Some(Usage::Join(vec![sk_m.clone()])), &sk_m, loc, Some("x")).is_ok());
        assert!(tc.check_sub_usage(Some(Usage::Join(vec![sk_m.clone()])), &one, loc, Some("x")).is_err());

        // Meta solved to One when compared against One
        let p = tc.fresh_mult_meta();
        assert!(tc.check_sub_usage(Some(Usage::Join(vec![p.clone()])), &one, loc, Some("x")).is_ok());
        assert!(tc.metas.prune(&p).is_mult_one());
    }

    #[test]
    fn resolve_local_usages_recursive_and_signed_cycles() {
        let loc = Loc::default();
        let one = Ty::con(MULT_ONE);

        // Blocker A (1-binder): `let xs = x : xs in xs` scales `x` to `Many`.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("x%1");
            rhs.add_one("xs%2");
            let mut body = UsageEnv::empty();
            body.add_one("xs%2");
            let pending = vec![LocalGroupUsage {
                binders: vec!["xs%2".into()],
                mult: None,
                binder_mults: Vec::new(),
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::Many));
        }

        // Blocker A (multi-binder): `let a = x : b; b = a in a` scales `x` to `Many`.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("x%1");
            rhs.add_one("a%2");
            rhs.add_one("b%3");
            let mut body = UsageEnv::empty();
            body.add_one("a%2");
            let pending = vec![LocalGroupUsage {
                binders: vec!["a%2".into(), "b%3".into()],
                mult: None,
                binder_mults: Vec::new(),
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::Many));
        }

        // Blocker B (%1 cycle with signed binding): `let %1 y = g (); g () = y in y` rejected.
        {
            let mut tc = Checker::new();
            let mut rhs_y = UsageEnv::empty();
            rhs_y.add_one("g%2");
            let mut rhs_g = UsageEnv::empty();
            rhs_g.add_one("y%1");
            let mut body = UsageEnv::empty();
            body.add_one("y%1");
            let pending = vec![
                LocalGroupUsage {
                    binders: vec!["y%1".into()],
                    mult: Some(one.clone()),
                    binder_mults: vec![("y%1".into(), one.clone(), loc)],
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_y,
                    loc,
                },
                LocalGroupUsage {
                    binders: vec!["g%2".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_g,
                    loc,
                },
            ];
            assert!(tc.resolve_local_usages(pending, &mut body).is_err());
        }

        // Blocker B (unsigned + signed cycle capturing `x`, with transitive non-recursive helper):
        // `let h () = x; y = g (); g () = y `seq` h () in y` scales `x` to `Many`.
        {
            let mut tc = Checker::new();
            let mut rhs_h = UsageEnv::empty();
            rhs_h.add_one("x%1");
            let mut rhs_y = UsageEnv::empty();
            rhs_y.add_one("g%3");
            let mut rhs_g = UsageEnv::empty();
            rhs_g.add_one("y%2");
            rhs_g.add_one("h%4");
            let mut body = UsageEnv::empty();
            body.add_one("y%2");
            let pending = vec![
                LocalGroupUsage {
                    binders: vec!["h%4".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_h,
                    loc,
                },
                LocalGroupUsage {
                    binders: vec!["y%2".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_y,
                    loc,
                },
                LocalGroupUsage {
                    binders: vec!["g%3".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_g,
                    loc,
                },
            ];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::Many));
        }

        // Blocker B (lazy_pat merged with signed `%1` binding in a cycle): rejects `%1`.
        {
            let mut tc = Checker::new();
            let mut rhs_pat = UsageEnv::empty();
            rhs_pat.add_one("g%3");
            let mut rhs_g = UsageEnv::empty();
            rhs_g.add_one("a%1");
            let mut body = UsageEnv::empty();
            body.add_one("a%1");
            let pending = vec![
                LocalGroupUsage {
                    binders: vec!["a%1".into(), "b%2".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: true,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_pat,
                    loc,
                },
                LocalGroupUsage {
                    binders: vec!["g%3".into()],
                    mult: Some(one.clone()),
                    binder_mults: vec![("g%3".into(), one.clone(), loc)],
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: Vec::new(),
                    rhs_usage: rhs_g,
                    loc,
                },
            ];
            assert!(tc.resolve_local_usages(pending, &mut body).is_err());
        }
    }

    #[test]
    fn resolve_local_usages_dead_let_scc_soundness() {
        let loc = Loc::default();
        let one = Ty::con(MULT_ONE);

        // Repro 1 (`dropLinNoAnn`): mutual refs live inside dead inner `let`s, so `rhs_usage`
        // contains only `x%1` (no `a%2`/`b%3`). Multi-binder SCC must still scale `x%1` by `Many`.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("x%1");
            let mut body = UsageEnv::empty();
            body.add_one("b%3");
            let pending = vec![LocalGroupUsage {
                binders: vec!["a%2".into(), "b%3".into()],
                mult: None,
                binder_mults: Vec::new(),
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::Many));
            assert!(!body.map.contains_key("a%2"));
            assert!(!body.map.contains_key("b%3"));
        }

        // Repro 2 (`dupWithAnn`): `a = let d1 = b in [x]; %1 b = let d2 = a in 1 in (a, a, b)`.
        // Must reject `%1 b` in a multi-binder SCC even though `rhs_usage` has no `a`/`b` entries.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("x%1");
            let mut body = UsageEnv::empty();
            body.add_one("a%2");
            body.add_one("a%2");
            body.add_one("b%3");
            let pending = vec![LocalGroupUsage {
                binders: vec!["a%2".into(), "b%3".into()],
                mult: Some(one.clone()),
                binder_mults: vec![("b%3".into(), one.clone(), loc)],
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            assert!(tc.resolve_local_usages(pending, &mut body).is_err());
        }

        // Repro 3 (`f`): `let %1 y = z; z = let d = y in 1 in y`.
        // Reverse edge `z -> y` is dead (absent from `rhs_usage`), leaving only `z` in `rhs_usage`.
        // Must still reject `%1 y` because `{y, z}` is a multi-binder SCC.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("z%2");
            let mut body = UsageEnv::empty();
            body.add_one("y%1");
            let pending = vec![LocalGroupUsage {
                binders: vec!["y%1".into(), "z%2".into()],
                mult: Some(one.clone()),
                binder_mults: vec![("y%1".into(), one.clone(), loc)],
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            assert!(tc.resolve_local_usages(pending, &mut body).is_err());
        }

        // 1-binder dead self-reference: `let %1 y = let d = y in 1 in y` rejected via `syntactically_rec`.
        {
            let mut tc = Checker::new();
            let rhs = UsageEnv::empty();
            let mut body = UsageEnv::empty();
            body.add_one("y%1");
            let pending = vec![LocalGroupUsage {
                binders: vec!["y%1".into()],
                mult: Some(one.clone()),
                binder_mults: vec![("y%1".into(), one.clone(), loc)],
                pat_tree: None,
                lazy_pat: false,
                syntactically_rec: true,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            assert!(tc.resolve_local_usages(pending, &mut body).is_err());
        }

        // Signed + unsigned dead-let cycle merged via `syntactic_refs` scales `x%1` to `Many`.
        {
            let mut tc = Checker::new();
            let mut rhs_a = UsageEnv::empty();
            rhs_a.add_one("x%1");
            let rhs_b = UsageEnv::empty();
            let mut body = UsageEnv::empty();
            body.add_one("b%3");
            let pending = vec![
                LocalGroupUsage {
                    binders: vec!["a%2".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: vec!["b%3".into()],
                    rhs_usage: rhs_a,
                    loc,
                },
                LocalGroupUsage {
                    binders: vec!["b%3".into()],
                    mult: None,
                    binder_mults: Vec::new(),
                    pat_tree: None,
                    lazy_pat: false,
                    syntactically_rec: false,
                    syntactic_refs: vec!["a%2".into()],
                    rhs_usage: rhs_b,
                    loc,
                },
            ];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::Many));
        }

        // Non-recursive strict multi-binder pattern binding `let !(a, b) = (x, y) in (b, a)`
        // continues to use `pat_tree` and preserve linear (`One`) usages of `x` and `y`.
        {
            let mut tc = Checker::new();
            let mut rhs = UsageEnv::empty();
            rhs.add_one("x%1");
            rhs.add_one("y%2");
            let mut body = UsageEnv::empty();
            body.add_one("a%3");
            body.add_one("b%4");
            let pat_tree = PatUsageTree::Bang {
                inner: Box::new(PatUsageTree::Con {
                    fields: vec![
                        (one.clone(), PatUsageTree::Var { name: "a%3".into(), loc }),
                        (one.clone(), PatUsageTree::Var { name: "b%4".into(), loc }),
                    ],
                    loc,
                }),
                loc,
            };
            let pending = vec![LocalGroupUsage {
                binders: vec!["a%3".into(), "b%4".into()],
                mult: None,
                binder_mults: Vec::new(),
                pat_tree: Some(pat_tree),
                lazy_pat: false,
                syntactically_rec: false,
                syntactic_refs: Vec::new(),
                rhs_usage: rhs,
                loc,
            }];
            tc.resolve_local_usages(pending, &mut body).unwrap();
            assert_eq!(body.map.get("x%1"), Some(&Usage::one()));
            assert_eq!(body.map.get("y%2"), Some(&Usage::one()));
        }
    }
}
