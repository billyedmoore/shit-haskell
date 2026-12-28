//! Selective lambda-lifting for local functions before STG lowering.
//!
//! Local recursive loops (such as fused `forM_` / `foldl'` / list comprehension `go` bindings)
//! and closed local helpers are lifted to top-level bindings so they get direct calls, unboxed
//! register-argument workers, closure-less frames, and `.Lloop` self-tail-loops.
//!
//! Because `Core` is untyped, numeric parameter/result kinds (`NUM_INT` / `NUM_CHAR`) for lifted
//! bindings are inferred soundly by fixpoint over all call sites and known enclosing numeric
//! variables from `NumericParams`.

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::core::{Alt, Core, Lit, TopBind};

use super::stg::{prim_numeric_result_kind, NumericParams, NUM_CHAR, NUM_DOUBLE, NUM_INT};

/// Maximum number of free variables captured by a lifted local function.
const MAX_LIFT_FV: usize = 14;

/// Maximum total arity (`fvs.len() + params.len()`) of a lifted function to avoid huge frames.
const MAX_LIFT_ARITY: usize = 20;

/// Type-preserving identity primitives (excludes `unsafeCoerce`/`unsafeCoerce#`).
const SAFE_IDENTITY_PRIMS: [&str; 4] = ["lazy", "oneShot", "inline", "noinline"];

struct GlobalsView<'a> {
    base: &'a HashSet<String>,
    local: HashSet<String>,
}

impl GlobalsView<'_> {
    fn contains(&self, s: &str) -> bool {
        self.base.contains(s) || self.local.contains(s)
    }

    fn insert(&mut self, s: String) {
        self.local.insert(s);
    }
}

struct NumericView<'a> {
    base: &'a NumericParams,
    local: NumericParams,
}

impl NumericView<'_> {
    fn get_params(&self, name: &str) -> Option<&Vec<u8>> {
        self.local.params.get(name).or_else(|| self.base.params.get(name))
    }

    fn get_result(&self, name: &str) -> Option<&(usize, u8)> {
        self.local.results.get(name).or_else(|| self.base.results.get(name))
    }
}

fn restore_one(env: &mut HashMap<String, u8>, key: &str, prev: Option<u8>) {
    if let Some(k) = prev {
        env.insert(key.to_string(), k);
    } else {
        env.remove(key);
    }
}

fn restore_env(env: &mut HashMap<String, u8>, mut saved: Vec<(String, Option<u8>)>) {
    while let Some((k, prev)) = saved.pop() {
        if let Some(v) = prev {
            env.insert(k, v);
        } else {
            env.remove(&k);
        }
    }
}

/// Lifts eligible local functions into top-level bindings and records sound `NumericParams`
/// entries for them. Requires unique `TopBind::name` values across `binds` (enforced by
/// `native::reachable` prior to lowering).
pub fn lambda_lift(binds: &mut Vec<TopBind>, numeric: &mut NumericParams) {
    let base_globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    debug_assert_eq!(base_globals.len(), binds.len(), "lambda_lift requires unique TopBind names");
    let base_numeric: &NumericParams = &*numeric;

    // Each top-level binding's lifted helpers carry `{owner}$lift$...` names private to that
    // owner (and its own nested BFS descendants), so bindings lift completely independently.
    let chunk_outputs: Vec<(Vec<TopBind>, NumericParams)> =
        crate::pool::par_for_each_chunk_mut_collect(binds, 32, 64, |_base, chunk| {
            let mut out_lifted: Vec<TopBind> = Vec::new();
            let mut local_numeric = NumericParams::default();
            for b in chunk.iter_mut() {
                let mut globals = GlobalsView { base: &base_globals, local: HashSet::default() };
                let mut num_view = NumericView { base: base_numeric, local: NumericParams::default() };
                let mut bind_lifted: Vec<TopBind> = Vec::new();
                let mut next_id: usize = 0;
                {
                    let mut lifter = Lifter {
                        globals: &mut globals,
                        numeric: &mut num_view,
                        lifted: &mut bind_lifted,
                        next_id: &mut next_id,
                        owner: &b.name,
                    };
                    lifter.lift_top_bind(&mut b.body);
                }

                // Also process newly lifted bindings (BFS) so nested local loops inside lifted
                // helpers receive propagated `NumericParams` and get lifted too.
                let mut cursor = 0;
                while cursor < bind_lifted.len() {
                    let mut bind = std::mem::replace(
                        &mut bind_lifted[cursor],
                        TopBind { name: String::new(), body: Core::Fail(String::new()) },
                    );
                    let owner = bind.name.clone();
                    let mut more: Vec<TopBind> = Vec::new();
                    {
                        let mut lifter = Lifter {
                            globals: &mut globals,
                            numeric: &mut num_view,
                            lifted: &mut more,
                            next_id: &mut next_id,
                            owner: &owner,
                        };
                        lifter.lift_top_bind(&mut bind.body);
                    }
                    bind_lifted[cursor] = bind;
                    bind_lifted.extend(more);
                    cursor += 1;
                }
                out_lifted.extend(bind_lifted);
                local_numeric.params.extend(num_view.local.params);
                local_numeric.results.extend(num_view.local.results);
            }
            (out_lifted, local_numeric)
        });

    for (lifted_chunk, num_chunk) in chunk_outputs {
        binds.extend(lifted_chunk);
        numeric.params.extend(num_chunk.params);
        numeric.results.extend(num_chunk.results);
    }
}

struct Lifter<'a, 'b> {
    globals: &'a mut GlobalsView<'b>,
    numeric: &'a mut NumericView<'b>,
    lifted: &'a mut Vec<TopBind>,
    next_id: &'a mut usize,
    owner: &'a str,
}

impl<'a, 'b> Lifter<'a, 'b> {
    fn lift_top_bind(&mut self, body: &mut Core) {
        let mut env: HashMap<String, u8> = HashMap::default();
        let kinds = self.numeric.get_params(self.owner).cloned();
        let mut cur = body;
        let mut idx = 0usize;
        while let Core::Lam(p, inner) = cur {
            if let Some(k) = kinds.as_ref().and_then(|ks| ks.get(idx)).copied().filter(|&k| k != 0) {
                env.insert(p.clone(), k);
            }
            idx += 1;
            cur = inner;
        }
        self.lift_expr(cur, &mut env);
    }

    fn lift_expr(&mut self, e: &mut Core, env: &mut HashMap<String, u8>) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                self.lift_expr(f, env);
                self.lift_expr(a, env);
            }
            Core::Lam(p, b) => {
                let prev = env.remove(p);
                self.lift_expr(b, env);
                if let Some(k) = prev {
                    env.insert(p.clone(), k);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    self.lift_expr(a, env);
                }
            }
            Core::Case(scrut, binder, alts) => {
                self.lift_expr(scrut, env);
                let sk = expr_kind(scrut, env, self.numeric);
                let prev_b = if sk != 0 {
                    env.insert(binder.clone(), sk)
                } else {
                    env.remove(binder)
                };
                for alt in alts {
                    match alt {
                        Alt::Con(con, fields, b) => {
                            let mut saved = Vec::with_capacity(fields.len());
                            bind_con_field_kinds_undo(env, con, fields, self.numeric, &mut saved);
                            self.lift_expr(b, env);
                            restore_env(env, saved);
                        }
                        Alt::Lit(lit, b) => {
                            let lit_k = match lit {
                                Lit::Int(_) => NUM_INT,
                                Lit::Char(_) => NUM_CHAR,
                                Lit::Double(_) => NUM_DOUBLE,
                                _ => 0,
                            };
                            if lit_k != 0 {
                                let prev_lit = env.insert(binder.clone(), lit_k);
                                self.lift_expr(b, env);
                                restore_one(env, binder, prev_lit);
                            } else {
                                self.lift_expr(b, env);
                            }
                        }
                        Alt::Default(b) => {
                            self.lift_expr(b, env);
                        }
                    }
                }
                restore_one(env, binder, prev_b);
            }
            Core::Let(binds, body) => {
                // Iteratively peel off eligible local lambdas (single bindings or mutually
                // recursive closed groups) that do not depend on remaining siblings.
                loop {
                    if !binds.iter().any(|(_, r)| matches!(r, Core::Lam(..))) {
                        break;
                    }
                    let mut cached_kinds: Option<Vec<Vec<u8>>> = None;
                    let mut lifted_idx = None;
                    for i in 0..binds.len() {
                        if self.try_lift_binding(binds, body, i, env, &mut cached_kinds) {
                            lifted_idx = Some(i);
                            break;
                        }
                    }
                    if let Some(i) = lifted_idx {
                        binds.remove(i);
                        continue;
                    }
                    if binds.len() >= 2 && self.try_lift_group(binds, body, env, &mut cached_kinds) {
                        continue;
                    }
                    break;
                }
                if binds.is_empty() {
                    let mut new_body = std::mem::replace(body.as_mut(), Core::Fail(String::new()));
                    self.lift_expr(&mut new_body, env);
                    *e = new_body;
                    return;
                }
                let mut saved = Vec::with_capacity(binds.len());
                for (name, _) in binds.iter() {
                    saved.push((name.clone(), env.remove(name)));
                }
                for (name, rhs) in binds.iter_mut() {
                    self.lift_expr(rhs, env);
                    if !mentions(rhs, name) {
                        let k = expr_kind(rhs, env, self.numeric);
                        if k != 0 {
                            env.insert(name.clone(), k);
                        }
                    }
                }
                self.lift_expr(body, env);
                restore_env(env, saved);
            }
        }
    }

    /// Attempts to lift `binds[idx]` to top-level. Returns `true` if lifted (and substituted into
    /// all other `binds` and `body`).
    fn try_lift_binding(
        &mut self,
        binds: &mut [(String, Core)],
        body: &mut Core,
        idx: usize,
        env: &mut HashMap<String, u8>,
        cached_kinds: &mut Option<Vec<Vec<u8>>>,
    ) -> bool {
        let name = &binds[idx].0;
        let rhs = &binds[idx].1;
        let (params, inner) = split_lambdas(rhs);
        let arity = params.len();
        if arity == 0 {
            return false;
        }
        // Must not mention any sibling binding in this `Let` group (siblings stay local unless
        // peeled first).
        for (j, (other, _)) in binds.iter().enumerate() {
            if j != idx && mentions(rhs, other) {
                return false;
            }
        }
        let is_rec = mentions(inner, name);
        // Never lift STG join points: join points stay in the caller's frame with zero call overhead.
        if !is_rec
            && !binds.iter().enumerate().any(|(j, (_, r))| j != idx && mentions(r, name))
            && is_join_point(name, arity, body)
        {
            return false;
        }

        // Collect free local variables of `rhs` (excluding `name`, its params, and top-level globals).
        let fvs = free_locals(rhs, name, self.globals);
        if fvs.len() > MAX_LIFT_FV || fvs.len() + arity > MAX_LIFT_ARITY {
            return false;
        }

        // Guard against any shadowing of `name` or `fvs` inside `rhs`, siblings, or `body` so
        // substitution can never capture a variable.
        let mut guard_set: HashSet<&str> = fvs.iter().map(String::as_str).collect();
        guard_set.insert(name.as_str());
        if binds_any(rhs, &guard_set)
            || binds_any(body, &guard_set)
            || binds.iter().enumerate().any(|(j, (_, r))| j != idx && binds_any(r, &guard_set))
        {
            return false;
        }

        // Check call patterns to ensure we don't turn a reused closure into repeated PAP allocations.
        let mut rec_min_arity = usize::MAX;
        let mut rec_count = 0usize;
        scan_call_arities(inner, name, &mut rec_min_arity, &mut rec_count);
        let mut ext_min_arity = usize::MAX;
        let mut ext_count = 0usize;
        scan_call_arities(body, name, &mut ext_min_arity, &mut ext_count);
        for (j, (_, r)) in binds.iter().enumerate() {
            if j != idx {
                scan_call_arities(r, name, &mut ext_min_arity, &mut ext_count);
            }
        }
        if ext_count == 0 {
            return false;
        }
        if !fvs.is_empty() {
            // Every recursive call inside `rhs` must be saturated; for non-recursive functions
            // with free variables, require EVERY call to be saturated so lifting eliminates heap
            // closure allocation without ever creating PAPs.
            if rec_min_arity < arity {
                return false;
            }
            if !is_rec && ext_min_arity < arity {
                return false;
            }
            if ext_min_arity < arity && ext_count > 1 {
                return false;
            }
        }

        // Use the cross-sibling fixpoint numeric kinds (clamped by `min_arity`), then infer return
        // kind under the converged environment.
        let let_param_kinds = cached_kinds.get_or_insert_with(|| infer_let_param_kinds(binds, body, env, self.numeric));
        let inferred_param_kinds = &let_param_kinds[idx];
        let min_arity = rec_min_arity.min(ext_min_arity);
        let param_kinds: Vec<u8> = (0..arity)
            .map(|j| if j < min_arity { inferred_param_kinds.get(j).copied().unwrap_or(0) } else { 0 })
            .collect();
        let mut body_env: HashMap<String, u8> = HashMap::default();
        for fv in &fvs {
            if let Some(&k) = env.get(fv) {
                if k != 0 {
                    body_env.insert(fv.clone(), k);
                }
            }
        }
        for (j, p) in params.iter().enumerate() {
            if param_kinds[j] != 0 {
                body_env.insert((*p).to_string(), param_kinds[j]);
            }
        }
        let ret_kind = infer_return_kind_multi(inner, &[(name.as_str(), arity)], &mut body_env, self.numeric);

        // Allocate fresh unique top-level name.
        *self.next_id += 1;
        let lifted_name = self.fresh_global_name(name);
        self.globals.insert(lifted_name.clone());

        // Record inferred numeric kinds for the lifted top-level binding.
        // For saturated lifted functions with free variables, place the changing `params` before
        // invariant `fvs` so hot arguments claim the register argument slots (`MAX_REG_RAW_ARGS` /
        // pointer caches) instead of being spilled by invariant context.
        let params_first = !fvs.is_empty() && rec_min_arity >= arity && ext_min_arity >= arity;
        let mut full_kinds: Vec<u8> = Vec::with_capacity(fvs.len() + arity);
        if params_first {
            full_kinds.extend_from_slice(&param_kinds);
            for fv in &fvs {
                full_kinds.push(env.get(fv).copied().unwrap_or(0));
            }
        } else {
            for fv in &fvs {
                full_kinds.push(env.get(fv).copied().unwrap_or(0));
            }
            full_kinds.extend_from_slice(&param_kinds);
        }
        if full_kinds.iter().any(|&k| k != 0) {
            self.numeric.local.params.insert(lifted_name.clone(), full_kinds);
        }
        if ret_kind != 0 {
            self.numeric.local.results.insert(lifted_name.clone(), (fvs.len() + arity, ret_kind));
        }

        let name_owned = name.clone();
        if params_first {
            // Rewrite saturated calls `name a0..a_{arity-1} [extra...]` ->
            // `lifted_name a0..a_{arity-1} fv0..fvk [extra...]`, and lift as
            // `\p0..p_{arity-1} -> \fv0..fvk -> inner`.
            let mut lifted_inner = inner.clone();
            subst_lifted_params_first(&mut lifted_inner, &name_owned, &lifted_name, arity, &fvs);
            let mut lifted_body = lifted_inner;
            for fv in fvs.iter().rev() {
                lifted_body = Core::Lam(fv.clone(), Box::new(lifted_body));
            }
            for p in params.iter().rev() {
                lifted_body = Core::Lam((*p).to_string(), Box::new(lifted_body));
            }
            self.lifted.push(TopBind { name: lifted_name.clone(), body: lifted_body });

            for (j, (_, r)) in binds.iter_mut().enumerate() {
                if j != idx {
                    subst_lifted_params_first(r, &name_owned, &lifted_name, arity, &fvs);
                }
            }
            subst_lifted_params_first(body, &name_owned, &lifted_name, arity, &fvs);
        } else {
            // Rewrite `name -> lifted_name fv0 ... fvk` in `rhs`, all siblings, and `body`.
            let mut lifted_body = rhs.clone();
            subst_lifted(&mut lifted_body, &name_owned, &lifted_name, &fvs);
            for fv in fvs.iter().rev() {
                lifted_body = Core::Lam(fv.clone(), Box::new(lifted_body));
            }
            self.lifted.push(TopBind { name: lifted_name.clone(), body: lifted_body });

            for (j, (_, r)) in binds.iter_mut().enumerate() {
                if j != idx {
                    subst_lifted(r, &name_owned, &lifted_name, &fvs);
                }
            }
            subst_lifted(body, &name_owned, &lifted_name, &fvs);
        }
        true
    }

    /// Attempts to lift a closed mutually recursive subset of lambda bindings in `binds` to
    /// top-level globals (sharing the union of their free variables). Returns `true` if a group
    /// was lifted and removed from `binds`.
    fn try_lift_group(
        &mut self,
        binds: &mut Vec<(String, Core)>,
        body: &mut Core,
        env: &mut HashMap<String, u8>,
        cached_kinds: &mut Option<Vec<Vec<u8>>>,
    ) -> bool {
        let n = binds.len();
        let mut in_group: Vec<bool> = binds.iter().map(|(_, r)| split_lambdas(r).0.len() > 0).collect();
        // Iteratively exclude any binding that references a sibling outside the group.
        loop {
            let mut changed = false;
            for i in 0..n {
                if !in_group[i] {
                    continue;
                }
                for j in 0..n {
                    if !in_group[j] && mentions(&binds[i].1, &binds[j].0) {
                        in_group[i] = false;
                        changed = true;
                        break;
                    }
                }
            }
            if !changed {
                break;
            }
        }
        let members: Vec<usize> = (0..n).filter(|&i| in_group[i]).collect();
        if members.len() < 2 {
            return false;
        }
        let arities: Vec<usize> = members.iter().map(|&i| split_lambdas(&binds[i].1).0.len()).collect();
        let member_names: Vec<&str> = members.iter().map(|&i| binds[i].0.as_str()).collect();
        let member_exprs: Vec<&Core> = members.iter().map(|&i| &binds[i].1).collect();
        let fvs = free_locals_multi(&member_exprs, &member_names, self.globals);
        if fvs.len() > MAX_LIFT_FV || arities.iter().any(|&a| fvs.len() + a > MAX_LIFT_ARITY) {
            return false;
        }
        // Guard against any shadowing of any group member name or free variable.
        let mut guard_set: HashSet<&str> = fvs.iter().map(String::as_str).collect();
        for &mn in &member_names {
            guard_set.insert(mn);
        }
        if binds_any(body, &guard_set) || binds.iter().any(|(_, r)| binds_any(r, &guard_set)) {
            return false;
        }
        // Check internal and external call arities for every member.
        let mut min_arities = vec![usize::MAX; members.len()];
        let mut any_ext = false;
        for (mi, &idx) in members.iter().enumerate() {
            let name = &binds[idx].0;
            let arity = arities[mi];
            let mut int_min = usize::MAX;
            let mut int_cnt = 0usize;
            for &j in &members {
                let (_, inner_j) = split_lambdas(&binds[j].1);
                scan_call_arities(inner_j, name, &mut int_min, &mut int_cnt);
            }
            let mut ext_min = usize::MAX;
            let mut ext_cnt = 0usize;
            scan_call_arities(body, name, &mut ext_min, &mut ext_cnt);
            for (k, (_, r)) in binds.iter().enumerate() {
                if !in_group[k] {
                    scan_call_arities(r, name, &mut ext_min, &mut ext_cnt);
                }
            }
            if int_cnt + ext_cnt == 0 {
                return false;
            }
            if !fvs.is_empty() {
                if int_min < arity {
                    return false;
                }
                if int_cnt == 0 && ext_min < arity {
                    return false;
                }
                if ext_min < arity && ext_cnt > 1 {
                    return false;
                }
            }
            if ext_cnt > 0 {
                any_ext = true;
            }
            min_arities[mi] = int_min.min(ext_min);
        }
        if !any_ext {
            return false;
        }
        // Use the sound cross-sibling fixpoint numeric kinds for every member (including members
        // called only internally by other group members), clamped by each member's `min_arity`.
        let let_param_kinds = cached_kinds.get_or_insert_with(|| infer_let_param_kinds(binds, body, env, self.numeric));
        let cand: Vec<Vec<u8>> = members
            .iter()
            .enumerate()
            .map(|(mi, &idx)| {
                let arity = arities[mi];
                (0..arity)
                    .map(|j| {
                        if j < min_arities[mi] {
                            let_param_kinds[idx].get(j).copied().unwrap_or(0)
                        } else {
                            0
                        }
                    })
                    .collect()
            })
            .collect();

        // Infer return kinds soundly: a group-wide return kind applies only if every member's
        // non-group-tail-call exits agree on the same numeric kind; otherwise infer per-member
        // ignoring self-calls only.
        let group_sig: Vec<(&str, usize)> =
            members.iter().enumerate().map(|(mi, &idx)| (binds[idx].0.as_str(), arities[mi])).collect();
        let mut member_envs: Vec<HashMap<String, u8>> = members
            .iter()
            .enumerate()
            .map(|(mi, &idx)| {
                let (cparams, _) = split_lambdas(&binds[idx].1);
                let mut body_env: HashMap<String, u8> = HashMap::default();
                for fv in &fvs {
                    if let Some(&k) = env.get(fv) {
                        if k != 0 {
                            body_env.insert(fv.clone(), k);
                        }
                    }
                }
                for (j, p) in cparams.iter().enumerate() {
                    if cand[mi][j] != 0 {
                        body_env.insert((*p).to_string(), cand[mi][j]);
                    }
                }
                body_env
            })
            .collect();
        let mut group_merged: Option<u8> = None;
        let mut group_ok = true;
        for (mi, &idx) in members.iter().enumerate() {
            let (_, cinner) = split_lambdas(&binds[idx].1);
            match infer_return_kind_raw(cinner, &group_sig, &mut member_envs[mi], self.numeric) {
                RetKind::SelfOrFail => {}
                RetKind::Unknown => {
                    group_ok = false;
                    break;
                }
                RetKind::Kind(k) => match group_merged {
                    None => group_merged = Some(k),
                    Some(prev) if prev == k => {}
                    Some(_) => {
                        group_ok = false;
                        break;
                    }
                },
            }
        }
        let ret_kinds: Vec<u8> = if let (true, Some(gk)) = (group_ok, group_merged) {
            vec![gk; members.len()]
        } else {
            members
                .iter()
                .enumerate()
                .map(|(mi, &idx)| {
                    let (_, cinner) = split_lambdas(&binds[idx].1);
                    infer_return_kind_multi(cinner, &[(binds[idx].0.as_str(), arities[mi])], &mut member_envs[mi], self.numeric)
                })
                .collect()
        };

        // Allocate fresh global names, place saturated members' hot params before invariant `fvs`
        // (`params_first`), and record numeric parameter/return kinds.
        let mut rewrites: Vec<(String, String, usize, bool)> = Vec::with_capacity(members.len());
        for (mi, &idx) in members.iter().enumerate() {
            *self.next_id += 1;
            let orig_name = binds[idx].0.clone();
            let lifted_name = self.fresh_global_name(&orig_name);
            self.globals.insert(lifted_name.clone());
            let arity = arities[mi];
            let pf = !fvs.is_empty() && min_arities[mi] >= arity;
            let mut full_kinds: Vec<u8> = Vec::with_capacity(fvs.len() + arity);
            if pf {
                full_kinds.extend_from_slice(&cand[mi]);
                for fv in &fvs {
                    full_kinds.push(env.get(fv).copied().unwrap_or(0));
                }
            } else {
                for fv in &fvs {
                    full_kinds.push(env.get(fv).copied().unwrap_or(0));
                }
                full_kinds.extend_from_slice(&cand[mi]);
            }
            if full_kinds.iter().any(|&k| k != 0) {
                self.numeric.local.params.insert(lifted_name.clone(), full_kinds);
            }
            if ret_kinds[mi] != 0 {
                self.numeric.local.results.insert(lifted_name.clone(), (fvs.len() + arity, ret_kinds[mi]));
            }
            rewrites.push((orig_name, lifted_name, arity, pf));
        }
        // Emit lifted top-level bindings with all group members rewritten.
        for (mi, &idx) in members.iter().enumerate() {
            let pf_self = rewrites[mi].3;
            let lifted_body = if pf_self {
                let (cparams, cinner) = split_lambdas(&binds[idx].1);
                let mut inner = cinner.clone();
                for (from, to, arity, pf) in &rewrites {
                    if *pf {
                        subst_lifted_params_first(&mut inner, from, to, *arity, &fvs);
                    } else {
                        subst_lifted(&mut inner, from, to, &fvs);
                    }
                }
                let mut lb = inner;
                for fv in fvs.iter().rev() {
                    lb = Core::Lam(fv.clone(), Box::new(lb));
                }
                for p in cparams.iter().rev() {
                    lb = Core::Lam((*p).to_string(), Box::new(lb));
                }
                lb
            } else {
                let mut lb = binds[idx].1.clone();
                for (from, to, arity, pf) in &rewrites {
                    if *pf {
                        subst_lifted_params_first(&mut lb, from, to, *arity, &fvs);
                    } else {
                        subst_lifted(&mut lb, from, to, &fvs);
                    }
                }
                for fv in fvs.iter().rev() {
                    lb = Core::Lam(fv.clone(), Box::new(lb));
                }
                lb
            };
            self.lifted.push(TopBind { name: rewrites[mi].1.clone(), body: lifted_body });
        }
        // Rewrite remaining siblings and body, then remove lifted members from `binds`.
        for (k, (_, r)) in binds.iter_mut().enumerate() {
            if !in_group[k] {
                for (from, to, arity, pf) in &rewrites {
                    if *pf {
                        subst_lifted_params_first(r, from, to, *arity, &fvs);
                    } else {
                        subst_lifted(r, from, to, &fvs);
                    }
                }
            }
        }
        for (from, to, arity, pf) in &rewrites {
            if *pf {
                subst_lifted_params_first(body, from, to, *arity, &fvs);
            } else {
                subst_lifted(body, from, to, &fvs);
            }
        }
        let mut keep_idx = 0usize;
        binds.retain(|_| {
            let keep = !in_group[keep_idx];
            keep_idx += 1;
            keep
        });
        true
    }

    fn fresh_global_name(&mut self, local_name: &str) -> String {
        let base = local_name.split('%').next().unwrap_or("lift");
        loop {
            let cand = format!("{}$lift${base}${}", self.owner, *self.next_id);
            if !self.globals.contains(&cand) {
                return cand;
            }
            *self.next_id += 1;
        }
    }
}

/// Leading lambda parameters and inner body.
fn split_lambdas(e: &Core) -> (Vec<&str>, &Core) {
    let mut params = Vec::new();
    let mut cur = e;
    while let Core::Lam(p, b) = cur {
        params.push(p.as_str());
        cur = b;
    }
    (params, cur)
}

/// Application spine `(head, [arg0, arg1, ...])`.
fn spine(mut e: &Core) -> (&Core, Vec<&Core>) {
    let mut args = Vec::new();
    while let Core::App(f, a) = e {
        args.push(a.as_ref());
        e = f;
    }
    args.reverse();
    (e, args)
}

fn mentions(e: &Core, x: &str) -> bool {
    match e {
        Core::Var(v) => v == x,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => mentions(f, x) || mentions(a, x),
        Core::Lam(p, b) => p != x && mentions(b, x),
        Core::Let(binds, body) => {
            !binds.iter().any(|(n, _)| n == x)
                && (binds.iter().any(|(_, r)| mentions(r, x)) || mentions(body, x))
        }
        Core::Case(s, b, alts) => {
            mentions(s, x)
                || (b != x
                    && alts.iter().any(|a| match a {
                        Alt::Con(_, fs, body) => !fs.iter().any(|f| f == x) && mentions(body, x),
                        Alt::Lit(_, body) | Alt::Default(body) => mentions(body, x),
                    }))
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions(a, x)),
    }
}

/// Mirrors `stg::tail_calls` so we never lift a non-recursive STG join point. Past
/// `JOIN_CHECK_FUEL` nodes it gives up and answers false: the binding is lifted like any other.
fn is_join_point(j: &str, arity: usize, body: &Core) -> bool {
    fn tail_calls(e: &Core, j: &str, n: usize, fuel: &mut usize) -> bool {
        if *fuel == 0 {
            return false;
        }
        *fuel -= 1;
        match e {
            Core::Var(v) => v != j || n == 0,
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(..) => {
                let (f, args) = spine(e);
                match f {
                    Core::Var(v) if v == j => args.len() == n && args.iter().all(|a| !mentions(a, j)),
                    _ => !mentions(e, j),
                }
            }
            Core::Lam(x, b) => x == j || !mentions(b, j),
            Core::Let(binds, body) => {
                if binds.iter().any(|(x, _)| x == j) {
                    return true;
                }
                if let [(jn, jrhs)] = &binds[..] {
                    let (jps, jcode) = split_lambdas(jrhs);
                    if !mentions(jrhs, jn) && tail_calls(body, jn, jps.len(), fuel) {
                        let shadowed = jps.iter().any(|p| *p == j);
                        return (shadowed || tail_calls(jcode, j, n, fuel)) && tail_calls(body, j, n, fuel);
                    }
                }
                binds.iter().all(|(_, r)| !mentions(r, j)) && tail_calls(body, j, n, fuel)
            }
            Core::Case(s, b, alts) => {
                !mentions(s, j)
                    && (b == j
                        || alts.iter().all(|a| match a {
                            Alt::Con(_, fs, body) => fs.iter().any(|f| f == j) || tail_calls(body, j, n, fuel),
                            Alt::Lit(_, body) | Alt::Default(body) => tail_calls(body, j, n, fuel),
                        }))
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                !mentions(&args[0], j) && tail_calls(&args[1], j, n, fuel)
            }
            Core::Prim(p, args) if SAFE_IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
                tail_calls(&args[0], j, n, fuel)
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| !mentions(a, j)),
        }
    }
    let mut fuel = JOIN_CHECK_FUEL;
    tail_calls(body, j, arity, &mut fuel)
}

/// Work allowed for one `is_join_point` check (nodes visited); past it the binding is not taken
/// for a join point. A nested single `let` walks its body twice, so deep chains of them would
/// otherwise cost twice as much per level (ShellCheck's parser).
const JOIN_CHECK_FUEL: usize = 1 << 16;

/// Free local variables of `e`, excluding `self_name` and `globals`, in deterministic order.
fn free_locals(e: &Core, self_name: &str, globals: &GlobalsView<'_>) -> Vec<String> {
    free_locals_multi(&[e], &[self_name], globals)
}

/// Free local variables across `exprs`, excluding `excluded` and `globals`, in deterministic order.
fn free_locals_multi(exprs: &[&Core], excluded: &[&str], globals: &GlobalsView<'_>) -> Vec<String> {
    fn walk<'a>(
        e: &'a Core,
        bound: &mut HashSet<&'a str>,
        globals: &GlobalsView<'_>,
        seen: &mut HashSet<&'a str>,
        out: &mut Vec<String>,
    ) {
        match e {
            Core::Var(v) => {
                let s = v.as_str();
                if !bound.contains(s) && !globals.contains(s) && seen.insert(s) {
                    out.push(v.clone());
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                walk(f, bound, globals, seen, out);
                walk(a, bound, globals, seen, out);
            }
            Core::Lam(p, b) => {
                let inserted = bound.insert(p.as_str());
                walk(b, bound, globals, seen, out);
                if inserted {
                    bound.remove(p.as_str());
                }
            }
            Core::Let(binds, body) => {
                let mut added = Vec::new();
                for (n, _) in binds {
                    if bound.insert(n.as_str()) {
                        added.push(n.as_str());
                    }
                }
                for (_, r) in binds {
                    walk(r, bound, globals, seen, out);
                }
                walk(body, bound, globals, seen, out);
                for n in added {
                    bound.remove(n);
                }
            }
            Core::Case(s, b, alts) => {
                walk(s, bound, globals, seen, out);
                let b_ins = bound.insert(b.as_str());
                for alt in alts {
                    match alt {
                        Alt::Con(_, fs, body) => {
                            let mut added = Vec::new();
                            for f in fs {
                                if bound.insert(f.as_str()) {
                                    added.push(f.as_str());
                                }
                            }
                            walk(body, bound, globals, seen, out);
                            for f in added {
                                bound.remove(f);
                            }
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => walk(body, bound, globals, seen, out),
                    }
                }
                if b_ins {
                    bound.remove(b.as_str());
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    walk(a, bound, globals, seen, out);
                }
            }
        }
    }
    let mut bound = HashSet::default();
    for &ex in excluded {
        bound.insert(ex);
    }
    let mut seen = HashSet::default();
    let mut out = Vec::new();
    for e in exprs {
        walk(e, &mut bound, globals, &mut seen, &mut out);
    }
    out
}

/// Whether `e` introduces a binder whose name is in `names`.
fn binds_any(e: &Core, names: &HashSet<&str>) -> bool {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => binds_any(f, names) || binds_any(a, names),
        Core::Lam(p, b) => names.contains(p.as_str()) || binds_any(b, names),
        Core::Let(binds, body) => {
            binds.iter().any(|(n, _)| names.contains(n.as_str()))
                || binds.iter().any(|(_, r)| binds_any(r, names))
                || binds_any(body, names)
        }
        Core::Case(s, b, alts) => {
            binds_any(s, names)
                || names.contains(b.as_str())
                || alts.iter().any(|a| match a {
                    Alt::Con(_, fs, body) => {
                        fs.iter().any(|f| names.contains(f.as_str())) || binds_any(body, names)
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => binds_any(body, names),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| binds_any(a, names)),
    }
}

/// Scans every occurrence of `target` in `e`, recording the minimum applied argument count and
/// total occurrence count.
fn scan_call_arities(e: &Core, target: &str, min_arity: &mut usize, count: &mut usize) {
    match e {
        Core::Var(v) if v == target => {
            *min_arity = 0;
            *count += 1;
        }
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let (head, args) = spine(e);
            if matches!(head, Core::Var(v) if v == target) {
                *min_arity = (*min_arity).min(args.len());
                *count += 1;
            } else {
                scan_call_arities(head, target, min_arity, count);
            }
            for a in args {
                scan_call_arities(a, target, min_arity, count);
            }
        }
        Core::Lam(p, b) => {
            if p != target {
                scan_call_arities(b, target, min_arity, count);
            }
        }
        Core::Let(binds, body) => {
            if binds.iter().any(|(n, _)| n == target) {
                return;
            }
            for (_, r) in binds {
                scan_call_arities(r, target, min_arity, count);
            }
            scan_call_arities(body, target, min_arity, count);
        }
        Core::Case(s, b, alts) => {
            scan_call_arities(s, target, min_arity, count);
            if b == target {
                return;
            }
            for alt in alts {
                match alt {
                    Alt::Con(_, fs, body) => {
                        if !fs.iter().any(|f| f == target) {
                            scan_call_arities(body, target, min_arity, count);
                        }
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        scan_call_arities(body, target, min_arity, count);
                    }
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                scan_call_arities(a, target, min_arity, count);
            }
        }
    }
}

/// Replaces every occurrence of `Core::Var(from)` with `Core::Var(to)` applied to `fvs`.
fn subst_lifted(e: &mut Core, from: &str, to: &str, fvs: &[String]) {
    match e {
        Core::Var(v) if v == from => {
            let mut app = Core::Var(to.to_string());
            for fv in fvs {
                app = Core::App(Box::new(app), Box::new(Core::Var(fv.clone())));
            }
            *e = app;
        }
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            subst_lifted(f, from, to, fvs);
            subst_lifted(a, from, to, fvs);
        }
        Core::Lam(p, b) => {
            if p != from {
                subst_lifted(b, from, to, fvs);
            }
        }
        Core::Let(binds, body) => {
            if binds.iter().any(|(n, _)| n == from) {
                return;
            }
            for (_, r) in binds {
                subst_lifted(r, from, to, fvs);
            }
            subst_lifted(body, from, to, fvs);
        }
        Core::Case(s, b, alts) => {
            subst_lifted(s, from, to, fvs);
            if b == from {
                return;
            }
            for alt in alts {
                match alt {
                    Alt::Con(_, fs, body) => {
                        if !fs.iter().any(|f| f == from) {
                            subst_lifted(body, from, to, fvs);
                        }
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => subst_lifted(body, from, to, fvs),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                subst_lifted(a, from, to, fvs);
            }
        }
    }
}

/// Replaces every saturated application `from a0..a_{arity-1} [extra...]` with
/// `to a0..a_{arity-1} fv0..fvk [extra...]`, recursively rewriting inside all arguments.
fn subst_lifted_params_first(e: &mut Core, from: &str, to: &str, arity: usize, fvs: &[String]) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut cur = &*e;
            let mut nargs = 0usize;
            while let Core::App(f, _) = cur {
                nargs += 1;
                cur = f;
            }
            if matches!(cur, Core::Var(v) if v == from) && nargs >= arity {
                let mut args = Vec::with_capacity(nargs);
                let mut owned = std::mem::replace(e, Core::Fail(String::new()));
                while let Core::App(f, a) = owned {
                    args.push(*a);
                    owned = *f;
                }
                args.reverse();
                for a in &mut args {
                    subst_lifted_params_first(a, from, to, arity, fvs);
                }
                let mut app = Core::Var(to.to_string());
                let mut iter = args.into_iter();
                for _ in 0..arity {
                    let a = iter.next().unwrap();
                    app = Core::App(Box::new(app), Box::new(a));
                }
                for fv in fvs {
                    app = Core::App(Box::new(app), Box::new(Core::Var(fv.clone())));
                }
                for a in iter {
                    app = Core::App(Box::new(app), Box::new(a));
                }
                *e = app;
            } else if let Core::App(f, a) = e {
                subst_lifted_params_first(f, from, to, arity, fvs);
                subst_lifted_params_first(a, from, to, arity, fvs);
            }
        }
        Core::Lam(p, b) => {
            if p != from {
                subst_lifted_params_first(b, from, to, arity, fvs);
            }
        }
        Core::Let(binds, body) => {
            if binds.iter().any(|(n, _)| n == from) {
                return;
            }
            for (_, r) in binds {
                subst_lifted_params_first(r, from, to, arity, fvs);
            }
            subst_lifted_params_first(body, from, to, arity, fvs);
        }
        Core::Case(s, b, alts) => {
            subst_lifted_params_first(s, from, to, arity, fvs);
            if b == from {
                return;
            }
            for alt in alts {
                match alt {
                    Alt::Con(_, fs, body) => {
                        if !fs.iter().any(|f| f == from) {
                            subst_lifted_params_first(body, from, to, arity, fvs);
                        }
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => {
                        subst_lifted_params_first(body, from, to, arity, fvs);
                    }
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                subst_lifted_params_first(a, from, to, arity, fvs);
            }
        }
    }
}

/// Updates `env` with monomorphic numeric field kinds from `numeric.params` for a constructor
/// pattern `Alt::Con(con, fields, _)` (removing shadowed bindings for non-numeric fields),
/// recording previous entries in `saved` for restoration.
fn bind_con_field_kinds_undo(
    env: &mut HashMap<String, u8>,
    con: &str,
    fields: &[String],
    numeric: &NumericView<'_>,
    saved: &mut Vec<(String, Option<u8>)>,
) {
    let con_params = numeric.get_params(con).filter(|np| np.len() == fields.len());
    for (i, f) in fields.iter().enumerate() {
        let prev = if let Some(k) = con_params.and_then(|np| np.get(i).copied()).filter(|&k| k != 0) {
            env.insert(f.clone(), k)
        } else {
            env.remove(f)
        };
        saved.push((f.clone(), prev));
    }
}

fn expr_kind(e: &Core, env: &mut HashMap<String, u8>, numeric: &NumericView<'_>) -> u8 {
    let mut budget = 32usize;
    expr_kind_bounded(e, env, numeric, &mut budget)
}

fn expr_kind_bounded(
    e: &Core,
    env: &mut HashMap<String, u8>,
    numeric: &NumericView<'_>,
    budget: &mut usize,
) -> u8 {
    if *budget == 0 {
        return 0;
    }
    *budget -= 1;
    match e {
        Core::Lit(Lit::Int(_)) => NUM_INT,
        Core::Lit(Lit::Char(_)) => NUM_CHAR,
        Core::Lit(Lit::Double(_)) => NUM_DOUBLE,
        Core::Lit(_) | Core::Fail(_) | Core::Con(..) | Core::Lam(..) => 0,
        Core::Var(v) => env.get(v).copied().unwrap_or(0),
        Core::Prim(p, args) => {
            if let Some(k) = prim_numeric_result_kind(p) {
                k
            } else if p == "seq" && args.len() == 2 {
                expr_kind_bounded(&args[1], env, numeric, budget)
            } else if SAFE_IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 {
                expr_kind_bounded(&args[0], env, numeric, budget)
            } else {
                0
            }
        }
        Core::App(..) => {
            let (head, args) = spine(e);
            if let Core::Var(g) = head {
                if let Some(&(arity, kind)) = numeric.get_result(g.as_str()) {
                    if args.len() == arity {
                        return kind;
                    }
                }
            }
            0
        }
        Core::Let(binds, body) => {
            let mut saved = Vec::with_capacity(binds.len());
            for (n, _) in binds {
                saved.push((n.clone(), env.remove(n)));
            }
            for (n, r) in binds {
                if !matches!(r, Core::Lam(..)) && !mentions(r, n) {
                    let k = expr_kind_bounded(r, env, numeric, budget);
                    if k != 0 {
                        env.insert(n.clone(), k);
                    }
                }
            }
            let res = expr_kind_bounded(body, env, numeric, budget);
            restore_env(env, saved);
            res
        }
        Core::Case(scrut, binder, alts) => {
            let sk = expr_kind_bounded(scrut, env, numeric, budget);
            let prev_b = if sk != 0 {
                env.insert(binder.clone(), sk)
            } else {
                env.remove(binder)
            };
            let mut merged: Option<u8> = None;
            let mut failed = false;
            for alt in alts {
                let k = match alt {
                    Alt::Con(con, fs, b) => {
                        if matches!(b, Core::Fail(_)) {
                            continue;
                        }
                        let mut saved_fs = Vec::with_capacity(fs.len());
                        bind_con_field_kinds_undo(env, con, fs, numeric, &mut saved_fs);
                        let res = expr_kind_bounded(b, env, numeric, budget);
                        restore_env(env, saved_fs);
                        res
                    }
                    Alt::Lit(lit, b) => {
                        if matches!(b, Core::Fail(_)) {
                            continue;
                        }
                        let lit_k = match lit {
                            Lit::Int(_) => NUM_INT,
                            Lit::Char(_) => NUM_CHAR,
                            Lit::Double(_) => NUM_DOUBLE,
                            _ => 0,
                        };
                        if lit_k != 0 {
                            let prev_lit = env.insert(binder.clone(), lit_k);
                            let res = expr_kind_bounded(b, env, numeric, budget);
                            restore_one(env, binder, prev_lit);
                            res
                        } else {
                            expr_kind_bounded(b, env, numeric, budget)
                        }
                    }
                    Alt::Default(b) => {
                        if matches!(b, Core::Fail(_)) {
                            continue;
                        }
                        expr_kind_bounded(b, env, numeric, budget)
                    }
                };
                if k == 0 {
                    failed = true;
                    break;
                }
                match merged {
                    None => merged = Some(k),
                    Some(prev) if prev == k => {}
                    Some(_) => {
                        failed = true;
                        break;
                    }
                }
            }
            restore_one(env, binder, prev_b);
            if failed { 0 } else { merged.unwrap_or(0) }
        }
    }
}

/// Soundly infers numeric parameter kinds (`NUM_INT`, `NUM_CHAR`, `NUM_DOUBLE`, or `0` = boxed)
/// for every lambda binding in `binds` via a monotone reachability + meet-semilattice fixpoint
/// seeded from `body` and non-lambda bindings in `binds`.
///
/// Any reachable mention of a lambda binding marks it reached (so calls inside its body are
/// propagated), and any bare/under-applied occurrence forces missing parameter positions to `0`.
/// Unreached bindings conservatively stay `0`.
fn infer_let_param_kinds(
    binds: &[(String, Core)],
    body: &Core,
    env: &mut HashMap<String, u8>,
    numeric: &NumericView<'_>,
) -> Vec<Vec<u8>> {
    let n = binds.len();
    let mut target_map: HashMap<&str, usize> = HashMap::default();
    let mut arities: Vec<usize> = Vec::with_capacity(n);
    for (i, (name, rhs)) in binds.iter().enumerate() {
        target_map.insert(name.as_str(), i);
        arities.push(split_lambdas(rhs).0.len());
    }

    let mut saved_outer = Vec::with_capacity(n);
    for (name, _) in binds {
        saved_outer.push((name.clone(), env.remove(name)));
    }
    // Propagate non-recursive non-lambda numeric bindings in `binds` into `env`.
    for _ in 0..2 {
        let mut added = false;
        for (i, (name, rhs)) in binds.iter().enumerate() {
            if arities[i] == 0 && !env.contains_key(name) && !mentions(rhs, name) {
                let k = expr_kind(rhs, env, numeric);
                if k != 0 {
                    env.insert(name.clone(), k);
                    added = true;
                }
            }
        }
        if !added {
            break;
        }
    }

    let mut reached: Vec<bool> = arities.iter().map(|&a| a == 0).collect();
    let mut state: Vec<Vec<Option<u8>>> = arities.iter().map(|&a| vec![None; a]).collect();

    fn merge_kind(slot: &mut Option<u8>, k: u8) -> bool {
        let next = match *slot {
            None => Some(k),
            Some(prev) if prev == k => Some(prev),
            Some(_) => Some(0),
        };
        if next != *slot {
            *slot = next;
            true
        } else {
            false
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn scan<'a>(
        e: &'a Core,
        target_map: &HashMap<&str, usize>,
        arities: &[usize],
        env: &mut HashMap<String, u8>,
        shadowed: &mut HashMap<&'a str, usize>,
        numeric: &NumericView<'_>,
        reached: &mut [bool],
        state: &mut [Vec<Option<u8>>],
    ) -> bool {
        let mut changed = false;
        match e {
            Core::Var(v) => {
                if !shadowed.contains_key(v.as_str()) {
                    if let Some(&idx) = target_map.get(v.as_str()) {
                        if !reached[idx] {
                            reached[idx] = true;
                            changed = true;
                        }
                        // Bare/escaping reference: all parameters may receive unknown boxed args.
                        for slot in &mut state[idx] {
                            changed |= merge_kind(slot, 0);
                        }
                    }
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let (head, args) = spine(e);
                let handled = match head {
                    Core::Var(v) if !shadowed.contains_key(v.as_str()) => {
                        if let Some(&idx) = target_map.get(v.as_str()) {
                            if !reached[idx] {
                                reached[idx] = true;
                                changed = true;
                            }
                            let arity = arities[idx];
                            for j in 0..arity {
                                let k = if j < args.len() {
                                    expr_kind(args[j], env, numeric)
                                } else {
                                    0
                                };
                                changed |= merge_kind(&mut state[idx][j], k);
                            }
                            true
                        } else {
                            false
                        }
                    }
                    _ => false,
                };
                if !handled {
                    changed |= scan(head, target_map, arities, env, shadowed, numeric, reached, state);
                }
                for a in args {
                    changed |= scan(a, target_map, arities, env, shadowed, numeric, reached, state);
                }
            }
            Core::Lam(p, b) => {
                let prev = env.remove(p);
                let shad = target_map.contains_key(p.as_str());
                if shad {
                    *shadowed.entry(p.as_str()).or_insert(0) += 1;
                }
                changed |= scan(b, target_map, arities, env, shadowed, numeric, reached, state);
                if shad {
                    let c = shadowed.get_mut(p.as_str()).unwrap();
                    *c -= 1;
                    if *c == 0 {
                        shadowed.remove(p.as_str());
                    }
                }
                restore_one(env, p, prev);
            }
            Core::Let(inner_binds, inner_body) => {
                let mut saved_env = Vec::with_capacity(inner_binds.len());
                let mut shad_names: Vec<&str> = Vec::new();
                for (name, _) in inner_binds {
                    saved_env.push((name.clone(), env.remove(name)));
                    if target_map.contains_key(name.as_str()) {
                        *shadowed.entry(name.as_str()).or_insert(0) += 1;
                        shad_names.push(name.as_str());
                    }
                }
                for (name, rhs) in inner_binds {
                    changed |= scan(rhs, target_map, arities, env, shadowed, numeric, reached, state);
                    if !matches!(rhs, Core::Lam(..)) && !mentions(rhs, name) {
                        let k = expr_kind(rhs, env, numeric);
                        if k != 0 {
                            env.insert(name.clone(), k);
                        }
                    }
                }
                changed |= scan(inner_body, target_map, arities, env, shadowed, numeric, reached, state);
                for s in shad_names {
                    let c = shadowed.get_mut(s).unwrap();
                    *c -= 1;
                    if *c == 0 {
                        shadowed.remove(s);
                    }
                }
                restore_env(env, saved_env);
            }
            Core::Case(scrut, binder, alts) => {
                changed |= scan(scrut, target_map, arities, env, shadowed, numeric, reached, state);
                let sk = expr_kind(scrut, env, numeric);
                let prev_b = if sk != 0 {
                    env.insert(binder.clone(), sk)
                } else {
                    env.remove(binder)
                };
                let shad_b = target_map.contains_key(binder.as_str());
                if shad_b {
                    *shadowed.entry(binder.as_str()).or_insert(0) += 1;
                }
                for alt in alts {
                    match alt {
                        Alt::Con(con, fs, b) => {
                            let mut saved_fs = Vec::with_capacity(fs.len());
                            bind_con_field_kinds_undo(env, con, fs, numeric, &mut saved_fs);
                            let mut shad_fs: Vec<&str> = Vec::new();
                            for f in fs {
                                if target_map.contains_key(f.as_str()) {
                                    *shadowed.entry(f.as_str()).or_insert(0) += 1;
                                    shad_fs.push(f.as_str());
                                }
                            }
                            changed |= scan(b, target_map, arities, env, shadowed, numeric, reached, state);
                            for s in shad_fs {
                                let c = shadowed.get_mut(s).unwrap();
                                *c -= 1;
                                if *c == 0 {
                                    shadowed.remove(s);
                                }
                            }
                            restore_env(env, saved_fs);
                        }
                        Alt::Lit(lit, b) => {
                            let lit_k = match lit {
                                Lit::Int(_) => NUM_INT,
                                Lit::Char(_) => NUM_CHAR,
                                Lit::Double(_) => NUM_DOUBLE,
                                _ => 0,
                            };
                            if lit_k != 0 {
                                let prev_lit = env.insert(binder.clone(), lit_k);
                                changed |= scan(b, target_map, arities, env, shadowed, numeric, reached, state);
                                restore_one(env, binder, prev_lit);
                            } else {
                                changed |= scan(b, target_map, arities, env, shadowed, numeric, reached, state);
                            }
                        }
                        Alt::Default(b) => {
                            changed |= scan(b, target_map, arities, env, shadowed, numeric, reached, state);
                        }
                    }
                }
                if shad_b {
                    let c = shadowed.get_mut(binder.as_str()).unwrap();
                    *c -= 1;
                    if *c == 0 {
                        shadowed.remove(binder.as_str());
                    }
                }
                restore_one(env, binder, prev_b);
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    changed |= scan(a, target_map, arities, env, shadowed, numeric, reached, state);
                }
            }
        }
        changed
    }

    // Seed from `body` and every non-lambda binding in `binds`.
    let mut shadowed: HashMap<&str, usize> = HashMap::default();
    scan(body, &target_map, &arities, env, &mut shadowed, numeric, &mut reached, &mut state);
    for (i, (_, rhs)) in binds.iter().enumerate() {
        if arities[i] == 0 {
            scan(rhs, &target_map, &arities, env, &mut shadowed, numeric, &mut reached, &mut state);
        }
    }

    // Monotone fixpoint over reached lambda bindings.
    loop {
        let mut changed = false;
        for (i, (_, rhs)) in binds.iter().enumerate() {
            if arities[i] == 0 || !reached[i] {
                continue;
            }
            let (params, inner) = split_lambdas(rhs);
            let mut saved_params = Vec::with_capacity(params.len());
            let mut shad_params: Vec<&str> = Vec::new();
            for (j, &p) in params.iter().enumerate() {
                let prev = match state[i][j] {
                    Some(k) if k != 0 => env.insert(p.to_string(), k),
                    _ => env.remove(p),
                };
                saved_params.push((p.to_string(), prev));
                if target_map.contains_key(p) {
                    *shadowed.entry(p).or_insert(0) += 1;
                    shad_params.push(p);
                }
            }
            changed |= scan(inner, &target_map, &arities, env, &mut shadowed, numeric, &mut reached, &mut state);
            for s in shad_params {
                let c = shadowed.get_mut(s).unwrap();
                *c -= 1;
                if *c == 0 {
                    shadowed.remove(s);
                }
            }
            restore_env(env, saved_params);
        }
        if !changed {
            break;
        }
    }

    restore_env(env, saved_outer);

    state
        .into_iter()
        .enumerate()
        .map(|(i, ks)| {
            if reached[i] {
                ks.into_iter().map(|k| k.unwrap_or(0)).collect()
            } else {
                vec![0; ks.len()]
            }
        })
        .collect()
}

enum RetKind {
    SelfOrFail,
    Kind(u8),
    Unknown,
}

/// Infers whether every non-tail-call (to any `(name, arity)` in `ignored_calls`), non-failing
/// return path of `e` produces the same numeric kind (`NUM_INT`, `NUM_CHAR`, or `NUM_DOUBLE`).
fn infer_return_kind_raw(
    e: &Core,
    ignored_calls: &[(&str, usize)],
    env: &mut HashMap<String, u8>,
    numeric: &NumericView<'_>,
) -> RetKind {
    match e {
        Core::Fail(_) => RetKind::SelfOrFail,
        Core::App(..) => {
            let (head, args) = spine(e);
            if let Core::Var(v) = head {
                if ignored_calls.iter().any(|&(name, arity)| v == name && args.len() == arity) {
                    return RetKind::SelfOrFail;
                }
            }
            let k = expr_kind(e, env, numeric);
            if k != 0 { RetKind::Kind(k) } else { RetKind::Unknown }
        }
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            infer_return_kind_raw(&args[1], ignored_calls, env, numeric)
        }
        Core::Prim(p, args) if SAFE_IDENTITY_PRIMS.contains(&p.as_str()) && args.len() == 1 => {
            infer_return_kind_raw(&args[0], ignored_calls, env, numeric)
        }
        Core::Let(binds, body) => {
            let mut saved = Vec::with_capacity(binds.len());
            for (n, _) in binds {
                saved.push((n.clone(), env.remove(n)));
            }
            for (n, r) in binds {
                if !matches!(r, Core::Lam(..)) && !mentions(r, n) {
                    let k = expr_kind(r, env, numeric);
                    if k != 0 {
                        env.insert(n.clone(), k);
                    }
                }
            }
            let res = infer_return_kind_raw(body, ignored_calls, env, numeric);
            restore_env(env, saved);
            res
        }
        Core::Case(scrut, binder, alts) => {
            let sk = expr_kind(scrut, env, numeric);
            let prev_b = if sk != 0 {
                env.insert(binder.clone(), sk)
            } else {
                env.remove(binder)
            };
            let mut merged: Option<u8> = None;
            let mut unknown = false;
            for alt in alts {
                let r = match alt {
                    Alt::Con(con, fs, b) => {
                        let mut saved_fs = Vec::with_capacity(fs.len());
                        bind_con_field_kinds_undo(env, con, fs, numeric, &mut saved_fs);
                        let res = infer_return_kind_raw(b, ignored_calls, env, numeric);
                        restore_env(env, saved_fs);
                        res
                    }
                    Alt::Lit(lit, b) => {
                        let lit_k = match lit {
                            Lit::Int(_) => NUM_INT,
                            Lit::Char(_) => NUM_CHAR,
                            Lit::Double(_) => NUM_DOUBLE,
                            _ => 0,
                        };
                        if lit_k != 0 {
                            let prev_lit = env.insert(binder.clone(), lit_k);
                            let res = infer_return_kind_raw(b, ignored_calls, env, numeric);
                            restore_one(env, binder, prev_lit);
                            res
                        } else {
                            infer_return_kind_raw(b, ignored_calls, env, numeric)
                        }
                    }
                    Alt::Default(b) => infer_return_kind_raw(b, ignored_calls, env, numeric),
                };
                match r {
                    RetKind::SelfOrFail => {}
                    RetKind::Unknown => {
                        unknown = true;
                        break;
                    }
                    RetKind::Kind(k) => match merged {
                        None => merged = Some(k),
                        Some(prev) if prev == k => {}
                        Some(_) => {
                            unknown = true;
                            break;
                        }
                    },
                }
            }
            restore_one(env, binder, prev_b);
            if unknown {
                RetKind::Unknown
            } else {
                match merged {
                    Some(k) => RetKind::Kind(k),
                    None => RetKind::SelfOrFail,
                }
            }
        }
        _ => {
            let k = expr_kind(e, env, numeric);
            if k != 0 { RetKind::Kind(k) } else { RetKind::Unknown }
        }
    }
}

fn infer_return_kind_multi(
    e: &Core,
    ignored_calls: &[(&str, usize)],
    env: &mut HashMap<String, u8>,
    numeric: &NumericView<'_>,
) -> u8 {
    match infer_return_kind_raw(e, ignored_calls, env, numeric) {
        RetKind::Kind(k) => k,
        RetKind::SelfOrFail | RetKind::Unknown => 0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn app(f: Core, args: Vec<Core>) -> Core {
        args.into_iter().fold(f, |acc, a| Core::App(Box::new(acc), Box::new(a)))
    }

    #[test]
    fn lifts_local_recursive_loop_with_numeric_params_and_return() {
        // Test.sum n = let go = \i acc -> case i <=# n of 1# -> case acc +# i of acc' -> go (i +# 1#) acc'; _ -> acc in go 1# 0#
        let go_body = Core::Case(
            Box::new(Core::Prim("<=#".into(), vec![Core::Var("i%2".into()), Core::Var("n%1".into())])),
            "c%4".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Case(
                        Box::new(Core::Prim("+#".into(), vec![Core::Var("acc%5".into()), Core::Var("i%2".into())])),
                        "acc'%6".into(),
                        vec![Alt::Default(app(
                            Core::Var("go%3".into()),
                            vec![
                                Core::Prim("+#".into(), vec![Core::Var("i%2".into()), Core::Lit(Lit::Int(1))]),
                                Core::Var("acc'%6".into()),
                            ],
                        ))],
                    ),
                ),
                Alt::Default(Core::Var("acc%5".into())),
            ],
        );
        let top = TopBind {
            name: "Test.sum".into(),
            body: Core::Lam(
                "n%1".into(),
                Box::new(Core::Let(
                    vec![(
                        "go%3".into(),
                        Core::Lam("i%2".into(), Box::new(Core::Lam("acc%5".into(), Box::new(go_body)))),
                    )],
                    Box::new(app(Core::Var("go%3".into()), vec![Core::Lit(Lit::Int(1)), Core::Lit(Lit::Int(0))])),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.sum".into(), vec![NUM_INT]);
        numeric.results.insert("Test.sum".into(), (1, NUM_INT));

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 2);
        let lifted = &binds[1];
        assert!(lifted.name.starts_with("Test.sum$lift$go$"));
        assert_eq!(numeric.params.get(&lifted.name), Some(&vec![NUM_INT, NUM_INT, NUM_INT]));
        assert_eq!(numeric.results.get(&lifted.name), Some(&(3, NUM_INT)));
        // Lowering to STG should give the lifted loop a 3-raw-param worker returning raw.
        let prog = crate::native::stg::Lowering::program(&binds, &numeric);
        let (wc, raw) = prog.globals[1].worker.as_ref().expect("lifted loop gets worker");
        assert_eq!(raw, &vec![true, true, true]);
        assert!(wc.ret_raw);
        assert_eq!(wc.arity, 0);
        assert_eq!(wc.raw_args.len(), 3);
    }

    #[test]
    fn non_numeric_recursive_argument_prevents_unsound_numeric_inference() {
        // go is initially called with 1#, but recursively passes an unknown variable `u%9`.
        let go_body = Core::Case(
            Box::new(Core::Var("x%2".into())),
            "b%3".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                Alt::Default(app(Core::Var("go%1".into()), vec![Core::Var("u%9".into())])),
            ],
        );
        let top = TopBind {
            name: "Test.bad".into(),
            body: Core::Lam(
                "u%9".into(),
                Box::new(Core::Let(
                    vec![("go%1".into(), Core::Lam("x%2".into(), Box::new(go_body)))],
                    Box::new(app(Core::Var("go%1".into()), vec![Core::Lit(Lit::Int(1))])),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 2);
        let lifted = &binds[1];
        assert!(!numeric.params.contains_key(&lifted.name));
    }

    #[test]
    fn join_points_are_not_lifted() {
        let top = TopBind {
            name: "Test.jp".into(),
            body: Core::Lam(
                "x%1".into(),
                Box::new(Core::Let(
                    vec![("j%2".into(), Core::Lam("y%3".into(), Box::new(Core::Var("y%3".into()))))],
                    Box::new(Core::Case(
                        Box::new(Core::Var("x%1".into())),
                        "b%4".into(),
                        vec![
                            Alt::Lit(Lit::Int(0), app(Core::Var("j%2".into()), vec![Core::Lit(Lit::Int(1))])),
                            Alt::Default(app(Core::Var("j%2".into()), vec![Core::Lit(Lit::Int(2))])),
                        ],
                    )),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();
        lambda_lift(&mut binds, &mut numeric);
        assert_eq!(binds.len(), 1);
    }

    #[test]
    fn lifted_loop_infers_double_params_from_monomorphic_con_fields() {
        // Test.f p = case p of P px py -> let go = \acc -> case acc <## px of 1# -> go (acc +## py); _ -> acc in go 0.0##
        let go_body = Core::Case(
            Box::new(Core::Prim("<##".into(), vec![Core::Var("acc%4".into()), Core::Var("px%1".into())])),
            "c%5".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    app(
                        Core::Var("go%3".into()),
                        vec![Core::Prim("+##".into(), vec![Core::Var("acc%4".into()), Core::Var("py%2".into())])],
                    ),
                ),
                Alt::Default(Core::Var("acc%4".into())),
            ],
        );
        let top = TopBind {
            name: "Test.f".into(),
            body: Core::Lam(
                "p%0".into(),
                Box::new(Core::Case(
                    Box::new(Core::Var("p%0".into())),
                    "pb%6".into(),
                    vec![Alt::Con(
                        "Test.P".into(),
                        vec!["px%1".into(), "py%2".into()],
                        Core::Let(
                            vec![("go%3".into(), Core::Lam("acc%4".into(), Box::new(go_body)))],
                            Box::new(app(Core::Var("go%3".into()), vec![Core::Lit(Lit::Double(0.0))])),
                        ),
                    )],
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.P".into(), vec![NUM_DOUBLE, NUM_DOUBLE]);

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 2);
        let lifted = &binds[1];
        assert_eq!(
            numeric.params.get(&lifted.name),
            Some(&vec![NUM_DOUBLE, NUM_DOUBLE, NUM_DOUBLE]),
            "lifted loop should infer NUM_DOUBLE for captured constructor fields and accumulator"
        );
        assert_eq!(numeric.results.get(&lifted.name), Some(&(3, NUM_DOUBLE)));
        let (lifted_params, _) = split_lambdas(&lifted.body);
        assert_eq!(
            lifted_params,
            vec!["acc%4", "px%1", "py%2"],
            "saturated recursive loop should place hot loop params before loop-invariant fvs"
        );
    }

    #[test]
    fn sibling_dag_chain_infers_raw_params_when_leaf_peeled_first() {
        // Test.scan lim = let
        //   scanExp  = \i acc -> case i <# lim of 1# -> scanExp (i +# 1#) (acc +# 1#); _ -> acc
        //   scanFrac = \i acc -> case i <# lim of 1# -> scanExp i acc; _ -> scanFrac (i +# 1#) acc
        // in scanFrac 0# 0#
        let scan_exp_body = Core::Case(
            Box::new(Core::Prim("<#".into(), vec![Core::Var("i1%1".into()), Core::Var("lim%0".into())])),
            "c1%2".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    app(
                        Core::Var("scanExp%3".into()),
                        vec![
                            Core::Prim("+#".into(), vec![Core::Var("i1%1".into()), Core::Lit(Lit::Int(1))]),
                            Core::Prim("+#".into(), vec![Core::Var("a1%4".into()), Core::Lit(Lit::Int(1))]),
                        ],
                    ),
                ),
                Alt::Default(Core::Var("a1%4".into())),
            ],
        );
        let scan_frac_body = Core::Case(
            Box::new(Core::Prim("<#".into(), vec![Core::Var("i2%5".into()), Core::Var("lim%0".into())])),
            "c2%6".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    app(Core::Var("scanExp%3".into()), vec![Core::Var("i2%5".into()), Core::Var("a2%7".into())]),
                ),
                Alt::Default(app(
                    Core::Var("scanFrac%8".into()),
                    vec![
                        Core::Prim("+#".into(), vec![Core::Var("i2%5".into()), Core::Lit(Lit::Int(1))]),
                        Core::Var("a2%7".into()),
                    ],
                )),
            ],
        );
        let top = TopBind {
            name: "Test.scan".into(),
            body: Core::Lam(
                "lim%0".into(),
                Box::new(Core::Let(
                    vec![
                        (
                            "scanExp%3".into(),
                            Core::Lam("i1%1".into(), Box::new(Core::Lam("a1%4".into(), Box::new(scan_exp_body)))),
                        ),
                        (
                            "scanFrac%8".into(),
                            Core::Lam("i2%5".into(), Box::new(Core::Lam("a2%7".into(), Box::new(scan_frac_body)))),
                        ),
                    ],
                    Box::new(app(
                        Core::Var("scanFrac%8".into()),
                        vec![Core::Lit(Lit::Int(0)), Core::Lit(Lit::Int(0))],
                    )),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.scan".into(), vec![NUM_INT]);

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 3);
        let exp_bind = binds.iter().find(|b| b.name.contains("$lift$scanExp$")).expect("scanExp lifted");
        let frac_bind = binds.iter().find(|b| b.name.contains("$lift$scanFrac$")).expect("scanFrac lifted");
        assert_eq!(numeric.params.get(&exp_bind.name), Some(&vec![NUM_INT, NUM_INT, NUM_INT]));
        assert_eq!(numeric.params.get(&frac_bind.name), Some(&vec![NUM_INT, NUM_INT, NUM_INT]));
        assert_eq!(numeric.results.get(&exp_bind.name), Some(&(3, NUM_INT)));
        assert_eq!(split_lambdas(&exp_bind.body).0, vec!["i1%1", "a1%4", "lim%0"]);
    }

    #[test]
    fn mutual_group_infers_raw_params_and_params_first_for_internal_members() {
        // Test.mut lim = let
        //   even = \n -> case n of 0# -> lim; _ -> odd (n -# 1#)
        //   odd  = \n -> case n of 0# -> 0#;  _ -> even (n -# 1#)
        // in even 10#
        let even_body = Core::Case(
            Box::new(Core::Var("n1%1".into())),
            "b1%2".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Var("lim%0".into())),
                Alt::Default(app(
                    Core::Var("odd%4".into()),
                    vec![Core::Prim("-#".into(), vec![Core::Var("n1%1".into()), Core::Lit(Lit::Int(1))])],
                )),
            ],
        );
        let odd_body = Core::Case(
            Box::new(Core::Var("n2%3".into())),
            "b2%5".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                Alt::Default(app(
                    Core::Var("even%6".into()),
                    vec![Core::Prim("-#".into(), vec![Core::Var("n2%3".into()), Core::Lit(Lit::Int(1))])],
                )),
            ],
        );
        let top = TopBind {
            name: "Test.mut".into(),
            body: Core::Lam(
                "lim%0".into(),
                Box::new(Core::Let(
                    vec![
                        ("even%6".into(), Core::Lam("n1%1".into(), Box::new(even_body))),
                        ("odd%4".into(), Core::Lam("n2%3".into(), Box::new(odd_body))),
                    ],
                    Box::new(app(Core::Var("even%6".into()), vec![Core::Lit(Lit::Int(10))])),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();
        numeric.params.insert("Test.mut".into(), vec![NUM_INT]);

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 3);
        let even_bind = binds.iter().find(|b| b.name.contains("$lift$even$")).expect("even lifted");
        let odd_bind = binds.iter().find(|b| b.name.contains("$lift$odd$")).expect("odd lifted");
        assert_eq!(numeric.params.get(&even_bind.name), Some(&vec![NUM_INT, NUM_INT]));
        assert_eq!(numeric.params.get(&odd_bind.name), Some(&vec![NUM_INT, NUM_INT]));
        assert_eq!(numeric.results.get(&even_bind.name), Some(&(2, NUM_INT)));
        assert_eq!(numeric.results.get(&odd_bind.name), Some(&(2, NUM_INT)));
        assert_eq!(split_lambdas(&even_bind.body).0, vec!["n1%1", "lim%0"]);
        assert_eq!(split_lambdas(&odd_bind.body).0, vec!["n2%3", "lim%0"]);
    }

    #[test]
    fn mutual_group_poison_from_unknown_call_stays_boxed() {
        // `even` is called externally with 10#, calls `odd n`, and `odd` calls `even u` where `u` is unknown.
        // Both `even` and `odd` must converge to boxed (no raw NUM_INT param).
        let even_body = Core::Case(
            Box::new(Core::Var("n1%1".into())),
            "b1%2".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                Alt::Default(app(Core::Var("odd%4".into()), vec![Core::Var("n1%1".into())])),
            ],
        );
        let odd_body = Core::Case(
            Box::new(Core::Var("n2%3".into())),
            "b2%5".into(),
            vec![
                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(1))),
                Alt::Default(app(Core::Var("even%6".into()), vec![Core::Var("u%0".into())])),
            ],
        );
        let top = TopBind {
            name: "Test.mutBad".into(),
            body: Core::Lam(
                "u%0".into(),
                Box::new(Core::Let(
                    vec![
                        ("even%6".into(), Core::Lam("n1%1".into(), Box::new(even_body))),
                        ("odd%4".into(), Core::Lam("n2%3".into(), Box::new(odd_body))),
                    ],
                    Box::new(app(Core::Var("even%6".into()), vec![Core::Lit(Lit::Int(10))])),
                )),
            ),
        };
        let mut binds = vec![top];
        let mut numeric = NumericParams::default();

        lambda_lift(&mut binds, &mut numeric);

        assert_eq!(binds.len(), 3);
        let even_bind = binds.iter().find(|b| b.name.contains("$lift$even$")).expect("even lifted");
        let odd_bind = binds.iter().find(|b| b.name.contains("$lift$odd$")).expect("odd lifted");
        assert!(!numeric.params.contains_key(&even_bind.name));
        assert!(!numeric.params.contains_key(&odd_bind.name));
    }
}
