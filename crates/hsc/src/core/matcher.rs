//! Pattern-match compilation: rows of patterns with guarded bodies become nested
//! `Case` and `Let`. Rows are tried in order; each row's failure continuation is a
//! let-bound thunk, which avoids duplicating code.

use super::{Alt, Core, Lit};

/// The Bool constructors, used for guards and predicate tests.
pub const TRUE: &str = "GHC.Types.True";

/// A typed, elaborated pattern.
#[derive(Clone, Debug)]
pub enum CPat {
    Wild,
    Var(String),
    As(String, Box<CPat>),
    Con(String, Vec<CPat>),
    /// A constructor whose fields are matched in the given order (record patterns match
    /// the fields in the order they are written).
    Ordered(String, Vec<CPat>, Vec<usize>),
    /// A predicate function applied to the scrutinee; the match succeeds when it is True.
    /// Used for literal patterns, which need `==` from an `Eq` dictionary.
    Test(Core),
    /// A primitive literal, compared directly (see `Alt::Lit`).
    Lit(Lit),
    Bang(Box<CPat>),
    Lazy(Box<CPat>),
    View(Core, Box<CPat>),
    Or(Vec<CPat>),
}

#[derive(Clone, Debug)]
pub enum CGuard {
    Bool(Core),
    Pat(CPat, Core),
    Let(Vec<(String, Core)>),
}

/// The right-hand side of one alternative.
#[derive(Clone, Debug)]
pub enum CBody {
    Expr(Core),
    /// Guarded alternatives, tried in order.
    Guards(Vec<(Vec<CGuard>, Core)>),
    Where(Vec<(String, Core)>, Box<CBody>),
}

#[derive(Clone, Debug)]
pub struct Row {
    pub pats: Vec<CPat>,
    pub body: CBody,
}

pub type Fresh<'a> = &'a mut dyn FnMut(&str) -> String;

/// Compiles rows matching the scrutinee variables `scruts`. `fail` is the expression
/// evaluated when no row matches.
pub fn compile_rows(scruts: &[String], rows: &[Row], fail: Core, fresh: Fresh) -> Core {
    if rows.is_empty() {
        return fail;
    }
    if scruts.is_empty() {
        let (row, rest) = rows.split_first().unwrap();
        if rest.is_empty() || !body_has_guards(&row.body) {
            return compile_body(&row.body, fail, fresh);
        }
        let k = fresh("k");
        let u = fresh("u");
        let rest_code = compile_rows(scruts, rest, fail, fresh);
        let fallthrough = Core::App(
            Box::new(Core::Var(k.clone())),
            Box::new(Core::Con("Builtin.()".into(), vec![])),
        );
        let code = compile_body(&row.body, fallthrough, fresh);
        return Core::Let(vec![(k, Core::Lam(u, Box::new(rest_code)))], Box::new(code));
    }
    let s = &scruts[0];
    let rest_scruts = &scruts[1..];

    // Group consecutive primitive literal rows (`Int` or `Char`) on column 0 into a single
    // multi-way `Case`, preserving row order within each literal group and sharing the fallback.
    let lit_n = rows
        .iter()
        .take_while(|r| matches!(r.pats.first(), Some(CPat::Lit(Lit::Int(_) | Lit::Char(_)))))
        .count();
    if lit_n >= 2 {
        #[derive(Eq, Hash, PartialEq)]
        enum LitKey {
            Int(i64),
            Char(char),
        }
        let rest_code = compile_rows(scruts, &rows[lit_n..], fail, fresh);
        let can_fail_in_arm = !rest_scruts.is_empty() || rows[..lit_n].iter().any(|r| body_has_guards(&r.body));
        let (join, fallthrough) = share_fallthrough(rest_code, can_fail_in_arm, fresh);

        let mut groups: Vec<(Lit, Vec<Row>)> = Vec::new();
        let mut group_idx: std::collections::HashMap<LitKey, usize> = std::collections::HashMap::with_capacity(lit_n);
        for r in &rows[..lit_n] {
            let CPat::Lit(l) = &r.pats[0] else { unreachable!() };
            let key = match l {
                Lit::Int(i) => LitKey::Int(*i),
                Lit::Char(c) => LitKey::Char(*c),
                _ => unreachable!(),
            };
            let sub_row = Row {
                pats: r.pats[1..].to_vec(),
                body: r.body.clone(),
            };
            if let Some(&idx) = group_idx.get(&key) {
                groups[idx].1.push(sub_row);
            } else {
                group_idx.insert(key, groups.len());
                groups.push((l.clone(), vec![sub_row]));
            }
        }
        let mut alts = Vec::with_capacity(groups.len() + 1);
        for (l, sub_rows) in groups {
            let body = compile_rows(rest_scruts, &sub_rows, fallthrough.clone(), fresh);
            alts.push(Alt::Lit(l, body));
        }
        alts.push(Alt::Default(fallthrough));
        let b = fresh("lb");
        let case_expr = Core::Case(Box::new(Core::Var(s.clone())), b, alts);
        return wrap_fallthrough(join, case_expr);
    }

    // Group consecutive constructor rows (`CPat::Con`, excluding `CPat::Ordered` whose field
    // evaluation order can differ per row) on column 0 into a single `Case` on `scruts[0]`.
    let con_n = {
        let mut arities: std::collections::HashMap<&str, usize> = std::collections::HashMap::new();
        let mut count = 0usize;
        for r in rows {
            match r.pats.first() {
                Some(CPat::Con(c, subs)) => {
                    if let Some(&arity) = arities.get(c.as_str()) {
                        if arity != subs.len() {
                            break;
                        }
                    } else {
                        arities.insert(c.as_str(), subs.len());
                    }
                    count += 1;
                }
                _ => break,
            }
        }
        count
    };
    if con_n >= 2 {
        let rest_code = compile_rows(scruts, &rows[con_n..], fail, fresh);
        let can_fail_in_arm = !rest_scruts.is_empty()
            || rows[..con_n].iter().any(|r| {
                body_has_guards(&r.body)
                    || matches!(r.pats.first(), Some(CPat::Con(_, subs)) if subs.iter().any(pat_can_fail))
            });
        let (join, fallthrough) = share_fallthrough(rest_code, can_fail_in_arm, fresh);

        let mut groups: Vec<(String, usize, Vec<Row>)> = Vec::new();
        let mut group_idx: std::collections::HashMap<String, usize> = std::collections::HashMap::with_capacity(con_n);
        for r in &rows[..con_n] {
            let CPat::Con(c, subs) = &r.pats[0] else { unreachable!() };
            let mut sub_pats = Vec::with_capacity(subs.len() + rest_scruts.len());
            sub_pats.extend(subs.iter().cloned());
            sub_pats.extend(r.pats[1..].iter().cloned());
            let sub_row = Row {
                pats: sub_pats,
                body: r.body.clone(),
            };
            if let Some(&idx) = group_idx.get(c.as_str()) {
                groups[idx].2.push(sub_row);
            } else {
                group_idx.insert(c.clone(), groups.len());
                groups.push((c.clone(), subs.len(), vec![sub_row]));
            }
        }
        let mut alts = Vec::with_capacity(groups.len() + 1);
        for (c, arity, sub_rows) in groups {
            let field_vars: Vec<String> = (0..arity).map(|_| fresh("p")).collect();
            let mut sub_scruts = Vec::with_capacity(arity + rest_scruts.len());
            sub_scruts.extend(field_vars.iter().cloned());
            sub_scruts.extend(rest_scruts.iter().cloned());
            let body = compile_rows(&sub_scruts, &sub_rows, fallthrough.clone(), fresh);
            alts.push(Alt::Con(c, field_vars, body));
        }
        alts.push(Alt::Default(fallthrough));
        let b = fresh("cb");
        let case_expr = Core::Case(Box::new(Core::Var(s.clone())), b, alts);
        return wrap_fallthrough(join, case_expr);
    }

    match rows.split_first() {
        None => fail,
        Some((row, [])) => row_code(scruts, row, fail, fresh),
        Some((row, rest)) => {
            // The remaining rows are a function of a unit argument, so falling through is a
            // tail call; a thunk here would be forced recursively for every failed row.
            let k = fresh("k");
            let u = fresh("u");
            let rest_code = compile_rows(scruts, rest, fail, fresh);
            let fallthrough = Core::App(
                Box::new(Core::Var(k.clone())),
                Box::new(Core::Con("Builtin.()".into(), vec![])),
            );
            let code = row_code(scruts, row, fallthrough, fresh);
            Core::Let(vec![(k, Core::Lam(u, Box::new(rest_code)))], Box::new(code))
        }
    }
}

fn is_trivial_fallthrough(e: &Core) -> bool {
    match e {
        Core::Fail(_) | Core::Var(_) => true,
        Core::App(f, a) => {
            matches!(f.as_ref(), Core::Var(_))
                && matches!(a.as_ref(), Core::Con(c, args) if c == "Builtin.()" && args.is_empty())
        }
        _ => false,
    }
}

fn share_fallthrough(rest_code: Core, can_fail_in_arm: bool, fresh: Fresh) -> (Option<(String, String, Core)>, Core) {
    if !can_fail_in_arm || is_trivial_fallthrough(&rest_code) {
        (None, rest_code)
    } else {
        let k = fresh("k");
        let u = fresh("u");
        let call = Core::App(
            Box::new(Core::Var(k.clone())),
            Box::new(Core::Con("Builtin.()".into(), vec![])),
        );
        (Some((k, u, rest_code)), call)
    }
}

fn wrap_fallthrough(join: Option<(String, String, Core)>, body: Core) -> Core {
    match join {
        Some((k, u, rest_code)) => Core::Let(vec![(k, Core::Lam(u, Box::new(rest_code)))], Box::new(body)),
        None => body,
    }
}

fn pat_can_fail(p: &CPat) -> bool {
    match p {
        CPat::Wild | CPat::Var(_) | CPat::Lazy(_) => false,
        CPat::As(_, sub) | CPat::Bang(sub) | CPat::View(_, sub) => pat_can_fail(sub),
        CPat::Or(alts) => alts.iter().all(pat_can_fail),
        CPat::Con(..) | CPat::Ordered(..) | CPat::Test(_) | CPat::Lit(_) => true,
    }
}

fn body_has_guards(body: &CBody) -> bool {
    match body {
        CBody::Expr(_) => false,
        CBody::Where(_, inner) => body_has_guards(inner),
        CBody::Guards(_) => true,
    }
}

fn row_code(scruts: &[String], row: &Row, fail: Core, fresh: Fresh) -> Core {
    let body = compile_body(&row.body, fail.clone(), fresh);
    let pairs: Vec<(String, CPat)> = scruts.iter().cloned().zip(row.pats.iter().cloned()).collect();
    match_all(&pairs, body, &fail, fresh)
}

/// Compiles a right-hand side given its failure continuation.
pub fn compile_body(body: &CBody, fail: Core, fresh: Fresh) -> Core {
    match body {
        CBody::Expr(c) => c.clone(),
        CBody::Where(binds, inner) => crate::tc::expr::wrap_let(binds.clone(), compile_body(inner, fail, fresh)),
        CBody::Guards(alts) => guard_alts(alts, fail, fresh),
    }
}

fn guard_alts(alts: &[(Vec<CGuard>, Core)], fail: Core, fresh: Fresh) -> Core {
    match alts.split_first() {
        None => fail,
        Some(((conds, e), [])) => guard_seq(conds, e.clone(), fail, fresh),
        Some(((conds, e), rest)) => {
            let k = fresh("g");
            let rest_code = guard_alts(rest, fail, fresh);
            let code = guard_seq(conds, e.clone(), Core::Var(k.clone()), fresh);
            Core::Let(vec![(k, rest_code)], Box::new(code))
        }
    }
}

fn guard_seq(conds: &[CGuard], body: Core, fail: Core, fresh: Fresh) -> Core {
    let mut code = body;
    for g in conds.iter().rev() {
        code = match g {
            CGuard::Bool(c) => {
                let b = fresh("b");
                Core::Case(
                    Box::new(c.clone()),
                    b,
                    vec![Alt::Con(TRUE.into(), vec![], code), Alt::Default(fail.clone())],
                )
            }
            CGuard::Pat(p, rhs) => {
                let s = fresh("s");
                let matched = match_one(&s, p, code, &fail, fresh);
                Core::Let(vec![(s, rhs.clone())], Box::new(matched))
            }
            CGuard::Let(binds) => Core::Let(binds.clone(), Box::new(code)),
        };
    }
    code
}

fn match_all(pairs: &[(String, CPat)], success: Core, fail: &Core, fresh: Fresh) -> Core {
    let mut code = success;
    for (s, p) in pairs.iter().rev() {
        code = match_one(s, p, code, fail, fresh);
    }
    code
}

/// Matches the variable `s` against `p`, continuing with `success` or evaluating `fail`.
fn match_one(s: &str, p: &CPat, success: Core, fail: &Core, fresh: Fresh) -> Core {
    match p {
        CPat::Wild => success,
        CPat::Var(v) => Core::Let(vec![(v.clone(), Core::Var(s.to_string()))], Box::new(success)),
        CPat::As(v, sub) => {
            let inner = match_one(s, sub, success, fail, fresh);
            Core::Let(vec![(v.clone(), Core::Var(s.to_string()))], Box::new(inner))
        }
        CPat::Con(c, subs) | CPat::Ordered(c, subs, _) => {
            let vars: Vec<String> = subs.iter().map(|_| fresh("p")).collect();
            let mut order: Vec<usize> = match p {
                CPat::Ordered(_, _, order) => order.clone(),
                _ => Vec::new(),
            };
            // Fields not named in the order are matched afterwards, in position order.
            for i in 0..subs.len() {
                if !order.contains(&i) {
                    order.push(i);
                }
            }
            let pairs: Vec<(String, CPat)> = order.iter().map(|&i| (vars[i].clone(), subs[i].clone())).collect();
            let inner = match_all(&pairs, success, fail, fresh);
            let b = fresh("cb");
            Core::Case(
                Box::new(Core::Var(s.to_string())),
                b,
                vec![Alt::Con(c.clone(), vars, inner), Alt::Default(fail.clone())],
            )
        }
        CPat::Test(f) => {
            let b = fresh("tb");
            Core::Case(
                Box::new(Core::App(Box::new(f.clone()), Box::new(Core::Var(s.to_string())))),
                b,
                vec![Alt::Con(TRUE.into(), vec![], success), Alt::Default(fail.clone())],
            )
        }
        CPat::Lit(l) => {
            let b = fresh("lb");
            Core::Case(
                Box::new(Core::Var(s.to_string())),
                b,
                vec![Alt::Lit(l.clone(), success), Alt::Default(fail.clone())],
            )
        }
        CPat::Bang(sub) => {
            let inner = match_one(s, sub, success, fail, fresh);
            let b = fresh("bb");
            Core::Case(Box::new(Core::Var(s.to_string())), b, vec![Alt::Default(inner)])
        }
        CPat::Lazy(sub) => {
            // Evaluate the pattern once into a shared thunk and project each bound variable
            // from it, avoiding duplicated match / view-pattern work and exponential blowup
            // on nested irrefutable patterns.
            let mut vars = Vec::new();
            cpat_vars(sub, &mut vars);
            let irrefutable = Core::Fail("Irrefutable pattern failed".into());
            match vars.as_slice() {
                [] => success,
                [v] => {
                    let irref = fresh("irref");
                    let extract = match_one(s, sub, Core::Var(v.clone()), &irrefutable, fresh);
                    Core::Let(
                        vec![(irref.clone(), extract)],
                        Box::new(Core::Let(vec![(v.clone(), Core::Var(irref))], Box::new(success))),
                    )
                }
                _ => {
                    let irref = fresh("irref");
                    let matched = match_one(s, sub, pack_vars(&vars), &irrefutable, fresh);
                    let len = vars.len();
                    let proj_binds = vars
                        .into_iter()
                        .enumerate()
                        .map(|(i, v)| (v, project_var(Core::Var(irref.clone()), len, i, fresh)))
                        .collect();
                    Core::Let(vec![(irref, matched)], Box::new(Core::Let(proj_binds, Box::new(success))))
                }
            }
        }
        CPat::View(f, sub) => {
            let t = fresh("view");
            let inner = match_one(&t, sub, success, fail, fresh);
            Core::Let(
                vec![(t, Core::App(Box::new(f.clone()), Box::new(Core::Var(s.to_string()))))],
                Box::new(inner),
            )
        }
        CPat::Or(alts) => match alts.as_slice() {
            [] => fail.clone(),
            [one] => match_one(s, one, success, fail, fresh),
            many => {
                let ok = fresh("or_ok");
                let u = fresh("u");
                let jump_ok = Core::App(
                    Box::new(Core::Var(ok.clone())),
                    Box::new(Core::Con("Builtin.()".into(), vec![])),
                );
                let mut acc = fail.clone();
                let mut joins = Vec::new();
                for (idx, alt) in many.iter().enumerate().rev() {
                    let (join, fallthrough) = if idx + 1 < many.len() {
                        share_fallthrough(acc, true, fresh)
                    } else {
                        (None, acc)
                    };
                    if let Some(j) = join {
                        joins.push(j);
                    }
                    acc = match_one(s, alt, jump_ok.clone(), &fallthrough, fresh);
                }
                let mut code = acc;
                for join in joins.into_iter().rev() {
                    code = wrap_fallthrough(Some(join), code);
                }
                Core::Let(vec![(ok, Core::Lam(u, Box::new(success)))], Box::new(code))
            }
        },
    }
}

/// Packs one or more variables into a balanced binary tree of `Builtin.(,)` pairs.
fn pack_vars(vars: &[String]) -> Core {
    match vars {
        [v] => Core::Var(v.clone()),
        _ => {
            let mid = vars.len() / 2;
            Core::Con("Builtin.(,)".into(), vec![pack_vars(&vars[..mid]), pack_vars(&vars[mid..])])
        }
    }
}

/// Projects the `idx`-th leaf from a balanced `Builtin.(,)` tree of `len` leaves.
fn project_var(scrut: Core, len: usize, idx: usize, fresh: Fresh) -> Core {
    if len == 1 {
        return scrut;
    }
    let mid = len / 2;
    let l = fresh("il");
    let r = fresh("ir");
    let b = fresh("ib");
    let body = if idx < mid {
        project_var(Core::Var(l.clone()), mid, idx, fresh)
    } else {
        project_var(Core::Var(r.clone()), len - mid, idx - mid, fresh)
    };
    Core::Case(Box::new(scrut), b, vec![Alt::Con("Builtin.(,)".into(), vec![l, r], body)])
}

/// Variables bound by a pattern.
pub fn cpat_vars(p: &CPat, out: &mut Vec<String>) {
    match p {
        CPat::Wild | CPat::Test(_) | CPat::Lit(_) => {}
        CPat::Var(v) => out.push(v.clone()),
        CPat::As(v, sub) => {
            out.push(v.clone());
            cpat_vars(sub, out);
        }
        CPat::Con(_, subs) | CPat::Ordered(_, subs, _) => subs.iter().for_each(|s| cpat_vars(s, out)),
        CPat::Bang(sub) | CPat::Lazy(sub) | CPat::View(_, sub) => cpat_vars(sub, out),
        CPat::Or(alts) => alts.iter().for_each(|a| cpat_vars(a, out)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::{TopBind, lint::lint_program};

    fn count_var_refs(c: &Core, target: &str) -> usize {
        match c {
            Core::Var(v) => usize::from(v == target),
            Core::Lit(_) | Core::Fail(_) => 0,
            Core::App(f, a) => count_var_refs(f, target) + count_var_refs(a, target),
            Core::Lam(_, body) => count_var_refs(body, target),
            Core::Let(binds, body) => {
                binds.iter().map(|(_, e)| count_var_refs(e, target)).sum::<usize>() + count_var_refs(body, target)
            }
            Core::Case(s, _, alts) => {
                count_var_refs(s, target)
                    + alts
                        .iter()
                        .map(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => count_var_refs(b, target),
                        })
                        .sum::<usize>()
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().map(|a| count_var_refs(a, target)).sum(),
        }
    }

    #[test]
    fn contiguous_literal_rows_compile_to_single_multiway_case_deduped() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let rows = vec![
            Row { pats: vec![CPat::Lit(Lit::Char('a'))], body: CBody::Expr(Core::Lit(Lit::Char('A'))) },
            Row { pats: vec![CPat::Lit(Lit::Char('b'))], body: CBody::Expr(Core::Lit(Lit::Char('B'))) },
            // Duplicate 'a' must be dropped so the first row wins.
            Row { pats: vec![CPat::Lit(Lit::Char('a'))], body: CBody::Expr(Core::Lit(Lit::Char('X'))) },
            Row { pats: vec![CPat::Wild], body: CBody::Expr(Core::Var("c".into())) },
        ];
        let core = compile_rows(&["c".into()], &rows, Core::Fail("no".into()), &mut fresh);
        let Core::Case(scrut, _, alts) = core else { panic!("expected flat Case, got {core:?}") };
        assert!(matches!(scrut.as_ref(), Core::Var(v) if v == "c"));
        assert_eq!(alts.len(), 3);
        assert!(matches!(&alts[0], Alt::Lit(Lit::Char('a'), Core::Lit(Lit::Char('A')))));
        assert!(matches!(&alts[1], Alt::Lit(Lit::Char('b'), Core::Lit(Lit::Char('B')))));
        assert!(matches!(&alts[2], Alt::Default(Core::Var(v)) if v == "c"));
    }

    #[test]
    fn lazy_pattern_shares_single_match_across_multiple_vars() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let pat = CPat::Lazy(Box::new(CPat::View(
            Core::Var("Main.view".into()),
            Box::new(CPat::Con(
                "Builtin.(,,)".into(),
                vec![CPat::Var("a".into()), CPat::Var("b".into()), CPat::Var("c".into())],
            )),
        )));
        let body = Core::Con(
            "Builtin.(,,)".into(),
            vec![Core::Var("a".into()), Core::Var("b".into()), Core::Var("c".into())],
        );
        let rows = vec![Row { pats: vec![pat], body: CBody::Expr(body) }];
        let core = compile_rows(&["x".into()], &rows, Core::Fail("no".into()), &mut fresh);
        // The view function must appear once (shared thunk), not once per bound variable.
        assert_eq!(count_var_refs(&core, "Main.view"), 1, "compiled core duplicated view pattern: {core:?}");
        // Compiled core must pass Core Lint cleanly.
        let prog = vec![
            TopBind { name: "Main.view".into(), body: Core::Lam("v".into(), Box::new(Core::Var("v".into()))) },
            TopBind { name: "Main.f".into(), body: Core::Lam("x".into(), Box::new(core)) },
        ];
        lint_program(&prog).expect("compiled lazy pattern failed Core Lint");
    }

    #[test]
    fn lazy_pattern_with_no_vars_drops_unused_match() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let pat = CPat::Lazy(Box::new(CPat::View(Core::Var("Main.view".into()), Box::new(CPat::Wild))));
        let rows = vec![Row { pats: vec![pat], body: CBody::Expr(Core::Lit(Lit::Int(42))) }];
        let core = compile_rows(&["x".into()], &rows, Core::Fail("no".into()), &mut fresh);
        assert_eq!(count_var_refs(&core, "Main.view"), 0);
        assert!(matches!(core, Core::Lit(Lit::Int(42))));
    }

    #[test]
    fn contiguous_constructor_rows_compile_to_single_flat_case() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let rows = vec![
            Row { pats: vec![CPat::Con("Main.JNull".into(), vec![])], body: CBody::Expr(Core::Lit(Lit::Int(0))) },
            Row {
                pats: vec![CPat::Con("Main.JBool".into(), vec![CPat::Con("GHC.Types.True".into(), vec![])])],
                body: CBody::Expr(Core::Lit(Lit::Int(1))),
            },
            Row {
                pats: vec![CPat::Con("Main.JBool".into(), vec![CPat::Con("GHC.Types.False".into(), vec![])])],
                body: CBody::Expr(Core::Lit(Lit::Int(2))),
            },
            Row {
                pats: vec![CPat::Con("Main.JInt".into(), vec![CPat::Var("v".into())])],
                body: CBody::Expr(Core::Var("v".into())),
            },
        ];
        let core = compile_rows(&["x".into()], &rows, Core::Fail("no".into()), &mut fresh);
        let Core::Case(scrut, _, alts) = &core else { panic!("expected flat Case, got {core:?}") };
        assert!(matches!(scrut.as_ref(), Core::Var(v) if v == "x"));
        // JNull, JBool, JInt, Default
        assert_eq!(alts.len(), 4);
        assert!(matches!(&alts[0], Alt::Con(c, vs, Core::Lit(Lit::Int(0))) if c == "Main.JNull" && vs.is_empty()));
        assert!(matches!(&alts[2], Alt::Con(c, vs, _) if c == "Main.JInt" && vs.len() == 1));
        // JBool arm must itself be a single Case with True, False, Default.
        let Alt::Con(c, vs, inner) = &alts[1] else { panic!("expected JBool alt") };
        assert_eq!(c, "Main.JBool");
        assert_eq!(vs.len(), 1);
        let Core::Case(s2, _, inner_alts) = inner else { panic!("expected inner Bool Case, got {inner:?}") };
        assert!(matches!(s2.as_ref(), Core::Var(v) if v == &vs[0]));
        assert_eq!(inner_alts.len(), 3);
        let prog = vec![TopBind { name: "Main.f".into(), body: Core::Lam("x".into(), Box::new(core)) }];
        lint_program(&prog).expect("compiled constructor case failed Core Lint");
    }

    #[test]
    fn list_prefix_rows_group_cons_and_char_and_share_fallback() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let cons = |ch: char, tail: CPat| CPat::Con("Builtin.:".into(), vec![CPat::Lit(Lit::Char(ch)), tail]);
        let rows = vec![
            Row {
                pats: vec![cons('{', CPat::Var("cs".into()))],
                body: CBody::Expr(Core::Lit(Lit::Int(1))),
            },
            Row {
                pats: vec![cons('t', cons('r', CPat::Var("cs".into())))],
                body: CBody::Expr(Core::Lit(Lit::Int(2))),
            },
            Row {
                pats: vec![cons('f', cons('a', CPat::Var("cs".into())))],
                body: CBody::Expr(Core::Lit(Lit::Int(3))),
            },
            Row {
                pats: vec![CPat::Var("s".into())],
                body: CBody::Expr(Core::App(Box::new(Core::Var("Main.parseInt".into())), Box::new(Core::Var("s".into())))),
            },
        ];
        let core = compile_rows(&["inp".into()], &rows, Core::Fail("no".into()), &mut fresh);
        // Fallback `Main.parseInt` must appear exactly once (shared via join point `k`).
        assert_eq!(count_var_refs(&core, "Main.parseInt"), 1, "duplicated fallback: {core:?}");
        // Must have a Let wrapping a single Case on `inp` -> Builtin.: -> single multiway Case on Char.
        let Core::Let(_, outer_body) = &core else { panic!("expected shared join-point Let, got {core:?}") };
        let Core::Case(scrut, _, alts) = outer_body.as_ref() else { panic!("expected outer Case") };
        assert!(matches!(scrut.as_ref(), Core::Var(v) if v == "inp"));
        assert_eq!(alts.len(), 2);
        let Alt::Con(c, fields, char_case) = &alts[0] else { panic!("expected Builtin.: alt") };
        assert_eq!(c, "Builtin.:");
        assert_eq!(fields.len(), 2);
        let Core::Case(ch_scrut, _, ch_alts) = char_case else { panic!("expected char Case, got {char_case:?}") };
        assert!(matches!(ch_scrut.as_ref(), Core::Var(v) if v == &fields[0]));
        assert_eq!(ch_alts.len(), 4); // '{', 't', 'f', Default
        let prog = vec![
            TopBind { name: "Main.parseInt".into(), body: Core::Lam("s".into(), Box::new(Core::Lit(Lit::Int(0)))) },
            TopBind { name: "Main.f".into(), body: Core::Lam("inp".into(), Box::new(core)) },
        ];
        lint_program(&prog).expect("compiled list prefix case failed Core Lint");
    }

    #[test]
    fn guarded_duplicate_literal_rows_preserve_fallthrough() {
        let mut n = 0usize;
        let mut fresh = |prefix: &str| {
            n += 1;
            format!("{prefix}{n}")
        };
        let rows = vec![
            Row {
                pats: vec![CPat::Lit(Lit::Int(0))],
                body: CBody::Guards(vec![(vec![CGuard::Bool(Core::Var("Main.g".into()))], Core::Lit(Lit::Int(10)))]),
            },
            Row {
                pats: vec![CPat::Lit(Lit::Int(0))],
                body: CBody::Expr(Core::Lit(Lit::Int(20))),
            },
            Row {
                pats: vec![CPat::Lit(Lit::Int(1))],
                body: CBody::Expr(Core::Lit(Lit::Int(30))),
            },
            Row {
                pats: vec![CPat::Wild],
                body: CBody::Expr(Core::Lit(Lit::Int(99))),
            },
        ];
        let core = compile_rows(&["x".into()], &rows, Core::Fail("no".into()), &mut fresh);
        // Both guarded branch (10) and second 0-row (20) must be present and pass Core Lint.
        let s = format!("{core:?}");
        assert!(s.contains("Int(10)") && s.contains("Int(20)") && s.contains("Int(30)") && s.contains("Int(99)"));
        let prog = vec![
            TopBind { name: "Main.g".into(), body: Core::Con(TRUE.into(), vec![]) },
            TopBind { name: "Main.f".into(), body: Core::Lam("x".into(), Box::new(core)) },
        ];
        lint_program(&prog).expect("guarded literal rows failed Core Lint");
    }
}

