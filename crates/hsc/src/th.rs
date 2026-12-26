//! Template Haskell splices: the splices of a module are run before the module is checked,
//! and what they produce (Template Haskell syntax, as values) becomes source syntax.
//!
//! A splice may only use what the module imports (GHC's stage restriction), so the driver
//! compiles the splices of a module as a module of their own, with the same imports, runs them
//! with the interpreter, and puts the syntax they build in their place (see
//! `Driver::expand_splices`). This module finds the splices, builds that module, and converts
//! the results back.

use crate::interp::{Runtime, Value};
use crate::syntax::ast::*;
use crate::syntax::token::PrimLit;

/// Record field labels in scope for constructors and record pattern synonyms, keyed by
/// `(qualifier, occurrence)` (matching `Pat::Rec { con, .. }`).
pub type RecordFields = crate::fx::FxHashMap<(Option<String>, String), Vec<String>>;

/// What syntactic category a splice produces.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum SpliceKind {
    Exp,
    Pat,
    Type,
    Dec,
}

/// The AST produced by an expression, pattern, or type splice.
pub enum SpliceResult {
    Exp(Expr),
    Pat(Pat),
    Type(Type),
}

/// A splice taken out of a module: what it runs, as an expression of type `Q Exp`, `Q Pat`, `Q Type`,
/// or `Q [Dec]`, together with the local variables in scope at the splice site.
#[derive(Clone)]
pub struct Splice {
    pub kind: SpliceKind,
    pub body: Expr,
    pub loc: Loc,
    pub locals: Vec<String>,
}

/// The name the placeholder of the i-th splice has until the splice has run.
fn placeholder(i: usize) -> String {
    format!("hsc'splice{i}")
}

/// The action forcing splice `i` (running its Q effects), for a native run.
fn forcer(i: usize) -> String {
    format!("hsc'force{i}")
}

/// The action printing splice `i`'s result, for a native run (see `native_splice_main`).
fn printer(i: usize) -> String {
    format!("hsc'print{i}")
}

const RUN_FINALIZERS: &str = "hsc'runFinalizers";
const RUN_FINALIZERS_IO: &str = "hsc'runFinalizersIO";
const TOP_DECLS: &str = "hsc'topDecls";
const PRINT_TOP_DECLS: &str = "hsc'printTopDecls";

/// A qualified name in the Template Haskell library, by module (a `%G:` name, which the renamer
/// resolves directly, whatever the module imports).
fn th_var(module: &str, name: &str, loc: Loc) -> Expr {
    Expr::Var(QName { qual: Some(format!("%G:{module}")), name: name.to_string() }, loc)
}

fn app(f: Expr, a: Expr) -> Expr {
    Expr::App(Box::new(f), Box::new(a))
}

/// Takes the expression, pattern, and type splices out of a module (those not inside a quotation,
/// which belong to the quotation), leaving placeholders; quasi-quotations are splices of their quoter.
/// When `allow_th` is false (e.g. `QuasiQuotes` is on under `-XSafe` with `TemplateHaskell`
/// disabled), only quasi-quotations are taken and raw TH splices are left for the renamer to reject.
pub fn take_splices(m: &mut Module, allow_th: bool, record_fields: Option<&RecordFields>) -> Vec<Splice> {
    let local_types = collect_local_type_names(&m.decls);
    annotate_typed_splices_in_decls(&mut m.decls, &local_types);
    let mut out = Vec::new();
    let mut locals = Vec::new();
    walk_decls_with(&mut m.decls, &mut locals, record_fields, &mut |node, ls| match node {
        WalkNode::Expr(e) => take_one_expr(e, ls, record_fields, &mut out, allow_th),
        WalkNode::Pat(p) => take_one_pat(p, ls, record_fields, &mut out, allow_th),
        WalkNode::Type(t) => take_one_type(t, ls, record_fields, &mut out, allow_th),
    });
    out
}

fn collect_local_type_names(decls: &[Decl]) -> std::collections::HashSet<String> {
    let mut names = std::collections::HashSet::new();
    for d in decls {
        match d {
            Decl::Data(dd) => { names.insert(dd.name.clone()); }
            Decl::TypeSyn { name, .. } | Decl::TypeFamily { name, .. } => { names.insert(name.clone()); }
            Decl::Class(cd) => { names.insert(cd.name.clone()); }
            Decl::Many(ds) => names.extend(collect_local_type_names(ds)),
            _ => {}
        }
    }
    names
}

fn type_is_closed_imported(ty: &Type, local_types: &std::collections::HashSet<String>) -> bool {
    match ty {
        Type::Var(..) | Type::Wild(_) | Type::Forall { .. } | Type::Qual(..) | Type::Splice(..) => false,
        Type::Con(q, _) => q.qual.is_some() || !local_types.contains(&q.name),
        Type::Lit(..) => true,
        Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
            type_is_closed_imported(a, local_types) && type_is_closed_imported(b, local_types)
        }
        Type::MultFun(m, a, b) => {
            type_is_closed_imported(m, local_types)
                && type_is_closed_imported(a, local_types)
                && type_is_closed_imported(b, local_types)
        }
        Type::List(e, _) => type_is_closed_imported(e, local_types),
        Type::Tuple(ts, _) => ts.iter().all(|t| type_is_closed_imported(t, local_types)),
        Type::OpChain(items, _) => items.iter().all(|it| match it {
            TypeOpItem::Operand(x) => type_is_closed_imported(x, local_types),
            TypeOpItem::Op(q, _) => q.qual.is_some() || !local_types.contains(&q.name),
        }),
    }
}

fn peel_fun_arrows<'a>(mut ty: &'a Type, mut n: usize) -> Option<&'a Type> {
    while n > 0 {
        match ty {
            Type::Fun(_, r) | Type::MultFun(_, _, r) => {
                ty = r;
                n -= 1;
            }
            _ => return None,
        }
    }
    Some(ty)
}

fn wrap_code_q_sig(inner: Expr, res_ty: Type, loc: Loc) -> Expr {
    let code_con = Type::Con(
        QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Code".into() },
        loc,
    );
    let q_con = Type::Con(
        QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Q".into() },
        loc,
    );
    let code_q_ty = Type::App(Box::new(Type::App(Box::new(code_con), Box::new(q_con))), Box::new(res_ty));
    Expr::Sig(Box::new(inner), code_q_ty, loc)
}

fn annotate_typed_splices_in_decls(decls: &mut [Decl], local_types: &std::collections::HashSet<String>) {
    let mut sigs = std::collections::HashMap::new();
    for d in decls.iter() {
        if let Decl::Sig { names, ty, .. } = d {
            for n in names {
                sigs.insert(n.clone(), ty.clone());
            }
        }
    }
    for d in decls.iter_mut() {
        match d {
            Decl::Fun { name, clauses, .. } => {
                let sig = sigs.get(name);
                for c in clauses.iter_mut() {
                    if let (Some(sig_ty), Body::Plain(Expr::Splice(true, body, sloc))) = (sig, &mut c.rhs.body) {
                        if let Some(res_ty) = peel_fun_arrows(sig_ty, c.pats.len()) {
                            if type_is_closed_imported(res_ty, local_types) {
                                let loc = *sloc;
                                let inner = std::mem::replace(body.as_mut(), Expr::Wild(loc));
                                *body.as_mut() = wrap_code_q_sig(inner, res_ty.clone(), loc);
                            }
                        }
                    }
                    annotate_typed_splices_in_decls(&mut c.rhs.wheres, local_types);
                }
            }
            Decl::PatBind { pat, rhs, .. } => {
                if let (Pat::Var(name, _), Body::Plain(Expr::Splice(true, body, sloc))) = (pat, &mut rhs.body) {
                    if let Some(sig_ty) = sigs.get(name) {
                        if type_is_closed_imported(sig_ty, local_types) {
                            let loc = *sloc;
                            let inner = std::mem::replace(body.as_mut(), Expr::Wild(loc));
                            *body.as_mut() = wrap_code_q_sig(inner, sig_ty.clone(), loc);
                        }
                    }
                }
                annotate_typed_splices_in_decls(&mut rhs.wheres, local_types);
            }
            Decl::Many(ds) => annotate_typed_splices_in_decls(ds, local_types),
            _ => {}
        }
    }
}

fn take_one_expr(
    e: &mut Expr,
    locals: &[String],
    record_fields: Option<&RecordFields>,
    out: &mut Vec<Splice>,
    allow_th: bool,
) -> bool {
    match e {
        // A quotation's splices are part of it.
        Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..) => true,
        // A typed splice already taken (below).
        Expr::App(f, code) if matches!(code.as_ref(), Expr::Splice(true, ..)) && is_typed_splice_marker(f) => true,
        Expr::Splice(typed, body, loc) if allow_th => {
            let loc = *loc;
            let inner = std::mem::replace(body.as_mut(), Expr::Wild(loc));
            let typed = *typed;
            // `$$e` with `e :: Code Q t`: its expression is `unTypeCode e`.
            let run = if typed { app(th_var("GHC.Internal.TH.Syntax", "unTypeCode", loc), inner.clone()) } else { inner.clone() };
            let run = localise_name_quotes(run, locals, record_fields);
            out.push(Splice { kind: SpliceKind::Exp, body: run, loc, locals: locals.to_vec() });
            let result = Expr::Var(QName::unqual(placeholder(out.len() - 1)), loc);
            // The result of `$$e` has the type `t` of `e :: Code Q t`, as in GHC, rather than the
            // most general type of the expression it produced (`\x -> x * 3` for a `Code Q (Int ->
            // Int)` must not leave its literal's type open): `asTypeOf result $$e`, where the type
            // checker types `$$e` from `e` and gives it no code.
            *e = if typed && typable_copy(&inner, locals, record_fields) {
                app(app(th_var("GHC.Internal.Base", "asTypeOf", loc), result), Expr::Splice(true, Box::new(inner), loc))
            } else {
                result
            };
            true
        }
        // A quasi-quotation, as the parser leaves it: `hsc'quasiquote quoter "text"`.
        Expr::App(f, text) => {
            let Expr::App(g, quoter) = f.as_ref() else { return false };
            let Expr::Var(q, loc) = g.as_ref() else { return false };
            if q.name != QUASI_QUOTE || q.qual.is_some() {
                return false;
            }
            let loc = *loc;
            let quote_exp = th_var("GHC.Internal.TH.Quote", "quoteExp", loc);
            let body = app(app(quote_exp, (**quoter).clone()), (**text).clone());
            out.push(Splice { kind: SpliceKind::Exp, body, loc, locals: locals.to_vec() });
            *e = Expr::Var(QName::unqual(placeholder(out.len() - 1)), loc);
            true
        }
        _ => false,
    }
}

/// A splice body runs in a module of its own, where the local variables of the splice's site
/// are not bound: a quote of one (`'prop_eq` naming a `where` binding, vector's tests) is the
/// `mkName` of its occurrence, as the renamer makes a quote of any local variable.
fn localise_name_quotes(mut body: Expr, site: &[String], record_fields: Option<&RecordFields>) -> Expr {
    let mut locals = site.to_vec();
    walk_expr_with(&mut body, &mut locals, record_fields, &mut |node, ls| match node {
        WalkNode::Expr(Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..)) => true,
        WalkNode::Expr(e @ Expr::NameQuote(false, QName { qual: None, .. }, _)) => {
            let Expr::NameQuote(_, q, loc) = &*e else { unreachable!() };
            if ls.contains(&q.name) {
                let (name, loc) = (q.name.clone(), *loc);
                *e = app(th_var("GHC.Internal.TH.Syntax", "mkName", loc), Expr::Lit(Lit::Str(name), loc));
            }
            true
        }
        _ => false,
    });
    body
}

fn is_pat_quasiquote(e: &Expr) -> bool {
    let Expr::App(f, _) = e else { return false };
    let Expr::App(g, _) = f.as_ref() else { return false };
    matches!(
        g.as_ref(),
        Expr::Var(QName { qual: Some(q), name }, _) if q == "%G:GHC.Internal.TH.Quote" && name == "quotePat"
    )
}

pub fn is_dec_quasiquote(e: &Expr) -> bool {
    let Expr::App(f, _) = e else { return false };
    let Expr::App(g, _) = f.as_ref() else { return false };
    matches!(
        g.as_ref(),
        Expr::Var(QName { qual: Some(q), name }, _) if q == "%G:GHC.Internal.TH.Quote" && name == "quoteDec"
    )
}

fn is_type_quasiquote(e: &Expr) -> bool {
    let Expr::App(f, _) = e else { return false };
    let Expr::App(g, _) = f.as_ref() else { return false };
    matches!(
        g.as_ref(),
        Expr::Var(QName { qual: Some(q), name }, _) if q == "%G:GHC.Internal.TH.Quote" && name == "quoteType"
    )
}

fn take_one_pat(
    p: &mut Pat,
    locals: &[String],
    record_fields: Option<&RecordFields>,
    out: &mut Vec<Splice>,
    allow_th: bool,
) -> bool {
    if let Pat::Splice(body, loc) = p {
        if !allow_th && !is_pat_quasiquote(body) {
            return false;
        }
        let loc = *loc;
        let inner = localise_name_quotes(std::mem::replace(body.as_mut(), Expr::Wild(loc)), locals, record_fields);
        out.push(Splice { kind: SpliceKind::Pat, body: inner, loc, locals: locals.to_vec() });
        *p = Pat::Var(placeholder(out.len() - 1), loc);
        return true;
    }
    false
}

fn take_one_type(
    t: &mut Type,
    locals: &[String],
    record_fields: Option<&RecordFields>,
    out: &mut Vec<Splice>,
    allow_th: bool,
) -> bool {
    if let Type::Splice(body, loc) = t {
        if !allow_th && !is_type_quasiquote(body) {
            return false;
        }
        let loc = *loc;
        let inner = localise_name_quotes(std::mem::replace(body.as_mut(), Expr::Wild(loc)), locals, record_fields);
        out.push(Splice { kind: SpliceKind::Type, body: inner, loc, locals: locals.to_vec() });
        *t = Type::Con(QName::unqual(placeholder(out.len() - 1)), loc);
        return true;
    }
    false
}

/// Whether a typed splice's expression can be kept to type its result: one with no
/// quotations, splices or quasi-quotations of its own (those are expanded only in the copy
/// that runs) and no variables bound around the splice (a quotation would lift them).
fn typable_copy(e: &Expr, locals: &[String], record_fields: Option<&RecordFields>) -> bool {
    let mut copy = e.clone();
    let mut ok = true;
    let mut inner_locals = Vec::new();
    walk_expr_with(&mut copy, &mut inner_locals, record_fields, &mut |node, _| {
        match node {
            WalkNode::Expr(x) => match x {
                Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..) | Expr::Splice(..) => ok = false,
                Expr::Var(q, _) if q.qual.is_none() && (q.name == QUASI_QUOTE || locals.contains(&q.name)) => ok = false,
                _ => {}
            },
            WalkNode::Pat(Pat::Splice(..)) | WalkNode::Type(Type::Splice(..)) => ok = false,
            _ => {}
        }
        !ok
    });
    ok
}

/// Whether `f` is the `asTypeOf result` a taken typed splice leaves (see `take_one_expr`).
fn is_typed_splice_marker(f: &Expr) -> bool {
    let Expr::App(g, _) = f else { return false };
    matches!(g.as_ref(), Expr::Var(q, _) if q.name == "asTypeOf" && q.qual.as_deref() == Some("%G:GHC.Internal.Base"))
}

/// The function a quasi-quotation `[q|text|]` is parsed as an application of.
pub const QUASI_QUOTE: &str = "hsc'quasiquote";

/// Puts the expressions, patterns, and types the splices produced in place of their placeholders.
pub fn fill_splices(m: &mut Module, results: &[SpliceResult]) {
    // A splice module whose splices contain splices of their own is filled too (the nested
    // ones): its printers/forcers name its own splices, whose placeholders share the names.
    let mut helpers = Vec::new();
    m.decls.retain(|d| {
        let is_helper = matches!(
            d,
            Decl::Fun { name, .. }
                if name.starts_with("hsc'print")
                    || name.starts_with("hsc'force")
                    || name == RUN_FINALIZERS
                    || name == RUN_FINALIZERS_IO
                    || name == TOP_DECLS
                    || name == PRINT_TOP_DECLS
        );
        if is_helper {
            helpers.push(d.clone());
        }
        !is_helper
    });
    fill_splices_in(m, results);
    m.decls.extend(helpers);
}

fn fill_splices_in(m: &mut Module, results: &[SpliceResult]) {
    let mut locals = Vec::new();
    walk_decls(&mut m.decls, &mut locals, &mut |node, _| match node {
        WalkNode::Expr(e) => {
            if matches!(e, Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..)) {
                return true;
            }
            if let Expr::Var(q, _) = e {
                if q.qual.is_none() {
                    if let Some(i) = q.name.strip_prefix("hsc'splice").and_then(|n| n.parse::<usize>().ok()) {
                        if let Some(SpliceResult::Exp(r)) = results.get(i) {
                            *e = r.clone();
                        }
                        return true;
                    }
                }
            }
            false
        }
        WalkNode::Pat(p) => {
            if let Pat::Var(name, _) = p {
                if let Some(i) = name.strip_prefix("hsc'splice").and_then(|n| n.parse::<usize>().ok()) {
                    if let Some(SpliceResult::Pat(r)) = results.get(i) {
                        *p = r.clone();
                    }
                    return true;
                }
            }
            false
        }
        WalkNode::Type(t) => {
            if let Type::Con(q, _) = t {
                if q.qual.is_none() {
                    if let Some(i) = q.name.strip_prefix("hsc'splice").and_then(|n| n.parse::<usize>().ok()) {
                        if let Some(SpliceResult::Type(r)) = results.get(i) {
                            *t = r.clone();
                        }
                        return true;
                    }
                }
            }
            false
        }
    });
}

/// The module the expression/pattern splices of `m` are compiled in: `m`'s imports, and one
/// binding per splice that runs it (`unsafePerformIO (runQ splice)`, an `Exp` or `Pat`).
pub fn splice_module(m: &Module, splices: &[Splice], name: &str, table: Expr, setup: Expr, file: &str) -> Module {
    splice_module_at(m.imports.clone(), Vec::new(), splices, name, table, setup, (file, &m.name))
}

/// The module a batch of declaration splices runs in: the module's name and imports, the
/// declarations before the splices, and the splices (each a `[Dec]`).
pub fn decl_splices_module(m: &Module, before: Vec<Decl>, splices: &[Splice], table: Expr, setup: Expr, file: &str) -> Module {
    splice_module_at(m.imports.clone(), before, splices, &m.name, table, setup, (file, &m.name))
}

/// The IO action that sets, before a splice runs, the extensions on in the module (for
/// `isExtEnabled`), the fixities `reifyFixity` answers from, and the scope table `lookupTypeName`
/// and `lookupValueName` answer from.
pub fn splice_setup(
    exts: &[String],
    fixities: &[(String, String, crate::syntax::ast::Assoc, u8)],
    roles: &[(String, String, Vec<crate::syntax::ast::Role>)],
    lookup_data: &str,
    loc: Loc,
) -> Expr {
    let str = |x: &str| Expr::Lit(Lit::Str(x.to_string()), loc);
    let syn = |n: &str| Expr::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: n.into() }, loc);
    // TH's `Extension` constructors spell some names as GHC's command line does not.
    let th_name = |e: &str| match e {
        "GeneralisedNewtypeDeriving" => "GeneralizedNewtypeDeriving".to_string(),
        "CPP" => "Cpp".to_string(),
        "Rank2Types" => "RankNTypes".to_string(),
        other => other.to_string(),
    };
    let names = Expr::List(exts.iter().map(|e| str(&th_name(e))).collect(), loc);
    let fix = Expr::List(
        fixities
            .iter()
            .map(|(m, op, assoc, prec)| {
                let dir = syn(match assoc {
                    crate::syntax::ast::Assoc::Left => "InfixL",
                    crate::syntax::ast::Assoc::Right => "InfixR",
                    crate::syntax::ast::Assoc::None => "InfixN",
                });
                let f = app(app(syn("Fixity"), lit_int(&prec.to_string(), loc)), dir);
                Expr::Tuple(vec![Some(str(m)), Some(str(op)), Some(f)], loc)
            })
            .collect(),
        loc,
    );
    let role_list = Expr::List(
        roles
            .iter()
            .map(|(m, name, rs)| {
                let r_exprs = rs
                    .iter()
                    .map(|r| {
                        syn(match r {
                            crate::syntax::ast::Role::Nominal => "NominalR",
                            crate::syntax::ast::Role::Representational => "RepresentationalR",
                            crate::syntax::ast::Role::Phantom => "PhantomR",
                            crate::syntax::ast::Role::Infer => "InferR",
                        })
                    })
                    .collect();
                Expr::Tuple(vec![Some(str(m)), Some(str(name)), Some(Expr::List(r_exprs, loc))], loc)
            })
            .collect(),
        loc,
    );
    let write = |var: &str, v: Expr| app(app(th_var("GHC.Internal.IORef", "writeIORef", loc), th_var("GHC.Internal.TH.Syntax", var, loc)), v);
    let then = |a: Expr, b: Expr| app(app(th_var("GHC.Internal.Base", ">>", loc), a), b);
    then(
        write("hscExtensions", names),
        then(
            write("hscFixities", fix),
            then(write("hscRoles", role_list), write("hscLookupData", str(lookup_data))),
        ),
    )
}

/// The type names quoted (`''T`) in the splices: the types of other modules `reify` may be asked about.
pub fn quoted_types(splices: &[&Expr]) -> Vec<QName> {
    let mut out = Vec::new();
    let mut locals = Vec::new();
    for e in splices {
        let mut e = (*e).clone();
        walk_expr(&mut e, &mut locals, &mut |node, _| {
            if let WalkNode::Expr(Expr::NameQuote(true, q, _)) = node {
                if !out.contains(q) {
                    out.push(q.clone());
                }
            }
            false
        });
    }
    out
}

/// The value names splices quote (`'f`, `'Con`).
pub fn quoted_values(splices: &[&Expr]) -> Vec<QName> {
    let mut out = Vec::new();
    let mut locals = Vec::new();
    for e in splices {
        let mut e = (*e).clone();
        walk_expr(&mut e, &mut locals, &mut |node, _| {
            if let WalkNode::Expr(Expr::NameQuote(false, q, _)) = node {
                if !out.contains(q) {
                    out.push(q.clone());
                }
            }
            false
        });
    }
    out
}

/// String literals appearing in splice bodies, used to seed `reify` tables for types/constructors
/// looked up via `lookupTypeName` / `lookupValueName`.
pub fn splice_string_lits(splices: &[&Expr]) -> Vec<String> {
    let mut out = Vec::new();
    let mut locals = Vec::new();
    for e in splices {
        let mut e = (*e).clone();
        walk_expr(&mut e, &mut locals, &mut |node, _| {
            if let WalkNode::Expr(Expr::Lit(Lit::Str(s), _)) = node {
                if !s.is_empty() && !out.contains(s) {
                    out.push(s.clone());
                }
            }
            false
        });
    }
    out
}

/// `at` is the file and module the splices are in, for `location`.
fn splice_module_at(imports: Vec<Import>, before: Vec<Decl>, splices: &[Splice], name: &str, table: Expr, setup: Expr, at: (&str, &str)) -> Module {
    let module_loc = splices.first().map_or(Loc::default(), |s| s.loc);
    let mut decls = before;
    // The reify table and the setup are bound once and shared by the splices (a table can be large).
    let shared = |name: &str, body: Expr| Decl::Fun {
        name: name.into(),
        clauses: vec![Clause { pats: Vec::new(), rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc: module_loc, end: module_loc }],
        loc: module_loc,
    };
    decls.push(shared("hsc'reifyTable", table));
    decls.push(shared("hsc'setup", setup));
    let table = Expr::Var(QName::unqual("hsc'reifyTable"), module_loc);
    let setup = Expr::Var(QName::unqual("hsc'setup"), module_loc);
    let mk_io_unit = |loc: Loc| {
        Type::App(
            Box::new(Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "IO".into() }, loc)),
            Box::new(Type::Con(QName { qual: Some("%G:Builtin".into()), name: "()".into() }, loc)),
        )
    };
    for (i, s) in splices.iter().enumerate() {
        let loc = s.loc;
        let result = match s.kind {
            SpliceKind::Exp => Type::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Exp".into() }, loc),
            SpliceKind::Pat => Type::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Pat".into() }, loc),
            SpliceKind::Type => Type::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Type".into() }, loc),
            SpliceKind::Dec => Type::List(Box::new(Type::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Dec".into() }, loc)), loc),
        };
        // The reify table, location, and local variables in scope are set before the splice runs.
        let write_ref = |var: &str, v: Expr| app(app(th_var("GHC.Internal.IORef", "writeIORef", loc), th_var("GHC.Internal.TH.Syntax", var, loc)), v);
        let set_table = write_ref("hscReifyTable", table.clone());
        let then = |a: Expr, b: Expr| app(app(th_var("GHC.Internal.Base", ">>", loc), a), b);
        let str = |x: &str| Expr::Lit(Lit::Str(x.to_string()), loc);
        let pos = Expr::Tuple(vec![Some(lit_int(&loc.line.to_string(), loc)), Some(lit_int(&loc.col.to_string(), loc))], loc);
        let mut here = Expr::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Loc".into() }, loc);
        for x in [str(at.0), str("main"), str(at.1), pos.clone(), pos] {
            here = app(here, x);
        }
        let set_loc = write_ref("hscLocation", here);
        let local_list = Expr::List(s.locals.iter().map(|v| str(v)).collect(), loc);
        let set_locals = write_ref("hscLocalVars", local_list);
        let run = app(
            th_var("GHC.Internal.IO.Unsafe", "unsafePerformIO", loc),
            then(
                setup.clone(),
                then(
                    set_table,
                    then(set_loc, then(set_locals, app(th_var("GHC.Internal.TH.Syntax", "runQ", loc), s.body.clone()))),
                ),
            ),
        );
        let typed = Expr::Sig(Box::new(run), result, loc);
        decls.push(Decl::Fun {
            name: placeholder(i),
            clauses: vec![Clause {
                pats: Vec::new(),
                rhs: Rhs { body: Body::Plain(typed), wheres: Vec::new() },
                loc,
                end: loc,
            }],
            loc,
        });
        let io_unit = mk_io_unit(loc);
        let force = app(th_var("GHC.Internal.TH.Syntax", "hscForceSplice", loc), Expr::Var(QName::unqual(placeholder(i)), loc));
        decls.push(Decl::Fun {
            name: forcer(i),
            clauses: vec![Clause {
                pats: Vec::new(),
                rhs: Rhs { body: Body::Plain(Expr::Sig(Box::new(force), io_unit.clone(), loc)), wheres: Vec::new() },
                loc,
                end: loc,
            }],
            loc,
        });
        // For a native run of the splices: the action printing the result (`hscPrintSplice`).
        let print = app(th_var("GHC.Internal.TH.Syntax", "hscPrintSplice", loc), Expr::Var(QName::unqual(placeholder(i)), loc));
        decls.push(Decl::Fun {
            name: printer(i),
            clauses: vec![Clause {
                pats: Vec::new(),
                rhs: Rhs { body: Body::Plain(Expr::Sig(Box::new(print), io_unit, loc)), wheres: Vec::new() },
                loc,
                end: loc,
            }],
            loc,
        });
    }
    let unit = Type::Con(QName { qual: Some("%G:Builtin".into()), name: "()".into() }, module_loc);
    let io_unit = mk_io_unit(module_loc);
    let decs_ty = Type::List(Box::new(Type::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: "Dec".into() }, module_loc)), module_loc);
    let run_fin_io = th_var("GHC.Internal.TH.Syntax", "hscRunModFinalizers", module_loc);
    decls.push(shared(
        RUN_FINALIZERS,
        Expr::Sig(Box::new(app(th_var("GHC.Internal.IO.Unsafe", "unsafePerformIO", module_loc), run_fin_io.clone())), unit, module_loc),
    ));
    decls.push(shared(RUN_FINALIZERS_IO, Expr::Sig(Box::new(run_fin_io), io_unit.clone(), module_loc)));
    let read_top = app(
        th_var("GHC.Internal.IORef", "readIORef", module_loc),
        th_var("GHC.Internal.TH.Syntax", "hscAddedTopDecls", module_loc),
    );
    decls.push(shared(
        TOP_DECLS,
        Expr::Sig(Box::new(app(th_var("GHC.Internal.IO.Unsafe", "unsafePerformIO", module_loc), read_top)), decs_ty, module_loc),
    ));
    decls.push(shared(
        PRINT_TOP_DECLS,
        Expr::Sig(Box::new(th_var("GHC.Internal.TH.Syntax", "hscPrintTopDecls", module_loc)), io_unit, module_loc),
    ));
    Module { name: name.to_string(), exports: None, export_locs: Vec::new(), imports, decls, kind_annotations: Vec::new(), erased_types: Vec::new(), loc: module_loc, rules: Vec::new(), has_rules: false, inlines: Vec::new(), visible_cons: None, deprecations: Vec::new() }
}

// ----- walking the expressions and patterns of a module ----------------------------------

fn push_pat_vars(p: &Pat, out: &mut Vec<String>, record_fields: Option<&RecordFields>) {
    match p {
        Pat::Var(v, _) => out.push(v.clone()),
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            for x in ps {
                push_pat_vars(x, out, record_fields);
            }
        }
        Pat::Rec { con, fields, dotdot, .. } => {
            for (q, fp) in fields {
                match fp {
                    Some(x) => push_pat_vars(x, out, record_fields),
                    None => out.push(q.name.clone()),
                }
            }
            if *dotdot {
                if let Some(rf) = record_fields {
                    if let Some(labels) = rf.get(&(con.qual.clone(), con.name.clone())) {
                        for label in labels {
                            if !fields.iter().any(|(q, _)| q.name == *label) {
                                out.push(label.clone());
                            }
                        }
                    }
                }
            }
        }
        Pat::As(v, x, _) => {
            out.push(v.clone());
            push_pat_vars(x, out, record_fields);
        }
        Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::Sig(x, _, _) | Pat::View(_, x, _) | Pat::PatSyn(_, x, _, _) => {
            push_pat_vars(x, out, record_fields)
        }
        Pat::OpChain(items, _) => {
            for it in items {
                if let PatOpItem::Operand(x) = it {
                    push_pat_vars(x, out, record_fields);
                }
            }
        }
        Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) | Pat::Splice(..) | Pat::TyArg(..) | Pat::EmbType(..) => {}
    }
}

fn push_decl_binders(ds: &[Decl], out: &mut Vec<String>, record_fields: Option<&RecordFields>) {
    for d in ds {
        match d {
            Decl::Fun { name, .. } => out.push(name.clone()),
            Decl::PatBind { pat, .. } => push_pat_vars(pat, out, record_fields),
            Decl::MultBind { decl, .. } => {
                push_decl_binders(std::slice::from_ref(decl.as_ref()), out, record_fields)
            }
            Decl::Many(inner) => push_decl_binders(inner, out, record_fields),
            _ => {}
        }
    }
}

/// Collects global names referenced inside Template Haskell splices and quasi-quotations
/// before expansion removes them from the AST, so `-Wunused-imports` and `-Wunused-top-binds`
/// treat them as used.
pub(crate) fn collect_splice_refs(m: &mut Module) -> Vec<(QName, bool)> {
    let mut out = Vec::new();
    for d in &m.decls {
        if let Decl::Splice(e, _) = d {
            collect_expr_refs(e, &mut out);
        }
    }
    let mut locals = Vec::new();
    walk_decls(&mut m.decls, &mut locals, &mut |node, _| match node {
        // Splices inside quotations remain in the AST and are renamed normally.
        WalkNode::Expr(
            Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..),
        ) => true,
        WalkNode::Expr(Expr::Splice(_, body, _)) => {
            collect_expr_refs(body, &mut out);
            true
        }
        // Expression quasi-quotation: `hsc'quasiquote quoter "text"`.
        WalkNode::Expr(Expr::App(f, _)) => {
            if let Expr::App(g, quoter) = f.as_ref() {
                if let Expr::Var(q, _) = g.as_ref() {
                    if q.qual.is_none() && q.name == QUASI_QUOTE {
                        collect_expr_refs(quoter, &mut out);
                        return true;
                    }
                }
            }
            false
        }
        WalkNode::Pat(Pat::Splice(body, _)) => {
            collect_expr_refs(body, &mut out);
            true
        }
        WalkNode::Type(Type::Splice(body, _)) => {
            collect_expr_refs(body, &mut out);
            true
        }
        _ => false,
    });
    out
}

fn collect_expr_refs(e: &Expr, out: &mut Vec<(QName, bool)>) {
    match e {
        Expr::Var(q, _) | Expr::Con(q, _) => out.push((q.clone(), false)),
        Expr::NameQuote(is_type, q, _) => out.push((q.clone(), *is_type)),
        Expr::App(a, b) => {
            collect_expr_refs(a, out);
            collect_expr_refs(b, out);
        }
        Expr::TyApp(a, t, _) | Expr::Sig(a, t, _) => {
            collect_expr_refs(a, out);
            collect_type_refs(t, out);
        }
        Expr::OpChain(items, _) => {
            for it in items {
                match it {
                    OpItem::Operand(x) => collect_expr_refs(x, out),
                    OpItem::Op(q, _) => out.push((q.clone(), false)),
                    OpItem::Neg(_) => {}
                }
            }
        }
        Expr::Lam(ps, b, _) => {
            for p in ps {
                collect_pat_refs(p, out);
            }
            collect_expr_refs(b, out);
        }
        Expr::Splice(_, b, _) => collect_expr_refs(b, out),
        Expr::Let(ds, b, _) => {
            for d in ds {
                collect_decl_refs(d, out);
            }
            collect_expr_refs(b, out);
        }
        Expr::If(c, t, f, _) => {
            collect_expr_refs(c, out);
            collect_expr_refs(t, out);
            collect_expr_refs(f, out);
        }
        Expr::MultiIf(alts, _) => {
            for (gs, rhs) in alts {
                for s in gs {
                    collect_stmt_refs(s, out);
                }
                collect_expr_refs(rhs, out);
            }
        }
        Expr::Case(s, alts, _) => {
            collect_expr_refs(s, out);
            for a in alts {
                collect_pat_refs(&a.pat, out);
                collect_rhs_refs(&a.rhs, out);
            }
        }
        Expr::LamCase(alts, _) => {
            for a in alts {
                collect_pat_refs(&a.pat, out);
                collect_rhs_refs(&a.rhs, out);
            }
        }
        Expr::Do(stmts, _) | Expr::QDo(_, stmts, _) => {
            for s in stmts {
                collect_stmt_refs(s, out);
            }
        }
        Expr::Tuple(es, _) => {
            for el in es.iter().flatten() {
                collect_expr_refs(el, out);
            }
        }
        Expr::List(es, _) => {
            for el in es {
                collect_expr_refs(el, out);
            }
        }
        Expr::ArithSeq { from, then, to, .. } => {
            collect_expr_refs(from, out);
            if let Some(t) = then {
                collect_expr_refs(t, out);
            }
            if let Some(t) = to {
                collect_expr_refs(t, out);
            }
        }
        Expr::ListComp(body, branches, _) => {
            collect_expr_refs(body, out);
            for b in branches {
                for s in b {
                    collect_stmt_refs(s, out);
                }
            }
        }
        Expr::LeftSection(x, op, _) | Expr::RightSection(op, x, _) => {
            out.push((op.clone(), false));
            collect_expr_refs(x, out);
        }
        Expr::RecCon { con, fields, .. } => {
            out.push((con.clone(), false));
            for (f, v) in fields {
                out.push((f.clone(), false));
                if let Some(x) = v {
                    collect_expr_refs(x, out);
                }
            }
        }
        Expr::RecUpd(x, fields, _) => {
            collect_expr_refs(x, out);
            for (f, v) in fields {
                out.push((f.clone(), false));
                if let Some(val) = v {
                    collect_expr_refs(val, out);
                }
            }
        }
        Expr::Quote(_, Some(b), _) => collect_expr_refs(b, out),
        Expr::QuoteType(t, _) => collect_type_refs(t, out),
        Expr::QuotePat(p, _) => collect_pat_refs(p, out),
        Expr::QuoteDecls(ds, _) => {
            for d in ds {
                collect_decl_refs(d, out);
            }
        }
        _ => {}
    }
}

fn collect_pat_refs(p: &Pat, out: &mut Vec<(QName, bool)>) {
    match p {
        Pat::Con(q, ps, _) => {
            out.push((q.clone(), false));
            for x in ps {
                collect_pat_refs(x, out);
            }
        }
        Pat::Rec { con, fields, .. } => {
            out.push((con.clone(), false));
            for (f, fp) in fields {
                out.push((f.clone(), false));
                if let Some(x) = fp {
                    collect_pat_refs(x, out);
                }
            }
        }
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            for x in ps {
                collect_pat_refs(x, out);
            }
        }
        Pat::As(_, x, _) | Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::PatSyn(_, x, _, _) => collect_pat_refs(x, out),
        Pat::Sig(x, t, _) => {
            collect_pat_refs(x, out);
            collect_type_refs(t, out);
        }
        Pat::View(e, x, _) => {
            collect_expr_refs(e, out);
            collect_pat_refs(x, out);
        }
        Pat::OpChain(items, _) => {
            for it in items {
                match it {
                    PatOpItem::Operand(x) => collect_pat_refs(x, out),
                    PatOpItem::Op(q, _) => out.push((q.clone(), false)),
                }
            }
        }
        Pat::Splice(e, _) => collect_expr_refs(e, out),
        Pat::TyArg(t, _) | Pat::EmbType(t, _) => collect_type_refs(t, out),
        Pat::Var(..) | Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) => {}
    }
}

fn collect_decl_refs(d: &Decl, out: &mut Vec<(QName, bool)>) {
    match d {
        Decl::Fun { clauses, .. } => {
            for c in clauses {
                for p in &c.pats {
                    collect_pat_refs(p, out);
                }
                collect_rhs_refs(&c.rhs, out);
            }
        }
        Decl::PatBind { pat, rhs, .. } => {
            collect_pat_refs(pat, out);
            collect_rhs_refs(rhs, out);
        }
        Decl::Sig { ty, .. } => collect_type_refs(ty, out),
        Decl::IPBind { expr, .. } | Decl::Splice(expr, _) => collect_expr_refs(expr, out),
        Decl::Many(ds) => ds.iter().for_each(|x| collect_decl_refs(x, out)),
        _ => {}
    }
}

fn collect_rhs_refs(r: &Rhs, out: &mut Vec<(QName, bool)>) {
    match &r.body {
        Body::Plain(e) => collect_expr_refs(e, out),
        Body::Guarded(alts) => {
            for (gs, e) in alts {
                for s in gs {
                    collect_stmt_refs(s, out);
                }
                collect_expr_refs(e, out);
            }
        }
    }
    for w in &r.wheres {
        collect_decl_refs(w, out);
    }
}

fn collect_stmt_refs(s: &Stmt, out: &mut Vec<(QName, bool)>) {
    match s {
        Stmt::Bind { pat, expr, .. } => {
            collect_pat_refs(pat, out);
            collect_expr_refs(expr, out);
        }
        Stmt::Expr { expr, .. } => collect_expr_refs(expr, out),
        Stmt::Let { decls, .. } => decls.iter().for_each(|d| collect_decl_refs(d, out)),
    }
}

fn collect_type_refs(t: &Type, out: &mut Vec<(QName, bool)>) {
    match t {
        Type::Con(q, _) => out.push((q.clone(), true)),
        Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
            collect_type_refs(a, out);
            collect_type_refs(b, out);
        }
        Type::List(a, _) => collect_type_refs(a, out),
        Type::Tuple(ts, _) => ts.iter().for_each(|x| collect_type_refs(x, out)),
        Type::Forall { body, .. } => collect_type_refs(body, out),
        Type::Qual(ctx, body) => {
            ctx.iter().for_each(|c| collect_type_refs(c, out));
            collect_type_refs(body, out);
        }
        Type::OpChain(items, _) => {
            for it in items {
                match it {
                    TypeOpItem::Operand(x) => collect_type_refs(x, out),
                    TypeOpItem::Op(q, _) => out.push((q.clone(), true)),
                }
            }
        }
        Type::Splice(e, _) => collect_expr_refs(e, out),
        _ => {}
    }
}

enum WalkNode<'a> {
    Expr(&'a mut Expr),
    Pat(&'a mut Pat),
    Type(&'a mut Type),
}

/// Calls `f` on every expression, pattern, and type of the declarations, outermost first;
/// returning `true` skips visiting children.
fn walk_decls(ds: &mut [Decl], locals: &mut Vec<String>, f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool) {
    walk_decls_with(ds, locals, None, f);
}

fn walk_decls_with(
    ds: &mut [Decl],
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    for d in ds {
        walk_decl(d, locals, rf, f);
    }
}

fn walk_decl(
    d: &mut Decl,
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    match d {
        Decl::Fun { clauses, .. } => {
            for c in clauses {
                for p in &mut c.pats {
                    walk_pat(p, locals, rf, f);
                }
                let mark = locals.len();
                for p in &c.pats {
                    push_pat_vars(p, locals, rf);
                }
                walk_rhs(&mut c.rhs, locals, rf, f);
                locals.truncate(mark);
            }
        }
        Decl::PatBind { pat, rhs, .. } => {
            walk_pat(pat, locals, rf, f);
            walk_rhs(rhs, locals, rf, f);
        }
        Decl::MultBind { mult, decl, .. } => {
            walk_type(mult, locals, rf, f);
            walk_decl(decl, locals, rf, f);
        }
        Decl::IPBind { expr, .. } => walk_expr_with(expr, locals, rf, f),
        Decl::Sig { ty, .. }
        | Decl::DefaultSig { ty, .. }
        | Decl::PatSynSig { ty, .. }
        | Decl::Foreign { ty, .. } => walk_type(ty, locals, rf, f),
        Decl::KindSig { kind, .. } => walk_type(kind, locals, rf, f),
        Decl::TypeSyn { tyvars, rhs, .. } => {
            for b in tyvars {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            walk_type(rhs, locals, rf, f);
        }
        Decl::Data(dd) => {
            for c in &mut dd.context {
                walk_type(c, locals, rf, f);
            }
            for b in &mut dd.tyvars {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            if let Some(k) = &mut dd.kind_sig {
                walk_type(k, locals, rf, f);
            }
            for con in &mut dd.cons {
                for b in &mut con.exist {
                    if let Some(k) = &mut b.kind {
                        walk_type(k, locals, rf, f);
                    }
                }
                for c in &mut con.context {
                    walk_type(c, locals, rf, f);
                }
                match &mut con.fields {
                    ConFields::Positional(fs) => {
                        for fld in fs {
                            walk_type(&mut fld.ty, locals, rf, f);
                            if let Some(m) = &mut fld.mult {
                                walk_type(m, locals, rf, f);
                            }
                        }
                    }
                    ConFields::Record(fs) => {
                        for (_, fld) in fs {
                            walk_type(&mut fld.ty, locals, rf, f);
                            if let Some(m) = &mut fld.mult {
                                walk_type(m, locals, rf, f);
                            }
                        }
                    }
                }
                if let Some(r) = &mut con.gadt_result {
                    walk_type(r, locals, rf, f);
                }
            }
            for drv in &mut dd.deriving {
                for c in &mut drv.classes {
                    walk_type(c, locals, rf, f);
                }
                if let Some(v) = &mut drv.via {
                    walk_type(v, locals, rf, f);
                }
            }
        }
        Decl::Instance(id) => {
            for b in &mut id.binders {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            for c in &mut id.context {
                walk_type(c, locals, rf, f);
            }
            walk_type(&mut id.head, locals, rf, f);
            walk_decls_with(&mut id.decls, locals, rf, f);
        }
        Decl::Class(cd) => {
            for c in &mut cd.context {
                walk_type(c, locals, rf, f);
            }
            for b in &mut cd.tyvars {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            walk_decls_with(&mut cd.decls, locals, rf, f);
        }
        Decl::Deriving(sd) => {
            if let Some(v) = &mut sd.via {
                walk_type(v, locals, rf, f);
            }
            for c in &mut sd.context {
                walk_type(c, locals, rf, f);
            }
            walk_type(&mut sd.head, locals, rf, f);
        }
        Decl::TypeFamily { params, result_kind, equations, .. } => {
            for b in params {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            if let Some(rk) = result_kind {
                walk_type(rk, locals, rf, f);
            }
            if let Some(eqs) = equations {
                for eq in eqs {
                    for a in &mut eq.args {
                        walk_type(a, locals, rf, f);
                    }
                    walk_type(&mut eq.rhs, locals, rf, f);
                }
            }
        }
        Decl::TypeInstance { equation, .. } => {
            for a in &mut equation.args {
                walk_type(a, locals, rf, f);
            }
            walk_type(&mut equation.rhs, locals, rf, f);
        }
        Decl::Default { types, .. } => {
            for t in types {
                walk_type(t, locals, rf, f);
            }
        }
        Decl::PatSyn { pat, dir, .. } => {
            walk_pat(pat, locals, rf, f);
            if let PatSynDir::Explicit(ds) = dir {
                walk_decls_with(ds, locals, rf, f);
            }
        }
        Decl::Many(ds) => walk_decls_with(ds, locals, rf, f),
        _ => {}
    }
}

fn walk_rhs(
    r: &mut Rhs,
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    let mark = locals.len();
    push_decl_binders(&r.wheres, locals, rf);
    match &mut r.body {
        Body::Plain(e) => walk_expr_with(e, locals, rf, f),
        Body::Guarded(alts) => {
            for (gs, e) in alts {
                let gmark = locals.len();
                walk_stmts_in_scope(gs, locals, rf, f);
                walk_expr_with(e, locals, rf, f);
                locals.truncate(gmark);
            }
        }
    }
    walk_decls_with(&mut r.wheres, locals, rf, f);
    locals.truncate(mark);
}

fn walk_stmts(
    ss: &mut [Stmt],
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    let mark = locals.len();
    walk_stmts_in_scope(ss, locals, rf, f);
    locals.truncate(mark);
}

fn walk_stmts_in_scope(
    ss: &mut [Stmt],
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    for s in ss {
        match s {
            Stmt::Bind { pat, expr, .. } => {
                walk_pat(pat, locals, rf, f);
                walk_expr_with(expr, locals, rf, f);
                push_pat_vars(pat, locals, rf);
            }
            Stmt::Expr { expr, .. } => walk_expr_with(expr, locals, rf, f),
            Stmt::Let { decls, .. } => {
                push_decl_binders(decls, locals, rf);
                walk_decls_with(decls, locals, rf, f);
            }
        }
    }
}

fn walk_type(
    t: &mut Type,
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    if f(WalkNode::Type(t), locals) {
        return;
    }
    match t {
        Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
            walk_type(a, locals, rf, f);
            walk_type(b, locals, rf, f);
        }
        Type::MultFun(m, a, b) => {
            walk_type(m, locals, rf, f);
            walk_type(a, locals, rf, f);
            walk_type(b, locals, rf, f);
        }
        Type::List(e, _) => walk_type(e, locals, rf, f),
        Type::Tuple(ts, _) => {
            for x in ts {
                walk_type(x, locals, rf, f);
            }
        }
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if let Some(k) = &mut b.kind {
                    walk_type(k, locals, rf, f);
                }
            }
            walk_type(body, locals, rf, f);
        }
        Type::Qual(ctx, body) => {
            for c in ctx {
                walk_type(c, locals, rf, f);
            }
            walk_type(body, locals, rf, f);
        }
        Type::OpChain(items, _) => {
            for it in items {
                if let TypeOpItem::Operand(x) = it {
                    walk_type(x, locals, rf, f);
                }
            }
        }
        Type::Splice(e, _) => walk_expr_with(e, locals, rf, f),
        Type::Var(..) | Type::Con(..) | Type::Lit(..) | Type::Wild(..) => {}
    }
}

fn walk_pat(
    p: &mut Pat,
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    if f(WalkNode::Pat(p), locals) {
        return;
    }
    match p {
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            for x in ps {
                walk_pat(x, locals, rf, f);
            }
        }
        Pat::Rec { fields, .. } => {
            for (_, x) in fields {
                if let Some(x) = x {
                    walk_pat(x, locals, rf, f);
                }
            }
        }
        Pat::As(_, x, _) | Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::PatSyn(_, x, _, _) => walk_pat(x, locals, rf, f),
        Pat::Sig(x, ty, _) => {
            walk_pat(x, locals, rf, f);
            walk_type(ty, locals, rf, f);
        }
        Pat::TyArg(ty, _) | Pat::EmbType(ty, _) => walk_type(ty, locals, rf, f),
        Pat::View(e, x, _) => {
            walk_expr_with(e, locals, rf, f);
            walk_pat(x, locals, rf, f);
        }
        Pat::OpChain(items, _) => {
            for it in items {
                if let PatOpItem::Operand(x) = it {
                    walk_pat(x, locals, rf, f);
                }
            }
        }
        Pat::Splice(e, _) => walk_expr_with(e, locals, rf, f),
        Pat::Wild(_) | Pat::Var(..) | Pat::Lit(..) | Pat::NegLit(..) => {}
    }
}

fn walk_expr(e: &mut Expr, locals: &mut Vec<String>, f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool) {
    walk_expr_with(e, locals, None, f);
}

fn walk_expr_with(
    e: &mut Expr,
    locals: &mut Vec<String>,
    rf: Option<&RecordFields>,
    f: &mut dyn FnMut(WalkNode<'_>, &[String]) -> bool,
) {
    if f(WalkNode::Expr(e), locals) {
        return;
    }
    match e {
        Expr::App(a, b) | Expr::ViewPat(a, b, _) => {
            walk_expr_with(a, locals, rf, f);
            walk_expr_with(b, locals, rf, f);
        }
        Expr::OrPat(alts, _) => {
            for a in alts {
                walk_expr_with(a, locals, rf, f);
            }
        }
        Expr::TyApp(a, ty, _) | Expr::Sig(a, ty, _) => {
            walk_expr_with(a, locals, rf, f);
            walk_type(ty, locals, rf, f);
        }
        Expr::AsPat(_, a, _) | Expr::LazyPat(a, _) | Expr::BangPat(a, _) => {
            walk_expr_with(a, locals, rf, f)
        }
        Expr::OpChain(items, _) => {
            for it in items {
                if let OpItem::Operand(x) = it {
                    walk_expr_with(x, locals, rf, f);
                }
            }
        }
        Expr::Lam(pats, body, _) => {
            for p in pats.iter_mut() {
                walk_pat(p, locals, rf, f);
            }
            let mark = locals.len();
            for p in pats.iter() {
                push_pat_vars(p, locals, rf);
            }
            walk_expr_with(body, locals, rf, f);
            locals.truncate(mark);
        }
        Expr::Let(ds, body, _) => {
            let mark = locals.len();
            push_decl_binders(ds, locals, rf);
            walk_decls_with(ds, locals, rf, f);
            walk_expr_with(body, locals, rf, f);
            locals.truncate(mark);
        }
        Expr::If(a, b, c, _) => {
            walk_expr_with(a, locals, rf, f);
            walk_expr_with(b, locals, rf, f);
            walk_expr_with(c, locals, rf, f);
        }
        Expr::MultiIf(alts, _) => {
            for (gs, x) in alts {
                let mark = locals.len();
                walk_stmts_in_scope(gs, locals, rf, f);
                walk_expr_with(x, locals, rf, f);
                locals.truncate(mark);
            }
        }
        Expr::Case(s, alts, _) => {
            walk_expr_with(s, locals, rf, f);
            for a in alts {
                walk_pat(&mut a.pat, locals, rf, f);
                let mark = locals.len();
                push_pat_vars(&a.pat, locals, rf);
                walk_rhs(&mut a.rhs, locals, rf, f);
                locals.truncate(mark);
            }
        }
        Expr::LamCase(alts, _) => {
            for a in alts {
                walk_pat(&mut a.pat, locals, rf, f);
                let mark = locals.len();
                push_pat_vars(&a.pat, locals, rf);
                walk_rhs(&mut a.rhs, locals, rf, f);
                locals.truncate(mark);
            }
        }
        Expr::Do(ss, _) | Expr::QDo(_, ss, _) => walk_stmts(ss, locals, rf, f),
        Expr::Tuple(xs, _) => {
            for x in xs.iter_mut().flatten() {
                walk_expr_with(x, locals, rf, f);
            }
        }
        Expr::List(xs, _) => {
            for x in xs {
                walk_expr_with(x, locals, rf, f);
            }
        }
        Expr::ArithSeq { from, then, to, .. } => {
            walk_expr_with(from, locals, rf, f);
            if let Some(t) = then {
                walk_expr_with(t, locals, rf, f);
            }
            if let Some(t) = to {
                walk_expr_with(t, locals, rf, f);
            }
        }
        Expr::ListComp(body, branches, _) => {
            let mark = locals.len();
            for b in branches.iter() {
                for s in b {
                    match s {
                        Stmt::Bind { pat, .. } => push_pat_vars(pat, locals, rf),
                        Stmt::Let { decls, .. } => push_decl_binders(decls, locals, rf),
                        Stmt::Expr { .. } => {}
                    }
                }
            }
            walk_expr_with(body, locals, rf, f);
            locals.truncate(mark);
            for b in branches {
                walk_stmts(b, locals, rf, f);
            }
        }
        Expr::LeftSection(a, _, _) | Expr::RightSection(_, a, _) => walk_expr_with(a, locals, rf, f),
        Expr::RecCon { fields, .. } => {
            for (_, v) in fields {
                if let Some(v) = v {
                    walk_expr_with(v, locals, rf, f);
                }
            }
        }
        Expr::RecUpd(r, fields, _) => {
            walk_expr_with(r, locals, rf, f);
            for (_, v) in fields {
                if let Some(v) = v {
                    walk_expr_with(v, locals, rf, f);
                }
            }
        }
        Expr::Splice(_, x, _) => walk_expr_with(x, locals, rf, f),
        _ => {}
    }
}

/// Whether a module has expression/pattern/type splices or quasi-quotations to run.
pub fn has_splices(m: &Module, allow_th: bool) -> bool {
    let mut m = m.clone();
    let mut found = false;
    let mut locals = Vec::new();
    walk_decls(&mut m.decls, &mut locals, &mut |node, ls| {
        let mut sink = Vec::new();
        let hit = match node {
            WalkNode::Expr(e) => take_one_expr(e, ls, None, &mut sink, allow_th),
            WalkNode::Pat(p) => take_one_pat(p, ls, None, &mut sink, allow_th),
            WalkNode::Type(t) => take_one_type(t, ls, None, &mut sink, allow_th),
        };
        if hit && !sink.is_empty() {
            found = true;
        }
        found || hit
    });
    found
}

/// Whether an expression contains expression/pattern/type splices or quasi-quotations to run.
pub fn has_expr_splices(e: &Expr, allow_th: bool) -> bool {
    let mut e = e.clone();
    let mut found = false;
    let mut locals = Vec::new();
    walk_expr(&mut e, &mut locals, &mut |node, ls| {
        let mut sink = Vec::new();
        let hit = match node {
            WalkNode::Expr(x) => take_one_expr(x, ls, None, &mut sink, allow_th),
            WalkNode::Pat(p) => take_one_pat(p, ls, None, &mut sink, allow_th),
            WalkNode::Type(t) => take_one_type(t, ls, None, &mut sink, allow_th),
        };
        if hit && !sink.is_empty() {
            found = true;
        }
        found || hit
    });
    found
}

// ----- running the splices ---------------------------------------------------------------

const Q_STATE_GLOBAL: &str = "GHC.Internal.TH.Syntax.hscQState";

/// A runtime-independent snapshot of a pure Haskell value stored in Template Haskell's `Q` state
/// (`putQ`/`getQ`), preserving full qualified constructor names so it can be restored into a
/// subsequent splice runtime.
#[derive(Clone)]
pub enum QVal {
    Int(i64),
    Integer(String),
    Char(u32),
    Double(f64),
    Addr(Vec<u8>, usize),
    Bytes(Vec<u8>, bool),
    Vec(Vec<QVal>),
    Con(String, Vec<QVal>),
}

fn find_ref(rt: &Runtime, cell: &crate::interp::Cell) -> Option<std::rc::Rc<std::cell::RefCell<crate::interp::Cell>>> {
    let mut cur = cell.clone();
    for _ in 0..8 {
        match rt.force(&cur).ok()? {
            Value::Ref(r) => return Some(r),
            Value::Con(cv) if cv.args.len() == 1 => cur = cv.args[0].clone(),
            _ => return None,
        }
    }
    None
}

fn snapshot_cell(rt: &Runtime, cell: &crate::interp::Cell, depth: usize) -> Option<QVal> {
    if depth > 256 {
        return None;
    }
    match rt.force(cell).ok()? {
        Value::Int(i) => Some(QVal::Int(i)),
        Value::Integer(n) => Some(QVal::Integer(n.to_decimal())),
        Value::Char(ch) => Some(QVal::Char(ch)),
        Value::Double(d) => Some(QVal::Double(d)),
        Value::Addr(buf, off) => Some(QVal::Addr(buf.borrow().clone(), off)),
        Value::Bytes(ba) => Some(QVal::Bytes(ba.data.borrow().clone(), ba.pinned)),
        Value::Vec(v) => {
            let items: Vec<crate::interp::Cell> = v.borrow().clone();
            let mut out = Vec::with_capacity(items.len());
            for item in &items {
                out.push(snapshot_cell(rt, item, depth + 1)?);
            }
            Some(QVal::Vec(out))
        }
        Value::Con(cv) => {
            let mut args = Vec::with_capacity(cv.args.len());
            for arg in &cv.args {
                args.push(snapshot_cell(rt, arg, depth + 1)?);
            }
            Some(QVal::Con(cv.name.to_string(), args))
        }
        _ => None,
    }
}

fn restore_qval(qv: &QVal) -> crate::interp::Cell {
    use std::cell::RefCell;
    use std::rc::Rc;
    let val = match qv {
        QVal::Int(i) => Value::Int(*i),
        QVal::Integer(s) => Value::Integer(Rc::new(
            crate::interp::bigint::BigInt::parse(s).unwrap_or_else(crate::interp::bigint::BigInt::zero),
        )),
        QVal::Char(ch) => Value::Char(*ch),
        QVal::Double(d) => Value::Double(*d),
        QVal::Addr(buf, off) => Value::Addr(Rc::new(RefCell::new(buf.clone())), *off),
        QVal::Bytes(buf, pinned) => Value::byte_array(buf.clone(), *pinned),
        QVal::Vec(items) => Value::Vec(Rc::new(RefCell::new(items.iter().map(restore_qval).collect()))),
        QVal::Con(name, args) => Value::Con(Rc::new(crate::interp::ConVal {
            name: crate::interp::code::leak(name),
            args: args.iter().map(restore_qval).collect(),
        })),
    };
    Rc::new(RefCell::new(crate::interp::Thunk::Done(val)))
}

fn restore_q_state(rt: &Runtime, q_state: &Option<QVal>) {
    if let Some(qv) = q_state {
        if let Some(cell) = rt.global(Q_STATE_GLOBAL) {
            if let Some(r) = find_ref(rt, &cell) {
                *r.borrow_mut() = restore_qval(qv);
            }
        }
    }
}

fn capture_q_state(rt: &Runtime, had_in: bool) -> Option<QVal> {
    let cell = rt.global(Q_STATE_GLOBAL)?;
    if !had_in && !matches!(&*cell.borrow(), crate::interp::Thunk::Done(_)) {
        return None;
    }
    let r = find_ref(rt, &cell)?;
    let cur = r.borrow().clone();
    if matches!(rt.force(&cur), Ok(Value::Con(c)) if unqualify(c.name) == "[]" && c.args.is_empty()) {
        return None;
    }
    snapshot_cell(rt, &cur, 0)
}

/// Runs the expression/pattern/type splice bindings of a compiled program, runs any module finalizers
/// registered by them, and returns the converted splice results, any declarations added via
/// `addTopDecls`, serialised forms for interface recording when all values are serialisable
/// expression splices without `addTopDecls` or `Q` state, and the updated `putQ`/`getQ` state.
pub fn run_splices(
    binds: &[crate::core::TopBind],
    c_code: &CCode,
    module: &str,
    kinds: Vec<SpliceKind>,
    locs: Vec<Loc>,
    pre: Option<String>,
    q_state: Option<QVal>,
) -> Result<(Vec<SpliceResult>, Vec<Decl>, Option<Vec<String>>, Option<QVal>), String> {
    let count = kinds.len();
    let names: Vec<String> = (0..count).map(|i| format!("{module}.{}", placeholder(i))).collect();
    let fin_name = format!("{module}.{RUN_FINALIZERS}");
    let top_name = format!("{module}.{TOP_DECLS}");
    let mut roots = names.clone();
    roots.push(fin_name.clone());
    roots.push(top_name.clone());
    roots.push(Q_STATE_GLOBAL.to_string());
    roots.extend(pre.clone());
    with_runtime(binds, roots, c_code, move |rt| {
        let first_loc = locs.first().copied().unwrap_or_default();
        let had_q_in = q_state.is_some();
        restore_q_state(rt, &q_state);
        run_pre(rt, pre.as_deref(), first_loc)?;
        let mut out = Vec::with_capacity(count);
        let mut recs: Option<Vec<String>> = if kinds.iter().all(|k| *k == SpliceKind::Exp) {
            Some(Vec::with_capacity(count))
        } else {
            None
        };
        for ((name, kind), loc) in names.iter().zip(kinds).zip(locs) {
            let cell = rt.global(name).ok_or_else(|| format!("internal: splice {name} was not compiled"))?;
            let conv = Conv { rt, loc };
            match kind {
                SpliceKind::Exp => out.push(SpliceResult::Exp(conv.exp(&cell)?)),
                SpliceKind::Pat => out.push(SpliceResult::Pat(conv.pat(&cell)?)),
                SpliceKind::Type => out.push(SpliceResult::Type(conv.ty(&cell)?)),
                SpliceKind::Dec => return Err("internal: declaration splice in expression splice batch".into()),
            }
            if let Some(list) = &mut recs {
                let mut s = String::new();
                if serialize_cell(rt, &cell, &mut s).is_ok() {
                    list.push(s);
                } else {
                    recs = None;
                }
            }
        }
        let fin_cell = rt.global(&fin_name).ok_or_else(|| format!("internal: {fin_name} was not compiled"))?;
        Conv { rt, loc: first_loc }.force(&fin_cell)?;
        let top_cell = rt.global(&top_name).ok_or_else(|| format!("internal: {top_name} was not compiled"))?;
        let added = Conv { rt, loc: first_loc }.top_decs(&top_cell)?;
        let next_q_state = capture_q_state(rt, had_q_in);
        if !added.is_empty() || had_q_in || next_q_state.is_some() {
            recs = None;
        }
        Ok((out, added, recs, next_q_state))
    })
}

/// Runs a batch of declaration splices (the splice bindings of `module`, each a `[Dec]`), runs
/// any module finalizers registered by them, and concatenates the declarations they produced
/// together with any declarations added via `addTopDecls`, also returning serialised forms for
/// interface recording when all values are serialisable and no `addTopDecls` or `Q` state were used,
/// plus the updated `putQ`/`getQ` state.
pub fn run_decl_splices(
    binds: &[crate::core::TopBind],
    c_code: &CCode,
    module: &str,
    locs: Vec<Loc>,
    pre: Option<String>,
    q_state: Option<QVal>,
) -> Result<(Vec<Decl>, Option<Vec<String>>, Option<QVal>), String> {
    let names: Vec<String> = (0..locs.len()).map(|i| format!("{module}.{}", placeholder(i))).collect();
    let fin_name = format!("{module}.{RUN_FINALIZERS}");
    let top_name = format!("{module}.{TOP_DECLS}");
    let mut roots = names.clone();
    roots.push(fin_name.clone());
    roots.push(top_name.clone());
    roots.push(Q_STATE_GLOBAL.to_string());
    roots.extend(pre.clone());
    with_runtime(binds, roots, c_code, move |rt| {
        let first_loc = locs.first().copied().unwrap_or_default();
        let had_q_in = q_state.is_some();
        restore_q_state(rt, &q_state);
        run_pre(rt, pre.as_deref(), first_loc)?;
        let mut out = Vec::new();
        let mut recs: Option<Vec<String>> = Some(Vec::with_capacity(names.len()));
        for (name, loc) in names.iter().zip(locs) {
            let cell = rt.global(name).ok_or_else(|| format!("internal: splice {name} was not compiled"))?;
            out.extend(Conv { rt, loc }.top_decs(&cell)?);
            if let Some(list) = &mut recs {
                let mut s = String::new();
                if serialize_cell(rt, &cell, &mut s).is_ok() {
                    list.push(s);
                } else {
                    recs = None;
                }
            }
        }
        let fin_cell = rt.global(&fin_name).ok_or_else(|| format!("internal: {fin_name} was not compiled"))?;
        Conv { rt, loc: first_loc }.force(&fin_cell)?;
        let top_cell = rt.global(&top_name).ok_or_else(|| format!("internal: {top_name} was not compiled"))?;
        let added = Conv { rt, loc: first_loc }.top_decs(&top_cell)?;
        let next_q_state = capture_q_state(rt, had_q_in);
        if !added.is_empty() || had_q_in || next_q_state.is_some() {
            recs = None;
        }
        out.extend(added);
        Ok((out, recs, next_q_state))
    })
}

/// Serialises an evaluated Template Haskell value into the `hscSerialize` single-line format so
/// interface files can replay splices without re-running compile-time IO.
fn serialize_cell(rt: &Runtime, cell: &crate::interp::Cell, out: &mut String) -> Result<(), ()> {
    use std::fmt::Write;
    let v = rt.force(cell).map_err(|_| ())?;
    match v {
        Value::Char(ch) => {
            let _ = write!(out, "#{ch}");
            Ok(())
        }
        Value::Int(i) => {
            let _ = write!(out, "%{i}");
            Ok(())
        }
        Value::Integer(n) => {
            let _ = write!(out, "%{}", n.to_decimal());
            Ok(())
        }
        Value::Double(d) => {
            let _ = write!(out, "={}", d.to_bits());
            Ok(())
        }
        Value::Bytes(ba) => {
            out.push('@');
            let data = ba.data.borrow();
            for (idx, b) in data.iter().enumerate() {
                if idx > 0 {
                    out.push(',');
                }
                let _ = write!(out, "{b}");
            }
            out.push('@');
            Ok(())
        }
        Value::Con(cv) => {
            let name = unqualify(cv.name);
            if name == "Bytes" && cv.args.len() == 3 {
                let off = cell_usize(rt, &cv.args[1])?;
                let size = cell_usize(rt, &cv.args[2])?;
                let Value::Con(fp) = rt.force(&cv.args[0]).map_err(|_| ())? else { return Err(()) };
                let bytes: Vec<u8> = match rt.force(&fp.args[0]).map_err(|_| ())? {
                    Value::Addr(buf, base) => {
                        let buf = buf.borrow();
                        let start = (base + off).min(buf.len());
                        buf[start..(start + size).min(buf.len())].to_vec()
                    }
                    Value::Bytes(ba) => {
                        let buf = ba.data.borrow();
                        let start = off.min(buf.len());
                        buf[start..(start + size).min(buf.len())].to_vec()
                    }
                    _ => return Err(()),
                };
                out.push_str("(Bytes (FP @");
                for (idx, b) in bytes.iter().enumerate() {
                    if idx > 0 {
                        out.push(',');
                    }
                    let _ = write!(out, "{b}");
                }
                let _ = write!(out, "@) %0 %{})", bytes.len());
                return Ok(());
            }
            if name == ":" && cv.args.len() == 2 {
                if let Ok(Value::Char(first)) = rt.force(&cv.args[0]) {
                    let mut chars = vec![first];
                    let mut cur = cv.args[1].clone();
                    let mut is_str = true;
                    loop {
                        match rt.force(&cur) {
                            Ok(Value::Con(c)) if unqualify(c.name) == "[]" && c.args.is_empty() => break,
                            Ok(Value::Con(c)) if unqualify(c.name) == ":" && c.args.len() == 2 => {
                                if let Ok(Value::Char(ch)) = rt.force(&c.args[0]) {
                                    chars.push(ch);
                                    cur = c.args[1].clone();
                                } else {
                                    is_str = false;
                                    break;
                                }
                            }
                            _ => {
                                is_str = false;
                                break;
                            }
                        }
                    }
                    if is_str {
                        out.push('"');
                        for (idx, ch) in chars.iter().enumerate() {
                            if idx > 0 {
                                out.push(',');
                            }
                            let _ = write!(out, "{ch}");
                        }
                        out.push('"');
                        return Ok(());
                    }
                }
            }
            out.push('(');
            out.push_str(if name == ":" { "(:)" } else { name });
            for arg in &cv.args {
                out.push(' ');
                serialize_cell(rt, arg, out)?;
            }
            out.push(')');
            Ok(())
        }
        _ => Err(()),
    }
}

fn cell_usize(rt: &Runtime, cell: &crate::interp::Cell) -> Result<usize, ()> {
    match rt.force(cell).map_err(|_| ())? {
        Value::Int(i) => usize::try_from(i).map_err(|_| ()),
        Value::Integer(n) => n.to_decimal().parse().map_err(|_| ()),
        Value::Con(cv) if cv.args.len() == 1 => cell_usize(rt, &cv.args[0]),
        _ => Err(()),
    }
}

/// The error of a splice run that exceeded the interpreter's allocation budget: the caller runs
/// the splices natively (`native_splice_main`).
pub const SPLICE_BUDGET: &str = "%splice-budget";

/// The panic hook leaves out the budget's panics (they are caught), keeping the others'.
fn silence_budget_panics() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| {
        let default = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            if !info.payload().is::<crate::interp::BudgetExceeded>() {
                default(info);
            }
        }));
    });
}

/// Forces the binding that sets the reify table of values (`reify_values_module`), if any.
fn run_pre(rt: &Runtime, pre: Option<&str>, loc: Loc) -> Result<(), String> {
    if let Some(p) = pre {
        let cell = rt.global(p).ok_or_else(|| format!("internal: {p} was not compiled"))?;
        Conv { rt, loc }.force(&cell)?;
    }
    Ok(())
}

/// The C code a program of the given bindings links with (the packages' C sources, its capi
/// wrappers, the C libraries), for the C functions the splices call.
pub type CCode<'a> = dyn Fn(&[crate::core::TopBind]) -> Result<Vec<(std::path::PathBuf, Vec<String>)>, String> + 'a;

/// Runs `f` with an interpreter of the bindings that `roots` reach, on a thread of its own with a
/// large stack, as the interpreter needs. The C code of those bindings (`c_code`) is loaded into
/// the process when they first call a C function it lacks.
fn with_runtime<T: Send + 'static>(
    binds: &[crate::core::TopBind],
    roots: Vec<String>,
    c_code: &CCode,
    f: impl FnOnce(&Runtime) -> Result<T, String> + Send + 'static,
) -> Result<T, String> {
    // Only what the splices reach is compiled for the interpreter, with the bindings the runtime
    // itself looks up.
    let mut all: Vec<&str> = roots.iter().map(String::as_str).collect();
    all.extend_from_slice(crate::native::RTS_GLOBALS);
    all.extend_from_slice(&["GHC.Internal.Exception.Type.displayException", "GHC.Internal.TopHandler.runMainIO"]);
    let rss = || std::fs::read_to_string("/proc/self/statm").ok().and_then(|s| s.split_whitespace().nth(1)?.parse::<u64>().ok()).unwrap_or(0) * 4096 / (1 << 20);
    let progress = std::env::var_os("HSC_PROGRESS").is_some();
    if progress {
        eprintln!("  splice runtime: rss {} MB before", rss());
    }
    let mut binds = crate::native::reachable_cloned(binds, &all);
    if progress {
        eprintln!("  splice runtime: {} bindings reachable, rss {} MB", binds.len(), rss());
    }
    // Without them (their capi wrappers could not be written) the splices run as before: a call
    // of a C function the process lacks fails.
    let c_sources = match c_code(&binds) {
        Ok(c) => Some(c),
        Err(e) => {
            if progress {
                eprintln!("  splice runtime: no C code: {e}");
            }
            None
        }
    };
    // The program's own optimisations (literal patterns compare directly, known methods are
    // called directly): without them the interpreter's code for the large tables is very slow
    // to build.
    crate::core::opt::inline_prim_wrappers(&mut binds);
    crate::core::opt::specialise_literals(&mut binds);
    crate::core::opt::resolve_known_methods(&mut binds);
    crate::core::simplify::simplify(&mut binds);
    let handle = std::thread::Builder::new()
        .stack_size(4 << 30)
        .spawn(move || -> Result<T, String> {
            crate::interp::conc::set_stack_base();
            crate::interp::set_pending_c_code(c_sources);
            // The interpreter's reference counts leak cycles: a splice allocating more than this
            // many cells is run natively instead (`SPLICE_BUDGET`).
            let budget = std::env::var("HSC_SPLICE_BUDGET").ok().and_then(|v| v.parse().ok()).unwrap_or(4_000_000);
            crate::interp::track_cells(budget);
            silence_budget_panics();
            let t0 = std::time::Instant::now();
            let n = binds.len();
            let mut t1 = t0.elapsed();
            let run = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let rt = Runtime::new(binds, "hsc-splice".into());
                t1 = t0.elapsed();
                crate::interp::conc::set_runtime(&rt);
                let r = f(&rt);
                rt.break_cycles();
                r
            }));
            crate::interp::conc::clear_runtime();
            crate::interp::free_tracked();
            crate::interp::set_pending_c_code(None);
            if std::env::var_os("HSC_TIME_SPLICES").is_some() {
                eprintln!("splice runtime of {n} bindings built in {t1:?}, splices ran in {:?}", t0.elapsed() - t1);
            }
            match run {
                Ok(r) => r,
                Err(p) if p.is::<crate::interp::BudgetExceeded>() => Err(SPLICE_BUDGET.into()),
                Err(p) => std::panic::resume_unwind(p),
            }
        })
        .map_err(|e| format!("cannot start the splice thread: {e}"))?;
    let r = handle.join().map_err(|_| "a Template Haskell splice crashed".to_string())?;
    // The splice thread's malloc arena keeps what the runtime freed; it goes back to the system.
    extern "C" {
        fn malloc_trim(pad: usize) -> i32;
    }
    // SAFETY: malloc_trim only releases free memory of the allocator's arenas.
    unsafe {
        malloc_trim(0);
    }
    if progress {
        eprintln!("  splice runtime: rss {} MB after", rss());
    }
    r
}

/// The conversion of Template Haskell syntax values to source syntax.
struct Conv<'a> {
    rt: &'a Runtime,
    loc: Loc,
}

type CR<T> = Result<T, String>;

impl Conv<'_> {
    fn force(&self, c: &crate::interp::Cell) -> CR<Value> {
        self.rt.force(c).map_err(|e| {
            let text = match &e {
                crate::interp::RtError::Thrown(v) => crate::interp::uncaught_text(self.rt, v).unwrap_or_else(|| rt_error_text(&e)),
                _ => rt_error_text(&e),
            };
            format!("Exception when trying to run compile-time code:\n  {text}")
        })
    }

    /// A constructor value: its constructor's name (unqualified) and its fields.
    fn con(&self, c: &crate::interp::Cell) -> CR<(String, Vec<crate::interp::Cell>)> {
        match self.force(c)? {
            Value::Con(cv) => Ok((unqualify(cv.name).to_string(), cv.args.clone())),
            _ => Err("internal: a Template Haskell value is not a constructor".into()),
        }
    }

    fn list(&self, c: &crate::interp::Cell) -> CR<Vec<crate::interp::Cell>> {
        let mut out = Vec::new();
        let mut cur = c.clone();
        loop {
            let (name, args) = self.con(&cur)?;
            match name.as_str() {
                ":" => {
                    out.push(args[0].clone());
                    cur = args[1].clone();
                }
                "[]" => return Ok(out),
                // A NonEmpty (`ProjectionE`), `a :| as`.
                ":|" => {
                    out.push(args[0].clone());
                    cur = args[1].clone();
                }
                other => return Err(format!("internal: expected a list, found {other}")),
            }
        }
    }

    fn string(&self, c: &crate::interp::Cell) -> CR<String> {
        let mut s = String::new();
        for ch in self.list(c)? {
            match self.force(&ch)? {
                Value::Char(u) => s.push(crate::syntax::lexer::char_of_code(u).unwrap_or('\u{fffd}')),
                _ => return Err("internal: expected a character".into()),
            }
        }
        Ok(s)
    }

    fn integer(&self, c: &crate::interp::Cell) -> CR<String> {
        match self.force(c)? {
            Value::Int(i) => Ok(i.to_string()),
            Value::Integer(b) => Ok(b.to_decimal()),
            // `IS i`/`IP BigNat#`/`IN BigNat#` boxes of the real bignum.
            Value::Con(cv) => {
                let neg = cv.name == "GHC.Num.Integer.IN" || cv.name == "IN";
                match cv.args.first() {
                    Some(a) => match self.force(a)? {
                        Value::Bytes(b) => Ok(crate::interp::prims::bignat_value(&b.data.borrow(), neg).to_decimal()),
                        _ => self.integer(a),
                    },
                    None => Err("internal: expected an Integer".into()),
                }
            }
            _ => Err("internal: expected an Integer".into()),
        }
    }

    fn maybe(&self, c: &crate::interp::Cell) -> CR<Option<crate::interp::Cell>> {
        let (name, args) = self.con(c)?;
        Ok(if name == "Just" { Some(args[0].clone()) } else { None })
    }

    // ----- names -----

    /// A Template Haskell `Name`, as a source name. A name bound by `newName` gets its unique
    /// number; a global name (`NameG`) names its module directly.
    fn name(&self, c: &crate::interp::Cell) -> CR<QName> {
        let (_, args) = self.con(c)?;
        let occ = self.string(&args[0])?;
        let (flavour, fargs) = self.con(&args[1])?;
        Ok(match flavour.as_str() {
            "NameS" => match occ.rfind('.') {
                // `mkName "M.x"`: qualified as written.
                Some(i) if i > 0 && occ[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < occ.len() => {
                    QName { qual: Some(occ[..i].to_string()), name: occ[i + 1..].to_string() }
                }
                _ => QName::unqual(occ),
            },
            "NameQ" => QName { qual: Some(self.string(&fargs[0])?), name: occ },
            "NameU" | "NameL" => QName::unqual(format!("{occ}%th{}", self.integer(&fargs[0])?)),
            "NameG" => {
                let module = self.string(&fargs[2])?;
                if builtin_syntax(&occ) {
                    QName::unqual(occ)
                } else {
                    QName { qual: Some(format!("%G:{module}")), name: occ }
                }
            }
            other => return Err(format!("internal: unknown name flavour {other}")),
        })
    }

    /// A name bound by a pattern (a local variable).
    fn binder(&self, c: &crate::interp::Cell) -> CR<String> {
        Ok(self.name(c)?.name)
    }

    // ----- expressions -----

    fn exp(&self, c: &crate::interp::Cell) -> CR<Expr> {
        let loc = self.loc;
        let (k, a) = self.con(c)?;
        Ok(match k.as_str() {
            "VarE" => Expr::Var(self.name(&a[0])?, loc),
            "UnboundVarE" => {
                let q = self.name(&a[0])?;
                if crate::rename::is_con_name(&q.name) {
                    Expr::Con(q, loc)
                } else {
                    Expr::Var(q, loc)
                }
            }
            "ConE" => {
                let q = self.name(&a[0])?;
                Expr::Con(q, loc)
            }
            "LitE" => self.lit_exp(&a[0])?,
            "AppE" => app(self.exp(&a[0])?, self.exp(&a[1])?),
            "AppTypeE" => Expr::TyApp(Box::new(self.exp(&a[0])?), self.ty(&a[1])?, loc),
            "InfixE" => {
                let op = self.exp(&a[1])?;
                let l = self.maybe(&a[0])?;
                let r = self.maybe(&a[2])?;
                match (l, r) {
                    (Some(l), Some(r)) => app(app(op, self.exp(&l)?), self.exp(&r)?),
                    (Some(l), None) => match op_name(&op) {
                        Some(q) => Expr::LeftSection(Box::new(self.exp(&l)?), q, loc),
                        None => app(op, self.exp(&l)?),
                    },
                    (None, Some(r)) => match op_name(&op) {
                        Some(q) => Expr::RightSection(q, Box::new(self.exp(&r)?), loc),
                        None => {
                            let x = "th%sec".to_string();
                            let body = app(app(op, Expr::Var(QName::unqual(x.clone()), loc)), self.exp(&r)?);
                            Expr::Lam(vec![Pat::Var(x, loc)], Box::new(body), loc)
                        }
                    },
                    (None, None) => op,
                }
            }
            "UInfixE" => {
                let mut items = Vec::new();
                self.uinfix(c, &mut items)?;
                Expr::OpChain(items, loc)
            }
            "ParensE" => self.exp(&a[0])?,
            "LamE" => {
                let ps = self.list(&a[0])?.iter().map(|p| self.pat(p)).collect::<CR<Vec<_>>>()?;
                Expr::Lam(ps, Box::new(self.exp(&a[1])?), loc)
            }
            "LamCaseE" => Expr::LamCase(self.list(&a[0])?.iter().map(|m| self.alt(m)).collect::<CR<_>>()?, loc),
            "TupE" => {
                let mut xs = Vec::new();
                for x in self.list(&a[0])? {
                    xs.push(match self.maybe(&x)? {
                        Some(e) => Some(self.exp(&e)?),
                        None => None,
                    });
                }
                if xs.len() == 1 {
                    if let Some(Some(e)) = xs.pop() {
                        return Ok(e);
                    }
                    return Err("a one-element tuple section".into());
                }
                Expr::Tuple(xs, loc)
            }
            "CondE" => Expr::If(Box::new(self.exp(&a[0])?), Box::new(self.exp(&a[1])?), Box::new(self.exp(&a[2])?), loc),
            "MultiIfE" => {
                let mut alts = Vec::new();
                for g in self.list(&a[0])? {
                    let (_, ga) = self.con(&g)?;
                    alts.push((self.guard(&ga[0])?, self.exp(&ga[1])?));
                }
                Expr::MultiIf(alts, loc)
            }
            "LetE" => Expr::Let(self.decs(&a[0])?, Box::new(self.exp(&a[1])?), loc),
            "CaseE" => Expr::Case(
                Box::new(self.exp(&a[0])?),
                self.list(&a[1])?.iter().map(|m| self.alt(m)).collect::<CR<_>>()?,
                loc,
            ),
            "DoE" => match self.maybe(&a[0])? {
                Some(m) => Expr::QDo(self.string(&m)?, self.stmts(&a[1])?, loc),
                None => Expr::Do(self.stmts(&a[1])?, loc),
            },
            "CompE" => {
                let mut ss = self.stmts(&a[0])?;
                let body = match ss.pop() {
                    Some(Stmt::Expr { expr, .. }) => expr,
                    _ => return Err("a comprehension must end in an expression".into()),
                };
                Expr::ListComp(Box::new(body), vec![ss], loc)
            }
            "ArithSeqE" => {
                let (rk, ra) = self.con(&a[0])?;
                let e = |i: usize| -> CR<Box<Expr>> { Ok(Box::new(self.exp(&ra[i])?)) };
                match rk.as_str() {
                    "FromR" => Expr::ArithSeq { from: e(0)?, then: None, to: None, loc },
                    "FromThenR" => Expr::ArithSeq { from: e(0)?, then: Some(e(1)?), to: None, loc },
                    "FromToR" => Expr::ArithSeq { from: e(0)?, then: None, to: Some(e(1)?), loc },
                    _ => Expr::ArithSeq { from: e(0)?, then: Some(e(1)?), to: Some(e(2)?), loc },
                }
            }
            "ListE" => {
                let raw = self.list(&a[0])?;
                // Match GHC's `GHC.ThToHs`: a non-empty `ListE` of character literals (as produced
                // by `Lift [Char]` when `TH:liftString` does not fire) becomes a string literal
                // so `OverloadedStrings` applies in the splicing module.
                if !raw.is_empty() {
                    let mut chars = String::with_capacity(raw.len());
                    let mut all_chars = true;
                    for x in &raw {
                        let (ek, ea) = self.con(x)?;
                        if ek == "LitE" && !ea.is_empty() {
                            let (lk, la) = self.con(&ea[0])?;
                            if lk == "CharL" && !la.is_empty() {
                                if let Value::Char(u) = self.force(&la[0])? {
                                    chars.push(crate::syntax::lexer::char_of_code(u).unwrap_or('\u{fffd}'));
                                    continue;
                                }
                            }
                        }
                        all_chars = false;
                        break;
                    }
                    if all_chars {
                        return Ok(Expr::Lit(Lit::Str(chars), loc));
                    }
                }
                Expr::List(raw.iter().map(|x| self.exp(x)).collect::<CR<_>>()?, loc)
            }
            "SigE" => Expr::Sig(Box::new(self.exp(&a[0])?), self.ty(&a[1])?, loc),
            "RecConE" => Expr::RecCon { con: self.name(&a[0])?, fields: self.field_exps(&a[1])?, dotdot: false, loc },
            "RecUpdE" => Expr::RecUpd(Box::new(self.exp(&a[0])?), self.field_exps(&a[1])?, loc),
            "ImplicitParamVarE" => Expr::IPVar(self.string(&a[0])?, loc),
            "GetFieldE" => {
                let target = self.exp(&a[0])?;
                let field = self.string(&a[1])?;
                let get_field = Expr::TyApp(
                    Box::new(Expr::Var(QName { qual: Some("%G:GHC.Internal.Records".into()), name: "getField".into() }, loc)),
                    Type::Lit(Lit::Str(field), loc),
                    loc,
                );
                Expr::App(Box::new(get_field), Box::new(target))
            }
            "ProjectionE" => {
                let fields: Vec<String> = self
                    .list(&a[0])?
                    .iter()
                    .map(|f| self.string(f))
                    .collect::<CR<_>>()?;
                let mk_gf = |field: String| {
                    Expr::TyApp(
                        Box::new(Expr::Var(QName { qual: Some("%G:GHC.Internal.Records".into()), name: "getField".into() }, loc)),
                        Type::Lit(Lit::Str(field), loc),
                        loc,
                    )
                };
                if fields.len() == 1 {
                    mk_gf(fields.into_iter().next().unwrap())
                } else {
                    let param = "ord%x".to_string();
                    let mut body = Expr::Var(QName::unqual(param.clone()), loc);
                    for f in fields {
                        body = Expr::App(Box::new(mk_gf(f)), Box::new(body));
                    }
                    Expr::Lam(vec![Pat::Var(param, loc)], Box::new(body), loc)
                }
            }
            "LabelE" => {
                let label = self.string(&a[0])?;
                Expr::TyApp(
                    Box::new(Expr::Var(
                        QName { qual: Some("%G:GHC.Internal.OverloadedLabels".into()), name: "fromLabel".into() },
                        loc,
                    )),
                    Type::Lit(Lit::Str(label), loc),
                    loc,
                )
            }
            other => return Err(format!("Template Haskell expression {other} is not supported yet")),
        })
    }

    fn uinfix(&self, c: &crate::interp::Cell, out: &mut Vec<OpItem>) -> CR<()> {
        let (k, a) = self.con(c)?;
        if k != "UInfixE" {
            out.push(OpItem::Operand(self.exp(c)?));
            return Ok(());
        }
        self.uinfix(&a[0], out)?;
        let op = self.exp(&a[1])?;
        match op_name(&op) {
            Some(q) => out.push(OpItem::Op(q, self.loc)),
            None => return Err("an infix operator must be a name".into()),
        }
        self.uinfix(&a[2], out)
    }

    fn field_exps(&self, c: &crate::interp::Cell) -> CR<Vec<(QName, Option<Expr>)>> {
        let mut out = Vec::new();
        for f in self.list(c)? {
            let (_, fa) = self.con(&f)?;
            out.push((self.name(&fa[0])?, Some(self.exp(&fa[1])?)));
        }
        Ok(out)
    }

    fn lit_exp(&self, c: &crate::interp::Cell) -> CR<Expr> {
        let loc = self.loc;
        let (k, a) = self.con(c)?;
        let lit = |l: Lit| Expr::Lit(l, loc);
        Ok(match k.as_str() {
            "IntegerL" => {
                let n = self.integer(&a[0])?;
                match n.strip_prefix('-') {
                    Some(abs) => app(Expr::Var(QName { qual: Some("%Base".into()), name: "negate".into() }, loc), lit(Lit::Int(abs.into()))),
                    None => lit(Lit::Int(n)),
                }
            }
            "RationalL" => {
                let (n, d) = self.ratio(&a[0])?;
                let ratio = app(
                    app(th_var("GHC.Internal.Real", "%", loc), lit_int(&n, loc)),
                    lit_int(&d, loc),
                );
                app(Expr::Var(QName { qual: Some("%Base".into()), name: "fromRational".into() }, loc), ratio)
            }
            _ => lit(self.lit(c)?),
        })
    }

    fn ratio(&self, c: &crate::interp::Cell) -> CR<(String, String)> {
        let (_, a) = self.con(c)?;
        Ok((self.integer(&a[0])?, self.integer(&a[1])?))
    }

    /// A literal of a pattern or of a primitive type.
    fn lit(&self, c: &crate::interp::Cell) -> CR<Lit> {
        let (k, a) = self.con(c)?;
        let ratio_text = |(n, d): (String, String)| -> String {
            let v = n.parse::<f64>().unwrap_or(0.0) / d.parse::<f64>().unwrap_or(1.0);
            format!("{v:?}")
        };
        Ok(match k.as_str() {
            "CharL" => match self.force(&a[0])? {
                Value::Char(u) => Lit::Char(crate::syntax::lexer::char_of_code(u).unwrap_or('\u{fffd}')),
                _ => return Err("internal: expected a character".into()),
            },
            "StringL" => Lit::Str(self.string(&a[0])?),
            "IntegerL" => Lit::Int(self.integer(&a[0])?),
            "RationalL" => Lit::Frac(ratio_text(self.ratio(&a[0])?)),
            "IntPrimL" => Lit::Prim(PrimLit::Int(self.integer(&a[0])?)),
            "WordPrimL" => Lit::Prim(PrimLit::Word(self.integer(&a[0])?)),
            "FloatPrimL" => Lit::Prim(PrimLit::Float(ratio_text(self.ratio(&a[0])?))),
            "DoublePrimL" => Lit::Prim(PrimLit::Double(ratio_text(self.ratio(&a[0])?))),
            "CharPrimL" => match self.force(&a[0])? {
                Value::Char(u) => Lit::Prim(PrimLit::Char(crate::syntax::lexer::char_of_code(u).unwrap_or('\u{fffd}'))),
                _ => return Err("internal: expected a character".into()),
            },
            "StringPrimL" => {
                let mut s = String::new();
                for b in self.list(&a[0])? {
                    let n: u32 = self.integer(&b)?.parse().unwrap_or(0);
                    s.push(char::from_u32(n & 0xff).unwrap_or('\0'));
                }
                Lit::Prim(PrimLit::Str(s))
            }
            // `Bytes ptr offset size`: the bytes, as a primitive string (an `Addr#` literal).
            "BytesPrimL" => {
                let (_, ba) = self.con(&a[0])?;
                let off: usize = self.integer(&ba[1])?.parse().unwrap_or(0);
                let size: usize = self.integer(&ba[2])?.parse().unwrap_or(0);
                let (_, fa) = self.con(&ba[0])?;
                let bytes: Vec<u8> = match self.force(&fa[0])? {
                    Value::Addr(buf, base) => {
                        let buf = buf.borrow();
                        let start = (base + off).min(buf.len());
                        buf[start..(start + size).min(buf.len())].to_vec()
                    }
                    Value::Bytes(buf) => {
                        let buf = buf.data.borrow();
                        let start = off.min(buf.len());
                        buf[start..(start + size).min(buf.len())].to_vec()
                    }
                    _ => return Err("internal: the bytes of a BytesPrimL are not an address".into()),
                };
                Lit::Prim(PrimLit::Str(bytes.iter().map(|&b| char::from(b)).collect()))
            }
            other => return Err(format!("Template Haskell literal {other} is not supported yet")),
        })
    }

    fn alt(&self, c: &crate::interp::Cell) -> CR<Alt> {
        let (_, a) = self.con(c)?;
        Ok(Alt { pat: self.pat(&a[0])?, rhs: self.rhs(&a[1], &a[2])?, loc: self.loc })
    }

    fn rhs(&self, body: &crate::interp::Cell, decs: &crate::interp::Cell) -> CR<Rhs> {
        let (k, a) = self.con(body)?;
        let body = match k.as_str() {
            "NormalB" => Body::Plain(self.exp(&a[0])?),
            _ => {
                let mut alts = Vec::new();
                for g in self.list(&a[0])? {
                    let (_, ga) = self.con(&g)?;
                    alts.push((self.guard(&ga[0])?, self.exp(&ga[1])?));
                }
                Body::Guarded(alts)
            }
        };
        Ok(Rhs { body, wheres: self.decs(decs)? })
    }

    fn guard(&self, c: &crate::interp::Cell) -> CR<Vec<Stmt>> {
        let (k, a) = self.con(c)?;
        Ok(match k.as_str() {
            "NormalG" => vec![Stmt::Expr { expr: self.exp(&a[0])?, loc: self.loc }],
            _ => self.stmts(&a[0])?,
        })
    }

    fn stmts(&self, c: &crate::interp::Cell) -> CR<Vec<Stmt>> {
        let loc = self.loc;
        let mut out = Vec::new();
        for s in self.list(c)? {
            let (k, a) = self.con(&s)?;
            out.push(match k.as_str() {
                "BindS" => Stmt::Bind { pat: self.pat(&a[0])?, expr: self.exp(&a[1])?, loc },
                "LetS" => Stmt::Let { decls: self.decs(&a[0])?, loc },
                "NoBindS" => Stmt::Expr { expr: self.exp(&a[0])?, loc },
                other => return Err(format!("Template Haskell statement {other} is not supported yet")),
            });
        }
        Ok(out)
    }

    // ----- declarations (of `let` and `where`) -----

    fn decs(&self, c: &crate::interp::Cell) -> CR<Vec<Decl>> {
        let ds = self.list(c)?;
        self.decs_of(&ds)
    }

    /// Value/class/instance/local declarations (`FunD`, `ValD`, `SigD`, `DefaultSigD`, `InfixD`,
    /// associated families, `ImplicitParamBindD`).
    fn decs_of(&self, ds: &[crate::interp::Cell]) -> CR<Vec<Decl>> {
        let loc = self.loc;
        let mut out = Vec::new();
        for d in ds {
            let (k, a) = self.con(&d)?;
            match k.as_str() {
                "FunD" => {
                    let name = self.binder(&a[0])?;
                    let mut clauses = Vec::new();
                    for cl in self.list(&a[1])? {
                        let (_, ca) = self.con(&cl)?;
                        let pats = self.list(&ca[0])?.iter().map(|p| self.pat(p)).collect::<CR<_>>()?;
                        clauses.push(Clause { pats, rhs: self.rhs(&ca[1], &ca[2])?, loc, end: loc });
                    }
                    out.push(Decl::Fun { name, clauses, loc });
                }
                "ValD" => {
                    let pat = self.pat(&a[0])?;
                    let rhs = self.rhs(&a[1], &a[2])?;
                    match pat {
                        Pat::Var(name, _) => out.push(Decl::Fun { name, clauses: vec![Clause { pats: Vec::new(), rhs, loc, end: loc }], loc }),
                        pat => out.push(Decl::PatBind { pat, rhs, loc }),
                    }
                }
                "SigD" => out.push(Decl::Sig { names: vec![self.binder(&a[0])?], ty: self.ty(&a[1])?, loc }),
                "DefaultSigD" => out.push(Decl::DefaultSig { names: vec![self.binder(&a[0])?], ty: self.ty(&a[1])?, loc }),
                "InfixD" => {
                    let (_, fa) = self.con(&a[0])?;
                    let prec: u8 = self.integer(&fa[0])?.parse().unwrap_or(9);
                    let assoc = match self.con(&fa[1])?.0.as_str() {
                        "InfixL" => Assoc::Left,
                        "InfixR" => Assoc::Right,
                        _ => Assoc::None,
                    };
                    out.push(Decl::Fixity { assoc, prec, ops: vec![self.binder(&a[2])?], loc });
                }
                "TySynInstD" => {
                    let (name, equation) = self.ty_syn_eqn(&a[0])?;
                    out.push(Decl::TypeInstance { name, equation, loc });
                }
                "OpenTypeFamilyD" => {
                    let (name, params, injective) = self.type_family_head(&a[0])?;
                    out.push(Decl::TypeFamily {
                        name,
                        params,
                        result_kind: None,
                        equations: None,
                        abstract_closed: None,
                        data: false,
                        injective,
                        loc,
                    });
                }
                "DataFamilyD" => {
                    let name = self.binder(&a[0])?;
                    let params = self.tyvar_binds(&a[1], false)?;
                    out.push(Decl::TypeFamily {
                        name,
                        params,
                        result_kind: None,
                        equations: None,
                        abstract_closed: None,
                        data: true,
                        injective: Vec::new(),
                        loc,
                    });
                }
                "DataInstD" | "NewtypeInstD" => {
                    let (data, equation) = self.data_inst(k == "NewtypeInstD", &a)?;
                    out.push(Decl::Many(vec![data, equation]));
                }
                "ImplicitParamBindD" => {
                    out.push(Decl::IPBind { name: self.string(&a[0])?, expr: self.exp(&a[1])?, loc });
                }
                // Pragmas and kind signatures inside instance/where blocks change nothing here.
                "PragmaD" | "KiSigD" => {}
                other => return Err(format!("Template Haskell declaration {other} is not supported here yet")),
            }
        }
        Ok(out)
    }

    fn type_family_head(&self, c: &crate::interp::Cell) -> CR<(String, Vec<TyVarBind>, Vec<String>)> {
        let (_, ha) = self.con(c)?;
        let name = self.binder(&ha[0])?;
        let params = self.tyvar_binds(&ha[1], false)?;
        let injective = match self.maybe(&ha[3])? {
            Some(inj) => {
                let (_, ia) = self.con(&inj)?;
                self.list(&ia[1])?.iter().map(|n| self.binder(n)).collect::<CR<_>>()?
            }
            None => Vec::new(),
        };
        Ok((name, params, injective))
    }

    /// Converts a Template Haskell `TySynEqn (Maybe [TyVarBndr ()]) Type Type` to `(family, equation)`.
    fn ty_syn_eqn(&self, c: &crate::interp::Cell) -> CR<(QName, TypeEquation)> {
        let loc = self.loc;
        let (_, ea) = self.con(c)?;
        let lhs = self.ty(&ea[1])?;
        let rhs = self.ty(&ea[2])?;
        let mut args = Vec::new();
        let mut cur = lhs;
        loop {
            match cur {
                Type::App(f, a) => {
                    args.push(*a);
                    cur = *f;
                }
                Type::Sig(inner, _) => cur = *inner,
                _ => break,
            }
        }
        args.reverse();
        let name = match cur {
            Type::Con(q, _) => q,
            _ => return Err("malformed Template Haskell type family instance head".into()),
        };
        Ok((name, TypeEquation { args, erased_kind_variables: Vec::new(), rhs, loc }))
    }

    // ----- top-level declarations -----

    /// The declarations a declaration splice produced (a `[Dec]`).
    fn top_decs(&self, c: &crate::interp::Cell) -> CR<Vec<Decl>> {
        let loc = self.loc;
        let mut out = Vec::new();
        for d in self.list(c)? {
            let (k, a) = self.con(&d)?;
            match k.as_str() {
                "FunD" | "ValD" | "SigD" | "DefaultSigD" | "InfixD" | "TySynInstD" | "OpenTypeFamilyD" | "DataFamilyD" | "ImplicitParamBindD" => {
                    out.extend(self.decs_of(&[d.clone()])?);
                }
                "DataInstD" | "NewtypeInstD" => {
                    let (data, equation) = self.data_inst(k == "NewtypeInstD", &a)?;
                    out.push(data);
                    out.push(equation);
                }
                "DataD" | "NewtypeD" => {
                    let newtype = k == "NewtypeD";
                    let context = self.cxt(&a[0])?;
                    let name = self.binder(&a[1])?;
                    let tyvars = self.tyvar_binds(&a[2], false)?;
                    let mut cons = Vec::new();
                    if newtype {
                        cons.extend(self.con_decls(&a[4])?);
                    } else {
                        for x in self.list(&a[4])? {
                            cons.extend(self.con_decls(&x)?);
                        }
                    }
                    let deriving = self.deriv_clauses(&a[5])?;
                    out.push(Decl::Data(DataDecl { newtype, type_data: false, context, name, tyvars, kind_sig: None, erased_kind_variables: Vec::new(), cons, deriving, loc }));
                }
                "TySynD" => out.push(Decl::TypeSyn { name: self.binder(&a[0])?, tyvars: self.tyvar_binds(&a[1], false)?, erased_kind_variables: Vec::new(), rhs: self.ty(&a[2])?, loc }),
                "ClassD" => {
                    let context = self.cxt(&a[0])?;
                    let name = self.binder(&a[1])?;
                    let tyvars = self.tyvar_binds(&a[2], false)?;
                    let mut fundeps = Vec::new();
                    for fd in self.list(&a[3])? {
                        let (_, fda) = self.con(&fd)?;
                        let from = self.list(&fda[0])?.iter().map(|n| self.binder(n)).collect::<CR<_>>()?;
                        let to = self.list(&fda[1])?.iter().map(|n| self.binder(n)).collect::<CR<_>>()?;
                        fundeps.push((from, to));
                    }
                    let decls = self.decs(&a[4])?;
                    out.push(Decl::Class(ClassDecl {
                        context,
                        name,
                        tyvars,
                        erased_kind_variables: Vec::new(),
                        fundeps,
                        decls,
                        inlines: Vec::new(),
                        minimal: None,
                        loc,
                    }));
                }
                "InstanceD" => {
                    let overlap = match self.maybe(&a[0])? {
                        Some(o) => Some(self.con(&o)?.0.to_uppercase()),
                        None => None,
                    };
                    // Associated data instances become data types of their own beside the
                    // instance, as the parser does; their family equations stay inside.
                    let mut decls = Vec::new();
                    for d in self.decs(&a[3])? {
                        match d {
                            Decl::Many(ds) => {
                                for inner in ds {
                                    if matches!(inner, Decl::Data(_)) {
                                        out.push(inner);
                                    } else {
                                        decls.push(inner);
                                    }
                                }
                            }
                            other => decls.push(other),
                        }
                    }
                    out.push(Decl::Instance(InstDecl {
                        overlap, binders: Vec::new(), context: self.cxt(&a[1])?, head: self.ty(&a[2])?,
                        unboxed_head: false, decls, inlines: Vec::new(), loc,
                    }));
                }
                "StandaloneDerivD" => {
                    let (strategy, via) = match self.maybe(&a[0])? {
                        Some(s) => self.strategy(&s)?,
                        None => (None, None),
                    };
                    out.push(Decl::Deriving(StandaloneDeriving { strategy, via, context: self.cxt(&a[1])?, head: self.ty(&a[2])?, unboxed_head: false, loc }));
                }
                "ClosedTypeFamilyD" => {
                    let (name, params, injective) = self.type_family_head(&a[0])?;
                    let mut equations = Vec::new();
                    for eq in self.list(&a[1])? {
                        equations.push(self.ty_syn_eqn(&eq)?.1);
                    }
                    out.push(Decl::TypeFamily {
                        name,
                        params,
                        result_kind: None,
                        equations: Some(equations),
                        abstract_closed: None,
                        data: false,
                        injective,
                        loc,
                    });
                }
                "DefaultD" => out.push(Decl::Default { types: self.cxt(&a[0])?, loc }),
                "RoleAnnotD" => {
                    let mut roles = Vec::new();
                    for item in self.list(&a[1])? {
                        let (rcon, _) = self.con(&item)?;
                        roles.push(match rcon.as_str() {
                            "NominalR" => Role::Nominal,
                            "RepresentationalR" => Role::Representational,
                            "PhantomR" => Role::Phantom,
                            _ => Role::Infer,
                        });
                    }
                    out.push(Decl::RoleAnnotation {
                        name: self.name(&a[0])?,
                        roles,
                        loc,
                    });
                }
                "ForeignD" => {
                    let (fk, fa) = self.con(&a[0])?;
                    match fk.as_str() {
                        "ImportF" => {
                            let (cc, _) = self.con(&fa[0])?;
                            let (prim, capi) = match cc.as_str() {
                                "CCall" | "StdCall" | "JavaScript" => (false, false),
                                "CApi" => (false, true),
                                "Prim" => (true, false),
                                other => return Err(format!("Template Haskell foreign calling convention {other} is not supported yet")),
                            };
                            let (safety, _) = self.con(&fa[1])?;
                            let (unsafe_call, interruptible) = match safety.as_str() {
                                "Unsafe" => (true, false),
                                "Safe" => (false, false),
                                "Interruptible" => (false, true),
                                other => return Err(format!("Template Haskell foreign safety {other} is not supported yet")),
                            };
                            let raw_entity = self.string(&fa[2])?;
                            let name = self.binder(&fa[3])?;
                            let ty = self.ty(&fa[4])?;
                            let entity = if raw_entity.trim().is_empty() { None } else { Some(raw_entity) };
                            let entity = if capi { Some(format!("%capi {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
                            let entity = if unsafe_call && !prim { Some(format!("%unsafe {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
                            let entity = if interruptible && !prim { Some(format!("%interruptible {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
                            out.push(Decl::Foreign { import: true, prim, entity, name, ty, loc });
                        }
                        "ExportF" => {
                            let (cc, _) = self.con(&fa[0])?;
                            let prim = match cc.as_str() {
                                "CCall" | "StdCall" | "CApi" | "JavaScript" => false,
                                "Prim" => true,
                                other => return Err(format!("Template Haskell foreign calling convention {other} is not supported yet")),
                            };
                            let raw_entity = self.string(&fa[1])?;
                            let entity = if raw_entity.trim().is_empty() { None } else { Some(raw_entity) };
                            let q = self.name(&fa[2])?;
                            let name = match q.qual {
                                Some(m) => format!("{m}.{}", q.name),
                                None => q.name,
                            };
                            let ty = self.ty(&fa[3])?;
                            out.push(Decl::Foreign { import: false, prim, entity, name, ty, loc });
                        }
                        other => return Err(format!("Template Haskell foreign declaration {other} is not supported yet")),
                    }
                }
                // Pragmas and kind signatures change nothing here.
                "PragmaD" | "KiSigD" => {}
                other => return Err(format!("Template Haskell declaration {other} is not supported yet")),
            }
        }
        Ok(out)
    }

    /// Converts `DataInstD`/`NewtypeInstD cxt bndrs head kind cons derivs` the way the parser
    /// reads `data instance`: a data type of its own over the variables of the instance head,
    /// plus the family equation `F t1 .. tn = R vs`.
    fn data_inst(&self, newtype: bool, a: &[crate::interp::Cell]) -> CR<(Decl, Decl)> {
        let loc = self.loc;
        let context = self.cxt(&a[0])?;
        let head = self.ty(&a[2])?;
        let mut args = Vec::new();
        let mut cur = head;
        loop {
            match cur {
                Type::App(f, x) => {
                    args.push(*x);
                    cur = *f;
                }
                Type::Sig(inner, _) => cur = *inner,
                _ => break,
            }
        }
        args.reverse();
        let family = match cur {
            Type::Con(q, _) => q,
            _ => return Err("malformed Template Haskell data instance head".into()),
        };
        let mut cons = Vec::new();
        if newtype {
            cons.extend(self.con_decls(&a[4])?);
        } else {
            for x in self.list(&a[4])? {
                cons.extend(self.con_decls(&x)?);
            }
        }
        let deriving = self.deriv_clauses(&a[5])?;
        let mut vars = Vec::new();
        for arg in &args {
            crate::syntax::parser::type_vars_of(arg, &mut vars);
        }
        // The instance heads of a module are apart, so a hash of the head tells instances made
        // at one place apart (the same in a replay).
        let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
        for b in format!("{family:?}{args:?}").bytes() {
            hash = (hash ^ b as u64).wrapping_mul(0x100_0000_01b3);
        }
        let name = format!("R:{}{}_{}_{hash:x}", family.name, loc.line, loc.col);
        let mut tyvars: Vec<TyVarBind> = vars.iter().map(|v| TyVarBind { name: v.clone(), kind: None, inferred: false }).collect();
        // Each arrow of a result kind gives the representation type one more parameter, as in
        // the parser's `data_body`.
        let kind_sig = match self.maybe(&a[3])? {
            Some(k) => Some(self.ty(&k)?),
            None => None,
        };
        if let Some(kind) = &kind_sig {
            let mut rest = kind;
            loop {
                match rest {
                    Type::Forall { binders, body, visible: true, .. } => {
                        for b in binders {
                            tyvars.push(TyVarBind {
                                name: format!("k%{}", tyvars.len()),
                                kind: b.kind.clone(),
                                inferred: false,
                            });
                        }
                        rest = body;
                    }
                    Type::Forall { body, visible: false, .. } => {
                        rest = body;
                    }
                    Type::Fun(arg, result) | Type::MultFun(_, arg, result) => {
                        tyvars.push(TyVarBind {
                            name: format!("k%{}", tyvars.len()),
                            kind: Some((**arg).clone()),
                            inferred: false,
                        });
                        rest = result;
                    }
                    _ => break,
                }
            }
        }
        let rhs = vars.iter().fold(Type::Con(QName::unqual(name.clone()), loc), |acc, v| {
            Type::App(Box::new(acc), Box::new(Type::Var(v.clone(), loc)))
        });
        let data = Decl::Data(DataDecl { newtype, type_data: false, context, name, tyvars, kind_sig, erased_kind_variables: Vec::new(), cons, deriving, loc });
        Ok((data, Decl::TypeInstance { name: family, equation: TypeEquation { args, erased_kind_variables: Vec::new(), rhs, loc }, loc }))
    }

    fn cxt(&self, c: &crate::interp::Cell) -> CR<Vec<Type>> {
        self.list(c)?.iter().map(|t| self.ty(t)).collect()
    }

    fn tyvar_binds(&self, c: &crate::interp::Cell, with_specificity: bool) -> CR<Vec<TyVarBind>> {
        let mut out = Vec::new();
        for b in self.list(c)? {
            let (bk, ba) = self.con(&b)?;
            let name = self.binder(&ba[0])?;
            let kind = if bk == "KindedTV" { Some(self.ty(&ba[2])?) } else { None };
            let inferred = with_specificity && self.con(&ba[1])?.0 == "InferredSpec";
            out.push(TyVarBind { name, kind, inferred });
        }
        Ok(out)
    }

    fn field(&self, c: &crate::interp::Cell) -> CR<Field> {
        // A `BangType`: `(Bang unpackedness strictness, type)`.
        let (_, pa) = self.con(c)?;
        let (_, bang) = self.con(&pa[0])?;
        let strict = self.con(&bang[1])?.0 == "SourceStrict";
        Ok(Field { ty: self.ty(&pa[1])?, strict, mult: None })
    }

    fn rec_fields(&self, c: &crate::interp::Cell) -> CR<Vec<(Vec<String>, Field)>> {
        let mut groups = Vec::new();
        for f in self.list(c)? {
            // `(name, bang, type)`.
            let (_, fa) = self.con(&f)?;
            let (_, bang) = self.con(&fa[1])?;
            let strict = self.con(&bang[1])?.0 == "SourceStrict";
            groups.push((vec![self.binder(&fa[0])?], Field { ty: self.ty(&fa[2])?, strict, mult: None }));
        }
        Ok(groups)
    }

    fn con_decls(&self, c: &crate::interp::Cell) -> CR<Vec<ConDecl>> {
        let loc = self.loc;
        let (k, a) = self.con(c)?;
        let plain = |name: String, fields: ConFields, infix: bool, gadt_result: Option<Type>| ConDecl {
            name,
            exist: Vec::new(),
            context: Vec::new(),
            fields,
            gadt_result,
            gadt_forall: false,
            infix,
            loc,
        };
        Ok(match k.as_str() {
            "NormalC" => vec![plain(self.binder(&a[0])?, ConFields::Positional(self.list(&a[1])?.iter().map(|f| self.field(f)).collect::<CR<_>>()?), false, None)],
            "RecC" => vec![plain(self.binder(&a[0])?, ConFields::Record(self.rec_fields(&a[1])?), false, None)],
            "InfixC" => vec![plain(self.binder(&a[1])?, ConFields::Positional(vec![self.field(&a[0])?, self.field(&a[2])?]), true, None)],
            "GadtC" => {
                let fields = ConFields::Positional(self.list(&a[1])?.iter().map(|f| self.field(f)).collect::<CR<_>>()?);
                let res = self.ty(&a[2])?;
                let mut out = Vec::new();
                for n in self.list(&a[0])? {
                    out.push(plain(self.binder(&n)?, fields.clone(), false, Some(res.clone())));
                }
                out
            }
            "RecGadtC" => {
                let fields = ConFields::Record(self.rec_fields(&a[1])?);
                let res = self.ty(&a[2])?;
                let mut out = Vec::new();
                for n in self.list(&a[0])? {
                    out.push(plain(self.binder(&n)?, fields.clone(), false, Some(res.clone())));
                }
                out
            }
            "ForallC" => {
                let exist = self.tyvar_binds(&a[0], true)?;
                let context = self.cxt(&a[1])?;
                let mut inner = self.con_decls(&a[2])?;
                for cd in &mut inner {
                    cd.exist = exist.clone();
                    cd.gadt_forall = cd.gadt_result.is_some();
                    cd.context = context.clone();
                }
                inner
            }
            other => return Err(format!("Template Haskell constructor {other} is not supported yet")),
        })
    }

    fn strategy(&self, c: &crate::interp::Cell) -> CR<(Option<Strategy>, Option<Type>)> {
        let (k, a) = self.con(c)?;
        Ok(match k.as_str() {
            "StockStrategy" => (Some(Strategy::Stock), None),
            "NewtypeStrategy" => (Some(Strategy::Newtype), None),
            "AnyclassStrategy" => (Some(Strategy::Anyclass), None),
            "ViaStrategy" => (None, Some(self.ty(&a[0])?)),
            _ => (None, None),
        })
    }

    fn deriv_clauses(&self, c: &crate::interp::Cell) -> CR<Vec<Deriving>> {
        let mut out = Vec::new();
        for d in self.list(c)? {
            let (_, da) = self.con(&d)?;
            let (strategy, via) = match self.maybe(&da[0])? {
                Some(s) => self.strategy(&s)?,
                None => (None, None),
            };
            out.push(Deriving { loc: self.loc, strategy, classes: self.cxt(&da[1])?, via });
        }
        Ok(out)
    }

    // ----- patterns -----

    fn uinfix_pat(&self, c: &crate::interp::Cell, out: &mut Vec<PatOpItem>) -> CR<()> {
        let (k, a) = self.con(c)?;
        if k != "UInfixP" {
            out.push(PatOpItem::Operand(self.pat(c)?));
            return Ok(());
        }
        self.uinfix_pat(&a[0], out)?;
        out.push(PatOpItem::Op(self.name(&a[1])?, self.loc));
        self.uinfix_pat(&a[2], out)
    }

    fn pat(&self, c: &crate::interp::Cell) -> CR<Pat> {
        let loc = self.loc;
        let (k, a) = self.con(c)?;
        Ok(match k.as_str() {
            "LitP" => {
                let l = self.lit(&a[0])?;
                match &l {
                    Lit::Int(n) if n.starts_with('-') => Pat::NegLit(Lit::Int(n[1..].to_string()), loc),
                    _ => Pat::Lit(l, loc),
                }
            }
            "VarP" => Pat::Var(self.binder(&a[0])?, loc),
            "TupP" => {
                let mut ps = self.list(&a[0])?.iter().map(|p| self.pat(p)).collect::<CR<Vec<_>>>()?;
                if ps.len() == 1 {
                    ps.pop().expect("one")
                } else {
                    Pat::Tuple(ps, loc)
                }
            }
            "ConP" => Pat::Con(self.name(&a[0])?, self.list(&a[2])?.iter().map(|p| self.pat(p)).collect::<CR<_>>()?, loc),
            "InfixP" => Pat::Con(self.name(&a[1])?, vec![self.pat(&a[0])?, self.pat(&a[2])?], loc),
            "UInfixP" => {
                let mut items = Vec::new();
                self.uinfix_pat(c, &mut items)?;
                Pat::OpChain(items, loc)
            }
            "ParensP" => self.pat(&a[0])?,
            "TildeP" => Pat::Lazy(Box::new(self.pat(&a[0])?), loc),
            "BangP" => Pat::Bang(Box::new(self.pat(&a[0])?), loc),
            "AsP" => Pat::As(self.binder(&a[0])?, Box::new(self.pat(&a[1])?), loc),
            "WildP" => Pat::Wild(loc),
            "RecP" => {
                let mut fields = Vec::new();
                for f in self.list(&a[1])? {
                    let (_, fa) = self.con(&f)?;
                    fields.push((self.name(&fa[0])?, Some(self.pat(&fa[1])?)));
                }
                Pat::Rec { con: self.name(&a[0])?, fields, dotdot: false, loc }
            }
            "ListP" => Pat::List(self.list(&a[0])?.iter().map(|p| self.pat(p)).collect::<CR<_>>()?, loc),
            "SigP" => Pat::Sig(Box::new(self.pat(&a[0])?), self.ty(&a[1])?, loc),
            "ViewP" => Pat::View(Box::new(self.exp(&a[0])?), Box::new(self.pat(&a[1])?), loc),
            other => return Err(format!("Template Haskell pattern {other} is not supported yet")),
        })
    }

    // ----- types -----

    fn ty(&self, c: &crate::interp::Cell) -> CR<Type> {
        let loc = self.loc;
        // An application spine: `ArrowT a b`, `ListT a` and `TupleT n` applied are special.
        let mut args = Vec::new();
        let mut head = c.clone();
        loop {
            let (k, a) = self.con(&head)?;
            if k == "AppT" {
                args.push(a[1].clone());
                head = a[0].clone();
            } else if k == "AppKindT" {
                head = a[0].clone();
            } else {
                break;
            }
        }
        args.reverse();
        let (k, a) = self.con(&head)?;
        let conv_args = |this: &Self| -> CR<Vec<Type>> { args.iter().map(|x| this.ty(x)).collect() };
        let applied = |this: &Self, h: Type| -> CR<Type> {
            Ok(conv_args(this)?.into_iter().fold(h, |f, x| Type::App(Box::new(f), Box::new(x))))
        };
        match k.as_str() {
            "ArrowT" if args.len() == 2 => {
                let mut xs = conv_args(self)?;
                let r = xs.pop().expect("two");
                let d = xs.pop().expect("two");
                return Ok(Type::Fun(Box::new(d), Box::new(r)));
            }
            "ListT" if args.len() == 1 => return Ok(Type::List(Box::new(conv_args(self)?.remove(0)), loc)),
            "TupleT" => {
                let n: usize = self.integer(&a[0])?.parse().unwrap_or(0);
                if n == args.len() && n != 1 {
                    return Ok(if n == 0 { Type::Con(QName::unqual("()"), loc) } else { Type::Tuple(conv_args(self)?, loc) });
                }
            }
            _ => {}
        }
        if !args.is_empty() {
            let h = self.ty(&head)?;
            return applied(self, h);
        }
        Ok(match k.as_str() {
            "ForallT" => {
                let binders = self.tyvar_binds(&a[0], true)?;
                let cxt = self.list(&a[1])?.iter().map(|t| self.ty(t)).collect::<CR<Vec<_>>>()?;
                let body = self.ty(&a[2])?;
                let body = if cxt.is_empty() { body } else { Type::Qual(cxt, Box::new(body)) };
                if binders.is_empty() {
                    body
                } else {
                    Type::Forall { binders, body: Box::new(body), parenthesized: false, visible: false }
                }
            }
            "SigT" => Type::Sig(Box::new(self.ty(&a[0])?), Box::new(self.ty(&a[1])?)),
            "VarT" => Type::Var(self.binder(&a[0])?, loc),
            "ConT" => Type::Con(self.name(&a[0])?, loc),
            "PromotedT" => {
                let q = self.name(&a[0])?;
                Type::Con(QName { qual: q.qual, name: format!("'{}", q.name) }, loc)
            }
            "InfixT" | "UInfixT" => {
                let op = self.name(&a[1])?;
                Type::App(Box::new(Type::App(Box::new(Type::Con(op, loc)), Box::new(self.ty(&a[0])?))), Box::new(self.ty(&a[2])?))
            }
            "ParensT" => self.ty(&a[0])?,
            "TupleT" => {
                let n: usize = self.integer(&a[0])?.parse().unwrap_or(0);
                Type::Con(QName::unqual(if n == 0 { "()".to_string() } else { format!("({})", ",".repeat(n - 1)) }), loc)
            }
            "UnboxedTupleT" => {
                let n: usize = self.integer(&a[0])?.parse().unwrap_or(0);
                Type::Con(QName::unqual(if n == 0 { "(##)".to_string() } else { format!("(#{}#)", ",".repeat(n - 1)) }), loc)
            }
            "UnboxedSumT" => {
                let n: usize = self.integer(&a[0])?.parse().unwrap_or(2);
                Type::Con(QName::unqual(format!("(#|{}#)", n)), loc)
            }
            "PromotedTupleT" => {
                let n: usize = self.integer(&a[0])?.parse().unwrap_or(0);
                Type::Con(QName::unqual(if n == 0 { "'()".to_string() } else { format!("'({})", ",".repeat(n - 1)) }), loc)
            }
            "AppKindT" => self.ty(&a[0])?,
            "ArrowT" => Type::Con(QName::unqual("->"), loc),
            "ListT" => Type::Con(QName::unqual("[]"), loc),
            "EqualityT" => Type::Con(QName::unqual("~"), loc),
            "StarT" => Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "Type".into() }, loc),
            "ConstraintT" => Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "Constraint".into() }, loc),
            "PromotedNilT" => Type::Con(QName::unqual("'[]"), loc),
            "PromotedConsT" => Type::Con(QName::unqual("':"), loc),
            "LitT" => {
                let (lk, la) = self.con(&a[0])?;
                match lk.as_str() {
                    "NumTyLit" => Type::Lit(Lit::Int(self.integer(&la[0])?), loc),
                    "StrTyLit" => Type::Lit(Lit::Str(self.string(&la[0])?), loc),
                    _ => match self.force(&la[0])? {
                        Value::Char(u) => Type::Lit(Lit::Char(char::from_u32(u).unwrap_or('\u{fffd}')), loc),
                        _ => return Err("internal: expected a character".into()),
                    },
                }
            }
            "WildCardT" => Type::Wild(loc),
            other => return Err(format!("Template Haskell type {other} is not supported yet")),
        })
    }
}

fn lit_int(n: &str, loc: Loc) -> Expr {
    match n.strip_prefix('-') {
        Some(abs) => app(Expr::Var(QName { qual: Some("%Base".into()), name: "negate".into() }, loc), Expr::Lit(Lit::Int(abs.into()), loc)),
        None => Expr::Lit(Lit::Int(n.into()), loc),
    }
}

/// The name of an operator expression (`VarE` or `ConE` of a name).
fn op_name(e: &Expr) -> Option<QName> {
    match e {
        Expr::Var(q, _) | Expr::Con(q, _) => Some(q.clone()),
        _ => None,
    }
}

/// Names of built-in syntax, which no module exports (the list constructors and tuples).
fn builtin_syntax(occ: &str) -> bool {
    matches!(occ, ":" | "[]" | "()") || (occ.starts_with('(') && occ.ends_with(')'))
}

/// The unqualified part of a global name (`GHC.Internal.TH.Syntax.AppE`, `Builtin.:`).
fn unqualify(name: &str) -> &str {
    // The module part ends at the last `.` that follows an identifier character and precedes the
    // name proper (an operator name may contain dots).
    let bytes = name.as_bytes();
    let mut cut = 0;
    for (i, &b) in bytes.iter().enumerate() {
        if b == b'.' && i + 1 < bytes.len() && i > 0 && (bytes[i - 1].is_ascii_alphanumeric() || bytes[i - 1] == b'_' || bytes[i - 1] == b'\'') {
            // A module component starts with an upper-case letter.
            let start = name[..i].rfind('.').map_or(0, |j| j + 1);
            if name[start..i].chars().next().is_some_and(char::is_uppercase) {
                cut = i + 1;
            } else {
                break;
            }
        }
    }
    &name[cut..]
}

fn rt_error_text(e: &crate::interp::RtError) -> String {
    use crate::interp::RtError;
    match e {
        RtError::Fail(s) | RtError::Error(s) | RtError::ErrorLoc(s, _) => s.clone(),
        RtError::Exit(code) => format!("exit {code}"),
        RtError::Thrown(_) => "an exception was thrown".into(),
        #[allow(unreachable_patterns)]
        _ => "an error".into(),
    }
}

// ----- reify -----------------------------------------------------------------------------

struct LocalTypeFamily {
    name: String,
    params: Vec<TyVarBind>,
    result_kind: Option<Type>,
    equations: Option<Vec<TypeEquation>>,
    injective: Vec<String>,
}

/// The entries of the table `reify` answers from while a splice runs (`hscReifyTable`): for
/// each data type, `(module, name, TyConI (DataD ..))`, and for each of its constructors a
/// `DataConI`. The declarations of the module being compiled are given as written (their names
/// are quoted, so the splice module resolves them); those of other modules as renamed.
pub fn reify_table(local: &[Decl], module: &str, imported: &[(String, DataDecl)], classes: Vec<Expr>, loc: Loc) -> Expr {
    let mut entries = classes;
    let mut locals = Vec::new();
    let mut type_syns: Vec<(String, Vec<TyVarBind>, Type)> = Vec::new();
    let mut data_fams: Vec<(String, Vec<TyVarBind>)> = Vec::new();
    let mut type_fams: Vec<LocalTypeFamily> = Vec::new();
    let mut rep_datas: Vec<DataDecl> = Vec::new();
    let mut data_insts_raw: Vec<(String, Vec<Type>, String)> = Vec::new();
    let mut tf_insts: Vec<(QName, TypeEquation)> = Vec::new();
    let mut local_classes: Vec<ClassDecl> = Vec::new();
    let mut local_insts: Vec<InstDecl> = Vec::new();
    collect_data(
        local,
        &mut locals,
        &mut type_syns,
        &mut data_fams,
        &mut type_fams,
        &mut rep_datas,
        &mut data_insts_raw,
        &mut tf_insts,
        &mut local_classes,
        &mut local_insts,
    );
    let mut data_insts: Vec<(String, Vec<Type>, DataDecl)> = Vec::new();
    for (fam, args, rep) in data_insts_raw {
        if let Some(dd) = rep_datas.iter().find(|d| d.name == rep) {
            data_insts.push((fam, args, dd.clone()));
        }
    }
    let r_local = Reify { loc, module: module.to_string(), renamed: false };
    for dd in locals {
        r_local.entries(&dd, module, &mut entries);
    }
    for (name, tyvars, rhs) in &type_syns {
        r_local.type_syn_entry(name, tyvars, rhs, module, &mut entries);
    }
    for cd in &local_classes {
        let already = entries.iter().any(|e| match e {
            Expr::Tuple(elems, _) if elems.len() >= 2 => {
                matches!(
                    (&elems[0], &elems[1]),
                    (Some(Expr::Lit(Lit::Str(m), _)), Some(Expr::Lit(Lit::Str(n), _)))
                    if m == module && n == &cd.name
                )
            }
            _ => false,
        });
        if !already {
            r_local.local_class_entry(cd, &local_insts, module, &mut entries);
        }
    }
    for (fam_name, fam_params) in &data_fams {
        let tvs: Vec<Expr> = fam_params
            .iter()
            .map(|tv| {
                let k = match &tv.kind {
                    Some(k) => r_local.kind_ty(k),
                    None => r_local.syn("StarT"),
                };
                app(app(app(r_local.syn("KindedTV"), r_local.mk_name(&tv.name)), r_local.syn("BndrReq")), k)
            })
            .collect();
        let insts: Vec<(String, Vec<Expr>, &DataDecl)> = data_insts
            .iter()
            .filter(|(n, _, _)| n == fam_name)
            .map(|(_, args, dd)| (module.to_string(), args.iter().map(|a| r_local.ty(a)).collect(), dd))
            .collect();
        r_local.data_family_entries(fam_name, tvs, &insts, module, &mut entries);
    }
    for tf in &type_fams {
        let insts: Vec<&TypeEquation> = if tf.equations.is_some() {
            Vec::new()
        } else {
            tf_insts
                .iter()
                .filter(|(q, _)| q.name == tf.name && q.qual.as_deref().is_none_or(|m| m == module))
                .map(|(_, eq)| eq)
                .collect()
        };
        r_local.type_family_entry(tf, &insts, module, &mut entries);
    }
    for (m, dd) in imported {
        Reify { loc, module: m.clone(), renamed: true }.entries(dd, m, &mut entries);
    }
    Expr::List(entries, loc)
}

fn type_head_name(mut t: &Type) -> Option<&str> {
    while let Type::App(f, _) = t {
        t = f;
    }
    match t {
        Type::Con(q, _) => Some(&q.name),
        _ => None,
    }
}

#[allow(clippy::too_many_arguments)]
fn collect_data(
    ds: &[Decl],
    out: &mut Vec<DataDecl>,
    type_syns: &mut Vec<(String, Vec<TyVarBind>, Type)>,
    data_fams: &mut Vec<(String, Vec<TyVarBind>)>,
    type_fams: &mut Vec<LocalTypeFamily>,
    rep_datas: &mut Vec<DataDecl>,
    data_insts_raw: &mut Vec<(String, Vec<Type>, String)>,
    tf_insts: &mut Vec<(QName, TypeEquation)>,
    local_classes: &mut Vec<ClassDecl>,
    local_insts: &mut Vec<InstDecl>,
) {
    for d in ds {
        match d {
            Decl::Data(dd) if dd.name.starts_with("R:") => rep_datas.push(dd.clone()),
            Decl::Data(dd) => out.push(dd.clone()),
            Decl::TypeSyn { name, tyvars, rhs, .. } => {
                type_syns.push((name.clone(), tyvars.clone(), rhs.clone()));
            }
            Decl::TypeFamily { name, params, result_kind, equations, data, injective, .. } => {
                if *data {
                    if !data_fams.iter().any(|(n, _)| n == name) {
                        data_fams.push((name.clone(), params.clone()));
                    }
                } else if !type_fams.iter().any(|f| f.name == *name) {
                    type_fams.push(LocalTypeFamily {
                        name: name.clone(),
                        params: params.clone(),
                        result_kind: result_kind.clone(),
                        equations: equations.clone(),
                        injective: injective.clone(),
                    });
                }
            }
            Decl::TypeInstance { name, equation, .. } => {
                if let Some(rep) = type_head_name(&equation.rhs) {
                    if rep.starts_with("R:") {
                        data_insts_raw.push((name.name.clone(), equation.args.clone(), rep.to_string()));
                        continue;
                    }
                }
                tf_insts.push((name.clone(), equation.clone()));
            }
            Decl::Class(cd) => {
                if !local_classes.iter().any(|c| c.name == cd.name) {
                    local_classes.push(cd.clone());
                }
                for cdecl in &cd.decls {
                    if matches!(cdecl, Decl::TypeFamily { .. }) {
                        collect_data(
                            std::slice::from_ref(cdecl),
                            out,
                            type_syns,
                            data_fams,
                            type_fams,
                            rep_datas,
                            data_insts_raw,
                            tf_insts,
                            local_classes,
                            local_insts,
                        );
                    }
                }
            }
            Decl::Instance(id) => {
                local_insts.push(id.clone());
                for idecl in &id.decls {
                    if matches!(idecl, Decl::TypeInstance { .. } | Decl::Many(_)) {
                        collect_data(
                            std::slice::from_ref(idecl),
                            out,
                            type_syns,
                            data_fams,
                            type_fams,
                            rep_datas,
                            data_insts_raw,
                            tf_insts,
                            local_classes,
                            local_insts,
                        );
                    }
                }
            }
            Decl::Many(inner) => collect_data(
                inner,
                out,
                type_syns,
                data_fams,
                type_fams,
                rep_datas,
                data_insts_raw,
                tf_insts,
                local_classes,
                local_insts,
            ),
            _ => {}
        }
    }
}

struct Reify {
    loc: Loc,
    /// The module declaring the entry being reified (used for `own` names).
    module: String,
    /// Whether the declaration has already been renamed (its referenced types carry global module names).
    renamed: bool,
}

impl Reify {
    fn syn(&self, n: &str) -> Expr {
        Expr::Con(QName { qual: Some("%G:GHC.Internal.TH.Syntax".into()), name: n.into() }, self.loc)
    }

    fn str(&self, s: &str) -> Expr {
        Expr::Lit(Lit::Str(s.into()), self.loc)
    }

    fn mk_plain_name(&self, s: &str) -> Expr {
        app(th_var("GHC.Internal.TH.Syntax", "mkName", self.loc), self.str(s))
    }

    fn mk_name(&self, s: &str) -> Expr {
        // GHC's `reify` produces `NameU` for reified type/kind variables so `nameUnique`
        // succeeds (needed by `th-abstraction` / `hell`). Use a deterministic high unique
        // keyed by `(module, s)` so binders and occurrences of the same tyvar compare equal
        // without colliding with `qNewName` uniques starting at 0.
        let mut h: u64 = 0xcbf29ce484222325;
        for b in self.module.bytes().chain(std::iter::once(b':')).chain(s.bytes()) {
            h ^= b as u64;
            h = h.wrapping_mul(0x100000001b3);
        }
        let uniq = (h & 0x001F_FFFF_FFFF_FFFF) | 0x0010_0000_0000_0000;
        app(
            app(th_var("GHC.Internal.TH.Syntax", "mkNameU", self.loc), self.str(s)),
            lit_int(&uniq.to_string(), self.loc),
        )
    }

    /// The quoted name of a declaration's own type, constructor or field.
    fn own(&self, is_type: bool, name: &str) -> Expr {
        Expr::NameQuote(is_type, QName { qual: Some(format!("%G:{}", self.module)), name: name.into() }, self.loc)
    }

    /// The quoted name of a type a field mentions.
    fn tycon(&self, q: &QName) -> Expr {
        let qual = match (self.renamed, &q.qual) {
            (true, Some(m)) if !m.starts_with("%G:") => Some(format!("%G:{m}")),
            _ => q.qual.clone(),
        };
        Expr::NameQuote(true, QName { qual, name: q.name.clone() }, self.loc)
    }

    /// The quoted name of a promoted data constructor (with its leading `'` stripped).
    fn datacon(&self, q: &QName) -> Expr {
        let bare = q.name.strip_prefix('\'').unwrap_or(&q.name);
        let qual = match (self.renamed, &q.qual) {
            (true, Some(m)) if !m.starts_with("%G:") => Some(format!("%G:{m}")),
            _ => q.qual.clone(),
        };
        Expr::NameQuote(false, QName { qual, name: bare.into() }, self.loc)
    }

    /// A kind as a TH `Kind` value (`Type` and `*` both normalize to `StarT`, as in GHC).
    fn kind_ty(&self, t: &Type) -> Expr {
        let appt = |f: Expr, a: Expr| app(app(self.syn("AppT"), f), a);
        match t {
            Type::Con(q, _) if q.name == "*" || q.name == "Type" => self.syn("StarT"),
            Type::Fun(a, b) | Type::MultFun(_, a, b) => appt(appt(self.syn("ArrowT"), self.kind_ty(a)), self.kind_ty(b)),
            Type::App(f, a) => appt(self.kind_ty(f), self.kind_ty(a)),
            Type::Sig(x, _) | Type::Forall { body: x, .. } | Type::Qual(_, x) => self.kind_ty(x),
            _ => self.ty(t),
        }
    }

    fn tv_kind(&self, name: &str, tyvars: &[TyVarBind], arity: usize) -> Expr {
        match tyvars.iter().find(|tv| tv.name == name).and_then(|tv| tv.kind.as_ref()) {
            Some(k) => self.kind_ty(k),
            None => self.arity_kind(arity),
        }
    }

    fn con_data_con_info(&self, c: &ConDecl, parent: &Expr, default_result: &Expr, default_tyvars: &[TyVarBind]) -> Expr {
        let loc = self.loc;
        let kinded = |name: &str, flag: &str| {
            let arity = Self::con_var_arity(c, name);
            let k = self.tv_kind(name, &c.exist, arity);
            let k = if c.exist.iter().any(|tv| tv.name == name && tv.kind.is_some()) {
                k
            } else {
                self.tv_kind(name, default_tyvars, arity)
            };
            app(app(app(self.syn("KindedTV"), self.mk_name(name)), self.syn(flag)), k)
        };
        let fields: Vec<Type> = match &c.fields {
            ConFields::Positional(fs) => fs.iter().map(|f| f.ty.clone()).collect(),
            ConFields::Record(groups) => groups.iter().flat_map(|(ns, f)| ns.iter().map(move |_| f.ty.clone())).collect(),
        };
        // `a %1 -> r`, as GHC reifies a constructor's fields (`MulArrowT` at `One`).
        let one = app(self.syn("PromotedT"), Expr::NameQuote(false, QName { qual: Some("%G:GHC.Types".into()), name: "One".into() }, loc));
        let arrow = app(app(self.syn("AppT"), self.syn("MulArrowT")), one);
        let mut ty = match &c.gadt_result {
            Some(res) => self.ty(res),
            None => default_result.clone(),
        };
        for f in fields.iter().rev() {
            ty = app(app(self.syn("AppT"), app(app(self.syn("AppT"), arrow.clone()), self.ty(f))), ty);
        }
        let qvars: Vec<String> = if c.gadt_result.is_some() {
            crate::tc::derive::con_free_vars(c)
        } else {
            let mut vs: Vec<String> = default_tyvars.iter().map(|tv| tv.name.clone()).collect();
            for tv in &c.exist {
                if !vs.contains(&tv.name) {
                    vs.push(tv.name.clone());
                }
            }
            vs
        };
        if !qvars.is_empty() || !c.context.is_empty() {
            let binders: Vec<Expr> = qvars.iter().map(|v| {
                let inferred = c.exist.iter().any(|b| b.name == *v && b.inferred);
                kinded(v, if inferred { "InferredSpec" } else { "SpecifiedSpec" })
            }).collect();
            let cxt: Vec<Expr> = c.context.iter().map(|p| self.ty(p)).collect();
            ty = app(app(app(self.syn("ForallT"), Expr::List(binders, loc)), Expr::List(cxt, loc)), ty);
        }
        app(app(app(self.syn("DataConI"), self.own(false, &c.name)), ty), parent.clone())
    }

    fn entries(&self, dd: &DataDecl, module: &str, out: &mut Vec<Expr>) {
        let loc = self.loc;
        let entry = |occ: &str, info: Expr| Expr::Tuple(vec![Some(self.str(module)), Some(self.str(occ)), Some(info)], loc);
        let tvs: Vec<Expr> = dd
            .tyvars
            .iter()
            .map(|tv| {
                let k = match &tv.kind {
                    Some(k) => self.kind_ty(k),
                    None => {
                        let arity = Self::dd_var_arity(dd, &tv.name);
                        if arity == 0 && !Self::dd_var_in_fields(dd, &tv.name) {
                            app(self.syn("VarT"), self.mk_name(&format!("k_{}", tv.name)))
                        } else {
                            self.arity_kind(arity)
                        }
                    }
                };
                app(app(app(self.syn("KindedTV"), self.mk_name(&tv.name)), self.syn("BndrReq")), k)
            })
            .collect();
        let cons: Vec<Expr> = dd.cons.iter().map(|c| self.con(c)).collect();
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let empty = Expr::List(Vec::new(), loc);
        let dec = if dd.newtype && cons.len() == 1 {
            let mut f = app(app(app(app(self.syn("NewtypeD"), empty.clone()), self.own(true, &dd.name)), Expr::List(tvs, loc)), nothing.clone());
            f = app(f, cons[0].clone());
            app(f, empty.clone())
        } else {
            let f = app(app(app(app(self.syn("DataD"), empty.clone()), self.own(true, &dd.name)), Expr::List(tvs, loc)), nothing.clone());
            app(app(f, Expr::List(cons, loc)), empty.clone())
        };
        out.push(entry(&dd.name, app(self.syn("TyConI"), dec)));
        // The type of the declared type applied to its parameters, for the constructors.
        let result = dd.tyvars.iter().fold(app(self.syn("ConT"), self.own(true, &dd.name)), |acc, tv| {
            app(app(self.syn("AppT"), acc), app(self.syn("VarT"), self.mk_name(&tv.name)))
        });
        let mut seen_fields: crate::fx::FxHashSet<&str> = Default::default();
        for c in &dd.cons {
            let info = self.con_data_con_info(c, &self.own(true, &dd.name), &result, &dd.tyvars);
            out.push(entry(&c.name, info));
            if let ConFields::Record(groups) = &c.fields {
                let rec_ty = match &c.gadt_result {
                    Some(res) => self.ty(res),
                    None => result.clone(),
                };
                for (names, field) in groups {
                    for fname in names {
                        if !seen_fields.insert(fname.as_str()) {
                            continue;
                        }
                        let mut ty = app(
                            app(self.syn("AppT"), app(app(self.syn("AppT"), self.syn("ArrowT")), rec_ty.clone())),
                            self.ty(&field.ty),
                        );
                        if !dd.tyvars.is_empty() {
                            let binders: Vec<Expr> = dd
                                .tyvars
                                .iter()
                                .map(|tv| {
                                    let k = match &tv.kind {
                                        Some(k) => self.kind_ty(k),
                                        None => self.arity_kind(Self::dd_var_arity(dd, &tv.name)),
                                    };
                                    app(app(app(self.syn("KindedTV"), self.mk_name(&tv.name)), self.syn("SpecifiedSpec")), k)
                                })
                                .collect();
                            ty = app(app(app(self.syn("ForallT"), Expr::List(binders, loc)), empty.clone()), ty);
                        }
                        let info = app(app(app(self.syn("VarI"), self.own(false, fname)), ty), nothing.clone());
                        out.push(entry(fname, info));
                    }
                }
            }
        }
    }

    fn type_syn_entry(&self, name: &str, tyvars: &[TyVarBind], rhs: &Type, module: &str, out: &mut Vec<Expr>) {
        let loc = self.loc;
        let tvs: Vec<Expr> = tyvars
            .iter()
            .map(|tv| {
                let k = match &tv.kind {
                    Some(k) => self.kind_ty(k),
                    None => self.arity_kind(Self::ast_var_arity(rhs, &tv.name)),
                };
                app(app(app(self.syn("KindedTV"), self.mk_name(&tv.name)), self.syn("BndrReq")), k)
            })
            .collect();
        let dec = app(app(app(self.syn("TySynD"), self.own(true, name)), Expr::List(tvs, loc)), self.ty(rhs));
        let entry = Expr::Tuple(vec![Some(self.str(module)), Some(self.str(name)), Some(app(self.syn("TyConI"), dec))], loc);
        out.push(entry);
    }

    /// The `reify` entries of a data family: `FamilyI` with its instances, and `DataConI` for
    /// each instance's constructors (whose parent is the family). Each instance comes with the
    /// module that declares it, its arguments (as TH types) and its representation declaration.
    fn data_family_entries(&self, fam_name: &str, tvs: Vec<Expr>, insts: &[(String, Vec<Expr>, &DataDecl)], module: &str, out: &mut Vec<Expr>) {
        let loc = self.loc;
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let empty = Expr::List(Vec::new(), loc);
        let fam_dec = app(app(app(self.syn("DataFamilyD"), self.own(true, fam_name)), Expr::List(tvs, loc)), nothing.clone());
        let mut inst_decs = Vec::new();
        for (inst_module, args, dd) in insts {
            // The instance's constructors are named in its own module.
            let r = Reify { loc, module: inst_module.clone(), renamed: self.renamed };
            let entry = |occ: &str, info: Expr| Expr::Tuple(vec![Some(r.str(inst_module)), Some(r.str(occ)), Some(info)], loc);
            let inst_ty = args.iter().fold(app(self.syn("ConT"), self.own(true, fam_name)), |acc, a| app(app(self.syn("AppT"), acc), a.clone()));
            let cons: Vec<Expr> = dd.cons.iter().map(|c| r.con(c)).collect();
            let idec = if dd.newtype && cons.len() == 1 {
                app(
                    app(
                        app(app(app(app(self.syn("NewtypeInstD"), empty.clone()), nothing.clone()), inst_ty.clone()), nothing.clone()),
                        cons[0].clone(),
                    ),
                    empty.clone(),
                )
            } else {
                app(
                    app(
                        app(app(app(app(self.syn("DataInstD"), empty.clone()), nothing.clone()), inst_ty.clone()), nothing.clone()),
                        Expr::List(cons, loc),
                    ),
                    empty.clone(),
                )
            };
            inst_decs.push(idec);
            for c in &dd.cons {
                let info = r.con_data_con_info(c, &self.own(true, fam_name), &inst_ty, &dd.tyvars);
                out.push(entry(&c.name, info));
            }
        }
        let info = app(app(self.syn("FamilyI"), fam_dec), Expr::List(inst_decs, loc));
        out.push(Expr::Tuple(vec![Some(self.str(module)), Some(self.str(fam_name)), Some(info)], loc));
    }

    fn type_family_head(
        &self,
        fam_name: &str,
        tvs: Vec<Expr>,
        res_kind: Option<Expr>,
        injective: &[String],
        param_names: &[String],
    ) -> Expr {
        let loc = self.loc;
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let just = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Just".into() }, loc);
        let (res_sig, inj_ann) = if !injective.is_empty() {
            let mut r_var = "r".to_string();
            while param_names.iter().any(|p| p == &r_var) {
                r_var.push('_');
            }
            let unit = Expr::Tuple(Vec::new(), loc);
            let r_bndr = match res_kind {
                Some(k) => app(app(app(self.syn("KindedTV"), self.mk_name(&r_var)), unit), k),
                None => app(app(self.syn("PlainTV"), self.mk_name(&r_var)), unit),
            };
            let deps = Expr::List(injective.iter().map(|p| self.mk_name(p)).collect(), loc);
            (
                app(self.syn("TyVarSig"), r_bndr),
                app(just, app(app(self.syn("InjectivityAnn"), self.mk_name(&r_var)), deps)),
            )
        } else {
            let sig = match res_kind {
                Some(k) => app(self.syn("KindSig"), k),
                None => self.syn("NoSig"),
            };
            (sig, nothing)
        };
        app(
            app(
                app(app(self.syn("TypeFamilyHead"), self.own(true, fam_name)), Expr::List(tvs, loc)),
                res_sig,
            ),
            inj_ann,
        )
    }

    fn ty_syn_eqn_expr(&self, fam_name: &str, args: Vec<Expr>, rhs: Expr) -> Expr {
        let loc = self.loc;
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let lhs = args
            .into_iter()
            .fold(app(self.syn("ConT"), self.own(true, fam_name)), |acc, a| app(app(self.syn("AppT"), acc), a));
        app(app(app(self.syn("TySynEqn"), nothing), lhs), rhs)
    }

    /// The `reify` entry of a local open or closed type family:
    /// `FamilyI (ClosedTypeFamilyD head eqns) []` or `FamilyI (OpenTypeFamilyD head) [TySynInstD ...]`.
    fn type_family_entry(&self, tf: &LocalTypeFamily, insts: &[&TypeEquation], module: &str, out: &mut Vec<Expr>) {
        let loc = self.loc;
        let tvs: Vec<Expr> = tf
            .params
            .iter()
            .map(|tv| {
                let k = match &tv.kind {
                    Some(k) => self.kind_ty(k),
                    None => self.syn("StarT"),
                };
                app(app(app(self.syn("KindedTV"), self.mk_name(&tv.name)), self.syn("BndrReq")), k)
            })
            .collect();
        let param_names: Vec<String> = tf.params.iter().map(|tv| tv.name.clone()).collect();
        let res_kind = tf.result_kind.as_ref().map(|k| self.kind_ty(k));
        let head = self.type_family_head(&tf.name, tvs, res_kind, &tf.injective, &param_names);
        let (fam_dec, inst_decs) = match &tf.equations {
            Some(eqs) => {
                let th_eqns: Vec<Expr> = eqs
                    .iter()
                    .map(|eq| {
                        let args = eq.args.iter().map(|a| self.ty(a)).collect();
                        self.ty_syn_eqn_expr(&tf.name, args, self.ty(&eq.rhs))
                    })
                    .collect();
                (app(app(self.syn("ClosedTypeFamilyD"), head), Expr::List(th_eqns, loc)), Vec::new())
            }
            None => {
                let th_insts: Vec<Expr> = insts
                    .iter()
                    .map(|eq| {
                        let args = eq.args.iter().map(|a| self.ty(a)).collect();
                        let eqn = self.ty_syn_eqn_expr(&tf.name, args, self.ty(&eq.rhs));
                        app(self.syn("TySynInstD"), eqn)
                    })
                    .collect();
                (app(self.syn("OpenTypeFamilyD"), head), th_insts)
            }
        };
        let info = app(app(self.syn("FamilyI"), fam_dec), Expr::List(inst_decs, loc));
        out.push(Expr::Tuple(vec![Some(self.str(module)), Some(self.str(&tf.name)), Some(info)], loc));
    }

    fn ast_var_arity(t: &Type, v: &str) -> usize {
        let mut head = t;
        let mut n = 0usize;
        while let Type::App(f, _) = head {
            n += 1;
            head = f;
        }
        let here = if matches!(head, Type::Var(name, _) if name == v) { n } else { 0 };
        let inner = match t {
            Type::App(f, a) | Type::Fun(f, a) => Self::ast_var_arity(f, v).max(Self::ast_var_arity(a, v)),
            Type::MultFun(m, f, a) => Self::ast_var_arity(m, v).max(Self::ast_var_arity(f, v)).max(Self::ast_var_arity(a, v)),
            Type::List(e, _) | Type::Sig(e, _) => Self::ast_var_arity(e, v),
            Type::Tuple(ts, _) => ts.iter().map(|x| Self::ast_var_arity(x, v)).max().unwrap_or(0),
            Type::Forall { binders: bs, body: b, .. } => {
                if bs.iter().any(|tv| tv.name == v) {
                    0
                } else {
                    Self::ast_var_arity(b, v)
                }
            }
            Type::Qual(ps, b) => {
                ps.iter().map(|p| Self::ast_var_arity(p, v)).max().unwrap_or(0).max(Self::ast_var_arity(b, v))
            }
            _ => 0,
        };
        here.max(inner)
    }

    fn con_var_arity(c: &ConDecl, v: &str) -> usize {
        let mut a = c.context.iter().map(|p| Self::ast_var_arity(p, v)).max().unwrap_or(0);
        match &c.fields {
            ConFields::Positional(fs) => {
                for f in fs {
                    a = a.max(Self::ast_var_arity(&f.ty, v));
                }
            }
            ConFields::Record(groups) => {
                for (_, f) in groups {
                    a = a.max(Self::ast_var_arity(&f.ty, v));
                }
            }
        }
        if let Some(res) = &c.gadt_result {
            a = a.max(Self::ast_var_arity(res, v));
        }
        a
    }

    fn dd_var_arity(dd: &DataDecl, v: &str) -> usize {
        dd.cons.iter().map(|c| Self::con_var_arity(c, v)).max().unwrap_or(0)
    }

    fn dd_var_in_fields(dd: &DataDecl, v: &str) -> bool {
        let mut vs = Vec::new();
        for c in &dd.cons {
            match &c.fields {
                ConFields::Positional(fs) => {
                    for f in fs {
                        crate::tc::derive::type_vars(&f.ty, &mut vs);
                    }
                }
                ConFields::Record(groups) => {
                    for (_, f) in groups {
                        crate::tc::derive::type_vars(&f.ty, &mut vs);
                    }
                }
            }
        }
        vs.iter().any(|x| x == v)
    }

    fn bang_type(&self, f: &Field) -> Expr {
        let strictness = if f.strict { "SourceStrict" } else { "NoSourceStrictness" };
        let bang = app(app(self.syn("Bang"), self.syn("NoSourceUnpackedness")), self.syn(strictness));
        Expr::Tuple(vec![Some(bang), Some(self.ty(&f.ty))], self.loc)
    }

    fn con(&self, c: &ConDecl) -> Expr {
        let loc = self.loc;
        let kinded = |name: &str| {
            let k = self.tv_kind(name, &c.exist, Self::con_var_arity(c, name));
            app(app(app(self.syn("KindedTV"), self.mk_name(name)), self.syn("SpecifiedSpec")), k)
        };
        let record_fields = |groups: &[(Vec<String>, Field)]| -> Expr {
            let mut fields = Vec::new();
            for (names, f) in groups {
                for n in names {
                    let Expr::Tuple(mut bt, _) = self.bang_type(f) else { unreachable!() };
                    let ty = bt.pop().flatten().expect("type");
                    let bang = bt.pop().flatten().expect("bang");
                    let label = crate::rename::iface::field_label(n);
                    fields.push(Expr::Tuple(vec![Some(self.own(false, label)), Some(bang), Some(ty)], loc));
                }
            }
            Expr::List(fields, loc)
        };
        let (base, qvars) = if let Some(res) = &c.gadt_result {
            let names = Expr::List(vec![self.own(false, &c.name)], loc);
            let res_ty = self.ty(res);
            let gadt = match &c.fields {
                ConFields::Positional(fs) => {
                    let bts = Expr::List(fs.iter().map(|f| self.bang_type(f)).collect(), loc);
                    app(app(app(self.syn("GadtC"), names), bts), res_ty)
                }
                ConFields::Record(groups) => {
                    app(app(app(self.syn("RecGadtC"), names), record_fields(groups)), res_ty)
                }
            };
            (gadt, crate::tc::derive::con_free_vars(c))
        } else {
            let vanilla = match &c.fields {
                ConFields::Positional(fs) if c.infix && fs.len() == 2 => {
                    app(app(app(self.syn("InfixC"), self.bang_type(&fs[0])), self.own(false, &c.name)), self.bang_type(&fs[1]))
                }
                ConFields::Positional(fs) => {
                    app(app(self.syn("NormalC"), self.own(false, &c.name)), Expr::List(fs.iter().map(|f| self.bang_type(f)).collect(), loc))
                }
                ConFields::Record(groups) => {
                    app(app(self.syn("RecC"), self.own(false, &c.name)), record_fields(groups))
                }
            };
            (vanilla, c.exist.iter().map(|tv| tv.name.clone()).collect())
        };
        if !qvars.is_empty() || !c.context.is_empty() {
            let binders: Vec<Expr> = qvars.iter().map(|v| kinded(v)).collect();
            let cxt: Vec<Expr> = c.context.iter().map(|p| self.ty(p)).collect();
            app(app(app(self.syn("ForallC"), Expr::List(binders, loc)), Expr::List(cxt, loc)), base)
        } else {
            base
        }
    }

    /// A field's type as a TH `Type` value.
    fn ty(&self, t: &Type) -> Expr {
        let loc = self.loc;
        let appt = |f: Expr, a: Expr| app(app(self.syn("AppT"), f), a);
        let tuple = |n: usize| app(self.syn("TupleT"), Expr::Lit(Lit::Int(n.to_string()), loc));
        let promoted_tuple = |n: usize| app(self.syn("PromotedTupleT"), Expr::Lit(Lit::Int(n.to_string()), loc));
        match t {
            Type::Var(v, _) => app(self.syn("VarT"), self.mk_name(v)),
            Type::Con(q, _) => match q.name.as_str() {
                "*" => self.syn("StarT"),
                "[]" => self.syn("ListT"),
                "->" => self.syn("ArrowT"),
                "()" => tuple(0),
                n if n.starts_with("(,") => tuple(n.len() - 1),
                "'[]" => self.syn("PromotedNilT"),
                "':" | ":" => self.syn("PromotedConsT"),
                "'()" => promoted_tuple(0),
                n if n.starts_with("'(,") => promoted_tuple(n.len() - 2),
                _ if q.qual.as_deref() == Some("Builtin") => self.syn("WildCardT"),
                _ if q.name.starts_with('\'') => app(self.syn("PromotedT"), self.datacon(q)),
                _ => app(self.syn("ConT"), self.tycon(q)),
            },
            Type::App(f, a) => appt(self.ty(f), self.ty(a)),
            Type::Fun(a, b) => appt(appt(self.syn("ArrowT"), self.ty(a)), self.ty(b)),
            Type::MultFun(m, a, b) => appt(appt(appt(self.syn("MulArrowT"), self.ty(m)), self.ty(a)), self.ty(b)),
            Type::List(e, _) => appt(self.syn("ListT"), self.ty(e)),
            Type::Tuple(ts, _) => ts.iter().fold(tuple(ts.len()), |acc, x| appt(acc, self.ty(x))),
            Type::Sig(x, _) | Type::Forall { body: x, .. } | Type::Qual(_, x) => self.ty(x),
            Type::Lit(Lit::Int(n), _) => app(self.syn("LitT"), app(self.syn("NumTyLit"), Expr::Lit(Lit::Int(n.clone()), loc))),
            Type::Lit(Lit::Str(s), _) => app(self.syn("LitT"), app(self.syn("StrTyLit"), self.str(s))),
            _ => self.syn("WildCardT"),
        }
    }
}

// ----- reify of values ---------------------------------------------------------------------

/// The module run before a module's splices to give `reify` the types of its values: those of
/// `module` the checker knows (the declarations before the splices, checked with them), each
/// as `VarI name type Nothing`. It sets `hscReifyValues` when its one binding is forced.
/// The `reify` entries of classes (`ClassI`, with the class's instances), for the classes a
/// splice quotes: each class with its module and instances.
pub fn class_entries(
    classes: &[(String, &crate::tc::env::ClassInfo, Vec<&crate::tc::env::InstInfo>)],
    local_insts: &[&crate::syntax::ast::InstDecl],
    loc: Loc,
) -> Vec<Expr> {
    classes
        .iter()
        .map(|(module, info, insts)| Reify { loc, module: module.clone(), renamed: true }.class_entry(module, info, insts, local_insts))
        .collect()
}

/// The most arguments `Gen(i)` is applied to in a type (0 when it is not applied): the arity of
/// its kind, `* -> .. -> *` (kinds are not inferred otherwise).
fn gen_arity(t: &crate::tc::types::Ty, i: u32) -> usize {
    use crate::tc::types::Ty;
    let (head, args) = t.split_apps();
    let here = if matches!(head, Ty::Gen(j) if *j == i) { args.len() } else { 0 };
    let inner = match t {
        Ty::App(f, a) => gen_arity(f, i).max(gen_arity(a, i)),
        Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
            ps.iter().flat_map(|p| p.args.iter()).map(|a| gen_arity(a, i)).max().unwrap_or(0).max(gen_arity(b, i))
        }
        _ => 0,
    };
    here.max(inner)
}

impl Reify {
    /// The kind `* -> .. -> *` of `n` arguments.
    fn arity_kind(&self, n: usize) -> Expr {
        (0..n).fold(self.syn("StarT"), |acc, _| app(app(self.syn("AppT"), app(app(self.syn("AppT"), self.syn("ArrowT")), self.syn("StarT"))), acc))
    }
}

/// The `reify` entry of a type synonym: `TyConI (TySynD name params rhs)`.
pub fn synonym_entry(module: &str, occ: &str, syn: &crate::tc::env::Synonym, loc: Loc) -> Expr {
    let r = Reify { loc, module: module.to_string(), renamed: true };
    let params: Vec<String> = (0..syn.nparams).map(|i| format!("a{i}")).collect();
    let tvs = params
        .iter()
        .enumerate()
        .map(|(i, n)| app(app(app(r.syn("KindedTV"), r.mk_name(n)), r.syn("BndrReq")), r.arity_kind(gen_arity(&syn.rhs, i as u32))))
        .collect();
    let dec = app(app(app(r.syn("TySynD"), r.own(true, occ)), Expr::List(tvs, loc)), r.tc_ty(&syn.rhs, &params));
    Expr::Tuple(vec![Some(r.str(module)), Some(r.str(occ)), Some(app(r.syn("TyConI"), dec))], loc)
}

/// The `reify` entries of another module's data family: `FamilyI` with its instances, and
/// `DataConI` for their constructors. Each instance is given by the module declaring it, its
/// equation (`Fam args = R:rep vars`) and its representation type's declaration.
pub fn imported_data_family_entries(module: &str, occ: &str, arity: usize, insts: &[(String, &crate::tc::env::FamEqn, &DataDecl)], loc: Loc) -> Vec<Expr> {
    use crate::tc::types::Ty;
    let r = Reify { loc, module: module.to_string(), renamed: true };
    let tvs: Vec<Expr> = (0..arity)
        .map(|i| app(app(app(r.syn("KindedTV"), r.mk_name(&format!("a{i}"))), r.syn("BndrReq")), r.syn("StarT")))
        .collect();
    let mut prepared = Vec::new();
    for (m, q, dd) in insts {
        // The equation's variables by the names of the representation type's parameters.
        let mut names: Vec<String> = (0..q.nvars).map(|i| format!("t{i}")).collect();
        let (_, rargs) = q.rhs.split_apps();
        for (ra, tv) in rargs.iter().zip(&dd.tyvars) {
            if let Ty::Gen(i) = ra {
                if let Some(n) = names.get_mut(*i as usize) {
                    *n = tv.name.clone();
                }
            }
        }
        let args: Vec<Expr> = q.args.iter().map(|a| r.tc_ty(a, &names)).collect();
        prepared.push((m.clone(), args, *dd));
    }
    let mut out = Vec::new();
    r.data_family_entries(occ, tvs, &prepared, module, &mut out);
    out
}

/// The `reify` entry of another module's open or closed type family:
/// `FamilyI (ClosedTypeFamilyD head eqns) []` or `FamilyI (OpenTypeFamilyD head) [TySynInstD ...]`.
pub fn imported_type_family_entry(
    module: &str,
    occ: &str,
    info: &crate::tc::env::FamilyInfo,
    kind: Option<&crate::tc::kinds::Kind>,
    local_insts: &[&TypeEquation],
    current: &str,
    loc: Loc,
) -> Expr {
    use crate::tc::kinds::Kind;
    let r = Reify { loc, module: module.to_string(), renamed: true };
    let mut param_kinds: Vec<Kind> = Vec::with_capacity(info.arity);
    let mut res_kind: Option<Kind> = None;
    if let Some(k) = kind {
        let mut cur = k;
        while let Kind::Forall(_, body) = cur {
            cur = body;
        }
        while param_kinds.len() < info.arity {
            match cur {
                Kind::Arr(a, b) => {
                    param_kinds.push((**a).clone());
                    cur = b;
                }
                Kind::Forall(_, body) => cur = body,
                _ => break,
            }
        }
        if param_kinds.len() == info.arity {
            res_kind = Some(cur.clone());
        }
    }
    let param_names: Vec<String> = (0..info.arity).map(|i| format!("a{i}")).collect();
    let tvs: Vec<Expr> = param_names
        .iter()
        .enumerate()
        .map(|(i, name)| {
            let k = match param_kinds.get(i) {
                Some(k) => r.tc_kind(k),
                None => r.syn("StarT"),
            };
            app(app(app(r.syn("KindedTV"), r.mk_name(name)), r.syn("BndrReq")), k)
        })
        .collect();
    let res_kind_expr = match &res_kind {
        Some(Kind::Star) | Some(Kind::Meta(_)) | None => None,
        Some(k) => Some(r.tc_kind(k)),
    };
    let injective: Vec<String> = info
        .injective
        .iter()
        .filter_map(|&idx| param_names.get(idx).cloned())
        .collect();
    let head = r.type_family_head(occ, tvs, res_kind_expr, &injective, &param_names);
    let (fam_dec, inst_decs) = if info.closed {
        let eqns: Vec<Expr> = info
            .equations
            .iter()
            .map(|q| {
                let names: Vec<String> = (0..q.nvars).map(|i| format!("t{i}")).collect();
                let args: Vec<Expr> = q.args.iter().map(|a| r.tc_ty(a, &names)).collect();
                r.ty_syn_eqn_expr(occ, args, r.tc_ty(&q.rhs, &names))
            })
            .collect();
        (app(app(r.syn("ClosedTypeFamilyD"), head), Expr::List(eqns, loc)), Vec::new())
    } else {
        let mut insts: Vec<Expr> = info
            .equations
            .iter()
            .filter(|q| !q.default)
            .map(|q| {
                let names: Vec<String> = (0..q.nvars).map(|i| format!("t{i}")).collect();
                let args: Vec<Expr> = q.args.iter().map(|a| r.tc_ty(a, &names)).collect();
                let eqn = r.ty_syn_eqn_expr(occ, args, r.tc_ty(&q.rhs, &names));
                app(r.syn("TySynInstD"), eqn)
            })
            .collect();
        if !local_insts.is_empty() {
            let r_local = Reify { loc, module: current.to_string(), renamed: false };
            for eq in local_insts {
                let args: Vec<Expr> = eq.args.iter().map(|a| r_local.ty(a)).collect();
                let eqn = r.ty_syn_eqn_expr(occ, args, r_local.ty(&eq.rhs));
                insts.push(app(r.syn("TySynInstD"), eqn));
            }
        }
        (app(r.syn("OpenTypeFamilyD"), head), insts)
    };
    let info_e = app(app(r.syn("FamilyI"), fam_dec), Expr::List(inst_decs, loc));
    Expr::Tuple(vec![Some(r.str(module)), Some(r.str(occ)), Some(info_e)], loc)
}

/// The `reify` entry of a primitive type (`Int#`): `PrimTyConI name 0 True`.
pub fn prim_entry(occ: &str, loc: Loc) -> Expr {
    let r = Reify { loc, module: "GHC.Prim".to_string(), renamed: true };
    let unlifted = Expr::Con(QName { qual: Some("%G:GHC.Types".into()), name: "True".into() }, loc);
    // The primitive types' parameters (GHC.Prim's declarations).
    let arity = match occ {
        "Array#" | "SmallArray#" | "State#" | "MutableByteArray#" | "Weak#" | "StablePtr#" | "StableName#" | "Proxy#" => 1,
        "MutableArray#" | "SmallMutableArray#" | "MutVar#" | "MVar#" | "TVar#" | "IOPort#" => 2,
        _ => 0,
    };
    let info = app(app(app(r.syn("PrimTyConI"), r.mk_plain_name(occ)), lit_int(&arity.to_string(), loc)), unlifted);
    Expr::Tuple(vec![Some(r.str("GHC.Prim")), Some(r.str(occ)), Some(info)], loc)
}

impl Reify {
    fn class_entry(
        &self,
        module: &str,
        info: &crate::tc::env::ClassInfo,
        insts: &[&crate::tc::env::InstInfo],
        local_insts: &[&crate::syntax::ast::InstDecl],
    ) -> Expr {
        let loc = self.loc;
        let occ = crate::tc::types::unqualify(&info.name).to_string();
        let params: Vec<String> = (0..info.nparams).map(|i| format!("a{i}")).collect();
        let list = |xs: Vec<Expr>| Expr::List(xs, loc);
        // A parameter's kind from its uses in the methods and superclasses.
        let used = |i: u32| {
            let in_methods = info.methods.iter().map(|(_, sch)| {
                gen_arity(&sch.ty, i).max(sch.preds.iter().flat_map(|p| p.args.iter()).map(|a| gen_arity(a, i)).max().unwrap_or(0))
            });
            let in_supers = info.supers.iter().flat_map(|p| p.args.iter()).map(|a| gen_arity(a, i));
            in_methods.chain(in_supers).max().unwrap_or(0)
        };
        let tvs = params
            .iter()
            .enumerate()
            .map(|(i, n)| app(app(app(self.syn("KindedTV"), self.mk_name(n)), self.syn("BndrReq")), self.arity_kind(used(i as u32))))
            .collect();
        let supers = info.supers.iter().map(|p| self.tc_pred(p, &params)).collect();
        let fundeps = info
            .fundeps
            .iter()
            .map(|(from, to)| {
                let names = |is: &Vec<usize>| list(is.iter().map(|&i| self.mk_name(&params[i])).collect());
                app(app(self.syn("FunDep"), names(from)), names(to))
            })
            .collect();
        // Each method's type as the class declares it: the class's variables free, the method's
        // own quantified with its own context (the class predicate left out).
        let sigs = info
            .methods
            .iter()
            .map(|(m, sch)| {
                let own: Vec<String> = (info.nparams..sch.nvars)
                    .map(|i| sch.names.get(i as usize).cloned().unwrap_or_else(|| format!("m{i}")))
                    .collect();
                let names: Vec<String> = params.iter().cloned().chain(own.iter().cloned()).collect();
                let body = self.tc_ty(&sch.ty, &names);
                let ctx: Vec<Expr> = sch.preds.iter().skip(1).map(|p| self.tc_pred(p, &names)).collect();
                let ty = if own.is_empty() && ctx.is_empty() {
                    body
                } else {
                    let binders = own
                        .iter()
                        .enumerate()
                        .map(|(k, n)| {
                            let i = info.nparams + k as u32;
                            let arity = gen_arity(&sch.ty, i).max(sch.preds.iter().flat_map(|p| p.args.iter()).map(|a| gen_arity(a, i)).max().unwrap_or(0));
                            app(app(app(self.syn("KindedTV"), self.mk_name(n)), self.syn("SpecifiedSpec")), self.arity_kind(arity))
                        })
                        .collect();
                    app(app(app(self.syn("ForallT"), list(binders)), list(ctx)), body)
                };
                app(app(self.syn("SigD"), self.global_name(false, m)), ty)
            })
            .collect();
        let class_name = self.own(true, &occ);
        let dec = app(app(app(app(app(self.syn("ClassD"), list(supers)), class_name), list(tvs)), list(fundeps)), list(sigs));
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let mut instances: Vec<Expr> = insts
            .iter()
            .map(|inst| {
                let names: Vec<String> = (0..inst.nvars).map(|i| format!("t{i}")).collect();
                let head = inst
                    .head
                    .iter()
                    .fold(app(self.syn("ConT"), self.own(true, &occ)), |acc, h| app(app(self.syn("AppT"), acc), self.tc_ty(h, &names)));
                let ctx = inst.ctx.iter().map(|p| self.tc_pred(p, &names)).collect();
                app(app(app(app(self.syn("InstanceD"), nothing.clone()), list(ctx)), head), list(Vec::new()))
            })
            .collect();
        // Instances declared earlier in the same module (including by earlier declaration splices)
        // are not yet in `checker.env.instances`; include them so `reifyInstances` observes them.
        let r_local = Reify { loc, module: module.to_string(), renamed: false };
        for id in local_insts {
            let mut h = &id.head;
            let mut args = Vec::new();
            while let Type::App(f, a) = h {
                args.push(a.as_ref());
                h = f;
            }
            if !matches!(h, Type::Con(q, _) if q.name == occ) {
                continue;
            }
            args.reverse();
            let head = args
                .into_iter()
                .fold(app(self.syn("ConT"), self.own(true, &occ)), |acc, a| app(app(self.syn("AppT"), acc), r_local.ty(a)));
            let ctx: Vec<Expr> = id.context.iter().map(|p| r_local.ty(p)).collect();
            instances.push(app(app(app(app(self.syn("InstanceD"), nothing.clone()), list(ctx)), head), list(Vec::new())));
        }
        let info_e = app(app(self.syn("ClassI"), dec), list(instances));
        Expr::Tuple(vec![Some(self.str(module)), Some(self.str(&occ)), Some(info_e)], loc)
    }

    fn local_class_entry(
        &self,
        cd: &ClassDecl,
        local_insts: &[InstDecl],
        module: &str,
        out: &mut Vec<Expr>,
    ) {
        let loc = self.loc;
        let list = |xs: Vec<Expr>| Expr::List(xs, loc);
        let supers: Vec<Expr> = cd.context.iter().map(|p| self.ty(p)).collect();
        let tvs: Vec<Expr> = cd
            .tyvars
            .iter()
            .map(|tv| {
                let k = match &tv.kind {
                    Some(k) => self.kind_ty(k),
                    None => self.syn("StarT"),
                };
                app(app(app(self.syn("KindedTV"), self.mk_name(&tv.name)), self.syn("BndrReq")), k)
            })
            .collect();
        let fundeps: Vec<Expr> = cd
            .fundeps
            .iter()
            .map(|(from, to)| {
                let names = |ns: &Vec<String>| list(ns.iter().map(|n| self.mk_name(n)).collect());
                app(app(self.syn("FunDep"), names(from)), names(to))
            })
            .collect();
        let mut sigs = Vec::new();
        for d in &cd.decls {
            if let Decl::Sig { names, ty, .. } = d {
                for mname in names {
                    sigs.push(app(app(self.syn("SigD"), self.own(false, mname)), self.ty(ty)));
                }
            }
        }
        let class_name = self.own(true, &cd.name);
        let dec = app(
            app(app(app(app(self.syn("ClassD"), list(supers)), class_name), list(tvs)), list(fundeps)),
            list(sigs),
        );
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let mut instances = Vec::new();
        for id in local_insts {
            let mut h = &id.head;
            let mut args = Vec::new();
            while let Type::App(f, a) = h {
                args.push(a.as_ref());
                h = f;
            }
            if !matches!(h, Type::Con(q, _) if q.name == cd.name && q.qual.as_deref().is_none_or(|m| m == module)) {
                continue;
            }
            args.reverse();
            let head = args
                .into_iter()
                .fold(app(self.syn("ConT"), self.own(true, &cd.name)), |acc, a| {
                    app(app(self.syn("AppT"), acc), self.ty(a))
                });
            let ctx: Vec<Expr> = id.context.iter().map(|p| self.ty(p)).collect();
            instances.push(app(
                app(app(app(self.syn("InstanceD"), nothing.clone()), list(ctx)), head),
                list(Vec::new()),
            ));
        }
        let info_e = app(app(self.syn("ClassI"), dec), list(instances));
        out.push(Expr::Tuple(vec![Some(self.str(module)), Some(self.str(&cd.name)), Some(info_e)], loc));
    }
}

pub fn reify_values_module(values: &[(String, String, &crate::tc::types::Scheme)], name: &str, loc: Loc) -> Module {
    let mut entries = Vec::new();
    for (def_mod, occ, scheme) in values {
        let r = Reify { loc, module: def_mod.clone(), renamed: true };
        let ty = r.scheme(scheme);
        let nothing = Expr::Con(QName { qual: Some("%G:GHC.Internal.Maybe".into()), name: "Nothing".into() }, loc);
        let info = app(app(app(r.syn("VarI"), r.own(false, occ)), ty), nothing);
        entries.push(Expr::Tuple(vec![Some(r.str(def_mod)), Some(r.str(occ)), Some(info)], loc));
    }
    let set = app(
        app(th_var("GHC.Internal.IORef", "writeIORef", loc), th_var("GHC.Internal.TH.Syntax", "hscReifyValues", loc)),
        Expr::List(entries, loc),
    );
    let unit = Type::Con(QName { qual: Some("%G:Builtin".into()), name: "()".into() }, loc);
    let io_unit = Type::App(Box::new(Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "IO".into() }, loc)), Box::new(unit.clone()));
    let body = Expr::Sig(Box::new(app(th_var("GHC.Internal.IO.Unsafe", "unsafePerformIO", loc), set.clone())), unit, loc);
    let fun = |name: &str, body: Expr| Decl::Fun {
        name: name.into(),
        clauses: vec![Clause { pats: Vec::new(), rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc, end: loc }],
        loc,
    };
    let decls = vec![fun(REIFY_VALUES, body), fun(REIFY_VALUES_IO, Expr::Sig(Box::new(set), io_unit, loc))];
    Module { name: name.to_string(), exports: None, export_locs: Vec::new(), imports: Vec::new(), decls, kind_annotations: Vec::new(), erased_types: Vec::new(), loc, rules: Vec::new(), has_rules: false, inlines: Vec::new(), visible_cons: None, deprecations: Vec::new() }
}

/// The binding of `reify_values_module`.
pub const REIFY_VALUES: &str = "hscSetReifyValues";
/// Its action, for a native run of the splices.
pub const REIFY_VALUES_IO: &str = "hscSetReifyValuesIO";

impl Reify {
    /// A checked type scheme as a TH `Type`: `forall a b. ctx => t`, its variables at kind
    /// `Type`, as GHC reifies a function's type.
    fn scheme(&self, s: &crate::tc::types::Scheme) -> Expr {
        let loc = self.loc;
        let names: Vec<String> = (0..s.nvars as usize).map(|i| s.names.get(i).cloned().unwrap_or_else(|| format!("t{i}"))).collect();
        let body = self.tc_ty(&s.ty, &names);
        if s.nvars == 0 && s.preds.is_empty() {
            return body;
        }
        let tvs = names
            .iter()
            .map(|n| app(app(app(self.syn("KindedTV"), self.mk_name(n)), self.syn("SpecifiedSpec")), self.syn("StarT")))
            .collect();
        let cxt = s.preds.iter().map(|p| self.tc_pred(p, &names)).collect();
        app(app(app(self.syn("ForallT"), Expr::List(tvs, loc)), Expr::List(cxt, loc)), body)
    }

    fn tc_pred(&self, p: &crate::tc::types::Pred, names: &[String]) -> Expr {
        let head = app(self.syn("ConT"), self.global_name(true, &p.class));
        p.args.iter().fold(head, |acc, a| app(app(self.syn("AppT"), acc), self.tc_ty(a, names)))
    }

    fn global_name(&self, is_type: bool, key: &str) -> Expr {
        let occ = crate::tc::types::unqualify(key);
        let module = key[..key.len() - occ.len()].trim_end_matches('.');
        Expr::NameQuote(is_type, QName { qual: Some(format!("%G:{module}")), name: occ.into() }, self.loc)
    }

    fn tc_ty(&self, t: &crate::tc::types::Ty, names: &[String]) -> Expr {
        use crate::tc::types::Ty;
        let loc = self.loc;
        let appt = |f: Expr, a: Expr| app(app(self.syn("AppT"), f), a);
        if let Some((inner, kind)) = t.as_kind_sig() {
            return app(app(self.syn("SigT"), self.tc_ty(inner, names)), self.tc_ty(kind, names));
        }
        match t {
            Ty::Con(c) => match c.as_str() {
                crate::tc::types::ARROW => self.syn("ArrowT"),
                crate::tc::types::FUN => self.syn("MulArrowT"),
                crate::tc::types::LIST => self.syn("ListT"),
                "Builtin.()" => app(self.syn("TupleT"), Expr::Lit(Lit::Int("0".into()), loc)),
                n if n.starts_with("Builtin.(,") => app(self.syn("TupleT"), Expr::Lit(Lit::Int((n.len() - "Builtin.(".len()).to_string()), loc)),
                "Builtin.'[]" => self.syn("PromotedNilT"),
                "Builtin.':" => self.syn("PromotedConsT"),
                "Builtin.'()" => app(self.syn("PromotedTupleT"), Expr::Lit(Lit::Int("0".into()), loc)),
                n if n.starts_with("Builtin.'(,") => {
                    app(self.syn("PromotedTupleT"), Expr::Lit(Lit::Int((n.len() - "Builtin.'(".len()).to_string()), loc))
                }
                "*" | "Builtin.*" => self.syn("StarT"),
                "Builtin.Constraint" => self.syn("ConstraintT"),
                n if n.starts_with('#') => {
                    let rest = &n[1..];
                    if !rest.is_empty() && rest.bytes().all(|b| b.is_ascii_digit()) {
                        app(self.syn("LitT"), app(self.syn("NumTyLit"), Expr::Lit(Lit::Int(rest.into()), loc)))
                    } else if rest.len() >= 2 && rest.starts_with('"') && rest.ends_with('"') {
                        app(self.syn("LitT"), app(self.syn("StrTyLit"), self.str(&rest[1..rest.len() - 1])))
                    } else {
                        self.syn("WildCardT")
                    }
                }
                n if n.contains('.') => {
                    let occ = crate::tc::types::unqualify(n);
                    if let Some(bare) = occ.strip_prefix('\'') {
                        let module = n[..n.len() - occ.len()].trim_end_matches('.');
                        app(self.syn("PromotedT"), Expr::NameQuote(false, QName { qual: Some(format!("%G:{module}")), name: bare.into() }, loc))
                    } else {
                        app(self.syn("ConT"), self.global_name(true, n))
                    }
                }
                _ => self.syn("WildCardT"),
            },
            Ty::App(f, a) => appt(self.tc_ty(f, names), self.tc_ty(a, names)),
            Ty::Gen(i) => app(self.syn("VarT"), self.mk_name(names.get(*i as usize).map_or("t", String::as_str))),
            Ty::Skol(_, n) => app(self.syn("VarT"), self.mk_name(n)),
            _ => self.syn("WildCardT"),
        }
    }

    fn tc_kind(&self, k: &crate::tc::kinds::Kind) -> Expr {
        use crate::tc::kinds::Kind;
        let loc = self.loc;
        let appt = |f: Expr, a: Expr| app(app(self.syn("AppT"), f), a);
        match k {
            Kind::Star | Kind::Meta(_) => self.syn("StarT"),
            Kind::Arr(a, b) => appt(appt(self.syn("ArrowT"), self.tc_kind(a)), self.tc_kind(b)),
            Kind::App(f, a) => appt(self.tc_kind(f), self.tc_kind(a)),
            Kind::Forall(_, b) => self.tc_kind(b),
            Kind::Gen(i) | Kind::Bound(i) => app(self.syn("VarT"), self.mk_name(&format!("k{i}"))),
            Kind::Con(c) => match c.as_str() {
                "*" | "Type" | "GHC.Types.Type" | "GHC.Internal.Types.Type" => self.syn("StarT"),
                "Constraint" | "GHC.Types.Constraint" | "GHC.Internal.Types.Constraint" => self.syn("ConstraintT"),
                crate::tc::types::ARROW => self.syn("ArrowT"),
                crate::tc::types::LIST => self.syn("ListT"),
                "Builtin.()" => app(self.syn("TupleT"), Expr::Lit(Lit::Int("0".into()), loc)),
                n if n.starts_with("Builtin.(,") => app(self.syn("TupleT"), Expr::Lit(Lit::Int((n.len() - "Builtin.(".len()).to_string()), loc)),
                "Builtin.'[]" => self.syn("PromotedNilT"),
                "Builtin.':" => self.syn("PromotedConsT"),
                "Builtin.'()" => app(self.syn("PromotedTupleT"), Expr::Lit(Lit::Int("0".into()), loc)),
                n if n.starts_with("Builtin.'(,") => {
                    app(self.syn("PromotedTupleT"), Expr::Lit(Lit::Int((n.len() - "Builtin.'(".len()).to_string()), loc))
                }
                n if n.starts_with("Builtin.") => self.syn("StarT"),
                n if n.contains('.') => {
                    let occ = crate::tc::types::unqualify(n);
                    if let Some(bare) = occ.strip_prefix('\'') {
                        let module = n[..n.len() - occ.len()].trim_end_matches('.');
                        app(self.syn("PromotedT"), Expr::NameQuote(false, QName { qual: Some(format!("%G:{module}")), name: bare.into() }, loc))
                    } else {
                        app(self.syn("ConT"), self.global_name(true, n))
                    }
                }
                _ => self.syn("StarT"),
            },
        }
    }
}

// ----- splices run natively ----------------------------------------------------------------

/// The entry of a native program that runs a splice module's splices (those the interpreter's
/// budget does not allow): it sets the reify table of values (`pre_io`), forces every splice's
/// Q actions, runs registered module finalizers, then prints each splice's result and any
/// `addTopDecls` declarations in order, under the top handler.
pub fn native_splice_main(module: &str, count: usize, pre_io: Option<String>) -> crate::core::Core {
    use crate::core::Core::{App, Var};
    let then = |a: crate::core::Core, b: crate::core::Core| App(Box::new(App(Box::new(Var("GHC.Internal.Base.thenIO".into())), Box::new(a))), Box::new(b));
    let mut actions: Vec<crate::core::Core> = pre_io.into_iter().map(Var).collect();
    actions.extend((0..count).map(|i| Var(format!("{module}.{}", forcer(i)))));
    actions.push(Var(format!("{module}.{RUN_FINALIZERS_IO}")));
    actions.extend((0..count).map(|i| Var(format!("{module}.{}", printer(i)))));
    actions.push(Var(format!("{module}.{PRINT_TOP_DECLS}")));
    let last = actions.pop().unwrap_or_else(|| App(Box::new(Var("GHC.Internal.Base.returnIO".into())), Box::new(crate::core::Core::Con("Builtin.()".into(), vec![]))));
    let body = actions.into_iter().rev().fold(last, |acc, a| then(a, acc));
    let run_main = App(Box::new(Var("GHC.Internal.TopHandler.runMainIO".into())), Box::new(body));
    then(run_main, Var("GHC.Internal.TopHandler.flushStdHandles".into()))
}

/// The roots a native splice program needs besides `native_splice_main`'s.
pub fn native_splice_roots(module: &str, count: usize) -> Vec<String> {
    let mut roots: Vec<String> = (0..count).map(|i| format!("{module}.{}", forcer(i))).collect();
    roots.push(format!("{module}.{RUN_FINALIZERS_IO}"));
    roots.extend((0..count).map(|i| format!("{module}.{}", printer(i))));
    roots.push(format!("{module}.{PRINT_TOP_DECLS}"));
    roots
}

/// A serialised value (`hscSerialize`) as an interpreter value, for `Conv`.
struct Reader<'a> {
    s: &'a [u8],
    pos: usize,
}

fn intern(name: &str) -> &'static str {
    use std::sync::Mutex;
    static NAMES: Mutex<Option<std::collections::HashMap<String, &'static str>>> = Mutex::new(None);
    let mut g = NAMES.lock().unwrap_or_else(|e| e.into_inner());
    let map = g.get_or_insert_with(Default::default);
    if let Some(n) = map.get(name) {
        return n;
    }
    let leaked: &'static str = Box::leak(name.to_string().into_boxed_str());
    map.insert(name.to_string(), leaked);
    leaked
}

impl Reader<'_> {
    fn skip_spaces(&mut self) {
        while self.pos < self.s.len() && self.s[self.pos] == b' ' {
            self.pos += 1;
        }
    }

    fn number(&mut self) -> String {
        let start = self.pos;
        while self.pos < self.s.len() && (self.s[self.pos] == b'-' || self.s[self.pos].is_ascii_digit()) {
            self.pos += 1;
        }
        String::from_utf8_lossy(&self.s[start..self.pos]).to_string()
    }

    fn cell(v: Value) -> crate::interp::Cell {
        std::rc::Rc::new(std::cell::RefCell::new(crate::interp::Thunk::Done(v)))
    }

    fn value(&mut self) -> CR<Value> {
        self.skip_spaces();
        let bad = || "internal: malformed splice output".to_string();
        match self.s.get(self.pos) {
            Some(b'#') => {
                self.pos += 1;
                let n = self.number();
                Ok(Value::Char(n.parse().map_err(|_| bad())?))
            }
            Some(b'%') => {
                self.pos += 1;
                let n = self.number();
                Ok(match n.parse::<i64>() {
                    Ok(i) => Value::Int(i),
                    Err(_) => Value::Integer(std::rc::Rc::new(crate::interp::bigint::BigInt::parse(&n).ok_or_else(bad)?)),
                })
            }
            Some(b'~') => {
                self.pos += 1;
                let num = self.number();
                self.pos += 1;
                let den = self.number();
                let (a, b): (f64, f64) = (num.parse().map_err(|_| bad())?, den.parse().map_err(|_| bad())?);
                Ok(Value::Double(a / b))
            }
            Some(b'=') => {
                self.pos += 1;
                let bits: u64 = self.number().parse().map_err(|_| bad())?;
                Ok(Value::Double(f64::from_bits(bits)))
            }
            Some(b'@') => {
                self.pos += 1;
                let end = self.s[self.pos..].iter().position(|&b| b == b'@').ok_or_else(bad)? + self.pos;
                let text = String::from_utf8_lossy(&self.s[self.pos..end]).to_string();
                self.pos = end + 1;
                let bytes: Vec<u8> = if text.is_empty() { Vec::new() } else { text.split(',').map(|c| c.parse().map_err(|_| bad())).collect::<CR<_>>()? };
                Ok(Value::byte_array(bytes, false))
            }
            Some(b'"') => {
                self.pos += 1;
                let end = self.s[self.pos..].iter().position(|&b| b == b'"').ok_or_else(bad)? + self.pos;
                let text = String::from_utf8_lossy(&self.s[self.pos..end]).to_string();
                self.pos = end + 1;
                let codes: Vec<u32> = if text.is_empty() { Vec::new() } else { text.split(',').map(|c| c.parse().map_err(|_| bad())).collect::<CR<_>>()? };
                let mut list = Value::Con(std::rc::Rc::new(crate::interp::ConVal { name: "[]", args: Vec::new() }));
                for c in codes.into_iter().rev() {
                    list = Value::Con(std::rc::Rc::new(crate::interp::ConVal { name: ":", args: vec![Self::cell(Value::Char(c)), Self::cell(list)] }));
                }
                Ok(list)
            }
            Some(b'(') => {
                self.pos += 1;
                let start = self.pos;
                // A constructor's name runs to the space or parenthesis after it; `(:)`, `(,)`
                // and `()` are names with parentheses.
                let mut depth = 0i32;
                while self.pos < self.s.len() {
                    match self.s[self.pos] {
                        b'(' => depth += 1,
                        b')' if depth > 0 => depth -= 1,
                        b' ' | b')' if depth == 0 => break,
                        _ => {}
                    }
                    self.pos += 1;
                }
                let raw = String::from_utf8_lossy(&self.s[start..self.pos]).to_string();
                let name = match raw.as_str() {
                    "(:)" => ":".to_string(),
                    _ => raw,
                };
                let mut args = Vec::new();
                loop {
                    self.skip_spaces();
                    match self.s.get(self.pos) {
                        Some(b')') => {
                            self.pos += 1;
                            break;
                        }
                        Some(_) => args.push(self.value()?),
                        None => return Err(bad()),
                    }
                }
                // The interpreter has no newtype constructors.
                if matches!(name.as_str(), "OccName" | "ModName" | "PkgName") && args.len() == 1 {
                    return Ok(args.pop().unwrap_or(Value::Int(0)));
                }
                Ok(Value::Con(std::rc::Rc::new(crate::interp::ConVal { name: intern(&name), args: args.into_iter().map(Self::cell).collect() })))
            }
            _ => Err(bad()),
        }
    }
}

/// The last `count` serialised result lines of a native splice program.
pub fn native_splice_lines(out: &str, count: usize) -> CR<Vec<String>> {
    let lines: Vec<&str> = out.lines().collect();
    if lines.len() < count {
        return Err(format!("internal: the splice program printed {} results of {count}", lines.len()));
    }
    Ok(lines[lines.len() - count..].iter().map(|s| (*s).to_string()).collect())
}

/// Converts the output of a native splice program: one serialised result per line.
fn native_lines(out: &str, count: usize) -> CR<Vec<crate::interp::Cell>> {
    native_splice_lines(out, count)?
        .iter()
        .map(|l| Reader { s: l.as_bytes(), pos: 0 }.value().map(Reader::cell))
        .collect()
}

/// The expression/pattern splice results, `addTopDecls` declarations, and optional recorded lines
/// a native splice program produced.
pub fn native_results(out: &str, kinds: &[SpliceKind], locs: Vec<Loc>) -> Result<(Vec<SpliceResult>, Vec<Decl>, Option<Vec<String>>), String> {
    let lines = native_splice_lines(out, locs.len() + 1)?;
    let cells: Vec<crate::interp::Cell> = lines
        .iter()
        .map(|l| Reader { s: l.as_bytes(), pos: 0 }.value().map(Reader::cell))
        .collect::<CR<_>>()?;
    let rt = Runtime::new(Vec::new(), "hsc-splice".into());
    let first_loc = locs.first().copied().unwrap_or_default();
    let mut results = Vec::with_capacity(locs.len());
    for ((c, &kind), loc) in cells[..locs.len()].iter().zip(kinds).zip(locs) {
        let conv = Conv { rt: &rt, loc };
        match kind {
            SpliceKind::Exp => results.push(SpliceResult::Exp(conv.exp(c)?)),
            SpliceKind::Pat => results.push(SpliceResult::Pat(conv.pat(c)?)),
            SpliceKind::Type => results.push(SpliceResult::Type(conv.ty(c)?)),
            SpliceKind::Dec => return Err("internal: declaration splice in expression splice batch".into()),
        }
    }
    let added = Conv { rt: &rt, loc: first_loc }.top_decs(&cells[cells.len() - 1])?;
    let recs = if added.is_empty() && kinds.iter().all(|k| *k == SpliceKind::Exp) {
        Some(lines[..lines.len() - 1].to_vec())
    } else {
        None
    };
    Ok((results, added, recs))
}

/// The declarations a native declaration-splice program produced (including `addTopDecls`),
/// plus optional recorded lines when no `addTopDecls` were emitted.
pub fn native_decs(out: &str, locs: Vec<Loc>) -> Result<(Vec<Decl>, Option<Vec<String>>), String> {
    let lines = native_splice_lines(out, locs.len() + 1)?;
    let cells: Vec<crate::interp::Cell> = lines
        .iter()
        .map(|l| Reader { s: l.as_bytes(), pos: 0 }.value().map(Reader::cell))
        .collect::<CR<_>>()?;
    let rt = Runtime::new(Vec::new(), "hsc-splice".into());
    let first_loc = locs.first().copied().unwrap_or_default();
    let mut decls = Vec::new();
    for (c, loc) in cells[..locs.len()].iter().zip(locs) {
        decls.extend(Conv { rt: &rt, loc }.top_decs(c)?);
    }
    let added = Conv { rt: &rt, loc: first_loc }.top_decs(&cells[cells.len() - 1])?;
    let recs = if added.is_empty() { Some(lines[..lines.len() - 1].to_vec()) } else { None };
    decls.extend(added);
    Ok((decls, recs))
}

/// Replays recorded expression splice lines from an interface file.
pub fn replay_exps(out: &str, locs: Vec<Loc>) -> Result<Vec<SpliceResult>, String> {
    let cells = native_lines(out, locs.len())?;
    let rt = Runtime::new(Vec::new(), "hsc-splice".into());
    cells.iter().zip(locs).map(|(c, loc)| Conv { rt: &rt, loc }.exp(c).map(SpliceResult::Exp)).collect()
}

/// Replays a single recorded declaration splice line from an interface file.
pub fn replay_decs(line: &str, loc: Loc) -> Result<Vec<Decl>, String> {
    let cell = Reader::cell(Reader { s: line.as_bytes(), pos: 0 }.value()?);
    let rt = Runtime::new(Vec::new(), "hsc-splice".into());
    Conv { rt: &rt, loc }.top_decs(&cell)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tc::env::{FamEqn, FamilyInfo};
    use crate::tc::kinds::Kind;
    use crate::tc::types::Ty;

    fn split_expr_apps(mut e: &Expr) -> (&Expr, Vec<&Expr>) {
        let mut args = Vec::new();
        while let Expr::App(f, a) = e {
            args.push(a.as_ref());
            e = f.as_ref();
        }
        args.reverse();
        (e, args)
    }

    fn con_name(e: &Expr) -> Option<&str> {
        match e {
            Expr::Con(q, _) => Some(q.name.as_str()),
            _ => None,
        }
    }

    fn str_lit(e: &Expr) -> Option<&str> {
        match e {
            Expr::Lit(Lit::Str(s), _) => Some(s.as_str()),
            _ => None,
        }
    }

    #[test]
    fn reify_table_emits_local_closed_and_open_type_families() {
        let loc = Loc::default();
        let a_bind = TyVarBind { name: "a".into(), kind: None, inferred: false };
        let decls = vec![
            Decl::TypeFamily {
                name: "Mapped".into(),
                params: vec![a_bind.clone()],
                result_kind: None,
                equations: Some(vec![
                    TypeEquation {
                        args: vec![Type::Con(QName::unqual("Int"), loc)],
                        erased_kind_variables: Vec::new(),
                        rhs: Type::Con(QName::unqual("Bool"), loc),
                        loc,
                    },
                    TypeEquation {
                        args: vec![Type::Var("a".into(), loc)],
                        erased_kind_variables: Vec::new(),
                        rhs: Type::Con(QName::unqual("Int"), loc),
                        loc,
                    },
                ]),
                abstract_closed: None,
                data: false,
                injective: Vec::new(),
                loc,
            },
            Decl::TypeFamily {
                name: "OpenF".into(),
                params: vec![a_bind],
                result_kind: None,
                equations: None,
                abstract_closed: None,
                data: false,
                injective: Vec::new(),
                loc,
            },
            Decl::TypeInstance {
                name: QName::unqual("OpenF"),
                equation: TypeEquation {
                    args: vec![Type::Con(QName::unqual("Int"), loc)],
                    erased_kind_variables: Vec::new(),
                    rhs: Type::Con(QName::unqual("Char"), loc),
                    loc,
                },
                loc,
            },
        ];

        let Expr::List(entries, _) = reify_table(&decls, "Main", &[], Vec::new(), loc) else {
            panic!("expected list");
        };
        assert_eq!(entries.len(), 2);

        // Closed type family: FamilyI (ClosedTypeFamilyD head [eqn1, eqn2]) []
        let Expr::Tuple(t0, _) = &entries[0] else { panic!("expected tuple") };
        assert_eq!(str_lit(t0[0].as_ref().unwrap()), Some("Main"));
        assert_eq!(str_lit(t0[1].as_ref().unwrap()), Some("Mapped"));
        let (head0, args0) = split_expr_apps(t0[2].as_ref().unwrap());
        assert_eq!(con_name(head0), Some("FamilyI"));
        let (dec_con0, dec_args0) = split_expr_apps(args0[0]);
        assert_eq!(con_name(dec_con0), Some("ClosedTypeFamilyD"));
        let Expr::List(eqns0, _) = dec_args0[1] else { panic!("expected equations list") };
        assert_eq!(eqns0.len(), 2);
        let Expr::List(insts0, _) = args0[1] else { panic!("expected instances list") };
        assert!(insts0.is_empty());

        // Open type family: FamilyI (OpenTypeFamilyD head) [TySynInstD ...]
        let Expr::Tuple(t1, _) = &entries[1] else { panic!("expected tuple") };
        assert_eq!(str_lit(t1[0].as_ref().unwrap()), Some("Main"));
        assert_eq!(str_lit(t1[1].as_ref().unwrap()), Some("OpenF"));
        let (head1, args1) = split_expr_apps(t1[2].as_ref().unwrap());
        assert_eq!(con_name(head1), Some("FamilyI"));
        let (dec_con1, _) = split_expr_apps(args1[0]);
        assert_eq!(con_name(dec_con1), Some("OpenTypeFamilyD"));
        let Expr::List(insts1, _) = args1[1] else { panic!("expected instances list") };
        assert_eq!(insts1.len(), 1);
        let (inst_con, _) = split_expr_apps(&insts1[0]);
        assert_eq!(con_name(inst_con), Some("TySynInstD"));
    }

    #[test]
    fn imported_type_family_entry_handles_closed_and_open_families() {
        let loc = Loc::default();
        let closed_info = FamilyInfo {
            arity: 1,
            data: false,
            closed: true,
            equations: vec![
                FamEqn {
                    nvars: 0,
                    args: vec![Ty::con("GHC.Types.Int")],
                    rhs: Ty::con("GHC.Types.Bool"),
                    kinds: Vec::new(),
                    default: false,
                    var_kinds: Vec::new(),
                    implicit_kinds: Vec::new(),
                },
                FamEqn {
                    nvars: 1,
                    args: vec![Ty::Gen(0)],
                    rhs: Ty::con("GHC.Types.Int"),
                    kinds: Vec::new(),
                    default: false,
                    var_kinds: Vec::new(),
                    implicit_kinds: Vec::new(),
                },
            ],
            injective: Vec::new(),
            assoc_params: None,
            assoc_class: None,
        };
        let closed_kind = crate::tc::kinds::arr(Kind::Star, Kind::Star);
        let entry = imported_type_family_entry("THLib", "Mapped", &closed_info, Some(&closed_kind), &[], "Main", loc);
        let Expr::Tuple(fields, _) = entry else { panic!("expected tuple") };
        assert_eq!(str_lit(fields[0].as_ref().unwrap()), Some("THLib"));
        assert_eq!(str_lit(fields[1].as_ref().unwrap()), Some("Mapped"));
        let (fam_con, fam_args) = split_expr_apps(fields[2].as_ref().unwrap());
        assert_eq!(con_name(fam_con), Some("FamilyI"));
        let (dec_con, dec_args) = split_expr_apps(fam_args[0]);
        assert_eq!(con_name(dec_con), Some("ClosedTypeFamilyD"));
        let Expr::List(eqns, _) = dec_args[1] else { panic!("expected eqns") };
        assert_eq!(eqns.len(), 2);
        let Expr::List(insts, _) = fam_args[1] else { panic!("expected empty insts") };
        assert!(insts.is_empty());

        // Open family with default equation (filtered), injectivity, non-Star result kind, and a local instance.
        let open_info = FamilyInfo {
            arity: 1,
            data: false,
            closed: false,
            equations: vec![
                FamEqn {
                    nvars: 0,
                    args: vec![Ty::con("GHC.Types.Int")],
                    rhs: Ty::con("GHC.Types.Bool"),
                    kinds: Vec::new(),
                    default: false,
                    var_kinds: Vec::new(),
                    implicit_kinds: Vec::new(),
                },
                FamEqn {
                    nvars: 1,
                    args: vec![Ty::Gen(0)],
                    rhs: Ty::con("GHC.Types.Int"),
                    kinds: Vec::new(),
                    default: true,
                    var_kinds: Vec::new(),
                    implicit_kinds: Vec::new(),
                },
            ],
            injective: vec![0],
            assoc_params: None,
            assoc_class: None,
        };
        let local_eq = TypeEquation {
            args: vec![Type::Con(QName::unqual("Char"), loc)],
            erased_kind_variables: Vec::new(),
            rhs: Type::Con(QName::unqual("Int"), loc),
            loc,
        };
        let open_kind = crate::tc::kinds::arr(Kind::Star, Kind::Con("GHC.Types.Constraint".into()));
        let open_entry = imported_type_family_entry("THLib", "OpenF", &open_info, Some(&open_kind), &[&local_eq], "Main", loc);
        let Expr::Tuple(ofields, _) = open_entry else { panic!("expected tuple") };
        let (ofam_con, ofam_args) = split_expr_apps(ofields[2].as_ref().unwrap());
        assert_eq!(con_name(ofam_con), Some("FamilyI"));
        let (odec_con, odec_args) = split_expr_apps(ofam_args[0]);
        assert_eq!(con_name(odec_con), Some("OpenTypeFamilyD"));
        let (tfh_con, tfh_args) = split_expr_apps(odec_args[0]);
        assert_eq!(con_name(tfh_con), Some("TypeFamilyHead"));
        assert_eq!(con_name(split_expr_apps(tfh_args[2]).0), Some("TyVarSig"));
        assert_eq!(con_name(split_expr_apps(tfh_args[3]).0), Some("Just"));
        let Expr::List(oinsts, _) = ofam_args[1] else { panic!("expected insts") };
        assert_eq!(oinsts.len(), 2);
    }

    #[test]
    fn list_e_of_char_lits_converts_to_string_literal() {
        let loc = Loc::default();
        let out = [
            "(ListE ((:) (LitE (CharL #82)) ((:) (LitE (CharL #83)) ((:) (LitE (CharL #65)) ([])))))",
            "(ListE ([]))",
            "(ListE ((:) (ParensE (LitE (CharL #97))) ([])))",
            "(ListE ((:) (LitE (CharL #97)) ((:) (LitE (IntegerL %1)) ([]))))",
        ]
        .join("\n");
        let results = replay_exps(&out, vec![loc; 4]).expect("replay_exps failed");
        assert_eq!(results.len(), 4);

        // Non-empty ListE of direct CharL literals becomes a string literal (GHC ThToHs behaviour).
        let SpliceResult::Exp(ref e0) = results[0] else { panic!("expected Exp") };
        assert_eq!(str_lit(e0), Some("RSA"));

        // Empty ListE stays an empty list (polymorphic `[a]`, not `""`).
        let SpliceResult::Exp(Expr::List(ref e1, _)) = results[1] else {
            panic!("expected empty Expr::List");
        };
        assert!(e1.is_empty());

        // Parenthesized CharL element keeps the expression as a list.
        let SpliceResult::Exp(Expr::List(ref e2, _)) = results[2] else {
            panic!("expected Expr::List for parenthesized CharL");
        };
        assert_eq!(e2.len(), 1);

        // Mixed literal list stays Expr::List.
        let SpliceResult::Exp(Expr::List(ref e3, _)) = results[3] else {
            panic!("expected Expr::List for mixed list");
        };
        assert_eq!(e3.len(), 2);
    }
}

