//! Haskell `Arrows` notation (`proc pat -> cmd`) parsing and desugaring.
//!
//! Follows Ross Paterson's standard translation ("A New Notation for Arrows", ICFP 2001)
//! into `Control.Arrow` combinators (`arr`, `first`, `(>>>)`, `(|||)`, `app`, `loop`),
//! referenced directly via `%G:` global names so `Arrows` works even without importing
//! `Control.Arrow` explicitly (matching GHC).

use std::collections::HashSet;

use super::{group_binds, PResult, ParseError, Parser};
use crate::rename::pat_vars;
use crate::syntax::ast::*;
use crate::syntax::token::{Kw, ROp, Tok};

#[derive(Clone, Debug)]
enum Cmd {
    /// `arrow -< arg` (`higher_order = false`) or `arrow -<< arg` (`higher_order = true`),
    /// as well as the flipped forms `arg >- arrow` and `arg >>- arrow`.
    ArrApp {
        arrow: Expr,
        arg: Expr,
        higher_order: bool,
        loc: Loc,
    },
    /// `do { stmts }`
    Do(Vec<CmdStmt>, Loc),
    /// `let { decls } in cmd`
    Let(Vec<Decl>, Box<Cmd>, Loc),
    /// `if cond then c1 else c2`
    If(Expr, Box<Cmd>, Box<Cmd>, Loc),
    /// `if | g1 -> c1 | g2 -> c2` (MultiWayIf)
    MultiIf(Vec<(Vec<Stmt>, Cmd)>, Loc),
    /// `case scrut of { alts }`
    Case(Expr, Vec<CmdAlt>, Loc),
    /// `\ p1 .. pn -> cmd`
    Lam(Vec<Pat>, Box<Cmd>, Loc),
    /// `\case { alts }` (LambdaCase)
    LamCase(Vec<CmdAlt>, Loc),
    /// `cmd arg` (command application)
    App(Box<Cmd>, Expr),
    /// `(| op c1 .. cn |)` (banana brackets / arrow form)
    Form(Expr, Vec<Cmd>, Loc),
}

#[derive(Clone, Debug)]
enum CmdStmt {
    Bind { pat: Pat, cmd: Cmd, loc: Loc },
    Let { decls: Vec<Decl>, loc: Loc },
    Cmd { cmd: Cmd, loc: Loc },
    Rec { stmts: Vec<CmdStmt>, loc: Loc },
}

#[derive(Clone, Debug)]
struct CmdAlt {
    pat: Pat,
    body: CmdBody,
    wheres: Vec<Decl>,
    loc: Loc,
}

#[derive(Clone, Debug)]
enum CmdBody {
    Plain(Cmd),
    Guarded(Vec<(Vec<Stmt>, Cmd)>),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ArrowTail {
    /// `e -< arg`
    LeftFirstOrder,
    /// `e -<< arg`
    LeftHigherOrder,
    /// `arg >- e`
    RightFirstOrder,
    /// `arg >>- e`
    RightHigherOrder,
}

impl Parser {
    /// Parses `proc pat -> cmd` after confirming `proc` is at the cursor.
    pub(super) fn proc_expr(&mut self, loc: Loc) -> PResult<Expr> {
        self.bump(); // consume `proc`
        let pat_expr = self.infix_expr()?;
        let pat = self.expr_to_pat(pat_expr)?;
        self.expect_res(ROp::RArrow)?;
        let cmd = self.cmd()?;
        Ok(desugar_proc(pat, cmd, loc))
    }

    fn peek_arrow_tail(&self) -> Option<ArrowTail> {
        if !self.real() {
            return None;
        }
        match self.tok() {
            Tok::VarSym(s) => match s.as_str() {
                "-<" => Some(ArrowTail::LeftFirstOrder),
                "-<<" => Some(ArrowTail::LeftHigherOrder),
                ">-" => Some(ArrowTail::RightFirstOrder),
                ">>-" => Some(ArrowTail::RightHigherOrder),
                _ => None,
            },
            _ => None,
        }
    }

    fn at_banana_open(&self) -> bool {
        self.real()
            && *self.tok() == Tok::Special('(')
            && *self.peek_raw(1) == Tok::Res(ROp::Bar)
    }

    fn at_banana_close(&self) -> bool {
        self.real()
            && *self.tok() == Tok::Res(ROp::Bar)
            && *self.peek_raw(1) == Tok::Special(')')
    }

    /// Parses an arrow command.
    fn cmd(&mut self) -> PResult<Cmd> {
        let loc = self.loc();
        match self.tok().clone() {
            Tok::Kw(Kw::Do) if self.real() => {
                self.bump();
                let stmts = self.do_block(|p| p.cmd_stmt())?;
                if stmts.is_empty() {
                    return Err(ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "Empty arrow ‘do’ block".into(),
                    });
                }
                if !matches!(stmts.last(), Some(CmdStmt::Cmd { .. })) {
                    let last_loc = match stmts.last().unwrap() {
                        CmdStmt::Bind { loc, .. }
                        | CmdStmt::Let { loc, .. }
                        | CmdStmt::Cmd { loc, .. }
                        | CmdStmt::Rec { loc, .. } => *loc,
                    };
                    return Err(ParseError {
                        line: last_loc.line,
                        col: last_loc.col,
                        msg: "The last statement in an arrow ‘do’ block must be a command".into(),
                    });
                }
                Ok(Cmd::Do(stmts, loc))
            }
            Tok::Kw(Kw::Let) if self.real() => {
                self.bump();
                let decls = group_binds(self.block(|p| p.local_decl())?);
                self.expect_kw(Kw::In)?;
                let body = self.cmd()?;
                Ok(Cmd::Let(decls, Box::new(body), loc))
            }
            Tok::Kw(Kw::If) if self.real() => {
                self.bump();
                if self.at_res(ROp::Bar) {
                    self.require_ext("MultiWayIf")?;
                    let bar_col = self.loc().col;
                    let mut alts = Vec::new();
                    while self.at_res(ROp::Bar) && self.loc().col >= bar_col {
                        self.bump();
                        let conds = self.guard_stmts()?;
                        self.expect_res(ROp::RArrow)?;
                        let c = self.cmd()?;
                        alts.push((conds, c));
                    }
                    return Ok(Cmd::MultiIf(alts, loc));
                }
                let cond = self.expr()?;
                self.skip_semi_before(Kw::Then);
                self.expect_kw(Kw::Then)?;
                let t = self.cmd()?;
                self.skip_semi_before(Kw::Else);
                self.expect_kw(Kw::Else)?;
                let e = self.cmd()?;
                Ok(Cmd::If(cond, Box::new(t), Box::new(e), loc))
            }
            Tok::Kw(Kw::Case) if self.real() => {
                self.bump();
                let scrut = self.expr()?;
                self.expect_kw(Kw::Of)?;
                let alts = self.cmd_case_alternatives(loc)?;
                Ok(Cmd::Case(scrut, alts, loc))
            }
            Tok::Res(ROp::Backslash) if self.real() => {
                self.bump();
                if self.at_kw(Kw::Case) {
                    self.require_ext("LambdaCase")?;
                    self.bump();
                    let alts = self.cmd_case_alternatives(loc)?;
                    return Ok(Cmd::LamCase(alts, loc));
                }
                let mut pats = Vec::new();
                while !self.at_res(ROp::RArrow) {
                    let a = self.aexp_postfix()?;
                    pats.push(self.expr_to_pat(a)?);
                }
                self.bump();
                let body = self.cmd()?;
                Ok(Cmd::Lam(pats, Box::new(body), loc))
            }
            _ if self.at_banana_open() => {
                let c = self.banana_cmd(loc)?;
                self.cmd_app_tail(c)
            }
            _ => {
                // Could be `e -< arg` (including `(e) -< arg`), or a parenthesized command `(cmd) args`.
                let saved = self.pos_state();
                if let Ok(lhs) = self.expr() {
                    if let Some(tail) = self.peek_arrow_tail() {
                        self.bump();
                        let rhs = self.expr()?;
                        return Ok(make_arr_app(lhs, tail, rhs, loc));
                    }
                }
                self.restore_pos_state(saved);
                if self.at_special('(') {
                    self.bump();
                    let c = self.cmd()?;
                    self.expect_special(')')?;
                    return self.cmd_app_tail(c);
                }
                self.err("Expected an arrow command (‘e -< a’, ‘do’, ‘case’, ‘if’, ‘let’)")
            }
        }
    }

    fn banana_cmd(&mut self, loc: Loc) -> PResult<Cmd> {
        self.bump(); // `(`
        self.bump(); // `|`
        let op = self.aexp_postfix()?;
        let mut args = Vec::new();
        while !self.at_banana_close() {
            args.push(self.acmd()?);
        }
        self.bump(); // `|`
        self.expect_special(')')?;
        Ok(Cmd::Form(op, args, loc))
    }

    /// An atomic command inside banana brackets `(| op c1 .. cn |)`.
    fn acmd(&mut self) -> PResult<Cmd> {
        let loc = self.loc();
        if self.at_banana_open() {
            return self.banana_cmd(loc);
        }
        if self.at_special('(') {
            self.bump();
            let c = self.cmd()?;
            self.expect_special(')')?;
            return Ok(c);
        }
        self.cmd()
    }

    /// Trailing expression arguments applied to a command: `(cmd) e1 e2`.
    fn cmd_app_tail(&mut self, mut c: Cmd) -> PResult<Cmd> {
        while self.starts_aexp() {
            let arg = self.aexp_postfix()?;
            c = Cmd::App(Box::new(c), arg);
        }
        Ok(c)
    }

    fn cmd_stmt(&mut self) -> PResult<CmdStmt> {
        let loc = self.loc();
        if self.at_varid("rec") {
            self.bump();
            let stmts = self.block(|p| p.cmd_stmt())?;
            return Ok(CmdStmt::Rec { stmts, loc });
        }
        if self.at_kw(Kw::Let) {
            self.bump();
            let decls = group_binds(self.block(|p| p.local_decl())?);
            if self.at_kw(Kw::In) {
                self.bump();
                let body = self.cmd()?;
                return Ok(CmdStmt::Cmd {
                    cmd: Cmd::Let(decls, Box::new(body), loc),
                    loc,
                });
            }
            return Ok(CmdStmt::Let { decls, loc });
        }
        // Statements starting with command keywords or banana brackets cannot be `pat <- cmd`.
        if self.real()
            && (matches!(
                self.tok(),
                Tok::Kw(Kw::Do | Kw::Case | Kw::If) | Tok::Res(ROp::Backslash)
            ) || self.at_banana_open())
        {
            let cmd = self.cmd()?;
            return Ok(CmdStmt::Cmd { cmd, loc });
        }
        // Otherwise try `pat <- cmd` or `e -< arg` first; fall back to a general command (e.g. `(cmd)`).
        let saved = self.pos_state();
        if let Ok(lhs) = self.expr() {
            if self.at_res(ROp::LArrow) {
                self.bump();
                let pat = self.expr_to_pat(lhs)?;
                let cmd = self.cmd()?;
                return Ok(CmdStmt::Bind { pat, cmd, loc });
            }
            if let Some(tail) = self.peek_arrow_tail() {
                self.bump();
                let rhs = self.expr()?;
                return Ok(CmdStmt::Cmd {
                    cmd: make_arr_app(lhs, tail, rhs, loc),
                    loc,
                });
            }
        }
        self.restore_pos_state(saved);
        let cmd = self.cmd()?;
        Ok(CmdStmt::Cmd { cmd, loc })
    }

    fn cmd_case_alternatives(&mut self, loc: Loc) -> PResult<Vec<CmdAlt>> {
        let alts = self.block(|p| p.cmd_alt())?;
        if alts.is_empty() && !self.exts.is_on("EmptyCase") {
            return Err(ParseError {
                line: loc.line,
                col: loc.col,
                msg: "A case command without alternatives requires EmptyCase".into(),
            });
        }
        Ok(alts)
    }

    fn cmd_alt(&mut self) -> PResult<CmdAlt> {
        let loc = self.loc();
        let e = self.infix_expr()?;
        let pat = self.expr_to_pat(e)?;
        let (body, wheres) = self.cmd_rhs()?;
        Ok(CmdAlt {
            pat,
            body,
            wheres,
            loc,
        })
    }

    fn cmd_rhs(&mut self) -> PResult<(CmdBody, Vec<Decl>)> {
        let body = if self.at_res(ROp::Bar) {
            let mut guards = Vec::new();
            while self.at_res(ROp::Bar) {
                self.bump();
                let conds = self.guard_stmts()?;
                self.expect_res(ROp::RArrow)?;
                let c = self.cmd()?;
                guards.push((conds, c));
            }
            CmdBody::Guarded(guards)
        } else {
            self.expect_res(ROp::RArrow)?;
            CmdBody::Plain(self.cmd()?)
        };
        let wheres = if self.at_kw(Kw::Where) {
            self.bump();
            group_binds(self.block(|p| p.local_decl())?)
        } else {
            Vec::new()
        };
        Ok((body, wheres))
    }
}

fn make_arr_app(lhs: Expr, tail: ArrowTail, rhs: Expr, loc: Loc) -> Cmd {
    match tail {
        ArrowTail::LeftFirstOrder => Cmd::ArrApp {
            arrow: lhs,
            arg: rhs,
            higher_order: false,
            loc,
        },
        ArrowTail::LeftHigherOrder => Cmd::ArrApp {
            arrow: lhs,
            arg: rhs,
            higher_order: true,
            loc,
        },
        ArrowTail::RightFirstOrder => Cmd::ArrApp {
            arrow: rhs,
            arg: lhs,
            higher_order: false,
            loc,
        },
        ArrowTail::RightHigherOrder => Cmd::ArrApp {
            arrow: rhs,
            arg: lhs,
            higher_order: true,
            loc,
        },
    }
}

// ----- Desugaring ------------------------------------------------------------

fn global_var(module: &str, name: &str, loc: Loc) -> Expr {
    Expr::Var(
        QName {
            qual: Some(format!("%G:{module}")),
            name: name.into(),
        },
        loc,
    )
}

fn global_con(module: &str, name: &str, loc: Loc) -> Expr {
    Expr::Con(
        QName {
            qual: Some(format!("%G:{module}")),
            name: name.into(),
        },
        loc,
    )
}

fn app(f: Expr, a: Expr) -> Expr {
    Expr::App(Box::new(f), Box::new(a))
}

fn arr_e(f: Expr, loc: Loc) -> Expr {
    app(global_var("GHC.Internal.Control.Arrow", "arr", loc), f)
}

fn first_e(a: Expr, loc: Loc) -> Expr {
    app(global_var("GHC.Internal.Control.Arrow", "first", loc), a)
}

fn app_arrow_e(loc: Loc) -> Expr {
    global_var("GHC.Internal.Control.Arrow", "app", loc)
}

fn loop_e(a: Expr, loc: Loc) -> Expr {
    app(global_var("GHC.Internal.Control.Arrow", "loop", loc), a)
}

fn comp_e(a: Expr, b: Expr, loc: Loc) -> Expr {
    app(
        app(global_var("GHC.Internal.Control.Category", ">>>", loc), a),
        b,
    )
}

fn fanin_e(a: Expr, b: Expr, loc: Loc) -> Expr {
    app(
        app(global_var("GHC.Internal.Control.Arrow", "|||", loc), a),
        b,
    )
}

fn left_e(x: Expr, loc: Loc) -> Expr {
    app(global_con("GHC.Internal.Data.Either", "Left", loc), x)
}

fn right_e(x: Expr, loc: Loc) -> Expr {
    app(global_con("GHC.Internal.Data.Either", "Right", loc), x)
}

fn pair_e(a: Expr, b: Expr, loc: Loc) -> Expr {
    Expr::Tuple(vec![Some(a), Some(b)], loc)
}

fn pair_pat(a: Pat, b: Pat, loc: Loc) -> Pat {
    Pat::Tuple(vec![a, b], loc)
}

fn lazy_pat(p: Pat, loc: Loc) -> Pat {
    Pat::Lazy(Box::new(p), loc)
}

fn lam1(p: Pat, body: Expr, loc: Loc) -> Expr {
    Expr::Lam(vec![p], Box::new(body), loc)
}

/// Encodes a list of arrow-local variable names as a right-nested pair expression (`()` if empty).
fn env_tuple(vars: &[String], loc: Loc) -> Expr {
    match vars {
        [] => Expr::Con(QName::unqual("()"), loc),
        [v] => Expr::Var(QName::unqual(v.clone()), loc),
        [v, rest @ ..] => pair_e(
            Expr::Var(QName::unqual(v.clone()), loc),
            env_tuple(rest, loc),
            loc,
        ),
    }
}

/// Pattern matching the right-nested pair encoding of `vars`, replacing any variable in `masked`
/// with `_` (to avoid duplicate binders when a new pattern shadows an existing variable).
/// Synthetic pairs are irrefutable (`~(...)`) so unused bindings are never forced.
fn env_pat(vars: &[String], masked: &HashSet<String>, loc: Loc) -> Pat {
    if vars.iter().all(|v| masked.contains(v)) {
        return Pat::Wild(loc);
    }
    match vars {
        [] => Pat::Wild(loc),
        [v] => {
            if masked.contains(v) {
                Pat::Wild(loc)
            } else {
                Pat::Var(v.clone(), loc)
            }
        }
        [v, rest @ ..] => {
            let head = if masked.contains(v) {
                Pat::Wild(loc)
            } else {
                Pat::Var(v.clone(), loc)
            };
            let tail = env_pat(rest, masked, loc);
            lazy_pat(pair_pat(head, tail, loc), loc)
        }
    }
}

fn merge_vars(base: &[String], extra: &[String]) -> Vec<String> {
    let mut out = base.to_vec();
    for v in extra {
        if !out.contains(v) {
            out.push(v.clone());
        }
    }
    out
}

fn filter_live(vars: &[String], live: &UsedVars) -> Vec<String> {
    if live.all {
        vars.to_vec()
    } else {
        vars.iter()
            .filter(|v| live.names.contains(*v))
            .cloned()
            .collect()
    }
}

fn unique_pat_vars(p: &Pat) -> Vec<String> {
    let mut out = Vec::new();
    for (n, _) in pat_vars(p) {
        if !out.contains(&n) {
            out.push(n);
        }
    }
    out
}

fn decl_binders(decls: &[Decl]) -> Vec<String> {
    let mut out = Vec::new();
    for d in decls {
        let d = match d {
            Decl::MultBind { decl, .. } => decl.as_ref(),
            other => other,
        };
        match d {
            Decl::Fun { name, .. } => {
                if !out.contains(name) {
                    out.push(name.clone());
                }
            }
            Decl::PatBind { pat, .. } => {
                for (n, _) in pat_vars(pat) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            _ => {}
        }
    }
    out
}

fn guard_stmt_binders(stmts: &[Stmt]) -> Vec<String> {
    let mut out = Vec::new();
    for s in stmts {
        match s {
            Stmt::Bind { pat, .. } => {
                for (n, _) in pat_vars(pat) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            Stmt::Let { decls, .. } => {
                for n in decl_binders(decls) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            Stmt::Expr { .. } => {}
        }
    }
    out
}

fn cmd_stmt_binders(stmts: &[CmdStmt]) -> Vec<String> {
    let mut out = Vec::new();
    for s in stmts {
        match s {
            CmdStmt::Bind { pat, .. } => {
                for (n, _) in pat_vars(pat) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            CmdStmt::Let { decls, .. } => {
                for n in decl_binders(decls) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            CmdStmt::Rec { stmts, .. } => {
                for n in cmd_stmt_binders(stmts) {
                    if !out.contains(&n) {
                        out.push(n);
                    }
                }
            }
            CmdStmt::Cmd { .. } => {}
        }
    }
    out
}

/// Sound over-approximation of unqualified local variable names referenced inside a command.
#[derive(Default)]
struct UsedVars {
    names: HashSet<String>,
    all: bool,
}

impl UsedVars {
    fn add_qname(&mut self, q: &QName) {
        if q.qual.is_none() {
            self.names.insert(q.name.clone());
        }
    }

    fn visit_cmd(&mut self, c: &Cmd) {
        match c {
            Cmd::ArrApp { arrow, arg, .. } => {
                self.visit_expr(arrow);
                self.visit_expr(arg);
            }
            Cmd::Do(stmts, _) => self.visit_cmd_stmts(stmts),
            Cmd::Let(decls, body, _) => {
                for d in decls {
                    self.visit_decl(d);
                }
                self.visit_cmd(body);
            }
            Cmd::If(cond, t, e, _) => {
                self.visit_expr(cond);
                self.visit_cmd(t);
                self.visit_cmd(e);
            }
            Cmd::MultiIf(alts, _) => {
                for (gs, c) in alts {
                    for g in gs {
                        self.visit_stmt(g);
                    }
                    self.visit_cmd(c);
                }
            }
            Cmd::Case(scrut, alts, _) => {
                self.visit_expr(scrut);
                for alt in alts {
                    self.visit_cmd_alt(alt);
                }
            }
            Cmd::Lam(pats, body, _) => {
                for p in pats {
                    self.visit_pat(p);
                }
                self.visit_cmd(body);
            }
            Cmd::LamCase(alts, _) => {
                for alt in alts {
                    self.visit_cmd_alt(alt);
                }
            }
            Cmd::App(f, a) => {
                self.visit_cmd(f);
                self.visit_expr(a);
            }
            Cmd::Form(op, args, _) => {
                self.visit_expr(op);
                for a in args {
                    self.visit_cmd(a);
                }
            }
        }
    }

    fn visit_cmd_stmts(&mut self, stmts: &[CmdStmt]) {
        for s in stmts {
            match s {
                CmdStmt::Bind { pat, cmd, .. } => {
                    self.visit_pat(pat);
                    self.visit_cmd(cmd);
                }
                CmdStmt::Let { decls, .. } => {
                    for d in decls {
                        self.visit_decl(d);
                    }
                }
                CmdStmt::Cmd { cmd, .. } => self.visit_cmd(cmd),
                CmdStmt::Rec { stmts, .. } => self.visit_cmd_stmts(stmts),
            }
        }
    }

    fn visit_cmd_alt(&mut self, alt: &CmdAlt) {
        self.visit_pat(&alt.pat);
        match &alt.body {
            CmdBody::Plain(c) => self.visit_cmd(c),
            CmdBody::Guarded(gs) => {
                for (conds, c) in gs {
                    for s in conds {
                        self.visit_stmt(s);
                    }
                    self.visit_cmd(c);
                }
            }
        }
        for d in &alt.wheres {
            self.visit_decl(d);
        }
    }

    fn visit_expr(&mut self, e: &Expr) {
        match e {
            Expr::Var(q, _) => self.add_qname(q),
            Expr::App(f, a) => {
                self.visit_expr(f);
                self.visit_expr(a);
            }
            Expr::TyApp(f, _, _) | Expr::Sig(f, _, _) => self.visit_expr(f),
            Expr::OpChain(items, _) => {
                for it in items {
                    match it {
                        OpItem::Operand(x) => self.visit_expr(x),
                        OpItem::Op(q, _) => self.add_qname(q),
                        OpItem::Neg(_) => {}
                    }
                }
            }
            Expr::ViewPat(f, p, _) => {
                self.visit_expr(f);
                self.visit_expr(p);
            }
            Expr::Lam(pats, body, _) => {
                for p in pats {
                    self.visit_pat(p);
                }
                self.visit_expr(body);
            }
            Expr::Let(decls, body, _) => {
                for d in decls {
                    self.visit_decl(d);
                }
                self.visit_expr(body);
            }
            Expr::If(c, t, f, _) => {
                self.visit_expr(c);
                self.visit_expr(t);
                self.visit_expr(f);
            }
            Expr::MultiIf(alts, _) => {
                for (gs, body) in alts {
                    for s in gs {
                        self.visit_stmt(s);
                    }
                    self.visit_expr(body);
                }
            }
            Expr::Case(scrut, alts, _) => {
                self.visit_expr(scrut);
                for alt in alts {
                    self.visit_pat(&alt.pat);
                    self.visit_rhs(&alt.rhs);
                }
            }
            Expr::LamCase(alts, _) => {
                for alt in alts {
                    self.visit_pat(&alt.pat);
                    self.visit_rhs(&alt.rhs);
                }
            }
            Expr::Do(stmts, _) | Expr::QDo(_, stmts, _) => {
                for s in stmts {
                    self.visit_stmt(s);
                }
            }
            Expr::Tuple(xs, _) => {
                for x in xs.iter().flatten() {
                    self.visit_expr(x);
                }
            }
            Expr::List(xs, _) => {
                for x in xs {
                    self.visit_expr(x);
                }
            }
            Expr::ArithSeq { from, then, to, .. } => {
                self.visit_expr(from);
                if let Some(t) = then {
                    self.visit_expr(t);
                }
                if let Some(t) = to {
                    self.visit_expr(t);
                }
            }
            Expr::ListComp(body, branches, _) => {
                self.visit_expr(body);
                for stmts in branches {
                    for s in stmts {
                        self.visit_stmt(s);
                    }
                }
            }
            Expr::LeftSection(x, op, _) | Expr::RightSection(op, x, _) => {
                self.add_qname(op);
                self.visit_expr(x);
            }
            Expr::RecCon { fields, dotdot, .. } => {
                if *dotdot {
                    self.all = true;
                }
                for (f, val) in fields {
                    match val {
                        Some(v) => self.visit_expr(v),
                        None => self.add_qname(f),
                    }
                }
            }
            Expr::RecUpd(base, fields, _) => {
                self.visit_expr(base);
                for (f, val) in fields {
                    match val {
                        Some(v) => self.visit_expr(v),
                        None => self.add_qname(f),
                    }
                }
            }
            Expr::AsPat(_, inner, _) | Expr::LazyPat(inner, _) | Expr::BangPat(inner, _) => {
                self.visit_expr(inner);
            }
            Expr::OrPat(alts, _) => {
                for a in alts {
                    self.visit_expr(a);
                }
            }
            Expr::Quote(..) | Expr::QuoteType(..) | Expr::QuotePat(..) | Expr::QuoteDecls(..) | Expr::NameQuote(..) | Expr::Splice(..) => {
                self.all = true;
            }
            Expr::IPVar(..) | Expr::Con(..) | Expr::Lit(..) | Expr::Wild(_) | Expr::EmbType(..) => {}
        }
    }

    fn visit_pat(&mut self, p: &Pat) {
        match p {
            Pat::View(e, inner, _) => {
                self.visit_expr(e);
                self.visit_pat(inner);
            }
            Pat::Con(_, args, _) | Pat::Tuple(args, _) | Pat::List(args, _) | Pat::Or(args, _) => {
                for a in args {
                    self.visit_pat(a);
                }
            }
            Pat::Rec { fields, .. } => {
                for (_, sub) in fields {
                    if let Some(s) = sub {
                        self.visit_pat(s);
                    }
                }
            }
            Pat::As(_, inner, _) | Pat::Lazy(inner, _) | Pat::Bang(inner, _) | Pat::Sig(inner, _, _) | Pat::PatSyn(_, inner, _, _) => {
                self.visit_pat(inner);
            }
            Pat::OpChain(items, _) => {
                for it in items {
                    if let PatOpItem::Operand(sub) = it {
                        self.visit_pat(sub);
                    }
                }
            }
            Pat::Splice(..) => {
                self.all = true;
            }
            Pat::Var(..) | Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) | Pat::TyArg(..) | Pat::EmbType(..) => {}
        }
    }

    fn visit_stmt(&mut self, s: &Stmt) {
        match s {
            Stmt::Bind { pat, expr, .. } => {
                self.visit_pat(pat);
                self.visit_expr(expr);
            }
            Stmt::Let { decls, .. } => {
                for d in decls {
                    self.visit_decl(d);
                }
            }
            Stmt::Expr { expr, .. } => self.visit_expr(expr),
        }
    }

    fn visit_rhs(&mut self, rhs: &Rhs) {
        match &rhs.body {
            Body::Plain(e) => self.visit_expr(e),
            Body::Guarded(gs) => {
                for (conds, e) in gs {
                    for s in conds {
                        self.visit_stmt(s);
                    }
                    self.visit_expr(e);
                }
            }
        }
        for d in &rhs.wheres {
            self.visit_decl(d);
        }
    }

    fn visit_decl(&mut self, d: &Decl) {
        match d {
            Decl::Fun { clauses, .. } => {
                for c in clauses {
                    for p in &c.pats {
                        self.visit_pat(p);
                    }
                    self.visit_rhs(&c.rhs);
                }
            }
            Decl::PatBind { pat, rhs, .. } => {
                self.visit_pat(pat);
                self.visit_rhs(rhs);
            }
            Decl::MultBind { decl, .. } => self.visit_decl(decl),
            Decl::IPBind { expr, .. } => self.visit_expr(expr),
            Decl::Many(ds) => {
                for sub in ds {
                    self.visit_decl(sub);
                }
            }
            _ => {}
        }
    }
}

fn used_in_cmd(c: &Cmd) -> UsedVars {
    let mut u = UsedVars::default();
    u.visit_cmd(c);
    u
}

fn used_in_stmts(stmts: &[CmdStmt]) -> UsedVars {
    let mut u = UsedVars::default();
    u.visit_cmd_stmts(stmts);
    u
}

fn desugar_proc(pat: Pat, cmd: Cmd, loc: Loc) -> Expr {
    let all_pvars = unique_pat_vars(&pat);
    let live = used_in_cmd(&cmd);
    let vars = filter_live(&all_pvars, &live);
    let enter = arr_e(lam1(pat, env_tuple(&vars, loc), loc), loc);
    let body = desugar_cmd(cmd, &vars, Vec::new());
    comp_e(enter, body, loc)
}

fn tag_branch(idx: usize, total: usize, val: Expr, loc: Loc) -> Expr {
    if total <= 1 {
        return val;
    }
    let mut e = if idx + 1 < total { left_e(val, loc) } else { val };
    for _ in 0..idx {
        e = right_e(e, loc);
    }
    e
}

fn combine_branches(mut exprs: Vec<Expr>, loc: Loc) -> Expr {
    let last = exprs.pop().expect("at least one branch");
    exprs.into_iter().rev().fold(last, |acc, e| fanin_e(e, acc, loc))
}

/// Desugars a command `cmd` expecting `vars` as its arrow-local environment, plus any
/// extra stack arguments `extra_args` from enclosing command applications (`cmd e1 .. ek`).
fn desugar_cmd(cmd: Cmd, vars: &[String], mut extra_args: Vec<Expr>) -> Expr {
    let empty_mask = HashSet::new();
    match cmd {
        Cmd::App(f, arg) => {
            extra_args.push(arg);
            desugar_cmd(*f, vars, extra_args)
        }
        Cmd::Lam(pats, body, loc) => {
            // `extra_args` are pushed outermost-first, so the last element is the first argument.
            let mut cur_vars = vars.to_vec();
            let mut prefix: Vec<Expr> = Vec::new();
            let mut remaining_pats = Vec::new();
            for pat in pats {
                if let Some(arg) = extra_args.pop() {
                    let pvars = unique_pat_vars(&pat);
                    let next_vars = merge_vars(&cur_vars, &pvars);
                    let epat = env_pat(&cur_vars, &empty_mask, loc);
                    let match_expr = Expr::Case(
                        Box::new(arg),
                        vec![Alt {
                            pat,
                            rhs: Rhs {
                                body: Body::Plain(env_tuple(&next_vars, loc)),
                                wheres: Vec::new(),
                            },
                            loc,
                        }],
                        loc,
                    );
                    prefix.push(arr_e(lam1(epat, match_expr, loc), loc));
                    cur_vars = next_vars;
                } else {
                    remaining_pats.push(pat);
                }
            }
            let mut inner = if remaining_pats.is_empty() {
                desugar_cmd(*body, &cur_vars, extra_args)
            } else {
                // Remaining lambda parameters arrive on the input tuple `(env, p)` from an arrow form.
                let mut steps: Vec<Expr> = Vec::new();
                for pat in remaining_pats {
                    let pvars = unique_pat_vars(&pat);
                    let mask: HashSet<String> = pvars.iter().cloned().collect();
                    let next_vars = merge_vars(&cur_vars, &pvars);
                    let epat = env_pat(&cur_vars, &mask, loc);
                    let step = arr_e(
                        lam1(pair_pat(epat, pat, loc), env_tuple(&next_vars, loc), loc),
                        loc,
                    );
                    steps.push(step);
                    cur_vars = next_vars;
                }
                let tail = desugar_cmd(*body, &cur_vars, Vec::new());
                steps.into_iter().rev().fold(tail, |acc, s| comp_e(s, acc, loc))
            };
            for step in prefix.into_iter().rev() {
                inner = comp_e(step, inner, loc);
            }
            inner
        }
        Cmd::LamCase(alts, loc) => {
            // `\case { alts }` is `\ _arr_scrut -> case _arr_scrut of { alts }`.
            let scrut_var = "_arr_scrut".to_string();
            let case_cmd = Cmd::Case(Expr::Var(QName::unqual(scrut_var.clone()), loc), alts, loc);
            desugar_cmd(
                Cmd::Lam(vec![Pat::Var(scrut_var, loc)], Box::new(case_cmd), loc),
                vars,
                extra_args,
            )
        }
        other => {
            // If extra command arguments remain, pair them onto the input environment.
            let core = desugar_cmd_core(other, vars);
            if extra_args.is_empty() {
                core
            } else {
                let loc = core.loc();
                let mut tuple = env_tuple(vars, loc);
                while let Some(arg) = extra_args.pop() {
                    tuple = pair_e(tuple, arg, loc);
                }
                let push = arr_e(lam1(env_pat(vars, &empty_mask, loc), tuple, loc), loc);
                comp_e(push, core, loc)
            }
        }
    }
}

fn desugar_cmd_core(cmd: Cmd, vars: &[String]) -> Expr {
    let empty_mask = HashSet::new();
    match cmd {
        Cmd::ArrApp {
            arrow,
            arg,
            higher_order,
            loc,
        } => {
            let epat = env_pat(vars, &empty_mask, loc);
            if higher_order {
                let prep = arr_e(lam1(epat, pair_e(arrow, arg, loc), loc), loc);
                comp_e(prep, app_arrow_e(loc), loc)
            } else {
                let prep = arr_e(lam1(epat, arg, loc), loc);
                comp_e(prep, arrow, loc)
            }
        }
        Cmd::Do(stmts, loc) => desugar_cmd_stmts(&stmts, vars, loc),
        Cmd::Let(decls, body, loc) => {
            let binders = decl_binders(&decls);
            let live = used_in_cmd(&body);
            let next_vars = filter_live(&merge_vars(vars, &binders), &live);
            let epat = env_pat(vars, &empty_mask, loc);
            let let_e = Expr::Let(decls, Box::new(env_tuple(&next_vars, loc)), loc);
            let step = arr_e(lam1(epat, let_e, loc), loc);
            comp_e(step, desugar_cmd(*body, &next_vars, Vec::new()), loc)
        }
        Cmd::If(cond, t, e, loc) => {
            let t_vars = filter_live(vars, &used_in_cmd(&t));
            let e_vars = filter_live(vars, &used_in_cmd(&e));
            let epat = env_pat(vars, &empty_mask, loc);
            let split = Expr::If(
                Box::new(cond),
                Box::new(left_e(env_tuple(&t_vars, loc), loc)),
                Box::new(right_e(env_tuple(&e_vars, loc), loc)),
                loc,
            );
            let t_arrow = desugar_cmd(*t, &t_vars, Vec::new());
            let e_arrow = desugar_cmd(*e, &e_vars, Vec::new());
            comp_e(arr_e(lam1(epat, split, loc), loc), fanin_e(t_arrow, e_arrow, loc), loc)
        }
        Cmd::MultiIf(alts, loc) => {
            let total = alts.len();
            let mut guard_alts = Vec::with_capacity(total);
            let mut branch_arrows = Vec::with_capacity(total);
            for (idx, (gstmts, c)) in alts.into_iter().enumerate() {
                let gbinders = guard_stmt_binders(&gstmts);
                let live = used_in_cmd(&c);
                let bvars = filter_live(&merge_vars(vars, &gbinders), &live);
                let tagged = tag_branch(idx, total, env_tuple(&bvars, loc), loc);
                guard_alts.push((gstmts, tagged));
                branch_arrows.push(desugar_cmd(c, &bvars, Vec::new()));
            }
            let epat = env_pat(vars, &empty_mask, loc);
            let dispatch = arr_e(lam1(epat, Expr::MultiIf(guard_alts, loc), loc), loc);
            if total == 0 {
                dispatch
            } else {
                comp_e(dispatch, combine_branches(branch_arrows, loc), loc)
            }
        }
        Cmd::Case(scrut, alts, loc) => {
            let total: usize = alts
                .iter()
                .map(|a| match &a.body {
                    CmdBody::Plain(_) => 1,
                    CmdBody::Guarded(gs) => gs.len(),
                })
                .sum();
            let epat = env_pat(vars, &empty_mask, loc);
            if total == 0 {
                return arr_e(lam1(epat, Expr::Case(Box::new(scrut), Vec::new(), loc), loc), loc);
            }
            let mut case_alts = Vec::with_capacity(alts.len());
            let mut branch_arrows = Vec::with_capacity(total);
            let mut idx = 0usize;
            for alt in alts {
                let pvars = unique_pat_vars(&alt.pat);
                let wvars = decl_binders(&alt.wheres);
                let alt_base = merge_vars(&merge_vars(vars, &pvars), &wvars);
                let rhs_body = match alt.body {
                    CmdBody::Plain(c) => {
                        let live = used_in_cmd(&c);
                        let bvars = filter_live(&alt_base, &live);
                        let tagged = tag_branch(idx, total, env_tuple(&bvars, alt.loc), alt.loc);
                        idx += 1;
                        branch_arrows.push(desugar_cmd(c, &bvars, Vec::new()));
                        Body::Plain(tagged)
                    }
                    CmdBody::Guarded(gs) => {
                        let mut out_gs = Vec::with_capacity(gs.len());
                        for (gstmts, c) in gs {
                            let gvars = guard_stmt_binders(&gstmts);
                            let live = used_in_cmd(&c);
                            let bvars = filter_live(&merge_vars(&alt_base, &gvars), &live);
                            let tagged = tag_branch(idx, total, env_tuple(&bvars, alt.loc), alt.loc);
                            idx += 1;
                            branch_arrows.push(desugar_cmd(c, &bvars, Vec::new()));
                            out_gs.push((gstmts, tagged));
                        }
                        Body::Guarded(out_gs)
                    }
                };
                case_alts.push(Alt {
                    pat: alt.pat,
                    rhs: Rhs {
                        body: rhs_body,
                        wheres: alt.wheres,
                    },
                    loc: alt.loc,
                });
            }
            let dispatch = arr_e(lam1(epat, Expr::Case(Box::new(scrut), case_alts, loc), loc), loc);
            comp_e(dispatch, combine_branches(branch_arrows, loc), loc)
        }
        Cmd::Form(op, args, _loc) => {
            args.into_iter().fold(op, |acc, c| app(acc, desugar_cmd(c, vars, Vec::new())))
        }
        Cmd::Lam(..) | Cmd::LamCase(..) | Cmd::App(..) => unreachable!("handled in desugar_cmd"),
    }
}

fn desugar_cmd_stmts(stmts: &[CmdStmt], vars: &[String], loc: Loc) -> Expr {
    let empty_mask = HashSet::new();
    match stmts {
        [] => unreachable!("validated non-empty arrow do block"),
        [CmdStmt::Cmd { cmd, .. }] => desugar_cmd(cmd.clone(), vars, Vec::new()),
        [first, rest @ ..] => match first {
            CmdStmt::Bind { pat, cmd, loc: sloc } => {
                let sloc = *sloc;
                let pvars = unique_pat_vars(pat);
                let rest_live = used_in_stmts(rest);
                let next_vars = filter_live(&merge_vars(vars, &pvars), &rest_live);
                let cmd_vars = filter_live(vars, &used_in_cmd(cmd));
                // Keep only variables of `vars` needed by `rest` (not shadowed by `pat`).
                let mask: HashSet<String> = pvars.iter().cloned().collect();
                let keep_vars: Vec<String> = vars
                    .iter()
                    .filter(|v| !mask.contains(*v) && (rest_live.all || rest_live.names.contains(*v)))
                    .cloned()
                    .collect();
                let split = arr_e(
                    lam1(
                        env_pat(vars, &empty_mask, sloc),
                        pair_e(env_tuple(&cmd_vars, sloc), env_tuple(&keep_vars, sloc), sloc),
                        sloc,
                    ),
                    sloc,
                );
                let run_cmd = first_e(desugar_cmd(cmd.clone(), &cmd_vars, Vec::new()), sloc);
                let merge = arr_e(
                    lam1(
                        pair_pat(pat.clone(), env_pat(&keep_vars, &mask, sloc), sloc),
                        env_tuple(&next_vars, sloc),
                        sloc,
                    ),
                    sloc,
                );
                let tail = desugar_cmd_stmts(rest, &next_vars, loc);
                comp_e(comp_e(comp_e(split, run_cmd, sloc), merge, sloc), tail, sloc)
            }
            CmdStmt::Cmd { cmd, loc: sloc } => {
                let sloc = *sloc;
                let rest_live = used_in_stmts(rest);
                let next_vars = filter_live(vars, &rest_live);
                let cmd_vars = filter_live(vars, &used_in_cmd(cmd));
                let split = arr_e(
                    lam1(
                        env_pat(vars, &empty_mask, sloc),
                        pair_e(env_tuple(&cmd_vars, sloc), env_tuple(&next_vars, sloc), sloc),
                        sloc,
                    ),
                    sloc,
                );
                let run_cmd = first_e(desugar_cmd(cmd.clone(), &cmd_vars, Vec::new()), sloc);
                let drop = arr_e(
                    lam1(
                        pair_pat(Pat::Wild(sloc), Pat::Var("_arr_env".into(), sloc), sloc),
                        Expr::Var(QName::unqual("_arr_env"), sloc),
                        sloc,
                    ),
                    sloc,
                );
                let tail = desugar_cmd_stmts(rest, &next_vars, loc);
                comp_e(comp_e(comp_e(split, run_cmd, sloc), drop, sloc), tail, sloc)
            }
            CmdStmt::Let { decls, loc: sloc } => {
                let sloc = *sloc;
                let binders = decl_binders(decls);
                let rest_live = used_in_stmts(rest);
                let next_vars = filter_live(&merge_vars(vars, &binders), &rest_live);
                let epat = env_pat(vars, &empty_mask, sloc);
                let let_e = Expr::Let(decls.clone(), Box::new(env_tuple(&next_vars, sloc)), sloc);
                let step = arr_e(lam1(epat, let_e, sloc), sloc);
                let tail = desugar_cmd_stmts(rest, &next_vars, loc);
                comp_e(step, tail, sloc)
            }
            CmdStmt::Rec { stmts: rec_stmts, loc: sloc } => {
                let sloc = *sloc;
                let rvars = cmd_stmt_binders(rec_stmts);
                let rmask: HashSet<String> = rvars.iter().cloned().collect();
                let merged = merge_vars(vars, &rvars);
                let rest_live = used_in_stmts(rest);
                let next_vars = filter_live(&merged, &rest_live);
                // Inside `loop`: input is `(env, rvars)`, output is `(next_env, rvars)`.
                let enter = arr_e(
                    lam1(
                        lazy_pat(
                            pair_pat(
                                env_pat(vars, &rmask, sloc),
                                env_pat(&rvars, &empty_mask, sloc),
                                sloc,
                            ),
                            sloc,
                        ),
                        env_tuple(&merged, sloc),
                        sloc,
                    ),
                    sloc,
                );
                // Append a final `arr` step inside the rec block to produce `(next_env, rvars)`.
                let finish_cmd = Cmd::ArrApp {
                    arrow: global_var("GHC.Internal.Control.Arrow", "returnA", sloc),
                    arg: pair_e(env_tuple(&next_vars, sloc), env_tuple(&rvars, sloc), sloc),
                    higher_order: false,
                    loc: sloc,
                };
                let mut body_stmts = rec_stmts.clone();
                body_stmts.push(CmdStmt::Cmd {
                    cmd: finish_cmd,
                    loc: sloc,
                });
                let rec_body = desugar_cmd_stmts(&body_stmts, &merged, sloc);
                let looped = loop_e(comp_e(enter, rec_body, sloc), sloc);
                let tail = desugar_cmd_stmts(rest, &next_vars, loc);
                comp_e(looped, tail, sloc)
            }
        },
    }
}
