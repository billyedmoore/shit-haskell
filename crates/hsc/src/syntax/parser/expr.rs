//! Expressions, statements and case alternatives.

use super::{group_binds, PResult, ParseError, Parser};
use crate::syntax::ast::*;
use crate::syntax::token::{Kw, ROp, Tok};

impl Parser {
    /// exp → infixexp [:: sigtype]
    pub(super) fn expr(&mut self) -> PResult<Expr> {
        let loc = self.loc();
        let e = self.infix_expr()?;
        if self.at_res(ROp::DColon) {
            self.bump();
            let t = self.sigtype()?;
            return Ok(Expr::Sig(Box::new(e), t, loc));
        }
        Ok(e)
    }

    /// infixexp without a trailing operator; the operator chain stays flat.
    pub(super) fn infix_expr(&mut self) -> PResult<Expr> {
        let (e, sect) = self.infix_expr_sect()?;
        match sect {
            None => Ok(e),
            Some(_) => self.unexpected(),
        }
    }

    /// Like `infix_expr`, but a trailing operator directly before `)` is returned
    /// as a left section instead of an error.
    fn infix_expr_sect(&mut self) -> PResult<(Expr, Option<(QName, Loc)>)> {
        let loc = self.loc();
        let mut items = Vec::new();
        loop {
            if self.at_varsym("-") && !self.at_neg_lit() && !self.exts.is_on("LexicalNegation") {
                // A minus directly before a primitive literal is part of the literal (`-1#`).
                if !self.raw().space_after {
                    if let Tok::Prim(p) = self.peek_raw(1).clone() {
                        let loc = self.loc();
                        self.bump();
                        self.bump();
                        items.push(OpItem::Operand(Expr::Lit(Lit::Prim(negate_prim(p)), loc)));
                        match self.operator() {
                            Some((op, oloc)) => {
                                if self.at_special(')') {
                                    return Ok((collapse(items, loc), Some((op, oloc))));
                                }
                                items.push(OpItem::Op(op, oloc));
                                continue;
                            }
                            None => break,
                        }
                    }
                }
                items.push(OpItem::Neg(self.loc()));
                self.bump();
                continue;
            }
            items.push(OpItem::Operand(self.lexp()?));
            match self.operator() {
                Some((op, oloc)) => {
                    if self.at_special(')') {
                        return Ok((collapse(items, loc), Some((op, oloc))));
                    }
                    items.push(OpItem::Op(op, oloc));
                }
                None => break,
            }
        }
        Ok((collapse(items, loc), None))
    }

    /// Consumes a binary operator if one is next. Prefix `!` and `~` are patterns.
    fn operator(&mut self) -> Option<(QName, Loc)> {
        if !self.real() {
            return None;
        }
        let loc = self.loc();
        let q = match self.tok().clone() {
            Tok::VarSym(s) => {
                if (s == "!" && self.is_prefix_occurrence())
                    || self.at_splice()
                    || self.at_neg_lit()
                    || self.at_lexical_neg()
                    || self.at_overloaded_label().is_some()
                {
                    return None;
                }
                // `#)` closes an unboxed tuple; `|#)` / `||#)` closes an unboxed sum.
                if (s == "#"
                    || (s.len() > 1
                        && s.ends_with('#')
                        && s[..s.len() - 1].bytes().all(|b| b == b'|')))
                    && *self.peek_raw(1) == Tok::Special(')')
                    && (self.in_unboxed > 0 || self.exts.is_on("UnboxedTuples") || self.exts.is_on("UnboxedSums"))
                {
                    return None;
                }
                // Arrows: `-<`, `-<<`, `>-`, `>>-` are reserved arrow command operators.
                if self.exts.is_on("Arrows") && matches!(s.as_str(), "-<" | "-<<" | ">-" | ">>-") {
                    return None;
                }
                QName::unqual(s)
            }
            Tok::ConSym(s) => QName::unqual(s),
            Tok::QVarSym(m, s) | Tok::QConSym(m, s) => QName {
                qual: Some(m),
                name: s,
            },
            Tok::Special('`') => {
                let name = match self.peek_raw(1).clone() {
                    Tok::VarId(s) | Tok::ConId(s) if *self.peek_raw(2) == Tok::Special('`') => {
                        QName::unqual(s)
                    }
                    Tok::QVarId(m, s) | Tok::QConId(m, s) if *self.peek_raw(2) == Tok::Special('`') => {
                        QName {
                            qual: Some(m),
                            name: s,
                        }
                    }
                    _ => return None,
                };
                self.bump();
                self.bump();
                self.bump();
                return Some((name, loc));
            }
            _ => return None,
        };
        self.bump();
        Some((q, loc))
    }

    /// GHC's rule: a prefix occurrence has whitespace (or an opening bracket) before
    /// the token and none after it.
    /// `?x` (ImplicitParams): a `?` directly followed by a variable.
    fn at_implicit_param(&self) -> Option<String> {
        if !self.real() || !self.exts.is_on("ImplicitParams") || !self.at_varsym("?") {
            return None;
        }
        let t = self.raw();
        if t.space_after {
            return None;
        }
        match self.peek_raw(1) {
            Tok::VarId(v) => Some(v.clone()),
            _ => None,
        }
    }

    /// `#foo` / `#Foo` / `#"foo bar"` / `#123` (OverloadedLabels): a prefix `#` directly
    /// followed by a label identifier, keyword, integer, or string literal.
    fn at_overloaded_label(&self) -> Option<String> {
        if !self.real()
            || !self.exts.is_on("OverloadedLabels")
            || !self.at_varsym("#")
            || !self.is_prefix_occurrence()
        {
            return None;
        }
        match self.peek_raw(1) {
            Tok::VarId(v) | Tok::ConId(v) | Tok::Str(v) | Tok::Int(v) => Some(v.clone()),
            Tok::Kw(k) => Some(k.text().to_string()),
            _ => None,
        }
    }

    /// Whether Template Haskell's quotation syntax is on.
    fn th_quotes(&self) -> bool {
        self.exts.is_on("TemplateHaskell") || self.exts.is_on("TemplateHaskellQuotes")
    }

    /// A splice `$(`, `$x`, `$$(`: the operator written as a prefix, with Template Haskell on.
    pub(super) fn at_splice(&self) -> bool {
        self.real()
            && self.th_quotes()
            && matches!(self.tok(), Tok::VarSym(s) if s == "$" || s == "$$")
            && self.is_prefix_occurrence()
            && matches!(self.peek_raw(1), Tok::Special('(') | Tok::VarId(_) | Tok::QVarId(..))
    }

    /// NegativeLiterals: a prefix `-` immediately before a numeric literal (`toEnum -1 = ...`)
    /// is an atomic negative literal expression/pattern, not binary subtraction.
    fn at_neg_lit(&self) -> bool {
        self.real()
            && self.exts.is_on("NegativeLiterals")
            && self.at_varsym("-")
            && self.is_prefix_occurrence()
            && matches!(self.peek_raw(1), Tok::Int(_) | Tok::Float(_) | Tok::Prim(_))
    }

    /// LexicalNegation: a tight prefix `-` (preceded by whitespace or opening delimiter, not
    /// followed by whitespace or closing delimiter) negates the immediately following atom.
    fn at_lexical_neg(&self) -> bool {
        self.real()
            && self.exts.is_on("LexicalNegation")
            && self.at_varsym("-")
            && self.is_prefix_occurrence()
            && !matches!(
                self.peek_raw(1),
                Tok::Special(')' | ']' | '}' | ',' | ';') | Tok::Eof
            )
    }

    fn is_prefix_occurrence(&self) -> bool {
        let t = self.raw();
        // Preceded by white space or an opening token (`($x)`, `[$x]`, `[|$x|]`, `, $x`), as GHC lexes it.
        // Pattern prefixes (`\$p`, `x@$p`, `~$p`, `!$p`) also open a splice.
        let is_splice_tok = matches!(&t.tok, Tok::VarSym(s) if s == "$" || s == "$$");
        let opening = self.pos > 0
            && (matches!(
                self.toks[self.pos - 1].tok,
                Tok::Special('(' | '[' | ',' | '{' | ';') | Tok::QuoteOpen(_)
            ) || (is_splice_tok
                && (matches!(
                    &self.toks[self.pos - 1].tok,
                    Tok::Res(ROp::Backslash | ROp::At | ROp::Tilde)
                ) || matches!(&self.toks[self.pos - 1].tok, Tok::VarSym(s) if s == "!"))))
            && self.toks[self.pos - 1].end_line == t.line;
        (t.space_before || opening) && !t.space_after
    }

    pub(super) fn lexp(&mut self) -> PResult<Expr> {
        let loc = self.loc();
        match self.tok().clone() {
            Tok::Res(ROp::Backslash) if self.real() => {
                self.bump();
                if self.at_kw(Kw::Case) {
                    self.require_ext("LambdaCase")?;
                    self.bump();
                    let alts = self.case_alternatives(loc)?;
                    return Ok(Expr::LamCase(alts, loc));
                }
                if self.at_varid("cases") && self.exts.is_on("LambdaCase") {
                    self.bump();
                    return self.lam_cases(loc);
                }
                let mut pats = Vec::new();
                while !self.at_res(ROp::RArrow) {
                    if self.at_res(ROp::At) && !self.raw().space_after {
                        let at_loc = self.loc();
                        if !self.exts.is_on("TypeAbstractions") {
                            return Err(ParseError {
                                line: at_loc.line,
                                col: at_loc.col,
                                msg: "An invisible ‘@’ binder requires TypeAbstractions".into(),
                            });
                        }
                        self.bump();
                        let t = self.atype()?;
                        self.validate_invis_ty_binder(&t)?;
                        pats.push(Pat::TyArg(t, at_loc));
                    } else {
                        let a = self.aexp_postfix()?;
                        pats.push(self.expr_to_pat(a)?);
                    }
                }
                self.bump();
                let body = self.expr()?;
                Ok(Expr::Lam(pats, Box::new(body), loc))
            }
            Tok::Kw(Kw::Let) if self.real() => {
                self.bump();
                let decls = group_binds(self.block(|p| p.local_decl())?);
                self.expect_kw(Kw::In)?;
                let body = self.expr()?;
                Ok(Expr::Let(decls, Box::new(body), loc))
            }
            Tok::Kw(Kw::If) if self.real() => {
                self.bump();
                if self.at_res(ROp::Bar) {
                    self.require_ext("MultiWayIf")?;
                    // The guards form a layout block opened at the first `|`: a `|` further
                    // left than that column belongs to an enclosing construct.
                    let bar_col = self.loc().col;
                    let mut alts = Vec::new();
                    while self.at_res(ROp::Bar) && self.loc().col >= bar_col {
                        self.bump();
                        let conds = self.guard_stmts()?;
                        self.expect_res(ROp::RArrow)?;
                        let e = self.expr()?;
                        alts.push((conds, e));
                    }
                    return Ok(Expr::MultiIf(alts, loc));
                }
                let c = self.expr()?;
                self.skip_semi_before(Kw::Then);
                self.expect_kw(Kw::Then)?;
                let t = self.expr()?;
                self.skip_semi_before(Kw::Else);
                self.expect_kw(Kw::Else)?;
                let e = self.expr()?;
                Ok(Expr::If(Box::new(c), Box::new(t), Box::new(e), loc))
            }
            Tok::Kw(Kw::Case) if self.real() => {
                self.bump();
                let scrut = self.expr()?;
                self.expect_kw(Kw::Of)?;
                let alts = self.case_alternatives(loc)?;
                Ok(Expr::Case(Box::new(scrut), alts, loc))
            }
            Tok::Kw(Kw::Do) if self.real() => {
                self.bump();
                let stmts = self.do_block(|p| p.stmt())?;
                Ok(Expr::Do(stmts, loc))
            }
            Tok::QVarId(qual, s) if s == "do" && self.real() && self.exts.is_on("QualifiedDo") => {
                self.bump();
                let stmts = self.do_block(|p| p.stmt_in_qdo(Some(&qual)))?;
                Ok(Expr::QDo(qual, stmts, loc))
            }
            Tok::QVarId(qual, s)
                if s == "mdo"
                    && self.real()
                    && self.exts.is_on("QualifiedDo")
                    && self.exts.is_on("RecursiveDo") =>
            {
                self.bump();
                let stmts = self.do_block(|p| p.stmt_in_qdo(Some(&qual)))?;
                let out = segment_mdo_stmts(stmts, Some(&qual), loc);
                Ok(Expr::QDo(qual, out, loc))
            }
            Tok::VarId(s) if s == "static" && self.real() && self.exts.is_on("StaticPointers") => {
                // `static e`: a pointer to the closed `e`, keyed by the module and the form's
                // number in it (see GHC.Internal.StaticPtr.mkStaticPtr#; `%ThisModule` is the
                // module's name, filled in by the renamer).
                self.bump();
                // GHC's source location of the form is its body's.
                let at = self.loc();
                let body = self.aexp_postfix()?;
                let n = self.static_count;
                self.static_count += 1;
                let var = |q: &str, name: &str| Expr::Var(QName { qual: Some(q.into()), name: name.into() }, loc);
                let int = |i: usize| Expr::Lit(Lit::Int(i.to_string()), loc);
                let args = [
                    Expr::Lit(Lit::Str("main".into()), loc),
                    var("%ThisModule", "name"),
                    int(n),
                    int(at.line as usize),
                    int(at.col as usize),
                    body,
                ];
                Ok(args.into_iter().fold(var("%G:GHC.Internal.StaticPtr", "mkStaticPtr#"), |f, a| Expr::App(Box::new(f), Box::new(a))))
            }
            Tok::VarId(s) if s == "proc" && self.real() && self.exts.is_on("Arrows") => {
                self.proc_expr(loc)
            }
            Tok::VarId(s) if s == "mdo" && self.real() && self.exts.is_on("RecursiveDo") => {
                self.bump();
                let stmts = self.do_block(|p| p.stmt())?;
                let out = segment_mdo_stmts(stmts, None, loc);
                Ok(Expr::Do(out, loc))
            }
            _ => self.fexp(),
        }
    }

    /// DoAndIfThenElse: a virtual or explicit semicolon may precede `then` or `else`.
    pub(super) fn skip_semi_before(&mut self, kw: Kw) {
        if !self.exts.is_on("DoAndIfThenElse") {
            return;
        }
        let next = if self.cur() == super::Cur::VSemi {
            self.peek_raw(0).clone()
        } else if self.at_special(';') {
            self.peek_raw(1).clone()
        } else {
            return;
        };
        if next == Tok::Kw(kw) {
            self.bump();
        }
    }

    fn fexp(&mut self) -> PResult<Expr> {
        let mut e = self.aexp_postfix()?;
        loop {
            if self.starts_aexp() {
                let a = self.aexp_postfix()?;
                e = Expr::App(Box::new(e), Box::new(a));
            } else if self.real() && self.exts.is_on("BlockArguments") && self.starts_block_argument() {
                // BlockArguments: a do block, lambda, case, if or let can be an argument. More
                // arguments can follow a block that layout closed (`f\n  do a\n  do b`).
                let a = self.lexp()?;
                e = Expr::App(Box::new(e), Box::new(a));
            } else if self.at_res(ROp::At) && self.raw().space_before && !self.raw().space_after {
                let loc = self.loc();
                if !self.exts.is_on("TypeApplications") && !self.exts.is_on("TypeAbstractions") {
                    self.require_ext("TypeApplications")?;
                }
                self.bump();
                let t = self.atype()?;
                e = Expr::TyApp(Box::new(e), t, loc);
            } else {
                break;
            }
        }
        Ok(e)
    }

    fn starts_block_argument(&self) -> bool {
        matches!(
            self.tok(),
            Tok::Kw(Kw::Do | Kw::Case | Kw::If | Kw::Let) | Tok::Res(ROp::Backslash)
        ) || (self.exts.is_on("Arrows") && matches!(self.tok(), Tok::VarId(s) if s == "proc"))
            || (self.exts.is_on("RecursiveDo") && matches!(self.tok(), Tok::VarId(s) if s == "mdo"))
            || (self.exts.is_on("QualifiedDo")
                && matches!(self.tok(), Tok::QVarId(_, s) if s == "do" || (s == "mdo" && self.exts.is_on("RecursiveDo"))))
    }

    pub(super) fn starts_aexp(&self) -> bool {
        if !self.real() {
            return false;
        }
        match self.tok() {
            Tok::VarId(s) if s == "proc" && self.exts.is_on("Arrows") => false,
            Tok::VarId(s) if s == "mdo" && self.exts.is_on("RecursiveDo") => false,
            Tok::QVarId(_, s)
                if self.exts.is_on("QualifiedDo")
                    && (s == "do" || (s == "mdo" && self.exts.is_on("RecursiveDo"))) =>
            {
                false
            }
            Tok::VarId(s) if self.tlc_stop && (s == "by" || s == "using") => false,
            Tok::VarId(_)
            | Tok::ConId(_)
            | Tok::QVarId(..)
            | Tok::QConId(..)
            | Tok::Int(_)
            | Tok::Float(_)
            | Tok::Char(_)
            | Tok::Str(_)
            | Tok::Prim(_)
            | Tok::Special('(' | '[')
            | Tok::Kw(Kw::Underscore) => true,
            Tok::VarSym(s) => {
                (s == "!" && self.is_prefix_occurrence())
                    || (s == "?" && self.at_implicit_param().is_some())
                    || self.at_overloaded_label().is_some()
                    || self.at_splice()
                    || self.at_neg_lit()
                    || self.at_lexical_neg()
            }
            Tok::QuoteOpen(_) => true,
            Tok::Special('\'') => self.th_quotes(),
            Tok::Res(ROp::Tilde) => self.is_prefix_occurrence(),
            _ => false,
        }
    }

    pub(super) fn aexp_postfix(&mut self) -> PResult<Expr> {
        let mut e = self.aexp()?;
        loop {
            if self.at_special('{') {
                e = self.record_braces(e)?;
            } else if self.exts.is_on("OverloadedRecordDot")
                && self.real()
                && self.at_varsym(".")
                && !self.raw().space_before
                && !self.raw().space_after
                && matches!(self.peek_raw(1), Tok::VarId(_))
            {
                // `e.field` with no spaces: the field selector applied to `e`.
                let loc = self.loc();
                self.bump();
                let field = match self.tok().clone() {
                    Tok::VarId(f) => f,
                    _ => return self.unexpected(),
                };
                self.bump();
                e = Expr::App(Box::new(self.mk_get_field(field, loc)), Box::new(e));
            } else {
                break;
            }
        }
        Ok(e)
    }

    /// `OverloadedRecordDot`: `GHC.Internal.Records.getField @"field"` (or unqualified
    /// `getField @"field"` under `RebindableSyntax`).
    fn mk_get_field(&self, field: String, loc: Loc) -> Expr {
        let get_field = if self.exts.is_on("RebindableSyntax") {
            QName::unqual("getField")
        } else {
            QName { qual: Some("%G:GHC.Internal.Records".into()), name: "getField".into() }
        };
        Expr::TyApp(Box::new(Expr::Var(get_field, loc)), Type::Lit(Lit::Str(field), loc), loc)
    }

    /// `OverloadedLabels`: `GHC.Internal.OverloadedLabels.fromLabel @"label"` (or unqualified
    /// `fromLabel @"label"` under `RebindableSyntax`).
    fn mk_from_label(&self, label: String, loc: Loc) -> Expr {
        let from_label = if self.exts.is_on("RebindableSyntax") {
            QName::unqual("fromLabel")
        } else {
            QName { qual: Some("%G:GHC.Internal.OverloadedLabels".into()), name: "fromLabel".into() }
        };
        Expr::TyApp(Box::new(Expr::Var(from_label, loc)), Type::Lit(Lit::Str(label), loc), loc)
    }

    /// `OverloadedRecordUpdate`: `setField @"field"` (unqualified, requiring `RebindableSyntax`).
    fn mk_set_field(&self, field: String, loc: Loc) -> Expr {
        Expr::TyApp(
            Box::new(Expr::Var(QName::unqual("setField"), loc)),
            Type::Lit(Lit::Str(field), loc),
            loc,
        )
    }

    /// Desugar an overloaded record update along a dotted field chain `f1.f2... = val`.
    fn apply_nested_set(&self, target: Expr, chain: &[String], val: Expr, floc: Loc, depth: usize) -> Expr {
        match chain {
            [] => target,
            [field] => Expr::App(
                Box::new(Expr::App(Box::new(self.mk_set_field(field.clone(), floc)), Box::new(target))),
                Box::new(val),
            ),
            [head, tail @ ..] => {
                let tmp = format!("oru%{depth}");
                let tmp_ref = Expr::Var(QName::unqual(tmp.clone()), floc);
                let inner_target = Expr::App(Box::new(self.mk_get_field(head.clone(), floc)), Box::new(tmp_ref.clone()));
                let inner_upd = self.apply_nested_set(inner_target, tail, val, floc, depth + 1);
                let body = Expr::App(
                    Box::new(Expr::App(Box::new(self.mk_set_field(head.clone(), floc)), Box::new(tmp_ref))),
                    Box::new(inner_upd),
                );
                let decl = Decl::PatBind {
                    pat: Pat::Var(tmp, floc),
                    rhs: Rhs { body: Body::Plain(target), wheres: Vec::new() },
                    loc: floc,
                };
                Expr::Let(vec![decl], Box::new(body), floc)
            }
        }
    }

    /// `C { f = e, g, .. }` construction, or `e { f = e }` update.
    fn record_braces(&mut self, e: Expr) -> PResult<Expr> {
        let loc = e.loc();
        let is_con = matches!(e, Expr::Con(..));
        let overloaded_upd = !is_con && self.exts.is_on("OverloadedRecordUpdate");
        if !overloaded_upd {
            self.require_ext("TraditionalRecordSyntax")?;
        }
        self.bump();
        // Record braces open an explicit layout context, as in GHC.
        self.ctx.push(super::Ctx::Explicit);
        let mut fields: Vec<(QName, Vec<String>, Option<Expr>, Loc)> = Vec::new();
        let mut dotdot = false;
        loop {
            if self.at_special('}') {
                break;
            }
            if self.at_res(ROp::DotDot) {
                self.require_ext("RecordWildCards")?;
                self.bump();
                dotdot = true;
            } else {
                let floc = self.loc();
                let f = self.qvar()?;
                let mut subs = Vec::new();
                if overloaded_upd {
                    while self.real()
                        && self.at_varsym(".")
                        && !self.raw().space_before
                        && !self.raw().space_after
                        && matches!(self.peek_raw(1), Tok::VarId(_))
                    {
                        self.bump();
                        let sub = match self.tok().clone() {
                            Tok::VarId(s) => s,
                            _ => return self.unexpected(),
                        };
                        self.bump();
                        subs.push(sub);
                    }
                }
                let val = if self.at_res(ROp::Eq) {
                    self.bump();
                    // In a pattern, a field may be a view pattern (`C { f = view -> p }`).
                    Some(self.list_elem()?)
                } else {
                    self.require_ext("NamedFieldPuns")?;
                    None
                };
                fields.push((f, subs, val, floc));
            }
            if self.at_special(',') {
                self.bump();
            } else {
                break;
            }
        }
        self.expect_special('}')?;
        self.ctx.pop();
        match e {
            Expr::Con(con, _) => Ok(Expr::RecCon {
                con,
                fields: fields.into_iter().map(|(f, _, v, _)| (f, v)).collect(),
                dotdot,
                loc,
            }),
            other => {
                if dotdot {
                    return self.err("record wildcard in update");
                }
                if overloaded_upd && !fields.is_empty() {
                    if !self.exts.is_on("RebindableSyntax") {
                        return Err(ParseError {
                            line: loc.line,
                            col: loc.col,
                            msg: "OverloadedRecordUpdate cannot be used without RebindableSyntax".into(),
                        });
                    }
                    let mut acc = other;
                    for (f, subs, val, floc) in fields {
                        if f.qual.is_some() {
                            return Err(ParseError {
                                line: floc.line,
                                col: floc.col,
                                msg: "Illegal qualified field name in overloaded record update".into(),
                            });
                        }
                        let rhs = match val {
                            Some(v) => v,
                            None => {
                                if !subs.is_empty() {
                                    return Err(ParseError {
                                        line: floc.line,
                                        col: floc.col,
                                        msg: "Record punning is not allowed on nested fields".into(),
                                    });
                                }
                                self.require_ext("NamedFieldPuns")?;
                                Expr::Var(QName::unqual(f.name.clone()), floc)
                            }
                        };
                        let mut chain = Vec::with_capacity(1 + subs.len());
                        chain.push(f.name);
                        chain.extend(subs);
                        acc = self.apply_nested_set(acc, &chain, rhs, floc, 0);
                    }
                    return Ok(acc);
                }
                Ok(Expr::RecUpd(
                    Box::new(other),
                    fields.into_iter().map(|(f, _, v, _)| (f, v)).collect(),
                    loc,
                ))
            }
        }
    }

    pub(super) fn aexp(&mut self) -> PResult<Expr> {
        let loc = self.loc();
        if !self.real() {
            return self.unexpected();
        }
        if let Some(name) = self.at_implicit_param() {
            self.bump();
            self.bump();
            return Ok(Expr::IPVar(name, loc));
        }
        if let Some(label) = self.at_overloaded_label() {
            self.bump();
            self.bump();
            return Ok(self.mk_from_label(label, loc));
        }
        match self.tok().clone() {
            Tok::VarSym(_) if self.at_neg_lit() || self.at_lexical_neg() => {
                let lexical = self.at_lexical_neg();
                let neg_lit = self.at_neg_lit();
                self.bump();
                let inner = if lexical {
                    if self.real() && self.starts_block_argument() {
                        self.lexp()?
                    } else {
                        self.aexp_postfix()?
                    }
                } else {
                    self.aexp()?
                };
                match inner {
                    Expr::Lit(Lit::Prim(p), _) => Ok(Expr::Lit(Lit::Prim(negate_prim(p)), loc)),
                    Expr::Lit(Lit::Int(s), _) if neg_lit => {
                        let neg = if let Some(rest) = s.strip_prefix('-') {
                            rest.to_string()
                        } else {
                            format!("-{s}")
                        };
                        Ok(Expr::Lit(Lit::Int(neg), loc))
                    }
                    Expr::Lit(Lit::Frac(s), _) if neg_lit => {
                        let neg = if let Some(rest) = s.strip_prefix('-') {
                            rest.to_string()
                        } else {
                            format!("-{s}")
                        };
                        Ok(Expr::Lit(Lit::Frac(neg), loc))
                    }
                    expr => Ok(Expr::OpChain(vec![OpItem::Neg(loc), OpItem::Operand(expr)], loc)),
                }
            }
            Tok::VarSym(s) if self.at_splice() => {
                let typed = s == "$$";
                self.bump();
                let inner = if self.at_special('(') {
                    self.bump();
                    let e = self.expr()?;
                    self.expect_special(')')?;
                    e
                } else {
                    let l = self.loc();
                    let q = match self.tok().clone() {
                        Tok::VarId(v) => QName::unqual(v),
                        Tok::QVarId(m, v) => QName { qual: Some(m), name: v },
                        _ => return self.unexpected(),
                    };
                    self.bump();
                    Expr::Var(q, l)
                };
                Ok(Expr::Splice(typed, Box::new(inner), loc))
            }
            Tok::Special('\'') if self.th_quotes() => {
                self.bump();
                let is_type = self.at_special('\'');
                if is_type {
                    self.bump();
                }
                let q = match self.tok().clone() {
                    Tok::VarId(s) | Tok::ConId(s) => QName::unqual(s),
                    Tok::QVarId(m, s) | Tok::QConId(m, s) => QName { qual: Some(m), name: s },
                    Tok::Special('(') => {
                        self.bump();
                        if self.at_special(')') {
                            QName::unqual("()".to_string())
                        } else if self.at_special(',') {
                            let mut commas = 0usize;
                            while self.at_special(',') {
                                self.bump();
                                commas += 1;
                            }
                            if !self.at_special(')') {
                                return self.unexpected();
                            }
                            QName::unqual(format!("({})", ",".repeat(commas)))
                        } else {
                            let q = match self.tok().clone() {
                                Tok::VarSym(s) | Tok::ConSym(s) => QName::unqual(s),
                                Tok::QVarSym(m, s) | Tok::QConSym(m, s) => QName { qual: Some(m), name: s },
                                // The reserved operators that name types: `''(~)`, `''(->)`.
                                Tok::Res(op @ (ROp::Tilde | ROp::RArrow)) => QName::unqual(op.text().to_string()),
                                _ => return self.unexpected(),
                            };
                            self.bump();
                            if !self.at_special(')') {
                                return self.unexpected();
                            }
                            q
                        }
                    }
                    Tok::Special('[') if self.peek_raw(1) == &Tok::Special(']') => {
                        self.bump();
                        QName::unqual("[]".to_string())
                    }
                    _ => return self.unexpected(),
                };
                self.bump();
                Ok(Expr::NameQuote(is_type, q, loc))
            }
            Tok::QuoteOpen(kind) => {
                self.bump();
                if kind == 'e' || kind == 'T' {
                    let body = self.expr()?;
                    if !matches!(self.tok(), Tok::QuoteClose(t) if *t == (kind == 'T')) {
                        return self.unexpected();
                    }
                    self.bump();
                    return Ok(Expr::Quote(kind, Some(Box::new(body)), loc));
                }
                if kind == 't' || kind == 'p' {
                    let quoted = if kind == 't' {
                        Expr::QuoteType(self.sigtype()?, loc)
                    } else {
                        let e = self.expr()?;
                        Expr::QuotePat(Box::new(self.expr_to_pat(e)?), loc)
                    };
                    if !matches!(self.tok(), Tok::QuoteClose(false)) {
                        return self.unexpected();
                    }
                    self.bump();
                    return Ok(quoted);
                }
                if kind == 'd' {
                    self.ctx.push(super::Ctx::Explicit);
                    let parsed = if self.real() && matches!(self.tok(), Tok::QuoteClose(false)) {
                        Ok(Vec::new())
                    } else {
                        self.block(|p| p.topdecl("")).map(|raw| {
                            let mut flat = Vec::new();
                            for d in raw {
                                match d {
                                    Decl::Many(ds) => flat.extend(ds),
                                    other => flat.push(other),
                                }
                            }
                            group_binds(flat)
                        })
                    };
                    self.ctx.pop();
                    let decls = parsed?;
                    if !matches!(self.tok(), Tok::QuoteClose(false)) {
                        return self.unexpected();
                    }
                    self.bump();
                    return Ok(Expr::QuoteDecls(decls, loc));
                }
                // Any other unknown quote bracket: skip balanced tokens.
                let mut depth = 1;
                loop {
                    match self.tok() {
                        Tok::QuoteOpen(_) => depth += 1,
                        Tok::QuoteClose(_) => {
                            depth -= 1;
                            if depth == 0 {
                                break;
                            }
                        }
                        Tok::Eof => return self.err("unterminated quotation bracket"),
                        _ => {}
                    }
                    self.pos += 1;
                }
                self.pos += 1;
                Ok(Expr::Quote(kind, None, loc))
            }
            Tok::VarId(s) => {
                self.bump();
                if self.at_res(ROp::At) && !self.raw().space_before {
                    self.bump();
                    let inner = self.aexp_postfix()?;
                    return Ok(Expr::AsPat(s, Box::new(inner), loc));
                }
                Ok(Expr::Var(QName::unqual(s), loc))
            }
            Tok::QVarId(m, s) => {
                self.bump();
                Ok(Expr::Var(
                    QName {
                        qual: Some(m),
                        name: s,
                    },
                    loc,
                ))
            }
            Tok::ConId(s) => {
                self.bump();
                Ok(Expr::Con(QName::unqual(s), loc))
            }
            Tok::QConId(m, s) => {
                self.bump();
                Ok(Expr::Con(
                    QName {
                        qual: Some(m),
                        name: s,
                    },
                    loc,
                ))
            }
            Tok::Int(s) => {
                self.bump();
                Ok(Expr::Lit(Lit::Int(s), loc))
            }
            Tok::Float(s) => {
                self.bump();
                // NumDecimals: a literal with an integral value (`1e12`, `1.5e3`) is an integer.
                if self.exts.is_on("NumDecimals") {
                    if let Some(digits) = integral_decimal(&s) {
                        return Ok(Expr::Lit(Lit::Int(digits), loc));
                    }
                }
                Ok(Expr::Lit(Lit::Frac(s), loc))
            }
            Tok::Char(c) => {
                self.bump();
                Ok(Expr::Lit(Lit::Char(c), loc))
            }
            Tok::Str(s) => {
                self.bump();
                Ok(Expr::Lit(Lit::Str(s), loc))
            }
            Tok::Prim(p) => {
                self.bump();
                Ok(Expr::Lit(Lit::Prim(p), loc))
            }
            Tok::Kw(Kw::Underscore) => {
                self.bump();
                Ok(Expr::Wild(loc))
            }
            // `~p` and `!p` take an atomic pattern, a record pattern `K{..}` included.
            Tok::Res(ROp::Tilde) => {
                self.bump();
                let inner = self.aexp_postfix()?;
                Ok(Expr::LazyPat(Box::new(inner), loc))
            }
            Tok::VarSym(s) if s == "!" => {
                self.bump();
                let inner = self.aexp_postfix()?;
                Ok(Expr::BangPat(Box::new(inner), loc))
            }
            Tok::Special('(') => self.paren_expr(loc),
            Tok::Special('[') => self.bracket_expr(loc),
            _ => self.unexpected(),
        }
    }

    /// The rest of an unboxed tuple or sum after its `(#` (and `lead` bars).
    fn unboxed_paren(&mut self, mut lead: usize, loc: Loc) -> PResult<Expr> {
        self.bump();
        if lead == 0 && self.at_varsym("#") {
            self.bump();
            self.expect_special(')')?;
            return Ok(Expr::Con(QName::unqual("()"), loc));
        }
        if lead == 0 && self.at_special(',') {
            return self.unboxed_tuple_rest(vec![None], loc);
        }
        // UnboxedSums: `(# | e | #)` is alternative 1 of 3, built as a constructor.
        loop {
            if self.at_res(ROp::Bar) {
                self.bump();
                lead += 1;
            } else if let Tok::VarSym(s) = self.tok().clone() {
                if !s.is_empty() && s.bytes().all(|b| b == b'|') {
                    lead += s.len();
                    self.bump();
                } else {
                    break;
                }
            } else {
                break;
            }
        }
        let first = self.list_elem()?;
        let mut trail = 0usize;
        let mut closed_hash = false;
        loop {
            if self.at_res(ROp::Bar) {
                self.bump();
                trail += 1;
            } else if let Tok::VarSym(s) = self.tok().clone() {
                if !s.is_empty() && s.bytes().all(|b| b == b'|') {
                    trail += s.len();
                    self.bump();
                } else if s.len() > 1
                    && s.ends_with('#')
                    && s[..s.len() - 1].bytes().all(|b| b == b'|')
                    && *self.peek_raw(1) == Tok::Special(')')
                {
                    trail += s.len() - 1;
                    self.bump();
                    closed_hash = true;
                    break;
                } else {
                    break;
                }
            } else {
                break;
            }
        }
        if lead + trail > 0 {
            if !closed_hash {
                if !self.at_varsym("#") {
                    return self.unexpected();
                }
                self.bump();
            }
            self.expect_special(')')?;
            let con = QName::unqual(format!("(#_{lead}|{}#)", lead + trail + 1));
            return Ok(Expr::App(Box::new(Expr::Con(con, loc)), Box::new(first)));
        }
        if self.at_varsym("#") {
            self.bump();
            self.expect_special(')')?;
            return Ok(first);
        }
        return self.unboxed_tuple_rest(vec![Some(first)], loc);
    }

    /// Without UnboxedTuples, whether the parenthesis just opened (at its `#`) ends in `#)`, as
    /// an unboxed tuple written without the extension does; otherwise `(# e)` is a section of the
    /// operator `#` (tidal-core: `(# crush 3)`).
    fn paren_closes_with_hash(&self) -> bool {
        let mut depth = 0usize;
        let mut k = 1;
        while self.pos + k < self.toks.len() {
            match self.peek_raw(k) {
                Tok::Special('(' | '[' | '{') => depth += 1,
                Tok::Special(')' | ']' | '}') => {
                    if depth == 0 {
                        return matches!(self.peek_raw(k - 1), Tok::VarSym(s) if s.ends_with('#'));
                    }
                    depth -= 1;
                }
                Tok::Eof => return false,
                _ => {}
            }
            k += 1;
        }
        false
    }

    /// Parenthesised expressions: unit, operators, sections, tuples, plain parens.
    fn paren_expr(&mut self, loc: Loc) -> PResult<Expr> {
        self.bump();
        // UnboxedTuples / UnboxedSums: `(##)` is the unboxed unit, lexed as one symbol. Without
        // either extension, `(##)` is the ordinary operator `##` in parentheses.
        if (self.exts.is_on("UnboxedTuples") || self.exts.is_on("UnboxedSums"))
            && self.at_varsym("##")
            && *self.peek_raw(1) == Tok::Special(')')
        {
            self.bump();
            self.bump();
            return Ok(Expr::Con(QName::unqual("()"), loc));
        }
        // `(#)` is the operator `#` in parens, not an unboxed tuple opener.
        if self.at_varsym("#") && *self.peek_raw(1) == Tok::Special(')') {
            let oloc = self.loc();
            self.bump();
            self.bump();
            return Ok(Expr::Var(QName::unqual("#"), oloc));
        }
        // UnboxedTuples: `(# a, b #)` is an ordinary tuple here. With the extension on, `(#`
        // opens one even with no space after it (`(#q, r#)`). With UnboxedSums, `(#|a #)` lexes
        // `#|` as one symbol.
        let adjacent_open_hash = self.pos > 0
            && self.toks[self.pos - 1].end_line == self.raw().line
            && self.toks[self.pos - 1].end_col + 1 == self.raw().col;
        let unboxed_open = match self.tok() {
            Tok::VarSym(s)
                if s == "#"
                    && !(self.at_overloaded_label().is_some() && !adjacent_open_hash)
                    && (self.exts.is_on("UnboxedTuples")
                        || self.exts.is_on("UnboxedSums")
                        || (self.raw().space_after && self.paren_closes_with_hash())) =>
            {
                Some(0usize)
            }
            Tok::VarSym(s) if self.exts.is_on("UnboxedSums") && s.starts_with('#') && s.len() > 1 && s[1..].bytes().all(|b| b == b'|') => Some(s.len() - 1),
            _ => None,
        };
        if let Some(lead) = unboxed_open {
            // Inside it, `#)` closes it (elsewhere, without UnboxedTuples, `(e #)` is a section).
            self.in_unboxed += 1;
            let r = self.unboxed_paren(lead, loc);
            self.in_unboxed -= 1;
            return r;
        }
        // OverloadedRecordDot: `(.field)` or `(.f.g)` is the field projection function.
        if self.exts.is_on("OverloadedRecordDot")
            && self.at_varsym(".")
            && !self.raw().space_after
            && matches!(self.peek_raw(1), Tok::VarId(_))
        {
            // Look ahead to ensure this is a pure dot-projection chain `(.f1.f2...)` ending at `)`.
            let mut k = 0usize;
            let mut ok = false;
            loop {
                if *self.peek_raw(k) == Tok::VarSym(".".into())
                    && matches!(self.peek_raw(k + 1), Tok::VarId(_))
                {
                    k += 2;
                    if *self.peek_raw(k) == Tok::Special(')') {
                        ok = true;
                        break;
                    }
                } else {
                    break;
                }
            }
            if ok {
                let mut fields = Vec::new();
                while self.at_varsym(".") {
                    let floc = self.loc();
                    self.bump();
                    let field = match self.tok().clone() {
                        Tok::VarId(f) => f,
                        _ => return self.unexpected(),
                    };
                    self.bump();
                    fields.push((field, floc));
                }
                self.expect_special(')')?;
                if fields.len() == 1 {
                    let (field, floc) = fields.pop().unwrap();
                    return Ok(self.mk_get_field(field, floc));
                }
                let param = "ord%x".to_string();
                let mut body = Expr::Var(QName::unqual(param.clone()), loc);
                for (field, floc) in fields {
                    body = Expr::App(Box::new(self.mk_get_field(field, floc)), Box::new(body));
                }
                return Ok(Expr::Lam(vec![Pat::Var(param, loc)], Box::new(body), loc));
            }
        }
        if self.at_special(')') {
            self.bump();
            return Ok(Expr::Con(QName::unqual("()"), loc));
        }
        if self.at_kw(Kw::Type) {
            if !self.exts.is_on("ExplicitNamespaces") {
                return self.err("The ‘type’ namespace requires ExplicitNamespaces");
            }
            self.bump();
            let t = self.sigtype()?;
            self.expect_special(')')?;
            return Ok(Expr::EmbType(t, loc));
        }
        if self.at_special(',') {
            return self.tuple_rest(vec![None], loc);
        }
        // `(op)` names an operator; `(op e)` is a right section.
        // `(!x)` is a bang pattern, `($x)`/`($(e))` a splice, `(-5)` under LexicalNegation a
        // negated atom, and `(#foo)` an overloaded label.
        let bang_pattern = (self.at_varsym("!") && self.is_prefix_occurrence())
            || self.at_splice()
            || self.at_lexical_neg()
            || self.at_overloaded_label().is_some()
            || self.at_implicit_param().is_some();
        if let Some((op, oloc)) = self.peek_operator_token().filter(|_| !bang_pattern) {
            let is_minus = op.name == "-" && op.qual.is_none();
            if self.peek_raw(self.operator_width()) == &Tok::Special(')') {
                for _ in 0..self.operator_width() {
                    self.bump();
                }
                self.bump();
                return Ok(if op.name.starts_with(':') {
                    Expr::Con(op, oloc)
                } else {
                    Expr::Var(op, oloc)
                });
            }
            if !is_minus || self.exts.is_on("LexicalNegation") {
                for _ in 0..self.operator_width() {
                    self.bump();
                }
                let e = self.infix_expr()?;
                self.expect_special(')')?;
                return Ok(Expr::RightSection(op, Box::new(e), loc));
            }
        }

        let (first, sect) = self.infix_expr_sect()?;
        if let Some((op, _)) = sect {
            self.expect_special(')')?;
            return Ok(Expr::LeftSection(Box::new(first), op, loc));
        }
        let first = if self.at_res(ROp::DColon) {
            self.bump();
            let t = self.sigtype()?;
            Expr::Sig(Box::new(first), t, loc)
        } else {
            first
        };
        if self.at_special(',') {
            return self.tuple_rest(vec![Some(first)], loc);
        }
        if self.at_special(';') {
            return self.or_pat_rest(vec![first], loc);
        }
        if self.at_res(ROp::RArrow) {
            // ViewPatterns: `(f -> p)`, converted to a pattern by `expr_to_pat`.
            self.bump();
            let pat = self.list_elem()?;
            let view = Expr::ViewPat(Box::new(first), Box::new(pat), loc);
            // The first element of a tuple pattern: `(f -> p, g -> q)`.
            if self.at_special(',') {
                return self.tuple_rest(vec![Some(view)], loc);
            }
            // The first alternative of an or-pattern: `(f -> p; g -> q)`.
            if self.at_special(';') {
                return self.or_pat_rest(vec![view], loc);
            }
            self.expect_special(')')?;
            return Ok(view);
        }
        self.expect_special(')')?;
        Ok(first)
    }

    /// Alternatives of a parenthesised or-pattern `(p1; p2; ...)` after the first.
    fn or_pat_rest(&mut self, mut alts: Vec<Expr>, loc: Loc) -> PResult<Expr> {
        if !self.exts.is_on("OrPatterns") {
            return Err(ParseError {
                line: loc.line,
                col: loc.col,
                msg: "Illegal or-pattern\nEnable OrPatterns to use or-patterns.".into(),
            });
        }
        while self.at_special(';') {
            self.bump();
            alts.push(self.list_elem()?);
        }
        self.expect_special(')')?;
        Ok(Expr::OrPat(alts, loc))
    }

    /// The operator token at the cursor, without consuming it, if any.
    fn peek_operator_token(&self) -> Option<(QName, Loc)> {
        if !self.real() {
            return None;
        }
        let loc = self.loc();
        match self.tok().clone() {
            Tok::VarSym(s) | Tok::ConSym(s) => Some((QName::unqual(s), loc)),
            Tok::QVarSym(m, s) | Tok::QConSym(m, s) => Some((
                QName {
                    qual: Some(m),
                    name: s,
                },
                loc,
            )),
            Tok::Special('`') => match self.peek_raw(1).clone() {
                Tok::VarId(s) | Tok::ConId(s) => Some((QName::unqual(s), loc)),
                Tok::QVarId(m, s) | Tok::QConId(m, s) => Some((
                    QName {
                        qual: Some(m),
                        name: s,
                    },
                    loc,
                )),
                _ => None,
            },
            _ => None,
        }
    }

    /// Number of tokens an operator occupies at the cursor (1, or 3 with backticks).
    fn operator_width(&self) -> usize {
        match self.tok() {
            Tok::Special('`') => 3,
            _ => 1,
        }
    }

    /// Elements of an unboxed tuple after the first, up to `#)`.
    fn unboxed_tuple_rest(&mut self, mut elems: Vec<Option<Expr>>, loc: Loc) -> PResult<Expr> {
        while self.at_special(',') {
            self.bump();
            if self.at_special(',') || self.at_varsym("#") {
                elems.push(None);
            } else {
                elems.push(Some(self.list_elem()?));
            }
        }
        if !self.at_varsym("#") {
            return self.unexpected();
        }
        self.bump();
        self.expect_special(')')?;
        if elems.iter().any(Option::is_none) && elems.iter().any(Option::is_some) {
            self.require_ext("TupleSections")?;
        }
        Ok(Expr::Tuple(elems, loc))
    }

    /// Elements of a tuple after the first; `elems` holds what has been read so far.
    fn tuple_rest(&mut self, mut elems: Vec<Option<Expr>>, loc: Loc) -> PResult<Expr> {
        while self.at_special(',') {
            self.bump();
            if self.at_special(',') || self.at_special(')') {
                elems.push(None);
            } else {
                elems.push(Some(self.list_elem()?));
            }
        }
        self.expect_special(')')?;
        if elems.iter().any(Option::is_none) && elems.iter().any(Option::is_some) {
            self.require_ext("TupleSections")?;
        }
        Ok(Expr::Tuple(elems, loc))
    }

    /// An element of a list, tuple, or unboxed tuple/sum, which in a pattern may be a
    /// (possibly chained) view pattern (`f -> p`, `f -> g -> p`).
    fn list_elem(&mut self) -> PResult<Expr> {
        let l = self.loc();
        let e = self.expr()?;
        if self.at_res(ROp::RArrow) {
            self.bump();
            let pat = self.list_elem()?;
            return Ok(Expr::ViewPat(Box::new(e), Box::new(pat), l));
        }
        Ok(e)
    }

    fn bracket_expr(&mut self, loc: Loc) -> PResult<Expr> {
        self.bump();
        if self.at_special(']') {
            self.bump();
            if self.exts.is_on("OverloadedLists") {
                return Ok(Expr::List(Vec::new(), loc));
            }
            return Ok(Expr::Con(QName::unqual("[]"), loc));
        }
        let first = self.list_elem()?;
        if self.at_res(ROp::DotDot) {
            self.bump();
            let to = if self.at_special(']') {
                None
            } else {
                Some(Box::new(self.expr()?))
            };
            self.expect_special(']')?;
            return Ok(Expr::ArithSeq {
                from: Box::new(first),
                then: None,
                to,
                loc,
            });
        }
        if self.at_res(ROp::Bar) {
            let mut branches = Vec::new();
            while self.at_res(ROp::Bar) {
                if !branches.is_empty() {
                    self.require_ext("ParallelListComp")?;
                }
                self.bump();
                let mut quals = Vec::new();
                loop {
                    if self.exts.is_on("TransformListComp") && self.at_kw(Kw::Then) {
                        let q = self.transform_qual(std::mem::take(&mut quals))?;
                        quals.push(q);
                    } else {
                        quals.push(self.stmt()?);
                    }
                    if !self.at_special(',') {
                        break;
                    }
                    self.bump();
                }
                branches.push(quals);
            }
            self.expect_special(']')?;
            if self.exts.is_on("MonadComprehensions") && branches.len() == 1 {
                return Ok(monad_comprehension(first, branches.pop().unwrap_or_default(), loc));
            }
            return Ok(Expr::ListComp(Box::new(first), branches, loc));
        }
        let mut elems = vec![first];
        if self.at_special(',') {
            self.bump();
            let second = self.list_elem()?;
            if self.at_res(ROp::DotDot) {
                self.bump();
                let to = if self.at_special(']') {
                    None
                } else {
                    Some(Box::new(self.expr()?))
                };
                self.expect_special(']')?;
                let from = elems.pop().expect("first element present");
                return Ok(Expr::ArithSeq {
                    from: Box::new(from),
                    then: Some(Box::new(second)),
                    to,
                    loc,
                });
            }
            elems.push(second);
            while self.at_special(',') {
                self.bump();
                elems.push(self.list_elem()?);
            }
        }
        self.expect_special(']')?;
        Ok(Expr::List(elems, loc))
    }

    /// A TransformListComp qualifier `then f`, `then f by e`, `then group using f` or
    /// `then group by e using f`, applied to the qualifiers `prev` before it. It becomes one
    /// generator over the transformed list of the tuples of their variables `vs`:
    /// `vs <- f (\vs -> e) [vs | prev]`; a group form rebinds each variable to the list of its
    /// values in the group: `vs <- map (\g -> (map (\vs -> v1) g, ..)) (f (\vs -> e) [vs | prev])`.
    fn transform_qual(&mut self, prev: Vec<Stmt>) -> PResult<Stmt> {
        let loc = self.loc();
        self.expect_kw(Kw::Then)?;
        let saved = self.tlc_stop;
        self.tlc_stop = true;
        let parsed = (|| -> PResult<(Expr, Option<Expr>, bool)> {
            if self.at_varid("group") {
                self.bump();
                let by = if self.at_varid("by") {
                    self.bump();
                    Some(self.expr()?)
                } else {
                    None
                };
                if !self.at_varid("using") {
                    return self.err("expected `using` in a `then group` qualifier");
                }
                self.bump();
                Ok((self.expr()?, by, true))
            } else {
                let f = self.expr()?;
                let by = if self.at_varid("by") {
                    self.bump();
                    Some(self.expr()?)
                } else {
                    None
                };
                Ok((f, by, false))
            }
        })();
        self.tlc_stop = saved;
        let (f, by, group) = parsed?;
        let mut vars: Vec<String> = Vec::new();
        for st in &prev {
            match st {
                Stmt::Bind { pat, .. } => vars.extend(crate::rename::pat_vars(pat).into_iter().map(|(v, _)| v)),
                Stmt::Let { decls, .. } => {
                    for d in decls {
                        let d = match d {
                            Decl::MultBind { decl, .. } => decl.as_ref(),
                            other => other,
                        };
                        match d {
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
        let mut seen = std::collections::HashSet::new();
        vars.retain(|v| seen.insert(v.clone()));
        let var_e = |v: &str| Expr::Var(QName::unqual(v.to_string()), loc);
        let tup_p = |vars: &[String]| match vars {
            [] => Pat::Con(QName::unqual("()"), vec![], loc),
            [v] => Pat::Var(v.clone(), loc),
            _ => Pat::Tuple(vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc),
        };
        let tup_e = |items: Vec<Expr>| match items.len() {
            0 => Expr::Con(QName::unqual("()"), loc),
            1 => items.into_iter().next().unwrap(),
            _ => Expr::Tuple(items.into_iter().map(Some).collect(), loc),
        };
        let app = |a: Expr, b: Expr| Expr::App(Box::new(a), Box::new(b));
        let map_e = || Expr::Var(QName { qual: Some("%G:GHC.Internal.Base".into()), name: "map".into() }, loc);
        let list = Expr::ListComp(Box::new(tup_e(vars.iter().map(|v| var_e(v)).collect())), vec![prev], loc);
        let mut fe = f;
        if let Some(b) = by {
            fe = app(fe, Expr::Lam(vec![tup_p(&vars)], Box::new(b), loc));
        }
        let mut expr = app(fe, list);
        if group {
            let g = "tlc'group".to_string();
            let cols = vars
                .iter()
                .map(|v| app(app(map_e(), Expr::Lam(vec![tup_p(&vars)], Box::new(var_e(v)), loc)), var_e(&g)))
                .collect();
            let regroup = Expr::Lam(vec![Pat::Var(g, loc)], Box::new(tup_e(cols)), loc);
            expr = app(app(map_e(), regroup), expr);
        }
        Ok(Stmt::Bind { pat: tup_p(&vars), expr, loc })
    }

    /// A statement in `do`, a guard, or a comprehension qualifier.
    pub(super) fn stmt(&mut self) -> PResult<Stmt> {
        self.stmt_in_qdo(None)
    }

    fn stmt_in_qdo(&mut self, qual: Option<&str>) -> PResult<Stmt> {
        let loc = self.loc();
        if self.at_varid("rec") && self.exts.is_on("RecursiveDo") {
            self.bump();
            let stmts = self.block(|p| p.stmt_in_qdo(qual))?;
            return Ok(rec_stmt(stmts, qual, loc));
        }
        if self.at_kw(Kw::Let) {
            self.bump();
            let decls = group_binds(self.block(|p| p.local_decl())?);
            if self.at_kw(Kw::In) {
                self.bump();
                let body = self.expr()?;
                return Ok(Stmt::Expr {
                    expr: Expr::Let(decls, Box::new(body), loc),
                    loc,
                });
            }
            return Ok(Stmt::Let { decls, loc });
        }
        let e = self.expr()?;
        if self.at_res(ROp::LArrow) {
            self.bump();
            let pat = self.expr_to_pat(e)?;
            let expr = self.expr()?;
            return Ok(Stmt::Bind { pat, expr, loc });
        }
        Ok(Stmt::Expr { expr: e, loc })
    }

    /// A case alternative: `pat -> e` or `pat | guard -> e`, with optional `where`.
    fn case_alternatives(&mut self, loc: Loc) -> PResult<Vec<Alt>> {
        let alts = self.block(|p| p.alt())?;
        if alts.is_empty() && !self.exts.is_on("EmptyCase") {
            return Err(ParseError {
                line: loc.line,
                col: loc.col,
                msg: "A case expression without alternatives requires EmptyCase".into(),
            });
        }
        Ok(alts)
    }

    /// Parses `\cases { p1 .. pn -> rhs; ... }` (GHC 9.4+ `LambdaCase`).
    fn lam_cases(&mut self, loc: Loc) -> PResult<Expr> {
        let rows = self.cases_block(|p| p.cases_alt())?;
        let Some((first_pats, _, _)) = rows.first() else {
            return Err(ParseError {
                line: loc.line,
                col: loc.col,
                msg: "Empty list of alternatives is not allowed in \\cases expression".into(),
            });
        };
        let arity = first_pats.len();
        for (pats, _, alt_loc) in &rows {
            if pats.len() != arity {
                return Err(ParseError {
                    line: alt_loc.line,
                    col: alt_loc.col,
                    msg: format!(
                        "\\cases alternatives have differing numbers of arguments ({arity} vs {})",
                        pats.len()
                    ),
                });
            }
        }
        match arity {
            0 => {
                let alts = rows
                    .into_iter()
                    .map(|(_, rhs, l)| Alt {
                        pat: Pat::Con(QName::unqual("()"), vec![], l),
                        rhs,
                        loc: l,
                    })
                    .collect();
                Ok(Expr::Case(Box::new(Expr::Con(QName::unqual("()"), loc)), alts, loc))
            }
            1 => {
                let alts = rows
                    .into_iter()
                    .map(|(mut pats, rhs, l)| Alt {
                        pat: pats.pop().unwrap(),
                        rhs,
                        loc: l,
                    })
                    .collect();
                Ok(Expr::LamCase(alts, loc))
            }
            _ => {
                let names: Vec<String> = (0..arity)
                    .map(|i| format!("_lcases'{i}'{}_{}", loc.line, loc.col))
                    .collect();
                let lam_pats = names.iter().map(|n| Pat::Var(n.clone(), loc)).collect();
                let scrut_elems = names
                    .iter()
                    .map(|n| Some(Expr::Var(QName::unqual(n.clone()), loc)))
                    .collect();
                let alts = rows
                    .into_iter()
                    .map(|(pats, rhs, l)| Alt {
                        pat: Pat::Tuple(pats, l),
                        rhs,
                        loc: l,
                    })
                    .collect();
                let body = Expr::Case(Box::new(Expr::Tuple(scrut_elems, loc)), alts, loc);
                Ok(Expr::Lam(lam_pats, Box::new(body), loc))
            }
        }
    }

    fn cases_alt(&mut self) -> PResult<(Vec<Pat>, Rhs, Loc)> {
        let loc = self.loc();
        let mut pats = Vec::new();
        while !self.at_res(ROp::RArrow) && !self.at_res(ROp::Bar) {
            let a = self.aexp_postfix()?;
            pats.push(self.expr_to_pat(a)?);
        }
        let rhs = self.rhs(ROp::RArrow)?;
        Ok((pats, rhs, loc))
    }

    pub(super) fn alt(&mut self) -> PResult<Alt> {
        let loc = self.loc();
        let e = self.infix_expr()?;
        let pat = self.expr_to_pat(e)?;
        let rhs = self.rhs(ROp::RArrow)?;
        Ok(Alt { pat, rhs, loc })
    }

    pub(super) fn guard_stmts(&mut self) -> PResult<Vec<Stmt>> {
        let mut stmts = vec![self.stmt()?];
        while self.at_special(',') {
            self.bump();
            stmts.push(self.stmt()?);
        }
        Ok(stmts)
    }

    pub(super) fn require_ext(&self, name: &str) -> PResult<()> {
        if self.exts.is_on(name) {
            Ok(())
        } else {
            self.err(format!("Illegal syntax: enable the {name} extension"))
        }
    }
}

/// Builds the flat operator chain, or the single operand when there is no operator.
fn collapse(mut items: Vec<OpItem>, loc: Loc) -> Expr {
    if items.len() == 1 {
        if let Some(OpItem::Operand(_)) = items.first() {
            if let Some(OpItem::Operand(e)) = items.pop() {
                return e;
            }
        }
    }
    Expr::OpChain(items, loc)
}

/// The variables a statement list binds, in order of first binding.
fn stmt_binders(stmts: &[Stmt]) -> Vec<String> {
    use crate::rename::pat_vars;
    let mut out: Vec<String> = Vec::new();
    let add = |name: String, out: &mut Vec<String>| {
        if !out.contains(&name) {
            out.push(name);
        }
    };
    for s in stmts {
        match s {
            Stmt::Bind { pat, .. } => {
                for (n, _) in pat_vars(pat) {
                    add(n, &mut out);
                }
            }
            Stmt::Let { decls, .. } => {
                for d in decls {
                    let d = match d {
                        Decl::MultBind { decl, .. } => decl.as_ref(),
                        other => other,
                    };
                    match d {
                        Decl::Fun { name, .. } => add(name.clone(), &mut out),
                        Decl::PatBind { pat, .. } => {
                            for (n, _) in pat_vars(pat) {
                                add(n, &mut out);
                            }
                        }
                        _ => {}
                    }
                }
            }
            Stmt::Expr { .. } => {}
        }
    }
    out
}

/// Segments an `mdo` statement sequence into minimal contiguous `rec` blocks: only statements
/// participating in a backward reference (or a self-recursive monadic bind) are wrapped in `mfix`,
/// leaving non-recursive statements (including trailing `IO` reads/writes) outside `rec`.
fn segment_mdo_stmts(stmts: Vec<Stmt>, qual: Option<&str>, loc: Loc) -> Vec<Stmt> {
    use std::collections::HashSet;
    let n = stmts.len();
    if n <= 1 {
        return stmts;
    }
    let defs: Vec<HashSet<String>> = stmts
        .iter()
        .map(|s| stmt_binders(std::slice::from_ref(s)).into_iter().collect())
        .collect();
    let uses: Vec<HashSet<String>> = stmts
        .iter()
        .map(|s| {
            let mut free = HashSet::new();
            let mut bound = HashSet::new();
            stmt_free_vars(s, &mut bound, &mut free);
            free
        })
        .collect();

    // Find every backward-reference span [i..=j] where statement i references a variable not
    // already bound by an earlier statement (< i) and bound by statement j (>= i).
    let mut spans: Vec<(usize, usize)> = Vec::new();
    let mut defs_before: HashSet<String> = HashSet::new();
    for i in 0..n {
        let mut furthest: Option<usize> = None;
        for v in &uses[i] {
            if defs_before.contains(v) {
                continue;
            }
            let start_j = if matches!(stmts[i], Stmt::Bind { .. }) { i } else { i + 1 };
            if let Some(j) = (start_j..n).find(|&k| defs[k].contains(v)) {
                furthest = Some(furthest.map_or(j, |cur| cur.max(j)));
            }
        }
        if let Some(j) = furthest {
            spans.push((i, j));
        }
        defs_before.extend(defs[i].iter().cloned());
    }

    // Merge overlapping contiguous spans.
    let mut merged: Vec<(usize, usize)> = Vec::new();
    for (lo, hi) in spans {
        if let Some(last) = merged.last_mut() {
            if lo <= last.1 {
                last.1 = last.1.max(hi);
                continue;
            }
        }
        merged.push((lo, hi));
    }

    let mut iter = stmts.into_iter().enumerate().peekable();
    let mut out = Vec::new();
    let mut m_idx = 0;
    while let Some((idx, stmt)) = iter.next() {
        if let Some(&(lo, hi)) = merged.get(m_idx) {
            if idx == lo {
                let mut seg = vec![stmt];
                while let Some(&(next_idx, _)) = iter.peek() {
                    if next_idx <= hi {
                        seg.push(iter.next().unwrap().1);
                    } else {
                        break;
                    }
                }
                out.push(rec_stmt(seg, qual, loc));
                m_idx += 1;
                continue;
            }
        }
        out.push(stmt);
    }
    out
}

fn stmt_free_vars(s: &Stmt, bound: &mut std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    match s {
        Stmt::Bind { pat, expr, .. } => {
            pat_free_vars(pat, bound, free);
            expr_free_vars(expr, bound, free);
        }
        Stmt::Expr { expr, .. } => expr_free_vars(expr, bound, free),
        Stmt::Let { decls, .. } => {
            let mut inner = bound.clone();
            for v in stmt_binders(std::slice::from_ref(s)) {
                inner.insert(v);
            }
            for d in decls {
                decl_free_vars(d, &inner, free);
            }
        }
    }
}

fn stmts_free_vars(stmts: &[Stmt], bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    let mut inner = bound.clone();
    for s in stmts {
        stmt_free_vars(s, &mut inner, free);
        for v in stmt_binders(std::slice::from_ref(s)) {
            inner.insert(v);
        }
    }
}

fn decl_free_vars(d: &Decl, bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    match d {
        Decl::MultBind { decl, .. } => decl_free_vars(decl, bound, free),
        Decl::Fun { clauses, .. } => {
            for cl in clauses {
                let mut inner = bound.clone();
                for p in &cl.pats {
                    pat_free_vars(p, &inner, free);
                    for (v, _) in crate::rename::pat_vars(p) {
                        inner.insert(v);
                    }
                }
                rhs_free_vars(&cl.rhs, &inner, free);
            }
        }
        Decl::PatBind { pat, rhs, .. } => {
            pat_free_vars(pat, bound, free);
            rhs_free_vars(rhs, bound, free);
        }
        Decl::Many(ds) => {
            for sub in ds {
                decl_free_vars(sub, bound, free);
            }
        }
        _ => {}
    }
}

fn rhs_free_vars(rhs: &Rhs, bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    let mut inner = bound.clone();
    if !rhs.wheres.is_empty() {
        let dummy = Stmt::Let { decls: rhs.wheres.clone(), loc: Loc::default() };
        for v in stmt_binders(&[dummy]) {
            inner.insert(v);
        }
        for d in &rhs.wheres {
            decl_free_vars(d, &inner, free);
        }
    }
    match &rhs.body {
        Body::Plain(e) => expr_free_vars(e, &inner, free),
        Body::Guarded(gs) => {
            for (gstmts, e) in gs {
                let mut gbound = inner.clone();
                for gs in gstmts {
                    stmt_free_vars(gs, &mut gbound, free);
                    for v in stmt_binders(std::slice::from_ref(gs)) {
                        gbound.insert(v);
                    }
                }
                expr_free_vars(e, &gbound, free);
            }
        }
    }
}

fn pat_free_vars(p: &Pat, bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    match p {
        Pat::View(e, inner, _) => {
            expr_free_vars(e, bound, free);
            pat_free_vars(inner, bound, free);
        }
        Pat::Splice(e, _) => expr_free_vars(e, bound, free),
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            for x in ps {
                pat_free_vars(x, bound, free);
            }
        }
        Pat::Rec { fields, .. } => {
            for (_, mp) in fields {
                if let Some(x) = mp {
                    pat_free_vars(x, bound, free);
                }
            }
        }
        Pat::As(_, x, _) | Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::Sig(x, _, _) => {
            pat_free_vars(x, bound, free);
        }
        Pat::OpChain(items, _) => {
            for it in items {
                if let PatOpItem::Operand(x) = it {
                    pat_free_vars(x, bound, free);
                }
            }
        }
        Pat::PatSyn(_, x, _, _) => pat_free_vars(x, bound, free),
        Pat::Var(..) | Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) | Pat::TyArg(..) | Pat::EmbType(..) => {}
    }
}

fn expr_free_vars(e: &Expr, bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>) {
    let record_q = |q: &QName, bound: &std::collections::HashSet<String>, free: &mut std::collections::HashSet<String>| {
        if q.qual.is_none() && !bound.contains(&q.name) {
            free.insert(q.name.clone());
        }
    };
    match e {
        Expr::Var(q, _) => record_q(q, bound, free),
        Expr::Con(..) | Expr::Lit(..) | Expr::IPVar(..) | Expr::Wild(_) | Expr::NameQuote(..) | Expr::QuoteType(..) | Expr::EmbType(..) => {}
        Expr::App(f, a) => {
            expr_free_vars(f, bound, free);
            expr_free_vars(a, bound, free);
        }
        Expr::TyApp(f, _, _) | Expr::Sig(f, _, _) | Expr::AsPat(_, f, _) | Expr::LazyPat(f, _) | Expr::BangPat(f, _) | Expr::Splice(_, f, _) => {
            expr_free_vars(f, bound, free);
        }
        Expr::OrPat(alts, _) => {
            for a in alts {
                expr_free_vars(a, bound, free);
            }
        }
        Expr::OpChain(items, _) => {
            for it in items {
                match it {
                    OpItem::Operand(x) => expr_free_vars(x, bound, free),
                    OpItem::Op(q, _) => record_q(q, bound, free),
                    OpItem::Neg(_) => {}
                }
            }
        }
        Expr::ViewPat(a, b, _) => {
            expr_free_vars(a, bound, free);
            expr_free_vars(b, bound, free);
        }
        Expr::Lam(ps, body, _) => {
            let mut inner = bound.clone();
            for p in ps {
                pat_free_vars(p, &inner, free);
                for (v, _) in crate::rename::pat_vars(p) {
                    inner.insert(v);
                }
            }
            expr_free_vars(body, &inner, free);
        }
        Expr::Let(ds, body, _) => {
            let mut inner = bound.clone();
            let dummy = Stmt::Let { decls: ds.clone(), loc: Loc::default() };
            for v in stmt_binders(&[dummy]) {
                inner.insert(v);
            }
            for d in ds {
                decl_free_vars(d, &inner, free);
            }
            expr_free_vars(body, &inner, free);
        }
        Expr::If(c, t, f, _) => {
            expr_free_vars(c, bound, free);
            expr_free_vars(t, bound, free);
            expr_free_vars(f, bound, free);
        }
        Expr::MultiIf(gs, _) => {
            for (gstmts, rhs) in gs {
                let mut gbound = bound.clone();
                for gs in gstmts {
                    stmt_free_vars(gs, &mut gbound, free);
                    for v in stmt_binders(std::slice::from_ref(gs)) {
                        gbound.insert(v);
                    }
                }
                expr_free_vars(rhs, &gbound, free);
            }
        }
        Expr::Case(s, alts, _) => {
            expr_free_vars(s, bound, free);
            for a in alts {
                let mut inner = bound.clone();
                pat_free_vars(&a.pat, &inner, free);
                for (v, _) in crate::rename::pat_vars(&a.pat) {
                    inner.insert(v);
                }
                rhs_free_vars(&a.rhs, &inner, free);
            }
        }
        Expr::LamCase(alts, _) => {
            for a in alts {
                let mut inner = bound.clone();
                pat_free_vars(&a.pat, &inner, free);
                for (v, _) in crate::rename::pat_vars(&a.pat) {
                    inner.insert(v);
                }
                rhs_free_vars(&a.rhs, &inner, free);
            }
        }
        Expr::Do(stmts, _) | Expr::QDo(_, stmts, _) => stmts_free_vars(stmts, bound, free),
        Expr::Tuple(xs, _) => {
            for x in xs.iter().flatten() {
                expr_free_vars(x, bound, free);
            }
        }
        Expr::List(xs, _) => {
            for x in xs {
                expr_free_vars(x, bound, free);
            }
        }
        Expr::ArithSeq { from, then, to, .. } => {
            expr_free_vars(from, bound, free);
            if let Some(x) = then { expr_free_vars(x, bound, free); }
            if let Some(x) = to { expr_free_vars(x, bound, free); }
        }
        Expr::ListComp(body, branches, _) => {
            let mut inner = bound.clone();
            for b in branches {
                let mut bbound = bound.clone();
                for s in b {
                    stmt_free_vars(s, &mut bbound, free);
                    for v in stmt_binders(std::slice::from_ref(s)) {
                        bbound.insert(v.clone());
                        inner.insert(v);
                    }
                }
            }
            expr_free_vars(body, &inner, free);
        }
        Expr::LeftSection(x, op, _) | Expr::RightSection(op, x, _) => {
            expr_free_vars(x, bound, free);
            record_q(op, bound, free);
        }
        Expr::RecCon { fields, .. } => {
            for (f, mv) in fields {
                match mv {
                    Some(v) => expr_free_vars(v, bound, free),
                    None => record_q(&QName::unqual(f.name.clone()), bound, free),
                }
            }
        }
        Expr::RecUpd(r, fields, _) => {
            expr_free_vars(r, bound, free);
            for (f, mv) in fields {
                match mv {
                    Some(v) => expr_free_vars(v, bound, free),
                    None => record_q(&QName::unqual(f.name.clone()), bound, free),
                }
            }
        }
        Expr::Quote(_, Some(x), _) => expr_free_vars(x, bound, free),
        Expr::Quote(_, None, _) => {}
        Expr::QuotePat(p, _) => pat_free_vars(p, bound, free),
        Expr::QuoteDecls(ds, _) => {
            for d in ds {
                decl_free_vars(d, bound, free);
            }
        }
    }
}

/// `rec { ss }` binds the variables of `ss` through a fixed point:
/// `(v1, .., vn) <- mfix (\ ~(v1, .., vn) -> do { ss; return (v1, .., vn) })`.
fn rec_stmt(stmts: Vec<Stmt>, qual: Option<&str>, loc: Loc) -> Stmt {
    let mk_do = |ss: Vec<Stmt>| match qual {
        Some(m) => Expr::QDo(m.to_string(), ss, loc),
        None => Expr::Do(ss, loc),
    };
    let vars = stmt_binders(&stmts);
    if vars.is_empty() {
        return Stmt::Expr { expr: mk_do(stmts), loc };
    }
    let ret_fn = match qual {
        Some(m) => Expr::Var(QName { qual: Some(m.into()), name: "return".into() }, loc),
        None => Expr::Var(QName { qual: Some("%Base".into()), name: "return".into() }, loc),
    };
    let mfix_fn = match qual {
        Some(m) => Expr::Var(QName { qual: Some(m.into()), name: "mfix".into() }, loc),
        // `mfix` of Control.Monad.Fix, whether or not the module imports it.
        None => Expr::Var(QName { qual: Some("%G:GHC.Internal.Control.Monad.Fix".into()), name: "mfix".into() }, loc),
    };
    let (pat, tuple) = if vars.len() == 1 {
        (Pat::Var(vars[0].clone(), loc), Expr::Var(QName::unqual(vars[0].clone()), loc))
    } else {
        (
            Pat::Tuple(vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc),
            Expr::Tuple(vars.iter().map(|v| Some(Expr::Var(QName::unqual(v.clone()), loc))).collect(), loc),
        )
    };
    let mut body = stmts;
    body.push(Stmt::Expr {
        expr: Expr::App(Box::new(ret_fn), Box::new(tuple)),
        loc,
    });
    let lam = Expr::Lam(
        vec![Pat::Lazy(Box::new(pat.clone()), loc)],
        Box::new(mk_do(body)),
        loc,
    );
    Stmt::Bind {
        pat,
        expr: Expr::App(Box::new(mfix_fn), Box::new(lam)),
        loc,
    }
}

/// The negation of a primitive literal.
fn negate_prim(p: crate::syntax::token::PrimLit) -> crate::syntax::token::PrimLit {
    use crate::syntax::token::PrimLit;
    let neg = |s: String| format!("-{s}");
    match p {
        PrimLit::Int(s) => PrimLit::Int(neg(s)),
        PrimLit::Word(s) => PrimLit::Word(neg(s)),
        PrimLit::Int8(s) => PrimLit::Int8(neg(s)),
        PrimLit::Word8(s) => PrimLit::Word8(neg(s)),
        PrimLit::Int16(s) => PrimLit::Int16(neg(s)),
        PrimLit::Word16(s) => PrimLit::Word16(neg(s)),
        PrimLit::Int32(s) => PrimLit::Int32(neg(s)),
        PrimLit::Word32(s) => PrimLit::Word32(neg(s)),
        PrimLit::Int64(s) => PrimLit::Int64(neg(s)),
        PrimLit::Word64(s) => PrimLit::Word64(neg(s)),
        PrimLit::Float(s) => PrimLit::Float(neg(s)),
        PrimLit::Double(s) => PrimLit::Double(neg(s)),
        other => other,
    }
}

/// The digits of a decimal literal (`1.5e3`) when its value is an integer, exactly.
fn integral_decimal(s: &str) -> Option<String> {
    let (mantissa, exp) = match s.find(['e', 'E']) {
        Some(i) => (&s[..i], s[i + 1..].parse::<i64>().ok()?),
        None => (s, 0),
    };
    let (int_part, frac_part) = mantissa.split_once('.').unwrap_or((mantissa, ""));
    let frac_part = frac_part.trim_end_matches('0');
    if exp < frac_part.len() as i64 {
        return None;
    }
    let mut digits = format!("{int_part}{frac_part}");
    for _ in 0..(exp - frac_part.len() as i64) {
        digits.push('0');
    }
    let digits = digits.trim_start_matches('0');
    Some(if digits.is_empty() { "0".to_string() } else { digits.to_string() })
}

/// A monad comprehension (`MonadComprehensions`): `[e | quals]` is `do { quals; return e }`, a
/// guard being `guard cond`.
fn monad_comprehension(body: Expr, quals: Vec<Stmt>, loc: Loc) -> Expr {
    let global = |m: &str, n: &str| Expr::Var(QName { qual: Some(format!("%G:{m}")), name: n.into() }, loc);
    let mut stmts: Vec<Stmt> = quals
        .into_iter()
        .map(|q| match q {
            Stmt::Expr { expr, loc } => {
                Stmt::Expr { expr: Expr::App(Box::new(global("GHC.Internal.Control.Monad", "guard")), Box::new(expr)), loc }
            }
            other => other,
        })
        .collect();
    let ret = Expr::App(Box::new(global("GHC.Internal.Base", "return")), Box::new(body));
    stmts.push(Stmt::Expr { expr: ret, loc });
    Expr::Do(stmts, loc)
}
