//! Top-level and local declarations.

use std::collections::HashMap;

use super::{group_binds, Ctx, InvisibleBinder, KindArgument, KindArgumentSite, KindSignatureRequirement, PResult, Parser};
use crate::syntax::ast::*;
use crate::syntax::token::{Kw, ROp, Tok};
use crate::syntax::ast::TypeEquation;

#[derive(Clone, Copy)]
struct ClassHeader<'a> {
    name: &'a str,
    complete_kind: bool,
}

impl Parser {
    pub(super) fn topdecl(&mut self, module: &str) -> PResult<Decl> {
        let loc = self.loc();
        match self.tok().clone() {
            Tok::Kw(Kw::Data) if self.real() => {
                self.bump();
                if self.at_varid("family") {
                    self.require_type_families()?;
                    self.bump();
                    return self.type_family(loc, module, true);
                }
                if self.at_kw(Kw::Instance) {
                    self.require_type_families()?;
                    self.bump();
                    return self.data_instance(false, &[], loc);
                }
                self.data_decl(false, loc)
            }
            Tok::Kw(Kw::Newtype) if self.real() => {
                self.bump();
                if self.at_kw(Kw::Instance) {
                    self.require_type_families()?;
                    self.bump();
                    return self.data_instance(true, &[], loc);
                }
                self.data_decl(true, loc)
            }
            Tok::Kw(Kw::Type) if self.real() => self.type_decl(loc, module),
            Tok::VarId(s) if s == "pattern" && self.real() && self.exts.is_on("PatternSynonyms") => {
                self.bump();
                self.pattern_decl(loc)
            }
            Tok::Kw(Kw::Class) if self.real() => self.class_decl(loc),
            Tok::Kw(Kw::Instance) if self.real() => self.instance_decl(loc),
            Tok::Kw(Kw::Deriving) if self.real() => self.standalone_deriving(loc),
            Tok::Kw(Kw::Default) if self.real() => {
                self.bump();
                self.expect_special('(')?;
                let mut types = Vec::new();
                while !self.at_special(')') {
                    types.push(self.sigtype()?);
                    if self.at_special(',') {
                        self.bump();
                    } else {
                        break;
                    }
                }
                self.expect_special(')')?;
                Ok(Decl::Default { types, loc })
            }
            Tok::Kw(Kw::Foreign) if self.real() => self.foreign_decl(loc),
            Tok::VarId(name) if name == "foreign" && self.real() && *self.peek_raw(1) == Tok::Kw(Kw::Import) => {
                self.err("A foreign import requires ForeignFunctionInterface")
            }
            _ if self.exts.is_on("TemplateHaskell") => self.splice_or_value_decl(loc),
            Tok::Special('(')
                if self.exts.is_on("QuasiQuotes")
                    && matches!(self.peek_raw(1), Tok::VarId(n) if n == crate::th::QUASI_QUOTE) =>
            {
                self.splice_or_value_decl(loc)
            }
            _ => self.value_decl(),
        }
    }

    /// A top-level item that is an expression and nothing else (`$(deriveJSON ''T)`,
    /// `makeLenses ''T` without the `$`, or a declaration quasi-quote `[qq|...|]`) is a
    /// declaration splice; anything else a binding.
    fn splice_or_value_decl(&mut self, loc: Loc) -> PResult<Decl> {
        let saved = self.pos_state();
        if let Ok(e) = self.infix_expr() {
            let ends = self.at_semi() || self.at_vrbrace() || self.at_special('}') || *self.tok() == Tok::Eof;
            if ends {
                // A bare top-level `[q|text|]` (without `$(...)`) is a declaration quasi-quote.
                if let Expr::App(f, text) = &e {
                    if let Expr::App(g, quoter) = f.as_ref() {
                        if let Expr::Var(q, qloc) = g.as_ref() {
                            if q.qual.is_none() && q.name == crate::th::QUASI_QUOTE {
                                let quote_dec = Expr::Var(
                                    QName { qual: Some("%G:GHC.Internal.TH.Quote".into()), name: "quoteDec".into() },
                                    *qloc,
                                );
                                return Ok(Decl::Splice(
                                    Expr::App(Box::new(Expr::App(Box::new(quote_dec), quoter.clone())), text.clone()),
                                    loc,
                                ));
                            }
                        }
                    }
                }
                if self.exts.is_on("TemplateHaskell") {
                    let e = match e {
                        Expr::Splice(false, inner, _) => *inner,
                        other => other,
                    };
                    return Ok(Decl::Splice(e, loc));
                }
            }
        }
        self.restore_pos_state(saved);
        self.value_decl()
    }

    /// A declaration in a `let`, `where`, class or instance body.
    pub(super) fn local_decl(&mut self) -> PResult<Decl> {
        // ImplicitParams: `?x = e`.
        if self.real() && self.exts.is_on("ImplicitParams") && self.at_varsym("?") {
            if let Tok::VarId(name) = self.peek_raw(1).clone() {
                let loc = self.loc();
                self.bump();
                self.bump();
                self.expect_res(ROp::Eq)?;
                let expr = self.expr()?;
                return Ok(Decl::IPBind { name, expr, loc });
            }
        }
        // LinearTypes: `%1 x = e` or `%m pat = e` in `let` / `where`.
        if self.real() && self.at_varsym("%") && !self.raw().space_after {
            let saved = self.pos_state();
            let mult_loc = self.loc();
            self.bump();
            let parsed_mult = if self.real() && matches!(self.tok(), Tok::Int(s) if s == "1") {
                self.bump();
                Ok(Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "'One".into() }, mult_loc))
            } else {
                self.atype()
            };
            if let Ok(mult) = parsed_mult {
                if !self.exts.is_on("LinearTypes") {
                    self.restore_pos_state(saved);
                    return self.err("Linear let bindings require LinearTypes");
                }
                let decl = self.value_decl()?;
                return Ok(Decl::MultBind { mult, decl: Box::new(decl), loc: mult_loc });
            }
            self.restore_pos_state(saved);
        }
        self.value_decl()
    }

    // ----- value declarations ------------------------------------------------

    pub(super) fn value_decl(&mut self) -> PResult<Decl> {
        if self.real() && matches!(self.tok(), Tok::Minimal(..)) {
            return self.err("A MINIMAL pragma belongs in a class declaration");
        }
        let loc = self.loc();
        if let Some(fixity) = self.fixity_decl(loc)? {
            return Ok(fixity);
        }
        if self.looks_like_sig() {
            let mut names = Vec::new();
            loop {
                names.push(self.binder_name()?);
                if self.at_special(',') {
                    self.bump();
                } else {
                    break;
                }
            }
            self.expect_res(ROp::DColon)?;
            let ty = self.sigtype()?;
            // `x :: t = e` / `x :: t | g = e`: a pattern binding of a variable with a signature pattern.
            if names.len() == 1 && (self.at_res(ROp::Eq) || self.at_res(ROp::Bar)) {
                let name = names.pop().expect("one name");
                let rhs = self.rhs(ROp::Eq)?;
                let pat = Pat::Sig(Box::new(Pat::Var(name, loc)), ty, loc);
                return Ok(Decl::PatBind { pat, rhs, loc });
            }
            return Ok(Decl::Sig { names, ty, loc });
        }
        let lhs = self.infix_expr()?;
        // `(a, b) :: t = e`: a pattern binding with a signature pattern.
        if self.at_res(ROp::DColon) {
            self.bump();
            let ty = self.sigtype()?;
            let pat = self.expr_to_pat(lhs)?;
            let rhs = self.rhs(ROp::Eq)?;
            return Ok(Decl::PatBind { pat: Pat::Sig(Box::new(pat), ty, loc), rhs, loc });
        }
        let rhs = self.rhs(ROp::Eq)?;
        self.make_binding(lhs, rhs, loc)
    }

    /// True if the upcoming tokens are `var {, var} ::` (or with operators in parens).
    fn looks_like_sig(&self) -> bool {
        let mut i = 0;
        loop {
            match self.peek_raw(i) {
                Tok::VarId(_) => i += 1,
                Tok::Special('(') => {
                    if !matches!(self.peek_raw(i + 1), Tok::VarSym(_)) {
                        return false;
                    }
                    if *self.peek_raw(i + 2) != Tok::Special(')') {
                        return false;
                    }
                    i += 3;
                }
                _ => return false,
            }
            match self.peek_raw(i) {
                Tok::Special(',') => i += 1,
                Tok::Res(ROp::DColon) => return true,
                _ => return false,
            }
        }
    }

    fn fixity_decl(&mut self, loc: Loc) -> PResult<Option<Decl>> {
        let assoc = match self.tok() {
            Tok::Kw(Kw::Infix) if self.real() => Assoc::None,
            Tok::Kw(Kw::Infixl) if self.real() => Assoc::Left,
            Tok::Kw(Kw::Infixr) if self.real() => Assoc::Right,
            _ => return Ok(None),
        };
        self.bump();
        let mut prec = 9u8;
        // GHC accepts precedence -1 (below every operator, used by `->`); it is kept as 0.
        if self.at_varsym("-") && matches!(self.peek_raw(1), Tok::Int(d) if d == "1") {
            self.bump();
            self.bump();
            prec = 0;
        } else if let Tok::Int(digits) = self.tok().clone() {
            if self.real() {
                prec = match digits.parse::<u8>() {
                    Ok(p) if p <= 9 => p,
                    _ => return self.err("Precedence out of range"),
                };
                self.bump();
            }
        }
        let mut ops = Vec::new();
        loop {
            let name = match self.tok().clone() {
                Tok::VarSym(s) | Tok::ConSym(s) if self.real() => {
                    self.bump();
                    s
                }
                // `->` is reserved syntax but may be given a fixity (GHC.Types does).
                Tok::Res(ROp::RArrow) if self.real() => {
                    self.bump();
                    "->".to_string()
                }
                Tok::Res(ROp::Tilde) if self.real() => {
                    self.bump();
                    "~".to_string()
                }
                Tok::Special('`') if self.real() => {
                    self.bump();
                    let n = match self.tok().clone() {
                        Tok::VarId(s) | Tok::ConId(s) => s,
                        _ => return self.unexpected(),
                    };
                    self.bump();
                    self.expect_special('`')?;
                    n
                }
                _ => return self.unexpected(),
            };
            ops.push(name);
            if self.at_special(',') {
                self.bump();
            } else {
                break;
            }
        }
        Ok(Some(Decl::Fixity {
            assoc,
            prec,
            ops,
            loc,
        }))
    }

    fn make_binding(&mut self, lhs: Expr, rhs: Rhs, loc: Loc) -> PResult<Decl> {
        // Infix definition: `p1 op p2 = ...`, where the operands may themselves be infix patterns
        // of constructor operators (`f :+ g <*> a :+ b = ...`): the one variable operator is defined.
        if let Expr::OpChain(items, span) = &lhs {
            let var_ops: Vec<usize> = items
                .iter()
                .enumerate()
                .filter(|(_, it)| matches!(it, OpItem::Op(op, _) if !is_con_op(&op.name)))
                .map(|(i, _)| i)
                .collect();
            if let [i] = var_ops.as_slice() {
                if let OpItem::Op(op, _) = &items[*i] {
                    if op.qual.is_none() {
                        let side = |part: &[OpItem]| -> Expr {
                            match part {
                                [OpItem::Operand(e)] => e.clone(),
                                _ => Expr::OpChain(part.to_vec(), *span),
                            }
                        };
                        let (l, r) = (side(&items[..*i]), side(&items[*i + 1..]));
                        let pats = vec![self.expr_to_pat(l)?, self.expr_to_pat(r)?];
                        return Ok(Decl::Fun {
                            name: op.name.clone(),
                            clauses: vec![Clause { pats, rhs, loc, end: self.prev_end() }],
                            loc,
                        });
                    }
                }
            }
        }
        enum LhsArg {
            Val(Expr),
            Ty(Type, Loc),
        }
        // Flatten the application spine (including invisible `@t` type binders).
        let mut args = Vec::new();
        let mut head = lhs;
        loop {
            match head {
                Expr::App(f, a) => {
                    args.push(LhsArg::Val(*a));
                    head = *f;
                }
                Expr::TyApp(f, t, tloc) => {
                    args.push(LhsArg::Ty(t, tloc));
                    head = *f;
                }
                other => {
                    head = other;
                    break;
                }
            }
        }
        args.reverse();

        let lhs_arg_to_pat = |p: &mut Self, a: LhsArg| -> PResult<Pat> {
            match a {
                LhsArg::Val(e) => p.expr_to_pat(e),
                LhsArg::Ty(t, tloc) => {
                    if !p.exts.is_on("TypeAbstractions") {
                        return Err(super::ParseError {
                            line: tloc.line,
                            col: tloc.col,
                            msg: "An invisible ‘@’ binder requires TypeAbstractions".into(),
                        });
                    }
                    p.validate_invis_ty_binder(&t)?;
                    Ok(Pat::TyArg(t, tloc))
                }
            }
        };

        match head {
            Expr::Var(q, _) if q.qual.is_none() && q.name != crate::th::QUASI_QUOTE => {
                let mut pats = Vec::with_capacity(args.len());
                for a in args {
                    pats.push(lhs_arg_to_pat(self, a)?);
                }
                Ok(Decl::Fun {
                    name: q.name,
                    clauses: vec![Clause { pats, rhs, loc, end: self.prev_end() }],
                    loc,
                })
            }
            Expr::OpChain(items, _) if !args.is_empty() => {
                // Parenthesised infix definition applied to more patterns: `(x op y) z = ...`.
                if let [OpItem::Operand(l), OpItem::Op(op, _), OpItem::Operand(r)] = items.as_slice() {
                    if !is_con_op(&op.name) && op.qual.is_none() {
                        let mut pats = vec![self.expr_to_pat(l.clone())?, self.expr_to_pat(r.clone())?];
                        for a in args {
                            pats.push(lhs_arg_to_pat(self, a)?);
                        }
                        return Ok(Decl::Fun {
                            name: op.name.clone(),
                            clauses: vec![Clause { pats, rhs, loc, end: self.prev_end() }],
                            loc,
                        });
                    }
                }
                self.err("parse error in function definition")
            }
            other => {
                if !args.is_empty() {
                    // `Con p1 p2 = ...` is a pattern binding.
                    let mut e = other;
                    for a in args {
                        e = match a {
                            LhsArg::Val(x) => Expr::App(Box::new(e), Box::new(x)),
                            LhsArg::Ty(t, tloc) => Expr::TyApp(Box::new(e), t, tloc),
                        };
                    }
                    let pat = self.expr_to_pat(e)?;
                    return Ok(Decl::PatBind { pat, rhs, loc });
                }
                let pat = self.expr_to_pat(other)?;
                Ok(match pat {
                    Pat::Var(name, _) => Decl::Fun {
                        name,
                        clauses: vec![Clause {
                            pats: Vec::new(),
                            rhs,
                            loc,
                            end: self.prev_end(),
                        }],
                        loc,
                    },
                    pat => Decl::PatBind { pat, rhs, loc },
                })
            }
        }
    }

    /// Right-hand side after `=` (or `->` in case alternatives), with guards and `where`.
    pub(super) fn rhs(&mut self, eq: ROp) -> PResult<Rhs> {
        let body = if self.at_res(ROp::Bar) {
            let mut guards = Vec::new();
            while self.at_res(ROp::Bar) {
                self.bump();
                let conds = self.guard_stmts()?;
                self.expect_res(eq)?;
                let e = self.expr()?;
                guards.push((conds, e));
            }
            Body::Guarded(guards)
        } else {
            self.expect_res(eq)?;
            Body::Plain(self.expr()?)
        };
        let wheres = if self.at_kw(Kw::Where) {
            self.bump();
            group_binds(self.block(|p| p.local_decl())?)
        } else {
            Vec::new()
        };
        Ok(Rhs { body, wheres })
    }

    // ----- data, newtype, type synonyms ------------------------------------

    fn data_decl(&mut self, newtype: bool, loc: Loc) -> PResult<Decl> {
        let context = self.datatype_context()?;
        let (head, arguments) = self.head_with_kind_arguments()?;
        let (name, tyvars, invisible_binders) = self.decl_head(head, &arguments)?;
        let erased_kind_variables = Self::erased_kind_variables(&arguments);
        let kind = if self.at_res(ROp::DColon) { Some(self.kind_signature()?) } else { None };
        if !invisible_binders.is_empty() {
            let complete_parameters = Self::parameters_have_kinds(&tyvars, &arguments);
            let scope = TyVarBind::declaration_scope(&tyvars, &erased_kind_variables);
            let known_result_kind = match &kind {
                Some(kind) => kind.first_unbound_variable(|name, _| scope.iter().any(|n| n == name)).is_none(),
                None => !newtype || !self.exts.is_on("UnliftedNewtypes"),
            };
            self.note_invisible_binder_kind(&name, &name, invisible_binders, complete_parameters && known_result_kind);
        }
        self.data_body(newtype, context, name, tyvars, kind, erased_kind_variables, loc)
    }

    fn with_kind_arguments<T>(
        &mut self, parse: impl FnOnce(&mut Self) -> PResult<T>,
    ) -> PResult<(T, Vec<KindArgument>)> {
        let saved = self.captured_kind_arguments.replace(Vec::new());
        let result = parse(self);
        let arguments = std::mem::replace(&mut self.captured_kind_arguments, saved).unwrap_or_default();
        Ok((result?, arguments))
    }

    fn head_with_kind_arguments(&mut self) -> PResult<(Type, Vec<KindArgument>)> {
        self.with_kind_arguments(|p| p.btype_with_head(true))
    }

    fn parameters_have_kinds(parameters: &[TyVarBind], arguments: &[KindArgument]) -> bool {
        parameters.iter().all(|param| param.kind.is_some()) &&
            arguments.iter().all(|argument| {
                !matches!(argument.site, KindArgumentSite::Head(_)) || matches!(argument.ty, Type::Sig(..))
            })
    }

    fn note_invisible_binder_kind(
        &mut self, name: &str, signature_name: &str, binders: Vec<InvisibleBinder>, complete_kind: bool,
    ) {
        if !binders.is_empty() {
            self.kind_signature_requirements.push(KindSignatureRequirement {
                declaration: name.to_owned(),
                signature_name: signature_name.to_owned(),
                binders,
                has_cusk: complete_kind && self.exts.is_on("CUSKs"),
            });
        }
    }

    fn invisible_binders<'a>(&self, arguments: &'a [KindArgument]) -> PResult<Vec<(&'a str, Loc)>> {
        let mut binders = Vec::new();
        for KindArgument { ty, site } in arguments {
            let at = match site {
                KindArgumentSite::Head(at) => at,
                KindArgumentSite::TypeApplication => continue,
                KindArgumentSite::InfixOperand(at) => {
                    return Err(super::ParseError {
                        line: at.line,
                        col: at.col,
                        msg: "An infix declaration parameter cannot apply a visible kind argument".into(),
                    });
                }
            };
            if !self.exts.is_on("TypeAbstractions") {
                return Err(super::ParseError {
                    line: at.line,
                    col: at.col,
                    msg: "An invisible ‘@’ binder requires TypeAbstractions".into(),
                });
            }
            let parameter = match ty {
                Type::Sig(parameter, _) => parameter.as_ref(),
                _ => ty,
            };
            match parameter {
                Type::Var(name, loc) => binders.push((name.as_str(), *loc)),
                Type::Wild(_) => {}
                _ => {
                    let loc = ty.loc();
                    return Err(super::ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "An invisible type binder must be a type variable or ‘_’".into(),
                    });
                }
            }
        }
        Ok(binders)
    }

    /// Declaration scopes keep the names of kind arguments even when the type erases them.
    fn erased_kind_variables(arguments: &[KindArgument]) -> Vec<String> {
        let mut variables = Vec::new();
        for argument in arguments {
            collect_type_vars(&argument.ty, &mut variables, true);
        }
        variables
    }

    fn family_pattern_kind_variables(&self, arguments: &[KindArgument]) -> PResult<Vec<String>> {
        if !self.exts.is_on("TypeApplications") {
            for argument in arguments {
                if let KindArgumentSite::InfixOperand(at) = argument.site {
                    return Err(super::ParseError {
                        line: at.line,
                        col: at.col,
                        msg: "A visible kind application requires TypeApplications".into(),
                    });
                }
            }
        }
        Ok(Self::erased_kind_variables(arguments))
    }

    fn without_erased_kind_wildcards<T>(
        &mut self, context: &str, parse: impl FnOnce(&mut Self) -> PResult<T>,
    ) -> PResult<T> {
        let (result, arguments) = self.with_kind_arguments(parse)?;
        if let Some((_, loc)) = arguments.iter().find_map(|kind| kind.ty.first_wildcard(false)) {
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: format!("Wildcard ‘_’ is not allowed in {context}"),
            });
        }
        Ok(result)
    }

    fn datatype_context(&mut self) -> PResult<Vec<Type>> {
        let start = self.pos;
        let loc = self.loc();
        let context = self.without_erased_kind_wildcards("a datatype context", |p| p.try_context())?;
        if self.pos != start && !self.exts.is_on("DatatypeContexts") {
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: "A context on a data or newtype declaration requires DatatypeContexts".into(),
            });
        }
        Ok(context)
    }

    /// `data instance F t1 .. tn = cons`, after `data instance` (or `newtype instance`). Each
    /// instance becomes a data type of its own, named after the family and the instance's place,
    /// over the variables of the instance head; and the family equation `F t1 .. tn = R vs`.
    fn data_instance(&mut self, newtype: bool, outer: &[String], loc: Loc) -> PResult<Decl> {
        let binders = self.family_forall()?;
        let context = self.datatype_context()?;
        let (head, mut erased_kind_variables) = self.family_head_in(outer, binders.as_deref())?;
        let mut args = Vec::new();
        let mut t = head;
        while let Type::App(f, a) = t {
            args.push(*a);
            t = *f;
        }
        args.reverse();
        let (family, infix_args) = match t {
            Type::Con(q, _) => (q, Vec::new()),
            Type::OpChain(items, _) => match items.as_slice() {
                [TypeOpItem::Operand(l), TypeOpItem::Op(q, _), TypeOpItem::Operand(r)] => {
                    (q.clone(), vec![l.clone(), r.clone()])
                }
                _ => return self.err("malformed data instance head"),
            },
            _ => return self.err("malformed data instance head"),
        };
        let args: Vec<Type> = infix_args.into_iter().chain(args).collect();
        let mut vars: Vec<String> = Vec::new();
        for arg in &args {
            type_vars_of(arg, &mut vars);
            collect_type_vars(arg, &mut erased_kind_variables, true);
        }
        erased_kind_variables.retain(|name| !vars.contains(name));
        let name = format!("R:{}{}_{}", family.name, loc.line, loc.col);
        let tyvars: Vec<TyVarBind> = vars.iter().map(|v| TyVarBind { name: v.clone(), kind: None, inferred: false }).collect();
        let result_kind = if self.at_res(ROp::DColon) {
            self.bump();
            Some(self.kind_type()?)
        } else {
            None
        };
        let data = self.data_body(newtype, context, name.clone(), tyvars, result_kind, erased_kind_variables, loc)?;
        let rhs = vars.iter().fold(Type::Con(QName::unqual(name), loc), |acc, v| {
            Type::App(Box::new(acc), Box::new(Type::Var(v.clone(), loc)))
        });
        let equation = TypeEquation { args, erased_kind_variables: Vec::new(), rhs, loc };
        Ok(Decl::Many(vec![
            data,
            Decl::TypeInstance { name: family, equation, loc },
        ]))
    }

    /// The constructors and deriving clauses of a data declaration whose head is parsed.
    fn data_body(
        &mut self, newtype: bool, context: Vec<Type>, name: String, tyvars: Vec<TyVarBind>,
        kind: Option<Type>, erased_kind_variables: Vec<String>, loc: Loc,
    ) -> PResult<Decl> {
        let prev = self.in_newtype;
        self.in_newtype = newtype;
        let res = self.data_body_inner(newtype, context, name, tyvars, kind, erased_kind_variables, loc);
        self.in_newtype = prev;
        res
    }

    fn data_body_inner(
        &mut self, newtype: bool, context: Vec<Type>, name: String, mut tyvars: Vec<TyVarBind>,
        kind: Option<Type>, erased_kind_variables: Vec<String>, loc: Loc,
    ) -> PResult<Decl> {
        if let Some(kind) = &kind {
            // Each arrow and each visible dependent quantifier (`forall (a :: k) ->`) gives
            // one more parameter to a data type whose header omits it; invisible `forall a.`
            // quantifiers bind kind variables without adding a visible parameter.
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
        let mut cons = Vec::new();
        if self.at_res(ROp::Eq) {
            self.bump();
            // GHC.Types declares the unboxed tuple types as `data T# a b = (# a, b #)`. Unboxed
            // tuples are built in here, so the declaration adds nothing.
            if self.is_builtin_tuple_body() {
                // GHC.Tuple declares `data Tuple2 a b = (a, b)`; tuples are built in here.
                self.bump();
                if self.at_special(')') {
                    self.bump();
                } else {
                    while !self.at_special(')') {
                        self.bump();
                    }
                    self.bump();
                }
                return Ok(Decl::Data(DataDecl {
                    newtype: false,
                    type_data: false,
                    context,
                    name,
                    tyvars,
                    kind_sig: kind,
                    erased_kind_variables,
                    cons: Vec::new(),
                    deriving: Vec::new(),
                    loc,
                }));
            }
            if self.at_special('(') && self.peek_raw(1) == &Tok::VarSym("#".into()) {
                // Each alternative is one parenthesised group `(# ... #)`.
                let mut depth = 0;
                loop {
                    if self.at_special('(') {
                        depth += 1;
                    } else if self.at_special(')') {
                        depth -= 1;
                    }
                    self.bump();
                    if depth == 0 {
                        if self.at_res(ROp::Bar) {
                            self.bump();
                            continue;
                        }
                        break;
                    }
                }
                return Ok(Decl::Data(DataDecl {
                    newtype: false,
                    type_data: false,
                    context,
                    name,
                    tyvars,
                    kind_sig: kind,
                    erased_kind_variables,
                    cons: Vec::new(),
                    deriving: Vec::new(),
                    loc,
                }));
            }
            loop {
                let con = self.without_erased_kind_wildcards("a constructor declaration", Self::constr)?;
                if (!con.exist.is_empty() || !con.context.is_empty())
                    && !self.exts.is_on("ExistentialQuantification")
                    && !self.exts.is_on("GADTs")
                {
                    return Err(super::ParseError {
                        line: con.loc.line,
                        col: con.loc.col,
                        msg: format!(
                            "Constructor ‘{}’ requires ExistentialQuantification or GADTs to declare local type variables or constraints",
                            con.name
                        ),
                    });
                }
                cons.push(con);
                if self.at_res(ROp::Bar) {
                    self.bump();
                } else {
                    break;
                }
            }
        } else if self.at_kw(Kw::Where) {
            if !self.exts.is_on("GADTSyntax") {
                return self.err("Using ‘where’ for data constructors requires GADTSyntax (also enabled by GADTs)");
            }
            if !context.is_empty() {
                return self.err("A GADT-style declaration cannot have a datatype context\nPut the constraints on the individual constructors that need them.");
            }
            self.bump();
            let groups = self.block(|p| p.without_erased_kind_wildcards("a constructor declaration", Self::gadt_con_group))?;
            cons = groups.into_iter().flatten().collect();
        }
        let deriving = self.deriving_clauses()?;
        Ok(Decl::Data(DataDecl {
            newtype,
            type_data: false,
            context,
            name,
            tyvars,
            kind_sig: kind,
            erased_kind_variables,
            cons,
            deriving,
            loc,
        }))
    }

    fn type_decl(&mut self, loc: Loc, module: &str) -> PResult<Decl> {
        self.expect_kw(Kw::Type)?;
        if self.at_kw(Kw::Data) {
            if !self.exts.is_on("TypeData") {
                return self.err("Type-level data declarations require TypeData");
            }
            self.bump();
            let prev = self.in_type_data;
            self.in_type_data = true;
            let decl = self.data_decl(false, loc);
            self.in_type_data = prev;
            let mut decl = decl?;
            if let Decl::Data(ref mut dd) = decl {
                dd.type_data = true;
                if let Err((eloc, msg)) = dd.validate_type_data() {
                    return Err(super::ParseError {
                        line: eloc.line,
                        col: eloc.col,
                        msg,
                    });
                }
            }
            return Ok(decl);
        }
        if self.at_varid("family") {
            self.require_type_families()?;
            self.bump();
            return self.type_family(loc, module, false);
        }
        if self.at_kw(Kw::Instance) {
            self.require_type_families()?;
            self.bump();
            let binders = self.family_forall()?;
            return self.type_instance(loc, binders.as_deref());
        }
        if self.at_varid("role") {
            if !self.exts.is_on("RoleAnnotations") {
                return self.err("Role annotations require RoleAnnotations");
            }
            self.bump();
            let Type::Con(name, loc) = self.atype()? else {
                return self.err("Expected a datatype or class name after ‘type role’");
            };
            const ROLES: &[&str] = &["nominal", "representational", "phantom"];
            let mut roles = Vec::new();
            while self.real() && !self.at_eof() && !self.at_semi() && !self.at_special('}') {
                let role = match self.tok() {
                    Tok::Kw(Kw::Underscore) => Role::Infer,
                    Tok::VarId(role) if role == "nominal" => Role::Nominal,
                    Tok::VarId(role) if role == "representational" => Role::Representational,
                    Tok::VarId(role) if role == "phantom" => Role::Phantom,
                    Tok::VarId(role) => {
                        let hint = match ROLES.iter().find(|candidate| crate::diagnostic::one_edit_apart(role, candidate)) {
                            Some(candidate) => format!("Did you mean ‘{candidate}’?"),
                            None => "Use ‘nominal’, ‘representational’, ‘phantom’, or ‘_’.".into(),
                        };
                        return self.err(format!("Unknown role ‘{role}’\n{hint}"));
                    }
                    _ => return self.unexpected(),
                };
                roles.push(role);
                self.bump();
            }
            return Ok(Decl::RoleAnnotation { name, roles, loc });
        }
        let (head, arguments) = self.head_with_kind_arguments()?;
        if self.at_res(ROp::DColon) {
            if !self.exts.is_on("StandaloneKindSignatures") {
                return self.err("A standalone kind signature requires StandaloneKindSignatures");
            }
            if arguments.iter().any(|argument| !matches!(argument.site, KindArgumentSite::TypeApplication)) {
                return self.err("Write only the type name before ‘::’ in a standalone kind signature");
            }
            // StandaloneKindSignatures: `type T :: kind`.
            self.bump();
            let kind = self.kind_type()?;
            let (name, _, _) = self.decl_head(head, &arguments)?;
            return Ok(Decl::KindSig { name, kind, loc });
        }
        let erased_kind_variables = Self::erased_kind_variables(&arguments);
        let (name, tyvars, invisible_binders) = self.decl_head(head, &arguments)?;
        self.expect_res(ROp::Eq)?;
        let rhs = self.without_erased_kind_wildcards("the right-hand side of a type synonym", |p| {
            let mut rhs = p.sigtype()?;
            if p.at_res(ROp::DColon) {
                let kind = p.kind_signature()?;
                rhs = Type::Sig(Box::new(rhs), Box::new(kind));
            }
            Ok(rhs)
        })?;
        let complete_kind = Self::parameters_have_kinds(&tyvars, &arguments) && matches!(rhs, Type::Sig(..));
        self.note_invisible_binder_kind(&name, &name, invisible_binders, complete_kind);
        Ok(Decl::TypeSyn {
            name,
            tyvars,
            erased_kind_variables,
            rhs,
            loc,
        })
    }

    fn require_type_families(&self) -> PResult<()> {
        if !self.exts.is_on("TypeFamilies") {
            return self.err("Family declarations and instances require TypeFamilies");
        }
        Ok(())
    }

    /// `F a b [:: kind] [where equations]`, after `type family` or `data family`.
    fn type_family(&mut self, loc: Loc, module: &str, data: bool) -> PResult<Decl> {
        let (head, arguments) = self.head_with_kind_arguments()?;
        let (name, params, invisible_binders) = self.decl_head(head, &arguments)?;
        let mut result_kind = None;
        if self.at_res(ROp::DColon) {
            self.bump();
            result_kind = Some(self.kind_type()?);
        }
        // TypeFamilyDependencies: `= r | r -> a` names the result and the parameters it determines.
        let mut injective = Vec::new();
        if self.at_res(ROp::Eq) {
            if data {
                return self.err("A data family cannot name its result with ‘=’\nUse ‘::’ to specify the result kind.");
            }
            if !self.exts.is_on("TypeFamilyDependencies") {
                return self.err("A named type family result requires TypeFamilyDependencies");
            }
            self.bump();
            let result = self.atype()?;
            if let Type::Sig(_, kind) = &result {
                result_kind = Some((**kind).clone());
            }
            injective = self.family_result(&name, &params, &result)?;
        }
        let has_result_kind = result_kind.is_some();
        let mut abstract_closed = None;
        let equations = if self.at_kw(Kw::Where) {
            if data {
                return self.err("Define instances of a data family with separate ‘data instance’ declarations");
            }
            self.bump();
            let mut equations = Vec::new();
            self.block(|p| {
                if abstract_closed.is_some() {
                    return p.err("The ‘..’ in an abstract closed type family replaces all of its equations");
                }
                if p.at_res(ROp::DotDot) {
                    if !equations.is_empty() {
                        return p.err("The ‘..’ in an abstract closed type family replaces all of its equations");
                    }
                    abstract_closed = Some(p.loc());
                    p.bump();
                    return Ok(());
                }
                let binders = p.family_forall()?;
                let (head, equation) = p.type_equation(binders.as_deref())?;
                if head.name != name || head.qual.as_deref().is_some_and(|qual| qual != module) {
                    let actual = match head.qual {
                        Some(qual) => format!("{qual}.{}", head.name),
                        None => head.name,
                    };
                    return Err(super::ParseError {
                        line: equation.loc.line,
                        col: equation.loc.col,
                        msg: format!(
                            "The equation for closed type family ‘{name}’ names ‘{actual}’\nUse ‘{name}’ at the head of the equation."
                        ),
                    });
                }
                equations.push(equation);
                Ok(())
            })?;
            Some(equations)
        } else {
            None
        };
        let complete_kind = equations.is_none() ||
            (has_result_kind && Self::parameters_have_kinds(&params, &arguments));
        self.note_invisible_binder_kind(&name, &name, invisible_binders, complete_kind);
        Ok(Decl::TypeFamily {
            name,
            params,
            result_kind,
            equations,
            abstract_closed,
            data,
            injective,
            loc,
        })
    }

    /// Checks the named result and its optional injectivity annotation.
    fn family_result(&mut self, family: &str, params: &[TyVarBind], result: &Type) -> PResult<Vec<String>> {
        if !self.exts.is_on("TypeFamilyDependencies") {
            return self.err("An injectivity annotation requires TypeFamilyDependencies");
        }

        let mut inputs = Vec::new();
        for param in params {
            inputs.push(param.name.clone());
            if let Some(kind) = &param.kind {
                type_vars_of(kind, &mut inputs);
            }
        }
        let mut binder = result;
        while let Type::Sig(inner, kind) = binder {
            type_vars_of(kind, &mut inputs);
            binder = inner;
        }
        let Type::Var(result, loc) = binder else {
            let loc = binder.loc();
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: format!("A named result of type family ‘{family}’ must be a type variable"),
            });
        };
        if inputs.contains(result) {
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: format!(
                    "The result variable ‘{result}’ of type family ‘{family}’ is already bound\nChoose a new name for the result."
                ),
            });
        }

        if !self.at_res(ROp::Bar) {
            return Ok(Vec::new());
        }
        self.bump();
        match self.tok() {
            Tok::VarId(left) if self.real() && left == result => self.bump(),
            Tok::VarId(left) if self.real() => {
                return self.err(format!(
                    "Injectivity for ‘{family}’ must start with its result variable ‘{result}’\nFound ‘{left}’ before ‘->’."
                ));
            }
            _ => return self.err(format!("Expected the result variable ‘{result}’ before ‘->’")),
        }
        self.expect_res(ROp::RArrow)?;
        let mut names = Vec::new();
        while self.real() {
            let Tok::VarId(input) = self.tok() else { break };
            if !inputs.contains(input) {
                return self.err(format!(
                    "The injectivity annotation for ‘{family}’ names ‘{input}’, which is not a family input"
                ));
            }
            names.push(input.clone());
            self.bump();
        }
        if names.is_empty() {
            return self.err(format!("Injectivity for ‘{family}’ must name at least one input variable after ‘->’"));
        }
        Ok(names)
    }

    fn family_forall(&mut self) -> PResult<Option<Vec<(TyVarBind, Loc)>>> {
        if self.at_varid("forall") {
            return self.located_forall_binders().map(Some);
        }
        Ok(None)
    }

    /// `type instance F t1 .. tn = rhs`, after `type instance`.
    fn type_instance(&mut self, loc: Loc, binders: Option<&[(TyVarBind, Loc)]>) -> PResult<Decl> {
        let (name, equation) = self.type_equation(binders)?;
        Ok(Decl::TypeInstance {
            name,
            equation,
            loc,
        })
    }

    /// `F t1 .. tn = rhs`: the family name and the equation.
    fn type_equation(&mut self, binders: Option<&[(TyVarBind, Loc)]>) -> PResult<(QName, TypeEquation)> {
        let (lhs, erased_kind_variables) = self.family_head(binders)?;
        self.equation_from(lhs, erased_kind_variables)
    }

    fn family_head(&mut self, binders: Option<&[(TyVarBind, Loc)]>) -> PResult<(Type, Vec<String>)> {
        self.family_head_in(&[], binders)
    }

    fn family_head_in(&mut self, outer: &[String], binders: Option<&[(TyVarBind, Loc)]>) -> PResult<(Type, Vec<String>)> {
        let (lhs, arguments) = self.head_with_kind_arguments()?;
        let mut erased_kind_variables = self.family_pattern_kind_variables(&arguments)?;
        if let Some(binders) = binders {
            check_family_binders(outer, binders, &lhs, &arguments)?;
            for (binder, _) in binders {
                if let Some(kind) = &binder.kind {
                    kind.extend_variable_scope(&mut erased_kind_variables);
                }
            }
        }
        Ok((lhs, erased_kind_variables))
    }

    /// The rest of an equation whose left-hand side has been parsed.
    fn equation_from(&mut self, lhs: Type, erased_kind_variables: Vec<String>) -> PResult<(QName, TypeEquation)> {
        self.expect_res(ROp::Eq)?;
        let rhs = self.without_erased_kind_wildcards("the right-hand side of a type family equation", |p| {
            let mut rhs = p.sigtype()?;
            if p.at_res(ROp::DColon) {
                let kind = p.kind_signature()?;
                rhs = Type::Sig(Box::new(rhs), Box::new(kind));
            }
            Ok(rhs)
        })?;
        // An infix head `a == b` (one operator) is the family applied to both operands.
        let (name, args, loc) = match lhs {
            Type::OpChain(items, _) if items.len() == 3 => {
                let mut it = items.into_iter();
                match (it.next(), it.next(), it.next()) {
                    (Some(TypeOpItem::Operand(l)), Some(TypeOpItem::Op(q, loc)), Some(TypeOpItem::Operand(r))) => {
                        (q, vec![l, r], loc)
                    }
                    _ => return self.err("malformed type family equation"),
                }
            }
            lhs => {
                let mut args = Vec::new();
                let mut t = lhs;
                while let Type::App(f, a) = t {
                    args.push(*a);
                    t = *f;
                }
                args.reverse();
                match t {
                    Type::Con(q, loc) => (q, args, loc),
                    _ => return self.err("malformed type family equation"),
                }
            }
        };
        Ok((name, TypeEquation { args, erased_kind_variables, rhs, loc }))
    }

    /// Splits a declaration head `T a (b :: k)` or `a :+: b` into its name and binders.
    fn decl_head(
        &self, head: Type, kind_arguments: &[KindArgument],
    ) -> PResult<(String, Vec<TyVarBind>, Vec<InvisibleBinder>)> {
        let invisible_binders = self.invisible_binders(kind_arguments)?;
        let mut args = Vec::new();
        let mut t = head;
        while let Type::App(f, a) = t {
            args.push(*a);
            t = *f;
        }
        args.reverse();
        let (name, infix_args) = match t {
            Type::Con(q, _) if q.qual.is_none() => (q.name, Vec::new()),
            // Infix head `a :+: b`, possibly parenthesised and applied to more binders.
            Type::OpChain(items, _) => match items.as_slice() {
                [TypeOpItem::Operand(l), TypeOpItem::Op(op, _), TypeOpItem::Operand(r)] => (
                    op.name.clone(),
                    vec![l.clone(), r.clone()],
                ),
                _ => return self.err("malformed declaration head"),
            },
            _ => return self.err("malformed declaration head"),
        };
        let tyvars = infix_args.into_iter().chain(args)
            .map(|arg| Ok((arg.loc(), self.type_to_binder(arg)?)))
            .collect::<PResult<Vec<_>>>()?;
        let mut binders = invisible_binders;
        binders.extend(tyvars.iter().map(|(loc, binder)| (binder.name.as_str(), *loc)));
        binders.sort_unstable_by_key(|(_, loc)| *loc);
        let mut locations = HashMap::new();
        for (binder, loc) in binders {
            if let Some(first) = locations.insert(binder, loc) {
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: format!(
                        "Type variable ‘{binder}’ is bound more than once in the declaration of ‘{name}’\nThe first binder is at line {}, column {}.",
                        first.line, first.col,
                    ),
                });
            }
        }
        let mut invisible = Vec::new();
        for argument in kind_arguments {
            if let KindArgumentSite::Head(at) = argument.site {
                let preceding_parameters = tyvars.iter().filter(|(loc, _)| *loc < at).count();
                invisible.push(InvisibleBinder { at, preceding_parameters });
            }
        }
        invisible.sort_unstable_by_key(|binder| binder.at);
        Ok((name, tyvars.into_iter().map(|(_, binder)| binder).collect(), invisible))
    }

    fn type_to_binder(&self, ty: Type) -> PResult<TyVarBind> {
        let (parameter, kind) = match ty {
            Type::Sig(parameter, kind) => (*parameter, Some(*kind)),
            parameter => (parameter, None),
        };
        let name = match parameter {
            Type::Var(name, _) => name,
            Type::Wild(loc) => {
                if !self.exts.is_on("TypeAbstractions") {
                    return Err(super::ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "A wildcard ‘_’ binder requires TypeAbstractions".into(),
                    });
                }
                // Each wildcard still occupies a distinct parameter position.
                format!("_%{}_{}", loc.line, loc.col)
            }
            other => {
                let loc = other.loc();
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: "A declaration parameter must be a type variable or ‘_’".into(),
                });
            }
        };
        Ok(TyVarBind { name, kind, inferred: false })
    }

    /// Parses one constructor of a `data` or `newtype` declaration.
    fn constr(&mut self) -> PResult<ConDecl> {
        let loc = self.loc();
        let exist = if self.at_varid("forall") { self.quantified_binders()? } else { Vec::new() };
        let context = self.try_context()?;

        // Prefix operator constructor: `(:+:) a b` or `(:+:) { ... }`.
        if self.at_special('(') && matches!(self.peek_raw(1), Tok::ConSym(_)) && *self.peek_raw(2) == Tok::Special(')') {
            let name = self.paren_op()?.name;
            if self.at_special('{') {
                return self.record_con_body(name, exist, context, loc);
            }
            let fields = self.field_seq()?;
            return Ok(ConDecl {
                name,
                exist,
                context,
                fields: ConFields::Positional(fields),
                gadt_result: None,
                gadt_forall: false,
                infix: false,
                loc,
            });
        }
        // Record syntax: `C { f :: T, ... }`.
        if let Tok::ConId(name) = self.tok().clone() {
            if self.real() && *self.peek_raw(1) == Tok::Special('{') {
                self.bump();
                return self.record_con_body(name, exist, context, loc);
            }
        }
        // Positional or infix constructor.
        let first = self.field_seq()?;
        if let Some(op) = self.con_operator() {
            let left = self.fields_to_field(first)?;
            let rest = self.field_seq()?;
            let right = self.fields_to_field(rest)?;
            return Ok(ConDecl {
                name: op,
                exist,
                context,
                fields: ConFields::Positional(vec![left, right]),
                gadt_result: None,
                gadt_forall: false,
                infix: true,
                loc,
            });
        }
        let mut it = first.into_iter();
        let name = match it.next() {
            Some(Field {
                ty: Type::Con(q, _),
                ..
            }) if q.qual.is_none() => q.name,
            _ => return self.err("malformed constructor declaration"),
        };
        let fields: Vec<Field> = it.collect();
        Ok(ConDecl {
            name,
            exist,
            context,
            fields: ConFields::Positional(fields),
            gadt_result: None,
            gadt_forall: false,
            infix: false,
            loc,
        })
    }

    /// The `{ f1, f2 :: T, ... }` part of a record constructor. Braces open an
    /// explicit layout context, as in GHC, so layout inside them is not applied.
    fn record_con_body(
        &mut self,
        name: String,
        exist: Vec<TyVarBind>,
        context: Vec<Type>,
        loc: Loc,
    ) -> PResult<ConDecl> {
        self.require_ext("TraditionalRecordSyntax")?;
        self.expect_special('{')?;
        self.ctx.push(Ctx::Explicit);
        let mut fields = Vec::new();
        let mut locations = HashMap::new();
        loop {
            if self.at_special('}') {
                break;
            }
            let mut names = Vec::new();
            loop {
                let field_loc = self.loc();
                let field = self.binder_name()?;
                Self::check_record_field_binder(&name, &field, field_loc, &mut locations)?;
                names.push(field);
                if self.at_special(',') {
                    self.bump();
                } else {
                    break;
                }
            }
            self.expect_res(ROp::DColon)?;
            let field = self.field_type()?;
            fields.push((names, field));
            if self.at_special(',') {
                self.bump();
            } else {
                break;
            }
        }
        self.expect_special('}')?;
        self.ctx.pop();
        Ok(ConDecl {
            name,
            exist,
            context,
            fields: ConFields::Record(fields),
            gadt_result: None,
            gadt_forall: false,
            infix: false,
            loc,
        })
    }

    fn check_record_field_binder(
        constructor: &str, field: &str, loc: Loc, locations: &mut HashMap<String, Loc>,
    ) -> PResult<()> {
        if let Some(first) = locations.insert(field.to_owned(), loc) {
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: format!(
                    "Constructor ‘{constructor}’ declares field ‘{field}’ more than once\nThe first field is at line {}, column {}.",
                    first.line, first.col,
                ),
            });
        }
        Ok(())
    }

    /// A ConSym or backticked constructor used as an infix constructor.
    fn con_operator(&mut self) -> Option<String> {
        if !self.real() {
            return None;
        }
        match self.tok().clone() {
            Tok::ConSym(s) => {
                self.bump();
                Some(s)
            }
            Tok::Special('`') => {
                if let Tok::ConId(s) = self.peek_raw(1).clone() {
                    if *self.peek_raw(2) == Tok::Special('`') {
                        self.bump();
                        self.bump();
                        self.bump();
                        return Some(s);
                    }
                }
                None
            }
            _ => None,
        }
    }

    /// Sequence of atomic field types, as in a positional constructor declaration.
    fn field_seq(&mut self) -> PResult<Vec<Field>> {
        let mut out = Vec::new();
        while self.starts_field() {
            out.push(self.field_atom()?);
        }
        Ok(out)
    }

    fn fields_to_field(&self, fields: Vec<Field>) -> PResult<Field> {
        let strict = fields.first().map(|f| f.strict).unwrap_or(false);
        let mut it = fields.into_iter();
        let Some(first) = it.next() else {
            return self.err("missing operand of infix constructor");
        };
        let mut ty = first.ty;
        for f in it {
            ty = Type::App(Box::new(ty), Box::new(f.ty));
        }
        Ok(Field { ty, strict, mult: None })
    }

    fn starts_field(&self) -> bool {
        if !self.real() {
            return false;
        }
        match self.tok() {
            Tok::VarId(s) => s.as_str() != "forall",
            Tok::ConId(_) | Tok::QConId(..) | Tok::Special('(' | '[') => true,
            Tok::VarSym(s) => s == "!",
            Tok::Res(ROp::Tilde) => true,
            Tok::Int(_) | Tok::Str(_) | Tok::Char(_) => true,
            _ => false,
        }
    }

    fn default_field_strict(&self) -> bool {
        self.exts.is_on("StrictData") && !self.in_newtype && !self.in_type_data
    }

    fn field_atom(&mut self) -> PResult<Field> {
        if self.at_varsym("!") {
            self.bump();
            return Ok(Field {
                ty: self.atype()?,
                strict: true,
                mult: None,
            });
        }
        if self.at_res(ROp::Tilde) {
            if self.in_type_data {
                return self.err("Illegal laziness annotation in ‘type data’ declaration");
            }
            if self.in_newtype {
                return self.err("A newtype constructor must not have a strictness annotation");
            }
            if !self.exts.is_on("StrictData") {
                return self.err("Lazy field annotations (~) require StrictData");
            }
            self.bump();
            return Ok(Field {
                ty: self.atype()?,
                strict: false,
                mult: None,
            });
        }
        let strict = self.default_field_strict();
        Ok(Field {
            ty: self.atype()?,
            strict,
            mult: None,
        })
    }

    /// A record field's type, which may carry a strictness mark (`!`, or a laziness mark `~`:
    /// time-manager's `handleKeyRef :: ~(IORef ..)` under StrictData).
    fn field_type(&mut self) -> PResult<Field> {
        if self.at_varsym("!") {
            self.bump();
            return Ok(Field {
                ty: self.sigtype()?,
                strict: true,
                mult: None,
            });
        }
        if self.at_res(ROp::Tilde) {
            if self.in_type_data {
                return self.err("Illegal laziness annotation in ‘type data’ declaration");
            }
            if self.in_newtype {
                return self.err("A newtype constructor must not have a strictness annotation");
            }
            if !self.exts.is_on("StrictData") {
                return self.err("Lazy field annotations (~) require StrictData");
            }
            self.bump();
            return Ok(Field {
                ty: self.sigtype()?,
                strict: false,
                mult: None,
            });
        }
        let strict = self.default_field_strict();
        Ok(Field {
            ty: self.sigtype()?,
            strict,
            mult: None,
        })
    }

    /// `C1, C2 :: forall a. Ctx => t1 -> t2 -> T a` in a GADT body.
    fn gadt_con_group(&mut self) -> PResult<Vec<ConDecl>> {
        let loc = self.loc();
        let mut names = Vec::new();
        loop {
            match self.tok().clone() {
                Tok::ConId(s) if self.real() => {
                    self.bump();
                    names.push(s);
                }
                Tok::Special('(') => {
                    let op = self.paren_op()?;
                    names.push(op.name);
                }
                _ => return self.unexpected(),
            }
            if self.at_special(',') {
                self.bump();
            } else {
                break;
            }
        }
        self.expect_res(ROp::DColon)?;
        // GADT record syntax: `C :: [forall vs.] [ctx =>] { f :: t, .. } -> result`.
        let mut record_exist = Vec::new();
        let mut record_forall = false;
        let mut record_context = Vec::new();
        if self.at_varid("forall") || !self.at_special('{') {
            let saved = self.pos_state();
            let quantified = self.at_varid("forall");
            let vars = if quantified { self.forall_binders()? } else { Vec::new() };
            let ctx = if !self.at_special('{') { self.try_context()? } else { Vec::new() };
            if self.at_special('{') {
                record_exist = vars;
                record_forall = quantified;
                record_context = ctx;
            } else {
                self.restore_pos_state(saved);
            }
        }
        if self.at_special('{') {
            self.bump();
            // Record braces open an explicit layout context (the `}` may be at the block's column).
            self.ctx.push(Ctx::Explicit);
            let mut groups: Vec<(Vec<String>, Field)> = Vec::new();
            let mut locations = HashMap::new();
            while !self.at_special('}') {
                let mut fnames = Vec::new();
                loop {
                    match self.tok().clone() {
                        Tok::VarId(f) if self.real() => {
                            Self::check_record_field_binder(&names[0], &f, self.loc(), &mut locations)?;
                            self.bump();
                            fnames.push(f);
                        }
                        _ => return self.unexpected(),
                    }
                    if self.at_special(',') {
                        self.bump();
                    } else {
                        break;
                    }
                }
                self.expect_res(ROp::DColon)?;
                let strict = if self.at_varsym("!") {
                    if self.in_type_data {
                        return self.err("Illegal strictness annotation in ‘type data’ declaration");
                    }
                    self.bump();
                    true
                } else if self.at_res(ROp::Tilde) {
                    if self.in_type_data {
                        return self.err("Illegal laziness annotation in ‘type data’ declaration");
                    }
                    if self.in_newtype {
                        return self.err("A newtype constructor must not have a strictness annotation");
                    }
                    if !self.exts.is_on("StrictData") {
                        return self.err("Lazy field annotations (~) require StrictData");
                    }
                    self.bump();
                    false
                } else {
                    self.default_field_strict()
                };
                let fty = self.sigtype()?;
                groups.push((fnames, Field { ty: fty, strict, mult: None }));
                if self.at_special(',') {
                    self.bump();
                }
            }
            self.bump();
            self.ctx.pop();
            if self.at_res(ROp::Lolly) {
                if !self.exts.is_on("LinearTypes") {
                    return self.err("Linear function arrows require LinearTypes");
                }
                self.bump();
            } else {
                self.expect_res(ROp::RArrow)?;
            }
            let result_loc = self.loc();
            let result = self.sigtype()?;
            if matches!(result, Type::Forall { .. } | Type::Qual(..)) {
                return Err(Self::nested_gadt_signature(&names[0], result_loc));
            }
            return Ok(names
                .into_iter()
                .map(|name| ConDecl {
                    name,
                    exist: record_exist.clone(),
                    context: record_context.clone(),
                    fields: ConFields::Record(groups.clone()),
                    gadt_result: Some(result.clone()),
                    gadt_forall: record_forall,
                    infix: false,
                    loc,
                })
                .collect());
        }
        let signature_loc = self.loc();
        let saved_marks = self.gadt_strict_marks.replace(Vec::new());
        let ty_res = self.sigtype();
        let strict_marks = std::mem::replace(&mut self.gadt_strict_marks, saved_marks).unwrap_or_default();
        let mut ty = ty_res?;
        let mut exist = Vec::new();
        let mut gadt_forall = false;
        if let Type::Forall { binders: vars, body, parenthesized, visible: false } = ty {
            if parenthesized {
                return Err(Self::nested_gadt_signature(&names[0], signature_loc));
            }
            exist = vars;
            ty = *body;
            gadt_forall = true;
        }
        let mut context = Vec::new();
        if let Type::Qual(ctx, body) = ty {
            context = ctx;
            ty = *body;
        }
        let default_strict = self.default_field_strict();
        let arg_strict = |arg: &Type| {
            let aloc = arg.loc();
            strict_marks
                .iter()
                .find(|(mloc, _)| *mloc == aloc)
                .map(|(_, s)| *s)
                .unwrap_or(default_strict)
        };
        let mut fields = Vec::new();
        loop {
            match ty {
                Type::Fun(arg, res) => {
                    let mult_loc = arg.loc();
                    let strict = arg_strict(&arg);
                    fields.push(Field {
                        ty: *arg,
                        strict,
                        mult: self.exts.is_on("LinearTypes").then(|| {
                            Type::Con(
                                QName { qual: Some("%G:GHC.Types".into()), name: "'Many".into() },
                                mult_loc,
                            )
                        }),
                    });
                    ty = *res;
                }
                Type::MultFun(mult, arg, res) => {
                    let strict = arg_strict(&arg);
                    fields.push(Field {
                        ty: *arg,
                        strict,
                        mult: Some(*mult),
                    });
                    ty = *res;
                }
                other => {
                    ty = other;
                    break;
                }
            }
        }
        if matches!(ty, Type::Forall { .. } | Type::Qual(..)) {
            return Err(Self::nested_gadt_signature(&names[0], ty.loc()));
        }
        Ok(names
            .into_iter()
            .map(|name| ConDecl {
                name,
                exist: exist.clone(),
                context: context.clone(),
                fields: ConFields::Positional(fields.clone()),
                gadt_result: Some(ty.clone()),
                gadt_forall,
                infix: false,
                loc,
            })
            .collect())
    }

    fn nested_gadt_signature(constructor: &str, loc: Loc) -> super::ParseError {
        super::ParseError {
            line: loc.line,
            col: loc.col,
            msg: format!(
                "The signature of GADT constructor ‘{constructor}’ contains a nested ‘forall’ or context\nUse a single outer ‘forall’ and context."
            ),
        }
    }

    fn deriving_clauses(&mut self) -> PResult<Vec<Deriving>> {
        let mut out = Vec::new();
        while self.at_kw(Kw::Deriving) {
            let loc = self.loc();
            self.bump();
            let strategy_loc = self.loc();
            let strategy = self.deriving_strategy()?;
            let classes = if self.at_special('(') {
                self.bump();
                let mut cls = Vec::new();
                while !self.at_special(')') {
                    cls.push(self.kinded_sigtype()?);
                    if self.at_special(',') {
                        self.bump();
                    } else {
                        break;
                    }
                }
                self.expect_special(')')?;
                cls
            } else {
                vec![self.atype()?]
            };
            if self.at_varid("via") && strategy.is_some() {
                return self.err("Use one deriving strategy per clause");
            }
            let via = if self.take_deriving_via()? {
                Some(self.kinded_sigtype()?)
            } else {
                None
            };
            if !classes.is_empty() {
                self.check_deriving_strategy(strategy, strategy_loc)?;
            }
            out.push(Deriving {
                loc,
                strategy,
                classes,
                via,
            });
        }
        Ok(out)
    }

    fn deriving_strategy(&mut self) -> PResult<Option<Strategy>> {
        let strategy = if self.at_varid("stock") {
            Strategy::Stock
        } else if self.at_varid("anyclass") {
            Strategy::Anyclass
        } else if self.at_kw(Kw::Newtype) {
            Strategy::Newtype
        } else {
            return Ok(None);
        };
        if !self.exts.is_on("DerivingStrategies") {
            return self.err(format!("The ‘{}’ deriving strategy requires DerivingStrategies", self.tok().describe()));
        }
        self.bump();
        Ok(Some(strategy))
    }

    fn take_deriving_via(&mut self) -> PResult<bool> {
        if !self.at_varid("via") {
            return Ok(false);
        }
        if !self.exts.is_on("DerivingVia") {
            return self.err("The ‘via’ deriving strategy requires DerivingVia");
        }
        self.bump();
        Ok(true)
    }

    fn check_deriving_strategy(&self, strategy: Option<Strategy>, loc: Loc) -> PResult<()> {
        let (name, extension) = match strategy {
            Some(Strategy::Anyclass) => ("anyclass", "DeriveAnyClass"),
            Some(Strategy::Newtype) => ("newtype", "GeneralizedNewtypeDeriving"),
            _ => return Ok(()),
        };
        if !self.exts.is_on(extension) {
            return Err(super::ParseError {
                line: loc.line,
                col: loc.col,
                msg: format!("The ‘{name}’ deriving strategy requires {extension}"),
            });
        }
        Ok(())
    }

    // ----- classes and instances ---------------------------------------------

    fn class_decl(&mut self, loc: Loc) -> PResult<Decl> {
        self.expect_kw(Kw::Class)?;
        let context = self.try_context()?;
        let (head, arguments) = self.head_with_kind_arguments()?;
        let head_loc = head.loc();
        let (name, tyvars, invisible_binders) = self.decl_head(head, &arguments)?;
        let erased_kind_variables = Self::erased_kind_variables(&arguments);
        if tyvars.len() != 1 && !self.exts.is_on("MultiParamTypeClasses") {
            let count = if tyvars.is_empty() { "no parameters".into() } else { format!("{} parameters", tyvars.len()) };
            return Err(super::ParseError {
                line: head_loc.line,
                col: head_loc.col,
                msg: format!("Class ‘{name}’ has {count}.\nEnable MultiParamTypeClasses for this declaration."),
            });
        }
        let mut fundeps = Vec::new();
        if self.at_res(ROp::Bar) {
            if !self.exts.is_on("FunctionalDependencies") {
                return self.err(format!("Functional dependencies in class ‘{name}’ require FunctionalDependencies"));
            }
            let mut parameters: Vec<_> = tyvars.iter().map(|binder| binder.name.clone()).collect();
            for kind in tyvars.iter().filter_map(|binder| binder.kind.as_ref()) {
                collect_type_vars(kind, &mut parameters, true);
            }
            self.bump();
            loop {
                let from = self.fundep_variables(&name, &parameters)?;
                self.expect_res(ROp::RArrow)?;
                let to = self.fundep_variables(&name, &parameters)?;
                fundeps.push((from, to));
                if self.at_special(',') {
                    self.bump();
                } else {
                    break;
                }
            }
        }
        let mut minimal = None;
        let complete_kind = Self::parameters_have_kinds(&tyvars, &arguments);
        self.note_invisible_binder_kind(&name, &name, invisible_binders, complete_kind);
        let class = ClassHeader { name: &name, complete_kind };
        let decls = if self.at_kw(Kw::Where) {
            self.bump();
            let items = self.block(|p| {
                if let Tok::Minimal(body, body_loc) = p.tok() {
                    if minimal.is_some() {
                        return p.err("This class has more than one MINIMAL pragma\nCombine alternatives in one pragma with ‘|’.");
                    }
                    minimal = Some((p.parse_minimal(body, *body_loc)?, p.loc()));
                    p.bump();
                    Ok(None)
                } else {
                    p.class_body_decl(Some(class), &[]).map(Some)
                }
            })?;
            group_binds(items.into_iter().flatten().collect())
        } else {
            Vec::new()
        };
        Ok(Decl::Class(ClassDecl {
            context,
            name,
            tyvars,
            erased_kind_variables,
            fundeps,
            decls,
            inlines: Vec::new(),
            minimal,
            loc,
        }))
    }

    fn parse_minimal(&self, body: &str, start: Loc) -> PResult<Minimal> {
        let offset = |line, col| Loc {
            line: start.line + line - 1,
            col: if line == 1 { start.col + col - 1 } else { col },
        };
        let mut toks = crate::syntax::lexer::lex_for_module(body, &self.exts)
            .map_err(|e| {
                let loc = offset(e.line, e.col);
                super::ParseError { line: loc.line, col: loc.col, msg: e.msg }
            })?.tokens;
        for tok in &mut toks {
            let start = offset(tok.line, tok.col);
            let end = offset(tok.end_line, tok.end_col);
            (tok.line, tok.col) = (start.line, start.col);
            (tok.end_line, tok.end_col) = (end.line, end.col);
        }
        let mut p = Parser {
            toks, pos: 0, ctx: Vec::new(), semi_done: None, exts: self.exts.clone(),
            kind_annotations: Vec::new(), erased_types: Vec::new(), captured_kind_arguments: None, kind_signature_requirements: Vec::new(), static_count: 0, tlc_stop: false, in_unboxed: 0, in_type_data: false, in_newtype: false, gadt_strict_marks: None,
        };
        if p.at_eof() {
            return Ok(Minimal::All(Vec::new()));
        }
        let formula = p.minimal_alternatives()?;
        if !p.at_eof() {
            return p.unexpected();
        }
        Ok(formula)
    }

    fn minimal_alternatives(&mut self) -> PResult<Minimal> {
        let mut choices = vec![self.minimal_conjunction()?];
        while self.at_res(ROp::Bar) {
            self.bump();
            choices.push(self.minimal_conjunction()?);
        }
        Ok(if choices.len() == 1 { choices.remove(0) } else { Minimal::Any(choices) })
    }

    fn minimal_conjunction(&mut self) -> PResult<Minimal> {
        let mut methods = vec![self.minimal_atom()?];
        while self.at_special(',') {
            self.bump();
            methods.push(self.minimal_atom()?);
        }
        Ok(if methods.len() == 1 { methods.remove(0) } else { Minimal::All(methods) })
    }

    fn minimal_atom(&mut self) -> PResult<Minimal> {
        let loc = self.loc();
        if self.at_special('(') && !matches!(self.peek_raw(1), Tok::VarSym(_) | Tok::QVarSym(..) | Tok::Res(ROp::Tilde | ROp::At)) {
            self.bump();
            if self.at_special(')') {
                self.bump();
                return Ok(Minimal::Method("()".into(), loc));
            }
            let group = self.minimal_alternatives()?;
            self.expect_special(')')?;
            return Ok(group);
        }
        Ok(Minimal::Method(self.binder_name()?, loc))
    }

    fn fundep_variables(&mut self, class: &str, parameters: &[String]) -> PResult<Vec<String>> {
        let mut names = Vec::new();
        while self.real() {
            match self.tok().clone() {
                Tok::VarId(s) => {
                    if !parameters.contains(&s) {
                        return self.err(format!(
                            "Not in scope: type variable ‘{s}’\nOnly variables from the head of class ‘{class}’ can appear in this functional dependency."
                        ));
                    }
                    self.bump();
                    names.push(s);
                }
                _ => break,
            }
        }
        Ok(names)
    }

    fn class_body_decl(&mut self, class: Option<ClassHeader<'_>>, outer: &[String]) -> PResult<Decl> {
        if self.at_kw(Kw::Type) {
            self.require_type_families()?;
            // An associated type: `type F a [:: k]` declares it; `type F T = t` is an equation
            // (an instance's definition or a class default).
            let loc = self.loc();
            self.bump();
            if self.at_kw(Kw::Instance) {
                self.bump();
                let binders = self.family_forall()?;
                let (lhs, erased) = self.family_head_in(outer, binders.as_deref())?;
                let (name, equation) = self.equation_from(lhs, erased)?;
                return Ok(Decl::TypeInstance { name, equation, loc });
            }
            if class.is_none() && self.at_varid("forall") {
                let binders = self.family_forall()?;
                let (lhs, erased) = self.family_head_in(outer, binders.as_deref())?;
                let (name, equation) = self.equation_from(lhs, erased)?;
                return Ok(Decl::TypeInstance { name, equation, loc });
            }
            if self.at_varid("family") {
                self.bump();
            }
            let (head, arguments) = self.head_with_kind_arguments()?;
            if self.at_res(ROp::Eq) {
                // `type F a = (r :: k) | r -> a` (TypeFamilyDependencies) declares an injective
                // family with a named result; injectivity is not checked, so the clause is skipped.
                let save = (self.pos, self.ctx.clone(), self.semi_done);
                self.bump();
                if let Some(result) = self.atype().ok().filter(|_| self.at_res(ROp::Bar)) {
                    let (name, params, invisible_binders) = self.decl_head(head, &arguments)?;
                    let result_kind = match &result {
                        Type::Sig(_, kind) => Some((**kind).clone()),
                        _ => None,
                    };
                    let injective = self.family_result(&name, &params, &result)?;
                    if let Some(class) = class {
                        self.note_invisible_binder_kind(&name, class.name, invisible_binders, class.complete_kind);
                    }
                    return Ok(Decl::TypeFamily { name, params, result_kind, equations: None, abstract_closed: None, data: false, injective, loc });
                }
                (self.pos, self.ctx, self.semi_done) = save;
                let erased_kind_variables = self.family_pattern_kind_variables(&arguments)?;
                let (name, equation) = self.equation_from(head, erased_kind_variables)?;
                return Ok(Decl::TypeInstance {
                    name,
                    equation,
                    loc,
                });
            }
            let (name, params, invisible_binders) = self.decl_head(head, &arguments)?;
            let result_kind = if self.at_res(ROp::DColon) {
                self.bump();
                Some(self.sigtype()?)
            } else {
                None
            };
            if let Some(class) = class {
                self.note_invisible_binder_kind(&name, class.name, invisible_binders, class.complete_kind);
            }
            return Ok(Decl::TypeFamily {
                name,
                params,
                result_kind,
                equations: None,
                abstract_closed: None,
                data: false,
                injective: Vec::new(),
                loc,
            });
        }
        if self.at_kw(Kw::Default) {
            if !self.exts.is_on("DefaultSignatures") {
                return self.err("A default method signature requires DefaultSignatures");
            }
            self.bump();
            return match self.value_decl()? {
                Decl::Sig { names, ty, loc } => Ok(Decl::DefaultSig { names, ty, loc }),
                _ => self.err("a default signature must be a type signature"),
            };
        }
        if self.at_kw(Kw::Data) {
            self.require_type_families()?;
            let loc = self.loc();
            self.bump();
            if let Some(class) = class {
                if self.at_kw(Kw::Instance) {
                    return self.err("An associated data family declaration inside a class cannot use ‘instance’");
                }
                if self.at_varid("family") {
                    self.bump();
                }
                let (head, arguments) = self.head_with_kind_arguments()?;
                let (name, params, invisible_binders) = self.decl_head(head, &arguments)?;
                let result_kind = if self.at_res(ROp::DColon) {
                    self.bump();
                    Some(self.kind_type()?)
                } else {
                    None
                };
                if self.at_res(ROp::Eq) || self.at_kw(Kw::Where) {
                    return self.err(format!(
                        "Associated data family ‘{name}’ cannot have a default definition in class ‘{}’",
                        class.name
                    ));
                }
                self.note_invisible_binder_kind(&name, class.name, invisible_binders, class.complete_kind);
                return Ok(Decl::TypeFamily {
                    name,
                    params,
                    result_kind,
                    equations: None,
                    abstract_closed: None,
                    data: true,
                    injective: Vec::new(),
                    loc,
                });
            }
            if self.at_varid("family") {
                return self.err("A ‘data family’ declaration is not allowed inside an instance");
            }
            if self.at_kw(Kw::Instance) {
                self.bump();
            }
            return self.data_instance(false, outer, loc);
        }
        if self.at_kw(Kw::Newtype) {
            self.require_type_families()?;
            let loc = self.loc();
            self.bump();
            if class.is_some() {
                return self.err("A ‘newtype’ declaration is not allowed inside a class\nDeclare an associated ‘data’ family instead, and use ‘newtype’ in instances.");
            }
            if self.at_kw(Kw::Instance) {
                self.bump();
            }
            return self.data_instance(true, outer, loc);
        }
        let decl = self.value_decl()?;
        if let Decl::Sig { loc, .. } = &decl {
            if class.is_none() && !self.exts.is_on("InstanceSigs") {
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: "A method signature inside an instance requires InstanceSigs".into(),
                });
            }
        }
        Ok(decl)
    }

    fn instance_signature(&mut self, outer: &[&str]) -> PResult<(Vec<TyVarBind>, Vec<Type>, Type, bool)> {
        let binders = if self.at_varid("forall") { Some(self.forall_binders()?) } else { None };
        let ((context, (head, unboxed_head)), arguments) = self.with_kind_arguments(|p| {
            Ok((p.try_context()?, p.instance_head()?))
        })?;
        if let Some(binders) = &binders {
            check_instance_binders(outer, binders, &context, &head, &arguments)?;
        }
        Ok((binders.unwrap_or_default(), context, head, unboxed_head))
    }

    fn instance_decl(&mut self, loc: Loc) -> PResult<Decl> {
        self.expect_kw(Kw::Instance)?;
        let overlap = if let Tok::Overlap(mode) = self.tok().clone() {
            self.bump();
            Some(mode)
        } else {
            None
        };
        let (binders, context, head, unboxed_head) = self.instance_signature(&[])?;
        let mut outer = Vec::new();
        for b in &binders {
            if let Some(k) = &b.kind {
                collect_type_vars(k, &mut outer, true);
            }
            if !outer.contains(&b.name) {
                outer.push(b.name.clone());
            }
        }
        collect_type_vars(&head, &mut outer, true);
        let mut hoisted = Vec::new();
        let decls = if self.at_kw(Kw::Where) {
            self.bump();
            let raw = self.block(|p| p.class_body_decl(None, &outer))?;
            let mut flat = Vec::with_capacity(raw.len());
            for d in raw {
                match d {
                    Decl::Many(ds) => {
                        for inner in ds {
                            if matches!(inner, Decl::Data(_)) {
                                hoisted.push(inner);
                            } else {
                                flat.push(inner);
                            }
                        }
                    }
                    other => flat.push(other),
                }
            }
            group_binds(flat)
        } else {
            Vec::new()
        };
        let inst = Decl::Instance(InstDecl {
            overlap,
            binders,
            context,
            head,
            unboxed_head,
            decls,
            inlines: Vec::new(),
            loc,
        });
        if hoisted.is_empty() {
            Ok(inst)
        } else {
            hoisted.push(inst);
            Ok(Decl::Many(hoisted))
        }
    }

    fn standalone_deriving(&mut self, loc: Loc) -> PResult<Decl> {
        if !self.exts.is_on("StandaloneDeriving") {
            return self.err("A standalone deriving declaration requires StandaloneDeriving");
        }
        self.expect_kw(Kw::Deriving)?;
        // DerivingVia: `deriving via (V) instance C T`, `deriving via forall a. T a instance ..`.
        let via = if self.take_deriving_via()? {
            Some(self.kinded_sigtype()?)
        } else {
            None
        };
        let strategy_loc = self.loc();
        let strategy = if via.is_some() { None } else { self.deriving_strategy()? };
        self.expect_kw(Kw::Instance)?;
        if matches!(self.tok(), Tok::Overlap(_)) {
            self.bump();
        }
        let mut outer = Vec::new();
        if let Some(v) = &via {
            collect_via_scope(v, &mut outer);
        }
        let (_, context, head, unboxed_head) = self.instance_signature(&outer)?;
        self.check_deriving_strategy(strategy, strategy_loc)?;
        Ok(Decl::Deriving(StandaloneDeriving {
            strategy,
            via,
            context,
            head,
            unboxed_head,
            loc,
        }))
    }

    fn instance_head(&mut self) -> PResult<(Type, bool)> {
        let start = self.pos;
        let head = self.btype()?;
        if !self.exts.is_on("MultiParamTypeClasses") {
            let mut class = &head;
            let mut parameters = 0;
            while let Type::App(f, _) = class {
                class = f;
                parameters += 1;
            }
            if matches!(class, Type::OpChain(..)) {
                parameters += 2;
            }
            if parameters != 1 && matches!(class, Type::Con(..) | Type::OpChain(..)) {
                let count = if parameters == 0 { "no class parameters".into() } else { format!("{parameters} class parameters") };
                let loc = head.loc();
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: format!("Instance head supplies {count}.\nEnable MultiParamTypeClasses for this instance."),
                });
            }
        }
        let unboxed_head = self.exts.is_on("UnboxedTuples")
            && (start..self.pos.saturating_sub(1)).any(|i| {
                self.toks[i].tok == Tok::Special('(')
                    && match &self.toks[i + 1].tok {
                        Tok::VarSym(op) if op == "##" => true,
                        Tok::VarSym(op) if op == "#" => {
                            i + 2 >= self.pos || self.toks[i + 2].tok != Tok::Special(')')
                        }
                        _ => false,
                    }
            });
        Ok((head, unboxed_head))
    }

    fn foreign_decl(&mut self, loc: Loc) -> PResult<Decl> {
        self.expect_kw(Kw::Foreign)?;
        let import = if self.at_kw(Kw::Import) {
            self.bump();
            true
        } else if self.at_varid("export") {
            self.bump();
            false
        } else {
            return self.unexpected();
        };
        // `prim` is also used for hsc's own runtime primitives.
        let prim = self.at_varid("prim");
        let capi = self.at_varid("capi");
        if !["ccall", "capi", "stdcall", "prim", "javascript"]
            .iter()
            .any(|cc| self.at_varid(cc))
        {
            return self.err("Expected a calling convention such as ‘ccall’ in the foreign declaration");
        }
        if capi && !self.exts.is_on("CApiFFI") {
            return self.err("The ‘capi’ calling convention requires CApiFFI");
        }
        self.bump();
        // An unsafe call keeps the runtime to itself; a safe one (the default) lets other threads
        // run while it is in C: `%unsafe` marks the former in the entity.
        let safety_marker = import && *self.peek_raw(1) != Tok::Res(ROp::DColon);
        let unsafe_call = safety_marker && self.at_varid("unsafe");
        let interruptible = safety_marker && self.at_varid("interruptible");
        if interruptible && !self.exts.is_on("InterruptibleFFI") {
            return self.err("An ‘interruptible’ foreign import requires InterruptibleFFI");
        }
        if unsafe_call || interruptible || (safety_marker && self.at_varid("safe")) {
            self.bump();
        }
        let entity = match self.tok().clone() {
            Tok::Str(s) if self.real() => {
                if import && capi && s.trim() == "wrapper" {
                    return self.err("A ‘wrapper’ import cannot use the ‘capi’ calling convention");
                }
                self.bump();
                Some(s)
            }
            _ => None,
        };
        let name = self.binder_name()?;
        // A capi import is called through a C wrapper (it may name a macro): `%capi` marks it.
        let entity = if capi { Some(format!("%capi {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
        let entity = if unsafe_call && !prim { Some(format!("%unsafe {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
        let entity = if interruptible && !prim { Some(format!("%interruptible {}", entity.unwrap_or_else(|| name.clone()))) } else { entity };
        self.expect_res(ROp::DColon)?;
        let ty = self.sigtype()?;
        Ok(Decl::Foreign {
            import,
            prim,
            entity,
            name,
            ty,
            loc,
        })
    }
}

/// True for names that denote constructors (start with `:`).
pub(super) fn is_con_op(name: &str) -> bool {
    name.starts_with(':')
}

impl Parser {
    /// After `pattern`: a signature `P, Q :: t`, or a synonym definition.
    fn pattern_decl(&mut self, loc: Loc) -> PResult<Decl> {
        let op_sig = *self.tok() == Tok::Special('(')
            && matches!(self.peek_raw(1), Tok::ConSym(_))
            && *self.peek_raw(2) == Tok::Special(')')
            && matches!(self.peek_raw(3), Tok::Res(ROp::DColon) | Tok::Special(','));
        if op_sig || (matches!(self.tok(), Tok::ConId(_)) && matches!(self.peek_raw(1), Tok::Res(ROp::DColon) | Tok::Special(','))) {
            let mut names = Vec::new();
            loop {
                match self.tok().clone() {
                    Tok::ConId(s) => {
                        self.bump();
                        names.push(s);
                    }
                    Tok::Special('(') => names.push(self.paren_op()?.name),
                    _ => return self.unexpected(),
                }
                if self.at_special(',') {
                    self.bump();
                } else {
                    break;
                }
            }
            self.expect_res(ROp::DColon)?;
            let ty = self.sigtype()?;
            return Ok(Decl::PatSynSig { names, ty, loc });
        }
        // An infix synonym: `pattern x :<| xs <- ...`.
        let infix = match (self.tok().clone(), self.peek_raw(1).clone(), self.peek_raw(2).clone()) {
            (Tok::VarId(l), Tok::ConSym(op), Tok::VarId(r)) => {
                self.bump();
                self.bump();
                self.bump();
                Some((op, vec![l, r]))
            }
            _ => None,
        };
        let is_infix = infix.is_some();
        let (name, mut args) = match infix {
            Some(x) => x,
            None => {
                let name = match self.tok().clone() {
                    Tok::ConId(s) if self.real() => {
                        self.bump();
                        s
                    }
                    Tok::Special('(') if matches!(self.peek_raw(1), Tok::ConSym(_)) => self.paren_op()?.name,
                    _ => return self.unexpected(),
                };
                (name, Vec::new())
            }
        };
        while self.real() && !is_infix {
            match self.tok().clone() {
                Tok::VarId(v) => {
                    self.bump();
                    args.push(v);
                }
                _ => break,
            }
        }
        // A record pattern synonym `P{f1, .., fn}`: its arguments are the fields, and each field
        // is also a selector function.
        let record = self.at_special('{');
        if record {
            self.bump();
            self.ctx.push(Ctx::Explicit);
            args.clear();
            while !self.at_special('}') {
                match self.tok().clone() {
                    Tok::VarId(v) if self.real() => {
                        self.bump();
                        args.push(v);
                    }
                    _ => return self.unexpected(),
                }
                if self.at_special(',') {
                    self.bump();
                }
            }
            self.bump();
            self.ctx.pop();
        }
        let (pat, dir) = if self.at_res(ROp::Eq) {
            self.bump();
            let e = self.expr()?;
            (self.expr_to_pat(e)?, PatSynDir::Implicit)
        } else if self.at_res(ROp::LArrow) {
            self.bump();
            let e = self.expr()?;
            let pat = self.expr_to_pat(e)?;
            if self.at_kw(Kw::Where) {
                self.bump();
                let decls = group_binds(self.block(|p| p.local_decl())?);
                (pat, PatSynDir::Explicit(decls))
            } else {
                (pat, PatSynDir::Unidirectional)
            }
        } else {
            return self.unexpected();
        };
        let synonym = Decl::PatSyn { name: name.clone(), args: args.clone(), record, pat, dir, loc };
        if !record {
            return Ok(synonym);
        }
        let mut decls = vec![synonym];
        for (i, field) in args.iter().enumerate() {
            let pats: Vec<Pat> = (0..args.len())
                .map(|j| if j == i { Pat::Var("sel%x".into(), loc) } else { Pat::Wild(loc) })
                .collect();
            let body = Expr::Var(QName::unqual("sel%x"), loc);
            decls.push(Decl::Fun {
                name: field.clone(),
                clauses: vec![Clause {
                    pats: vec![Pat::Con(QName::unqual(name.clone()), pats, loc)],
                    rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() },
                    loc,
                    end: loc,
                }],
                loc,
            });
        }
        Ok(Decl::Many(decls))
    }
}

impl Parser {
    /// `(a, b, ..)` or `()` as a whole constructor body (the built-in tuple types).
    fn is_builtin_tuple_body(&self) -> bool {
        if !self.at_special('(') {
            return false;
        }
        if *self.peek_raw(1) == Tok::Special(')') {
            return true;
        }
        let mut k = 1;
        let mut vars = 0;
        loop {
            match self.peek_raw(k) {
                Tok::VarId(_) => vars += 1,
                _ => return false,
            }
            k += 1;
            match self.peek_raw(k) {
                Tok::Special(',') => k += 1,
                Tok::Special(')') => return vars >= 2,
                _ => return false,
            }
        }
    }
}

fn collect_via_scope<'a>(ty: &'a Type, out: &mut Vec<&'a str>) {
    fn free_vars<'a>(ty: &'a Type, out: &mut Vec<&'a str>) {
        match ty {
            Type::Var(v, _) => {
                if !out.contains(&v.as_str()) {
                    out.push(v.as_str());
                }
            }
            Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
                free_vars(a, out);
                free_vars(b, out);
            }
            Type::MultFun(m, a, b) => {
                free_vars(a, out);
                free_vars(m, out);
                free_vars(b, out);
            }
            Type::List(t, _) => free_vars(t, out),
            Type::Tuple(ts, _) => {
                ts.iter().for_each(|t| free_vars(t, out));
            }
            Type::Qual(ctx, body) => {
                ctx.iter().for_each(|t| free_vars(t, out));
                free_vars(body, out);
            }
            Type::Forall { binders, body, .. } => {
                for b in binders {
                    if let Some(k) = &b.kind {
                        free_vars(k, out);
                    }
                    if !out.contains(&b.name.as_str()) {
                        out.push(b.name.as_str());
                    }
                }
                free_vars(body, out);
            }
            Type::OpChain(items, _) => {
                for it in items {
                    if let crate::syntax::ast::TypeOpItem::Operand(t) = it {
                        free_vars(t, out);
                    }
                }
            }
            _ => {}
        }
    }
    match ty {
        Type::Forall { binders, body, .. } => {
            for b in binders {
                if !out.contains(&b.name.as_str()) {
                    out.push(b.name.as_str());
                }
            }
            if matches!(body.as_ref(), Type::Forall { .. }) {
                collect_via_scope(body, out);
            }
        }
        other => free_vars(other, out),
    }
}

fn check_instance_binders(
    outer: &[&str], binders: &[TyVarBind], context: &[Type], head: &Type, arguments: &[KindArgument],
) -> PResult<()> {
    let unbound = |name: &str, loc: Loc| super::ParseError {
        line: loc.line,
        col: loc.col,
        msg: format!("Not in scope: type variable ‘{name}’\nBind it before using it in this instance header."),
    };
    let mut scope: Vec<&str> = outer.to_vec();
    for binder in binders {
        if let Some(kind) = &binder.kind {
            if let Some((name, loc)) = kind.first_unbound_variable(|name, _| scope.contains(&name)) {
                return Err(unbound(name, loc));
            }
        }
        scope.push(binder.name.as_str());
    }
    let types = context.iter().chain(std::iter::once(head)).chain(arguments.iter().map(|arg| &arg.ty));
    if let Some((name, loc)) = types
        .filter_map(|ty| ty.first_unbound_variable(|name, _| scope.contains(&name)))
        .min_by_key(|(_, loc)| *loc)
    {
        return Err(unbound(name, loc));
    }
    Ok(())
}

fn check_family_binders(
    outer: &[String], binders: &[(TyVarBind, Loc)], head: &Type, arguments: &[KindArgument],
) -> PResult<()> {
    let unbound = |name: &str, loc: Loc| super::ParseError {
        line: loc.line,
        col: loc.col,
        msg: format!("Not in scope: type variable ‘{name}’\nBind it in the ‘forall’ for this family instance."),
    };
    let mut scope: Vec<&str> = outer.iter().map(String::as_str).collect();
    for (binder, _) in binders {
        if let Some(kind) = &binder.kind {
            if let Some((name, loc)) = kind.first_unbound_variable(|name, _| scope.contains(&name)) {
                return Err(unbound(name, loc));
            }
        }
        scope.push(binder.name.as_str());
    }
    let mut used = Vec::new();
    let types = std::iter::once(head).chain(arguments.iter().map(|argument| &argument.ty));
    if let Some((name, loc)) = types
        .filter_map(|ty| ty.first_unbound_variable(|name, _| scope.contains(&name)))
        .min_by_key(|(_, loc)| *loc)
    {
        return Err(unbound(name, loc));
    }
    head.extend_variable_scope(&mut used);
    for argument in arguments {
        argument.ty.extend_variable_scope(&mut used);
    }
    // A kind variable can be used by a pattern through the kind of another binder.
    for (binder, _) in binders.iter().rev() {
        if used.contains(&binder.name) {
            if let Some(kind) = &binder.kind {
                kind.extend_variable_scope(&mut used);
            }
        }
    }
    let unused: Vec<_> = binders.iter().filter(|(binder, _)| !used.contains(&binder.name)).collect();
    if let Some((_, loc)) = unused.first() {
        let names = unused.iter().map(|(binder, _)| format!("‘{}’", binder.name)).collect::<Vec<_>>().join(", ");
        let message = if unused.len() == 1 {
            format!("Type variable {names} is bound by ‘forall’ but does not occur in a family pattern")
        } else {
            format!("Type variables {names} are bound by ‘forall’ but do not occur in any family pattern")
        };
        return Err(super::ParseError {
            line: loc.line,
            col: loc.col,
            msg: format!("{message}\nUse each variable on the left-hand side or remove its binder."),
        });
    }
    Ok(())
}

/// The type variables of a type, in order of first occurrence.
pub(crate) fn type_vars_of(t: &Type, out: &mut Vec<String>) {
    collect_type_vars(t, out, false);
}

fn collect_type_vars(t: &Type, out: &mut Vec<String>, include_kinds: bool) {
    fn collect<'a>(t: &'a Type, out: &mut Vec<String>, bound: &mut Vec<&'a str>, include_kinds: bool) {
        match t {
            Type::Var(v, _) => {
                if !bound.contains(&v.as_str()) && !out.contains(v) {
                    out.push(v.clone());
                }
            }
            Type::Sig(t, kind) => {
                collect(t, out, bound, include_kinds);
                if include_kinds {
                    collect(kind, out, bound, include_kinds);
                }
            }
            Type::App(f, a) | Type::Fun(f, a) => {
                collect(f, out, bound, include_kinds);
                collect(a, out, bound, include_kinds);
            }
            Type::MultFun(m, f, a) => {
                collect(f, out, bound, include_kinds);
                collect(m, out, bound, include_kinds);
                collect(a, out, bound, include_kinds);
            }
            Type::Forall { binders, body, .. } if include_kinds => {
                let mark = bound.len();
                for binder in binders {
                    if let Some(kind) = &binder.kind {
                        collect(kind, out, bound, include_kinds);
                    }
                    bound.push(&binder.name);
                }
                collect(body, out, bound, include_kinds);
                bound.truncate(mark);
            }
            Type::List(e, _) => collect(e, out, bound, include_kinds),
            Type::Tuple(ts, _) => ts.iter().for_each(|x| collect(x, out, bound, include_kinds)),
            Type::Qual(cs, b) => {
                cs.iter().for_each(|x| collect(x, out, bound, include_kinds));
                collect(b, out, bound, include_kinds);
            }
            Type::OpChain(items, _) => {
                for it in items {
                    if let TypeOpItem::Operand(x) = it {
                        collect(x, out, bound, include_kinds);
                    }
                }
            }
            _ => {}
        }
    }
    collect(t, out, &mut Vec::new(), include_kinds);
}
