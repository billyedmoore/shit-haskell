//! Types, contexts and kinds.

use std::collections::{HashMap, HashSet};

use super::{InvisibleBinder, KindArgument, KindArgumentSite, PResult, Parser};
use crate::syntax::ast::*;
use crate::syntax::token::{Kw, ROp, Tok};

/// Match each invisible binder after consuming the required kind arguments that precede it.
pub(super) fn unmatched_kind_binder(
    kind: &Type, aliases: &HashMap<&str, &Type>, imports: &[Import], binders: &[InvisibleBinder],
) -> Option<Loc> {
    #[derive(PartialEq, Eq)]
    enum Parameter {
        Specified,
        Required,
    }

    let mut parameters = Vec::new();
    if !matches!(kind, Type::Forall { .. }) {
        let mut implicit = Vec::new();
        kind.extend_variable_scope(&mut implicit);
        parameters.extend(implicit.into_iter().map(|_| Parameter::Specified));
    }
    let mut result = kind;
    let mut aliases_seen = HashSet::new();
    let known_result = loop {
        match result {
            Type::Forall { binders, body, visible, .. } => {
                if *visible {
                    parameters.extend(binders.iter().map(|_| Parameter::Required));
                } else {
                    parameters.extend(binders.iter().filter(|b| !b.inferred).map(|_| Parameter::Specified));
                }
                result = body;
            }
            Type::Fun(_, body) | Type::MultFun(_, _, body) => {
                parameters.push(Parameter::Required);
                result = body;
            }
            Type::Con(name, _) if name.qual.is_none() && aliases.contains_key(name.name.as_str()) => {
                if !aliases_seen.insert(name.name.as_str()) {
                    break false;
                }
                result = aliases[name.name.as_str()];
            }
            Type::Con(name, _) => break known_terminal_kind(name, imports),
            Type::Var(..) => break true,
            _ => break false,
        }
    };

    let mut parameters = parameters.into_iter();
    let mut consumed = 0;
    for binder in binders {
        while consumed < binder.preceding_parameters {
            if !parameters.any(|parameter| parameter == Parameter::Required) {
                return known_result.then_some(binder.at);
            }
            consumed += 1;
        }
        match parameters.next() {
            Some(Parameter::Specified) => {}
            Some(Parameter::Required) => return Some(binder.at),
            None => return known_result.then_some(binder.at),
        }
    }
    None
}

fn known_terminal_kind(name: &QName, imports: &[Import]) -> bool {
    if !matches!(name.name.as_str(), "Type" | "Constraint") {
        return false;
    }
    if name.qual.as_deref() == Some("%G:GHC.Types") {
        return true;
    }
    imports.iter().any(|import| {
        if !matches!(import.module.as_str(), "Data.Kind" | "GHC.Types" | "GHC.Exts") {
            return false;
        }
        let visible = match &name.qual {
            Some(qualifier) => import.alias.as_ref().unwrap_or(&import.module) == qualifier,
            None => !import.qualified,
        };
        visible && import.items.as_ref().is_none_or(|items| {
            items.iter().any(|item| {
                matches!(item, IEItem::Thing { name: q, .. } if q.name == name.name)
            }) != import.hiding
        })
    })
}

impl Parser {
    fn require_data_kinds(&self, loc: Loc, construct: &str) -> PResult<()> {
        if self.exts.is_on("DataKinds") {
            return Ok(());
        }
        Err(super::ParseError {
            line: loc.line,
            col: loc.col,
            msg: format!("{construct} requires DataKinds"),
        })
    }

    pub(super) fn kind_signature(&mut self) -> PResult<Type> {
        self.expect_res(ROp::DColon)?;
        if !self.exts.is_on("KindSignatures") {
            return self.err("A kind annotation requires KindSignatures");
        }
        self.kind_type()
    }

    pub(super) fn kind_type(&mut self) -> PResult<Type> {
        let kind = self.sigtype()?;
        if !self.exts.is_on("DataKinds") {
            if let Some((construct, loc)) = kind_collection(&kind) {
                self.require_data_kinds(loc, construct)?;
            }
            let flag = crate::diagnostic::Warning::DataKindsTypeConstructors;
            if self.exts.warnings.level(flag).is_some() {
                self.kind_annotations.push(kind.clone());
            }
        }
        if self.exts.warnings.any_unused() {
            self.erased_types.push(kind.clone());
        }
        Ok(kind)
    }

    pub(super) fn forall_binders(&mut self) -> PResult<Vec<TyVarBind>> {
        self.located_forall_binders()
            .map(|binders| binders.into_iter().map(|(binder, _)| binder).collect())
    }

    pub(super) fn located_forall_binders(&mut self) -> PResult<Vec<(TyVarBind, Loc)>> {
        if !self.exts.is_on("ExplicitForAll") {
            return self.err("Explicit ‘forall’ in a type requires ExplicitForAll");
        }
        self.located_quantified_binders()
    }

    pub(super) fn quantified_binders(&mut self) -> PResult<Vec<TyVarBind>> {
        self.located_quantified_binders()
            .map(|binders| binders.into_iter().map(|(binder, _)| binder).collect())
    }

    fn located_quantified_binders(&mut self) -> PResult<Vec<(TyVarBind, Loc)>> {
        self.bump();
        let mut binders = Vec::new();
        let mut locations = HashMap::new();
        while !self.at_varsym(".") {
            let (binder, loc) = self.tyvar_binder()?;
            if let Some(first) = locations.insert(binder.name.clone(), loc) {
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: format!(
                        "Duplicate binder ‘{}’ in this ‘forall’\nThe first binder is at line {}, column {}.",
                        binder.name, first.line, first.col,
                    ),
                });
            }
            binders.push((binder, loc));
        }
        self.bump();
        Ok(binders)
    }

    /// `[forall binders .] [context =>] type`
    pub(super) fn sigtype(&mut self) -> PResult<Type> {
        self.sigtype_with_head(false)
    }

    /// `sigtype [:: kind]`
    pub(super) fn kinded_sigtype(&mut self) -> PResult<Type> {
        let mut t = self.sigtype()?;
        if self.at_res(ROp::DColon) {
            let kind = self.kind_signature()?;
            t = Type::Sig(Box::new(t), Box::new(kind));
        }
        Ok(t)
    }

    fn sigtype_with_head(&mut self, declaration_head: bool) -> PResult<Type> {
        if self.at_varid("forall") {
            let (binders, visible) = self.sig_forall_binders()?;
            let body = self.sigtype()?;
            let binders = binders.into_iter().map(|(b, _)| b).collect();
            return Ok(Type::Forall { binders, body: Box::new(body), parenthesized: false, visible });
        }
        let t = self.type_expr_with_head(declaration_head)?;
        if self.at_res(ROp::DArrow) {
            self.bump();
            let ctx = self.context_items(t)?;
            let body = self.sigtype()?;
            return Ok(Type::Qual(ctx, Box::new(body)));
        }
        Ok(t)
    }

    /// Parses `forall binders .` (`visible = false`) or `forall binders ->` (`visible = true`).
    fn sig_forall_binders(&mut self) -> PResult<(Vec<(TyVarBind, Loc)>, bool)> {
        if !self.exts.is_on("ExplicitForAll") {
            return self.err("Explicit ‘forall’ in a type requires ExplicitForAll");
        }
        self.bump();
        let mut binders = Vec::new();
        let mut locations = HashMap::new();
        while !self.at_varsym(".") && !self.at_res(ROp::RArrow) {
            let (binder, loc) = self.tyvar_binder()?;
            if let Some(first) = locations.insert(binder.name.clone(), loc) {
                return Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: format!(
                        "Duplicate binder ‘{}’ in this ‘forall’\nThe first binder is at line {}, column {}.",
                        binder.name, first.line, first.col,
                    ),
                });
            }
            binders.push((binder, loc));
        }
        let visible = self.at_res(ROp::RArrow);
        self.bump();
        Ok((binders, visible))
    }

    /// `btype [-> type]`
    pub(super) fn type_expr(&mut self) -> PResult<Type> {
        self.type_expr_with_head(false)
    }

    fn type_expr_with_head(&mut self, declaration_head: bool) -> PResult<Type> {
        let t = self.btype_with_head(declaration_head)?;
        // LinearTypes: a multiplicity arrow `%1 ->`, `%m ->`, or Unicode `⊸`.
        // `%1` and `⊸` desugar directly to `GHC.Types.'One` and do not require `DataKinds`.
        let mut mult: Option<Type> = None;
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
            if let Ok(m) = parsed_mult {
                if self.at_res(ROp::RArrow) {
                    if !self.exts.is_on("LinearTypes") {
                        self.restore_pos_state(saved);
                        return self.err("Linear function arrows require LinearTypes");
                    }
                    mult = Some(m);
                } else {
                    self.restore_pos_state(saved);
                }
            } else {
                self.restore_pos_state(saved);
            }
        }
        if self.at_res(ROp::RArrow) || self.at_res(ROp::Lolly) {
            let is_lolly = self.at_res(ROp::Lolly);
            let arrow_loc = self.loc();
            if is_lolly && !self.exts.is_on("LinearTypes") {
                return self.err("Linear function arrows require LinearTypes");
            }
            self.bump();
            let r = self.sigtype()?;
            if let Some(m) = mult {
                return Ok(Type::MultFun(Box::new(m), Box::new(t), Box::new(r)));
            }
            if is_lolly {
                let one = Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "'One".into() }, arrow_loc);
                return Ok(Type::MultFun(Box::new(one), Box::new(t), Box::new(r)));
            }
            return Ok(Type::Fun(Box::new(t), Box::new(r)));
        }
        Ok(t)
    }

    /// Type application chain with infix type operators.
    pub(super) fn btype(&mut self) -> PResult<Type> {
        self.btype_with_head(false)
    }

    pub(super) fn btype_with_head(&mut self, declaration_head: bool) -> PResult<Type> {
        let loc = self.loc();
        let captured_before = self.captured_kind_arguments.as_ref().map(Vec::len);
        let mut items = Vec::new();
        let mut app = self.app_type(declaration_head)?;
        loop {
            let op_loc = self.loc();
            let Some(op) = self.type_operator() else { break };
            items.push(TypeOpItem::Operand(app));
            items.push(TypeOpItem::Op(op, op_loc));
            app = self.app_type(declaration_head)?;
        }
        if items.is_empty() {
            return Ok(app);
        }
        // In an infix head, each operand is itself an argument to the operator.
        // Interpret any `@` in those operands as part of their type.
        if let (true, Some(before), Some(arguments)) =
            (declaration_head, captured_before, &mut self.captured_kind_arguments)
        {
            for argument in &mut arguments[before..] {
                if let KindArgumentSite::Head(at) = argument.site {
                    argument.site = KindArgumentSite::InfixOperand(at);
                }
            }
        }
        items.push(TypeOpItem::Operand(app));
        Ok(Type::OpChain(items, loc))
    }

    fn app_type(&mut self, declaration_head: bool) -> PResult<Type> {
        let mut t = self.atype_with_head(declaration_head)?;
        loop {
            if self.starts_atype() {
                let a = self.atype()?;
                t = Type::App(Box::new(t), Box::new(a));
            } else if self.real() && self.at_res(ROp::At) && self.raw().space_before && !self.raw().space_after {
                // A head can introduce a binder or match a kind pattern. Its caller
                // knows which applies once it has seen the rest of the declaration.
                let site = if declaration_head {
                    KindArgumentSite::Head(self.loc())
                } else {
                    if !self.exts.is_on("TypeApplications") {
                        return self.err("A visible kind application requires TypeApplications");
                    }
                    KindArgumentSite::TypeApplication
                };
                self.bump();
                let ty = self.atype()?;
                if self.exts.warnings.any_unused() {
                    self.erased_types.push(ty.clone());
                }
                if let Some(arguments) = &mut self.captured_kind_arguments {
                    arguments.push(KindArgument { ty, site });
                }
            } else {
                break;
            }
        }
        Ok(t)
    }

    fn starts_atype(&self) -> bool {
        if !self.real() {
            return false;
        }
        match self.tok() {
            Tok::VarId(s) => s.as_str() != "forall",
            Tok::ConId(_)
            | Tok::QConId(..)
            | Tok::Special('(' | '[')
            | Tok::Kw(Kw::Underscore)
            | Tok::Int(_)
            | Tok::Char(_)
            | Tok::Str(_) => true,
            // StarIsType: `*` is `Type`, an argument too (reflection's `Proxy (a * b)` is
            // `Proxy (a Type b)`, as GHC reads it). TemplateHaskell type splices (`$t`, `$(e)`).
            Tok::VarSym(s) => (s == "*" && self.exts.is_on("StarIsType")) || self.at_splice(),
            // A tick before a constructor operator is an infix promoted operator, not an argument.
            Tok::Special('\'') => !matches!(self.peek_raw(1), Tok::ConSym(_)),
            _ => false,
        }
    }

    fn type_operator(&mut self) -> Option<QName> {
        if !self.real() {
            return None;
        }
        let q = match self.tok().clone() {
            Tok::ConSym(s) => QName::unqual(s),
            Tok::QConSym(m, s) => QName {
                qual: Some(m),
                name: s,
            },
            Tok::VarSym(s)
                if ((s != "!" && s != ".") || self.exts.is_on("TypeOperators"))
                    && !(s == "#" && *self.peek_raw(1) == Tok::Special(')'))
                    && (s != "%" || self.raw().space_after)
                    && (s != "*" || !self.exts.is_on("StarIsType"))
                    && !self.at_splice() =>
            {
                QName::unqual(s)
            }
            Tok::Res(ROp::Tilde) => QName::unqual("~"),
            // A qualified operator (`Eq.~~`, boring's `a Eq.~~ b =>`); the equalities `~` and `~~` are built in,
            // whatever module names it.
            Tok::QVarSym(_, s) if s == "~" || s == "~~" => QName::unqual(s),
            Tok::QVarSym(m, s) => QName { qual: Some(m), name: s },
            // DataKinds: a promoted infix constructor `':+:`.
            Tok::Special('\'') if matches!(self.peek_raw(1), Tok::ConSym(_)) => {
                let Tok::ConSym(s) = self.peek_raw(1).clone() else { return None };
                self.bump();
                QName::unqual(format!("'{s}"))
            }
            Tok::Special('`') => {
                let name = match self.peek_raw(1).clone() {
                    Tok::ConId(s) | Tok::VarId(s) if *self.peek_raw(2) == Tok::Special('`') => {
                        QName::unqual(s)
                    }
                    // ``a `VU.As` b``: a qualified type constructor used infix.
                    Tok::QConId(m, s) if *self.peek_raw(2) == Tok::Special('`') => QName { qual: Some(m), name: s },
                    _ => return None,
                };
                self.bump();
                self.bump();
                self.bump();
                return Some(name);
            }
            _ => return None,
        };
        self.bump();
        Some(q)
    }

    pub(super) fn atype(&mut self) -> PResult<Type> {
        self.atype_with_head(false)
    }

    fn atype_with_head(&mut self, declaration_head: bool) -> PResult<Type> {
        let loc = self.loc();
        if !self.real() {
            return self.unexpected();
        }
        match self.tok().clone() {
            Tok::VarSym(_) if self.at_splice() => {
                self.bump();
                let inner = if self.at_special('(') {
                    self.bump();
                    // A type annotation inside the splice expression has its own scope.
                    let saved = self.captured_kind_arguments.take();
                    let e = self.expr();
                    self.captured_kind_arguments = saved;
                    let e = e?;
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
                Ok(Type::Splice(Box::new(inner), loc))
            }
            Tok::VarId(s) => {
                self.bump();
                Ok(Type::Var(s, loc))
            }
            Tok::ConId(_) | Tok::QConId(..) => {
                let q = self.qcon()?;
                Ok(Type::Con(q, loc))
            }
            Tok::Kw(Kw::Underscore) => {
                self.bump();
                Ok(Type::Wild(loc))
            }
            // A strictness or laziness mark on a GADT positional field type (`!t`, `~t`).
            Tok::VarSym(s) if s == "!" && self.real() => {
                if self.in_type_data {
                    return self.err("Illegal strictness annotation in ‘type data’ declaration");
                }
                if self.gadt_strict_marks.is_none() {
                    return self.err("Unexpected strictness annotation");
                }
                self.bump();
                let t = self.atype()?;
                if let Some(marks) = &mut self.gadt_strict_marks {
                    marks.push((t.loc(), true));
                }
                Ok(t)
            }
            Tok::Res(ROp::Tilde) if self.real() => {
                if self.in_type_data {
                    return self.err("Illegal laziness annotation in ‘type data’ declaration");
                }
                if self.in_newtype {
                    return self.err("A newtype constructor must not have a strictness annotation");
                }
                if self.gadt_strict_marks.is_none() {
                    return self.err("Unexpected laziness annotation");
                }
                if !self.exts.is_on("StrictData") {
                    return self.err("Lazy field annotations (~) require StrictData");
                }
                self.bump();
                let t = self.atype()?;
                if let Some(marks) = &mut self.gadt_strict_marks {
                    marks.push((t.loc(), false));
                }
                Ok(t)
            }
            // ImplicitParams: `?x :: t` is the constraint `?x t`.
            Tok::VarSym(s) if s == "?" && self.real() && self.exts.is_on("ImplicitParams") => {
                self.bump();
                let name = match self.tok().clone() {
                    Tok::VarId(v) if self.real() => v,
                    _ => return self.unexpected(),
                };
                self.bump();
                self.expect_res(ROp::DColon)?;
                let ty = self.sigtype()?;
                Ok(Type::App(Box::new(Type::Con(QName::unqual(format!("?{name}")), loc)), Box::new(ty)))
            }
            // DataKinds: `'Con` names a promoted data constructor; `'[]` the promoted empty list.
            Tok::Special('\'') => {
                self.bump();
                match self.tok().clone() {
                    Tok::ConId(_) | Tok::QConId(..) => {
                        let q = self.qcon()?;
                        Ok(Type::Con(QName { qual: q.qual, name: format!("'{}", q.name) }, loc))
                    }
                    Tok::Special('[') => {
                        self.require_data_kinds(loc, "A promoted list")?;
                        self.bump();
                        let mut elems = Vec::new();
                        if !self.at_special(']') {
                            elems.push(self.kinded_sigtype()?);
                            while self.at_special(',') {
                                self.bump();
                                elems.push(self.kinded_sigtype()?);
                            }
                        }
                        self.expect_special(']')?;
                        Ok(promoted_list(elems, loc))
                    }
                    // `'(:)` and `'(,)`: a parenthesised constructor, promoted.
                    Tok::Special('(') => match self.atype()? {
                        Type::Con(q, _) => {
                            if q.qual.is_none() && (q.name == "()" || q.name.starts_with("(,")) {
                                self.require_data_kinds(loc, "A promoted tuple")?;
                            }
                            Ok(Type::Con(QName { qual: q.qual, name: format!("'{}", q.name) }, loc))
                        }
                        Type::Tuple(elems, _) => {
                            self.require_data_kinds(loc, "A promoted tuple")?;
                            Ok(promoted_tuple(elems, loc))
                        }
                        other => Ok(other),
                    },
                    _ => self.unexpected(),
                }
            }
            // StarIsType: `*` is the kind of types, GHC.Types' `Type` whatever the module imports.
            Tok::VarSym(s) if s == "*" && self.exts.is_on("StarIsType") => {
                self.bump();
                Ok(Type::Con(QName { qual: Some("%G:GHC.Types".into()), name: "Type".into() }, loc))
            }
            Tok::Int(s) => {
                self.require_data_kinds(loc, "A type-level literal")?;
                self.bump();
                Ok(Type::Lit(Lit::Int(s), loc))
            }
            Tok::Str(s) => {
                self.require_data_kinds(loc, "A type-level literal")?;
                self.bump();
                Ok(Type::Lit(Lit::Str(s), loc))
            }
            // A type-level character (DataKinds): `'x'`.
            Tok::Char(c) => {
                self.require_data_kinds(loc, "A type-level literal")?;
                self.bump();
                Ok(Type::Lit(Lit::Char(c), loc))
            }
            Tok::Special('(') => {
                self.bump();
                // QuasiQuotes in type position: `expand_quasiquotes` expands `[qq|text|]`
                // into `(hsc'quasiquote qq "text")`.
                if matches!(self.tok(), Tok::VarId(v) if v == crate::th::QUASI_QUOTE) {
                    self.bump();
                    let quoter_loc = self.loc();
                    let quoter = match self.tok().clone() {
                        Tok::VarId(v) => {
                            self.bump();
                            Expr::Var(QName::unqual(v), quoter_loc)
                        }
                        Tok::QVarId(q, v) => {
                            self.bump();
                            Expr::Var(QName { qual: Some(q), name: v }, quoter_loc)
                        }
                        _ => return self.unexpected(),
                    };
                    let text_loc = self.loc();
                    let text = match self.tok().clone() {
                        Tok::Str(s) => {
                            self.bump();
                            Expr::Lit(Lit::Str(s), text_loc)
                        }
                        _ => return self.unexpected(),
                    };
                    self.expect_special(')')?;
                    let quote_type = Expr::Var(
                        QName { qual: Some("%G:GHC.Internal.TH.Quote".into()), name: "quoteType".into() },
                        loc,
                    );
                    let body = Expr::App(
                        Box::new(Expr::App(Box::new(quote_type), Box::new(quoter))),
                        Box::new(text),
                    );
                    return Ok(Type::Splice(Box::new(body), loc));
                }
                // UnboxedTuples: `(##)` is the unboxed unit type, lexed as one symbol. Without
                // UnboxedTuples/UnboxedSums, `(##)` is the type operator `##` in parentheses.
                if self.at_varsym("##") && *self.peek_raw(1) == Tok::Special(')') {
                    if self.exts.is_on("UnboxedTuples") {
                        self.bump();
                        self.bump();
                        return Ok(Type::Con(QName::unqual("()"), loc));
                    }
                    if self.exts.is_on("UnboxedSums") {
                        return Err(super::ParseError {
                            line: loc.line,
                            col: loc.col,
                            msg: "Unboxed tuple types require UnboxedTuples".into(),
                        });
                    }
                }
                // UnboxedTuples / UnboxedSums: `(# t1, t2 #)` or `(# a | b #)`.
                if self.at_varsym("#")
                    && *self.peek_raw(1) != Tok::Special(')')
                    && (self.raw().space_after || self.exts.is_on("UnboxedTuples") || self.exts.is_on("UnboxedSums"))
                {
                    self.bump();
                    if self.at_varsym("#") {
                        if !self.exts.is_on("UnboxedTuples") {
                            return Err(super::ParseError {
                                line: loc.line,
                                col: loc.col,
                                msg: "Unboxed tuple types require UnboxedTuples".into(),
                            });
                        }
                        self.bump();
                        self.expect_special(')')?;
                        return Ok(Type::Con(QName::unqual("()"), loc));
                    }
                    if self.at_special(',') {
                        if !self.exts.is_on("UnboxedTuples") {
                            return Err(super::ParseError {
                                line: loc.line,
                                col: loc.col,
                                msg: "Unboxed tuple types require UnboxedTuples".into(),
                            });
                        }
                        let mut n = 1;
                        while self.at_special(',') {
                            self.bump();
                            n += 1;
                        }
                        if !self.at_varsym("#") {
                            return self.unexpected();
                        }
                        self.bump();
                        self.expect_special(')')?;
                        let name = format!("(#{}#)", ",".repeat(n - 1));
                        return Ok(Type::Con(QName::unqual(name), loc));
                    }
                    let mut first = self.sigtype()?;
                    if self.at_res(ROp::DColon) {
                        let kind = self.kind_signature()?;
                        first = Type::Sig(Box::new(first), Box::new(kind));
                    }
                    let mut elems = vec![first];
                    // UnboxedSums: `(# a | b #)` is the sum type constructor applied to its parts.
                    if self.at_res(ROp::Bar) {
                        if !self.exts.is_on("UnboxedSums") {
                            return Err(super::ParseError {
                                line: loc.line,
                                col: loc.col,
                                msg: "Unboxed sum types require UnboxedSums".into(),
                            });
                        }
                        while self.at_res(ROp::Bar) {
                            self.bump();
                            let mut elem = self.sigtype()?;
                            if self.at_res(ROp::DColon) {
                                let kind = self.kind_signature()?;
                                elem = Type::Sig(Box::new(elem), Box::new(kind));
                            }
                            elems.push(elem);
                        }
                        if !self.at_varsym("#") {
                            return self.unexpected();
                        }
                        self.bump();
                        self.expect_special(')')?;
                        let mut t = Type::Con(QName::unqual(format!("(#|{}#)", elems.len())), loc);
                        for e in elems {
                            t = Type::App(Box::new(t), Box::new(e));
                        }
                        return Ok(t);
                    }
                    if !self.exts.is_on("UnboxedTuples") {
                        return Err(super::ParseError {
                            line: loc.line,
                            col: loc.col,
                            msg: "Unboxed tuple types require UnboxedTuples".into(),
                        });
                    }
                    while self.at_special(',') {
                        self.bump();
                        let mut elem = self.sigtype()?;
                        if self.at_res(ROp::DColon) {
                            let kind = self.kind_signature()?;
                            elem = Type::Sig(Box::new(elem), Box::new(kind));
                        }
                        elems.push(elem);
                    }
                    if !self.at_varsym("#") {
                        return self.unexpected();
                    }
                    self.bump();
                    self.expect_special(')')?;
                    return Ok(if elems.len() == 1 {
                        elems.pop().expect("one element")
                    } else {
                        Type::Tuple(elems, loc)
                    });
                }
                // `(:+:)` and `(==)` name a type constructor operator.
                let op_name = match self.tok().clone() {
                    Tok::ConSym(s) | Tok::VarSym(s) if self.real() => Some(QName::unqual(s)),
                    Tok::QConSym(m, s) if self.real() => Some(QName { qual: Some(m), name: s }),
                    Tok::QVarSym(_, s) if self.real() && (s == "~" || s == "~~") => Some(QName::unqual(s)),
                    Tok::QVarSym(m, s) if self.real() => Some(QName { qual: Some(m), name: s }),
                    Tok::Res(ROp::Tilde) if self.real() => Some(QName::unqual("~")),
                    _ => None,
                };
                if let Some(q) = op_name {
                    if *self.peek_raw(1) == Tok::Special(')') {
                        if q.qual.is_none() && q.name == ":" {
                            self.require_data_kinds(loc, "The promoted list constructor ‘(:)’")?;
                        }
                        self.bump();
                        self.bump();
                        return Ok(Type::Con(q, loc));
                    }
                }
                if self.at_special(')') {
                    self.bump();
                    return Ok(Type::Con(QName::unqual("()"), loc));
                }
                if self.at_res(ROp::RArrow) {
                    self.bump();
                    self.expect_special(')')?;
                    return Ok(Type::Con(QName::unqual("->"), loc));
                }
                if self.at_special(',') {
                    let mut n = 1;
                    while self.at_special(',') {
                        self.bump();
                        n += 1;
                    }
                    self.expect_special(')')?;
                    let name = format!("({})", ",".repeat(n - 1));
                    return Ok(Type::Con(QName::unqual(name), loc));
                }
                let mut first = self.sigtype_with_head(declaration_head)?;
                if self.at_res(ROp::DColon) {
                    let kind = self.kind_signature()?;
                    first = Type::Sig(Box::new(first), Box::new(kind));
                }
                let mut elems = vec![first];
                while self.at_special(',') {
                    self.bump();
                    let mut elem = self.sigtype()?;
                    if self.at_res(ROp::DColon) {
                        let kind = self.kind_signature()?;
                        elem = Type::Sig(Box::new(elem), Box::new(kind));
                    }
                    elems.push(elem);
                }
                self.expect_special(')')?;
                if elems.len() == 1 {
                    let mut ty = elems.pop().expect("one element");
                    if let Type::Forall { parenthesized, .. } = &mut ty {
                        *parenthesized = true;
                    }
                    Ok(ty)
                } else {
                    Ok(Type::Tuple(elems, loc))
                }
            }
            Tok::Special('[') => {
                self.bump();
                if self.at_special(']') {
                    self.bump();
                    return Ok(Type::Con(QName::unqual("[]"), loc));
                }
                let t = self.kinded_sigtype()?;
                if self.at_special(',') {
                    // DataKinds: a promoted list literal `[t1, t2, ...]` is `t1 ': t2 ': ... '[]`.
                    self.require_data_kinds(loc, "A promoted list")?;
                    let mut elems = vec![t];
                    while self.at_special(',') {
                        self.bump();
                        elems.push(self.kinded_sigtype()?);
                    }
                    self.expect_special(']')?;
                    let flag = crate::diagnostic::Warning::UntickedPromotedConstructors;
                    if self.exts.warnings.level(flag).is_some() {
                        self.exts.syntax_warnings.push((loc, "Unticked promoted list\nAdd a leading tick to the list.".into(), flag));
                    }
                    return Ok(promoted_list(elems, loc));
                }
                self.expect_special(']')?;
                Ok(Type::List(Box::new(t), loc))
            }
            _ => self.unexpected(),
        }
    }

    /// A type variable binder: `a` or `(a :: k)`.
    fn tyvar_binder(&mut self) -> PResult<(TyVarBind, Loc)> {
        // Inferred binders `{a}` and `{a :: k}` are skipped by visible type applications.
        let closing = if self.at_special('{') {
            self.bump();
            Some('}')
        } else if self.at_special('(') {
            self.bump();
            Some(')')
        } else {
            None
        };
        let loc = self.loc();
        let name = match self.tok().clone() {
            Tok::VarId(name) if self.real() => name,
            Tok::Kw(Kw::Underscore) if self.real() => {
                return self.err("A ‘forall’ binder must name a type variable\nReplace ‘_’ with a fresh type variable.");
            }
            _ => return self.unexpected(),
        };
        self.bump();
        let kind = if closing == Some(')') || (closing == Some('}') && self.at_res(ROp::DColon)) {
            Some(self.kind_signature()?)
        } else {
            None
        };
        if let Some(closing) = closing {
            self.expect_special(closing)?;
        }
        Ok((TyVarBind { name, kind, inferred: closing == Some('}') }, loc))
    }

    /// Parses `[context =>]` if present; otherwise rewinds and returns nothing.
    pub(super) fn try_context(&mut self) -> PResult<Vec<Type>> {
        let saved_pos = self.pos_state();
        match self.btype() {
            Ok(t) if self.at_res(ROp::DArrow) => {
                self.bump();
                self.context_items(t)
            }
            _ => {
                self.restore_pos_state(saved_pos);
                Ok(Vec::new())
            }
        }
    }

    /// Splits a context `(C a, D b)` or `C a` into its constraints, rejecting
    /// quantified/implication constraints when `QuantifiedConstraints` is disabled.
    fn context_items(&self, t: Type) -> PResult<Vec<Type>> {
        let items = match t {
            Type::Tuple(ts, _) => ts,
            Type::Con(q, _) if q.name == "()" => Vec::new(),
            other => vec![other],
        };
        if !self.exts.is_on("QuantifiedConstraints") {
            for item in &items {
                self.check_quantified_constraint(item)?;
            }
        }
        Ok(items)
    }

    fn check_quantified_constraint(&self, t: &Type) -> PResult<()> {
        match t {
            Type::Forall { .. } => {
                let loc = t.loc();
                Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: "Illegal polymorphic constraint; enable QuantifiedConstraints".into(),
                })
            }
            Type::Qual(..) => {
                let loc = t.loc();
                Err(super::ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: "Illegal qualified constraint; enable QuantifiedConstraints".into(),
                })
            }
            Type::Tuple(ts, _) => {
                for item in ts {
                    self.check_quantified_constraint(item)?;
                }
                Ok(())
            }
            Type::Sig(inner, _) => self.check_quantified_constraint(inner),
            _ => Ok(()),
        }
    }
}

fn kind_collection(ty: &Type) -> Option<(&'static str, Loc)> {
    match ty {
        Type::List(_, loc) => Some(("A list in a kind", *loc)),
        Type::Tuple(_, loc) => Some(("A tuple in a kind", *loc)),
        Type::Con(name, loc) if name.qual.is_none() && name.name == "()" => Some(("A tuple in a kind", *loc)),
        Type::App(f, a) | Type::Fun(f, a) | Type::Sig(f, a) =>
            kind_collection(f).or_else(|| kind_collection(a)),
        Type::MultFun(m, f, a) =>
            kind_collection(m).or_else(|| kind_collection(f)).or_else(|| kind_collection(a)),
        Type::Forall { body, .. } | Type::Qual(_, body) => kind_collection(body),
        Type::OpChain(items, _) => items.iter().find_map(|item| match item {
            TypeOpItem::Operand(ty) => kind_collection(ty),
            TypeOpItem::Op(..) => None,
        }),
        _ => None,
    }
}

/// A promoted list `t1 ': t2 ': ... '[]` built from its elements.
fn promoted_list(elems: Vec<Type>, loc: Loc) -> Type {
    let mut acc = Type::Con(QName::unqual("'[]"), loc);
    for e in elems.into_iter().rev() {
        acc = Type::App(
            Box::new(Type::App(Box::new(Type::Con(QName::unqual("':"), loc)), Box::new(e))),
            Box::new(acc),
        );
    }
    acc
}

/// A promoted tuple `'(,) t1 t2 ...` built from its elements.
fn promoted_tuple(elems: Vec<Type>, loc: Loc) -> Type {
    let name = if elems.is_empty() {
        "'()".to_string()
    } else {
        format!("'({})", ",".repeat(elems.len() - 1))
    };
    let head = Type::Con(QName::unqual(name), loc);
    elems.into_iter().fold(head, |acc, e| Type::App(Box::new(acc), Box::new(e)))
}
