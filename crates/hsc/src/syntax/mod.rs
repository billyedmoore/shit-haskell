//! Front end: lexing, layout, parsing and the surface syntax tree.

pub mod ast;
pub mod cpp;
pub mod extensions;
pub mod lexer;
pub mod parser;
pub mod token;

use crate::diagnostic::{self, Warning};
use ast::Loc;
use extensions::Extensions;

#[derive(Debug, Clone)]
pub enum SyntaxError {
    At { loc: Loc, message: String },
    DeprecatedFlags {
        flags: Vec<(Loc, String)>,
        parse_error: Option<Box<SyntaxError>>,
    },
}

impl SyntaxError {
    fn at(line: u32, col: u32, message: String) -> Self {
        Self::At { loc: Loc { line, col }, message }
    }

    pub fn render(&self, path: &std::path::Path, source: &str) -> String {
        match self {
            Self::At { loc, message } => diagnostic::error(path, Some(source), *loc, message),
            Self::DeprecatedFlags { flags, parse_error } => {
                let mut diagnostics: Vec<_> = flags.iter().map(|(loc, message)| {
                    diagnostic::warning(path, Some(source), *loc, message, Warning::DeprecatedFlags, parse_error.is_none())
                }).collect();
                if let Some(error) = parse_error {
                    diagnostics.push(error.render(path, source));
                }
                diagnostics.join("\n\n")
            }
        }
    }
}

/// Parses one module. `flags` are compiler flags such as `-XLambdaCase`; pragmas
/// in the source are applied on top of them.
pub fn parse_module_source(src: &str, flags: &[String]) -> Result<(ast::Module, Extensions), SyntaxError> {
    let header_pragmas = lexer::lex_header_pragmas(src).map_err(|e| SyntaxError::at(e.line, e.col, e.msg))?;
    let mut exts = Extensions::ghc2021();
    for flag in flags {
        exts.warnings.apply(flag);
        if let Some(x) = flag.strip_prefix("-X") {
            exts.apply(x).map_err(|msg| SyntaxError::at(0, 0, msg))?;
        }
    }
    // Only the file header's pragmas (before the first token) name extensions, as in GHC: one later
    // in the file is ignored (base16's stray `{-# LANGUAGE lenientLoop #-}`).
    for p in &header_pragmas {
        let at = |loc: Loc, msg| SyntaxError::at(loc.line, loc.col, msg);
        match p.name.as_str() {
            "LANGUAGE" => {
                let mut loc = p.body_loc;
                for part in p.body.split(',') {
                    let item = part.trim();
                    let start = loc.after(&part[..part.len() - part.trim_start().len()]);
                    if item.is_empty() {
                        return Err(at(start, "Expected an extension name in the LANGUAGE pragma".into()));
                    }
                    exts.apply_source_flag(item, start).map_err(|msg| at(start, msg))?;
                    loc = loc.after(part).after(",");
                }
            }
            "OPTIONS_GHC" => {
                let mut loc = p.body_loc;
                for part in p.body.split_inclusive(char::is_whitespace) {
                    let flag = part.trim_end();
                    exts.warnings.apply(flag);
                    if let Some(ext) = flag.strip_prefix("-X") {
                        let start = loc.after("-X");
                        exts.apply_source_flag(ext, start).map_err(|msg| at(start, msg))?;
                    }
                    loc = loc.after(part);
                }
            }
            _ => {}
        }
    }
    let mut safe_warnings: Vec<(Loc, String, Warning)> = exts
        .disable_unsafe_for_safe()
        .into_iter()
        .map(|(loc, msg)| (loc, msg, Warning::SafeHaskell))
        .collect();
    match exts.warnings.level(Warning::DeprecatedFlags) {
        Some(true) if !exts.deprecated_flags.is_empty() => {
            return Err(SyntaxError::DeprecatedFlags { flags: exts.deprecated_flags, parse_error: None });
        }
        None => exts.deprecated_flags.clear(),
        _ => {}
    }
    let at = |line, col, msg| {
        let error = SyntaxError::at(line, col, msg);
        if exts.deprecated_flags.is_empty() {
            error
        } else {
            SyntaxError::DeprecatedFlags {
                flags: exts.deprecated_flags.clone(),
                parse_error: Some(Box::new(error)),
            }
        }
    };
    let th_quotes = exts.is_on("TemplateHaskell") || exts.is_on("TemplateHaskellQuotes");
    let lexed = lexer::lex_for_module(src, &exts).map_err(|e| at(e.line, e.col, e.msg))?;
    exts.tabs = lexed.tabs;
    if !exts.is_on("NumericUnderscores") {
        if let Some(loc) = lexed.numeric_separator {
            return Err(at(loc.line, loc.col, "Underscore separators in numeric literals require NumericUnderscores".into()));
        }
    }
    let rule_pragmas: Vec<lexer::Pragma> = lexed.pragmas.iter().filter(|p| p.name == "RULES").cloned().collect();
    // Top-level INLINE and NOINLINE pragmas go into `module.inlines`; indented ones inside
    // an instance body are attached to that `InstDecl` below.
    let inline_pragmas: Vec<lexer::Pragma> =
        lexed.pragmas.iter().filter(|p| (p.name == "INLINE" || p.name == "NOINLINE") && p.col == 1).cloned().collect();
    let inst_inline_pragmas: Vec<lexer::Pragma> =
        lexed.pragmas.iter().filter(|p| (p.name == "INLINE" || p.name == "NOINLINE") && p.col > 1).cloned().collect();
    let complete_pragmas: Vec<lexer::Pragma> =
        lexed.pragmas.iter().filter(|p| p.name == "COMPLETE").cloned().collect();
    let deprecated_pragmas: Vec<lexer::Pragma> =
        lexed.pragmas.iter().filter(|p| p.name == "DEPRECATED").cloned().collect();
    exts.unknown_pragmas = lexed.unknown_pragmas;
    let mut tokens = lexed.tokens;
    if exts.is_on("QuasiQuotes") {
        tokens = expand_quasiquotes(tokens);
    }
    if th_quotes {
        tokens = quote_brackets(tokens);
    }
    let (mut module, syntax_warnings) = parser::parse_module_with_warnings(tokens, exts.clone())
        .map_err(|e| at(e.line, e.col, e.msg))?;
    exts.syntax_warnings = syntax_warnings;
    // Rewrite rules: each pragma's body is lexed on its own, at the pragma's lines.
    module.has_rules = !rule_pragmas.is_empty();
    for p in rule_pragmas {
        let parsed_rules = match lexer::lex_for_module(&p.body, &exts) {
            Ok(lexed) => {
                let tokens: Vec<token::Token> = lexed
                    .tokens
                    .into_iter()
                    .map(|mut t| {
                        t.line += p.line - 1;
                        t.end_line += p.line - 1;
                        t
                    })
                    .collect();
                parser::parse_rules(tokens, &exts)
            }
            Err(_) => Vec::new(),
        };
        if exts.safe_mode == extensions::SafeMode::Safe {
            if parsed_rules.is_empty() {
                safe_warnings.push((
                    Loc { line: p.line, col: p.col },
                    "Rule ignored\nDefining user rules is disabled under Safe Haskell".into(),
                    Warning::SafeHaskell,
                ));
            } else {
                for r in parsed_rules {
                    safe_warnings.push((
                        r.loc,
                        format!("Rule \"{}\" ignored\nDefining user rules is disabled under Safe Haskell", r.name),
                        Warning::SafeHaskell,
                    ));
                }
            }
        } else {
            module.rules.extend(parsed_rules);
        }
    }
    exts.syntax_warnings.extend(safe_warnings);
    let parse_inline_pragma = |p: &lexer::Pragma| -> Option<ast::InlinePragma> {
        let lexed = lexer::lex_for_module(&p.body, &exts).ok()?;
        let tokens: Vec<token::Token> = lexed.tokens.into_iter().map(|mut t| {
            if t.line == 1 {
                t.col += p.body_loc.col - 1;
            }
            if t.end_line == 1 {
                t.end_col += p.body_loc.col - 1;
            }
            t.line += p.body_loc.line - 1;
            t.end_line += p.body_loc.line - 1;
            t
        }).collect();
        parser::parse_inline(&tokens, p.name == "INLINE")
    };
    for p in inline_pragmas {
        module.inlines.extend(parse_inline_pragma(&p));
    }
    for p in inst_inline_pragmas {
        let owner = module
            .decls
            .iter()
            .enumerate()
            .filter_map(|(i, d)| {
                if matches!(d, ast::Decl::Data(dd) if dd.name.starts_with("R:")) {
                    return None;
                }
                let line = d.loc().line;
                (line > 0 && line <= p.line).then_some((line, i))
            })
            .max_by_key(|&(line, i)| (line, i))
            .map(|(_, i)| i);
        if let Some(i) = owner {
            match &mut module.decls[i] {
                ast::Decl::Instance(inst) => inst.inlines.extend(parse_inline_pragma(&p)),
                ast::Decl::Class(cd) => cd.inlines.extend(parse_inline_pragma(&p)),
                _ => {}
            }
        }
    }
    for p in complete_pragmas {
        let line_off = p.body_loc.line.saturating_sub(1);
        let col_off = p.body_loc.col.saturating_sub(1);
        let lexed = lexer::lex_for_module(&p.body, &exts).map_err(|e| {
            let line = e.line + line_off;
            let col = if e.line == 1 { e.col + col_off } else { e.col };
            at(line, col, e.msg)
        })?;
        let tokens: Vec<token::Token> = lexed.tokens.into_iter().map(|mut t| {
            if t.line == 1 {
                t.col += col_off;
            }
            if t.end_line == 1 {
                t.end_col += col_off;
            }
            t.line += line_off;
            t.end_line += line_off;
            t
        }).collect();
        let decl = parser::parse_complete(&tokens, Loc { line: p.line, col: p.col })
            .map_err(|e| at(e.line, e.col, e.msg))?;
        module.decls.push(decl);
    }
    for p in deprecated_pragmas {
        if let Some((names, msg)) = parse_deprecation(&p.body, &exts) {
            module.deprecations.push((names, msg, Loc { line: p.line, col: p.col }));
        }
    }
    Ok((module, exts))
}

/// Parses a top-level `{-# DEPRECATED [in "cat"] [data|type] name, ... "msg" | ["msg", ...] #-}`
/// pragma body. Returns `None` for module-header / export-item deprecations that have no names.
fn parse_deprecation(body: &str, exts: &Extensions) -> Option<(Vec<(Option<bool>, String)>, String)> {
    use token::{Kw, Tok};
    let lexed = lexer::lex_for_module(body, exts).ok()?;
    let toks: Vec<&Tok> = lexed.tokens.iter().map(|t| &t.tok).filter(|t| !matches!(t, Tok::Eof)).collect();
    let mut i = 0;
    // Optional category: `in "x-cat"`
    if matches!(toks.get(i), Some(Tok::Kw(Kw::In))) && matches!(toks.get(i + 1), Some(Tok::Str(_))) {
        i += 2;
    }
    // Module-level or export-item deprecations start directly with the message string or list.
    if matches!(toks.get(i), None | Some(Tok::Str(_)) | Some(Tok::Special('['))) {
        return None;
    }
    let mut names = Vec::new();
    while i < toks.len() && !matches!(toks[i], Tok::Str(_) | Tok::Special('[')) {
        let ns = match toks[i] {
            Tok::Kw(Kw::Data) => {
                i += 1;
                Some(true)
            }
            Tok::Kw(Kw::Type) => {
                i += 1;
                Some(false)
            }
            _ => None,
        };
        let name = match toks.get(i) {
            Some(Tok::VarId(s) | Tok::ConId(s) | Tok::VarSym(s) | Tok::ConSym(s)) => {
                i += 1;
                s.clone()
            }
            Some(Tok::Special('(')) => {
                i += 1;
                let s = match toks.get(i) {
                    Some(Tok::VarSym(s) | Tok::ConSym(s) | Tok::VarId(s) | Tok::ConId(s)) => {
                        i += 1;
                        s.clone()
                    }
                    _ => return None,
                };
                if !matches!(toks.get(i), Some(Tok::Special(')'))) {
                    return None;
                }
                i += 1;
                s
            }
            _ => return None,
        };
        names.push((ns, name));
        if matches!(toks.get(i), Some(Tok::Special(','))) {
            i += 1;
        }
    }
    if names.is_empty() {
        return None;
    }
    let msg = match toks.get(i) {
        Some(Tok::Str(s)) => s.clone(),
        Some(Tok::Special('[')) => {
            i += 1;
            let mut parts = Vec::new();
            while let Some(tok) = toks.get(i) {
                match tok {
                    Tok::Str(s) => {
                        parts.push(s.as_str());
                        i += 1;
                    }
                    Tok::Special(',') => i += 1,
                    Tok::Special(']') => break,
                    _ => return None,
                }
            }
            parts.join("\n")
        }
        _ => return None,
    };
    Some((names, msg))
}

/// With Template Haskell quotes on, `[|`, `[e|`, `[d|`, `[t|`, `[p|`, `[||` and `|]`, `||]`
/// (written without spaces) are brackets: the lexer saw `[`, a name and `|`, or `|` and `]`.
fn quote_brackets(toks: Vec<token::Token>) -> Vec<token::Token> {
    use token::{ROp, Tok};
    let adjacent = |a: &token::Token, b: &token::Token| a.end_line == b.line && b.col == a.end_col + 1;
    let mut out: Vec<token::Token> = Vec::with_capacity(toks.len());
    let mut i = 0;
    let sym_tok = |s: &str| -> Tok {
        match s {
            ".." => Tok::Res(ROp::DotDot),
            "::" => Tok::Res(ROp::DColon),
            "=" => Tok::Res(ROp::Eq),
            "\\" => Tok::Res(ROp::Backslash),
            "|" => Tok::Res(ROp::Bar),
            "<-" => Tok::Res(ROp::LArrow),
            "->" => Tok::Res(ROp::RArrow),
            "@" => Tok::Res(ROp::At),
            "~" => Tok::Res(ROp::Tilde),
            "=>" => Tok::Res(ROp::DArrow),
            _ if s.starts_with(':') => Tok::ConSym(s.to_string()),
            _ => Tok::VarSym(s.to_string()),
        }
    };
    let split_bar = |bar: &token::Token, allow_typed: bool| -> Option<(bool, u32, Option<token::Token>)> {
        match &bar.tok {
            Tok::Res(ROp::Bar) => Some((false, 1, None)),
            Tok::VarSym(s) if allow_typed && s.starts_with("||") => {
                let rest = &s[2..];
                let tail = (!rest.is_empty()).then(|| {
                    let mut r = bar.clone();
                    r.tok = sym_tok(rest);
                    r.col += 2;
                    r.space_before = false;
                    r
                });
                Some((true, 2, tail))
            }
            Tok::VarSym(s) if s.starts_with('|') => {
                let rest = &s[1..];
                let tail = (!rest.is_empty()).then(|| {
                    let mut r = bar.clone();
                    r.tok = sym_tok(rest);
                    r.col += 1;
                    r.space_before = false;
                    r
                });
                Some((false, 1, tail))
            }
            _ => None,
        }
    };
    while i < toks.len() {
        let t = &toks[i];
        let next = toks.get(i + 1);
        let next2 = toks.get(i + 2);
        if t.tok == Tok::Special('[') {
            if let Some(n) = next.filter(|n| adjacent(t, n)) {
                let open = match &n.tok {
                    Tok::VarId(k) if ["e", "d", "t", "p"].contains(&k.as_str()) => {
                        next2.filter(|m| adjacent(n, m)).and_then(|m| {
                            let (typed, bar_len, tail) = split_bar(m, k == "e")?;
                            let kind = if typed { 'T' } else { k.chars().next().unwrap_or('e') };
                            Some((kind, 3usize, m.end_line, m.col + bar_len - 1, tail))
                        })
                    }
                    _ => split_bar(n, true).map(|(typed, bar_len, tail)| {
                        let kind = if typed { 'T' } else { 'e' };
                        (kind, 2usize, n.end_line, n.col + bar_len - 1, tail)
                    }),
                };
                if let Some((kind, len, end_line, end_col, tail)) = open {
                    let mut tok = t.clone();
                    tok.tok = Tok::QuoteOpen(kind);
                    tok.end_line = end_line;
                    tok.end_col = end_col;
                    tok.space_after = if tail.is_some() { false } else { toks[i + len - 1].space_after };
                    out.push(tok);
                    if let Some(r) = tail {
                        out.push(r);
                    }
                    i += len;
                    continue;
                }
            }
        }
        let close = match &t.tok {
            Tok::Res(ROp::Bar) => Some(false),
            Tok::VarSym(s) if s == "||" => Some(true),
            _ => None,
        };
        if let (Some(typed), Some(n)) = (close, next) {
            if n.tok == Tok::Special(']') && adjacent(t, n) {
                let mut tok = t.clone();
                tok.tok = Tok::QuoteClose(typed);
                tok.end_col = n.end_col;
                out.push(tok);
                i += 2;
                continue;
            }
        }
        out.push(t.clone());
        i += 1;
    }
    out
}

/// Expands each `Tok::QuasiQuote(quoter, body)` into `(hsc'quasiquote quoter "body")` tokens.
/// Only the opening `(` inherits `first_on_line`; the inner tokens and closing `)` all have
/// `first_on_line = false`, so a multiline quasi-quote whose `|]` sits at a low column never
/// falsely closes an enclosing layout block, and tokens following `|]` on the same line remain
/// on that continuation line.
fn expand_quasiquotes(tokens: Vec<token::Token>) -> Vec<token::Token> {
    use token::{Tok, Token};
    let mut out = Vec::with_capacity(tokens.len());
    for t in tokens {
        match t.tok {
            Tok::QuasiQuote(quoter, body) => {
                let quoter_tok = match quoter.rsplit_once('.') {
                    Some((m, v)) => Tok::QVarId(m.to_string(), v.to_string()),
                    None => Tok::VarId(quoter),
                };
                out.push(Token {
                    tok: Tok::Special('('),
                    line: t.line,
                    col: t.col,
                    end_line: t.line,
                    end_col: t.col,
                    first_on_line: t.first_on_line,
                    space_before: t.space_before,
                    space_after: false,
                });
                out.push(Token {
                    tok: Tok::VarId(crate::th::QUASI_QUOTE.to_string()),
                    line: t.line,
                    col: t.col,
                    end_line: t.line,
                    end_col: t.col,
                    first_on_line: false,
                    space_before: true,
                    space_after: true,
                });
                out.push(Token {
                    tok: quoter_tok,
                    line: t.line,
                    col: t.col,
                    end_line: t.line,
                    end_col: t.col,
                    first_on_line: false,
                    space_before: true,
                    space_after: true,
                });
                out.push(Token {
                    tok: Tok::Str(body),
                    line: t.line,
                    col: t.col,
                    end_line: t.end_line,
                    end_col: t.end_col,
                    first_on_line: false,
                    space_before: true,
                    space_after: false,
                });
                out.push(Token {
                    tok: Tok::Special(')'),
                    line: t.end_line,
                    col: t.end_col,
                    end_line: t.end_line,
                    end_col: t.end_col,
                    first_on_line: false,
                    space_before: false,
                    space_after: t.space_after,
                });
            }
            _ => out.push(t),
        }
    }
    out
}

#[cfg(test)]
mod rule_tests {
    use super::ast::Activation;

    #[test]
    fn base_style_rules_parse_with_activations_and_binder_signatures() {
        let src = r#"module M where
{-# RULES
"fold/build"    forall k z (g::forall b. (a->b->b) -> b -> b) .
                foldr k z (build g) = g k z
"map"       [~1] forall f xs.   map f xs                = build (\c n -> foldr (mapFB c f) n xs)
"mapList"   [1]  forall f.      foldr (mapFB (:) f) []  = map f
"foldr/id"                        foldr (:) [] = \x  -> x
  #-}
{-# RULES "a" forall x. f x = x ; "b" [~] g = h #-}
f x = x
"#;
        let (m, _) = super::parse_module_source(src, &[]).expect("parses");
        let names: Vec<&str> = m.rules.iter().map(|r| r.name.as_str()).collect();
        assert_eq!(names, ["fold/build", "map", "mapList", "foldr/id", "a", "b"]);
        let acts: Vec<Activation> = m.rules.iter().map(|r| r.activation).collect();
        assert_eq!(
            acts,
            [Activation::Always, Activation::Before(1), Activation::From(1), Activation::Always, Activation::Always, Activation::Never]
        );
        let fb = &m.rules[0];
        assert_eq!(fb.binders.iter().map(|(b, _)| b.as_str()).collect::<Vec<_>>(), ["k", "z", "g"]);
        assert!(fb.binders[2].1.is_some(), "g's rank-2 signature is kept");
        assert!(m.rules[3].binders.is_empty());
        assert_eq!(fb.loc.line, 3);
    }

    #[test]
    fn instance_inline_pragmas_attach_to_instance() {
        let src = r#"module M where
class C a where
  foo :: a -> a
  (>>=) :: a -> a -> a

{-# INLINE topFn #-}
topFn x = x
  where
    {-# INLINE localHelper #-}
    localHelper y = y

instance C Int where
  {-# INLINE foo #-}
  foo x = x
  {-# NOINLINE [1] (>>=) #-}
  x >>= _ = x
"#;
        let (m, _) = super::parse_module_source(src, &[]).expect("parses");
        assert_eq!(m.inlines.len(), 1);
        assert_eq!(m.inlines[0].name.name, "topFn");
        let inst = m.decls.iter().find_map(|d| match d {
            super::ast::Decl::Instance(id) => Some(id),
            _ => None,
        }).expect("instance decl");
        assert_eq!(inst.inlines.len(), 2);
        assert_eq!(inst.inlines[0].name.name, "foo");
        assert!(inst.inlines[0].inline);
        assert_eq!(inst.inlines[0].activation, Activation::Always);
        assert_eq!(inst.inlines[1].name.name, ">>=");
        assert!(!inst.inlines[1].inline);
        assert_eq!(inst.inlines[1].activation, Activation::From(1));
    }

    #[test]
    fn class_default_inline_pragmas_attach_to_class() {
        let src = r#"module M where
class MArr a where
  newArr :: a -> a
  {-# INLINE newArr #-}
  newArr x = x
  {-# NOINLINE [1] helper #-}
  helper :: a -> a
  helper x = x
"#;
        let (m, _) = super::parse_module_source(src, &[]).expect("parses");
        assert!(m.inlines.is_empty());
        let cls = m.decls.iter().find_map(|d| match d {
            super::ast::Decl::Class(cd) => Some(cd),
            _ => None,
        }).expect("class decl");
        assert_eq!(cls.inlines.len(), 2);
        assert_eq!(cls.inlines[0].name.name, "newArr");
        assert!(cls.inlines[0].inline);
        assert_eq!(cls.inlines[0].activation, Activation::Always);
        assert_eq!(cls.inlines[1].name.name, "helper");
        assert!(!cls.inlines[1].inline);
        assert_eq!(cls.inlines[1].activation, Activation::From(1));
    }
}

#[cfg(test)]
mod parser_gate_regression_tests {
    use super::ast::{Decl, Expr, OpItem};
    use super::parse_module_source;

    fn parse_ok(src: &str) -> super::ast::Module {
        match parse_module_source(src, &[]) {
            Ok((m, _)) => m,
            Err(e) => panic!("expected parse success, got error: {e:?}\nsource:\n{src}"),
        }
    }

    fn parse_err(src: &str) -> String {
        match parse_module_source(src, &[]) {
            Ok(_) => panic!("expected parse error, but succeeded!\nsource:\n{src}"),
            Err(super::SyntaxError::At { message, .. }) => message,
            Err(e) => format!("{e:?}"),
        }
    }

    fn first_rhs(src: &str) -> Expr {
        let m = parse_ok(src);
        for d in m.decls {
            match d {
                Decl::Fun { clauses, .. } => {
                    if let Some(clause) = clauses.into_iter().next() {
                        if let super::ast::Body::Plain(e) = clause.rhs.body {
                            return e;
                        }
                    }
                }
                Decl::PatBind { rhs, .. } => {
                    if let super::ast::Body::Plain(e) = rhs.body {
                        return e;
                    }
                }
                _ => {}
            }
        }
        panic!("no unguarded RHS found in module:\n{src}");
    }

    #[test]
    fn lazy_field_annotation_requires_strict_data() {
        let err = parse_err("module M where\ndata FADT = FTA ~Int\n");
        assert!(err.contains("StrictData"), "got: {err}");

        let err = parse_err("module M where\ndata FRec = FRec { rfA :: ~Int }\n");
        assert!(err.contains("StrictData"), "got: {err}");

        let err = parse_err("{-# LANGUAGE GADTs #-}\nmodule M where\ndata G where G1 :: ~Int -> G\n");
        assert!(err.contains("StrictData"), "got: {err}");

        let err = parse_err("{-# LANGUAGE GADTs #-}\nmodule M where\ndata G where G2 :: { gf :: ~Int } -> G\n");
        assert!(err.contains("StrictData"), "got: {err}");

        let err = parse_err("{-# LANGUAGE Strict, NoStrictData #-}\nmodule M where\ndata T = C ~Int\n");
        assert!(err.contains("StrictData"), "got: {err}");

        parse_ok("{-# LANGUAGE StrictData #-}\nmodule M where\ndata FADT = FTA ~Int\ndata FRec = FRec { rfA :: ~Int }\n");
        parse_ok("{-# LANGUAGE Strict #-}\nmodule M where\ndata FADT = FTA ~Int\ndata FRec = FRec { rfA :: ~Int }\n");
        parse_ok("{-# LANGUAGE StrictData, GADTs #-}\nmodule M where\ndata G where\n  G1 :: ~Int -> G\n  G2 :: { gf :: ~Int } -> G\n");
    }

    #[test]
    fn unboxed_tuples_and_sums_are_gated_separately() {
        // UnboxedSums alone allows sum types and `(# (# #) | #)` patterns (as in GHC.Internal.Natural),
        // while rejecting unboxed tuple types.
        parse_ok("{-# LANGUAGE UnboxedSums #-}\nmodule M where\nf :: Int -> (# Int | Bool #)\nf x = (# x | #)\ng (# a | #) = a\nh (# (# #) | #) = 0\nh (# | n #) = n\n");

        for src in [
            "{-# LANGUAGE UnboxedSums #-}\nmodule M where\nf :: Int -> (# Int, Int, Int #)\nf = undefined\n",
            "{-# LANGUAGE UnboxedSums #-}\nmodule M where\nf :: Int -> (# Int #)\nf = undefined\n",
            "{-# LANGUAGE UnboxedSums #-}\nmodule M where\nf :: Int -> (# #)\nf = undefined\n",
            "{-# LANGUAGE UnboxedSums #-}\nmodule M where\nf :: (##)\nf = undefined\n",
        ] {
            let err = parse_err(src);
            assert!(err.contains("UnboxedTuples"), "expected UnboxedTuples error, got: {err}\nfor:\n{src}");
        }

        // UnboxedTuples implies UnboxedSums (GHC 9.12.2).
        parse_ok("{-# LANGUAGE UnboxedTuples #-}\nmodule M where\nf :: Int -> (# Int, Int #)\nf x = (# x, x #)\ng :: Int -> (# Int | Bool #)\ng x = (# x | #)\n");

        // UnboxedTuples + NoUnboxedSums allows tuple types, rejects sum types.
        parse_ok("{-# LANGUAGE UnboxedTuples, NoUnboxedSums #-}\nmodule M where\nf :: Int -> (# Int, Int #)\nf x = (# x, x #)\n");
        let err = parse_err("{-# LANGUAGE UnboxedTuples, NoUnboxedSums #-}\nmodule M where\nf :: Int -> (# Int | Bool #)\nf = undefined\n");
        assert!(err.contains("UnboxedSums"), "expected UnboxedSums error, got: {err}");

        // Without either extension, operator `(#)` and `(##)` and right section `(# 1)` still parse.
        parse_ok("module M where\n(#) a b = a\n(##) a b = b\nf = (# 1)\ng = (#)\nh = (##)\n");
    }

    #[test]
    fn quantified_constraints_require_extension() {
        for src in [
            "{-# LANGUAGE RankNTypes, PolyKinds, FlexibleContexts #-}\nmodule M where\nshowWrap :: (forall x. Show x => Show (f x), Show a) => f a -> String\nshowWrap = undefined\n",
            "module M where\nf :: (forall a. Show a) => Int\nf = 0\n",
            "module M where\nf :: (Show a => Eq a) => a -> Bool\nf = undefined\n",
            "module M where\nclass (forall a. Eq a => Eq (f a)) => Eq1 f\n",
            "module M where\ninstance (forall a. Show a => Show (f a)) => Show (Maybe (f Int))\n",
        ] {
            let err = parse_err(src);
            assert!(err.contains("QuantifiedConstraints"), "expected QuantifiedConstraints error, got: {err}\nfor:\n{src}");
        }

        // Enabled with QuantifiedConstraints.
        parse_ok("{-# LANGUAGE QuantifiedConstraints #-}\nmodule M where\nshowWrap :: (forall x. Show x => Show (f x), Show a) => f a -> String\nshowWrap = undefined\nclass (forall a. Eq a => Eq (f a)) => Eq1 f\n");
        // Curried contexts and RankNTypes function arguments do not require QuantifiedConstraints.
        parse_ok("{-# LANGUAGE RankNTypes #-}\nmodule M where\nf :: forall x. Show x => Eq x => x -> String\nf = undefined\ng :: (forall a. a -> a) -> Int\ng _ = 0\n");
    }

    #[test]
    fn lexical_negation_right_section_and_tight_prefix_minus() {
        // With LexicalNegation (+ optional NegativeLiterals): `(- 5)` is a right section.
        for exts in ["LexicalNegation", "LexicalNegation, NegativeLiterals"] {
            let rhs = first_rhs(&format!("{{-# LANGUAGE {exts} #-}}\nmodule M where\nx = (- 5)\n"));
            assert!(
                matches!(rhs, Expr::RightSection(ref q, _, _) if q.name == "-" && q.qual.is_none()),
                "expected RightSection(-) for ({exts}), got: {rhs:?}"
            );

            let rhs = first_rhs(&format!("{{-# LANGUAGE {exts} #-}}\nmodule M where\nx = ( - 5 )\n"));
            assert!(matches!(rhs, Expr::RightSection(ref q, _, _) if q.name == "-"), "got: {rhs:?}");
        }

        // With LexicalNegation: `(-5)` and `( -5 )` are negated atoms, NOT right sections.
        for expr_src in ["(-5)", "( -5 )", "(-x)"] {
            let rhs = first_rhs(&format!("{{-# LANGUAGE LexicalNegation #-}}\nmodule M where\nf x = {expr_src}\n"));
            assert!(
                matches!(rhs, Expr::OpChain(ref items, _) if matches!(items.as_slice(), [OpItem::Neg(_), OpItem::Operand(_)])),
                "expected negated atom for `{expr_src}`, got: {rhs:?}"
            );
        }

        // With LexicalNegation: `id -5`, `id -x`, `id -(1 + 2)` parse as application to negated atom.
        for expr_src in ["id -5", "id -x", "id -(1 + 2)", "1 -2"] {
            let rhs = first_rhs(&format!("{{-# LANGUAGE LexicalNegation #-}}\nmodule M where\nf x = {expr_src}\n"));
            assert!(
                matches!(rhs, Expr::App(_, ref arg) if matches!(arg.as_ref(), Expr::OpChain(items, _) if matches!(items.as_slice(), [OpItem::Neg(_), OpItem::Operand(_)]))),
                "expected App(_, Neg(_)) for `{expr_src}`, got: {rhs:?}"
            );
        }

        // Binary subtraction forms still parse as binary `-`.
        for expr_src in ["1 - 2", "1-2", "1- 2"] {
            let rhs = first_rhs(&format!("{{-# LANGUAGE LexicalNegation #-}}\nmodule M where\nx = {expr_src}\n"));
            assert!(
                matches!(rhs, Expr::OpChain(ref items, _) if matches!(items.as_slice(), [OpItem::Operand(_), OpItem::Op(op, _), OpItem::Operand(_)] if op.name == "-")),
                "expected binary `-` for `{expr_src}`, got: {rhs:?}"
            );
        }

        // Under LexicalNegation, standalone `- 5` and `[- 5]` and pattern `(- 5)` are parse errors.
        for bad in [
            "{-# LANGUAGE LexicalNegation #-}\nmodule M where\nx = - 5\n",
            "{-# LANGUAGE LexicalNegation #-}\nmodule M where\nx = [- 5]\n",
            "{-# LANGUAGE LexicalNegation #-}\nmodule M where\nf (- 5) = 1\n",
            "{-# LANGUAGE LexicalNegation #-}\nmodule M where\nf -x = 1\n",
        ] {
            parse_err(bad);
        }

        // Operator section/var forms `(-)`, `( -)`, `(10 -)` and tuple `(-5, 3)` still work.
        let rhs = first_rhs("{-# LANGUAGE LexicalNegation #-}\nmodule M where\nx = (-)\n");
        assert!(matches!(rhs, Expr::Var(ref q, _) if q.name == "-"), "got: {rhs:?}");
        let rhs = first_rhs("{-# LANGUAGE LexicalNegation #-}\nmodule M where\nx = ( -)\n");
        assert!(matches!(rhs, Expr::Var(ref q, _) if q.name == "-"), "got: {rhs:?}");
        let rhs = first_rhs("{-# LANGUAGE LexicalNegation #-}\nmodule M where\nx = (10 -)\n");
        assert!(matches!(rhs, Expr::LeftSection(_, ref q, _) if q.name == "-"), "got: {rhs:?}");
        parse_ok("{-# LANGUAGE LexicalNegation #-}\nmodule M where\nf -5 = 1\nf _ = 0\ng = (- -5)\nh = (-5, 3)\nk = (-5 + 1)\n");

        // Without LexicalNegation, `(- 5)` remains unary negation (existing behavior preserved).
        let rhs = first_rhs("module M where\nx = (- 5)\n");
        assert!(
            matches!(rhs, Expr::OpChain(ref items, _) if matches!(items.as_slice(), [OpItem::Neg(_), OpItem::Operand(_)])),
            "without LexicalNegation, expected Neg for `(- 5)`, got: {rhs:?}"
        );
    }

    #[test]
    fn complete_pragma_parsing() {
        let m = parse_ok(
            "module M where\n\
             data T = A | Int :+: Int\n\
             data Void\n\
             {-# COMPLETE A, (:+:) :: T #-}\n\
             {-# COMPLETE A #-}\n\
             {-# COMPLETE :: Void #-}\n",
        );
        let completes: Vec<_> = m
            .decls
            .iter()
            .filter_map(|d| match d {
                Decl::Complete { cons, tycon, .. } => Some((cons, tycon)),
                _ => None,
            })
            .collect();
        assert_eq!(completes.len(), 3);
        assert_eq!(completes[0].0.len(), 2);
        assert_eq!(completes[0].0[0].0.name, "A");
        assert_eq!(completes[0].0[1].0.name, ":+:");
        assert_eq!(completes[0].1.as_ref().map(|(q, _)| q.name.as_str()), Some("T"));
        assert_eq!(completes[1].0.len(), 1);
        assert_eq!(completes[1].0[0].0.name, "A");
        assert!(completes[1].1.is_none());
        assert!(completes[2].0.is_empty());
        assert_eq!(completes[2].1.as_ref().map(|(q, _)| q.name.as_str()), Some("Void"));

        for bad in [
            "module M where\n{-# COMPLETE #-}\n",
            "module M where\n{-# COMPLETE A :: #-}\n",
            "module M where\n{-# COMPLETE A, #-}\n",
            "module M where\n{-# COMPLETE foo :: T #-}\n",
        ] {
            parse_err(bad);
        }
    }

    #[test]
    fn type_abstractions_parsing_and_gating() {
        use super::ast::Pat;

        let m = parse_ok(
            "{-# LANGUAGE TypeAbstractions #-}\n\
             module M where\n\
             data Box a = Box a\n\
             f @t @(a :: k) @_ x = x\n\
             g = \\ @a @_ x -> x\n\
             h (Box @a x) = x\n",
        );
        let funs: Vec<_> = m
            .decls
            .iter()
            .filter_map(|d| match d {
                Decl::Fun { name, clauses, .. } => Some((name.as_str(), clauses)),
                _ => None,
            })
            .collect();
        assert_eq!(funs[0].0, "f");
        assert_eq!(funs[0].1[0].pats.len(), 4);
        assert_eq!(funs[0].1[0].value_arity(), 1);
        assert!(matches!(funs[0].1[0].pats[0], Pat::TyArg(..)));
        assert!(matches!(funs[0].1[0].pats[1], Pat::TyArg(..)));
        assert!(matches!(funs[0].1[0].pats[2], Pat::TyArg(..)));
        assert_eq!(funs[2].0, "h");
        assert!(matches!(
            &funs[2].1[0].pats[0],
            Pat::Con(_, args, _) if args.len() == 2 && matches!(args[0], Pat::TyArg(..))
        ));

        // As-patterns `a@x` remain unaffected under TypeAbstractions.
        let as_mod = parse_ok("{-# LANGUAGE TypeAbstractions #-}\nmodule M where\nf a@x = a\n");
        let f_pats = as_mod
            .decls
            .iter()
            .find_map(|d| match d {
                Decl::Fun { clauses, .. } => Some(&clauses[0].pats),
                _ => None,
            })
            .unwrap();
        assert!(matches!(f_pats.as_slice(), [Pat::As(n, _, _)] if n == "a"));

        // Non-binder types in equation/lambda LHS under TypeAbstractions fail, and
        // constructor-pattern @t without either TypeApplications or TypeAbstractions fails.
        for bad in [
            "{-# LANGUAGE TypeAbstractions #-}\nmodule M where\nf @Int x = x\n",
            "{-# LANGUAGE TypeAbstractions #-}\nmodule M where\ng = \\ @Int x -> x\n",
            "{-# LANGUAGE NoTypeApplications, NoTypeAbstractions #-}\nmodule M where\ndata Box a = Box a\nh (Box @Int x) = x\n",
            "module M where\nf @t x = x\n",
            "module M where\ng = \\ @t x -> x\n",
            "{-# LANGUAGE TypeApplications #-}\nmodule M where\nf @t x = x\n",
        ] {
            parse_err(bad);
        }

        // With TypeApplications OR TypeAbstractions, concrete type arguments in constructor
        // patterns parse (matching GHC 9.10+ / Proposal #448).
        for ok_src in [
            "{-# LANGUAGE TypeApplications #-}\n\
             module M where\n\
             data Box a = Box a\n\
             h (Box @Int x) = x\n",
            "{-# LANGUAGE NoTypeApplications, TypeAbstractions #-}\n\
             module M where\n\
             data Box a = Box a\n\
             h (Box @Int x) = x\n",
        ] {
            parse_ok(ok_src);
        }
    }

    #[test]
    fn quasiquotes_non_haskell_body_and_edge_cases() {
        // nvfetcher-style Nix expression with `''`, `[ unzip ]`, and newline after `|`, without TH.
        let src = r#"{-# LANGUAGE QuasiQuotes #-}
module M where
fetcherToDrv =
  [trimming|
    with import <nixpkgs> { };
    stdenv.mkDerivation {
      name = $drvName;
      nativeBuildInputs = [ unzip ];
      installPhase = ''
        mkdir $$out
        cp -r * $$out
      '';
    }
  |]
"#;
        parse_ok(src);

        // Empty and bar-leading quasiquotes, identifier-adjacent quasiquotes, and multiline
        // quasiquotes followed by tokens on the closing line inside a `do`/`let` layout block.
        let edge_src = r#"{-# LANGUAGE QuasiQuotes #-}
module M where
f = do
  let a = [q||]
      b = [q||bar|]
      c = id[q|hi|]
      d = [q|
            ''unclosed "string
          |] ++ "!"
  pure (a, b, c, d)
"#;
        parse_ok(edge_src);

        // Enabled via compiler flag `-XQuasiQuotes` instead of a LANGUAGE pragma.
        let flag_src = "module M where\nx = [q|''|]\n";
        assert!(parse_module_source(flag_src, &["-XQuasiQuotes".into()]).is_ok());

        // Multiline quasiquote whose closing `|]` sits at column 1 (< enclosing `do` column 5),
        // followed immediately on the same line by `>>= sendResponse` (yesod-core pattern).
        let yesod_src = r#"{-# LANGUAGE QuasiQuotes #-}
module M where
redirectToPost url = do
    urlText <- toTextUrl url
    req <- getRequest
    withUrlRenderer [hamlet|
$newline never
$doctype 5
        <script>
          window.onload = function() { document.getElementById('form').submit(); };
|] >>= sendResponse
"#;
        parse_ok(yesod_src);
    }

    #[test]
    fn qualified_do_and_multiline_strings_parse() {
        // QualifiedDo (fourmolu Ormolu.Diff.Text pattern + BlockArguments + hierarchical qualifier).
        let qdo_src = r#"{-# LANGUAGE BlockArguments, ImportQualifiedPost, QualifiedDo, RecordWildCards #-}
module M where
import Ormolu.Terminal
import Ormolu.Terminal.QualifiedDo qualified as Term
printTextDiff TextDiff {..} = Term.do
  (bold . put . T.pack) textDiffPath
  newline
nested = f A.B.do
  x <- a
  b x
"#;
        parse_ok(qdo_src);

        // Without QualifiedDo, `Just.do` remains `Just . do`.
        let no_qdo_src = "module M where\nf = Just.do\n  pure 1\n";
        parse_ok(no_qdo_src);

        // MultilineStrings (GHC 9.12 / Proposal #569): verify exact lexed values.
        let ml_src = concat!(
            "{-# LANGUAGE MultilineStrings, QuasiQuotes #-}\n",
            "module M where\n",
            "a = \"\"\"\n    [layout]\n    tile-width = 20\n    \"\"\"\n",
            "b = \"\"\"\"\"\"\n",
            "c = \"\"\"\n  a\n\n  b\n  \"\"\"\n",
            "d = \"\"\"\n  [q|not a qq|]\n\"\"\" ++ \"!\"\n",
        );
        let (m, _) = super::parse_module_source(ml_src, &[]).expect("multiline strings parse");
        let str_val = |name: &str| -> String {
            for d in &m.decls {
                if let super::ast::Decl::Fun { name: n, clauses, .. } = d {
                    if n == name {
                        if let super::ast::Body::Plain(super::ast::Expr::Lit(super::ast::Lit::Str(s), _)) =
                            &clauses[0].rhs.body
                        {
                            return s.clone();
                        }
                    }
                }
            }
            panic!("missing string decl {name}");
        };
        assert_eq!(str_val("a"), "[layout]\ntile-width = 20");
        assert_eq!(str_val("b"), "");
        assert_eq!(str_val("c"), "a\n\nb");
    }

    #[test]
    fn type_operator_hash_and_unboxed_tuples() {
        // data-effects-core pattern: `type e # tag = Tagged tag e` alongside UnboxedTuples,
        // UnboxedSums, and MagicHash.
        let m1 = parse_ok(
            "{-# LANGUAGE MagicHash, TypeOperators, UnboxedSums, UnboxedTuples #-}\n\
             module M where\n\
             data Tagged tag e = Tagged e\n\
             type e # tag = Tagged tag e\n\
             f :: Int # Bool -> (# Int#, Bool #)\n\
             f (Tagged x) = (# 1#, True #)\n\
             g :: (# Int # Bool | Int # Char #) -> Int\n\
             g (# Tagged x | #) = x\n\
             g (# | Tagged y #) = y\n\
             h :: (#) Int Bool -> (# Int # Bool #)\n\
             h x = (# x #)\n",
        );
        assert!(m1.decls.iter().any(|d| matches!(d, Decl::TypeSyn { name, .. } if name == "#")));

        let m2 = parse_ok(
            "{-# LANGUAGE MultiParamTypeClasses, TypeFamilies, TypeOperators, UnboxedTuples #-}\n\
             module M2 where\n\
             data a # b = MkHash a b\n\
             instance Show ((#) Int Bool) where\n\
               show _ = \"#\"\n",
        );
        assert!(m2.decls.iter().any(|d| matches!(d, Decl::Data(dd) if dd.name == "#")));
        let inst = m2.decls.iter().find_map(|d| match d {
            Decl::Instance(id) => Some(id),
            _ => None,
        }).expect("instance decl");
        assert!(!inst.unboxed_head, "parenthesised type operator (#) is not an unboxed tuple head");

        parse_ok(
            "{-# LANGUAGE MultiParamTypeClasses, TypeFamilies, TypeOperators #-}\n\
             module M3 where\n\
             class a # b where\n\
               m :: a -> b -> a\n\
             type family a # b\n\
             type instance Int # Bool = Char\n",
        );
    }

    #[test]
    fn declaration_pragma_layout_before_semicolon() {
        // streamly-core pattern: column-1 DEPRECATED + INLINE pragmas separated by `;`
        // immediately after an indented `case` block.
        let src = r#"{-# LANGUAGE MagicHash, UnboxedTuples #-}
module M where
data MutByteArray = MutByteArray Int#
foo :: (# Int#, Int# #) -> (# Int#, MutByteArray #)
foo bar =
    case bar of
        (# s1#, marr1# #) -> (# s1#, MutByteArray marr1# #)

{-# DEPRECATED getMutableByteArray# "Please use getMutByteArray# instead." #-}; {-# INLINE getMutableByteArray# #-}; getMutableByteArray# = getMutByteArray#

getMutByteArray# :: Int -> Int
getMutByteArray# x = x

{-# INLINE aliasedFn #-}; aliasedFn = getMutByteArray#

data StrictBox = StrictBox
    {-# UNPACK #-} !Int
    {-# NOUNPACK #-} !Bool

nested :: Int -> Int
nested x =
    let a = case x of
                0 -> 1
                n -> n
        {-# INLINE b #-}; b = a + 1
    in b
"#;
        let m = parse_ok(src);
        assert!(m.decls.iter().any(|d| matches!(d, Decl::Fun { name, .. } if name == "getMutableByteArray#")));
        assert!(m.decls.iter().any(|d| matches!(d, Decl::Fun { name, .. } if name == "aliasedFn")));

        // Module header DEPRECATED pragma and inline trailing pragma in `where` remain valid.
        parse_ok(
            r#"module Dep {-# DEPRECATED "use New" #-} (f, g) where
f = x
  where
    x = 1; {-# INLINE x #-}
g = 2
"#,
        );
    }
}
