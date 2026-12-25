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
    // QuasiQuotes: `[q|text|]` is rewritten to an application the splice pass recognises before
    // lexing the module body, since quotation bodies may contain arbitrary non-Haskell text.
    let rewritten = if exts.is_on("QuasiQuotes") {
        rewrite_quasiquotes(src, th_quotes)
    } else {
        None
    };
    let lexed = lexer::lex_for_module(rewritten.as_deref().unwrap_or(src), &exts)
        .map_err(|e| at(e.line, e.col, e.msg))?;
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
    exts.unknown_pragmas = lexed.unknown_pragmas;
    let mut tokens = lexed.tokens;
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
    Ok((module, exts))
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

/// Rewrites each quasi-quotation `[quoter|text|]` of a source to `(hsc'quasiquote quoter
/// "text")`, keeping the lines after it where they were. None when there is none. Strings,
/// character literals and comments are skipped; `[e|`, `[d|`, `[t|` and `[p|` are Template Haskell
/// quotes when those are on.
fn rewrite_quasiquotes(src: &str, th_quotes: bool) -> Option<String> {
    let chars: Vec<char> = src.chars().collect();
    let mut out = String::with_capacity(src.len());
    let mut changed = false;
    let mut i = 0;
    let ident = |c: char| c.is_alphanumeric() || c == '_' || c == '\'';
    let symbol = |c: char| "!#$%&*+./<=>?@\\^|-~:".contains(c);
    while i < chars.len() {
        let c = chars[i];
        // String literals.
        if c == '"' {
            out.push(c);
            i += 1;
            while i < chars.len() && chars[i] != '"' {
                if chars[i] == '\\' && i + 1 < chars.len() {
                    if chars[i + 1].is_whitespace() {
                        // String gap: `\ ... \`, where the closing `\` does not escape the next char.
                        out.push(chars[i]);
                        i += 1;
                        while i < chars.len() && chars[i].is_whitespace() {
                            out.push(chars[i]);
                            i += 1;
                        }
                        if i < chars.len() && chars[i] == '\\' {
                            out.push(chars[i]);
                            i += 1;
                        }
                        continue;
                    }
                    out.push(chars[i]);
                    i += 1;
                }
                out.push(chars[i]);
                i += 1;
            }
            if i < chars.len() {
                out.push(chars[i]);
                i += 1;
            }
            continue;
        }
        // Character literals (a quote after an identifier character is a prime).
        if c == '\'' && !(i > 0 && ident(chars[i - 1])) {
            let end = if chars.get(i + 1) == Some(&'\\') {
                let start = if chars.get(i + 2) == Some(&'\'') { i + 3 } else { i + 2 };
                chars[start..].iter().position(|&x| x == '\'').map(|p| start + p)
            } else if chars.get(i + 2) == Some(&'\'') {
                Some(i + 2)
            } else {
                None
            };
            if let Some(e) = end.filter(|&e| e - i < 12) {
                out.extend(&chars[i..=e]);
                i = e + 1;
                continue;
            }
        }
        // Line comments.
        if c == '-' && chars.get(i + 1) == Some(&'-') && !(i > 0 && symbol(chars[i - 1])) {
            let mut k = i;
            while k < chars.len() && chars[k] == '-' {
                k += 1;
            }
            if k >= chars.len() || !symbol(chars[k]) {
                while i < chars.len() && chars[i] != '\n' {
                    out.push(chars[i]);
                    i += 1;
                }
                continue;
            }
        }
        // Block comments and pragmas.
        if c == '{' && chars.get(i + 1) == Some(&'-') {
            let mut depth = 0;
            while i < chars.len() {
                if chars[i] == '{' && chars.get(i + 1) == Some(&'-') {
                    depth += 1;
                    out.push_str("{-");
                    i += 2;
                } else if chars[i] == '-' && chars.get(i + 1) == Some(&'}') {
                    depth -= 1;
                    out.push_str("-}");
                    i += 2;
                    if depth == 0 {
                        break;
                    }
                } else {
                    out.push(chars[i]);
                    i += 1;
                }
            }
            continue;
        }
        // A quasi-quotation: `[`, a (qualified) variable name, `|`, all without spaces.
        if c == '[' {
            let mut k = i + 1;
            loop {
                let start = k;
                while k < chars.len() && ident(chars[k]) {
                    k += 1;
                }
                if k > start && chars.get(k) == Some(&'.') && chars[start].is_uppercase() {
                    k += 1;
                    continue;
                }
                break;
            }
            let quoter: String = chars[i + 1..k].iter().collect();
            let last = quoter.rsplit('.').next().unwrap_or("");
            let is_var = last.chars().next().is_some_and(|ch| ch.is_lowercase() || ch == '_');
            let th_quote = th_quotes && matches!(quoter.as_str(), "e" | "d" | "t" | "p");
            if is_var && !th_quote && chars.get(k) == Some(&'|') {
                let body_start = k + 1;
                let mut e = body_start;
                while e + 1 < chars.len() && !(chars[e] == '|' && chars[e + 1] == ']') {
                    e += 1;
                }
                if e + 1 < chars.len() {
                    let body: String = chars[body_start..e].iter().collect();
                    let mut lit = String::from("\"");
                    for ch in body.chars() {
                        match ch {
                            '\\' => lit.push_str("\\\\"),
                            '"' => lit.push_str("\\\""),
                            '\n' => lit.push_str("\\n"),
                            '\t' => lit.push_str("\\t"),
                            '\r' => lit.push_str("\\r"),
                            ch if ch.is_control() => lit.push_str(&format!("\\x{:x}\\&", ch as u32)),
                            ch => lit.push(ch),
                        }
                    }
                    lit.push('"');
                    let nl_count = body.chars().filter(|&ch| ch == '\n').count();
                    if nl_count == 0 {
                        out.push_str(&format!("(hsc'quasiquote {quoter} {lit})"));
                    } else {
                        // Keep the newlines inside the parentheses (where layout is inactive) and
                        // preserve the column of whatever follows `|]` on the closing line.
                        out.push_str(&format!("(hsc'quasiquote {quoter} {lit}"));
                        for _ in 0..nl_count {
                            out.push('\n');
                        }
                        let mut col = 0usize;
                        for ch in body.rsplit('\n').next().unwrap_or("").chars() {
                            if ch == '\t' {
                                col = (col / 8 + 1) * 8;
                            } else {
                                col += 1;
                            }
                        }
                        for _ in 0..col + 1 {
                            out.push(' ');
                        }
                        out.push(')');
                    }
                    i = e + 2;
                    changed = true;
                    continue;
                }
            }
        }
        out.push(c);
        i += 1;
    }
    changed.then_some(out)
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

        // Non-binder types in equation/lambda/constructor patterns under TypeAbstractions alone fail.
        for bad in [
            "{-# LANGUAGE TypeAbstractions #-}\nmodule M where\nf @Int x = x\n",
            "{-# LANGUAGE TypeAbstractions #-}\nmodule M where\ng = \\ @Int x -> x\n",
            "{-# LANGUAGE NoTypeApplications, TypeAbstractions #-}\nmodule M where\ndata Box a = Box a\nh (Box @Int x) = x\n",
            "module M where\nf @t x = x\n",
            "module M where\ng = \\ @t x -> x\n",
            "{-# LANGUAGE TypeApplications #-}\nmodule M where\nf @t x = x\n",
        ] {
            parse_err(bad);
        }

        // With TypeApplications, concrete type patterns in constructor patterns parse.
        parse_ok(
            "{-# LANGUAGE TypeApplications #-}\n\
             module M where\n\
             data Box a = Box a\n\
             h (Box @Int x) = x\n",
        );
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
    }
}
