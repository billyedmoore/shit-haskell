//! Haskell lexer. Produces tokens with positions; layout is applied by the parser.

use super::token::{Kw, PrimLit, ROp, Tok, Token};

#[derive(Debug, Clone)]
pub struct LexError {
    pub line: u32,
    pub col: u32,
    pub msg: String,
}

/// A `{-# NAME body #-}` pragma. Only LANGUAGE, OPTIONS_GHC, RULES, INLINE and NOINLINE are
/// kept.
#[derive(Debug, Clone)]
pub struct Pragma {
    pub name: String,
    pub body: String,
    pub line: u32,
    /// The column of its `{-#` (1 for one at a module's top level).
    pub col: u32,
    pub(crate) body_loc: super::ast::Loc,
}

pub struct Lexed {
    pub tokens: Vec<Token>,
    pub pragmas: Vec<Pragma>,
    pub(crate) tabs: Option<(super::ast::Loc, usize)>,
    pub(crate) numeric_separator: Option<super::ast::Loc>,
    pub(crate) unknown_pragmas: Vec<(super::ast::Loc, String)>,
}

/// Known pragma names, including GHC's spelling variants and legacy pragmas it ignores.
pub(crate) const KNOWN_PRAGMAS: &[&str] = &[
    "ANN", "CFILES", "COLUMN", "COMPLETE", "CONTRACT", "CTYPE", "DEPRECATED",
    "INCLUDE", "INCOHERENT", "INLINABLE", "INLINE", "INLINEABLE", "LANGUAGE", "LINE",
    "MINIMAL", "NOINLINE", "NOTINLINE", "NOUNPACK", "OPAQUE", "OPTIONS", "OPTIONS_CATCH",
    "OPTIONS_DERIVE", "OPTIONS_GHC", "OPTIONS_HADDOCK", "OPTIONS_HUGS", "OPTIONS_JHC",
    "OPTIONS_NHC98", "OPTIONS_YHC", "OVERLAPPABLE", "OVERLAPPING", "OVERLAPS", "RULES",
    "SCC", "SOURCE", "SPECIALISE", "SPECIALIZE", "UNPACK", "WARNING",
];

const SYMBOL_CHARS: &str = "!#$%&*+./<=>?@\\^|-~:";

pub fn is_symbol(c: char) -> bool {
    if c.is_ascii() {
        SYMBOL_CHARS.contains(c)
    } else {
        !c.is_alphanumeric() && !c.is_whitespace()
    }
}

fn is_ident_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

fn keyword(word: &str, foreign_interface: bool) -> Option<Kw> {
    Some(match word {
        "case" => Kw::Case,
        "class" => Kw::Class,
        "data" => Kw::Data,
        "default" => Kw::Default,
        "deriving" => Kw::Deriving,
        "do" => Kw::Do,
        "else" => Kw::Else,
        "foreign" if foreign_interface => Kw::Foreign,
        "if" => Kw::If,
        "import" => Kw::Import,
        "in" => Kw::In,
        "infix" => Kw::Infix,
        "infixl" => Kw::Infixl,
        "infixr" => Kw::Infixr,
        "instance" => Kw::Instance,
        "let" => Kw::Let,
        "module" => Kw::Module,
        "newtype" => Kw::Newtype,
        "of" => Kw::Of,
        "then" => Kw::Then,
        "type" => Kw::Type,
        "where" => Kw::Where,
        "_" => Kw::Underscore,
        _ => return None,
    })
}

/// ASCII control-character names usable in escapes such as `\SOH`.
const ASCII_ESCAPES: &[(&str, u32)] = &[
    ("NUL", 0),
    ("SOH", 1),
    ("STX", 2),
    ("ETX", 3),
    ("EOT", 4),
    ("ENQ", 5),
    ("ACK", 6),
    ("BEL", 7),
    ("BS", 8),
    ("HT", 9),
    ("LF", 10),
    ("VT", 11),
    ("FF", 12),
    ("CR", 13),
    ("SO", 14),
    ("SI", 15),
    ("DLE", 16),
    ("DC1", 17),
    ("DC2", 18),
    ("DC3", 19),
    ("DC4", 20),
    ("NAK", 21),
    ("SYN", 22),
    ("ETB", 23),
    ("CAN", 24),
    ("EM", 25),
    ("SUB", 26),
    ("ESC", 27),
    ("FS", 28),
    ("GS", 29),
    ("RS", 30),
    ("US", 31),
    ("SP", 32),
    ("DEL", 127),
];

pub fn lex(src: &str) -> Result<Lexed, LexError> {
    lex_with(src, true, false)
}

/// Lexes a module; without `magic_hash` (MagicHash off) a name does not take a `#` suffix, so
/// that `(# q, r#)` closes its unboxed tuple. With `unicode` (UnicodeSyntax), `∷ ⇒ → ← ∀ ★` are
/// the reserved symbols they stand for; without it they are ordinary operators.
pub fn lex_with(src: &str, magic_hash: bool, unicode: bool) -> Result<Lexed, LexError> {
    Lexer::new(src.chars().collect(), magic_hash, unicode).finish()
}

pub(crate) fn lex_for_module(src: &str, exts: &super::extensions::Extensions) -> Result<Lexed, LexError> {
    let mut lexer = Lexer::new(src.chars().collect(), exts.is_on("MagicHash"), exts.is_on("UnicodeSyntax"));
    lexer.binary = exts.is_on("BinaryLiterals");
    lexer.hex_float = exts.is_on("HexFloatLiterals");
    lexer.foreign_interface = exts.is_on("ForeignFunctionInterface");
    lexer.qualified_do = exts.is_on("QualifiedDo");
    lexer.quasi_quotes = exts.is_on("QuasiQuotes");
    lexer.th_quotes = exts.is_on("TemplateHaskell") || exts.is_on("TemplateHaskellQuotes");
    lexer.multiline_strings = exts.is_on("MultilineStrings");
    lexer.extended_literals = exts.is_on("ExtendedLiterals");
    lexer.finish()
}

/// Scans only the leading whitespace, comments, and file-header pragmas before the first token.
/// This allows module-level extensions (such as `QuasiQuotes`) to be discovered before lexing
/// the module body.
pub(crate) fn lex_header_pragmas(src: &str) -> Result<Vec<Pragma>, LexError> {
    let mut lexer = Lexer::new(src.chars().collect(), true, false);
    lexer.skip_space()?;
    Ok(lexer.pragmas)
}

/// Measures the token starting at a diagnostic position on one displayed line.
pub(crate) fn first_token_width(chars: impl Iterator<Item = char>) -> Option<usize> {
    let mut lexer = Lexer::new(chars.collect(), true, true);
    lexer.peek(0)?;
    lexer.lex_token().ok()?;
    Some(lexer.pos)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum PragmaLayout {
    /// Comments and non-layout pragmas (`UNPACK`, `LANGUAGE`, `LINE`, etc.).
    None,
    /// `{-# SCC ... #-}`: the annotated expression takes the pragma's column.
    Scc,
    /// Declaration-level pragmas (`DEPRECATED`, `WARNING`, `INLINE`, `NOINLINE`,
    /// `INLINABLE`, `OPAQUE`, `SPECIALISE`, `RULES`, `ANN`, `COMPLETE`): participate
    /// in layout so a following `;` still closes inner layout blocks.
    Decl,
}

struct Lexer {
    chars: Vec<char>,
    pos: usize,
    line: u32,
    col: u32,
    pragmas: Vec<Pragma>,
    toks: Vec<Token>,
    magic_hash: bool,
    /// UnicodeSyntax: the Unicode forms of reserved symbols are those symbols.
    unicode: bool,
    tabs: Option<(super::ast::Loc, usize)>,
    binary: bool,
    hex_float: bool,
    foreign_interface: bool,
    qualified_do: bool,
    quasi_quotes: bool,
    th_quotes: bool,
    multiline_strings: bool,
    extended_literals: bool,
    numeric_separator: Option<super::ast::Loc>,
    unknown_pragmas: Vec<(super::ast::Loc, String)>,
}

impl Lexer {
    fn new(chars: Vec<char>, magic_hash: bool, unicode: bool) -> Self {
        Self {
            chars,
            pos: 0,
            line: 1,
            col: 1,
            pragmas: Vec::new(),
            toks: Vec::new(),
            magic_hash,
            unicode,
            tabs: None,
            binary: true,
            hex_float: false,
            foreign_interface: true,
            qualified_do: false,
            quasi_quotes: false,
            th_quotes: false,
            multiline_strings: false,
            extended_literals: false,
            numeric_separator: None,
            unknown_pragmas: Vec::new(),
        }
    }

    fn finish(mut self) -> Result<Lexed, LexError> {
        self.run()?;
        Ok(Lexed {
            tokens: self.toks,
            pragmas: self.pragmas,
            tabs: self.tabs,
            numeric_separator: self.numeric_separator,
            unknown_pragmas: self.unknown_pragmas,
        })
    }

    fn peek(&self, k: usize) -> Option<char> {
        self.chars.get(self.pos + k).copied()
    }

    fn bump(&mut self) -> char {
        let c = self.chars[self.pos];
        self.pos += 1;
        match c {
            '\n' => {
                self.line += 1;
                self.col = 1;
            }
            '\t' => self.col = ((self.col - 1) / 8 + 1) * 8 + 1,
            _ => self.col += 1,
        }
        c
    }

    fn error(&self, msg: impl Into<String>) -> LexError {
        LexError {
            line: self.line,
            col: self.col,
            msg: msg.into(),
        }
    }

    fn run(&mut self) -> Result<(), LexError> {
        let mut bol = true;
        loop {
            let (saw_nl, saw_space, pragma, scc_pos, decl_pragma_col) = self.skip_space()?;
            bol |= saw_nl;
            if let Some(mut pragma) = pragma {
                pragma.first_on_line = bol;
                self.toks.push(pragma);
                bol = false;
                continue;
            }
            let (line, mut col) = (self.line, self.col);
            if let Some((_scc_line, scc_col)) = scc_pos {
                col = scc_col;
            } else if let Some(pragma_col) = decl_pragma_col {
                col = col.min(pragma_col);
            }
            if self.pos >= self.chars.len() {
                self.toks.push(Token {
                    tok: Tok::Eof,
                    line,
                    col,
                    end_line: line,
                    end_col: col,
                    first_on_line: true,
                    space_before: true,
                    space_after: true,
                });
                return Ok(());
            }
            let space_before = saw_space
                || self.pos == 0
                || matches!(self.chars[self.pos - 1], '(' | '[' | ',' | ';' | '{');
            let first_on_line = bol;
            bol = false;
            let tok = self.lex_token()?;
            let space_after = match self.peek(0) {
                None => true,
                Some(c) => c.is_whitespace() || matches!(c, ')' | ']' | ',' | ';' | '}'),
            };
            // The token's last character is the one before the lexer's position.
            let (end_line, end_col) = (self.line, self.col.saturating_sub(1).max(1));
            self.toks.push(Token {
                tok,
                line,
                col,
                end_line,
                end_col,
                first_on_line,
                space_before,
                space_after,
            });
        }
    }

    /// Skips whitespace and comments, stopping at a pragma that participates in layout.
    fn skip_space(&mut self) -> Result<(bool, bool, Option<Token>, Option<(u32, u32)>, Option<u32>), LexError> {
        let (mut nl, mut sp) = (false, false);
        let mut scc_pos: Option<(u32, u32)> = None;
        let mut decl_pragma_col: Option<u32> = None;
        loop {
            match self.peek(0) {
                Some(c) if c.is_whitespace() => {
                    if c == '\n' {
                        nl = true;
                    }
                    sp = true;
                    if c == '\t' {
                        let loc = super::ast::Loc { line: self.line, col: self.col };
                        self.tabs.get_or_insert((loc, 0)).1 += 1;
                    }
                    self.bump();
                }
                Some('-') if self.peek(1) == Some('-') && self.is_line_comment() => {
                    while let Some(c) = self.peek(0) {
                        if c == '\n' {
                            break;
                        }
                        self.bump();
                    }
                    sp = true;
                }
                Some('{') if self.peek(1) == Some('-') => {
                    if self.peek(2) == Some('#') {
                        let (line, col) = (self.line, self.col);
                        let (newline, tok, layout) = self.pragma()?;
                        if let Some(tok) = tok {
                            let pragma = Token {
                                tok, line, col,
                                end_line: self.line,
                                end_col: self.col.saturating_sub(1),
                                first_on_line: false,
                                space_before: true,
                                space_after: true,
                            };
                            return Ok((nl, sp, Some(pragma), scc_pos, decl_pragma_col));
                        }
                        match layout {
                            PragmaLayout::Scc if scc_pos.is_none() => scc_pos = Some((line, col)),
                            PragmaLayout::Decl => {
                                decl_pragma_col = Some(decl_pragma_col.map_or(col, |c| c.min(col)));
                            }
                            _ => {}
                        }
                        if newline {
                            nl = true;
                        }
                    } else {
                        if self.block_comment()? {
                            nl = true;
                        }
                    }
                    sp = true;
                }
                _ => return Ok((nl, sp, None, scc_pos, decl_pragma_col)),
            }
        }
    }

    /// `--` starts a comment unless it is part of a longer operator such as `-->`.
    fn is_line_comment(&self) -> bool {
        let mut i = 0;
        while self.peek(i) == Some('-') {
            i += 1;
        }
        match self.peek(i) {
            Some(c) => !is_symbol(c),
            None => true,
        }
    }

    fn block_comment(&mut self) -> Result<bool, LexError> {
        let mut depth = 0usize;
        let mut nl = false;
        loop {
            match (self.peek(0), self.peek(1)) {
                (None, _) => return Err(self.error("unterminated `{-'")),
                (Some('{'), Some('-')) => {
                    self.bump();
                    self.bump();
                    depth += 1;
                }
                (Some('-'), Some('}')) => {
                    self.bump();
                    self.bump();
                    depth -= 1;
                    if depth == 0 {
                        return Ok(nl);
                    }
                }
                (Some(c), _) => {
                    nl |= c == '\n';
                    self.bump();
                }
            }
        }
    }

    fn pragma(&mut self) -> Result<(bool, Option<Tok>, PragmaLayout), LexError> {
        let (line, col) = (self.line, self.col);
        self.bump();
        self.bump();
        self.bump();
        let mut body = String::new();
        let mut nl = false;
        loop {
            match (self.peek(0), self.peek(1), self.peek(2)) {
                (None, _, _) => return Err(self.error("unterminated pragma")),
                (Some('#'), Some('-'), Some('}')) => {
                    self.bump();
                    self.bump();
                    self.bump();
                    break;
                }
                (Some(c), _, _) => {
                    nl |= c == '\n';
                    body.push(self.bump());
                }
            }
        }
        let trimmed = body.trim();
        let name: String = trimmed
            .chars()
            .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
            .collect::<String>()
            .to_ascii_uppercase();
        let name_len = name.len();
        if !name.is_empty() && !KNOWN_PRAGMAS.contains(&name.as_str()) {
            let padding = body.len() - body.trim_start().len();
            let at = super::ast::Loc { line, col: col as u32 + 3 }.after(&body[..padding]);
            self.unknown_pragmas.push((at, name));
            return Ok((nl, None, PragmaLayout::None));
        }
        let name = match name.as_str() {
            "NOTINLINE" => "NOINLINE".into(),
            "OPTIONS" => "OPTIONS_GHC".into(),
            _ => name,
        };
        if matches!(name.as_str(), "OVERLAPPABLE" | "OVERLAPPING" | "OVERLAPS" | "INCOHERENT") {
            return Ok((nl, Some(Tok::Overlap(name)), PragmaLayout::None));
        }
        if ["LANGUAGE", "OPTIONS_GHC", "RULES", "INLINE", "NOINLINE", "MINIMAL", "COMPLETE", "DEPRECATED"].contains(&name.as_str()) {
            let body_start = body.len() - body.trim_start().len() + name_len;
            let after_name = &body[body_start..];
            let padding = after_name.len() - after_name.trim_start().len();
            let body_loc = super::ast::Loc { line, col: col as u32 + 3 }.after(&body[..body_start + padding]);
            if name == "MINIMAL" {
                return Ok((nl, Some(Tok::Minimal(after_name.trim_start().to_string(), body_loc)), PragmaLayout::None));
            }
            // A RULES body keeps its line breaks (its rules' positions count lines from here).
            let rest = if name == "RULES" {
                after_name.to_string()
            } else if name == "LANGUAGE" {
                strip_language_comments(after_name)
            } else {
                after_name.trim().to_string()
            };
            let layout = if matches!(name.as_str(), "RULES" | "INLINE" | "NOINLINE" | "COMPLETE" | "DEPRECATED") {
                PragmaLayout::Decl
            } else {
                PragmaLayout::None
            };
            self.pragmas.push(Pragma {
                name,
                body: rest,
                line,
                col: col as u32,
                body_loc,
            });
            return Ok((nl, None, layout));
        }
        let layout = match name.as_str() {
            "SCC" => PragmaLayout::Scc,
            "ANN" | "INLINABLE" | "INLINEABLE" | "OPAQUE" | "SPECIALISE"
            | "SPECIALIZE" | "WARNING" => PragmaLayout::Decl,
            _ => PragmaLayout::None,
        };
        Ok((nl, None, layout))
    }

    fn lex_token(&mut self) -> Result<Tok, LexError> {
        let c = self.peek(0).expect("caller checked for end of input");
        if c.is_alphabetic() || c == '_' {
            return self.lex_name();
        }
        if c.is_ascii_digit() {
            return self.lex_number();
        }
        match c {
            '"' => {
                if self.multiline_strings && self.peek(1) == Some('"') && self.peek(2) == Some('"') {
                    return self.lex_multiline_string();
                }
                return self.lex_string();
            }
            '\'' => {
                // `''T` (and `'' T`, e.g. `makeLenses '' PostscriptFont`) is Template Haskell's
                // quote of a type name: two ticks.
                if self.peek(1) == Some('\'')
                    && self
                        .peek(2)
                        .is_some_and(|c| c.is_uppercase() || c == '(' || c == '[' || c == ':' || c.is_whitespace())
                {
                    self.bump();
                    return Ok(Tok::Special('\''));
                }
                // A quote that cannot open a character literal is a promotion tick (DataKinds)
                // or Template Haskell value name quote (including names starting with `_`, such
                // as `'_Wrapped'`).
                let promoted = self.peek(1).is_some_and(|c| c.is_alphabetic() || c == '_' || c == '[' || c == '(' || c == ':')
                    && self.peek(2) != Some('\'');
                // GHC allows space between the tick and a promoted operator
                // (`' :$$: 'Text "..."`, co-log-core); `' '` is still the space character.
                let promoted = promoted
                    || (self.peek(1).is_some_and(char::is_whitespace) && self.peek(2) != Some('\''));
                if promoted {
                    self.bump();
                    return Ok(Tok::Special('\''));
                }
                return self.lex_char();
            }
            '[' => {
                if self.quasi_quotes {
                    if let Some(qq) = self.try_lex_quasiquote() {
                        return Ok(qq);
                    }
                }
                self.bump();
                return Ok(Tok::Special('['));
            }
            '(' | ')' | ',' | ';' | ']' | '`' | '{' | '}' => {
                self.bump();
                return Ok(Tok::Special(c));
            }
            _ => {}
        }
        // A negative unboxed literal (`-1#`) is one token unless the minus follows a closing
        // token (`x-1#` is a subtraction), as GHC lexes it.
        if c == '-' && self.peek(1).is_some_and(|d| d.is_ascii_digit()) {
            let prev = if self.pos == 0 { '\n' } else { self.chars[self.pos - 1] };
            let closing = matches!(prev, ')' | ']' | '"' | '\'' | '_') || prev.is_alphanumeric()
                || (prev == '}' && !(self.pos >= 2 && self.chars[self.pos - 2] == '-'));
            if !closing {
                let saved = (self.pos, self.line, self.col);
                self.bump();
                match self.lex_number()? {
                    Tok::Prim(
                        p @ (PrimLit::Int(_)
                        | PrimLit::Word(_)
                        | PrimLit::Int8(_)
                        | PrimLit::Word8(_)
                        | PrimLit::Int16(_)
                        | PrimLit::Word16(_)
                        | PrimLit::Int32(_)
                        | PrimLit::Word32(_)
                        | PrimLit::Int64(_)
                        | PrimLit::Word64(_)
                        | PrimLit::Float(_)
                        | PrimLit::Double(_)),
                    ) => {
                        let neg = |v: String| format!("-{v}");
                        return Ok(Tok::Prim(match p {
                            PrimLit::Int(v) => PrimLit::Int(neg(v)),
                            PrimLit::Word(v) => PrimLit::Word(neg(v)),
                            PrimLit::Int8(v) => PrimLit::Int8(neg(v)),
                            PrimLit::Word8(v) => PrimLit::Word8(neg(v)),
                            PrimLit::Int16(v) => PrimLit::Int16(neg(v)),
                            PrimLit::Word16(v) => PrimLit::Word16(neg(v)),
                            PrimLit::Int32(v) => PrimLit::Int32(neg(v)),
                            PrimLit::Word32(v) => PrimLit::Word32(neg(v)),
                            PrimLit::Int64(v) => PrimLit::Int64(neg(v)),
                            PrimLit::Word64(v) => PrimLit::Word64(neg(v)),
                            PrimLit::Float(v) => PrimLit::Float(neg(v)),
                            PrimLit::Double(v) => PrimLit::Double(neg(v)),
                            other => other,
                        }));
                    }
                    _ => (self.pos, self.line, self.col) = saved,
                }
            }
        }
        if is_symbol(c) {
            return self.lex_symbol(None);
        }
        Err(self.error(format!("lexical error at character {c:?}")))
    }

    fn take_while(&mut self, pred: impl Fn(char) -> bool) -> String {
        let mut s = String::new();
        while let Some(c) = self.peek(0) {
            if !pred(c) {
                break;
            }
            s.push(self.bump());
        }
        s
    }

    fn lex_name(&mut self) -> Result<Tok, LexError> {
        let mut quals: Vec<String> = Vec::new();
        loop {
            let mut word = self.take_while(is_ident_char);
            // MagicHash: names end in their run of '#' by maximal munch, as GHC lexes them, so
            // `Int#->` is `Int#` and `->` (fast-tags).
            let mut run = 0;
            while self.peek(run) == Some('#') {
                run += 1;
            }
            if run > 0 && self.magic_hash {
                for _ in 0..run {
                    word.push(self.bump());
                }
            }
            let upper = word.chars().next().is_some_and(|c| c.is_uppercase());
            if upper && self.peek(0) == Some('.') {
                match self.peek(1) {
                    // `Just.let` is `Just . let`: a keyword cannot be qualified (except `M.do` under QualifiedDo).
                    Some(c) if c.is_alphabetic() || c == '_' => {
                        let next_word: String = self.chars[self.pos + 1..]
                            .iter()
                            .take_while(|c| is_ident_char(**c))
                            .collect();
                        if keyword(&next_word, self.foreign_interface).is_some()
                            && !(self.qualified_do && next_word == "do")
                        {
                            if quals.is_empty() {
                                return Ok(Tok::ConId(word));
                            }
                            return Ok(Tok::QConId(quals.join("."), word));
                        }
                        quals.push(word);
                        self.bump();
                        continue;
                    }
                    Some(c) if is_symbol(c) => {
                        quals.push(word);
                        self.bump();
                        let qual = quals.join(".");
                        return self.lex_symbol(Some(qual));
                    }
                    _ => {}
                }
            }
            if upper {
                return Ok(if quals.is_empty() {
                    Tok::ConId(word)
                } else {
                    Tok::QConId(quals.join("."), word)
                });
            }
            if quals.is_empty() {
                if let Some(kw) = keyword(&word, self.foreign_interface) {
                    return Ok(Tok::Kw(kw));
                }
                return Ok(Tok::VarId(word));
            }
            return Ok(Tok::QVarId(quals.join("."), word));
        }
    }

    fn lex_symbol(&mut self, qual: Option<String>) -> Result<Tok, LexError> {
        let sym = self.take_while(is_symbol);
        if let Some(q) = qual {
            return Ok(if sym.starts_with(':') {
                Tok::QConSym(q, sym)
            } else {
                Tok::QVarSym(q, sym)
            });
        }
        // UnicodeSyntax: `∀` is `forall`, `★` is `*` (a kind), `⊸` is the linear arrow, and
        // the arrows and colons are the reserved operators.
        let sym = if self.unicode {
            match sym.as_str() {
                "∀" => return Ok(Tok::VarId("forall".into())),
                "★" => "*".to_string(),
                "∷" => "::".to_string(),
                "←" => "<-".to_string(),
                "→" => "->".to_string(),
                "⇒" => "=>".to_string(),
                "⊸" => return Ok(Tok::Res(ROp::Lolly)),
                _ => sym,
            }
        } else {
            sym
        };
        let rop = match sym.as_str() {
            ".." => Some(ROp::DotDot),
            "::" => Some(ROp::DColon),
            "=" => Some(ROp::Eq),
            "\\" => Some(ROp::Backslash),
            "|" => Some(ROp::Bar),
            "<-" => Some(ROp::LArrow),
            "->" => Some(ROp::RArrow),
            "@" => Some(ROp::At),
            "~" => Some(ROp::Tilde),
            "=>" => Some(ROp::DArrow),
            _ => None,
        };
        if let Some(r) = rop {
            return Ok(Tok::Res(r));
        }
        Ok(if sym.starts_with(':') {
            Tok::ConSym(sym)
        } else {
            Tok::VarSym(sym)
        })
    }

    fn digit_sequence_len(&self, offset: usize, radix: u32) -> usize {
        let mut end = 0;
        for (i, &c) in self.chars[self.pos + offset..].iter().enumerate() {
            if c.is_digit(radix) {
                end = i + 1;
            } else if c != '_' {
                break;
            }
        }
        end
    }

    fn take_digits(&mut self) -> String {
        let len = self.digit_sequence_len(0, 10);
        (0..len).map(|_| self.bump()).collect()
    }

    /// Counts and consumes the MagicHash suffix of a literal (`3#` is 1, `3##` is 2).
    fn take_hashes(&mut self) -> usize {
        // At most two `#`, by maximal munch as GHC lexes them (`1#::Int#` is `1#` and `::`).
        let mut run = 0;
        while run < 2 && self.peek(run) == Some('#') {
            run += 1;
        }
        for _ in 0..run {
            self.bump();
        }
        run
    }

    fn lex_number(&mut self) -> Result<Tok, LexError> {
        let loc = super::ast::Loc { line: self.line, col: self.col };
        if self.peek(0) == Some('0') {
            let radix = match self.peek(1) {
                Some('x' | 'X') => Some(16),
                Some('o' | 'O') => Some(8),
                Some('b' | 'B') if self.binary => Some(2),
                _ => None,
            };
            if let Some((r, len)) = radix.map(|r| (r, self.digit_sequence_len(2, r))).filter(|&(_, len)| len != 0) {
                self.bump();
                self.bump();
                let digits: String = (0..len).map(|_| self.bump()).collect();
                if digits.contains('_') {
                    self.numeric_separator.get_or_insert(loc);
                }
                if r == 16 && self.hex_float {
                    let mut frac = String::new();
                    let mut is_hex_float = false;
                    if self.peek(0) == Some('.') && self.peek(1).is_some_and(|c| c.is_ascii_hexdigit()) {
                        self.bump();
                        let flen = self.digit_sequence_len(0, 16);
                        frac = (0..flen).map(|_| self.bump()).collect();
                        if frac.contains('_') {
                            self.numeric_separator.get_or_insert(loc);
                        }
                        is_hex_float = true;
                    }
                    let mut bin_exp: i64 = 0;
                    if matches!(self.peek(0), Some('p' | 'P')) {
                        let exp_ok = match self.peek(1) {
                            Some('+' | '-') => self.peek(2).is_some_and(|c| c.is_ascii_digit()),
                            Some(c) => c.is_ascii_digit(),
                            None => false,
                        };
                        if exp_ok {
                            self.bump();
                            let neg = if self.peek(0) == Some('-') {
                                self.bump();
                                true
                            } else {
                                if self.peek(0) == Some('+') {
                                    self.bump();
                                }
                                false
                            };
                            let exp_digits = self.take_digits();
                            if exp_digits.contains('_') {
                                self.numeric_separator.get_or_insert(loc);
                            }
                            let clean_exp: String = exp_digits.chars().filter(|c| *c != '_').collect();
                            let mag = clean_exp.parse::<i64>().unwrap_or(i64::MAX / 2);
                            bin_exp = if neg { -mag } else { mag };
                            is_hex_float = true;
                        }
                    }
                    if is_hex_float {
                        let hashes = self.take_hashes();
                        let dec = hex_float_to_decimal(&digits, &frac, bin_exp);
                        return Ok(match hashes {
                            0 => Tok::Float(dec),
                            1 => Tok::Prim(PrimLit::Float(dec)),
                            _ => Tok::Prim(PrimLit::Double(dec)),
                        });
                    }
                }
                let hashes = self.take_hashes();
                let value = to_decimal(&digits, r);
                return Ok(match hashes {
                    0 => Tok::Int(value),
                    1 => Tok::Prim(self.take_extended_int_lit(value)),
                    _ => Tok::Prim(PrimLit::Word(value)),
                });
            }
        }
        let mut text = self.take_digits();
        let mut is_float = false;
        if self.peek(0) == Some('.') && self.peek(1).is_some_and(|c| c.is_ascii_digit()) {
            self.bump();
            text.push('.');
            text.push_str(&self.take_digits());
            is_float = true;
        }
        if matches!(self.peek(0), Some('e' | 'E')) {
            let exp_ok = match self.peek(1) {
                Some('+' | '-') => self.peek(2).is_some_and(|c| c.is_ascii_digit()),
                Some(c) => c.is_ascii_digit(),
                None => false,
            };
            if exp_ok {
                self.bump();
                text.push('e');
                if matches!(self.peek(0), Some('+' | '-')) {
                    text.push(self.bump());
                }
                text.push_str(&self.take_digits());
                is_float = true;
            }
        }
        let hashes = self.take_hashes();
        if text.contains('_') {
            self.numeric_separator.get_or_insert(loc);
        }
        let clean: String = text.chars().filter(|c| *c != '_').collect();
        Ok(match (is_float, hashes) {
            (false, 0) => Tok::Int(clean),
            (false, 1) => Tok::Prim(self.take_extended_int_lit(clean)),
            (false, _) => Tok::Prim(PrimLit::Word(clean)),
            (true, 0) => Tok::Float(clean),
            (true, 1) => Tok::Prim(PrimLit::Float(clean)),
            (true, _) => Tok::Prim(PrimLit::Double(clean)),
        })
    }

    fn take_extended_int_lit(&mut self, value: String) -> PrimLit {
        if !self.extended_literals {
            return PrimLit::Int(value);
        }
        let suffixes: &[(&str, fn(String) -> PrimLit)] = &[
            ("Word64", PrimLit::Word64),
            ("Word32", PrimLit::Word32),
            ("Word16", PrimLit::Word16),
            ("Word8", PrimLit::Word8),
            ("Word", PrimLit::Word),
            ("Int64", PrimLit::Int64),
            ("Int32", PrimLit::Int32),
            ("Int16", PrimLit::Int16),
            ("Int8", PrimLit::Int8),
            ("Int", PrimLit::Int),
        ];
        for &(suf, ctor) in suffixes {
            let len = suf.len();
            if suf.chars().enumerate().all(|(i, ch)| self.peek(i) == Some(ch))
                && !self.peek(len).is_some_and(|c| c.is_alphanumeric() || c == '_' || c == '\'' || c == '#')
            {
                for _ in 0..len {
                    self.bump();
                }
                return ctor(value);
            }
        }
        PrimLit::Int(value)
    }

    fn lex_string(&mut self) -> Result<Tok, LexError> {
        self.bump();
        let mut out = String::new();
        loop {
            match self.peek(0) {
                None | Some('\n') => return Err(self.error("lexical error in string/character literal")),
                Some('"') => {
                    self.bump();
                    break;
                }
                Some('\\') => {
                    if self.peek(1).is_some_and(|c| c.is_whitespace()) {
                        // string gap
                        self.bump();
                        while self.peek(0).is_some_and(|c| c.is_whitespace()) {
                            self.bump();
                        }
                        if self.peek(0) != Some('\\') {
                            return Err(self.error("lexical error in string gap"));
                        }
                        self.bump();
                        continue;
                    }
                    self.bump();
                    if let Some(c) = self.escape()? {
                        out.push(c);
                    }
                }
                Some(_) => out.push(self.bump()),
            }
        }
        if self.take_hashes() > 0 {
            return Ok(Tok::Prim(PrimLit::Str(out)));
        }
        Ok(Tok::Str(out))
    }

    /// Lexes a GHC 9.12 `MultilineStrings` literal (`""" ... """`, GHC Proposal #569).
    fn lex_multiline_string(&mut self) -> Result<Tok, LexError> {
        let (start_line, start_col) = (self.line, self.col);
        // Consume opening `"""`.
        self.bump();
        self.bump();
        self.bump();

        // Step 1: Scan raw contents until unescaped `"""`, collapsing string gaps (`\ <ws>+ \`)
        // first while preserving all other escapes (`\"`, `\\`, `\&`, `\^X`, ...) verbatim so
        // indentation stripping sees them before escape interpretation.
        let mut raw = String::new();
        loop {
            match self.peek(0) {
                None => return Err(self.error("lexical error in string/character literal")),
                Some('"') if self.peek(1) == Some('"') && self.peek(2) == Some('"') => {
                    self.bump();
                    self.bump();
                    self.bump();
                    break;
                }
                Some('\\') => {
                    if self.peek(1).is_some_and(|c| c.is_whitespace()) {
                        self.bump();
                        while self.peek(0).is_some_and(|c| c.is_whitespace()) {
                            self.bump();
                        }
                        if self.peek(0) != Some('\\') {
                            return Err(self.error("lexical error in string gap"));
                        }
                        self.bump();
                        continue;
                    }
                    raw.push(self.bump());
                    let Some(esc_ch) = self.peek(0) else {
                        return Err(self.error("lexical error in escape"));
                    };
                    raw.push(self.bump());
                    // `\^X` can have `X == '\\'`, which must be consumed with the control escape.
                    if esc_ch == '^' {
                        let Some(_) = self.peek(0) else {
                            return Err(self.error("lexical error in escape"));
                        };
                        raw.push(self.bump());
                    }
                }
                Some(_) => raw.push(self.bump()),
            }
        }

        // Step 2: Split on `\r\n`, `\n`, and `\r`.
        let mut lines: Vec<String> = Vec::new();
        let mut cur = String::new();
        let raw_chars: Vec<char> = raw.chars().collect();
        let mut idx = 0;
        while idx < raw_chars.len() {
            match raw_chars[idx] {
                '\r' => {
                    lines.push(std::mem::take(&mut cur));
                    idx += 1;
                    if raw_chars.get(idx) == Some(&'\n') {
                        idx += 1;
                    }
                }
                '\n' => {
                    lines.push(std::mem::take(&mut cur));
                    idx += 1;
                }
                c => {
                    cur.push(c);
                    idx += 1;
                }
            }
        }
        lines.push(cur);

        // Step 3 & 4: On lines after the first, expand leading tabs to 8-column stops and clear
        // lines consisting only of ASCII spaces/tabs.
        for line in lines.iter_mut().skip(1) {
            let mut expanded = String::new();
            let mut col = 0usize;
            let mut chars = line.chars().peekable();
            while let Some(&ch) = chars.peek() {
                if ch == ' ' {
                    expanded.push(' ');
                    col += 1;
                    chars.next();
                } else if ch == '\t' {
                    let spaces = 8 - (col % 8);
                    for _ in 0..spaces {
                        expanded.push(' ');
                    }
                    col += spaces;
                    chars.next();
                } else {
                    break;
                }
            }
            if chars.peek().is_none() {
                line.clear();
            } else {
                expanded.extend(chars);
                *line = expanded;
            }
        }

        // Step 5: Compute common leading space indentation across non-empty lines after line 0
        // and strip it.
        let min_indent = lines
            .iter()
            .skip(1)
            .filter(|l| !l.is_empty())
            .map(|l| l.bytes().take_while(|&b| b == b' ').count())
            .min()
            .unwrap_or(0);
        if min_indent > 0 {
            for line in lines.iter_mut().skip(1) {
                if !line.is_empty() {
                    line.drain(..min_indent);
                }
            }
        }

        // Step 6: Strip leading newline if the opening `"""` was immediately followed by a newline.
        if lines.len() > 1 && lines[0].is_empty() {
            lines.remove(0);
        }

        // Step 7: Strip trailing newline if the closing `"""` was on an otherwise empty/ws line.
        if lines.len() > 1 && lines.last().is_some_and(String::is_empty) {
            lines.pop();
        }

        // Step 8: Join with `\n` and interpret Haskell string escape sequences.
        let joined = lines.join("\n");
        let mut sub = Lexer::new(joined.chars().collect(), false, false);
        sub.line = start_line;
        sub.col = start_col;
        let mut out = String::with_capacity(joined.len());
        while let Some(ch) = sub.peek(0) {
            if ch == '\\' {
                sub.bump();
                if let Some(c) = sub.escape()? {
                    out.push(c);
                }
            } else {
                out.push(sub.bump());
            }
        }
        Ok(Tok::Str(out))
    }

    /// Recognises a quasi-quotation `[quoter|body|]` as a single token so that multiline bodies
    /// preserve exact line numbers and keep `first_on_line = false` for tokens following `|]` on
    /// the closing line.
    fn try_lex_quasiquote(&mut self) -> Option<Tok> {
        let mut k = self.pos + 1;
        loop {
            let start = k;
            while k < self.chars.len() && is_ident_char(self.chars[k]) {
                k += 1;
            }
            if k > start && self.chars.get(k) == Some(&'.') && self.chars[start].is_uppercase() {
                k += 1;
                continue;
            }
            break;
        }
        let quoter: String = self.chars[self.pos + 1..k].iter().collect();
        let last = quoter.rsplit('.').next().unwrap_or("");
        let is_var = last.chars().next().is_some_and(|ch| ch.is_lowercase() || ch == '_');
        let th_quote = self.th_quotes && matches!(quoter.as_str(), "e" | "d" | "t" | "p");
        if !is_var || th_quote || self.chars.get(k) != Some(&'|') {
            return None;
        }
        let body_start = k + 1;
        let mut e = body_start;
        while e + 1 < self.chars.len() && !(self.chars[e] == '|' && self.chars[e + 1] == ']') {
            e += 1;
        }
        if e + 1 >= self.chars.len() {
            return None;
        }
        while self.pos < body_start {
            self.bump();
        }
        let mut body = String::with_capacity(e - body_start);
        while self.pos < e {
            body.push(self.bump());
        }
        // Consume closing `|]`.
        self.bump();
        self.bump();
        Some(Tok::QuasiQuote(quoter, body))
    }

    fn lex_char(&mut self) -> Result<Tok, LexError> {
        self.bump();
        let c = match self.peek(0) {
            Some('\\') => {
                self.bump();
                match self.escape()? {
                    Some(c) => c,
                    None => return Err(self.error("lexical error in character literal")),
                }
            }
            Some(c) if c != '\'' && c != '\n' => self.bump(),
            _ => return Err(self.error("lexical error in character literal")),
        };
        if self.peek(0) == Some('\'') {
            self.bump();
            if self.take_hashes() > 0 {
                return Ok(Tok::Prim(PrimLit::Char(c)));
            }
            Ok(Tok::Char(c))
        } else {
            Err(self.error("lexical error in character literal"))
        }
    }

    /// Reads an escape after the backslash. `None` is the empty escape `\&`.
    fn escape(&mut self) -> Result<Option<char>, LexError> {
        let Some(c) = self.peek(0) else {
            return Err(self.error("lexical error in escape"));
        };
        let simple = match c {
            'a' => Some('\x07'),
            'b' => Some('\x08'),
            'f' => Some('\x0c'),
            'n' => Some('\n'),
            'r' => Some('\r'),
            't' => Some('\t'),
            'v' => Some('\x0b'),
            '\\' | '"' | '\'' => Some(c),
            _ => None,
        };
        if let Some(ch) = simple {
            self.bump();
            return Ok(Some(ch));
        }
        if c == '&' {
            self.bump();
            return Ok(None);
        }
        if c == '^' {
            self.bump();
            let Some(ctl) = self.peek(0) else {
                return Err(self.error("lexical error in escape"));
            };
            if !(('@'..='_').contains(&ctl)) {
                return Err(self.error("lexical error in escape"));
            }
            self.bump();
            return Ok(Some(char::from_u32(ctl as u32 - 64).expect("control char")));
        }
        if c.is_ascii_digit() {
            let digits = self.take_while(|c| c.is_ascii_digit());
            return Ok(Some(code_char(&digits, 10, self)?));
        }
        if c == 'x' {
            self.bump();
            let digits = self.take_while(|c| c.is_ascii_hexdigit());
            if digits.is_empty() {
                return Err(self.error("lexical error in escape"));
            }
            return Ok(Some(code_char(&digits, 16, self)?));
        }
        if c == 'o' {
            self.bump();
            let digits = self.take_while(|c| c.is_digit(8));
            if digits.is_empty() {
                return Err(self.error("lexical error in escape"));
            }
            return Ok(Some(code_char(&digits, 8, self)?));
        }
        // ASCII control names: prefer the longest match.
        let mut best: Option<(&str, u32)> = None;
        for (name, code) in ASCII_ESCAPES {
            let matches = name
                .chars()
                .enumerate()
                .all(|(i, nc)| self.peek(i) == Some(nc));
            if matches && best.is_none_or(|(b, _)| name.len() > b.len()) {
                best = Some((name, *code));
            }
        }
        if let Some((name, code)) = best {
            for _ in 0..name.len() {
                self.bump();
            }
            return Ok(Some(char::from_u32(code).expect("ascii")));
        }
        Err(self.error("lexical error in escape"))
    }
}

fn code_char(digits: &str, radix: u32, lx: &Lexer) -> Result<char, LexError> {
    let decimal = to_decimal(digits, radix);
    let value: u32 = decimal.parse().unwrap_or(u32::MAX);
    char_of_code(value).ok_or_else(|| lx.error("numeric escape sequence out of range"))
}

/// Where a surrogate code point (U+D800..U+DFFF) is kept in a literal's text: a Rust `char`
/// cannot hold one, so the first 2048 code points of plane 15 (private use, U+F0000..U+F07FF)
/// stand for them, and the back ends map them back (`char_code`) when they build a `Char`.
const SURROGATE_HOME: u32 = 0xF0000;

/// The character standing for a code point in a literal (see `SURROGATE_HOME`).
pub fn char_of_code(v: u32) -> Option<char> {
    if (0xD800..=0xDFFF).contains(&v) {
        return char::from_u32(v - 0xD800 + SURROGATE_HOME);
    }
    char::from_u32(v)
}

/// The code point a literal's character stands for (surrogates included).
pub fn char_code(c: char) -> u32 {
    let v = c as u32;
    if (SURROGATE_HOME..SURROGATE_HOME + 0x800).contains(&v) {
        v - SURROGATE_HOME + 0xD800
    } else {
        v
    }
}

/// Converts a hexadecimal floating-point literal (`int.frac * 2^bin_exp`) to a decimal
/// (or scientific notation) string accepted by `ratio_parts` and `str::parse::<f64>`.
fn hex_float_to_decimal(int_hex: &str, frac_hex: &str, bin_exp: i64) -> String {
    const BASE: u64 = 1_000_000_000;
    let frac_clean: String = frac_hex.chars().filter(|c| *c != '_').collect();
    let mut limbs: Vec<u64> = vec![0];
    for ch in int_hex.chars().chain(frac_clean.chars()).filter(|c| *c != '_') {
        let mut carry = ch.to_digit(16).unwrap_or(0) as u64;
        for limb in limbs.iter_mut() {
            let v = *limb * 16 + carry;
            *limb = v % BASE;
            carry = v / BASE;
        }
        while carry > 0 {
            limbs.push(carry % BASE);
            carry /= BASE;
        }
    }
    if limbs.iter().all(|&l| l == 0) {
        return "0.0".to_string();
    }
    let e = bin_exp.saturating_sub(4 * frac_clean.len() as i64);
    let mul_limbs = |limbs: &mut Vec<u64>, factor: u64| {
        let mut carry = 0u64;
        for limb in limbs.iter_mut() {
            let v = *limb * factor + carry;
            *limb = v % BASE;
            carry = v / BASE;
        }
        while carry > 0 {
            limbs.push(carry % BASE);
            carry /= BASE;
        }
    };
    let format_limbs = |limbs: &[u64]| -> String {
        let mut out = String::new();
        for (i, limb) in limbs.iter().rev().enumerate() {
            if i == 0 {
                out.push_str(&limb.to_string());
            } else {
                out.push_str(&format!("{limb:09}"));
            }
        }
        out
    };
    if e >= 0 {
        if e > 4096 {
            // Exceeds Double::MAX (~2^1024); preserve overflow behavior without allocating huge limbs.
            return "1e10000".to_string();
        }
        let mut rem = e as u32;
        while rem > 0 {
            let chunk = rem.min(29);
            mul_limbs(&mut limbs, 1u64 << chunk);
            rem -= chunk;
        }
        format!("{}.0", format_limbs(&limbs))
    } else {
        let k = (-e) as u64;
        if k > 4096 {
            // Below smallest Double subnormal (2^-1074); preserve underflow behavior.
            return "0.0".to_string();
        }
        let mut rem = k as u32;
        while rem > 0 {
            let chunk = rem.min(9);
            mul_limbs(&mut limbs, 5u64.pow(chunk));
            rem -= chunk;
        }
        format!("{}e-{k}", format_limbs(&limbs))
    }
}

/// Converts digits in `radix` to a decimal string without any width limit.
pub fn to_decimal(digits: &str, radix: u32) -> String {
    const BASE: u64 = 1_000_000_000;
    let mut limbs: Vec<u64> = vec![0];
    for ch in digits.chars().filter(|c| *c != '_') {
        let mut carry = ch.to_digit(radix).unwrap_or(0) as u64;
        for limb in limbs.iter_mut() {
            let v = *limb * radix as u64 + carry;
            *limb = v % BASE;
            carry = v / BASE;
        }
        while carry > 0 {
            limbs.push(carry % BASE);
            carry /= BASE;
        }
    }
    let mut out = String::new();
    for (i, limb) in limbs.iter().rev().enumerate() {
        if i == 0 {
            out.push_str(&limb.to_string());
        } else {
            out.push_str(&format!("{limb:09}"));
        }
    }
    out
}

/// Strips Haskell `--` line comments (and `{- ... -}` block comments) from a `LANGUAGE` pragma body.
fn strip_language_comments(src: &str) -> String {
    let mut out = String::with_capacity(src.len());
    let chars: Vec<char> = src.chars().collect();
    let mut i = 0;
    while i < chars.len() {
        if chars[i] == '-' && chars.get(i + 1) == Some(&'-') {
            while i < chars.len() && chars[i] != '\n' {
                i += 1;
            }
            continue;
        }
        if chars[i] == '{' && chars.get(i + 1) == Some(&'-') {
            let mut depth = 1usize;
            i += 2;
            while i < chars.len() && depth > 0 {
                if chars[i] == '{' && chars.get(i + 1) == Some(&'-') {
                    depth += 1;
                    i += 2;
                } else if chars[i] == '-' && chars.get(i + 1) == Some(&'}') {
                    depth -= 1;
                    i += 2;
                } else {
                    i += 1;
                }
            }
            out.push(' ');
            continue;
        }
        out.push(chars[i]);
        i += 1;
    }
    out.trim().to_string()
}
