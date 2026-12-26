//! The C preprocessor as GHC uses it for Haskell sources (traditional mode): conditionals,
//! object-like and function-like macros, `##` pasting, and `#include`. Directive lines and
//! inactive lines become empty lines so that source positions are preserved.

use std::collections::HashMap;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug)]
enum Macro {
    Object(String),
    Function(Vec<String>, String),
}

/// Predefined macros, as GHC 9.12 on x86-64 Linux defines them. Word sizes
/// (`WORD_SIZE_IN_BITS`, `SIZEOF_HSWORD`, ...) are not among them: they come from `MachDeps.h`,
/// and code that tests them without including it (bytestring-strict-builder) takes the
/// `< 64` branch under GHC.
const PREDEFINED: &[(&str, &str)] = &[
    ("linux_HOST_OS", "1"),
    ("x86_64_HOST_ARCH", "1"),
    ("linux_BUILD_OS", "1"),
    ("x86_64_BUILD_ARCH", "1"),
    ("__LINE__", "0"),
];

fn predefined_macros() -> impl Iterator<Item = (&'static str, String)> {
    use crate::version::{ghc_compat_int, ghc_compat_parts, GHC_COMPAT_VERSION};

    let [_, _, patch] = ghc_compat_parts();
    let (date, time) = date_and_time();
    [
        ("__DATE__", date),
        ("__TIME__", time),
        ("__GLASGOW_HASKELL__", ghc_compat_int().to_string()),
        ("__GLASGOW_HASKELL_FULL_VERSION__", format!("\"{GHC_COMPAT_VERSION}\"")),
        ("__GLASGOW_HASKELL_PATCHLEVEL1__", patch.to_string()),
        ("__GLASGOW_HASKELL_PATCHLEVEL2__", "0".to_string()),
    ]
    .into_iter()
    .chain(PREDEFINED.iter().map(|&(name, value)| (name, value.to_string())))
}

/// `__DATE__` (`"Dec  9 2026"`) and `__TIME__` (`"14:05:09"`) as C's preprocessor has them (koka's
/// `buildDate = __DATE__`): now, or `SOURCE_DATE_EPOCH` for reproducible builds, in UTC.
fn date_and_time() -> (String, String) {
    let secs = std::env::var("SOURCE_DATE_EPOCH")
        .ok()
        .and_then(|v| v.trim().parse::<i64>().ok())
        .unwrap_or_else(|| {
            std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_secs() as i64).unwrap_or(0)
        });
    let (days, rem) = (secs.div_euclid(86_400), secs.rem_euclid(86_400));
    // Civil date from days since 1970-01-01 (Howard Hinnant's algorithm).
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = doy - (153 * mp + 2) / 5 + 1;
    let month = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = yoe + era * 400 + i64::from(month <= 2);
    const MONTHS: [&str; 12] = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];
    let date = format!("\"{} {:>2} {}\"", MONTHS[(month - 1) as usize], day, year);
    let time = format!("\"{:02}:{:02}:{:02}\"", rem / 3600, rem / 60 % 60, rem % 60);
    (date, time)
}

/// Versions of the boot packages that `MIN_VERSION_<pkg>(a,b,c)` compares against.
const PACKAGE_VERSIONS: &[(&str, [u32; 3])] = &[
    ("base", [4, 21, 0]),
    ("ghc_prim", [0, 13, 0]),
    ("ghc", [9, 12, 2]),
    ("containers", [0, 7, 0]),
    ("bytestring", [0, 12, 2]),
    ("text", [2, 1, 2]),
    ("mtl", [2, 3, 1]),
    ("transformers", [0, 6, 1]),
    ("deepseq", [1, 5, 1]),
    ("array", [0, 5, 8]),
    ("template_haskell", [2, 23, 0]),
    ("stm", [2, 5, 3]),
    ("pretty", [1, 1, 3]),
    ("filepath", [1, 5, 4]),
    ("os_string", [2, 0, 7]),
    ("exceptions", [0, 10, 9]),
    ("binary", [0, 8, 9]),
    ("parsec", [3, 1, 18]),
    ("directory", [1, 3, 9]),
    ("unix", [2, 8, 6]),
    ("time", [1, 14, 0]),
    ("process", [1, 6, 25]),
    ("ghc_boot_th", [9, 12, 2]),
    ("file_io", [0, 1, 5]),
    ("ghc_internal", [9, 1202, 0]),
    ("ghc_bignum", [1, 3, 0]),
];

const DIRECTIVES: &[&str] = &[
    "if", "ifdef", "ifndef", "elif", "else", "endif", "define", "undef", "include", "error", "warning",
    "line", "pragma",
];

pub struct Preprocessor {
    defs: HashMap<String, Macro>,
    include_dirs: Vec<PathBuf>,
    /// The file being read, for `__FILE__`.
    file: String,
    /// The packages in scope and their versions, for `MIN_VERSION_<pkg>` (GHC defines it for the
    /// visible packages); None for the boot packages' table.
    versions: Option<HashMap<String, [u32; 3]>>,
}

/// The bodies of the file-header pragmas (`{-# NAME ... #-}`), as GHC reads options: the pragmas
/// before the first other token, skipping comments and CPP lines. A pragma inside a comment (a
/// Haddock example) or after `module` is not one.
pub fn header_pragmas(src: &str) -> Vec<&str> {
    let src = src.strip_prefix('\u{feff}').unwrap_or(src);
    let mut out = Vec::new();
    let b = src.as_bytes();
    let mut i = 0;
    let is_symbol = |c: u8| b"!#$%&*+./<=>?@\\^|-~:".contains(&c);
    while i < b.len() {
        let c = b[i];
        if c.is_ascii_whitespace() {
            i += 1;
        } else if b[i..].starts_with(b"{-#") {
            let Some(end) = src[i + 3..].find("#-}") else { break };
            out.push(src[i + 3..i + 3 + end].trim());
            i += 3 + end + 3;
        } else if b[i..].starts_with(b"{-") {
            // A block comment; they nest.
            let mut depth = 0;
            while i < b.len() {
                if b[i..].starts_with(b"{-") {
                    depth += 1;
                    i += 2;
                } else if b[i..].starts_with(b"-}") {
                    depth -= 1;
                    i += 2;
                    if depth == 0 {
                        break;
                    }
                } else {
                    i += 1;
                }
            }
        } else if b[i..].starts_with(b"--") {
            let dashes = b[i..].iter().take_while(|&&c| c == b'-').count();
            if b.get(i + dashes).is_some_and(|&c| is_symbol(c)) {
                break; // an operator
            }
            i = src[i..].find('\n').map_or(b.len(), |n| i + n + 1);
        } else if c == b'#' && (i == 0 || b[i - 1] == b'\n') {
            // A CPP directive or `#!` line.
            i = src[i..].find('\n').map_or(b.len(), |n| i + n + 1);
        } else {
            break;
        }
    }
    out
}

/// Whether a source needs the preprocessor: the `CPP` extension is on by flag or pragma.
pub fn wants_cpp(src: &str, flags: &[String]) -> bool {
    if flags.iter().any(|f| f == "-cpp" || f == "-XCPP") {
        return true;
    }
    header_pragmas(src).into_iter().any(|body| {
        let mut words = body.split(|c: char| c.is_whitespace() || c == ',');
        match words.next() {
            Some(w) if w.eq_ignore_ascii_case("LANGUAGE") => words.any(|w| w == "CPP"),
            // `{-# OPTIONS_GHC -cpp #-}` (or `-XCPP`) turns it on too.
            Some(w) if w.eq_ignore_ascii_case("OPTIONS_GHC") || w.eq_ignore_ascii_case("OPTIONS") => {
                words.any(|w| w == "-cpp" || w == "-XCPP")
            }
            _ => false,
        }
    })
}

impl Preprocessor {
    pub fn new(include_dirs: Vec<PathBuf>) -> Preprocessor {
        let defs = predefined_macros()
            .map(|(k, v)| (k.to_string(), Macro::Object(v)))
            .chain(std::iter::once(("MIN_VERSION_GLASGOW_HASKELL".to_string(), min_version_ghc())))
            .collect();
        Preprocessor { defs, include_dirs, file: String::new(), versions: None }
    }

    /// Defines an object-like macro (`-D`).
    pub fn define_macro(&mut self, name: &str, value: &str) {
        self.defs.insert(name.to_string(), Macro::Object(value.to_string()));
    }

    /// Whether a macro is defined: by `#define` or `-D`, or a `MIN_VERSION_<pkg>` of a known package
    /// (which GHC defines for the packages in scope).
    fn is_defined(&self, name: &str) -> bool {
        self.defs.contains_key(name) || name.strip_prefix("MIN_VERSION_").is_some_and(|p| self.package_version(p).is_some())
    }

    /// Records a package in scope (`-hsc-pkgver=name:1.2.3`): then only those packages have
    /// `MIN_VERSION_` macros.
    pub fn add_package_version(&mut self, name: &str, version: &str) {
        let mut v = [0u32; 3];
        for (k, part) in version.split('.').take(3).enumerate() {
            v[k] = part.parse().unwrap_or(0);
        }
        self.versions.get_or_insert_with(HashMap::new).insert(name.replace('-', "_"), v);
    }

    fn package_version(&self, pkg: &str) -> Option<[u32; 3]> {
        match &self.versions {
            Some(m) => m.get(pkg).copied(),
            None => PACKAGE_VERSIONS.iter().find(|(p, _)| *p == pkg).map(|(_, v)| *v),
        }
    }

    /// Names the file whose text `run` reads next (the expansion of `__FILE__`).
    pub fn set_file(&mut self, file: &str) {
        self.file = file.to_string();
    }

    /// Removes a macro (`-U`).
    pub fn undefine(&mut self, name: &str) {
        self.defs.remove(name);
    }

    /// Runs the preprocessor over a source file's text.
    pub fn run(&mut self, src: &str, dir: &Path) -> Result<String, String> {
        let mut out = String::with_capacity(src.len());
        self.process(src, dir, &mut out, 0)?;
        Ok(out)
    }

    fn process(&mut self, src: &str, dir: &Path, out: &mut String, depth: usize) -> Result<(), String> {
        if depth > 32 {
            return Err("#include nested too deeply".into());
        }
        // (active, branch_taken, enclosing_active) for each open conditional.
        let mut conds: Vec<(bool, bool, bool)> = Vec::new();
        let mut in_c_comment = false;
        let lines: Vec<&str> = src.lines().collect();
        let mut i = 0;
        while i < lines.len() {
            // Lines ending in a backslash continue the directive or line.
            let mut line = lines[i].to_string();
            let mut extra = 0;
            let is_directive = line.trim_start().starts_with('#');
            // A macro call may continue on the following lines, until its parentheses close.
            // Only a backslash that ends a physical line splices (once): the backslash before it
            // in `\\` stays, followed by the next line.
            let mut spliced = lines[i].ends_with('\\');
            // A directive's `/* .. */` comment may also run over the following lines
            // (`#define EVENT_HEAP_INFO_GHC 52 /* (heap_capset,\n max_heap_size, ..) */`).
            while i + extra + 1 < lines.len()
                && (spliced
                    || (is_directive && has_open_block_comment(&line))
                    || (!is_directive && self.open_macro_call(&line)))
            {
                let in_comment = !spliced && is_directive;
                if spliced {
                    line.pop();
                } else {
                    line.push(' ');
                }
                extra += 1;
                spliced = lines[i + extra].ends_with('\\');
                if in_comment {
                    line.push_str(lines[i + extra]);
                } else {
                    // A line comment would swallow the rest of the joined line.
                    line.push_str(strip_line_comment(lines[i + extra]));
                }
            }
            let active = conds.last().map_or(true, |c| c.0);
            let trimmed = line.trim_start();
            // Only `#` followed by a known directive name is a directive; anything else
            // (such as the `#-}` that closes a pragma) is ordinary text.
            let directive_word = trimmed
                .strip_prefix('#')
                .map(|d| split_word(d.trim_start()).0)
                .filter(|w| DIRECTIVES.contains(w));
            if directive_word.is_some() {
                {
                    let directive = trimmed[1..].trim_start();
                    let (word, rest) = split_word(directive);
                    // A directive's C comments are not part of it (`#define N 1 /* why */`).
                    let rest_text = strip_block_comments(rest);
                    let rest = rest_text.as_str();
                    match word {
                        "if" => {
                            let on = active && self.eval_cond(rest)?;
                            conds.push((on, on, active));
                        }
                        "ifdef" => {
                            let on = active && self.is_defined(rest.trim());
                            conds.push((on, on, active));
                        }
                        "ifndef" => {
                            let on = active && !self.is_defined(rest.trim());
                            conds.push((on, on, active));
                        }
                        "elif" => {
                            let (_, taken, enc) = conds.pop().ok_or("#elif without #if")?;
                            let on = enc && !taken && self.eval_cond(rest)?;
                            conds.push((on, taken || on, enc));
                        }
                        "else" => {
                            let (_, taken, enc) = conds.pop().ok_or("#else without #if")?;
                            let on = enc && !taken;
                            conds.push((on, true, enc));
                        }
                        "endif" => {
                            conds.pop().ok_or("#endif without #if")?;
                        }
                        "define" if active => self.define(rest)?,
                        "undef" if active => {
                            self.defs.remove(rest.trim());
                        }
                        "include" if active => {
                            let name = rest.trim().trim_matches(|c| c == '"' || c == '<' || c == '>');
                            let text = self.find_include(name, dir)?;
                            let inner_dir = text.0.parent().unwrap_or(dir).to_path_buf();
                            // A header that only defines macros adds no lines, so the lines of the
                            // source keep their numbers (as GHC's line markers keep them).
                            let mut inner = String::new();
                            let outer_file = std::mem::replace(&mut self.file, text.0.display().to_string());
                            let r = self.process(&text.1, &inner_dir, &mut inner, depth + 1);
                            self.file = outer_file;
                            r?;
                            if inner.lines().any(|l| !l.trim().is_empty()) {
                                out.push_str(&inner);
                            }
                        }
                        "error" if active => return Err(format!("#error {}", rest.trim())),
                        _ => {}
                    }
                    for _ in 0..=extra {
                        out.push('\n');
                    }
                    i += extra + 1;
                    continue;
                }
            }
            if active {
                let stripped = strip_c_comments(&line, &mut in_c_comment);
                // `__LINE__` and `__FILE__` may come from a macro's body, so they are always current.
                self.defs.insert("__LINE__".into(), Macro::Object((i + 1).to_string()));
                if !matches!(self.defs.get("__FILE__"), Some(Macro::Object(f)) if f.len() == self.file.len() + 2) {
                    self.defs.insert("__FILE__".into(), Macro::Object(format!("{:?}", self.file)));
                }
                let expanded = self.expand_line(&stripped, 0)?;
                out.push_str(&expanded);
            }
            out.push('\n');
            for _ in 0..extra {
                out.push('\n');
            }
            i += extra + 1;
        }
        if !conds.is_empty() {
            return Err("unterminated #if".into());
        }
        Ok(())
    }

    fn find_include(&self, name: &str, dir: &Path) -> Result<(PathBuf, String), String> {
        let mut candidates = vec![dir.join(name)];
        candidates.extend(self.include_dirs.iter().map(|d| d.join(name)));
        for c in candidates {
            if let Ok(text) = std::fs::read_to_string(&c) {
                return Ok((c, text));
            }
        }
        Err(format!("{name}: No such file or directory"))
    }

    fn define(&mut self, rest: &str) -> Result<(), String> {
        let rest = rest.trim_start();
        let name_end = rest
            .find(|c: char| !(c.is_alphanumeric() || c == '_'))
            .unwrap_or(rest.len());
        let name = &rest[..name_end];
        if name.is_empty() {
            return Err("macro name missing".into());
        }
        let after = &rest[name_end..];
        if let Some(params_src) = after.strip_prefix('(') {
            let close = params_src.find(')').ok_or("missing ')' in macro parameters")?;
            let params: Vec<String> = params_src[..close]
                .split(',')
                .map(|p| p.trim().to_string())
                .filter(|p| !p.is_empty())
                .collect();
            let body = params_src[close + 1..].trim().to_string();
            self.defs.insert(name.to_string(), Macro::Function(params, body));
        } else {
            self.defs
                .insert(name.to_string(), Macro::Object(after.trim().to_string()));
        }
        Ok(())
    }

    /// Whether a line calls a function-like macro whose argument list is still open.
    fn open_macro_call(&self, line: &str) -> bool {
        let chars: Vec<char> = line.chars().collect();
        let mut i = 0;
        while i < chars.len() {
            if chars[i].is_alphabetic() || chars[i] == '_' {
                let start = i;
                while i < chars.len() && (chars[i].is_alphanumeric() || chars[i] == '_') {
                    i += 1;
                }
                let word: String = chars[start..i].iter().collect();
                if matches!(self.defs.get(&word), Some(Macro::Function(..))) && i < chars.len() && chars[i] == '(' {
                    let rest: String = chars[i..].iter().collect();
                    if paren_depth(&rest) > 0 {
                        return true;
                    }
                }
                continue;
            }
            i += 1;
        }
        false
    }

    /// Expands macros in one source line, leaving string and character literals alone.
    fn expand_line(&self, line: &str, depth: usize) -> Result<String, String> {
        if depth > 16 {
            return Err("macro expansion too deep".into());
        }
        let (out, changed) = self.expand_line_once(line)?;
        if changed && (out.contains("MIN_VERSION_") || self.defs.keys().any(|k| out.contains(k.as_str()))) {
            return self.expand_line(&out, depth + 1);
        }
        Ok(out)
    }

    fn expand_line_once(&self, line: &str) -> Result<(String, bool), String> {
        let chars: Vec<char> = line.chars().collect();
        let mut out = String::with_capacity(line.len());
        let mut i = 0;
        let mut changed = false;
        while i < chars.len() {
            let c = chars[i];
            if c == '"' {
                // Copy a string literal verbatim.
                out.push(c);
                i += 1;
                while i < chars.len() {
                    out.push(chars[i]);
                    if chars[i] == '\\' && i + 1 < chars.len() {
                        out.push(chars[i + 1]);
                        i += 2;
                        continue;
                    }
                    i += 1;
                    if chars[i - 1] == '"' {
                        break;
                    }
                }
                continue;
            }
            if c.is_alphabetic() || c == '_' {
                let start = i;
                while i < chars.len() && (chars[i].is_alphanumeric() || chars[i] == '_' || chars[i] == '\'') {
                    i += 1;
                }
                let word: String = chars[start..i].iter().collect();
                // A prime that closes a name cannot start a literal, so the whole word is the name.
                if let Some(m) = self.defs.get(&word) {
                    match m {
                        Macro::Object(body) => {
                            out.push_str(body);
                            changed = true;
                            continue;
                        }
                        Macro::Function(params, body) => {
                            let mut j = i;
                            while j < chars.len() && chars[j] == ' ' {
                                j += 1;
                            }
                            if j < chars.len() && chars[j] == '(' {
                                let (args, end) = collect_args(&chars, j)?;
                                let replaced = substitute(params, body, &args, &word)?;
                                out.push_str(&replaced);
                                i = end;
                                changed = true;
                                continue;
                            }
                        }
                    }
                }
                if let Some(v) = min_version(&word, &chars, &mut i, &|p| self.package_version(p)) {
                    out.push_str(if v { "1" } else { "0" });
                    changed = true;
                    continue;
                }
                out.push_str(&word);
                continue;
            }
            out.push(c);
            i += 1;
        }
        Ok((out, changed))
    }

    fn resolve_defined(&self, expr: &str) -> String {
        let mut with_defined = String::with_capacity(expr.len());
        let chars: Vec<char> = expr.chars().collect();
        let mut i = 0;
        while i < chars.len() {
            if chars[i].is_alphabetic() || chars[i] == '_' {
                let start = i;
                while i < chars.len() && (chars[i].is_alphanumeric() || chars[i] == '_') {
                    i += 1;
                }
                let word: String = chars[start..i].iter().collect();
                if word == "defined" {
                    let mut j = i;
                    while j < chars.len() && (chars[j] == ' ' || chars[j] == '\t') {
                        j += 1;
                    }
                    let paren = j < chars.len() && chars[j] == '(';
                    if paren {
                        j += 1;
                        while j < chars.len() && (chars[j] == ' ' || chars[j] == '\t') {
                            j += 1;
                        }
                    }
                    let s = j;
                    while j < chars.len() && (chars[j].is_alphanumeric() || chars[j] == '_') {
                        j += 1;
                    }
                    let name: String = chars[s..j].iter().collect();
                    if paren {
                        while j < chars.len() && (chars[j] == ' ' || chars[j] == '\t') {
                            j += 1;
                        }
                        if j < chars.len() && chars[j] == ')' {
                            j += 1;
                        }
                    }
                    with_defined.push_str(if self.is_defined(&name) { " 1 " } else { " 0 " });
                    i = j;
                    continue;
                }
                with_defined.push_str(&word);
                continue;
            }
            with_defined.push(chars[i]);
            i += 1;
        }
        with_defined
    }

    fn eval_cond(&self, expr: &str) -> Result<bool, String> {
        // Resolve `defined X` / `defined(X)` before each macro expansion step so both direct
        // uses and macros expanding to `defined(...)` work without expanding the tested name.
        let mut cur = expr.to_string();
        for depth in 0..=16 {
            cur = self.resolve_defined(&cur);
            let (next, changed) = self.expand_line_once(&cur)?;
            cur = next;
            if !changed {
                break;
            }
            if depth == 16 {
                return Err("macro expansion too deep".into());
            }
        }
        let expanded = self.resolve_defined(&cur);
        let mut p = ExprParser { toks: tokenize(&expanded)?, pos: 0 };
        let v = p.ternary().map_err(|e| format!("{e}: {} (as {})", expr.trim(), expanded.trim()))?;
        if p.pos != p.toks.len() {
            return Err(format!("invalid #if expression: {expr}"));
        }
        Ok(v != 0)
    }
}

fn split_word(s: &str) -> (&str, &str) {
    let end = s
        .find(|c: char| !c.is_alphanumeric() && c != '_')
        .unwrap_or(s.len());
    (&s[..end], &s[end..])
}

/// Collects the comma-separated arguments of a macro call whose `(` is at `open`.
fn collect_args(chars: &[char], open: usize) -> Result<(Vec<String>, usize), String> {
    let mut depth = 0;
    let mut args = Vec::new();
    let mut cur = String::new();
    let mut i = open;
    while i < chars.len() {
        let c = chars[i];
        match c {
            '(' => {
                depth += 1;
                if depth > 1 {
                    cur.push(c);
                }
            }
            ')' => {
                depth -= 1;
                if depth == 0 {
                    args.push(cur.trim().to_string());
                    return Ok((args, i + 1));
                }
                cur.push(c);
            }
            ',' if depth == 1 => {
                args.push(cur.trim().to_string());
                cur.clear();
            }
            // A string literal's commas and parentheses are its own.
            '"' => {
                cur.push(c);
                i += 1;
                while i < chars.len() && chars[i] != '"' && chars[i] != '\n' {
                    if chars[i] == '\\' && i + 1 < chars.len() {
                        cur.push(chars[i]);
                        i += 1;
                    }
                    cur.push(chars[i]);
                    i += 1;
                }
                if i < chars.len() {
                    cur.push(chars[i]);
                }
            }
            _ => cur.push(c),
        }
        i += 1;
    }
    Err("unterminated macro call".into())
}

/// Replaces parameters in a function-like macro body; `##` pastes adjacent tokens.
fn substitute(params: &[String], body: &str, args: &[String], name: &str) -> Result<String, String> {
    if params.len() != args.len() && !(params.is_empty() && args.len() == 1 && args[0].is_empty()) {
        return Err(format!("macro {name} passed {} arguments, but takes {}", args.len(), params.len()));
    }
    let chars: Vec<char> = body.chars().collect();
    let mut out = String::new();
    let mut i = 0;
    while i < chars.len() {
        if chars[i] == '#' && i + 1 < chars.len() && chars[i + 1] == '#' {
            // Token pasting: drop the whitespace around `##`.
            while out.ends_with(' ') {
                out.pop();
            }
            i += 2;
            while i < chars.len() && chars[i] == ' ' {
                i += 1;
            }
            continue;
        }
        if chars[i].is_alphabetic() || chars[i] == '_' {
            let start = i;
            while i < chars.len() && (chars[i].is_alphanumeric() || chars[i] == '_') {
                i += 1;
            }
            let word: String = chars[start..i].iter().collect();
            match params.iter().position(|p| *p == word) {
                Some(k) => out.push_str(&args[k]),
                None => out.push_str(&word),
            }
            continue;
        }
        out.push(chars[i]);
        i += 1;
    }
    Ok(out)
}

/// A line without its `--` comment (a `--` followed by a space or the end of the line).
fn strip_line_comment(line: &str) -> &str {
    let bytes = line.as_bytes();
    let mut i = 0;
    while i + 1 < bytes.len() {
        if bytes[i] == b'-' && bytes[i + 1] == b'-' && (i + 2 == bytes.len() || bytes[i + 2] == b' ') {
            return &line[..i];
        }
        i += 1;
    }
    line
}

/// The number of parentheses left open by a line, ignoring string and character literals.
fn paren_depth(line: &str) -> i64 {
    let chars: Vec<char> = line.chars().collect();
    let mut depth = 0i64;
    let mut i = 0;
    while i < chars.len() {
        match chars[i] {
            '"' => {
                i += 1;
                while i < chars.len() && chars[i] != '"' {
                    if chars[i] == '\\' {
                        i += 1;
                    }
                    i += 1;
                }
            }
            '\'' if i + 2 < chars.len() && chars[i + 2] == '\'' => i += 2,
            '(' => depth += 1,
            ')' => depth -= 1,
            _ => {}
        }
        i += 1;
    }
    depth
}

/// If `chars[open]` (`'`) opens a single-quoted token on this line — not a Haskell prime
/// attached to an identifier, digit, or preceding prime, and closed by an unescaped `'` on the
/// same line — returns the index of the closing `'`.
fn closing_single_quote(chars: &[char], open: usize) -> Option<usize> {
    if open > 0 {
        let prev = chars[open - 1];
        if prev.is_alphanumeric() || prev == '_' || prev == '\'' {
            return None;
        }
    }
    let mut j = open + 1;
    while j < chars.len() {
        if chars[j] == '\\' && j + 1 < chars.len() {
            j += 2;
            continue;
        }
        if chars[j] == '\'' {
            return Some(j);
        }
        j += 1;
    }
    None
}

/// Removes C-style `/* ... */` comments, which may span lines (`in_comment` carries over),
/// leaving string literals and closed single-quoted tokens alone.
fn strip_c_comments(line: &str, in_comment: &mut bool) -> String {
    let chars: Vec<char> = line.chars().collect();
    let mut out = String::with_capacity(line.len());
    let mut i = 0;
    let mut in_string = false;
    while i < chars.len() {
        if *in_comment {
            if chars[i] == '*' && chars.get(i + 1) == Some(&'/') {
                *in_comment = false;
                i += 2;
            } else {
                i += 1;
            }
            continue;
        }
        if in_string {
            out.push(chars[i]);
            if chars[i] == '\\' && i + 1 < chars.len() {
                out.push(chars[i + 1]);
                i += 2;
                continue;
            }
            if chars[i] == '"' {
                in_string = false;
            }
            i += 1;
            continue;
        }
        if chars[i] == '"' {
            in_string = true;
            out.push('"');
            i += 1;
        } else if chars[i] == '\'' {
            if let Some(end) = closing_single_quote(&chars, i) {
                for &ch in &chars[i..=end] {
                    out.push(ch);
                }
                i = end + 1;
            } else {
                out.push('\'');
                i += 1;
            }
        } else if chars[i] == '/' && chars.get(i + 1) == Some(&'*') {
            *in_comment = true;
            i += 2;
        } else {
            out.push(chars[i]);
            i += 1;
        }
    }
    out
}

/// `MIN_VERSION_pkg(a,b,c)`: whether the boot package version is at least a.b.c.
fn min_version(word: &str, chars: &[char], i: &mut usize, version_of: &dyn Fn(&str) -> Option<[u32; 3]>) -> Option<bool> {
    let pkg = word.strip_prefix("MIN_VERSION_")?;
    let version = version_of(pkg)?;
    let mut j = *i;
    // White space may come between the name and its arguments, as with any function-like macro.
    while j < chars.len() && (chars[j] == ' ' || chars[j] == '\t') {
        j += 1;
    }
    if j >= chars.len() || chars[j] != '(' {
        return None;
    }
    let (args, end) = collect_args(chars, j).ok()?;
    j = end;
    let want: Vec<u32> = args.iter().map(|a| a.parse().unwrap_or(0)).collect();
    *i = j;
    let mut ok = true;
    for k in 0..3 {
        let w = want.get(k).copied().unwrap_or(0);
        if version[k] != w {
            ok = version[k] > w;
            break;
        }
    }
    Some(ok)
}

// ----- #if expressions --------------------------------------------------------------

#[derive(Clone, Debug, PartialEq)]
enum Tk {
    Num(i64),
    Op(String),
}

fn tokenize(s: &str) -> Result<Vec<Tk>, String> {
    let chars: Vec<char> = s.chars().collect();
    let mut out = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        if c.is_whitespace() {
            i += 1;
        } else if c.is_ascii_digit() {
            let start = i;
            while i < chars.len() && (chars[i].is_alphanumeric()) {
                i += 1;
            }
            let text: String = chars[start..i].iter().collect();
            let text = text.trim_end_matches(|c: char| c == 'L' || c == 'U' || c == 'l' || c == 'u');
            let v = if let Some(h) = text.strip_prefix("0x").or_else(|| text.strip_prefix("0X")) {
                i64::from_str_radix(h, 16)
            } else {
                text.parse::<i64>()
            };
            out.push(Tk::Num(v.map_err(|_| format!("bad number {text} in #if"))?));
        } else if c.is_alphabetic() || c == '_' {
            // Identifiers that survived expansion are zero, as in cpp.
            while i < chars.len() && (chars[i].is_alphanumeric() || chars[i] == '_') {
                i += 1;
            }
            out.push(Tk::Num(0));
        } else {
            let two: String = chars[i..(i + 2).min(chars.len())].iter().collect();
            if ["&&", "||", "==", "!=", "<=", ">=", "<<", ">>"].contains(&two.as_str()) {
                out.push(Tk::Op(two));
                i += 2;
            } else {
                out.push(Tk::Op(c.to_string()));
                i += 1;
            }
        }
    }
    Ok(out)
}

struct ExprParser {
    toks: Vec<Tk>,
    pos: usize,
}

impl ExprParser {
    fn peek_op(&self) -> Option<&str> {
        match self.toks.get(self.pos) {
            Some(Tk::Op(o)) => Some(o.as_str()),
            _ => None,
        }
    }

    fn ternary(&mut self) -> Result<i64, String> {
        let c = self.binary(0)?;
        if self.peek_op() == Some("?") {
            self.pos += 1;
            let a = self.ternary()?;
            if self.peek_op() != Some(":") {
                return Err("expected ':' in #if".into());
            }
            self.pos += 1;
            let b = self.ternary()?;
            return Ok(if c != 0 { a } else { b });
        }
        Ok(c)
    }

    fn binary(&mut self, min_prec: u8) -> Result<i64, String> {
        let mut lhs = self.unary()?;
        loop {
            let Some(op) = self.peek_op().map(str::to_string) else { break };
            let prec = match op.as_str() {
                "||" => 1,
                "&&" => 2,
                "|" => 3,
                "^" => 4,
                "&" => 5,
                "==" | "!=" => 6,
                "<" | ">" | "<=" | ">=" => 7,
                "<<" | ">>" => 8,
                "+" | "-" => 9,
                "*" | "/" | "%" => 10,
                _ => break,
            };
            if prec < min_prec.max(1) {
                break;
            }
            self.pos += 1;
            let rhs = self.binary(prec + 1)?;
            lhs = match op.as_str() {
                "||" => ((lhs != 0) || (rhs != 0)) as i64,
                "&&" => ((lhs != 0) && (rhs != 0)) as i64,
                "|" => lhs | rhs,
                "^" => lhs ^ rhs,
                "&" => lhs & rhs,
                "==" => (lhs == rhs) as i64,
                "!=" => (lhs != rhs) as i64,
                "<" => (lhs < rhs) as i64,
                ">" => (lhs > rhs) as i64,
                "<=" => (lhs <= rhs) as i64,
                ">=" => (lhs >= rhs) as i64,
                "<<" => lhs.wrapping_shl(rhs as u32),
                ">>" => lhs.wrapping_shr(rhs as u32),
                "+" => lhs.wrapping_add(rhs),
                "-" => lhs.wrapping_sub(rhs),
                "*" => lhs.wrapping_mul(rhs),
                "/" | "%" if rhs == 0 => return Err("division by zero in #if".into()),
                "/" => lhs / rhs,
                _ => lhs % rhs,
            };
        }
        Ok(lhs)
    }

    fn unary(&mut self) -> Result<i64, String> {
        match self.toks.get(self.pos).cloned() {
            Some(Tk::Num(n)) => {
                self.pos += 1;
                Ok(n)
            }
            Some(Tk::Op(o)) if o == "!" => {
                self.pos += 1;
                Ok((self.unary()? == 0) as i64)
            }
            Some(Tk::Op(o)) if o == "-" => {
                self.pos += 1;
                Ok(-self.unary()?)
            }
            Some(Tk::Op(o)) if o == "+" => {
                self.pos += 1;
                self.unary()
            }
            Some(Tk::Op(o)) if o == "(" => {
                self.pos += 1;
                let v = self.ternary()?;
                if self.peek_op() != Some(")") {
                    return Err("missing ')' in #if".into());
                }
                self.pos += 1;
                Ok(v)
            }
            _ => Err("invalid #if expression".into()),
        }
    }
}

/// `MIN_VERSION_GLASGOW_HASKELL(ma,mi,pl1,pl2)`, as GHC's ghcversion.h defines it.
fn min_version_ghc() -> Macro {
    let params = ["ma", "mi", "pl1", "pl2"].map(String::from).to_vec();
    Macro::Function(params, MIN_VERSION_GHC_BODY.to_string())
}

const MIN_VERSION_GHC_BODY: &str = "( ((ma)*100+(mi)) < __GLASGOW_HASKELL__ || ((ma)*100+(mi)) == __GLASGOW_HASKELL__ && (pl1) < __GLASGOW_HASKELL_PATCHLEVEL1__ || ((ma)*100+(mi)) == __GLASGOW_HASKELL__ && (pl1) == __GLASGOW_HASKELL_PATCHLEVEL1__ && (pl2) <= __GLASGOW_HASKELL_PATCHLEVEL2__ )";

/// Used by `MIN_VERSION_*` tests: the table entry for a package, if known.
pub fn package_version(pkg: &str) -> Option<[u32; 3]> {
    PACKAGE_VERSIONS.iter().find(|(p, _)| *p == pkg).map(|(_, v)| *v)
}

/// The C definitions of the predefined macros and `MIN_VERSION_<pkg>` macros, for C code that
/// Haskell tools generate (hsc2hs): as cabal's `cabal_macros.h` and GHC define them.
pub fn c_macro_definitions() -> String {
    let mut out = String::new();
    for (k, v) in predefined_macros() {
        if k != "__LINE__" {
            out.push_str(&format!("#ifndef {k}\n#define {k} {v}\n#endif\n"));
        }
    }
    out.push_str(&format!("#ifndef MIN_VERSION_GLASGOW_HASKELL\n#define MIN_VERSION_GLASGOW_HASKELL(ma,mi,pl1,pl2) {MIN_VERSION_GHC_BODY}\n#endif\n"));
    for (p, [a, b, c]) in PACKAGE_VERSIONS {
        out.push_str(&format!(
            "#define MIN_VERSION_{p}(x,y,z) ((x)<{a} || ((x)=={a} && ((y)<{b} || ((y)=={b} && (z)<={c}))))\n"
        ));
    }
    out
}

/// Whether a directive line opens a `/* .. */` comment that it does not close (string
/// literals do not count: `#define GLOB "src/*.hs"`).
fn has_open_block_comment(s: &str) -> bool {
    let mut in_comment = false;
    strip_c_comments_quoted(s, &mut in_comment);
    in_comment
}

/// Tracks whether a directive line leaves a `/* .. */` comment open, skipping string literals
/// and closed single-quoted tokens (while leaving Haskell primes alone).
fn strip_c_comments_quoted(line: &str, in_comment: &mut bool) {
    let chars: Vec<char> = line.chars().collect();
    let mut i = 0;
    let mut quote: Option<char> = None;
    while i < chars.len() {
        let c = chars[i];
        if *in_comment {
            if c == '*' && chars.get(i + 1) == Some(&'/') {
                *in_comment = false;
                i += 2;
            } else {
                i += 1;
            }
        } else if let Some(q) = quote {
            if c == '\\' {
                i += 2;
                continue;
            }
            if c == q {
                quote = None;
            }
            i += 1;
        } else if c == '"' {
            quote = Some(c);
            i += 1;
        } else if c == '\'' {
            if let Some(end) = closing_single_quote(&chars, i) {
                i = end + 1;
            } else {
                i += 1;
            }
        } else if c == '/' && chars.get(i + 1) == Some(&'*') {
            *in_comment = true;
            i += 2;
        } else {
            i += 1;
        }
    }
}

/// A directive's text without its `/* .. */` comments (each one is a space, as in C); string
/// literals and closed single-quoted tokens are kept whole (Haskell primes like `x'` are not
/// treated as quotes) (`#define GLOB "src/*.hs"`).
fn strip_block_comments(s: &str) -> String {
    let chars: Vec<char> = s.chars().collect();
    let mut out = String::with_capacity(s.len());
    let mut i = 0;
    let mut quote: Option<char> = None;
    while i < chars.len() {
        let c = chars[i];
        if let Some(q) = quote {
            out.push(c);
            if c == '\\' && i + 1 < chars.len() {
                out.push(chars[i + 1]);
                i += 2;
                continue;
            }
            if c == q {
                quote = None;
            }
            i += 1;
        } else if c == '"' {
            quote = Some(c);
            out.push(c);
            i += 1;
        } else if c == '\'' {
            if let Some(end) = closing_single_quote(&chars, i) {
                for &ch in &chars[i..=end] {
                    out.push(ch);
                }
                i = end + 1;
            } else {
                out.push(c);
                i += 1;
            }
        } else if c == '/' && chars.get(i + 1) == Some(&'*') {
            out.push(' ');
            let rest: String = chars[i + 2..].iter().collect();
            match rest.find("*/") {
                Some(end) => i += 2 + rest[..end].chars().count() + 2,
                None => break,
            }
        } else {
            out.push(c);
            i += 1;
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn header_pragmas_skip_comments_and_stop_at_the_module() {
        let src = "#!/usr/bin/env runghc\n-- | Docs: café\n{- a {- nested -} comment {-# LANGUAGE CPP #-} -}\n\
                   {-# LANGUAGE GADTs #-}\n{-# OPTIONS_GHC -Wall #-}\n\
                   -- > {-# OPTIONS_GHC -F -pgmF she #-}\nmodule M where\n{-# LANGUAGE CPP #-}\n";
        assert_eq!(header_pragmas(src), vec!["LANGUAGE GADTs", "OPTIONS_GHC -Wall"]);
        assert!(!wants_cpp(src, &[]));
        assert!(wants_cpp("{-# OPTIONS_GHC -cpp #-}\nmodule M where\n", &[]));
        assert!(wants_cpp("-- c\n{-# LANGUAGE GADTs, CPP #-}\n", &[]));
        assert!(wants_cpp("\u{feff}{-# LANGUAGE CPP #-}\n", &[]));
    }

    #[test]
    fn strip_c_comments_ignores_single_quoted_slash_star_and_preserves_primes() {
        // kdl-hs / hooky: `'/*'` and `'*/'` in a Haskell grammar comment must not open a C comment.
        let src = "\
-- multi-line-comment := '/*' commented-block
kept = 42
--     '*/' | (multi-line-comment | '*' | '/' | [^*/]+) commented-block
";
        let mut pp = Preprocessor::new(Vec::new());
        let out = pp.run(src, Path::new(".")).unwrap();
        assert_eq!(out, src);

        // Haskell primes (`x'`, `x''`) and unclosed DataKinds ticks (`'Just`) do not suppress real C comments.
        let mut in_comment = false;
        assert_eq!(strip_c_comments("x' = /* drop */ y'", &mut in_comment), "x' =  y'");
        assert!(!in_comment);
        assert_eq!(strip_c_comments("x'' = /* drop */ 1", &mut in_comment), "x'' =  1");
        assert!(!in_comment);
        assert_eq!(strip_c_comments("f :: Proxy 'Just /* drop */", &mut in_comment), "f :: Proxy 'Just ");
        assert!(!in_comment);
        // Escaped single quotes before a real C comment close the literal properly.
        assert_eq!(strip_c_comments("q = '\\'' /* drop */", &mut in_comment), "q = '\\'' ");
        assert!(!in_comment);
        // Multi-line real C comments still strip lines, ignoring `'/*'` inside the active comment.
        assert_eq!(strip_c_comments("a /* open", &mut in_comment), "a ");
        assert!(in_comment);
        assert_eq!(strip_c_comments("  '/*' still comment", &mut in_comment), "");
        assert!(in_comment);
        assert_eq!(strip_c_comments("  close */ b", &mut in_comment), " b");
        assert!(!in_comment);

        // Directives: `'/*'` does not look like an open block comment; primes still allow stripping comments.
        assert!(!has_open_block_comment("#define OPEN '/*'"));
        assert_eq!(strip_block_comments("x' /* drop */"), "x'  ");
        assert_eq!(strip_block_comments("OPEN '/*' /* drop */"), "OPEN '/*'  ");
    }
}
