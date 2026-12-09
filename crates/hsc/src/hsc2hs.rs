//! hsc2hs: turns a `.hsc` file into Haskell source, as GHC's hsc2hs does. The file is translated into
//! a C program that prints the Haskell text, with the values the C compiler knows put in place:
//! constants (`#const`), sizes and alignments (`#size`, `#alignment`), field offsets (`#peek`,
//! `#poke`, `#ptr`, `#offset`), integral types (`#type`) and enumerations (`#enum`). C preprocessor
//! directives (`#include`, `#define`, `#if` ...) are kept in the program, so conditional parts of the
//! file follow the C headers.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

/// Bumped when the translation changes, so that cached translations are made again.
const TRANSLATOR_VERSION: &str = "hsc2hs-7";

const KEYWORDS: &[&str] = &[
    "const", "const_str", "type", "peek", "poke", "ptr", "offset", "size", "alignment", "enum", "let", "def", "comment",
    "documentation", "include", "include_next", "pragma", "line", "define", "undef", "if", "ifdef", "ifndef", "elif", "else", "endif", "error", "warning",
];

/// Directives that are C preprocessor lines in the generated program.
const CPP: &[&str] = &[
    "include", "include_next", "define", "undef", "if", "ifdef", "ifndef", "elif", "else", "endif", "error", "warning",
    "pragma", "line",
];

/// The parts of a `.hsc` file: Haskell text and constructs.
enum Part {
    Text(String),
    /// A construct: its keyword and argument text.
    Construct(String, String),
}

fn is_ident(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

/// Splits a `.hsc` source into text and constructs. A construct is `#keyword args`: it extends to the
/// end of the line (`\` continues it), or to the `}` of `#{keyword args}`, or, inside parentheses,
/// to the closing parenthesis.
fn split(src: &str) -> Vec<Part> {
    let chars: Vec<char> = src.chars().collect();
    let mut parts = Vec::new();
    let mut text = String::new();
    let mut let_names: Vec<String> = Vec::new();
    let mut i = 0;
    let symbol = |c: char| "!#$%&*+./<=>?@\\^|-~:".contains(c);
    while i < chars.len() {
        let c = chars[i];
        // Haskell comments are copied as they are: a directive in one is not processed.
        if c == '-' && chars.get(i + 1) == Some(&'-') && (i == 0 || !symbol(chars[i - 1])) {
            let mut k = i;
            while k < chars.len() && chars[k] == '-' {
                k += 1;
            }
            if k >= chars.len() || !symbol(chars[k]) {
                while i < chars.len() && chars[i] != '\n' {
                    text.push(chars[i]);
                    i += 1;
                }
                continue;
            }
        }
        if c == '{' && chars.get(i + 1) == Some(&'-') && chars.get(i + 2) != Some(&'#') {
            let mut depth = 0;
            while i < chars.len() {
                if chars[i] == '{' && chars.get(i + 1) == Some(&'-') {
                    depth += 1;
                    text.push_str("{-");
                    i += 2;
                } else if chars[i] == '-' && chars.get(i + 1) == Some(&'}') {
                    depth -= 1;
                    text.push_str("-}");
                    i += 2;
                    if depth == 0 {
                        break;
                    }
                } else {
                    text.push(chars[i]);
                    i += 1;
                }
            }
            continue;
        }
        if c != '#' {
            text.push(c);
            i += 1;
            continue;
        }
        // `##` stands for a single `#` (`##if` for a C directive in the output, `I## x` for a
        // MagicHash name, `(## s, 1## ##)` for an unboxed tuple).
        if chars.get(i + 1) == Some(&'#') {
            text.push('#');
            i += 2;
            continue;
        }
        let braced = chars.get(i + 1) == Some(&'{');
        let start = if braced { i + 2 } else { i + 1 };
        let mut j = start;
        // `#{ kw ..}`, and `# if` at the start of a line (as C allows), may have spaces after `#`.
        let at_line_start = chars[..i].iter().rev().take_while(|&&ch| ch != '\n').all(|ch| ch.is_whitespace());
        let _ = at_line_start;
        while j < chars.len() && (chars[j] == ' ' || chars[j] == '\t') {
            j += 1;
        }
        let kw_start = j;
        while j < chars.len() && (chars[j].is_alphanumeric() || chars[j] == '_') {
            j += 1;
        }
        let kw: String = chars[kw_start..j].iter().collect();
        let prev_ident = i > 0 && is_ident(chars[i - 1]);
        // C preprocessor directives count only at the start of a line.
        let line_start = chars[..i].iter().rev().take_while(|&&ch| ch != '\n').all(|ch| ch.is_whitespace());
        let cpp_mid_line = CPP.contains(&kw.as_str()) && !braced && !line_start;
        // Other keywords are constructs too (hsc2hs runs them as the C macro `hsc_kw`, which a
        // `#let` or a header defines), when they start a line.
        let other_kw = (line_start && kw.starts_with(|c: char| c.is_ascii_lowercase())) || let_names.contains(&kw);
        if kw.is_empty() || prev_ident || cpp_mid_line || !KEYWORDS.contains(&kw.as_str()) && !braced && !other_kw {
            text.push(c);
            i += 1;
            continue;
        }
        // The argument.
        let mut arg = String::new();
        let mut depth = 0i32;
        let mut k = j;
        if braced {
            while k < chars.len() {
                match chars[k] {
                    '{' => depth += 1,
                    '}' if depth == 0 => break,
                    '}' => depth -= 1,
                    _ => {}
                }
                arg.push(chars[k]);
                k += 1;
            }
            k += 1;
        } else {
            while k < chars.len() {
                match chars[k] {
                    '\\' if chars.get(k + 1) == Some(&'\n') => {
                        arg.push(' ');
                        k += 2;
                        continue;
                    }
                    '\n' => break,
                    '(' | '[' | '{' => depth += 1,
                    ')' | ']' | '}' if depth == 0 => break,
                    ')' | ']' | '}' => depth -= 1,
                    _ => {}
                }
                arg.push(chars[k]);
                k += 1;
            }
        }
        if !text.is_empty() {
            parts.push(Part::Text(std::mem::take(&mut text)));
        }
        if kw == "let" {
            let name: String = arg.trim().chars().take_while(|c| c.is_alphanumeric() || *c == '_').collect();
            let_names.push(name);
        }
        parts.push(Part::Construct(kw, arg.trim().to_string()));
        i = k;
    }
    if !text.is_empty() {
        parts.push(Part::Text(text));
    }
    parts
}

/// A C string literal for a piece of text.
fn c_string(s: &str) -> String {
    let mut out = String::from("\"");
    for b in s.bytes() {
        match b {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            b'\n' => out.push_str("\\n"),
            b'%' => out.push('%'),
            32..=126 => out.push(b as char),
            _ => {
                let _ = write!(out, "\\{b:03o}");
            }
        }
    }
    out.push('"');
    out
}

/// Splits `T, field` at its last top-level comma.
fn type_and_field(arg: &str) -> (String, String) {
    match arg.rfind(',') {
        Some(i) => (arg[..i].trim().to_string(), arg[i + 1..].trim().to_string()),
        None => (arg.to_string(), String::new()),
    }
}

/// Splits arguments at top-level commas.
fn split_commas(arg: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut depth = 0;
    let mut cur = String::new();
    for c in arg.chars() {
        match c {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth -= 1,
            ',' if depth == 0 => {
                out.push(cur.trim().to_string());
                cur.clear();
                continue;
            }
            _ => {}
        }
        cur.push(c);
    }
    if !cur.trim().is_empty() {
        out.push(cur.trim().to_string());
    }
    out
}

/// The Haskell name hsc2hs gives a C constant in `#enum`: `FOO_BAR` becomes `fooBar`.
fn enum_name(c: &str) -> String {
    let mut out = String::new();
    let mut upper = false;
    for (i, ch) in c.chars().enumerate() {
        if ch == '_' {
            upper = true;
            continue;
        }
        if i == 0 {
            out.extend(ch.to_lowercase());
        } else if upper {
            out.extend(ch.to_uppercase());
            upper = false;
        } else {
            out.extend(ch.to_lowercase());
        }
    }
    out
}

/// GHC hsc2hs's `template-hsc.h`: the `hsc_*` macros that `#let` constructs and headers
/// (bindings-DSL) build on.
const TEMPLATE: &str = r#"
int printf(const char *, ...);
int putchar(int);
int toupper(int);
int tolower(int);
#define hsc_printf printf
#define hsc_putchar putchar
#define hsc_toupper toupper
#define hsc_tolower tolower
#define hsc_fputs(s, f) printf("%s", s)
#define hsc_stdout() ((void *)0)
#define hsc_line(line, file) hsc_printf ("{-# LINE %d \"%s\" #-}\n", line, file);
#define hsc_column(column) hsc_printf ("{-# COLUMN %d #-}", column);
#define hsc_const(x...) \
    if ((x) < 0) hsc_printf ("%lld", (long long)(x)); \
    else hsc_printf ("%llu", (unsigned long long)(x));
#define hsc_const_str(x...) \
    { const char *s = (x); hsc_printf ("\""); \
      while (*s != '\0') { \
        if (*s == '"' || *s == '\\') hsc_printf ("\\%c", *s); \
        else if (*s >= 0x20 && *s <= 0x7E) hsc_printf ("%c", *s); \
        else hsc_printf ("\\%d%s", (unsigned char) *s, s[1] >= '0' && s[1] <= '9' ? "\\&" : ""); \
        ++s; } \
      hsc_printf ("\""); }
#define hsc_type(t...) \
    if ((t)(int)(t)1.4 == (t)1.4) \
        hsc_printf ("%s%lu", (t)(-1) < (t)0 ? "Int" : "Word", (unsigned long)sizeof (t) * 8); \
    else \
        hsc_printf ("%s", sizeof (t) > sizeof (double) ? "LDouble" : sizeof (t) == sizeof (double) ? "Double" : "Float");
#define hsc_peek(t, f) hsc_printf ("(\\hsc_ptr -> peekByteOff hsc_ptr %ld)", (long) offsetof (t, f));
#define hsc_poke(t, f) hsc_printf ("(\\hsc_ptr -> pokeByteOff hsc_ptr %ld)", (long) offsetof (t, f));
#define hsc_ptr(t, f) hsc_printf ("(\\hsc_ptr -> hsc_ptr `plusPtr` %ld)", (long) offsetof (t, f));
#define hsc_offset(t, f) hsc_printf("(%ld)", (long) offsetof (t, f));
#define hsc_size(t...) hsc_printf("(%ld)", (long) sizeof(t));
#define hsc_alignment(x...) \
  do { struct __anon_x__ { char a; x b; }; \
    hsc_printf("%lu", (unsigned long)offsetof(struct __anon_x__, b)); } while (0)
#define hsc_enum(t, f, print_name, x) \
    print_name; hsc_printf (" :: %s\n", #t); \
    print_name; hsc_printf (" = %s ", #f); \
    if ((x) < 0) hsc_printf ("(%lld)\n", (long long)(x)); \
    else hsc_printf ("%llu\n", (unsigned long long)(x));
#define hsc_haskellize(x...) \
    { const char *s = (x); int upper = 0; \
      if (*s != '\0') { hsc_putchar (hsc_tolower (*s)); ++s; \
        while (*s != '\0') { \
          if (*s == '_') upper = 1; \
          else { hsc_putchar (upper ? hsc_toupper (*s) : hsc_tolower (*s)); upper = 0; } \
          ++s; } } }
"#;

/// The C program that prints the Haskell source.
fn program(parts: &[Part]) -> Result<String, String> {
    // `<stddef.h>` (wchar_t, size_t, offsetof) comes first, as in GHC's `template-hsc.h`; it does
    // not depend on feature-test macros such as `_GNU_SOURCE`, which a package header may define
    // before the other system headers below.
    let mut head = crate::syntax::cpp::c_macro_definitions();
    head.push_str("#include <stddef.h>\n");
    head.push_str(TEMPLATE);
    let mut body = String::new();
    for p in parts {
        match p {
            Part::Text(t) => {
                let _ = writeln!(body, "fputs({}, stdout);", c_string(t));
            }
            Part::Construct(kw, arg) if CPP.contains(&kw.as_str()) => {
                let line = format!("#{kw} {arg}\n");
                head.push_str(&line);
                if !matches!(kw.as_str(), "include" | "define" | "undef") {
                    body.push_str(&line);
                }
            }
            Part::Construct(kw, arg) => match kw.as_str() {
                "const" => {
                    let _ = writeln!(
                        body,
                        "if ((long long)({arg}) < 0) printf(\"%lld\", (long long)({arg})); else printf(\"%llu\", (unsigned long long)({arg}));"
                    );
                }
                "const_str" => {
                    let _ = writeln!(body, "{{ const char *s = ({arg}); putchar('\"'); for (; *s; s++) {{ if (*s == '\"' || *s == '\\\\') putchar('\\\\'); putchar(*s); }} putchar('\"'); }}");
                }
                "size" => {
                    let _ = writeln!(body, "printf(\"%lu\", (unsigned long)sizeof({arg}));");
                }
                "alignment" => {
                    let _ = writeln!(body, "printf(\"%lu\", (unsigned long)offsetof(struct {{ char c__; {arg} t__; }}, t__));");
                }
                "offset" => {
                    let (t, f) = type_and_field(arg);
                    let _ = writeln!(body, "printf(\"%lu\", (unsigned long)offsetof({t}, {f}));");
                }
                "peek" | "poke" | "ptr" => {
                    let (t, f) = type_and_field(arg);
                    let shape = match kw.as_str() {
                        "peek" => "(\\\\hsc_ptr -> peekByteOff hsc_ptr %lu)",
                        "poke" => "(\\\\hsc_ptr -> pokeByteOff hsc_ptr %lu)",
                        _ => "(\\\\hsc_ptr -> hsc_ptr `plusPtr` %lu)",
                    };
                    let _ = writeln!(body, "printf(\"{shape}\", (unsigned long)offsetof({t}, {f}));");
                }
                "type" => {
                    let _ = writeln!(
                        body,
                        "{{ if ((({arg})1.4) != 1) printf(\"%s\", sizeof({arg}) == sizeof(double) ? \"Double\" : sizeof({arg}) == sizeof(float) ? \"Float\" : \"LDouble\"); \
                         else printf(\"%s%lu\", (({arg})-1) < 0 ? \"Int\" : \"Word\", (unsigned long)(sizeof({arg}) * 8)); }}"
                    );
                }
                "enum" => {
                    let items = split_commas(arg);
                    if items.len() < 2 {
                        return Err(format!("malformed #enum {arg}"));
                    }
                    let (ty, con) = (items[0].clone(), items[1].clone());
                    for it in &items[2..] {
                        let (name, value) = match it.split_once('=') {
                            Some((n, v)) => (n.trim().to_string(), v.trim().to_string()),
                            None => (enum_name(it), it.clone()),
                        };
                        let _ = writeln!(
                            body,
                            // A negative value is parenthesised, as hsc2hs's `hsc_enum` prints it
                            // (`retNoMatch = ReturnCode (-1)`, regex-pcre-builtin).
                            "fputs({}, stdout); if ((long long)({value}) < 0) printf(\"(%lld)\", (long long)({value})); else printf(\"%llu\", (unsigned long long)({value})); fputs(\"\\n\", stdout);",
                            c_string(&format!("{name} :: {ty}\n{name} = {con} "))
                        );
                    }
                }
                "let" => {
                    // `#let name args = "format", expressions` defines the construct `#name args`,
                    // as the C macro `hsc_name(args)` that prints the format.
                    let name_end = arg.find(|c: char| !(c.is_alphanumeric() || c == '_')).unwrap_or(arg.len());
                    let (name, rest) = arg.split_at(name_end);
                    let (params, fmt) = rest.split_once('=').unwrap_or((rest, ""));
                    let _ = writeln!(head, "#define hsc_{name}({}) hsc_printf ({});", params.trim(), fmt.trim());
                }
                "def" => {
                    head.push_str(arg);
                    head.push('\n');
                }
                "comment" | "documentation" => {}
                // Any other construct is the C macro `hsc_kw` (from `#let` or a header such as
                // bindings-DSL's `bindings.dsl.h`: `#strict_import`, `#starttype` ...).
                _ => {
                    let _ = writeln!(body, "hsc_{kw}({arg});");
                }
            },
        }
    }
    Ok(format!("{head}\n#include <stddef.h>\n#include <stdio.h>\n#include <string.h>\n#include <stdint.h>\nint main(void) {{\n{body}return 0;\n}}\n"))
}

/// Translates a `.hsc` file into Haskell source, compiling and running the C program with the C
/// compiler's `flags` (`-I`, `-D`). The result is cached by the source and flags.
/// The prefix of a flag that goes to the C compiler as it is (`--cflag` of the hsc2hs command).
pub const CFLAG_PREFIX: &str = "-hsc2hs-cflag=";

pub fn translate(path: &Path, flags: &[String]) -> Result<PathBuf, String> {
    let src = std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut key = src.clone();
    // The translator's own version: a change to it invalidates the cached translations.
    key.push_str(TRANSLATOR_VERSION);
    key.push_str(&flags.join(" "));
    key.push_str(&path.display().to_string());
    let mut ctx = [0u8; 88];
    crate::interp::md5::init(&mut ctx);
    crate::interp::md5::update(&mut ctx, key.as_bytes());
    let digest: String = crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect();
    let base = std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("hsc")
        .join("hsc2hs");
    translate_in(path, flags, &src, &digest, &base)
}

/// `translate`, with the translations cached under `base`.
fn translate_in(path: &Path, flags: &[String], src: &str, digest: &str, base: &Path) -> Result<PathBuf, String> {
    // The generated module keeps its file name, so that messages and module lookups name it.
    let stem = path.file_stem().map(|s| s.to_string_lossy().into_owned()).unwrap_or_default();
    let out = base.join(&digest).join(format!("{stem}.hs"));
    if out.is_file() {
        return Ok(out);
    }
    let dir = base.join(format!("build-{digest}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    let c = dir.join("prog.c");
    let exe = dir.join("prog");
    std::fs::write(&c, program(&split(src))?).map_err(|e| e.to_string())?;
    let mut cmd = std::process::Command::new("gcc");
    cmd.arg(&c).arg("-o").arg(&exe).arg("-w");
    if let Some(d) = path.parent() {
        cmd.arg(format!("-I{}", d.display()));
    }
    cmd.arg(format!("-I{}", crate::driver::default_lib_dir().join("include").display()));
    for f in flags {
        if f.starts_with("-I") || f.starts_with("-D") {
            cmd.arg(f);
        } else if let Some(c) = f.strip_prefix(CFLAG_PREFIX) {
            cmd.arg(c);
        }
    }
    let o = cmd.output().map_err(|e| format!("gcc: {e}"))?;
    if !o.status.success() {
        return Err(format!("{}: hsc2hs: the C program did not compile:\n{}", path.display(), String::from_utf8_lossy(&o.stderr)));
    }
    let run = std::process::Command::new(&exe).output().map_err(|e| e.to_string())?;
    if !run.status.success() {
        return Err(format!("{}: hsc2hs: the C program failed", path.display()));
    }
    let target = base.join(&digest);
    std::fs::create_dir_all(&target).map_err(|e| e.to_string())?;
    std::fs::write(&out, &run.stdout).map_err(|e| e.to_string())?;
    let _ = std::fs::remove_dir_all(&dir);
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text_of(src: &str) -> String {
        split(src)
            .into_iter()
            .map(|p| match p {
                Part::Text(t) => t,
                _ => String::new(),
            })
            .collect()
    }

    /// `##` is a literal `#` wherever it is (as hsc2hs has it): after a MagicHash name, in an
    /// unboxed tuple, and before a C directive.
    #[test]
    fn double_hash_is_one_hash() {
        assert_eq!(text_of("x = unpackCStringUtf8## addr\n"), "x = unpackCStringUtf8# addr\n");
        assert_eq!(text_of("(## s', 1## ##) -> I## (addr2Int## a)\n"), "(# s', 1# #) -> I# (addr2Int# a)\n");
        assert_eq!(text_of("##if defined(PROFILING)\n"), "#if defined(PROFILING)\n");
        assert_eq!(text_of("f :: Int# -> Int#\n"), "f :: Int# -> Int#\n");
    }

    /// `#enum` parenthesises negative values (`c = C (-1)`), as hsc2hs does.
    #[test]
    fn enum_negative_values_parenthesised() {
        let dir = std::env::temp_dir().join(format!("hsc2hs-enum-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let src = dir.join("E.hsc");
        std::fs::write(&src, "newtype R = R Int\n#{enum R, R, rNeg = -1, rPos = 2}\n").unwrap();
        let text = std::fs::read_to_string(&src).unwrap();
        let out = translate_in(&src, &[], &text, "test", &dir.join("cache")).unwrap();
        let out = std::fs::read_to_string(out).unwrap();
        let _ = std::fs::remove_dir_all(&dir);
        assert!(out.contains("rNeg = R (-1)"), "{out}");
        assert!(out.contains("rPos = R 2"), "{out}");
    }

    /// `#let` constructs and other `hsc_*` C macros (bindings-DSL's `#strict_import`).
    #[test]
    fn let_and_macro_constructs() {
        let dir = std::env::temp_dir().join(format!("hsc2hs-let-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let src = dir.join("L.hsc");
        std::fs::write(
            &src,
            "#define hsc_strict_import(x) hsc_printf(\"import Foreign.Ptr\\n\");\n#strict_import\n\
             #let twice x = \"%d\", 2 * (x)\nv = #twice 21\nw = #{twice 5} + #{size int} + #{alignment long}\n",
        )
        .unwrap();
        let text = std::fs::read_to_string(&src).unwrap();
        let out = translate_in(&src, &[], &text, "test", &dir.join("cache")).unwrap();
        let out = std::fs::read_to_string(out).unwrap();
        let _ = std::fs::remove_dir_all(&dir);
        assert!(out.contains("import Foreign.Ptr\n"), "{out}");
        assert!(out.contains("v = 42\n"), "{out}");
        assert!(out.contains("w = 10 + 4 + 8\n"), "{out}");
    }

    #[test]
    fn stddef_before_user_includes() {
        let c = program(&split("#include \"pkg.h\"\n")).unwrap();
        let stddef = c.find("#include <stddef.h>").expect("stddef.h");
        let user = c.find("#include \"pkg.h\"").expect("user include");
        assert!(stddef < user);
    }
}
