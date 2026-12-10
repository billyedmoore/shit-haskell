//! Full Cabal `.cabal` file parser (spec versions 1.10 through 3.12).
//!
//! Supports indentation layout, explicit `{ ... }` braces (including mixed brace + layout),
//! `common` stanzas & recursive `import:`, `flag` declarations, `if`/`elif`/`else` conditional
//! trees, sublibraries, `reexported-modules`, `mixins`, `custom-setup`, `build-tool-depends`,
//! `pkgconfig-depends`, and `data-files`.

use crate::syntax::version::{Version, VersionRange};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt;

/// Parsed Cabal package description (before flag/condition resolution).
#[derive(Clone, Debug, Default)]
pub struct GenericPackageDescription {
    pub cabal_version: String,
    pub spec_version: Option<Version>,
    pub name: String,
    pub version: Version,
    pub build_type: BuildType,
    /// True when `.cabal` specifies Cabal 3.14+ `build-type: Hooks`.
    pub is_hooks_build_type: bool,
    pub license: String,
    pub synopsis: String,
    pub copyright: String,
    pub homepage: String,
    pub data_files: Vec<String>,
    pub data_dir: String,
    pub extra_source_files: Vec<String>,
    pub flags: Vec<FlagDecl>,
    pub custom_setup: Option<SetupBuildInfo>,
    pub library: Option<CondTree<Library>>,
    pub sub_libraries: Vec<(String, CondTree<Library>)>,
    pub executables: Vec<(String, CondTree<Executable>)>,
    pub test_suites: Vec<(String, CondTree<TestSuite>)>,
    pub benchmarks: Vec<(String, CondTree<Benchmark>)>,
    pub foreign_libraries: Vec<(String, CondTree<Library>)>,
}

#[derive(Clone, Debug, Eq, PartialEq, Default, Serialize, Deserialize)]
pub enum BuildType {
    #[default]
    Simple,
    Configure,
    Custom,
    Make,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct FlagDecl {
    /// Stored lowercase (Cabal flag names are case-insensitive).
    pub name: String,
    pub description: String,
    pub default: bool,
    pub manual: bool,
}

#[derive(Clone, Debug, Default)]
pub struct SetupBuildInfo {
    pub setup_depends: Vec<Dependency>,
}

/// A `build-depends` entry (supports main lib, single sublib `pkg:sub`, multi `pkg:{a,b}`).
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct Dependency {
    pub package: String,
    /// Empty means main library only. Non-empty lists explicit sublibraries (with `""` representing
    /// the main library if `pkg:{pkg, sub}` is written).
    pub sublibs: Vec<String>,
    pub range: VersionRange,
}

/// A `build-tool-depends` entry (`pkg:exe >= 1.0`).
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ExeDependency {
    pub package: String,
    pub exe: String,
    pub range: VersionRange,
}

/// A `pkgconfig-depends` entry (`zlib >= 1.2`).
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct PkgConfigDep {
    pub name: String,
    pub range: VersionRange,
}

/// A `reexported-modules` entry: `[pkg:]orig [as renamed]`.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ModuleReexport {
    pub original_pkg: Option<String>,
    pub original_name: String,
    pub exposed_name: String,
}

#[derive(Clone, Debug, Default)]
pub struct Library {
    pub visibility: String,
    pub exposed_modules: Vec<String>,
    pub reexported_modules: Vec<ModuleReexport>,
    pub build_info: BuildInfo,
}

#[derive(Clone, Debug, Default)]
pub struct Executable {
    pub main_is: String,
    pub build_info: BuildInfo,
}

#[derive(Clone, Debug, Default)]
pub struct TestSuite {
    pub test_type: String,
    pub main_is: String,
    pub test_module: String,
    pub build_info: BuildInfo,
}

#[derive(Clone, Debug, Default)]
pub struct Benchmark {
    pub bench_type: String,
    pub main_is: String,
    pub build_info: BuildInfo,
}

#[derive(Clone, Debug, Default)]
pub struct BuildInfo {
    pub buildable: Option<bool>,
    pub build_depends: Vec<Dependency>,
    pub build_tool_depends: Vec<ExeDependency>,
    pub build_tools: Vec<ExeDependency>,
    pub hs_source_dirs: Vec<String>,
    pub other_modules: Vec<String>,
    pub autogen_modules: Vec<String>,
    pub default_language: Option<String>,
    pub default_extensions: Vec<String>,
    pub other_extensions: Vec<String>,
    pub ghc_options: Vec<String>,
    pub cpp_options: Vec<String>,
    pub cc_options: Vec<String>,
    pub cxx_options: Vec<String>,
    pub ld_options: Vec<String>,
    pub hsc2hs_options: Vec<String>,
    pub c_sources: Vec<String>,
    pub cxx_sources: Vec<String>,
    pub asm_sources: Vec<String>,
    pub cmm_sources: Vec<String>,
    pub js_sources: Vec<String>,
    pub include_dirs: Vec<String>,
    pub includes: Vec<String>,
    pub install_includes: Vec<String>,
    pub extra_libraries: Vec<String>,
    pub extra_lib_dirs: Vec<String>,
    pub pkgconfig_depends: Vec<PkgConfigDep>,
    pub frameworks: Vec<String>,
    pub extra_framework_dirs: Vec<String>,
    pub mixins: Vec<String>,
}

impl BuildInfo {
    pub fn is_buildable(&self) -> bool {
        self.buildable.unwrap_or(true)
    }

    /// Merges `other` onto `self` (Cabal Monoid semantics: lists append, `buildable` ANDs,
    /// `default_language` last-wins if set).
    pub fn merge_from(&mut self, other: &BuildInfo) {
        if let Some(b) = other.buildable {
            self.buildable = Some(self.buildable.unwrap_or(true) && b);
        }
        self.build_depends.extend(other.build_depends.iter().cloned());
        self.build_tool_depends
            .extend(other.build_tool_depends.iter().cloned());
        self.build_tools.extend(other.build_tools.iter().cloned());
        self.hs_source_dirs.extend(other.hs_source_dirs.iter().cloned());
        self.other_modules.extend(other.other_modules.iter().cloned());
        self.autogen_modules
            .extend(other.autogen_modules.iter().cloned());
        if other.default_language.is_some() {
            self.default_language = other.default_language.clone();
        }
        self.default_extensions
            .extend(other.default_extensions.iter().cloned());
        self.other_extensions
            .extend(other.other_extensions.iter().cloned());
        self.ghc_options.extend(other.ghc_options.iter().cloned());
        self.cpp_options.extend(other.cpp_options.iter().cloned());
        self.cc_options.extend(other.cc_options.iter().cloned());
        self.cxx_options.extend(other.cxx_options.iter().cloned());
        self.ld_options.extend(other.ld_options.iter().cloned());
        self.hsc2hs_options.extend(other.hsc2hs_options.iter().cloned());
        self.c_sources.extend(other.c_sources.iter().cloned());
        self.cxx_sources.extend(other.cxx_sources.iter().cloned());
        self.asm_sources.extend(other.asm_sources.iter().cloned());
        self.cmm_sources.extend(other.cmm_sources.iter().cloned());
        self.js_sources.extend(other.js_sources.iter().cloned());
        self.include_dirs.extend(other.include_dirs.iter().cloned());
        self.includes.extend(other.includes.iter().cloned());
        self.install_includes
            .extend(other.install_includes.iter().cloned());
        self.extra_libraries
            .extend(other.extra_libraries.iter().cloned());
        self.extra_lib_dirs.extend(other.extra_lib_dirs.iter().cloned());
        self.pkgconfig_depends
            .extend(other.pkgconfig_depends.iter().cloned());
        self.frameworks.extend(other.frameworks.iter().cloned());
        self.extra_framework_dirs
            .extend(other.extra_framework_dirs.iter().cloned());
        self.mixins.extend(other.mixins.iter().cloned());
    }
}

pub trait Mergeable: Clone + Default {
    fn merge_from(&mut self, other: &Self);
    fn build_info_mut(&mut self) -> &mut BuildInfo;
    fn build_info(&self) -> &BuildInfo;
}

impl Mergeable for BuildInfo {
    fn merge_from(&mut self, other: &Self) {
        BuildInfo::merge_from(self, other);
    }
    fn build_info_mut(&mut self) -> &mut BuildInfo {
        self
    }
    fn build_info(&self) -> &BuildInfo {
        self
    }
}

impl Mergeable for Library {
    fn merge_from(&mut self, other: &Self) {
        if !other.visibility.is_empty() {
            self.visibility = other.visibility.clone();
        }
        self.exposed_modules
            .extend(other.exposed_modules.iter().cloned());
        self.reexported_modules
            .extend(other.reexported_modules.iter().cloned());
        self.build_info.merge_from(&other.build_info);
    }
    fn build_info_mut(&mut self) -> &mut BuildInfo {
        &mut self.build_info
    }
    fn build_info(&self) -> &BuildInfo {
        &self.build_info
    }
}

impl Mergeable for Executable {
    fn merge_from(&mut self, other: &Self) {
        if !other.main_is.is_empty() {
            self.main_is = other.main_is.clone();
        }
        self.build_info.merge_from(&other.build_info);
    }
    fn build_info_mut(&mut self) -> &mut BuildInfo {
        &mut self.build_info
    }
    fn build_info(&self) -> &BuildInfo {
        &self.build_info
    }
}

impl Mergeable for TestSuite {
    fn merge_from(&mut self, other: &Self) {
        if !other.test_type.is_empty() {
            self.test_type = other.test_type.clone();
        }
        if !other.main_is.is_empty() {
            self.main_is = other.main_is.clone();
        }
        if !other.test_module.is_empty() {
            self.test_module = other.test_module.clone();
        }
        self.build_info.merge_from(&other.build_info);
    }
    fn build_info_mut(&mut self) -> &mut BuildInfo {
        &mut self.build_info
    }
    fn build_info(&self) -> &BuildInfo {
        &self.build_info
    }
}

impl Mergeable for Benchmark {
    fn merge_from(&mut self, other: &Self) {
        if !other.bench_type.is_empty() {
            self.bench_type = other.bench_type.clone();
        }
        if !other.main_is.is_empty() {
            self.main_is = other.main_is.clone();
        }
        self.build_info.merge_from(&other.build_info);
    }
    fn build_info_mut(&mut self) -> &mut BuildInfo {
        &mut self.build_info
    }
    fn build_info(&self) -> &BuildInfo {
        &self.build_info
    }
}

/// Conditional tree of component configuration.
#[derive(Clone, Debug, Default)]
pub struct CondTree<T> {
    pub data: T,
    pub branches: Vec<CondBranch<T>>,
}

#[derive(Clone, Debug)]
pub struct CondBranch<T> {
    pub cond: Cond,
    pub if_true: CondTree<T>,
    pub if_false: Option<CondTree<T>>,
}

/// Cabal conditional expression AST.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Cond {
    Bool(bool),
    Os(String),
    Arch(String),
    Impl {
        compiler: String,
        range: VersionRange,
    },
    Flag(String),
    Not(Box<Cond>),
    And(Box<Cond>, Box<Cond>),
    Or(Box<Cond>, Box<Cond>),
}

/// Platform/compiler environment for evaluating `os()`, `arch()`, `impl()`.
#[derive(Clone, Debug)]
pub struct EvalEnv {
    pub os: String,
    pub arch: String,
    pub ghc_compat_version: Version,
    pub hsc_version: Version,
}

impl Default for EvalEnv {
    fn default() -> Self {
        Self {
            os: if cfg!(target_os = "macos") {
                "osx".into()
            } else if cfg!(target_os = "windows") {
                "windows".into()
            } else {
                "linux".into()
            },
            arch: if cfg!(target_arch = "aarch64") {
                "aarch64".into()
            } else {
                "x86_64".into()
            },
            ghc_compat_version: Version::new(vec![9, 12, 2]),
            hsc_version: Version::new(vec![0, 1, 0]),
        }
    }
}

impl Cond {
    /// Constant-folds `os()`, `arch()`, `impl()`, and any fixed flags.
    pub fn simplify(&self, env: &EvalEnv, fixed_flags: &BTreeMap<String, bool>) -> Cond {
        match self {
            Cond::Bool(b) => Cond::Bool(*b),
            Cond::Os(o) => {
                let norm = match o.to_ascii_lowercase().as_str() {
                    "darwin" => "osx",
                    "mingw32" => "windows",
                    other => {
                        return Cond::Bool(other.eq_ignore_ascii_case(&env.os));
                    }
                };
                Cond::Bool(norm.eq_ignore_ascii_case(&env.os))
            }
            Cond::Arch(a) => {
                let norm = match a.to_ascii_lowercase().as_str() {
                    "arm64" => "aarch64",
                    other => {
                        return Cond::Bool(other.eq_ignore_ascii_case(&env.arch));
                    }
                };
                Cond::Bool(norm.eq_ignore_ascii_case(&env.arch))
            }
            Cond::Impl { compiler, range } => {
                let matched = if compiler.eq_ignore_ascii_case("ghc") {
                    range.matches(&env.ghc_compat_version)
                } else if compiler.eq_ignore_ascii_case("hsc") {
                    range.matches(&env.hsc_version)
                } else {
                    false
                };
                Cond::Bool(matched)
            }
            Cond::Flag(name) => {
                let lower = name.to_ascii_lowercase();
                if let Some(&v) = fixed_flags.get(&lower) {
                    Cond::Bool(v)
                } else {
                    Cond::Flag(lower)
                }
            }
            Cond::Not(inner) => match inner.simplify(env, fixed_flags) {
                Cond::Bool(b) => Cond::Bool(!b),
                Cond::Not(x) => *x,
                other => Cond::Not(Box::new(other)),
            },
            Cond::And(a, b) => {
                let a = a.simplify(env, fixed_flags);
                let b = b.simplify(env, fixed_flags);
                match (&a, &b) {
                    (Cond::Bool(false), _) | (_, Cond::Bool(false)) => Cond::Bool(false),
                    (Cond::Bool(true), _) => b,
                    (_, Cond::Bool(true)) => a,
                    _ => Cond::And(Box::new(a), Box::new(b)),
                }
            }
            Cond::Or(a, b) => {
                let a = a.simplify(env, fixed_flags);
                let b = b.simplify(env, fixed_flags);
                match (&a, &b) {
                    (Cond::Bool(true), _) | (_, Cond::Bool(true)) => Cond::Bool(true),
                    (Cond::Bool(false), _) => b,
                    (_, Cond::Bool(false)) => a,
                    _ => Cond::Or(Box::new(a), Box::new(b)),
                }
            }
        }
    }

    pub fn eval(&self, env: &EvalEnv, flags: &BTreeMap<String, bool>) -> bool {
        match self.simplify(env, flags) {
            Cond::Bool(b) => b,
            // Unmentioned flags evaluate to false
            Cond::Flag(_) => false,
            Cond::Not(c) => !c.eval(env, flags),
            Cond::And(a, b) => a.eval(env, flags) && b.eval(env, flags),
            Cond::Or(a, b) => a.eval(env, flags) || b.eval(env, flags),
            _ => false,
        }
    }

    /// Collects all distinct flag names referenced in this condition.
    pub fn referenced_flags(&self, out: &mut Vec<String>) {
        match self {
            Cond::Flag(f) => {
                if !out.contains(f) {
                    out.push(f.clone());
                }
            }
            Cond::Not(c) => c.referenced_flags(out),
            Cond::And(a, b) | Cond::Or(a, b) => {
                a.referenced_flags(out);
                b.referenced_flags(out);
            }
            _ => {}
        }
    }
}

impl fmt::Display for Cond {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Cond::Bool(b) => write!(f, "{b}"),
            Cond::Os(o) => write!(f, "os({o})"),
            Cond::Arch(a) => write!(f, "arch({a})"),
            Cond::Impl { compiler, range } => write!(f, "impl({compiler} {range})"),
            Cond::Flag(n) => write!(f, "flag({n})"),
            Cond::Not(c) => write!(f, "!({c})"),
            Cond::And(a, b) => write!(f, "({a} && {b})"),
            Cond::Or(a, b) => write!(f, "({a} || {b})"),
        }
    }
}

impl<T: Mergeable> CondTree<T> {
    /// Evaluates the conditional tree into a flat component given environment and flag assignment.
    pub fn evaluate(&self, env: &EvalEnv, flags: &BTreeMap<String, bool>) -> T {
        let mut out = self.data.clone();
        for br in &self.branches {
            if br.cond.eval(env, flags) {
                let sub = br.if_true.evaluate(env, flags);
                out.merge_from(&sub);
            } else if let Some(ref f_branch) = br.if_false {
                let sub = f_branch.evaluate(env, flags);
                out.merge_from(&sub);
            }
        }
        out
    }

    /// Simplifies the tree by constant-folding `os()`, `arch()`, `impl()`, and fixed flags.
    pub fn simplify(&self, env: &EvalEnv, fixed_flags: &BTreeMap<String, bool>) -> CondTree<T> {
        let mut out = CondTree {
            data: self.data.clone(),
            branches: Vec::new(),
        };
        for br in &self.branches {
            match br.cond.simplify(env, fixed_flags) {
                Cond::Bool(true) => {
                    let sub = br.if_true.simplify(env, fixed_flags);
                    out.data.merge_from(&sub.data);
                    out.branches.extend(sub.branches);
                }
                Cond::Bool(false) => {
                    if let Some(ref f_br) = br.if_false {
                        let sub = f_br.simplify(env, fixed_flags);
                        out.data.merge_from(&sub.data);
                        out.branches.extend(sub.branches);
                    }
                }
                cond => {
                    out.branches.push(CondBranch {
                        cond,
                        if_true: br.if_true.simplify(env, fixed_flags),
                        if_false: br.if_false.as_ref().map(|f| f.simplify(env, fixed_flags)),
                    });
                }
            }
        }
        out
    }
}

impl GenericPackageDescription {
    /// Returns default flag map for this package.
    pub fn default_flags(&self) -> BTreeMap<String, bool> {
        self.flags
            .iter()
            .map(|f| (f.name.clone(), f.default))
            .collect()
    }

    /// Returns true if `name` is declared as a manual flag.
    pub fn is_manual_flag(&self, name: &str) -> bool {
        let lower = name.to_ascii_lowercase();
        self.flags
            .iter()
            .find(|f| f.name == lower)
            .is_some_and(|f| f.manual)
    }

    pub fn sub_library(&self, name: &str) -> Option<&CondTree<Library>> {
        self.sub_libraries
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, t)| t)
    }

    pub fn executable(&self, name: &str) -> Option<&CondTree<Executable>> {
        self.executables
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, t)| t)
    }

    pub fn test_suite(&self, name: &str) -> Option<&CondTree<TestSuite>> {
        self.test_suites
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, t)| t)
    }

    pub fn benchmark(&self, name: &str) -> Option<&CondTree<Benchmark>> {
        self.benchmarks
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, t)| t)
    }
}

// ---------------------------------------------------------------------------
// Generic two-phase layout + brace section tree parser
// ---------------------------------------------------------------------------

#[derive(Clone, Debug)]
pub enum RawItem {
    Field {
        name: String,
        value: String,
        line: usize,
    },
    Section {
        kind: String,
        args: String,
        items: Vec<RawItem>,
        line: usize,
    },
}

/// Parses a `.cabal` (or `cabal.project` / `.buildinfo`) document into a hierarchical section tree.
pub fn parse_raw_document(input: &str) -> Result<Vec<RawItem>, String> {
    let text = input.strip_prefix('\u{FEFF}').unwrap_or(input);
    let mut lines: Vec<(usize, usize, String)> = Vec::new(); // (line_no, indent, content_after_indent)
    for (idx, raw_line) in text.split('\n').enumerate() {
        let line = raw_line.strip_suffix('\r').unwrap_or(raw_line);
        let mut indent = 0usize;
        let mut byte_idx = 0usize;
        for (bi, ch) in line.char_indices() {
            match ch {
                ' ' => {
                    indent += 1;
                }
                '\t' => {
                    indent += 8 - (indent % 8);
                }
                _ => {
                    byte_idx = bi;
                    break;
                }
            }
            byte_idx = bi + ch.len_utf8();
        }
        let rest = &line[byte_idx..];
        let trimmed = rest.trim();
        if trimmed.is_empty() || trimmed.starts_with("--") {
            continue;
        }
        lines.push((idx + 1, indent, rest.trim_end().to_string()));
    }
    let mut cursor = LineCursor { lines, pos: 0 };
    parse_layout_block(&mut cursor, None, false)
}

struct LineCursor {
    lines: Vec<(usize, usize, String)>,
    pos: usize,
}

impl LineCursor {
    fn peek(&self) -> Option<&(usize, usize, String)> {
        self.lines.get(self.pos)
    }
    fn next(&mut self) -> Option<(usize, usize, String)> {
        if self.pos < self.lines.len() {
            let item = self.lines[self.pos].clone();
            self.pos += 1;
            Some(item)
        } else {
            None
        }
    }
}

/// Parses items in a layout block (all lines with indent > `min_indent`, or all lines if `None`).
/// Stops early if `stop_on_rbrace` is true and a `}` is encountered.
fn parse_layout_block(
    cur: &mut LineCursor,
    min_indent: Option<usize>,
    stop_on_rbrace: bool,
) -> Result<Vec<RawItem>, String> {
    let mut items = Vec::new();
    while let Some((lineno, indent, text)) = cur.peek().cloned() {
        if let Some(min) = min_indent {
            if indent <= min {
                break;
            }
        }
        let trimmed = text.trim();
        if stop_on_rbrace && trimmed.starts_with('}') {
            // Consume `}` (or leave remainder of line after `}` if e.g. `} else {`)
            cur.next();
            let after = trimmed[1..].trim();
            if !after.is_empty() {
                cur.lines.insert(cur.pos, (lineno, indent, after.to_string()));
            }
            break;
        }
        if trimmed == "{" {
            // Stray brace block; shouldn't normally occur here, skip
            cur.next();
            let sub = parse_layout_block(cur, None, true)?;
            items.extend(sub);
            continue;
        }
        cur.next();

        // Check if this line is a field (`name: value`) vs a section header.
        // Note: a section header can have colons inside arguments? Rarely (e.g. `if impl(ghc >= 9.0)` has no `:`,
        // `library foo` has no `:`, `source-repository head` has no `:`). A field name matches `^[A-Za-z][A-Za-z0-9_-]*\s*:`.
        if let Some((field_name, rest_after_colon)) = split_field_line(&text) {
            let mut value_lines = Vec::new();
            let mut val_part = rest_after_colon.trim().to_string();

            // Handle brace-delimited multi-line free-text field values such as `Description: { ... }`
            if val_part == "{" {
                let mut depth = 1usize;
                while let Some((_, _, ct)) = cur.next() {
                    let ctrim = ct.trim();
                    if ctrim == "}" && depth == 1 {
                        break;
                    }
                    let mut line_buf = String::new();
                    let mut closed = false;
                    for ch in ct.chars() {
                        match ch {
                            '{' => {
                                depth += 1;
                                line_buf.push(ch);
                            }
                            '}' => {
                                depth -= 1;
                                if depth == 0 {
                                    closed = true;
                                    break;
                                }
                                line_buf.push(ch);
                            }
                            _ => line_buf.push(ch),
                        }
                    }
                    let lt = line_buf.trim();
                    if lt == "." {
                        value_lines.push(String::new());
                    } else if !lt.is_empty() || !closed {
                        value_lines.push(lt.to_string());
                    }
                    if closed {
                        break;
                    }
                }
                items.push(RawItem::Field {
                    name: field_name.to_ascii_lowercase(),
                    value: value_lines.join("\n"),
                    line: lineno,
                });
                continue;
            }

            // Handle brace/semicolon termination if inside a `{ ... }` block
            let mut hit_rbrace = false;
            if stop_on_rbrace {
                let split_r = split_unquoted_rbrace(&val_part)
                    .map(|(b, a)| (b.trim().to_string(), a.trim().to_string()));
                if let Some((before, after)) = split_r {
                    val_part = before;
                    if !after.is_empty() {
                        cur.lines.insert(cur.pos, (lineno, indent, after));
                    }
                    hit_rbrace = true;
                }
            }
            if !val_part.is_empty() {
                // Handle single-line `;` field separator in brace mode
                if stop_on_rbrace {
                    let split_s = split_unquoted_semicolon(&val_part)
                        .map(|(b, a)| (b.trim().to_string(), a.trim().to_string()));
                    if let Some((before, after)) = split_s {
                        val_part = before;
                        if !after.is_empty() {
                            cur.lines.insert(cur.pos, (lineno, indent, after));
                        }
                        if !val_part.is_empty() {
                            value_lines.push(val_part);
                        }
                        items.push(RawItem::Field {
                            name: field_name.to_ascii_lowercase(),
                            value: value_lines.join("\n"),
                            line: lineno,
                        });
                        if hit_rbrace {
                            break;
                        }
                        continue;
                    }
                }
                value_lines.push(val_part);
            }
            if !hit_rbrace {
                // Collect continuation lines (strictly more indented than field's indent).
                // Wait: in brace mode, if a continuation line starts with `}` or is a new field at the same indent, stop!
                while let Some((cl, ci, ct)) = cur.peek().cloned() {
                    let ctrim = ct.trim();
                    if stop_on_rbrace && ctrim.starts_with('}') {
                        break;
                    }
                    if ci <= indent {
                        // Special case in brace mode: a field value might wrap onto next line at same indent
                        // ONLY if it doesn't look like a new field or section keyword!
                        if stop_on_rbrace
                            && split_field_line(&ct).is_none()
                            && !looks_like_section_start(&ct)
                        {
                            // fall through and accept as continuation
                        } else {
                            break;
                        }
                    }
                    cur.next();
                    if stop_on_rbrace {
                        if let Some((before, after)) = split_unquoted_rbrace(&ct) {
                            let before = before.trim();
                            if !before.is_empty() {
                                value_lines.push(before.to_string());
                            }
                            let after = after.trim();
                            if !after.is_empty() {
                                cur.lines.insert(cur.pos, (cl, ci, after.to_string()));
                            }
                            // Put synthetic `}` back so outer loop closes cleanly
                            cur.lines.insert(cur.pos, (cl, ci, "}".to_string()));
                            break;
                        }
                    }
                    if ctrim == "." {
                        value_lines.push(String::new());
                    } else {
                        value_lines.push(ctrim.to_string());
                    }
                }
            }
            items.push(RawItem::Field {
                name: field_name.to_ascii_lowercase(),
                value: value_lines.join("\n"),
                line: lineno,
            });
            if hit_rbrace {
                break;
            }
        } else {
            // Section header! E.g. `library`, `library foo`, `if flag(x) {`, `else`, `elif flag(y)`
            // Check for inline `{` on header line
            let (header_str, mut inline_brace, mut inline_after_brace) =
                split_section_open_brace(&text);
            let header_str = header_str.trim();
            if header_str.is_empty() {
                continue;
            }
            let (kind_raw, args_raw) = split_first_word(header_str);
            let kind = kind_raw.to_ascii_lowercase();
            let mut args = args_raw.trim().to_string();

            // Support multi-line `if` / `elif` condition expressions (e.g. wrapped across lines with
            // unclosed `(`, trailing `&&`/`||`/`!`, or indented continuation starting with `&&`/`||`/`)`).
            if (kind == "if" || kind == "elif") && !inline_brace {
                while cond_needs_continuation(&args, cur.peek(), indent) {
                    let Some((_, _, nt)) = cur.next() else {
                        break;
                    };
                    let (h2, br2, after2) = split_section_open_brace(&nt);
                    let h2 = h2.trim();
                    if !h2.is_empty() {
                        if !args.is_empty() {
                            args.push(' ');
                        }
                        args.push_str(h2);
                    }
                    if br2 {
                        inline_brace = true;
                        inline_after_brace = after2;
                        break;
                    }
                }
            }

            // Check if body is brace-delimited
            let body = if inline_brace {
                if !inline_after_brace.is_empty() {
                    cur.lines.insert(cur.pos, (lineno, indent + 2, inline_after_brace));
                }
                parse_layout_block(cur, None, true)?
            } else if cur
                .peek()
                .is_some_and(|(_, _, next_t)| next_t.trim().starts_with('{'))
            {
                let (bl, bi, bt) = cur.next().unwrap();
                let after = bt.trim()[1..].trim();
                if !after.is_empty() {
                    cur.lines.insert(cur.pos, (bl, bi + 2, after.to_string()));
                }
                parse_layout_block(cur, None, true)?
            } else if kind == "else" && args.to_ascii_lowercase().starts_with("if ") {
                // `else if <cond>` on one line!
                cur.lines
                    .insert(cur.pos, (lineno, indent + 1, args.clone()));
                // Wait: its body is indented > `indent`, so let's parse the inner `if` at `indent`
                // Actually let's handle `else if` cleanly by parsing `args` with body at `indent`:
                cur.lines.remove(cur.pos);
                let inner_args = args[3..].trim().to_string();
                let inner_body = parse_layout_block(cur, Some(indent), stop_on_rbrace)?;
                items.push(RawItem::Section {
                    kind: "else".into(),
                    args: String::new(),
                    items: vec![RawItem::Section {
                        kind: "if".into(),
                        args: inner_args,
                        items: inner_body,
                        line: lineno,
                    }],
                    line: lineno,
                });
                continue;
            } else {
                parse_layout_block(cur, Some(indent), stop_on_rbrace)?
            };

            items.push(RawItem::Section {
                kind,
                args,
                items: body,
                line: lineno,
            });
        }
    }
    Ok(items)
}

fn cond_needs_continuation(
    args: &str,
    next_line: Option<&(usize, usize, String)>,
    header_indent: usize,
) -> bool {
    let Some((_, ci, nt)) = next_line else {
        return false;
    };
    let ntrim = nt.trim();
    if ntrim.is_empty() || ntrim.starts_with('{') || ntrim.starts_with('}') {
        return false;
    }
    let mut paren_depth: isize = 0;
    for ch in args.chars() {
        match ch {
            '(' => paren_depth += 1,
            ')' => paren_depth -= 1,
            _ => {}
        }
    }
    if paren_depth > 0 {
        return true;
    }
    let atrim = args.trim_end();
    if atrim.is_empty() || atrim.ends_with("&&") || atrim.ends_with("||") || atrim.ends_with('!') {
        return true;
    }
    *ci > header_indent
        && (ntrim.starts_with("&&") || ntrim.starts_with("||") || ntrim.starts_with(')'))
}

fn looks_like_section_start(s: &str) -> bool {
    let (w, _) = split_first_word(s.trim());
    matches!(
        w.to_ascii_lowercase().as_str(),
        "if" | "elif"
            | "else"
            | "library"
            | "executable"
            | "test-suite"
            | "benchmark"
            | "foreign-library"
            | "flag"
            | "common"
            | "custom-setup"
            | "source-repository"
            | "package"
            | "source-repository-package"
            | "repository"
            | "program-options"
            | "program-default-options"
    )
}

fn split_first_word(s: &str) -> (&str, &str) {
    match s.find(char::is_whitespace) {
        Some(idx) => (&s[..idx], s[idx..].trim_start()),
        None => (s, ""),
    }
}

/// Checks if a line begins with `<field-name>:` (where `<field-name>` is `[A-Za-z][A-Za-z0-9_-]*`
/// or `x-...`).
fn split_field_line(line: &str) -> Option<(&str, &str)> {
    let s = line.trim_start();
    let colon = s.find(':')?;
    let name = s[..colon].trim_end();
    if name.is_empty() {
        return None;
    }
    let mut chars = name.chars();
    let first = chars.next()?;
    if !first.is_ascii_alphabetic() {
        return None;
    }
    if !chars.all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_') {
        return None;
    }
    // Disambiguate against `if ...` or section keywords (which never have a colon right after keyword)
    Some((name, &s[colon + 1..]))
}

/// Finds an unquoted `{` in a section header line (excluding version sets `== {` which don't occur
/// in section headers anyway, wait: `if impl(ghc == {9.12})` could theoretically occur, so only
/// treat `{` outside `(...)` and outside quotes as the section body open brace!).
fn split_section_open_brace(line: &str) -> (String, bool, String) {
    let mut in_quote = false;
    let mut paren_depth = 0usize;
    let chars: Vec<(usize, char)> = line.char_indices().collect();
    let mut i = 0;
    while i < chars.len() {
        let (bi, c) = chars[i];
        match c {
            '"' => in_quote = !in_quote,
            '\\' if in_quote => i += 1,
            '(' if !in_quote => paren_depth += 1,
            ')' if !in_quote => paren_depth = paren_depth.saturating_sub(1),
            '{' if !in_quote && paren_depth == 0 => {
                let before = line[..bi].to_string();
                let after = line[bi + 1..].trim().to_string();
                return (before, true, after);
            }
            _ => {}
        }
        i += 1;
    }
    (line.to_string(), false, String::new())
}

fn split_unquoted_rbrace(s: &str) -> Option<(&str, &str)> {
    let mut in_quote = false;
    let mut brace_depth = 0usize;
    let chars: Vec<(usize, char)> = s.char_indices().collect();
    let mut i = 0;
    while i < chars.len() {
        let (bi, c) = chars[i];
        match c {
            '"' => in_quote = !in_quote,
            '\\' if in_quote => i += 1,
            '{' if !in_quote => brace_depth += 1,
            '}' if !in_quote => {
                if brace_depth == 0 {
                    return Some((&s[..bi], &s[bi + 1..]));
                }
                brace_depth -= 1;
            }
            _ => {}
        }
        i += 1;
    }
    None
}

fn split_unquoted_semicolon(s: &str) -> Option<(&str, &str)> {
    let mut in_quote = false;
    let chars: Vec<(usize, char)> = s.char_indices().collect();
    let mut i = 0;
    while i < chars.len() {
        let (bi, c) = chars[i];
        match c {
            '"' => in_quote = !in_quote,
            '\\' if in_quote => i += 1,
            ';' if !in_quote => return Some((&s[..bi], &s[bi + 1..])),
            _ => {}
        }
        i += 1;
    }
    None
}

// ---------------------------------------------------------------------------
// Cabal Condition Expression Parser
// ---------------------------------------------------------------------------

pub fn parse_cond(input: &str) -> Result<Cond, String> {
    let stripped = strip_inline_cond_comment(input);
    let mut p = CondParser {
        src: stripped.trim(),
        pos: 0,
    };
    let c = p.parse_or()?;
    p.skip_ws();
    if p.pos < p.src.len() {
        return Err(format!(
            "unexpected trailing tokens in condition `{input}`: `{}`",
            &p.src[p.pos..]
        ));
    }
    Ok(c)
}

/// Strips a trailing `-- ...` comment from a Cabal `if`/`elif` condition line
/// (only when `--` is at the start or preceded by whitespace, outside quotes).
fn strip_inline_cond_comment(input: &str) -> &str {
    let bytes = input.as_bytes();
    let mut in_quote = false;
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        if b == b'"' {
            in_quote = !in_quote;
        } else if b == b'\\' && in_quote {
            i += 2;
            continue;
        } else if !in_quote
            && b == b'-'
            && i + 1 < bytes.len()
            && bytes[i + 1] == b'-'
            && (i == 0 || bytes[i - 1].is_ascii_whitespace())
        {
            return &input[..i];
        }
        i += 1;
    }
    input
}

struct CondParser<'a> {
    src: &'a str,
    pos: usize,
}

impl<'a> CondParser<'a> {
    fn rest(&self) -> &'a str {
        &self.src[self.pos..]
    }
    fn skip_ws(&mut self) {
        while let Some(c) = self.rest().chars().next() {
            if c.is_whitespace() {
                self.pos += c.len_utf8();
            } else {
                break;
            }
        }
    }
    fn eat(&mut self, lit: &str) -> bool {
        self.skip_ws();
        if self.rest().starts_with(lit) {
            self.pos += lit.len();
            true
        } else {
            false
        }
    }
    fn parse_or(&mut self) -> Result<Cond, String> {
        let mut lhs = self.parse_and()?;
        while self.eat("||") {
            let rhs = self.parse_and()?;
            lhs = Cond::Or(Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }
    fn parse_and(&mut self) -> Result<Cond, String> {
        let mut lhs = self.parse_unary()?;
        while self.eat("&&") {
            let rhs = self.parse_unary()?;
            lhs = Cond::And(Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }
    fn parse_unary(&mut self) -> Result<Cond, String> {
        if self.eat("!") {
            let inner = self.parse_unary()?;
            return Ok(Cond::Not(Box::new(inner)));
        }
        self.parse_atom()
    }
    fn parse_atom(&mut self) -> Result<Cond, String> {
        self.skip_ws();
        if self.eat("(") {
            let inner = self.parse_or()?;
            if !self.eat(")") {
                return Err(format!("unclosed `(` in condition `{}`", self.src));
            }
            return Ok(inner);
        }
        let ident = self.parse_ident()?;
        let lower = ident.to_ascii_lowercase();
        match lower.as_str() {
            "true" => Ok(Cond::Bool(true)),
            "false" => Ok(Cond::Bool(false)),
            "os" => {
                let arg = self.parse_paren_arg()?;
                Ok(Cond::Os(arg.trim().to_ascii_lowercase()))
            }
            "arch" => {
                let arg = self.parse_paren_arg()?;
                Ok(Cond::Arch(arg.trim().to_ascii_lowercase()))
            }
            "flag" => {
                let arg = self.parse_paren_arg()?;
                Ok(Cond::Flag(arg.trim().to_ascii_lowercase()))
            }
            "impl" => {
                let arg = self.parse_paren_arg()?;
                let arg = arg.trim();
                // E.g. `ghc >= 8.0 && < 9.12` or `ghc` or `ghc>=9.0`
                let split_idx = arg
                    .find(|c: char| !c.is_ascii_alphanumeric() && c != '-' && c != '_')
                    .unwrap_or(arg.len());
                let compiler = arg[..split_idx].to_ascii_lowercase();
                let range_str = arg[split_idx..].trim();
                let range = if range_str.is_empty() {
                    VersionRange::Any
                } else {
                    VersionRange::parse(range_str)?
                };
                Ok(Cond::Impl { compiler, range })
            }
            _ => Err(format!(
                "unknown condition predicate `{ident}` in `{}`",
                self.src
            )),
        }
    }
    fn parse_ident(&mut self) -> Result<&'a str, String> {
        self.skip_ws();
        let start = self.pos;
        while let Some(c) = self.rest().chars().next() {
            if c.is_ascii_alphanumeric() || c == '_' || c == '-' {
                self.pos += c.len_utf8();
            } else {
                break;
            }
        }
        if self.pos == start {
            return Err(format!(
                "expected condition atom at `{}` in `{}`",
                self.rest(),
                self.src
            ));
        }
        Ok(&self.src[start..self.pos])
    }
    fn parse_paren_arg(&mut self) -> Result<String, String> {
        if !self.eat("(") {
            return Err(format!("expected `(` in condition `{}`", self.src));
        }
        let start = self.pos;
        let mut depth = 1usize;
        while let Some(c) = self.rest().chars().next() {
            self.pos += c.len_utf8();
            match c {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        return Ok(self.src[start..self.pos - 1].to_string());
                    }
                }
                _ => {}
            }
        }
        Err(format!("unclosed `(` in condition `{}`", self.src))
    }
}

// ---------------------------------------------------------------------------
// High-level .cabal AST conversion
// ---------------------------------------------------------------------------

pub fn parse_cabal(input: &str) -> Result<GenericPackageDescription, String> {
    let raw = parse_raw_document(input)?;
    let mut gpd = GenericPackageDescription::default();

    // Pass 1: collect top-level fields (including legacy Cabal 1.0 flat library/build-info fields)
    // and `common` stanzas (raw) so any declaration order works.
    let mut common_raw: HashMap<String, Vec<RawItem>> = HashMap::new();
    let mut top_lib = Library::default();
    let mut has_top_library_field = false;
    let mut has_top_buildinfo_field = false;

    for item in &raw {
        match item {
            RawItem::Field { name, value, .. } => match name.as_str() {
                "cabal-version" => {
                    gpd.cabal_version = value.trim().to_string();
                    gpd.spec_version = parse_spec_version(value);
                }
                "name" => gpd.name = value.trim().to_string(),
                "version" => {
                    gpd.version = Version::parse(value.trim())?;
                }
                "build-type" => {
                    gpd.build_type = match value.trim().to_ascii_lowercase().as_str() {
                        "simple" | "default" | "" => BuildType::Simple,
                        "configure" => BuildType::Configure,
                        "custom" => BuildType::Custom,
                        "hooks" => {
                            gpd.is_hooks_build_type = true;
                            BuildType::Custom
                        }
                        "make" => BuildType::Make,
                        other => return Err(format!("unknown build-type `{other}`")),
                    };
                }
                "license" => gpd.license = value.trim().to_string(),
                "synopsis" => gpd.synopsis = value.trim().to_string(),
                "copyright" => gpd.copyright = value.trim().to_string(),
                "homepage" => gpd.homepage = value.trim().to_string(),
                "data-files" => gpd.data_files.extend(parse_path_list(value)),
                "data-dir" => gpd.data_dir = unquote_token(value.trim()),
                "extra-source-files" => gpd.extra_source_files.extend(parse_path_list(value)),
                other if is_library_only_field(other) => {
                    has_top_library_field = true;
                    apply_library_field(&mut top_lib, other, value)?;
                }
                other if is_buildinfo_field(other) => {
                    has_top_buildinfo_field = true;
                    apply_buildinfo_field(&mut top_lib.build_info, other, value)?;
                }
                _ => {}
            },
            RawItem::Section {
                kind, args, items, ..
            } if kind == "common" => {
                common_raw.insert(args.trim().to_string(), items.clone());
            }
            _ => {}
        }
    }

    // Validate `common` stanza import graph has no cycles.
    let common_names: Vec<String> = common_raw.keys().cloned().collect();
    let mut validated_commons = HashSet::new();
    for cname in &common_names {
        let mut visiting = HashSet::new();
        validate_common_cycles(cname, &common_raw, &mut validated_commons, &mut visiting)?;
    }

    // Pass 2: parse flags, custom-setup, and components.
    for item in &raw {
        let RawItem::Section {
            kind, args, items, ..
        } = item
        else {
            continue;
        };
        match kind.as_str() {
            "flag" => {
                let mut decl = FlagDecl {
                    name: args.trim().to_ascii_lowercase(),
                    description: String::new(),
                    default: true,
                    manual: false,
                };
                for sub in items {
                    if let RawItem::Field { name, value, .. } = sub {
                        match name.as_str() {
                            "description" => decl.description = value.trim().to_string(),
                            "default" => decl.default = parse_bool(value).unwrap_or(true),
                            "manual" => decl.manual = parse_bool(value).unwrap_or(false),
                            _ => {}
                        }
                    }
                }
                gpd.flags.push(decl);
            }
            "custom-setup" => {
                let mut setup = SetupBuildInfo::default();
                for sub in items {
                    if let RawItem::Field { name, value, .. } = sub {
                        if name == "setup-depends" {
                            setup.setup_depends.extend(parse_dependencies(value)?);
                        }
                    }
                }
                gpd.custom_setup = Some(setup);
            }
            "library" => {
                let mut visiting = HashSet::new();
                let tree = parse_cond_tree::<Library>(
                    items,
                    &common_raw,
                    apply_library_field,
                    &mut visiting,
                )?;
                let subname = args.trim();
                if subname.is_empty() {
                    gpd.library = Some(tree);
                } else {
                    gpd.sub_libraries.push((subname.to_string(), tree));
                }
            }
            "executable" => {
                let mut visiting = HashSet::new();
                let tree = parse_cond_tree::<Executable>(
                    items,
                    &common_raw,
                    apply_exe_field,
                    &mut visiting,
                )?;
                gpd.executables.push((args.trim().to_string(), tree));
            }
            "test-suite" => {
                let mut visiting = HashSet::new();
                let tree = parse_cond_tree::<TestSuite>(
                    items,
                    &common_raw,
                    apply_test_field,
                    &mut visiting,
                )?;
                gpd.test_suites.push((args.trim().to_string(), tree));
            }
            "benchmark" => {
                let mut visiting = HashSet::new();
                let tree = parse_cond_tree::<Benchmark>(
                    items,
                    &common_raw,
                    apply_bench_field,
                    &mut visiting,
                )?;
                gpd.benchmarks.push((args.trim().to_string(), tree));
            }
            "foreign-library" => {
                let mut visiting = HashSet::new();
                let tree = parse_cond_tree::<Library>(
                    items,
                    &common_raw,
                    apply_library_field,
                    &mut visiting,
                )?;
                gpd.foreign_libraries.push((args.trim().to_string(), tree));
            }
            _ => {}
        }
    }

    // Legacy Cabal 1.0 flat `.cabal` format (e.g. `erf-2.0.0.0.cabal`):
    // Top-level library/build-info fields define an implicit default `library` component when
    // no explicit `library` section exists, and top-level `build-depends` also apply to
    // `executable` stanzas in the same flat file.
    if gpd.library.is_none()
        && (has_top_library_field
            || (has_top_buildinfo_field
                && gpd.executables.is_empty()
                && gpd.sub_libraries.is_empty()))
    {
        gpd.library = Some(CondTree {
            data: top_lib.clone(),
            branches: Vec::new(),
        });
    }
    if !top_lib.build_info.build_depends.is_empty() {
        for (_, exe_tree) in &mut gpd.executables {
            for dep in &top_lib.build_info.build_depends {
                if !exe_tree.data.build_info.build_depends.contains(dep) {
                    exe_tree.data.build_info.build_depends.push(dep.clone());
                }
            }
        }
    }

    if gpd.name.is_empty() {
        return Err("missing `name:` field in .cabal file".into());
    }
    Ok(gpd)
}

fn is_library_only_field(name: &str) -> bool {
    matches!(
        name,
        "exposed-modules" | "reexported-modules" | "visibility" | "exposed"
    )
}

fn is_buildinfo_field(name: &str) -> bool {
    matches!(
        name,
        "buildable"
            | "build-depends"
            | "build-tool-depends"
            | "build-tools"
            | "hs-source-dirs"
            | "hs-source-dir"
            | "other-modules"
            | "autogen-modules"
            | "default-language"
            | "default-extensions"
            | "extensions"
            | "other-extensions"
            | "ghc-options"
            | "cpp-options"
            | "cc-options"
            | "cxx-options"
            | "ld-options"
            | "hsc2hs-options"
            | "c-sources"
            | "cxx-sources"
            | "asm-sources"
            | "cmm-sources"
            | "js-sources"
            | "include-dirs"
            | "includes"
            | "install-includes"
            | "extra-libraries"
            | "extra-lib-dirs"
            | "pkgconfig-depends"
            | "frameworks"
            | "extra-framework-dirs"
            | "mixins"
    )
}

fn validate_common_cycles(
    name: &str,
    raw_map: &HashMap<String, Vec<RawItem>>,
    validated: &mut HashSet<String>,
    visiting: &mut HashSet<String>,
) -> Result<(), String> {
    if validated.contains(name) {
        return Ok(());
    }
    if !visiting.insert(name.to_string()) {
        return Err(format!("cyclic common stanza import `{name}`"));
    }
    if let Some(items) = raw_map.get(name) {
        for dep in collect_imports(items) {
            validate_common_cycles(&dep, raw_map, validated, visiting)?;
        }
    }
    visiting.remove(name);
    validated.insert(name.to_string());
    Ok(())
}

fn collect_imports(items: &[RawItem]) -> Vec<String> {
    let mut out = Vec::new();
    for item in items {
        match item {
            RawItem::Field { name, value, .. } if name == "import" => {
                out.extend(parse_comma_or_space_list(value));
            }
            RawItem::Section { items, .. } => {
                out.extend(collect_imports(items));
            }
            _ => {}
        }
    }
    out
}

fn parse_cond_tree<T: Mergeable>(
    items: &[RawItem],
    common_raw: &HashMap<String, Vec<RawItem>>,
    apply_field: fn(&mut T, &str, &str) -> Result<(), String>,
    visiting_commons: &mut HashSet<String>,
) -> Result<CondTree<T>, String> {
    let mut tree = CondTree::<T>::default();
    let mut i = 0;
    while i < items.len() {
        match &items[i] {
            RawItem::Field { name, value, .. } => {
                if name == "import" {
                    for cname in parse_comma_or_space_list(value) {
                        if let Some(c_items) = common_raw.get(&cname) {
                            if !visiting_commons.insert(cname.clone()) {
                                return Err(format!("cyclic common stanza import `{cname}`"));
                            }
                            let sub = parse_cond_tree::<T>(
                                c_items,
                                common_raw,
                                apply_field,
                                visiting_commons,
                            )?;
                            visiting_commons.remove(&cname);
                            tree.data.merge_from(&sub.data);
                            tree.branches.extend(sub.branches);
                        }
                    }
                } else {
                    apply_field(&mut tree.data, name, value)?;
                }
                i += 1;
            }
            RawItem::Section {
                kind,
                args,
                items: body,
                ..
            } if kind == "if" => {
                let cond = parse_cond(args)?;
                let if_true = parse_cond_tree::<T>(body, common_raw, apply_field, visiting_commons)?;
                // Collect chained `elif` / `else` sections immediately following!
                let mut chain: Vec<(Option<Cond>, CondTree<T>)> = Vec::new();
                i += 1;
                while i < items.len() {
                    if let RawItem::Section {
                        kind: k2,
                        args: a2,
                        items: b2,
                        ..
                    } = &items[i]
                    {
                        if k2 == "elif" {
                            let c2 = parse_cond(a2)?;
                            let t2 = parse_cond_tree::<T>(
                                b2,
                                common_raw,
                                apply_field,
                                visiting_commons,
                            )?;
                            chain.push((Some(c2), t2));
                            i += 1;
                            continue;
                        } else if k2 == "else" {
                            let t2 = parse_cond_tree::<T>(
                                b2,
                                common_raw,
                                apply_field,
                                visiting_commons,
                            )?;
                            chain.push((None, t2));
                            i += 1;
                            break;
                        }
                    }
                    break;
                }
                // Fold chain right-to-left into nested `if_false`
                let mut if_false: Option<CondTree<T>> = None;
                for (opt_c, branch_tree) in chain.into_iter().rev() {
                    match opt_c {
                        None => if_false = Some(branch_tree),
                        Some(c) => {
                            if_false = Some(CondTree {
                                data: T::default(),
                                branches: vec![CondBranch {
                                    cond: c,
                                    if_true: branch_tree,
                                    if_false,
                                }],
                            });
                        }
                    }
                }
                tree.branches.push(CondBranch {
                    cond,
                    if_true,
                    if_false,
                });
            }
            _ => {
                i += 1;
            }
        }
    }
    Ok(tree)
}

fn apply_library_field(lib: &mut Library, name: &str, value: &str) -> Result<(), String> {
    match name {
        "visibility" => lib.visibility = value.trim().to_ascii_lowercase(),
        "exposed-modules" => lib.exposed_modules.extend(parse_module_list(value)),
        "reexported-modules" => lib.reexported_modules.extend(parse_reexported_modules(value)),
        _ => apply_buildinfo_field(&mut lib.build_info, name, value)?,
    }
    Ok(())
}

fn apply_exe_field(exe: &mut Executable, name: &str, value: &str) -> Result<(), String> {
    match name {
        "main-is" => exe.main_is = unquote_token(value.trim()),
        _ => apply_buildinfo_field(&mut exe.build_info, name, value)?,
    }
    Ok(())
}

fn apply_test_field(ts: &mut TestSuite, name: &str, value: &str) -> Result<(), String> {
    match name {
        "type" => ts.test_type = value.trim().to_string(),
        "main-is" => ts.main_is = unquote_token(value.trim()),
        "test-module" => ts.test_module = value.trim().to_string(),
        _ => apply_buildinfo_field(&mut ts.build_info, name, value)?,
    }
    Ok(())
}

fn apply_bench_field(b: &mut Benchmark, name: &str, value: &str) -> Result<(), String> {
    match name {
        "type" => b.bench_type = value.trim().to_string(),
        "main-is" => b.main_is = unquote_token(value.trim()),
        _ => apply_buildinfo_field(&mut b.build_info, name, value)?,
    }
    Ok(())
}

pub fn apply_buildinfo_field(bi: &mut BuildInfo, name: &str, value: &str) -> Result<(), String> {
    match name {
        "buildable" => {
            if let Some(b) = parse_bool(value) {
                bi.buildable = Some(bi.buildable.unwrap_or(true) && b);
            }
        }
        "build-depends" => bi.build_depends.extend(parse_dependencies(value)?),
        "build-tool-depends" => bi.build_tool_depends.extend(parse_build_tool_depends(value)),
        "build-tools" => bi.build_tools.extend(parse_legacy_build_tools(value)),
        "hs-source-dirs" | "hs-source-dir" => bi.hs_source_dirs.extend(parse_path_list(value)),
        "other-modules" => bi.other_modules.extend(parse_module_list(value)),
        "autogen-modules" => bi.autogen_modules.extend(parse_module_list(value)),
        "default-language" => {
            let v = value.trim();
            if !v.is_empty() {
                bi.default_language = Some(v.to_string());
            }
        }
        "default-extensions" | "extensions" => {
            bi.default_extensions.extend(parse_comma_or_space_list(value));
        }
        "other-extensions" => bi.other_extensions.extend(parse_comma_or_space_list(value)),
        "ghc-options" => bi.ghc_options.extend(split_option_tokens(value)),
        "cpp-options" => bi.cpp_options.extend(split_option_tokens(value)),
        "cc-options" => bi.cc_options.extend(split_option_tokens(value)),
        "cxx-options" => bi.cxx_options.extend(split_shell_words(value)),
        "ld-options" => bi.ld_options.extend(split_shell_words(value)),
        "hsc2hs-options" => bi.hsc2hs_options.extend(split_shell_words(value)),
        "c-sources" => bi.c_sources.extend(parse_path_list(value)),
        "cxx-sources" => bi.cxx_sources.extend(parse_path_list(value)),
        "asm-sources" => bi.asm_sources.extend(parse_path_list(value)),
        "cmm-sources" => bi.cmm_sources.extend(parse_path_list(value)),
        "js-sources" => bi.js_sources.extend(parse_path_list(value)),
        "include-dirs" => bi.include_dirs.extend(parse_path_list(value)),
        "includes" => bi.includes.extend(parse_path_list(value)),
        "install-includes" => bi.install_includes.extend(parse_path_list(value)),
        "extra-libraries" => bi.extra_libraries.extend(parse_comma_or_space_list(value)),
        "extra-lib-dirs" => bi.extra_lib_dirs.extend(parse_path_list(value)),
        "pkgconfig-depends" => bi.pkgconfig_depends.extend(parse_pkgconfig_depends(value)),
        "frameworks" => bi.frameworks.extend(parse_comma_or_space_list(value)),
        "extra-framework-dirs" => bi.extra_framework_dirs.extend(parse_path_list(value)),
        "mixins" => {
            for item in split_top_level_commas(value) {
                let s = item.trim();
                if !s.is_empty() {
                    bi.mixins.push(s.to_string());
                }
            }
        }
        _ => {}
    }
    Ok(())
}

// ---------------------------------------------------------------------------
// Field-value helpers
// ---------------------------------------------------------------------------

fn parse_spec_version(s: &str) -> Option<Version> {
    let s = s.trim();
    if let Ok(v) = Version::parse(s) {
        return Some(v);
    }
    // Pre-2.2 syntax: `>= 1.10`
    let stripped = s.trim_start_matches(|c: char| !c.is_ascii_digit());
    let ver_part: String = stripped
        .chars()
        .take_while(|c| c.is_ascii_digit() || *c == '.')
        .collect();
    Version::parse(&ver_part).ok()
}

pub fn parse_bool(s: &str) -> Option<bool> {
    match s.trim().to_ascii_lowercase().as_str() {
        "true" => Some(true),
        "false" => Some(false),
        _ => None,
    }
}

pub fn unquote_token(s: &str) -> String {
    let s = s.trim();
    if s.len() >= 2 && s.starts_with('"') && s.ends_with('"') {
        let inner = &s[1..s.len() - 1];
        let mut out = String::with_capacity(inner.len());
        let mut chars = inner.chars();
        while let Some(c) = chars.next() {
            if c == '\\' {
                if let Some(n) = chars.next() {
                    out.push(n);
                }
            } else {
                out.push(c);
            }
        }
        out
    } else {
        s.to_string()
    }
}

/// Splits comma-separated items while respecting `{ ... }`, `( ... )`, and `"..."`.
pub fn split_top_level_commas(input: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut in_quote = false;
    let mut brace_depth = 0usize;
    let mut paren_depth = 0usize;
    let mut chars = input.chars();
    while let Some(c) = chars.next() {
        match c {
            '"' => {
                in_quote = !in_quote;
                cur.push(c);
            }
            '\\' if in_quote => {
                cur.push(c);
                if let Some(n) = chars.next() {
                    cur.push(n);
                }
            }
            '{' if !in_quote => {
                brace_depth += 1;
                cur.push(c);
            }
            '}' if !in_quote => {
                brace_depth = brace_depth.saturating_sub(1);
                cur.push(c);
            }
            '(' if !in_quote => {
                paren_depth += 1;
                cur.push(c);
            }
            ')' if !in_quote => {
                paren_depth = paren_depth.saturating_sub(1);
                cur.push(c);
            }
            ',' if !in_quote && brace_depth == 0 && paren_depth == 0 => {
                let s = cur.trim().to_string();
                if !s.is_empty() {
                    out.push(s);
                }
                cur.clear();
            }
            _ => cur.push(c),
        }
    }
    let s = cur.trim().to_string();
    if !s.is_empty() {
        out.push(s);
    }
    out
}

/// Parses a `build-depends` field value.
pub fn parse_dependencies(input: &str) -> Result<Vec<Dependency>, String> {
    let mut deps = Vec::new();
    for raw_item in split_top_level_commas(input) {
        let item = raw_item.trim();
        if item.is_empty() {
            continue;
        }
        // Parse package name: `[A-Za-z0-9-]+`
        let pkg_end = item
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '-')
            .unwrap_or(item.len());
        let package = item[..pkg_end].trim().to_string();
        if package.is_empty() {
            continue;
        }
        let mut rest = item[pkg_end..].trim_start();
        let mut sublibs = Vec::new();
        if let Some(after_colon) = rest.strip_prefix(':') {
            let after_colon = after_colon.trim_start();
            if let Some(after_brace) = after_colon.strip_prefix('{') {
                if let Some(close) = after_brace.find('}') {
                    for s in after_brace[..close].split(',') {
                        let s = s.trim();
                        if !s.is_empty() {
                            if s == package {
                                sublibs.push(String::new());
                            } else {
                                sublibs.push(s.to_string());
                            }
                        }
                    }
                    rest = after_brace[close + 1..].trim_start();
                }
            } else {
                let sub_end = after_colon
                    .find(|c: char| !c.is_ascii_alphanumeric() && c != '-' && c != '_')
                    .unwrap_or(after_colon.len());
                let sub = after_colon[..sub_end].trim();
                if !sub.is_empty() {
                    if sub == package {
                        sublibs.push(String::new());
                    } else {
                        sublibs.push(sub.to_string());
                    }
                }
                rest = after_colon[sub_end..].trim_start();
            }
        }
        let range = if rest.is_empty() {
            VersionRange::Any
        } else {
            VersionRange::parse(rest).unwrap_or(VersionRange::Any)
        };
        deps.push(Dependency {
            package,
            sublibs,
            range,
        });
    }
    Ok(deps)
}

fn parse_build_tool_depends(input: &str) -> Vec<ExeDependency> {
    let mut out = Vec::new();
    for item in split_top_level_commas(input) {
        let item = item.trim();
        let Some((lhs, rhs)) = item.split_once(':') else {
            continue;
        };
        let package = lhs.trim().to_string();
        let rhs = rhs.trim();
        let exe_end = rhs
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '-' && c != '_')
            .unwrap_or(rhs.len());
        let exe = rhs[..exe_end].trim().to_string();
        let range_str = rhs[exe_end..].trim();
        let range = if range_str.is_empty() {
            VersionRange::Any
        } else {
            VersionRange::parse(range_str).unwrap_or(VersionRange::Any)
        };
        if !package.is_empty() && !exe.is_empty() {
            out.push(ExeDependency {
                package,
                exe,
                range,
            });
        }
    }
    out
}

fn parse_legacy_build_tools(input: &str) -> Vec<ExeDependency> {
    let mut out = Vec::new();
    for item in split_top_level_commas(input) {
        let item = item.trim();
        let end = item
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '-' && c != '_')
            .unwrap_or(item.len());
        let tool = item[..end].trim();
        let range_str = item[end..].trim();
        let range = if range_str.is_empty() {
            VersionRange::Any
        } else {
            VersionRange::parse(range_str).unwrap_or(VersionRange::Any)
        };
        let (pkg, exe) = match tool {
            "alex" => ("alex", "alex"),
            "happy" => ("happy", "happy"),
            "hsc2hs" => ("hsc2hs", "hsc2hs"),
            "c2hs" => ("c2hs", "c2hs"),
            "cpphs" => ("cpphs", "cpphs"),
            "hspec-discover" => ("hspec-discover", "hspec-discover"),
            "tasty-discover" => ("tasty-discover", "tasty-discover"),
            "" => continue,
            other => (other, other),
        };
        out.push(ExeDependency {
            package: pkg.to_string(),
            exe: exe.to_string(),
            range,
        });
    }
    out
}

fn parse_pkgconfig_depends(input: &str) -> Vec<PkgConfigDep> {
    let mut out = Vec::new();
    for item in split_top_level_commas(input) {
        let item = item.trim();
        let end = item
            .find(|c: char| c.is_whitespace() || matches!(c, '=' | '>' | '<' | '^'))
            .unwrap_or(item.len());
        let name = item[..end].trim().to_string();
        let rest = item[end..].trim();
        let range = if rest.is_empty() {
            VersionRange::Any
        } else {
            VersionRange::parse(rest).unwrap_or(VersionRange::Any)
        };
        if !name.is_empty() {
            out.push(PkgConfigDep { name, range });
        }
    }
    out
}

fn parse_reexported_modules(input: &str) -> Vec<ModuleReexport> {
    let mut out = Vec::new();
    for item in split_top_level_commas(input) {
        let words: Vec<&str> = item.split_whitespace().collect();
        if words.is_empty() {
            continue;
        }
        let (orig_pkg, orig_name) = match words[0].split_once(':') {
            Some((p, m)) => (Some(p.to_string()), m.to_string()),
            None => (None, words[0].to_string()),
        };
        let exposed_name = if words.len() >= 3 && words[1] == "as" {
            words[2].to_string()
        } else {
            orig_name.clone()
        };
        out.push(ModuleReexport {
            original_pkg: orig_pkg,
            original_name: orig_name,
            exposed_name,
        });
    }
    out
}

pub fn parse_module_list(input: &str) -> Vec<String> {
    parse_comma_or_space_list(input)
}

pub fn parse_comma_or_space_list(input: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut in_quote = false;
    let mut chars = input.chars();
    while let Some(c) = chars.next() {
        match c {
            '"' => in_quote = !in_quote,
            '\\' if in_quote => {
                if let Some(n) = chars.next() {
                    cur.push(n);
                }
            }
            ',' | ' ' | '\t' | '\n' | '\r' if !in_quote => {
                if !cur.is_empty() {
                    out.push(std::mem::take(&mut cur));
                }
            }
            _ => cur.push(c),
        }
    }
    if !cur.is_empty() {
        out.push(cur);
    }
    out
}

pub fn parse_path_list(input: &str) -> Vec<String> {
    // In Cabal, path lists (hs-source-dirs, c-sources, data-files, include-dirs) can be comma- or
    // newline/whitespace-separated with quoted paths `"dir with spaces"`.
    parse_comma_or_space_list(input)
}

/// Splits an options field (`ghc-options`, `cpp-options`, `cc-options`) as Cabal does: a token
/// starting with `"` is a Haskell string literal, any other is a run of non-space characters
/// kept as written (koka's `cpp-options: -DKOKA_MAIN="koka"` defines `KOKA_MAIN` as `"koka"`).
pub fn split_option_tokens(input: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut chars = input.chars().peekable();
    loop {
        while chars.peek().is_some_and(|c| c.is_whitespace()) {
            chars.next();
        }
        let Some(&first) = chars.peek() else { break };
        let mut cur = String::new();
        if first == '"' {
            chars.next();
            while let Some(c) = chars.next() {
                match c {
                    '"' => break,
                    '\\' => match chars.next() {
                        Some('n') => cur.push('\n'),
                        Some('t') => cur.push('\t'),
                        Some(n) => cur.push(n),
                        None => {}
                    },
                    c => cur.push(c),
                }
            }
        } else {
            while let Some(&c) = chars.peek() {
                if c.is_whitespace() {
                    break;
                }
                cur.push(c);
                chars.next();
            }
        }
        out.push(cur);
    }
    out
}

/// Splits shell-like option lists (`ghc-options`, `cc-options`, `ld-options`) respecting quotes.
pub fn split_shell_words(input: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut quote: Option<char> = None;
    let mut has_tok = false;
    let mut chars = input.chars();
    while let Some(c) = chars.next() {
        match (quote, c) {
            (Some(q), c) if c == q => {
                quote = None;
                has_tok = true;
            }
            (Some('"'), '\\') => {
                if let Some(n) = chars.next() {
                    cur.push(n);
                    has_tok = true;
                }
            }
            (Some(_), c) => {
                cur.push(c);
                has_tok = true;
            }
            (None, '"' | '\'') => {
                quote = Some(c);
                has_tok = true;
            }
            (None, '\\') => {
                if let Some(n) = chars.next() {
                    cur.push(n);
                    has_tok = true;
                }
            }
            (None, c) if c.is_whitespace() => {
                if has_tok || !cur.is_empty() {
                    out.push(std::mem::take(&mut cur));
                    has_tok = false;
                }
            }
            (None, c) => {
                cur.push(c);
                has_tok = true;
            }
        }
    }
    if has_tok || !cur.is_empty() {
        out.push(cur);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_common_flags_elif_sublib_and_braces() {
        let cabal = r#"
cabal-version: 3.0
name: demo-pkg
version: 1.2.3
build-type: Simple
data-files: data/*.txt

flag fast
  description: Enable fast path
  default: True
  manual: False

common shared
  default-language: GHC2021
  ghc-options: -Wall
  if flag(fast)
    cpp-options: -DFAST

library
  import: shared
  exposed-modules: Demo.Core
  hs-source-dirs: src
  build-depends:
    , base ^>= 4.21
    , demo-pkg:internal
    , happy-lib:{backend-lalr, grammar} >= 2.0
  if os(linux) && impl(ghc >= 9.10) {
    build-depends: unix >= 2.8
  } elif os(osx) {
    build-depends: directory
  } else {
    buildable: False
  }

library internal
  import: shared
  visibility: private
  exposed-modules: Demo.Internal
  reexported-modules: Data.List as Demo.List
  hs-source-dirs: internal
  build-depends: base

executable demo
  import: shared
  main-is: Main.hs
  hs-source-dirs: app
  build-depends: base, demo-pkg
"#;
        let gpd = parse_cabal(cabal).unwrap();
        assert_eq!(gpd.name, "demo-pkg");
        assert_eq!(gpd.version, Version::new(vec![1, 2, 3]));
        assert_eq!(gpd.flags.len(), 1);
        assert_eq!(gpd.sub_libraries.len(), 1);
        assert_eq!(gpd.sub_libraries[0].0, "internal");

        let env = EvalEnv::default();
        let flags = gpd.default_flags();
        let lib = gpd.library.as_ref().unwrap().evaluate(&env, &flags);
        assert!(lib.build_info.is_buildable());
        assert_eq!(lib.build_info.default_language.as_deref(), Some("GHC2021"));
        assert!(lib.build_info.cpp_options.contains(&"-DFAST".to_string()));
        assert_eq!(
            split_option_tokens(r#"-DKOKA_MAIN="koka" "-DX=a b" -O2"#),
            vec![r#"-DKOKA_MAIN="koka""#.to_string(), "-DX=a b".to_string(), "-O2".to_string()]
        );
        assert!(lib.build_info.build_depends.iter().any(|d| d.package == "unix"));
        let happy = lib
            .build_info
            .build_depends
            .iter()
            .find(|d| d.package == "happy-lib")
            .unwrap();
        assert_eq!(happy.sublibs, vec!["backend-lalr", "grammar"]);
    }
}
