//! `cabal.project`, `cabal.project.local`, `cabal.project.freeze`, and `~/.hsc/cabal/config`
//! parser and precedence merger.

use crate::syntax::cabal::{
    parse_bool, parse_comma_or_space_list, parse_cond, parse_path_list, parse_raw_document,
    split_shell_words, split_top_level_commas, EvalEnv, RawItem,
};
use crate::syntax::version::VersionRange;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug, Default)]
pub struct ProjectConfig {
    pub packages: Vec<String>,
    pub optional_packages: Vec<String>,
    pub source_repo_packages: Vec<SourceRepoPackage>,
    pub constraints: Vec<Constraint>,
    pub allow_newer: Vec<AllowBoundSpec>,
    pub allow_older: Vec<AllowBoundSpec>,
    pub package_settings: BTreeMap<String, PackageSettings>,
    /// Top-level `flags:` in `cabal.project`, applied to local packages that declare the flag.
    pub default_flags: BTreeMap<String, bool>,
    /// `program-options { ghc-options: ... }` applied to local packages.
    pub program_ghc_options: Vec<String>,
    pub optimization: Option<u8>,
    pub with_compiler: Option<PathBuf>,
    pub store_dir: Option<PathBuf>,
    pub builddir: Option<PathBuf>,
    pub jobs: Option<usize>,
    pub tests: Option<bool>,
    pub benchmarks: Option<bool>,
    pub index_state: Option<String>,
    pub write_ghc_env_files: Option<String>,
    pub reuse_cabal_packages: Option<bool>,
    pub offline: Option<bool>,
    pub hsc_backend: Option<String>,
    pub extra_package_dbs: Vec<PathBuf>,
}

#[derive(Clone, Debug, Default)]
pub struct SourceRepoPackage {
    pub repo_type: String,
    pub location: String,
    pub tag: Option<String>,
    pub subdirs: Vec<String>,
}

#[derive(Clone, Debug, Default)]
pub struct PackageSettings {
    pub ghc_options: Vec<String>,
    pub flags: BTreeMap<String, bool>,
    pub optimization: Option<u8>,
    pub tests: Option<bool>,
    pub benchmarks: Option<bool>,
    pub extra_include_dirs: Vec<PathBuf>,
    pub extra_lib_dirs: Vec<PathBuf>,
    pub configure_options: Vec<String>,
    pub hsc2hs_options: Vec<String>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ConstraintScope {
    Any,
    Setup,
    Pkg(String),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ConstraintKind {
    Version(VersionRange),
    Flags(Vec<(String, bool)>),
    Installed,
    Source,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Constraint {
    pub scope: ConstraintScope,
    pub package: String,
    pub kind: ConstraintKind,
}

/// An `allow-newer` / `allow-older` scope: `(depender, dep)`, where `None` means wildcard (`*`/`all`).
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct AllowBoundSpec {
    pub depender: Option<String>,
    pub dep: Option<String>,
    pub negate_all: bool, // `none` resets prior allow-newer specs
}

impl AllowBoundSpec {
    pub fn matches(&self, depender: &str, dep: &str) -> bool {
        if self.negate_all {
            return false;
        }
        let d1 = self.depender.as_deref().is_none_or(|p| p == depender);
        let d2 = self.dep.as_deref().is_none_or(|p| p == dep);
        d1 && d2
    }
}

/// Checks whether a list of `AllowBoundSpec` (evaluated in order, respecting `none`) allows ignoring
/// bounds from `depender` on `dep`.
pub fn bound_allowed(specs: &[AllowBoundSpec], depender: &str, dep: &str) -> bool {
    let mut allowed = false;
    for s in specs {
        if s.negate_all {
            allowed = false;
        } else if s.matches(depender, dep) {
            allowed = true;
        }
    }
    allowed
}

impl PackageSettings {
    pub fn merge_from(&mut self, other: &PackageSettings) {
        self.ghc_options.extend(other.ghc_options.iter().cloned());
        for (k, &v) in &other.flags {
            self.flags.insert(k.clone(), v);
        }
        if other.optimization.is_some() {
            self.optimization = other.optimization;
        }
        if other.tests.is_some() {
            self.tests = other.tests;
        }
        if other.benchmarks.is_some() {
            self.benchmarks = other.benchmarks;
        }
        self.extra_include_dirs
            .extend(other.extra_include_dirs.iter().cloned());
        self.extra_lib_dirs
            .extend(other.extra_lib_dirs.iter().cloned());
        self.configure_options
            .extend(other.configure_options.iter().cloned());
        self.hsc2hs_options
            .extend(other.hsc2hs_options.iter().cloned());
    }
}

impl ProjectConfig {
    /// Merges higher-precedence `other` on top of `self`.
    pub fn merge_from(&mut self, other: &ProjectConfig) {
        if !other.packages.is_empty() {
            self.packages.extend(other.packages.iter().cloned());
        }
        self.optional_packages
            .extend(other.optional_packages.iter().cloned());
        self.source_repo_packages
            .extend(other.source_repo_packages.iter().cloned());
        self.constraints.extend(other.constraints.iter().cloned());
        self.allow_newer.extend(other.allow_newer.iter().cloned());
        self.allow_older.extend(other.allow_older.iter().cloned());
        for (pkg, st) in &other.package_settings {
            self.package_settings
                .entry(pkg.clone())
                .or_default()
                .merge_from(st);
        }
        for (k, &v) in &other.default_flags {
            self.default_flags.insert(k.clone(), v);
        }
        self.program_ghc_options
            .extend(other.program_ghc_options.iter().cloned());
        if other.optimization.is_some() {
            self.optimization = other.optimization;
        }
        if other.with_compiler.is_some() {
            self.with_compiler = other.with_compiler.clone();
        }
        if other.store_dir.is_some() {
            self.store_dir = other.store_dir.clone();
        }
        if other.builddir.is_some() {
            self.builddir = other.builddir.clone();
        }
        if other.jobs.is_some() {
            self.jobs = other.jobs;
        }
        if other.tests.is_some() {
            self.tests = other.tests;
        }
        if other.benchmarks.is_some() {
            self.benchmarks = other.benchmarks;
        }
        if other.index_state.is_some() {
            self.index_state = other.index_state.clone();
        }
        if other.write_ghc_env_files.is_some() {
            self.write_ghc_env_files = other.write_ghc_env_files.clone();
        }
        if other.reuse_cabal_packages.is_some() {
            self.reuse_cabal_packages = other.reuse_cabal_packages;
        }
        if other.offline.is_some() {
            self.offline = other.offline;
        }
        if other.hsc_backend.is_some() {
            self.hsc_backend = other.hsc_backend.clone();
        }
        self.extra_package_dbs
            .extend(other.extra_package_dbs.iter().cloned());
    }

    /// Returns merged `PackageSettings` for `pkg_name` (applying `package *` then `package <name>`).
    pub fn settings_for(&self, pkg_name: &str) -> PackageSettings {
        let mut out = PackageSettings::default();
        if let Some(star) = self.package_settings.get("*") {
            out.merge_from(star);
        }
        if let Some(specific) = self.package_settings.get(pkg_name) {
            out.merge_from(specific);
        }
        out
    }

    /// Collects all explicit flag pins for `pkg_name` from both `constraints:` and `package <name> flags:`.
    pub fn flag_constraints_for(&self, pkg_name: &str) -> BTreeMap<String, bool> {
        let mut out = BTreeMap::new();
        for c in &self.constraints {
            if c.package == pkg_name && matches!(c.scope, ConstraintScope::Any) {
                if let ConstraintKind::Flags(ref fs) = c.kind {
                    for (name, val) in fs {
                        out.insert(name.to_ascii_lowercase(), *val);
                    }
                }
            }
        }
        let st = self.settings_for(pkg_name);
        for (name, val) in st.flags {
            out.insert(name.to_ascii_lowercase(), val);
        }
        out
    }
}

pub fn parse_project_file(path: &Path) -> Result<ProjectConfig, String> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| format!("{}: {e}", path.display()))?;
    let base_dir = path.parent().unwrap_or(Path::new("."));
    parse_project_str(&text, Some(base_dir))
}

pub fn parse_project_str(input: &str, base_dir: Option<&Path>) -> Result<ProjectConfig, String> {
    let raw = parse_raw_document(input)?;
    let mut cfg = ProjectConfig::default();
    let env = EvalEnv::default();
    apply_project_items(&raw, &mut cfg, base_dir, &env)?;
    Ok(cfg)
}

fn apply_project_items(
    raw: &[RawItem],
    cfg: &mut ProjectConfig,
    base_dir: Option<&Path>,
    env: &EvalEnv,
) -> Result<(), String> {
    let empty_flags = BTreeMap::new();
    let mut prev_if_taken: Option<bool> = None;

    for item in raw {
        match item {
            RawItem::Field { name, value, .. } => {
                prev_if_taken = None;
                match name.as_str() {
                    "import" => {
                        if let Some(dir) = base_dir {
                            for imp in parse_path_list(value) {
                                let imp_path = dir.join(&imp);
                                if imp_path.is_file() {
                                    let sub = parse_project_file(&imp_path)?;
                                    cfg.merge_from(&sub);
                                }
                            }
                        }
                    }
                    "packages" => cfg.packages.extend(parse_path_list(value)),
                    "optional-packages" => cfg.optional_packages.extend(parse_path_list(value)),
                    "flags" => {
                        for (f, b) in parse_flag_assignments(value) {
                            cfg.default_flags.insert(f, b);
                        }
                    }
                    "constraints" => {
                        for entry in split_top_level_commas(value) {
                            if let Some(c) = parse_constraint(&entry)? {
                                cfg.constraints.push(c);
                            }
                        }
                    }
                    "allow-newer" => {
                        cfg.allow_newer.extend(parse_allow_bounds(value));
                    }
                    "allow-older" => {
                        cfg.allow_older.extend(parse_allow_bounds(value));
                    }
                    "optimization" => {
                        cfg.optimization = parse_opt_level(value);
                    }
                    "disable-optimization" => {
                        if parse_bool(value) == Some(true) {
                            cfg.optimization = Some(0);
                        }
                    }
                    "with-compiler" => {
                        let v = value.trim();
                        if !v.is_empty() {
                            cfg.with_compiler = Some(PathBuf::from(v));
                        }
                    }
                    "store-dir" => {
                        let v = value.trim();
                        if !v.is_empty() {
                            cfg.store_dir = Some(PathBuf::from(v));
                        }
                    }
                    "builddir" => {
                        let v = value.trim();
                        if !v.is_empty() {
                            cfg.builddir = Some(PathBuf::from(v));
                        }
                    }
                    "jobs" => {
                        let v = value.trim();
                        if v == "$ncpus" {
                            cfg.jobs = Some(
                                std::thread::available_parallelism()
                                    .map(|n| n.get())
                                    .unwrap_or(4),
                            );
                        } else if let Ok(n) = v.parse::<usize>() {
                            cfg.jobs = Some(n.max(1));
                        }
                    }
                    "tests" => cfg.tests = parse_bool(value),
                    "benchmarks" => cfg.benchmarks = parse_bool(value),
                    "index-state" => {
                        let v = value.trim();
                        if !v.is_empty() {
                            cfg.index_state = Some(v.to_string());
                        }
                    }
                    "write-ghc-environment-files" => {
                        cfg.write_ghc_env_files = Some(value.trim().to_ascii_lowercase());
                    }
                    "reuse-cabal-packages" => cfg.reuse_cabal_packages = parse_bool(value),
                    "offline" => cfg.offline = parse_bool(value),
                    "hsc-backend" => cfg.hsc_backend = Some(value.trim().to_ascii_lowercase()),
                    "package-dbs" => {
                        for p in parse_path_list(value) {
                            cfg.extra_package_dbs.push(PathBuf::from(p));
                        }
                    }
                    _ => {}
                }
            }
            RawItem::Section {
                kind, args, items, ..
            } => match kind.as_str() {
                "if" => {
                    let taken = parse_cond(args)
                        .map(|c| c.eval(env, &empty_flags))
                        .unwrap_or(false);
                    if taken {
                        apply_project_items(items, cfg, base_dir, env)?;
                    }
                    prev_if_taken = Some(taken);
                }
                "elif" => {
                    if let Some(already) = prev_if_taken {
                        if !already {
                            let taken = parse_cond(args)
                                .map(|c| c.eval(env, &empty_flags))
                                .unwrap_or(false);
                            if taken {
                                apply_project_items(items, cfg, base_dir, env)?;
                            }
                            prev_if_taken = Some(taken);
                        }
                    }
                }
                "else" => {
                    if let Some(already) = prev_if_taken {
                        if !already {
                            apply_project_items(items, cfg, base_dir, env)?;
                        }
                    }
                    prev_if_taken = None;
                }
                "package" => {
                    prev_if_taken = None;
                    let pkg_name = args.trim().to_string();
                    let entry = cfg.package_settings.entry(pkg_name).or_default();
                    for sub in items {
                        if let RawItem::Field { name, value, .. } = sub {
                            match name.as_str() {
                                "ghc-options" | "hsc-options" => {
                                    entry.ghc_options.extend(split_shell_words(value));
                                }
                                "flags" => {
                                    for (f, b) in parse_flag_assignments(value) {
                                        entry.flags.insert(f, b);
                                    }
                                }
                                "optimization" => entry.optimization = parse_opt_level(value),
                                "disable-optimization" => {
                                    if parse_bool(value) == Some(true) {
                                        entry.optimization = Some(0);
                                    }
                                }
                                "tests" => entry.tests = parse_bool(value),
                                "benchmarks" => entry.benchmarks = parse_bool(value),
                                "extra-include-dirs" => {
                                    for d in parse_path_list(value) {
                                        entry.extra_include_dirs.push(PathBuf::from(d));
                                    }
                                }
                                "extra-lib-dirs" => {
                                    for d in parse_path_list(value) {
                                        entry.extra_lib_dirs.push(PathBuf::from(d));
                                    }
                                }
                                "configure-options" => {
                                    entry.configure_options.extend(split_shell_words(value));
                                }
                                "hsc2hs-options" => {
                                    entry.hsc2hs_options.extend(split_shell_words(value));
                                }
                                _ => {}
                            }
                        }
                    }
                }
                "program-options" => {
                    prev_if_taken = None;
                    for sub in items {
                        if let RawItem::Field { name, value, .. } = sub {
                            if matches!(name.as_str(), "ghc-options" | "hsc-options") {
                                cfg.program_ghc_options.extend(split_shell_words(value));
                            }
                        }
                    }
                }
                "source-repository-package" => {
                    prev_if_taken = None;
                    let mut srp = SourceRepoPackage::default();
                    for sub in items {
                        if let RawItem::Field { name, value, .. } = sub {
                            match name.as_str() {
                                "type" => srp.repo_type = value.trim().to_ascii_lowercase(),
                                "location" => srp.location = value.trim().to_string(),
                                "tag" => srp.tag = Some(value.trim().to_string()),
                                "subdir" => srp.subdirs.extend(parse_path_list(value)),
                                _ => {}
                            }
                        }
                    }
                    if !srp.location.is_empty() {
                        cfg.source_repo_packages.push(srp);
                    }
                }
                _ => {
                    prev_if_taken = None;
                }
            },
        }
    }
    Ok(())
}

pub fn parse_opt_level(s: &str) -> Option<u8> {
    let s = s.trim().to_ascii_lowercase();
    match s.as_str() {
        "false" | "0" => Some(0),
        "true" | "1" => Some(1),
        "2" => Some(2),
        _ => s.parse::<u8>().ok().map(|v| v.min(2)),
    }
}

/// Parses a single Cabal constraint string, e.g.:
/// - `any.base ==4.21.0.0`
/// - `pandoc -http -embed_data_files`
/// - `setup.Cabal >= 3.0`
/// - `text installed`
pub fn parse_constraint(input: &str) -> Result<Option<Constraint>, String> {
    let s = input.trim();
    if s.is_empty() {
        return Ok(None);
    }
    // Split scope + package name from the rest.
    let end_head = s
        .find(|c: char| c.is_whitespace() || matches!(c, '=' | '>' | '<' | '^'))
        .unwrap_or(s.len());
    let head = s[..end_head].trim();
    let rest = s[end_head..].trim();

    let (scope, package) = if let Some((sc, pkg)) = head.split_once('.') {
        let scope = match sc {
            "any" => ConstraintScope::Any,
            "setup" => ConstraintScope::Setup,
            other => ConstraintScope::Pkg(other.to_string()),
        };
        (scope, pkg.to_string())
    } else {
        (ConstraintScope::Any, head.to_string())
    };
    if package.is_empty() {
        return Ok(None);
    }
    if rest.eq_ignore_ascii_case("installed") {
        return Ok(Some(Constraint {
            scope,
            package,
            kind: ConstraintKind::Installed,
        }));
    }
    if rest.eq_ignore_ascii_case("source") {
        return Ok(Some(Constraint {
            scope,
            package,
            kind: ConstraintKind::Source,
        }));
    }
    // Check if `rest` starts with `+` or `-` (flag assignments, excluding `-any`/`-none`)
    if (rest.starts_with('+') || rest.starts_with('-'))
        && !rest.starts_with("-any")
        && !rest.starts_with("-none")
    {
        let flags = parse_flag_assignments(rest);
        return Ok(Some(Constraint {
            scope,
            package,
            kind: ConstraintKind::Flags(flags),
        }));
    }
    let range = if rest.is_empty() {
        VersionRange::Any
    } else {
        VersionRange::parse(rest)?
    };
    Ok(Some(Constraint {
        scope,
        package,
        kind: ConstraintKind::Version(range),
    }))
}

pub fn parse_flag_assignments(input: &str) -> Vec<(String, bool)> {
    let mut out = Vec::new();
    for tok in parse_comma_or_space_list(input) {
        if let Some(name) = tok.strip_prefix('+') {
            if !name.is_empty() {
                out.push((name.to_ascii_lowercase(), true));
            }
        } else if let Some(name) = tok.strip_prefix('-') {
            if !name.is_empty() {
                out.push((name.to_ascii_lowercase(), false));
            }
        } else if !tok.is_empty() {
            out.push((tok.to_ascii_lowercase(), true));
        }
    }
    out
}

pub fn parse_allow_bounds(input: &str) -> Vec<AllowBoundSpec> {
    let mut out = Vec::new();
    for tok in parse_comma_or_space_list(input) {
        let tok = tok.trim();
        if tok.is_empty() {
            continue;
        }
        if tok.eq_ignore_ascii_case("none") {
            out.push(AllowBoundSpec {
                depender: None,
                dep: None,
                negate_all: true,
            });
            continue;
        }
        if tok == "*" || tok.eq_ignore_ascii_case("all") {
            out.push(AllowBoundSpec {
                depender: None,
                dep: None,
                negate_all: false,
            });
            continue;
        }
        if let Some((lhs, rhs)) = tok.split_once(':') {
            let depender = if lhs == "*" || lhs.eq_ignore_ascii_case("all") {
                None
            } else {
                Some(lhs.to_string())
            };
            let dep = if rhs == "*" || rhs.eq_ignore_ascii_case("all") {
                None
            } else {
                Some(rhs.to_string())
            };
            out.push(AllowBoundSpec {
                depender,
                dep,
                negate_all: false,
            });
        } else {
            out.push(AllowBoundSpec {
                depender: None,
                dep: Some(tok.to_string()),
                negate_all: false,
            });
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_pandoc_style_project() {
        let text = r#"
packages: .
allow-newer: base, ghc-prim, foo:text
constraints: pandoc -http -embed_data_files,
             pandoc-cli -lua -server -repl,
             any.aeson == 2.2.3.0

package pandoc
  ghc-options: -O1 -Wno-unused-imports
  flags: +trypandoc
"#;
        let cfg = parse_project_str(text, None).unwrap();
        assert_eq!(cfg.packages, vec!["."]);
        assert!(bound_allowed(&cfg.allow_newer, "anything", "base"));
        assert!(bound_allowed(&cfg.allow_newer, "foo", "text"));
        assert!(!bound_allowed(&cfg.allow_newer, "bar", "text"));

        let flags = cfg.flag_constraints_for("pandoc");
        assert_eq!(flags.get("http"), Some(&false));
        assert_eq!(flags.get("embed_data_files"), Some(&false));
        assert_eq!(flags.get("trypandoc"), Some(&true));
    }
}
