//! Global paths, configuration loading, and `hsc` compiler discovery & probing.

use crate::syntax::cabal::EvalEnv;
use crate::syntax::project::{parse_project_file, ProjectConfig};
use crate::syntax::version::Version;
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::Command;

pub const CHURCH_TAGLINE: &str = "CHURCH — Cabal Hates Us Running Custom Haskell";
pub const CHURCH_VERSION: &str = env!("CARGO_PKG_VERSION");
pub const CABAL_COMPAT_VERSION: &str = "3.12.1.0";

/// Discovered `hsc` compiler metadata.
#[derive(Clone, Debug)]
pub struct CompilerInfo {
    pub hsc_bin: PathBuf,
    pub hsc_pkg_bin: Option<PathBuf>,
    pub hsc2hs_bin: Option<PathBuf>,
    pub hsc_version: Version,
    pub ghc_compat_version: Version,
    pub libdir: PathBuf,
    pub global_db: PathBuf,
    pub per_module_native: bool,
    pub binary_fingerprint: String,
    pub eval_env: EvalEnv,
}

impl CompilerInfo {
    /// Probes an `hsc` binary (or an `hsc` shim symlink such as `ghc -> hsc`).
    pub fn probe(explicit: Option<&Path>) -> Result<Self, String> {
        let hsc_bin = discover_hsc(explicit)?;
        let canonical = std::fs::canonicalize(&hsc_bin).unwrap_or_else(|_| hsc_bin.clone());

        let ver_out = Command::new(&canonical)
            .arg("--version")
            .output()
            .map_err(|e| format!("failed to run `{}` --version: {e}", canonical.display()))?;
        let ver_str = String::from_utf8_lossy(&ver_out.stdout);
        let hsc_version = parse_hsc_version(&ver_str).unwrap_or_else(|| Version::new(vec![0, 1, 0]));

        let num_out = Command::new(&canonical)
            .arg("--numeric-version")
            .output()
            .map_err(|e| format!("failed to run `{}` --numeric-version: {e}", canonical.display()))?;
        let num_str = String::from_utf8_lossy(&num_out.stdout).trim().to_string();
        let ghc_compat_version =
            Version::parse(&num_str).unwrap_or_else(|_| Version::new(vec![9, 12, 2]));

        let libdir_out = Command::new(&canonical)
            .arg("--print-libdir")
            .output()
            .map_err(|e| format!("failed to run `{}` --print-libdir: {e}", canonical.display()))?;
        let libdir = PathBuf::from(String::from_utf8_lossy(&libdir_out.stdout).trim());

        let db_out = Command::new(&canonical)
            .arg("--print-global-package-db")
            .output()
            .map_err(|e| {
                format!(
                    "failed to run `{}` --print-global-package-db: {e}",
                    canonical.display()
                )
            })?;
        let global_db = PathBuf::from(String::from_utf8_lossy(&db_out.stdout).trim());

        let info_out = Command::new(&canonical).arg("--info").output().ok();
        let per_module_native = info_out.as_ref().is_some_and(|o| {
            let s = String::from_utf8_lossy(&o.stdout);
            s.contains("(\"Per-module native objects\",\"YES\")")
        });

        let sibling = |name: &str| -> Option<PathBuf> {
            let p = canonical.with_file_name(name);
            p.is_file().then_some(p)
        };
        let hsc_pkg_bin = sibling("hsc-pkg").or_else(|| which("hsc-pkg"));
        let hsc2hs_bin = sibling("hsc-hsc2hs").or_else(|| which("hsc-hsc2hs"));

        let binary_fingerprint = file_stamp_hash(&canonical);

        let eval_env = EvalEnv {
            ghc_compat_version: ghc_compat_version.clone(),
            hsc_version: hsc_version.clone(),
            ..EvalEnv::default()
        };

        Ok(Self {
            hsc_bin: canonical,
            hsc_pkg_bin,
            hsc2hs_bin,
            hsc_version,
            ghc_compat_version,
            libdir,
            global_db,
            per_module_native,
            binary_fingerprint,
            eval_env,
        })
    }

    pub fn store_subdir_name(&self) -> String {
        let mode = if self.per_module_native { "-pm" } else { "" };
        format!(
            "hsc-{}-ghc{}{}",
            self.hsc_version, self.ghc_compat_version, mode
        )
    }

    pub fn dist_compiler_dir(&self) -> String {
        format!("hsc-{}", self.hsc_version)
    }
}

fn parse_hsc_version(banner: &str) -> Option<Version> {
    let idx = banner.rfind("version ")?;
    let rest = banner[idx + "version ".len()..].trim();
    let tok = rest.split_whitespace().next()?;
    Version::parse(tok).ok()
}

fn file_stamp_hash(path: &Path) -> String {
    let mut hasher = Sha256::new();
    hasher.update(path.to_string_lossy().as_bytes());
    if let Ok(meta) = std::fs::metadata(path) {
        hasher.update(meta.len().to_le_bytes());
        if let Ok(mtime) = meta.modified() {
            if let Ok(dur) = mtime.duration_since(std::time::UNIX_EPOCH) {
                hasher.update(dur.as_nanos().to_le_bytes());
            }
        }
    }
    let digest = hasher.finalize();
    hex_short(&digest, 16)
}

pub fn hex_short(bytes: &[u8], chars: usize) -> String {
    let mut s = String::with_capacity(chars);
    for b in bytes {
        if s.len() >= chars {
            break;
        }
        s.push_str(&format!("{b:02x}"));
    }
    s.truncate(chars);
    s
}

/// Compiler discovery order:
/// 1. Explicit `-w` / `--with-compiler`
/// 2. `HSC_BIN` env var
/// 3. Sibling `hsc` next to `current_exe()`
/// 4. `hsc` on `PATH`
pub fn discover_hsc(explicit: Option<&Path>) -> Result<PathBuf, String> {
    if let Some(p) = explicit {
        if p.is_file() {
            return Ok(p.to_path_buf());
        }
        if let Some(found) = which(&p.to_string_lossy()) {
            return Ok(found);
        }
        return Err(format!("compiler `{}` not found", p.display()));
    }
    if let Ok(env_bin) = std::env::var("HSC_BIN") {
        let p = PathBuf::from(&env_bin);
        if p.is_file() {
            return Ok(p);
        }
    }
    if let Ok(me) = std::env::current_exe() {
        let canonical = std::fs::canonicalize(&me).unwrap_or(me);
        let sib = canonical.with_file_name("hsc");
        if sib.is_file() {
            return Ok(sib);
        }
    }
    if let Some(found) = which("hsc") {
        return Ok(found);
    }
    Err("could not locate `hsc` compiler (pass `-w /path/to/hsc` or set `HSC_BIN`)".into())
}

pub fn which(name: &str) -> Option<PathBuf> {
    let p = Path::new(name);
    if p.components().count() > 1 {
        return p.is_file().then(|| p.to_path_buf());
    }
    let path_var = std::env::var_os("PATH")?;
    for dir in std::env::split_paths(&path_var) {
        let cand = dir.join(name);
        if cand.is_file() {
            return Some(cand);
        }
    }
    None
}

/// Resolved CHURCH directories.
#[derive(Clone, Debug)]
pub struct ChurchDirs {
    pub home_root: PathBuf,       // ~/.hsc
    pub cabal_dir: PathBuf,       // ~/.hsc/cabal
    pub config_file: PathBuf,     // ~/.hsc/cabal/config
    pub packages_dir: PathBuf,    // ~/.hsc/cabal/packages
    pub hackage_dir: PathBuf,     // ~/.hsc/cabal/packages/hackage.haskell.org
    pub git_cache_dir: PathBuf,   // ~/.hsc/cabal/git-cache
    pub store_root: PathBuf,      // ~/.hsc/store
    pub install_dir: PathBuf,     // ~/.hsc/bin
    pub legacy_cabal_pkg_dir: PathBuf, // ~/.cabal/packages/hackage.haskell.org (read-only opt-in)
}

impl ChurchDirs {
    pub fn resolve() -> Self {
        let home = std::env::var_os("HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from("."));
        let home_root = home.join(".hsc");
        let cabal_dir = std::env::var_os("HSC_CABAL_DIR")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_root.join("cabal"));
        let packages_dir = cabal_dir.join("packages");
        let hackage_dir = packages_dir.join("hackage.haskell.org");
        let git_cache_dir = cabal_dir.join("git-cache");
        let config_file = cabal_dir.join("config");
        let store_root = home_root.join("store");
        let install_dir = home_root.join("bin");
        let legacy_cabal_pkg_dir = home
            .join(".cabal")
            .join("packages")
            .join("hackage.haskell.org");
        Self {
            home_root,
            cabal_dir,
            config_file,
            packages_dir,
            hackage_dir,
            git_cache_dir,
            store_root,
            install_dir,
            legacy_cabal_pkg_dir,
        }
    }

    pub fn load_global_config(&self) -> ProjectConfig {
        if self.config_file.is_file() {
            parse_project_file(&self.config_file).unwrap_or_default()
        } else {
            ProjectConfig::default()
        }
    }
}
