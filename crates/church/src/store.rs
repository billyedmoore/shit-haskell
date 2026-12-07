//! Content-addressed relocatable store (`~/.hsc/store/hsc-<ver>-ghc<compat>/`) with `flock`
//! locking, Unit ID hashing, and in-process `package.db/` management.

use crate::config::{hex_short, ChurchDirs, CompilerInfo};
use crate::pkgdb::{FileLock, InstalledPackage, PackageDb};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug)]
pub struct Store {
    /// E.g. `~/.hsc/store/hsc-0.1.0-ghc9.12.2` (or overridden via `--store-dir`).
    pub root: PathBuf,
    pub package_db: PathBuf,
    pub locks_dir: PathBuf,
    pub tmp_dir: PathBuf,
}

impl Store {
    pub fn open(dirs: &ChurchDirs, compiler: &CompilerInfo, override_dir: Option<&Path>) -> Self {
        let base = match override_dir {
            Some(d) => d.join(compiler.store_subdir_name()),
            None => dirs.store_root.join(compiler.store_subdir_name()),
        };
        let package_db = base.join("package.db");
        let locks_dir = base.join(".locks");
        let tmp_dir = base.join(".tmp");
        Self {
            root: base,
            package_db,
            locks_dir,
            tmp_dir,
        }
    }

    pub fn ensure_initialized(&self) -> Result<(), String> {
        std::fs::create_dir_all(&self.package_db)
            .map_err(|e| format!("{}: {e}", self.package_db.display()))?;
        std::fs::create_dir_all(&self.locks_dir)
            .map_err(|e| format!("{}: {e}", self.locks_dir.display()))?;
        std::fs::create_dir_all(&self.tmp_dir)
            .map_err(|e| format!("{}: {e}", self.tmp_dir.display()))?;
        Ok(())
    }

    pub fn unit_dir(&self, unit_id: &str) -> PathBuf {
        self.root.join(unit_id)
    }

    pub fn has_lib_unit(&self, unit_id: &str) -> bool {
        PackageDb::has_unit(&self.package_db, unit_id) && self.unit_dir(unit_id).is_dir()
    }

    pub fn has_exe_unit(&self, unit_id: &str) -> bool {
        self.unit_dir(unit_id).join(".complete").is_file()
    }

    pub fn lock_unit(&self, unit_id: &str) -> Result<FileLock, String> {
        self.ensure_initialized()?;
        FileLock::exclusive(&self.locks_dir.join(format!("{unit_id}.lock")))
    }

    pub fn staging_dir(&self, unit_id: &str) -> Result<PathBuf, String> {
        self.ensure_initialized()?;
        let p = self
            .tmp_dir
            .join(format!("{unit_id}-{}", std::process::id()));
        if p.exists() {
            let _ = std::fs::remove_dir_all(&p);
        }
        std::fs::create_dir_all(&p).map_err(|e| format!("{}: {e}", p.display()))?;
        Ok(p)
    }

    /// Atomically commits a staged library unit directory and registers its `.conf` in `package.db`.
    pub fn commit_lib_unit(
        &self,
        unit_id: &str,
        staging: &Path,
        pkg_conf: &InstalledPackage,
    ) -> Result<(), String> {
        let dest = self.unit_dir(unit_id);
        if dest.exists() {
            let _ = std::fs::remove_dir_all(&dest);
        }
        std::fs::rename(staging, &dest)
            .map_err(|e| format!("commit store unit {}: {e}", dest.display()))?;
        PackageDb::register_atomic(&self.package_db, pkg_conf)
    }

    /// Atomically commits a staged executable/build-tool unit directory.
    pub fn commit_exe_unit(&self, unit_id: &str, staging: &Path) -> Result<(), String> {
        std::fs::write(staging.join(".complete"), b"ok")
            .map_err(|e| format!("writing .complete: {e}"))?;
        let dest = self.unit_dir(unit_id);
        if dest.exists() {
            let _ = std::fs::remove_dir_all(&dest);
        }
        std::fs::rename(staging, &dest)
            .map_err(|e| format!("commit store exe unit {}: {e}", dest.display()))?;
        Ok(())
    }

    /// Removes orphaned `.tmp` staging directories and unregistered unit directories.
    pub fn gc(&self) -> Result<usize, String> {
        let mut removed = 0usize;
        if self.tmp_dir.is_dir() {
            if let Ok(entries) = std::fs::read_dir(&self.tmp_dir) {
                for e in entries.flatten() {
                    if std::fs::remove_dir_all(e.path()).is_ok() {
                        removed += 1;
                    }
                }
            }
        }
        Ok(removed)
    }
}

/// Canonical input for deterministic content-addressed Unit ID hashing.
pub struct UnitHashInput<'a> {
    pub pkg_name: &'a str,
    pub version: &'a str,
    pub comp_kind: &'a str,
    pub comp_name: Option<&'a str>,
    pub source_digest: &'a str,
    pub flags: &'a BTreeMap<String, bool>,
    pub dep_unit_ids: &'a [String],
    pub tool_unit_ids: &'a [String],
    pub compiler: &'a CompilerInfo,
    pub backend: &'a str,
    pub opt_level: u8,
    pub extra_ghc_opts: &'a [String],
}

/// Computes deterministic Unit ID:
/// - Main lib / exe: `<pkg>-<ver>-<hex16>`
/// - Named sublibrary: `<pkg>-<ver>-<hex16>-<sublib>`
pub fn compute_unit_id(input: &UnitHashInput<'_>) -> String {
    let mut h = Sha256::new();
    let mut feed = |k: &str, v: &str| {
        h.update(k.as_bytes());
        h.update(b"=");
        h.update(v.as_bytes());
        h.update(b"\n");
    };
    feed("pkg", input.pkg_name);
    feed("ver", input.version);
    feed("kind", input.comp_kind);
    feed("comp", input.comp_name.unwrap_or(""));
    feed("src", input.source_digest);
    feed("hsc", &input.compiler.hsc_version.to_string());
    feed("ghc", &input.compiler.ghc_compat_version.to_string());
    feed("arch", &input.compiler.eval_env.arch);
    feed("os", &input.compiler.eval_env.os);
    feed("per_module", if input.compiler.per_module_native { "yes" } else { "no" });
    // In whole-program mode, library `.hi` units are optimization-independent so switching
    // `-O0`/`-O1`/`-O2` does not rebuild all ~140 store libraries; exe units and per-module
    // native library units DO hash opt_level and backend!
    if input.compiler.per_module_native || input.comp_kind != "lib" {
        feed("backend", input.backend);
        feed("opt", &input.opt_level.to_string());
    }
    for (k, v) in input.flags {
        feed(&format!("flag:{k}"), if *v { "1" } else { "0" });
    }
    let mut deps = input.dep_unit_ids.to_vec();
    deps.sort();
    deps.dedup();
    for d in &deps {
        feed("dep", d);
    }
    let mut tools = input.tool_unit_ids.to_vec();
    tools.sort();
    tools.dedup();
    for t in &tools {
        feed("tool", t);
    }
    for o in input.extra_ghc_opts {
        feed("opt_flag", o);
    }
    let hash = hex_short(&h.finalize(), 16);
    match (input.comp_kind, input.comp_name) {
        ("lib", Some(sub)) if !sub.is_empty() => {
            format!("{}-{}-{hash}-{sub}", input.pkg_name, input.version)
        }
        _ => format!("{}-{}-{hash}", input.pkg_name, input.version),
    }
}
