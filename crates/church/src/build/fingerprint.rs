//! Incremental build fingerprinting for local components under `dist-newstyle/`.
//!
//! Hashes source files, `.cabal` file, flags, optimization level, backend (`native`/`interp`),
//! `HSC_*` codegen env vars, dependency Unit IDs, and the `hsc` compiler binary stamp so stale
//! executables are never reused across compiler rebuilds.

use crate::config::{hex_short, CompilerInfo};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ComponentFingerprint {
    pub unit_id: String,
    pub compiler_stamp: String,
    pub backend: String,
    pub opt_level: u8,
    pub flags: BTreeMap<String, bool>,
    pub dep_unit_ids: Vec<String>,
    pub extra_opts: Vec<String>,
    pub hsc_env_hash: String,
    pub sources_hash: String,
}

impl ComponentFingerprint {
    #[allow(clippy::too_many_arguments)]
    pub fn compute(
        unit_id: &str,
        compiler: &CompilerInfo,
        backend: &str,
        opt_level: u8,
        flags: &BTreeMap<String, bool>,
        dep_unit_ids: &[String],
        extra_opts: &[String],
        source_dirs: &[PathBuf],
        extra_files: &[PathBuf],
    ) -> Self {
        let mut hsc_env: Vec<(String, String)> = std::env::vars()
            .filter(|(k, _)| (k.starts_with("HSC_NO_") && k != "HSC_NO_CACHE") || k == "HSC_ALLOC_SITES" || k == "HSC_DEBUG")
            .collect();
        hsc_env.sort();
        let mut env_h = Sha256::new();
        for (k, v) in &hsc_env {
            env_h.update(k.as_bytes());
            env_h.update(b"=");
            env_h.update(v.as_bytes());
            env_h.update(b"\n");
        }
        let hsc_env_hash = hex_short(&env_h.finalize(), 16);

        let mut files: Vec<PathBuf> = extra_files.to_vec();
        for dir in source_dirs {
            collect_source_files(dir, &mut files);
        }
        files.sort();
        files.dedup();

        let mut src_h = Sha256::new();
        for f in &files {
            src_h.update(f.to_string_lossy().as_bytes());
            src_h.update(b"\0");
            if let Ok(bytes) = std::fs::read(f) {
                src_h.update(bytes);
            }
            src_h.update(b"\n");
        }
        let sources_hash = hex_short(&src_h.finalize(), 32);

        Self {
            unit_id: unit_id.to_string(),
            compiler_stamp: compiler.binary_fingerprint.clone(),
            backend: backend.to_string(),
            opt_level,
            flags: flags.clone(),
            dep_unit_ids: dep_unit_ids.to_vec(),
            extra_opts: extra_opts.to_vec(),
            hsc_env_hash,
            sources_hash,
        }
    }

    pub fn load(path: &Path) -> Option<Self> {
        let text = std::fs::read_to_string(path).ok()?;
        serde_json::from_str(&text).ok()
    }

    pub fn save(&self, path: &Path) -> Result<(), String> {
        if let Some(p) = path.parent() {
            std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
        }
        let json = serde_json::to_string_pretty(self).map_err(|e| e.to_string())?;
        std::fs::write(path, json).map_err(|e| format!("{}: {e}", path.display()))
    }
}

fn collect_source_files(dir: &Path, out: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for e in entries.flatten() {
        let p = e.path();
        if p.is_dir() {
            let name = e.file_name();
            if name == "dist-newstyle" || name == ".git" || name == "target" {
                continue;
            }
            collect_source_files(&p, out);
        } else if p.is_file() {
            if let Some(ext) = p.extension().and_then(|s| s.to_str()) {
                if matches!(
                    ext,
                    "hs" | "lhs" | "hs-boot" | "hsc" | "x" | "y" | "ly" | "chs" | "c" | "cc"
                        | "cpp" | "cxx" | "h" | "hpp" | "s" | "S" | "cabal"
                ) {
                    out.push(p);
                }
            }
        }
    }
}
