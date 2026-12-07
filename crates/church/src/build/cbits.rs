//! C/C++/asm compilation, `ar rcs` archiving of `libHS<unit>.a`, `install-includes`, and
//! `data-files` glob installation.

use crate::config::CompilerInfo;
use crate::syntax::cabal::BuildInfo;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Compiles `c-sources`, `cxx-sources`, and `asm-sources` into `.o` files under `obj_root`.
#[allow(clippy::too_many_arguments)]
pub fn compile_native_sources(
    pkg_dir: &Path,
    obj_root: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
    extra_include_dirs: &[PathBuf],
    extra_ghc_opts: &[String],
    compiler: &CompilerInfo,
    opt_level: u8,
) -> Result<Vec<PathBuf>, String> {
    let mut sources: Vec<(PathBuf, bool)> = Vec::new(); // (rel_path, is_cxx)
    for c in &bi.c_sources {
        sources.push((PathBuf::from(c), false));
    }
    for cxx in &bi.cxx_sources {
        sources.push((PathBuf::from(cxx), true));
    }
    for asm in &bi.asm_sources {
        sources.push((PathBuf::from(asm), false));
    }
    if sources.is_empty() {
        return Ok(Vec::new());
    }

    let mut include_args = vec![
        format!("-I{}", autogen_dir.display()),
        format!("-I{}", compiler.libdir.join("include").display()),
    ];
    for inc in &bi.include_dirs {
        let abs = if Path::new(inc).is_absolute() {
            PathBuf::from(inc)
        } else {
            pkg_dir.join(inc)
        };
        include_args.push(format!("-I{}", abs.display()));
    }
    for inc in dep_include_dirs {
        include_args.push(format!("-I{}", inc.display()));
    }
    for inc in extra_include_dirs {
        include_args.push(format!("-I{}", inc.display()));
    }

    let opt_flag = match opt_level {
        0 => "-O0",
        1 => "-O1",
        _ => "-O2",
    };

    let mut optc_flags: Vec<&str> = Vec::new();
    for opt in bi.ghc_options.iter().chain(extra_ghc_opts.iter()) {
        if let Some(copt) = opt.strip_prefix("-optc") {
            if !copt.is_empty() {
                optc_flags.push(copt);
            }
        }
    }

    let mut objects = Vec::with_capacity(sources.len());
    for (idx, (rel, is_cxx)) in sources.into_iter().enumerate() {
        let src_abs = if rel.is_absolute() {
            rel.clone()
        } else {
            pkg_dir.join(&rel)
        };
        let stem = rel
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("c");
        let obj_path = obj_root.join(format!("c{idx}_{stem}.o"));
        if let Some(p) = obj_path.parent() {
            std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
        }

        let cc = if is_cxx { "g++" } else { "gcc" };
        let mut cmd = Command::new(cc);
        cmd.arg("-c")
            .arg("-fPIC")
            .arg(opt_flag)
            .arg("-w")
            .arg(&src_abs)
            .arg("-o")
            .arg(&obj_path);
        cmd.args(&include_args);
        if is_cxx {
            cmd.args(&bi.cxx_options);
        } else {
            cmd.args(&bi.cc_options);
        }
        cmd.args(&optc_flags);
        cmd.current_dir(pkg_dir);

        let out = cmd
            .output()
            .map_err(|e| format!("failed to run `{cc}` on {}: {e}", src_abs.display()))?;
        if !out.status.success() {
            return Err(format!(
                "{cc} failed on {}:\n{}{}",
                src_abs.display(),
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            ));
        }
        objects.push(obj_path);
    }

    Ok(objects)
}

/// Archives `.o` files into `archive_path` (`libHS<unit>.a`) via `ar rcs`.
pub fn create_static_archive(archive_path: &Path, objects: &[PathBuf]) -> Result<(), String> {
    if objects.is_empty() {
        return Ok(());
    }
    if let Some(p) = archive_path.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let _ = std::fs::remove_file(archive_path);
    let out = Command::new("ar")
        .arg("rcs")
        .arg(archive_path)
        .args(objects)
        .output()
        .map_err(|e| format!("failed to run `ar` for {}: {e}", archive_path.display()))?;
    if !out.status.success() {
        return Err(format!(
            "ar rcs {} failed:\n{}",
            archive_path.display(),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

/// Copies `install-includes` headers (searched across `include-dirs` and `pkg_dir`) into `dest_inc`.
pub fn copy_install_includes(
    pkg_dir: &Path,
    include_dirs: &[String],
    install_includes: &[String],
    dest_inc: &Path,
) -> Result<bool, String> {
    if install_includes.is_empty() {
        return Ok(false);
    }
    std::fs::create_dir_all(dest_inc)
        .map_err(|e| format!("{}: {e}", dest_inc.display()))?;
    let mut copied_any = false;
    for hdr in install_includes {
        let mut found: Option<PathBuf> = None;
        for dir in include_dirs {
            let cand = pkg_dir.join(dir).join(hdr);
            if cand.is_file() {
                found = Some(cand);
                break;
            }
        }
        if found.is_none() {
            let cand = pkg_dir.join(hdr);
            if cand.is_file() {
                found = Some(cand);
            }
        }
        if let Some(src) = found {
            let dst = dest_inc.join(hdr);
            if let Some(p) = dst.parent() {
                std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
            }
            std::fs::copy(&src, &dst)
                .map_err(|e| format!("copy {} -> {}: {e}", src.display(), dst.display()))?;
            copied_any = true;
        }
    }
    Ok(copied_any)
}

/// Expands `data-files` globs relative to `data-dir` and copies matched files into `dest_share`.
pub fn copy_data_files(
    pkg_dir: &Path,
    data_dir: &str,
    patterns: &[String],
    dest_share: &Path,
) -> Result<usize, String> {
    if patterns.is_empty() {
        return Ok(0);
    }
    let root = if data_dir.is_empty() {
        pkg_dir.to_path_buf()
    } else {
        pkg_dir.join(data_dir)
    };
    let mut count = 0usize;
    for pat in patterns {
        let full_pat = root.join(pat);
        let pat_str = full_pat.to_string_lossy();
        let Ok(paths) = glob::glob(&pat_str) else {
            continue;
        };
        for entry in paths.flatten() {
            if !entry.is_file() {
                continue;
            }
            let Ok(rel) = entry.strip_prefix(&root) else {
                continue;
            };
            let dst = dest_share.join(rel);
            if let Some(p) = dst.parent() {
                std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
            }
            std::fs::copy(&entry, &dst)
                .map_err(|e| format!("copy data file {}: {e}", entry.display()))?;
            count += 1;
        }
    }
    Ok(count)
}
