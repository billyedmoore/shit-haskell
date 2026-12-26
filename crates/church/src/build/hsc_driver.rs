//! Subprocess driver for invoking `hsc` via `@response` files and writing `.ghc.environment` files.

use crate::config::CompilerInfo;
use crate::syntax::cabal::BuildInfo;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Writes a GHC-compatible response file (`@file`) with proper quoting.
pub fn write_response_file(path: &Path, args: &[String]) -> Result<(), String> {
    if let Some(p) = path.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let mut body = String::new();
    for a in args {
        if a.is_empty()
            || a.chars()
                .any(|c| c.is_whitespace() || c == '"' || c == '\'' || c == '\\')
        {
            body.push('"');
            for c in a.chars() {
                match c {
                    '"' => body.push_str("\\\""),
                    '\\' => body.push_str("\\\\"),
                    _ => body.push(c),
                }
            }
            body.push('"');
        } else {
            body.push_str(a);
        }
        body.push('\n');
    }
    std::fs::write(path, body).map_err(|e| format!("{}: {e}", path.display()))
}

/// Translates `default-language`, `default-extensions`, `cpp-options`, `cc-options`,
/// `include-dirs`, `ghc-options`, `extra-lib-dirs`, `extra-libraries`, and `ld-options` into
/// `hsc` CLI args.
pub fn build_info_to_hsc_args(
    bi: &BuildInfo,
    pkg_dir: &Path,
    autogen_dir: &Path,
    extra_include_dirs: &[PathBuf],
    extra_lib_dirs: &[PathBuf],
    extra_ghc_opts: &[String],
) -> Vec<String> {
    let mut args = Vec::new();
    // Cabal passes `-XHaskell98` when a component names no `default-language`
    // (`ghcOptLanguage = fromMaybe Haskell98 (defaultLanguage bi)`), so old packages get
    // Haskell98's extensions (NondecreasingIndentation, NPlusKPatterns), not GHC2021.
    args.push(format!("-X{}", bi.default_language.as_deref().unwrap_or("Haskell98")));
    for ext in &bi.default_extensions {
        if !ext.is_empty() {
            args.push(format!("-X{ext}"));
        }
    }
    let macros_h = autogen_dir.join("cabal_macros.h");
    if macros_h.is_file() {
        args.push("-optP-include".into());
        args.push(format!("-optP{}", macros_h.display()));
    }
    args.push(format!("-I{}", autogen_dir.display()));
    for inc in &bi.include_dirs {
        let abs = if Path::new(inc).is_absolute() {
            PathBuf::from(inc)
        } else {
            pkg_dir.join(inc)
        };
        args.push(format!("-I{}", abs.display()));
    }
    for inc in extra_include_dirs {
        args.push(format!("-I{}", inc.display()));
    }
    for opt in &bi.cpp_options {
        if opt.starts_with("-D") || opt.starts_with("-U") || opt.starts_with("-I") {
            args.push(opt.clone());
        } else {
            args.push(format!("-optP{opt}"));
        }
    }
    for opt in &bi.cc_options {
        if !opt.is_empty() {
            args.push(format!("-optc={opt}"));
        }
    }
    for dir in &bi.extra_lib_dirs {
        let abs = if Path::new(dir).is_absolute() {
            PathBuf::from(dir)
        } else {
            pkg_dir.join(dir)
        };
        args.push(format!("-L{}", abs.display()));
    }
    for dir in extra_lib_dirs {
        args.push(format!("-L{}", dir.display()));
    }
    for lib in &bi.extra_libraries {
        args.push(format!("-l{lib}"));
    }
    for opt in &bi.ld_options {
        args.push(format!("-optl{opt}"));
    }
    for opt in &bi.ghc_options {
        args.push(opt.clone());
    }
    for opt in extra_ghc_opts {
        args.push(opt.clone());
    }
    args
}

/// Runs `hsc` with arguments passed via a response file, returning captured `(stdout, stderr)` on
/// error or when `capture` is true.
pub fn run_hsc(
    compiler: &CompilerInfo,
    cwd: &Path,
    response_file: &Path,
    args: &[String],
    path_env: Option<&str>,
    verbose: u8,
) -> Result<(String, String), String> {
    write_response_file(response_file, args)?;
    if verbose >= 3 {
        eprintln!(
            "Running: {} @{} (in {})",
            compiler.hsc_bin.display(),
            response_file.display(),
            cwd.display()
        );
    }
    let mut cmd = Command::new(&compiler.hsc_bin);
    cmd.arg(format!("@{}", response_file.display()))
        .current_dir(cwd);
    if let Some(p) = path_env {
        cmd.env("PATH", p);
    }
    let out = cmd
        .output()
        .map_err(|e| format!("failed to execute `{}`: {e}", compiler.hsc_bin.display()))?;
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    if !out.status.success() {
        return Err(format!(
            "hsc exited with status {}:\n{}{}",
            out.status, stdout, stderr
        ));
    }
    Ok((stdout, stderr))
}

/// Generates a `.ghc.environment.<arch>-<os>-<ghc-compat>` file so `hsc` / `cabal exec` sees the
/// solved package databases and unit IDs.
pub fn write_ghc_environment_file(
    path: &Path,
    package_dbs: &[PathBuf],
    unit_ids: &[String],
) -> Result<(), String> {
    let mut out = String::new();
    out.push_str("-- Generated by CHURCH (Cabal Hates Us Running Custom Haskell)\n");
    out.push_str("clear-package-db\n");
    out.push_str("global-package-db\n");
    for db in package_dbs {
        out.push_str(&format!("package-db {}\n", db.display()));
    }
    for uid in unit_ids {
        out.push_str(&format!("package-id {uid}\n"));
    }
    if let Some(p) = path.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    std::fs::write(path, out).map_err(|e| format!("{}: {e}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::cabal::BuildInfo;

    fn lang_args(lang: Option<&str>) -> Vec<String> {
        let bi = BuildInfo { default_language: lang.map(str::to_string), ..Default::default() };
        build_info_to_hsc_args(&bi, Path::new("/p"), Path::new("/p/autogen"), &[], &[], &[])
            .into_iter()
            .filter(|a| a.starts_with("-X"))
            .collect()
    }

    #[test]
    fn missing_default_language_is_haskell98_like_cabal() {
        assert_eq!(lang_args(None), vec!["-XHaskell98"]);
        assert_eq!(lang_args(Some("GHC2021")), vec!["-XGHC2021"]);
    }

    #[test]
    fn cc_options_are_forwarded_as_optc() {
        let bi = BuildInfo {
            cc_options: vec!["-DPCRE2_CODE_UNIT_WIDTH=8".into(), "-Wno-pointer-sign".into()],
            ghc_options: vec!["-optc=-DPCRE2_STATIC".into()],
            ..Default::default()
        };
        let args = build_info_to_hsc_args(&bi, Path::new("/p"), Path::new("/p/autogen"), &[], &[], &[]);
        let optc: Vec<String> = args.into_iter().filter(|a| a.starts_with("-optc")).collect();
        assert_eq!(
            optc,
            vec![
                "-optc=-DPCRE2_CODE_UNIT_WIDTH=8",
                "-optc=-Wno-pointer-sign",
                "-optc=-DPCRE2_STATIC",
            ]
        );
    }
}
