//! Haskell source preprocessors (`.hsc` via `hsc-hsc2hs`, `.x` via `alex`, `.y`/`.ly` via
//! `happy`, `.chs` via `c2hs`) and `pkgconfig-depends` resolution via `pkg-config`.

use crate::config::CompilerInfo;
use crate::syntax::cabal::{BuildInfo, PkgConfigDep};
use crate::syntax::version::Version;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Resolved `pkg-config` flags merged into `BuildInfo`.
#[derive(Clone, Debug, Default)]
pub struct PkgConfigFlags {
    pub include_dirs: Vec<String>,
    pub cc_options: Vec<String>,
    pub cxx_options: Vec<String>,
    pub cpp_options: Vec<String>,
    pub extra_lib_dirs: Vec<String>,
    pub extra_libraries: Vec<String>,
    pub ld_options: Vec<String>,
}

/// Validates and resolves `pkgconfig-depends` using system `pkg-config`.
pub fn resolve_pkgconfig(deps: &[PkgConfigDep]) -> Result<PkgConfigFlags, String> {
    let mut out = PkgConfigFlags::default();
    if deps.is_empty() {
        return Ok(out);
    }
    for dep in deps {
        let ver_out = Command::new("pkg-config")
            .args(["--modversion", &dep.name])
            .output()
            .map_err(|e| format!("failed to run `pkg-config` for `{}`: {e}", dep.name))?;
        if !ver_out.status.success() {
            return Err(format!(
                "pkg-config package `{}` not found on system",
                dep.name
            ));
        }
        let ver_str = String::from_utf8_lossy(&ver_out.stdout).trim().to_string();
        if let Ok(ver) = Version::parse(ver_str.split('-').next().unwrap_or(&ver_str)) {
            if !dep.range.matches(&ver) {
                return Err(format!(
                    "pkg-config package `{}` version {ver} does not satisfy {}",
                    dep.name, dep.range
                ));
            }
        }
        if let Ok(cflags) = Command::new("pkg-config")
            .args(["--cflags", &dep.name])
            .output()
        {
            if cflags.status.success() {
                for tok in String::from_utf8_lossy(&cflags.stdout).split_whitespace() {
                    if let Some(dir) = tok.strip_prefix("-I") {
                        out.include_dirs.push(dir.to_string());
                    } else if tok.starts_with("-D") || tok.starts_with("-U") {
                        out.cc_options.push(tok.to_string());
                        out.cxx_options.push(tok.to_string());
                        out.cpp_options.push(tok.to_string());
                    } else {
                        out.cc_options.push(tok.to_string());
                        out.cxx_options.push(tok.to_string());
                    }
                }
            }
        }
        if let Ok(libs) = Command::new("pkg-config")
            .args(["--libs", &dep.name])
            .output()
        {
            if libs.status.success() {
                for tok in String::from_utf8_lossy(&libs.stdout).split_whitespace() {
                    if let Some(dir) = tok.strip_prefix("-L") {
                        out.extra_lib_dirs.push(dir.to_string());
                    } else if let Some(lib) = tok.strip_prefix("-l") {
                        out.extra_libraries.push(lib.to_string());
                    } else {
                        out.ld_options.push(tok.to_string());
                    }
                }
            }
        }
    }
    Ok(out)
}

/// Runs preprocessors (`.hsc`, `.x`, `.y`, `.ly`, `.chs`) for all modules in `module_names`
/// (and optional `main_is`) found in `hs_source_dirs`, emitting generated `.hs` files into
/// `out_dir` (which is placed ahead of `hs_source_dirs` in `-i`).
#[allow(clippy::too_many_arguments)]
pub fn run_preprocessors(
    pkg_dir: &Path,
    hs_source_dirs: &[PathBuf],
    module_names: &[String],
    main_is: Option<&str>,
    out_dir: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
    compiler: &CompilerInfo,
    tool_path_env: &str,
    extra_hsc2hs_opts: &[String],
) -> Result<(), String> {
    std::fs::create_dir_all(out_dir)
        .map_err(|e| format!("{}: {e}", out_dir.display()))?;

    let mut rel_stems: Vec<String> = module_names
        .iter()
        .map(|m| m.replace('.', "/"))
        .collect();
    if let Some(m) = main_is {
        let stem = Path::new(m)
            .with_extension("")
            .to_string_lossy()
            .into_owned();
        if !rel_stems.contains(&stem) {
            rel_stems.push(stem);
        }
    }

    for stem in &rel_stems {
        for src_dir in hs_source_dirs {
            // If a plain `.hs` or `.lhs` already exists at this stem, no preprocessing needed.
            if src_dir.join(format!("{stem}.hs")).is_file()
                || src_dir.join(format!("{stem}.lhs")).is_file()
            {
                break;
            }
            let out_hs = out_dir.join(format!("{stem}.hs"));
            let hsc_file = src_dir.join(format!("{stem}.hsc"));
            if hsc_file.is_file() {
                run_hsc2hs(
                    pkg_dir,
                    &hsc_file,
                    &out_hs,
                    autogen_dir,
                    bi,
                    dep_include_dirs,
                    compiler,
                    extra_hsc2hs_opts,
                )?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
            let x_file = src_dir.join(format!("{stem}.x"));
            if x_file.is_file() {
                run_alex(&x_file, &out_hs, tool_path_env)?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
            let y_file = src_dir.join(format!("{stem}.y"));
            if y_file.is_file() {
                run_happy(&y_file, &out_hs, tool_path_env)?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
            let ly_file = src_dir.join(format!("{stem}.ly"));
            if ly_file.is_file() {
                run_happy(&ly_file, &out_hs, tool_path_env)?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
            let chs_file = src_dir.join(format!("{stem}.chs"));
            if chs_file.is_file() {
                run_c2hs(pkg_dir, &chs_file, &out_hs, out_dir, autogen_dir, bi, dep_include_dirs, tool_path_env)?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
            let cpphs_file = src_dir.join(format!("{stem}.cpphs"));
            if cpphs_file.is_file() {
                run_cpphs(pkg_dir, &cpphs_file, &out_hs, autogen_dir, bi, dep_include_dirs, compiler)?;
                copy_sibling_boot_files(hs_source_dirs, out_dir, stem)?;
                break;
            }
        }
    }
    Ok(())
}

/// Copies any sibling `.hs-boot` or `.lhs-boot` file found across `hs_source_dirs` next to the
/// preprocessed `.hs` file in `out_dir` so `hsc` embeds the `.hs-boot` into `.hi` interfaces
/// (e.g. `ghc-lib-parser`'s `GHC/Parser.y` + `GHC/Parser.hs-boot`, required by `ormolu`,
/// `fourmolu`, `hlint`, `stylish-haskell`, and `hoogle`).
pub fn copy_sibling_boot_files(
    hs_source_dirs: &[PathBuf],
    out_dir: &Path,
    stem: &str,
) -> Result<(), String> {
    for ext in ["hs-boot", "lhs-boot"] {
        for src_dir in hs_source_dirs {
            let src = src_dir.join(format!("{stem}.{ext}"));
            if src.is_file() {
                let dst = out_dir.join(format!("{stem}.{ext}"));
                if !is_fresh(&src, &dst) {
                    if let Some(p) = dst.parent() {
                        std::fs::create_dir_all(p)
                            .map_err(|e| format!("{}: {e}", p.display()))?;
                    }
                    std::fs::copy(&src, &dst).map_err(|e| {
                        format!("copy {} -> {}: {e}", src.display(), dst.display())
                    })?;
                }
                break;
            }
        }
    }
    Ok(())
}

pub fn headers_are_fresh(pkg_dir: &Path, input: &Path, bi: &BuildInfo, output: &Path) -> bool {
    let Ok(out_m) = std::fs::metadata(output).and_then(|m| m.modified()) else {
        return false;
    };
    let mut dirs: Vec<PathBuf> = Vec::new();
    if let Some(p) = input.parent() {
        dirs.push(p.to_path_buf());
    }
    for inc in &bi.include_dirs {
        let abs = if Path::new(inc).is_absolute() {
            PathBuf::from(inc)
        } else {
            pkg_dir.join(inc)
        };
        if !dirs.contains(&abs) {
            dirs.push(abs);
        }
    }
    for dir in dirs {
        if dir_has_newer_header(&dir, out_m) {
            return false;
        }
    }
    true
}

fn dir_has_newer_header(dir: &Path, threshold: std::time::SystemTime) -> bool {
    let Ok(rd) = std::fs::read_dir(dir) else {
        return false;
    };
    for entry in rd.flatten() {
        let p = entry.path();
        if p.is_dir() {
            let name = entry.file_name();
            if name == "dist-newstyle" || name == ".git" || name == "target" {
                continue;
            }
            if dir_has_newer_header(&p, threshold) {
                return true;
            }
        } else if p.is_file() {
            if let Some(ext) = p.extension().and_then(|s| s.to_str()) {
                if matches!(ext, "h" | "hpp" | "hh" | "hxx") {
                    if let Ok(m) = std::fs::metadata(&p).and_then(|m| m.modified()) {
                        if m > threshold {
                            return true;
                        }
                    }
                }
            }
        }
    }
    false
}

#[allow(clippy::too_many_arguments)]
fn run_hsc2hs(
    pkg_dir: &Path,
    input: &Path,
    output: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
    compiler: &CompilerInfo,
    extra_opts: &[String],
) -> Result<(), String> {
    let macros_h = autogen_dir.join("cabal_macros.h");
    if is_fresh(input, output)
        && (!macros_h.is_file() || is_fresh(&macros_h, output))
        && headers_are_fresh(pkg_dir, input, bi, output)
    {
        return Ok(());
    }
    if let Some(p) = output.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let hsc2hs = compiler
        .hsc2hs_bin
        .as_ref()
        .ok_or("sibling `hsc-hsc2hs` binary not found alongside `hsc`")?;

    // `hsc-hsc2hs` emits hardcoded boot `MIN_VERSION_*` macros at the top of its generated C
    // program without `#ifndef` guards, which would overwrite `-include cabal_macros.h` when a
    // package depends on a reinstalled boot package version (e.g. `filepath-1.4.301.0` vs boot
    // `1.5.4.0`). If the `.hsc` file uses `MIN_VERSION_` or `VERSION_`, inject an `#include` of
    // `cabal_macros_hsc2hs.h` (which `#undef`s and redefines each solved dep version) so it runs
    // AFTER `hsc-hsc2hs`'s preamble without altering any emitted Haskell line numbers.
    let hsc2hs_macros_h = autogen_dir.join("cabal_macros_hsc2hs.h");
    let mut wrapped_input: Option<PathBuf> = None;
    let effective_input: PathBuf = if hsc2hs_macros_h.is_file() {
        if let Ok(src) = std::fs::read_to_string(input) {
            if src.contains("MIN_VERSION_") || src.contains("VERSION_") {
                let tmp_hsc = output.with_extension("hsc.tmp");
                let wrapped = format!(
                    "#include \"{}\"\n{}",
                    hsc2hs_macros_h.display(),
                    src
                );
                std::fs::write(&tmp_hsc, wrapped)
                    .map_err(|e| format!("{}: {e}", tmp_hsc.display()))?;
                wrapped_input = Some(tmp_hsc.clone());
                tmp_hsc
            } else {
                input.to_path_buf()
            }
        } else {
            input.to_path_buf()
        }
    } else {
        input.to_path_buf()
    };

    let mut cmd = Command::new(hsc2hs);
    cmd.arg("-o").arg(output);
    cmd.arg(format!("-I{}", autogen_dir.display()));
    if let Some(in_dir) = input.parent() {
        cmd.arg(format!("-I{}", in_dir.display()));
    }
    cmd.arg(format!("-I{}", compiler.libdir.join("include").display()));
    for inc in &bi.include_dirs {
        let abs = if Path::new(inc).is_absolute() {
            PathBuf::from(inc)
        } else {
            pkg_dir.join(inc)
        };
        cmd.arg(format!("-I{}", abs.display()));
    }
    for inc in dep_include_dirs {
        cmd.arg(format!("-I{}", inc.display()));
    }
    if macros_h.is_file() {
        cmd.arg("--cflag=-include");
        cmd.arg(format!("--cflag={}", macros_h.display()));
    }
    let ghc_int = compiler.ghc_compat_version.numbers[0] * 100
        + compiler.ghc_compat_version.numbers.get(1).copied().unwrap_or(0);
    cmd.arg(format!("--cflag=-D__GLASGOW_HASKELL__={ghc_int}"));
    for opt in &bi.cc_options {
        cmd.arg(format!("--cflag={opt}"));
    }
    for opt in &bi.cpp_options {
        if opt.starts_with("-D") || opt.starts_with("-U") || opt.starts_with("-I") {
            cmd.arg(format!("--cflag={opt}"));
        }
    }
    for opt in &bi.hsc2hs_options {
        cmd.arg(opt);
    }
    for opt in extra_opts {
        cmd.arg(opt);
    }
    cmd.arg(&effective_input);
    cmd.current_dir(pkg_dir);

    let out = cmd
        .output()
        .map_err(|e| format!("failed to run hsc-hsc2hs on {}: {e}", input.display()))?;
    if let Some(tmp) = wrapped_input {
        let _ = std::fs::remove_file(&tmp);
    }
    if !out.status.success() {
        return Err(format!(
            "hsc-hsc2hs failed on {}:\n{}{}",
            input.display(),
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

fn run_alex(input: &Path, output: &Path, path_env: &str) -> Result<(), String> {
    if is_fresh(input, output) {
        return Ok(());
    }
    if let Some(p) = output.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let out = Command::new("alex")
        .env("PATH", path_env)
        .arg("-g")
        .arg(input)
        .arg("-o")
        .arg(output)
        .output()
        .map_err(|e| format!("failed to run `alex` on {}: {e}", input.display()))?;
    if !out.status.success() {
        return Err(format!(
            "alex failed on {}:\n{}{}",
            input.display(),
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

fn run_happy(input: &Path, output: &Path, path_env: &str) -> Result<(), String> {
    if is_fresh(input, output) {
        return Ok(());
    }
    if let Some(p) = output.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let out = Command::new("happy")
        .env("PATH", path_env)
        .arg("-gca")
        .arg(input)
        .arg("-o")
        .arg(output)
        .output()
        .map_err(|e| format!("failed to run `happy` on {}: {e}", input.display()))?;
    if !out.status.success() {
        return Err(format!(
            "happy failed on {}:\n{}{}",
            input.display(),
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn run_c2hs(
    pkg_dir: &Path,
    input: &Path,
    output: &Path,
    out_dir: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
    path_env: &str,
) -> Result<(), String> {
    if is_fresh(input, output) {
        return Ok(());
    }
    if let Some(p) = output.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let mut cmd = Command::new("c2hs");
    cmd.env("PATH", path_env);
    cmd.current_dir(pkg_dir);
    cmd.args(c2hs_args(pkg_dir, output, out_dir, autogen_dir, bi, dep_include_dirs));
    cmd.arg(input);
    let out = cmd
        .output()
        .map_err(|e| format!("failed to run `c2hs` on {}: {e}", input.display()))?;
    if !out.status.success() {
        return Err(format!(
            "c2hs failed on {}:\n{}{}",
            input.display(),
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

/// c2hs's options, as Cabal's `ppC2hs` gives them: the C preprocessor options (one per
/// `--cppopts`, so `-include<file>` stays one word), and `--include=<out_dir>` so a `{#import#}`
/// finds the `.chi` files of the modules processed before it.
pub fn c2hs_args(
    pkg_dir: &Path,
    output: &Path,
    out_dir: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
) -> Vec<String> {
    let mut args = vec![format!("--output={}", output.display())];
    args.push(format!("--include={}", out_dir.display()));
    args.push(format!("--cppopts=-I{}", autogen_dir.display()));
    for inc in &bi.include_dirs {
        let p = Path::new(inc);
        let abs = if p.is_absolute() { p.to_path_buf() } else { pkg_dir.join(p) };
        args.push(format!("--cppopts=-I{}", abs.display()));
    }
    for inc in dep_include_dirs {
        args.push(format!("--cppopts=-I{}", inc.display()));
    }
    for opt in &bi.cpp_options {
        args.push(format!("--cppopts={opt}"));
    }
    let macros_h = autogen_dir.join("cabal_macros.h");
    if macros_h.is_file() {
        args.push(format!("--cppopts=-include{}", macros_h.display()));
    }
    args
}

/// Preprocesses a `.cpphs` source file via `hsc -E -cpp`, matching Cabal's `ppGhcCpp`.
fn run_cpphs(
    pkg_dir: &Path,
    input: &Path,
    output: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
    compiler: &CompilerInfo,
) -> Result<(), String> {
    let macros_h = autogen_dir.join("cabal_macros.h");
    if is_fresh(input, output)
        && (!macros_h.is_file() || is_fresh(&macros_h, output))
        && headers_are_fresh(pkg_dir, input, bi, output)
    {
        return Ok(());
    }
    if let Some(p) = output.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let args = cpphs_args(pkg_dir, input, output, autogen_dir, bi, dep_include_dirs);
    let out = Command::new(&compiler.hsc_bin)
        .args(&args)
        .current_dir(pkg_dir)
        .output()
        .map_err(|e| format!("failed to run hsc -E on {}: {e}", input.display()))?;
    if !out.status.success() {
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        return Err(format!(
            "hsc -E failed on {}:\n{stderr}{stdout}",
            input.display()
        ));
    }
    Ok(())
}

/// `hsc -E -cpp` arguments for `.cpphs` files, mirroring Cabal's `ppGhcCpp`.
pub fn cpphs_args(
    pkg_dir: &Path,
    input: &Path,
    output: &Path,
    autogen_dir: &Path,
    bi: &BuildInfo,
    dep_include_dirs: &[PathBuf],
) -> Vec<String> {
    let mut args = vec![
        "-E".to_string(),
        "-cpp".to_string(),
        "-x".to_string(),
        "hs".to_string(),
        format!("-I{}", autogen_dir.display()),
    ];
    for inc in &bi.include_dirs {
        let p = Path::new(inc);
        let abs = if p.is_absolute() {
            p.to_path_buf()
        } else {
            pkg_dir.join(p)
        };
        args.push(format!("-I{}", abs.display()));
    }
    for inc in dep_include_dirs {
        args.push(format!("-I{}", inc.display()));
    }
    let macros_h = autogen_dir.join("cabal_macros.h");
    if macros_h.is_file() {
        args.push("-optP-include".to_string());
        args.push(format!("-optP{}", macros_h.display()));
    }
    for opt in &bi.cpp_options {
        args.push(format!("-optP{opt}"));
    }
    args.push("-o".to_string());
    args.push(output.display().to_string());
    args.push(input.display().to_string());
    args
}

fn is_fresh(input: &Path, output: &Path) -> bool {
    let Ok(in_m) = std::fs::metadata(input).and_then(|m| m.modified()) else {
        return false;
    };
    let Ok(out_m) = std::fs::metadata(output).and_then(|m| m.modified()) else {
        return false;
    };
    out_m >= in_m
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn c2hs_args_keep_include_one_word_and_find_chi_files() {
        let dir = std::env::temp_dir().join(format!("church-c2hs-{}", std::process::id()));
        let autogen = dir.join("autogen");
        std::fs::create_dir_all(&autogen).unwrap();
        std::fs::write(autogen.join("cabal_macros.h"), "").unwrap();
        let bi = BuildInfo {
            include_dirs: vec!["cbits".into()],
            cpp_options: vec!["-DFOO".into()],
            ..Default::default()
        };
        let pkg = Path::new("/pkg");
        let out_dir = dir.join("preproc");
        let args = c2hs_args(pkg, &out_dir.join("A/B.hs"), &out_dir, &autogen, &bi, &[]);
        // bz2: `--cppopts=-include <file>` made gcc look for " <file>".
        let include = format!("--cppopts=-include{}", autogen.join("cabal_macros.h").display());
        assert!(args.contains(&include), "{args:?}");
        assert!(args.contains(&format!("--include={}", out_dir.display())));
        assert!(args.contains(&"--cppopts=-I/pkg/cbits".to_string()));
        assert!(args.contains(&"--cppopts=-DFOO".to_string()));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cpphs_args_match_cabal_pp_ghc_cpp() {
        let dir = std::env::temp_dir().join(format!("church-cpphs-{}", std::process::id()));
        let autogen = dir.join("autogen");
        std::fs::create_dir_all(&autogen).unwrap();
        std::fs::write(autogen.join("cabal_macros.h"), "").unwrap();
        let bi = BuildInfo {
            include_dirs: vec!["cbits".into()],
            cpp_options: vec!["-DLOW_MEMORY".into()],
            ..Default::default()
        };
        let pkg = Path::new("/pkg");
        let input = Path::new("/pkg/src/Codec/Archive/Types.cpphs");
        let output = dir.join("preproc/Codec/Archive/Types.hs");
        let args = cpphs_args(pkg, input, &output, &autogen, &bi, &[]);
        assert!(args.contains(&"-E".to_string()), "{args:?}");
        assert!(args.contains(&"-cpp".to_string()), "{args:?}");
        assert!(args.contains(&"-optP-include".to_string()), "{args:?}");
        assert!(
            args.contains(&format!("-optP{}", autogen.join("cabal_macros.h").display())),
            "{args:?}"
        );
        assert!(args.contains(&"-I/pkg/cbits".to_string()), "{args:?}");
        assert!(args.contains(&"-optP-DLOW_MEMORY".to_string()), "{args:?}");
        assert!(args.contains(&"-o".to_string()), "{args:?}");
        assert!(args.contains(&output.display().to_string()), "{args:?}");
        assert_eq!(args.last().map(String::as_str), Some("/pkg/src/Codec/Archive/Types.cpphs"));
        let _ = std::fs::remove_dir_all(&dir);
    }
}
