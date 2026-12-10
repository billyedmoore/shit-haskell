//! Native Rust `build-type: Configure` driver: runs `./configure` (or `autoreconf -i` if needed),
//! parses `<pkg>.buildinfo`, merges it into the component `BuildInfo`, and delegates to `simple.rs`.

use crate::build::simple::{build_simple_unit, BuildContext};
use crate::solver::plan::{PlanUnit, UnitStyle};
use crate::syntax::buildinfo::{parse_buildinfo_file, HookedBuildInfo};
use std::path::Path;
use std::process::Command;

pub fn build_configure_unit(
    ctx: &BuildContext<'_>,
    unit: &PlanUnit,
    pkg_dir: &Path,
) -> Result<bool, String> {
    // Fast store cache check before running ./configure!
    if unit.style == UnitStyle::Store {
        let is_lib = matches!(unit.comp, crate::solver::provider::CompKey::Lib(_));
        if (is_lib && ctx.store.has_lib_unit(&unit.unit_id))
            || (!is_lib && ctx.store.has_exe_unit(&unit.unit_id))
        {
            return Ok(false);
        }
    }

    let configure_script = pkg_dir.join("configure");
    if !configure_script.is_file() {
        let configure_ac = pkg_dir.join("configure.ac");
        let configure_in = pkg_dir.join("configure.in");
        if configure_ac.is_file() || configure_in.is_file() {
            let out = Command::new("autoreconf")
                .arg("-i")
                .current_dir(pkg_dir)
                .output()
                .map_err(|e| format!("failed to run `autoreconf -i` in {}: {e}", pkg_dir.display()))?;
            if !out.status.success() {
                return Err(format!(
                    "autoreconf -i failed in {}:\n{}{}",
                    pkg_dir.display(),
                    String::from_utf8_lossy(&out.stdout),
                    String::from_utf8_lossy(&out.stderr)
                ));
            }
        }
    }

    if configure_script.is_file() {
        let pkg_canon = std::fs::canonicalize(pkg_dir).unwrap_or_else(|_| pkg_dir.to_path_buf());
        let stamp_key = crate::hackage::security::sha256_bytes(
            pkg_canon.to_string_lossy().as_bytes(),
        );
        let stamps_dir = ctx.dist_dir.join("configure-stamps");
        let _cfg_lock = crate::pkgdb::FileLock::exclusive(
            &stamps_dir.join(format!("{}.lock", &stamp_key[..16])),
        )?;
        let stamp_file = stamps_dir.join(format!("{}.ok", &stamp_key[..16]));
        let buildinfo_file = pkg_dir.join(format!("{}.buildinfo", unit.pkg_name));
        if configure_needed(unit.style == UnitStyle::Store, &stamp_file, pkg_dir) {
            let pkg_settings = ctx.project.settings_for(&unit.pkg_name);
            let prefix = match unit.style {
                UnitStyle::Store => ctx.store.unit_dir(&unit.unit_id),
                _ => ctx.dist_dir.to_path_buf(),
            };
            let mut cmd = Command::new("sh");
            cmd.arg("./configure")
                .arg(format!("--prefix={}", prefix.display()))
                .arg("--with-gcc=gcc")
                .env("CC", "gcc")
                .env("CXX", "g++")
                .current_dir(pkg_dir);
            if !pkg_settings.extra_include_dirs.is_empty() {
                let cflags: String = pkg_settings
                    .extra_include_dirs
                    .iter()
                    .map(|d| format!("-I{}", d.display()))
                    .collect::<Vec<_>>()
                    .join(" ");
                cmd.env("CPPFLAGS", cflags);
            }
            if !pkg_settings.extra_lib_dirs.is_empty() {
                let ldflags: String = pkg_settings
                    .extra_lib_dirs
                    .iter()
                    .map(|d| format!("-L{}", d.display()))
                    .collect::<Vec<_>>()
                    .join(" ");
                cmd.env("LDFLAGS", ldflags);
            }
            cmd.args(&pkg_settings.configure_options);

            let out = cmd.output().map_err(|e| {
                format!(
                    "failed to run `./configure` for {}: {e}",
                    unit.pkg_name
                )
            })?;
            if !out.status.success() {
                return Err(format!(
                    "./configure failed for {}:\n{}{}",
                    unit.pkg_name,
                    String::from_utf8_lossy(&out.stdout),
                    String::from_utf8_lossy(&out.stderr)
                ));
            }
            let _ = std::fs::write(&stamp_file, b"ok");
        }

        let hooked: Option<HookedBuildInfo> = if buildinfo_file.is_file() {
            Some(parse_buildinfo_file(&buildinfo_file)?)
        } else {
            // Also scan for any *.buildinfo file in pkg_dir
            std::fs::read_dir(pkg_dir)
                .ok()
                .and_then(|rd| {
                    rd.flatten()
                        .map(|e| e.path())
                        .find(|p| p.extension().is_some_and(|x| x == "buildinfo"))
                })
                .and_then(|p| parse_buildinfo_file(&p).ok())
        };

        return build_simple_unit(ctx, unit, pkg_dir, hooked.as_ref());
    }

    build_simple_unit(ctx, unit, pkg_dir, None)
}

/// Whether `./configure` must run. A store package's sources are unpacked afresh for each build
/// and removed after it, so the project's stamp says nothing about them; a local package needs it
/// again when its stamp is missing or the `.buildinfo` its `.buildinfo.in` makes is gone.
pub fn configure_needed(fresh_unpack: bool, stamp_file: &Path, pkg_dir: &Path) -> bool {
    if fresh_unpack || !stamp_file.is_file() {
        return true;
    }
    let Ok(rd) = std::fs::read_dir(pkg_dir) else {
        return true;
    };
    rd.flatten().any(|e| {
        let name = e.file_name();
        let name = name.to_string_lossy();
        name.strip_suffix(".buildinfo.in")
            .is_some_and(|stem| !pkg_dir.join(format!("{stem}.buildinfo")).is_file())
    })
}

#[cfg(test)]
mod tests {
    use super::configure_needed;

    #[test]
    fn configure_reruns_when_its_output_is_gone() {
        let dir = std::env::temp_dir().join(format!("church-cfg-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let stamp = dir.join("stamp.ok");
        assert!(configure_needed(false, &stamp, &dir));
        std::fs::write(&stamp, "ok").unwrap();
        assert!(!configure_needed(false, &stamp, &dir));
        // postgresql-libpq-configure: a fresh unpack has no `.buildinfo` even with the stamp.
        assert!(configure_needed(true, &stamp, &dir));
        std::fs::write(dir.join("p.buildinfo.in"), "").unwrap();
        assert!(configure_needed(false, &stamp, &dir));
        std::fs::write(dir.join("p.buildinfo"), "").unwrap();
        assert!(!configure_needed(false, &stamp, &dir));
        let _ = std::fs::remove_dir_all(&dir);
    }
}
