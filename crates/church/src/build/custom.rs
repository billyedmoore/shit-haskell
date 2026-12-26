//! Zero-GHC `build-type: Custom` driver: lazily solves & builds `setup-depends` (including `Cabal`
//! from Hackage into the store), compiles `Setup.hs` using `hsc`, runs `./Setup configure / build
//! / copy / register --gen-pkg-config`, and registers the resulting `.conf` into the store DB.

use crate::build::graph::execute_plan;
use crate::build::hsc_driver::run_hsc;
use crate::build::simple::BuildContext;
use crate::config::ChurchDirs;
use crate::hackage::index::HackageIndex;
use crate::pkgdb::{parse_conf, PackageDb, PackageStack};
use crate::solver::plan::{PlanUnit, UnitStyle};
use crate::solver::provider::{solve_install_plan, CompKey, SolveRequest, SolveScope};
use crate::syntax::version::VersionRange;
use std::path::{Path, PathBuf};
use std::process::Command;

#[allow(clippy::too_many_arguments)]
pub fn build_custom_unit(
    ctx: &BuildContext<'_>,
    dirs: &ChurchDirs,
    index: Option<&HackageIndex>,
    unit: &PlanUnit,
    pkg_dir: &Path,
    reuse_cabal_packages: bool,
    offline: bool,
    jobs: usize,
) -> Result<bool, String> {
    if unit.style == UnitStyle::Store {
        let is_lib = matches!(unit.comp, CompKey::Lib(_));
        if (is_lib && ctx.store.has_lib_unit(&unit.unit_id))
            || (!is_lib && ctx.store.has_exe_unit(&unit.unit_id))
        {
            return Ok(false);
        }
    }

    let gpd = unit
        .gpd
        .as_ref()
        .ok_or_else(|| format!("missing GPD for custom package {}", unit.pkg_name))?;

    // 1. Solve & build `setup-depends` (defaulting to `base`, `Cabal`) in isolated `Setup` scope!
    let mut setup_targets: Vec<(String, CompKey, VersionRange)> = Vec::new();
    if let Some(ref cs) = gpd.custom_setup {
        for dep in &cs.setup_depends {
            setup_targets.push((dep.package.clone(), CompKey::Lib(None), dep.range.clone()));
        }
    }
    if !setup_targets.iter().any(|(p, _, _)| p == "base") {
        setup_targets.push(("base".into(), CompKey::Lib(None), VersionRange::Any));
    }
    if !setup_targets.iter().any(|(p, _, _)| p == "Cabal") {
        setup_targets.push(("Cabal".into(), CompKey::Lib(None), VersionRange::Any));
    }

    let boot_db = PackageStack::load(&[ctx.compiler.global_db.clone()])?;
    let setup_plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: setup_targets,
        project: ctx.project,
        compiler: ctx.compiler,
        boot_db: &boot_db,
        index,
        dist_dir: ctx.dist_dir,
        backend: ctx.backend,
        opt_level: ctx.opt_level,
        extra_ghc_opts: &[],
        scope: SolveScope::Setup,
    })?;

    execute_plan(
        &setup_plan,
        dirs,
        ctx.project,
        ctx.compiler,
        ctx.store,
        index,
        ctx.dist_dir,
        ctx.local_pkg_db,
        ctx.backend,
        ctx.opt_level,
        &[],
        reuse_cabal_packages,
        offline,
        jobs,
        ctx.verbose,
    )?;

    // 2. Compile `Setup.hs` (or `Setup.lhs`) with `hsc`!
    let setup_src = [pkg_dir.join("Setup.hs"), pkg_dir.join("Setup.lhs")]
        .into_iter()
        .find(|p| p.is_file())
        .ok_or_else(|| format!("no Setup.hs or Setup.lhs found in {}", pkg_dir.display()))?;

    let _lock = if unit.style == UnitStyle::Store {
        Some(ctx.store.lock_unit(&unit.unit_id)?)
    } else {
        None
    };

    let staging = match unit.style {
        UnitStyle::Store => ctx.store.staging_dir(&unit.unit_id)?,
        _ => ctx.dist_dir.join("custom").join(&unit.unit_id),
    };
    std::fs::create_dir_all(&staging).map_err(|e| format!("{}: {e}", staging.display()))?;
    let work_dir = staging.join("_setup_work");
    std::fs::create_dir_all(&work_dir).map_err(|e| format!("{}: {e}", work_dir.display()))?;

    let setup_bin = work_dir.join("Setup");
    let mut args = vec![
        "--make".to_string(),
        "-o".to_string(),
        setup_bin.display().to_string(),
        "-odir".to_string(),
        work_dir.display().to_string(),
        "-hidir".to_string(),
        work_dir.display().to_string(),
        "-package-env=-".to_string(),
        "-clear-package-db".to_string(),
        "-global-package-db".to_string(),
        "-package-db".to_string(),
        ctx.store.package_db.display().to_string(),
        "-hide-all-packages".to_string(),
    ];
    for tid in &setup_plan.targets {
        args.push("-package-id".into());
        args.push(tid.clone());
    }
    args.push(setup_src.display().to_string());

    run_hsc(
        ctx.compiler,
        pkg_dir,
        &work_dir.join("setup.rsp"),
        &args,
        None,
        ctx.verbose,
    )?;

    // 3. Create temporary `hsc` GHC-compat shim dir for `./Setup` (zero GHC!)
    let shims_dir = work_dir.join("shims");
    let st = Command::new(&ctx.compiler.hsc_bin)
        .arg("--install-ghc-shims")
        .arg(&shims_dir)
        .status()
        .map_err(|e| format!("install shims for Setup.hs: {e}"))?;
    if !st.success() {
        return Err("failed to create hsc shims for Setup.hs".into());
    }

    // Build PATH with shims_dir + built build-tool-depends bin dirs + inherited PATH
    let setup_path_env = {
        let mut dirs_vec: Vec<PathBuf> = vec![shims_dir.clone()];
        for tid in &unit.tool_depends {
            let store_bin = ctx.store.unit_dir(tid).join("bin");
            if store_bin.is_dir() {
                dirs_vec.push(store_bin);
            } else if let Some(tu) = ctx.plan.units.get(tid) {
                if let Some(ref bp) = tu.bin_path {
                    if let Some(parent) = bp.parent() {
                        dirs_vec.push(parent.to_path_buf());
                    }
                }
            }
        }
        if let Some(cur) = std::env::var_os("PATH") {
            dirs_vec.extend(std::env::split_paths(&cur));
        }
        std::env::join_paths(dirs_vec)
            .map(|s| s.to_string_lossy().into_owned())
            .unwrap_or_default()
    };

    let dist_setup = work_dir.join("dist");
    let prefix = match unit.style {
        UnitStyle::Store => ctx.store.unit_dir(&unit.unit_id),
        _ => staging.clone(),
    };
    let is_lib = matches!(unit.comp, CompKey::Lib(_));

    // 4. Run `./Setup configure`
    let configure_cmd = |enable_tests: bool, enable_benches: bool| -> Command {
        let mut cfg_cmd = Command::new(&setup_bin);
        cfg_cmd
            .arg("configure")
            .arg(format!("--builddir={}", dist_setup.display()))
            .arg(format!("--prefix={}", prefix.display()))
            .arg(format!("--libdir={}", prefix.join("lib").display()))
            .arg("--libsubdir=")
            .arg(format!("--datadir={}", prefix.join("share").display()))
            .arg("--datasubdir=")
            .arg(format!("--with-ghc={}", shims_dir.join("ghc").display()))
            .arg(format!(
                "--with-ghc-pkg={}",
                shims_dir.join("ghc-pkg").display()
            ))
            .arg(format!(
                "--with-hsc2hs={}",
                shims_dir.join("hsc2hs").display()
            ))
            .arg("--package-db=clear")
            .arg("--package-db=global")
            .env("PATH", &setup_path_env)
            .current_dir(pkg_dir);

        for db in &ctx.project.extra_package_dbs {
            if db.exists() {
                cfg_cmd.arg(format!("--package-db={}", db.display()));
            }
        }
        cfg_cmd.arg(format!("--package-db={}", ctx.store.package_db.display()));
        if ctx.local_pkg_db.is_dir() {
            cfg_cmd.arg(format!("--package-db={}", ctx.local_pkg_db.display()));
        }
        cfg_cmd.arg(format!("--ipid={}", unit.unit_id));
        if enable_tests {
            cfg_cmd.arg("--enable-tests");
        }
        if enable_benches {
            cfg_cmd.arg("--enable-benchmarks");
        }
        if !unit.flags.is_empty() {
            let fl: Vec<String> = unit
                .flags
                .iter()
                .map(|(k, &v)| format!("{}{k}", if v { "" } else { "-" }))
                .collect();
            cfg_cmd.arg(format!("--flags={}", fl.join(" ")));
        }
        // Cabal's `./Setup configure` configures all components of the package at once
        // (e.g., building `exe:darcs` also configures and builds the internal library).
        // Pass `--dependency=` pins for every external dependency across all sibling plan
        // units of this package so Cabal never picks a conflicting version (such as boot
        // `bytestring-0.12` vs store `bytestring-0.11`) from the shared store package DB.
        let mut seen_deps: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
        let mut add_dep = |dep_uid: &str| {
            if let Some(du) = ctx.plan.units.get(dep_uid) {
                if du.pkg_name == unit.pkg_name && du.version == unit.version {
                    return;
                }
                let dep_key = match &du.comp {
                    CompKey::Lib(Some(sub)) => format!("{}:{sub}", du.pkg_name),
                    _ => du.pkg_name.clone(),
                };
                if seen_deps.insert(dep_key.clone()) {
                    cfg_cmd.arg(format!("--dependency={dep_key}={dep_uid}"));
                }
            }
        };
        for dep_uid in &unit.depends {
            add_dep(dep_uid);
        }
        for sibling in ctx.plan.units.values() {
            if sibling.pkg_name == unit.pkg_name
                && sibling.version == unit.version
                && sibling.unit_id != unit.unit_id
            {
                for dep_uid in &sibling.depends {
                    add_dep(dep_uid);
                }
            }
        }
        cfg_cmd
    };
    let attempts = configure_attempts(
        unit.style == UnitStyle::Local,
        &unit.comp,
        !gpd.test_suites.is_empty(),
        !gpd.benchmarks.is_empty(),
    );
    let mut configured = Err(String::new());
    for (tests, benches) in attempts {
        configured = run_setup_step(&mut configure_cmd(tests, benches), "configure", &unit.pkg_name);
        if configured.is_ok() {
            break;
        }
    }
    configured?;

    // 5. Run `./Setup build` (targeting the specific component)
    let mut bld_cmd = Command::new(&setup_bin);
    bld_cmd
        .arg("build")
        .arg(format!("--builddir={}", dist_setup.display()))
        .env("PATH", &setup_path_env)
        .current_dir(pkg_dir);
    match &unit.comp {
        CompKey::Lib(None) => {
            bld_cmd.arg(format!("lib:{}", unit.pkg_name));
        }
        CompKey::Lib(Some(sub)) => {
            bld_cmd.arg(format!("lib:{sub}"));
        }
        CompKey::Exe(e) => {
            bld_cmd.arg(format!("exe:{e}"));
        }
        CompKey::Test(t) => {
            bld_cmd.arg(format!("test:{t}"));
        }
        CompKey::Bench(b) => {
            bld_cmd.arg(format!("bench:{b}"));
        }
    }
    run_setup_step(&mut bld_cmd, "build", &unit.pkg_name)?;

    if !is_lib {
        // Non-library Custom component (executable, test-suite, benchmark)
        let comp_name = unit.comp.name_opt().unwrap_or(&unit.pkg_name);
        let built_bin = dist_setup
            .join("build")
            .join(comp_name)
            .join(comp_name);
        if !built_bin.is_file() {
            return Err(format!(
                "Setup build did not produce expected binary {}",
                built_bin.display()
            ));
        }
        match unit.style {
            UnitStyle::Store => {
                let bin_out = staging.join("bin");
                std::fs::create_dir_all(&bin_out)
                    .map_err(|e| format!("{}: {e}", bin_out.display()))?;
                std::fs::copy(&built_bin, bin_out.join(comp_name))
                    .map_err(|e| format!("copy custom exe {}: {e}", built_bin.display()))?;
                let share_out = staging.join("share");
                let _ = crate::build::cbits::copy_data_files(
                    pkg_dir,
                    &gpd.data_dir,
                    &gpd.data_files,
                    &share_out,
                )?;
                let _ = std::fs::remove_dir_all(&work_dir);
                ctx.store.commit_exe_unit(&unit.unit_id, &staging)?;
            }
            UnitStyle::Local => {
                if let Some(ref dest) = unit.bin_path {
                    if let Some(p) = dest.parent() {
                        std::fs::create_dir_all(p)
                            .map_err(|e| format!("{}: {e}", p.display()))?;
                    }
                    std::fs::copy(&built_bin, dest)
                        .map_err(|e| format!("copy custom exe {}: {e}", built_bin.display()))?;
                }
            }
            UnitStyle::PreExisting => {}
        }
        return Ok(true);
    }

    // 6. Run `./Setup copy` into staging (using `--destdir` for store atomicity),
    // targeting only the library component we built so packages with both a library
    // and executables (e.g. `uuagc`) don't fail trying to copy unbuilt executables.
    let copy_target = match &unit.comp {
        CompKey::Lib(None) => Some(format!("lib:{}", unit.pkg_name)),
        CompKey::Lib(Some(sub)) => Some(format!("lib:{sub}")),
        _ => None,
    };
    let mut copy_cmd = Command::new(&setup_bin);
    copy_cmd
        .arg("copy")
        .arg(format!("--builddir={}", dist_setup.display()))
        .env("PATH", &setup_path_env);
    if unit.style == UnitStyle::Store {
        let destdir = work_dir.join("destdir");
        copy_cmd.arg(format!("--destdir={}", destdir.display()));
        if let Some(ref target) = copy_target {
            copy_cmd.arg(target);
        }
        copy_cmd.current_dir(pkg_dir);
        run_setup_step(&mut copy_cmd, "copy", &unit.pkg_name)?;
        // Move destdir/<prefix>/* into staging
        let stripped_prefix = prefix.strip_prefix("/").unwrap_or(&prefix);
        let copied_root = destdir.join(stripped_prefix);
        if copied_root.is_dir() {
            copy_dir_recursive(&copied_root, &staging)?;
        }
    } else {
        if let Some(ref target) = copy_target {
            copy_cmd.arg(target);
        }
        copy_cmd.current_dir(pkg_dir);
        run_setup_step(&mut copy_cmd, "copy", &unit.pkg_name)?;
    }

    // 7. Run `./Setup register --gen-pkg-config=...` and register into DB
    let conf_out = work_dir.join("pkg.conf");
    let mut reg_cmd = Command::new(&setup_bin);
    reg_cmd
        .arg("register")
        .arg(format!("--builddir={}", dist_setup.display()))
        .arg(format!("--gen-pkg-config={}", conf_out.display()))
        .env("PATH", &setup_path_env)
        .current_dir(pkg_dir);
    run_setup_step(&mut reg_cmd, "register", &unit.pkg_name)?;

    let conf_text = std::fs::read_to_string(&conf_out)
        .map_err(|e| format!("reading generated pkg.conf: {e}"))?;
    let mut pkgs = parse_conf(&conf_text)?;
    let _ = std::fs::remove_dir_all(&work_dir);

    if let Some(mut pkg_conf) = pkgs.pop() {
        pkg_conf.set("id", unit.unit_id.clone());
        pkg_conf.set("key", unit.unit_id.clone());
        match unit.style {
            UnitStyle::Store => {
                ctx.store
                    .commit_lib_unit(&unit.unit_id, &staging, &pkg_conf)?;
            }
            UnitStyle::Local => {
                PackageDb::register_atomic(ctx.local_pkg_db, &pkg_conf)?;
            }
            UnitStyle::PreExisting => {}
        }
    }

    Ok(true)
}

/// The `(--enable-tests, --enable-benchmarks)` choices to configure a Custom package with, in
/// order. A Custom package is configured once for all its components, and cabal-install enables a
/// local package's test suites and benchmarks whenever the solver can, so its Setup sees them
/// enabled even when building another component (process-tests' build hook only builds inside
/// `withTestLBI`). Try that first, then only the stanza being built.
pub fn configure_attempts(local: bool, comp: &CompKey, has_tests: bool, has_benches: bool) -> Vec<(bool, bool)> {
    let wanted = (matches!(comp, CompKey::Test(_)), matches!(comp, CompKey::Bench(_)));
    let all = (wanted.0 || (local && has_tests), wanted.1 || (local && has_benches));
    if all == wanted {
        vec![wanted]
    } else {
        vec![all, wanted]
    }
}

fn run_setup_step(cmd: &mut Command, step: &str, pkg: &str) -> Result<(), String> {
    let out = cmd
        .output()
        .map_err(|e| format!("Setup {step} for {pkg}: {e}"))?;
    if !out.status.success() {
        return Err(format!(
            "Setup {step} failed for {pkg}:\n{}{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}

fn copy_dir_recursive(src: &Path, dst: &Path) -> Result<(), String> {
    std::fs::create_dir_all(dst).map_err(|e| format!("{}: {e}", dst.display()))?;
    for entry in std::fs::read_dir(src).map_err(|e| format!("{}: {e}", src.display()))? {
        let entry = entry.map_err(|e| e.to_string())?;
        let p = entry.path();
        let target: PathBuf = dst.join(entry.file_name());
        if p.is_dir() {
            copy_dir_recursive(&p, &target)?;
        } else {
            std::fs::copy(&p, &target)
                .map_err(|e| format!("copy {} -> {}: {e}", p.display(), target.display()))?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::configure_attempts;
    use crate::solver::provider::CompKey;

    #[test]
    fn custom_local_packages_configure_with_their_stanzas_first() {
        let exe = CompKey::Exe("cli-child".into());
        assert_eq!(configure_attempts(true, &exe, true, false), vec![(true, false), (false, false)]);
        assert_eq!(configure_attempts(false, &exe, true, true), vec![(false, false)]);
        assert_eq!(configure_attempts(true, &CompKey::Test("t".into()), true, false), vec![(true, false)]);
        assert_eq!(configure_attempts(true, &CompKey::Lib(None), false, false), vec![(false, false)]);
    }
}
