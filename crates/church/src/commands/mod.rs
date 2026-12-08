//! Implementations of all CHURCH subcommands (`build`, `run`, `test`, `bench`, `exec`, `repl`,
//! `install`, `update`, `list-bin`, `clean`, `freeze`, `unpack`/`get`, `init`, `check`, `info`,
//! `path`, `store gc`, `--install-shims`).

pub mod repl;

use crate::build::codegen::pkg_ident;
use crate::build::graph::execute_plan;
use crate::build::hsc_driver::write_ghc_environment_file;
use crate::cli::{CliArgs, CommandKind};
use crate::config::{
    ChurchDirs, CompilerInfo, CABAL_COMPAT_VERSION, CHURCH_TAGLINE, CHURCH_VERSION,
};
use crate::hackage::fetch::{fetch_git_package, unpack_package};
use crate::hackage::index::{update_hackage_index, HackageIndex};
use crate::hackage::security::sha256_bytes;
use crate::pkgdb::PackageStack;
use crate::solver::plan::UnitStyle;
use crate::solver::provider::{
    solve_install_plan, solve_install_plan_detailed, SolveFailure, CompKey, LocalPackage, SolveRequest, SolveScope,
};
use crate::store::Store;
use crate::syntax::cabal::parse_cabal;
use crate::syntax::project::{parse_project_file, ConstraintKind, ProjectConfig};
use crate::syntax::version::{Version, VersionRange};
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::process::Command;

pub fn dispatch(cli: &CliArgs) -> Result<i32, String> {
    let dirs = ChurchDirs::resolve();

    match cli.command {
        CommandKind::Help => {
            let as_cabal = cli.invoked_as_cabal;
            match cli.help_topic.as_deref() {
                None => print!("{}", crate::help::global_help(as_cabal)),
                Some(t) => match crate::help::find(t) {
                    Some(c) => print!("{}", crate::help::command_help(c, as_cabal)),
                    None => {
                        return Err(format!(
                            "{}{}",
                            crate::help::error_prefix(as_cabal),
                            crate::help::unknown_command(t, as_cabal)
                        ))
                    }
                },
            }
            return Ok(0);
        }
        CommandKind::Version => {
            if cli.invoked_as_cabal {
                println!("cabal-install version {CABAL_COMPAT_VERSION}");
                println!("compiled using version {CABAL_COMPAT_VERSION} of the Cabal library ({CHURCH_TAGLINE}, church {CHURCH_VERSION})");
            } else {
                println!("{CHURCH_TAGLINE}");
                println!("church {CHURCH_VERSION} (cabal-install {CABAL_COMPAT_VERSION} compatible)");
            }
            return Ok(0);
        }
        CommandKind::NumericVersion => {
            if cli.invoked_as_cabal {
                println!("{CABAL_COMPAT_VERSION}");
            } else {
                println!("{CHURCH_VERSION}");
            }
            return Ok(0);
        }
        CommandKind::InstallShims => {
            let dir = cli.shims_dir.as_deref().unwrap_or(Path::new("."));
            install_shims(dir)?;
            return Ok(0);
        }
        CommandKind::Update => {
            update_hackage_index(&dirs, cli.verbose)?;
            return Ok(0);
        }
        CommandKind::Clean => {
            let bdir = if let Ok(cwd) = std::env::current_dir() {
                if let Ok((project_root, project)) = load_merged_project(&cwd, &dirs, cli) {
                    resolve_dist_dir(&project_root, &project, cli)
                } else {
                    cli.builddir
                        .clone()
                        .unwrap_or_else(|| PathBuf::from("dist-newstyle"))
                }
            } else {
                cli.builddir
                    .clone()
                    .unwrap_or_else(|| PathBuf::from("dist-newstyle"))
            };
            if bdir.exists() {
                std::fs::remove_dir_all(&bdir)
                    .map_err(|e| format!("failed to remove {}: {e}", bdir.display()))?;
            }
            return Ok(0);
        }
        CommandKind::Path => {
            let compiler = CompilerInfo::probe(cli.with_compiler.as_deref()).ok();
            let store_dir = match (&cli.store_dir, &compiler) {
                (Some(s), _) => s.clone(),
                (None, Some(c)) => dirs.store_root.join(c.store_subdir_name()),
                (None, None) => dirs.store_root.clone(),
            };
            println!("store-dir: {}", store_dir.display());
            println!("cache-home: {}", dirs.packages_dir.display());
            println!("config-file: {}", dirs.config_file.display());
            println!("installdir: {}", dirs.install_dir.display());
            if let Some(c) = compiler {
                println!("compiler: {}", c.hsc_bin.display());
                println!("global-package-db: {}", c.global_db.display());
            }
            return Ok(0);
        }
        CommandKind::StoreGc => {
            let compiler = CompilerInfo::probe(cli.with_compiler.as_deref())?;
            let store = Store::open(&dirs, &compiler, cli.store_dir.as_deref());
            let removed = store.gc()?;
            if cli.verbose > 0 {
                eprintln!("Cleaned {removed} temporary store entries.");
            }
            return Ok(0);
        }
        CommandKind::Init => {
            cmd_init(cli)?;
            return Ok(0);
        }
        CommandKind::Check => {
            return cmd_check();
        }
        CommandKind::Unpack => {
            cmd_unpack(cli, &dirs)?;
            return Ok(0);
        }
        CommandKind::Info => {
            cmd_info(cli, &dirs)?;
            return Ok(0);
        }
        _ => {}
    }

    // All remaining commands load project config, compiler, store, and solve an InstallPlan.
    let cwd = std::env::current_dir().map_err(|e| format!("current_dir: {e}"))?;
    let (project_root, mut project) = load_merged_project(&cwd, &dirs, cli)?;

    let compiler = CompilerInfo::probe(effective_project_compiler(
        cli.with_compiler.as_deref(),
        project.with_compiler.as_deref(),
    ))?;
    let store = Store::open(
        &dirs,
        &compiler,
        cli.store_dir.as_deref().or(project.store_dir.as_deref()),
    );
    let dist_dir = resolve_dist_dir(&project_root, &project, cli);
    let local_pkg_db = dist_dir.join("packagedb").join(compiler.dist_compiler_dir());
    let reuse_cabal = cli
        .reuse_cabal_packages
        .or(project.reuse_cabal_packages)
        .unwrap_or(false);
    let offline = cli.offline.or(project.offline).unwrap_or(false);
    let backend = cli
        .hsc_backend
        .clone()
        .or(project.hsc_backend.clone())
        .or_else(|| std::env::var("HSC_BACKEND").ok())
        .unwrap_or_else(|| "native".into());
    let opt_level = cli.optimization.or(project.optimization).unwrap_or(1);
    let jobs = cli.jobs.or(project.jobs).unwrap_or_else(|| {
        std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(4)
    });

    // Discover local workspace packages + git source-repository-packages
    let (mut local_packages, workspace_pkgs) =
        discover_local_packages(&project_root, &project, &dirs, &dist_dir)?;

    // Apply top-level `flags:` and `program-options { ghc-options: ... }` from cabal.project
    // to workspace local packages (per-package settings & CLI `-f` take higher precedence).
    if !project.default_flags.is_empty() || !project.program_ghc_options.is_empty() {
        for lp in &local_packages {
            if !workspace_pkgs.is_empty() && !workspace_pkgs.contains(&lp.gpd.name) {
                continue;
            }
            let st = project
                .package_settings
                .entry(lp.gpd.name.clone())
                .or_default();
            for (fname, fval) in &project.default_flags {
                if lp.gpd.flags.iter().any(|f| f.name == *fname) && !st.flags.contains_key(fname) {
                    st.flags.insert(fname.clone(), *fval);
                }
            }
            if !project.program_ghc_options.is_empty() {
                let mut combined = project.program_ghc_options.clone();
                combined.extend(st.ghc_options.iter().cloned());
                st.ghc_options = combined;
            }
        }
    }

    // Apply CLI `-f` flags to all local packages (highest precedence)
    if !cli.flags.is_empty() {
        for lp in &local_packages {
            let st = project
                .package_settings
                .entry(lp.gpd.name.clone())
                .or_default();
            for (fname, fval) in &cli.flags {
                if lp.gpd.flags.iter().any(|f| f.name == *fname) {
                    st.flags.insert(fname.clone(), *fval);
                }
            }
        }
    }

    // Open Hackage index lazily (not required for offline local-only boot-package projects!)
    let index = HackageIndex::open(&dirs, reuse_cabal, project.index_state.as_deref()).ok();

    let mut db_paths = vec![compiler.global_db.clone()];
    db_paths.extend(project.extra_package_dbs.iter().cloned());
    let boot_db = PackageStack::load(&db_paths)?;

    // Handle `install` of external Hackage packages (when outside a project or target isn't local)
    if cli.command == CommandKind::Install {
        return cmd_install(
            cli,
            &dirs,
            &project,
            &compiler,
            &store,
            &boot_db,
            index.as_ref(),
            &mut local_packages,
            &workspace_pkgs,
            &dist_dir,
            &local_pkg_db,
            &backend,
            opt_level,
            reuse_cabal,
            offline,
            jobs,
        );
    }

    // Resolve target selectors to concrete `(pkg, CompKey)` goals
    let include_tests = cli.command == CommandKind::Test
        || cli.enable_tests.or(project.tests).unwrap_or(false);
    let include_benches = cli.command == CommandKind::Bench
        || cli.enable_benchmarks.or(project.benchmarks).unwrap_or(false);
    let targets = resolve_targets_with_env(
        &local_packages,
        Some(&workspace_pkgs),
        &cli.targets,
        &cli.command,
        include_tests,
        include_benches,
        Some(&compiler.eval_env),
        Some(&project),
    )?;

    if targets.is_empty() && !matches!(cli.command, CommandKind::Exec | CommandKind::Repl) {
        if local_packages.is_empty() {
            let p = if cli.invoked_as_cabal { "cabal" } else { "church" };
            return Err(format!(
                "There is no <pkgname>.cabal package file or cabal.project file. To build \
                 packages locally you need at minimum a <pkgname>.cabal file. You can use \
                 '{p} init' to create one."
            ));
        }
        return Err("no buildable targets matched (check your .cabal file or target selector)".into());
    }

    let solve_without = |skipped: &[(String, CompKey)]| {
        let root_targets: Vec<(String, CompKey, VersionRange)> = targets
            .iter()
            .filter(|t| !skipped.contains(t))
            .map(|(p, c)| (p.clone(), c.clone(), VersionRange::Any))
            .collect();
        solve_install_plan_detailed(&SolveRequest {
            local_packages: &local_packages,
            root_targets,
            project: &project,
            compiler: &compiler,
            boot_db: &boot_db,
            index: index.as_ref(),
            dist_dir: &dist_dir,
            backend: &backend,
            opt_level,
            extra_ghc_opts: &cli.ghc_options,
            scope: SolveScope::Main,
        })
    };

    if cli.verbose > 0 && cli.command != CommandKind::ListBin {
        eprintln!("Resolving dependencies...");
    }
    // `tests: True` / `benchmarks: True` in cabal.project (not asked for on the command line)
    // often pulls in `doctest` / `inspection-testing`, which need the GHC API that hsc cannot
    // provide. Skip just the test suites / benchmarks whose solve needs it, and build the rest.
    let (drop_tests, drop_benches) =
        project_stanzas_to_drop(&cli, &project, include_tests, include_benches);
    let mut skipped: Vec<(String, CompKey)> = Vec::new();
    let plan = loop {
        let failure = match solve_without(&skipped) {
            Ok(plan) => break plan,
            Err(f) => f,
        };
        let culprits = ghc_api_stanzas_to_skip(&failure, drop_tests, drop_benches, &skipped);
        if culprits.is_empty() || skipped.len() + culprits.len() >= targets.len() {
            return Err(failure.message.into());
        }
        let users = failure.ghc_api.map(|g| g.users.join(", ")).unwrap_or_default();
        for (p, c) in &culprits {
            eprintln!(
                "Warning: skipping {p}:{} (enabled by cabal.project): it needs the GHC API \
                 (`ghc` library) via {users}, which hsc does not provide. \
                 Pass --enable-tests / --enable-benchmarks to make this an error.",
                c.cabal_name()
            );
        }
        skipped.extend(culprits);
    };

    if cli.command == CommandKind::Freeze {
        let freeze_path = project_root.join("cabal.project.freeze");
        let text = plan.render_freeze();
        if cli.dry_run {
            // cabal prints the would-be freeze file and leaves the project untouched.
            print!("{text}");
            return Ok(0);
        }
        std::fs::write(&freeze_path, text)
            .map_err(|e| format!("{}: {e}", freeze_path.display()))?;
        let _ = plan.write_plan_json(&dist_dir);
        if cli.verbose > 0 {
            eprintln!("Wrote {}", freeze_path.display());
        }
        return Ok(0);
    }

    if cli.command == CommandKind::ListBin {
        // Print absolute paths to matching executable / test / bench binaries (one per line, no noise)
        let mut printed = false;
        for uid in &plan.targets {
            if let Some(u) = plan.units.get(uid) {
                if let Some(ref bp) = u.bin_path {
                    println!("{}", bp.display());
                    printed = true;
                }
            }
        }
        if !printed {
            // Fallback: print all local executables in the plan
            for u in plan.units.values() {
                if u.style == UnitStyle::Local {
                    if let Some(ref bp) = u.bin_path {
                        println!("{}", bp.display());
                        printed = true;
                    }
                }
            }
        }
        if !printed {
            return Err("no executable targets found".into());
        }
        return Ok(0);
    }

    if cli.dry_run || cli.verbose > 1 {
        print_plan_summary(&plan, &store, opt_level, cli.dry_run);
    }
    if cli.dry_run {
        return Ok(0);
    }

    let _ = plan.write_plan_json(&dist_dir);

    // Build all units in the plan
    execute_plan(
        &plan,
        &dirs,
        &project,
        &compiler,
        &store,
        index.as_ref(),
        &dist_dir,
        &local_pkg_db,
        &backend,
        opt_level,
        &cli.ghc_options,
        reuse_cabal,
        offline,
        jobs,
        cli.verbose,
    )?;

    // Optionally write `.ghc.environment.*` if requested
    if matches!(
        cli.write_ghc_env_files
            .as_deref()
            .or(project.write_ghc_env_files.as_deref()),
        Some("always")
    ) {
        let env_path = project_root.join(format!(
            ".ghc.environment.{}-{}-{}",
            compiler.eval_env.arch, compiler.eval_env.os, compiler.ghc_compat_version
        ));
        let lib_uids = repl::main_library_closure(&plan);
        let mut dbs = Vec::new();
        if store.package_db.is_dir() {
            dbs.push(store.package_db.clone());
        }
        if local_pkg_db.is_dir() {
            dbs.push(local_pkg_db.clone());
        }
        let _ = write_ghc_environment_file(&env_path, &dbs, &lib_uids);
    }

    match cli.command {
        CommandKind::Build => Ok(0),
        CommandKind::Run => {
            let exe_unit = plan
                .targets
                .iter()
                .filter_map(|uid| plan.units.get(uid))
                .find(|u| matches!(u.comp, CompKey::Exe(_)) && u.bin_path.is_some())
                .ok_or("no executable target to run")?;
            let bin = exe_unit.bin_path.as_ref().unwrap();
            let mut cmd = Command::new(bin);
            cmd.args(&cli.passthrough);
            apply_plan_runtime_env(&mut cmd, &plan, &store, exe_unit);
            let status = cmd
                .status()
                .map_err(|e| format!("failed to run {}: {e}", bin.display()))?;
            Ok(status.code().unwrap_or(1))
        }
        CommandKind::Test => {
            let mut passed = 0usize;
            let mut failed = 0usize;
            let test_units: Vec<_> = plan
                .targets
                .iter()
                .filter_map(|uid| plan.units.get(uid))
                .filter(|u| matches!(u.comp, CompKey::Test(_)) && u.bin_path.is_some())
                .collect();
            if test_units.is_empty() {
                return Err("no test-suite targets found".into());
            }
            for tu in test_units {
                let name = tu.comp.name_opt().unwrap_or("test");
                let bin = tu.bin_path.as_ref().unwrap();
                if cli.verbose > 0 {
                    eprintln!("Running 1 test suites...");
                    eprintln!("Test suite {name}: RUNNING...");
                }
                let mut cmd = Command::new(bin);
                cmd.args(&cli.test_options).args(&cli.passthrough);
                if let Some(ld) = &tu.local_dir {
                    cmd.current_dir(ld);
                }
                apply_plan_runtime_env(&mut cmd, &plan, &store, tu);
                let st = cmd
                    .status()
                    .map_err(|e| format!("failed to run test `{name}`: {e}"))?;
                if st.success() {
                    passed += 1;
                    if cli.verbose > 0 {
                        eprintln!("Test suite {name}: PASS");
                    }
                } else {
                    failed += 1;
                    eprintln!("Test suite {name}: FAIL");
                }
            }
            if cli.verbose > 0 {
                eprintln!(
                    "{passed} of {} test suites ({passed} of {} test cases) passed.",
                    passed + failed,
                    passed + failed
                );
            }
            Ok(if failed == 0 { 0 } else { 1 })
        }
        CommandKind::Bench => {
            let bench_units: Vec<_> = plan
                .targets
                .iter()
                .filter_map(|uid| plan.units.get(uid))
                .filter(|u| matches!(u.comp, CompKey::Bench(_)) && u.bin_path.is_some())
                .collect();
            if bench_units.is_empty() {
                return Err("no benchmark targets found".into());
            }
            for bu in bench_units {
                let name = bu.comp.name_opt().unwrap_or("bench");
                let bin = bu.bin_path.as_ref().unwrap();
                if cli.verbose > 0 {
                    eprintln!("Running benchmark {name}...");
                }
                let mut cmd = Command::new(bin);
                cmd.args(&cli.benchmark_options).args(&cli.passthrough);
                if let Some(ld) = &bu.local_dir {
                    cmd.current_dir(ld);
                }
                apply_plan_runtime_env(&mut cmd, &plan, &store, bu);
                let st = cmd
                    .status()
                    .map_err(|e| format!("failed to run benchmark `{name}`: {e}"))?;
                if !st.success() {
                    return Ok(st.code().unwrap_or(1));
                }
            }
            Ok(0)
        }
        CommandKind::Exec => {
            let Some((prog, prog_args)) = cli.passthrough.split_first() else {
                return Err("church exec: missing command to execute".into());
            };
            let env_file = dist_dir.join("cache").join("church.ghc.environment");
            let lib_uids = repl::main_library_closure(&plan);
            let mut dbs = Vec::new();
            if store.package_db.is_dir() {
                dbs.push(store.package_db.clone());
            }
            if local_pkg_db.is_dir() {
                dbs.push(local_pkg_db.clone());
            }
            write_ghc_environment_file(&env_file, &dbs, &lib_uids)?;

            let mut path_dirs: Vec<PathBuf> = Vec::new();
            for u in plan.units.values() {
                if u.style == UnitStyle::Store && matches!(u.comp, CompKey::Exe(_)) {
                    let b = store.unit_dir(&u.unit_id).join("bin");
                    if b.is_dir() {
                        path_dirs.push(b);
                    }
                } else if let Some(ref bp) = u.bin_path {
                    if let Some(p) = bp.parent() {
                        path_dirs.push(p.to_path_buf());
                    }
                }
            }
            if let Some(cur) = std::env::var_os("PATH") {
                path_dirs.extend(std::env::split_paths(&cur));
            }
            let joined_path = std::env::join_paths(path_dirs)
                .map(|s| s.to_string_lossy().into_owned())
                .unwrap_or_default();

            let st = Command::new(prog)
                .args(prog_args)
                .env("GHC_ENVIRONMENT", &env_file)
                .env("PATH", &joined_path)
                .status()
                .map_err(|e| format!("church exec `{prog}`: {e}"))?;
            Ok(st.code().unwrap_or(1))
        }
        CommandKind::Repl => repl::run_repl(
            &plan,
            &project,
            &compiler,
            &store,
            &boot_db,
            &dist_dir,
            &local_pkg_db,
            &cli.ghc_options,
        ),
        _ => Ok(0),
    }
}

fn apply_plan_runtime_env(
    cmd: &mut Command,
    plan: &crate::solver::plan::InstallPlan,
    store: &Store,
    unit: &crate::solver::plan::PlanUnit,
) {
    // Export `<pkg>_datadir` for every local package in the plan so executables and test suites
    // can locate data-files from both their own package and local library dependencies.
    for u in plan.units.values() {
        if let (Some(ld), Some(gpd)) = (&u.local_dir, &u.gpd) {
            let ddir = if gpd.data_dir.is_empty() {
                ld.clone()
            } else {
                ld.join(&gpd.data_dir)
            };
            cmd.env(format!("{}_datadir", pkg_ident(&gpd.name)), ddir);
        }
    }
    if let (Some(ld), Some(gpd)) = (&unit.local_dir, &unit.gpd) {
        let ddir = if gpd.data_dir.is_empty() {
            ld.clone()
        } else {
            ld.join(&gpd.data_dir)
        };
        cmd.env(format!("{}_datadir", pkg_ident(&gpd.name)), ddir);
    }

    let mut path_dirs: Vec<PathBuf> = Vec::new();
    let mut push_unit_bin = |u: &crate::solver::plan::PlanUnit| {
        if u.style == UnitStyle::Store && matches!(u.comp, CompKey::Exe(_)) {
            let b = store.unit_dir(&u.unit_id).join("bin");
            if b.is_dir() && !path_dirs.contains(&b) {
                path_dirs.push(b);
            }
        } else if let Some(ref bp) = u.bin_path {
            if let Some(p) = bp.parent() {
                let pb = p.to_path_buf();
                if pb.is_dir() && !path_dirs.contains(&pb) {
                    path_dirs.push(pb);
                }
            }
        }
    };

    // Prioritize explicit `build-tool-depends` / `build-tools` units first, then any built exes in plan.
    for tid in &unit.tool_depends {
        if let Some(tu) = plan.units.get(tid) {
            push_unit_bin(tu);
        }
    }
    for u in plan.units.values() {
        if matches!(u.comp, CompKey::Exe(_)) {
            push_unit_bin(u);
        }
    }

    if !path_dirs.is_empty() {
        if let Some(cur) = std::env::var_os("PATH") {
            path_dirs.extend(std::env::split_paths(&cur));
        }
        if let Ok(joined) = std::env::join_paths(path_dirs) {
            cmd.env("PATH", joined);
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn cmd_install(
    cli: &CliArgs,
    dirs: &ChurchDirs,
    project: &ProjectConfig,
    compiler: &CompilerInfo,
    store: &Store,
    boot_db: &PackageStack,
    index: Option<&HackageIndex>,
    local_packages: &mut [LocalPackage],
    workspace_pkgs: &BTreeSet<String>,
    dist_dir: &Path,
    local_pkg_db: &Path,
    backend: &str,
    opt_level: u8,
    reuse_cabal: bool,
    offline: bool,
    jobs: usize,
) -> Result<i32, String> {
    let install_dir = cli
        .installdir
        .clone()
        .unwrap_or_else(|| dirs.install_dir.clone());
    if !cli.dry_run {
        std::fs::create_dir_all(&install_dir)
            .map_err(|e| format!("{}: {e}", install_dir.display()))?;
    }
    let overwrite = cli.overwrite_policy.as_deref().unwrap_or("always") == "always";
    let method = cli.install_method.as_deref().unwrap_or("symlink");

    // Determine install targets: either local executables or Hackage package specs like `ShellCheck` / `ShellCheck-0.11.0`
    let mut root_targets: Vec<(String, CompKey, VersionRange)> = Vec::new();
    let specs = if cli.targets.is_empty() {
        vec!["all".to_string()]
    } else {
        cli.targets.clone()
    };

    for spec in &specs {
        // Check local packages first
        if let Ok(local_t) = resolve_targets_with_env(
            local_packages,
            Some(workspace_pkgs),
            &[spec.clone()],
            &CommandKind::Install,
            false,
            false,
            Some(&compiler.eval_env),
            Some(project),
        ) {
            if !local_t.is_empty() {
                for (p, c) in local_t {
                    if matches!(c, CompKey::Exe(_)) || cli.install_lib {
                        root_targets.push((p, c, VersionRange::Any));
                    }
                }
                continue;
            }
        }
        // Otherwise look up in Hackage index (`pkg` or `pkg-ver`)
        let idx = index.ok_or("Hackage index required to install external package; run `church update`")?;
        let (pkg_name, ver_opt) = split_pkg_ver(spec, idx);
        let ver = match ver_opt {
            Some(v) => v,
            None => idx
                .latest_preferred_version(&pkg_name)
                .ok_or_else(|| format!("package `{pkg_name}` not found on Hackage"))?,
        };
        let cabal_text = idx.read_cabal_string(&pkg_name, &ver)?;
        let gpd = parse_cabal(&cabal_text)?;
        let range = VersionRange::Eq(ver);
        if cli.install_lib {
            if let Some(ref lib_tree) = gpd.library {
                if is_component_buildable(&gpd, lib_tree, &compiler.eval_env, Some(project), true) {
                    root_targets.push((pkg_name.clone(), CompKey::Lib(None), range.clone()));
                }
            }
        }
        for (exe_name, exe_tree) in &gpd.executables {
            if is_component_buildable(&gpd, exe_tree, &compiler.eval_env, Some(project), false) {
                root_targets.push((pkg_name.clone(), CompKey::Exe(exe_name.clone()), range.clone()));
            }
        }
    }

    if root_targets.is_empty() {
        return Err("no installable targets found".into());
    }

    if cli.verbose > 0 {
        eprintln!("Resolving dependencies...");
    }
    let plan = solve_install_plan(&SolveRequest {
        local_packages,
        root_targets,
        project,
        compiler,
        boot_db,
        index,
        dist_dir,
        backend,
        opt_level,
        extra_ghc_opts: &cli.ghc_options,
        scope: SolveScope::Main,
    })?;

    if cli.dry_run || cli.verbose > 1 {
        print_plan_summary(&plan, store, opt_level, cli.dry_run);
    }
    if cli.dry_run {
        return Ok(0);
    }

    execute_plan(
        &plan,
        dirs,
        project,
        compiler,
        store,
        index,
        dist_dir,
        local_pkg_db,
        backend,
        opt_level,
        &cli.ghc_options,
        reuse_cabal,
        offline,
        jobs,
        cli.verbose,
    )?;

    for uid in &plan.targets {
        let Some(u) = plan.units.get(uid) else {
            continue;
        };
        if let CompKey::Exe(ref exe_name) = u.comp {
            let src_bin = match u.style {
                UnitStyle::Store => store.unit_dir(&u.unit_id).join("bin").join(exe_name),
                UnitStyle::Local => u.bin_path.clone().unwrap_or_default(),
                UnitStyle::PreExisting => continue,
            };
            if !src_bin.is_file() {
                continue;
            }
            let dest = install_dir.join(exe_name);
            if dest.exists() || dest.symlink_metadata().is_ok() {
                if !overwrite {
                    return Err(format!(
                        "{} already exists (pass --overwrite-policy=always to overwrite)",
                        dest.display()
                    ));
                }
                let _ = std::fs::remove_file(&dest);
            }
            if method == "copy" {
                std::fs::copy(&src_bin, &dest)
                    .map_err(|e| format!("copy {} -> {}: {e}", src_bin.display(), dest.display()))?;
            } else {
                std::os::unix::fs::symlink(&src_bin, &dest)
                    .map_err(|e| format!("symlink {} -> {}: {e}", dest.display(), src_bin.display()))?;
            }
            if cli.verbose > 0 {
                eprintln!("Installed {exe_name} -> {}", dest.display());
            }
        }
    }

    Ok(0)
}

/// cabal-style plan summary ("In order, the following would be built:"), on stderr.
///
/// Store units already in the store are skipped. Local units are always listed: whether one is
/// up to date is only known once the build runs.
fn print_plan_summary(plan: &crate::solver::plan::InstallPlan, store: &Store, opt_level: u8, dry_run: bool) {
    eprintln!(
        "Build profile: -w hsc-{}, -O{opt_level}",
        plan.compiler.hsc_version
    );
    let mut lines = Vec::new();
    for uid in &plan.order {
        let Some(u) = plan.units.get(uid) else { continue };
        let why = match u.style {
            UnitStyle::PreExisting => continue,
            UnitStyle::Store => {
                let is_lib = matches!(u.comp, CompKey::Lib(_));
                if (is_lib && store.has_lib_unit(&u.unit_id))
                    || (!is_lib && store.has_exe_unit(&u.unit_id))
                {
                    continue;
                }
                "requires download & build"
            }
            UnitStyle::Local => "local package",
        };
        lines.push(format!(" - {}-{} ({}) ({why})", u.pkg_name, u.version, u.comp.cabal_name()));
    }
    if lines.is_empty() {
        eprintln!("Up to date");
        return;
    }
    let verb = if dry_run { "would be" } else { "will be" };
    eprintln!("In order, the following {verb} built:");
    for l in lines {
        eprintln!("{l}");
    }
}

fn install_shims(dir: &Path) -> Result<(), String> {
    let me = std::fs::canonicalize(std::env::current_exe().map_err(|e| e.to_string())?)
        .map_err(|e| e.to_string())?;
    std::fs::create_dir_all(dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    let link = dir.join("cabal");
    let _ = std::fs::remove_file(&link);
    std::os::unix::fs::symlink(&me, &link)
        .map_err(|e| format!("symlink {}: {e}", link.display()))?;
    eprintln!("Installed shim: {} -> {}", link.display(), me.display());
    Ok(())
}

fn cmd_unpack(cli: &CliArgs, dirs: &ChurchDirs) -> Result<(), String> {
    let reuse = cli
        .reuse_cabal_packages
        .or_else(|| dirs.load_global_config().reuse_cabal_packages)
        .unwrap_or(false);
    let offline = cli.offline.unwrap_or(false);
    let idx = HackageIndex::open(dirs, reuse, cli.index_state.as_deref())?;
    let dest = cli
        .destdir
        .clone()
        .unwrap_or_else(|| PathBuf::from("."));
    if cli.targets.is_empty() {
        return Err("church unpack/get requires a package name (e.g. `church get ShellCheck-0.11.0`)".into());
    }
    for spec in &cli.targets {
        let (pkg, ver_opt) = split_pkg_ver(spec, &idx);
        let ver = match ver_opt {
            Some(v) => v,
            None => idx
                .latest_preferred_version(&pkg)
                .ok_or_else(|| format!("package `{pkg}` not found in Hackage index"))?,
        };
        let root = unpack_package(dirs, &idx, &pkg, &ver, &dest, reuse, offline)?;
        if cli.verbose > 0 {
            eprintln!("Unpacking to {}", root.display());
        }
    }
    Ok(())
}

fn cmd_info(cli: &CliArgs, dirs: &ChurchDirs) -> Result<(), String> {
    let reuse = cli
        .reuse_cabal_packages
        .or_else(|| dirs.load_global_config().reuse_cabal_packages)
        .unwrap_or(false);
    let idx = HackageIndex::open(dirs, reuse, cli.index_state.as_deref())?;
    if cli.targets.is_empty() {
        return Err("church info requires a package name".into());
    }
    for spec in &cli.targets {
        let (pkg, ver_opt) = split_pkg_ver(spec, &idx);
        let versions = idx.versions_of(&pkg);
        if versions.is_empty() {
            return Err(format!("package `{pkg}` not found in Hackage index"));
        }
        let ver = ver_opt.unwrap_or_else(|| {
            idx.latest_preferred_version(&pkg)
                .unwrap_or_else(|| versions.last().unwrap().version.clone())
        });
        let text = idx.read_cabal_string(&pkg, &ver)?;
        let gpd = parse_cabal(&text)?;
        println!("* {} (library{})", gpd.name, if gpd.executables.is_empty() { "" } else { " + executable" });
        println!("    Synopsis:      {}", gpd.synopsis);
        println!("    Version:       {} (latest: {})", gpd.version, versions.last().unwrap().version);
        println!("    Build-type:    {:?}", gpd.build_type);
        println!("    License:       {}", gpd.license);
        println!("    Homepage:      {}", gpd.homepage);
        println!("    Versions ({}): {}", versions.len(), versions.iter().rev().take(8).map(|v| v.version.to_string()).collect::<Vec<_>>().join(", "));
        if !gpd.flags.is_empty() {
            let fs: Vec<String> = gpd
                .flags
                .iter()
                .map(|f| format!("{}{} ({})", if f.default { "+" } else { "-" }, f.name, if f.manual { "manual" } else { "auto" }))
                .collect();
            println!("    Flags:         {}", fs.join(", "));
        }
        if let Some(ref lib) = gpd.library {
            let env = crate::syntax::cabal::EvalEnv::default();
            let ev = lib.evaluate(&env, &gpd.default_flags());
            let deps: Vec<String> = ev
                .build_info
                .build_depends
                .iter()
                .map(|d| format!("{} {}", d.package, d.range))
                .collect();
            println!("    Dependencies:  {}", deps.join(", "));
        }
    }
    Ok(())
}

fn cmd_check() -> Result<i32, String> {
    let cwd = std::env::current_dir().map_err(|e| e.to_string())?;
    let cabals: Vec<PathBuf> = std::fs::read_dir(&cwd)
        .map_err(|e| e.to_string())?
        .flatten()
        .map(|e| e.path())
        .filter(|p| p.extension().is_some_and(|x| x == "cabal"))
        .collect();
    if cabals.is_empty() {
        return Err("No .cabal file found in current directory.".into());
    }
    let mut warnings = 0usize;
    for path in cabals {
        let text = std::fs::read_to_string(&path).map_err(|e| e.to_string())?;
        let gpd = parse_cabal(&text).map_err(|e| format!("{}: {e}", path.display()))?;
        if gpd.cabal_version.is_empty() {
            eprintln!("Warning: {}: missing `cabal-version` field", path.display());
            warnings += 1;
        }
        if gpd.license.is_empty() {
            eprintln!("Warning: {}: missing `license` field", path.display());
            warnings += 1;
        }
        if gpd.synopsis.is_empty() {
            eprintln!("Warning: {}: missing `synopsis` field", path.display());
            warnings += 1;
        }
        if gpd.library.is_none() && gpd.executables.is_empty() && gpd.test_suites.is_empty() {
            eprintln!("Warning: {}: package defines no components", path.display());
            warnings += 1;
        }
        if warnings == 0 {
            println!("No errors or warnings could be found in {}.", path.display());
        }
    }
    Ok(0)
}

fn cmd_init(cli: &CliArgs) -> Result<(), String> {
    let cwd = std::env::current_dir().map_err(|e| e.to_string())?;
    let pkg_name = cli
        .targets
        .first()
        .cloned()
        .or_else(|| {
            cwd.file_name()
                .map(|s| s.to_string_lossy().into_owned())
        })
        .unwrap_or_else(|| "my-project".into());
    let cabal_path = cwd.join(format!("{pkg_name}.cabal"));
    if cabal_path.exists() {
        return Err(format!("{} already exists", cabal_path.display()));
    }
    let cabal_body = format!(
        r#"cabal-version:      3.0
name:               {pkg_name}
version:            0.1.0.0
license:            BSD-3-Clause
synopsis:           A Haskell project built with CHURCH
build-type:         Simple

executable {pkg_name}
    main-is:          Main.hs
    hs-source-dirs:   app
    build-depends:    base >= 4.14 && < 5
    default-language: Haskell2010
"#
    );
    std::fs::write(&cabal_path, cabal_body)
        .map_err(|e| format!("{}: {e}", cabal_path.display()))?;
    let app_dir = cwd.join("app");
    std::fs::create_dir_all(&app_dir).map_err(|e| format!("{}: {e}", app_dir.display()))?;
    let main_hs = app_dir.join("Main.hs");
    if !main_hs.exists() {
        std::fs::write(
            &main_hs,
            "module Main where\n\nmain :: IO ()\nmain = putStrLn \"Hello from CHURCH!\"\n",
        )
        .map_err(|e| format!("{}: {e}", main_hs.display()))?;
    }
    eprintln!("Created {} and {}", cabal_path.display(), main_hs.display());
    Ok(())
}

/// Splits `ShellCheck-0.11.0` -> `("ShellCheck", Some(0.11.0))` or `ShellCheck` -> `("ShellCheck", None)`.
fn split_pkg_ver(spec: &str, idx: &HackageIndex) -> (String, Option<Version>) {
    if idx.package(spec).is_some() {
        return (spec.to_string(), None);
    }
    if let Some((lhs, rhs)) = spec.rsplit_once('-') {
        if let Ok(v) = Version::parse(rhs) {
            return (lhs.to_string(), Some(v));
        }
    }
    (spec.to_string(), None)
}

/// Finds project root (walking upward for `cabal.project` unless `--project-file` is given),
/// and merges defaults -> `~/.hsc/cabal/config` -> `cabal.project` -> `.freeze` -> `.local` -> CLI.
fn load_merged_project(
    cwd: &Path,
    dirs: &ChurchDirs,
    cli: &CliArgs,
) -> Result<(PathBuf, ProjectConfig), String> {
    let mut cfg = dirs.load_global_config();

    let project_file = if let Some(ref pf) = cli.project_file {
        if pf.is_file() {
            Some(pf.clone())
        } else {
            return Err(format!("project file `{}` does not exist", pf.display()));
        }
    } else {
        find_upwards(cwd, "cabal.project")
    };

    let project_root = if let Some(ref pf) = project_file {
        let p = parse_project_file(pf)?;
        cfg.merge_from(&p);
        let root = pf.parent().unwrap_or(cwd).to_path_buf();
        let freeze = root.join(format!(
            "{}.freeze",
            pf.file_name().unwrap().to_string_lossy()
        ));
        if freeze.is_file() {
            cfg.merge_from(&parse_project_file(&freeze)?);
        }
        let local = root.join(format!(
            "{}.local",
            pf.file_name().unwrap().to_string_lossy()
        ));
        if local.is_file() {
            cfg.merge_from(&parse_project_file(&local)?);
        }
        root
    } else {
        let root = find_upwards_cabal_dir(cwd).unwrap_or_else(|| cwd.to_path_buf());
        // Also check standalone cabal.project.freeze / cabal.project.local in package root
        if root.join("cabal.project.freeze").is_file() {
            cfg.merge_from(&parse_project_file(&root.join("cabal.project.freeze"))?);
        }
        if root.join("cabal.project.local").is_file() {
            cfg.merge_from(&parse_project_file(&root.join("cabal.project.local"))?);
        }
        root
    };

    // Merge CLI overrides
    cfg.constraints.extend(cli.constraints.iter().cloned());
    cfg.allow_newer.extend(cli.allow_newer.iter().cloned());
    cfg.allow_older.extend(cli.allow_older.iter().cloned());
    cfg.extra_package_dbs.extend(cli.package_dbs.iter().cloned());
    if let Some(ref idx_st) = cli.index_state {
        cfg.index_state = Some(idx_st.clone());
    }

    // Apply CLI constraints for flags too
    for c in &cli.constraints {
        if let ConstraintKind::Flags(ref fs) = c.kind {
            let st = cfg.package_settings.entry(c.package.clone()).or_default();
            for (k, v) in fs {
                st.flags.insert(k.clone(), *v);
            }
        }
    }

    Ok((project_root, cfg))
}

/// Chooses the explicit compiler path to probe.
/// An explicit CLI `-w` / `--with-compiler` is always honored, whereas a generic
/// `with-compiler: ghc` or `with-compiler: ghc-*` in `cabal.project` is ignored so
/// CHURCH auto-discovers `hsc` in GHC-free environments.
pub fn effective_project_compiler<'a>(
    cli: Option<&'a Path>,
    project: Option<&'a Path>,
) -> Option<&'a Path> {
    if cli.is_some() {
        return cli;
    }
    let p = project?;
    if let Some(fname) = p.file_name().and_then(|s| s.to_str()) {
        if fname == "ghc" || fname.starts_with("ghc-") {
            return None;
        }
    }
    Some(p)
}

fn dir_has_cabal_file(d: &Path) -> bool {
    std::fs::read_dir(d).ok().is_some_and(|mut rd| {
        rd.any(|e| {
            e.ok()
                .is_some_and(|e| e.path().is_file() && e.path().extension().is_some_and(|x| x == "cabal"))
        })
    })
}

fn find_upwards_cabal_dir(start: &Path) -> Option<PathBuf> {
    let mut cur = Some(start);
    while let Some(d) = cur {
        if dir_has_cabal_file(d) {
            return Some(d.to_path_buf());
        }
        cur = d.parent();
    }
    None
}

fn find_upwards(start: &Path, filename: &str) -> Option<PathBuf> {
    let start_has_cabal = dir_has_cabal_file(start);
    let start_canon = std::fs::canonicalize(start).unwrap_or_else(|_| start.to_path_buf());
    let mut cur = Some(start);
    while let Some(d) = cur {
        let cand = d.join(filename);
        if cand.is_file() {
            if d == start || !start_has_cabal {
                return Some(cand);
            }
            // If CWD itself has a `.cabal` file, only attach to an ancestor `cabal.project`
            // if that project actually includes a package in `start`.
            if let Ok(proj) = parse_project_file(&cand) {
                let mut found = Vec::new();
                let pats: Vec<String> = if proj.packages.is_empty() {
                    vec![".".into()]
                } else {
                    proj.packages.clone()
                };
                for pat in &pats {
                    let _ = collect_cabal_files_from_spec(d, pat, &mut found, true);
                }
                for pat in &proj.optional_packages {
                    let _ = collect_cabal_files_from_spec(d, pat, &mut found, true);
                }
                if found
                    .iter()
                    .any(|cf| cf.parent().is_some_and(|p| p == start_canon))
                {
                    return Some(cand);
                }
            }
            return None;
        }
        cur = d.parent();
    }
    None
}

fn resolve_dist_dir(project_root: &Path, project: &ProjectConfig, cli: &CliArgs) -> PathBuf {
    let raw = cli
        .builddir
        .clone()
        .or_else(|| project.builddir.clone())
        .unwrap_or_else(|| PathBuf::from("dist-newstyle"));
    if raw.is_absolute() {
        raw
    } else {
        project_root.join(raw)
    }
}

fn discover_local_packages(
    project_root: &Path,
    project: &ProjectConfig,
    dirs: &ChurchDirs,
    dist_dir: &Path,
) -> Result<(Vec<LocalPackage>, BTreeSet<String>), String> {
    let mut workspace_files: Vec<PathBuf> = Vec::new();
    let patterns: Vec<String> = if project.packages.is_empty() {
        vec![".".into()]
    } else {
        project.packages.clone()
    };

    for pat in &patterns {
        collect_cabal_files_from_spec(project_root, pat, &mut workspace_files, false)?;
    }
    for pat in &project.optional_packages {
        let _ = collect_cabal_files_from_spec(project_root, pat, &mut workspace_files, true);
    }
    let workspace_file_set: BTreeSet<PathBuf> = workspace_files.iter().cloned().collect();

    let mut cabal_files = workspace_files;

    // Fetch `source-repository-package` git dependencies
    let git_root = dist_dir.join("src");
    for srp in &project.source_repo_packages {
        let pkg_dirs = fetch_git_package(dirs, srp, &git_root)?;
        for pd in pkg_dirs {
            let _ = collect_cabal_files_from_spec(&pd, ".", &mut cabal_files, false);
        }
    }

    cabal_files.sort();
    cabal_files.dedup();

    let mut out = Vec::new();
    let mut workspace_pkgs = BTreeSet::new();
    for cf in cabal_files {
        let bytes = std::fs::read(&cf).map_err(|e| format!("{}: {e}", cf.display()))?;
        let text = String::from_utf8_lossy(&bytes);
        let gpd = parse_cabal(&text).map_err(|e| format!("{}: {e}", cf.display()))?;
        let dir = cf.parent().unwrap_or(project_root).to_path_buf();
        if workspace_file_set.contains(&cf) {
            workspace_pkgs.insert(gpd.name.clone());
        }
        out.push(LocalPackage {
            dir,
            cabal_file: cf,
            gpd,
            cabal_hash: sha256_bytes(&bytes),
        });
    }
    Ok((out, workspace_pkgs))
}

fn collect_cabal_files_from_spec(
    base: &Path,
    spec: &str,
    out: &mut Vec<PathBuf>,
    optional: bool,
) -> Result<(), String> {
    let full = if Path::new(spec).is_absolute() {
        PathBuf::from(spec)
    } else {
        base.join(spec)
    };
    if full.is_file() && full.extension().is_some_and(|x| x == "cabal") {
        out.push(std::fs::canonicalize(&full).unwrap_or(full));
        return Ok(());
    }
    if full.is_dir() {
        if let Ok(rd) = std::fs::read_dir(&full) {
            for e in rd.flatten() {
                let p = e.path();
                if p.is_file() && p.extension().is_some_and(|x| x == "cabal") {
                    out.push(std::fs::canonicalize(&p).unwrap_or(p));
                }
            }
        }
        return Ok(());
    }
    // Try glob pattern
    let pat_str = full.to_string_lossy();
    let mut matched = false;
    if let Ok(entries) = glob::glob(&pat_str) {
        for p in entries.flatten() {
            if p.is_file() && p.extension().is_some_and(|x| x == "cabal") {
                out.push(std::fs::canonicalize(&p).unwrap_or(p));
                matched = true;
            } else if p.is_dir() {
                if let Ok(rd) = std::fs::read_dir(&p) {
                    for e in rd.flatten() {
                        let cp = e.path();
                        if cp.is_file() && cp.extension().is_some_and(|x| x == "cabal") {
                            out.push(std::fs::canonicalize(&cp).unwrap_or(cp));
                            matched = true;
                        }
                    }
                }
            }
        }
    }
    if !matched && !optional {
        // Ignore gracefully if CWD has no .cabal (e.g. `church install ShellCheck`)
    }
    Ok(())
}

/// The project-enabled test suites / benchmarks that a GHC-API solve failure points at: root
/// components in the failing derivation that are droppable stanzas and not skipped yet.
pub fn ghc_api_stanzas_to_skip(
    failure: &SolveFailure,
    drop_tests: bool,
    drop_benches: bool,
    already: &[(String, CompKey)],
) -> Vec<(String, CompKey)> {
    let Some(g) = &failure.ghc_api else {
        return Vec::new();
    };
    g.root_components
        .iter()
        .filter(|(_, c)| match c {
            CompKey::Test(_) => drop_tests,
            CompKey::Bench(_) => drop_benches,
            _ => false,
        })
        .filter(|t| !already.contains(t))
        .cloned()
        .collect()
}

/// Which optional stanzas a failed solve may drop: only those switched on by `tests: True` /
/// `benchmarks: True` in cabal.project, never ones the user asked for on the command line
/// (`--enable-tests`, `church test`, `church bench`).
pub fn project_stanzas_to_drop(
    cli: &CliArgs,
    project: &ProjectConfig,
    include_tests: bool,
    include_benches: bool,
) -> (bool, bool) {
    // A selector naming a component or `tests` / `benches` is an explicit request: keep it.
    let implicit = cli.targets.iter().all(|t| {
        let t = t.trim();
        !t.contains(':') && !matches!(t, "test" | "tests" | "bench" | "benches" | "benchmarks")
    });
    let tests = implicit
        && include_tests
        && cli.command != CommandKind::Test
        && cli.enable_tests.is_none()
        && project.tests == Some(true);
    let benches = implicit
        && include_benches
        && cli.command != CommandKind::Bench
        && cli.enable_benchmarks.is_none()
        && project.benchmarks == Some(true);
    (tests, benches)
}

/// Resolves Cabal target selectors (`all`, `pkg`, `lib`, `exe:name`, `test:name`, `pkg:lib:sub`,
/// `pkg:exes`, etc.) against the discovered local packages.
pub fn resolve_targets(
    locals: &[LocalPackage],
    selectors: &[String],
    cmd: &CommandKind,
    include_tests: bool,
    include_benches: bool,
    env: &crate::syntax::cabal::EvalEnv,
    project: &ProjectConfig,
) -> Result<Vec<(String, CompKey)>, String> {
    resolve_targets_with_env(
        locals,
        None,
        selectors,
        cmd,
        include_tests,
        include_benches,
        Some(env),
        Some(project),
    )
}

/// Like [`resolve_targets`], but also restricts wildcard selectors (`all`, `libs`, `exes`,
/// `tests`, `benches`) to workspace members (excluding `source-repository-package` overrides)
/// and skips components that evaluate to `buildable: False` under the active flags and
/// compiler environment.
#[allow(clippy::too_many_arguments)]
pub fn resolve_targets_with_env(
    locals: &[LocalPackage],
    workspace_pkgs: Option<&BTreeSet<String>>,
    selectors: &[String],
    cmd: &CommandKind,
    include_tests: bool,
    include_benches: bool,
    eval_env: Option<&crate::syntax::cabal::EvalEnv>,
    project: Option<&ProjectConfig>,
) -> Result<Vec<(String, CompKey)>, String> {
    let mut out: BTreeSet<(String, CompKey)> = BTreeSet::new();

    let is_workspace = |lp: &LocalPackage| -> bool {
        match workspace_pkgs {
            Some(ws) if !ws.is_empty() => ws.contains(&lp.gpd.name),
            _ => true,
        }
    };

    let effective_selectors: Vec<String> = if selectors.is_empty() {
        match cmd {
            CommandKind::Test => vec!["tests".into()],
            CommandKind::Bench => vec!["benches".into()],
            CommandKind::Run | CommandKind::ListBin => vec!["exes".into()],
            _ => vec!["all".into()],
        }
    } else {
        selectors.to_vec()
    };

    for sel in &effective_selectors {
        let sel = sel.trim();
        let before = out.len();

        // 1. Global wildcards (restricted to workspace members, skipping non-buildable components)
        match sel {
            "all" | "." => {
                for lp in locals.iter().filter(|l| is_workspace(l)) {
                    add_pkg_components(
                        lp,
                        true,
                        true,
                        include_tests,
                        include_benches,
                        eval_env,
                        project,
                        &mut out,
                    );
                }
                continue;
            }
            "lib" | "libs" => {
                for lp in locals.iter().filter(|l| is_workspace(l)) {
                    add_pkg_components(
                        lp,
                        true,
                        false,
                        false,
                        false,
                        eval_env,
                        project,
                        &mut out,
                    );
                }
                continue;
            }
            "exe" | "exes" => {
                for lp in locals.iter().filter(|l| is_workspace(l)) {
                    add_pkg_components(
                        lp,
                        false,
                        true,
                        false,
                        false,
                        eval_env,
                        project,
                        &mut out,
                    );
                }
                continue;
            }
            "test" | "tests" => {
                for lp in locals.iter().filter(|l| is_workspace(l)) {
                    add_pkg_components(
                        lp,
                        false,
                        false,
                        true,
                        false,
                        eval_env,
                        project,
                        &mut out,
                    );
                }
                continue;
            }
            "bench" | "benches" => {
                for lp in locals.iter().filter(|l| is_workspace(l)) {
                    add_pkg_components(
                        lp,
                        false,
                        false,
                        false,
                        true,
                        eval_env,
                        project,
                        &mut out,
                    );
                }
                continue;
            }
            _ => {}
        }

        // 2. Colon-qualified selectors: `kind:name`, `pkg:kind`, `pkg:kind:name`
        let parts: Vec<&str> = sel.split(':').collect();
        match parts.as_slice() {
            [kind, name] if matches!(*kind, "lib" | "exe" | "test" | "bench") => {
                for lp in locals {
                    match_kind_name(lp, kind, name, &mut out);
                }
            }
            [pkg, kind] => {
                for lp in locals.iter().filter(|l| l.gpd.name == *pkg) {
                    match *kind {
                        "all" => add_pkg_components(
                            lp,
                            true,
                            true,
                            include_tests,
                            include_benches,
                            eval_env,
                            project,
                            &mut out,
                        ),
                        "lib" => {
                            if let Some(ref lib_tree) = lp.gpd.library {
                                if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, lib_tree, env, project, true)) {
                                    out.insert((lp.gpd.name.clone(), CompKey::Lib(None)));
                                }
                            }
                        }
                        "libs" => add_pkg_components(
                            lp,
                            true,
                            false,
                            false,
                            false,
                            eval_env,
                            project,
                            &mut out,
                        ),
                        "exes" => add_pkg_components(
                            lp,
                            false,
                            true,
                            false,
                            false,
                            eval_env,
                            project,
                            &mut out,
                        ),
                        "tests" => add_pkg_components(
                            lp,
                            false,
                            false,
                            true,
                            false,
                            eval_env,
                            project,
                            &mut out,
                        ),
                        "benches" => add_pkg_components(
                            lp,
                            false,
                            false,
                            false,
                            true,
                            eval_env,
                            project,
                            &mut out,
                        ),
                        other => {
                            // Could be `<pkg>:<component_name>`
                            match_bare_component(lp, other, &mut out);
                        }
                    }
                }
            }
            [pkg, kind, name] => {
                for lp in locals.iter().filter(|l| l.gpd.name == *pkg) {
                    match_kind_name(lp, kind, name, &mut out);
                }
            }
            _ => {
                // 3. Bare package name, component name, or path
                let mut matched_pkg = false;
                for lp in locals {
                    if lp.gpd.name == sel {
                        add_pkg_components(
                            lp,
                            true,
                            true,
                            include_tests,
                            include_benches,
                            eval_env,
                            project,
                            &mut out,
                        );
                        matched_pkg = true;
                    }
                }
                if !matched_pkg {
                    for lp in locals {
                        match_bare_component(lp, sel, &mut out);
                    }
                }
                // Path-based selector (`./subdir` or `./subdir/foo.cabal`)
                if out.len() == before {
                    if let Ok(canon) = std::fs::canonicalize(sel) {
                        for lp in locals {
                            let ld =
                                std::fs::canonicalize(&lp.dir).unwrap_or_else(|_| lp.dir.clone());
                            if canon == ld || canon == lp.cabal_file {
                                add_pkg_components(
                                    lp,
                                    true,
                                    true,
                                    include_tests,
                                    include_benches,
                                    eval_env,
                                    project,
                                    &mut out,
                                );
                            }
                        }
                    }
                }
            }
        }
    }

    Ok(out.into_iter().collect())
}

fn tree_can_be_buildable<T: crate::syntax::cabal::Mergeable>(
    tree: &crate::syntax::cabal::CondTree<T>,
) -> bool {
    if !tree.data.build_info().is_buildable() {
        return false;
    }
    for br in &tree.branches {
        let true_ok = tree_can_be_buildable(&br.if_true);
        let false_ok = match &br.if_false {
            Some(f) => tree_can_be_buildable(f),
            None => true,
        };
        if !true_ok && !false_ok {
            return false;
        }
    }
    true
}

fn project_flags_for(
    gpd: &crate::syntax::cabal::GenericPackageDescription,
    project: Option<&ProjectConfig>,
) -> BTreeMap<String, bool> {
    let mut out = BTreeMap::new();
    let Some(proj) = project else {
        return out;
    };
    for c in &proj.constraints {
        if c.package == "any" {
            if let ConstraintKind::Flags(ref fs) = c.kind {
                for (k, v) in fs {
                    if gpd.flags.iter().any(|f| f.name.eq_ignore_ascii_case(k)) {
                        out.insert(k.to_ascii_lowercase(), *v);
                    }
                }
            }
        }
    }
    for (name, val) in proj.flag_constraints_for(&gpd.name) {
        out.insert(name, val);
    }
    out
}

fn is_component_buildable<T: crate::syntax::cabal::Mergeable>(
    gpd: &crate::syntax::cabal::GenericPackageDescription,
    tree: &crate::syntax::cabal::CondTree<T>,
    env: &crate::syntax::cabal::EvalEnv,
    project: Option<&ProjectConfig>,
    is_main_lib: bool,
) -> bool {
    let mut fixed = BTreeMap::new();
    for f in &gpd.flags {
        if f.manual {
            fixed.insert(f.name.clone(), f.default);
        }
    }
    let proj_flags = project_flags_for(gpd, project);
    for (name, val) in &proj_flags {
        fixed.insert(name.clone(), *val);
    }
    let simplified = tree.simplify(env, &fixed);
    if !tree_can_be_buildable(&simplified) {
        return false;
    }
    if !is_main_lib {
        let mut defaults = BTreeMap::new();
        for f in &gpd.flags {
            defaults.insert(f.name.clone(), f.default);
        }
        for (name, val) in &proj_flags {
            defaults.insert(name.clone(), *val);
        }
        if !tree.evaluate(env, &defaults).build_info().is_buildable() {
            return false;
        }
    }
    true
}

#[allow(clippy::too_many_arguments)]
fn add_pkg_components(
    lp: &LocalPackage,
    libs: bool,
    exes: bool,
    tests: bool,
    benches: bool,
    eval_env: Option<&crate::syntax::cabal::EvalEnv>,
    project: Option<&ProjectConfig>,
    out: &mut BTreeSet<(String, CompKey)>,
) {
    let p = &lp.gpd.name;
    if libs {
        if let Some(ref lib_tree) = lp.gpd.library {
            if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, lib_tree, env, project, true)) {
                out.insert((p.clone(), CompKey::Lib(None)));
            }
        }
        for (sub, sub_tree) in &lp.gpd.sub_libraries {
            if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, sub_tree, env, project, false)) {
                out.insert((p.clone(), CompKey::Lib(Some(sub.clone()))));
            }
        }
    }
    if exes {
        for (e, exe_tree) in &lp.gpd.executables {
            if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, exe_tree, env, project, false)) {
                out.insert((p.clone(), CompKey::Exe(e.clone())));
            }
        }
    }
    if tests {
        for (t, test_tree) in &lp.gpd.test_suites {
            if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, test_tree, env, project, false)) {
                out.insert((p.clone(), CompKey::Test(t.clone())));
            }
        }
    }
    if benches {
        for (b, bench_tree) in &lp.gpd.benchmarks {
            if eval_env.is_none_or(|env| is_component_buildable(&lp.gpd, bench_tree, env, project, false)) {
                out.insert((p.clone(), CompKey::Bench(b.clone())));
            }
        }
    }
}

fn match_kind_name(
    lp: &LocalPackage,
    kind: &str,
    name: &str,
    out: &mut BTreeSet<(String, CompKey)>,
) {
    let p = &lp.gpd.name;
    match kind {
        "lib" => {
            if name == p && lp.gpd.library.is_some() {
                out.insert((p.clone(), CompKey::Lib(None)));
            } else if lp.gpd.sub_library(name).is_some() {
                out.insert((p.clone(), CompKey::Lib(Some(name.to_string()))));
            }
        }
        "exe" => {
            if lp.gpd.executable(name).is_some() {
                out.insert((p.clone(), CompKey::Exe(name.to_string())));
            }
        }
        "test" => {
            if lp.gpd.test_suite(name).is_some() {
                out.insert((p.clone(), CompKey::Test(name.to_string())));
            }
        }
        "bench" => {
            if lp.gpd.benchmark(name).is_some() {
                out.insert((p.clone(), CompKey::Bench(name.to_string())));
            }
        }
        _ => {}
    }
}

fn match_bare_component(lp: &LocalPackage, name: &str, out: &mut BTreeSet<(String, CompKey)>) {
    let p = &lp.gpd.name;
    if lp.gpd.executable(name).is_some() {
        out.insert((p.clone(), CompKey::Exe(name.to_string())));
    }
    if lp.gpd.test_suite(name).is_some() {
        out.insert((p.clone(), CompKey::Test(name.to_string())));
    }
    if lp.gpd.benchmark(name).is_some() {
        out.insert((p.clone(), CompKey::Bench(name.to_string())));
    }
    if lp.gpd.sub_library(name).is_some() {
        out.insert((p.clone(), CompKey::Lib(Some(name.to_string()))));
    }
}
