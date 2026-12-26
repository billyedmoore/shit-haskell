//! Native Rust `Simple` build driver (zero `Setup.hs` compilation for >95% of Hackage).

use crate::build::cbits::{
    compile_native_sources, copy_data_files, copy_install_includes, create_static_archive,
};
use crate::build::codegen::{generate_autogen_files, write_detailed_test_main};
use crate::build::fingerprint::ComponentFingerprint;
use crate::build::hsc_driver::{build_info_to_hsc_args, run_hsc};
use crate::build::preproc::{resolve_pkgconfig, run_preprocessors};
use crate::config::CompilerInfo;
use crate::pkgdb::{quote_conf_item, InstalledPackage, PackageDb, PackageStack};
use crate::solver::plan::{InstallPlan, PlanUnit, UnitStyle};
use crate::solver::provider::CompKey;
use crate::store::Store;
use crate::syntax::buildinfo::HookedBuildInfo;
use crate::syntax::cabal::{BuildInfo, GenericPackageDescription, ModuleReexport};
use crate::syntax::project::ProjectConfig;
use crate::syntax::version::Version;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

pub struct BuildContext<'a> {
    pub plan: &'a InstallPlan,
    pub project: &'a ProjectConfig,
    pub compiler: &'a CompilerInfo,
    pub store: &'a Store,
    pub dist_dir: &'a Path,
    pub local_pkg_db: &'a Path,
    pub backend: &'a str,
    pub opt_level: u8,
    pub extra_ghc_opts: &'a [String],
    pub verbose: u8,
}

/// Builds a `Simple` (or post-Configure merged) component unit.
/// Returns `Ok(true)` if actually built, `Ok(false)` if skipped (up-to-date cache hit).
pub fn build_simple_unit(
    ctx: &BuildContext<'_>,
    unit: &PlanUnit,
    pkg_dir: &Path,
    hooked_bi: Option<&HookedBuildInfo>,
) -> Result<bool, String> {
    let gpd = unit
        .gpd
        .as_ref()
        .ok_or_else(|| format!("missing .cabal description for {}", unit.unit_id))?;

    let env = &ctx.compiler.eval_env;
    let flags = &unit.flags;
    let pkg_settings = ctx.project.settings_for(&unit.pkg_name);

    // Evaluate component stanza
    let (mut bi, exposed_modules, reexports, main_is, detailed_test_module, visibility) =
        evaluate_component(gpd, &unit.comp, env, flags)?;

    // Merge any Configure-generated `.buildinfo`
    if let Some(hbi) = hooked_bi {
        match &unit.comp {
            CompKey::Lib(None) => {
                if let Some(ref lib_bi) = hbi.default_lib {
                    bi.merge_from(lib_bi);
                }
            }
            _ => {
                let key = match &unit.comp {
                    CompKey::Lib(Some(s)) => format!("library:{s}"),
                    CompKey::Exe(e) => format!("executable:{e}"),
                    CompKey::Test(t) => format!("test-suite:{t}"),
                    CompKey::Bench(b) => format!("benchmark:{b}"),
                    CompKey::Lib(None) => unreachable!(),
                };
                if let Some(cbi) = hbi.components.get(&key) {
                    bi.merge_from(cbi);
                } else if let Some(ref lib_bi) = hbi.default_lib {
                    bi.merge_from(lib_bi);
                }
            }
        }
    }

    if !bi.is_buildable() {
        return Err(format!(
            "component {}:{} is marked buildable: False",
            unit.pkg_name,
            unit.comp.cabal_name()
        ));
    }

    // Resolve pkgconfig-depends
    let pkcfg = resolve_pkgconfig(&bi.pkgconfig_depends)?;
    bi.include_dirs.extend(pkcfg.include_dirs);
    bi.cc_options.extend(pkcfg.cc_options);
    bi.cxx_options.extend(pkcfg.cxx_options);
    bi.cpp_options.extend(pkcfg.cpp_options);
    bi.extra_lib_dirs.extend(pkcfg.extra_lib_dirs);
    bi.extra_libraries.extend(pkcfg.extra_libraries);
    bi.ld_options.extend(pkcfg.ld_options);

    // Build effective opt_level & extra ghc options
    let eff_opt = pkg_settings.optimization.unwrap_or(ctx.opt_level);
    let mut eff_ghc_opts = ctx.extra_ghc_opts.to_vec();
    eff_ghc_opts.extend(pkg_settings.ghc_options.iter().cloned());

    // Resolve package DB stack (global + extra + store + local)
    let mut db_paths = vec![ctx.compiler.global_db.clone()];
    db_paths.extend(ctx.project.extra_package_dbs.iter().cloned());
    if ctx.store.package_db.is_dir() {
        db_paths.push(ctx.store.package_db.clone());
    }
    if ctx.local_pkg_db.is_dir() {
        db_paths.push(ctx.local_pkg_db.to_path_buf());
    }
    let stack = PackageStack::load(&db_paths)?;

    // Gather transitive dependency include dirs for C compilation and hsc2hs
    let dep_closure = stack.closure(&unit.depends).unwrap_or_default();
    let mut dep_include_dirs: Vec<PathBuf> = Vec::new();
    for dp in &dep_closure {
        for d in dp.list("include-dirs") {
            let p = PathBuf::from(d);
            if !dep_include_dirs.contains(&p) {
                dep_include_dirs.push(p);
            }
        }
    }

    // Build direct dependency version map for `cabal_macros.h`
    let mut direct_dep_versions: BTreeMap<String, Version> = BTreeMap::new();
    for dep_uid in &unit.depends {
        if let Some(du) = ctx.plan.units.get(dep_uid) {
            direct_dep_versions.insert(du.pkg_name.clone(), du.version.clone());
        } else if let Some(inst) = stack.by_id(dep_uid) {
            if let Some(v) = inst.version() {
                direct_dep_versions.insert(inst.name(), v);
            }
        }
    }

    // Prepend built `build-tool-depends` bin dirs to PATH
    let tool_path_env = build_tool_path(ctx, unit);

    // Determine source directories (default `.`)
    let hs_source_dirs: Vec<PathBuf> = if bi.hs_source_dirs.is_empty() {
        vec![pkg_dir.to_path_buf()]
    } else {
        bi.hs_source_dirs
            .iter()
            .map(|d| {
                let p = Path::new(d);
                if p.is_absolute() {
                    p.to_path_buf()
                } else {
                    pkg_dir.join(p)
                }
            })
            .collect()
    };

    // Determine build directories and check incremental cache/fingerprint
    match unit.style {
        UnitStyle::PreExisting => return Ok(false),
        UnitStyle::Store => {
            let is_lib = matches!(unit.comp, CompKey::Lib(_));
            if is_lib && ctx.store.has_lib_unit(&unit.unit_id) {
                return Ok(false);
            }
            if !is_lib && ctx.store.has_exe_unit(&unit.unit_id) {
                return Ok(false);
            }
            let _lock = ctx.store.lock_unit(&unit.unit_id)?;
            // Re-check after acquiring lock
            if is_lib && ctx.store.has_lib_unit(&unit.unit_id) {
                return Ok(false);
            }
            if !is_lib && ctx.store.has_exe_unit(&unit.unit_id) {
                return Ok(false);
            }

            let staging = ctx.store.staging_dir(&unit.unit_id)?;
            let final_unit_dir = ctx.store.unit_dir(&unit.unit_id);
            let work_dir = staging.join("_work");
            let autogen_dir = work_dir.join("autogen");
            let preproc_dir = work_dir.join("preproc");
            let lib_out = staging.join("lib");
            let inc_out = staging.join("include");
            let share_out = staging.join("share");
            let bin_out = staging.join("bin");

            let build_res = (|| -> Result<(), String> {
                // Use final store path in Paths_<pkg>.hs so installed binary/lib finds its share/!
                let final_share = final_unit_dir.join("share");
                generate_autogen_files(
                    &autogen_dir,
                    gpd,
                    &unit.unit_id,
                    &direct_dep_versions,
                    ctx.compiler,
                    &final_unit_dir,
                    &final_share,
                )?;

                let mut all_mods = collect_all_modules(&exposed_modules, &bi);
                if let Some(ref tm) = detailed_test_module {
                    if !all_mods.contains(tm) {
                        all_mods.push(tm.clone());
                    }
                }
                run_preprocessors(
                    pkg_dir,
                    &hs_source_dirs,
                    &all_mods,
                    main_is.as_deref(),
                    &preproc_dir,
                    &autogen_dir,
                    &bi,
                    &dep_include_dirs,
                    ctx.compiler,
                    &tool_path_env,
                    &pkg_settings.hsc2hs_options,
                )?;

                let c_objs = compile_native_sources(
                    pkg_dir,
                    &work_dir.join("cbits"),
                    &autogen_dir,
                    &bi,
                    &dep_include_dirs,
                    &pkg_settings.extra_include_dirs,
                    &eff_ghc_opts,
                    ctx.compiler,
                    eff_opt,
                )?;

                let _ = copy_data_files(pkg_dir, &gpd.data_dir, &gpd.data_files, &share_out)?;

                if is_lib {
                    std::fs::create_dir_all(&lib_out)
                        .map_err(|e| format!("{}: {e}", lib_out.display()))?;
                    let has_inc = copy_install_includes(
                        pkg_dir,
                        &bi.include_dirs,
                        &bi.install_includes,
                        &inc_out,
                    )?;
                    let hs_objs = compile_library_modules(
                        ctx,
                        unit,
                        pkg_dir,
                        &hs_source_dirs,
                        &preproc_dir,
                        &autogen_dir,
                        &lib_out,
                        &work_dir,
                        &all_mods,
                        &c_objs,
                        &bi,
                        &pkg_settings,
                        eff_opt,
                        &eff_ghc_opts,
                        &tool_path_env,
                    )?;
                    install_library_boot_files(&hs_source_dirs, &preproc_dir, &all_mods, &lib_out)?;
                    let mut all_objs = c_objs;
                    all_objs.extend(hs_objs);
                    let archive_name = format!("HS{}", unit.unit_id);
                    let has_archive = !all_objs.is_empty();
                    if has_archive {
                        create_static_archive(
                            &lib_out.join(format!("lib{archive_name}.a")),
                            &all_objs,
                        )?;
                    }
                    let _ = std::fs::remove_dir_all(&work_dir);
                    let inc_dirs = if has_inc {
                        vec![format!("${{pkgroot}}/{}/include", unit.unit_id)]
                    } else {
                        Vec::new()
                    };
                    let conf = make_package_conf(
                        unit,
                        gpd,
                        &bi,
                        &exposed_modules,
                        &reexports,
                        &visibility,
                        &stack,
                        &format!("${{pkgroot}}/{}/lib", unit.unit_id),
                        &inc_dirs,
                        has_archive.then_some(archive_name),
                    );
                    ctx.store.commit_lib_unit(&unit.unit_id, &staging, &conf)?;
                } else {
                    std::fs::create_dir_all(&bin_out)
                        .map_err(|e| format!("{}: {e}", bin_out.display()))?;
                    let exe_name = unit.comp.name_opt().unwrap_or(&unit.pkg_name);
                    let exe_out = bin_out.join(exe_name);
                    let effective_main: String = if let Some(ref tm) = detailed_test_module {
                        write_detailed_test_main(&autogen_dir, tm)?;
                        "DetailedTestMain.hs".to_string()
                    } else {
                        main_is.clone().unwrap_or_else(|| "Main.hs".to_string())
                    };
                    compile_and_link_exe(
                        ctx,
                        unit,
                        pkg_dir,
                        &hs_source_dirs,
                        &preproc_dir,
                        &autogen_dir,
                        &work_dir,
                        &effective_main,
                        &exe_out,
                        &c_objs,
                        &bi,
                        &pkg_settings,
                        eff_opt,
                        &eff_ghc_opts,
                        &tool_path_env,
                    )?;
                    let _ = std::fs::remove_dir_all(&work_dir);
                    ctx.store.commit_exe_unit(&unit.unit_id, &staging)?;
                }
                Ok(())
            })();

            if build_res.is_err() {
                let _ = std::fs::remove_dir_all(&staging);
            }
            build_res?;
            Ok(true)
        }
        UnitStyle::Local => {
            let bdir = InstallPlan::local_comp_build_dir(
                ctx.dist_dir,
                ctx.compiler,
                &unit.pkg_name,
                &unit.version,
                &unit.comp,
            );
            let build_out = bdir.join("build");
            let autogen_dir = build_out.join("autogen");
            let preproc_dir = build_out.join("preproc");
            let fp_path = bdir.join("church.fingerprint");

            let is_lib = matches!(unit.comp, CompKey::Lib(_));
            let exe_path = unit.bin_path.clone().unwrap_or_else(|| {
                let name = unit.comp.name_opt().unwrap_or(&unit.pkg_name);
                build_out.join(name).join(name)
            });

            // Compute incremental fingerprint (including C/C++/asm sources, headers, and local dep fingerprints)
            let mut fp_dirs = hs_source_dirs.clone();
            for inc in &bi.include_dirs {
                let p = Path::new(inc);
                let abs = if p.is_absolute() { p.to_path_buf() } else { pkg_dir.join(p) };
                if abs.is_dir() && !fp_dirs.contains(&abs) {
                    fp_dirs.push(abs);
                }
            }
            let mut extra_files = Vec::new();
            if let Ok(rd) = std::fs::read_dir(pkg_dir) {
                for e in rd.flatten() {
                    if e.path().extension().is_some_and(|x| x == "cabal") {
                        extra_files.push(e.path());
                    }
                }
            }
            for src in bi
                .c_sources
                .iter()
                .chain(bi.cxx_sources.iter())
                .chain(bi.asm_sources.iter())
            {
                let p = Path::new(src);
                extra_files.push(if p.is_absolute() { p.to_path_buf() } else { pkg_dir.join(p) });
            }
            for dep_uid in unit.depends.iter().chain(unit.tool_depends.iter()) {
                if let Some(du) = ctx.plan.units.get(dep_uid) {
                    if du.style == UnitStyle::Local {
                        let dep_bdir = InstallPlan::local_comp_build_dir(
                            ctx.dist_dir,
                            ctx.compiler,
                            &du.pkg_name,
                            &du.version,
                            &du.comp,
                        );
                        extra_files.push(dep_bdir.join("church.fingerprint"));
                    }
                }
            }
            let fp = ComponentFingerprint::compute(
                &unit.unit_id,
                ctx.compiler,
                ctx.backend,
                eff_opt,
                &unit.flags,
                &unit.depends,
                &eff_ghc_opts,
                &fp_dirs,
                &extra_files,
            );
            let output_exists = if is_lib {
                PackageDb::has_unit(ctx.local_pkg_db, &unit.unit_id) && build_out.is_dir()
            } else {
                exe_path.is_file()
            };
            if output_exists && ComponentFingerprint::load(&fp_path).as_ref() == Some(&fp) {
                return Ok(false);
            }

            std::fs::create_dir_all(&build_out)
                .map_err(|e| format!("{}: {e}", build_out.display()))?;

            let data_dir_abs = if gpd.data_dir.is_empty() {
                pkg_dir.to_path_buf()
            } else {
                pkg_dir.join(&gpd.data_dir)
            };
            generate_autogen_files(
                &autogen_dir,
                gpd,
                &unit.unit_id,
                &direct_dep_versions,
                ctx.compiler,
                &bdir,
                &data_dir_abs,
            )?;

            let mut all_mods = collect_all_modules(&exposed_modules, &bi);
            if let Some(ref tm) = detailed_test_module {
                if !all_mods.contains(tm) {
                    all_mods.push(tm.clone());
                }
            }
            run_preprocessors(
                pkg_dir,
                &hs_source_dirs,
                &all_mods,
                main_is.as_deref(),
                &preproc_dir,
                &autogen_dir,
                &bi,
                &dep_include_dirs,
                ctx.compiler,
                &tool_path_env,
                &pkg_settings.hsc2hs_options,
            )?;

            let c_objs = compile_native_sources(
                pkg_dir,
                &build_out.join("cbits"),
                &autogen_dir,
                &bi,
                &dep_include_dirs,
                &pkg_settings.extra_include_dirs,
                &eff_ghc_opts,
                ctx.compiler,
                eff_opt,
            )?;

            if is_lib {
                let hs_objs = compile_library_modules(
                    ctx,
                    unit,
                    pkg_dir,
                    &hs_source_dirs,
                    &preproc_dir,
                    &autogen_dir,
                    &build_out,
                    &bdir,
                    &all_mods,
                    &c_objs,
                    &bi,
                    &pkg_settings,
                    eff_opt,
                    &eff_ghc_opts,
                    &tool_path_env,
                )?;
                install_library_boot_files(&hs_source_dirs, &preproc_dir, &all_mods, &build_out)?;
                let mut all_objs = c_objs;
                all_objs.extend(hs_objs);
                let archive_name = format!("HS{}", unit.unit_id);
                let has_archive = !all_objs.is_empty();
                if has_archive {
                    create_static_archive(
                        &build_out.join(format!("lib{archive_name}.a")),
                        &all_objs,
                    )?;
                }
                let mut inc_dirs: Vec<String> = Vec::new();
                if !bi.install_includes.is_empty() {
                    let inc_out = bdir.join("include");
                    if copy_install_includes(
                        pkg_dir,
                        &bi.include_dirs,
                        &bi.install_includes,
                        &inc_out,
                    )? {
                        inc_dirs.push(inc_out.display().to_string());
                    }
                }
                if inc_dirs.is_empty() && !bi.include_dirs.is_empty() {
                    for d in &bi.include_dirs {
                        let p = Path::new(d);
                        let abs = if p.is_absolute() { p.to_path_buf() } else { pkg_dir.join(p) };
                        let s = abs.display().to_string();
                        if !inc_dirs.contains(&s) {
                            inc_dirs.push(s);
                        }
                    }
                }
                let conf = make_package_conf(
                    unit,
                    gpd,
                    &bi,
                    &exposed_modules,
                    &reexports,
                    &visibility,
                    &stack,
                    &build_out.display().to_string(),
                    &inc_dirs,
                    has_archive.then_some(archive_name),
                );
                PackageDb::register_atomic(ctx.local_pkg_db, &conf)?;
            } else {
                let effective_main: String = if let Some(ref tm) = detailed_test_module {
                    write_detailed_test_main(&autogen_dir, tm)?;
                    "DetailedTestMain.hs".to_string()
                } else {
                    main_is.clone().unwrap_or_else(|| "Main.hs".to_string())
                };
                compile_and_link_exe(
                    ctx,
                    unit,
                    pkg_dir,
                    &hs_source_dirs,
                    &preproc_dir,
                    &autogen_dir,
                    &bdir,
                    &effective_main,
                    &exe_path,
                    &c_objs,
                    &bi,
                    &pkg_settings,
                    eff_opt,
                    &eff_ghc_opts,
                    &tool_path_env,
                )?;
            }

            fp.save(&fp_path)?;
            Ok(true)
        }
    }
}

#[allow(clippy::type_complexity)]
fn evaluate_component(
    gpd: &GenericPackageDescription,
    comp: &CompKey,
    env: &crate::syntax::cabal::EvalEnv,
    flags: &BTreeMap<String, bool>,
) -> Result<
    (
        BuildInfo,
        Vec<String>,
        Vec<ModuleReexport>,
        Option<String>,
        Option<String>,
        String,
    ),
    String,
> {
    match comp {
        CompKey::Lib(None) => {
            let tree = gpd
                .library
                .as_ref()
                .ok_or_else(|| format!("package {} has no main library", gpd.name))?;
            let lib = tree.evaluate(env, flags);
            Ok((
                lib.build_info,
                lib.exposed_modules,
                lib.reexported_modules,
                None,
                None,
                if lib.visibility.is_empty() {
                    "public".into()
                } else {
                    lib.visibility
                },
            ))
        }
        CompKey::Lib(Some(sub)) => {
            let tree = gpd
                .sub_library(sub)
                .ok_or_else(|| format!("package {} has no sublibrary `{sub}`", gpd.name))?;
            let lib = tree.evaluate(env, flags);
            Ok((
                lib.build_info,
                lib.exposed_modules,
                lib.reexported_modules,
                None,
                None,
                if lib.visibility.is_empty() {
                    "private".into()
                } else {
                    lib.visibility
                },
            ))
        }
        CompKey::Exe(e) => {
            let tree = gpd
                .executable(e)
                .ok_or_else(|| format!("package {} has no executable `{e}`", gpd.name))?;
            let exe = tree.evaluate(env, flags);
            Ok((
                exe.build_info,
                Vec::new(),
                Vec::new(),
                Some(exe.main_is),
                None,
                String::new(),
            ))
        }
        CompKey::Test(t) => {
            let tree = gpd
                .test_suite(t)
                .ok_or_else(|| format!("package {} has no test-suite `{t}`", gpd.name))?;
            let ts = tree.evaluate(env, flags);
            let is_detailed = ts.test_type.eq_ignore_ascii_case("detailed-0.9")
                || (ts.main_is.is_empty() && !ts.test_module.is_empty());
            if is_detailed {
                Ok((
                    ts.build_info,
                    Vec::new(),
                    Vec::new(),
                    None,
                    Some(ts.test_module),
                    String::new(),
                ))
            } else {
                Ok((
                    ts.build_info,
                    Vec::new(),
                    Vec::new(),
                    Some(ts.main_is),
                    None,
                    String::new(),
                ))
            }
        }
        CompKey::Bench(b) => {
            let tree = gpd
                .benchmark(b)
                .ok_or_else(|| format!("package {} has no benchmark `{b}`", gpd.name))?;
            let bm = tree.evaluate(env, flags);
            Ok((
                bm.build_info,
                Vec::new(),
                Vec::new(),
                Some(bm.main_is),
                None,
                String::new(),
            ))
        }
    }
}

fn collect_all_modules(exposed: &[String], bi: &BuildInfo) -> Vec<String> {
    let mut mods = Vec::new();
    for m in exposed
        .iter()
        .chain(bi.other_modules.iter())
        .chain(bi.autogen_modules.iter())
    {
        if !m.is_empty() && !mods.contains(m) {
            mods.push(m.clone());
        }
    }
    mods
}

/// Copies any `.hs-boot` / `.lhs-boot` files belonging to `modules` into the installed library's
/// `import-dirs` (`lib_out`) so downstream `{-# SOURCE #-}` imports always resolve both via
/// embedded `.hi` boot sections and direct `pkg_dirs` fallback (e.g. `ghc-lib-parser`'s
/// `GHC/Parser.hs-boot`, needed by `ormolu`, `fourmolu`, `hlint`, `stylish-haskell`, and `hoogle`).
pub fn install_library_boot_files(
    hs_source_dirs: &[PathBuf],
    preproc_dir: &Path,
    modules: &[String],
    lib_out: &Path,
) -> Result<usize, String> {
    let mut copied = 0usize;
    for m in modules {
        let rel_stem = m.replace('.', "/");
        for ext in ["hs-boot", "lhs-boot"] {
            let rel = format!("{rel_stem}.{ext}");
            let found = std::iter::once(preproc_dir.join(&rel))
                .chain(hs_source_dirs.iter().map(|d| d.join(&rel)))
                .find(|p| p.is_file());
            if let Some(src) = found {
                let dst = lib_out.join(&rel);
                if let Some(p) = dst.parent() {
                    std::fs::create_dir_all(p)
                        .map_err(|e| format!("{}: {e}", p.display()))?;
                }
                std::fs::copy(&src, &dst)
                    .map_err(|e| format!("copy {} -> {}: {e}", src.display(), dst.display()))?;
                copied += 1;
            }
        }
    }
    Ok(copied)
}

fn build_tool_path(ctx: &BuildContext<'_>, unit: &PlanUnit) -> String {
    let mut dirs: Vec<PathBuf> = Vec::new();
    for tid in &unit.tool_depends {
        let store_bin = ctx.store.unit_dir(tid).join("bin");
        if store_bin.is_dir() {
            dirs.push(store_bin);
        } else if let Some(tu) = ctx.plan.units.get(tid) {
            if let Some(ref bp) = tu.bin_path {
                if let Some(parent) = bp.parent() {
                    dirs.push(parent.to_path_buf());
                }
            }
        }
    }
    if let Some(cur) = std::env::var_os("PATH") {
        dirs.extend(std::env::split_paths(&cur));
    }
    std::env::join_paths(dirs)
        .map(|s| s.to_string_lossy().into_owned())
        .unwrap_or_default()
}

/// The `mixins` that rename a dependency's modules, as Cabal passes them to GHC:
/// `-package-id "<unit> (Relude as Prelude, Data.Text)"` (summoner's `relude (Relude as Prelude)`).
/// Hiding renamings are left out: they only make a correct program's imports stricter.
fn mixin_hsc_args(ctx: &BuildContext<'_>, unit: &PlanUnit, bi: &crate::syntax::cabal::BuildInfo) -> Vec<String> {
    let mut args = Vec::new();
    for m in &bi.mixins {
        let Some((pkg, sublib, renames)) = parse_mixin(m) else { continue };
        let uid = unit.depends.iter().find(|uid| match ctx.plan.units.get(*uid) {
            Some(u) => {
                u.pkg_name == pkg
                    && matches!(&u.comp, CompKey::Lib(l) if l.as_deref() == sublib.as_deref())
            }
            None => uid.strip_prefix(&format!("{pkg}-")).is_some_and(|r| r.starts_with(|c: char| c.is_ascii_digit())),
        });
        let Some(uid) = uid else { continue };
        let items: Vec<String> = renames.iter().map(|(from, to)| if from == to { from.clone() } else { format!("{from} as {to}") }).collect();
        args.push("-package-id".into());
        args.push(format!("{uid} ({})", items.join(", ")));
    }
    args
}

/// A `mixins` entry `pkg[:lib] (A as B, C)`: the package, its sublibrary, and the renamings
/// (from, to). None for a default or hiding renaming (or Backpack's `requires`).
pub fn parse_mixin(s: &str) -> Option<(String, Option<String>, Vec<(String, String)>)> {
    let s = s.trim();
    let name_end = s.find(|c: char| c.is_whitespace() || c == '(').unwrap_or(s.len());
    let (name, rest) = s.split_at(name_end);
    let (pkg, sublib) = match name.split_once(':') {
        Some((p, l)) if p != l => (p.to_string(), Some(l.to_string())),
        Some((p, _)) => (p.to_string(), None),
        None => (name.to_string(), None),
    };
    let rest = rest.trim();
    let body = rest.strip_prefix('(')?;
    let body = &body[..body.find(')')?];
    let mut out = Vec::new();
    for item in body.split(',') {
        let words: Vec<&str> = item.split_whitespace().collect();
        match words.as_slice() {
            [] => {}
            [m] => out.push((m.to_string(), m.to_string())),
            [m, "as", n] => out.push((m.to_string(), n.to_string())),
            _ => return None,
        }
    }
    Some((pkg, sublib, out))
}

fn base_hsc_pkg_args(ctx: &BuildContext<'_>, unit: &PlanUnit) -> Vec<String> {
    let mut args = vec![
        "-package-env=-".to_string(),
        "-clear-package-db".to_string(),
        "-global-package-db".to_string(),
    ];
    for db in &ctx.project.extra_package_dbs {
        if db.exists() {
            args.push("-package-db".into());
            args.push(db.display().to_string());
        }
    }
    if ctx.store.package_db.is_dir() {
        args.push("-package-db".into());
        args.push(ctx.store.package_db.display().to_string());
    }
    if ctx.local_pkg_db.is_dir() {
        args.push("-package-db".into());
        args.push(ctx.local_pkg_db.display().to_string());
    }
    args.push("-hide-all-packages".into());
    for dep_uid in &unit.depends {
        args.push("-package-id".into());
        args.push(dep_uid.clone());
    }
    args
}

#[allow(clippy::too_many_arguments)]
fn compile_library_modules(
    ctx: &BuildContext<'_>,
    unit: &PlanUnit,
    pkg_dir: &Path,
    hs_source_dirs: &[PathBuf],
    preproc_dir: &Path,
    autogen_dir: &Path,
    lib_out: &Path,
    work_dir: &Path,
    modules: &[String],
    c_objs: &[PathBuf],
    bi: &BuildInfo,
    pkg_settings: &crate::syntax::project::PackageSettings,
    opt_level: u8,
    extra_ghc_opts: &[String],
    tool_path_env: &str,
) -> Result<Vec<PathBuf>, String> {
    if modules.is_empty() {
        return Ok(Vec::new());
    }
    let mut args = vec![
        "--make".to_string(),
        "-c".to_string(),
        "-this-unit-id".to_string(),
        unit.unit_id.clone(),
        "-odir".to_string(),
        lib_out.display().to_string(),
        "-hidir".to_string(),
        lib_out.display().to_string(),
        "-i".to_string(),
        format!("-i{}", preproc_dir.display()),
        format!("-i{}", autogen_dir.display()),
    ];
    for d in hs_source_dirs {
        args.push(format!("-i{}", d.display()));
    }
    if ctx.compiler.per_module_native {
        if ctx.backend == "native" {
            args.push("--native".into());
        }
        args.push(format!("-O{opt_level}"));
    }
    args.extend(base_hsc_pkg_args(ctx, unit));
    args.extend(mixin_hsc_args(ctx, unit, bi));
    args.extend(build_info_to_hsc_args(
        bi,
        pkg_dir,
        autogen_dir,
        &pkg_settings.extra_include_dirs,
        &pkg_settings.extra_lib_dirs,
        extra_ghc_opts,
    ));
    for obj in c_objs {
        args.push(obj.display().to_string());
    }
    for m in modules {
        args.push(m.clone());
    }

    let rsp = work_dir.join("hsc-lib.rsp");
    let (stdout, stderr) = run_hsc(
        ctx.compiler,
        pkg_dir,
        &rsp,
        &args,
        Some(tool_path_env),
        ctx.verbose,
    )?;
    if ctx.verbose >= 2 {
        if !stdout.is_empty() {
            eprint!("{stdout}");
        }
        if !stderr.is_empty() {
            eprint!("{stderr}");
        }
    }

    // Collect generated `.o` files (empty stubs in whole-program mode, real native `.o`s in per-module mode)
    let mut objs = Vec::new();
    for m in modules {
        let obj = lib_out.join(format!("{}.o", m.replace('.', "/")));
        if obj.is_file() {
            objs.push(obj);
        }
    }
    Ok(objs)
}

#[allow(clippy::too_many_arguments)]
fn compile_and_link_exe(
    ctx: &BuildContext<'_>,
    unit: &PlanUnit,
    pkg_dir: &Path,
    hs_source_dirs: &[PathBuf],
    preproc_dir: &Path,
    autogen_dir: &Path,
    work_dir: &Path,
    main_is: &str,
    exe_out: &Path,
    c_objs: &[PathBuf],
    bi: &BuildInfo,
    pkg_settings: &crate::syntax::project::PackageSettings,
    opt_level: u8,
    extra_ghc_opts: &[String],
    tool_path_env: &str,
) -> Result<(), String> {
    if let Some(p) = exe_out.parent() {
        std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
    }
    let main_path = locate_main_file(pkg_dir, hs_source_dirs, preproc_dir, autogen_dir, main_is)?;
    let obj_dir = work_dir.join("build-tmp");
    std::fs::create_dir_all(&obj_dir).map_err(|e| format!("{}: {e}", obj_dir.display()))?;

    let mut args = vec![
        "--make".to_string(),
        "-o".to_string(),
        exe_out.display().to_string(),
        "-odir".to_string(),
        obj_dir.display().to_string(),
        "-hidir".to_string(),
        obj_dir.display().to_string(),
        format!("-O{opt_level}"),
        "-i".to_string(),
        format!("-i{}", preproc_dir.display()),
        format!("-i{}", autogen_dir.display()),
    ];
    if ctx.backend == "native" {
        args.push("--native".into());
    }
    for d in hs_source_dirs {
        args.push(format!("-i{}", d.display()));
    }
    args.extend(base_hsc_pkg_args(ctx, unit));
    args.extend(mixin_hsc_args(ctx, unit, bi));
    args.extend(build_info_to_hsc_args(
        bi,
        pkg_dir,
        autogen_dir,
        &pkg_settings.extra_include_dirs,
        &pkg_settings.extra_lib_dirs,
        extra_ghc_opts,
    ));
    args.push(main_path.display().to_string());
    for obj in c_objs {
        args.push(obj.display().to_string());
    }

    let rsp = work_dir.join("hsc-exe.rsp");
    let (stdout, stderr) = run_hsc(
        ctx.compiler,
        pkg_dir,
        &rsp,
        &args,
        Some(tool_path_env),
        ctx.verbose,
    )?;
    if ctx.verbose >= 2 {
        if !stdout.is_empty() {
            eprint!("{stdout}");
        }
        if !stderr.is_empty() {
            eprint!("{stderr}");
        }
    }
    Ok(())
}

fn locate_main_file(
    pkg_dir: &Path,
    hs_source_dirs: &[PathBuf],
    preproc_dir: &Path,
    autogen_dir: &Path,
    main_is: &str,
) -> Result<PathBuf, String> {
    let auto = autogen_dir.join(main_is);
    if auto.is_file() {
        return Ok(auto);
    }
    let stem = Path::new(main_is).with_extension("hs");
    let pre = preproc_dir.join(&stem);
    if pre.is_file() {
        return Ok(pre);
    }
    for d in hs_source_dirs {
        let cand = d.join(main_is);
        if cand.is_file() {
            return Ok(cand);
        }
        let cand_hs = d.join(&stem);
        if cand_hs.is_file() {
            return Ok(cand_hs);
        }
    }
    let direct = pkg_dir.join(main_is);
    if direct.is_file() {
        return Ok(direct);
    }
    Err(format!(
        "could not locate main-is file `{main_is}` in {}",
        pkg_dir.display()
    ))
}

#[allow(clippy::too_many_arguments)]
pub fn make_package_conf(
    unit: &PlanUnit,
    gpd: &GenericPackageDescription,
    bi: &BuildInfo,
    exposed_modules: &[String],
    reexports: &[ModuleReexport],
    visibility: &str,
    stack: &PackageStack,
    lib_dir_expr: &str,
    inc_dir_exprs: &[String],
    hs_library: Option<String>,
) -> InstalledPackage {
    let mut p = InstalledPackage::default();
    let conf_name = match &unit.comp {
        CompKey::Lib(Some(sub)) => format!("z-{}-z-{sub}", unit.pkg_name),
        _ => unit.pkg_name.clone(),
    };
    p.set("name", conf_name);
    p.set("version", unit.version.to_string());
    if let CompKey::Lib(Some(sub)) = &unit.comp {
        p.set("package-name", unit.pkg_name.clone());
        p.set("lib-name", sub.clone());
    }
    p.set("visibility", visibility);
    p.set("id", unit.unit_id.clone());
    p.set("key", unit.unit_id.clone());
    if !gpd.license.is_empty() {
        p.set("license", gpd.license.clone());
    }
    let abi_hex = crate::hackage::security::sha256_bytes(unit.unit_id.as_bytes());
    p.set("abi", &abi_hex[..32]);
    p.set(
        "exposed",
        if visibility == "public" {
            "True"
        } else {
            "False"
        },
    );

    // Build `exposed-modules` including `Alias from <unit>:<Orig>` reexports!
    let mut exp_entries: Vec<String> = exposed_modules.to_vec();
    for re in reexports {
        let orig_unit = resolve_reexport_unit(unit, re, stack);
        exp_entries.push(format!(
            "{} from {}:{}",
            re.exposed_name, orig_unit, re.original_name
        ));
    }
    if !exp_entries.is_empty() {
        p.set("exposed-modules", exp_entries.join(", "));
    }
    if !bi.other_modules.is_empty() {
        // Cabal's InstalledPackageInfo FieldGrammar parses `hidden-modules` with `FSep`
        // (space-separated only — commas cause `ghc-pkg dump` parse failures in Custom Setup!).
        p.set("hidden-modules", bi.other_modules.join(" "));
    }
    p.set("import-dirs", quote_conf_item(lib_dir_expr));
    p.set("library-dirs", quote_conf_item(lib_dir_expr));
    if let Some(hs_lib) = hs_library {
        p.set("hs-libraries", hs_lib);
    }
    // Cabal registers `absinc ++ adjustRelIncDirs relinc`: absolute include dirs (from a
    // `configure`-written `.buildinfo` or pkg-config) stay, so dependents' C and hsc2hs see them
    // (postgresql-libpq-configure's `/usr/include/postgresql`).
    let abs_inc = bi.include_dirs.iter().filter(|d| Path::new(d.as_str()).is_absolute());
    let mut all_inc: Vec<&str> = Vec::new();
    for d in abs_inc.chain(inc_dir_exprs) {
        if !all_inc.contains(&d.as_str()) {
            all_inc.push(d);
        }
    }
    if !all_inc.is_empty() {
        p.set(
            "include-dirs",
            all_inc
                .iter()
                .map(|s| quote_conf_item(s))
                .collect::<Vec<_>>()
                .join(" "),
        );
    }
    if !bi.includes.is_empty() {
        p.set(
            "includes",
            bi.includes
                .iter()
                .map(|s| quote_conf_item(s))
                .collect::<Vec<_>>()
                .join(" "),
        );
    }
    if !bi.extra_libraries.is_empty() {
        p.set("extra-libraries", bi.extra_libraries.join(" "));
    }
    if !bi.extra_lib_dirs.is_empty() {
        p.set(
            "extra-lib-dirs",
            bi.extra_lib_dirs
                .iter()
                .map(|s| quote_conf_item(s))
                .collect::<Vec<_>>()
                .join(" "),
        );
    }
    if !bi.ld_options.is_empty() {
        p.set(
            "ld-options",
            bi.ld_options
                .iter()
                .map(|s| quote_conf_item(s))
                .collect::<Vec<_>>()
                .join(" "),
        );
    }
    p.set("depends", unit.depends.join(" "));
    p
}

fn resolve_reexport_unit(unit: &PlanUnit, re: &ModuleReexport, stack: &PackageStack) -> String {
    if let Some(ref orig_pkg) = re.original_pkg {
        for dep_uid in &unit.depends {
            if let Some(dp) = stack.by_id(dep_uid) {
                if dp.name() == *orig_pkg || dp.get("package-name") == Some(orig_pkg.as_str()) {
                    return dep_uid.clone();
                }
            }
        }
    }
    // Search direct dependencies for one exposing `re.original_name`
    for dep_uid in &unit.depends {
        if let Some(dp) = stack.by_id(dep_uid) {
            let text = dp.get("exposed-modules").unwrap_or("");
            if text
                .split(',')
                .any(|item| item.split_whitespace().next() == Some(re.original_name.as_str()))
            {
                return dep_uid.clone();
            }
        }
    }
    unit.unit_id.clone()
}

#[cfg(test)]
mod tests {
    use super::parse_mixin;

    #[test]
    fn mixins_rename_like_cabal() {
        let r = |v: &[(&str, &str)]| v.iter().map(|(a, b)| (a.to_string(), b.to_string())).collect::<Vec<_>>();
        assert_eq!(parse_mixin("relude (Relude as Prelude, Relude.Extra)"), Some(("relude".into(), None, r(&[("Relude", "Prelude"), ("Relude.Extra", "Relude.Extra")]))));
        assert_eq!(parse_mixin("foo:bar(A as B)"), Some(("foo".into(), Some("bar".into()), r(&[("A", "B")]))));
        assert_eq!(parse_mixin("base hiding (Prelude)"), None);
        assert_eq!(parse_mixin("base"), None);
    }
}
