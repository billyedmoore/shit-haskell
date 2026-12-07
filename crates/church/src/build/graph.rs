//! Bounded parallel (`-j N`) component DAG build scheduler with clean streaming progress.

use crate::build::configure::build_configure_unit;
use crate::build::custom::build_custom_unit;
use crate::build::simple::{build_simple_unit, BuildContext};
use crate::config::{ChurchDirs, CompilerInfo};
use crate::hackage::fetch::unpack_package;
use crate::hackage::index::HackageIndex;
use crate::solver::plan::{InstallPlan, PlanUnit, UnitStyle};
use crate::solver::provider::CompKey;
use crate::store::Store;
use crate::syntax::cabal::BuildType;
use crate::syntax::project::ProjectConfig;
use std::collections::{HashMap, HashSet, VecDeque};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Condvar, Mutex};

/// Executes an `InstallPlan` DAG in parallel with up to `jobs` concurrent component builds.
#[allow(clippy::too_many_arguments)]
pub fn execute_plan(
    plan: &InstallPlan,
    dirs: &ChurchDirs,
    project: &ProjectConfig,
    compiler: &CompilerInfo,
    store: &Store,
    index: Option<&HackageIndex>,
    dist_dir: &Path,
    local_pkg_db: &Path,
    backend: &str,
    opt_level: u8,
    extra_ghc_opts: &[String],
    reuse_cabal_packages: bool,
    offline: bool,
    jobs: usize,
    verbose: u8,
) -> Result<(), String> {
    store.ensure_initialized()?;
    std::fs::create_dir_all(local_pkg_db)
        .map_err(|e| format!("{}: {e}", local_pkg_db.display()))?;

    // Collect buildable units (skip PreExisting boot packages)
    let build_ids: Vec<String> = plan
        .order
        .iter()
        .filter(|uid| {
            plan.units
                .get(*uid)
                .is_some_and(|u| u.style != UnitStyle::PreExisting)
        })
        .cloned()
        .collect();

    if build_ids.is_empty() {
        return Ok(());
    }

    let build_set: HashSet<String> = build_ids.iter().cloned().collect();

    // Compute in-degrees and reverse adjacency list for DAG scheduling
    let mut in_degree: HashMap<String, usize> = HashMap::new();
    let mut dependents: HashMap<String, Vec<String>> = HashMap::new();
    for uid in &build_ids {
        let u = &plan.units[uid];
        let mut deg = 0usize;
        for dep in u.depends.iter().chain(u.tool_depends.iter()) {
            if build_set.contains(dep) {
                deg += 1;
                dependents
                    .entry(dep.clone())
                    .or_default()
                    .push(uid.clone());
            }
        }
        in_degree.insert(uid.clone(), deg);
    }

    let mut ready = VecDeque::new();
    for uid in &build_ids {
        if in_degree.get(uid).copied().unwrap_or(0) == 0 {
            ready.push_back(uid.clone());
        }
    }

    let total_units = build_ids.len();
    let workers = jobs.max(1).min(total_units);

    struct SharedState {
        ready: VecDeque<String>,
        in_degree: HashMap<String, usize>,
        in_flight: usize,
        started: usize,
        completed: usize,
        built_count: usize,
        error: Option<String>,
    }

    let state = Arc::new((
        Mutex::new(SharedState {
            ready,
            in_degree,
            in_flight: 0,
            started: 0,
            completed: 0,
            built_count: 0,
            error: None,
        }),
        Condvar::new(),
    ));

    let unpack_root = dist_dir.join("src").join("hackage");

    std::thread::scope(|scope| {
        for _ in 0..workers {
            let state = Arc::clone(&state);
            let dependents = &dependents;
            let unpack_root = &unpack_root;

            scope.spawn(move || {
                let ctx = BuildContext {
                    plan,
                    project,
                    compiler,
                    store,
                    dist_dir,
                    local_pkg_db,
                    backend,
                    opt_level,
                    extra_ghc_opts,
                    verbose,
                };

                loop {
                    let (next_uid, unit_idx) = {
                        let (lock, cvar) = &*state;
                        let mut st = lock.lock().unwrap();
                        loop {
                            if st.error.is_some() {
                                return;
                            }
                            if let Some(uid) = st.ready.pop_front() {
                                st.in_flight += 1;
                                st.started += 1;
                                break (uid, st.started);
                            }
                            if st.in_flight == 0 {
                                return;
                            }
                            st = cvar.wait(st).unwrap();
                        }
                    };

                    let unit = &plan.units[&next_uid];
                    let res = build_one_unit(
                        &ctx,
                        dirs,
                        index,
                        unit,
                        unpack_root,
                        reuse_cabal_packages,
                        offline,
                        jobs,
                        unit_idx,
                        total_units,
                    );

                    let (lock, cvar) = &*state;
                    let mut st = lock.lock().unwrap();
                    st.in_flight -= 1;
                    match res {
                        Ok(did_build) => {
                            st.completed += 1;
                            if did_build {
                                st.built_count += 1;
                            }
                            if let Some(children) = dependents.get(&next_uid) {
                                for child in children {
                                    if let Some(d) = st.in_degree.get_mut(child) {
                                        *d = d.saturating_sub(1);
                                        if *d == 0 {
                                            st.ready.push_back(child.clone());
                                        }
                                    }
                                }
                            }
                            cvar.notify_all();
                        }
                        Err(err) => {
                            if st.error.is_none() {
                                st.error = Some(format!(
                                    "Failed to build {}-{} ({}):\n{err}",
                                    unit.pkg_name,
                                    unit.version,
                                    unit.comp.cabal_name()
                                ));
                            }
                            cvar.notify_all();
                            return;
                        }
                    }
                }
            });
        }
    });

    let (lock, _) = &*state;
    let st = lock.lock().unwrap();
    if let Some(ref err) = st.error {
        return Err(err.clone());
    }
    if verbose > 0 && st.built_count == 0 {
        eprintln!("Up to date");
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn build_one_unit(
    ctx: &BuildContext<'_>,
    dirs: &ChurchDirs,
    index: Option<&HackageIndex>,
    unit: &PlanUnit,
    unpack_root: &Path,
    reuse_cabal_packages: bool,
    offline: bool,
    jobs: usize,
    unit_idx: usize,
    total_units: usize,
) -> Result<bool, String> {
    // Fast store check before unpacking tarball!
    if unit.style == UnitStyle::Store {
        let is_lib = matches!(unit.comp, CompKey::Lib(_));
        if (is_lib && ctx.store.has_lib_unit(&unit.unit_id))
            || (!is_lib && ctx.store.has_exe_unit(&unit.unit_id))
        {
            return Ok(false);
        }
    }

    let pkg_dir: PathBuf = match unit.style {
        UnitStyle::PreExisting => return Ok(false),
        UnitStyle::Local => unit
            .local_dir
            .clone()
            .ok_or_else(|| format!("missing local_dir for {}", unit.pkg_name))?,
        UnitStyle::Store => {
            let idx = index.ok_or_else(|| {
                format!(
                    "cannot fetch {}-{}: Hackage index not loaded (run `church update`)",
                    unit.pkg_name, unit.version
                )
            })?;
            // Unpack into a unit-specific source dir so parallel sublib builds / Configure don't collide
            let pkg_unpack_parent = unpack_root.join(&unit.unit_id);
            let expected = pkg_unpack_parent.join(format!("{}-{}", unit.pkg_name, unit.version));
            if expected.is_dir() {
                expected
            } else {
                unpack_package(
                    dirs,
                    idx,
                    &unit.pkg_name,
                    &unit.version,
                    &pkg_unpack_parent,
                    reuse_cabal_packages,
                    offline,
                )?
            }
        }
    };

    if ctx.verbose > 0 {
        let progress = if ctx.verbose > 1 {
            format!(" [{unit_idx}/{total_units}]")
        } else {
            String::new()
        };
        if unit.style == UnitStyle::Local {
            // cabal's wording for in-place packages: "Building library for foo-1.0.."
            let what = match &unit.comp {
                CompKey::Lib(None) => "library".to_string(),
                CompKey::Lib(Some(n)) => format!("library '{n}'"),
                CompKey::Exe(n) => format!("executable '{n}'"),
                CompKey::Test(n) => format!("test suite '{n}'"),
                CompKey::Bench(n) => format!("benchmark '{n}'"),
            };
            eprintln!("Building {what} for {}-{}..{progress}", unit.pkg_name, unit.version);
        } else {
            eprintln!(
                "Building     {}-{} ({}){progress}",
                unit.pkg_name,
                unit.version,
                unit.comp.cabal_name()
            );
        }
    }

    let build_type = unit
        .gpd
        .as_ref()
        .map(|g| g.build_type.clone())
        .unwrap_or(BuildType::Simple);

    let built = match build_type {
        BuildType::Simple | BuildType::Make => build_simple_unit(ctx, unit, &pkg_dir, None)?,
        BuildType::Configure => build_configure_unit(ctx, unit, &pkg_dir)?,
        BuildType::Custom => build_custom_unit(
            ctx,
            dirs,
            index,
            unit,
            &pkg_dir,
            reuse_cabal_packages,
            offline,
            jobs,
        )?,
    };

    // Clean up temporary unpacked source directory for store units once committed
    if unit.style == UnitStyle::Store {
        let pkg_unpack_parent = unpack_root.join(&unit.unit_id);
        let _ = std::fs::remove_dir_all(&pkg_unpack_parent);
    }

    Ok(built)
}
