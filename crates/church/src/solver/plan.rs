//! `InstallPlan`, `PlanUnit`, deterministic topological UnitId assignment, and Cabal-compatible
//! `dist-newstyle/cache/plan.json` serialization.

use crate::config::CompilerInfo;
use crate::solver::provider::CompKey;
use crate::syntax::cabal::GenericPackageDescription;
use crate::syntax::version::Version;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum UnitStyle {
    /// Installed in `hsc`'s global boot package DB (`libs/package.conf.d`).
    PreExisting,
    /// Built from Hackage / git into the content-addressed store (`~/.hsc/store/...`).
    Store,
    /// Local workspace package built in-place under `dist-newstyle/`.
    Local,
}

#[derive(Clone, Debug)]
pub struct PlanUnit {
    pub unit_id: String,
    pub pkg_name: String,
    pub version: Version,
    pub comp: CompKey,
    pub style: UnitStyle,
    /// For `Local` units, the package directory on disk.
    pub local_dir: Option<PathBuf>,
    /// For `Store` or `Local` units, the parsed `.cabal` description.
    pub gpd: Option<GenericPackageDescription>,
    /// Resolved flag values for this package.
    pub flags: BTreeMap<String, bool>,
    /// Direct library dependency Unit IDs.
    pub depends: Vec<String>,
    /// Direct build-tool dependency Unit IDs (in store or local).
    pub tool_depends: Vec<String>,
    /// Executable binary path (populated for Local/Store exe, test, bench targets).
    pub bin_path: Option<PathBuf>,
}

#[derive(Clone, Debug)]
pub struct InstallPlan {
    pub compiler: CompilerInfo,
    pub units: BTreeMap<String, PlanUnit>,
    /// Topological build order (dependencies before dependents).
    pub order: Vec<String>,
    /// Target unit IDs requested by the user.
    pub targets: Vec<String>,
}

impl InstallPlan {
    /// Writes `dist-newstyle/cache/plan.json` in Cabal's `plan.json` schema.
    pub fn write_plan_json(&self, dist_dir: &Path) -> Result<PathBuf, String> {
        let cache_dir = dist_dir.join("cache");
        std::fs::create_dir_all(&cache_dir)
            .map_err(|e| format!("{}: {e}", cache_dir.display()))?;
        let path = cache_dir.join("plan.json");

        #[derive(Serialize)]
        struct PlanJson<'a> {
            #[serde(rename = "cabal-version")]
            cabal_version: &'a str,
            #[serde(rename = "cabal-lib-version")]
            cabal_lib_version: &'a str,
            #[serde(rename = "compiler-id")]
            compiler_id: String,
            os: &'a str,
            arch: &'a str,
            #[serde(rename = "install-plan")]
            install_plan: Vec<PlanJsonUnit<'a>>,
        }

        #[derive(Serialize)]
        struct PlanJsonUnit<'a> {
            #[serde(rename = "type")]
            kind: &'a str,
            id: &'a str,
            #[serde(rename = "pkg-name")]
            pkg_name: &'a str,
            #[serde(rename = "pkg-version")]
            pkg_version: String,
            style: &'a str,
            #[serde(rename = "component-name")]
            component_name: String,
            flags: &'a BTreeMap<String, bool>,
            depends: &'a [String],
            #[serde(rename = "exe-depends")]
            exe_depends: &'a [String],
            #[serde(skip_serializing_if = "Option::is_none")]
            #[serde(rename = "bin-file")]
            bin_file: Option<String>,
        }

        let mut install_plan = Vec::new();
        for uid in &self.order {
            let Some(u) = self.units.get(uid) else {
                continue;
            };
            let (kind, style) = match u.style {
                UnitStyle::PreExisting => ("pre-existing", "global"),
                UnitStyle::Store => ("configured", "global"),
                UnitStyle::Local => ("configured", "local"),
            };
            install_plan.push(PlanJsonUnit {
                kind,
                id: &u.unit_id,
                pkg_name: &u.pkg_name,
                pkg_version: u.version.to_string(),
                style,
                component_name: u.comp.cabal_name(),
                flags: &u.flags,
                depends: &u.depends,
                exe_depends: &u.tool_depends,
                bin_file: u.bin_path.as_ref().map(|p| p.display().to_string()),
            });
        }

        let doc = PlanJson {
            cabal_version: crate::config::CABAL_COMPAT_VERSION,
            cabal_lib_version: crate::config::CABAL_COMPAT_VERSION,
            compiler_id: format!("hsc-{}", self.compiler.hsc_version),
            os: &self.compiler.eval_env.os,
            arch: &self.compiler.eval_env.arch,
            install_plan,
        };

        let json = serde_json::to_string_pretty(&doc).map_err(|e| e.to_string())?;
        std::fs::write(&path, json).map_err(|e| format!("{}: {e}", path.display()))?;
        Ok(path)
    }

    /// Generates `cabal.project.freeze` content pinning all solved main-plan package versions and flags.
    pub fn render_freeze(&self) -> String {
        // Walk only the main dependency closure reachable from `self.targets` (excluding isolated
        // `SolveScope::Tool` build-tool subgraphs, which may legitimately use different versions of
        // reinstallable boot packages such as `unix` or `time`!).
        let mut reachable: Vec<&PlanUnit> = Vec::new();
        if self.targets.is_empty() {
            reachable.extend(self.units.values());
        } else {
            let mut visited: std::collections::HashSet<&str> = std::collections::HashSet::new();
            let mut stack: Vec<&str> = self.targets.iter().map(String::as_str).collect();
            while let Some(uid) = stack.pop() {
                if !visited.insert(uid) {
                    continue;
                }
                if let Some(u) = self.units.get(uid) {
                    reachable.push(u);
                    for dep in &u.depends {
                        stack.push(dep.as_str());
                    }
                }
            }
        }

        let mut by_pkg: BTreeMap<String, (Version, BTreeMap<String, bool>, UnitStyle)> =
            BTreeMap::new();
        for u in reachable {
            by_pkg
                .entry(u.pkg_name.clone())
                .or_insert_with(|| (u.version.clone(), u.flags.clone(), u.style.clone()));
        }
        let mut lines = Vec::new();
        lines.push("active-repositories: hackage.haskell.org:merge".to_string());
        let mut constraints = Vec::new();
        for (pkg, (ver, flags, style)) in &by_pkg {
            if *style != UnitStyle::Local {
                constraints.push(format!("any.{pkg} =={ver}"));
            }
            if *style != UnitStyle::PreExisting && !flags.is_empty() {
                let fl: Vec<String> = flags
                    .iter()
                    .map(|(k, &v)| format!("{}{k}", if v { "+" } else { "-" }))
                    .collect();
                constraints.push(format!("{pkg} {}", fl.join(" ")));
            }
        }
        if !constraints.is_empty() {
            lines.push(format!("constraints: {}", constraints.join(",\n             ")));
        }
        lines.join("\n") + "\n"
    }

    /// Computes local component build directory under `dist-newstyle/`.
    pub fn local_comp_build_dir(
        dist_dir: &Path,
        compiler: &CompilerInfo,
        pkg_name: &str,
        ver: &Version,
        comp: &CompKey,
    ) -> PathBuf {
        let base = dist_dir
            .join("build")
            .join(format!("{}-{}", compiler.eval_env.arch, compiler.eval_env.os))
            .join(compiler.dist_compiler_dir())
            .join(format!("{pkg_name}-{ver}"));
        match comp {
            CompKey::Lib(None) => base,
            CompKey::Lib(Some(sub)) => base.join("l").join(sub),
            CompKey::Exe(e) => base.join("x").join(e),
            CompKey::Test(t) => base.join("t").join(t),
            CompKey::Bench(b) => base.join("b").join(b),
        }
    }

    /// Returns a map from `(pkg_name, comp)` to `unit_id` for quick lookups.
    pub fn comp_index(&self) -> HashMap<(String, CompKey), String> {
        self.units
            .values()
            .map(|u| ((u.pkg_name.clone(), u.comp.clone()), u.unit_id.clone()))
            .collect()
    }
}
