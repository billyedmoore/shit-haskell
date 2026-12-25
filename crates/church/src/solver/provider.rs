//! PubGrub CDCL dependency & automatic-flag solver with Cabal semantics:
//! - Synthetic `Flag(pkg, ver, flag)` + `Branch(pkg, ver, comp, path)` encoding for automatic flags
//! - Component-level `Comp(pkg, comp)` pinned to `PkgVer(pkg)` (sublibraries + test-suite cycle breaking)
//! - Boot package pinning (`base`, `ghc-prim`, `ghc-internal`, ...) & reinstallable boot preference
//! - `allow-newer`, `allow-older`, `constraints`, `preferred-versions`, and isolated tool/setup solving

use crate::config::CompilerInfo;
use crate::hackage::index::HackageIndex;
use crate::hackage::security::sha256_bytes;
use crate::pkgdb::{InstalledPackage, PackageStack};
use crate::solver::error::{format_solver_error, ghc_api_failure, with_ghc_api_note, GhcApiFailure};
use crate::solver::plan::{InstallPlan, PlanUnit, UnitStyle};
use crate::store::{compute_unit_id, UnitHashInput};
use crate::syntax::cabal::{
    parse_cabal, BuildInfo, Cond, CondTree, Dependency, EvalEnv, GenericPackageDescription,
    Mergeable, PkgConfigDep,
};
use crate::syntax::project::{
    bound_allowed, ConstraintKind, ConstraintScope, ProjectConfig,
};
use crate::syntax::version::{Version, VersionRange};
use pubgrub::range::Range;
use pubgrub::solver::{resolve, Dependencies, DependencyProvider};
use pubgrub::type_aliases::Map as PgMap;
use pubgrub::version::Version as PgVersion;
use std::cell::RefCell;
use std::cmp::Ordering;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::error::Error;
use std::fmt;
use std::path::{Path, PathBuf};

/// Core wired-in boot packages pinned to `hsc`'s global DB (non-reinstallable).
const PINNED_BOOT_PACKAGES: &[&str] = &[
    "rts",
    "ghc-prim",
    "ghc-bignum",
    "ghc-internal",
    "base",
    "integer-gmp",
    "ghc-boot-th",
    "template-haskell",
    "system-cxx-std-lib",
];

/// The GHC API packages. Like cabal-install, church never rebuilds these from Hackage (the Hackage
/// uploads only build inside a matching GHC tree), so they resolve only to an installed copy.
/// `hsc` does not ship one, so anything that needs them (`hint`, `doctest`, `inspection-testing`,
/// GHC plugins, ...) is unsolvable, and the solver should say that plainly.
pub const GHC_API_PACKAGES: &[&str] = &["ghc", "ghci"];

/// Packages GHC 9.12.2 installs that hsc builds from source, with GHC's versions. cabal-install
/// prefers installed versions of non-target packages, so with GHC it picks these; church prefers
/// the same versions (stylish-haskell needs GHC's Cabal-3.14, not the newest).
pub const GHC_BUNDLED: &[(&str, &[u64])] = &[
    ("Cabal", &[3, 14, 1, 0]),
    ("Cabal-syntax", &[3, 14, 1, 0]),
    ("haddock-library", &[1, 11, 0]),
    ("haskeline", &[0, 8, 2, 1]),
    ("semaphore-compat", &[1, 0, 0]),
    ("terminfo", &[0, 4, 1, 7]),
    ("xhtml", &[3000, 2, 2, 1]),
];

#[derive(Clone, Debug, Eq, PartialEq, Hash, Ord, PartialOrd)]
pub enum CompKey {
    Lib(Option<String>),
    Exe(String),
    Test(String),
    Bench(String),
}

impl CompKey {
    pub fn kind_str(&self) -> &'static str {
        match self {
            CompKey::Lib(_) => "lib",
            CompKey::Exe(_) => "exe",
            CompKey::Test(_) => "test",
            CompKey::Bench(_) => "bench",
        }
    }

    pub fn name_opt(&self) -> Option<&str> {
        match self {
            CompKey::Lib(s) => s.as_deref(),
            CompKey::Exe(s) | CompKey::Test(s) | CompKey::Bench(s) => Some(s.as_str()),
        }
    }

    pub fn cabal_name(&self) -> String {
        match self {
            CompKey::Lib(None) => "lib".into(),
            CompKey::Lib(Some(s)) => format!("lib:{s}"),
            CompKey::Exe(s) => format!("exe:{s}"),
            CompKey::Test(s) => format!("test:{s}"),
            CompKey::Bench(s) => format!("bench:{s}"),
        }
    }
}

/// Exact PubGrub version wrapper: `(Version, eps)`. `bump()` increments `eps`, so `[v, v.bump())`
/// is exact for arbitrary-length Cabal versions. One Cabal version can have two candidates, as in
/// cabal-install: the Hackage source (`eps == 0`) and the installed boot instance
/// (`eps == INSTALLED_EPS`). A Cabal version range covers both (its bounds sit at `eps == u32::MAX`).
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct SolverVer {
    pub ver: Version,
    pub eps: u32,
}

/// The `eps` of an installed boot package instance.
pub const INSTALLED_EPS: u32 = 1;

impl SolverVer {
    pub fn real(ver: Version) -> Self {
        Self { ver, eps: 0 }
    }

    /// The installed instance of `ver`.
    pub fn installed(ver: Version) -> Self {
        Self { ver, eps: INSTALLED_EPS }
    }

    /// Above every candidate of `ver` and below the next version.
    fn top(ver: Version) -> Self {
        Self { ver, eps: u32::MAX }
    }

    pub fn is_installed(&self) -> bool {
        self.eps == INSTALLED_EPS
    }

    pub fn int(n: u64) -> Self {
        Self {
            ver: Version::new(vec![n]),
            eps: 0,
        }
    }
}

impl Ord for SolverVer {
    fn cmp(&self, other: &Self) -> Ordering {
        self.ver.cmp(&other.ver).then_with(|| self.eps.cmp(&other.eps))
    }
}

impl PartialOrd for SolverVer {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl fmt::Display for SolverVer {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.eps {
            0 => write!(f, "{}", self.ver),
            INSTALLED_EPS => write!(f, "{} (installed)", self.ver),
            _ => write!(f, "{}+", self.ver),
        }
    }
}

impl PgVersion for SolverVer {
    fn lowest() -> Self {
        Self {
            ver: Version::new(vec![0]),
            eps: 0,
        }
    }

    fn bump(&self) -> Self {
        Self {
            ver: self.ver.clone(),
            eps: self.eps.saturating_add(1),
        }
    }
}

/// Converts a Cabal `VersionRange` into an exact PubGrub `Range<SolverVer>`.
pub fn to_pg_range(r: &VersionRange) -> Range<SolverVer> {
    match r {
        VersionRange::Any => Range::any(),
        VersionRange::None => Range::none(),
        VersionRange::Eq(v) => any_instance(v),
        VersionRange::Gt(v) => Range::higher_than(SolverVer::top(v.clone())),
        VersionRange::Ge(v) => Range::higher_than(SolverVer::real(v.clone())),
        VersionRange::Lt(v) => Range::strictly_lower_than(SolverVer::real(v.clone())),
        VersionRange::Le(v) => Range::strictly_lower_than(SolverVer::top(v.clone())),
        VersionRange::Wildcard(v) => Range::between(
            SolverVer::real(v.clone()),
            SolverVer::real(v.wildcard_upper()),
        ),
        VersionRange::Caret(v) => Range::between(
            SolverVer::real(v.clone()),
            SolverVer::real(v.caret_upper()),
        ),
        VersionRange::And(a, b) => to_pg_range(a).intersection(&to_pg_range(b)),
        VersionRange::Or(a, b) => to_pg_range(a).union(&to_pg_range(b)),
    }
}

/// Every candidate of version `v`: its Hackage source and its installed instance.
pub fn any_instance(v: &Version) -> Range<SolverVer> {
    Range::between(SolverVer::real(v.clone()), SolverVer::top(v.clone()))
}

/// Synthetic PubGrub package identifiers.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub enum SolverPkg {
    Root,
    /// Coordinates the single version chosen for package `name`.
    PkgVer(String),
    /// A specific component of `pkg`.
    Comp(String, CompKey),
    /// An automatic flag of `pkg@ver` (`0` = False, `1` = True).
    Flag {
        pkg: String,
        ver: Version,
        flag: String,
    },
    /// A conditional branch inside `pkg@ver`'s component `comp` at tree path `path`.
    Branch {
        pkg: String,
        ver: Version,
        comp: CompKey,
        path: Vec<u16>,
    },
}

impl fmt::Display for SolverPkg {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SolverPkg::Root => write!(f, "<project>"),
            SolverPkg::PkgVer(p) => write!(f, "{p}"),
            SolverPkg::Comp(p, CompKey::Lib(None)) => write!(f, "{p}"),
            SolverPkg::Comp(p, c) => write!(f, "{p}:{}", c.cabal_name()),
            SolverPkg::Flag { pkg, ver, flag } => write!(f, "{pkg}-{ver} (flag {flag})"),
            SolverPkg::Branch {
                pkg,
                ver,
                comp,
                path,
            } => write!(f, "{pkg}-{ver}:{}(branch {:?})", comp.cabal_name(), path),
        }
    }
}

/// A local workspace package discovered from `cabal.project` or CWD.
#[derive(Clone, Debug)]
pub struct LocalPackage {
    pub dir: PathBuf,
    pub cabal_file: PathBuf,
    pub gpd: GenericPackageDescription,
    pub cabal_hash: String,
}

#[derive(Clone, Debug)]
pub struct SolveRequest<'a> {
    pub local_packages: &'a [LocalPackage],
    pub root_targets: Vec<(String, CompKey, VersionRange)>,
    pub project: &'a ProjectConfig,
    pub compiler: &'a CompilerInfo,
    pub boot_db: &'a PackageStack,
    pub index: Option<&'a HackageIndex>,
    pub dist_dir: &'a Path,
    pub backend: &'a str,
    pub opt_level: u8,
    pub extra_ghc_opts: &'a [String],
    pub scope: SolveScope,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SolveScope {
    Main,
    Setup,
    Tool,
}

#[derive(Debug)]
struct SolverErr(String);

impl fmt::Display for SolverErr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl Error for SolverErr {}

struct CabalProvider<'a> {
    local_map: HashMap<String, &'a LocalPackage>,
    boot_by_name: HashMap<String, InstalledPackage>,
    boot_by_id: HashMap<String, InstalledPackage>,
    index: Option<&'a HackageIndex>,
    project: &'a ProjectConfig,
    env: &'a EvalEnv,
    root_targets: Vec<(String, CompKey, VersionRange)>,
    /// Package names directly requested as root targets (prioritized in goal ordering).
    root_target_names: HashSet<String>,
    /// Package names observed as direct `build-depends` of a root target component or branch.
    direct_target_deps: RefCell<HashSet<String>>,
    scope: SolveScope,
    /// Memoized parsed Hackage GPDs (`(pkg, ver) -> Option<GPD>`; `None` if unparseable).
    gpd_cache: RefCell<HashMap<(String, Version), Option<GenericPackageDescription>>>,
    /// Memoized simplified component `CondTree<BuildInfo>` (`(pkg, ver, comp) -> CondTree<BuildInfo>`).
    tree_cache: RefCell<HashMap<(String, Version, CompKey), Option<CondTree<BuildInfo>>>>,
    /// Memoized `pkg-config --modversion <lib>` lookups (`None` = missing, `Some(ver)` = installed).
    pkgconfig_cache: RefCell<HashMap<String, Option<Option<Version>>>>,
    /// Unsatisfied `pkgconfig-depends` observed during solve (for actionable error hints).
    missing_pkgconfigs: RefCell<BTreeSet<String>>,
    /// Package-level version constraints from `cabal.project` / CLI.
    ver_constraints: HashMap<String, Range<SolverVer>>,
    /// Packages forced to `installed` or `source`.
    force_installed: HashSet<String>,
    force_source: HashSet<String>,
}

impl<'a> CabalProvider<'a> {
    fn new(req: &'a SolveRequest<'a>) -> Self {
        let mut local_map = HashMap::new();
        for lp in req.local_packages {
            local_map.insert(lp.gpd.name.clone(), lp);
        }

        let mut boot_by_name: HashMap<String, InstalledPackage> = HashMap::new();
        let mut boot_by_id: HashMap<String, InstalledPackage> = HashMap::new();
        for pkg in req.boot_db.all_packages() {
            boot_by_id.insert(pkg.id(), pkg.clone());
            // Keep highest version per name
            let name = pkg.name();
            if !name.is_empty() {
                let replace = match boot_by_name.get(&name) {
                    None => true,
                    Some(prev) => pkg.version() >= prev.version(),
                };
                if replace {
                    boot_by_name.insert(name, pkg.clone());
                }
            }
        }

        let mut ver_constraints: HashMap<String, Range<SolverVer>> = HashMap::new();
        let mut force_installed = HashSet::new();
        let mut force_source = HashSet::new();
        for c in &req.project.constraints {
            let applies = match (req.scope, &c.scope) {
                (SolveScope::Setup, ConstraintScope::Setup) => true,
                (SolveScope::Setup, ConstraintScope::Any) => true,
                (SolveScope::Main, ConstraintScope::Any) => true,
                (SolveScope::Tool, ConstraintScope::Any) => false, // isolate tools from main freeze pins
                _ => false,
            };
            if !applies {
                continue;
            }
            match &c.kind {
                ConstraintKind::Version(r) => {
                    let pg = to_pg_range(r);
                    ver_constraints
                        .entry(c.package.clone())
                        .and_modify(|prev| *prev = prev.intersection(&pg))
                        .or_insert(pg);
                }
                ConstraintKind::Installed => {
                    force_installed.insert(c.package.clone());
                }
                ConstraintKind::Source => {
                    force_source.insert(c.package.clone());
                }
                ConstraintKind::Flags(_) => {}
            }
        }

        let root_target_names: HashSet<String> = req
            .root_targets
            .iter()
            .map(|(name, _, _)| name.clone())
            .collect();

        Self {
            local_map,
            boot_by_name,
            boot_by_id,
            index: req.index,
            project: req.project,
            env: &req.compiler.eval_env,
            root_targets: req.root_targets.clone(),
            root_target_names,
            direct_target_deps: RefCell::new(HashSet::new()),
            scope: req.scope,
            gpd_cache: RefCell::new(HashMap::new()),
            tree_cache: RefCell::new(HashMap::new()),
            pkgconfig_cache: RefCell::new(HashMap::new()),
            missing_pkgconfigs: RefCell::new(BTreeSet::new()),
            ver_constraints,
            force_installed,
            force_source,
        }
    }

    fn is_pinned_boot(&self, pkg: &str) -> bool {
        PINNED_BOOT_PACKAGES.contains(&pkg) && self.boot_by_name.contains_key(pkg)
    }

    fn installed_boot_version(&self, pkg: &str) -> Option<Version> {
        if self.force_source.contains(pkg) && !self.is_pinned_boot(pkg) {
            return None;
        }
        self.boot_by_name.get(pkg)?.version()
    }

    fn is_using_installed_boot(&self, pkg: &str, ver: &SolverVer) -> bool {
        if self.local_map.contains_key(pkg) || !ver.is_installed() {
            return false;
        }
        self.installed_boot_version(pkg)
            .is_some_and(|bv| bv == ver.ver)
    }

    fn get_gpd(&self, pkg: &str, ver: &Version) -> Result<Option<GenericPackageDescription>, String> {
        if let Some(lp) = self.local_map.get(pkg) {
            if &lp.gpd.version == ver {
                return Ok(Some(lp.gpd.clone()));
            }
        }
        let key = (pkg.to_string(), ver.clone());
        if let Some(cached) = self.gpd_cache.borrow().get(&key) {
            return Ok(cached.clone());
        }
        let Some(index) = self.index else {
            return Ok(None);
        };
        let text = match index.read_cabal_string(pkg, ver) {
            Ok(t) => t,
            Err(_) => return Ok(None),
        };
        // If an external Hackage `.cabal` fails to parse (e.g. corrupt or unsupported future spec),
        // treat that single version as unavailable (`Ok(None)`) so PubGrub can backtrack to another
        // version instead of aborting the whole solve.
        let parsed = parse_cabal(&text).ok();
        self.gpd_cache.borrow_mut().insert(key, parsed.clone());
        Ok(parsed)
    }

    /// Checks whether all `pkgconfig-depends` constraints are satisfied on the host via `pkg-config`.
    fn check_pkgconfig_deps(&self, deps: &[PkgConfigDep]) -> bool {
        if deps.is_empty() {
            return true;
        }
        for dep in deps {
            let entry = {
                let mut cache = self.pkgconfig_cache.borrow_mut();
                if let Some(v) = cache.get(&dep.name) {
                    v.clone()
                } else {
                    let queried = query_pkgconfig_version(&dep.name);
                    cache.insert(dep.name.clone(), queried.clone());
                    queried
                }
            };
            let Some(ver_opt) = entry else {
                let label = if dep.range == VersionRange::Any {
                    dep.name.clone()
                } else {
                    format!("{} {}", dep.name, dep.range)
                };
                self.missing_pkgconfigs.borrow_mut().insert(label);
                return false;
            };
            if dep.range != VersionRange::Any {
                if !ver_opt.as_ref().is_some_and(|v| dep.range.matches(v)) {
                    self.missing_pkgconfigs
                        .borrow_mut()
                        .insert(format!("{} {}", dep.name, dep.range));
                    return false;
                }
            }
        }
        true
    }

    /// Returns the fixed flags for `pkg@ver`: manual flags (at default) overridden by user constraints.
    fn fixed_flags_for(&self, gpd: &GenericPackageDescription) -> BTreeMap<String, bool> {
        let mut fixed = BTreeMap::new();
        for f in &gpd.flags {
            if f.manual {
                fixed.insert(f.name.clone(), f.default);
            }
        }
        if self.scope != SolveScope::Tool {
            for (name, val) in self.project.flag_constraints_for(&gpd.name) {
                fixed.insert(name, val);
            }
        }
        fixed
    }

    /// Returns the simplified `CondTree<BuildInfo>` for a component (with `os`/`arch`/`impl`/manual/user
    /// flags already constant-folded!).
    fn simplified_comp_tree(
        &self,
        pkg: &str,
        ver: &Version,
        comp: &CompKey,
    ) -> Result<Option<CondTree<BuildInfo>>, String> {
        let key = (pkg.to_string(), ver.clone(), comp.clone());
        if let Some(cached) = self.tree_cache.borrow().get(&key) {
            return Ok(cached.clone());
        }
        let Some(gpd) = self.get_gpd(pkg, ver)? else {
            return Ok(None);
        };
        let fixed = self.fixed_flags_for(&gpd);
        let bi_tree: Option<CondTree<BuildInfo>> = match comp {
            CompKey::Lib(None) => gpd.library.as_ref().map(|t| extract_bi_tree(&t.simplify(self.env, &fixed))),
            CompKey::Lib(Some(sub)) => gpd
                .sub_library(sub)
                .map(|t| extract_bi_tree(&t.simplify(self.env, &fixed))),
            CompKey::Exe(e) => gpd
                .executable(e)
                .map(|t| extract_bi_tree(&t.simplify(self.env, &fixed))),
            CompKey::Test(t) => gpd
                .test_suite(t)
                .map(|t| extract_bi_tree(&t.simplify(self.env, &fixed))),
            CompKey::Bench(b) => gpd
                .benchmark(b)
                .map(|t| extract_bi_tree(&t.simplify(self.env, &fixed))),
        };
        self.tree_cache.borrow_mut().insert(key, bi_tree.clone());
        Ok(bi_tree)
    }

    fn effective_range(&self, depender: &str, dep: &str, raw: &VersionRange) -> Range<SolverVer> {
        let mut r = raw.clone();
        if bound_allowed(&self.project.allow_newer, depender, dep) {
            r = r.strip_upper_bounds();
        }
        if bound_allowed(&self.project.allow_older, depender, dep) {
            r = r.strip_lower_bounds();
        }
        to_pg_range(&r)
    }

    /// Appends `build-depends` from a `BuildInfo` into a PubGrub dependency map.
    fn add_build_depends(
        &self,
        pkg: &str,
        ver: &Version,
        comp: &CompKey,
        deps: &[Dependency],
        out: &mut PgMap<SolverPkg, Range<SolverVer>>,
    ) {
        let gpd_opt = self.get_gpd(pkg, ver).ok().flatten();
        let allow_unqualified_sublib = gpd_opt.as_ref().is_some_and(|g| {
            !g.sub_libraries.is_empty()
                && g.spec_version
                    .as_ref()
                    .is_none_or(|sv| *sv < Version::new(vec![3, 4]))
        });
        for d in deps {
            // Cabal < 3.4 syntax: internal sublibraries can be listed unqualified in `build-depends`
            // (e.g. `xml-light` in `pandoc` 2.4, `frontend`/`grammar` in `happy-lib` 3.0).
            if d.sublibs.is_empty()
                && allow_unqualified_sublib
                && d.package != pkg
                && gpd_opt
                    .as_ref()
                    .is_some_and(|g| g.sub_library(&d.package).is_some())
            {
                let sub_comp = CompKey::Lib(Some(d.package.clone()));
                if &sub_comp != comp {
                    insert_intersect(
                        out,
                        SolverPkg::Comp(pkg.to_string(), sub_comp),
                        any_instance(ver),
                    );
                }
                continue;
            }
            let range = if d.package == pkg {
                // Internal dependency on own library/sublibrary is always pinned to exact same version!
                any_instance(ver)
            } else {
                self.effective_range(pkg, &d.package, &d.range)
            };
            if d.sublibs.is_empty() {
                if d.package == pkg && matches!(comp, CompKey::Lib(None)) {
                    continue;
                }
                let target = SolverPkg::Comp(d.package.clone(), CompKey::Lib(None));
                insert_intersect(out, target, range);
            } else {
                for sub in &d.sublibs {
                    let sub_comp = if sub.is_empty() {
                        CompKey::Lib(None)
                    } else {
                        CompKey::Lib(Some(sub.clone()))
                    };
                    if d.package == pkg && &sub_comp == comp {
                        continue;
                    }
                    let target = SolverPkg::Comp(d.package.clone(), sub_comp);
                    insert_intersect(out, target, range.clone());
                }
            }
        }
    }

    /// Lists candidate versions of package `pkg` in priority order (preferred first!). Like
    /// cabal-install, an installed reinstallable boot package comes first, then the Hackage
    /// source of the same version (picked when the installed instance's fixed dependencies
    /// conflict, e.g. githud's `bytestring < 0.12` against the installed parsec), then the rest.
    fn candidate_versions(&self, pkg: &str) -> Vec<SolverVer> {
        // 1. Local workspace package -> pinned to local version
        if let Some(lp) = self.local_map.get(pkg) {
            return vec![SolverVer::real(lp.gpd.version.clone())];
        }
        // 2. Pinned boot package / GHC API package -> ONLY the installed version (if any)
        if self.is_pinned_boot(pkg) || GHC_API_PACKAGES.contains(&pkg) {
            return self
                .boot_by_name
                .get(pkg)
                .and_then(|p| p.version())
                .map(SolverVer::installed)
                .into_iter()
                .collect();
        }
        let mut out = Vec::new();
        let boot_ver = self.installed_boot_version(pkg);
        if let Some(ref bv) = boot_ver {
            out.push(SolverVer::installed(bv.clone()));
        }
        // The version GHC would have installed is tried first, as cabal-install would.
        let bundled = boot_ver.clone().or_else(|| {
            GHC_BUNDLED.iter().find(|(n, _)| *n == pkg).map(|(_, v)| Version::new(v.to_vec()))
        });
        if self.force_installed.contains(pkg) {
            return out;
        }
        if let Some(index) = self.index {
            let pref = index.preferred_range(pkg);
            let mut preferred = Vec::new();
            let mut unpreferred = Vec::new();
            for ve in index.versions_of(pkg).into_iter().rev() {
                let cand = SolverVer::real(ve.version.clone());
                if bundled.as_ref() == Some(&ve.version) {
                    out.push(cand);
                } else if pref.as_ref().is_none_or(|r| r.matches(&ve.version)) {
                    preferred.push(cand);
                } else {
                    unpreferred.push(cand);
                }
            }
            out.extend(preferred);
            out.extend(unpreferred);
        }
        out
    }

    /// Finds a conditional branch node inside `tree` given `path`.
    fn lookup_branch<'t>(
        tree: &'t CondTree<BuildInfo>,
        path: &[u16],
    ) -> Option<&'t crate::syntax::cabal::CondBranch<BuildInfo>> {
        // Path encoding: `[branch_idx, (side_0_false_or_1_true, child_branch_idx)*]`
        if path.is_empty() {
            return None;
        }
        let mut cur_tree = tree;
        let mut idx = 0usize;
        loop {
            let br_idx = *path.get(idx)? as usize;
            let br = cur_tree.branches.get(br_idx)?;
            if idx + 1 >= path.len() {
                return Some(br);
            }
            let side = *path.get(idx + 1)?;
            cur_tree = if side == 1 {
                &br.if_true
            } else {
                br.if_false.as_ref()?
            };
            idx += 2;
        }
    }

    /// Records non-self package names from `deps` as direct dependencies of a root target.
    fn record_direct_target_deps(
        &self,
        owner: &str,
        deps: &PgMap<SolverPkg, Range<SolverVer>>,
    ) {
        if !self.root_target_names.contains(owner) {
            return;
        }
        let mut direct = self.direct_target_deps.borrow_mut();
        for dep_pkg in deps.keys() {
            if let SolverPkg::Comp(dep_name, _) = dep_pkg {
                if dep_name != owner {
                    direct.insert(dep_name.clone());
                }
            }
        }
    }

    /// Returns true if `pkg` is a root target, a flag/branch of a root target, or a direct
    /// dependency of a root target (matching cabal-install's goal priority for direct deps
    /// ahead of deeper transitive leaves).
    fn is_direct_target_goal(&self, pkg: &SolverPkg) -> bool {
        match pkg {
            SolverPkg::Root => true,
            SolverPkg::PkgVer(name) | SolverPkg::Comp(name, _) => {
                self.root_target_names.contains(name)
                    || self.direct_target_deps.borrow().contains(name)
            }
            SolverPkg::Flag { pkg: name, .. } | SolverPkg::Branch { pkg: name, .. } => {
                self.root_target_names.contains(name)
            }
        }
    }
}

fn extract_bi_tree<T: Mergeable>(t: &CondTree<T>) -> CondTree<BuildInfo> {
    CondTree {
        data: t.data.build_info().clone(),
        branches: t
            .branches
            .iter()
            .map(|b| crate::syntax::cabal::CondBranch {
                cond: b.cond.clone(),
                if_true: extract_bi_tree(&b.if_true),
                if_false: b.if_false.as_ref().map(extract_bi_tree),
            })
            .collect(),
    }
}

fn insert_intersect(
    map: &mut PgMap<SolverPkg, Range<SolverVer>>,
    pkg: SolverPkg,
    range: Range<SolverVer>,
) {
    map.entry(pkg)
        .and_modify(|prev| *prev = prev.intersection(&range))
        .or_insert(range);
}

fn eval_cond_mask(
    env: &EvalEnv,
    cond: &Cond,
    flags: &[String],
    mask: u64,
    defaults: &BTreeMap<String, bool>,
) -> bool {
    let mut assign = defaults.clone();
    for (bit, name) in flags.iter().enumerate() {
        assign.insert(name.clone(), ((mask >> bit) & 1) != 0);
    }
    cond.eval(env, &assign)
}

/// Queries `pkg-config --modversion <lib>`.
/// Returns `None` if the library (or `pkg-config`) is not available,
/// `Some(Some(ver))` if available with a parseable version, or `Some(None)` if available
/// with an unparseable version string.
fn query_pkgconfig_version(lib: &str) -> Option<Option<Version>> {
    let out = std::process::Command::new("pkg-config")
        .arg("--modversion")
        .arg(lib)
        .output()
        .ok()?;
    if !out.status.success() {
        return None;
    }
    let s = String::from_utf8_lossy(&out.stdout);
    Some(Version::parse_loose(s.trim()))
}

impl<'a> DependencyProvider<SolverPkg, SolverVer> for CabalProvider<'a> {
    fn choose_package_version<T: std::borrow::Borrow<SolverPkg>, U: std::borrow::Borrow<Range<SolverVer>>>(
        &self,
        potential_packages: impl Iterator<Item = (T, U)>,
    ) -> Result<(T, Option<SolverVer>), Box<dyn Error>> {
        // Choose the package with fewest available versions (classic fail-first PubGrub heuristic),
        // giving priority to:
        // - tier 0: unit propagation (`count == 1`),
        // - tier 1: packages whose preferred candidate is an already-installed boot package, so
        //   automatic flags with legacy defaults (such as `path`'s `os-string`, default False ->
        //   `filepath < 1.5`) do not preempt installed boot packages (`filepath-1.5`,
        //   `os-string-2.0`, `directory-1.3.9`) into unnecessary Hackage reinstalls,
        // - tier 2: root targets, their flags/branches, and their direct `build-depends` (matching
        //   cabal-install's goal ordering so e.g. a small-domain transitive leaf like
        //   `crypton-x509-system` does not preempt a direct target dependency like `tls` and force
        //   a major downgrade to a legacy incompatible branch),
        // - tier 3: remaining transitive packages, flags, and branches by smallest domain.
        let mut best: Option<((u8, usize), T, Option<SolverVer>)> = None;

        for (pkg_ref, range_ref) in potential_packages {
            let pkg = pkg_ref.borrow();
            let range = range_ref.borrow();

            let (count, chosen) = match pkg {
                SolverPkg::Root => {
                    let v = SolverVer::int(1);
                    if range.contains(&v) {
                        (1, Some(v))
                    } else {
                        (0, None)
                    }
                }
                SolverPkg::PkgVer(name) | SolverPkg::Comp(name, _) => {
                    let cands = self.candidate_versions(name);
                    let mut matching = cands.into_iter().filter(|v| range.contains(v));
                    let first = matching.next();
                    let count = if first.is_some() {
                        1 + matching.count()
                    } else {
                        0
                    };
                    (count, first)
                }
                SolverPkg::Flag {
                    pkg: pname,
                    ver,
                    flag,
                } => {
                    let default_val = self
                        .get_gpd(pname, ver)
                        .ok()
                        .flatten()
                        .and_then(|g| g.flags.into_iter().find(|f| f.name == *flag))
                        .map(|f| f.default)
                        .unwrap_or(true);
                    let order = if default_val {
                        [SolverVer::int(1), SolverVer::int(0)]
                    } else {
                        [SolverVer::int(0), SolverVer::int(1)]
                    };
                    let mut count = 0usize;
                    let mut first = None;
                    for v in order {
                        if range.contains(&v) {
                            if first.is_none() {
                                first = Some(v);
                            }
                            count += 1;
                        }
                    }
                    (count, first)
                }
                SolverPkg::Branch {
                    pkg: pname,
                    ver,
                    comp,
                    path,
                } => {
                    let tree = self
                        .simplified_comp_tree(pname, ver, comp)
                        .ok()
                        .flatten();
                    let mut flag_names = Vec::new();
                    if let Some(ref t) = tree {
                        if let Some(br) = Self::lookup_branch(t, path) {
                            br.cond.referenced_flags(&mut flag_names);
                        }
                    }
                    flag_names.truncate(5);
                    let defaults = self
                        .get_gpd(pname, ver)
                        .ok()
                        .flatten()
                        .map(|g| g.default_flags())
                        .unwrap_or_default();
                    let default_mask: u64 = flag_names.iter().enumerate().fold(0u64, |acc, (i, f)| {
                        if defaults.get(f).copied().unwrap_or(true) {
                            acc | (1u64 << i)
                        } else {
                            acc
                        }
                    });
                    let total_masks = 1u64 << flag_names.len();
                    let mut masks: Vec<u64> = (0..total_masks).collect();
                    // Sort masks by Hamming distance from `default_mask` so default flag combination is tried FIRST!
                    masks.sort_by_key(|&m| (m ^ default_mask).count_ones());
                    let mut count = 0usize;
                    let mut first = None;
                    for m in masks {
                        let v = SolverVer::int(m);
                        if range.contains(&v) {
                            if first.is_none() {
                                first = Some(v);
                            }
                            count += 1;
                        }
                    }
                    (count, first)
                }
            };

            if count == 0 {
                return Ok((pkg_ref, None));
            }
            let tier: u8 = if count == 1 {
                0
            } else if matches!(pkg, SolverPkg::PkgVer(_) | SolverPkg::Comp(_, _))
                && chosen.as_ref().is_some_and(SolverVer::is_installed)
            {
                1
            } else if self.is_direct_target_goal(pkg) {
                2
            } else {
                3
            };
            let key = (tier, count);
            if best.as_ref().is_none_or(|(bk, _, _)| key < *bk) {
                best = Some((key, pkg_ref, chosen));
                if count == 1 {
                    break;
                }
            }
        }

        let (_, pkg_ref, chosen) = best.expect("potential_packages non-empty");
        Ok((pkg_ref, chosen))
    }

    fn get_dependencies(
        &self,
        package: &SolverPkg,
        version: &SolverVer,
    ) -> Result<Dependencies<SolverPkg, SolverVer>, Box<dyn Error>> {
        let mut deps: PgMap<SolverPkg, Range<SolverVer>> = PgMap::default();

        match package {
            SolverPkg::Root => {
                for (pkg, comp, range) in &self.root_targets {
                    insert_intersect(
                        &mut deps,
                        SolverPkg::Comp(pkg.clone(), comp.clone()),
                        to_pg_range(range),
                    );
                }
                // Apply global version constraints to any package that gets pulled in via `PkgVer`?
                // Note: adding a constraint directly on Root would force that package to be installed!
                // Instead, constraints are enforced inside `PkgVer` and `Comp` below!
                Ok(Dependencies::Known(deps))
            }
            SolverPkg::PkgVer(name) => {
                if let Some(c_range) = self.ver_constraints.get(name) {
                    if !c_range.contains(version) {
                        return Ok(Dependencies::Unknown);
                    }
                }
                Ok(Dependencies::Known(deps))
            }
            SolverPkg::Comp(name, comp) => {
                // Enforce user/freeze version constraints on this package
                if let Some(c_range) = self.ver_constraints.get(name) {
                    if !c_range.contains(version) {
                        return Ok(Dependencies::Unknown);
                    }
                }
                // Pin package version globally via `PkgVer(name)`
                deps.insert(
                    SolverPkg::PkgVer(name.clone()),
                    Range::exact(version.clone()),
                );

                // Boot installed library?
                if matches!(comp, CompKey::Lib(None)) && self.is_using_installed_boot(name, version) {
                    if let Some(inst) = self.boot_by_name.get(name) {
                        for dep_id in inst.depends() {
                            if let Some(dp) = self.boot_by_id.get(&dep_id) {
                                if let Some(dv) = dp.version() {
                                    insert_intersect(
                                        &mut deps,
                                        SolverPkg::Comp(dp.name(), CompKey::Lib(None)),
                                        Range::exact(SolverVer::installed(dv)),
                                    );
                                }
                            }
                        }
                        return Ok(Dependencies::Known(deps));
                    }
                }

                // Skip external Hackage `build-type: Hooks` packages (Cabal 3.14 `SetupHooks.hs`)
                // so PubGrub selects a compatible non-Hooks version (e.g. `ghc-paths-0.1.0.12`).
                if !self.local_map.contains_key(name) {
                    if let Some(gpd) = self.get_gpd(name, &version.ver).map_err(SolverErr)? {
                        if gpd.is_hooks_build_type {
                            return Ok(Dependencies::Unknown);
                        }
                    }
                }

                let tree = match self
                    .simplified_comp_tree(name, &version.ver, comp)
                    .map_err(SolverErr)?
                {
                    Some(t) => t,
                    None => return Ok(Dependencies::Unknown),
                };

                if !tree.data.is_buildable() {
                    return Ok(Dependencies::Unknown);
                }

                if !self.check_pkgconfig_deps(&tree.data.pkgconfig_depends) {
                    return Ok(Dependencies::Unknown);
                }

                self.add_build_depends(name, &version.ver, comp, &tree.data.build_depends, &mut deps);

                // Empty version range (e.g. Hackage trustee deprecation `base < 0` or contradictory
                // constraints within a component): mark unavailable so PubGrub backtracks cleanly.
                if deps.values().any(|r| r == &Range::none()) {
                    return Ok(Dependencies::Unknown);
                }

                self.record_direct_target_deps(name, &deps);

                for (idx, _) in tree.branches.iter().enumerate() {
                    deps.insert(
                        SolverPkg::Branch {
                            pkg: name.clone(),
                            ver: version.ver.clone(),
                            comp: comp.clone(),
                            path: vec![idx as u16],
                        },
                        Range::any(),
                    );
                }

                Ok(Dependencies::Known(deps))
            }
            SolverPkg::Flag { .. } => Ok(Dependencies::Known(deps)),
            SolverPkg::Branch {
                pkg,
                ver,
                comp,
                path,
            } => {
                let Some(tree) = self
                    .simplified_comp_tree(pkg, ver, comp)
                    .map_err(SolverErr)?
                else {
                    return Ok(Dependencies::Unknown);
                };
                let Some(br) = Self::lookup_branch(&tree, path) else {
                    return Ok(Dependencies::Unknown);
                };
                let mut flag_names = Vec::new();
                br.cond.referenced_flags(&mut flag_names);
                flag_names.truncate(5);

                let mask = version.ver.numbers.first().copied().unwrap_or(0);
                // Assert each referenced flag matches its bit in `mask`!
                for (bit, fname) in flag_names.iter().enumerate() {
                    let bit_val = (mask >> bit) & 1;
                    deps.insert(
                        SolverPkg::Flag {
                            pkg: pkg.clone(),
                            ver: ver.clone(),
                            flag: fname.clone(),
                        },
                        Range::exact(SolverVer::int(bit_val)),
                    );
                }

                let defaults = self
                    .get_gpd(pkg, ver)
                    .ok()
                    .flatten()
                    .map(|g| g.default_flags())
                    .unwrap_or_default();
                let taken = eval_cond_mask(self.env, &br.cond, &flag_names, mask, &defaults);
                let chosen_subtree = if taken {
                    Some((1u16, &br.if_true))
                } else {
                    br.if_false.as_ref().map(|f| (0u16, f))
                };

                if let Some((side, sub)) = chosen_subtree {
                    if !sub.data.is_buildable() {
                        return Ok(Dependencies::Unknown);
                    }
                    if !self.check_pkgconfig_deps(&sub.data.pkgconfig_depends) {
                        return Ok(Dependencies::Unknown);
                    }
                    self.add_build_depends(pkg, ver, comp, &sub.data.build_depends, &mut deps);
                    if deps.values().any(|r| r == &Range::none()) {
                        return Ok(Dependencies::Unknown);
                    }
                    self.record_direct_target_deps(pkg, &deps);
                    for (cidx, _) in sub.branches.iter().enumerate() {
                        let mut cpath = path.clone();
                        cpath.push(side);
                        cpath.push(cidx as u16);
                        deps.insert(
                            SolverPkg::Branch {
                                pkg: pkg.clone(),
                                ver: ver.clone(),
                                comp: comp.clone(),
                                path: cpath,
                            },
                            Range::any(),
                        );
                    }
                }

                Ok(Dependencies::Known(deps))
            }
        }
    }
}

/// Runs the PubGrub CDCL solver and constructs a topologically sorted `InstallPlan` with
/// deterministic Unit IDs (including isolated resolution of `build-tool-depends` when needed).
pub fn solve_install_plan(req: &SolveRequest<'_>) -> Result<InstallPlan, String> {
    solve_install_plan_detailed(req).map_err(|f| f.message)
}

/// A failed solve: the formatted message, plus what the derivation says about the GHC API.
#[derive(Clone, Debug)]
pub struct SolveFailure {
    pub message: String,
    /// Set when the failure comes from a dependency on `ghc` / `ghci`, which hsc cannot provide.
    pub ghc_api: Option<GhcApiFailure>,
}

impl From<String> for SolveFailure {
    fn from(message: String) -> Self {
        Self { message, ghc_api: None }
    }
}

/// Like [`solve_install_plan`], but keeps the structured cause of a failure so callers can react
/// to it (e.g. `church build` dropping project-enabled test suites that need the GHC API).
pub fn solve_install_plan_detailed(req: &SolveRequest<'_>) -> Result<InstallPlan, SolveFailure> {
    solve_install_plan_with_depth(req, 0)
}

fn solve_install_plan_with_depth(
    req: &SolveRequest<'_>,
    tool_depth: u8,
) -> Result<InstallPlan, SolveFailure> {
    let provider = CabalProvider::new(req);
    let solution = resolve(&provider, SolverPkg::Root, SolverVer::int(1)).map_err(|e| {
        let mut msg = format_solver_error(&e);
        let ghc_api = match &e {
            pubgrub::error::PubGrubError::NoSolution(tree) => ghc_api_failure(tree),
            _ => None,
        };
        let missing: Vec<String> = provider
            .missing_pkgconfigs
            .borrow()
            .iter()
            .cloned()
            .collect();
        if let Some(g) = &ghc_api {
            msg = with_ghc_api_note(&msg, &g.users);
        }
        if !missing.is_empty() {
            msg.push_str(&format!(
                "\nHint: unsatisfied system pkg-config library(ies) encountered during solve: {}. \
                 Install the corresponding system -dev package or pass e.g. `--constraint=\"<pkg> -pkgconfig\"`.\n",
                missing.join(", ")
            ));
        }
        SolveFailure { message: msg, ghc_api }
    })?;

    // Extract resolved versions & flag assignments per package
    let mut pkg_versions: HashMap<String, Version> = HashMap::new();
    let mut pkg_flags: HashMap<String, BTreeMap<String, bool>> = HashMap::new();
    let mut pkg_instances: HashMap<String, SolverVer> = HashMap::new();
    let mut active_comps: Vec<(String, SolverVer, CompKey)> = Vec::new();

    for (spkg, sver) in &solution {
        match spkg {
            SolverPkg::PkgVer(p) => {
                pkg_versions.insert(p.clone(), sver.ver.clone());
                pkg_instances.insert(p.clone(), sver.clone());
            }
            SolverPkg::Comp(p, c) => {
                active_comps.push((p.clone(), sver.clone(), c.clone()));
            }
            SolverPkg::Flag { pkg, flag, .. } => {
                let val = sver.ver.numbers.first().copied().unwrap_or(0) != 0;
                pkg_flags
                    .entry(pkg.clone())
                    .or_default()
                    .insert(flag.clone(), val);
            }
            _ => {}
        }
    }

    // Complete flag maps with defaults + fixed/manual flags for every non-boot package
    for (pkg, ver) in &pkg_versions {
        if let Ok(Some(gpd)) = provider.get_gpd(pkg, ver) {
            let mut full = gpd.default_flags();
            for (k, v) in provider.fixed_flags_for(&gpd) {
                full.insert(k, v);
            }
            if let Some(solved) = pkg_flags.get(pkg) {
                for (k, &v) in solved {
                    full.insert(k.clone(), v);
                }
            }
            pkg_flags.insert(pkg.clone(), full);
        }
    }

    // Build dependency graph over active components
    let mut comp_deps: HashMap<(String, CompKey), Vec<(String, CompKey)>> = HashMap::new();
    let mut comp_tool_reqs: HashMap<(String, CompKey), Vec<(String, String, VersionRange)>> =
        HashMap::new();
    let active_set: HashSet<(String, CompKey)> = active_comps
        .iter()
        .map(|(p, _, c)| (p.clone(), c.clone()))
        .collect();

    for (pkg, ver, comp) in &active_comps {
        let mut deps = Vec::new();
        let mut tools = Vec::new();

        if matches!(comp, CompKey::Lib(None)) && provider.is_using_installed_boot(pkg, ver) {
            if let Some(inst) = provider.boot_by_name.get(pkg) {
                for dep_id in inst.depends() {
                    if let Some(dp) = provider.boot_by_id.get(&dep_id) {
                        deps.push((dp.name(), CompKey::Lib(None)));
                    }
                }
            }
        } else if let Ok(Some(gpd)) = provider.get_gpd(pkg, &ver.ver) {
            let flags = pkg_flags.get(pkg).cloned().unwrap_or_default();
            let bi: BuildInfo = match comp {
                CompKey::Lib(None) => gpd
                    .library
                    .as_ref()
                    .map(|t| t.evaluate(&req.compiler.eval_env, &flags).build_info)
                    .unwrap_or_default(),
                CompKey::Lib(Some(sub)) => gpd
                    .sub_library(sub)
                    .map(|t| t.evaluate(&req.compiler.eval_env, &flags).build_info)
                    .unwrap_or_default(),
                CompKey::Exe(e) => gpd
                    .executable(e)
                    .map(|t| t.evaluate(&req.compiler.eval_env, &flags).build_info)
                    .unwrap_or_default(),
                CompKey::Test(t) => gpd
                    .test_suite(t)
                    .map(|t| t.evaluate(&req.compiler.eval_env, &flags).build_info)
                    .unwrap_or_default(),
                CompKey::Bench(b) => gpd
                    .benchmark(b)
                    .map(|t| t.evaluate(&req.compiler.eval_env, &flags).build_info)
                    .unwrap_or_default(),
            };
            let allow_unqualified_sublib = !gpd.sub_libraries.is_empty()
                && gpd
                    .spec_version
                    .as_ref()
                    .is_none_or(|sv| *sv < Version::new(vec![3, 4]));
            for d in &bi.build_depends {
                if d.sublibs.is_empty() {
                    let target = if allow_unqualified_sublib
                        && d.package != *pkg
                        && gpd.sub_library(&d.package).is_some()
                    {
                        (pkg.clone(), CompKey::Lib(Some(d.package.clone())))
                    } else {
                        (d.package.clone(), CompKey::Lib(None))
                    };
                    if !(target.0 == *pkg && target.1 == *comp)
                        && active_set.contains(&target)
                        && !deps.contains(&target)
                    {
                        deps.push(target);
                    }
                } else {
                    for sub in &d.sublibs {
                        let sub_c = if sub.is_empty() {
                            CompKey::Lib(None)
                        } else {
                            CompKey::Lib(Some(sub.clone()))
                        };
                        let target = (d.package.clone(), sub_c);
                        if !(d.package == *pkg && target.1 == *comp)
                            && active_set.contains(&target)
                            && !deps.contains(&target)
                        {
                            deps.push(target);
                        }
                    }
                }
            }
            for td in bi.build_tool_depends.iter().chain(bi.build_tools.iter()) {
                // `hsc2hs` is always provided by sibling `hsc-hsc2hs`
                if td.exe == "hsc2hs" {
                    continue;
                }
                tools.push((td.package.clone(), td.exe.clone(), td.range.clone()));
            }
        }
        comp_deps.insert((pkg.clone(), comp.clone()), deps);
        if !tools.is_empty() {
            comp_tool_reqs.insert((pkg.clone(), comp.clone()), tools);
        }
    }

    // Topological sort of active components (dependencies and in-plan build tools before dependents)
    let mut topo_edges = comp_deps.clone();
    for (key, tools) in &comp_tool_reqs {
        let entry = topo_edges.entry(key.clone()).or_default();
        for (tpkg, texe, _) in tools {
            let target = (tpkg.clone(), CompKey::Exe(texe.clone()));
            if target != *key && active_set.contains(&target) && !entry.contains(&target) {
                entry.push(target);
            }
        }
    }
    let mut topo: Vec<(String, CompKey)> = Vec::new();
    let mut visited: HashSet<(String, CompKey)> = HashSet::new();
    fn dfs(
        node: &(String, CompKey),
        edges: &HashMap<(String, CompKey), Vec<(String, CompKey)>>,
        visited: &mut HashSet<(String, CompKey)>,
        topo: &mut Vec<(String, CompKey)>,
    ) {
        if !visited.insert(node.clone()) {
            return;
        }
        if let Some(ds) = edges.get(node) {
            for d in ds {
                dfs(d, edges, visited, topo);
            }
        }
        topo.push(node.clone());
    }
    let mut sorted_keys: Vec<(String, CompKey)> = active_set.iter().cloned().collect();
    sorted_keys.sort();
    for k in &sorted_keys {
        dfs(k, &topo_edges, &mut visited, &mut topo);
    }

    // Solve any needed external `build-tool-depends` (like alex, happy, hspec-discover) that aren't
    // already in this plan or on PATH, in an isolated `SolveScope::Tool` pass (with bounded depth
    // so transitive tools like `tool -> Cabal-syntax -> alex` are also resolved!).
    let mut extra_units: BTreeMap<String, PlanUnit> = BTreeMap::new();
    let mut extra_order: Vec<String> = Vec::new();
    let mut tool_unit_map: HashMap<(String, String), String> = HashMap::new();

    if tool_depth < 3 {
        for tools in comp_tool_reqs.values() {
            for (tpkg, texe, trange) in tools {
                if tool_unit_map.contains_key(&(tpkg.clone(), texe.clone())) {
                    continue;
                }
                // Reuse the executable directly if it is already part of the active plan
                // (e.g. `fourmolu:test:tests` -> `build-tool-depends: fourmolu:fourmolu`).
                if active_set.contains(&(tpkg.clone(), CompKey::Exe(texe.clone()))) {
                    continue;
                }
                // Skip if tool binary is already available on PATH (fast path!)
                if crate::config::which(texe).is_some()
                    && !provider.local_map.contains_key(tpkg)
                {
                    continue;
                }
                let tool_req = SolveRequest {
                    local_packages: req.local_packages,
                    root_targets: vec![(
                        tpkg.clone(),
                        CompKey::Exe(texe.clone()),
                        trange.clone(),
                    )],
                    project: req.project,
                    compiler: req.compiler,
                    boot_db: req.boot_db,
                    index: req.index,
                    dist_dir: req.dist_dir,
                    backend: req.backend,
                    opt_level: req.opt_level,
                    extra_ghc_opts: &[],
                    scope: SolveScope::Tool,
                };
                if let Ok(tplan) = solve_install_plan_with_depth(&tool_req, tool_depth + 1) {
                    if let Some(tid) = tplan.targets.first().cloned() {
                        tool_unit_map.insert((tpkg.clone(), texe.clone()), tid);
                    }
                    for uid in tplan.order {
                        if let Some(u) = tplan.units.get(&uid) {
                            if !extra_units.contains_key(&uid) {
                                extra_units.insert(uid.clone(), u.clone());
                                extra_order.push(uid);
                            }
                        }
                    }
                }
            }
        }
    }

    // Assign deterministic Unit IDs in topological order
    let mut units = extra_units;
    let mut order = extra_order;
    let mut key_to_uid: HashMap<(String, CompKey), String> = HashMap::new();

    for key in topo {
        let (ref pkg, ref comp) = key;
        let ver = pkg_versions
            .get(pkg)
            .cloned()
            .unwrap_or_else(|| Version::new(vec![0]));
        let flags = pkg_flags.get(pkg).cloned().unwrap_or_default();

        let dep_uids: Vec<String> = comp_deps
            .get(&key)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .filter_map(|dk| key_to_uid.get(&dk).cloned())
            .collect();

        let tool_uids: Vec<String> = comp_tool_reqs
            .get(&key)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .filter_map(|(tp, te, _)| {
                let target = (tp.clone(), CompKey::Exe(te.clone()));
                if target != key {
                    if let Some(uid) = key_to_uid.get(&target) {
                        return Some(uid.clone());
                    }
                }
                tool_unit_map.get(&(tp, te)).cloned()
            })
            .collect();

        let (style, unit_id, local_dir, gpd, bin_path) = if let Some(lp) =
            provider.local_map.get(pkg)
        {
            let pkg_opts = req.project.settings_for(pkg);
            let mut all_opts = req.extra_ghc_opts.to_vec();
            all_opts.extend(pkg_opts.ghc_options);
            let uid = normalize_sublib_unit_id(
                compute_unit_id(&UnitHashInput {
                    pkg_name: pkg,
                    version: &ver.to_string(),
                    comp_kind: comp.kind_str(),
                    comp_name: comp.name_opt(),
                    source_digest: &lp.cabal_hash,
                    flags: &flags,
                    dep_unit_ids: &dep_uids,
                    tool_unit_ids: &tool_uids,
                    compiler: req.compiler,
                    backend: req.backend,
                    opt_level: req.opt_level,
                    extra_ghc_opts: &all_opts,
                }),
                comp,
            );
            let bpath = match comp {
                CompKey::Exe(e) | CompKey::Test(e) | CompKey::Bench(e) => {
                    let bdir = InstallPlan::local_comp_build_dir(
                        req.dist_dir,
                        req.compiler,
                        pkg,
                        &ver,
                        comp,
                    );
                    Some(bdir.join("build").join(e).join(e))
                }
                CompKey::Lib(_) => None,
            };
            (
                UnitStyle::Local,
                uid,
                Some(lp.dir.clone()),
                Some(lp.gpd.clone()),
                bpath,
            )
        } else if matches!(comp, CompKey::Lib(None))
            && pkg_instances.get(pkg).is_some_and(|v| provider.is_using_installed_boot(pkg, v))
        {
            let inst = provider.boot_by_name.get(pkg).unwrap();
            (UnitStyle::PreExisting, inst.id(), None, None, None)
        } else {
            // Hackage store package
            let gpd = provider.get_gpd(pkg, &ver)?.ok_or_else(|| {
                format!("internal solver error: missing GPD for {pkg}-{ver}")
            })?;
            let tarball_sha = req
                .index
                .and_then(|idx| idx.version_entry(pkg, &ver))
                .and_then(|ve| ve.tarball_sha256.clone())
                .unwrap_or_default();
            let cabal_sha = req
                .index
                .and_then(|idx| idx.read_cabal_bytes(pkg, &ver).ok())
                .map(|b| sha256_bytes(&b))
                .unwrap_or_default();
            let src_digest = format!("{tarball_sha}:{cabal_sha}");
            let pkg_opts = req.project.settings_for(pkg);
            let mut all_opts = req.extra_ghc_opts.to_vec();
            all_opts.extend(pkg_opts.ghc_options);
            let uid = normalize_sublib_unit_id(
                compute_unit_id(&UnitHashInput {
                    pkg_name: pkg,
                    version: &ver.to_string(),
                    comp_kind: comp.kind_str(),
                    comp_name: comp.name_opt(),
                    source_digest: &src_digest,
                    flags: &flags,
                    dep_unit_ids: &dep_uids,
                    tool_unit_ids: &tool_uids,
                    compiler: req.compiler,
                    backend: req.backend,
                    opt_level: req.opt_level,
                    extra_ghc_opts: &all_opts,
                }),
                comp,
            );
            (UnitStyle::Store, uid, None, Some(gpd), None)
        };

        key_to_uid.insert(key.clone(), unit_id.clone());
        if !units.contains_key(&unit_id) {
            units.insert(
                unit_id.clone(),
                PlanUnit {
                    unit_id: unit_id.clone(),
                    pkg_name: pkg.clone(),
                    version: ver,
                    comp: comp.clone(),
                    style,
                    local_dir,
                    gpd,
                    flags,
                    depends: dep_uids,
                    tool_depends: tool_uids,
                    bin_path,
                },
            );
            order.push(unit_id);
        }
    }

    let targets: Vec<String> = req
        .root_targets
        .iter()
        .filter_map(|(p, c, _)| key_to_uid.get(&(p.clone(), c.clone())).cloned())
        .collect();

    Ok(InstallPlan {
        compiler: req.compiler.clone(),
        units,
        order,
        targets,
    })
}

/// Ensures named sublibrary unit IDs end with their 16-char hex hash (`<pkg>-<ver>-<sublib>-<hex16>`)
/// rather than `-<sublib>`, so ABI hashes derived from the trailing 16 characters are always valid hex
/// for Cabal `Custom` Setup `ghc-pkg dump` parsing (avoiding `[Cabal-9076]`).
fn normalize_sublib_unit_id(uid: String, comp: &CompKey) -> String {
    if let CompKey::Lib(Some(sub)) = comp {
        let suffix = format!("-{sub}");
        if let Some(prefix_and_hash) = uid.strip_suffix(&suffix) {
            if let Some((prefix, hash)) = prefix_and_hash.rsplit_once('-') {
                if hash.len() == 16 && hash.bytes().all(|b| b.is_ascii_hexdigit()) {
                    return format!("{prefix}-{sub}-{hash}");
                }
            }
        }
    }
    uid
}

