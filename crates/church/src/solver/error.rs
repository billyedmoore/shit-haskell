//! Human-readable Cabal-style dependency conflict formatting for PubGrub derivations.

use crate::solver::provider::{CompKey, SolverPkg, SolverVer};
use pubgrub::error::PubGrubError;
use pubgrub::report::{DefaultStringReporter, DerivationTree, External, Reporter};
use std::collections::BTreeSet;

/// Formats a PubGrub resolution error into an actionable, Cabal-style diagnostic message.
pub fn format_solver_error(err: &PubGrubError<SolverPkg, SolverVer>) -> String {
    match err {
        PubGrubError::NoSolution(tree) => {
            let raw = DefaultStringReporter::report(tree);
            let mut out = String::from("church: Could not resolve dependencies:\n");
            out.push_str(&raw);
            // Provide actionable hints for common GHC 9.12 / boot package bound mismatches.
            if raw.contains("base") {
                out.push_str(
                    "\nHint: `base` is pinned to hsc's installed boot version. \
                     Try adding `allow-newer: base` (or `--allow-newer=base`).\n",
                );
            } else if raw.contains("ghc-prim") {
                out.push_str(
                    "\nHint: Try adding `allow-newer: ghc-prim` (or `--allow-newer=ghc-prim`).\n",
                );
            }
            out
        }
        PubGrubError::ErrorChoosingPackageVersion(e) => {
            format!("church: solver version selection error: {e}")
        }
        PubGrubError::ErrorRetrievingDependencies {
            package,
            version,
            source,
        } => {
            format!("church: failed to read dependencies for {package} {version}: {source}")
        }
        PubGrubError::DependencyOnTheEmptySet {
            package,
            version,
            dependent,
        } => {
            format!(
                "church: {package}-{version} has unsatisfiable empty dependency range on {dependent}"
            )
        }
        PubGrubError::SelfDependency { package, version } => {
            format!("church: cyclic self-dependency in {package}-{version}")
        }
        PubGrubError::ErrorInShouldCancel(e) => {
            format!("church: solver aborted: {e}")
        }
        PubGrubError::Failure(msg) => {
            format!("church: solver failure: {msg}")
        }
    }
}

pub fn describe_comp(comp: &CompKey) -> String {
    match comp {
        CompKey::Lib(None) => "lib".into(),
        CompKey::Lib(Some(s)) => format!("lib:{s}"),
        CompKey::Exe(e) => format!("exe:{e}"),
        CompKey::Test(t) => format!("test:{t}"),
        CompKey::Bench(b) => format!("bench:{b}"),
    }
}

/// What a failed solve's derivation says about the GHC API (`ghc` / `ghci`).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct GhcApiFailure {
    /// Packages in the failing derivation that depend on a GHC API package.
    pub users: Vec<String>,
    /// Root targets (`<project>` dependencies) that appear in the failing derivation.
    pub root_components: Vec<(String, CompKey)>,
}

fn solver_pkg_name(p: &SolverPkg) -> Option<&str> {
    match p {
        SolverPkg::Root => None,
        SolverPkg::PkgVer(n) | SolverPkg::Comp(n, _) => Some(n),
        SolverPkg::Flag { pkg, .. } | SolverPkg::Branch { pkg, .. } => Some(pkg),
    }
}

fn is_ghc_api(p: &SolverPkg) -> bool {
    solver_pkg_name(p).is_some_and(|n| crate::solver::provider::GHC_API_PACKAGES.contains(&n))
}

/// Walks a PubGrub derivation tree. Returns `Some` when the failure rests on a GHC API package
/// having no usable version (`External::NoVersions`), whatever wording the report would use
/// ("no version of ghc in ..." for a bounded range, "no available version for ghc" for any).
pub fn ghc_api_failure(tree: &DerivationTree<SolverPkg, SolverVer>) -> Option<GhcApiFailure> {
    fn walk(
        t: &DerivationTree<SolverPkg, SolverVer>,
        found: &mut bool,
        users: &mut BTreeSet<String>,
        roots: &mut Vec<(String, CompKey)>,
    ) {
        match t {
            DerivationTree::External(External::NoVersions(p, _)) => {
                if is_ghc_api(p) {
                    *found = true;
                }
            }
            DerivationTree::External(External::FromDependencyOf(a, _, b, _)) => {
                if is_ghc_api(b) && !is_ghc_api(a) {
                    if let Some(n) = solver_pkg_name(a) {
                        users.insert(n.to_string());
                    }
                }
                if let (SolverPkg::Root, SolverPkg::Comp(n, c)) = (a, b) {
                    if !roots.iter().any(|(rn, rc)| rn == n && rc == c) {
                        roots.push((n.clone(), c.clone()));
                    }
                }
            }
            DerivationTree::External(External::NotRoot(..))
            | DerivationTree::External(External::UnavailableDependencies(..)) => {}
            DerivationTree::Derived(d) => {
                walk(&d.cause1, found, users, roots);
                walk(&d.cause2, found, users, roots);
            }
        }
    }
    let mut found = false;
    let mut users = BTreeSet::new();
    let mut roots = Vec::new();
    walk(tree, &mut found, &mut users, &mut roots);
    found.then(|| GhcApiFailure {
        users: users.into_iter().collect(),
        root_components: roots,
    })
}

/// Puts a short, plain explanation in front of a solver report whose root cause is a dependency
/// on the GHC API, naming the packages (from the failing derivation) that asked for it.
pub fn with_ghc_api_note(report: &str, users: &[String]) -> String {
    let who = if users.is_empty() {
        "some dependencies need it".to_string()
    } else {
        format!("these packages need it: {}", users.join(", "))
    };
    let note = format!(
        "church: the GHC API (`ghc` library) is not available with hsc, and {who}.\n\
         They cannot be built with church; drop the components that use them \
         (e.g. a `doctest` or `inspection-testing` test suite) or use a different dependency.\n\n"
    );
    match report.split_once('\n') {
        Some((first, rest)) => format!("{first}\n{note}{rest}"),
        None => format!("{note}{report}"),
    }
}
