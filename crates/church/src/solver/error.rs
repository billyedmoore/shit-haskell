//! Human-readable Cabal-style dependency conflict formatting for PubGrub derivations.

use crate::solver::provider::{CompKey, SolverPkg, SolverVer};
use pubgrub::error::PubGrubError;
use pubgrub::report::{DefaultStringReporter, Reporter};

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
