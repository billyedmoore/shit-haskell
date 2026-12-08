//! Interactive and scriptable `church repl` backed by `hsc --runghc` with the solved
//! project package databases, library closure, and target exposed modules in scope.

use crate::build::hsc_driver::write_ghc_environment_file;
use crate::config::{CompilerInfo, CHURCH_TAGLINE};
use crate::pkgdb::PackageStack;
use crate::solver::plan::{InstallPlan, UnitStyle};
use crate::solver::provider::CompKey;
use crate::store::Store;
use crate::syntax::project::ProjectConfig;
use std::collections::{BTreeSet, VecDeque};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Traverses only the main target dependency closure (`u.depends`, never `tool_depends`)
/// and returns library Unit IDs suitable for `.ghc.environment`, `church exec`, and `church repl`.
pub fn main_library_closure(plan: &InstallPlan) -> Vec<String> {
    let mut visited: BTreeSet<String> = BTreeSet::new();
    let mut queue: VecDeque<String> = VecDeque::new();
    for tid in &plan.targets {
        if visited.insert(tid.clone()) {
            queue.push_back(tid.clone());
        }
    }
    while let Some(uid) = queue.pop_front() {
        if let Some(u) = plan.units.get(&uid) {
            for dep in &u.depends {
                if visited.insert(dep.clone()) {
                    queue.push_back(dep.clone());
                }
            }
        }
    }

    // Preserve deterministic topological order where available; only expose libraries.
    let mut out = Vec::new();
    let mut seen = BTreeSet::new();
    for uid in &plan.order {
        if visited.contains(uid) {
            if let Some(u) = plan.units.get(uid) {
                if matches!(u.comp, CompKey::Lib(_)) && seen.insert(uid.clone()) {
                    out.push(uid.clone());
                }
            }
        }
    }
    for uid in visited {
        if let Some(u) = plan.units.get(&uid) {
            if matches!(u.comp, CompKey::Lib(_)) && seen.insert(uid.clone()) {
                out.push(uid);
            }
        }
    }
    out
}

/// Interactive REPL session state (imports, `let` bindings, extensions).
#[derive(Clone, Debug, Default)]
pub struct ReplSession {
    pub auto_modules: Vec<String>,
    pub user_imports: Vec<String>,
    pub decls: Vec<String>,
    pub extensions: Vec<String>,
    pub default_language: Option<String>,
}

/// Action resulting from parsing a single REPL input line.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ReplAction {
    Continue,
    Quit,
    Eval(String),
}

impl ReplSession {
    /// Applies a single input line to the session and returns the action to take.
    pub fn handle_line(&mut self, raw: &str) -> ReplAction {
        let line = raw.trim();
        if line.is_empty() || line.starts_with("--") {
            return ReplAction::Continue;
        }
        if line == ":q" || line == ":quit" {
            return ReplAction::Quit;
        }
        if line == ":h" || line == ":help" || line == ":?" {
            eprintln!("CHURCH REPL commands:");
            eprintln!("  <expr>          Evaluate a pure or IO Haskell expression");
            eprintln!("  import <Mod>    Import a module into the session");
            eprintln!("  :m +<Mod> ...   Add module(s) to scope (:m -<Mod> to remove)");
            eprintln!("  let <binding>   Add a top-level declaration to the session");
            eprintln!("  :set -X<Ext>    Enable a language extension");
            eprintln!("  :show imports   Display active session imports");
            eprintln!("  :q | :quit      Exit the REPL");
            return ReplAction::Continue;
        }
        if line == ":show imports" {
            for m in &self.auto_modules {
                println!("import {m}  -- (project)");
            }
            for imp in &self.user_imports {
                println!("{imp}");
            }
            return ReplAction::Continue;
        }
        if let Some(rest) = line
            .strip_prefix(":module")
            .or_else(|| line.strip_prefix(":m"))
            .filter(|r| r.is_empty() || r.starts_with(char::is_whitespace))
        {
            let tokens: Vec<&str> = rest.split_whitespace().collect();
            if tokens.is_empty() {
                self.auto_modules.clear();
                self.user_imports.clear();
            } else {
                for tok in tokens {
                    if let Some(m) = tok.strip_prefix('+') {
                        let imp = format!("import {m}");
                        if !self.user_imports.contains(&imp) {
                            self.user_imports.push(imp);
                        }
                    } else if let Some(m) = tok.strip_prefix('-') {
                        self.auto_modules.retain(|x| x != m);
                        self.user_imports.retain(|x| x != &format!("import {m}"));
                    } else {
                        let imp = format!("import {tok}");
                        if !self.user_imports.contains(&imp) {
                            self.user_imports.push(imp);
                        }
                    }
                }
            }
            return ReplAction::Continue;
        }
        if let Some(rest) = line.strip_prefix(":set ") {
            for tok in rest.split_whitespace() {
                if let Some(ext) = tok.strip_prefix("-X") {
                    if !ext.is_empty() && !self.extensions.iter().any(|e| e == ext) {
                        self.extensions.push(ext.to_string());
                    }
                }
            }
            return ReplAction::Continue;
        }
        if line.starts_with("import ") {
            if !self.user_imports.iter().any(|x| x == line) {
                self.user_imports.push(line.to_string());
            }
            return ReplAction::Continue;
        }
        if let Some(binding) = line.strip_prefix("let ") {
            let trimmed = binding.trim();
            if !trimmed.is_empty() {
                self.decls.push(trimmed.to_string());
            }
            return ReplAction::Continue;
        }
        ReplAction::Eval(line.to_string())
    }

    /// Renders a self-contained `Main` module evaluating `expr` in `mode`.
    pub fn render_eval_module(&self, expr: &str, mode: EvalMode) -> String {
        let mut out = String::new();
        for ext in &self.extensions {
            out.push_str(&format!("{{-# LANGUAGE {ext} #-}}\n"));
        }
        out.push_str("{-# OPTIONS_GHC -w #-}\n");
        out.push_str("module Main (main) where\n\n");
        out.push_str("import qualified Prelude as ChurchPrelude__\n");
        out.push_str("import Prelude\n");
        for m in &self.auto_modules {
            out.push_str(&format!("import qualified {m}\n"));
            // Also import unqualified for convenient interactive evaluation when few modules exist
            if self.auto_modules.len() <= 12 {
                out.push_str(&format!("import {m}\n"));
            }
        }
        for imp in &self.user_imports {
            out.push_str(imp);
            out.push('\n');
        }
        out.push('\n');
        for d in &self.decls {
            out.push_str(d);
            out.push('\n');
        }
        if !self.decls.is_empty() {
            out.push('\n');
        }
        out.push_str("main :: ChurchPrelude__.IO ()\n");
        match mode {
            EvalMode::PurePrint => {
                out.push_str(&format!("main = ChurchPrelude__.print ({expr})\n"));
            }
            EvalMode::IoUnit => {
                out.push_str(&format!("main = ({expr})\n"));
            }
            EvalMode::IoPrint => {
                out.push_str(&format!(
                    "main = ({expr}) ChurchPrelude__.>>= ChurchPrelude__.print\n"
                ));
            }
        }
        out
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum EvalMode {
    PurePrint,
    IoUnit,
    IoPrint,
}

#[allow(clippy::too_many_arguments)]
pub fn run_repl(
    plan: &InstallPlan,
    project: &ProjectConfig,
    compiler: &CompilerInfo,
    store: &Store,
    boot_db: &PackageStack,
    dist_dir: &Path,
    local_pkg_db: &Path,
    extra_ghc_opts: &[String],
) -> Result<i32, String> {
    let mut lib_uids = main_library_closure(plan);
    // Ensure `base` is always available even in an empty/non-project REPL session.
    if !lib_uids.iter().any(|u| u.starts_with("base-")) {
        if let Some(base) = boot_db.by_name("base").into_iter().next() {
            lib_uids.push(base.id());
        }
    }

    let mut dbs: Vec<PathBuf> = Vec::new();
    for db in &project.extra_package_dbs {
        if db.exists() {
            dbs.push(db.clone());
        }
    }
    if store.package_db.is_dir() {
        dbs.push(store.package_db.clone());
    }
    if local_pkg_db.is_dir() {
        dbs.push(local_pkg_db.to_path_buf());
    }

    let env_file = dist_dir.join("cache").join("church.repl.environment");
    write_ghc_environment_file(&env_file, &dbs, &lib_uids)?;

    // Gather exposed modules and default extensions from target local libraries
    let mut session = ReplSession::default();
    for tid in &plan.targets {
        if let Some(u) = plan.units.get(tid) {
            if u.style == UnitStyle::Local && matches!(u.comp, CompKey::Lib(None)) {
                if let Some(ref gpd) = u.gpd {
                    if let Some(ref lib_tree) = gpd.library {
                        let lib = lib_tree.evaluate(&compiler.eval_env, &u.flags);
                        for m in lib.exposed_modules {
                            if !session.auto_modules.contains(&m) {
                                session.auto_modules.push(m);
                            }
                        }
                        for ext in lib.build_info.default_extensions {
                            if !ext.is_empty() && !session.extensions.contains(&ext) {
                                session.extensions.push(ext);
                            }
                        }
                        if session.default_language.is_none() {
                            session.default_language = lib.build_info.default_language;
                        }
                    }
                }
            }
        }
    }

    // Build shared GHC package args for `hsc --runghc`
    let mut pkg_args: Vec<String> = vec![
        "-package-env=-".into(),
        "-clear-package-db".into(),
        "-global-package-db".into(),
    ];
    for db in &dbs {
        pkg_args.push("-package-db".into());
        pkg_args.push(db.display().to_string());
    }
    pkg_args.push("-hide-all-packages".into());
    for uid in &lib_uids {
        pkg_args.push("-package-id".into());
        pkg_args.push(uid.clone());
    }
    // As cabal: no `default-language` means Haskell98.
    pkg_args.push(format!("-X{}", session.default_language.as_deref().unwrap_or("Haskell98")));
    for opt in extra_ghc_opts {
        pkg_args.push(opt.clone());
    }

    // Collect local datadir env vars so `Paths_<pkg>.getDataDir` works inside REPL
    let mut datadir_envs: Vec<(String, PathBuf)> = Vec::new();
    for u in plan.units.values() {
        if let (Some(ld), Some(gpd)) = (&u.local_dir, &u.gpd) {
            let ddir = if gpd.data_dir.is_empty() {
                ld.clone()
            } else {
                ld.join(&gpd.data_dir)
            };
            datadir_envs.push((
                format!("{}_datadir", crate::build::codegen::pkg_ident(&gpd.name)),
                ddir,
            ));
        }
    }

    let repl_dir = dist_dir.join("cache").join("repl");
    std::fs::create_dir_all(&repl_dir)
        .map_err(|e| format!("{}: {e}", repl_dir.display()))?;

    eprintln!(
        "{CHURCH_TAGLINE} — interactive repl (hsc {}, type :q to quit)",
        compiler.hsc_version
    );
    if !session.auto_modules.is_empty() {
        eprintln!("Loaded modules: {}", session.auto_modules.join(", "));
    }

    let stdin = std::io::stdin();
    let mut stdout = std::io::stdout();
    let mut line = String::new();
    let mut eval_idx = 0usize;

    loop {
        print!("church> ");
        let _ = stdout.flush();
        line.clear();
        match stdin.read_line(&mut line) {
            Ok(0) => break,
            Ok(_) => match session.handle_line(&line) {
                ReplAction::Continue => continue,
                ReplAction::Quit => break,
                ReplAction::Eval(expr) => {
                    eval_idx += 1;
                    eval_expr(
                        compiler,
                        &repl_dir,
                        eval_idx,
                        &session,
                        &expr,
                        &pkg_args,
                        &env_file,
                        &datadir_envs,
                    );
                }
            },
            Err(_) => break,
        }
    }

    Ok(0)
}

#[allow(clippy::too_many_arguments)]
fn eval_expr(
    compiler: &CompilerInfo,
    repl_dir: &Path,
    eval_idx: usize,
    session: &ReplSession,
    expr: &str,
    pkg_args: &[String],
    env_file: &Path,
    datadir_envs: &[(String, PathBuf)],
) {
    let file = repl_dir.join(format!("ReplEval_{}_{}.hs", std::process::id(), eval_idx));

    let run_mode = |mode: EvalMode| -> Result<std::process::Output, String> {
        let src = session.render_eval_module(expr, mode);
        std::fs::write(&file, src).map_err(|e| format!("{}: {e}", file.display()))?;
        let mut cmd = Command::new(&compiler.hsc_bin);
        cmd.arg("--runghc");
        for a in pkg_args {
            cmd.arg(format!("--ghc-arg={a}"));
        }
        cmd.arg(&file);
        cmd.env("GHC_ENVIRONMENT", env_file);
        for (k, v) in datadir_envs {
            cmd.env(k, v);
        }
        cmd.output()
            .map_err(|e| format!("failed to run hsc --runghc: {e}"))
    };

    match run_mode(EvalMode::PurePrint) {
        Ok(out) if out.status.success() => {
            let _ = std::io::stdout().write_all(&out.stdout);
            let _ = std::io::stderr().write_all(&out.stderr);
        }
        Ok(out) => {
            let err_text = String::from_utf8_lossy(&out.stderr);
            if err_text.contains("IO") {
                // Retry as IO () first, then IO a >>= print
                if let Ok(io_out) = run_mode(EvalMode::IoUnit) {
                    if io_out.status.success() {
                        let _ = std::io::stdout().write_all(&io_out.stdout);
                        let _ = std::io::stderr().write_all(&io_out.stderr);
                        let _ = std::fs::remove_file(&file);
                        return;
                    }
                }
                if let Ok(iop_out) = run_mode(EvalMode::IoPrint) {
                    if iop_out.status.success() {
                        let _ = std::io::stdout().write_all(&iop_out.stdout);
                        let _ = std::io::stderr().write_all(&iop_out.stderr);
                        let _ = std::fs::remove_file(&file);
                        return;
                    }
                }
            }
            let _ = std::io::stdout().write_all(&out.stdout);
            let _ = std::io::stderr().write_all(&out.stderr);
        }
        Err(e) => eprintln!("repl error: {e}"),
    }

    let _ = std::fs::remove_file(&file);
}
