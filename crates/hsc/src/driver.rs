//! The driver: finds and loads modules, runs the renamer and type checker over them in
//! dependency order, and assembles the program's Core.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::path::{Path, PathBuf};

use crate::core::TopBind;
use crate::rename::iface::Iface;
use crate::syntax::ast::{Decl, Loc, Module};
use crate::syntax::extensions::Extensions;
use crate::tc::Checker;

pub struct Driver {
    /// The directories of the program's own modules (`-i`), searched first.
    pub search: Vec<PathBuf>,
    /// The import directories of the visible packages: each holds a module's source, or the
    /// interface file that names its source (see `Iface pointer` in `write_interface`).
    pub pkg_dirs: Vec<PathBuf>,
    pub ifaces: BTreeMap<String, Iface>,
    pub checker: Checker,
    pub binds: Vec<TopBind>,
    loaded: BTreeSet<String>,
    loading: Vec<String>,
    /// Modules imported through `{-# SOURCE #-}`, known so far by their `.hs-boot` file.
    booted: BTreeSet<String>,
    /// The flags of the program's own modules.
    flags: Vec<String>,
    /// Every module loaded: its name, source file, and whether it is one of the program's own.
    pub sources: Vec<(String, PathBuf, bool)>,
    /// Explicit home targets need not use the module's name as their file name.
    pub(crate) home_targets: HashMap<String, PathBuf>,
    pub(crate) entry_module: String,
    pub(crate) entry_name: String,
    /// The C sources of the packages the program uses, with the C compiler's flags for each.
    pub c_sources: Vec<(PathBuf, Vec<String>)>,
    /// The shared C include directories (`-I...`) of every package module loaded (for capi wrappers).
    pub c_flags: Vec<String>,
    /// The objects and archives named on the command line (a build tool's compiled C sources):
    /// linked with the program, and callable by its splices, as in GHC.
    pub objects: Vec<PathBuf>,
    /// Linker options (`-l`, `-L`, `-optl`) passed on the command line for the current component:
    /// linked with the program and available during Template Haskell splices.
    pub link_opts: Vec<String>,
    /// Per-primitive C compiler flags (`-I`, `-D`, `-U`, `-cc-option=`) recorded from the module
    /// that declared each `capi:` primitive (keyed without leading `!` safety markers).
    pub capi_prim_flags: HashMap<String, Vec<String>>,
    /// The key of each module loaded (see `cache_key`).
    keys: HashMap<String, String>,
    /// Imports observed when a boot interface was checked. SOURCE edges are also
    /// revalidated against their current boot/full context when the key is used.
    boot_deps: HashMap<String, Vec<String>>,
    /// Direct dependencies of each loaded module (and `{boot}M` for booted modules), matching
    /// `EntryMeta::deps`. Used to compute each module's transitive import closure for
    /// module-scoped instance isolation.
    module_deps: HashMap<String, Vec<String>>,
    /// Modules a package-qualified import names that the plain name would not find (such as a
    /// module importing its namesake from another package): the internal name each is loaded
    /// under, with its real name and the package directory it is in.
    renamed: BTreeMap<String, (String, PathBuf)>,
    /// Per-package direct dependency import directories (`pkg_dir -> dep_dirs`).
    pkg_deps: HashMap<PathBuf, Vec<PathBuf>>,
    /// Modules hidden by an installed package (`(pkg_dir, module_name)`): visible to the package's
    /// own modules, but not to home modules or other packages.
    pkg_hidden: std::collections::HashSet<(PathBuf, String)>,
    /// Uncolliding hidden modules kept under their real module name, scoped strictly to their
    /// owning package directory (`module_name -> owning_pkg_dir`). Never exposed via `find_module`.
    hidden_owners: BTreeMap<String, PathBuf>,
    /// Serialised Template Haskell splice outputs recorded while compiling home modules, so
    /// `write_interface` can store them in `.hi` and downstream builds can replay them without
    /// re-running compile-time IO.
    pub recorded_splices: HashMap<String, Vec<(char, String)>>,
    /// Global names referenced inside Template Haskell splices before expansion (populated only when `-Wunused-*` is active).
    splice_refs: HashMap<String, Vec<(crate::syntax::ast::QName, bool)>>,
    /// Source locations of expanded TH/QQ splices per module, used to suppress pattern-match
    /// warnings on synthesized code (matching GHC's `Generated` origin).
    splice_locs: HashMap<String, std::collections::BTreeSet<crate::syntax::ast::Loc>>,
    /// Incremental global rename tables (fixities, NoFieldSelectors, pattern synonyms) kept in
    /// sync with `ifaces` so renaming each module avoids O(M) cloning.
    rename_index: crate::rename::RenameIndex,
    /// Memoized `find_in_package_dir` lookups `(pkg_dir, stem) -> Option<Found>`.
    pkg_find_cache: std::cell::RefCell<crate::fx::FxHashMap<(PathBuf, String), Option<Found>>>,
    /// Cached `ghc-internal` import directory (computed once in `Driver::new`).
    wired_dir_cache: Option<PathBuf>,
    /// Preprocessed source texts keyed by canonicalized path, reused by `write_interface`.
    pub preprocessed: HashMap<PathBuf, String>,
    /// Deferred module Core payloads (cached `.core` files decoded lazily in parallel, interleaved
    /// with freshly compiled modules to preserve exact binding order).
    pending_core: Vec<PendingCore>,
    /// Host module declaration-group scope active while compiling an expression splice module,
    /// so quotations and name quotes inside the splice can resolve same-module declarations.
    host_quote_scope: Option<crate::rename::HostQuoteScope>,
}

enum PendingCore {
    Cached { path: PathBuf, boot_replace: bool },
    Inline(Vec<TopBind>),
}

/// Where a module was found: its source, the flags it is compiled with, and whether it is one of
/// the program's own modules (found in a `-i` directory).
#[derive(Clone)]
pub struct Found {
    pub path: PathBuf,
    pub flags: Vec<String>,
    pub home: bool,
    /// The package import directory it was found in (an interface's source may be elsewhere: a
    /// copy of the text the interface holds).
    pub pkg_dir: Option<PathBuf>,
}

/// The import directories of the packages in the global database (every one is exposed).
pub fn default_package_dirs() -> Vec<PathBuf> {
    let mut dirs = Vec::new();
    if let Ok(db) = crate::pkg::Db::load(&crate::pkg::global_db_path()) {
        for p in &db.packages {
            for d in p.list("import-dirs") {
                let d = PathBuf::from(d);
                if !dirs.contains(&d) {
                    dirs.push(d);
                }
            }
        }
    }
    dirs
}

/// The flags of a package's modules found by source in an import directory: its
/// `hsc-package.flags` file, one flag per line; relative `-I` paths are relative to the directory.
pub fn package_flags(dir: &Path) -> Vec<String> {
    let Ok(text) = std::fs::read_to_string(dir.join("hsc-package.flags")) else { return Vec::new() };
    text.lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .map(|l| {
            if let Some(rel) = l.strip_prefix("-I").filter(|r| !Path::new(r).is_absolute()) {
                return format!("-I{}", dir.join(rel).display());
            }
            if let Some(rel) = l.strip_prefix("-c-source=").filter(|r| !Path::new(r).is_absolute()) {
                return format!("-c-source={}", dir.join(rel).display());
            }
            l.to_string()
        })
        .collect()
}

/// Compile-time accounting for `HSC_TIME=1`: the time spent in each phase, printed at exit.
pub mod timing {
    use std::sync::Mutex;
    use std::time::{Duration, Instant};

    static TOTALS: Mutex<Vec<(&'static str, Duration)>> = Mutex::new(Vec::new());

    /// An operation's elapsed time, including early returns. Nested operations have inclusive
    /// totals, so the reported phases need not add up to the wall-clock total.
    pub struct Scope(Option<(&'static str, Instant)>);

    pub fn scope(phase: &'static str) -> Scope {
        Scope(enabled().then(|| (phase, Instant::now())))
    }

    impl Drop for Scope {
        fn drop(&mut self) {
            if let Some((phase, start)) = self.0 {
                add(phase, start);
            }
        }
    }

    pub fn enabled() -> bool {
        std::env::var_os("HSC_TIME").is_some()
    }

    /// Adds the time since `start` to `phase`.
    pub fn add(phase: &'static str, start: Instant) {
        if !enabled() {
            return;
        }
        let d = start.elapsed();
        let mut t = TOTALS.lock().unwrap_or_else(|e| e.into_inner());
        match t.iter_mut().find(|(p, _)| *p == phase) {
            Some((_, total)) => *total += d,
            None => t.push((phase, d)),
        }
    }

    /// Prints the totals (to stderr).
    pub fn report() {
        if !enabled() {
            return;
        }
        let t = TOTALS.lock().unwrap_or_else(|e| e.into_inner());
        for (p, d) in t.iter() {
            eprintln!("hsc time: {p:<12} {:>8.3}s", d.as_secs_f64());
        }
    }
}

/// The first line of an interface file written by hsc.
pub const IFACE_MAGIC: &str = "hsc-interface 2";

/// The flag that marks a source as already preprocessed (the text an interface carries).
pub const PREPROCESSED_FLAG: &str = "-hsc-preprocessed";

/// The flag of a reexported module of a package in scope: `-hsc-reexport=NAME=MODULE=DIR`.
pub const REEXPORT_FLAG: &str = "-hsc-reexport=";

/// A module of a dependency under another name, from Cabal's `mixins`
/// (`-hsc-mixin=Prelude=Relude=<relude's import dir>`; see `Driver::apply_mixins`).
pub const MIXIN_FLAG: &str = "-hsc-mixin=";

/// The flag recording a package's direct dependency import directory: `-hsc-pkgdep=PKG_DIR=DEP_DIR`.
pub const PKGDEP_FLAG: &str = "-hsc-pkgdep=";

/// The flag recording a package's hidden (`other-modules`) module: `-hsc-hidden=PKG_DIR=MODULE`.
pub const HIDDEN_MOD_FLAG: &str = "-hsc-hidden=";

/// The flag naming an interface module's source as its package's build was given it.
pub const SOURCE_NAME_FLAG: &str = "-hsc-source-name=";

/// The flag naming a file of pre-recorded Template Haskell splice outputs carried by an interface.
pub const SPLICES_FLAG: &str = "-hsc-splices=";

/// hsc's cache directory for `what` (under `$XDG_CACHE_HOME/hsc` or `~/.cache/hsc`).
pub fn cache_dir(what: &str) -> PathBuf {
    std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("hsc")
        .join(what)
}

/// The key of a checked module: its source's hash and the keys of the modules it imports.
fn cache_key(own_hash: &str, deps: &[(String, String)]) -> String {
    let mut text = own_hash.to_string();
    for (d, k) in deps {
        text.push_str(&format!("|{d}={k}"));
    }
    md5_hex(text.as_bytes())
}

pub(crate) fn md5_hex(bytes: &[u8]) -> String {
    let mut ctx = [0u8; 88];
    crate::interp::md5::init(&mut ctx);
    crate::interp::md5::update(&mut ctx, bytes);
    crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect()
}

/// Reads an interface file written by `write_interface`: the module's source and its flags. The
/// interface carries the module's preprocessed text (and its boot file's), since the package's
/// build directory is gone once it is installed: the text is put in a cache file named by its
/// contents, whose path is answered.
pub fn read_interface(path: &Path) -> Option<(PathBuf, Vec<String>)> {
    let _time = timing::scope("interfaces");
    let bytes = std::fs::read(path).ok()?;
    let mut pos = 0usize;
    let line = |pos: &mut usize| -> Option<String> {
        let rest = bytes.get(*pos..)?;
        let end = rest.iter().position(|&b| b == b'\n')?;
        let l = String::from_utf8_lossy(&rest[..end]).into_owned();
        *pos += end + 1;
        Some(l)
    };
    if line(&mut pos)? != IFACE_MAGIC {
        return None;
    }
    let (mut module, mut source, mut flags) = (String::new(), None, Vec::new());
    let mut name: Option<String> = None;
    let (mut text, mut boot): (Option<Vec<u8>>, Option<Vec<u8>>) = (None, None);
    let mut headers: Vec<(String, Vec<u8>)> = Vec::new();
    let mut splices: Vec<(char, Vec<u8>)> = Vec::new();
    while let Some(l) = line(&mut pos) {
        if let Some(v) = l.strip_prefix("header: ") {
            let (name, n) = v.rsplit_once(' ')?;
            let n: usize = n.parse().ok()?;
            headers.push((name.to_string(), bytes.get(pos..pos + n)?.to_vec()));
            pos += n;
            continue;
        }
        if let Some(v) = l.strip_prefix("splice: ") {
            let (kind, n) = v.split_once(' ')?;
            let kind = kind.chars().next()?;
            let n: usize = n.parse().ok()?;
            splices.push((kind, bytes.get(pos..pos + n)?.to_vec()));
            pos += n;
            continue;
        }
        if let Some(v) = l.strip_prefix("module: ") {
            module = v.to_string();
        } else if let Some(v) = l.strip_prefix("source: ") {
            source = Some(PathBuf::from(v));
        } else if let Some(v) = l.strip_prefix("name: ") {
            name = Some(v.to_string());
        } else if let Some(v) = l.strip_prefix("flag: ") {
            flags.push(v.to_string());
        } else if let Some(v) = l.strip_prefix("text: ").or_else(|| l.strip_prefix("boot: ")) {
            let n: usize = v.parse().ok()?;
            let chunk = bytes.get(pos..pos + n)?.to_vec();
            pos += n;
            if l.starts_with("text") { text = Some(chunk) } else { boot = Some(chunk) }
        }
    }
    let source = source?;
    let Some(text) = text else { return Some((source, flags)) };
    // The cached copy keeps the module's file name (so it is found as the module) and extension.
    // (A literate source's text is already its code: the copy is plain Haskell.)
    let ext = source.extension().and_then(|e| e.to_str()).map(|e| if e == "lhs" { "hs" } else { e }).unwrap_or("hs").to_string();
    let mut key = text.clone();
    key.extend_from_slice(boot.as_deref().unwrap_or_default());
    for (n, h) in &headers {
        key.extend_from_slice(n.as_bytes());
        key.extend_from_slice(h);
    }
    for (k, s) in &splices {
        key.push(*k as u8);
        key.extend_from_slice(s);
    }
    let dir = cache_dir("ifaces").join(md5_hex(&key));
    // The headers the interface carries, in an include directory of their own.
    if !headers.is_empty() {
        let inc = dir.join("%include");
        std::fs::create_dir_all(&inc).ok()?;
        for (n, h) in &headers {
            let p = inc.join(n);
            if !p.is_file() {
                let tmp = inc.join(format!("{n}.tmp{}", std::process::id()));
                std::fs::write(&tmp, h).ok()?;
                std::fs::rename(&tmp, &p).ok()?;
            }
        }
        flags.push(format!("-I{}", inc.display()));
    }
    let file = dir.join(format!("{}.{ext}", module.replace('.', "/")));
    if !file.is_file() {
        std::fs::create_dir_all(file.parent()?).ok()?;
        if let Some(b) = &boot {
            std::fs::write(file.with_extension("hs-boot"), b).ok()?;
        }
        // Written beside and renamed, for builds running at once.
        let tmp = file.with_extension(format!("tmp{}", std::process::id()));
        std::fs::write(&tmp, &text).ok()?;
        std::fs::rename(&tmp, &file).ok()?;
    }
    if !splices.is_empty() {
        let sf = file.with_extension("splices");
        if !sf.is_file() {
            std::fs::create_dir_all(sf.parent()?).ok()?;
            let mut buf = Vec::new();
            for (k, s) in &splices {
                buf.push(*k as u8);
                buf.push(b' ');
                buf.extend_from_slice(s);
                buf.push(b'\n');
            }
            let tmp = sf.with_extension(format!("splices.tmp{}", std::process::id()));
            std::fs::write(&tmp, &buf).ok()?;
            std::fs::rename(&tmp, &sf).ok()?;
        }
        flags.push(format!("{SPLICES_FLAG}{}", sf.display()));
    }
    flags.push(PREPROCESSED_FLAG.to_string());
    if let Some(n) = name {
        flags.push(format!("{SOURCE_NAME_FLAG}{n}"));
    }
    Some((file, flags))
}

/// Writes the interface file of a module of a package being built. hsc compiles programs from
/// source, so the interface holds the module's preprocessed text and the flags it is compiled
/// with (those of the preprocessor dropped). The file is left alone when it already says the same,
/// so that its time stamp shows when the module last changed.
pub fn write_interface(path: &Path, module: &str, source: &Path, name: &Path, flags: &[String]) -> Result<(), String> {
    write_interface_with_splices(path, module, source, name, flags, &[])
}

pub fn write_interface_with_splices(
    path: &Path,
    module: &str,
    source: &Path,
    name: &Path,
    flags: &[String],
    splices: &[(char, String)],
) -> Result<(), String> {
    write_interface_with_splices_cached(path, module, source, name, flags, splices, None, None)
}

pub fn write_interface_with_splices_cached(
    path: &Path,
    module: &str,
    source: &Path,
    name: &Path,
    flags: &[String],
    splices: &[(char, String)],
    pre_text: Option<&str>,
    pre_boot: Option<&str>,
) -> Result<(), String> {
    let pre = |p: &Path| -> Result<String, String> {
        let src = read_source(p).map_err(|e| format!("{}: {e}", p.display()))?;
        preprocess_if_needed(src, p, flags)
    };
    let owned_text;
    let text: &str = match pre_text {
        Some(t) => t,
        None => {
            owned_text = pre(source)?;
            &owned_text
        }
    };
    let owned_boot;
    let boot: Option<&str> = match pre_boot {
        Some(b) => Some(b),
        None => {
            let boot_path = source.with_extension("hs-boot");
            if boot_path.is_file() {
                owned_boot = pre(&boot_path)?;
                Some(&owned_boot)
            } else {
                None
            }
        }
    };
    // `name`: the source as the compiler was given it (relative to the build), which Template
    // Haskell's `location` and call stacks show, as GHC's do.
    let mut out = format!("{IFACE_MAGIC}\nmodule: {module}\nsource: {}\nname: {}\n", source.display(), name.display());
    let has_capi = text.contains("capi") || splices.iter().any(|(_, p)| p.contains("capi"));
    for f in flags {
        let cpp = f == "-cpp" || f == "-XCPP" || f.starts_with("-I") || f.starts_with("-D") || f.starts_with("-U")
            || f.starts_with("-include=") || f.starts_with("-optP") || f.starts_with("-hsc-pkgver=")
            || f.starts_with("-hsc-archive=") || f.starts_with("-hsc-lib=")
            || f.starts_with("-hsc-libdir=") || f.starts_with("-hsc-ldopt=")
            || f == "-F" || f.starts_with("-pgmF=") || f.starts_with("-optF=")
            || f.starts_with(REEXPORT_FLAG)
            || f.starts_with(PKGDEP_FLAG)
            || f.starts_with(HIDDEN_MOD_FLAG)
            || f.starts_with(SPLICES_FLAG)
            || (!has_capi && f.starts_with("-cc-option="));
        if !cpp {
            out.push_str(&format!("flag: {f}\n"));
        }
    }
    out.push_str(&format!("text: {}\n{text}", text.len()));
    if let Some(b) = boot {
        out.push_str(&format!("boot: {}\n{b}", b.len()));
    }
    for (kind, payload) in splices {
        out.push_str(&format!("splice: {kind} {}\n{payload}", payload.len()));
    }
    // A module with capi imports: the headers of its include directories go with it, since the
    // wrappers are compiled with the program, after the package's sources are gone.
    if has_capi {
        let mut seen_dirs = HashSet::new();
        for f in flags {
            let dir = f
                .strip_prefix("-I")
                .or_else(|| f.strip_prefix("-cc-option=-I"));
            let Some(dir) = dir.filter(|d| !d.is_empty()) else { continue };
            if !seen_dirs.insert(dir) {
                continue;
            }
            let Ok(entries) = std::fs::read_dir(dir) else { continue };
            let mut names: Vec<PathBuf> = entries.filter_map(|e| e.ok().map(|e| e.path())).filter(|p| p.extension().is_some_and(|x| x == "h")).collect();
            names.sort();
            for h in names {
                let (Some(name), Ok(content)) = (h.file_name().and_then(|n| n.to_str()), std::fs::read_to_string(&h)) else { continue };
                out.push_str(&format!("header: {name} {}\n{content}", content.len()));
            }
        }
    }
    if std::fs::read_to_string(path).is_ok_and(|t| t == out) {
        return Ok(());
    }
    if let Some(d) = path.parent() {
        std::fs::create_dir_all(d).map_err(|e| format!("{}: {e}", d.display()))?;
    }
    std::fs::write(path, out).map_err(|e| format!("{}: {e}", path.display()))
}

fn read_recorded_splices(path: &Path) -> Option<VecDeque<(char, String)>> {
    let text = std::fs::read_to_string(path).ok()?;
    let mut out = VecDeque::new();
    for line in text.lines() {
        let (kind, payload) = line.split_once(' ')?;
        let kind = kind.chars().next()?;
        out.push_back((kind, payload.to_string()));
    }
    Some(out)
}

/// The default library directory: `libs/` at the project root.
pub fn default_lib_dir() -> PathBuf {
    let dir = match std::env::var("HSC_LIBDIR") {
        Ok(dir) => PathBuf::from(dir),
        Err(_) => PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../libs"),
    };
    std::fs::canonicalize(&dir).unwrap_or(dir)
}

impl Driver {
    /// A driver whose own modules are in `search` and whose packages' modules are in `pkg_dirs`.
    pub fn new(search: Vec<PathBuf>, pkg_dirs: Vec<PathBuf>, flags: Vec<String>) -> Driver {
        // The built-in constructors' wrappers belong to the program, not to the first module
        // checked (whose cache entry would carry them).
        let mut checker = Checker::new();
        let builtin_binds = std::mem::take(&mut checker.out);
        let mut pkg_deps: HashMap<PathBuf, Vec<PathBuf>> = HashMap::new();
        let mut pkg_hidden: std::collections::HashSet<(PathBuf, String)> = std::collections::HashSet::new();
        for f in &flags {
            if let Some(rest) = f.strip_prefix(PKGDEP_FLAG) {
                if let Some((pdir, ddir)) = rest.split_once('=') {
                    pkg_deps.entry(PathBuf::from(pdir)).or_default().push(PathBuf::from(ddir));
                }
            } else if let Some(rest) = f.strip_prefix(HIDDEN_MOD_FLAG) {
                if let Some((pdir, m)) = rest.split_once('=') {
                    pkg_hidden.insert((PathBuf::from(pdir), m.to_string()));
                }
            }
        }
        let wired_dir_cache = pkg_dirs.iter().find(|d| Self::dir_of_package(d, "ghc-internal")).cloned();
        Driver {
            search,
            pkg_dirs,
            ifaces: BTreeMap::new(),
            checker,
            binds: builtin_binds,
            loaded: BTreeSet::new(),
            booted: BTreeSet::new(),
            loading: Vec::new(),
            flags,
            sources: Vec::new(),
            home_targets: HashMap::new(),
            entry_module: "Main".into(),
            entry_name: "main".into(),
            c_sources: Vec::new(),
            c_flags: Vec::new(),
            objects: Vec::new(),
            link_opts: Vec::new(),
            capi_prim_flags: HashMap::new(),
            renamed: BTreeMap::new(),
            pkg_deps,
            pkg_hidden,
            hidden_owners: BTreeMap::new(),
            keys: HashMap::new(),
            boot_deps: HashMap::new(),
            module_deps: HashMap::new(),
            recorded_splices: HashMap::new(),
            splice_refs: HashMap::new(),
            splice_locs: HashMap::new(),
            rename_index: crate::rename::RenameIndex::default(),
            pkg_find_cache: std::cell::RefCell::new(crate::fx::FxHashMap::default()),
            wired_dir_cache,
            preprocessed: HashMap::new(),
            pending_core: Vec::new(),
            host_quote_scope: None,
        }
    }

    /// Computes the transitive import closure of a module (including `current` itself and all
    /// direct dependencies `direct_deps`), returning the set of module names whose instances
    /// are visible while checking `current`.
    fn transitive_import_closure(&self, current: &str, direct_deps: &[String]) -> crate::fx::FxHashSet<String> {
        let mut visible = crate::fx::FxHashSet::default();
        let mut visited_keys = crate::fx::FxHashSet::default();
        let mut stack: Vec<String> = Vec::with_capacity(direct_deps.len());
        visible.insert(current.to_string());
        for dep in direct_deps {
            stack.push(dep.clone());
        }
        while let Some(key) = stack.pop() {
            if !visited_keys.insert(key.clone()) {
                continue;
            }
            let mod_name = key.strip_prefix("{boot}").unwrap_or(key.as_str());
            visible.insert(mod_name.to_string());
            if let Some(children) = self.module_deps.get(&key) {
                for child in children {
                    if !visited_keys.contains(child) {
                        stack.push(child.clone());
                    }
                }
            } else if key.starts_with("{boot}") {
                if let Some(children) = self.module_deps.get(mod_name) {
                    for child in children {
                        if !visited_keys.contains(child) {
                            stack.push(child.clone());
                        }
                    }
                }
            }
        }
        visible
    }

    fn insert_iface(&mut self, name: String, iface: Iface) {
        let replacing = self.ifaces.contains_key(&name);
        self.rename_index.add_iface(&iface, replacing);
        self.ifaces.insert(name, iface);
    }

    fn remove_iface(&mut self, name: &str) {
        if self.ifaces.remove(name).is_some() {
            self.rename_index.remove_module(name);
        }
    }

    fn record_preprocessed(&mut self, path: &Path, text: &str) {
        let abs = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
        self.preprocessed.insert(abs, text.to_string());
    }

    fn push_binds(&mut self, binds: Vec<TopBind>) {
        if self.pending_core.is_empty() {
            self.binds.extend(binds);
        } else if !binds.is_empty() {
            self.pending_core.push(PendingCore::Inline(binds));
        }
    }

    /// Decodes all deferred cached `.core` payloads in parallel and appends them (plus any
    /// interleaved freshly compiled bindings) to `self.binds` in exact load order.
    pub fn materialize_binds(&mut self) -> Result<(), String> {
        if self.pending_core.is_empty() {
            return Ok(());
        }
        let _t = timing::scope("cache load");
        let pending = std::mem::take(&mut self.pending_core);
        let cached_paths: Vec<(usize, &Path)> = pending
            .iter()
            .enumerate()
            .filter_map(|(i, p)| match p {
                PendingCore::Cached { path, .. } => Some((i, path.as_path())),
                PendingCore::Inline(_) => None,
            })
            .collect();
        let decoded_chunks: Vec<Vec<(usize, Option<Vec<TopBind>>)>> =
            crate::pool::par_map_chunks(&cached_paths, 8, 16, |_, chunk| {
                chunk.iter().map(|&(idx, p)| (idx, crate::cache::load_core(p))).collect()
            });
        let mut decoded: Vec<Option<Vec<TopBind>>> = vec![None; pending.len()];
        for chunk in decoded_chunks {
            for (idx, binds) in chunk {
                decoded[idx] = binds;
            }
        }
        for (idx, item) in pending.into_iter().enumerate() {
            match item {
                PendingCore::Cached { path, boot_replace } => {
                    let Some(binds) = decoded[idx].take() else {
                        return Err(format!("failed to decode cached Core {}", path.display()));
                    };
                    if boot_replace {
                        let names: HashSet<&str> = binds.iter().map(|b| b.name.as_str()).collect();
                        self.binds.retain(|b| !names.contains(b.name.as_str()));
                    }
                    self.binds.extend(binds);
                }
                PendingCore::Inline(binds) => {
                    self.binds.extend(binds);
                }
            }
        }
        Ok(())
    }

    /// Finds a module: among the program's own first, then in the packages (by interface file or
    /// by source).
    pub fn find_module(&self, module: &str) -> Option<Found> {
        if let Some((real, dir)) = self.renamed.get(module) {
            if self.search.contains(dir) {
                return self.find_home_in(dir, &real.replace('.', "/"));
            }
            return self.find_in_package_dir(dir, &real.replace('.', "/"));
        }
        let stem = module.replace('.', "/");
        // A module of ghc-internal (the package the compiler wires in) is always its own: a
        // program's module of the same name is loaded under an internal name (see
        // `resolve_home_wired_imports`).
        if let Some(found) = self.wired_dir().and_then(|d| self.find_in_package_dir(d, &stem)) {
            return Some(found);
        }
        if let Some(path) = self.home_targets.get(module) {
            return Some(Found { path: path.clone(), flags: self.flags.clone(), home: true, pkg_dir: None });
        }
        for d in &self.search {
            if let Some(found) = self.find_home_in(d, &stem) {
                return Some(found);
            }
        }
        self.pkg_dirs.iter().find_map(|d| {
            if self.is_hidden_in_pkg(d, module) {
                return None;
            }
            self.find_in_package_dir(d, &stem)
        })
    }

    /// Whether `module` is listed in `hidden-modules` of the package at `dir`.
    fn is_hidden_in_pkg(&self, dir: &Path, module: &str) -> bool {
        !self.pkg_hidden.is_empty() && self.pkg_hidden.contains(&(dir.to_path_buf(), module.to_string()))
    }

    /// Whether any package directory other than `from_dir` contains a file for `stem`.
    fn other_pkg_has_module(&self, from_dir: &Path, stem: &str) -> bool {
        self.pkg_dirs.iter().any(|d| {
            d != from_dir
                && ["hi", "hs", "hsc", "lhs"]
                    .iter()
                    .any(|ext| d.join(format!("{stem}.{ext}")).is_file())
        })
    }

    /// Finds a module on behalf of an importer belonging to `requester_pkg` (`None` for home
    /// modules). Uncolliding hidden modules kept under their real name are only visible to their
    /// owning package, and non-home (boot or installed package) modules never resolve imports
    /// against the home package's `-i` search directories or `home_targets`.
    fn find_module_for(&self, module: &str, requester_pkg: Option<&Path>) -> Option<Found> {
        if let Some(owner) = self.hidden_owners.get(module) {
            return (requester_pkg == Some(owner.as_path()))
                .then(|| self.find_in_package_dir(owner, &module.replace('.', "/")))
                .flatten();
        }
        if let Some(dir) = requester_pkg {
            return self.find_module_for_pkg(module, dir);
        }
        self.find_module(module)
    }

    /// Resolves `module` on behalf of a non-home (boot or installed package) module in
    /// `requester_pkg`, searching only package directories (never `self.home_targets` or
    /// `self.search`).
    fn find_module_for_pkg(&self, module: &str, requester_pkg: &Path) -> Option<Found> {
        if let Some((real, dir)) = self.renamed.get(module) {
            if self.search.contains(dir) {
                return None;
            }
            return self.find_in_package_dir(dir, &real.replace('.', "/"));
        }
        let stem = module.replace('.', "/");
        if let Some(found) = self.wired_dir().and_then(|d| self.find_in_package_dir(d, &stem)) {
            return Some(found);
        }
        if self.is_hidden_in_pkg(requester_pkg, module) && !self.other_pkg_has_module(requester_pkg, &stem) {
            if let Some(found) = self.find_in_package_dir(requester_pkg, &stem) {
                return Some(found);
            }
        }
        self.pkg_dirs.iter().find_map(|d| {
            if self.is_hidden_in_pkg(d, module) {
                return None;
            }
            self.find_in_package_dir(d, &stem)
        })
    }

    /// The import directory of ghc-internal, if it is among the packages.
    fn wired_dir(&self) -> Option<&PathBuf> {
        self.wired_dir_cache.as_ref()
    }

    /// A program's module (by its path stem) in one of its `-i` directories.
    fn find_home_in(&self, d: &Path, stem: &str) -> Option<Found> {
        for ext in ["hs", "lhs"] {
            let p = d.join(format!("{stem}.{ext}"));
            if p.is_file() {
                return Some(Found { path: p, flags: self.flags.clone(), home: true, pkg_dir: None });
            }
        }
        // A `.hsc` module is translated by hsc2hs first.
        let p = d.join(format!("{stem}.hsc"));
        if p.is_file() {
            if let Ok(hs) = crate::hsc2hs::translate(&p, &self.flags) {
                return Some(Found { path: hs, flags: self.flags.clone(), home: true, pkg_dir: None });
            }
        }
        None
    }

    /// Points a program module's imports of its own modules named like ghc-internal's
    /// (ghc-lib-parser's `GHC.Internal.TH.Syntax`) at those: each is loaded under an internal
    /// name, as the compiler and the libraries refer to ghc-internal's by the real one.
    fn resolve_home_wired_imports(&mut self, m: &mut Module) {
        for imp in &mut m.imports {
            if imp.package.is_some() || self.renamed.contains_key(&imp.module) {
                continue;
            }
            if let Some(key) = self.home_wired_key(&imp.module) {
                if imp.alias.is_none() {
                    imp.alias = Some(imp.module.clone());
                }
                imp.module = key;
            }
        }
    }

    fn register_renamed(&mut self, key: String, real: String, dir: PathBuf) {
        if key != real {
            let entry = self.checker.renamed_modules.entry(real.clone()).or_default();
            if !entry.contains(&key) {
                entry.push(key.clone());
            }
        }
        self.renamed.insert(key, (real, dir));
    }

    /// The internal name a program's module named like one of ghc-internal's is loaded under
    /// (registering it), or None when the name is not such a module.
    pub fn home_wired_key(&mut self, module: &str) -> Option<String> {
        let stem = module.replace('.', "/");
        let wired = self.wired_dir().cloned().and_then(|d| self.find_in_package_dir(&d, &stem))?;
        let dir = self.search.iter().find(|d| self.find_home_in(d, &stem).is_some_and(|f| f.path != wired.path))?.clone();
        let key = format!("{module}_home");
        self.register_renamed(key.clone(), module.to_string(), dir);
        Some(key)
    }

    /// The real name of a module loaded under an internal one.
    pub fn real_name<'a>(&'a self, module: &'a str) -> &'a str {
        self.renamed.get(module).map(|(r, _)| r.as_str()).unwrap_or(module)
    }

    /// A module (by its path stem) in one package import directory (memoized per Driver session).
    fn find_in_package_dir(&self, d: &Path, stem: &str) -> Option<Found> {
        let key = (d.to_path_buf(), stem.to_string());
        if let Some(cached) = self.pkg_find_cache.borrow().get(&key) {
            return cached.clone();
        }
        let found = Self::find_in_package_dir_uncached(d, stem);
        self.pkg_find_cache.borrow_mut().insert(key, found.clone());
        found
    }

    fn find_in_package_dir_uncached(d: &Path, stem: &str) -> Option<Found> {
        if let Some((path, flags)) = read_interface(&d.join(format!("{stem}.hi"))) {
            if path.is_file() {
                return Some(Found { path, flags, home: false, pkg_dir: Some(d.to_path_buf()) });
            }
        }
        let p = d.join(format!("{stem}.hs"));
        if p.is_file() {
            return Some(Found { path: p, flags: package_flags(d), home: false, pkg_dir: Some(d.to_path_buf()) });
        }
        let p = d.join(format!("{stem}.hsc"));
        if p.is_file() {
            let flags = package_flags(d);
            match crate::hsc2hs::translate(&p, &flags) {
                Ok(hs) => return Some(Found { path: hs, flags, home: false, pkg_dir: Some(d.to_path_buf()) }),
                Err(e) => eprintln!("{e}"),
            }
        }
        None
    }

    /// Canonical internal module key for a package module disambiguated by its package import dir,
    /// shared across mixins, reexports, package-qualified imports, and own-package imports so every
    /// route to the same `(dir, module)` loads it once under one nominal identity.
    fn pkg_dir_key(module: &str, dir: &Path) -> String {
        let dtag: String = dir
            .to_string_lossy()
            .chars()
            .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
            .collect();
        format!("{module}_pkg_{}", md5_hex(dtag.as_bytes()).get(..8).unwrap_or("x"))
    }

    /// Whether a package import directory belongs to package `pkg` (a store directory is named
    /// `<pkg>-<version>-<hash>`, a vendored package's `libs/<pkg>`).
    fn dir_of_package(d: &Path, pkg: &str) -> bool {
        d.components().any(|c| {
            let c = c.as_os_str().to_string_lossy();
            c == pkg || c.strip_prefix(pkg).and_then(|r| r.strip_prefix('-')).is_some_and(|r| r.starts_with(|ch: char| ch.is_ascii_digit()))
        })
    }

    /// Applies the module's `mixins` renamings (`relude (Relude as Prelude)`, summoner): an import
    /// of the new name is the dependency's module. A renamed Prelude is also the implicit import.
    fn apply_mixins(&mut self, m: &mut Module, exts: &mut Extensions, flags: &[String]) -> Result<(), String> {
        let mixins: Vec<(&str, &str, PathBuf)> = flags
            .iter()
            .filter_map(|f| f.strip_prefix(MIXIN_FLAG))
            .filter_map(|r| {
                let (name, rest) = r.split_once('=')?;
                let (real, dir) = rest.split_once('=')?;
                Some((name, real, PathBuf::from(dir)))
            })
            .collect();
        if mixins.is_empty() {
            return Ok(());
        }
        if mixins.iter().any(|(n, _, _)| *n == "Prelude") && exts.is_on("ImplicitPrelude") && m.name != "Prelude" {
            if !m.imports.iter().any(|i| i.module == "Prelude") {
                m.imports.insert(0, crate::syntax::ast::Import {
                    module: "Prelude".into(),
                    package: None,
                    safe: false,
                    qualified: false,
                    alias: None,
                    hiding: false,
                    items: None,
                    item_locs: Vec::new(),
                    implicit: true,
                    loc: m.loc,
                });
            }
            exts.apply("NoImplicitPrelude")?;
        }
        for imp in &mut m.imports {
            if imp.package.is_some() {
                continue;
            }
            let Some((_, real, dir)) = mixins.iter().find(|(n, _, _)| *n == imp.module) else { continue };
            let real = real.to_string();
            let target = self.find_in_package_dir(dir, &real.replace('.', "/"));
            let plain = self.find_module(&real);
            let key = if target
                .as_ref()
                .zip(plain.as_ref())
                .is_some_and(|(t, p)| t.path == p.path && t.pkg_dir == p.pkg_dir)
            {
                real.clone()
            } else {
                let key = Self::pkg_dir_key(&real, dir);
                self.register_renamed(key.clone(), real.clone(), dir.clone());
                key
            };
            if imp.alias.is_none() {
                imp.alias = Some(imp.module.clone());
            }
            imp.module = key;
        }
        Ok(())
    }

    /// Points the package-qualified imports of a module at the package they name. An import the
    /// plain module name would resolve elsewhere is loaded under an internal name of its own
    /// (still referred to by its real name in the importing module).
    fn resolve_package_imports(&mut self, m: &mut Module) {
        // A reexported module (`reexported-modules: Paths_happy_lib as Happy.Paths`) is its module
        // of the providing package, loaded under an internal name and imported as the name.
        let reexports: Vec<(String, String, PathBuf)> = self
            .flags
            .iter()
            .filter_map(|f| f.strip_prefix(REEXPORT_FLAG))
            .filter_map(|r| {
                let (name, rest) = r.split_once('=')?;
                let (real, dir) = rest.split_once('=')?;
                Some((name.to_string(), real.to_string(), PathBuf::from(dir)))
            })
            .collect();
        for imp in &mut m.imports {
            if imp.package.is_some() || self.renamed.contains_key(&imp.module) {
                continue;
            }
            let Some((_, real, dir)) = reexports.iter().find(|(n, _, _)| *n == imp.module) else { continue };
            if self.find_module(&imp.module).is_some() {
                continue;
            }
            let stem = real.replace('.', "/");
            let target = self.find_in_package_dir(dir, &stem);
            let plain = self.find_module(real);
            let key = if real != &m.name
                && target
                    .as_ref()
                    .zip(plain.as_ref())
                    .is_some_and(|(t, p)| t.path == p.path && t.pkg_dir == p.pkg_dir)
            {
                real.clone()
            } else {
                let key = Self::pkg_dir_key(real, dir);
                self.register_renamed(key.clone(), real.clone(), dir.clone());
                key
            };
            if imp.alias.is_none() {
                imp.alias = Some(imp.module.clone());
            }
            imp.module = key;
        }
        for imp in &mut m.imports {
            let Some(pkg) = imp.package.clone() else { continue };
            if pkg == "this" {
                continue;
            }
            let stem = imp.module.replace('.', "/");
            if let Some((dir, found)) = self
                .pkg_dirs
                .iter()
                .filter(|d| Self::dir_of_package(d, &pkg) && !self.is_hidden_in_pkg(d, &imp.module))
                .find_map(|d| self.find_in_package_dir(d, &stem).map(|f| (d.clone(), f)))
            {
                let plain = self.find_module(&imp.module);
                if plain
                    .as_ref()
                    .is_some_and(|p| p.path == found.path && p.pkg_dir == found.pkg_dir)
                    && imp.module != m.name
                {
                    continue;
                }
                let key = Self::pkg_dir_key(&imp.module, &dir);
                self.register_renamed(key.clone(), imp.module.clone(), dir);
                if imp.alias.is_none() {
                    imp.alias = Some(imp.module.clone());
                }
                imp.module = key;
                continue;
            }
            // A package-qualified import of a module that `pkg` re-exports from a dependency
            // (ghcjs-dom's `import "ghcjs-dom-jsaddle" GHCJS.DOM.Document`): route through the
            // reexport entry's canonical module.
            let Some((_, real, dir)) = reexports.iter().find(|(n, _, _)| *n == imp.module) else { continue };
            let rstem = real.replace('.', "/");
            let target = self.find_in_package_dir(dir, &rstem);
            let plain = self.find_module(real);
            let key = if real != &m.name
                && target
                    .as_ref()
                    .zip(plain.as_ref())
                    .is_some_and(|(t, p)| t.path == p.path && t.pkg_dir == p.pkg_dir)
            {
                real.clone()
            } else {
                let key = Self::pkg_dir_key(real, dir);
                self.register_renamed(key.clone(), real.clone(), dir.clone());
                key
            };
            if imp.alias.is_none() {
                imp.alias = Some(imp.module.clone());
            }
            imp.module = key;
        }
    }

    /// Points a package module's imports at its own package's modules: a module of the same name
    /// in the program (time-compat's `Data.Time.Calendar.Private` beside time's) is not the one
    /// it means. Such an import is loaded under an internal name, as a package-qualified one is.
    fn resolve_own_package_imports(&mut self, m: &mut Module, path: &Path, pkg_dir: Option<&Path>) {
        let dir = match pkg_dir {
            Some(d) => d.to_path_buf(),
            None => match self.pkg_dirs.iter().filter(|d| path.starts_with(d)).max_by_key(|d| d.as_os_str().len()) {
                Some(d) => d.clone(),
                None => return,
            },
        };
        for imp in &mut m.imports {
            if imp.package.is_some() || imp.module == m.name || self.renamed.contains_key(&imp.module) {
                continue;
            }
            let stem = imp.module.replace('.', "/");
            let found = self.find_module(&imp.module);
            // The module of its own package; else one of its declared direct dependencies (so an
            // installed package sees the version of e.g. `Data.ByteString.Base16` it depends on,
            // even when another package in scope exposes the same module name); else, when the
            // plain name finds a home module (one of the program's, as ghc-lib-parser's
            // GHC.Internal.TH.Syntax), the packages' one: a package's modules never see the
            // program's.
            let (from_dir, own) = match self.find_in_package_dir(&dir, &stem) {
                Some(own) => (dir.clone(), own),
                None => match self.pkg_deps.get(&dir).and_then(|deps| {
                    deps.iter()
                        .filter(|d| !self.is_hidden_in_pkg(d, &imp.module))
                        .find_map(|d| self.find_in_package_dir(d, &stem).map(|f| (d.clone(), f)))
                }) {
                    Some(hit) => hit,
                    None if found.as_ref().is_some_and(|f| f.home) => {
                        match self
                            .pkg_dirs
                            .iter()
                            .filter(|d| !self.is_hidden_in_pkg(d, &imp.module))
                            .find_map(|d| self.find_in_package_dir(d, &stem).map(|f| (d.clone(), f)))
                        {
                            Some(hit) => hit,
                            None => continue,
                        }
                    }
                    None => continue,
                },
            };
            if found
                .as_ref()
                .is_some_and(|f| f.path == own.path && f.pkg_dir == own.pkg_dir)
            {
                continue;
            }
            // A hidden module whose name is not claimed by any home module or other package
            // keeps its real name (recorded in `self.hidden_owners`, NOT globally visible
            // `self.renamed`, so only modules in `from_dir` may import it) so cached interfaces
            // and recorded TH splices agree on the module name, while hidden modules that collide
            // with exposed/other modules (e.g. ekg-core's hidden `Data.Array` vs `array`'s exposed
            // `Data.Array`) still get `_pkg_` names.
            if found.is_none()
                && self.is_hidden_in_pkg(&from_dir, &imp.module)
                && !self.other_pkg_has_module(&from_dir, &stem)
            {
                self.hidden_owners.insert(imp.module.clone(), from_dir);
                continue;
            }
            let key = Self::pkg_dir_key(&imp.module, &from_dir);
            self.register_renamed(key.clone(), imp.module.clone(), from_dir.clone());
            if imp.alias.is_none() {
                imp.alias = Some(imp.module.clone());
            }
            imp.module = key;
        }
    }

    /// Prepares package-local and implicit-`Prelude` imports for a parsed module:
    /// - GHC core boot packages default to `NoImplicitPrelude`.
    /// - For a non-home module whose `ImplicitPrelude` would otherwise be shadowed by a home
    ///   `Prelude`, materializes the implicit `Prelude` import before `resolve_own_package_imports`
    ///   so it is rewritten to the package's `Prelude` under a `_pkg_` key.
    /// - Rewrites package-local / dependency imports (`resolve_own_package_imports`) for non-home
    ///   modules, or home wired-in overrides (`resolve_home_wired_imports`) for home modules.
    /// - If an explicit `Prelude` import was rewritten to a renamed key (`Prelude_pkg_*`), turns
    ///   off `ImplicitPrelude` so neither the driver nor the renamer injects a second, unrenamed
    ///   implicit `import Prelude` (which would pick up a home `Prelude` without `hiding`).
    fn resolve_module_imports(
        &mut self,
        parsed: &mut Module,
        exts: &mut Extensions,
        path: &Path,
        module: &str,
        home: bool,
        pkg_dir: Option<&Path>,
    ) -> Result<(), String> {
        let path_text = path.to_string_lossy();
        if ["/libs/ghc-internal/", "/libs/ghc-prim/", "/libs/ghc-bignum/", "/libs/base/"]
            .iter()
            .any(|p| path_text.contains(p))
        {
            exts.apply("NoImplicitPrelude")?;
        }
        if !home
            && exts.is_on("ImplicitPrelude")
            && self.real_name(module) != "Prelude"
            && !parsed.imports.iter().any(|i| self.real_name(&i.module) == "Prelude")
            && self.find_module("Prelude").is_some_and(|f| f.home)
        {
            parsed.imports.insert(
                0,
                crate::syntax::ast::Import {
                    module: "Prelude".into(),
                    package: None,
                    safe: false,
                    qualified: false,
                    alias: None,
                    hiding: false,
                    items: None,
                    item_locs: Vec::new(),
                    implicit: true,
                    loc: parsed.loc,
                },
            );
            exts.apply("NoImplicitPrelude")?;
        }
        if home {
            self.resolve_home_wired_imports(parsed);
        } else {
            self.resolve_own_package_imports(parsed, path, pkg_dir);
        }
        if exts.is_on("ImplicitPrelude")
            && parsed
                .imports
                .iter()
                .any(|i| i.module != "Prelude" && self.real_name(&i.module) == "Prelude")
        {
            exts.apply("NoImplicitPrelude")?;
        }
        Ok(())
    }

    #[cfg(test)]
    fn find_boot(&self, module: &str, source: Option<&Path>) -> Option<PathBuf> {
        self.find_boot_for(module, source, None)
    }

    fn find_boot_for(&self, module: &str, source: Option<&Path>, requester_pkg: Option<&Path>) -> Option<PathBuf> {
        let real = self.real_name(module);
        let rel = format!("{}.hs-boot", real.replace('.', "/"));
        // A package module's boot file is beside its source.
        if let Some(source) = source {
            let p = source.with_extension("hs-boot");
            if p.is_file() {
                return Some(p);
            }
        }
        if let Some(req) = requester_pkg {
            if self.is_hidden_in_pkg(req, real) {
                let p = req.join(&rel);
                if p.is_file() {
                    return Some(p);
                }
            }
            return self
                .pkg_dirs
                .iter()
                .filter(|d| !self.is_hidden_in_pkg(d, real))
                .map(|d| d.join(&rel))
                .find(|p| p.is_file());
        }
        self.search
            .iter()
            .chain(self.pkg_dirs.iter().filter(|d| !self.is_hidden_in_pkg(d, real)))
            .map(|d| d.join(&rel))
            .find(|p| p.is_file())
    }

    /// Loads the `.hs-boot` file of a module imported through `{-# SOURCE #-}`: its signatures
    /// stand for the module until the module itself is loaded (see `load_booted`).
    #[cfg(test)]
    fn load_boot(&mut self, module: &str) -> Result<(), String> {
        self.load_boot_for(module, None)
    }

    fn load_boot_for(&mut self, module: &str, requester_pkg: Option<&Path>) -> Result<(), String> {
        if let Some(owner) = self.hidden_owners.get(module) {
            if requester_pkg != Some(owner.as_path()) {
                return Err(format!("Could not find module ‘{module}’ (no .hs-boot file for a SOURCE import)"));
            }
        }
        // Resolving a package interface reads and hashes its embedded source. Reuse
        // that result for its boot path and flags instead of resolving it again.
        let found = self.find_module_for(module, requester_pkg);
        if let Some(ref f) = found {
            if let Some(ref d) = f.pkg_dir {
                if self.is_hidden_in_pkg(d, module) {
                    self.hidden_owners.insert(module.to_string(), d.clone());
                }
            }
        }
        let path = self.find_boot_for(module, found.as_ref().map(|f| f.path.as_path()), requester_pkg)
            .ok_or_else(|| format!("Could not find module ‘{module}’ (no .hs-boot file for a SOURCE import)"))?;
        if self.loaded.contains(module) {
            return Ok(());
        }
        if self.booted.contains(module) {
            return Ok(());
        }
        let home = found.as_ref().is_some_and(|f| f.home);
        let pkg_dir = found.as_ref().and_then(|f| f.pkg_dir.clone());
        let flags = found.map(|f| f.flags).unwrap_or_default();
        let src = read_source(&path).map_err(|e| format!("{}: {e}", path.display()))?;
        let src = preprocess_if_needed(src, &path, &flags)?;
        if home {
            self.record_preprocessed(&path, &src);
        }
        let (mut parsed, mut exts) =
            crate::syntax::parse_module_source(&src, &flags).map_err(|e| e.render(&path, &src))?;
        if self.renamed.contains_key(module) {
            parsed.name = module.to_string();
        }
        check_boot_declarations(&mut parsed)
            .map_err(|(loc, msg)| crate::diagnostic::error(&path, Some(&src), loc, msg))?;
        self.apply_mixins(&mut parsed, &mut exts, &flags)?;
        self.resolve_package_imports(&mut parsed);
        self.resolve_module_imports(&mut parsed, &mut exts, &path, module, home, pkg_dir.as_deref())?;
        let source = Self::source_imports(&src);
        let mut dep_names = Vec::new();
        let mut deps: Vec<_> = parsed.imports.iter().map(|i| i.module.clone()).collect();
        if exts.is_on("ImplicitPrelude")
            && self.real_name(module) != "Prelude"
            && !deps.iter().any(|d| self.real_name(d) == "Prelude")
        {
            deps.insert(0, "Prelude".into());
        }
        for dep in deps {
            let is_boot = source.contains(self.real_name(&dep));
            self.load_dependency(&parsed, &dep, is_boot, &path, &src, pkg_dir.as_deref())?;
            let name = if is_boot { format!("{{boot}}{dep}") } else { dep };
            dep_names.push(name);
        }
        let dep_keys: Option<Vec<_>> = dep_names.iter().map(|name| self.dependency_key(name).map(|key| (name.clone(), key))).collect();
        let visible = self.transitive_import_closure(module, &dep_names);
        let prev_visible = self.checker.visible_modules.replace(visible);
        self.checker.boot = true;
        let result = self.compile_module(parsed, exts, &path, Some(&src), None);
        self.checker.boot = false;
        self.checker.visible_modules = prev_visible;
        result?;
        self.module_deps.insert(format!("{{boot}}{module}"), dep_names.clone());
        let own = format!("boot\0{module}\0{}\0{}\0{src}\0{}", path.display(), flags.join("\u{1}"), self.instance_key(module));
        if let Some(deps) = dep_keys {
            self.keys.insert(format!("{{boot}}{module}"), cache_key(&md5_hex(own.as_bytes()), &deps));
            self.boot_deps.insert(module.to_string(), dep_names);
        }
        self.booted.insert(module.to_string());
        Ok(())
    }

    fn instance_key(&self, module: &str) -> String {
        crate::cache::instance_key(&self.checker.env, module, |t| self.checker.metas.zonk(t))
    }

    fn boot_key(&self, module: &str) -> Option<String> {
        self.booted.contains(module).then(|| self.dependency_key(&format!("{{boot}}{module}"))).flatten()
    }

    /// SOURCE dependencies use the interface actually present after *all* imports
    /// have loaded. Later imports may complete a boot module or add orphan instances.
    fn dependency_key(&self, name: &str) -> Option<String> {
        self.dependency_key_inner(name, &mut HashSet::new())
    }

    fn dependency_key_inner(&self, name: &str, visiting: &mut HashSet<String>) -> Option<String> {
        let Some(module) = name.strip_prefix("{boot}") else { return self.keys.get(name).cloned() };
        if self.loaded.contains(module) {
            return Some(md5_hex(format!("full\0{}\0{}", self.keys.get(module)?, self.instance_key(module)).as_bytes()));
        }
        if !visiting.insert(module.to_string()) { return None; }
        let deps: Option<Vec<_>> = self.boot_deps.get(module)?.iter().map(|dep| {
            self.dependency_key_inner(dep, visiting).map(|key| (dep.clone(), key))
        }).collect();
        visiting.remove(module);
        Some(cache_key(&format!("boot\0{}\0{}", self.keys.get(name)?, self.instance_key(module)), &deps?))
    }

    fn completed_key(&self, module: &str, own: &str, deps: &[(String, String)], boot: &Option<String>) -> String {
        cache_key(&format!("{own}\0{boot:?}\0{}", self.instance_key(module)), deps)
    }

    /// After the program is loaded: every module that was only known through its boot file is
    /// loaded for real, so that its definitions are compiled.
    pub(crate) fn load_booted(&mut self) -> Result<(), String> {
        loop {
            let pending: Vec<String> = self.booted.iter().filter(|m| !self.loaded.contains(*m)).cloned().collect();
            if pending.is_empty() {
                return Ok(());
            }
            for m in pending {
                let owner = self.hidden_owners.get(&m).cloned();
                self.load_for(&m, owner.as_deref())?;
            }
        }
    }

    /// Like `load_booted`, but defers any booted module whose full implementation currently
    /// cycles back into a module still on `self.loading` (a `{-# SOURCE #-}` cycle whose TH
    /// splice only needs the `.hs-boot` interface).
    fn load_booted_for_splice(&mut self) -> Result<(), String> {
        let mut deferred: HashSet<String> = HashSet::new();
        loop {
            let pending: Vec<String> = self
                .booted
                .iter()
                .filter(|m| !self.loaded.contains(*m) && !deferred.contains(*m))
                .cloned()
                .collect();
            if pending.is_empty() {
                return Ok(());
            }
            for m in pending {
                let owner = self.hidden_owners.get(&m).cloned();
                match self.load_for(&m, owner.as_deref()) {
                    Ok(()) => {}
                    Err(e) if !self.loading.is_empty() && e.starts_with("Module imports form a cycle:") => {
                        deferred.insert(m);
                    }
                    Err(e) => return Err(e),
                }
            }
        }
    }

    /// The modules named in `import {-# SOURCE #-} M` lines of a source file.
    fn source_imports(src: &str) -> HashSet<String> {
        let mut out = HashSet::new();
        for line in src.lines() {
            let Some(rest) = line.trim_start().strip_prefix("import") else { continue };
            if !rest.starts_with(char::is_whitespace) {
                continue;
            }
            let rest = rest.trim_start();
            let Some(rest) = rest.strip_prefix("{-#") else { continue };
            let rest = rest.trim_start();
            if rest.len() < 6 || !rest.is_char_boundary(6) || !rest[..6].eq_ignore_ascii_case("SOURCE") {
                continue;
            }
            let rest = &rest[6..];
            let Some(rest) = rest.trim_start().strip_prefix("#-}") else { continue };
            let mut rest = rest.trim_start();
            loop {
                if let Some(r) = rest.strip_prefix("safe").filter(|r| r.starts_with(char::is_whitespace)) {
                    rest = r.trim_start();
                } else if let Some(r) = rest.strip_prefix("qualified").filter(|r| r.starts_with(char::is_whitespace)) {
                    rest = r.trim_start();
                } else if let Some(r) = rest.strip_prefix('"') {
                    if let Some(end) = r.find('"') {
                        rest = r[end + 1..].trim_start();
                    } else {
                        break;
                    }
                } else {
                    break;
                }
            }
            // The module name is what follows; an import list may come directly after it.
            let name: String = rest.chars().take_while(|c| c.is_alphanumeric() || *c == '.' || *c == '_').collect();
            if !name.is_empty() {
                out.insert(name);
            }
        }
        out
    }

    /// Loads a module by name, first loading its imports.
    pub fn load(&mut self, module: &str) -> Result<(), String> {
        self.load_for(module, None)
    }

    fn load_for(&mut self, module: &str, requester_pkg: Option<&Path>) -> Result<(), String> {
        if let Some(owner) = self.hidden_owners.get(module) {
            if requester_pkg != Some(owner.as_path()) {
                return Err(format!("Could not find module ‘{module}’"));
            }
        }
        if self.loaded.contains(module) {
            return Ok(());
        }
        if self.loading.iter().any(|m| m == module) {
            return Err(format!("Module imports form a cycle: {}", self.loading.join(" -> ")));
        }
        let found = self
            .find_module_for(module, requester_pkg)
            .ok_or_else(|| format!("Could not find module ‘{module}’"))?;
        let (path, flags, home, pkg_dir) = (found.path, found.flags, found.home, found.pkg_dir);
        if let Some(ref d) = pkg_dir {
            if self.is_hidden_in_pkg(d, module) {
                self.hidden_owners.insert(module.to_string(), d.clone());
            }
        }
        // A package module brings the package's C sources into the program.
        let mod_c_flags = extract_c_flags(&flags);
        for f in &mod_c_flags {
            // Only share include directories across modules; macro and compiler flags (`-D`, `-U`,
            // `-cc-option=`) stay scoped to this module's C sources and CAPI wrappers so one
            // package's `-optc=-DFOO` cannot bleed into another package's CAPI compilation.
            if f.starts_with("-I") && !self.c_flags.contains(f) {
                self.c_flags.push(f.clone());
            }
        }
        for f in &flags {
            if let Some(src) = f.strip_prefix("-c-source=") {
                let p = PathBuf::from(src);
                if !self.c_sources.iter().any(|(q, _)| *q == p) {
                    self.c_sources.push((p, mod_c_flags.clone()));
                }
            }
        }
        let src = read_source(&path).map_err(|e| format!("{}: {e}", path.display()))?;
        let src = preprocess_if_needed(src, &path, &flags)?;
        if home {
            self.record_preprocessed(&path, &src);
        }
        // The module cache: an entry for this source (and flags) whose imports are unchanged
        // stands for the module (see `crate::cache`).
        // An implementation's cache also depends on the declarations in its boot file.
        let boot_src = if let Some(boot_path) = self.find_boot_for(module, Some(&path), pkg_dir.as_deref()) {
            let abs_boot = std::fs::canonicalize(&boot_path).unwrap_or_else(|_| boot_path.clone());
            if let Some(cached) = home.then(|| self.preprocessed.get(&abs_boot)).flatten() {
                cached.clone()
            } else {
                let text = read_source(&boot_path).map_err(|e| format!("{}: {e}", boot_path.display()))?;
                let pre = preprocess_if_needed(text, &boot_path, &flags)?;
                if home {
                    self.preprocessed.insert(abs_boot, pre.clone());
                }
                pre
            }
        } else { String::new() };
        let cache_flags: Vec<&str> = flags
            .iter()
            .map(String::as_str)
            .filter(|f| !f.starts_with("-cc-option="))
            .collect();
        let own_hash = md5_hex(format!("{module}\0{}\0{}\0{src}\0{boot_src}", path.display(), cache_flags.join("\u{1}")).as_bytes());
        let cache_file = crate::cache::dir().map(|d| d.join(format!("{own_hash}.bin")));
        if let Some(cf) = &cache_file {
            let t_cache = std::time::Instant::now();
            let loaded_entry = crate::cache::load_meta(cf).and_then(|entry| {
                let dir = cf.parent()?;
                let core_file = crate::cache::core_path(dir, &entry.core_hash);
                crate::cache::core_file_present(&core_file).then_some((entry, core_file))
            });
            if loaded_entry.is_some() {
                timing::add("cache load", t_cache);
            } else if std::env::var_os("HSC_DEBUG_CACHE").is_some() && cf.is_file() {
                eprintln!("cache: {module}: entry {} does not decode or lacks content-addressed .core", cf.display());
            }
            if let Some((entry, core_file)) = loaded_entry {
                if self.use_cached(module, entry, Some(core_file), &own_hash, &path, home, pkg_dir.as_deref(), &mod_c_flags) {
                    return Ok(());
                }
            }
        }
        let t_parse = std::time::Instant::now();
        let (mut parsed, mut exts) = crate::syntax::parse_module_source(&src, &flags).map_err(|e| e.render(&path, &src))?;
        timing::add("parse", t_parse);
        if parsed.name != self.real_name(module) {
            return Err(crate::diagnostic::error(&path, Some(&src), parsed.loc, &format!(
                "File name does not match module name\nExpected ‘{}’, but the file declares ‘{}’.",
                self.real_name(module), parsed.name
            )));
        }
        if self.renamed.contains_key(module) {
            parsed.name = module.to_string();
        }
        self.apply_mixins(&mut parsed, &mut exts, &flags)?;
        self.resolve_package_imports(&mut parsed);
        self.resolve_module_imports(&mut parsed, &mut exts, &path, module, home, pkg_dir.as_deref())?;
        let path_text = path.to_string_lossy();
        self.loading.push(module.to_string());
        let mut deps: Vec<String> = parsed.imports.iter().map(|i| i.module.clone()).collect();
        if exts.is_on("OverloadedStrings") && module != "GHC.Internal.Data.String" && !path_text.contains("/libs/ghc-prim/") {
            deps.push("GHC.Internal.Data.String".into());
        }
        if exts.is_on("MonadComprehensions") && !path_text.contains("/libs/ghc-internal/") && !path_text.contains("/libs/ghc-prim/") {
            deps.push("GHC.Internal.Control.Monad".into());
        }
        if exts.is_on("Arrows") && !path_text.contains("/libs/ghc-internal/") && !path_text.contains("/libs/ghc-prim/") {
            deps.push("GHC.Internal.Control.Arrow".into());
            deps.push("GHC.Internal.Control.Category".into());
            deps.push("GHC.Internal.Data.Either".into());
        }
        if exts.is_on("OverloadedLists") && module != "GHC.Internal.IsList" && !path_text.contains("/libs/ghc-prim/") {
            deps.push("GHC.Internal.IsList".into());
        }
        let is_core_lib = path_text.contains("libs/ghc-internal/")
            || path_text.contains("libs/ghc-prim/")
            || path_text.contains("libs/ghc-bignum/");
        if exts.is_on("OverloadedRecordDot") && !is_core_lib {
            if module != "GHC.Internal.Records"
                && !self.loading.iter().any(|m| m == "GHC.Internal.Records")
                && self.find_module("GHC.Internal.Records").is_some()
                && !deps.iter().any(|d| d == "GHC.Internal.Records")
            {
                deps.push("GHC.Internal.Records".into());
            }
        }
        if exts.is_on("OverloadedLabels") && !is_core_lib {
            if module != "GHC.Internal.OverloadedLabels"
                && !self.loading.iter().any(|m| m == "GHC.Internal.OverloadedLabels")
                && self.find_module("GHC.Internal.OverloadedLabels").is_some()
                && !deps.iter().any(|d| d == "GHC.Internal.OverloadedLabels")
            {
                deps.push("GHC.Internal.OverloadedLabels".into());
            }
        }
        if (exts.is_on("TemplateHaskellQuotes") || exts.is_on("TemplateHaskell")) && !is_core_lib {
            for lib in ["GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lib", "GHC.Internal.TH.Lift"] {
                if module != lib
                    && !self.loading.iter().any(|m| m == lib)
                    && self.find_module(lib).is_some()
                    && !deps.iter().any(|d| d == lib)
                {
                    deps.push(lib.into());
                }
            }
        }
        if exts.is_on("QuasiQuotes") && !is_core_lib {
            let lib = "GHC.Internal.TH.Quote";
            if module != lib
                && !self.loading.iter().any(|m| m == lib)
                && self.find_module(lib).is_some()
                && !deps.iter().any(|d| d == lib)
            {
                deps.push(lib.into());
            }
        }
        if exts.is_on("ImplicitPrelude")
            && self.real_name(module) != "Prelude"
            && !deps.iter().any(|d| self.real_name(d) == "Prelude")
        {
            deps.insert(0, "Prelude".into());
        }
        let source = Self::source_imports(&src);
        if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
            eprintln!("full: {module} needs {deps:?} (loading {:?})", self.loading);
        }
        for d in &deps {
            let is_boot = source.contains(self.real_name(d));
            if let Err(e) = self.load_dependency(&parsed, d, is_boot, &path, &src, pkg_dir.as_deref()) {
                self.loading.pop();
                return Err(e);
            }
        }
        self.loading.pop();
        let allow_th = exts.is_on("TemplateHaskell");
        let allow_qq = exts.is_on("QuasiQuotes");
        let has_splices = parsed
            .decls
            .iter()
            .any(|d| matches!(d, Decl::Splice(e, _) if allow_th || (allow_qq && crate::th::is_dec_quasiquote(e))))
            || ((allow_th || allow_qq) && crate::th::has_splices(&parsed, allow_th));
        // A module from an interface is shown by the name its package's build gave it (in call
        // stacks and messages, as GHC shows it). Template Haskell's `location` also reads the file
        // it names, so its splices see that name only when the file is there, and otherwise the
        // interface's own copy of the text (whose path is not the same each time).
        let named: Option<PathBuf> = flags.iter().find_map(|f| f.strip_prefix(SOURCE_NAME_FLAG)).map(PathBuf::from);
        let shown: PathBuf = named.clone().unwrap_or_else(|| path.clone());
        let splice_path: PathBuf = named.filter(|p| p.is_file()).unwrap_or_else(|| path.clone());
        let replay = flags
            .iter()
            .find_map(|f| f.strip_prefix(SPLICES_FLAG))
            .and_then(|p| read_recorded_splices(Path::new(p)));
        let replayed = has_splices && replay.is_some();
        if replayed {
            // Replayed splices may emit `%G:` references to TH/IO runtime modules that were
            // loaded during the original splice run. Ensure they are loaded and tracked as deps.
            for lib in [
                "GHC.Internal.TH.Syntax",
                "GHC.Internal.TH.Lib",
                "GHC.Internal.TH.Lift",
                "GHC.Internal.TH.Quote",
                "GHC.Internal.IO.Unsafe",
                "GHC.Internal.TopHandler",
            ] {
                if module != lib && !self.loading.iter().any(|m| m == lib) {
                    if self.find_module(lib).is_some() {
                        self.load(lib)?;
                        if !deps.iter().any(|d| d == lib) {
                            deps.push(lib.into());
                        }
                    }
                }
            }
        }
        let direct_deps: Vec<String> = deps
            .iter()
            .map(|d| if source.contains(self.real_name(d)) { format!("{{boot}}{d}") } else { d.clone() })
            .collect();
        self.check_import_safety(&parsed, &exts, &shown, Some(&src))?;
        let visible = self.transitive_import_closure(module, &direct_deps);
        let prev_visible = self.checker.visible_modules.replace(visible);
        let checked = (|| -> Result<_, String> {
        self.expand_splices(&mut parsed, &exts, &splice_path, replay)?;
        // What the module adds is saved when it can be loaded back on its own: no splices
        // (their results depend on more than the source).
        // (A `{-# SOURCE #-}` import depends on the boot file, keyed `{boot}M`.)
        let dep_keys: Option<Vec<(String, String)>> = direct_deps
            .iter()
            .map(|name| self.dependency_key(name).map(|k| (name.clone(), k)))
            .collect();
        let completing_boot = self.booted.contains(module);
        if completing_boot {
            for decl in &parsed.decls {
                let Decl::TypeFamily { name, equations, data, loc, .. } = decl else { continue };
                let Some(boot) = self.checker.env.families.get(&format!("{module}.{name}")) else { continue };
                let category = |data, closed| match (data, closed) {
                    (true, _) => "data family",
                    (false, true) => "closed type family",
                    (false, false) => "open type family",
                };
                let implementation = category(*data, equations.is_some());
                let boot = category(boot.data, boot.closed);
                if implementation != boot {
                    return Err(crate::diagnostic::error(&shown, Some(&src), *loc, &format!(
                        "Family ‘{name}’ differs from its hs-boot declaration\nImplementation: {implementation}\nHs-boot file:   {boot}",
                    )));
                }
            }
        }
        let boot_iface = completing_boot.then(|| self.ifaces.get(module).cloned()).flatten();
        let boot_values: Vec<_> = boot_iface.iter().flat_map(|iface| &iface.exports)
            .filter(|e| e.kind == crate::rename::iface::EntKind::Var)
            .filter_map(|e| {
                let name = e.occ();
                let key = format!("{}.{}", e.global.module, e.global.name);
                let signature_loc = parsed.decls.iter().find_map(|decl| match decl {
                    Decl::Sig { names, loc, .. } if names.iter().any(|n| n == name) => Some(*loc),
                    _ => None,
                });
                let scheme = self.checker.env.values.get(&key)
                    .filter(|scheme| comparable_boot_signature(scheme, signature_loc.is_some()))?;
                Some((key, name, scheme.clone(), signature_loc))
            })
            .collect();
        let boot_data: Vec<_> = if completing_boot {
            parsed.decls.iter().filter_map(|decl| {
                let Decl::Data(dd) = decl else { return None };
                let key = format!("{module}.{}", dd.name);
                let boot_tc = self.checker.env.tycons.get(&key)?.clone();
                let boot_is_newtype = self.checker.env.data_decls.get(&key).map(|(_, d)| d.newtype);
                let boot_con_schemes: Vec<_> = boot_tc.cons.iter()
                    .filter_map(|c| self.checker.env.datacons.get(c).map(|dc| (c.clone(), dc.scheme.clone())))
                    .collect();
                Some((key, dd.name.clone(), dd.loc, boot_tc, boot_is_newtype, boot_con_schemes))
            }).collect()
        } else {
            Vec::new()
        };
        let boot_families: Vec<_> = if completing_boot {
            parsed.decls.iter().filter_map(|decl| {
                let Decl::TypeFamily { name, loc, .. } = decl else { return None };
                let key = format!("{module}.{name}");
                let boot_fam = self.checker.env.families.get(&key)?;
                Some((key, name.clone(), *loc, boot_fam.arity))
            }).collect()
        } else {
            Vec::new()
        };
        let boot_classes: Vec<_> = if completing_boot {
            parsed.decls.iter().filter_map(|decl| {
                let Decl::Class(class) = decl else { return None };
                let key = format!("{module}.{}", class.name);
                let boot = self.checker.class(&key)?.clone();
                Some((key, class.name.clone(), class.loc, boot))
            }).collect()
        } else {
            Vec::new()
        };
        let module_loc = parsed.loc;
        let boot_key = self.boot_key(module);
        let cacheable = cache_file.is_some() && (!has_splices || replayed) && dep_keys.is_some() && (!completing_boot || boot_key.is_some());
        let mut snapshot = cacheable.then(|| {
            let _time = timing::scope("cache snapshot");
            if completing_boot {
                crate::cache::snapshot_boot(&self.checker.env, &self.checker.kinds.tycons, module)
            } else {
                Some(crate::cache::snapshot(&self.checker.env, &self.checker.kinds.tycons))
            }
        }).flatten();
        let boot_instances: Vec<_> = if completing_boot {
            self.materialize_binds()?;
            let prefix = format!("{module}.$f");
            // Standalone deriving in a SOURCE consumer can create an A-prefixed
            // dictionary with an implementation already present. Only stubs need
            // supplying by A itself.
            let implemented: HashSet<&str> = self.binds.iter().map(|b| b.name.as_str()).collect();
            self.checker.env.instances.iter().filter(|i| i.dict.starts_with(&prefix) && !implemented.contains(i.dict.as_str())).cloned().collect()
        } else { Vec::new() };
        let (warnings, mut new_binds) = self.compile_module_binds(parsed, exts, &shown, Some(&src), None)?;
        if completing_boot {
            if let (Some(boot), Some(full)) = (&boot_iface, self.ifaces.get(module)) {
                if matches!(boot.trust, crate::rename::iface::Trust::Safe | crate::rename::iface::Trust::Trustworthy)
                    && !full.trust.is_safe_to_import()
                {
                    return Err(crate::diagnostic::error(&shown, Some(&src), module_loc, &format!(
                        "Module ‘{}’ has incompatible Safe Haskell mode with its hs-boot file",
                        self.real_name(module)
                    )));
                }
                let exports: HashSet<_> = full.exports.iter()
                    .flat_map(|e| std::iter::once(e).chain(&e.subs))
                    .map(|e| (&e.global, e.kind.is_value()))
                    .collect();
                for e in boot.exports.iter().flat_map(|e| std::iter::once(e).chain(&e.subs)) {
                    if !exports.contains(&(&e.global, e.kind.is_value())) {
                        return Err(crate::diagnostic::error(&shown, Some(&src), module_loc, &format!(
                            "The hs-boot interface for ‘{}’ exports ‘{}’\nExport it from the implementing module to match the interface.",
                            self.real_name(module), e.occ()
                        )));
                    }
                }
            }
            for (key, name, loc, boot_tc, boot_is_newtype, boot_con_schemes) in boot_data {
                let Some(full_tc) = self.checker.env.tycons.get(&key) else { continue };
                if boot_tc.arity != full_tc.arity {
                    return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                        "Type constructor ‘{name}’ has different arity from its hs-boot declaration\nImplementation: {name} takes {} type parameter(s)\nHs-boot file:   {name} takes {} type parameter(s)",
                        full_tc.arity, boot_tc.arity,
                    )));
                }
                if !boot_tc.is_boot_abstract {
                    let full_is_newtype = self.checker.env.data_decls.get(&key).map(|(_, d)| d.newtype);
                    if boot_is_newtype.is_some() && full_is_newtype.is_some() && boot_is_newtype != full_is_newtype {
                        let kind = |nt| if nt { "newtype" } else { "data" };
                        return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                            "Type constructor ‘{name}’ differs from its hs-boot declaration\nImplementation: {}\nHs-boot file:   {}",
                            kind(full_is_newtype.unwrap()), kind(boot_is_newtype.unwrap()),
                        )));
                    }
                    if boot_tc.cons != full_tc.cons {
                        return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                            "Data constructors of ‘{name}’ differ from its hs-boot declaration"
                        )));
                    }
                    for (cname, bscheme) in boot_con_schemes {
                        let Some(fdc) = self.checker.env.datacons.get(&cname) else { continue };
                        let bty = self.checker.normalize(&bscheme.ty);
                        let fty = self.checker.normalize(&fdc.scheme.ty);
                        if bscheme.nvars != fdc.scheme.nvars || bty != fty || bscheme.preds != fdc.scheme.preds {
                            return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                                "Data constructor ‘{}’ of ‘{name}’ differs from its hs-boot declaration",
                                crate::tc::types::unqualify(&cname),
                            )));
                        }
                    }
                }
            }
            for (key, name, loc, boot_arity) in boot_families {
                let Some(full_fam) = self.checker.env.families.get(&key) else { continue };
                if boot_arity != full_fam.arity {
                    return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                        "Type family ‘{name}’ has different arity from its hs-boot declaration\nImplementation: {name} takes {} parameter(s)\nHs-boot file:   {name} takes {} parameter(s)",
                        full_fam.arity, boot_arity,
                    )));
                }
            }
            for (key, name, boot_scheme, signature_loc) in boot_values {
                let Some(full_scheme) = self.checker.env.values.get(&key) else { continue };
                if !comparable_boot_signature(full_scheme, signature_loc.is_some()) {
                    continue;
                }
                let boot_type = self.checker.normalize(&boot_scheme.ty);
                let full_type = self.checker.normalize(&full_scheme.ty);
                if boot_scheme.nvars != full_scheme.nvars || boot_type != full_type || boot_scheme.preds != full_scheme.preds {
                    let (implementation, boot) = self.checker.show_type_pair(&full_type, &boot_type);
                    let show_pred = |pred: &crate::tc::types::Pred| self.checker.show_pred(pred);
                    let qualify_context = full_scheme.preds != boot_scheme.preds
                        && full_scheme.preds.iter().map(show_pred).eq(boot_scheme.preds.iter().map(show_pred));
                    let implementation = self.checker.show_signature(full_scheme, &implementation, qualify_context, None);
                    let boot = self.checker.show_signature(&boot_scheme, &boot, qualify_context, None);
                    return Err(crate::diagnostic::error(&shown, Some(&src), signature_loc.unwrap_or(module_loc), &format!(
                        "The type of ‘{name}’ differs from its hs-boot signature\nImplementation: {name} :: {}\nHs-boot file:   {name} :: {}",
                        implementation, boot
                    )));
                }
            }
            for (key, class, loc, boot_cls) in boot_classes {
                let Some(full) = self.checker.class(&key).cloned() else { continue };
                if boot_cls.nparams != full.nparams {
                    return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                        "Class ‘{class}’ has different arity from its hs-boot declaration"
                    )));
                }
                if !boot_cls.supers.is_empty() || !boot_cls.methods.is_empty() {
                    let norm_preds = |preds: &[crate::tc::types::Pred]| -> Vec<(String, Vec<crate::tc::types::Ty>)> {
                        preds.iter().map(|p| (p.class.clone(), p.args.iter().map(|a| self.checker.normalize(a)).collect())).collect()
                    };
                    let bsupers = norm_preds(&boot_cls.supers);
                    let fsupers = norm_preds(&full.supers);
                    if bsupers.len() != fsupers.len() || !bsupers.iter().all(|p| fsupers.contains(p)) {
                        return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                            "Superclasses of class ‘{class}’ differ from its hs-boot declaration"
                        )));
                    }
                }
                if !boot_cls.methods.is_empty() {
                    if boot_cls.methods.len() != full.methods.len() {
                        return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                            "Methods of class ‘{class}’ differ from its hs-boot declaration"
                        )));
                    }
                    for (mkey, bscheme) in &boot_cls.methods {
                        let Some((_, fscheme)) = full.methods.iter().find(|(n, _)| n == mkey) else {
                            return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                                "Method ‘{}’ of class ‘{class}’ is missing from the implementing module",
                                crate::tc::types::unqualify(mkey),
                            )));
                        };
                        let bty = self.checker.normalize(&bscheme.ty);
                        let fty = self.checker.normalize(&fscheme.ty);
                        if bscheme.nvars != fscheme.nvars || bty != fty || bscheme.preds != fscheme.preds {
                            return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                                "The type of method ‘{}’ in class ‘{class}’ differs from its hs-boot declaration",
                                crate::tc::types::unqualify(mkey),
                            )));
                        }
                    }
                }
                for (method, _) in &boot_cls.methods {
                    let boot_default = boot_cls.defaults.contains_key(method);
                    let full_default = full.defaults.contains_key(method);
                    if full_default == boot_default || !full.methods.iter().any(|(name, _)| name == method) {
                        continue;
                    }
                    let method = crate::tc::types::unqualify(method);
                    let status = |has_default| if has_default { "has a default" } else { "has no default" };
                    return Err(crate::diagnostic::error(&shown, Some(&src), loc, &format!(
                        "The default for method ‘{method}’ in class ‘{class}’ differs from its hs-boot declaration\nImplementation: {}\nHs-boot file:   {}",
                        status(full_default), status(boot_default),
                    )));
                }
            }
            if !self.checker.complete_boot_instances(&boot_instances, &mut new_binds).map_err(|e| e.msg)? {
                snapshot = None;
            }
            let names: HashSet<&str> = new_binds.iter().map(|b| b.name.as_str()).collect();
            self.binds.retain(|b| !names.contains(b.name.as_str()));
        }
        Ok((dep_keys, completing_boot, boot_key, snapshot, warnings, new_binds))
        })();
        self.checker.visible_modules = prev_visible;
        let (dep_keys, completing_boot, boot_key, snapshot, warnings, new_binds) = checked?;
        let capi_prims = collect_capi_prims(&new_binds);
        self.record_capi_prims(&capi_prims, &mod_c_flags);
        if let Some(dep_keys) = dep_keys.filter(|_| !completing_boot || boot_key.is_some()) {
            self.keys.insert(module.to_string(), self.completed_key(module, &own_hash, &dep_keys, &boot_key));
            if let Some(snap) = snapshot {
                if let (Some(cf), Some(iface)) = (&cache_file, self.ifaces.get(module)) {
                    let _t_save = timing::scope("cache save");
                    let kinds = &self.checker.kinds;
                    let mut env = crate::cache::delta(&self.checker.env, &kinds.tycons, &snap, |k| kinds.resolve(k));
                    let metas = &self.checker.metas;
                    let complete = crate::cache::zonk_delta(&mut env, &|t| metas.zonk(t));
                    let mut entry = crate::cache::EntryMeta {
                        boot_key,
                        deps: dep_keys,
                        iface: iface.clone(),
                        env,
                        explicit_sigs: Vec::new(),
                        warnings,
                        capi_prims,
                        core_hash: String::new(),
                    };
                    if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                        let prefix = format!("{module}.");
                        let foreign: Vec<&str> = new_binds.iter().map(|b| b.name.as_str()).filter(|n| !n.starts_with(&prefix)).take(6).collect();
                        if !foreign.is_empty() {
                            eprintln!("cache: {module} saves others' bindings {foreign:?}");
                        }
                    }
                    if complete {
                        crate::cache::save_split(cf, &mut entry, &new_binds);
                    } else if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                        eprintln!("cache: {module} not saved: unsolved type variables");
                    }
                }
            }
        }
        self.push_binds(new_binds);
        self.module_deps.insert(module.to_string(), direct_deps);
        self.loaded.insert(module.to_string());
        self.sources.push((module.to_string(), path.clone(), home));
        if let Some(n) = std::env::var_os("HSC_DEBUG_SCHEME") {
            let n = n.to_string_lossy().to_string();
            if let Some(s) = self.checker.env.values.get(&n) {
                eprintln!("checked {module}: {n} :: {s:?}");
            }
        }
        Ok(())
    }

    fn record_capi_prims(&mut self, prims: &[String], mod_c_flags: &[String]) {
        for p in prims {
            self.capi_prim_flags
                .entry(p.clone())
                .or_insert_with(|| mod_c_flags.to_vec());
        }
    }

    fn load_dependency(
        &mut self,
        module: &Module,
        dep: &str,
        boot: bool,
        path: &Path,
        source: &str,
        requester_pkg: Option<&Path>,
    ) -> Result<(), String> {
        let result = if boot { self.load_boot_for(dep, requester_pkg) } else { self.load_for(dep, requester_pkg) };
        result.map_err(|err| {
            if err.starts_with(&format!("Could not find module ‘{dep}’")) {
                let loc = module.imports.iter().find(|i| i.module == dep).map_or(module.loc, |i| i.loc);
                crate::diagnostic::error(path, Some(source), loc, &err)
            } else {
                err
            }
        })
    }

    /// Loads a module from its cache entry, if the modules it imports (loaded first) are the
    /// ones it was checked against. Answers whether it did.
    fn use_cached(
        &mut self,
        module: &str,
        entry: crate::cache::EntryMeta,
        core_file: Option<PathBuf>,
        own_hash: &str,
        path: &Path,
        home: bool,
        pkg_dir: Option<&Path>,
        mod_c_flags: &[String],
    ) -> bool {
        // If a non-home module was cached with plain dependency names (e.g. `Prelude`) that are
        // shadowed by a home module in the current program, re-resolve via full compilation so
        // `resolve_module_imports` loads the package's dependency under a `_pkg_` key instead of
        // colliding with or pre-populating the home module's slot in `self.loaded`.
        if !home
            && entry.deps.iter().any(|(d, _)| {
                let dep = d.strip_prefix("{boot}").unwrap_or(d);
                self.find_module(dep).is_some_and(|f| f.home)
            })
        {
            return false;
        }
        if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
            eprintln!("cache: {module} needs {:?}", entry.deps.iter().map(|(d, _)| d.as_str()).collect::<Vec<_>>());
        }
        self.loading.push(module.to_string());
        for (dep, _) in &entry.deps {
            let loaded = match dep.strip_prefix("{boot}") {
                Some(b) => self.load_boot_for(b, pkg_dir),
                None => self.load_for(dep, pkg_dir),
            };
            if let Err(e) = loaded {
                if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                    eprintln!("cache: {module} not used: {dep}: {e}");
                }
                self.loading.pop();
                return false;
            }
        }
        self.loading.pop();
        let _t_apply = timing::scope("cache load");
        if !entry.deps.iter().all(|(d, k)| self.dependency_key(d).as_ref() == Some(k)) {
            return false;
        }
        let boot_key = self.boot_key(module);
        if entry.boot_key != boot_key || (self.booted.contains(module) && boot_key.is_none()) {
            return false;
        }
        if self.booted.contains(module) && !crate::cache::boot_cacheable(&self.checker.env, module) {
            return false;
        }
        // (The unifier keeps its own set of the families' names.)
        for (name, _) in &entry.env.families {
            self.checker.metas.families.insert(name.clone());
        }
        crate::cache::apply(&mut self.checker.env, &mut self.checker.kinds.tycons, entry.env);
        self.keys.insert(module.to_string(), self.completed_key(module, own_hash, &entry.deps, &entry.boot_key));
        self.module_deps.insert(
            module.to_string(),
            entry.deps.into_iter().map(|(d, _)| d).collect(),
        );
        self.insert_iface(module.to_string(), entry.iface);
        self.record_capi_prims(&entry.capi_prims, mod_c_flags);
        if let Some(core_path) = core_file {
            self.pending_core.push(PendingCore::Cached {
                path: core_path,
                boot_replace: self.booted.contains(module),
            });
        }
        self.loaded.insert(module.to_string());
        self.sources.push((module.to_string(), path.to_path_buf(), home));
        for warning in entry.warnings {
            eprintln!("{warning}");
        }
        if let Some(n) = std::env::var_os("HSC_DEBUG_SCHEME") {
            let n = n.to_string_lossy().to_string();
            if let Some(s) = self.checker.env.values.get(&n) {
                eprintln!("cached {module}: {n} :: {s:?}");
            }
        }
        true
    }

    /// Validates Safe Haskell import trust before splice expansion so that a `-XSafe` (or
    /// `import safe`) module cannot execute compile-time `IO` from an `Unsafe` quoter before
    /// the renamer rejects the unsafe import.
    fn check_import_safety(
        &self,
        m: &Module,
        exts: &Extensions,
        path: &Path,
        source: Option<&str>,
    ) -> Result<(), String> {
        let safe_mode = exts.safe_mode;
        if safe_mode != crate::syntax::extensions::SafeMode::Safe
            && !m.imports.iter().any(|imp| imp.safe)
        {
            return Ok(());
        }
        let check_one = |module: &str, loc: crate::syntax::ast::Loc| -> Result<(), String> {
            let Some(iface) = self.ifaces.get(module) else { return Ok(()) };
            if !iface.trust.is_safe_to_import() {
                let shown = self.real_name(module);
                let msg = format!(
                    "{shown}: Can't be safely imported!\nThe module itself isn't safe."
                );
                return Err(crate::diagnostic::error(path, source, loc, &msg));
            }
            Ok(())
        };
        let has_explicit_prelude = m.imports.iter().any(|imp| self.real_name(&imp.module) == "Prelude");
        if safe_mode == crate::syntax::extensions::SafeMode::Safe
            && exts.is_on("ImplicitPrelude")
            && self.real_name(&m.name) != "Prelude"
            && !has_explicit_prelude
        {
            check_one("Prelude", m.loc)?;
        }
        for imp in &m.imports {
            if safe_mode == crate::syntax::extensions::SafeMode::Safe || imp.safe {
                check_one(&imp.module, imp.loc)?;
            }
        }
        Ok(())
    }

    /// Runs the Template Haskell splices and quasi-quotations of a module, whose imports are
    /// loaded, and puts what they produce in their place (see `crate::th`). When `replay` is
    /// provided (from an `.hi` interface), replays those pre-recorded splice outputs instead of
    /// executing compile-time code.
    fn expand_splices(
        &mut self,
        m: &mut Module,
        exts: &Extensions,
        path: &Path,
        mut replay: Option<VecDeque<(char, String)>>,
    ) -> Result<(), String> {
        let _t_splices = (exts.is_on("TemplateHaskell") || exts.is_on("QuasiQuotes"))
            .then(|| timing::scope("splices"));
        if exts.warnings.any_unused() {
            let refs = crate::th::collect_splice_refs(m);
            if !refs.is_empty() {
                self.splice_refs.entry(m.name.clone()).or_default().extend(refs);
            }
        }
        for d in &m.decls {
            if let Decl::Splice(_, loc) = d {
                self.splice_locs.entry(m.name.clone()).or_default().insert(*loc);
            }
        }
        let mut recorded: Option<Vec<(char, String)>> = if replay.is_none() { Some(Vec::new()) } else { None };
        let mut q_state: Option<crate::th::QVal> = None;
        let groups_end = self.expand_decl_splices(m, exts, path, &mut recorded, replay.as_mut(), &mut q_state)?;
        self.expand_expr_splices(m, exts, path, groups_end, Some(&mut recorded), replay.as_mut(), &mut q_state)?;
        if let Some(recs) = recorded {
            if !recs.is_empty() {
                self.recorded_splices.insert(m.name.clone(), recs);
            }
        }
        Ok(())
    }

    /// The declaration splices of a module, in order: each runs with the declarations before it
    /// compiled (under the module's own name, so that `''T` names them as they will be named),
    /// and the declarations it produces take its place.
    /// Answers where the last declaration group ends (what a declaration splice produced last),
    /// which the expression splices after it may refer to.
    fn expand_decl_splices(
        &mut self,
        m: &mut Module,
        exts: &Extensions,
        path: &Path,
        recorded: &mut Option<Vec<(char, String)>>,
        mut replay: Option<&mut VecDeque<(char, String)>>,
        q_state: &mut Option<crate::th::QVal>,
    ) -> Result<usize, String> {
        let allow_th = exts.is_on("TemplateHaskell");
        let allow_qq = exts.is_on("QuasiQuotes");
        if !(allow_th || allow_qq) {
            return Ok(0);
        }
        fn has_duplicate_decl_names(decls: &[Decl]) -> bool {
            fn walk<'a>(
                ds: &'a [Decl],
                types: &mut std::collections::HashSet<&'a str>,
                sigs: &mut std::collections::HashSet<&'a str>,
            ) -> bool {
                for d in ds {
                    match d {
                        Decl::Class(cd) => {
                            if !types.insert(cd.name.as_str()) {
                                return true;
                            }
                        }
                        Decl::Data(dd) => {
                            if !types.insert(dd.name.as_str()) {
                                return true;
                            }
                        }
                        Decl::TypeSyn { name, .. } | Decl::TypeFamily { name, .. } => {
                            if !types.insert(name.as_str()) {
                                return true;
                            }
                        }
                        Decl::Sig { names, .. } => {
                            for n in names {
                                if !sigs.insert(n.as_str()) {
                                    return true;
                                }
                            }
                        }
                        Decl::Many(inner) => {
                            if walk(inner, types, sigs) {
                                return true;
                            }
                        }
                        _ => {}
                    }
                }
                false
            }
            let mut types = std::collections::HashSet::new();
            let mut sigs = std::collections::HashSet::new();
            walk(decls, &mut types, &mut sigs)
        }
        let mut groups_end = 0;
        let mut skip_batch: usize = 0;
        while let Some(i) = m
            .decls
            .iter()
            .position(|d| matches!(d, Decl::Splice(e, _) if allow_th || (allow_qq && crate::th::is_dec_quasiquote(e))))
        {
            // The declarations before the splice(s) may have expression splices of their own
            // (which may also call `addTopDecls`, shifting the splice index).
            let mut before = Module { decls: m.decls[..i].to_vec(), ..m.clone() };
            self.expand_expr_splices(&mut before, exts, path, groups_end, Some(recorded), replay.as_deref_mut(), q_state)?;
            m.decls.splice(..i, before.decls.iter().cloned());
            let i = before.decls.len();
            if let Some(q) = replay.as_deref_mut() {
                let Decl::Splice(_, loc) = m.decls[i] else { unreachable!() };
                let Some(('D', line)) = q.pop_front() else {
                    return Err(format!("{}:{}:{}: error:\n    internal: missing recorded declaration splice", path.display(), loc.line, loc.col));
                };
                let generated = crate::th::replay_decs(&line, loc)
                    .map_err(|e| format!("{}:{}:{}: error:\n    {e}", path.display(), loc.line, loc.col))?;
                groups_end = i + generated.len();
                m.decls.splice(i..=i, generated);
                continue;
            }
            // (The top handler too, for a native run of the splices.)
            for lib in [
                "GHC.Internal.TH.Syntax",
                "GHC.Internal.TH.Lib",
                "GHC.Internal.TH.Lift",
                "GHC.Internal.TH.Quote",
                "GHC.Internal.IO.Unsafe",
                "GHC.Internal.TopHandler",
            ] {
                if self.find_module(lib).is_some() {
                    self.load(lib)?;
                }
            }
            self.load_booted_for_splice()?;
            // A contiguous run of declaration splices (like generics-sop's 196 `deriveGeneric`
            // calls) can run in a single splice module and runtime when none quotes a class
            // (which could observe instances generated by an earlier splice in the run). If the
            // batch fails to compile or run (e.g. a later splice refers to a type generated by an
            // earlier one) or emits duplicate declarations (e.g. consecutive `makeFields` calls
            // whose `lookupTypeName` could not see classes generated by earlier splices in the
            // batch), fall back to running the run one splice at a time.
            let mut j = i;
            let mut batch = Vec::new();
            while let Some(Decl::Splice(body, loc)) = m.decls.get(j) {
                if !(allow_th || (allow_qq && crate::th::is_dec_quasiquote(body))) {
                    break;
                }
                batch.push(crate::th::Splice {
                    kind: crate::th::SpliceKind::Dec,
                    body: body.clone(),
                    loc: *loc,
                    locals: Vec::new(),
                });
                j += 1;
            }
            if batch.len() > 1 && skip_batch == 0 {
                let bodies: Vec<&crate::syntax::ast::Expr> = batch.iter().map(|s| &s.body).collect();
                if self.quoted_classes(&bodies, &[], "", &[], &[]).is_empty() {
                    let mut trial_q = q_state.clone();
                    if let Ok((generated, recs)) = self.run_decl_splice_batch(m, &before.decls, &batch, exts, path, &mut trial_q) {
                        if !has_duplicate_decl_names(&generated) {
                            *q_state = trial_q;
                            if let Some(list) = recorded {
                                if let Some(lines) = recs {
                                    list.extend(lines.into_iter().map(|s| ('D', s)));
                                } else {
                                    *recorded = None;
                                }
                            }
                            groups_end = i + generated.len();
                            m.decls.splice(i..j, generated);
                            continue;
                        }
                        skip_batch = batch.len();
                    }
                }
            }
            skip_batch = skip_batch.saturating_sub(1);
            let (generated, recs) = self.run_decl_splice_batch(m, &before.decls, &batch[..1], exts, path, q_state)?;
            if let Some(list) = recorded {
                if let Some(lines) = recs {
                    list.extend(lines.into_iter().map(|s| ('D', s)));
                } else {
                    *recorded = None;
                }
            }
            groups_end = i + generated.len();
            m.decls.splice(i..=i, generated);
        }
        Ok(groups_end)
    }

    /// Compiles and runs one or more declaration splices in a temporary splice module, restoring
    /// the checker environment and bindings afterwards so the real module starts clean.
    fn run_decl_splice_batch(
        &mut self,
        m: &Module,
        before: &[Decl],
        splices: &[crate::th::Splice],
        exts: &Extensions,
        path: &Path,
        q_state: &mut Option<crate::th::QVal>,
    ) -> Result<(Vec<Decl>, Option<Vec<String>>), String> {
        // Splices and quasi-quotations inside a declaration splice's body run first, as in GHC
        // (e.g. `share [mkPersist sqlSettings] [persistLowerCase|...|]`): expanding them here
        // ensures both the splice module and its reify table see the expanded expressions.
        let mut expanded_splices: Vec<crate::th::Splice> = splices.to_vec();
        let mut extra_top_decls: Vec<Decl> = Vec::new();
        let allow_th = exts.is_on("TemplateHaskell");
        if (allow_th || exts.is_on("QuasiQuotes"))
            && expanded_splices.iter().any(|s| crate::th::has_expr_splices(&s.body, allow_th))
        {
            let mut tmp = Module { decls: before.to_vec(), ..m.clone() };
            for (k, s) in expanded_splices.iter().enumerate() {
                tmp.decls.push(Decl::Fun {
                    name: format!("hsc'decl_splice_body{k}"),
                    clauses: vec![crate::syntax::ast::Clause {
                        pats: Vec::new(),
                        rhs: crate::syntax::ast::Rhs {
                            body: crate::syntax::ast::Body::Plain(s.body.clone()),
                            wheres: Vec::new(),
                        },
                        loc: s.loc,
                        end: s.loc,
                    }],
                    loc: s.loc,
                });
            }
            self.expand_expr_splices(&mut tmp, exts, path, before.len(), None, None, q_state)?;
            let body_end = before.len() + expanded_splices.len();
            if tmp.decls.len() > body_end {
                extra_top_decls = tmp.decls.split_off(body_end);
            }
            for (s, d) in expanded_splices.iter_mut().zip(tmp.decls.into_iter().skip(before.len())) {
                if let Decl::Fun { mut clauses, .. } = d {
                    if let Some(cl) = clauses.pop() {
                        if let crate::syntax::ast::Body::Plain(e) = cl.rhs.body {
                            s.body = e;
                        }
                    }
                }
            }
        }
        let locs: Vec<crate::syntax::ast::Loc> = expanded_splices.iter().map(|s| s.loc).collect();
        let first = locs[0];
        let bodies: Vec<&crate::syntax::ast::Expr> = expanded_splices.iter().map(|s| &s.body).collect();
        self.materialize_binds()?;
        let bind_names = self.th_names_from_binds(&bodies, &m.imports);
        let (imported, reached) = self.quoted_types_closure(&bodies, &m.imports, &m.name, before, &bind_names);
        let mut classes = self.quoted_classes(&bodies, &m.imports, &m.name, before, &bind_names);
        classes.extend(reached);
        let table = crate::th::reify_table(before, &m.name, &imported, classes, first);
        let lookup_data = crate::rename::splice_scope(m, before, exts, &self.ifaces);
        let setup = crate::th::splice_setup(
            &exts.names(),
            &self.splice_fixities(before, &m.name, &imported),
            &self.splice_roles(before, &m.name, &imported, exts),
            &lookup_data,
            first,
        );
        let smod = crate::th::decl_splices_module(m, before.to_vec(), &expanded_splices, table, setup, &path.display().to_string());
        let mark = self.binds.len();
        let user_module = self.checker.user_module;
        let saved_env = self.checker.env.clone();
        let saved_kinds = self.checker.kinds.clone();
        let saved_families = self.checker.metas.families.clone();
        let q_in = q_state.clone();
        let run = (|| -> Result<(Vec<Decl>, Option<Vec<String>>, Option<crate::th::QVal>), String> {
            let mut sex = exts.clone();
            sex.safe_mode = crate::syntax::extensions::SafeMode::None;
            self.compile_module(smod, sex, path, None, None)?;
            let pre = self.reify_values(&m.name, true, &bodies, &m.imports, &bind_names, exts, path, first)?;
            let pre_io = pre.as_ref().map(|p| format!("{p}IO"));
            match crate::th::run_decl_splices(&self.binds, &|b| self.program_c_code(b, &[]), &m.name, locs.clone(), pre, q_in.clone()) {
                Err(e) if e == crate::th::SPLICE_BUDGET => {
                    self.native_splices(&m.name, expanded_splices.len(), pre_io)
                        .and_then(|out| crate::th::native_decs(&out, locs))
                        .map(|(ds, recs)| (ds, recs, q_in))
                }
                r => r,
            }
            .map_err(|e| format!("{}:{}:{}: error:\n    {e}", path.display(), first.line, first.col))
        })();
        // The module is compiled for real afterwards; discard everything the temporary splice
        // module added so instances, families and bindings do not accumulate across splices.
        self.checker.user_module = user_module;
        self.checker.env = saved_env;
        self.checker.kinds = saved_kinds;
        self.checker.metas.families = saved_families;
        self.binds.truncate(mark);
        self.remove_iface(&m.name);
        let (mut generated, mut recs, next_q) = run?;
        *q_state = next_q;
        if !extra_top_decls.is_empty() {
            generated.extend(extra_top_decls);
            recs = None;
        }
        Ok((generated, recs))
    }

    /// The C code linked with a program of `binds` besides its Haskell code: the command line's
    /// objects (first: where a package defines a symbol of theirs too, theirs is taken), the
    /// packages' C sources, the wrappers of its capi imports, package archives and RTS shims,
    /// followed by library search dirs, C libraries, and linker options (`-hsc-libdir=`,
    /// `-hsc-lib=`, `-hsc-ldopt=`, `self.link_opts`, and `link_opts`).
    pub fn program_c_code(&self, binds: &[TopBind], link_opts: &[String]) -> Result<Vec<(PathBuf, Vec<String>)>, String> {
        let mut c_sources: Vec<(PathBuf, Vec<String>)> = self.objects.iter().map(|o| (o.clone(), Vec::new())).collect();
        c_sources.extend(self.c_sources.iter().cloned());
        // The capi wrappers include the packages' headers: their include directories are searched.
        let mut capi_flags = self.c_flags.clone();
        for f in &self.flags {
            if f.starts_with("-I") && !capi_flags.contains(f) {
                capi_flags.push(f.clone());
            }
        }
        c_sources.extend(capi_sources(binds, &capi_flags, &self.capi_prim_flags)?);
        if let Some(stub) = export_source(binds)? {
            c_sources.push(stub);
        }
        // Emit all package archives and C objects BEFORE any `-L`/`-l`/linker flags so `--as-needed`
        // (and single-pass static archive resolution) always sees undefined symbols from archives
        // before the shared libraries (e.g. `-lz` for `libHSzlib.a`) that satisfy them.
        let mut pkg_lib_dirs = Vec::new();
        let mut pkg_libs = Vec::new();
        let mut pkg_ld_opts = Vec::new();
        for f in &self.flags {
            if let Some(a) = f.strip_prefix("-hsc-archive=") {
                c_sources.push((PathBuf::from(a), Vec::new()));
            } else if let Some(d) = f.strip_prefix("-hsc-libdir=") {
                pkg_lib_dirs.push((PathBuf::from(format!("-L{d}")), Vec::new()));
            } else if let Some(l) = f.strip_prefix("-hsc-lib=") {
                pkg_libs.push((PathBuf::from(format!("-l{l}")), Vec::new()));
            } else if let Some(opt) = f.strip_prefix("-hsc-ldopt=") {
                pkg_ld_opts.push((PathBuf::from(opt), Vec::new()));
            }
        }
        // Their (weak) definitions, in every program.
        c_sources.push((default_lib_dir().join("rts").join("hsc-rts-shim.c"), Vec::new()));
        c_sources.extend(pkg_lib_dirs);
        c_sources.extend(pkg_libs);
        c_sources.extend(pkg_ld_opts);
        c_sources.extend(self.link_opts.iter().map(|o| (PathBuf::from(o), Vec::new())));
        c_sources.extend(link_opts.iter().map(|o| (PathBuf::from(o), Vec::new())));
        Ok(c_sources)
    }

    /// Runs the splices of a compiled splice module as a native program (built beside the current
    /// directory and removed after), answering what it printed: one result per splice.
    fn native_splices(&self, module: &str, count: usize, pre_io: Option<String>) -> Result<String, String> {
        let t = std::time::Instant::now();
        let mut binds = self.binds.clone();
        binds.push(crate::core::TopBind { name: "hsc$main".into(), body: crate::th::native_splice_main(module, count, pre_io) });
        // Match `compile_with`: inline primop wrappers and eliminate alias thunks so pointer
        // identity (`reallyUnsafePtrEquality#` / `sameMutVar#` / `casArray#`) is preserved in
        // natively executed TH splices (e.g. `effectful-core`'s `requireInScopeSetup`).
        crate::core::opt::inline_prim_wrappers(&mut binds);
        crate::core::opt::base_sized_prims(&mut binds);
        crate::core::opt::eliminate_alias_thunks(&mut binds);
        static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        // In hsc's cache directory (a compilation killed while it runs leaves nothing in the
        // project); old ones are removed.
        let base = cache_dir("splices");
        if let Ok(entries) = std::fs::read_dir(&base) {
            for e in entries.flatten() {
                let old = e.metadata().and_then(|m| m.modified()).ok().and_then(|t| t.elapsed().ok()).is_some_and(|age| age.as_secs() > 3600);
                if old {
                    let _ = std::fs::remove_dir_all(e.path());
                }
            }
        }
        let dir = base.join(format!("{}-{n}", std::process::id()));
        std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
        let exe = dir.join("splices");
        let c_sources = self.program_c_code(&binds, &[])?;
        let numeric = numeric_params_for(&self.checker.env, &binds);
        let result = write_native_with(&exe.display().to_string(), &binds, &c_sources, &numeric).and_then(|()| {
            let t_run = std::time::Instant::now();
            let out = std::process::Command::new(&exe).output().map_err(|e| format!("{}: {e}", exe.display()))?;
            if std::env::var_os("HSC_TIME_SPLICES").is_some() {
                eprintln!("splice program built in {:?}, ran in {:?}", t_run - t, t_run.elapsed());
            }
            let stderr = String::from_utf8_lossy(&out.stderr);
            if !out.status.success() {
                return Err(format!("Exception when trying to run compile-time code:\n  {}", stderr.trim_end()));
            }
            eprint!("{stderr}");
            Ok(String::from_utf8_lossy(&out.stdout).to_string())
        });
        let _ = std::fs::remove_dir_all(&dir);
        if std::env::var_os("HSC_TIME_SPLICES").is_some() {
            eprintln!("splices of {module} run natively in {:?}", t.elapsed());
        }
        result
    }

    /// Compiles the module that gives `reify` the types of the values of `module` checked so far
    /// (the declarations before its splices), answering the binding that sets them; the caller
    /// drops the module's bindings with the splice module's.
    fn reify_values(
        &mut self,
        module: &str,
        include_own: bool,
        bodies: &[&crate::syntax::ast::Expr],
        imports: &[crate::syntax::ast::Import],
        bind_names: &[(bool, String, String)],
        exts: &Extensions,
        path: &Path,
        loc: crate::syntax::ast::Loc,
    ) -> Result<Option<String>, String> {
        let mut values: Vec<(String, String, crate::tc::types::Scheme)> = Vec::new();
        let mut seen: HashSet<(String, String)> = HashSet::new();
        let mut push_val = |def_mod: &str, occ: &str, s: &crate::tc::types::Scheme| {
            if occ.starts_with("hsc'") || occ.starts_with('$') {
                return;
            }
            let key = (def_mod.to_string(), occ.to_string());
            if seen.insert(key.clone()) {
                values.push((key.0, key.1, s.clone()));
            }
        };
        if include_own {
            let prefix = format!("{module}.");
            for (k, s) in &self.checker.env.values {
                if let Some(occ) = k.strip_prefix(&prefix) {
                    let plain = occ.starts_with(|c: char| c.is_lowercase() || c == '_')
                        && occ.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '\'');
                    if plain {
                        push_val(module, occ, s);
                    }
                }
            }
        }
        // Collect cross-module values referenced via quoted names ('foo), embedded TH names in
        // splice helpers (mkNameG_v / NameG VarName / lookupValueName), or string literals.
        let mut wants: Vec<(Option<String>, String)> = Vec::new();
        for (is_tc, m, o) in bind_names {
            if !*is_tc {
                wants.push(((!m.is_empty()).then(|| m.clone()), o.clone()));
            }
        }
        for q in crate::th::quoted_values(bodies) {
            let qual = q.qual.as_deref().map(|m| m.trim_start_matches("%G:").to_string());
            wants.push((qual, q.name));
        }
        for s in crate::th::splice_string_lits(bodies) {
            let (qual, occ) = match s.rfind('.') {
                Some(i) if i > 0 && s[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < s.len() => {
                    (Some(s[..i].to_string()), &s[i + 1..])
                }
                _ => (None, s.as_str()),
            };
            if occ.starts_with(|c: char| c.is_lowercase() || c == '_') {
                wants.push((qual, occ.to_string()));
            }
        }
        for (qual, occ) in wants {
            if let Some(m) = qual {
                let full = format!("{m}.{occ}");
                if let Some(s) = self.checker.env.values.get(&full) {
                    push_val(&m, &occ, s);
                } else if let Some(iface) = self.ifaces.get(&m) {
                    for e in &iface.exports {
                        if e.kind.is_value() && e.occ() == occ {
                            let gfull = format!("{}.{}", e.global.module, e.global.name);
                            if let Some(s) = self.checker.env.values.get(&gfull) {
                                push_val(&e.global.module, &e.global.name, s);
                            }
                        }
                    }
                }
                // Also resolve through import aliases (e.g. `import Foo as F` -> `F.bar`).
                for imp in imports {
                    let alias = imp.alias.as_deref().unwrap_or(imp.module.as_str());
                    if alias == m {
                        if let Some(iface) = self.ifaces.get(&imp.module) {
                            for e in &iface.exports {
                                if e.kind.is_value() && e.occ() == occ {
                                    let gfull = format!("{}.{}", e.global.module, e.global.name);
                                    if let Some(s) = self.checker.env.values.get(&gfull) {
                                        push_val(&e.global.module, &e.global.name, s);
                                    }
                                }
                            }
                        }
                    }
                }
            } else {
                for imp in imports {
                    if imp.qualified {
                        continue;
                    }
                    if let Some(iface) = self.ifaces.get(&imp.module) {
                        for e in &iface.exports {
                            if e.kind.is_value() && e.occ() == occ {
                                let gfull = format!("{}.{}", e.global.module, e.global.name);
                                if let Some(s) = self.checker.env.values.get(&gfull) {
                                    push_val(&e.global.module, &e.global.name, s);
                                }
                            }
                        }
                    }
                }
            }
        }
        if values.is_empty() {
            return Ok(None);
        }
        values.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.cmp(&b.1)));
        static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let name = format!("HscReifyValues{}", COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed));
        let refs: Vec<(String, String, &crate::tc::types::Scheme)> = values.iter().map(|(m, n, s)| (m.clone(), n.clone(), s)).collect();
        let vm = crate::th::reify_values_module(&refs, &name, loc);
        let mut exts = exts.clone();
        exts.safe_mode = crate::syntax::extensions::SafeMode::None;
        exts.apply("NoImplicitPrelude")?;
        self.compile_module(vm, exts, path, None, None)?;
        self.remove_iface(&name);
        Ok(Some(format!("{name}.{}", crate::th::REIFY_VALUES)))
    }

    /// The data types of other modules that splices quote by name (`''T`), which `reify` may be
    /// asked about: their declarations, with their modules.
    /// The types `reify` may be asked about in the splices: those they quote, and every type their
    /// constructors' fields mention, transitively (th-reify-many walks them all): the data types
    /// of other modules, and the `reify` entries of the synonyms and primitive types reached.
    /// Names are followed with their modules where known (a field of another module's type is
    /// renamed; `IntMap.Key` is not `IntSet.Key`).
    /// Scans materialized Core bindings referenced by splice bodies (e.g. `structNames :: [TH.Name]`
    /// or imported TH helpers calling `reify` / `reifyInstances ''Show`) for embedded TH name
    /// constructions (`mkNameG_tc`, `mkNameG_d`, `mkNameG`, `NameG`, `mkName`, `mkNameS`,
    /// `mkNameQ`, `lookupTypeName`, `lookupValueName`, `lookupName`, `qLookupName`), returning
    /// `(is_tc, module, occ)` pairs where `module` is empty for unqualified names.
    fn th_names_from_binds(
        &self,
        bodies: &[&crate::syntax::ast::Expr],
        imports: &[crate::syntax::ast::Import],
    ) -> Vec<(bool, String, String)> {
        use crate::core::{Alt, Core, Lit};
        use crate::syntax::ast::{Body, Expr, OpItem, QName, Rhs, Stmt};

        fn collect_rhs(rhs: &Rhs, out: &mut Vec<QName>) {
            match &rhs.body {
                Body::Plain(x) => collect_vars(x, out),
                Body::Guarded(gs) => {
                    for (ss, x) in gs {
                        collect_stmts(ss, out);
                        collect_vars(x, out);
                    }
                }
            }
            collect_decls(&rhs.wheres, out);
        }
        fn collect_decls(ds: &[Decl], out: &mut Vec<QName>) {
            for d in ds {
                match d {
                    Decl::Fun { clauses, .. } => {
                        for c in clauses {
                            collect_rhs(&c.rhs, out);
                        }
                    }
                    Decl::PatBind { rhs, .. } => collect_rhs(rhs, out),
                    Decl::MultBind { decl, .. } => collect_decls(std::slice::from_ref(decl.as_ref()), out),
                    Decl::IPBind { expr, .. } | Decl::Splice(expr, _) => collect_vars(expr, out),
                    Decl::Many(inner) => collect_decls(inner, out),
                    _ => {}
                }
            }
        }
        fn collect_vars(e: &Expr, out: &mut Vec<QName>) {
            match e {
                Expr::Var(q, _) => out.push(q.clone()),
                Expr::App(f, a) | Expr::ViewPat(f, a, _) => {
                    collect_vars(f, out);
                    collect_vars(a, out);
                }
                Expr::OrPat(alts, _) => {
                    for a in alts {
                        collect_vars(a, out);
                    }
                }
                Expr::OpChain(items, _) => {
                    for it in items {
                        match it {
                            OpItem::Operand(x) => collect_vars(x, out),
                            OpItem::Op(q, _) => out.push(q.clone()),
                            OpItem::Neg(_) => {}
                        }
                    }
                }
                Expr::TyApp(x, _, _)
                | Expr::Sig(x, _, _)
                | Expr::AsPat(_, x, _)
                | Expr::LazyPat(x, _)
                | Expr::BangPat(x, _)
                | Expr::Splice(_, x, _)
                | Expr::Quote(_, Some(x), _) => collect_vars(x, out),
                Expr::Lam(_, b, _) => collect_vars(b, out),
                Expr::Let(ds, b, _) => {
                    collect_decls(ds, out);
                    collect_vars(b, out);
                }
                Expr::If(c, t, f, _) => {
                    collect_vars(c, out);
                    collect_vars(t, out);
                    collect_vars(f, out);
                }
                Expr::MultiIf(gs, _) => {
                    for (ss, x) in gs {
                        collect_stmts(ss, out);
                        collect_vars(x, out);
                    }
                }
                Expr::Case(s, alts, _) => {
                    collect_vars(s, out);
                    for a in alts {
                        collect_rhs(&a.rhs, out);
                    }
                }
                Expr::LamCase(alts, _) => {
                    for a in alts {
                        collect_rhs(&a.rhs, out);
                    }
                }
                Expr::Do(ss, _) | Expr::QDo(_, ss, _) => collect_stmts(ss, out),
                Expr::List(xs, _) => xs.iter().for_each(|x| collect_vars(x, out)),
                Expr::Tuple(xs, _) => xs.iter().flatten().for_each(|x| collect_vars(x, out)),
                Expr::ArithSeq { from, then, to, .. } => {
                    collect_vars(from, out);
                    if let Some(x) = then { collect_vars(x, out); }
                    if let Some(x) = to { collect_vars(x, out); }
                }
                Expr::ListComp(b, branches, _) => {
                    collect_vars(b, out);
                    branches.iter().for_each(|ss| collect_stmts(ss, out));
                }
                Expr::LeftSection(x, op, _) | Expr::RightSection(op, x, _) => {
                    out.push(op.clone());
                    collect_vars(x, out);
                }
                Expr::RecCon { fields, .. } => {
                    for (_, v) in fields {
                        if let Some(x) = v { collect_vars(x, out); }
                    }
                }
                Expr::RecUpd(r, fields, _) => {
                    collect_vars(r, out);
                    for (_, v) in fields {
                        if let Some(x) = v { collect_vars(x, out); }
                    }
                }
                _ => {}
            }
        }
        fn collect_stmts(ss: &[Stmt], out: &mut Vec<QName>) {
            for s in ss {
                match s {
                    Stmt::Bind { expr, .. } | Stmt::Expr { expr, .. } => collect_vars(expr, out),
                    Stmt::Let { decls, .. } => collect_decls(decls, out),
                }
            }
        }

        let mut refs = Vec::new();
        for b in bodies {
            collect_vars(b, &mut refs);
        }
        if refs.is_empty() || self.binds.is_empty() {
            return Vec::new();
        }
        let bind_map: HashMap<&str, &Core> = self.binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
        let mut queue: Vec<String> = Vec::new();
        for q in &refs {
            if let Some(m) = q.qual.as_deref().and_then(|s| s.strip_prefix("%G:")) {
                let key = format!("{m}.{}", q.name);
                if bind_map.contains_key(key.as_str()) {
                    queue.push(key);
                }
                continue;
            }
            for imp in imports {
                let alias = imp.alias.as_deref().unwrap_or(imp.module.as_str());
                let matches_qual = match &q.qual {
                    Some(qual) => qual == alias,
                    None => !imp.qualified,
                };
                if !matches_qual {
                    continue;
                }
                let Some(iface) = self.ifaces.get(&imp.module) else { continue };
                for e in &iface.exports {
                    if e.kind.is_value() && e.occ() == q.name {
                        let key = format!("{}.{}", e.global.module, e.global.name);
                        if bind_map.contains_key(key.as_str()) {
                            queue.push(key);
                        }
                    }
                }
            }
        }
        if queue.is_empty() {
            return Vec::new();
        }

        fn split_core_apps<'a>(mut c: &'a Core) -> (&'a Core, Vec<&'a Core>) {
            let mut args = Vec::new();
            while let Core::App(f, a) = c {
                args.push(a.as_ref());
                c = f.as_ref();
            }
            args.reverse();
            (c, args)
        }
        fn core_str<'a>(
            c: &'a Core,
            locals: &HashMap<&'a str, &'a Core>,
            binds: &HashMap<&'a str, &'a Core>,
            depth: usize,
        ) -> Option<String> {
            if depth > 8 {
                return None;
            }
            match c {
                Core::Lit(Lit::Str(s) | Lit::Addr(s)) => Some(s.clone()),
                Core::App(..) => {
                    let (head, args) = split_core_apps(c);
                    match (head, args.as_slice()) {
                        (Core::Var(v), [a])
                            if v.ends_with(".unpackCString#")
                                || v.ends_with(".unpackCStringUtf8#")
                                || v.ends_with(".fromString")
                                || v.ends_with(".mkOccName")
                                || v.ends_with(".mkModName")
                                || v.ends_with(".mkPkgName") =>
                        {
                            core_str(a, locals, binds, depth + 1)
                        }
                        (Core::Var(v), [_, a]) if v.ends_with(".fromString") => {
                            core_str(a, locals, binds, depth + 1)
                        }
                        _ => None,
                    }
                }
                Core::Con(con, args)
                    if args.len() == 1
                        && (con.ends_with(".OccName")
                            || con.ends_with(".ModName")
                            || con.ends_with(".PkgName")) =>
                {
                    core_str(&args[0], locals, binds, depth + 1)
                }
                Core::Var(v) => {
                    if let Some(&rhs) = locals.get(v.as_str()).or_else(|| binds.get(v.as_str())) {
                        core_str(rhs, locals, binds, depth + 1)
                    } else {
                        None
                    }
                }
                _ => None,
            }
        }
        fn ns_kind<'a>(
            c: &'a Core,
            locals: &HashMap<&'a str, &'a Core>,
            binds: &HashMap<&'a str, &'a Core>,
            depth: usize,
        ) -> Option<bool> {
            if depth > 8 {
                return None;
            }
            match c {
                Core::Con(n, _) | Core::Var(n) if n.ends_with(".TcClsName") => Some(true),
                Core::Con(n, _) | Core::Var(n) if n.ends_with(".DataName") || n.ends_with(".VarName") => Some(false),
                Core::Var(v) => locals
                    .get(v.as_str())
                    .or_else(|| binds.get(v.as_str()))
                    .copied()
                    .and_then(|rhs| ns_kind(rhs, locals, binds, depth + 1)),
                _ => None,
            }
        }
        fn core_bool<'a>(
            c: &'a Core,
            locals: &HashMap<&'a str, &'a Core>,
            binds: &HashMap<&'a str, &'a Core>,
            depth: usize,
        ) -> Option<bool> {
            if depth > 8 {
                return None;
            }
            match c {
                Core::Con(n, _) | Core::Var(n) if n.ends_with(".True") => Some(true),
                Core::Con(n, _) | Core::Var(n) if n.ends_with(".False") => Some(false),
                Core::Var(v) => locals
                    .get(v.as_str())
                    .or_else(|| binds.get(v.as_str()))
                    .copied()
                    .and_then(|rhs| core_bool(rhs, locals, binds, depth + 1)),
                _ => None,
            }
        }
        fn split_qual_name(s: String) -> (String, String) {
            if let Some(i) = s.rfind('.') {
                if i > 0 && s[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < s.len() {
                    return (s[..i].to_string(), s[i + 1..].to_string());
                }
            }
            (String::new(), s)
        }
        fn extract_name_pair<'a>(
            occ_arg: &'a Core,
            flav_arg: &'a Core,
            locals: &HashMap<&'a str, &'a Core>,
            binds: &HashMap<&'a str, &'a Core>,
            found: &mut Vec<(bool, String, String)>,
        ) -> bool {
            let mut flav = flav_arg;
            for _ in 0..8 {
                match flav {
                    Core::Var(v) => {
                        if let Some(&rhs) = locals.get(v.as_str()).or_else(|| binds.get(v.as_str())) {
                            flav = rhs;
                        } else {
                            break;
                        }
                    }
                    _ => break,
                }
            }
            match flav {
                Core::Con(ng, ng_args) if ng.ends_with(".NameG") && ng_args.len() == 3 => {
                    if let (Some(is_tc), Some(m), Some(o)) = (
                        ns_kind(&ng_args[0], locals, binds, 0),
                        core_str(&ng_args[2], locals, binds, 0),
                        core_str(occ_arg, locals, binds, 0),
                    ) {
                        found.push((is_tc, m, o));
                        return true;
                    }
                }
                Core::App(..) => {
                    let (head, ng_args) = split_core_apps(flav);
                    if let Core::Var(ng) = head {
                        if ng.ends_with(".NameG") && ng_args.len() == 3 {
                            if let (Some(is_tc), Some(m), Some(o)) = (
                                ns_kind(ng_args[0], locals, binds, 0),
                                core_str(ng_args[2], locals, binds, 0),
                                core_str(occ_arg, locals, binds, 0),
                            ) {
                                found.push((is_tc, m, o));
                                return true;
                            }
                        } else if ng.ends_with(".NameQ") && ng_args.len() == 1 {
                            if let (Some(m), Some(o)) = (
                                core_str(ng_args[0], locals, binds, 0),
                                core_str(occ_arg, locals, binds, 0),
                            ) {
                                found.push((true, m, o));
                                return true;
                            }
                        }
                    }
                }
                Core::Con(nq, nq_args) if nq.ends_with(".NameQ") && nq_args.len() == 1 => {
                    if let (Some(m), Some(o)) = (
                        core_str(&nq_args[0], locals, binds, 0),
                        core_str(occ_arg, locals, binds, 0),
                    ) {
                        found.push((true, m, o));
                        return true;
                    }
                }
                Core::Con(ns, _) | Core::Var(ns) if ns.ends_with(".NameS") => {
                    if let Some(o) = core_str(occ_arg, locals, binds, 0) {
                        found.push((true, String::new(), o));
                        return true;
                    }
                }
                _ => {}
            }
            false
        }
        fn is_stdlib_bind(name: &str) -> bool {
            name.starts_with("GHC.")
                || name.starts_with("Prelude.")
                || name.starts_with("Data.List.")
                || name.starts_with("Data.Maybe.")
                || name.starts_with("Control.Monad.")
                || name.starts_with("Builtin.")
        }
        #[allow(clippy::too_many_arguments)]
        fn scan_core<'a>(
            c: &'a Core,
            locals: &mut HashMap<&'a str, &'a Core>,
            binds: &HashMap<&'a str, &'a Core>,
            queue: &mut Vec<String>,
            found: &mut Vec<(bool, String, String)>,
        ) {
            match c {
                Core::App(..) => {
                    let (head, args) = split_core_apps(c);
                    if let Core::Var(f) = head {
                        if args.len() == 3 && (f.ends_with(".mkNameG_tc") || f.ends_with(".mkNameG_d") || f.ends_with(".mkNameG_v")) {
                            if let (Some(m), Some(o)) = (
                                core_str(args[1], locals, binds, 0),
                                core_str(args[2], locals, binds, 0),
                            ) {
                                found.push((f.ends_with(".mkNameG_tc"), m, o));
                                return;
                            }
                        } else if args.len() == 4 && f.ends_with(".mkNameG") {
                            if let (Some(is_tc), Some(m), Some(o)) = (
                                ns_kind(args[0], locals, binds, 0),
                                core_str(args[2], locals, binds, 0),
                                core_str(args[3], locals, binds, 0),
                            ) {
                                found.push((is_tc, m, o));
                                return;
                            }
                        } else if args.len() == 2 && f.ends_with(".Name") {
                            if extract_name_pair(args[0], args[1], locals, binds, found) {
                                return;
                            }
                        } else if args.len() == 1
                            && (f.ends_with(".mkName")
                                || f.ends_with(".mkNameS")
                                || f.ends_with(".lookupTypeName")
                                || f.ends_with(".lookupValueName"))
                        {
                            if let Some(s) = core_str(args[0], locals, binds, 0) {
                                let (m, o) = split_qual_name(s);
                                found.push((!f.ends_with(".lookupValueName"), m, o));
                                return;
                            }
                        } else if args.len() == 2 && f.ends_with(".mkNameQ") {
                            if let (Some(m), Some(o)) = (
                                core_str(args[0], locals, binds, 0),
                                core_str(args[1], locals, binds, 0),
                            ) {
                                found.push((true, m, o));
                                return;
                            }
                        } else if (args.len() == 2 && f.ends_with(".lookupName"))
                            || (args.len() == 3 && f.ends_with(".qLookupName"))
                        {
                            if let (Some(is_tc), Some(s)) = (
                                core_bool(args[args.len() - 2], locals, binds, 0),
                                core_str(args[args.len() - 1], locals, binds, 0),
                            ) {
                                let (m, o) = split_qual_name(s);
                                found.push((is_tc, m, o));
                                return;
                            }
                        }
                    }
                    scan_core(head, locals, binds, queue, found);
                    for a in args {
                        scan_core(a, locals, binds, queue, found);
                    }
                }
                Core::Con(con, args) => {
                    if con.ends_with(".Name") && args.len() == 2
                        && extract_name_pair(&args[0], &args[1], locals, binds, found)
                    {
                        return;
                    }
                    for a in args {
                        scan_core(a, locals, binds, queue, found);
                    }
                }
                Core::Var(v) => {
                    if !is_stdlib_bind(v) && binds.contains_key(v.as_str()) {
                        queue.push(v.clone());
                    }
                }
                Core::Lam(_, b) => scan_core(b, locals, binds, queue, found),
                Core::Let(bs, b) => {
                    let mut added = Vec::new();
                    for (n, rhs) in bs {
                        if !locals.contains_key(n.as_str()) {
                            locals.insert(n.as_str(), rhs);
                            added.push(n.as_str());
                        }
                    }
                    for (_, rhs) in bs {
                        scan_core(rhs, locals, binds, queue, found);
                    }
                    scan_core(b, locals, binds, queue, found);
                    for n in added {
                        locals.remove(n);
                    }
                }
                Core::Case(s, _, alts) => {
                    scan_core(s, locals, binds, queue, found);
                    for a in alts {
                        let body = match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                        };
                        scan_core(body, locals, binds, queue, found);
                    }
                }
                Core::Prim(_, args) => {
                    for a in args {
                        scan_core(a, locals, binds, queue, found);
                    }
                }
                Core::Lit(_) | Core::Fail(_) => {}
            }
        }

        let mut visited: HashSet<String> = HashSet::new();
        let mut found: Vec<(bool, String, String)> = Vec::new();
        while let Some(name) = queue.pop() {
            if visited.len() >= 4000 || !visited.insert(name.clone()) {
                continue;
            }
            if let Some(body) = bind_map.get(name.as_str()) {
                let mut locals = HashMap::new();
                scan_core(body, &mut locals, &bind_map, &mut queue, &mut found);
            }
        }
        found
    }

    fn quoted_types_closure(
        &self,
        bodies: &[&crate::syntax::ast::Expr],
        imports: &[crate::syntax::ast::Import],
        current: &str,
        local_decls: &[Decl],
        bind_names: &[(bool, String, String)],
    ) -> (Vec<(String, crate::syntax::ast::DataDecl)>, Vec<crate::syntax::ast::Expr>) {
        use crate::syntax::ast::{ConFields, Type};
        // A name to follow: its module when known, and its occurrence.
        type Want = (Option<String>, String);
        fn want(q: &crate::syntax::ast::QName) -> Want {
            (q.qual.as_deref().map(|m| m.trim_start_matches("%G:").to_string()), q.name.clone())
        }
        fn names(t: &Type, out: &mut Vec<Want>) {
            match t {
                Type::Con(q, _) => out.push(want(q)),
                Type::App(f, a) | Type::Fun(f, a) => {
                    names(f, out);
                    names(a, out);
                }
                Type::MultFun(m, f, a) => {
                    names(m, out);
                    names(f, out);
                    names(a, out);
                }
                Type::List(e, _) => names(e, out),
                Type::Tuple(ts, _) => ts.iter().for_each(|x| names(x, out)),
                Type::Forall { body: b, .. } | Type::Qual(_, b) => names(b, out),
                Type::Sig(x, _) => names(x, out),
                Type::OpChain(items, _) => {
                    for it in items {
                        match it {
                            crate::syntax::ast::TypeOpItem::Operand(x) => names(x, out),
                            crate::syntax::ast::TypeOpItem::Op(q, _) => out.push(want(q)),
                        }
                    }
                }
                _ => {}
            }
        }
        fn ty_names(t: &crate::tc::types::Ty, out: &mut Vec<Want>) {
            use crate::tc::types::Ty;
            match t {
                Ty::Con(c) => {
                    if c.starts_with('#') {
                        return;
                    }
                    let occ = crate::tc::types::unqualify(c);
                    let m = c[..c.len() - occ.len()].trim_end_matches('.');
                    out.push(((!m.is_empty()).then(|| m.to_string()), occ.to_string()));
                }
                Ty::App(f, a) => {
                    ty_names(f, out);
                    ty_names(a, out);
                }
                _ => {}
            }
        }
        fn is_data_rep_type(mut t: &Type) -> bool {
            while let Type::App(f, _) = t {
                t = f;
            }
            matches!(t, Type::Con(q, _) if q.name.starts_with("R:"))
        }
        let split = |key: &str| -> (String, String) {
            let occ = crate::tc::types::unqualify(key).to_string();
            (key[..key.len() - occ.len()].trim_end_matches('.').to_string(), occ)
        };
        // The data types and synonyms by occurrence, once (including local declarations before
        // the splice, whose constructor fields may refer to imported types that `reify` visits).
        let current_mod = current.to_string();
        let mut data: HashMap<&str, Vec<(&str, &crate::syntax::ast::DataDecl)>> = HashMap::new();
        for (module, dd) in self.checker.env.data_decls.values() {
            data.entry(dd.name.as_str()).or_default().push((module.as_str(), dd));
        }
        let mut local_syns: HashMap<&str, Vec<&Type>> = HashMap::new();
        let mut local_fam_types: HashMap<&str, Vec<&Type>> = HashMap::new();
        let mut local_type_insts: HashMap<&str, Vec<(Option<&str>, &crate::syntax::ast::TypeEquation)>> = HashMap::new();
        fn add_local<'a>(
            ds: &'a [Decl],
            cur: &'a str,
            data: &mut HashMap<&'a str, Vec<(&'a str, &'a crate::syntax::ast::DataDecl)>>,
            local_syns: &mut HashMap<&'a str, Vec<&'a Type>>,
            local_fam_types: &mut HashMap<&'a str, Vec<&'a Type>>,
            local_type_insts: &mut HashMap<&'a str, Vec<(Option<&'a str>, &'a crate::syntax::ast::TypeEquation)>>,
        ) {
            for d in ds {
                match d {
                    Decl::Data(dd) => data.entry(dd.name.as_str()).or_default().push((cur, dd)),
                    Decl::TypeSyn { name, rhs, .. } => local_syns.entry(name.as_str()).or_default().push(rhs),
                    Decl::TypeFamily { name, equations: Some(eqs), data: false, .. } => {
                        let entry = local_fam_types.entry(name.as_str()).or_default();
                        for eq in eqs {
                            entry.extend(eq.args.iter());
                            entry.push(&eq.rhs);
                        }
                    }
                    Decl::TypeInstance { name, equation, .. } if !is_data_rep_type(&equation.rhs) => {
                        let entry = local_fam_types.entry(name.name.as_str()).or_default();
                        entry.extend(equation.args.iter());
                        entry.push(&equation.rhs);
                        local_type_insts
                            .entry(name.name.as_str())
                            .or_default()
                            .push((name.qual.as_deref(), equation));
                    }
                    Decl::Instance(id) => {
                        for idecl in &id.decls {
                            if matches!(idecl, Decl::TypeInstance { .. } | Decl::Many(_)) {
                                add_local(std::slice::from_ref(idecl), cur, data, local_syns, local_fam_types, local_type_insts);
                            }
                        }
                    }
                    Decl::Many(inner) => add_local(inner, cur, data, local_syns, local_fam_types, local_type_insts),
                    _ => {}
                }
            }
        }
        add_local(local_decls, &current_mod, &mut data, &mut local_syns, &mut local_fam_types, &mut local_type_insts);
        let mut syns: HashMap<String, Vec<(String, &crate::tc::env::Synonym)>> = HashMap::new();
        for (key, syn) in self.checker.env.synonyms.iter() {
            let (m, occ) = split(key);
            syns.entry(occ).or_default().push((m, syn));
        }
        let loc = bodies.first().map(|b| b.loc()).unwrap_or_default();
        let mut cons: HashMap<&str, Vec<(&String, &str)>> = HashMap::new();
        for (module, dd) in self.checker.env.data_decls.values() {
            for c in &dd.cons {
                cons.entry(c.name.as_str()).or_default().push((module, dd.name.as_str()));
            }
        }
        // A quoted constructor (`'C1`) may be reified, and then its type (th-abstraction's
        // `reifyDatatype`): every type with a constructor of that name (the qualifier may be an
        // import's alias). First in the work list, so taken last: splices quote many
        // constructors, and the quoted types come first within the closure's budget.
        let mut work: Vec<Want> = Vec::new();
        // Local declarations before the splice may mention imported types that an imported TH
        // macro looks up via `lookupTypeName` (e.g. lsp-types' `makeRegHelper`). Push them first
        // so explicitly quoted types have priority within the closure budget.
        fn seed_local(ds: &[Decl], cur: &str, work: &mut Vec<Want>) {
            for d in ds {
                match d {
                    Decl::Data(dd) => work.push((Some(cur.to_string()), dd.name.clone())),
                    Decl::TypeSyn { name, .. } => work.push((Some(cur.to_string()), name.clone())),
                    Decl::TypeFamily { name, data: false, .. } => work.push((Some(cur.to_string()), name.clone())),
                    Decl::Class(cd) => {
                        for cdecl in &cd.decls {
                            if let Decl::TypeFamily { name, data: false, .. } = cdecl {
                                work.push((Some(cur.to_string()), name.clone()));
                            }
                        }
                    }
                    Decl::Many(inner) => seed_local(inner, cur, work),
                    _ => {}
                }
            }
        }
        seed_local(local_decls, &current_mod, &mut work);
        for q in crate::th::quoted_values(bodies) {
            for (m, tname) in cons.get(q.name.as_str()).into_iter().flatten() {
                work.push((Some((*m).clone()), (*tname).to_string()));
            }
        }
        for (is_tc, m, o) in bind_names {
            if *is_tc {
                let qual = (!m.is_empty()).then(|| m.clone());
                work.push((qual, o.clone()));
            } else if let Some(parents) = cons.get(o.as_str()) {
                for (pm, tname) in parents {
                    work.push((Some((*pm).clone()), (*tname).to_string()));
                }
            }
        }
        work.extend(crate::th::quoted_types(bodies).into_iter().map(|q| (q.qual.map(|m| m.trim_start_matches("%G:").to_string()), q.name)));
        // The data and type families of other modules by occurrence, with their modules.
        let mut data_families: HashMap<String, Vec<(String, &crate::tc::env::FamilyInfo)>> = HashMap::new();
        let mut type_families: HashMap<String, Vec<(String, &crate::tc::env::FamilyInfo)>> = HashMap::new();
        for (key, info) in self.checker.env.families.iter() {
            let is_data = info.data || info.equations.iter().any(|q| matches!(q.rhs.split_apps().0, crate::tc::types::Ty::Con(c) if c.contains("R:")));
            let (m, occ) = split(key);
            if m != current {
                if is_data {
                    data_families.entry(occ).or_default().push((m, info));
                } else {
                    type_families.entry(occ).or_default().push((m, info));
                }
            }
        }
        // String literals in splice bodies may be passed to `lookupTypeName` / `lookupValueName`
        // and then to `reify`; seed any matching known types, synonyms, families, or data constructors.
        for s in crate::th::splice_string_lits(bodies) {
            let (qual, occ) = match s.rfind('.') {
                Some(i) if i > 0 && s[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < s.len() => {
                    (Some(s[..i].to_string()), &s[i + 1..])
                }
                _ => (None, s.as_str()),
            };
            if data.contains_key(occ) || syns.contains_key(occ) || data_families.contains_key(occ) || type_families.contains_key(occ) {
                work.push((qual.clone(), occ.to_string()));
            }
            if let Some(parents) = cons.get(occ) {
                for (m, tname) in parents {
                    work.push((Some((*m).clone()), (*tname).to_string()));
                }
            }
        }
        // The types in the instance heads of quoted classes (`instance Lift Int8`) may be reified
        // too (th-reify-many checks each type it meets against them); a few hundred at most.
        let mut seeded = 0usize;
        for (_, n) in work.clone() {
            for (key, _) in self.checker.env.classes.iter().filter(|(k, _)| crate::tc::types::unqualify(k) == n) {
                for inst in self.checker.env.instances.for_class(key).filter(|i| self.checker.is_instance_visible(i)) {
                    if seeded >= 400 {
                        break;
                    }
                    seeded += 1;
                    inst.head.iter().for_each(|h| ty_names(h, &mut work));
                }
            }
        }
        let mut seen: std::collections::HashSet<Want> = std::collections::HashSet::new();
        let mut seen_type_fams: std::collections::HashSet<(String, String)> = std::collections::HashSet::new();
        let mut out: Vec<(String, crate::syntax::ast::DataDecl)> = Vec::new();
        let mut extra = Vec::new();
        while let Some(want) = work.pop() {
            if seen.len() > 4000 || !seen.insert(want.clone()) {
                continue;
            }
            let (module, n) = &want;
            // A promoted data constructor (`'Method_...`) referenced in a GADT result or kind:
            // pull in its owning data type so `reify` on the constructor succeeds.
            if let Some(bare) = n.strip_prefix('\'') {
                if let Some(parents) = cons.get(bare) {
                    let in_named = module.as_deref().is_some_and(|w| parents.iter().any(|(m, _)| m.as_str() == w));
                    for (m, tname) in parents {
                        if !in_named || module.as_deref() == Some(m.as_str()) {
                            work.push((Some((*m).clone()), (*tname).to_string()));
                        }
                    }
                }
                continue;
            }
            // A data instance's representation type (`R:Nullary5_1`) stands for its family.
            if n.starts_with("R:") {
                for (key, info) in self.checker.env.families.iter() {
                    let rep_of = |q: &crate::tc::env::FamEqn| matches!(q.rhs.split_apps().0, crate::tc::types::Ty::Con(c) if crate::tc::types::unqualify(c) == n);
                    if info.equations.iter().any(rep_of) {
                        let (m, occ) = split(key);
                        work.push((Some(m), occ));
                    }
                }
                continue;
            }
            // Another module's data family: its instances' representation declarations.
            // (Without a module, a data type or synonym of the same name is looked at too.)
            let data_family = data_families.get(n).into_iter().flatten().find(|(m, _)| module.as_deref().is_none_or(|w| w == m));
            if let Some((m, info)) = data_family {
                let (m, occ) = (m.clone(), n.clone());
                let mut insts = Vec::new();
                for q in &info.equations {
                    let crate::tc::types::Ty::Con(c) = q.rhs.split_apps().0 else { continue };
                    let (rep_module, rep) = split(c);
                    let decl = data.get(rep.as_str()).into_iter().flatten().find(|(dm, _)| rep_module.is_empty() || *dm == rep_module);
                    if let Some((dm, dd)) = decl {
                        for c in &dd.cons {
                            match &c.fields {
                                ConFields::Positional(fs) => fs.iter().for_each(|f| names(&f.ty, &mut work)),
                                ConFields::Record(groups) => groups.iter().for_each(|(_, f)| names(&f.ty, &mut work)),
                            }
                            if let Some(res) = &c.gadt_result {
                                names(res, &mut work);
                            }
                        }
                        insts.push(((*dm).to_string(), q, *dd));
                    }
                }
                extra.extend(crate::th::imported_data_family_entries(&m, &occ, info.arity, &insts, loc));
                if module.is_some() {
                    continue;
                }
            }
            // The module named, if it has the name (a local declaration's qualifier may be an
            // import's alias instead: then any module's).
            let in_named = module.as_deref().is_some_and(|w| {
                data.get(n.as_str()).into_iter().flatten().any(|(m, _)| *m == w)
                    || syns.get(n).into_iter().flatten().any(|(m, _)| m == w)
                    || type_families.get(n).into_iter().flatten().any(|(m, _)| m == w)
            });
            let fits = |m: &str| !in_named || module.as_deref() == Some(m);
            let mut found = false;
            for (m, dd) in data.get(n.as_str()).into_iter().flatten().filter(|(m, _)| fits(m)) {
                found = true;
                let mut fields = Vec::new();
                for tv in &dd.tyvars {
                    if let Some(k) = &tv.kind {
                        names(k, &mut fields);
                    }
                }
                for c in &dd.cons {
                    match &c.fields {
                        ConFields::Positional(fs) => fs.iter().for_each(|f| names(&f.ty, &mut fields)),
                        ConFields::Record(groups) => groups.iter().for_each(|(_, f)| names(&f.ty, &mut fields)),
                    }
                    if let Some(res) = &c.gadt_result {
                        names(res, &mut fields);
                    }
                    c.context.iter().for_each(|p| names(p, &mut fields));
                }
                work.extend(fields);
                if *m != current && !out.iter().any(|(om, d)| om == *m && d.name == dd.name) {
                    out.push(((*m).to_string(), (*dd).clone()));
                }
            }
            if fits(current) {
                for rhs in local_syns.get(n.as_str()).into_iter().flatten() {
                    found = true;
                    names(rhs, &mut work);
                }
                for ty in local_fam_types.get(n.as_str()).into_iter().flatten() {
                    found = true;
                    names(ty, &mut work);
                }
            }
            // A synonym (`String`), type family, or primitive type (`Int#`): entries of their own.
            for (m, syn) in syns.get(n).into_iter().flatten().filter(|(m, _)| fits(m)) {
                found = true;
                extra.push(crate::th::synonym_entry(m, n, syn, loc));
                ty_names(&syn.rhs, &mut work);
            }
            for (m, info) in type_families.get(n).into_iter().flatten().filter(|(m, _)| fits(m)) {
                found = true;
                if !seen_type_fams.insert((m.clone(), n.clone())) {
                    continue;
                }
                for q in &info.equations {
                    if !info.closed && q.default {
                        continue;
                    }
                    q.args.iter().for_each(|a| ty_names(a, &mut work));
                    ty_names(&q.rhs, &mut work);
                }
                let key = format!("{m}.{n}");
                let kind = self.checker.kinds.tycons.get(&key).map(|k| self.checker.kinds.resolve(k));
                let local_eqns: Vec<&crate::syntax::ast::TypeEquation> = if info.closed {
                    Vec::new()
                } else {
                    local_type_insts
                        .get(n.as_str())
                        .into_iter()
                        .flatten()
                        .filter(|(qual, _)| {
                            qual.as_deref().is_none_or(|q| {
                                q == m.as_str()
                                    || imports.iter().any(|imp| imp.module == *m && imp.alias.as_deref() == Some(q))
                            })
                        })
                        .map(|(_, eq)| *eq)
                        .collect()
                };
                for eq in &local_eqns {
                    eq.args.iter().for_each(|a| names(a, &mut work));
                    names(&eq.rhs, &mut work);
                }
                extra.push(crate::th::imported_type_family_entry(m, n, info, kind.as_ref(), &local_eqns, current, loc));
            }
            if !found && n.ends_with('#') {
                extra.push(crate::th::prim_entry(n, loc));
            }
        }
        (out, extra)
    }

    /// The `reify` entries of classes visible to splices: quoted classes (`''Lift`), classes
    /// referenced by imported TH bindings, classes exported by imported modules (for imported TH
    /// macros calling `reifyInstances`), the module's own classes, and their superclasses, each
    /// as `ClassI` with their visible instances so far.
    fn quoted_classes(
        &self,
        bodies: &[&crate::syntax::ast::Expr],
        imports: &[crate::syntax::ast::Import],
        current: &str,
        before: &[Decl],
        bind_names: &[(bool, String, String)],
    ) -> Vec<crate::syntax::ast::Expr> {
        let loc = bodies.first().map(|b| b.loc()).unwrap_or_default();
        let mut found: Vec<(String, &crate::tc::env::ClassInfo, Vec<&crate::tc::env::InstInfo>)> = Vec::new();
        let mut seen_keys: HashSet<String> = HashSet::new();
        let mut wanted_keys: Vec<String> = Vec::new();
        for q in crate::th::quoted_types(bodies) {
            for (key, info) in self.checker.env.classes.iter() {
                if crate::tc::types::unqualify(key) != q.name || !seen_keys.insert(info.name.clone()) {
                    continue;
                }
                let module = key[..key.len() - q.name.len()].trim_end_matches('.').to_string();
                let insts: Vec<&crate::tc::env::InstInfo> = self
                    .checker
                    .env
                    .instances
                    .for_class(key)
                    .filter(|i| self.checker.is_instance_visible(i))
                    .collect();
                for sup in &info.supers {
                    wanted_keys.push(sup.class.clone());
                }
                found.push((module, info, insts));
            }
        }
        let push_named_class = |qual: Option<&str>, occ: &str, out: &mut Vec<String>| {
            if let Some(q) = qual {
                let key = format!("{q}.{occ}");
                if self.checker.env.classes.contains_key(&key) {
                    out.push(key);
                    return;
                }
                let real_mod = imports
                    .iter()
                    .find(|imp| imp.alias.as_deref() == Some(q) || imp.module == q)
                    .map(|imp| imp.module.as_str())
                    .unwrap_or(q);
                if let Some(iface) = self.ifaces.get(real_mod) {
                    for e in &iface.exports {
                        if e.occ() == occ {
                            let ekey = format!("{}.{}", e.global.module, e.global.name);
                            if self.checker.env.classes.contains_key(&ekey) {
                                out.push(ekey);
                            }
                        }
                    }
                }
            } else {
                for key in self.checker.env.classes.keys() {
                    if crate::tc::types::unqualify(key) == occ {
                        out.push(key.clone());
                    }
                }
            }
        };
        for (is_tc, m, o) in bind_names {
            if *is_tc {
                let qual = (!m.is_empty()).then_some(m.as_str());
                push_named_class(qual, o.as_str(), &mut wanted_keys);
            }
        }
        if !current.is_empty() {
            for s in crate::th::splice_string_lits(bodies) {
                let (qual, occ) = match s.rfind('.') {
                    Some(i) if i > 0 && s[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < s.len() => {
                        (Some(&s[..i]), &s[i + 1..])
                    }
                    _ => (None, s.as_str()),
                };
                push_named_class(qual, occ, &mut wanted_keys);
            }
        }
        for imp in imports {
            if let Some(iface) = self.ifaces.get(&imp.module) {
                for e in &iface.exports {
                    let key = format!("{}.{}", e.global.module, e.global.name);
                    if self.checker.env.classes.contains_key(&key) {
                        wanted_keys.push(key);
                    }
                }
            }
        }
        let prefix = format!("{current}.");
        for key in self.checker.env.classes.keys() {
            if key.starts_with(&prefix) {
                wanted_keys.push(key.clone());
            }
        }
        while let Some(key) = wanted_keys.pop() {
            if let Some(info) = self.checker.env.classes.get(&key) {
                if !seen_keys.insert(info.name.clone()) {
                    continue;
                }
                for sup in &info.supers {
                    if !seen_keys.contains(&sup.class) {
                        wanted_keys.push(sup.class.clone());
                    }
                }
                let occ = crate::tc::types::unqualify(&key);
                let module = key[..key.len() - occ.len()].trim_end_matches('.').to_string();
                let insts: Vec<&crate::tc::env::InstInfo> = self
                    .checker
                    .env
                    .instances
                    .for_class(&key)
                    .filter(|i| self.checker.is_instance_visible(i))
                    .collect();
                found.push((module, info, insts));
            }
        }
        let mut local_insts = Vec::new();
        fn collect_insts<'a>(ds: &'a [Decl], out: &mut Vec<&'a crate::syntax::ast::InstDecl>) {
            for d in ds {
                match d {
                    Decl::Instance(id) => out.push(id),
                    Decl::Many(inner) => collect_insts(inner, out),
                    _ => {}
                }
            }
        }
        collect_insts(before, &mut local_insts);
        crate::th::class_entries(&found, &local_insts, loc)
    }

    /// The fixities a splice's `reifyFixity` answers from: the module's own (its declarations so
    /// far) and those of the modules whose types it may reify.
    fn splice_fixities(
        &self,
        own: &[Decl],
        module: &str,
        imported: &[(String, crate::syntax::ast::DataDecl)],
    ) -> Vec<(String, String, crate::syntax::ast::Assoc, u8)> {
        let mut out = Vec::new();
        fn walk(ds: &[Decl], module: &str, out: &mut Vec<(String, String, crate::syntax::ast::Assoc, u8)>) {
            for d in ds {
                match d {
                    Decl::Fixity { assoc, prec, ops, .. } => {
                        out.extend(ops.iter().map(|op| (module.to_string(), op.clone(), *assoc, *prec)));
                    }
                    Decl::Class(cd) => walk(&cd.decls, module, out),
                    Decl::Many(inner) => walk(inner, module, out),
                    _ => {}
                }
            }
        }
        walk(own, module, &mut out);
        let mut modules: Vec<&str> = imported.iter().map(|(m, _)| m.as_str()).collect();
        modules.sort();
        modules.dedup();
        for m in modules {
            if let Some(iface) = self.ifaces.get(m) {
                for (g, (assoc, prec)) in &iface.fixities {
                    if g.module == m {
                        out.push((m.to_string(), g.name.clone(), *assoc, *prec));
                    }
                }
            }
        }
        out
    }

    /// The resolved roles (explicit annotations and inferred roles) for local and imported types
    /// that a splice may query via `reifyRoles`.
    fn splice_roles(
        &self,
        own: &[Decl],
        module: &str,
        imported: &[(String, crate::syntax::ast::DataDecl)],
        exts: &Extensions,
    ) -> Vec<(String, String, Vec<crate::syntax::ast::Role>)> {
        use crate::syntax::ast::{ConFields, DataDecl, Role, Type, TypeOpItem};
        fn collect_tvs(ty: &Type, out: &mut HashSet<String>) {
            match ty {
                Type::Var(v, _) => {
                    out.insert(v.clone());
                }
                Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
                    collect_tvs(a, out);
                    collect_tvs(b, out);
                }
                Type::MultFun(a, m, b) => {
                    collect_tvs(a, out);
                    collect_tvs(m, out);
                    collect_tvs(b, out);
                }
                Type::List(inner, _) => collect_tvs(inner, out),
                Type::Tuple(ts, _) => {
                    for t in ts {
                        collect_tvs(t, out);
                    }
                }
                Type::Forall { binders, body, .. } => {
                    for b in binders {
                        if let Some(k) = &b.kind {
                            collect_tvs(k, out);
                        }
                    }
                    collect_tvs(body, out);
                }
                Type::Qual(ctx, body) => {
                    for c in ctx {
                        collect_tvs(c, out);
                    }
                    collect_tvs(body, out);
                }
                Type::OpChain(items, _) => {
                    for item in items {
                        if let TypeOpItem::Operand(t) = item {
                            collect_tvs(t, out);
                        }
                    }
                }
                Type::Con(..) | Type::Lit(..) | Type::Wild(_) | Type::Splice(..) => {}
            }
        }
        fn local_invisible_kind_count(dd: &DataDecl, has_kind_sig: bool, poly_kinds: bool) -> usize {
            if !poly_kinds || has_kind_sig {
                return 0;
            }
            let visible: HashSet<&str> = dd.tyvars.iter().map(|tv| tv.name.as_str()).collect();
            let mut explicit_kvars: HashSet<String> = HashSet::new();
            for tv in &dd.tyvars {
                if let Some(k) = &tv.kind {
                    collect_tvs(k, &mut explicit_kvars);
                }
            }
            explicit_kvars.retain(|k| !visible.contains(k.as_str()));
            let mut used: HashSet<String> = HashSet::new();
            for c in &dd.context {
                collect_tvs(c, &mut used);
            }
            for con in &dd.cons {
                for c in &con.context {
                    collect_tvs(c, &mut used);
                }
                match &con.fields {
                    ConFields::Positional(fs) => {
                        for f in fs {
                            collect_tvs(&f.ty, &mut used);
                        }
                    }
                    ConFields::Record(rfs) => {
                        for (_, f) in rfs {
                            collect_tvs(&f.ty, &mut used);
                        }
                    }
                }
                if let Some(res) = &con.gadt_result {
                    collect_tvs(res, &mut used);
                }
            }
            let unannotated_phantom = dd
                .tyvars
                .iter()
                .filter(|tv| tv.kind.is_none() && !used.contains(&tv.name))
                .count();
            explicit_kvars.len() + unannotated_phantom
        }
        let mut out = Vec::new();
        let mut local_annots: HashMap<String, Vec<Role>> = HashMap::new();
        let mut local_kind_sigs: HashSet<String> = HashSet::new();
        let mut local_datas: Vec<&DataDecl> = Vec::new();
        fn walk<'a>(
            ds: &'a [Decl],
            annots: &mut HashMap<String, Vec<Role>>,
            kind_sigs: &mut HashSet<String>,
            datas: &mut Vec<&'a DataDecl>,
        ) {
            for d in ds {
                match d {
                    Decl::RoleAnnotation { name, roles, .. } => {
                        annots.insert(name.name.clone(), roles.clone());
                    }
                    Decl::KindSig { name, .. } => {
                        kind_sigs.insert(name.clone());
                    }
                    Decl::Data(dd) => {
                        datas.push(dd);
                    }
                    Decl::Many(inner) => walk(inner, annots, kind_sigs, datas),
                    _ => {}
                }
            }
        }
        walk(own, &mut local_annots, &mut local_kind_sigs, &mut local_datas);
        let poly_kinds = exts.is_on("PolyKinds");
        for dd in local_datas {
            let name = dd.name.clone();
            let key = format!("{module}.{name}");
            let mut visible_roles = self.checker.resolved_tycon_roles(&key, dd.tyvars.len());
            if let Some(annot) = local_annots.get(&name) {
                for (i, &r) in annot.iter().enumerate() {
                    if r != Role::Infer {
                        if let Some(slot) = visible_roles.get_mut(i) {
                            *slot = r;
                        }
                    }
                }
            }
            let n_kind = match self.checker.kinds.tycons.get(&key) {
                Some(k) => crate::tc::kinds::count_gens(k),
                None => local_invisible_kind_count(dd, local_kind_sigs.contains(&name), poly_kinds),
            };
            let mut roles = vec![Role::Nominal; n_kind];
            roles.extend(visible_roles);
            out.push((module.to_string(), name, roles));
        }
        for (m, dd) in imported {
            let key = format!("{m}.{}", dd.name);
            let n_kind = self
                .checker
                .kinds
                .tycons
                .get(&key)
                .map_or(0, crate::tc::kinds::count_gens);
            let mut roles = vec![Role::Nominal; n_kind];
            roles.extend(self.checker.resolved_tycon_roles(&key, dd.tyvars.len()));
            out.push((m.clone(), dd.name.clone(), roles));
        }
        out
    }

    /// The expression splices of a module. Those after a declaration splice may refer to the
    /// declarations of the groups before it (the first `groups_end`): they are compiled with
    /// those, under the module's own name.
    fn expand_expr_splices(
        &mut self,
        m: &mut Module,
        exts: &Extensions,
        path: &Path,
        groups_end: usize,
        mut recorded: Option<&mut Option<Vec<(char, String)>>>,
        replay: Option<&mut VecDeque<(char, String)>>,
        q_state: &mut Option<crate::th::QVal>,
    ) -> Result<(), String> {
        let allow_th = exts.is_on("TemplateHaskell");
        if !(allow_th || exts.is_on("QuasiQuotes")) || !crate::th::has_splices(m, allow_th) {
            return Ok(());
        }
        let record_fields = crate::rename::record_fields_in_scope(m, &m.decls, exts, &self.ifaces);
        let groups_end = groups_end.min(m.decls.len());
        // The splices of the declarations after the last group; those before it have run.
        let mut later = Module { decls: m.decls.split_off(groups_end), ..m.clone() };
        let splices = crate::th::take_splices(&mut later, allow_th, Some(&record_fields));
        let earlier = m.decls.clone();
        m.decls.extend(later.decls);
        if splices.is_empty() {
            return Ok(());
        }
        let locs: Vec<crate::syntax::ast::Loc> = splices.iter().map(|s| s.loc).collect();
        self.splice_locs
            .entry(m.name.clone())
            .or_default()
            .extend(locs.iter().copied());
        let first = locs.first().copied().unwrap_or(m.loc);
        if let Some(q) = replay {
            let mut lines = Vec::with_capacity(splices.len());
            for loc in &locs {
                let Some(('E', line)) = q.pop_front() else {
                    return Err(format!("{}:{}:{}: error:\n    internal: missing recorded expression splice", path.display(), loc.line, loc.col));
                };
                lines.push(line);
            }
            let joined = lines.join("\n");
            let results = crate::th::replay_exps(&joined, locs)
                .map_err(|e| format!("{}:{}:{}: error:\n    {e}", path.display(), first.line, first.col))?;
            crate::th::fill_splices(m, &results);
            return Ok(());
        }
        for lib in [
            "GHC.Internal.TH.Syntax",
            "GHC.Internal.TH.Lib",
            "GHC.Internal.TH.Lift",
            "GHC.Internal.TH.Quote",
            "GHC.Internal.IO.Unsafe",
            "GHC.Internal.TopHandler",
        ] {
            if self.find_module(lib).is_some() {
                self.load(lib)?;
            }
        }
        // The splices run with everything loaded so far, so the modules known only by their
        // boot files are compiled first.
        let tb = std::time::Instant::now();
        self.load_booted_for_splice()?;
        if std::env::var_os("HSC_TIME_SPLICES").is_some() {
            eprintln!("booted modules: {:?}", tb.elapsed());
        }
        let t0 = std::time::Instant::now();
        let timing = std::env::var_os("HSC_TIME_SPLICES").is_some();
        let lookup_data = crate::rename::splice_scope(m, &m.decls, exts, &self.ifaces);
        static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let own = !earlier.is_empty();
        let name = if own { m.name.clone() } else { format!("HscSplice{n}") };
        let kinds: Vec<crate::th::SpliceKind> = splices.iter().map(|s| s.kind).collect();
        let bodies: Vec<&crate::syntax::ast::Expr> = splices.iter().map(|s| &s.body).collect();
        self.materialize_binds()?;
        let bind_names = self.th_names_from_binds(&bodies, &m.imports);
        let (imported, reached) = self.quoted_types_closure(&bodies, &m.imports, &m.name, &earlier, &bind_names);
        let mut classes = self.quoted_classes(&bodies, &m.imports, &m.name, &earlier, &bind_names);
        classes.extend(reached);
        let table = crate::th::reify_table(&earlier, &m.name, &imported, classes, first);
        let setup = crate::th::splice_setup(
            &exts.names(),
            &self.splice_fixities(&earlier, &m.name, &imported),
            &self.splice_roles(&earlier, &m.name, &imported, exts),
            &lookup_data,
            first,
        );
        let mut smod = crate::th::splice_module(m, &splices, &name, table, setup, &path.display().to_string());
        let earlier_len = earlier.len();
        smod.decls.splice(0..0, earlier);
        // Splices and quasi-quotations inside a splice's body run first, as in GHC (path's
        // `$(TH.lift ([OsPath.pstr|.|] <> ..))`).
        if crate::th::has_splices(&smod, allow_th) {
            self.expand_expr_splices(&mut smod, exts, path, earlier_len, None, None, q_state)?;
        }
        let user_module = self.checker.user_module;
        let mark = self.binds.len();
        let saved_env = self.checker.env.clone();
        let saved_kinds = self.checker.kinds.clone();
        let saved_families = self.checker.metas.families.clone();
        let host_scope = crate::rename::host_quote_scope(
            &m.name,
            self.real_name(&m.name),
            &m.decls[groups_end..],
            exts,
        );
        let q_in = q_state.clone();
        let results = (|| -> Result<(Vec<crate::th::SpliceResult>, Vec<Decl>, Option<Vec<String>>, Option<crate::th::QVal>), String> {
            let mut sex = exts.clone();
            sex.safe_mode = crate::syntax::extensions::SafeMode::None;
            let prev_host_scope = self.host_quote_scope.replace(host_scope);
            let compiled = self.compile_module(smod, sex, path, None, None);
            self.host_quote_scope = prev_host_scope;
            compiled?;
            let pre = self.reify_values(&m.name, own, &bodies, &m.imports, &bind_names, exts, path, first)?;
            if timing {
                eprintln!("splices compiled: {:?}", t0.elapsed());
            }
            let pre_io = pre.as_ref().map(|p| format!("{p}IO"));
            match crate::th::run_splices(&self.binds, &|b| self.program_c_code(b, &[]), &name, kinds.clone(), locs.clone(), pre, q_in.clone()) {
                // Too costly for the interpreter: the splices run as a native program.
                Err(e) if e == crate::th::SPLICE_BUDGET => {
                    self.native_splices(&name, splices.len(), pre_io)
                        .and_then(|out| crate::th::native_results(&out, &kinds, locs))
                        .map(|(rs, ds, recs)| (rs, ds, recs, q_in))
                }
                r => r,
            }
            .map_err(|e| format!("{}:{}:{}: error:\n    {e}", path.display(), first.line, first.col))
        })();
        // The splice module is not part of the program (the module itself is compiled next).
        self.checker.user_module = user_module;
        self.checker.env = saved_env;
        self.checker.kinds = saved_kinds;
        self.checker.metas.families = saved_families;
        self.binds.truncate(mark);
        if !own {
            self.remove_iface(&name);
        } else {
            self.remove_iface(&m.name);
        }
        let (results, added_top_decls, recs, next_q) = results?;
        *q_state = next_q;
        if let Some(slot) = recorded.as_deref_mut() {
            if let Some(list) = slot {
                if let Some(lines) = recs {
                    list.extend(lines.into_iter().map(|s| ('E', s)));
                } else {
                    *slot = None;
                }
            }
        }
        crate::th::fill_splices(m, &results);
        m.decls.extend(added_top_decls);
        Ok(())
    }

    fn compile_module(
        &mut self, m: Module, exts: Extensions, path: &Path, source: Option<&str>, entry_name: Option<&str>,
    ) -> Result<Vec<String>, String> {
        let (warnings, binds) = self.compile_module_binds(m, exts, path, source, entry_name)?;
        self.push_binds(binds);
        Ok(warnings)
    }

    fn compile_module_binds(
        &mut self, m: Module, exts: Extensions, path: &Path, source: Option<&str>, entry_name: Option<&str>,
    ) -> Result<(Vec<String>, Vec<TopBind>), String> {
        let prev_all = self.checker.all_instances_visible;
        self.checker.seal_instance_visibility(&m.name);
        let res = self.compile_module_binds_inner(m, exts, path, source, entry_name);
        self.checker.all_instances_visible = prev_all;
        res
    }

    fn compile_module_binds_inner(
        &mut self, m: Module, exts: Extensions, path: &Path, source: Option<&str>, entry_name: Option<&str>,
    ) -> Result<(Vec<String>, Vec<TopBind>), String> {
        let name = m.name.clone();
        // HSC_PROGRESS: each module compiled, with the compiler's resident memory then.
        if std::env::var_os("HSC_PROGRESS").is_some() {
            let rss = std::fs::read_to_string("/proc/self/statm").ok().and_then(|s| s.split_whitespace().nth(1)?.parse::<u64>().ok()).unwrap_or(0);
            eprintln!("compiling {name} ({} decls, rss {} MB)", m.decls.len(), rss * 4096 / (1 << 20));
        }
        self.checker.user_module = !path.starts_with(default_lib_dir());
        let mut warnings = Vec::new();
        if self.checker.user_module && source.is_some() {
            for (loc, message) in &exts.deprecated_flags {
                let warning = crate::diagnostic::warning(
                    path, source, *loc, message, crate::diagnostic::Warning::DeprecatedFlags, false,
                );
                eprintln!("{warning}");
                warnings.push(warning);
            }
        }
        // Call stacks name a library file as GHC's build does (libraries/<package>/...).
        self.checker.source_name = if self.checker.user_module {
            path.display().to_string()
        } else {
            let text = path.display().to_string();
            match text.find("/libs/") {
                Some(i) => format!("libraries/{}", &text[i + "/libs/".len()..]),
                None => text,
            }
        };
        let located = |loc, msg: &str| crate::diagnostic::error(path, source, loc, msg);
        let boot = self.checker.boot;
        self.checker.overloaded_strings = exts.is_on("OverloadedStrings");
        self.checker.flexible_instances = exts.is_on("FlexibleInstances");
        self.checker.type_synonym_instances = exts.is_on("TypeSynonymInstances");
        self.checker.liberal_type_synonyms = exts.is_on("LiberalTypeSynonyms");
        self.checker.undecidable_instances = exts.is_on("UndecidableInstances");
        self.checker.undecidable_superclasses = exts.is_on("UndecidableSuperClasses");
        self.checker.extended_default_rules = exts.is_on("ExtendedDefaultRules");
        self.checker.unlifted_ffi_types = exts.is_on("UnliftedFFITypes");
        self.checker.overloaded_lists = exts.is_on("OverloadedLists");
        self.checker.monomorphism_restriction = exts.is_on("MonomorphismRestriction");
        self.checker.mono_local_binds = exts.is_on("MonoLocalBinds");
        self.checker.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        self.checker.named_wildcards = exts.is_on("NamedWildCards");
        self.checker.impredicative_types = exts.is_on("ImpredicativeTypes");
        self.checker.deep_subsumption = exts.is_on("DeepSubsumption");
        self.checker.applicative_do = exts.is_on("ApplicativeDo");
        self.checker.newtype_deriving = exts.is_on("GeneralizedNewtypeDeriving");
        self.checker.derive_anyclass = exts.is_on("DeriveAnyClass");
        self.checker.poly_kinds = exts.is_on("PolyKinds");
        self.checker.cusks = exts.is_on("CUSKs");
        self.checker.linear_types = exts.is_on("LinearTypes");
        self.checker.allow_ambiguous_types = exts.is_on("AllowAmbiguousTypes");
        self.checker.warning_options = exts.warnings.clone();
        self.checker.suppress_pat_warnings = source.is_none();
        self.checker.th_splice_locs = if source.is_some() {
            self.splice_locs.remove(&m.name).unwrap_or_default()
        } else {
            std::collections::BTreeSet::new()
        };
        self.checker.safe_mode = exts.safe_mode;
        self.checker.overlapping_instances =
            exts.is_on("OverlappingInstances") || exts.is_on("IncoherentInstances");
        self.checker.incoherent_instances = exts.is_on("IncoherentInstances");
        self.checker.postfix_operators = exts.is_on("PostfixOperators");
        self.checker.derive_lift = exts.is_on("DeriveLift");
        self.checker.empty_data_deriving = exts.is_on("EmptyDataDeriving");
        self.checker.unlifted_newtypes = exts.is_on("UnliftedNewtypes");
        self.checker.ghc_foreign_import_prim = exts.is_on("GHCForeignImportPrim");
        // The renamer also adds the implicit Prelude import. Keep only the
        // broad imports that appear in the source for the import-list warning.
        let broad_imports: Vec<_> = if source.is_some()
            && exts.warnings.level(crate::diagnostic::Warning::MissingImportLists).is_some()
        {
            m.imports.iter()
                .filter(|import| !import.qualified && (import.items.is_none() || import.hiding))
                .map(|import| (import.loc, self.real_name(&import.module).to_string()))
                .collect()
        } else {
            Vec::new()
        };
        let t = std::time::Instant::now();
        let extra_refs = if source.is_some() {
            self.splice_refs.remove(&m.name).unwrap_or_default()
        } else {
            Vec::new()
        };
        let real_name = self.real_name(&m.name).to_string();
        let (renamed, mut iface, rename_warnings) = crate::rename::rename_module_with_host_scope(
            m,
            &self.ifaces,
            &self.rename_index,
            &exts,
            boot,
            &extra_refs,
            entry_name,
            source.is_some(),
            Some(&real_name),
            self.host_quote_scope.as_ref(),
        )
            .map_err(|errors| errors.0.iter().map(|e| located(e.loc, &e.msg)).collect::<Vec<_>>().join("\n\n"))?;
        timing::add("rename", t);
        let t = std::time::Instant::now();
        let entry = if let Some(entry_name) = entry_name {
            let exported = iface.exports.iter().flat_map(|e| std::iter::once(e).chain(&e.subs))
                .find(|e| e.kind.is_value() && e.occ() == entry_name);
            let loc = renamed.decls.iter().find_map(|decl| match decl {
                crate::syntax::ast::Decl::Fun { name, loc, .. }
                | crate::syntax::ast::Decl::Foreign { import: true, name, loc, .. } if name == entry_name => Some(*loc),
                crate::syntax::ast::Decl::PatBind { pat, .. } =>
                    crate::rename::pat_vars(pat).into_iter().find_map(|(n, loc)| (n == entry_name).then_some(loc)),
                _ => None,
            });
            match exported {
                Some(e) => Some((format!("{}.{}", e.global.module, e.global.name), entry_name, loc.unwrap_or(renamed.loc))),
                None => {
                    // Report errors in the module itself before a missing entry point.
                    self.checker
                        .check_module(&renamed)
                        .map_err(|errors| errors.0.iter().map(|e| located(e.loc, &e.msg)).collect::<Vec<_>>().join("\n\n"))?;
                    let problem = if loc.is_some() || self.checker.env.values.contains_key(&format!("{name}.{entry_name}")) {
                        "exported by"
                    } else {
                        "defined in"
                    };
                    return Err(located(renamed.loc, &format!("The IO action ‘{entry_name}’ is not {problem} module ‘{name}’")));
                }
            }
        } else {
            None
        };
        let binds = self.checker
            .check_module_with_main(&renamed, entry.as_ref().map(|(key, name, loc)| (key.as_str(), *name, *loc)))
            .map_err(|errors| errors.0.iter().map(|e| located(e.loc, &e.msg)).collect::<Vec<_>>().join("\n\n"))?;
        timing::add("typecheck", t);
        if exts.safe_mode == crate::syntax::extensions::SafeMode::None && self.checker.inferred_unsafe {
            iface.trust = crate::rename::iface::Trust::Unsafe;
        }
        if iface.trust == crate::rename::iface::Trust::SafeInferred {
            self.checker.env.instances.mark_module_safe(&name);
        }
        if source.is_some() {
            let module_warnings = self.module_warnings(&renamed, &broad_imports, &rename_warnings, &exts, path, source)?;
            for warning in &module_warnings {
                eprintln!("{warning}");
            }
            warnings.extend(module_warnings);
        }
        self.insert_iface(name, iface);
        Ok((warnings, binds))
    }

    fn module_warnings(
        &self, module: &Module, broad_imports: &[(Loc, String)], rename_warnings: &[(Loc, String, crate::diagnostic::Warning)],
        exts: &Extensions, path: &Path, source: Option<&str>,
    ) -> Result<Vec<String>, String> {
        use crate::diagnostic::Warning;
        let mut warnings: Vec<_> = self.checker.warnings.iter().chain(rename_warnings).chain(&exts.syntax_warnings).filter_map(|(loc, msg, flag)| {
            exts.warnings.level(*flag).map(|fatal| (*loc, msg.clone(), *flag, fatal))
        }).collect();
        if let Some(fatal) = exts.warnings.level(Warning::MissingExportLists).filter(|_| module.exports.is_none()) {
            let name = self.real_name(&module.name);
            warnings.push((
                module.loc,
                format!("Module ‘{name}’ has no explicit export list\nList the names to export after the module name."),
                Warning::MissingExportLists,
                fatal,
            ));
        }
        if let Some(fatal) = exts.warnings.level(Warning::MissingImportLists) {
            for (loc, name) in broad_imports {
                warnings.push((
                    *loc,
                    format!("Unqualified import of ‘{name}’ has no explicit import list\nList the names to import or qualify the import."),
                    Warning::MissingImportLists,
                    fatal,
                ));
            }
        }
        if let Some(fatal) = exts.warnings.level(Warning::UnrecognisedPragmas) {
            for (loc, name) in &exts.unknown_pragmas {
                let mut message = format!("Unrecognised pragma ‘{name}’");
                let suggestions: Vec<_> = crate::syntax::lexer::KNOWN_PRAGMAS.iter()
                    .filter(|known| crate::diagnostic::one_edit_apart(name, known))
                    .take(3).map(|known| format!("‘{known}’")).collect();
                if !suggestions.is_empty() {
                    message.push_str(&format!("\nPerhaps you meant {}.", suggestions.join(" or ")));
                }
                warnings.push((*loc, message, Warning::UnrecognisedPragmas, fatal));
            }
        }
        if let (Some((loc, count)), Some(fatal)) = (exts.tabs, exts.warnings.level(Warning::Tabs)) {
            let mut message = "Tab character found here.".to_string();
            if count > 1 {
                let others = count - 1;
                let label = if others == 1 { "location" } else { "locations" };
                message.push_str(&format!(" Tabs were also found at {others} other {label}."));
            }
            message.push_str("\nUse spaces for indentation.");
            warnings.push((loc, message, Warning::Tabs, fatal));
        }
        if let Some(fatal) = exts.warnings.level(Warning::MissingDerivingStrategies) {
            let message = if exts.is_on("DerivingStrategies") {
                "No deriving strategy specified\nWrite an explicit strategy for this clause."
            } else {
                "No deriving strategy specified\nEnable DerivingStrategies to write an explicit strategy."
            };
            let mut report = |loc| warnings.push((loc, message.to_string(), Warning::MissingDerivingStrategies, fatal));
            for decl in &module.decls {
                match decl {
                    Decl::Data(data) => {
                        for clause in &data.deriving {
                            if clause.strategy.is_none() && clause.via.is_none() {
                                report(clause.loc);
                            }
                        }
                    }
                    Decl::Deriving(clause) if clause.strategy.is_none() && clause.via.is_none() => report(clause.loc),
                    _ => {}
                }
            }
        }
        if let Some(fatal) = exts.warnings.level(Warning::MissingSignatures) {
            let signed: HashSet<_> = module.decls.iter().filter_map(|decl| match decl {
                Decl::Sig { names, .. } => Some(names.iter().map(String::as_str)),
                _ => None,
            }).flatten().collect();
            let mut report = |name: &str, loc: Loc| {
                if signed.contains(name) || name.starts_with('$') || loc.line == 0 {
                    return;
                }
                let key = format!("{}.{name}", module.name);
                if let Some(scheme) = self.checker.env.values.get(&key) {
                    let sig = self.checker.show_scheme(scheme);
                    let message = format!("Top-level binding with no type signature: {name} :: {sig}");
                    warnings.push((loc, message, Warning::MissingSignatures, fatal));
                }
            };
            for decl in &module.decls {
                match decl {
                    Decl::Fun { name, clauses, loc } if !crate::tc::patcheck::is_patsyn_selector(clauses) => {
                        report(name, *loc)
                    }
                    Decl::PatBind { pat, .. } => {
                        for (name, loc) in crate::rename::pat_vars(pat) {
                            report(&name, loc);
                        }
                    }
                    _ => {}
                }
            }
        }
        warnings.sort_by_key(|(loc, ..)| *loc);
        warnings.dedup();
        let has_fatal = warnings.iter().any(|(_, _, _, fatal)| *fatal);
        let rendered: Vec<_> = warnings.into_iter().map(|(loc, msg, flag, fatal)| {
            crate::diagnostic::warning(path, source, loc, &msg, flag, fatal)
        }).collect();
        if has_fatal {
            return Err(rendered.join("\n\n"));
        }
        Ok(rendered)
    }
}

/// Compiles a program rooted at `main_file` with the vendored packages, returning its Core.
pub fn compile_program(main_file: &Path, flags: Vec<String>) -> Result<Vec<TopBind>, String> {
    let dir = main_file.parent().unwrap_or(Path::new(".")).to_path_buf();
    let mut d = Driver::new(vec![dir], default_package_dirs(), flags.clone());
    compile_with(&mut d, main_file, &flags)
}

pub fn check_with(d: &mut Driver, main_file: &Path, flags: &[String]) -> Result<(), String> {
    compile_sources(d, main_file, flags, false)
}

fn compile_sources(d: &mut Driver, main_file: &Path, flags: &[String], with_runtime: bool) -> Result<(), String> {
    let t_parse = std::time::Instant::now();
    let src = read_source(main_file).map_err(|e| format!("{}: {e}", main_file.display()))?;
    let src = preprocess_if_needed(src, main_file, flags)?;
    d.record_preprocessed(main_file, &src);
    let (mut parsed, mut exts) = crate::syntax::parse_module_source(&src, flags).map_err(|e| e.render(main_file, &src))?;
    timing::add("parse", t_parse);
    let module_name = parsed.name.clone();
    d.apply_mixins(&mut parsed, &mut exts, flags)?;
    d.resolve_package_imports(&mut parsed);
    d.resolve_module_imports(&mut parsed, &mut exts, main_file, &module_name, true, None)?;
    let mut deps: Vec<String> = parsed.imports.iter().map(|i| i.module.clone()).collect();
    if exts.is_on("ImplicitPrelude")
        && d.real_name(&module_name) != "Prelude"
        && !deps.iter().any(|x| d.real_name(x) == "Prelude")
    {
        deps.insert(0, "Prelude".into());
    }
    if exts.is_on("OverloadedStrings") {
        deps.push("GHC.Internal.Data.String".into());
    }
    if exts.is_on("OverloadedLists") {
        deps.push("GHC.Internal.IsList".into());
    }
    if exts.is_on("MonadComprehensions") {
        deps.push("GHC.Internal.Control.Monad".into());
    }
    if exts.is_on("Arrows") {
        deps.push("GHC.Internal.Control.Arrow".into());
        deps.push("GHC.Internal.Control.Category".into());
        deps.push("GHC.Internal.Data.Either".into());
    }
    if exts.is_on("OverloadedRecordDot")
        && parsed.name != "GHC.Internal.Records"
        && d.find_module("GHC.Internal.Records").is_some()
        && !deps.iter().any(|x| x == "GHC.Internal.Records")
    {
        deps.push("GHC.Internal.Records".into());
    }
    if exts.is_on("OverloadedLabels")
        && parsed.name != "GHC.Internal.OverloadedLabels"
        && d.find_module("GHC.Internal.OverloadedLabels").is_some()
        && !deps.iter().any(|x| x == "GHC.Internal.OverloadedLabels")
    {
        deps.push("GHC.Internal.OverloadedLabels".into());
    }
    if exts.is_on("TemplateHaskellQuotes") || exts.is_on("TemplateHaskell") {
        for lib in ["GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lib", "GHC.Internal.TH.Lift"] {
            if parsed.name != lib && d.find_module(lib).is_some() && !deps.iter().any(|x| x == lib) {
                deps.push(lib.into());
            }
        }
    }
    if exts.is_on("QuasiQuotes")
        && parsed.name != "GHC.Internal.TH.Quote"
        && d.find_module("GHC.Internal.TH.Quote").is_some()
        && !deps.iter().any(|x| x == "GHC.Internal.TH.Quote")
    {
        deps.push("GHC.Internal.TH.Quote".into());
    }
    let source = Driver::source_imports(&src);
    for dep in &deps {
        let is_boot = source.contains(d.real_name(dep));
        d.load_dependency(&parsed, dep, is_boot, main_file, &src, None)?;
    }
    let direct_deps: Vec<String> = deps
        .iter()
        .map(|dep| if source.contains(d.real_name(dep)) { format!("{{boot}}{dep}") } else { dep.clone() })
        .collect();
    // A program on the real base runs under its top handler, which GHC links into every program.
    let real_base = d.loaded.iter().any(|m| m.starts_with("GHC.Internal."));
    if with_runtime && real_base && !d.loaded.contains("GHC.Internal.TopHandler") {
        d.load("GHC.Internal.TopHandler")?;
    }
    let name = parsed.name.clone();
    let mut parsed = parsed;
    d.check_import_safety(&parsed, &exts, main_file, Some(&src))?;
    let visible = d.transitive_import_closure(&name, &direct_deps);
    let prev_visible = d.checker.visible_modules.replace(visible);
    let checked = (|| -> Result<(), String> {
        d.expand_splices(&mut parsed, &exts, main_file, None)?;
        let entry = (name == d.entry_module).then(|| d.entry_name.clone());
        let (_, new_binds) = d.compile_module_binds(parsed, exts, main_file, Some(&src), entry.as_deref())?;
        let main_c_flags = extract_c_flags(flags);
        let capi_prims = collect_capi_prims(&new_binds);
        d.record_capi_prims(&capi_prims, &main_c_flags);
        d.push_binds(new_binds);
        Ok(())
    })();
    d.checker.visible_modules = prev_visible;
    checked?;
    d.module_deps.insert(name.clone(), direct_deps);
    d.sources.push((name.clone(), main_file.to_path_buf(), true));
    d.loaded.insert(name.clone());
    // Explicit targets participate in the build even when the entry module does not import them.
    let mut remaining: Vec<_> = d.home_targets.keys().filter(|module| **module != name).cloned().collect();
    remaining.sort();
    for module in remaining {
        let key = d.home_wired_key(&module).unwrap_or(module);
        d.load(&key)?;
    }
    d.load_booted()
}

/// Compiles the program rooted at `main_file` with a driver set up for its search path and
/// packages, returning all its Core bindings. The main module's flags are `flags`.
pub fn compile_with(d: &mut Driver, main_file: &Path, flags: &[String]) -> Result<Vec<TopBind>, String> {
    compile_sources(d, main_file, flags, true)?;
    d.materialize_binds()?;
    let mut binds = std::mem::take(&mut d.binds);
    // HSC_DEBUG_BINDS=file: each binding's name and the size of its Core (to compare builds).
    if let Some(f) = std::env::var_os("HSC_DEBUG_BINDS") {
        // The Core's hash, with the numbers of generated names left out.
        let norm = |t: &str| -> String {
            let mut out = String::with_capacity(t.len());
            let mut digits = false;
            for c in t.chars() {
                if c == '%' || c == '_' {
                    digits = true;
                    out.push(c);
                } else if digits && c.is_ascii_digit() {
                } else {
                    digits = false;
                    out.push(c);
                }
            }
            out
        };
        let text: String = binds.iter().map(|b| format!("{} {}\n", norm(&b.name), md5_hex(norm(&crate::core::pretty::show(&b.body)).as_bytes()))).collect();
        let _ = std::fs::write(f, text);
    }
    if flags.iter().any(|f| f == "-dcore-lint") {
        crate::core::lint::lint_program(&binds).map_err(|e| format!("Core lint error: {e}"))?;
    }
    {
        let _t = timing::scope("optimise");
        let prog = std::env::var_os("HSC_PROGRESS").is_some();
        let step = |label: &str, t0: &mut std::time::Instant| {
            if prog {
                let rss = std::fs::read_to_string("/proc/self/statm").ok().and_then(|s| s.split_whitespace().nth(1)?.parse::<u64>().ok()).unwrap_or(0);
                eprintln!("opt phase {label}: {:.3}s (rss {} MB)", t0.elapsed().as_secs_f64(), rss * 4096 / (1 << 20));
                *t0 = std::time::Instant::now();
            }
        };
        let mut t0 = std::time::Instant::now();
        if prog { eprintln!("optimise start: {} binds, opt_level={}", binds.len(), crate::core::opt_level()); }
        let entry_hsc = format!("{}.$hscEntry", d.entry_module);
        let entry_fn = format!("{}.{}", d.entry_module, d.entry_name);
        let has_entry = binds.iter().any(|b| {
            b.name == "hsc$main"
                || b.name == crate::core::MAIN_ENTRY
                || b.name == "Main.main"
                || b.name == entry_hsc
                || b.name == entry_fn
        });
        if has_entry && std::env::var_os("HSC_NO_PRUNE").is_none() {
            let mut roots: Vec<&str> = vec![
                "hsc$main",
                crate::core::MAIN_ENTRY,
                "Main.main",
                &entry_hsc,
                &entry_fn,
                "GHC.Internal.TopHandler.runMainIO",
                "GHC.Internal.TopHandler.flushStdHandles",
                "GHC.Internal.Base.thenIO",
                "GHC.Internal.Exception.Type.displayException",
                "GHC.Internal.Real.:%",
                CBITS_BIND,
                "GHC.Types.LT",
                "GHC.Types.EQ",
                "GHC.Types.GT",
            ];
            roots.extend_from_slice(crate::native::RTS_GLOBALS);
            roots.extend_from_slice(crate::native::RTS_CONS);
            // C code calls the foreign exports.
            let exports: Vec<String> = binds.iter().filter(|b| crate::core::foreign_export(&b.name).is_some()).map(|b| b.name.clone()).collect();
            roots.extend(exports.iter().map(String::as_str));
            binds = {
                let _t_prune = timing::scope("opt: prune");
                crate::core::simplify::prune_reachable(binds, &roots)
            };
            step("prune_reachable", &mut t0);
        }
        crate::core::opt::inline_prim_wrappers(&mut binds);
        step("inline_prim_wrappers", &mut t0);
        crate::core::opt::base_sized_prims(&mut binds);
        step("base_sized_prims", &mut t0);
        crate::core::opt::specialise_literals(&mut binds);
        step("specialise_literals", &mut t0);
        crate::core::opt::resolve_known_methods(&mut binds);
        step("resolve_known_methods", &mut t0);
        if crate::core::opt_level() > 0 {
            let _t_simp = timing::scope("opt: simplify");
            let fv = function_valued_for(&d.checker.env, &binds);
            if crate::cache::core_opt_dir().is_some() {
                let home = home_binding_filter(&d.sources);
                let (own, packages): (Vec<_>, Vec<_>) = binds.into_iter().partition(|b| home(&b.name));
                if packages.len() >= 256 && !own.is_empty() {
                    let mut pkg_fv: Vec<String> = Vec::new();
                    for b in &packages {
                        if fv.contains(&b.name) {
                            pkg_fv.push(b.name.clone());
                        }
                        if let Some(locals) = grp_member_locals(b) {
                            for (name, _) in locals {
                                if fv.contains(name) {
                                    pkg_fv.push(name.clone());
                                }
                            }
                        }
                    }
                    pkg_fv.sort_unstable();
                    pkg_fv.dedup();
                    let pkg_fv_refs: Vec<&str> = pkg_fv.iter().map(String::as_str).collect();
                    crate::core::simplify::set_function_valued(fv);
                    binds = crate::core::simplify::simplify_whole_program_with_packages(
                        packages,
                        own,
                        &pkg_fv_refs,
                    );
                } else {
                    crate::core::simplify::set_function_valued(fv);
                    binds = packages;
                    binds.extend(own);
                    crate::core::simplify::simplify_whole_program(&mut binds);
                }
            } else {
                crate::core::simplify::set_function_valued(fv);
                crate::core::simplify::simplify_whole_program(&mut binds);
            }
            step("simplify_whole_program", &mut t0);
        } else {
            // -O0 is GHC's: the program's own modules are compiled as written, and the packages
            // are as optimised as ever (GHC's come compiled with -O). Package modules do not
            // import the program's, so their bindings are a program of their own; the
            // simplifier keeps the meaning of each global it keeps, so the program's calls of
            // them stand.
            let home = home_binding_filter(&d.sources);
            let (mut own, mut packages): (Vec<_>, Vec<_>) = binds.into_iter().partition(|b| home(&b.name));
            {
                let _t_simp = timing::scope("opt: simplify");
                if let Some(cache_dir) = crate::cache::core_opt_dir() {
                    let key = crate::cache::core_opt_key("O0-pkgs", &packages, &[]);
                    if let Some((cached, next_fresh)) = crate::cache::load_core_opt(&cache_dir, &key) {
                        crate::core::simplify::advance_fresh(next_fresh);
                        packages = cached;
                    } else {
                        crate::core::simplify::simplify(&mut packages);
                        crate::cache::save_core_opt(
                            &cache_dir,
                            &key,
                            &packages,
                            crate::core::simplify::fresh_counter(),
                        );
                    }
                } else {
                    crate::core::simplify::simplify(&mut packages);
                }
            }
            step("simplify_packages", &mut t0);
            packages.append(&mut own);
            binds = packages;
        }
        // An alias left as a thunk would change pointer identity (`casArray#`).
        crate::core::opt::eliminate_alias_thunks(&mut binds);
        step("eliminate_alias_thunks", &mut t0);
    }
    if flags.iter().any(|f| f == "-dcore-lint") {
        crate::core::lint::lint_program(&binds).map_err(|e| format!("Core lint after optimization: {e}"))?;
    }
    Ok(binds)
}

/// Whether a top-level binding belongs to one of the program's own modules: its name is
/// prefixed by its module's (the longest module name that prefixes it, as `A.B.f` is `A.B`'s).
fn home_binding_filter(sources: &[(String, PathBuf, bool)]) -> impl Fn(&str) -> bool {
    let modules: HashMap<String, bool> = sources.iter().map(|(m, _, home)| (m.clone(), *home)).collect();
    move |name: &str| {
        if name == "hsc$main" || name == crate::core::MAIN_ENTRY || name == CBITS_BIND {
            return true;
        }
        let mut end = name.len();
        while let Some(dot) = name[..end].rfind('.') {
            if let Some(&home) = modules.get(&name[..dot]) {
                return home;
            }
            end = dot;
        }
        false
    }
}

/// The name a source file gives its module (from its `module` line; `Main` when it has none).
pub fn module_name_of(path: &Path, flags: &[String]) -> Result<String, String> {
    let src = read_source(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let src = preprocess_if_needed(src, path, flags)?;
    let (parsed, _) = crate::syntax::parse_module_source(&src, flags)
        .map_err(|e| e.render(path, &src))?;
    Ok(parsed.name)
}

/// Reads a source file. Bytes that are not valid UTF-8 (found in comments of some sources)
/// are replaced rather than rejecting the file.
pub fn read_source(path: &Path) -> std::io::Result<String> {
    let bytes = std::fs::read(path)?;
    let text = match String::from_utf8(bytes) {
        Ok(s) => s,
        Err(e) => String::from_utf8_lossy(e.as_bytes()).into_owned(),
    };
    // A literate source (`.lhs`) is its code, as GHC's unlit leaves it.
    Ok(if path.extension().is_some_and(|e| e == "lhs") { unlit(&text) } else { text })
}

/// The code of a literate Haskell source, as GHC's `unlit` gives it: in LaTeX style the lines
/// between `\begin{code}` and `\end{code}`, otherwise the lines starting with `>` (Bird style),
/// whose `>` becomes a space. Every other line becomes empty, so lines and columns are kept.
pub fn unlit(text: &str) -> String {
    let latex = text.lines().any(|l| l.trim_start().starts_with("\\begin{code}"));
    let mut out = String::with_capacity(text.len());
    let mut in_code = false;
    for line in text.lines() {
        if latex {
            let t = line.trim_start();
            if t.starts_with("\\begin{code}") {
                in_code = true;
            } else if t.starts_with("\\end{code}") {
                in_code = false;
            } else if in_code {
                out.push_str(line);
            }
        } else if let Some(code) = line.strip_prefix('>') {
            out.push(' ');
            out.push_str(code);
        } else if line.starts_with('#') {
            // A CPP directive (`#if`, `#include`) stays, as unlit leaves it.
            out.push_str(line);
        }
        out.push('\n');
    }
    out
}

/// Runs the C preprocessor on a source when its `CPP` extension is on. Includes are searched
/// in the source's directory and then in the library's `include/` directory.
pub fn preprocess_if_needed(src: String, path: &Path, flags: &[String]) -> Result<String, String> {
    if flags.iter().any(|f| f == PREPROCESSED_FLAG) {
        return Ok(src);
    }
    let src = run_custom_preprocessor(src, path, flags)?;
    if !crate::syntax::cpp::wants_cpp(&src, flags) {
        return Ok(src);
    }
    let dir = path.parent().unwrap_or(Path::new(".")).to_path_buf();
    let mut includes: Vec<PathBuf> = flags.iter().filter_map(|f| f.strip_prefix("-I")).filter(|d| !d.is_empty()).map(PathBuf::from).collect();
    includes.push(default_lib_dir().join("include"));
    let mut pp = crate::syntax::cpp::Preprocessor::new(includes);
    let mut prelude = String::new();
    for f in flags {
        if let Some(def) = f.strip_prefix("-D") {
            let (name, value) = def.split_once('=').unwrap_or((def, "1"));
            pp.define_macro(name, value);
        } else if let Some(name) = f.strip_prefix("-U") {
            pp.undefine(name);
        } else if let Some((name, ver)) = f.strip_prefix("-hsc-pkgver=").and_then(|v| v.split_once(':')) {
            pp.add_package_version(name, ver);
        } else if let Some(file) = f.strip_prefix("-include=") {
            prelude.push_str(&format!("#include \"{file}\"\n"));
        }
    }
    pp.set_file(&path.display().to_string());
    if prelude.is_empty() {
        return pp.run(&src, &dir).map_err(|e| format!("{}: error: {e}", path.display()));
    }
    // The files of `-include` come first; their lines are not part of the output.
    pp.run(&prelude, &dir).map_err(|e| format!("{}: error: {e}", path.display()))?;
    pp.run(&src, &dir).map_err(|e| format!("{}: error: {e}", path.display()))
}

/// Extracts `-F`, `-pgmF`, and `-optF` options from both CLI flags and leading `{-# OPTIONS_GHC ... #-}`
/// pragmas, and runs `<pgmF> <orig> <in> <out> <optF...>` when `-F` and `-pgmF` are enabled.
fn run_custom_preprocessor(src: String, path: &Path, flags: &[String]) -> Result<String, String> {
    let mut use_f = false;
    let mut pgm_f: Option<String> = None;
    let mut opt_f: Vec<String> = Vec::new();
    for f in flags {
        if f == "-F" {
            use_f = true;
        } else if let Some(p) = f.strip_prefix("-pgmF=") {
            pgm_f = Some(p.to_string());
        } else if let Some(o) = f.strip_prefix("-optF=") {
            opt_f.push(o.to_string());
        }
    }
    // Also inspect top-of-file `{-# OPTIONS_GHC ... #-}` pragmas (used by hspec-discover, tasty-discover).
    for body in crate::syntax::cpp::header_pragmas(&src) {
        let body_upper_prefix = body.split_whitespace().next().unwrap_or("");
        if body_upper_prefix.eq_ignore_ascii_case("OPTIONS_GHC") || body_upper_prefix.eq_ignore_ascii_case("OPTIONS") {
            let tokens: Vec<&str> = body.split_whitespace().skip(1).collect();
            let mut idx = 0;
            while idx < tokens.len() {
                let tok = tokens[idx];
                if tok == "-F" {
                    use_f = true;
                } else if tok == "-pgmF" && idx + 1 < tokens.len() {
                    idx += 1;
                    pgm_f = Some(tokens[idx].to_string());
                } else if let Some(p) = tok.strip_prefix("-pgmF") {
                    if !p.is_empty() {
                        pgm_f = Some(p.to_string());
                    }
                } else if tok == "-optF" && idx + 1 < tokens.len() {
                    idx += 1;
                    opt_f.push(tokens[idx].to_string());
                } else if let Some(o) = tok.strip_prefix("-optF") {
                    if !o.is_empty() {
                        opt_f.push(o.to_string());
                    }
                }
                idx += 1;
            }
        }
    }
    if !use_f {
        return Ok(src);
    }
    let Some(pgm) = pgm_f else {
        return Ok(src);
    };
    let tmp_dir = std::env::temp_dir();
    let pid = std::process::id();
    static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let seq = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let in_file = tmp_dir.join(format!("hsc-pgmf-in-{pid}-{seq}.hs"));
    let out_file = tmp_dir.join(format!("hsc-pgmf-out-{pid}-{seq}.hs"));
    std::fs::write(&in_file, &src).map_err(|e| format!("{}: {e}", in_file.display()))?;
    let mut cmd = std::process::Command::new(&pgm);
    cmd.arg(path).arg(&in_file).arg(&out_file).args(&opt_f);
    let status = cmd.status().map_err(|e| format!("failed to run preprocessor `{pgm}`: {e}"));
    let _ = std::fs::remove_file(&in_file);
    let status = status?;
    if !status.success() {
        let _ = std::fs::remove_file(&out_file);
        return Err(format!("preprocessor `{pgm}` failed on {}", path.display()));
    }
    let out = std::fs::read_to_string(&out_file).map_err(|e| format!("{}: {e}", out_file.display()));
    let _ = std::fs::remove_file(&out_file);
    out
}

/// Boot interfaces may describe class defaults. Their method bodies are checked
/// in the implementation.
fn check_boot_declarations(m: &mut Module) -> Result<(), (Loc, &'static str)> {
    if let Some(pragma) = m.inlines.first() {
        return Err((pragma.loc, "INLINE and NOINLINE pragmas belong in the implementing module, on the binding."));
    }
    for d in &mut m.decls {
        match d {
            Decl::Fun { loc, .. } | Decl::PatBind { loc, .. } | Decl::MultBind { loc, .. } | Decl::IPBind { loc, .. } => {
                return Err((*loc, "Value bindings are not allowed in an hs-boot file. Use a type signature here."));
            }
            Decl::TypeInstance { loc, .. } => {
                return Err((*loc, "A type-family instance is not allowed in an hs-boot file."));
            }
            Decl::Foreign { loc, .. } => {
                return Err((*loc, "A foreign declaration is not allowed in an hs-boot file. Put it in the implementing module."));
            }
            Decl::Deriving(deriving) => {
                return Err((deriving.loc, "An hs-boot file cannot derive instances. Write an instance declaration without a body."));
            }
            Decl::Data(data) => {
                if let Some(clause) = data.deriving.iter().find(|clause| !clause.classes.is_empty()) {
                    return Err((clause.loc, "An hs-boot file cannot derive instances. Write an instance declaration without a body."));
                }
            }
            Decl::Instance(id) => {
                for declaration in &id.decls {
                    match declaration {
                        Decl::Fun { loc, .. } | Decl::PatBind { loc, .. } | Decl::MultBind { loc, .. } | Decl::IPBind { loc, .. } => {
                            return Err((*loc, "An instance in an hs-boot file cannot define methods. Put the binding in the implementing module."));
                        }
                        Decl::Sig { loc, .. } => {
                            return Err((*loc, "An instance in an hs-boot file cannot contain method signatures. Put the signature with the binding in the implementing module."));
                        }
                        Decl::TypeInstance { loc, .. } => {
                            return Err((*loc, "An associated type-family instance is not allowed in an hs-boot file. Put the equation in the implementing module."));
                        }
                        _ => {}
                    }
                }
                id.decls.clear();
            }
            _ => {}
        }
    }
    Ok(())
}

/// Compare simple signatures by binder position. Inferred quantifiers and kind-only
/// binders need extra information beyond the checker's type.
fn comparable_boot_signature(scheme: &crate::tc::types::Scheme, allow_polymorphism: bool) -> bool {
    use crate::tc::types::{tuple_arity, Ty, ARROW, FUN, LIST};
    fn collect_variables(ty: &Ty, variables: &mut HashSet<u32>, allow_variables: bool) -> bool {
        let (head, args) = ty.split_apps();
        match head {
            Ty::Con(name) => {
                // Kind dependencies in arbitrary constructor arguments can change the order
                // of implicit quantifiers. The type checker erases those dependencies here.
                let allow_arguments = allow_variables
                    && (name == ARROW || name == FUN || name == LIST || tuple_arity(name).is_some());
                args.into_iter().all(|arg| collect_variables(arg, variables, allow_arguments))
            }
            Ty::Gen(i) if allow_variables && args.is_empty() => {
                variables.insert(*i);
                true
            }
            _ => false,
        }
    }
    if !allow_polymorphism && (scheme.nvars != 0 || !scheme.preds.is_empty()) {
        return false;
    }
    let mut variables = HashSet::new();
    collect_variables(&scheme.ty, &mut variables, allow_polymorphism)
        && variables.len() == scheme.nvars as usize
        && scheme.preds.iter().all(|pred| {
            !pred.args.is_empty() && pred.args.iter().all(|arg| matches!(arg, Ty::Gen(i) if variables.contains(i)))
        })
}

#[cfg(test)]
mod cache_tests {
    use super::*;

    struct Sources(PathBuf);
    impl Sources {
        fn new() -> Self {
            static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
            let path = std::env::temp_dir().join(format!("hsc-boot-cache-{}-{}", std::process::id(), NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)));
            std::fs::create_dir_all(&path).unwrap();
            Self(path)
        }
        fn write(&self, name: &str, text: &str) {
            std::fs::write(self.0.join(name), format!("{{-# LANGUAGE NoImplicitPrelude #-}}\n{text}\n")).unwrap();
        }
        fn driver(&self) -> Driver {
            Driver::new(vec![self.0.clone()], Vec::new(), Vec::new())
        }
    }
    impl Drop for Sources {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn function_valued_takes_only_functions_after_every_context() {
        // Overloaded values the dictionary specialiser may copy (their copies are never
        // collected): only those whose type, after all their contexts, is a function.
        let s = Sources::new();
        s.write(
            "A.hs",
            "{-# LANGUAGE GADTs, RankNTypes #-}\nmodule A where\nclass C a where { c :: a }\n\
             data L a = Nil | Cons a (L a)\n\
             newtype N a b where { N :: a -> N b a }\n\
             newtype F a = F (a -> a)\n\
             type R a = C a => L a\n\
             listN :: C a => N (a -> a) (L a)\nlistN = N (Cons c Nil)\n\
             funN :: C a => N (L a) (a -> a)\nfunN = N (\\x -> x)\n\
             listR :: C a => R a\nlistR = Cons c Nil\n\
             funF :: C a => F a\nfunF = F (\\x -> x)\n\
             fun :: C a => a -> a\nfun x = x\n\
             list :: C a => L a\nlist = Cons c Nil",
        );
        let mut d = s.driver();
        d.load("A").unwrap();
        let fv = function_valued(&d.checker.env);
        for (name, expected) in [("A.listN", false), ("A.funN", true), ("A.listR", false), ("A.funF", true), ("A.fun", true), ("A.list", false)] {
            assert_eq!(fv.contains(name), expected, "{name}");
        }
    }

    #[test]
    fn boot_key_tracks_transitive_imports_and_full_interface_mode() {
        let s = Sources::new();
        s.write("Dep.hs", "module Dep where\ndata D = D");
        s.write("A.hs", "module A where\nimport Dep\ndata T = T D");
        s.write("A.hs-boot", "module A where\nimport Dep\ndata T = T D");
        let mut first = s.driver();
        first.load_boot("A").unwrap();
        let boot = first.dependency_key("{boot}A").unwrap();
        first.load_boot("A").unwrap();
        assert_eq!(first.dependency_key("{boot}A"), Some(boot.clone()));
        first.load("A").unwrap();
        first.load_boot("A").unwrap();
        assert_ne!(first.dependency_key("{boot}A"), Some(boot.clone()));
        s.write("Dep.hs", "module Dep where\ndata D = Changed");
        let mut second = s.driver();
        second.load_boot("A").unwrap();
        assert_ne!(second.dependency_key("{boot}A"), Some(boot));
    }

    #[test]
    fn implementation_hash_tracks_boot_file_resolved_in_another_search_directory() {
        let source = Sources::new();
        let boot = Sources::new();
        source.write("A.hs", "module A where\ndata T = T");
        boot.write("A.hs-boot", "module A where\ndata T");
        let driver = || Driver::new(vec![source.0.clone(), boot.0.clone()], Vec::new(), Vec::new());
        let mut first = driver();
        assert_eq!(first.find_boot("A", Some(&source.0.join("A.hs"))), Some(boot.0.join("A.hs-boot")));
        first.load("A").unwrap();
        boot.write("A.hs-boot", "module A where\ndata T = T");
        let mut second = driver();
        second.load("A").unwrap();
        assert_ne!(first.keys["A"], second.keys["A"]);
    }

    #[test]
    fn interface_source_and_boot_keep_the_same_package_flags() {
        let source = Sources::new();
        let package = Sources::new();
        std::fs::write(source.0.join("A.hs"), "module A where\ndata T = T\n").unwrap();
        std::fs::write(source.0.join("A.hs-boot"), "module A where\ndata T\n").unwrap();
        let path = source.0.join("A.hs");
        write_interface(&package.0.join("A.hi"), "A", &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
        std::fs::remove_file(&path).unwrap();
        std::fs::remove_file(source.0.join("A.hs-boot")).unwrap();
        // No Prelude is available in this driver: the interface's package flag is
        // required for both the extracted boot file and its implementation.
        let mut d = Driver::new(Vec::new(), vec![package.0.clone()], Vec::new());
        d.load_boot("A").unwrap();
        assert!(d.booted.contains("A"));
        assert!(d.checker.env.tycons["A.T"].cons.is_empty());
        d.load("A").unwrap();
        assert_eq!(d.checker.env.tycons["A.T"].cons, ["A.T"]);
    }

    #[test]
    fn packages_hidden_modules_of_one_name_stay_apart() {
        // Two installed packages each with a hidden `Compat` (cryptohash-sha256's and resolv's),
        // whose sources exist only as the interfaces' text: each package's module sees its own.
        let src = Sources::new();
        let (p1, p2) = (Sources::new(), Sources::new());
        let iface = |pkg: &Sources, module: &str, text: &str| {
            let path = src.0.join(format!("{module}.hs"));
            std::fs::write(&path, text).unwrap();
            write_interface(&pkg.0.join(format!("{module}.hi")), module, &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        iface(&p1, "Compat", "module Compat (one) where\ndata One = One\none :: One\none = One\n");
        iface(&p1, "Hash", "module Hash (h) where\nimport Compat (one)\nh = one\n");
        iface(&p2, "Compat", "module Compat (two) where\ndata Two = Two\ntwo :: Two\ntwo = Two\n");
        iface(&p2, "Resolv", "module Resolv (r) where\nimport Compat (two)\nr = two\n");
        for order in [[&p1, &p2], [&p2, &p1]] {
            let mut d = Driver::new(Vec::new(), order.iter().map(|p| p.0.clone()).collect(), Vec::new());
            d.load("Hash").unwrap();
            d.load("Resolv").unwrap();
        }
    }

    #[test]
    fn package_module_sees_its_own_self_reexporting_module_beside_a_home_one() {
        // hspec-core's test suite compiles its own GetOpt.Declarative (which re-exports
        // `GetOpt.Declarative.Types as GetOpt.Declarative`) and depends on hspec-meta, which has
        // the same hidden modules: hspec-meta's modules must see their own.
        let home = Sources::new();
        let src = Sources::new();
        let pkg = Sources::new();
        let decl = "module Opt (module Opt) where\nimport Opt.Types as Opt\n";
        let types = "module Opt.Types where\ndata Option c = Option c\n";
        std::fs::create_dir_all(home.0.join("Opt")).unwrap();
        home.write("Opt.hs", decl);
        home.write("Opt/Types.hs", types);
        home.write("Main.hs", "module Main where\nimport Opt\nimport Def\nx :: Option Def\nx = Option d\n");
        let iface = |module: &str, text: &str| {
            let rel = module.replace('.', "/");
            let path = src.0.join(format!("{rel}.hs"));
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, format!("{{-# LANGUAGE NoImplicitPrelude #-}}\n{text}")).unwrap();
            let hi = pkg.0.join(format!("{rel}.hi"));
            std::fs::create_dir_all(hi.parent().unwrap()).unwrap();
            write_interface(&hi, module, &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        iface("Opt", decl);
        iface("Opt.Types", types);
        iface("Def", "module Def (Def, d, opts) where\nimport Opt\ndata Def = Def\nd :: Def\nd = Def\nopts :: [Option Def]\nopts = [Option Def]\n");
        let mut d = Driver::new(vec![home.0.clone()], vec![pkg.0.clone()], Vec::new());
        d.load("Def").unwrap();
        d.load("Main").unwrap();
    }

    #[test]
    fn nested_source_boot_context_tracks_completion_and_shared_dependencies() {
        let s = Sources::new();
        s.write("D.hs", "module D where\ndata T = T");
        s.write("D.hs-boot", "module D where\ndata T");
        s.write("B.hs-boot", "module B where\nimport {-# SOURCE #-} D\ndata B");
        s.write("C.hs-boot", "module C where\nimport {-# SOURCE #-} D\ndata C");
        s.write("A.hs", "module A where\nimport D\ndata U = U T");
        s.write("A.hs-boot", "module A where\nimport {-# SOURCE #-} B\nimport {-# SOURCE #-} C\ndata U");
        let mut d = s.driver();
        d.load_boot("A").unwrap();
        let first = d.boot_key("A").unwrap();
        d.boot_deps.get_mut("D").unwrap().push("{boot}A".into());
        assert!(d.boot_key("A").is_none());
        d.boot_deps.get_mut("D").unwrap().pop();
        assert_eq!(d.boot_key("A"), Some(first.clone()));
        let base = d.keys.remove("{boot}D").unwrap();
        assert!(d.boot_key("A").is_none());
        d.keys.insert("{boot}D".into(), base);
        assert_eq!(d.boot_key("A"), Some(first.clone()));
        d.load("D").unwrap();
        assert_ne!(d.boot_key("A"), Some(first));
        d.load("A").unwrap();
        assert!(d.keys.contains_key("A"));
    }

    #[test]
    fn cache_rejects_different_precompletion_boot_context() {
        let s = Sources::new();
        s.write("A.hs-boot", "module A where\ndata T");
        let mut d = s.driver();
        d.load_boot("A").unwrap();
        let before = d.boot_key("A");
        d.checker.env.instances.push(crate::tc::env::InstInfo {
            class: "External.C".into(),
            nvars: 0,
            ctx: Vec::new(),
            head: vec![crate::tc::types::Ty::con("A.T")],
            dict: "A.$fOrphan".into(),
            kinds: Vec::new(),
            var_kinds: Vec::new(),
            is_safe_compiled: false,
            overlap: crate::tc::env::OverlapMode::None,
            is_orphan: false,
        });
        assert_ne!(d.boot_key("A"), before);
        let entry = crate::cache::EntryMeta {
            boot_key: None,
            deps: Vec::new(),
            iface: d.ifaces["A"].clone(),
            env: crate::cache::EnvDelta::default(),
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
            capi_prims: Vec::new(),
            core_hash: String::new(),
        };
        assert!(!d.use_cached("A", entry, None, "source", &s.0.join("A.hs"), true, None, &[]));
        assert!(!d.loaded.contains("A"));
        let entry = crate::cache::EntryMeta {
            boot_key: d.boot_key("A"),
            deps: Vec::new(),
            iface: d.ifaces["A"].clone(),
            env: crate::cache::EnvDelta::default(),
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
            capi_prims: Vec::new(),
            core_hash: String::new(),
        };
        assert!(d.use_cached("A", entry, None, "source", &s.0.join("A.hs"), true, None, &[]));
    }

    #[test]
    fn pkgdep_isolates_same_named_dependency_modules() {
        // Two packages (`dep1`, `dep2`) both expose `Shared`; `consumer` declares `-hsc-pkgdep`
        // on `dep2`, while `dep1` appears first in `pkg_dirs` (as another direct dependency of the
        // build might). `consumer` must resolve `Shared` to `dep2`.
        let src = Sources::new();
        let (dep1, dep2, consumer) = (Sources::new(), Sources::new(), Sources::new());
        let iface = |pkg: &Sources, module: &str, text: &str| {
            let path = src.0.join(format!("{module}.hs"));
            std::fs::write(&path, text).unwrap();
            write_interface(&pkg.0.join(format!("{module}.hi")), module, &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        iface(&dep1, "Shared", "module Shared (fromOne) where\ndata One = One\nfromOne :: One\nfromOne = One\n");
        iface(&dep2, "Shared", "module Shared (fromTwo) where\ndata Two = Two\nfromTwo :: Two\nfromTwo = Two\n");
        iface(&consumer, "Consumer", "module Consumer (c) where\nimport Shared (fromTwo)\nc = fromTwo\n");
        let pkgdep = format!("{PKGDEP_FLAG}{}={}", consumer.0.display(), dep2.0.display());
        let mut d = Driver::new(Vec::new(), vec![dep1.0.clone(), consumer.0.clone(), dep2.0.clone()], vec![pkgdep]);
        d.load("Shared").unwrap();
        d.load("Consumer").unwrap();
    }

    #[test]
    fn package_qualified_import_shares_identity_with_own_package_import() {
        // Reproduces tar-0.7.2.0/Codec/Archive/Tar/PackAscii.hs when both `filepath-1.4.301.0`
        // (first in `pkg_dirs`) and `os-string-2.0.7` expose `System.OsString.Posix` and
        // `System.OsString.Internal.Types`. `PackAscii` imports `PosixString` via
        // `import "os-string" System.OsString.Posix` (which internally loads `os-string`'s
        // `System.OsString.Internal.Types` via `resolve_own_package_imports`) and `getPosixString`
        // via `import qualified "os-string" System.OsString.Internal.Types as PS` (via
        // `resolve_package_imports`). Both routes must resolve to the same internal module key so
        // `PosixString` has one nominal type.
        let root = Sources::new();
        let src = Sources::new();
        let home = Sources::new();
        let fp_dir = root.0.join("filepath-1.4.301.0");
        let os_dir = root.0.join("os-string-2.0.7");
        std::fs::create_dir_all(&fp_dir).unwrap();
        std::fs::create_dir_all(&os_dir).unwrap();
        let iface = |pkg_dir: &Path, module: &str, text: &str| {
            let rel = format!("{}.hs", module.replace('.', "/"));
            let path = src.0.join(&rel);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            std::fs::write(&path, text).unwrap();
            let hi = pkg_dir.join(format!("{}.hi", module.replace('.', "/")));
            if let Some(parent) = hi.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            write_interface(&hi, module, &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        iface(
            &fp_dir,
            "System.OsString.Internal.Types",
            "module System.OsString.Internal.Types (PosixString(..)) where\n\
             data Tag = FpTag\n\
             newtype PosixString = PS { getPosixString :: Tag }\n",
        );
        iface(
            &fp_dir,
            "System.OsString.Posix",
            "module System.OsString.Posix (PosixString) where\n\
             import System.OsString.Internal.Types (PosixString)\n",
        );
        iface(
            &os_dir,
            "System.OsString.Internal.Types",
            "module System.OsString.Internal.Types (PosixString(..)) where\n\
             data Tag = OsTag\n\
             newtype PosixString = PS { getPosixString :: Tag }\n",
        );
        iface(
            &os_dir,
            "System.OsString.Posix",
            "module System.OsString.Posix (PosixString) where\n\
             import System.OsString.Internal.Types (PosixString)\n",
        );
        home.write(
            "PackAscii.hs",
            "{-# LANGUAGE PackageImports #-}\n\
             module PackAscii (unpack) where\n\
             import \"os-string\" System.OsString.Posix (PosixString)\n\
             import qualified \"os-string\" System.OsString.Internal.Types as PS\n\
             unpack :: PosixString -> PS.PosixString\n\
             unpack p = PS.PS (PS.getPosixString p)\n",
        );
        let mut d = Driver::new(
            vec![home.0.clone()],
            vec![fp_dir, os_dir],
            Vec::new(),
        );
        d.load("PackAscii").unwrap();
        assert!(!d.loaded.contains("System.OsString.Internal.Types_pkg_os_string"));
    }

    #[test]
    fn failed_dependency_clears_loading_stack() {
        let s = Sources::new();
        s.write("A.hs", "module A where\nimport Missing");
        let mut d = s.driver();
        assert!(d.load("A").is_err());
        assert!(d.loading.is_empty());
    }

    #[test]
    fn hidden_module_not_leaked_after_owner_loads_it() {
        // Package `pkg_p` exposes `P.Public` and `P.Public2` (both importing hidden `P.Secret`).
        // Loading `P.Public` must NOT make `P.Secret` visible to home modules or to another
        // package `pkg_q`, while `P.Public2` in `pkg_p` must still be able to import `P.Secret`.
        let src = Sources::new();
        let (pkg_p, pkg_q, home) = (Sources::new(), Sources::new(), Sources::new());
        let iface = |pkg: &Sources, module: &str, text: &str| {
            let rel = format!("{}.hs", module.replace('.', "/"));
            let path = src.0.join(&rel);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            std::fs::write(&path, text).unwrap();
            let hi = pkg.0.join(format!("{}.hi", module.replace('.', "/")));
            if let Some(parent) = hi.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            write_interface(&hi, module, &path, &path, &["-XNoImplicitPrelude".into()]).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        iface(&pkg_p, "P.Secret", "module P.Secret (secretVal) where\ndata Secret = Secret\nsecretVal :: Secret\nsecretVal = Secret\n");
        iface(&pkg_p, "P.Public", "module P.Public (pubVal) where\nimport P.Secret (secretVal)\npubVal = secretVal\n");
        iface(&pkg_p, "P.Public2", "module P.Public2 (pubVal2) where\nimport P.Secret (secretVal)\npubVal2 = secretVal\n");
        iface(&pkg_q, "Q.Steal", "module Q.Steal (stolen) where\nimport P.Public (pubVal)\nimport P.Secret (secretVal)\nstolen = (pubVal, secretVal)\n");
        home.write("HomeSteal.hs", "{-# LANGUAGE NoImplicitPrelude #-}\nmodule HomeSteal where\nimport P.Public (pubVal)\nimport P.Secret (secretVal)\nsteal = secretVal\n");

        let hidden_flag = format!("{HIDDEN_MOD_FLAG}{}=P.Secret", pkg_p.0.display());
        let mut d = Driver::new(
            vec![home.0.clone()],
            vec![pkg_p.0.clone(), pkg_q.0.clone()],
            vec![hidden_flag],
        );

        // Before loading anything, P.Secret is not visible.
        assert!(d.find_module("P.Secret").is_none());
        assert!(d.load("P.Secret").is_err());

        // Loading P.Public succeeds (it legitimately loads its own package's P.Secret).
        d.load("P.Public").unwrap();

        // After P.Public loaded P.Secret, P.Secret must STILL not be visible globally.
        assert!(d.find_module("P.Secret").is_none());
        let err = d.load("P.Secret").expect_err("direct load of hidden P.Secret must fail");
        assert!(err.contains("Could not find module ‘P.Secret’"), "unexpected error: {err}");
        let err = d.load("HomeSteal").expect_err("home module importing hidden P.Secret must fail");
        assert!(err.contains("Could not find module ‘P.Secret’"), "unexpected error: {err}");
        let err = d.load("Q.Steal").expect_err("unrelated package importing hidden P.Secret must fail");
        assert!(err.contains("Could not find module ‘P.Secret’"), "unexpected error: {err}");

        // Another module in the owning package P must still be able to import P.Secret.
        d.load("P.Public2").unwrap();
    }

    #[test]
    fn package_module_does_not_resolve_home_prelude_or_home_modules() {
        // Mirrors `scanner` (home `compat/Prelude.hs` shadowing `base`'s `Prelude` while
        // `bytestring` uses `import Prelude hiding (concat)` and defines its own `concat`)
        // as well as package modules relying on `ImplicitPrelude` or `.hs-boot` lookup.
        let src = Sources::new();
        let (pkg_base, pkg_bs, home) = (Sources::new(), Sources::new(), Sources::new());
        let iface = |pkg: &Sources, module: &str, text: &str, flags: &[String]| {
            let rel = format!("{}.hs", module.replace('.', "/"));
            let path = src.0.join(&rel);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            std::fs::write(&path, text).unwrap();
            let hi = pkg.0.join(format!("{}.hi", module.replace('.', "/")));
            if let Some(parent) = hi.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            write_interface(&hi, module, &path, &path, flags).unwrap();
            std::fs::remove_file(&path).unwrap();
        };
        let no_imp = vec!["-XNoImplicitPrelude".to_string()];
        iface(
            &pkg_base,
            "Prelude",
            "module Prelude (BaseTok(..), concat, baseOnly) where\n\
             data BaseTok = BaseTok\n\
             concat :: BaseTok -> BaseTok\n\
             concat x = x\n\
             baseOnly :: BaseTok\n\
             baseOnly = BaseTok\n",
            &no_imp,
        );
        iface(
            &pkg_bs,
            "Bs.Hiding",
            "module Bs.Hiding (concat, fromBase) where\n\
             import Prelude hiding (concat)\n\
             concat :: BaseTok -> BaseTok\n\
             concat x = x\n\
             fromBase :: BaseTok\n\
             fromBase = baseOnly\n",
            &[],
        );
        iface(
            &pkg_bs,
            "Bs.Implicit",
            "module Bs.Implicit (impVal) where\n\
             impVal :: BaseTok\n\
             impVal = baseOnly\n",
            &[],
        );
        iface(
            &pkg_bs,
            "Bs.NeedsHome",
            "module Bs.NeedsHome where\n\
             import HomeOnly (homeVal)\n\
             stolen = homeVal\n",
            &no_imp,
        );
        std::fs::write(
            home.0.join("Prelude.hs"),
            "{-# LANGUAGE NoImplicitPrelude #-}\n\
             module Prelude (HomeTok(..), concat, homeOnly) where\n\
             data HomeTok = HomeTok\n\
             concat :: HomeTok -> HomeTok\n\
             concat x = x\n\
             homeOnly :: HomeTok\n\
             homeOnly = HomeTok\n",
        )
        .unwrap();
        std::fs::write(
            home.0.join("HomeOnly.hs"),
            "{-# LANGUAGE NoImplicitPrelude #-}\n\
             module HomeOnly (homeVal) where\n\
             import Prelude (HomeTok(..), homeOnly)\n\
             homeVal :: HomeTok\n\
             homeVal = homeOnly\n",
        )
        .unwrap();
        std::fs::write(
            home.0.join("Shared.hs-boot"),
            "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Shared where\n",
        )
        .unwrap();
        std::fs::write(
            home.0.join("HomeMain.hs"),
            "module HomeMain (useHome, useBs) where\n\
             import Bs.Hiding (fromBase)\n\
             import qualified Bs.Hiding as Bs\n\
             import Bs.Implicit (impVal)\n\
             data Pair a b = Pair a b\n\
             useHome :: HomeTok\n\
             useHome = homeOnly\n\
             useBs = Pair (Bs.concat fromBase) impVal\n",
        )
        .unwrap();

        let make_driver = || {
            Driver::new(
                vec![home.0.clone()],
                vec![pkg_base.0.clone(), pkg_bs.0.clone()],
                Vec::new(),
            )
        };

        // Direct lookup: home resolves home modules/boots, packages resolve only packages.
        let mut d = make_driver();
        assert!(d.find_module_for("Prelude", None).is_some_and(|f| f.home));
        let pkg_prelude = d
            .find_module_for("Prelude", Some(&pkg_bs.0))
            .expect("package must resolve Prelude from pkg_base");
        assert!(!pkg_prelude.home);
        assert_eq!(pkg_prelude.pkg_dir.as_deref(), Some(pkg_base.0.as_path()));
        assert!(d.find_module_for("HomeOnly", None).is_some_and(|f| f.home));
        assert!(d.find_module_for("HomeOnly", Some(&pkg_bs.0)).is_none());
        assert!(d.find_boot_for("Shared", None, None).is_some());
        assert!(d.find_boot_for("Shared", None, Some(&pkg_bs.0)).is_none());

        // A package module importing a home-only module must fail instead of reading home search dirs.
        let err = d
            .load("Bs.NeedsHome")
            .expect_err("package module must not resolve home-only HomeOnly");
        assert!(err.contains("Could not find module ‘HomeOnly’"), "unexpected error: {err}");

        // Order 1: HomeMain loads home Prelude first, then package modules Bs.Hiding & Bs.Implicit.
        d.load("HomeMain").unwrap();

        // Order 2: package modules load BEFORE home Prelude, then HomeMain still gets home Prelude.
        let mut d2 = make_driver();
        d2.load("Bs.Hiding").unwrap();
        d2.load("Bs.Implicit").unwrap();
        d2.load("HomeMain").unwrap();
    }

    #[test]
    fn fundep_non_orphan_instances_are_isolated_across_sibling_modules() {
        // Mirrors helf-1.0.20240318: Value defines MonadEval with functional dependencies;
        // MonoVal and ClosVal each define a local Val type and a non-orphan MonadEval instance
        // without importing each other.
        let s = Sources::new();
        s.write(
            "Value.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Value where
class MonadEval head val env m | val -> head, m -> val, m -> env where
  eval :: env -> head -> m val
"#,
        );
        s.write(
            "MonoVal.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, UndecidableInstances #-}
module MonoVal where
import Value
data Val = MVal
data Head = MHead
data Env = MEnv Val
class Sig v m where getSig :: m v
instance Sig Val m => MonadEval Head Val Env m where
  eval _ _ = getSig
"#,
        );
        s.write(
            "ClosVal.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, UndecidableInstances #-}
module ClosVal where
import Value
data Val = CVal
data Head = CHead
data Env = CEnv Val
class Sig v m where getSig :: m v
instance Sig Val m => MonadEval Head Val Env m where
  eval _ _ = getSig
"#,
        );
        s.write(
            "UseMono.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances #-}
module UseMono where
import Value
import MonoVal
newtype M1 a = M1 a
instance Sig Val M1 where getSig = M1 MVal
runM1 :: M1 a -> a
runM1 (M1 x) = x
useMono :: Val
useMono = runM1 (eval (MEnv MVal) MHead)
"#,
        );
        s.write(
            "UseClos.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances #-}
module UseClos where
import Value
import ClosVal
newtype M2 a = M2 a
instance Sig Val M2 where getSig = M2 CVal
runM2 :: M2 a -> a
runM2 (M2 x) = x
useClos :: Val
useClos = runM2 (eval (CEnv CVal) CHead)
"#,
        );
        s.write(
            "BothNoUse.hs",
            r#"module BothNoUse where
import UseMono (useMono)
import UseClos (useClos)
import qualified MonoVal
import qualified ClosVal
data Pair a b = Pair a b
both :: Pair MonoVal.Val ClosVal.Val
both = Pair useMono useClos
"#,
        );
        s.write(
            "DirectConflict.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, UndecidableInstances #-}
module DirectConflict where
import Value
import MonoVal ()
data Val = DVal
data Head = DHead
data Env = DEnv Val
class Sig v m where getSig :: m v
instance Sig Val m => MonadEval Head Val Env m where
  eval _ _ = getSig
"#,
        );
        s.write(
            "TransitiveConflict.hs",
            r#"{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, UndecidableInstances #-}
module TransitiveConflict where
import Value
import UseMono ()
data Val = TVal
data Head = THead
data Env = TEnv Val
class Sig v m where getSig :: m v
instance Sig Val m => MonadEval Head Val Env m where
  eval _ _ = getSig
"#,
        );

        let mut d = s.driver();
        // Compile MonoVal + UseMono first, then ClosVal + UseClos, then BothNoUse in one session.
        d.load("UseMono").unwrap();
        d.load("UseClos").unwrap();
        d.load("BothNoUse").unwrap();

        // Directly or transitively importing MonoVal MUST still report a fundep conflict.
        let direct_err = d
            .load("DirectConflict")
            .expect_err("direct import of MonoVal must cause fundep conflict");
        assert!(
            direct_err.contains("Functional dependencies conflict between instance declarations:"),
            "unexpected error: {direct_err}"
        );
        let trans_err = d
            .load("TransitiveConflict")
            .expect_err("transitive import of MonoVal must cause fundep conflict");
        assert!(
            trans_err.contains("Functional dependencies conflict between instance declarations:"),
            "unexpected error: {trans_err}"
        );
    }

    #[test]
    fn write_interface_keeps_cc_option_only_for_capi_and_bundles_optc_headers() {
        let s = Sources::new();
        let inc_dir = s.0.join("inc");
        std::fs::create_dir_all(&inc_dir).unwrap();
        std::fs::write(inc_dir.join("optc_hdr.h"), "#define OPTC_HDR_VAL 42\n").unwrap();

        let capi_src = s.0.join("CapiMod.hs");
        std::fs::write(
            &capi_src,
            "{-# LANGUAGE CApiFFI, NoImplicitPrelude #-}\nmodule CapiMod where\nforeign import capi \"optc_hdr.h OPTC_HDR_VAL\" c_val :: Int\n",
        )
        .unwrap();
        let capi_hi = s.0.join("CapiMod.hi");
        let flags = vec![
            "-XCApiFFI".to_string(),
            "-cc-option=-DPCRE2_CODE_UNIT_WIDTH=8".to_string(),
            format!("-cc-option=-I{}", inc_dir.display()),
        ];
        write_interface(&capi_hi, "CapiMod", &capi_src, &capi_src, &flags).unwrap();
        let (_, loaded_flags) = read_interface(&capi_hi).expect("capi .hi reads");
        assert!(
            loaded_flags.iter().any(|f| f == "-cc-option=-DPCRE2_CODE_UNIT_WIDTH=8"),
            "capi .hi must preserve -cc-option flags, got: {loaded_flags:?}"
        );
        let has_bundled_hdr = loaded_flags.iter().any(|f| {
            f.strip_prefix("-I")
                .is_some_and(|dir| Path::new(dir).join("optc_hdr.h").is_file())
        });
        assert!(
            has_bundled_hdr,
            "capi .hi must bundle headers from -cc-option=-I, got: {loaded_flags:?}"
        );

        let plain_src = s.0.join("PlainMod.hs");
        std::fs::write(&plain_src, "{-# LANGUAGE NoImplicitPrelude #-}\nmodule PlainMod where\nx = ()\n").unwrap();
        let plain_hi = s.0.join("PlainMod.hi");
        write_interface(&plain_hi, "PlainMod", &plain_src, &plain_src, &flags).unwrap();
        let (_, plain_flags) = read_interface(&plain_hi).expect("plain .hi reads");
        assert!(
            !plain_flags.iter().any(|f| f.starts_with("-cc-option=")),
            "non-capi .hi must not keep -cc-option flags, got: {plain_flags:?}"
        );
    }

    #[test]
    fn capi_sources_isolates_per_module_optc_flags() {
        let s = Sources::new();
        let inc_dir = s.0.join("inc");
        let build_dir = s.0.join("build");
        std::fs::create_dir_all(&inc_dir).unwrap();
        std::fs::create_dir_all(&build_dir).unwrap();
        std::fs::write(
            inc_dir.join("pcre_like.h"),
            "#ifndef PCRE2_CODE_UNIT_WIDTH\n#error \"missing PCRE2_CODE_UNIT_WIDTH\"\n#endif\nstatic inline int pcre_like_width(void) { return PCRE2_CODE_UNIT_WIDTH; }\n",
        )
        .unwrap();
        std::fs::write(
            inc_dir.join("other_like.h"),
            "#ifdef PCRE2_CODE_UNIT_WIDTH\n#error \"PCRE2_CODE_UNIT_WIDTH bled into other package\"\n#endif\nstatic inline int other_like_val(void) { return 7; }\n",
        )
        .unwrap();

        let pcre_prim = "capi:>w:pcre_like_width:pcre_like.h:0";
        let other_prim = "capi:>w:other_like_val:other_like.h:0";
        let binds = vec![
            TopBind {
                name: "Pcre.w".into(),
                body: crate::core::Core::Prim(format!("!{pcre_prim}"), Vec::new()),
            },
            TopBind {
                name: "Other.v".into(),
                body: crate::core::Core::Prim(other_prim.into(), Vec::new()),
            },
        ];
        let mut prim_flags = HashMap::new();
        prim_flags.insert(
            pcre_prim.to_string(),
            vec!["-cc-option=-DPCRE2_CODE_UNIT_WIDTH=8".to_string()],
        );
        prim_flags.insert(other_prim.to_string(), Vec::new());

        let base_flags = vec![format!("-I{}", inc_dir.display())];
        let sources = capi_sources(&binds, &base_flags, &prim_flags).unwrap();
        assert_eq!(sources.len(), 2, "distinct flag sets must emit separate capi C files");
        let objs = compile_c_sources(&sources, &build_dir)
            .expect("both isolated capi wrappers must compile cleanly");
        assert_eq!(objs.len(), 2);
    }

    #[test]
    fn capi_sources_splits_conflicting_headers_with_same_flags() {
        // Mirrors `hstratus` linking both `crypton` and `cryptonite`: two distinct headers with
        // identical compiler flags define conflicting `static inline` helpers and `k` arrays.
        // Splitting by `(header, flags)` isolates each header in its own `.c` translation unit
        // while keeping multiple imports from the same header grouped and deduplicating `&sym`
        // address wrappers across translation units.
        let s = Sources::new();
        let inc_dir = s.0.join("inc");
        let build_dir = s.0.join("build");
        std::fs::create_dir_all(&inc_dir).unwrap();
        std::fs::create_dir_all(&build_dir).unwrap();
        std::fs::write(
            inc_dir.join("hdr_a.h"),
            "static inline uint64_t cpu_to_be64(uint64_t x) { return x + 1; }\n\
             static const uint32_t k[1] = { 1U };\n\
             extern int shared_capi_sym;\n\
             static inline int64_t hdr_a_f1(int64_t x) { return (int64_t)(cpu_to_be64((uint64_t)x) + k[0]); }\n\
             static inline int64_t hdr_a_f2(int64_t x) { return (int64_t)(cpu_to_be64((uint64_t)x) + 2); }\n",
        )
        .unwrap();
        std::fs::write(
            inc_dir.join("hdr_b.h"),
            "static inline uint64_t cpu_to_be64(uint64_t x) { return x + 10; }\n\
             static const uint64_t k[1] = { 2ULL };\n\
             extern int shared_capi_sym;\n\
             static inline int64_t hdr_b_f1(int64_t x) { return (int64_t)(cpu_to_be64((uint64_t)x) + k[0]); }\n",
        )
        .unwrap();

        let binds = vec![
            TopBind {
                name: "A.f1".into(),
                body: crate::core::Core::Prim("capi:i>i:hdr_a_f1:hdr_a.h:0".into(), Vec::new()),
            },
            TopBind {
                name: "A.f2".into(),
                body: crate::core::Core::Prim("capi:i>i:hdr_a_f2:hdr_a.h:0".into(), Vec::new()),
            },
            TopBind {
                name: "A.addr".into(),
                body: crate::core::Core::Prim("capi:>p:&shared_capi_sym:hdr_a.h:0".into(), Vec::new()),
            },
            TopBind {
                name: "B.f1".into(),
                body: crate::core::Core::Prim("capi:i>i:hdr_b_f1:hdr_b.h:0".into(), Vec::new()),
            },
            TopBind {
                name: "B.addr".into(),
                body: crate::core::Core::Prim("capi:>p:&shared_capi_sym:hdr_b.h:0".into(), Vec::new()),
            },
        ];

        let base_flags = vec![format!("-I{}", inc_dir.display())];
        let sources = capi_sources(&binds, &base_flags, &HashMap::new()).unwrap();
        assert_eq!(sources.len(), 2, "distinct headers must emit separate capi C files while grouping per header");

        let contents: Vec<String> = sources
            .iter()
            .map(|(p, _)| std::fs::read_to_string(p).unwrap())
            .collect();
        assert_eq!(
            contents.iter().filter(|c| c.contains("#include <hdr_a.h>")).count(),
            1,
            "hdr_a.h must be included in exactly one C file: {contents:?}"
        );
        assert_eq!(
            contents.iter().filter(|c| c.contains("#include <hdr_b.h>")).count(),
            1,
            "hdr_b.h must be included in exactly one C file: {contents:?}"
        );
        assert_eq!(
            contents
                .iter()
                .filter(|c| c.contains("hsc_capi_addr_shared_capi_sym"))
                .count(),
            1,
            "address wrapper must be deduplicated across per-header C files: {contents:?}"
        );

        let objs = compile_c_sources(&sources, &build_dir)
            .expect("conflicting headers split across separate C files must compile cleanly");
        assert_eq!(objs.len(), 2);
    }

    #[test]
    fn program_c_code_orders_archives_before_libs_and_includes_link_opts() {
        let mut d = Driver::new(
            Vec::new(),
            Vec::new(),
            vec![
                "-hsc-lib=z".into(),
                "-hsc-archive=/tmp/libHSzlib.a".into(),
                "-hsc-libdir=/tmp/custom-lib".into(),
                "-hsc-ldopt=-Wl,--as-needed".into(),
            ],
        );
        d.link_opts = vec!["-lwayland-client".into()];
        let items = d.program_c_code(&[], &[]).unwrap();
        let pos = |needle: &str| {
            items
                .iter()
                .position(|(p, _)| p.to_string_lossy().ends_with(needle))
                .unwrap_or_else(|| panic!("missing {needle} in {items:?}"))
        };
        let idx_archive = pos("libHSzlib.a");
        let idx_shim = pos("hsc-rts-shim.c");
        let idx_libdir = pos("-L/tmp/custom-lib");
        let idx_libz = pos("-lz");
        let idx_ldopt = pos("-Wl,--as-needed");
        let idx_wayland = pos("-lwayland-client");
        assert!(idx_archive < idx_libdir, "archives must precede -L flags: {items:?}");
        assert!(idx_archive < idx_libz, "archives must precede -l flags: {items:?}");
        assert!(idx_shim < idx_libz, "hsc-rts-shim.c must precede -l flags: {items:?}");
        assert!(idx_libdir < idx_libz, "-L flags must precede -l flags: {items:?}");
        assert!(idx_libz < idx_ldopt, "pkg -l flags should precede -hsc-ldopt: {items:?}");
        assert!(idx_archive < idx_wayland, "driver link_opts must appear after archives: {items:?}");
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn c_sources_library_links_lib_listed_before_archive_and_loads_symbols() {
        let s = Sources::new();
        let dep_c = s.0.join("dep.c");
        let dep_so = s.0.join("libhsctestdep.so");
        let direct_c = s.0.join("direct.c");
        let direct_so = s.0.join("libhsctestdirect.so");
        let caller_c = s.0.join("caller.c");
        let caller_o = s.0.join("caller.o");
        let caller_a = s.0.join("libhsctestcaller.a");
        let text_c = s.0.join("text_like.c");

        std::fs::write(&dep_c, "int hsc_test_dep_add(int x) { return x + 41; }\n").unwrap();
        std::fs::write(&direct_c, "int hsc_test_direct_sym(void) { return 123; }\n").unwrap();
        std::fs::write(
            &caller_c,
            "extern int hsc_test_dep_add(int);\nint hsc_test_caller(void) { return hsc_test_dep_add(1); }\n",
        )
        .unwrap();
        std::fs::write(&text_c, "int hsc_test_text_rev(void) { return 99; }\n").unwrap();

        let run_ok = |prog: &str, args: &[&str]| {
            let st = std::process::Command::new(prog).args(args).status().unwrap();
            assert!(st.success(), "{prog} {args:?} failed");
        };
        run_ok("gcc", &["-shared", "-fPIC", dep_c.to_str().unwrap(), "-o", dep_so.to_str().unwrap()]);
        run_ok("gcc", &["-shared", "-fPIC", direct_c.to_str().unwrap(), "-o", direct_so.to_str().unwrap()]);
        run_ok("gcc", &["-c", "-fPIC", caller_c.to_str().unwrap(), "-o", caller_o.to_str().unwrap()]);
        run_ok("ar", &["crs", caller_a.to_str().unwrap(), caller_o.to_str().unwrap()]);

        // Deliberately pass `-l` BEFORE the `.a` archive (reproducing the pantry/zlib ordering bug)
        // plus an unreferenced `-lhsctestdirect` (reproducing `-lwayland-client` under `--as-needed`).
        let sources = vec![
            (PathBuf::from(format!("-L{}", s.0.display())), Vec::new()),
            (PathBuf::from("-lhsctestdep"), Vec::new()),
            (PathBuf::from("-lhsctestdirect"), Vec::new()),
            (PathBuf::from(format!("-Wl,-rpath,{}", s.0.display())), Vec::new()),
            (caller_a, Vec::new()),
            (text_c, Vec::new()),
        ];
        let so = c_sources_library(&sources)
            .expect("c_sources_library succeeds")
            .expect("returns .so path");
        let load_res = crate::ccall::load(&so.display().to_string());
        let _ = std::fs::remove_file(&so);
        load_res.expect("dlopen of cbits .so succeeds");
        assert!(crate::ccall::lookup("hsc_test_caller").is_some());
        assert!(crate::ccall::lookup("hsc_test_text_rev").is_some());
        assert!(crate::ccall::lookup("hsc_test_dep_add").is_some());
        assert!(crate::ccall::lookup("hsc_test_direct_sym").is_some());
    }
}

/// Runs a compiled program (its Core, decoded) on a thread with a large stack, since evaluation
/// is recursive. Returns the exit code.
pub fn run_binds_code(binds: Vec<crate::core::TopBind>, prog_name: String) -> i32 {
    let handle = std::thread::Builder::new()
        .stack_size(4 << 30)
        .spawn(move || {
            crate::interp::conc::set_stack_base();
            let rt = crate::interp::Runtime::new(binds, prog_name);
            crate::interp::run_main(&rt)
        })
        .expect("spawn interpreter thread");
    // This thread only waits: signals go to the program's threads.
    crate::signals::block_all();
    handle.join().unwrap_or(1)
}

/// Runs the program in a payload (serialised Core) that a compiled program carries.
pub fn run_payload_bytes(payload: Vec<u8>) -> i32 {
    let binds = match crate::core::serial::decode(&payload) {
        Ok(b) => b,
        Err(e) => {
            eprintln!("corrupt program payload: {e}");
            return 1;
        }
    };
    load_cbits(&binds);
    let prog_name = std::env::args()
        .next()
        .and_then(|a| std::path::Path::new(&a).file_name().map(|s| s.to_string_lossy().into_owned()))
        .unwrap_or_else(|| "main".into());
    run_binds_code(binds, prog_name)
}

/// Compiles the C sources of a program's packages into objects in `dir` (`-fPIC`, for a shared
/// library too). Answers the object files.
pub fn compile_c_sources(sources: &[(PathBuf, Vec<String>)], dir: &Path) -> Result<Vec<PathBuf>, String> {
    let c_opt = if crate::core::opt_level() == 0 { "-O0" } else { "-O2" };
    let include_flag = format!("-I{}", default_lib_dir().join("include").display());
    let results: Vec<Result<Vec<PathBuf>, String>> =
        crate::pool::par_map_chunks(sources, 1, 2, |base_idx, chunk| {
            let mut local = Vec::new();
            for (offset, (src, flags)) in chunk.iter().enumerate() {
                let i = base_idx + offset;
                // A C library or linker option (`-lm`, `-L...`, `-Wl,...`) or compiled object / shared library is passed on as it is.
                let src_str = src.to_string_lossy();
                if src_str.starts_with('-')
                    || src.extension().is_some_and(|e| e == "o")
                    || src_str.ends_with(".so")
                    || src_str.contains(".so.")
                {
                    local.push(src.clone());
                    continue;
                }
                if src.extension().and_then(|e| e.to_str()).is_some_and(|e| {
                    matches!(
                        e.to_ascii_lowercase().as_str(),
                        "h" | "hh" | "hpp" | "hxx" | "h++" | "inc" | "inl"
                    )
                }) {
                    continue;
                }
                // A library archive: its objects, all of them (the program finds its C functions by name).
                if src.extension().is_some_and(|e| e == "a") {
                    let sub = dir.join(format!("a{i}"));
                    std::fs::create_dir_all(&sub).map_err(|e| format!("{}: {e}", sub.display()))?;
                    let abs = std::fs::canonicalize(src).map_err(|e| format!("{}: {e}", src.display()))?;
                    let st = std::process::Command::new("ar")
                        .arg("x")
                        .arg(&abs)
                        .current_dir(&sub)
                        .status()
                        .map_err(|e| format!("ar: {e}"))?;
                    if !st.success() {
                        return Err(format!("ar failed on {}", src.display()));
                    }
                    let mut objs: Vec<PathBuf> = std::fs::read_dir(&sub)
                        .map_err(|e| e.to_string())?
                        .filter_map(|e| e.ok().map(|e| e.path()))
                        .filter(|p| p.extension().is_some_and(|e| e == "o"))
                        .collect();
                    objs.sort();
                    local.extend(objs);
                    continue;
                }
                let obj = dir.join(format!(
                    "c{i}-{}.o",
                    src.file_stem().map(|s| s.to_string_lossy().into_owned()).unwrap_or_default()
                ));
                let mut args: Vec<String> = vec!["-c".into(), c_opt.into(), "-fPIC".into(), "-w".into()];
                args.push(include_flag.clone());
                for f in flags {
                    args.push(f.strip_prefix("-cc-option=").unwrap_or(f).to_string());
                }
                // The packages' C sources are the same from one link to the next: their objects are
                // cached (see `c_object_cache`).
                let cache = c_object_cache::Cache::new(src, &args);
                if let Some(cache) = &cache {
                    if cache.fetch(&obj) {
                        local.push(obj);
                        continue;
                    }
                }
                let deps = dir.join(format!("c{i}.d"));
                let mut cmd = std::process::Command::new("gcc");
                // The options as before: the source and output after the first four, then the rest.
                cmd.args(&args[..4]).arg(src).arg("-o").arg(&obj).args(&args[4..]);
                if cache.is_some() {
                    cmd.arg("-MD").arg("-MF").arg(&deps);
                }
                let st = cmd.status().map_err(|e| format!("gcc: {e}"))?;
                if !st.success() {
                    return Err(format!("gcc failed on {}", src.display()));
                }
                if let Some(cache) = &cache {
                    cache.store(&obj, &deps);
                }
                local.push(obj);
            }
            Ok(local)
        });
    let mut out = Vec::new();
    for res in results {
        out.extend(res?);
    }
    Ok(out)
}

/// A cache of the objects of C sources compiled at a program's link (the packages' `c-sources`),
/// in `~/.cache/hsc/c-objects/`, as ccache's direct mode keeps them. An entry is found by the
/// source's text, the compiler's arguments and identity and the environment variables that move
/// its include path; it lists every file the compilation read (gcc's `-MD` output) with a hash
/// of its contents, and is used only when all of them still have those contents. `HSC_NO_CACHE`
/// turns it off.
mod c_object_cache {
    use std::path::{Path, PathBuf};

    pub struct Cache {
        dir: PathBuf,
        record: PathBuf,
    }

    /// gcc's version and target, and the variables that add include directories: part of every key.
    fn compiler_identity() -> Option<&'static str> {
        static ID: std::sync::OnceLock<Option<String>> = std::sync::OnceLock::new();
        ID.get_or_init(|| {
            let out = std::process::Command::new("gcc").args(["-dumpfullversion", "-dumpmachine"]).output().ok()?;
            if !out.status.success() {
                return None;
            }
            let mut id = String::from_utf8_lossy(&out.stdout).into_owned();
            for v in ["CPATH", "C_INCLUDE_PATH", "CPLUS_INCLUDE_PATH", "GCC_EXEC_PREFIX", "COMPILER_PATH"] {
                id.push_str(&format!("{v}={:?}\n", std::env::var_os(v)));
            }
            Some(id)
        })
        .as_deref()
    }

    fn hash_file(path: &Path) -> Option<String> {
        std::fs::read(path).ok().map(|bytes| super::md5_hex(&bytes))
    }

    /// The files a make-style dependency file (`gcc -MD`) names after its target.
    pub(super) fn parse_deps(text: &str) -> Vec<String> {
        let text = text.replace("\\\r\n", " ").replace("\\\n", " ");
        // Only the first rule (`-MP` would add empty ones for headers).
        let first = text.lines().next().unwrap_or("");
        let Some(colon) = first.find(": ") else { return Vec::new() };
        let mut out = Vec::new();
        let mut cur = String::new();
        let mut chars = first[colon + 2..].chars().peekable();
        while let Some(c) = chars.next() {
            match c {
                '\\' if chars.peek() == Some(&' ') || chars.peek() == Some(&'#') => cur.push(chars.next().unwrap()),
                '$' if chars.peek() == Some(&'$') => cur.push(chars.next().unwrap()),
                c if c.is_whitespace() => {
                    if !cur.is_empty() {
                        out.push(std::mem::take(&mut cur));
                    }
                }
                c => cur.push(c),
            }
        }
        if !cur.is_empty() {
            out.push(cur);
        }
        out
    }

    impl Cache {
        /// The entry for compiling `src` with `args`; `None` when there is no cache.
        pub fn new(src: &Path, args: &[String]) -> Option<Cache> {
            if std::env::var_os("HSC_NO_CACHE").is_some() {
                return None;
            }
            let text = std::fs::read(src).ok()?;
            let mut key = format!("hsc c-object 1\n{}\n{}\n", compiler_identity()?, src.display());
            if src.is_relative() {
                key.push_str(&format!("cwd {}\n", std::env::current_dir().ok()?.display()));
            }
            for a in args {
                key.push_str(a);
                key.push('\0');
            }
            key.push_str(&super::md5_hex(&text));
            let digest = super::md5_hex(key.as_bytes());
            let dir = super::cache_dir("c-objects");
            std::fs::create_dir_all(&dir).ok()?;
            Some(Cache { record: dir.join(format!("{digest}.deps")), dir })
        }

        /// Copies the cached object to `obj` when every file its compilation read is unchanged.
        pub fn fetch(&self, obj: &Path) -> bool {
            let Ok(record) = std::fs::read_to_string(&self.record) else { return false };
            let mut lines = record.lines();
            // The first line names the object by the hash of its contents.
            let Some(object) = lines.next().and_then(|l| l.strip_prefix("object\t")) else { return false };
            let mut any = false;
            for line in lines {
                let Some((hash, path)) = line.split_once('\t') else { return false };
                if hash_file(Path::new(path)).as_deref() != Some(hash) {
                    return false;
                }
                any = true;
            }
            let cached = self.dir.join(format!("{object}.o"));
            any && hash_file(&cached).as_deref() == Some(object) && std::fs::copy(&cached, obj).is_ok()
        }

        /// Saves a fresh compilation's object, with the files gcc says it read (`deps`).
        pub fn store(&self, obj: &Path, deps: &Path) {
            let Ok(text) = std::fs::read_to_string(deps) else { return };
            let files = parse_deps(&text);
            let Some(object) = hash_file(obj) else { return };
            if files.is_empty() {
                return;
            }
            let mut record = format!("object\t{object}\n");
            for f in &files {
                // A relative name is gcc's, against the current directory.
                let path = std::fs::canonicalize(f).unwrap_or_else(|_| PathBuf::from(f));
                let Some(hash) = hash_file(&path) else { return };
                record.push_str(&format!("{hash}\t{}\n", path.display()));
            }
            static TMP_SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
            let pid = std::process::id();
            let seq = TMP_SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            let cached = self.dir.join(format!("{object}.o"));
            let tmp_obj = self.dir.join(format!("{object}.o.tmp{pid}.{seq}"));
            let tmp_rec = self.record.with_extension(format!("deps.tmp{pid}.{seq}"));
            // The object goes in first, so that a record always finds its object.
            if (cached.is_file() || (std::fs::copy(obj, &tmp_obj).is_ok() && std::fs::rename(&tmp_obj, &cached).is_ok()))
                && std::fs::write(&tmp_rec, record).is_ok()
            {
                let _ = std::fs::rename(&tmp_rec, &self.record);
            }
            let _ = std::fs::remove_file(&tmp_obj);
            let _ = std::fs::remove_file(&tmp_rec);
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        #[test]
        fn dependency_files_name_their_inputs() {
            let text = "out/c0.o: cbits/a\\ b.c /usr/include/stdio.h \\\n  include/x$$y.h\n\ninclude/x$$y.h:\n";
            assert_eq!(parse_deps(text), ["cbits/a b.c", "/usr/include/stdio.h", "include/x$y.h"]);
            assert!(parse_deps("").is_empty());
        }

        #[test]
        fn an_entry_is_used_only_while_every_input_is_unchanged() {
            let dir = std::env::temp_dir().join(format!("hsc-c-object-cache-{}", std::process::id()));
            let _ = std::fs::remove_dir_all(&dir);
            std::fs::create_dir_all(&dir).unwrap();
            let (src, header, obj, deps) = (dir.join("a.c"), dir.join("a.h"), dir.join("built.o"), dir.join("a.d"));
            std::fs::write(&src, "#include \"a.h\"\n").unwrap();
            std::fs::write(&header, "int x;\n").unwrap();
            std::fs::write(&obj, "object one").unwrap();
            std::fs::write(&deps, format!("built.o: {} {}\n", src.display(), header.display())).unwrap();
            let cache = Cache { record: dir.join("key.deps"), dir: dir.clone() };
            let fetched = dir.join("fetched.o");
            assert!(!cache.fetch(&fetched));
            cache.store(&obj, &deps);
            assert!(cache.fetch(&fetched));
            assert_eq!(std::fs::read(&fetched).unwrap(), b"object one");
            std::fs::write(&header, "int y;\n").unwrap();
            assert!(!cache.fetch(&dir.join("stale.o")));
            // A recompilation replaces the entry.
            std::fs::write(&obj, "object two").unwrap();
            cache.store(&obj, &deps);
            assert!(cache.fetch(&dir.join("again.o")));
            assert_eq!(std::fs::read(dir.join("again.o")).unwrap(), b"object two");
            std::fs::remove_dir_all(&dir).unwrap();
        }
    }
}

/// The shared library of a program's C sources, for the interpreter (cached by their contents and
/// flags under `~/.cache/hsc/cbits`). Answers its path.
pub fn c_sources_library(sources: &[(PathBuf, Vec<String>)]) -> Result<Option<PathBuf>, String> {
    if sources.is_empty() {
        return Ok(None);
    }
    let mut key = String::from("cbits-v2\n");
    for (src, flags) in sources {
        let text = if src.to_string_lossy().starts_with('-') {
            Vec::new()
        } else {
            std::fs::read(src).map_err(|e| format!("{}: {e}", src.display()))?
        };
        key.push_str(&format!("{}\n{}\n{}\n", src.display(), flags.join(" "), text.len()));
        key.push_str(&String::from_utf8_lossy(&text));
    }
    let mut ctx = [0u8; 88];
    crate::interp::md5::init(&mut ctx);
    crate::interp::md5::update(&mut ctx, key.as_bytes());
    let digest: String = crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect();
    let base = std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("hsc")
        .join("cbits");
    let lib = base.join(format!("{digest}.so"));
    if lib.is_file() {
        return Ok(Some(lib));
    }
    let dir = base.join(format!("build-{digest}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    let objs = compile_c_sources(sources, &dir).inspect_err(|_| {
        let _ = std::fs::remove_dir_all(&dir);
    })?;
    // Partition objects before library dirs/flags so `--as-needed` never drops a library that
    // appeared before an archive member referencing it, and wrap `-l` flags with
    // `--no-as-needed`/`--as-needed` so declared `extra-libraries` (e.g. `-lwayland-client`)
    // stay in DT_NEEDED for direct `foreign import ccall` via `dlsym`.
    let mut obj_files: Vec<&PathBuf> = Vec::new();
    let mut lib_dirs: Vec<&PathBuf> = Vec::new();
    let mut lib_flags: Vec<&PathBuf> = Vec::new();
    let mut other_flags: Vec<&PathBuf> = Vec::new();
    for item in &objs {
        let s = item.to_string_lossy();
        if !s.starts_with('-') {
            obj_files.push(item);
        } else if s.starts_with("-L") {
            lib_dirs.push(item);
        } else if s.starts_with("-l") {
            lib_flags.push(item);
        } else if matches!(s.as_ref(), "-static" | "-Bstatic" | "-pie" | "-no-pie")
            || s.starts_with("-Wl,-Bstatic")
            || s.starts_with("-Wl,-static")
        {
            continue;
        } else {
            other_flags.push(item);
        }
    }
    let tmp = dir.join("lib.so");
    let mut cmd = std::process::Command::new("gcc");
    cmd.arg("-shared")
        // As in a program's link (see `write_native_with`): a symbol two packages define once.
        .arg("-Wl,--allow-multiple-definition")
        .args(&obj_files)
        .args(&lib_dirs)
        .args(&other_flags);
    if !lib_flags.is_empty() {
        cmd.arg("-Wl,--no-as-needed")
            .args(&lib_flags)
            .arg("-Wl,--as-needed");
    }
    let st = cmd
        .arg("-o")
        .arg(&tmp)
        .status()
        .map_err(|e| format!("gcc: {e}"))?;
    if !st.success() {
        let _ = std::fs::remove_dir_all(&dir);
        return Err("gcc failed to link the C sources".into());
    }
    std::fs::rename(&tmp, &lib).map_err(|e| format!("{}: {e}", lib.display()))?;
    let _ = std::fs::remove_dir_all(&dir);
    Ok(Some(lib))
}

fn extract_c_flags(flags: &[String]) -> Vec<String> {
    let mut out = Vec::new();
    for f in flags {
        if f.starts_with("-I") || f.starts_with("-D") || f.starts_with("-U") || f.starts_with("-cc-option=") {
            if !out.contains(f) {
                out.push(f.clone());
            }
        }
    }
    out
}

/// Collects every unique `capi:` primitive name referenced by `binds` (stripped of leading `!`
/// safety markers, preserving encounter order).
pub fn collect_capi_prims(binds: &[TopBind]) -> Vec<String> {
    fn walk(c: &crate::core::Core, out: &mut Vec<String>) {
        use crate::core::{Alt, Core};
        match c {
            Core::Prim(n, args) => {
                let key = n.trim_start_matches('!');
                if key.starts_with("capi:") && !out.iter().any(|p| p == key) {
                    out.push(key.to_string());
                }
                args.iter().for_each(|a| walk(a, out));
            }
            Core::App(f, a) => {
                walk(f, out);
                walk(a, out);
            }
            Core::Lam(_, b) => walk(b, out),
            Core::Let(bs, b) => {
                bs.iter().for_each(|(_, e)| walk(e, out));
                walk(b, out);
            }
            Core::Case(s, _, alts) => {
                walk(s, out);
                for a in alts {
                    match a {
                        Alt::Con(_, _, e) | Alt::Lit(_, e) | Alt::Default(e) => walk(e, out),
                    }
                }
            }
            Core::Con(_, args) => args.iter().for_each(|a| walk(a, out)),
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        }
    }
    let mut prims = Vec::new();
    for b in binds {
        walk(&b.body, &mut prims);
    }
    prims
}

/// The C wrappers of a program's `capi` imports, grouped by `(header, flags)` so that:
/// - one package's `-optc=-DFOO` macro flags do not bleed into another package's CAPI headers;
/// - distinct C headers (e.g. `crypton` vs `cryptonite` headers defining conflicting `static inline`
///   helpers or macros) are compiled in separate translation units instead of `#include`d together.
///
/// Each group is written in the cache by its contents and paired with its flags.
pub fn capi_sources(
    binds: &[TopBind],
    base_flags: &[String],
    prim_flags: &HashMap<String, Vec<String>>,
) -> Result<Vec<(PathBuf, Vec<String>)>, String> {
    let prims = collect_capi_prims(binds);
    if prims.is_empty() {
        return Ok(Vec::new());
    }
    let mut groups: Vec<(String, Vec<String>, Vec<String>)> = Vec::new();
    let mut seen_wrappers: HashSet<String> = HashSet::new();
    for prim in prims {
        let Some(c) = crate::ccall::parse_capi(&prim) else { continue };
        let wname = if let Some(sym) = c.symbol.strip_prefix('&') {
            crate::ccall::capi_address_wrapper(sym.trim())
        } else {
            crate::ccall::capi_wrapper_for(&c)
        };
        if !seen_wrappers.insert(wname) {
            continue;
        }
        let header = c.header.to_string();
        let mut eff_flags = prim_flags.get(&prim).cloned().unwrap_or_default();
        for f in base_flags {
            if !eff_flags.contains(f) {
                eff_flags.push(f.clone());
            }
        }
        if let Some((_, _, group_prims)) = groups
            .iter_mut()
            .find(|(h, fs, _)| *h == header && *fs == eff_flags)
        {
            group_prims.push(prim);
        } else {
            groups.push((header, eff_flags, vec![prim]));
        }
    }
    let dir = std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("hsc")
        .join("capi");
    let mut out = Vec::new();
    for (_, mut flags, group_prims) in groups {
        let Some(src) = crate::ccall::capi_stubs(&group_prims) else { continue };
        let mut ctx = [0u8; 88];
        crate::interp::md5::init(&mut ctx);
        crate::interp::md5::update(&mut ctx, src.as_bytes());
        let digest: String = crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect();
        std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
        let path = dir.join(format!("capi-{digest}.c"));
        if !path.is_file() {
            std::fs::write(&path, src).map_err(|e| format!("{}: {e}", path.display()))?;
        }
        // The wrappers pass array and state arguments (`MutableByteArray# s`) as 64-bit integers,
        // which a pointer parameter receives the same way on x86-64: newer compilers would make
        // that an error.
        for extra in ["-cc-option=-Wno-int-conversion", "-cc-option=-Wno-incompatible-pointer-types"] {
            if !flags.iter().any(|f| f == extra) {
                flags.push(extra.to_string());
            }
        }
        out.push((path, flags));
    }
    Ok(out)
}

/// The C wrappers of a program's capi imports, as a C source to compile with the program (written
/// in the cache, by its contents), with the flags to compile it with.
pub fn capi_source(binds: &[TopBind], flags: &[String]) -> Result<Option<(PathBuf, Vec<String>)>, String> {
    Ok(capi_sources(binds, flags, &HashMap::new())?.into_iter().next())
}

/// The C functions of a program's foreign exports, as a C source to compile with the program
/// (written in the cache, by its contents).
pub fn export_source(binds: &[TopBind]) -> Result<Option<(PathBuf, Vec<String>)>, String> {
    let exports: Vec<&str> = binds.iter().map(|b| b.name.as_str()).filter(|n| crate::core::foreign_export(n).is_some()).collect();
    let Some(src) = crate::ccall::export_stubs(&exports) else { return Ok(None) };
    let mut ctx = [0u8; 88];
    crate::interp::md5::init(&mut ctx);
    crate::interp::md5::update(&mut ctx, src.as_bytes());
    let digest: String = crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect();
    let dir = std::env::var_os("XDG_CACHE_HOME")
        .map(PathBuf::from)
        .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
        .unwrap_or_else(std::env::temp_dir)
        .join("hsc")
        .join("capi");
    std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    let path = dir.join(format!("fexport-{digest}.c"));
    if !path.is_file() {
        std::fs::write(&path, src).map_err(|e| format!("{}: {e}", path.display()))?;
    }
    Ok(Some((path, Vec::new())))
}

/// The name of the binding a program's payload carries for its C libraries (their paths).
pub const CBITS_BIND: &str = "hsc$cbits";

/// Loads the C libraries a program's payload names.
pub fn load_cbits(binds: &[TopBind]) {
    for b in binds.iter().filter(|b| b.name == CBITS_BIND) {
        if let crate::core::Core::Lit(crate::core::Lit::Str(paths)) = &b.body {
            for p in paths.lines() {
                if let Err(e) = crate::ccall::load(p) {
                    eprintln!("hsc: cannot load {p}: {e}");
                }
            }
        }
    }
}

/// Writes a native executable for a program: its code is generated as assembly, assembled, and
/// linked with the hsc runtime library next to this binary.
pub fn write_native(out: &str, binds: &[crate::core::TopBind]) -> Result<(), String> {
    write_native_with(out, binds, &[], &Default::default())
}

/// The overloaded globals whose type, after their predicates, is a function: an arrow, or a
/// synonym or newtype (transitively) of one (`SCParser m Token` is `ParsecT ..`, a newtype of
/// a function). A copy of one for known dictionaries is a constant whose value is a closure,
/// which the dictionary specialiser may make even when its body is not written as a lambda
/// (see `core::simplify::set_function_valued`); a copy of an overloaded data value would keep
/// the data alive for the whole run, as constants are never collected.
pub fn function_valued(env: &crate::tc::env::Env) -> crate::fx::FxHashSet<String> {
    function_valued_iter(env, env.values.iter().map(|(n, s)| (n.as_str(), s)))
}

fn grp_member_locals(b: &crate::core::TopBind) -> Option<&[(String, crate::core::Core)]> {
    if !b.name.ends_with("$grp") {
        return None;
    }
    let mut cur = &b.body;
    while let crate::core::Core::Lam(_, body) = cur {
        cur = body;
    }
    match cur {
        crate::core::Core::Let(locals, _) => Some(locals.as_slice()),
        _ => None,
    }
}

/// Scoped `function_valued`: inspects only the bindings present in `binds` (plus local member
/// names carried inside `$grp` mutually recursive group carriers, whose top-level wrappers may
/// have been pruned) instead of all loaded environment schemes.
pub fn function_valued_for(env: &crate::tc::env::Env, binds: &[crate::core::TopBind]) -> crate::fx::FxHashSet<String> {
    let entries = binds.iter().flat_map(|b| {
        let top = env.values.get(&b.name).map(|s| (b.name.as_str(), s));
        let members = grp_member_locals(b)
            .into_iter()
            .flatten()
            .filter_map(|(name, _)| env.values.get(name).map(|s| (name.as_str(), s)));
        top.into_iter().chain(members)
    });
    function_valued_iter(env, entries)
}

fn function_valued_iter<'a>(
    env: &crate::tc::env::Env,
    entries: impl Iterator<Item = (&'a str, &'a crate::tc::types::Scheme)>,
) -> crate::fx::FxHashSet<String> {
    use crate::tc::types::{subst_gen, Ty};
    // A synonym application, expanded (with any arguments beyond its parameters reapplied).
    fn expand(env: &crate::tc::env::Env, t: &Ty) -> Option<Ty> {
        let (head, args) = t.split_apps();
        let Ty::Con(c) = head else { return None };
        let syn = env.synonyms.get(c)?;
        let n = syn.nparams as usize;
        if args.len() < n {
            return None;
        }
        let args: Vec<Ty> = args.into_iter().cloned().collect();
        let mut e = subst_gen(&syn.rhs, &args[..n]);
        for a in &args[n..] {
            e = Ty::App(std::rc::Rc::new(e), std::rc::Rc::new(a.clone()));
        }
        Some(e)
    }
    // The type after every leading context, including those a synonym brings
    // (`type R a = Eq a => [a]`): the specialiser takes all of those dictionaries.
    fn strip(env: &crate::tc::env::Env, t: &Ty, depth: usize) -> Option<Ty> {
        if depth == 0 {
            return None;
        }
        match t {
            Ty::Forall(_, _, body) | Ty::ForallVis(_, body) | Ty::Qual(_, body) => strip(env, body, depth - 1),
            _ => match expand(env, t) {
                Some(e) => strip(env, &e, depth - 1),
                None => Some(t.clone()),
            },
        }
    }
    fn is_fun(env: &crate::tc::env::Env, t: &Ty, depth: usize) -> bool {
        if depth == 0 {
            return false;
        }
        match t {
            // A context inside: its dictionaries are not the specialiser's to take.
            Ty::Forall(_, ps, _) | Ty::Qual(ps, _) if !ps.is_empty() => false,
            Ty::Forall(_, _, body) | Ty::ForallVis(_, body) | Ty::Qual(_, body) => is_fun(env, body, depth - 1),
            _ => {
                if let Some(e) = expand(env, t) {
                    return is_fun(env, &e, depth - 1);
                }
                if t.as_fun().is_some() {
                    return true;
                }
                let (head, args) = t.split_apps();
                let Ty::Con(c) = head else { return false };
                let Some(info) = env.tycons.get(c) else { return false };
                let [con] = &info.cons[..] else { return false };
                let Some(dc) = env.datacons.get(con) else { return false };
                if !dc.newtype || args.len() != info.arity {
                    return false;
                }
                // The constructor's type is `field -> T ..`: its result, matched against this
                // application, gives each of its variables (a GADT-syntax newtype may order
                // them otherwise, `N :: a -> N b a`); any other result is not taken apart.
                let Some((field_ty, res_ty)) = dc.scheme.ty.as_fun() else {
                    return false;
                };
                let (rh, ra) = res_ty.split_apps();
                if !matches!(rh, Ty::Con(r) if r == c) || ra.len() != args.len() {
                    return false;
                }
                let mut sub: Vec<Option<Ty>> = vec![None; dc.scheme.nvars as usize];
                for (r, a) in ra.iter().zip(&args) {
                    let Ty::Gen(j) = r else { return false };
                    match sub.get_mut(*j as usize) {
                        Some(slot @ None) => *slot = Some((*a).clone()),
                        _ => return false,
                    }
                }
                let Some(sub) = sub.into_iter().collect::<Option<Vec<Ty>>>() else { return false };
                is_fun(env, &subst_gen(field_ty, &sub), depth - 1)
            }
        }
    }
    entries
        .filter(|(_, s)| !s.preds.is_empty() && strip(env, &s.ty, 16).is_some_and(|t| is_fun(env, &t, 16)))
        .map(|(n, _)| n.to_string())
        .collect()
}

/// The parameters of each global function its type says are numbers (for the native back end's
/// workers; see `native::stg::NumericParams`): the dictionaries of its predicates come first,
/// then the arguments of its arrows. A rank-N or otherwise qualified inner type says nothing.
pub fn numeric_params(env: &crate::tc::env::Env) -> crate::native::stg::NumericParams {
    numeric_params_iter(env, env.values.iter().map(|(n, s)| (n.as_str(), s)))
}

/// Scoped `numeric_params`: inspects only top-level bindings and constructors referenced in
/// `binds` instead of scanning all loaded environment schemes.
pub fn numeric_params_for(env: &crate::tc::env::Env, binds: &[crate::core::TopBind]) -> crate::native::stg::NumericParams {
    fn collect_cons<'a>(e: &'a crate::core::Core, out: &mut crate::fx::FxHashSet<&'a str>) {
        match e {
            crate::core::Core::Var(_) | crate::core::Core::Lit(_) | crate::core::Core::Fail(_) => {}
            crate::core::Core::App(f, a) => {
                collect_cons(f, out);
                collect_cons(a, out);
            }
            crate::core::Core::Lam(_, b) => collect_cons(b, out),
            crate::core::Core::Let(bs, body) => {
                for (_, rhs) in bs {
                    collect_cons(rhs, out);
                }
                collect_cons(body, out);
            }
            crate::core::Core::Case(s, _, alts) => {
                collect_cons(s, out);
                for alt in alts {
                    match alt {
                        crate::core::Alt::Con(c, _, rhs) => {
                            out.insert(c.as_str());
                            collect_cons(rhs, out);
                        }
                        crate::core::Alt::Lit(_, rhs) | crate::core::Alt::Default(rhs) => {
                            collect_cons(rhs, out);
                        }
                    }
                }
            }
            crate::core::Core::Con(c, args) => {
                out.insert(c.as_str());
                for a in args {
                    collect_cons(a, out);
                }
            }
            crate::core::Core::Prim(_, args) => {
                for a in args {
                    collect_cons(a, out);
                }
            }
        }
    }
    let mut needed: crate::fx::FxHashSet<&str> = crate::fx::FxHashSet::default();
    needed.reserve(binds.len() * 2);
    for b in binds {
        needed.insert(b.name.as_str());
        collect_cons(&b.body, &mut needed);
    }
    numeric_params_iter(
        env,
        needed.into_iter().filter_map(|n| env.values.get(n).map(|s| (n, s))),
    )
}

fn numeric_params_iter<'a>(
    env: &crate::tc::env::Env,
    entries: impl Iterator<Item = (&'a str, &'a crate::tc::types::Scheme)>,
) -> crate::native::stg::NumericParams {
    use crate::native::stg::{NUM_CHAR, NUM_DOUBLE, NUM_INT};
    use crate::tc::types::{subst_gen, Ty};
    fn expand_syn(env: &crate::tc::env::Env, t: &Ty) -> Option<Ty> {
        let (head, args) = t.split_apps();
        let Ty::Con(c) = head else { return None };
        let syn = env.synonyms.get(c)?;
        let n = syn.nparams as usize;
        if args.len() < n {
            return None;
        }
        let args: Vec<Ty> = args.into_iter().cloned().collect();
        let mut e = subst_gen(&syn.rhs, &args[..n]);
        for a in &args[n..] {
            e = Ty::App(std::rc::Rc::new(e), std::rc::Rc::new(a.clone()));
        }
        Some(e)
    }
    fn unwrap_newtype(env: &crate::tc::env::Env, t: &Ty) -> Option<Ty> {
        let (head, args) = t.split_apps();
        let Ty::Con(c) = head else { return None };
        let info = env.tycons.get(c)?;
        let [con] = &info.cons[..] else { return None };
        let dc = env.datacons.get(con)?;
        if !dc.newtype || !dc.scheme.preds.is_empty() || args.len() != info.arity {
            return None;
        }
        let (field_ty, res_ty) = dc.scheme.ty.as_fun()?;
        let (rh, ra) = res_ty.split_apps();
        if !matches!(rh, Ty::Con(r) if r == c) || ra.len() != args.len() {
            return None;
        }
        let mut sub: Vec<Option<Ty>> = vec![None; dc.scheme.nvars as usize];
        for (r, a) in ra.iter().zip(&args) {
            let Ty::Gen(j) = r else { return None };
            match sub.get_mut(*j as usize) {
                Some(slot @ None) => *slot = Some((*a).clone()),
                _ => return None,
            }
        }
        let sub = sub.into_iter().collect::<Option<Vec<Ty>>>()?;
        Some(subst_gen(field_ty, &sub))
    }
    fn kind(env: &crate::tc::env::Env, t: &Ty, depth: usize) -> u8 {
        if depth == 0 {
            return 0;
        }
        if let Some(e) = expand_syn(env, t) {
            return kind(env, &e, depth - 1);
        }
        if let Some(u) = unwrap_newtype(env, t) {
            return kind(env, &u, depth - 1);
        }
        match t {
            Ty::Con(c) => match c.as_str() {
                "GHC.Types.Int"
                | "GHC.Prim.Int#"
                | "GHC.Types.Word"
                | "GHC.Prim.Word#"
                | "GHC.Internal.Int.Int8"
                | "GHC.Internal.Int.Int16"
                | "GHC.Internal.Int.Int32"
                | "GHC.Internal.Int.Int64"
                | "GHC.Internal.Word.Word8"
                | "GHC.Internal.Word.Word16"
                | "GHC.Internal.Word.Word32"
                | "GHC.Internal.Word.Word64"
                | "GHC.Prim.Int8#"
                | "GHC.Prim.Int16#"
                | "GHC.Prim.Int32#"
                | "GHC.Prim.Int64#"
                | "GHC.Prim.Word8#"
                | "GHC.Prim.Word16#"
                | "GHC.Prim.Word32#"
                | "GHC.Prim.Word64#" => NUM_INT,
                "GHC.Types.Char" | "GHC.Prim.Char#" => NUM_CHAR,
                "GHC.Types.Double"
                | "GHC.Prim.Double#"
                | "GHC.Types.Float"
                | "GHC.Prim.Float#" => NUM_DOUBLE,
                _ => 0,
            },
            _ => 0,
        }
    }
    fn is_mono_ty(t: &Ty) -> bool {
        match t {
            Ty::Con(_) => true,
            Ty::App(f, a) => is_mono_ty(f) && is_mono_ty(a),
            _ => false,
        }
    }
    let mut out = crate::native::stg::NumericParams::default();
    let mut tycon_entries: Vec<(&String, &crate::tc::env::TyConInfo)> = env.tycons.iter().collect();
    tycon_entries.sort_unstable_by(|a, b| a.0.cmp(b.0));
    for (_, info) in tycon_entries {
        let total = info.cons.len() as u32;
        if total >= 2 {
            out.con_groups.push(info.cons.clone());
        }
        for (i, cname) in info.cons.iter().enumerate() {
            let tag = ((i + 1).min(7)) as u8;
            out.con_tags.insert(cname.clone(), (tag, total));
        }
    }
    for (name, scheme) in entries {
        if scheme.nvars == 0 && scheme.preds.is_empty() && is_mono_ty(&scheme.ty) {
            out.monomorphic_ret.insert(name.to_string());
        }
        let mut params = vec![0u8; scheme.preds.len()];
        let mut cur = scheme.ty.clone();
        for _ in 0..128 {
            // Expand outer type synonyms so `type F = Int -> Int` exposes its arrow spine.
            for _ in 0..16 {
                match expand_syn(env, &cur) {
                    Some(e) => cur = e,
                    None => break,
                }
            }
            let next = cur.as_fun().map(|(a, r)| {
                params.push(kind(env, a, 16));
                r.clone()
            });
            match next {
                Some(r) => cur = r,
                None => break,
            }
        }
        let ret_k = kind(env, &cur, 16);
        if ret_k != 0 && params.len() > scheme.preds.len() {
            out.results.insert(name.to_string(), (params.len(), ret_k));
        }
        if params.iter().any(|k| *k != 0) {
            out.params.insert(name.to_string(), params);
        }
    }
    out
}

/// As `write_native`, with the C sources of the program's packages compiled and linked in.
pub fn write_native_with(
    out: &str,
    binds: &[crate::core::TopBind],
    c_sources: &[(PathBuf, Vec<String>)],
    numeric: &crate::native::stg::NumericParams,
) -> Result<(), String> {
    write_native_with_rts(out, binds, c_sources, numeric, false, None)
}

/// As `write_native_with`, with `-threaded` and `-with-rtsopts=...` baked into the executable.
pub fn write_native_with_rts(
    out: &str,
    binds: &[crate::core::TopBind],
    c_sources: &[(PathBuf, Vec<String>)],
    numeric: &crate::native::stg::NumericParams,
    threaded: bool,
    with_rtsopts: Option<&str>,
) -> Result<(), String> {
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let runtime = exe.parent().map(|d| d.join("libhsc.a")).unwrap_or_default();
    if !runtime.is_file() {
        return Err(format!(
            "runtime library not found: {} (it is put beside hsc by `cargo build -p hsc`)",
            runtime.display()
        ));
    }
    // The build directory sits beside the output, not in the temporary directory, which may be a small tmpfs.
    static BUILD_SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let seq = BUILD_SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let out_dir = std::path::Path::new(out).parent().filter(|p| !p.as_os_str().is_empty()).unwrap_or(std::path::Path::new("."));
    let dir = out_dir.join(format!(".hsc-build-{}-{seq}", std::process::id()));
    std::fs::create_dir_all(&dir).map_err(|e| e.to_string())?;
    // HSC_DEBUG keeps the symbols and the generated assembly (its directory is printed).
    let debug = std::env::var_os("HSC_DEBUG").is_some();
    // With the real base, main runs under its top handler, and stdout is flushed when the program
    // exits, as GHC's `hs_exit` does: `hsc$main` is `runMainIO Main.main >> flushStdHandles`.
    let mut binds = binds.to_vec();
    let has = |n: &str| binds.iter().any(|b| b.name == n);
    let action = if has(crate::core::MAIN_ENTRY) { crate::core::MAIN_ENTRY } else { "Main.main" };
    if !has("hsc$main") && has("GHC.Internal.TopHandler.runMainIO") && has(action) && has("GHC.Internal.TopHandler.flushStdHandles") && has("GHC.Internal.Base.thenIO") {
        use crate::core::Core::{App, Var};
        let run_main = App(Box::new(Var("GHC.Internal.TopHandler.runMainIO".into())), Box::new(Var(action.into())));
        let body = App(
            Box::new(App(Box::new(Var("GHC.Internal.Base.thenIO".into())), Box::new(run_main))),
            Box::new(Var("GHC.Internal.TopHandler.flushStdHandles".into())),
        );
        binds.push(crate::core::TopBind { name: "hsc$main".into(), body });
    }
    // Only what the program reaches is compiled: its entry, and the bindings the runtime uses.
    let entry = if binds.iter().any(|b| b.name == "hsc$main") { "hsc$main" } else { action };
    let mut roots: Vec<&str> = vec![entry];
    roots.extend_from_slice(crate::native::RTS_GLOBALS);
    let exports: Vec<String> = binds.iter().filter(|b| crate::core::foreign_export(&b.name).is_some()).map(|b| b.name.clone()).collect();
    roots.extend(exports.iter().map(String::as_str));
    let t = std::time::Instant::now();
    let t_stg = std::time::Instant::now();
    let prog_log = std::env::var_os("HSC_PROGRESS").is_some();
    let mut t_pre = std::time::Instant::now();
    let log_pre = |label: &str, t0: &mut std::time::Instant| {
        if prog_log {
            eprintln!("  pre {label}: {:.3}s", t0.elapsed().as_secs_f64());
            *t0 = std::time::Instant::now();
        }
    };
    // Before `reachable` drops the constructor wrappers that were inlined everywhere.
    let strict_cons = crate::core::simplify::extract_strict_cons(&binds);
    log_pre("strict_cons", &mut t_pre);
    let mut binds = crate::native::reachable(binds, &roots);
    log_pre("reachable", &mut t_pre);
    let mut numeric = numeric.clone();
    crate::native::lift::lambda_lift(&mut binds, &mut numeric);
    log_pre("lambda_lift", &mut t_pre);
    if crate::core::opt_level() > 0 {
        crate::core::simplify::evaluate_strict_callback_args(&mut binds);
        log_pre("strict_cb_args", &mut t_pre);
    }
    crate::native::stg::collapse_case_chains(&mut binds);
    log_pre("collapse_case_chains", &mut t_pre);
    numeric.strict_cons = strict_cons;
    let has_dup_names = {
        let mut seen = crate::fx::FxHashSet::default();
        binds.iter().any(|b| !seen.insert(b.name.as_str()))
    };
    let use_fast_core_cache = std::env::var_os("HSC_ALLOC_SITES").is_none()
        && std::env::var_os("HSC_NO_PER_UNIT").is_none()
        && std::env::var_os("HSC_NO_STG_FAST_CACHE").is_none()
        && !has_dup_names
        && crate::native::objcache::native_cache_dir().is_some();

    let run = |args: &[&str]| -> Result<(), String> {
        let st = std::process::Command::new("gcc").args(args).status().map_err(|e| format!("gcc: {e}"))?;
        if st.success() { Ok(()) } else { Err(format!("gcc {} failed", args.join(" "))) }
    };
    let prog_objs: Result<Vec<PathBuf>, String> = if use_fast_core_cache {
        let env = crate::native::stg::Lowering::prepare_env(&binds, &numeric);
        timing::add("stg lower", t_stg);
        let built = crate::native::objcache::build_objects_from_core(&binds, &env, &dir, debug);
        let had_misses = built.as_ref().is_ok_and(|(_, _, misses)| *misses > 0);
        let res = built.map(|(objs, _, _)| objs);
        drop(env);
        let n_binds = binds.len();
        drop(binds);
        #[cfg(target_os = "linux")]
        if had_misses || n_binds > 30_000 {
            extern "C" {
                fn malloc_trim(pad: usize) -> i32;
            }
            // SAFETY: malloc_trim only returns free heap memory to the system.
            unsafe { malloc_trim(0) };
        }
        timing::add("codegen", t);
        res
    } else {
        let prog = crate::native::stg::Lowering::program(&binds, &numeric);
        timing::add("stg lower", t_stg);
        let monolithic = std::env::var_os("HSC_ALLOC_SITES").is_some()
            || std::env::var_os("HSC_NO_PER_UNIT").is_some()
            || prog.index.len() != prog.globals.len()
            || (!debug
                && crate::native::objcache::native_cache_dir().is_none()
                && crate::pool::max_threads() <= 1
                && prog.globals.len() <= 20_000);
        if monolithic {
            let asm = dir.join("program.s");
            let obj = dir.join("program.o");
            let mut text = crate::native::codegen::Gen::program(&prog);
            text.push_str(&crate::native::program_main());
            std::fs::write(&asm, &text).map_err(|e| e.to_string())?;
            // The assembler of a large program needs much memory (1.4 GB for cabal-install's 760 MB of
            // assembly): the text and the lowered program are freed first, or the machine runs short (the
            // assembly then took an hour instead of 40 s).
            drop(text);
            drop(prog);
            drop(binds);
            // The allocator keeps freed memory for reuse; given back, the assembler has it (with the swap
            // full, the kernel otherwise evicts the assembler's own pages, which it reads back endlessly).
            #[cfg(target_os = "linux")]
            {
                extern "C" {
                    fn malloc_trim(pad: usize) -> i32;
                }
                // SAFETY: malloc_trim only returns free heap memory to the system.
                unsafe { malloc_trim(0) };
            }
            timing::add("codegen", t);
            let t_asm = std::time::Instant::now();
            let asm_str = asm.display().to_string();
            let obj_str = obj.display().to_string();
            let res = match std::process::Command::new("as").args(["-o", &obj_str, &asm_str]).status() {
                Ok(st) if st.success() => Ok(vec![obj]),
                Ok(_) => Err(format!("as -o {obj_str} {asm_str} failed")),
                Err(_) => run(&["-c", &asm_str, "-o", &obj_str]).map(|()| vec![obj]),
            };
            timing::add("assemble", t_asm);
            res
        } else {
            let res = crate::native::objcache::build_objects(&prog, &dir, debug).map(|(objs, _, _)| objs);
            drop(prog);
            drop(binds);
            #[cfg(target_os = "linux")]
            {
                extern "C" {
                    fn malloc_trim(pad: usize) -> i32;
                }
                // SAFETY: malloc_trim only returns free heap memory to the system.
                unsafe { malloc_trim(0) };
            }
            timing::add("codegen", t);
            res
        }
    };
    let result = prog_objs.and_then(|objs| {
        let t_link = std::time::Instant::now();
        let r = (|| {
            let t_c = std::time::Instant::now();
            let c_objs = compile_c_sources(c_sources, &dir)?;
            timing::add("link: C sources", t_c);
            let rts_cfg_obj: Option<String> = if threaded || with_rtsopts.is_some() {
                let cfg_asm = dir.join("rts_cfg.s");
                let cfg_obj = dir.join("rts_cfg.o");
                let mut asm = String::from(
                    ".section .rodata.hsc_rts_threaded,\"a\",@progbits\n\
                     .globl hsc_rts_threaded\n\
                     hsc_rts_threaded:\n",
                );
                asm.push_str(if threaded { "  .byte 1\n" } else { "  .byte 0\n" });
                asm.push_str(
                    ".section .rodata.hsc_rts_default_opts,\"a\",@progbits\n\
                     .globl hsc_rts_default_opts\n\
                     hsc_rts_default_opts:\n",
                );
                for b in with_rtsopts.unwrap_or("").as_bytes() {
                    if *b != 0 {
                        asm.push_str(&format!("  .byte {b}\n"));
                    }
                }
                asm.push_str("  .byte 0\n");
                asm.push_str(".section .note.GNU-stack,\"\",@progbits\n");
                std::fs::write(&cfg_asm, &asm).map_err(|e| e.to_string())?;
                let cfg_asm_str = cfg_asm.display().to_string();
                let cfg_obj_str = cfg_obj.display().to_string();
                match std::process::Command::new("as").args(["-o", &cfg_obj_str, &cfg_asm_str]).status() {
                    Ok(st) if st.success() => {}
                    Ok(_) => return Err(format!("as -o {cfg_obj_str} {cfg_asm_str} failed")),
                    Err(_) => run(&["-c", &cfg_asm_str, "-o", &cfg_obj_str])?,
                }
                Some(cfg_obj_str)
            } else {
                None
            };
            let c_objs: Vec<String> = c_objs.iter().map(|p| p.display().to_string()).collect();
            let obj_strs: Vec<String> = objs.iter().map(|p| p.display().to_string()).collect();
            let runtime_link = cached_rts_archive(&runtime, debug).unwrap_or_else(|| runtime.clone());
            let r = runtime_link.display().to_string();
            let runtime_basename = runtime_link
                .file_name()
                .and_then(|n| n.to_str())
                .unwrap_or("libhsc.a")
                .to_string();
            let exclude_rts_flag = format!("-Wl,--exclude-libs,{runtime_basename}");
            let mut rsp_arg: Option<String> = None;
            let mut args: Vec<&str> = Vec::new();
            if obj_strs.len() > 64 {
                let rsp_path = dir.join("objs.rsp");
                let mut body = String::new();
                for s in &obj_strs {
                    body.push('"');
                    for ch in s.chars() {
                        if ch == '\\' || ch == '"' {
                            body.push('\\');
                        }
                        body.push(ch);
                    }
                    body.push_str("\"\n");
                }
                std::fs::write(&rsp_path, body).map_err(|e| e.to_string())?;
                rsp_arg = Some(format!("@{}", rsp_path.display()));
            }
            if let Some(ref flag) = rsp_arg {
                args.push(flag.as_str());
            } else {
                for s in &obj_strs {
                    args.push(s.as_str());
                }
            }
            if let Some(ref cfg_obj) = rts_cfg_obj {
                args.push(cfg_obj.as_str());
            }
            let mut deferred_libs: Vec<&str> = Vec::new();
            let mut in_no_as_needed = false;
            for item in &c_objs {
                if matches!(item.as_str(), "-lstdc++" | "-lc++") {
                    deferred_libs.push(item.as_str());
                } else {
                    if item.starts_with("-l") && !in_no_as_needed {
                        args.push("-Wl,--no-as-needed");
                        in_no_as_needed = true;
                    } else if !item.starts_with("-l") && in_no_as_needed {
                        args.push("-Wl,--as-needed");
                        in_no_as_needed = false;
                    }
                    args.push(item.as_str());
                }
            }
            if in_no_as_needed {
                args.push("-Wl,--as-needed");
            }
            // The program's C symbols are found by name at run time (`crate::ccall`).
            // Export only symbols from compiled C objects via `--dynamic-list` (falling back to
            // `-rdynamic` if archives are linked or `nm` is unavailable) so `--gc-sections` strips
            // unused compiler/RTS code and `.dynsym` stays minimal.
            let mut c_obj_files: Vec<&str> = Vec::new();
            let mut has_static_archive = false;
            for item in &c_objs {
                if item.ends_with(".a") {
                    has_static_archive = true;
                } else if !item.starts_with('-') && !item.ends_with(".so") && !item.contains(".so.") {
                    c_obj_files.push(item.as_str());
                }
            }
            let mut dyn_list_flag: Option<String> = None;
            let mut use_rdynamic = has_static_archive;
            if !has_static_archive && !c_obj_files.is_empty() {
                match std::process::Command::new("nm")
                    .args(["-g", "--defined-only", "-j"])
                    .args(&c_obj_files)
                    .output()
                {
                    Ok(out_nm) if out_nm.status.success() => {
                        let stdout = String::from_utf8_lossy(&out_nm.stdout);
                        let mut syms: Vec<&str> = stdout
                            .lines()
                            .map(str::trim)
                            .filter(|l| !l.is_empty() && !l.ends_with(':'))
                            .collect();
                        syms.sort_unstable();
                        syms.dedup();
                        if !syms.is_empty() {
                            let list_path = dir.join("exports.list");
                            let mut body = String::from("{\n");
                            for s in syms {
                                body.push_str("  ");
                                body.push_str(s);
                                body.push_str(";\n");
                            }
                            body.push_str("};\n");
                            if std::fs::write(&list_path, body).is_ok() {
                                dyn_list_flag = Some(format!("-Wl,--dynamic-list={}", list_path.display()));
                            } else {
                                use_rdynamic = true;
                            }
                        }
                    }
                    _ => {
                        use_rdynamic = true;
                    }
                }
            }
            args.push(r.as_str());
            #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
            args.push("-no-pie");
            if use_rdynamic {
                args.extend_from_slice(&["-rdynamic", exclude_rts_flag.as_str()]);
            } else if let Some(ref flag) = dyn_list_flag {
                args.push(flag.as_str());
            }
            // Foreign exports' C stubs (maybe in a C library loaded at run time) call into the runtime.
            args.extend_from_slice(&["-Wl,-u,hsc_fexport_call", "-Wl,--export-dynamic-symbol=hsc_fexport_call"]);
            args.extend_from_slice(&[
                "-Wl,--gc-sections",
                "-Wl,--as-needed",
                // Every object of a package archive is linked (C functions are found by name),
                // so two packages carrying the same C file (a package and its fork: hourglass
                // and time-hourglass) define its symbols twice; the first is taken, as GHC's
                // lazy linking of the archives takes one.
                "-Wl,--allow-multiple-definition",
                "-o",
                out,
            ]);
            if !debug {
                args.push("-s");
            }
            args.extend_from_slice(&["-lpthread", "-ldl", "-lm", "-lgcc_s"]);
            args.extend(deferred_libs);
            if let Some(ld_flag) = fast_ld_flag() {
                let mut fast_args = Vec::with_capacity(args.len() + 1);
                fast_args.push(ld_flag);
                fast_args.extend_from_slice(&args);
                run(&fast_args).or_else(|_| run(&args))
            } else {
                run(&args)
            }
        })();
        timing::add("link", t_link);
        r
    });
    if debug {
        eprintln!("hsc: assembly kept in {}", dir.display());
    } else {
        let _ = std::fs::remove_dir_all(&dir);
    }
    result
}

/// Pre-links the runtime entry points out of `libhsc.a` with GNU `ld -r --gc-sections -S`
/// and wraps the resulting stripped object in a single-member cached archive (`librts-<key>.a`).
/// This drops the compiler frontend/optimizer/codegen (~150 MB of sections + DWARF) once per
/// compiler build so every subsequent native link reads ~12 MB instead of ~161 MB.
/// Returns `None` (falling back safely to `libhsc.a`) if `debug` or `HSC_NO_RTS_CACHE` is set
/// or if `ld`/`ar` fail.
#[cfg(target_os = "linux")]
fn cached_rts_archive(runtime: &Path, debug: bool) -> Option<PathBuf> {
    if debug || std::env::var_os("HSC_NO_RTS_CACHE").is_some() {
        return None;
    }
    const RTS_EXPORT_SYMS: &[&str] = &[
        "hsc_fexport_call",
        "hsc_preempt",
        "hsc_smp_active",
        "hsc_bh_waiters",
        "hsc_blackhole_wake",
        "hsc_rts_threaded",
        "hsc_rts_default_opts",
        "hsc_blackhole",
        "hsc_mask_restore",
        "hsc_take_mvar",
        "hsc_put_mvar",
        "hsc_native_main",
        "hsc_remember",
        "hsc_gc",
        "hsc_yield",
        "hsc_prim",
        "hsc_apply_slow",
        "hsc_unwind",
        "hsc_fail",
        "hsc_lit_matches",
        "hsc_nontermination",
        "hsc_mk_literal",
        "hsc_con_switch_init",
        "hsc_caf_poisoned",
        "hsc_coro_swap",
        "hsc_coro_start",
        "hsc_clean_ret",
        "hsc_call_on_stack",
    ];
    let md = std::fs::metadata(runtime).ok()?;
    let mtime = md.modified().ok()?.duration_since(std::time::UNIX_EPOCH).ok()?.as_nanos();
    let key = md5_hex(format!("rts-v3:{}:{}:{}", runtime.display(), md.len(), mtime).as_bytes());
    let cache_dir = crate::cache::sub_dir("rts")?;
    let archive_path = cache_dir.join(format!("librts-{key}.a"));
    if archive_path.is_file() {
        return Some(archive_path);
    }
    static TMP_SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let seq = TMP_SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let tmp_dir = cache_dir.join(format!(".tmp-rts-{}-{seq}", std::process::id()));
    std::fs::create_dir_all(&tmp_dir).ok()?;
    let rts_o = tmp_dir.join("rts.o");
    let rts_a = tmp_dir.join(format!("librts-{key}.a"));
    let mut ld_cmd = std::process::Command::new("ld");
    ld_cmd
        .args(["-r", "--gc-sections", "-S"])
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null());
    for sym in RTS_EXPORT_SYMS {
        ld_cmd.arg("-u").arg(sym);
    }
    ld_cmd.arg(runtime).arg("-o").arg(&rts_o);
    let built = ld_cmd
        .status()
        .ok()
        .is_some_and(|st| st.success())
        && std::process::Command::new("ar")
            .args(["crs"])
            .arg(&rts_a)
            .arg(&rts_o)
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .ok()
            .is_some_and(|st| st.success());
    let res = if built {
        let _ = std::fs::rename(&rts_a, &archive_path);
        archive_path.is_file().then_some(archive_path)
    } else {
        None
    };
    let _ = std::fs::remove_dir_all(&tmp_dir);
    res
}

#[cfg(not(target_os = "linux"))]
fn cached_rts_archive(_runtime: &Path, _debug: bool) -> Option<PathBuf> {
    None
}

/// Probes once for a fast GNU-compatible linker (`mold`, `lld`, or `gold`) on Linux so native
/// links with `--gc-sections` over `libhsc.a` avoid single-threaded `ld.bfd`. Disabled when
/// `HSC_NO_FAST_LD` is set.
#[cfg(target_os = "linux")]
fn fast_ld_flag() -> Option<&'static str> {
    if std::env::var_os("HSC_NO_FAST_LD").is_some() {
        return None;
    }
    static DETECTED: std::sync::OnceLock<Option<&'static str>> = std::sync::OnceLock::new();
    *DETECTED.get_or_init(|| {
        const REQUIRED_FLAGS: &[&str] = &[
            "--export-dynamic-symbol",
            "--dynamic-list",
            "--gc-sections",
            "--as-needed",
            "--allow-multiple-definition",
            "--exclude-libs",
        ];
        for (bin, flag) in [
            ("ld.mold", "-fuse-ld=mold"),
            ("ld.lld", "-fuse-ld=lld"),
            ("ld.gold", "-fuse-ld=gold"),
        ] {
            let Ok(out) = std::process::Command::new(bin).arg("--help").output() else {
                continue;
            };
            if !out.status.success() {
                continue;
            }
            let help = String::from_utf8_lossy(&out.stdout);
            if REQUIRED_FLAGS.iter().all(|req| help.contains(req)) {
                return Some(flag);
            }
        }
        None
    })
}

#[cfg(not(target_os = "linux"))]
fn fast_ld_flag() -> Option<&'static str> {
    None
}

