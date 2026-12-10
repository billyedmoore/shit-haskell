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
    /// The C include and macro flags of every package module loaded (for the capi wrappers).
    pub c_flags: Vec<String>,
    /// The key of each module loaded (see `cache_key`).
    keys: HashMap<String, String>,
    /// Imports observed when a boot interface was checked. SOURCE edges are also
    /// revalidated against their current boot/full context when the key is used.
    boot_deps: HashMap<String, Vec<String>>,
    /// Modules a package-qualified import names that the plain name would not find (such as a
    /// module importing its namesake from another package): the internal name each is loaded
    /// under, with its real name and the package directory it is in.
    renamed: BTreeMap<String, (String, PathBuf)>,
    /// Per-package direct dependency import directories (`pkg_dir -> dep_dirs`).
    pkg_deps: HashMap<PathBuf, Vec<PathBuf>>,
    /// Serialised Template Haskell splice outputs recorded while compiling home modules, so
    /// `write_interface` can store them in `.hi` and downstream builds can replay them without
    /// re-running compile-time IO.
    pub recorded_splices: HashMap<String, Vec<(char, String)>>,
    /// The module that added each top-level binding (its compilation or cache entry); the
    /// built-in constructors' wrappers have none.
    pub(crate) bind_module: HashMap<String, String>,
    /// The modules each loaded module imports (`{boot}M` for a SOURCE import).
    pub(crate) module_deps: HashMap<String, Vec<String>>,
    /// Separate optimisation for native code: record the package units to compile apart.
    pub(crate) want_native_units: bool,
    /// The package units compiled apart, in dependency order (see `NativeUnit`); empty when the
    /// program is compiled whole.
    pub(crate) native_units: Vec<NativeUnit>,
}

/// A package unit (strongly connected modules) whose native code is compiled apart: its objects
/// and the signatures of its globals are saved in the native cache under its key, the next
/// programs link them.
pub(crate) struct NativeUnit {
    pub(crate) key: String,
    /// Its globals, as optimised.
    pub(crate) names: Vec<String>,
    /// Its optimised Core, while its native code is not saved yet.
    pub(crate) core: Option<Vec<TopBind>>,
    /// The units below it (indices in the list).
    pub(crate) below: Vec<usize>,
}

/// Where a module was found: its source, the flags it is compiled with, and whether it is one of
/// the program's own modules (found in a `-i` directory).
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

/// The flag recording a package's direct dependency import directory: `-hsc-pkgdep=PKG_DIR=DEP_DIR`.
pub const PKGDEP_FLAG: &str = "-hsc-pkgdep=";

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
    let pre = |p: &Path| -> Result<String, String> {
        let src = read_source(p).map_err(|e| format!("{}: {e}", p.display()))?;
        preprocess_if_needed(src, p, flags)
    };
    let text = pre(source)?;
    let boot_path = source.with_extension("hs-boot");
    let boot = if boot_path.is_file() { Some(pre(&boot_path)?) } else { None };
    // `name`: the source as the compiler was given it (relative to the build), which Template
    // Haskell's `location` and call stacks show, as GHC's do.
    let mut out = format!("{IFACE_MAGIC}\nmodule: {module}\nsource: {}\nname: {}\n", source.display(), name.display());
    for f in flags {
        let cpp = f == "-cpp" || f == "-XCPP" || f.starts_with("-I") || f.starts_with("-D") || f.starts_with("-U")
            || f.starts_with("-include=") || f.starts_with("-optP") || f.starts_with("-hsc-pkgver=")
            || f.starts_with("-hsc-archive=") || f.starts_with("-hsc-lib=")
            || f.starts_with("-hsc-libdir=") || f.starts_with("-hsc-ldopt=")
            || f == "-F" || f.starts_with("-pgmF=") || f.starts_with("-optF=")
            || f.starts_with(REEXPORT_FLAG)
            || f.starts_with(PKGDEP_FLAG) || f.starts_with(SPLICES_FLAG);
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
    if text.contains("capi") {
        for f in flags {
            let Some(dir) = f.strip_prefix("-I") else { continue };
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
        for f in &flags {
            if let Some(rest) = f.strip_prefix(PKGDEP_FLAG) {
                if let Some((pdir, ddir)) = rest.split_once('=') {
                    pkg_deps.entry(PathBuf::from(pdir)).or_default().push(PathBuf::from(ddir));
                }
            }
        }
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
            renamed: BTreeMap::new(),
            pkg_deps,
            keys: HashMap::new(),
            boot_deps: HashMap::new(),
            recorded_splices: HashMap::new(),
            bind_module: HashMap::new(),
            module_deps: HashMap::new(),
            want_native_units: false,
            native_units: Vec::new(),
        }
    }

    /// Finds a module: among the program's own first, then in the packages (by interface file or
    /// by source).
    pub fn find_module(&self, module: &str) -> Option<Found> {
        if let Some((real, dir)) = self.renamed.get(module) {
            if self.search.contains(dir) {
                return self.find_home_in(dir, &real.replace('.', "/"));
            }
            return Self::find_in_package_dir(dir, &real.replace('.', "/"));
        }
        let stem = module.replace('.', "/");
        // A module of ghc-internal (the package the compiler wires in) is always its own: a
        // program's module of the same name is loaded under an internal name (see
        // `resolve_home_wired_imports`).
        if let Some(found) = self.wired_dir().and_then(|d| Self::find_in_package_dir(d, &stem)) {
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
        self.pkg_dirs.iter().find_map(|d| Self::find_in_package_dir(d, &stem))
    }

    /// The import directory of ghc-internal, if it is among the packages.
    fn wired_dir(&self) -> Option<&PathBuf> {
        self.pkg_dirs.iter().find(|d| Self::dir_of_package(d, "ghc-internal"))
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

    /// The internal name a program's module named like one of ghc-internal's is loaded under
    /// (registering it), or None when the name is not such a module.
    pub fn home_wired_key(&mut self, module: &str) -> Option<String> {
        let stem = module.replace('.', "/");
        let wired = self.wired_dir().and_then(|d| Self::find_in_package_dir(d, &stem))?;
        let dir = self.search.iter().find(|d| self.find_home_in(d, &stem).is_some_and(|f| f.path != wired.path))?.clone();
        let key = format!("{module}_home");
        self.renamed.insert(key.clone(), (module.to_string(), dir));
        Some(key)
    }

    /// The real name of a module loaded under an internal one.
    pub fn real_name<'a>(&'a self, module: &'a str) -> &'a str {
        self.renamed.get(module).map(|(r, _)| r.as_str()).unwrap_or(module)
    }

    /// A module (by its path stem) in one package import directory.
    fn find_in_package_dir(d: &Path, stem: &str) -> Option<Found> {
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

    /// Whether a package import directory belongs to package `pkg` (a store directory is named
    /// `<pkg>-<version>-<hash>`, a vendored package's `libs/<pkg>`).
    fn dir_of_package(d: &Path, pkg: &str) -> bool {
        d.components().any(|c| {
            let c = c.as_os_str().to_string_lossy();
            c == pkg || c.strip_prefix(pkg).and_then(|r| r.strip_prefix('-')).is_some_and(|r| r.starts_with(|ch: char| ch.is_ascii_digit()))
        })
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
            let target = Self::find_in_package_dir(dir, &stem);
            let plain = self.find_module(real);
            let key = if real != &m.name
                && target.as_ref().zip(plain.as_ref()).is_some_and(|(t, p)| t.path == p.path)
            {
                real.clone()
            } else {
                let dtag: String = dir.to_string_lossy().chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
                let key = format!("{}_pkg_{}", real, md5_hex(dtag.as_bytes()).get(..8).unwrap_or("x"));
                self.renamed.insert(key.clone(), (real.clone(), dir.clone()));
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
                .filter(|d| Self::dir_of_package(d, &pkg))
                .find_map(|d| Self::find_in_package_dir(d, &stem).map(|f| (d.clone(), f)))
            {
                let plain = self.find_module(&imp.module).map(|f| f.path);
                if plain.as_ref() == Some(&found.path) && imp.module != m.name {
                    continue;
                }
                let key = format!("{}_pkg_{}", imp.module, pkg.replace('-', "_"));
                self.renamed.insert(key.clone(), (imp.module.clone(), dir));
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
            let target = Self::find_in_package_dir(dir, &rstem);
            let plain = self.find_module(real);
            let key = if real != &m.name
                && target.as_ref().zip(plain.as_ref()).is_some_and(|(t, p)| t.path == p.path)
            {
                real.clone()
            } else {
                let dtag: String = dir.to_string_lossy().chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
                let key = format!("{}_pkg_{}", real, md5_hex(dtag.as_bytes()).get(..8).unwrap_or("x"));
                self.renamed.insert(key.clone(), (real.clone(), dir.clone()));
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
            let (from_dir, own) = match Self::find_in_package_dir(&dir, &stem) {
                Some(own) => (dir.clone(), own),
                None => match self.pkg_deps.get(&dir).and_then(|deps| {
                    deps.iter().find_map(|d| Self::find_in_package_dir(d, &stem).map(|f| (d.clone(), f)))
                }) {
                    Some(hit) => hit,
                    None if found.as_ref().is_some_and(|f| f.home) => {
                        match self.pkg_dirs.iter().find_map(|d| Self::find_in_package_dir(d, &stem).map(|f| (d.clone(), f))) {
                            Some(hit) => hit,
                            None => continue,
                        }
                    }
                    None => continue,
                },
            };
            if found.map(|f| f.path) == Some(own.path) {
                continue;
            }
            let dtag: String = from_dir.to_string_lossy().chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
            let key = format!("{}_pkg_{}", imp.module, md5_hex(dtag.as_bytes()).get(..8).unwrap_or("x"));
            self.renamed.insert(key.clone(), (imp.module.clone(), from_dir.clone()));
            if imp.alias.is_none() {
                imp.alias = Some(imp.module.clone());
            }
            imp.module = key;
        }
    }

    fn find_boot(&self, module: &str, source: Option<&Path>) -> Option<PathBuf> {
        let rel = format!("{}.hs-boot", module.replace('.', "/"));
        // A package module's boot file is beside its source.
        if let Some(source) = source {
            let p = source.with_extension("hs-boot");
            if p.is_file() {
                return Some(p);
            }
        }
        self.search.iter().chain(self.pkg_dirs.iter()).map(|d| d.join(&rel)).find(|p| p.is_file())
    }

    /// Loads the `.hs-boot` file of a module imported through `{-# SOURCE #-}`: its signatures
    /// stand for the module until the module itself is loaded (see `load_booted`).
    fn load_boot(&mut self, module: &str) -> Result<(), String> {
        // Resolving a package interface reads and hashes its embedded source. Reuse
        // that result for its boot path and flags instead of resolving it again.
        let found = self.find_module(module);
        let path = self.find_boot(module, found.as_ref().map(|f| f.path.as_path()))
            .ok_or_else(|| format!("Could not find module ‘{module}’ (no .hs-boot file for a SOURCE import)"))?;
        if self.loaded.contains(module) {
            return Ok(());
        }
        if self.booted.contains(module) {
            return Ok(());
        }
        let flags = found.map(|f| f.flags).unwrap_or_default();
        let src = read_source(&path).map_err(|e| format!("{}: {e}", path.display()))?;
        let src = preprocess_if_needed(src, &path, &flags)?;
        let (mut parsed, mut exts) =
            crate::syntax::parse_module_source(&src, &flags).map_err(|e| e.render(&path, &src))?;
        check_boot_declarations(&mut parsed)
            .map_err(|(loc, msg)| crate::diagnostic::error(&path, Some(&src), loc, msg))?;
        let path_text = path.to_string_lossy();
        if ["/libs/ghc-internal/", "/libs/ghc-prim/", "/libs/ghc-bignum/", "/libs/base/"].iter().any(|p| path_text.contains(p)) {
            exts.apply("NoImplicitPrelude")?;
        }
        let source = Self::source_imports(&src);
        let mut dep_names = Vec::new();
        let mut deps: Vec<_> = parsed.imports.iter().map(|i| i.module.clone()).collect();
        if exts.is_on("ImplicitPrelude") && module != "Prelude" && !deps.iter().any(|d| d == "Prelude") {
            deps.insert(0, "Prelude".into());
        }
        for dep in deps {
            self.load_dependency(&parsed, &dep, source.contains(&dep), &path, &src)?;
            let name = if source.contains(&dep) { format!("{{boot}}{dep}") } else { dep };
            dep_names.push(name);
        }
        let dep_keys: Option<Vec<_>> = dep_names.iter().map(|name| self.dependency_key(name).map(|key| (name.clone(), key))).collect();
        self.checker.boot = true;
        let result = self.compile_module(parsed, exts, &path, Some(&src), None);
        self.checker.boot = false;
        result?;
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
                self.load(&m)?;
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
        if self.loaded.contains(module) {
            return Ok(());
        }
        if self.loading.iter().any(|m| m == module) {
            return Err(format!("Module imports form a cycle: {}", self.loading.join(" -> ")));
        }
        let found = self.find_module(module).ok_or_else(|| format!("Could not find module ‘{module}’"))?;
        let (path, flags, home, pkg_dir) = (found.path, found.flags, found.home, found.pkg_dir);
        // A package module brings the package's C sources into the program.
        let c_flags: Vec<String> = flags.iter().filter(|f| f.starts_with("-I") || f.starts_with("-D") || f.starts_with("-cc-option=")).cloned().collect();
        for f in &c_flags {
            if !self.c_flags.contains(f) {
                self.c_flags.push(f.clone());
            }
        }
        for f in &flags {
            if let Some(src) = f.strip_prefix("-c-source=") {
                let p = PathBuf::from(src);
                if !self.c_sources.iter().any(|(q, _)| *q == p) {
                    self.c_sources.push((p, c_flags.clone()));
                }
            }
        }
        let t_parse = std::time::Instant::now();
        let src = read_source(&path).map_err(|e| format!("{}: {e}", path.display()))?;
        let src = preprocess_if_needed(src, &path, &flags)?;
        // The module cache: an entry for this source (and flags) whose imports are unchanged
        // stands for the module (see `crate::cache`).
        // An implementation's cache also depends on the declarations in its boot file.
        let boot_src = if let Some(boot_path) = self.find_boot(module, Some(&path)) {
            let text = read_source(&boot_path).map_err(|e| format!("{}: {e}", boot_path.display()))?;
            preprocess_if_needed(text, &boot_path, &flags)?
        } else { String::new() };
        let own_hash = md5_hex(format!("{module}\0{}\0{}\0{src}\0{boot_src}", path.display(), flags.join("\u{1}")).as_bytes());
        let cache_file = crate::cache::dir().map(|d| d.join(format!("{own_hash}.bin")));
        if let Some(cf) = &cache_file {
            if std::env::var_os("HSC_DEBUG_CACHE").is_some() && cf.is_file() && crate::cache::load(cf).is_none() {
                eprintln!("cache: {module}: entry {} does not decode", cf.display());
            }
            if let Some(entry) = crate::cache::load(cf) {
                let t = std::time::Instant::now();
                let used = self.use_cached(module, entry, &own_hash, &path, home);
                timing::add("cache load", t);
                if used {
                    return Ok(());
                }
            }
        }
        let (mut parsed, mut exts) = crate::syntax::parse_module_source(&src, &flags).map_err(|e| e.render(&path, &src))?;
        timing::add("parse", t_parse);
        if parsed.name != self.real_name(module) {
            return Err(crate::diagnostic::error(&path, Some(&src), parsed.loc, &format!(
                "File name does not match module name\nExpected ‘{}’, but the file declares ‘{}’.",
                self.real_name(module), parsed.name
            )));
        }
        if let Some((real, _)) = self.renamed.get(module) {
            // Loaded under an internal name: `module M` of its own name in its export list (base's
            // `module GHC.Internal.TH.Syntax`) is still the module itself.
            let real = real.clone();
            if let Some(items) = &mut parsed.exports {
                for item in items.iter_mut() {
                    if let crate::syntax::ast::IEItem::Module(m) = item {
                        if *m == real {
                            *m = module.to_string();
                        }
                    }
                }
            }
            parsed.name = module.to_string();
        }
        self.resolve_package_imports(&mut parsed);
        if home {
            self.resolve_home_wired_imports(&mut parsed);
        } else {
            self.resolve_own_package_imports(&mut parsed, &path, pkg_dir.as_deref());
        }
        // The GHC packages compile with NoImplicitPrelude as a package default (their cabal files).
        let path_text = path.to_string_lossy();
        if ["/libs/ghc-internal/", "/libs/ghc-prim/", "/libs/ghc-bignum/", "/libs/base/"].iter().any(|p| path_text.contains(p)) {
            exts.apply("NoImplicitPrelude")?;
        }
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
        if exts.is_on("ImplicitPrelude") && module != "Prelude" && !deps.iter().any(|d| d == "Prelude") {
            deps.insert(0, "Prelude".into());
        }
        let source = Self::source_imports(&src);
        if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
            eprintln!("full: {module} needs {deps:?} (loading {:?})", self.loading);
        }
        for d in &deps {
            if let Err(e) = self.load_dependency(&parsed, d, source.contains(d), &path, &src) {
                self.loading.pop();
                return Err(e);
            }
        }
        self.loading.pop();
        let has_splices = (exts.is_on("TemplateHaskell") || exts.is_on("QuasiQuotes"))
            && (parsed.decls.iter().any(|d| matches!(d, Decl::Splice(..))) || crate::th::has_splices(&parsed));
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
        self.expand_splices(&mut parsed, &exts, &splice_path, replay)?;
        // What the module adds is saved when it can be loaded back on its own: no splices
        // (their results depend on more than the source).
        // (A `{-# SOURCE #-}` import depends on the boot file, keyed `{boot}M`.)
        let dep_keys: Option<Vec<(String, String)>> = deps
            .iter()
            .map(|d| {
                let name = if source.contains(d) { format!("{{boot}}{d}") } else { d.clone() };
                self.dependency_key(&name).map(|k| (name, k))
            })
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
        let boot_class_defaults: Vec<_> = if completing_boot {
            parsed.decls.iter().filter_map(|decl| {
                let Decl::Class(class) = decl else { return None };
                let key = format!("{module}.{}", class.name);
                let boot = self.checker.class(&key)?;
                let methods = boot.methods.iter()
                    .map(|(method, _)| (method.clone(), boot.defaults.contains_key(method)))
                    .collect::<Vec<_>>();
                Some((key, class.name.clone(), class.loc, methods))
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
            let prefix = format!("{module}.$f");
            // Standalone deriving in a SOURCE consumer can create an A-prefixed
            // dictionary with an implementation already present. Only stubs need
            // supplying by A itself.
            let implemented: HashSet<&str> = self.binds.iter().map(|b| b.name.as_str()).collect();
            self.checker.env.instances.iter().filter(|i| i.dict.starts_with(&prefix) && !implemented.contains(i.dict.as_str())).cloned().collect()
        } else { Vec::new() };
        let binds_before = self.binds.len();
        let warnings = self.compile_module(parsed, exts, &shown, Some(&src), None)?;
        let mut new_binds = self.binds.split_off(binds_before);
        if completing_boot {
            if let (Some(boot), Some(full)) = (&boot_iface, self.ifaces.get(module)) {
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
            for (key, class, loc, methods) in boot_class_defaults {
                let Some(full) = self.checker.class(&key) else { continue };
                for (method, boot_default) in methods {
                    let full_default = full.defaults.contains_key(&method);
                    if full_default == boot_default || !full.methods.iter().any(|(name, _)| name == &method) {
                        continue;
                    }
                    let method = crate::tc::types::unqualify(&method);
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
        let binds_before = self.binds.len();
        self.binds.extend(new_binds);
        self.module_deps.insert(
            module.to_string(),
            deps.iter().map(|d| if source.contains(d) { format!("{{boot}}{d}") } else { d.clone() }).collect(),
        );
        if let Some(dep_keys) = dep_keys.filter(|_| !completing_boot || boot_key.is_some()) {
            self.keys.insert(module.to_string(), self.completed_key(module, &own_hash, &dep_keys, &boot_key));
            if let Some(snap) = snapshot {
                if let (Some(cf), Some(iface)) = (&cache_file, self.ifaces.get(module)) {
                    let kinds = &self.checker.kinds;
                    let mut env = crate::cache::delta(&self.checker.env, &kinds.tycons, &snap, |k| kinds.resolve(k));
                    let metas = &self.checker.metas;
                    let complete = crate::cache::zonk_delta(&mut env, &|t| metas.zonk(t));
                    let entry = crate::cache::Entry {
                        boot_key,
                        deps: dep_keys,
                        iface: iface.clone(),
                        binds: self.binds[binds_before..].to_vec(),
                        env,
                        explicit_sigs: Vec::new(),
                        warnings,
                    };
                    if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                        let prefix = format!("{module}.");
                        let foreign: Vec<&str> = entry.binds.iter().map(|b| b.name.as_str()).filter(|n| !n.starts_with(&prefix)).take(6).collect();
                        if !foreign.is_empty() {
                            eprintln!("cache: {module} saves others' bindings {foreign:?}");
                        }
                    }
                    if complete && crate::cache::save(cf, &entry) {
                    } else if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                        eprintln!("cache: {module} not saved: unsolved type variables");
                    }
                }
            }
        }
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

    fn load_dependency(&mut self, module: &Module, dep: &str, boot: bool, path: &Path, source: &str) -> Result<(), String> {
        let result = if boot { self.load_boot(dep) } else { self.load(dep) };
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
    fn use_cached(&mut self, module: &str, entry: crate::cache::Entry, own_hash: &str, path: &Path, home: bool) -> bool {
        if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
            eprintln!("cache: {module} needs {:?}", entry.deps.iter().map(|(d, _)| d.as_str()).collect::<Vec<_>>());
        }
        self.loading.push(module.to_string());
        for (dep, _) in &entry.deps {
            let loaded = match dep.strip_prefix("{boot}") {
                Some(b) => self.load_boot(b),
                None => self.load(dep),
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
        self.ifaces.insert(module.to_string(), entry.iface);
        if self.booted.contains(module) {
            let names: HashSet<&str> = entry.binds.iter().map(|b| b.name.as_str()).collect();
            self.binds.retain(|b| !names.contains(b.name.as_str()));
        }
        for b in &entry.binds {
            self.bind_module.insert(b.name.clone(), module.to_string());
        }
        self.module_deps.insert(module.to_string(), entry.deps.iter().map(|(d, _)| d.clone()).collect());
        self.binds.extend(entry.binds);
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
        let mut recorded: Option<Vec<(char, String)>> = if replay.is_none() { Some(Vec::new()) } else { None };
        let groups_end = self.expand_decl_splices(m, exts, path, &mut recorded, replay.as_mut())?;
        self.expand_expr_splices(m, exts, path, groups_end, Some(&mut recorded), replay.as_mut())?;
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
    ) -> Result<usize, String> {
        let mut groups_end = 0;
        while let Some(i) = m.decls.iter().position(|d| matches!(d, Decl::Splice(..))) {
            // The declarations before the splice(s) may have expression splices of their own
            // (which may also call `addTopDecls`, shifting the splice index).
            let mut before = Module { decls: m.decls[..i].to_vec(), ..m.clone() };
            self.expand_expr_splices(&mut before, exts, path, groups_end, Some(recorded), replay.as_deref_mut())?;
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
            self.load_booted()?;
            // A contiguous run of declaration splices (like generics-sop's 196 `deriveGeneric`
            // calls) can run in a single splice module and runtime when none quotes a class
            // (which could observe instances generated by an earlier splice in the run). If the
            // batch fails to compile or run (e.g. a later splice refers to a type generated by an
            // earlier one), fall back to running just the first splice.
            let mut j = i;
            let mut batch = Vec::new();
            while let Some(Decl::Splice(body, loc)) = m.decls.get(j) {
                batch.push(crate::th::Splice {
                    kind: crate::th::SpliceKind::Dec,
                    body: body.clone(),
                    loc: *loc,
                    locals: Vec::new(),
                });
                j += 1;
            }
            if batch.len() > 1 {
                let bodies: Vec<&crate::syntax::ast::Expr> = batch.iter().map(|s| &s.body).collect();
                if self.quoted_classes(&bodies, &[], "", &[]).is_empty() {
                    if let Ok((generated, recs)) = self.run_decl_splice_batch(m, &before.decls, &batch, exts, path) {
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
                }
            }
            let (generated, recs) = self.run_decl_splice_batch(m, &before.decls, &batch[..1], exts, path)?;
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
    ) -> Result<(Vec<Decl>, Option<Vec<String>>), String> {
        let locs: Vec<crate::syntax::ast::Loc> = splices.iter().map(|s| s.loc).collect();
        let first = locs[0];
        let bodies: Vec<&crate::syntax::ast::Expr> = splices.iter().map(|s| &s.body).collect();
        let (imported, reached) = self.quoted_types_closure(&bodies, &m.name, before);
        let mut classes = self.quoted_classes(&bodies, &m.imports, &m.name, before);
        classes.extend(reached);
        let table = crate::th::reify_table(before, &m.name, &imported, classes, first);
        let lookup_data = crate::rename::splice_scope(m, before, exts, &self.ifaces);
        let setup = crate::th::splice_setup(&exts.names(), &self.splice_fixities(before, &m.name, &imported), &lookup_data, first);
        let smod = crate::th::decl_splices_module(m, before.to_vec(), splices, table, setup, &path.display().to_string());
        let mark = self.binds.len();
        let user_module = self.checker.user_module;
        let saved_env = self.checker.env.clone();
        let saved_kinds = self.checker.kinds.clone();
        let saved_families = self.checker.metas.families.clone();
        let run = (|| -> Result<(Vec<Decl>, Option<Vec<String>>), String> {
            self.compile_module(smod, exts.clone(), path, None, None)?;
            let pre = self.reify_values(&m.name, exts, path, first)?;
            let pre_io = pre.as_ref().map(|p| format!("{p}IO"));
            match crate::th::run_decl_splices(&self.binds, &m.name, locs.clone(), pre) {
                Err(e) if e == crate::th::SPLICE_BUDGET => {
                    self.native_splices(&m.name, splices.len(), pre_io).and_then(|out| crate::th::native_decs(&out, locs))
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
        self.ifaces.remove(&m.name);
        run
    }

    /// Runs the splices of a compiled splice module as a native program (built beside the current
    /// directory and removed after), answering what it printed: one result per splice.
    fn native_splices(&self, module: &str, count: usize, pre_io: Option<String>) -> Result<String, String> {
        let t = std::time::Instant::now();
        let mut binds = self.binds.clone();
        binds.push(crate::core::TopBind { name: "hsc$main".into(), body: crate::th::native_splice_main(module, count, pre_io) });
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
        // As in every program: the RTS functions C code calls, and base's C helpers.
        let mut c_sources = self.c_sources.clone();
        c_sources.push((default_lib_dir().join("rts").join("hsc-rts-shim.c"), Vec::new()));
        let numeric = numeric_params(&self.checker.env.values);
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
    fn reify_values(&mut self, module: &str, exts: &Extensions, path: &Path, loc: crate::syntax::ast::Loc) -> Result<Option<String>, String> {
        let prefix = format!("{module}.");
        let mut values: Vec<(String, crate::tc::types::Scheme)> = self
            .checker
            .env
            .values
            .iter()
            .filter_map(|(k, s)| {
                let occ = k.strip_prefix(&prefix)?;
                let plain = occ.starts_with(|c: char| c.is_lowercase() || c == '_') && occ.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '\'');
                (plain && !occ.starts_with("hsc'")).then(|| (occ.to_string(), s.clone()))
            })
            .collect();
        if values.is_empty() {
            return Ok(None);
        }
        values.sort_by(|a, b| a.0.cmp(&b.0));
        static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let name = format!("HscReifyValues{}", COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed));
        let refs: Vec<(String, &crate::tc::types::Scheme)> = values.iter().map(|(n, s)| (n.clone(), s)).collect();
        let vm = crate::th::reify_values_module(&refs, module, &name, loc);
        let mut exts = exts.clone();
        exts.apply("NoImplicitPrelude")?;
        self.compile_module(vm, exts, path, None, None)?;
        self.ifaces.remove(&name);
        Ok(Some(format!("{name}.{}", crate::th::REIFY_VALUES)))
    }

    /// The data types of other modules that splices quote by name (`''T`), which `reify` may be
    /// asked about: their declarations, with their modules.
    /// The types `reify` may be asked about in the splices: those they quote, and every type their
    /// constructors' fields mention, transitively (th-reify-many walks them all): the data types
    /// of other modules, and the `reify` entries of the synonyms and primitive types reached.
    /// Names are followed with their modules where known (a field of another module's type is
    /// renamed; `IntMap.Key` is not `IntSet.Key`).
    fn quoted_types_closure(
        &self,
        bodies: &[&crate::syntax::ast::Expr],
        current: &str,
        local_decls: &[Decl],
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
        fn add_local<'a>(
            ds: &'a [Decl],
            cur: &'a str,
            data: &mut HashMap<&'a str, Vec<(&'a str, &'a crate::syntax::ast::DataDecl)>>,
            local_syns: &mut HashMap<&'a str, Vec<&'a Type>>,
        ) {
            for d in ds {
                match d {
                    Decl::Data(dd) => data.entry(dd.name.as_str()).or_default().push((cur, dd)),
                    Decl::TypeSyn { name, rhs, .. } => local_syns.entry(name.as_str()).or_default().push(rhs),
                    Decl::Many(inner) => add_local(inner, cur, data, local_syns),
                    _ => {}
                }
            }
        }
        add_local(local_decls, &current_mod, &mut data, &mut local_syns);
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
        let mut work: Vec<Want> = crate::th::quoted_types(bodies)
            .into_iter()
            .map(|q| (q.qual.map(|m| m.trim_start_matches("%G:").to_string()), q.name))
            .collect();
        // String literals in splice bodies may be passed to `lookupTypeName` / `lookupValueName`
        // and then to `reify`; seed any matching known types, synonyms, or data constructors.
        for s in crate::th::splice_string_lits(bodies) {
            let (qual, occ) = match s.rfind('.') {
                Some(i) if i > 0 && s[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < s.len() => {
                    (Some(s[..i].to_string()), &s[i + 1..])
                }
                _ => (None, s.as_str()),
            };
            if data.contains_key(occ) || syns.contains_key(occ) {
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
                for inst in self.checker.env.instances.for_class(key) {
                    if seeded >= 400 {
                        break;
                    }
                    seeded += 1;
                    inst.head.iter().for_each(|h| ty_names(h, &mut work));
                }
            }
        }
        let mut seen: std::collections::HashSet<Want> = std::collections::HashSet::new();
        let mut out: Vec<(String, crate::syntax::ast::DataDecl)> = Vec::new();
        let mut extra = Vec::new();
        while let Some(want) = work.pop() {
            if seen.len() > 4000 || !seen.insert(want.clone()) {
                continue;
            }
            let (module, n) = &want;
            // The module named, if it has the name (a local declaration's qualifier may be an
            // import's alias instead: then any module's).
            let in_named = module.as_deref().is_some_and(|w| {
                data.get(n.as_str()).into_iter().flatten().any(|(m, _)| *m == w)
                    || syns.get(n).into_iter().flatten().any(|(m, _)| m == w)
            });
            let fits = |m: &str| !in_named || module.as_deref() == Some(m);
            let mut found = false;
            for (m, dd) in data.get(n.as_str()).into_iter().flatten().filter(|(m, _)| fits(m)) {
                found = true;
                let mut fields = Vec::new();
                for c in &dd.cons {
                    match &c.fields {
                        ConFields::Positional(fs) => fs.iter().for_each(|f| names(&f.ty, &mut fields)),
                        ConFields::Record(groups) => groups.iter().for_each(|(_, f)| names(&f.ty, &mut fields)),
                    }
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
            }
            // A synonym (`String`), or a primitive type (`Int#`): entries of their own.
            for (m, syn) in syns.get(n).into_iter().flatten().filter(|(m, _)| fits(m)) {
                found = true;
                extra.push(crate::th::synonym_entry(m, n, syn, loc));
                ty_names(&syn.rhs, &mut work);
            }
            if !found && n.ends_with('#') {
                extra.push(crate::th::prim_entry(n, loc));
            }
        }
        (out, extra)
    }

    /// The `reify` entries of classes visible to splices: quoted classes (`''Lift`), classes
    /// exported by imported modules (for imported TH macros calling `reifyInstances`), and the
    /// module's own classes, each as `ClassI` with their instances so far.
    fn quoted_classes(
        &self,
        bodies: &[&crate::syntax::ast::Expr],
        imports: &[crate::syntax::ast::Import],
        current: &str,
        before: &[Decl],
    ) -> Vec<crate::syntax::ast::Expr> {
        let loc = bodies.first().map(|b| b.loc()).unwrap_or_default();
        let mut found: Vec<(String, &crate::tc::env::ClassInfo, Vec<&crate::tc::env::InstInfo>)> = Vec::new();
        for q in crate::th::quoted_types(bodies) {
            for (key, info) in self.checker.env.classes.iter() {
                if crate::tc::types::unqualify(key) != q.name || found.iter().any(|(_, i, _)| i.name == info.name) {
                    continue;
                }
                let module = key[..key.len() - q.name.len()].trim_end_matches('.').to_string();
                let insts: Vec<&crate::tc::env::InstInfo> = self.checker.env.instances.for_class(key).collect();
                found.push((module, info, insts));
            }
        }
        let mut wanted_keys: Vec<String> = Vec::new();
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
        for key in wanted_keys {
            if let Some(info) = self.checker.env.classes.get(&key) {
                if found.iter().any(|(_, i, _)| i.name == info.name) {
                    continue;
                }
                let occ = crate::tc::types::unqualify(&key);
                let module = key[..key.len() - occ.len()].trim_end_matches('.').to_string();
                let insts: Vec<&crate::tc::env::InstInfo> = self.checker.env.instances.for_class(&key).collect();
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
    ) -> Result<(), String> {
        if !(exts.is_on("TemplateHaskell") || exts.is_on("QuasiQuotes")) || !crate::th::has_splices(m) {
            return Ok(());
        }
        let groups_end = groups_end.min(m.decls.len());
        // The splices of the declarations after the last group; those before it have run.
        let mut later = Module { decls: m.decls.split_off(groups_end), ..m.clone() };
        let splices = crate::th::take_splices(&mut later);
        let earlier = m.decls.clone();
        m.decls.extend(later.decls);
        if splices.is_empty() {
            return Ok(());
        }
        let locs: Vec<crate::syntax::ast::Loc> = splices.iter().map(|s| s.loc).collect();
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
        self.load_booted()?;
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
        let (imported, reached) = self.quoted_types_closure(&bodies, &m.name, &earlier);
        let mut classes = self.quoted_classes(&bodies, &m.imports, &m.name, &earlier);
        classes.extend(reached);
        let table = crate::th::reify_table(&earlier, &m.name, &imported, classes, first);
        let setup = crate::th::splice_setup(&exts.names(), &self.splice_fixities(&earlier, &m.name, &imported), &lookup_data, first);
        let mut smod = crate::th::splice_module(m, &splices, &name, table, setup, &path.display().to_string());
        smod.decls.splice(0..0, earlier);
        // Splices and quasi-quotations inside a splice's body run first, as in GHC (path's
        // `$(TH.lift ([OsPath.pstr|.|] <> ..))`).
        if crate::th::has_splices(&smod) {
            self.expand_expr_splices(&mut smod, exts, path, 0, None, None)?;
        }
        let user_module = self.checker.user_module;
        let mark = self.binds.len();
        let saved_env = self.checker.env.clone();
        let saved_kinds = self.checker.kinds.clone();
        let saved_families = self.checker.metas.families.clone();
        let results = (|| -> Result<(Vec<crate::th::SpliceResult>, Vec<Decl>, Option<Vec<String>>), String> {
            self.compile_module(smod, exts.clone(), path, None, None)?;
            let pre = if own { self.reify_values(&m.name, exts, path, first)? } else { None };
            if timing {
                eprintln!("splices compiled: {:?}", t0.elapsed());
            }
            let pre_io = pre.as_ref().map(|p| format!("{p}IO"));
            match crate::th::run_splices(&self.binds, &name, kinds.clone(), locs.clone(), pre) {
                // Too costly for the interpreter: the splices run as a native program.
                Err(e) if e == crate::th::SPLICE_BUDGET => {
                    self.native_splices(&name, splices.len(), pre_io).and_then(|out| crate::th::native_results(&out, &kinds, locs))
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
            self.ifaces.remove(&name);
        } else {
            self.ifaces.remove(&m.name);
        }
        let (results, added_top_decls, recs) = results?;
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
        self.checker.undecidable_superclasses = exts.is_on("UndecidableSuperClasses");
        self.checker.extended_default_rules = exts.is_on("ExtendedDefaultRules");
        self.checker.overloaded_lists = exts.is_on("OverloadedLists");
        self.checker.monomorphism_restriction = exts.is_on("MonomorphismRestriction");
        self.checker.mono_local_binds = exts.is_on("MonoLocalBinds");
        self.checker.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        self.checker.named_wildcards = exts.is_on("NamedWildCards");
        self.checker.impredicative_types = exts.is_on("ImpredicativeTypes");
        self.checker.applicative_do = exts.is_on("ApplicativeDo");
        self.checker.newtype_deriving = exts.is_on("GeneralizedNewtypeDeriving");
        self.checker.derive_anyclass = exts.is_on("DeriveAnyClass");
        self.checker.poly_kinds = exts.is_on("PolyKinds");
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
        let (renamed, iface, rename_warnings) = crate::rename::rename_module_with_warnings(m, &self.ifaces, &exts, boot)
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
                    self.checker.check_module(&renamed).map_err(|e| located(e.loc, &e.msg))?;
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
        let binds = self.checker.check_module_with_main(&renamed, entry.as_ref().map(|(key, name, loc)| (key.as_str(), *name, *loc)))
            .map_err(|e| located(e.loc, &e.msg))?;
        timing::add("typecheck", t);
        if source.is_some() {
            let module_warnings = self.module_warnings(&renamed, &broad_imports, &rename_warnings, &exts, path, source)?;
            for warning in &module_warnings {
                eprintln!("{warning}");
            }
            warnings.extend(module_warnings);
        }
        for b in &binds {
            self.bind_module.insert(b.name.clone(), name.clone());
        }
        self.binds.extend(binds);
        self.ifaces.insert(name, iface);
        Ok(warnings)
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
                    Decl::Fun { name, loc, .. } => report(name, *loc),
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
    let src = read_source(main_file).map_err(|e| format!("{}: {e}", main_file.display()))?;
    let src = preprocess_if_needed(src, main_file, flags)?;
    let (mut parsed, exts) = crate::syntax::parse_module_source(&src, flags).map_err(|e| e.render(main_file, &src))?;
    d.resolve_package_imports(&mut parsed);
    d.resolve_home_wired_imports(&mut parsed);
    let mut deps: Vec<String> = parsed.imports.iter().map(|i| i.module.clone()).collect();
    if exts.is_on("ImplicitPrelude") && !deps.iter().any(|x| x == "Prelude") {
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
        d.load_dependency(&parsed, dep, source.contains(dep), main_file, &src)?;
    }
    // A program on the real base runs under its top handler, which GHC links into every program.
    let real_base = d.loaded.iter().any(|m| m.starts_with("GHC.Internal."));
    if with_runtime && real_base && !d.loaded.contains("GHC.Internal.TopHandler") {
        d.load("GHC.Internal.TopHandler")?;
    }
    let name = parsed.name.clone();
    let mut parsed = parsed;
    d.expand_splices(&mut parsed, &exts, main_file, None)?;
    let entry = (name == d.entry_module).then(|| d.entry_name.clone());
    d.compile_module(parsed, exts, main_file, Some(&src), entry.as_deref())?;
    d.module_deps.insert(
        name.clone(),
        deps.iter().map(|m| if source.contains(m) { format!("{{boot}}{m}") } else { m.clone() }).collect(),
    );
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
        let separate = std::env::var_os("HSC_SEPARATE").is_some();
        if separate {
            let want = d.want_native_units;
            let (optimised, native) = optimise_separately(d, binds, false, want);
            binds = optimised;
            d.native_units = native;
            step("optimise_separately", &mut t0);
        }
        if !separate {
        crate::core::opt::inline_prim_wrappers(&mut binds);
        step("inline_prim_wrappers", &mut t0);
        crate::core::opt::base_sized_prims(&mut binds);
        step("base_sized_prims", &mut t0);
        crate::core::opt::specialise_literals(&mut binds);
        step("specialise_literals", &mut t0);
        crate::core::opt::resolve_known_methods(&mut binds);
        step("resolve_known_methods", &mut t0);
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
            binds = crate::core::simplify::prune_reachable(binds, &roots);
            step("prune_reachable", &mut t0);
        }
        if separate {
        } else if crate::core::opt_level() > 0 {
            crate::core::simplify::set_function_valued(function_valued(&d.checker.env));
            crate::core::simplify::simplify_whole_program(&mut binds);
            step("simplify_whole_program", &mut t0);
        } else {
            // -O0 is GHC's: the program's own modules are compiled as written, and the packages
            // are as optimised as ever (GHC's come compiled with -O). Package modules do not
            // import the program's, so their bindings are a program of their own; the
            // simplifier keeps the meaning of each global it keeps, so the program's calls of
            // them stand.
            let home = home_binding_filter(&d.sources);
            let (mut own, mut packages): (Vec<_>, Vec<_>) = binds.into_iter().partition(|b| home(&b.name));
            crate::core::simplify::simplify(&mut packages);
            step("simplify_packages", &mut t0);
            packages.append(&mut own);
            binds = packages;
        }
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

/// Separate compilation: each package module is optimised on its own (`simplify_module`), after
/// the modules it imports, against their bindings as written (inlining templates, rules, facts);
/// modules that import each other through SOURCE imports are optimised together. Then the
/// program's own modules, together, against the packages' bindings. Answers every binding,
/// optimised (the program's modules as written at -O0).
/// With `library`, the modules being compiled are a package's (`hsc -c`): they are optimised and
/// saved as package units, for the programs that use them.
pub(crate) fn optimise_separately(d: &Driver, binds: Vec<TopBind>, library: bool, want_native: bool) -> (Vec<TopBind>, Vec<NativeUnit>) {
    use crate::fx::{FxHashMap, FxHashSet};
    let prog = std::env::var_os("HSC_PROGRESS").is_some();
    let modules: Vec<(&str, bool)> = d.sources.iter().map(|(m, _, home)| (m.as_str(), *home && !library)).collect();
    let index: FxHashMap<&str, usize> = modules.iter().enumerate().map(|(i, (m, _))| (*m, i)).collect();
    let n = modules.len();
    let edges: Vec<Vec<usize>> = modules
        .iter()
        .map(|(m, _)| {
            let mut out: Vec<usize> = d
                .module_deps
                .get(*m)
                .into_iter()
                .flatten()
                .filter_map(|dep| index.get(dep.strip_prefix("{boot}").unwrap_or(dep)).copied())
                .collect();
            out.sort_unstable();
            out.dedup();
            out
        })
        .collect();
    // The units: strongly connected modules (Tarjan's algorithm answers each after the units it
    // imports); the program's modules are one unit, last.
    struct Tarjan<'e> {
        edges: &'e [Vec<usize>],
        num: Vec<usize>,
        low: Vec<usize>,
        on: Vec<bool>,
        stack: Vec<usize>,
        next: usize,
        out: Vec<Vec<usize>>,
    }
    impl Tarjan<'_> {
        fn connect(&mut self, v: usize) {
            self.num[v] = self.next;
            self.low[v] = self.next;
            self.next += 1;
            self.stack.push(v);
            self.on[v] = true;
            for &w in &self.edges[v] {
                if self.num[w] == usize::MAX {
                    self.connect(w);
                    self.low[v] = self.low[v].min(self.low[w]);
                } else if self.on[w] {
                    self.low[v] = self.low[v].min(self.num[w]);
                }
            }
            if self.low[v] == self.num[v] {
                let mut unit = Vec::new();
                loop {
                    let w = self.stack.pop().unwrap();
                    self.on[w] = false;
                    unit.push(w);
                    if w == v {
                        break;
                    }
                }
                unit.sort_unstable();
                self.out.push(unit);
            }
        }
    }
    let mut st = Tarjan { edges: &edges, num: vec![usize::MAX; n], low: vec![0; n], on: vec![false; n], stack: Vec::new(), next: 0, out: Vec::new() };
    for v in 0..n {
        if !modules[v].1 && st.num[v] == usize::MAX {
            st.connect(v);
        }
    }
    let mut units: Vec<Vec<usize>> = st.out.into_iter().filter(|u| u.iter().all(|&m| !modules[m].1)).collect();
    let home: Vec<usize> = (0..n).filter(|&m| modules[m].1).collect();
    if !home.is_empty() {
        units.push(home);
    }
    let mut unit_of = vec![usize::MAX; n];
    for (u, ms) in units.iter().enumerate() {
        for &m in ms {
            unit_of[m] = u;
        }
    }
    // Each unit's imports, transitively (as modules).
    let mut below: Vec<FxHashSet<usize>> = Vec::with_capacity(units.len());
    for (u, ms) in units.iter().enumerate() {
        let mut set: FxHashSet<usize> = FxHashSet::default();
        for &m in ms {
            for &dep in &edges[m] {
                let du = unit_of[dep];
                if du != u && du != usize::MAX && du < u {
                    set.extend(units[du].iter().copied());
                    set.extend(below[du].iter().copied());
                }
            }
        }
        below.push(set);
    }
    // The bindings of each module; those of no module (the built-in constructors' wrappers)
    // are seen by every unit and kept as they are.
    let mut by_module: Vec<Vec<usize>> = vec![Vec::new(); n];
    let mut shared: Vec<usize> = Vec::new();
    // A name bound twice (template-haskell's `Lift` instances) stands for its last binding, as
    // it does where bindings are looked up by name.
    let mut last: FxHashMap<&str, usize> = FxHashMap::default();
    for (i, b) in binds.iter().enumerate() {
        last.insert(b.name.as_str(), i);
    }
    for (i, b) in binds.iter().enumerate() {
        if last[b.name.as_str()] != i {
            continue;
        }
        match d.bind_module.get(&b.name).and_then(|m| index.get(m.as_str())) {
            Some(&m) => by_module[m].push(i),
            None => shared.push(i),
        }
    }
    let digest = |names: &mut dyn Iterator<Item = &str>| -> String {
        let mut ctx = [0u8; 88];
        crate::interp::md5::init(&mut ctx);
        for name in names {
            crate::interp::md5::update(&mut ctx, name.as_bytes());
            crate::interp::md5::update(&mut ctx, b"\0");
        }
        crate::interp::md5::finish(&mut ctx).iter().map(|b| format!("{b:02x}")).collect()
    };
    // A unit sees the units below it as they were optimised (GHC's unfoldings are the optimised
    // code too), except the INLINE functions, whose template is their Core as written (GHC's
    // stable unfoldings): rules and fusion see their calls.
    let inline_targets = crate::core::simplify::inline_targets(binds.iter());
    // Each unit's optimised bindings (a range of `out`) and a digest of their names.
    let mut unit_out: Vec<std::ops::Range<usize>> = vec![0..0; units.len()];
    let mut unit_digest: Vec<String> = vec![String::new(); units.len()];
    let mut out: Vec<TopBind> = shared.iter().map(|&i| binds[i].clone()).collect();
    let mut taken: FxHashSet<String> = out.iter().map(|b| b.name.clone()).collect();
    // The native units' keys: a package unit's covers its optimised Core (the key of its saved
    // bindings); the built-in wrappers' (shared by all), their Core.
    let debug = std::env::var_os("HSC_DEBUG").is_some();
    let mut native_ok = want_native;
    let mut unit_native: Vec<Option<String>> = vec![None; units.len()];
    let shared_key = {
        let mut text = format!("native-shared 1\0{debug}\0{}", crate::cli::exe_env_key(std::env::vars_os()));
        for b in &out {
            text.push('\0');
            text.push_str(&b.name);
            text.push('\0');
            text.push_str(&crate::core::pretty::show(&b.body));
        }
        md5_hex(text.as_bytes())
    };
    for (u, ms) in units.iter().enumerate() {
        let t = std::time::Instant::now();
        let own: Vec<usize> = ms.iter().flat_map(|&m| by_module[m].iter().copied()).collect();
        if own.is_empty() {
            continue;
        }
        let is_home = modules[ms[0]].1;
        if is_home && crate::core::opt_level() == 0 {
            out.extend(own.iter().map(|&i| binds[i].clone()));
            continue;
        }
        let mut below_units: Vec<usize> = below[u].iter().map(|&m| unit_of[m]).collect();
        below_units.sort_unstable();
        below_units.dedup();
        // A package unit's optimised bindings are saved, by the keys of its modules (which
        // cover the modules they import), the optimisation level, the switches, and the names of
        // the globals of the unit and of the units below as optimised: a module checked anew (not
        // from the module cache, or by another compilation at the same time) makes other names,
        // which saved code would not find.
        let cache_file = if is_home {
            None
        } else {
            let keys: Option<Vec<&String>> = ms.iter().map(|&m| d.keys.get(modules[m].0)).collect();
            keys.and_then(|keys| {
                let level = if crate::core::opt_level() >= 2 { 2 } else { 1 };
                let mut text = format!("optimised 2\0{level}\0{}", crate::cli::exe_env_key(std::env::vars_os()));
                for k in keys {
                    text.push('\0');
                    text.push_str(k);
                }
                text.push('\0');
                text.push_str(&digest(&mut own.iter().map(|&i| binds[i].name.as_str())));
                for &bu in &below_units {
                    text.push('\0');
                    text.push_str(&unit_digest[bu]);
                }
                crate::cache::dir().map(|dir| dir.join(format!("{}.opt", md5_hex(text.as_bytes()))))
            })
        };
        if !is_home {
            match cache_file.as_deref().and_then(|f| f.file_stem()) {
                Some(stem) => unit_native[u] = Some(md5_hex(format!("native-unit 1\0{}\0{debug}", stem.to_string_lossy()).as_bytes())),
                None => native_ok = false,
            }
        }
        if let Some(saved) = cache_file.as_deref().and_then(crate::cache::load_binds) {
            timing::add("optimised cache load", t);
            let start = out.len();
            for b in saved {
                if taken.insert(b.name.clone()) {
                    out.push(b);
                }
            }
            unit_out[u] = start..out.len();
            unit_digest[u] = digest(&mut out[start..].iter().map(|b| b.name.as_str()));
            continue;
        }
        let own_names: Vec<&str> = own.iter().map(|&i| binds[i].name.as_str()).collect();
        let (mut view, external) = {
            let candidates: Vec<&TopBind> = shared
                .iter()
                .map(|&i| &binds[i])
                .chain(below_units.iter().flat_map(|&bu| out[unit_out[bu].clone()].iter()).map(|b| {
                    match last.get(b.name.as_str()).filter(|_| inline_targets.contains(&b.name)) {
                        Some(&i) => &binds[i],
                        None => b,
                    }
                }))
                .chain(own.iter().map(|&i| &binds[i]))
                .collect();
            let keep = crate::core::simplify::prune_reachable_mask(&candidates, &own_names);
            let first_own = candidates.len() - own.len();
            let mut view: Vec<TopBind> = Vec::with_capacity(keep.iter().filter(|k| **k).count());
            let mut external: crate::fx::FxHashSet<String> = crate::fx::FxHashSet::default();
            for (j, b) in candidates.iter().enumerate() {
                if j >= first_own {
                    view.push((*b).clone());
                } else if keep[j] {
                    external.insert(b.name.clone());
                    view.push((*b).clone());
                }
            }
            (view, external)
        };
        for b in view.iter_mut() {
            if inline_targets.contains(&b.name) && external.contains(&b.name) {
                crate::core::simplify::simple_template(&mut b.body);
            }
        }
        let viewed = view.len();
        if is_home {
            crate::core::simplify::set_function_valued(function_valued(&d.checker.env));
        }
        crate::core::simplify::simplify_module(&mut view, external, is_home);
        // The globals the passes made are named after the unit's first module, so that units
        // optimised apart cannot make the same name.
        let own_set: FxHashSet<&str> = own_names.iter().copied().collect();
        let prefix = modules[ms[0]].0;
        let owns = |name: &str| ms.iter().any(|&m| name.strip_prefix(modules[m].0).is_some_and(|r| r.starts_with('.')));
        let mut rename: HashMap<String, String> = HashMap::new();
        for b in &view {
            let name = b.name.as_str();
            if own_set.contains(name) || owns(name) || name.contains(".$rule%") {
                continue;
            }
            rename.insert(b.name.clone(), format!("{prefix}.{name}"));
        }
        for b in view.iter_mut() {
            if let Some(new) = rename.get(&b.name) {
                b.name = new.clone();
            } else if let Some(target) = b.name.strip_prefix("hsc.$rule%inlc%").and_then(|r| r.rsplitn(3, '%').nth(2)) {
                if let Some(new) = rename.get(target) {
                    let suffix = b.name["hsc.$rule%inlc%".len() + target.len()..].to_string();
                    b.name = format!("hsc.$rule%inlc%{new}{suffix}");
                }
            }
            if !rename.is_empty() {
                crate::core::rename_vars(&mut b.body, &rename);
            }
        }
        if let Some(f) = &cache_file {
            crate::cache::save_binds(f, &view);
        }
        if prog {
            eprintln!(
                "  unit {} ({} modules): {} own + {} seen -> {} binds, {:.3}s",
                prefix,
                ms.len(),
                own.len(),
                viewed - own.len(),
                view.len(),
                t.elapsed().as_secs_f64()
            );
        }
        let start = out.len();
        for b in view {
            if taken.insert(b.name.clone()) {
                out.push(b);
            } else if !b.name.contains(".$rule%") {
                eprintln!("hsc: separate compilation made {} twice", b.name);
            }
        }
        unit_out[u] = start..out.len();
        unit_digest[u] = digest(&mut out[start..].iter().map(|b| b.name.as_str()));
    }
    let mut native: Vec<NativeUnit> = Vec::new();
    if native_ok {
        let saved = |key: &str| crate::native::objcache::native_cache(debug).is_some_and(|dir| dir.join(format!("{key}.sigs")).is_file());
        let shared_names: Vec<String> = shared.iter().map(|&i| binds[i].name.clone()).collect();
        let shared_core = (!saved(&shared_key)).then(|| shared.iter().map(|&i| binds[i].clone()).collect());
        native.push(NativeUnit { key: shared_key, names: shared_names, core: shared_core, below: Vec::new() });
        let mut native_of: Vec<Option<usize>> = vec![None; units.len()];
        for (u, key) in unit_native.into_iter().enumerate() {
            let Some(key) = key else { continue };
            let range = unit_out[u].clone();
            let mut below_native: Vec<usize> = vec![0];
            for &m in &below[u] {
                if let Some(nu) = native_of[unit_of[m]] {
                    below_native.push(nu);
                }
            }
            below_native.sort_unstable();
            below_native.dedup();
            native_of[u] = Some(native.len());
            let core = (!saved(&key)).then(|| out[range.clone()].to_vec());
            native.push(NativeUnit { key, names: out[range].iter().map(|b| b.name.clone()).collect(), core, below: below_native });
        }
    }
    (out, native)
}

/// Whether a top-level binding belongs to one of the program's own modules: its name is
/// prefixed by its module's (the longest module name that prefixes it, as `A.B.f` is `A.B`'s).
fn home_binding_filter(sources: &[(String, PathBuf, bool)]) -> impl Fn(&str) -> bool {
    let modules: HashMap<String, bool> = sources.iter().map(|(m, _, home)| (m.clone(), *home)).collect();
    move |name: &str| {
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
    let mut rest = src.as_str();
    while let Some(start) = rest.find("{-#") {
        let Some(end) = rest[start + 3..].find("#-}") else { break };
        let body = rest[start + 3..start + 3 + end].trim();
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
        rest = &rest[start + 3 + end + 3..];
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
            Decl::Fun { loc, .. } | Decl::PatBind { loc, .. } | Decl::IPBind { loc, .. } => {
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
                        Decl::Fun { loc, .. } | Decl::PatBind { loc, .. } | Decl::IPBind { loc, .. } => {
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
    use crate::tc::types::{tuple_arity, Ty, ARROW, LIST};
    fn collect_variables(ty: &Ty, variables: &mut HashSet<u32>, allow_variables: bool) -> bool {
        let (head, args) = ty.split_apps();
        match head {
            Ty::Con(name) => {
                // Kind dependencies in arbitrary constructor arguments can change the order
                // of implicit quantifiers. The type checker erases those dependencies here.
                let allow_arguments = allow_variables
                    && (name == ARROW || name == LIST || tuple_arity(name).is_some());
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
        });
        assert_ne!(d.boot_key("A"), before);
        let entry = crate::cache::Entry {
            boot_key: None,
            deps: Vec::new(),
            iface: d.ifaces["A"].clone(),
            binds: Vec::new(),
            env: crate::cache::EnvDelta::default(),
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
        };
        assert!(!d.use_cached("A", entry, "source", &s.0.join("A.hs"), true));
        assert!(!d.loaded.contains("A"));
        let entry = crate::cache::Entry {
            boot_key: d.boot_key("A"),
            deps: Vec::new(),
            iface: d.ifaces["A"].clone(),
            binds: Vec::new(),
            env: crate::cache::EnvDelta::default(),
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
        };
        assert!(d.use_cached("A", entry, "source", &s.0.join("A.hs"), true));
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
    fn failed_dependency_clears_loading_stack() {
        let s = Sources::new();
        s.write("A.hs", "module A where\nimport Missing");
        let mut d = s.driver();
        assert!(d.load("A").is_err());
        assert!(d.loading.is_empty());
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
    let mut out = Vec::new();
    for (i, (src, flags)) in sources.iter().enumerate() {
        // A C library or linker option (`-lm`, `-L...`, `-Wl,...`) or compiled object is passed on as it is.
        if src.to_string_lossy().starts_with('-') || src.extension().is_some_and(|e| e == "o") {
            out.push(src.clone());
            continue;
        }
        // A library archive: its objects, all of them (the program finds its C functions by name).
        if src.extension().is_some_and(|e| e == "a") {
            let sub = dir.join(format!("a{i}"));
            std::fs::create_dir_all(&sub).map_err(|e| format!("{}: {e}", sub.display()))?;
            let abs = std::fs::canonicalize(src).map_err(|e| format!("{}: {e}", src.display()))?;
            let st = std::process::Command::new("ar").arg("x").arg(&abs).current_dir(&sub).status().map_err(|e| format!("ar: {e}"))?;
            if !st.success() {
                return Err(format!("ar failed on {}", src.display()));
            }
            let mut objs: Vec<PathBuf> = std::fs::read_dir(&sub)
                .map_err(|e| e.to_string())?
                .filter_map(|e| e.ok().map(|e| e.path()))
                .filter(|p| p.extension().is_some_and(|e| e == "o"))
                .collect();
            objs.sort();
            out.extend(objs);
            continue;
        }
        let obj = dir.join(format!("c{i}-{}.o", src.file_stem().map(|s| s.to_string_lossy().into_owned()).unwrap_or_default()));
        let mut args: Vec<String> = vec!["-c".into(), "-O2".into(), "-fPIC".into(), "-w".into()];
        args.push(format!("-I{}", default_lib_dir().join("include").display()));
        for f in flags {
            args.push(f.strip_prefix("-cc-option=").unwrap_or(f).to_string());
        }
        // The packages' C sources are the same from one link to the next: their objects are
        // cached (see `c_object_cache`).
        let cache = c_object_cache::Cache::new(src, &args);
        if let Some(cache) = &cache {
            if cache.fetch(&obj) {
                out.push(obj);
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
        out.push(obj);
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
            let pid = std::process::id();
            let cached = self.dir.join(format!("{object}.o"));
            let tmp_obj = self.dir.join(format!("{object}.o.tmp{pid}"));
            let tmp_rec = self.record.with_extension(format!("deps.tmp{pid}"));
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
    let mut key = String::new();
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
    let objs = compile_c_sources(sources, &dir)?;
    let tmp = dir.join("lib.so");
    let st = std::process::Command::new("gcc")
        .arg("-shared")
        .args(&objs)
        .arg("-o")
        .arg(&tmp)
        .status()
        .map_err(|e| format!("gcc: {e}"))?;
    if !st.success() {
        return Err("gcc failed to link the C sources".into());
    }
    std::fs::rename(&tmp, &lib).map_err(|e| format!("{}: {e}", lib.display()))?;
    let _ = std::fs::remove_dir_all(&dir);
    Ok(Some(lib))
}

/// The C wrappers of a program's capi imports, as a C source to compile with the program (written
/// in the cache, by its contents), with the flags to compile it with.
pub fn capi_source(binds: &[TopBind], flags: &[String]) -> Result<Option<(PathBuf, Vec<String>)>, String> {
    fn walk(c: &crate::core::Core, out: &mut Vec<String>) {
        use crate::core::{Alt, Core};
        match c {
            Core::Prim(n, args) => {
                if n.trim_start_matches('!').starts_with("capi:") && !out.contains(n) {
                    out.push(n.clone());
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
    let Some(src) = crate::ccall::capi_stubs(&prims) else { return Ok(None) };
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
    let path = dir.join(format!("capi-{digest}.c"));
    if !path.is_file() {
        std::fs::write(&path, src).map_err(|e| format!("{}: {e}", path.display()))?;
    }
    // The wrappers pass array and state arguments (`MutableByteArray# s`) as 64-bit integers, which
    // a pointer parameter receives the same way on x86-64: newer compilers would make that an error.
    let mut flags = flags.to_vec();
    flags.extend(["-cc-option=-Wno-int-conversion".to_string(), "-cc-option=-Wno-incompatible-pointer-types".to_string()]);
    Ok(Some((path, flags)))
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
    use crate::tc::types::{subst_gen, Ty, ARROW};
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
            Ty::Forall(_, _, body) | Ty::Qual(_, body) => strip(env, body, depth - 1),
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
            Ty::Forall(_, _, body) | Ty::Qual(_, body) => is_fun(env, body, depth - 1),
            _ => {
                if let Some(e) = expand(env, t) {
                    return is_fun(env, &e, depth - 1);
                }
                let (head, args) = t.split_apps();
                let Ty::Con(c) = head else { return false };
                if c == ARROW {
                    return args.len() == 2;
                }
                let Some(info) = env.tycons.get(c) else { return false };
                let [con] = &info.cons[..] else { return false };
                let Some(dc) = env.datacons.get(con) else { return false };
                if !dc.newtype || args.len() != info.arity {
                    return false;
                }
                // The constructor's type is `field -> T ..`: its result, matched against this
                // application, gives each of its variables (a GADT-syntax newtype may order
                // them otherwise, `N :: a -> N b a`); any other result is not taken apart.
                let (h, fa) = dc.scheme.ty.split_apps();
                if !matches!(h, Ty::Con(a) if a == ARROW) || fa.len() != 2 {
                    return false;
                }
                let (rh, ra) = fa[1].split_apps();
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
                is_fun(env, &subst_gen(fa[0], &sub), depth - 1)
            }
        }
    }
    (&env.values)
        .into_iter()
        .filter(|(_, s)| !s.preds.is_empty() && strip(env, &s.ty, 16).is_some_and(|t| is_fun(env, &t, 16)))
        .map(|(n, _)| n.clone())
        .collect()
}

/// The parameters of each global function its type says are numbers (for the native back end's
/// workers; see `native::stg::NumericParams`): the dictionaries of its predicates come first,
/// then the arguments of its arrows. A rank-N or otherwise qualified inner type says nothing.
pub fn numeric_params(values: &crate::tc::env::EnvMap<crate::tc::types::Scheme>) -> crate::native::stg::NumericParams {
    use crate::native::stg::{NUM_CHAR, NUM_DOUBLE, NUM_INT};
    use crate::tc::types::{Ty, ARROW};
    let kind = |t: &Ty| match t {
        Ty::Con(c) => match c.as_str() {
            "GHC.Types.Int" | "GHC.Prim.Int#" | "GHC.Types.Word" | "GHC.Prim.Word#" => NUM_INT,
            "GHC.Types.Char" | "GHC.Prim.Char#" => NUM_CHAR,
            "GHC.Types.Double" | "GHC.Prim.Double#" => NUM_DOUBLE,
            _ => 0,
        },
        _ => 0,
    };
    fn is_mono_ty(t: &Ty) -> bool {
        match t {
            Ty::Con(_) => true,
            Ty::App(f, a) => is_mono_ty(f) && is_mono_ty(a),
            _ => false,
        }
    }
    let mut out = crate::native::stg::NumericParams::default();
    for (name, scheme) in values {
        if scheme.nvars == 0 && scheme.preds.is_empty() && is_mono_ty(&scheme.ty) {
            out.monomorphic_ret.insert(name.clone());
        }
        let mut params = vec![0u8; scheme.preds.len()];
        let mut t = &scheme.ty;
        loop {
            let (head, args) = t.split_apps();
            match (head, &args[..]) {
                (Ty::Con(c), [a, r]) if c == ARROW => {
                    params.push(kind(a));
                    t = r;
                }
                _ => break,
            }
        }
        if kind(t) != 0 && params.len() > scheme.preds.len() {
            out.results.insert(name.clone(), (params.len(), kind(t)));
        }
        if params.iter().any(|k| *k != 0) {
            out.params.insert(name.clone(), params);
        }
    }
    out
}

/// A package unit's native code: its objects (in the native cache) with their metadata, and the
/// signatures of its globals.
pub(crate) struct UnitCode {
    pub(crate) objs: Vec<PathBuf>,
    pub(crate) metas: Vec<crate::native::objcache::UnitMeta>,
    pub(crate) sigs: Vec<(String, crate::native::stg::GlobalSig)>,
    /// The object (chunk) of each global of `sigs`.
    pub(crate) chunk_of: Vec<u32>,
    /// A digest of its signatures file (the units above it were compiled against it).
    pub(crate) digest: String,
}

const UNIT_SIGS_MAGIC: &str = "hsc-unit-sigs 1";

/// The native code of the package units, in order: saved, or generated now (each against the
/// signatures of the units below it, its globals all callable from later units).
pub(crate) fn native_unit_code(
    units: &mut [NativeUnit],
    numeric: &crate::native::stg::NumericParams,
    strict_cons: &crate::fx::FxHashMap<String, Vec<bool>>,
) -> Result<Vec<UnitCode>, String> {
    let _t = timing::scope("unit code");
    let debug = std::env::var_os("HSC_DEBUG").is_some();
    let dir = crate::native::objcache::native_cache(debug).ok_or("no native cache directory")?;
    std::fs::create_dir_all(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    let prog = std::env::var_os("HSC_PROGRESS").is_some();
    let mut codes: Vec<UnitCode> = Vec::with_capacity(units.len());
    for i in 0..units.len() {
        let path = dir.join(format!("{}.sigs", units[i].key));
        let below_digests: Vec<&str> = units[i].below.iter().map(|&b| codes[b].digest.as_str()).collect();
        if let Some(code) = load_unit_code(&path, &dir, &below_digests) {
            codes.push(code);
            continue;
        }
        let t = std::time::Instant::now();
        let Some(core) = units[i].core.take() else {
            return Err(format!("the native code of a package unit is missing ({})", path.display()));
        };
        let mut imported: crate::fx::FxHashMap<String, crate::native::stg::GlobalSig> = crate::fx::FxHashMap::default();
        for &b in &units[i].below {
            for (name, sig) in &codes[b].sigs {
                imported.insert(name.clone(), sig.clone());
            }
        }
        let mut binds = core;
        let mut numeric = numeric.clone();
        numeric.strict_cons = strict_cons.clone();
        crate::native::lift::lambda_lift(&mut binds, &mut numeric);
        if crate::core::opt_level() > 0 {
            crate::core::simplify::evaluate_strict_callback_args(&mut binds, true);
        }
        crate::native::stg::collapse_case_chains(&mut binds);
        let scope = crate::native::stg::UnitScope { imported, open: true, own_modules: Default::default() };
        let lowered = crate::native::stg::Lowering::program_in(&binds, &numeric, Some(&scope));
        drop(scope);
        let info = crate::native::codegen::analyze_program_globals(&lowered);
        static SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let build = std::env::temp_dir().join(format!("hsc-unit-{}-{}", std::process::id(), SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed)));
        std::fs::create_dir_all(&build).map_err(|e| format!("{}: {e}", build.display()))?;
        let built = crate::native::objcache::build_unit_objects(&lowered, &info, &build, debug);
        let _ = std::fs::remove_dir_all(&build);
        let (objs, metas, _, _, chunks) = built?;
        let sigs = crate::native::codegen::publish(&lowered, &info);
        let mut chunk_of_global: crate::fx::FxHashMap<&str, u32> = crate::fx::FxHashMap::default();
        for (c, gis) in chunks.iter().enumerate() {
            for &gi in gis {
                chunk_of_global.insert(lowered.globals[gi as usize].name.as_str(), c as u32);
            }
        }
        let chunk_of: Vec<u32> = sigs.iter().map(|(n, _)| chunk_of_global.get(n.as_str()).copied().unwrap_or(0)).collect();
        let mut text = format!("{UNIT_SIGS_MAGIC}\nbelow");
        for d in &below_digests {
            text.push('\t');
            text.push_str(d);
        }
        text.push_str("\nobjs");
        for o in &objs {
            text.push('\t');
            text.push_str(&o.file_name().map(|f| f.to_string_lossy().to_string()).unwrap_or_default());
        }
        text.push('\n');
        for ((name, sig), c) in sigs.iter().zip(&chunk_of) {
            text.push_str(&format!("{c}\t{}\n", sig.encode(name)));
        }
        let tmp = path.with_extension(format!("tmp{}", std::process::id()));
        if std::fs::write(&tmp, &text).is_ok() && std::fs::rename(&tmp, &path).is_err() {
            let _ = std::fs::remove_file(&tmp);
        }
        if prog {
            eprintln!("  native unit {} ({} globals): {:.3}s", units[i].names.first().map_or("", |n| n.as_str()), binds.len(), t.elapsed().as_secs_f64());
        }
        codes.push(UnitCode { objs, metas, sigs, chunk_of, digest: md5_hex(text.as_bytes()) });
    }
    Ok(codes)
}

/// A unit's saved native code, when it is complete and was compiled against the units below it
/// as they are now.
fn load_unit_code(path: &Path, dir: &Path, below: &[&str]) -> Option<UnitCode> {
    let text = std::fs::read_to_string(path).ok()?;
    let mut lines = text.lines();
    if lines.next()? != UNIT_SIGS_MAGIC {
        return None;
    }
    let saved_below: Vec<&str> = lines.next()?.strip_prefix("below")?.split('\t').filter(|s| !s.is_empty()).collect();
    if saved_below != below {
        return None;
    }
    let mut objs = Vec::new();
    let mut metas = Vec::new();
    for f in lines.next()?.strip_prefix("objs")?.split('\t').filter(|s| !s.is_empty()) {
        let obj = dir.join(f);
        metas.push(crate::native::objcache::cached_chunk(&obj)?);
        objs.push(obj);
    }
    let mut sigs = Vec::new();
    let mut chunk_of = Vec::new();
    for line in lines {
        let (c, rest) = line.split_once('\t')?;
        let c: u32 = c.parse().ok()?;
        if c as usize >= objs.len().max(1) {
            return None;
        }
        sigs.push(crate::native::stg::GlobalSig::decode(rest)?);
        chunk_of.push(c);
    }
    Some(UnitCode { objs, metas, sigs, chunk_of, digest: md5_hex(text.as_bytes()) })
}

/// As `write_native`, with the C sources of the program's packages compiled and linked in.
pub fn write_native_with(out: &str, binds: &[crate::core::TopBind], c_sources: &[(PathBuf, Vec<String>)], numeric: &crate::native::stg::NumericParams) -> Result<(), String> {
    write_native_units(out, binds, c_sources, numeric, None)
}

/// As `write_native_with`; with `units`, the package units' code is compiled apart (or was
/// saved) and only the program's own modules (`home`) are lowered, against their signatures.
pub(crate) fn write_native_units(
    out: &str,
    binds: &[crate::core::TopBind],
    c_sources: &[(PathBuf, Vec<String>)],
    numeric: &crate::native::stg::NumericParams,
    units: Option<(&mut [NativeUnit], &[String])>,
) -> Result<(), String> {
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let runtime = exe.parent().map(|d| d.join("libhsc.a")).unwrap_or_default();
    if !runtime.is_file() {
        return Err(format!("runtime library not found: {}", runtime.display()));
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
    let t = std::time::Instant::now();
    // Before `reachable` drops the constructor wrappers that were inlined everywhere.
    let strict_cons = crate::core::simplify::extract_strict_cons(&binds);
    let single_object = std::env::var_os("HSC_ALLOC_SITES").is_some() || std::env::var_os("HSC_NO_PER_UNIT").is_some();
    // Compiled apart: the package units' code, saved or generated now; the program's own
    // bindings are lowered against their signatures, and the units they reach are linked.
    let mut prebuilt: Vec<(PathBuf, crate::native::objcache::UnitMeta)> = Vec::new();
    let mut scope: Option<crate::native::stg::UnitScope> = None;
    if let Some((units, home)) = units.filter(|_| !single_object) {
        match native_unit_code(units, numeric, &strict_cons) {
            Ok(codes) => {
                let t_link = std::time::Instant::now();
                // Each global's unit and place in its signatures; each chunk's globals.
                let mut owner: crate::fx::FxHashMap<&str, (usize, usize)> = crate::fx::FxHashMap::default();
                let mut chunk_globals: Vec<Vec<Vec<usize>>> = Vec::with_capacity(codes.len());
                for (u, code) in codes.iter().enumerate() {
                    let mut per: Vec<Vec<usize>> = vec![Vec::new(); code.objs.len()];
                    for (k, (name, _)) in code.sigs.iter().enumerate() {
                        owner.insert(name.as_str(), (u, k));
                        if let Some(c) = per.get_mut(code.chunk_of[k] as usize) {
                            c.push(k);
                        }
                    }
                    chunk_globals.push(per);
                }
                binds.retain(|b| !owner.contains_key(b.name.as_str()));
                let own = crate::native::reachable(std::mem::take(&mut binds), &roots);
                // The chunks the program reaches: those of the globals it mentions, and of the
                // globals their code mentions.
                let mut linked: Vec<Vec<bool>> = codes.iter().map(|c| vec![false; c.objs.len()]).collect();
                let mut work: Vec<(usize, usize)> = Vec::new();
                let reach = |name: &str, linked: &mut Vec<Vec<bool>>, work: &mut Vec<(usize, usize)>| {
                    if let Some(&(u, k)) = owner.get(name) {
                        let c = codes[u].chunk_of[k] as usize;
                        if c < linked[u].len() && !linked[u][c] {
                            linked[u][c] = true;
                            work.push((u, c));
                        }
                    }
                };
                for b in &own {
                    let mut ms = Vec::new();
                    crate::native::mentions(&b.body, &mut ms);
                    for m in ms {
                        reach(m, &mut linked, &mut work);
                    }
                }
                for r in roots.iter().copied() {
                    reach(r, &mut linked, &mut work);
                }
                while let Some((u, c)) = work.pop() {
                    for &k in &chunk_globals[u][c] {
                        for r in &codes[u].sigs[k].1.refs {
                            reach(r, &mut linked, &mut work);
                        }
                    }
                }
                if std::env::var_os("HSC_PROGRESS").is_some() {
                    let total: usize = linked.iter().map(Vec::len).sum();
                    let used: usize = linked.iter().map(|l| l.iter().filter(|x| **x).count()).sum();
                    let globals: usize = codes.iter().map(|c| c.sigs.len()).sum();
                    let used_globals: usize = codes.iter().enumerate().map(|(u, c)| c.chunk_of.iter().filter(|&&k| linked[u][k as usize]).count()).sum();
                    eprintln!("  link: {used} of {total} chunks, {used_globals} of {globals} globals");
                }
                let mut imported: crate::fx::FxHashMap<String, crate::native::stg::GlobalSig> = crate::fx::FxHashMap::default();
                for (u, code) in codes.into_iter().enumerate() {
                    for ((name, sig), c) in code.sigs.into_iter().zip(&code.chunk_of) {
                        if linked[u][*c as usize] {
                            imported.insert(name, sig);
                        }
                    }
                    for (c, (obj, meta)) in code.objs.into_iter().zip(code.metas).enumerate() {
                        if linked[u][c] {
                            prebuilt.push((obj, meta));
                        }
                    }
                }
                scope = Some(crate::native::stg::UnitScope { imported, open: false, own_modules: home.iter().cloned().collect() });
                binds = own;
                timing::add("unit link", t_link);
            }
            Err(e) => {
                if std::env::var_os("HSC_DEBUG_CACHE").is_some() {
                    eprintln!("hsc: {e}; the program is compiled whole");
                }
            }
        }
    }
    let mut binds = if scope.is_some() { binds } else { crate::native::reachable(binds, &roots) };
    let mut numeric = numeric.clone();
    crate::native::lift::lambda_lift(&mut binds, &mut numeric);
    if crate::core::opt_level() > 0 {
        crate::core::simplify::evaluate_strict_callback_args(&mut binds, false);
    }
    crate::native::stg::collapse_case_chains(&mut binds);
    numeric.strict_cons = strict_cons;
    let prog = crate::native::stg::Lowering::program_in(&binds, &numeric, scope.as_ref());
    drop(scope);
    let monolithic = single_object || prog.index.len() != prog.globals.len();
    let run = |args: &[&str]| -> Result<(), String> {
        let st = std::process::Command::new("gcc").args(args).status().map_err(|e| format!("gcc: {e}"))?;
        if st.success() { Ok(()) } else { Err(format!("gcc {} failed", args.join(" "))) }
    };
    let prog_objs: Result<Vec<PathBuf>, String> = if monolithic {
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
        let res = crate::native::objcache::build_objects(&prog, &dir, debug, prebuilt).map(|(objs, _, _)| objs);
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
    };
    let result = prog_objs.and_then(|objs| {
        let t_link = std::time::Instant::now();
        let r = (|| {
            let t_c = std::time::Instant::now();
            let c_objs = compile_c_sources(c_sources, &dir)?;
            timing::add("link: C sources", t_c);
            let c_objs: Vec<String> = c_objs.iter().map(|p| p.display().to_string()).collect();
            let obj_strs: Vec<String> = objs.iter().map(|p| p.display().to_string()).collect();
            let r = runtime.display().to_string();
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
            let mut deferred_libs: Vec<&str> = Vec::new();
            for item in &c_objs {
                if matches!(item.as_str(), "-lstdc++" | "-lc++") {
                    deferred_libs.push(item.as_str());
                } else {
                    args.push(item.as_str());
                }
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
                } else if !item.starts_with('-') {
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
                args.extend_from_slice(&["-rdynamic", "-Wl,--exclude-libs,libhsc.a"]);
            } else if let Some(ref flag) = dyn_list_flag {
                args.push(flag.as_str());
            }
            args.extend_from_slice(&[
                "-Wl,--gc-sections",
                "-Wl,--as-needed",
                "-o",
                out,
            ]);
            if !debug {
                args.push("-s");
            }
            args.extend_from_slice(&["-lpthread", "-ldl", "-lm", "-lgcc_s"]);
            args.extend(deferred_libs);
            run(&args)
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
