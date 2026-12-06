//! Direct in-process GHC/hsc `package.conf.d` database reader, writer, and registrar.
//!
//! Matches `crates/hsc/src/pkg.rs` format with `${pkgroot}` substitution, `reexported-modules`,
//! and `flock`-protected concurrent registration so CHURCH avoids spawning `hsc-pkg` 150+ times.

use crate::syntax::version::Version;
use std::collections::HashSet;
use std::fs::{File, OpenOptions};
use std::os::unix::io::AsRawFd;
use std::path::{Path, PathBuf};

/// An installed package record in a `package.conf.d` directory.
#[derive(Clone, Debug, Default)]
pub struct InstalledPackage {
    pub fields: Vec<(String, String)>,
}

impl InstalledPackage {
    pub fn get(&self, name: &str) -> Option<&str> {
        self.fields
            .iter()
            .find(|(n, _)| n.eq_ignore_ascii_case(name))
            .map(|(_, v)| v.trim())
    }

    pub fn list(&self, name: &str) -> Vec<String> {
        self.get(name).map(split_list).unwrap_or_default()
    }

    pub fn id(&self) -> String {
        self.get("id")
            .or_else(|| self.get("key"))
            .unwrap_or("")
            .to_string()
    }

    pub fn name(&self) -> String {
        self.get("name").unwrap_or("").to_string()
    }

    pub fn version_str(&self) -> String {
        self.get("version").unwrap_or("").to_string()
    }

    pub fn version(&self) -> Option<Version> {
        Version::parse(&self.version_str()).ok()
    }

    pub fn is_exposed(&self) -> bool {
        self.get("exposed")
            .is_none_or(|e| e.eq_ignore_ascii_case("true"))
    }

    pub fn depends(&self) -> Vec<String> {
        self.list("depends")
    }

    pub fn set(&mut self, name: &str, value: impl Into<String>) {
        let value = value.into();
        match self
            .fields
            .iter_mut()
            .find(|(n, _)| n.eq_ignore_ascii_case(name))
        {
            Some(f) => f.1 = value,
            None => self.fields.push((name.to_string(), value)),
        }
    }

    pub fn render(&self) -> String {
        let mut out = String::new();
        for (n, v) in &self.fields {
            let v = v.trim();
            if v.contains('\n') {
                out.push_str(&format!("{n}:\n"));
                for line in v.lines() {
                    out.push_str(&format!("    {}\n", line.trim()));
                }
            } else {
                out.push_str(&format!("{n}: {v}\n"));
            }
        }
        out
    }

    pub fn expand_pkgroot(&mut self, root: &Path) {
        let r = root.display().to_string();
        for (_, v) in self.fields.iter_mut() {
            if v.contains("${pkgroot}") {
                *v = v.replace("${pkgroot}", &r);
            }
        }
    }
}

/// Parses one or more `.conf` entries separated by `---`.
pub fn parse_conf(text: &str) -> Result<Vec<InstalledPackage>, String> {
    let mut out = Vec::new();
    let mut cur = InstalledPackage::default();
    for (lineno, line) in text.lines().enumerate() {
        if line.trim() == "---" {
            if !cur.fields.is_empty() {
                out.push(std::mem::take(&mut cur));
            }
            continue;
        }
        if line.trim().is_empty() {
            continue;
        }
        if line.starts_with(' ') || line.starts_with('\t') {
            match cur.fields.last_mut() {
                Some((_, v)) => {
                    v.push('\n');
                    v.push_str(line.trim());
                }
                None => return Err(format!("line {}: continuation without field", lineno + 1)),
            }
            continue;
        }
        let Some((name, value)) = line.split_once(':') else {
            return Err(format!("line {}: expected `field: value`", lineno + 1));
        };
        cur.fields
            .push((name.trim().to_string(), value.trim().to_string()));
    }
    if !cur.fields.is_empty() {
        out.push(cur);
    }
    Ok(out)
}

pub fn split_list(v: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut chars = v.chars().peekable();
    let mut word = String::new();
    while let Some(c) = chars.next() {
        match c {
            '"' => {
                while let Some(d) = chars.next() {
                    match d {
                        '"' => break,
                        '\\' => {
                            if let Some(e) = chars.next() {
                                word.push(match e {
                                    'n' => '\n',
                                    't' => '\t',
                                    other => other,
                                });
                            }
                        }
                        other => word.push(other),
                    }
                }
            }
            ',' => {
                if !word.is_empty() {
                    out.push(std::mem::take(&mut word));
                }
            }
            c if c.is_whitespace() => {
                if !word.is_empty() {
                    out.push(std::mem::take(&mut word));
                }
            }
            c => word.push(c),
        }
    }
    if !word.is_empty() {
        out.push(word);
    }
    out
}

/// Advisory file lock using `flock(2)`.
pub struct FileLock {
    _file: File,
}

impl FileLock {
    pub fn exclusive(lock_path: &Path) -> Result<Self, String> {
        if let Some(parent) = lock_path.parent() {
            std::fs::create_dir_all(parent)
                .map_err(|e| format!("{}: {e}", parent.display()))?;
        }
        let file = OpenOptions::new()
            .create(true)
            .read(true)
            .write(true)
            .open(lock_path)
            .map_err(|e| format!("{}: {e}", lock_path.display()))?;
        // SAFETY: `file.as_raw_fd()` is a valid open file descriptor.
        let rc = unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX) };
        if rc != 0 {
            return Err(format!(
                "flock({}) failed: {}",
                lock_path.display(),
                std::io::Error::last_os_error()
            ));
        }
        Ok(Self { _file: file })
    }
}

impl Drop for FileLock {
    fn drop(&mut self) {
        // SAFETY: `_file` is still open and valid until after `drop` returns.
        unsafe {
            libc::flock(self._file.as_raw_fd(), libc::LOCK_UN);
        }
    }
}

/// A `package.conf.d` database.
#[derive(Clone, Debug)]
pub struct PackageDb {
    pub path: PathBuf,
    pub packages: Vec<InstalledPackage>,
}

impl PackageDb {
    pub fn load(path: &Path) -> Result<Self, String> {
        let mut packages = Vec::new();
        if path.is_dir() {
            let mut files: Vec<PathBuf> = std::fs::read_dir(path)
                .map_err(|e| format!("{}: {e}", path.display()))?
                .filter_map(|e| e.ok().map(|e| e.path()))
                .filter(|p| p.extension().is_some_and(|x| x == "conf"))
                .collect();
            files.sort();
            for f in files {
                let text = std::fs::read_to_string(&f)
                    .map_err(|e| format!("{}: {e}", f.display()))?;
                packages.extend(parse_conf(&text).map_err(|e| format!("{}: {e}", f.display()))?);
            }
        } else if path.is_file() {
            let text = std::fs::read_to_string(path)
                .map_err(|e| format!("{}: {e}", path.display()))?;
            if text.trim() != "[]" {
                packages = parse_conf(&text).map_err(|e| format!("{}: {e}", path.display()))?;
            }
        }
        let root = path.parent().map(Path::to_path_buf).unwrap_or_default();
        for p in &mut packages {
            p.expand_pkgroot(&root);
        }
        Ok(Self {
            path: path.to_path_buf(),
            packages,
        })
    }

    pub fn ensure_dir(path: &Path) -> Result<(), String> {
        std::fs::create_dir_all(path).map_err(|e| format!("{}: {e}", path.display()))
    }

    /// Atomically writes `<unit-id>.conf` into `db_dir` under a lock (without mutating `${pkgroot}`).
    pub fn register_atomic(db_dir: &Path, pkg: &InstalledPackage) -> Result<(), String> {
        Self::ensure_dir(db_dir)?;
        let id = pkg.id();
        if id.is_empty() {
            return Err("cannot register package with empty id".into());
        }
        let _lock = FileLock::exclusive(&db_dir.join(".db.lock"))?;
        let final_path = db_dir.join(format!("{id}.conf"));
        let tmp_path = db_dir.join(format!(".{id}.conf.tmp.{}", std::process::id()));
        std::fs::write(&tmp_path, pkg.render())
            .map_err(|e| format!("{}: {e}", tmp_path.display()))?;
        std::fs::rename(&tmp_path, &final_path)
            .map_err(|e| format!("{}: {e}", final_path.display()))?;
        Ok(())
    }

    pub fn has_unit(db_dir: &Path, unit_id: &str) -> bool {
        db_dir.join(format!("{unit_id}.conf")).is_file()
    }
}

/// Ordered stack of package databases (later DBs shadow earlier ones).
#[derive(Clone, Debug, Default)]
pub struct PackageStack {
    pub dbs: Vec<PackageDb>,
}

impl PackageStack {
    pub fn load(paths: &[PathBuf]) -> Result<Self, String> {
        let mut dbs = Vec::new();
        for p in paths {
            if p.exists() {
                dbs.push(PackageDb::load(p)?);
            }
        }
        Ok(Self { dbs })
    }

    pub fn by_id(&self, id: &str) -> Option<&InstalledPackage> {
        self.dbs
            .iter()
            .rev()
            .flat_map(|d| d.packages.iter())
            .find(|p| p.id() == id)
    }

    pub fn by_name(&self, name: &str) -> Vec<&InstalledPackage> {
        let mut found: Vec<&InstalledPackage> = self
            .dbs
            .iter()
            .flat_map(|d| d.packages.iter())
            .filter(|p| p.name() == name && p.get("package-name").is_none())
            .collect();
        // Also match sublibraries if no main package matches? No, main packages don't have package-name
        // or have package-name == name without library-name.
        if found.is_empty() {
            found = self
                .dbs
                .iter()
                .flat_map(|d| d.packages.iter())
                .filter(|p| p.name() == name)
                .collect();
        }
        found
    }

    pub fn all_packages(&self) -> impl Iterator<Item = &InstalledPackage> {
        self.dbs.iter().flat_map(|d| d.packages.iter())
    }

    pub fn closure(&self, roots: &[String]) -> Result<Vec<InstalledPackage>, String> {
        let mut out = Vec::new();
        let mut seen = HashSet::new();
        fn visit(
            stack: &PackageStack,
            id: &str,
            seen: &mut HashSet<String>,
            out: &mut Vec<InstalledPackage>,
        ) -> Result<(), String> {
            if !seen.insert(id.to_string()) {
                return Ok(());
            }
            let p = stack
                .by_id(id)
                .ok_or_else(|| format!("package id `{id}` not found in package databases"))?
                .clone();
            for dep in p.depends() {
                visit(stack, &dep, seen, out)?;
            }
            out.push(p);
            Ok(())
        }
        for r in roots {
            visit(self, r, &mut seen, &mut out)?;
        }
        Ok(out)
    }
}

/// Quotes a path or string for GHC `.conf` fields if it contains whitespace or special chars.
pub fn quote_conf_item(s: &str) -> String {
    if s.is_empty()
        || s.chars()
            .any(|c| c.is_whitespace() || c == ',' || c == '"' || c == '\\')
    {
        let mut out = String::from("\"");
        for c in s.chars() {
            match c {
                '"' => out.push_str("\\\""),
                '\\' => out.push_str("\\\\"),
                _ => out.push(c),
            }
        }
        out.push('"');
        out
    } else {
        s.to_string()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn roundtrip_pkg_conf() {
        let mut pkg = InstalledPackage::default();
        pkg.set("name", "foo");
        pkg.set("version", "1.2.3");
        pkg.set("id", "foo-1.2.3-deadbeef");
        pkg.set("key", "foo-1.2.3-deadbeef");
        pkg.set("exposed", "True");
        pkg.set("exposed-modules", "Foo.Bar, Foo.Baz from dep-1.0:Dep.Baz");
        pkg.set("import-dirs", "${pkgroot}/../foo-1.2.3-deadbeef/lib");
        pkg.set("depends", "base-4.21.0.0");

        let rendered = pkg.render();
        let parsed = parse_conf(&rendered).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].name(), "foo");
        assert_eq!(parsed[0].id(), "foo-1.2.3-deadbeef");
        assert_eq!(parsed[0].depends(), vec!["base-4.21.0.0"]);
    }
}
