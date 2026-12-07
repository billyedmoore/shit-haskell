//! Hackage `01-index.tar` incremental updates, chronological metadata revision replay,
//! `preferred-versions`, and compact binary index cache (`01-index.church-idx`).

use crate::config::ChurchDirs;
use crate::hackage::security::{
    parse_package_json, parse_rfc3339_utc, sha256_file, SnapshotSigned, TimestampSigned, TufSigned,
};
use crate::pkgdb::FileLock;
use crate::syntax::version::{Version, VersionRange};
use flate2::read::GzDecoder;
use std::collections::BTreeMap;
use std::fs::{File, OpenOptions};
use std::io::{BufReader, BufWriter, Read, Seek, SeekFrom, Write};
use std::os::unix::fs::FileExt;
use std::path::{Path, PathBuf};
use tar::Archive;

pub const HACKAGE_URL: &str = "https://hackage.haskell.org";
const CACHE_MAGIC: &[u8; 8] = b"CHIDX002";

#[derive(Clone, Debug)]
pub struct CabalRevision {
    pub mtime: u64,
    pub offset: u64,
    pub len: u32,
}

#[derive(Clone, Debug)]
pub struct VersionIndexEntry {
    pub version: Version,
    /// Chronological list of `.cabal` revisions in `01-index.tar` (last entry <= index-state wins).
    pub revisions: Vec<CabalRevision>,
    pub tarball_sha256: Option<String>,
    pub tarball_len: u64,
}

impl VersionIndexEntry {
    pub fn active_revision(&self, index_state: Option<u64>) -> Option<&CabalRevision> {
        let cutoff = index_state.unwrap_or(u64::MAX);
        self.revisions.iter().rev().find(|r| r.mtime <= cutoff)
    }
}

#[derive(Clone, Debug, Default)]
pub struct PackageIndexEntry {
    pub preferred_versions: Option<String>,
    pub versions: Vec<VersionIndexEntry>,
}

/// In-memory Hackage index backed by `01-index.tar` for zero-decompression `pread` `.cabal` reads.
#[derive(Debug)]
pub struct HackageIndex {
    pub tar_path: PathBuf,
    tar_file: File,
    pub tar_len: u64,
    pub packages: BTreeMap<String, PackageIndexEntry>,
    pub index_state: Option<u64>,
}

impl HackageIndex {
    /// Opens the Hackage index, automatically building/rebuilding `01-index.church-idx` if missing
    /// or stale. Falls back read-only to `~/.cabal/packages/hackage.haskell.org/01-index.tar` if
    /// `reuse_cabal_packages` is enabled and CHURCH's own index hasn't been fetched yet.
    pub fn open(
        dirs: &ChurchDirs,
        reuse_cabal_packages: bool,
        index_state_str: Option<&str>,
    ) -> Result<Self, String> {
        let own_tar = dirs.hackage_dir.join("01-index.tar");
        let (tar_path, cache_path) = if own_tar.is_file() {
            (own_tar, dirs.hackage_dir.join("01-index.church-idx"))
        } else if reuse_cabal_packages && dirs.legacy_cabal_pkg_dir.join("01-index.tar").is_file() {
            std::fs::create_dir_all(&dirs.hackage_dir)
                .map_err(|e| format!("{}: {e}", dirs.hackage_dir.display()))?;
            (
                dirs.legacy_cabal_pkg_dir.join("01-index.tar"),
                dirs.hackage_dir.join("01-index.cabal-reuse.church-idx"),
            )
        } else {
            return Err(
                "Hackage index not found; run `church update` (or `cabal update`) first".into(),
            );
        };

        let index_state = match index_state_str {
            Some(s) => Some(
                parse_rfc3339_utc(s)
                    .ok_or_else(|| format!("invalid index-state timestamp `{s}`"))?,
            ),
            None => None,
        };

        let tar_meta = std::fs::metadata(&tar_path)
            .map_err(|e| format!("{}: {e}", tar_path.display()))?;
        let tar_len = tar_meta.len();

        let packages = if let Ok(cached) = load_binary_cache(&cache_path, tar_len) {
            cached
        } else {
            let built = build_index_from_tar(&tar_path)?;
            let _ = save_binary_cache(&cache_path, tar_len, &built);
            built
        };

        let tar_file =
            File::open(&tar_path).map_err(|e| format!("{}: {e}", tar_path.display()))?;
        Ok(Self {
            tar_path,
            tar_file,
            tar_len,
            packages,
            index_state,
        })
    }

    pub fn package(&self, name: &str) -> Option<&PackageIndexEntry> {
        self.packages.get(name)
    }

    pub fn versions_of(&self, name: &str) -> Vec<&VersionIndexEntry> {
        let Some(pkg) = self.packages.get(name) else {
            return Vec::new();
        };
        pkg.versions
            .iter()
            .filter(|v| v.active_revision(self.index_state).is_some())
            .collect()
    }

    pub fn version_entry(&self, name: &str, ver: &Version) -> Option<&VersionIndexEntry> {
        self.packages
            .get(name)?
            .versions
            .iter()
            .find(|v| &v.version == ver && v.active_revision(self.index_state).is_some())
    }

    /// Reads the active (possibly trustee-revised) `.cabal` file text directly from `01-index.tar`
    /// via a single `pread` syscall.
    pub fn read_cabal_bytes(&self, name: &str, ver: &Version) -> Result<Vec<u8>, String> {
        let entry = self
            .version_entry(name, ver)
            .ok_or_else(|| format!("package {name}-{ver} not found in Hackage index"))?;
        let rev = entry
            .active_revision(self.index_state)
            .ok_or_else(|| format!("no revision for {name}-{ver} at requested index-state"))?;
        let mut buf = vec![0u8; rev.len as usize];
        self.tar_file
            .read_exact_at(&mut buf, rev.offset)
            .map_err(|e| format!("failed to read {name}-{ver}.cabal from index tar: {e}"))?;
        Ok(buf)
    }

    pub fn read_cabal_string(&self, name: &str, ver: &Version) -> Result<String, String> {
        let bytes = self.read_cabal_bytes(name, ver)?;
        Ok(String::from_utf8_lossy(&bytes).into_owned())
    }

    /// Parses the `preferred-versions` range for `name`, if any.
    pub fn preferred_range(&self, name: &str) -> Option<VersionRange> {
        let raw = self.packages.get(name)?.preferred_versions.as_deref()?;
        // Format: `<pkg> <range>` (possibly multiple lines, we combine with `&&`).
        let mut combined: Option<VersionRange> = None;
        for line in raw.lines() {
            let line = line.trim();
            if line.is_empty() || line.starts_with("--") {
                continue;
            }
            let rest = if line.len() >= name.len()
                && line[..name.len()].eq_ignore_ascii_case(name)
                && line[name.len()..]
                    .chars()
                    .next()
                    .is_none_or(|c| !c.is_ascii_alphanumeric() && c != '-')
            {
                line[name.len()..].trim()
            } else {
                line
            };
            if rest.is_empty() {
                continue;
            }
            if let Ok(r) = VersionRange::parse(rest) {
                combined = Some(match combined {
                    None => r,
                    Some(prev) => VersionRange::And(Box::new(prev), Box::new(r)),
                });
            }
        }
        combined
    }

    /// Returns the latest version matching `preferred-versions` (or the latest version overall
    /// if no `preferred-versions` constraint exists or matches).
    pub fn latest_preferred_version(&self, name: &str) -> Option<Version> {
        let versions = self.versions_of(name);
        if versions.is_empty() {
            return None;
        }
        if let Some(pref) = self.preferred_range(name) {
            if let Some(ve) = versions.iter().rev().find(|v| pref.matches(&v.version)) {
                return Some(ve.version.clone());
            }
        }
        versions.last().map(|v| v.version.clone())
    }
}

/// Fetches or incrementally updates Hackage TUF metadata + `01-index.tar` and rebuilds
/// `01-index.church-idx`.
pub fn update_hackage_index(dirs: &ChurchDirs, verbose: u8) -> Result<(), String> {
    std::fs::create_dir_all(&dirs.hackage_dir)
        .map_err(|e| format!("{}: {e}", dirs.hackage_dir.display()))?;
    let _lock = FileLock::exclusive(&dirs.hackage_dir.join(".update.lock"))?;

    let agent = ureq::AgentBuilder::new()
        .timeout_connect(std::time::Duration::from_secs(30))
        .timeout_read(std::time::Duration::from_secs(120))
        .user_agent(&format!("church/{}", crate::config::CHURCH_VERSION))
        .build();

    if verbose > 0 {
        eprintln!("Downloading the latest package list from hackage.haskell.org");
    }

    // 1. Fetch timestamp.json
    let ts_bytes = http_get_bytes(&agent, &format!("{HACKAGE_URL}/timestamp.json"))?;
    let ts: TufSigned<TimestampSigned> = serde_json::from_slice(&ts_bytes)
        .map_err(|e| format!("invalid timestamp.json: {e}"))?;
    std::fs::write(dirs.hackage_dir.join("timestamp.json"), &ts_bytes)
        .map_err(|e| format!("write timestamp.json: {e}"))?;

    // Best-effort mirrors.json & root.json
    if let Ok(m) = http_get_bytes(&agent, &format!("{HACKAGE_URL}/mirrors.json")) {
        let _ = std::fs::write(dirs.hackage_dir.join("mirrors.json"), &m);
    }
    if !dirs.hackage_dir.join("root.json").is_file() {
        if let Ok(r) = http_get_bytes(&agent, &format!("{HACKAGE_URL}/root.json")) {
            let _ = std::fs::write(dirs.hackage_dir.join("root.json"), &r);
        }
    }

    // 2. Fetch snapshot.json
    let snap_bytes = http_get_bytes(&agent, &format!("{HACKAGE_URL}/snapshot.json"))?;
    if let Some(expected_snap) = ts.signed.meta.get("<repo>/snapshot.json") {
        let actual_sha = crate::hackage::security::sha256_bytes(&snap_bytes);
        if let Some(exp_sha) = expected_snap.sha256() {
            if actual_sha != exp_sha {
                return Err(format!(
                    "snapshot.json sha256 mismatch: expected {exp_sha}, got {actual_sha}"
                ));
            }
        }
    }
    let snap: TufSigned<SnapshotSigned> = serde_json::from_slice(&snap_bytes)
        .map_err(|e| format!("invalid snapshot.json: {e}"))?;
    std::fs::write(dirs.hackage_dir.join("snapshot.json"), &snap_bytes)
        .map_err(|e| format!("write snapshot.json: {e}"))?;

    let tar_meta = snap
        .signed
        .meta
        .get("<repo>/01-index.tar")
        .ok_or("snapshot.json missing <repo>/01-index.tar")?;
    let tar_gz_meta = snap.signed.meta.get("<repo>/01-index.tar.gz");

    let tar_path = dirs.hackage_dir.join("01-index.tar");
    let cache_path = dirs.hackage_dir.join("01-index.church-idx");
    let stamp_path = dirs.hackage_dir.join("01-index.sha256");

    // Fast path: already up to date
    if tar_path.is_file() {
        if let (Ok(saved_sha), Ok(meta)) = (
            std::fs::read_to_string(&stamp_path),
            std::fs::metadata(&tar_path),
        ) {
            if meta.len() == tar_meta.length
                && tar_meta.sha256() == Some(saved_sha.trim())
            {
                if !cache_path.is_file() {
                    let built = build_index_from_tar(&tar_path)?;
                    save_binary_cache(&cache_path, tar_meta.length, &built)?;
                }
                if verbose > 0 {
                    eprintln!("Package list of hackage.haskell.org is up to date.");
                }
                return Ok(());
            }
        }
    }

    // Attempt incremental HTTP Range update if we already have an older 01-index.tar
    let mut updated = false;
    if tar_path.is_file() {
        if let Ok(local_len) = std::fs::metadata(&tar_path).map(|m| m.len()) {
            // Trim trailing zero EOF blocks (multiple of 512) so we can append new tar entries
            let prefix_len = trim_tar_eof_offset(&tar_path, local_len);
            if prefix_len > 0 && prefix_len < tar_meta.length {
                if verbose > 1 {
                    eprintln!(
                        "Attempting incremental index update ({} -> {} bytes)...",
                        prefix_len, tar_meta.length
                    );
                }
                if let Ok(resp) = agent
                    .get(&format!("{HACKAGE_URL}/01-index.tar"))
                    .set("Range", &format!("bytes={prefix_len}-"))
                    .call()
                {
                    if resp.status() == 206 {
                        if let Ok(mut f) = OpenOptions::new().write(true).open(&tar_path) {
                            let _ = f.set_len(prefix_len);
                            let _ = f.seek(SeekFrom::End(0));
                            let mut reader = resp.into_reader();
                            if std::io::copy(&mut reader, &mut f).is_ok() {
                                let _ = f.flush();
                                drop(f);
                                if let Ok((sha, len)) = sha256_file(&tar_path) {
                                    if len == tar_meta.length && tar_meta.sha256() == Some(sha.as_str()) {
                                        let _ = std::fs::write(&stamp_path, &sha);
                                        updated = true;
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    // Fallback: download full 01-index.tar.gz and decompress
    if !updated {
        let gz_tmp = dirs.hackage_dir.join("01-index.tar.gz.part");
        let tar_tmp = dirs.hackage_dir.join("01-index.tar.part");
        if verbose > 0 {
            eprintln!("Fetching 01-index.tar.gz from hackage.haskell.org...");
        }
        let resp = agent
            .get(&format!("{HACKAGE_URL}/01-index.tar.gz"))
            .call()
            .map_err(|e| format!("failed to fetch 01-index.tar.gz: {e}"))?;
        {
            let mut out = BufWriter::new(
                File::create(&gz_tmp).map_err(|e| format!("{}: {e}", gz_tmp.display()))?,
            );
            let mut reader = resp.into_reader();
            std::io::copy(&mut reader, &mut out)
                .map_err(|e| format!("downloading 01-index.tar.gz: {e}"))?;
            out.flush().map_err(|e| format!("flush: {e}"))?;
        }
        if let Some(gz_meta) = tar_gz_meta {
            let (gz_sha, gz_len) = sha256_file(&gz_tmp)?;
            if gz_len != gz_meta.length || gz_meta.sha256().is_some_and(|e| e != gz_sha) {
                let _ = std::fs::remove_file(&gz_tmp);
                return Err(format!(
                    "01-index.tar.gz verification failed (len {gz_len} vs {}, sha {gz_sha})",
                    gz_meta.length
                ));
            }
        }
        if verbose > 0 {
            eprintln!("Decompressing 01-index.tar.gz...");
        }
        {
            let gz_file = BufReader::new(
                File::open(&gz_tmp).map_err(|e| format!("{}: {e}", gz_tmp.display()))?,
            );
            let mut dec = GzDecoder::new(gz_file);
            let mut out = BufWriter::new(
                File::create(&tar_tmp).map_err(|e| format!("{}: {e}", tar_tmp.display()))?,
            );
            std::io::copy(&mut dec, &mut out)
                .map_err(|e| format!("decompressing 01-index.tar.gz: {e}"))?;
            out.flush().map_err(|e| format!("flush: {e}"))?;
        }
        let _ = std::fs::remove_file(&gz_tmp);
        let (tar_sha, actual_len) = sha256_file(&tar_tmp)?;
        if actual_len != tar_meta.length || tar_meta.sha256().is_some_and(|e| e != tar_sha) {
            let _ = std::fs::remove_file(&tar_tmp);
            return Err(format!(
                "01-index.tar verification failed (len {actual_len} vs {}, sha {tar_sha})",
                tar_meta.length
            ));
        }
        std::fs::rename(&tar_tmp, &tar_path)
            .map_err(|e| format!("rename 01-index.tar: {e}"))?;
        let _ = std::fs::write(&stamp_path, &tar_sha);
    }

    if verbose > 0 {
        eprintln!("Building binary index cache...");
    }
    let built = build_index_from_tar(&tar_path)?;
    save_binary_cache(&cache_path, tar_meta.length, &built)?;
    if verbose > 0 {
        eprintln!(
            "Updated Hackage index ({} packages).",
            built.len()
        );
    }
    Ok(())
}

fn http_get_bytes(agent: &ureq::Agent, url: &str) -> Result<Vec<u8>, String> {
    let resp = agent
        .get(url)
        .call()
        .map_err(|e| format!("HTTP GET {url} failed: {e}"))?;
    let mut buf = Vec::new();
    resp.into_reader()
        .read_to_end(&mut buf)
        .map_err(|e| format!("reading {url}: {e}"))?;
    Ok(buf)
}

/// Finds the offset in `01-index.tar` just before trailing 512-byte all-zero EOF blocks.
fn trim_tar_eof_offset(path: &Path, len: u64) -> u64 {
    if len < 1024 || len % 512 != 0 {
        return 0;
    }
    let Ok(mut f) = File::open(path) else {
        return 0;
    };
    let mut end = len;
    let mut block = [0u8; 512];
    while end >= 512 {
        if f.seek(SeekFrom::Start(end - 512)).is_err() || f.read_exact(&mut block).is_err() {
            return 0;
        }
        if block.iter().all(|&b| b == 0) {
            end -= 512;
        } else {
            break;
        }
    }
    end
}

/// Scans `01-index.tar` sequentially, preserving exact chronological order of `.cabal` revisions,
/// `package.json` SHA-256 digests, and `preferred-versions`.
pub fn build_index_from_tar(tar_path: &Path) -> Result<BTreeMap<String, PackageIndexEntry>, String> {
    let f = File::open(tar_path).map_err(|e| format!("{}: {e}", tar_path.display()))?;
    let mut archive = Archive::new(BufReader::with_capacity(256 * 1024, f));
    let mut packages: BTreeMap<String, PackageIndexEntry> = BTreeMap::new();
    // Map (pkg, ver_str) -> index in pkg.versions for O(1) lookup during scan
    let mut ver_indices: BTreeMap<String, BTreeMap<String, usize>> = BTreeMap::new();

    let entries = archive
        .entries()
        .map_err(|e| format!("reading {}: {e}", tar_path.display()))?;
    for entry_res in entries {
        let mut entry = match entry_res {
            Ok(e) => e,
            Err(_) => continue,
        };
        let path_str = match entry.path() {
            Ok(p) => p.to_string_lossy().into_owned(),
            Err(_) => continue,
        };
        let parts: Vec<&str> = path_str.split('/').collect();
        match parts.as_slice() {
            [pkg, "preferred-versions"] => {
                let mut text = String::new();
                if entry.read_to_string(&mut text).is_ok() {
                    packages
                        .entry((*pkg).to_string())
                        .or_default()
                        .preferred_versions = Some(text);
                }
            }
            [pkg, ver_str, file] => {
                if file.ends_with(".cabal") {
                    let offset = entry.raw_file_position();
                    let size = entry.size() as u32;
                    let mtime = entry.header().mtime().unwrap_or(0);
                    let pkg_name = (*pkg).to_string();
                    let vmap = ver_indices.entry(pkg_name.clone()).or_default();
                    let pentry = packages.entry(pkg_name).or_default();
                    let idx = if let Some(&i) = vmap.get(*ver_str) {
                        i
                    } else {
                        let Ok(ver) = Version::parse(ver_str) else {
                            continue;
                        };
                        let i = pentry.versions.len();
                        pentry.versions.push(VersionIndexEntry {
                            version: ver,
                            revisions: Vec::new(),
                            tarball_sha256: None,
                            tarball_len: 0,
                        });
                        vmap.insert((*ver_str).to_string(), i);
                        i
                    };
                    pentry.versions[idx].revisions.push(CabalRevision {
                        mtime,
                        offset,
                        len: size,
                    });
                } else if *file == "package.json" {
                    let mut buf = Vec::with_capacity(entry.size() as usize);
                    if entry.read_to_end(&mut buf).is_ok() {
                        if let Some((sha, len)) = parse_package_json(&buf) {
                            let pkg_name = (*pkg).to_string();
                            let vmap = ver_indices.entry(pkg_name.clone()).or_default();
                            let pentry = packages.entry(pkg_name).or_default();
                            let idx = if let Some(&i) = vmap.get(*ver_str) {
                                i
                            } else {
                                let Ok(ver) = Version::parse(ver_str) else {
                                    continue;
                                };
                                let i = pentry.versions.len();
                                pentry.versions.push(VersionIndexEntry {
                                    version: ver,
                                    revisions: Vec::new(),
                                    tarball_sha256: None,
                                    tarball_len: 0,
                                });
                                vmap.insert((*ver_str).to_string(), i);
                                i
                            };
                            pentry.versions[idx].tarball_sha256 = Some(sha);
                            pentry.versions[idx].tarball_len = len;
                        }
                    }
                }
            }
            _ => {}
        }
    }

    // Sort versions ascending per package
    for p in packages.values_mut() {
        p.versions.sort_by(|a, b| a.version.cmp(&b.version));
    }

    Ok(packages)
}

// ---------------------------------------------------------------------------
// Compact binary cache serialization (loads ~18k packages in ~15ms)
// ---------------------------------------------------------------------------

fn write_u32(w: &mut impl Write, v: u32) -> std::io::Result<()> {
    w.write_all(&v.to_le_bytes())
}
fn write_u64(w: &mut impl Write, v: u64) -> std::io::Result<()> {
    w.write_all(&v.to_le_bytes())
}
fn write_str(w: &mut impl Write, s: &str) -> std::io::Result<()> {
    write_u32(w, s.len() as u32)?;
    w.write_all(s.as_bytes())
}
fn read_u32(r: &mut impl Read) -> std::io::Result<u32> {
    let mut b = [0u8; 4];
    r.read_exact(&mut b)?;
    Ok(u32::from_le_bytes(b))
}
fn read_u64(r: &mut impl Read) -> std::io::Result<u64> {
    let mut b = [0u8; 8];
    r.read_exact(&mut b)?;
    Ok(u64::from_le_bytes(b))
}
fn read_str(r: &mut impl Read) -> std::io::Result<String> {
    let len = read_u32(r)? as usize;
    let mut buf = vec![0u8; len];
    r.read_exact(&mut buf)?;
    String::from_utf8(buf).map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))
}

pub fn save_binary_cache(
    cache_path: &Path,
    tar_len: u64,
    packages: &BTreeMap<String, PackageIndexEntry>,
) -> Result<(), String> {
    let tmp = cache_path.with_extension(format!("tmp.{}", std::process::id()));
    let mut w = BufWriter::with_capacity(
        256 * 1024,
        File::create(&tmp).map_err(|e| format!("{}: {e}", tmp.display()))?,
    );
    let write_res: std::io::Result<()> = (|| {
        w.write_all(CACHE_MAGIC)?;
        write_u64(&mut w, tar_len)?;
        write_u32(&mut w, packages.len() as u32)?;
        for (name, pkg) in packages {
            write_str(&mut w, name)?;
            match &pkg.preferred_versions {
                Some(pv) => {
                    w.write_all(&[1])?;
                    write_str(&mut w, pv)?;
                }
                None => w.write_all(&[0])?,
            }
            write_u32(&mut w, pkg.versions.len() as u32)?;
            for ve in &pkg.versions {
                write_u32(&mut w, ve.version.numbers.len() as u32)?;
                for &n in &ve.version.numbers {
                    write_u64(&mut w, n)?;
                }
                write_u32(&mut w, ve.revisions.len() as u32)?;
                for rev in &ve.revisions {
                    write_u64(&mut w, rev.mtime)?;
                    write_u64(&mut w, rev.offset)?;
                    write_u32(&mut w, rev.len)?;
                }
                match &ve.tarball_sha256 {
                    Some(sha) => {
                        w.write_all(&[1])?;
                        write_str(&mut w, sha)?;
                    }
                    None => w.write_all(&[0])?,
                }
                write_u64(&mut w, ve.tarball_len)?;
            }
        }
        w.flush()
    })();
    if let Err(e) = write_res {
        let _ = std::fs::remove_file(&tmp);
        return Err(format!("writing index cache: {e}"));
    }
    std::fs::rename(&tmp, cache_path)
        .map_err(|e| format!("rename index cache {}: {e}", cache_path.display()))?;
    Ok(())
}

pub fn load_binary_cache(
    cache_path: &Path,
    expected_tar_len: u64,
) -> Result<BTreeMap<String, PackageIndexEntry>, String> {
    let f = File::open(cache_path).map_err(|e| e.to_string())?;
    let mut r = BufReader::with_capacity(256 * 1024, f);
    let mut magic = [0u8; 8];
    r.read_exact(&mut magic).map_err(|e| e.to_string())?;
    if &magic != CACHE_MAGIC {
        return Err("stale index cache magic".into());
    }
    let cached_tar_len = read_u64(&mut r).map_err(|e| e.to_string())?;
    if cached_tar_len != expected_tar_len {
        return Err("stale index cache length".into());
    }
    let num_pkgs = read_u32(&mut r).map_err(|e| e.to_string())? as usize;
    let mut packages = BTreeMap::new();
    for _ in 0..num_pkgs {
        let name = read_str(&mut r).map_err(|e| e.to_string())?;
        let mut flag = [0u8; 1];
        r.read_exact(&mut flag).map_err(|e| e.to_string())?;
        let preferred_versions = if flag[0] != 0 {
            Some(read_str(&mut r).map_err(|e| e.to_string())?)
        } else {
            None
        };
        let num_vers = read_u32(&mut r).map_err(|e| e.to_string())? as usize;
        let mut versions = Vec::with_capacity(num_vers);
        for _ in 0..num_vers {
            let nparts = read_u32(&mut r).map_err(|e| e.to_string())? as usize;
            let mut numbers = Vec::with_capacity(nparts);
            for _ in 0..nparts {
                numbers.push(read_u64(&mut r).map_err(|e| e.to_string())?);
            }
            let nrevs = read_u32(&mut r).map_err(|e| e.to_string())? as usize;
            let mut revisions = Vec::with_capacity(nrevs);
            for _ in 0..nrevs {
                let mtime = read_u64(&mut r).map_err(|e| e.to_string())?;
                let offset = read_u64(&mut r).map_err(|e| e.to_string())?;
                let len = read_u32(&mut r).map_err(|e| e.to_string())?;
                revisions.push(CabalRevision { mtime, offset, len });
            }
            r.read_exact(&mut flag).map_err(|e| e.to_string())?;
            let tarball_sha256 = if flag[0] != 0 {
                Some(read_str(&mut r).map_err(|e| e.to_string())?)
            } else {
                None
            };
            let tarball_len = read_u64(&mut r).map_err(|e| e.to_string())?;
            versions.push(VersionIndexEntry {
                version: Version::new(numbers),
                revisions,
                tarball_sha256,
                tarball_len,
            });
        }
        packages.insert(
            name,
            PackageIndexEntry {
                preferred_versions,
                versions,
            },
        );
    }
    Ok(packages)
}
