//! SHA-256 verified Hackage tarball downloading, safe extraction with revised `.cabal` overlay,
//! optional read-only `~/.cabal/packages` cache reuse, and git `source-repository-package` fetching.

use crate::config::ChurchDirs;
use crate::hackage::index::{HackageIndex, HACKAGE_URL};
use crate::hackage::security::{sha256_file, MirrorsSigned, TufSigned};
use crate::pkgdb::FileLock;
use crate::syntax::project::SourceRepoPackage;
use crate::syntax::version::Version;
use flate2::read::GzDecoder;
use std::fs::File;
use std::io::{BufReader, BufWriter, Write};
use std::path::{Component, Path, PathBuf};
use std::process::Command;
use tar::Archive;

/// Ensures `<pkg>-<ver>.tar.gz` is present and SHA-256 verified on disk, returning its path.
pub fn fetch_tarball(
    dirs: &ChurchDirs,
    index: &HackageIndex,
    pkg: &str,
    ver: &Version,
    reuse_cabal_packages: bool,
    offline: bool,
) -> Result<PathBuf, String> {
    let entry = index
        .version_entry(pkg, ver)
        .ok_or_else(|| format!("package {pkg}-{ver} not found in Hackage index"))?;
    let expected_sha = entry.tarball_sha256.as_deref();
    let expected_len = entry.tarball_len;

    let ver_str = ver.to_string();
    let filename = format!("{pkg}-{ver_str}.tar.gz");
    let local_dir = dirs.hackage_dir.join(pkg).join(&ver_str);
    let local_path = local_dir.join(&filename);

    // 1. Check CHURCH's own cache
    if local_path.is_file() && verify_tarball(&local_path, expected_sha, expected_len).is_ok() {
        return Ok(local_path);
    }

    // 2. Optional read-only check of ~/.cabal/packages/hackage.haskell.org/
    if reuse_cabal_packages {
        let legacy = dirs
            .legacy_cabal_pkg_dir
            .join(pkg)
            .join(&ver_str)
            .join(&filename);
        if legacy.is_file() && verify_tarball(&legacy, expected_sha, expected_len).is_ok() {
            return Ok(legacy);
        }
    }

    if offline {
        return Err(format!(
            "cannot download {pkg}-{ver_str}.tar.gz in --offline mode"
        ));
    }

    std::fs::create_dir_all(&local_dir)
        .map_err(|e| format!("{}: {e}", local_dir.display()))?;
    let _lock = FileLock::exclusive(&local_dir.join(".fetch.lock"))?;

    // Re-check under lock
    if local_path.is_file() && verify_tarball(&local_path, expected_sha, expected_len).is_ok() {
        return Ok(local_path);
    }

    let mut urls = vec![format!(
        "{HACKAGE_URL}/package/{pkg}-{ver_str}/{filename}"
    )];
    // Append mirrors from mirrors.json if available
    if let Ok(mbytes) = std::fs::read(dirs.hackage_dir.join("mirrors.json")) {
        if let Ok(ms) = serde_json::from_slice::<TufSigned<MirrorsSigned>>(&mbytes) {
            for m in ms.signed.mirrors {
                let base = m.urlbase.trim_end_matches('/');
                urls.push(format!("{base}/package/{pkg}-{ver_str}/{filename}"));
            }
        }
    }

    let agent = ureq::AgentBuilder::new()
        .timeout_connect(std::time::Duration::from_secs(30))
        .timeout_read(std::time::Duration::from_secs(120))
        .user_agent(&format!("church/{}", crate::config::CHURCH_VERSION))
        .build();

    let tmp_path = local_dir.join(format!("{filename}.part.{}", std::process::id()));
    let mut last_err = String::new();

    for url in &urls {
        for attempt in 0..3 {
            match agent.get(url).call() {
                Ok(resp) => {
                    let write_res = (|| -> Result<(), String> {
                        let mut out = BufWriter::new(
                            File::create(&tmp_path)
                                .map_err(|e| format!("{}: {e}", tmp_path.display()))?,
                        );
                        let mut reader = resp.into_reader();
                        std::io::copy(&mut reader, &mut out)
                            .map_err(|e| format!("downloading {url}: {e}"))?;
                        out.flush().map_err(|e| e.to_string())?;
                        Ok(())
                    })();
                    if let Err(e) = write_res {
                        last_err = e;
                        let _ = std::fs::remove_file(&tmp_path);
                        continue;
                    }
                    if let Err(e) = verify_tarball(&tmp_path, expected_sha, expected_len) {
                        last_err = e;
                        let _ = std::fs::remove_file(&tmp_path);
                        continue;
                    }
                    std::fs::rename(&tmp_path, &local_path)
                        .map_err(|e| format!("rename {}: {e}", local_path.display()))?;
                    return Ok(local_path);
                }
                Err(e) => {
                    last_err = format!("GET {url} (attempt {}): {e}", attempt + 1);
                    std::thread::sleep(std::time::Duration::from_millis(300 * (attempt + 1)));
                }
            }
        }
    }

    Err(format!("failed to download {pkg}-{ver_str}: {last_err}"))
}

fn verify_tarball(
    path: &Path,
    expected_sha: Option<&str>,
    expected_len: u64,
) -> Result<(), String> {
    let (sha, len) = sha256_file(path)?;
    if expected_len > 0 && len != expected_len {
        return Err(format!(
            "{}: length mismatch (expected {expected_len}, got {len})",
            path.display()
        ));
    }
    if let Some(exp) = expected_sha {
        if sha != exp {
            return Err(format!(
                "{}: sha256 mismatch (expected {exp}, got {sha})",
                path.display()
            ));
        }
    }
    Ok(())
}

/// Safely unpacks `<pkg>-<ver>.tar.gz` into `dest_parent/<pkg>-<ver>/` and overlays the active
/// trustee-revised `.cabal` file from `01-index.tar`. Returns the unpacked package root directory.
pub fn unpack_package(
    dirs: &ChurchDirs,
    index: &HackageIndex,
    pkg: &str,
    ver: &Version,
    dest_parent: &Path,
    reuse_cabal_packages: bool,
    offline: bool,
) -> Result<PathBuf, String> {
    let tarball = fetch_tarball(dirs, index, pkg, ver, reuse_cabal_packages, offline)?;
    std::fs::create_dir_all(dest_parent)
        .map_err(|e| format!("{}: {e}", dest_parent.display()))?;

    let expected_root = dest_parent.join(format!("{pkg}-{ver}"));
    let f = File::open(&tarball).map_err(|e| format!("{}: {e}", tarball.display()))?;
    let dec = GzDecoder::new(BufReader::new(f));
    let mut archive = Archive::new(dec);

    let entries = archive
        .entries()
        .map_err(|e| format!("reading {}: {e}", tarball.display()))?;
    for entry_res in entries {
        let mut entry =
            entry_res.map_err(|e| format!("extracting {}: {e}", tarball.display()))?;
        let rel = entry
            .path()
            .map_err(|e| format!("invalid path in {}: {e}", tarball.display()))?
            .into_owned();
        validate_safe_rel_path(&rel)?;
        if entry.header().entry_type().is_symlink() || entry.header().entry_type().is_hard_link() {
            if let Ok(Some(target)) = entry.link_name() {
                if target.is_absolute()
                    || target
                        .components()
                        .any(|c| matches!(c, Component::ParentDir))
                {
                    return Err(format!(
                        "unsafe link target `{}` in {}",
                        target.display(),
                        tarball.display()
                    ));
                }
            }
        }
        let target_path = dest_parent.join(&rel);
        if let Some(p) = target_path.parent() {
            std::fs::create_dir_all(p).map_err(|e| format!("{}: {e}", p.display()))?;
        }
        entry
            .unpack(&target_path)
            .map_err(|e| format!("unpacking {}: {e}", target_path.display()))?;
    }

    // Overlay the active revised `.cabal` file from `01-index.tar`!
    if expected_root.is_dir() {
        if let Ok(revised_cabal) = index.read_cabal_bytes(pkg, ver) {
            let cabal_dest = expected_root.join(format!("{pkg}.cabal"));
            std::fs::write(&cabal_dest, revised_cabal)
                .map_err(|e| format!("writing revised {}: {e}", cabal_dest.display()))?;
        }
    }

    Ok(expected_root)
}

fn validate_safe_rel_path(path: &Path) -> Result<(), String> {
    for comp in path.components() {
        match comp {
            Component::ParentDir | Component::RootDir | Component::Prefix(_) => {
                return Err(format!("unsafe archive path `{}`", path.display()));
            }
            _ => {}
        }
    }
    Ok(())
}

/// Checks out a `source-repository-package` (git) into `dest_root` and returns the package
/// directories (handling optional `subdir:` entries).
pub fn fetch_git_package(
    dirs: &ChurchDirs,
    srp: &SourceRepoPackage,
    dest_root: &Path,
) -> Result<Vec<PathBuf>, String> {
    let key = crate::hackage::security::sha256_bytes(
        format!("{}\n{}", srp.location, srp.tag.as_deref().unwrap_or("")).as_bytes(),
    );
    let short = &key[..16];
    let checkout_dir = dest_root.join(format!("git-{short}"));

    if !checkout_dir.is_dir() {
        std::fs::create_dir_all(&dirs.git_cache_dir)
            .map_err(|e| format!("{}: {e}", dirs.git_cache_dir.display()))?;
        std::fs::create_dir_all(dest_root)
            .map_err(|e| format!("{}: {e}", dest_root.display()))?;
        let mirror_dir = dirs.git_cache_dir.join(format!("{short}.git"));
        let _lock = FileLock::exclusive(&dirs.git_cache_dir.join(format!("{short}.lock")))?;
        if !mirror_dir.is_dir() {
            let st = Command::new("git")
                .args(["clone", "--mirror", &srp.location])
                .arg(&mirror_dir)
                .status()
                .map_err(|e| format!("git clone {}: {e}", srp.location))?;
            if !st.success() {
                return Err(format!("git clone --mirror {} failed", srp.location));
            }
        } else {
            let _ = Command::new("git")
                .args(["fetch", "--all", "--tags"])
                .current_dir(&mirror_dir)
                .status();
        }
        let tmp_checkout = dest_root.join(format!("git-{short}.tmp.{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&tmp_checkout);
        let st = Command::new("git")
            .arg("clone")
            .arg(&mirror_dir)
            .arg(&tmp_checkout)
            .status()
            .map_err(|e| format!("git clone local mirror: {e}"))?;
        if !st.success() {
            let _ = std::fs::remove_dir_all(&tmp_checkout);
            return Err(format!("git clone into {} failed", checkout_dir.display()));
        }
        if let Some(ref tag) = srp.tag {
            let st = Command::new("git")
                .args(["checkout", "--detach", tag])
                .current_dir(&tmp_checkout)
                .status()
                .map_err(|e| format!("git checkout {tag}: {e}"))?;
            if !st.success() {
                // Fallback: fetch specific commit/ref directly from upstream URL.
                let fetched = Command::new("git")
                    .args(["fetch", "--depth", "1", &srp.location, tag])
                    .current_dir(&tmp_checkout)
                    .status()
                    .is_ok_and(|s| s.success());
                let checked = fetched
                    && Command::new("git")
                        .args(["checkout", "--detach", "FETCH_HEAD"])
                        .current_dir(&tmp_checkout)
                        .status()
                        .is_ok_and(|s| s.success());
                if !checked {
                    let _ = std::fs::remove_dir_all(&tmp_checkout);
                    return Err(format!("git checkout `{tag}` failed in {}", srp.location));
                }
            }
        }
        if !checkout_dir.is_dir() {
            std::fs::rename(&tmp_checkout, &checkout_dir)
                .map_err(|e| format!("rename {}: {e}", checkout_dir.display()))?;
        } else {
            let _ = std::fs::remove_dir_all(&tmp_checkout);
        }
    }

    if srp.subdirs.is_empty() {
        Ok(vec![checkout_dir])
    } else {
        Ok(srp
            .subdirs
            .iter()
            .map(|sd| checkout_dir.join(sd))
            .collect())
    }
}
