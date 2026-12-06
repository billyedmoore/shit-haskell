//! SHA-256 verification and Hackage Security TUF metadata (`timestamp.json`, `snapshot.json`,
//! `mirrors.json`, `package.json`).

use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::fs::File;
use std::io::Read;
use std::path::Path;

#[derive(Clone, Debug, Deserialize)]
pub struct TufSigned<T> {
    pub signed: T,
}

#[derive(Clone, Debug, Deserialize)]
pub struct TargetMeta {
    pub hashes: HashMap<String, String>,
    pub length: u64,
}

impl TargetMeta {
    pub fn sha256(&self) -> Option<&str> {
        self.hashes.get("sha256").map(String::as_str)
    }
}

#[derive(Clone, Debug, Deserialize)]
pub struct TimestampSigned {
    #[serde(alias = "targets")]
    pub meta: HashMap<String, TargetMeta>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct SnapshotSigned {
    #[serde(alias = "targets")]
    pub meta: HashMap<String, TargetMeta>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct PackageJsonSigned {
    pub targets: HashMap<String, TargetMeta>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct MirrorsSigned {
    pub mirrors: Vec<MirrorEntry>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct MirrorEntry {
    pub urlbase: String,
}

pub fn sha256_bytes(data: &[u8]) -> String {
    let mut h = Sha256::new();
    h.update(data);
    hex_encode(&h.finalize())
}

pub fn sha256_file(path: &Path) -> Result<(String, u64), String> {
    let mut f = File::open(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut h = Sha256::new();
    let mut buf = [0u8; 64 * 1024];
    let mut total = 0u64;
    loop {
        let n = f
            .read(&mut buf)
            .map_err(|e| format!("{}: {e}", path.display()))?;
        if n == 0 {
            break;
        }
        h.update(&buf[..n]);
        total += n as u64;
    }
    Ok((hex_encode(&h.finalize()), total))
}

pub fn hex_encode(bytes: &[u8]) -> String {
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes {
        s.push_str(&format!("{b:02x}"));
    }
    s
}

/// Extracts `(sha256_hex, length)` of `<pkg>-<ver>.tar.gz` from a Hackage `package.json`.
pub fn parse_package_json(data: &[u8]) -> Option<(String, u64)> {
    let doc: TufSigned<PackageJsonSigned> = serde_json::from_slice(data).ok()?;
    for (k, meta) in doc.signed.targets {
        if k.ends_with(".tar.gz") {
            if let Some(sha) = meta.sha256() {
                return Some((sha.to_string(), meta.length));
            }
        }
    }
    None
}

/// Parses an RFC-3339 UTC timestamp (`YYYY-MM-DDTHH:MM:SSZ`) into Unix epoch seconds.
pub fn parse_rfc3339_utc(s: &str) -> Option<u64> {
    let s = s.trim();
    if s.eq_ignore_ascii_case("head") {
        return Some(u64::MAX);
    }
    let s = s.strip_suffix('Z').unwrap_or(s);
    let (date, time) = s.split_once('T')?;
    let mut dp = date.split('-');
    let year: i64 = dp.next()?.parse().ok()?;
    let month: u32 = dp.next()?.parse().ok()?;
    let day: u32 = dp.next()?.parse().ok()?;
    let mut tp = time.split(':');
    let hour: u64 = tp.next()?.parse().ok()?;
    let min: u64 = tp.next()?.parse().ok()?;
    let sec: u64 = tp.next()?.split('.').next()?.parse().ok()?;
    if !(1..=12).contains(&month) || !(1..=31).contains(&day) || hour > 23 || min > 59 || sec > 60 {
        return None;
    }
    let days = days_from_civil(year, month, day)?;
    if days < 0 {
        return None;
    }
    Some((days as u64) * 86400 + hour * 3600 + min * 60 + sec)
}

/// Howard Hinnant's civil-to-days algorithm (days since 1970-01-01).
fn days_from_civil(y: i64, m: u32, d: u32) -> Option<i64> {
    let y = if m <= 2 { y - 1 } else { y };
    let era = if y >= 0 { y } else { y - 399 } / 400;
    let yoe = (y - era * 400) as u64;
    let m = m as u64;
    let d = d as u64;
    let doy = (153 * (if m > 2 { m - 3 } else { m + 9 }) + 2) / 5 + d - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    Some(era * 146097 + (doe as i64) - 719468)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rfc3339_parsing() {
        assert_eq!(parse_rfc3339_utc("1970-01-01T00:00:00Z"), Some(0));
        assert_eq!(parse_rfc3339_utc("2025-01-01T00:00:00Z"), Some(1735689600));
        assert_eq!(parse_rfc3339_utc("HEAD"), Some(u64::MAX));
    }
}
