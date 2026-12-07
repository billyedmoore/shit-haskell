//! Cabal version numbers and version ranges (`==`, `>=`, `<=`, `>`, `<`, `^>=`, `== 1.2.*`,
//! `== {1.0, 2.0}`, `&&`, `||`, `-any`, `-none`).

use serde::{Deserialize, Serialize};
use std::cmp::Ordering;
use std::fmt;

/// A Cabal version: a non-empty sequence of non-negative integers (`1.2.3.0`).
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct Version {
    pub numbers: Vec<u64>,
}

impl Version {
    pub fn new(numbers: Vec<u64>) -> Self {
        Self {
            numbers: if numbers.is_empty() { vec![0] } else { numbers },
        }
    }

    pub fn parse(s: &str) -> Result<Self, String> {
        let s = s.trim();
        if s.is_empty() {
            return Err("empty version".into());
        }
        let mut numbers = Vec::new();
        for part in s.split('.') {
            if part.is_empty() || !part.chars().all(|c| c.is_ascii_digit()) {
                return Err(format!("invalid version `{s}`"));
            }
            let n: u64 = part.parse().map_err(|_| format!("version number overflow in `{s}`"))?;
            numbers.push(n);
        }
        Ok(Self { numbers })
    }

    /// Loosely parses a numeric version prefix from external tool output such as
    /// `pkg-config --modversion` (e.g. `1.2.13`, `2.38.1-ubuntu1`, `1.0.2k`).
    pub fn parse_loose(s: &str) -> Option<Self> {
        let s = s.trim();
        let mut numbers = Vec::new();
        for part in s.split('.') {
            let digits: String = part.chars().take_while(|c| c.is_ascii_digit()).collect();
            if digits.is_empty() {
                break;
            }
            let n: u64 = digits.parse().ok()?;
            numbers.push(n);
            if digits.len() < part.len() {
                break;
            }
        }
        if numbers.is_empty() {
            None
        } else {
            Some(Self { numbers })
        }
    }

    /// Cabal's PVP `^>= A.B.C...` upper bound: `< A.(B+1)` (or `< (A+1)` if single component).
    pub fn caret_upper(&self) -> Self {
        if self.numbers.len() <= 1 {
            Self::new(vec![self.numbers[0].saturating_add(1)])
        } else {
            Self::new(vec![self.numbers[0], self.numbers[1].saturating_add(1)])
        }
    }

    /// Wildcard upper bound for `== A.B.*`: `< A.(B+1)`.
    pub fn wildcard_upper(&self) -> Self {
        let mut nums = self.numbers.clone();
        if let Some(last) = nums.last_mut() {
            *last = last.saturating_add(1);
        }
        Self::new(nums)
    }

    /// Returns major1, major2, minor for `MIN_VERSION_<pkg>` macros (padded with 0).
    pub fn macro_triple(&self) -> (u64, u64, u64) {
        (
            self.numbers.first().copied().unwrap_or(0),
            self.numbers.get(1).copied().unwrap_or(0),
            self.numbers.get(2).copied().unwrap_or(0),
        )
    }

    /// Canonical version slice with trailing zeros stripped (matching Cabal's
    /// `Distribution.Types.Version` semantics: `1.0 == 1.0.0`).
    pub fn canonical_slice(&self) -> &[u64] {
        let mut end = self.numbers.len();
        while end > 1 && self.numbers[end - 1] == 0 {
            end -= 1;
        }
        &self.numbers[..end]
    }
}

impl PartialEq for Version {
    fn eq(&self, other: &Self) -> bool {
        self.canonical_slice() == other.canonical_slice()
    }
}

impl Eq for Version {}

impl std::hash::Hash for Version {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.canonical_slice().hash(state);
    }
}

impl Ord for Version {
    fn cmp(&self, other: &Self) -> Ordering {
        self.canonical_slice().cmp(other.canonical_slice())
    }
}

impl PartialOrd for Version {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl fmt::Display for Version {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for (i, n) in self.numbers.iter().enumerate() {
            if i > 0 {
                write!(f, ".")?;
            }
            write!(f, "{n}")?;
        }
        Ok(())
    }
}

/// Cabal version range AST.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum VersionRange {
    Any,
    None,
    Eq(Version),
    Gt(Version),
    Ge(Version),
    Lt(Version),
    Le(Version),
    Wildcard(Version), // == 1.2.*  =>  >= 1.2 && < 1.3
    Caret(Version),    // ^>= 1.2.3 =>  >= 1.2.3 && < 1.3
    And(Box<VersionRange>, Box<VersionRange>),
    Or(Box<VersionRange>, Box<VersionRange>),
}

impl VersionRange {
    pub fn matches(&self, v: &Version) -> bool {
        match self {
            VersionRange::Any => true,
            VersionRange::None => false,
            VersionRange::Eq(t) => v == t,
            VersionRange::Gt(t) => v > t,
            VersionRange::Ge(t) => v >= t,
            VersionRange::Lt(t) => v < t,
            VersionRange::Le(t) => v <= t,
            VersionRange::Wildcard(prefix) => v >= prefix && v < &prefix.wildcard_upper(),
            VersionRange::Caret(base) => v >= base && v < &base.caret_upper(),
            VersionRange::And(a, b) => a.matches(v) && b.matches(v),
            VersionRange::Or(a, b) => a.matches(v) || b.matches(v),
        }
    }

    /// Strips upper bounds (`allow-newer`): `< x` and `<= x` become `Any`, `== x` becomes `>= x`,
    /// `^>= x` and `== x.*` become `>= x`.
    pub fn strip_upper_bounds(&self) -> Self {
        match self {
            VersionRange::Any => VersionRange::Any,
            VersionRange::None => VersionRange::None,
            VersionRange::Eq(v) | VersionRange::Wildcard(v) | VersionRange::Caret(v) => {
                VersionRange::Ge(v.clone())
            }
            VersionRange::Gt(v) => VersionRange::Gt(v.clone()),
            VersionRange::Ge(v) => VersionRange::Ge(v.clone()),
            VersionRange::Lt(_) | VersionRange::Le(_) => VersionRange::Any,
            VersionRange::And(a, b) => {
                let a = a.strip_upper_bounds();
                let b = b.strip_upper_bounds();
                match (&a, &b) {
                    (VersionRange::Any, _) => b,
                    (_, VersionRange::Any) => a,
                    _ => VersionRange::And(Box::new(a), Box::new(b)),
                }
            }
            VersionRange::Or(a, b) => {
                let a = a.strip_upper_bounds();
                let b = b.strip_upper_bounds();
                if matches!(a, VersionRange::Any) || matches!(b, VersionRange::Any) {
                    VersionRange::Any
                } else {
                    VersionRange::Or(Box::new(a), Box::new(b))
                }
            }
        }
    }

    /// Strips lower bounds (`allow-older`): `> x` and `>= x` become `Any`, `== x` becomes `<= x`,
    /// `^>= x` becomes `< x.caret_upper()`, `== x.*` becomes `< x.wildcard_upper()`.
    pub fn strip_lower_bounds(&self) -> Self {
        match self {
            VersionRange::Any => VersionRange::Any,
            VersionRange::None => VersionRange::None,
            VersionRange::Eq(v) => VersionRange::Le(v.clone()),
            VersionRange::Wildcard(v) => VersionRange::Lt(v.wildcard_upper()),
            VersionRange::Caret(v) => VersionRange::Lt(v.caret_upper()),
            VersionRange::Gt(_) | VersionRange::Ge(_) => VersionRange::Any,
            VersionRange::Lt(v) => VersionRange::Lt(v.clone()),
            VersionRange::Le(v) => VersionRange::Le(v.clone()),
            VersionRange::And(a, b) => {
                let a = a.strip_lower_bounds();
                let b = b.strip_lower_bounds();
                match (&a, &b) {
                    (VersionRange::Any, _) => b,
                    (_, VersionRange::Any) => a,
                    _ => VersionRange::And(Box::new(a), Box::new(b)),
                }
            }
            VersionRange::Or(a, b) => {
                let a = a.strip_lower_bounds();
                let b = b.strip_lower_bounds();
                if matches!(a, VersionRange::Any) || matches!(b, VersionRange::Any) {
                    VersionRange::Any
                } else {
                    VersionRange::Or(Box::new(a), Box::new(b))
                }
            }
        }
    }

    pub fn parse(input: &str) -> Result<Self, String> {
        let s = input.trim();
        if s.is_empty() {
            return Ok(VersionRange::Any);
        }
        let mut p = RangeParser::new(s);
        let r = p.parse_or()?;
        p.skip_ws();
        if !p.is_eof() {
            return Err(format!("unexpected trailing input in version range `{s}`: `{}`", p.rest()));
        }
        Ok(r)
    }

    /// Parses a version range prefix from `input`, returning `(range, remaining_slice)`.
    pub fn parse_prefix(input: &str) -> Result<(Self, &str), String> {
        let mut p = RangeParser::new(input);
        p.skip_ws();
        if p.is_eof() {
            return Ok((VersionRange::Any, ""));
        }
        let r = p.parse_or()?;
        Ok((r, p.rest()))
    }
}

impl fmt::Display for VersionRange {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            VersionRange::Any => write!(f, "-any"),
            VersionRange::None => write!(f, "-none"),
            VersionRange::Eq(v) => write!(f, "=={v}"),
            VersionRange::Gt(v) => write!(f, ">{v}"),
            VersionRange::Ge(v) => write!(f, ">={v}"),
            VersionRange::Lt(v) => write!(f, "<{v}"),
            VersionRange::Le(v) => write!(f, "<={v}"),
            VersionRange::Wildcard(v) => write!(f, "=={v}.*"),
            VersionRange::Caret(v) => write!(f, "^>={v}"),
            VersionRange::And(a, b) => write!(f, "({a} && {b})"),
            VersionRange::Or(a, b) => write!(f, "({a} || {b})"),
        }
    }
}

struct RangeParser<'a> {
    src: &'a str,
    pos: usize,
}

impl<'a> RangeParser<'a> {
    fn new(src: &'a str) -> Self {
        Self { src, pos: 0 }
    }

    fn rest(&self) -> &'a str {
        &self.src[self.pos..]
    }

    fn is_eof(&self) -> bool {
        self.pos >= self.src.len()
    }

    fn skip_ws(&mut self) {
        while let Some(c) = self.rest().chars().next() {
            if c.is_whitespace() {
                self.pos += c.len_utf8();
            } else {
                break;
            }
        }
    }

    fn eat(&mut self, lit: &str) -> bool {
        self.skip_ws();
        if self.rest().starts_with(lit) {
            self.pos += lit.len();
            true
        } else {
            false
        }
    }

    fn parse_or(&mut self) -> Result<VersionRange, String> {
        let mut lhs = self.parse_and()?;
        while self.eat("||") {
            let rhs = self.parse_and()?;
            lhs = VersionRange::Or(Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_and(&mut self) -> Result<VersionRange, String> {
        let mut lhs = self.parse_atom()?;
        while self.eat("&&") {
            let rhs = self.parse_atom()?;
            lhs = VersionRange::And(Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_atom(&mut self) -> Result<VersionRange, String> {
        self.skip_ws();
        if self.eat("(") {
            let inner = self.parse_or()?;
            if !self.eat(")") {
                return Err(format!("unclosed `(` in version range `{}`", self.src));
            }
            return Ok(inner);
        }
        if self.eat("-any") {
            return Ok(VersionRange::Any);
        }
        if self.eat("-none") {
            return Ok(VersionRange::None);
        }
        if self.eat("^>=") {
            // Cabal 3.0 allows `^>= { 1.0, 2.0 }` version sets
            if self.eat("{") {
                return self.parse_version_set(true);
            }
            let (v, wild) = self.parse_version_or_wildcard()?;
            if wild {
                return Err(format!("wildcard not allowed with `^>=` in `{}`", self.src));
            }
            return Ok(VersionRange::Caret(v));
        }
        if self.eat("==") {
            if self.eat("{") {
                return self.parse_version_set(false);
            }
            let (v, wild) = self.parse_version_or_wildcard()?;
            return Ok(if wild { VersionRange::Wildcard(v) } else { VersionRange::Eq(v) });
        }
        if self.eat(">=") {
            let (v, _) = self.parse_version_or_wildcard()?;
            return Ok(VersionRange::Ge(v));
        }
        if self.eat("<=") {
            let (v, _) = self.parse_version_or_wildcard()?;
            return Ok(VersionRange::Le(v));
        }
        if self.eat(">") {
            let (v, _) = self.parse_version_or_wildcard()?;
            return Ok(VersionRange::Gt(v));
        }
        if self.eat("<") {
            let (v, _) = self.parse_version_or_wildcard()?;
            return Ok(VersionRange::Lt(v));
        }
        Err(format!("expected version range operator at `{}`", self.rest()))
    }

    fn parse_version_set(&mut self, caret: bool) -> Result<VersionRange, String> {
        let mut acc: Option<VersionRange> = None;
        loop {
            self.skip_ws();
            if self.eat("}") {
                break;
            }
            let (v, wild) = self.parse_version_or_wildcard()?;
            let item = if caret {
                VersionRange::Caret(v)
            } else if wild {
                VersionRange::Wildcard(v)
            } else {
                VersionRange::Eq(v)
            };
            acc = Some(match acc {
                None => item,
                Some(prev) => VersionRange::Or(Box::new(prev), Box::new(item)),
            });
            self.eat(",");
        }
        Ok(acc.unwrap_or(VersionRange::None))
    }

    fn parse_version_or_wildcard(&mut self) -> Result<(Version, bool), String> {
        self.skip_ws();
        let start = self.pos;
        let bytes = self.src.as_bytes();
        while self.pos < bytes.len() {
            let b = bytes[self.pos];
            if b.is_ascii_digit() || b == b'.' || b == b'*' {
                self.pos += 1;
            } else {
                break;
            }
        }
        let tok = &self.src[start..self.pos];
        if tok.is_empty() {
            return Err(format!("expected version number at `{}`", self.rest()));
        }
        if let Some(prefix) = tok.strip_suffix(".*") {
            Ok((Version::parse(prefix)?, true))
        } else {
            Ok((Version::parse(tok)?, false))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn version_ordering_and_ranges() {
        let v1 = Version::parse("1.2.0").unwrap();
        let v2 = Version::parse("1.2").unwrap();
        assert_eq!(v1.cmp(&v2), Ordering::Equal);

        let r = VersionRange::parse(">= 4.14 && < 4.22 || ^>= 5.0.1").unwrap();
        assert!(r.matches(&Version::parse("4.21.0.0").unwrap()));
        assert!(!r.matches(&Version::parse("4.22.0.0").unwrap()));
        assert!(r.matches(&Version::parse("5.0.9").unwrap()));
        assert!(!r.matches(&Version::parse("5.1.0").unwrap()));

        let w = VersionRange::parse("== 2.1.*").unwrap();
        assert!(w.matches(&Version::parse("2.1.0").unwrap()));
        assert!(w.matches(&Version::parse("2.1.99").unwrap()));
        assert!(!w.matches(&Version::parse("2.2.0").unwrap()));

        let set = VersionRange::parse("^>= {1.2.0, 2.0.1}").unwrap();
        assert!(set.matches(&Version::parse("1.2.5").unwrap()));
        assert!(set.matches(&Version::parse("2.0.3").unwrap()));
        assert!(!set.matches(&Version::parse("2.1.0").unwrap()));

        let r2 = VersionRange::parse(">= 4.10 && < 4.19").unwrap();
        let widened = r2.strip_upper_bounds();
        assert!(widened.matches(&Version::parse("4.21.0.0").unwrap()));
        assert!(!widened.matches(&Version::parse("4.9.0.0").unwrap()));
    }
}
