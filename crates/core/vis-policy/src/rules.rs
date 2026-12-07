//! Canonical path rules. The host resolves path names before it builds a rule.

use crate::paths::{canonical_path, normalized_path};
use regex_lite::Regex;
use std::{
    borrow::Cow,
    fmt,
    path::{Path, PathBuf},
};

#[derive(Clone, Debug)]
pub struct Rule {
    root: PathBuf,
    canonical: String,
    pattern: Option<Regex>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct InvalidRule;

impl fmt::Display for InvalidRule {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("Invalid sandbox path rule.")
    }
}
impl std::error::Error for InvalidRule {}

impl PartialEq for Rule {
    fn eq(&self, other: &Self) -> bool {
        self.canonical == other.canonical
    }
}
impl Eq for Rule {}

impl Rule {
    /// A canonical literal path. Glob characters in the file name stay literal.
    pub fn literal(path: PathBuf) -> Result<Self, InvalidRule> {
        if !canonical_path(&path) {
            return Err(InvalidRule);
        }
        #[cfg(windows)]
        let path = normalized_path(&path).into_owned();
        let canonical = path.to_str().ok_or(InvalidRule)?.to_owned();
        Ok(Self {
            root: path,
            canonical,
            pattern: None,
        })
    }

    /// Add a glob to its canonical literal ancestor (the part before the first glob).
    pub fn glob(root: PathBuf, remainder: &str) -> Result<Self, InvalidRule> {
        let mut rule = Self::literal(root)?;
        rule.pattern = Some(rule_pattern(&rule.canonical, remainder, cfg!(windows))?);
        rule.canonical = if cfg!(windows) {
            let prefix = rule.canonical.trim_end_matches(['/', '\\']);
            format!(r"{prefix}\{}", remainder.replace('/', r"\"))
        } else {
            rule.root
                .join(remainder)
                .to_str()
                .ok_or(InvalidRule)?
                .to_owned()
        };
        Ok(rule)
    }

    pub fn root(&self) -> &Path {
        &self.root
    }
    pub fn as_str(&self) -> &str {
        &self.canonical
    }
    pub fn is_glob(&self) -> bool {
        self.pattern.is_some()
    }

    pub fn covers(&self, path: &Path) -> bool {
        let path = normalized_path(path);
        path.starts_with(&self.root)
            && self.pattern.as_ref().is_none_or(|pattern| {
                path.ancestors().any(|ancestor| {
                    ancestor
                        .to_str()
                        .is_none_or(|name| pattern.is_match(&glob_name(name, cfg!(windows))))
                })
            })
    }
}

fn glob_character(c: char) -> bool {
    matches!(c, '*' | '?' | '[' | '{')
}

pub fn split_glob(rule: &str) -> Option<(&str, &str)> {
    split_glob_for(rule, cfg!(windows))
}

fn split_glob_for(rule: &str, windows: bool) -> Option<(&str, &str)> {
    // The question mark in a verbatim prefix is not a glob character.
    let prefix = if windows && rule.starts_with(r"\\?\") {
        4
    } else {
        0
    };
    let index = prefix + rule[prefix..].find(glob_character)?;
    let Some(slash) = rule[..index].rfind(|c| c == '/' || (windows && c == '\\')) else {
        return Some(("", rule));
    };
    let drive_root = windows
        && slash == prefix + 2
        && matches!(
            rule.as_bytes()[prefix..slash],
            [b'A'..=b'Z' | b'a'..=b'z', b':']
        );
    let end = slash + usize::from(slash == 0 || drive_root);
    Some((&rule[..end], &rule[slash + 1..]))
}

// Use one separator in the pattern and in the path that it matches.
fn glob_name(name: &str, windows: bool) -> Cow<'_, str> {
    if windows && name.contains('\\') {
        Cow::Owned(name.replace('\\', "/"))
    } else {
        Cow::Borrowed(name)
    }
}

fn rule_pattern(root: &str, remainder: &str, windows: bool) -> Result<Regex, InvalidRule> {
    let root = glob_name(root, windows);
    let remainder = glob_name(remainder, windows);
    if remainder.split('/').any(|p| matches!(p, "" | "." | "..")) {
        return Err(InvalidRule);
    }
    let prefix = regex_lite::escape(root.trim_end_matches('/'));
    let expression = glob_expression(&remainder)?;
    Regex::new(&format!("(?s)\\A{prefix}/{expression}\\z")).map_err(|_| InvalidRule)
}

fn glob_expression(glob: &str) -> Result<String, InvalidRule> {
    let mut out = String::new();
    let mut chars = glob.chars().peekable();
    let mut braces = false;
    while let Some(c) = chars.next() {
        match c {
            // `**/` matches zero or more whole directories.
            '*' if chars.next_if_eq(&'*').is_some() => {
                if chars.next_if_eq(&'/').is_some() {
                    out.push_str("(?:.*/)?");
                } else {
                    out.push_str(".*");
                }
            }
            '*' => out.push_str("[^/]*"),
            '?' => out.push_str("[^/]"),
            '[' => {
                let negated = chars.next_if_eq(&'!').is_some();
                out.push('[');
                if negated {
                    out.push_str("^/");
                }
                let mut count = 0;
                let mut last = None;
                loop {
                    let ch = chars.next().ok_or(InvalidRule)?;
                    if ch == ']' && count > 0 {
                        break;
                    }
                    if matches!(ch, '/' | '[') {
                        return Err(InvalidRule);
                    }
                    if matches!(ch, '\\' | '^' | ']' | '&' | '~') {
                        out.push('\\');
                    }
                    if ch == '-'
                        && !negated
                        && last.is_some_and(|start| start < '/')
                        && chars.peek().is_some_and(|&end| end > '/' && end != ']')
                    {
                        out.push_str("-.");
                        let end = chars.next().expect("Range endpoint");
                        if end > '0' {
                            out.push_str("0-");
                        }
                        if matches!(end, '\\' | '^' | ']' | '&' | '~') {
                            out.push('\\');
                        }
                        out.push(end);
                        last = Some(end);
                    } else {
                        out.push(ch);
                        last = Some(ch);
                    }
                    count += 1;
                }
                out.push(']');
            }
            '{' if !braces => {
                braces = true;
                out.push_str("(?:");
            }
            '{' => return Err(InvalidRule),
            '}' if braces => {
                braces = false;
                out.push(')');
            }
            ',' if braces => out.push('|'),
            '\\' => out.push_str(&regex_lite::escape(
                &chars.next().ok_or(InvalidRule)?.to_string(),
            )),
            _ => out.push_str(&regex_lite::escape(&c.to_string())),
        }
    }
    if braces { Err(InvalidRule) } else { Ok(out) }
}

// These tests use Unix paths.
#[cfg(all(test, not(windows)))]
mod tests {
    use super::*;

    #[test]
    fn a_double_star_slash_matches_zero_or_more_directories() {
        let rule = Rule::glob("/w".into(), "**/.env*").unwrap();
        assert!(rule.covers(Path::new("/w/.env")));
        assert!(rule.covers(Path::new("/w/.env.local")));
        assert!(rule.covers(Path::new("/w/a/b/.env.production")));
        assert!(!rule.covers(Path::new("/w/x.env")));
        assert!(!rule.covers(Path::new("/w/a/x.env")));
        let nested = Rule::glob("/w".into(), "src/**/secret.txt").unwrap();
        assert!(nested.covers(Path::new("/w/src/secret.txt")));
        assert!(nested.covers(Path::new("/w/src/a/b/secret.txt")));
        assert!(!nested.covers(Path::new("/w/srcsecret.txt")));
    }

    #[test]
    fn bracket_ranges_cannot_match_a_path_separator() {
        let positive = Rule::glob("/project".into(), "n[.-0]m").unwrap();
        assert!(positive.covers(Path::new("/project/n.m")));
        assert!(positive.covers(Path::new("/project/n0m")));
        assert!(!positive.covers(Path::new("/project/n/m")));
        let negative = Rule::glob("/project".into(), "n[!.-0]m").unwrap();
        assert!(negative.covers(Path::new("/project/nλm")));
        assert!(!negative.covers(Path::new("/project/n.m")));
        assert!(!negative.covers(Path::new("/project/n/m")));
    }

    #[test]
    fn patterns_cover_paths_created_after_the_plan() {
        let rule = Rule::glob("/project".into(), "{cache,output}/**/secret?.[td]xt").unwrap();
        assert!(rule.covers(Path::new("/project/cache/one/two/secret1.txt/child")));
        assert!(!rule.covers(Path::new("/project/caches/one/secret1.txt")));
        assert!(!rule.covers(Path::new("/project/cache/one/secret.json")));
        assert!(!rule.covers(Path::new("/project2/cache/one/secret1.txt")));
        assert!(Rule::glob("/project".into(), "bad[").is_err());
    }
}

#[cfg(test)]
mod windows_tests {
    use super::*;

    #[test]
    fn windows_globs_split_at_slash_or_backslash() {
        assert_eq!(
            split_glob_for(r"C:\work\src\**\*.rs", true),
            Some((r"C:\work\src", r"**\*.rs"))
        );
        assert_eq!(split_glob_for(r"C:\*.rs", true), Some((r"C:\", "*.rs")));
        assert_eq!(
            split_glob_for(r"\\?\C:\*.rs", true),
            Some((r"\\?\C:\", "*.rs"))
        );
        assert_eq!(
            split_glob_for(r"\\?\UNC\server\share/src\*.rs", true),
            Some((r"\\?\UNC\server\share/src", "*.rs"))
        );
        assert_eq!(split_glob_for(r"\\?\C:\work", true), None);
        assert_eq!(split_glob_for(r"src\*.rs", true), Some(("src", "*.rs")));
    }

    #[test]
    fn windows_globs_match_only_the_intended_paths() {
        let recursive = rule_pattern(r"C:\work\src", r"**\*.rs", true).unwrap();
        let direct = rule_pattern(r"C:\work", "src/*.rs", true).unwrap();
        let unc = rule_pattern(r"\\server\share", r"src\[!0]?*.rs", true).unwrap();
        let matches = |pattern: &Regex, name| pattern.is_match(&glob_name(name, true));
        assert!(matches(&recursive, r"C:\work\src\a\b.rs"));
        assert!(matches(&recursive, r"C:\work\src/a/b.rs"));
        assert!(!matches(&recursive, r"C:\work\other\b.rs"));
        assert!(!matches(&recursive, r"D:\work\src\a\b.rs"));
        assert!(matches(&direct, r"C:\work\src\b.rs"));
        assert!(!matches(&direct, r"C:\work\src\a\b.rs"));
        assert!(matches(&unc, r"\\server\share\src\b1.rs"));
        assert!(!matches(&unc, r"\\server\share\src\01.rs"));
        assert!(!matches(&unc, r"\\server\share\src\b\1.rs"));
        assert!(!matches(&unc, r"\\server\other\src\b1.rs"));
    }

    #[test]
    fn windows_globs_reject_noncanonical_remainders() {
        for remainder in [
            r"..\*.rs",
            r".\*.rs",
            r"src\\*.rs",
            r"src/\*.rs",
            r"\*.rs",
            r"src\",
        ] {
            assert!(
                rule_pattern(r"C:\work", remainder, true).is_err(),
                "{remainder}"
            );
        }
    }
}
