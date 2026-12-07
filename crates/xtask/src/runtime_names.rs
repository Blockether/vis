//! Keep runtime names out of neutral code and limit existing names elsewhere.

use serde_json::{Value, json};
use std::{collections::BTreeMap, fs, io, path::Path, process::Command};
use vis_codec::etag::sha256_hex;

const BASELINE: &str = "tools/runtime-names.json";
const DISTRIBUTION: &str = "contract/engine/resources/META-INF/vis/distribution.json";
const WORDS: &[&str] = &["babashka", "bb.edn", "python", "pyproject"];
const NAMESPACES: &[&str] = &["babashka.fs", "babashka.process", "babashka.http-client"];
const COORDINATES: &[&str] = &[
    "babashka/fs",
    "babashka/process",
    "org.babashka/http-client",
];
const CRATES: &[&str] = &[
    "vis-core",
    "vis-engine",
    "vis-events",
    "vis-tools",
    "vis-guest",
    "vis-contract",
];

#[derive(Default)]
struct Scan {
    named: Vec<String>,
    // Exact old lines in neutral files. A line cannot move to a new file.
    neutral: BTreeMap<String, BTreeMap<String, usize>>,
    other: BTreeMap<String, usize>,
}

pub(crate) fn check(root: &Path, lower: bool) -> io::Result<()> {
    let mut value: Value = serde_json::from_slice(&fs::read(root.join(BASELINE))?)?;
    let allowed = Scan {
        named: serde_json::from_value(value["named"].take())?,
        neutral: serde_json::from_value(value["neutral"].take())?,
        other: serde_json::from_value(value["other"].take())?,
    };
    let present = scan(root)?;
    let bad = violations(&allowed, &present);
    if !bad.is_empty() {
        return Err(io::Error::other(bad.join("\n")));
    }
    if lower {
        let mut bytes = serde_json::to_vec_pretty(
            &json!({"named": present.named, "neutral": present.neutral, "other": present.other}),
        )?;
        bytes.push(b'\n');
        fs::write(root.join(BASELINE), bytes)?;
    }
    println!(
        "Runtime names: {} fixed neutral lines, {} other words, {} existing named paths",
        present
            .neutral
            .values()
            .flat_map(|file| file.values())
            .sum::<usize>(),
        present.other.values().sum::<usize>(),
        present.named.len()
    );
    Ok(())
}

fn scan(root: &Path) -> io::Result<Scan> {
    let out = Command::new("git")
        .args([
            "ls-files",
            "-z",
            "--cached",
            "--others",
            "--exclude-standard",
        ])
        .current_dir(root)
        .output()?;
    if !out.status.success() {
        return Err(io::Error::other("Cannot list the repository files."));
    }
    let paths = std::str::from_utf8(&out.stdout).map_err(io::Error::other)?;
    let mut paths: Vec<_> = paths.split('\0').filter(|path| !path.is_empty()).collect();
    paths.sort_unstable();
    paths.dedup();
    let mut scan = Scan::default();
    for path in paths {
        if [
            BASELINE,
            "contract/engine/runtimes.lock",
            "tests/golden/runtimes.lock",
            "crates/xtask/src/runtime_names.rs",
        ]
        .contains(&path)
            || sdk_recording(path)
        {
            continue;
        }
        let full = root.join(path);
        let metadata = match fs::symlink_metadata(&full) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => continue,
            result => result?,
        };
        if WORDS
            .iter()
            .any(|word| path.to_ascii_lowercase().contains(word))
        {
            scan.named.push(path.into());
        }
        let text = if metadata.is_symlink() {
            fs::read_link(&full)?.to_string_lossy().into_owned()
        } else if metadata.is_file() {
            let Ok(text) = String::from_utf8(fs::read(&full)?) else {
                continue;
            };
            if text.contains('\0') {
                continue;
            }
            text
        } else {
            continue;
        };
        let text = if path == DISTRIBUTION {
            let mut value: serde_json::Value = serde_json::from_str(&text)?;
            if value["runtime"].is_string() {
                value["runtime"] = serde_json::Value::Null;
            }
            serde_json::to_string_pretty(&value)?
        } else {
            text
        };
        if neutral(path) {
            for line in text.lines().filter(|line| count(line) != 0) {
                *scan
                    .neutral
                    .entry(path.into())
                    .or_default()
                    .entry(sha256_hex(line.as_bytes()))
                    .or_default() += 1;
            }
        } else {
            let n = count(&text);
            if n != 0 {
                scan.other.insert(path.into(), n);
            }
        }
    }
    Ok(scan)
}

// These files contain recorded golden exchanges, not contract or gateway code.
fn sdk_recording(path: &str) -> bool {
    path == "contract/fixtures/sdk-exchanges.json"
        || path
            .strip_prefix("contract/fixtures/sdk-exchanges.json.parts/")
            .is_some_and(|name| {
                name == "manifest.json"
                    || name.strip_suffix(".part").is_some_and(|index| {
                        index.len() == 4 && index.bytes().all(|c| c.is_ascii_digit())
                    })
            })
}

fn neutral(path: &str) -> bool {
    path.starts_with("contract/")
        || path
            .strip_prefix("crates/")
            .and_then(|path| path.split_once('/'))
            .and_then(|(_, path)| path.split_once('/'))
            .is_some_and(|(name, _)| CRATES.contains(&name))
}

fn violations(allowed: &Scan, present: &Scan) -> Vec<String> {
    let mut bad = Vec::new();
    for path in &present.named {
        if !allowed.named.contains(path) {
            bad.push(format!("New runtime name in path: {path}"));
        }
    }
    for (path, lines) in &present.neutral {
        let old = allowed.neutral.get(path);
        if lines
            .iter()
            .any(|(hash, n)| *n > old.and_then(|m| m.get(hash)).copied().unwrap_or(0))
        {
            bad.push(format!("New runtime name in neutral file: {path}"));
        }
    }
    for (path, n) in &present.other {
        let old = allowed.other.get(path).copied().unwrap_or(0);
        if *n > old {
            bad.push(format!("Runtime name count increased: {path}: {n} > {old}"));
        }
    }
    bad
}

fn count(text: &str) -> usize {
    let lower = text.to_ascii_lowercase();
    let mut at = 0;
    let mut n = 0;
    while at < text.len() {
        let Some(ch) = text[at..].chars().next() else {
            break;
        };
        let word = |c: char| c.is_alphanumeric() || c == '_';
        let boundary = text[..at]
            .chars()
            .next_back()
            .is_none_or(|c| !word(c) && !matches!(c, '.' | '/' | '-'));
        let exempt = boundary
            .then(|| {
                NAMESPACES.iter().chain(COORDINATES).find(|name| {
                    text[at..].strip_prefix(**name).is_some_and(|after| {
                        let mut tail = after.chars();
                        match tail.next() {
                            Some('.') => tail
                                .next()
                                .is_none_or(|c| !word(c) && !matches!(c, '.' | '/' | '-')),
                            Some('/') => NAMESPACES.contains(name),
                            Some(c) => !word(c) && c != '-',
                            None => true,
                        }
                    })
                })
            })
            .flatten();
        if let Some(name) = exempt {
            at += name.len();
        } else if let Some(name) = WORDS.iter().find(|name| lower[at..].starts_with(**name)) {
            n += 1;
            at += name.len();
        } else {
            at += ch.len_utf8();
        }
    }
    n
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exact_library_names_only() {
        assert_eq!(
            count("babashka.fs, babashka.process, babashka.http-client."),
            0
        );
        assert_eq!(
            count("babashka.fs/file babashka/fs babashka/process org.babashka/http-client"),
            0
        );
        assert_eq!(
            count("Babashka babashka.fsw org.babashka.fs babashka.process.extra babashka/fs-extra"),
            5
        );
        assert_eq!(count("λ PyProJeCT.toml pythonic BB.EDN"), 3);
    }

    #[test]
    fn skip_only_the_recorded_sdk_answer() {
        assert!(sdk_recording("contract/fixtures/sdk-exchanges.json"));
        assert!(sdk_recording(
            "contract/fixtures/sdk-exchanges.json.parts/0000.part"
        ));
        assert!(!sdk_recording(
            "contract/fixtures/sdk-exchanges.json.parts/new.part"
        ));
        assert!(!sdk_recording("contract/fixtures/gateway-stream.json"));
    }

    #[test]
    fn names_cannot_move_or_grow() {
        let mut old = Scan {
            named: vec!["old".into()],
            ..Default::default()
        };
        old.neutral
            .insert("one".into(), BTreeMap::from([("hash".into(), 1)]));
        old.other.insert("two".into(), 1);
        assert!(violations(&old, &Scan::default()).is_empty());
        let mut present = Scan {
            named: vec!["new".into()],
            ..Default::default()
        };
        present
            .neutral
            .insert("one".into(), BTreeMap::from([("hash".into(), 2)]));
        present.other.insert("three".into(), 1);
        assert_eq!(violations(&old, &present).len(), 3);
    }
}
