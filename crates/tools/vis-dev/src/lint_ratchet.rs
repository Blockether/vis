//! Count the strict Clippy lints in non-test code and refuse a count that goes up.
//!
//! The lints in `LINTS` have findings today, so `Cargo.toml` cannot deny them yet.
//! `tools/lint-ratchet.json` keeps the count per OS, lint and crate. A count can go down
//! (then run `--lower`) but never up. When a lint has no finding in each crate,
//! move it to `deny` in `[workspace.lints]` and remove it here.

use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs, io,
    io::BufRead as _,
    path::Path,
    process::{Command, Stdio},
};

const BASELINE: &str = "tools/lint-ratchet.json";
/// `indexing_slicing` with a string literal key. See `keyed`.
const KEYED: &str = "clippy::indexing_slicing_keyed";

/// The ratchet lints: Clippy lints first, then rustc lints. Keep each part sorted.
pub(crate) const LINTS: &[&str] = &[
    "clippy::allow_attributes",
    "clippy::allow_attributes_without_reason",
    "clippy::arithmetic_side_effects",
    "clippy::as_conversions",
    "clippy::bool_to_int_with_if",
    "clippy::cast_lossless",
    "clippy::cast_possible_truncation",
    "clippy::cast_possible_wrap",
    "clippy::cast_precision_loss",
    "clippy::cast_sign_loss",
    "clippy::cognitive_complexity",
    "clippy::excessive_nesting",
    "clippy::exit",
    "clippy::expect_used",
    "clippy::if_not_else",
    "clippy::indexing_slicing",
    "clippy::items_after_statements",
    "clippy::large_stack_arrays",
    "clippy::let_underscore_must_use",
    "clippy::manual_let_else",
    "clippy::match_same_arms",
    "clippy::match_wildcard_for_single_variants",
    "clippy::multiple_unsafe_ops_per_block",
    "clippy::needless_continue",
    "clippy::needless_pass_by_value",
    "clippy::option_if_let_else",
    "clippy::option_option",
    "clippy::panic",
    "clippy::panic_in_result_fn",
    "clippy::print_stderr",
    "clippy::print_stdout",
    "clippy::redundant_clone",
    "clippy::single_match_else",
    "clippy::string_slice",
    "clippy::struct_excessive_bools",
    "clippy::too_many_lines",
    "clippy::trivially_copy_pass_by_ref",
    "clippy::undocumented_unsafe_blocks",
    "clippy::unnecessary_wraps",
    "clippy::unreachable",
    "clippy::unused_self",
    "clippy::unwrap_in_result",
    "clippy::unwrap_used",
    "clippy::useless_let_if_seq",
    "clippy::wildcard_enum_match_arm",
    "unreachable_pub",
    "unused_qualifications",
];

/// Each run is one feature set. The diagnostics of all runs are merged.
/// The terminal client crates have their own lint set (`apps/vis-tui/AGENTS.md`).
const RUNS: &[&[&str]] = &[&[
    "--workspace",
    "--exclude",
    "vis-tui",
    "--exclude",
    "vis-tui-wire",
    "--exclude",
    "vis-tui-grid",
    "--exclude",
    "vis-tui-text",
    "--exclude",
    "vis-tui-width",
    "--exclude",
    "vis-tui-syntax",
    "--exclude",
    "vis-tui-mermaid",
    "--exclude",
    "vis-tui-theme",
    "--lib",
    "--bins",
]];

type Counts = BTreeMap<String, BTreeMap<String, usize>>;

/// Run only on explicitly selected packages. Never lower a partial baseline.
pub fn packages(root: &Path, names: &[&str]) -> io::Result<()> {
    if names.is_empty()
        || names.iter().any(|name| {
            name.is_empty()
                || !name
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
        })
    {
        return Err(io::Error::other("usage: vis-lint-packages <package>..."));
    }
    let mut args = vec!["--locked", "--lib", "--bins"];
    for name in names {
        args.extend(["-p", name]);
    }
    let baseline: BTreeMap<String, Counts> =
        serde_json::from_slice(&fs::read(root.join(BASELINE))?)?;
    let os = std::env::consts::OS;
    let allowed = baseline
        .get(os)
        .ok_or_else(|| io::Error::other(format!("No lint counts for {os}")))?;
    let present = scan(root, None, &[&args], false)?;
    reject_increases(os, &compare(allowed, &present).0)
}

fn reject_increases(os: &str, up: &[String]) -> io::Result<()> {
    if up.is_empty() {
        return Ok(());
    }
    Err(io::Error::other(format!(
        "Lint count went up on {os}. Fix the new findings in non-test code:\n{}",
        up.join("\n")
    )))
}

/// `lint-ratchet [--lower] [--target <triple>]`. Each OS has its own counts:
/// code under `cfg(target_os)` differs.
pub fn workspace(root: &Path, args: &[&str]) -> io::Result<()> {
    let (lower, target) = match args {
        [] => (false, None),
        ["--lower"] => (true, None),
        ["--target", target] => (false, Some(*target)),
        ["--lower", "--target", target] | ["--target", target, "--lower"] => (true, Some(*target)),
        _ => {
            return Err(io::Error::other(
                "usage: vis-lint-ratchet [--lower] [--target <triple>]",
            ));
        }
    };
    let os = target.map_or(std::env::consts::OS, target_os);
    let mut baseline: BTreeMap<String, Counts> =
        serde_json::from_slice(&fs::read(root.join(BASELINE))?)?;
    let allowed = baseline.get(os).ok_or_else(|| {
        io::Error::other(format!(
            "{BASELINE} has no counts for {os}. Run the ratchet on {os} with --lower once."
        ))
    });
    let present = scan(root, target, RUNS, true)?;
    let (up, down) = match &allowed {
        Ok(allowed) => compare(allowed, &present),
        Err(_) if lower => (Vec::new(), Vec::new()),
        Err(error) => return Err(io::Error::other(error.to_string())),
    };
    reject_increases(os, &up)?;
    if lower {
        baseline.insert(os.into(), present.clone());
        let mut bytes = serde_json::to_vec_pretty(&json!(baseline))?;
        bytes.push(b'\n');
        fs::write(root.join(BASELINE), bytes)?;
    } else if !down.is_empty() {
        println!(
            "Lint count went down on {os}. Lower the baseline: cargo run --bin vis-lint-ratchet -- --lower\n{}",
            down.join("\n")
        );
    }
    for lint in LINTS.iter().chain([&KEYED]) {
        let total: usize = present.get(*lint).map_or(0, |m| m.values().sum());
        println!("{total:>6} {lint}");
    }
    Ok(())
}

fn target_os(triple: &str) -> &'static str {
    ["linux", "windows", "android", "ios", "freebsd"]
        .into_iter()
        .find(|os| triple.contains(os))
        .unwrap_or(if triple.contains("apple-darwin") {
            "macos"
        } else {
            "other"
        })
}

fn compare(allowed: &Counts, present: &Counts) -> (Vec<String>, Vec<String>) {
    let (mut up, mut down) = (Vec::new(), Vec::new());
    for lint in LINTS.iter().chain([&KEYED]) {
        let old = allowed.get(*lint);
        let new = present.get(*lint);
        let crates: BTreeSet<&String> = old
            .into_iter()
            .chain(new)
            .flat_map(BTreeMap::keys)
            .collect();
        for krate in crates {
            let was = old.and_then(|m| m.get(krate)).copied().unwrap_or(0);
            let now = new.and_then(|m| m.get(krate)).copied().unwrap_or(0);
            let row = format!("  {lint} {krate}: {was} -> {now}");
            match now.cmp(&was) {
                std::cmp::Ordering::Greater => up.push(row),
                std::cmp::Ordering::Less => down.push(row),
                std::cmp::Ordering::Equal => {}
            }
        }
    }
    (up, down)
}

fn scan(
    root: &Path,
    target: Option<&str>,
    runs: &[&[&str]],
    workspace: bool,
) -> io::Result<Counts> {
    let mut flags = Vec::new();
    for lint in LINTS {
        flags.extend(["-W", lint]);
    }
    let dir = workspace.then(|| crate::build_dir(root).join("lint-ratchet"));
    let mut seen = BTreeSet::new();
    let mut counts = Counts::new();
    for run in runs {
        // A separate dir under the build dir keeps the cache of the -D warnings Clippy run.
        let mut child = Command::new(env!("CARGO"))
            .args(["clippy", "--quiet", "--message-format=json"])
            .args(dir.as_ref().map(|_| "--target-dir"))
            .args(&dir)
            .args(
                target
                    .map(|target| ["--target", target])
                    .into_iter()
                    .flatten(),
            )
            .args(*run)
            .arg("--")
            .args(&flags)
            .current_dir(root)
            .stdout(Stdio::piped())
            .spawn()?;
        let stdout = child
            .stdout
            .take()
            .ok_or_else(|| io::Error::other("No Clippy output."))?;
        for line in io::BufReader::new(stdout).lines() {
            let message: Value = match serde_json::from_str(&line?) {
                Ok(value) => value,
                Err(_) => continue,
            };
            if let Some((lint, krate, key)) = finding(&message)
                && seen.insert(key)
            {
                *counts.entry(lint).or_default().entry(krate).or_default() += 1;
            }
        }
        if !child.wait()?.success() {
            return Err(io::Error::other("Clippy failed. Run it to see the errors."));
        }
    }
    Ok(counts)
}

fn finding(message: &Value) -> Option<(String, String, String)> {
    if message["reason"] != "compiler-message" {
        return None;
    }
    let lint = message["message"]["code"]["code"].as_str()?;
    if !LINTS.contains(&lint) {
        return None;
    }
    let spans = message["message"]["spans"].as_array()?;
    let span = spans
        .iter()
        .find(|span| span["is_primary"] == true)
        .or_else(|| spans.first())?;
    let krate = package_name(message["package_id"].as_str()?)?;
    let lint = if lint == "clippy::indexing_slicing" && keyed(span) {
        KEYED
    } else {
        lint
    };
    let key = format!(
        "{lint} {} {}:{}",
        span["file_name"].as_str()?,
        span["line_start"],
        span["column_start"]
    );
    Some((lint.into(), krate, key))
}

/// The text of a span, such as `value["id"]`.
fn snippet(span: &Value) -> String {
    let lines = span["text"]
        .as_array()
        .map(Vec::as_slice)
        .unwrap_or_default();
    let last = lines.len().saturating_sub(1);
    lines
        .iter()
        .enumerate()
        .map(|(n, line)| {
            let text = line["text"].as_str().unwrap_or_default();
            let from = usize::try_from(line["highlight_start"].as_u64().unwrap_or(1))
                .unwrap_or(1)
                .saturating_sub(1);
            let to = usize::try_from(line["highlight_end"].as_u64().unwrap_or(1))
                .unwrap_or(1)
                .saturating_sub(1);
            let (from, to) = if n == last {
                (from, to)
            } else {
                (from, text.len())
            };
            text.get(from..to).unwrap_or_default().to_owned()
        })
        .collect()
}

/// An index with a string literal: `value["id"]`. On a JSON value a read gives null
/// and cannot panic, so it is counted apart from positional indexing.
fn keyed(span: &Value) -> bool {
    let text = snippet(span);
    let text = text.trim_end();
    text.ends_with("\"]") && text.contains("[\"")
}

/// `path+file:///a/crates/gateway/vis-gateway-core#0.0.1` or `...#vis-gateway-core@0.0.1` -> `vis-gateway-core`.
fn package_name(id: &str) -> Option<String> {
    let (path, fragment) = id.split_once('#')?;
    let name = match fragment.split_once('@') {
        Some((name, _)) => name,
        None => path.rsplit('/').next()?,
    };
    Some(name.into())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn package_names_from_both_id_forms() {
        for (id, name) in [
            (
                "path+file:///w/crates/gateway/vis-gateway-core#0.0.1",
                "vis-gateway-core",
            ),
            ("path+file:///w/crates/tools/vis-dev#vis-x@0.0.1", "vis-x"),
        ] {
            assert_eq!(package_name(id).as_deref(), Some(name), "{id}");
        }
    }

    #[test]
    fn a_string_key_is_counted_apart() {
        let span = |text: &str, from: u64, to: u64| json!({"text":[{"text":text,"highlight_start":from,"highlight_end":to}]});
        for (text, from, to, expected) in [
            ("let a = row[\"id\"];", 9, 18, true),
            ("let a = rows[0];", 9, 16, false),
            ("let a = &s[..n];", 10, 16, false),
        ] {
            assert_eq!(keyed(&span(text, from, to)), expected, "{text}");
        }
    }

    #[test]
    fn os_from_target() {
        for (target, os) in [
            ("x86_64-unknown-linux-gnu", "linux"),
            ("aarch64-apple-darwin", "macos"),
            ("x86_64-pc-windows-msvc", "windows"),
        ] {
            assert_eq!(target_os(target), os, "{target}");
        }
    }

    #[test]
    fn only_a_higher_count_fails() {
        let base: Counts = serde_json::from_value(
            json!({"clippy::panic": {"a": 2, "b": 1}, "clippy::unwrap_used": {"a": 1}}),
        )
        .unwrap();
        let now: Counts = serde_json::from_value(
            json!({"clippy::panic": {"a": 1, "c": 1}, "clippy::unwrap_used": {"a": 1}}),
        )
        .unwrap();
        let (up, down) = compare(&base, &now);
        assert_eq!(up, ["  clippy::panic c: 0 -> 1"]);
        assert_eq!(
            down,
            ["  clippy::panic a: 2 -> 1", "  clippy::panic b: 1 -> 0"]
        );
    }
}
