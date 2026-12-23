//! The changelog, written from commit trailers.
//!
//! A `feat`, `fix` or `perf` commit carries `Changelog: <one sentence for users>` or
//! `Changelog: none`. A change that needs action from users also carries
//! `Breaking: <what to do>`. `.githooks/check-commit-message` enforces both forms.
//!
//!   vis-changelog draft [<from>..<to>]           print the section from the trailers
//!   vis-changelog release <version> [--date D]   write the section into CHANGELOG.md
//!   vis-changelog notes <version>                print one section: the release notes
//!   vis-changelog check                          the workspace version has its section

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::collections::BTreeMap;
use std::io::{self, Write as _};
use std::path::Path;
use std::process::Command;

const FILE: &str = "CHANGELOG.md";
const UNRELEASED: &str = "## [Unreleased]";
const LOCK: &str = "contract/engine/runtimes.lock";
/// Section headings in the order they print.
const KINDS: [&str; 5] = [
    "Breaking changes",
    "Added",
    "Changed",
    "Fixed",
    "Performance",
];
/// Commit types whose message must say what changes for users.
pub(crate) const NOTED_TYPES: [&str; 3] = ["feat", "fix", "perf"];

fn main() -> io::Result<()> {
    vis_dev::run(run)
}

fn run(root: &Path, args: &[&str]) -> io::Result<()> {
    match args {
        ["draft"] => draft(root, None),
        ["draft", range] => draft(root, Some(range)),
        ["release", version] => release(root, version, None),
        ["release", version, "--date", date] => release(root, version, Some(date)),
        ["notes", version] => {
            let text = read(root)?;
            let body = section(&text, &tag(version)).ok_or_else(|| {
                io::Error::other(format!("{FILE} has no section {}", tag(version)))
            })?;
            emit(&body)
        }
        ["check"] => check(root),
        _ => Err(io::Error::other(
            "usage: vis-changelog draft [<from>..<to>] | release <version> [--date YYYY-MM-DD] | notes <version> | check",
        )),
    }
}

/// One user-facing line from a commit.
#[derive(Debug, PartialEq, Eq)]
struct Entry {
    kind: &'static str,
    area: String,
    text: String,
    commit: String,
}

/// What the log of a range says: the entries, and the commits that should say something.
#[derive(Debug, Default, PartialEq, Eq)]
struct Log {
    entries: Vec<Entry>,
    missing: Vec<String>,
}

fn emit(text: &str) -> io::Result<()> {
    io::stdout().lock().write_all(text.as_bytes())
}

fn tag(version: &str) -> String {
    format!("v{}", version.trim_start_matches('v'))
}

fn read(root: &Path) -> io::Result<String> {
    std::fs::read_to_string(root.join(FILE))
}

fn git(root: &Path, args: &[&str]) -> io::Result<String> {
    let out = Command::new("git")
        .arg("-C")
        .arg(root)
        .args(args)
        .output()?;
    if !out.status.success() {
        return Err(io::Error::other(format!(
            "git {}: {}",
            args.join(" "),
            String::from_utf8_lossy(&out.stderr).trim()
        )));
    }
    String::from_utf8(out.stdout).map_err(io::Error::other)
}

/// The newest product tag before `to`, such as `v1.2.1`.
fn previous_tag(root: &Path, to: &str) -> io::Result<String> {
    Ok(git(
        root,
        &["describe", "--tags", "--abbrev=0", "--match", "v[0-9]*", to],
    )?
    .trim()
    .to_owned())
}

fn range(root: &Path, range: Option<&str>) -> io::Result<(String, String)> {
    match range.map(|range| range.split_once("..")) {
        Some(Some((from, to))) => Ok((
            from.to_owned(),
            if to.is_empty() { "HEAD" } else { to }.to_owned(),
        )),
        Some(None) => Err(io::Error::other("the range must be <from>..<to>")),
        None => Ok((previous_tag(root, "HEAD")?, "HEAD".to_owned())),
    }
}

fn draft(root: &Path, spec: Option<&str>) -> io::Result<()> {
    let (from, to) = range(root, spec)?;
    emit(&body(root, &from, &to)?)
}

/// The generated part of a section: the entries of `from..to` and the runtime pin changes.
fn body(root: &Path, from: &str, to: &str) -> io::Result<String> {
    // Unit and record separators cannot occur in a commit message that passed the checks.
    let raw = git(
        root,
        &[
            "log",
            "--no-merges",
            "--reverse",
            "--format=%h%x1f%s%x1f%(trailers:only,unfold)%x1e",
            &format!("{from}..{to}"),
        ],
    )?;
    let log = parse_log(&raw);
    if !log.missing.is_empty() {
        let mut err = io::stderr().lock();
        writeln!(
            err,
            "{} commits have no Changelog trailer; write their lines by hand under {UNRELEASED}:",
            log.missing.len()
        )?;
        for commit in &log.missing {
            writeln!(err, "  {commit}")?;
        }
    }
    let pins = |rev: &str| git(root, &["show", &format!("{rev}:{LOCK}")]).unwrap_or_default();
    let runtimes = runtime_changes(&pins(from), &pins(to));
    Ok(render(&log.entries, &runtimes))
}

fn parse_log(raw: &str) -> Log {
    let mut log = Log::default();
    for record in raw.split('\x1e') {
        let mut fields = record.trim_start_matches('\n').splitn(3, '\x1f');
        let (Some(commit), Some(subject), Some(trailers)) =
            (fields.next(), fields.next(), fields.next())
        else {
            continue;
        };
        let (kind, scope) = subject_type(subject);
        let mut said = false;
        for (key, value) in trailers.lines().filter_map(|line| line.split_once(':')) {
            let value = value.trim();
            let key = key.trim().to_ascii_lowercase();
            said |= key == "changelog";
            let Some(kind) = entry_kind(&key, value, kind) else {
                continue;
            };
            log.entries.push(Entry {
                kind,
                area: area(scope),
                text: value.to_owned(),
                commit: commit.to_owned(),
            });
        }
        if !said && NOTED_TYPES.contains(&kind) {
            log.missing.push(format!("{commit} {subject}"));
        }
    }
    log
}

/// The section of one trailer, or `None` for a trailer that adds no line.
fn entry_kind(key: &str, value: &str, kind: &str) -> Option<&'static str> {
    match key {
        "changelog" if !value.is_empty() && !value.eq_ignore_ascii_case("none") => {
            Some(section_kind(kind))
        }
        "breaking" if !value.is_empty() => Some(KINDS[0]),
        _ => None,
    }
}

/// `fix(companion): ...` gives `("fix", "companion")`.
fn subject_type(subject: &str) -> (&str, &str) {
    let head = subject.split_once(':').map_or("", |(head, _)| head);
    let head = head.trim_end_matches('!');
    match head.split_once('(') {
        Some((kind, scope)) => (kind, scope.trim_end_matches(')')),
        None => (head, ""),
    }
}

fn section_kind(kind: &str) -> &'static str {
    match kind {
        "feat" => KINDS[1],
        "fix" => KINDS[3],
        "perf" => KINDS[4],
        _ => KINDS[2],
    }
}

/// The name a reader knows for a commit scope.
fn area(scope: &str) -> String {
    let known = match scope {
        "companion" | "web" => "Companion",
        "tui" => "Terminal",
        "gateway" | "session" | "store" => "Gateway",
        "runtime" | "shell" | "tools" => "Runtime",
        "jail" | "sandbox" => "Jail",
        "views" | "apps" => "Live views",
        "council" | "subagents" => "Council",
        "contract" | "api" => "API",
        "sdk" => "SDK",
        "ext" | "extensions" | "mcp" => "Extensions",
        "release" | "install" | "update" | "agent" => "Install",
        "docs" | "manual" => "Manual",
        "provider" | "providers" | "model" | "router" => "Models",
        "speech" | "inference" => "Speech",
        _ => "",
    };
    if !known.is_empty() {
        return known.to_owned();
    }
    let mut chars = scope.chars();
    chars.next().map_or_else(String::new, |first| {
        first
            .to_uppercase()
            .chain(chars)
            .collect::<String>()
            .replace('-', " ")
    })
}

/// A line for each runtime whose pin changed: its repository and a link to the compare view.
fn runtime_changes(before: &str, after: &str) -> Vec<String> {
    let pins = |text: &str| -> BTreeMap<String, String> {
        text.lines()
            .filter(|line| !line.starts_with('#'))
            .filter_map(|line| line.split_once(' '))
            .map(|(url, commit)| {
                (
                    url.trim_end_matches('/').to_owned(),
                    commit.trim().to_owned(),
                )
            })
            .collect()
    };
    let short = |commit: &str| commit.chars().take(9).collect::<String>();
    let old = pins(before);
    pins(after)
        .into_iter()
        .filter_map(|(url, new)| {
            let name = url.rsplit('/').next().unwrap_or(&url).to_owned();
            match old.get(&url) {
                Some(was) if *was == new => None,
                Some(was) => Some(format!(
                    "{name}: [{} -> {}]({url}/compare/{was}...{new})",
                    short(was),
                    short(&new)
                )),
                None => Some(format!(
                    "{name}: [{}]({url}/commit/{new}) (new)",
                    short(&new)
                )),
            }
        })
        .collect()
}

fn render(entries: &[Entry], runtimes: &[String]) -> String {
    let mut out = String::new();
    for kind in KINDS {
        let mut rows: Vec<&Entry> = entries.iter().filter(|entry| entry.kind == kind).collect();
        if rows.is_empty() {
            continue;
        }
        // Stable sort: by area, and in commit order within an area.
        rows.sort_by(|a, b| a.area.cmp(&b.area));
        out.push_str(&format!("### {kind}\n\n"));
        for entry in rows {
            let area = if entry.area.is_empty() {
                String::new()
            } else {
                format!("{}: ", entry.area)
            };
            out.push_str(&format!(
                "- {area}{} <!-- {} -->\n",
                entry.text, entry.commit
            ));
        }
        out.push('\n');
    }
    if !runtimes.is_empty() {
        out.push_str("### Runtimes\n\n");
        for row in runtimes {
            out.push_str(&format!("- {row}\n"));
        }
        out.push('\n');
    }
    out
}

fn release(root: &Path, version: &str, date: Option<&str>) -> io::Result<()> {
    let version = tag(version);
    let text = read(root)?;
    if section(&text, &version).is_some() {
        return Err(io::Error::other(format!("{FILE} already has {version}")));
    }
    let from = previous_tag(root, "HEAD")?;
    let date = date.map_or_else(today, str::to_owned);
    let generated = body(root, &from, "HEAD")?;
    let text = insert_release(&text, &version, &date, &generated)?;
    std::fs::write(root.join(FILE), text)?;
    emit(&format!(
        "wrote {version} ({from}..HEAD) to {FILE}; read it before the commit\n"
    ))
}

/// Move the hand-written `[Unreleased]` text and the generated text into a new dated section.
fn insert_release(text: &str, version: &str, date: &str, generated: &str) -> io::Result<String> {
    let (before, rest) = text
        .split_once(UNRELEASED)
        .ok_or_else(|| io::Error::other(format!("{FILE} has no {UNRELEASED} section")))?;
    let (written, after) = rest
        .split_once("\n## ")
        .map_or((rest, String::new()), |(written, after)| {
            (written, format!("## {after}"))
        });
    let written = written.trim();
    let mut section = format!("{UNRELEASED}\n\n## [{version}] - {date}\n\n");
    if !written.is_empty() {
        section.push_str(written);
        section.push_str("\n\n");
    }
    section.push_str(generated);
    if !section.ends_with("\n\n") {
        section.push('\n');
    }
    Ok(format!("{before}{section}{after}"))
}

/// The text of one version's section, without its heading.
fn section(text: &str, version: &str) -> Option<String> {
    format!("\n{text}")
        .split("\n## [")
        .skip(1)
        .find_map(|part| {
            let (head, body) = part.split_once('\n').unwrap_or((part, ""));
            head.strip_prefix(version)?.strip_prefix(']')?;
            Some(format!("{}\n", body.trim()))
        })
}

fn workspace_version(manifest: &str) -> Option<&str> {
    let (_, package) = manifest.split_once("[workspace.package]")?;
    package
        .lines()
        .take_while(|line| !line.starts_with('['))
        .find_map(|line| {
            line.strip_prefix("version")?
                .trim()
                .strip_prefix('=')?
                .trim()
                .strip_prefix('"')?
                .strip_suffix('"')
        })
}

fn check(root: &Path) -> io::Result<()> {
    let text = read(root)?;
    let manifest = std::fs::read_to_string(root.join("Cargo.toml"))?;
    let version = workspace_version(&manifest)
        .ok_or_else(|| io::Error::other("Cargo.toml has no [workspace.package] version"))?;
    problems(&text, &tag(version)).map_or(Ok(()), |problem| Err(io::Error::other(problem)))
}

fn problems(text: &str, version: &str) -> Option<String> {
    if text.matches(UNRELEASED).count() != 1 {
        return Some(format!("{FILE} needs one {UNRELEASED} section"));
    }
    if section(text, version).is_none() {
        return Some(format!(
            "{FILE} has no section for {version}: run `cargo run --bin vis-changelog -- release {version}`"
        ));
    }
    let mut seen = std::collections::BTreeSet::new();
    for line in text.lines().filter(|line| line.starts_with("## [")) {
        if !seen.insert(line.split(']').next().unwrap_or(line)) {
            return Some(format!("{FILE} repeats {line}"));
        }
    }
    None
}

/// Today in UTC as `YYYY-MM-DD`.
fn today() -> String {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |since| since.as_secs());
    civil(i64::try_from(seconds / 86_400).unwrap_or(0))
}

/// Days since 1970-01-01 to a date (Howard Hinnant's civil_from_days).
#[expect(
    clippy::arithmetic_side_effects,
    reason = "days since 1970 for a present date stay far inside i64"
)]
fn civil(days: i64) -> String {
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = doy - (153 * mp + 2) / 5 + 1;
    let month = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = yoe + era * 400 + i64::from(month <= 2);
    format!("{year:04}-{month:02}-{day:02}")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(commit: &str, subject: &str, trailers: &str) -> String {
        format!("{commit}\x1f{subject}\x1f{trailers}\x1e\n")
    }

    #[test]
    fn trailers_become_entries_and_silent_fixes_are_listed() {
        let raw = [
            record(
                "aaa1111",
                "fix(companion): keep scroll",
                "Changelog: Companion keeps the scroll position.\nVis-Session: x\n",
            ),
            record(
                "bbb2222",
                "feat(gateway): add route",
                "Changelog: Add `GET /v1/x`.\nBreaking: Clients must send `y`.\n",
            ),
            record("ccc3333", "fix(ci): retry", "Changelog: none\n"),
            record("ddd4444", "fix(tui): wrap", "Vis-Session: x\n"),
            record("eee5555", "refactor(store): split", ""),
        ]
        .concat();
        let log = parse_log(&raw);
        assert_eq!(log.missing, ["ddd4444 fix(tui): wrap"]);
        let kinds: Vec<_> = log
            .entries
            .iter()
            .map(|entry| (entry.kind, entry.area.as_str()))
            .collect();
        assert_eq!(
            kinds,
            [
                ("Fixed", "Companion"),
                ("Added", "Gateway"),
                ("Breaking changes", "Gateway")
            ]
        );
        let text = render(&log.entries, &["rt: [a -> b](u)".to_owned()]);
        assert_eq!(
            text,
            "### Breaking changes\n\n- Gateway: Clients must send `y`. <!-- bbb2222 -->\n\n\
             ### Added\n\n- Gateway: Add `GET /v1/x`. <!-- bbb2222 -->\n\n\
             ### Fixed\n\n- Companion: Companion keeps the scroll position. <!-- aaa1111 -->\n\n\
             ### Runtimes\n\n- rt: [a -> b](u)\n\n"
        );
    }

    #[test]
    fn unknown_scopes_read_as_words() {
        assert_eq!(area("live-logic"), "Live logic");
        assert_eq!(area("tui"), "Terminal");
        assert_eq!(area(""), "");
        assert_eq!(subject_type("perf(companion)!: x"), ("perf", "companion"));
    }

    #[test]
    fn runtime_pins_compare_by_repository() {
        let before =
            "# pins\nhttps://g.test/B/one 1111111111aa\nhttps://g.test/B/two 2222222222bb\n";
        let after = "# pins\nhttps://g.test/B/one 3333333333cc\nhttps://g.test/B/two 2222222222bb\nhttps://g.test/B/three 4444444444dd\n";
        assert_eq!(
            runtime_changes(before, after),
            [
                "one: [111111111 -> 333333333](https://g.test/B/one/compare/1111111111aa...3333333333cc)",
                "three: [444444444](https://g.test/B/three/commit/4444444444dd) (new)",
            ]
        );
    }

    #[test]
    fn release_moves_unreleased_text_into_the_section() {
        let text = "# Changelog\n\n## [Unreleased]\n\nOne big thing.\n\n## [v1.0.0] - 2026-01-01\n\n- Old.\n";
        let out = insert_release(
            text,
            "v1.1.0",
            "2026-02-02",
            "### Fixed\n\n- A. <!-- a -->\n\n",
        )
        .unwrap();
        assert_eq!(
            out,
            "# Changelog\n\n## [Unreleased]\n\n## [v1.1.0] - 2026-02-02\n\nOne big thing.\n\n\
             ### Fixed\n\n- A. <!-- a -->\n\n## [v1.0.0] - 2026-01-01\n\n- Old.\n"
        );
        assert_eq!(
            section(&out, "v1.1.0").unwrap(),
            "One big thing.\n\n### Fixed\n\n- A. <!-- a -->\n"
        );
        assert_eq!(section(&out, "v1.0.0").unwrap(), "- Old.\n");
        assert_eq!(section(&out, "v1.0").as_deref(), None);
        assert_eq!(problems(&out, "v1.1.0"), None);
        assert!(problems(&out, "v1.2.0").is_some());
        assert!(problems("## [v1.0.0]\n", "v1.0.0").is_some());
    }

    #[test]
    fn versions_and_dates() {
        let manifest = "[workspace]\nmembers = []\n\n[workspace.package]\nedition = \"2024\"\nversion = \"1.2.1\"\n";
        assert_eq!(workspace_version(manifest), Some("1.2.1"));
        assert_eq!(tag("1.2.1"), "v1.2.1");
        assert_eq!(tag("v1.2.1"), "v1.2.1");
        assert_eq!(civil(0), "1970-01-01");
        assert_eq!(civil(20_798), "2026-12-11");
    }
}
