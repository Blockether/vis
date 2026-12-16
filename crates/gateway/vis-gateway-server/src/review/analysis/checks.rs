//! Review checks on the visible patch and approved session language tools.
use std::{
    path::Path,
    time::{Duration, Instant},
};

use serde_json::{Value, json};
use vis_gateway_core::{Gateway, store::SessionFacts, turns::Turns};

use super::Finding;

const LARGE: u64 = 1024 * 1024;
const FINDINGS_LIMIT: usize = 256;
const TOOL_REPLY_LIMIT: usize = 512 * 1024;
const NO_NEWLINE: &str = "\\ No newline at end of file";

#[derive(Default)]
struct Hunk {
    line: u64,
    old: u64,
    new: u64,
}

impl Hunk {
    fn parse(row: &str) -> Option<Self> {
        let (ranges, _) = row.strip_prefix("@@ -")?.split_once(" @@")?;
        let (old, new) = ranges.split_once(" +")?;
        let (_, old) = range(old)?;
        let (line, new) = range(new)?;
        Some(Self { line, old, new })
    }
}

fn range(text: &str) -> Option<(u64, u64)> {
    let (line, count) = text.split_once(',').unwrap_or((text, "1"));
    Some((line.parse().ok()?, count.parse().ok()?))
}

fn new_lines(patch: &str) -> impl Iterator<Item = (u64, bool, &str, bool)> {
    let mut hunk = Hunk::default();
    let mut rows = patch.lines().peekable();
    std::iter::from_fn(move || {
        while let Some(row) = rows.next() {
            if let Some(next) = Hunk::parse(row) {
                hunk = next;
                continue;
            }
            let (added, text) = match row.split_at_checked(1) {
                Some(("-", _)) if hunk.old > 0 => {
                    hunk.old = hunk.old.saturating_sub(1);
                    continue;
                }
                Some((" ", text)) if hunk.old > 0 && hunk.new > 0 => {
                    hunk.old = hunk.old.saturating_sub(1);
                    (false, text)
                }
                Some(("+", text)) if hunk.new > 0 => (true, text),
                _ => continue,
            };
            let line = hunk.line;
            hunk.line = hunk.line.saturating_add(1);
            hunk.new = hunk.new.saturating_sub(1);
            return Some((line, added, text, rows.peek() == Some(&NO_NEWLINE)));
        }
        None
    })
}

pub(super) fn added_lines(patch: &str) -> impl Iterator<Item = (u64, &str)> {
    new_lines(patch).filter_map(|(line, added, text, _)| added.then_some((line, text)))
}

pub(super) fn binary_marker(row: &str) -> bool {
    matches!(
        row,
        "GIT binary patch" | "Binary file or saved content unavailable."
    ) || (row.starts_with("Binary files ") && row.ends_with(" differ"))
}

pub(super) fn secret_like(text: &str) -> bool {
    const PREFIXES: &[(&str, usize)] = &[
        ("AKIA", 16),
        ("ASIA", 16),
        ("ghp_", 36),
        ("gho_", 36),
        ("ghu_", 36),
        ("ghs_", 36),
        ("ghr_", 36),
        ("github_pat_", 22),
        ("xoxb-", 10),
        ("xoxa-", 10),
        ("xoxp-", 10),
        ("xoxr-", 10),
        ("xoxs-", 10),
        ("sk-", 20),
        ("AIza", 35),
    ];
    (text.contains("-----BEGIN ") && text.contains("PRIVATE KEY-----"))
        || PREFIXES.iter().any(|&(prefix, min)| {
            text.match_indices(prefix).any(|(start, _)| {
                let start = start.saturating_add(prefix.len());
                text.as_bytes()
                    .get(start..start.saturating_add(min))
                    .is_some_and(|tail| {
                        tail.iter()
                            .copied()
                            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_'))
                    })
            })
        })
}

fn extension(path: &str) -> String {
    Path::new(path)
        .extension()
        .and_then(|ext| ext.to_str())
        .unwrap_or_default()
        .to_ascii_lowercase()
}

fn debug_code(ext: &str, text: &str) -> bool {
    let text = text.trim();
    match ext {
        "py" | "pyi" => {
            text.contains("breakpoint()")
                || text.contains("pdb.set_trace(")
                || text.starts_with("import pdb")
                || text.starts_with("import ipdb")
        }
        "js" | "jsx" | "ts" | "tsx" | "mjs" | "cjs" => {
            matches!(text, "debugger" | "debugger;") || text.contains("console.log(")
        }
        "clj" | "cljs" | "cljc" | "bb" => text.contains("(prn "),
        "rs" => text.contains("dbg!("),
        _ => false,
    }
}

fn inspect_line(path: &str, ext: &str, line: u64, text: &str, findings: &mut Vec<Finding>) {
    let mut add = |body| findings.push(Finding::new(path, line, body));
    if text == "======="
        || ["<<<<<<< ", ">>>>>>> ", "||||||| "]
            .into_iter()
            .any(|prefix| text.starts_with(prefix))
    {
        add("A merge conflict marker is added.");
    }
    if secret_like(text) {
        add("This line looks like it contains a secret.");
    }
    if debug_code(ext, text) {
        add("Debugging code is added.");
    }
    if text
        .split(|c: char| !c.is_alphanumeric() && c != '_')
        .any(|word| matches!(word, "TODO" | "FIXME" | "XXX" | "HACK"))
    {
        add("A TODO or similar note is added.");
    }
    if !matches!(ext, "md" | "markdown") && text.ends_with([' ', '\t']) {
        add("The line ends with spaces or tabs.");
    }
}

fn deleted(file: &Value, patch: &str) -> bool {
    file["status"] == "deleted"
        || patch
            .lines()
            .take_while(|row| !row.starts_with("@@ "))
            .any(|row| row == "+++ /dev/null")
}

pub(super) fn diff(files: &[Value]) -> Vec<Finding> {
    let mut findings = Vec::new();
    for file in files {
        let Some(path) = file["path"].as_str() else {
            continue;
        };
        let patch = file["diff"].as_str().unwrap_or_default();
        if deleted(file, patch) {
            continue;
        }
        let ext = extension(path);
        if file["binary"].as_bool() == Some(true) || patch.lines().any(binary_marker) {
            findings.push(Finding::new(
                path,
                0,
                "Binary file or content unavailable for text checks.",
            ));
        }
        let mut added_bytes = 0u64;
        let mut missing_newline = false;
        for (line, added, text, no_newline) in new_lines(patch) {
            missing_newline |= no_newline;
            if !added {
                continue;
            }
            let len = u64::try_from(text.len()).unwrap_or(u64::MAX);
            added_bytes = added_bytes
                .saturating_add(len)
                .saturating_add(u64::from(!no_newline));
            inspect_line(path, &ext, line, text, &mut findings);
            if findings.len() >= FINDINGS_LIMIT {
                break;
            }
        }
        if missing_newline {
            findings.push(Finding::new(
                path,
                0,
                "The file does not end with a newline.",
            ));
        }
        let bytes = file["size"].as_u64().unwrap_or(added_bytes);
        if bytes > LARGE {
            findings.push(Finding::new(
                path,
                0,
                format!("The file is at least {} KiB.", bytes / 1024),
            ));
        }
        if findings.len() >= FINDINGS_LIMIT {
            break;
        }
    }
    findings.truncate(FINDINGS_LIMIT);
    findings
}

#[derive(Clone, Copy)]
enum Verb {
    Check,
    Format,
    Tests,
}

impl Verb {
    fn name(self) -> &'static str {
        match self {
            Self::Check => "check",
            Self::Format => "format",
            Self::Tests => "run_tests",
        }
    }

    fn arguments(self, paths: &[&str], root: &str) -> Value {
        match self {
            Self::Check => json!({"paths": paths, "cwd": root}),
            Self::Format => json!({"paths": paths, "cwd": root, "dry": true}),
            Self::Tests => json!({"cwd": root, "timeout_s": 120}),
        }
    }
}

struct Block<'a> {
    turns: &'a dyn Turns,
    sid: &'a str,
    activation: &'a str,
}

impl Drop for Block<'_> {
    fn drop(&mut self) {
        self.turns.end_block(self.sid, self.activation);
    }
}

fn tool_block(tool: &str, verb: Verb, arguments: &Value) -> String {
    // Encode data twice so filenames cannot become source or change the call.
    let quoted = json!(arguments.to_string());
    format!(
        "print(__import__('json').dumps(await {tool}.{}(**__import__('json').loads({quoted}))))",
        verb.name()
    )
}

async fn call(gateway: &Gateway, facts: &SessionFacts, code: String) -> Option<Value> {
    let sid = &facts.session.id;
    let activation = gateway.ports().random.uuid()?;
    let turns = gateway.services().turns.as_ref();
    turns.begin_block(sid, &activation);
    let _hold = Block {
        turns,
        sid,
        activation: &activation,
    };
    let (output, failed) = tokio::time::timeout(
        Duration::from_secs(130),
        gateway
            .services()
            .sessions
            .run_block(facts.clone(), activation.clone(), code),
    )
    .await
    .ok()?
    .ok()?;
    if failed || output.len() > TOOL_REPLY_LIMIT {
        return None;
    }
    serde_json::from_str(output.trim().lines().last()?).ok()
}

fn worktree_path<'a>(root: &Path, text: &'a str) -> Option<&'a str> {
    let path = Path::new(text);
    let relative = if path.is_absolute() {
        path.strip_prefix(root).ok()?
    } else {
        path
    };
    let path = relative.to_str()?;
    (!path.is_empty()
        && path.split('/').all(|part| !matches!(part, "" | "." | ".."))
        && (!cfg!(windows) || !path.contains([':', '\\']))
        && !path.contains(['\n', '\r', '\0']))
    .then_some(path)
}

fn rows(result: &Value) -> impl Iterator<Item = &Value> {
    result.as_array().into_iter().flatten()
}

fn add_tool_findings(
    tool: &str,
    verb: Verb,
    root: &Path,
    result: &Value,
    findings: &mut Vec<Finding>,
) -> bool {
    let field = match verb {
        Verb::Check => "diagnostics",
        Verb::Format => "changed",
        Verb::Tests => "failures",
    };
    if !result[field].is_array() || result["is_written"] == true {
        return false;
    }
    for row in rows(&result[field]) {
        if findings.len() >= FINDINGS_LIMIT {
            return true;
        }
        if matches!(verb, Verb::Format) {
            findings.extend(
                row.as_str()
                    .and_then(|path| worktree_path(root, path))
                    .map(|path| {
                        Finding::new(
                            path,
                            0,
                            format!("The {tool} formatter would change this file."),
                        )
                    }),
            );
        } else {
            add_diagnostic(verb, root, row, findings);
        }
    }
    if matches!(verb, Verb::Tests)
        && result["is_passed"] == false
        && rows(&result[field]).next().is_none()
    {
        findings.push(Finding::new(
            "",
            0,
            format!("The {tool} tests did not pass."),
        ));
    }
    findings.truncate(FINDINGS_LIMIT);
    true
}

fn add_diagnostic(verb: Verb, root: &Path, row: &Value, findings: &mut Vec<Finding>) {
    let label = row[if matches!(verb, Verb::Check) {
        "rule"
    } else {
        "test"
    }]
    .as_str()
    .unwrap_or_default();
    let message = row["message"]
        .as_str()
        .unwrap_or_default()
        .lines()
        .next()
        .unwrap_or_default();
    let message = if label.is_empty() {
        message.to_owned()
    } else {
        format!("{label}: {message}")
    };
    let body = if secret_like(&message) {
        "[Possible secret removed]".into()
    } else {
        message.chars().take(500).collect::<String>()
    };
    for site in std::iter::once(row).chain(rows(&row["also"])) {
        if findings.len() >= FINDINGS_LIMIT {
            break;
        }
        let path = site["path"]
            .as_str()
            .and_then(|path| worktree_path(root, path))
            .unwrap_or_default();
        let line = if path.is_empty() {
            0
        } else {
            site["line"].as_u64().unwrap_or_default()
        };
        if !body.is_empty() {
            findings.push(Finding::new(path, line, body.clone()));
        }
    }
}

fn changed_paths<'a>(dir: &Path, files: &'a [Value]) -> [(Vec<&'a str>, bool); 2] {
    let (mut py, mut clj) = ((Vec::new(), false), (Vec::new(), false));
    for file in files {
        let Some(path) = file["path"]
            .as_str()
            .and_then(|path| worktree_path(dir, path))
        else {
            continue;
        };
        let (paths, touched) = match extension(path).as_str() {
            "py" | "pyi" => &mut py,
            "clj" | "cljs" | "cljc" | "bb" => &mut clj,
            _ => continue,
        };
        *touched = true;
        if !deleted(file, file["diff"].as_str().unwrap_or_default()) {
            paths.push(path);
        }
    }
    [py, clj]
}

async fn language_available(gateway: &Gateway, facts: &SessionFacts) -> Result<(), &'static str> {
    if facts.session.runtime_id != vis_config::distribution_runtime()
        || facts.session.archived_at.is_some()
    {
        return Err("Use the bundled runtime with language tools enabled in an active session.");
    }
    if let Some(group) = &facts.session.group_id {
        match gateway.services().store.group_get(group.clone()).await {
            Ok(group)
                if group
                    .as_ref()
                    .is_none_or(|group| group.archived_at.is_none()) => {}
            _ => return Err("Language checks could not start for this session group."),
        }
    }
    Ok(())
}

pub(super) async fn language(
    gateway: &Gateway,
    facts: &SessionFacts,
    files: &[Value],
    tests: bool,
) -> (Vec<Finding>, Vec<String>) {
    let mut findings = Vec::new();
    let mut log = Vec::new();
    let Some(root) = facts.root.as_deref() else {
        return (findings, log);
    };
    let dir = Path::new(root);
    let languages = changed_paths(dir, files);
    if !languages
        .iter()
        .any(|(paths, touched)| !paths.is_empty() || (tests && *touched))
    {
        return (findings, log);
    }
    if let Err(message) = language_available(gateway, facts).await {
        log.push(message.into());
        return (findings, log);
    }
    for (tool, (paths, touched)) in ["py", "clj"].into_iter().zip(languages) {
        let verbs = [Verb::Check, Verb::Format]
            .into_iter()
            .filter(|_| !paths.is_empty())
            .chain((tests && touched).then_some(Verb::Tests));
        for verb in verbs {
            let start = Instant::now();
            let result = call(
                gateway,
                facts,
                tool_block(tool, verb, &verb.arguments(&paths, root)),
            )
            .await;
            let status = if result
                .as_ref()
                .is_some_and(|result| add_tool_findings(tool, verb, dir, result, &mut findings))
            {
                "finished"
            } else {
                "did not return findings"
            };
            log.push(format!(
                "{tool}.{} {status} ({:.1}s).",
                verb.name(),
                start.elapsed().as_secs_f64()
            ));
        }
    }
    (findings, log)
}

#[cfg(test)]
mod tests;
