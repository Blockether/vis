//! Test runs: node:test, bun test, Jest and Vitest, counted from the report each
//! one writes.
//!
//! node:test and bun test write JUnit XML. Jest and Vitest write the same JSON
//! report shape. A file that a runner could not load counts as one failure.

use std::{
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_lang::fs::PathExt as _;

use serde_json::Value;
use vis_extension::{CallContext, Result};
use vis_lang::{TestFailure, TestResult, run as run_tool};

use crate::{fault, runtime, text};

/// How much of the runner's own output the result keeps.
const OUTPUT_TAIL: usize = 20_000;
/// What node:test looks for inside a directory.
const NODE_TEST_FILES: &str = "**/*.{test,spec}.{js,mjs,cjs,ts,mts,cts}";
/// The runners that `package.json` can declare, in the order they win.
const DECLARED: [&str; 2] = ["vitest", "jest"];
/// Why a declared runner cannot run on Bun.
const NODE_ONLY: &str = "uses Node; runtime='bun' is not supported";
/// Seconds a run may take unless the caller sets `timeout`.
const TIMEOUT: f64 = 900.0;

/// Snapshot before selecting files and keep a runner failure even if history expires.
pub async fn tests(
    cx: &CallContext,
    base: &Path,
    root: &Path,
    args: &Value,
    runtime: &str,
) -> Result<Value> {
    let mut options = Options::parse(args)?;
    let name = plan(root, &options, runtime)?;
    let before = vis_lang::affected(cx)
        .await
        .ok()
        .filter(|s| s.token().is_some() && root.starts_with(base));
    let note = if args["affected"] == true {
        Some(options.select(base, root, name, before.as_ref()))
    } else {
        None
    };
    let mut result = run(cx, root, &options, runtime, name).await?;
    result.freshness =
        vis_lang::freshness(cx, before.as_ref().and_then(vis_lang::Affected::token)).await;
    let mut shown = vis_lang::present(vis_extension::encode_result(result)?);
    if let Some(note) = note {
        shown["text"] = format!("{}\n{note}", text(&shown, "text")).into();
    }
    Ok(shown)
}

async fn run(
    cx: &CallContext,
    root: &Path,
    options: &Options,
    runtime: &str,
    name: &str,
) -> Result<TestResult> {
    crate::repl::warm(cx, root).await;
    let scratch = Scratch::new(cx, "tests").await?;
    let junit = matches!(name, "node" | "bun");
    let report = scratch
        .path()
        .join(if junit { "report.xml" } else { "report.json" });
    let mut argv = argv(root, name, options, &report)?;
    // Jest and Vitest run Node themselves, so the selected one goes first on PATH.
    let launch = runtime::launch(cx, root, runtime).await?;
    if name == "node" {
        argv[0] = launch.binary.clone();
    }
    let mut call = run_tool(cx, argv).cwd(root).timeout(options.timeout);
    if let Some((key, value)) = launch.env() {
        call = call.env(key, value);
    }
    let started = Instant::now();
    let ran = call.await?;
    let details = || strip_ansi(&ran.failure_details(root));
    let duration_ms = u64::try_from(started.elapsed().as_millis()).unwrap_or(u64::MAX);
    let printed = strip_ansi(&format!("{}{}", ran.out, ran.err));
    let output = tail(&printed, OUTPUT_TAIL).to_owned();
    let unloaded = if name == "bun" {
        unloaded(&printed, root)
    } else {
        Vec::new()
    };
    let Ok(written) = vis_lang::fs::read_to_string(&report) else {
        return if unloaded.is_empty() {
            Ok(failed_run(
                name,
                ran.exit_code,
                &details(),
                &output,
                duration_ms,
            ))
        } else {
            // bun test writes no report when no file loads.
            junit_result("<testsuites/>", root, &output, duration_ms, unloaded)
        };
    };
    let mut counted = if junit {
        junit_result(&written, root, &output, duration_ms, unloaded)
            .map_err(|error| fault(format!("{error}\n{}", details())))?
    } else {
        let parsed = serde_json::from_str(&written)
            .map_err(|error| fault(format!("{name} wrote invalid JSON: {error}\n{}", details())))?;
        json_result(&parsed, root, &output, duration_ms)
    };
    if !ran.is_ok() && counted.failed == 0 {
        counted.is_passed = false;
        counted.output = format!("{}\n{}", details(), counted.output);
    }
    Ok(counted)
}

/// The canonical call arguments, checked before anything starts.
#[derive(Debug, Default, PartialEq, Eq)]
struct Options {
    paths: Vec<String>,
    related: bool,
    keyword: String,
    max_failures: i64,
    timeout: Duration,
    /// `auto`, `node` or `bun` as the caller asked; empty when unset.
    requested: String,
}

impl Options {
    fn select(
        &mut self,
        base: &Path,
        root: &Path,
        name: &str,
        before: Option<&vis_lang::Affected>,
    ) -> &'static str {
        let Some(snapshot) = before else {
            return "Full discovery (incomplete checkout snapshot).";
        };
        let mut files = Vec::new();
        let mut tests_only = true;
        for path in &snapshot.paths {
            let file = base.join(path);
            let Ok(relative) = file.strip_prefix(root) else {
                return "Full discovery (changes outside the project).";
            };
            let stem = relative
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or_default();
            let test = stem.ends_with(".test") || stem.ends_with(".spec");
            if !matches!(
                file.extension().and_then(|s| s.to_str()),
                Some("js" | "jsx" | "ts" | "tsx" | "mjs" | "cjs" | "mts" | "cts")
            ) || !file.file_exists()
                || (!test
                    && (!relative.starts_with("src")
                        || stem.ends_with(".config")
                        || stem.ends_with(".d")
                        || stem.to_ascii_lowercase().contains("setup")))
            {
                return "Full discovery (deleted file, configuration or shared input).";
            }
            tests_only &= test;
            files.push(format!("./{}", relative.to_string_lossy()));
        }
        if files.is_empty() {
            return "Full discovery (no changed paths).";
        }
        if matches!(name, "vitest" | "jest") {
            self.related = true;
            self.paths = files;
            "Selected related tests using the runner's import graph."
        } else if tests_only {
            self.paths = files;
            "Selected changed test files."
        } else {
            "Full discovery (the runner has no import graph)."
        }
    }

    fn parse(args: &Value) -> Result<Self> {
        let max_failures = match args.get("max_failures") {
            None | Some(Value::Null) => 0,
            Some(value) => value
                .as_i64()
                .ok_or_else(|| fault("max_failures must be a nonnegative integer"))?,
        };
        if max_failures < 0 {
            return Err(fault("max_failures must be a nonnegative integer"));
        }
        let paths = paths(args);
        if args["affected"] == true && !paths.is_empty() {
            return Err(fault("affected=true selects test files; omit paths"));
        }
        Ok(Self {
            paths,
            related: false,
            keyword: text(args, "keyword").to_owned(),
            max_failures,
            timeout: crate::timeout(args, TIMEOUT)?,
            requested: text(args, "runtime").to_owned(),
        })
    }
}

/// The runner that will run: the one `package.json` declares, else the runtime's.
fn plan(root: &Path, options: &Options, runtime: &str) -> Result<&'static str> {
    let name = chosen(root, runtime, &options.requested)?;
    if name == "node" && options.max_failures != 0 {
        return Err(fault("node:test does not support max_failures; use 0"));
    }
    Ok(name)
}

/// The declared runner wins over a detected Bun; a requested Bun cannot run it.
fn chosen(root: &Path, runtime: &str, requested: &str) -> Result<&'static str> {
    if let Some(name) = declared(root) {
        if requested == "bun" {
            return Err(fault(format!("{name} {NODE_ONLY}")));
        }
        return Ok(name);
    }
    Ok(if runtime == "bun" { "bun" } else { "node" })
}

/// The runner that `package.json` declares: vitest, then jest.
fn declared(root: &Path) -> Option<&'static str> {
    let manifest = crate::runtime::json(root.join("package.json"));
    DECLARED.into_iter().find(|name| {
        ["devDependencies", "dependencies"].iter().any(|key| {
            manifest
                .get(*key)
                .is_some_and(|group| group.get(*name).is_some())
        })
    })
}

/// The project's own `node_modules/.bin/<name>`, the nearest one upwards.
fn binary(root: &Path, name: &str) -> Result<String> {
    for directory in root.ancestors() {
        let mut candidates = [name.to_owned(), format!("{name}.cmd")];
        if cfg!(windows) {
            candidates.reverse();
        }
        for candidate in candidates {
            let found = directory.join("node_modules").join(".bin").join(&candidate);
            if found.entry_exists() {
                return Ok(found.to_string_lossy().into_owned());
            }
        }
    }
    Err(fault(format!(
        "{name} is declared in package.json but not installed; install the project's dependencies,\
         for example with npm install or pnpm install."
    )))
}

/// The arguments of one run, picked by the chosen runner.
fn argv(root: &Path, name: &str, options: &Options, report: &Path) -> Result<Vec<String>> {
    Ok(match name {
        "vitest" => vitest_argv(root, options, report)?,
        "jest" => jest_argv(root, options, report)?,
        "bun" => bun_argv(options, report),
        _ => node_argv(root, options, report),
    })
}

/// node:test has no failure limit, so it runs every test.
fn node_argv(root: &Path, options: &Options, report: &Path) -> Vec<String> {
    let mut argv: Vec<String> = [
        "node",
        "--test",
        "--test-reporter=spec",
        "--test-reporter-destination=stdout",
        "--test-reporter=junit",
    ]
    .iter()
    .map(|word| (*word).to_owned())
    .collect();
    argv.push(format!("--test-reporter-destination={}", report.display()));
    if !options.keyword.is_empty() {
        argv.push(format!("--test-name-pattern={}", options.keyword));
    }
    argv.extend(node_paths(root, &options.paths));
    argv
}

fn bun_argv(options: &Options, report: &Path) -> Vec<String> {
    let mut argv = vec![
        "bun".to_owned(),
        "test".to_owned(),
        "--reporter=junit".to_owned(),
        format!("--reporter-outfile={}", report.display()),
    ];
    if options.max_failures != 0 {
        argv.push(format!("--bail={}", options.max_failures));
    }
    if !options.keyword.is_empty() {
        argv.extend(["-t".to_owned(), options.keyword.clone()]);
    }
    // bun test reads a bare word as a filter on file names, not a path.
    argv.extend(options.paths.iter().map(|path| {
        if Path::new(path).has_root() || path.starts_with('.') {
            path.clone()
        } else {
            format!("./{path}")
        }
    }));
    argv
}

fn jest_argv(root: &Path, options: &Options, report: &Path) -> Result<Vec<String>> {
    let mut argv = vec![
        binary(root, "jest")?,
        "--ci".to_owned(),
        "--json".to_owned(),
        format!("--outputFile={}", report.display()),
        "--testLocationInResults".to_owned(),
    ];
    if options.max_failures != 0 {
        argv.push(format!("--bail={}", options.max_failures));
    }
    if !options.keyword.is_empty() {
        argv.extend(["-t".to_owned(), options.keyword.clone()]);
    }
    if options.related {
        argv.push("--findRelatedTests".into());
    }
    argv.extend(options.paths.iter().cloned());
    Ok(argv)
}

fn vitest_argv(root: &Path, options: &Options, report: &Path) -> Result<Vec<String>> {
    let mut argv = vec![
        binary(root, "vitest")?,
        "run".to_owned(),
        "--reporter=default".to_owned(),
        "--reporter=json".to_owned(),
        format!("--outputFile.json={}", report.display()),
    ];
    if options.max_failures != 0 {
        argv.push(format!("--bail={}", options.max_failures));
    }
    if !options.keyword.is_empty() {
        argv.extend(["-t".to_owned(), options.keyword.clone()]);
    }
    if options.related {
        argv[1] = "related".into();
        argv.push("--run".into());
    }
    argv.extend(options.paths.iter().cloned());
    Ok(argv)
}

/// node:test reads a directory as a file, so a directory becomes a glob.
fn node_paths(root: &Path, paths: &[String]) -> Vec<String> {
    paths
        .iter()
        .map(|path| {
            let named = path.trim_end_matches('/');
            if root.join(named).dir_exists() {
                format!("{named}/{NODE_TEST_FILES}")
            } else {
                path.clone()
            }
        })
        .collect()
}

/// The caller's paths, whether they came as one string or as a list.
fn paths(args: &Value) -> Vec<String> {
    match args.get("paths") {
        Some(Value::Array(rows)) => rows
            .iter()
            .filter_map(Value::as_str)
            .filter(|path| !path.is_empty())
            .map(str::to_owned)
            .collect(),
        Some(Value::String(path)) if !path.is_empty() => vec![path.clone()],
        _ => Vec::new(),
    }
}

/// A file path as the result spells it: relative to the project when it is inside.
fn relative(path: &str, root: &Path) -> String {
    if path.is_empty() {
        return String::new();
    }
    let path = Path::new(path);
    if !path.has_root() {
        // A runner's own relative path is already spelled from the project root.
        return path.to_string_lossy().into_owned();
    }
    let settled =
        |path: &Path| vis_lang::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
    match settled(path).strip_prefix(settled(root)) {
        Ok(inside) => inside.to_string_lossy().into_owned(),
        Err(_) => path.to_string_lossy().into_owned(),
    }
}

/// The last `count` characters of `text`.
fn tail(text: &str, count: usize) -> &str {
    let total = text.chars().count();
    if total <= count {
        return text;
    }
    let at = text
        .char_indices()
        .nth(total - count)
        .map_or(0, |(at, _)| at);
    &text[at..]
}

/// The file name of `path`, or an empty string.
fn file_name(path: &str) -> String {
    Path::new(path)
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default()
}

/// `text` without the ANSI color sequences a runner writes.
fn strip_ansi(text: &str) -> String {
    let mut plain = String::with_capacity(text.len());
    let mut chars = text.char_indices().peekable();
    while let Some((_, ch)) = chars.next() {
        if ch != '\x1b' {
            plain.push(ch);
            continue;
        }
        // ESC, then parameters, then one letter ends a sequence.
        let mut look = chars.clone();
        let mut ended = false;
        if matches!(look.next(), Some((_, '['))) {
            loop {
                match look.next() {
                    Some((_, param)) if param.is_ascii_digit() || param == ';' => continue,
                    Some((_, letter)) if letter.is_ascii_alphabetic() => ended = true,
                    _ => {}
                }
                break;
            }
        }
        if ended {
            chars = look;
        } else {
            plain.push(ch);
        }
    }
    plain
}

/// The leading digits of `text` and what follows them.
fn digits(text: &str) -> Option<(u32, &str)> {
    let end = text
        .bytes()
        .position(|byte| !byte.is_ascii_digit())
        .unwrap_or(text.len());
    if end == 0 {
        return None;
    }
    Some((text[..end].parse().ok()?, &text[end..]))
}

/// A `:<line>:<column>` tail at the head of `text`, read as its line.
fn frame_tail(text: &str) -> Option<u32> {
    let (line, rest) = digits(text.strip_prefix(':')?)?;
    let _ = digits(rest.strip_prefix(':')?)?;
    Some(line)
}

/// The first line of `path` that a stack trace names, or 0.
fn line_in(text: &str, path: &str) -> u32 {
    let name = file_name(path);
    if name.is_empty() {
        return 0;
    }
    text.match_indices(name.as_str())
        .find_map(|(at, _)| frame_tail(&text[at + name.len()..]))
        .unwrap_or(0)
}

/// The file and line of the first stack frame outside `node_modules`.
fn stack_location(text: &str) -> (String, u32) {
    #[cfg(windows)]
    let normalized = text.replace('\\', "/");
    #[cfg(windows)]
    let text = normalized.as_str();
    let mut from = 0;
    while from < text.len() {
        let Some(offset) = text[from..].find(['f', '/']) else {
            break;
        };
        let at = from + offset;
        let rest = &text[at..];
        let frame = rest.strip_prefix("file://").unwrap_or(rest);
        let drive = |s: &str| {
            s.as_bytes().first().is_some_and(u8::is_ascii_alphabetic) && s.get(1..3) == Some(":/")
        };
        let frame = if let Some(path) = frame.strip_prefix('/').filter(|p| drive(p)) {
            path
        } else if let Some(path) = at
            .checked_sub(2)
            .and_then(|pos| text.get(pos..))
            .filter(|p| drive(p))
        {
            path
        } else {
            frame
        };
        if (frame.starts_with('/') || drive(frame))
            && let Some((path, line, width)) = frame_at(frame)
        {
            if !path.contains("/node_modules/") {
                return (path, line);
            }
            // The frame is read whole, so a path inside it is no other frame.
            from = text.len() - frame.len() + width;
            continue;
        }
        from = at + 1;
    }
    (String::new(), 0)
}

/// A `/<path>:<line>:<column>` frame at the head of `text`, with its length.
fn frame_at(text: &str) -> Option<(String, u32, usize)> {
    let start = if text.get(1..3) == Some(":/") { 2 } else { 0 };
    let end = text[start..]
        .find([' ', '\t', '\n', '\r', ':', '(', ')', '\'', '"'])
        .map_or(text.len(), |i| i + start);
    let path = &text[..end];
    if path.len() < 2 {
        return None;
    }
    let line = frame_tail(&text[end..])?;
    // `:line:column` follows the path.
    let (_, after) = digits(&text[end + 1..])?;
    let (_, after) = digits(after.strip_prefix(':')?)?;
    Some((path.to_owned(), line, text.len() - after.len()))
}

/// The files that bun test names in its output as failed to load.
///
/// Bun leaves such a file out of its JUnit report.
fn unloaded(output: &str, root: &Path) -> Vec<TestFailure> {
    let lines: Vec<&str> = output.lines().collect();
    let mut rows = Vec::new();
    let mut at = 0;
    while at + 3 < lines.len() {
        let line = lines[at];
        let Some(file) = unloaded_file(line) else {
            at += 1;
            continue;
        };
        if !lines[at + 1].is_empty() || lines[at + 2] != "# Unhandled error between tests" {
            at += 1;
            continue;
        }
        if !is_dashes(lines[at + 3]) {
            at += 1;
            continue;
        }
        let mut end = at + 4;
        while end < lines.len() && !is_dashes(lines[end]) {
            end += 1;
        }
        if end == lines.len() {
            at += 1;
            continue;
        }
        rows.push(TestFailure {
            test: file_name(file),
            path: relative(&root.join(file).to_string_lossy(), root),
            line: 0,
            message: lines[at + 4..end].join("\n").trim().to_owned(),
        });
        at = end + 1;
    }
    rows
}

/// The file a `bun test` output line names, with the `::group::` a CI adds.
fn unloaded_file(line: &str) -> Option<&str> {
    let rest = line.strip_prefix("::group::").unwrap_or(line);
    let file = rest.strip_suffix(':')?;
    if file.is_empty() || file.starts_with(char::is_whitespace) {
        return None;
    }
    Some(file)
}

/// Whether a line is only the dashes that frame a bun error.
fn is_dashes(line: &str) -> bool {
    !line.is_empty() && line.bytes().all(|byte| byte == b'-')
}

/// A node:test or bun test JUnit report as a result, with the files in
/// `unloaded` counted as one failure each.
fn junit_result(
    xml: &str,
    root: &Path,
    output: &str,
    duration_ms: u64,
    unloaded: Vec<TestFailure>,
) -> Result<TestResult> {
    let document = vis_lang::junit::Document::parse(xml)
        .map_err(|error| fault(format!("The JUnit report does not parse: {error}")))?;
    let mut counted = JUnit {
        root,
        total: 0,
        passed: 0,
        failed: 0,
        skipped: 0,
        failures: Vec::new(),
    };
    counted.walk(document.root_element(), &[]);
    let more = u32::try_from(unloaded.len()).unwrap_or(u32::MAX);
    let mut failures = counted.failures;
    failures.extend(unloaded);
    Ok(result(
        counted.total.saturating_add(more),
        counted.passed,
        counted.failed.saturating_add(more),
        counted.skipped,
        duration_ms,
        failures,
        output.to_owned(),
    ))
}

/// What one JUnit report counted so far.
struct JUnit<'a> {
    root: &'a Path,
    total: u32,
    passed: u32,
    failed: u32,
    skipped: u32,
    failures: Vec<TestFailure>,
}

impl JUnit<'_> {
    fn walk(&mut self, parent: vis_lang::junit::Node, titles: &[String]) {
        for child in parent.children().filter(|child| child.is_element()) {
            match child.tag_name().name() {
                // bun test wraps each file in a suite named after the file.
                "testsuite" => {
                    let name = child.attribute("name").unwrap_or_default();
                    if name == child.attribute("file").unwrap_or_default() {
                        self.walk(child, titles);
                    } else {
                        let mut nested = titles.to_vec();
                        nested.push(name.to_owned());
                        self.walk(child, &nested);
                    }
                }
                "testcase" => self.case(child, titles),
                _ => {}
            }
        }
    }

    fn case(&mut self, case: vis_lang::junit::Node, titles: &[String]) {
        self.total = self.total.saturating_add(1);
        let problem =
            vis_lang::junit::problems(case).min_by_key(|child| child.has_tag_name("error"));
        if case
            .children()
            .any(|child| child.is_element() && child.tag_name().name() == "skipped")
        {
            self.skipped = self.skipped.saturating_add(1);
            return;
        }
        let Some(problem) = problem else {
            self.passed = self.passed.saturating_add(1);
            return;
        };
        self.failed = self.failed.saturating_add(1);
        let body = strip_ansi(&vis_lang::junit::body(problem))
            .trim()
            .to_owned();
        let mut reason = strip_ansi(problem.attribute("message").unwrap_or_default())
            .trim()
            .to_owned();
        if reason.is_empty() {
            reason = body.lines().next().unwrap_or_default().trim().to_owned();
        }
        // Node before 24 names no file on a test case. Bun's line is the
        // test's own; the stack names the failing line.
        let mut path = case.attribute("file").unwrap_or_default().to_owned();
        let mut line = line_in(&body, &path);
        if line == 0 {
            line = case
                .attribute("line")
                .and_then(|at| at.trim().parse().ok())
                .unwrap_or(0);
        }
        if path.is_empty() {
            (path, line) = stack_location(&body);
        }
        let message = if body.is_empty() || body == reason {
            reason
        } else {
            format!("{reason}\n{body}")
        };
        let mut test = titles.join(" › ");
        if !test.is_empty() {
            test.push_str(" › ");
        }
        test.push_str(case.attribute("name").unwrap_or_default());
        self.failures.push(TestFailure {
            test,
            path: relative(&path, self.root),
            line,
            message,
        });
    }
}

/// A Jest or Vitest JSON report as a result. A file that fails before its tests
/// run, for example on an import error, counts as one failure.
fn json_result(report: &Value, root: &Path, output: &str, duration_ms: u64) -> TestResult {
    let mut failures = Vec::new();
    let mut broken = 0;
    for suite in rows(report, "testResults") {
        let path = suite
            .get("name")
            .and_then(Value::as_str)
            .unwrap_or_default();
        let cases = rows(suite, "assertionResults");
        for case in cases {
            if case.get("status").and_then(Value::as_str) != Some("failed") {
                continue;
            }
            let message = strip_ansi(&joined(case, "failureMessages"))
                .trim()
                .to_owned();
            let line = case
                .get("location")
                .and_then(|at| at.get("line"))
                .and_then(Value::as_u64)
                .filter(|line| *line != 0)
                .map_or_else(|| line_in(&message, path), whole);
            let mut names: Vec<&str> = rows(case, "ancestorTitles")
                .iter()
                .map(|title| title.as_str().unwrap_or_default())
                .collect();
            names.push(
                case.get("title")
                    .and_then(Value::as_str)
                    .unwrap_or_default(),
            );
            failures.push(TestFailure {
                test: names.join(" › "),
                path: relative(path, root),
                line,
                message,
            });
        }
        let message = strip_ansi(
            suite
                .get("message")
                .and_then(Value::as_str)
                .unwrap_or_default(),
        )
        .trim()
        .to_owned();
        let ran_a_failure = cases
            .iter()
            .any(|case| case.get("status").and_then(Value::as_str) == Some("failed"));
        if suite.get("status").and_then(Value::as_str) == Some("failed")
            && !message.is_empty()
            && !ran_a_failure
        {
            broken += 1;
            failures.push(TestFailure {
                test: file_name(path),
                path: relative(path, root),
                line: line_in(&message, path),
                message,
            });
        }
    }
    let skipped = count(report, "numPendingTests").saturating_add(count(report, "numTodoTests"));
    result(
        count(report, "numTotalTests").saturating_add(broken),
        count(report, "numPassedTests"),
        count(report, "numFailedTests").saturating_add(broken),
        skipped,
        duration_ms,
        failures,
        output.to_owned(),
    )
}

/// A run that wrote no report: one failure naming the runner.
fn failed_run(
    name: &str,
    exit_code: i32,
    details: &str,
    output: &str,
    duration_ms: u64,
) -> TestResult {
    result(
        0,
        0,
        1,
        0,
        duration_ms,
        vec![TestFailure {
            test: format!("{name} run"),
            path: String::new(),
            line: 0,
            message: format!(
                "{name} exited with status {exit_code} and wrote no report.\n{}",
                details
            ),
        }],
        output.to_owned(),
    )
}

/// A result that passes exactly when nothing failed.
fn result(
    total: u32,
    passed: u32,
    failed: u32,
    skipped: u32,
    duration_ms: u64,
    failures: Vec<TestFailure>,
    output: String,
) -> TestResult {
    TestResult {
        language: "javascript".into(),
        total,
        passed,
        failed,
        skipped,
        duration_ms,
        freshness: vis_lang::Freshness::Unknown,
        is_passed: total > 0 && failed == 0 && failures.is_empty(),
        failures,
        output,
        coverage: None,
    }
}

/// The rows of an array field, or none.
fn rows<'a>(value: &'a Value, key: &str) -> &'a [Value] {
    value
        .get(key)
        .and_then(Value::as_array)
        .map_or(&[], Vec::as_slice)
}

/// A field of strings joined as lines, or the empty string.
fn joined(value: &Value, key: &str) -> String {
    rows(value, key)
        .iter()
        .filter_map(Value::as_str)
        .collect::<Vec<_>>()
        .join("\n")
}

/// A counter field, or 0.
fn count(value: &Value, key: &str) -> u32 {
    value.get(key).and_then(Value::as_u64).map_or(0, whole)
}

/// A count as the result spells it.
fn whole(value: u64) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

/// A private directory for the report of one run, removed when the run ends.
pub(crate) struct Scratch(PathBuf);

impl Scratch {
    pub(crate) async fn new(cx: &CallContext, purpose: &str) -> Result<Self> {
        let base = cx.temp_dir().await?.join("vis-lang-javascript");
        vis_lang::fs::create_dir_all(&base)?;
        let nanos = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_or(0, |elapsed| elapsed.as_nanos());
        for attempt in 0..16_u32 {
            let path = base.join(format!(
                "{purpose}-{}-{nanos}-{attempt}",
                std::process::id()
            ));
            match vis_lang::fs::create_dir(&path) {
                Ok(()) => return Ok(Self(path)),
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {}
                Err(error) => return Err(error.into()),
            }
        }
        Err(fault("no free directory for tool output"))
    }

    pub(crate) fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        vis_lang::fs::remove_dir_all(&self.0).ok();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// A project directory that goes away with the test.
    struct Project(PathBuf);

    impl Project {
        fn new(manifest: &str) -> Self {
            let nanos = SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .map_or(0, |elapsed| elapsed.as_nanos());
            let root = std::env::temp_dir()
                .join(format!("javascript-runner-{}-{nanos}", std::process::id()));
            std::fs::create_dir_all(&root).expect("a scratch project");
            if !manifest.is_empty() {
                std::fs::write(root.join("package.json"), manifest).expect("a manifest");
            }
            Self(root)
        }

        fn path(&self) -> &Path {
            &self.0
        }
    }

    impl Drop for Project {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    /// The message a fault carries.
    fn message(error: vis_extension::Error) -> String {
        match error {
            vis_extension::Error::Handler(reason) => reason.message.clone(),
            other => other.to_string(),
        }
    }

    fn options(args: Value) -> Result<Options> {
        Options::parse(&args)
    }

    #[test]
    fn empty_report_is_not_a_pass() {
        assert!(
            !json_result(
                &serde_json::json!({"testResults":[]}),
                Path::new("."),
                "",
                0
            )
            .is_passed
        );
    }

    #[test]
    fn a_json_report_counts_cases_and_a_file_that_failed_to_load() {
        let root = Path::new("/project");
        let report = json!({
            "numTotalTests": 3,
            "numPassedTests": 1,
            "numFailedTests": 1,
            "numPendingTests": 1,
            "numTodoTests": 0,
            "testResults": [
                {
                    "name": "/project/src/a.spec.ts",
                    "status": "failed",
                    "message": "",
                    "assertionResults": [
                        {
                            "ancestorTitles": ["A"],
                            "title": "ok",
                            "status": "passed",
                            "failureMessages": [],
                        },
                        {
                            "ancestorTitles": ["A", "b"],
                            "title": "no",
                            "status": "failed",
                            "failureMessages": ["\u{1b}[31mexpected 1 to be 2\u{1b}[39m"],
                            "location": {"line": 12, "column": 5},
                        },
                        {
                            "ancestorTitles": [],
                            "title": "later",
                            "status": "pending",
                            "failureMessages": [],
                        },
                    ],
                },
                {
                    "name": "/project/src/b.spec.ts",
                    "status": "failed",
                    "message": "Cannot find module './gone' from src/b.spec.ts",
                    "assertionResults": [],
                },
            ],
        });
        let counted = json_result(&report, root, "", 0);
        assert_eq!(
            (
                counted.total,
                counted.passed,
                counted.failed,
                counted.skipped
            ),
            (4, 1, 2, 1)
        );
        assert!(!counted.is_passed);
        let first = &counted.failures[0];
        assert_eq!(
            (first.test.as_str(), first.path.as_str(), first.line),
            ("A › b › no", "src/a.spec.ts", 12)
        );
        assert_eq!(first.message, "expected 1 to be 2");
        let second = &counted.failures[1];
        assert_eq!(
            (second.test.as_str(), second.path.as_str()),
            ("b.spec.ts", "src/b.spec.ts")
        );
        assert!(second.message.contains("Cannot find module"));
    }

    #[test]
    fn a_node_junit_report_counts_a_skip_and_reads_a_file_url() {
        // The report node 26 writes.
        let xml = r#"<?xml version="1.0" encoding="utf-8"?>
<testsuites>
	<testsuite name="math" tests="3" failures="1" skipped="1">
		<testcase name="adds" classname="math" file="/project/test/math.test.ts"/>
		<testcase name="fails" classname="math" file="/project/test/math.test.ts" failure="2 == 3">
			<failure type="testCodeFailure" message="2 == 3">
Error [ERR_TEST_FAILURE]: 2 == 3
  cause: AssertionError [ERR_ASSERTION]: 2 == 3
      at TestContext.&lt;anonymous> (file:///project/test/math.test.ts:6:12)
}
			</failure>
		</testcase>
		<testcase name="later" classname="math" file="/project/test/math.test.ts">
			<skipped type="skipped" message="true"/>
		</testcase>
	</testsuite>
	<testcase name="top" classname="test" file="/project/test/math.test.ts"/>
	<!-- tests 4 -->
	<!-- duration_ms 2604.611208 -->
</testsuites>"#;
        let counted = junit_result(xml, Path::new("/project"), "printed", 2604, Vec::new())
            .expect("a report");
        assert_eq!(
            (
                counted.total,
                counted.passed,
                counted.failed,
                counted.skipped
            ),
            (4, 2, 1, 1)
        );
        let [failure] = counted.failures.as_slice() else {
            panic!("one failure");
        };
        assert_eq!(
            (failure.test.as_str(), failure.path.as_str(), failure.line),
            ("math › fails", "test/math.test.ts", 6)
        );
        assert!(failure.message.starts_with("2 == 3"));
        assert!(failure.message.contains("ERR_TEST_FAILURE"));
    }
    #[test]
    fn a_bun_junit_report_keeps_the_file_suite_out_of_its_test_names() {
        // The report bun 1.4.5 writes.
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites name="bun test" tests="5" failures="1" skipped="2">
  <testsuite name="test/math.test.ts" file="test/math.test.ts" tests="5" failures="1" skipped="2">
    <testsuite name="math" file="test/math.test.ts" line="2" tests="4" failures="1" skipped="2">
      <testcase name="adds" classname="math" file="test/math.test.ts" line="3" assertions="1" />
      <testcase name="fails" classname="math" file="test/math.test.ts" line="4" assertions="1">
        <failure type="AssertionError" message="expect(received).toBe(expected)&#10;&#10;Expected: 3&#10;Received: 2&#10;">AssertionError: expect(received).toBe(expected)&#10;&#10;Expected: 3&#10;Received: 2&#10;&#10;      at test/math.test.ts:5:19&#10;</failure>
      </testcase>
      <testcase name="later" classname="math" file="test/math.test.ts" line="7" assertions="0">
        <skipped />
      </testcase>
      <testcase name="soon" classname="math" file="test/math.test.ts" line="8" assertions="0">
        <skipped message="TODO" />
      </testcase>
    </testsuite>
    <testcase name="top" classname="" file="test/math.test.ts" line="10" assertions="0" />
  </testsuite>
</testsuites>"#;
        let counted =
            junit_result(xml, Path::new("/project"), "", 162, Vec::new()).expect("a report");
        assert_eq!(
            (
                counted.total,
                counted.passed,
                counted.failed,
                counted.skipped
            ),
            (5, 2, 1, 2)
        );
        assert!(!counted.is_passed);
        let [failure] = counted.failures.as_slice() else {
            panic!("one failure");
        };
        assert_eq!(
            (failure.test.as_str(), failure.path.as_str(), failure.line),
            ("math › fails", "test/math.test.ts", 5)
        );
        assert!(
            failure
                .message
                .starts_with("expect(received).toBe(expected)")
        );
        assert!(failure.message.contains("Expected: 3"));
    }
    #[test]
    fn a_node_case_without_a_file_is_located_by_its_stack() {
        let xml = r#"<testsuites>
            <testsuite name="plain">
                <testcase name="fails">
                    <failure message="boom">Error: boom
    at run (/project/node_modules/x/index.js:1:1)
    at /project/src/plain.js:9:7</failure>
                </testcase>
            </testsuite>
        </testsuites>"#;
        let counted =
            junit_result(xml, Path::new("/project"), "", 0, Vec::new()).expect("a report");
        let [failure] = counted.failures.as_slice() else {
            panic!("one failure");
        };
        assert_eq!((failure.path.as_str(), failure.line), ("src/plain.js", 9));
        assert_eq!(
            failure.message,
            "boom\nError: boom\n    at run (/project/node_modules/x/index.js:1:1)\n    at /project/src/plain.js:9:7"
        );
    }

    #[test]
    fn an_unloaded_file_counts_as_one_failure_and_no_tests() {
        let counted = junit_result(
            "<testsuites/>",
            Path::new("/project"),
            "printed",
            7,
            vec![TestFailure {
                test: "broken.test.ts".into(),
                path: "broken.test.ts".into(),
                line: 0,
                message: "boom".into(),
            }],
        )
        .expect("a report");
        assert_eq!((counted.total, counted.passed, counted.failed), (1, 0, 1));
        assert!(!counted.is_passed);
        assert_eq!(counted.duration_ms, 7);
    }

    #[test]
    fn a_bun_file_that_could_not_load_is_read_from_the_output() {
        for prefix in ["", "::group::"] {
            let output = format!(
                "bun test v1.4.5\n\n{prefix}test/broken.test.ts:\n\n\
                 # Unhandled error between tests\n-------------------------------\n\
                 error: Cannot find module './gone'\n-------------------------------\n"
            );
            let rows = unloaded(&output, Path::new("/project"));
            assert_eq!(rows.len(), 1, "one unloaded file for {prefix:?}");
            assert_eq!(rows[0].test, "broken.test.ts");
            assert_eq!(rows[0].path, "test/broken.test.ts");
            assert_eq!(rows[0].line, 0);
            assert_eq!(rows[0].message, "error: Cannot find module './gone'");
        }
    }

    #[test]
    fn an_error_without_its_closing_dashes_is_not_a_file() {
        let output = "test/broken.test.ts:\n\n# Unhandled error between tests\n---\nboom\n";
        assert!(unloaded(output, Path::new("/project")).is_empty());
    }

    #[test]
    fn a_runner_that_wrote_no_report_names_itself() {
        let counted = failed_run("node", 1, "boom", "boom", 5);
        assert_eq!(
            (
                counted.total,
                counted.passed,
                counted.failed,
                counted.is_passed
            ),
            (0, 0, 1, false)
        );
        let [failure] = counted.failures.as_slice() else {
            panic!("one failure");
        };
        assert_eq!(failure.test, "node run");
        assert_eq!(
            failure.message,
            "node exited with status 1 and wrote no report.\nboom"
        );
    }

    #[test]
    fn the_declared_runner_wins() {
        let both = Project::new(r#"{"devDependencies": {"jest": "30", "vitest": "3"}}"#);
        assert_eq!(declared(both.path()), Some("vitest"));
        assert_eq!(
            chosen(both.path(), "node", "auto").expect("a runner"),
            "vitest"
        );
        let jest = Project::new(r#"{"dependencies": {"jest": "30"}}"#);
        assert_eq!(
            chosen(jest.path(), "node", "auto").expect("a runner"),
            "jest"
        );
        let plain = Project::new("{}");
        assert_eq!(declared(plain.path()), None);
        assert_eq!(
            chosen(plain.path(), "node", "auto").expect("a runner"),
            "node"
        );
        assert_eq!(
            chosen(plain.path(), "bun", "auto").expect("a runner"),
            "bun"
        );
    }

    #[test]
    fn a_declared_runner_wins_over_a_detected_bun_but_not_over_a_requested_one() {
        let declared = Project::new(r#"{"devDependencies": {"vitest": "3"}}"#);
        assert_eq!(
            chosen(declared.path(), "bun", "auto").expect("a runner"),
            "vitest"
        );
        let refused = message(chosen(declared.path(), "bun", "bun").expect_err("a refusal"));
        assert!(refused.contains("vitest uses Node; runtime='bun' is not supported"));
    }

    #[test]
    fn affected_uses_the_runner_graph_or_widens_and_keeps_the_keyword() {
        let project = Project::new("{}");
        let root = project.path();
        std::fs::create_dir(root.join("src")).unwrap();
        let mut before = vis_lang::Affected {
            revision: "start".into(),
            sequence: 1,
            complete: true,
            paths: vec!["src/a.ts".into()],
        };
        std::fs::write(root.join("src/a.ts"), "").unwrap();
        assert!(options(json!({"paths": "x", "affected": true})).is_err());
        for name in ["vitest", "jest", "node", "bun"] {
            let mut selected = options(json!({"affected":true,"keyword":"works"})).unwrap();
            selected.select(root, root, name, Some(&before));
            assert_eq!(selected.keyword, "works");
            let graph = matches!(name, "vitest" | "jest");
            assert_eq!(selected.related, graph);
            assert_eq!(!selected.paths.is_empty(), graph);
            if graph {
                let bin = root.join("node_modules/.bin");
                std::fs::create_dir_all(&bin).unwrap();
                std::fs::write(bin.join(name), "").unwrap();
                let args = argv(root, name, &selected, &root.join("report")).unwrap();
                assert!(args.contains(&"works".into()));
                assert!(
                    args.contains(
                        &if name == "vitest" {
                            "related"
                        } else {
                            "--findRelatedTests"
                        }
                        .into()
                    )
                );
                assert!(args.contains(&"./src/a.ts".into()));
            }
        }
        std::fs::write(root.join("one.test.js"), "").unwrap();
        before.paths = vec!["one.test.js".into()];
        let mut selected = Options::default();
        selected.select(root, root, "node", Some(&before));
        assert_eq!(selected.paths, ["./one.test.js"]);
        for path in ["package.json", "src/deleted.ts"] {
            before.paths = vec![path.into()];
            let mut selected = Options::default();
            selected.select(root, root, "vitest", Some(&before));
            assert!(selected.paths.is_empty());
        }
    }

    #[test]
    fn node_refuses_a_failure_limit() {
        let plain = Project::new("{}");
        let limited = Options {
            max_failures: 1,
            ..Options::default()
        };
        let refused = message(plan(plain.path(), &limited, "node").expect_err("a refusal"));
        assert!(refused.contains("max_failures"));
        assert_eq!(
            plan(plain.path(), &limited, "bun").expect("a runner"),
            "bun"
        );
    }

    #[test]
    fn a_failure_limit_must_be_a_nonnegative_integer() {
        for wrong in [json!(-1), json!(true), json!(1.5), json!("1")] {
            let refused = message(options(json!({"max_failures": wrong})).expect_err("a refusal"));
            assert!(refused.contains("max_failures"), "{wrong} is refused");
        }
        assert_eq!(
            options(json!({"max_failures": 3}))
                .expect("a limit")
                .max_failures,
            3
        );
        assert_eq!(
            options(json!({})).expect("the defaults").timeout,
            Duration::from_secs(900)
        );
    }

    #[test]
    fn a_timeout_must_be_positive_seconds() {
        for wrong in [json!(0), json!(-1), json!(true), json!("1")] {
            let refused = message(options(json!({"timeout": wrong})).expect_err("a refusal"));
            assert!(refused.contains("timeout"), "{wrong} is refused");
        }
        assert_eq!(
            options(json!({"timeout": 1.5})).expect("a timeout").timeout,
            Duration::from_millis(1500)
        );
    }

    #[test]
    fn node_takes_a_directory_as_a_glob() {
        let project = Project::new("{}");
        std::fs::create_dir_all(project.path().join("test")).expect("a directory");
        let named = node_paths(
            project.path(),
            &["test/".to_owned(), "a.test.js".to_owned()],
        );
        assert_eq!(
            named,
            vec![format!("test/{NODE_TEST_FILES}"), "a.test.js".to_owned()]
        );
    }

    #[test]
    fn bun_reads_a_bare_word_as_a_file_name_filter() {
        let argv = bun_argv(
            &Options {
                paths: vec!["test".to_owned(), "/abs/x".to_owned(), "./y".to_owned()],
                keyword: "adds".to_owned(),
                max_failures: 2,
                ..Options::default()
            },
            Path::new("/work/report.xml"),
        );
        assert_eq!(argv[0], "bun");
        assert!(argv.contains(&"--bail=2".to_owned()));
        assert_eq!(
            argv[argv.len() - 5..].to_vec(),
            ["-t", "adds", "./test", "/abs/x", "./y"].map(str::to_owned)
        );
    }

    #[test]
    fn node_puts_the_keyword_before_its_paths() {
        let argv = node_argv(
            Path::new("/project"),
            &Options {
                paths: vec!["a.test.js".to_owned()],
                keyword: "adds".to_owned(),
                ..Options::default()
            },
            Path::new("/work/report.xml"),
        );
        assert_eq!(argv[0], "node");
        assert_eq!(argv[6], "--test-name-pattern=adds");
        assert_eq!(argv[7], "a.test.js");
    }

    #[test]
    fn a_runner_that_is_not_installed_is_named() {
        let project = Project::new(r#"{"devDependencies": {"jest": "30"}}"#);
        let refused = message(binary(project.path(), "jest").expect_err("a refusal"));
        assert!(refused.contains("jest is declared in package.json but not installed"));
        let installed = project.path().join("node_modules").join(".bin");
        std::fs::create_dir_all(&installed).expect("a bin directory");
        std::fs::write(installed.join("jest"), "").expect("a runner");
        let found = binary(project.path(), "jest").expect("the project's own jest");
        assert!(Path::new(&found).ends_with("node_modules/.bin/jest"));
    }

    #[test]
    fn stack_frames_keep_drive_letters() {
        for frame in [
            "file:///C:/project/src/a.ts:13:2",
            "C:/project/src/a.ts:13:2",
        ] {
            assert_eq!(stack_location(frame), ("C:/project/src/a.ts".into(), 13));
        }
    }

    #[test]
    fn a_located_path_is_relative_to_the_project() {
        let root = Path::new("/project");
        assert_eq!(relative("/project/src/a.ts", root), "src/a.ts");
        assert_eq!(relative("src/a.ts", root), "src/a.ts");
        assert_eq!(relative("/elsewhere/a.ts", root), "/elsewhere/a.ts");
        assert_eq!(relative("", root), "");
    }

    #[test]
    fn ansi_colours_are_stripped_from_counted_text() {
        assert_eq!(strip_ansi("\u{1b}[31mred\u{1b}[39m plain"), "red plain");
        assert_eq!(strip_ansi("\u{1b}[1;32mgreen\u{1b}[0m"), "green");
        assert_eq!(strip_ansi("a \u{1b} b"), "a \u{1b} b");
    }

    #[test]
    fn the_output_tail_keeps_the_end() {
        assert_eq!(tail("abcdef", 3), "def");
        assert_eq!(tail("ab", 3), "ab");
        assert_eq!(tail("zażółć", 2), "łć");
        assert_eq!(tail("zażółć", 6), "zażółć");
    }

    #[test]
    fn one_string_path_is_one_path() {
        assert_eq!(paths(&json!({"paths": "test"})), vec!["test".to_owned()]);
        assert_eq!(
            paths(&json!({"paths": ["a", "", "b"]})),
            vec!["a".to_owned(), "b".to_owned()]
        );
        assert!(paths(&json!({})).is_empty());
    }
}
