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

use serde::Deserialize;
use serde_json::Value;
use vis_extension::{CallContext, Error, Result};
use vis_lang::{
    TestFailure, TestResult,
    json::{or_default, rows},
    run as run_tool,
};

use crate::{
    Args,
    deps::{self, Told},
    fault,
    json::Manifest,
    runtime,
};

/// How much of the runner's own output the result keeps.
const OUTPUT_TAIL: usize = 20_000;
/// What node:test runs of a directory.
const NODE_TEST_FILES: [&str; 12] = [
    ".test.js",
    ".test.mjs",
    ".test.cjs",
    ".test.ts",
    ".test.mts",
    ".test.cts",
    ".spec.js",
    ".spec.mjs",
    ".spec.cjs",
    ".spec.ts",
    ".spec.mts",
    ".spec.cts",
];
/// The runners that `package.json` can declare, in the order they win.
const DECLARED: [&str; 2] = ["vitest", "jest"];
/// Why a declared runner cannot run on Bun.
const NODE_ONLY: &str = "uses Node; runtime='bun' is not supported";
/// Seconds a run may take unless the caller sets `timeout`.
const TIMEOUT: f64 = 900.0;

/// Run the selected tests and return the runner's verdict.
pub async fn tests(
    cx: &CallContext,
    root: &Path,
    args: &Value,
    runtime: &str,
) -> Result<(TestResult, Told)> {
    let options = Options::parse(args)?;
    let name = plan(root, &options, runtime)?;
    let prepared = deps::prepare(cx, root, runtime).await?;
    let result = run(cx, root, &options, name, runtime).await;
    match (result, prepared.note()) {
        (Err(Error::Handler(mut refused)), Some(note)) => {
            // The runner can be missing because nothing was installed.
            refused.message = format!("{note}\n{}", refused.message);
            Err(Error::Handler(refused))
        }
        (result, _) => Ok((result?, prepared)),
    }
}

async fn run(
    cx: &CallContext,
    root: &Path,
    options: &Options,
    name: &'static str,
    runtime: &str,
) -> Result<TestResult> {
    let scratch = Scratch::new(cx, "tests").await?;
    let junit = matches!(name, "node" | "bun");
    let report = scratch
        .path()
        .join(if junit { "report.xml" } else { "report.json" });
    let coverage = Coverage::new(root, name, options, scratch.path())?;
    let measured = coverage.as_ref().and_then(Coverage::folder);
    let mut argv = argv(root, name, options, &report, measured)?;
    // Jest and Vitest run Node themselves, so the selected one goes first on PATH.
    let ((), launch) = vis_lang::join(
        crate::repl::warm(cx, root),
        runtime::launch(cx, root, runtime),
    )
    .await;
    let launch = launch?;
    if name == "node"
        && let Some(program) = argv.first_mut()
    {
        program.clone_from(&launch.binary);
    }
    let mut call = run_tool(cx, argv).cwd(root).timeout(options.timeout);
    for (key, value) in launch.env() {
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
        json_result(parsed, root, &output, duration_ms)
    };
    if name == "bun" {
        explain(&mut counted.failures, &printed, root);
    }
    if !ran.is_ok() && counted.failed == 0 {
        counted.is_passed = false;
        counted.output = format!("{}\n{}", details(), counted.output);
    }
    if let Some(coverage) = coverage {
        coverage.add_to(cx, &mut counted, root, name).await;
        if let Some(found) = &mut counted.coverage {
            found.is_partial = !options.paths.is_empty() || !options.keyword.is_empty();
        }
    }
    Ok(counted)
}

/// The coverage of one run: the folder for the report, or why there is none.
enum Coverage {
    Folder(PathBuf),
    Missing(String),
}

impl Coverage {
    /// The report in the folder, as Jest, Vitest and Bun name it.
    const REPORT: &str = "lcov.info";

    fn new(root: &Path, name: &str, options: &Options, scratch: &Path) -> Result<Option<Self>> {
        if !options.has_coverage {
            return Ok(None);
        }
        if name == "vitest" && !has_vitest_coverage(root) {
            return Ok(Some(Self::Missing(
                "Vitest needs the package @vitest/coverage-v8 or @vitest/coverage-istanbul in the version of vitest. Add one to devDependencies.".into(),
            )));
        }
        let folder = scratch.join("coverage");
        vis_lang::fs::create_dir(&folder)?;
        Ok(Some(Self::Folder(folder)))
    }

    fn folder(&self) -> Option<&Path> {
        match self {
            Self::Folder(folder) => Some(folder),
            Self::Missing(_) => None,
        }
    }

    async fn add_to(self, cx: &CallContext, counted: &mut TestResult, root: &Path, name: &str) {
        let read = match self {
            Self::Folder(folder) => vis_lang::fs::read_to_string(folder.join(Self::REPORT))
                .map_err(|_| format!("{name} wrote no coverage report.")),
            Self::Missing(why) => Err(why),
        };
        match read {
            Ok(report) => {
                let is_source = |path: &str| !is_test_file(path);
                let mut found = vis_lang::coverage::lcov(&report, root, "javascript", is_source);
                let sources = vis_lang::coverage::Sources {
                    suffixes: SOURCES,
                    manifest: Some("package.json"),
                    is_source: |path: &str| is_source(path) && !is_setting(path),
                    has_code,
                };
                sources.add_unmeasured(cx, root, &mut found).await;
                counted.coverage = Some(found);
            }
            Err(why) => {
                let output = &mut counted.output;
                output.push_str(&format!("\n{} {why}", vis_lang::NO_COVERAGE));
            }
        }
    }
}

/// Vitest measures with a package of its own. Plug'n'Play has no folder to look in.
fn has_vitest_coverage(root: &Path) -> bool {
    root.ancestors().any(|folder| {
        let packages = folder.join("node_modules/@vitest");
        packages.join("coverage-v8").entry_exists()
            || packages.join("coverage-istanbul").entry_exists()
            || folder.join(".pnp.cjs").entry_exists()
    })
}

/// The files that a test can load.
const SOURCES: &[&str] = &[
    ".js", ".mjs", ".cjs", ".jsx", ".ts", ".mts", ".cts", ".tsx", ".vue", ".svelte",
];

/// Whether the file sets up a tool or only declares types.
fn is_setting(path: &str) -> bool {
    let name = path.rsplit('/').next().unwrap_or_default();
    name.starts_with('.')
        || [".config.", ".d.", ".setup.", ".stories."]
            .iter()
            .any(|part| name.contains(part))
}

/// Whether the text has more than types and exports of other files.
fn has_code(text: &str) -> bool {
    text.lines().any(|line| {
        let line = line.trim_start();
        if line.starts_with(['*', '/']) {
            return false;
        }
        let mut words = line.split(|part: char| !part.is_alphanumeric() && part != '_');
        let word = words.find(|word| !matches!(*word, "" | "export" | "default" | "async"));
        match word {
            // `const Path extends string` is a parameter of a type.
            Some("const" | "let" | "var") => !line.contains(" extends "),
            Some("function" | "class" | "abstract" | "enum") => true,
            Some("module" | "exports") => line.contains('='),
            _ => false,
        }
    })
}

/// Whether coverage leaves the file out: a test, or a package.
fn is_test_file(path: &str) -> bool {
    let mut folders = path.split('/');
    let name = folders.next_back().unwrap_or_default();
    [".test.", ".spec."].iter().any(|part| name.contains(part))
        || folders.any(|folder| {
            matches!(
                folder,
                "test" | "tests" | "__tests__" | "__mocks__" | "node_modules"
            )
        })
}

/// The canonical call arguments, checked before anything starts.
#[derive(Debug, Default, PartialEq, Eq)]
struct Options {
    paths: Vec<String>,
    keyword: String,
    max_failures: i64,
    timeout: Duration,
    has_coverage: bool,
    /// `auto`, `node` or `bun` as the caller asked; empty when unset.
    requested: String,
}

impl Options {
    fn parse(args: &Value) -> Result<Self> {
        let fields = args
            .as_object()
            .ok_or_else(|| fault("Test arguments must be an object"))?;
        for key in fields.keys() {
            if !matches!(
                key.as_str(),
                "paths" | "cwd" | "keyword" | "max_failures" | "timeout" | "runtime" | "coverage"
            ) {
                return Err(fault(format!("Unknown test argument {key}")));
            }
        }
        let mut args = Args::deserialize(args).unwrap_or_default();
        args.paths.retain(|path| !path.is_empty());
        let max_failures = match &args.max_failures {
            None => 0,
            Some(value) => value
                .as_i64()
                .filter(|limit| *limit >= 0)
                .ok_or_else(|| fault("max_failures must be a nonnegative integer"))?,
        };
        Ok(Self {
            max_failures,
            timeout: args.timeout(TIMEOUT)?,
            paths: args.paths,
            keyword: args.keyword,
            has_coverage: args.coverage,
            requested: args.runtime,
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
    let manifest = Manifest::of(root);
    DECLARED.into_iter().find(|name| manifest.installs(name))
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
/// With `coverage`, the runner also writes an lcov report into that folder.
fn argv(
    root: &Path,
    name: &str,
    options: &Options,
    report: &Path,
    coverage: Option<&Path>,
) -> Result<Vec<String>> {
    Ok(match name {
        "vitest" => vitest_argv(root, options, report, coverage)?,
        "jest" => jest_argv(root, options, report, coverage)?,
        "bun" => bun_argv(options, report, coverage),
        _ => node_argv(root, options, report, coverage)?,
    })
}

/// node:test has no failure limit, so it runs every test.
fn node_argv(
    root: &Path,
    options: &Options,
    report: &Path,
    coverage: Option<&Path>,
) -> Result<Vec<String>> {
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
    if let Some(folder) = coverage {
        let report = folder.join(Coverage::REPORT);
        argv.push("--experimental-test-coverage".to_owned());
        argv.push("--test-reporter=lcov".to_owned());
        argv.push(format!("--test-reporter-destination={}", report.display()));
    }
    if !options.keyword.is_empty() {
        argv.push(format!("--test-name-pattern={}", options.keyword));
    }
    argv.extend(node_paths(root, &options.paths)?);
    Ok(argv)
}

fn bun_argv(options: &Options, report: &Path, coverage: Option<&Path>) -> Vec<String> {
    let mut argv = vec![
        "bun".to_owned(),
        "test".to_owned(),
        "--reporter=junit".to_owned(),
        format!("--reporter-outfile={}", report.display()),
    ];
    if let Some(folder) = coverage {
        argv.push("--coverage".to_owned());
        argv.push("--coverage-reporter=lcov".to_owned());
        argv.push(format!("--coverage-dir={}", folder.display()));
    }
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

/// The major number of the Jest beside `program`. One that cannot be read counts as new.
fn jest_major(program: &Path) -> u32 {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Installed {
        version: String,
    }
    let modules = program.parent().and_then(Path::parent);
    let installed: Installed = modules
        .map(|modules| crate::json::file(modules.join("jest/package.json")))
        .unwrap_or_default();
    let major = installed.version.split('.').next().unwrap_or_default();
    major.parse().unwrap_or(u32::MAX)
}

fn jest_argv(
    root: &Path,
    options: &Options,
    report: &Path,
    coverage: Option<&Path>,
) -> Result<Vec<String>> {
    let program = binary(root, "jest")?;
    let major = jest_major(Path::new(&program));
    let output = if major < 18 {
        "--jsonOutputFile"
    } else {
        "--outputFile"
    };
    let mut argv = vec![program];
    if let Some(folder) = coverage {
        argv.push("--coverage".to_owned());
        // An older Jest writes lcov by default. The limits are for a run of all tests.
        if major >= 20 {
            argv.push("--coverageReporters=lcovonly".to_owned());
            argv.push("--coverageThreshold={}".to_owned());
        }
        argv.push(format!("--coverageDirectory={}", folder.display()));
    }
    // `--coverageReporters` takes each word up to the next option, so a path never follows it.
    argv.push("--json".to_owned());
    argv.push(format!("{output}={}", report.display()));
    // Jest runs no test when it does not know an option.
    if major >= 20 {
        argv.push("--ci".to_owned());
    }
    if major >= 22 {
        argv.push("--testLocationInResults".to_owned());
    }
    if options.max_failures != 0 {
        argv.push(if major < 24 {
            // It takes no number, and stops after the first file that fails.
            "--bail".to_owned()
        } else {
            format!("--bail={}", options.max_failures)
        });
    }
    if !options.keyword.is_empty() {
        argv.extend(["-t".to_owned(), options.keyword.clone()]);
    }
    argv.extend(options.paths.iter().cloned());
    Ok(argv)
}

fn vitest_argv(
    root: &Path,
    options: &Options,
    report: &Path,
    coverage: Option<&Path>,
) -> Result<Vec<String>> {
    let mut argv = vec![
        binary(root, "vitest")?,
        "run".to_owned(),
        "--reporter=default".to_owned(),
        "--reporter=json".to_owned(),
        format!("--outputFile.json={}", report.display()),
    ];
    if let Some(folder) = coverage {
        argv.extend(
            [
                "--coverage.enabled=true",
                "--coverage.reporter=lcovonly",
                "--coverage.reportOnFailure=true",
                // The limits of the project are for a run of all tests.
                "--coverage.thresholds.lines=0",
                "--coverage.thresholds.branches=0",
                "--coverage.thresholds.functions=0",
                "--coverage.thresholds.statements=0",
            ]
            .map(str::to_owned),
        );
        argv.push(format!("--coverage.reportsDirectory={}", folder.display()));
    }
    if options.max_failures != 0 {
        argv.push(format!("--bail={}", options.max_failures));
    }
    if !options.keyword.is_empty() {
        argv.extend(["-t".to_owned(), options.keyword.clone()]);
    }
    argv.extend(options.paths.iter().cloned());
    Ok(argv)
}

/// Only a newer node:test reads a glob, so a directory becomes its test files.
fn node_paths(root: &Path, paths: &[String]) -> Result<Vec<String>> {
    let mut named = Vec::new();
    for path in paths {
        let directory = root.join(path);
        if !directory.dir_exists() {
            named.push(path.clone());
            continue;
        }
        let files = vis_lang::source_files(&[directory], &NODE_TEST_FILES, usize::MAX)?;
        if files.is_empty() {
            return Err(fault(format!(
                "{path} has no test files; node:test runs *.test.* and *.spec.* files"
            )));
        }
        named.extend(
            files
                .iter()
                .map(|file| relative(&file.to_string_lossy(), root)),
        );
    }
    Ok(named)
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
pub(crate) fn tail(text: &str, count: usize) -> &str {
    let total = text.chars().count();
    if total <= count {
        return text;
    }
    let at = text
        .char_indices()
        .nth(total - count)
        .map_or(0, |(at, _)| at);
    text.get(at..).unwrap_or(text)
}

/// The file name of `path`, or an empty string.
fn file_name(path: &str) -> String {
    Path::new(path)
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default()
}

/// `text` without the ANSI color sequences a runner writes.
pub(crate) fn strip_ansi(text: &str) -> String {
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
    let (digits, rest) = text.split_at_checked(end)?;
    Some((digits.parse().ok()?, rest))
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
        .find_map(|(at, name)| frame_tail(text.get(at + name.len()..)?))
        .unwrap_or(0)
}

fn tidy(mut failures: Vec<TestFailure>, root: &Path) -> Vec<TestFailure> {
    for row in &mut failures {
        row.message = readable(&row.message, root, &row.path, row.line);
    }
    failures
}

/// A failure without the frames of the test runner. The row names `path` and `line`, and the
/// runner log keeps the whole stack.
fn readable(message: &str, root: &Path, path: &str, line: u32) -> String {
    const LIBRARY_FRAMES: usize = 3;
    let is_frame = |row: &str| row.trim_start().starts_with("at ");
    let is_library = |row: &str| {
        ["node_modules", "node:", "<anonymous>", "(native"]
            .iter()
            .any(|part| row.contains(part))
    };
    let has_own = message.lines().any(|row| is_frame(row) && !is_library(row));
    let place = format!("{}:{line}:", root.join(path).to_string_lossy());
    let mut library = 0_usize;
    let kept: Vec<_> = message
        .lines()
        .filter(|row| {
            if !is_frame(row) {
                return true;
            }
            if is_library(row) {
                library = library.saturating_add(1);
                return !has_own && library <= LIBRARY_FRAMES;
            }
            !row.contains(&place)
        })
        .collect();
    let base = format!("{}/", root.to_string_lossy());
    kept.join("\n")
        .replace(&format!("file://{base}"), "")
        .replace(&base, "")
        .trim_end()
        .to_owned()
}

/// The file and line of the first stack frame outside `node_modules`.
fn stack_location(text: &str) -> (String, u32) {
    #[cfg(windows)]
    let normalized = text.replace('\\', "/");
    #[cfg(windows)]
    let text = normalized.as_str();
    let mut from = 0;
    while from < text.len() {
        let Some(offset) = text.get(from..).and_then(|rest| rest.find(['f', '/'])) else {
            break;
        };
        let at = from + offset;
        let rest = text.get(at..).unwrap_or_default();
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
    let end = text
        .get(start..)?
        .find([' ', '\t', '\n', '\r', ':', '(', ')', '\'', '"'])
        .map_or(text.len(), |i| i + start);
    let (path, tail) = text.split_at_checked(end)?;
    if path.len() < 2 {
        return None;
    }
    let line = frame_tail(tail)?;
    // `:line:column` follows the path.
    let (_, after) = digits(tail.get(1..)?)?;
    let (_, after) = digits(after.strip_prefix(':')?)?;
    Some((path.to_owned(), line, text.len() - after.len()))
}

/// The files that bun test names in its output as failed to load.
///
/// Bun leaves such a file out of its JUnit report.
fn unloaded(output: &str, root: &Path) -> Vec<TestFailure> {
    let lines: Vec<&str> = output.lines().collect();
    let mut rows = Vec::new();
    let mut rest = lines.as_slice();
    while let [line, after @ ..] = rest {
        rest = after;
        if let [blank, title, dashes, body @ ..] = after
            && let Some(file) = unloaded_file(line)
            && blank.is_empty()
            && *title == "# Unhandled error between tests"
            && is_dashes(dashes)
            && let Some(end) = body.iter().position(|line| is_dashes(line))
        {
            rows.push(TestFailure {
                test: file_name(file),
                path: relative(&root.join(file).to_string_lossy(), root),
                line: 0,
                message: body
                    .get(..end)
                    .unwrap_or_default()
                    .join("\n")
                    .trim()
                    .to_owned(),
            });
            rest = body.get(end + 1..).unwrap_or_default();
        }
    }
    rows
}

/// Gives each failure without a reason the one that bun test printed.
///
/// Bun before 1.4 reports only the kind of an error. Its output has the error
/// above the `(fail)` line of the test, in the order of the report.
fn explain(failures: &mut [TestFailure], printed: &str, root: &Path) {
    let mut told = printed_failures(printed).into_iter();
    for row in failures.iter_mut().filter(|row| row.message.is_empty()) {
        let Some((title, reason)) = told.find(|(title, _)| title.ends_with(&row.test)) else {
            continue;
        };
        row.test = title;
        row.line = line_in(&reason, &row.path);
        row.message = readable(&reason, root, &row.path, row.line);
    }
}

/// The title and the error of each `(fail)` line that bun test printed.
fn printed_failures(printed: &str) -> Vec<(String, String)> {
    let mut rows = Vec::new();
    let mut above = Vec::new();
    for line in printed.lines() {
        if let Some(title) = line.strip_prefix("(fail) ") {
            // A caret line ends the source excerpt; the error follows it.
            let mut error = above.iter().copied();
            error.by_ref().find(|line: &&str| line.trim() == "^");
            let error = error.collect::<Vec<_>>();
            // The time is there only when the test took some.
            let title = title
                .strip_suffix("ms]")
                .and_then(|timed| timed.rsplit_once(" ["))
                .map_or(title, |(title, _)| title);
            rows.push((title.replace(" > ", " › "), error.join("\n")));
        } else if !["(pass) ", "(skip) ", "(todo) "]
            .iter()
            .any(|mark| line.starts_with(mark))
        {
            above.push(line);
            continue;
        }
        above.clear();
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
        tidy(failures, root),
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
                // bun test wraps each file in a suite named after the file. Before 1.3
                // only its cases name that file.
                "testsuite" => {
                    let name = child.attribute("name").unwrap_or_default();
                    let file = child
                        .attribute("file")
                        .or_else(|| child.children().find_map(|case| case.attribute("file")));
                    if name == file.unwrap_or_default() {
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
        // Runners give the reason once more in the body, after the kind of the error.
        let head = reason.lines().next().unwrap_or_default();
        let repeats = body.contains(reason.as_str())
            && body.lines().next().is_some_and(|line| line.contains(head));
        let message = if body.is_empty() {
            reason
        } else if repeats {
            body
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

/// The JSON report of Jest and Vitest.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct JsonReport {
    #[serde(deserialize_with = "or_default")]
    num_total_tests: u64,
    #[serde(deserialize_with = "or_default")]
    num_passed_tests: u64,
    #[serde(deserialize_with = "or_default")]
    num_failed_tests: u64,
    #[serde(deserialize_with = "or_default")]
    num_pending_tests: u64,
    #[serde(deserialize_with = "or_default")]
    num_todo_tests: u64,
    #[serde(deserialize_with = "rows")]
    test_results: Vec<Suite>,
}

/// One test file.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Suite {
    #[serde(deserialize_with = "or_default")]
    name: String,
    #[serde(deserialize_with = "or_default")]
    status: Outcome,
    #[serde(deserialize_with = "or_default")]
    message: String,
    #[serde(deserialize_with = "rows")]
    assertion_results: Vec<Assertion>,
}

/// One test.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Assertion {
    #[serde(deserialize_with = "or_default")]
    status: Outcome,
    /// The names of the groups around it.
    #[serde(deserialize_with = "rows")]
    ancestor_titles: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    title: String,
    #[serde(deserialize_with = "rows")]
    failure_messages: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    location: Location,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Location {
    #[serde(deserialize_with = "or_default")]
    line: u64,
}

#[derive(Clone, Copy, Default, Deserialize, PartialEq)]
#[serde(rename_all = "lowercase")]
enum Outcome {
    Failed,
    #[default]
    #[serde(other)]
    Other,
}

/// A Jest or Vitest JSON report as a result. A file that fails before its tests
/// run, for example on an import error, counts as one failure.
fn json_result(report: JsonReport, root: &Path, output: &str, duration_ms: u64) -> TestResult {
    let mut failures = Vec::new();
    let mut broken = 0;
    for suite in report.test_results {
        let path = suite.name.as_str();
        let mut ran_a_failure = false;
        for case in suite.assertion_results {
            if case.status != Outcome::Failed {
                continue;
            }
            ran_a_failure = true;
            let message = strip_ansi(&case.failure_messages.join("\n"))
                .trim()
                .to_owned();
            let line = match case.location.line {
                0 => line_in(&message, path),
                line => whole(line),
            };
            let mut names = case.ancestor_titles;
            names.retain(|name| !name.is_empty());
            names.push(case.title);
            failures.push(TestFailure {
                test: names.join(" › "),
                path: relative(path, root),
                line,
                message,
            });
        }
        let message = strip_ansi(&suite.message).trim().to_owned();
        if suite.status == Outcome::Failed && !message.is_empty() && !ran_a_failure {
            broken += 1;
            failures.push(TestFailure {
                test: file_name(path),
                path: relative(path, root),
                line: line_in(&message, path),
                message,
            });
        }
    }
    result(
        whole(report.num_total_tests).saturating_add(broken),
        whole(report.num_passed_tests),
        whole(report.num_failed_tests).saturating_add(broken),
        whole(report.num_pending_tests).saturating_add(whole(report.num_todo_tests)),
        duration_ms,
        tidy(failures, root),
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
        is_passed: total > 0 && failed == 0 && failures.is_empty(),
        failures,
        output,
        coverage: None,
    }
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
            // Tests run at the same time, and two of them can read the same clock value.
            static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
            let number = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            let nanos = SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .map_or(0, |elapsed| elapsed.as_nanos());
            let root = std::env::temp_dir().join(format!(
                "javascript-runner-{}-{nanos}-{number}",
                std::process::id()
            ));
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
                serde_json::from_value(json!({"testResults":[]})).unwrap(),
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
        let report = serde_json::from_value(report).unwrap();
        let counted = json_result(report, root, "", 0);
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
    fn a_test_outside_a_group_has_only_its_own_name() {
        // Vitest 1 gives such a test one group without a name.
        let report = json!({"numTotalTests": 1, "numFailedTests": 1, "testResults": [{
        "name": "/project/a.test.ts", "status": "failed", "assertionResults": [
            {"status": "failed", "ancestorTitles": [""], "title": "adds", "failureMessages": ["boom"]}
        ]}]});
        let counted = json_result(
            serde_json::from_value(report).expect("a report"),
            Path::new("/project"),
            "",
            0,
        );
        assert_eq!(counted.failures[0].test, "adds");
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
        assert!(
            failure
                .message
                .starts_with("Error [ERR_TEST_FAILURE]: 2 == 3\n")
        );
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
                .starts_with("AssertionError: expect(received).toBe(expected)")
        );
        assert_eq!(failure.message.matches("Expected: 3").count(), 1);
    }
    #[test]
    fn a_bun_that_reports_no_reason_is_read_from_its_output() {
        // What bun 1.2.15 writes: the report names only the kind of the error.
        let xml = r#"<testsuites name="bun test" tests="4" failures="3">
  <testsuite name="a.test.ts" tests="4" failures="3">
    <testcase name="good" classname="group" time="0" file="a.test.ts" assertions="0" />
    <testcase name="bad" classname="group" time="0" file="a.test.ts" assertions="1">
      <failure type="AssertionError" />
    </testcase>
    <testcase name="thrown" classname="group" time="0" file="a.test.ts" assertions="0">
      <failure type="AssertionError" />
    </testcase>
    <testcase name="late" classname="" time="0" file="a.test.ts" assertions="0">
      <failure type="AssertionError" />
    </testcase>
  </testsuite>
</testsuites>"#;
        let printed = "bun test v1.2.15 (df017990)

a.test.ts:
(pass) group > good
noise
2 | function helper() { throw new TypeError('boom'); }
3 |   test('bad', () => { expect(1).toBe(2); });
                                    ^
error: expect(received).toBe(expected)

Expected: 2
Received: 1

      at <anonymous> (/project/a.test.ts:3:33)
(fail) group > bad [1.85ms]
2 | function helper() { throw new TypeError('boom'); }
                              ^
TypeError: boom
      at helper (/project/src/helper.ts:2:27)
      at <anonymous> (/project/a.test.ts:4:26)
(fail) group > thrown [0.07ms]
(fail) late

 1 pass
 3 fail
";
        let root = Path::new("/project");
        let mut counted = junit_result(xml, root, "", 8, Vec::new()).expect("a report");
        explain(&mut counted.failures, printed, root);
        let rows: Vec<_> = counted
            .failures
            .iter()
            .map(|row| (row.test.as_str(), row.line, row.message.as_str()))
            .collect();
        assert_eq!(
            rows,
            [
                (
                    "group › bad",
                    3,
                    "error: expect(received).toBe(expected)\n\nExpected: 2\nReceived: 1\n\n      at <anonymous> (a.test.ts:3:33)"
                ),
                (
                    "group › thrown",
                    4,
                    "TypeError: boom\n      at helper (src/helper.ts:2:27)"
                ),
                ("late", 0, ""),
            ]
        );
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
            failure.message, "Error: boom",
            "the row has the place, and the other frame is a library"
        );
    }

    #[test]
    fn a_failure_keeps_its_own_frames_and_drops_the_runner() {
        let root = Path::new("/project");
        let message = "AssertionError: expected 1 to be 2\n    at total (/project/src/cart.ts:4:9)\n    at /project/test/cart.test.ts:7:20\n    at file:///project/node_modules/vitest/dist/runner.js:155:11\n    at new Promise (<anonymous>)\n    at node:internal/process/task_queues:103:5";
        assert_eq!(
            readable(message, root, "test/cart.test.ts", 7),
            "AssertionError: expected 1 to be 2\n    at total (src/cart.ts:4:9)"
        );
        let library = "TypeError: bad config\n    at a (/project/node_modules/x/1.js:1:1)\n    at b (/project/node_modules/x/2.js:1:1)\n    at c (/project/node_modules/x/3.js:1:1)\n    at d (/project/node_modules/x/4.js:1:1)";
        assert_eq!(
            readable(library, root, "test/cart.test.ts", 0)
                .lines()
                .count(),
            4,
            "without an own frame the first library frames are the only trace"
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
    fn explicit_paths_and_keyword_reach_each_runner() {
        let project = Project::new("{}");
        let root = project.path();
        let bin = root.join("node_modules/.bin");
        std::fs::create_dir_all(&bin).unwrap();
        let selected = options(json!({"paths":"./one.test.js","keyword":"works"})).unwrap();
        for name in ["vitest", "jest", "node", "bun"] {
            if matches!(name, "vitest" | "jest") {
                std::fs::write(bin.join(name), "").unwrap();
            }
            let args = argv(root, name, &selected, &root.join("report"), None).unwrap();
            assert_eq!(args.last().unwrap(), "./one.test.js");
            if name == "node" {
                assert!(args.contains(&"--test-name-pattern=works".into()));
            } else {
                assert!(args.windows(2).any(|pair| pair == ["-t", "works"]));
            }
        }
        assert!(options(json!({"affected":true})).is_err());
    }

    #[test]
    fn an_old_jest_gets_only_the_options_that_it_knows() {
        let project = Project::new("{}");
        let modules = project.path().join("node_modules");
        std::fs::create_dir_all(modules.join(".bin")).unwrap();
        std::fs::create_dir_all(modules.join("jest")).unwrap();
        std::fs::write(modules.join(".bin/jest"), "").unwrap();
        let limited = Options {
            max_failures: 2,
            ..Options::default()
        };
        let location = "--testLocationInResults";
        for (manifest, expected) in [
            (
                r#"{"version":"17.0.3"}"#,
                vec!["--json", "--jsonOutputFile=r", "--bail"],
            ),
            (
                r#"{"version":"19.0.2"}"#,
                vec!["--json", "--outputFile=r", "--bail"],
            ),
            (
                r#"{"version":"20.0.0"}"#,
                vec!["--json", "--outputFile=r", "--ci", "--bail"],
            ),
            (
                r#"{"version":"22.0.0"}"#,
                vec!["--json", "--outputFile=r", "--ci", location, "--bail"],
            ),
            (
                r#"{"version":"24.0.0-alpha.1"}"#,
                vec!["--json", "--outputFile=r", "--ci", location, "--bail=2"],
            ),
            // A release that cannot be read counts as a new one.
            (
                "{}",
                vec!["--json", "--outputFile=r", "--ci", location, "--bail=2"],
            ),
        ] {
            std::fs::write(modules.join("jest/package.json"), manifest).unwrap();
            let args = argv(project.path(), "jest", &limited, Path::new("r"), None).unwrap();
            assert_eq!(args[1..], expected, "{manifest}");
        }
    }

    #[test]
    fn only_a_file_with_code_can_miss_from_a_report() {
        for text in [
            "export const a = 1",
            "  function b() {}",
            "export default class {}",
            "exports.a = b",
        ] {
            assert!(has_code(text), "{text}");
        }
        for text in [
            "",
            "export interface A {\n  a: number\n}",
            "export * from './a'",
            "type A = 'const'",
            "/**\n * class of a thing\n */",
            "type B<\n  const Path extends string = ''\n> = Path",
        ] {
            assert!(!has_code(text), "{text}");
        }
        assert!(
            is_setting("vite.config.ts")
                && is_setting("src/a.d.ts")
                && !is_setting("src/config.ts")
        );
    }

    #[test]
    fn each_runner_writes_its_coverage_as_lcov() {
        let project = Project::new("{}");
        let modules = project.path().join("node_modules");
        std::fs::create_dir_all(modules.join(".bin")).unwrap();
        std::fs::create_dir_all(modules.join("jest")).unwrap();
        for name in ["jest", "vitest"] {
            std::fs::write(modules.join(".bin").join(name), "").unwrap();
        }
        let asked = options(json!({"coverage": true, "paths": ["a.test.js"]})).unwrap();
        let args = |name: &str| {
            let folder = Some(Path::new("c"));
            argv(project.path(), name, &asked, Path::new("r"), folder).unwrap()
        };
        let has = |name: &str, wanted: &[&str]| {
            let args = args(name);
            for word in wanted {
                assert!(args.iter().any(|arg| arg == word), "{word}: {args:?}");
            }
        };
        let report = Path::new("c").join("lcov.info");
        let node = format!("--test-reporter-destination={}", report.display());
        has("node", &["--experimental-test-coverage", &node]);
        has("bun", &["--coverage", "--coverage-dir=c"]);
        has("vitest", &["--coverage.reportsDirectory=c"]);
        has(
            "jest",
            &["--coverageReporters=lcovonly", "--coverageDirectory=c"],
        );
        // An option with a list would take the path too.
        assert_eq!(args("jest").last().unwrap(), "a.test.js");
        assert!(
            !args("jest").ends_with(&["--coverageReporters=lcovonly".into(), "a.test.js".into()])
        );
        std::fs::write(modules.join("jest/package.json"), r#"{"version":"19.0.2"}"#).unwrap();
        let old = args("jest").join(" ");
        assert!(
            old.contains("--coverage --coverageDirectory=c --json"),
            "{old}"
        );
    }

    #[test]
    fn tests_and_packages_are_not_measured() {
        for path in [
            "test/a.js",
            "src/a.test.ts",
            "src/__tests__/b.js",
            "node_modules/x/y.js",
        ] {
            assert!(is_test_file(path), "{path}");
        }
        for path in ["src/test.js", "src/latest/a.js", "index.mjs"] {
            assert!(!is_test_file(path), "{path}");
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
    fn node_gets_the_test_files_of_a_directory_by_name() {
        // Node before 21 knows no glob, and it runs every file of a directory.
        let project = Project::new("{}");
        let root = project.path();
        for name in [
            "test/a.test.js",
            "test/deep/b.spec.ts",
            "test/helper.js",
            "test/node_modules/x/c.test.js",
            "docs/readme.md",
        ] {
            let file = root.join(name);
            std::fs::create_dir_all(file.parent().expect("a directory")).expect("a directory");
            std::fs::write(file, "").expect("a file");
        }
        assert_eq!(
            node_paths(root, &["test/".to_owned(), "one.test.js".to_owned()]).expect("files"),
            [
                Path::new("test").join("a.test.js"),
                Path::new("test").join("deep").join("b.spec.ts"),
                PathBuf::from("one.test.js"),
            ]
            .map(|path| path.to_string_lossy().into_owned())
        );
        let refused = message(node_paths(root, &["docs".to_owned()]).expect_err("a refusal"));
        assert!(refused.contains("docs has no test files"), "{refused}");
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
            None,
        );
        assert_eq!(argv[0], "bun");
        assert!(argv.contains(&"--bail=2".to_owned()));
        assert_eq!(
            argv[argv.len() - 5..].to_vec(),
            ["-t", "adds", "./test", "/abs/x", "./y"].map(str::to_owned)
        );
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
        assert_eq!(options(json!({"paths": "test"})).unwrap().paths, ["test"]);
        let some = options(json!({"paths": ["a", "", "b"]})).unwrap();
        assert_eq!(some.paths, ["a", "b"]);
        assert!(options(json!({})).unwrap().paths.is_empty());
    }
}
