//! Read-only checks with the project's installed TypeScript, Oxlint, ESLint, Biome and check scripts.
use std::{
    collections::HashSet,
    hash::{DefaultHasher, Hash as _, Hasher as _},
    path::{Path, PathBuf},
    pin::Pin,
    sync::atomic::{AtomicU64, Ordering},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use serde_json::Value;
use vis_extension::{CallContext, Result};
use vis_lang::{
    Diagnostic, Level, LintResult, ToolRun,
    json::{or_default, rows},
};

use crate::{
    Args,
    json::{Manifest, present},
    runner::{self, Scratch},
    runtime,
};

pub(crate) const BIOME_CONFIGS: &[&str] = &["biome.json", "biome.jsonc"];

pub(crate) const MARKERS: &[&str] = &[
    "package.json",
    "tsconfig.json",
    "jsconfig.json",
    "bun.lock",
    "bun.lockb",
    "eslint.config.js",
    "eslint.config.mjs",
    "eslint.config.cjs",
    "eslint.config.ts",
    "eslint.config.mts",
    "eslint.config.cts",
    ".eslintrc",
    ".eslintrc.js",
    ".eslintrc.cjs",
    ".eslintrc.json",
    ".eslintrc.yaml",
    ".eslintrc.yml",
];

/// Look no farther than the first repository boundary for project-owned files.
pub(crate) fn scope(start: &Path) -> impl Iterator<Item = &Path> {
    start.ancestors().scan(false, |ended, path| {
        if *ended {
            return None;
        }
        *ended = path.join(".git").entry_exists();
        Some(path)
    })
}

pub(crate) fn recognized(path: &Path) -> bool {
    MARKERS
        .iter()
        .chain(BIOME_CONFIGS)
        .any(|marker| path.join(marker).file_exists())
}

pub(crate) fn binary(root: &Path, name: &str) -> Option<String> {
    let name = if cfg!(windows) {
        format!("{name}.cmd")
    } else {
        name.into()
    };
    scope(root)
        .map(|dir| dir.join("node_modules/.bin").join(&name))
        .find(|bin| bin.file_exists())
        .map(|bin| bin.to_string_lossy().into_owned())
}

fn ts_config(root: &Path) -> Option<PathBuf> {
    scope(root)
        .flat_map(|dir| [dir.join("tsconfig.json"), dir.join("jsconfig.json")])
        .find(|config| config.file_exists())
}

/// `tsconfig.json`. Only the keys that name other files.
#[derive(Default, Deserialize)]
#[serde(default)]
struct TsConfig {
    #[serde(deserialize_with = "rows")]
    references: Vec<TsReference>,
    #[serde(deserialize_with = "or_default")]
    files: Option<Vec<Value>>,
    #[serde(rename = "include", deserialize_with = "present")]
    has_include: bool,
}

#[derive(Deserialize)]
struct TsReference {
    #[serde(default, deserialize_with = "or_default")]
    path: Option<String>,
}

/// The configs `tsc --project` must check: the config itself unless it is an
/// empty solution (`"files": []` and no `include`), then each project it references.
fn ts_projects(config: &Path) -> Vec<PathBuf> {
    let mut projects = Vec::new();
    let mut seen = Vec::new();
    let mut queue = vec![config.to_path_buf()];
    while let Some(config) = queue.pop() {
        if seen.contains(&config) {
            continue;
        }
        seen.push(config.clone());
        let parsed: TsConfig = vis_lang::fs::read_to_string(&config)
            .ok()
            .and_then(|text| serde_json::from_str::<Value>(&jsonc(&text)).ok())
            .and_then(|value| TsConfig::deserialize(value).ok())
            .unwrap_or_default();
        let solution = parsed.files.is_some_and(|files| files.is_empty()) && !parsed.has_include;
        if !(solution && !parsed.references.is_empty()) {
            projects.push(config.clone());
        }
        let dir = config.parent().unwrap_or(Path::new("."));
        for path in parsed
            .references
            .iter()
            .rev()
            .filter_map(|row| row.path.as_ref())
        {
            let path = dir.join(path);
            queue.push(if path.dir_exists() {
                path.join("tsconfig.json")
            } else {
                path
            });
        }
    }
    projects
}

/// JSON with comments and trailing commas, as tsconfig allows, made plain JSON.
fn jsonc(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    let mut string = false;
    while let Some(c) = chars.next() {
        if string {
            out.push(c);
            if c == '\\' {
                out.extend(chars.next());
            } else if c == '"' {
                string = false;
            }
            continue;
        }
        match (c, chars.peek()) {
            ('"', _) => {
                string = true;
                out.push(c);
            }
            ('/', Some('/')) => while chars.next_if(|&n| n != '\n').is_some() {},
            ('/', Some('*')) => {
                chars.next();
                let mut last = ' ';
                for n in chars.by_ref() {
                    if last == '*' && n == '/' {
                        break;
                    }
                    last = n;
                }
            }
            _ => out.push(c),
        }
    }
    // Drop a comma that only whitespace separates from a closing bracket.
    let mut plain = String::with_capacity(out.len());
    let mut rest = out.chars().peekable();
    let mut string = false;
    while let Some(c) = rest.next() {
        if string {
            plain.push(c);
            if c == '\\' {
                plain.extend(rest.next());
            } else if c == '"' {
                string = false;
            }
            continue;
        }
        if c == ',' {
            let tail: String = rest
                .clone()
                .skip_while(|n| n.is_whitespace())
                .take(1)
                .collect();
            if tail == "}" || tail == "]" {
                continue;
            }
        }
        string = c == '"';
        plain.push(c);
    }
    plain
}

/// A check that the project asks for and that did not happen. `chosen_by` names what ran.
fn missing(message: impl Into<String>) -> Diagnostic {
    Diagnostic {
        level: Level::Warning,
        rule: "check/coverage".into(),
        message: message.into(),
        ..Diagnostic::default()
    }
}

/// How much of the output of a failed `lint` script the result keeps.
const SCRIPT_TAIL: usize = 8_000;

/// How long the state of a project that nobody checks stays.
const STATE_AGE: Duration = Duration::from_secs(30 * 24 * 3600);

/// The incremental state of one TypeScript project, kept between checks and sessions.
///
/// TypeScript compares the content of each file with it, so old state costs time and
/// never hides an error. A check works on its own copy in its scratch directory.
/// Paths in the file are relative to that directory: the same depth gives the same paths.
struct BuildInfo {
    kept: Option<PathBuf>,
    used: PathBuf,
}

impl BuildInfo {
    fn take(state: Option<&Path>, scratch: &Path, project: &Path) -> Self {
        let mut hash = DefaultHasher::new();
        (project, scratch.components().count()).hash(&mut hash);
        let name = format!("{:016x}.tsbuildinfo", hash.finish());
        let info = Self {
            kept: state.map(|dir| dir.join("types").join(&name)),
            used: scratch.join(name),
        };
        if let Some(kept) = &info.kept {
            // Without earlier state the check is slower, not wrong.
            vis_lang::fs::copy(kept, &info.used).ok();
        }
        info
    }

    /// Publish the whole file at once: checks of other sessions read it.
    fn keep(&self) {
        let Some((kept, dir)) = self
            .kept
            .as_ref()
            .and_then(|kept| Some((kept, kept.parent()?)))
        else {
            return;
        };
        static WRITE: AtomicU64 = AtomicU64::new(0);
        let next = WRITE.fetch_add(1, Ordering::Relaxed);
        let staged = dir.join(format!("{}-{next}.tmp", std::process::id()));
        if vis_lang::fs::create_dir_all(dir).is_ok()
            && vis_lang::fs::copy(&self.used, &staged)
                .and_then(|_| vis_lang::fs::rename(&staged, kept))
                .is_err()
        {
            vis_lang::fs::remove_file(&staged).ok();
        }
        drop_old_state(dir);
    }
}

fn drop_old_state(dir: &Path) {
    for entry in vis_lang::fs::read_dir(dir).into_iter().flatten().flatten() {
        let path = entry.path();
        let age = path.link_meta().and_then(|meta| meta.modified());
        if age.is_ok_and(|at| at.elapsed().is_ok_and(|age| age > STATE_AGE)) {
            vis_lang::fs::remove_file(&path).ok();
        }
    }
}

/// What one checker found, or why it did not run.
#[derive(Default)]
struct Part {
    files: u32,
    diagnostics: Vec<Diagnostic>,
    /// The checkers that the project names and does not have.
    absent: Vec<Diagnostic>,
    commands: Vec<Vec<String>>,
    /// The checkers that ran.
    ran: Vec<String>,
    /// The scripts whose work these checkers do.
    covers: Vec<String>,
}

impl Part {
    /// Nothing to say about a tool that the project does not use.
    fn absent(is_expected: bool, message: &str) -> Self {
        Self {
            absent: is_expected.then(|| missing(message)).into_iter().collect(),
            ..Self::default()
        }
    }
}

type Checking<'a> = Pin<Box<dyn Future<Output = Result<Part>> + 'a>>;

/// Run each checker of the project. They only read it, so they run at the same time.
pub(crate) async fn run(cx: &CallContext, root: &Path, args: &Args) -> Result<LintResult> {
    let timeout = args.timeout(120.0)?;
    let mut parts: Vec<Checking<'_>> = vec![
        Box::pin(async {
            crate::repl::warm(cx, root).await;
            Ok(Part::default())
        }),
        Box::pin(types(cx, root, timeout)),
        Box::pin(types_script(cx, root, timeout)),
    ];
    if args.lint.unwrap_or(true) {
        parts.push(Box::pin(biome(cx, root, timeout)));
        parts.push(Box::pin(oxlint(cx, root, timeout)));
        parts.push(Box::pin(eslint(cx, root, timeout)));
        parts.push(Box::pin(lint_script(cx, root, timeout)));
    }
    let mut all = Part::default();
    for part in vis_lang::join_all(parts).await {
        let part = part?;
        all.files = all.files.max(part.files);
        all.diagnostics.extend(part.diagnostics);
        all.absent.extend(part.absent);
        all.commands.extend(part.commands);
        all.ran.extend(part.ran);
        all.covers.extend(part.covers);
    }
    Ok(all.into_result(args.lint.unwrap_or(true)))
}

impl Part {
    /// The answer of the whole check. One sentence tells that no checker was there.
    fn into_result(self, has_lint: bool) -> LintResult {
        let Self {
            files,
            mut diagnostics,
            absent,
            mut commands,
            mut ran,
            covers,
        } = self;
        if ran.is_empty() && diagnostics.is_empty() {
            diagnostics.push(missing(if has_lint {
            "Nothing was checked: the project has no installed TypeScript, ESLint, Oxlint or \
             Biome, and no typecheck or lint script."
        } else {
            "Nothing was checked: the project has no installed TypeScript and no typecheck script."
        }));
        } else {
            diagnostics.extend(absent);
        }
        // The type check script can start the same compiler.
        let mut seen = HashSet::new();
        diagnostics.retain(|row| {
            row.path.is_empty()
                || seen.insert((
                    row.path.clone(),
                    row.line,
                    row.column,
                    row.rule.clone(),
                    row.message.clone(),
                ))
        });
        diagnostics.sort_by(|a, b| (&a.path, a.line, a.column).cmp(&(&b.path, b.line, b.column)));
        let mut result = LintResult::of("javascript", files, diagnostics);
        if !ran.is_empty() {
            ran.extend(covers);
        }
        result.chosen_by = ran.join(" + ");
        if commands.len() == 1 {
            result.command = commands.pop().unwrap_or_default();
        }
        result
    }
}

/// A checker that saw no file checked nothing.
fn saw_files(tool: &str, files: u32, found: &[Diagnostic]) -> Option<Diagnostic> {
    (files == 0 && found.is_empty())
        .then(|| missing(format!("{tool}: found no files in the project directory")))
}

/// The arguments of `tool` in the `lint` script, without those that write files or shape the
/// report. `None` when the script does not start it in a plain way.
fn script_args(line: &str, tool: &str) -> Option<Vec<String>> {
    if line.contains(['\'', '"', '`', '$', '(', '<', '>', '|', ';']) {
        return None;
    }
    let mut starts = line.split("&&").filter_map(|step| {
        let mut words = step.split_whitespace().skip_while(|word| *word == "npx");
        (words.next() == Some(tool)).then(|| words.collect::<Vec<_>>())
    });
    // Two starts need two reports, and `cd` moves the paths: then the whole project is right.
    let step = starts.next().filter(|_| starts.next().is_none())?;
    if line.split("&&").any(|step| step.trim().starts_with("cd ")) {
        return None;
    }
    let mut args = Vec::new();
    let mut words = step.into_iter();
    while let Some(word) = words.next() {
        match word {
            "-f" | "--format" | "--max-warnings" | "-o" | "--output-file" => drop(words.next()),
            _ if ["--fix", "--format=", "--max-warnings=", "--output-file="]
                .iter()
                .any(|flag| word.starts_with(flag)) => {}
            _ => args.push(word.to_owned()),
        }
    }
    Some(args)
}

fn lint_line(root: &Path) -> String {
    let mut manifest = Manifest::of(root);
    // The project names its scripts.
    // ast-grep-ignore: json-read-by-name
    manifest.scripts.remove("lint").unwrap_or_default()
}

const OXLINT_CONFIGS: [&str; 3] = [".oxlintrc.json", ".oxlintrc.jsonc", "oxlint.config.ts"];

/// The lint script decides when there is one: a script of the project can give the same
/// config to a wrapper that brings its own plugins.
fn script_names(root: &Path, tool: &str) -> Option<bool> {
    let line = lint_line(root);
    (!line.is_empty()).then(|| line.split_whitespace().any(|word| word == tool))
}

fn oxlint_expected(root: &Path) -> bool {
    script_names(root, "oxlint").unwrap_or_else(|| {
        scope(root).any(|dir| {
            Manifest::of(dir).declares("oxlint")
                || OXLINT_CONFIGS
                    .iter()
                    .any(|name| dir.join(name).file_exists())
        })
    })
}

/// Without a lint script, Oxlint does the work when the project has both.
fn eslint_expected(root: &Path) -> bool {
    script_names(root, "eslint").unwrap_or_else(|| {
        !oxlint_expected(root)
            && scope(root).any(|dir| {
                let manifest = Manifest::of(dir);
                manifest.declares("eslint")
                    || manifest.has_eslint_config
                    || MARKERS
                        .iter()
                        .filter(|name| name.contains("eslint"))
                        .any(|name| dir.join(name).file_exists())
            })
    })
}

async fn eslint(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    // A transitive eslint binary without a project config checks no files.
    let wanted = eslint_expected(root);
    let Some(eslint) = binary(root, "eslint").filter(|_| wanted) else {
        return Ok(Part::absent(
            wanted,
            "ESLint: skipped; no project-local executable",
        ));
    };
    let mut argv = vec![eslint, "--format".into(), "json".into()];
    let args = script_args(&lint_line(root), "eslint").filter(|args| !args.is_empty());
    let is_whole = args.is_none();
    argv.extend(args.unwrap_or_else(|| vec![".".into()]));
    let output = invoke(cx, root, argv, timeout).await?;
    let (files, mut diagnostics) = eslint_findings(root, &output);
    if is_whole {
        diagnostics = without_ignored(cx, root, diagnostics).await;
    }
    diagnostics.extend(saw_files("ESLint", files, &diagnostics));
    Ok(Part {
        files,
        diagnostics,
        commands: vec![output.command],
        ran: vec!["ESLint".into()],
        ..Part::default()
    })
}

/// Drop the findings in files that Git ignores, such as build output. ESLint and Biome read
/// these files when nobody names others, and Oxlint does not. Only findings start Git.
async fn without_ignored(
    cx: &CallContext,
    root: &Path,
    mut diagnostics: Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    let paths: HashSet<&str> = diagnostics.iter().map(|row| row.path.as_str()).collect();
    let paths: Vec<_> = paths.into_iter().filter(|path| !path.is_empty()).collect();
    if paths.is_empty() {
        return diagnostics;
    }
    let listed = vis_lang::run(cx, ["git", "check-ignore", "-z", "--stdin"])
        .cwd(root)
        .stdin(paths.join("\0"))
        .await;
    // Without Git or a repository, no file is ignored.
    if let Ok(listed) = listed
        && listed.is_ok()
    {
        let ignored: HashSet<&str> = listed.out.split('\0').collect();
        diagnostics.retain(|row| row.path.is_empty() || !ignored.contains(row.path.as_str()));
    }
    diagnostics
}

async fn oxlint(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    // Other tools bring an oxlint binary of their own.
    let wanted = oxlint_expected(root);
    let Some(oxlint) = binary(root, "oxlint").filter(|_| wanted) else {
        return Ok(Part::absent(
            wanted,
            "Oxlint: skipped; no project-local executable",
        ));
    };
    // Without a .gitignore it also reads the installed packages.
    let mut argv = vec![
        oxlint,
        "--format=json".into(),
        "--ignore-pattern=node_modules".into(),
    ];
    argv.extend(script_args(&lint_line(root), "oxlint").unwrap_or_default());
    let output = invoke(cx, root, argv, timeout).await?;
    let (files, mut diagnostics) = oxlint_findings(root, &output);
    diagnostics.extend(saw_files("Oxlint", files, &diagnostics));
    Ok(Part {
        files,
        diagnostics,
        commands: vec![output.command],
        ran: vec!["Oxlint".into()],
        ..Part::default()
    })
}

#[derive(Deserialize)]
struct OxlintReport {
    diagnostics: Vec<OxlintRow>,
    #[serde(default)]
    number_of_files: u32,
}

#[derive(Deserialize)]
struct OxlintRow {
    message: String,
    #[serde(default)]
    code: String,
    #[serde(default)]
    severity: String,
    #[serde(default)]
    help: String,
    #[serde(default)]
    filename: String,
    #[serde(default)]
    labels: Vec<OxlintLabel>,
}

#[derive(Deserialize)]
struct OxlintLabel {
    #[serde(default)]
    label: String,
    span: OxlintSpan,
}

/// The name that the config of Oxlint takes: `no-undef` for `eslint(no-undef)`, and
/// `typescript/no-namespace` for `typescript(no-namespace)`.
fn oxlint_rule(code: &str) -> String {
    let Some((plugin, rule)) = code.strip_suffix(')').and_then(|code| code.split_once('(')) else {
        return code.to_owned();
    };
    match plugin.strip_prefix("eslint-plugin-").unwrap_or(plugin) {
        "eslint" => rule.to_owned(),
        plugin => format!("{plugin}/{rule}"),
    }
}

#[derive(Clone, Copy, Default, Deserialize)]
struct OxlintSpan {
    #[serde(default)]
    line: u32,
    #[serde(default)]
    column: u32,
}

/// The message with its other places: the first one can be the declaration, and a later one
/// the line that is wrong.
fn explained(row: OxlintRow) -> String {
    let mut message = row.message;
    let first = row.labels.first().map(|label| label.span.line);
    for label in row.labels.iter().skip(1).take(3) {
        if Some(label.span.line) != first && !label.label.is_empty() {
            message.push_str(&format!("\n  line {}: {}", label.span.line, label.label));
        }
    }
    if !row.help.is_empty() {
        message.push_str(&format!("\n  help: {}", row.help));
    }
    message
}

fn oxlint_findings(root: &Path, run: &ToolRun) -> (u32, Vec<Diagnostic>) {
    // With no file to lint, a line of text comes before the report.
    let json = run.out.find('{').and_then(|at| run.out.get(at..));
    let Some(Ok(report)) = json.map(serde_json::from_str::<OxlintReport>) else {
        return (0, vec![failed(root, "oxlint", run)]);
    };
    let mut diagnostics: Vec<_> = report
        .diagnostics
        .into_iter()
        .map(|row| {
            let at = row
                .labels
                .first()
                .map(|label| label.span)
                .unwrap_or_default();
            Diagnostic {
                path: relative(root, Path::new(&row.filename)),
                line: at.line,
                column: at.column,
                level: if row.severity == "error" {
                    Level::Error
                } else {
                    Level::Warning
                },
                rule: oxlint_rule(&row.code),
                message: explained(row),
            }
        })
        .collect();
    if !run.is_ok() && diagnostics.is_empty() && report.number_of_files > 0 {
        diagnostics.push(failed(root, "oxlint", run));
    }
    (report.number_of_files, diagnostics)
}

async fn biome(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    let Some(biome) = binary(root, "biome") else {
        let expected = scope(root).any(|dir| {
            BIOME_CONFIGS
                .iter()
                .any(|name| dir.join(name).file_exists())
                || Manifest::of(dir).declares("@biomejs/biome")
        });
        return Ok(Part::absent(
            expected,
            "Biome: skipped; no project-local executable",
        ));
    };
    let argv = vec![biome, "lint".into(), "--reporter=json".into(), ".".into()];
    let output = invoke(cx, root, argv, timeout).await?;
    let (files, diagnostics) = biome_findings(root, &output);
    let mut diagnostics = without_ignored(cx, root, diagnostics).await;
    diagnostics.extend(saw_files("Biome", files, &diagnostics));
    Ok(Part {
        files,
        diagnostics,
        commands: vec![output.command],
        ran: vec!["Biome".into()],
        ..Part::default()
    })
}

/// What a check does with a script of `package.json`.
#[derive(Debug, PartialEq, Eq)]
enum Script {
    /// It only starts tools that the check runs on its own.
    Covered,
    /// It can change files, and a check never does.
    Writes,
    /// Only these steps: the check runs the others on its own.
    Rest(String),
    Run,
}

fn plan_script(line: &str, covers: impl Fn(&[&str]) -> bool) -> Script {
    let steps: Vec<_> = line
        .split(['&', '|', ';'])
        .map(str::trim)
        .filter(|step| !step.is_empty())
        .collect();
    let (covered, rest): (Vec<&str>, Vec<&str>) = steps.iter().partition(|step| {
        let words = step.split_whitespace().skip_while(|word| *word == "npx");
        covers(&words.collect::<Vec<_>>())
    });
    // Each step must stand alone: no pipe, quote or variable, and the same directory.
    let is_chain = line.split("&&").count() == steps.len()
        && !line.contains(['|', ';', '\'', '"', '`', '$', '(', '<', '>'])
        && !steps.iter().any(|step| step.starts_with("cd "));
    if rest.is_empty() {
        Script::Covered
    } else if ["--fix", "--write", ":fix"]
        .iter()
        .any(|flag| line.contains(flag))
    {
        Script::Writes
    } else if is_chain && !covered.is_empty() {
        Script::Rest(rest.join(" && "))
    } else {
        Script::Run
    }
}

/// A plain `tsc` checks the nearest project and its references, as [`types`] does.
fn plan_types_script(line: &str, has_tsc: bool) -> Script {
    plan_script(line, |step| {
        has_tsc
            && step.split_first().is_some_and(|(tool, args)| {
                *tool == "tsc"
                    && args
                        .iter()
                        .all(|arg| matches!(*arg, "-b" | "--build" | "--noEmit"))
            })
    })
}

fn plan_lint_script(line: &str, has: impl Fn(&str) -> bool) -> Script {
    plan_script(line, |step| {
        step.first()
            .is_some_and(|tool| matches!(*tool, "eslint" | "biome" | "oxlint") && has(tool))
    })
}

/// Run the `lint` script of the project. Many projects keep their own linters there.
async fn lint_script(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    let has = |name: &str| {
        binary(root, name).is_some()
            && match name {
                "oxlint" => oxlint_expected(root),
                "eslint" => eslint_expected(root),
                _ => true,
            }
    };
    script(cx, root, timeout, &["lint"], |line| {
        plan_lint_script(line, has)
    })
    .await
}

/// Run the type check script of the project. It can check more than TypeScript, or
/// each package of a workspace.
async fn types_script(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    let has_tsc = binary(root, "tsc").is_some() && ts_config(root).is_some();
    let names = ["typecheck", "type-check", "check-types"];
    script(cx, root, timeout, &names, |line| {
        plan_types_script(line, has_tsc)
    })
    .await
}

/// Run the first script of `names` that the project has.
async fn script(
    cx: &CallContext,
    root: &Path,
    timeout: Duration,
    names: &[&str],
    plan: impl Fn(&str) -> Script,
) -> Result<Part> {
    let manifest = Manifest::of(root);
    let Some((name, line)) = names
        .iter()
        .find_map(|name| Some((*name, manifest.scripts.get(*name)?)))
    else {
        return Ok(Part::default());
    };
    let manager = if runtime::select(root, "")? == "bun" {
        "bun"
    } else {
        "npm"
    };
    let shown = format!("{manager} run {name}");
    let whole = [manager, "run", "--silent", name]
        .map(str::to_owned)
        .to_vec();
    let mut bins = Vec::new();
    let argv = match plan(line) {
        Script::Covered => {
            return Ok(Part {
                covers: vec![shown],
                ..Part::default()
            });
        }
        Script::Writes => {
            return Ok(Part {
                diagnostics: vec![missing(format!(
                    "{shown}: skipped; it can change files. Run it in the shell."
                ))],
                ..Part::default()
            });
        }
        // Like `npm run`, it finds the programs of the project, but npm does not start.
        Script::Rest(steps) if cfg!(unix) && manager == "npm" => {
            bins = scope(root)
                .map(|dir| dir.join("node_modules/.bin"))
                .collect();
            vec!["sh".into(), "-c".into(), steps]
        }
        Script::Rest(steps) if manager == "npm" => {
            vec![
                "npm".into(),
                "exec".into(),
                "--silent".into(),
                "-c".into(),
                steps,
            ]
        }
        Script::Rest(_) | Script::Run => whole,
    };
    let output = invoke_with(cx, root, argv, timeout, &bins).await?;
    Ok(Part {
        diagnostics: script_findings(root, &shown, &output),
        commands: vec![output.command],
        ran: vec![shown],
        ..Part::default()
    })
}

/// The type errors that a script printed, or the end of its output when it failed otherwise.
fn script_findings(root: &Path, shown: &str, run: &ToolRun) -> Vec<Diagnostic> {
    if run.is_ok() {
        return Vec::new();
    }
    let types = type_errors(root, run);
    if !types.is_empty() {
        return types;
    }
    let printed = runner::strip_ansi(&format!("{}{}", run.out, run.err));
    vec![Diagnostic {
        rule: shown.into(),
        message: format!(
            "failed with exit code {}.\n{}",
            run.exit_code,
            runner::tail(printed.trim(), SCRIPT_TAIL)
        ),
        ..Diagnostic::default()
    }]
}

async fn types(cx: &CallContext, root: &Path, timeout: Duration) -> Result<Part> {
    let Some(config) = ts_config(root) else {
        let expected = scope(root).any(|dir| Manifest::of(dir).declares("typescript"));
        return Ok(Part::absent(
            expected,
            "TypeScript: skipped; no tsconfig.json or jsconfig.json",
        ));
    };
    let Some(tsc) = binary(root, "tsc") else {
        return Ok(Part::absent(
            true,
            "TypeScript: skipped; no project-local tsc",
        ));
    };
    let scratch = Scratch::new(cx, "check").await?;
    let state = cx.state_dir().await.ok();
    let projects = ts_projects(&config);
    let runs = vis_lang::join_all(projects.iter().map(|project| {
        let info = BuildInfo::take(state.as_deref(), scratch.path(), project);
        let argv = vec![
            tsc.clone(),
            "--noEmit".into(),
            "--pretty".into(),
            "false".into(),
            "--project".into(),
            project.to_string_lossy().into_owned(),
            "--incremental".into(),
            "--diagnostics".into(),
            "--tsBuildInfoFile".into(),
            info.used.to_string_lossy().into_owned(),
        ];
        async move {
            let output = invoke(cx, root, argv, timeout).await;
            if output.is_ok() {
                info.keep();
            }
            output
        }
    }))
    .await;
    let mut part = Part {
        ran: vec!["tsc".into()],
        ..Part::default()
    };
    for (project, output) in projects.iter().zip(runs) {
        let output = output?;
        let found = type_findings(root, &output);
        let is_silent = found.is_empty();
        part.diagnostics.extend(found);
        if is_silent && type_files(&output).is_none_or(|files| files == 0) {
            let project = relative(root, project);
            part.diagnostics.push(missing(format!(
                "TypeScript: no files reported for {project}"
            )));
        }
        part.commands.push(output.command);
    }
    Ok(part)
}

/// Run a program of the project under its own Node: npm shims need one, even in a Bun project.
async fn invoke(
    cx: &CallContext,
    root: &Path,
    argv: Vec<String>,
    timeout: Duration,
) -> Result<ToolRun> {
    invoke_with(cx, root, argv, timeout, &[]).await
}

/// [`invoke`] with the folders `bins` first on `PATH`.
async fn invoke_with(
    cx: &CallContext,
    root: &Path,
    argv: Vec<String>,
    timeout: Duration,
    bins: &[PathBuf],
) -> Result<ToolRun> {
    let mut launch = runtime::launch(cx, root, "node").await?;
    launch.put_first(bins);
    let mut run = vis_lang::run(cx, argv).cwd(root).timeout(timeout);
    for (name, value) in launch.env() {
        run = run.env(name, value);
    }
    Ok(run.await?)
}

fn relative(root: &Path, path: &Path) -> String {
    path.strip_prefix(root)
        .unwrap_or(path)
        .to_string_lossy()
        .into_owned()
}

fn failed(root: &Path, tool: &str, run: &ToolRun) -> Diagnostic {
    Diagnostic {
        rule: tool.into(),
        message: format!(
            "{tool} produced no usable report.\n{}",
            run.failure_details(root)
        ),
        ..Diagnostic::default()
    }
}

/// One file of `eslint --format json`.
#[derive(Deserialize)]
struct EslintFile {
    #[serde(rename = "filePath", default, deserialize_with = "or_default")]
    path: String,
    #[serde(default, deserialize_with = "rows")]
    messages: Vec<EslintMessage>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct EslintMessage {
    #[serde(deserialize_with = "or_default")]
    line: u32,
    #[serde(deserialize_with = "or_default")]
    column: u32,
    /// Two is an error.
    #[serde(deserialize_with = "or_default")]
    severity: u8,
    #[serde(deserialize_with = "or_default")]
    message: String,
    /// A parse error has none.
    #[serde(rename = "ruleId", deserialize_with = "or_default")]
    rule: Option<String>,
}

fn eslint_findings(root: &Path, run: &ToolRun) -> (u32, Vec<Diagnostic>) {
    let Ok(report) = serde_json::from_str::<Vec<EslintFile>>(&run.out) else {
        return (0, vec![failed(root, "eslint", run)]);
    };
    let files = u32::try_from(report.len()).unwrap_or(u32::MAX);
    let mut diagnostics: Vec<_> = report
        .into_iter()
        .flat_map(|file| {
            let path = relative(root, Path::new(&file.path));
            file.messages.into_iter().map(move |row| Diagnostic {
                path: path.clone(),
                line: row.line,
                column: row.column,
                level: if row.severity == 2 {
                    Level::Error
                } else {
                    Level::Warning
                },
                message: row.message,
                rule: row.rule.unwrap_or_else(|| "eslint".into()),
            })
        })
        .collect();
    if !run.is_ok() && !diagnostics.iter().any(|row| row.level == Level::Error) {
        diagnostics.push(failed(root, "eslint", run));
    }
    (files, diagnostics)
}

/// What `biome lint --reporter=json` prints.
#[derive(Default, Deserialize)]
#[serde(default)]
struct BiomeReport {
    #[serde(deserialize_with = "or_default")]
    diagnostics: Option<Vec<BiomeFinding>>,
    #[serde(deserialize_with = "or_default")]
    summary: Option<BiomeSummary>,
}

#[derive(Deserialize)]
struct BiomeSummary {
    /// With no `--write`, each file that it read.
    #[serde(default, deserialize_with = "or_default")]
    unchanged: u64,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct BiomeFinding {
    #[serde(deserialize_with = "or_default")]
    location: BiomeLocation,
    #[serde(deserialize_with = "or_default")]
    severity: BiomeSeverity,
    #[serde(deserialize_with = "or_default")]
    description: String,
    /// The name of the rule.
    #[serde(deserialize_with = "or_default")]
    category: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(rename_all = "lowercase")]
enum BiomeSeverity {
    Hint,
    Information,
    Warning,
    #[default]
    #[serde(other)]
    Error,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct BiomeLocation {
    #[serde(deserialize_with = "or_default")]
    path: BiomePath,
    /// The first byte and the end.
    #[serde(deserialize_with = "or_default")]
    span: Option<(usize, usize)>,
    #[serde(deserialize_with = "or_default")]
    source_code: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct BiomePath {
    #[serde(deserialize_with = "or_default")]
    file: String,
}

fn biome_findings(root: &Path, run: &ToolRun) -> (u32, Vec<Diagnostic>) {
    let report: BiomeReport = serde_json::from_str(&run.out).unwrap_or_default();
    let (Some(rows), Some(summary)) = (report.diagnostics, report.summary) else {
        return (0, vec![failed(root, "biome", run)]);
    };
    let mut diagnostics: Vec<_> = rows
        .into_iter()
        .map(|row| {
            let (line, column) = biome_position(&row.location).unwrap_or_default();
            Diagnostic {
                path: relative(root, Path::new(&row.location.path.file)),
                line,
                column,
                level: match row.severity {
                    BiomeSeverity::Hint | BiomeSeverity::Information => Level::Info,
                    BiomeSeverity::Warning => Level::Warning,
                    BiomeSeverity::Error => Level::Error,
                },
                message: row.description,
                rule: row.category.unwrap_or_else(|| "biome".into()),
            }
        })
        .collect();
    if !run.is_ok() && !diagnostics.iter().any(|row| row.level == Level::Error) {
        diagnostics.push(failed(root, "biome", run));
    }
    let files = u32::try_from(summary.unchanged).unwrap_or(u32::MAX);
    (files, diagnostics)
}

fn biome_position(location: &BiomeLocation) -> Option<(u32, u32)> {
    let (offset, _) = location.span?;
    let before = location.source_code.as_ref()?.get(..offset)?;
    let line = before.bytes().filter(|&b| b == b'\n').count() + 1;
    let column = before.rsplit('\n').next()?.chars().count() + 1;
    Some((u32::try_from(line).ok()?, u32::try_from(column).ok()?))
}

fn type_files(run: &ToolRun) -> Option<u32> {
    run.out
        .lines()
        .find_map(|row| row.strip_prefix("Files:")?.trim().parse().ok())
}

fn type_findings(root: &Path, run: &ToolRun) -> Vec<Diagnostic> {
    let mut diagnostics = type_errors(root, run);
    if diagnostics.is_empty() && (!run.is_ok() || type_files(run).is_none()) {
        diagnostics.push(failed(root, "tsc", run));
    }
    diagnostics
}

fn type_errors(root: &Path, run: &ToolRun) -> Vec<Diagnostic> {
    let mut diagnostics: Vec<Diagnostic> = Vec::new();
    for row in run.out.lines().chain(run.err.lines()) {
        let header = row
            .split_once("): error TS")
            .and_then(|(location, problem)| {
                let (path, range) = location.rsplit_once('(')?;
                let (line, column) = range.split_once(',')?;
                Some((
                    relative(root, Path::new(path)),
                    line.parse().ok()?,
                    column.parse().ok()?,
                    problem,
                ))
            })
            .or_else(|| {
                row.strip_prefix("error TS")
                    .map(|problem| (String::new(), 0, 0, problem))
            });
        if let Some((path, line, column, problem)) = header
            && let Some((code, message)) = problem.split_once(": ")
        {
            diagnostics.push(Diagnostic {
                path,
                line,
                column,
                level: Level::Error,
                rule: format!("TS{code}"),
                message: message.into(),
            });
        } else if row.starts_with(' ')
            && let Some(last) = diagnostics.last_mut()
        {
            last.message.push('\n');
            last.message.push_str(row);
        }
    }
    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn type_state_passes_to_a_check_of_another_session() {
        let base = std::env::temp_dir().join(format!("vis-js-types-{}", std::process::id()));
        // Vis removes the scratch directory of a check with its call.
        let session = |name: &str| {
            let scratch = base.join(name).join("extension/check");
            std::fs::create_dir_all(&scratch).unwrap();
            scratch
        };
        let state = base.join("state");
        let project = Path::new("/project/tsconfig.json");
        let first = session("first");
        let cold = BuildInfo::take(Some(&state), &first, project);
        assert!(!cold.used.exists());
        std::fs::write(&cold.used, "state").unwrap();
        cold.keep();
        std::fs::remove_dir_all(base.join("first")).unwrap();
        for name in ["second", "third"] {
            let warm = BuildInfo::take(Some(&state), &session(name), project);
            assert_eq!(std::fs::read_to_string(&warm.used).unwrap(), "state");
        }
        // Another project, or a directory with other relative paths, starts cold.
        let other = Path::new("/other/tsconfig.json");
        let deeper = session("second/deeper");
        for (scratch, project) in [(session("fourth"), other), (deeper, project)] {
            let cold = BuildInfo::take(Some(&state), &scratch, project);
            assert!(!cold.used.exists());
        }
        assert_eq!(std::fs::read_dir(state.join("types")).unwrap().count(), 1);
        std::fs::remove_dir_all(base).unwrap();
    }

    #[test]
    fn a_check_runs_the_linters_that_only_the_lint_script_knows() {
        let plan = |line: &str| plan_lint_script(line, |name| name == "oxlint");
        for line in [
            "",
            "oxlint",
            "npx oxlint src --max-warnings 0",
            "oxlint --fix",
        ] {
            assert_eq!(plan(line), Script::Covered, "{line}");
        }
        for line in [
            "node scripts/lint.mjs",
            "eslint .",
            "oxlint | tee lint.log && eslint .",
            "cd web && oxlint && eslint .",
            "biome lint .",
        ] {
            assert_eq!(plan(line), Script::Run, "{line}");
        }
        assert_eq!(plan("eslint . && oxlint"), Script::Rest("eslint .".into()));
        for line in [
            "eslint . --fix",
            "npm run lint:fix",
            "oxlint && prettier --write .",
        ] {
            assert_eq!(plan(line), Script::Writes, "{line}");
        }
    }

    #[test]
    fn a_linter_gets_the_arguments_of_the_lint_script() {
        let args = |line: &str| script_args(line, "oxlint").map(|args| args.join(" "));
        for (line, expected) in [
            ("oxlint", Some("")),
            (
                "npx oxlint --type-aware --deny-warnings",
                Some("--type-aware --deny-warnings"),
            ),
            ("oxlint src --fix --max-warnings 0 -f github", Some("src")),
            ("eslint . && oxlint -c lint.json", Some("-c lint.json")),
            ("oxlint src && oxlint test", None),
            ("cd web && oxlint src", None),
            ("oxlint 'src/**'", None),
            ("eslint .", None),
        ] {
            assert_eq!(args(line).as_deref(), expected, "{line}");
        }
    }

    #[test]
    fn oxlint_counts_files_and_keeps_source_locations() {
        // The report of oxlint 1.93.0.
        let run = ToolRun {
            exit_code: 1,
            out: r#"{ "diagnostics": [{"message": "`debugger` statement is not allowed","code": "eslint(no-debugger)","severity": "error","url": "https://oxc.rs/no-debugger.html","help": "Remove the debugger statement","filename": "src/a.js","labels": [{"span": {"offset": 34,"length": 9,"line": 2,"column": 24}}]}],
              "number_of_files": 3, "number_of_rules": 96, "threads_count": 14, "start_time": 0.007 }"#.into(),
            ..ToolRun::default()
        };
        let (files, diagnostics) = oxlint_findings(Path::new("/project"), &run);
        assert_eq!((files, diagnostics.len()), (3, 1));
        let row = &diagnostics[0];
        assert_eq!((&*row.path, row.line, row.column), ("src/a.js", 2, 24));
        assert_eq!((row.level, &*row.rule), (Level::Error, "no-debugger"));
        assert_eq!(
            row.message,
            "`debugger` statement is not allowed\n  help: Remove the debugger statement"
        );
    }

    #[test]
    fn an_oxlint_row_names_the_wrong_line_and_not_only_the_declaration() {
        let run = ToolRun {
            exit_code: 1,
            out: r#"{"diagnostics":[{"message":"Unexpected re-assignment of `const` variable a.","code":"eslint(no-const-assign)","severity":"error","help":"Use `let`.","filename":"a.js","labels":[{"label":"a is declared here as `const`.","span":{"line":1,"column":7}},{"label":"a is re-assigned here.","span":{"line":2,"column":1}}]}],"number_of_files":1}"#.into(),
            ..ToolRun::default()
        };
        let row = &oxlint_findings(Path::new("/project"), &run).1[0];
        assert_eq!(
            (row.line, &*row.message),
            (
                1,
                "Unexpected re-assignment of `const` variable a.\n  line 2: a is re-assigned here.\n  help: Use `let`."
            )
        );
        for (code, name) in [
            ("typescript(no-namespace)", "typescript/no-namespace"),
            (
                "eslint-plugin-react-hooks(rules-of-hooks)",
                "react-hooks/rules-of-hooks",
            ),
            ("", ""),
        ] {
            assert_eq!(oxlint_rule(code), name);
        }
    }

    #[test]
    fn a_linter_runs_when_the_lint_script_or_the_project_asks_for_it() {
        let root = std::env::temp_dir().join(format!("vis-oxlint-{}", std::process::id()));
        std::fs::create_dir_all(root.join(".git")).unwrap();
        let expected = |manifest: &str, has_config: bool| {
            std::fs::write(root.join("package.json"), manifest).unwrap();
            let config = root.join(".oxlintrc.json");
            if has_config {
                std::fs::write(&config, "{}").unwrap();
            } else {
                std::fs::remove_file(&config).ok();
            }
            oxlint_expected(&root)
        };
        let script = |line: &str| serde_json::json!({"scripts":{"lint":line}}).to_string();
        assert!(expected(&script("oxlint --type-aware"), false));
        assert!(!expected(&script("node scripts/lint.mjs"), true));
        assert!(expected("{}", true) && !expected("{}", false));
        assert!(expected(r#"{"devDependencies":{"oxlint":"1"}}"#, false));
        // ESLint runs when the script names it, or when the project has no Oxlint.
        let eslint = |manifest: &str, has_oxlint: bool| {
            expected(manifest, has_oxlint);
            eslint_expected(&root)
        };
        let both = r#"{"devDependencies":{"eslint":"1"}}"#;
        assert!(eslint(both, false) && !eslint(both, true));
        assert!(eslint(&script("eslint . && oxlint"), true));
        assert!(!eslint(&script("oxlint"), false));
        std::fs::remove_dir_all(&root).unwrap();
    }

    #[test]
    fn oxlint_without_files_checked_nothing() {
        let run = ToolRun {
            exit_code: 1,
            out: "No files found to lint.\n{ \"diagnostics\": [], \"number_of_files\": 0 }".into(),
            ..ToolRun::default()
        };
        let (files, found) = oxlint_findings(Path::new("/project"), &run);
        assert!(found.is_empty() && saw_files("Oxlint", files, &found).is_some());
    }

    #[test]
    fn a_check_names_only_what_the_project_expects_and_did_not_get() {
        assert!(Part::absent(false, "Biome: skipped").absent.is_empty());
        assert_eq!(Part::absent(true, "Biome: skipped").absent.len(), 1);
        assert!(saw_files("Oxlint", 0, &[]).is_some());
        assert!(saw_files("Oxlint", 2, &[]).is_none());
        assert!(saw_files("Oxlint", 0, &[missing("it did not start")]).is_none());
    }

    #[test]
    fn a_project_without_any_checker_gets_one_sentence() {
        let said = |part: Part, has_lint| {
            let result = part.into_result(has_lint);
            assert!(!result.is_clean, "nothing was checked");
            result
                .diagnostics
                .into_iter()
                .map(|row| row.message)
                .collect::<Vec<_>>()
        };
        // A tsconfig.json alone names TypeScript, and nobody installed it.
        let types = || Part::absent(true, "TypeScript: skipped; no project-local tsc");
        assert_eq!(
            said(types(), true),
            [
                "Nothing was checked: the project has no installed TypeScript, ESLint, Oxlint or Biome, and no typecheck or lint script."
            ]
        );
        assert_eq!(
            said(types(), false),
            [
                "Nothing was checked: the project has no installed TypeScript and no typecheck script."
            ]
        );
        // A linter that ran does not hide the check that did not.
        let linted = Part {
            files: 2,
            ran: vec!["ESLint".into()],
            ..types()
        };
        assert_eq!(
            said(linted, true),
            ["TypeScript: skipped; no project-local tsc"]
        );
        // A script that the check does not start is a reason of its own.
        let script = Part {
            diagnostics: vec![missing("npm run lint: skipped; it can change files.")],
            ..Part::default()
        };
        assert_eq!(
            said(script, true),
            ["npm run lint: skipped; it can change files."]
        );
    }

    #[test]
    fn a_check_runs_the_type_check_script_that_does_more_than_tsc() {
        let plan = |line: &str| plan_types_script(line, true);
        for line in ["tsc", "tsc --noEmit", "npx tsc -b --noEmit"] {
            assert_eq!(plan(line), Script::Covered, "{line}");
            assert_eq!(plan_types_script(line, false), Script::Run, "{line}");
        }
        for line in [
            "tsc --noEmit -p tsconfig.test.json",
            "bun run --filter '*' typecheck",
            "vue-tsc --noEmit",
        ] {
            assert_eq!(plan(line), Script::Run, "{line}");
        }
        assert_eq!(
            plan("node a.mjs --check && node b.mjs --check && tsc -b --noEmit"),
            Script::Rest("node a.mjs --check && node b.mjs --check".into())
        );
    }

    #[test]
    fn a_failed_script_gives_its_type_errors_or_its_output() {
        let findings = |out: &str| {
            let run = ToolRun {
                out: out.into(),
                exit_code: 2,
                ..ToolRun::default()
            };
            script_findings(Path::new("/app"), "npm run typecheck", &run)
        };
        let types = findings("src/a.ts(3,5): error TS2322: Wrong type.\n  Detail.\n");
        assert_eq!(
            (types.len(), &*types[0].path, types[0].line),
            (1, "src/a.ts", 3)
        );
        let other = findings("The vocabulary is stale.\n");
        assert_eq!(other[0].rule, "npm run typecheck");
        assert!(other[0].message.starts_with("failed with exit code 2"));
        assert!(other[0].message.contains("The vocabulary is stale."));
    }

    #[test]
    fn eslint_counts_files_and_keeps_source_locations() {
        let run = ToolRun { exit_code: 1, out: r#"[{"filePath":"/project/a.js","messages":[{"ruleId":"no-undef","severity":2,"line":2,"column":3,"message":"missing"}]},{"filePath":"/project/b.js","messages":[]}]"#.into(), ..ToolRun::default() };
        let (files, diagnostics) = eslint_findings(Path::new("/project"), &run);
        assert_eq!(files, 2);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].path, "a.js");
        assert_eq!(diagnostics[0].column, 3);
        assert_eq!(diagnostics[0].rule, "no-undef");
    }

    #[test]
    fn biome_counts_files_and_keeps_source_locations() {
        let run = ToolRun {
            exit_code: 1,
            out: r#"{"summary":{"changed":0,"unchanged":2},"diagnostics":[{"category":"lint/suspicious/noDebugger","severity":"error","description":"Unexpected debugger statement","location":{"path":{"file":"/project/a.js"},"span":[3,11],"sourceCode":"é\ndebugger;"}}]}"#.into(),
            ..ToolRun::default()
        };
        let (files, diagnostics) = biome_findings(Path::new("/project"), &run);
        assert_eq!(files, 2);
        assert_eq!(diagnostics.len(), 1);
        let diagnostic = &diagnostics[0];
        assert_eq!(diagnostic.path, "a.js");
        assert_eq!((diagnostic.line, diagnostic.column), (2, 1));
        assert_eq!(diagnostic.rule, "lint/suspicious/noDebugger");
    }

    #[test]
    fn tsc_keeps_mixed_diagnostics_and_message_details() {
        let run = ToolRun { exit_code: 2, out: "src/foo (old).ts(4,2): error TS2322: bad type\n  detail\nerror TS2688: missing type library\n".into(), ..ToolRun::default() };
        let diagnostics = type_findings(Path::new("/project"), &run);
        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].path, "src/foo (old).ts");
        assert_eq!(diagnostics[0].line, 4);
        assert_eq!(diagnostics[0].message, "bad type\n  detail");
        assert_eq!(diagnostics[1].rule, "TS2688");
    }

    #[test]
    fn tsc_diagnostics_distinguish_zero_files_from_a_successful_check() {
        let run = ToolRun {
            out: "Files:         0\nTotal time: 0.01s\n".into(),
            ..ToolRun::default()
        };
        assert_eq!(type_files(&run), Some(0));
        assert!(type_findings(Path::new("."), &run).is_empty());
        let unrecognized = ToolRun::default();
        assert_eq!(type_files(&unrecognized), None);
        assert_eq!(
            type_findings(Path::new("."), &unrecognized)[0].level,
            Level::Error
        );
    }

    #[test]
    fn a_solution_config_checks_its_references() {
        let dir = std::env::temp_dir().join(format!("vis-js-refs-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("lib")).unwrap();
        std::fs::write(
            dir.join("tsconfig.json"),
            "{\n  // solution\n  \"files\": [],\n  \"references\": [{ \"path\": \"./tsconfig.app.json\" }, { \"path\": \"lib\" },],\n}",
        )
        .unwrap();
        std::fs::write(
            dir.join("tsconfig.app.json"),
            "{ /* app */ \"include\": [\"src\"] }",
        )
        .unwrap();
        std::fs::write(dir.join("lib/tsconfig.json"), "{}").unwrap();
        let projects = ts_projects(&dir.join("tsconfig.json"));
        std::fs::remove_dir_all(&dir).unwrap();
        assert_eq!(
            projects,
            [dir.join("tsconfig.app.json"), dir.join("lib/tsconfig.json")]
        );
        let single = std::env::temp_dir().join(format!("vis-js-one-{}.json", std::process::id()));
        std::fs::write(&single, r#"{"include":["src"],"references":[]}"#).unwrap();
        assert_eq!(ts_projects(&single), std::slice::from_ref(&single));
        std::fs::remove_file(&single).unwrap();
    }

    #[test]
    fn jsonc_keeps_strings_and_drops_comments_and_trailing_commas() {
        let plain = jsonc("{\"a\": \"// not a comment\", /* x */ \"b\": [1, 2,], // y\n}");
        let value: Value = serde_json::from_str(&plain).unwrap();
        assert_eq!(value["a"], "// not a comment");
        assert_eq!(value["b"], serde_json::json!([1, 2]));
    }

    #[test]
    fn failed_tools_cannot_look_clean() {
        let run = ToolRun {
            exit_code: 2,
            err: "no configuration".into(),
            ..ToolRun::default()
        };
        for findings in [oxlint_findings, eslint_findings, biome_findings] {
            assert_eq!(findings(Path::new("."), &run).1[0].level, Level::Error);
        }
        assert_eq!(type_findings(Path::new("."), &run)[0].level, Level::Error);
    }
}
