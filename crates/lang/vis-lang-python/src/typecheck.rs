//! Run the type checker of the project next to Ruff.

use std::path::{Path, PathBuf};
use vis_lang::{Var, fs::PathExt as _};

use serde::{Deserialize, Deserializer};
use vis_extension::{CallContext, Error};
use vis_lang::{Diagnostic, Level, LintResult, Present as _, Presented, present};

use crate::{errors, mypy_cache::MypyCache, ruff, shell};
use vis_lang::json::or_default;

const SOURCE: &str = "source is a text without a project. Pass paths to check types.";
const NO_CHECKER: &str =
    "the project has no pyright, mypy or ty. Add one to its development dependencies.";
const NO_NODE: &str = "pyright is installed, but it needs Node.js on PATH.";

/// Four threads check 258 files in 3.3 s instead of 5.1 s, with the same findings.
/// For a few files their start costs more than they save.
const THREADS: [&str; 2] = ["--threads", "4"];
const THREADS_FROM: usize = 40;

/// The exit code of Pyright for a command line it does not know.
const PYRIGHT_BAD_OPTION: i32 = 4;

/// Settings of the package that starts Pyright: the Node of the person, its own release, no notes.
const LAUNCHER: [&str; 3] = [
    "PYRIGHT_PYTHON_GLOBAL_NODE",
    "PYRIGHT_PYTHON_USE_BUNDLED_PYRIGHT",
    "PYRIGHT_PYTHON_IGNORE_WARNINGS",
];
/// Settings that would pick another release.
const OTHER_RELEASE: [&str; 2] = [
    "PYRIGHT_PYTHON_FORCE_VERSION",
    "PYRIGHT_PYTHON_PYLANCE_VERSION",
];

/// What `pyright --outputjson` prints.
#[derive(Deserialize)]
struct PyrightReport {
    #[serde(rename = "generalDiagnostics")]
    findings: Vec<PyrightFinding>,
}

#[derive(Deserialize)]
struct PyrightFinding {
    #[serde(default, deserialize_with = "or_default")]
    file: String,
    #[serde(default, deserialize_with = "or_default")]
    range: PyrightRange,
    #[serde(deserialize_with = "level")]
    severity: Level,
    message: String,
    #[serde(default, deserialize_with = "or_default")]
    rule: String,
}

#[derive(Default, Deserialize)]
struct PyrightRange {
    #[serde(default, deserialize_with = "or_default")]
    start: PyrightPosition,
}

/// Both numbers count from zero.
#[derive(Default, Deserialize)]
struct PyrightPosition {
    #[serde(default, deserialize_with = "or_default")]
    line: Option<u32>,
    #[serde(default, deserialize_with = "or_default")]
    character: Option<u32>,
}

/// One line of `mypy --output=json`. The column counts from zero.
#[derive(Deserialize)]
struct MypyFinding {
    #[serde(default, deserialize_with = "or_default")]
    file: String,
    #[serde(default, deserialize_with = "or_default")]
    line: u32,
    #[serde(default, deserialize_with = "or_default")]
    column: Option<u32>,
    #[serde(deserialize_with = "level")]
    severity: Level,
    message: String,
    #[serde(default, deserialize_with = "or_default")]
    code: String,
}

fn level<'de, D: Deserializer<'de>>(from: D) -> Result<Level, D::Error> {
    Ok(level_of(&String::deserialize(from)?))
}

fn level_of(severity: &str) -> Level {
    match severity {
        "error" => Level::Error,
        "warning" => Level::Warning,
        _ => Level::Info,
    }
}

/// A number that counts from one. An absent number is zero.
fn from_one(at: Option<u32>) -> u32 {
    at.map_or(0, |at| at.saturating_add(1))
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Checker {
    Pyright,
    Mypy,
    Ty,
}

impl Checker {
    const ALL: [Self; 3] = [Self::Pyright, Self::Mypy, Self::Ty];

    fn name(self) -> &'static str {
        match self {
            Self::Pyright => "pyright",
            Self::Mypy => "mypy",
            Self::Ty => "ty",
        }
    }

    fn configured(self, root: &Path, pyproject: &str, setup_cfg: &str) -> bool {
        let has_table = |text: &str, name: &str| {
            text.lines().any(|line| {
                line.trim_start()
                    .strip_prefix(&format!("[{name}"))
                    .is_some_and(|rest| rest.starts_with([']', '.']))
            })
        };
        let file = |name| root.join(name).file_exists();
        match self {
            Self::Pyright => file("pyrightconfig.json") || has_table(pyproject, "tool.pyright"),
            Self::Mypy => {
                file("mypy.ini")
                    || file(".mypy.ini")
                    || has_table(pyproject, "tool.mypy")
                    || has_table(setup_cfg, "mypy")
            }
            Self::Ty => file("ty.toml") || has_table(pyproject, "tool.ty"),
        }
    }

    fn project_program(self, root: &Path, python: Option<&Path>) -> Option<String> {
        let name = self.name();
        let mut paths = Vec::new();
        if let Some(scripts) = python.and_then(Path::parent) {
            paths.push(scripts.join(name));
            paths.push(scripts.join(format!("{name}.exe")));
        }
        if self == Self::Pyright {
            paths.push(root.join("node_modules/.bin/pyright"));
            paths.push(root.join("node_modules/.bin/pyright.cmd"));
        }
        paths
            .into_iter()
            .find(|p| p.file_exists())
            .map(|p| p.to_string_lossy().into_owned())
    }

    fn argv(
        self,
        executable: String,
        files: &[PathBuf],
        python: Option<&Path>,
        cache: Option<&Path>,
    ) -> Vec<String> {
        // mypy reads the packages of its own Python.
        let is_foreign = Path::new(&executable).parent() != python.and_then(Path::parent);
        let mut argv = vec![executable];
        let flags: &[&str] = match (self, cache) {
            (Self::Pyright, _) => &["--outputjson"],
            (Self::Mypy, None) => &["--output=json", "--no-incremental"],
            // One database file: its entries keep their times in a copy.
            (Self::Mypy, Some(_)) => &["--output=json", "--sqlite-cache", "--cache-dir"],
            (Self::Ty, _) => &["check", "--output-format", "concise", "--color", "never"],
        };
        argv.extend(flags.iter().map(|flag| (*flag).to_owned()));
        if let (Self::Mypy, Some(cache)) = (self, cache) {
            argv.push(cache.to_string_lossy().into_owned());
        }
        if self == Self::Pyright && files.len() >= THREADS_FROM {
            argv.extend(THREADS.map(str::to_owned));
        }
        if let Some(python) = python
            && (self != Self::Mypy || is_foreign)
        {
            let flag = match self {
                Self::Pyright => "--pythonpath",
                Self::Mypy => "--python-executable",
                Self::Ty => "--python",
            };
            argv.push(flag.into());
            argv.push(python.to_string_lossy().into_owned());
        }
        argv.extend(files.iter().map(|file| file.to_string_lossy().into_owned()));
        argv
    }

    fn parse(self, report: &str, root: &Path) -> Option<Vec<Diagnostic>> {
        match self {
            Self::Pyright => {
                let report: PyrightReport = serde_json::from_str(report).ok()?;
                let findings = report.findings.into_iter().map(|row| Diagnostic {
                    path: ruff::display_path(&row.file, root),
                    line: from_one(row.range.start.line),
                    column: from_one(row.range.start.character),
                    level: row.severity,
                    message: row.message,
                    rule: row.rule,
                });
                Some(findings.collect())
            }
            Self::Mypy => report
                .lines()
                .filter(|line| !line.trim().is_empty())
                .map(|line| {
                    let row: MypyFinding = serde_json::from_str(line).ok()?;
                    Some(Diagnostic {
                        path: ruff::display_path(&row.file, root),
                        line: row.line,
                        column: from_one(row.column),
                        level: row.severity,
                        message: row.message,
                        rule: row.code,
                    })
                })
                .collect(),
            Self::Ty => report
                .lines()
                .filter_map(|line| {
                    let (at, finding) = line.split_once(": ")?;
                    let (head, message) = finding.split_once("] ")?;
                    let (severity, rule) = head.split_once('[')?;
                    let mut fields = at.rsplitn(3, ':');
                    let column = fields.next()?.parse().ok()?;
                    let line = fields.next()?.parse().ok()?;
                    let path = fields.next()?;
                    Some(Diagnostic {
                        path: ruff::display_path(path, root),
                        line,
                        column,
                        level: level_of(severity),
                        message: message.to_owned(),
                        rule: rule.to_owned(),
                    })
                })
                .collect::<Vec<_>>()
                .into(),
        }
    }
}

/// The checker to run, or why there is none.
async fn select(
    cx: &CallContext,
    root: &Path,
    python: Option<&Path>,
) -> Result<Result<(Checker, String), &'static str>, Error> {
    let mut why = NO_CHECKER;
    let pyproject = vis_lang::fs::read_to_string(root.join("pyproject.toml")).unwrap_or_default();
    let setup_cfg = vis_lang::fs::read_to_string(root.join("setup.cfg")).unwrap_or_default();
    let mut order = Checker::ALL;
    order.sort_by_key(|checker| !checker.configured(root, &pyproject, &setup_cfg));
    for checker in order {
        let program = match checker.project_program(root, python) {
            Some(path) => Some(path),
            None if checker.configured(root, &pyproject, &setup_cfg) => {
                crate::provision::find(cx, root, checker.name()).await?
            }
            None => None,
        };
        let Some(program) = program else { continue };
        // The Python Pyright wrapper can install Node on demand.
        if checker == Checker::Pyright && shell::which(cx, "node").await?.is_none() {
            why = NO_NODE;
            continue;
        }
        return Ok(Ok((checker, program)));
    }
    Ok(Err(why))
}

/// What the type checker of the project found, or why none ran.
pub(crate) type Outcome = Result<Types, &'static str>;

pub(crate) struct Types {
    checker: Checker,
    command: Vec<String>,
    found: Vec<Diagnostic>,
}

/// Check the types of `files` with a checker from the environment of `python`.
pub(crate) async fn run(
    cx: &CallContext,
    root: &Path,
    python: Option<&Path>,
    files: &[PathBuf],
) -> Result<Outcome, Error> {
    let (checker, program) = match select(cx, root, python).await? {
        Ok(selected) => selected,
        Err(why) => return Ok(Err(why)),
    };
    let cache = if checker == Checker::Mypy {
        take_cache(cx, root).await
    } else {
        None
    };
    let argv = checker.argv(
        program.clone(),
        files,
        python,
        cache.as_ref().map(MypyCache::path),
    );
    let mut run = start(cx, root, argv.clone()).await?;
    if run.exit_code == PYRIGHT_BAD_OPTION && argv.iter().any(|arg| arg == THREADS[0]) {
        // Older releases have no threads.
        let argv = argv.into_iter().filter(|arg| !THREADS.contains(&&**arg));
        run = start(cx, root, argv.collect()).await?;
    }
    let mut found = checker.parse(&run.out, root);
    if let Some(cache) = &cache {
        if is_result(&run, found.as_deref()) {
            cache.keep(root, files);
        } else if crashed(&run) {
            // A broken cache, or an interpreter without SQLite, must not fail the check.
            cache.forget();
            run = start(cx, root, checker.argv(program, files, python, None)).await?;
            found = checker.parse(&run.out, root);
        }
    }
    let Some(found) = found.filter(|found| is_result(&run, Some(found))) else {
        return Err(errors::failed(format!(
            "{} type check failed: {}",
            checker.name(),
            run.failure_details(root)
        )));
    };
    Ok(Ok(Types {
        checker,
        command: run.command,
        found,
    }))
}

/// Whether the checker ran to its end. Exit code 1 without a finding is a crash.
fn is_result(run: &vis_lang::ToolRun, found: Option<&[Diagnostic]>) -> bool {
    found.is_some_and(|found| run.exit_code == 0 || (run.exit_code == 1 && !found.is_empty()))
}

/// Whether mypy itself broke. It explains a wrong option or a syntax error without a traceback.
fn crashed(run: &vis_lang::ToolRun) -> bool {
    ["INTERNAL ERROR", "Traceback (most recent call last)"]
        .iter()
        .any(|sign| run.err.contains(sign))
}

/// Without a cache folder the check is slower, not wrong.
async fn take_cache(cx: &CallContext, root: &Path) -> Option<MypyCache> {
    let (state, scratch) = (cx.state_dir().await.ok()?, cx.temp_dir().await.ok()?);
    MypyCache::take(&state, &scratch, root).ok()
}

async fn start(
    cx: &CallContext,
    root: &Path,
    argv: Vec<String>,
) -> Result<vis_lang::ToolRun, Error> {
    let mut run = vis_lang::run(cx, argv)
        .cwd(root)
        .env(Var::RayonNumThreads, "2")
        .env(Var::NoColor, "1")
        .env(Var::NpmOffline, "true");
    for name in LAUNCHER {
        run = run.env(name, "1");
    }
    for name in OTHER_RELEASE {
        run = run.env_remove(name);
    }
    Ok(run.await?)
}

/// The findings of Ruff for a text in memory.
pub(crate) fn of_source(lint: LintResult) -> Presented<LintResult> {
    combine(lint, Err(SOURCE))
}

/// One result for the findings of Ruff and the type checker.
pub(crate) fn combine(lint: LintResult, types: Outcome) -> Presented<LintResult> {
    let why = match types {
        Ok(types) => return present(joined(lint, types)),
        Err(why) => why,
    };
    // Say it first: "0 errors" alone reads as a full pass.
    let ruff = LintResult {
        chosen_by: "ruff".into(),
        ..lint
    };
    let text = format!("Types NOT checked: {why}\n{}", ruff.text());
    let mut shown = present(LintResult {
        chosen_by: format!("ruff only; types NOT checked: {why}"),
        ..ruff
    });
    shown.text = text;
    shown
}

fn joined(mut lint: LintResult, types: Types) -> LintResult {
    // Ruff and the type checker both report an undefined name.
    lint.diagnostics.retain(|row| {
        row.rule != "F821"
            || !types.found.iter().any(|other| {
                (&other.path, other.line) == (&row.path, row.line)
                    && [
                        "reportUndefinedVariable",
                        "name-defined",
                        "unresolved-reference",
                    ]
                    .contains(&other.rule.as_str())
            })
    });
    lint.diagnostics.extend(types.found);
    lint.diagnostics
        .sort_by(|a, b| (&a.path, a.line, a.column).cmp(&(&b.path, b.line, b.column)));
    let mut result = LintResult::of("python", lint.files, lint.diagnostics);
    result.command = types.command;
    result.chosen_by = format!("ruff + {}", types.checker.name());
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pyright_gets_threads_only_for_many_files() {
        let files = vec![PathBuf::from("a.py"); THREADS_FROM];
        let threads = |checker: Checker, files: &[PathBuf]| {
            let argv = checker.argv("checker".into(), files, None, None);
            argv.windows(2).any(|pair| pair == THREADS)
        };
        assert!(threads(Checker::Pyright, &files));
        assert!(!threads(Checker::Pyright, &files[1..]));
        assert!(!threads(Checker::Mypy, &files) && !threads(Checker::Ty, &files));
    }

    #[test]
    fn mypy_reads_the_cache_of_earlier_checks() {
        let argv = |cache| {
            let files = [PathBuf::from("a.py")];
            Checker::Mypy.argv("mypy".into(), &files, None, cache)
        };
        let cached = argv(Some(Path::new("/scratch/mypy-1")));
        assert!(!cached.iter().any(|arg| arg == "--no-incremental"));
        assert!(cached.ends_with(&["--cache-dir", "/scratch/mypy-1", "a.py"].map(str::to_owned)));
        assert!(argv(None).iter().any(|arg| arg == "--no-incremental"));
    }

    #[test]
    fn diagnostics_from_each_checker_keep_path_position_rule_and_level() {
        let root = Path::new("/repo dir");
        for (checker, text) in [
            (
                Checker::Pyright,
                r#"{"generalDiagnostics":[{"file":"/repo dir/src/a.py","range":{"start":{"line":1,"character":2}},"severity":"error","message":"wrong type","rule":"assignment"}]}"#,
            ),
            (
                Checker::Mypy,
                r#"{"file":"src/a.py","line":2,"column":2,"severity":"error","message":"wrong type","code":"assignment"}"#,
            ),
            (
                Checker::Ty,
                "/repo dir/src/a.py:2:3: error[assignment] wrong type\nFound 1 diagnostic",
            ),
        ] {
            let rows = checker.parse(text, root).unwrap();
            assert_eq!(rows.len(), 1);
            let row = &rows[0];
            assert_eq!(
                (&*row.path, row.line, row.column, row.level, &*row.rule),
                ("src/a.py", 2, 3, Level::Error, "assignment")
            );
        }
        assert_eq!(
            Checker::Ty
                .parse(
                    r"C:\repo\a.py:2:3: warning[test] message: detail",
                    Path::new("")
                )
                .unwrap()[0]
                .path,
            r"C:\repo\a.py"
        );
    }

    #[test]
    fn an_undefined_name_shows_once() {
        let row = |line: u32, rule: &str| Diagnostic {
            path: "a.py".into(),
            line,
            rule: rule.into(),
            ..Diagnostic::default()
        };
        let lint = LintResult::of(
            "any",
            1,
            vec![row(3, "F821"), row(9, "F821"), row(3, "F401")],
        );
        let types = Types {
            checker: Checker::Pyright,
            command: Vec::new(),
            found: vec![row(3, "reportUndefinedVariable")],
        };
        let rules: Vec<_> = joined(lint, types)
            .diagnostics
            .into_iter()
            .map(|row| (row.line, row.rule))
            .collect();
        let expected = [(3, "F401"), (3, "reportUndefinedVariable"), (9, "F821")];
        assert_eq!(rules, expected.map(|(line, rule)| (line, rule.to_owned())));
    }
}
