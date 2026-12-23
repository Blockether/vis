//! Read-only checks with the project's installed ESLint, Biome and TypeScript.
use std::{
    hash::{DefaultHasher, Hash as _, Hasher as _},
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use serde_json::Value;
use vis_extension::{CallContext, Result};
use vis_lang::{Diagnostic, Level, LintResult, ToolRun};

use crate::{runner::Scratch, runtime};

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
        let parsed = vis_lang::fs::read_to_string(&config)
            .ok()
            .and_then(|text| serde_json::from_str::<Value>(&jsonc(&text)).ok())
            .unwrap_or_default();
        let references = parsed["references"].as_array().cloned().unwrap_or_default();
        let solution = parsed["files"].as_array().is_some_and(Vec::is_empty)
            && parsed.get("include").is_none();
        if !(solution && !references.is_empty()) {
            projects.push(config.clone());
        }
        let dir = config.parent().unwrap_or(Path::new("."));
        for reference in references.iter().rev() {
            let Some(path) = reference["path"].as_str() else {
                continue;
            };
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

fn lint_expected(root: &Path) -> bool {
    scope(root).any(|dir| {
        let manifest = runtime::json(dir.join("package.json"));
        declares(&manifest, "eslint")
            || manifest.get("eslintConfig").is_some()
            || MARKERS
                .iter()
                .filter(|name| name.contains("eslint"))
                .any(|name| dir.join(name).file_exists())
    })
}

fn declares(manifest: &Value, tool: &str) -> bool {
    ["dependencies", "devDependencies", "peerDependencies"]
        .iter()
        .filter_map(|kind| manifest.get(kind)?.get(tool))
        .any(Value::is_string)
}

fn coverage(level: Level, message: impl Into<String>) -> Diagnostic {
    Diagnostic {
        level,
        rule: "check/coverage".into(),
        message: message.into(),
        ..Diagnostic::default()
    }
}

/// The incremental state of one TypeScript project, kept between checks.
///
/// A check moves the file into its own scratch directory and back, so checks that
/// run together never share it. Paths in the file are relative to its directory:
/// both directories must have the same parent.
struct BuildInfo {
    kept: PathBuf,
    used: PathBuf,
}

impl BuildInfo {
    fn take(scratch: &Path, project: &Path) -> Self {
        let mut hash = DefaultHasher::new();
        project.hash(&mut hash);
        let name = format!("{:016x}.tsbuildinfo", hash.finish());
        let info = Self {
            kept: scratch.with_file_name("types").join(&name),
            used: scratch.join(name),
        };
        // Without earlier state the check is slower, not wrong.
        vis_lang::fs::rename(&info.kept, &info.used).ok();
        info
    }

    fn keep(&self) {
        if let Some(dir) = self.kept.parent()
            && vis_lang::fs::create_dir_all(dir).is_ok()
        {
            vis_lang::fs::rename(&self.used, &self.kept).ok();
        }
    }
}

pub async fn run(cx: &CallContext, root: &Path, args: &Value) -> Result<LintResult> {
    let timeout = crate::timeout(args, 120.0)?;
    crate::repl::warm(cx, root).await;
    let eslint = binary(root, "eslint");
    let biome = binary(root, "biome");
    let config = ts_config(root);
    let tsc = config.as_ref().and_then(|_| binary(root, "tsc"));
    let mut diagnostics = Vec::new();
    let mut commands = Vec::new();
    let mut files = 0;
    let mut ran = false;
    let launch = if eslint.is_some() || biome.is_some() || tsc.is_some() {
        // Use the project Node for npm shims, even in a Bun project.
        Some(runtime::launch(cx, root, "node").await?)
    } else {
        None
    };
    // A transitive eslint binary without a project config checks no files.
    let eslint_wanted = lint_expected(root);
    if let (Some(eslint), Some(launch)) = (eslint.clone().filter(|_| eslint_wanted), &launch) {
        let argv = vec![eslint, "--format".into(), "json".into(), ".".into()];
        let output = invoke(cx, root, launch, argv, timeout).await?;
        (files, diagnostics) = lint_findings(root, &output);
        diagnostics.push(coverage(
            if files == 0 {
                Level::Warning
            } else {
                Level::Info
            },
            format!("ESLint: reported {files} files in the project directory"),
        ));
        commands.push(output.command);
        ran = true;
    } else {
        let (level, message) = match (eslint_wanted, eslint.is_some()) {
            (true, _) => (
                Level::Warning,
                "ESLint: skipped; no project-local executable",
            ),
            (false, true) => (
                Level::Info,
                "ESLint: skipped; the project has no ESLint config",
            ),
            (false, false) => (Level::Info, "ESLint: skipped; no project-local executable"),
        };
        diagnostics.push(coverage(level, message));
    }
    if let (Some(biome), Some(launch)) = (biome, &launch) {
        let argv = vec![biome, "lint".into(), "--reporter=json".into(), ".".into()];
        let output = invoke(cx, root, launch, argv, timeout).await?;
        let (count, findings) = biome_findings(root, &output);
        files = files.max(count);
        diagnostics.extend(findings);
        diagnostics.push(coverage(
            if count == 0 {
                Level::Warning
            } else {
                Level::Info
            },
            format!("Biome: reported {count} files in the project directory"),
        ));
        commands.push(output.command);
        ran = true;
    } else {
        let expected = scope(root).any(|dir| {
            BIOME_CONFIGS
                .iter()
                .any(|name| dir.join(name).file_exists())
                || declares(&runtime::json(dir.join("package.json")), "@biomejs/biome")
        });
        diagnostics.push(coverage(
            if expected {
                Level::Warning
            } else {
                Level::Info
            },
            "Biome: skipped; no project-local executable",
        ));
    }
    match (config, tsc, launch) {
        (Some(config), Some(tsc), Some(launch)) => {
            let scratch = Scratch::new(cx, "check").await?;
            let projects = ts_projects(&config);
            let runs = vis_lang::join_all(projects.iter().map(|project| {
                let (scratch, launch, tsc) = (scratch.path(), &launch, tsc.clone());
                async move {
                    let info = BuildInfo::take(scratch, project);
                    let argv = vec![
                        tsc,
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
                    let output = invoke(cx, root, launch, argv, timeout).await;
                    info.keep();
                    output
                }
            }))
            .await;
            for (project, output) in projects.iter().zip(runs) {
                let output = output?;
                diagnostics.extend(type_findings(root, &output));
                let files = type_files(&output);
                let project = relative(root, project);
                diagnostics.push(match files {
                    Some(n) if n > 0 => coverage(
                        Level::Info,
                        format!("TypeScript: checked {project} ({n} files including libraries)"),
                    ),
                    _ => coverage(
                        Level::Warning,
                        format!("TypeScript: no files reported for {project}"),
                    ),
                });
                commands.push(output.command);
            }
            ran = true;
        }
        (Some(_), _, _) => diagnostics.push(coverage(
            Level::Warning,
            "TypeScript: skipped; no project-local tsc",
        )),
        (None, _, _) => {
            let expected = scope(root)
                .any(|dir| declares(&runtime::json(dir.join("package.json")), "typescript"));
            diagnostics.push(coverage(
                if expected {
                    Level::Warning
                } else {
                    Level::Info
                },
                "TypeScript: skipped; no tsconfig.json or jsconfig.json",
            ));
        }
    }
    if !ran {
        diagnostics.push(coverage(Level::Warning, "No project checks ran"));
    }
    diagnostics.sort_by(|a, b| (&a.path, a.line, a.column).cmp(&(&b.path, b.line, b.column)));
    let clean = ran
        && diagnostics
            .iter()
            .all(|row| row.rule == "check/coverage" && row.level == Level::Info);
    let mut result = LintResult::of("javascript", files, diagnostics);
    result.is_clean = clean;
    result.chosen_by = "project".into();
    if commands.len() == 1 {
        result.command = commands.pop().unwrap_or_default();
    }
    Ok(result)
}

async fn invoke(
    cx: &CallContext,
    root: &Path,
    launch: &runtime::Launch,
    argv: Vec<String>,
    timeout: Duration,
) -> Result<ToolRun> {
    let mut run = vis_lang::run(cx, argv).cwd(root).timeout(timeout);
    if let Some((name, value)) = launch.env() {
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

fn lint_findings(root: &Path, run: &ToolRun) -> (u32, Vec<Diagnostic>) {
    let Ok(report) = serde_json::from_str::<Vec<Value>>(&run.out) else {
        return (0, vec![failed(root, "eslint", run)]);
    };
    let number = |value: &Value| {
        value
            .as_u64()
            .and_then(|n| u32::try_from(n).ok())
            .unwrap_or_default()
    };
    let mut diagnostics: Vec<_> = report
        .iter()
        .flat_map(|file| {
            file["messages"]
                .as_array()
                .into_iter()
                .flatten()
                .map(move |row| Diagnostic {
                    path: relative(
                        root,
                        Path::new(file["filePath"].as_str().unwrap_or_default()),
                    ),
                    line: number(&row["line"]),
                    column: number(&row["column"]),
                    level: if row["severity"] == 2 {
                        Level::Error
                    } else {
                        Level::Warning
                    },
                    message: row["message"].as_str().unwrap_or_default().into(),
                    rule: row["ruleId"].as_str().unwrap_or("eslint").into(),
                })
        })
        .collect();
    if !run.is_ok() && !diagnostics.iter().any(|row| row.level == Level::Error) {
        diagnostics.push(failed(root, "eslint", run));
    }
    (u32::try_from(report.len()).unwrap_or(u32::MAX), diagnostics)
}

fn biome_findings(root: &Path, run: &ToolRun) -> (u32, Vec<Diagnostic>) {
    let report = serde_json::from_str::<Value>(&run.out).unwrap_or_default();
    let (Some(rows), Some(summary)) = (
        report["diagnostics"].as_array(),
        report["summary"].as_object(),
    ) else {
        return (0, vec![failed(root, "biome", run)]);
    };
    let files = summary
        .get("unchanged")
        .and_then(Value::as_u64)
        .unwrap_or_default();
    let mut diagnostics: Vec<_> = rows
        .iter()
        .map(|row| {
            let location = &row["location"];
            let path = location["path"]["file"].as_str().unwrap_or_default();
            let (line, column) = biome_position(location).unwrap_or_default();
            Diagnostic {
                path: relative(root, Path::new(path)),
                line,
                column,
                level: match row["severity"].as_str() {
                    Some("information" | "hint") => Level::Info,
                    Some("warning") => Level::Warning,
                    _ => Level::Error,
                },
                message: row["description"].as_str().unwrap_or_default().into(),
                rule: row["category"].as_str().unwrap_or("biome").into(),
            }
        })
        .collect();
    if !run.is_ok() && !diagnostics.iter().any(|row| row.level == Level::Error) {
        diagnostics.push(failed(root, "biome", run));
    }
    (u32::try_from(files).unwrap_or(u32::MAX), diagnostics)
}

fn biome_position(location: &Value) -> Option<(u32, u32)> {
    let offset = usize::try_from(location["span"][0].as_u64()?).ok()?;
    let before = location["sourceCode"].as_str()?.get(..offset)?;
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
    if diagnostics.is_empty() && (!run.is_ok() || type_files(run).is_none()) {
        diagnostics.push(failed(root, "tsc", run));
    }
    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn type_state_moves_to_one_check_and_back() {
        let base = std::env::temp_dir().join(format!("vis-js-types-{}", std::process::id()));
        let (first, second) = (base.join("check-1"), base.join("check-2"));
        for dir in [&first, &second] {
            std::fs::create_dir_all(dir).unwrap();
        }
        let project = Path::new("/project/tsconfig.json");
        let cold = BuildInfo::take(&first, project);
        assert!(!cold.used.exists());
        std::fs::write(&cold.used, "state").unwrap();
        cold.keep();
        let warm = BuildInfo::take(&second, project);
        assert_eq!(std::fs::read_to_string(&warm.used).unwrap(), "state");
        // A check that runs now, or another project, starts cold.
        assert!(!BuildInfo::take(&first, project).used.exists());
        warm.keep();
        let other = BuildInfo::take(&first, Path::new("/other/tsconfig.json"));
        assert!(!other.used.exists());
        std::fs::remove_dir_all(base).unwrap();
    }

    #[test]
    fn eslint_counts_files_and_keeps_source_locations() {
        let run = ToolRun { exit_code: 1, out: r#"[{"filePath":"/project/a.js","messages":[{"ruleId":"no-undef","severity":2,"line":2,"column":3,"message":"missing"}]},{"filePath":"/project/b.js","messages":[]}]"#.into(), ..ToolRun::default() };
        let (files, diagnostics) = lint_findings(Path::new("/project"), &run);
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
        assert_eq!(lint_findings(Path::new("."), &run).1[0].level, Level::Error);
        assert_eq!(
            biome_findings(Path::new("."), &run).1[0].level,
            Level::Error
        );
        assert_eq!(type_findings(Path::new("."), &run)[0].level, Level::Error);
    }
}
