//! Running the project's tests with pytest.
//!
//! pytest runs under the same interpreter the rest of the tools use, so tests
//! import the project's own packages. Counts and failures come from the JUnit
//! report pytest writes. With coverage, the run goes through the project's
//! coverage.py with branch measurement.

use std::{
    path::{Path, PathBuf},
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use vis_lang::fs::PathExt as _;

use vis_extension::{CallContext, Error};
use vis_lang::TestResult;

use crate::{coverage, errors, interpreter, junit, shell};

/// How much of the run's own output a result keeps.
pub const OUTPUT_TAIL: usize = 4000;
/// What to say when the interpreter has no pytest.
pub const INSTALL_HINT: &str = "add pytest to the project, for example `uv add --dev pytest`.";
/// What to say when the project has no coverage.py.
pub const COVERAGE_HINT: &str = "add coverage to the project, for example `uv add --dev coverage`.";
/// How long a run may take.
pub const RUN_TIMEOUT: Duration = Duration::from_secs(900);

/// What one call asks the run for.
#[derive(Debug)]
pub struct Options<'a> {
    /// Test files or directories; empty means pytest's own discovery.
    pub paths: &'a [String],
    /// Project directory the run starts in.
    pub root: &'a Path,
    /// Value for pytest's `-k` selection.
    pub keyword: &'a str,
    /// Stop after this many failures; 0 runs every test.
    pub max_failures: u32,
}

/// The argv of one pytest run. `report` stays outside the project.
#[must_use]
pub fn argv(
    python: &[String],
    paths: &[String],
    keyword: &str,
    max_failures: u32,
    report: &Path,
    measured: bool,
) -> Vec<String> {
    let mut argv = python.to_vec();
    if measured {
        argv.extend(["-m", "coverage", "run", "--branch"].map(str::to_owned));
    }
    argv.extend(["-m", "pytest"].map(str::to_owned));
    argv.extend(paths.iter().cloned());
    argv.extend(["-q", "-p", "no:cacheprovider", "-o", "junit_family=xunit1"].map(str::to_owned));
    argv.push(format!("--junit-xml={}", report.display()));
    if !keyword.is_empty() {
        argv.extend(["-k".to_owned(), keyword.to_owned()]);
    }
    if max_failures > 0 {
        argv.push(format!("--maxfail={max_failures}"));
    }
    argv
}

/// The argv that writes the JSON report from the collected coverage data.
#[must_use]
pub fn coverage_argv(python: &[String], target: &Path) -> Vec<String> {
    let mut argv = python.to_vec();
    argv.extend(["-m", "coverage", "json", "-q", "-o"].map(str::to_owned));
    argv.push(target.to_string_lossy().into_owned());
    argv
}

/// A private directory for the report and the coverage data, outside the project.
fn workspace(base: PathBuf) -> Result<PathBuf, Error> {
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |elapsed| elapsed.as_nanos());
    let directory = base.join(format!("vis-lang-python-{}-{stamp}", std::process::id()));
    vis_lang::fs::create_dir(&directory)?;
    Ok(directory)
}

/// One pytest run, as the start of a test run.
async fn attempt(
    cx: &CallContext,
    python: &[String],
    options: &Options<'_>,
    workspace: &Path,
    measured: bool,
) -> Result<Option<TestResult>, Error> {
    let report = workspace.join("report.xml");
    let mut call = vis_lang::run(
        cx,
        argv(
            python,
            options.paths,
            options.keyword,
            options.max_failures,
            &report,
            measured,
        ),
    )
    .cwd(options.root)
    .env(
        "PYTHONPYCACHEPREFIX",
        workspace.join("bytecode").to_string_lossy(),
    )
    .env("PYTHONDONTWRITEBYTECODE", "1")
    .timeout(RUN_TIMEOUT);
    if measured {
        call = call.env(
            "COVERAGE_FILE",
            workspace.join(".coverage").to_string_lossy(),
        );
    }
    let done = call.await?;
    let output = errors::tail(&format!("{}{}", done.out, done.err), OUTPUT_TAIL);
    if report.file_exists() {
        let mut result = result_of(&report, &output, done.duration_ms).map_err(|error| {
            errors::failed(format!("{error}\n{}", done.failure_details(options.root)))
        })?;
        if !done.is_ok() {
            result.is_passed = false;
            result
                .output
                .push_str(&format!("\npytest exited with status {}.", done.exit_code));
        }
        return Ok(Some(result));
    }
    if measured && output.contains("No module named coverage") {
        return Ok(None);
    }
    if output.contains("No module named pytest") {
        return Err(errors::missing(format!(
            "pytest is not installed. {INSTALL_HINT}"
        )));
    }
    Err(errors::failed(format!(
        "pytest wrote no report.\n{}",
        done.failure_details(options.root)
    )))
}

/// `output` with the reason that the run measured no coverage.
fn noted(output: &str, why: &str) -> String {
    let note = format!("No coverage: {why}");
    if output.is_empty() {
        note
    } else {
        format!("{output}\n\n{note}")
    }
}

/// The report as a test result.
fn result_of(report: &Path, output: &str, duration_ms: u64) -> Result<TestResult, Error> {
    let text = shell::read_text(report)?;
    let mut result = junit::result_of(&text, output, duration_ms)
        .map_err(|_| errors::failed("pytest did not write a JUnit report"))?;
    result.output = output.trim().to_owned();
    Ok(result)
}

/// Run pytest in the project and read its JUnit report.
///
/// # Errors
/// The interpreter has no pytest, wrote no report, or the host refused a step.
pub async fn run(
    cx: &CallContext,
    options: &Options<'_>,
    measured: bool,
) -> Result<TestResult, Error> {
    let python = interpreter::command(cx, options.root).await?;
    crate::provision::ensure(cx, options.root, &python, "pytest", "pytest").await?;
    if measured {
        // A failed coverage install still runs the tests and says why.
        let _ = crate::provision::ensure(cx, options.root, &python, "coverage", "coverage").await;
    }
    let workspace = workspace(cx.temp_dir().await?)?;
    let result = run_in(cx, &python, options, &workspace, measured).await;
    let _ = vis_lang::fs::remove_dir_all(&workspace);
    result
}

async fn run_in(
    cx: &CallContext,
    python: &[String],
    options: &Options<'_>,
    workspace: &Path,
    measured: bool,
) -> Result<TestResult, Error> {
    let Some(mut result) = attempt(cx, python, options, workspace, measured).await? else {
        let mut plain = attempt(cx, python, options, workspace, false)
            .await?
            .ok_or_else(|| errors::failed("pytest wrote no report"))?;
        let why = format!("coverage.py is not installed. {COVERAGE_HINT}");
        plain.output = noted(&plain.output, &why);
        return Ok(plain);
    };
    if !measured {
        return Ok(result);
    }
    let target = workspace.join(coverage::REPORT);
    let written = vis_lang::run(cx, coverage_argv(python, &target))
        .cwd(options.root)
        .timeout(RUN_TIMEOUT)
        .env(
            "COVERAGE_FILE",
            workspace.join(".coverage").to_string_lossy(),
        )
        .await?;
    if !(written.is_ok() && target.file_exists()) {
        let said = errors::tail(format!("{}{}", written.out, written.err).trim(), 1000);
        let why = if said.is_empty() {
            "no report".to_owned()
        } else {
            said
        };
        result.output = noted(&result.output, &why);
        return Ok(result);
    }
    let text = shell::read_text(&target)?;
    let data: serde_json::Value = serde_json::from_str(&text)
        .map_err(|_| errors::failed("coverage.py wrote a report that is not JSON"))?;
    let report = coverage::save(cx, text).await?;
    result.coverage = Some(coverage::of(&data, options.root, &report));
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_argv_of_a_plain_run_stays_as_the_python_tool_writes_it() {
        let python = ["uv", "run", "python"].map(str::to_owned);
        let paths = vec!["tests".to_owned()];
        let report = Path::new("/tmp/report.xml");
        assert_eq!(
            argv(&python, &paths, "", 0, report, false),
            [
                "uv",
                "run",
                "python",
                "-m",
                "pytest",
                "tests",
                "-q",
                "-p",
                "no:cacheprovider",
                "-o",
                "junit_family=xunit1",
                "--junit-xml=/tmp/report.xml"
            ]
        );
    }

    #[test]
    fn coverage_keyword_and_maxfail_come_after_the_report_option() {
        let python = ["python3.12"].map(str::to_owned);
        let report = Path::new("/tmp/r.xml");
        let argv = argv(&python, &[], "slow", 2, report, true);
        assert_eq!(
            &argv[..9],
            [
                "python3.12",
                "-m",
                "coverage",
                "run",
                "--branch",
                "-m",
                "pytest",
                "-q",
                "-p"
            ]
        );
        assert_eq!(argv.last().unwrap(), "--maxfail=2");
        assert!(argv.contains(&"-k".to_owned()) && argv.contains(&"slow".to_owned()));
        assert_eq!(
            coverage_argv(&python, Path::new("/p/coverage.json")),
            [
                "python3.12",
                "-m",
                "coverage",
                "json",
                "-q",
                "-o",
                "/p/coverage.json"
            ]
        );
    }

    #[test]
    fn a_missing_coverage_report_appends_why_the_run_measured_nothing() {
        assert_eq!(noted("", "no module"), "No coverage: no module");
        assert_eq!(
            noted("1 passed", "no module"),
            "1 passed\n\nNo coverage: no module"
        );
    }
}
