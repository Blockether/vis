//! Run Cargo in the project without starting the REPL.
use crate::{
    checks::{diagnostics, directory},
    errors::failed,
    tools::row,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{collections::BTreeMap, path::Path};
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool, schemars};
use vis_lang::{BuildArtifact, BuildResult, LintResult, TestFailure, TestResult, ToolRun, run};

#[derive(Debug, Default, Deserialize, ExtensionArgs, schemars::JsonSchema)]
struct CargoArgs {
    /// Crate or workspace directory, relative to the session root.
    #[serde(default)]
    cwd: String,
    /// Select a package by Cargo package spec.
    #[serde(default)]
    package: String,
    /// Select all workspace members.
    #[serde(default)]
    workspace: bool,
    /// Features to enable. Use package/feature for a workspace member.
    #[serde(default)]
    features: Vec<String>,
    /// Enable all available features.
    #[serde(default)]
    all_features: bool,
    /// Do not enable default features.
    #[serde(default)]
    no_default_features: bool,
    /// Use the optimized release profile.
    #[serde(default)]
    release: bool,
    /// Target triple, or empty for Cargo's configured default.
    #[serde(default)]
    target: String,
    /// Select all Cargo targets (libraries, bins, examples, tests and benches).
    #[serde(default)]
    all_targets: bool,
}

impl CargoArgs {
    fn argv(&self, subcommand: &str) -> Vec<String> {
        let mut argv = [
            "cargo",
            subcommand,
            "--color=never",
            "--message-format=json",
        ]
        .map(str::to_owned)
        .to_vec();
        for (flag, value) in [("package", &self.package), ("target", &self.target)] {
            if !value.is_empty() {
                argv.push(format!("--{flag}={value}"));
            }
        }
        if !self.features.is_empty() {
            argv.push(format!("--features={}", self.features.join(",")));
        }
        for (enabled, flag) in [
            (self.workspace, "--workspace"),
            (self.all_features, "--all-features"),
            (self.no_default_features, "--no-default-features"),
            (self.release, "--release"),
            (self.all_targets, "--all-targets"),
        ] {
            if enabled {
                argv.push(flag.into());
            }
        }
        argv
    }

    async fn run(&self, cx: &CallContext, argv: Vec<String>) -> Result<ToolRun, Error> {
        let cwd = directory(cx, &self.cwd).await?;
        vis_lang::acquire_build(cx, false).await?;
        Ok(run(cx, argv).cwd(cwd).await?)
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct TestArgs {
    #[serde(flatten)]
    cargo: CargoArgs,
    /// Test target roots relative to cwd (e.g. src/lib.rs or tests/start.rs) from one package.
    #[serde(default)]
    paths: vis_lang::OneOrMany,
    /// Run tests whose name contains this text.
    #[serde(default)]
    keyword: String,
    /// Match the full test name instead of a substring.
    #[serde(default)]
    exact: bool,
    /// Continue with the remaining test binaries after a failure.
    #[serde(default)]
    no_fail_fast: bool,
    /// Test the changed packages and their dependents, or the workspace if uncertain.
    #[serde(default)]
    affected: bool,
}

impl TestArgs {
    fn targets(&self, meta: &Value, cwd: &Path) -> Result<Vec<String>, Error> {
        let members = meta["workspace_members"]
            .as_array()
            .ok_or_else(|| failed("Missing workspace members"))?;
        let packages = meta["packages"]
            .as_array()
            .ok_or_else(|| failed("Missing packages"))?;
        let mut selected = self.cargo.package.as_str();
        let mut flags = Vec::new();
        for path in &self.paths.0 {
            let source = Path::new(path);
            if source.is_absolute()
                || source
                    .components()
                    .any(|c| matches!(c, std::path::Component::ParentDir))
            {
                return Err(failed("Use test paths relative to cwd"));
            }
            let source = cwd.join(source);
            let mut found = packages
                .iter()
                .filter(|pkg| pkg["source"].is_null() && members.contains(&pkg["id"]))
                .flat_map(|pkg| {
                    crate::workspace::test_targets(pkg).map(move |(root, flag)| (pkg, root, flag))
                })
                .filter(|(_, root, _)| *root == source);
            let Some((pkg, _, flag)) = found.next() else {
                return Err(failed(format!(
                    "{path} is not a test target root. See test_paths in rs.workspace()."
                )));
            };
            let name = pkg["name"]
                .as_str()
                .ok_or_else(|| failed("Missing package name"))?;
            if found.next().is_some() || (!selected.is_empty() && selected != name) {
                return Err(failed(
                    "Use unambiguous test target roots from one package matching package",
                ));
            }
            if selected.is_empty() {
                flags.push(format!("--package={name}"));
                selected = name;
            }
            if !flags.contains(&flag) {
                flags.push(flag);
            }
        }
        Ok(flags)
    }

    fn argv(&self) -> Result<Vec<String>, Error> {
        if self.keyword.starts_with('-') || (self.exact && self.keyword.is_empty()) {
            return Err(failed(
                "Pass a test name as keyword; exact requires a keyword",
            ));
        }
        if self.affected
            && (self.cargo.workspace || !self.cargo.package.is_empty() || !self.paths.0.is_empty())
        {
            return Err(failed(
                "affected cannot be combined with workspace, package or paths",
            ));
        }
        if !self.paths.0.is_empty() && (self.cargo.workspace || self.cargo.all_targets) {
            return Err(failed(
                "paths cannot be combined with workspace or all_targets",
            ));
        }
        let mut argv = self.cargo.argv("test");
        if self.no_fail_fast {
            argv.push("--no-fail-fast".into());
        }
        if !self.keyword.is_empty() {
            argv.extend(["--".into(), self.keyword.clone()]);
            if self.exact {
                argv.push("--exact".into());
            }
        }
        Ok(argv)
    }
}

pub struct CheckTool;
impl Tool for CheckTool {
    fn id(&self) -> &'static str {
        "check"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<CargoArgs, LintResult>(
            self.id(),
            "Check Rust types and lint the selected project with Clippy.",
            json!({"label":"Check Rust project","presenter":"lint"}),
            "verification",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: CargoArgs = vis_extension::decode_args(given)?;
            let mut argv = args.argv("clippy");
            argv.push("--no-deps".into());
            let done = args.run(cx, argv).await?;
            let parsed = CargoOutput::parse(&done.out);
            let mut result = diagnostics(&parsed.messages)?;
            if !done.is_ok() && result.errors == 0 {
                return Err(failed(format!(
                    "cargo clippy exited with {}: {}",
                    done.exit_code,
                    output_tail(&done.err, &parsed.text)
                )));
            }
            result.command = done.command;
            crate::encoded(result)
        })
    }
}

pub struct TestTool;
impl Tool for TestTool {
    fn id(&self) -> &'static str {
        "run_tests"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<TestArgs, TestResult>(
            self.id(),
            "Run Rust tests with Cargo. Use paths for specific test target roots or affected for changed packages and dependents. keyword filters test names in either scope. Check freshness separately from is_passed.",
            json!({"label":"Test Rust project","presenter":"tests"}),
            "verification",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: TestArgs = vis_extension::decode_args(given)?;
            run_tests(cx, args).await
        })
    }
}

fn scope_args(argv: &mut Vec<String>, flags: impl IntoIterator<Item = String>) {
    let pos = argv.iter().position(|a| a == "--").unwrap_or(argv.len());
    argv.splice(pos..pos, flags);
}

async fn run_tests(cx: &CallContext, args: TestArgs) -> Result<Value, Error> {
    let mut argv = args.argv()?;
    let cwd = directory(cx, &args.cargo.cwd).await?;
    vis_lang::acquire_build(cx, false).await?;
    let (revision, complete, reason) = if args.affected {
        let plan = crate::affected::plan(cx, &cwd).await?;
        if !plan.workspace && plan.packages.is_empty() {
            return crate::encoded(TestResult {
                language: "rust".into(),
                output: format!("{} Revision: {}", plan.reason, plan.revision),
                ..Default::default()
            });
        }
        if plan.workspace {
            scope_args(&mut argv, ["--workspace".into()]);
        } else {
            scope_args(
                &mut argv,
                plan.packages.iter().map(|name| format!("--package={name}")),
            );
        }
        (plan.revision, plan.complete, plan.reason)
    } else if !args.paths.0.is_empty() {
        let snapshot = vis_lang::affected(cx).await.unwrap_or_default();
        let root = directory(cx, "").await?.canonicalize()?;
        let cwd = cwd.canonicalize()?;
        let meta = crate::affected::metadata(cx, &cwd)
            .await?
            .filter(|m| crate::affected::covered(m, &root))
            .ok_or_else(|| {
                failed("Test paths need locked offline metadata covering the session workspace")
            })?;
        scope_args(&mut argv, args.targets(&meta, &cwd)?);
        (snapshot.revision, snapshot.complete, "")
    } else {
        let snapshot = vis_lang::affected(cx).await.unwrap_or_default();
        let problem = if snapshot.complete {
            crate::affected::scope_problem(cx, &cwd).await?
        } else {
            Some("The checkout snapshot was incomplete before testing.")
        };
        (
            snapshot.revision,
            problem.is_none(),
            problem.unwrap_or_default(),
        )
    };
    let done = run(cx, argv).cwd(cwd).await?;
    vis_lang::release_build(cx).await?;
    let mut result = test_result(&done);
    result.freshness = vis_lang::freshness(cx, complete.then_some(revision.as_str())).await;
    let mut shown = crate::encoded(result)?;
    if !reason.is_empty() {
        let summary = shown["text"].as_str().unwrap_or_default();
        shown["text"] = json!(format!("{summary}\n{reason}"));
    }
    Ok(shown)
}

pub struct BuildTool;
impl Tool for BuildTool {
    fn id(&self) -> &'static str {
        "build"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<CargoArgs, BuildResult>(
            self.id(),
            "Build Rust targets with Cargo and report diagnostics and artifacts.",
            json!({"label":"Build Rust project","presenter":"generic"}),
            "verification",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: CargoArgs = vis_extension::decode_args(given)?;
            let done = args.run(cx, args.argv("build")).await?;
            crate::encoded(build_result(&args, &done)?)
        })
    }
}

#[derive(Default)]
struct CargoOutput {
    messages: String,
    text: String,
    artifacts: BTreeMap<String, &'static str>,
}

impl CargoOutput {
    fn parse(stdout: &str) -> Self {
        let mut output = Self::default();
        for line in stdout.lines() {
            let event: Value = match serde_json::from_str(line) {
                Ok(event) => event,
                Err(_) => {
                    output.text.push_str(line);
                    output.text.push('\n');
                    continue;
                }
            };
            match event["reason"].as_str() {
                Some("compiler-message") => {
                    output.messages.push_str(line);
                    output.messages.push('\n');
                    if let Some(message) = event["message"]["rendered"]
                        .as_str()
                        .or_else(|| event["message"]["message"].as_str())
                    {
                        output.text.push_str(message);
                        if !message.ends_with('\n') {
                            output.text.push('\n');
                        }
                    }
                }
                Some("compiler-artifact") => output.collect_artifacts(&event),
                Some("build-script-executed" | "build-finished") => (),
                _ => {
                    output.text.push_str(line);
                    output.text.push('\n');
                }
            }
        }
        output
    }

    fn collect_artifacts(&mut self, event: &Value) {
        // Dependency outputs live in deps/; build scripts are not build products.
        if event["target"]["kind"].as_array().is_some_and(|kinds| {
            kinds
                .iter()
                .any(|kind| kind.as_str() == Some("custom-build"))
        }) {
            return;
        }
        let executable = event["executable"].as_str();
        for file in event["filenames"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .chain(executable)
        {
            let path = Path::new(file);
            let kind = if Some(file) == executable {
                "binary"
            } else if path
                .parent()
                .and_then(Path::file_name)
                .is_some_and(|dir| dir == "deps")
            {
                continue;
            } else {
                match path.extension().and_then(|ext| ext.to_str()) {
                    Some("rlib" | "a" | "lib") => "archive",
                    Some("so" | "dylib" | "dll" | "wasm") => "library",
                    _ => continue,
                }
            };
            self.artifacts.insert(file.into(), kind);
        }
    }
}

fn build_result(args: &CargoArgs, done: &ToolRun) -> Result<BuildResult, Error> {
    let parsed = CargoOutput::parse(&done.out);
    let checked = diagnostics(&parsed.messages)?;
    let artifacts = parsed
        .artifacts
        .into_iter()
        .map(|(path, kind)| BuildArtifact {
            size_bytes: 0,
            path,
            kind: kind.into(),
        })
        .collect();
    Ok(BuildResult {
        language: "rust".into(),
        target: args.target.clone(),
        artifacts,
        diagnostics: checked.diagnostics,
        errors: checked.errors,
        warnings: checked.warnings,
        duration_ms: done.duration_ms,
        output: output_tail(&done.err, &parsed.text),
        is_built: done.is_ok(),
    })
}

fn test_result(done: &ToolRun) -> TestResult {
    let parsed = CargoOutput::parse(&done.out);
    let mut result = TestResult {
        language: "rust".into(),
        duration_ms: done.duration_ms,
        output: output_tail(&done.err, &parsed.text),
        is_passed: done.is_ok(),
        ..Default::default()
    };
    let mut failure: Option<TestFailure> = None;
    for line in parsed.text.lines() {
        let header = line
            .strip_prefix("---- ")
            .and_then(|line| line.strip_suffix(" stdout ----"));
        let summary = suite_counts(line);
        if (header.is_some() || line == "failures:" || summary.is_some())
            && let Some(mut item) = failure.take()
        {
            item.message = item.message.trim().to_owned();
            result.failures.push(item);
        }
        if let Some(name) = header {
            failure = Some(TestFailure {
                test: name.into(),
                ..Default::default()
            });
        } else if let Some((passed, failed, ignored)) = summary {
            result.passed = result.passed.saturating_add(passed);
            result.failed = result.failed.saturating_add(failed);
            result.skipped = result.skipped.saturating_add(ignored);
        } else if let Some(item) = &mut failure {
            item.message.push_str(line);
            item.message.push('\n');
            if item.path.is_empty()
                && let Some((path, line)) = panic_site(line)
            {
                item.path = path.into();
                item.line = line;
            }
        }
    }
    result.total = result.passed.saturating_add(result.failed);
    result.is_passed &= result.total > 0 && result.failed == 0 && result.failures.is_empty();
    result
}

fn suite_counts(line: &str) -> Option<(u32, u32, u32)> {
    let (_, summary) = line.strip_prefix("test result: ")?.split_once(". ")?;
    let mut counts = summary.split("; ");
    let mut count = |suffix| counts.next()?.strip_suffix(suffix)?.parse().ok();
    Some((count(" passed")?, count(" failed")?, count(" ignored")?))
}

fn panic_site(line: &str) -> Option<(&str, u32)> {
    let (_, site) = line.split_once(" panicked at ")?;
    let (path_line, column) = site.strip_suffix(':')?.rsplit_once(':')?;
    column.parse::<u32>().ok()?;
    let (path, line) = path_line.rsplit_once(':')?;
    Some((path, line.parse().ok()?))
}

fn output_tail(stderr: &str, stdout: &str) -> String {
    const LIMIT: usize = 8 * 1024;
    let full = format!("{}\n{}", stderr.trim(), stdout.trim());
    let start = full.ceil_char_boundary(full.len().saturating_sub(LIMIT));
    full[start..].trim().into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn arguments_are_flat_and_scope_the_run() {
        let args: TestArgs = vis_extension::decode_args(json!({
            "cwd": "member", "package": "member", "workspace": true,
            "features": ["member/serde", "cli"], "no_default_features": true,
            "keyword": "tests::works", "exact": true, "no_fail_fast": true,
        }))
        .unwrap();
        assert_eq!(args.cargo.cwd, "member");
        assert_eq!(
            args.argv().unwrap(),
            [
                "cargo",
                "test",
                "--color=never",
                "--message-format=json",
                "--package=member",
                "--features=member/serde,cli",
                "--workspace",
                "--no-default-features",
                "--no-fail-fast",
                "--",
                "tests::works",
                "--exact",
            ]
        );
        let declaration = TestTool.declaration().unwrap();
        let parameters = declaration["parameters"].as_array().unwrap();
        for name in [
            "cwd",
            "package",
            "workspace",
            "features",
            "paths",
            "keyword",
            "affected",
        ] {
            assert!(
                parameters.iter().any(|param| param["name"] == name),
                "missing {name}"
            );
        }
        assert!(
            TestArgs {
                keyword: "--list".into(),
                ..Default::default()
            }
            .argv()
            .is_err()
        );
    }

    #[test]
    fn target_roots_and_affected_flags_precede_the_name_filter() {
        let mut meta = json!({"workspace_members":["a","b"],"packages":[
            {"id":"a","name":"a","targets":[
                {"test":true,"src_path":"/w/src/lib.rs","kind":["lib"],"name":"a"},
                {"test":true,"src_path":"/w/src/main.rs","kind":["bin"],"name":"app"},
                {"test":true,"src_path":"/w/tests/start.rs","kind":["test"],"name":"start"}]},
            {"id":"b","name":"b","targets":[{"test":true,"src_path":"/w/b/src/lib.rs","kind":["lib"],"name":"b"}]}
        ]});
        let args: TestArgs = vis_extension::decode_args(
            json!({"paths":["src/lib.rs","tests/start.rs","src/main.rs"],"keyword":"works"}),
        )
        .unwrap();
        let mut argv = args.argv().unwrap();
        scope_args(&mut argv, args.targets(&meta, Path::new("/w")).unwrap());
        assert_eq!(
            &argv[4..],
            [
                "--package=a",
                "--lib",
                "--test=start",
                "--bin=app",
                "--",
                "works"
            ]
        );
        for paths in [
            json!("src/mod.rs"),
            json!("../src/lib.rs"),
            json!(["src/lib.rs", "b/src/lib.rs"]),
        ] {
            let args: TestArgs = vis_extension::decode_args(json!({"paths":paths})).unwrap();
            assert!(args.targets(&meta, Path::new("/w")).is_err());
        }
        meta["packages"][1]["targets"][0]["src_path"] = json!("/w/src/lib.rs");
        assert!(args.targets(&meta, Path::new("/w")).is_err());
        let args: TestArgs =
            vis_extension::decode_args(json!({"affected":true,"keyword":"works"})).unwrap();
        let mut argv = args.argv().unwrap();
        scope_args(&mut argv, ["--package=a".into()]);
        assert_eq!(&argv[4..], ["--package=a", "--", "works"]);
        assert!(
            !test_result(&ToolRun {
                exit_code: 0,
                ..Default::default()
            })
            .is_passed
        );
    }

    #[test]
    fn affected_test_scope_cannot_be_overridden() {
        for extra in [
            json!({"package":"a"}),
            json!({"workspace":true}),
            json!({"paths":"src/lib.rs"}),
        ] {
            let mut args = json!({"affected": true});
            args.as_object_mut()
                .unwrap()
                .extend(extra.as_object().unwrap().clone());
            let args: TestArgs = vis_extension::decode_args(args).unwrap();
            assert!(args.argv().is_err());
        }
    }

    #[test]
    fn aggregates_test_suites_without_counting_filtered_tests() {
        let done = ToolRun { exit_code: 101, duration_ms: 99, out: concat!(
            "{\"reason\":\"build-finished\",\"success\":true}\n",
            "test result: ok. 2 passed; 0 failed; 1 ignored; 0 measured; 8 filtered out; finished in 0.00s\n",
            "failures:\n\n---- tests::bad stdout ----\n",
            "thread 'tests::bad' panicked at C:\\repo\\src\\lib.rs:5:9:\nwrong value\n",
            "\nfailures:\n    tests::bad\n\n",
            "test result: FAILED. 1 passed; 1 failed; 0 ignored; 0 measured; 0 filtered out; finished in 0.00s\n",
        ).into(), ..Default::default() };
        let result = test_result(&done);
        assert_eq!(
            (result.total, result.passed, result.failed, result.skipped),
            (4, 3, 1, 1)
        );
        assert_eq!(result.duration_ms, 99);
        assert!(!result.is_passed);
        assert!(!result.output.contains("build-finished"));
        let failure = &result.failures[0];
        assert_eq!(failure.test, "tests::bad");
        assert_eq!((&*failure.path, failure.line), (r"C:\repo\src\lib.rs", 5));
        assert!(failure.message.contains("wrong value"));
    }

    #[test]
    fn compilation_failure_is_not_a_passing_test_run() {
        let event = json!({"reason":"compiler-message","message":{"level":"error","message":"type mismatch","rendered":"error: type mismatch\n"}});
        let done = ToolRun {
            exit_code: 101,
            out: event.to_string(),
            ..Default::default()
        };
        let result = test_result(&done);
        assert!(!result.is_passed);
        assert_eq!(result.total, 0);
        assert!(result.output.contains("error: type mismatch"));
        assert!(!result.output.contains("compiler-message"));
    }

    #[test]
    fn builds_report_artifacts_and_compiler_diagnostics() {
        let done = ToolRun { out: [
            json!({"reason":"compiler-artifact","filenames":["target/debug/deps/libdep.rlib"],"executable":null}),
            json!({"reason":"compiler-artifact","filenames":["target/debug/app","target/debug/app.d"],"executable":"target/debug/app"}),
            json!({"reason":"compiler-message","message":{"level":"warning","message":"unused","spans":[{"is_primary":true,"file_name":"src/main.rs","line_start":4,"column_start":2}]}}),
        ].map(|event| event.to_string()).join("\n"), ..Default::default() };
        let args = CargoArgs {
            target: "wasm32-wasip1".into(),
            release: true,
            ..Default::default()
        };
        assert!(args.argv("build").contains(&"--release".into()));
        let result = build_result(&args, &done).unwrap();
        assert!(result.is_built);
        assert_eq!(result.target, "wasm32-wasip1");
        assert_eq!(result.warnings, 1);
        assert_eq!(result.diagnostics[0].line, 4);
        assert_eq!(result.artifacts.len(), 1);
        assert_eq!(result.artifacts[0].path, "target/debug/app");
        assert_eq!(result.artifacts[0].kind, "binary");
    }
}
