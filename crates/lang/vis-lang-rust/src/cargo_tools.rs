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
    /// One Cargo package spec, or a list to build together.
    #[serde(default)]
    package: vis_lang::OneOrMany,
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
    /// Compilation platform (e.g. wasm32-wasip1). Omit for Cargo's configured default.
    #[serde(default)]
    platform: String,
    /// Select all Cargo targets (libraries, bins, examples, tests and benches). check does so
    /// unless this is False or platform is set.
    #[serde(default)]
    all_targets: Option<bool>,
    /// Seconds before Cargo is stopped. A first build and a wait for another build count too.
    #[serde(default = "default_timeout")]
    timeout: f64,
}

/// A first build of a large workspace takes minutes. A stopped one starts again.
fn default_timeout() -> f64 {
    900.0
}

impl CargoArgs {
    fn packages(&self) -> impl Iterator<Item = &str> {
        self.package
            .0
            .iter()
            .map(String::as_str)
            .filter(|name| !name.is_empty())
    }

    /// A check without the tests is half a check. Tests often do not build for another platform.
    fn checks_all_targets(&self) -> bool {
        self.all_targets.unwrap_or(self.platform.is_empty())
    }

    fn argv(&self, subcommand: &str) -> Vec<String> {
        let mut argv = [
            "cargo",
            subcommand,
            "--color=never",
            "--message-format=json",
        ]
        .map(str::to_owned)
        .to_vec();
        argv.extend(self.packages().map(|name| format!("--package={name}")));
        if !self.platform.is_empty() {
            argv.push(format!("--target={}", self.platform));
        }
        if !self.features.is_empty() {
            argv.push(format!("--features={}", self.features.join(",")));
        }
        for (enabled, flag) in [
            (self.workspace, "--workspace"),
            (self.all_features, "--all-features"),
            (self.no_default_features, "--no-default-features"),
            (self.release, "--release"),
            (
                if subcommand == "clippy" {
                    self.checks_all_targets()
                } else {
                    self.all_targets == Some(true)
                },
                "--all-targets",
            ),
        ] {
            if enabled {
                argv.push(flag.into());
            }
        }
        argv
    }

    /// No `--no-deps`: Clippy then never lints a crate that it built as a dependency before.
    /// Each argument of Clippy itself also makes Cargo check all crates again.
    fn lint_argv(&self) -> Vec<String> {
        self.argv("clippy")
    }

    /// The commands that print the ID of each selected package.
    fn package_argvs(&self) -> Vec<Vec<String>> {
        let argv = |name: Option<&str>| {
            let words = ["cargo", "pkgid", "--color=never"].map(str::to_owned);
            let name = name.map(|name| format!("--package={name}"));
            words.into_iter().chain(name).collect::<Vec<_>>()
        };
        let named: Vec<_> = self.packages().map(|name| argv(Some(name))).collect();
        if named.is_empty() {
            vec![argv(None)]
        } else {
            named
        }
    }

    /// The IDs of the packages that Cargo selects. A workspace root can select all.
    async fn own_packages(&self, cx: &CallContext) -> Result<Option<Vec<String>>, Error> {
        if self.workspace {
            return Ok(None);
        }
        let runs = self.package_argvs().into_iter();
        let mut own = Vec::new();
        for done in vis_lang::join_all(runs.map(|argv| self.run(cx, argv))).await {
            let done = done?;
            if !done.is_ok() {
                return Ok(None);
            }
            own.push(done.out.trim().to_owned());
        }
        Ok(Some(own))
    }

    fn target_error(&self, stderr: &str) -> Option<Error> {
        if self.platform.is_empty()
            || !stderr.contains(&format!(
                "could not find specification for target \"{}\"",
                self.platform
            ))
        {
            return None;
        }
        Some(failed(format!(
            "Unknown compilation target {:?}. Omit platform for Cargo's default. To select tests, pass paths from workspace().packages[].test_paths to run_tests.",
            self.platform
        )))
    }

    fn checked_target(&self, done: ToolRun) -> Result<ToolRun, Error> {
        if !done.is_ok()
            && let Some(error) = self.target_error(&done.err)
        {
            return Err(error);
        }
        Ok(done)
    }

    async fn run(&self, cx: &CallContext, argv: Vec<String>) -> Result<ToolRun, Error> {
        let cwd = directory(cx, &self.cwd).await?;
        let limit = crate::tools::limit(self.timeout)?;
        self.checked_target(run(cx, argv).cwd(cwd).timeout(limit).await?)
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct TestArgs {
    #[serde(flatten)]
    cargo: CargoArgs,
    /// Test target roots relative to cwd (e.g. src/lib.rs or tests/start.rs) from one package.
    #[serde(default)]
    paths: vis_lang::OneOrMany,
    /// Run tests whose name contains this text. Cargo still builds all test targets: add paths
    /// to build one.
    #[serde(default)]
    keyword: String,
    /// Match the full test name instead of a substring.
    #[serde(default)]
    exact: bool,
    /// Continue with the remaining test binaries after a failure.
    #[serde(default)]
    no_fail_fast: bool,
}

impl TestArgs {
    fn targets(&self, meta: &Value, cwd: &Path) -> Result<Vec<String>, Error> {
        let members = meta["workspace_members"]
            .as_array()
            .ok_or_else(|| failed("Missing workspace members"))?;
        let packages = meta["packages"]
            .as_array()
            .ok_or_else(|| failed("Missing packages"))?;
        let mut packages_given = self.cargo.packages();
        let mut selected = packages_given.next().unwrap_or_default();
        if packages_given.next().is_some() {
            return Err(failed("Use paths with one package"));
        }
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
        if !self.paths.0.is_empty()
            && (self.cargo.workspace || self.cargo.all_targets == Some(true))
        {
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
            "Does cargo check and cargo clippy --all-targets -- -D warnings in one call.\n\nClippy does both. Any warning makes is_clean false. It covers libraries, bins, tests, examples and benches. Pass several crates as a list in package.",
            json!({"label":"Check Rust project","presenter":"lint"}),
            "verification",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: CargoArgs = vis_extension::decode_args(given)?;
            let (done, own) =
                vis_lang::join(args.run(cx, args.lint_argv()), args.own_packages(cx)).await;
            let (done, own) = (done?, own?);
            let parsed = CargoOutput::parse(&done.out);
            let mut result = diagnostics(&parsed.messages, own.as_deref())?;
            if !done.is_ok() && result.errors == 0 {
                return Err(failed(format!(
                    "cargo clippy exited with {}: {}",
                    done.exit_code,
                    output_tail(&done.err, &parsed.text)
                )));
            }
            result.command = done.command;
            result.chosen_by = if args.checks_all_targets() {
                "cargo clippy (types and lint, with tests)"
            } else {
                "cargo clippy (types and lint, without tests)"
            }
            .into();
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
            "Does cargo test.\n\nUse package to choose a crate and paths for specific test target roots. keyword filters test names.",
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
    if !args.paths.0.is_empty() {
        let root = vis_lang::fs::canonicalize(directory(cx, "").await?)?;
        let cwd = vis_lang::fs::canonicalize(&cwd)?;
        if !cwd.starts_with(&root) {
            return Err(failed("Cargo directory is outside the session root"));
        }
        let meta = crate::workspace::metadata(cx, &cwd).await?;
        if !crate::workspace::test_paths_inside(&meta, &root) {
            return Err(failed(
                "Open a session covering the workspace and its local dependencies",
            ));
        }
        scope_args(&mut argv, args.targets(&meta, &cwd)?);
    }
    let limit = crate::tools::limit(args.cargo.timeout)?;
    let done = args
        .cargo
        .checked_target(run(cx, argv).cwd(cwd).timeout(limit).await?)?;
    crate::encoded(test_result(&done))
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
    let checked = diagnostics(&parsed.messages, None)?;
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
        target: args.platform.clone(),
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
            // The row has the place of the panic already.
            if item.path.is_empty()
                && let Some((path, line)) = panic_site(line)
            {
                item.path = path.into();
                item.line = line;
            } else if !line.starts_with("note: run with `RUST_BACKTRACE") {
                item.message.push_str(line);
                item.message.push('\n');
            }
        }
    }
    if result.passed == 0 && result.failed == 0 && !done.is_ok() {
        result.failures = unbuilt(&parsed.messages);
    }
    result.total = result.passed.saturating_add(result.failed);
    result.is_passed &= result.total > 0 && result.failed == 0 && result.failures.is_empty();
    result
}

/// The errors of tests that do not compile.
fn unbuilt(messages: &str) -> Vec<TestFailure> {
    let rows = diagnostics(messages, None).map_or_else(|_| Vec::new(), |lint| lint.diagnostics);
    rows.into_iter()
        .filter(|row| row.level == vis_lang::Level::Error)
        .map(|row| TestFailure {
            test: row.rule,
            path: row.path,
            line: row.line,
            message: row.message,
        })
        .collect()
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
    full.get(start..).unwrap_or_default().trim().into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_crate_checked_first_as_a_dependency_keeps_its_findings() {
        let root = std::env::temp_dir().join(format!("vis-rust-check-{}", std::process::id()));
        let write = |path: &str, text: &str| {
            let path = root.join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        };
        write(
            "Cargo.toml",
            "[workspace]\nresolver = \"3\"\nmembers = [\"low\", \"top\"]\n",
        );
        let package = |name: &str, rest: &str| {
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\nedition = \"2024\"\n{rest}")
        };
        write("low/Cargo.toml", &package("low", ""));
        write(
            "low/src/lib.rs",
            "pub fn size(x: &[u8]) -> usize {\n    return x.len();\n}\n",
        );
        write(
            "top/Cargo.toml",
            &package("top", "[dependencies]\nlow = { path = \"../low\" }\n"),
        );
        write(
            "top/src/lib.rs",
            "pub fn twice(x: &[u8]) -> usize {\n    return low::size(x) * 2;\n}\n",
        );
        let cargo = |argv: Vec<String>| {
            let done = std::process::Command::new(&argv[0])
                .args(&argv[1..])
                .arg("--offline")
                .current_dir(&root)
                .env("CARGO_TARGET_DIR", root.join("target"))
                .output()
                .unwrap();
            assert!(done.status.success(), "{argv:?}: {done:?}");
            String::from_utf8(done.stdout).unwrap()
        };
        let check = |names: &[&str]| {
            let args: CargoArgs = vis_extension::decode_args(json!({"package": names})).unwrap();
            let parsed = CargoOutput::parse(&cargo(args.lint_argv()));
            let own = args.package_argvs().into_iter();
            let own: Vec<_> = own.map(|argv| cargo(argv).trim().to_owned()).collect();
            let result = diagnostics(&parsed.messages, Some(&own)).unwrap();
            let found = result.diagnostics.iter();
            found
                .map(|d| (d.path.replace('\\', "/"), d.rule.clone()))
                .collect::<Vec<_>>()
        };
        let finding = |path: &str| vec![(path.to_owned(), "clippy::needless_return".to_owned())];
        let (top, low, both) = (check(&["top"]), check(&["low"]), check(&["top", "low"]));
        std::fs::remove_dir_all(&root).unwrap();
        // The unit tests of a library build it again. The finding still counts once.
        assert_eq!(top, finding("top/src/lib.rs"));
        assert_eq!(low, finding("low/src/lib.rs"));
        assert_eq!(both, [low, top].concat());
    }

    #[test]
    fn unknown_target_explains_test_selection() {
        let args = CargoArgs {
            platform: "ledger".into(),
            ..Default::default()
        };
        let log = r#"error: error loading target specification: could not find specification for target "ledger""#;
        assert!(args.target_error(log).is_some());
        assert!(
            args.target_error("error: could not compile finance")
                .is_none()
        );
        assert!(CargoArgs::default().target_error(log).is_none());
    }

    #[test]
    fn cargo_tools_separate_compilation_platform_from_test_paths() {
        for declaration in [
            CheckTool.declaration(),
            BuildTool.declaration(),
            TestTool.declaration(),
        ] {
            let declaration = declaration.unwrap();
            let params = declaration["parameters"].as_array().unwrap();
            assert!(params.iter().any(|p| p["name"] == "platform"));
            assert!(!params.iter().any(|p| p["name"] == "target"));
        }
        let args: TestArgs = vis_extension::decode_args(json!({
            "platform": "wasm32-wasip1", "paths": ["tests/ledger.rs"]
        }))
        .unwrap();
        assert_eq!(args.cargo.timeout, default_timeout());
        assert!(
            args.argv()
                .unwrap()
                .iter()
                .any(|arg| arg == "--target=wasm32-wasip1")
        );
        assert_eq!(args.paths.0.len(), 1);
    }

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
        assert!(!parameters.iter().any(|param| param["name"] == "affected"));
        for name in [
            "cwd",
            "package",
            "workspace",
            "features",
            "paths",
            "keyword",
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
    fn target_roots_precede_the_name_filter() {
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
    }

    #[test]
    fn a_run_with_no_matching_tests_does_not_pass() {
        assert!(
            !test_result(&ToolRun {
                exit_code: 0,
                ..Default::default()
            })
            .is_passed
        );
    }

    #[test]
    fn aggregates_test_suites_without_counting_filtered_tests() {
        let done = ToolRun { exit_code: 101, duration_ms: 99, out: concat!(
            "{\"reason\":\"build-finished\",\"success\":true}\n",
            "test result: ok. 2 passed; 0 failed; 1 ignored; 0 measured; 8 filtered out; finished in 0.00s\n",
            "failures:\n\n---- tests::bad stdout ----\n",
            "thread 'tests::bad' panicked at C:\\repo\\src\\lib.rs:5:9:\nwrong value\n",
            "note: run with `RUST_BACKTRACE=1` environment variable to display a backtrace\n",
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
        assert_eq!(failure.message, "wrong value");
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
        assert_eq!(result.failures[0].message, "type mismatch");
    }

    #[test]
    fn builds_report_artifacts_and_compiler_diagnostics() {
        let done = ToolRun { out: [
            json!({"reason":"compiler-artifact","filenames":["target/debug/deps/libdep.rlib"],"executable":null}),
            json!({"reason":"compiler-artifact","filenames":["target/debug/app","target/debug/app.d"],"executable":"target/debug/app"}),
            json!({"reason":"compiler-message","message":{"level":"warning","message":"unused","spans":[{"is_primary":true,"file_name":"src/main.rs","line_start":4,"column_start":2}]}}),
        ].map(|event| event.to_string()).join("\n"), ..Default::default() };
        let args = CargoArgs {
            platform: "wasm32-wasip1".into(),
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
