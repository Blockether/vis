//! Coverage of `cargo test` with the coverage of the compiler and the tools of LLVM.
//!
//! Cargo starts a small wrapper in place of rustc for the packages of the workspace only, so
//! the dependencies of a normal build are used again. The programs go to a target directory of
//! their own, because a program with counters must not replace the one of a normal build.
use crate::{
    cargo_json::{self, Event, Metadata, Reason},
    errors::failed,
    toolchain, workspace,
};
use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
    time::{SystemTime, UNIX_EPOCH},
};
use vis_extension::{CallContext, Error};
use vis_lang::{CoverageResult, Prepared, TestResult, ToolRun, run};

/// The rustup component with `llvm-cov` and `llvm-profdata`.
const COMPONENT: &str = "llvm-tools";
/// Start rustc with counters. The first argument is the real rustc.
const WRAPPER: &str = r#"fn main() {
    let mut args = std::env::args_os().skip(1);
    let rustc = args.next().unwrap_or_default();
    let mut real = std::process::Command::new(rustc);
    let done = real.args(args).arg("-Cinstrument-coverage").status();
    std::process::exit(done.ok().and_then(|done| done.code()).unwrap_or(1));
}
"#;

/// A test run that counts, or why it cannot.
pub(crate) enum Coverage {
    Ready(Meter),
    Missing(String),
}

/// What one run needs, and the files it leaves. They go when this is dropped.
pub(crate) struct Meter {
    scratch: PathBuf,
    /// The folder of `llvm-cov` and `llvm-profdata`.
    tools: PathBuf,
    meta: Metadata,
    wrapper: PathBuf,
    prepared: Prepared,
}

impl Drop for Meter {
    fn drop(&mut self) {
        vis_lang::fs::remove_dir_all(&self.scratch).ok();
    }
}

impl Coverage {
    /// Find or install the LLVM tools, and make the wrapper.
    pub(crate) async fn new(cx: &CallContext, cwd: &Path) -> Result<Self, Error> {
        let argv = ["rustc", "--print=target-libdir"];
        let libraries = toolchain::checked(run(cx, argv).cwd(cwd).await?)?;
        if !libraries.is_ok() {
            return Err(failed(libraries.err));
        }
        let tools = Path::new(libraries.out.trim()).with_file_name("bin");
        let prepared = if has_tools(&tools) {
            Prepared::Ready
        } else {
            match toolchain::component(cx, cwd, &tools, COMPONENT).await {
                Ok(prepared) if has_tools(&tools) => prepared,
                Ok(_) => {
                    return Ok(Self::Missing(format!(
                        "no llvm-cov and llvm-profdata in {}.",
                        tools.display()
                    )));
                }
                Err(Error::Handler(fault)) => return Ok(Self::Missing(fault.message.clone())),
                Err(error) => return Err(error),
            }
        };
        let meta = workspace::metadata(cx, cwd).await?;
        let nanos = SystemTime::now().duration_since(UNIX_EPOCH);
        let nanos = nanos.map_or(0, |elapsed| elapsed.as_nanos());
        let scratch = cx.temp_dir().await?.join("vis-lang-rust");
        let scratch = scratch.join(format!("coverage-{}-{nanos}", std::process::id()));
        let wrapper = target_directory(&meta).join(program("vis-rustc"));
        let meter = Meter {
            scratch,
            tools,
            meta,
            wrapper,
            prepared,
        };
        vis_lang::fs::create_dir_all(meter.counters())?;
        meter.make_wrapper(cx, cwd).await?;
        Ok(Self::Ready(meter))
    }
}

/// A finished run of Cargo, and what it was asked to test.
pub(crate) struct Finished<'a> {
    pub cwd: &'a Path,
    pub done: &'a ToolRun,
    /// The names of the selected packages.
    pub asked: &'a [String],
    pub is_workspace: bool,
}

impl Coverage {
    pub(crate) fn meter(&self) -> Option<&Meter> {
        match self {
            Self::Ready(meter) => Some(meter),
            Self::Missing(_) => None,
        }
    }

    /// Put the coverage into the result, or the reason why there is none. Returns what the
    /// LLVM tools needed.
    pub(crate) async fn add_to(
        self,
        cx: &CallContext,
        run: &Finished<'_>,
        result: &mut TestResult,
    ) -> Prepared {
        let (measured, prepared) = match self {
            Self::Missing(why) => (Err(why), Prepared::Ready),
            Self::Ready(meter) => (meter.read(cx, run).await, meter.prepared.clone()),
        };
        match measured {
            Ok(coverage) => result.coverage = Some(coverage),
            Err(why) => {
                let why = why.replace('\n', " ");
                let line = format!("\n{} {why}", vis_lang::NO_COVERAGE);
                result.output.push_str(&line);
            }
        }
        prepared
    }
}

fn program(name: &str) -> String {
    format!("{name}{}", std::env::consts::EXE_SUFFIX)
}

fn has_tools(folder: &Path) -> bool {
    ["llvm-cov", "llvm-profdata"]
        .iter()
        .all(|name| vis_lang::fs::is_file(folder.join(program(name))))
}

fn target_directory(meta: &Metadata) -> PathBuf {
    Path::new(&meta.target_directory).join("coverage")
}

impl Meter {
    fn counters(&self) -> PathBuf {
        self.scratch.join("counters")
    }

    /// The path of the wrapper is a part of each build, so all runs of a project share one.
    async fn make_wrapper(&self, cx: &CallContext, cwd: &Path) -> Result<(), Error> {
        if vis_lang::fs::is_file(&self.wrapper) {
            return Ok(());
        }
        let source = self.scratch.join("wrapper.rs");
        vis_lang::fs::write(&source, WRAPPER)?;
        let folder = target_directory(&self.meta);
        vis_lang::fs::create_dir_all(&folder)?;
        // Another run can make it at the same time, so it gets its name when it is complete.
        let id = self.scratch.file_name().unwrap_or_default();
        let made = folder.join(id);
        let argv = [
            "rustc".into(),
            "--edition=2021".into(),
            "-o".into(),
            made.to_string_lossy().into_owned(),
            source.to_string_lossy().into_owned(),
        ];
        let done = run(cx, argv).cwd(cwd).await?;
        if !done.is_ok() {
            return Err(failed(done.err));
        }
        vis_lang::fs::rename(&made, &self.wrapper)?;
        Ok(())
    }

    /// The options of Cargo. The environment would also reach a Cargo that a test starts.
    pub(crate) fn flags(&self) -> Vec<String> {
        let meta = &self.meta;
        let build = meta.build_directory.as_ref();
        let build = build.unwrap_or(&meta.target_directory);
        let config = |key: &str, value: &str| {
            format!("--config={key}={}", toml::Value::String(value.to_owned()))
        };
        vec![
            format!("--target-dir={}", target_directory(meta).display()),
            config(
                "build.rustc-workspace-wrapper",
                &self.wrapper.to_string_lossy(),
            ),
            config("build.build-dir", build),
        ]
    }

    /// Where the programs write their counters. Eight files for each program are enough: many
    /// processes of one program add up in them.
    pub(crate) fn env(&self) -> (&'static str, String) {
        let pattern = self.counters().join("%8m.profraw");
        ("LLVM_PROFILE_FILE", pattern.to_string_lossy().into_owned())
    }

    /// Read the counters of the finished run. The error says why there is no coverage.
    async fn read(
        &self,
        cx: &CallContext,
        tested: &Finished<'_>,
    ) -> Result<CoverageResult, String> {
        let programs = programs(&tested.done.out);
        let tool = |name: &str| {
            self.tools
                .join(program(name))
                .to_string_lossy()
                .into_owned()
        };
        let merged = self.scratch.join("merged.profdata");
        let merged = merged.to_string_lossy();
        let merge = vec![
            tool("llvm-profdata"),
            "merge".into(),
            "-sparse".into(),
            format!("-o={merged}"),
            self.counters().to_string_lossy().into_owned(),
        ];
        let mut export = vec![
            tool("llvm-cov"),
            "export".into(),
            "--format=lcov".into(),
            "--skip-functions".into(),
            format!("--instr-profile={merged}"),
        ];
        export.extend(programs.iter().map(|path| format!("--object={path}")));
        let mut report = String::new();
        for argv in [merge, export] {
            let done = run(cx, argv).cwd(tested.cwd).await;
            let done = done.map_err(|error| error.to_string())?;
            if !done.is_ok() {
                return Err(done.err.trim().to_owned());
            }
            report = done.out;
        }
        let root = Path::new(&self.meta.workspace_root);
        let folders = Folders::new(&self.meta, tested.cwd, tested.asked, tested.is_workspace);
        Ok(vis_lang::coverage::lcov(&report, root, "rust", |path| {
            !is_test_file(path) && folders.has(&root.join(path))
        }))
    }
}

/// The programs that Cargo built for the run.
fn programs(stdout: &str) -> BTreeSet<String> {
    let events = stdout.lines().filter_map(|line| {
        let event: Event = cargo_json::line(line).ok()?;
        (event.reason == Reason::CompilerArtifact).then_some(event.executable)?
    });
    events.collect()
}

/// The folders of the tested packages. The packages that they use have tests of their own.
struct Folders {
    all: Vec<PathBuf>,
    tested: Vec<PathBuf>,
}

impl Folders {
    fn new(meta: &Metadata, cwd: &Path, asked: &[String], is_workspace: bool) -> Self {
        let real =
            |path: &Path| vis_lang::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
        let members = meta.workspace_members.as_deref().unwrap_or_default();
        let packages = meta.packages().iter();
        let packages: Vec<_> = packages
            .filter(|package| members.contains(&package.id))
            .filter_map(|package| {
                let folder = Path::new(&package.manifest_path).parent()?;
                Some((package.name.as_str(), real(folder)))
            })
            .collect();
        let all: Vec<_> = packages.iter().map(|(_, folder)| folder.clone()).collect();
        let tested = if is_workspace {
            all.clone()
        } else if asked.is_empty() {
            // Cargo takes the package around the directory, or else the whole workspace.
            let cwd = real(cwd);
            nearest(&all, &cwd).map_or_else(|| all.clone(), |folder| vec![folder.clone()])
        } else {
            let named = packages.iter();
            let named = named.filter(|(name, _)| asked.iter().any(|asked| asked == name));
            named.map(|(_, folder)| folder.clone()).collect()
        };
        Self { all, tested }
    }

    fn has(&self, file: &Path) -> bool {
        let file = vis_lang::fs::canonicalize(file).unwrap_or_else(|_| file.to_path_buf());
        nearest(&self.all, &file).is_some_and(|folder| self.tested.contains(folder))
    }
}

/// The innermost of the folders around `path`: one package can be inside another.
fn nearest<'a>(folders: &'a [PathBuf], path: &Path) -> Option<&'a PathBuf> {
    let around = folders.iter().filter(|folder| path.starts_with(folder));
    around.max_by_key(|folder| folder.components().count())
}

/// Whether coverage leaves the file out: a test, an example or a bench.
fn is_test_file(path: &str) -> bool {
    let mut folders = path.split('/');
    let name = folders.next_back().unwrap_or_default();
    let name = name.strip_suffix(".rs").unwrap_or(name);
    name == "tests"
        || name.ends_with("_test")
        || name.ends_with("_tests")
        || folders.any(|folder| matches!(folder, "tests" | "examples" | "benches"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cargo_json::Package;

    #[test]
    fn only_the_tested_packages_count() {
        let package = |name: &str, folder: &str| Package {
            id: name.into(),
            name: name.into(),
            manifest_path: format!("/w/{folder}Cargo.toml"),
            ..Package::default()
        };
        let mut meta = Metadata {
            workspace_root: "/w".into(),
            workspace_members: Some(vec!["top".into(), "low".into()]),
            packages: Some(vec![
                package("top", ""),
                package("low", "low/"),
                package("other", "../other/"),
            ]),
            ..Metadata::default()
        };
        let has = |meta: &Metadata, cwd: &str, asked: &[&str], is_workspace, file: &str| {
            let asked: Vec<_> = asked.iter().map(|&name| name.to_owned()).collect();
            Folders::new(meta, Path::new(cwd), &asked, is_workspace).has(Path::new(file))
        };
        let (top, low) = ("/w/src/lib.rs", "/w/low/src/lib.rs");
        assert!(has(&meta, "/w", &[], false, top) && !has(&meta, "/w", &[], false, low));
        assert!(has(&meta, "/w/low/src", &[], false, low));
        assert!(has(&meta, "/w", &["low"], false, low) && !has(&meta, "/w", &["low"], false, top));
        assert!(has(&meta, "/w", &[], true, low) && has(&meta, "/w", &[], true, top));
        assert!(!has(&meta, "/w", &[], true, "/other/src/lib.rs"));
        // A workspace without a package at its root.
        if let Some(packages) = &mut meta.packages {
            packages.remove(0);
        }
        assert!(has(&meta, "/w", &[], false, low));
    }

    #[test]
    fn a_measured_run_leaves_the_programs_of_the_project_alone() {
        let root = std::env::temp_dir().join(format!("vis-rust-coverage-{}", std::process::id()));
        std::fs::create_dir_all(root.join("src")).unwrap();
        let manifest = "[package]\nname = \"one\"\nversion = \"0.1.0\"\nedition = \"2024\"\n\
            [workspace]\n";
        std::fs::write(root.join("Cargo.toml"), manifest).unwrap();
        let test = "#[test]\nfn runs() {}\n";
        std::fs::write(root.join("src/lib.rs"), test).unwrap();
        let start = |argv: &[String], env: Option<(&str, String)>| {
            let mut command = std::process::Command::new(&argv[0]);
            command.args(&argv[1..]).current_dir(&root).envs(env);
            let done = command.output().unwrap();
            assert!(done.status.success(), "{argv:?}: {done:?}");
            String::from_utf8(done.stdout).unwrap()
        };
        let meter = Meter {
            scratch: root.join("scratch"),
            tools: PathBuf::new(),
            wrapper: root.join(program("wrapper")),
            meta: Metadata {
                target_directory: root.join("target").to_string_lossy().into_owned(),
                ..Metadata::default()
            },
            prepared: Prepared::Ready,
        };
        std::fs::write(root.join("wrapper.rs"), WRAPPER).unwrap();
        let wrapper = meter.wrapper.to_string_lossy().into_owned();
        start(
            &["rustc", "-o", &wrapper, "wrapper.rs"].map(str::to_owned),
            None,
        );
        let mut argv = ["cargo", "test", "--offline", "--message-format=json"]
            .map(str::to_owned)
            .to_vec();
        argv.extend(meter.flags());
        let printed = start(&argv, Some(meter.env()));
        let counters = std::fs::read_dir(meter.counters()).map(Iterator::count);
        let found = programs(&printed).len();
        std::fs::remove_dir_all(&root).unwrap();
        assert_eq!(found, 1, "{printed}");
        assert!(counters.is_ok_and(|count| count > 0));
    }

    #[test]
    fn tests_examples_and_benches_are_not_measured() {
        for path in [
            "a/tests/b.rs",
            "src/x/tests.rs",
            "src/cost_tests.rs",
            "benches/b.rs",
        ] {
            assert!(is_test_file(path), "{path}");
        }
        for path in ["src/lib.rs", "src/contests.rs", "src/testing.rs"] {
            assert!(!is_test_file(path), "{path}");
        }
    }
}
