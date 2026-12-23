//! Installing and upgrading the project's dependencies.
//!
//! One installer run per changed dependency file: `uv` when the project is a uv
//! project, `poetry` when it is a poetry one. Nothing is deleted, and an upgrade
//! happens only when a caller asks for it.

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_lang::fs::PathExt as _;

use serde::{Deserialize, Serialize};
use vis_extension::{CallContext, Error};

use crate::shell;

/// The note that says the environment does not match the dependency files.
pub const STALE: &str =
    "the environment does not match the dependency files; start the REPL again to install them";
/// The files whose state decides whether an install is needed.
pub const DEPENDENCY_FILES: [&str; 8] = [
    "pyproject.toml",
    "uv.lock",
    "poetry.lock",
    "requirements.txt",
    "setup.cfg",
    "setup.py",
    "Pipfile",
    "Pipfile.lock",
];
/// How long one installer run may take.
pub const INSTALL_TIMEOUT: Duration = Duration::from_secs(1800);
/// How many changed packages a detail names.
pub const CHANGES_SHOWN: usize = 3;
/// How much of one output line a failure keeps.
pub const FAILURE_LIMIT: usize = 110;
/// How many output lines a failure keeps.
pub const FAILURE_LINES: usize = 6;

/// What one dependency step did.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum State {
    /// The environment already matches, or nothing had to be installed.
    #[default]
    Ready,
    /// An installer could not run, and says why.
    Skipped,
    /// Dependencies were installed.
    Installed,
    /// Dependencies were checked for newer allowed versions.
    Upgraded,
    /// The installer ran and failed.
    Failed,
}

/// The outcome of one dependency step, in plain words for the caller.
#[derive(Clone, Debug, Default)]
pub struct Sync {
    /// What happened.
    pub state: State,
    /// The installer that ran, or would have run.
    pub tool: &'static str,
    /// Packages that changed, as the installer named them.
    pub changed: Vec<String>,
    /// Path of the installer log, when one was written.
    pub log: String,
    /// Why the step was skipped or failed.
    pub why: String,
    /// The clip of the installer output that explains a failure.
    pub output: String,
    /// Wall time of the installer run.
    pub seconds: f64,
}

impl Sync {
    /// A step that had nothing to do.
    #[must_use]
    pub fn ready() -> Self {
        Self::default()
    }

    /// A step that did not run, with the reason.
    #[must_use]
    pub fn skipped(why: impl Into<String>) -> Self {
        Self {
            state: State::Skipped,
            why: why.into(),
            ..Self::default()
        }
    }
}

/// What a step decided before any program runs.
#[derive(Debug)]
pub enum Plan {
    /// Nothing to run; this is the answer.
    Settled(Sync),
    /// Install with this tool.
    Install(&'static str),
}

/// A stable content fingerprint for each dependency file.
#[must_use]
pub fn fingerprint(root: &Path) -> BTreeMap<String, String> {
    let mut found = BTreeMap::new();
    for name in DEPENDENCY_FILES {
        let path = root.join(name);
        if !path.file_exists() {
            continue;
        }
        // FNV-1a is stable across launches; this stamp is not a security check.
        let digest = vis_lang::fs::read(path).map_or_else(
            |_| "unreadable".to_owned(),
            |bytes| {
                let hash = bytes
                    .into_iter()
                    .fold(0xcbf2_9ce4_8422_2325_u64, |hash, byte| {
                        (hash ^ u64::from(byte)).wrapping_mul(0x100_0000_01b3)
                    });
                format!("{hash:016x}")
            },
        );
        found.insert(name.to_owned(), digest);
    }
    found
}

/// Where the stamp of the last successful install lives.
#[must_use]
pub fn stamp_path(root: &Path) -> PathBuf {
    root.join(".venv").join(".vis-python-sync.json")
}

/// The stamp of the last successful install.
#[derive(Debug, Default, Deserialize, Serialize)]
pub struct Stamp {
    /// The installer that wrote it.
    pub tool: String,
    /// The dependency files it installed.
    pub files: BTreeMap<String, String>,
}

/// The stamp of the last successful install, or `None`.
#[must_use]
pub fn read_stamp(root: &Path) -> Option<Stamp> {
    let text = vis_lang::fs::read_to_string(stamp_path(root)).ok()?;
    serde_json::from_str(&text).ok()
}

/// Remember that `files` were installed with `tool`.
///
/// # Errors
/// The stamp cannot be written.
pub fn write_stamp(
    root: &Path,
    tool: &str,
    files: &BTreeMap<String, String>,
) -> std::io::Result<()> {
    let path = stamp_path(root);
    if let Some(parent) = path.parent() {
        vis_lang::fs::create_dir_all(parent)?;
    }
    let stamp = Stamp {
        tool: tool.to_owned(),
        files: files.clone(),
    };
    let text = serde_json::to_string(&stamp).map_err(std::io::Error::other)?;
    vis_lang::fs::write(path, text)
}

/// The installer this project uses, from its lock file or its pyproject table.
#[must_use]
pub fn installer(root: &Path) -> Option<&'static str> {
    let pyproject = vis_lang::fs::read_to_string(root.join("pyproject.toml")).ok();
    let is_poetry = root.join("poetry.lock").file_exists()
        || pyproject
            .as_deref()
            .is_some_and(|text| text.contains("[tool.poetry"));
    if is_poetry {
        return Some("poetry");
    }
    if pyproject.is_some() || root.join("uv.lock").file_exists() {
        return Some("uv");
    }
    None
}

/// The programs one install runs, in order.
#[must_use]
pub fn steps(tool: &str, upgrade: bool) -> Vec<Vec<String>> {
    let words: &[&[&str]] = match (tool, upgrade) {
        ("uv", true) => &[&["uv", "lock", "--upgrade"], &["uv", "sync", "--quiet"]],
        ("uv", false) => &[&["uv", "sync", "--quiet"]],
        ("poetry", true) => &[&["poetry", "update", "--quiet"]],
        _ => &[&["poetry", "install", "--quiet"]],
    };
    words
        .iter()
        .map(|row| row.iter().map(|word| (*word).to_owned()).collect())
        .collect()
}

/// Whether an install is needed, decided from the files alone.
#[must_use]
pub fn plan(root: &Path, can_sync: bool, upgrade: bool) -> Plan {
    if !can_sync {
        return Plan::Settled(Sync::skipped(
            "dependency sync is off; set it on to install the project's dependencies",
        ));
    }
    let Some(tool) = installer(root) else {
        return Plan::Settled(Sync::ready());
    };
    let files = fingerprint(root);
    if files.is_empty() {
        return Plan::Settled(Sync {
            tool,
            ..Sync::ready()
        });
    }
    if !upgrade
        && let Some(stamp) = read_stamp(root)
        && stamp.tool == tool
        && stamp.files == files
    {
        return Plan::Settled(Sync {
            tool,
            ..Sync::ready()
        });
    }
    Plan::Install(tool)
}

/// Install or upgrade the project's dependencies.
///
/// # Errors
/// The host refused a step.
pub async fn sync(
    cx: &CallContext,
    root: &Path,
    can_sync: bool,
    upgrade: bool,
) -> Result<Sync, Error> {
    let tool = match plan(root, can_sync, upgrade) {
        Plan::Settled(sync) => return Ok(sync),
        Plan::Install(tool) => tool,
    };
    if shell::which(cx, tool).await?.is_none() {
        return Ok(Sync {
            state: State::Skipped,
            tool,
            why: format!("{tool} is not installed on PATH"),
            ..Sync::default()
        });
    }
    let began = Instant::now();
    let mut said = String::new();
    for words in steps(tool, upgrade) {
        let done = vis_lang::run(cx, words.iter().cloned())
            .cwd(root.to_path_buf())
            .timeout(INSTALL_TIMEOUT)
            .await
            .map_err(|error| crate::errors::failed(format!("{tool} could not run: {error:?}")))?;
        said.push_str(&done.out);
        said.push_str(&done.err);
        if !done.is_ok() {
            let seconds = began.elapsed().as_secs_f64();
            return Ok(Sync {
                state: State::Failed,
                tool,
                log: save_log(root, tool, &said),
                why: format!("{tool} exited with status {}", done.exit_code),
                output: clip_output(&said),
                seconds,
                ..Sync::default()
            });
        }
    }
    let _ = write_stamp(root, tool, &fingerprint(root));
    Ok(Sync {
        state: if upgrade {
            State::Upgraded
        } else {
            State::Installed
        },
        tool,
        changed: changes(&said),
        seconds: began.elapsed().as_secs_f64(),
        ..Sync::default()
    })
}

/// The packages the installer added or removed, as it named them.
#[must_use]
pub fn changes(output: &str) -> Vec<String> {
    let mut found: Vec<String> = Vec::new();
    for line in output.lines() {
        let line = line.trim();
        let Some(rest) = line.strip_prefix("+ ").or_else(|| line.strip_prefix("- ")) else {
            continue;
        };
        let name = rest.split([' ', '=']).next().unwrap_or_default();
        if !name.is_empty() && !found.iter().any(|seen| seen == name) {
            found.push(name.to_owned());
        }
    }
    found
}

/// Write what the installer said to a log under `.vis`, and return its path.
fn save_log(root: &Path, tool: &str, output: &str) -> String {
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |elapsed| elapsed.as_millis());
    let directory = root.join(".vis");
    let path = directory.join(format!("python-sync-{stamp}.log"));
    if vis_lang::fs::create_dir_all(&directory).is_err()
        || vis_lang::fs::write(&path, output).is_err()
    {
        return String::new();
    }
    let _ = tool;
    path.to_string_lossy().into_owned()
}

/// The end of the installer output, one clipped line each.
#[must_use]
pub fn clip_output(output: &str) -> String {
    let lines: Vec<&str> = output
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .collect();
    let start = lines.len().saturating_sub(FAILURE_LINES);
    lines
        .iter()
        .skip(start)
        .map(|line| crate::errors::clip(line, FAILURE_LIMIT))
        .collect::<Vec<String>>()
        .join(" ")
}

/// What the dependency step did, in one phrase for a session detail.
#[must_use]
pub fn describe(sync: &Sync, is_running: bool) -> String {
    match sync.state {
        State::Ready => "dependencies current".to_owned(),
        State::Skipped => format!("dependencies NOT installed: {}", sync.why),
        State::Failed => failure_lines(sync, is_running).join(" "),
        State::Installed => {
            let mut said = format!(
                "dependencies installed with {} in {:.1} s",
                sync.tool, sync.seconds
            );
            said.push_str(&listed(&sync.changed));
            note(&mut said, &sync.why);
            said
        }
        State::Upgraded if sync.changed.is_empty() => format!(
            "dependencies checked with {} in {:.1} s: no newer version was installed",
            sync.tool, sync.seconds
        ),
        State::Upgraded => {
            let mut said = format!(
                "dependencies upgraded with {} in {:.1} s",
                sync.tool, sync.seconds
            );
            said.push_str(&listed(&sync.changed));
            note(&mut said, &sync.why);
            said
        }
    }
}

/// The lines that say why an install failed.
#[must_use]
pub fn failure_lines(sync: &Sync, is_running: bool) -> Vec<String> {
    let mut lines = vec![if sync.why.is_empty() {
        format!(
            "dependency installation FAILED after {:.1} s.",
            sync.seconds
        )
    } else {
        format!(
            "dependency installation FAILED after {:.1} s: {}.",
            sync.seconds, sync.why
        )
    }];
    if is_running {
        lines.push("The REPL uses the existing environment.".to_owned());
    }
    if !sync.log.is_empty() {
        lines.push(format!("Installer log: {}", sync.log));
    }
    if !sync.output.is_empty() {
        lines.push(sync.output.clone());
    }
    lines
}

fn listed(changed: &[String]) -> String {
    if changed.is_empty() {
        return String::new();
    }
    let shown: Vec<&str> = changed
        .iter()
        .take(CHANGES_SHOWN)
        .map(String::as_str)
        .collect();
    let rest = changed.len().saturating_sub(shown.len());
    let mut said = format!(": {}", shown.join(", "));
    if rest > 0 {
        said.push_str(&format!(" and {rest} more"));
    }
    said
}

fn note(said: &mut String, why: &str) {
    if !why.is_empty() {
        said.push_str("; ");
        said.push_str(why);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Project(PathBuf);

    impl Drop for Project {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn project(name: &str) -> Project {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_or(0, |elapsed| elapsed.as_nanos());
        let root =
            std::env::temp_dir().join(format!("vis-env-{name}-{}-{stamp}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).expect("a project directory");
        Project(root)
    }

    #[test]
    fn a_changed_dependency_file_changes_the_fingerprint() {
        let project = project("fingerprint");
        let root = &project.0;
        std::fs::write(root.join("pyproject.toml"), "[project]\nname = \"a\"\n").unwrap();
        let before = fingerprint(root);
        assert_eq!(before.len(), 1);
        std::fs::write(
            root.join("pyproject.toml"),
            "[project]\nname = \"a\"\ndependencies = [\"pytest\"]\n",
        )
        .unwrap();
        let after = fingerprint(root);
        assert_ne!(before, after);
        std::fs::remove_file(root.join("pyproject.toml")).unwrap();
        assert!(fingerprint(root).is_empty());
    }

    #[test]
    fn a_rewrite_of_the_same_length_changes_the_fingerprint() {
        let project = project("fingerprint-same-length");
        let root = &project.0;
        let name = root.join("pyproject.toml");
        let write = |text| {
            std::fs::write(&name, text).unwrap();
            std::fs::File::options()
                .write(true)
                .open(&name)
                .unwrap()
                .set_modified(UNIX_EPOCH + Duration::from_secs(1_600_000_000))
                .unwrap();
            let meta = std::fs::metadata(&name).unwrap();
            (meta.modified().unwrap(), meta.len())
        };
        let old_meta = write("[project]\nname = \"aa\"\n");
        let before = fingerprint(root);
        let new_meta = write("[project]\nname = \"bb\"\n");
        let after = fingerprint(root);
        assert_eq!(old_meta, new_meta);
        assert_ne!(before, after);
    }

    #[test]
    fn the_installer_comes_from_the_lock_file_or_the_pyproject_table() {
        let project = project("installer");
        let root = &project.0;
        assert_eq!(installer(root), None);
        std::fs::write(root.join("uv.lock"), "version = 1\n").unwrap();
        assert_eq!(installer(root), Some("uv"));
        std::fs::remove_file(root.join("uv.lock")).unwrap();
        std::fs::write(root.join("pyproject.toml"), "[tool.poetry]\nname = \"a\"\n").unwrap();
        assert_eq!(installer(root), Some("poetry"));
    }

    #[test]
    fn a_step_is_settled_when_sync_is_off_or_nothing_is_to_install() {
        let project = project("plan");
        let root = &project.0;
        match plan(root, false, false) {
            Plan::Settled(sync) => {
                assert_eq!(sync.state, State::Skipped);
                assert!(sync.why.contains("sync is off"), "{}", sync.why);
            }
            Plan::Install(_) => panic!("sync off must not install"),
        }
        match plan(root, true, false) {
            Plan::Settled(sync) => assert_eq!(sync.state, State::Ready),
            Plan::Install(_) => panic!("a project without dependency files must not install"),
        }
        std::fs::write(root.join("pyproject.toml"), "[project]\nname = \"a\"\n").unwrap();
        match plan(root, true, false) {
            Plan::Install(tool) => assert_eq!(tool, "uv"),
            Plan::Settled(sync) => panic!("expected an install, got {:?}", sync.state),
        }
    }

    #[test]
    fn an_unchanged_stamp_skips_the_install_and_an_upgrade_ignores_it() {
        let project = project("stamp");
        let root = &project.0;
        std::fs::write(root.join("uv.lock"), "version = 1\n").unwrap();
        let files = fingerprint(root);
        write_stamp(root, "uv", &files).unwrap();
        match plan(root, true, false) {
            Plan::Settled(sync) => {
                assert_eq!(sync.state, State::Ready);
                assert_eq!(sync.tool, "uv");
            }
            Plan::Install(_) => panic!("an unchanged stamp must not install"),
        }
        match plan(root, true, true) {
            Plan::Install(tool) => assert_eq!(tool, "uv"),
            Plan::Settled(_) => panic!("an upgrade always installs"),
        }
        let stamp = read_stamp(root).expect("a stamp");
        assert_eq!(stamp.tool, "uv");
        assert_eq!(stamp.files, files);
    }

    #[test]
    fn no_install_step_ever_clears_the_environment() {
        for tool in ["uv", "poetry"] {
            for upgrade in [false, true] {
                for words in steps(tool, upgrade) {
                    assert!(
                        !words.iter().any(|word| word == "--clear"),
                        "{tool} {words:?}"
                    );
                    assert_eq!(words.first().map(String::as_str), Some(tool));
                }
            }
        }
        assert_eq!(steps("uv", false), vec![vec!["uv", "sync", "--quiet"]]);
        assert_eq!(
            steps("uv", true),
            vec![
                vec!["uv", "lock", "--upgrade"],
                vec!["uv", "sync", "--quiet"]
            ]
        );
        assert_eq!(
            steps("poetry", false),
            vec![vec!["poetry", "install", "--quiet"]]
        );
        assert_eq!(
            steps("poetry", true),
            vec![vec!["poetry", "update", "--quiet"]]
        );
    }

    #[test]
    fn the_detail_names_the_state_the_tool_the_time_and_the_changes() {
        let ready = Sync {
            tool: "uv",
            ..Sync::ready()
        };
        assert_eq!(describe(&ready, true), "dependencies current");
        assert_eq!(
            describe(&Sync::skipped("no uv on PATH"), false),
            "dependencies NOT installed: no uv on PATH"
        );
        let installed = Sync {
            state: State::Installed,
            tool: "uv",
            changed: vec!["a".into(), "b".into()],
            seconds: 1.25,
            ..Sync::default()
        };
        assert_eq!(
            describe(&installed, true),
            "dependencies installed with uv in 1.2 s: a, b"
        );
        let upgraded = Sync {
            state: State::Upgraded,
            tool: "poetry",
            seconds: 2.0,
            ..Sync::default()
        };
        assert_eq!(
            describe(&upgraded, true),
            "dependencies checked with poetry in 2.0 s: no newer version was installed"
        );
        let many = Sync {
            state: State::Upgraded,
            tool: "uv",
            changed: vec!["a".into(), "b".into(), "c".into(), "d".into(), "e".into()],
            seconds: 3.0,
            ..Sync::default()
        };
        assert_eq!(
            describe(&many, true),
            "dependencies upgraded with uv in 3.0 s: a, b, c and 2 more"
        );
    }

    #[test]
    fn a_failure_says_why_that_the_old_environment_stays_and_where_the_log_is() {
        let failed = Sync {
            state: State::Failed,
            tool: "uv",
            log: "/p/.vis/python-sync-1.log".into(),
            why: "uv exited with status 2".into(),
            output: "error: no solution".into(),
            seconds: 4.5,
            ..Sync::default()
        };
        let lines = failure_lines(&failed, true);
        assert_eq!(
            lines,
            [
                "dependency installation FAILED after 4.5 s: uv exited with status 2.",
                "The REPL uses the existing environment.",
                "Installer log: /p/.vis/python-sync-1.log",
                "error: no solution",
            ]
        );
        assert!(
            !failure_lines(&failed, false)
                .iter()
                .any(|line| line.contains("existing environment"))
        );
        assert_eq!(
            describe(&failed, false),
            lines[..1].join(" ") + " " + &lines[2..].join(" ")
        );
    }

    #[test]
    fn the_changes_are_the_packages_the_installer_named() {
        let output =
            " + pytest==8.0\n + coverage==7.4\n - old==1.0\n + pytest==8.0\nResolved 2\n ===";
        assert_eq!(changes(output), ["pytest", "coverage", "old"]);
        assert!(changes("nothing happened").is_empty());
        let long = (0..10)
            .map(|n| format!("line {n}"))
            .collect::<Vec<_>>()
            .join("\n");
        let clipped = clip_output(&long);
        assert!(clipped.contains("line 9"));
        assert!(!clipped.contains("line 0 "));
    }
}
