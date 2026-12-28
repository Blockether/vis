//! Keep the environment of a project ready before a tool uses it.
//!
//! A language says how its project is installed in a [`Recipe`]. The common case costs a
//! few `stat` calls: the stamp in the environment has the size and the time of each
//! dependency file. Only a real change starts a program. One caller installs, and the
//! others wait for it and then use its result.

use crate::{
    ToolRun,
    fs::PathExt as _,
    run,
    run::{RunError, excerpt},
};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, HashMap},
    fs::{File, Metadata},
    path::{Path, PathBuf},
    sync::{LazyLock, Mutex, PoisonError},
    time::{Duration, Instant, UNIX_EPOCH},
};
use vis_extension::{CallContext, Error};

/// The stamp of the last good install. It is in the environment, so it goes with it.
pub const STAMP: &str = ".vis-prepared.json";
/// How long one install step may take.
const INSTALL_TIMEOUT: Duration = Duration::from_secs(1800);
/// How long the same files do not start a failed install again.
const RETRY_AFTER: Duration = Duration::from_secs(60);

/// One command: the program and its arguments.
pub type Argv = Vec<String>;

/// How to install a project and how to see that it works.
#[derive(Clone, Debug, Default)]
pub struct Recipe {
    /// The boolean setting of the package that allows installs. Each package needs its own ID.
    pub setting: &'static str,
    /// The package manager, as a person calls it: `uv`, `pnpm`.
    pub manager: String,
    /// The folder that the install fills, such as `.venv` or `node_modules`.
    pub environment: PathBuf,
    /// The dependency files. An absent file counts too, so a new one starts an install.
    pub inputs: Vec<PathBuf>,
    /// Variables for each command, such as the answer to a question it would ask.
    pub env: Vec<(String, String)>,
    /// The commands that install, in order.
    pub install: Vec<Argv>,
    /// Commands that succeed only in a working environment.
    pub verify: Vec<Argv>,
    /// Commands that make it again when `verify` fails after an install.
    pub repair: Vec<Argv>,
    /// An environment without a stamp already matches the files. Then nothing is installed.
    pub is_current: bool,
}

/// What [`prepare`] did.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum Prepared {
    /// Nothing changed.
    #[default]
    Ready,
    /// The dependencies were installed. The text says why and how long it took.
    Installed(String),
    /// The files changed, but the old environment stays. The text says why.
    Stale(String),
}

impl Prepared {
    /// One line for the reader of the result, or `None` when nothing happened.
    #[must_use]
    pub fn note(&self) -> Option<&str> {
        match self {
            Self::Ready => None,
            Self::Installed(text) | Self::Stale(text) => Some(text),
        }
    }
}

/// The state of one dependency file.
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq, Serialize)]
struct Mark {
    size: u64,
    modified_ns: u64,
    digest: u64,
}

#[derive(Debug, Default, Deserialize, Serialize)]
struct Stamp {
    manager: String,
    files: BTreeMap<String, Option<Mark>>,
}

/// The size and the time of a file. The digest stays 0.
fn seen(path: &Path) -> Option<Mark> {
    let meta = path.meta().ok().filter(Metadata::is_file)?;
    let age = meta.modified().ok()?.duration_since(UNIX_EPOCH).ok()?;
    Some(Mark {
        size: meta.len(),
        modified_ns: u64::try_from(age.as_nanos()).unwrap_or(u64::MAX),
        digest: 0,
    })
}

/// FNV-1a: it is stable between launches. This stamp is not a security check.
fn digest(path: &Path) -> u64 {
    crate::fs::read(path)
        .unwrap_or_default()
        .into_iter()
        .fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
            (hash ^ u64::from(byte)).wrapping_mul(0x100_0000_01b3)
        })
}

fn key(root: &Path, path: &Path) -> String {
    let path = path.strip_prefix(root).unwrap_or(path);
    path.to_string_lossy().into_owned()
}

/// What the files say against the stamp.
enum Check {
    Same,
    /// Only a time changed, as after a Git checkout.
    Touched(Stamp),
    /// The names of the files that changed.
    Changed(Stamp, Vec<String>),
}

fn check(root: &Path, recipe: &Recipe) -> Check {
    let old: Option<Stamp> = crate::fs::read(recipe.environment.join(STAMP))
        .ok()
        .and_then(|bytes| serde_json::from_slice(&bytes).ok())
        .filter(|stamp: &Stamp| stamp.manager == recipe.manager);
    let mut now = Stamp {
        manager: recipe.manager.clone(),
        ..Stamp::default()
    };
    let (mut changed, mut is_touched) = (Vec::new(), false);
    for input in &recipe.inputs {
        let name = key(root, input);
        let before = old.as_ref().and_then(|stamp| stamp.files.get(&name));
        let mut mark = seen(input);
        if let Some(mark) = &mut mark {
            mark.digest = match before {
                Some(Some(old)) if (old.size, old.modified_ns) == (mark.size, mark.modified_ns) => {
                    old.digest
                }
                _ => digest(input),
            };
        }
        if before != Some(&mark) {
            is_touched = true;
            let same = |old: &Option<Mark>| old.map(|old| old.digest) == mark.map(|now| now.digest);
            if !before.is_some_and(same) {
                changed.push(name.clone());
            }
        }
        now.files.insert(name, mark);
    }
    match (old, changed.is_empty(), is_touched) {
        (Some(_), true, false) => Check::Same,
        (Some(_), true, true) => Check::Touched(now),
        (Some(_), false, _) => Check::Changed(now, changed),
        (None, ..) => Check::Changed(now, Vec::new()),
    }
}

fn save(recipe: &Recipe, stamp: &Stamp) {
    // Without a stamp the next call only checks again.
    if let Ok(bytes) = serde_json::to_vec(stamp) {
        crate::fs::write(recipe.environment.join(STAMP), bytes).ok();
    }
}

/// A failed install: the files it saw, when, and what the manager said.
type Failure = (BTreeMap<String, Option<Mark>>, Instant, String);
static FAILED: LazyLock<Mutex<HashMap<PathBuf, Failure>>> = LazyLock::new(Mutex::default);

/// Wait for the only install of this environment. The lock opens when the file drops.
async fn alone(path: &Path) -> Result<File, Error> {
    let file = crate::fs::create(path)?;
    if file.try_lock().is_ok() {
        return Ok(file);
    }
    // The wait blocks a thread of its own, not the thread of the session.
    let (done, wait) = tokio::sync::oneshot::channel();
    std::thread::Builder::new()
        .name("prepare-wait".into())
        .spawn(move || {
            let locked = file.lock().map(|()| file);
            // The caller can be gone. Then the lock opens again here.
            drop(done.send(locked));
        })?;
    let locked = wait.await.map_err(|_| {
        Error::fault(
            "environment-failed",
            "The wait for the install ended.",
            None,
        )
    })?;
    Ok(locked?)
}

/// Install the dependencies when their files changed, and check that they work.
///
/// # Errors
/// The project has no working environment, or the host refused a step.
pub async fn prepare(cx: &CallContext, root: &Path, recipe: &Recipe) -> Result<Prepared, Error> {
    if matches!(check(root, recipe), Check::Same) {
        return Ok(Prepared::Ready);
    }
    let locks = cx.state_dir().await?;
    crate::fs::create_dir_all(&locks)?;
    let name = recipe
        .environment
        .to_string_lossy()
        .bytes()
        .fold(0xcbf2_9ce4_8422_2325_u64, |hash, byte| {
            (hash ^ u64::from(byte)).wrapping_mul(0x100_0000_01b3)
        });
    let is_on = cx.setting_or(recipe.setting, true).await?;
    let execute = async |argv: Argv| {
        let mut start = run(cx, argv).cwd(root).timeout(INSTALL_TIMEOUT);
        for (name, value) in &recipe.env {
            start = start.env(name, value);
        }
        start.await
    };
    let lock = locks.join(format!("prepare-{name:016x}.lock"));
    settle(root, recipe, &lock, is_on, execute).await
}

async fn settle(
    root: &Path,
    recipe: &Recipe,
    lock: &Path,
    is_on: bool,
    execute: impl AsyncFn(Argv) -> Result<ToolRun, RunError>,
) -> Result<Prepared, Error> {
    let _alone = alone(lock).await?;
    // Another session can have installed during the wait.
    let (stamp, changed) = match check(root, recipe) {
        Check::Same => return Ok(Prepared::Ready),
        Check::Touched(stamp) => {
            save(recipe, &stamp);
            return Ok(Prepared::Ready);
        }
        Check::Changed(stamp, changed) => (stamp, changed),
    };
    let has_environment = recipe.environment.dir_exists();
    let has_stamp = recipe.environment.join(STAMP).file_exists();
    if has_environment && !has_stamp && recipe.is_current {
        save(recipe, &stamp);
        return Ok(Prepared::Ready);
    }
    let manager = &recipe.manager;
    let why = match (changed.as_slice(), has_environment) {
        ([], false) => "the project had no environment".to_owned(),
        ([], true) => "Vis did not know the state of the environment".to_owned(),
        (names, _) => format!("{} changed", names.join(", ")),
    };
    if !is_on {
        return Ok(Prepared::Stale(format!(
            "Dependencies NOT installed: {why}, and the setting {} is off. Run {manager} yourself.",
            recipe.setting
        )));
    }
    let refused = |said: String| refusal(manager, &why, has_environment, &said);
    let failures = || FAILED.lock().unwrap_or_else(PoisonError::into_inner);
    let known = failures().get(&recipe.environment).and_then(|failure| {
        (failure.0 == stamp.files && failure.1.elapsed() < RETRY_AFTER).then(|| failure.2.clone())
    });
    if let Some(said) = known {
        return refused(said);
    }
    let started = Instant::now();
    if let Err(said) = install(recipe, &execute).await {
        failures().insert(
            recipe.environment.clone(),
            (stamp.files, Instant::now(), said.clone()),
        );
        return refused(said);
    }
    failures().remove(&recipe.environment);
    // An installer can write its lock file, so read the files again.
    if let Check::Changed(stamp, _) | Check::Touched(stamp) = check(root, recipe) {
        save(recipe, &stamp);
    }
    Ok(Prepared::Installed(format!(
        "Dependencies installed with {manager} in {:.1} s: {why}.",
        started.elapsed().as_secs_f64()
    )))
}

/// The install failed. An old environment can still do the work, with a note.
fn refusal(manager: &str, why: &str, has_environment: bool, said: &str) -> Result<Prepared, Error> {
    if has_environment {
        return Ok(Prepared::Stale(format!(
            "Dependencies NOT updated: {why}, but {manager} failed. This run uses the old environment.\n{said}"
        )));
    }
    Err(Error::fault(
        "environment-failed",
        format!("The project has no environment, and {manager} could not make one.\n{said}"),
        None,
    ))
}

/// Install and verify. When the result does not work, repair it once.
async fn install(
    recipe: &Recipe,
    execute: &impl AsyncFn(Argv) -> Result<ToolRun, RunError>,
) -> Result<(), String> {
    steps(&recipe.install, execute).await?;
    let verified = steps(&recipe.verify, execute).await;
    if verified.is_ok() || recipe.repair.is_empty() {
        return verified;
    }
    steps(&recipe.repair, execute).await?;
    steps(&recipe.verify, execute).await
}

/// What a failed step said, then its command.
fn said(done: &ToolRun) -> String {
    let command = done.command.join(" ");
    let mut text = String::new();
    for stream in [done.err.trim(), done.out.trim()] {
        if !stream.is_empty() {
            text.push_str(&excerpt(stream));
            text.push('\n');
        }
    }
    text.push_str(&format!("Exit code {} from: ", done.exit_code));
    text.push_str(&excerpt(&command));
    text
}

/// Run each command. The error is what the first failed one said.
async fn steps(
    commands: &[Argv],
    execute: &impl AsyncFn(Argv) -> Result<ToolRun, RunError>,
) -> Result<(), String> {
    for argv in commands {
        let done = execute(argv.clone())
            .await
            .map_err(|error| error.to_string())?;
        if !done.is_ok() {
            return Err(said(&done));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::RefCell;

    struct Place(PathBuf);
    impl Place {
        fn new(name: &str) -> Self {
            let path =
                std::env::temp_dir().join(format!("vis-prepare-{name}-{}", std::process::id()));
            std::fs::remove_dir_all(&path).ok();
            std::fs::create_dir_all(&path).unwrap();
            Self(path)
        }
        fn recipe(&self) -> Recipe {
            Recipe {
                setting: "sync_dependencies",
                manager: "uv".into(),
                environment: self.0.join(".venv"),
                inputs: vec![self.0.join("pyproject.toml"), self.0.join("uv.lock")],
                env: Vec::new(),
                install: vec![vec!["install".into()]],
                verify: vec![vec!["verify".into()]],
                repair: vec![vec!["repair".into()]],
                is_current: false,
            }
        }
        fn write(&self, text: &str) {
            std::fs::write(self.0.join("pyproject.toml"), text).unwrap();
        }
    }
    impl Drop for Place {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    /// Run with a fake manager. `fails` names the commands that fail once.
    async fn go(
        place: &Place,
        recipe: &Recipe,
        is_on: bool,
        fails: &[&str],
    ) -> (Result<Prepared, Error>, Vec<String>) {
        let (ran, fails) = (RefCell::new(Vec::new()), RefCell::new(fails.to_vec()));
        let result = settle(
            &place.0,
            recipe,
            &place.0.join("lock"),
            is_on,
            async |argv: Argv| {
                let word = argv.concat();
                ran.borrow_mut().push(word.clone());
                let failed = fails.borrow().iter().position(|name| *name == word);
                if let Some(at) = failed {
                    fails.borrow_mut().remove(at);
                } else {
                    std::fs::create_dir_all(place.0.join(".venv")).unwrap();
                }
                Ok(ToolRun {
                    command: argv,
                    exit_code: i32::from(failed.is_some()),
                    err: "no such package".into(),
                    ..ToolRun::default()
                })
            },
        )
        .await;
        (result, ran.into_inner())
    }

    #[tokio::test]
    async fn only_a_changed_file_installs_again() {
        let place = Place::new("change");
        place.write("a");
        let recipe = place.recipe();
        let (first, ran) = go(&place, &recipe, true, &[]).await;
        assert!(first.unwrap().note().unwrap().contains("no environment"));
        assert_eq!(ran, ["install", "verify"]);
        assert!(matches!(check(&place.0, &recipe), Check::Same));

        // The same text with a new time installs nothing.
        let file = File::options()
            .write(true)
            .open(place.0.join("pyproject.toml"))
            .unwrap();
        file.set_modified(UNIX_EPOCH + Duration::from_secs(9))
            .unwrap();
        assert_eq!(go(&place, &recipe, true, &[]).await.1, [""; 0]);
        assert!(matches!(check(&place.0, &recipe), Check::Same));

        place.write("b2");
        let (again, ran) = go(&place, &recipe, true, &[]).await;
        assert!(
            again
                .unwrap()
                .note()
                .unwrap()
                .contains("pyproject.toml changed")
        );
        assert_eq!(ran, ["install", "verify"]);

        std::fs::write(place.0.join("uv.lock"), "").unwrap();
        let (locked, _) = go(&place, &recipe, true, &[]).await;
        assert!(locked.unwrap().note().unwrap().contains("uv.lock changed"));
    }

    #[tokio::test]
    async fn a_broken_environment_is_made_again() {
        let place = Place::new("repair");
        place.write("a");
        let (done, ran) = go(&place, &place.recipe(), true, &["verify"]).await;
        assert!(matches!(done, Ok(Prepared::Installed(_))));
        assert_eq!(ran, ["install", "verify", "repair", "verify"]);
    }

    #[tokio::test]
    async fn a_failed_install_is_an_error_only_without_an_environment() {
        let place = Place::new("fail");
        place.write("a");
        let recipe = place.recipe();
        let error = go(&place, &recipe, true, &["install"]).await.0.unwrap_err();
        let Error::Handler(fault) = error else {
            panic!("expected a fault")
        };
        assert!(fault.message.contains("no such package"));
        // The same files do not start it again at once.
        assert_eq!(go(&place, &recipe, true, &[]).await.1, [""; 0]);
        std::fs::create_dir(place.0.join(".venv")).unwrap();
        place.write("bb");
        let (stale, _) = go(&place, &recipe, true, &["install"]).await;
        assert!(matches!(stale, Ok(Prepared::Stale(text)) if text.contains("NOT updated")));
    }

    #[tokio::test]
    async fn the_setting_and_an_environment_of_the_person_install_nothing() {
        let place = Place::new("off");
        place.write("a");
        let mut recipe = place.recipe();
        let (off, ran) = go(&place, &recipe, false, &[]).await;
        assert!(matches!(off, Ok(Prepared::Stale(_))) && ran.is_empty());
        std::fs::create_dir(place.0.join(".venv")).unwrap();
        recipe.is_current = true;
        let (own, ran) = go(&place, &recipe, true, &[]).await;
        assert!(matches!(own, Ok(Prepared::Ready)) && ran.is_empty());
        assert!(matches!(check(&place.0, &recipe), Check::Same));
    }

    #[tokio::test]
    async fn many_callers_install_once() {
        let place = Place::new("many");
        place.write("a");
        let recipe = place.recipe();
        let installs = RefCell::new(0);
        let one = async || {
            settle(
                &place.0,
                &recipe,
                &place.0.join("lock"),
                true,
                async |argv: Argv| {
                    if argv == ["install"] {
                        *installs.borrow_mut() += 1;
                        tokio::time::sleep(Duration::from_millis(20)).await;
                        std::fs::create_dir_all(place.0.join(".venv")).unwrap();
                    }
                    Ok(ToolRun::default())
                },
            )
            .await
            .unwrap()
        };
        let all = tokio::join!(one(), one(), one(), one(), one(), one());
        let ready = [&all.0, &all.1, &all.2, &all.3, &all.4, &all.5]
            .iter()
            .filter(|done| ***done == Prepared::Ready)
            .count();
        assert_eq!((*installs.borrow(), ready), (1, 5));
    }

    /// Run it with `cargo test --release -p vis-lang ready_cost -- --ignored --nocapture`.
    #[test]
    #[ignore = "a measurement"]
    fn ready_cost() {
        let place = Place::new("cost");
        place.write(&"x".repeat(2_000_000));
        let recipe = place.recipe();
        std::fs::create_dir(place.0.join(".venv")).unwrap();
        if let Check::Changed(stamp, _) = check(&place.0, &recipe) {
            save(&recipe, &stamp);
        }
        let started = Instant::now();
        for _ in 0..1000 {
            assert!(matches!(check(&place.0, &recipe), Check::Same));
        }
        println!("{:?} for one ready project", started.elapsed() / 1000);
    }
}
