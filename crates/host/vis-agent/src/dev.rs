//! The dev track: build the newest `main` source on this computer with Cargo.
//!
//! The gateway source is a pinned shallow checkout in `install/src`; the
//! terminal client comes from the Vis repository in `install/tui-src`. Only the
//! fetched commit is in each checkout, so nothing else can be followed by
//! accident. A checkout with local changes is kept aside, never overwritten.
use crate::{
    install::{self, Choice, Staging},
    paths,
    track::{self, Stamp},
    ui::{Ctx, fail, fail1},
};
use std::io;
use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

const GATEWAY_REPO: &str = "https://github.com/Blockether/vis.git";
const VIS_REPO: &str = "https://github.com/Blockether/vis.git";
const BRANCH: &str = "main";

fn run(ctx: &Ctx, command: &mut Command, what: &str) -> io::Result<()> {
    let status = command.stdin(Stdio::null()).status().map_err(|error| {
        fail1(format!(
            "{what}: cannot start {}: {error}",
            command.get_program().to_string_lossy()
        ))
    })?;
    if status.success() {
        return Ok(());
    }
    ctx.warn(&format!("{what} failed ({status})"));
    Err(fail1(format!(
        "{what} failed; the installation is unchanged"
    )))
}

fn git(dir: &Path) -> Command {
    let mut command = Command::new("git");
    command.arg("-C").arg(dir);
    command
}

fn output(command: &mut Command) -> Option<String> {
    command
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .output()
        .ok()
        .filter(|output| output.status.success())
        .map(|output| String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

/// Fetch `branch` of `url` into `dir` and check out exactly that commit.
pub(crate) fn checkout(ctx: &Ctx, url: &str, dir: &Path) -> io::Result<String> {
    if dir.join(".git").is_dir() {
        let changes = output(git(dir).args(["status", "--porcelain", "--untracked-files=all"]));
        if changes.as_deref() != Some("") {
            let kept = dir.with_file_name(format!(
                "{}-kept-{}",
                dir.file_name()
                    .map(|name| name.to_string_lossy().into_owned())
                    .unwrap_or_default(),
                install::random_suffix()
            ));
            fs::rename(dir, &kept)?;
            ctx.say(&format!(
                "kept the changed source checkout as {}",
                kept.display()
            ));
        }
    } else if dir.exists() {
        return Err(fail1(format!(
            "{} exists and is not a Git checkout",
            dir.display()
        )));
    }
    if !dir.join(".git").is_dir() {
        fs::create_dir_all(dir)?;
        run(ctx, git(dir).args(["init", "-q"]), "git init")?;
    }
    ctx.say(&format!("fetching {BRANCH} from {url}"));
    run(
        ctx,
        git(dir).args(["fetch", "-q", "--depth", "1", "--", url, BRANCH]),
        "git fetch",
    )?;
    run(
        ctx,
        git(dir).args(["checkout", "-q", "--detach", "FETCH_HEAD"]),
        "git checkout",
    )?;
    let commit = output(git(dir).args(["rev-parse", "HEAD"]))
        .filter(|commit| track::commit_valid(commit))
        .ok_or_else(|| fail1("git did not name the fetched commit"))?;
    // Keep only the pinned commit: no branch or remote ref to follow.
    let _ = output(git(dir).args(["reflog", "expire", "--expire=now", "--all"]));
    Ok(commit)
}

fn cargo(ctx: &Ctx, dir: &Path, args: &[&str], what: &str) -> io::Result<()> {
    let mut command = Command::new("cargo");
    command
        .current_dir(dir)
        .arg("build")
        .arg("--release")
        .arg("--locked")
        .args(args);
    if let Some(jobs) = ctx.env.text("VIS_BUILD_JOBS") {
        command.arg("-j").arg(jobs);
    }
    command.env("CARGO_TARGET_DIR", dir.join("target"));
    run(ctx, &mut command, what)
}

fn require(tool: &str, hint: &str) -> io::Result<()> {
    let ok = Command::new(tool)
        .arg("--version")
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success());
    if ok {
        Ok(())
    } else {
        Err(fail(&[
            format!("the dev track needs '{tool}' on PATH"),
            hint.to_owned(),
        ]))
    }
}

fn instant() -> String {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|duration| duration.as_secs())
        .unwrap_or_default();
    format!("@{seconds}")
}

/// Build the gateway (and the terminal client) and install the result as a bundle.
pub(crate) fn install(ctx: &Ctx, choice: &Choice) -> io::Result<Stamp> {
    require("git", "Install Git.")?;
    require("cargo", "Install Rust with rustup: https://rustup.rs")?;
    let gateway_url = ctx
        .env
        .text("VIS_GATEWAY_REPO_URL")
        .unwrap_or_else(|| GATEWAY_REPO.to_owned());
    let source = ctx.layout.file("src");
    let commit = checkout(ctx, &gateway_url, &source)?;
    state_write(ctx, "ref", &commit)?;
    let mut features: Vec<&str> = vec!["-p", "vis-agent", "--bin", "vis-agent"];
    if choice.edition == paths::FULL {
        features.extend(["--features", "full"]);
    }
    ctx.say(&format!(
        "building vis-agent ({}) from {commit}; this can take several minutes",
        choice.edition
    ));
    cargo(ctx, &source, &features, "cargo build of the gateway")?;
    let built = source
        .join("target")
        .join("release")
        .join(paths::command_file());
    if !built.is_file() {
        return Err(fail1(format!("Cargo did not produce {}", built.display())));
    }
    let tui = if track::has_component(&choice.components, "tui") {
        Some(build_tui(ctx)?)
    } else {
        None
    };
    let _lock = install::Lock::take(&ctx.layout)?;
    let staging = Staging::new(&ctx.layout)?;
    let bundle = staging.path().join("bundle");
    fs::create_dir_all(&bundle)?;
    copy_resources(ctx, &bundle)?;
    stage_runtimes(ctx, &source, &bundle);
    stage_jail(ctx, &source, &bundle)?;
    check_jail(&source, &bundle)?;
    render_manual(ctx, &source, &bundle);
    install::replace_executable(&built, &bundle.join(paths::engine_file()))?;
    if let Some(tui) = tui {
        install::replace_executable(&tui, &bundle.join(paths::tui_file()))?;
    }
    let version = engine_version(&bundle).unwrap_or_else(|| "dev".to_owned());
    let stamp = Stamp {
        version,
        commit: commit.clone(),
        track: "dev".to_owned(),
        instant: instant(),
    };
    fs::write(bundle.join(paths::STAMP), format!("{}\n", stamp.line()))?;
    install::smoke(ctx, &bundle, &stamp.version)?;
    let tag = format!("dev-{}", commit.get(..12).unwrap_or(&commit));
    install::finish(ctx, staging, &stamp, choice, &tag)?;
    Ok(stamp)
}

/// The copy of the source runtime lock in `runtimes/` of a dev bundle.
const RUNTIME_PINS: &str = "runtimes.lock";

/// Build the runtime packages that the source locks. The bundle copied its
/// runtimes from the previous bundle, and they can be older than the lock.
/// When the previous bundle has the same lock, keep its packages. On a
/// failure the bundle keeps the copied packages.
fn stage_runtimes(ctx: &Ctx, source: &Path, bundle: &Path) {
    let lock = source.join("contract/engine/runtimes.lock");
    let script = source.join("bin/release");
    let (Ok(pins), true) = (fs::read_to_string(&lock), script.is_file()) else {
        return;
    };
    let runtimes = bundle.join("runtimes");
    if fs::read_to_string(runtimes.join(RUNTIME_PINS)).is_ok_and(|old| old == pins) {
        return;
    }
    if cfg!(windows) {
        ctx.warn("the dev build keeps the runtime packages of the previous bundle on Windows");
        return;
    }
    ctx.say("building the locked runtime packages");
    let home = bundle.join("runtimes.new");
    let _ = fs::remove_dir_all(&home);
    let mut command = Command::new(&script);
    command
        .current_dir(source)
        .arg("--stage-runtimes")
        .arg("--lock")
        .arg(&lock)
        .arg(&home);
    let done = run(ctx, &mut command, "the runtime packages").and_then(|()| {
        let staged = home.join("runtimes");
        fs::write(staged.join(RUNTIME_PINS), &pins)?;
        let _ = fs::remove_dir_all(&runtimes);
        fs::rename(&staged, &runtimes)
    });
    let _ = fs::remove_dir_all(&home);
    if let Err(error) = done {
        ctx.warn(&format!(
            "the dev build keeps the runtime packages of the previous bundle: {error}"
        ));
    }
}

/// The copy of the source jail pin in `vis-jail/` of a dev bundle.
const JAIL_PIN: &str = "pin.json";

/// Stage the jail that the source pins. The engine accepts only the library of
/// its pin, so a dev bundle with the jail of the previous bundle cannot start a
/// worker after a pin change. When the previous bundle has the same pin, keep
/// its jail. A failure stops the installation.
fn stage_jail(ctx: &Ctx, source: &Path, bundle: &Path) -> io::Result<()> {
    let pin = source.join("contract/engine/resources/vis-jail/release.json");
    let script = source.join("bin/release");
    let (Ok(text), true) = (fs::read_to_string(&pin), script.is_file()) else {
        return Ok(());
    };
    let jail = bundle.join("vis-jail");
    if fs::read_to_string(jail.join(JAIL_PIN)).is_ok_and(|old| old == text) {
        return Ok(());
    }
    if cfg!(windows) {
        ctx.warn("the dev build keeps the jail of the previous bundle on Windows");
        return Ok(());
    }
    ctx.say("staging the pinned jail");
    let work = bundle.join("vis-jail.new");
    let _ = fs::remove_dir_all(&work);
    let mut command = Command::new(&script);
    command.current_dir(source).arg("--stage-jail").arg(&work);
    let done = run(ctx, &mut command, "the jail").and_then(|()| {
        let staged = work.join("vis-jail");
        fs::write(staged.join(JAIL_PIN), &text)?;
        let _ = fs::remove_dir_all(&jail);
        fs::rename(&staged, &jail)
    });
    let _ = fs::remove_dir_all(&work);
    done
}

/// Refuse a bundle whose jail is not the one that the source pins. The engine
/// loads only the library of its pin; another jail stops every worker.
fn check_jail(source: &Path, bundle: &Path) -> io::Result<()> {
    let commit = |path: &Path| -> Option<String> {
        let text = fs::read_to_string(path).ok()?;
        let value: serde_json::Value = serde_json::from_str(&text).ok()?;
        value["commit"].as_str().map(str::to_owned)
    };
    let Some(pinned) = commit(&source.join("contract/engine/resources/vis-jail/release.json"))
    else {
        return Ok(());
    };
    let prebuilds = bundle.join("vis-jail/prebuilds");
    let mut found = false;
    for entry in fs::read_dir(&prebuilds).into_iter().flatten().flatten() {
        found = true;
        if commit(&entry.path().join("release.json")).as_deref() != Some(pinned.as_str()) {
            return Err(fail(&[
                format!(
                    "the dev bundle jail in {} is not the pinned jail {pinned}",
                    entry.path().display()
                ),
                "Installation unchanged.".to_owned(),
            ]));
        }
    }
    if found {
        Ok(())
    } else {
        Err(fail(&[
            "the dev bundle has no jail".to_owned(),
            "Installation unchanged.".to_owned(),
        ]))
    }
}

/// Render the manual of this source with the runtime manuals of the bundle.
/// The gateway serves it, and `apropos` and `doc` read its guides. On a
/// failure the bundle keeps the manual of the release bundle.
fn render_manual(ctx: &Ctx, source: &Path, bundle: &Path) {
    if !source.join("crates/xtask/Cargo.toml").is_file() {
        return;
    }
    let staged = bundle.join("vis-docs.new");
    let mut command = Command::new("cargo");
    command.current_dir(source).args(["run", "--locked", "-q"]);
    if let Some(jobs) = ctx.env.text("VIS_BUILD_JOBS") {
        command.arg("-j").arg(jobs);
    }
    command
        .args(["-p", "xtask", "--", "manual"])
        .arg(&staged)
        .arg("--packages")
        .arg(bundle.join("runtimes"))
        .env("CARGO_TARGET_DIR", source.join("target"));
    let done = run(ctx, &mut command, "the manual").and_then(|()| {
        let _ = fs::remove_dir_all(bundle.join("vis-docs"));
        fs::rename(&staged, bundle.join("vis-docs"))
    });
    if let Err(error) = done {
        let _ = fs::remove_dir_all(&staged);
        ctx.warn(&format!("the dev build has no new manual: {error}"));
    }
}

fn state_write(ctx: &Ctx, name: &str, value: &str) -> io::Result<()> {
    crate::state::write_atomic(&ctx.layout.file(name), format!("{value}\n").as_bytes())
}

fn engine_version(bundle: &Path) -> Option<String> {
    let text = output(Command::new(bundle.join(paths::engine_file())).arg("--version"))?;
    text.strip_prefix("vis-agent ").map(str::to_owned)
}

/// The Cargo workspace that builds the terminal client: the older
/// `apps/vis-tui` workspace, else the repository root that holds the crate.
fn tui_workspace(source: &Path) -> Option<PathBuf> {
    let own = source.join("apps").join("vis-tui");
    if own.join("Cargo.toml").is_file() {
        return Some(own);
    }
    (source.join("Cargo.toml").is_file() && own.join("crates/vis-tui/Cargo.toml").is_file())
        .then(|| source.to_owned())
}

/// Build the Rust terminal client from the Vis repository.
fn build_tui(ctx: &Ctx) -> io::Result<PathBuf> {
    let url = ctx
        .env
        .text("VIS_REPO_URL")
        .unwrap_or_else(|| VIS_REPO.to_owned());
    let source = ctx.layout.file("tui-src");
    let commit = checkout(ctx, &url, &source)?;
    let root = tui_workspace(&source).ok_or_else(|| {
        fail1(format!(
            "the Vis source at {commit} has no Rust terminal client"
        ))
    })?;
    ctx.say(&format!("building the terminal client from Vis {commit}"));
    cargo(
        ctx,
        &root,
        &["-p", "vis-tui"],
        "cargo build of the terminal client",
    )
    .map_err(|error| {
        fail(&[
            error.to_string(),
            "On Linux, the terminal client needs pkg-config and the ALSA headers (libasound2-dev)."
                .to_owned(),
            "Or install without it: vis-agent update --track dev --components none".to_owned(),
        ])
    })?;
    let built = root.join("target").join("release").join(paths::tui_file());
    if built.is_file() {
        Ok(built)
    } else {
        Err(fail1(format!("Cargo did not produce {}", built.display())))
    }
}

/// The sandbox and runtime resources come from the selected release bundle: a
/// source build does not stage them. Without one, the dev build runs without them.
fn copy_resources(ctx: &Ctx, bundle: &Path) -> io::Result<()> {
    let Some(selection) = crate::state::selection(&ctx.layout) else {
        ctx.warn("no release bundle is installed, so the dev build has no sandbox resources");
        return Ok(());
    };
    let from = ctx.layout.bundle(&selection.bundle);
    let skip = [
        paths::engine_file(),
        paths::tui_file(),
        paths::STAMP.to_owned(),
        paths::MANIFEST.to_owned(),
        install::CHOICE_FILE.to_owned(),
    ];
    for entry in fs::read_dir(&from)? {
        let entry = entry?;
        let name = entry.file_name().to_string_lossy().into_owned();
        if skip.contains(&name) {
            continue;
        }
        let target = bundle.join(&name);
        if entry.file_type()?.is_dir() {
            install::copy_tree(&entry.path(), &target)?;
        } else {
            fs::copy(entry.path(), &target)?;
        }
    }
    Ok(())
}

#[cfg(all(test, unix))]
mod runtime_tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    // A stand-in for `bin/release --stage-runtimes`: it stages one package
    // and counts its runs.
    const RELEASE: &str = r#"#!/bin/sh
set -eu
for home; do :; done
mkdir -p "$home/runtimes/demo/2.0.0"
echo '{}' > "$home/runtimes/demo/2.0.0/vis-runtime.json"
runs="$(dirname "$0")/runs"
echo x >> "$runs"
"#;

    #[test]
    fn a_dev_bundle_uses_the_runtimes_of_the_source_lock() {
        let dir = std::env::temp_dir().join(format!("vis-dev-runtimes-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        fs::create_dir_all(source.join("contract/engine")).unwrap();
        fs::create_dir_all(source.join("bin")).unwrap();
        fs::write(source.join("contract/engine/runtimes.lock"), "pins 2.0.0\n").unwrap();
        let release = source.join("bin/release");
        fs::write(&release, RELEASE).unwrap();
        fs::set_permissions(&release, fs::Permissions::from_mode(0o755)).unwrap();
        // The previous bundle gave an older package.
        fs::create_dir_all(bundle.join("runtimes/demo/1.0.0")).unwrap();
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis-micro",
        };
        stage_runtimes(&ctx, &source, &bundle);
        let versions = || {
            let mut names: Vec<_> = fs::read_dir(bundle.join("runtimes/demo"))
                .unwrap()
                .map(|entry| entry.unwrap().file_name().into_string().unwrap())
                .collect();
            names.sort();
            names
        };
        assert_eq!(versions(), ["2.0.0"]);
        assert_eq!(
            fs::read_to_string(bundle.join("runtimes").join(RUNTIME_PINS)).unwrap(),
            "pins 2.0.0\n"
        );
        // The same lock again keeps the packages and builds nothing.
        stage_runtimes(&ctx, &source, &bundle);
        assert_eq!(fs::read_to_string(source.join("bin/runs")).unwrap(), "x\n");
        assert!(!bundle.join("runtimes.new").exists());
        let _ = fs::remove_dir_all(&dir);
    }
}

#[cfg(all(test, unix))]
mod jail_tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    // A stand-in for `bin/release --stage-jail`.
    const RELEASE: &str = r#"#!/bin/sh
set -eu
for dir; do :; done
mkdir -p "$dir/vis-jail/prebuilds/host"
echo new > "$dir/vis-jail/prebuilds/host/lib"
echo x >> "$(dirname "$0")/runs"
"#;

    #[test]
    fn a_dev_bundle_uses_the_jail_of_the_source_pin() {
        let dir = std::env::temp_dir().join(format!("vis-dev-jail-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        fs::create_dir_all(source.join("contract/engine/resources/vis-jail")).unwrap();
        fs::create_dir_all(source.join("bin")).unwrap();
        fs::write(
            source.join("contract/engine/resources/vis-jail/release.json"),
            "{\"tag\":\"new\"}\n",
        )
        .unwrap();
        let release = source.join("bin/release");
        fs::write(&release, RELEASE).unwrap();
        fs::set_permissions(&release, fs::Permissions::from_mode(0o755)).unwrap();
        // The previous bundle gave an older jail.
        fs::create_dir_all(bundle.join("vis-jail/prebuilds/host")).unwrap();
        fs::write(bundle.join("vis-jail/prebuilds/host/lib"), "old\n").unwrap();
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis-micro",
        };
        stage_jail(&ctx, &source, &bundle).unwrap();
        let lib = bundle.join("vis-jail/prebuilds/host/lib");
        assert_eq!(fs::read_to_string(&lib).unwrap(), "new\n");
        // The same pin again keeps the jail and stages nothing.
        stage_jail(&ctx, &source, &bundle).unwrap();
        assert_eq!(fs::read_to_string(source.join("bin/runs")).unwrap(), "x\n");
        assert!(!bundle.join("vis-jail.new").exists());
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_dev_bundle_with_another_jail_is_refused() {
        let dir = std::env::temp_dir().join(format!("vis-dev-jail-check-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        let pin = source.join("contract/engine/resources/vis-jail/release.json");
        let built = bundle.join("vis-jail/prebuilds/host/release.json");
        fs::create_dir_all(pin.parent().unwrap()).unwrap();
        fs::create_dir_all(built.parent().unwrap()).unwrap();
        fs::write(&pin, r#"{"tag":"v2","commit":"new"}"#).unwrap();
        fs::write(&built, r#"{"tag":"v1","commit":"old"}"#).unwrap();
        assert!(check_jail(&source, &bundle).is_err());
        fs::write(&built, r#"{"tag":"v2","commit":"new"}"#).unwrap();
        check_jail(&source, &bundle).unwrap();
        let _ = fs::remove_dir_all(&dir);
    }
}

#[cfg(test)]
mod tui_tests {
    use super::*;

    #[test]
    fn the_terminal_client_builds_from_the_root_workspace() {
        let dir = std::env::temp_dir().join(format!("vis-dev-tui-{}", std::process::id()));
        let client = dir.join("apps/vis-tui/crates/vis-tui");
        fs::create_dir_all(&client).unwrap();
        fs::write(client.join("Cargo.toml"), "").unwrap();
        let none = tui_workspace(&dir);
        fs::write(dir.join("Cargo.toml"), "").unwrap();
        let root = tui_workspace(&dir);
        let _ = fs::remove_dir_all(&dir);
        assert_eq!((none, root), (None, Some(dir)));
    }
}
