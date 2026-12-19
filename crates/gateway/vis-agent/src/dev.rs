//! The dev track: build the newest `main` source on this computer with Cargo.
//!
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

/// A dev build trades size for build time: no LTO, parallel codegen, incremental.
/// Releases keep the size profile of `Cargo.toml`.
const FAST_RELEASE: [(&str, &str); 3] = [
    ("CARGO_PROFILE_RELEASE_LTO", "off"),
    ("CARGO_PROFILE_RELEASE_CODEGEN_UNITS", "16"),
    ("CARGO_PROFILE_RELEASE_INCREMENTAL", "true"),
];

fn cargo_command(dir: &Path, args: &[&str], jobs: Option<String>) -> Command {
    let mut command = Command::new("cargo");
    command
        .current_dir(dir)
        .arg("build")
        .arg("--release")
        .arg("--locked")
        .args(args);
    if let Some(jobs) = jobs {
        command.arg("-j").arg(jobs);
    }
    command.env("CARGO_TARGET_DIR", dir.join("target"));
    command.envs(FAST_RELEASE);
    command
}

fn cargo(ctx: &Ctx, dir: &Path, args: &[&str], what: &str) -> io::Result<()> {
    let mut command = cargo_command(dir, args, ctx.env.text("VIS_BUILD_JOBS"));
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

/// Build the gateway and install the result as a bundle.
pub(crate) fn install(ctx: &Ctx, choice: &Choice) -> io::Result<Stamp> {
    require("git", "Install Git.")?;
    require("cargo", "Install Rust with rustup: https://rustup.rs")?;
    let (engine, commit, source) = build_gateway(ctx, choice)?;
    assemble(ctx, choice, engine, &source, &commit)
}

/// Build the selected gateway's Companion on the first local web launch.
pub(crate) fn prepare_web(ctx: &Ctx, selection: &track::Selection) -> io::Result<()> {
    let bundle = ctx.layout.bundle(&selection.bundle);
    let web = bundle.join("vis-web-dev");
    if web.join("index.html").is_file() {
        return Ok(());
    }
    let _lock = install::Lock::take(&ctx.layout)?;
    if web.join("index.html").is_file() {
        return Ok(());
    }
    let staging = Staging::new(&ctx.layout)?;
    build_web(ctx, staging.path(), &selection.stamp.commit, &web)
}

/// Build the Companion web app of `commit` in `work` and move it to `web`.
fn build_web(ctx: &Ctx, work: &Path, commit: &str, web: &Path) -> io::Result<()> {
    let checkout = work.join("source");
    ctx.say(&format!("building the Companion web app from Vis {commit}"));
    checkout_web(ctx, &checkout, commit)?;
    let app = checkout.join("apps/vis-companion");
    let npm = if cfg!(windows) { "npm.cmd" } else { "npm" };
    run(
        ctx,
        Command::new(npm).current_dir(&app).arg("ci"),
        "install Companion dependencies",
    )?;
    run(
        ctx,
        Command::new(npm)
            .current_dir(&app)
            .args(["run", "build:web"]),
        "build Companion web app",
    )?;
    let dist = app.join("dist-web");
    if !dist.join("index.html").is_file() {
        return Err(fail1("Companion build produced no index.html"));
    }
    fs::rename(dist, web)
}

fn checkout_web(ctx: &Ctx, checkout: &Path, commit: &str) -> io::Result<()> {
    run(
        ctx,
        Command::new("git")
            .args(["clone", "--quiet", "--no-checkout"])
            .arg(ctx.layout.file("src"))
            .arg(checkout),
        "clone Companion source",
    )?;
    // After rollback the shallow source checkout may only hold a newer commit.
    if output(git(checkout).args(["rev-parse", "--verify", &format!("{commit}^{{commit}}")]))
        .is_none()
    {
        let url = ctx
            .env
            .text("VIS_GATEWAY_REPO_URL")
            .unwrap_or_else(|| GATEWAY_REPO.to_owned());
        run(
            ctx,
            git(checkout).args(["fetch", "--quiet", "--depth", "1", "--", &url, commit]),
            "fetch Companion revision",
        )?;
    }
    run(
        ctx,
        git(checkout).args(["checkout", "--quiet", "--detach", commit]),
        "check out Companion source",
    )
}

fn assemble(
    ctx: &Ctx,
    choice: &Choice,
    engine: PathBuf,
    source: &Path,
    commit: &str,
) -> io::Result<Stamp> {
    let _lock = install::Lock::take(&ctx.layout)?;
    let staging = Staging::new(&ctx.layout)?;
    let bundle = staging.path().join("bundle");
    fs::create_dir_all(&bundle)?;
    // A new gateway gets the web app of its own commit, never the old bundle's.
    let web = track::has_component(&choice.components, "web");
    copy_resources(ctx, &bundle, web)?;
    stage_jail(ctx, source, &bundle);
    stage_runtimes(ctx, source, &bundle)?;
    render_manual(ctx, source, &bundle);
    if web {
        build_web(ctx, staging.path(), commit, &bundle.join("vis-web-dev"))?;
    }
    install::replace_executable(&engine, &bundle.join(paths::engine_file()))?;
    let version = engine_version(&bundle).unwrap_or_else(|| "dev".to_owned());
    let stamp = Stamp {
        version,
        commit: commit.to_owned(),
        track: "dev".to_owned(),
        instant: instant(),
    };
    fs::write(bundle.join(paths::STAMP), format!("{}\n", stamp.line()))?;
    install::smoke(ctx, &bundle, &stamp.version)?;
    let tag = format!("dev-{}", commit.get(..12).unwrap_or(commit));
    install::finish(ctx, staging, &stamp, choice, &tag)?;
    Ok(stamp)
}

fn build_gateway(ctx: &Ctx, choice: &Choice) -> io::Result<(PathBuf, String, PathBuf)> {
    let gateway_url = ctx
        .env
        .text("VIS_GATEWAY_REPO_URL")
        .unwrap_or_else(|| GATEWAY_REPO.to_owned());
    let source = ctx.layout.file("src");
    let commit = checkout(ctx, &gateway_url, &source)?;
    state_write(ctx, "ref", &commit)?;
    let features = ["-p", "vis-agent", "--bin", "vis-agent"];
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
    Ok((built, commit, source))
}

/// The jail pin of the source. Its `tag` names the jail release that the code loads.
const JAIL_PIN: &str = "contract/engine/resources/vis-jail/release.json";

/// The jail release tag in `vis-jail/` of a bundle, or None.
fn staged_jail_tag(jail: &Path) -> Option<String> {
    let prebuilds = fs::read_dir(jail.join("prebuilds")).ok()?;
    prebuilds.flatten().find_map(|entry| {
        let text = fs::read_to_string(entry.path().join("release.json")).ok()?;
        let row: serde_json::Value = serde_json::from_str(&text).ok()?;
        row.get("tag")?.as_str().map(str::to_owned)
    })
}

/// Stage the jail release that the source pins. The bundle copied its jail
/// from the previous bundle, and it can be older than the pin: the gateway then
/// refuses to load packages. When the tags match, keep the copied jail.
fn stage_jail(ctx: &Ctx, source: &Path, bundle: &Path) {
    let script = source.join("tools/release/release");
    let Some(pin) = fs::read_to_string(source.join(JAIL_PIN))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok())
        .and_then(|row| row.get("tag")?.as_str().map(str::to_owned))
    else {
        return;
    };
    let jail = bundle.join("vis-jail");
    if !script.is_file() || staged_jail_tag(&jail).as_deref() == Some(pin.as_str()) {
        return;
    }
    if cfg!(windows) {
        ctx.warn("the dev build keeps the jail of the previous bundle on Windows");
        return;
    }
    ctx.say(&format!("staging the pinned jail {pin}"));
    let work = bundle.join("vis-jail.new");
    let _ = fs::remove_dir_all(&work);
    let mut command = Command::new(&script);
    command.current_dir(source).arg("--stage-jail").arg(&work);
    let done = run(ctx, &mut command, "the jail").and_then(|()| {
        let _ = fs::remove_dir_all(&jail);
        fs::rename(work.join("vis-jail"), &jail)
    });
    let _ = fs::remove_dir_all(&work);
    if let Err(error) = done {
        ctx.warn(&format!(
            "the dev build keeps the jail of the previous bundle: {error}"
        ));
    }
}

/// A reuse marker only for bundles fully described by the remote pins.
const RUNTIME_PINS: &str = "runtimes.lock";

fn has_local_runtimes(source: &Path) -> bool {
    fs::read_dir(source.join("crates/gateway")).is_ok_and(|mut crates| {
        crates.any(|entry| entry.is_ok_and(|entry| entry.path().join("build-package").is_file()))
    })
}

/// `--stage-runtimes` needs Unix file locks. Stage the workspace packages
/// through the same cache as releases and keep the copied external packages.
fn stage_windows_runtimes(ctx: &Ctx, source: &Path, runtimes: &Path) -> io::Result<()> {
    ctx.warn("the dev build keeps the previous bundle's external runtimes on Windows");
    if !has_local_runtimes(source) {
        return Ok(());
    }
    let platform = match std::env::consts::ARCH {
        "x86_64" => "windows-x64",
        "aarch64" => "windows-arm64",
        _ => return Err(fail1("unsupported Windows runtime architecture")),
    };
    let interpreter = ["python3", "python", "py"]
        .into_iter()
        .find(|name| output(Command::new(name).args(["-I", "--version"])).is_some())
        .ok_or_else(|| fail1("Install Python 3 to build workspace runtimes."))?;
    ctx.say("staging workspace runtimes");
    let mut command = Command::new(interpreter);
    command
        .current_dir(source)
        .args([
            "-I",
            "-B",
            "tools/release/release",
            "--stage-workspace",
            platform,
        ])
        .arg(runtimes);
    run(ctx, &mut command, "the workspace runtime packages")?;
    let marker = runtimes.join(RUNTIME_PINS);
    if marker.is_file() {
        fs::remove_file(marker)?;
    }
    Ok(())
}

/// Let tools/release/release check its per-package cache when the lock cannot describe
/// all inputs. A failure stops the update before selecting the new bundle.
fn stage_runtimes(ctx: &Ctx, source: &Path, bundle: &Path) -> io::Result<()> {
    let lock = source.join("contract/engine/runtimes.lock");
    let script = source.join("tools/release/release");
    let (Ok(pins), true) = (fs::read_to_string(&lock), script.is_file()) else {
        return Ok(());
    };
    let runtimes = bundle.join("runtimes");
    let local = has_local_runtimes(source);
    if !local && fs::read_to_string(runtimes.join(RUNTIME_PINS)).is_ok_and(|old| old == pins) {
        return Ok(());
    }
    if cfg!(windows) {
        return stage_windows_runtimes(ctx, source, &runtimes);
    }
    ctx.say("staging the runtime packages");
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
        if !local {
            fs::write(staged.join(RUNTIME_PINS), &pins)?;
        }
        let _ = fs::remove_dir_all(&runtimes);
        fs::rename(&staged, &runtimes)
    });
    let _ = fs::remove_dir_all(&home);
    done
}

/// Render the manual of this source with the runtime manuals of the bundle.
/// The gateway serves it, and `apropos` and `doc` read its guides. On a
/// failure the bundle keeps the manual of the release bundle.
fn render_manual(ctx: &Ctx, source: &Path, bundle: &Path) {
    if !source.join("crates/tools/vis-dev/Cargo.toml").is_file() {
        return;
    }
    let staged = bundle.join("vis-docs.new");
    let mut command = Command::new("cargo");
    command.current_dir(source).args(["run", "-q"]);
    if let Some(jobs) = ctx.env.text("VIS_BUILD_JOBS") {
        command.arg("-j").arg(jobs);
    }
    command
        .args(["--bin", "vis-manual", "--"])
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

/// The sandbox and runtime resources come from the selected release bundle: a
/// source build does not stage them. Without one, the dev build runs without them.
/// `web` leaves out the web app, which the dev build makes itself.
fn copy_resources(ctx: &Ctx, bundle: &Path, web: bool) -> io::Result<()> {
    let Some(selection) = crate::state::selection(&ctx.layout) else {
        ctx.warn("no release bundle is installed, so the dev build has no sandbox resources");
        return Ok(());
    };
    let from = ctx.layout.bundle(&selection.bundle);
    let skip = [
        paths::engine_file(),
        paths::exe("vis-tui"),
        paths::STAMP.to_owned(),
        paths::MANIFEST.to_owned(),
        install::CHOICE_FILE.to_owned(),
        "vis-web-dev".to_owned(),
    ];
    for entry in fs::read_dir(&from)? {
        let entry = entry?;
        let name = entry.file_name().to_string_lossy().into_owned();
        if skip.contains(&name) || (web && name == "vis-web") {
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

#[cfg(test)]
mod windows_runtime_tests {
    use super::*;

    #[test]
    fn windows_runs_the_workspace_stager_and_clears_the_pin_marker() {
        let dir = std::env::temp_dir().join(format!("vis-dev-windows-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis",
        };
        let source = dir.join("source");
        let local = source.join("crates/gateway/example");
        let runtimes = dir.join("bundle/runtimes");
        fs::create_dir_all(local.join("sdk/src")).unwrap();
        fs::create_dir_all(runtimes.join("example/1.0.0")).unwrap();
        fs::create_dir_all(runtimes.join("other/1.0.0")).unwrap();
        fs::write(runtimes.join(RUNTIME_PINS), "old pins").unwrap();
        fs::write(local.join("build-package"), "").unwrap();
        fs::create_dir_all(source.join("tools/release")).unwrap();
        fs::write(
            source.join("tools/release/release"),
            r#"import sys
from pathlib import Path
assert sys.argv[1] == '--stage-workspace'
assert sys.argv[2] in ('windows-arm64', 'windows-x64')
(Path(sys.argv[3]) / 'staged').touch()
"#,
        )
        .unwrap();
        stage_windows_runtimes(&ctx, &source, &runtimes).unwrap();
        assert!(runtimes.join("staged").exists());
        assert!(runtimes.join("other/1.0.0").is_dir());
        assert!(!runtimes.join(RUNTIME_PINS).exists());
        let _ = fs::remove_dir_all(&dir);
    }
}

#[cfg(all(test, unix))]
mod runtime_tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    // A stand-in for `tools/release/release --stage-runtimes`: it stages one package
    // and counts its runs.
    const RELEASE: &str = r#"#!/bin/sh
set -eu
for home; do :; done
mkdir -p "$home/runtimes/demo/2.0.0"
echo '{}' > "$home/runtimes/demo/2.0.0/vis-runtime.json"
local=crates/gateway/vis-demo-runtime
if test -f "$local/build-package"; then
    cp "$local/source" "$home/runtimes/demo/2.0.0/source"
fi
runs="$(dirname "$0")/runs"
echo x >> "$runs"
"#;

    #[test]
    fn a_dev_bundle_uses_the_runtimes_of_the_source_lock() {
        let dir = std::env::temp_dir().join(format!("vis-dev-runtimes-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        fs::create_dir_all(source.join("contract/engine")).unwrap();
        fs::create_dir_all(source.join("tools/release")).unwrap();
        fs::write(source.join("contract/engine/runtimes.lock"), "pins 2.0.0\n").unwrap();
        let release = source.join("tools/release/release");
        fs::write(&release, RELEASE).unwrap();
        fs::set_permissions(&release, fs::Permissions::from_mode(0o755)).unwrap();
        // The previous bundle gave an older package.
        fs::create_dir_all(bundle.join("runtimes/demo/1.0.0")).unwrap();
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis",
        };
        stage_runtimes(&ctx, &source, &bundle).unwrap();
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
        stage_runtimes(&ctx, &source, &bundle).unwrap();
        assert_eq!(
            fs::read_to_string(source.join("tools/release/runs")).unwrap(),
            "x\n"
        );

        // Local sources can change without changing the remote pins.
        let local = source.join("crates/gateway/vis-demo-runtime");
        fs::create_dir_all(&local).unwrap();
        fs::write(local.join("build-package"), "").unwrap();
        for content in ["first", "second"] {
            fs::write(local.join("source"), content).unwrap();
            stage_runtimes(&ctx, &source, &bundle).unwrap();
            let staged = bundle.join("runtimes/demo/2.0.0/source");
            assert_eq!(fs::read_to_string(staged).unwrap(), content);
        }
        fs::remove_dir_all(local).unwrap();
        stage_runtimes(&ctx, &source, &bundle).unwrap();
        assert!(!bundle.join("runtimes/demo/2.0.0/source").exists());
        assert!(!bundle.join("runtimes.new").exists());
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_failed_runtime_build_stops_the_update() {
        let dir =
            std::env::temp_dir().join(format!("vis-dev-runtime-failure-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        fs::create_dir_all(source.join("contract/engine")).unwrap();
        fs::create_dir_all(source.join("tools/release")).unwrap();
        fs::write(source.join("contract/engine/runtimes.lock"), "new pins\n").unwrap();
        let release = source.join("tools/release/release");
        fs::write(&release, format!("{RELEASE}\nexit 1\n")).unwrap();
        fs::set_permissions(&release, fs::Permissions::from_mode(0o755)).unwrap();
        let runtimes = bundle.join("runtimes");
        fs::create_dir_all(&runtimes).unwrap();
        fs::write(runtimes.join(RUNTIME_PINS), "old pins\n").unwrap();
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis",
        };
        assert!(stage_runtimes(&ctx, &source, &bundle).is_err());
        assert_eq!(
            fs::read_to_string(runtimes.join(RUNTIME_PINS)).unwrap(),
            "old pins\n"
        );
        assert!(!bundle.join("runtimes.new").exists());
        let _ = fs::remove_dir_all(&dir);
    }
}

#[cfg(all(test, unix))]
mod jail_tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    // A stand-in for `tools/release/release --stage-jail DEST`: it stages the v2 jail.
    const RELEASE: &str = r#"#!/bin/sh
set -eu
for dest; do :; done
mkdir -p "$dest/vis-jail/prebuilds/host"
echo '{"tag": "v2"}' > "$dest/vis-jail/prebuilds/host/release.json"
echo x >> "$(dirname "$0")/runs"
"#;

    #[test]
    fn a_dev_bundle_carries_the_jail_that_the_source_pins() {
        // User report: a dev bundle kept the older jail of the release bundle,
        // and no extension loaded.
        let dir = std::env::temp_dir().join(format!("vis-dev-jail-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let (source, bundle) = (dir.join("source"), dir.join("bundle"));
        fs::create_dir_all(source.join("contract/engine/resources/vis-jail")).unwrap();
        fs::create_dir_all(source.join("tools/release")).unwrap();
        fs::write(source.join(JAIL_PIN), r#"{"tag": "v2"}"#).unwrap();
        let release = source.join("tools/release/release");
        fs::write(&release, RELEASE).unwrap();
        fs::set_permissions(&release, fs::Permissions::from_mode(0o755)).unwrap();
        // The previous bundle gave an older jail.
        fs::create_dir_all(bundle.join("vis-jail/prebuilds/host")).unwrap();
        fs::write(
            bundle.join("vis-jail/prebuilds/host/release.json"),
            r#"{"tag": "v1"}"#,
        )
        .unwrap();
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis",
        };
        stage_jail(&ctx, &source, &bundle);
        let tag = staged_jail_tag(&bundle.join("vis-jail"));
        // The same pin again keeps the jail and stages nothing.
        stage_jail(&ctx, &source, &bundle);
        let runs = fs::read_to_string(source.join("tools/release/runs")).unwrap();
        let leftover = bundle.join("vis-jail.new").exists();
        let _ = fs::remove_dir_all(&dir);
        assert_eq!(tag.as_deref(), Some("v2"));
        assert_eq!(runs, "x\n");
        assert!(!leftover);
    }
}

#[cfg(test)]
mod web_tests {
    use super::*;

    #[test]
    fn a_dev_bundle_with_the_web_app_does_not_copy_the_old_one() {
        // User report: a new dev bundle served the web app of the old bundle.
        let dir = std::env::temp_dir().join(format!("vis-dev-web-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: crate::paths::Layout::at(dir.join("home")),
            edition: "vis",
        };
        let old = ctx.layout.bundle("dev-48d802b30baa");
        for name in ["vis-web", "vis-web-dev", "vis-jail"] {
            fs::create_dir_all(old.join(name)).unwrap();
            fs::write(old.join(name).join("index.html"), "old").unwrap();
        }
        let selection = track::Selection {
            stamp: Stamp::parse("0.1.0 48d802b30baa dev @1").unwrap(),
            bundle: "dev-48d802b30baa".to_owned(),
            rollback: None,
        };
        fs::create_dir_all(dir.join("home")).unwrap();
        fs::write(ctx.layout.file(crate::state::SELECTED), selection.line()).unwrap();
        let copied = |web| {
            let bundle = dir.join(format!("bundle-{web}"));
            fs::create_dir_all(&bundle).unwrap();
            copy_resources(&ctx, &bundle, web).unwrap();
            let mut names: Vec<_> = fs::read_dir(&bundle)
                .unwrap()
                .map(|entry| entry.unwrap().file_name().into_string().unwrap())
                .collect();
            names.sort();
            names
        };
        let (with_web, without_web) = (copied(true), copied(false));
        let _ = fs::remove_dir_all(&dir);
        assert_eq!(with_web, ["vis-jail"]);
        assert_eq!(without_web, ["vis-jail", "vis-web"]);
    }
}

#[cfg(test)]
mod build_tests {
    use super::*;

    #[test]
    fn a_dev_build_skips_lto_and_builds_in_parallel() {
        let command = cargo_command(Path::new("/src"), &["-p", "vis-agent"], None);
        let envs: Vec<_> = command
            .get_envs()
            .filter_map(|(key, value)| Some((key.to_str()?, value?.to_str()?)))
            .collect();
        for pair in FAST_RELEASE {
            assert!(envs.contains(&pair), "{pair:?} missing in {envs:?}");
        }
    }
}
