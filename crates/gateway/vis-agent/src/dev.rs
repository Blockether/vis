//! The dev track: build the newest `main` source on this computer with Cargo.
//!
//! The gateway source is a pinned shallow checkout in `install/src`; the
//! terminal client comes from the Vis repository in `install/tui-src`. Only the
//! fetched commit is in each checkout, so nothing else can be followed by
//! accident. A checkout with local changes is kept aside, never overwritten.
use crate::{
    install::{self, Choice, Staging},
    parts, paths,
    track::{self, Part, Stamp},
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

/// Build the gateway (and the terminal client) and install the result as a bundle.
pub(crate) fn install(ctx: &Ctx, choice: &Choice) -> io::Result<Stamp> {
    require("git", "Install Git.")?;
    require("cargo", "Install Rust with rustup: https://rustup.rs")?;
    let wants_tui = track::has_component(&choice.components, "tui");
    if choice.only == Some(Part::Tui) && !wants_tui {
        return Err(fail(&[
            "--only tui builds the terminal client, which is not selected".to_owned(),
            "Add it: vis-agent update dev --only tui --components tui,web".to_owned(),
        ]));
    }
    // Check the build that `--only` keeps before anything is fetched or built.
    let kept = choice
        .only
        .map(|part| kept_build(ctx, part, wants_tui))
        .transpose()?;
    let (engine, commit, source, gateway) = match &kept {
        Some(kept) if choice.only == Some(Part::Tui) => (
            kept.bundle.join(paths::engine_file()),
            kept.stamp.commit.clone(),
            None,
            kept.other.clone(),
        ),
        _ => {
            let other = kept.as_ref().and_then(|kept| kept.other.as_ref());
            let (built, commit, source, protocol) = build_gateway(ctx, choice, other)?;
            let gateway = protocol.map(|protocol| parts::Built {
                commit: commit.clone(),
                protocol,
            });
            (built, commit, Some(source), gateway)
        }
    };
    let (tui, tui_part) = terminal_client(ctx, choice, wants_tui, kept.as_ref(), gateway.as_ref())?;
    let build = Build {
        engine,
        tui,
        gateway,
        tui_part,
        source,
    };
    assemble(ctx, choice, &build, &commit)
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

/// The executables and the part records of a dev build.
struct Build {
    engine: PathBuf,
    tui: Option<PathBuf>,
    gateway: Option<parts::Built>,
    tui_part: Option<parts::Built>,
    /// The gateway source; None when the gateway comes from the installed build.
    source: Option<PathBuf>,
}

/// The terminal client of the bundle: none, the one `--only gateway` keeps,
/// or a new build checked against the gateway that `--only tui` keeps.
fn terminal_client(
    ctx: &Ctx,
    choice: &Choice,
    wants_tui: bool,
    kept: Option<&Kept>,
    gateway: Option<&parts::Built>,
) -> io::Result<(Option<PathBuf>, Option<parts::Built>)> {
    if !wants_tui {
        return Ok((None, None));
    }
    if let Some(kept) = kept.filter(|_| choice.only == Some(Part::Gateway)) {
        let file = kept
            .other
            .as_ref()
            .map(|_| kept.bundle.join(paths::tui_file()));
        return Ok((file, kept.other.clone()));
    }
    let checked = choice.only == Some(Part::Tui);
    let (built, part) = build_tui(ctx, checked, gateway.map(|gateway| gateway.protocol))?;
    Ok((Some(built), part))
}

/// Stage, check and select the bundle of a dev build.
fn assemble(ctx: &Ctx, choice: &Choice, build: &Build, commit: &str) -> io::Result<Stamp> {
    let _lock = install::Lock::take(&ctx.layout)?;
    let staging = Staging::new(&ctx.layout)?;
    let bundle = staging.path().join("bundle");
    fs::create_dir_all(&bundle)?;
    // A new gateway gets the web app of its own commit, never the old bundle's.
    let web = build.source.is_some() && track::has_component(&choice.components, "web");
    copy_resources(ctx, &bundle, web)?;
    // A kept gateway keeps the jail, the runtime packages and the manual of its bundle.
    if let Some(source) = &build.source {
        stage_jail(ctx, source, &bundle);
        stage_runtimes(ctx, source, &bundle)?;
        render_manual(ctx, source, &bundle);
    }
    if web {
        build_web(ctx, staging.path(), commit, &bundle.join("vis-web-dev"))?;
    }
    install::replace_executable(&build.engine, &bundle.join(paths::engine_file()))?;
    if let Some(tui) = &build.tui {
        install::replace_executable(tui, &bundle.join(paths::tui_file()))?;
    }
    parts::write(&bundle, build.gateway.as_ref(), build.tui_part.as_ref())?;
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

/// The installed dev build that `update --only part` keeps, with the record of
/// the part it does not build.
struct Kept {
    bundle: PathBuf,
    stamp: Stamp,
    /// The kept part. None when the terminal client is kept but not installed.
    other: Option<parts::Built>,
}

fn kept_build(ctx: &Ctx, part: Part, wants_tui: bool) -> io::Result<Kept> {
    let again = "Build both parts once: vis-agent update dev".to_owned();
    let selection = crate::state::selection(&ctx.layout)
        .filter(|selection| selection.stamp.track == "dev")
        .ok_or_else(|| {
            fail(&[
                format!("--only {} needs an installed dev build", part.name()),
                again.clone(),
            ])
        })?;
    let bundle = ctx.layout.bundle(&selection.bundle);
    let (other, file) = match part {
        Part::Gateway => (Part::Tui, paths::tui_file()),
        Part::Tui => (Part::Gateway, paths::engine_file()),
    };
    if other == Part::Tui && !(wants_tui && bundle.join(&file).is_file()) {
        if wants_tui {
            ctx.warn("the installed dev build has no terminal client to keep");
        }
        return Ok(Kept {
            bundle,
            stamp: selection.stamp,
            other: None,
        });
    }
    let built = parts::read(&bundle, other).filter(|_| bundle.join(&file).is_file());
    let Some(built) = built else {
        return Err(fail(&[
            format!(
                "the installed dev build does not record its {}, so --only cannot keep it",
                other.name()
            ),
            again,
        ]));
    };
    ctx.say(&format!(
        "keeping the {} of {}",
        other.name(),
        built.commit.get(..12).unwrap_or(&built.commit)
    ));
    Ok(Kept {
        bundle,
        stamp: selection.stamp,
        other: Some(built),
    })
}

/// Build the gateway of the newest source. With `kept_tui`, stop before Cargo
/// when that terminal client could not talk to it.
fn build_gateway(
    ctx: &Ctx,
    choice: &Choice,
    kept_tui: Option<&parts::Built>,
) -> io::Result<(PathBuf, String, PathBuf, Option<track::Protocol>)> {
    let gateway_url = ctx
        .env
        .text("VIS_GATEWAY_REPO_URL")
        .unwrap_or_else(|| GATEWAY_REPO.to_owned());
    let source = ctx.layout.file("src");
    let commit = checkout(ctx, &gateway_url, &source)?;
    let protocol = parts::from_source(&source, Part::Gateway);
    if let Some(tui) = kept_tui {
        parts::check(protocol, Some(tui.protocol))?;
    }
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
    Ok((built, commit, source, protocol))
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

/// The Cargo workspace that builds the terminal client: the older
/// `apps/vis-tui` Cargo workspace, else the repository root that holds the crate.
fn tui_workspace(source: &Path) -> Option<PathBuf> {
    let own = source.join("apps").join("vis-tui");
    if own.join("Cargo.toml").is_file() {
        return Some(own);
    }
    (source.join("Cargo.toml").is_file() && own.join("crates/vis-tui/Cargo.toml").is_file())
        .then(|| source.to_owned())
}

/// Build the Rust terminal client from the Vis repository. With `checked`,
/// stop before Cargo when the client could not talk to the kept `gateway`.
fn build_tui(
    ctx: &Ctx,
    checked: bool,
    gateway: Option<track::Protocol>,
) -> io::Result<(PathBuf, Option<parts::Built>)> {
    let url = ctx
        .env
        .text("VIS_REPO_URL")
        .unwrap_or_else(|| VIS_REPO.to_owned());
    let source = ctx.layout.file("tui-src");
    let commit = checkout(ctx, &url, &source)?;
    let protocol = parts::from_source(&source, Part::Tui);
    if checked {
        parts::check(gateway, protocol)?;
    }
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
            "Or install without it: vis-agent update dev --components none".to_owned(),
        ])
    })?;
    let built = root.join("target").join("release").join(paths::tui_file());
    if !built.is_file() {
        return Err(fail1(format!("Cargo did not produce {}", built.display())));
    }
    let part = protocol.map(|protocol| parts::Built { commit, protocol });
    Ok((built, part))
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
        paths::tui_file(),
        paths::STAMP.to_owned(),
        paths::MANIFEST.to_owned(),
        install::CHOICE_FILE.to_owned(),
        parts::FILE.to_owned(),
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

    #[test]
    fn a_dev_build_skips_lto_and_builds_in_parallel() {
        let command = cargo_command(Path::new("/src"), &["-p", "vis-tui"], None);
        let envs: Vec<_> = command
            .get_envs()
            .filter_map(|(key, value)| Some((key.to_str()?, value?.to_str()?)))
            .collect();
        for pair in FAST_RELEASE {
            assert!(envs.contains(&pair), "{pair:?} missing in {envs:?}");
        }
    }
}
