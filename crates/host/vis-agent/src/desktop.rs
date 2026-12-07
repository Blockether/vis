//! The Companion desktop app: `vis-agent desktop` and the `desktop` component.
//!
//! The app comes from the Vis releases (`VIS_DESKTOP_REPO_SLUG`, default
//! `Blockether/vis`), not from the gateway archive. Each asset
//! `vis-companion-<version>-<platform>.<ext>` must match the `SHA256SUMS` of its
//! release. The app is unpacked into `$VIS_HOME/install/desktop/[beta/|dev/]<platform>/<version>`,
//! and `current` in that folder names the selected version.
use crate::{
    cli::Parsed,
    install::random_suffix,
    paths::{self, Env, Layout},
    source::Source,
    state,
    sums::{self, Sums},
    track::{self, Track},
    ui::{Ctx, fail, fail1},
};
use std::{
    ffi::OsStr,
    fs, io,
    path::{Path, PathBuf},
    process::{Command, ExitCode, Stdio},
};

/// The bundle identifiers of the desktop app: release and beta share one, dev has its own.
pub(crate) const BUNDLE_ID: &str = "com.blockether.viscompanion.desktop";

pub(crate) const HELP: &str = "\
Usage: vis-agent desktop [--track release|beta|dev] [--update] [--debug]
                         [--no-gateway | --gateway HOST [--gateway-token TOKEN]]

Open the Companion desktop app of your track. --track overrides it for this launch.
  release  Download the stable app once. --update checks for a newer release.
  beta     Download the newest published beta once, apart from the stable app.
  dev      Build the Vis source of the dev track (apps/vis-companion) at each launch.
The app comes from the Vis releases and must match their SHA256SUMS. vis-agent
update refreshes an installed app of the same track.
Supports macOS (dmg), Linux x64 and arm64 (AppImage) and Windows x64 (msi).
Files live in $VIS_HOME/install/desktop. The app needs no administrator access.
On macOS the app is also copied to /Applications when you can write there.
VIS_APPLICATIONS_DIR selects another folder; an empty value turns the copy off.
The command starts the local gateway when none runs, and keeps it up while the
app runs. --no-gateway, --gateway HOST or VIS_GATEWAY_URL opens the app alone.
--debug, --verbose or -v prints the debug logs of the engine that keeps the
gateway up. Only one desktop runs at a time on macOS and Linux: another version
that is still open is closed first.
";

/// The desktop asset of this computer for one track.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Platform {
    /// The platform part of the asset name, for example `linux-x64`.
    pub(crate) name: &'static str,
    pub(crate) extension: &'static str,
    /// The program in the installed version folder.
    pub(crate) executable: &'static str,
}

const MAC_APP: &str = "Vis.app/Contents/MacOS/pake-vis";
const APPIMAGE: &str = "Vis.AppImage";
const WINDOWS_APP: &str = "Vis/pake-vis.exe";

/// Released macOS apps are universal; only dev builds are per architecture.
pub(crate) fn platform(track: Track) -> Option<Platform> {
    let mac = |name| Platform {
        name,
        extension: "dmg",
        executable: MAC_APP,
    };
    let linux = |name| Platform {
        name,
        extension: "AppImage",
        executable: APPIMAGE,
    };
    let dev = track == Track::Dev;
    match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", "aarch64") if dev => Some(mac("macos-arm64")),
        ("macos", "x86_64") if dev => Some(mac("macos-x64")),
        ("macos", _) => Some(mac("macos-universal")),
        ("linux", "x86_64") => Some(linux("linux-x64")),
        ("linux", "aarch64") => Some(linux("linux-arm64")),
        ("windows", "x86_64") => Some(Platform {
            name: "windows-x64",
            extension: "msi",
            executable: WINDOWS_APP,
        }),
        _ => None,
    }
}

/// The folder of one track's versions. Beta and dev copies stay apart from release ones.
pub(crate) fn track_dir(layout: &Layout, track: Track, platform: &Platform) -> PathBuf {
    let root = layout.file("desktop");
    match track {
        Track::Release => root.join(platform.name),
        Track::Beta | Track::Dev => root.join(track.name()).join(platform.name),
    }
}

/// A release version, or a beta version with its commit: `0.2.29-beta.<12 hex digits>`.
pub(crate) fn version_valid(version: &str) -> bool {
    let (release, beta) = version
        .split_once("-beta.")
        .map_or((version, None), |(release, beta)| (release, Some(beta)));
    let release_ok = track::version_valid(release) && !release.contains('-');
    let beta_ok = beta.is_none_or(|commit| {
        commit.len() == 12
            && commit
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
    });
    release_ok && beta_ok
}

/// The version in an asset name `vis-companion-<version>-<platform>.<ext>`.
pub(crate) fn asset_version(name: &str, platform: &Platform) -> Option<String> {
    let suffix = format!("-{}.{}", platform.name, platform.extension);
    let version = name.strip_prefix("vis-companion-")?.strip_suffix(&suffix)?;
    let numeric = version.split('.').count() == 3
        && version
            .split('.')
            .all(|part| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit()));
    numeric.then(|| version.to_owned())
}

/// The asset of `platform` in a release, by its SHA256SUMS.
pub(crate) fn find_asset(sums: &Sums, platform: &Platform) -> Option<(String, String)> {
    sums.names()
        .find_map(|name| asset_version(name, platform).map(|version| (name.to_owned(), version)))
}

pub(crate) fn ready(dir: &Path, executable: &str) -> bool {
    let path = dir.join(executable);
    let size = fs::metadata(&path).map(|meta| meta.len()).unwrap_or(0);
    size > 0 && is_executable(&path)
}

#[cfg(unix)]
fn is_executable(path: &Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    fs::metadata(path).is_ok_and(|meta| meta.permissions().mode() & 0o111 != 0)
}

#[cfg(not(unix))]
fn is_executable(path: &Path) -> bool {
    path.is_file()
}

/// The Applications folder for macOS app copies. `None` turns the copy off.
pub(crate) fn applications_dir(env: &Env) -> Option<PathBuf> {
    if !cfg!(target_os = "macos") {
        return None;
    }
    match env.get("VIS_APPLICATIONS_DIR") {
        Some(dir) => Some(PathBuf::from(dir)),
        None if env.is_set("VIS_APPLICATIONS_DIR") => None,
        None => Some(PathBuf::from("/Applications")),
    }
}

/// The bundle identifier of a macOS app, or an empty string.
pub(crate) fn bundle_id(app: &Path) -> String {
    Command::new("/usr/bin/plutil")
        .args(["-extract", "CFBundleIdentifier", "raw", "-o", "-"])
        .arg(app.join("Contents/Info.plist"))
        .stderr(Stdio::null())
        .output()
        .ok()
        .map(|output| String::from_utf8_lossy(&output.stdout).trim().to_owned())
        .unwrap_or_default()
}

pub(crate) fn app_name(track: Track) -> &'static str {
    match track {
        Track::Release => "Vis.app",
        Track::Beta => "Vis Beta.app",
        Track::Dev => "Vis Dev.app",
    }
}

fn run_tool(command: &mut Command, what: &str) -> io::Result<()> {
    let status = command
        .stdin(Stdio::null())
        .status()
        .map_err(|error| fail1(format!("desktop: cannot run {what}: {error}")))?;
    if status.success() {
        Ok(())
    } else {
        Err(fail1(format!("desktop: {what} failed ({status})")))
    }
}

/// Copy `Vis.app` out of a disk image, then detach it.
fn unpack_dmg(payload: &Path, staging: &Path, app: &Path) -> io::Result<()> {
    let mount = staging.join("mount");
    fs::create_dir_all(&mount)?;
    run_tool(
        Command::new("hdiutil")
            .args(["attach", "-readonly", "-nobrowse", "-mountpoint"])
            .arg(&mount)
            .arg(payload),
        "hdiutil attach",
    )?;
    let copied = run_tool(
        Command::new("ditto")
            .arg(mount.join("Vis.app"))
            .arg(app.join("Vis.app")),
        "ditto",
    );
    // Spotlight can keep a private mount busy for a moment.
    let detached = run_tool(
        Command::new("hdiutil").arg("detach").arg(&mount),
        "hdiutil detach",
    )
    .or_else(|_| {
        run_tool(
            Command::new("hdiutil")
                .args(["detach", "-force"])
                .arg(&mount),
            "hdiutil detach",
        )
    });
    copied.and(detached)
}

/// Unpack an MSI without installing it: an administrative image needs no administrator.
fn unpack_msi(payload: &Path, staging: &Path, app: &Path) -> io::Result<()> {
    let image = staging.join("image");
    let mut target = OsStr::new("TARGETDIR=").to_os_string();
    target.push(windows_path(&image)?);
    run_tool(
        Command::new("msiexec")
            .arg("/a")
            .arg(windows_path(payload)?)
            .arg("/qn")
            .arg(target),
        "msiexec",
    )?;
    let program = find_file(&image, "pake-vis.exe")
        .ok_or_else(|| fail1("desktop: the installer has no pake-vis.exe"))?;
    let folder = program
        .parent()
        .ok_or_else(|| fail1("desktop: the installer layout is invalid"))?;
    fs::rename(folder, app.join("Vis"))
}

/// An absolute path with `\` only: msiexec cannot open a path with `/` (error 1619).
fn windows_path(path: &Path) -> io::Result<PathBuf> {
    let absolute = std::path::absolute(path)?;
    Ok(PathBuf::from(absolute.to_string_lossy().replace('/', "\\")))
}

fn find_file(dir: &Path, name: &str) -> Option<PathBuf> {
    let entries = fs::read_dir(dir).ok()?;
    let mut folders = Vec::new();
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_dir() {
            folders.push(path);
        } else if entry.file_name() == name {
            return Some(path);
        }
    }
    folders.iter().find_map(|folder| find_file(folder, name))
}

fn unpack(payload: &Path, platform: &Platform, staging: &Path, app: &Path) -> io::Result<()> {
    fs::create_dir_all(app)?;
    match platform.extension {
        "dmg" => unpack_dmg(payload, staging, app),
        "msi" => unpack_msi(payload, staging, app),
        _ => {
            let target = app.join(APPIMAGE);
            fs::copy(payload, &target)?;
            set_executable(&target)
        }
    }
}

#[cfg(unix)]
fn set_executable(path: &Path) -> io::Result<()> {
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(path, fs::Permissions::from_mode(0o755))
}

#[cfg(not(unix))]
#[expect(
    clippy::unnecessary_wraps,
    reason = "The Unix version can fail; both versions have one signature."
)]
fn set_executable(_path: &Path) -> io::Result<()> {
    Ok(())
}

/// Install the app from `payload` as `<dir>/<version>` and select it.
/// A failed step leaves the selected version as it was.
pub(crate) fn install_payload(
    dir: &Path,
    version: &str,
    payload: &Path,
    platform: &Platform,
) -> io::Result<()> {
    fs::create_dir_all(dir)?;
    let staging = dir.join(format!(".download-{}", random_suffix()));
    let result = install_staged(dir, version, payload, platform, &staging);
    let _ = fs::remove_dir_all(&staging);
    result
}

fn install_staged(
    dir: &Path,
    version: &str,
    payload: &Path,
    platform: &Platform,
    staging: &Path,
) -> io::Result<()> {
    fs::create_dir_all(staging)?;
    let app = staging.join("app");
    unpack(payload, platform, staging, &app)?;
    if !ready(&app, platform.executable) {
        return Err(fail1("desktop: the app is missing its program"));
    }
    let destination = dir.join(version);
    if destination.exists() {
        // Only a damaged copy can be here: a complete one is reused.
        fs::rename(&destination, staging.join("previous"))?;
    }
    crate::install::rename_dir(&app, &destination)?;
    select(dir, version)
}

fn select(dir: &Path, version: &str) -> io::Result<()> {
    state::write_atomic(&dir.join("current"), format!("{version}\n").as_bytes())
}

/// Find, check and install the newest app of the release or beta track.
/// Returns the selected version.
pub(crate) fn fetch(ctx: &Ctx, track: Track, platform: &Platform) -> io::Result<String> {
    let source = Source::desktop(&ctx.env)?;
    let tag = if track == Track::Beta {
        ctx.say("checking the newest published beta desktop");
        source.beta()?
    } else {
        ctx.say("checking the latest stable desktop release");
        source.latest()?
    };
    let sums = Sums::parse(&source.text(&tag, "SHA256SUMS")?.ok_or_else(|| {
        fail1(format!(
            "desktop: {tag} publishes no SHA256SUMS, so the app cannot be verified"
        ))
    })?);
    let (asset, version) = find_asset(&sums, platform).ok_or_else(|| {
        fail(&[
            format!("desktop: {tag} has no desktop app for {}", platform.name),
            format!("Checked {}", source.describe()),
        ])
    })?;
    // Betas keep the version of the release they precede; their commit tells them apart.
    let version = match tag
        .strip_prefix("beta-")
        .and_then(|commit| commit.get(..12))
    {
        Some(commit) => format!("{version}-beta.{commit}"),
        None => version,
    };
    let dir = track_dir(&ctx.layout, track, platform);
    if ready(&dir.join(&version), platform.executable) {
        select(&dir, &version)?;
        return Ok(version);
    }
    fs::create_dir_all(&dir)?;
    let payload = dir.join(format!(".{asset}.{}", random_suffix()));
    ctx.say(&format!("downloading {asset}"));
    let result = download_and_install(
        &source, &tag, &sums, &asset, &payload, &dir, &version, platform,
    );
    let _ = fs::remove_file(&payload);
    result.map(|()| version)
}

#[expect(
    clippy::too_many_arguments,
    reason = "One call site passes the checked release."
)]
fn download_and_install(
    source: &Source,
    tag: &str,
    sums: &Sums,
    asset: &str,
    payload: &Path,
    dir: &Path,
    version: &str,
    platform: &Platform,
) -> io::Result<()> {
    if !source.download(tag, asset, payload)? {
        return Err(fail1(format!(
            "desktop: {tag} lists {asset} but does not publish it"
        )));
    }
    sums::verify(sums, asset, payload)?;
    install_payload(dir, version, payload, platform)
}

/// After an engine update: refresh an installed app of the same track, or install
/// it when the desktop component is selected. A failure here keeps the engine update.
pub(crate) fn after_update(ctx: &Ctx, track: Track, components: &str) {
    if track == Track::Dev {
        return;
    }
    let Some(platform) = platform(track) else {
        return;
    };
    let dir = track_dir(&ctx.layout, track, &platform);
    let installed = state::read_line(&dir.join("current")).filter(|version| version_valid(version));
    if installed.is_none() && !track::has_component(components, "desktop") {
        return;
    }
    match (fetch(ctx, track, &platform), installed) {
        (Ok(version), None) => ctx.say(&format!("installed the desktop app: {version}")),
        (Ok(version), Some(old)) if version == old => {
            ctx.say(&format!("desktop app is current: {version}"));
        }
        (Ok(version), Some(old)) => {
            ctx.say(&format!("updated the desktop app: {old} -> {version}"))
        }
        (Err(error), Some(old)) => {
            ctx.warn(&format!("{error}"));
            ctx.warn(&format!("desktop: kept the installed app {old}"));
            return;
        }
        (Err(error), None) => {
            ctx.warn(&format!("{error}"));
            ctx.warn("desktop: the app was not installed; vis-agent desktop tries again");
            return;
        }
    }
    if let Some(version) = state::read_line(&dir.join("current")) {
        copy_to_applications(ctx, &dir.join(version), track);
    }
}

/// Keep one copy per track in Applications, so Launchpad and Spotlight open it.
/// Another app with that name stays. A failed copy only warns.
pub(crate) fn copy_to_applications(ctx: &Ctx, version_dir: &Path, track: Track) {
    let app = version_dir.join("Vis.app");
    let Some(dir) = applications_dir(&ctx.env).filter(|dir| dir.is_dir()) else {
        return;
    };
    if !app.is_dir() {
        return;
    }
    let target = dir.join(app_name(track));
    if target.exists() && !bundle_id(&target).starts_with(BUNDLE_ID) {
        ctx.warn(&format!(
            "desktop: {} is another app, so it was not replaced",
            target.display()
        ));
        return;
    }
    let staging = dir.join(format!(".vis-desktop-{}", random_suffix()));
    let result = replace_app(&app, &target, &staging);
    let _ = fs::remove_dir_all(&staging);
    match result {
        Ok(()) => ctx.say(&format!(
            "copied the {track} desktop app to {}",
            target.display()
        )),
        Err(error) => ctx.warn(&format!(
            "desktop: could not copy the app to {}: {error}",
            target.display()
        )),
    }
}

fn replace_app(app: &Path, target: &Path, staging: &Path) -> io::Result<()> {
    fs::create_dir(staging)?;
    let new = staging.join("new.app");
    run_tool(Command::new("ditto").arg(app).arg(&new), "ditto")?;
    let previous = staging.join("previous.app");
    if target.exists() {
        fs::rename(target, &previous)?;
    }
    fs::rename(&new, target).inspect_err(|_| {
        if previous.exists() {
            let _ = fs::rename(&previous, target);
        }
    })
}

/// Remove the other release-shaped versions of a track, after the selected one is ready.
pub(crate) fn prune(ctx: &Ctx, dir: &Path, keep: &str, platform: &Platform) {
    if !ready(&dir.join(keep), platform.executable) {
        return;
    }
    let entries = fs::read_dir(dir).into_iter().flatten().flatten();
    for entry in entries {
        let name = entry.file_name().to_string_lossy().into_owned();
        let versioned = name
            .split('.')
            .take(3)
            .all(|part| part.bytes().next().is_some_and(|b| b.is_ascii_digit()))
            && name.split('.').count() >= 3;
        if name == keep || !versioned || !entry.path().is_dir() {
            continue;
        }
        match fs::remove_dir_all(entry.path()) {
            Ok(()) => ctx.say(&format!("removed the superseded desktop {name}")),
            Err(error) => ctx.warn(&format!("desktop: could not remove {name}: {error}")),
        }
    }
}

/// The program and arguments that open the app.
pub(crate) fn open_command(platform: &Platform, version_dir: &Path, wait: bool) -> Vec<String> {
    let path = |relative: &str| version_dir.join(relative).to_string_lossy().into_owned();
    match platform.extension {
        "dmg" => {
            let mut out = vec!["open".to_owned()];
            if wait {
                // With -W, `open` runs as long as the app, so the gateway lease ends with it.
                out.push("-W".to_owned());
            }
            out.extend(["-n".to_owned(), "-a".to_owned(), path("Vis.app")]);
            out
        }
        // AppImage's own extraction needs no system FUSE.
        "AppImage" => vec![
            "env".to_owned(),
            "APPIMAGE_EXTRACT_AND_RUN=1".to_owned(),
            path(APPIMAGE),
        ],
        _ => vec![path(WINDOWS_APP)],
    }
}

/// How `vis-agent desktop` was called.
struct Launch {
    track: Track,
    update: bool,
    gateway: bool,
    debug: Vec<String>,
}

fn launch_options(ctx: &Ctx, parsed: &Parsed) -> io::Result<Launch> {
    let track = match parsed.value("track") {
        Some(name) => Track::parse(name).ok_or_else(|| {
            fail(&[
                format!("desktop: unknown track {name}"),
                "Choose release, beta, or dev.".to_owned(),
            ])
        })?,
        None => state::track(&ctx.layout).unwrap_or(Track::Release),
    };
    let named_gateway =
        parsed.value("gateway").is_some() || parsed.value("gateway-token").is_some();
    let gateway =
        !parsed.flag("no-gateway") && !named_gateway && ctx.env.get("VIS_GATEWAY_URL").is_none();
    let debug = ["debug", "verbose"]
        .into_iter()
        .filter(|flag| parsed.flag(flag))
        .map(|flag| format!("--{flag}"))
        .collect();
    Ok(Launch {
        track,
        update: parsed.flag("update"),
        gateway,
        debug,
    })
}

/// The selected version folder of a track, installed or built when needed.
fn prepare(ctx: &Ctx, launch: &Launch, platform: &Platform) -> io::Result<PathBuf> {
    let dir = track_dir(&ctx.layout, launch.track, platform);
    if launch.track == Track::Dev {
        let version = dev_build(ctx, platform, &dir)?;
        return Ok(dir.join(version));
    }
    let current = state::read_line(&dir.join("current"))
        .filter(|version| version_valid(version) && ready(&dir.join(version), platform.executable));
    let version = match current {
        Some(version) if !launch.update => version,
        _ => fetch(ctx, launch.track, platform)?,
    };
    Ok(dir.join(version))
}

/// `vis-agent desktop`.
pub(crate) fn run(ctx: &Ctx, parsed: &Parsed, engine: Option<PathBuf>) -> io::Result<ExitCode> {
    let launch = launch_options(ctx, parsed)?;
    let platform = platform(launch.track).ok_or_else(|| {
        fail(&[
            "desktop: this platform has no desktop app".to_owned(),
            "The desktop supports macOS, Linux x64 and arm64, and Windows x64.".to_owned(),
        ])
    })?;
    let version_dir = prepare(ctx, &launch, &platform)?;
    let dir = track_dir(&ctx.layout, launch.track, &platform);
    let version = version_dir
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    close_others(ctx, &version_dir);
    prune(ctx, &dir, &version, &platform);
    copy_to_applications(ctx, &version_dir, launch.track);
    ctx.say(&format!("opening {} desktop {version}", launch.track));
    let engine = engine.filter(|_| launch.gateway);
    if launch.gateway && engine.is_none() {
        ctx.warn("desktop: no Vis engine is installed, so no gateway started. Install it: vis-agent update");
    }
    let open = open_command(&platform, &version_dir, engine.is_some());
    let (program, args) = if let Some(engine) = engine {
        let mut args = launch.debug;
        args.extend(["gateway", "desktop", "--"].map(str::to_owned));
        args.extend(open);
        (engine, args)
    } else {
        let (first, rest) = open
            .split_first()
            .ok_or_else(|| fail1("desktop: nothing to open"))?;
        (PathBuf::from(first), rest.to_vec())
    };
    crate::forward::run(&program, &args, &[])
}

/// Close each desktop process of another version or track. Release and beta share a
/// bundle identifier, so macOS would hand the launch to the copy that runs.
#[cfg(unix)]
fn close_others(ctx: &Ctx, keep: &Path) {
    let Ok(output) = Command::new("ps")
        .args(["-A", "-ww", "-o", "pid=,command="])
        .output()
    else {
        return;
    };
    let root = ctx.layout.file("desktop");
    let apps = applications_dir(&ctx.env);
    let keep = keep.to_string_lossy().into_owned();
    let me = std::process::id();
    for line in String::from_utf8_lossy(&output.stdout).lines() {
        let Some((pid, command)) = line.trim().split_once(' ') else {
            continue;
        };
        let Ok(pid) = pid.parse::<u32>() else {
            continue;
        };
        if pid != me && is_other_desktop(command, &keep, &root, apps.as_deref()) {
            stop_process(ctx, pid, command);
        }
    }
}

#[cfg(not(unix))]
fn close_others(_ctx: &Ctx, _keep: &Path) {}

/// True for a desktop process that does not belong to `keep`.
#[cfg(unix)]
pub(crate) fn is_other_desktop(
    command: &str,
    keep: &str,
    root: &Path,
    apps: Option<&Path>,
) -> bool {
    let command = command.trim();
    if command.contains(&format!("{keep}/"))
        || command.starts_with("open ")
        || command.contains("/open ")
        || command.contains(" gateway desktop -- ")
    {
        return false;
    }
    let in_state = command.contains(&format!("{}/", root.display()));
    let in_apps = apps.is_some_and(|dir| {
        ["Vis.app", "Vis Beta.app", "Vis Dev.app"]
            .iter()
            .any(|name| command.contains(&format!("{}/", dir.join(name).display())))
    });
    in_state || in_apps
}

#[cfg(unix)]
fn stop_process(ctx: &Ctx, pid: u32, command: &str) {
    let Ok(pid) = libc::pid_t::try_from(pid) else {
        return;
    };
    // SAFETY: SIGTERM to a process that this user started.
    if unsafe { libc::kill(pid, libc::SIGTERM) } != 0 {
        return;
    }
    ctx.say(&format!("closed the desktop app still running ({command})"));
    for _ in 0..10 {
        // SAFETY: signal 0 only checks that the process exists.
        if unsafe { libc::kill(pid, 0) } != 0 {
            return;
        }
        std::thread::sleep(std::time::Duration::from_millis(500));
    }
    // SAFETY: SIGKILL to the same process after it ignored SIGTERM.
    unsafe { libc::kill(pid, libc::SIGKILL) };
}

/// Build the desktop app from the Vis source of the dev track. Returns the version folder name.
fn dev_build(ctx: &Ctx, platform: &Platform, dir: &Path) -> io::Result<String> {
    let source = ctx.layout.file("tui-src");
    let companion = source.join("apps/vis-companion");
    if !companion.join("package.json").is_file() {
        return Err(fail(&[
            "desktop: no Vis source of the dev track".to_owned(),
            "Run: vis-agent update --track dev".to_owned(),
        ]));
    }
    let version = state::read_line(&source.join("VIS_VERSION")).unwrap_or_default();
    let version = version.split('-').next().unwrap_or_default().to_owned();
    if !track::version_valid(&version) {
        return Err(fail1(format!(
            "desktop: invalid VIS_VERSION in {}",
            source.display()
        )));
    }
    let artifact = dev_artifact(&companion, &version, platform);
    let log = ctx.layout.home.join("logs").join("desktop-build.log");
    ctx.say(&format!(
        "building the dev desktop from {}",
        source.display()
    ));
    ctx.say(&format!("build log: {}", log.display()));
    let _ = fs::remove_file(&artifact);
    for (step, args) in [
        ("installing dependencies", &["ci"][..]),
        ("building the web app", &["run", "build"][..]),
        (
            "building the native app; this can take several minutes",
            &["run", "package:desktop", "--", "--dev"][..],
        ),
    ] {
        ctx.say(step);
        npm(&companion, args, &log)?;
    }
    if !artifact.is_file() {
        return Err(fail1(format!(
            "desktop: the dev build did not produce {}; no app was opened",
            artifact.display()
        )));
    }
    // Each rebuild is distinct, so a running app keeps its files.
    let name = format!("{version}.{}", random_suffix());
    install_payload(dir, &name, &artifact, platform)?;
    Ok(name)
}

/// `apps/vis-companion/build/desktop-dev/vis-companion-<version>-<platform>.<ext>`.
pub(crate) fn dev_artifact(companion: &Path, version: &str, platform: &Platform) -> PathBuf {
    companion.join("build").join("desktop-dev").join(format!(
        "vis-companion-{version}-{}.{}",
        platform.name, platform.extension
    ))
}

fn npm(dir: &Path, args: &[&str], log: &Path) -> io::Result<()> {
    if let Some(parent) = log.parent() {
        fs::create_dir_all(parent)?;
    }
    let out = fs::OpenOptions::new().create(true).append(true).open(log)?;
    let program = if cfg!(windows) { "npm.cmd" } else { "npm" };
    run_tool(
        Command::new(program)
            .args(args)
            .current_dir(dir)
            .stdout(out.try_clone()?)
            .stderr(out),
        &format!("npm {}", args.join(" ")),
    )
}

/// The engine that keeps the gateway up for the app: the selected build, else this binary.
pub(crate) fn engine(layout: &Layout) -> Option<PathBuf> {
    let selected = state::selection(layout)
        .map(|selection| layout.bundle(&selection.bundle).join(paths::engine_file()))
        .filter(|path| path.is_file());
    selected.or_else(|| std::env::current_exe().ok())
}

#[cfg(test)]
mod tests {
    use super::*;

    const LINUX: Platform = Platform {
        name: "linux-x64",
        extension: "AppImage",
        executable: APPIMAGE,
    };

    #[test]
    fn versions_and_assets() {
        assert!(version_valid("0.9.2"));
        assert!(version_valid("0.9.2-beta.0123456789ab"));
        assert!(!version_valid("0.9.2-beta.0123"));
        assert!(!version_valid("0.9"));
        assert!(!version_valid("0.9.2.x1y2z3"));
        assert_eq!(
            asset_version("vis-companion-0.9.2-linux-x64.AppImage", &LINUX).as_deref(),
            Some("0.9.2")
        );
        assert_eq!(
            asset_version("vis-companion-0.9.2-linux-x64.deb", &LINUX),
            None
        );
        assert_eq!(
            asset_version("vis-companion-0.9-linux-x64.AppImage", &LINUX),
            None
        );
        let sums = Sums::parse(&format!(
            "{a}  vis-companion-0.9.2-linux-x64.deb\n{a}  vis-companion-0.9.2-linux-x64.AppImage\n",
            a = "0".repeat(64)
        ));
        assert_eq!(
            find_asset(&sums, &LINUX),
            Some((
                "vis-companion-0.9.2-linux-x64.AppImage".to_owned(),
                "0.9.2".to_owned()
            ))
        );
    }

    #[cfg(unix)]
    #[test]
    fn track_folders_and_open_commands() {
        let layout = Layout::at(PathBuf::from("/v"));
        assert_eq!(
            track_dir(&layout, Track::Release, &LINUX),
            PathBuf::from("/v/install/desktop/linux-x64")
        );
        assert_eq!(
            track_dir(&layout, Track::Beta, &LINUX),
            PathBuf::from("/v/install/desktop/beta/linux-x64")
        );
        let mac = Platform {
            name: "macos-universal",
            extension: "dmg",
            executable: MAC_APP,
        };
        let dir = Path::new("/d/0.9.2");
        assert_eq!(
            open_command(&mac, dir, true),
            ["open", "-W", "-n", "-a", "/d/0.9.2/Vis.app"]
        );
        assert_eq!(
            open_command(&mac, dir, false),
            ["open", "-n", "-a", "/d/0.9.2/Vis.app"]
        );
        assert_eq!(
            open_command(&LINUX, dir, true),
            ["env", "APPIMAGE_EXTRACT_AND_RUN=1", "/d/0.9.2/Vis.AppImage"]
        );
        assert_eq!(
            dev_artifact(Path::new("/s"), "0.9.2", &LINUX),
            PathBuf::from("/s/build/desktop-dev/vis-companion-0.9.2-linux-x64.AppImage")
        );
    }

    #[cfg(unix)]
    #[test]
    fn only_other_desktop_versions_are_closed() {
        let root = Path::new("/v/install/desktop");
        let apps = Some(Path::new("/Applications"));
        let keep = "/v/install/desktop/linux-x64/0.9.2";
        assert!(is_other_desktop(
            "/v/install/desktop/linux-x64/0.9.1/Vis.AppImage",
            keep,
            root,
            apps
        ));
        assert!(is_other_desktop(
            "/Applications/Vis Beta.app/Contents/MacOS/pake-vis",
            keep,
            root,
            apps
        ));
        assert!(!is_other_desktop(
            "/v/install/desktop/linux-x64/0.9.2/Vis.AppImage",
            keep,
            root,
            apps
        ));
        assert!(!is_other_desktop(
            "open -W -n -a /Applications/Vis.app/",
            keep,
            root,
            apps
        ));
        assert!(!is_other_desktop(
            "/b/vis-agent-native gateway desktop -- open",
            keep,
            root,
            apps
        ));
        assert!(!is_other_desktop("/usr/bin/vim notes", keep, root, apps));
    }

    /// A published app (`VIS_AGENT_TEST_DESKTOP`, set in CI) unpacks to its program.
    #[test]
    fn a_published_app_unpacks() {
        let Some(payload) = std::env::var_os("VIS_AGENT_TEST_DESKTOP").map(PathBuf::from) else {
            return;
        };
        let platform = platform(Track::Release).unwrap();
        let dir = std::env::temp_dir().join(format!("vis-agent-published-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        install_payload(&dir, "0.9.2", &payload, &platform).unwrap();
        assert!(ready(&dir.join("0.9.2"), platform.executable));
        fs::remove_dir_all(dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn install_payload_selects_and_prune_keeps_the_current_version() {
        let dir = std::env::temp_dir().join(format!("vis-agent-desktop-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let payload = dir.join("payload");
        fs::write(&payload, "#!/bin/sh\n").unwrap();
        let track = dir.join("linux-x64");
        install_payload(&track, "0.9.1", &payload, &LINUX).unwrap();
        install_payload(&track, "0.9.2", &payload, &LINUX).unwrap();
        assert_eq!(
            state::read_line(&track.join("current")).as_deref(),
            Some("0.9.2")
        );
        assert!(ready(&track.join("0.9.2"), APPIMAGE));
        fs::create_dir_all(track.join("notes")).unwrap();
        let ctx = Ctx {
            env: Env::fixed(&[]),
            layout: Layout::at(dir.clone()),
            edition: paths::MICRO,
        };
        prune(&ctx, &track, "0.9.2", &LINUX);
        assert!(!track.join("0.9.1").exists());
        assert!(track.join("0.9.2").exists());
        assert!(track.join("notes").exists());
        fs::remove_dir_all(dir).unwrap();
    }
}
