//! `vis-agent uninstall`: stop Vis, then remove what the installer made.
use crate::{
    completions, desktop, install, pathenv,
    paths::{self, user_home},
    state::{self, PathEntry, Record},
    ui::{Ctx, fail, fail1},
};
use std::{
    fs,
    io::{self, BufRead, IsTerminal},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    time::{Duration, Instant},
};

const DESKTOP_IDS: [&str; 2] = [
    "com.blockether.viscompanion.desktop",
    "com.blockether.viscompanion.desktop.dev",
];

/// How `uninstall` confirms the removal.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Mode {
    /// Ask on the terminal first.
    Ask,
    /// Remove without a question (`--yes`).
    Yes,
    /// Show the plan and change nothing (`--dry-run`).
    DryRun,
}

#[derive(Debug, Default)]
struct Plan {
    remove: Vec<PathBuf>,
    path_entries: Vec<PathEntry>,
    /// Shell profiles with a completion block.
    completion_profiles: Vec<PathBuf>,
    kept: Vec<String>,
}

fn exists(path: &Path) -> bool {
    path.exists() || path.is_symlink()
}

/// The desktop app data, which the app keeps under its bundle identifier.
fn desktop_data(ctx: &Ctx) -> Vec<PathBuf> {
    let Some(home) = user_home(&ctx.env) else {
        return Vec::new();
    };
    let xdg = |name: &str, default: &str| {
        ctx.env
            .get(name)
            .map_or_else(|| home.join(default), PathBuf::from)
    };
    let mut out = Vec::new();
    for id in DESKTOP_IDS {
        let library = home.join("Library");
        out.extend([
            library.join("Application Support").join(id),
            library.join("Caches").join(id),
            library.join("WebKit").join(id),
            library.join("HTTPStorages").join(id),
            library.join("Preferences").join(format!("{id}.plist")),
            library
                .join("Saved Application State")
                .join(format!("{id}.savedState")),
            xdg("XDG_DATA_HOME", ".local/share").join(id),
            xdg("XDG_CONFIG_HOME", ".config").join(id),
            xdg("XDG_CACHE_HOME", ".cache").join(id),
        ]);
    }
    out
}

/// Desktop app copies in Applications. Only bundles with a Vis identifier.
fn desktop_apps(ctx: &Ctx, plan: &mut Plan) {
    let Some(dir) = desktop::applications_dir(&ctx.env) else {
        return;
    };
    for name in ["Vis.app", "Vis Beta.app", "Vis Dev.app"] {
        let app = dir.join(name);
        if !app.is_dir() {
            continue;
        }
        if desktop::bundle_id(&app).starts_with(desktop::BUNDLE_ID) {
            plan.remove.push(app);
        } else {
            plan.kept.push(format!("{} (another app)", app.display()));
        }
    }
}

/// The copies that a Windows self-update moved aside: `vis-agent.exe.old-*`.
fn old_commands(command: &Path) -> Vec<PathBuf> {
    let Some(dir) = command.parent() else {
        return Vec::new();
    };
    let prefix = format!("{}.old-", paths::command_file());
    fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .filter(|entry| entry.file_name().to_string_lossy().starts_with(&prefix))
        .map(|entry| entry.path())
        .collect()
}

fn plan(ctx: &Ctx, keep_data: bool, record: Option<&Record>) -> Plan {
    let mut plan = Plan::default();
    let command = record.map(|record| record.command.clone());
    if let Some(command) = &command {
        plan.remove.push(command.clone());
        plan.remove.extend(old_commands(command));
    }
    desktop_apps(ctx, &mut plan);
    let (scripts, profiles) = completions::installed(ctx);
    plan.remove.extend(scripts);
    plan.completion_profiles = profiles;
    if !keep_data {
        plan.remove.extend(desktop_data(ctx));
    }
    plan.remove.push(if keep_data {
        ctx.layout.install.clone()
    } else {
        ctx.layout.home.clone()
    });
    if let Some(entry) = record.and_then(|record| record.path_entry.clone()) {
        // Keep the PATH line while the folder holds other commands.
        let others = command
            .as_ref()
            .and_then(|command| command.parent())
            .map(|dir| {
                fs::read_dir(dir)
                    .into_iter()
                    .flatten()
                    .flatten()
                    .any(|entry| !plan.remove.contains(&entry.path()))
            })
            .unwrap_or(false);
        if others {
            plan.kept.push(format!(
                "the PATH entry ({} holds other files)",
                describe(&entry)
            ));
        } else {
            plan.path_entries.push(entry);
        }
    }
    plan.remove.retain(|path| exists(path));
    plan
}

fn describe(entry: &PathEntry) -> String {
    match entry {
        PathEntry::Profile { file, .. } => format!("the PATH line in {}", file.display()),
        PathEntry::WindowsUser { dir } => format!("{} in the user Path", dir.display()),
    }
}

fn confirm(ctx: &Ctx) -> io::Result<()> {
    if !(io::stdin().is_terminal() && io::stderr().is_terminal()) {
        return Err(fail1(
            "uninstall: give --yes to remove Vis without a terminal; nothing was changed",
        ));
    }
    ctx.warn("Remove Vis? [y/N]");
    let mut answer = String::new();
    io::stdin().lock().read_line(&mut answer)?;
    if matches!(answer.trim(), "y" | "Y" | "yes" | "YES" | "Yes") {
        Ok(())
    } else {
        Err(fail1("uninstall: stopped; nothing was changed"))
    }
}

/// Stop the gateway of the selected engine, then wait until it has exited.
fn stop_gateway(ctx: &Ctx) -> bool {
    let Some(selection) = state::selection(&ctx.layout) else {
        return true;
    };
    let engine = ctx
        .layout
        .bundle(&selection.bundle)
        .join(paths::engine_file());
    if !engine.is_file() {
        return true;
    }
    let Ok(output) = Command::new(&engine)
        .args(["gateway", "stop"])
        .env("VIS_HOME", &ctx.layout.home)
        .stdin(Stdio::null())
        .output()
    else {
        ctx.warn("uninstall: could not stop the gateway");
        return true;
    };
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    if !text.trim().is_empty() {
        ctx.print(&format!("{}\n", text.trim_end()));
    }
    // A draining gateway still writes to Vis state; wait so it cannot create it again.
    let Some(pid) = text
        .split("(pid ")
        .nth(1)
        .and_then(|rest| rest.split(')').next())
        .and_then(|pid| pid.trim().parse::<u32>().ok())
    else {
        return true;
    };
    let deadline = Instant::now().checked_add(Duration::from_secs(30));
    while alive(pid) {
        if deadline.is_none_or(|deadline| Instant::now() >= deadline) {
            ctx.warn(&format!(
                "uninstall: the gateway (pid {pid}) is still running"
            ));
            return false;
        }
        std::thread::sleep(Duration::from_millis(500));
    }
    true
}

#[cfg(unix)]
pub(crate) fn alive(pid: u32) -> bool {
    let Ok(pid) = libc::pid_t::try_from(pid) else {
        return false;
    };
    // SAFETY: signal 0 only checks that the process exists.
    (unsafe { libc::kill(pid, 0) } == 0)
        || io::Error::last_os_error().kind() == io::ErrorKind::PermissionDenied
}

#[cfg(windows)]
pub(crate) fn alive(pid: u32) -> bool {
    use windows_sys::Win32::{
        Foundation::{CloseHandle, STILL_ACTIVE},
        System::Threading::{GetExitCodeProcess, OpenProcess, PROCESS_QUERY_LIMITED_INFORMATION},
    };
    // SAFETY: OpenProcess has no pointer arguments.
    let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, 0, pid) };
    if handle.is_null() {
        return io::Error::last_os_error().kind() == io::ErrorKind::PermissionDenied;
    }
    let mut code = 0u32;
    // SAFETY: the handle is open and the code pointer is valid.
    let ok = unsafe { GetExitCodeProcess(handle, &raw mut code) } != 0;
    // SAFETY: the handle is open and is closed once.
    unsafe { CloseHandle(handle) };
    !ok || i32::try_from(code).ok() == Some(STILL_ACTIVE)
}

#[cfg(not(any(unix, windows)))]
pub(crate) fn alive(_pid: u32) -> bool {
    false
}

/// Remove a file or folder. On Windows the running command cannot be removed:
/// it moves aside (see [`move_running`]), and `aside` records where it went.
fn remove(ctx: &Ctx, path: &Path, aside: &mut Vec<PathBuf>) -> bool {
    // A process that just stopped, or a scanner, can keep a file open for a moment.
    let result = if path.is_dir() && !path.is_symlink() {
        install::retry_denied(|| fs::remove_dir_all(path))
    } else {
        fs::remove_file(path)
    };
    match result {
        Ok(()) => {}
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(_) if cfg!(windows) && path.is_file() => {
            if !move_running(path, aside) {
                ctx.warn(&format!("uninstall: could not remove {}", path.display()));
                return false;
            }
        }
        // The running command still holds this folder; the helper removes it.
        Err(_) if aside.iter().any(|file| file.starts_with(path)) => {
            delete_after_exit(path, true);
            ctx.say(&format!(
                "removes {} when this command ends",
                path.display()
            ));
            return true;
        }
        Err(error) => {
            ctx.warn(&format!(
                "uninstall: could not remove {}: {error}",
                path.display()
            ));
            return false;
        }
    }
    ctx.say(&format!("removed {}", path.display()));
    true
}

/// Move the running command out of the way. The temporary folder comes first,
/// because the command folder can be inside `VIS_HOME`. When the temporary
/// folder is on another volume, the file stays in its folder with a new name.
/// A helper deletes it after this process ends.
fn move_running(path: &Path, aside: &mut Vec<PathBuf>) -> bool {
    let temporary = std::env::temp_dir().join(format!(
        "vis-agent-removed-{}.exe",
        install::random_suffix()
    ));
    let mut name = path.file_name().unwrap_or_default().to_os_string();
    name.push(format!(".old-{}", install::random_suffix()));
    let beside = path.with_file_name(name);
    let Some(moved) = [temporary, beside]
        .into_iter()
        .find(|target| fs::rename(path, target).is_ok())
    else {
        return false;
    };
    delete_after_exit(&moved, false);
    aside.push(moved);
    true
}

/// Delete a file or folder after this process ends: a hidden `cmd` waits two seconds first.
#[cfg(windows)]
fn delete_after_exit(path: &Path, folder: bool) {
    use std::os::windows::process::CommandExt;
    const CREATE_NO_WINDOW: u32 = 0x0800_0000;
    let delete = if folder { "rd /s /q" } else { "del /f /q" };
    let _ = Command::new("cmd.exe")
        .raw_arg(format!(
            "/d /c ping -n 3 127.0.0.1 >nul & {delete} \"{}\"",
            path.display()
        ))
        .creation_flags(CREATE_NO_WINDOW)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn();
}

#[cfg(not(windows))]
fn delete_after_exit(_path: &Path, _folder: bool) {}

/// Refuse a `VIS_HOME` that is the root or the home folder: removing it would remove too much.
fn check_home(ctx: &Ctx) -> io::Result<()> {
    let home = user_home(&ctx.env).and_then(|home| home.canonicalize().ok());
    let vis_home = ctx
        .layout
        .home
        .canonicalize()
        .unwrap_or_else(|_| ctx.layout.home.clone());
    if vis_home.parent().is_none() || Some(&vis_home) == home.as_ref() {
        return Err(fail(&[
            format!(
                "uninstall: VIS_HOME is {}, which is not a Vis folder",
                ctx.layout.home.display()
            ),
            "Set VIS_HOME to the Vis state folder, or unset it.".to_owned(),
        ]));
    }
    Ok(())
}

fn show(ctx: &Ctx, plan: &Plan) {
    ctx.say("uninstall removes:");
    for path in &plan.remove {
        ctx.print(&format!("  {}\n", path.display()));
    }
    for entry in &plan.path_entries {
        ctx.print(&format!("  {}\n", describe(entry)));
    }
    for profile in &plan.completion_profiles {
        ctx.print(&format!(
            "  the completion block in {}\n",
            profile.display()
        ));
    }
    if !plan.kept.is_empty() {
        ctx.say("uninstall keeps:");
        for kept in &plan.kept {
            ctx.print(&format!("  {kept}\n"));
        }
    }
}

/// Remove each planned file and PATH entry. False when something stayed.
fn apply(ctx: &Ctx, plan: &Plan) -> bool {
    let mut ok = stop_gateway(ctx);
    let mut aside = Vec::new();
    for path in &plan.remove {
        ok &= remove(ctx, path, &mut aside);
    }
    for profile in &plan.completion_profiles {
        if let Err(error) = completions::remove_block(profile) {
            ctx.warn(&format!(
                "uninstall: could not change {}: {error}",
                profile.display()
            ));
            ok = false;
        }
    }
    for entry in &plan.path_entries {
        match pathenv::remove(entry) {
            Ok(true) => ctx.say(&format!("removed {}", describe(entry))),
            Ok(false) => {}
            Err(error) => {
                ctx.warn(&format!(
                    "uninstall: could not change {}: {error}",
                    describe(entry)
                ));
                ok = false;
            }
        }
    }
    ok
}

pub(crate) fn run(ctx: &Ctx, mode: Mode, keep_data: bool) -> io::Result<()> {
    check_home(ctx)?;
    let record = Record::read(&ctx.layout)?;
    let plan = plan(ctx, keep_data, record.as_ref());
    if plan.remove.is_empty() && plan.path_entries.is_empty() && plan.completion_profiles.is_empty()
    {
        ctx.say("uninstall: Vis is not installed here; nothing to remove");
        return Ok(());
    }
    show(ctx, &plan);
    match mode {
        Mode::DryRun => {
            ctx.say("uninstall: dry run; nothing was changed");
            return Ok(());
        }
        Mode::Ask => confirm(ctx)?,
        Mode::Yes => {}
    }
    let ok = apply(ctx, &plan);
    if let Some(dir) = record.as_ref().and_then(|record| record.command.parent())
        && fs::read_dir(dir).is_ok_and(|mut entries| entries.next().is_none())
        && dir.starts_with(&ctx.layout.home)
    {
        let _ = fs::remove_dir(dir);
    }
    if !ok {
        return Err(fail(&[
            "uninstall: some files stayed; see the lines above".to_owned(),
            "Remove them by hand, or run vis-agent uninstall again.".to_owned(),
        ]));
    }
    ctx.say("Vis is removed. Open a new shell to clear the vis-agent command from it.");
    Ok(())
}
