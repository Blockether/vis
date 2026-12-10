//! Vis on this computer, for a person who has only the desktop app: report the
//! installed engine, install or update it, and start its gateway.
//!
//! The page names a task; it never sends a command. Each command line is fixed here.
use std::ffi::OsString;
use std::fs;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Mutex, OnceLock};
use std::time::Duration;

/// Each release publishes its installers next to its archives. The older
/// `installer/install-vis-agent` asks for archive names that releases no longer have.
#[cfg(not(windows))]
const INSTALLER: &str = "https://github.com/Blockether/vis/releases/latest/download/install.sh";
#[cfg(windows)]
const INSTALLER: &str = "https://github.com/Blockether/vis/releases/latest/download/install.ps1";
const LATEST: &str = "https://github.com/Blockether/vis/releases/latest";
/// The file that names the newest published beta: `beta-<commit>`.
const LATEST_BETA: &str =
    "https://github.com/Blockether/vis/releases/download/installer/native-beta";
/// The references that the repository shows to a Git client.
const REFERENCES: &str = "https://github.com/Blockether/vis.git/info/refs?service=git-upload-pack";

/// The newest lines of a task that the page can read.
const LOG_LINES: usize = 200;
/// The lines of the gateway log that a failed start shows.
const GATEWAY_LOG_LINES: usize = 20;

/// The process id of the gateway that `engine_gateway_start` started, while it runs.
static GATEWAY_PID: AtomicU32 = AtomicU32::new(0);

/// The engine has no build for an Intel Mac. Windows on Arm runs the x64 engine,
/// as `install.ps1` chooses it.
const SUPPORTED: bool = cfg!(any(
    all(target_os = "macos", target_arch = "aarch64"),
    all(
        target_os = "linux",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ),
    target_os = "windows"
));

/// The installer without the terminal client. `desktop` makes each later update
/// refresh this app too.
#[cfg(not(windows))]
const INSTALL: &str = r#"exec 2>&1
set -o pipefail
curl -fsSL "$VIS_INSTALLER" | bash -s -- --components web,desktop
"#;

/// `install.ps1` stops at its first error; its exit code is the task's.
#[cfg(windows)]
const INSTALL: &str = r#"$ProgressPreference = 'SilentlyContinue'
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
$installer = Join-Path ([IO.Path]::GetTempPath()) ("install-vis-" + [Guid]::NewGuid() + ".ps1")
try {
  Invoke-WebRequest -UseBasicParsing -Uri $env:VIS_INSTALLER -OutFile $installer
  & $installer --components 'web,desktop'
} catch {
  Write-Output $_.Exception.Message
  exit 1
} finally {
  Remove-Item -Force -ErrorAction SilentlyContinue $installer
}
exit 0
"#;

/// Update the saved track. A plain update selects the release track. Then stop the
/// gateway that this app started, so that the page starts the new one.
#[cfg(not(windows))]
const UPDATE: &str = r#"exec 2>&1
set -e
"$VIS_AGENT" update --track "$VIS_TRACK" --components "$VIS_COMPONENTS"
pid="$(cat "$VIS_GATEWAY_PID" 2>/dev/null || true)"
if [ -n "$pid" ] && ps -p "$pid" -o command= 2>/dev/null | grep -q 'gateway start'; then
  "$VIS_AGENT" gateway stop || true
fi
"#;

#[cfg(windows)]
const UPDATE: &str = r#"$ProgressPreference = 'SilentlyContinue'
& $env:VIS_AGENT update --track $env:VIS_TRACK --components $env:VIS_COMPONENTS
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
$id = Get-Content -ErrorAction SilentlyContinue $env:VIS_GATEWAY_PID | Select-Object -First 1
if ($id) {
  $gateway = Get-CimInstance Win32_Process -Filter "ProcessId=$id" -ErrorAction SilentlyContinue
  if ($gateway -and $gateway.CommandLine -match 'gateway start') { & $env:VIS_AGENT gateway stop }
}
exit 0
"#;

/// Windows: no console window for a task, and its own group, so that a stop ends it all.
#[cfg(windows)]
const CREATE_NO_WINDOW: u32 = 0x0800_0000;
#[cfg(windows)]
const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;

fn env_dir(name: &str) -> Option<PathBuf> {
    std::env::var_os(name)
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

#[cfg(not(windows))]
fn home() -> PathBuf {
    env_dir("HOME").unwrap_or_default()
}

#[cfg(windows)]
fn home() -> PathBuf {
    env_dir("USERPROFILE").or_else(|| env_dir("HOME")).unwrap_or_default()
}

/// The state directory of Vis, as the `vis-agent` command reads it.
#[cfg(not(windows))]
fn vis_home() -> PathBuf {
    env_dir("VIS_HOME").unwrap_or_else(|| home().join(".vis"))
}

/// `%LOCALAPPDATA%\Vis`, as `vis-agent` chooses it on Windows.
#[cfg(windows)]
fn vis_home() -> PathBuf {
    env_dir("VIS_HOME")
        .or_else(|| env_dir("LOCALAPPDATA").map(|local| local.join("Vis")))
        .unwrap_or_else(|| home().join("AppData").join("Local").join("Vis"))
}

/// The directory of the `vis-agent` command, as the installer chooses it.
#[cfg(not(windows))]
fn bin_dir() -> PathBuf {
    env_dir("VIS_INSTALL_DIR").unwrap_or_else(|| home().join(".local").join("bin"))
}

#[cfg(windows)]
fn bin_dir() -> PathBuf {
    env_dir("VIS_INSTALL_DIR").unwrap_or_else(|| vis_home().join("bin"))
}

fn launcher() -> PathBuf {
    bin_dir().join(if cfg!(windows) { "vis-agent.exe" } else { "vis-agent" })
}

fn gateway_pid_file() -> PathBuf {
    vis_home().join("desktop-gateway.pid")
}

fn gateway_log_file() -> PathBuf {
    vis_home().join("logs").join("desktop-gateway.log")
}

/// The first line of a state file that is not blank.
fn first_line(path: &Path) -> Option<String> {
    fs::read_to_string(path)
        .ok()?
        .lines()
        .map(str::trim)
        .find(|line| !line.is_empty())
        .map(String::from)
}

/// The installed track. An installation without a saved track is a release.
fn track() -> String {
    match first_line(&vis_home().join("install").join("track")).as_deref() {
        Some("beta") => "beta",
        Some("dev") => "dev",
        _ => "release",
    }
    .into()
}

/// The selection record of `vis-agent`: `<version> <commit> <track> <time> ... bundle=<name>`.
fn stamp() -> Option<String> {
    first_line(&vis_home().join("install").join("selected"))
}

/// The version that the track runs: the first word of the selection record.
fn version(_track: &str) -> Option<String> {
    stamp().and_then(|line| line.split_whitespace().next().map(String::from))
}

/// The commit that a beta or dev installation runs: the second word of the selection
/// record. A release has only its version.
fn build(track: &str) -> Option<String> {
    match track {
        "dev" | "beta" => stamp().and_then(|line| line.split_whitespace().nth(1).map(String::from)),
        _ => None,
    }
}

/// The saved optional parts, with the desktop app.
fn components() -> String {
    let saved = first_line(&vis_home().join("install").join("components"))
        .unwrap_or_else(|| "tui,web".into());
    if saved == "none" {
        "desktop".into()
    } else if saved == "all" || saved.split(',').any(|part| part == "desktop") {
        saved
    } else {
        format!("{saved},desktop")
    }
}

/// An app that Finder or a desktop entry opens has only the system directories on
/// PATH. Add the directory of the command and the usual directories of local tools
/// to the PATH of the login shell.
fn path_env() -> OsString {
    let mut dirs = vec![bin_dir()];
    if cfg!(unix) {
        dirs.push(PathBuf::from("/opt/homebrew/bin"));
        dirs.push(PathBuf::from("/usr/local/bin"));
    }
    let path = login_env()
        .iter()
        .find(|(name, _)| name == "PATH")
        .map(|(_, value)| value.clone())
        .or_else(|| std::env::var_os("PATH"))
        .unwrap_or_default();
    dirs.extend(std::env::split_paths(&path));
    std::env::join_paths(dirs).unwrap_or_default()
}

/// The mark before the variables that the login shell prints.
#[cfg(unix)]
const LOGIN_ENV_MARK: &str = "__VIS_LOGIN_ENV__";
/// The longest time that the profiles of the login shell can take.
const LOGIN_ENV_TIMEOUT: Duration = Duration::from_secs(10);
/// The variables that describe the shell that reads them, not the person.
#[cfg(unix)]
const SHELL_STATE: [&str; 4] = ["_", "PWD", "OLDPWD", "SHLVL"];

/// The variables of the person's login shell. An app that Finder or a desktop entry
/// opens does not have them: no Node from nvm, no Cargo from rustup, no NVM_BIN.
/// The gateway and each tool that it starts get only what this app gives them.
fn login_env() -> &'static [(OsString, OsString)] {
    static ENV: OnceLock<Vec<(OsString, OsString)>> = OnceLock::new();
    ENV.get_or_init(|| {
        let shell = env_dir("SHELL").unwrap_or_else(|| PathBuf::from("/bin/sh"));
        read_login_env(&shell, LOGIN_ENV_TIMEOUT)
    })
}

/// Give `command` the variables of the login shell and the PATH of `path_env`.
fn with_login_env(command: &mut Command) -> &mut Command {
    for (name, value) in login_env() {
        command.env(name, value);
    }
    command.env("PATH", path_env())
}

/// The variables that `shell` has after it reads its login and interactive profiles.
/// A profile can print text, so the variables come after a mark. A shell that fails
/// or does not stop within `timeout` gives no variables.
#[cfg(unix)]
fn read_login_env(shell: &Path, timeout: Duration) -> Vec<(OsString, OsString)> {
    let script = format!("printf '\\0{LOGIN_ENV_MARK}\\0'; exec env -0");
    let mut command = Command::new(shell);
    command
        .args(["-l", "-i", "-c", &script])
        .current_dir(home())
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null());
    own_group(&mut command);
    let Ok(child) = command.spawn() else {
        return Vec::new();
    };
    let pid = child.id();
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let _ = sender.send(child.wait_with_output());
    });
    match receiver.recv_timeout(timeout) {
        Ok(Ok(output)) if output.status.success() => parse_login_env(&output.stdout),
        Ok(_) => Vec::new(),
        Err(_) => {
            let _ = Command::new("/bin/kill")
                .args(["-KILL", &format!("-{pid}")])
                .status();
            Vec::new()
        }
    }
}

#[cfg(not(unix))]
fn read_login_env(_shell: &Path, _timeout: Duration) -> Vec<(OsString, OsString)> {
    Vec::new()
}

/// The `NAME=value` entries that follow the mark in `output`, without `SHELL_STATE`.
#[cfg(unix)]
fn parse_login_env(output: &[u8]) -> Vec<(OsString, OsString)> {
    use std::os::unix::ffi::OsStringExt;
    let mark = format!("\0{LOGIN_ENV_MARK}\0").into_bytes();
    let Some(start) = output.windows(mark.len()).position(|part| part == mark) else {
        return Vec::new();
    };
    output[start + mark.len()..]
        .split(|byte| *byte == 0)
        .filter_map(|entry| {
            let equals = entry.iter().position(|byte| *byte == b'=')?;
            let name = &entry[..equals];
            let skip = name.is_empty() || SHELL_STATE.iter().any(|state| state.as_bytes() == name);
            (!skip).then(|| {
                (
                    OsString::from_vec(name.to_vec()),
                    OsString::from_vec(entry[equals + 1..].to_vec()),
                )
            })
        })
        .collect()
}

/// Give the process its own group: a stop ends the whole task, and a gateway does
/// not end with the app.
#[cfg(unix)]
fn own_group(command: &mut Command) {
    use std::os::unix::process::CommandExt;
    command.process_group(0);
}

#[cfg(windows)]
fn own_group(command: &mut Command) {
    use std::os::windows::process::CommandExt;
    command.creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP);
}

/// A console program that the app runs opens no window.
#[cfg(windows)]
fn hidden(command: &mut Command) -> &mut Command {
    use std::os::windows::process::CommandExt;
    command.creation_flags(CREATE_NO_WINDOW)
}

#[cfg(not(windows))]
fn hidden(command: &mut Command) -> &mut Command {
    command
}

/// The shell that runs the script of a task.
#[cfg(not(windows))]
fn task_shell(script: &str) -> Command {
    let mut command = Command::new("/bin/bash");
    command.args(["-c", script]);
    command
}

/// The script goes as `-EncodedCommand`: Windows passes a command line as one
/// string, and PowerShell drops the quotes of a plain `-Command` argument.
#[cfg(windows)]
fn task_shell(script: &str) -> Command {
    let mut command = Command::new("powershell.exe");
    command.args([
        "-NoProfile",
        "-NonInteractive",
        "-ExecutionPolicy",
        "Bypass",
        "-EncodedCommand",
        &encoded_command(script),
    ]);
    command
}

/// Base64 of the UTF-16LE text, as `powershell.exe -EncodedCommand` reads it.
#[cfg_attr(not(windows), allow(dead_code))]
fn encoded_command(script: &str) -> String {
    const ALPHABET: &[u8; 64] =
        b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let bytes: Vec<u8> = script.encode_utf16().flat_map(u16::to_le_bytes).collect();
    let mut text = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let group = chunk
            .iter()
            .enumerate()
            .fold(0u32, |sum, (i, byte)| sum | u32::from(*byte) << (16 - 8 * i));
        for i in 0..4 {
            text.push(if i <= chunk.len() {
                ALPHABET[(group >> (18 - 6 * i) & 63) as usize] as char
            } else {
                '='
            });
        }
    }
    text
}

/// Keep the newest lines of a task's output in its log.
fn keep_lines(output: impl std::io::Read + Send + 'static) {
    std::thread::spawn(move || {
        for line in BufReader::new(output).split(b'\n').map_while(Result::ok) {
            // A progress line rewrites itself with carriage returns: keep its last state.
            let text = String::from_utf8_lossy(&line);
            let text = text.trim_end_matches('\r');
            let text = text.rsplit('\r').next().unwrap_or(text).trim_end();
            if text.is_empty() {
                continue;
            }
            if let Ok(mut state) = job().lock() {
                if state.log.len() == LOG_LINES {
                    state.log.remove(0);
                }
                state.log.push(text.to_string());
            }
        }
    });
}

#[derive(Default)]
struct Job {
    task: String,
    running: bool,
    ok: bool,
    pid: u32,
    log: Vec<String>,
}

/// The one install or update task. The host owns it, so a reloaded page finds it again.
fn job() -> &'static Mutex<Job> {
    static JOB: OnceLock<Mutex<Job>> = OnceLock::new();
    JOB.get_or_init(Mutex::default)
}

#[derive(serde::Serialize)]
pub struct EngineStatus {
    supported: bool,
    installed: bool,
    version: Option<String>,
    track: String,
    build: Option<String>,
}

/// What is installed on this computer. An installation is the command with an engine.
#[tauri::command]
pub async fn engine_status() -> EngineStatus {
    let track = track();
    let version = if SUPPORTED && launcher().is_file() {
        version(&track)
    } else {
        None
    };
    let build = version.as_ref().and_then(|_| build(&track));
    EngineStatus {
        supported: SUPPORTED,
        installed: version.is_some(),
        version,
        track,
        build,
    }
}

/// Start `install` or `update`. The call returns at once; `engine_progress` reports it.
#[tauri::command]
pub async fn engine_run(task: String) -> Result<(), String> {
    if !SUPPORTED {
        return Err("Vis has no engine for this computer".into());
    }
    let script = match task.as_str() {
        "install" => INSTALL,
        "update" => UPDATE,
        _ => return Err("Expected install or update".into()),
    };
    let mut state = job().lock().map_err(|e| e.to_string())?;
    if state.running {
        return Err("Another task is in progress".into());
    }
    let mut command = task_shell(script);
    with_login_env(&mut command)
        .current_dir(home())
        .env("VIS_INSTALLER", INSTALLER)
        .env("VIS_AGENT", launcher())
        .env("VIS_TRACK", track())
        .env("VIS_COMPONENTS", components())
        .env("VIS_GATEWAY_PID", gateway_pid_file())
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    own_group(&mut command);
    let mut child = command.spawn().map_err(|e| e.to_string())?;
    let output = child.stdout.take();
    let errors = child.stderr.take();
    *state = Job {
        task,
        running: true,
        ok: false,
        pid: child.id(),
        log: Vec::new(),
    };
    drop(state);
    if let Some(output) = output {
        keep_lines(output);
    }
    if let Some(errors) = errors {
        keep_lines(errors);
    }
    // The task ends with its process, not with its output: a process that it leaves
    // behind can hold the output open.
    std::thread::spawn(move || {
        let ok = child.wait().map(|status| status.success()).unwrap_or(false);
        // Let the reader take the last lines first.
        std::thread::sleep(Duration::from_millis(150));
        if let Ok(mut state) = job().lock() {
            state.running = false;
            state.ok = ok;
        }
    });
    Ok(())
}

#[derive(serde::Serialize)]
pub struct EngineProgress {
    task: String,
    running: bool,
    ok: bool,
    log: Vec<String>,
}

/// The task that `engine_run` started last: its state and its newest lines.
#[tauri::command]
pub async fn engine_progress() -> Result<EngineProgress, String> {
    let state = job().lock().map_err(|e| e.to_string())?;
    Ok(EngineProgress {
        task: state.task.clone(),
        running: state.running,
        ok: state.ok,
        log: state.log.clone(),
    })
}

/// Stop the task in progress, with each process that it started.
#[tauri::command]
pub async fn engine_stop() -> Result<(), String> {
    let pid = {
        let state = job().lock().map_err(|e| e.to_string())?;
        if !state.running {
            return Ok(());
        }
        state.pid
    };
    stop_group(pid)
}

#[cfg(not(windows))]
fn stop_group(pid: u32) -> Result<(), String> {
    Command::new("/bin/sh")
        .args(["-c", &format!("kill -TERM -{pid}")])
        .status()
        .map(|_| ())
        .map_err(|e| e.to_string())
}

/// Windows has no process groups to signal: end the process tree.
#[cfg(windows)]
fn stop_group(pid: u32) -> Result<(), String> {
    hidden(&mut Command::new("taskkill"))
        .args(["/T", "/F", "/PID", &pid.to_string()])
        .status()
        .map(|_| ())
        .map_err(|e| e.to_string())
}

/// Start the gateway of the installed engine. It keeps running after the app quits.
/// The call returns at once; the page waits for the gateway to answer.
#[tauri::command]
pub async fn engine_gateway_start() -> Result<(), String> {
    if !SUPPORTED {
        return Err("Vis has no engine for this computer".into());
    }
    let log = gateway_log_file();
    if let Some(directory) = log.parent() {
        fs::create_dir_all(directory).map_err(|e| e.to_string())?;
    }
    let output = fs::File::create(&log).map_err(|e| e.to_string())?;
    let errors = output.try_clone().map_err(|e| e.to_string())?;
    let mut command = Command::new(launcher());
    with_login_env(&mut command)
        .args(["gateway", "start"])
        .current_dir(home())
        .stdin(Stdio::null())
        .stdout(output)
        .stderr(errors);
    own_group(&mut command);
    let mut child = command.spawn().map_err(|e| e.to_string())?;
    let pid = child.id();
    GATEWAY_PID.store(pid, Ordering::SeqCst);
    // An update restarts only the gateway that this file names.
    fs::write(gateway_pid_file(), pid.to_string()).map_err(|e| e.to_string())?;
    std::thread::spawn(move || {
        let _ = child.wait();
        // A later start owns the value when it started another gateway.
        let _ = GATEWAY_PID.compare_exchange(pid, 0, Ordering::SeqCst, Ordering::SeqCst);
    });
    Ok(())
}

/// True while the gateway that `engine_gateway_start` started runs. A gateway that
/// stops before it answers did not start, and its log tells why.
#[tauri::command]
pub async fn engine_gateway_running() -> bool {
    GATEWAY_PID.load(Ordering::SeqCst) != 0
}

/// The newest lines that the gateway wrote since `engine_gateway_start`.
#[tauri::command]
pub async fn engine_gateway_log() -> Vec<String> {
    let text = fs::read_to_string(gateway_log_file()).unwrap_or_default();
    let lines: Vec<&str> = text.lines().filter(|line| !line.trim().is_empty()).collect();
    lines[lines.len().saturating_sub(GATEWAY_LOG_LINES)..]
        .iter()
        .map(|line| line.to_string())
        .collect()
}

/// The bearer token of the gateway on this computer, from the file that its local
/// clients read. The page uses it only for the loopback address.
#[tauri::command]
pub async fn engine_gateway_token() -> Option<String> {
    first_line(&vis_home().join("gateway.token"))
}

/// What `curl` prints for `arguments`, within ten seconds.
fn fetch(arguments: &[&str]) -> Option<String> {
    let output = hidden(&mut Command::new("curl"))
        .args(["--silent", "--max-time", "10"])
        .args(arguments)
        .env("PATH", path_env())
        .output()
        .ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).into_owned())
}

/// `text` when it is the full name of a commit.
fn commit(text: &str) -> Option<String> {
    (text.len() == 40 && text.bytes().all(|byte| byte.is_ascii_hexdigit()))
        .then(|| text.to_string())
}

/// The newest build of `track`: the version of the newest published release, the
/// commit of the newest published beta, or the commit at the head of `main` for dev.
/// None of these requests counts against the API limit.
fn newest(track: &str) -> Option<String> {
    match track {
        // Each reference is one line: a length of four characters, the commit, the name.
        "dev" => fetch(&["--fail", "--location", REFERENCES])?
            .lines()
            .find_map(|line| line.strip_suffix(" refs/heads/main"))
            .and_then(|line| commit(line.get(line.len().checked_sub(40)?..)?)),
        "beta" => commit(
            fetch(&["--fail", "--location", LATEST_BETA])?
                .trim()
                .strip_prefix("beta-")?,
        ),
        // GitHub sends the address of the newest release for `releases/latest`.
        _ => fetch(&["--head", LATEST])?.lines().find_map(|line| {
            let (name, value) = line.split_once(':')?;
            if !name.eq_ignore_ascii_case("location") {
                return None;
            }
            value
                .trim()
                .rsplit_once("/releases/tag/v")
                .map(|(_, version)| version.to_string())
        }),
    }
}

#[derive(serde::Serialize)]
pub struct EngineLatest {
    track: String,
    build: String,
}

/// The newest build of the installed track. The page compares it with the
/// installed build of that track.
#[tauri::command]
pub async fn engine_latest() -> Option<EngineLatest> {
    tauri::async_runtime::spawn_blocking(|| {
        let track = track();
        let build = newest(&track)?;
        Some(EngineLatest { track, build })
    })
    .await
    .ok()
    .flatten()
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    struct Scratch(PathBuf);

    impl Scratch {
        fn new(name: &str) -> Self {
            let path =
                std::env::temp_dir().join(format!("vis-login-env-{name}-{}", std::process::id()));
            let _ = fs::remove_dir_all(&path);
            fs::create_dir(&path).unwrap();
            Self(path)
        }

        /// A shell that runs `profile`, then the command that it gets after `-c`.
        fn shell(&self, profile: &str) -> PathBuf {
            let path = self.0.join("shell");
            fs::write(
                &path,
                format!("#!/bin/sh\n{profile}\nexec /bin/sh -c \"$4\"\n"),
            )
            .unwrap();
            fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
            path
        }
    }

    impl Drop for Scratch {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    fn value(env: &[(OsString, OsString)], name: &str) -> Option<String> {
        env.iter()
            .find(|(key, _)| key == name)
            .map(|(_, value)| value.to_string_lossy().into_owned())
    }

    #[test]
    fn reads_the_variables_that_the_profile_sets() {
        let scratch = Scratch::new("profile");
        let shell = scratch.shell(
            "echo 'Using node version 22 in this shell.'\n\
             export NVM_BIN=/nvm/versions/node/current/bin\n\
             export PATH=/nvm/versions/node/current/bin:$PATH",
        );
        let env = read_login_env(&shell, Duration::from_secs(10));
        assert_eq!(
            value(&env, "NVM_BIN").as_deref(),
            Some("/nvm/versions/node/current/bin")
        );
        assert!(value(&env, "PATH")
            .unwrap()
            .starts_with("/nvm/versions/node/current/bin:"));
        assert_eq!(value(&env, "PWD"), None);
    }

    #[test]
    fn gives_no_variables_when_the_profile_does_not_stop() {
        let scratch = Scratch::new("hang");
        let shell = scratch.shell("sleep 30");
        let started = std::time::Instant::now();
        assert!(read_login_env(&shell, Duration::from_millis(300)).is_empty());
        assert!(started.elapsed() < Duration::from_secs(5));
    }

    #[test]
    fn encodes_a_script_as_powershell_reads_it() {
        // [Convert]::ToBase64String([Text.Encoding]::Unicode.GetBytes(...))
        assert_eq!(encoded_command(""), "");
        assert_eq!(encoded_command("a"), "YQA=");
        assert_eq!(encoded_command("exit 0"), "ZQB4AGkAdAAgADAA");
        assert_eq!(encoded_command("\"ł\""), "IgBCASIA");
    }

    #[test]
    fn gives_no_variables_when_the_profile_fails() {
        let scratch = Scratch::new("fail");
        let shell = scratch.shell("exit 3");
        assert!(read_login_env(&shell, Duration::from_secs(10)).is_empty());
    }
}
