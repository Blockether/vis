//! Open or reveal a target without writing into the terminal.
use std::{
    path::{Path, PathBuf},
    process::Stdio,
    time::Duration,
};

use tokio::{process::Command, time::timeout};
use url::Url;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Scheme {
    Http,
    Https,
    Mailto,
    T3,
    File,
    Relative,
    Rejected,
}

pub fn classify(s: &str) -> Scheme {
    let s = s.trim();
    if s.is_empty() || s.chars().any(char::is_control) {
        return Scheme::Rejected;
    }
    let Some((prefix, _)) = s.split_once(':') else {
        return Scheme::Relative;
    };
    if !prefix
        .as_bytes()
        .first()
        .is_some_and(u8::is_ascii_alphabetic)
        || !prefix
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'-' | b'.'))
    {
        return Scheme::Relative;
    }
    match prefix.to_ascii_lowercase().as_str() {
        "http" => Scheme::Http,
        "https" => Scheme::Https,
        "t3code" | "t3code-beta"
            if Url::parse(s).is_ok_and(|url| {
                url.username().is_empty()
                    && url.password().is_none()
                    && url.port().is_none()
                    && match url.host_str() {
                        Some("new") => matches!(url.path(), "" | "/"),
                        Some("threads") => {
                            url.path()
                                .trim_matches('/')
                                .split('/')
                                .filter(|s| !s.is_empty())
                                .count()
                                == 2
                        }
                        _ => false,
                    }
            }) =>
        {
            Scheme::T3
        }
        "mailto" => Scheme::Mailto,
        "file" => Scheme::File,
        _ => Scheme::Rejected,
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Target {
    pub scheme: Scheme,
    pub target: String,
    pub line: Option<u64>,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OpenError {
    Rejected,
    EscapesRoot,
    UnsupportedHost,
    Failed,
}

fn file_path(s: &str) -> String {
    let path = s
        .strip_prefix("//")
        .map_or(s, |s| s.find('/').map_or("", |i| &s[i..]));
    decode_url_component(path)
}

pub(crate) fn decode_url_component(path: &str) -> String {
    let mut decoded = Vec::new();
    let mut bytes = path.bytes();
    while let Some(b) = bytes.next() {
        decoded.push(match b {
            b'+' => b' ',
            b'%' => {
                let nibble =
                    |b: Option<u8>| b.and_then(|c| char::from(c).to_digit(16)).map(|d| d as u8);
                let Some((a, b)) = nibble(bytes.next()).zip(nibble(bytes.next())) else {
                    return path.to_owned();
                };
                a * 16 + b
            }
            b => b,
        });
    }
    String::from_utf8_lossy(&decoded).into_owned()
}

pub fn file_url_path(s: &str) -> Option<String> {
    let s = s.trim();
    s.get(..8).filter(|p| p.eq_ignore_ascii_case("file:///"))?;
    Some(file_path(&s[5..]))
}

pub fn safe_target(root: &Path, s: &str) -> Result<Target, OpenError> {
    let s = s.trim();
    let scheme = classify(s);
    if scheme == Scheme::Rejected {
        return Err(OpenError::Rejected);
    }
    if matches!(
        scheme,
        Scheme::Http | Scheme::Https | Scheme::Mailto | Scheme::T3
    ) {
        return Ok(Target {
            scheme,
            target: s.into(),
            line: None,
        });
    }
    let decoded = if scheme == Scheme::File {
        file_path(&s[5..])
    } else {
        s.to_owned()
    };
    if decoded.contains('\0') {
        return Err(OpenError::Rejected);
    }
    let (path, line) = decoded
        .rsplit_once("#L")
        .filter(|(_, l)| !l.is_empty() && l.bytes().all(|b| b.is_ascii_digit()))
        .map_or((decoded.as_str(), None), |(p, l)| (p, l.parse().ok()));
    let base = std::path::absolute(root).map_err(|_| OpenError::EscapesRoot)?;
    let base = normalize(&base);
    let resolved = normalize(&base.join(path));
    if !resolved.starts_with(&base) {
        return Err(OpenError::EscapesRoot);
    }
    // Existing symlinks must not turn a link in the root into an external path.
    if let Ok(canonical_base) = base.canonicalize()
        && let Some(existing) = resolved.ancestors().find_map(|p| p.canonicalize().ok())
        && !existing.starts_with(canonical_base)
    {
        return Err(OpenError::EscapesRoot);
    }
    Ok(Target {
        scheme,
        target: resolved.to_string_lossy().into_owned(),
        line,
    })
}

fn normalize(path: &Path) -> PathBuf {
    use std::path::Component;
    let mut out = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => (),
            Component::ParentDir => {
                out.pop();
            }
            component => out.push(component),
        }
    }
    out
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Host {
    Mac,
    Unix,
    Wsl,
    Other,
}
impl Host {
    pub fn current() -> Self {
        let os = std::env::consts::OS;
        if os == "macos" {
            return Self::Mac;
        }
        if os == "linux"
            && (std::env::var_os("WSL_DISTRO_NAME").is_some()
                || std::env::var_os("WSL_INTEROP").is_some()
                || std::fs::read_to_string("/proc/version")
                    .is_ok_and(|s| s.to_ascii_lowercase().contains("microsoft")))
        {
            return Self::Wsl;
        }
        if matches!(
            os,
            "linux" | "freebsd" | "openbsd" | "netbsd" | "solaris" | "aix"
        ) {
            Self::Unix
        } else {
            Self::Other
        }
    }
}

pub type CommandLine = Vec<String>;
fn command<const N: usize>(parts: [&str; N]) -> CommandLine {
    parts.map(str::to_owned).into()
}

pub fn open_commands(host: Host, target: &str) -> Vec<CommandLine> {
    match host {
        Host::Mac => vec![command(["open", target])],
        Host::Other => vec![],
        Host::Unix | Host::Wsl => {
            let mut out = Vec::new();
            if host == Host::Wsl {
                out.push(command(["wslview", target]));
                if matches!(classify(target), Scheme::Http | Scheme::Https) {
                    out.push(command(["explorer.exe", target]));
                }
            }
            out.extend([
                command(["xdg-open", target]),
                command(["gio", "open", target]),
                command(["kde-open5", target]),
                command(["kde-open", target]),
                command(["gnome-open", target]),
            ]);
            out
        }
    }
}

pub fn reveal_commands(host: Host, target: &str, windows_path: Option<&str>) -> Vec<CommandLine> {
    match host {
        Host::Mac => vec![command(["open", "-R", target])],
        Host::Other => vec![],
        Host::Unix | Host::Wsl => {
            let path = Path::new(target);
            let mut result = Vec::new();
            if host == Host::Wsl
                && let Some(windows_path) = windows_path
            {
                result.push(command([
                    "explorer.exe",
                    &format!("/select,{windows_path}"),
                ]));
            }
            if let Ok(uri) = Url::from_file_path(path) {
                result.push(command([
                    "dbus-send",
                    "--session",
                    "--print-reply",
                    "--dest=org.freedesktop.FileManager1",
                    "--type=method_call",
                    "/org/freedesktop/FileManager1",
                    "org.freedesktop.FileManager1.ShowItems",
                    &format!("array:string:{}", uri.as_str().replace(',', "%2C")),
                    "string:",
                ]));
            }
            result.extend(open_commands(
                host,
                path.parent().and_then(Path::to_str).unwrap_or(target),
            ));
            result
        }
    }
}

pub async fn launch(commands: Vec<CommandLine>) -> Result<CommandLine, OpenError> {
    if commands.is_empty() {
        return Err(OpenError::UnsupportedHost);
    }
    for line in commands {
        let Some((program, args)) = line.split_first() else {
            continue;
        };
        let Ok(mut child) = Command::new(program)
            .args(args)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
        else {
            continue;
        };
        match timeout(Duration::from_millis(1500), child.wait()).await {
            Ok(Ok(status)) if status.success() || program == "explorer.exe" => return Ok(line),
            Ok(_) => (),
            Err(_) => {
                tokio::spawn(async move {
                    let _ = child.wait().await;
                });
                return Ok(line);
            }
        }
    }
    Err(OpenError::Failed)
}

pub async fn open(root: &Path, value: &str, prefer_editor: bool) -> Result<CommandLine, OpenError> {
    let target = safe_target(root, value)?;
    let mut commands = Vec::new();
    if prefer_editor && matches!(target.scheme, Scheme::File | Scheme::Relative) {
        let location = target.line.map_or_else(
            || target.target.clone(),
            |line| format!("{}:{line}", target.target),
        );
        commands.extend([
            command(["code", "-g", &location]),
            command(["cursor", "-g", &location]),
            command(["cursor", "--goto", &location]),
            command(["zed", &location]),
        ]);
    }
    commands.extend(open_commands(Host::current(), &target.target));
    launch(commands).await
}

/// The caller owns `path`, for example a file created by the download effect.
pub async fn open_local(path: &Path, reveal: bool) -> Result<CommandLine, OpenError> {
    if !tokio::fs::metadata(path).await.is_ok_and(|m| m.is_file()) {
        return Err(OpenError::Rejected);
    }
    let path = std::path::absolute(path).map_err(|_| OpenError::Rejected)?;
    let target = path.to_str().ok_or(OpenError::Rejected)?;
    let host = Host::current();
    let commands = if reveal {
        let windows = if host == Host::Wsl {
            timeout(
                Duration::from_secs(2),
                Command::new("wslpath")
                    .args(["-w", target])
                    .stdin(Stdio::null())
                    .stderr(Stdio::null())
                    .kill_on_drop(true)
                    .output(),
            )
            .await
            .ok()
            .and_then(Result::ok)
            .filter(|o| o.status.success())
            .and_then(|o| String::from_utf8(o.stdout).ok())
        } else {
            None
        };
        reveal_commands(
            host,
            target,
            windows.as_deref().map(str::trim).filter(|s| !s.is_empty()),
        )
    } else {
        open_commands(host, target)
    };
    launch(commands).await
}
