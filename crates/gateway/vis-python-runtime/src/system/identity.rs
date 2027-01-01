//! Trusted system installations and their offline probe for Identity gateways.

#[cfg(target_os = "macos")]
use super::{FRAMEWORKS, framework_app};
use super::{IMPLEMENTATION, NAMES};
use crate::{Metadata, PROBE, decode};
use std::{
    io,
    path::{Path, PathBuf},
    process::Command,
};

#[cfg(target_os = "linux")]
const BIN: &str = "/usr/bin";
#[cfg(target_os = "linux")]
const PREFIX: &str = "/usr";
#[cfg(target_os = "macos")]
const BREW_BIN: &str = "/opt/homebrew/bin";
#[cfg(target_os = "macos")]
const BREW_CELLAR: &str = "/opt/homebrew/Cellar";

#[cfg(target_os = "linux")]
pub fn candidates() -> Vec<PathBuf> {
    NAMES.iter().map(|name| Path::new(BIN).join(name)).collect()
}

#[cfg(target_os = "macos")]
pub fn candidates() -> Vec<PathBuf> {
    let mut paths: Vec<_> = NAMES
        .iter()
        .map(|name| Path::new(BREW_BIN).join(name))
        .collect();
    for name in NAMES {
        if let Some(version) = python_minor(name) {
            paths.push(Path::new(FRAMEWORKS).join(version).join("bin").join(name));
        }
    }
    paths
}

#[cfg(target_os = "linux")]
pub fn allowed_launcher(path: &Path) -> bool {
    path.parent() == Some(Path::new(BIN))
}

#[cfg(target_os = "macos")]
pub fn allowed_launcher(path: &Path) -> bool {
    framework_prefix(path).is_some()
        || (path.parent() == Some(Path::new(BREW_BIN))
            && path
                .file_name()
                .and_then(|name| name.to_str())
                .is_some_and(|name| name == "python3" || python_minor(name).is_some()))
}

pub fn untrusted_installation() -> io::Error {
    #[cfg(target_os = "linux")]
    let where_to_install = "in /usr/bin";
    #[cfg(target_os = "macos")]
    let where_to_install = "from Homebrew (Apple Silicon) or python.org";
    io::Error::new(
        io::ErrorKind::PermissionDenied,
        format!("Identity gateways require a system CPython {where_to_install}."),
    )
}

fn python_minor(name: &str) -> Option<&str> {
    let version = name.strip_prefix("python")?;
    let version = version.strip_suffix('t').unwrap_or(version);
    let (major, minor) = version.split_once('.')?;
    (major == "3" && !minor.is_empty() && minor.bytes().all(|byte| byte.is_ascii_digit()))
        .then_some(version)
}

#[cfg(target_os = "macos")]
fn framework_prefix(executable: &Path) -> Option<&Path> {
    let version = python_minor(executable.file_name()?.to_str()?)?;
    let bin = executable.parent()?;
    if bin.file_name()? != "bin" {
        return None;
    }
    let prefix = bin.parent()?;
    if prefix == Path::new(FRAMEWORKS).join(version) {
        return Some(prefix);
    }
    let rest = prefix.strip_prefix(BREW_CELLAR).ok()?;
    let mut parts = rest.iter();
    let formula = parts.next()?.to_str()?;
    let release = parts.next()?.to_str()?;
    (formula.strip_prefix("python@") == Some(version)
        && release
            .strip_prefix(version)
            .is_some_and(|tail| tail.starts_with('.'))
        && parts.eq(["Frameworks", "Python.framework", "Versions", version]))
    .then_some(prefix)
}

/// A canonical system executable and the only paths it needs for probing.
#[derive(Debug)]
pub struct Installation {
    executable: PathBuf,
    prefix: PathBuf,
    read_only: PathBuf,
    exec_root: PathBuf,
    exec_files: Vec<PathBuf>,
}

impl Installation {
    #[cfg(target_os = "linux")]
    pub fn of(executable: PathBuf) -> io::Result<Self> {
        if !allowed_launcher(&executable) {
            return Err(untrusted_installation());
        }
        let name = executable
            .file_name()
            .and_then(|name| name.to_str())
            .filter(|name| python_minor(name).is_some())
            .ok_or_else(untrusted_installation)?;
        let stdlib = Path::new(PREFIX).join("lib").join(name);
        let real = stdlib.canonicalize()?;
        if !real.is_dir() {
            return Err(io::Error::other(format!(
                "invalid interpreter path {}",
                stdlib.display()
            )));
        }
        if real != stdlib {
            return Err(untrusted_installation());
        }
        Ok(Self {
            exec_files: vec![executable.clone()],
            executable,
            prefix: PREFIX.into(),
            read_only: stdlib,
            exec_root: BIN.into(),
        })
    }

    #[cfg(target_os = "macos")]
    pub fn of(executable: PathBuf) -> io::Result<Self> {
        let prefix = framework_prefix(&executable).ok_or_else(untrusted_installation)?;
        // A framework launcher may re-exec the app binary, but no other program.
        let exec_files = framework_app(prefix).into_iter().collect();
        Ok(Self {
            prefix: prefix.to_owned(),
            read_only: prefix.to_owned(),
            exec_root: executable.clone(),
            executable,
            exec_files,
        })
    }

    pub fn read_only(&self) -> &Path {
        &self.read_only
    }

    pub fn exec_root(&self) -> &Path {
        &self.exec_root
    }

    pub fn exec_files(&self) -> &[PathBuf] {
        &self.exec_files
    }

    pub fn probe_command(&self) -> Command {
        let mut command = Command::new(&self.executable);
        command.args(["-I", "-S", "-B", "-c", PROBE]);
        command
    }

    /// Accept only paths in the installation resolved before running the probe.
    pub fn decode_probe(self, output: &str) -> io::Result<Metadata> {
        let mut info = decode(output, IMPLEMENTATION)?;
        if !self.accepts(&info) {
            return Err(untrusted_installation());
        }
        info.executable = self.executable;
        info.prefix = self.prefix.clone();
        info.base_prefix = self.prefix;
        Ok(info)
    }

    #[cfg(target_os = "linux")]
    fn accepts(&self, info: &Metadata) -> bool {
        info.executable == self.executable
            && info.prefix == self.prefix
            && info.base_prefix == self.prefix
    }

    #[cfg(target_os = "macos")]
    fn accepts(&self, info: &Metadata) -> bool {
        let is_prefix = |path: &Path| {
            path.canonicalize()
                .is_ok_and(|real| real == self.prefix && real.is_dir())
        };
        info.executable.canonicalize().is_ok_and(|real| {
            real.is_file() && (real == self.executable || self.exec_files.contains(&real))
        }) && is_prefix(&info.prefix)
            && is_prefix(&info.base_prefix)
    }
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;

    #[test]
    fn recognizes_system_launchers() {
        assert!(allowed_launcher(Path::new("/opt/homebrew/bin/python3.14")));
        assert!(allowed_launcher(Path::new(
            "/Library/Frameworks/Python.framework/Versions/3.13/bin/python3.13",
        )));
        assert!(!allowed_launcher(Path::new("/opt/homebrew/var/python3.14")));
        assert!(!allowed_launcher(Path::new("/usr/bin/python3")));
        assert!(!allowed_launcher(Path::new(
            "/opt/homebrew/bin/python-unsafe"
        )));
    }

    #[test]
    fn limits_probe_boot_grants_to_one_concrete_framework() {
        let prefix = Path::new(
            "/opt/homebrew/Cellar/python@3.14/3.14.5/Frameworks/Python.framework/Versions/3.14",
        );
        let entry = prefix.join("bin/python3.14");
        let installation = Installation::of(entry.clone()).unwrap();
        assert_eq!(installation.prefix, prefix);
        assert_eq!(installation.read_only(), prefix);
        assert_eq!(installation.exec_root(), entry);
        assert!(Installation::of("/Users/me/.venv/bin/python3.14".into()).is_err());
        assert!(Installation::of("/opt/homebrew/bin/python3.14".into()).is_err());
        assert!(Installation::of(prefix.join("bin/python3.13")).is_err());
    }
}
