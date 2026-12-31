//! Bind the distribution CPython with a private, offline probe on identity gateways.

use super::{
    Candidate, Descriptor, IMPLEMENTATION, InterpreterCache, Key, Kind, PROBE, PROBE_TIMEOUT,
    Package, ProbeStamp, PythonInterpreter, SYSTEM, SystemInterpreter, cached_interpreter,
    candidates, decode, names_in, real_path, select, setting,
};
use serde_json::Value;
use std::{
    io,
    path::{Path, PathBuf},
    process::Command,
    sync::{Arc, LazyLock, Mutex, PoisonError},
    time::Instant,
};
use vis_policy::Profile;
use vis_tools::jail::{Jail, Launcher};

#[cfg(target_os = "linux")]
const BIN: &str = "/usr/bin";
#[cfg(target_os = "linux")]
const PREFIX: &str = "/usr";
#[cfg(target_os = "macos")]
const BREW_BIN: &str = "/opt/homebrew/bin";
#[cfg(target_os = "macos")]
const BREW_CELLAR: &str = "/opt/homebrew/Cellar";
#[cfg(target_os = "macos")]
const FRAMEWORKS: &str = "/Library/Frameworks/Python.framework/Versions";
const NAMES: &[&str] = &["python3", "python3.14", "python3.13", "python3.12"];
static CACHE: LazyLock<Mutex<InterpreterCache>> = LazyLock::new(Mutex::default);

pub(super) fn supports(descriptor: &Descriptor) -> bool {
    descriptor.id == SYSTEM
        && descriptor.language == SYSTEM
        && descriptor.session.is_some()
        && descriptor
            .interpreter
            .as_ref()
            .is_some_and(|spec| spec.token == SYSTEM)
}

pub(super) fn bind(package: Arc<Package>, raw: &Value) -> io::Result<Arc<Package>> {
    let minimum = package
        .descriptor()
        .interpreter
        .as_ref()
        .and_then(vis_contract::package::Interpreter::minimum)
        .ok_or_else(|| io::Error::other("Invalid system interpreter minimum version."))?;
    let configured = setting(SYSTEM, raw)?;
    if let Some(path) = configured.as_deref()
        && !allowed_launcher(path)
    {
        return Err(untrusted_installation());
    }
    let key = Key {
        minimum,
        configured,
    };
    let mut cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
    let interpreter = if let Some(cached) = cached_interpreter(&cache, &key) {
        Arc::clone(cached)
    } else {
        cache.remove(&key);
        let resources = super::super::gateway_resources()?;
        let (_, directory) = super::super::jailed_scratch()?;
        let scratch = super::super::ScratchDir(directory);
        let jail = Jail::load(&resources, &scratch.0)?;
        let launcher = Launcher::new(
            jail,
            |_: &_| Ok(Profile::default()),
            scratch.0.clone(),
            scratch.0.clone(),
        );
        let paths = candidates(key.configured.as_deref(), search);
        let mut stamp = None;
        let interpreter = select(Kind::Python, SYSTEM, minimum, paths, |candidate| {
            stamp = ProbeStamp::read(&candidate.path, true);
            probe(&launcher, &scratch.0, candidate)
                .map(|result| result.map(SystemInterpreter::Python))
        })
        .map_err(io::Error::other)?;
        let interpreter = Arc::new(interpreter);
        if let Some(stamp) = stamp
            && stamp.binary.executable == interpreter.executable()
            && ProbeStamp::read(&stamp.binary.path, true).as_ref() == Some(&stamp)
        {
            cache.insert(key, (stamp, Arc::clone(&interpreter)));
        }
        interpreter
    };
    Ok(Arc::new(
        Arc::unwrap_or_clone(package).with_interpreter(interpreter),
    ))
}

#[cfg(all(test, target_os = "macos"))]
#[test]
fn macos_recognizes_system_python_launchers() {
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

#[cfg(all(test, target_os = "macos"))]
#[test]
fn macos_limits_probe_boot_grants_to_one_concrete_framework() {
    let prefix = Path::new(
        "/opt/homebrew/Cellar/python@3.14/3.14.5/Frameworks/Python.framework/Versions/3.14",
    );
    let entry = prefix.join("bin/python3.14");
    let installation = Installation::of(&entry).unwrap();
    assert_eq!(installation.prefix, prefix);
    assert_eq!(installation.profile.read_only, [prefix]);
    assert_eq!(
        installation.profile.exec_root.as_deref(),
        Some(entry.as_path())
    );
    assert!(installation.profile.read_write.is_empty());
    assert!(installation.profile.explicit_env);
    assert_eq!(installation.profile.egress, vis_policy::Egress::Off);
    assert!(Installation::of(Path::new("/Users/me/.venv/bin/python3.14")).is_err());
    assert!(Installation::of(Path::new("/opt/homebrew/bin/python3.14")).is_err());
    assert!(Installation::of(&prefix.join("bin/python3.13")).is_err());
}

#[cfg(target_os = "linux")]
fn search() -> Vec<Candidate> {
    names_in(NAMES, &[BIN.into()])
}

#[cfg(target_os = "macos")]
fn search() -> Vec<Candidate> {
    let mut paths = names_in(NAMES, &[BREW_BIN.into()]);
    for name in NAMES {
        if let Some(version) = python_minor(name) {
            let bin = Path::new(FRAMEWORKS).join(version).join("bin");
            paths.extend(names_in(&[name], &[bin]));
        }
    }
    paths
}

#[cfg(target_os = "linux")]
fn allowed_launcher(path: &Path) -> bool {
    path.parent() == Some(Path::new(BIN))
}

#[cfg(target_os = "macos")]
fn allowed_launcher(path: &Path) -> bool {
    framework_prefix(path).is_some()
        || (path.parent() == Some(Path::new(BREW_BIN))
            && path
                .file_name()
                .and_then(|name| name.to_str())
                .is_some_and(|name| name == "python3" || python_minor(name).is_some()))
}

fn untrusted_installation() -> io::Error {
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

struct Installation {
    prefix: PathBuf,
    profile: Profile,
}

impl Installation {
    #[cfg(target_os = "linux")]
    fn of(executable: &Path) -> io::Result<Self> {
        if !allowed_launcher(executable) {
            return Err(untrusted_installation());
        }
        let name = executable
            .file_name()
            .and_then(|name| name.to_str())
            .filter(|name| python_minor(name).is_some())
            .ok_or_else(untrusted_installation)?;
        let stdlib = Path::new(PREFIX).join("lib").join(name);
        if real_path(&stdlib, Path::is_dir)? != stdlib {
            return Err(untrusted_installation());
        }
        Ok(Self {
            prefix: PREFIX.into(),
            profile: Profile {
                read_only: vec![stdlib],
                exec_root: Some(BIN.into()),
                exec_files: vec![executable.to_owned()],
                explicit_env: true,
                ..Profile::default()
            },
        })
    }

    #[cfg(target_os = "macos")]
    fn of(executable: &Path) -> io::Result<Self> {
        let prefix = framework_prefix(executable).ok_or_else(untrusted_installation)?;
        // A framework launcher may re-exec the Python.app binary. Do not follow
        // a symbolic link here or allow any other Homebrew executable or tree.
        let app = prefix.join("Resources/Python.app/Contents/MacOS/Python");
        let exec_files = (real_path(&app, Path::is_file).as_ref().ok() == Some(&app))
            .then_some(app)
            .into_iter()
            .collect();
        Ok(Self {
            prefix: prefix.to_owned(),
            profile: Profile {
                read_only: vec![prefix.to_owned()],
                exec_root: Some(executable.to_owned()),
                exec_files,
                explicit_env: true,
                ..Profile::default()
            },
        })
    }

    fn accepts(&self, info: &vis_python_runtime::Metadata, executable: &Path) -> bool {
        #[cfg(target_os = "linux")]
        return info.executable == executable
            && info.prefix == self.prefix
            && info.base_prefix == self.prefix;
        #[cfg(target_os = "macos")]
        {
            let is_prefix =
                |path: &Path| real_path(path, Path::is_dir).is_ok_and(|real| real == self.prefix);
            real_path(&info.executable, Path::is_file)
                .is_ok_and(|real| real == executable || self.profile.exec_files.contains(&real))
                && is_prefix(&info.prefix)
                && is_prefix(&info.base_prefix)
        }
    }
}

fn probe(
    launcher: &Launcher,
    scratch: &Path,
    candidate: &Candidate,
) -> io::Result<Option<PythonInterpreter>> {
    let executable = match real_path(&candidate.path, Path::is_file) {
        Ok(path) => path,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    };
    let installation = Installation::of(&executable)?;
    let mut command = Command::new(&executable);
    command
        .env_clear()
        .current_dir(scratch)
        .args(["-I", "-S", "-B", "-c", PROBE]);
    let (output, status) = launcher.confined_output(
        command,
        &installation.profile,
        Instant::now()
            .checked_add(PROBE_TIMEOUT)
            .ok_or_else(|| io::Error::other("Invalid interpreter probe deadline"))?,
        16 * 1024,
    )?;
    if !status.success() {
        return Err(io::Error::other(format!(
            "Jailed CPython probe returned {status}."
        )));
    }
    let probe_json = String::from_utf8(output).map_err(io::Error::other)?;
    let info = decode(&probe_json, IMPLEMENTATION)?;
    // Probe output is data, not authority to grant any additional host paths.
    if !installation.accepts(&info, &executable) {
        return Err(untrusted_installation());
    }
    Ok(Some(PythonInterpreter {
        executable,
        prefix: installation.prefix.clone(),
        base_prefix: installation.prefix,
        version: info.version,
        gil: info.gil,
        probe_json,
    }))
}
