//! Select Python on the host. A runtime package never supplies a probe program.

use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    env, fmt, fs,
    io::{self, Read},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{Arc, LazyLock, Mutex, PoisonError, mpsc},
    thread,
    time::{Duration, Instant},
};
use vis_guest::native::{Package, PythonInterpreter};
use vis_guest::runtime::package::Interpreter;

const SETTING: &str = "runtime_settings.python.interpreter";
const PROBE: &str = "import sys,json;print(json.dumps({'version':list(sys.version_info[:3]),'prefix':sys.prefix,'base_prefix':sys.base_prefix,'executable':sys.executable,'gil':getattr(sys,'_is_gil_enabled',lambda:True)()}))";
const PROBE_TIMEOUT: Duration = Duration::from_secs(2);

#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
struct Key {
    minimum: (u32, u32),
    configured: Option<PathBuf>,
}

#[derive(Debug)]
pub(super) struct Unavailable(String);

impl fmt::Display for Unavailable {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(&self.0)
    }
}

impl std::error::Error for Unavailable {}

type Selection = Result<Arc<PythonInterpreter>, String>;
static CACHE: LazyLock<Mutex<BTreeMap<Key, Selection>>> = LazyLock::new(Mutex::default);

fn setting(raw: &Value) -> io::Result<Option<PathBuf>> {
    let Some(value) = raw.pointer("/runtime_settings/python/interpreter") else {
        return Ok(None);
    };
    value
        .as_str()
        .map(PathBuf::from)
        .filter(|path| path.is_absolute())
        .map(Some)
        .ok_or_else(|| io::Error::other(format!("Set {SETTING} to an absolute executable path.")))
}

/// Bind the interpreter to a package, leaving its archive identity alone.
pub(in crate::host) fn bind(package: Package, raw: &Value) -> io::Result<Package> {
    if let Some(spec) = &package.descriptor().interpreter {
        let python = resolve(spec, raw)?;
        return Ok(package.with_python(python));
    }
    Ok(package)
}

pub(in crate::host) async fn bind_scope(
    package: Arc<Package>,
    home: &Path,
) -> io::Result<Arc<Package>> {
    if package.descriptor().interpreter.is_none() || package.python().is_some() {
        return Ok(package);
    }
    let raw = machine_config(home).await?;
    let bound = crate::host::spawn_blocking(move || bind(package.as_ref().clone(), &raw))
        .await
        .map_err(io::Error::other)??;
    Ok(Arc::new(bound))
}

/// Bind from the machine config in a synchronous CLI or rebuild thread.
pub(in crate::host) fn bind_local(package: Package, home: &Path) -> io::Result<Package> {
    if package.descriptor().interpreter.is_none() {
        return Ok(package);
    }
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    let raw = tokio::task::LocalSet::new().block_on(&rt, machine_config(home))?;
    bind(package, &raw)
}

pub(in crate::host) async fn machine_config(home: &Path) -> io::Result<Value> {
    use vis_config::{Config, ConfigPaths, ConfigSources};
    let paths = ConfigPaths {
        home: home
            .to_str()
            .ok_or_else(|| io::Error::other("Use a UTF-8 Vis home path."))?
            .into(),
        root: None,
    };
    // Probing runs outside the jail. Never take an executable from a project file.
    Config::read(
        std::rc::Rc::new(crate::config::NativeConfigFiles::default()),
        paths,
        ConfigSources::default(),
    )
    .await
    .map(|config| config.global_raw())
    .map_err(io::Error::other)
}

pub(super) fn resolve(spec: &Interpreter, raw: &Value) -> io::Result<Arc<PythonInterpreter>> {
    let minimum = spec
        .minimum()
        .ok_or_else(|| io::Error::other("Invalid Python minimum version."))?;
    let unavailable = |message| io::Error::other(Unavailable(message));
    let configured = setting(raw).map_err(|error| {
        unavailable(format!(
            "Python {}.{} or newer is required. {error}",
            minimum.0, minimum.1
        ))
    })?;
    let key = Key {
        minimum,
        configured,
    };
    let mut cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
    cache
        .entry(key)
        .or_insert_with_key(|key| {
            let candidates = key.configured.as_ref().map_or_else(search, |path| {
                vec![Candidate {
                    path: path.clone(),
                    launcher: false,
                }]
            });
            select(key.minimum, candidates, probe).map(Arc::new)
        })
        .clone()
        .map_err(unavailable)
}

#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
struct Candidate {
    path: PathBuf,
    launcher: bool,
}

fn names_in(names: &[&str], dirs: &[PathBuf]) -> Vec<Candidate> {
    names
        .iter()
        .flat_map(|name| {
            dirs.iter().map(move |dir| Candidate {
                path: dir.join(name),
                launcher: *name == "py.exe",
            })
        })
        .collect()
}

fn search() -> Vec<Candidate> {
    let path = env::var_os("PATH").unwrap_or_default();
    let mut dirs: Vec<_> = env::split_paths(&path)
        .filter(|dir| dir.is_absolute())
        .collect();
    #[cfg(windows)]
    {
        dirs.extend(env::var_os("SystemRoot").map(PathBuf::from));
        names_in(&["py.exe", "python.exe"], &dirs)
    }
    #[cfg(unix)]
    {
        dirs.extend([
            PathBuf::from("/opt/homebrew/bin"),
            PathBuf::from("/usr/local/bin"),
        ]);
        let mut framework: Vec<_> = fs::read_dir("/Library/Frameworks/Python.framework/Versions")
            .into_iter()
            .flatten()
            .filter_map(Result::ok)
            .map(|entry| entry.path().join("bin"))
            .collect();
        framework.sort_unstable();
        dirs.extend(framework);
        dirs.push(PathBuf::from("/usr/bin"));
        names_in(
            &["python3.14", "python3.13", "python3.12", "python3"],
            &dirs,
        )
    }
}

fn select(
    minimum: (u32, u32),
    candidates: Vec<Candidate>,
    mut probe: impl FnMut(&Candidate) -> io::Result<Option<PythonInterpreter>>,
) -> Result<PythonInterpreter, String> {
    let mut seen = Vec::new();
    let mut tried = BTreeSet::new();
    for candidate in candidates {
        if !tried.insert(candidate.path.clone()) {
            continue;
        }
        let path = candidate.path.display();
        match probe(&candidate) {
            Ok(Some(info)) if (info.version[0], info.version[1]) >= minimum => return Ok(info),
            Ok(Some(info)) => {
                let [a, b, c] = info.version;
                seen.push(format!("{path} ({a}.{b}.{c})"));
            }
            Ok(None) => (),
            Err(error) => seen.push(format!("{path} ({error})")),
        }
    }
    let seen = if seen.is_empty() {
        "none".into()
    } else {
        seen.join(", ")
    };
    let (a, b) = minimum;
    Err(format!(
        "Python {a}.{b} or newer is required. Candidates found: {seen}. Set {SETTING} to an absolute Python path."
    ))
}

fn probe(candidate: &Candidate) -> io::Result<Option<PythonInterpreter>> {
    match fs::metadata(&candidate.path) {
        Ok(meta) if meta.is_file() => (),
        Ok(_) => return Err(io::Error::other("not a file")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    }
    let mut command = Command::new(&candidate.path);
    if candidate.launcher {
        command.arg("-3");
    }
    command.args(["-I", "-S", "-c", PROBE]);
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt as _;
        command.creation_flags(0x0800_0000); // CREATE_NO_WINDOW
    }
    let probe_json = probe_output(&mut command)?;
    let info: Value = serde_json::from_str(&probe_json).map_err(io::Error::other)?;
    let version: [u32; 3] =
        serde_json::from_value(info.get("version").cloned().unwrap_or_default())
            .map_err(io::Error::other)?;
    let path = |key: &str| {
        info.get(key)
            .and_then(Value::as_str)
            .map(Path::new)
            .ok_or_else(|| io::Error::other(format!("missing probe field {key}")))
    };
    Ok(Some(PythonInterpreter {
        executable: real_path(path("executable")?, Path::is_file)?,
        prefix: real_path(path("prefix")?, Path::is_dir)?,
        base_prefix: real_path(path("base_prefix")?, Path::is_dir)?,
        version,
        gil: info
            .get("gil")
            .and_then(Value::as_bool)
            .ok_or_else(|| io::Error::other("missing probe field gil"))?,
        probe_json,
    }))
}

fn real_path(path: &Path, valid: impl FnOnce(&Path) -> bool) -> io::Result<PathBuf> {
    if !path.is_absolute() {
        return Err(io::Error::other("probe returned a relative path"));
    }
    #[cfg(unix)]
    let real = path.canonicalize()?;
    #[cfg(windows)]
    let real = crate::compat::fs::canonicalize(path)?;
    if real.parent().is_some() && valid(&real) {
        return Ok(real);
    }
    Err(io::Error::other(format!(
        "invalid interpreter path {}",
        path.display()
    )))
}

fn probe_output(command: &mut Command) -> io::Result<String> {
    let start = Instant::now();
    let mut child = command
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("no Python probe output"))?;
    let (send, receive) = mpsc::sync_channel(1);
    let result = (|| {
        thread::Builder::new()
            .name("vis-python-probe".into())
            .spawn(move || {
                let mut text = String::new();
                let result = stdout
                    .take(16 * 1024)
                    .read_to_string(&mut text)
                    .map(|_| text);
                drop(send.send(result));
            })?;
        wait_for_probe(&mut child, &receive, start)
    })();
    if result.is_err() {
        drop(child.kill());
        drop(child.wait());
    }
    result
}

fn wait_for_probe(
    child: &mut std::process::Child,
    receive: &mpsc::Receiver<io::Result<String>>,
    start: Instant,
) -> io::Result<String> {
    let timeout = || io::Error::new(io::ErrorKind::TimedOut, "probe timed out");
    loop {
        if let Some(status) = child.try_wait()? {
            if !status.success() {
                return Err(io::Error::other(format!("probe returned {status}")));
            }
            return receive
                .recv_timeout(PROBE_TIMEOUT.saturating_sub(start.elapsed()))
                .map_err(|_| timeout())?
                .map(|text| text.trim().into());
        }
        if start.elapsed() >= PROBE_TIMEOUT {
            return Err(timeout());
        }
        thread::sleep(Duration::from_millis(10));
    }
}

/// Prepared extension environments depend on the Python ABI, not its patch release.
pub(in crate::host) fn approval_version(package: &Package) -> String {
    let version = &package.descriptor().version;
    abi(package).map_or_else(|| version.clone(), |abi| format!("{version}+python-{abi}"))
}

pub(in crate::host) fn abi(package: &Package) -> Option<String> {
    let python = package.python()?;
    let [major, minor, _] = python.version;
    Some(format!("{major}.{minor}-gil-{}", python.gil))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn info(version: [u32; 3], gil: bool) -> PythonInterpreter {
        PythonInterpreter {
            executable: "/system/python/bin/python".into(),
            prefix: "/system/python-env".into(),
            base_prefix: "/system/python".into(),
            version,
            gil,
            probe_json: "{}".into(),
        }
    }

    #[test]
    fn probes_by_name_then_by_directory_and_skips_an_old_python() {
        let dirs = [PathBuf::from("path"), PathBuf::from("fallback")];
        let candidates = names_in(&["python3.14", "python3.12", "python3"], &dirs);
        let mut visited = Vec::new();
        let chosen = select((3, 12), candidates, |candidate| {
            visited.push(candidate.path.clone());
            Ok(match visited.len() {
                2 => Some(info([3, 9, 6], true)),
                4 => Some(info([3, 12, 1], false)),
                _ => None,
            })
        })
        .unwrap();
        assert_eq!(
            visited,
            [
                dirs[0].join("python3.14"),
                dirs[1].join("python3.14"),
                dirs[0].join("python3.12"),
                dirs[1].join("python3.12")
            ]
        );
        assert_eq!(chosen.version, [3, 12, 1]);
        assert!(!chosen.gil);
    }

    #[test]
    fn reports_the_candidates_and_the_fix_when_none_can_run() {
        let error = select((3, 12), names_in(&["python3"], &["system".into()]), |_| {
            Ok(Some(info([3, 9, 6], true)))
        })
        .unwrap_err();
        assert!(error.contains("Python 3.12 or newer"), "{error}");
        assert!(error.contains("python3 (3.9.6)"), "{error}");
        assert!(error.contains(SETTING), "{error}");
    }

    #[test]
    fn a_relative_override_is_not_executed() {
        assert!(
            setting(&json!({"runtime_settings":{"python":{"interpreter":"./python"}}})).is_err()
        );
    }

    #[test]
    #[ignore = "Set VIS_TEST_SYSTEM_PYTHON to a system interpreter"]
    fn probes_the_configured_interpreter_and_caches_the_result() {
        let path = PathBuf::from(env::var_os("VIS_TEST_SYSTEM_PYTHON").unwrap());
        let spec = Interpreter {
            token: "python".into(),
            min_version: "3.12".into(),
        };
        let configured = json!({"runtime_settings":{"python":{"interpreter":path}}});
        let first = resolve(&spec, &configured).unwrap();
        let second = resolve(&spec, &configured).unwrap();
        assert_eq!(first.executable, real_path(&path, Path::is_file).unwrap());
        assert!(first.base_prefix.is_dir());
        assert!(Arc::ptr_eq(&first, &second));
        let output = Command::new(&first.executable)
            .args(["-I", "-B", "-c", "import ssl, sys; print(sys.version)"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    }
}
