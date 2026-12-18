//! Select system interpreters on the host, using only host-defined probes.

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
use vis_guest::native::{Package, PythonInterpreter, SystemInterpreter};
use vis_guest::runtime::package::Interpreter;
#[cfg(windows)]
pub(super) use vis_python_runtime::windows::prepare_shell;

// A first interpreter start on a fresh Windows machine took 4 s in CI. Only a hung interpreter waits this long.
const PROBE_TIMEOUT: Duration = Duration::from_secs(15);
pub(super) const BB_TOKEN: &str = "bb";

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Kind {
    Python,
    Bb,
}

impl Kind {
    fn setting(self) -> &'static str {
        match self {
            Self::Python => "runtime_settings.python.interpreter",
            Self::Bb => "runtime_settings.bb.interpreter",
        }
    }

    fn requirement(self, [major, minor, patch]: [u32; 3]) -> String {
        match self {
            Self::Python => format!("Python {major}.{minor} or newer is required."),
            Self::Bb => format!("Babashka (bb) {major}.{minor}.{patch} or newer is required."),
        }
    }
}

#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
struct Key {
    minimum: [u32; 3],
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

#[derive(PartialEq, Eq)]
struct ExecutableStamp {
    path: PathBuf,
    executable: PathBuf,
    dev: u64,
    ino: u64,
    len: u64,
    modified: std::time::SystemTime,
    changed: (i64, i64),
}

impl ExecutableStamp {
    fn read(path: &Path) -> Option<Self> {
        #[cfg(windows)]
        use crate::compat::fs::MetadataExt;
        #[cfg(unix)]
        use std::os::unix::fs::MetadataExt;

        let executable = real_path(path, Path::is_file).ok()?;
        let meta = fs::metadata(&executable).ok()?;
        Some(Self {
            path: path.into(),
            executable,
            dev: meta.dev(),
            ino: meta.ino(),
            len: meta.len(),
            modified: meta.modified().ok()?,
            changed: (meta.ctime(), meta.ctime_nsec()),
        })
    }
}

type InterpreterCache = BTreeMap<Key, (ExecutableStamp, Arc<SystemInterpreter>)>;
static CACHE: LazyLock<Mutex<InterpreterCache>> = LazyLock::new(Mutex::default);

fn setting(kind: Kind, raw: &Value) -> io::Result<Option<PathBuf>> {
    let key = match kind {
        Kind::Python => SYSTEM,
        Kind::Bb => "bb",
    };
    let Some(value) = raw
        .get("runtime_settings")
        .and_then(|settings| settings.get(key))
        .and_then(|settings| settings.get("interpreter"))
    else {
        return Ok(None);
    };
    value
        .as_str()
        .map(PathBuf::from)
        .filter(|path| path.is_absolute())
        .map(Some)
        .ok_or_else(|| {
            io::Error::other(format!(
                "Set {} to an absolute executable path.",
                kind.setting()
            ))
        })
}

/// Bind the interpreter to a package, leaving its archive identity alone.
pub(in crate::host) fn bind(package: Package, raw: &Value) -> io::Result<Package> {
    if let Some(spec) = &package.descriptor().interpreter {
        let interpreter = resolve(spec, raw)?;
        return Ok(package.with_interpreter(interpreter));
    }
    Ok(package)
}

const SYSTEM: &str = "python";
const IMPLEMENTATION: &str = "cpython";
pub(super) const PORTABLE: &str = "micropython";

// Only new, extension-free sessions can opt in. Never retry a failed launch,
// change a stored session, or bypass a machine interpreter override.
fn bind_new(
    primary: Package,
    raw: &Value,
    portable: Option<Arc<Package>>,
) -> io::Result<Arc<Package>> {
    let Some(portable) = portable.filter(|candidate| {
        let d = primary.descriptor();
        let alt = candidate.descriptor();
        d.id == SYSTEM
            && d.interpreter
                .as_ref()
                .is_some_and(|spec| spec.token == d.id)
            && raw
                .get("runtime_settings")
                .and_then(|settings| settings.get(&d.id))
                .and_then(|options| options.get("fallback"))
                .is_none_or(|value| value == PORTABLE)
            && matches!(setting(Kind::Python, raw), Ok(None))
            && alt.id == PORTABLE
            && alt.language == d.language
            && alt.interpreter.is_none()
            && alt.session.is_some()
            && super::can_run(candidate)
    }) else {
        return bind(primary, raw).map(Arc::new);
    };
    match bind(primary, raw) {
        Ok(package) => Ok(Arc::new(package)),
        Err(error)
            if error
                .get_ref()
                .is_some_and(|cause| cause.is::<Unavailable>()) =>
        {
            Ok(portable)
        }
        Err(error) => Err(error),
    }
}

pub(in crate::host) async fn bind_scope(
    package: Arc<Package>,
    home: &Path,
) -> io::Result<Arc<Package>> {
    bind_session(package, home, None).await
}

pub(super) async fn bind_session(
    package: Arc<Package>,
    home: &Path,
    portable: Option<Arc<Package>>,
) -> io::Result<Arc<Package>> {
    if package.descriptor().interpreter.is_none() || package.interpreter().is_some() {
        return Ok(package);
    }
    let raw = machine_config(home).await?;
    crate::host::spawn_blocking(move || bind_new(package.as_ref().clone(), &raw, portable))
        .await
        .map_err(io::Error::other)?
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

fn resolve(spec: &Interpreter, raw: &Value) -> io::Result<Arc<SystemInterpreter>> {
    let minimum = spec
        .minimum()
        .ok_or_else(|| io::Error::other("Invalid system interpreter minimum version."))?;
    let kind = if spec.token == BB_TOKEN {
        Kind::Bb
    } else {
        Kind::Python
    };
    let unavailable = |message| io::Error::other(Unavailable(message));
    let configured = setting(kind, raw)
        .map_err(|error| unavailable(format!("{} {error}", kind.requirement(minimum))))?;
    let key = Key {
        minimum,
        configured,
    };
    let paths = || candidates(key.configured.as_deref(), || search(kind));
    // Reprobe bb for new approvals so an in-place upgrade cannot keep old grants.
    if kind == Kind::Bb {
        return select(kind, minimum, paths(), |candidate| probe(kind, candidate))
            .map(Arc::new)
            .map_err(unavailable);
    }
    let mut cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some((stamp, interpreter)) = cache.get(&key)
        && ExecutableStamp::read(&stamp.path).as_ref() == Some(stamp)
    {
        return Ok(Arc::clone(interpreter));
    }
    cache.remove(&key);
    let mut stamp = None;
    let interpreter = select(kind, minimum, paths(), |candidate| {
        stamp = if candidate.launcher {
            None
        } else {
            ExecutableStamp::read(&candidate.path)
        };
        probe(kind, candidate)
    })
    .map(Arc::new)
    .map_err(unavailable)?;
    // Launchers and wrappers may select a different interpreter on each run.
    if let Some(stamp) = stamp
        && stamp.executable == interpreter.executable()
        && ExecutableStamp::read(&stamp.path).as_ref() == Some(&stamp)
    {
        cache.insert(key, (stamp, Arc::clone(&interpreter)));
    }
    Ok(interpreter)
}

fn candidates(
    configured: Option<&Path>,
    search: impl FnOnce() -> Vec<Candidate>,
) -> Vec<Candidate> {
    configured.map_or_else(search, |path| {
        vec![Candidate {
            path: path.into(),
            launcher: false,
        }]
    })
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

fn search(kind: Kind) -> Vec<Candidate> {
    let mut dirs: Vec<_> = crate::shell_profile::paths()
        .into_iter()
        .filter(|dir| dir.is_absolute())
        .collect();
    if kind == Kind::Bb {
        return bb_search(dirs);
    }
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

#[cfg(unix)]
fn bb_search(dirs: Vec<PathBuf>) -> Vec<Candidate> {
    let home = env::var_os("HOME").map(PathBuf::from);
    names_in(&["bb"], &bb_dirs(dirs, home.as_deref()))
}

#[cfg(unix)]
fn bb_dirs(mut dirs: Vec<PathBuf>, home: Option<&Path>) -> Vec<PathBuf> {
    dirs.extend([
        PathBuf::from("/opt/homebrew/bin"),
        PathBuf::from("/usr/local/bin"),
    ]);
    dirs.extend(
        home.filter(|home| home.is_absolute())
            .map(|home| home.join(".local/bin")),
    );
    dirs
}

#[cfg(windows)]
fn bb_search(mut dirs: Vec<PathBuf>) -> Vec<Candidate> {
    let scoop = env::var_os("SCOOP")
        .map(PathBuf::from)
        .or_else(|| env::var_os("USERPROFILE").map(|home| PathBuf::from(home).join("scoop")));
    dirs.extend(scoop.map(|root| root.join("apps/babashka/current")));
    dirs.extend(
        env::var_os("SCOOP_GLOBAL").map(|root| PathBuf::from(root).join("apps/babashka/current")),
    );
    dirs.extend(
        env::var_os("LOCALAPPDATA").map(|root| PathBuf::from(root).join("Microsoft/WinGet/Links")),
    );
    dirs.extend(env::var_os("ProgramFiles").map(|root| PathBuf::from(root).join("WinGet/Links")));
    dirs.retain(|dir| dir.is_absolute());
    names_in(&["bb.exe"], &dirs)
}

fn select(
    kind: Kind,
    minimum: [u32; 3],
    candidates: Vec<Candidate>,
    mut probe: impl FnMut(&Candidate) -> io::Result<Option<SystemInterpreter>>,
) -> Result<SystemInterpreter, String> {
    let mut seen = Vec::new();
    let mut tried = BTreeSet::new();
    for candidate in candidates {
        if !tried.insert(candidate.path.clone()) {
            continue;
        }
        let path = candidate.path.display();
        match probe(&candidate) {
            Ok(Some(info)) if info.version() >= minimum => return Ok(info),
            Ok(Some(info)) => {
                let [a, b, c] = info.version();
                seen.push(format!("{path} ({a}.{b}.{c})"));
            }
            Ok(None) => (),
            Err(error) => seen.push(format!("{path} ({error})")),
        }
    }
    Err(selection_error(kind, minimum, &seen, &tried))
}

fn selection_error(
    kind: Kind,
    minimum: [u32; 3],
    seen: &[String],
    tried: &BTreeSet<PathBuf>,
) -> String {
    let seen = if seen.is_empty() {
        "none".into()
    } else {
        seen.join(", ")
    };
    let fix = match kind {
        Kind::Python => format!("Set {} to an absolute Python path.", kind.setting()),
        Kind::Bb => {
            let searched = tried
                .iter()
                .map(|path| path.display().to_string())
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "Looked for bb at: {searched}. Install Babashka (macOS: brew install borkdude/brew/babashka; Windows: scoop install babashka or winget install Babashka.Babashka; Linux: https://babashka.org), or set {} to an absolute bb path.",
                kind.setting()
            )
        }
    };
    format!(
        "{} Candidates found: {seen}. {fix}",
        kind.requirement(minimum)
    )
}

fn probe(kind: Kind, candidate: &Candidate) -> io::Result<Option<SystemInterpreter>> {
    let candidate = probe_candidate(kind, candidate);
    match fs::metadata(&candidate.path) {
        Ok(meta) if meta.is_file() => (),
        Ok(_) => return Err(io::Error::other("not a file")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    }
    match kind {
        Kind::Python => probe_python(&candidate)
            .map(SystemInterpreter::Python)
            .map(Some),
        Kind::Bb => probe_bb(&candidate.path).map(Some),
    }
}

fn probe_candidate(kind: Kind, candidate: &Candidate) -> Candidate {
    // A standard Scoop shim is a wrapper, not the executable to grant to the jail.
    let path = if cfg!(windows) && kind == Kind::Bb {
        candidate
            .path
            .parent()
            .filter(|dir| dir.ends_with("shims"))
            .and_then(Path::parent)
            .map(|root| root.join("apps/babashka/current/bb.exe"))
            .filter(|path| path.is_file())
    } else {
        None
    };
    Candidate {
        path: path.unwrap_or_else(|| candidate.path.clone()),
        launcher: candidate.launcher,
    }
}

fn probe_bb(path: &Path) -> io::Result<SystemInterpreter> {
    let executable = real_path(path, Path::is_file)?;
    let mut command = Command::new(&executable);
    command.env_clear().arg("--version");
    let text = probe_output(&mut command)?;
    let min_version = text.strip_prefix("babashka v").ok_or_else(|| {
        io::Error::other("expected babashka vMAJOR.MINOR.PATCH from bb --version")
    })?;
    let version = Interpreter {
        token: "bb".into(),
        min_version: min_version.into(),
    }
    .minimum()
    .ok_or_else(|| io::Error::other("bb --version did not report a stable release version"))?;
    Ok(SystemInterpreter::Bb {
        executable,
        version,
    })
}

fn probe_python(candidate: &Candidate) -> io::Result<PythonInterpreter> {
    let mut command = Command::new(&candidate.path);
    if candidate.launcher {
        command.arg("-3");
    }
    use vis_python_runtime::{PROBE, decode};
    command.args(["-I", "-S", "-c", PROBE]);
    let probe_json = probe_output(&mut command)?;
    let info = decode(&probe_json, IMPLEMENTATION)?;
    Ok(PythonInterpreter {
        executable: real_path(&info.executable, Path::is_file)?,
        prefix: real_path(&info.prefix, Path::is_dir)?,
        base_prefix: real_path(&info.base_prefix, Path::is_dir)?,
        version: info.version,
        gil: info.gil,
        probe_json,
    })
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
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt as _;
        command.creation_flags(0x0800_0000); // CREATE_NO_WINDOW
    }

    let start = Instant::now();
    let mut child = command
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::other("no interpreter probe output"))?;
    let (send, receive) = mpsc::sync_channel(1);
    let result = (|| {
        thread::Builder::new()
            .name("vis-interpreter-probe".into())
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

// macOS framework launchers start the app binary from the same install.
pub(in crate::host) fn programs(runtime: &Package) -> Vec<PathBuf> {
    let mut programs: Vec<_> = runtime
        .interpreter_executable()
        .map(Path::to_owned)
        .into_iter()
        .collect();
    if cfg!(target_os = "macos")
        && let Some(info) = runtime.python()
    {
        let prefix = &info.base_prefix;
        let app = prefix.join("Resources/Python.app/Contents/MacOS/Python");
        if info.executable.parent() == Some(prefix.join("bin").as_path())
            && app.is_file()
            && app.canonicalize().is_ok_and(|path| path == app)
        {
            programs.push(app);
        }
    }
    programs
}

/// Prepared extension environments depend on the Python ABI, not its patch release.
pub(in crate::host) fn approval_version(package: &Package) -> String {
    let version = &package.descriptor().version;
    if let Some(bb) = bb_version(package) {
        return format!("{version}+bb-{bb}");
    }
    abi(package).map_or_else(|| version.clone(), |abi| format!("{version}+python-{abi}"))
}

pub(in crate::host) fn abi(package: &Package) -> Option<String> {
    let info = package.python()?;
    let [major, minor, _] = info.version;
    Some(format!("{major}.{minor}-gil-{}", info.gil))
}

pub(in crate::host) fn bb_version(package: &Package) -> Option<String> {
    let SystemInterpreter::Bb {
        version: [major, minor, patch],
        ..
    } = package.interpreter()?.as_ref()
    else {
        return None;
    };
    Some(format!("{major}.{minor}.{patch}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn info(version: [u32; 3], gil: bool) -> SystemInterpreter {
        SystemInterpreter::Python(PythonInterpreter {
            executable: "/system/bin/interpreter".into(),
            prefix: "/system/env".into(),
            base_prefix: "/system".into(),
            version,
            gil,
            probe_json: "{}".into(),
        })
    }

    #[test]
    fn probes_by_name_then_by_directory_and_skips_an_old_python() {
        let dirs = [PathBuf::from("path"), PathBuf::from("fallback")];
        let names = ["python3.14", "python3.12", "python3"];
        let candidates = names_in(&names, &dirs);
        let mut visited = Vec::new();
        let chosen = select(Kind::Python, [3, 12, 0], candidates, |candidate| {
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
                dirs[0].join(names[0]),
                dirs[1].join(names[0]),
                dirs[0].join(names[1]),
                dirs[1].join(names[1])
            ]
        );
        assert_eq!(chosen.version(), [3, 12, 1]);
        assert!(matches!(chosen, SystemInterpreter::Python(info) if !info.gil));
    }

    #[test]
    fn reports_the_candidates_and_the_fix_when_none_can_run() {
        let error = select(
            Kind::Python,
            [3, 12, 0],
            names_in(&["python3"], &["system".into()]),
            |_| Ok(Some(info([3, 9, 6], true))),
        )
        .unwrap_err();
        assert!(error.contains("Python 3.12 or newer"), "{error}");
        assert!(error.contains("python3 (3.9.6)"), "{error}");
        assert!(error.contains(Kind::Python.setting()), "{error}");
    }

    #[test]
    #[cfg(unix)]
    fn explicit_path_rejects_another_implementation_without_fallback() {
        use crate::host::runtime::ScratchDir;
        use std::os::unix::fs::PermissionsExt as _;
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-probe-").unwrap();
        let scratch = ScratchDir(directory);
        let path = scratch.0.join(SYSTEM);
        let reply = json!({
            "implementation":"pypy", "version":[3, 12, 1], "gil":true,
            "executable":path, "prefix":scratch.0, "base_prefix":scratch.0
        });
        fs::write(&path, format!("#!/bin/sh\ncat <<'EOF'\n{reply}\nEOF\n")).unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o700)).unwrap();
        let spec = Interpreter {
            token: SYSTEM.into(),
            min_version: "3.12".into(),
        };
        let configured = json!({"runtime_settings":{(SYSTEM):{"interpreter":path}}});
        let error = resolve(&spec, &configured).unwrap_err().to_string();
        for part in [
            path.to_str().unwrap(),
            IMPLEMENTATION,
            "pypy",
            Kind::Python.setting(),
        ] {
            assert!(error.contains(part), "{error}");
        }
    }

    #[tokio::test]
    #[cfg(unix)]
    async fn new_session_prefers_system_and_respects_override() {
        use crate::host::runtime::ScratchDir;
        use std::os::unix::fs::PermissionsExt as _;
        use vis_guest::native::Target;

        let (_, directory) = crate::host::runtime::scratch::create("vis-select-").unwrap();
        let scratch = ScratchDir(directory);
        let package = |id: &str, minimum: Option<&str>| {
            let root = scratch.0.join(id);
            fs::create_dir(&root).unwrap();
            let exe = root.join("peer");
            fs::write(&exe, "#!/bin/sh\nexit 1\n").unwrap();
            fs::set_permissions(&exe, fs::Permissions::from_mode(0o700)).unwrap();
            let mut descriptor = json!({
                "descriptor_version":3,"id":id,"display_name":id,"version":"1.0.0",
                "language":SYSTEM,"protocols":{"session":2},"roles":["session"],
                "commands":{"session":["peer"]},
                "session":{"tool":{"name":"py3","source_parameter":"code","description":"Run code"},
                "state":{"format_id":"test-data","format_version":1},
                "prompts":{"core":"Run code","capabilities":"Print results"}}
            });
            if let Some(version) = minimum {
                descriptor["interpreter"] = json!({"token":id,"min_version":version});
                descriptor["commands"]["session"] =
                    json!([format!("${{{id}}}"), "${runtime_dir}/peer"]);
            }
            fs::write(root.join("vis-runtime.json"), descriptor.to_string()).unwrap();
            Package::read_at(&root, Target::host().unwrap()).unwrap()
        };
        let primary = package(SYSTEM, Some("999.0"));
        let portable = Arc::new(package(PORTABLE, None));
        let raw = json!({"runtime_settings":{(SYSTEM):{"fallback":PORTABLE}}});
        let select = |config: &Value| bind_new(primary.clone(), config, Some(portable.clone()));
        assert!(Arc::ptr_eq(&select(&json!({})).unwrap(), &portable));
        assert!(bind_new(primary.clone(), &raw, None).is_err());
        assert!(select(&json!({"runtime_settings":{(SYSTEM):{"fallback":false}}})).is_err());
        let mut explicit = raw.clone();
        let exe = scratch.0.join("system");
        explicit["runtime_settings"][SYSTEM]["interpreter"] = json!(exe);
        let home = &scratch.0;
        fs::write(home.join("config.yml"), explicit.to_string()).unwrap();
        let (store, opened, worker) =
            crate::store::NativeStore::start(":memory:".into(), home.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let mut host =
            crate::host::runtime::Installed::discover(home.clone(), Default::default(), store)
                .await;
        host.packages = vec![Arc::new(primary.clone()), portable.clone()];
        host.resources = Some(home.clone());
        host.resources_error = None;
        let rows = host.runtimes().await;
        assert!(!json!(rows).to_string().contains(home.to_str().unwrap()));
        let available = |rows: &[Value], id: &str| {
            rows.iter().find(|row| row["id"] == id).unwrap()["available"] == true
        };
        assert!(available(&rows, PORTABLE));
        assert!(!available(&rows, SYSTEM));
        assert!(select(&explicit).is_err());
        assert!(Arc::ptr_eq(&select(&raw).unwrap(), &portable));
        // Install Python at the same path after the failed lookup.
        let probe = json!({
            "implementation":IMPLEMENTATION, "version":[999,0,1], "gil":true,
            "executable":exe, "prefix":scratch.0, "base_prefix":scratch.0
        });
        fs::write(&exe, format!("#!/bin/sh\ncat <<'EOF'\n{probe}\nEOF\n")).unwrap();
        fs::set_permissions(&exe, fs::Permissions::from_mode(0o700)).unwrap();
        let bound = select(&explicit).unwrap();
        assert_eq!(bound.descriptor().id, primary.descriptor().id);
        assert!(bound.interpreter().is_some());
        assert!(available(&host.runtimes().await, SYSTEM));
        host.resources = None;
        assert!(
            host.runtimes()
                .await
                .iter()
                .all(|row| row["available"] == false)
        );
        drop(host);
        worker.join().unwrap();
        let mut upgraded = probe;
        upgraded["version"] = json!([999, 0, 2]);
        fs::write(&exe, format!("#!/bin/sh\ncat <<'EOF'\n{upgraded}\nEOF\n")).unwrap();
        let updated = select(&explicit).unwrap();
        assert_eq!(updated.interpreter().unwrap().version(), [999, 0, 2]);
        fs::remove_file(exe).unwrap();
        assert!(select(&explicit).is_err());
    }

    #[test]
    fn a_relative_override_is_not_executed() {
        assert!(
            setting(
                Kind::Python,
                &json!({"runtime_settings":{(SYSTEM):{"interpreter":"./relative"}}})
            )
            .is_err()
        );
    }

    #[test]
    #[cfg(unix)]
    fn bb_uses_the_override_then_searches_path_and_fallbacks() {
        let override_path = Path::new("/custom/bb");
        let raw = json!({"runtime_settings": {"bb": {"interpreter": override_path}}});
        let configured = setting(Kind::Bb, &raw).unwrap();
        let direct = candidates(configured.as_deref(), || {
            panic!("searched despite explicit override")
        });
        assert_eq!(direct[0].path, override_path);
        let dirs = bb_dirs(
            vec!["/path/first".into(), "/path/second".into()],
            Some(Path::new("/home/user")),
        );
        let mut visited = Vec::new();
        let info = select(
            Kind::Bb,
            [1, 12, 214],
            names_in(&["bb"], &dirs),
            |candidate| {
                visited.push(candidate.path.clone());
                Ok(match visited.len() {
                    2 => Some(SystemInterpreter::Bb {
                        executable: candidate.path.clone(),
                        version: [1, 12, 213],
                    }),
                    5 => Some(SystemInterpreter::Bb {
                        executable: candidate.path.clone(),
                        version: [1, 12, 214],
                    }),
                    _ => None,
                })
            },
        )
        .unwrap();
        assert_eq!(
            visited,
            [
                "/path/first/bb",
                "/path/second/bb",
                "/opt/homebrew/bin/bb",
                "/usr/local/bin/bb",
                "/home/user/.local/bin/bb"
            ]
            .map(PathBuf::from)
        );
        assert_eq!(info.executable(), Path::new("/home/user/.local/bin/bb"));
    }

    #[test]
    fn missing_or_old_bb_names_the_search_and_fix() {
        for old in [false, true] {
            let error = select(
                Kind::Bb,
                [1, 12, 214],
                names_in(&["bb"], &["/example/bin".into()]),
                |candidate| {
                    Ok(old.then(|| SystemInterpreter::Bb {
                        executable: candidate.path.clone(),
                        version: [1, 12, 213],
                    }))
                },
            )
            .unwrap_err();
            assert!(error.contains("Babashka (bb) 1.12.214 or newer"), "{error}");
            assert!(error.contains("/example/bin"), "{error}");
            assert_eq!(error.contains("1.12.213"), old, "{error}");
            assert!(
                error.contains("brew install borkdude/brew/babashka"),
                "{error}"
            );
            assert!(error.contains("runtime_settings.bb.interpreter"), "{error}");
        }
    }

    #[cfg(unix)]
    fn bb_package(root: &Path) -> Package {
        fs::create_dir(root).unwrap();
        fs::write(
            root.join("vis-runtime.json"),
            br#"{
            "descriptor_version":1,"id":"bb","display_name":"Babashka","version":"1.0.0",
            "language":"Clojure","protocol_version":1,"roles":["extension"],
            "interpreter":{"token":"bb","min_version":"1.12.214"},
            "commands":{"extension":["${bb}"],"package":["${bb}","${runtime_dir}/peer.clj"]}
        }"#,
        )
        .unwrap();
        Package::read_at(root, vis_guest::native::Target::LinuxArm64).unwrap()
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "Set VIS_TEST_SYSTEM_BB and VIS_GATEWAY_RESOURCES to use the native jail"]
    fn launches_system_bb_in_the_package_jail() {
        use crate::host::runtime::ScratchDir;
        use vis_guest::jail::{Jail, Launcher, PackageTool};
        use vis_guest::native::{CommandPaths, PackageOperation};
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-bb-jail-").unwrap();
        let scratch = ScratchDir(directory);
        let root = scratch.0.join("package");
        let path = PathBuf::from(env::var_os("VIS_TEST_SYSTEM_BB").unwrap());
        let raw = json!({"runtime_settings":{"bb":{"interpreter":path}}});
        let package = bind(bb_package(&root), &raw).unwrap();
        fs::write(root.join("peer.clj"), r#"(println "{\"ok\":true}")"#).unwrap();
        let resources = PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").unwrap());
        let jail = Jail::load(&resources, &scratch.0).unwrap();
        let launcher = Launcher::new(
            jail,
            |_: &_| Ok(vis_policy::Profile::default()),
            scratch.0.clone(),
            scratch.0.clone(),
        );
        let reply = launcher
            .run_package_tool(PackageTool {
                package: &package,
                operation: PackageOperation::Inspect,
                paths: CommandPaths::default(),
                request: &Default::default(),
                profile: vis_policy::Profile::default(),
                environment: &Default::default(),
                deadline: Instant::now() + Duration::from_secs(5),
                output_limit: 1024,
            })
            .unwrap();
        assert_eq!(reply, json!({"ok":true}));
    }

    #[test]
    #[cfg(unix)]
    fn bb_upgrade_changes_approval_identity_and_uses_the_real_jail_path() {
        use crate::host::runtime::ScratchDir;
        use std::os::unix::fs::{PermissionsExt as _, symlink};
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-bb-").unwrap();
        let scratch = ScratchDir(directory);
        let root = scratch.0.join("package");
        let package = bb_package(&root);
        let real = scratch.0.join("real bb");
        let link = scratch.0.join("bb");
        symlink(&real, &link).unwrap();
        let raw = json!({"runtime_settings":{"bb":{"interpreter":link}}});
        for patch in [214, 215] {
            fs::write(&real, format!("#!/bin/sh\n[ \"$1\" = --version ] || exit 1\nprintf 'babashka v1.12.{patch}\\n'\n")).unwrap();
            fs::set_permissions(&real, fs::Permissions::from_mode(0o700)).unwrap();
            let bound = bind(package.clone(), &raw).unwrap();
            assert_eq!(approval_version(&bound), format!("1.0.0+bb-1.12.{patch}"));
            assert_eq!(bound.interpreter_executable(), Some(real.as_path()));
            assert_eq!(bound.boot_paths(), [root.clone(), real.clone()]);
        }
    }

    #[test]
    #[cfg(unix)]
    fn a_slow_first_start_is_not_a_timeout() {
        let mut command = Command::new("sh");
        command.args(["-c", "sleep 3; echo ready"]);
        assert_eq!(probe_output(&mut command).unwrap(), "ready");
    }

    #[test]
    #[ignore = "Set VIS_TEST_SYSTEM_PYTHON to a system interpreter"]
    fn probes_the_configured_interpreter_and_caches_the_result() {
        let path = PathBuf::from(env::var_os("VIS_TEST_SYSTEM_PYTHON").unwrap());
        let spec = Interpreter {
            token: SYSTEM.into(),
            min_version: "3.12".into(),
        };
        let configured = json!({"runtime_settings":{(SYSTEM):{"interpreter":path}}});
        let first = resolve(&spec, &configured).unwrap();
        let second = resolve(&spec, &configured).unwrap();
        assert!(Arc::ptr_eq(&first, &second));
        let SystemInterpreter::Python(first) = first.as_ref() else {
            panic!("expected Python")
        };
        assert_eq!(first.executable, real_path(&path, Path::is_file).unwrap());
        assert!(first.base_prefix.is_dir());
        let output = Command::new(&first.executable)
            .args(["-I", "-B", "-c", "import ssl, sys; print(sys.version)"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    }
}
