//! Select system interpreters on the host, using only host-defined probes.

use serde::Deserialize;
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
use vis_contract::{
    env::Var,
    foreign,
    package::{Descriptor, Interpreter, Session},
};
pub(super) use vis_python_runtime::virtualenv;
#[cfg(windows)]
pub(super) use vis_python_runtime::windows::prepare_shell;
use vis_python_runtime::{PROBE, decode};
use vis_tools::worker::host::{Package, PythonInterpreter, SystemInterpreter, exit};

#[cfg(unix)]
mod identity;

// A first interpreter start on a fresh Windows machine took 4 s in CI. Only a hung interpreter waits this long.
const PROBE_TIMEOUT: Duration = Duration::from_secs(15);

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Kind<'a> {
    Python,
    External {
        id: &'a str,
        token: &'a str,
        prefix: &'a str,
    },
}

impl Kind<'_> {
    fn requirement(self, [major, minor, patch]: [u32; 3]) -> String {
        match self {
            Self::Python => format!("Python {major}.{minor} or newer is required."),
            Self::External { id, token, .. } => {
                format!("{id} ({token}) {major}.{minor}.{patch} or newer is required.")
            }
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

#[derive(Debug, PartialEq, Eq)]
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

#[derive(Debug, Eq, PartialEq)]
struct ProbeStamp {
    binary: ExecutableStamp,
    environment: Option<ExecutableStamp>,
}

impl ProbeStamp {
    fn read(path: &Path, check_environment: bool) -> Option<Self> {
        let binary = ExecutableStamp::read(path)?;
        // Look beside the original launcher before following its symlink.
        if check_environment {
            for dir in path.ancestors().skip(1).take(2) {
                let config = dir.join("pyvenv.cfg");
                if config.try_exists().ok()? {
                    return Some(Self {
                        binary,
                        environment: Some(ExecutableStamp::read(&config)?),
                    });
                }
            }
        }
        Some(Self {
            binary,
            environment: None,
        })
    }
}

type InterpreterCache = BTreeMap<Key, (ProbeStamp, Arc<SystemInterpreter>)>;
static CACHE: LazyLock<Mutex<InterpreterCache>> = LazyLock::new(Mutex::default);

/// The settings of a runtime that the host reads. A key of another type is there, but wrong.
#[derive(Default, Deserialize)]
#[serde(default)]
struct HostSettings {
    #[serde(deserialize_with = "foreign::given")]
    interpreter: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    fallback: Option<Value>,
}

impl HostSettings {
    fn read(raw: &Value, id: &str) -> Self {
        foreign::view(super::runtime_settings(raw, id))
    }
}

fn setting(key: &str, raw: &Value) -> io::Result<Option<PathBuf>> {
    let Some(value) = HostSettings::read(raw, key).interpreter else {
        return Ok(None);
    };
    value
        .as_str()
        .map(PathBuf::from)
        .filter(|path| path.is_absolute())
        .map(Some)
        .ok_or_else(|| {
            io::Error::other(format!(
                "Set runtime_settings.{key}.interpreter to an absolute executable path."
            ))
        })
}

/// A shared executable may back several environments or change version in place.
#[derive(Debug, Eq, PartialEq)]
pub(in crate::host) struct WorkerIdentity {
    interpreter: Arc<SystemInterpreter>,
    stamp: Option<ProbeStamp>,
}

impl WorkerIdentity {
    pub(in crate::host) fn reusable(&self) -> bool {
        self.stamp.is_some()
    }
}

pub(in crate::host) fn worker_identity(package: &Package) -> Option<WorkerIdentity> {
    let interpreter = package.interpreter()?.clone();
    let stamp = match package.python() {
        Some(info) => decode(&info.probe_json, IMPLEMENTATION)
            .ok()
            .and_then(|probe| ProbeStamp::read(&probe.executable, true)),
        None => ProbeStamp::read(interpreter.executable(), false),
    };
    Some(WorkerIdentity { interpreter, stamp })
}

/// Bind the interpreter to a package, leaving its archive identity alone.
pub(in crate::host) fn bind(package: Package, raw: &Value) -> io::Result<Package> {
    if let Some(spec) = &package.descriptor().interpreter {
        vis_gateway_core::host_helpers::require()?;
        let descriptor = package.descriptor();
        let exe = env::current_exe().ok();
        let resources = Var::GatewayResources.path();
        let roots = [exe.as_deref().and_then(Path::parent), resources.as_deref()]
            .into_iter()
            .flatten()
            .filter(|root| root.is_absolute());
        let shipped = trusted_search(&descriptor.id, spec, roots)?;
        let interpreter = resolve(spec, raw, &descriptor.id, shipped)?;
        return Ok(package.with_interpreter(interpreter));
    }
    Ok(package)
}

// Only the bundle can authorize a PATH probe outside the jail. A stored session
// may pin a different package version but must use the same executable and probe.
fn trusted_search<'a>(
    id: &str,
    spec: &Interpreter,
    roots: impl IntoIterator<Item = &'a Path>,
) -> io::Result<bool> {
    if id == SYSTEM && spec.token == SYSTEM {
        return Ok(true);
    }
    let mut reserved = id == SYSTEM;
    if vis_contract::package::Target::host().is_some() {
        for root in roots {
            match fs::symlink_metadata(root.join("runtimes")) {
                Err(error) if error.kind() == io::ErrorKind::NotFound => continue,
                Err(error) => return Err(error),
                Ok(meta) if !meta.is_dir() => {
                    glog!("Ignoring invalid runtime store in {}", root.display());
                    continue;
                }
                Ok(_) => {}
            }
            let packages = vis_tools::worker::host::discover_installed_where(
                root,
                |_| true,
                |invalid, error| {
                    if invalid == id {
                        return Err(error);
                    }
                    glog!("Invalid bundled runtime {invalid}: {error}");
                    Ok(())
                },
            )?;
            for package in packages {
                let shipped = package.descriptor();
                let Some(probe) = &shipped.interpreter else {
                    continue;
                };
                if id == shipped.id
                    && probe.token == spec.token
                    && probe.version_prefix == spec.version_prefix
                {
                    return Ok(true);
                }
                reserved |= id == probe.token;
            }
        }
    }
    if reserved {
        return Err(io::Error::other(format!(
            "Runtime ID {id} conflicts with a bundled interpreter setting."
        )));
    }
    Ok(false)
}

pub(in crate::host) const SYSTEM: &str = "python";
pub(in crate::host) const IMPLEMENTATION: &str = "cpython";
pub(super) const PORTABLE: &str = "micropython";

/// The portable fallback shares the built-in language's naming rules.
#[expect(
    clippy::expect_used,
    reason = "The build embeds this descriptor, and the interpreter tests parse it"
)]
pub(in crate::host) static LANGUAGE: LazyLock<vis_contract::package::Descriptor> =
    LazyLock::new(|| {
        vis_contract::package::parse_descriptor(include_bytes!(
            "../../../../vis-python-runtime/package/session/vis-runtime.json"
        ))
        .expect("built-in session descriptor")
    });

/// The descriptor that has the names and words of the language of `runtime`. An older package
/// of the built-in language does not list them.
pub(in crate::host) fn language(runtime: &Descriptor) -> &Descriptor {
    let lists = |session: &Session| session.keywords.is_some() || session.reserved_names.is_some();
    if runtime.language == LANGUAGE.language && !runtime.session.as_ref().is_some_and(lists) {
        &LANGUAGE
    } else {
        runtime
    }
}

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
            && HostSettings::read(raw, &d.id)
                .fallback
                .is_none_or(|value| value == PORTABLE)
            && matches!(setting(SYSTEM, raw), Ok(None))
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

/// Recover an existing interpreter of the host without waiting for PATH or running a probe.
/// Other unbound runtimes have no selection that can be proven here.
pub(in crate::host) async fn cached_scope(package: Arc<Package>, home: &Path) -> Arc<Package> {
    let Some(spec) = package.descriptor().interpreter.as_ref().filter(|spec| {
        package.interpreter().is_none() && package.descriptor().id == SYSTEM && spec.token == SYSTEM
    }) else {
        return package;
    };
    let Some(minimum) = spec.minimum() else {
        return package;
    };
    let Ok(raw) = machine_config(home).await else {
        return package;
    };
    let Ok(configured) = setting(SYSTEM, &raw) else {
        return package;
    };
    let cached = crate::host::spawn_blocking(move || {
        let cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
        cached_interpreter(
            &cache,
            &Key {
                minimum,
                configured,
            },
        )
        .cloned()
    })
    .await;
    match cached {
        Ok(Some(interpreter)) => {
            Arc::new(Arc::unwrap_or_clone(package).with_interpreter(interpreter))
        }
        _ => package,
    }
}

pub(super) async fn bind_session(
    package: Arc<Package>,
    home: &Path,
    portable: Option<Arc<Package>>,
) -> io::Result<Arc<Package>> {
    if package.descriptor().interpreter.is_none() {
        return Ok(package);
    }
    if let Err(denied) = vis_gateway_core::host_helpers::require() {
        #[cfg(unix)]
        if identity::supports(package.descriptor()) {
            // Never reuse a host-bound interpreter or fall back from a jail refusal.
            let raw = machine_config(home).await?;
            return crate::host::spawn_blocking(move || identity::bind(package, &raw))
                .await
                .map_err(io::Error::other)?;
        }
        return Err(denied);
    }
    if package.interpreter().is_some() {
        return Ok(package);
    }
    // A blocking worker cannot be cancelled while it waits for the login PATH.
    vis_contract::env::login::ready().await;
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
    let raw = rt.block_on(machine_config(home))?;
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
        Arc::new(crate::config::NativeConfigFiles::default()),
        paths,
        ConfigSources::default(),
    )
    .await
    .map(|config| config.global_raw())
    .map_err(io::Error::other)
}

fn resolve(
    spec: &Interpreter,
    raw: &Value,
    id: &str,
    shipped: bool,
) -> io::Result<Arc<SystemInterpreter>> {
    let minimum = spec
        .minimum()
        .ok_or_else(|| io::Error::other("Invalid system interpreter minimum version."))?;
    let kind = match spec.token.as_str() {
        SYSTEM => Kind::Python,
        token => Kind::External {
            id,
            token,
            prefix: spec
                .version_prefix
                .as_deref()
                .ok_or_else(|| io::Error::other("Missing version prefix."))?,
        },
    };
    let unavailable = |message| io::Error::other(Unavailable(message));
    let key_name = if shipped { spec.token.as_str() } else { id };
    let configured = setting(key_name, raw)
        .map_err(|error| unavailable(format!("{} {error}", kind.requirement(minimum))))?;
    let key = Key {
        minimum,
        configured,
    };
    let paths = || candidates(key.configured.as_deref(), || search(kind));
    // Reprobe external interpreters for new approvals so an in-place upgrade cannot keep old grants.
    if key.configured.is_none() && !shipped {
        return Err(unavailable(format!(
            "Set runtime_settings.{id}.interpreter to an absolute executable path for this unbundled runtime."
        )));
    }
    if matches!(kind, Kind::External { .. }) {
        return select(kind, key_name, minimum, paths(), |candidate| {
            probe(kind, candidate)
        })
        .map(Arc::new)
        .map_err(unavailable);
    }
    let mut cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(interpreter) = cached_interpreter(&cache, &key) {
        return Ok(Arc::clone(interpreter));
    }
    cache.remove(&key);
    let mut stamp = None;
    let interpreter = select(kind, key_name, minimum, paths(), |candidate| {
        stamp = if candidate.launcher {
            None
        } else {
            ProbeStamp::read(&candidate.path, true)
        };
        probe(kind, candidate)
    })
    .map(Arc::new)
    .map_err(unavailable)?;
    // Launchers and wrappers may select a different interpreter on each run.
    if let Some(stamp) = stamp
        && stamp.binary.executable == interpreter.executable()
        && ProbeStamp::read(&stamp.binary.path, true).as_ref() == Some(&stamp)
    {
        cache.insert(key, (stamp, Arc::clone(&interpreter)));
    }
    Ok(interpreter)
}

fn cached_interpreter<'a>(
    cache: &'a InterpreterCache,
    key: &Key,
) -> Option<&'a Arc<SystemInterpreter>> {
    let (stamp, interpreter) = cache.get(key)?;
    (ProbeStamp::read(&stamp.binary.path, true).as_ref() == Some(stamp)).then_some(interpreter)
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

/// The first folder wins, as in a terminal. The names order the programs of one folder.
fn names_in(names: &[&str], dirs: &[PathBuf]) -> Vec<Candidate> {
    dirs.iter()
        .flat_map(|dir| {
            names.iter().map(move |name| Candidate {
                path: dir.join(name),
                launcher: *name == "py.exe",
            })
        })
        .collect()
}

fn search(kind: Kind<'_>) -> Vec<Candidate> {
    let mut dirs: Vec<_> = crate::shell_profile::paths()
        .into_iter()
        .filter(|dir| dir.is_absolute())
        .collect();
    if let Kind::External { token, id, .. } = kind {
        return external_search(dirs, token, id);
    }
    #[cfg(windows)]
    {
        dirs.extend(Var::SystemRoot.path());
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
            &["python3", "python3.14", "python3.13", "python3.12"],
            &dirs,
        )
    }
}

#[cfg(unix)]
fn external_search(dirs: Vec<PathBuf>, token: &str, _id: &str) -> Vec<Candidate> {
    let home = vis_contract::env::home();
    names_in(&[token], &external_dirs(dirs, home.as_deref()))
}

#[cfg(unix)]
fn external_dirs(mut dirs: Vec<PathBuf>, home: Option<&Path>) -> Vec<PathBuf> {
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
fn external_search(mut dirs: Vec<PathBuf>, token: &str, id: &str) -> Vec<Candidate> {
    let scoop = Var::Scoop
        .path()
        .or_else(|| Some(Var::UserProfile.path()?.join("scoop")));
    dirs.extend(scoop.map(|root| root.join("apps").join(id).join("current")));
    dirs.extend(
        Var::ScoopGlobal
            .path()
            .map(|root| root.join("apps").join(id).join("current")),
    );
    dirs.extend(
        Var::LocalAppData
            .path()
            .map(|root| root.join("Microsoft/WinGet/Links")),
    );
    dirs.extend(
        Var::ProgramFiles
            .path()
            .map(|root| root.join("WinGet/Links")),
    );
    dirs.retain(|dir| dir.is_absolute());
    // Resolve Scoop shims only in the trusted search. Never rewrite a machine override.
    for dir in &mut dirs {
        if dir.ends_with("shims")
            && let Some(root) = dir.parent()
        {
            let bin = root.join("apps").join(id).join("current");
            if bin.join(format!("{token}.exe")).is_file() {
                *dir = bin;
            }
        }
    }
    names_in(&[&format!("{token}.exe")], &dirs)
}

fn select(
    kind: Kind<'_>,
    key_name: &str,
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
    Err(selection_error(kind, key_name, minimum, &seen, &tried))
}

fn selection_error(
    kind: Kind<'_>,
    key_name: &str,
    minimum: [u32; 3],
    seen: &[String],
    tried: &BTreeSet<PathBuf>,
) -> String {
    let seen = if seen.is_empty() {
        "none".into()
    } else {
        seen.join(", ")
    };
    let setting = format!("runtime_settings.{key_name}.interpreter");
    let fix = match kind {
        Kind::Python => format!("Set {setting} to an absolute Python path."),
        Kind::External { token, .. } => {
            let searched = tried
                .iter()
                .map(|path| path.display().to_string())
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "Looked for {token} at: {searched}. Set {setting} to an absolute executable path."
            )
        }
    };
    format!(
        "{} Candidates found: {seen}. {fix}",
        kind.requirement(minimum)
    )
}

fn probe(kind: Kind<'_>, candidate: &Candidate) -> io::Result<Option<SystemInterpreter>> {
    match fs::metadata(&candidate.path) {
        Ok(meta) if meta.is_file() => (),
        Ok(_) => return Err(io::Error::other("not a file")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    }
    match kind {
        Kind::Python => probe_python(candidate)
            .map(SystemInterpreter::Python)
            .map(Some),
        Kind::External { token, prefix, .. } => {
            probe_external(&candidate.path, token, prefix).map(Some)
        }
    }
}

fn probe_external(path: &Path, token: &str, prefix: &str) -> io::Result<SystemInterpreter> {
    let executable = real_path(path, Path::is_file)?;
    let mut command = Command::new(&executable);
    command.env_clear().arg("--version");
    let text = probe_output(&mut command)?;
    let version = external_version(&text, token, prefix)?;
    Ok(SystemInterpreter::External {
        token: token.into(),
        executable,
        version,
    })
}

fn external_version(text: &str, token: &str, prefix: &str) -> io::Result<[u32; 3]> {
    let min_version = text.strip_prefix(prefix).ok_or_else(|| {
        io::Error::other(format!(
            "expected {prefix}MAJOR.MINOR.PATCH from {token} --version"
        ))
    })?;
    let version = min_version
        .split_once(char::is_whitespace)
        .map_or(min_version, |(number, _)| number);
    Interpreter {
        token: token.into(),
        version_prefix: Some(prefix.into()),
        min_version: version.into(),
    }
    .minimum()
    .ok_or_else(|| {
        io::Error::other(format!(
            "{token} --version did not report a stable release version"
        ))
    })
}

fn probe_python(candidate: &Candidate) -> io::Result<PythonInterpreter> {
    let mut command = Command::new(&candidate.path);
    if candidate.launcher {
        command.arg("-3");
    }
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

#[cfg(all(test, unix))]
#[test]
fn identity_blocks_interpreter_probes() {
    if !crate::login_env::tests::is_own_process(std::thread::current().name().unwrap()) {
        return;
    }
    vis_gateway_core::host_helpers::disable();
    let error = probe_output(&mut Command::new("/usr/bin/true")).unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
}

fn probe_output(command: &mut Command) -> io::Result<String> {
    vis_gateway_core::host_helpers::require()?;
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
    let left = || PROBE_TIMEOUT.saturating_sub(start.elapsed());
    let status = exit::reap(child, left())?.ok_or_else(timeout)?;
    if !status.success() {
        return Err(io::Error::other(format!("probe returned {status}")));
    }
    receive
        .recv_timeout(left())
        .map_err(|_| timeout())?
        .map(|text| text.trim_end().into())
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
    if let Some(SystemInterpreter::External {
        token,
        version: [a, b, c],
        ..
    }) = package.interpreter().map(AsRef::as_ref)
    {
        return format!("{version}+{token}-{a}.{b}.{c}");
    }
    abi(package).map_or_else(|| version.clone(), |abi| format!("{version}+python-{abi}"))
}

fn abi(package: &Package) -> Option<String> {
    let info = package.python()?;
    let [major, minor, _] = info.version;
    Some(format!("{major}.{minor}-gil-{}", info.gil))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[cfg(unix)]
    use vis_contract::runtime::RuntimeDescriptor;

    #[cfg(unix)]
    fn packaged_python(root: &Path) -> Package {
        fs::create_dir(root).unwrap();
        fs::write(
            root.join("vis-runtime.json"),
            include_bytes!("../../../../vis-python-runtime/package/session/vis-runtime.json"),
        )
        .unwrap();
        Package::read_at(root, vis_contract::package::Target::host().unwrap()).unwrap()
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn identity_python_refuses_an_override_outside_system_paths() {
        if !crate::login_env::tests::is_own_process(std::thread::current().name().unwrap()) {
            return;
        }
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-probe-").unwrap();
        let scratch = crate::host::runtime::ScratchDir(directory);
        let package = packaged_python(&scratch.0.join("package"));
        let marker = scratch.0.join("ran");
        let python = scratch.0.join("python3");
        vis_testkit::write_program(
            &python,
            format!("#!/bin/sh\ntouch '{}'\n", marker.display()),
        )
        .unwrap();
        fs::write(
            scratch.0.join("config.yml"),
            json!({"runtime_settings": {"python": {"interpreter": python}}}).to_string(),
        )
        .unwrap();
        vis_gateway_core::host_helpers::disable();
        let Err(error) = bind_scope(Arc::new(package), &scratch.0).await else {
            panic!("A non-system override must not bind on an identity gateway");
        };
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
        assert!(error.to_string().contains("system CPython"), "{error}");
        assert!(!marker.exists());
    }

    const TOY: Kind<'static> = Kind::External {
        id: "Toy",
        token: "toy",
        prefix: "toy v",
    };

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
    fn the_first_python_on_path_wins_and_an_old_one_is_skipped() {
        let dirs = [PathBuf::from("path"), PathBuf::from("later")];
        let names = ["python3", "python3.14"];
        let choose = |found: &[(&str, &str, [u32; 3])]| {
            let candidates = names_in(&names, &dirs);
            let mut chosen = None;
            select(Kind::Python, SYSTEM, [3, 12, 0], candidates, |candidate| {
                let version = found
                    .iter()
                    .find(|(dir, name, _)| candidate.path == Path::new(dir).join(name));
                chosen = Some(candidate.path.clone());
                Ok(version.map(|(_, _, version)| info(*version, true)))
            })
            .unwrap();
            chosen.unwrap()
        };
        let newer = ("later", "python3.14", [3, 14, 0]);
        assert_eq!(
            choose(&[("path", "python3", [3, 12, 1]), newer]),
            dirs[0].join("python3")
        );
        assert_eq!(
            choose(&[("path", "python3", [3, 9, 6]), newer]),
            dirs[1].join("python3.14")
        );
    }

    #[test]
    #[cfg(unix)]
    fn explicit_path_rejects_another_implementation_without_fallback() {
        use crate::host::runtime::ScratchDir;
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-probe-").unwrap();
        let scratch = ScratchDir(directory);
        let path = scratch.0.join(SYSTEM);
        let reply = json!({
            "implementation":"pypy", "version":[3, 12, 1], "gil":true,
            "executable":path, "prefix":scratch.0, "base_prefix":scratch.0
        });
        vis_testkit::write_program(&path, format!("#!/bin/sh\ncat <<'EOF'\n{reply}\nEOF\n"))
            .unwrap();
        let spec = Interpreter {
            token: SYSTEM.into(),
            min_version: "3.12".into(),
            version_prefix: None,
        };
        let configured = json!({"runtime_settings":{(SYSTEM):{"interpreter":path}}});
        let error = resolve(&spec, &configured, SYSTEM, true)
            .unwrap_err()
            .to_string();
        for part in [
            path.to_str().unwrap(),
            IMPLEMENTATION,
            "pypy",
            &format!("runtime_settings.{SYSTEM}.interpreter"),
        ] {
            assert!(error.contains(part), "{error}");
        }
    }

    #[tokio::test]
    #[cfg(unix)]
    async fn new_session_prefers_system_and_respects_override() {
        use crate::host::runtime::ScratchDir;
        use vis_contract::package::Target;

        let (_, directory) = crate::host::runtime::scratch::create("vis-select-").unwrap();
        let scratch = ScratchDir(directory);
        let package = |id: &str, minimum: Option<&str>| {
            let root = scratch.0.join(id);
            fs::create_dir(&root).unwrap();
            let exe = root.join("peer");
            vis_testkit::write_program(&exe, "#!/bin/sh\nexit 1\n").unwrap();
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
        let available = |rows: &[RuntimeDescriptor], id: &str| {
            rows.iter().find(|row| row.id == id).unwrap().available
        };
        assert!(available(&rows, PORTABLE));
        assert!(!available(&rows, SYSTEM));
        assert!(select(&explicit).is_err());
        assert!(Arc::ptr_eq(&select(&raw).unwrap(), &portable));
        // Install the interpreter at the same path after the failed lookup.
        let probe = json!({
            "implementation":IMPLEMENTATION, "version":[999,0,1], "gil":true,
            "executable":exe, "prefix":scratch.0, "base_prefix":scratch.0
        });
        vis_testkit::write_program(&exe, format!("#!/bin/sh\ncat <<'EOF'\n{probe}\nEOF\n"))
            .unwrap();
        let bound = select(&explicit).unwrap();
        assert_eq!(bound.descriptor().id, primary.descriptor().id);
        assert!(bound.interpreter().is_some());
        assert!(available(&host.runtimes().await, SYSTEM));
        host.resources = None;
        assert!(host.runtimes().await.iter().all(|row| !row.available));
        drop(host);
        worker.join().unwrap();
        let mut upgraded = probe;
        upgraded["version"] = json!([999, 0, 2]);
        fs::write(&exe, format!("#!/bin/sh\ncat <<'EOF'\n{upgraded}\nEOF\n")).unwrap();
        let updated = select(&explicit).unwrap();
        assert_eq!(updated.interpreter().unwrap().version(), [999, 0, 2]);
        assert_ne!(worker_identity(&bound), worker_identity(&updated));
        let other = scratch.0.join("other-env");
        fs::create_dir(&other).unwrap();
        let link = other.join("interpreter");
        std::os::unix::fs::symlink(&exe, &link).unwrap();
        explicit["runtime_settings"][SYSTEM]["interpreter"] = json!(link);
        upgraded["prefix"] = json!(other);
        upgraded["executable"] = json!(link);
        fs::write(&exe, format!("#!/bin/sh\ncat <<'EOF'\n{upgraded}\nEOF\n")).unwrap();
        let switched = select(&explicit).unwrap();
        assert_eq!(
            updated.interpreter_executable(),
            switched.interpreter_executable()
        );
        assert_ne!(worker_identity(&updated), worker_identity(&switched));
        assert_eq!(
            worker_identity(&switched),
            worker_identity(&select(&explicit).unwrap())
        );
        let cfg = other.join("pyvenv.cfg");
        let before = worker_identity(&switched);
        fs::write(&cfg, "home = /first").unwrap();
        let created = select(&explicit).unwrap();
        assert!(!Arc::ptr_eq(
            switched.interpreter().unwrap(),
            created.interpreter().unwrap()
        ));
        assert_ne!(before, worker_identity(&created));
        assert!(Arc::ptr_eq(
            created.interpreter().unwrap(),
            select(&explicit).unwrap().interpreter().unwrap()
        ));
        fs::write(&cfg, "home = /second").unwrap();
        let edited = select(&explicit).unwrap();
        assert!(!Arc::ptr_eq(
            created.interpreter().unwrap(),
            edited.interpreter().unwrap()
        ));
        fs::remove_file(cfg).unwrap();
        let removed = select(&explicit).unwrap();
        assert!(!Arc::ptr_eq(
            edited.interpreter().unwrap(),
            removed.interpreter().unwrap()
        ));
        fs::remove_file(exe).unwrap();
        assert!(select(&explicit).is_err());
    }

    #[test]
    fn a_relative_override_is_not_executed() {
        assert!(
            setting(
                SYSTEM,
                &json!({"runtime_settings":{(SYSTEM):{"interpreter":"./relative"}}})
            )
            .is_err()
        );
    }

    #[test]
    #[cfg(unix)]
    fn toy_uses_the_override_then_searches_path_and_fallbacks() {
        let override_path = Path::new("/custom/toy");
        let raw = json!({"runtime_settings": {"toy": {"interpreter": override_path}}});
        let configured = setting("toy", &raw).unwrap();
        let direct = candidates(configured.as_deref(), || {
            panic!("searched despite explicit override")
        });
        assert_eq!(direct[0].path, override_path);
        let dirs = external_dirs(
            vec!["/path/first".into(), "/path/second".into()],
            Some(Path::new("/home/user")),
        );
        let mut visited = Vec::new();
        let info = select(
            TOY,
            "toy",
            [1, 12, 214],
            names_in(&["toy"], &dirs),
            |candidate| {
                visited.push(candidate.path.clone());
                Ok(match visited.len() {
                    2 => Some(SystemInterpreter::External {
                        token: "toy".into(),
                        executable: candidate.path.clone(),
                        version: [1, 12, 213],
                    }),
                    5 => Some(SystemInterpreter::External {
                        token: "toy".into(),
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
                "/path/first/toy",
                "/path/second/toy",
                "/opt/homebrew/bin/toy",
                "/usr/local/bin/toy",
                "/home/user/.local/bin/toy"
            ]
            .map(PathBuf::from)
        );
        assert_eq!(info.executable(), Path::new("/home/user/.local/bin/toy"));
    }

    #[test]
    fn missing_or_old_toy_names_the_search_and_fix() {
        for old in [false, true] {
            let error = select(
                TOY,
                "toy",
                [1, 12, 214],
                names_in(&["toy"], &["/example/bin".into()]),
                |candidate| {
                    Ok(old.then(|| SystemInterpreter::External {
                        token: "toy".into(),
                        executable: candidate.path.clone(),
                        version: [1, 12, 213],
                    }))
                },
            )
            .unwrap_err();
            assert!(error.contains("Toy (toy) 1.12.214 or newer"), "{error}");
            assert!(error.contains("/example/bin"), "{error}");
            assert_eq!(error.contains("1.12.213"), old, "{error}");
            assert!(error.contains("absolute"), "{error}");
            assert!(
                error.contains("runtime_settings.toy.interpreter"),
                "{error}"
            );
        }
    }

    #[cfg(unix)]
    fn toy_package(root: &Path) -> Package {
        fs::create_dir(root).unwrap();
        fs::write(
            root.join("vis-runtime.json"),
            br#"{
            "descriptor_version":1,"id":"toy","display_name":"Toy","version":"1.0.0",
            "language":"Toy","protocol_version":1,"roles":["extension"],
            "interpreter":{"token":"toy","min_version":"1.12.214","version_prefix":"toy v"},
            "commands":{"extension":["${toy}"],"package":["${toy}","${runtime_dir}/peer.toy"]}
        }"#,
        )
        .unwrap();
        Package::read_at(root, vis_contract::package::Target::LinuxArm64).unwrap()
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "Set VIS_GATEWAY_RESOURCES to use the native jail"]
    fn launches_system_toy_in_the_package_jail() {
        use crate::host::runtime::ScratchDir;
        use vis_tools::jail::{Jail, Launcher, PackageTool};
        use vis_tools::worker::host::{CommandPaths, PackageToolCommand};
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-toy-jail-").unwrap();
        let scratch = ScratchDir(directory);
        let root = scratch.0.join("package");
        let path = scratch.0.join("toy");
        let source = scratch.0.join("toy.rs");
        fs::write(
            &source,
            r#"
fn main() {
    let arg = std::env::args().nth(1).unwrap();
    if arg == "--version" {
        println!("toy v1.12.214");
    } else {
        assert_eq!(std::env::args().nth(2).as_deref(), Some("inspect"));
        println!("{}", std::fs::read_to_string(arg).unwrap());
    }
}
"#,
        )
        .unwrap();
        assert!(
            Command::new("rustc")
                .arg(source)
                .arg("-o")
                .arg(&path)
                .status()
                .unwrap()
                .success()
        );
        let raw = json!({"runtime_settings":{"toy":{"interpreter":path}}});
        let package = bind(toy_package(&root), &raw).unwrap();
        fs::write(root.join("peer.toy"), r#"{"ok":true}"#).unwrap();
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
                command: PackageToolCommand::Inspect,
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
    fn only_a_matching_shipped_descriptor_permits_external_search() {
        let (_, directory) =
            crate::host::runtime::scratch::create("vis-test-toy-shipped-").unwrap();
        let scratch = crate::host::runtime::ScratchDir(directory);
        let id_dir = scratch.0.join("runtimes/toy");
        fs::create_dir_all(&id_dir).unwrap();
        let package = toy_package(&id_dir.join("1.0.0"));
        let mut descriptor = package.descriptor().clone();
        let matches = |descriptor: &vis_contract::package::Descriptor| {
            trusted_search(
                &descriptor.id,
                descriptor.interpreter.as_ref().unwrap(),
                [scratch.0.as_path()],
            )
        };
        let broken = scratch.0.join("runtimes/broken/1.0.0");
        fs::create_dir_all(&broken).unwrap();
        fs::write(broken.join("vis-runtime.json"), "{").unwrap();
        assert!(matches(&descriptor).unwrap());
        descriptor.id = "broken".into();
        assert_eq!(
            matches(&descriptor).unwrap_err().kind(),
            io::ErrorKind::InvalidData
        );
        descriptor.id = "toy".into();
        let record = scratch.0.join("runtimes/.managed-broken.json");
        for data in [
            "{",
            r#"{"selected":"1.0.0","releases":{"1.0.0":{"tree_sha256":"bad"}}}"#,
        ] {
            fs::write(&record, data).unwrap();
            assert!(matches(&descriptor).unwrap());
            descriptor.id = "broken".into();
            assert!(matches(&descriptor).is_err());
            descriptor.id = "toy".into();
        }
        descriptor.version = "0.9.0".into();
        descriptor.interpreter.as_mut().unwrap().min_version = "1.0.0".into();
        assert!(matches(&descriptor).unwrap());
        descriptor.id = "other".into();
        assert!(!matches(&descriptor).unwrap());
        descriptor.id = "toy".into();
        descriptor.interpreter.as_mut().unwrap().version_prefix = Some("other v".into());
        assert!(matches(&descriptor).is_err());
        descriptor.interpreter.as_mut().unwrap().token = "other".into();
        assert!(matches(&descriptor).is_err());
    }

    #[test]
    fn version_probe_keeps_the_literal_prefix_and_accepts_build_notes() {
        let parse = |text| external_version(text, "toy", " toy v");
        assert_eq!(parse(" toy v1.2.3 (build 42)").unwrap(), [1, 2, 3]);
        assert_eq!(parse(" toy v1.2.3").unwrap(), [1, 2, 3]);
        for invalid in [
            "toy v1.2.3",
            " toy v 1.2.3",
            " toy v1.2",
            " toy v1.2.3-rc1 (build 42)",
            " toy v1.2.3.4",
            " toy v1.2.3x",
        ] {
            assert!(parse(invalid).is_err(), "{invalid}");
        }
    }

    #[test]
    fn an_unbundled_token_cannot_borrow_a_machine_override() {
        let spec = Interpreter {
            token: "tool".into(),
            min_version: "1.2.3".into(),
            version_prefix: Some("tool v".into()),
        };
        let raw = json!({"runtime_settings":{"tool":{"interpreter":"relative"}}});
        let err = resolve(&spec, &raw, "unrelated", false)
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("runtime_settings.unrelated.interpreter"),
            "{err}"
        );
        let err = resolve(&spec, &raw, "bundled", true)
            .unwrap_err()
            .to_string();
        assert!(err.contains("runtime_settings.tool.interpreter"), "{err}");
    }

    #[test]
    #[cfg(unix)]
    fn toy_upgrade_changes_approval_identity_and_uses_the_real_jail_path() {
        use crate::host::runtime::ScratchDir;
        use std::os::unix::fs::symlink;
        let (_, directory) = crate::host::runtime::scratch::create("vis-test-toy-").unwrap();
        let scratch = ScratchDir(directory);
        let root = scratch.0.join("package");
        let package = toy_package(&root);
        assert!(
            bind(package.clone(), &json!({}))
                .unwrap_err()
                .to_string()
                .contains("unbundled")
        );
        let real = scratch.0.join("real toy");
        let link = scratch.0.join("toy");
        symlink(&real, &link).unwrap();
        let raw = json!({"runtime_settings":{"toy":{"interpreter":link}}});
        let mut previous = None;
        for (patch, build) in [(214, 1), (215, 2), (215, 300)] {
            vis_testkit::write_program(&real, format!(
                    "#!/bin/sh\n[ \"$1\" = --version ] || exit 1\nprintf 'toy v1.12.{patch}\\n'\n# build {build}\n"
                )).unwrap();
            let bound = bind(package.clone(), &raw).unwrap();
            assert_ne!(previous, worker_identity(&bound));
            previous = worker_identity(&bound);
            assert_eq!(
                previous,
                worker_identity(&bind(package.clone(), &raw).unwrap())
            );
            assert_eq!(approval_version(&bound), format!("1.0.0+toy-1.12.{patch}"));
            assert_eq!(bound.interpreter_executable(), Some(real.as_path()));
            assert_eq!(bound.boot_paths(), [root.clone(), real.clone()]);
        }
    }

    #[test]
    #[cfg(unix)]
    fn a_probe_waits_for_its_answer() {
        let mut command = Command::new("sh");
        command.args(["-c", "sleep 0.05; echo ready"]);
        assert_eq!(probe_output(&mut command).unwrap(), "ready");
    }

    #[test]
    #[ignore = "Set VIS_TEST_SYSTEM_PYTHON to a system interpreter"]
    fn probes_the_configured_interpreter_and_caches_the_result() {
        let path = PathBuf::from(env::var_os("VIS_TEST_SYSTEM_PYTHON").unwrap());
        let spec = Interpreter {
            token: SYSTEM.into(),
            min_version: "3.12".into(),
            version_prefix: None,
        };
        let configured = json!({"runtime_settings":{(SYSTEM):{"interpreter":path}}});
        let first = resolve(&spec, &configured, SYSTEM, true).unwrap();
        let second = resolve(&spec, &configured, SYSTEM, true).unwrap();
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
