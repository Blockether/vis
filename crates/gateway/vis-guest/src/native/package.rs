//! Find installed runtime packages. Manifests request resources, not authority.

use crate::native::{
    PackageEnvironment, PackageSha256, Target,
    review::{ManagedRelease, portable_sha256},
};
use crate::runtime::{
    Descriptor,
    package::{
        Commands, DescriptorError, MAX_DESCRIPTOR_BYTES, PackageOperation as Operation,
        parse_descriptor, segment, valid_id,
    },
};
use serde::Deserialize;
use serde_json::{Map, Value};
use std::{
    ffi::OsString,
    fs::{self, File, OpenOptions},
    io::{self, Read},
    path::{Component, Path, PathBuf},
    process::{Command, ExitStatus},
    sync::Arc,
    time::Instant,
};
use vis_policy::Profile;

pub(crate) const NAME: &str = "vis-runtime.json";

/// The one-shot command appended to the package tool argv.
#[derive(Clone, Copy, Debug)]
pub enum PackageOperation {
    Inspect,
    Files,
    Prepare,
}

/// The host supplies these paths, not the package.
#[derive(Clone, Copy, Debug, Default)]
pub struct CommandPaths<'a> {
    pub scratch_dir: Option<&'a Path>,
    pub package_dir: Option<&'a Path>,
}

/// One package tool operation that the host validated. The tool reads one JSON
/// request line and writes one JSON reply. The deadline covers I/O and exit.
pub struct PackageTool<'a> {
    pub package: &'a Package,
    pub operation: PackageOperation,
    pub paths: CommandPaths<'a>,
    pub request: &'a Map<String, Value>,
    pub profile: Profile,
    pub environment: &'a PackageEnvironment,
    pub deadline: Instant,
    pub output_limit: usize,
}

impl std::fmt::Debug for PackageTool<'_> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("PackageTool")
            .field("operation", &self.operation)
            .finish_non_exhaustive()
    }
}

/// The keys of a package tool reply that say how the operation ended.
#[derive(Default, Deserialize)]
struct PackageReply {
    ok: Option<bool>,
    #[serde(default)]
    error: Value,
}

#[derive(Default, Deserialize)]
struct PackageError {
    message: String,
}

/// Read the reply of a package tool that ended. A refusal gives its own text as the error.
pub fn package_reply(bytes: &[u8], status: ExitStatus) -> io::Result<Value> {
    let reply: Value = serde_json::from_slice(bytes).map_err(io::Error::other)?;
    let PackageReply { ok, error } = PackageReply::deserialize(&reply).unwrap_or_default();
    let refusal = match ok {
        Some(true) if status.success() => return Ok(reply),
        Some(true) => "Make the package tool exit with status zero on success.".into(),
        Some(false) => PackageError::deserialize(error)
            .map(|error| error.message)
            .ok()
            .filter(|message| !message.trim().is_empty())
            .unwrap_or_else(|| {
                "The package tool refused the operation. Check its error reply.".into()
            }),
        None => "Set ok to true or false in the package tool reply.".into(),
    };
    Err(io::Error::other(refusal))
}

/// The host probed this interpreter. A descriptor can name the token, not a path.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PythonInterpreter {
    pub executable: PathBuf,
    pub prefix: PathBuf,
    pub base_prefix: PathBuf,
    pub version: [u32; 3],
    pub gil: bool,
    pub probe_json: String,
}

/// Host-probed executable and the metadata needed to launch it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SystemInterpreter {
    Python(PythonInterpreter),
    External {
        token: String,
        executable: PathBuf,
        version: [u32; 3],
    },
}

impl SystemInterpreter {
    pub fn token(&self) -> &str {
        match self {
            Self::Python(_) => "python",
            Self::External { token, .. } => token,
        }
    }

    pub fn executable(&self) -> &Path {
        match self {
            Self::Python(info) => &info.executable,
            Self::External { executable, .. } => executable,
        }
    }

    pub fn version(&self) -> [u32; 3] {
        match self {
            Self::Python(info) => info.version,
            Self::External { version, .. } => *version,
        }
    }
}

/// A Windows jail failure while granting or starting the selected interpreter.
#[derive(Debug)]
pub(crate) struct PythonJailRefusal {
    path: PathBuf,
    cause: io::Error,
}

impl std::fmt::Display for PythonJailRefusal {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            out,
            "The Windows jail refused Python at {}: {}. Install Python for all users (Program Files) or turn the jail off where supported.",
            self.path.display(),
            self.cause
        )
    }
}

impl std::error::Error for PythonJailRefusal {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        Some(&self.cause)
    }
}

/// Keep other launch errors unchanged. A Python refusal gives the installation fix.
pub fn windows_python_jail_error(python: Option<&Path>, cause: io::Error) -> io::Error {
    match python {
        Some(path) => io::Error::new(
            cause.kind(),
            PythonJailRefusal {
                path: path.into(),
                cause,
            },
        ),
        None => cause,
    }
}

/// A selected package revision. This is not permission to start its commands.
#[derive(Clone, Debug)]
pub struct Package {
    root: PathBuf,
    descriptor: Descriptor,
    commands: Commands,
    interpreter: Option<Arc<SystemInterpreter>>,
    target: Target,
    pub(crate) manifest_sha256: String,
    pub(crate) sha256: PackageSha256,
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    pub(crate) verified: Arc<crate::native::review::Cache>,
}

impl Package {
    /// Compare the candidate package with a selected release before publication.
    pub fn downgrades(&self, selected: &str) -> bool {
        match (
            release_number(&self.descriptor().version),
            release_number(selected),
        ) {
            (Some(candidate), Some(active)) => candidate.cmp_precedence(&active).is_lt(),
            _ => false,
        }
    }

    /// Managed releases must support the same ordering as runtime updates.
    pub fn valid_release(version: &str) -> bool {
        version.len() <= 80 && semver::Version::parse(version).is_ok()
    }

    /// Read one installed version. A failed selection never falls back to PATH
    /// or to a different runtime or version.
    pub fn resolve_at(home: &Path, id: &str, version: &str, target: Target) -> io::Result<Self> {
        if !valid_id(id) || !segment(version) {
            return Err(bad("Select a valid runtime ID and version"));
        }
        let store = directory(&home.join("runtimes"))?;
        let id_dir = directory(&store.join(id))?;
        Self::installed(&id_dir, id, version, target)
    }

    /// Select the newest installed revision per ID, without running any code.
    pub fn discover_at(home: &Path, target: Target) -> io::Result<Vec<Self>> {
        Self::discover_at_where(home, target, |_| true, |_, error| Err(error))
    }

    /// Select the newest revision per ID that the host can use.
    pub(crate) fn discover_at_where(
        home: &Path,
        target: Target,
        accepts: impl Fn(&Descriptor) -> bool,
        mut invalid: impl FnMut(&str, io::Error) -> io::Result<()>,
    ) -> io::Result<Vec<Self>> {
        let store = directory(&home.join("runtimes"))?;
        let mut packages = Vec::new();
        for id_dir in directories(&store, 64)? {
            let id = name(&id_dir)?;
            if !valid_id(id) {
                continue;
            }
            let package = match super::review::managed_release(&store, id) {
                Ok(None) => Self::newest_installed(&id_dir, id, target, &accepts),
                Ok(Some(state)) => Self::managed_installed(&id_dir, id, target, &accepts, &state),
                Err(error) => Err(error),
            };
            match package {
                Ok(package) => packages.extend(package),
                Err(error) => invalid(id, error)?,
            }
        }
        Ok(packages)
    }

    fn managed_installed(
        id_dir: &Path,
        id: &str,
        target: Target,
        accepts: &impl Fn(&Descriptor) -> bool,
        state: &ManagedRelease,
    ) -> io::Result<Option<Self>> {
        let Some(version) = &state.selected else {
            return Ok(None);
        };
        let releases = state.releases.as_ref();
        if !segment(version) || !releases.is_some_and(|rows| rows.contains_key(version)) {
            return Err(bad("Invalid selected runtime release"));
        }
        let package = Self::installed(id_dir, id, version, target)?;
        Ok(accepts(package.descriptor()).then_some(package))
    }

    fn newest_installed(
        id_dir: &Path,
        id: &str,
        target: Target,
        accepts: &impl Fn(&Descriptor) -> bool,
    ) -> io::Result<Option<Self>> {
        let dirs = directories(id_dir, 256)?;
        let mut versions = Vec::new();
        for dir in &dirs {
            match fs::symlink_metadata(dir.join(NAME)) {
                Err(error) if error.kind() == io::ErrorKind::NotFound => continue,
                result => {
                    result?;
                }
            }
            versions.push(name(dir)?);
        }
        while let Some(index) = newest_version(&versions) {
            let version = versions.remove(index);
            let root = directory(&id_dir.join(version))?;
            let (descriptor, digest) = read_descriptor(&root)?;
            if accepts(&descriptor) {
                let package = Self::from_descriptor(root, descriptor, digest, target)?;
                package.check_location(id, version)?;
                return Ok(Some(package));
            }
        }
        Ok(None)
    }

    fn installed(id_dir: &Path, id: &str, version: &str, target: Target) -> io::Result<Self> {
        let result = Self::read_at(&id_dir.join(version), target)?;
        result.check_location(id, version)?;
        Ok(result)
    }

    fn check_location(&self, id: &str, version: &str) -> io::Result<()> {
        if self.descriptor.id != id || self.descriptor.version != version {
            return Err(bad(
                "Match the id and version in vis-runtime.json to the directory names",
            ));
        }
        Ok(())
    }

    /// Check a package chosen explicitly by the host. This does not install it.
    pub fn read_at(dir: &Path, target: Target) -> io::Result<Self> {
        let root = directory(dir)?;
        let (descriptor, digest) = read_descriptor(&root)?;
        Self::from_descriptor(root, descriptor, digest, target)
    }

    fn from_descriptor(
        root: PathBuf,
        descriptor: Descriptor,
        manifest_sha256: String,
        target: Target,
    ) -> io::Result<Self> {
        check_descriptor(&descriptor)?;
        let mut commands = descriptor.commands.clone().unwrap_or_default();
        let platform = descriptor
            .platforms
            .as_ref()
            .and_then(|p| p.get(target.tag()));
        if let Some(patch) = platform.and_then(|p| p.commands.as_ref()) {
            commands.package = patch.package.clone().or(commands.package);
            commands.session = patch.session.clone().or(commands.session);
            commands.extension = patch.extension.clone().or(commands.extension);
        }
        let unavailable = platform
            .and_then(|p| p.unavailable.clone())
            .unwrap_or_default();
        for operation in &unavailable {
            match operation {
                Operation::Tool => commands.package = None,
                Operation::Session => commands.session = None,
                Operation::Extension => commands.extension = None,
            }
        }
        let package = Self {
            root,
            descriptor,
            commands,
            interpreter: None,
            target,
            manifest_sha256,
            sha256: portable_sha256,
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            verified: Default::default(),
        };
        let interpreter = package
            .descriptor
            .interpreter
            .as_ref()
            .map(|spec| (spec.token.as_str(), package.root()));
        for argv in command_lists(&package.commands).into_iter().flatten() {
            let program = argv.first().ok_or_else(empty_command)?;
            if interpreter_arg(program, interpreter).is_none() {
                package.executable(&expand(
                    program,
                    &package.root,
                    CommandPaths::default(),
                    None,
                )?)?;
            }
        }
        Ok(package)
    }

    /// Use the host's SHA-256 backend without changing the bytes under review.
    pub fn with_sha256(mut self, sha256: PackageSha256) -> Self {
        self.sha256 = sha256;
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        {
            self.verified = Default::default();
        }
        self
    }

    pub fn root(&self) -> &Path {
        &self.root
    }
    pub fn descriptor(&self) -> &Descriptor {
        &self.descriptor
    }

    /// Bind the host selection without changing the package under review.
    pub fn with_interpreter(mut self, interpreter: Arc<SystemInterpreter>) -> Self {
        self.interpreter = Some(interpreter);
        self
    }

    pub fn with_python(self, python: Arc<PythonInterpreter>) -> Self {
        self.with_interpreter(Arc::new(SystemInterpreter::Python(Arc::unwrap_or_clone(
            python,
        ))))
    }

    pub fn interpreter(&self) -> Option<&Arc<SystemInterpreter>> {
        self.interpreter.as_ref()
    }

    pub fn interpreter_executable(&self) -> Option<&Path> {
        self.interpreter().map(|info| info.executable())
    }

    pub fn python(&self) -> Option<&PythonInterpreter> {
        match self.interpreter.as_deref()? {
            SystemInterpreter::Python(info) => Some(info),
            SystemInterpreter::External { .. } => None,
        }
    }

    pub fn interpreter_paths(&self) -> impl Iterator<Item = &Path> {
        self.interpreter_executable().into_iter().chain(
            self.python()
                .into_iter()
                .flat_map(|info| [info.base_prefix.as_path(), info.prefix.as_path()]),
        )
    }

    pub fn boot_paths(&self) -> Vec<PathBuf> {
        std::iter::once(self.root())
            .chain(self.interpreter_paths())
            .map(Path::to_owned)
            .collect()
    }

    pub fn operation_unavailable(&self, operation: Operation) -> bool {
        self.argv(operation).is_none()
    }

    fn argv(&self, operation: Operation) -> Option<&[String]> {
        match operation {
            Operation::Tool => self.commands.package.as_deref(),
            Operation::Session => self.commands.session.as_deref(),
            Operation::Extension => self.commands.extension.as_deref(),
        }
    }

    /// Construct argv directly. The caller still selects a confined launcher
    /// and applies its own environment, directory, and grant policy.
    pub fn command(&self, operation: Operation, paths: CommandPaths<'_>) -> io::Result<Command> {
        let Some(argv) = self.argv(operation) else {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                format!(
                    "Runtime {} does not support {} on {}.",
                    self.descriptor.id,
                    operation.name(),
                    self.target.tag(),
                ),
            ));
        };
        let (program, args) = argv.split_first().ok_or_else(empty_command)?;
        let interpreter = self.command_interpreter()?;
        let program = if let Some(path) = interpreter_arg(program, interpreter) {
            path.to_owned()
        } else {
            self.executable(&expand(program, &self.root, CommandPaths::default(), None)?)?
        };
        let mut command = Command::new(program);
        command.env_clear();
        if let Some(info) = self.python() {
            command.env("VIS_PYTHON_INFO", &info.probe_json);
        }
        let root = self.root.as_path();
        #[cfg(windows)]
        let root = if matches!(
            self.interpreter.as_deref(),
            Some(SystemInterpreter::External { .. })
        ) {
            script_root(root)
        } else {
            root
        };
        for arg in args {
            command.arg(expand(arg, root, paths, interpreter)?);
        }
        Ok(command)
    }

    fn command_interpreter(&self) -> io::Result<Option<(&str, &Path)>> {
        let Some(spec) = &self.descriptor.interpreter else {
            return Ok(None);
        };
        self.interpreter
            .as_deref()
            .filter(|info| info.token() == spec.token)
            .map(|info| Some((info.token(), info.executable())))
            .ok_or_else(|| bad("Resolve the runtime's system interpreter before launch."))
    }

    /// Select a one-shot operation. The host still owns the request, jail and reply limits.
    pub fn package_command(
        &self,
        operation: PackageOperation,
        paths: CommandPaths<'_>,
    ) -> io::Result<Command> {
        let mut command = self.command(Operation::Tool, paths)?;
        command.current_dir(&self.root).arg(match operation {
            PackageOperation::Inspect => "inspect",
            PackageOperation::Files => "files",
            PackageOperation::Prepare => "prepare",
        });
        Ok(command)
    }

    /// Use only values that the host approves for this package and launch.
    pub fn environment(
        &self,
        home: &Path,
        vis_home: &Path,
        approved: impl FnMut(&str) -> Option<OsString>,
    ) -> PackageEnvironment {
        let requests = self
            .descriptor
            .sandbox
            .as_ref()
            .and_then(|s| s.environment.as_deref());
        PackageEnvironment::resolve(requests.unwrap_or_default(), home, vis_home, approved)
    }

    fn executable(&self, argument: &OsString) -> io::Result<PathBuf> {
        let path = self.root.join(argument);
        let rejected = || {
            bad(
                "Set each command executable in vis-runtime.json to a regular file inside the runtime package, without links",
            )
        };
        let relative = path.strip_prefix(&self.root).map_err(|_| rejected())?;
        let mut result = self.root.clone();
        for component in relative.components() {
            match component {
                Component::Normal(part) => {
                    result.push(part);
                    if linked(&fs::symlink_metadata(&result)?) {
                        return Err(rejected());
                    }
                }
                Component::CurDir => (),
                _ => return Err(rejected()),
            }
        }
        if result == self.root || !regular_file(&result)? {
            return Err(rejected());
        }
        Ok(result)
    }
}

fn bad(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, reason)
}

fn linked(metadata: &fs::Metadata) -> bool {
    #[cfg(windows)]
    {
        use std::os::windows::fs::MetadataExt;
        const FILE_ATTRIBUTE_REPARSE_POINT: u32 = 0x400;
        metadata.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0
    }
    #[cfg(not(windows))]
    metadata.file_type().is_symlink()
}

fn read_descriptor(root: &Path) -> io::Result<(Descriptor, String)> {
    let path = root.join(NAME);
    let mut bytes = Vec::new();
    open_descriptor(&path)?
        .take(MAX_DESCRIPTOR_BYTES as u64 + 1)
        .read_to_end(&mut bytes)?;
    let descriptor = parse_descriptor(&bytes).map_err(|error| match error {
        DescriptorError::TooLarge => bad("Reduce vis-runtime.json to its version byte limit"),
        DescriptorError::InvalidJson => bad("Write one valid UTF-8 descriptor in vis-runtime.json"),
        DescriptorError::Version | DescriptorError::Fields => {
            bad("Correct the version, name, roles and commands in vis-runtime.json")
        }
    })?;
    Ok((descriptor, vis_codec::etag::sha256_hex(&bytes)))
}

fn open_descriptor(path: &Path) -> io::Result<File> {
    let error = || bad("Add vis-runtime.json as a regular file, not a link");
    if !regular_file(path)? {
        return Err(error());
    }
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK);
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::OpenOptionsExt;
        const FILE_FLAG_OPEN_REPARSE_POINT: u32 = 0x0020_0000;
        options.custom_flags(FILE_FLAG_OPEN_REPARSE_POINT);
    }
    let input = options.open(path)?;
    let opened = input.metadata()?;
    if !opened.is_file() || linked(&opened) {
        return Err(error());
    }
    Ok(input)
}

fn regular_file(path: &Path) -> io::Result<bool> {
    let metadata = fs::symlink_metadata(path)?;
    Ok(metadata.is_file() && !linked(&metadata))
}

fn directory(path: &Path) -> io::Result<PathBuf> {
    let metadata = fs::symlink_metadata(path)?;
    if linked(&metadata) || !metadata.is_dir() {
        return Err(bad(
            "Select an existing runtime package directory, not a link",
        ));
    }
    path.canonicalize()
}

fn directories(path: &Path, limit: usize) -> io::Result<Vec<PathBuf>> {
    let mut dirs = Vec::new();
    for (i, entry) in fs::read_dir(path)?.enumerate() {
        let p = entry?.path();
        let metadata = fs::symlink_metadata(&p)?;
        if i >= 256 || dirs.len() >= limit && metadata.is_dir() && !linked(&metadata) {
            return Err(bad(
                "Remove extra entries from the runtime package directory",
            ));
        }
        if metadata.is_dir() && !linked(&metadata) {
            dirs.push(p);
        }
    }
    dirs.sort();
    Ok(dirs)
}

fn name(path: &Path) -> io::Result<&str> {
    path.file_name()
        .and_then(|x| x.to_str())
        .ok_or_else(|| bad("Use UTF-8 runtime package names"))
}

// Local descriptors can use a short numeric version. Only managed releases require SemVer.
fn release_number(version: &str) -> Option<semver::Version> {
    if version.bytes().all(|b| b.is_ascii_digit() || b == b'.') {
        match version.matches('.').count() {
            0 => return semver::Version::parse(&format!("{version}.0.0")).ok(),
            1 => return semver::Version::parse(&format!("{version}.0")).ok(),
            _ => {}
        }
    }
    semver::Version::parse(version).ok()
}

fn newest_version(versions: &[&str]) -> Option<usize> {
    versions
        .iter()
        .enumerate()
        .map(|(index, version)| (index, release_number(version)))
        .max_by(|(_, a), (_, b)| match (a, b) {
            (Some(a), Some(b)) => a.cmp_precedence(b),
            _ => a.is_some().cmp(&b.is_some()),
        })
        .map(|(index, _)| index)
}

/// The descriptor check accepts only command lists with 1 to 64 arguments.
fn empty_command() -> io::Error {
    bad("Correct the version, name, roles and commands in vis-runtime.json")
}

fn command_lists(c: &Commands) -> [Option<&[String]>; 3] {
    [
        c.package.as_deref(),
        c.session.as_deref(),
        c.extension.as_deref(),
    ]
}

fn check_descriptor(d: &Descriptor) -> io::Result<()> {
    let lists = d
        .commands
        .iter()
        .chain(d.platforms.iter().flat_map(|platforms| {
            platforms
                .values()
                .filter_map(|platform| platform.commands.as_ref())
        }));
    let preview = Path::new(".");
    for argv in lists.flat_map(command_lists).flatten() {
        let (program, args) = argv.split_first().ok_or_else(empty_command)?;
        let interpreter = d
            .interpreter
            .as_ref()
            .map(|spec| (spec.token.as_str(), preview));
        if interpreter_arg(program, interpreter).is_none() {
            expand(program, preview, CommandPaths::default(), None)?;
        }
        for arg in args {
            expand(
                arg,
                preview,
                CommandPaths {
                    scratch_dir: Some(preview),
                    package_dir: Some(preview),
                },
                interpreter,
            )?;
        }
    }
    Ok(())
}

fn interpreter_arg<'a>(arg: &str, interpreter: Option<(&str, &'a Path)>) -> Option<&'a Path> {
    let (token, path) = interpreter?;
    (arg.strip_prefix("${")?.strip_suffix('}')? == token).then_some(path)
}

// The script loader misreads verbatim drive paths. Keep the reviewed root
// for grants and only shorten argv when it names the same directory.
#[cfg(windows)]
fn script_root(root: &Path) -> &Path {
    if let Some(text) = root.to_str().and_then(|s| s.strip_prefix(r"\\?\"))
        && text.as_bytes().get(1) == Some(&b':')
        && Path::new(text).canonicalize().as_deref().ok() == Some(root)
    {
        return Path::new(text);
    }
    root
}

fn expand(
    mut arg: &str,
    root: &Path,
    paths: CommandPaths<'_>,
    interpreter: Option<(&str, &Path)>,
) -> io::Result<OsString> {
    if arg.contains('\0') {
        return Err(bad("Runtime command contains a zero byte"));
    }
    if let Some(path) = interpreter_arg(arg, interpreter) {
        return Ok(path.as_os_str().to_owned());
    }
    let mut value = OsString::new();
    let mut after_path = false;
    while let Some((before, after)) = arg.split_once("${") {
        push_argument(&mut value, before, after_path);
        let (key, tail) = after
            .split_once('}')
            .ok_or_else(|| bad("Close the command placeholder in vis-runtime.json"))?;
        let path = match key {
            "runtime_dir" => Some(root),
            "scratch_dir" => paths.scratch_dir,
            "package_dir" => paths.package_dir,
            _ => {
                return Err(bad(
                    "Remove the unknown command placeholder in vis-runtime.json",
                ));
            }
        };
        value.push(path.ok_or_else(|| bad("Supply a value for the runtime command placeholder"))?);
        after_path = true;
        arg = tail;
    }
    push_argument(&mut value, arg, after_path);
    Ok(value)
}

fn push_argument(value: &mut OsString, part: &str, after_path: bool) {
    // A verbatim Windows path recognizes backslash separators only.
    if cfg!(windows) && after_path && part.starts_with('/') {
        value.push(part.replace('/', "\\"));
    } else {
        value.push(part);
    }
}
