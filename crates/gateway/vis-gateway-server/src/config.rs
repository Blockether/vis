//! Native file adapter for the shared configuration reader.

use std::{
    collections::VecDeque,
    env, fmt, fs, io,
    path::Path,
    sync::{Arc, Mutex},
};
use vis_codec::lock::Lock;

use crate::discovery::{lock, write_atomic};
use vis_config::{ConfigError, ConfigFiles, ConfigFuture, ConfigPaths, FileEdit, FileSet};

/// The last texts, a few for each project with a running session.
const PARSED_ENTRIES: usize = 128;
const PARSED_INPUT_LIMIT: usize = 32 * 1024;

#[derive(Default)]
pub struct NativeConfigFiles {
    parsed: Lock<VecDeque<(String, Option<serde_json::Value>)>>,
}

impl fmt::Debug for NativeConfigFiles {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeConfigFiles")
            .finish_non_exhaustive()
    }
}

impl NativeConfigFiles {
    fn parse_cached(
        &self,
        text: &str,
        parse: impl FnOnce(&str) -> Option<serde_json::Value>,
    ) -> Option<serde_json::Value> {
        let Some(mut budget) = PARSED_INPUT_LIMIT.checked_sub(text.len()) else {
            return parse(text);
        };
        let kept = {
            let mut entries = self.parsed.lock();
            let position = entries.iter().position(|(key, _)| key == text);
            position
                .and_then(|position| entries.remove(position))
                .map(|entry| {
                    let value = entry.1.clone();
                    entries.push_front(entry);
                    value
                })
        };
        if let Some(value) = kept {
            return value;
        }
        // Other readers do not wait for this parse. Two readers of a new text can
        // both parse it: the values are the same.
        let value = parse(text);
        if value.as_ref().is_none_or(|value| fits(value, &mut budget)) {
            let mut entries = self.parsed.lock();
            entries.retain(|(key, _)| key != text);
            entries.push_front((text.into(), value.clone()));
            entries.truncate(PARSED_ENTRIES);
        }
        value
    }
}

// YAML aliases can expand the decoded value beyond the size of the source.
fn fits(value: &serde_json::Value, remaining: &mut usize) -> bool {
    use serde_json::Value;

    fn take(remaining: &mut usize, bytes: usize) -> bool {
        let Some(next) = remaining.checked_sub(bytes) else {
            return false;
        };
        *remaining = next;
        true
    }

    take(remaining, size_of::<Value>())
        && match value {
            Value::String(text) => take(remaining, text.len()),
            Value::Array(values) => values.iter().all(|value| fits(value, remaining)),
            Value::Object(map) => map.iter().all(|(key, value)| {
                take(remaining, size_of::<String>())
                    && take(remaining, key.len())
                    && fits(value, remaining)
            }),
            _ => true,
        }
}

/// The folder whose configuration files count. The files in the folder of a member set
/// nothing on this machine, so there only the files of the machine count.
pub(crate) fn open_root(root: Option<String>) -> Option<String> {
    #[cfg(feature = "identity-bootstrap")]
    let root = root.filter(|root| !crate::host::runtime::member::owns(Path::new(root)));
    root
}

fn open_paths(mut paths: ConfigPaths) -> ConfigPaths {
    paths.root = open_root(paths.root);
    paths
}

impl ConfigFiles for NativeConfigFiles {
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, Arc<FileSet>> {
        Box::pin(async move {
            tokio::task::spawn_blocking(move || read(&open_paths(paths)))
                .await
                .map_err(|_| ConfigError::Io)
        })
    }

    fn write(
        &self,
        paths: ConfigPaths,
        expected: Arc<FileSet>,
        edit: FileEdit,
    ) -> ConfigFuture<'_, ()> {
        Box::pin(async move {
            let written =
                tokio::task::spawn_blocking(move || write(&open_paths(paths), &expected, edit))
                    .await
                    .map_err(|_| ConfigError::Io)?;
            crate::host::prompt_watch::bump();
            written
        })
    }

    fn parse(&self, text: &str) -> Option<serde_json::Value> {
        self.parse_cached(text, vis_config::yaml::read)
    }

    fn env(&self, name: &str) -> Option<String> {
        env::var(name).ok()
    }
}

/// A part of the config that the gateway needs before its port is open.
#[derive(Clone, Copy)]
pub(crate) enum StartPart {
    Store,
    Router,
}

impl StartPart {
    const fn wire(self) -> &'static str {
        match self {
            Self::Store => "db_spec",
            Self::Router => "router",
        }
    }

    /// The value with its variables. Only a value with a variable that this process lacks
    /// waits for the login shell.
    pub(crate) async fn read(self, config: &vis_config::Config) -> Option<serde_json::Value> {
        let read = || config.expanded().get(self.wire()).cloned();
        let value = read()?;
        if !value.to_string().contains("${") {
            return Some(value);
        }
        vis_contract::env::login::ready().await;
        read()
    }
}

/// The rejected and ignored values of the files that a session in `root` reads.
pub(crate) async fn read_notices(
    home: &Path,
    root: Option<&Path>,
    sources: vis_config::ConfigSources,
) -> Vec<vis_config::Notice> {
    match read_config(home, root, sources).await {
        Ok(config) => host_notices(&config),
        Err(ConfigError::Invalid { path, problems }) => problems
            .into_iter()
            .map(|problem| vis_config::Notice {
                severity: vis_config::Severity::Error,
                file: path.clone(),
                key: problem.path,
                message: problem.message,
            })
            .collect(),
        Err(_) => Vec::new(),
    }
}

/// The merged configuration of the user and the project.
pub(crate) async fn read_config(
    home: &Path,
    root: Option<&Path>,
    sources: vis_config::ConfigSources,
) -> Result<vis_config::Config, ConfigError> {
    let paths = ConfigPaths {
        home: home.to_string_lossy().into_owned(),
        root: root.map(|root| root.to_string_lossy().into_owned()),
    };
    vis_config::Config::read(Arc::new(NativeConfigFiles::default()), paths, sources).await
}

/// Keys that a Windows gateway reads but does not apply to session commands.
/// On macOS and Linux, the jail applies each of them. Network rules apply on
/// Windows too: session commands reach the network through the session proxy.
const UNAPPLIED: [(&str, Option<serde_json::Value>, &str); 2] = [
    (
        "/jail/network/inbound_ports",
        None,
        "Session commands on Windows cannot listen on an inbound port. Vis ignores this key.",
    ),
    (
        "/jail/keychain",
        Some(serde_json::Value::Bool(true)),
        "Session commands on Windows cannot reach the credential store. Vis ignores this key.",
    ),
];

/// [`vis_config::Config::notices`] and the rules of this native host.
pub(crate) fn host_notices(config: &vis_config::Config) -> Vec<vis_config::Notice> {
    let mut out = config.notices();
    for (tier, name) in crate::host::environment::closed(config) {
        out.push(vis_config::Notice {
            severity: vis_config::Severity::Warning,
            file: config.source_file(tier).unwrap_or_default(),
            key: format!("environment.{name}"),
            message: "The jail is on, so a project file cannot run a command or read the keychain for a value. Put this entry in ~/.vis/config.yml.".into(),
        });
    }
    if !cfg!(windows) {
        return out;
    }
    let raw = config.raw();
    for (pointer, only, message) in UNAPPLIED {
        let Some(value) = raw.pointer(pointer).filter(|value| !value.is_null()) else {
            continue;
        };
        if only.as_ref().is_some_and(|only| only != value) {
            continue;
        }
        let keys: Vec<&str> = pointer.split('/').skip(1).collect();
        out.push(vis_config::Notice {
            severity: vis_config::Severity::Warning,
            file: config
                .provenance(&keys)
                .and_then(|tier| config.source_file(tier))
                .unwrap_or_default(),
            key: keys.join("."),
            message: message.into(),
        });
    }
    out
}

/// [`read_notices`] for a command that has no async runtime.
pub(crate) fn notices(
    home: &Path,
    root: Option<&Path>,
    sources: vis_config::ConfigSources,
) -> Vec<vis_config::Notice> {
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map(|rt| rt.block_on(read_notices(home, root, sources)))
        .unwrap_or_default()
}

/// The documented refusal: exit status 2 and each invalid path. Warnings go
/// to standard error, and the command continues.
pub(crate) fn refusal(
    home: &Path,
    root: Option<&Path>,
    sources: vis_config::ConfigSources,
) -> Option<vis_cli::Output> {
    let notices = notices(home, root, sources);
    if notices.is_empty() {
        return None;
    }
    let text = vis_config::report(&notices);
    if notices
        .iter()
        .any(|n| n.severity == vis_config::Severity::Error)
    {
        return Some(vis_cli::Output {
            code: 2,
            stderr: text,
            ..vis_cli::Output::default()
        });
    }
    let _ = io::Write::write_all(&mut io::stderr(), text.as_bytes());
    None
}

fn read(paths: &ConfigPaths) -> Arc<FileSet> {
    read_cached(paths, read_files)
}

fn read_files(paths: &ConfigPaths) -> FileSet {
    let home = Path::new(&paths.home);
    let overlay_alias = paths
        .overlay_dir()
        .is_some_and(|overlay| overlay == home || same_directory(&overlay, home));
    let mut files = FileSet {
        overlay_alias,
        ..FileSet::default()
    };
    paths.each(|path| {
        if fs::metadata(path).is_ok_and(|m| m.is_file())
            && let Ok(text) = fs::read_to_string(path)
        {
            files.text.insert(path.to_string_lossy().into(), text);
        }
    });
    files
}

/// Two paths name one directory when they resolve to the same file.
fn same_directory(a: &Path, b: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        fs::metadata(a)
            .ok()
            .zip(fs::metadata(b).ok())
            .is_some_and(|(a, b)| a.dev() == b.dev() && a.ino() == b.ino())
    }
    #[cfg(not(unix))]
    {
        fs::canonicalize(a)
            .ok()
            .zip(fs::canonicalize(b).ok())
            .is_some_and(|(a, b)| a == b)
    }
}

/// Recent reads, one for each project. A read is used again only while the file stamps stay
/// the same.
#[cfg(unix)]
const READ_ENTRIES: usize = 64;

/// The identity, size and change times of one path. Each write changes the
/// change time (`ctime`), also when the write keeps the modification time.
#[cfg(unix)]
#[derive(Clone, Copy, PartialEq, Eq)]
struct FileStamp {
    dev: u64,
    ino: u64,
    len: u64,
    mode: u32,
    mtime: (i64, i64),
    ctime: (i64, i64),
}

#[cfg(unix)]
fn stamp(paths: &ConfigPaths) -> Vec<Option<FileStamp>> {
    use std::os::unix::fs::MetadataExt;
    let mut stamps = Vec::with_capacity(12);
    let mut add = |path: &Path| {
        stamps.push(fs::metadata(path).ok().map(|m| FileStamp {
            dev: m.dev(),
            ino: m.ino(),
            len: m.len(),
            mode: m.mode(),
            mtime: (m.mtime(), m.mtime_nsec()),
            ctime: (m.ctime(), m.ctime_nsec()),
        }));
    };
    add(Path::new(&paths.home));
    if let Some(overlay) = paths.overlay_dir() {
        add(&overlay);
    }
    paths.each(add);
    stamps
}

#[cfg(unix)]
type ReadCache = Mutex<VecDeque<(ConfigPaths, Vec<Option<FileStamp>>, Arc<FileSet>)>>;

/// A file that changed less than this time ago can change again with the same
/// stamp: Linux and some file systems keep coarse file times. Such a read is
/// not kept (the racy-git rule).
#[cfg(unix)]
const SETTLE: std::time::Duration = std::time::Duration::from_secs(2);

/// True if each stamp time is older than `settle` before `now`.
#[cfg(unix)]
fn settled(
    stamps: &[Option<FileStamp>],
    now: std::time::SystemTime,
    settle: std::time::Duration,
) -> bool {
    use std::time::{Duration, UNIX_EPOCH};
    let Some(limit) = now
        .checked_sub(settle)
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
    else {
        return false;
    };
    let old = |(secs, nanos): (i64, i64)| {
        u64::try_from(secs)
            .ok()
            .zip(u64::try_from(nanos).ok())
            .and_then(|(secs, nanos)| {
                Duration::from_secs(secs).checked_add(Duration::from_nanos(nanos))
            })
            .is_some_and(|time| time < limit)
    };
    stamps
        .iter()
        .flatten()
        .all(|s| old(s.mtime) && old(s.ctime))
}

#[cfg(unix)]
fn read_cached(paths: &ConfigPaths, read: impl FnOnce(&ConfigPaths) -> FileSet) -> Arc<FileSet> {
    read_cached_after(paths, read, SETTLE)
}

#[cfg(unix)]
fn read_cached_after(
    paths: &ConfigPaths,
    read: impl FnOnce(&ConfigPaths) -> FileSet,
    settle: std::time::Duration,
) -> Arc<FileSet> {
    static READS: ReadCache = Mutex::new(VecDeque::new());
    let before = stamp(paths);
    if let Ok(mut reads) = READS.lock()
        && let Some(position) = reads
            .iter()
            .position(|(p, s, _)| p == paths && *s == before)
        && let Some(entry) = reads.remove(position)
    {
        let files = entry.2.clone();
        reads.push_front(entry);
        return files;
    }
    let files = Arc::new(read(paths));
    // A change during the read can be in the text but not in the first stamp.
    if stamp(paths) == before
        && settled(&before, std::time::SystemTime::now(), settle)
        && let Ok(mut reads) = READS.lock()
    {
        reads.retain(|(p, _, _)| p != paths);
        reads.push_front((paths.clone(), before, files.clone()));
        reads.truncate(READ_ENTRIES);
    }
    files
}

/// Windows has no change time that each write sets, so each read uses the files.
#[cfg(not(unix))]
fn read_cached(paths: &ConfigPaths, read: impl FnOnce(&ConfigPaths) -> FileSet) -> Arc<FileSet> {
    Arc::new(read(paths))
}

fn private_directory(path: &Path) -> io::Result<()> {
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        builder.mode(0o700);
    }
    builder.create(path)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(path, fs::Permissions::from_mode(0o700))?;
    }
    Ok(())
}

fn write(paths: &ConfigPaths, expected: &FileSet, edit: FileEdit) -> Result<(), ConfigError> {
    let home = Path::new(&paths.home);
    let state = home.join("state.yml");
    let path = Path::new(&edit.path);
    let dir = path.parent().ok_or(ConfigError::Io)?;
    if path != state && paths.overlay_dir().as_deref() != Some(dir) {
        return Err(ConfigError::Io);
    }
    private_directory(home).map_err(|_| ConfigError::Io)?;
    // POSIX record locks serialize processes, but not threads in one process.
    static WRITER: Mutex<()> = Mutex::new(());
    let _writer = WRITER.lock().map_err(|_| ConfigError::Io)?;
    let _lock = lock(&home.join("state.yml.lock")).map_err(|_| ConfigError::Io)?;
    let now = read_files(paths);
    if path != state && now.overlay_alias {
        return Err(ConfigError::Alias);
    }
    if now != *expected {
        return Err(ConfigError::Conflict);
    }
    let Some(text) = edit.text else {
        return match fs::remove_file(path) {
            Ok(()) => Ok(()),
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(_) => Err(ConfigError::Io),
        };
    };
    private_directory(dir).map_err(|_| ConfigError::Io)?;
    write_atomic(path, text.as_bytes()).map_err(|_| ConfigError::Io)
}

#[cfg(test)]
mod tests {

    #[test]
    fn a_notice_names_the_entries_that_the_jail_closes() {
        let project = "environment:\n  MADE: {command: [make-token]}\n  ITEM: {keychain: item}\n  NAME: {dotenv: OTHER}\n";
        let closed = |jail: &str| {
            let files = Arc::new(vis_config::MemoryConfigFiles::default());
            files.values.lock().text.extend([
                ("/h/config.yml".into(), jail.to_owned()),
                ("/p/vis.yml".into(), project.to_owned()),
            ]);
            let read = vis_config::Config::read(
                files,
                ConfigPaths {
                    home: "/h".into(),
                    root: Some("/p".into()),
                },
                vis_config::ConfigSources::default(),
            );
            let runtime = tokio::runtime::Builder::new_current_thread().build();
            let config = runtime.unwrap().block_on(read).unwrap();
            let notices = host_notices(&config).into_iter();
            let notices = notices.filter(|notice| notice.key.starts_with("environment."));
            notices.map(|n| (n.file, n.key)).collect::<Vec<_>>()
        };
        let entry = |name: &str| ("/p/vis.yml".to_owned(), format!("environment.{name}"));
        assert_eq!(closed("{}"), []);
        assert_eq!(
            closed("jail: {enabled: true}"),
            [entry("MADE"), entry("ITEM")]
        );
        assert_eq!(
            closed("jail: {enabled: true, keychain: true}"),
            [entry("MADE")]
        );
    }

    #[test]
    fn host_notices_warn_about_jail_keys_only_where_session_commands_ignore_them() {
        let files = Arc::new(vis_config::MemoryConfigFiles::default());
        files.values.lock().text.insert(
            "/p/vis.yml".into(),
            "jail:\n  enabled: false\n  keychain: true\n  network:\n    allowed_domains: [github.com]\n    allow_private: false\n    inbound_ports: [5273]\n".into(),
        );
        let config = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap()
            .block_on(vis_config::Config::read(
                files,
                ConfigPaths {
                    home: "/h".into(),
                    root: Some("/p".into()),
                },
                vis_config::ConfigSources::default(),
            ))
            .unwrap();
        let rows: Vec<_> = host_notices(&config)
            .into_iter()
            .map(|n| (n.severity, n.file, n.key))
            .collect();
        let warning = |key: &str| {
            (
                vis_config::Severity::Warning,
                "/p/vis.yml".to_owned(),
                key.to_owned(),
            )
        };
        // The macOS and Linux jails apply each key, and jail.enabled false is valid.
        let expected = if cfg!(windows) {
            vec![
                warning("jail.network.inbound_ports"),
                warning("jail.keychain"),
            ]
        } else {
            vec![]
        };
        assert_eq!(rows, expected);
    }

    use super::*;

    #[cfg(unix)]
    #[test]
    fn a_kept_read_sees_an_edit_that_keeps_size_and_modification_time() {
        let home = env::temp_dir().join(format!("vis-config-read-{}", std::process::id()));
        fs::create_dir_all(&home).unwrap();
        let path = home.join("config.yml");
        fs::write(&path, "model: small").unwrap();
        let paths = ConfigPaths {
            home: home.to_string_lossy().into_owned(),
            root: None,
        };
        let key = path.to_string_lossy().into_owned();
        assert_eq!(read(&paths).text[&key], "model: small");
        let reads = std::cell::Cell::new(0);
        let counted = |paths: &ConfigPaths| {
            reads.set(reads.get() + 1);
            read_files(paths)
        };
        let settled = std::time::Duration::ZERO;
        assert_eq!(
            read_cached_after(&paths, read_files, settled).text[&key],
            "model: small"
        );
        assert_eq!(
            read_cached_after(&paths, counted, settled).text[&key],
            "model: small"
        );
        assert_eq!(reads.get(), 0, "an unchanged set is read again");
        let modified = fs::metadata(&path).unwrap().modified().unwrap();
        let file = fs::OpenOptions::new().write(true).open(&path).unwrap();
        std::io::Write::write_all(&mut &file, b"model: large").unwrap();
        file.set_modified(modified).unwrap();
        drop(file);
        assert_eq!(
            read_cached_after(&paths, read_files, settled).text[&key],
            "model: large"
        );
        fs::remove_dir_all(&home).unwrap();
    }

    /// Sessions in more projects than the cache held read and parsed all files on each request.
    #[cfg(unix)]
    #[test]
    fn the_settings_of_many_projects_stay_in_memory() {
        let base = env::temp_dir().join(format!("vis-config-many-{}", std::process::id()));
        let projects: Vec<_> = (0..24)
            .map(|n| {
                let root = base.join(n.to_string());
                fs::create_dir_all(&root).unwrap();
                fs::write(root.join("vis.yml"), format!("model: m{n}")).unwrap();
                ConfigPaths {
                    home: base.to_string_lossy().into_owned(),
                    root: Some(root.to_string_lossy().into_owned()),
                }
            })
            .collect();
        let files = NativeConfigFiles::default();
        let (reads, parses) = (std::cell::Cell::new(0), std::cell::Cell::new(0));
        for paths in projects.iter().chain(&projects) {
            let counted = |paths: &ConfigPaths| {
                reads.set(reads.get() + 1);
                read_files(paths)
            };
            let set = read_cached_after(paths, counted, std::time::Duration::ZERO);
            for text in set.text.values() {
                files.parse_cached(text, |_| {
                    parses.set(parses.get() + 1);
                    None
                });
            }
        }
        assert_eq!((reads.get(), parses.get()), (24, 24));
        fs::remove_dir_all(&base).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_read_right_after_a_write_is_not_kept() {
        let home = env::temp_dir().join(format!("vis-config-racy-{}", std::process::id()));
        fs::create_dir_all(&home).unwrap();
        let path = home.join("config.yml");
        let paths = ConfigPaths {
            home: home.to_string_lossy().into_owned(),
            root: None,
        };
        let key = path.to_string_lossy().into_owned();
        // Linux can give both writes the same file times and size.
        fs::write(&path, "model: small").unwrap();
        assert_eq!(read(&paths).text[&key], "model: small");
        fs::write(&path, "model: large").unwrap();
        assert_eq!(read(&paths).text[&key], "model: large");
        let now = std::time::SystemTime::now();
        let fresh = stamp(&paths);
        assert!(!settled(&fresh, now, SETTLE));
        assert!(settled(&fresh, now + SETTLE + SETTLE, SETTLE));
        fs::remove_dir_all(&home).unwrap();
    }

    #[test]
    fn reuses_exact_yaml_bytes_but_reads_changes() {
        let files = NativeConfigFiles::default();
        let first = files.parse("model: small").unwrap();
        let second = files.parse("model: large").unwrap();
        assert_ne!(first, second);
        assert_eq!(
            files.parse_cached("model: small", |_| panic!("already parsed")),
            Some(first)
        );
        assert_eq!(files.parse("model: large"), Some(second));
    }

    #[test]
    fn a_long_parse_does_not_stop_other_readers() {
        let files = NativeConfigFiles::default();
        let value = files.parse_cached("model: small", |text| {
            // The lock panics in a debug build when this thread already has it.
            assert!(files.parse("model: large").is_some());
            files.parse(text)
        });
        assert_eq!(files.parsed.lock().len(), 2, "a text is kept twice");
        assert_eq!(
            files.parse_cached("model: small", |_| panic!("already parsed")),
            value
        );
    }

    #[test]
    fn does_not_keep_an_expanded_value_over_the_cache_budget() {
        let files = NativeConfigFiles::default();
        let text = "small source";
        let large = serde_json::Value::String("x".repeat(PARSED_INPUT_LIMIT));
        assert_eq!(
            files.parse_cached(text, |_| Some(large.clone())),
            Some(large)
        );
        assert_eq!(files.parse_cached(text, |_| None), None);
    }
}
