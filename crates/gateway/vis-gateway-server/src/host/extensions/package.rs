//! Install local, reviewed extension packages with the runtime's confined package tool.

mod archive;
mod center;
pub(super) mod gateway_call;
mod legacy;
pub(in crate::host) mod manifest;
pub(crate) mod native;
#[cfg(test)]
mod proof;
pub(crate) mod rebuild;
mod record;
mod remote;
mod save;
#[cfg(all(test, unix))]
mod sdk_greeter;
#[cfg(all(test, unix))]
mod sdk_services;
mod sync;

use super::approval::{
    self, Approval, BindGrants, Identity, Program, SOURCE_LIMIT, document, real_dir, tree_digest,
};
use crate::{
    host::runtime::{bundle_resources, interpreter},
    server::Canonical,
};

pub(in crate::host) mod session;
#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, symlink};
use crate::{config::NativeConfigFiles, discovery};
use manifest::{Declaration, Implementation};
use record::{Declared, Journal, Receipt, SourceKind};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
pub(crate) use session::built_in;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, symlink};
use std::{
    env, fs,
    io::{self, ErrorKind},
    path::{Component, Path, PathBuf},
    sync::Arc,
    time::{Duration, Instant},
};
use vis_cli::{Arguments, Globals, Output};
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_contract::{
    foreign,
    open::{Object, fields_of},
};
use vis_gateway_core::ports::Random;
use vis_guest::jail::PackageTool;
#[cfg(unix)]
use vis_guest::jail::{Jail, Launcher};
use vis_guest::native::{CommandPaths, Package, PackageToolCommand};
use vis_guest::runtime::{
    Role,
    package::PackageOperation,
    package_tool::{self, PreparedArtifact},
};
use vis_policy::{Egress, Policy, Rule};
#[cfg(windows)]
use vis_tools::native::{Jail, WorkerLauncher as Launcher};

/// The `extension` commands that manage packages.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum PackageCommand {
    List,
    Install,
    Remove,
    Versions,
    Update,
    Sync,
}

impl PackageCommand {
    fn parse(word: &str) -> Option<Self> {
        Some(match word {
            "list" => Self::List,
            "install" => Self::Install,
            "remove" => Self::Remove,
            "versions" => Self::Versions,
            "update" => Self::Update,
            "sync" => Self::Sync,
            _ => return None,
        })
    }
}

pub(crate) fn command(globals: &Globals, op: &str, args: &Arguments) -> Output {
    let Some(op) = PackageCommand::parse(op) else {
        return Output::unimplemented();
    };
    let mut sync_output = None;
    let mut run = || -> io::Result<String> {
        if args.flag("project") && args.flag("global") {
            return Err(bad("Choose --project or --global, not both"));
        }
        let user = globals
            .user_home
            .as_ref()
            .map(PathBuf::from)
            .or_else(|| env::var_os("HOME").map(PathBuf::from))
            .ok_or_else(|| bad("Set HOME or --user-home."))?
            .canonical()?;
        let home = env::var_os("VIS_HOME")
            .filter(|p| !p.is_empty())
            .map(|p| resolved(&expand(p.as_ref(), &user)))
            .unwrap_or_else(|| user.join(".vis"));
        let cwd = env::current_dir()?.canonical()?;
        let global = env::var_os("VIS_EXTENSIONS_DIR")
            .filter(|p| !p.is_empty())
            .map(|p| resolved(&expand(p.as_ref(), &user)))
            .unwrap_or_else(|| home.join("extensions"));
        let project = cwd.join(".vis/extensions");
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?;
        let config = cli_wait(
            &rt,
            Config::read(
                Arc::new(NativeConfigFiles::default()),
                ConfigPaths {
                    home: text(&home)?.into(),
                    root: Some(text(&cwd)?.into()),
                },
                ConfigSources::default(),
            ),
        )
        .map_err(io::Error::other)?;
        let id = globals
            .runtime
            .clone()
            .map_or_else(|| config.runtime(), Ok)
            .map_err(|_| bad("Set a valid runtime ID."))?;
        let catalog = home.join("extension-approvals");
        if matches!(op, PackageCommand::List | PackageCommand::Remove) {
            let scopes = session::layers(&home, &user, Some(&cwd));
            return manage(scopes, &catalog, &id, op, args);
        }
        let store = |root: &Path| root.join(".runtimes").join(&id);
        if let Some(bundle) = env::current_exe()?.parent() {
            crate::host::runtime::stage_bundled(bundle, &home, &id)?;
        }
        let runtime = vis_guest::native::discover_installed(&home)?
            .into_iter()
            .find(|p| p.descriptor().id == id && p.descriptor().roles.contains(&Role::Extension));
        let Some(runtime) = runtime else {
            sync_output = Some(Output::user_error(format!(
                "Runtime {id:?} is not available for extensions."
            )));
            return Ok(String::new());
        };
        let bundle = env::current_exe()?
            .parent()
            .ok_or_else(|| bad("Cannot find the gateway bundle."))?
            .to_owned();
        if !args.flag("trust") {
            match op {
                PackageCommand::Sync if !args.flag("dry-run") => {
                    return Err(bad("Review the declared sources and pass --trust to sync."));
                }
                PackageCommand::Update => {
                    return Err(bad(
                        "Review the source and pass --trust to change the installation.",
                    ));
                }
                PackageCommand::List
                | PackageCommand::Install
                | PackageCommand::Remove
                | PackageCommand::Versions
                | PackageCommand::Sync => (),
            }
        }
        if op == PackageCommand::Sync {
            let runtime = interpreter::bind(runtime, &config.global_raw())?;
            let resources = bundle_resources(&bundle)?;
            sync_output = Some(sync::run(
                InstallHost {
                    home: &home,
                    user: &user,
                    resources: &resources,
                    catalog: &catalog,
                    runtime,
                    artifact_limit: artifact_limit(&config.global_raw())?,
                },
                &cwd,
                &global,
                &rt,
                &config,
                args,
            )?);
            return Ok(String::new());
        }
        let store = store(if args.flag("project") {
            &project
        } else {
            &global
        });
        let home = create_dir(&home)?;

        let source_arg = args
            .value("source")
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| bad("Give an extension source."))?;
        let (revision, version) = (args.value("revision"), args.value("version"));
        let subdirectory = args.value("subdirectory");
        let mut repository = center::Repository::from_source(source_arg, subdirectory)?;
        let mut change = None;
        if matches!(op, PackageCommand::Versions | PackageCommand::Update) {
            let active = center::active(
                &store,
                source_arg,
                repository.as_ref(),
                subdirectory.is_some(),
            )?;
            if let Some(active) = &active {
                let remote = active
                    .repository_url
                    .as_deref()
                    .ok_or_else(|| bad("Local sources do not have approved releases."))?;
                repository =
                    center::Repository::from_source(remote, active.subdirectory.as_deref())?;
            } else if op != PackageCommand::Versions {
                return Err(bad("No active installation matches this extension."));
            }
            let remote = repository
                .as_ref()
                .ok_or_else(|| bad("Use a GitHub owner/repository or Extension Center listing."))?;
            let releases = cli_wait(
                &rt,
                remote.releases(&vis_llm::native::NativeHttp::from_env()?),
            )?;
            if op == PackageCommand::Versions {
                return Ok(center::version_list(&releases, active.as_ref()));
            }
            let active =
                active.ok_or_else(|| bad("No active installation matches this extension."))?;
            let Some(release) = center::change_release(version, &active, releases)? else {
                let name = remote.slug();
                let version = &active.version;
                return Ok(format!(
                    "Selected {name}@{version} (github). No newer approved release. No files replaced.\n"
                ));
            };
            change = Some((active, release));
        }
        if revision.is_some() && version.is_some() {
            return Err(bad("Choose --revision or --version, not both."));
        }
        if revision.is_some_and(|s| !center::sha(s)) {
            return Err(bad("Use a full lowercase Git commit SHA."));
        }
        let resources = bundle_resources(&bundle)?;
        let runtime = interpreter::bind(runtime, &config.global_raw())?;
        let runtime_home = InstallHost {
            home: &home,
            user: &user,
            resources: &resources,
            catalog: &catalog,
            runtime,
            artifact_limit: artifact_limit(&config.global_raw())?,
        };
        let digest = args.value("sha256");
        if digest.is_some() && args.flag("save") {
            return Err(bad("Save only a Git or local directory source."));
        }
        let saved = args
            .flag("save")
            .then(|| save::Save::prepare(&home, &cwd, args.flag("project")))
            .transpose()?;
        if digest.is_some()
            && (op != PackageCommand::Install
                || revision.is_some()
                || version.is_some()
                || repository.is_some())
        {
            return Err(bad(
                "Use --sha256 for an archive, without --revision or --version.",
            ));
        }
        if let Some(repository) = repository {
            let approved = if let Some((_, release)) = &change {
                Some(release.clone())
            } else if revision.is_none() {
                Some(cli_wait(
                    &rt,
                    repository.review(&vis_llm::native::NativeHttp::from_env()?, version),
                )?)
            } else {
                None
            };
            let revision = revision
                .or_else(|| approved.as_ref().map(|row| row.revision.as_str()))
                .ok_or_else(|| bad("Set a valid Git commit SHA."))?;
            runtime_home.checkout_install(
                &store,
                GitOrigin {
                    repository: &repository,
                    revision,
                    approved: approved.as_ref(),
                },
                InstallOptions {
                    expected: change.as_ref().map(|(active, _)| Expectation {
                        name: &active.name,
                        previous: Some(&active.version),
                        release: None,
                    }),
                    save: saved.as_ref(),
                    action: (op == PackageCommand::Update).then_some("Selected"),
                    explicit_review: op == PackageCommand::Install,
                    ..InstallOptions::default()
                },
            )
        } else {
            if revision.is_some() || version.is_some() {
                return Err(bad("Select a revision or version only for GitHub sources."));
            }
            if let Some(digest) = digest {
                if !archive::hex(digest) {
                    return Err(bad("Use a 64-digit lowercase SHA-256 archive digest."));
                }
                let archive = if source_arg.contains("://") {
                    cli_wait(
                        &rt,
                        archive::Source::download(source_arg, subdirectory, digest),
                    )?
                } else {
                    archive::Source::open(source_arg, subdirectory, &user, digest)?
                };
                return runtime_home.install_with(
                    &store,
                    &archive.root,
                    InstallOptions {
                        archive: Some(&archive),
                        explicit_review: true,
                        ..InstallOptions::default()
                    },
                );
            }
            runtime_home.install_with(
                &store,
                &source(args, &user)?,
                InstallOptions {
                    save: saved.as_ref(),
                    explicit_review: true,
                    ..InstallOptions::default()
                },
            )
        }
    };
    match run() {
        Ok(text) => sync_output.unwrap_or_else(|| Output::stdout(text)),
        Err(error) => Output::user_error(error),
    }
}

fn manage(
    mut scopes: impl Iterator<Item = (session::PackageLayer, PathBuf)>,
    catalog: &Path,
    runtime: &str,
    op: PackageCommand,
    args: &Arguments,
) -> io::Result<String> {
    if op == PackageCommand::List {
        return package_list(scopes, runtime);
    }
    let name = args
        .value("name")
        .filter(|name| name_ok(name))
        .ok_or_else(|| bad("Use the installed extension name."))?;
    let scope = session::PackageLayer::of(args.flag("project"));
    let directory = scopes
        .find_map(|(layer, path)| (layer == scope).then_some(path))
        .ok_or_else(|| bad("No active installation matches this extension."))?;
    remove_package(&directory, catalog, runtime, name)
}

fn package_list(
    scopes: impl Iterator<Item = (session::PackageLayer, PathBuf)>,
    runtime: &str,
) -> io::Result<String> {
    use std::fmt::Write as _;
    let mut out = String::new();
    for (scope, root) in scopes {
        let store = root.join(".runtimes").join(runtime);
        let runtime_rows = installed(&store)?
            .into_iter()
            .map(|(name, version)| (name, version, runtime, &store));
        let base = vis_guest::native::Target::host().map(|target| native::base(&root, target));
        let native_rows = base
            .as_deref()
            .map_or_else(|| Ok(Vec::new()), native::installed)?;
        let mut rows: Vec<_> = runtime_rows
            .chain(
                native_rows
                    .into_iter()
                    .zip(base.iter().cycle())
                    .map(|((name, version), base)| (name, version, native::KIND, base)),
            )
            .collect();
        if scope == session::PackageLayer::Global {
            rows.extend(base.iter().flat_map(|base| {
                built_in::versions()
                    .map(move |(name, version)| (name, version, built_in::KIND, base))
            }));
        }
        rows.sort_unstable();
        for (name, version, kind, base) in rows {
            let status = if kind == native::KIND && built_in::reserved(&name) {
                "  ignored: built in"
            } else if disabled(&base.join(&name)) {
                "  disabled"
            } else {
                ""
            };
            writeln!(out, "{}  {name}  {version}  {kind}{status}", scope.as_str())
                .map_err(io::Error::other)?;
        }
    }
    if out.is_empty() {
        return Ok("No packages installed.\n".into());
    }
    Ok(format!("SCOPE  NAME  VERSION  KIND\n{out}"))
}

fn remove_package(
    directory: &Path,
    catalog: &Path,
    runtime: &str,
    name: &str,
) -> io::Result<String> {
    let store = directory.join(".runtimes").join(runtime);
    if let Some(target) = vis_guest::native::Target::host() {
        let base = native::base(directory, target);
        if let Some((_, native_version)) = native::installed(&base)?
            .into_iter()
            .find(|row| row.0 == name)
        {
            if let Some((_, runtime_version)) =
                installed(&store)?.into_iter().find(|row| row.0 == name)
            {
                return Err(io::Error::other(format!(
                    "Both {name}@{native_version} (native) and {name}@{runtime_version} ({runtime}) are installed in this scope. Nothing removed."
                )));
            }
            return native::remove(&base, name);
        }
    }
    remove(&store, catalog, runtime, name)
}

/// Refuse to replace the active package `before` with `payload` when the
/// source is different, or when the same version gets another revision.
/// A new version from the same source replaces it, also when a person
/// installed the active package: the declared pin wins, and the old version
/// stays on disk.
fn replaceable(before: &Receipt, payload: &Receipt, same_version: bool) -> io::Result<()> {
    if before.repository_url != payload.repository_url
        || before.subdirectory != payload.subdirectory
        || before.source != payload.source
    {
        return Err(bad(
            "This name already has a different active source. Remove its link first.",
        ));
    }
    if same_version
        && (before.revision != payload.revision || before.archive_sha256 != payload.archive_sha256)
    {
        return Err(bad(
            "An installed name and version cannot change its source or revision.",
        ));
    }
    Ok(())
}

fn cli_wait<T: Send>(rt: &tokio::runtime::Runtime, work: impl Future<Output = T> + Send) -> T {
    let mut result = None;
    block_on(rt, Box::pin(async { result = Some(work.await) }));
    #[expect(
        clippy::expect_used,
        reason = "block_on returns after the task sets the result"
    )]
    result.expect("the CLI task completed")
}

#[inline(never)]
fn block_on(rt: &tokio::runtime::Runtime, work: vis_gateway_core::ports::BoxFuture<'_, ()>) {
    rt.block_on(work);
}

#[cold]
fn bad(message: &'static str) -> io::Error {
    io::Error::new(ErrorKind::InvalidInput, message)
}
fn text(path: &Path) -> io::Result<&str> {
    path.to_str().ok_or_else(|| bad("Use a UTF-8 path."))
}

fn expand(input: &Path, home: &Path) -> PathBuf {
    input
        .strip_prefix("~")
        .map_or_else(|_| input.to_owned(), |tail| home.join(tail))
}

/// Resolve the links in a store path that the person chose, such as `/tmp` on
/// macOS. The store checks refuse links inside it, not above it. Missing parts
/// stay as given, so the path can name a store that does not exist yet.
pub(crate) fn resolved(path: &Path) -> PathBuf {
    let Ok(absolute) = std::path::absolute(path) else {
        return path.to_owned();
    };
    let mut existing = absolute.as_path();
    let mut rest = Vec::new();
    loop {
        if let Ok(real) = existing.canonical() {
            return rest.iter().rev().fold(real, |path, part| path.join(part));
        }
        match (existing.parent(), existing.file_name()) {
            (Some(parent), Some(name)) => {
                rest.push(name.to_owned());
                existing = parent;
            }
            _ => return absolute,
        }
    }
}

fn name_ok(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 100
        && name.split('-').all(|word| {
            !word.is_empty()
                && word
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
        })
}

fn number(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 9
        && (value == "0" || !value.starts_with('0'))
        && value.bytes().all(|b| b.is_ascii_digit())
}

fn version_ok(version: &str) -> bool {
    let mut parts = version.split('.');
    if !parts.next().is_some_and(number) || !parts.next().is_some_and(number) {
        return false;
    }
    let Some(patch) = parts.next() else {
        return false;
    };
    let (n, suffix) = patch.split_at(patch.bytes().take_while(u8::is_ascii_digit).count());
    parts.next().is_none()
        && number(n)
        && (suffix.is_empty()
            || ["a", "b", "rc"]
                .into_iter()
                .any(|tag| suffix.strip_prefix(tag).is_some_and(number)))
}

const IGNORE_RULES: &str = "# Installed packages and private installer state.\n/*/\n/.*\n";

/// Create the package store and append Git ignore rules. Existing rules stay.
fn prepare_directory(destination: &Path) -> io::Result<()> {
    let destination = create_dir(destination)?;
    let ignore = destination.join(".gitignore");
    let existing = match fs::symlink_metadata(&ignore) {
        Ok(meta) if meta.file_type().is_symlink() => {
            return Err(bad("Extension ignore rules must not be a symlink."));
        }
        Ok(_) => fs::read_to_string(&ignore)?,
        Err(e) if e.kind() == ErrorKind::NotFound => String::new(),
        Err(e) => return Err(e),
    };
    if existing.ends_with(IGNORE_RULES) {
        return Ok(());
    }
    let separator = if existing.is_empty() || existing.ends_with('\n') {
        ""
    } else {
        "\n"
    };
    let mut file = fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&ignore)?;
    io::Write::write_all(&mut file, format!("{separator}{IGNORE_RULES}").as_bytes())
}

// Create a missing directory without following directory links in the store.
fn create_dir(path: &Path) -> io::Result<PathBuf> {
    let path = std::path::absolute(path)?;
    if !path.exists() {
        let parent = path.parent().ok_or_else(|| bad("Use a store directory."))?;
        create_dir(parent)?;
        match fs::DirBuilder::new().mode(0o700).create(&path) {
            Ok(()) => (),
            Err(e) if e.kind() == ErrorKind::AlreadyExists => (),
            Err(e) => return Err(e),
        }
    }
    real_dir(&path)?;
    Ok(path)
}

fn source(args: &Arguments, user: &Path) -> io::Result<PathBuf> {
    local_source(
        args.value("source").unwrap_or_default(),
        args.value("subdirectory"),
        user,
    )
}

fn local_source(input: &str, subdirectory: Option<&str>, user: &Path) -> io::Result<PathBuf> {
    let raw = expand(Path::new(input), user);
    if raw.as_os_str().is_empty() || !raw.exists() {
        return Err(bad(
            "Use a local source directory or its vis-extension.json file.",
        ));
    }
    let raw = raw.canonical()?;
    let root = if raw.is_file() && raw.file_name().is_some_and(|p| p == "vis-extension.json") {
        raw.parent().unwrap_or(&raw)
    } else {
        &raw
    };
    let root =
        subdirectory.map_or_else(|| Ok(root.to_owned()), |path| confined(root, path, &[]))?;
    real_dir(&root)?;
    Ok(root)
}

fn pointer(container: &Path, name: &str) -> io::Result<Option<String>> {
    let path = container.join(name);
    let path = match path.read_link() {
        Err(e) if e.kind() == ErrorKind::NotFound => return Ok(None),
        other => other?,
    };
    Ok(Some(
        path.to_str()
            .filter(|s| version_ok(s))
            .ok_or_else(|| bad("An unmanaged package pointer exists. No files replaced."))?
            .into(),
    ))
}

fn installed(store: &Path) -> io::Result<Vec<(String, String)>> {
    if !store.exists() {
        return Ok(Vec::new());
    }
    real_dir(store)?;
    let mut rows = Vec::new();
    for entry in store.read_dir()? {
        let entry = entry?;
        let path = entry.path();
        let Some(name) = entry.file_name().into_string().ok().filter(|s| name_ok(s)) else {
            continue;
        };
        if real_dir(&path).is_err() {
            continue;
        }
        if let Ok(Some(version)) = pointer(&path, "current")
            && snapshot_data(&path, &name, &version).is_ok()
        {
            rows.push((name, version));
        }
    }
    rows.sort_unstable();
    Ok(rows)
}

fn snapshot_data(container: &Path, name: &str, version: &str) -> io::Result<Receipt> {
    let snapshot = container.join(version);
    real_dir(&snapshot)?;
    let data: Receipt = document(&snapshot.join("receipt.json"), 128 * 1024)?;
    if data.name != name || data.version != version {
        return Err(bad("The package has no install receipt."));
    }
    Ok(data)
}

fn remove(store: &Path, catalog: &Path, id: &str, name: &str) -> io::Result<String> {
    let missing = || bad("No active installation matches this extension.");
    if !name_ok(name) {
        return Err(bad("Use the installed extension name."));
    }
    real_dir(store).map_err(|_| missing())?;
    let _lock = claim(store)?;
    let container = store.join(name);
    real_dir(&container).map_err(|_| missing())?;
    recover(&container, catalog, id)?;
    let version = pointer(&container, "current")?.ok_or_else(missing)?;
    let data = snapshot_data(&container, name, &version)?;
    unlink_current(&container, catalog, id, &version)?;
    Ok(format!(
        "Removed {name}@{version} ({}). The active link was removed. Its source is unchanged.\n",
        data.kind().name()
    ))
}

// The store lock and expected active version are checked by the caller.
fn unlink_current(container: &Path, catalog: &Path, id: &str, version: &str) -> io::Result<()> {
    let txn = journal(
        container,
        &Journal {
            previous: Some(version.into()),
            ..Journal::default()
        },
    )?;
    fs::remove_file(container.join("current"))?;
    finish(container, &txn, catalog, id, Some(version), None)
}

fn disabled(container: &Path) -> bool {
    // Fail closed on any marker, including one the host cannot read.
    !container
        .join(".disabled")
        .symlink_metadata()
        .is_err_and(|e| e.kind() == ErrorKind::NotFound)
}

fn claim(store: &Path) -> io::Result<fs::File> {
    let path = store.join(".vis-claims.lock");
    if path.symlink_metadata().is_ok_and(|m| !m.is_file()) {
        return Err(bad("The store lock must be a regular file."));
    }
    discovery::lock(&path)
}

fn journal(container: &Path, row: &Journal) -> io::Result<PathBuf> {
    let txn = container.join(".transaction");
    fs::DirBuilder::new().mode(0o700).create(&txn)?;
    write(&txn.join("journal.json"), row)?;
    Ok(txn)
}

fn write(path: &Path, data: &impl Serialize) -> io::Result<()> {
    discovery::write_atomic(
        path,
        &vis_codec::json::to_vec(data).map_err(io::Error::other)?,
    )
}

fn finish(
    container: &Path,
    txn: &Path,
    catalog: &Path,
    id: &str,
    previous: Option<&str>,
    owner: Option<&str>,
) -> io::Result<()> {
    if pointer(container, ".sync-current")?.as_deref() != owner {
        point(container, txn, ".sync-current", owner)?;
    }
    if let Some(previous) = previous {
        approval::retire(catalog, id, &container.join(previous))?;
    }
    fs::remove_dir_all(txn)?;
    keep_one(container, catalog, id)
}

/// Keep one installed version of a package: the active one, and the one that
/// sync owns when it differs. Every other version, each hidden copy that a
/// preparation replaced at the same version, and their approvals are deleted.
/// A worker runs from its own copy of the snapshot, so this never stops one.
/// Call it with the store lock held and no open transaction.
fn keep_one(container: &Path, catalog: &Path, id: &str) -> io::Result<()> {
    let keep: Vec<String> = [
        pointer(container, "current")?,
        pointer(container, ".sync-current")?,
    ]
    .into_iter()
    .flatten()
    .collect();
    for entry in fs::read_dir(container)? {
        let entry = entry?;
        if !entry.file_type()?.is_dir() {
            continue;
        }
        let Some(name) = entry.file_name().to_str().map(str::to_owned) else {
            continue;
        };
        let replaced = name
            .strip_prefix('.')
            .and_then(|rest| rest.split_once(".old-"))
            .is_some_and(|(version, _)| version_ok(version));
        let other = version_ok(&name) && !keep.contains(&name);
        if other {
            approval::forget(catalog, id, &entry.path())?;
        }
        if replaced || other {
            fs::remove_dir_all(entry.path())?;
        }
    }
    Ok(())
}

/// Move an installed snapshot to `.<version>.<suffix>`, or `-2` to `-100`, so
/// that the new preparation can take its name. `keep_one` deletes it when the
/// install finishes.
fn retire_snapshot(container: &Path, version: &str, suffix: &str) -> io::Result<PathBuf> {
    let target = (1..=100)
        .map(|index| {
            container.join(if index == 1 {
                format!(".{version}.{suffix}")
            } else {
                format!(".{version}.{suffix}-{index}")
            })
        })
        .find(|path| path.symlink_metadata().is_err())
        .ok_or_else(|| {
            io::Error::other(format!("Remove old .{version}.{suffix} folders first."))
        })?;
    fs::rename(container.join(version), &target)?;
    Ok(target)
}

/// Prepare again each installed package whose approval a runtime update
/// carried, in the stores of `stores`. The reviewed files must stay the same,
/// so the approval is kept. Answers one line for each package.
pub(crate) fn rebuild_carried(
    home: &Path,
    user: &Path,
    id: &str,
    stores: &[PathBuf],
) -> io::Result<Vec<String>> {
    let runtime = vis_guest::native::discover_installed(home)?
        .into_iter()
        .find(|p| p.descriptor().id == id && p.descriptor().roles.contains(&Role::Extension))
        .ok_or_else(|| {
            io::Error::other(format!("Runtime {id:?} is not available for extensions."))
        })?;
    let runtime = interpreter::bind_local(runtime, home)?;
    let catalog = home.join("extension-approvals");
    let bundle = env::current_exe()?
        .parent()
        .ok_or_else(|| bad("Cannot find the gateway bundle."))?
        .to_owned();
    let resources = bundle_resources(&bundle)?;
    let digest = runtime.review(&home.join("runtimes"))?;
    let host = InstallHost {
        home,
        user,
        resources: &resources,
        catalog: &catalog,
        runtime,
        artifact_limit: artifact_limit(&Value::Null)?,
    };
    let version = interpreter::approval_version(&host.runtime);
    let mut lines = Vec::new();
    for store in stores {
        for (name, installed_version) in installed(store)? {
            let container = store.join(&name);
            let snapshot = container.join(&installed_version);
            let identity = Identity::new(&snapshot, id, &version, &digest)?;
            let Some(row) = approval::carried(&catalog, &identity) else {
                continue;
            };
            let reviewed = row.reviewed_digest.unwrap_or_default();
            let result = host.rebuild(store, &container, &name, &installed_version, &reviewed);
            lines.push(match result {
                Ok(_) => format!("Prepared {name}@{installed_version} again for {id} {version}."),
                Err(error) => format!(
                    "Could not prepare {name}@{installed_version} again for {id} {version}: {error}"
                ),
            });
        }
    }
    Ok(lines)
}

impl InstallHost<'_> {
    /// Install one package again from the source in its receipt.
    fn rebuild(
        &self,
        store: &Path,
        container: &Path,
        name: &str,
        version: &str,
        reviewed: &str,
    ) -> io::Result<String> {
        let receipt = snapshot_data(container, name, version)?;
        let options = InstallOptions {
            expected: Some(Expectation {
                name,
                previous: Some(version),
                release: None,
            }),
            kept_review: Some(reviewed),
            ..InstallOptions::default()
        };
        if let (Some(url), Some(revision)) = (&receipt.repository_url, &receipt.revision) {
            let folder = receipt.subdirectory.as_deref().filter(|s| !s.is_empty());
            let repository = center::Repository::from_source(url, folder)?
                .ok_or_else(|| bad("The receipt names no GitHub repository."))?;
            return self.checkout_install(
                store,
                GitOrigin {
                    repository: &repository,
                    revision,
                    approved: None,
                },
                options,
            );
        }
        let source = receipt
            .source
            .filter(|_| receipt.archive_sha256.is_none())
            .ok_or_else(|| bad("Install an archive package again with --sha256."))?;
        self.install_with(store, Path::new(&source), options)
    }
}

fn point(container: &Path, txn: &Path, name: &str, target: Option<&str>) -> io::Result<()> {
    let existing = pointer(container, name)?;
    let path = container.join(name);
    if let Some(target) = target {
        let stage = txn.join(name);
        unlink(&stage)?;
        symlink(target, &stage)?;
        fs::rename(stage, path)?;
    } else if existing.is_some() {
        fs::remove_file(path)?;
    }
    Ok(())
}

fn unlink(path: &Path) -> io::Result<()> {
    match fs::remove_file(path) {
        Err(e) if e.kind() == ErrorKind::NotFound => Ok(()),
        result => result,
    }
}

fn recover(container: &Path, catalog: &Path, id: &str) -> io::Result<()> {
    let txn = container.join(".transaction");
    if txn
        .symlink_metadata()
        .is_err_and(|e| e.kind() == ErrorKind::NotFound)
    {
        return Ok(());
    }
    real_dir(&txn)?;
    let row: Value = match document(&txn.join("journal.json"), 4096) {
        Err(e) if e.kind() == ErrorKind::NotFound => return fs::remove_dir_all(&txn),
        result => result?,
    };
    let row: Journal = serde_json::from_value(row)
        .map_err(|_| bad("The package transaction is not valid. No files replaced."))?;
    let current = pointer(container, "current")?;
    if current == row.next && legacy::abandoned(container, catalog, &row)? {
        // The cutover record is missing: undo the switch and keep the old package.
        point(container, &txn, "current", None)?;
        point(container, &txn, ".sync-current", None)?;
        discard(container, &txn, catalog, id, &row)
    } else if current == row.next {
        let previous = row.previous.as_deref().filter(|_| row.previous != row.next);
        finish(container, &txn, catalog, id, previous, row.owner.as_deref())
    } else if current == row.previous {
        discard(container, &txn, catalog, id, &row)
    } else {
        Err(bad(
            "The active package changed during a transaction. No files replaced.",
        ))
    }
}

// Remove the approval and the created snapshot of an unfinished transaction.
fn discard(
    container: &Path,
    txn: &Path,
    catalog: &Path,
    id: &str,
    row: &Journal,
) -> io::Result<()> {
    if let Some(next) = &row.next {
        let snapshot = container.join(next);
        let identity = Identity::new(&snapshot, id, &row.runtime_version, &row.runtime_digest)?;
        if catalog.exists() {
            real_dir(catalog)?;
            unlink(&approval::receipt_path(catalog, &identity))?;
        }
        if row.created && snapshot.exists() {
            fs::remove_dir_all(snapshot)?;
        }
    }
    fs::remove_dir_all(txn)
}

fn declared_entry<'a>(
    root: &Path,
    declaration: &'a Declaration,
    id: &str,
) -> io::Result<(&'a str, &'a str)> {
    let rows = &declaration.implementations;
    let Some(Implementation::Entry(implementation)) = rows.get(id) else {
        return Err(if rows.contains_key("native") {
            io::Error::other(
                "The package is native. Install it from its Extension Center ID or the vis-extension-release.json of its release.",
            )
        } else {
            io::Error::other(format!("The package has no {id} implementation."))
        });
    };
    let entry = implementation.split('#').next().unwrap_or_default();
    if !confined(root, entry, SOURCE_PRIVATE).is_ok_and(|path| path.is_file()) {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!("The package has no {id} entry at {entry}."),
        ));
    }
    Ok((implementation, entry))
}

fn confined(root: &Path, entry: &str, reserved: &[&str]) -> io::Result<PathBuf> {
    let fail = || bad("Use a relative path inside the package, without links or reserved names.");
    if entry.is_empty()
        || entry.len() > 1024
        || entry.contains(['\\', ':'])
        || entry.chars().any(char::is_control)
    {
        return Err(fail());
    }
    let mut parts = Path::new(entry).components();
    let Some(Component::Normal(first)) = parts.next() else {
        return Err(fail());
    };
    if reserved.iter().any(|r| first.eq_ignore_ascii_case(r)) {
        return Err(fail());
    }
    let mut path = root.join(first);
    for part in parts {
        let Component::Normal(part) = part else {
            return Err(fail());
        };
        path.push(part);
    }
    let meta = path.symlink_metadata()?;
    if !(meta.is_dir() || meta.is_file()) || path.canonical()? != path {
        return Err(fail());
    }
    Ok(path)
}

const PRIVATE: &[&str] = &[".git", "receipt.json", "prepared.json"];
const SOURCE_PRIVATE: &[&str] = &[
    ".git",
    "receipt.json",
    "prepared.json",
    "classpath.json",
    "deps",
];

struct CopyBudget {
    limits: (usize, u64),
    artifact: PreparedArtifact,
}

impl CopyBudget {
    fn new(limits: (usize, u64)) -> Self {
        Self {
            limits,
            artifact: PreparedArtifact::default(),
        }
    }

    fn entry(&mut self) -> io::Result<()> {
        self.artifact.entries += 1;
        if self.artifact.entries as usize > self.limits.0 {
            return Err(bad("The package exceeds its entry limit."));
        }
        Ok(())
    }

    fn file(&mut self, size: u64) -> io::Result<()> {
        self.artifact.bytes = self.artifact.bytes.saturating_add(size);
        if self.artifact.bytes > self.limits.1 {
            return Err(bad("The package exceeds its byte limit."));
        }
        self.artifact.largest_file_bytes = self.artifact.largest_file_bytes.max(size);
        Ok(())
    }
}

fn artifact_limit(global: &Value) -> io::Result<(usize, u64)> {
    #[derive(Deserialize)]
    #[serde(default)]
    struct Limits {
        max_entries: usize,
        max_bytes: u64,
    }
    impl Default for Limits {
        fn default() -> Self {
            let (max_entries, max_bytes) = approval::ARTIFACT_LIMIT;
            Self {
                max_entries,
                max_bytes,
            }
        }
    }
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Global {
        extension_artifact_limits: Value,
    }
    let limits = match foreign::view::<Global>(global).extension_artifact_limits {
        Value::Null => return Ok(approval::ARTIFACT_LIMIT),
        limits @ Value::Object(_) => Limits::deserialize(limits).ok(),
        Value::Bool(_) | Value::Number(_) | Value::String(_) | Value::Array(_) => {
            return Err(bad("Set global extension artifact limits in a map."));
        }
    };
    let (entries, bytes) = approval::ARTIFACT_LIMIT;
    limits
        .map(|limits| (limits.max_entries, limits.max_bytes))
        .filter(|limits| limits.0 <= entries && limits.1 <= bytes)
        .ok_or_else(|| bad("Set a valid global extension artifact limit."))
}

fn dropped_files(
    mut artifact: PreparedArtifact,
    names: Option<Vec<String>>,
) -> io::Result<PreparedArtifact> {
    let names = names.unwrap_or_default();
    let unique: std::collections::BTreeSet<_> = names.iter().collect();
    if unique.len() != names.len()
        || names.iter().any(|name| name.is_empty())
        || vis_codec::json::to_vec(&names)?.len() > 64 * 1024
    {
        return Err(bad("Use a bounded list of distinct dropped-file names."));
    }
    artifact.dropped_files = names;
    Ok(artifact)
}

fn copy_path(path: &Path, dest: &Path, budget: &mut CopyBudget) -> io::Result<()> {
    let fail = || bad("The package files changed during the copy.");
    budget.entry()?;
    let meta = path.symlink_metadata()?;
    if path.canonical()? != path || dest.starts_with(path) {
        return Err(fail());
    }
    if meta.is_dir() {
        create_dir(dest)?;
        for entry in path.read_dir()? {
            let entry = entry?;
            copy_path(&entry.path(), &dest.join(entry.file_name()), budget)?;
        }
    } else if meta.is_file() {
        budget.file(meta.len())?;
        approval::copy_regular(path, dest, &meta)?;
    } else {
        return Err(fail());
    }
    Ok(())
}

fn copy_paths(
    root: &Path,
    dest: &Path,
    mut paths: Vec<PathBuf>,
    limits: (usize, u64),
) -> io::Result<PreparedArtifact> {
    paths.sort_unstable();
    let mut parents: Vec<PathBuf> = Vec::new();
    let mut implicit = std::collections::BTreeSet::new();
    let mut budget = CopyBudget::new(limits);
    for path in paths {
        if parents.iter().any(|parent| path.starts_with(parent)) {
            continue;
        }
        let relative = path.strip_prefix(root).map_err(io::Error::other)?;
        let parent = relative
            .parent()
            .ok_or_else(|| bad("Use an artifact under its root."))?;
        for directory in parent.ancestors().take_while(|d| !d.as_os_str().is_empty()) {
            if implicit.insert(directory.to_owned()) {
                budget.entry()?;
            }
        }
        create_dir(&dest.join(parent))?;
        copy_path(&path, &dest.join(relative), &mut budget)?;
        parents.push(path);
    }
    Ok(budget.artifact)
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct InstallHost<'a> {
    home: &'a Path,
    user: &'a Path,
    #[cfg_attr(windows, allow(dead_code))]
    resources: &'a Path,
    catalog: &'a Path,
    runtime: Package,
    artifact_limit: (usize, u64),
}

struct GitOrigin<'a> {
    repository: &'a center::Repository,
    revision: &'a str,
    approved: Option<&'a center::Release>,
}

struct Expectation<'a> {
    name: &'a str,
    previous: Option<&'a str>,
    release: Option<&'a str>,
}

#[derive(Default)]
struct InstallOptions<'a> {
    git: Option<GitOrigin<'a>>,
    archive: Option<&'a archive::Source<'a>>,
    expected: Option<Expectation<'a>>,
    managed: bool,
    save: Option<&'a save::Save>,
    action: Option<&'static str>,
    legacy: Option<legacy::Cutover<'a>>,
    /// A rebuild for a new runtime version: the reviewed files must have this digest.
    kept_review: Option<&'a str>,
    explicit_review: bool,
}

impl InstallHost<'_> {
    fn checkout_install<'a>(
        &self,
        store: &Path,
        origin: GitOrigin<'a>,
        mut options: InstallOptions<'a>,
    ) -> io::Result<String> {
        let (_checkout, source) = origin.repository.checkout(origin.revision)?;
        options.git = Some(origin);
        self.install_with(store, &source, options)
    }

    fn install_with(
        &self,
        store: &Path,
        source: &Path,
        options: InstallOptions<'_>,
    ) -> io::Result<String> {
        let InstallOptions {
            git,
            archive,
            expected,
            managed,
            save,
            action,
            legacy,
            kept_review,
            explicit_review,
        } = options;
        let action = action.unwrap_or("Installed");
        let managed = managed || save.is_some();
        let runtime = &self.runtime;
        let descriptor = runtime.descriptor();
        let id = &descriptor.id;
        let version_runtime = &interpreter::approval_version(runtime);
        let runtime_digest = runtime.review(&self.home.join("runtimes"))?;
        let declaration =
            Declaration::read(document(&source.join("vis-extension.json"), 128 * 1024)?)?;
        let name = Some(declaration.name.as_str())
            .filter(|s| name_ok(s))
            .ok_or_else(|| bad("Use a valid extension package name."))?;
        let version = declaration
            .version
            .as_deref()
            .filter(|s| version_ok(s))
            .ok_or_else(|| bad("Use a release version in vis-extension.json."))?;
        if let Some(approved) = git.as_ref().and_then(|g| g.approved)
            && (approved.name != name || approved.version != version)
        {
            return Err(bad(
                "The package contract does not match the reviewed release.",
            ));
        }
        if declaration.runtime.is_some()
            || !matches!(declaration.contract_version, Some(1 | 2))
            || declaration.tools.is_none()
            || declaration.description.is_none()
            || declaration.category.is_none()
        {
            return Err(bad("Use a publication declaration in vis-extension.json."));
        }
        let (implementation, entry) = declared_entry(source, &declaration, id)?;
        if expected.as_ref().is_some_and(|active| {
            active.name != name || active.release.is_some_and(|release| release != version)
        }) {
            return Err(bad(
                "The package contract does not match the installed or configured name.",
            ));
        }
        if let Some(destination) = store.parent().and_then(Path::parent) {
            prepare_directory(destination)?;
        }
        let store = create_dir(store)?;
        let _lock = claim(&store)?;
        let container = create_dir(&store.join(name))?;
        recover(&container, self.catalog, id)?;
        let previous = pointer(&container, "current")?;
        if let Some(expected) = &expected
            && previous.as_deref() != expected.previous
        {
            return Err(bad("The installation changed. Run the command again."));
        }
        let owner = pointer(&container, ".sync-current")?;
        legacy::check_conflict(
            legacy.as_ref(),
            &container,
            version,
            previous.as_deref(),
            owner.as_deref(),
        )?;
        let mode = if git.is_some() {
            SourceKind::Github
        } else if archive.is_some() {
            SourceKind::Archive
        } else {
            SourceKind::Source
        };
        let location = match (&git, archive) {
            (Some(_), _) => None,
            (None, Some(archive)) => Some(archive.location.as_str()),
            (None, None) => Some(text(source)?),
        };
        let folder = archive
            .map(|a| a.folder)
            .or_else(|| git.as_ref().map(|g| g.repository.folder.as_str()));
        let payload = Receipt {
            name: name.into(),
            version: version.into(),
            source: location.map(str::to_owned),
            repository_url: git.as_ref().map(|g| g.repository.url.clone()),
            revision: git.as_ref().map(|g| g.revision.to_owned()),
            subdirectory: Some(folder.unwrap_or_default().to_owned()),
            archive_sha256: archive.map(|a| a.digest.to_owned()),
        };
        let save_source = || {
            if let Some(save) = save {
                let row = if let Some(git) = &git {
                    let folder = &git.repository.folder;
                    Declared {
                        source: git.repository.url.clone(),
                        subdirectory: Some(folder.clone()).filter(|folder| !folder.is_empty()),
                        revision: Some(git.revision.to_owned()),
                        version: None,
                    }
                } else {
                    Declared {
                        source: text(source)?.to_owned(),
                        ..Declared::default()
                    }
                };
                save.commit(self.user, name, row)?;
            }
            Ok::<_, io::Error>(())
        };
        if let Some(previous) = previous.as_deref() {
            let before = snapshot_data(&container, name, previous)?;
            replaceable(&before, &payload, previous == version)?;
        }
        let snapshot = container.join(version);
        let identity = Identity::new(&snapshot, id, version_runtime, &runtime_digest)?;
        let executables = review_programs(&declaration, explicit_review)?;
        session::grants::rows(&declaration)?;
        let next_owner = if managed || owner.is_some() && owner == previous {
            Some(version)
        } else {
            owner.as_deref()
        };
        // A local source can change at the same version, and a new runtime version
        // can need another environment. Both are prepared again.
        if previous.as_deref() == Some(version)
            && mode != SourceKind::Source
            && approval::carried(self.catalog, &identity).is_none()
            && let Ok(mut receipt) = approval::verify(self.catalog, &identity, &snapshot)
        {
            if document::<Value>(&snapshot.join("vis-extension.json"), 128 * 1024)?
                != declaration.json
            {
                return Err(bad(
                    "An installed name and version cannot change its declaration.",
                ));
            }
            receipt.executables = Some(executables.clone());
            approval::verify_executables(&declaration, &receipt.executables)?;
            save_source()?;
            write(&approval::receipt_path(self.catalog, &identity), &receipt)?;
            if owner.as_deref() != next_owner {
                let txn = journal(
                    &container,
                    &Journal {
                        previous: Some(version.into()),
                        next: Some(version.into()),
                        owner: next_owner.map(str::to_owned),
                        created: false,
                        runtime_version: version_runtime.clone(),
                        runtime_digest,
                        migration: false,
                    },
                )?;
                finish(&container, &txn, self.catalog, id, None, next_owner)?;
            }
            return Ok(installed_message(
                action,
                name,
                version,
                mode,
                git.as_ref(),
                &executables,
                None,
            ));
        }
        let existing = snapshot.symlink_metadata().is_ok();
        let carried = existing
            .then(|| approval::carried(self.catalog, &identity))
            .flatten();
        if existing {
            // A local source can change at the same version, also its declaration.
            let frozen = snapshot_data(&container, name, version)?;
            if frozen != payload
                || mode != SourceKind::Source
                    && document::<Value>(&snapshot.join("vis-extension.json"), 128 * 1024)?
                        != declaration.json
            {
                return Err(bad(
                    "An installed name and version cannot change its source or revision.",
                ));
            }
        }
        if source.starts_with(self.home)
            || self.home.starts_with(source)
            || store.starts_with(source)
            || self.user == source
        {
            return Err(bad(
                "Use a source directory separate from the gateway state and install store.",
            ));
        }
        let catalog = create_dir(self.catalog)?;
        let temp = env::temp_dir().canonical()?;
        let number = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| bad("Cannot generate a package directory ID."))?;
        let scratch = temp.join(format!("vis-extension-{number}"));
        fs::DirBuilder::new().mode(0o700).create(&scratch)?;
        let scratch = Scratch(scratch);
        #[cfg(unix)]
        let jail = Jail::load(self.resources, &scratch.0)?;
        #[cfg(unix)]
        let launcher = Launcher::new(
            jail,
            |_: &vis_guest::native::LaunchPurpose| Err(bad("Use the package tool profile.")),
            self.user.to_owned(),
            scratch.0.clone(),
        );
        #[cfg(windows)]
        let launcher = Jail::load(self.resources, &scratch.0)?;
        let run = |command, request: &Object, read: &Path, writes: Vec<PathBuf>| {
            let environment = runtime.environment(&scratch.0, &scratch.0, |_| None);
            let mut policy = Policy {
                enabled: true,
                read_only: vec![read.to_owned()],
                read_write: writes,
                ..Policy::default()
            };
            policy
                .deny_write
                .push(Rule::literal(read.to_owned()).map_err(io::Error::other)?);
            let profile = policy
                .profile(&[], None, Egress::Off)
                .ok_or_else(|| bad("The OS jail is required."))?;
            let tool = PackageTool {
                package: runtime,
                command,
                paths: CommandPaths {
                    scratch_dir: Some(&scratch.0),
                    package_dir: Some(read),
                },
                request,
                profile,
                environment: &environment,
                deadline: Instant::now() + Duration::from_secs(60),
                output_limit: 1024 * 1024,
            };
            #[cfg(unix)]
            return launcher.run_package_tool(tool);
            #[cfg(windows)]
            vis_tools::native::run_package_tool(&launcher, tool)
        };
        if runtime.operation_unavailable(PackageOperation::Tool) {
            return Err(bad("The runtime package tool is not available."));
        }
        let declared = declaration.json.as_object();
        let declared = declared.ok_or_else(|| bad("Invalid package request."))?;
        let inspected: package_tool::InspectResult = serde_json::from_value(run(
            PackageToolCommand::Inspect,
            &fields_of(package_tool::Inspect {
                root: text(source)?.to_owned(),
                declaration: declared.clone(),
                implementation: implementation.to_owned(),
            }),
            source,
            vec![],
        )?)?;
        if !inspected.problems.is_empty() {
            return Err(bad("The runtime found problems with the package."));
        }
        let files: package_tool::FilesResult = serde_json::from_value(run(
            PackageToolCommand::Files,
            &fields_of(package_tool::Files {
                root: text(source)?.to_owned(),
                implementation: implementation.to_owned(),
            }),
            source,
            vec![],
        )?)?;
        let mut paths = files
            .paths
            .iter()
            .map(|p| confined(source, p, SOURCE_PRIVATE))
            .collect::<io::Result<Vec<_>>>()?;
        for skill in &declaration.skills {
            let path = confined(source, skill.path(), SOURCE_PRIVATE)?;
            if path == source.join(entry).parent().unwrap_or(source)
                || !confined(&path, "SKILL.md", &[])?.is_file()
            {
                return Err(bad(
                    "Put shared skills in a separate directory with a regular SKILL.md file.",
                ));
            }
            paths.push(path);
        }
        let txn = journal(
            &container,
            &Journal {
                previous: previous.clone(),
                next: Some(version.into()),
                owner: next_owner.map(str::to_owned),
                created: !existing,
                runtime_version: version_runtime.clone(),
                runtime_digest: runtime_digest.clone(),
                migration: legacy.is_some(),
            },
        )?;
        let prepared = (|| {
            let stage = create_dir(&txn.join("snapshot"))?;
            paths.push(source.join("vis-extension.json"));
            copy_paths(source, &stage, paths, SOURCE_LIMIT)?;
            if document::<Value>(&stage.join("vis-extension.json"), 128 * 1024)? != declaration.json
                || !confined(&stage, entry, SOURCE_PRIVATE)?.is_file()
            {
                return Err(bad(
                    "The declaration or implementation changed during install.",
                ));
            }
            legacy::check_stage(legacy.as_ref(), &stage)?;
            write(&stage.join("receipt.json"), &payload)?;
            let reviewed_digest = tree_digest(&stage)?;
            if kept_review.is_some_and(|kept| kept != reviewed_digest) {
                return Err(bad(
                    "The package files differ from its review. Review them and run `vis-agent extension sync --trust`.",
                ));
            }
            let frozen = existing
                .then(|| approval::retired_row(&catalog, &identity, &snapshot).ok())
                .flatten()
                .filter(|row| row.reviewed_digest.as_ref() == Some(&reviewed_digest));
            let (digest, artifact) = if let Some(row) = frozen {
                (row.snapshot_digest, row.prepared_artifact)
            } else {
                let prepared_root = if existing {
                    stage
                } else {
                    fs::rename(stage, &snapshot)?;
                    snapshot.clone()
                };
                let out = create_dir(&scratch.0.join("out"))?;
                let cache = create_dir(&scratch.0.join("cache"))?;
                let reply: package_tool::PrepareResult = serde_json::from_value(run(
                    PackageToolCommand::Prepare,
                    &fields_of(package_tool::Prepare {
                        snapshot: text(&prepared_root)?.to_owned(),
                        out_dir: text(&out)?.to_owned(),
                        cache_dir: text(&cache)?.to_owned(),
                        implementation: implementation.to_owned(),
                    }),
                    &prepared_root,
                    vec![out.clone(), cache],
                )?)?;
                if tree_digest(&prepared_root)? != reviewed_digest {
                    return Err(bad("The staged source changed during preparation."));
                }
                if reply.artifacts.len() > 4096 {
                    return Err(bad("The package declared too many artifact paths."));
                }
                let artifacts = reply
                    .artifacts
                    .iter()
                    .map(|p| confined(&out, p, PRIVATE))
                    .collect::<io::Result<Vec<_>>>()?;
                let prepared = Value::Object(reply.prepared);
                if vis_codec::json::to_vec(&prepared)?.len() > 64 * 1024 {
                    return Err(bad("The prepared package data exceeds 64 KiB."));
                }
                let artifact = dropped_files(
                    copy_paths(&out, &prepared_root, artifacts, self.artifact_limit)?,
                    reply.dropped_files,
                )?;
                let artifact = (artifact.entries > 0 || !artifact.dropped_files.is_empty())
                    .then_some(artifact);
                write(&prepared_root.join("prepared.json"), &prepared)?;
                let digest = tree_digest(&prepared_root)?;
                if existing && tree_digest(&snapshot)? != digest {
                    // Keep the old snapshot under a hidden name and use the new one.
                    let suffix = approval::replaced_snapshot(
                        mode == SourceKind::Source,
                        carried.as_ref(),
                        &reviewed_digest,
                    )?;
                    retire_snapshot(&container, version, suffix)?;
                    fs::rename(&prepared_root, &snapshot)?;
                }
                (digest, artifact)
            };
            runtime.verify(&self.home.join("runtimes"), &runtime_digest)?;
            let approved_by = self
                .user
                .file_name()
                .and_then(|p| p.to_str())
                .unwrap_or("local-user");
            let receipt = Approval {
                path: identity.path.clone(),
                runtime_id: identity.runtime_id.clone(),
                runtime_version: identity.runtime_version.clone(),
                runtime_digest: identity.runtime_digest.clone(),
                trust: true,
                bind_grants: BindGrants::ReviewedCode,
                approved_by: approved_by.to_owned(),
                revision: payload.revision.clone(),
                reviewed_digest: Some(reviewed_digest),
                snapshot_digest: digest,
                grants: session::grants::rows(&declaration)?.to_vec(),
                executables: Some(executables.clone()),
                prepared_artifact: artifact.clone(),
                legacy_migration: legacy.is_some(),
            };
            approval::verify_executables(&declaration, &receipt.executables)?;
            write(&approval::receipt_path(&catalog, &identity), &receipt)?;
            save_source()?;
            point(&container, &txn, "current", Some(version))?;
            legacy::commit(legacy.as_ref(), id)?;
            Ok(artifact)
        })();
        let artifact = match prepared {
            Ok(artifact) => artifact,
            Err(err) => {
                if previous.as_deref() == Some(version) {
                    fs::remove_dir_all(&txn)?;
                } else {
                    recover(&container, &catalog, id)?;
                }
                return Err(err);
            }
        };
        finish(
            &container,
            &txn,
            &catalog,
            id,
            previous.as_deref().filter(|v| *v != version),
            next_owner,
        )?;
        Ok(installed_message(
            action,
            name,
            version,
            mode,
            git.as_ref(),
            &executables,
            artifact,
        ))
    }
}

/// Pin the host programs. A program outside the jail needs an explicit install.
fn review_programs(declaration: &Declaration, explicit: bool) -> io::Result<Vec<Program>> {
    let rows = approval::review_executables(declaration)?;
    if !explicit && rows.iter().any(|row| !row.jail) {
        return Err(bad(
            "Review host programs that run outside the jail with an explicit extension install.",
        ));
    }
    Ok(rows)
}

fn installed_message(
    action: &str,
    name: &str,
    version: &str,
    mode: SourceKind,
    git: Option<&GitOrigin<'_>>,
    executables: &[Program],
    artifact: Option<PreparedArtifact>,
) -> String {
    use std::fmt::Write as _;
    let mut out = String::new();
    if let Some(artifact) = artifact {
        let _ = writeln!(
            out,
            "Approved prepared artifact: {} bytes, {} entries, largest file {} bytes.",
            artifact.bytes, artifact.entries, artifact.largest_file_bytes
        );
    }
    let name = git.map_or(name, |g| g.repository.slug());
    let mode = mode.name();
    let _ = writeln!(
        out,
        "{action} {name}@{version} ({mode}). Start Vis or reload to load the extension."
    );
    for executable in executables {
        let _ = write!(out, "Approved {executable}");
    }
    out
}

/// Install and approve `project` in `home` for the runtime at `runtime`.
#[cfg(test)]
pub(in crate::host) fn install_for_proof(
    home: &Path,
    user: &Path,
    resources: &Path,
    runtime: &Path,
    project: &Path,
) {
    let package = Package::read_at(runtime, vis_guest::native::Target::host().unwrap()).unwrap();
    let id = package.descriptor().id.clone();
    InstallHost {
        home,
        user,
        resources,
        catalog: &home.join("extension-approvals"),
        runtime: interpreter::bind(package, &json!({})).unwrap(),
        artifact_limit: approval::ARTIFACT_LIMIT,
    }
    .install_with(
        &home.join("extensions/.runtimes").join(id),
        project,
        InstallOptions::default(),
    )
    .unwrap();
}

#[cfg(test)]
mod command_tests {
    use super::*;

    #[test]
    fn command_words_keep_their_text() {
        for (word, command) in [
            ("list", PackageCommand::List),
            ("install", PackageCommand::Install),
            ("remove", PackageCommand::Remove),
            ("versions", PackageCommand::Versions),
            ("update", PackageCommand::Update),
            ("sync", PackageCommand::Sync),
        ] {
            assert_eq!(PackageCommand::parse(word), Some(command));
        }
        assert_eq!(PackageCommand::parse("bash"), None);
    }
}

#[cfg(test)]
mod replace_tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn remove_refuses_two_package_kinds_in_one_scope() {
        let (_, directory) = crate::host::runtime::scratch::create("vis-remove-package-").unwrap();
        let directory = Scratch(directory);
        let base = native::base(&directory.0, vis_guest::native::Target::host().unwrap());
        let native = base.join("sample");
        let runtime = directory.0.join(".runtimes/example/sample");
        fs::create_dir_all(&native).unwrap();
        fs::create_dir_all(runtime.join("2.0.0")).unwrap();
        write(
            &runtime.join("2.0.0/receipt.json"),
            &json!({"name":"sample","version":"2.0.0"}),
        )
        .unwrap();
        symlink("1.0.0", native.join("current")).unwrap();
        symlink("2.0.0", runtime.join("current")).unwrap();
        let listed = package_list(
            [(session::PackageLayer::Global, directory.0.clone())].into_iter(),
            "example",
        )
        .unwrap();
        assert!(listed.contains("sample  1.0.0  native"));
        assert!(listed.contains("sample  2.0.0  example"));
        let catalog = directory.0.join("approvals");
        let error = remove_package(&directory.0, &catalog, "example", "sample").unwrap_err();
        assert!(
            error
                .to_string()
                .contains("sample@1.0.0 (native) and sample@2.0.0 (example)")
        );
        assert_eq!(
            pointer(&native, "current").unwrap().as_deref(),
            Some("1.0.0")
        );
        assert_eq!(
            pointer(&runtime, "current").unwrap().as_deref(),
            Some("2.0.0")
        );
    }

    #[test]
    fn a_new_pin_replaces_a_package_that_a_person_installed() {
        // User report: sync kept a hand-installed package after its pin
        // in vis.yml changed, and the old package did not load.
        let row = |version: &str, revision: &str| Receipt {
            version: version.into(),
            revision: Some(revision.into()),
            repository_url: Some("https://github.com/owner/tool".into()),
            ..Receipt::default()
        };
        let old = row("1.0.0", "a");
        assert!(replaceable(&old, &row("2.0.0", "b"), false).is_ok());
        assert!(replaceable(&old, &row("1.0.0", "b"), true).is_err());
        let mut other = row("2.0.0", "b");
        other.repository_url = Some("https://github.com/other/tool".into());
        assert!(replaceable(&old, &other, false).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn an_install_keeps_one_version_of_the_package() {
        // User report (paraphrased): every update left the old versions and
        // their `.old-*` copies in the store. Keep one version.
        use vis_gateway_core::ports::Random;
        let base = env::temp_dir().canonical().unwrap().join(format!(
            "vis-keep-one-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        let container = base.join("store/tool");
        let catalog = base.join("approvals");
        fs::create_dir_all(&catalog).unwrap();
        for dir in [
            "0.4.0",
            "0.4.1",
            "0.4.2",
            ".0.4.0.old-runtime",
            ".0.4.2.old-source-2",
        ] {
            fs::create_dir_all(container.join(dir)).unwrap();
        }
        symlink("0.4.2", container.join("current")).unwrap();
        symlink("0.4.1", container.join(".sync-current")).unwrap();
        let row = |version: &str, file: &str| {
            let path = container.join(version);
            let row = json!({"path": path.to_str().unwrap(), "runtime_id": "test-runtime"});
            fs::write(catalog.join(file), row.to_string()).unwrap();
        };
        row("0.4.0", "old.json");
        row("0.4.0", "old.json.prepared");
        row("0.4.2", "new.json");
        keep_one(&container, &catalog, "test-runtime").unwrap();
        let mut left: Vec<String> = fs::read_dir(&container)
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        left.sort();
        let mut rows: Vec<String> = fs::read_dir(&catalog)
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        rows.sort();
        fs::remove_dir_all(&base).unwrap();
        assert_eq!(left, [".sync-current", "0.4.1", "0.4.2", "current"]);
        assert_eq!(rows, ["new.json"]);
    }
}
