//! Discover a declaration with a disposable worker and bind the same bytes.

pub(super) mod managed;
mod scan;
#[cfg(test)]
mod tests;

use super::*;
use crate::host::extensions::loose_review::{self, worker};
use crate::server::Canonical;
use std::collections::VecDeque;
use vis_codec::{etag::sha256_hex, lock::Lock};
use vis_config::{ConfigFiles, MemoryConfigFiles};
use vis_contract::worker::{Capabilities, DISCOVER, Discover};
use vis_tools::worker::HostResult;
use vis_tools::worker::host::{CallbackCancel, HostCalls, HostFailure, HostRequest};

#[derive(Clone, PartialEq, Eq)]
struct Identity {
    runtime: String,
    release: String,
    interpreter_identity: InterpreterIdentity,
    file: PathBuf,
    source: String,
}

#[derive(Clone, PartialEq, Eq)]
enum InterpreterIdentity {
    Packaged,
    Bound(Arc<interpreter::WorkerIdentity>),
    Unknown,
}

impl InterpreterIdentity {
    fn of(runtime: &Package) -> Self {
        if runtime.descriptor().interpreter.is_none() {
            return Self::Packaged;
        }
        interpreter::worker_identity(runtime)
            .filter(interpreter::WorkerIdentity::reusable)
            .map_or(Self::Unknown, |identity| Self::Bound(Arc::new(identity)))
    }

    fn known(&self) -> bool {
        !matches!(self, Self::Unknown)
    }
}

impl Identity {
    fn new(
        runtime: &Package,
        release: &str,
        interpreter_identity: &InterpreterIdentity,
        source: &scan::Source,
    ) -> Self {
        Self {
            runtime: runtime.descriptor().id.clone(),
            release: release.to_owned(),
            interpreter_identity: interpreter_identity.clone(),
            file: source.path.clone(),
            source: sha256_hex(&source.bytes),
        }
    }
}

struct Cache {
    epoch: u64,
    declarations: VecDeque<(Identity, Declaration, usize)>,
    bytes: usize,
}

static CACHE: Lock<Cache> = Lock::new(Cache {
    epoch: 0,
    declarations: VecDeque::new(),
    bytes: 0,
});

pub(in crate::host) fn clear() {
    let mut cache = CACHE.lock();
    cache.epoch = cache.epoch.wrapping_add(1);
    cache.declarations.clear();
    cache.bytes = 0;
}

/// Keep a declaration, unless a reload cleared the cache after `epoch`.
fn remember(epoch: u64, key: Identity, value: Declaration, size: usize) {
    let mut cache = CACHE.lock();
    if cache.epoch != epoch {
        return;
    }
    while cache.declarations.len() >= 256 || cache.bytes.saturating_add(size) > 32 * 1024 * 1024 {
        let Some((_, _, removed)) = cache.declarations.pop_front() else {
            break;
        };
        cache.bytes = cache.bytes.saturating_sub(removed);
    }
    cache.bytes = cache.bytes.saturating_add(size);
    cache.declarations.push_back((key, value, size));
}

pub(super) struct NoCalls;
impl HostCalls for NoCalls {
    fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Err(HostFailure)
    }
}

#[cfg(windows)]
pub(super) fn launcher(
    jail: Jail,
    _: PathBuf,
    _: &Path,
    boot: Vec<PathBuf>,
    profile: vis_policy::Profile,
) -> Launcher {
    vis_tools::native::profile_launcher(&jail, profile, boot)
}

#[cfg(unix)]
pub(super) fn launcher(
    jail: Jail,
    user: PathBuf,
    run: &Path,
    boot: Vec<PathBuf>,
    profile: vis_policy::Profile,
) -> Launcher {
    Launcher::new(
        jail,
        move |purpose: &LaunchPurpose| {
            let Some(run_dir) = purpose.run_dir() else {
                return Err(bad("Expected a worker launch."));
            };
            let paths = WorkerPaths {
                run_directory: run_dir.to_owned(),
                boot_read_paths: boot.clone(),
            };
            profile
                .clone()
                .for_worker(&paths, &paths, None)
                .map_err(io::Error::other)
        },
        user,
        run.to_owned(),
    )
}

pub(super) fn load_jail(resources: &Path, run: &Path) -> io::Result<Jail> {
    Jail::load(
        resources,
        run.parent()
            .ok_or_else(|| bad("Use a private worker directory."))?,
    )
}

pub(super) fn restricted_profile(
    policy: &Policy,
    boot: &[PathBuf],
    run: &Path,
    egress: Egress,
    programs: &[PathBuf],
) -> io::Result<vis_policy::Profile> {
    let mut profile = policy
        .profile(&[], None, egress)
        .ok_or_else(|| bad("The OS jail is required."))?;
    profile.exec_root = boot.first().cloned();
    profile.exec_files = programs.to_vec();
    profile.read_only.extend(boot.iter().cloned());
    profile.read_write.push(run.to_owned());
    for path in boot {
        profile
            .deny_write
            .push(Rule::literal(path.clone()).map_err(io::Error::other)?);
    }
    Ok(profile)
}

fn staged(source: scan::Source, session_root: Option<&Path>) -> io::Result<Snapshot> {
    let (id, path) = crate::host::runtime::scratch::create_jailed("vis-ext-")?;
    let scratch = Scratch(path);
    let root = scratch.0.join("snapshot");
    fs::create_dir(&root)?;
    fs::create_dir(scratch.0.join(crate::host::runtime::scratch::RUN))?;
    fs::write(root.join(&source.entry), &source.bytes)?;
    let policy = Policy {
        enabled: true,
        read_only: vec![source.directory.clone()],
        deny_write: vec![Rule::literal(source.directory.clone()).map_err(io::Error::other)?],
        ..Policy::default()
    };
    Ok(Snapshot {
        id,
        scratch,
        root,
        installed: source.directory.join(&source.entry),
        declaration: Declaration::unread(),
        implementation: source.entry,
        native_entry: None,
        built_in: None,
        prepared: Object::new(),
        policy,
        session_root: session_root.map(Path::to_owned),
        project: source.project,
        source_dir: Some(source.directory),
        loose_review: None,
        state_directory: None,
        vis_home: None,
        programs: BTreeMap::new(),
        host_programs: BTreeMap::new(),
    })
}

async fn declaration(
    home: &Path,
    runtime: &Arc<Package>,
    resources: &Path,
    user: &Path,
    snapshot: &Snapshot,
    limits: HelloLimits,
) -> io::Result<Declaration> {
    #[derive(Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Answer {
        declaration: Value,
    }
    let run = snapshot.scratch.0.join(crate::host::runtime::scratch::RUN);
    let mut boot = runtime.boot_paths();
    boot.push(snapshot.root.clone());
    let programs = interpreter::programs(runtime);
    let profile = restricted_profile(&snapshot.policy, &boot, &run, Egress::Off, &programs)?;
    let jail = launcher(
        load_jail(resources, &run)?,
        user.into(),
        &run,
        boot,
        profile,
    );
    let launcher = worker::Launch {
        jail,
        access: None,
        programs: BTreeMap::new(),
        variables: BTreeMap::new(),
        proxy: None,
        path: Some(PathBuf::new()),
        homes: Default::default(),
    };
    let descriptor = runtime.descriptor().clone();
    let mut peer = PackageRuntime::new(
        Arc::clone(runtime),
        run.clone(),
        run,
        Arc::new(launcher),
        Arc::new(NoCalls),
        Namespace(snapshot.id.clone()),
    );
    // Without its standard error a refused start of the jail has no cause in any log.
    if let Some(logs) = crate::host::runtime::worker_log_dir(home) {
        peer = peer.with_logs(logs);
    }
    let worker = peer
        .start(descriptor, Role::Extension)
        .await
        .map_err(|error| io::Error::other(error.message))?;
    let answer = async {
        let cap = worker
            .hello(limits.hello())
            .await
            .map_err(|error| io::Error::other(error.message))?;
        if !cap.supports(DISCOVER) {
            return Err(bad("The runtime did not negotiate loose discovery."));
        }
        let answer = worker
            .request(Frame::Discover(Discover {
                package_dir: text(&snapshot.root)?.into(),
                entry: snapshot.implementation.clone(),
                source_dir: snapshot
                    .source_dir
                    .as_deref()
                    .map(text)
                    .transpose()?
                    .map(str::to_owned),
            }))
            .await
            .map_err(|error| io::Error::other(error.message))?;
        let Answer { declaration } =
            Answer::deserialize(answer).map_err(|_| bad("Use one discovery declaration."))?;
        validate(
            &runtime.descriptor().id,
            &snapshot.implementation,
            declaration,
        )
    }
    .await;
    let _ = worker.request(Frame::Stop {}).await;
    answer
}

fn validate(runtime: &str, entry: &str, declaration: Value) -> io::Result<Declaration> {
    if let Some(part) = services::contracts::broken_part(&declaration) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("{part} does not follow the extension contract."),
        ));
    }
    let declaration = Declaration::read(declaration)?;
    let selected = &declaration.implementations;
    if declaration
        .runtime
        .as_ref()
        .is_some_and(|value| value != runtime)
        || selected.native.is_some()
        || selected.others.len() != 1
        || selected.others.get(runtime).is_none_or(|own| own != entry)
    {
        return Err(bad(
            "A discovered declaration must select its own source file.",
        ));
    }
    Ok(declaration)
}

async fn discovery_config(
    home: &Path,
    root: Option<&Path>,
    realm: ConfigSources,
) -> io::Result<Config> {
    Config::read(
        Arc::new(NativeConfigFiles::default()),
        ConfigPaths {
            home: text(home)?.into(),
            root: root.map(text).transpose()?.map(str::to_owned),
        },
        realm,
    )
    .await
    .map_err(io::Error::other)
}

/// The ordinary loader can skip unreadable config files. Cold admission must
/// prove that an omitted glob did not merely fail to read.
async fn cold_discovery_config(
    home: &Path,
    root: Option<&Path>,
    realm: ConfigSources,
) -> io::Result<Config> {
    let paths = ConfigPaths {
        home: text(home)?.into(),
        root: crate::config::open_root(root.map(text).transpose()?.map(str::to_owned)),
    };
    let host = NativeConfigFiles::default();
    let files = host.read(paths.clone()).await.map_err(io::Error::other)?;
    let snapshot = crate::host::spawn_blocking(move || {
        let mut complete = Ok(());
        let overlay = paths.overlay_dir();
        paths.each(|path| {
            let parent = path.parent();
            let global = parent == Some(Path::new(&paths.home));
            if complete.is_err()
                || (if global {
                    !realm.global
                } else {
                    !realm.project
                })
                || (!global && files.overlay_alias && parent == overlay.as_deref())
                || path.extension().is_some_and(|ext| ext == "json")
            {
                return;
            }
            complete = match fs::metadata(path) {
                Ok(meta) if meta.is_file() => files
                    .text
                    .get(path.to_string_lossy().as_ref())
                    .and_then(|text| host.parse(text))
                    .map(|_| ())
                    .ok_or_else(|| bad("An extension configuration file could not be read.")),
                Ok(_) => Ok(()),
                Err(error)
                    if matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) =>
                {
                    Ok(())
                }
                Err(error) => Err(error),
            };
        });
        complete?;
        let snapshot = MemoryConfigFiles::default();
        *snapshot.values.lock() = Arc::unwrap_or_clone(files);
        Ok::<_, io::Error>((paths, snapshot))
    })
    .await
    .map_err(io::Error::other)??;
    let (paths, files) = snapshot;
    Config::read(Arc::new(files), paths, realm)
        .await
        .map_err(io::Error::other)
}

fn discovery_layers(config: &Config) -> [Value; 4] {
    [
        vis_config::Tier::GlobalYaml,
        vis_config::Tier::State,
        vis_config::Tier::ProjectYaml,
        vis_config::Tier::Overlay,
    ]
    .map(|tier| config.layer(tier).clone())
}

pub(super) async fn cached_declares_provider(
    home: PathBuf,
    user: PathBuf,
    root: Option<PathBuf>,
    realm: ConfigSources,
    runtime: Arc<Package>,
    provider: String,
) -> io::Result<bool> {
    let Some(discovery) = runtime.descriptor().discovery.clone() else {
        return Ok(false);
    };
    let config = discovery_layers(&cold_discovery_config(&home, root.as_deref(), realm).await?);
    let scan_home = home.clone();
    let (sources, failed) = crate::host::spawn_blocking(move || {
        scan::scan(
            &scan_home,
            &user,
            root.as_deref(),
            realm,
            &config,
            &discovery,
        )
    })
    .await
    .map_err(io::Error::other)??;
    if !failed.is_empty() {
        return Err(bad("The loose extension declaration scan is incomplete."));
    }
    if sources.is_empty() {
        return Ok(false);
    }
    let runtime = interpreter::cached_scope(runtime, &home).await;
    crate::host::spawn_blocking(move || {
        let release = runtime.digest()?;
        let interpreter_identity = InterpreterIdentity::of(&runtime);
        if !interpreter_identity.known() {
            return Err(bad(
                "The interpreter identity for loose declarations is unknown.",
            ));
        }
        let keys: Vec<_> = sources
            .iter()
            .map(|source| Identity::new(&runtime, &release, &interpreter_identity, source))
            .collect();
        CACHE.lock().declares_provider(&keys, &provider)
    })
    .await
    .map_err(io::Error::other)?
}

impl Cache {
    fn declares_provider(&self, keys: &[Identity], provider: &str) -> io::Result<bool> {
        for key in keys {
            let Some((_, declaration, _)) = self.declarations.iter().find(|row| row.0 == *key)
            else {
                return Err(bad("A loose extension declaration is not cached."));
            };
            if provider_declarations::declares(declaration, provider) {
                return Ok(true);
            }
        }
        Ok(false)
    }
}

pub(super) async fn pick(
    home: &Path,
    user: &Path,
    session_root: Option<&Path>,
    realm: ConfigSources,
    runtime: &Arc<Package>,
    resources: &Path,
) -> io::Result<(Vec<Snapshot>, Vec<LoadFailure>)> {
    let Some(discovery) = runtime.descriptor().discovery.clone() else {
        return Ok((vec![], vec![]));
    };
    let config = discovery_config(home, session_root, realm).await?;
    let limits = hello_limits(&config.raw(), &runtime.descriptor().id);
    let config = discovery_layers(&config);
    let (release, sources, mut failed, session_root) = {
        let (home, user, session_root, runtime) = (
            home.to_owned(),
            user.to_owned(),
            session_root.map(Path::to_owned),
            Arc::clone(runtime),
        );
        tokio::task::spawn_blocking(move || {
            let session_root = session_root.as_deref().map(Path::canonical).transpose()?;
            let (sources, failed) = scan::scan(
                &home,
                &user,
                session_root.as_deref(),
                realm,
                &config,
                &discovery,
            )?;
            let release = if sources.is_empty() {
                String::new()
            } else {
                runtime.review(&home.join("runtimes"))?
            };
            Ok::<_, io::Error>((release, sources, failed, session_root))
        })
        .await
        .map_err(io::Error::other)??
    };
    let mut selected = BTreeMap::new();
    let epoch = CACHE.lock().epoch;
    let interpreter_identity = InterpreterIdentity::of(runtime);
    let mut rows = Vec::new();
    for source in sources {
        let key = Identity::new(runtime, &release, &interpreter_identity, &source);
        let snapshot = match staged(source, session_root.as_deref()) {
            Ok(snapshot) => snapshot,
            Err(error) => {
                failed.push(LoadFailure::new(None, Some(key.file), &error));
                continue;
            }
        };
        let cached = if interpreter_identity.known() {
            CACHE
                .lock()
                .declarations
                .iter()
                .find(|row| row.0 == key)
                .map(|row| row.1.clone())
        } else {
            None
        };
        rows.push((key, snapshot, cached));
    }
    // Each unknown file needs its own process. Read them at the same time.
    let permits = tokio::sync::Semaphore::new(8);
    let mut reads: Vec<vis_gateway_core::ports::BoxFuture<'_, _>> = Vec::new();
    for (_, snapshot, cached) in &rows {
        let (permits, limits) = (&permits, &limits);
        reads.push(Box::pin(async move {
            if cached.is_some() {
                return None;
            }
            let _permit = permits.acquire().await;
            Some(declaration(home, runtime, resources, user, snapshot, limits.clone()).await)
        }));
    }
    let reads = join_all(reads).await;
    for ((key, mut snapshot, cached), read) in rows.into_iter().zip(reads) {
        snapshot.declaration = if let Some(value) = cached {
            value
        } else {
            let read = read.unwrap_or_else(|| Err(bad("The declaration was not read.")));
            let value = match read {
                Ok(value) => value,
                Err(error) => {
                    failed.push(LoadFailure::new(None, Some(key.file), &error));
                    continue;
                }
            };
            if interpreter_identity.known() {
                let size = vis_codec::json::to_vec(&value.json)?.len();
                remember(epoch, key.clone(), value.clone(), size);
            }
            value
        };
        let name = snapshot.name().to_owned();
        if name.is_empty() {
            failed.push(LoadFailure::new(
                None,
                Some(key.file),
                &"The extension declaration has no name.",
            ));
            continue;
        }
        snapshot.loose_review = Some((
            home.to_owned(),
            loose_review::Identity {
                path: key.file,
                source_digest: key.source,
                runtime_digest: key.release,
                extension: name.clone(),
            },
        ));
        selected.insert(name, snapshot);
    }
    Ok((selected.into_values().collect(), failed))
}
