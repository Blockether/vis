//! Discover a declaration with a disposable worker and bind the same bytes.

pub(super) mod managed;
pub(in crate::host::extensions::package) mod rules;
mod scan;
#[cfg(test)]
mod tests;

use super::*;
use crate::host::extensions::loose_review::{self, worker};
use crate::server::Canonical;
use std::{cell::RefCell, collections::VecDeque};
use vis_codec::etag::sha256_hex;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::{
    HostResult,
    runtime::Capabilities,
    runtime::{DISCOVER, Discover, PROTOCOL_VERSION},
};

#[derive(Clone, PartialEq, Eq)]
struct Identity {
    runtime: String,
    release: String,
    python_abi: Option<String>,
    bb_version: Option<String>,
    file: PathBuf,
    source: String,
}

#[derive(Default)]
struct Cache {
    epoch: u64,
    declarations: VecDeque<(Identity, Value, usize)>,
    bytes: usize,
}

thread_local! {
    static CACHE: RefCell<Cache> = RefCell::default();
}

pub(in crate::host) fn clear() {
    CACHE.with_borrow_mut(|cache| {
        cache.epoch = cache.epoch.wrapping_add(1);
        cache.declarations.clear();
        cache.bytes = 0;
    });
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
    let (id, path) = crate::host::runtime::scratch::create("vis-ext-")?;
    let scratch = Scratch(path);
    let root = scratch.0.join("snapshot");
    fs::create_dir(&root)?;
    fs::create_dir(scratch.0.join("run"))?;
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
        declaration: Value::Null,
        implementation: source.entry,
        native_entry: None,
        native_args: Vec::new(),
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
    runtime: &Arc<Package>,
    resources: &Path,
    user: &Path,
    snapshot: &Snapshot,
    limits: Object,
) -> io::Result<Value> {
    let run = snapshot.scratch.0.join("run");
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
        proxy: None,
        path: Some(PathBuf::new()),
        homes: Default::default(),
    };
    let descriptor = runtime.descriptor().clone();
    let worker = PackageRuntime::new(
        Arc::clone(runtime),
        run.clone(),
        run,
        Arc::new(launcher),
        Arc::new(NoCalls),
        Namespace(snapshot.id.clone()),
    )
    .start(descriptor, Role::Extension)
    .await
    .map_err(|error| io::Error::other(error.message))?;
    let answer = async {
        let cap = worker
            .hello(Hello {
                protocol_version: PROTOCOL_VERSION,
                role: Role::Extension,
                limits,
            })
            .await
            .map_err(|error| io::Error::other(error.message))?;
        if !cap.supports(DISCOVER) {
            return Err(bad("The runtime did not negotiate loose discovery."));
        }
        let mut response = worker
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
        let declaration = response
            .as_object_mut()
            .filter(|row| row.len() == 1)
            .and_then(|row| row.remove("declaration"))
            .ok_or_else(|| bad("Use one discovery declaration."))?;
        validate(
            &runtime.descriptor().id,
            &snapshot.implementation,
            &declaration,
        )?;
        Ok(declaration)
    }
    .await;
    let _ = worker.request(Frame::Stop {}).await;
    answer
}

fn validate(runtime: &str, entry: &str, declaration: &Value) -> io::Result<()> {
    if !rules::accepts(declaration) {
        let part = rules::broken_part(declaration);
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("{part} does not follow the extension contract."),
        ));
    }
    if declaration
        .get("runtime")
        .is_some_and(|value| value != runtime)
        || declaration["implementations"]
            .as_object()
            .is_none_or(|rows| rows.len() != 1 || rows.get(runtime).is_none_or(|e| e != entry))
    {
        return Err(bad(
            "A discovered declaration must select its own source file.",
        ));
    }
    Ok(())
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
    let config = Config::read(
        Rc::new(NativeConfigFiles::default()),
        ConfigPaths {
            home: text(home)?.into(),
            root: session_root.map(text).transpose()?.map(str::to_owned),
        },
        realm,
    )
    .await
    .map_err(io::Error::other)?;
    let mut limits = Object::new();
    crate::host::runtime::worker_settings(&config.raw(), &runtime.descriptor().id, &mut limits);
    let config = [
        vis_config::Tier::GlobalYaml,
        vis_config::Tier::State,
        vis_config::Tier::ProjectYaml,
        vis_config::Tier::Overlay,
    ]
    .map(|tier| config.layer(tier).clone());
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
    let epoch = CACHE.with_borrow(|cache| cache.epoch);
    let python_abi = interpreter::abi(runtime);
    let bb_version = interpreter::bb_version(runtime);
    let mut rows = Vec::new();
    for source in sources {
        let key = Identity {
            runtime: runtime.descriptor().id.clone(),
            release: release.clone(),
            python_abi: python_abi.clone(),
            bb_version: bb_version.clone(),
            source: sha256_hex(&source.bytes),
            file: source.path.clone(),
        };
        let snapshot = match staged(source, session_root.as_deref()) {
            Ok(snapshot) => snapshot,
            Err(error) => {
                failed.push(LoadFailure::new(None, Some(key.file), &error));
                continue;
            }
        };
        let cached = CACHE.with_borrow(|cache| {
            cache
                .declarations
                .iter()
                .find(|row| row.0 == key)
                .map(|row| row.1.clone())
        });
        rows.push((key, snapshot, cached));
    }
    // Each unknown file needs its own process. Read them at the same time.
    let permits = tokio::sync::Semaphore::new(8);
    let mut reads: Vec<vis_gateway_core::ports::LocalBoxFuture<'_, _>> = Vec::new();
    for (_, snapshot, cached) in &rows {
        let (permits, limits) = (&permits, &limits);
        reads.push(Box::pin(async move {
            if cached.is_some() {
                return None;
            }
            let _permit = permits.acquire().await;
            Some(declaration(runtime, resources, user, snapshot, limits.clone()).await)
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
            let size = serde_json::to_vec(&value)?.len();
            CACHE.with_borrow_mut(|cache| {
                if cache.epoch != epoch {
                    return;
                }
                while cache.declarations.len() >= 256 || cache.bytes + size > 32 * 1024 * 1024 {
                    let Some((_, _, removed)) = cache.declarations.pop_front() else {
                        break;
                    };
                    cache.bytes -= removed;
                }
                cache.bytes += size;
                cache
                    .declarations
                    .push_back((key.clone(), value.clone(), size));
            });
            value
        };
        let Some(name) = snapshot.declaration["name"].as_str() else {
            failed.push(LoadFailure::new(
                None,
                Some(key.file),
                &"The extension declaration has no name.",
            ));
            continue;
        };
        snapshot.loose_review = Some((
            home.to_owned(),
            loose_review::Identity {
                path: key.file,
                source_digest: key.source,
                runtime_digest: key.release,
                extension: name.to_owned(),
            },
        ));
        selected.insert(name.to_owned(), snapshot);
    }
    Ok((selected.into_values().collect(), failed))
}

/// Collect names without binding workers or registering client code.
pub(in crate::host) async fn names(
    state: &Path,
    session_root: Option<&Path>,
    runtime: &Arc<Package>,
    resources: &Path,
    realm: ConfigSources,
    names: &mut vis_gateway_core::extensions::Names,
) -> io::Result<()> {
    if runtime.descriptor().discovery.is_none()
        || runtime.operation_unavailable(Operation::Extension)
    {
        return Ok(());
    }
    let (home, user) = crate::host::runtime::host_roots(state)?;
    let runtime = interpreter::bind_scope(runtime.clone(), &home).await?;
    let (rows, _) = pick(&home, &user, session_root, realm, &runtime, resources).await?;
    for row in rows {
        if let Some(name) = row.declaration["name"].as_str() {
            names.extensions.push(name.into());
        }
        names.symbols.extend(
            declared_tools(&row.declaration).filter_map(|(group, tool)| {
                let id = tool["id"].as_str()?;
                Some(
                    group
                        .map_or_else(|| id.into(), |group| format!("{group}.{id}"))
                        .replace('-', "_"),
                )
            }),
        );
    }
    Ok(())
}
