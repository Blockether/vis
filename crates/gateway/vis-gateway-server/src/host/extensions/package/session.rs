//! Bind approved packages for the selected session runtime.

mod automation;
pub(crate) mod built_in;
mod commands;
#[cfg(unix)]
#[cfg_attr(
    not(all(
        test,
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    )),
    expect(
        dead_code,
        reason = "the local dispatcher stays private until all admission controls are wired"
    )
)]
mod direct;
pub(in crate::host::extensions) mod grants;
mod installed;
pub(in crate::host) mod loose;
mod native_packages;
mod nested;
mod pool;
mod providers;
pub(in crate::host) mod services;
pub(in crate::host) mod setting_owner;
mod state_directory;
mod views;
pub(in crate::host) use automation::{AutomationCall, run_automation};

use super::manifest::{Audience, Kind, Manifest, Parameter, Phase, Tool, Whole};
use super::*;
use crate::host::extensions::loose_review;
use crate::server::Canonical;
use crate::store::{NativeStore, guest_files::Active};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, atomic::Ordering},
};
use vis_contract::{activity::Projection, open::or_default};
#[cfg(unix)]
use vis_guest::native::LaunchPurpose;
use vis_guest::native::PackageRuntime;
use vis_guest::{
    CallId, HostArguments, Namespace,
    runtime::{
        Bind, BindOrigin, Bound, CALL_OWNED_BUS, Call, CallKind, GATEWAY_STREAM, Hello, Object,
        Operation as Frame, PROTOCOL_VERSION, Runtime, RuntimeWorker, ToolBinding,
    },
};
#[cfg(unix)]
use vis_policy::WorkerPaths;

struct Snapshot {
    id: String,
    scratch: Scratch,
    root: PathBuf,
    installed: PathBuf,
    declaration: Declaration,
    implementation: String,
    native_entry: Option<PathBuf>,
    /// A package built into the gateway: it runs on a gateway thread, not a process.
    built_in: Option<built_in::Make>,
    prepared: Object,
    policy: Policy,
    session_root: Option<PathBuf>,
    project: bool,
    source_dir: Option<PathBuf>,
    loose_review: Option<(PathBuf, loose_review::Identity)>,
    state_directory: Option<state_directory::Directory>,
    /// The Vis home of an installed and approved package. Only such a package
    /// can add host grants when it binds.
    vis_home: Option<PathBuf>,
    /// The programs that the review of an installed package approved.
    programs: BTreeMap<String, PathBuf>,
    /// Every approved host program, for host calls. Jailed ones run under their own profile.
    host_programs: BTreeMap<String, approval::Program>,
}

impl Snapshot {
    fn name(&self) -> &str {
        &self.declaration.name
    }

    fn nested_project(&self) -> Option<PathBuf> {
        let root = self.session_root.as_deref().filter(|_| self.project)?;
        let dir = self
            .source_dir
            .as_deref()
            .filter(|dir| dir.starts_with(root))?;
        dir.ancestors()
            .take_while(|dir| *dir != root)
            .find(|dir| {
                dir.join(".vis")
                    .symlink_metadata()
                    .is_ok_and(|meta| meta.is_dir())
            })
            .map(Path::to_owned)
    }
}

/// A started package worker.
struct Worker {
    peer: Arc<services::WorkerPeer>,
    discovered: bool,
    owner: String,
    views: Option<Arc<views::Binding>>,
    provider: services::CallProvider,
    activity: Arc<services::activity::Activity>,
    shells: Option<Arc<services::Shells>>,
}

#[derive(Clone)]
pub(in crate::host) struct HostContext {
    pub store: NativeStore,
    pub session: String,
    pub attachments: Active,
    pub gateway: std::sync::Weak<vis_gateway_core::Gateway>,
}

#[derive(Default)]
pub(in crate::host) struct Extensions {
    session: Option<String>,
    active: Active,
    workers: Vec<Arc<Worker>>,
    tools: Arc<BTreeMap<String, Export>>,
    chains: nested::Chains,
    activity: Option<Arc<services::activity::Activity>>,
    providers: BTreeMap<String, providers::Provider>,
    prompts: Vec<Prompt>,
    hooks: Vec<OpHook>,
    commands: BTreeMap<String, commands::Command>,
    pub(in crate::host) guidance_roots: Vec<PathBuf>,
    pub(in crate::host) project_names: BTreeSet<String>,
    usage: vis_codec::lock::Lock<Usage>,
}

/// Who still uses the workers of a scope, and whether the scope ended.
#[derive(Clone, Copy, Default)]
struct Usage {
    /// Blocks and commands that still use the workers.
    holds: usize,
    is_retired: bool,
    /// The scope retired and no hold was left. A later hold does not save the workers.
    is_over: bool,
}

/// Keeps the workers of one scope alive. A retired scope stops with its last hold.
pub(in crate::host) struct Hold(Arc<Extensions>);

impl Drop for Hold {
    fn drop(&mut self) {
        self.0
            .change_usage(|usage| usage.holds = usage.holds.saturating_sub(1));
    }
}

/// One declared `before` or `after` hook of an operation, such as `py3`.
struct OpHook {
    worker: usize,
    target: String,
    is_before: bool,
    ops: Vec<String>,
    is_async: bool,
}

impl OpHook {
    /// An operation name, `*`, or a name that ends with `*` as a prefix.
    fn covers(&self, op: &str) -> bool {
        self.ops.iter().any(|name| {
            name == op
                || name
                    .strip_suffix('*')
                    .is_some_and(|prefix| op.starts_with(prefix))
        })
    }
}

/// The reviewed installed and loose snapshots of a scope. An installed
/// package hides a loose one with the same name.
async fn review(
    home: PathBuf,
    root: Option<PathBuf>,
    resources: &Path,
    realm: ConfigSources,
    runtime: &Arc<Package>,
    runtime_enabled: bool,
) -> io::Result<(Vec<Snapshot>, Vec<LoadFailure>, PathBuf, PathBuf)> {
    let session_root = root.clone();
    let reviewed = runtime.clone();
    let (
        Review {
            mut snapshots,
            mut failed,
            ..
        },
        home,
        user,
    ) = crate::host::spawn_blocking(move || {
        let (home, user) = crate::host::runtime::host_roots(&home)?;
        Ok::<_, io::Error>((
            pick(
                &home,
                &user,
                session_root.as_deref(),
                realm,
                runtime_enabled.then_some(reviewed.as_ref()),
                (false, true),
            )?,
            home,
            user,
        ))
    })
    .await
    .map_err(io::Error::other)??;
    if runtime_enabled && runtime.descriptor().discovery.is_some() {
        let (mut loose, failures) =
            loose::pick(&home, &user, root.as_deref(), realm, runtime, resources).await?;
        failed.extend(failures);
        loose.retain(|row| !snapshots.iter().any(|other| other.name() == row.name()));
        snapshots.extend(loose);
    }
    Ok((snapshots, failed, home, user))
}

/// A package has no approval for the selected runtime: its files changed after the
/// review, or it was installed for another runtime. Tell the person what to do.
fn approval_gap(error: io::Error, runtime: &str) -> io::Error {
    if error.kind() != ErrorKind::NotFound {
        return error;
    }
    io::Error::new(
        ErrorKind::NotFound,
        format!(
            "The package has no approval for the {runtime} runtime: its files changed \
             after the review, or it was installed for another runtime. Review it and run \
             `vis-agent extension sync --trust`, or install it again."
        ),
    )
}

/// The `before` and `after` operation hooks that `decl` declares and the worker bound.
fn declared_hooks(decl: &Manifest, bound: &Bound, worker: usize) -> Vec<OpHook> {
    let hooks = decl.hooks.iter().filter_map(|row| {
        let hook = OpHook {
            worker,
            target: format!("hooks/{}", row.id),
            is_before: row.phase? == Phase::Before,
            ops: row.ops.clone(),
            is_async: row.is_async,
        };
        bound.bound.contains(&hook.target).then_some(hook)
    });
    hooks.collect()
}

/// The refusal of a `block` decision (`gateway.json#/$defs/hook_block`), else `None`.
fn hook_refusal(reply: &Value) -> Option<String> {
    #[derive(Deserialize)]
    #[serde(rename_all = "snake_case")]
    enum Marker {
        Block,
    }
    // A `block` refuses the call, whatever the other fields hold.
    #[derive(Deserialize)]
    struct Refusal {
        #[serde(rename = "marker")]
        _marker: Marker,
        #[serde(default, deserialize_with = "or_default")]
        reason: Option<String>,
        #[serde(default, deserialize_with = "or_default")]
        hint: Option<String>,
    }
    let Refusal { reason, hint, .. } = Refusal::deserialize(reply).ok()?;
    let reason = reason.unwrap_or_else(|| "An extension hook refused the call.".into());
    Some(match hint {
        Some(hint) => format!("{reason}\n{hint}"),
        None => reason,
    })
}

/// Run an `is_async` hook in the background.
fn detach(call: impl Future<Output = Option<Value>> + Send + 'static) {
    crate::server::spawn(Box::pin(async move {
        call.await;
    }));
}

/// Write a hook failure to the gateway log. The operation goes on.
fn hook_failed(session: &str, owner: &str, target: &str, message: &str) -> Option<Value> {
    glog!(session = session; "{owner}: {target} failed: {message}");
    None
}

/// Seconds that one hook can take before the operation goes on without it.
const HOOK_SECONDS: u64 = 30;

struct Prompt {
    worker: Option<usize>,
    text: vis_engine::prompt::Extension,
}

fn callback_slot(
    text: &mut vis_engine::prompt::Extension,
    child: bool,
) -> Option<&mut Option<String>> {
    let scoped = if child {
        &mut text.subagent
    } else {
        &mut text.leader
    };
    [&mut text.common, scoped]
        .into_iter()
        .find(|field| field.is_some())
}

#[derive(Clone)]
struct Export {
    worker: usize,
    target: String,
    declaration: Whole<Tool>,
    /// The runtime name of a loose tool with a declared signature, such as `search/pages`.
    binding: Option<String>,
}

/// A loose tool with a declared callable contract binds with that signature. The runtime
/// reads `group/id` as a namespace path; other tools keep a flat name.
fn declared_binding(loose: bool, group: Option<&str>, tool: &Tool) -> Option<String> {
    if !loose || tool.contract.is_none() {
        return None;
    }
    let id = &tool.id;
    Some(
        group
            .map_or_else(|| id.clone(), |group| format!("{group}/{id}"))
            .replace('-', "_"),
    )
}

/// The call contract that the runtime binds for one tool. A namespaced tool such as
/// `py.format` gets its `path`, so that a runtime with namespaces binds `py.format`
/// and not a flat name.
fn binding_contract(name: &str, row: &Whole<Tool>, declared: bool) -> Object {
    if !declared {
        let path = name.split_once('.').filter(|(namespace, member)| {
            !namespace.is_empty() && !member.is_empty() && !member.contains(['.', '/'])
        });
        let parameters = row.json.get("parameters").cloned().unwrap_or_default();
        let mut contract = Object::from_iter([("parameters".into(), parameters)]);
        contract
            .extend(path.map(|(namespace, member)| ("path".into(), json!([namespace, member]))));
        return contract;
    }
    let keys = ["name", "required", "kind", "has_default", "default_is_none"];
    let parameters = row.contract.as_ref().and_then(|row| row.get("parameters"));
    let parameters = parameters
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .map(|parameter| {
            Value::Object(
                keys.iter()
                    .filter_map(|key| Some(((*key).into(), parameter.get(*key)?.clone())))
                    .collect(),
            )
        })
        .collect();
    Object::from_iter([
        ("declared_signature".into(), Value::Bool(true)),
        ("parameters".into(), Value::Array(parameters)),
    ])
}

fn check_bind(decl: &Manifest, bound: &Bound) -> io::Result<()> {
    let mut ids = BTreeSet::new();
    for (group, tool) in decl.all_tools() {
        let id = &tool.id;
        let target = group.map_or_else(|| id.clone(), |group| format!("{group}.{id}"));
        if !ids.insert(target) {
            return Err(bad("A tool ID occurs more than once."));
        }
    }
    let actual: BTreeSet<_> = bound.bound.iter().map(String::as_str).collect();
    if ids.len() > 256
        || actual.len() != bound.bound.len()
        || !ids.iter().all(|id| actual.contains(id.as_str()))
    {
        return Err(bad(
            "The worker did not bind each declared tool exactly once.",
        ));
    }
    ids.extend(decl.callbacks());
    for (row, slots) in providers::declared(decl) {
        ids.extend(slots.map(|(slot, _)| providers::target(&row.id, slot)));
    }
    for row in &decl.settings {
        let is_bound = |slot| actual.contains(format!("settings/{}/{slot}", row.id).as_str());
        if is_bound("read") != is_bound("write") {
            return Err(bad("Bind both setting readers and writers."));
        }
    }
    if !actual.into_iter().all(|id| ids.contains(id)) {
        return Err(bad("The worker bound an undeclared ID."));
    }
    grants::check_bound(decl, bound.grants.as_deref().unwrap_or_default(), false)?;
    Ok(())
}

/// Check the bind of an installed and approved package. Return the host
/// grants that it added for its jailed children.
fn check_installed_bind(decl: &Manifest, bound: &Bound) -> io::Result<Vec<grants::Grant>> {
    let requests = bound.grants.as_deref().unwrap_or_default();
    let unchecked = Bound {
        grants: None,
        ..bound.clone()
    };
    check_bind(decl, &unchecked)?;
    grants::check_bound(decl, requests, true)
}

/// The extension folder that a package comes from. Its text goes into the key of a
/// state directory and into a reload report.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub(in crate::host) enum PackageLayer {
    Global,
    Project,
}

impl PackageLayer {
    /// The layer that `--project` selects.
    pub(super) fn of(project: bool) -> Self {
        if project { Self::Project } else { Self::Global }
    }

    pub(in crate::host) fn as_str(self) -> &'static str {
        match self {
            Self::Global => "global",
            Self::Project => "project",
        }
    }

    /// True when the session reads the configuration of this layer.
    pub(in crate::host) fn enabled(self, sources: ConfigSources) -> bool {
        match self {
            Self::Global => sources.global,
            Self::Project => sources.project,
        }
    }
}

pub(in crate::host) fn layers(
    home: &Path,
    user: &Path,
    session_root: Option<&Path>,
) -> impl Iterator<Item = (PackageLayer, PathBuf)> {
    let global = env::var_os("VIS_EXTENSIONS_DIR")
        .filter(|p| !p.is_empty())
        .map_or_else(
            || home.join("extensions"),
            |p| resolved(&expand(p.as_ref(), user)),
        );
    // As in Vis, a session root whose `.vis` is the Vis home has no project scope.
    let real = |p: &Path| fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
    let project = session_root
        .filter(|root| real(&root.join(".vis")) != real(home))
        .map(|root| root.join(".vis/extensions"))
        .filter(|p| real(p) != real(&global));
    [
        (PackageLayer::Global, Some(global)),
        (PackageLayer::Project, project),
    ]
    .into_iter()
    .filter_map(|(layer, path)| Some((layer, path?)))
}

fn pick(
    home: &Path,
    user: &Path,
    session_root: Option<&Path>,
    scope: ConfigSources,
    runtime: Option<&Package>,
    (settings, include_native): (bool, bool),
) -> io::Result<Review> {
    let canonical_root = session_root.map(Path::canonical).transpose()?;
    let session_root = canonical_root.as_deref();
    let scopes = layers(home, user, session_root).filter(|(layer, _)| layer.enabled(scope));
    let mut review = Review::default();
    let mut digest = None;
    for (layer, directory) in scopes {
        let source = PackageScope {
            home,
            user,
            session_root,
            layer,
            directory: &directory,
        };
        if let Some(runtime) = runtime {
            select_runtime(&source, runtime, &mut digest, &mut review, settings);
        }
        if include_native {
            if layer == PackageLayer::Global {
                built_in::select(&source, &mut review);
            }
            native_packages::select(&source, &mut review);
        }
    }
    Ok(review)
}

/// The two package sources share one ordered namespace within the scope.
struct PackageScope<'a> {
    home: &'a Path,
    user: &'a Path,
    session_root: Option<&'a Path>,
    layer: PackageLayer,
    directory: &'a Path,
}

#[expect(
    clippy::too_many_lines,
    reason = "the ordered review owns the prior selection and scratch until admission"
)]
fn select_runtime(
    source: &PackageScope<'_>,
    runtime: &Package,
    digest: &mut Option<String>,
    review: &mut Review,
    settings: bool,
) {
    let PackageScope {
        home,
        user,
        session_root,
        layer,
        directory,
    } = *source;
    let Review {
        snapshots: selected,
        failed,
        issues,
    } = review;
    let id = &runtime.descriptor().id;
    let version = &interpreter::approval_version(runtime);
    let base = directory.join(".runtimes").join(id);
    let rows = match installed(&base) {
        Ok(rows) => rows,
        Err(error) => {
            failed.push(LoadFailure::new(None, Some(base.clone()), &error));
            Vec::new()
        }
    };
    for (name, release) in rows {
        let container = base.join(&name);
        let position = selected.binary_search_by(|row| row.name().cmp(&name));
        if super::disabled(&container) {
            if let Ok(index) = position {
                selected.remove(index);
            }
            issues.retain(|issue| issue.name != name);
            continue;
        }
        let digest = match &mut *digest {
            Some(value) => value,
            slot => match runtime.review(&home.join("runtimes")) {
                Ok(value) => slot.insert(value),
                Err(error) => {
                    failed.push(LoadFailure::new(None, Some(base), &error));
                    return;
                }
            },
        };
        let root = container.join(release);
        let mut stale = false;
        let loaded = (|| -> io::Result<Snapshot> {
            let key = Identity::new(&root, id, version, digest)?;
            approval::check_current(&root)?;
            let catalog = home.join("extension-approvals");
            let own = approval::has_row(&catalog, &key);
            let receipt =
                approval::review_row(&catalog, &key).map_err(|error| approval_gap(error, id))?;
            if !own {
                // A runtime update carried the approval: prepare the store again.
                rebuild::want(home, user, id, &base);
            }
            legacy::check_receipt(&receipt, &catalog, directory, &name, id)?;
            let (id, path) = crate::host::runtime::scratch::create_jailed("vis-ext-")?;
            let scratch = Scratch(path);
            let frozen = scratch.0.join("snapshot");
            // The session root can change before the worker starts. Admit only the copy it reads.
            copy_path(
                &root,
                &frozen,
                &mut super::CopyBudget::new(approval::SNAPSHOT),
            )?;
            if receipt.snapshot_digest != tree_digest(&frozen)? {
                stale = true;
                return Err(bad("The package changed after review."));
            }
            approval::check_current(&root)?;
            if super::disabled(&container) {
                return Err(bad("The package was disabled during review."));
            }
            let declaration =
                Declaration::read(document(&frozen.join("vis-extension.json"), 128 * 1024)?)?;
            let host_programs = approval::verify_executables(&declaration, &receipt.executables)?;
            let programs = approval::worker_programs(&host_programs);
            let grants = grants::rows(&declaration)?;
            if receipt.grants != grants {
                return Err(bad("The filesystem grants do not match the approval."));
            }
            let policy = grants::policy(grants, session_root, None, user, home)?;
            if declaration.name != name {
                return Err(bad("Invalid installed declaration name."));
            }
            let (implementation, _) =
                declared_entry(&frozen, &declaration, &runtime.descriptor().id)?;
            let implementation = implementation.to_owned();
            let prepared: Object = document(&frozen.join("prepared.json"), 64 * 1024)?;
            Ok(Snapshot {
                id,
                scratch,
                root: frozen,
                installed: root.join("vis-extension.json"),
                declaration,
                implementation,
                native_entry: None,
                built_in: None,
                prepared,
                policy,
                session_root: session_root.map(Path::to_owned),
                project: layer == PackageLayer::Project,
                source_dir: None,
                loose_review: None,
                state_directory: Some(state_directory::Directory::for_package(
                    home,
                    &runtime.descriptor().id,
                    layer,
                    directory,
                    &name,
                )?),
                vis_home: Some(home.to_owned()),
                programs,
                host_programs,
            })
        })();
        match loaded {
            Ok(snapshot) => match position {
                Ok(index) => {
                    if let Some(slot) = selected.get_mut(index) {
                        *slot = snapshot;
                    }
                }
                Err(index) => selected.insert(index, snapshot),
            },
            Err(error) => {
                failed.push(LoadFailure::new(
                    Some(name.clone()),
                    Some(root.join("vis-extension.json")),
                    &error,
                ));
                if settings {
                    issues.push(SettingIssue {
                        name,
                        path: root.join("vis-extension.json"),
                        project: layer == PackageLayer::Project,
                        stale,
                    });
                }
            }
        }
    }
}

struct SettingIssue {
    name: String,
    path: PathBuf,
    project: bool,
    stale: bool,
}

#[derive(Default)]
struct Review {
    snapshots: Vec<Snapshot>,
    failed: Vec<LoadFailure>,
    issues: Vec<SettingIssue>,
}

/// The loaded workers, their declarations and each package that did not load.
pub(in crate::host) type LoadReport = (Extensions, Vec<Declaration>, Vec<LoadFailure>);

/// One extension package that did not load, with the reason for the doctor.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(in crate::host) struct LoadFailure {
    pub extension: Option<String>,
    pub file: Option<PathBuf>,
    pub error: String,
}

impl LoadFailure {
    pub(in crate::host) fn new(
        extension: Option<String>,
        file: Option<PathBuf>,
        error: &dyn std::fmt::Display,
    ) -> Self {
        Self {
            extension,
            file,
            error: error.to_string(),
        }
    }

    /// The extension name, else the file that did not load.
    pub(in crate::host) fn label(&self) -> String {
        self.extension.clone().unwrap_or_else(|| {
            self.file
                .as_deref()
                .map_or_else(String::new, |path| path.display().to_string())
        })
    }
}

struct Reviewed {
    runtime: Arc<Package>,
    packages: io::Result<Review>,
}

fn can_extend(runtime: &Package) -> bool {
    runtime.descriptor().roles.contains(&Role::Extension)
        && !runtime.operation_unavailable(Operation::Extension)
}

fn scan_reviewed(
    home: PathBuf,
    root: Option<PathBuf>,
    sources: ConfigSources,
    runtimes: Vec<Arc<Package>>,
    settings: bool,
) -> vis_gateway_core::ports::BoxFuture<'static, io::Result<(Vec<Reviewed>, PathBuf)>> {
    Box::pin(async move {
        let raw = if runtimes
            .iter()
            .any(|runtime| runtime.descriptor().interpreter.is_some())
        {
            interpreter::machine_config(&home).await?
        } else {
            Value::Null
        };
        crate::host::spawn_blocking(move || {
            let (home, user) = crate::host::runtime::host_roots(&home)?;
            let mut reviewed = Vec::new();
            for runtime in runtimes {
                let include_native = reviewed.is_empty();
                let pick = |runtime: Option<&Package>| {
                    pick(
                        &home,
                        &user,
                        root.as_deref(),
                        sources,
                        runtime,
                        (settings, include_native),
                    )
                };
                let (runtime, packages) = if can_extend(&runtime) {
                    let (runtime, packages) =
                        review_runtime(runtime, &raw, |runtime| pick(Some(runtime)));
                    (
                        runtime,
                        packages.or_else(|error| {
                            if include_native {
                                pick(None)
                            } else {
                                Err(error)
                            }
                        }),
                    )
                } else if include_native {
                    (runtime, pick(None))
                } else {
                    continue;
                };
                reviewed.push(Reviewed { runtime, packages });
            }
            Ok((reviewed, user))
        })
        .await
        .map_err(io::Error::other)?
    })
}

fn review_runtime(
    runtime: Arc<Package>,
    raw: &Value,
    pick: impl FnOnce(&Package) -> io::Result<Review>,
) -> (Arc<Package>, io::Result<Review>) {
    match interpreter::bind(runtime.as_ref().clone(), raw).map(Arc::new) {
        Ok(runtime) => {
            let packages = pick(&runtime);
            (runtime, packages)
        }
        Err(error) => (runtime, Err(error)),
    }
}

impl Snapshot {
    /// The skill folders that the reviewed package declares, in the installed
    /// release. A row with `settings: false` has no switch of its own.
    pub(in crate::host) fn skill_dirs(&self) -> Vec<vis_gateway_core::skills::PackageDir> {
        let Some(release) = self.installed.parent() else {
            return Vec::new();
        };
        self.declaration
            .skills
            .iter()
            .map(|row| vis_gateway_core::skills::PackageDir {
                package: self.name().to_owned(),
                dir: release.join(row.path()).to_string_lossy().into_owned(),
                own_setting: row.has_setting(),
            })
            .collect()
    }
}

/// The skill folders of the reviewed packages of a session root. A disabled or
/// stale package gives none.
pub(in crate::host) async fn package_skills(
    home: PathBuf,
    root: Option<PathBuf>,
    sources: ConfigSources,
    runtimes: Vec<Arc<Package>>,
) -> Vec<vis_gateway_core::skills::PackageDir> {
    let Ok((reviewed, _)) = scan_reviewed(home, root, sources, runtimes, false).await else {
        return Vec::new();
    };
    let mut seen = BTreeSet::new();
    let mut out = Vec::new();
    for review in reviewed.into_iter().filter_map(|row| row.packages.ok()) {
        for snapshot in review.snapshots {
            if seen.insert(snapshot.name().to_owned()) {
                out.extend(snapshot.skill_dirs());
            }
        }
    }
    out
}

/// Callable metadata for the session. A declared contract keeps its return type;
/// the runtime supplies the public name and signature.
fn public_contract(tool: &Whole<Tool>) -> Option<Object> {
    let Some(mut declared) = tool.contract.clone() else {
        return tool.json.as_object().cloned();
    };
    declared.remove("name");
    declared.remove("signature");
    Some(declared)
}

/// Boolean settings of the runtime from the merged configuration of this scope.
async fn hello_settings(
    home: &Path,
    root: Option<&Path>,
    sources: ConfigSources,
    runtime: &str,
) -> Object {
    let mut limits = Object::new();
    let (Some(home), Ok(root)) = (home.to_str(), root.map(text).transpose()) else {
        return limits;
    };
    let paths = ConfigPaths {
        home: home.into(),
        root: root.map(str::to_owned),
    };
    if let Ok(config) = Config::read(Arc::new(NativeConfigFiles::default()), paths, sources).await {
        crate::host::runtime::worker_settings(&config.raw(), runtime, &mut limits);
    }
    limits
}

/// The declared grants and the scratch that an SDK Bash process of this extension can use.
/// The session root grant is the session's own and is not repeated here.
fn extension_shell(
    name: &str,
    declaration: &Manifest,
    user: &Path,
    scratch: &Path,
) -> vis_gateway_core::services::ExtensionShell {
    let mut shell = vis_gateway_core::services::ExtensionShell {
        name: name.into(),
        scratch: scratch.to_string_lossy().into_owned(),
        ..Default::default()
    };
    for row in grants::rows(declaration).unwrap_or_default() {
        if grants::is_root(&row.path) {
            continue;
        }
        let path = expand(Path::new(&row.path), user);
        // The jail resolves a grant through its parent. A host without that
        // parent, such as Linux without ~/Library, has nothing to grant.
        if !path.exists() && !path.parent().is_some_and(Path::is_dir) {
            continue;
        }
        let path = path.to_string_lossy().into_owned();
        match row.mode {
            grants::GrantMode::Read => shell.read.push(path),
            grants::GrantMode::ReadWrite => shell.read_write.push(path),
        }
    }
    shell
}

/// Run futures at the same time and give their results in order.
async fn join_all<T>(mut futures: Vec<vis_gateway_core::ports::BoxFuture<'_, T>>) -> Vec<T> {
    let mut done: Vec<Option<T>> = futures.iter().map(|_| None).collect();
    std::future::poll_fn(|cx| {
        let mut pending = false;
        for (slot, future) in done.iter_mut().zip(&mut futures) {
            if slot.is_none() {
                match future.as_mut().poll(cx) {
                    std::task::Poll::Ready(value) => *slot = Some(value),
                    std::task::Poll::Pending => pending = true,
                }
            }
        }
        if pending {
            std::task::Poll::Pending
        } else {
            std::task::Poll::Ready(())
        }
    })
    .await;
    done.into_iter().flatten().collect()
}

const CALLBACK_BUDGET: Duration = Duration::from_secs(1);

/// Queue time counts against the same deadline as worker time.
async fn callback_batch<T: Send>(
    calls: impl Iterator<Item = (usize, impl Future<Output = Option<T>> + Send)>,
    budget: Duration,
) -> Vec<Option<T>> {
    use tokio::sync::Semaphore;
    use tokio::time::{Instant, timeout_at};
    use vis_gateway_core::ports::BoxFuture;

    let Some(deadline) = Instant::now().checked_add(budget) else {
        return calls.map(|_| None).collect();
    };
    let permits = Semaphore::new(8);
    let mut processes = BTreeMap::new();
    let mut pending: Vec<BoxFuture<'_, Option<T>>> = Vec::new();
    for (key, call) in calls {
        let process = processes
            .entry(key)
            .or_insert_with(|| Arc::new(Semaphore::new(1)))
            .clone();
        let permit = permits.acquire();
        pending.push(Box::pin(async move {
            // Queue in owner order per process before taking a global permit.
            let _guard = timeout_at(deadline, process.acquire()).await.ok()?.ok()?;
            let _permit = timeout_at(deadline, permit).await.ok()?.ok()?;
            if Instant::now() >= deadline {
                return None;
            }
            timeout_at(deadline, call).await.ok().flatten()
        }));
    }
    join_all(pending).await
}

/// One package in declaration order.
enum Row {
    Failed(LoadFailure),
    Start(Place, (String, PathBuf)),
}

/// Where an admitted package adds its guidance root and nested calls.
struct Place {
    from_project: bool,
    project: Option<PathBuf>,
    door: Option<nested::Door>,
}

/// An admitted package: its worker, bind answer and declaration.
struct Admitted(Place, Worker, Bound, Declaration);

/// The facts of one load that each package start uses.
struct Load<'a> {
    pool: Arc<pool::Pool>,
    runtime: &'a Arc<Package>,
    resources: &'a Path,
    user: &'a PathBuf,
    host: &'a HostContext,
    dispatcher: Option<&'a nested::Dispatcher>,
    activity: Option<&'a Arc<services::activity::Activity>>,
    worker_settings: &'a Object,
    realm: ConfigSources,
}

type Started<'a> = vis_gateway_core::ports::BoxFuture<'a, io::Result<(Worker, Bound, Declaration)>>;

impl<'a> Load<'a> {
    /// Reject conflicting settings before starting the package.
    fn plan(
        &self,
        claimed: &BTreeMap<&str, usize>,
        snapshot: Snapshot,
        specs: &[vis_config::SettingSpec],
        starts: &mut Vec<Started<'a>>,
    ) -> Row {
        if let Some(spec) = specs.iter().find(|spec| {
            claimed
                .get(spec.id.as_str())
                .is_some_and(|count| *count > 1)
        }) {
            return Row::Failed(LoadFailure::new(
                Some(snapshot.name().to_owned()),
                Some(snapshot.installed.clone()),
                &format!("Another extension also declares the setting {}.", spec.id),
            ));
        }
        let door = self.dispatcher.map(nested::Dispatcher::door);
        let place = Place {
            from_project: snapshot.project,
            project: snapshot.nested_project(),
            door: door.clone(),
        };
        let label = (snapshot.name().to_owned(), snapshot.installed.clone());
        let options = StartOptions {
            specs: specs.to_vec(),
            sources: self.realm,
            nested: door,
            automation_input: None,
            activity: self.activity.cloned(),
            worker_settings: self.worker_settings.clone(),
        };
        starts.push(start_pooled(
            self.runtime.clone(),
            self.resources,
            self.user.clone(),
            snapshot,
            self.host,
            options,
            Some(self.pool.clone()),
        ));
        Row::Start(place, label)
    }
}

/// The admitted package of `row`, or none when it failed. A started row takes
/// the next start result.
fn admitted_row(
    row: Row,
    started: &mut impl Iterator<Item = io::Result<(Worker, Bound, Declaration)>>,
    failed: &mut Vec<LoadFailure>,
) -> io::Result<Option<Admitted>> {
    let (place, label) = match row {
        Row::Failed(failure) => {
            failed.push(failure);
            return Ok(None);
        }
        Row::Start(place, label) => (place, label),
    };
    match started
        .next()
        .ok_or_else(|| bad("A worker start is missing."))?
    {
        Ok((live, bound, declaration)) => Ok(Some(Admitted(place, live, bound, declaration))),
        Err(error) => {
            failed.push(LoadFailure::new(Some(label.0), Some(label.1), &error));
            Ok(None)
        }
    }
}

struct StartOptions {
    specs: Vec<vis_config::SettingSpec>,
    sources: ConfigSources,
    nested: Option<nested::Door>,
    automation_input: Option<Arc<std::sync::atomic::AtomicBool>>,
    activity: Option<Arc<services::activity::Activity>>,
    /// Boolean runtime settings for the worker hello.
    worker_settings: Object,
}

/// Let the worker run its approved programs. `exec_files` apply only under an
/// `exec_root`: the Linux jail refuses them without one. A worker without an
/// `exec_root` can run each file that it can read, so it reads the programs.
#[cfg(any(unix, test))]
fn grant_programs(profile: &mut vis_policy::Profile, programs: &BTreeMap<String, PathBuf>) {
    if profile.exec_root.is_some() {
        profile.exec_files.extend(programs.values().cloned());
    } else {
        profile.read_only.extend(programs.values().cloned());
    }
}

/// How the worker of a package without loose review runs.
#[cfg(unix)]
enum JailMode {
    /// An installed package with the jail off: it runs as the user.
    Off,
    /// An installed package with the jail on, with the session network rules.
    On(vis_policy::Network),
    /// A package that nobody installed: jailed, without network.
    Bare,
}

/// The jail mode of an installed package in this scope. No package runs under a
/// configuration that does not read, or that relaxes the jail of the host.
#[cfg(unix)]
async fn jail_mode(
    home: &Path,
    root: Option<&Path>,
    sources: ConfigSources,
) -> io::Result<JailMode> {
    let paths = ConfigPaths {
        home: text(home)?.into(),
        root: root.map(text).transpose()?.map(str::to_owned),
    };
    let config = Config::read(Arc::new(NativeConfigFiles::default()), paths, sources).await;
    let sandboxes = config.and_then(|config| config.sandboxes());
    let sandboxes = sandboxes.map_err(io::Error::other)?;
    let network = crate::policy_settings::worker_network(&sandboxes).map_err(io::Error::other)?;
    Ok(network.map_or(JailMode::Off, JailMode::On))
}

/// The session `jail.network` rules for the proxy of an installed package.
#[cfg(unix)]
struct Rules {
    network: vis_policy::Network,
    home: PathBuf,
}

#[cfg(unix)]
impl crate::host::extensions::Gate for Rules {
    fn refuse<'a>(
        &'a self,
        host: &'a str,
        port: u16,
        method: Option<&'a str>,
        path: Option<&'a str>,
    ) -> crate::host::extensions::Verdict<'a> {
        let refusal = self
            .network
            .decide(host, method, path, Some(port))
            .err()
            .map(|refusal| format!("{refusal}: {host}:{port}. Change jail.network to allow it."));
        Box::pin(async move { refusal })
    }

    fn floor(&self) -> (vis_policy::Network, Vec<u16>) {
        (
            self.network.clone(),
            crate::host::extensions::gateway_ports(&self.home),
        )
    }
}

struct InstalledLaunch<'a> {
    resources: &'a Path,
    run: &'a Path,
    user: PathBuf,
    boot: Vec<PathBuf>,
    policy: Policy,
    state_directory: Option<PathBuf>,
    programs: BTreeMap<String, PathBuf>,
    variables: BTreeMap<String, String>,
    #[cfg(unix)]
    mode: JailMode,
    /// The Vis home of an installed package.
    #[cfg(unix)]
    home: Option<PathBuf>,
}

/// The egress of a jailed worker: through its proxy, or none.
#[cfg(unix)]
fn proxy_egress(proxy: Option<&crate::host::extensions::Proxy>) -> Egress {
    proxy.map_or_else(Egress::default, |proxy| Egress::Proxy {
        port: proxy.port,
        loopback: false,
        loopback_deny: Vec::new(),
    })
}

/// The launch of a package worker without loose review. It shares
/// [`loose_review::worker::Launch`] with loose workers. With the jail off, an
/// installed package runs as the user with the user's `PATH`.
#[cfg(unix)]
async fn installed_launch(launch: InstalledLaunch<'_>) -> io::Result<loose_review::worker::Launch> {
    let loaded = Jail::load(launch.resources, launch.run)?;
    let InstalledLaunch {
        run,
        user,
        mut policy,
        state_directory,
        programs,
        variables,
        mode,
        home,
        ..
    } = launch;
    let (path, proxy) = match (mode, home) {
        (JailMode::Off, Some(_)) => {
            return Ok(loose_review::worker::Launch {
                jail: Launcher::unconfined(loaded, user.clone(), run.to_owned()),
                access: None,
                programs,
                variables,
                proxy: None,
                path: None,
                homes: loose_review::worker::Homes {
                    user: Some(user.clone()),
                    state: state_directory,
                    real: Some(user),
                },
            });
        }
        (JailMode::On(network), Some(home)) => {
            let proxy = if vis_guest::jail::userns::proxy_available() {
                Some(Arc::new(
                    crate::host::extensions::Proxy::session(Arc::new(Rules { network, home }))
                        .await?,
                ))
            } else {
                None
            };
            (
                Some(loose_review::worker::Launch::path(
                    &programs,
                    run,
                    &mut policy,
                )?),
                proxy,
            )
        }
        _ => (None, None),
    };
    let mut profile = policy
        .profile(&[], None, proxy_egress(proxy.as_deref()))
        .ok_or_else(|| bad("The OS jail is required."))?;
    grant_programs(&mut profile, &programs);
    profile.read_write.extend(state_directory.clone());
    let real = path.is_some().then(|| user.clone());
    Ok(loose_review::worker::Launch {
        jail: loose::launcher(loaded, user, run, launch.boot, profile),
        access: None,
        programs,
        variables,
        homes: loose_review::worker::Homes {
            user: None,
            state: state_directory.filter(|_| path.is_some()),
            real,
        },
        proxy,
        path,
    })
}

#[cfg(windows)]
fn installed_launch(launch: InstalledLaunch<'_>) -> io::Result<loose_review::worker::Launch> {
    let InstalledLaunch {
        resources,
        run,
        user,
        boot,
        policy,
        state_directory,
        programs,
        variables,
        ..
    } = launch;
    let mut profile = policy
        .profile(&[], None, Egress::default())
        .ok_or_else(|| bad("The OS jail is required."))?;
    profile.read_write.extend(state_directory);
    Ok(loose_review::worker::Launch {
        jail: loose::launcher(Jail::load(resources, run)?, user, run, boot, profile),
        access: None,
        programs,
        variables,
        proxy: None,
        path: None,
        homes: Default::default(),
    })
}

/// The services and bind request of one package, before its worker starts.
struct Prepared {
    discovered: bool,
    native_entry: Option<PathBuf>,
    built_in: Option<built_in::Make>,
    run: PathBuf,
    boot: Vec<PathBuf>,
    namespace: Namespace,
    relay_root: Option<PathBuf>,
    owner: String,
    declaration: Declaration,
    relay: Arc<services::Relay>,
    activity: Arc<services::activity::Activity>,
    view_binding: Option<Arc<views::Binding>>,
    bus: Option<services::Bus>,
    provider: services::CallProvider,
    services: Arc<services::Services>,
    bind: Bind,
    hello_limits: Object,
    stream_offered: bool,
    loose_review: Option<(PathBuf, loose_review::Identity)>,
    policy: Policy,
    state_directory: Option<String>,
    programs: BTreeMap<String, PathBuf>,
    variables: BTreeMap<String, String>,
    vis_home: Option<PathBuf>,
    sources: ConfigSources,
    user: PathBuf,
}

/// The values of the variables that an installed package declares. A name without a value
/// is absent. A loose file gets its variables after its own access check.
async fn declared_variables(
    snapshot: &Snapshot,
    sources: ConfigSources,
) -> BTreeMap<String, String> {
    let names = snapshot.declaration.permissions.env.clone();
    let names = names.filter(|names| !names.is_empty() && snapshot.source_dir.is_none());
    let (Some(names), Some(home)) = (names, &snapshot.vis_home) else {
        return BTreeMap::new();
    };
    let root = snapshot.session_root.as_deref();
    let Some(mut environment) = loose_review::worker::Environment::load(home, root, sources).await
    else {
        return BTreeMap::new();
    };
    let read = tokio::task::spawn_blocking(move || {
        let value = |name: String| environment.resolve(&name).map(|value| (name, value));
        names.into_iter().filter_map(value).collect()
    });
    read.await.unwrap_or_default()
}

/// Build the host services of `snapshot` and its bind request.
fn prepare(
    runtime: &Package,
    user: PathBuf,
    snapshot: Snapshot,
    host: &HostContext,
    options: StartOptions,
    variables: BTreeMap<String, String>,
) -> io::Result<Prepared> {
    let StartOptions {
        specs,
        sources,
        nested,
        automation_input,
        activity,
        worker_settings,
    } = options;
    let Snapshot {
        id,
        scratch,
        root,
        declaration,
        implementation,
        native_entry,
        built_in,
        prepared,
        policy,
        session_root,
        source_dir,
        loose_review,
        state_directory,
        vis_home,
        programs,
        host_programs,
        ..
    } = snapshot;
    let discovered = source_dir.is_some();
    let native = native_entry.is_some() || built_in.is_some();
    let run = if discovered || native {
        scratch.0.join("run")
    } else {
        scratch.0.clone()
    };
    let mut boot = if native {
        fs::create_dir(&run)?;
        Vec::new()
    } else {
        runtime.boot_paths()
    };
    boot.push(root.clone());
    let namespace = Namespace(id);
    let settings = services::settings::Settings::start(
        session_root.as_deref().unwrap_or(&scratch.0),
        session_root.clone(),
        specs,
        host.gateway.clone(),
        host.session.clone(),
        sources,
    );
    let relay_root = session_root.clone();
    let scope = vis_tools::native::Scope {
        session: host.session.clone(),
        namespace: namespace.clone(),
        root: session_root.unwrap_or_else(|| scratch.0.clone()),
        scratch: Some(run.clone()),
        home: user.clone(),
    };
    let files = services::AttachmentAccess::new(scope, &policy, host);
    let owner = declaration.name.clone();
    if owner.is_empty() {
        return Err(bad("An extension has no name."));
    }
    let relay = Arc::new(services::Relay::default());
    let activity = activity.unwrap_or_else(|| {
        services::activity::Activity::new(
            host.gateway.clone(),
            host.attachments.clone(),
            host.session.clone(),
        )
    });
    let view_binding = (automation_input.is_none() && host.gateway.strong_count() > 0)
        .then(|| views::Binding::start(host.session.clone()));
    let interactive = view_binding.as_ref().map(|binding| {
        services::Interactive::start(
            host.gateway.clone(),
            host.session.clone(),
            owner.clone(),
            Arc::clone(&relay),
            binding.clone(),
            activity.clone(),
        )
    });
    let bus = host.gateway.upgrade().map(|_| {
        services::Bus::start(
            host.gateway.clone(),
            owner.clone(),
            namespace.0.clone(),
            (!host.session.is_empty()).then(|| host.session.clone()),
            !discovered,
            extension_shell(&owner, &declaration, &user, &run),
        )
    });
    let provider = services::CallProvider::default();
    let env = declaration.permissions.env.as_deref();
    let env = env.filter(|_| !discovered).unwrap_or_default();
    let state_directory = state_directory
        .map(|directory| directory.open())
        .transpose()?;
    let services = services::Services::new(host.store.clone(), owner.clone())
        .with_state_directory(state_directory.clone())
        .with_attachments(files)
        .with_caller(host)
        .with_interactive(interactive, automation_input)
        .with_bus(bus.clone())
        .with_settings(settings)
        .with_scratch(run.clone(), scratch)
        .with_host_env(env)
        .with_variables(variables.clone())
        .with_host_exec(
            host_programs,
            user.clone(),
            relay_root.clone(),
            vis_home.clone(),
        )
        .with_nested(nested)
        .with_provider(provider.clone());
    let bind = Bind {
        package: None,
        environment: None,
        package_dir: text(&root)?.into(),
        declaration: declaration
            .json
            .as_object()
            .cloned()
            .ok_or_else(|| bad("Use a package declaration object."))?,
        implementation,
        prepared,
        origin: discovered.then_some(BindOrigin::Discovered),
        source_dir: source_dir
            .as_deref()
            .map(text)
            .transpose()?
            .map(str::to_owned),
        access_requests: discovered.then_some(true),
    };
    let stream_offered = bus.is_some() && !host.session.is_empty();
    let mut hello_limits = worker_settings;
    if stream_offered {
        hello_limits.insert("gateway_stream".into(), Value::Bool(true));
    }
    Ok(Prepared {
        discovered,
        native_entry,
        built_in,
        run,
        boot,
        namespace,
        relay_root,
        owner,
        declaration,
        relay,
        activity,
        view_binding,
        bus,
        provider,
        services: Arc::new(services),
        bind,
        hello_limits,
        stream_offered,
        loose_review,
        policy,
        state_directory,
        programs,
        variables,
        vis_home,
        sources,
        user,
    })
}

/// Bind the package of `prepared` on its started worker and check the answer.
/// A loose reviewed worker brings its bind answer in `bound`.
async fn finish(
    prepared: Prepared,
    peer: Box<dyn RuntimeWorker>,
    hello: &vis_guest::runtime::Capabilities,
    bound: Option<Bound>,
    host: &HostContext,
) -> io::Result<(Worker, Bound, Declaration)> {
    let Prepared {
        discovered,
        owner,
        declaration,
        relay,
        activity,
        view_binding,
        bus,
        provider,
        bind,
        stream_offered,
        native_entry,
        built_in,
        vis_home,
        user,
        ..
    } = prepared;
    if let Some(bus) = &bus {
        bus.set_call_owned(hello.supports(CALL_OWNED_BUS));
        bus.set_gateway_stream(stream_offered && hello.supports(GATEWAY_STREAM));
    }
    let peer = services::WorkerPeer::new(peer, host.session.clone());
    relay.install(&peer, hello, host.attachments.clone());
    let bound = if let Some(bound) = bound {
        bound
    } else {
        peer.bind(bind)
            .await
            .map_err(|error| io::Error::other(error.message))?
    };
    if let Some(vis_home) =
        vis_home.filter(|_| !discovered && native_entry.is_none() && built_in.is_none())
    {
        let host = check_installed_bind(&declaration, &bound)?;
        let (read, read_write) = grants::host_roots(&host, &user, &vis_home)?;
        if let Some(bus) = &bus {
            bus.grant(read, read_write);
        }
    } else {
        check_bind(&declaration, &bound)?;
    }
    if let Some(binding) = &view_binding {
        let worker: Arc<dyn RuntimeWorker> = peer.clone();
        binding.bind(&worker, &bound);
    }
    Ok((
        Worker {
            peer,
            discovered,
            owner,
            views: view_binding,
            provider,
            activity,
            shells: bus.map(|bus| bus.shells()),
        },
        bound,
        declaration,
    ))
}

fn start<'a>(
    runtime: Arc<Package>,
    resources: &'a Path,
    user: PathBuf,
    snapshot: Snapshot,
    host: &'a HostContext,
    options: StartOptions,
) -> vis_gateway_core::ports::BoxFuture<'a, io::Result<(Worker, Bound, Declaration)>> {
    start_pooled(runtime, resources, user, snapshot, host, options, None)
}

fn start_pooled<'a>(
    runtime: Arc<Package>,
    resources: &'a Path,
    user: PathBuf,
    snapshot: Snapshot,
    host: &'a HostContext,
    options: StartOptions,
    pool: Option<Arc<pool::Pool>>,
) -> vis_gateway_core::ports::BoxFuture<'a, io::Result<(Worker, Bound, Declaration)>> {
    Box::pin(async move {
        let variables = declared_variables(&snapshot, options.sources).await;
        let mut prepared = prepare(&runtime, user, snapshot, host, options, variables)?;
        #[cfg(test)]
        let native_started = prepared.native_entry.is_some().then(Instant::now);
        let (peer, hello, bound) = if let Some((home, identity)) = prepared.loose_review.take() {
            #[cfg(unix)]
            let shared = match pool {
                Some(pool)
                    if matches!(
                        jail_mode(&home, prepared.relay_root.as_deref(), prepared.sources).await?,
                        JailMode::Off
                    ) =>
                {
                    Some(loose::managed::Shared {
                        pool,
                        resources: resources.to_owned(),
                        owner: prepared.owner.clone(),
                        lanes: std::sync::atomic::AtomicU32::new(1),
                    })
                }
                _ => None,
            };
            let (peer, hello, bound) = loose::managed::WorkerLaunch {
                runtime,
                home,
                identity,
                user: prepared.user.clone(),
                root: prepared.relay_root.clone(),
                sources: prepared.sources,
                jail: loose::load_jail(resources, &prepared.run)?,
                run: prepared.run.clone(),
                policy: prepared.policy.clone(),
                boot: prepared.boot.clone(),
                bind: prepared.bind.clone(),
                declaration: prepared.declaration.clone(),
                hello_limits: prepared.hello_limits.clone(),
                session: host.session.clone(),
                namespace: prepared.namespace.clone(),
                services: prepared.services.clone(),
                #[cfg(unix)]
                shared,
            }
            .start()
            .await?;
            (peer, hello, Some(bound))
        } else {
            let (peer, hello) =
                installed_worker(runtime, resources, &prepared, pool, &host.session).await?;
            (peer, hello, None)
        };
        let result = finish(prepared, peer, &hello, bound, host).await;
        #[cfg(test)]
        if let Some(started) = native_started.filter(|_| result.is_ok()) {
            eprintln!("Native worker start to Bind: {:?}", started.elapsed());
        }
        result
    })
}

/// Start and greet the worker of one installed package.
#[expect(
    clippy::too_many_lines,
    reason = "the launcher, transport source and greeting share one prepared worker"
)]
async fn installed_worker(
    runtime: Arc<Package>,
    resources: &Path,
    prepared: &Prepared,
    pool: Option<Arc<pool::Pool>>,
    session: &str,
) -> io::Result<(Box<dyn RuntimeWorker>, vis_guest::runtime::Capabilities)> {
    #[cfg(unix)]
    let mode = match &prepared.vis_home {
        Some(home) => jail_mode(home, prepared.relay_root.as_deref(), prepared.sources).await?,
        None => JailMode::Bare,
    };
    if let Some(make) = prepared.built_in {
        #[cfg(unix)]
        let jailed = !matches!(mode, JailMode::Off);
        #[cfg(not(unix))]
        let jailed = true;
        let door = built_in::Door::new(
            prepared.policy.clone(),
            jailed,
            &prepared.run,
            &prepared.user,
            prepared.state_directory.as_deref().map(Path::new),
        )?;
        let peer = PackageRuntime::local(
            built_in::local(&prepared.declaration.name, make, door),
            prepared.run.clone(),
            prepared.services.clone(),
            prepared.namespace.clone(),
        );
        return greet(peer, true, runtime.descriptor().clone(), prepared, session).await;
    }
    #[cfg(unix)]
    if let Some(pool) =
        pool.filter(|_| prepared.native_entry.is_none() && matches!(mode, JailMode::Off))
        && let Some(worker) = pool.package(runtime.clone(), resources, prepared).await?
    {
        return Ok(worker);
    }
    #[cfg(not(unix))]
    let _ = pool;
    let launcher = installed_launch(InstalledLaunch {
        resources,
        run: &prepared.run,
        user: prepared.user.clone(),
        boot: prepared.boot.clone(),
        policy: prepared.policy.clone(),
        state_directory: prepared.state_directory.clone().map(PathBuf::from),
        programs: prepared.programs.clone(),
        variables: prepared.variables.clone(),
        #[cfg(unix)]
        mode,
        #[cfg(unix)]
        home: prepared.vis_home.clone(),
    });
    #[cfg(unix)]
    let launcher = launcher.await;
    let launcher: Arc<dyn vis_guest::native::Launcher> = Arc::new(launcher?);
    let launcher = vis_tools::native::track_workers(launcher, session, &prepared.owner);
    let descriptor = runtime.descriptor().clone();
    let mut peer = if let Some(entry) = &prepared.native_entry {
        PackageRuntime::native(
            entry.clone(),
            prepared.run.clone(),
            launcher,
            prepared.services.clone(),
            prepared.namespace.clone(),
        )
    } else {
        PackageRuntime::new(
            runtime,
            prepared.run.clone(),
            prepared.run.clone(),
            launcher,
            prepared.services.clone(),
            prepared.namespace.clone(),
        )
    };
    // Keep the worker's standard error: it names the cause when the worker stops.
    if let Some(logs) = prepared
        .vis_home
        .as_deref()
        .and_then(crate::host::runtime::worker_log_dir)
    {
        peer = peer.with_logs(logs);
    }
    let native = prepared.native_entry.is_some();
    greet(peer, native, descriptor, prepared, session).await
}

/// Start `peer` and greet it with the prepared limits and bind request.
async fn greet(
    peer: PackageRuntime,
    native: bool,
    descriptor: vis_guest::runtime::Descriptor,
    prepared: &Prepared,
    session: &str,
) -> io::Result<(Box<dyn RuntimeWorker>, vis_guest::runtime::Capabilities)> {
    installed::start(
        move || {
            let peer = peer.clone();
            let descriptor = descriptor.clone();
            Box::pin(async move {
                if native {
                    peer.start_native().await
                } else {
                    peer.start(descriptor, Role::Extension).await
                }
            })
        },
        Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: prepared.hello_limits.clone(),
        },
        &prepared.bind,
        session.to_owned(),
        prepared.owner.clone(),
    )
    .await
    .map_err(|error| io::Error::other(error.message))
}

impl Extensions {
    /// The tools of a package `fixture`, served by a peer that starts no shell.
    #[cfg(test)]
    pub(in crate::host) fn fixture(tools: Value, peer: Box<dyn RuntimeWorker>) -> Self {
        Self::with_tools(tools, peer, None)
    }

    /// The tools of a package `fixture`, served by `peer`.
    #[cfg(test)]
    fn with_tools(
        tools: Value,
        peer: Box<dyn RuntimeWorker>,
        shells: Option<Arc<services::Shells>>,
    ) -> Self {
        let decl = manifest::declared(json!({"name":"fixture","tools":tools}));
        let (mut extensions, mut exports) = (Self::default(), BTreeMap::new());
        extensions.add(
            &mut exports,
            Worker {
                peer: services::WorkerPeer::new(peer, String::new()),
                discovered: false,
                owner: "fixture".into(),
                views: None,
                provider: Default::default(),
                activity: services::activity::Activity::new(
                    Default::default(),
                    Default::default(),
                    String::new(),
                ),
                shells,
            },
            Bound {
                bound: vec![],
                grants: None,
            },
            &decl,
        );
        extensions.tools = Arc::new(exports);
        extensions
    }

    pub(in crate::host) fn advertised_alias(decl: &Manifest) -> Option<&str> {
        let alias = decl.alias.as_deref()?;
        let mut tools = decl.all_tools().peekable();
        (tools.peek().is_none() || tools.any(|(_, tool)| !tool.hidden)).then_some(alias)
    }

    pub(in crate::host) fn cancelled_activity(
        &self,
        run: &vis_engine::driver::Run,
        iteration: u64,
        index: u64,
    ) -> Option<Projection> {
        self.activity.as_ref()?.cancel(run, iteration, index)
    }

    pub(in crate::host) fn for_session(
        gateway: std::sync::Weak<vis_gateway_core::Gateway>,
        active: Active,
        session: String,
    ) -> Self {
        Self {
            session: (!session.is_empty()).then(|| session.clone()),
            activity: Some(services::activity::Activity::new(
                gateway,
                active.clone(),
                session,
            )),
            active,
            ..Self::default()
        }
    }

    pub(in crate::host) async fn native_activity(&self, view: Projection) {
        if let Some(activity) = &self.activity {
            activity.native(view).await;
        }
    }

    pub(in crate::host) fn finish_activity(&self, receipt: &mut Option<Projection>) {
        if let Some(activity) = &self.activity {
            activity.finish(receipt);
        }
    }

    /// Whether a scope would offer a provider, read from the reviewed
    /// declarations without starting a worker.
    pub(in crate::host) async fn declares_providers(
        home: PathBuf,
        root: Option<PathBuf>,
        resources: &Path,
        realm: ConfigSources,
        runtime: Arc<Package>,
    ) -> io::Result<bool> {
        let (rows, _) = Self::reviewed(home, root, resources, realm, runtime).await?;
        Ok(rows
            .iter()
            .any(|(row, _)| providers::declared(row).next().is_some()))
    }

    /// The reviewed declarations of a scope, each with whether it is a loose file, and
    /// whether each package is in them. This starts no worker.
    pub(in crate::host) async fn reviewed(
        home: PathBuf,
        root: Option<PathBuf>,
        resources: &Path,
        realm: ConfigSources,
        runtime: Arc<Package>,
    ) -> io::Result<(Vec<(Declaration, bool)>, bool)> {
        let extends = can_extend(&runtime);
        let bound = if extends {
            interpreter::bind_scope(runtime.clone(), &home).await.ok()
        } else {
            None
        };
        let chosen = bound.as_ref().unwrap_or(&runtime);
        let (snapshots, failed, _, _) =
            review(home, root, resources, realm, chosen, bound.is_some()).await?;
        let complete = failed.is_empty() && bound.is_some() == extends;
        let rows = snapshots.into_iter();
        let rows = rows
            .map(|item| (item.declaration, item.source_dir.is_some()))
            .collect();
        Ok((rows, complete))
    }

    pub(in crate::host) fn load_report<'a>(
        home: PathBuf,
        root: Option<PathBuf>,
        resources: &'a Path,
        realm: ConfigSources,
        runtime: Arc<Package>,
        host: HostContext,
    ) -> vis_gateway_core::ports::BoxFuture<'a, io::Result<LoadReport>> {
        Box::pin(async move {
            let mut failure = None;
            let bound = if can_extend(&runtime) {
                interpreter::bind_scope(runtime.clone(), &home)
                    .await
                    .map_err(|error| {
                        failure = Some(LoadFailure::new(
                            Some(runtime.descriptor().id.clone()),
                            None,
                            &error,
                        ));
                    })
                    .ok()
            } else {
                None
            };
            let runtime_enabled = bound.is_some();
            let runtime = bound.unwrap_or(runtime);
            let (snapshots, mut failed, home, user) = review(
                home,
                root.clone(),
                resources,
                realm,
                &runtime,
                runtime_enabled,
            )
            .await?;
            failed.extend(failure);
            let worker_settings =
                hello_settings(&home, root.as_deref(), realm, &runtime.descriptor().id).await;
            let mut result = Self::for_session(
                host.gateway.clone(),
                host.attachments.clone(),
                host.session.clone(),
            );
            let mut admitted = Vec::new();
            // The loader owns the tool map. The map is shared only after the last worker.
            let mut tools = BTreeMap::new();
            let dispatcher = (!host.session.is_empty() && host.gateway.strong_count() > 0)
                .then(nested::Dispatcher::channel);
            let declarations: Vec<_> = snapshots
                .iter()
                .map(|row| services::settings::declarations(&row.declaration, row.project))
                .collect();
            let mut claimed: BTreeMap<_, usize> = vis_config::settings::builtins()
                .iter()
                .map(|spec| (spec.id.as_str(), 1))
                .collect();
            for spec in declarations.iter().flatten() {
                *claimed.entry(spec.id.as_str()).or_default() += 1;
            }
            // Start the workers that the session needs at once at the same time.
            // Admit them in declaration order after all have answered.
            let mut rows = Vec::new();
            let mut starts = Vec::new();
            let load = Load {
                pool: Arc::new(pool::Pool::new(&snapshots, &host.session)),
                runtime: &runtime,
                resources,
                user: &user,
                host: &host,
                dispatcher: dispatcher.as_ref(),
                activity: result.activity.as_ref(),
                worker_settings: &worker_settings,
                realm,
            };
            for (snapshot, specs) in snapshots.into_iter().zip(&declarations) {
                rows.push(load.plan(&claimed, snapshot, specs, &mut starts));
            }
            let mut started = join_all(starts).await.into_iter();
            for row in rows {
                if let Some(row) = admitted_row(row, &mut started, &mut failed)? {
                    result.admit(&mut tools, row, &mut admitted);
                }
            }
            result.tools = Arc::new(tools);
            if let Some(dispatcher) = dispatcher {
                dispatcher.start(&result);
            }
            Ok((result, admitted, failed))
        })
    }

    /// One worker, with its tools shared at once.
    #[cfg(test)]
    fn with_worker(worker: Worker, bound: Bound, decl: &Manifest) -> Self {
        let mut extensions = Self::default();
        let mut tools = BTreeMap::new();
        extensions.add(&mut tools, worker, bound, decl);
        extensions.tools = Arc::new(tools);
        extensions
    }

    fn admit(
        &mut self,
        tools: &mut BTreeMap<String, Export>,
        Admitted(place, worker, bound, declaration): Admitted,
        admitted: &mut Vec<Declaration>,
    ) {
        if let Some(door) = &place.door {
            door.place(self.workers.len());
        }
        self.add(tools, worker, bound, &declaration);
        if let Some(project) = place.project {
            self.guidance_roots.push(project);
        }
        if place.from_project {
            self.project_names.insert(declaration.name.clone());
        }
        admitted.push(declaration);
    }

    fn add(
        &mut self,
        tools: &mut BTreeMap<String, Export>,
        worker: Worker,
        bound: Bound,
        decl: &Manifest,
    ) {
        let index = self.workers.len();
        let loose = worker.discovered;
        let worker = Arc::new(worker);
        self.workers.push(worker.clone());
        self.add_providers(index, &bound, decl);
        self.add_commands(&worker, &bound, decl);
        let grouped = !decl.groups.is_empty();
        let alias = decl.alias.as_ref().unwrap_or(&decl.name);
        for (group, tool) in decl.all_tools() {
            let id = &tool.id;
            let target = group.map_or_else(|| id.clone(), |group| format!("{group}.{id}"));
            let public = if loose {
                target.clone()
            } else if grouped {
                format!("{}.{}", group.unwrap_or(alias), id)
            } else {
                format!("{alias}/{id}")
            };
            let public = public.replace('-', "_");
            if crate::host::callbacks::reserved(&public)
                || tools
                    .keys()
                    .any(|name| crate::host::callbacks::same_binding(name, &public))
            {
                continue;
            }
            let binding = declared_binding(loose, group, tool);
            tools.entry(public).or_insert_with(|| Export {
                worker: index,
                target,
                declaration: tool.clone(),
                binding,
            });
        }
        self.hooks.extend(declared_hooks(decl, &bound, index));
        let context = decl.context.is_some() && bound.bound.iter().any(|id| id == "context");
        if let Some(text) = extension_prompt(decl, context) {
            self.prompts.push(Prompt {
                worker: context.then_some(index),
                text,
            });
        }
    }

    pub(in crate::host) fn names(&self) -> impl Iterator<Item = &String> {
        self.tools.keys()
    }

    pub(in crate::host) fn declarations(&self) -> impl Iterator<Item = ToolBinding> + '_ {
        self.tools.iter().map(|(name, export)| {
            let row = &export.declaration;
            let mut contract = binding_contract(name, row, export.binding.is_some());
            if self.project_language(name).is_some() {
                project_parameters(&mut contract);
            }
            ToolBinding {
                tool: export.binding.clone().unwrap_or_else(|| name.clone()),
                contract,
                summary: row.doc.clone(),
                public_contract: public_contract(row),
            }
        })
    }

    pub(in crate::host) fn add_project_guide(
        &self,
        runtime: Option<&vis_engine::prompt::ProjectGuide>,
        prompts: &mut [vis_engine::prompt::Extension],
    ) {
        let Some(row) = prompts
            .iter_mut()
            .find(|p| p.name == "vis-lang" && p.builtin)
        else {
            return;
        };
        let tools = self.declarations().filter_map(|tool| {
            let language = self.project_language(&tool.tool)?;
            (!self.export(&tool.tool)?.declaration.hidden).then_some((language, tool))
        });
        row.common
            .get_or_insert_default()
            .push_str(&project_guide(runtime, tools));
    }

    pub(in crate::host) fn description(
        &self,
        text: &mut String,
        runtime: Option<&vis_engine::prompt::ProjectGuide>,
    ) {
        use std::fmt::Write as _;
        for tool in self.declarations().filter(|tool| {
            self.export(&tool.tool)
                .is_none_or(|export| !export.declaration.hidden)
        }) {
            if self.project_language(&tool.tool).is_some() {
                continue;
            }
            let _ = write!(
                text,
                "\n\nCall {} in a session block",
                extension_name(&tool.tool, runtime)
            );
            if runtime.is_none() && tool.tool.contains(['.', '/']) {
                let _ = write!(
                    text,
                    " ({} in a runtime without namespaces)",
                    tool.tool.replace(['.', '/'], "_")
                );
            }
            let _ = write!(
                text,
                ". {}\nParameters: {}",
                tool.summary,
                tool.contract.get("parameters").unwrap_or(&Value::Null)
            );
        }
    }

    /// True when a package declared a hook for the operation `op`.
    pub(in crate::host) fn has_op_hooks(&self, op: &str) -> bool {
        self.hooks.iter().any(|hook| hook.covers(op))
    }

    /// True when a `before` hook can refuse the operation `op`.
    pub(in crate::host) fn guards(&self, op: &str) -> bool {
        self.hooks
            .iter()
            .any(|hook| hook.is_before && hook.covers(op))
    }

    /// Run each `before` hook of `op` in order with the hook payload of the
    /// extension host contract. The first `block` decision refuses the operation
    /// with its reason. A hook that fails or times out does not stop the operation.
    pub(in crate::host) async fn before_op(&self, op: &str, payload: &Object) -> Option<String> {
        for hook in self.hooks.iter().filter(|h| h.is_before && h.covers(op)) {
            let Some(reply) = self.call_hook(hook, payload.clone()).await else {
                continue;
            };
            if let Some(refusal) = hook_refusal(&reply) {
                return Some(refusal);
            }
        }
        None
    }

    /// Run each `after` hook of `op`. An `is_async` hook runs in the background,
    /// so the result does not wait for it, but it holds the workers until it ends.
    pub(in crate::host) async fn after_op(self: &Arc<Self>, op: &str, payload: &Object) {
        for hook in self.hooks.iter().filter(|h| !h.is_before && h.covers(op)) {
            let call = self.call_hook(hook, payload.clone());
            if hook.is_async {
                let hold = self.hold();
                detach(async move {
                    let _hold = hold;
                    call.await
                });
            } else {
                call.await;
            }
        }
    }

    fn call_hook(
        &self,
        hook: &OpHook,
        payload: Object,
    ) -> impl Future<Output = Option<Value>> + 'static {
        let worker = self.workers.get(hook.worker).cloned();
        let target = hook.target.clone();
        let session = self.session.clone().unwrap_or_default();
        let call = views::callback(target.clone(), &session, payload);
        async move {
            let (worker, call) = (worker?, call?);
            // The worker gets the same budget. Its own short default ended the
            // lane after 5 seconds, and each later hook of the turn then failed.
            let reply = tokio::time::timeout(
                Duration::from_secs(HOOK_SECONDS + 1),
                worker.peer.timed_call(call, HOOK_SECONDS * 1000),
            )
            .await;
            match reply {
                Ok(Ok(value)) => Some(value),
                Ok(Err(fault)) => hook_failed(&session, &worker.owner, &target, &fault.message),
                Err(_) => hook_failed(&session, &worker.owner, &target, "The hook timed out."),
            }
        }
    }

    pub(in crate::host) fn static_prompts(&self) -> Vec<vis_engine::prompt::Extension> {
        project_prompts(self.prompts.iter().map(|row| row.text.clone()))
    }

    pub(in crate::host) async fn prompts(
        &self,
        facts: &vis_gateway_core::store::SessionFacts,
        child: bool,
    ) -> Vec<vis_engine::prompt::Extension> {
        let mut prompts: Vec<_> = self.prompts.iter().map(|row| row.text.clone()).collect();
        let workers: Vec<_> = self
            .prompts
            .iter()
            .zip(&mut prompts)
            .filter_map(|(row, text)| {
                callback_slot(text, child)?;
                row.worker
            })
            .collect();
        let mut replies = self
            .facts_callbacks(&workers, facts, "context")
            .await
            .into_iter();
        let mut result = Vec::new();
        for (row, mut text) in self.prompts.iter().zip(prompts) {
            if row.worker.is_some()
                && let Some(slot) = callback_slot(&mut text, child)
            {
                let context = replies.next().flatten();
                let owner = row.worker.and_then(|worker| self.workers.get(worker));
                if let Some(added) = context_text(context, owner.map(|w| w.owner.as_str())) {
                    let fixed = slot.get_or_insert_default();
                    if !fixed.is_empty() {
                        fixed.push_str("\n\n");
                    }
                    fixed.push_str(&added);
                }
                if slot.as_deref().is_none_or(str::is_empty) {
                    continue;
                }
            }
            result.push(text);
        }
        project_prompts(result)
    }

    async fn facts_callbacks(
        &self,
        workers: &[usize],
        facts: &vis_gateway_core::store::SessionFacts,
        target: &str,
    ) -> Vec<Option<Value>> {
        if workers.is_empty() {
            return Vec::new();
        }
        let root = facts
            .root
            .as_ref()
            .map(PathBuf::from)
            .or_else(|| env::current_dir().ok());
        let (Some(root), Some(session)) = (root.as_deref().and_then(Path::to_str), &self.session)
        else {
            return vec![None; workers.len()];
        };
        // All three path keys are required by callback_environment.
        let arguments = Object::from_iter([
            ("cwd".into(), json!(root)),
            ("session_root".into(), json!(root)),
            ("project_root".into(), json!(root)),
            ("session_id".into(), json!(session)),
            ("channel".into(), json!(facts.session.channel)),
        ]);
        let calls = workers
            .iter()
            .zip(std::iter::repeat_n(arguments, workers.len()))
            .map(|(&worker, arguments)| {
                let live = self.workers.get(worker);
                let key = live.map_or(0, |worker| worker.peer.process_key());
                (key, async move {
                    let live = live?;
                    let id = crate::server::NativeRandom.uuid()?;
                    live.peer
                        .request(Frame::Call(Call {
                            package: None,
                            call: CallId(id),
                            target: target.into(),
                            kind: CallKind::Callback,
                            arguments,
                            context: vis_engine::context::SessionContext::extension(session),
                        }))
                        .await
                        .ok()
                })
            });
        callback_batch(calls, CALLBACK_BUDGET).await
    }

    fn export(&self, name: &str) -> Option<&Export> {
        self.tools.get(name).or_else(|| {
            self.tools
                .values()
                .find(|export| export.binding.as_deref() == Some(name))
        })
    }

    pub(in crate::host) fn project_language(&self, name: &str) -> Option<&str> {
        let worker = self.workers.get(self.export(name)?.worker)?;
        if worker.discovered {
            return None;
        }
        worker
            .owner
            .strip_prefix("vis-lang-")
            .filter(|lang| !lang.is_empty())
    }

    pub(in crate::host) fn contains(&self, name: &str) -> bool {
        self.export(name).is_some()
    }

    /// The time limit that a call of this tool sets itself, or `None` for a tool without one.
    pub(in crate::host) fn own_timeout(
        &self,
        name: &str,
        args: &HostArguments,
    ) -> Option<Duration> {
        let parameters = &self.export(name)?.declaration.parameters;
        parameters
            .iter()
            .any(|row| nested::LIMITS.contains(&row.name.as_str()))
            .then(|| arguments(parameters, args.clone()))
            .flatten()
            .and_then(|input| nested::own_timeout(&input))
    }

    pub(in crate::host) async fn call(
        &self,
        name: &str,
        args: HostArguments,
    ) -> Result<Value, vis_gateway_core::ApiError> {
        self.call_within(name, args, nested::BASE).await
    }

    async fn call_within(
        &self,
        name: &str,
        args: HostArguments,
        base: Duration,
    ) -> Result<Value, vis_gateway_core::ApiError> {
        use vis_gateway_core::ApiError;
        let unavailable = || {
            ApiError::new(
                404,
                "extension-tool-unavailable",
                "This extension tool is not available.",
            )
        };
        let export = self.export(name).ok_or_else(unavailable)?;
        nested::invoke(
            self.workers.get(export.worker).ok_or_else(unavailable)?,
            export,
            args,
            nested::Scope {
                session: self.session.as_deref(),
                active: &self.active,
                chains: &self.chains,
                base,
            },
            Vec::new(),
        )
        .await
    }
}

/// The most text that one context callback can add to the prompt.
const CONTEXT_BYTES: usize = 16 * 1024;

/// The text of a context reply. Null or empty adds nothing; any other value is refused.
fn context_text(reply: Option<Value>, owner: Option<&str>) -> Option<String> {
    let owner = owner.unwrap_or("extension");
    match reply? {
        Value::String(text) if text.len() > CONTEXT_BYTES => {
            glog!("{owner}: context returned more than 16 KiB of text; it is left out.");
            None
        }
        Value::String(text) => (!text.trim().is_empty()).then_some(text),
        Value::Null => None,
        _ => {
            glog!("{owner}: context must return text or null; the value is left out.");
            None
        }
    }
}

// Schema order can put a required argument after a default, as in py.repl_refresh.
fn project_parameters(contract: &mut Object) {
    if let Some(params) = contract.get_mut("parameters").and_then(Value::as_array_mut) {
        for param in params.iter_mut().filter_map(Value::as_object_mut) {
            param.insert("kind".into(), "keyword_only".into());
        }
    }
}

fn argument_label(p: Parameter) -> String {
    let has = |kind| p.kinds.has(kind);
    let mut label = p.name;
    if has(Kind::Array) {
        label.push_str(if has(Kind::String) { "+" } else { "[]" });
    } else if has(Kind::Boolean) {
        let is_on = p.default == Some(Value::Bool(true));
        label.push_str(if is_on { "=true" } else { "~" });
    } else if has(Kind::Integer) {
        label.push('#');
    } else if has(Kind::Number) && label != "timeout" {
        label.push_str(":number");
    }
    let default = match p.default {
        Some(Value::Number(number)) => number.to_string(),
        Some(Value::String(text)) => text,
        _ => String::new(),
    };
    if !default.is_empty() {
        label.push('=');
        label.push_str(&default);
    }
    if p.required {
        label.push('!');
    }
    label
}

fn extension_name(name: &str, runtime: Option<&vis_engine::prompt::ProjectGuide>) -> String {
    runtime.map_or_else(
        || name.to_owned(),
        |g| name.replace(['.', '/'], &g.separator),
    )
}

/// The methods by language prefix and arguments, in the order of the methods.
/// Group equal signatures only. A partial selection must never imply extra calls.
fn signature_groups(
    signatures: BTreeMap<(String, Vec<String>), BTreeSet<String>>,
    languages: usize,
    shared: bool,
) -> Vec<((String, String), Vec<String>)> {
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for ((method, mut args), aliases) in signatures {
        if shared {
            args.retain(|a| a != "cwd");
        }
        let prefix = if aliases.len() == languages && languages > 1 {
            "*".to_owned()
        } else {
            aliases.into_iter().collect::<Vec<_>>().join(",")
        };
        groups
            .entry((prefix, args.join(" ")))
            .or_default()
            .push(method);
    }
    let mut groups = groups.into_iter().collect::<Vec<_>>();
    groups.sort_by(|a, b| a.1.cmp(&b.1));
    groups
}

fn project_guide<'a>(
    runtime: Option<&vis_engine::prompt::ProjectGuide>,
    tools: impl Iterator<Item = (&'a str, ToolBinding)>,
) -> String {
    use std::fmt::Write as _;
    let sep = runtime.map_or(".", |g| g.separator.as_str());
    let mut languages = BTreeMap::new();
    let mut methods = BTreeSet::new();
    let mut signatures = BTreeMap::<_, BTreeSet<_>>::new();
    let mut exceptions = Vec::new();
    let mut checks = Vec::new();
    let mut example = None;
    let mut count = 0_usize;
    for (language, tool) in tools {
        let Some((alias, method)) = tool.tool.split_once(['.', '/']) else {
            continue;
        };
        languages.insert(alias.to_owned(), language);
        methods.insert(method.to_owned());
        let params = tool.contract.get("parameters");
        let params = params.and_then(|rows| Vec::<Parameter>::deserialize(rows).ok());
        let params = params.unwrap_or_default().into_iter();
        let mut params: Vec<_> = params.map(argument_label).collect();
        // Named arguments have no order. Keep required fields first.
        params.sort_by_key(|field| (!field.ends_with('!'), field.clone()));
        let name = format!("{alias}{sep}{method}");
        // A model looks for the tool of each command that a project rule names.
        if matches!(method, "check" | "run_tests" | "format")
            && let Some(line) = tool.summary.lines().next().filter(|line| !line.is_empty())
        {
            checks.push(format!("\n{name}: {line}"));
        }
        if !params.iter().any(|p| p == "cwd") {
            exceptions.push(name);
        } else if method == "repl_status" && params.len() == 1 && example.is_none() {
            example = Some(name);
        }
        signatures
            .entry((method.to_owned(), params))
            .or_default()
            .insert(alias.to_owned());
        count += 1;
    }
    if count == 0 {
        return String::new();
    }
    let mut text = String::new();
    for (name, language) in &languages {
        let _ = write!(text, " {name}={language}");
    }
    text.push_str(". * all.\n");
    if let Some(g) = runtime {
        if let Some(name) = example {
            let _ = write!(text, "{} ", g.example.replace("{name}", &name));
        }
        text.push_str(&g.usage);
    }
    text.push_str("\nOptional text. ! required, + text/list, [] list, ~ bool=false, # int. Timeouts numeric seconds except _ms.");
    let shared = exceptions.len() < count.div_ceil(2);
    if shared {
        text.push_str(" cwd everywhere");
        if !exceptions.is_empty() {
            let _ = write!(text, " except {}", exceptions.join(","));
        }
        text.push('.');
    }
    if methods.contains("format") {
        text.push_str(" Format: paths or source.");
    }
    for ((prefix, args), names) in signature_groups(signatures, languages.len(), shared) {
        let _ = write!(text, "\n{prefix}{sep}{}", names.join(","));
        if !args.is_empty() {
            let _ = write!(text, " {args}");
        }
    }
    checks.sort();
    text.extend(checks);
    if languages.contains_key("rs") && methods.contains("workspace") {
        text.push_str("\nRust workspace→package,test_paths.");
    }
    if methods.iter().any(|m| m.starts_with("repl_")) {
        text.push_str("\nREPL persists per project/language until stop/restart.");
    }
    for (method, keys) in [
        ("check", "is_clean diagnostics"),
        ("run_tests", "is_passed failures"),
        ("format", "changed/source"),
        ("repl_eval", "value output"),
        ("repl_status", "state"),
    ] {
        if methods.contains(method) {
            let _ = write!(text, "\n{method}→{keys}");
        }
    }
    text
}

/// Keep dynamic per-worker context together with the shared language guide.
fn project_prompts(
    rows: impl IntoIterator<Item = vis_engine::prompt::Extension>,
) -> Vec<vis_engine::prompt::Extension> {
    let mut result = Vec::new();
    let mut project: Option<vis_engine::prompt::Extension> = None;
    for mut row in rows {
        if !built_in::reserved(&row.name) {
            result.push(row);
            continue;
        }
        if let Some(shared) = &mut project {
            if let Some(context) = row
                .common
                .as_deref()
                .and_then(|text| text.strip_prefix(vis_lang::PROMPT))
            {
                shared.common.get_or_insert_default().push_str(context);
            }
        } else {
            row.name = "vis-lang".into();
            row.alias = None;
            row.builtin = true;
            project = Some(row);
        }
    }
    result.extend(project);
    result
}

/// The prompt of one extension: the fixed manifest text, and a slot for its context.
fn extension_prompt(decl: &Manifest, context: bool) -> Option<vis_engine::prompt::Extension> {
    let text = decl.prompt.clone().unwrap_or_default();
    if text.is_empty() && !context {
        return None;
    }
    let mut prompt = vis_engine::prompt::Extension {
        name: decl.name.clone(),
        alias: decl.alias.clone(),
        builtin: false,
        common: None,
        leader: None,
        subagent: None,
    };
    *match decl.prompt_audience {
        Some(Audience::Leader) => &mut prompt.leader,
        Some(Audience::Subagent) => &mut prompt.subagent,
        Some(Audience::All) | None => &mut prompt.common,
    } = Some(text);
    Some(prompt)
}

fn arguments(parameters: &[Parameter], args: HostArguments) -> Option<Object> {
    let mut input = args.kwargs.unwrap_or_default();
    if args.args.len() > parameters.len() {
        return None;
    }
    for (value, param) in args.args.into_iter().zip(parameters) {
        if input.insert(param.name.clone(), value).is_some() {
            return None;
        }
    }
    let mut out = Object::new();
    for param in parameters {
        let mut value = input.remove(&param.name);
        for alias in &param.aliases {
            if let Some(aliased) = input.remove(alias)
                && value.replace(aliased).is_some()
            {
                return None;
            }
        }
        if let Some(value) = value.or_else(|| param.default.clone()) {
            if !param.kinds.accept(&value) {
                return None;
            }
            out.insert(param.name.clone(), value);
        } else if param.required {
            return None;
        }
    }
    input.is_empty().then_some(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use manifest::declared;

    fn tool(json: Value) -> Whole<Tool> {
        serde_json::from_value(json).unwrap()
    }

    use std::sync::atomic::Ordering;

    #[cfg(unix)]
    #[tokio::test]
    async fn no_package_runs_when_the_project_relaxes_the_jail() {
        let dir = std::env::temp_dir().join(format!("vis-jail-mode-{}", std::process::id()));
        let (home, root) = (dir.join("home"), dir.join("project"));
        std::fs::create_dir_all(&home).unwrap();
        std::fs::create_dir_all(&root).unwrap();
        std::fs::write(home.join("config.yml"), "jail:\n  enabled: true\n").unwrap();
        let mode = async |project: &str| {
            std::fs::write(root.join("vis.yml"), project).unwrap();
            jail_mode(&home, Some(&root), ConfigSources::default()).await
        };
        let kept = mode("jail:\n  keychain: false\n").await;
        assert!(matches!(kept, Ok(JailMode::On(_))));
        for (project, reason) in [
            ("jail:\n  enabled: false\n", "host"),
            ("jail: true\n", "vis.yml"),
        ] {
            let error = mode(project).await.err().unwrap().to_string();
            assert!(error.contains(reason), "{error}");
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn project_parameters_allow_required_fields_after_defaults() {
        let row = json!({"id":"repl_refresh","parameters":[{"name":"cwd","required":false},{"name":"modules","required":true}]});
        let row = Whole::deserialize(row).unwrap();
        let mut contract = binding_contract("py.repl_refresh", &row, false);
        project_parameters(&mut contract);
        assert_eq!(contract["parameters"][0]["kind"], "keyword_only");
        assert_eq!(contract["parameters"][1]["kind"], "keyword_only");
        assert_eq!(contract["parameters"][1]["required"], true);
    }

    #[test]
    fn signature_groups_preserve_types_and_partial_language_availability() {
        use vis_guest::runtime::services::binding;
        let mut row = binding("py.check", &[], &[], "Run Ruff and Pyright.\n\nDetails.");
        row.contract.insert("parameters".into(),json!([{"name":"paths","type":["string","array"]},{"name":"dry","type":"boolean","default":false}]));
        let mut other = row.clone();
        other.tool = "clj.check".to_owned();
        other.contract["parameters"]
            .as_array_mut()
            .unwrap()
            .reverse();
        let text = project_guide(
            None,
            [
                ("python", row),
                ("clojure", other),
                ("rust", binding("rs.workspace", &[], &[], "")),
            ]
            .into_iter(),
        );
        assert!(text.contains("clj,py.check dry~ paths+"));
        assert!(!text.contains("*.check"));
        assert!(text.contains("\npy.check: Run Ruff and Pyright.") && !text.contains("Details."));
        assert!(!text.contains("repl_status"));
        assert!(project_guide(None, std::iter::empty()).is_empty());
    }

    #[test]
    fn project_signatures_follow_the_runtime_and_declared_parameters() {
        use vis_guest::runtime::services::binding;
        let guide = |runtime| {
            project_guide(
                runtime,
                [
                    ("python", binding("py.repl_status", &[], &["cwd"], "")),
                    ("rust", binding("rs.repl_status", &[], &["cwd"], "")),
                    ("python", binding("py.run_tests", &["path"], &["extra"], "")),
                    ("rust", binding("rs.workspace", &[], &[], "")),
                ]
                .into_iter(),
            )
        };
        let unknown = guide(None);
        assert!(!unknown.contains("await"));
        assert!(unknown.contains("py.run_tests path! extra"));
        let syntax = vis_engine::prompt::ProjectGuide {
            separator: "::".into(),
            example: "run {name} here".into(),
            usage: "Run a task.".into(),
        };
        assert_eq!(
            extension_name("images.render", Some(&syntax)),
            "images::render"
        );
        assert_eq!(
            extension_name("images/render", Some(&syntax)),
            "images::render"
        );
        assert_eq!(extension_name("images.render", None), "images.render");
        let toy = guide(Some(&syntax));
        assert!(toy.contains("*::repl_status cwd"));
        assert!(toy.contains("py::run_tests path! extra"));
        assert!(toy.contains("rs::workspace"));
        assert!(toy.contains("run py::repl_status here"));
        assert!(toy.contains("Run a task."));
        assert!(!toy.contains("await"));
    }

    #[test]
    fn project_prompts_keep_one_guide_and_each_live_context() {
        let prompt = |name: &str, body: &str| {
            let row = Declaration::read(json!({"name":name, "prompt":body}));
            extension_prompt(&row.unwrap(), false).unwrap()
        };
        let shared = vis_lang::PROMPT;
        let prompts = project_prompts([
            prompt("vis-lang-clojure", shared),
            prompt("vis-lang-python", &format!("{shared}\n\nPython ready")),
            prompt("other", "Other guide"),
            prompt("vis-lang-rust", &format!("{shared}\n\nRust ready")),
            prompt("vis-lang-javascript", shared),
        ]);
        assert_eq!(prompts.len(), 2);
        assert_eq!(prompts[0].common.as_deref(), Some("Other guide"));
        assert!(prompts[1].alias.is_none());
        assert_eq!(
            prompts[1].common,
            Some(format!("{shared}\n\nPython ready\n\nRust ready"))
        );
    }

    #[tokio::test]
    async fn overflowing_callback_deadline_expires_each_call() {
        let calls = (0..2).map(|key| (key, async move { Some(key) }));
        assert_eq!(callback_batch(calls, Duration::MAX).await, [None, None]);
    }

    #[tokio::test]
    async fn shared_process_callbacks_wait_without_blocking_other_processes() {
        let ready = tokio::sync::Notify::new();
        let next = std::sync::atomic::AtomicUsize::new(0);
        let calls = (0..10).map(|index| {
            let (ready, next) = (&ready, &next);
            let other = index == 8;
            (usize::from(other), async move {
                if other {
                    ready.notify_one();
                } else {
                    if index == 0 {
                        ready.notified().await;
                    }
                    assert_eq!(next.load(Ordering::SeqCst), index.min(8));
                    next.fetch_add(1, Ordering::SeqCst);
                }
                Some(index)
            })
        });
        let replies = callback_batch(calls, CALLBACK_BUDGET).await;
        assert_eq!(replies, (0..10).map(Some).collect::<Vec<_>>());
    }

    #[tokio::test]
    async fn slow_callback_leaves_completed_results_in_owner_order() {
        let ready = tokio::sync::Notify::new();
        let calls = (0..12).map(|index| {
            let ready = &ready;
            (index, async move {
                match index {
                    0 => std::future::pending::<()>().await,
                    1 => ready.notified().await,
                    11 => ready.notify_one(),
                    _ => {}
                }
                Some(index)
            })
        });
        let replies = callback_batch(calls, Duration::from_millis(100)).await;
        assert_eq!(replies[0], None);
        assert_eq!(replies[1..], (1..12).map(Some).collect::<Vec<_>>());
    }

    #[tokio::test]
    async fn worker_starts_overlap_and_keep_their_order() {
        // User report: each new session waited about 3.5 seconds while its seven
        // extension workers started one after another.
        let (tx, rx) = tokio::sync::oneshot::channel::<()>();
        let first: vis_gateway_core::ports::BoxFuture<'_, u8> = Box::pin(async move {
            rx.await.ok();
            1
        });
        let second: vis_gateway_core::ports::BoxFuture<'_, u8> = Box::pin(async move {
            tx.send(()).ok();
            2
        });
        let started = tokio::time::timeout(
            std::time::Duration::from_secs(5),
            join_all(vec![first, second]),
        )
        .await
        .expect("the first start waits for the second");
        assert_eq!(started, [1, 2]);
    }

    #[test]
    fn a_worker_without_an_exec_root_reads_its_programs() {
        // CI report: on Linux, "The reviewed worker executable changed" stopped
        // each jailed installed package with an approved program.
        let programs = BTreeMap::from([("sh".to_owned(), PathBuf::from("/usr/bin/dash"))]);
        let mut profile = vis_policy::Profile::default();
        grant_programs(&mut profile, &programs);
        assert!(profile.exec_files.is_empty());
        assert!(profile.read_only.contains(&PathBuf::from("/usr/bin/dash")));
        profile.exec_root = Some(PathBuf::from("/runtime"));
        grant_programs(&mut profile, &programs);
        assert_eq!(profile.exec_files, [PathBuf::from("/usr/bin/dash")]);
    }

    #[test]
    fn a_package_from_another_runtime_version_names_the_repair() {
        // User report: each installed package said only "No such file or directory".
        let error = approval_gap(io::Error::from(ErrorKind::NotFound), "rt-test");
        assert!(
            error
                .to_string()
                .contains("vis-agent extension sync --trust"),
            "{error}"
        );
        let other = approval_gap(io::Error::other("Bad receipt."), "rt-test");
        assert_eq!(other.to_string(), "Bad receipt.");
    }

    #[test]
    fn a_package_dispatches_each_bound_operation_hook() {
        // User report: the vis-review hook never ran after a py3 block.
        let decl = Declaration::read(json!({"hooks":[
            {"id":"after_step","handler":"after_step","phase":"after","ops":["py3"],"is_async":true},
            {"id":"before_block","handler":"before_block","phase":"before","ops":["py*"]},
            {"id":"unbound","handler":"unbound","phase":"before","ops":["py3"]}
        ]}))
        .unwrap();
        let bound = Bound {
            bound: vec!["hooks/after_step".into(), "hooks/before_block".into()],
            grants: None,
        };
        let hooks = declared_hooks(&decl, &bound, 3);
        let rows: Vec<_> = hooks
            .iter()
            .map(|h| {
                (
                    h.target.as_str(),
                    h.is_before,
                    h.is_async,
                    h.worker,
                    h.covers("py3"),
                )
            })
            .collect();
        assert_eq!(
            rows,
            [
                ("hooks/after_step", false, true, 3, true),
                ("hooks/before_block", true, false, 3, true)
            ]
        );
        assert!(!hooks[0].covers("bash"));
        let extensions = Extensions {
            hooks,
            ..Extensions::default()
        };
        assert!(extensions.has_op_hooks("py3"));
        assert!(!extensions.has_op_hooks("bash"));
    }

    #[tokio::test]
    async fn a_hook_gets_the_hook_budget_and_not_the_short_request_deadline() {
        // User report: "hooks/before_block failed: The runtime worker did not reply
        // before its deadline", then "The runtime worker stopped" for each later block.
        struct Slow(Arc<vis_codec::lock::Lock<Option<u64>>>);
        impl RuntimeWorker for Slow {
            fn abort(&self) {}
            fn request(&self, _op: Frame) -> vis_guest::runtime::RuntimeFuture<'_, Value> {
                Box::pin(async {
                    Err(vis_guest::runtime::Fault {
                        code: "runtime-timeout".into(),
                        message: "5 s".into(),
                        data: None,
                    })
                })
            }
            fn timed_call(
                &self,
                _call: Call,
                timeout_ms: u64,
            ) -> vis_guest::runtime::RuntimeFuture<'_, Value> {
                self.0.set(Some(timeout_ms));
                Box::pin(async { Ok(json!({"marker":"block","reason":"Checked."})) })
            }
        }
        let budget = Arc::new(vis_codec::lock::Lock::new(None));
        let decl = declared(
            json!({"hooks":[{"id":"before_block","handler":"before_block",
            "phase":"before","ops":["py3"]}]}),
        );
        let bound = Bound {
            bound: vec!["hooks/before_block".into()],
            grants: None,
        };
        let mut extensions = Extensions::default();
        extensions.add(
            &mut BTreeMap::new(),
            Worker {
                peer: services::WorkerPeer::new(Box::new(Slow(budget.clone())), String::new()),
                discovered: false,
                owner: "slow".into(),
                views: None,
                provider: Default::default(),
                activity: services::activity::Activity::new(
                    Default::default(),
                    Default::default(),
                    String::new(),
                ),
                shells: None,
            },
            bound,
            &decl,
        );
        let refusal = extensions.before_op("py3", &Object::new()).await;
        assert_eq!(refusal.as_deref(), Some("Checked."));
        assert_eq!(budget.get(), Some(HOOK_SECONDS * 1000));
    }

    #[test]
    fn a_block_decision_refuses_the_operation() {
        let block = json!({"marker":"block","reason":"No writes.","hint":"Use a patch."});
        vis_testkit::assert_schema("gateway", "hook_block", &block);
        assert_eq!(
            hook_refusal(&block).as_deref(),
            Some("No writes.\nUse a patch.")
        );
        assert_eq!(hook_refusal(&json!(null)), None);
        assert_eq!(hook_refusal(&json!({"marker":"env","env":{}})), None);
        // A reason of a wrong type still refuses.
        assert!(hook_refusal(&json!({"marker":"block","reason":5})).is_some());
    }

    #[cfg(unix)]
    #[test]
    fn a_session_root_whose_vis_folder_is_the_home_loads_each_extension_once() {
        let root = env::temp_dir().join(format!("vis-scope-{}", std::process::id()));
        let home = root.join("home");
        let session_root = root.join("project");
        std::fs::create_dir_all(home.join("extensions")).unwrap();
        std::fs::create_dir_all(&session_root).unwrap();
        std::os::unix::fs::symlink(&home, session_root.join(".vis")).unwrap();
        let scopes: Vec<_> = layers(&home, &root, Some(&session_root))
            .map(|(layer, _)| layer)
            .collect();
        std::fs::remove_dir_all(&root).unwrap();
        if env::var_os("VIS_EXTENSIONS_DIR").is_none() {
            assert_eq!(scopes, [PackageLayer::Global]);
        }
    }

    #[test]
    fn a_package_layer_keeps_its_text() {
        for layer in [PackageLayer::Global, PackageLayer::Project] {
            assert_eq!(json!(layer), json!(layer.as_str()));
        }
        assert_eq!(
            json!([PackageLayer::Global, PackageLayer::Project]),
            json!(["global", "project"])
        );
    }

    // A grant whose parent is missing must not stop jailed extension commands.
    #[test]
    fn an_extension_shell_gets_the_declared_grants_without_the_session_root() {
        let base = std::env::temp_dir().join(format!("vis-ext-shell-{}", std::process::id()));
        let (user, jdk) = (base.join("u"), base.join("jdk"));
        fs::create_dir_all(&user).unwrap();
        fs::create_dir_all(&jdk).unwrap();
        let declaration = declared(json!({"permissions":{"files":[
            {"path":"~/cache","mode":"read_write","reason":"Cache."},
            {"path":"~/Library/UserSite","mode":"read_write","reason":"User site."},
            {"path":jdk,"mode":"read","reason":"Toolchain."},
            {"path":"${root}","mode":"read_write","reason":"Edit files."}
        ]}}));
        let shell = extension_shell("pack", &declaration, &user, Path::new("/tmp/w"));
        let _ = fs::remove_dir_all(&base);
        assert_eq!(shell.name, "pack");
        assert_eq!(shell.read, [jdk.to_string_lossy()]);
        assert_eq!(shell.read_write, [user.join("cache").to_string_lossy()]);
        assert_eq!(shell.scratch, "/tmp/w");
    }

    #[test]
    fn a_loose_group_tool_binds_its_declared_signature_by_group_and_id() {
        let parameter = json!({"name":"limit","kind":"positional_only","required":false,
            "has_default":true,"default_is_none":false,"default_source":"10",
            "type":{"kind":"scalar","name":"int"}});
        let contract = json!({"version":1,"name":"search.pages","tag":"observation",
            "description":"Read pages.","signature":"(limit=10, /)","parameters":[parameter]});
        let tool = tool(json!({"id":"pages","doc":"Read pages.",
            "parameters":[{"name":"limit","required":false}],"result":true,"contract":contract}));
        let binding = declared_binding(true, Some("search"), &tool);
        assert_eq!(binding.as_deref(), Some("search/pages"));
        assert_eq!(
            declared_binding(true, None, &tool).as_deref(),
            Some("pages")
        );
        assert_eq!(declared_binding(false, Some("search"), &tool), None);
        let plain: Whole<Tool> =
            serde_json::from_value(json!({"id":"pages","parameters":[]})).unwrap();
        assert_eq!(declared_binding(true, Some("search"), &plain), None);
        assert_eq!(
            Value::Object(binding_contract("search/pages", &tool, true)),
            json!({"declared_signature":true,"parameters":[{"name":"limit","required":false,
                "kind":"positional_only","has_default":true,"default_is_none":false}]})
        );
        assert_eq!(
            Value::Object(binding_contract("pages", &tool, false)),
            json!({"parameters":[{"name":"limit","required":false}]})
        );
        assert_eq!(
            Value::Object(binding_contract("py.format", &tool, false)),
            json!({"parameters":[{"name":"limit","required":false}],
                "path":["py","format"]})
        );
    }

    #[test]
    fn a_declared_callable_contract_keeps_its_return_type() {
        let returns = json!({"kind":"record","name":"Pages","sequence_field":"items",
            "fields":[{"name":"items","required":true,"has_default":false,"default_is_none":false,
                "type":{"kind":"generic","name":"list","arguments":[{"kind":"scalar","name":"str"}]}}]});
        let contract = json!({"version":1,"name":"pages","tag":"observation",
            "description":"Read pages.","signature":"()","parameters":[],"returns":returns});
        let tool = tool(
            json!({"id":"pages","doc":"Read pages.","parameters":[],"result":true,
            "contract":contract}),
        );
        let public = Value::Object(public_contract(&tool).unwrap());
        assert_eq!(public["returns"], returns);
        assert_eq!(public.get("name"), None);
        assert_eq!(public.get("signature"), None);
        assert_eq!(public["tag"], "observation");
    }

    #[tokio::test]
    async fn extension_hello_reads_the_runtime_settings_of_its_scope() {
        let home = std::env::temp_dir().join(format!("vis-hello-{}", std::process::id()));
        let root = home.join("project");
        fs::create_dir_all(&root).unwrap();
        fs::write(
            home.join("config.yml"),
            "runtime_settings:\n  fixture:\n    strict: true\n    token: secret\n",
        )
        .unwrap();
        fs::write(
            root.join("vis.yml"),
            "runtime_settings:\n  fixture:\n    strict: false\n    fast: true\n",
        )
        .unwrap();
        let both = ConfigSources {
            global: true,
            project: true,
        };
        let limits = hello_settings(&home, Some(&root), both, "fixture").await;
        let global = hello_settings(
            &home,
            None,
            ConfigSources {
                global: true,
                project: false,
            },
            "fixture",
        )
        .await;
        let other = hello_settings(&home, Some(&root), both, "other").await;
        fs::remove_dir_all(&home).unwrap();
        assert_eq!(
            Value::Object(limits),
            json!({"settings":{"strict":false,"fast":true}})
        );
        assert_eq!(Value::Object(global), json!({"settings":{"strict":true}}));
        assert!(other.is_empty());
    }

    #[test]
    fn an_alias_with_only_hidden_tools_is_not_advertised() {
        let mut row = json!({"alias":"fixture"});
        let shown = |row: &Value| {
            let declaration = declared(row.clone());
            Extensions::advertised_alias(&declaration).map(str::to_owned)
        };
        assert_eq!(shown(&row).as_deref(), Some("fixture"));
        row["groups"] = json!([{"methods":[{"id":"private","hidden":true}]}]);
        assert_eq!(shown(&row), None);
        row["tools"] = json!([{"id":"public","hidden":false}]);
        assert_eq!(shown(&row).as_deref(), Some("fixture"));
    }

    #[test]
    fn context_only_runs_for_its_audience() {
        for audience in ["all", "leader", "subagent"] {
            let declared = declared(json!({"name":"fixture", "prompt_audience":audience}));
            let mut prompt = extension_prompt(&declared, true).unwrap();
            assert_eq!(
                callback_slot(&mut prompt, false).is_some(),
                audience != "subagent"
            );
            assert_eq!(
                callback_slot(&mut prompt, true).is_some(),
                audience != "leader"
            );
        }
    }

    #[test]
    fn installed_prompt_is_the_manifest_text_for_its_audience() {
        let named = declared(
            json!({"name":"fixture", "alias":"test", "prompt":"Static text.", "prompt_audience":"leader"}),
        );
        let prompt = extension_prompt(&named, false).unwrap();
        assert_eq!(prompt.alias.as_deref(), Some("test"));
        assert_eq!(prompt.leader.as_deref(), Some("Static text."));
        assert_eq!((prompt.common, prompt.subagent), (None, None));
        let plain = declared(json!({"name":"fixture"}));
        assert!(extension_prompt(&plain, false).is_none());
        let prompt = extension_prompt(&plain, true).unwrap();
        assert_eq!(prompt.common.as_deref(), Some(""));
    }

    #[test]
    fn context_adds_text_only() {
        assert_eq!(
            context_text(Some(json!("Branch main.")), None).as_deref(),
            Some("Branch main.")
        );
        assert_eq!(context_text(Some(json!(null)), None), None);
        assert_eq!(context_text(Some(json!("  ")), None), None);
        assert_eq!(context_text(Some(json!({"branch":"main"})), None), None);
        assert_eq!(
            context_text(Some(json!("x".repeat(CONTEXT_BYTES + 1))), None),
            None
        );
        assert_eq!(context_text(None, None), None);
    }

    #[test]
    fn host_services_keep_their_binding_names() {
        use crate::host::callbacks::reserved;
        for (name, expected) in [
            ("update_goal", true),
            ("session.edit", true),
            ("session/edit", true),
            ("update/goal", true),
            ("editor.edit", false),
            ("greeter/greet", false),
        ] {
            assert_eq!(reserved(name), expected, "{name}");
        }
    }

    #[test]
    fn bind_checks_tools_and_only_admits_known_callbacks() {
        let decl = declared(
            json!({"tools":[{"id":"plain"}], "groups":[{"namespace":"g","methods":[{"id":"call"}]}], "hooks":[{"id":"before"}]}),
        );
        let result = |names: &[&str]| Bound {
            bound: names.iter().map(|s| (*s).into()).collect(),
            grants: None,
        };
        assert!(
            check_bind(
                &decl,
                &result(&["plain", "g.call", "hooks/before", "context"])
            )
            .is_ok()
        );
        for tools in [
            &["plain", "g.call", "prompt"][..],
            &["g.call"][..],
            &["plain", "g.call", "hooks/after"][..],
            &["plain", "plain", "g.call"][..],
        ] {
            assert!(check_bind(&decl, &result(tools)).is_err(), "{tools:?}");
        }
    }
}
