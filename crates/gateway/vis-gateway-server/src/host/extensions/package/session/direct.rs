//! A direct call gets a fresh native process, never a session lane. No reverse
//! service is delegable here: the pump checks NoCalls on every frame, including
//! bind. This also excludes shell, host programs, MCP, jobs and nested tools.
use super::*;

mod allowlist;
pub(super) mod approval;
pub(super) mod audit;
pub(super) mod dispatch;
pub(super) mod quota;
use approval::Queued;
use std::process::Command;
use vis_gateway_core::extensions::capabilities::{
    Boundary, Context, Delegation, Descriptor, Effects, Installation, Isolation, Limits,
    ToolReview, arguments::Fields, typed,
};
use vis_gateway_core::extensions::packages::Key;
use vis_guest::native::{LaunchStdio, Launcher as NativeLauncher, WorkerProcess};

fn denied() -> io::Error {
    io::Error::new(
        ErrorKind::PermissionDenied,
        "Direct worker confinement refused",
    )
}

/// A declaration of one tool, without the prompt, the settings and the other bindings.
#[derive(Serialize)]
struct OneTool<'a> {
    tools: [ToolId<'a>; 1],
}

#[derive(Serialize)]
struct ToolId<'a> {
    id: &'a str,
}

/// What a second call with the same input does.
#[derive(PartialEq, Eq)]
struct Repeats {
    deterministic: bool,
    idempotent: bool,
}

/// Mint from current trusted rows, not worker metadata. No broader profile is
/// substituted when a helper or a platform cannot meet the leaf policy.
#[derive(PartialEq, Eq)]
pub(super) struct Permit {
    isolation: Isolation,
    boundary: Boundary,
    provider: (String, String),
    export: String,
    tree: String,
    manifest: [u8; 32],
    operation: String,
    package: Key,
    arguments: Fields,
    input: Object,
    output: Object,
    limits: Limits,
    effects: Effects,
    repeats: Repeats,
    require_jail: bool,
    version: String,
    host_permissions: BTreeSet<String>,
}

impl Permit {
    pub(super) fn review(
        active: &Descriptor<'_>,
        tool: &ToolReview<'_>,
        installation: &Installation<'_>,
        delegation: &Delegation<'_>,
        mut context: Context,
        tree: &str,
    ) -> io::Result<Self> {
        context.jail_available &= cfg!(all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ));
        // The Linux leaf needs namespaces even when ordinary sessions use Landlock.
        #[cfg(target_os = "linux")]
        if context.jail_configured && context.jail_available {
            context.jail_available = vis_guest::jail::userns::proxy_available();
        }
        let isolation = active
            .export(Some(tool), Some(installation), Some(delegation), context)
            .ok_or_else(denied)?;
        let manifest = active.manifest;
        if (!context.jail_configured && isolation == Isolation::Jailed)
            || !matches!(tool.helpers, Some([]))
            || !manifest.requested_host_permissions.is_empty()
            || manifest.provider.package.runtime != native::KIND
        {
            return Err(denied());
        }
        Ok(Self {
            isolation,
            boundary: context.boundary,
            tree: tree.into(),
            provider: (
                manifest.provider.gateway.into(),
                manifest.provider.owner.into(),
            ),
            export: active.export_id.into(),
            manifest: manifest.sha256,
            operation: active.operation.into(),
            package: manifest.provider.package.clone(),
            arguments: active.arguments.clone(),
            input: active.input_schema.clone(),
            output: active.output_schema.clone(),
            limits: active.limits,
            effects: active.effects,
            repeats: Repeats {
                deterministic: active.deterministic,
                idempotent: active.idempotent,
            },
            require_jail: delegation.require_jail,
            version: manifest.version.into(),
            host_permissions: installation.approved_host_permissions.clone(),
        })
    }
}

struct Leaf {
    entry: PathBuf,
    run: PathBuf,
    root: PathBuf,
    jail: Jail,
    reservation: Arc<quota::Reservation>,
    queued: Arc<Queued>,
}

struct Input {
    pipe: Box<dyn io::Write + Send>,
    queued: Arc<Queued>,
}

impl io::Write for Input {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let _guard = self.queued.guard()?;
        // The pipe is nonblocking. WouldBlock ends this frame and the pump
        // drops its writer. Never resume a partial frame after a timeout.
        self.pipe.write(bytes)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.pipe.flush()
    }
}

impl NativeLauncher for Leaf {
    fn extension_decoder(&self) -> fn(&[u8]) -> Option<Value> {
        typed::frame
    }

    fn extension_input(&self, pipe: Box<dyn io::Write + Send>) -> Box<dyn io::Write + Send> {
        Box::new(Input {
            pipe,
            queued: self.queued.clone(),
        })
    }

    fn spawn(
        &self,
        command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        if !matches!(&purpose,LaunchPurpose::Extension { run_dir } if run_dir == &self.run)
            || command.get_program() != self.entry
            || command.get_args().len() != 0
            || command.get_current_dir() != Some(&self.run)
            || command.get_envs().any(|(name, value)| {
                !matches!(name.to_str(), Some("HOME" | "TMPDIR" | "VIS_HOME"))
                    || value != Some(self.run.as_os_str())
            })
            || stdio.stdout.is_some()
            || stdio.stderr.is_some()
            || tree_digest(&self.root)? != self.queued.permit().tree
        {
            return Err(denied());
        }
        #[cfg(all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ))]
        if self.queued.permit().isolation == Isolation::Jailed {
            let process = self.jail.spawn_leaf(&self.entry, &self.run, || {
                let guard = self.queued.guard()?;
                self.reservation.start()?;
                Ok(guard)
            })?;
            return Ok(quota::track(process, self.reservation.clone()));
        }
        Err(denied())
    }
}

/// No session worker, pool, provider or private extension namespace is reachable.
async fn execute(
    snapshot: &Snapshot,
    resources: &Path,
    queued: Arc<Queued>,
    reservation: Arc<quota::Reservation>,
    call: CallId,
    arguments: Object,
) -> io::Result<Value> {
    queued.check().map_err(|_| denied())?;
    let permit = queued.permit();
    let entry = snapshot.native_entry.as_ref().ok_or_else(denied)?;
    let bytes = fs::read(snapshot.root.join("vis-extension.json")).map_err(|_| denied())?;
    let declaration = &snapshot.declaration;
    let is_native = matches!(
        declaration.implementations.get("native"),
        Some(Implementation::Native { entry, .. }) if *entry == snapshot.implementation
    );
    if !is_native
        // This path has no review, so it also refuses a permission that it does not know.
        || declaration
            .json
            .get("jail")
            .is_some_and(|jail| *jail == false)
        || serde_json::from_slice::<Value>(&bytes).map_err(|_| denied())? != declaration.json
        || snapshot.name() != permit.package.name
        || declaration.version.as_ref() != Some(&permit.version)
        || vis_codec::etag::sha256(&bytes) != permit.manifest
        || !snapshot.host_programs.is_empty()
        || !snapshot.programs.is_empty()
        || declaration
            .json
            .get("permissions")
            .is_some_and(|v| v.as_object().is_none_or(|o| !o.is_empty()))
        || native::entry(&snapshot.root, &snapshot.implementation).map_err(|_| denied())? != *entry
    {
        return Err(denied());
    }
    let run = snapshot.scratch.0.join("direct");
    fs::DirBuilder::new()
        .mode(0o700)
        .create(&run)
        .map_err(|_| denied())?;
    let jail = Jail::load(resources, &run).map_err(|_| denied())?;
    let launch = Leaf {
        entry: entry.clone(),
        root: snapshot.root.clone(),
        run: run.clone(),
        jail,
        reservation,
        queued: queued.clone(),
    };
    let worker = PackageRuntime::native(
        entry.clone(),
        run,
        Arc::new(launch),
        Arc::new(loose::NoCalls),
        Namespace(snapshot.id.clone()),
    )
    .start_native()
    .await
    .map_err(|_| denied())?;
    tokio::select! {
        biased;
        () = queued.revoked() => {
            // Request shutdown. Never retry or assume earlier effects rolled back.
            worker.abort();
            Err(denied())
        }
        result = call_tool(worker.as_ref(), snapshot, &queued, call, arguments) => result,
    }
}

async fn call_tool(
    worker: &dyn RuntimeWorker,
    snapshot: &Snapshot,
    queued: &Queued,
    call: CallId,
    arguments: Object,
) -> io::Result<Value> {
    let permit = queued.permit();
    worker
        .hello(Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: Object::new(),
        })
        .await
        .map_err(|_| denied())?;
    let bound = worker
        .bind(Bind {
            package: None,
            environment: None,
            package_dir: ".".into(),
            declaration: fields_of(OneTool {
                tools: [ToolId {
                    id: &permit.operation,
                }],
            }),
            implementation: snapshot.implementation.clone(),
            prepared: Object::new(),
            origin: None,
            source_dir: None,
            access_requests: None,
        })
        .await
        .map_err(|_| denied())?;
    if bound.grants.is_some() || bound.bound.as_slice() != std::slice::from_ref(&permit.operation) {
        return Err(denied());
    }
    let result = worker
        .call(Call {
            package: None,
            call,
            target: permit.operation.clone(),
            kind: CallKind::Tool,
            arguments,
            context: Object::new(),
        })
        .await
        .map_err(|_| denied())?;
    typed::output(&permit.output, permit.limits, &result, queued.token()).ok_or_else(denied)
}

#[cfg(test)]
mod tests;
