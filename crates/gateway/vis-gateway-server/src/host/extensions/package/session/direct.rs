//! A direct call gets a fresh native process, never a session lane. No reverse
//! service is delegable here: the pump checks NoCalls on every frame, including
//! bind. This also excludes shell, host programs, MCP, jobs and nested tools.
use super::*;

pub(super) mod approval;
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
        io::ErrorKind::PermissionDenied,
        "Direct worker confinement refused",
    )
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
    deterministic: bool,
    idempotent: bool,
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
        context.jail_available &= cfg!(target_os = "macos");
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
            deterministic: active.deterministic,
            idempotent: active.idempotent,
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
        let authorize = || self.queued.guard();
        match self.queued.permit().isolation {
            #[cfg(target_os = "macos")]
            Isolation::Jailed => self.jail.spawn_leaf(&self.entry, &self.run, authorize),
            #[cfg(not(target_os = "macos"))]
            Isolation::Jailed => Err(denied()),
            Isolation::LocalUnjailed => {
                let _guard = authorize()?;
                Launcher::unconfined(self.jail.clone(), self.run.clone(), self.run.clone())
                    .with_nonblocking_input()
                    .spawn(command, purpose, stdio)
            }
        }
    }
}

/// Only for the host dispatcher. Keep the approved private snapshot alive for
/// the entire call. The review callback must check the same principal, grant,
/// boundary and active package at each use, including on the spawn thread.
/// Deliver synchronously under the decision lock; never reenter the cache.
pub(super) async fn invoke(
    snapshot: &Snapshot,
    resources: &Path,
    queued: Queued,
    call: CallId,
    raw: &[u8],
    deliver: impl FnOnce(Value) -> io::Result<()>,
) -> io::Result<()> {
    let queued = Arc::new(queued);
    queued.check().map_err(|_| denied())?;
    let permit = queued.permit();
    let arguments = typed::input(
        &permit.arguments,
        &permit.input,
        &permit.output,
        permit.limits,
        raw,
        queued.token(),
    )
    .ok_or_else(denied)?;
    let entry = snapshot.native_entry.as_ref().ok_or_else(denied)?;
    let bytes = fs::read(snapshot.root.join("vis-extension.json")).map_err(|_| denied())?;
    if snapshot
        .declaration
        .pointer("/implementations/native/entry")
        .and_then(Value::as_str)
        != Some(&snapshot.implementation)
        || snapshot.declaration["jail"] == false
        || serde_json::from_slice::<Value>(&bytes).map_err(|_| denied())? != snapshot.declaration
        || snapshot.name() != permit.package.name
        || snapshot.declaration["version"] != permit.version
        || vis_codec::etag::sha256(&bytes) != permit.manifest
        || !snapshot.host_programs.is_empty()
        || !snapshot.programs.is_empty()
        || snapshot
            .declaration
            .get("permissions")
            .is_some_and(|v| v.as_object().is_none_or(|o| !o.is_empty()))
        || !declared_tools(&snapshot.declaration)
            .any(|(group, tool)| group.is_none() && tool["id"] == permit.operation)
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
            declaration: snapshot.declaration.as_object().ok_or_else(denied)?.clone(),
            implementation: snapshot.implementation.clone(),
            prepared: Object::new(),
            origin: None,
            source_dir: None,
            access_requests: None,
        })
        .await
        .map_err(|_| denied())?;
    if bound.grants.is_some() || bound.prompt.is_some() || !bound.bound.contains(&permit.operation)
    {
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
    let approved =
        typed::output(&permit.output, permit.limits, &result, queued.token()).ok_or_else(denied)?;
    let _guard = queued.guard().map_err(|_| denied())?;
    deliver(approved)
}

#[cfg(test)]
mod tests;
