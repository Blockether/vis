//! Call the reviewed owner of an automation without a model.

use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_contract::automations::AutomationOwner;

pub(in crate::host) fn cannot_ask() -> &'static str {
    "The automation asked for input. An automation cannot answer questions."
}

pub(in crate::host) type Watch = Box<dyn Fn(&Arc<Extensions>) + Send + Sync>;

pub(in crate::host) struct AutomationCall {
    pub owner: AutomationOwner,
    pub root: Option<PathBuf>,
    pub sources: ConfigSources,
    pub id: CallId,
    pub payload: Object,
    pub timeout_ms: u64,
    /// Lets a reload find this run when an approval is gone.
    pub watch: Watch,
}

async fn resolve_owner(
    home: &Path,
    root: Option<&Path>,
    resources: &Path,
    exact: ConfigSources,
    runtime: &Arc<Package>,
    owner: &AutomationOwner,
) -> Option<(Arc<Package>, PathBuf, Snapshot)> {
    let (mut reviewed, user) = scan_reviewed(
        home.to_owned(),
        root.map(Path::to_owned),
        exact,
        vec![runtime.clone()],
        false,
    )
    .await
    .ok()?;
    let Reviewed { runtime, packages } = reviewed.pop()?;
    let packages = packages.ok()?;
    // Installed packages shadow loose files, even when the key is absent.
    let owns = |row: &Snapshot| row.name() == owner.extension;
    let (runtime, snapshot) = if let Some(installed) = packages.snapshots.into_iter().find(owns) {
        (runtime, installed)
    } else {
        if !packages.failed.is_empty() || !can_extend(&runtime) {
            return None;
        }
        let runtime = interpreter::bind_scope(runtime, home).await.ok()?;
        let (rows, failed) = loose::pick(home, &user, root, exact, &runtime, resources)
            .await
            .ok()?;
        if !failed.is_empty() {
            return None;
        }
        (runtime, rows.into_iter().find(owns)?)
    };
    snapshot
        .declaration
        .automations
        .iter()
        .flatten()
        .any(|row| row.key == owner.key)
        .then_some(())?;
    Some((runtime, user, snapshot))
}

pub(in crate::host) fn run_automation<'a>(
    home: PathBuf,
    resources: &'a Path,
    runtime: Arc<Package>,
    host: &'a HostContext,
    call: AutomationCall,
) -> vis_gateway_core::ports::BoxFuture<'a, Result<Value, String>> {
    Box::pin(async move {
        if host.store.has_identity() {
            return Err("Extension automations are unavailable on an identity gateway.".into());
        }
        let AutomationCall {
            owner,
            root,
            sources,
            id,
            payload,
            timeout_ms,
            watch,
        } = call;
        let target = format!("automations/{}", owner.key);
        let root_dir = &owner.root;
        let exact = ConfigSources {
            global: root_dir.is_empty(),
            project: !root_dir.is_empty(),
        };
        let problem = format!(
            "The extension \"{}\" does not declare the automation \"{}\" in this session.",
            owner.extension, owner.key,
        );
        let missing = || problem.clone();
        if !(exact.global && sources.global || exact.project && sources.project)
            || exact.project && root.as_deref() != Some(Path::new(root_dir))
        {
            return Err(missing());
        }
        let worker_settings =
            hello_settings(&home, root.as_deref(), exact, &runtime.descriptor().id).await;
        let find = || resolve_owner(&home, root.as_deref(), resources, exact, &runtime, &owner);
        let (bound, user, snapshot) = find().await.ok_or_else(missing)?;
        let source = snapshot.loose_review.clone();
        let asked = Arc::new(AtomicBool::new(false));
        let (specs, _) = services::settings::declarations(&snapshot.declaration, snapshot.project);
        let (worker, _, _) = start(
            bound,
            resources,
            user,
            snapshot,
            host,
            StartOptions {
                specs,
                sources,
                nested: None,
                automation_input: Some(asked.clone()),
                activity: None,
                worker_settings,
            },
        )
        .await
        .map_err(|_| format!(
            "The extension \"{}\" could not start for automation \"{}\". Check its runtime and requested paths.",
            owner.extension, owner.key,
        ))?;
        let scope = Arc::new(Extensions {
            session: Some(host.session.clone()),
            workers: vec![Arc::new(worker)],
            ..Extensions::default()
        });
        let _hold = scope.hold();
        watch(&scope);
        // The worker was not visible to reload during start. Check its owner again.
        let (bound, user, checked) = find().await.ok_or_else(missing)?;
        if checked.loose_review != source {
            return Err(missing());
        }
        if let Some((state, identity)) = source {
            // Loose discovery can await other workers. Check package precedence
            // and the frozen file together after discovery, before dispatch.
            let current = crate::host::spawn_blocking(move || {
                let installed = pick(
                    &state,
                    &user,
                    root.as_deref(),
                    exact,
                    Some(&bound),
                    (false, true),
                );
                installed.is_ok_and(|review| {
                    review.failed.is_empty()
                        && !review
                            .snapshots
                            .iter()
                            .any(|row| row.name() == identity.extension)
                        && identity.source_current()
                })
            })
            .await;
            if !matches!(current, Ok(true)) {
                return Err(missing());
            }
        }
        let reply = scope
            .workers
            .first()
            .ok_or_else(missing)?
            .peer
            .timed_call(
                Call {
                    package: None,
                    call: id,
                    target,
                    kind: CallKind::Callback,
                    arguments: payload,
                    context: CallContext::of_session(&host.session),
                },
                timeout_ms,
            )
            .await;
        if asked.load(Ordering::Relaxed) {
            return Err(cannot_ask().into());
        }
        reply.map_err(|error| {
            if error.code == "runtime-timeout" {
                format!(
                    "The automation callback did not end in {} seconds.",
                    timeout_ms / 1000
                )
            } else {
                error.message
            }
        })
    })
}
