//! Call the reviewed owner of an automation without a model.

use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_core::automation::Owner;

pub(in crate::host) fn cannot_ask() -> &'static str {
    "The automation asked for input. An automation cannot answer questions."
}

pub(in crate::host) struct AutomationCall {
    pub owner: Owner,
    pub root: Option<PathBuf>,
    pub sources: ConfigSources,
    pub id: CallId,
    pub payload: Object,
    pub timeout_ms: u64,
}

pub(in crate::host) fn run_automation<'a>(
    home: PathBuf,
    resources: &'a Path,
    runtime: Arc<Package>,
    host: &'a HostContext,
    call: AutomationCall,
) -> vis_core::ports::LocalBoxFuture<'a, Result<Value, String>> {
    Box::pin(async move {
        let AutomationCall {
            owner,
            root,
            sources,
            id,
            payload,
            timeout_ms,
        } = call;
        let target = format!("automations/{}", owner.key);
        let root_dir = owner.root;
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
            || exact.project && root.as_deref() != Some(Path::new(&root_dir))
            || !can_extend(&runtime)
        {
            return Err(missing());
        }
        let worker_settings =
            hello_settings(&home, root.as_deref(), exact, &runtime.descriptor().id).await;
        let (mut reviewed, user) = scan_reviewed(home, root, exact, vec![runtime], false)
            .await
            .map_err(|_| missing())?;
        let Reviewed { runtime, packages } = reviewed.pop().ok_or_else(missing)?;
        let Review { snapshots, .. } = packages.map_err(|_| missing())?;
        let snapshot = snapshots
            .into_iter()
            .find(|row| {
                row.declaration["name"] == owner.extension
                    && items(&row.declaration["automations"]).any(|row| row["key"] == owner.key)
            })
            .ok_or_else(missing)?;
        let asked = Arc::new(AtomicBool::new(false));
        let specs = services::settings::declarations(&snapshot.declaration, snapshot.project);
        let (worker, _, _) = start(
            runtime,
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
        .map_err(|_| missing())?;
        let reply = worker
            .peer
            .timed_call(
                Call {
                    package: None,
                    call: id,
                    target,
                    kind: CallKind::Callback,
                    arguments: payload,
                    context: Object::from_iter([("session_id".into(), json!(host.session))]),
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
