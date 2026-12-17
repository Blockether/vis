//! Call the reviewed owner of an automation without a model.

use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_gateway_core::automation::Owner;

pub(in crate::host) fn cannot_ask() -> &'static str {
    "The automation asked for input. An automation cannot answer questions."
}

pub(in crate::host) type Watch = Box<dyn Fn(&Rc<Extensions>)>;

pub(in crate::host) struct AutomationCall {
    pub owner: Owner,
    pub root: Option<PathBuf>,
    pub sources: ConfigSources,
    pub id: CallId,
    pub payload: Object,
    pub timeout_ms: u64,
    /// Lets a reload find this run when an approval is gone.
    pub watch: Watch,
}

pub(in crate::host) fn run_automation<'a>(
    home: PathBuf,
    resources: &'a Path,
    runtime: Arc<Package>,
    host: &'a HostContext,
    call: AutomationCall,
) -> vis_gateway_core::ports::LocalBoxFuture<'a, Result<Value, String>> {
    Box::pin(async move {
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
        {
            return Err(missing());
        }
        let worker_settings =
            hello_settings(&home, root.as_deref(), exact, &runtime.descriptor().id).await;
        let find = async || {
            let runtimes = vec![runtime.clone()];
            let (mut reviewed, user) =
                scan_reviewed(home.clone(), root.clone(), exact, runtimes, false)
                    .await
                    .ok()?;
            let Reviewed { runtime, packages } = reviewed.pop()?;
            let snapshot = packages.ok()?.snapshots.into_iter().find(|row| {
                row.declaration["name"] == owner.extension
                    && items(&row.declaration["automations"]).any(|row| row["key"] == owner.key)
            })?;
            Some((runtime, user, snapshot))
        };
        let (bound, user, snapshot) = find().await.ok_or_else(missing)?;
        let asked = Arc::new(AtomicBool::new(false));
        let specs = services::settings::declarations(&snapshot.declaration, snapshot.project);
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
        .map_err(|_| missing())?;
        let scope = Rc::new(Extensions {
            session: Some(host.session.clone()),
            workers: vec![Rc::new(worker)],
            ..Extensions::default()
        });
        let _hold = scope.hold();
        watch(&scope);
        // A reload during the start did not see this worker. Read the approval again.
        find().await.ok_or_else(missing)?;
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
                    context: vis_engine::context::SessionContext::extension(&host.session),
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
