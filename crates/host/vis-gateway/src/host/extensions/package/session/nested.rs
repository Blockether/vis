//! An extension tool can call another tool of the same session.

use super::*;
use std::{
    cell::RefCell,
    collections::HashMap,
    rc::{Rc, Weak},
};
use tokio::sync::{mpsc, oneshot};
use vis_core::ApiError;
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostFailure};

const MAX_DEPTH: usize = 16;
type Chain = Vec<(usize, CallId)>;
pub(super) type Chains = Rc<RefCell<HashMap<CallId, Chain>>>;

pub(super) struct Scope<'a> {
    pub session: Option<&'a str>,
    pub active: &'a Active,
    pub chains: &'a Chains,
    pub activity: Option<&'a services::activity::Activity>,
}

pub(super) async fn invoke(
    worker: impl FnOnce(usize) -> Option<Rc<Worker>>,
    export: &Export,
    args: HostArguments,
    cancel: &CallbackCancel,
    scope: Scope<'_>,
    ancestors: Chain,
) -> Result<Value, ApiError> {
    if ancestors.len() >= MAX_DEPTH {
        return Err(ApiError::new(
            409,
            "extension-call-depth",
            "The runtime extension call depth limit was reached.",
        ));
    }
    let input = checked_arguments(export, args)?;
    let call = crate::server::NativeRandom
        .uuid()
        .map(CallId)
        .ok_or_else(|| {
            ApiError::new(
                503,
                "extension-tool-unavailable",
                "The extension tool is not available.",
            )
        })?;
    match &export.backend {
        Backend::Worker(index) => {
            let worker = worker(*index).ok_or_else(unavailable)?;
            invoke_worker(&worker, export, input, call, scope, (*index, ancestors)).await
        }
        Backend::Builtin(instance) => {
            let session = scope.session.ok_or_else(unavailable)?;
            let activity = scope
                .activity
                .and_then(|activity| activity.begin(&call, &export.target, &export.declaration));
            let cx = builtin::CallContext {
                session,
                call: &call,
                cancel,
            };
            let reply = tokio::select! {
                biased;
                () = crate::host::callbacks::cancelled(cancel) => {
                    Err(ApiError::new(499, "cancelled", "The extension tool call was cancelled."))
                }
                reply = instance.call(&export.target, input, cx) => reply,
            };
            settle(activity, &reply, |error| error.status == 499).await;
            reply
        }
    }
}

fn unavailable() -> ApiError {
    ApiError::new(
        404,
        "extension-tool-unavailable",
        "This extension tool is not available.",
    )
}

fn checked_arguments(export: &Export, args: HostArguments) -> Result<Object, ApiError> {
    let invalid = || {
        ApiError::new(
            400,
            "invalid-extension-arguments",
            "Invalid extension tool arguments.",
        )
    };
    let input = arguments(&export.declaration, args).ok_or_else(invalid)?;
    if let Backend::Builtin(instance) = &export.backend
        && let Some(name) = invalid_type(&export.declaration, &input)
    {
        return Err(instance
            .type_error(&export.target, name)
            .unwrap_or_else(invalid));
    }
    Ok(input)
}

async fn invoke_worker(
    worker: &Worker,
    export: &Export,
    input: Object,
    call: CallId,
    scope: Scope<'_>,
    (index, mut ancestors): (usize, Chain),
) -> Result<Value, ApiError> {
    let _provider = scope
        .session
        .and_then(|sid| scope.active.provider(sid))
        .map(|provider| worker.provider.begin(&call, provider));
    let activity = worker
        .activity
        .begin(&call, &export.target, &export.declaration);
    let nested = !ancestors.is_empty();
    let parent = ancestors
        .iter()
        .rev()
        .find(|(owner, _)| *owner == index)
        .map(|(_, id)| id.clone());
    ancestors.push((index, call.clone()));
    scope.chains.borrow_mut().insert(call.clone(), ancestors);
    let _guard = ChainGuard(scope.chains, call.clone());
    let context = scope.session.map_or_else(Object::new, |sid| {
        Object::from_iter([
            ("session_id".into(), json!(sid)),
            ("has_attachment_store".into(), json!(true)),
        ])
    });
    let request = Call {
        package: None,
        call: call.clone(),
        target: export.target.clone(),
        kind: CallKind::Tool,
        arguments: input,
        context,
    };
    let reply = if nested {
        worker.peer.nested_call(request, parent).await
    } else {
        worker.peer.call(request).await
    };
    settle(activity, &reply, |error| error.code == "cancelled").await;
    reply.map_err(|error| {
        ApiError::new(
            if error.code == "runtime-busy" {
                409
            } else {
                502
            },
            if error.code == "unsupported" {
                "unsupported"
            } else {
                "extension-call-failed"
            },
            error.message,
        )
    })
}

async fn settle<E>(
    activity: Option<services::activity::Scope<'_>>,
    reply: &Result<Value, E>,
    cancelled: impl FnOnce(&E) -> bool,
) {
    if let Some(activity) = activity {
        use services::activity::State;
        let state = match reply {
            Ok(_) => State::Succeeded,
            Err(fault) if cancelled(fault) => State::Cancelled,
            Err(_) => State::Failed,
        };
        activity.finish(state).await;
    }
}

struct ChainGuard<'a>(&'a Chains, CallId);
impl Drop for ChainGuard<'_> {
    fn drop(&mut self) {
        self.0.borrow_mut().remove(&self.1);
    }
}

/// A worker's way to call the tools of its session. The loader sets the
/// worker index after the start, when the order of the workers is known.
#[derive(Clone)]
pub(super) struct Door {
    worker: Arc<std::sync::atomic::AtomicUsize>,
    tx: mpsc::Sender<Invocation>,
}

pub(super) struct Dispatcher(mpsc::Sender<Invocation>, mpsc::Receiver<Invocation>);

struct Invocation {
    worker: usize,
    owner: CallId,
    name: String,
    args: HostArguments,
    cancel: CallbackCancel,
    reply: oneshot::Sender<HostResult>,
}

struct Session {
    sid: Option<String>,
    active: Active,
    activity: Option<Rc<services::activity::Activity>>,
    chains: Chains,
    workers: Vec<Weak<Worker>>,
    tools: Rc<BTreeMap<String, Export>>,
}

impl Dispatcher {
    pub(super) fn channel() -> Self {
        let (tx, rx) = mpsc::channel(16);
        Self(tx, rx)
    }

    pub(super) fn door(&self) -> Door {
        Door {
            worker: Arc::new(std::sync::atomic::AtomicUsize::new(usize::MAX)),
            tx: self.0.clone(),
        }
    }

    pub(super) fn start(self, extensions: &Extensions) {
        let state = Rc::new(Session {
            sid: extensions.session.clone(),
            active: extensions.active.clone(),
            activity: extensions.activity.clone(),
            chains: Rc::clone(&extensions.chains),
            workers: extensions.workers.iter().map(Rc::downgrade).collect(),
            tools: Rc::clone(&extensions.tools),
        });
        let mut rx = self.1;
        crate::server::spawn_local(Box::pin(async move {
            while let Some(call) = rx.recv().await {
                let state = Rc::clone(&state);
                crate::server::spawn_local(Box::pin(async move {
                    if call.cancel.is_cancelled() {
                        return;
                    }
                    let result = tokio::select! {
                        biased;
                        () = crate::host::callbacks::cancelled(&call.cancel) => return,
                        result = state.call(&call) => result,
                    };
                    if !call.cancel.is_cancelled() {
                        let _ = call.reply.send(result_to_host(result));
                    }
                }));
            }
        }));
    }
}

impl Door {
    /// Bind the door to the worker at `index` of the session.
    pub(super) fn place(&self, index: usize) {
        self.worker
            .store(index, std::sync::atomic::Ordering::Relaxed);
    }

    pub(super) fn call(
        &self,
        owner: CallId,
        payload: Value,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let [name, args, kwargs] =
            <[Value; 3]>::try_from(payload.as_array().cloned().ok_or(HostFailure)?)
                .map_err(|_| HostFailure)?;
        let (reply, result) = oneshot::channel();
        self.tx
            .try_send(Invocation {
                worker: self.worker.load(std::sync::atomic::Ordering::Relaxed),
                owner,
                name: name
                    .as_str()
                    .filter(|name| !name.trim().is_empty())
                    .ok_or(HostFailure)?
                    .into(),
                args: HostArguments {
                    session: None,
                    args: args.as_array().ok_or(HostFailure)?.clone(),
                    kwargs: Some(kwargs.as_object().ok_or(HostFailure)?.clone()),
                    tool_args: None,
                    call_display: None,
                },
                cancel,
                reply,
            })
            .map_err(|_| HostFailure)?;
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

impl Session {
    async fn call(&self, call: &Invocation) -> Result<Value, ApiError> {
        let chain = self
            .chains
            .borrow()
            .get(&call.owner)
            .filter(|c| c.last().is_some_and(|(worker, _)| *worker == call.worker))
            .cloned()
            .ok_or_else(|| {
                ApiError::new(
                    409,
                    "session-not-bound",
                    "vis.tools needs a bound Vis session",
                )
            })?;
        if call.name == "bash" {
            return Err(ApiError::new(
                400,
                "unsupported-shell-tool",
                "Use the shell service to start a shell.",
            ));
        }
        let (_, export) = self
            .tools
            .iter()
            .find(|(name, _)| crate::host::callbacks::same_binding(name, &call.name))
            .ok_or_else(|| unknown(&call.name, self.tools.keys()))?;
        invoke(
            |index| self.workers.get(index).and_then(Weak::upgrade),
            export,
            call.args.clone(),
            &call.cancel,
            Scope {
                session: self.sid.as_deref(),
                active: &self.active,
                chains: &self.chains,
                activity: self.activity.as_deref(),
            },
            chain,
        )
        .await
    }
}

fn unknown<'a>(name: &str, names: impl Iterator<Item = &'a String>) -> ApiError {
    let head = name.split(['.', '_']).next().unwrap_or_default();
    let mut similar: Vec<_> = names
        .map(|name| name.replace(['.', '/'], "_"))
        .filter(|name| name.starts_with(head))
        .collect();
    similar.sort_unstable();
    similar.truncate(12);
    let suffix = if similar.is_empty() {
        "; pass the tool name, such as `alias_name` or `alias.method`".into()
    } else {
        format!("; similar: {}", similar.join(", "))
    };
    ApiError::new(
        404,
        "unknown-tool",
        format!("vis.tools: no active tool is named `{name}` in this session{suffix}"),
    )
    .extra("tool", name)
}

fn result_to_host(result: Result<Value, ApiError>) -> HostResult {
    match result {
        Ok(value) => HostResult::Value { value },
        Err(error) => {
            let envelope = error.envelope();
            HostResult::Error {
                error: envelope["error"]["message"]
                    .as_str()
                    .unwrap_or("The extension service failed.")
                    .into(),
                error_data: envelope["error"].as_object().cloned(),
                cancelled: None,
            }
        }
    }
}
