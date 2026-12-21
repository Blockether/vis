//! An extension tool can call another tool of the same session.

use super::*;
use std::{
    cell::RefCell,
    collections::HashMap,
    rc::{Rc, Weak},
};
use tokio::sync::{mpsc, oneshot};
use vis_gateway_core::ApiError;
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostFailure};

const MAX_DEPTH: usize = 16;
type Chain = Vec<(usize, CallId)>;
pub(super) type Chains = Rc<RefCell<HashMap<CallId, Chain>>>;

pub(super) struct Scope<'a> {
    pub session: Option<&'a str>,
    pub active: &'a Active,
    pub chains: &'a Chains,
}

pub(super) async fn invoke(
    worker: &Worker,
    export: &Export,
    args: HostArguments,
    scope: Scope<'_>,
    mut ancestors: Chain,
) -> Result<Value, ApiError> {
    if ancestors.len() >= MAX_DEPTH {
        return Err(ApiError::new(
            409,
            "extension-call-depth",
            "The runtime extension call depth limit was reached.",
        ));
    }
    let input = arguments(&export.declaration, args).ok_or_else(|| {
        ApiError::new(
            400,
            "invalid-extension-arguments",
            "Invalid extension tool arguments.",
        )
    })?;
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
    let _provider = scope
        .session
        .and_then(|sid| scope.active.provider(sid))
        .map(|provider| worker.provider.begin(&call, provider));
    let activity = worker
        .activity
        .begin(&call, &export.target, &export.declaration);
    if let Some(step) = &activity {
        step.show_tests(&input).await;
    }
    let nested = !ancestors.is_empty();
    let parent = ancestors
        .iter()
        .rev()
        .find(|(owner, _)| *owner == export.worker)
        .map(|(_, id)| id.clone());
    ancestors.push((export.worker, call.clone()));
    scope.chains.borrow_mut().insert(call.clone(), ancestors);
    let _guard = ChainGuard(scope.chains, call.clone());
    let mut context =
        vis_engine::context::SessionContext::extension(scope.session.unwrap_or_default());
    if scope.session.is_some() {
        context.insert("has_attachment_store".into(), json!(true));
    }
    let request = Call {
        package: None,
        call: call.clone(),
        target: export.target.clone(),
        kind: CallKind::Tool,
        arguments: input,
        context,
    };
    let timer = (!worker.discovered && built_in::reserved(&worker.owner)).then(Instant::now);
    let mut reply = if nested {
        worker.peer.nested_call(request, parent).await
    } else {
        worker.peer.call(request).await
    };
    let elapsed = timer.map(|start| u64::try_from(start.elapsed().as_millis()).unwrap_or(u64::MAX));
    if let Some(activity) = activity {
        use services::activity::State;
        let state = match &reply {
            Ok(_) => State::Succeeded,
            Err(fault) if fault.code == "cancelled" => State::Cancelled,
            Err(_) => State::Failed,
        };
        activity.finish(state, reply.as_ref().ok()).await;
    }
    if let Some(ms) = elapsed {
        match &mut reply {
            Ok(value) => vis_lang::time_reply(value, ms),
            Err(error) => error
                .message
                .push_str(&format!(" · {}", vis_lang::elapsed_label(ms))),
        }
    }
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
            chains: Rc::clone(&extensions.chains),
            workers: extensions.workers.iter().map(Rc::downgrade).collect(),
            tools: Rc::clone(&extensions.tools),
        });
        let mut rx = self.1;
        crate::server::spawn_local(Box::pin(async move {
            while let Some(Invocation {
                worker,
                owner,
                name,
                args,
                cancel,
                reply,
            }) = rx.recv().await
            {
                let state = Rc::clone(&state);
                crate::server::spawn_local(Box::pin(async move {
                    if cancel.is_cancelled() {
                        return;
                    }
                    let result = tokio::select! {
                        biased;
                        () = crate::host::callbacks::cancelled(&cancel) => return,
                        result = state.call(worker, &owner, &name, args) => result,
                    };
                    if !cancel.is_cancelled() {
                        let _ = reply.send(result_to_host(result));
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
        let Value::Array(parts) = payload else {
            return Err(HostFailure);
        };
        let [
            Value::String(name),
            Value::Array(args),
            Value::Object(kwargs),
        ] = <[Value; 3]>::try_from(parts).map_err(|_| HostFailure)?
        else {
            return Err(HostFailure);
        };
        if name.trim().is_empty() {
            return Err(HostFailure);
        }
        let (reply, result) = oneshot::channel();
        self.tx
            .try_send(Invocation {
                worker: self.worker.load(std::sync::atomic::Ordering::Relaxed),
                owner,
                name,
                args: HostArguments {
                    session: None,
                    args,
                    kwargs: Some(kwargs),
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
    async fn call(
        &self,
        worker_index: usize,
        owner: &CallId,
        name: &str,
        args: HostArguments,
    ) -> Result<Value, ApiError> {
        let chain = self
            .chains
            .borrow()
            .get(owner)
            .filter(|c| c.last().is_some_and(|(worker, _)| *worker == worker_index))
            .cloned()
            .ok_or_else(|| {
                ApiError::new(
                    409,
                    "session-not-bound",
                    "vis.tools needs a bound Vis session",
                )
            })?;
        if name == "bash" {
            return Err(ApiError::new(
                400,
                "unsupported-shell-tool",
                "Use the shell service to start a shell.",
            ));
        }
        let (_, export) = self
            .tools
            .iter()
            .find(|(binding, _)| crate::host::callbacks::same_binding(binding, name))
            .ok_or_else(|| unknown(name, self.tools.keys()))?;
        let worker = self
            .workers
            .get(export.worker)
            .and_then(Weak::upgrade)
            .ok_or_else(|| unknown(name, self.tools.keys()))?;
        invoke(
            &worker,
            export,
            args,
            Scope {
                session: self.sid.as_deref(),
                active: &self.active,
                chains: &self.chains,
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nested_call_moves_argument_buffers() {
        let payload = json!(["echo", ["first"], {"key": "second"}]);
        let first = payload.pointer("/1/0").unwrap().as_str().unwrap().as_ptr();
        let second = payload
            .pointer("/2/key")
            .unwrap()
            .as_str()
            .unwrap()
            .as_ptr();
        let mut dispatcher = Dispatcher::channel();
        let door = dispatcher.door();
        drop(dispatcher.0);
        let caller = std::thread::spawn(move || {
            door.call(CallId("owner".into()), payload, CallbackCancel::default())
        });
        let call = dispatcher.1.blocking_recv().unwrap();
        call.reply
            .send(HostResult::Value { value: Value::Null })
            .unwrap();
        assert!(matches!(
            caller.join().unwrap(),
            Ok(HostResult::Value { value: Value::Null })
        ));
        let args = call.args;
        assert_eq!(args.args.first().unwrap().as_str().unwrap().as_ptr(), first);
        let kwargs = args.kwargs.unwrap();
        assert_eq!(
            kwargs.get("key").unwrap().as_str().unwrap().as_ptr(),
            second
        );
    }
}
