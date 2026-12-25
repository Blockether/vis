//! An extension tool can call another tool of the same session.

use super::*;
use std::{
    collections::HashMap,
    sync::{Arc, Weak},
};
use tokio::sync::{mpsc, oneshot};
use vis_codec::lock::Lock;
use vis_gateway_core::ApiError;
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostFailure};
use vis_guest::runtime::Fault;

const MAX_DEPTH: usize = 16;
/// The time of a tool on top of the limit that it sets for its programs.
pub(super) const BASE: Duration = Duration::from_secs(300);
/// The arguments that hold the limit of a tool, in seconds. Clojure has the second name.
pub(super) const LIMITS: [&str; 2] = ["timeout", "timeout_s"];
type Chain = Vec<(usize, CallId)>;
pub(super) type Chains = Arc<Lock<HashMap<CallId, Chain>>>;

pub(super) struct Scope<'a> {
    pub session: Option<&'a str>,
    pub active: &'a Active,
    pub chains: &'a Chains,
    /// The time of the tool on top of its own limit.
    pub base: Duration,
}

/// The limit in the complete arguments of a call, with the defaults of the tool.
pub(super) fn own_timeout(input: &Object) -> Option<Duration> {
    let seconds = LIMITS.iter().find_map(|name| input.get(*name)?.as_f64())?;
    Duration::try_from_secs_f64(seconds).ok()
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
    let input = arguments(&export.declaration.parameters, args).ok_or_else(|| {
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
    scope.chains.lock().insert(call.clone(), ancestors);
    let _guard = ChainGuard(scope.chains, call.clone());
    // The time after which the host gives up a tool that does not end by itself.
    let own = own_timeout(&input).unwrap_or_default();
    let budget = own.saturating_add(scope.base);
    let mut shells = worker
        .shells
        .as_ref()
        .map(|shells| shells.begin(call.clone()));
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
    let work = if nested {
        worker.peer.nested_call(request, parent)
    } else {
        worker.peer.call(request)
    };
    // A dropped call is cancelled, and a worker without another call stops.
    let mut reply = tokio::time::timeout(budget, work)
        .await
        .unwrap_or_else(|_| Err(late(budget)));
    if reply.is_ok()
        && let Some(shells) = &mut shells
    {
        shells.has_result();
    }
    let elapsed = timer.map(|start| u64::try_from(start.elapsed().as_millis()).unwrap_or(u64::MAX));
    if let Some(activity) = activity {
        use vis_contract::activity::State;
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

fn late(budget: Duration) -> Fault {
    Fault {
        code: "runtime-timeout".into(),
        message: format!("The tool did not end within {} s.", budget.as_secs()),
        data: None,
    }
}

struct ChainGuard<'a>(&'a Chains, CallId);
impl Drop for ChainGuard<'_> {
    fn drop(&mut self) {
        self.0.lock().remove(&self.1);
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

impl Invocation {
    async fn answer(self, state: Arc<Session>) {
        if self.cancel.is_cancelled() {
            return;
        }
        let result = tokio::select! {
            biased;
            () = crate::host::callbacks::cancelled(&self.cancel) => return,
            result = state.call(self.worker, &self.owner, &self.name, self.args) => result,
        };
        if !self.cancel.is_cancelled() {
            drop(self.reply.send(result_to_host(result)));
        }
    }
}

struct Session {
    sid: Option<String>,
    active: Active,
    chains: Chains,
    workers: Vec<Weak<Worker>>,
    tools: Arc<BTreeMap<String, Export>>,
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
        let state = Arc::new(Session {
            sid: extensions.session.clone(),
            active: extensions.active.clone(),
            chains: Arc::clone(&extensions.chains),
            workers: extensions.workers.iter().map(Arc::downgrade).collect(),
            tools: Arc::clone(&extensions.tools),
        });
        let mut rx = self.1;
        crate::server::spawn(Box::pin(async move {
            while let Some(call) = rx.recv().await {
                crate::server::spawn(Box::pin(call.answer(Arc::clone(&state))));
            }
        }));
    }
}

impl Door {
    /// Bind the door to the worker at `index` of the session.
    pub(super) fn place(&self, index: usize) {
        self.worker.store(index, Ordering::Relaxed);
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
                worker: self.worker.load(Ordering::Relaxed),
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
            .lock()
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
                base: BASE,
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
        Err(error) => services::refusal(&error),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_tool_has_a_limit_of_its_own_only_when_its_timeout_is_one() {
        let cases = [
            (json!({"timeout":900.0}), Some(900)),
            (json!({"timeout_s":60}), Some(60)),
            (json!({"timeout":"soon"}), None),
            (json!({"timeout":-1}), None),
            (json!({}), None),
        ];
        for (input, own) in cases {
            let input = input.as_object().unwrap();
            assert_eq!(
                own_timeout(input),
                own.map(Duration::from_secs),
                "{input:?}"
            );
        }
    }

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
