//! Dispatch revision-bound invokes in gateway tasks.

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
mod native;
mod route;
mod services;

use super::*;
use crate::host::runtime::catalog::Catalog;
use std::{
    collections::BTreeMap,
    sync::{Mutex as SyncMutex, PoisonError},
};
use vis_codec::lock::Lock;
use vis_contract::worker::Namespace;
use vis_contract::{services::Arguments, worker::CallId};
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
use vis_tools::worker::host::session_peer::supervise::{PreparedReply, ReplyEncoder};

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(in crate::host) struct Ticket {
    pub generation: u64,
    pub eval: u64,
    pub revision: u64,
}

const IN_FLIGHT: usize = 16;

type Key = (Ticket, u64);
type Answer = Result<Value, ApiError>;

pub(in crate::host) enum Output {
    Value(Value),
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    Prepared(PreparedReply),
}

pub(in crate::host) trait Reply: Send + Sync {
    fn whole_attachments(&self) -> bool {
        false
    }
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    fn encoder(&self) -> Option<ReplyEncoder> {
        None
    }
    fn live(&self) -> bool;
    fn waiting(&self, waiting: bool);
    fn finish(self: Box<Self>, result: Result<Output, ApiError>);
}

/// Writes an answer as the frame of its call, on the thread that has it. Only the local service
/// may send the bytes, after it checked the scope again.
pub(super) struct Frame {
    #[cfg(any(target_os = "macos", target_os = "linux", windows))]
    encoder: Option<ReplyEncoder>,
}

impl Frame {
    fn of(reply: &dyn Reply) -> Self {
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        let _ = reply;
        Self {
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            encoder: reply.encoder(),
        }
    }

    pub(super) fn write(self, answer: &impl Serialize) -> Result<Output, ApiError> {
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        if let Some(encoder) = self.encoder {
            return encoder
                .encode(answer)
                .map(Output::Prepared)
                .ok_or_else(stale);
        }
        serde_json::to_value(answer)
            .map(Output::Value)
            .map_err(|_| ApiError::new(500, "tool-failed", "The answer is not JSON."))
    }
}

pub(in crate::host) struct Invoke {
    pub ticket: Ticket,
    pub id: u64,
    pub tool: String,
    pub args: Arguments,
    pub fold_span: Option<std::ops::Range<usize>>,
}

type Pending = Arc<SyncMutex<BTreeMap<Key, CallbackCancel>>>;

struct Admission {
    key: Key,
    pending: Pending,
    cancel: CallbackCancel,
}

impl Drop for Admission {
    fn drop(&mut self) {
        self.pending
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .remove(&self.key);
    }
}

struct Job {
    call: Invoke,
    reply: Box<dyn Reply>,
    admission: Admission,
}

/// The producer can run on any thread but does not execute services.
pub(in crate::host) struct Bridge {
    send: mpsc::Sender<Job>,
    pending: Pending,
}

impl Bridge {
    pub(in crate::host) fn invoke(&self, call: Invoke, reply: Box<dyn Reply>) {
        let key = (call.ticket, call.id);
        let admission = {
            let mut pending = self.pending.lock().unwrap_or_else(PoisonError::into_inner);
            if pending.len() >= IN_FLIGHT || pending.contains_key(&key) {
                None
            } else {
                let cancel = CallbackCancel::default();
                pending.insert(key, cancel.clone());
                Some(Admission {
                    key,
                    pending: self.pending.clone(),
                    cancel,
                })
            }
        };
        if let Some(admission) = admission {
            if let Err(failure) = self.send.try_send(Job {
                call,
                reply,
                admission,
            }) {
                failure.into_inner().reply.finish(Err(overloaded()));
            }
        } else {
            reply.finish(Err(overloaded()));
        }
    }

    pub(in crate::host) fn cancel(&self, ticket: Ticket, id: u64) {
        let pending = self.pending.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(call) = pending.get(&(ticket, id)) {
            call.cancel();
        }
    }
}

impl Drop for Bridge {
    fn drop(&mut self) {
        let pending = self.pending.lock().unwrap_or_else(PoisonError::into_inner);
        for call in pending.values() {
            call.cancel();
        }
    }
}

fn overloaded() -> ApiError {
    ApiError::new(429, "overloaded", "Too many active session calls.")
}

/// Only the host installs this scope. The native dispatcher lease is the same
/// one that carries attachment and Activity ownership for a regular block.
pub(in crate::host) struct EvalScope {
    pub ticket: Ticket,
    pub block: CallId,
    pub catalog: Arc<Catalog>,
    pub current: Arc<dyn Fn() -> bool + Send + Sync>,
    /// Whether the turn of the block was stopped. A time limit or a cancelled await is no stop.
    pub stopped: Arc<dyn Fn() -> bool + Send + Sync>,
}

type AttachmentReads = BTreeMap<u64, (String, usize)>;

#[derive(Default, Clone)]
pub(in crate::host) struct ScopeControl {
    current: Arc<Lock<Option<Arc<EvalScope>>>>,
    attachments: Arc<Lock<AttachmentReads>>,
}

impl ScopeControl {
    pub(in crate::host) fn set(&self, scope: Option<EvalScope>) {
        self.attachments.lock().clear();
        self.current.replace(scope.map(Arc::new));
    }

    fn recheck(&self, admitted: &EvalScope) -> Result<(), ApiError> {
        let current = self.get(admitted.ticket)?;
        if !std::ptr::eq(current.as_ref(), admitted) {
            return Err(stale());
        }
        Ok(())
    }

    fn get(&self, ticket: Ticket) -> Result<Arc<EvalScope>, ApiError> {
        let current = self.current.lock().clone();
        current
            .filter(|scope| scope.ticket == ticket && (scope.current)())
            .ok_or_else(stale)
    }
}

pub(in crate::host) struct Ports {
    pub gateway: Weak<Gateway>,
    pub session: String,
    pub activation: String,
    pub namespace: Namespace,
    pub bindings: Bindings,
    pub native: Arc<dyn SessionCalls>,
    /// A host-issued ID unique to the worker generation.
    pub view_owner: String,
}

pub(in crate::host) fn start(ports: Ports) -> (Bridge, ScopeControl) {
    let (send, mut recv) = mpsc::channel::<Job>(IN_FLIGHT);
    let scope = ScopeControl::default();
    let services = Arc::new(Services::new(ports, scope.clone()));
    crate::server::spawn(Box::pin(async move {
        let mut running = JoinSet::new();
        loop {
            tokio::select! {
                _ = running.join_next(), if !running.is_empty() => {},
                job = recv.recv() => {
                    let Some(job) = job else { break };
                    let services = services.clone();
                    running.spawn(async move { services.run(job).await });
                }
            }
        }
        // Dropping the ingress cancels each call. Let input and client ports
        // release their live receipts before discarding the service loop.
        while running.join_next().await.is_some() {}
    }));
    (
        Bridge {
            send,
            pending: Pending::default(),
        },
        scope,
    )
}

fn stale() -> ApiError {
    ApiError::new(
        409,
        "stale-call",
        "The session call lease is no longer active.",
    )
}

struct Services {
    dispatch: Dispatch,
    scope: ScopeControl,
    native: Arc<dyn SessionCalls>,
    namespace: Namespace,
    view_owner: String,
    file_writes: Mutex<()>,
    shell_ops: Mutex<()>,
    app_writes: Mutex<()>,
}

impl Services {
    fn new(ports: Ports, scope: ScopeControl) -> Self {
        Self {
            dispatch: Dispatch {
                gw: ports.gateway,
                sid: ports.session,
                activation: ports.activation,
                bindings: ports.bindings,
                fold: Mutex::default(),
            },
            scope,
            native: ports.native,
            namespace: ports.namespace,
            view_owner: ports.view_owner,
            file_writes: Mutex::default(),
            shell_ops: Mutex::default(),
            app_writes: Mutex::default(),
        }
    }

    async fn run(&self, job: Job) {
        let Job {
            call,
            reply,
            admission,
        } = job;
        let ticket = call.ticket;
        let tool = call.tool.clone();
        let (scope, result) = match self.authorize(ticket, &tool) {
            Ok((scope, gw)) => {
                let result = self
                    .invoke(call, &scope, &gw, reply.as_ref(), &admission.cancel)
                    .await;
                (Some(scope), result)
            }
            Err(error) => (None, Err(error)),
        };
        reply.waiting(false);
        if !reply.live() || admission.cancel.is_cancelled() {
            return;
        }
        // Re-read authority after waits, in one step with sending the result.
        crate::host::hand_over(|| {
            let result = match scope {
                Some(scope) => self
                    .scope
                    .recheck(&scope)
                    .and_then(|()| self.authorize(ticket, &tool))
                    .and(result),
                None => result,
            };
            if reply.live() && !admission.cancel.is_cancelled() {
                reply.finish(result);
            }
        });
    }

    fn authorize(
        &self,
        ticket: Ticket,
        tool: &str,
    ) -> Result<(Arc<EvalScope>, Arc<Gateway>), ApiError> {
        let scope = self.scope.get(ticket)?;
        let gw = self.dispatch.gw.upgrade().ok_or_else(stale)?;
        let bindings = &self.dispatch.bindings;
        if bindings.tools.iter().any(|row| row.tool == tool)
            && !bindings
                .client
                .as_ref()
                .is_some_and(|binding| gw.services().client_extensions.is_current(binding))
        {
            return Err(denied());
        }
        Ok((scope, gw))
    }
}

fn denied() -> ApiError {
    ApiError::new(
        403,
        "permission-denied",
        "The session no longer has this tool grant.",
    )
}

#[cfg(test)]
mod tests;
