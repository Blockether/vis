//! Dispatch revision-bound invokes on the local gateway loop.

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
mod native;
mod services;

use super::*;
use crate::host::runtime::catalog::Catalog;
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Mutex as SyncMutex, PoisonError},
};
use tokio::sync::Notify;
use vis_guest::{CallId, Namespace, runtime::Object};

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(in crate::host) struct Ticket {
    pub generation: u64,
    pub eval: u64,
    pub revision: u64,
}

const IN_FLIGHT: usize = 16;

type Key = (Ticket, u64);
type Answer = Result<Value, ApiError>;

pub(in crate::host) trait Reply: Send {
    fn live(&self) -> bool;
    fn waiting(&self, waiting: bool);
    fn finish(self: Box<Self>, result: Answer);
}

pub(in crate::host) struct Invoke {
    pub ticket: Ticket,
    pub id: u64,
    pub tool: String,
    pub args: Object,
}

#[derive(Default)]
struct Cancellation {
    flag: CallbackCancel,
    signal: Notify,
}

impl Cancellation {
    async fn wait(&self) {
        let notified = self.signal.notified();
        if !self.flag.is_cancelled() {
            notified.await;
        }
    }

    fn cancel(&self) {
        self.flag.cancel();
        self.signal.notify_one();
    }
}

type Pending = Arc<SyncMutex<BTreeMap<Key, Arc<Cancellation>>>>;

struct Admission {
    key: Key,
    pending: Pending,
    cancel: Arc<Cancellation>,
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

/// The producer can run off the gateway loop but does not execute services.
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
                let cancel = Arc::new(Cancellation::default());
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
    pub catalog: Rc<Catalog>,
    pub current: Rc<dyn Fn() -> bool>,
}

#[derive(Default, Clone)]
pub(in crate::host) struct ScopeControl(Rc<RefCell<Option<Rc<EvalScope>>>>);

impl ScopeControl {
    pub(in crate::host) fn set(&self, scope: Option<EvalScope>) {
        self.0.replace(scope.map(Rc::new));
    }

    fn get(&self, ticket: Ticket) -> Result<Rc<EvalScope>, ApiError> {
        let current = self.0.borrow().clone();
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
    pub native: Arc<dyn HostCalls>,
    /// A host-issued ID unique to the worker generation.
    pub view_owner: String,
}

pub(in crate::host) fn start(ports: Ports) -> (Bridge, ScopeControl) {
    let (send, mut recv) = mpsc::channel::<Job>(IN_FLIGHT);
    let scope = ScopeControl::default();
    let services = Rc::new(Services::new(ports, scope.clone()));
    crate::server::spawn_local(Box::pin(async move {
        let mut running = JoinSet::new();
        loop {
            tokio::select! {
                _ = running.join_next(), if !running.is_empty() => {},
                job = recv.recv() => {
                    let Some(job) = job else { break };
                    let services = services.clone();
                    running.spawn_local(async move { services.run(job).await });
                }
            }
        }
        // Dropping the ingress cancels each call. Let input and client ports
        // release their live receipts before discarding the local service loop.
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
    native: Arc<dyn HostCalls>,
    namespace: Namespace,
    view_owner: String,
    extension: Lanes,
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
            extension: Lanes::default(),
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
        let result = self.invoke(call, reply.as_ref(), &admission.cancel).await;
        reply.waiting(false);
        if reply.live() && !admission.cancel.flag.is_cancelled() {
            // Re-read authority after waits and before sending a result.
            let result = match self.authorize(ticket, &tool).await {
                Ok(_) => result,
                Err(error) => Err(error),
            };
            if reply.live() && !admission.cancel.flag.is_cancelled() {
                reply.finish(result);
            }
        }
    }

    async fn authorize(
        &self,
        ticket: Ticket,
        tool: &str,
    ) -> Result<(Rc<EvalScope>, Rc<Gateway>), ApiError> {
        let scope = self.scope.get(ticket)?;
        let gw = self.dispatch.gw.upgrade().ok_or_else(stale)?;
        let sid = &self.dispatch.sid;
        let bindings = &self.dispatch.bindings;
        if tool == history::TOOL && !vis_core::agent_can_read_history(&gw, sid).await? {
            return Err(denied());
        }
        if council_call(tool, bindings.council, false) && !council::enabled(&gw).await? {
            return Err(denied());
        }
        if council_call(tool, false, bindings.subagents)
            || matches!(
                tool,
                tasks::DOOR | "session.task_wait" | "session.task_operation"
            )
        {
            let facts = gw
                .services()
                .store
                .session_get(sid.clone())
                .await?
                .ok_or_else(stale)?;
            agents::enabled(&gw, &facts).await?;
        }
        if bindings.tools.iter().any(|row| row.tool == tool)
            && !bindings
                .client
                .as_ref()
                .is_some_and(|binding| gw.services().client_extensions.is_current(binding))
        {
            return Err(denied());
        }
        self.scope.get(ticket)?;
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

#[derive(Default)]
struct Lanes(RefCell<BTreeSet<String>>);

struct Lane<'a>(&'a Lanes, String);

impl Lanes {
    fn admit(&self, name: &str) -> Result<Lane<'_>, ApiError> {
        if !self.0.borrow_mut().insert(name.into()) {
            return Err(ApiError::new(
                409,
                "service-busy",
                "That service is already in use.",
            ));
        }
        Ok(Lane(self, name.into()))
    }
}

impl Drop for Lane<'_> {
    fn drop(&mut self) {
        self.0.0.borrow_mut().remove(&self.1);
    }
}

#[cfg(test)]
mod tests;
