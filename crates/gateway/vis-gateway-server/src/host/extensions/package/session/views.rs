//! Deliver operator events only to the worker generation that opened the View.

use super::*;
use crate::server::NativeRandom;
use serde::Serialize;
use std::{sync::Weak, time::Duration};
use tokio::sync::mpsc;
use vis_codec::lock::Lock;
use vis_contract::open::fields_of;
use vis_gateway_core::{
    ports::Random,
    views::{Delivery, ExtensionViewBinding},
};

/// The arguments of `view_event`.
#[derive(Serialize)]
pub(super) struct EventArguments {
    pub(super) event: Value,
}

/// The arguments of a hook that a person starts in a View.
#[derive(Serialize)]
struct HookArguments<'a> {
    key: String,
    view_id: Option<String>,
    cwd: Option<&'a Path>,
    session_root: Option<&'a Path>,
    project_root: Option<&'a Path>,
    session_id: Option<&'a str>,
    channel: Option<&'a str>,
}

#[derive(Debug)]
pub(super) struct Binding {
    current: Lock<Option<Weak<dyn RuntimeWorker>>>,
    targets: Lock<BTreeSet<String>>,
    events: mpsc::Sender<(Call, Option<Delivery>)>,
    session: String,
}

impl Binding {
    pub(super) fn start(session: String) -> Arc<Self> {
        let (events, mut recv) = mpsc::channel::<(Call, Option<Delivery>)>(64);
        let binding = Arc::new(Self {
            current: Lock::default(),
            targets: Lock::default(),
            events,
            session,
        });
        let generation = Arc::downgrade(&binding);
        crate::server::spawn(Box::pin(async move {
            while let Some((call, mut delivery)) = recv.recv().await {
                let until = tokio::time::Instant::now() + Duration::from_secs(5);
                loop {
                    let Some(peer) = generation.upgrade().and_then(|b| b.peer()) else {
                        break;
                    };
                    let reply = peer.call(call.clone()).await;
                    drop(peer);
                    if reply.is_ok()
                        && let Some(delivery) = delivery.take()
                    {
                        delivery.done().await;
                    }
                    if !matches!(reply, Err(ref fault) if fault.code == "runtime-busy")
                        || tokio::time::Instant::now() >= until
                    {
                        break;
                    }
                    tokio::time::sleep(Duration::from_millis(20)).await;
                }
            }
        }));
        binding
    }

    pub(super) fn bind(&self, peer: &Arc<dyn RuntimeWorker>, bound: &Bound) {
        self.current.replace(Some(Arc::downgrade(peer)));
        self.targets.replace(
            bound
                .bound
                .iter()
                .filter(|id| id.starts_with("apps/") || id.starts_with("app_actions/"))
                .cloned()
                .collect(),
        );
    }

    fn peer(&self) -> Option<Arc<dyn RuntimeWorker>> {
        let peer = self.current.lock().as_ref()?.upgrade()?;
        peer.is_active().then_some(peer)
    }
}

impl ExtensionViewBinding for Binding {
    fn is_active(&self) -> bool {
        self.peer().is_some()
    }

    fn has_callback(&self, target: &str) -> bool {
        self.targets.lock().contains(target)
    }

    fn event(&self, target: &str, event: Value, delivery: Option<Delivery>) {
        if let Some(call) = callback(
            target.into(),
            &self.session,
            fields_of(EventArguments { event }),
        ) {
            let _ = self.events.try_send((call, delivery));
        }
    }
}

pub(super) fn callback(target: String, session: &str, arguments: Object) -> Option<Call> {
    Some(Call {
        package: None,
        call: CallId(NativeRandom.uuid()?),
        target,
        kind: CallKind::Callback,
        arguments,
        context: vis_engine::context::SessionContext::extension(session),
    })
}

impl Extensions {
    pub(in crate::host) fn is_active(&self) -> bool {
        self.workers.iter().all(|worker| worker.peer.is_active())
    }

    /// Live workers. Each lane of a shared process counts as one.
    pub(in crate::host) fn live_workers(&self) -> usize {
        self.workers
            .iter()
            .filter(|worker| worker.peer.is_active())
            .count()
    }

    /// Live worker processes. A shared process counts once.
    pub(in crate::host) fn live_processes(&self) -> usize {
        self.workers
            .iter()
            .filter(|worker| worker.peer.is_active())
            .map(|worker| worker.peer.process_key())
            .collect::<BTreeSet<_>>()
            .len()
    }

    pub(in crate::host) fn is_busy(&self) -> bool {
        self.workers.iter().any(|worker| worker.peer.is_busy())
    }

    pub(in crate::host) fn has_app(&self, extension: &str, key: &str) -> bool {
        let target = format!("apps/{key}");
        self.workers.iter().any(|worker| {
            worker.owner == extension
                && worker
                    .views
                    .as_ref()
                    .is_some_and(|view| view.is_active() && view.has_callback(&target))
        })
    }

    pub(in crate::host) async fn reopen_app(
        &self,
        call: vis_gateway_core::views::ViewReload,
        root: Option<&Path>,
        channel: Option<&str>,
    ) -> bool {
        let Some(worker) = self.workers.iter().find(|worker| {
            worker.owner == call.extension
                && worker
                    .views
                    .as_ref()
                    .is_some_and(|view| view.has_callback(&call.hook))
        }) else {
            return false;
        };
        let cwd = root.map(Path::to_owned).or_else(|| env::current_dir().ok());
        let arguments = fields_of(HookArguments {
            key: call.key,
            view_id: Some(call.view_id).filter(|id| !id.is_empty()),
            cwd: cwd.as_deref(),
            session_root: cwd.as_deref(),
            project_root: cwd.as_deref(),
            session_id: call.session.as_deref(),
            channel,
        });
        let Some(request) = callback(
            call.hook,
            call.session.as_deref().unwrap_or_default(),
            arguments,
        ) else {
            return false;
        };
        worker.peer.timed_call(request, 5_000).await.is_ok()
    }
}
