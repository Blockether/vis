//! Restart stopped extension workers on the next independent call. Never replay a call.
use super::*;
use std::{
    collections::HashMap,
    sync::{LazyLock, Mutex as Shared, PoisonError},
};
use tokio::sync::Mutex;
use vis_codec::lock::Lock;
use vis_guest::runtime::{Capabilities, Fault, RuntimeFuture};

type Opened = (Arc<dyn RuntimeWorker>, Capabilities);

/// Greeting and bind answer of each package, learned from its first worker.
/// A later session binds from here and starts the worker on first use.
static LEARNED: LazyLock<Shared<HashMap<String, (Capabilities, Value)>>> =
    LazyLock::new(Default::default);

/// The same package, greeting and bind give the same answer. The package
/// directory is a per-session copy, so it is not part of the key.
fn learned_key(greeting: &Hello, bind: &Bind, name: &str) -> Option<String> {
    let mut bind = bind.clone();
    bind.package_dir.clear();
    bind.source_dir = None;
    let bytes = vis_codec::json::to_vec(&(greeting, bind, name)).ok()?;
    Some(vis_codec::etag::sha256_hex(&bytes))
}

fn learned(key: &str) -> Option<(Capabilities, Value)> {
    LEARNED
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .get(key)
        .cloned()
}

fn learn(key: &str, entry: Option<(Capabilities, Value)>) {
    let mut map = LEARNED.lock().unwrap_or_else(PoisonError::into_inner);
    match entry {
        Some(entry) => map.insert(key.to_owned(), entry),
        None => map.remove(key),
    };
}

/// A worker slot that has no process yet.
struct Idle;

impl RuntimeWorker for Idle {
    fn abort(&self) {}
    fn is_active(&self) -> bool {
        false
    }
    fn request(&self, _op: Frame) -> RuntimeFuture<'_, Value> {
        Box::pin(async { Err(worker_fault("The extension worker has not started.")) })
    }
}

pub(super) async fn start(
    launch: impl Fn() -> RuntimeFuture<'static, Box<dyn RuntimeWorker>> + Send + Sync + 'static,
    greeting: Hello,
    bind: &Bind,
    session: String,
    name: String,
) -> Result<(Box<dyn RuntimeWorker>, Capabilities), Fault> {
    let key = learned_key(&greeting, bind, &name);
    let open = move || -> RuntimeFuture<'static, Opened> {
        let start = launch();
        let greeting = greeting.clone();
        Box::pin(async move {
            let peer = start.await?;
            let hello = peer.hello(greeting).await?;
            Ok((Arc::from(peer), hello))
        })
    };
    if let Some((hello, bound)) = key.as_deref().and_then(learned) {
        let worker = installed(Arc::new(Idle), hello.clone(), session, name, open);
        worker.deferred.replace(Some(bound));
        worker.key.replace(key);
        return Ok((Box::new(worker), hello));
    }
    let (wire, hello) = open().await?;
    let worker = installed(wire, hello.clone(), session, name, open);
    worker.key.replace(key);
    Ok((Box::new(worker), hello))
}

#[cfg(unix)]
pub(super) fn supervise(
    wire: Arc<dyn RuntimeWorker>,
    hello: Capabilities,
    session: String,
    name: String,
    open: impl Fn() -> RuntimeFuture<'static, Opened> + Send + Sync + 'static,
) -> Box<dyn RuntimeWorker> {
    Box::new(installed(wire, hello, session, name, open))
}

fn installed(
    wire: Arc<dyn RuntimeWorker>,
    hello: Capabilities,
    session: String,
    name: String,
    open: impl Fn() -> RuntimeFuture<'static, Opened> + Send + Sync + 'static,
) -> Installed {
    Installed {
        open: Box::new(open),
        session,
        name,
        hello,
        live: LiveWire::new(wire),
        bound: Lock::new(None),
        restart: Mutex::new(()),
        deferred: Lock::new(None),
        key: Lock::new(None),
    }
}

/// The worker of a scope that can restart. The scope closes once, and a worker that
/// starts after that is stopped, not kept.
pub(super) struct LiveWire(Lock<Slot>);

struct Slot {
    wire: Arc<dyn RuntimeWorker>,
    is_closed: bool,
}

impl LiveWire {
    pub(super) fn new(wire: Arc<dyn RuntimeWorker>) -> Self {
        Self(Lock::new(Slot {
            wire,
            is_closed: false,
        }))
    }

    pub(super) fn wire(&self) -> Arc<dyn RuntimeWorker> {
        self.0.lock().wire.clone()
    }

    pub(super) fn is_closed(&self) -> bool {
        self.0.lock().is_closed
    }

    /// True when the scope is open and its worker runs.
    pub(super) fn is_active(&self) -> bool {
        let wire = {
            let slot = self.0.lock();
            (!slot.is_closed).then(|| slot.wire.clone())
        };
        wire.is_some_and(|wire| wire.is_active())
    }

    /// Use `next` from now on. False, and `next` stops, when the scope closed.
    pub(super) fn replace(&self, next: &Arc<dyn RuntimeWorker>) -> bool {
        let is_open = {
            let mut slot = self.0.lock();
            if !slot.is_closed {
                slot.wire = next.clone();
            }
            !slot.is_closed
        };
        if !is_open {
            next.abort();
        }
        is_open
    }

    pub(super) fn close(&self) {
        let wire = {
            let mut slot = self.0.lock();
            slot.is_closed = true;
            slot.wire.clone()
        };
        wire.abort();
    }
}

struct Installed {
    open: Box<dyn Fn() -> RuntimeFuture<'static, Opened> + Send + Sync>,
    session: String,
    name: String,
    live: LiveWire,
    hello: Capabilities,
    bound: Lock<Option<(Bind, Value)>>,
    restart: Mutex<()>,
    /// The learned bind answer while no process has started.
    deferred: Lock<Option<Value>>,
    key: Lock<Option<String>>,
}

pub(super) fn worker_fault(message: impl Into<String>) -> Fault {
    Fault {
        code: "extension-worker".into(),
        message: message.into(),
        data: None,
    }
}

impl Installed {
    async fn current(&self) -> Result<Arc<dyn RuntimeWorker>, Fault> {
        let _restart = self.restart.lock().await;
        if self.live.is_closed() {
            return Err(worker_fault("The extension scope is closed."));
        }
        let prior = self.live.wire();
        if prior.is_active() {
            return Ok(prior);
        }
        // Finish closing the old lane before the new one can use its host services.
        prior.abort();
        // The scope stays active during its first start: `deferred` ends after `live` changed.
        let first = self.deferred.lock().is_some();
        let next = self.rebind().await;
        let is_open = next.as_ref().is_ok_and(|next| self.live.replace(next));
        self.deferred.replace(None);
        let next = next.inspect_err(|error| {
            if first && let Some(key) = self.key.lock().as_deref() {
                // A new worker answered differently. The next session starts it at once.
                learn(key, None);
            }
            vis_guest::log::line(
                Some(&self.session),
                format_args!(
                    "Could not rebind extension {:?}: {}",
                    self.name, error.message
                ),
            );
        })?;
        if is_open {
            Ok(next)
        } else {
            Err(worker_fault("The extension scope is closed."))
        }
    }

    async fn rebind(&self) -> Result<Arc<dyn RuntimeWorker>, Fault> {
        let (bind, expected) = self
            .bound
            .lock()
            .clone()
            .ok_or_else(|| worker_fault("The worker stopped before binding."))?;
        let (next, hello) = (self.open)().await?;
        if hello != self.hello || self.live.is_closed() {
            next.abort();
            return Err(worker_fault(
                "The runtime capabilities changed after restart.",
            ));
        }
        let bound = next.request(Frame::Bind(bind)).await?;
        if expected != bound {
            next.abort();
            return Err(worker_fault("The runtime binding changed after restart."));
        }
        Ok(next)
    }

    async fn exchange(&self, op: Frame) -> Result<Value, Fault> {
        if matches!(op, Frame::Stop {}) {
            self.abort();
            return Ok(Value::Null);
        }
        if matches!(op, Frame::Cancel { .. }) {
            let wire = self.live.wire();
            return wire.request(op).await;
        }
        let binding = if let Frame::Bind(bind) = &op {
            if let Some(bound) = self.deferred.lock().clone() {
                self.bound.replace(Some((bind.clone(), bound.clone())));
                return Ok(bound);
            }
            Some(bind.clone())
        } else {
            None
        };
        let value = self.current().await?.request(op).await?;
        if let Some(bind) = binding {
            // `finish` still validates the original bind and installs its grants.
            if let Some(key) = self.key.lock().as_deref() {
                learn(key, Some((self.hello.clone(), value.clone())));
            }
            self.bound.replace(Some((bind, value.clone())));
        }
        Ok(value)
    }

    async fn nested(&self, call: Call, parent: Option<CallId>) -> Result<Value, Fault> {
        let wire = if parent.is_some() {
            self.live.wire()
        } else {
            self.current().await?
        };
        wire.nested_call(call, parent).await
    }
}

impl RuntimeWorker for Installed {
    fn abort(&self) {
        self.live.close();
    }

    fn is_active(&self) -> bool {
        self.live.is_active() || self.deferred.lock().is_some() && !self.live.is_closed()
    }

    fn process_key(&self) -> usize {
        self.live.wire().process_key()
    }

    fn is_busy(&self) -> bool {
        self.live.wire().is_busy()
    }

    fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
        Box::pin(self.exchange(op))
    }

    fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        Box::pin(async move { self.current().await?.timed_call(call, timeout_ms).await })
    }

    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        Box::pin(self.nested(call, parent))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

    struct Hook {
        active: AtomicBool,
        calls: Arc<AtomicUsize>,
        changed: bool,
    }

    impl RuntimeWorker for Hook {
        fn abort(&self) {
            self.active.store(false, Ordering::SeqCst);
        }
        fn is_active(&self) -> bool {
            self.active.load(Ordering::SeqCst)
        }
        fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
            Box::pin(async move {
                match op {
                    Frame::Hello(_) => {
                        Ok(json!({"protocol_version": PROTOCOL_VERSION, "capabilities": []}))
                    }
                    Frame::Bind(_) if self.changed => Ok(json!({"bound":["other"]})),
                    Frame::Bind(_) => Ok(json!({"bound":["before_block"]})),
                    Frame::Call(_) if self.active.load(Ordering::SeqCst) => {
                        self.calls.fetch_add(1, Ordering::SeqCst);
                        if self.calls.load(Ordering::SeqCst) > 1 {
                            return Ok(Value::Null);
                        }
                        self.abort();
                        Err(stopped())
                    }
                    _ => Err(stopped()),
                }
            })
        }
    }

    fn stopped() -> Fault {
        Fault {
            code: "runtime-stopped".into(),
            message: "stopped".into(),
            data: None,
        }
    }

    async fn interrupted_hook(change_binding: bool) -> (Box<dyn RuntimeWorker>, Arc<AtomicUsize>) {
        let calls = Arc::new(AtomicUsize::new(0));
        let count = calls.clone();
        let (peer, _) = start(
            move || {
                let calls = count.clone();
                Box::pin(async move {
                    Ok(Box::new(Hook {
                        active: AtomicBool::new(true),
                        changed: change_binding && calls.load(Ordering::SeqCst) > 0,
                        calls,
                    }) as Box<dyn RuntimeWorker>)
                })
            },
            Hello {
                protocol_version: PROTOCOL_VERSION,
                role: Role::Extension,
                limits: Object::new(),
            },
            &serde_json::from_value(
                json!({"package_dir":"x","declaration":{},"implementation":"x","prepared":{}}),
            )
            .unwrap(),
            "s".into(),
            "test".into(),
        )
        .await
        .unwrap();
        peer.bind(
            serde_json::from_value(
                json!({"package_dir":"x","declaration":{},"implementation":"x","prepared":{}}),
            )
            .unwrap(),
        )
        .await
        .unwrap();
        let call = || views::callback("before_block".into(), "s", Object::new()).unwrap();
        assert!(peer.timed_call(call(), 100).await.is_err());
        assert_eq!(calls.load(Ordering::SeqCst), 1);
        (peer, calls)
    }

    #[test]
    fn a_worker_that_starts_while_the_scope_closes_stops() {
        let hook = || -> Arc<dyn RuntimeWorker> {
            Arc::new(Hook {
                active: AtomicBool::new(true),
                changed: false,
                calls: Arc::default(),
            })
        };
        vis_gateway_core::testing::race(
            || (LiveWire::new(hook()), hook()),
            |(live, next)| {
                live.replace(next);
            },
            |(live, _)| live.close(),
            |(live, next)| {
                assert!(!live.is_active());
                assert!(!live.wire().is_active(), "a closed scope keeps a worker");
                assert!(!next.is_active(), "the new worker runs without an owner");
            },
        );
    }

    #[tokio::test]
    async fn changed_binding_blocks_the_next_hook() {
        let (peer, calls) = interrupted_hook(true).await;
        let call = views::callback("before_block".into(), "s", Object::new()).unwrap();
        let err = peer.timed_call(call, 100).await.unwrap_err();
        assert!(err.message.contains("binding changed"));
        assert_eq!(calls.load(Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn stopped_hook_recovers_only_on_next_call() {
        let (peer, calls) = interrupted_hook(false).await;
        let call = || views::callback("before_block".into(), "s", Object::new()).unwrap();
        peer.timed_call(call(), 100).await.unwrap();
        assert_eq!(calls.load(Ordering::SeqCst), 2);
        peer.abort();
        assert!(peer.timed_call(call(), 100).await.is_err());
        assert_eq!(calls.load(Ordering::SeqCst), 2);
    }

    #[tokio::test]
    async fn a_learned_package_starts_on_first_call() {
        let launches = Arc::new(AtomicUsize::new(0));
        let greeting = Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: Object::new(),
        };
        let bind: Bind = serde_json::from_value(
            json!({"package_dir":"x","declaration":{"name":"lazy-test"},"implementation":"x","prepared":{}}),
        )
        .unwrap();
        let open = |count: Arc<AtomicUsize>| {
            move || -> RuntimeFuture<'static, Box<dyn RuntimeWorker>> {
                count.fetch_add(1, Ordering::SeqCst);
                Box::pin(async {
                    Ok(Box::new(Hook {
                        active: AtomicBool::new(true),
                        changed: false,
                        calls: Arc::new(AtomicUsize::new(1)),
                    }) as Box<dyn RuntimeWorker>)
                })
            }
        };
        let (first, _) = start(
            open(launches.clone()),
            greeting.clone(),
            &bind,
            "a".into(),
            "lazy".into(),
        )
        .await
        .unwrap();
        first.bind(bind.clone()).await.unwrap();
        assert_eq!(launches.load(Ordering::SeqCst), 1);
        let (second, _) = start(
            open(launches.clone()),
            greeting,
            &bind,
            "b".into(),
            "lazy".into(),
        )
        .await
        .unwrap();
        second.bind(bind).await.unwrap();
        assert!(second.is_active());
        assert_eq!(
            launches.load(Ordering::SeqCst),
            1,
            "a learned package must not start before use"
        );
        let call = views::callback("before_block".into(), "b", Object::new()).unwrap();
        second.timed_call(call, 100).await.unwrap();
        assert_eq!(launches.load(Ordering::SeqCst), 2);
    }

    /// A scope that is not active is loaded again, and its calls fail.
    #[tokio::test]
    async fn a_learned_package_stays_active_while_it_starts() {
        let launches = Arc::new(AtomicUsize::new(0));
        let gate = Arc::new(tokio::sync::Semaphore::new(1));
        let greeting = Hello {
            protocol_version: PROTOCOL_VERSION,
            role: Role::Extension,
            limits: Object::new(),
        };
        let bind: Bind = serde_json::from_value(
            json!({"package_dir":"x","declaration":{"name":"slow-test"},"implementation":"x","prepared":{}}),
        )
        .unwrap();
        let open = || {
            let (launches, gate) = (launches.clone(), gate.clone());
            move || -> RuntimeFuture<'static, Box<dyn RuntimeWorker>> {
                let (launches, gate) = (launches.clone(), gate.clone());
                Box::pin(async move {
                    launches.fetch_add(1, Ordering::SeqCst);
                    gate.acquire().await.unwrap().forget();
                    Ok(Box::new(Hook {
                        active: AtomicBool::new(true),
                        changed: false,
                        calls: Arc::new(AtomicUsize::new(1)),
                    }) as Box<dyn RuntimeWorker>)
                })
            }
        };
        let (first, _) = start(open(), greeting.clone(), &bind, "a".into(), "slow".into())
            .await
            .unwrap();
        first.bind(bind.clone()).await.unwrap();
        let (second, _) = start(open(), greeting, &bind, "b".into(), "slow".into())
            .await
            .unwrap();
        second.bind(bind).await.unwrap();
        let call = || views::callback("before_block".into(), "b", Object::new()).unwrap();
        {
            let mut pending = second.timed_call(call(), 100);
            let wait = tokio::time::timeout(std::time::Duration::ZERO, &mut pending);
            assert!(wait.await.is_err());
            assert_eq!(launches.load(Ordering::SeqCst), 2);
            assert!(second.is_active(), "the scope is inactive while it starts");
        }
        assert!(second.is_active(), "a cancelled start closed the scope");
        gate.add_permits(1);
        second.timed_call(call(), 100).await.unwrap();
        assert_eq!(launches.load(Ordering::SeqCst), 3);
        assert!(second.is_active());
        second.abort();
        assert!(!second.is_active());
    }
}
