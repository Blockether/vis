//! Restart stopped extension workers on the next independent call. Never replay a call.
use super::*;
use std::cell::{Cell, RefCell};
use tokio::sync::Mutex;
use vis_guest::runtime::{Capabilities, Fault, RuntimeFuture};

type Opened = (Rc<dyn RuntimeWorker>, Capabilities);

pub(super) async fn start(
    launch: impl Fn() -> RuntimeFuture<'static, Box<dyn RuntimeWorker>> + 'static,
    greeting: Hello,
    session: String,
    name: String,
) -> Result<(Box<dyn RuntimeWorker>, Capabilities), Fault> {
    let open = move || -> RuntimeFuture<'static, Opened> {
        let start = launch();
        let greeting = greeting.clone();
        Box::pin(async move {
            let peer = start.await?;
            let hello = peer.hello(greeting).await?;
            Ok((Rc::from(peer), hello))
        })
    };
    let (wire, hello) = open().await?;
    Ok((supervise(wire, hello.clone(), session, name, open), hello))
}

pub(super) fn supervise(
    wire: Rc<dyn RuntimeWorker>,
    hello: Capabilities,
    session: String,
    name: String,
    open: impl Fn() -> RuntimeFuture<'static, Opened> + 'static,
) -> Box<dyn RuntimeWorker> {
    Box::new(Installed {
        open: Box::new(open),
        session,
        name,
        hello,
        live: RefCell::new(wire),
        bound: RefCell::new(None),
        closed: Cell::new(false),
        restart: Mutex::new(()),
    })
}
struct Installed {
    open: Box<dyn Fn() -> RuntimeFuture<'static, Opened>>,
    session: String,
    name: String,
    live: RefCell<Rc<dyn RuntimeWorker>>,
    hello: Capabilities,
    bound: RefCell<Option<(Bind, Value)>>,
    closed: Cell<bool>,
    restart: Mutex<()>,
}

pub(super) fn worker_fault(message: impl Into<String>) -> Fault {
    Fault {
        code: "extension-worker".into(),
        message: message.into(),
        data: None,
    }
}

impl Installed {
    async fn current(&self) -> Result<Rc<dyn RuntimeWorker>, Fault> {
        let _restart = self.restart.lock().await;
        if self.closed.get() {
            return Err(worker_fault(
                "This extension was reloaded or stopped. Use it again in the next block.",
            ));
        }
        let prior = self.live.borrow().clone();
        if prior.is_active() {
            return Ok(prior);
        }
        // Finish closing the old lane before the new one can use its host services.
        prior.abort();
        let next = self.rebind().await.inspect_err(|error| {
            vis_guest::log::line(
                Some(&self.session),
                format_args!(
                    "Could not rebind extension {:?}: {}",
                    self.name, error.message
                ),
            );
        })?;
        self.live.replace(next.clone());
        Ok(next)
    }

    async fn rebind(&self) -> Result<Rc<dyn RuntimeWorker>, Fault> {
        let (bind, expected) = self
            .bound
            .borrow()
            .clone()
            .ok_or_else(|| worker_fault("The worker stopped before binding."))?;
        let (next, hello) = (self.open)().await?;
        if hello != self.hello || self.closed.get() {
            next.abort();
            return Err(worker_fault(
                "The runtime capabilities changed after restart.",
            ));
        }
        let bound = next.request(Frame::Bind(bind)).await?;
        if expected != bound || self.closed.get() {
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
            let wire = self.live.borrow().clone();
            return wire.request(op).await;
        }
        let binding = if let Frame::Bind(bind) = &op {
            Some(bind.clone())
        } else {
            None
        };
        let value = self.current().await?.request(op).await?;
        if let Some(bind) = binding {
            // `finish` still validates the original bind and installs its grants.
            self.bound.replace(Some((bind, value.clone())));
        }
        Ok(value)
    }

    async fn nested(&self, call: Call, parent: Option<CallId>) -> Result<Value, Fault> {
        let wire = if parent.is_some() {
            self.live.borrow().clone()
        } else {
            self.current().await?
        };
        wire.nested_call(call, parent).await
    }
}

impl RuntimeWorker for Installed {
    fn abort(&self) {
        self.closed.set(true);
        self.live.borrow().abort();
    }

    fn is_active(&self) -> bool {
        !self.closed.get() && self.live.borrow().is_active()
    }

    fn process_key(&self) -> usize {
        self.live.borrow().process_key()
    }

    fn is_busy(&self) -> bool {
        self.live.borrow().is_busy()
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
    use std::cell::Cell;

    struct Hook {
        active: Cell<bool>,
        calls: Rc<Cell<usize>>,
        changed: bool,
    }

    impl RuntimeWorker for Hook {
        fn abort(&self) {
            self.active.set(false);
        }
        fn is_active(&self) -> bool {
            self.active.get()
        }
        fn request(&self, op: Frame) -> RuntimeFuture<'_, Value> {
            Box::pin(async move {
                match op {
                    Frame::Hello(_) => {
                        Ok(json!({"protocol_version": PROTOCOL_VERSION, "capabilities": []}))
                    }
                    Frame::Bind(_) if self.changed => Ok(json!({"bound":["other"]})),
                    Frame::Bind(_) => Ok(json!({"bound":["before_block"]})),
                    Frame::Call(_) if self.active.get() => {
                        self.calls.set(self.calls.get() + 1);
                        if self.calls.get() > 1 {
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

    async fn interrupted_hook(change_binding: bool) -> (Box<dyn RuntimeWorker>, Rc<Cell<usize>>) {
        let calls = Rc::new(Cell::new(0));
        let count = calls.clone();
        let (peer, _) = start(
            move || {
                let calls = count.clone();
                Box::pin(async move {
                    Ok(Box::new(Hook {
                        active: Cell::new(true),
                        changed: change_binding && calls.get() > 0,
                        calls,
                    }) as Box<dyn RuntimeWorker>)
                })
            },
            Hello {
                protocol_version: PROTOCOL_VERSION,
                role: Role::Extension,
                limits: Object::new(),
            },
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
        assert_eq!(calls.get(), 1);
        (peer, calls)
    }

    #[tokio::test]
    async fn changed_binding_blocks_the_next_hook() {
        let (peer, calls) = interrupted_hook(true).await;
        let call = views::callback("before_block".into(), "s", Object::new()).unwrap();
        let err = peer.timed_call(call, 100).await.unwrap_err();
        assert!(err.message.contains("binding changed"));
        assert_eq!(calls.get(), 1);
    }

    #[tokio::test]
    async fn stopped_hook_recovers_only_on_next_call() {
        let (peer, calls) = interrupted_hook(false).await;
        let call = || views::callback("before_block".into(), "s", Object::new()).unwrap();
        peer.timed_call(call(), 100).await.unwrap();
        assert_eq!(calls.get(), 2);
        peer.abort();
        assert!(peer.timed_call(call(), 100).await.is_err());
        assert_eq!(calls.get(), 2);
    }
}
