//! Package handles share a transport, not host services or call state.

use super::*;
use crate::runtime::{Hello, PACKAGES};
use std::sync::Weak;

type Packages = Mutex<BTreeMap<String, Arc<Live>>>;

pub(super) enum Sharing {
    None,
    Process(Packages),
    Lane { process: Weak<Live>, name: String },
}

impl Sharing {
    pub(super) fn is_lane(&self) -> bool {
        matches!(self, Self::Lane { .. })
    }
}

/// One extension process, launched with the grants of all its packages.
#[derive(Clone)]
pub struct SharedExtension(Arc<Worker>);

impl fmt::Debug for SharedExtension {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SharedExtension")
            .field("active", &self.0.is_active())
            .finish_non_exhaustive()
    }
}

impl SharedExtension {
    /// Start and negotiate once. Use a separate `PackageRuntime` if the worker
    /// does not advertise `packages`. The launcher's jail is not changed by bind.
    pub async fn start(runtime: PackageRuntime, hello: Hello) -> Result<Self, Fault> {
        let worker =
            off_thread(move || runtime.spawn(Role::Extension, Sharing::Process(Mutex::default())))
                .await?;
        let capabilities = worker.hello(hello).await?;
        if !capabilities.supports(PACKAGES) {
            return Err(fault(
                "unsupported",
                "The runtime cannot host several packages.",
            ));
        }
        Ok(Self(Arc::new(worker)))
    }

    /// Whether this process can still admit packages.
    pub fn is_active(&self) -> bool {
        self.0.is_active()
    }

    pub fn capabilities(&self) -> Result<Capabilities, Fault> {
        let state = self
            .0
            .0
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        state.capabilities.clone().ok_or_else(protocol)
    }

    /// Reserve a distinct package name. Bind it through the returned handle.
    /// Package names cannot be reused in the same process, even after stopping.
    pub fn package(
        &self,
        name: String,
        host: Arc<dyn HostCalls>,
        namespace: Namespace,
        environment: BTreeMap<String, String>,
    ) -> Result<SharedPackage, Fault> {
        let process = &self.0.0;
        let Sharing::Process(packages) = &process.sharing else {
            return Err(protocol());
        };
        let mut packages = packages.lock().unwrap_or_else(PoisonError::into_inner);
        if !self.is_active() {
            return Err(stopped());
        }
        if !valid_text(&name, 128) || packages.contains_key(&name) {
            return Err(protocol());
        }
        let live = Arc::new(Live {
            shut: process.shut.try_clone().map_err(io_fault)?,
            writer: Arc::clone(&process.writer),
            seq: Arc::clone(&process.seq),
            sharing: Sharing::Lane {
                process: Arc::downgrade(process),
                name: name.clone(),
            },
            state: Mutex::new(State {
                capabilities: Some(self.capabilities()?),
                ..State::default()
            }),
            callback_park: Mutex::default(),
            process: Mutex::new(None),
            aborting: AtomicBool::new(false),
            host,
            namespace,
            role: Role::Extension,
            startup_deadline: process.startup_deadline,
            evidence: None,
        });
        packages.insert(name.clone(), Arc::clone(&live));
        Ok(SharedPackage {
            name,
            environment,
            live,
            owner: self.clone(),
        })
    }
}

/// A package bound on a shared extension worker.
pub struct SharedPackage {
    name: String,
    environment: BTreeMap<String, String>,
    live: Arc<Live>,
    owner: SharedExtension,
}

impl fmt::Debug for SharedPackage {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SharedPackage")
            .field("name", &self.name)
            .finish_non_exhaustive()
    }
}

impl SharedPackage {
    fn queue_call(&self, mut call: Call, mode: CallMode) -> RuntimeFuture<'_, Value> {
        call.package = Some(self.name.clone());
        let live = Arc::clone(&self.live);
        off_thread(move || live.request_mode(Operation::Call(call), mode))
    }
}

impl RuntimeWorker for SharedPackage {
    fn abort(&self) {
        self.live.abort_package();
    }

    fn is_active(&self) -> bool {
        self.owner.is_active()
            && !self.live.aborting.load(Ordering::Acquire)
            && self.live.state.lock().is_ok_and(|state| !state.closed)
    }

    fn is_busy(&self) -> bool {
        self.live
            .state
            .lock()
            .is_ok_and(|state| state.active.is_some())
    }

    fn request(&self, mut op: Operation) -> RuntimeFuture<'_, Value> {
        #[expect(
            clippy::wildcard_enum_match_arm,
            reason = "a shared package accepts only its own bind, call, cancel and stop"
        )]
        match &mut op {
            Operation::Bind(bind) => {
                bind.package = Some(self.name.clone());
                bind.environment = Some(self.environment.clone());
            }
            Operation::Call(call) => call.package = Some(self.name.clone()),
            Operation::Cancel { package, .. } => *package = Some(self.name.clone()),
            Operation::Stop {} => {
                self.abort();
                return Box::pin(async { Ok(Value::Null) });
            }
            _ => return Box::pin(async { Err(protocol()) }),
        }
        let live = Arc::clone(&self.live);
        off_thread(move || live.request(op))
    }

    fn timed_call(&self, call: Call, timeout_ms: u64) -> RuntimeFuture<'_, Value> {
        self.queue_call(
            call,
            CallMode::Timed(Duration::from_millis(timeout_ms.min(10_800_000))),
        )
    }

    fn nested_call(&self, call: Call, parent: Option<CallId>) -> RuntimeFuture<'_, Value> {
        self.queue_call(call, CallMode::Nested(parent))
    }
}

impl Drop for SharedPackage {
    fn drop(&mut self) {
        self.abort();
    }
}

impl Live {
    pub(super) fn abort_package(&self) {
        let Sharing::Lane { process, name } = &self.sharing else {
            return;
        };
        if self.aborting.swap(true, Ordering::AcqRel) {
            return;
        }
        let calls = self.close_lane(&stopped());
        let Some(process) = process.upgrade() else {
            return;
        };
        let Sharing::Process(packages) = &process.sharing else {
            return;
        };
        let lane = packages
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(name)
            .cloned();
        let Some(lane) = lane else { return };
        let name = name.clone();
        let _ = thread::Builder::new()
            .name("vis-runtime-abort".into())
            .spawn(move || {
                if let Err(error) = calls
                    .into_iter()
                    .try_for_each(|call| lane.cancel_closed_call(call, name.clone()))
                {
                    process.close(error);
                    return;
                }
                if process.last_package_stopped() {
                    let _ = process.request(Operation::Stop {});
                    process.close(stopped());
                }
            });
    }

    fn last_package_stopped(&self) -> bool {
        let Sharing::Process(packages) = &self.sharing else {
            return false;
        };
        let packages = packages.lock().unwrap_or_else(PoisonError::into_inner);
        packages
            .values()
            .all(|lane| lane.aborting.load(Ordering::Acquire))
            && !self.aborting.swap(true, Ordering::AcqRel)
    }

    fn cancel_closed_call(&self, call: CallId, name: String) -> Result<(), Fault> {
        let mut writer = self.writer.lock().unwrap_or_else(PoisonError::into_inner);
        let seq = self
            .seq
            .load(Ordering::Relaxed)
            .checked_add(1)
            .ok_or_else(protocol)?;
        let id = FrameId::new(seq)
            .filter(|id| id.get() <= MAX_ID)
            .ok_or_else(protocol)?;
        self.seq.store(seq, Ordering::Relaxed);
        self.state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .retired
            .insert(id);
        send(
            &mut writer,
            &Request {
                id,
                op: Operation::Cancel {
                    call,
                    package: Some(name),
                },
            },
        )
    }

    pub(super) fn route_package(
        self: &Arc<Self>,
        packages: &Packages,
        frame: Value,
    ) -> Result<(), Fault> {
        let Value::Object(mut row) = frame else {
            return Err(protocol());
        };
        let id = row
            .get("id")
            .and_then(Value::as_u64)
            .filter(|id| *id <= MAX_ID)
            .and_then(FrameId::new)
            .ok_or_else(protocol)?;
        if row.get("op").and_then(Value::as_str) == Some("host_call") {
            let package = match row.remove("package") {
                Some(Value::String(name)) if valid_text(&name, 128) => name,
                _ => return Err(protocol()),
            };
            self.state
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .accept_reverse(id)?;
            let lane = packages
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .get(&package)
                .cloned();
            return lane.map_or_else(
                || {
                    self.reply(
                        id,
                        Err(fault("unknown-target", "The package is not bound.")),
                    )
                },
                |lane| lane.lane_frame(Value::Object(row)),
            );
        }
        let lane = packages
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .values()
            .find(|lane| {
                let state = lane.state.lock().unwrap_or_else(PoisonError::into_inner);
                state.pending.contains_key(&id) || state.retired.contains(&id)
            })
            .cloned();
        lane.as_ref().unwrap_or(self).lane_frame(Value::Object(row))
    }
}

#[cfg(test)]
mod tests {
    use super::super::tests::{handshake, request, socket_pair_sharing, wire_read, wire_send};
    use super::*;
    use crate::native::HostFailure;
    use serde_json::json;

    struct Service(&'static str);

    impl HostCalls for Service {
        fn allows_extension_service(&self, name: &str) -> bool {
            name == self.0
        }

        fn call(&self, request: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            assert_eq!(request.caller.0, self.0);
            Ok(HostResult::Value {
                value: json!(self.0),
            })
        }
    }

    #[test]
    fn late_replies_and_calls_on_a_stopped_package_leave_its_sibling_running() {
        let (live, mut peer) = socket_pair_sharing(
            Role::Extension,
            Arc::new(Service("bootstrap")),
            Sharing::Process(Mutex::default()),
        );
        handshake(&live, &mut peer);
        let process = SharedExtension(Arc::new(Worker(live.clone())));
        let start = |name: &'static str| {
            let lane = process
                .package(
                    name.into(),
                    Arc::new(Service(name)),
                    Namespace(name.into()),
                    BTreeMap::new(),
                )
                .unwrap();
            lane.live.state.lock().unwrap().extension_bound =
                Some(BTreeSet::from(["example".into()]));
            let call = Operation::Call(Call {
                package: Some(lane.name.clone()),
                call: CallId("call".into()),
                target: "example".into(),
                kind: CallKind::Tool,
                arguments: Default::default(),
                context: Default::default(),
            });
            let work = request(&lane.live, call);
            (lane, work)
        };
        let (first, call_a) = start("first");
        let id_a = wire_read(&mut peer)["id"].clone();
        let (second, call_b) = start("second");
        let id_b = wire_read(&mut peer)["id"].clone();
        let reverse = |id, package, service| {
            json!({"id":id,"op":"host_call","package":package,
            "call":"call","service":service,"payload":null})
        };
        wire_send(&mut peer, reverse(1, "first", "second"));
        assert_eq!(wire_read(&mut peer)["error"]["code"], "tool_not_bound");
        wire_send(&mut peer, reverse(2, "first", "first"));
        assert_eq!(wire_read(&mut peer)["value"], "first");
        first.abort();
        assert_eq!(call_a.join().unwrap().unwrap_err().code, "runtime-stopped");
        let cancel = wire_read(&mut peer);
        assert_eq!(cancel["op"], "cancel");
        assert_eq!(cancel["package"], "first");
        wire_send(&mut peer, json!({"id":cancel["id"], "value":null}));
        wire_send(&mut peer, json!({"id":id_a, "value":null}));
        wire_send(&mut peer, reverse(3, "first", "first"));
        assert_eq!(wire_read(&mut peer)["error"]["code"], "tool_not_bound");
        wire_send(&mut peer, reverse(4, "second", "second"));
        assert_eq!(wire_read(&mut peer)["value"], "second");
        wire_send(&mut peer, json!({"id":id_b,"value":"finished"}));
        assert_eq!(call_b.join().unwrap().unwrap(), "finished");
        assert!(second.is_active());
        assert!(!first.is_active());
        live.close(stopped());
    }
}
