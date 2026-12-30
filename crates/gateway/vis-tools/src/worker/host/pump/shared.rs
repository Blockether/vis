//! Package handles share a transport, not host services or call state.

use super::*;
use std::sync::Weak;
use vis_contract::worker::{Hello, HostOp, PACKAGES, Route};

#[derive(Default)]
pub(super) struct Lanes {
    pub(super) active: BTreeMap<String, Arc<Live>>,
    stopped: BTreeSet<String>,
}

type Packages = Mutex<Lanes>;

pub(super) enum Sharing {
    None,
    Process(Packages),
    Lane { process: Weak<Live>, name: String },
}

impl Sharing {
    pub(super) fn is_lane(&self) -> bool {
        matches!(self, Self::Lane { .. })
    }

    /// The package that each call of this worker names.
    pub(super) fn package(&self) -> Option<&str> {
        match self {
            Self::Lane { name, .. } => Some(name),
            Self::None | Self::Process(_) => None,
        }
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
            return Err(Fault::new(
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
        if !non_blank(&name, 128)
            || packages.active.contains_key(&name)
            || packages.stopped.contains(&name)
        {
            return Err(protocol());
        }
        let live = Arc::new(Live {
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
            process: Mutex::new(None),
            aborting: AtomicBool::new(false),
            host,
            namespace,
            role: Role::Extension,
            logs: None,
        });
        packages.active.insert(name.clone(), Arc::clone(&live));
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
        self.live.queue(Operation::Call(call), mode)
    }
}

impl RuntimeWorker for SharedPackage {
    fn abort(&self) {
        self.live.abort_package();
    }

    fn process_key(&self) -> usize {
        Arc::as_ptr(&self.owner.0).cast::<()>().addr()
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
            .is_ok_and(|state| !state.active.is_empty())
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
        self.live.queue(op, CallMode::Root)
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
        {
            let mut lanes = packages.lock().unwrap_or_else(PoisonError::into_inner);
            lanes.active.remove(name);
            lanes.stopped.insert(name.clone());
            // Replies carry only the process-wide id. Keep those ids, not the host.
            let mut state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
            process
                .state
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .retired
                .append(&mut state.retired);
            if calls.is_empty() && !lanes.active.is_empty() {
                return;
            }
        }
        let name = name.clone();
        let _ = thread::Builder::new()
            .name("vis-runtime-abort".into())
            .spawn(move || {
                if let Err(error) = calls
                    .into_iter()
                    .try_for_each(|call| process.cancel_closed_call(call, name.clone()))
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
        packages.active.is_empty() && !self.aborting.swap(true, Ordering::AcqRel)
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
        writer.send(&Request {
            id,
            op: Operation::Cancel {
                call,
                package: Some(name),
            },
        })
    }

    pub(super) fn route_package(
        self: &Arc<Self>,
        packages: &Packages,
        frame: Value,
    ) -> Result<(), Fault> {
        let Route { id, op, package } = Route::read(&frame).ok_or_else(protocol)?;
        if let Some(HostOp::HostCall) = op {
            let package = package
                .filter(|name| non_blank(name, 128))
                .ok_or_else(protocol)?;
            self.state
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .accept_reverse(id)?;
            let lanes = packages.lock().unwrap_or_else(PoisonError::into_inner);
            let lane = lanes.active.get(&package).cloned();
            let stopped = lane.is_none() && lanes.stopped.contains(&package);
            drop(lanes);
            if stopped {
                WorkerFrame::read(frame).ok_or_else(protocol)?;
                return self.reply(
                    id,
                    Err(Fault::new(
                        "tool_not_bound",
                        "The tool is not bound to this block.",
                    )),
                );
            }
            return lane.map_or_else(
                || {
                    self.reply(
                        id,
                        Err(Fault::new("unknown-target", "The package is not bound.")),
                    )
                },
                |lane| {
                    let frame = WorkerFrame::read(frame).ok_or_else(protocol)?;
                    lane.lane_frame(
                        lane.state.lock().unwrap_or_else(PoisonError::into_inner),
                        frame,
                    )
                },
            );
        }
        let frame = WorkerFrame::read(frame).ok_or_else(protocol)?;
        let lanes = packages.lock().unwrap_or_else(PoisonError::into_inner);
        let lane = lanes
            .active
            .values()
            .find(|lane| {
                let state = lane.state.lock().unwrap_or_else(PoisonError::into_inner);
                state.pending.contains_key(&id) || state.retired.contains(&id)
            })
            .cloned();
        let target = lane.as_ref().unwrap_or(self);
        // Pin routing until the target lock prevents retirement from moving this id.
        let state = target.state.lock().unwrap_or_else(PoisonError::into_inner);
        drop(lanes);
        target.lane_frame(state, frame)
    }
}

#[cfg(test)]
mod tests {
    use super::super::tests::{handshake, pipe_pair_sharing, request, wire_read, wire_send};
    use super::*;
    use crate::worker::host::HostFailure;
    use serde_json::json;

    /// A host of the package with this name, which serves only this service.
    struct Service(&'static str, HostService);

    impl HostCalls for Service {
        fn allows_extension_service(&self, service: HostService) -> bool {
            service == self.1
        }

        fn call(&self, request: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
            assert_eq!(request.caller.0, self.0);
            Ok(HostResult::value(self.0))
        }
    }

    #[test]
    fn dropped_package_releases_host_but_reserves_name() {
        let (live, mut peer) = pipe_pair_sharing(
            Role::Extension,
            Arc::new(Service("bootstrap", HostService::Setting)),
            Sharing::Process(Mutex::default()),
        );
        handshake(&live, &mut peer);
        let process = SharedExtension(Arc::new(Worker(live.clone())));
        let open = |name: &str| {
            process.package(
                name.into(),
                Arc::new(Service("test", HostService::Setting)),
                Namespace(name.into()),
                BTreeMap::new(),
            )
        };
        let sibling = open("sibling").unwrap();
        let lane = open("old").unwrap();
        let host = Arc::downgrade(&lane.live.host);
        drop(lane);
        assert!(host.upgrade().is_none());
        assert!(open("old").is_err());
        assert!(sibling.is_active());
        live.close(stopped());
    }

    #[test]
    fn late_replies_and_calls_on_a_stopped_package_leave_its_sibling_running() {
        let (live, mut peer) = pipe_pair_sharing(
            Role::Extension,
            Arc::new(Service("bootstrap", HostService::Setting)),
            Sharing::Process(Mutex::default()),
        );
        handshake(&live, &mut peer);
        let process = SharedExtension(Arc::new(Worker(live.clone())));
        let start = |name: &'static str, service: HostService| {
            let lane = process
                .package(
                    name.into(),
                    Arc::new(Service(name, service)),
                    Namespace(name.into()),
                    BTreeMap::new(),
                )
                .unwrap();
            lane.live.state.lock().unwrap().extension =
                Extension::Bound(BTreeSet::from(["example".into()]));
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
        let (first, call_a) = start("first", HostService::StateKeys);
        let id_a = wire_read(&mut peer)["id"].clone();
        let (second, call_b) = start("second", HostService::StateGet);
        let id_b = wire_read(&mut peer)["id"].clone();
        let reverse = |id, package, service| {
            json!({"id":id,"op":"host_call","package":package,
            "call":"call","service":service,"payload":null})
        };
        wire_send(&mut peer, reverse(1, "first", HostService::StateGet));
        assert_eq!(wire_read(&mut peer)["error"]["code"], "tool_not_bound");
        wire_send(&mut peer, reverse(2, "first", HostService::StateKeys));
        assert_eq!(wire_read(&mut peer)["value"], "first");
        first.abort();
        assert_eq!(call_a.join().unwrap().unwrap_err().code, "runtime-stopped");
        let cancel = wire_read(&mut peer);
        assert_eq!(cancel["op"], "cancel");
        assert_eq!(cancel["package"], "first");
        wire_send(&mut peer, json!({"id":cancel["id"], "value":null}));
        wire_send(&mut peer, json!({"id":id_a, "value":null}));
        wire_send(&mut peer, reverse(3, "first", HostService::StateKeys));
        assert_eq!(wire_read(&mut peer)["error"]["code"], "tool_not_bound");
        wire_send(&mut peer, reverse(4, "second", HostService::StateGet));
        assert_eq!(wire_read(&mut peer)["value"], "second");
        wire_send(&mut peer, json!({"id":id_b,"value":"finished"}));
        assert_eq!(call_b.join().unwrap().unwrap(), "finished");
        assert!(second.is_active());
        assert!(!first.is_active());
        live.close(stopped());
    }

    #[test]
    fn a_shared_worker_finds_the_package_before_it_reads_the_call() {
        let call = json!({"id":1,"op":"host_call","package":"old","call":"call",
            "service":"setting","payload":0});
        for (key, value, code) in [
            ("payload", json!(1), Some("tool_not_bound")),
            ("other", json!(1), None),
            ("call", json!(5), None),
            ("package", json!(null), None),
            ("package", json!(" "), None),
            ("package", json!("x".repeat(129)), None),
            ("package", json!("unknown"), Some("unknown-target")),
            ("id", json!(0), None),
            ("op", json!(null), None),
            ("op", json!({"host_call":null}), None),
        ] {
            let mut frame = call.clone();
            frame[key] = value;
            assert_eq!(refusal(&frame).as_deref(), code, "{frame}");
        }
        // The answer for an unknown package does not depend on the other fields.
        let frame = json!({"id":1,"op":"host_call","package":"unknown","call":5,"other":1});
        assert_eq!(refusal(&frame).as_deref(), Some("unknown-target"));
        assert_eq!(refusal(&json!([1, "host_call", "unknown"])), None);
    }

    /// The error code that a shared worker gets for `frame`. `None`: the frame stops the worker.
    fn refusal(frame: &Value) -> Option<String> {
        let (live, mut peer) = pipe_pair_sharing(
            Role::Extension,
            Arc::new(Service("bootstrap", HostService::Setting)),
            Sharing::Process(Mutex::default()),
        );
        handshake(&live, &mut peer);
        let process = SharedExtension(Arc::new(Worker(live.clone())));
        let open = |name: &str| {
            let host = Arc::new(Service("test", HostService::Setting));
            let scope = Namespace(name.into());
            process.package(name.into(), host, scope, BTreeMap::new())
        };
        let _sibling = open("sibling").unwrap();
        drop(open("old").unwrap());
        wire_send(&mut peer, frame.clone());
        let mut line = String::new();
        std::io::BufRead::read_line(&mut peer.0, &mut line).unwrap();
        live.close(stopped());
        let reply: Reply = serde_json::from_str(&line).ok()?;
        match reply {
            Reply::Value { .. } => panic!("{line}"),
            Reply::Error { error, .. } => Some(error.code),
        }
    }
}
