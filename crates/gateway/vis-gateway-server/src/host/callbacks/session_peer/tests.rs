use super::*;
use serde_json::json;
use tokio::sync::Notify;
use vis_contract::{
    services::{Answer as Said, Error, SHELL, SHELL_WAIT, SessionCall, shell::ShellAnswer},
    shell::SettledShells,
};

mod revocation;

#[cfg(any(target_os = "macos", target_os = "linux"))]
mod transport;

#[test]
fn a_seal_checks_generation_eval_and_revision() {
    let ticket = Ticket {
        generation: 1,
        eval: 2,
        revision: 3,
    };
    for other in [
        Ticket {
            generation: 2,
            ..ticket
        },
        Ticket { eval: 3, ..ticket },
        Ticket {
            revision: 4,
            ..ticket
        },
    ] {
        assert_ne!(other, ticket);
    }
}

use std::sync::atomic::{AtomicBool, Ordering};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    Config, Ports as GatewayPorts,
    ports::{BoxFuture, Readiness, Spawner},
    services::{ApiFuture, Events, Services, ShellHost, WorkAnswer, WorkCall},
    store::{SessionFacts, Store, StoreFuture},
    testing::{CountedIds, ManualClock},
};

const TICKET: Ticket = Ticket {
    generation: 1,
    eval: 2,
    revision: 3,
};

struct StoreStub;
impl Store for StoreStub {
    fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async { Ok(None) })
    }
}

#[derive(Default)]
struct ActiveTurn(Notify);
impl vis_gateway_core::turns::Turns for ActiveTurn {
    fn wait_for_input<'a>(&'a self, sid: &'a str, activation: &'a str) -> BoxFuture<'a, ()> {
        assert!(self.active_activation(sid, activation));
        Box::pin(self.0.notified())
    }

    fn active_activation(&self, sid: &str, activation: &str) -> bool {
        (sid, activation) == ("session", "activation")
    }
}

struct LocalSpawner;
impl Spawner for LocalSpawner {
    fn spawn(&self, task: BoxFuture<'static, ()>) {
        tokio::spawn(task);
    }
}

type ViewLog = Vec<(String, vis_events::Kind, Value, bool)>;
#[derive(Default)]
struct Views(vis_events::Hub, Lock<ViewLog>);
impl Events for Views {
    fn hub(&self) -> &vis_events::Hub {
        &self.0
    }
    fn publish_view<'a>(
        &'a self,
        sid: Option<&'a str>,
        _: u64,
        payload: vis_events::Payload,
        durable: bool,
    ) -> ApiFuture<'a, ()> {
        self.1.lock().push((
            sid.unwrap_or_default().into(),
            payload.kind(),
            json!(payload),
            durable,
        ));
        Box::pin(async { Ok(()) })
    }
}

fn gateway() -> (Arc<Gateway>, Arc<ManualClock>, Arc<Views>) {
    gateway_with_store(Arc::new(StoreStub))
}

fn gateway_with_store(store: Arc<dyn Store>) -> (Arc<Gateway>, Arc<ManualClock>, Arc<Views>) {
    gateway_with_turn(store, Arc::new(ActiveTurn::default()))
}

fn gateway_with_turn(
    store: Arc<dyn Store>,
    turns: Arc<ActiveTurn>,
) -> (Arc<Gateway>, Arc<ManualClock>, Arc<Views>) {
    gateway_with(Services {
        store,
        turns,
        ..Services::default()
    })
}

fn gateway_with(services: Services) -> (Arc<Gateway>, Arc<ManualClock>, Arc<Views>) {
    let clock = Arc::new(ManualClock::new(1));
    let views = Arc::new(Views::default());
    let gateway = Gateway::with_services(
        Config::default(),
        GatewayPorts {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(LocalSpawner),
        },
        Readiness::Ready,
        Services {
            events: views.clone(),
            ..services
        },
    );
    (Arc::new(gateway), clock, views)
}

#[derive(Debug)]
enum Event {
    Park(u64, bool),
    End(u64, Answer),
}
struct FakeReply(u64, mpsc::UnboundedSender<Event>, bool);
impl Reply for FakeReply {
    fn whole_attachments(&self) -> bool {
        self.2
    }
    fn live(&self) -> bool {
        true
    }
    fn waiting(&self, waiting: bool) {
        let _ = self.1.send(Event::Park(self.0, waiting));
    }
    fn finish(self: Box<Self>, result: Result<Output, ApiError>) {
        let result = result.map(|value| match value {
            Output::Value(value) => value,
            #[cfg(any(target_os = "macos", target_os = "linux", windows))]
            Output::Prepared(_) => unreachable!(),
        });
        let _ = self.1.send(Event::End(self.0, result));
    }
}

/// A list gives the arguments by place, an object by name.
fn arguments(args: Value) -> Arguments {
    match args {
        Value::Array(args) => args.into(),
        Value::Object(args) => args.into(),
        other => panic!("no arguments: {other}"),
    }
}

fn send(bridge: &Bridge, tx: &mpsc::UnboundedSender<Event>, id: u64, tool: &str, args: Value) {
    bridge.invoke(
        Invoke {
            ticket: TICKET,
            id,
            tool: tool.into(),
            args: arguments(args),
            fold_span: None,
        },
        Box::new(FakeReply(id, tx.clone(), false)),
    );
}

async fn event(rx: &mut mpsc::UnboundedReceiver<Event>) -> Event {
    tokio::time::timeout(Duration::from_secs(3), rx.recv())
        .await
        .unwrap()
        .unwrap()
}

async fn finish(rx: &mut mpsc::UnboundedReceiver<Event>) -> (u64, Answer) {
    loop {
        if let Event::End(id, result) = event(rx).await {
            return (id, result);
        }
    }
}

struct Echo {
    release: SyncMutex<std::sync::mpsc::Receiver<()>>,
    started: mpsc::UnboundedSender<String>,
}
impl SessionCalls for Echo {
    fn call(
        &self,
        request: SessionRequest,
        _: CallbackCancel,
    ) -> Result<Result<Said, Error>, HostFailure> {
        let source = match request.call.map_err(|_| HostFailure)? {
            SessionCall::Show(show) => show.path,
            SessionCall::Edit(edit) => edit.path,
            SessionCall::ReadAttachment(target) => target.name,
            SessionCall::Shell(launch) => launch.command,
            other => panic!("no fake for {other:?}"),
        };
        let _ = self.started.send(source.clone());
        if source == "slow" {
            self.release
                .lock()
                .unwrap()
                .recv_timeout(Duration::from_secs(3))
                .map_err(|_| HostFailure)?;
        }
        Ok(Ok(Said::Text(if source == "large.wav" {
            "YWJj".repeat(566_092)
        } else {
            source
        })))
    }
}

#[cfg(feature = "identity-bootstrap")]
#[tokio::test]
async fn a_removal_waits_for_a_callback_reply() {
    struct Checked(tokio::sync::oneshot::Sender<bool>);
    impl Reply for Checked {
        fn live(&self) -> bool {
            true
        }
        fn waiting(&self, _: bool) {}
        fn finish(self: Box<Self>, result: Result<Output, ApiError>) {
            let _ = self
                .0
                .send(result.is_ok() && crate::host::runtime::member::is_handing_over());
        }
    }
    let (gw, _, _) = gateway();
    let (_release, held) = std::sync::mpsc::channel();
    let (started, _running) = mpsc::unbounded_channel();
    let bridge = worker(
        &gw,
        Arc::new(Echo {
            release: SyncMutex::new(held),
            started,
        }),
        Arc::new(AtomicBool::new(true)),
    );
    let (sent, received) = tokio::sync::oneshot::channel();
    bridge.invoke(
        Invoke {
            ticket: TICKET,
            id: 1,
            tool: "show".into(),
            args: arguments(json!({"path":"fast"})),
            fold_span: None,
        },
        Box::new(Checked(sent)),
    );
    assert!(received.await.unwrap());
}

struct NoNative;
impl SessionCalls for NoNative {
    fn call(
        &self,
        _: SessionRequest,
        _: CallbackCancel,
    ) -> Result<Result<Said, Error>, HostFailure> {
        Err(HostFailure)
    }
}

/// The one shell of a wait still runs.
struct PendingShell;
impl SessionCalls for PendingShell {
    fn call(
        &self,
        request: SessionRequest,
        _: CallbackCancel,
    ) -> Result<Result<Said, Error>, HostFailure> {
        assert!(matches!(request.call, Ok(SessionCall::ShellWait(_))));
        Ok(Ok(Said::Shell(ShellAnswer::Settled(SettledShells::new(
            vec![],
            vec![0],
            vec![],
        )))))
    }
}

fn setup(gw: &Arc<Gateway>, native: Arc<dyn SessionCalls>) -> (Bridge, ScopeControl, Arc<Catalog>) {
    setup_with(gw, native, None)
}

fn setup_with(
    gw: &Arc<Gateway>,
    native: Arc<dyn SessionCalls>,
    installed: Option<Arc<crate::host::extensions::Installed>>,
) -> (Bridge, ScopeControl, Arc<Catalog>) {
    let bindings = Bindings {
        installed,
        ..Bindings::from_client(gw, "session")
    };
    let catalog = crate::host::runtime::catalog::CatalogCache::default()
        .resolve(
            &bindings,
            crate::host::runtime::catalog::Declarations::capture(&bindings, None),
            true,
        )
        .unwrap();
    let (bridge, scope) = start(super::Ports {
        gateway: Arc::downgrade(gw),
        session: "session".into(),
        activation: "activation".into(),
        namespace: Namespace("ns".into()),
        bindings,
        native,
        view_owner: "gen".into(),
    });
    (bridge, scope, catalog)
}

fn worker(gw: &Arc<Gateway>, native: Arc<dyn SessionCalls>, active: Arc<AtomicBool>) -> Bridge {
    let (bridge, scope, catalog) = setup(gw, native);
    scope.set(Some(EvalScope {
        ticket: TICKET,
        block: CallId("block".into()),
        catalog,
        current: Arc::new(move || active.load(Ordering::SeqCst)),
        stopped: Arc::new(|| false),
    }));
    bridge
}

#[tokio::test]
async fn steering_returns_pending_shells_without_cancelling_or_restarting_them() {
    async {
        let turn = Arc::new(ActiveTurn::default());
        let (gw, _, _) = gateway_with_turn(Arc::new(StoreStub), turn.clone());
        let bridge = worker(&gw, Arc::new(PendingShell), Arc::new(AtomicBool::new(true)));
        let (tx, mut rx) = mpsc::unbounded_channel();
        let args = json!({"handles":[{"id":"p1", "token":"own"}],"timeout":30,"steerable":true});
        send(&bridge, &tx, 1, SHELL_WAIT, args.clone());
        loop {
            match event(&mut rx).await {
                Event::Park(1, true) => break,
                Event::Park(1, false) => continue,
                other => panic!("expected a parked shell wait, got {other:?}"),
            }
        }
        turn.0.notify_one();
        let (id, reply) = finish(&mut rx).await;
        assert_eq!(id, 1);
        assert_eq!(
            reply.unwrap(),
            json!({"done":[],"pending":[0],"finished":[],"steered":true})
        );
        // A subprocess wait must not return a false exit or spin on queued input.
        turn.0.notify_one();
        let mut strict = args;
        strict.as_object_mut().unwrap().remove("steerable");
        strict["timeout"] = json!(0.08);
        send(&bridge, &tx, 2, SHELL_WAIT, strict);
        assert_eq!(
            finish(&mut rx).await.1.unwrap(),
            json!({"done":[],"pending":[0],"finished":[]})
        );
    }
    .await;
}

#[tokio::test]
async fn only_a_stop_ends_the_shell_that_the_block_awaits() {
    struct Shells(mpsc::UnboundedSender<(String, WorkCall)>);
    impl ShellHost for Shells {
        fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
            self.0.send((session, call)).unwrap();
            Box::pin(async { Ok(WorkAnswer::Ended) })
        }
    }
    let (work, mut stopped) = mpsc::unbounded_channel();
    let (gw, _, _) = gateway_with(Services {
        shell: Arc::new(Shells(work)),
        turns: Arc::new(ActiveTurn::default()),
        ..Services::default()
    });
    let (bridge, scope, catalog) = setup(&gw, Arc::new(PendingShell));
    let is_stopped = Arc::new(AtomicBool::new(false));
    let stop = is_stopped.clone();
    scope.set(Some(EvalScope {
        ticket: TICKET,
        block: CallId("block".into()),
        catalog,
        current: Arc::new(|| true),
        stopped: Arc::new(move || stop.load(Ordering::SeqCst)),
    }));
    let (tx, mut rx) = mpsc::unbounded_channel();
    let parked = async |rx: &mut mpsc::UnboundedReceiver<Event>, ids: &[u64]| {
        let mut left = ids.to_vec();
        while !left.is_empty() {
            if let Event::Park(id, true) = event(rx).await {
                left.retain(|other| *other != id);
            }
        }
    };
    let wait = |id: u64, shells: &[&str]| {
        let handles: Vec<_> = shells
            .iter()
            .map(|id| json!({"id":id,"token":"own"}))
            .collect();
        let args = json!({"handles":handles,"timeout":600,"steerable":true});
        send(&bridge, &tx, id, SHELL_WAIT, args);
    };

    let settled = async || {
        let is_open = || !bridge.pending.lock().unwrap().is_empty();
        while is_open() {
            tokio::time::sleep(Duration::from_millis(1)).await;
        }
    };

    // A cancelled await and the time limit of the block leave the shell running.
    wait(1, &["p1"]);
    parked(&mut rx, &[1]).await;
    bridge.cancel(TICKET, 1);
    settled().await;
    assert!(stopped.try_recv().is_err());

    // A gather is one wait for each command. `bash.wait` watches several and leaves them.
    wait(2, &["p1"]);
    wait(3, &["p2"]);
    wait(4, &["p3", "p4"]);
    parked(&mut rx, &[2, 3, 4]).await;
    is_stopped.store(true, Ordering::SeqCst);
    for id in [2, 3, 4] {
        bridge.cancel(TICKET, id);
    }
    settled().await;
    let mut ended = Vec::new();
    while let Ok((session, WorkCall::WaiterEnded(ids))) = stopped.try_recv() {
        assert_eq!(session, "session");
        ended.extend(ids);
    }
    ended.sort();
    assert_eq!(ended, ["p1", "p2"]);
}

/// User report: a test run of more than 300 s was cut and its result was lost.
#[tokio::test]
async fn a_tool_with_its_own_timeout_holds_the_block_clock() {
    use crate::host::extensions::Installed;
    use vis_contract::worker::Operation;
    use vis_tools::worker::runtime::{RuntimeFuture, RuntimeWorker};
    struct Runner(Arc<Notify>);
    impl RuntimeWorker for Runner {
        fn abort(&self) {}
        fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
            Box::pin(async {
                self.0.notified().await;
                Ok(json!("passed"))
            })
        }
    }
    let (turn, ended) = (Arc::new(ActiveTurn::default()), Arc::new(Notify::new()));
    let (gw, _, _) = gateway_with_turn(Arc::new(StoreStub), turn.clone());
    let tools = json!([
        {"id":"run_tests","parameters":[{"name":"timeout","type":"number","default":900}]},
        {"id":"format","parameters":[]},
    ]);
    let (bridge, scope, catalog) = setup_with(
        &gw,
        Arc::new(NoNative),
        Some(Arc::new(Installed::fixture(
            tools,
            Box::new(Runner(ended.clone())),
        ))),
    );
    scope.set(Some(EvalScope {
        ticket: TICKET,
        block: CallId("block".into()),
        catalog,
        current: Arc::new(|| true),
        stopped: Arc::new(|| false),
    }));
    let (tx, mut rx) = mpsc::unbounded_channel();

    // The clock stands still until the tool ends.
    send(&bridge, &tx, 1, "fixture/run_tests", json!({}));
    assert!(matches!(event(&mut rx).await, Event::Park(1, true)));
    ended.notify_one();
    assert!(matches!(event(&mut rx).await, Event::Park(1, false)));
    assert_eq!(finish(&mut rx).await.1.unwrap(), "passed");

    // It runs again when the tool is past its limit or a message waits for the turn.
    send(
        &bridge,
        &tx,
        2,
        "fixture/run_tests",
        json!({"timeout":0.05}),
    );
    assert!(matches!(event(&mut rx).await, Event::Park(2, true)));
    assert!(matches!(event(&mut rx).await, Event::Park(2, false)));
    ended.notify_one();
    assert_eq!(finish(&mut rx).await.1.unwrap(), "passed");
    send(&bridge, &tx, 3, "fixture/run_tests", json!({}));
    assert!(matches!(event(&mut rx).await, Event::Park(3, true)));
    turn.0.notify_one();
    assert!(matches!(event(&mut rx).await, Event::Park(3, false)));
    ended.notify_one();
    assert_eq!(finish(&mut rx).await.1.unwrap(), "passed");

    // A tool without a limit of its own gets the time of the block.
    send(&bridge, &tx, 4, "fixture/format", json!({}));
    ended.notify_one();
    assert!(matches!(event(&mut rx).await, Event::Park(4, false)));
    assert_eq!(finish(&mut rx).await.1.unwrap(), "passed");
}

#[tokio::test]
async fn attachment_chunks_fit_the_wire_and_read_the_file_once() {
    async {
        let (gw, _, _) = gateway();
        let (_, held) = std::sync::mpsc::channel();
        let (started, mut running) = mpsc::unbounded_channel();
        let bridge = worker(
            &gw,
            Arc::new(Echo {
                release: SyncMutex::new(held),
                started,
            }),
            Arc::new(AtomicBool::new(true)),
        );
        let (tx, mut rx) = mpsc::unbounded_channel();
        let mut target = json!("large.wav");
        let mut data = String::new();
        for id in 1..10 {
            send(
                &bridge,
                &tx,
                id,
                "read_attachment",
                json!({"target":target}),
            );
            let result = finish(&mut rx).await.1.unwrap();
            assert!(result.to_string().len() <= 1 << 20);
            if let Some(last) = result.as_str() {
                data.push_str(last);
                break;
            }
            data.push_str(result["data"].as_str().unwrap());
            target = json!({"__vis_attachment_next__":result["__vis_attachment_next__"]});
        }
        assert_eq!(data, "YWJj".repeat(566_092));
        assert_eq!(running.try_recv().unwrap(), "large.wav");
        bridge.invoke(
            Invoke {
                ticket: TICKET,
                id: 11,
                tool: "read_attachment".into(),
                args: arguments(json!({"target":"large.wav"})),
                fold_span: None,
            },
            Box::new(FakeReply(11, tx.clone(), true)),
        );
        let whole = finish(&mut rx).await.1.unwrap();
        assert_eq!(whole.as_str(), Some(data.as_str()));
        assert_eq!(running.try_recv().unwrap(), "large.wav");
        assert!(running.try_recv().is_err());
        send(
            &bridge,
            &tx,
            10,
            "read_attachment",
            json!({"target":target}),
        );
        assert!(finish(&mut rx).await.1.is_err());
    }
    .await;
}

#[tokio::test]
async fn fake_peer_replies_out_of_order_and_rechecks_lost_grants() {
    async {
        let (gw, _, _) = gateway();
        let active = Arc::new(AtomicBool::new(true));
        let (release, held) = std::sync::mpsc::channel();
        let (started, mut running) = mpsc::unbounded_channel();
        let bridge = worker(
            &gw,
            Arc::new(Echo {
                release: SyncMutex::new(held),
                started,
            }),
            active.clone(),
        );
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(&bridge, &tx, 1, "show", json!(["slow"]));
        assert_eq!(running.recv().await.as_deref(), Some("slow"));
        send(&bridge, &tx, 2, "show", json!({"path":"fast"}));
        let (id, result) = finish(&mut rx).await;
        assert_eq!((id, result.unwrap()), (2, json!("fast")));
        assert_eq!(running.recv().await.as_deref(), Some("fast"));
        active.store(false, Ordering::SeqCst);
        release.send(()).unwrap();
        let (id, result) = finish(&mut rx).await;
        assert_eq!((id, result.unwrap_err().status), (1, 409));
        send(&bridge, &tx, 3, "show", json!({"path":"third"}));
        let (id, result) = finish(&mut rx).await;
        assert_eq!((id, result.unwrap_err().status), (3, 409));
        assert!(running.try_recv().is_err());
    }
    .await;
}

#[tokio::test]
async fn replacing_eval_scope_does_not_adopt_an_in_flight_result() {
    async {
        let (gw, _, _) = gateway();
        let (release, held) = std::sync::mpsc::channel();
        let (started, mut running) = mpsc::unbounded_channel();
        let (bridge, scope, catalog) = setup(
            &gw,
            Arc::new(Echo {
                release: SyncMutex::new(held),
                started,
            }),
        );
        let install = |block: &str| {
            scope.set(Some(EvalScope {
                ticket: TICKET,
                block: CallId(block.into()),
                catalog: catalog.clone(),
                current: Arc::new(|| true),
                stopped: Arc::new(|| false),
            }))
        };
        install("first");
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(&bridge, &tx, 1, "show", json!({"path":"slow"}));
        assert_eq!(running.recv().await.as_deref(), Some("slow"));
        install("second");
        release.send(()).unwrap();
        let (id, result) = finish(&mut rx).await;
        assert_eq!((id, result.unwrap_err().status), (1, 409));
        send(&bridge, &tx, 2, "show", json!({"path":"fast"}));
        assert_eq!(finish(&mut rx).await.1.unwrap(), json!("fast"));
    }
    .await;
}

// The store maps the upload route's UUID to this worker's canonical test session.
struct BrowserStore;
impl Store for BrowserStore {
    fn space_list(
        &self,
        _: Option<String>,
        _: vis_gateway_core::store::ArchiveFilter,
    ) -> StoreFuture<'_, Vec<vis_gateway_core::store::Space>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    fn session_get(&self, sid: String) -> StoreFuture<'_, Option<SessionFacts>> {
        use vis_gateway_core::store::SessionRecord;
        Box::pin(async move {
            Ok(Some(SessionFacts {
                session: SessionRecord {
                    id: "session".into(),
                    kind: "main".into(),
                    channel: "tui".into(),
                    runtime_id: "fixture".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 1,
                    created_at: 0,
                    owner_id: Some(
                        if sid == "245ade54-9f62-4e8d-ae2b-7ca1c8b53759" {
                            "member"
                        } else {
                            "local"
                        }
                        .into(),
                    ),
                    project_id: None,
                    project_position: 0,
                    space_ids: vec!["space".into()],
                    favorite_rank: None,
                    archived_at: None,
                    origin: None,
                    imported_from: None,
                    provider: None,
                    project_name: None,
                    model_pref: None,
                    forked_from: None,
                },
                root: None,
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
                project_epoch: 0,
                team: vis_contract::agents::TeamCounts::default(),
            }))
        })
    }
}

struct CaptureScreenshot(Vec<u8>, AtomicBool);
impl SessionCalls for CaptureScreenshot {
    fn call(
        &self,
        request: SessionRequest,
        _: CallbackCancel,
    ) -> Result<Result<Said, Error>, HostFailure> {
        use vis_contract::{
            services::{
                Printed,
                attachments::{FileRow, PendingFile, SessionFile, Source},
            },
            turns::{AttachmentAudience, TurnAttachmentSource},
        };
        let Ok(SessionCall::Attach(attach)) = request.call else {
            panic!("expected screenshot upload")
        };
        assert_eq!(attach.source, Source::Bytes(self.0.clone()));
        assert_eq!(attach.media_type.as_deref(), Some("image/png"));
        assert_eq!(attach.audience, AttachmentAudience::Both);
        assert!(!self.1.swap(true, Ordering::AcqRel));
        Ok(Ok(Said::Attached(Printed::silent(SessionFile::Pending(
            PendingFile {
                file: FileRow {
                    id: "image".into(),
                    source: TurnAttachmentSource::Tool,
                    filename: attach.filename,
                    version: 1,
                    media_type: "image/png".into(),
                    kind: "image".into(),
                    size: i64::try_from(self.0.len()).unwrap(),
                    position: 0,
                    turn_id: "turn".into(),
                },
                tool_call_id: request.id.to_string(),
                is_pending: true,
                audience: attach.audience,
                reference: None,
            },
        )))))
    }
}

fn register_browser(gw: &Gateway) {
    use vis_contract::{
        extensions::{
            Callable, CallableParameter, ClientExtension, ClientExtensions, ClientTool, ToolTag,
        },
        open::Object,
        runtime::ParameterKind,
    };
    // The Companion declares ordinary client symbols. The catalog binds positional values.
    use vis_tools::browser::Tool;
    let symbol = |tool: &Tool| {
        let name = tool.wire();
        let fields = tool
            .fields()
            .iter()
            .map(|field| field.wire())
            .collect::<Vec<_>>();
        let scalar = Object::from_iter([
            ("kind".into(), "scalar".into()),
            ("name".into(), "str".into()),
        ]);
        let parameters = fields
            .iter()
            .map(|&field| CallableParameter {
                name: field.into(),
                r#type: scalar.clone(),
                required: true,
                has_default: false,
                default_is_none: false,
                default_source: None,
                kind: ParameterKind::PositionalOrKeyword,
            })
            .collect();
        let contract = Callable {
            version: 1,
            name: name.into(),
            tag: ToolTag::Mutation,
            description: name.into(),
            signature: format!("({})", fields.join(", ")),
            parameters,
            returns: scalar,
        };
        ClientTool::new(
            name.into(),
            contract.tag,
            false,
            name.into(),
            contract,
            fields.iter().map(|&field| field.into()).collect(),
            false,
        )
    };
    let manifest = ClientExtensions {
        extensions: vec![ClientExtension::new(
            "browser".into(),
            "Browser".into(),
            "browser".into(),
            Tool::ALL.iter().map(symbol).collect(),
        )],
    };
    gw.services()
        .client_extensions
        .register(
            "session".into(),
            "companion".into(),
            serde_json::to_value(manifest).unwrap(),
            &vis_gateway_core::extensions::Names::default(),
        )
        .unwrap();
}

#[tokio::test]
async fn browser_nested_calls_stay_on_the_requested_tab() {
    use vis_contract::extensions::ClientCallResultSuccess;
    let (gw, _, _) = gateway_with_store(Arc::new(BrowserStore));
    register_browser(&gw);
    let registry = &gw.services().client_extensions;
    let attached = Arc::new(CaptureScreenshot(Vec::new(), AtomicBool::new(false)));
    let bridge = worker(&gw, attached, Arc::new(AtomicBool::new(true)));
    let (tx, mut rx) = mpsc::unbounded_channel();
    send(
        &bridge,
        &tx,
        1,
        "browser.fill",
        vec!["tab-a", "#selector", "Gdańsk"].into(),
    );
    assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 400);
    assert!(
        registry
            .pending("session", "companion")
            .unwrap()
            .calls
            .is_empty()
    );
    let url = "https://example.test/";
    for (id, name, args, expected) in [
        (2, "browser.tabs.open", vec![url], "tab-a"),
        (
            3,
            "browser.fill",
            vec!["tab-a", "input_1", "Gdańsk"],
            "Filled.",
        ),
    ] {
        send(&bridge, &tx, id, name, args.into());
        let step = event(&mut rx).await;
        assert!(
            matches!(step, Event::Park(call, true) if call == id),
            "{step:?}"
        );
        let pending = registry.pending("session", "companion").unwrap();
        let [call] = &pending.calls[..] else {
            panic!("expected one browser call")
        };
        assert_eq!(call.name, name);
        assert!(call.args.is_empty());
        if id == 2 {
            assert_eq!(call.kwargs.get("url").unwrap(), url);
        } else {
            assert_eq!(call.kwargs.get("tab").unwrap(), "tab-a");
            assert_eq!(call.kwargs.get("ref").unwrap(), "input_1");
            assert_eq!(call.kwargs.get("text").unwrap(), "Gdańsk");
        }
        let mut answer = ClientCallResultSuccess::new(Some(expected.into()));
        answer.attachments = Some(vec!["unexpected".into()]);
        assert_eq!(
            registry
                .result("session", "companion", &call.id, answer.clone().into())
                .unwrap_err()
                .status,
            400
        );
        answer.attachments = None;
        registry
            .result("session", "companion", &call.id, answer.into())
            .unwrap();
        assert_eq!(finish(&mut rx).await.1.unwrap(), expected);
    }
}

#[tokio::test]
async fn browser_screenshot_attaches_one_valid_png_once() {
    use vis_contract::extensions::ClientCallResultSuccess;
    use vis_tools::browser::Tool;
    let (gw, _, _) = gateway_with_store(Arc::new(BrowserStore));
    register_browser(&gw);
    let registry = &gw.services().client_extensions;
    let mut png = std::io::Cursor::new(Vec::new());
    image::DynamicImage::new_rgba8(2, 1)
        .write_to(&mut png, image::ImageFormat::Png)
        .unwrap();
    let png = png.into_inner();
    let request =
        vis_gateway_core::Request::new("POST", "/?filename=browser.png&media_type=image%2Fpng")
            .with_body(png.clone());
    let upload = gw
        .stage_session_upload("00000000-0000-4000-8000-000000000033", &request)
        .await
        .unwrap();
    let invalid =
        vis_gateway_core::Request::new("POST", "/?filename=bad.png&media_type=image%2Fpng")
            .with_body(vec![1, 2, 3]);
    let invalid = gw
        .stage_session_upload("00000000-0000-4000-8000-000000000033", &invalid)
        .await
        .unwrap();
    let attached = Arc::new(CaptureScreenshot(png, AtomicBool::new(false)));
    let bridge = worker(&gw, attached.clone(), Arc::new(AtomicBool::new(true)));
    let (tx, mut rx) = mpsc::unbounded_channel();
    for (id, upload_id) in [
        (4, "missing"),
        (5, invalid.upload_id.as_str()),
        (6, upload.upload_id.as_str()),
    ] {
        send(
            &bridge,
            &tx,
            id,
            Tool::Screenshot.wire(),
            vec!["tab-a"].into(),
        );
        assert!(matches!(event(&mut rx).await,Event::Park(call,true) if call==id));
        let pending = registry.pending("session", "companion").unwrap();
        let [call] = pending.calls.as_slice() else {
            panic!("expected screenshot call")
        };
        let mut answer = ClientCallResultSuccess::new(Some("Captured".into()));
        let report = |answer: ClientCallResultSuccess| {
            registry.result("session", "companion", &call.id, answer.into())
        };
        assert_eq!(report(answer.clone()).unwrap_err().status, 400);
        answer.attachments = Some(vec![upload_id.into(), "other".into()]);
        assert_eq!(report(answer.clone()).unwrap_err().status, 400);
        answer.attachments = Some(vec![upload_id.into()]);
        report(answer.clone()).unwrap();
        report(answer).unwrap();
        let (_, result) = finish(&mut rx).await;
        if id == 6 {
            assert_eq!(result.unwrap(), "Captured");
            assert!(attached.1.load(Ordering::Acquire));
        } else {
            assert_eq!(result.unwrap_err().status, 400);
            assert!(!attached.1.load(Ordering::Acquire));
        }
    }
}

#[tokio::test]
async fn client_grant_revocation_rejects_later_calls_in_the_same_eval() {
    async {
        let (gw, _, _) = gateway();
        let registry = &gw.services().client_extensions;
        let manifest = json!({"extensions":[{"name":"fixture","description":"Fixture extension.","alias":"fixture","symbols":[{
            "name":"fixture.echo","tag":"observation","hidden":false,"doc":"Echo text.","varargs":false,
            "contract":{"version":1,"name":"fixture.echo","tag":"observation","description":"Echo text.","signature":"(text)","parameters":[],"returns":{"kind":"any","name":"Any"}},"params":["text"]
        }]}]});
        let register = |owner: &str| registry.register("session".into(), owner.into(), manifest.clone(), &vis_gateway_core::extensions::Names::default()).unwrap();
        register("original");
        let (_, held) = std::sync::mpsc::channel();
        let (started, _) = mpsc::unbounded_channel();
        let bridge = worker(&gw, Arc::new(Echo { release: SyncMutex::new(held), started }), Arc::new(AtomicBool::new(true)));
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(&bridge, &tx, 1, "fixture.echo", json!({}));
        assert!(matches!(event(&mut rx).await, Event::Park(1, true)));
        let pending = registry.pending("session", "original").unwrap();
        let call = &pending.calls[0];
        assert_eq!(call.name, "fixture.echo");
        let answer = vis_contract::extensions::ClientCallResultSuccess::new(Some(json!(42)));
        registry.result("session", "original", &call.id, answer.into()).unwrap();
        assert_eq!(finish(&mut rx).await.1.unwrap(), json!(42));
        registry.detach_owned("session", "original").unwrap();
        register("replacement");
        send(&bridge, &tx, 2, "fixture.echo", json!({}));
        assert!(matches!(event(&mut rx).await, Event::Park(2, false)));
        assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 403);
        assert!(registry.pending("session", "replacement").unwrap().calls.is_empty());
    }.await;
}

#[tokio::test]
async fn native_mutations_follow_arrival_order_without_blocking_independent_reads() {
    async {
        let (gw, _, _) = gateway();
        let (release, held) = std::sync::mpsc::channel();
        let (started, mut running) = mpsc::unbounded_channel();
        let bridge = worker(
            &gw,
            Arc::new(Echo {
                release: SyncMutex::new(held),
                started,
            }),
            Arc::new(AtomicBool::new(true)),
        );
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(
            &bridge,
            &tx,
            1,
            "edit",
            json!({"path":"slow","old":"a","new":"b"}),
        );
        assert_eq!(running.recv().await.as_deref(), Some("slow"));
        send(
            &bridge,
            &tx,
            2,
            "edit",
            json!({"path":"second","old":"b","new":"c"}),
        );
        send(
            &bridge,
            &tx,
            3,
            "edit",
            json!({"path":"third","old":"c","new":"d"}),
        );
        send(&bridge, &tx, 4, "show", json!({"path":"read"}));
        assert_eq!(finish(&mut rx).await.0, 4);
        assert_eq!(running.try_recv().unwrap(), "read");
        send(
            &bridge,
            &tx,
            5,
            SHELL,
            json!({"options":{"command":"shell"}}),
        );
        assert_eq!(finish(&mut rx).await.0, 5);
        assert_eq!(running.try_recv().unwrap(), "shell");
        assert!(running.try_recv().is_err());
        release.send(()).unwrap();
        for id in 1..=3 {
            // The next operation may finish before the previous reply is sent.
            let (_, result) = finish(&mut rx).await;
            assert!(result.is_ok(), "mutation {id}: {result:?}");
        }
        assert_eq!(running.try_recv().unwrap(), "second");
        assert_eq!(running.try_recv().unwrap(), "third");
    }
    .await;
}

#[tokio::test]
async fn full_admission_does_not_open_wait_credit() {
    let (queue, receiver) = mpsc::channel(IN_FLIGHT);
    let bridge = Bridge {
        send: queue,
        pending: Pending::default(),
    };
    let (tx, mut rx) = mpsc::unbounded_channel();
    for id in 1..=IN_FLIGHT as u64 + 1 {
        send(&bridge, &tx, id, "ask_form", json!({"request":{}}));
    }
    let Event::End(id, result) = event(&mut rx).await else {
        panic!("a queue is not an external wait")
    };
    assert_eq!(
        (id, result.unwrap_err().status),
        (IN_FLIGHT as u64 + 1, 429)
    );
    drop(receiver);
    assert!(bridge.pending.lock().unwrap().is_empty());
}

#[tokio::test]
async fn steering_returns_the_open_app_without_consuming_events() {
    async {
        let turn = Arc::new(ActiveTurn::default());
        let (gw, _, _) = gateway_with_turn(Arc::new(StoreStub), turn.clone());
        let (_, held) = std::sync::mpsc::channel();
        let (started, _) = mpsc::unbounded_channel();
        let bridge = worker(&gw, Arc::new(Echo { release: SyncMutex::new(held), started }), Arc::new(AtomicBool::new(true)));
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(&bridge, &tx, 1, "app.open", json!({"view":{"title":"Watcher","placement":"attachment","nodes":[{"id":"label","type":"heading","text":"Hello"}]}}));
        let opened = finish(&mut rx).await.1.unwrap();
        send(&bridge, &tx, 2, "app.operation", json!({"view_id":opened["view_id"],"operation":"watch","options":{"after_seq":opened["view"]["seq"]}}));
        assert!(matches!(event(&mut rx).await, Event::Park(2,true)));
        turn.0.notify_one();
        assert!(matches!(event(&mut rx).await, Event::Park(2,false)));
        let state = finish(&mut rx).await.1.unwrap();
        assert_eq!(state["view"], opened["view"]);
        assert_eq!(state["is_open"], true);
    }.await;
}

#[tokio::test]
async fn apps_are_generation_owned_and_media_uses_the_view_port() {
    async {
        let (gw, _, _) = gateway();
        let (_, held) = std::sync::mpsc::channel();
        let (started, _) = mpsc::unbounded_channel();
        let bridge = worker(&gw, Arc::new(Echo { release: SyncMutex::new(held), started }), Arc::new(AtomicBool::new(true)));
        let (tx, mut rx) = mpsc::unbounded_channel();
        send(&bridge, &tx, 1, "app.open", json!({"view":{"title":"A session app","placement":"attachment","nodes":[{"id":"label","type":"heading","text":"Hello"}]}}));
        let opened = finish(&mut rx).await.1.unwrap();
        let id = opened["view_id"].as_str().unwrap();
        let read = json!({"view_id":id,"operation":"events"});
        assert_eq!(gw.views().guest_app_operation(&gw, ("session", "activation"), "other", serde_json::from_value(read.clone()).unwrap(), &|_| {}, &|| Ok(())).await.unwrap_err().status, 404);
        send(&bridge, &tx, 2, "app.operation", read);
        let events = finish(&mut rx).await.1.unwrap();
        assert_eq!(events["events"], json!([]));
        assert_eq!(events["is_open"], true);

        let body = json!({"url":"https://example.com/image.png", "kind":"image"});
        send(&bridge, &tx, 3, "view.media", json!({"operation":"media","request":body}));
        let media = crate::host::extensions::media::Request::read(&body);
        let fields = crate::host::extensions::media::fields(vis_contract::services::MediaRule::Media, media).unwrap();
        assert_eq!(finish(&mut rx).await.1.unwrap(), json!({"fields":fields}));
        send(&bridge, &tx, 4, "view.media", json!({"operation":"media","request":{"url":"https://example.com/image.png","path":"foo"}}));
        assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 400);
    }.await;
}

#[tokio::test]
async fn a_revoked_callback_cannot_close_a_view_after_loading_it() {
    use vis_gateway_core::views::ViewRecord;

    #[derive(Default)]
    struct ViewStore {
        row: Lock<Option<ViewRecord>>,
        gate: Lock<Option<tokio::sync::oneshot::Receiver<()>>>,
        entered: Notify,
    }

    impl Store for ViewStore {
        fn view_get(&self, _: Option<String>, _: String) -> StoreFuture<'_, Option<ViewRecord>> {
            let gate = self.gate.lock().take();
            Box::pin(async move {
                if let Some(gate) = gate {
                    self.entered.notify_one();
                    gate.await.unwrap();
                }
                Ok(self.row.lock().clone())
            })
        }

        fn view_put(&self, row: ViewRecord) -> StoreFuture<'_, ()> {
            self.row.replace(Some(row));
            Box::pin(async { Ok(()) })
        }
    }

    async {
        let store = Arc::new(ViewStore::default());
        let (original, _, _) = gateway_with_store(store.clone());
        let opened = original.views().guest_app_open(&original, "session", "gen", json!({
            "title":"App", "placement":"attachment", "nodes":[{"id":"label","type":"heading","text":"Hello"}]
        })).await.unwrap();
        let id = opened.view_id.as_str();
        let (gw, _, views) = gateway_with_store(store.clone());
        let active = Arc::new(AtomicBool::new(true));
        let (_, held) = std::sync::mpsc::channel();
        let (started, _) = mpsc::unbounded_channel();
        let bridge = worker(&gw, Arc::new(Echo { release: SyncMutex::new(held), started }), active.clone());
        let (release, gate) = tokio::sync::oneshot::channel();
        store.gate.replace(Some(gate));
        let (tx, mut rx) = mpsc::unbounded_channel();
        let close = json!({"view_id":id,"operation":"close","options":{"ending":{"model_result":"Done."}}});
        send(&bridge, &tx, 1, "app.operation", close.clone());
        tokio::time::timeout(Duration::from_secs(2), store.entered.notified()).await.unwrap();
        active.store(false, Ordering::SeqCst);
        release.send(()).unwrap();
        assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 409);
        assert!(views.1.lock().is_empty());
        assert!(store.row.lock().as_ref().unwrap().result.is_none());
        let closed = gw.views().guest_app_operation(&gw, ("session", "activation"), "gen", serde_json::from_value(close).unwrap(), &|_| {}, &|| Ok(())).await.unwrap();
        let closed = json!(closed);
        assert_eq!((&closed["is_open"], &closed["result"]), (&json!(false), &json!("Done.")));
    }.await;
}

#[tokio::test]
async fn real_input_credits_park_and_closes_on_interrupt() {
    async {
        let (gw, clock, views) = gateway();
        let (_, held) = std::sync::mpsc::channel();
        let (started, _) = mpsc::unbounded_channel();
        let bridge = worker(&gw, Arc::new(Echo { release: SyncMutex::new(held), started }), Arc::new(AtomicBool::new(true)));
        let (tx, mut rx) = mpsc::unbounded_channel();
        let request = json!({"request":{"title":"A private question", "nodes":[{"id":"answer","type":"plaintext","label":"Answer"}], "timeout_ms":100}});
        send(&bridge, &tx, 1, "ask_form", json!({"request":{"title":false}}));
        let Event::Park(1, false) = event(&mut rx).await else { panic!("invalid input opened park credit") };
        assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 400);
        assert!(views.1.lock().is_empty());
        send(&bridge, &tx, 2, "ask_form", request.clone());
        let Event::Park(2, true) = event(&mut rx).await else { panic!("the opened form did not start a wait") };
        assert_eq!(views.1.lock().len(), 1);
        tokio::task::yield_now().await;
        clock.advance(100);
        let answer = finish(&mut rx).await.1.unwrap();
        assert_eq!(answer["reason"], "timeout");

        // The form of the help page opens as written.
        let help = vis_contract::services::ASK_FORM_DOC.lines().find_map(|line| line.strip_prefix("request: ")).unwrap();
        let example: Value = serde_json::from_str(help).unwrap();
        send(&bridge, &tx, 3, "ask_form", json!({"request":example}));
        assert!(matches!(event(&mut rx).await, Event::Park(3, true)));
        drop(bridge);
        tokio::time::timeout(Duration::from_secs(3), async {
            while !views.1.lock().iter().any(|(_, kind, fields, _)| {
                *kind == vis_events::Kind::ViewClose && fields["result"]["reason"] == "interrupted"
            }) { tokio::task::yield_now().await; }
        }).await.unwrap();
    }.await;
}

#[tokio::test]
async fn session_tools_only_serve_the_local_owner() {
    use vis_contract::extensions::{BrowserMethod, SessionToolRequest};
    use vis_gateway_core::{Header, Request};
    let (gw, _, _) = gateway_with_store(Arc::new(BrowserStore));
    // A foreground panel has different parameters and return types.
    register_browser(&gw);
    let list = SessionToolRequest {
        name: format!("browser.{}", BrowserMethod::TabsList.wire()),
        args: vec![],
        kwargs: Default::default(),
    };
    for (sid, status) in [
        ("245ade54-9f62-4e8d-ae2b-7ca1c8b53758", 409),
        ("245ade54-9f62-4e8d-ae2b-7ca1c8b53759", 401),
    ] {
        let mut req = Request::new("POST", &format!("/v1/sessions/{sid}/tools"))
            .with_body(vis_codec::json::to_vec(&list).unwrap())
            .with_owner_login();
        req.headers
            .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
        assert_eq!(gw.handle(req).await.status, status);
    }
}

#[tokio::test]
#[ignore = "requires Node and the installed Playwright engines"]
async fn background_browser_shares_gateway_and_runtime_handles() {
    use vis_contract::extensions::{
        BrowserEngine, BrowserMethod, ClientCallResult, SessionToolRequest,
    };
    use vis_gateway_core::{
        Body, Request,
        extensions::{Host, client::Browser},
    };
    struct Engines(std::path::PathBuf);
    impl Host for Engines {
        fn browser(&self, _: &str, engine: BrowserEngine) -> Result<Arc<dyn Browser>, ApiError> {
            crate::host::extensions::browser::start(self.0.clone(), engine)
        }
    }
    fn tool(method: BrowserMethod) -> SessionToolRequest {
        SessionToolRequest {
            name: format!("browser.{}", method.wire()),
            args: vec![],
            kwargs: Default::default(),
        }
    }
    async fn command(gw: &Gateway, cmd: SessionToolRequest) -> Value {
        let mut request = Request::new(
            "POST",
            "/v1/sessions/245ade54-9f62-4e8d-ae2b-7ca1c8b53758/tools",
        )
        .with_body(vis_codec::json::to_vec(&cmd).unwrap())
        .with_owner_login();
        request.headers.insert(
            vis_gateway_core::Header::Protocol,
            crate::client::PROTOCOL.to_string(),
        );
        let response = gw.handle(request).await;
        let Body::Bytes(bytes) = response.body else {
            panic!("missing body")
        };
        assert_eq!(response.status, 200, "{}", String::from_utf8_lossy(&bytes));
        let result: ClientCallResult = serde_json::from_slice(&bytes).unwrap();
        let ClientCallResult::Success(ok) = result else {
            panic!("{result:?}")
        };
        ok.result.unwrap_or_default()
    }
    let root = std::env::temp_dir().join(format!("vis-browser-{}", std::process::id()));
    std::fs::create_dir(&root).unwrap();
    let (gw, _, _) = gateway_with(Services {
        store: Arc::new(BrowserStore),
        extensions: Arc::new(Engines(root.clone())),
        ..Services::default()
    });
    for engine in [
        BrowserEngine::Webkit,
        BrowserEngine::Chrome,
        BrowserEngine::Firefox,
    ] {
        let mut start = tool(BrowserMethod::Start);
        start.kwargs.insert("engine".into(), engine.wire().into());
        command(&gw, start).await;
        if engine == BrowserEngine::Webkit {
            let mut create = tool(BrowserMethod::ProfilesCreate);
            create.args.push("Work".into());
            command(&gw, create).await;
        }
        let profiles = command(&gw, tool(BrowserMethod::ProfilesList)).await;
        assert!(
            profiles
                .as_array()
                .unwrap()
                .iter()
                .any(|name| name == "Work")
        );
        let tab = command(&gw, tool(BrowserMethod::TabsOpen)).await;
        let binding = gw.services().client_extensions.binding("session").unwrap();
        let mut switch = tool(BrowserMethod::ProfilesUse);
        switch.args.push(tab.get("id").unwrap().clone());
        switch.kwargs.insert("profile".into(), "X".into());
        let next = command(&gw, switch).await;
        assert_ne!(tab, next);
        let list = crate::host::extensions::call_observed(
            &gw,
            Some(&binding),
            "browser.tabs.list",
            Default::default(),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(list.result, Some(Value::Array(vec![next])));
        command(&gw, tool(BrowserMethod::Stop)).await;
        assert!(!gw.services().client_extensions.is_current(&binding));
    }
    std::fs::remove_dir_all(root).unwrap();
}
