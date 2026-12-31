//! What an attached client hears about the shells of its session.

use super::*;
use crate::{
    events::NativeEvents,
    host::runtime::{
        NativeRandom, Scope, Session, ToolClock, UserEnv, WorkerAuthority, jailed_scratch,
    },
    server::NativeSpawner,
    store::NativeStore,
};
use serde_json::{Value, json};
use std::{collections::VecDeque, path::PathBuf, sync::Arc, time::Duration, time::Instant};
use vis_contract::{
    package::{Descriptor, Role},
    shell::{ShellInput, ShellStart},
    worker::{Namespace, Operation, PROTOCOL_VERSION},
};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Response,
    events::ByteStream,
    ports::Readiness,
    services::Services,
    store::{NewSession, Store as _},
    testing::{CountedIds, ManualClock},
};
use vis_tools::{
    native::ToolPorts,
    worker::runtime::{Runtime, RuntimeFuture, RuntimeWorker},
};

/// The guest of the worker. These tests need only the shells of its session.
struct Guest;
impl RuntimeWorker for Guest {
    fn abort(&self) {}
    fn request(&self, _: Operation) -> RuntimeFuture<'_, Value> {
        panic!("Use only the shells.")
    }
}
impl Runtime for Guest {
    fn start(&self, _: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
        Box::pin(async { Ok(Box::new(Self) as Box<dyn RuntimeWorker>) })
    }
}

struct Rig {
    host: Arc<Installed>,
    gateway: Arc<Gateway>,
    sid: String,
    root: PathBuf,
}

impl Drop for Rig {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

/// An open attach stream. The frames of the stream wait in `frames`.
struct Client {
    stream: ByteStream,
    decoder: vis_codec::sse::Decoder,
    frames: VecDeque<Value>,
}

fn request(method: &str, path: &str, body: &Value) -> Request {
    let mut request =
        Request::new(method, path).with_body(serde_json::to_vec(body).unwrap_or_default());
    request
        .headers
        .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
    request
}

fn json_of(response: Response) -> Value {
    assert_eq!(response.status, 200);
    let Body::Bytes(body) = response.body else {
        panic!("expected JSON");
    };
    serde_json::from_slice(&body).unwrap()
}

impl Client {
    async fn frame(&mut self) -> Value {
        while self.frames.is_empty() {
            let bytes = std::future::poll_fn(|cx| self.stream.as_mut().poll_next(cx));
            let bytes = tokio::time::timeout(Duration::from_secs(10), bytes).await;
            let bytes = bytes.expect("no frame came").expect("the stream ended");
            for item in self.decoder.push(&bytes).unwrap() {
                if let vis_codec::sse::Item::Event(event) = item {
                    self.frames
                        .push_back(serde_json::from_str(&event.data).unwrap());
                }
            }
        }
        self.frames.pop_front().unwrap()
    }

    /// The next task event: its type, the task ID, the state and why the task was cancelled.
    async fn change(&mut self) -> [Value; 4] {
        let mut frame = self.frame().await;
        let kind = frame["type"].take();
        assert!(
            kind.as_str().is_some_and(|kind| kind.starts_with("task.")),
            "{kind} is no task event"
        );
        let task = &mut frame["task"];
        [
            kind,
            task["id"].take(),
            task["state"].take(),
            task["cancel_reason"].take(),
        ]
    }
}

impl Rig {
    /// `settle`: how long a shell runs before a client hears about it.
    async fn new(settle: Duration) -> Self {
        Self::configured(settle, None).await
    }

    async fn configured(settle: Duration, resources: Option<PathBuf>) -> Self {
        let root = jailed_scratch().unwrap().1.canonicalize().unwrap();
        let (store, opened, _worker) = NativeStore::start(":memory:".into(), root.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let store = store.with_identity(resources.is_some());
        let mut configuration = vis_gateway_core::services::Configuration::default();
        let mut project = root.clone();
        if resources.is_some() {
            project.push("project");
            std::fs::create_dir(&project).unwrap();
            let state = root.join("state");
            std::fs::create_dir(&state).unwrap();
            configuration.paths.home = state.to_string_lossy().into_owned();
        }
        let new = NewSession {
            root: Some(project.to_string_lossy().into_owned()),
            ..NewSession::default()
        };
        let sid = store.session_create(new).await.unwrap().facts.session.id;
        let (shell_context, shell_news) = News::open(settle);
        let host = Arc::new(Installed {
            store: store.clone(),
            home: root.clone(),
            configuration,
            packages: Vec::new(),
            _runtime_store: None,
            resources,
            resources_error: None,
            active_prompts: Default::default(),
            setting_catalogs: Default::default(),
            shell_states: Default::default(),
            skill_gates: Default::default(),
            prompt_cache: Default::default(),
            prompt_counter: Default::default(),
            shells: Default::default(),
            shell_context,
            shell_news,
            resource_cache: Default::default(),
            gateway: Default::default(),
            provider_scopes: Default::default(),
            automation_runtimes: Default::default(),
            extension_reload: Default::default(),
            extension_scopes: Default::default(),
            retained: Default::default(),
        });
        let store = Arc::new(store);
        let clock = Arc::new(ManualClock::new(900));
        let events = Arc::new(NativeEvents::new(store.clone(), clock.clone()));
        let gateway = Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock,
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(NativeSpawner),
            },
            Readiness::Ready,
            Services {
                store,
                events: events.clone(),
                shell: host.clone(),
                ..Default::default()
            },
        ));
        events.attach_push(&gateway);
        host.attach(&gateway);
        Self {
            host,
            gateway,
            sid,
            root,
        }
    }

    fn scope(&self, name: &str) -> Scope {
        Scope {
            session: self.sid.clone(),
            namespace: Namespace(name.into()),
            root: self.root.clone(),
            scratch: None,
            home: self.root.clone(),
        }
    }

    fn ports(&self, scope: Scope) -> ToolPorts {
        let authority = Arc::new(WorkerAuthority::new(vis_policy::Policy::default(), None));
        let shell = vis_tools::native::HostShell {
            scope,
            authority: authority.clone(),
            environment: Box::new(UserEnv { variables: None }),
            #[cfg(any(target_os = "macos", target_os = "linux"))]
            descriptors: None,
        };
        ToolPorts {
            authority,
            random: Box::new(NativeRandom),
            clock: Box::new(ToolClock(Instant::now())),
            shell: Some((Box::new(shell), self.root.clone())),
            bridge: None,
            shell_logs: None,
            task_number: Some(self.host.store.shell_task_number()),
            shell_context: Some(self.host.shell_context.clone()),
            extension: None,
            attachments: None,
            skills: None,
        }
    }

    /// The shells that the model starts live in the worker of its session.
    async fn worker(&self) -> Session {
        let scope = self.scope("worker");
        let descriptor = serde_json::from_value(json!({
            "descriptor_version":1,"id":"fixture","version":"0.1.0","display_name":"Fixture",
            "language":"fixture","protocol_version":PROTOCOL_VERSION,"roles":["session"]
        }))
        .unwrap();
        Session::start(
            scope.clone(),
            self.ports(scope),
            Box::new(|_| Box::new(Guest)),
            descriptor,
            "eval".into(),
        )
        .await
        .unwrap()
    }

    /// Attach to the session. Gives the tasks that the detail names.
    async fn attach(&self) -> (Client, Value) {
        let response = self
            .gateway
            .handle(request("GET", "/v1/attach", &Value::Null))
            .await;
        let Body::Stream(stream) = response.body else {
            panic!("expected a stream");
        };
        let mut client = Client {
            stream,
            decoder: Default::default(),
            frames: VecDeque::new(),
        };
        let hello = client.frame().await;
        let path = format!("/v1/attach/{}", hello["stream_id"].as_str().unwrap());
        let chosen = json!({"attach":[{"session_id":self.sid,"attach_id":1}]});
        json_of(self.gateway.handle(request("POST", &path, &chosen)).await);
        assert_eq!(client.frame().await["type"], "session.attached");
        let mut detail = client.frame().await;
        assert_eq!(detail["type"], "session.detail");
        (client, detail["tasks"].take())
    }

    async fn call(&self, method: &str, tail: &str) -> Value {
        let path = format!("/v1/sessions/{}/{tail}", self.sid);
        json_of(
            self.gateway
                .handle(request(method, &path, &json!({})))
                .await,
        )
    }
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) async fn probe_sdk_shell(script: &str) {
    use vis_contract::gateway::{ClientLease, ClientLeaseRequest};
    let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap();
    let rig = Rig::configured(SETTLE, Some(resources.into())).await;
    let path = format!("/v1/sessions/{}/shell", rig.sid);
    let launch = |is_tty| {
        let body = ShellStart {
            is_tty,
            ..ShellStart::new(script)
        };
        request("POST", &path, &serde_json::to_value(body).unwrap()).owned_stdio()
    };
    assert_eq!(rig.gateway.handle(launch(false)).await.status, 403);
    let registration = ClientLeaseRequest {
        name: Some("sdk-probe".into()),
        ..Default::default()
    };
    let register = request(
        "POST",
        "/v1/clients",
        &serde_json::to_value(registration).unwrap(),
    )
    .owned_stdio();
    let lease: ClientLease =
        serde_json::from_value(json_of(rig.gateway.handle(register).await)).unwrap();
    let shell = async |mut req: Request| {
        req.headers
            .insert(Header::ClientId, lease.client_id.clone());
        let response = rig.gateway.handle(req).await;
        let Body::Bytes(bytes) = response.body else {
            panic!("expected a shell result")
        };
        assert_eq!(response.status, 200, "{}", String::from_utf8_lossy(&bytes));
        serde_json::from_slice::<vis_contract::shell::ShellResult>(&bytes).unwrap()
    };
    for is_tty in [false, true] {
        let started = shell(launch(is_tty)).await;
        let read = format!("{path}/{}", started.id);
        let deadline = Instant::now() + Duration::from_secs(20);
        loop {
            assert!(Instant::now() < deadline, "SDK shell timed out");
            let result = shell(request("GET", &read, &Value::Null).owned_stdio()).await;
            if result.exit.is_some() {
                assert_eq!(result.exit, Some(0), "{result:?}");
                assert_eq!(result.stdout.as_deref().map(str::trim), Some("refused"));
                break;
            }
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
    }
}

fn id_of(reply: Result<ShellReply, ApiError>) -> String {
    match reply {
        Ok(ShellReply::Process(process)) => process.result.id.clone(),
        other => panic!("{other:?}"),
    }
}

fn start(command: &str) -> ShellCall {
    ShellCall::Start(ShellStart {
        is_stdin_open: true,
        ..ShellStart::new(command)
    })
}

/// It runs until its stdin gets a line.
const UNTIL_TOLD: &str = "read line";

#[tokio::test(flavor = "multi_thread")]
async fn a_client_hears_each_change_of_a_shell_of_the_model_once() {
    let rig = Rig::new(Duration::ZERO).await;
    let (mut client, tasks) = rig.attach().await;
    assert_eq!(tasks, json!([]));
    let worker = rig.worker().await;

    // It ends by itself.
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    let started = client.change().await;
    assert_eq!(json!(started), json!(["task.started", id, "running", null]));
    let input = ShellInput {
        text: "go".into(),
        is_enter: true,
        is_last: false,
    };
    let told = ShellCall::Input {
        id: id.clone(),
        input,
    };
    worker.sdk_shell(told).await.unwrap();
    let ended = client.change().await;
    assert_eq!(json!(ended), json!(["task.ended", id, "done", null]));

    // The model stops it: the row says only that it is cancelled.
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    assert_eq!(client.change().await[0], "task.started");
    let stop = ShellCall::Stop { id: id.clone() };
    worker.sdk_shell(stop).await.unwrap();
    let ended = client.change().await;
    assert_eq!(json!(ended), json!(["task.ended", id, "cancelled", null]));

    // The person stops it in the panel.
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    assert_eq!(client.change().await[0], "task.started");
    let reply = rig.call("POST", &format!("tasks/{id}/cancel")).await;
    assert_eq!(reply, json!({"requested":true}));
    let updated = client.change().await;
    assert_eq!(
        json!(updated),
        json!(["task.updated", id, "running", "person"])
    );
    let ended = client.change().await;
    assert_eq!(
        json!(ended),
        json!(["task.ended", id, "cancelled", "person"])
    );

    // The session of a subagent ends.
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    assert_eq!(client.change().await[0], "task.started");
    let sid = rig.sid.clone();
    rig.host.work(sid, WorkCall::OwnerEnded).await.unwrap();
    let updated = client.change().await;
    assert_eq!(
        json!(updated),
        json!(["task.updated", id, "running", "owner_ended"])
    );
    assert_eq!(client.change().await[0], "task.ended");

    // The worker closes, as when the gateway stops.
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    assert_eq!(client.change().await[0], "task.started");
    drop(worker);
    let ended = client.change().await;
    assert_eq!(json!(ended), json!(["task.ended", id, "cancelled", null]));
    assert_eq!(rig.call("GET", "tasks").await, json!({"tasks":[]}));
}

#[tokio::test(flavor = "multi_thread")]
async fn a_new_attach_names_the_running_shells_of_the_model() {
    let rig = Rig::new(Duration::ZERO).await;
    let worker = rig.worker().await;
    let id = id_of(worker.sdk_shell(start(UNTIL_TOLD)).await);
    let (_client, tasks) = rig.attach().await;
    assert_eq!(tasks[0]["id"], id);
    assert_eq!(rig.call("GET", "tasks").await["tasks"], tasks);
}
