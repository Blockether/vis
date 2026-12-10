//! Run the installed session worker through the native jail and protocol pump.

use super::*;
use std::sync::mpsc;
use tokio::sync::oneshot;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest, file_bindings};
use vis_guest::{
    HostResult,
    runtime::{Eval, Hello, Runtime},
};

#[test]
fn startup_deadline_is_visible_in_the_tool_result() {
    let cause = runtime::Fault {
        code: "runtime-timeout".into(),
        message: "Internal worker failure.".into(),
        data: None,
    };
    let error = start_fault("Worker hello", cause);
    assert_eq!(error.kind(), io::ErrorKind::TimedOut);
    assert!(error.to_string().contains("Worker hello (runtime-timeout)"));
    let result = failed_start(&error);
    assert!(result.is_timeout);
    assert_eq!(
        result.error.as_deref(),
        Some("Cannot start the confined session worker before its deadline.")
    );
    let other = failed_start(&io::Error::other("Internal worker failure."));
    assert!(!other.is_timeout);
    assert_eq!(
        other.error.as_deref(),
        Some("Cannot start the confined session worker.")
    );
}

struct HeldService {
    ready: std::sync::Mutex<Option<oneshot::Sender<()>>>,
    release: std::sync::Mutex<mpsc::Receiver<()>>,
}

impl HostCalls for HeldService {
    fn parks_session_eval(&self, request: &HostRequest) -> bool {
        request.tool == "show"
    }

    fn call(&self, request: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        if request.tool != "show" {
            return Err(HostFailure);
        }
        if let Some(ready) = self.ready.lock().unwrap().take() {
            let _ = ready.send(());
        }
        self.release
            .lock()
            .unwrap()
            .recv_timeout(Duration::from_secs(10))
            .map_err(|_| HostFailure)?;
        Ok(HostResult::Value {
            value: json!("PARKED-SERVICE-PROOF"),
        })
    }
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn installed_package(source: &Path, home: &Path) -> Arc<Package> {
    let target = Target::host().unwrap();
    let package = Package::read_at(source, target).unwrap();
    let descriptor = package.descriptor();
    let directory = home.join("runtimes").join(&descriptor.id);
    fs::create_dir_all(&directory).unwrap();
    let installed = directory.join(&descriptor.version);
    assert!(
        std::process::Command::new("cp")
            .arg("-Rp")
            .arg(source)
            .arg(&installed)
            .status()
            .unwrap()
            .success()
    );
    Arc::new(Package::read_at(&installed, target).unwrap())
}

/// User report (session ed78881f): a block past its deadline failed the turn and
/// closed the worker. A block that stops on the cancel keeps its worker and names.
/// A block stuck in a C call does not stop, so its worker retires.
#[tokio::test]
#[ignore = "Needs a released runtime package and staged jail resources"]
async fn released_session_block_past_its_deadline() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let (state, resources) = (path("VIS_HOME"), path("VIS_GATEWAY_RESOURCES"));
    let package =
        Package::read_at(&path("VIS_TEST_SESSION_PACKAGE"), Target::host().unwrap()).unwrap();
    let descriptor = package.descriptor().clone();
    let (jail, scope, authority, scratch) = prepare(
        &state,
        None,
        "deadline-proof".into(),
        &resources,
        &json!({}),
        &json!({}),
    )
    .unwrap();
    let launcher = Arc::new(launcher(
        jail,
        scope.clone(),
        Arc::new(authority),
        scratch.clone(),
        vec![package.root().to_owned()],
    ));
    let (ready, _) = oneshot::channel();
    let (_, held) = mpsc::channel();
    let runtime = PackageRuntime::new(
        Arc::new(package),
        scope.root,
        scratch,
        launcher,
        Arc::new(HeldService {
            ready: std::sync::Mutex::new(Some(ready)),
            release: std::sync::Mutex::new(held),
        }),
        scope.namespace,
    );
    let peer = runtime
        .start(descriptor.clone(), Role::Session)
        .await
        .unwrap();
    peer.hello(Hello {
        protocol_version: runtime::PROTOCOL_VERSION,
        role: Role::Session,
        limits: Object::new(),
    })
    .await
    .unwrap();
    let eval = |block: &str, source: &str| Eval {
        block: block.into(),
        source: source.into(),
        limits: Object::from_iter([("timeout_ms".into(), 1000.into())]),
    };
    let late = peer
        .eval(eval(
            "busy",
            "kept = 41\nprint('started')\nwhile True:\n    pass",
        ))
        .await
        .unwrap();
    let error = late.error.as_ref().expect("the deadline");
    assert_eq!(error.code, "deadline", "{error:?}");
    assert!(late.settled && late.stdout.contains("started"), "{late:?}");
    let next = peer.eval(eval("next", "print(kept + 1)")).await.unwrap();
    assert!(
        next.error.is_none() && next.stdout.contains("42"),
        "{next:?}"
    );
    let stuck = peer
        .eval(eval("stuck", "import time\ntime.sleep(30)"))
        .await
        .unwrap_err();
    assert_eq!(stuck.code, "runtime-timeout");
    println!("A busy block stopped and kept its worker; a stuck block retired it.");
}

#[tokio::test]
#[ignore = "Needs a released runtime package and staged jail resources"]
async fn released_session_eval_park() {
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let (state, resources) = (path("VIS_HOME"), path("VIS_GATEWAY_RESOURCES"));
    let package =
        Package::read_at(&path("VIS_TEST_SESSION_PACKAGE"), Target::host().unwrap()).unwrap();
    let descriptor = package.descriptor().clone();
    let (jail, scope, authority, scratch) = prepare(
        &state,
        None,
        "park-proof".into(),
        &resources,
        &json!({}),
        &json!({}),
    )
    .unwrap();
    let launcher = Arc::new(launcher(
        jail,
        scope.clone(),
        Arc::new(authority),
        scratch.clone(),
        vec![package.root().to_owned()],
    ));
    let (ready, entered) = oneshot::channel();
    let (release, held) = mpsc::channel();
    let runtime = PackageRuntime::new(
        Arc::new(package),
        scope.root,
        scratch,
        launcher,
        Arc::new(HeldService {
            ready: std::sync::Mutex::new(Some(ready)),
            release: std::sync::Mutex::new(held),
        }),
        scope.namespace,
    );
    let peer = runtime
        .start(descriptor.clone(), Role::Session)
        .await
        .unwrap();
    let cap = peer
        .hello(Hello {
            protocol_version: runtime::PROTOCOL_VERSION,
            role: Role::Session,
            limits: Object::new(),
        })
        .await
        .unwrap();
    println!(
        "{}@{} hello: {:?}",
        descriptor.id, descriptor.version, cap.capabilities
    );
    if cap.supports(runtime::EVAL_PARK) {
        peer.request(Operation::BindTools {
            add: file_bindings(),
            remove: vec![],
        })
        .await
        .unwrap();
        let block = "park-proof".to_owned();
        let eval = peer.eval(Eval {
            block: block.clone(),
            source: env::var("VIS_TEST_SESSION_SOURCE").expect("Set a block that calls show"),
            limits: Object::from_iter([("timeout_ms".into(), 3000.into())]),
        });
        tokio::pin!(eval);
        tokio::select! {
            result = &mut eval => panic!("The block ended before it called the service: {result:?}"),
            result = tokio::time::timeout(Duration::from_secs(5), entered) => result.unwrap().unwrap(),
        }
        // The production pump must hold this callback longer than the eval budget.
        tokio::time::sleep(Duration::from_millis(3300)).await;
        release.send(()).unwrap();
        let outcome = eval.await.unwrap();
        assert!(outcome.settled && outcome.error.is_none(), "{outcome:?}");
        assert!(
            outcome.stdout.contains("PARKED-SERVICE-PROOF"),
            "{outcome:?}"
        );
        println!("Park, held host service, and resume passed.");
    } else {
        assert!(
            env::var_os("VIS_TEST_SESSION_SOURCE").is_none(),
            "The selected package does not advertise eval_park."
        );
        println!("eval_park is not advertised; no park proof was run.");
    }
    peer.stop().await.unwrap();
}

#[tokio::test]
#[ignore = "Needs a released runtime package and staged jail resources"]
async fn restored_session_loads_providers_from_its_new_root() {
    use vis_core::{
        Gateway, Ports,
        ports::Readiness,
        services::{Services, SnapshotImport, Snapshots},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
    let temp = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = temp.0.join("state");
    let project = temp.0.join("project");
    let package = installed_package(&path("VIS_TEST_SESSION_PACKAGE"), &home);
    let extensions = project.join(".vis/extensions");
    fs::create_dir_all(&extensions).unwrap();
    // A project whose extensions offer no provider.
    let plain = temp.0.join("plain");
    fs::create_dir_all(plain.join(".vis/extensions")).unwrap();
    fs::write(
        plain.join(".vis/extensions/plain.py"),
        r#"from blockether.vis import Extension
ext = Extension("plain-proof", description="No provider.")

def hello() -> str:
    """Say hello."""
    return "hello"

ext.expose(hello, name="hello")
"#,
    )
    .unwrap();
    fs::write(extensions.join("provider.py"), r#"from blockether.vis import Extension
from blockether.vis.providers import ProviderPreset
ext = Extension("restore-proof", description="Restore proof.")

@ext.provider("restore-proof", "Restore proof", preset=ProviderPreset(default_models=["proof-model"]))
def token():
    return None
"#).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gw = Rc::new(Gateway::with_services(
        vis_core::Config::default(),
        Ports {
            clock: Rc::new(ManualClock::default()),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Rc::new(store.clone()),
            ..Default::default()
        },
    ));
    let host = Installed {
        store: store.clone(),
        home,
        configuration: Default::default(),
        packages: vec![Arc::clone(&package)],
        _runtime_store: None,
        pinned_versions: Default::default(),
        resources: Some(path("VIS_GATEWAY_RESOURCES")),
        resources_error: None,
        active_prompts: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        gateway: RefCell::new(Rc::downgrade(&gw)),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    };
    let made = store
        .session_create(NewSession {
            runtime_id: Some(package.descriptor().id.clone()),
            runtime_artifact_digest: Some("source/pin".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    let limit = 1024 * 1024;
    let bytes = store
        .export(made.facts.session.id, limit, "proof".into(), String::new())
        .await
        .unwrap()
        .unwrap();
    let (facts, created) = store
        .import(
            bytes,
            limit,
            SnapshotImport {
                root: Some(project.to_string_lossy().into_owned()),
                group_id: None,
                key: None,
            },
        )
        .await
        .unwrap();
    assert!(created);
    assert_eq!(facts.session.runtime_artifact_digest, None);
    tokio::task::LocalSet::new()
        .run_until(async {
            let lease = host
                .provider_scope(&facts.session.id)
                .await
                .unwrap()
                .expect("Bind the restored session root");
            assert_eq!(lease.ids().collect::<Vec<_>>(), ["restore-proof"]);
            assert_eq!(host.extension_scopes.counts().0, 1);
            // Listing providers of a session without one starts no worker.
            let plain = store
                .session_create(NewSession {
                    runtime_id: Some(package.descriptor().id.clone()),
                    root: Some(plain.to_string_lossy().into_owned()),
                    ..Default::default()
                })
                .await
                .unwrap();
            let none = host.provider_scope(&plain.facts.session.id).await.unwrap();
            assert!(none.is_none());
            assert_eq!(host.extension_scopes.counts().0, 1);
        })
        .await;
    drop(host);
    drop(gw);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
#[ignore = "Needs the pinned runtime package and OS jail resources"]
async fn discovered_project_extensions_refuse_client_collisions_before_session_create() {
    use crate::server::{NativeClock, NativeSessionHost, NativeSpawner};
    use vis_core::{Body, Config, Gateway, Ports, Request, ports::Readiness, services::Services};

    let source = PathBuf::from(env::var_os("VIS_TEST_SESSION_PACKAGE").unwrap());
    let scratch = Scratch(env::temp_dir().join(NativeRandom.uuid().unwrap()));
    let home = scratch.0.join("state");
    let root = scratch.0.join("project");
    let sources = root.join(".vis/extensions");
    let runtime = installed_package(&source, &home);
    fs::create_dir_all(&sources).unwrap();
    fs::write(
        sources.join("greeting.py"),
        r#"from blockether import vis
ext = vis.Extension("greeting", description="A loose greeting.")
async def greet() -> str:
    """Return a greeting."""
    return "hello"
ext.expose(greet, name="greet")
"#,
    )
    .unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let id = runtime.descriptor().id.clone();
    let host = Rc::new(Installed {
        home,
        store: store.clone(),
        configuration: Default::default(),
        packages: vec![runtime],
        _runtime_store: None,
        pinned_versions: Default::default(),
        resources: Some(PathBuf::from(env::var_os("VIS_GATEWAY_RESOURCES").unwrap())),
        resources_error: None,
        active_prompts: Default::default(),
        skill_gates: Default::default(),
        prompt_cache: Default::default(),
        prompt_counter: Default::default(),
        shells: Default::default(),
        shell_context: Default::default(),
        gateway: Default::default(),
        provider_scopes: Default::default(),
        automation_runtimes: Default::default(),
        extension_reload: Default::default(),
        extension_scopes: Default::default(),
        retained: Default::default(),
    });
    let gateway = Gateway::with_services(
        Config {
            token: "extension-conflict-test".into(),
            ..Default::default()
        },
        Ports {
            clock: Rc::new(NativeClock(Instant::now())),
            random: Rc::new(NativeRandom),
            spawner: Rc::new(NativeSpawner),
        },
        Readiness::Ready,
        Services {
            store: Rc::new(store.clone()),
            sessions: Rc::new(NativeSessionHost {
                runtime: Some(host),
                ..Default::default()
            }),
            ..Default::default()
        },
    );
    async fn call(g: &Gateway, method: &str, path: &str, lease: &str, body: Value) -> (u16, Value) {
        let mut req = Request::new(method, path).with_body(serde_json::to_vec(&body).unwrap());
        req.headers.insert("x-vis-protocol", "25");
        req.headers
            .insert("authorization", "Bearer extension-conflict-test");
        if !lease.is_empty() {
            req.headers.insert("x-vis-client-id", lease);
        }
        let reply = g.handle(req).await;
        let Body::Bytes(bytes) = reply.body else {
            panic!("expected a finite reply");
        };
        (reply.status, serde_json::from_slice(&bytes).unwrap())
    }
    let (status, client) = call(&gateway, "POST", "/v1/clients", "", json!({"name":"sdk"})).await;
    assert_eq!(status, 200, "{client}");
    let lease = client["client_id"].as_str().unwrap();
    let request = |name, tool| {
        json!({
            "runtime_id": id, "root": root, "client_extensions": {"extensions":[{
                "name": name, "alias":"app", "description":"Client tool.", "kind":"tools",
                "version":"1", "symbols":[{"name":tool,"tag":"observation","hidden":false,
                    "doc":"Look up a value.","params":[],"varargs":false,
                    "contract":{"version":1,"name":tool,"tag":"observation",
                        "description":"Look up a value.","signature":"()","parameters":[],
                        "returns":{"kind":"any","name":"Any"}}}]
            }]}
        })
    };
    for (name, tool) in [("greeting", "lookup"), ("client-tool", "greet")] {
        let (status, reply) =
            call(&gateway, "POST", "/v1/sessions", lease, request(name, tool)).await;
        assert_eq!(status, 409, "{name}/{tool}: {reply}");
        assert_eq!(reply["error"]["type"], "client_extension_conflict");
    }
    let (status, sessions) = call(
        &gateway,
        "GET",
        "/v1/sessions?include_empty=true",
        lease,
        Value::Null,
    )
    .await;
    assert_eq!(status, 200, "{sessions}");
    assert_eq!(sessions["sessions"], json!([]));
    drop(gateway);
    drop(store);
    worker.join().unwrap();
}
