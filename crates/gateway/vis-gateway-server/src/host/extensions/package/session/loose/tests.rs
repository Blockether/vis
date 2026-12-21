use super::*;
use vis_guest::native::{Target, discover_installed};

fn path(name: &str) -> PathBuf {
    PathBuf::from(env::var_os(name).unwrap_or_else(|| panic!("Set {name}.")))
}

fn pinned_package(home: &Path) -> Package {
    let id = env::var("VIS_UPSYNC_RUNTIME_ID").expect("Set the ID of the pinned SDK runtime.");
    let mut matching = discover_installed(home)
        .unwrap()
        .into_iter()
        .filter(|package| package.descriptor().id == id);
    let package = matching
        .next()
        .expect("Stage the exact pinned SDK package.");
    assert!(matching.next().is_none(), "Stage only the pinned release.");
    interpreter::bind(package, &Value::Null).unwrap()
}

fn names(declarations: &[Value]) -> Vec<&str> {
    declarations
        .iter()
        .map(|declaration| declaration["name"].as_str().expect("extension name"))
        .collect()
}

fn source(directory: &Path, name: &str, data: impl AsRef<[u8]>) {
    fs::create_dir_all(directory).unwrap();
    fs::write(directory.join(name), data).unwrap();
}

fn fixture(name: &str, answer: &str) -> String {
    format!(
        r#"from __future__ import annotations

import errno
from pathlib import Path
from blockether import vis

ext = vis.Extension({name:?}, description="Test a loose extension.", prompt="Use greet.")
base = Path(__file__).parent
message = (base / "message.txt").read_text()
try:
    (base / "write-check.txt").write_text("no")
except OSError as error:
    if error.errno not in (errno.EACCES, errno.EPERM, errno.EROFS):
        raise
else:
    raise AssertionError("the source directory is writable")
try:
    (base.parent / "outside-marker.txt").read_text()
except PermissionError:
    pass
except FileNotFoundError:
    # The Linux mount namespace hides the parent marker entirely.
    import sys
    if sys.platform != "linux":
        raise
else:
    raise AssertionError("the parent directory is readable")

async def greet() -> str:
    """Return the test message."""
    return {answer:?} + message

ext.expose(greet, name="greet")
"#
    )
}

#[tokio::test]
#[ignore = "needs the pinned SDK package and OS jail resources"]
async fn pinned_discovery_binds_frozen_sources_and_safe_repository_contributions() {
    let home = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let root_dir = scratch.0.join("project");
    let local = root_dir.join(".vis/extensions");
    source(&local, "good.py", fixture("hello", "old-"));
    source(&local, "message.txt", "sibling");
    source(
        &local,
        "bad.py",
        "raise RuntimeError('invalid declaration')",
    );
    source(&local, ".hidden.py", "raise RuntimeError('not discovered')");
    source(&local, "ignored.rb", "not part of this runtime");
    source(local.parent().unwrap(), "outside-marker.txt", "private");
    let runtime = Arc::new(pinned_package(&home));
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let realm = ConfigSources {
        global: false,
        project: true,
    };
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = HostContext {
        store,
        session: "extension-proof".into(),
        attachments: Default::default(),
        gateway: Default::default(),
    };
    let scan = || pick(&home, &user, Some(&root_dir), realm, &runtime, &resources);
    let (rows, failures) = scan().await.unwrap();
    assert_eq!((rows.len(), failures.len()), (1, 1), "{failures:?}");
    let frozen = rows.into_iter().next().unwrap();
    let assert_declaration = |decl: &Value| {
        vis_testkit::validate_root_schema("extension", decl).unwrap();
    };
    assert_declaration(&frozen.declaration);
    assert_eq!(
        frozen.declaration["implementations"],
        json!({(runtime.descriptor().id.clone()):"good.py"})
    );
    source(&local, "good.py", fixture("hello", "new-"));
    let (worker, bound, decl) = start(
        runtime.clone(),
        &resources,
        user.clone(),
        frozen,
        &host,
        StartOptions {
            specs: vec![],
            sources: realm,
            nested: None,
            automation_input: None,
            activity: None,
            worker_settings: Object::new(),
        },
    )
    .await
    .unwrap();
    let extensions = Extensions::with_worker(worker, bound, &decl);
    assert!(
        extensions.contains("greet"),
        "{decl}; {:?}",
        extensions.names().collect::<Vec<_>>()
    );
    assert!(!extensions.contains("hello/greet"));
    async fn invoke(extensions: &Extensions) -> Value {
        extensions
            .call(
                "greet",
                HostArguments {
                    session: None,
                    args: vec![],
                    kwargs: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .await
            .unwrap()
    }
    assert_eq!(invoke(&extensions).await, "old-sibling");
    assert!(!local.join("write-check.txt").exists());
    let marker = local.parent().unwrap().join("outside-marker.txt");
    assert_eq!(fs::read_to_string(marker).unwrap(), "private");
    let (extensions, declarations, failures) = Extensions::load_report(
        home.clone(),
        Some(root_dir.clone()),
        &resources,
        realm,
        runtime.clone(),
        host.clone(),
    )
    .await
    .unwrap();
    assert_eq!(names(&declarations), ["hello"]);
    assert_eq!(failures.len(), 1);
    assert_eq!(invoke(&extensions).await, "new-sibling");

    let project = scratch.0.join("repository");
    let directory = project.join(".vis/extensions");
    source(&project.join("helpers"), "message.txt", "-value");
    let expected = ["first", "second", "third"];
    for name in expected {
        let group = format!(
            r#"from blockether import vis

from pathlib import Path

ext = vis.Extension({name:?}, description="Grouped test tools.", prompt="Use greet.", permissions={{
    "files": [{{"path": "${{root}}/helpers", "mode": "read", "reason": "Read the test message."}}]
}})

class Group:
    """Example tools."""

    @ext.method()
    async def greet(self) -> str:
        """Return the group name."""
        return {name:?} + (Path(__file__).resolve().parents[2] / "helpers/message.txt").read_text()

ext.expose(Group(), name={name:?})
"#
        );
        source(&directory, &format!("{name}.py"), group);
    }
    let (rows, failures) = pick(&home, &user, Some(&project), realm, &runtime, &resources)
        .await
        .unwrap();
    assert_eq!(failures.len(), 0);
    assert_eq!(rows.len(), 3);
    for row in &rows {
        assert_declaration(&row.declaration);
    }
    let (extensions, declarations, failures) =
        Extensions::load_report(home, Some(project), &resources, realm, runtime, host)
            .await
            .unwrap();
    assert!(failures.is_empty(), "{failures:?}");
    assert_eq!(names(&declarations), expected);
    for name in expected {
        let value = extensions
            .call(
                &format!("{name}.greet"),
                HostArguments {
                    session: None,
                    args: vec![],
                    kwargs: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .await
            .unwrap();
        assert_eq!(value, format!("{name}-value"));
    }
}

#[test]
fn native_declaration_rules_match_the_shared_contract_fixtures() {
    for name in ["extension-declaration", "extension-v2"] {
        let value = vis_testkit::load_fixture(name);
        assert_eq!(
            rules::accepts(&value),
            vis_testkit::validate_root_schema("extension", &value).is_ok(),
            "{name}"
        );
    }
    for name in ["extension-invalid", "extension-v2-invalid"] {
        let fixture = vis_testkit::load_fixture(name);
        for (case, value) in fixture.as_object().unwrap() {
            assert_eq!(
                rules::accepts(value),
                vis_testkit::validate_root_schema("extension", value).is_ok(),
                "{name}/{case}"
            );
        }
    }
    let mut value = json!({"contract_version":2,"name":"fixture","description":"Fixture test.","tools":[],"version":"1","category":"tools",
        "implementations":{"toy":"example.toy"}});
    assert!(validate("toy", "example.toy", &value).is_ok());
    assert!(validate("other", "example.toy", &value).is_err());
    assert!(validate("toy", "wrong.toy", &value).is_err());
    value["runtime"] = "different-runtime".into();
    assert!(validate("toy", "example.toy", &value).is_err());
    value["runtime"] = "toy".into();
    assert!(validate("toy", "example.toy", &value).is_ok());
    let every = |seconds| {
        json!([{"key":"tick", "name":"Tick", "handler":"tick",
            "triggers":[{"kind":"every", "seconds":seconds}]}])
    };
    value["automations"] = every(3600);
    assert!(validate("toy", "example.toy", &value).is_ok());
    value["automations"] = every(5);
    let error = validate("toy", "example.toy", &value).unwrap_err();
    assert_eq!(
        error.to_string(),
        "Entry 1 of \"automations\" does not follow the extension contract."
    );
    value["automations"] = json!([]);
    value["tools"] =
        json!([{"id":"tool","doc":"Explain.","parameters":[],"result":{"type":"unknown"}}]);
    assert!(validate("toy", "example.toy", &value).is_err());
}

#[tokio::test]
#[ignore = "needs the pinned SDK worker, jail and relay fixture"]
async fn pinned_worker_relays_live_events_and_nested_form_validators() {
    tokio::task::LocalSet::new().run_until(prove_relay()).await;
}

async fn prove_relay() {
    use crate::server::{NativeClock, NativeRandom, NativeSpawner};
    use std::time::{Duration, Instant};
    use vis_gateway_core::{Body, Gateway, Ports, Request, ports::Readiness, services::Services};

    let home = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let root_dir = scratch.0.join("project");
    source(
        &root_dir.join(".vis/extensions"),
        "relay_demo.py",
        fs::read(path("VIS_UPSYNC_LOOSE_SOURCE").join("loose_view_relay.py")).unwrap(),
    );
    let runtime = Arc::new(pinned_package(&home));
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = Rc::new(Gateway::with_services(
        vis_gateway_core::Config {
            token: "relay-test".into(),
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
            ..Default::default()
        },
    ));
    let sid = NativeRandom.uuid().unwrap();
    let (extensions, declarations, failures) = Extensions::load_report(
        home,
        Some(root_dir),
        &resources,
        ConfigSources {
            global: false,
            project: true,
        },
        runtime,
        HostContext {
            store,
            session: sid.clone(),
            attachments: Default::default(),
            gateway: Rc::downgrade(&gateway),
        },
    )
    .await
    .unwrap();
    assert_eq!(names(&declarations), ["relay-demo"]);
    assert_eq!(failures.len(), 0);
    let invoke = |name| {
        extensions.call(
            name,
            HostArguments {
                session: None,
                args: vec![],
                kwargs: None,
                tool_args: None,
                call_display: None,
            },
        )
    };
    async fn request(gateway: &Gateway, method: &str, path: &str, payload: Value) -> Value {
        let mut req = Request::new(method, path).with_body(serde_json::to_vec(&payload).unwrap());
        req.headers.insert("x-vis-protocol", "25");
        req.headers.insert("authorization", "Bearer relay-test");
        let response = gateway.handle(req).await;
        let Body::Bytes(bytes) = response.body else {
            panic!("expected a finite reply")
        };
        let value: Value = serde_json::from_slice(&bytes).unwrap();
        assert_eq!(response.status, 200, "{value}");
        value
    }
    let budget = Duration::from_secs(8);
    let view = invoke("relay.open").await.unwrap();
    let view = view.as_str().unwrap();
    let path = format!("/v1/sessions/{sid}/views/{view}/actions");
    let reply = request(
        &gateway,
        "POST",
        &path,
        json!({"action":"activate","node_id":"go"}),
    )
    .await;
    assert_eq!(reply["is_accepted"], true);
    tokio::time::timeout(budget, async {
        loop {
            if invoke("relay.last_event").await.unwrap() == "go" {
                break;
            }
            tokio::time::sleep(Duration::from_millis(20)).await;
        }
    })
    .await
    .expect("worker did not receive the View action");
    let mut ask = Box::pin(invoke("relay.ask"));
    let scope = format!("/v1/sessions/{sid}/views");
    let form = tokio::time::timeout(budget, async {
        let path = format!("{scope}/input");
        loop {
            let response = request(&gateway, "GET", &path, Value::Null).await;
            if let Some(id) = response["requests"][0]["id"].as_str() {
                break id.to_owned();
            }
            tokio::select! {
                result = &mut ask => panic!("worker returned before the input opened: {result:?}"),
                () = tokio::time::sleep(Duration::from_millis(20)) => {},
            }
        }
    })
    .await
    .expect("worker did not open the form");
    let path = format!("{scope}/{form}/actions");
    for (name, accepted) in [("No", false), ("Ada", true)] {
        let action = request(
            &gateway,
            "POST",
            &path,
            json!({"action":"submit","values":{"full_name":name}}),
        );
        let reply = tokio::time::timeout(budget, async {
            tokio::select! {
                biased;
                reply = action => reply,
                result = &mut ask => panic!("worker returned before the submit response: {result:?}"),
            }
        }).await.expect("validation did not finish");
        assert_eq!(reply["is_accepted"], accepted, "{reply}");
        if !accepted {
            assert_eq!(reply["errors"]["full_name"], "Use Ada.");
        }
    }
    assert_eq!(
        tokio::time::timeout(budget, ask).await.unwrap().unwrap(),
        "Ada"
    );
    services::release_session(&sid);
}

#[tokio::test]
#[ignore = "needs the pinned SDK worker and OS jail"]
async fn pinned_discovery_honors_scope_globs_reload_and_manifest_precedence() {
    use super::super::super::{InstallHost, InstallOptions, symlink};

    let staged = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let home = scratch.0.join("state");
    let root_dir = scratch.0.join("project");
    let global = home.join("extensions");
    let project = root_dir.join(".vis/extensions");
    let explicit = root_dir.join("glob/pack");
    let greet = |prefix| {
        format!(
            "from __future__ import annotations\nfrom blockether import vis\next = vis.Extension('hello', description={prefix:?}, prompt='Use greet.')\nasync def greet() -> str:\n    \"\"\"Return the test message.\"\"\"\n    return {prefix:?}\next.expose(greet, name='greet')\n"
        )
    };
    source(&global, "global.py", greet("global"));
    symlink(staged.join("runtimes"), home.join("runtimes")).unwrap();
    source(&project, "project.py", greet("project"));
    source(&project, "test_skip.py", "raise RuntimeError('excluded')");
    source(&explicit, "extension.py", greet("explicit"));
    source(
        &root_dir,
        "vis.yaml",
        "extensions:\n  packed:\n    source: 'glob/*'\n",
    );
    let runtime = Arc::new(pinned_package(&staged));
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let realm = ConfigSources::default();
    let scan = || pick(&home, &user, Some(&root_dir), realm, &runtime, &resources);
    let (rows, failures) = scan().await.unwrap();
    assert!(failures.is_empty(), "{failures:?}");
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].declaration["description"], "explicit");
    assert_eq!(rows[0].source_dir.as_ref(), Some(&explicit));
    assert!(rows[0].project);
    let cached = || CACHE.with_borrow(|cache| cache.declarations.len());
    assert_eq!(cached(), 3);
    let (rows, failures) = scan().await.unwrap();
    assert_eq!(failures.len(), 0);
    assert_eq!(rows[0].declaration["description"], "explicit");
    assert_eq!(cached(), 3);
    clear();
    assert_eq!(cached(), 0);

    let manifest = scratch.0.join("manifest");
    source(&manifest, "vis-extension.json", serde_json::to_vec(&json!({
        "name":"hello","version":"1.0.0","description":"Reviewed package.","category":"tools","prompt":"Use greet.",
        "contract_version":2,"implementations":{(runtime.descriptor().id.clone()):"greeter.py"},
        "tools":[{"id":"greet","doc":"Return a greeting.","parameters":[],"result":{"type":"string"}}]
    })).unwrap());
    source(
        &manifest,
        "greeter.py",
        "async def greet():\n    return 'manifest'\n",
    );
    let (state, operator, jail, packages, stage) = (
        home.clone(),
        user.clone(),
        resources.clone(),
        project.join(".runtimes").join(&runtime.descriptor().id),
        staged.clone(),
    );
    tokio::task::spawn_blocking(move || {
        InstallHost {
            home: &state,
            user: &operator,
            resources: &jail,
            catalog: &state.join("extension-approvals"),
            runtime: pinned_package(&stage),
            artifact_limit: (256, 8 << 20),
        }
        .install_with(&packages, &manifest, InstallOptions::default())
        .unwrap();
    })
    .await
    .unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (extensions, declarations, failures) = Extensions::load_report(
        home,
        Some(root_dir),
        &resources,
        realm,
        runtime,
        HostContext {
            store,
            session: "manifest-proof".into(),
            attachments: Default::default(),
            gateway: Default::default(),
        },
    )
    .await
    .unwrap();
    assert_eq!(failures.len(), 0);
    assert_eq!(names(&declarations), ["hello"]);
    assert!(!extensions.contains("greet"));
    let value = extensions
        .call(
            "hello/greet",
            HostArguments {
                session: None,
                args: vec![],
                kwargs: None,
                tool_args: None,
                call_display: None,
            },
        )
        .await
        .unwrap();
    assert_eq!(value, "manifest");
}

#[tokio::test]
#[ignore = "needs the pinned Toy worker and OS jail resources"]
async fn pinned_loose_workers_use_declarations_without_receipts() {
    use vis_gateway_core::services::SettingTarget;

    let staged = path("VIS_LX4_TOY_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let home = scratch.0.join("state");
    fs::create_dir(&home).unwrap();
    super::super::super::symlink(staged.join("runtimes"), home.join("runtimes")).unwrap();
    let root_dir = scratch.0.join("work");
    let directory = root_dir.join("source");
    source(
        &root_dir,
        "vis.yaml",
        "extensions:
  fixture:
    source: 'source/*.toy'
",
    );
    source(&directory, "extension.toy", "greeting:access-first");
    source(&root_dir.join("write"), "ready.txt", "before");
    let grant = root_dir.join("write/ready.txt");
    let runtime =
        Arc::new(Package::resolve_at(&staged, "toy", "1.0.0", Target::host().unwrap()).unwrap());
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let realm = ConfigSources {
        global: false,
        project: true,
    };
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = HostContext {
        store,
        session: "6dc91f41-a9df-409b-a348-2100d4c55a2e".into(),
        attachments: Default::default(),
        gateway: Default::default(),
    };
    let bind = || async {
        let (mut rows, failed) = pick(&home, &user, Some(&root_dir), realm, &runtime, &resources)
            .await
            .unwrap();
        assert_eq!((rows.len(), failed.len()), (1, 0));
        let snapshot = rows.pop().unwrap();
        let identity = snapshot.loose_review.as_ref().unwrap().1.clone();
        let (worker, bound, decl) = start(
            runtime.clone(),
            &resources,
            user.clone(),
            snapshot,
            &host,
            StartOptions {
                specs: vec![],
                sources: realm,
                nested: None,
                automation_input: None,
                activity: None,
                worker_settings: Object::new(),
            },
        )
        .await
        .unwrap();
        let extensions = Extensions::with_worker(worker, bound, &decl);
        (identity, extensions)
    };
    async fn call(extensions: &Extensions) -> Value {
        extensions
            .call(
                "greet",
                HostArguments {
                    session: None,
                    args: vec![],
                    kwargs: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .await
            .unwrap()
    }

    let (id, ext) = bind().await;
    assert_eq!(call(&ext).await, "false:allowed");
    let rows = setting_owner::Catalog::scan(
        home.clone(),
        Some(root_dir.clone()),
        realm,
        vec![runtime.clone()],
        &resources,
    )
    .await
    .read(
        &resources,
        &host,
        SettingTarget {
            root: root_dir.to_str(),
            scope: "project",
            id: None,
            sources: realm,
        },
    )
    .await
    .sections;
    assert_eq!(rows.len(), 1, "{rows:?}");
    vis_testkit::validate_schema("gateway", "settings_extension", &rows[0]).unwrap();
    assert!(rows[0].get("access_review").is_none());
    source(&directory, "extension.toy", "greeting:access-second");
    drop(ext);
    let (new_id, ext) = bind().await;
    assert_ne!(id, new_id);
    assert_eq!(call(&ext).await, "false:allowed");
    drop(ext);
    source(&directory, "extension.toy", "greeting:write-path");
    let (_, ext) = bind().await;
    assert_eq!(call(&ext).await, "pending");
    assert_eq!(fs::read_to_string(&grant).unwrap(), "before");
    assert!(!home.join("extension-approvals").exists());
    assert!(!directory.join("unexpected").exists());
}

#[test]
fn bind_access_requests_is_only_for_discovered_extensions() {
    let mut frame = json!({"id":2,"op":"bind","package_dir":"/work","implementation":"greet.toy",
        "declaration":{"name":"greeting","contract_version":2,"runtime":"toy","version":"1.0.0",
            "description":"A loose greeting.","tools":[],"implementations":{"toy":"greet.toy"}},
        "prepared":{},"access_requests":true});
    assert!(vis_testkit::validate_schema("runtime-protocol", "bind_request", &frame).is_err());
    frame["origin"] = json!("discovered");
    vis_testkit::validate_schema("runtime-protocol", "bind_request", &frame).unwrap();
}

#[tokio::test]
#[ignore = "needs both pinned extension worker packages and OS jail resources"]
async fn pinned_workers_call_scoped_metadata_services() {
    tokio::task::LocalSet::new()
        .run_until(prove_metadata())
        .await;
}

async fn prove_metadata() {
    use crate::server::{NativeClock, NativeRandom, NativeSpawner};
    use std::time::Instant;
    use vis_gateway_core::{
        Gateway, Ports,
        ports::Readiness,
        services::{ApiFuture, ProviderOp, ProviderRoutes, Services},
    };

    struct Catalog;
    impl ProviderRoutes for Catalog {
        fn provider(
            &self,
            op: ProviderOp,
            _: Option<String>,
            _: Option<String>,
            _: Value,
        ) -> ApiFuture<'_, Value> {
            assert_eq!(op, ProviderOp::Catalog);
            Box::pin(async {
                Ok(json!({"models":[
                    {"provider":"one","id":"unavailable","is_available":false},
                    {"provider":"one","id":"wanted","is_available":true},
                    {"provider":"two","id":"other","is_available":true}
                ]}))
            })
        }
    }

    let home = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let snapshot_dir = scratch.0.join("source");
    let work_dir = scratch.0.join("work");
    fs::create_dir(&work_dir).unwrap();
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = Rc::new(Gateway::with_services(
        Default::default(),
        Ports {
            clock: Rc::new(NativeClock(Instant::now())),
            random: Rc::new(NativeRandom),
            spawner: Rc::new(NativeSpawner),
        },
        Readiness::Ready,
        Services {
            store: Rc::new(store.clone()),
            providers: Rc::new(Catalog),
            ..Default::default()
        },
    ));
    let host = HostContext {
        store,
        session: "metadata-proof".into(),
        attachments: Default::default(),
        gateway: Rc::downgrade(&gateway),
    };
    let mut runtimes = discover_installed(&home).unwrap();
    let inventory: Value = serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../tests/sdk/extension-services.json"
    )))
    .unwrap();
    let (external, probes) = runtimes
        .iter()
        .find_map(|runtime| {
            let data = fs::read(runtime.root().join("vis-tests.json")).ok()?;
            let probes: Value = serde_json::from_slice(&data).unwrap();
            probes.get("services")?;
            Some((runtime.descriptor().id.clone(), probes))
        })
        .expect("staged runtime with SDK service probes");
    let proof = &probes["services"];
    let file = proof["file"].as_str().unwrap();
    assert_eq!(
        Path::new(file).file_name().and_then(|v| v.to_str()),
        Some(file)
    );
    for (service, file, entry, code, result, want) in [
        (
            "log",
            "proof.py",
            "proof.py",
            r#"from blockether import vis
from blockether.vis._binding import get
ext = vis.Extension()

@ext.tool(name="proof")
async def proof() -> str:
    """Call a logging service."""
    get("sync").backend.log("info", "Metadata service proof", None)
    return "logged"

"#,
            "string",
            json!("logged"),
        ),
        (
            "temp-dir",
            proof["file"].as_str().unwrap(),
            proof["entry"].as_str().unwrap(),
            proof["code"].as_str().unwrap(),
            "array",
            json!([{"session_id":"metadata-proof", "turn":1, "is_child":false}, 1, "wanted"]),
        ),
    ] {
        let id = inventory
            .as_object()
            .unwrap()
            .iter()
            .find_map(|(id, row)| {
                row["emitted"]
                    .as_array()?
                    .iter()
                    .any(|name| name == service)
                    .then_some(id)
            })
            .unwrap();
        let id = if id == "external" { &external } else { id };
        let idx = runtimes
            .iter()
            .position(|runtime| runtime.descriptor().id == *id)
            .unwrap();
        let runtime = Arc::new(runtimes.swap_remove(idx));
        source(&snapshot_dir, file, code);
        let (worker, bound, declaration) = start(runtime, &resources, user.clone(), Snapshot {
            id: NativeRandom.uuid().unwrap(),
            scratch: Scratch(work_dir.clone()),
            root: snapshot_dir.clone(),
            installed: snapshot_dir.join(file),
            declaration: json!({"contract_version":2, "implementations":{(id):entry}, "name":"metadata", "description":"Test metadata services.", "env":["PATH"], "tools":[{"id":"proof", "doc":"Call a metadata service.", "parameters":[], "result":{"type":result}}]}),
            implementation: entry.into(),
            native_entry: None,
            built_in: None,
            prepared: Object::new(),
            policy: Policy { enabled: true, ..Default::default() },
            session_root: None,
            project: false,
            source_dir: None,
            loose_review: None,
            state_directory: None,
            vis_home: None,
            programs: BTreeMap::new(),
            host_programs: BTreeMap::new(),
        }, &host, StartOptions { specs: vec![], sources: ConfigSources::default(), nested: None, automation_input: None, activity: None, worker_settings: Object::new() }).await.unwrap();
        let extensions = Extensions::with_worker(worker, bound, &declaration);
        let value = extensions
            .call(
                "metadata/proof",
                HostArguments {
                    session: None,
                    args: vec![],
                    kwargs: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .await
            .unwrap();
        if service == "temp-dir" {
            let mut rows = value.as_array().unwrap().clone();
            let dir = rows.pop().unwrap();
            vis_testkit::assert_schema(
                "extension-host",
                "temp-dir_service",
                &json!({"payload": null, "result": dir}),
            );
            let dir = Path::new(dir.as_str().unwrap());
            assert_eq!(dir.parent(), Some(work_dir.as_path()));
            tokio::time::timeout(std::time::Duration::from_secs(3), async {
                while dir.exists() {
                    tokio::time::sleep(std::time::Duration::from_millis(10)).await;
                }
            })
            .await
            .unwrap();
            assert_eq!(Value::Array(rows), want, "{id}");
            let notices = gateway.events().take_notices("metadata-proof");
            assert_eq!(notices.len(), 1);
            let notice = &notices[0];
            assert_eq!(notice["text"], "Worker notice");
            assert_eq!(notice["extension"], "metadata");
            assert_eq!(notice["level"], "success");
            assert_eq!(notice["scope"], "session");
            assert_eq!(notice["notice_id"], "metadata-test");
        } else {
            assert_eq!(value, want, "{id}");
        }
        drop(extensions);
        fs::create_dir_all(&work_dir).unwrap();
    }
}
