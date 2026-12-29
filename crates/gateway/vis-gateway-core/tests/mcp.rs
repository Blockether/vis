use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
};
use vis_codec::lock::Lock;
use vis_contract::{config::McpServer, mcp::McpMethod};
use vis_gateway_core::{
    ApiError, Body, Config, Gateway, Header, Ports, Request,
    mcp::{Catalog, Connection, Definition, Host, MemoryHost, Registry},
    ports::Readiness,
    services::{ApiFuture, Services},
    store::{SettingChanges, SettingOwner, Settings, Store, StoreError, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_testkit::assert_schema;

fn server(spec: &Value) -> McpServer {
    McpServer::read(spec).unwrap()
}

fn stdio(command: &str) -> McpServer {
    server(&json!({"transport":"stdio","command":command}))
}

#[derive(Default)]
struct Fixture(MemoryHost, AtomicUsize);

impl Host for Fixture {
    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        self.0.definitions(owner)
    }
    fn write(
        &self,
        owner: SettingOwner,
        name: String,
        def: Option<McpServer>,
    ) -> ApiFuture<'_, ()> {
        self.0.write(owner, name, def)
    }
    fn connect(&self, def: Definition) -> ApiFuture<'_, Arc<dyn Connection>> {
        Box::pin(async move {
            self.1.fetch_add(1, Ordering::SeqCst);
            let remote = def.spec.remote();
            let needed = remote.is_some_and(|remote| remote.url == "http://127.0.0.1/auth");
            let tools = if needed {
                vec![]
            } else {
                vec![
                    json!({"name":"echo","description":"Return a value","inputSchema":{"type":"object"}}),
                    json!({"name":"private","_meta":{"ui":{"visibility":["model"]}}}),
                ]
            };
            Ok(Arc::new(Peer(Catalog {
                tools,
                needs_auth: needed,
                ..Catalog::default()
            })) as Arc<dyn Connection>)
        })
    }
}

#[derive(Default)]
struct FirstConnectWaits(AtomicBool);

impl Host for FirstConnectWaits {
    fn connect(&self, _: Definition) -> ApiFuture<'_, Arc<dyn Connection>> {
        if self.0.swap(true, Ordering::SeqCst) {
            Box::pin(async { Ok(Arc::new(Peer(Catalog::default())) as Arc<dyn Connection>) })
        } else {
            Box::pin(std::future::pending())
        }
    }
}

#[test]
fn a_cancelled_stdio_start_does_not_hold_the_link_open() {
    use std::{
        future::Future,
        task::{Context, Poll, Waker},
    };
    let registry = Registry::new(Arc::new(FirstConnectWaits::default()));
    let owner = SettingOwner::Global;
    let def = Definition {
        name: "fixture".into(),
        spec: stdio("fixture"),
        managed: true,
    };
    let mut cancelled = Box::pin(registry.start(owner.clone(), def.clone()));
    assert!(matches!(
        cancelled
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop())),
        Poll::Pending
    ));
    drop(cancelled);
    ready(registry.start(owner.clone(), def.clone()));
    let row = registry.summary(std::slice::from_ref(&owner), &owner, &def);
    assert!(row.is_connected);
}

#[derive(Default)]
struct RestartHost {
    definitions: MemoryHost,
    opened: AtomicUsize,
    calls: Arc<AtomicUsize>,
    fail_handshake: bool,
}

impl Host for RestartHost {
    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        self.definitions.definitions(owner)
    }
    fn connect(&self, _: Definition) -> ApiFuture<'_, Arc<dyn Connection>> {
        let first = self.opened.load(Ordering::SeqCst) == 0;
        self.opened.fetch_add(1, Ordering::SeqCst);
        let calls = self.calls.clone();
        let fail = self.fail_handshake;
        Box::pin(async move {
            if first && fail {
                return Err(ApiError::new(503, "mcp/unavailable", "Handshake failed."));
            }
            Ok(Arc::new(RestartPeer {
                catalog: Catalog::default(),
                is_first: first,
                closed: AtomicBool::new(false),
                calls,
            }) as Arc<dyn Connection>)
        })
    }
}

struct RestartPeer {
    catalog: Catalog,
    is_first: bool,
    closed: AtomicBool,
    calls: Arc<AtomicUsize>,
}
impl Connection for RestartPeer {
    fn catalog(&self) -> &Catalog {
        &self.catalog
    }
    fn is_closed(&self) -> bool {
        self.closed.load(Ordering::SeqCst)
    }
    fn call(&self, _: McpMethod, _: Value) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            self.calls.fetch_add(1, Ordering::SeqCst);
            if self.is_first {
                self.closed.store(true, Ordering::SeqCst);
                return Err(ApiError::new(
                    400,
                    "mcp/timeout",
                    "The MCP server timed out.",
                ));
            }
            Ok(json!({"resources": []}))
        })
    }
}

#[test]
fn background_reconcile_repairs_global_links_but_respects_kill_and_scope() {
    let host = Arc::new(RestartHost {
        fail_handshake: true,
        ..Default::default()
    });
    let registry = Registry::new(host.clone());
    let owner = SettingOwner::Global;
    let name = "fixture".to_owned();
    let spec = stdio("fixture");
    ready(
        host.definitions
            .write(owner.clone(), name.clone(), Some(spec.clone())),
    )
    .unwrap();
    ready(host.definitions.write(
        SettingOwner::Session("session".into()),
        "private".into(),
        Some(spec.clone()),
    ))
    .unwrap();
    ready(registry.reconcile_global()).unwrap();
    assert_eq!(host.opened.load(Ordering::SeqCst), 1);
    ready(registry.reconcile_global()).unwrap();
    let def = ready(registry.own(&owner)).unwrap().remove(&name).unwrap();
    let summary = || json!(registry.summary(std::slice::from_ref(&owner), &owner, &def));
    assert_eq!(summary()["is_connected"], true);
    ready(registry.reconcile_global()).unwrap();
    assert_eq!(host.opened.load(Ordering::SeqCst), 2);
    ready(host.definitions.write(owner.clone(), name.clone(), None)).unwrap();
    ready(registry.reconcile_global()).unwrap();
    assert_eq!(summary()["is_connected"], false);
    ready(
        host.definitions
            .write(owner.clone(), name.clone(), Some(spec)),
    )
    .unwrap();
    ready(registry.reconcile_global()).unwrap();
    assert_eq!(host.opened.load(Ordering::SeqCst), 3);
    ready(registry.disconnect(owner.clone(), name, true));
    ready(registry.reconcile_global()).unwrap();
    assert_eq!(host.opened.load(Ordering::SeqCst), 3);
    assert_eq!(summary()["is_killed"], true);
}

#[test]
fn a_closed_connection_is_replaced_without_retrying_the_failed_request() {
    let host = Arc::new(RestartHost::default());
    let registry = Registry::new(host.clone());
    let owner = SettingOwner::Global;
    let name = "fixture";
    ready(
        host.definitions
            .write(owner.clone(), name.into(), Some(stdio("fixture"))),
    )
    .unwrap();
    let owners = std::slice::from_ref(&owner);
    let call = || ready(registry.call(owners, name, McpMethod::ListResources, json!({}), false));
    assert!(call().is_err());
    assert_eq!(
        (
            host.opened.load(Ordering::SeqCst),
            host.calls.load(Ordering::SeqCst)
        ),
        (1, 1)
    );
    let def = ready(registry.effective(owners))
        .unwrap()
        .remove(name)
        .unwrap()
        .1;
    let row = json!(registry.summary(owners, &owner, &def));
    assert_eq!(row["status"], "unhealthy");
    assert_eq!(row["is_connected"], false);
    assert_eq!(call().unwrap(), json!({"resources": []}));
    assert_eq!(
        (
            host.opened.load(Ordering::SeqCst),
            host.calls.load(Ordering::SeqCst)
        ),
        (2, 2)
    );
}

#[test]
fn a_failed_handshake_does_not_block_the_next_request() {
    let host = Arc::new(RestartHost {
        fail_handshake: true,
        ..Default::default()
    });
    let registry = Registry::new(host.clone());
    let owner = SettingOwner::Global;
    ready(
        host.definitions
            .write(owner.clone(), "fixture".into(), Some(stdio("fixture"))),
    )
    .unwrap();
    let call = || {
        ready(registry.call(
            std::slice::from_ref(&owner),
            "fixture",
            McpMethod::ListResources,
            json!({}),
            false,
        ))
    };
    assert!(call().is_err());
    assert_eq!(
        (
            host.opened.load(Ordering::SeqCst),
            host.calls.load(Ordering::SeqCst)
        ),
        (1, 0)
    );
    assert_eq!(call().unwrap(), json!({"resources": []}));
    assert_eq!(
        (
            host.opened.load(Ordering::SeqCst),
            host.calls.load(Ordering::SeqCst)
        ),
        (2, 1)
    );
}

struct Peer(Catalog);
impl Connection for Peer {
    fn catalog(&self) -> &Catalog {
        &self.0
    }
    fn call(&self, _: McpMethod, params: Value) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            Ok(json!({"content":[{"type":"text","text":params["arguments"]["value"]}]}))
        })
    }
}

fn setup() -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            mcp: Arc::new(Registry::new(Arc::new(Fixture::default()))),
            ..Services::default()
        },
    )
}

fn request(g: &Gateway, method: &str, path: &str, body: Value, status: u16, schema: &str) -> Value {
    let mut r = Request::new(method, path);
    if !body.is_null() {
        r = r.with_body(serde_json::to_vec(&body).unwrap());
    }
    r.headers.insert(Header::Protocol, "26");
    let response = ready(g.handle(r));
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite reply");
    };
    let result: Value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(response.status, status, "{result}");
    assert_schema("gateway", schema, &result);
    result
}

const SERVERS: &str = "/v1/mcp/servers";
const ROW: &str = "/v1/mcp/servers/figma-dev";

#[test]
fn inventory_save_preserves_credentials_and_lifecycle_holds_down_server() {
    let g = setup();
    let write = |method, route, name, with_secrets| {
        let mut server =
            json!({"transport":"stdio","command":"fixture-mcp","args":["mode"],"timeout_ms":1400});
        if with_secrets {
            server["env"] = json!({"PRIVATE_KEY":"marker-value"});
        }
        request(
            &g,
            method,
            route,
            json!({"name":name,"server":server}),
            200,
            "mcp_server",
        )
    };
    let first = write("POST", SERVERS, "Fígma DEV", true);
    assert_eq!(first["name"], "figma-dev");
    // A save connects at once, not at the next supervisor tick.
    assert_eq!(first["status"], "connected");
    let edited = write("POST", SERVERS, "figma-dev", false);
    assert_eq!(edited["env_names"], json!(["PRIVATE_KEY"]));
    assert!(!edited.to_string().contains("marker-value"));
    let inventory = request(&g, "GET", SERVERS, Value::Null, 200, "mcp_servers");
    assert_eq!(inventory["servers"], json!([edited]));
    let row = |operation, body| {
        request(
            &g,
            "POST",
            &format!("{ROW}/actions/{operation}"),
            body,
            200,
            "mcp_server",
        )
    };
    assert_eq!(row("kill", Value::Null)["is_killed"], true);
    assert!(
        ready(g.services().mcp.call(
            &[SettingOwner::Global],
            "figma Dev",
            McpMethod::ListTools,
            json!({}),
            false
        ))
        .is_err()
    );
    assert_eq!(row("start", Value::Null)["tools"], 2);
    for (app, method) in [(true, McpMethod::GetPrompt), (false, McpMethod::Ping)] {
        let error = ready(g.services().mcp.call(
            &[SettingOwner::Global],
            "figma-dev",
            method,
            json!({}),
            app,
        ))
        .unwrap_err();
        assert_eq!(error.status, 403);
    }
    let list = ready(g.services().mcp.call(
        &[SettingOwner::Global],
        "figma-dev",
        McpMethod::ListTools,
        json!({}),
        true,
    ))
    .unwrap();
    assert_eq!(list["tools"].as_array().unwrap().len(), 1);
    assert!(
        ready(g.services().mcp.call(
            &[SettingOwner::Global],
            "figma-dev",
            McpMethod::CallTool,
            json!({"name":"private"}),
            true
        ))
        .is_err()
    );
    assert_eq!(
        row("enable", json!({"enabled":false}))["status"],
        "disabled"
    );
    assert_eq!(row("start", Value::Null)["status"], "disabled");
    assert_eq!(
        request(&g, "DELETE", ROW, Value::Null, 200, "mcp_deleted")["is_deleted"],
        true
    );
    assert_eq!(
        request(&g, "GET", SERVERS, Value::Null, 200, "mcp_servers")["servers"],
        json!([])
    );
}

#[test]
fn probe_asks_for_oauth_without_writing_and_missing_flow_is_typed() {
    let g = setup();
    let test = request(
        &g,
        "POST",
        &format!("{SERVERS}/actions/test"),
        json!({"name":"remote","server":{"transport":"streamable_http","url":"http://127.0.0.1/auth"}}),
        200,
        "mcp_test",
    );
    assert_eq!(
        test,
        json!({"name":"remote","is_connected":false,"needs_auth":true,"tools":[]})
    );
    assert_eq!(
        request(&g, "GET", SERVERS, Value::Null, 200, "mcp_servers")["servers"],
        json!([])
    );
    request(
        &g,
        "POST",
        SERVERS,
        json!({"name":"remote","server":{"transport":"streamable_http","url":"http://127.0.0.1/auth"}}),
        200,
        "mcp_server",
    );
    let mode = request(
        &g,
        "POST",
        &format!("{SERVERS}/remote/auth/start"),
        json!({"callback_mode":7}),
        400,
        "error_response",
    );
    assert_eq!(mode["error"]["type"], "invalid-request");
    let flow = |op, status, schema| {
        request(
            &g,
            "POST",
            &format!("{ROW}/auth/{op}"),
            json!({"flow_id":" nonexistent "}),
            status,
            schema,
        )
    };
    assert_eq!(
        flow("poll", 404, "error_response")["error"]["type"],
        "oauth-flow-not-found"
    );
    assert_eq!(
        flow("cancel", 200, "mcp_auth_cancelled"),
        json!({"flow_id":"nonexistent","is_cancelled":true})
    );
    let error = request(
        &g,
        "POST",
        &format!("{ROW}/actions/kill?scope=project"),
        Value::Null,
        400,
        "error_response",
    );
    assert_eq!(error["error"]["type"], "global-only");
}

#[derive(Default)]
struct Scopes {
    values: Lock<BTreeMap<SettingOwner, Settings>>,
    reject_write: AtomicBool,
}

impl Store for Scopes {
    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        Box::pin(async move { Ok(self.values.lock().get(&owner).cloned().unwrap_or_default()) })
    }

    fn settings_write(
        &self,
        owner: SettingOwner,
        expected: Settings,
        changes: SettingChanges,
    ) -> StoreFuture<'_, Settings> {
        Box::pin(async move {
            let mut rows = self.values.lock();
            let values = rows.entry(owner).or_default();
            if self.reject_write.swap(false, Ordering::SeqCst) {
                values.insert("sounds".into(), json!(false));
            }
            if *values != expected {
                return Err(StoreError::Conflict);
            }
            for (key, value) in changes {
                match value {
                    Some(v) => {
                        values.insert(key, v);
                    }
                    None => {
                        values.remove(&key);
                    }
                }
            }
            Ok(values.clone())
        })
    }
}

#[test]
fn scoped_definitions_keep_the_pinned_keys_and_reveal_inherited_rows() {
    let store = Arc::new(Scopes::default());
    let group = SettingOwner::Session("outer".into());
    let session = SettingOwner::Session("session".into());
    let owners = [SettingOwner::Global, group.clone(), session.clone()];
    let host = Arc::new(MemoryHost::default());
    let make = || Registry::new(host.clone()).with_scoped_store(store.clone());
    let registry = make();
    let group_spec = json!({"transport":"stdio","command":"group"});
    let session_spec = json!({"transport":"streamable_http","url":"https://mcp.invalid",
        "auth":{"client_secret":"${MCP_FIXTURE_SECRET}"}});
    ready(store.settings_write(
        group.clone(),
        Settings::new(),
        SettingChanges::from([
            (
                "config:mcp/servers:Local Tool".into(),
                Some(group_spec.clone()),
            ),
            // Vis cannot read this row. The others still count.
            (
                "config:mcp/servers:broken".into(),
                Some(json!({"transport":"stdio"})),
            ),
            ("config:engines:local-tool".into(), Some(json!(true))),
        ]),
    ))
    .unwrap();
    store.reject_write.store(true, Ordering::SeqCst);
    ready(registry.write(
        group.clone(),
        "local-tool".into(),
        Some(server(&group_spec)),
    ))
    .unwrap();
    let group_settings = ready(store.settings_read(group.clone())).unwrap();
    assert_eq!(group_settings.len(), 4);
    assert_eq!(group_settings["sounds"], false);
    assert_eq!(group_settings["config:mcp/servers:local-tool"], group_spec);
    assert!(!group_settings.contains_key("config:mcp/servers:Local Tool"));

    ready(registry.write(
        session.clone(),
        "local-tool".into(),
        Some(server(&session_spec)),
    ))
    .unwrap();
    let mut literal = session_spec.clone();
    literal["auth"]["client_secret"] = json!("fixture-literal");
    assert_eq!(
        ready(registry.write(session.clone(), "local-tool".into(), Some(server(&literal))))
            .unwrap_err()
            .status,
        503
    );

    let reopened = make();
    let effective = ready(reopened.effective(&owners)).unwrap();
    assert_eq!(effective["local-tool"].0, session);
    assert_eq!(json!(effective["local-tool"].1.spec), session_spec);
    ready(reopened.write(session, "local-tool".into(), None)).unwrap();
    let inherited = ready(reopened.effective(&owners)).unwrap();
    assert_eq!(inherited["local-tool"].0, group);
    assert_eq!(json!(inherited["local-tool"].1.spec), group_spec);
    assert!(!inherited.contains_key("broken"));
    ready(reopened.set_available(owners[1].clone(), "local-tool".into(), false)).unwrap();
    let key = vis_gateway_core::mcp::resource_setting("local-tool");
    assert_eq!(
        key,
        "mcp_11b9cfe814ff451d741d8a1bb49fdba1dd52d876b6ab178711192a65e2e68a53"
    );
    assert_eq!(ready(store.settings_read(group)).unwrap()[&key], false);
    let reopened = make();
    let effective = ready(reopened.effective(&owners)).unwrap();
    assert!(!reopened.enabled(&owners, &effective["local-tool"].1));
    ready(reopened.set_available(owners[2].clone(), "local-tool".into(), true)).unwrap();
    let effective = ready(reopened.effective(&owners)).unwrap();
    assert!(reopened.enabled(&owners, &effective["local-tool"].1));
}

#[test]
fn project_servers_connect_once_per_session_and_refresh_after_edits() {
    let host = Arc::new(Fixture::default());
    let registry = Registry::new(host.clone());
    let group = SettingOwner::Project("project".into());
    let scope = |id: &str| {
        [
            SettingOwner::Global,
            group.clone(),
            SettingOwner::Session(id.into()),
        ]
    };
    let name = "echo";
    ready(registry.write(group.clone(), name.into(), Some(stdio("fixture")))).unwrap();
    let list = |id| {
        ready(registry.call(&scope(id), name, McpMethod::ListTools, json!({}), false)).unwrap()
    };
    assert_eq!(list("first")["tools"][0]["name"], name);
    list("first");
    list("second");
    assert_eq!(host.1.load(Ordering::SeqCst), 2);
    ready(registry.release_session("first"));
    list("second");
    assert_eq!(host.1.load(Ordering::SeqCst), 2);
    list("first");
    assert_eq!(host.1.load(Ordering::SeqCst), 3);
    ready(registry.write(group.clone(), name.into(), Some(stdio("new-fixture")))).unwrap();
    list("first");
    list("second");
    assert_eq!(host.1.load(Ordering::SeqCst), 5);
}

// An edit from a client cannot read the saved env values. It names the values to keep,
// changes others, and drops the names it leaves out.
#[test]
fn an_edit_keeps_the_named_saved_values_and_drops_the_others() {
    let g = setup();
    let written = |env: Value| json!({"transport":"stdio","command":"fixture-mcp","env":env});
    request(
        &g,
        "POST",
        SERVERS,
        json!({"name":"figma-dev","server":written(json!({"A":"saved-a","B":"saved-b"}))}),
        200,
        "mcp_server",
    );
    let edited = request(
        &g,
        "POST",
        SERVERS,
        json!({"name":"figma-dev","server":written(json!({"C":"new-c"})),"keep_env":["A"]}),
        200,
        "mcp_server",
    );
    assert_eq!(edited["env_names"], json!(["A", "C"]));
    let saved = ready(g.services().mcp.own(&SettingOwner::Global)).unwrap();
    assert_eq!(
        json!(saved["figma-dev"].spec)["env"],
        json!({"C":"new-c","A":"saved-a"})
    );
    let refused = request(
        &g,
        "POST",
        SERVERS,
        json!({"name":"figma-dev","server":written(json!({})),"keep_env":["B"]}),
        400,
        "error_response",
    );
    assert_eq!(refused["error"]["type"], "invalid-server");
}

// The saved `env` belongs to the child process. A server that becomes remote has no place for it.
#[test]
fn a_saved_server_can_change_its_transport() {
    let g = setup();
    let save = |body: Value| request(&g, "POST", SERVERS, body, 200, "mcp_server");
    save(json!({"name":"figma-dev","server":
        {"transport":"stdio","command":"fixture-mcp","env":{"A":"saved-a"}}}));
    let remote = json!({"transport":"streamable_http","url":"https://mcp.example.test/mcp"});
    save(json!({"name":"figma-dev","server":remote,"keep_headers":[]}));
    let saved = ready(g.services().mcp.own(&SettingOwner::Global)).unwrap();
    assert_eq!(json!(saved["figma-dev"].spec)["url"], remote["url"]);
    save(json!({"name":"figma-dev","server":{"transport":"stdio","command":"fixture-mcp"}}));
    let saved = ready(g.services().mcp.own(&SettingOwner::Global)).unwrap();
    assert_eq!(
        json!(saved["figma-dev"].spec),
        json!({"transport":"stdio","command":"fixture-mcp"})
    );
}
