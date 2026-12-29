use serde_json::{Value, json};
use std::sync::{Arc, atomic::Ordering};
use vis_contract::{
    agents::Agent,
    extensions::{KeybindingResult, KeybindingRun},
    sessions::SlashCommand,
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    extensions::{Host, Reload, ReloadTarget, client},
    ports::Readiness,
    services::{ApiFuture, Services},
    store::{SessionFacts, SessionRecord, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_testkit::{assert_schema, load_fixture};

const SID: &str = "00000000-0000-4000-8000-000000000033";
const CALL: &str = "00000000-0000-4000-8000-000000000034";

struct Sessions;
impl Store for Sessions {
    fn agent_get(&self, _: String) -> StoreFuture<'_, Option<Agent>> {
        Box::pin(async { Ok(None) })
    }

    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: SessionRecord {
                    id,
                    kind: "main".into(),
                    channel: "tui".into(),
                    runtime_id: "future-runtime".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 1,
                    created_at: 0,
                    owner_id: None,
                    project_id: None,
                    project_position: 0,
                    space_ids: Vec::new(),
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

struct Extensions;
impl Host for Extensions {
    fn commands<'a>(
        &'a self,
        facts: &'a SessionFacts,
        _: vis_contract::extensions::SlashChannel,
    ) -> ApiFuture<'a, Vec<SlashCommand>> {
        Box::pin(async move {
            assert_eq!(facts.session.runtime_id, "future-runtime");
            Ok(vec![SlashCommand::new("/echo".into(), "Echo text.".into())])
        })
    }
    fn keybinding<'a>(
        &'a self,
        _: &'a SessionFacts,
        b: &'a KeybindingRun,
    ) -> ApiFuture<'a, Option<KeybindingResult>> {
        Box::pin(async move {
            Ok(
                (b.extension == "fixture" && b.group.is_none() && b.key == "x").then(|| {
                    serde_json::from_value(json!({"status":"ok","title":"Echo"})).unwrap()
                }),
            )
        })
    }
    fn skills<'a>(
        &'a self,
        _: &'a SessionFacts,
    ) -> ApiFuture<'a, Vec<vis_gateway_core::skills::Skill>> {
        Box::pin(async {
            Ok(vec![vis_gateway_core::skills::Skill {
                name: "fixture/browse".into(),
                description: "Use to browse a page.".into(),
                package: Some("fixture".into()),
                source: vis_gateway_core::skills::Source::Package,
                ..Default::default()
            }])
        })
    }
    fn reload(&self, target: ReloadTarget) -> ApiFuture<'_, Reload> {
        Box::pin(async move {
            let mut report = Reload::default();
            match target {
                ReloadTarget::Session(sid) => {
                    assert_eq!(sid, SID);
                    report.loaded = 1;
                }
                ReloadTarget::Catalog(root) => assert!(root.is_none()),
                ReloadTarget::Startup => {}
            }
            Ok(report)
        })
    }
}

fn setup() -> Gateway {
    Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(Sessions),
            extensions: Arc::new(Extensions),
            ..Services::default()
        },
    )
}

fn call(g: &Gateway, method: &str, path: &str, lease: &str, body: Value, status: u16) -> Value {
    let mut r = Request::new(method, path);
    if !body.is_null() {
        r = r.with_body(serde_json::to_vec(&body).unwrap());
    }
    r.headers.insert(Header::Protocol, "26");
    r.headers.insert(Header::Authorization, "Bearer test-token");
    if !lease.is_empty() {
        r.headers.insert(Header::ClientId, lease.to_owned());
    }
    let reply = ready(g.handle(r));
    let Body::Bytes(bytes) = reply.body else {
        panic!("expected a finite body")
    };
    let payload: Value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(reply.status, status, "{payload}");
    if status >= 400 {
        assert_schema("gateway", "error_response", &payload);
    }
    payload
}

#[derive(Default)]
struct AppHost {
    gateway: vis_codec::lock::Lock<std::sync::Weak<Gateway>>,
    title_changed: std::sync::atomic::AtomicBool,
    launches: std::sync::atomic::AtomicUsize,
}

#[derive(Debug)]
struct AppBinding;

impl vis_gateway_core::views::ExtensionViewBinding for AppBinding {
    fn is_active(&self) -> bool {
        true
    }
    fn has_callback(&self, target: &str) -> bool {
        target == "apps/studio"
    }
    fn event(&self, _: &str, _: Value, _: Option<vis_gateway_core::views::Delivery>) {}
}

impl vis_gateway_core::views::ViewHost for AppHost {
    fn launchers<'a>(
        &'a self,
        facts: &'a SessionFacts,
        role: &'a str,
    ) -> ApiFuture<'a, Vec<vis_gateway_core::views::AppLauncher>> {
        assert_eq!(facts.session.id, SID);
        assert_eq!(role, "leader");
        let title = if self.title_changed.load(Ordering::SeqCst) {
            "Updated Studio"
        } else {
            "Studio"
        };
        Box::pin(async move {
            Ok(vec![vis_gateway_core::views::AppLauncher {
                extension: "fixture".into(),
                key: "studio".into(),
                title: title.into(),
                icon: None,
            }])
        })
    }

    fn reconnect(&self, call: vis_gateway_core::views::ViewReload) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            assert_eq!(call.session.as_deref(), Some(SID));
            assert_eq!(call.extension, "fixture");
            assert_eq!(call.hook, "apps/studio");
            assert!(call.view_id.is_empty());
            self.launches.fetch_add(1, Ordering::SeqCst);
            let gateway = self.gateway.lock().upgrade().unwrap();
            gateway
                .views()
                .extension_live(
                    &gateway,
                    Some(SID),
                    &call.extension,
                    Arc::new(AppBinding),
                    json!({"op":"open", "view":{"title":"Studio", "key":call.key,
                    "placement":"attachment", "nodes":load_fixture("view")["live"]["nodes"]}}),
                )
                .await?;
            Ok(true)
        })
    }
}

#[test]
fn a_declared_session_app_lists_before_opening_and_reuses_its_view() {
    let host = Arc::new(AppHost::default());
    let gateway = Arc::new(Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::new(10_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(Sessions),
            views: host.clone(),
            ..Services::default()
        },
    ));
    *host.gateway.lock() = Arc::downgrade(&gateway);
    let route = format!("/v1/sessions/{SID}/app-launchers");
    let list = || call(&gateway, "GET", &route, "", Value::Null, 200);
    let first = list();
    assert_schema("gateway", "session_app_launchers", &first);
    assert_eq!(first["apps"][0]["title"], "Studio");
    assert!(first["apps"][0]["view_id"].is_null());
    assert_eq!(host.launches.load(Ordering::SeqCst), 0);
    call(
        &gateway,
        "POST",
        &route,
        "",
        json!({"extension":"other", "key":"studio"}),
        404,
    );
    let open = || {
        call(
            &gateway,
            "POST",
            &route,
            "",
            json!({"extension":"fixture", "key":"studio"}),
            200,
        )
    };
    let opened = open();
    assert_schema("gateway", "session_app_launched", &opened);
    assert_eq!(open(), opened);
    assert_eq!(host.launches.load(Ordering::SeqCst), 1);
    host.title_changed.store(true, Ordering::SeqCst);
    let refreshed = list();
    assert_eq!(refreshed["apps"][0]["title"], "Updated Studio");
    assert_eq!(refreshed["apps"][0]["view_id"], opened["view_id"]);
}

#[test]
fn session_open_combines_queue_and_extension_catalogs() {
    let gateway = setup();
    let session = call(
        &gateway,
        "GET",
        &format!("/v1/sessions/{SID}?include=queued,slashes,keybindings,input_views&channel=tui"),
        "",
        Value::Null,
        200,
    );
    assert_eq!(session["queued_turns"], json!([]));
    assert_eq!(session["input_views"], json!({"requests":[]}));
    assert_eq!(session["attach"]["cursor"], 0);
    assert!(session["attach"]["epoch"].is_string());
    let commands = session["slashes"]["commands"].as_array().unwrap();
    for name in ["/echo", "/skill:fixture/browse"] {
        assert!(commands.iter().any(|command| command["name"] == name));
    }
    assert_eq!(session["keybindings"], json!({"keybindings": []}));
}

fn lease(g: &Gateway, name: &str) -> String {
    call(
        g,
        "POST",
        "/v1/clients",
        "",
        json!({"kind":"python-sdk","name":name}),
        200,
    )["client_id"]
        .as_str()
        .unwrap()
        .into()
}

fn declaration() -> Value {
    json!({"extensions":[{"name":"fixture","description":"Fixture extension.","alias":"fixture","symbols":[{"name":"fixture.echo","tag":"observation","hidden":false,"doc":"Echo text.","params":["text"],"contract":{"version":1,"name":"fixture.echo","tag":"observation","description":"Echo text.","signature":"(text)","parameters":[],"returns":{"kind":"any","name":"Any"}},"varargs":false}]}]})
}

#[test]
fn session_runtime_cannot_change_with_a_title_update() {
    let g = setup();
    let payload = call(
        &g,
        "PATCH",
        &format!("/v1/sessions/{SID}"),
        "",
        json!({"title":"Changed","runtime_id":"other"}),
        400,
    );
    assert_eq!(
        payload,
        json!({"error":{"message":"runtime_id is not a known field.","is_public":true,"type":"invalid-request"}})
    );
}

#[test]
fn lease_owns_manifest_and_result_and_disconnect_wakes_pending_call() {
    let g = setup();
    let (a, b) = (lease(&g, "a"), lease(&g, "b"));
    let register = format!("/v1/sessions/{SID}/client-extensions");
    let calls = format!("/v1/sessions/{SID}/client-calls");
    let mut d = declaration();
    assert_schema("gateway", "client_extensions", &d);
    assert_schema(
        "symbol",
        "callable",
        &d["extensions"][0]["symbols"][0]["contract"],
    );
    assert_eq!(
        call(&g, "GET", &calls, "", Value::Null, 403)["error"]["message"],
        "A live client lease is required"
    );
    call(&g, "PUT", &register, &a, d.clone(), 200);
    d["extensions"][0]["prompt"] = json!("Echo.");
    call(&g, "PUT", &register, &a, d.clone(), 200);
    d["extensions"][0]["alias"] = json!("renamed");
    call(&g, "PUT", &register, &a, d, 409);
    call(&g, "DELETE", &register, &b, Value::Null, 403);
    let registry = &g.services().client_extensions;
    let binding = registry.binding(SID).unwrap();
    let pending = registry
        .invoke(
            &binding,
            CALL.into(),
            "fixture.echo",
            vec![json!("hello")].into(),
            client::Expected::Value,
        )
        .unwrap();
    let listing = call(&g, "GET", &calls, &a, Value::Null, 200);
    assert_schema("gateway", "client_calls", &listing);
    assert_eq!(listing["calls"][0]["args"], json!(["hello"]));
    let activity =
        json!({"headline":"Echo","summary":"","content":[{"type":"text","text":"Hello"}]});
    assert_schema("activity", "presentation", &activity);
    call(
        &g,
        "POST",
        &format!("{calls}/{CALL}/activity"),
        &a,
        activity.clone(),
        200,
    );
    assert_eq!(json!(pending.take_activity()), activity);
    let result = format!("{calls}/{CALL}/result");
    let ok = json!({"status":"success","result":"hello"});
    assert_schema("gateway", "client_call_result", &ok);
    call(&g, "POST", &result, &b, ok.clone(), 403);
    let mut with_file = ok.clone();
    with_file["attachments"] = json!(["upload"]);
    assert_schema("gateway", "client_call_result", &with_file);
    call(&g, "POST", &result, &a, with_file, 400);
    call(&g, "POST", &result, &a, ok.clone(), 200);
    call(&g, "POST", &result, &a, ok.clone(), 200);
    assert_eq!(json!(ready(pending).unwrap()), ok);
    call(
        &g,
        "POST",
        &result,
        &a,
        json!({"status":"success","result":"other"}),
        409,
    );
    let lost = registry
        .invoke(
            &binding,
            "new-call".into(),
            "fixture.echo",
            vis_contract::services::Arguments::default(),
            client::Expected::Value,
        )
        .unwrap();
    ready(g.release_lease_resources(vec![a]));
    assert_eq!(ready(lost).unwrap_err().status, 410);
    assert!(registry.declarations(SID).is_empty());
}

#[test]
fn a_time_unit_in_a_parameter_name_loads_with_a_warning() {
    let g = setup();
    let a = lease(&g, "a");
    let mut d = declaration();
    d["extensions"][0]["symbols"][0]["params"] = json!(["text", "timeout_ms", "wait_secs"]);
    let manifest = client::Manifest::check(d.clone()).unwrap();
    let warnings = manifest.warnings();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    let (extension, text) = &warnings[0];
    assert_eq!(extension, "fixture");
    assert!(
        text.contains("fixture.echo") && text.contains("timeout_ms") && text.contains("seconds"),
        "{text}"
    );
    assert!(
        client::Manifest::check(declaration())
            .unwrap()
            .warnings()
            .is_empty()
    );
    call(
        &g,
        "PUT",
        &format!("/v1/sessions/{SID}/client-extensions"),
        &a,
        d,
        200,
    );
    assert_eq!(g.services().client_extensions.declarations(SID).len(), 1);
}

#[test]
fn manifest_refusals_do_not_echo_input() {
    let g = setup();
    let a = lease(&g, "owner");
    let path = format!("/v1/sessions/{SID}/client-extensions");
    let mut manifest = declaration();
    manifest["extensions"][0]["symbols"][0]["contract"]["name"] = json!("private-value");
    let bad = call(&g, "PUT", &path, &a, manifest, 400);
    assert_eq!(bad["error"]["manifest_field"], "contract");
    assert!(!bad.to_string().contains("private-value"));
    let mut manifest = declaration();
    manifest["extensions"][0]["private-value"] = json!(1);
    let bad = call(&g, "PUT", &path, &a, manifest, 400);
    assert_eq!(
        bad["error"]["message"],
        "Check the client extension declaration."
    );
    assert!(!bad.to_string().contains("private-value"));
    let mut manifest = declaration();
    manifest["extensions"][0]["grants"] = json!(["private-value"]);
    let bad = call(&g, "PUT", &path, &a, manifest, 400);
    assert_eq!(bad["error"]["manifest_field"], "grants");
    assert!(!bad.to_string().contains("private-value"));
    let mut manifest = declaration();
    manifest["extensions"][0]["gates"] = json!([{"op":"*","symbol":"gate"}]);
    let bad = call(&g, "PUT", &path, &a, manifest, 400);
    assert_eq!(bad["error"]["type"], "client_gate_too_broad");
}

#[test]
fn catalogs_use_open_runtime_id_and_reload_returns_event_id() {
    let g = setup();
    let commands = call(
        &g,
        "GET",
        &format!("/v1/sessions/{SID}?include=slashes&channel=tui"),
        "",
        Value::Null,
        200,
    );
    let commands = &commands["slashes"];
    assert_schema("gateway", "session_slashes", commands);
    assert_eq!(
        commands["commands"],
        json!([{"name":"/skill:fixture/browse","doc":"Use to browse a page."},
               {"name":"/echo","doc":"Echo text."}])
    );
    let unknown = call(
        &g,
        "POST",
        &format!("/v1/sessions/{SID}/turns"),
        "",
        json!({"request":"/skill:missing now"}),
        400,
    );
    assert_eq!(unknown["error"]["type"], "skill-unavailable");
    let keys = call(
        &g,
        "GET",
        &format!("/v1/sessions/{SID}?include=keybindings"),
        "",
        Value::Null,
        200,
    );
    assert_eq!(keys["keybindings"], json!({"keybindings": []}));
    let route = format!("/v1/sessions/{SID}/keybindings");
    let key = call(
        &g,
        "POST",
        &format!("{route}/run"),
        "",
        json!({"extension":"fixture","key":"x"}),
        200,
    );
    assert_schema("gateway", "keybinding_run_result", &key);
    let reply = call(
        &g,
        "POST",
        "/v1/extensions/reload",
        "",
        json!({"scope":"global"}),
        200,
    );
    assert_schema("gateway", "extension_reload", &reply);
}

#[test]
fn session_reload_keeps_its_target_even_without_a_project_root() {
    let g = setup();
    let reply = call(
        &g,
        "POST",
        "/v1/extensions/reload",
        "",
        json!({"scope":"session","target_id":SID}),
        200,
    );
    assert_eq!(reply["loaded"], 1);
    for args in ["", "--all"] {
        let report = ready(vis_gateway_core::turns::slashes::reload(&g, SID, args)).unwrap();
        assert!(report.contains("Reloaded 1 extension"), "{report}");
    }
}

/// Callback requests in order: method, path, client lease, body, status, reply.
const CALLBACK_CASES: &str = r#"[
    ["GET", "/v1/sessions/${session}/client-calls", "", null, 403, {"error": {"is_public": true, "message": "A live client lease is required", "type": "client_extension_owner"}}],
    ["PUT", "/v1/sessions/${session}/client-extensions", "a", {"extensions": [{"alias": "fixture", "description": "A fixture.", "name": "fixture-client", "symbols": [{"activity": {"label": "Echo", "presenter": "observation", "show_start": false}, "contract": {}, "doc": "Return text.", "hidden": false, "name": "fixture.echo", "params": [], "tag": "observation", "varargs": true}]}]}, 400, {"error": {"is_public": true, "manifest_field": "contract", "message": "Invalid client extension field: contract.", "type": "invalid_client_extension"}}],
    ["PUT", "/v1/sessions/${session}/client-extensions", "a", {"extensions": [{"alias": "fixture", "description": "A fixture.", "name": "fixture-client", "symbols": [{"activity": {"label": "Echo", "presenter": "observation", "show_start": false}, "contract": {"description": "Return text.", "name": "fixture.echo", "parameters": [], "returns": {"kind": "any", "name": "Any"}, "signature": "(*args, **kwargs)", "tag": "observation", "version": 1}, "doc": "Return text.", "hidden": false, "name": "fixture.echo", "params": [], "tag": "observation", "varargs": true}]}]}, 200, {}],
    ["GET", "/v1/sessions/${session}/client-calls", "a", null, 200, {"calls": []}],
    ["GET", "/v1/sessions/${session}/client-calls", "b", null, 403, {"error": {"is_public": true, "message": "The client does not own these session extensions", "type": "client_extension_owner"}}],
    ["POST", "/v1/sessions/${session}/client-calls/00000000-0000-4000-8000-000000000033/activity", "a", {"content": [{"text": "Echo", "type": "text"}], "headline": "Echo", "summary": ""}, 410, {"error": {"message": "Application call is no longer pending", "type": "client_call_gone"}}],
    ["POST", "/v1/sessions/${session}/client-calls/00000000-0000-4000-8000-000000000033/result", "a", {"result": "fixture", "status": "success"}, 410, {"error": {"message": "Application call is no longer pending", "type": "client_call_gone"}}],
    ["PUT", "/v1/sessions/${session}/client-extensions", "a", {"extensions": [{"alias": "fixture", "description": "A fixture.", "grants": [], "name": "fixture-client", "symbols": [{"activity": {"label": "Echo", "presenter": "observation", "show_start": false}, "contract": {"description": "Return text.", "name": "fixture.echo", "parameters": [], "returns": {"kind": "any", "name": "Any"}, "signature": "(*args, **kwargs)", "tag": "observation", "version": 1}, "doc": "Return text.", "hidden": false, "name": "fixture.echo", "params": [], "tag": "observation", "varargs": true}]}]}, 400, {"error": {"is_public": true, "manifest_field": "grants", "message": "A client extension cannot declare grants.", "type": "invalid_client_extension"}}],
    ["DELETE", "/v1/sessions/${session}/client-extensions", "b", null, 403, {"error": {"is_public": true, "message": "The client does not own these session extensions", "type": "client_extension_owner"}}],
    ["DELETE", "/v1/sessions/${session}/client-extensions", "a", null, 200, {}],
    ["GET", "/v1/sessions/${session}?include=slashes&channel=invalid", "", null, 400, {"error": {"is_public": true, "message": "channel must be one of `web`, `tui`.", "type": "invalid-query"}}],
    ["POST", "/v1/sessions/${session}/keybindings/run", "", {"extension": "fixture-client", "key": "x"}, 404, {"error": {"extension": "fixture-client", "key": "x", "message": "no such run key binding", "type": "keybinding-not-found"}}],
    ["POST", "/v1/extensions/reload", "", {"scope": "unknown"}, 400, {"error": {"is_public": true, "message": "scope must be one of `global`, `project`, `group`, `session`.", "type": "invalid-request"}}]
]"#;

#[test]
fn extension_callbacks_answer_in_order_after_session_admission() {
    let g = setup();
    let (a, b) = (lease(&g, "a"), lease(&g, "b"));
    let cases: Value = serde_json::from_str(CALLBACK_CASES).unwrap();
    for case in cases.as_array().unwrap() {
        let method = case[0].as_str().unwrap();
        let path = case[1].as_str().unwrap().replace("${session}", SID);
        let owner = match case[2].as_str().unwrap() {
            "a" => &a,
            "b" => &b,
            _ => "",
        };
        let status = case[4].as_u64().unwrap().try_into().unwrap();
        let payload = call(&g, method, &path, owner, case[3].clone(), status);
        assert_eq!(payload, case[5], "{method} {path}");
    }
}
