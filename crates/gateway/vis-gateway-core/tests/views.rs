#[test]
fn app_settings_decide_the_surfaces_that_a_reader_gets() {
    let gw = setup_store(Arc::new(ManualClock::new(10_000)), Arc::new(ViewSession));
    let sid = "00000000-0000-4000-8000-000000000001";
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let nodes = load_fixture("view")["live"]["nodes"].clone();
    let view = json!({"title":"Board","key":"board","placement":"attachment","nodes":nodes,
                      "surfaces":{"inline":true,"session":"chat"}});
    let opened = ready(gw.views().extension_live(
        &gw,
        Some(sid),
        "sample",
        binding,
        json!({"op":"open","view":view}),
    ))
    .unwrap();
    let id = opened["view_id"].as_str().unwrap();
    let list = format!("/v1/sessions/{sid}?include=live_views");
    let read = format!("/v1/sessions/{sid}/views/live/{id}");
    let shown = |path: &str| {
        let answer = call(&gw, "GET", path, "", Value::Null, 200);
        let view = answer["live_views"]["views"]
            .get(0)
            .unwrap_or(&answer["view"])
            .clone();
        assert_schema("view", "live_view", &view);
        view
    };
    let listed = shown(&list);
    assert_eq!(listed["settings_key"], "app_sample_board");
    assert_eq!(listed["surfaces"], json!({"inline":true,"session":"chat"}));
    // The first reader registers the two settings of the app.
    let settings = call(&gw, "GET", "/v1/settings", "", Value::Null, 200);
    assert_schema("gateway", "settings", &settings);
    let general = settings["groups"]
        .as_array()
        .unwrap()
        .iter()
        .find(|g| g["id"] == "general")
        .unwrap();
    let row = |id: &str| {
        general["toggles"]
            .as_array()
            .unwrap()
            .iter()
            .find(|t| t["id"] == id)
            .cloned()
            .unwrap_or_else(|| panic!("no {id} in {general}"))
    };
    let inline = row("app_sample_board_inline");
    assert_eq!(inline["label"], "Board: in the chat");
    assert_eq!(inline["enabled"], true);
    assert_eq!(inline["scopes"], json!(["global"]));
    let session = row("app_sample_board_session");
    assert_eq!(session["value"], "chat");
    assert_eq!(session["choices"], json!(["sidebar", "chat", "off"]));
    // A stored choice of the person wins over the declaration.
    for (id, value) in [
        ("app_sample_board_inline", json!(false)),
        ("app_sample_board_session", json!("off")),
    ] {
        call(
            &gw,
            "POST",
            "/v1/settings",
            "",
            json!({"id":id,"action":"value","value":value}),
            200,
        );
    }
    for path in [&list, &read] {
        assert_eq!(
            shown(path)["surfaces"],
            json!({"inline":false,"session":"off"}),
            "{path}"
        );
    }
}
use serde_json::{Value, json};
use std::{
    future::Future,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
    task::{Context, Waker},
};
use vis_contract::agents::Agent;
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    services::Services,
    store::{SessionFacts, SessionRecord, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
    views::{Owner, WorkerViews},
};
use vis_testkit::{assert_schema, load_fixture};

fn setup() -> Gateway {
    setup_clock(Arc::new(ManualClock::new(10_000)))
}

struct ViewSession;
impl Store for ViewSession {
    fn agent_get(&self, _: String) -> StoreFuture<'_, Option<Agent>> {
        Box::pin(async { Ok(None) })
    }

    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok(
                (id == "00000000-0000-4000-8000-000000000001").then(|| SessionFacts {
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
                }),
            )
        })
    }
}

struct EmptyStore;
impl Store for EmptyStore {
    fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async { Ok(None) })
    }
}

fn setup_clock(clock: Arc<ManualClock>) -> Gateway {
    setup_store(clock, Arc::new(EmptyStore))
}

fn setup_store(clock: Arc<ManualClock>, store: Arc<dyn Store>) -> Gateway {
    Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock,
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store,
            ..Services::default()
        },
    )
}

fn request(method: &str, path: &str, lease: &str, body: Value) -> Request {
    let mut req = Request::new(method, path).with_body(serde_json::to_vec(&body).unwrap());
    req.headers.insert("x-vis-protocol", "26");
    req.headers.insert("authorization", "Bearer test-token");
    if !lease.is_empty() {
        req.headers.insert("x-vis-client-id", lease);
    }
    req
}

fn body(response: Response, status: u16) -> Value {
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite reply")
    };
    let value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(response.status, status, "{value}");
    if status >= 400 {
        assert_schema("gateway", "error_response", &value);
    }
    value
}

fn call(gw: &Gateway, method: &str, path: &str, lease: &str, value: Value, status: u16) -> Value {
    body(
        ready(gw.handle(request(method, path, lease, value))),
        status,
    )
}

fn lease(g: &Gateway) -> String {
    call(
        g,
        "POST",
        "/v1/clients",
        "",
        json!({"name":"views-test"}),
        200,
    )["client_id"]
        .as_str()
        .unwrap()
        .into()
}

fn open(g: &Gateway, lease: &str, nodes: &Value, validators: &[&str]) -> (Value, String) {
    let opened = call(
        g,
        "POST",
        "/v1/apps",
        lease,
        json!({"title":"App", "nodes":nodes, "validators":validators}),
        201,
    );
    assert_schema("gateway", "sdk_view_result", &opened);
    assert_schema("view", "live_view", &opened["view"]);
    let path = format!("/v1/apps/{}", opened["view_id"].as_str().unwrap());
    (opened, path)
}

#[test]
fn shortcut_patch_checks_the_label_and_keeps_the_last_valid_picture() {
    let g = setup();
    let a = lease(&g);
    let fixture = load_fixture("view");
    let (opened, route) = open(&g, &a, &fixture["live"]["nodes"], &[]);
    let shortcuts = json!([{"key":"r","action":"refresh"}]);
    let valid = json!({"ops":[{"op":"shortcuts","shortcuts":shortcuts}]});
    assert_schema("view", "live_op", &valid["ops"][0]);
    let patched = call(&g, "PATCH", &route, &a, valid, 200);
    assert_eq!(patched["seq"], opened["view"]["seq"].as_u64().unwrap() + 1);
    let error = call(
        &g,
        "PATCH",
        &route,
        &a,
        json!({"ops":[{"op":"shortcuts","shortcuts":[{"key":"r","action":"refresh","label":3}]}]}),
        400,
    );
    assert_eq!(error["error"]["type"], "invalid-request");
    let state = call(&g, "GET", &format!("{route}/state"), &a, Value::Null, 200);
    assert_eq!(state["view"]["shortcuts"], shortcuts);
    assert_eq!(state["view"]["seq"], patched["seq"]);
}

// SDK producer routes and the producer watch.
#[test]
fn producer_can_patch_while_operator_listens_and_watch_keeps_the_first_transition() {
    let g = setup();
    let (a, b) = (lease(&g), lease(&g));
    let fixture = load_fixture("view");
    let mut nodes = fixture["live"]["nodes"].clone();
    nodes.as_array_mut().unwrap().push(
        json!({"id":"go", "type":"button", "label":"Go", "action":"activate", "is_disabled":false}),
    );
    let (opened, route) = open(&g, &a, &nodes, &[]);
    let watch = |seq| {
        let answer = call(
            &g,
            "POST",
            &format!("{route}/watch"),
            &a,
            json!({"after":0,"after_seq":seq}),
            200,
        );
        assert_schema("gateway", "sdk_view_watch_reply", &answer);
        format!("{route}/watch/{}", answer["watch_id"].as_str().unwrap())
    };
    let changed = watch(opened["view"]["seq"].clone());
    let cancelled = watch(opened["view"]["seq"].clone());
    assert_eq!(call(&g, "GET", &cancelled, &a, Value::Null, 200), json!({}));
    call(&g, "DELETE", &cancelled, &b, Value::Null, 404);
    assert_eq!(
        call(&g, "DELETE", &cancelled, &a, Value::Null, 200),
        json!({"readiness":"cancelled"})
    );
    let ops = &fixture["patch"]["ops"];
    let refused = call(&g, "PATCH", &route, &b, json!({"ops":ops}), 404);
    assert_eq!(
        refused["error"],
        json!({"type":"view-not-found","message":"No such view for this caller.","is_public":true})
    );
    call(
        &g,
        "PATCH",
        &route,
        &a,
        json!({"ops":ops,"nodes":nodes}),
        400,
    );
    let patched = call(&g, "PATCH", &route, &a, json!({"ops":ops}), 200);
    assert_schema("gateway", "sdk_view_status", &patched);
    let state = call(&g, "GET", &format!("{route}/state"), &a, Value::Null, 200);
    assert_schema("gateway", "sdk_view_state", &state);
    assert_eq!(state["view"]["nodes"][0]["text"], "Done");
    let answer = call(
        &g,
        "POST",
        &format!("{route}/actions"),
        "",
        json!({"action":"activate","node_id":"go"}),
        200,
    );
    assert_schema("gateway", "view_outcome", &answer);
    assert_eq!(answer["is_accepted"], true);
    let page = call(
        &g,
        "GET",
        &format!("{route}/events?after=0"),
        &a,
        Value::Null,
        200,
    );
    assert_schema("gateway", "sdk_view_events", &page);
    assert_eq!(page["events"][0]["type"], "activate");
    call(
        &g,
        "GET",
        &format!("{route}/events?after=bad"),
        &a,
        Value::Null,
        400,
    );
    call(
        &g,
        "GET",
        &format!("{route}/events?after=bad"),
        &b,
        Value::Null,
        404,
    );
    let closed = call(
        &g,
        "POST",
        &format!("{route}/close"),
        &a,
        json!({"summary":"Finished"}),
        200,
    );
    assert_schema("gateway", "sdk_view_status", &closed);
    assert_schema("view", "live_result", &closed["result"]);
    assert_eq!(
        closed,
        call(
            &g,
            "POST",
            &format!("{route}/close"),
            &a,
            json!({"summary":"Different"}),
            200
        )
    );
    assert_eq!(
        call(&g, "GET", &changed, &a, Value::Null, 200),
        json!({"readiness":"changed"})
    );
    let listed = call(&g, "GET", "/v1/apps?summary=true", "", Value::Null, 200);
    assert_schema("gateway", "app_list", &listed);
    assert_schema("view", "live_view_summary", &listed["views"][0]);
    assert_eq!(listed["views"][0]["is_closed"], true);
}

#[test]
fn a_validation_cannot_cross_a_form_change_close_or_adoption() {
    for (change, reason) in [("patch", "stale"), ("close", "closed"), ("adopt", "stale")] {
        let g = setup();
        let owner = lease(&g);
        let form = json!({"title":"App","key":"stable-app","validators":["port"],"nodes":[
            {"id":"port","type":"plaintext","label":"Port"},
            {"id":"send","type":"button","label":"Send","action":"submit"}
        ]});
        let open = || call(&g, "POST", "/v1/apps", &owner, form.clone(), 201);
        let first = open();
        let route = format!("/v1/apps/{}", first["view_id"].as_str().unwrap());
        let mut submit = Box::pin(g.handle(request("POST", &format!("{route}/actions"), "", json!({
            "action":"submit","node_id":"send","values":{"port":"80"},"idempotency_key":"validation-one"
        }))));
        assert!(
            submit
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending()
        );
        let events = format!("{route}/events?include_validations=true");
        let page = call(&g, "GET", &events, &owner, Value::Null, 200);
        let request_id = page["events"][0]["request_id"].as_str().unwrap();
        match change {
            "patch" => {
                call(
                    &g,
                    "PATCH",
                    &route,
                    &owner,
                    json!({"ops":[{"op":"set-value","node_id":"port","value":"81"}]}),
                    200,
                );
            }
            "close" => {
                call(
                    &g,
                    "POST",
                    &format!("{route}/close"),
                    &owner,
                    json!({"reason":"completed"}),
                    200,
                );
            }
            "adopt" => assert_eq!(open()["view_id"], first["view_id"]),
            _ => unreachable!(),
        }
        let reply = call(
            &g,
            "POST",
            &format!("{route}/validated"),
            &owner,
            json!({"request_id":request_id,"errors":{}}),
            200,
        );
        assert_eq!(reply["is_accepted"], false, "{change}");
        let result = body(ready(submit), 200);
        assert_eq!(result["reason"], reason, "{change}");
        assert_eq!(result["is_accepted"], false);
        let page = call(&g, "GET", &events, &owner, Value::Null, 200);
        assert!(
            page["events"]
                .as_array()
                .unwrap()
                .iter()
                .all(|e| e["type"] != "validate")
        );
    }
}

// Port sdk-producer-validation, including private queue filtering and late answers.
#[test]
fn validation_delivers_one_private_answer_to_the_waiting_submit() {
    let g = setup();
    let (a, b) = (lease(&g), lease(&g));
    let (opened, route) = open(
        &g,
        &a,
        &json!([
            {"id":"port","type":"plaintext","label":"Port"},
            {"id":"send","type":"button","label":"Send","action":"submit"},
            {"id":"general","type":"thread","messages":[]}
        ]),
        &["port"],
    );
    assert_eq!(opened["view"]["nodes"][0]["is_secret"], false);
    assert!(opened["view"]["nodes"][1].get("variant").is_none());
    let action_path = format!("{route}/actions");
    let events_path = format!("{route}/events");
    let verdict_path = format!("{route}/validated");
    let submit = |value, key| {
        request(
            "POST",
            &action_path,
            "",
            json!({"action":"submit","node_id":"send","values":{"port":value},"idempotency_key":key}),
        )
    };
    let validation = |value, key, errors| {
        let mut submit = Box::pin(g.handle(submit(value, key)));
        assert!(
            submit
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending()
        );
        let hidden = call(&g, "GET", &events_path, &a, Value::Null, 200);
        assert!(hidden["events"].as_array().unwrap().is_empty());
        let page = call(
            &g,
            "GET",
            &format!("{events_path}?include_validations=true"),
            &a,
            Value::Null,
            200,
        );
        assert_schema("gateway", "sdk_view_events", &page);
        let event = &page["events"][0];
        assert_eq!(event["type"], "validate");
        assert_eq!(event["values"]["port"], value);
        let verdict = json!({"request_id":event["request_id"],"errors":errors});
        call(&g, "POST", &verdict_path, &b, verdict.clone(), 404);
        assert_eq!(
            call(&g, "POST", &verdict_path, &a, verdict.clone(), 200)["is_accepted"],
            true
        );
        assert_eq!(
            call(&g, "POST", &verdict_path, &a, verdict, 200)["is_accepted"],
            false
        );
        body(ready(submit), 200)
    };
    let refused = validation(
        "abc",
        "invalid-port",
        json!({"port":"Use digits","other":"Not asked"}),
    );
    assert_eq!(refused["errors"], json!({"port":"Use digits"}));
    let accepted = validation("80", "valid-port", json!({}));
    assert_eq!(accepted["is_accepted"], true);
    let receipt = &accepted["submission"];
    assert_schema("view", "submission", receipt);
    let retry = body(ready(g.handle(submit("80", "valid-port"))), 200);
    assert_eq!(&retry["submission"], receipt);
    let delivered = call(
        &g,
        "POST",
        &format!("{route}/submission"),
        &a,
        json!({"submission_id":receipt["id"],"status":"delivered"}),
        200,
    );
    assert_eq!(delivered["submission"]["status"], "delivered");
    let replied = call(
        &g,
        "POST",
        &format!("{route}/reply"),
        &a,
        json!({"node_id":"general","body":"Accepted.","submission_id":receipt["id"]}),
        200,
    );
    assert!(replied["message_id"].is_string());
    let archived = call(
        &g,
        "POST",
        &format!("{route}/archive"),
        &a,
        Value::Null,
        200,
    );
    assert_eq!(archived["is_archived"], true);
    assert_eq!(
        archived,
        call(
            &g,
            "POST",
            &format!("{route}/archive"),
            &a,
            Value::Null,
            200
        )
    );
}

// Canvas operations on a live view.
#[test]
fn canvas_patches_apply_in_order_and_refuse_invalid_references() {
    let g = setup();
    let lease = lease(&g);
    let fixture = load_fixture("live-view-checks");
    let cases = fixture["applies"].as_array().unwrap();
    for (name, accepted) in [
        ("an append replaces a whole canvas card", true),
        (
            "a remove of a canvas card drops it from the selection",
            true,
        ),
        ("a set moves the camera of a canvas", true),
        ("a selection of a card that the canvas does not hold", false),
        (
            "a canvas remove drops the threads of the removed item",
            true,
        ),
        (
            "a canvas cannot append a card with an existing thread id",
            false,
        ),
        (
            "a canvas cannot append two arrows from the same source",
            false,
        ),
        ("a patch selects cards after adding their canvas", true),
        ("a patch removes a card after adding its canvas", true),
        ("canvas references use the same ids as their targets", true),
    ] {
        let case = cases
            .iter()
            .find(|row| row["name"].as_str().unwrap().starts_with(name))
            .unwrap();
        let (opened, route) = open(&g, &lease, &case["view"]["nodes"], &[]);
        let patched = call(
            &g,
            "PATCH",
            &route,
            &lease,
            json!({"ops":case["ops"]}),
            if accepted { 200 } else { 400 },
        );
        let state = call(
            &g,
            "GET",
            &format!("{route}/state"),
            &lease,
            Value::Null,
            200,
        );
        assert_schema("view", "live_view", &state["view"]);
        if accepted {
            assert_eq!(patched["seq"], 1, "{name}");
            let path = case["expect"]["at"]
                .as_array()
                .unwrap()
                .iter()
                .map(|part| {
                    part.as_str()
                        .map_or_else(|| part.to_string(), str::to_owned)
                })
                .collect::<Vec<_>>()
                .join("/");
            assert_eq!(
                state["view"].pointer(&format!("/{path}")).unwrap(),
                &case["expect"]["value"],
                "{name}"
            );
        } else {
            assert_eq!(state["view"], opened["view"], "{name}");
        }
    }
}

#[test]
fn extension_producer_checks_both_session_and_package_owner() {
    let gw = setup();
    let sid = "00000000-0000-4000-8000-000000000001";
    let nodes = load_fixture("view")["live"]["nodes"].clone();
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let open = |body: Value| {
        ready(
            gw.views()
                .extension_live(&gw, Some(sid), "sample", binding.clone(), body),
        )
    };
    assert!(
        open(json!({"op":"open","view":{"session_id":"other","title":"Denied","nodes":nodes}}))
            .is_err()
    );
    assert!(
        open(json!({"op":"open","view":{"title":"Denied","nodes":nodes},"validators":["test"]}))
            .is_err()
    );
    let opened =
        open(json!({"op":"open","view":{"session_id":sid,"title":"Note","nodes":nodes}})).unwrap();
    assert_schema("gateway", "sdk_view_result", &opened);
    let request = json!({"op":"patch","view_id":opened["view_id"],"nodes":nodes});
    assert_eq!(
        ready(
            gw.views()
                .extension_live(&gw, Some(sid), "other", binding.clone(), request.clone())
        )
        .unwrap_err()
        .status,
        404
    );
    assert!(
        ready(gw.views().extension_live(
            &gw,
            Some("other"),
            "sample",
            binding.clone(),
            request.clone()
        ))
        .is_err()
    );
    assert_schema("gateway", "sdk_view_status", &open(request).unwrap());
    let status = open(json!({"op":"state","view_id":opened["view_id"]})).unwrap();
    assert_schema("gateway", "sdk_view_state", &status);
    assert_eq!(status["view"]["session_id"], sid);
}

#[test]
fn a_worker_owns_its_inline_handle_and_events_stay_in_order_until_replaced() {
    let g = setup();
    let sid = "00000000-0000-4000-8000-000000000001";
    let first = Arc::new(());
    let second = Arc::new(());
    let worker = WorkerViews::new(&first, true);
    let other = WorkerViews::new(&second, true);
    let legacy = WorkerViews::new(&first, false);
    let nodes = json!([
        {"id":"first","type":"button","label":"First","action":"activate"},
        {"id":"second","type":"button","label":"Second","action":"activate"}
    ]);
    let inline = json!({"op":"open","view":{"title":"Inline","placement":"inline","nodes":nodes}});
    let mut invalid = inline.clone();
    invalid["is_worker_listener"] = true.into();
    assert!(ready(worker.live(&g, sid, "sample", invalid)).is_err());
    let (opened, listener) = ready(worker.live(&g, sid, "sample", inline)).unwrap();
    assert!(listener.is_none());
    let state = json!({"op":"state","view_id":opened["view_id"]});
    assert_eq!(
        ready(other.live(&g, sid, "sample", state.clone()))
            .unwrap_err()
            .status,
        404
    );
    assert_eq!(
        ready(worker.live(&g, "wrong-session", "sample", state.clone()))
            .unwrap_err()
            .status,
        404
    );
    ready(worker.live(
        &g,
        sid,
        "sample",
        json!({"op":"close","view_id":opened["view_id"]}),
    ))
    .unwrap();
    assert!(ready(worker.live(&g, sid, "sample", state.clone())).is_ok());
    assert_eq!(
        ready(other.live(&g, sid, "sample", state))
            .unwrap_err()
            .status,
        404
    );

    let panel = json!({"op":"open","is_worker_listener":true,
        "view":{"title":"Panel","key":"tools","placement":"attachment","nodes":nodes}});
    assert!(ready(legacy.live(&g, sid, "sample", panel.clone())).is_err());
    let mut mixed = panel.clone();
    mixed["on_event"] = "local-callback".into();
    assert!(ready(worker.live(&g, sid, "sample", mixed)).is_err());
    let (opened, listener) = ready(worker.live(&g, sid, "sample", panel.clone())).unwrap();
    let listener = listener.unwrap();
    let id = opened["view_id"].as_str().unwrap();
    for node in ["second", "first"] {
        let answer = call(
            &g,
            "POST",
            &format!("/v1/sessions/{sid}/views/{id}/actions"),
            "",
            json!({"action":"activate","node_id":node}),
            200,
        );
        assert_eq!(answer["is_accepted"], true);
    }
    let (_, events) = ready(listener.next(0, &*g.ports().clock)).unwrap();
    assert_eq!(
        events
            .iter()
            .map(|event| event["node_id"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["second", "first"]
    );
    assert!(events.iter().all(|event| event["view_id"] == id));
    assert!(listener.is_current(g.views()));
    let (_, replacement) = ready(other.live(&g, sid, "sample", panel)).unwrap();
    assert!(!listener.is_current(g.views()));
    assert!(replacement.unwrap().is_current(g.views()));
}

#[test]
fn a_retired_worker_closes_only_its_inline_views() {
    let g = setup();
    let sid = "00000000-0000-4000-8000-000000000001";
    let first = Arc::new(());
    let second = Arc::new(());
    let worker = WorkerViews::new(&first, true);
    let other = WorkerViews::new(&second, true);
    let view = |placement: &str| {
        let mut open = json!({"op":"open","view":{"title":"View", "placement":placement,
            "nodes":[{"id":"title","type":"heading","text":"Test"}]}});
        if placement == "panel" {
            open["view"]["key"] = json!("test-panel");
        }
        open
    };
    let (owned, _) = ready(worker.live(&g, sid, "sample", view("inline"))).unwrap();
    let (different, _) = ready(other.live(&g, sid, "sample", view("inline"))).unwrap();
    let (panel, _) = ready(worker.live(&g, sid, "sample", view("panel"))).unwrap();
    let cursor = g.services().events.cursor(sid);
    drop(first);
    ready(worker.close_inline(&g, sid)).unwrap();
    ready(worker.close_inline(&g, sid)).unwrap();
    let page = json!(g.services().events.hub().raw_since(sid, cursor, 1));
    let events = page["events"].as_array().unwrap();
    let closes: Vec<_> = events
        .iter()
        .filter(|e| e["type"] == "view.close")
        .collect();
    assert_eq!(closes.len(), 1);
    assert_eq!(closes[0]["view_id"], owned["view_id"]);
    assert_eq!(closes[0]["result"]["reason"], "interrupted");
    for id in [&different["view_id"], &panel["view_id"]] {
        let (state, _) =
            ready(other.live(&g, sid, "sample", json!({"op":"state","view_id":id}))).unwrap();
        assert_eq!(state["is_open"], true);
    }
}

/// The text for the model is only in the answer to the owner. A person sees the full end.
#[test]
fn a_close_gives_the_owner_its_text_for_the_model() {
    let g = setup();
    let sid = "00000000-0000-4000-8000-000000000001";
    let host = Arc::new(());
    let worker = WorkerViews::new(&host, true);
    let live = |payload| ready(worker.live(&g, sid, "sample", payload)).unwrap().0;
    let open = || {
        let node = json!({"id":"title","type":"heading","text":"Test"});
        live(json!({"op":"open","view":{"title":"View","placement":"inline","nodes":[node]}}))
    };
    let opened = open();
    let id = &opened["view_id"];
    let cursor = g.services().events.cursor(sid);
    let ending = json!({"summary":"Scanned","model_result":"12 files, no findings."});
    let closed = live(json!({"op":"close","view_id":id,"ending":ending}));
    assert_schema("gateway", "sdk_view_status", &closed);
    assert_eq!(closed["result"], "12 files, no findings.");
    let page = json!(g.services().events.hub().raw_since(sid, cursor, 1));
    let events = page["events"].as_array().unwrap();
    let shown = events.iter().find(|e| e["type"] == "view.close");
    assert_eq!(shown.unwrap()["result"]["summary"], "Scanned");
    let state = live(json!({"op":"state","view_id":id}));
    assert_eq!(state["result"]["summary"], "Scanned");

    // A person stopped the view first. The owner must learn that.
    let opened = open();
    let id = opened["view_id"].as_str().unwrap();
    let stop = format!("/v1/sessions/{sid}/views/{id}/actions");
    call(&g, "POST", &stop, "", json!({"action":"interrupt"}), 200);
    let closed = live(json!({"op":"close","view_id":id,"ending":ending}));
    assert_eq!(closed["result"]["is_from_human"], true);
}

#[test]
fn a_worker_input_delivers_each_verdict_once_and_leaves_no_public_secret() {
    let clock = Arc::new(ManualClock::new(10_000));
    let g = setup_clock(clock.clone());
    let sid = "00000000-0000-4000-8000-000000000001";
    let owner = Owner::Extension("sample".into());
    let form = json!({"title":"Code","timeout_ms":0,"nodes":[
        {"id":"code","type":"otp","label":"Code"},
        {"id":"check","type":"checkbox","label":"Check"}
    ]});
    let open = |spec: Value| {
        ready(
            g.views()
                .open_worker_input(&g, sid, owner.clone(), form.clone(), &spec),
        )
    };
    for spec in [
        json!({}),
        json!({"code":0}),
        json!({"code":9}),
        json!({"code":1.5}),
        json!({"missing":1}),
    ] {
        assert!(open(spec).is_err());
    }
    let receipt = open(json!({"code":2,"check":1})).unwrap();
    let wrong = open(json!({"code":1})).unwrap();
    let action_path = format!("/v1/sessions/{sid}/views/{}/actions", receipt.id());
    let submit = || {
        g.handle(request(
            "POST",
            &action_path,
            "",
            json!({
                "action":"submit","values":{"code":"123-456","check":"1"}
            }),
        ))
    };
    let receive =
        |receipt: &vis_gateway_core::views::WorkerReceipt| ready(receipt.poll(&*clock, 0));
    let mut rejected = Box::pin(submit());
    let mut cx = Context::from_waker(Waker::noop());
    assert!(rejected.as_mut().poll(&mut cx).is_pending());
    let validation = receive(&receipt);
    let id = validation.value["validation"]["id"].as_str().unwrap();
    assert_eq!(
        validation.value["validation"]["values"],
        json!({"code":"123456","check":true})
    );
    assert_eq!(validation.masked, ["123456"]);
    assert!(receive(&receipt).value.is_null());
    assert!(wrong.validate(&*clock, id, &json!(true)).is_err());
    assert!(
        receipt
            .validate(&*clock, id, &json!("x".repeat(4097)))
            .is_err()
    );
    assert_eq!(
        receipt.validate(&*clock, id, &json!("not 123456")).unwrap(),
        json!({"is_validated":true})
    );
    assert!(receipt.validate(&*clock, id, &json!(true)).is_err());
    // The checkbox has a validator even when the code does not pass.
    assert!(rejected.as_mut().poll(&mut cx).is_pending());
    let pending = receive(&receipt).value;
    assert_eq!(pending["validation"]["field"], "check");
    receipt
        .validate(
            &*clock,
            pending["validation"]["id"].as_str().unwrap(),
            &Value::Null,
        )
        .unwrap();
    let result = body(ready(rejected), 200);
    assert_eq!(result["is_accepted"], false);
    assert_eq!(result["errors"]["code"], "The answer is not valid.");
    assert!(!result.to_string().contains("123456"));

    let mut expired = Box::pin(submit());
    assert!(expired.as_mut().poll(&mut cx).is_pending());
    let first = receive(&receipt).value;
    clock.advance(10_000);
    assert!(
        receipt
            .validate(
                &*clock,
                first["validation"]["id"].as_str().unwrap(),
                &json!(true)
            )
            .is_err()
    );
    let result = body(ready(expired), 200);
    assert_eq!(result["is_accepted"], false);
    assert!(result["errors"]["code"].as_str().unwrap().contains("time"));
    assert!(receive(&receipt).value.is_null());

    let mut accepted = Box::pin(submit());
    for (field, index) in [("code", 0), ("code", 1), ("check", 0)] {
        assert!(accepted.as_mut().poll(&mut cx).is_pending());
        let answer = receive(&receipt);
        let v = answer.value["validation"].as_object().unwrap();
        assert_eq!(v["field"], field);
        assert_eq!(v["index"], index);
        receipt
            .validate(&*clock, v["id"].as_str().unwrap(), &json!(true))
            .unwrap();
    }
    assert_eq!(body(ready(accepted), 200)["is_accepted"], true);
    let answer = receive(&receipt);
    assert!(!answer.value.to_string().contains("123456"));
    assert_eq!(answer.handles.len(), 1);
    assert_eq!(answer.handles[0].1, "123456");
    assert!(receive(&receipt).handles.is_empty());
    ready(wrong.close(&g, true)).unwrap();
    assert_eq!(receive(&wrong).value["reason"], "interrupted");
}

#[derive(Debug, Default)]
struct ExtensionGeneration {
    active: std::sync::atomic::AtomicBool,
    seen: vis_codec::lock::Lock<Vec<Value>>,
}

impl vis_gateway_core::views::ExtensionViewBinding for ExtensionGeneration {
    fn is_active(&self) -> bool {
        self.active.load(Ordering::SeqCst)
    }

    fn has_callback(&self, target: &str) -> bool {
        matches!(target, "apps/fixture" | "app_actions/act")
    }

    fn event(&self, target: &str, event: Value) {
        assert_eq!(target, "app_actions/act");
        self.seen.lock().push(event);
    }
}

#[test]
fn a_view_validates_only_with_its_own_extension_generation() {
    let g = setup();
    let first = Arc::new(ExtensionGeneration::default());
    let second = Arc::new(ExtensionGeneration::default());
    first.active.store(true, Ordering::SeqCst);
    second.active.store(true, Ordering::SeqCst);
    let open = |generation: Arc<ExtensionGeneration>, action: &str| {
        ready(g.views().extension_live(
            &g,
            None,
            "build",
            generation,
            json!({
                "op":"open", "on_event":action, "validators":["port"],
                "hooks":{"reload":"apps/fixture"},
                "view":{"title":"App","key":"fixture","placement":"attachment","nodes":[
                    {"id":"port","type":"plaintext","label":"Port"},
                    {"id":"send","type":"button","label":"Send","action":"submit"}
                ]}
            }),
        ))
    };
    assert_eq!(
        open(first.clone(), "undeclared").unwrap_err().envelope()["error"]["message"],
        "Use an app action ID declared by this extension."
    );
    let opened = open(first.clone(), "act").unwrap();
    assert_schema("view", "live_view", &opened["view"]);
    let view = &opened["view_id"];
    let route = format!("/v1/apps/{}", view.as_str().unwrap());
    let actions = format!("{route}/actions");
    let mut submit = Box::pin(g.handle(request("POST", &actions, "", json!({
        "action":"submit","node_id":"send","values":{"port":"80"},"idempotency_key":"validation-one"
    }))));
    assert!(
        submit
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    let event = first.seen.lock()[0].clone();
    assert_eq!(event["view_id"], *view);
    assert_eq!(event["type"], "validate");
    let validation = json!({"op":"validated","view_id":view,"request_id":event["request_id"],"errors":{"port":"Use port 443."}});
    let send = |generation: Arc<ExtensionGeneration>, envelope| {
        ready(
            g.views()
                .extension_live(&g, None, "build", generation, envelope),
        )
    };
    let stale = "The extension view owner is no longer active.";
    assert_eq!(
        send(second.clone(), validation.clone())
            .unwrap_err()
            .envelope()["error"]["message"],
        stale
    );
    assert_eq!(
        send(first.clone(), validation.clone()).unwrap()["is_accepted"],
        true
    );
    let rejected = body(ready(submit), 200);
    assert_schema("gateway", "view_outcome", &rejected);
    assert_eq!(rejected["errors"]["port"], "Use port 443.");
    let patched = send(
        first.clone(),
        json!({
            "op":"patch","view_id":view,"validators":["port"],"nodes":[
                {"type":"paragraph","id":"result","text":"Keep this draft."},
                {"type":"plaintext","id":"port","label":"New port label"},
                {"type":"button","id":"send","label":"Send","action":"submit"}
            ]
        }),
    )
    .unwrap();
    first.active.store(false, Ordering::SeqCst);
    ready(g.views().retire_extension_views(&g, None));
    let disconnected = call(
        &g,
        "POST",
        &actions,
        "",
        json!({"action":"change","node_id":"port","value":"443"}),
        200,
    );
    assert_eq!(disconnected["reason"], "disconnected");
    let adopted = open(second, "act").unwrap();
    assert_eq!(adopted["view_id"], *view);
    assert_eq!(adopted["view"]["seq"], patched["seq"]);
    assert_eq!(adopted["view"]["created_at"], opened["view"]["created_at"]);
    assert_eq!(adopted["view"]["nodes"][0]["text"], "Keep this draft.");
    assert_schema("view", "live_view", &adopted["view"]);
    assert_eq!(
        send(first, validation).unwrap_err().envelope()["error"]["message"],
        stale
    );
}

// A view file on disk can be corrupt. Loading it must not stop the gateway.
struct CorruptViewStore(vis_codec::lock::Lock<Option<vis_gateway_core::views::ViewRecord>>);
impl Store for CorruptViewStore {
    fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async { Ok(None) })
    }
    fn view_get(
        &self,
        _: Option<String>,
        id: String,
    ) -> StoreFuture<'_, Option<vis_gateway_core::views::ViewRecord>> {
        let row = self.0.lock().clone().filter(|row| row.view.id == id);
        Box::pin(async move { Ok(row) })
    }
}

#[test]
fn a_corrupt_stored_view_cannot_stop_a_patch_or_an_action() {
    let nodes = load_fixture("view")["live"]["nodes"].clone();
    let node = nodes[0].clone();
    // A valid stored picture still loads.
    let source = setup();
    let source_lease = lease(&source);
    let (opened, _) = open(&source, &source_lease, &nodes, &[]);
    let mut good = opened["view"].clone();
    good["id"] = json!("bad");
    for view in [
        good,
        json!({"id":"bad","title":"App","nodes":"none"}),
        json!({"id":"bad","title":"App"}),
        json!({"id":"bad","title":"App","nodes":[{"type":node["type"],"text":"x"}]}),
        json!({"id":"bad","title":"App","nodes":[{"type":node["type"],"id":7}]}),
    ] {
        let store = Arc::new(CorruptViewStore(Default::default()));
        let g = Gateway::with_services(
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
                store: store.clone(),
                ..Services::default()
            },
        );
        let a = lease(&g);
        let row = json!({"owner":Owner::Lease(a.clone()),"view":view});
        *store.0.lock() = serde_json::from_value(row).ok();
        let replace = json!({"nodes":nodes});
        let ops = json!({"ops":[{"op":"shortcuts","shortcuts":[{"key":"r","action":"refresh"}]}]});
        let valid = view["channel_ids"].is_array();
        let reply = ready(g.handle(request("PATCH", "/v1/apps/bad", &a, ops)));
        assert_eq!(reply.status == 200, valid, "{view}");
        let reply = ready(g.handle(request("PATCH", "/v1/apps/bad", &a, replace)));
        assert!(valid || reply.status >= 400, "{view}");
        let reply = ready(g.handle(request(
            "POST",
            "/v1/apps/bad/actions",
            &a,
            json!({"values":{}}),
        )));
        assert!(valid || reply.status >= 400, "{view}");
    }
}

#[test]
fn an_sdk_patch_refusal_names_the_node_fault_as_an_invalid_request() {
    let g = setup();
    let a = lease(&g);
    let fixture = load_fixture("view");
    let (_, route) = open(&g, &a, &fixture["live"]["nodes"], &[]);
    let bad = json!({"ops":[{"op":"add-node","node_spec":{"id":"bad","type":"canvas","cards":[],"flow":"back"}}]});
    let error = call(&g, "PATCH", &route, &a, bad, 400);
    assert_eq!(
        error["error"],
        json!({"type":"invalid-request","is_public":true,
               "message":"node bad /flow - the value is not one of auto, right, down (enum)"})
    );
    let toggle = json!({"ops":[{"op":"add-node","node_spec":{"id":"pick","type":"toggle",
        "options":[{"value":"a","label":"A"},{"value":"b","label":"B"}]}}]});
    call(&g, "PATCH", &route, &a, toggle, 200);
}

struct Shared {
    gw: Gateway,
    lease: String,
    route: String,
}

fn shared(nodes: &Value) -> Shared {
    let gw = setup();
    let lease = lease(&gw);
    let (_, route) = open(&gw, &lease, nodes, &[]);
    Shared { gw, lease, route }
}

impl Shared {
    fn patch(&self, node: &str) {
        let patch = json!({"ops":[{"op":"set","node_id":node,"text":"new"}]});
        call(&self.gw, "PATCH", &self.route, &self.lease, patch, 200);
    }

    fn act(&self, action: Value) -> Value {
        let path = format!("{}/actions", self.route);
        call(&self.gw, "POST", &path, "", action, 200)
    }

    fn view(&self) -> Value {
        let path = format!("{}/state", self.route);
        call(&self.gw, "GET", &path, &self.lease, Value::Null, 200)["view"].clone()
    }

    fn events(&self) -> Value {
        let path = format!("{}/events?after=0", self.route);
        call(&self.gw, "GET", &path, &self.lease, Value::Null, 200)
    }
}

#[test]
fn two_patches_at_once_both_stay() {
    let nodes = json!([{"id":"a","type":"paragraph","text":"old"},{"id":"b","type":"paragraph","text":"old"}]);
    race(
        || shared(&nodes),
        |app| app.patch("a"),
        |app| app.patch("b"),
        |app| {
            let view = app.view();
            assert_eq!(view["seq"], 2);
            assert_eq!(view["nodes"][0]["text"], "new");
            assert_eq!(view["nodes"][1]["text"], "new");
        },
    );
}

#[test]
fn two_presses_at_once_make_two_events_and_two_clicks() {
    let nodes = json!([{"id":"go","type":"button","label":"Go","action":"activate","is_disabled":false,"clicks":0}]);
    let press = |app: &Shared| {
        app.act(json!({"action":"activate","node_id":"go"}));
    };
    race(
        || shared(&nodes),
        press,
        press,
        |app| {
            assert_eq!(app.view()["nodes"][0]["clicks"], 2);
            let page = app.events();
            assert_eq!(page["events"][0]["seq"], 1);
            assert_eq!(page["events"][1]["seq"], 2);
            assert_eq!(page["cursor"], 2);
        },
    );
}

#[test]
fn one_key_submits_once() {
    let nodes = json!([{"id":"name","type":"plaintext","label":"Name"}]);
    let submit = |app: &Shared| {
        app.act(json!({"action":"submit","values":{"name":"x"},"idempotency_key":"same-key-1"}));
    };
    race(
        || shared(&nodes),
        submit,
        submit,
        |app| {
            assert_eq!(app.view()["submissions"].as_array().unwrap().len(), 1);
            assert_eq!(app.events()["cursor"], 1);
        },
    );
}

const SID: &str = "00000000-0000-4000-8000-000000000001";

#[test]
fn an_input_takes_one_of_two_answers() {
    let submit = |(gw, id, accepted): &(Gateway, String, AtomicU64)| {
        let path = format!("/v1/sessions/{SID}/views/{id}/actions");
        let submit = json!({"action":"submit","values":{"name":"x"}});
        let answer = ready(gw.handle(request("POST", &path, "", submit)));
        // A late answer finds a closed view (404) or a refusal.
        if answer.status == 200 && body(answer, 200)["is_accepted"] == true {
            accepted.fetch_add(1, Ordering::SeqCst);
        }
    };
    race(
        || {
            let gw = setup_store(Arc::new(ManualClock::new(10_000)), Arc::new(ViewSession));
            let body = json!({"title":"Name","timeout_ms":0,"nodes":[{"id":"name","type":"plaintext","label":"Name"}]});
            let opened = ready(gw.views().open_input(&gw, SID, Owner::Guest, body)).unwrap();
            let id = opened["request_id"].as_str().unwrap().to_owned();
            (gw, id, AtomicU64::new(0))
        },
        submit,
        submit,
        |(_, _, accepted)| assert_eq!(accepted.into_inner(), 1),
    );
}

#[test]
fn a_new_generation_opens_the_same_app_and_keeps_each_event() {
    let open = |gw: &Gateway| {
        let binding = Arc::new(ExtensionGeneration::default());
        binding.active.store(true, Ordering::SeqCst);
        let view = json!({"title":"Board","key":"board","placement":"attachment",
            "nodes":[{"id":"go","type":"button","label":"Go","action":"activate","is_disabled":false}]});
        let envelope = json!({"op":"open","view":view});
        let opened = gw
            .views()
            .extension_live(gw, Some(SID), "sample", binding, envelope);
        ready(opened).unwrap()
    };
    let setup = || setup_store(Arc::new(ManualClock::new(10_000)), Arc::new(ViewSession));
    let reopen = |gw: &Gateway| drop(open(gw));
    race(setup, reopen, reopen, |gw| {
        let path = format!("/v1/sessions/{SID}?include=live_views");
        let views = call(&gw, "GET", &path, "", Value::Null, 200)["live_views"]["views"].clone();
        assert_eq!(views.as_array().unwrap().len(), 1);
    });
    race(
        || {
            let gw = setup();
            let id = open(&gw)["view_id"].as_str().unwrap().to_owned();
            (gw, id, AtomicU64::new(0))
        },
        |(gw, id, accepted)| {
            let path = format!("/v1/sessions/{SID}/views/{id}/actions");
            let press = json!({"action":"activate","node_id":"go"});
            // A press on the replaced generation is refused, not lost.
            if call(gw, "POST", &path, "", press, 200)["is_accepted"] == true {
                accepted.fetch_add(1, Ordering::SeqCst);
            }
        },
        |(gw, ..)| reopen(gw),
        |(gw, id, accepted)| {
            let opened = open(&gw);
            assert_eq!(opened["view_id"], id);
            assert_eq!(opened["events_cursor"], accepted.into_inner());
        },
    );
}

type Act = Box<dyn FnOnce() + Send>;

/// Another thread acts before the next `view.open` is sent. Keeps the title of each one.
#[derive(Default)]
struct Slow {
    hub: vis_events::Hub,
    act: vis_codec::lock::Lock<Option<Act>>,
    opened: vis_codec::lock::Lock<Vec<Value>>,
}

impl vis_gateway_core::services::Events for Slow {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }

    fn publish_view<'a>(
        &'a self,
        _: Option<&'a str>,
        _: u64,
        event: vis_events::Payload,
        _: bool,
    ) -> vis_gateway_core::services::ApiFuture<'a, ()> {
        if event.kind() == vis_events::Kind::ViewOpen {
            if let Some(act) = self.act.take() {
                act();
            }
            self.opened.lock().push(json!(event)["view"].clone());
        }
        Box::pin(async { Ok(()) })
    }
}

fn slow() -> (Arc<Slow>, Arc<Gateway>) {
    let events = Arc::new(Slow::default());
    let gw = Gateway::with_services(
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
            store: Arc::new(ViewSession),
            events: events.clone(),
            ..Services::default()
        },
    );
    (events, Arc::new(gw))
}

fn open_board(gw: &Gateway) -> (Value, Arc<ExtensionGeneration>) {
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let view = json!({"title":"Board","key":"board","placement":"attachment",
        "nodes":[{"id":"go","type":"button","label":"Go","action":"activate","is_disabled":false}]});
    let envelope = json!({"op":"open","view":view});
    let opened = gw
        .views()
        .extension_live(gw, Some(SID), "sample", binding.clone(), envelope);
    (ready(opened).unwrap(), binding)
}

// The worker reads events after `events_cursor`. A press before the answer was below the cursor.
#[test]
fn a_press_while_the_app_opens_is_not_lost() {
    let (events, gw) = slow();
    let other = gw.clone();
    events.act.set(Some(Box::new(move || {
        let list = format!("/v1/sessions/{SID}?include=live_views");
        let views = call(&other, "GET", &list, "", Value::Null, 200)["live_views"]["views"].clone();
        let path = format!(
            "/v1/sessions/{SID}/views/{}/actions",
            views[0]["id"].as_str().unwrap()
        );
        let press = json!({"action":"activate","node_id":"go"});
        assert_eq!(
            call(&other, "POST", &path, "", press, 200)["is_accepted"],
            true
        );
    })));
    let (opened, _) = open_board(&gw);
    assert_eq!(opened["events_cursor"], 0);
}

// A client keeps the last `view.open` of an app. The stale picture must not come after the new one.
#[test]
fn a_new_generation_stays_the_last_picture_of_its_app() {
    let (events, gw) = slow();
    let (_, binding) = open_board(&gw);
    binding.active.store(false, Ordering::SeqCst);
    let other = gw.clone();
    events.act.set(Some(Box::new(move || {
        open_board(&other);
    })));
    ready(gw.views().retire_extension_views(&gw, None));
    let opened = events.opened.take();
    assert_ne!(opened.last().unwrap()["is_stale"], true, "{opened:?}");
}

#[test]
fn a_state_with_a_result_is_closed() {
    let nodes = json!([{"id":"a","type":"paragraph","text":"old"}]);
    race(
        || shared(&nodes),
        |app| {
            call(&app.gw, "DELETE", &app.route, &app.lease, Value::Null, 200);
        },
        |app| {
            let path = format!("{}/state", app.route);
            let state = call(&app.gw, "GET", &path, &app.lease, Value::Null, 200);
            let is_closed = state["view"]["is_closed"] == true;
            assert_eq!(state["is_open"], !is_closed, "{state}");
        },
        |_| (),
    );
}
