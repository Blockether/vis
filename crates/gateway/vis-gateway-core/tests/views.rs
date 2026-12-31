#[test]
fn app_settings_decide_the_surfaces_that_a_reader_gets() {
    let gw = setup_store(Arc::new(ManualClock::new(10_000)), Arc::new(ViewSession));
    let sid = "00000000-0000-4000-8000-000000000001";
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let nodes = load_fixture("view")["live"]["nodes"].clone();
    let view = json!({"title":"Board","key":"board","placement":"attachment","nodes":nodes,
                      "surfaces":{"inline":true,"session":"chat"}});
    let opened = extension_live(
        &gw,
        Some(sid),
        "sample",
        binding,
        json!({"op":"open","view":view}),
    )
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
    ApiError, Body, Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, Services},
    store::{SessionFacts, SessionRecord, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
    turns::{Call, Operation, Submission, Turns},
    views::{
        Delivery, ExtensionViewBinding, FormOpening, Owner, ViewRecord, WorkerListener, WorkerViews,
    },
};
use vis_testkit::{assert_schema, heap, load_fixture};

/// The JSON that an extension gets.
fn extension_live(
    gw: &Gateway,
    sid: Option<&str>,
    extension: &str,
    binding: Arc<dyn ExtensionViewBinding>,
    envelope: Value,
) -> Result<Value, ApiError> {
    let views = gw.views();
    let answer = ready(views.extension_live(gw, sid, extension, binding, envelope))?;
    Ok(json!(answer))
}

/// The JSON that a worker of an extension gets.
fn worker_live(
    worker: &WorkerViews,
    gw: &Gateway,
    sid: &str,
    owner: &str,
    payload: Value,
) -> Result<(Value, Option<WorkerListener>), ApiError> {
    let (answer, listener) = ready(worker.live(gw, sid, owner, payload))?;
    Ok((json!(answer), listener))
}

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
    req.headers.insert(Header::Protocol, "26");
    req.headers
        .insert(Header::Authorization, "Bearer test-token");
    if !lease.is_empty() {
        req.headers.insert(Header::ClientId, lease.to_owned());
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
        "/v1/views/live",
        lease,
        json!({"title":"App", "nodes":nodes, "validators":validators}),
        201,
    );
    assert_schema("gateway", "sdk_view_result", &opened);
    assert_schema("view", "live_view", &opened["view"]);
    let path = format!("/v1/views/live/{}", opened["view_id"].as_str().unwrap());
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
    let listed = call(
        &g,
        "GET",
        "/v1/views/live?summary=true",
        "",
        Value::Null,
        200,
    );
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
        let open = || call(&g, "POST", "/v1/views/live", &owner, form.clone(), 201);
        let first = open();
        let route = format!("/v1/views/live/{}", first["view_id"].as_str().unwrap());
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

/// The gateway takes no secret of a live view, also no empty one. A client leaves it out.
#[test]
fn a_submission_without_its_untouched_secret_is_accepted() {
    let g = setup();
    let owner = lease(&g);
    let (_, route) = open(
        &g,
        &owner,
        &json!([
            {"id":"name","type":"plaintext","label":"Name"},
            {"id":"token","type":"password","label":"Token"},
            {"id":"send","type":"button","label":"Send","action":"submit"}
        ]),
        &[],
    );
    let act = |action: Value| call(&g, "POST", &format!("{route}/actions"), "", action, 200);
    let send = |values: Value, key: &str| {
        act(json!({"action":"submit","node_id":"send","values":values,"idempotency_key":key}))
    };
    let typed = "fixture-live-secret";
    for refused in [
        send(json!({"name":"Ada","token":""}), "submission-one"),
        send(json!({"name":"Ada","token":typed}), "submission-two"),
        act(json!({"action":"change","node_id":"token","value":typed})),
    ] {
        assert_eq!(refused["is_accepted"], false);
        assert_eq!(refused["reason"], "invalid");
        assert_eq!(
            refused["errors"],
            json!({"token":"A live view cannot take the secret of the field \"Token\". The extension must ask for it with hitl.ask."})
        );
    }
    let accepted = send(json!({"name":"Ada"}), "submission-three");
    assert_eq!(accepted["is_accepted"], true);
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
        let taken = call(&g, "POST", &verdict_path, &a, verdict.clone(), 200);
        assert_schema("gateway", "sdk_view_validated", &taken);
        assert_eq!(taken["is_accepted"], true);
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
    assert_schema("gateway", "sdk_view_submission_answer", &delivered);
    assert_eq!(delivered["submission"]["status"], "delivered");
    let replied = call(
        &g,
        "POST",
        &format!("{route}/reply"),
        &a,
        json!({"node_id":"general","body":"Accepted.","submission_id":receipt["id"]}),
        200,
    );
    assert_schema("gateway", "sdk_view_reply_answer", &replied);
    assert!(replied["message_id"].is_string());
    let archived = call(
        &g,
        "POST",
        &format!("{route}/archive"),
        &a,
        Value::Null,
        200,
    );
    assert_schema("gateway", "sdk_view_archived", &archived);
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
    let open = |body: Value| extension_live(&gw, Some(sid), "sample", binding.clone(), body);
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
        extension_live(&gw, Some(sid), "other", binding.clone(), request.clone())
            .unwrap_err()
            .status,
        404
    );
    assert!(
        extension_live(
            &gw,
            Some("other"),
            "sample",
            binding.clone(),
            request.clone()
        )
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
    assert!(worker_live(&worker, &g, sid, "sample", invalid).is_err());
    let (opened, listener) = worker_live(&worker, &g, sid, "sample", inline).unwrap();
    assert!(listener.is_none());
    let state = json!({"op":"state","view_id":opened["view_id"]});
    assert_eq!(
        worker_live(&other, &g, sid, "sample", state.clone())
            .unwrap_err()
            .status,
        404
    );
    assert_eq!(
        worker_live(&worker, &g, "wrong-session", "sample", state.clone())
            .unwrap_err()
            .status,
        404
    );
    worker_live(
        &worker,
        &g,
        sid,
        "sample",
        json!({"op":"close","view_id":opened["view_id"]}),
    )
    .unwrap();
    assert!(worker_live(&worker, &g, sid, "sample", state.clone()).is_ok());
    assert_eq!(
        worker_live(&other, &g, sid, "sample", state)
            .unwrap_err()
            .status,
        404
    );

    let panel = json!({"op":"open","is_worker_listener":true,
        "view":{"title":"Panel","key":"tools","placement":"attachment","nodes":nodes}});
    assert!(worker_live(&legacy, &g, sid, "sample", panel.clone()).is_err());
    let mut mixed = panel.clone();
    mixed["on_event"] = "local-callback".into();
    assert!(worker_live(&worker, &g, sid, "sample", mixed).is_err());
    let (opened, listener) = worker_live(&worker, &g, sid, "sample", panel.clone()).unwrap();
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
            .map(|event| event.node_id.as_deref().unwrap())
            .collect::<Vec<_>>(),
        ["second", "first"]
    );
    let (payload, _) = listener.deliver(&g, &events[0]);
    assert_eq!(
        (&payload["view_id"], &payload["node_id"]),
        (&json!(id), &json!("second"))
    );
    assert!(listener.is_current(g.views()));
    let (_, replacement) = worker_live(&other, &g, sid, "sample", panel).unwrap();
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
    let (owned, _) = worker_live(&worker, &g, sid, "sample", view("inline")).unwrap();
    let (different, _) = worker_live(&other, &g, sid, "sample", view("inline")).unwrap();
    let (panel, _) = worker_live(&worker, &g, sid, "sample", view("panel")).unwrap();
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
        let (state, _) = worker_live(
            &other,
            &g,
            sid,
            "sample",
            json!({"op":"state","view_id":id}),
        )
        .unwrap();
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
    let live = |payload| worker_live(&worker, &g, sid, "sample", payload).unwrap().0;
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
        ready(g.views().open_worker_input(
            &g,
            sid,
            owner.clone(),
            FormOpening::read(form.clone()),
            spec.as_object(),
        ))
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
    let receive = |receipt: &vis_gateway_core::views::WorkerReceipt| {
        let delivery = ready(receipt.poll(&*clock, 0));
        (json!(delivery.news), delivery.masked, delivery.handles)
    };
    let mut rejected = Box::pin(submit());
    let mut cx = Context::from_waker(Waker::noop());
    assert!(rejected.as_mut().poll(&mut cx).is_pending());
    let (asked, masked, _) = receive(&receipt);
    let id = asked["validation"]["id"].as_str().unwrap();
    assert_eq!(
        asked["validation"]["values"],
        json!({"code":"123456","check":true})
    );
    assert_eq!(masked, ["123456"]);
    assert!(receive(&receipt).0.is_null());
    assert!(wrong.validate(&*clock, id, &json!(true)).is_err());
    assert!(
        receipt
            .validate(&*clock, id, &json!("x".repeat(4097)))
            .is_err()
    );
    receipt.validate(&*clock, id, &json!("not 123456")).unwrap();
    assert!(receipt.validate(&*clock, id, &json!(true)).is_err());
    // The checkbox has a validator even when the code does not pass.
    assert!(rejected.as_mut().poll(&mut cx).is_pending());
    let pending = receive(&receipt).0;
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
    let first = receive(&receipt).0;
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
    assert!(receive(&receipt).0.is_null());

    let mut accepted = Box::pin(submit());
    for (field, index) in [("code", 0), ("code", 1), ("check", 0)] {
        assert!(accepted.as_mut().poll(&mut cx).is_pending());
        let (answer, ..) = receive(&receipt);
        let v = answer["validation"].as_object().unwrap();
        assert_eq!(v["field"], field);
        assert_eq!(v["index"], index);
        receipt
            .validate(&*clock, v["id"].as_str().unwrap(), &json!(true))
            .unwrap();
    }
    assert_eq!(body(ready(accepted), 200)["is_accepted"], true);
    let (answer, _, handles) = receive(&receipt);
    assert!(!answer.to_string().contains("123456"));
    assert_eq!(handles.len(), 1);
    assert_eq!(handles[0].1, "123456");
    assert!(receive(&receipt).2.is_empty());
    ready(wrong.close(&g, true)).unwrap();
    assert_eq!(receive(&wrong).0["reason"], "interrupted");
}

#[derive(Debug, Default)]
struct ExtensionGeneration {
    active: std::sync::atomic::AtomicBool,
    seen: vis_codec::lock::Lock<Vec<Value>>,
    /// The queue of its callback takes no event more.
    is_full: std::sync::atomic::AtomicBool,
    /// The Sends that its callback works on.
    sends: vis_codec::lock::Lock<Vec<Delivery>>,
}

impl vis_gateway_core::views::ExtensionViewBinding for ExtensionGeneration {
    fn is_active(&self) -> bool {
        self.active.load(Ordering::SeqCst)
    }

    fn has_callback(&self, target: &str) -> bool {
        matches!(target, "apps/fixture" | "app_actions/act")
    }

    fn event(&self, target: &str, event: Value, delivery: Option<Delivery>) {
        assert_eq!(target, "app_actions/act");
        if self.is_full.load(Ordering::SeqCst) {
            return;
        }
        self.seen.lock().push(event);
        self.sends.lock().extend(delivery);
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
        extension_live(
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
        )
    };
    assert_eq!(
        open(first.clone(), "undeclared").unwrap_err().envelope()["error"]["message"],
        "Use an app action ID declared by this extension."
    );
    let opened = open(first.clone(), "act").unwrap();
    assert_schema("view", "live_view", &opened["view"]);
    let view = &opened["view_id"];
    let route = format!("/v1/views/live/{}", view.as_str().unwrap());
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
        extension_live(&g, None, "build", generation, envelope)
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
        let reply = ready(g.handle(request("PATCH", "/v1/views/live/bad", &a, ops)));
        assert_eq!(reply.status == 200, valid, "{view}");
        let reply = ready(g.handle(request("PATCH", "/v1/views/live/bad", &a, replace)));
        assert!(valid || reply.status >= 400, "{view}");
        let reply = ready(g.handle(request(
            "POST",
            "/v1/views/live/bad/actions",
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

#[test]
fn an_sdk_patch_has_only_the_keys_of_its_type() {
    let g = setup();
    let a = lease(&g);
    let (_, route) = open(&g, &a, &load_fixture("view")["live"]["nodes"], &[]);
    let ops = json!([{"op": "log", "level": "info", "message": "One"}]);
    for body in [json!({"ops": ops, "extra": 1}), json!([ops]), json!({})] {
        let error = call(&g, "PATCH", &route, &a, body, 400);
        let why = "Check the SDK request arguments.";
        assert_eq!(error["error"]["message"], why);
    }
    call(&g, "PATCH", &route, &a, json!({"ops": ops}), 200);
}

/// The contract leaves a default open, so also an object is one.
#[test]
fn a_private_input_has_no_default_of_any_kind() {
    let g = setup();
    let a = lease(&g);
    for default in [json!("one"), json!({"text": "one"}), json!([[1]])] {
        let nodes = json!([{"type": "password", "id": "p", "label": "P", "default": default}]);
        let app = json!({"title": "App", "nodes": nodes});
        let error = call(&g, "POST", "/v1/views/live", &a, app, 400).to_string();
        assert!(!error.contains("one"), "{error}");
    }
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
            let opened =
                ready(
                    gw.views()
                        .open_input(&gw, SID, Owner::Guest, FormOpening::read(body)),
                )
                .unwrap();
            (gw, opened.request_id, AtomicU64::new(0))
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
        extension_live(gw, Some(SID), "sample", binding, envelope).unwrap()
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
    let opened = extension_live(gw, Some(SID), "sample", binding.clone(), envelope);
    (opened.unwrap(), binding)
}

#[global_allocator]
static HEAP: heap::Counting = heap::Counting;

/// An app with `rows` texts, and the cost of one read of `path`.
fn cost_of_a_read(rows: usize, path: &str) -> heap::Used {
    let gw = setup_store(Arc::new(ManualClock::new(10_000)), Arc::new(ViewSession));
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let row = |i| json!({"id":format!("r{i}"),"type":"paragraph","text":format!("Row {i}")});
    let nodes: Vec<_> = (0..rows).map(row).collect();
    let view = json!({"title":"Board","key":"board","placement":"attachment","nodes":nodes});
    let envelope = json!({"op":"open","view":view});
    extension_live(&gw, Some(SID), "sample", binding, envelope).unwrap();
    let read = || ready(gw.handle(request("GET", path, "", Value::Null)));
    // The first read fills the caches.
    assert_eq!(read().status, 200);
    let (answer, used) = heap::used(read);
    assert_eq!(answer.status, 200);
    used
}

#[test]
fn a_summary_of_an_app_does_not_copy_its_body() {
    let path = format!("/v1/sessions/{SID}?include=live_views&summary=true");
    let (small, big) = (cost_of_a_read(2, &path), cost_of_a_read(400, &path));
    assert_eq!(small.requests, big.requests);
}

#[test]
fn a_list_of_apps_copies_each_body_once() {
    let path = format!("/v1/sessions/{SID}?include=live_views");
    let (small, big) = (cost_of_a_read(2, &path), cost_of_a_read(400, &path));
    let each = (big.requests - small.requests) as f64 / 398.0;
    // One copy of a node is the two blocks of its map, its three keys and its three texts.
    assert!(each < 9.0, "{each} requests for a node");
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

// Comments: the drafts and the threads of an app.

fn review() -> Shared {
    shared(&json!([
        {"id":"change","type":"diff","patch":"--- a/a.rs\n+++ b/a.rs\n@@ -1 +1 @@\n-old\n+new\n","new_revision":"bbb"},
        {"id":"board","type":"canvas","cards":[{"id":"build","title":"Build"}]},
        {"id":"general","type":"thread","messages":[]},
        {"id":"note","type":"plaintext","label":"Note"}
    ]))
}

impl Shared {
    fn draft(&self, fields: Value) -> Value {
        let mut action = json!({"action":"draft"});
        let fields = fields.as_object().unwrap().clone();
        action.as_object_mut().unwrap().extend(fields);
        self.act(action)
    }

    fn reply(&self, fields: Value, status: u16) -> Value {
        let path = format!("{}/reply", self.route);
        call(&self.gw, "POST", &path, &self.lease, fields, status)
    }

    fn node(&self, at: usize) -> Value {
        self.view()["nodes"][at].clone()
    }
}

fn line() -> Value {
    json!({"path":"a.rs","side":"new","line":1})
}

#[test]
fn a_saved_draft_stays_in_its_thread() {
    let app = review();
    let saved = app.draft(json!({"node_id":"change","anchor":line(),"body":"Rename it."}));
    assert_eq!(
        (&saved["is_accepted"], &saved["seq"]),
        (&json!(true), &json!(1))
    );
    let thread =
        json!({"id":saved["thread_id"],"anchor":line(),"messages":[],"draft":"Rename it."});
    assert_eq!(app.node(0)["threads"], json!([thread]));
    let item = app.draft(json!({"node_id":"board","item_id":"build","body":"Too big."}));
    let threads = app.node(1)["threads"].clone();
    assert_eq!(threads[0]["id"], item["thread_id"]);
    assert_eq!(
        (&threads[0]["item_id"], &threads[0]["draft"]),
        (&json!("build"), &json!("Too big."))
    );
    app.draft(json!({"node_id":"general","body":"Why?"}));
    assert_eq!(app.node(2)["draft"], "Why?");
    let events = app.events()["events"].clone();
    let kinds: Vec<_> = events
        .as_array()
        .unwrap()
        .iter()
        .map(|event| &event["type"])
        .collect();
    assert_eq!(kinds, ["draft", "draft", "draft"]);
    assert_eq!(events[0]["thread_id"], saved["thread_id"]);
    assert_schema("view", "live_view", &app.view());
}

#[test]
fn a_removed_draft_takes_its_empty_thread_with_it() {
    let app = review();
    let saved = app.draft(json!({"node_id":"change","anchor":line(),"body":"Rename it."}));
    let thread = saved["thread_id"].clone();
    app.draft(json!({"node_id":"change","thread_id":thread,"body":null}));
    assert_eq!(app.node(0)["threads"], json!([]));
    app.reply(json!({"node_id":"general","body":"Ready."}), 200);
    app.draft(json!({"node_id":"general","body":" "}));
    assert_eq!(app.node(2)["draft"], "", "the messages go without a note");
    app.draft(json!({"node_id":"general","body":null}));
    assert_eq!(app.node(2).get("draft"), None);
    let seq = app.view()["seq"].clone();
    let same = app.draft(json!({"node_id":"general","body":null}));
    assert_eq!((&same["is_accepted"], &same["seq"]), (&json!(true), &seq));
}

#[test]
fn a_draft_needs_a_place() {
    let app = review();
    let path = format!("{}/actions", app.route);
    for (action, why) in [
        (
            json!({"node_id":"change","body":"x"}),
            "a new diff thread needs an anchor",
        ),
        (
            json!({"node_id":"change","thread_id":"gone","body":"x"}),
            "no such thread",
        ),
        (
            json!({"node_id":"board","body":"x"}),
            "a new canvas thread needs an item id",
        ),
        (
            json!({"node_id":"board","item_id":"gone","body":"x"}),
            "the canvas has no item with that id",
        ),
        (
            json!({"node_id":"board","item_id":"build","body":"x".repeat(4001)}),
            "a draft holds at most 4000 characters",
        ),
        (
            json!({"node_id":"general","thread_id":"other","body":"x"}),
            "no such thread",
        ),
        (
            json!({"node_id":"note","body":"x"}),
            "only a canvas, a diff or a thread node has threads",
        ),
    ] {
        let mut body = action.clone();
        body["action"] = json!("draft");
        let error = call(&app.gw, "POST", &path, "", body, 400);
        assert_eq!(error["error"]["message"], why, "{action}");
    }
    assert_eq!(app.view()["seq"], 0);
}

#[test]
fn a_draft_conflicts_only_with_a_newer_write_of_its_node() {
    let app = review();
    app.draft(json!({"node_id":"general","body":"One"}));
    let other = app.draft(json!({"node_id":"change","anchor":line(),"body":"Two","base_seq":0}));
    assert_eq!(other["is_accepted"], true, "another node changed");
    let late = app.draft(json!({"node_id":"general","body":"Three","base_seq":0}));
    assert_eq!(
        (&late["is_accepted"], &late["reason"]),
        (&json!(false), &json!("conflict"))
    );
    let old = app.draft(json!({"node_id":"change","anchor":line(),"body":"Four","revision":"aaa"}));
    assert_eq!(
        (&old["is_accepted"], &old["reason"]),
        (&json!(false), &json!("stale_revision"))
    );
    assert_eq!(app.node(2)["draft"], "One");
}

#[test]
fn a_send_posts_the_drafts_as_messages() {
    let app = review();
    let saved = app.draft(json!({"node_id":"change","anchor":line(),"body":"Rename it."}));
    app.draft(json!({"node_id":"board","item_id":"build","body":"Too big."}));
    let sent = app.act(json!({"action":"submit","values":{"note":"x"}}));
    let receipt = &sent["submission"];
    assert_schema("view", "submission", receipt);
    let comments = receipt["comments"].as_array().unwrap();
    assert_eq!(comments.len(), 2);
    assert_eq!(comments[0]["thread_id"], saved["thread_id"]);
    assert_eq!(
        (&comments[0]["anchor"], &comments[0]["body"]),
        (&line(), &json!("Rename it."))
    );
    assert_eq!(
        (&comments[1]["item_id"], &comments[1]["body"]),
        (&json!("build"), &json!("Too big."))
    );
    let thread = app.node(0)["threads"][0].clone();
    assert_eq!(thread.get("draft"), None);
    let message = &thread["messages"][0];
    assert_eq!(message["id"], comments[0]["message_id"]);
    assert_eq!(
        (&message["author"], &message["body"]),
        (&json!({"kind":"human"}), &json!("Rename it."))
    );
    assert_eq!(message["submission_id"], receipt["id"]);
    let events = app.events()["events"].clone();
    let submit = events.as_array().unwrap().last().unwrap().clone();
    assert_eq!(
        (&submit["type"], &submit["comments"]),
        (&json!("submit"), &receipt["comments"])
    );
    assert_schema("view", "live_view", &app.view());
}

#[test]
fn a_thread_node_sends_only_its_own_drafts() {
    let app = review();
    app.draft(json!({"node_id":"change","anchor":line(),"body":"Later."}));
    app.draft(json!({"node_id":"general","body":"Now."}));
    let sent = app.act(json!({"action":"submit","node_id":"general","values":{}}));
    let comments = &sent["submission"]["comments"];
    assert_eq!(
        (comments.as_array().unwrap().len(), &comments[0]["body"]),
        (1, &json!("Now."))
    );
    assert_eq!(app.node(0)["threads"][0]["draft"], "Later.");
}

#[test]
fn an_owner_answers_in_a_thread_and_keeps_the_draft() {
    let app = review();
    let saved = app.draft(json!({"node_id":"change","anchor":line(),"body":"Rename it."}));
    let thread = saved["thread_id"].clone();
    app.act(json!({"action":"submit","values":{}}));
    app.draft(json!({"node_id":"change","thread_id":thread,"body":"And this?"}));
    let reply = app.reply(
        json!({"node_id":"change","thread_id":thread,"body":"Done."}),
        200,
    );
    assert_eq!(reply["thread_id"], thread);
    let held = app.node(0)["threads"][0].clone();
    assert_eq!(
        (held["messages"].as_array().unwrap().len(), &held["draft"]),
        (2, &json!("And this?"))
    );
    let started = app.reply(
        json!({"node_id":"board","item_id":"build","body":"Look."}),
        200,
    );
    let item = app.node(1)["threads"][0].clone();
    assert_eq!(
        (&item["id"], &item["item_id"]),
        (&started["thread_id"], &json!("build"))
    );
    app.reply(
        json!({"node_id":"change","anchor":line(),"body":"Here too."}),
        200,
    );
    assert_eq!(app.node(0)["threads"].as_array().unwrap().len(), 2);
    for body in [
        json!({"node_id":"change","body":"x"}),
        json!({"node_id":"change","thread_id":"gone","body":"x"}),
        json!({"node_id":"note","body":"x"}),
    ] {
        app.reply(body, 400);
    }
}

#[test]
fn an_owner_patch_of_a_thread_keeps_the_draft_and_the_stored_messages() {
    let app = review();
    let saved = app.draft(json!({"node_id":"change","anchor":line(),"body":"Rename it."}));
    let thread = saved["thread_id"].clone();
    app.act(json!({"action":"submit","values":{}}));
    app.draft(json!({"node_id":"change","thread_id":thread,"body":"And this?"}));
    let before = app.node(0)["threads"][0].clone();
    let mut forged = before.clone();
    forged["draft"] = json!("Not mine");
    forged["messages"][0]["body"] = json!("Changed");
    for op in [json!({"id":thread,"is_resolved":true}), forged] {
        let patch = json!({"ops":[{"op":"thread","node_id":"change","thread":op}]});
        call(&app.gw, "PATCH", &app.route, &app.lease, patch, 200);
        let held = app.node(0)["threads"][0].clone();
        assert_eq!(
            (&held["draft"], &held["messages"]),
            (&before["draft"], &before["messages"])
        );
    }
}

/// A session whose store keeps the apps, and whose agent keeps the messages.
#[derive(Default)]
struct Desk {
    rows: vis_codec::lock::Lock<Vec<ViewRecord>>,
    messages: vis_codec::lock::Lock<Vec<Submission>>,
}

impl Store for Desk {
    fn agent_get(&self, id: String) -> StoreFuture<'_, Option<Agent>> {
        ViewSession.agent_get(id)
    }
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        let session = ready(ViewSession.session_get(id));
        Box::pin(async { session })
    }
    fn view_put(&self, row: ViewRecord) -> StoreFuture<'_, ()> {
        let mut rows = self.rows.lock();
        rows.retain(|old| old.view.id != row.view.id);
        rows.push(row);
        Box::pin(async { Ok(()) })
    }
    fn view_list(&self, _: Option<String>) -> StoreFuture<'_, Vec<ViewRecord>> {
        let rows = self.rows.lock().clone();
        Box::pin(async { Ok(rows) })
    }
    fn view_get(&self, _: Option<String>, id: String) -> StoreFuture<'_, Option<ViewRecord>> {
        let row = self
            .rows
            .lock()
            .iter()
            .find(|row| row.view.id == id)
            .cloned();
        Box::pin(async { Ok(row) })
    }
}

impl Turns for Desk {
    fn call(&self, call: Call) -> ApiFuture<'_, Response> {
        let Operation::Submit(message) = call.op else {
            panic!("not a message");
        };
        let is_refused = message.request.contains("refuse");
        self.messages.lock().push(*message);
        Box::pin(async move {
            if is_refused {
                return Err(ApiError::new(429, "busy", "Busy."));
            }
            let turn = json!({"turn_id":"turn-1", "session_id":SID, "status":"queued",
                "request_kind":"user", "created_at":0});
            Ok(Response::json(202, &turn))
        })
    }
}

impl Desk {
    /// A gateway over this store. Another one is the gateway after a restart.
    fn gateway(self: &Arc<Self>) -> Gateway {
        Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::new(10_000)),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: self.clone(),
                turns: self.clone(),
                ..Services::default()
            },
        )
    }

    fn message(&self) -> Submission {
        self.messages.lock().pop().unwrap()
    }
}

/// Open the review app of an extension. The callback `act` gets its events.
fn open_review(gw: &Gateway) -> (Value, Arc<ExtensionGeneration>) {
    let binding = Arc::new(ExtensionGeneration::default());
    binding.active.store(true, Ordering::SeqCst);
    let view = json!({"title":"Review","key":"review","placement":"attachment","nodes":[
        {"id":"change","type":"diff","patch":"--- a/a.rs\n+++ b/a.rs\n@@ -1 +1 @@\n-old\n+new\n"},
        {"id":"board","type":"canvas","cards":[{"id":"build","title":"Build"}]},
        {"id":"general","type":"thread","messages":[]}
    ]});
    let envelope = json!({"op":"open","on_event":"act","view":view});
    let opened = extension_live(gw, Some(SID), "sample", binding.clone(), envelope);
    (opened.unwrap(), binding)
}

fn in_session(gw: &Gateway, id: &Value, action: Value) -> Value {
    let path = format!("/v1/sessions/{SID}/views/{}/actions", id.as_str().unwrap());
    call(gw, "POST", &path, "", action, 200)
}

/// The app `id` in the list of its session.
fn listed(gw: &Gateway, query: &str) -> Value {
    let path = format!("/v1/sessions/{SID}?include=live_views{query}");
    call(gw, "GET", &path, "", Value::Null, 200)["live_views"]["views"][0].clone()
}

#[test]
fn a_summary_names_the_drafts_of_an_app() {
    let gw = Arc::new(Desk::default()).gateway();
    let id = open_review(&gw).0["view_id"].clone();
    assert_eq!(listed(&gw, "&summary=true").get("drafts"), None);
    let draft = json!({"action":"draft","node_id":"change","anchor":line(),"body":"Rename it."});
    let saved = in_session(&gw, &id, draft);
    let summary = listed(&gw, "&summary=true");
    assert_schema("view", "live_view_summary", &summary);
    let draft = json!({"node_id":"change","thread_id":saved["thread_id"],"anchor":line(),
        "body":"Rename it."});
    assert_eq!(summary["drafts"], json!([draft]));
}

#[test]
fn a_message_takes_the_drafts_that_it_names() {
    let desk = Arc::new(Desk::default());
    let gw = desk.gateway();
    let id = open_review(&gw).0["view_id"].clone();
    let draft = |fields: Value| {
        let mut action = json!({"action":"draft"});
        action
            .as_object_mut()
            .unwrap()
            .extend(fields.as_object().unwrap().clone());
        in_session(&gw, &id, action)["thread_id"].clone()
    };
    let change = draft(json!({"node_id":"change","anchor":line(),"body":"Rename it.\nPlease."}));
    let item = draft(json!({"node_id":"board","item_id":"build","body":"Too big."}));
    draft(json!({"node_id":"general","body":"Later."}));
    let send = |message: Value, status| {
        let path = format!("/v1/sessions/{SID}/turns");
        call(&gw, "POST", &path, "", message, status)
    };
    let refs = json!([
        {"view_id":id,"node_id":"change","thread_id":change,"reference":"[1]"},
        {"view_id":id,"node_id":"board","thread_id":item},
        {"view_id":id,"node_id":"board","thread_id":"gone"}
    ]);
    let text =
        "Comments in Review:\n- [1] a.rs:1: Rename it.\n  Please.\n- canvas item Build: Too big.";

    send(json!({"request":"!cargo test","comments":refs}), 202);
    assert_eq!(desk.message().request, "!cargo test");
    send(json!({"request":"refuse","comments":refs}), 429);
    assert_eq!(
        listed(&gw, "&summary=true")["drafts"]
            .as_array()
            .unwrap()
            .len(),
        3
    );

    send(
        json!({"request":"Fix this","display_request":"Fix","comments":refs}),
        202,
    );
    desk.messages.lock().remove(0);
    let message = desk.message();
    assert_eq!(message.request, format!("Fix this\n\n{text}"));
    assert_eq!(message.display_request, Some(format!("Fix\n\n{text}")));
    let left = listed(&gw, "&summary=true")["drafts"].clone();
    assert_eq!(
        (left.as_array().unwrap().len(), &left[0]["body"]),
        (1, &json!("Later."))
    );

    // The answer got lost, and the client sends the message again. The drafts are gone.
    send(
        json!({"request":"","idempotency_key":"key","comments":refs}),
        202,
    );
    let again = desk.message();
    assert_eq!(
        (again.request.as_str(), again.idempotency_key.as_deref()),
        ("", Some("key"))
    );
}

#[test]
fn a_send_is_delivered_after_the_owner_has_it() {
    let app = review();
    app.draft(json!({"node_id":"general","body":"Why?"}));
    app.act(json!({"action":"submit","values":{}}));
    assert_eq!(app.view()["submissions"][0]["status"], "accepted");
    let page = app.events();
    assert_eq!(page["events"].as_array().unwrap().len(), 2);
    let view = app.view();
    assert_eq!(view["submissions"][0]["status"], "delivered");
    assert_eq!(
        page["seq"], view["seq"],
        "the receipt is no news for its reader"
    );

    let gw = Arc::new(Desk::default()).gateway();
    let (opened, binding) = open_review(&gw);
    let id = &opened["view_id"];
    in_session(&gw, id, json!({"action":"submit","values":{}}));
    let status = || listed(&gw, "")["submissions"][0]["status"].clone();
    assert_eq!(status(), "accepted", "the callback works on it");
    open_review(&gw);
    assert_eq!(binding.seen.lock().len(), 1);
    let sends = std::mem::take(&mut *binding.sends.lock());
    for send in sends {
        ready(send.done());
    }
    assert_eq!(status(), "delivered");
}

#[test]
fn a_send_that_a_full_callback_queue_drops_waits_for_the_next_open() {
    let gw = Arc::new(Desk::default()).gateway();
    let (opened, full) = open_review(&gw);
    full.is_full.store(true, Ordering::SeqCst);
    let sent = in_session(
        &gw,
        &opened["view_id"],
        json!({"action":"submit","values":{}}),
    );
    let (_, next) = open_review(&gw);
    let seen = next.seen.lock().clone();
    assert_eq!(seen[0]["submission_id"], sent["submission"]["id"]);
}

#[test]
fn a_send_waits_for_the_next_owner() {
    let desk = Arc::new(Desk::default());
    let first = desk.gateway();
    let id = open_review(&first).0["view_id"].clone();
    let restarted = desk.gateway();
    let draft = json!({"action":"draft","node_id":"general","body":"Why?"});
    assert_eq!(in_session(&restarted, &id, draft)["is_accepted"], true);
    let sent = in_session(&restarted, &id, json!({"action":"submit","values":{}}));
    let receipt = &sent["submission"];
    assert_eq!(receipt["status"], "accepted");
    let press = json!({"action":"shortcut","key":"r"});
    assert_eq!(in_session(&restarted, &id, press)["reason"], "disconnected");

    let (opened, binding) = open_review(&restarted);
    assert_eq!(opened["view_id"], id);
    assert_eq!(opened["view"]["nodes"][2]["messages"][0]["body"], "Why?");
    let seen = binding.seen.lock().clone();
    assert_eq!(seen.len(), 1);
    assert_eq!(
        (&seen[0]["submission_id"], &seen[0]["comments"]),
        (&receipt["id"], &receipt["comments"])
    );
    assert!(seen[0]["seq"].as_u64() > opened["events_cursor"].as_u64());
}

#[test]
fn an_app_of_a_program_keeps_what_people_wrote() {
    let gw = setup();
    let lease = lease(&gw);
    let nodes = json!([{"id":"general","type":"thread","messages":[]}]);
    let open = || {
        let app = json!({"title":"App","key":"notes","nodes":nodes});
        call(&gw, "POST", "/v1/views/live", &lease, app, 201)
    };
    let route = format!(
        "/v1/views/live/{}/actions",
        open()["view_id"].as_str().unwrap()
    );
    let draft = json!({"action":"draft","node_id":"general","body":"Why?"});
    call(&gw, "POST", &route, "", draft, 200);
    assert_eq!(open()["view"]["nodes"][0]["draft"], "Why?");
}

#[test]
fn a_send_of_an_app_of_the_agent_becomes_a_message() {
    let desk = Arc::new(Desk::default());
    let gw = desk.gateway();
    let nodes = json!([
        {"id":"change","type":"diff","patch":"--- a/a.rs\n+++ b/a.rs\n@@ -1 +1 @@\n-old\n+new\n"},
        {"id":"note","type":"plaintext","label":"Note"}
    ]);
    let view = json!({"title":"Review","placement":"attachment","nodes":nodes});
    let opened = ready(gw.views().guest_app_open(&gw, SID, "peer-1", view)).unwrap();
    let id = &json!(opened.view_id);
    let send = |note: &str| {
        let draft =
            json!({"action":"draft","node_id":"change","anchor":line(),"body":"Rename it."});
        in_session(&gw, id, draft);
        in_session(&gw, id, json!({"action":"submit","values":{"note":note}}))["submission"].clone()
    };
    let receipt = send("Soon");
    let message = desk.message();
    assert_eq!(
        message.request,
        "Sent from the app Review:\n- a.rs:1: Rename it.\n- Note: Soon"
    );
    let key = format!(
        "app-send:{}:{}",
        id.as_str().unwrap(),
        receipt["id"].as_str().unwrap()
    );
    assert_eq!(message.idempotency_key, Some(key));
    let stored = |at: usize| listed(&gw, "")["submissions"][at].clone();
    assert_eq!(stored(0)["status"], "delivered");

    send("refuse");
    assert_eq!(
        (&stored(1)["status"], &stored(1)["note"]),
        (&json!("failed"), &json!("Busy."))
    );
}
