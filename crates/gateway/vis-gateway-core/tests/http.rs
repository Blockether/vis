use serde_json::{Value, json};
use std::{fs, sync::Arc};
use vis_contract::{Method, extensions::StateEntry, routes::ROUTES};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, QueryKey, Request, Response, handler_for,
    ports::Readiness,
    services::{ApiFuture, Services},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
    turns::{State, StateAnswer, Turns},
};

const VERSION: &str = "26";
const TOKEN: &str = "sekret";

fn fixture(config: Config, readiness: Readiness) -> (Gateway, Arc<ManualClock>) {
    let clock = Arc::new(ManualClock::new(1_000));
    let gateway = Gateway::new(
        config,
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        readiness,
    );
    (gateway, clock)
}

fn open() -> (Gateway, Arc<ManualClock>) {
    fixture(
        Config {
            token: TOKEN.into(),
            version: Some("dev".into()),
            ..Config::default()
        },
        Readiness::Ready,
    )
}

fn call(method: &str, path: &str) -> Request {
    header(Request::new(method, path), "X-Vis-Protocol", VERSION)
}

fn header(mut request: Request, name: &str, value: &str) -> Request {
    request.headers.insert_named(name, value.to_owned());
    request
}

fn data(response: &Response) -> Value {
    let Body::Bytes(bytes) = &response.body else {
        panic!("expected a body")
    };
    serde_json::from_slice(bytes).expect("JSON answer")
}

fn schema_registry() -> jsonschema::Registry<'static> {
    let schema = vis_testkit::current_workspace()
        .unwrap()
        .join("contract/schema");
    let mut registry = jsonschema::Registry::new();
    for file in fs::read_dir(schema).unwrap() {
        let file = file.unwrap().path();
        if file.extension().is_none_or(|ext| ext != "json") {
            continue;
        }
        let schema: Value = serde_json::from_slice(&fs::read(file).unwrap()).unwrap();
        let id = schema["$id"].as_str().unwrap().to_owned();
        registry = registry.add(id, schema).unwrap();
    }
    registry.prepare().unwrap()
}

fn validate(definition: &str, body: &Value, registry: &jsonschema::Registry<'_>) {
    let definition = if definition.contains(".json") {
        format!("https://vis.blockether.com/schema/{definition}")
    } else {
        format!("https://vis.blockether.com/schema/gateway.json#/$defs/{definition}")
    };
    let schema =
        json!({"$schema": "https://json-schema.org/draft/2020-12/schema", "$ref": definition});
    let validator = jsonschema::options()
        .with_registry(registry)
        .build(&schema)
        .unwrap();
    let errors = validator
        .iter_errors(body)
        .map(|err| err.to_string())
        .collect::<Vec<_>>();
    assert!(errors.is_empty(), "{definition}: {errors:?}");
}

#[test]
fn review_reaches_the_session_lookup() {
    let (gateway, _) = open();
    let path = "/v1/sessions/invalid-id/review";
    let response = ready(gateway.handle(call("POST", path)));
    assert_eq!(response.status, 404);
    assert_eq!(data(&response)["error"]["type"], "session-not-found");
}

#[test]
fn a_missing_turn_is_not_found() {
    let (gateway, _) = open();
    let path = "/v1/sessions/00000000-0000-4000-8000-000000000033/turns/unknown";
    let response = ready(gateway.handle(call("GET", path)));
    assert_eq!(response.status, 404);
    assert_eq!(data(&response)["error"]["type"], "turn-not-found");
}

#[test]
fn lifecycle_handler_answers_match_their_contracts() {
    let (gateway, _) = open();
    let registry = schema_registry();
    for (method, pattern) in [
        (Method::Get, "/healthz"),
        (Method::Get, "/readyz"),
        (Method::Get, "/v1/admin/status"),
        (Method::Post, "/v1/admin/drain"),
        (Method::Get, "/v1/capabilities"),
        (Method::Post, "/v1/clients"),
        (Method::Delete, "/v1/clients/:cid"),
        (Method::Get, "/openapi.json"),
    ] {
        let route = ROUTES
            .iter()
            .find(|r| r.method == method && r.path == pattern)
            .unwrap();
        assert!(handler_for(route).is_some());
        let path = route.path.replace(":cid", "gone");
        let mut request = call(route.method.as_str(), &path);
        if pattern == "/v1/clients" {
            request = request.with_body(br#"{"kind":"tui-client"}"#.to_vec());
        }
        let response = ready(gateway.handle(request));
        assert_eq!(response.status, 200, "{} {path}", route.method.as_str());
        validate(route.response_schema.unwrap(), &data(&response), &registry);
    }
    let drain = |body: &[u8]| {
        ready(gateway.handle(call("POST", "/v1/admin/drain").with_body(body.to_vec())))
    };
    assert_eq!(
        data(&drain(b"{}")),
        json!({"parked": 0, "forced": 0, "running": 0})
    );
    for invalid in [
        r#"{"timeout_ms":-1}"#,
        r#"{"timeout_ms":0.5}"#,
        r#"{"grace_ms":3600001}"#,
        r#"{"grace_ms":"0"}"#,
    ] {
        let response = drain(invalid.as_bytes());
        assert_eq!(response.status, 400);
        validate("error_response", &data(&response), &registry);
    }
    let refused = ready(gateway.handle(Request::new("GET", "/v1/admin/status")));
    assert_eq!(refused.status, 426);
    let body = data(&refused);
    assert_eq!(body["error"]["title"], "Missing or invalid Vis protocol");
    let message = body["error"]["message"].as_str().unwrap();
    assert!(message.contains("X-Vis-Protocol"));
    assert!(message.contains("session"));
    assert!(!message.contains("Update this client"));
    validate("incompatible_protocol", &data(&refused), &registry);
}

#[test]
fn capabilities_match_pinned_feature_negotiation() {
    let (gateway, _) = open();
    let caps = data(&ready(
        gateway.handle(Request::new("GET", "/v1/capabilities")),
    ));
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/gateway-answers.json"
    ))
    .unwrap();
    let known = &fixture["answers"]["GET /v1/capabilities"];
    assert_eq!(caps["compatibility"], known["compatibility"]);
    assert_eq!(caps["owner_turn_wait"], known["owner_turn_wait"]);
    assert_eq!(
        caps["features"]["attachments"],
        known["features"]["attachments"]
    );
    assert_eq!(caps["features"]["voice"]["enabled"], false);
    assert_eq!(caps["features"]["speech"]["is_enabled"], false);
    for kind in ["voice", "speech"] {
        for field in ["transport", "progress_event", "phases"] {
            assert_eq!(
                caps["features"][kind][field],
                known["features"][kind][field]
            );
        }
        assert_eq!(caps["features"][kind]["model"]["status"], "unavailable");
        assert_eq!(caps["features"][kind]["engines"], json!([]));
        assert_eq!(caps["features"][kind]["selected"], Value::Null);
    }
}

#[test]
fn sdk_exchanges_use_only_catalog_routes() {
    // A runtime replays these exchanges and refuses a route that the SDK catalog does not name.
    let read = |path: &str| -> Value {
        let root = vis_testkit::current_workspace().unwrap().join("contract");
        serde_json::from_str(&fs::read_to_string(root.join(path)).unwrap()).unwrap()
    };
    let catalog = &read("schema/sdk.json")["x-vis-sdk"];
    let mut routes: Vec<&str> = vec!["GET /healthz"];
    for operation in catalog["operations"].as_array().unwrap() {
        for key in ["route", "script_session_route"] {
            routes.extend(operation[key].as_str());
        }
        let related = operation["related_routes"].as_array().into_iter().flatten();
        routes.extend(related.filter_map(Value::as_str));
    }
    let low = catalog["low_level_routes"].as_array().unwrap();
    routes.extend(low.iter().filter_map(Value::as_str));
    let exchanges = read("fixtures/sdk-exchanges.json");
    let missing: Vec<_> = exchanges["exchanges"]
        .as_object()
        .unwrap()
        .keys()
        .filter(|route| !routes.contains(&route.as_str()))
        .collect();
    assert!(missing.is_empty(), "not in the SDK catalog: {missing:?}");
}

#[test]
fn openapi_operations_and_validator() {
    let (gateway, _) = open();
    let first = ready(gateway.handle(Request::new("GET", "/openapi.json")));
    let document = data(&first);
    assert_eq!(document["openapi"], "3.1.1");
    assert_eq!(
        document["paths"]["/v1/clients/{cid}"]["delete"]["operationId"],
        "delete_v1_clients_cid"
    );
    assert_eq!(
        document["paths"]["/v1/admin/status"]["get"]["responses"]["426"]["$ref"],
        "#/components/responses/incompatible_protocol"
    );
    assert_eq!(document["paths"]["/healthz"]["get"]["security"], json!([]));
    assert!(
        document["paths"]["/healthz"]["get"]["responses"]
            .get("426")
            .is_none()
    );
    for route in ROUTES {
        let path = route
            .path
            .split('/')
            .map(|s| {
                s.strip_prefix([':', '*'])
                    .map_or_else(|| s.into(), |name| format!("{{{name}}}"))
            })
            .collect::<Vec<_>>()
            .join("/");
        let method = route.method.as_str().to_lowercase();
        assert!(
            document["paths"][&path][&method].is_object(),
            "{method} {path}"
        );
    }
    let attach = &document["paths"]["/v1/attach/{stream_id}"]["post"];
    assert!(attach["responses"]["413"].is_object());
    fn refs(root: &Value, node: &Value) {
        match node {
            Value::Object(object) => {
                if let Some(reference) = object.get("$ref").and_then(Value::as_str) {
                    assert!(
                        root.pointer(reference.strip_prefix('#').unwrap()).is_some(),
                        "{reference}"
                    );
                }
                object.values().for_each(|node| refs(root, node));
            }
            Value::Array(values) => values.iter().for_each(|node| refs(root, node)),
            _ => (),
        }
    }
    refs(&document, &document);
    let etag = first.headers.get(Header::Etag).unwrap();
    let Body::Bytes(bytes) = first.body else {
        unreachable!()
    };
    assert_eq!(etag, vis_codec::etag::strong_etag(&bytes));
    let compressed = ready(gateway.handle(header(
        Request::new("GET", "/openapi.json"),
        "Accept-Encoding",
        "gzip",
    )));
    assert_eq!(compressed.headers.get(Header::Etag), Some(etag));
    assert_eq!(
        compressed.headers.get(Header::ContentEncoding),
        Some("gzip")
    );
    assert_eq!(
        compressed.headers.get(Header::Vary),
        Some("Accept-Encoding, Origin")
    );
    let Body::Bytes(zipped) = compressed.body else {
        unreachable!()
    };
    assert!(zipped.len() < bytes.len() / 4);
    for (header_value, expected) in [
        (etag.to_owned(), 304),
        (format!("W/{etag}"), 200),
        ("*".to_owned(), 200),
    ] {
        let response = ready(gateway.handle(header(
            Request::new("GET", "/openapi.json"),
            "If-None-Match",
            &header_value,
        )));
        assert_eq!(response.status, expected);
        assert_eq!(response.headers.get(Header::CacheControl), Some("no-cache"));
        assert_eq!(response.headers.get(Header::Etag), Some(etag));
        if expected == 304 {
            assert!(matches!(response.body, Body::Empty));
        }
    }
}

#[test]
fn a_refused_request_does_not_read_its_body() {
    let (gateway, _) = fixture(
        Config {
            token: TOKEN.into(),
            force_token: true,
            ..Config::default()
        },
        Readiness::Ready,
    );
    for (request, status) in [
        (Request::new("OPTIONS", "/v1/clients"), 204),
        (Request::new("POST", "/v1/clients"), 426),
        (call("POST", "/v1/clients"), 401),
        (
            header(call("POST", "/v1/clients"), "content-encoding", "br"),
            415,
        ),
        (Request::new("GET", "/healthz"), 200),
    ] {
        let response = ready(gateway.handle(request.with_body_reader(Box::pin(async {
            panic!("the gate must not read the body")
        }))));
        assert_eq!(response.status, status);
    }
}

#[test]
fn auth_and_cors_run_in_order() {
    let (gateway, _) = fixture(
        Config {
            token: TOKEN.into(),
            host: "localhost".into(),
            ..Config::default()
        },
        Readiness::Ready,
    );
    let origin = "https://app.example.test";
    let options = header(
        header(
            Request::new("OPTIONS", "/v1/admin/status"),
            "Origin",
            origin,
        ),
        "Access-Control-Request-Headers",
        "authorization,content-type",
    );
    let response = ready(gateway.handle(header(options, "Content-Encoding", "br")));
    assert_eq!(response.status, 204);
    assert_eq!(
        response.headers.get(Header::AllowHeaders),
        Some("authorization,content-type")
    );
    assert_eq!(response.headers.get(Header::AllowCredentials), Some("true"));
    assert_eq!(response.headers.get(Header::AcceptEncoding), None);
    assert_eq!(response.headers.get(Header::Vary), Some("Origin"));
    let no_protocol = ready(gateway.handle(Request::new("GET", "/v1/admin/status")));
    assert_eq!(no_protocol.status, 426);
    assert_eq!(
        no_protocol.headers.get(Header::Vary),
        Some("Accept-Encoding, Origin")
    );
    let response = ready(gateway.handle(header(call("GET", "/v1/admin/status"), "Origin", origin)));
    assert_eq!(response.status, 401);
    assert_eq!(response.headers.get(Header::AllowOrigin), Some(origin));
    assert_eq!(
        response.headers.get(Header::ExposeHeaders),
        Some("ETag, Accept-Encoding")
    );
    assert_eq!(response.headers.get(Header::MaxAge), Some("600"));
    for (name, value) in [
        ("Authorization", "Bearer sekret"),
        ("X-Vis-Gateway-Secret", " sekret "),
    ] {
        assert_eq!(
            ready(gateway.handle(header(call("GET", "/v1/admin/status"), name, value))).status,
            200
        );
    }
    assert_eq!(
        ready(gateway.handle(header(
            call("GET", "/v1/admin/status"),
            "Authorization",
            "bearer sekret"
        )))
        .status,
        401
    );
    assert_eq!(
        ready(gateway.handle(Request::new("GET", "/readyz"))).status,
        401
    );
    let response = ready(gateway.handle(header(
        Request::new("GET", "/healthz"),
        "Authorization",
        "Bearer sekret",
    )));
    assert_eq!(response.status, 200);
    assert_eq!(data(&response)["secret_match"], false);
    assert_eq!(response.headers.get(Header::AllowOrigin), Some("*"));
    assert_eq!(response.headers.get(Header::AllowCredentials), None);
    let response = ready(gateway.handle(header(
        Request::new("GET", "/healthz"),
        "X-Vis-Gateway-Secret",
        TOKEN,
    )));
    assert_eq!(data(&response)["secret_match"], true);
    assert_eq!(
        ready(gateway.handle(Request::new("GET", "/openapi.json"))).status,
        200
    );
    // A public redemption reaches the handler even before it has a launch code.
    let response = ready(gateway.handle(
        Request::new("POST", "/v1/web/launches/redeem").with_body(br#"{"code":"none"}"#.to_vec()),
    ));
    assert_eq!(response.status, 404);
    assert_eq!(data(&response)["error"]["type"], "launch-not-found");
    for request in [
        Request::new("POST", "/v1/capabilities"),
        call("PUT", "/v1/web/brand"),
    ] {
        assert_eq!(ready(gateway.handle(request)).status, 401);
    }
}

#[test]
fn a_health_answer_without_the_token_tells_only_who_the_gateway_is() {
    let config = |force_token| Config {
        token: TOKEN.into(),
        force_token,
        pid: Some(4711),
        db: Some("/home/person/vis.mdb".into()),
        machine_name: Some("Fixture".into()),
        ..Config::default()
    };
    let probe = |gateway: &Gateway, path: &str, headers: &[(&str, &str)]| {
        let request = Request::new("GET", path);
        let add = |request, (name, value): &(&str, &str)| header(request, name, value);
        ready(gateway.handle(headers.iter().fold(request, add)))
    };
    let bearer = ("Authorization", "Bearer sekret");
    let secret = ("X-Vis-Gateway-Secret", TOKEN);
    let person = ("Authorization", "Vis-Identity someone");
    let (closed, _) = fixture(config(true), Readiness::Ready);
    for headers in [
        &[][..],
        &[("Authorization", "Bearer wrong")],
        &[("X-Vis-Gateway-Secret", "wrong")],
        &[person],
    ] {
        let answer = data(&probe(&closed, "/healthz", headers));
        let expected = json!({"status":"ok", "id":answer["id"], "machine_name":"Fixture",
            "protocol":closed.protocol(), "require_token":true, "secret_match":false});
        assert_eq!(answer, expected, "{headers:?}");
        vis_testkit::assert_schema("gateway", "public_health", &answer);
        assert_eq!(
            probe(&closed, "/readyz", headers).status,
            401,
            "{headers:?}"
        );
    }
    // A gateway that asks for no token still does not take a person for its owner.
    let (open, _) = fixture(config(false), Readiness::Ready);
    let answer = data(&probe(&open, "/healthz", &[person]));
    assert_eq!(answer.get("db"), None, "{answer}");
    for (gateway, headers) in [
        (&closed, &[bearer][..]),
        (&closed, &[secret]),
        (&closed, &[bearer, secret]),
        (&open, &[]),
    ] {
        for path in ["/healthz", "/readyz"] {
            let answer = data(&probe(gateway, path, headers));
            assert_eq!(answer["pid"], 4711, "{path} {headers:?}");
            assert_eq!(answer["db"], "/home/person/vis.mdb", "{path} {headers:?}");
            assert_eq!(answer["running_turns"], 0, "{path} {headers:?}");
            assert_eq!(answer["secret_match"], headers.contains(&secret));
            vis_testkit::assert_schema("gateway", "gateway_status", &answer);
        }
    }
}

#[test]
fn protocol_verdict_reports_both_versions_and_release_order() {
    let (gateway, _) = fixture(
        Config {
            version: Some("0.1.10".into()),
            ..Config::default()
        },
        Readiness::Ready,
    );
    let protocol = gateway.protocol();
    assert_eq!(
        [protocol.protocol, protocol.min_client, protocol.min_gateway],
        [26; 3]
    );
    for (protocol, minimum, reason, upgrade, status) in [
        ("", "26", "unknown", Some("client"), 426),
        ("25", "99", "client-too-old", Some("client"), 426),
        ("27", "", "gateway-too-old", Some("gateway"), 426),
        ("26", " 26 ", "ok", None, 200),
    ] {
        let mut request = Request::new("GET", "/v1/admin/status");
        for (k, v) in [
            ("x-vis-protocol", protocol),
            ("x-vis-min-gateway-protocol", minimum),
            ("x-vis-client-version", "0.1.9-rc1"),
            ("x-vis-client", "TUI"),
        ] {
            request.headers.insert_named(k, v);
        }
        let verdict = gateway.verdict(&request);
        assert_eq!(json!(verdict.reason), reason);
        assert_eq!(json!(verdict.upgrade), json!(upgrade));
        assert_eq!(json!(verdict.behind), "client");
        let response = ready(gateway.handle(request));
        assert_eq!(response.status, status);
        if status == 426 {
            let error = data(&response);
            assert_eq!(error["error"]["is_public"], true);
            assert_eq!(error["error"]["type"], "incompatible_protocol");
            assert!(error["error"]["message"].as_str().unwrap().contains("TUI"));
            assert_eq!(error["compatibility"]["behind"], "client");
        }
    }
}

fn register(gateway: &Gateway, body: &[u8], auth: bool) -> Response {
    let mut request = call("POST", "/v1/clients").with_body(body.to_vec());
    if auth {
        request.headers.insert(Header::GatewaySecret, TOKEN);
    }
    ready(gateway.handle(request))
}

#[test]
fn readiness_precedes_router_but_allows_lifecycle() {
    let (gateway, _) = fixture(Config::default(), Readiness::Starting);
    assert_eq!(
        ready(gateway.handle(Request::new("GET", "/healthz"))).status,
        200
    );
    let response = ready(gateway.handle(Request::new("GET", "/readyz")));
    assert_eq!(response.status, 503);
    assert_eq!(data(&response)["error"]["type"], "gateway-starting");
    let response =
        ready(gateway.handle(header(call("GET", "/no-route"), "X-Vis-Client-Id", "old")));
    assert_eq!(response.status, 503);
    assert_eq!(data(&response)["error"]["type"], "store-starting");
    assert_eq!(response.headers.get(Header::LeaseUnknown), Some("old"));
    assert!(
        data(&ready(gateway.handle(call("GET", "/v1/admin/status"))))
            .get("extensions")
            .is_none()
    );
    let lease = data(&register(&gateway, br#"{"kind":"tui-client"}"#, false));
    assert!(lease.get("extensions").is_none());
    let path = format!("/v1/clients/{}", lease["client_id"].as_str().unwrap());
    assert_eq!(ready(gateway.handle(call("DELETE", &path))).status, 200);
    gateway.set_readiness(Readiness::Ready);
    assert_eq!(
        ready(gateway.handle(Request::new("GET", "/readyz"))).status,
        200
    );
}

#[test]
fn authenticated_stop_does_not_wait_for_the_store() {
    let (gateway, _) = fixture(
        Config {
            token: TOKEN.into(),
            force_token: true,
            ..Config::default()
        },
        Readiness::Starting,
    );
    let stop = || call("POST", "/v1/admin/stop");
    assert_eq!(ready(gateway.handle(stop())).status, 401);
    let response = ready(gateway.handle(header(stop(), "Authorization", "Bearer sekret")));
    assert_eq!(response.status, 200);
    assert_eq!(data(&response)["stopping"], true);
}

#[test]
fn named_leases_need_exact_auth_even_when_loopback_is_open() {
    let (gateway, _) = open();
    for body in [
        br#"{"name":".bad"}"#.as_slice(),
        br#"{"name":42}"#,
        br#"{"name":""}"#,
    ] {
        assert_eq!(register(&gateway, body, false).status, 400);
    }
    let body = br#"{"name":"sdk-1._"}"#;
    assert_eq!(register(&gateway, body, false).status, 403);
    assert_eq!(register(&gateway, body, true).status, 200);
    assert_eq!(
        ready(
            gateway.handle(
                call("POST", "/v1/clients")
                    .owned_stdio()
                    .with_body(body.to_vec())
            )
        )
        .status,
        200
    );
}

#[test]
fn leases_reap_only_after_timeout_and_never_resurrect() {
    let (gateway, clock) = open();
    let lease = data(&register(&gateway, b"{}", false));
    let id = lease["client_id"].as_str().unwrap();
    let touch = || {
        ready(gateway.handle(header(
            call("GET", "/v1/capabilities"),
            "X-Vis-Client-Id",
            id,
        )))
    };
    let remote = || gateway.reap_leases(&|_| true);
    clock.advance(5_001);
    assert_eq!(touch().headers.get(Header::LeaseUnknown), None);
    clock.advance(5_000);
    touch(); // At exactly the interval the gateway does not write.
    clock.advance(115_000);
    clock.set_wall(u64::MAX); // A wall clock jump ends no lease.
    assert!(remote().is_empty());
    clock.advance_monotonic(1);
    touch(); // Expired, but not yet removed. The request cannot renew it.
    assert_eq!(remote(), [id]);
    assert_eq!(touch().headers.get(Header::LeaseUnknown), Some(id));
    assert_eq!(data(&touch())["version"], 1);
}

#[test]
fn conflicting_credentials_do_not_refresh_a_lease() {
    let (gateway, clock) = open();
    let id = data(&register(&gateway, b"{}", true))["client_id"]
        .as_str()
        .unwrap()
        .to_owned();
    let request = |bearer: &str, secret: &str| {
        let mut req = call("GET", "/v1/admin/status");
        req.headers
            .insert(Header::Authorization, format!("Bearer {bearer}"));
        req.headers.insert(Header::GatewaySecret, secret.to_owned());
        req.headers.insert(Header::ClientId, id.clone());
        req.headers.insert_named("x-vis-owner", "owner");
        req.headers.insert_named("x-vis-role", "admin");
        ready(gateway.handle(req))
    };
    assert_eq!(request(TOKEN, TOKEN).status, 200);
    clock.advance(5001);
    for (bearer, secret) in [(TOKEN, "other"), ("other", TOKEN), ("other", "other")] {
        let response = request(bearer, secret);
        assert_eq!(response.status, 401);
        assert_eq!(response.headers.get(Header::LeaseUnknown), None);
    }
    for (name, value) in [
        ("authorization", "Bearer sekret, Bearer other"),
        ("x-vis-gateway-secret", "sekret, other"),
    ] {
        let req = header(call("GET", "/v1/events"), name, value);
        let response = ready(gateway.handle(header(req, "x-vis-client-id", &id)));
        assert_eq!(response.status, 401);
    }
    let req = header(call("GET", "/v1/events"), "x-vis-client-id", "one, two");
    assert_eq!(ready(gateway.handle(req)).status, 401);
    clock.advance(115_000);
    assert_eq!(gateway.reap_leases(&|_| true), [id]);
}

#[test]
fn protocol_and_auth_refusals_do_not_touch_leases() {
    let (gateway, clock) = fixture(
        Config {
            token: TOKEN.into(),
            force_token: true,
            ..Config::default()
        },
        Readiness::Ready,
    );
    let lease = data(&register(&gateway, b"{}", true));
    let id = lease["client_id"].as_str().unwrap();
    clock.advance(5001);
    for (request, status) in [
        (Request::new("GET", "/v1/admin/status"), 426),
        (call("GET", "/v1/admin/status"), 401),
    ] {
        let response = ready(gateway.handle(header(request, "x-vis-client-id", id)));
        assert_eq!(response.status, status);
        assert_eq!(response.headers.get(Header::LeaseUnknown), None);
    }
    clock.advance(115_000);
    assert_eq!(gateway.reap_leases(&|_| true), [id]);
}

#[test]
fn managed_idle_requires_readiness_and_either_age_or_a_released_lease() {
    let (fresh, clock) = fixture(
        Config {
            managed: true,
            ..Config::default()
        },
        Readiness::Starting,
    );
    clock.advance(30_000);
    assert!(!fresh.managed_idle());
    fresh.set_readiness(Readiness::Ready);
    assert!(fresh.managed_idle());

    let (used, _) = fixture(
        Config {
            managed: true,
            ..Config::default()
        },
        Readiness::Ready,
    );
    assert!(!used.managed_idle());
    let lease = data(&register(&used, b"{}", false));
    assert!(!used.managed_idle());
    let path = format!("/v1/clients/{}", lease["client_id"].as_str().unwrap());
    let response = ready(used.handle(call("DELETE", &path)));
    assert_eq!(data(&response)["status"]["client_releases_total"], 1);
    assert!(used.managed_idle());

    let (foreground, clock) = open();
    clock.advance(30_000);
    assert!(!foreground.managed_idle());
}

#[test]
fn ended_leases_release_host_and_store_resources_once() {
    use vis_codec::lock::Lock;
    use vis_gateway_core::{
        ports::BoxFuture,
        services::{Services, SessionHost},
        store::Store,
    };

    #[derive(Default)]
    struct Cleanup(Lock<Vec<(&'static str, String)>>);
    impl Store for Cleanup {
        fn release_leases(&self, ids: Vec<String>) -> BoxFuture<'_, ()> {
            Box::pin(async move {
                self.0
                    .lock()
                    .extend(ids.into_iter().map(|id| ("store", id)));
            })
        }
    }
    impl SessionHost for Cleanup {
        fn release_leases(&self, ids: Vec<String>) -> BoxFuture<'_, ()> {
            Box::pin(async move {
                self.0.lock().extend(ids.into_iter().map(|id| ("host", id)));
            })
        }
    }

    let cleanup = Arc::new(Cleanup::default());
    let gateway = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: cleanup.clone(),
            sessions: cleanup.clone(),
            ..Services::default()
        },
    );
    let add = || {
        data(&register(&gateway, br#"{"pid":10}"#, false))["client_id"]
            .as_str()
            .unwrap()
            .to_owned()
    };
    let replaced = add();
    let removed = add();
    let path = format!("/v1/clients/{removed}");
    for _ in 0..2 {
        assert_eq!(ready(gateway.handle(call("DELETE", &path))).status, 200);
    }
    let reaped = add();
    for _ in 0..2 {
        let ids = gateway.reap_leases(&|_| false);
        ready(gateway.release_lease_resources(ids));
    }
    assert_eq!(
        *cleanup.0.lock(),
        [replaced, removed, reaped]
            .into_iter()
            .flat_map(|id| [("store", id.clone()), ("host", id)])
            .collect::<Vec<_>>(),
    );
}

#[test]
fn registering_a_pid_upserts_its_single_process_lease() {
    let (gateway, clock) = open();
    let a = data(&register(
        &gateway,
        br#"{"pid":10,"kind":"tui-client"}"#,
        false,
    ));
    let b = data(&register(
        &gateway,
        br#"{"pid":10,"kind":"tui-client"}"#,
        false,
    ));
    assert_ne!(a["client_id"], b["client_id"]);
    assert_eq!(b["status"]["client_leases"], 1);
    assert_eq!(b["status"]["client_registrations_total"], 2);
    assert_eq!(b["status"]["client_replacements_total"], 1);
    clock.advance(240_000);
    assert!(gateway.reap_leases(&|pid| pid == 10).is_empty());
    assert_eq!(
        gateway.reap_leases(&|_| false),
        [b["client_id"].as_str().unwrap()]
    );
    let res = data(&ready(gateway.handle(call(
        "DELETE",
        &format!("/v1/clients/{}", b["client_id"].as_str().unwrap()),
    ))));
    assert_eq!(res["released"], true);
    assert_eq!(res["status"]["client_releases_total"], 0);
    assert_eq!(res["status"]["client_leases_reaped_total"], 1);
}

#[test]
fn query_and_router_keep_the_wire_rules() {
    let (gateway, _) = open();
    let request = call(
        "GET",
        "/v1/sessions///?limit=%2D2&id=a&id=+&offset=no&after=1&after=2&q=caf%C3%A9",
    );
    let number = |key| {
        request
            .query_number::<i64>(key)
            .map_err(|error| error.message().to_owned())
    };
    assert_eq!(number(QueryKey::Limit), Ok(Some(-2)));
    assert_eq!(number(QueryKey::Line), Ok(None));
    assert_eq!(
        number(QueryKey::Offset),
        Err("offset must be a whole number.".into())
    );
    assert!(number(QueryKey::After).is_err());
    assert_eq!(request.query_str(QueryKey::Id), None);
    assert_eq!(request.query_str(QueryKey::Q).as_deref(), Some("café"));
    let response = ready(gateway.handle(request));
    assert_eq!(response.status, 301);
    assert_eq!(
        response.headers.get(Header::Location),
        Some("/v1/sessions?limit=%2D2&id=a&id=+&offset=no&after=1&after=2&q=caf%C3%A9")
    );
    assert_eq!(
        ready(gateway.handle(call("POST", "/v1/clients/"))).status,
        308
    );
    for (method, path, status, code) in [
        (Method::Get, "/v1/automations", 503, "store-unavailable"),
        (Method::Get, "/nope", 404, "not-found"),
        (Method::Delete, "/healthz", 405, "method-not-allowed"),
    ] {
        let response = ready(gateway.handle(call(method.as_str(), path)));
        assert_eq!(response.status, status);
        let error = data(&response);
        assert_eq!(error["error"]["type"], code);
        assert!(error["error"].get("is_public").is_none());
    }
}

#[test]
fn settings_batch_is_atomic_and_uses_a_checked_revision() {
    let (gateway, _) = open();
    let send = |method, path, body| {
        let res =
            ready(gateway.handle(call(method, path).with_body(serde_json::to_vec(&body).unwrap())));
        (res.status, data(&res))
    };
    let (code, before) = send("GET", "/v1/settings", Value::Null);
    assert_eq!(code, 200);
    validate("settings", &before, &schema_registry());
    let edits = |second: Value| {
        json!({"scope":"global", "revision": before["revision"], "changes":[
            {"id":"sounds", "action":"value", "value":true}, second
        ]})
    };
    let invalid =
        edits(json!({"id":"machine_name", "action":"value", "value":"Not\u{007f} valid"}));
    let (code, error) = send("PATCH", "/v1/settings", invalid);
    assert_eq!(code, 400, "{error}");
    let (_, after_error) = send("GET", "/v1/settings", Value::Null);
    assert_eq!(after_error["revision"], before["revision"]);
    let valid = edits(json!({"id":"machine_name", "action":"value", "value":" Fixture "}));
    let (code, updated) = send("PATCH", "/v1/settings", valid.clone());
    assert_eq!(code, 200, "{updated}");
    assert_ne!(updated["revision"], before["revision"]);
    let (_, batch) = send("GET", "/v1/settings?ids=sounds", Value::Null);
    let sound = &batch["items"]["sounds"]["setting"];
    assert_eq!(sound["enabled"], true);
    assert_eq!(sound["own_value"], true);
    let (code, error) = send("PATCH", "/v1/settings", valid);
    assert_eq!(code, 409, "{error}");
    let (_, status) = send("GET", "/healthz", Value::Null);
    assert_eq!(status["machine_name"], "Fixture");
    let (code, inherited) = send(
        "POST",
        "/v1/settings",
        json!({"id":"sounds", "action":"inherit"}),
    );
    assert_eq!(code, 200, "{inherited}");
    assert_eq!(inherited["enabled"], false);
    assert_eq!(inherited["is_override"], false);
}

struct TicketStore;
const TICKET_SID: &str = "c1b2c3d4-1111-4222-8333-944455556666";
const TICKET_TID: &str = "a1b2c3d4-1111-4222-8333-944455556666";
impl vis_gateway_core::store::Store for TicketStore {
    fn turn_attachments(
        &self,
        sid: String,
        tid: String,
        id: Option<String>,
        _: bool,
    ) -> vis_gateway_core::store::StoreFuture<'_, Option<vis_gateway_core::store::TurnFiles>> {
        Box::pin(async move {
            Ok(
                (sid == TICKET_SID && tid == TICKET_TID && id.as_deref() == Some("a+b"))
                    .then(Default::default),
            )
        })
    }
    fn turn_attachment_bytes(
        &self,
        sid: String,
        tid: String,
        id: String,
    ) -> vis_gateway_core::store::StoreFuture<'_, Option<vis_gateway_core::store::ArtifactBytes>>
    {
        Box::pin(async move {
            Ok(
                (sid == TICKET_SID && tid == TICKET_TID && id == "a+b").then(|| {
                    vis_gateway_core::store::ArtifactBytes {
                        media_type: "audio/mpeg".into(),
                        bytes: b"ID3 pitch".to_vec(),
                    }
                }),
            )
        })
    }
}

#[test]
fn media_tickets_admit_only_the_signed_action_and_path() {
    let clock = Arc::new(ManualClock::new(1_000));
    let open = || {
        Gateway::with_services(
            Config {
                token: TOKEN.into(),
                force_token: true,
                ..Default::default()
            },
            Ports {
                clock: clock.clone(),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            vis_gateway_core::services::Services {
                store: Arc::new(TicketStore),
                ..Default::default()
            },
        )
    };
    let gateway = open();
    let path = format!("/v1/sessions/{TICKET_SID}/turns/{TICKET_TID}/attachments/a%2Bb");
    let link = ready(gateway.handle(header(
        call("GET", &format!("{path}/link")),
        "authorization",
        &format!("Bearer {TOKEN}"),
    )));
    assert_eq!(link.status, 200);
    let body = data(&link);
    validate("turn_attachment_link", &body, &schema_registry());
    let url = body["content_url"].as_str().unwrap();
    assert!(url.starts_with(&path));
    let valid = ready(open().handle(header(Request::new("GET", url), "range", "bytes=1-3")));
    assert_eq!(valid.status, 206);
    assert_eq!(valid.headers.get(Header::ContentRange), Some("bytes 1-3/9"));
    assert!(matches!(valid.body, Body::Bytes(bytes) if bytes == b"D3 "));
    let wrong = ready(gateway.handle(header(
        Request::new("GET", &url.replace("a%2Bb", "x")),
        "x-vis-client-id",
        "unknown",
    )));
    assert_eq!(wrong.headers.get(Header::LeaseUnknown), None);
    assert_eq!(data(&wrong)["error"]["type"], "invalid-ticket");
    let wrong = ready(gateway.handle(call("PUT", url)));
    assert_eq!(data(&wrong)["error"]["type"], "unauthorized");
    let wrong = ready(gateway.handle(Request::new(
        "GET",
        &format!("/v1/sessions/{TICKET_SID}/fs/file/content?path=%2Fa&expires=1000&ticket=no"),
    )));
    assert_eq!(data(&wrong)["error"]["type"], "invalid-ticket");
    clock.advance(12 * 60 * 60 * 1000 + 1);
    let expired = ready(gateway.handle(Request::new("GET", url)));
    assert_eq!(data(&expired)["error"]["type"], "ticket-expired");
}

#[test]
fn resources_without_live_owners_are_empty() {
    let (gateway, _) = open();
    let response = ready(gateway.handle(call("GET", "/v1/resources")));
    assert_eq!(response.status, 200);
    let body = data(&response);
    validate("running_processes", &body, &schema_registry());
    assert_eq!(body["processes"], json!([]));
    assert_eq!(body["partial"], true);
    assert_eq!(body["gateway"]["rss_bytes"], Value::Null);
    assert_eq!(response.headers.get(Header::CacheControl), Some("no-store"));
}

#[test]
fn metrics_count_registrations_and_negotiate_prometheus() {
    let (gateway, _) = open();
    let r = ready(
        gateway.handle(call("POST", "/v1/clients").with_body(br#"{"kind":"tui-client"}"#.to_vec())),
    );
    assert_eq!(r.status, 200);
    let r = ready(gateway.handle(header(
        call("GET", "/metrics"),
        "accept",
        "application/json",
    )));
    let metrics = data(&r);
    validate("gateway_metrics", &metrics, &schema_registry());
    assert_eq!(metrics["turn_concurrency_limit"], 50);
    assert_eq!(metrics["gateway_client_leases"], 1);
    assert_eq!(metrics["extension_scopes"], 0);
    assert_eq!(metrics["extension_workers"], 0);
    assert_eq!(metrics["extension_processes"], 0);
    assert_eq!(data(&r)["gateway_client_registrations_total"], 1);
    let r = ready(gateway.handle(call("GET", "/metrics")));
    assert_eq!(
        r.headers.get(Header::ContentType),
        Some("text/plain; version=0.0.4")
    );
    assert!(matches!(r.body, Body::Bytes(v) if {
        let text = String::from_utf8_lossy(&v);
        text.contains("\nvis_gateway_client_leases 1\n")
            && text.contains("\nvis_turn_concurrency_limit 50\n")
            && text.contains("\nvis_extension_workers 0\n")
            && text.contains("\nvis_extension_processes 0\n")
    }));
    let r = ready(gateway.handle(call("GET", "/v1/proxy")));
    let proxy = data(&r);
    validate("proxy", &proxy, &schema_registry());
    assert_eq!(
        proxy,
        json!({"is_enabled":false,"port":null,"allowed_domains":[],"denied_domains":[],"ports":[]})
    );
}

/// Answers an operation on the state with its own words.
/// Keeps what each request asked for.
#[derive(Default)]
struct StateLog(std::sync::Mutex<Vec<String>>);

impl Turns for StateLog {
    fn sdk_state(&self, owner: String, op: State) -> ApiFuture<'_, StateAnswer> {
        Box::pin(async move {
            self.0.lock().unwrap().push(format!("{owner} {op:?}"));
            Ok(match op {
                State::Get(_) => StateAnswer::Entry(StateEntry {
                    found: false,
                    value: None,
                }),
                State::Pop(_, default) => default.into(),
                _ => Value::Null.into(),
            })
        })
    }
}

#[test]
fn sdk_state_reads_only_the_bodies_of_the_schema() {
    let log = Arc::new(StateLog::default());
    let gateway = Gateway::with_services(
        Config {
            token: TOKEN.into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::new(1_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            turns: log.clone(),
            ..Services::default()
        },
    );
    let send = |method, path: &str, body: Option<Value>, client: Option<&str>| {
        let mut request = header(call(method, path), "authorization", "Bearer sekret");
        if let Some(client) = client {
            request = header(request, "x-vis-client-id", client);
        }
        if let Some(body) = body {
            request = request.with_body(body.to_string().into_bytes());
        }
        ready(gateway.handle(request))
    };
    let lease = send("POST", "/v1/clients", Some(json!({"name":"me"})), None);
    let id = data(&lease)["client_id"].as_str().unwrap().to_owned();
    let send = |method, path: &str, body| send(method, path, body, Some(&id));
    let entry = send("GET", "/v1/state/me/key", None);
    assert_eq!(data(&entry), json!({"found":false,"value":null}));
    let (set, clear) = ("/v1/state/me/key", "/v1/state/me/actions/clear");
    let (update, pop) = ("/v1/state/me/actions/update", "/v1/state/me/actions/pop");
    for (method, path, body, told) in [
        ("PUT", set, json!({"value":null}), r#"me Set("key", Null)"#),
        ("POST", clear, json!({}), "me Clear"),
        ("POST", update, json!({"values":{}}), "me Update({})"),
        ("POST", pop, json!({"key":"k"}), r#"me Pop("k", Null)"#),
        (
            "POST",
            pop,
            json!({"key":"k","default":true}),
            r#"me Pop("k", Bool(true))"#,
        ),
    ] {
        let value = body.get("default").cloned();
        let answer = send(method, path, Some(body));
        assert_eq!(data(&answer), json!({"value":value}));
        assert_eq!(log.0.lock().unwrap().last().unwrap(), told);
    }
    let object = "The body must be a JSON object.";
    for (method, path, body, fault) in [
        ("PUT", set, json!({}), "value is missing."),
        (
            "PUT",
            set,
            json!({"value":1,"other":2}),
            "other is not a known field.",
        ),
        ("PUT", set, json!([1]), object),
        (
            "POST",
            clear,
            json!({"key":"k"}),
            "key is not a known field.",
        ),
        (
            "POST",
            update,
            json!({"values":[]}),
            "values must be an object.",
        ),
        (
            "POST",
            pop,
            json!({"key":""}),
            "key must be a non-empty string",
        ),
        ("POST", pop, json!({"key":1}), "key must be a string."),
        ("POST", pop, json!(["k", null]), object),
    ] {
        let answer = send(method, path, Some(body));
        assert_eq!(answer.status, 400);
        let error = data(&answer);
        assert_eq!(error["error"]["message"], fault);
    }
}

#[test]
fn sdk_state_without_the_owner_has_a_public_refusal() {
    let (gateway, _) = open();
    let request = || {
        header(
            call("GET", "/v1/state/owner"),
            "authorization",
            "Bearer sekret",
        )
    };
    let lease = header(
        call("POST", "/v1/clients"),
        "authorization",
        "Bearer sekret",
    )
    .with_body(br#"{"name":"other"}"#.to_vec());
    let registered = ready(gateway.handle(lease));
    assert_eq!(registered.status, 200);
    let id = data(&registered)["client_id"].as_str().unwrap().to_owned();
    let registry = schema_registry();
    for (req, message) in [
        (request(), "A live named SDK client lease is required"),
        (
            header(request(), "x-vis-client-id", &id),
            "The SDK caller does not have permission for this operation.",
        ),
    ] {
        let response = ready(gateway.handle(req));
        assert_eq!(response.status, 403);
        let actual = data(&response);
        validate("error_response", &actual, &registry);
        assert_eq!(
            actual,
            json!({"error":{"type":"permission-denied","is_public":true,"message":message}})
        );
    }
}
