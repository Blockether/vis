use serde::Deserialize;
use serde_json::{Value, json};
use std::sync::Arc;
use vis_codec::lock::Lock;
use vis_contract::{
    agents::Agent,
    provider::{
        ModelsCatalog, ProviderLimits, ProviderPresets, ProviderStatus, ResetOutcome, ResetResult,
        RouterFleet, RouterProvider, SignInAnswer, SignInFlow, SignInKind, SignInPurpose,
        SignInStatus,
    },
    sessions::ModelPref,
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    services::{
        ApiFuture, NewProvider, Probe, ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget,
        Routing, Services, SignInConfirm, SignInStep, ThinkingEdit, ThinkingSetting,
    },
    store::{
        ModelPin, NewSession, SessionCreation, SessionFacts, SessionRecord, SettingOwner, Settings,
        Store, StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock, provider_row, ready},
};
use vis_testkit::assert_schema;

const SID: &str = "00000000-0000-4000-8000-000000000033";
const ACCOUNT: &str = "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d";

#[derive(Deserialize)]
struct Fixture {
    row: RouterProvider,
    /// The body of a request that adds an account.
    add: Value,
}

fn fixture() -> Fixture {
    let text = include_str!("../../../../contract/fixtures/provider-accounts.json");
    serde_json::from_str(text).unwrap()
}

#[derive(Default)]
struct Host {
    calls: Lock<Vec<(ProviderOp, ProviderTarget)>>,
    pin: Lock<Option<ModelPref>>,
    secret: Lock<Option<String>>,
}

impl ProviderRoutes for Host {
    fn provider(&self, op: ProviderOp, target: ProviderTarget) -> ApiFuture<'_, ProviderAnswer> {
        self.calls.lock().push((op.clone(), target));
        Box::pin(async move {
            Ok(match op {
                ProviderOp::Presets => ProviderPresets {
                    presets: Vec::new(),
                }
                .into(),
                ProviderOp::Add(_) | ProviderOp::Select(_) => RouterFleet::new(Vec::new()).into(),
                ProviderOp::Remove => RouterFleet {
                    is_removed: Some(true),
                    ..RouterFleet::new(Vec::new())
                }
                .into(),
                ProviderOp::AuthStart(_) => {
                    SignInFlow::new("f".into(), "p".into(), SignInKind::ApiKey, 1).into()
                }
                ProviderOp::Logout(_) => SignInAnswer::new(SignInStatus::Ok).into(),
                ProviderOp::AuthStep { step, .. } => SignInAnswer::new(match step {
                    SignInStep::Complete { .. } => SignInStatus::Ok,
                    SignInStep::Cancel => SignInStatus::Cancelled,
                    SignInStep::Poll => SignInStatus::Pending,
                })
                .into(),
                ProviderOp::Limits => {
                    let report = provider_row("p", &[]).limits;
                    ProviderLimits { report }.into()
                }
                ProviderOp::ResetCredits(_) => {
                    let outcome = ResetOutcome::Reset;
                    ResetResult { outcome }.into()
                }
                ProviderOp::Status => {
                    let status = provider_row("p", &[]).status;
                    ProviderStatus { status }.into()
                }
                ProviderOp::Catalog => {
                    let (providers, models) = Default::default();
                    ModelsCatalog { providers, models }.into()
                }
                ProviderOp::AddAccount { .. } => {
                    fixture().row.accounts.unwrap().swap_remove(1).into()
                }
            })
        })
    }

    fn session_pin(&self, _: String, pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
        self.pin.replace(pin);
        Box::pin(async { Ok(()) })
    }
    fn reveal_secret(&self, _: String) -> ApiFuture<'_, Option<String>> {
        Box::pin(async { Ok(self.secret.lock().clone()) })
    }
    fn forget_secret(&self, _: String) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(self.secret.take().is_some()) })
    }
}

impl Store for Host {
    fn settings_read(&self, _: SettingOwner) -> StoreFuture<'_, Settings> {
        Box::pin(async { Ok(Settings::new()) })
    }
    fn agent_get(&self, _: String) -> StoreFuture<'_, Option<Agent>> {
        Box::pin(async { Ok(None) })
    }

    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: SessionRecord {
                    id,
                    kind: "vis".into(),
                    channel: "desktop".into(),
                    runtime_id: "python".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 0,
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
                    model_pref: self.pin.lock().clone(),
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

    fn session_create(&self, _: NewSession) -> StoreFuture<'_, SessionCreation> {
        Box::pin(async {
            Ok(SessionCreation {
                facts: self.session_get(SID.into()).await?.unwrap(),
                is_new: true,
            })
        })
    }

    fn session_pin_model(&self, _: String, pin: ModelPref) -> StoreFuture<'_, ()> {
        self.pin.replace(Some(pin));
        Box::pin(async { Ok(()) })
    }
}

impl Routing for Host {
    fn snapshot(&self, _: Probe) -> ApiFuture<'_, RouterFleet> {
        Box::pin(async { Ok(RouterFleet::new(vec![fixture().row])) })
    }
    fn validate_pin(&self, pin: ModelPin) -> ApiFuture<'_, ModelPin> {
        Box::pin(async { Ok(pin) })
    }
    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Ok(ModelPin {
                provider: "openai-codex".into(),
                model: "gpt-5".into(),
            })
        })
    }
}

fn gateway() -> (Gateway, Arc<Host>) {
    let host = Arc::new(Host::default());
    let g = Gateway::with_services(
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
            providers: host.clone(),
            store: host.clone(),
            routing: host.clone(),
            ..Services::default()
        },
    );
    (g, host)
}

fn request(method: &str, path: &str, body: Value) -> Request {
    let mut request = Request::new(method, path).with_body(body.to_string().into_bytes());
    request.headers.insert(Header::Protocol, "26");
    request
}

fn value(response: &Response) -> Value {
    let Body::Bytes(bytes) = &response.body else {
        panic!("expected JSON bytes")
    };
    serde_json::from_slice(bytes).unwrap()
}

fn success(g: &Gateway, req: Request, schema: &str) -> Value {
    let label = format!("{} {}", req.method, req.path);
    let res = ready(g.handle(req));
    let value = value(&res);
    assert_eq!(res.status, 200, "{label}: {value}");
    assert_schema("gateway", schema, &value);
    value
}

#[test]
fn fleet_routes_dispatch_and_write_contract_values() {
    let (g, host) = gateway();
    for (method, path, body, schema) in [
        (
            "GET",
            "/v1/provider-presets",
            Value::Null,
            "provider_presets",
        ),
        (
            "POST",
            "/v1/providers",
            json!({"id":" p ","base_url":"http://localhost/","api_key":"ignored","api_style":"anthropic","models":["a/b"]}),
            "router_fleet",
        ),
        ("DELETE", "/v1/providers/p", Value::Null, "router_fleet"),
        (
            "POST",
            "/v1/providers/p/auth/start",
            Value::Null,
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/auth/complete?flow_id=f",
            json!({"api_key":"sample"}),
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/auth/poll",
            json!({"flow_id":"f"}),
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/auth/cancel",
            json!({"flow_id":"f"}),
            "provider_auth",
        ),
        (
            "GET",
            "/v1/providers/p/limits",
            Value::Null,
            "provider_limits",
        ),
        (
            "POST",
            "/v1/providers/p/logout",
            Value::Null,
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/reset-credits/consume",
            json!({"account_id":"acct","idempotency_key":"once"}),
            "provider_reset_outcome",
        ),
        (
            "GET",
            "/v1/providers/p/status",
            Value::Null,
            "provider_status",
        ),
        ("GET", "/v1/models", Value::Null, "models_catalog"),
        (
            "PATCH",
            "/v1/router",
            json!({"role":"thinking","provider":"p","setting":"reasoning_level","value":"high"}),
            "router_fleet",
        ),
        (
            "POST",
            "/v1/providers/p/auth/complete",
            json!({"flow_id":"f","api_key":"sample","access_key_id":"id","access_key_secret":"secret"}),
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/auth/start",
            json!({"purpose":"console"}),
            "provider_auth",
        ),
        (
            "POST",
            "/v1/providers/p/logout",
            json!({"purpose":"console"}),
            "provider_auth",
        ),
    ] {
        success(&g, request(method, path, body), schema);
    }
    let calls = host.calls.lock();
    let ops: Vec<_> = calls.iter().map(|(op, _)| op).collect();
    let provider = |models: &[&str]| {
        ProviderOp::Add(NewProvider {
            id: "p".into(),
            base_url: Some("http://localhost".into()),
            api_style: Some("anthropic".into()),
            models: models.iter().map(|&id| id.into()).collect(),
        })
    };
    assert_eq!(*ops[1], provider(&["a/b"]));
    for call in [4, 13] {
        assert_eq!(*ops[call], complete(Some("sample"), None));
    }
    let edit = ThinkingEdit {
        provider: "p".into(),
        setting: ThinkingSetting::Level,
        value: Some("high".into()),
    };
    assert_eq!(*ops[12], ProviderOp::Select(edit));
    // Without a purpose the sign-in is the one of the provider; the console sign-in names it.
    let console = Some(SignInPurpose::Console);
    assert_eq!(*ops[3], ProviderOp::AuthStart(None));
    assert_eq!(*ops[8], ProviderOp::Logout(None));
    assert_eq!(*ops[14], ProviderOp::AuthStart(console));
    assert_eq!(*ops[15], ProviderOp::Logout(console));
    drop(calls);

    // One wrong model id makes the whole list wrong. The host refuses an empty one.
    for models in [json!([]), json!(["a", " "]), json!(["a b"]), json!([1])] {
        let body = json!({"id":"p","base_url":" http://localhost/ ","api_style":"anthropic","models":models});
        success(&g, request("POST", "/v1/providers", body), "router_fleet");
        assert_eq!(
            host.calls.lock().last().unwrap().0,
            provider(&[]),
            "{models}"
        );
    }
    let count = host.calls.lock().len();
    for (method, path, body) in [
        (
            "POST",
            "/v1/providers/p/auth/start",
            json!({"purpose":"other"}),
        ),
        ("POST", "/v1/providers/p/logout", json!({"purpose":7})),
        (
            "PATCH",
            "/v1/router",
            json!({"role":"thinking","provider":"p","setting":"other"}),
        ),
    ] {
        let res = ready(g.handle(request(method, path, body)));
        assert_eq!(res.status, 400, "{path}");
    }
    assert_eq!(host.calls.lock().len(), count);
}

fn step(step: SignInStep) -> ProviderOp {
    ProviderOp::AuthStep {
        flow_id: Some("f".into()),
        step,
    }
}

fn complete(input: Option<&str>, confirm: Option<SignInConfirm>) -> ProviderOp {
    let input = input.map(str::to_owned);
    step(SignInStep::Complete { input, confirm })
}

#[test]
fn reads_the_pin_and_clears_it_for_the_next_turn() {
    let (g, _) = gateway();
    let path = format!("/v1/sessions/{SID}/model");
    let pin = json!({"provider":"p","model":"m"});
    assert_eq!(
        success(&g, request("PATCH", &path, pin.clone()), "session_model")["model"],
        pin
    );
    assert_eq!(
        success(
            &g,
            request(
                "GET",
                &format!("/v1/sessions/{SID}?include=model"),
                Value::Null
            ),
            "session"
        )["model_settings"]["model"],
        pin
    );
    // A model alone is one of the default provider: a pin without a provider would run nowhere.
    let alone = request("PATCH", &path, json!({"model":"m"}));
    assert_eq!(
        success(&g, alone, "session_model")["model"],
        json!({"provider":"openai-codex","model":"m"})
    );
    assert!(
        success(
            &g,
            request("PATCH", &path, json!({"model":" "})),
            "session_model"
        )["model"]
            .is_null()
    );
}

#[test]
fn vault_needs_a_live_named_lease_and_refuses_caching() {
    let (g, host) = gateway();
    host.secret.replace(Some("test secret".into()));
    let path = "/v1/secrets/vis-secret:example/reveal";
    assert_eq!(
        ready(g.handle(request("POST", path, json!({})))).status,
        403
    );
    let mut lease = request("POST", "/v1/clients", json!({"name":"sdk"}));
    lease
        .headers
        .insert(Header::Authorization, "Bearer test-token");
    let lease = value(&ready(g.handle(lease)))["client_id"]
        .as_str()
        .unwrap()
        .to_owned();
    let named = |method, path| {
        let mut req = request(method, path, json!({}));
        req.headers.insert(Header::ClientId, lease.clone());
        req
    };
    let res = ready(g.handle(named("POST", path)));
    assert_eq!(res.headers.get(Header::CacheControl), Some("no-store"));
    let revealed = value(&res);
    assert_schema("gateway", "sdk_secret_value", &revealed);
    assert_eq!(revealed["value"], "test secret");
    for expected in [true, false] {
        let res = ready(g.handle(named("DELETE", "/v1/secrets/vis-secret:example/cache")));
        assert_eq!(res.headers.get(Header::CacheControl), Some("no-store"));
        let forgot = value(&res);
        assert_schema("gateway", "sdk_fs_boolean", &forgot);
        assert_eq!(forgot["value"], expected);
    }
}

#[test]
fn a_missing_session_with_model_include_is_not_found() {
    let (g, _) = gateway();
    for id in ["00000000-0000-4000-8000-000000000034", "bad"] {
        let path = format!("/v1/sessions/{id}?include=model");
        let response = ready(g.handle(request("GET", &path, Value::Null)));
        assert_eq!(response.status, 404);
    }
}

#[test]
fn account_routes_name_the_account_and_refuse_unknown_ids() {
    for account in fixture().row.accounts.unwrap() {
        assert_schema("gateway", "provider_account", &json!(account));
    }
    let (g, host) = gateway();
    let base = format!("/v1/providers/openai-codex/accounts/{ACCOUNT}");
    let added = success(
        &g,
        request("POST", "/v1/providers/openai-codex/accounts", fixture().add),
        "provider_account",
    );
    assert_eq!(added["label"], "private");
    for (method, tail, body, schema) in [
        (
            "POST",
            "auth/start",
            json!({"purpose":"console"}),
            "provider_auth",
        ),
        ("POST", "auth/poll", json!({"flow_id":"f"}), "provider_auth"),
        (
            "POST",
            "auth/complete",
            json!({"flow_id":"f","api_key":"k"}),
            "provider_auth",
        ),
        (
            "POST",
            "auth/cancel",
            json!({"flow_id":"f"}),
            "provider_auth",
        ),
        ("POST", "logout", json!({}), "provider_auth"),
        ("GET", "limits", Value::Null, "provider_limits"),
        ("GET", "status", Value::Null, "provider_status"),
    ] {
        success(&g, request(method, &format!("{base}/{tail}"), body), schema);
    }
    let calls = host.calls.lock().clone();
    let primary = ProviderTarget::primary("openai-codex");
    let named = ProviderTarget {
        account: Some(ACCOUNT.into()),
        ..primary.clone()
    };
    let label = "private".into();
    assert_eq!(calls[0], (ProviderOp::AddAccount { label }, primary));
    let on_account = [
        ProviderOp::AuthStart(Some(SignInPurpose::Console)),
        step(SignInStep::Poll),
        complete(Some("k"), None),
        step(SignInStep::Cancel),
        ProviderOp::Logout(None),
        ProviderOp::Limits,
        ProviderOp::Status,
    ];
    assert_eq!(calls[1..], on_account.map(|op| (op, named.clone())));
    for bad in ["NOPE", "9B8A7C6D-5E4F-4A3B-8C2D-1E0F9A8B7C6D", "..%2Fx"] {
        let res = ready(g.handle(request(
            "GET",
            &format!("/v1/providers/openai-codex/accounts/{bad}/status"),
            Value::Null,
        )));
        assert_eq!(res.status, 404, "{bad}");
        assert_eq!(value(&res)["error"]["type"], "unknown-account", "{bad}");
    }
    let long = "x".repeat(65);
    for label in [
        json!(""),
        json!("  "),
        json!("a/b"),
        json!("a@b"),
        json!(long),
        json!(7),
        Value::Null,
    ] {
        let res = ready(g.handle(request(
            "POST",
            "/v1/providers/openai-codex/accounts",
            json!({"label":label}),
        )));
        assert_eq!(res.status, 400, "{label}");
    }
    for confirm in [json!("maybe"), json!(true)] {
        let res = ready(g.handle(request(
            "POST",
            &format!("{base}/auth/complete"),
            json!({"flow_id":"f","confirm":confirm}),
        )));
        assert_eq!(res.status, 400, "{confirm}");
    }
    assert_eq!(host.calls.lock().len(), calls.len());
    success(
        &g,
        request(
            "POST",
            &format!("{base}/auth/complete"),
            json!({"flow_id":"f","confirm":"same"}),
        ),
        "provider_auth",
    );
    assert_eq!(
        host.calls.lock().last().unwrap(),
        &(complete(None, Some(SignInConfirm::Same)), named)
    );
}

#[test]
fn a_pin_names_an_account_of_its_provider() {
    let (g, host) = gateway();
    let path = format!("/v1/sessions/{SID}/model");
    let pin = json!({"provider":"openai-codex","model":"gpt-5","account":ACCOUNT});
    assert_eq!(
        success(&g, request("PATCH", &path, pin.clone()), "session_model")["model"],
        pin
    );
    assert_eq!(
        success(
            &g,
            request(
                "GET",
                &format!("/v1/sessions/{SID}?include=model"),
                Value::Null
            ),
            "session"
        )["model_settings"]["model"],
        pin
    );
    let other = "0f0e0d0c-0b0a-4908-8706-050403020100";
    for (body, status) in [
        (
            json!({"provider":"openai-codex","model":"gpt-5","account":other}),
            404,
        ),
        (
            json!({"provider":"openrouter","model":"gpt-5","account":ACCOUNT}),
            404,
        ),
        (
            json!({"provider":"openai-codex","model":"gpt-5","account":"private"}),
            404,
        ),
        (
            json!({"provider":"openai-codex","model":"gpt-5","account":7}),
            400,
        ),
        (json!({"model":"gpt-5","account":ACCOUNT}), 400),
        (json!({"provider":"openai-codex","account":ACCOUNT}), 400),
    ] {
        let res = ready(g.handle(request("PATCH", &path, body.clone())));
        assert_eq!(res.status, status, "{body}");
        assert_eq!(json!(*host.pin.lock()), pin, "{body}");
        let res = ready(g.handle(request("POST", "/v1/sessions", body.clone())));
        assert_eq!(res.status, status, "create {body}");
    }
    let plain = json!({"provider":"openai-codex","model":"gpt-5"});
    success(&g, request("PATCH", &path, plain.clone()), "session_model");
    assert_eq!(json!(*host.pin.lock()), plain);
    host.pin.replace(None);
    let res = ready(g.handle(request("POST", "/v1/sessions", pin.clone())));
    assert_eq!(res.status, 201, "{}", value(&res));
    assert_eq!(json!(*host.pin.lock()), pin);
}
