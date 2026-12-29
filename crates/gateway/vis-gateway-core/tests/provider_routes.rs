use serde::Deserialize;
use serde_json::{Value, json};
use std::sync::Arc;
use vis_codec::lock::Lock;
use vis_contract::{
    agents::Agent,
    provider::{
        ModelsCatalog, ProviderAdd, ProviderApiStyle, ProviderLimits, ProviderPresets,
        ProviderStatus, ResetOutcome, ResetResult, RouterFleet, RouterProvider, SignInAnswer,
        SignInConfirm, SignInFlow, SignInKind, SignInPurpose, SignInStatus,
    },
    sessions::ModelPref,
    settings::{RouterEdit, RouterRole, ThinkingSetting},
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    services::{
        ApiFuture, Probe, ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget, Routing,
        Services, SignInStep,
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
    local_catalog: Lock<bool>,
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
                    let providers = Vec::new();
                    let mut row =
                        vis_gateway_core::testing::catalog_model("openai-codex", "gpt-5", true);
                    row.is_available = false;
                    row.limits.dynamic.note = Some("private-account".into());
                    let mut local =
                        vis_gateway_core::testing::catalog_model("lmstudio", "qwen", false);
                    local.is_available = false;
                    let models = vec![
                        row,
                        local,
                        vis_gateway_core::testing::catalog_model("ollama", "offline", false),
                        vis_gateway_core::testing::catalog_model("custom", "local", true),
                        vis_gateway_core::testing::catalog_model("custom", "discovered", true),
                        vis_gateway_core::testing::catalog_model("openai", "no-key", false),
                        vis_gateway_core::testing::catalog_model("other", "hidden", false),
                    ];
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
                    owner_id: Some(SID.into()),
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
    fn member_models(&self) -> ApiFuture<'_, RouterFleet> {
        self.local_catalog.replace(true);
        self.snapshot(Probe::None)
    }

    fn snapshot(&self, probe: Probe) -> ApiFuture<'_, RouterFleet> {
        assert!(
            matches!(probe, Probe::None),
            "members must not probe providers"
        );
        let discovered = *self.local_catalog.lock();
        Box::pin(async move {
            let mut row = fixture().row;
            row.status.is_authenticated = false;
            let accounts = row.accounts.as_mut().unwrap();
            accounts[0].status.is_authenticated = false;
            accounts[1].status.auth_state = vis_contract::provider::AuthState::Verified;
            accounts[1].status.is_authenticated = true;
            let mut local = provider_row("lmstudio", if discovered { &["qwen"] } else { &[] });
            local.status.auth_state = vis_contract::provider::AuthState::Verified;
            local.status.is_authenticated = true;
            local.auth_kind = vis_contract::provider::RouterAuthKind::None;
            let mut custom = provider_row("custom", &["local"]);
            custom.base_url = Some("http://127.0.0.1:1234/v1".into());
            let mut offline = provider_row("ollama", &["offline"]);
            offline.auth_kind = vis_contract::provider::RouterAuthKind::None;
            offline.status.is_authenticated = true;
            offline.status.auth_state = vis_contract::provider::AuthState::Degraded;
            Ok(RouterFleet::new(vec![
                row,
                local,
                custom,
                offline,
                provider_row("openai", &["no-key"]),
            ]))
        })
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
    let mut request = Request::new(method, path);
    if !body.is_null() {
        request = request.with_body(body.to_string().into_bytes());
    }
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
            json!({"id":" p ","base_url":" http://localhost/ ","api_style":"anthropic","models":["a/b"]}),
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
            "/v1/providers/p/auth/complete",
            json!({"flow_id":"f","api_key":"sample"}),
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
    let added = ProviderAdd {
        id: "p".into(),
        base_url: Some("http://localhost".into()),
        api_style: Some(ProviderApiStyle::Anthropic),
        models: Some(vec!["a/b".into()]),
    };
    assert_eq!(*ops[1], ProviderOp::Add(added));
    for call in [4, 13] {
        assert_eq!(*ops[call], complete(Some("sample"), None));
    }
    let edit = RouterEdit {
        role: RouterRole::Thinking,
        provider: "p".into(),
        setting: ThinkingSetting::ReasoningLevel,
        value: Some("high".to_owned()).into(),
    };
    assert_eq!(*ops[12], ProviderOp::Select(edit));
    // Without a purpose the sign-in is the one of the provider; the console sign-in names it.
    let console = Some(SignInPurpose::Console);
    assert_eq!(*ops[3], ProviderOp::AuthStart(None));
    assert_eq!(*ops[8], ProviderOp::Logout(None));
    assert_eq!(*ops[14], ProviderOp::AuthStart(console));
    assert_eq!(*ops[15], ProviderOp::Logout(console));
    drop(calls);

    let count = host.calls.lock().len();
    for (method, path, body) in [
        (
            "POST",
            "/v1/providers",
            json!({"id":"p","models":["a", " "]}),
        ),
        ("POST", "/v1/providers", json!({"id":"p","models":["a b"]})),
        ("POST", "/v1/providers", json!({"id":"p","models":[1]})),
        ("POST", "/v1/providers", json!({"id":"p","api_key":"k"})),
        ("POST", "/v1/providers/p/auth/poll", json!({})),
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
        flow_id: "f".into(),
        step,
    }
}

fn complete(input: Option<&str>, confirm: Option<SignInConfirm>) -> ProviderOp {
    let input = input.map(str::to_owned);
    step(SignInStep::Complete { input, confirm })
}

// Production member routing with a fake fleet. Please keep the grant and redaction checks.
#[test]
fn member_model_choice_is_not_provider_access() {
    let (g, host) = gateway();
    let path = format!("/v1/sessions/{SID}/model");
    let catalog = || request("GET", "/v1/models", Value::Null).with_member(SID);
    let pick = |who: &str, pref: ModelPref| {
        request("PATCH", &path, serde_json::to_value(pref).unwrap()).with_member(who)
    };
    let pref = ModelPref::new("openai-codex".into(), "gpt-5".into());
    assert_eq!(ready(g.handle(catalog())).status, 403);
    assert_eq!(ready(g.handle(pick(SID, pref.clone()))).status, 403);
    let grant = |req: Request| req.with_model_access(|_| async { true });
    assert!(!*host.local_catalog.lock());
    let response = success(&g, grant(catalog()), "models_catalog");
    assert!(
        *host.local_catalog.lock(),
        "discover local models on cold start"
    );
    let safe: ModelsCatalog = serde_json::from_value(response).unwrap();
    assert!(safe.providers.is_empty());
    // A configured model is selectable even if the provider is offline. A
    // catalog entry outside the gateway fleet never grants an extra route.
    assert_eq!(safe.models.len(), 5);
    assert!(safe.models.iter().any(|entry| entry.name == "offline"));
    assert!(!safe.models.iter().any(|entry| entry.name == "hidden"));
    assert_eq!(safe.models[0].name, pref.model);
    assert_eq!(safe.models[0].limits.dynamic.note, None);
    assert_eq!(
        ready(g.handle(grant(
            request("GET", "/v1/router", Value::Null).with_member(SID)
        )))
        .status,
        403
    );
    assert_eq!(
        ready(g.handle(grant(pick(ACCOUNT, pref.clone())))).status,
        404
    );
    let mut other = pref.clone();
    other.model = "unknown".into();
    assert_ne!(ready(g.handle(grant(pick(SID, other)))).status, 200);
    let mut account = pref.clone();
    account.account = Some(ACCOUNT.into());
    assert_ne!(ready(g.handle(grant(pick(SID, account)))).status, 200);
    assert!(host.pin.lock().is_none());
    let reply: vis_contract::sessions::SessionModel =
        serde_json::from_value(success(&g, grant(pick(SID, pref.clone())), "session_model"))
            .unwrap();
    assert_eq!(reply.model, Some(pref.clone()));
    assert!(reply.default.is_none());
    assert_eq!(*host.pin.lock(), Some(pref));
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
