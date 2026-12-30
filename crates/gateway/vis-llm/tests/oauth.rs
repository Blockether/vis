use serde_json::{Value, json};
use std::{collections::VecDeque, sync::Arc, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    sync::Semaphore,
    time::timeout,
};
use vis_codec::lock::Lock;
use vis_contract::{
    config::{ConfiguredModel, ConfiguredProvider},
    provider::{
        AuthState, AuthStatus, ProviderStatus, ReportStatus, SignInAnswer, SignInFlow, SignInKind,
        SignInStatus,
    },
};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request,
    extensions::{ProviderBindings, ProviderCallback},
    ports::Readiness,
    services::{
        ApiFuture, Probe, ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget, Services,
        SignInStep,
    },
    testing::{CountedIds, InlineSpawner, ManualClock},
};
use vis_llm::native::{
    HostHooks, NativeHttp, NativeOptions, OAuthClient, ProjectProviderRow, ProviderConfig,
    native_providers_with_http,
};
use vis_llm_providers::ports::{BoxFuture, Header, HttpPort, HttpRequest, HttpResponse, PortError};
use vis_testkit::assert_schema;

/// The primary account file of a provider kind; creates its directory.
fn auth_path(home: &std::path::Path, kind: &str) -> std::path::PathBuf {
    let path =
        vis_llm::native::accounts::file(home, kind, &vis_llm::native::accounts::first_id(kind));
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    path
}

// This test port forwards only scripted, expected URLs to the loopback server.
// A request to any other URL fails without opening a socket.
struct Script {
    root: String,
    urls: Lock<VecDeque<&'static str>>,
    sent: Lock<Vec<HttpRequest>>,
    http: NativeHttp,
    /// How many requests may still go out. Without it no request waits.
    pass: Option<Semaphore>,
}
impl HttpPort for Script {
    fn send(&self, mut req: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        let expected = self.urls.lock().pop_front();
        assert_eq!(expected, Some(req.url.as_str()));
        let path = req
            .url
            .split_once("://")
            .unwrap()
            .1
            .split_once('/')
            .unwrap()
            .1;
        let url = format!("{}/{}", self.root, path);
        self.sent.lock().push(req.clone());
        req.url = url;
        Box::pin(async {
            if let Some(pass) = &self.pass {
                pass.acquire().await.unwrap().forget();
            }
            self.http.send(req).await
        })
    }
}

const ANTHROPIC: &str = "anthropic-coding-plan";
const CODEX: &str = "openai-codex";
const COPILOT: &str = "github-copilot";
const ANTIGRAVITY: &str = "antigravity";
const COPILOT_START: &str = "https://github.com/login/device/code";
const COPILOT_POLL: &str = "https://github.com/login/oauth/access_token";
const COPILOT_LEASE: &str = "https://api.github.com/copilot_internal/v2/token";
const COPILOT_MODELS: &str = "https://api.individual.githubcopilot.com/models";
const ANTIGRAVITY_TOKEN: &str = "https://oauth2.googleapis.com/token";
const ANTIGRAVITY_USER: &str = "https://www.googleapis.com/oauth2/v1/userinfo?alt=json";
const ANTHROPIC_TOKEN: &str = "https://platform.claude.com/v1/oauth/token";
const CODEX_START: &str = "https://auth.openai.com/api/accounts/deviceauth/usercode";
const CODEX_POLL: &str = "https://auth.openai.com/api/accounts/deviceauth/token";
const CODEX_TOKEN: &str = "https://auth.openai.com/oauth/token";
const JWT: &str =
    "p.eyJodHRwczovL2FwaS5vcGVuYWkuY29tL2F1dGgiOnsiY2hhdGdwdF9hY2NvdW50X2lkIjoic2FtcGxlIn19.s";

async fn read_head(socket: &mut TcpStream) -> String {
    let mut head = Vec::new();
    while !head.ends_with(b"\r\n\r\n") {
        assert!(head.len() < 8192);
        head.push(socket.read_u8().await.unwrap());
    }
    String::from_utf8(head).unwrap()
}

async fn scripted(
    replies: Vec<(&'static str, u16, Value)>,
) -> (Arc<Script>, tokio::task::JoinHandle<()>) {
    let (script, task) = script(replies).await;
    (Arc::new(script), task)
}

async fn script(replies: Vec<(&'static str, u16, Value)>) -> (Script, tokio::task::JoinHandle<()>) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let root = format!("http://{}", listener.local_addr().unwrap());
    let urls = replies.iter().map(|(url, _, _)| *url).collect();
    let task = tokio::spawn(async move {
        for (url, status, value) in replies {
            let (mut socket, _) = listener.accept().await.unwrap();
            let head = read_head(&mut socket).await;
            let path = url.split_once("://").unwrap().1.split_once('/').unwrap().1;
            assert!(
                head.split_once("\r\n")
                    .unwrap()
                    .0
                    .ends_with(&format!(" /{path} HTTP/1.1"))
            );
            let length = head
                .lines()
                .filter_map(|line| line.split_once(':'))
                .find_map(|(name, value)| {
                    name.eq_ignore_ascii_case("content-length")
                        .then(|| value.trim().parse::<usize>().unwrap())
                })
                .unwrap_or(0);
            let mut input = vec![0; length];
            socket.read_exact(&mut input).await.unwrap();
            let (content_type, body) = match value {
                Value::String(sse) => ("text/event-stream", sse),
                other => ("application/json", other.to_string()),
            };
            let response = format!(
                "HTTP/1.1 {status} Fixture\r\nContent-Type: {content_type}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                body.len()
            );
            socket.write_all(response.as_bytes()).await.unwrap();
        }
    });
    (
        Script {
            root,
            urls: Lock::new(urls),
            sent: Lock::default(),
            http: NativeHttp::default(),
            pass: None,
        },
        task,
    )
}

fn gateway(home: &std::path::Path, http: Arc<Script>, callback: Option<TcpListener>) -> Gateway {
    gateway_with_callback(home, http, callback, false)
}

fn gateway_with_callback(
    home: &std::path::Path,
    http: Arc<Script>,
    callback: Option<TcpListener>,
    app: bool,
) -> Gateway {
    let mut options = NativeOptions::new(home.into());
    if app {
        options.app_callbacks.insert(ANTHROPIC.into());
    }
    let callback = Lock::new(callback);
    options.bind_callback = Arc::new(move |_| {
        assert!(!app, "App callbacks do not allocate a loopback listener.");
        let callback = callback.take();
        Box::pin(async move { callback })
    });
    for id in [ANTHROPIC, CODEX, COPILOT, ANTIGRAVITY] {
        options.oauth_clients.insert(
            id.into(),
            OAuthClient {
                id: "fixture-client".into(),
                secret: (id == ANTIGRAVITY).then(|| "fixture-secret".into()),
            },
        );
    }
    provider_gateway(options, http)
}

fn provider_gateway(mut options: NativeOptions, http: Arc<Script>) -> Gateway {
    options.longest_poll = Duration::from_millis(5);
    gateway_for_host(native_providers_with_http(
        ProviderConfig::default(),
        options,
        http,
    ))
}

fn gateway_for_host(host: vis_llm::native::NativeProviders) -> Gateway {
    Gateway::with_services(
        Config {
            token: "fixture-gateway".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            providers: host.routes,
            routing: host.routing,
            ..Services::default()
        },
    )
}

async fn send(g: &Gateway, method: &str, path: String, body: Value, status: u16) -> Value {
    let mut request = Request::new(method, &path);
    if !body.is_null() {
        request = request.with_body(body.to_string().into_bytes());
    }
    request.headers.insert(Header::Protocol, "26");
    request
        .headers
        .insert(Header::Authorization, "Bearer fixture-gateway");
    let res = g.handle(request).await;
    let Body::Bytes(bytes) = res.body else {
        panic!("expected JSON bytes")
    };
    let out: Value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(res.status, status, "{path}: {out}");
    out
}

async fn auth(g: &Gateway, id: &str, op: &str, body: Value) -> Value {
    let out = send(
        g,
        "POST",
        format!("/v1/providers/{id}/auth/{op}"),
        body,
        200,
    )
    .await;
    assert_schema("gateway", "provider_auth", &out);
    out
}

#[tokio::test]
async fn project_binding_only_exposes_public_callback_results() {
    use vis_contract::extension::Provider;
    struct Bindings(Provider, Lock<Vec<ProviderCallback>>);
    impl ProviderBindings for Bindings {
        fn provider(&self, id: &str) -> Option<&Provider> {
            (id == "fixture").then_some(&self.0)
        }
        fn call<'a>(&'a self, id: &'a str, callback: ProviderCallback) -> ApiFuture<'a, Value> {
            assert_eq!(id, "fixture");
            self.1.lock().push(callback);
            Box::pin(async { Ok(json!({"is_authenticated":true,"token":"private-fixture"})) })
        }
    }
    struct Hooks(Arc<Bindings>);
    impl HostHooks for Hooks {
        fn project_bindings<'a>(
            &'a self,
            session: &'a str,
        ) -> ApiFuture<'a, Option<Arc<dyn ProviderBindings>>> {
            Box::pin(async move {
                Ok((session == "admitted").then(|| self.0.clone() as Arc<dyn ProviderBindings>))
            })
        }
    }
    let hooks = Hooks(Arc::new(Bindings(
        serde_json::from_value(json!({"id":"fixture","label":"Fixture",
        "callbacks":{"get_token_fn":"private","status_fn":"check","logout_fn":"forget"},
        "preset":{"default_models":["test-model"]}}))
        .unwrap(),
        Lock::default(),
    )));
    assert!(
        hooks
            .project_provider("unknown", "fixture")
            .await
            .unwrap()
            .is_none()
    );
    let bound = hooks
        .project_provider("admitted", "fixture")
        .await
        .unwrap()
        .unwrap();
    let status = json!(
        bound
            .provider(ProviderOp::Status, ProviderTarget::default())
            .await
            .unwrap()
    );
    assert_schema("gateway", "provider_status", &status);
    assert_eq!(
        status,
        json!({"status":{"auth_state":"unverified","is_authenticated":true}})
    );
    assert!(
        bound
            .provider(ProviderOp::AuthStart(None), ProviderTarget::default())
            .await
            .is_err()
    );
    let logout = json!(
        bound
            .provider(ProviderOp::Logout(None), ProviderTarget::default())
            .await
            .unwrap()
    );
    assert_schema("gateway", "provider_auth", &logout);
    assert_eq!(logout, json!({"status":"logged-out"}));
    assert_eq!(
        *hooks.0.1.lock(),
        [ProviderCallback::Status, ProviderCallback::Logout]
    );
}

#[tokio::test]
async fn project_auth_uses_the_starting_registration_even_without_context() {
    #[derive(Default)]
    struct Project(Lock<Vec<ProviderOp>>);
    impl ProviderRoutes for Project {
        fn provider(
            &self,
            op: ProviderOp,
            target: ProviderTarget,
        ) -> ApiFuture<'_, ProviderAnswer> {
            assert_eq!(target, ProviderTarget::primary("openai"));
            self.0.lock().push(op.clone());
            Box::pin(async move {
                Ok(match op {
                    ProviderOp::AuthStart(_) => SignInFlow::new(
                        "same-in-both-registrations".into(),
                        "openai".into(),
                        SignInKind::ApiKey,
                        4_000_000_000_000,
                    )
                    .into(),
                    ProviderOp::AuthStep { step, .. } => SignInAnswer::new(match step {
                        SignInStep::Complete { .. } => SignInStatus::Ok,
                        SignInStep::Poll => SignInStatus::Pending,
                        SignInStep::Cancel => SignInStatus::Cancelled,
                    })
                    .into(),
                    ProviderOp::Status => ProviderStatus {
                        status: AuthStatus::new(AuthState::Verified, true),
                    }
                    .into(),
                    _ => unreachable!("Unexpected provider operation"),
                })
            })
        }
    }
    struct Projects(Arc<Project>, Arc<Project>);
    impl HostHooks for Projects {
        fn project_fleet<'a>(
            &'a self,
            session: &'a str,
            probe: Probe,
        ) -> ApiFuture<'a, Vec<ProjectProviderRow>> {
            Box::pin(async move {
                assert_eq!(probe, Probe::Changed);
                if !matches!(session, "one" | "two") {
                    return Ok(Vec::new());
                }
                // The configuration names only the first one.
                let row = |id: &str, is_hidden| ProjectProviderRow {
                    provider: vis_llm_providers::router::Provider {
                        id: id.into(),
                        label: format!("Project {session}"),
                        managed: true,
                        models: vec![vis_llm_providers::catalog::Model {
                            name: "fixture".into(),
                            ..Default::default()
                        }]
                        .into(),
                        ..Default::default()
                    },
                    is_hidden,
                    auth: Some(vis_llm_providers::presets::AuthKind::OAuth),
                    status: AuthStatus::new(AuthState::Verified, true),
                    limits: vis_llm_providers::limits::empty_report(
                        id,
                        ReportStatus::Unsupported,
                        0,
                    ),
                };
                Ok(vec![
                    row("fixture-provider", session == "two"),
                    row("hidden-provider", true),
                ])
            })
        }
        fn project_provider<'a>(
            &'a self,
            session: &'a str,
            id: &'a str,
        ) -> ApiFuture<'a, Option<Arc<dyn ProviderRoutes>>> {
            assert_eq!(id, "openai");
            Box::pin(async move {
                let selected: Option<Arc<dyn ProviderRoutes>> = match session {
                    "one" => Some(self.0.clone()),
                    "two" => Some(self.1.clone()),
                    _ => None,
                };
                Ok(selected)
            })
        }
    }
    let home = tempfile::tempdir().unwrap();
    let first = Arc::new(Project::default());
    let second = Arc::new(Project::default());
    let mut options = NativeOptions::new(home.path().into());
    options.hooks = Arc::new(Projects(first.clone(), second.clone()));
    let http = Arc::new(Script {
        root: String::new(),
        urls: Lock::default(),
        sent: Lock::default(),
        http: NativeHttp::default(),
        pass: None,
    });
    let config = ProviderConfig {
        providers: vec![ConfiguredProvider {
            id: "fixture-provider".into(),
            models: vec![ConfiguredModel {
                name: "machine-model".into(),
                ..Default::default()
            }],
            ..Default::default()
        }],
        suppressed: vis_llm_providers::presets::PRESETS
            .iter()
            .map(|p| p.id.into())
            .collect(),
        ..Default::default()
    };
    let host = native_providers_with_http(config, options, http);
    let g = Gateway::with_services(
        Config {
            token: "fixture-gateway".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            providers: host.routes,
            routing: host.routing,
            ..Services::default()
        },
    );
    let mut machine_fleet = Value::Null;
    for (context, label) in [
        ("", None),
        ("missing", None),
        ("%6Fne", Some("Project one")),
        ("two", Some("Project two")),
    ] {
        let mut fleet = send(
            &g,
            "GET",
            format!("/v1/router?probe=changed&context_session_id={context}"),
            Value::Null,
            200,
        )
        .await;
        assert_schema("gateway", "router_fleet", &fleet);
        // The native clock stamps every machine report.
        fleet["providers"][0]["limits"]
            .as_object_mut()
            .unwrap()
            .remove("fetched_at");
        if let Some(label) = label {
            let row = fleet["providers"]
                .as_array()
                .unwrap()
                .iter()
                .find(|row| row["id"] == "fixture-provider")
                .unwrap();
            assert_eq!(row["label"], label);
            assert_eq!(fleet["providers"].as_array().unwrap().len(), 1);
            assert_eq!(row["models"], json!(["fixture"]));
            assert_eq!(row["default_model"], "fixture");
            assert_eq!(row["auth_kind"], "oauth");
            assert_eq!(row["status"]["is_authenticated"], true);
        } else if context.is_empty() {
            assert_eq!(fleet["providers"][0]["models"], json!(["machine-model"]));
            machine_fleet = fleet;
        } else {
            assert_eq!(fleet, machine_fleet);
        }
    }
    let mut keys = Vec::new();
    for scope in ["one", "two", "missing"] {
        let result = send(
            &g,
            "POST",
            format!("/v1/providers/openai/auth/start?context_session_id={scope}"),
            Value::Null,
            200,
        )
        .await;
        assert_schema("gateway", "provider_auth", &result);
        assert_ne!(result["flow_id"], "same-in-both-registrations");
        keys.push(result["flow_id"].clone());
    }
    assert_ne!(keys[0], keys[1]);
    let status = send(
        &g,
        "GET",
        "/v1/providers/openai/status?context_session_id=two".into(),
        Value::Null,
        200,
    )
    .await;
    assert_schema("gateway", "provider_status", &status);
    assert_eq!(status["status"]["is_authenticated"], true);
    let result = send(
        &g,
        "POST",
        "/v1/providers/openai/auth/complete?context_session_id=two".into(),
        json!({"flow_id":keys[0],"api_key":"fixture-input"}),
        200,
    )
    .await;
    assert_eq!(result["status"], "ok");
    assert_eq!(
        auth(&g, "openai", "poll", json!({"flow_id":keys[1]})).await["status"],
        "pending"
    );
    assert_eq!(
        auth(&g, "openai", "cancel", json!({"flow_id":keys[1]})).await["status"],
        "cancelled"
    );
    send(
        &g,
        "POST",
        "/v1/providers/openai/auth/poll".into(),
        json!({"flow_id":keys[1]}),
        404,
    )
    .await;
    let step = |step| ProviderOp::AuthStep {
        flow_id: "same-in-both-registrations".into(),
        step,
    };
    let complete = SignInStep::Complete {
        input: Some("fixture-input".into()),
        confirm: None,
    };
    assert_eq!(
        *first.0.lock(),
        [ProviderOp::AuthStart(None), step(complete)]
    );
    assert_eq!(
        *second.0.lock(),
        [
            ProviderOp::AuthStart(None),
            ProviderOp::Status,
            step(SignInStep::Poll),
            step(SignInStep::Cancel)
        ]
    );
}

async fn redirect(port: u16, url: &str, query: &str) -> String {
    let rest = url.strip_prefix("http://localhost:").unwrap();
    let (_, path) = rest.split_once('/').unwrap();
    let mut socket = TcpStream::connect((std::net::Ipv4Addr::LOCALHOST, port))
        .await
        .unwrap();
    socket
        .write_all(
            format!("GET /{path}?{query} HTTP/1.1\r\nHost: localhost:{port}\r\n\r\n").as_bytes(),
        )
        .await
        .unwrap();
    let mut response = Vec::new();
    socket.read_to_end(&mut response).await.unwrap();
    String::from_utf8(response).unwrap()
}

#[tokio::test]
async fn pkce_callback_validates_state_and_status_refreshes_the_saved_token() {
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let (script, server) = scripted(vec![
            (ANTHROPIC_TOKEN, 200, json!({"access_token":"sk-ant-oat-fixture","refresh_token":"fixture-refresh","expires_in":120,"account":{"uuid":"fixture-account"}})),
            (ANTHROPIC_TOKEN, 200, json!({"access_token":"sk-ant-oat-next","refresh_token":"fixture-next","expires_in":3600})),
            ("https://api.anthropic.com/v1/models", 200, json!({"data":[{"id":"claude-sonnet-5-5"}]})),
        ]).await;
        let listener = TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0)).await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let g = gateway(home.path(), script.clone(), Some(listener));
        let flow = auth(&g, ANTHROPIC, "start", Value::Null).await;
        assert_eq!(flow["kind"], "pkce");
        assert_eq!(flow["callback_mode"], "loopback");
        let redirect_uri = flow["redirect_uri"].as_str().unwrap();
        let url = flow["url"].as_str().unwrap();
        let state = url.split('&').find_map(|pair| pair.strip_prefix("state=")).unwrap();
        let challenge = url.split('&').find_map(|pair| pair.strip_prefix("code_challenge=")).unwrap();
        assert!(redirect(port, redirect_uri, "code=pasted%2Bcode&state=wrong").await.starts_with("HTTP/1.1 400"));
        let input = json!({"flow_id":flow["flow_id"]});
        assert_eq!(auth(&g, ANTHROPIC, "poll", input.clone()).await["status"], "pending");
        assert!(script.sent.lock().is_empty());
        assert!(redirect(port, redirect_uri, &format!("code=pasted%2Bcode&state={state}")).await.starts_with("HTTP/1.1 200"));
        assert_eq!(auth(&g, ANTHROPIC, "poll", input).await["status"], "ok");
        let token_path = auth_path(home.path(), "anthropic-coding-plan");
        let status = send(&g, "GET", format!("/v1/providers/{ANTHROPIC}/status"), Value::Null, 200).await;
        assert_schema("gateway", "provider_status", &status);
        assert_eq!(status["status"]["is_authenticated"], true);
        let saved: Value = serde_json::from_slice(&std::fs::read(&token_path).unwrap()).unwrap();
        assert_eq!(saved["refresh_token"], "fixture-next");
        assert_eq!(saved["account_uuid"], "fixture-account");
        {
            let requests = script.sent.lock();
            let exchange: Value = serde_json::from_slice(&requests[0].body).unwrap();
            assert_eq!(exchange["grant_type"], "authorization_code");
            assert_eq!(exchange["client_id"], "fixture-client");
            assert_eq!(exchange["code"], "pasted+code");
            assert_eq!(exchange["state"], state);
            assert_eq!(exchange["redirect_uri"], redirect_uri);
            let verifier = exchange["code_verifier"].as_str().unwrap();
            assert_eq!(verifier.len(), 43);
            assert_ne!(verifier, challenge);
            assert!(!url.contains(verifier));
            assert_eq!(serde_json::from_slice::<Value>(&requests[1].body).unwrap(), json!({"grant_type":"refresh_token","client_id":"fixture-client","refresh_token":"fixture-refresh"}));
            assert_eq!(requests[2].headers.get(Header::Authorization).unwrap(), "Bearer sk-ant-oat-next");
        }
        let logout = send(&g, "POST", format!("/v1/providers/{ANTHROPIC}/logout"), Value::Null, 200).await;
        assert_eq!(logout["status"], "logged-out");
        assert!(!token_path.exists());
        server.await.unwrap();
    }).await.unwrap();
}

#[tokio::test]
async fn app_callback_binds_the_uri_and_state_to_the_exchange() {
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let (script, server) = scripted(vec![(ANTHROPIC_TOKEN, 200,
            json!({"access_token":"sk-ant-oat-app","refresh_token":"fixture-refresh","expires_in":3600}))]).await;
        let g = gateway_with_callback(home.path(), script.clone(), None, true);
        let flow = auth(&g, ANTHROPIC, "start", Value::Null).await;
        let callback = "com.blockether.viscompanion://oauth/callback";
        assert_eq!(flow["callback_mode"], "app");
        assert_eq!(flow["redirect_uri"], callback);
        let url = flow["url"].as_str().unwrap();
        assert!(url.contains("redirect_uri=com.blockether.viscompanion%3A%2F%2Foauth%2Fcallback"));
        let state = url.split('&').find_map(|pair| pair.strip_prefix("state=")).unwrap();
        for input in ["code".into(), format!("code#{state}"), format!("{callback}?code=code"),
            format!("{callback}?code=code&state=wrong"),
            format!("http://localhost:53692/callback?code=code&state={state}")] {
            send(&g, "POST", format!("/v1/providers/{ANTHROPIC}/auth/complete"),
                json!({"flow_id":flow["flow_id"],"redirect_url":input}), 400).await;
        }
        assert!(script.sent.lock().is_empty());
        let body = json!({"flow_id":flow["flow_id"],"redirect_url":format!("{callback}?code=code&state={state}")});
        assert_eq!(auth(&g, ANTHROPIC, "complete", body.clone()).await["status"], "ok");
        assert_eq!(auth(&g, ANTHROPIC, "complete", body).await["status"], "ok");
        {
            let requests = script.sent.lock();
            assert_eq!(requests.len(), 1);
            let exchange: Value = serde_json::from_slice(&requests[0].body).unwrap();
            assert_eq!(exchange["redirect_uri"], callback);
            assert_eq!(exchange["state"], state);
        }
        server.await.unwrap();
    }).await.unwrap();
}

#[tokio::test]
async fn codex_device_worker_retains_verdict_and_does_not_need_client_polling() {
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let (mut script, server) = script(vec![
            (
                CODEX_START,
                200,
                json!({"user_code":"FIXTURE","device_auth_id":"internal-device","interval":1}),
            ),
            (CODEX_POLL, 403, json!({})),
            (
                CODEX_POLL,
                200,
                json!({"authorization_code":"internal-code","code_verifier":"internal-verifier"}),
            ),
            (
                CODEX_TOKEN,
                200,
                json!({"access_token":JWT,"refresh_token":"test-refresh","expires_in":3600}),
            ),
        ])
        .await;
        // The second question waits until the client saw the pending state.
        script.pass = Some(Semaphore::new(2));
        let script = Arc::new(script);
        let g = gateway(home.path(), script.clone(), None);
        let flow = auth(&g, CODEX, "start", Value::Null).await;
        assert_eq!(flow["kind"], "device");
        assert_eq!(flow["user_code"], "FIXTURE");
        assert!(!flow.to_string().contains("internal-device"));
        let input = json!({"flow_id":flow["flow_id"]});
        assert_eq!(
            auth(&g, CODEX, "poll", input.clone()).await["status"],
            "pending"
        );
        script.pass.as_ref().unwrap().add_permits(2);
        server.await.unwrap();
        let saved = auth_path(home.path(), "openai-codex");
        while !saved.exists() {
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        assert_eq!(auth(&g, CODEX, "poll", input.clone()).await["status"], "ok");
        let credentials: Value = serde_json::from_slice(&std::fs::read(&saved).unwrap()).unwrap();
        assert_eq!(credentials["account_id"], "sample");
        assert_eq!(credentials["refresh_token"], "test-refresh");
        {
            let requests = script.sent.lock();
            assert_eq!(
                serde_json::from_slice::<Value>(&requests[0].body).unwrap(),
                json!({"client_id":"fixture-client"})
            );
            assert_eq!(
                serde_json::from_slice::<Value>(&requests[1].body).unwrap(),
                json!({"device_auth_id":"internal-device","user_code":"FIXTURE"})
            );
            assert_eq!(requests[1].body, requests[2].body);
            let exchange = std::str::from_utf8(&requests[3].body).unwrap();
            assert!(exchange.contains("code_verifier=internal-verifier"));
            assert!(
                exchange
                    .contains("redirect_uri=https%3A%2F%2Fauth.openai.com%2Fdeviceauth%2Fcallback")
            );
        }
        assert_eq!(
            auth(&g, CODEX, "cancel", input.clone()).await["status"],
            "cancelled"
        );
        send(
            &g,
            "POST",
            format!("/v1/providers/{CODEX}/auth/poll"),
            input,
            404,
        )
        .await;
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn copilot_device_login_exchanges_the_saved_github_token_for_a_lease() {
    timeout(Duration::from_secs(15), async {
        let home = tempfile::tempdir().unwrap();
        let (script, server) = scripted(vec![
            (COPILOT_START, 200, json!({"user_code":"FIXTURE","device_code":"private-device","verification_uri":"https://github.com/login/device","interval":5,"expires_in":120})),
            (COPILOT_POLL, 200, json!({"access_token":"fixture-github"})),
            (COPILOT_LEASE, 200, json!({"token":"fixture-lease","expires_at":4_000_000_000_i64,"refresh_in":3600,"endpoints":{"api":"https://api.individual.githubcopilot.com"}})),
            (COPILOT_MODELS, 200, json!({"data":[]})),
            (COPILOT_MODELS, 200, json!({"data":[]})),
        ]).await;
        let g = gateway(home.path(), script.clone(), None);
        let flow = auth(&g, COPILOT, "start", Value::Null).await;
        assert_eq!(flow["kind"], "device");
        assert_eq!(flow["user_code"], "FIXTURE");
        assert!(!flow.to_string().contains("private-device"));
        let input = json!({"flow_id":flow["flow_id"]});
        let saved = auth_path(home.path(), "github-copilot");
        while !saved.exists() { tokio::time::sleep(Duration::from_millis(20)).await; }
        assert_eq!(auth(&g, COPILOT, "poll", input).await["status"], "ok");
        for _ in 0..2 {
            let status = send(&g, "GET", format!("/v1/providers/{COPILOT}/status"), Value::Null, 200).await;
            assert_eq!(status["status"]["is_authenticated"], true);
        }
        {
            let requests = script.sent.lock();
            let form = std::str::from_utf8(&requests[1].body).unwrap();
            assert!(form.contains("device_code=private-device"));
            assert_eq!(requests[2].headers.get(Header::Authorization).unwrap(), "Bearer fixture-github");
            assert_eq!(requests[3].headers.get(Header::Authorization).unwrap(), "Bearer fixture-lease");
            assert_eq!(requests[4].headers.get(Header::Authorization).unwrap(), "Bearer fixture-lease");
        }
        let secret: Value = serde_json::from_slice(&std::fs::read(&saved).unwrap()).unwrap();
        assert_eq!(secret["oauth_token"], "fixture-github");
        assert!(!secret.to_string().contains("fixture-lease"));
        let logout = send(&g, "POST", format!("/v1/providers/{COPILOT}/logout"), Value::Null, 200).await;
        assert_eq!(logout["status"], "logged-out");
        assert!(!saved.exists());
        server.await.unwrap();
    }).await.unwrap();
}

#[tokio::test]
async fn copilot_enterprise_uses_only_the_configured_realm_and_its_credential() {
    timeout(Duration::from_secs(12), async {
        let home = tempfile::tempdir().unwrap();
        let public_file = auth_path(home.path(), "github-copilot");
        let public = br#"{"oauth_token":"fixture-public","account_type":"individual","created_at":0}"#;
        std::fs::write(&public_file, public).unwrap();
        let (script, server) = scripted(vec![
            ("https://git.example.test/login/device/code", 200, json!({"user_code":"FIXTURE","device_code":"private-device","verification_uri":"https://git.example.test/login/device","expires_in":120})),
            ("https://git.example.test/login/oauth/access_token", 200, json!({"access_token":"fixture-enterprise"})),
            ("https://api.git.example.test/copilot_internal/v2/token", 200, json!({"token":"fixture-lease","expires_at":4_000_000_000_i64,"refresh_in":3600,"endpoints":{"api":"https://api.individual.githubcopilot.com"}})),
            ("https://copilot-api.git.example.test/models", 200, json!({"data":[]})),
        ]).await;
        let mut options = NativeOptions::new(home.path().into());
        options.copilot_enterprise_domain = Some("git.example.test".into());
        options.copilot_keychain = Some(Arc::new(|| panic!("Enterprise must not use a public Keychain token")));
        options.oauth_clients.insert(COPILOT.into(), OAuthClient { id: "fixture-client".into(), secret: None });
        let g = provider_gateway(options, script.clone());
        let flow = auth(&g, COPILOT, "start", Value::Null).await;
        assert_eq!(flow["url"], "https://git.example.test/login/device");
        let input = json!({"flow_id":flow["flow_id"]});
        while auth(&g, COPILOT, "poll", input.clone()).await["status"] == "pending" {
            tokio::time::sleep(Duration::from_millis(20)).await;
        }
        let status = send(&g, "GET", format!("/v1/providers/{COPILOT}/status"), Value::Null, 200).await;
        assert_eq!(status["status"]["is_authenticated"], true);
        assert_eq!(script.sent.lock()[2].headers.get(Header::Authorization).unwrap(), "Bearer fixture-enterprise");
        assert_eq!(script.sent.lock()[3].headers.get(Header::Authorization).unwrap(), "Bearer fixture-lease");
        let limits = send(&g, "GET", format!("/v1/providers/{COPILOT}/limits"), Value::Null, 200).await;
        assert_eq!(limits["report"]["status"], "unsupported");
        assert_eq!(script.sent.lock().len(), 4, "no public GitHub quota request");
        let logout = send(&g, "POST", format!("/v1/providers/{COPILOT}/logout"), Value::Null, 200).await;
        assert_eq!(logout["status"], "logged-out");
        assert_eq!(std::fs::read(public_file).unwrap(), public);
        server.await.unwrap();
    }).await.unwrap();
}

#[tokio::test]
async fn antigravity_manual_callback_saves_user_info_without_exposing_the_client_secret() {
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let (script, server) = scripted(vec![
            (ANTIGRAVITY_TOKEN, 200, json!({"access_token":"fixture-access","refresh_token":"fixture-refresh","expires_in":3600})),
            (ANTIGRAVITY_USER, 200, json!({"email":"fixture@example.invalid"})),
        ]).await;
        let g = gateway(home.path(), script.clone(), None);
        let flow = auth(&g, ANTIGRAVITY, "start", Value::Null).await;
        assert_eq!(flow["kind"], "pkce");
        assert!(!flow.to_string().contains("fixture-secret"));
        let url = flow["url"].as_str().unwrap();
        let state = url.split('&').find_map(|pair| pair.strip_prefix("state=")).unwrap();
        let redirect = flow["redirect_uri"].as_str().unwrap();
        let input = json!({"flow_id":flow["flow_id"],"redirect_url":format!("{redirect}?code=pasted%2Bcode&state={state}")});
        assert_eq!(auth(&g, ANTIGRAVITY, "complete", input).await["status"], "ok");
        assert_eq!(auth(&g, ANTIGRAVITY, "poll", json!({"flow_id":flow["flow_id"]})).await["status"], "ok");
        {
            let requests = script.sent.lock();
            let form = std::str::from_utf8(&requests[0].body).unwrap();
            assert!(form.contains("code=pasted%2Bcode"));
            assert!(form.contains("code_verifier="));
            assert!(form.contains("client_secret=fixture-secret"));
            assert_eq!(requests[1].headers.get(Header::Authorization).unwrap(), "Bearer fixture-access");
        }
        let saved = auth_path(home.path(), "antigravity");
        let credentials: Value = serde_json::from_slice(&std::fs::read(&saved).unwrap()).unwrap();
        assert_eq!(credentials["email"], "fixture@example.invalid");
        assert_eq!(credentials["refresh_token"], "fixture-refresh");
        assert!(!credentials.to_string().contains("fixture-secret"));
        let logout = send(&g, "POST", format!("/v1/providers/{ANTIGRAVITY}/logout"), Value::Null, 200).await;
        assert_eq!(logout["status"], "logged-out");
        assert!(!saved.exists());
        server.await.unwrap();
    }).await.unwrap();
}

#[tokio::test]
async fn expiry_during_stream_does_not_replay_and_new_login_replaces_rejected_account() {
    use std::future::poll_fn;
    use vis_contract::failure::Category;
    use vis_engine::{
        driver::{CallRequest, Provider, ProviderFrame, Run},
        transcript::text_message,
    };
    use vis_llm_providers::canonical::{CanonicalRequest, FailureCode, Role, Route, StreamEvent};

    const MESSAGES: &str = "https://api.anthropic.com/v1/messages";
    const MODEL: &str = "claude-sonnet-5-5";
    const START: &str = concat!(
        "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"id\":\"msg_fixture\",\"role\":\"assistant\",\"content\":[]}}\n\n",
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n",
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"ok\"}}\n\n",
    );
    const REFUSED: &str = "event: error\ndata: {\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"Fixture token expired.\"}}\n\n";
    const DONE: &str = concat!(
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}\n\n",
        "event: message_delta\ndata: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"}}\n\n",
        "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n",
    );
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let token = auth_path(home.path(), "anthropic-coding-plan");
        let seed = |expiry: i64| {
            std::fs::write(
                &token,
                json!({
                    "access_token":"sk-ant-oat-a","refresh_token":"fixture-refresh-a",
                    "account_uuid":"fixture-a","expires_at_ms":expiry,
                })
                .to_string(),
            )
            .unwrap()
        };
        seed(4_000_000_000_000);
        let (script, server) = scripted(vec![
            (MESSAGES, 200, json!(format!("{START}{REFUSED}"))),
            (ANTHROPIC_TOKEN, 400, json!({"error":"invalid_grant"})),
            (
                ANTHROPIC_TOKEN,
                200,
                json!({"access_token":"sk-ant-oat-b","refresh_token":"fixture-refresh-b",
                "expires_in":3600,"account":{"uuid":"fixture-b"}}),
            ),
            (MESSAGES, 200, json!(format!("{START}{DONE}"))),
        ])
        .await;
        let mut options = NativeOptions::new(home.path().to_owned());
        options.app_callbacks.insert(ANTHROPIC.into());
        options.oauth_clients.insert(
            ANTHROPIC.into(),
            OAuthClient {
                id: "fixture-client".into(),
                secret: None,
            },
        );
        let hub = native_providers_with_http(ProviderConfig::default(), options, script.clone());
        let g = gateway_for_host(hub.clone());
        let call = || CallRequest {
            run: Run {
                session_id: "fixture-session".into(),
                turn_id: "fixture-turn".into(),
                run_id: "fixture-run".into(),
            },
            iteration: 1,
            attempt: 0,
            route: Some(Route {
                provider: ANTHROPIC.into(),
                model: MODEL.into(),
            }),
            request: CanonicalRequest {
                model: MODEL.into(),
                stream: true,
                messages: vec![text_message(Role::User, "test")],
                ..Default::default()
            }
            .into(),
            reasoning_default: None,
            standing_context: None,
            extra_body: None,
            turn_features: serde_json::from_value(json!({"provider_fallback":false})).unwrap(),
            cache: None,
            history: None,
        };
        let mut a = hub.driver.request(call()).await.unwrap();
        let mut emitted = false;
        loop {
            match poll_fn(|cx| a.as_mut().poll_frame(cx)).await.unwrap() {
                ProviderFrame::Event(StreamEvent::TextDelta { text, .. }) => {
                    assert_eq!(text, "ok");
                    emitted = true;
                    seed(0);
                }
                ProviderFrame::Classified(failure) => {
                    assert!(emitted && failure.stream.reached_output);
                    assert_eq!(failure.classification.category, Category::Auth);
                    assert_eq!(failure.stream.message, "Fixture token expired.");
                    break;
                }
                ProviderFrame::Reply(_) | ProviderFrame::Failure(_) => {
                    panic!("expected stream rejection")
                }
                _ => {}
            }
        }
        assert_eq!(script.sent.lock().len(), 1);
        let mut expired = hub.driver.request(call()).await.unwrap();
        let ProviderFrame::Classified(failure) =
            poll_fn(|cx| expired.as_mut().poll_frame(cx)).await.unwrap()
        else {
            panic!("expected refusal before any model request")
        };
        let recorded: Value = serde_json::from_str(include_str!(
            "../../../../tests/providers/reauthentication.json"
        ))
        .unwrap();
        assert_eq!(
            failure.stream.known(),
            Some(FailureCode::ReauthenticationRequired)
        );
        assert_eq!(
            failure.stream.message,
            recorded["failure"]["message"].as_str().unwrap()
        );
        assert_eq!(failure.stream.status, None);
        assert_eq!(failure.classification.category, Category::Auth);
        assert!(!failure.classification.retryable);
        let status = send(
            &g,
            "GET",
            format!("/v1/providers/{ANTHROPIC}/status"),
            Value::Null,
            200,
        )
        .await;
        assert_schema("gateway", "provider_status", &status);
        assert_eq!(status["status"], recorded["status"]);
        assert_eq!(script.sent.lock().len(), 2);

        let flow = auth(&g, ANTHROPIC, "start", Value::Null).await;
        let state = flow["url"]
            .as_str()
            .unwrap()
            .split('&')
            .find_map(|pair| pair.strip_prefix("state="))
            .unwrap();
        let redirect = format!(
            "{}?code=b&state={state}",
            flow["redirect_uri"].as_str().unwrap()
        );
        assert_eq!(
            auth(
                &g,
                ANTHROPIC,
                "complete",
                json!({"flow_id":flow["flow_id"],"redirect_url":redirect})
            )
            .await["status"],
            "ok"
        );
        let saved: Value = serde_json::from_slice(&std::fs::read(&token).unwrap()).unwrap();
        assert!(hub.driver.probe_status(ANTHROPIC).is_none());
        assert_eq!(saved["account_uuid"], "fixture-b");
        assert!(saved.get("reauth_required").is_none());
        let mut b = hub.driver.request(call()).await.unwrap();
        loop {
            match poll_fn(|cx| b.as_mut().poll_frame(cx)).await.unwrap() {
                ProviderFrame::Reply(reply) => {
                    assert_eq!(reply.route.unwrap().provider, ANTHROPIC);
                    break;
                }
                ProviderFrame::Classified(failure) => panic!("{:?}", failure.stream),
                _ => {}
            }
        }
        {
            let sent = script.sent.lock();
            assert_eq!(
                sent[0].headers.get(Header::Authorization).unwrap(),
                "Bearer sk-ant-oat-a"
            );
            assert_eq!(
                sent[3].headers.get(Header::Authorization).unwrap(),
                "Bearer sk-ant-oat-b"
            );
            let refresh: Value = serde_json::from_slice(&sent[1].body).unwrap();
            assert_eq!(refresh["refresh_token"], "fixture-refresh-a");
        }
        let logout = send(
            &g,
            "POST",
            format!("/v1/providers/{ANTHROPIC}/logout"),
            Value::Null,
            200,
        )
        .await;
        assert_eq!(logout["status"], "logged-out");
        assert!(!token.exists());
        server.await.unwrap();
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn anthropic_limits_refresh_once_on_rejection() {
    const USAGE: &str = "https://api.anthropic.com/api/oauth/usage";
    async {
        for (first, second) in [(401, 200), (403, 403)] {
            let home = tempfile::tempdir().unwrap();
            std::fs::write(auth_path(home.path(), "anthropic-coding-plan"), json!({
                "access_token":"sk-ant-oat-a","refresh_token":"fixture-refresh-a",
                "expires_at_ms":4_000_000_000_000_i64
            }).to_string()).unwrap();
            let (script, server) = scripted(vec![
                (USAGE, first, json!({})),
                (ANTHROPIC_TOKEN, 200, json!({"access_token":"sk-ant-oat-b","refresh_token":"fixture-refresh-b","expires_in":3600})),
                (USAGE, second, json!({"five_hour":{"utilization":23}})),
            ]).await;
            let g = gateway(home.path(), script.clone(), None);
            let limits = send(&g, "GET", format!("/v1/providers/{ANTHROPIC}/limits"), Value::Null, 200).await;
            let report = &limits["report"];
            if second == 200 {
                assert_eq!(report["dynamic"]["quota_mark"], "77%", "{report}");
            } else {
                assert_eq!(report["status"], "unauthenticated");
            }
            assert_eq!(script.sent.lock()[2].headers.get(Header::Authorization).unwrap(), "Bearer sk-ant-oat-b");
            server.await.unwrap();
        }
    }.await;
}

#[tokio::test]
async fn subscription_limits_refresh_after_rejection() {
    const PROJECT: &str = "https://daily-cloudcode-pa.googleapis.com/v1internal:loadCodeAssist";
    const MODELS: &str =
        "https://daily-cloudcode-pa.googleapis.com/v1internal:fetchAvailableModels";
    const USAGE: &str = "https://chatgpt.com/backend-api/wham/usage";
    async {
        let project = || {
            (
                PROJECT,
                200,
                json!({"cloudaicompanionProject":"fixture-project"}),
            )
        };
        for (provider, replies) in [
            (
                CODEX,
                vec![
                    (USAGE, 403, json!({})),
                    (
                        CODEX_TOKEN,
                        200,
                        json!({"access_token":JWT,"refresh_token":"next","expires_in":3600}),
                    ),
                    (
                        USAGE,
                        200,
                        json!({"rate_limit":{"primary_window":{"used_percent":23}}}),
                    ),
                ],
            ),
            (
                ANTIGRAVITY,
                vec![
                    project(),
                    (MODELS, 401, json!({})),
                    (
                        ANTIGRAVITY_TOKEN,
                        200,
                        json!({"access_token":"new","refresh_token":"next","expires_in":3600}),
                    ),
                    project(),
                    (
                        MODELS,
                        200,
                        json!({"models":{"gemini-pro":{"quotaInfo":{"remainingFraction":0.77}}}}),
                    ),
                ],
            ),
        ] {
            let home = tempfile::tempdir().unwrap();
            std::fs::write(
                auth_path(home.path(), provider),
                json!({
                    "access_token":"old","refresh_token":"fixture-refresh","account_id":"sample",
                    "expires_at_ms":4_000_000_000_000_i64
                })
                .to_string(),
            )
            .unwrap();
            let (script, server) = scripted(replies).await;
            let g = gateway(home.path(), script, None);
            let limits = send(
                &g,
                "GET",
                format!("/v1/providers/{provider}/limits"),
                Value::Null,
                200,
            )
            .await;
            assert_eq!(limits["report"]["dynamic"]["quota_mark"], "77%", "{limits}");
            server.await.unwrap();
        }
    }
    .await;
}

#[tokio::test]
async fn rejected_refresh_during_limits_requests_reconnect() {
    async {
        let home = tempfile::tempdir().unwrap();
        std::fs::write(
            auth_path(home.path(), "anthropic-coding-plan"),
            json!({
                "access_token":"sk-ant-oat-a","refresh_token":"fixture-refresh-a",
                "expires_at_ms":4_000_000_000_000_i64
            })
            .to_string(),
        )
        .unwrap();
        let (script, server) = scripted(vec![
            ("https://api.anthropic.com/api/oauth/usage", 401, json!({})),
            (ANTHROPIC_TOKEN, 400, json!({"error":"invalid_grant"})),
        ])
        .await;
        let mut options = NativeOptions::new(home.path().to_owned());
        options.oauth_clients.insert(
            ANTHROPIC.into(),
            OAuthClient {
                id: "fixture-client".into(),
                secret: None,
            },
        );
        let host = native_providers_with_http(ProviderConfig::default(), options, script);
        let g = gateway_for_host(host.clone());
        send(
            &g,
            "GET",
            format!("/v1/providers/{ANTHROPIC}/limits"),
            Value::Null,
            200,
        )
        .await;
        let status = host.driver.probe_status(ANTHROPIC).unwrap();
        assert_eq!(status.auth_state, AuthState::Rejected);
        assert!(!status.is_authenticated);
        server.await.unwrap();
    }
    .await;
}

/// Start and finish an Anthropic sign-in through `base`; answers `auth/complete`.
async fn anthropic_sign_in(g: &Gateway, base: &str) -> (Value, Value) {
    let flow = send(g, "POST", format!("{base}/auth/start"), Value::Null, 200).await;
    let url = flow["url"].as_str().unwrap();
    let state = url
        .split('&')
        .find_map(|pair| pair.strip_prefix("state="))
        .unwrap();
    let redirect = format!(
        "{}?code=code&state={state}",
        flow["redirect_uri"].as_str().unwrap()
    );
    let body = json!({"flow_id":flow["flow_id"],"redirect_url":redirect});
    let done = send(g, "POST", format!("{base}/auth/complete"), body, 200).await;
    assert_schema("gateway", "provider_auth", &done);
    (flow, done)
}

#[tokio::test]
async fn a_shared_organization_id_asks_the_person_before_it_saves() {
    timeout(Duration::from_secs(8), async {
        let home = tempfile::tempdir().unwrap();
        let org = |token: &str| json!({"access_token":token,"refresh_token":"r","expires_in":3600,"organization":{"uuid":"org-1"}});
        let (script, server) = scripted(vec![
            (ANTHROPIC_TOKEN, 200, org("sk-ant-oat-one")),
            (ANTHROPIC_TOKEN, 200, org("sk-ant-oat-two")),
            (ANTHROPIC_TOKEN, 200, org("sk-ant-oat-three")),
        ]).await;
        struct Saves;
        impl HostHooks for Saves {
            fn change(&self, _: vis_llm::native::ConfigChange) -> ApiFuture<'_, ()> {
                Box::pin(async { Ok(()) })
            }
        }
        let mut options = NativeOptions::new(home.path().into());
        options.hooks = Arc::new(Saves);
        options.oauth_clients.insert(ANTHROPIC.into(), OAuthClient { id: "fixture-client".into(), secret: None });
        let g = provider_gateway(options, script.clone());
        let base = format!("/v1/providers/{ANTHROPIC}");
        assert_eq!(anthropic_sign_in(&g, &base).await.1["status"], "ok");
        let added = send(&g, "POST", format!("{base}/accounts"), json!({"label":"second"}), 200).await;
        let second = added["account"].as_str().unwrap().to_owned();
        let primary = vis_llm::native::accounts::first_id(ANTHROPIC);
        let file = |id: &str| vis_llm::native::accounts::file(home.path(), ANTHROPIC, id);
        let token = |id: &str| -> Value { serde_json::from_slice(&std::fs::read(file(id)).unwrap()).unwrap() };
        let account = format!("{base}/accounts/{second}");

        let (flow, asked) = anthropic_sign_in(&g, &account).await;
        assert_eq!(asked["status"], "confirm-account");
        assert_eq!(asked["account"], primary.as_str());
        assert!(asked["label"].is_string());
        let id = json!({"flow_id":flow["flow_id"]});
        let polled = send(&g, "POST", format!("{account}/auth/poll"), id.clone(), 200).await;
        assert_schema("gateway", "provider_auth", &polled);
        assert_eq!(polled, asked);
        assert!(!file(&second).exists());
        send(&g, "POST", format!("{account}/auth/complete"), id.clone(), 400).await;
        send(&g, "POST", format!("{account}/auth/complete"), json!({"flow_id":flow["flow_id"],"confirm":"maybe"}), 400).await;
        let new = json!({"flow_id":flow["flow_id"],"confirm":"new"});
        assert_eq!(send(&g, "POST", format!("{account}/auth/complete"), new, 200).await["status"], "ok");
        assert_eq!(token(&second)["access_token"], "sk-ant-oat-two");
        assert_eq!(token(&primary)["access_token"], "sk-ant-oat-one");

        let added = send(&g, "POST", format!("{base}/accounts"), json!({"label":"third"}), 200).await;
        let third = added["account"].as_str().unwrap().to_owned();
        let account = format!("{base}/accounts/{third}");
        let (flow, asked) = anthropic_sign_in(&g, &account).await;
        assert_eq!(asked["status"], "confirm-account");
        assert_eq!(asked["account"], primary.as_str());
        let same = json!({"flow_id":flow["flow_id"],"confirm":"same"});
        assert_eq!(send(&g, "POST", format!("{account}/auth/complete"), same, 200).await["status"], "ok");
        assert_eq!(token(&primary)["access_token"], "sk-ant-oat-three");
        assert_eq!(token(&second)["access_token"], "sk-ant-oat-two");
        assert!(!file(&third).exists());
        server.await.unwrap();
    }).await.unwrap();
}

/// Start a Codex device sign-in through `base` and wait for the worker's verdict.
async fn codex_device_sign_in(g: &Gateway, base: &str) -> (Value, Value) {
    let flow = send(g, "POST", format!("{base}/auth/start"), Value::Null, 200).await;
    assert_eq!(flow["kind"], "device");
    let id = json!({"flow_id":flow["flow_id"]});
    loop {
        let polled = send(g, "POST", format!("{base}/auth/poll"), id.clone(), 200).await;
        if polled["status"] != "pending" {
            assert_schema("gateway", "provider_auth", &polled);
            return (flow, polled);
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
}

#[tokio::test]
async fn a_shared_codex_workspace_asks_the_person_before_a_device_sign_in_saves() {
    timeout(Duration::from_secs(20), async {
        let home = tempfile::tempdir().unwrap();
        let round = |refresh: &str| [
            (CODEX_START, 200, json!({"user_code":"FIXTURE","device_auth_id":"internal-device","interval":1})),
            (CODEX_POLL, 200, json!({"authorization_code":"internal-code","code_verifier":"internal-verifier"})),
            // Every token names the same workspace: `chatgpt_account_id` "sample".
            (CODEX_TOKEN, 200, json!({"access_token":JWT,"refresh_token":refresh,"expires_in":3600})),
        ];
        let (script, server) = scripted([round("r-one"), round("r-two"), round("r-three")].concat()).await;
        struct Saves;
        impl HostHooks for Saves {
            fn change(&self, _: vis_llm::native::ConfigChange) -> ApiFuture<'_, ()> {
                Box::pin(async { Ok(()) })
            }
        }
        let mut options = NativeOptions::new(home.path().into());
        options.hooks = Arc::new(Saves);
        options.oauth_clients.insert(CODEX.into(), OAuthClient { id: "fixture-client".into(), secret: None });
        let g = provider_gateway(options, script.clone());
        let base = format!("/v1/providers/{CODEX}");
        assert_eq!(codex_device_sign_in(&g, &base).await.1["status"], "ok");
        let primary = vis_llm::native::accounts::first_id(CODEX);
        let file = |id: &str| vis_llm::native::accounts::file(home.path(), CODEX, id);
        let refresh = |id: &str| -> Value { serde_json::from_slice::<Value>(&std::fs::read(file(id)).unwrap()).unwrap()["refresh_token"].clone() };
        assert_eq!(refresh(&primary), "r-one");

        let added = send(&g, "POST", format!("{base}/accounts"), json!({"label":"second"}), 200).await;
        let second = added["account"].as_str().unwrap().to_owned();
        let account = format!("{base}/accounts/{second}");
        let (flow, asked) = codex_device_sign_in(&g, &account).await;
        assert_eq!(asked["status"], "confirm-account");
        assert_eq!(asked["account"], primary.as_str());
        assert!(asked["label"].is_string());
        // Asked, nothing saved: polling again asks again.
        let id = json!({"flow_id":flow["flow_id"]});
        assert_eq!(send(&g, "POST", format!("{account}/auth/poll"), id.clone(), 200).await, asked);
        assert!(!file(&second).exists());
        assert_eq!(refresh(&primary), "r-one");
        send(&g, "POST", format!("{account}/auth/complete"), id.clone(), 400).await;
        let new = json!({"flow_id":flow["flow_id"],"confirm":"new"});
        assert_eq!(send(&g, "POST", format!("{account}/auth/complete"), new, 200).await["status"], "ok");
        assert_eq!(send(&g, "POST", format!("{account}/auth/poll"), id, 200).await["status"], "ok");
        assert_eq!(refresh(&second), "r-two");
        assert_eq!(refresh(&primary), "r-one");

        let added = send(&g, "POST", format!("{base}/accounts"), json!({"label":"third"}), 200).await;
        let third = added["account"].as_str().unwrap().to_owned();
        let account = format!("{base}/accounts/{third}");
        let (flow, asked) = codex_device_sign_in(&g, &account).await;
        assert_eq!(asked["status"], "confirm-account");
        assert_eq!(asked["account"], primary.as_str());
        assert!(!file(&third).exists());
        let same = json!({"flow_id":flow["flow_id"],"confirm":"same"});
        assert_eq!(send(&g, "POST", format!("{account}/auth/complete"), same, 200).await["status"], "ok");
        assert_eq!(refresh(&primary), "r-three");
        assert_eq!(refresh(&second), "r-two");
        assert!(!file(&third).exists());
        server.await.unwrap();
    }).await.unwrap();
}
