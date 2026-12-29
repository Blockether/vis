use serde_json::{Value, json};
use std::{
    fs,
    future::poll_fn,
    io::{BufRead, BufReader},
    path::PathBuf,
    process::{Child, Command, Stdio},
    sync::{Arc, atomic::Ordering},
    time::Duration,
};
use vis_codec::lock::Lock;
use vis_contract::{
    config::{ConfiguredModel, ConfiguredProvider, DefaultModels, ModelOptions, ProviderOptions},
    event::{Kind, Payload},
    provider::{AuthState, AuthStatus, CreditReset, ProviderAdd, SignInPurpose},
    settings::{RouterEdit, RouterRole, ThinkingSetting},
    turns::TurnSettledStatus as Status,
};
use vis_engine::{
    driver::{
        CallRequest, Cancel, Clock, Events, Invocation, Journal, Ordinary, Ports, Provider,
        ProviderFrame, Record, Run, RunError, RunResult, Tools, TurnPlan, run_turn,
    },
    queue::{Admission, SessionQueue},
    transcript::{ToolResult, text_message},
};
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, Probe, ProviderOp, ProviderRoutes, ProviderTarget, SignInStep},
};
use vis_llm::native::{
    ConfigChange, HostHooks, NativeOptions, ProviderConfig, SecretField, native_providers,
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, FinalResponse, Message, Role, ToolDefinition},
    error::Category,
    ports::{BoxFuture, Header},
    presets::PRESETS,
    router::ProbeKey,
};
use vis_testkit::assert_schema;

/// The primary account file of a provider kind; creates its directory.
fn auth_path(home: &std::path::Path, kind: &str) -> std::path::PathBuf {
    let path =
        vis_llm::native::accounts::file(home, kind, &vis_llm::native::accounts::first_id(kind));
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    path
}

struct Script {
    child: Child,
    home: PathBuf,
    base: String,
}
impl Drop for Script {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
        let _ = fs::remove_dir_all(&self.home);
    }
}
impl Script {
    fn start() -> Self {
        let mut nonce = [0u8; 16];
        getrandom::fill(&mut nonce).unwrap();
        let home =
            std::env::temp_dir().join(format!("vis-llm-{:032x}", u128::from_le_bytes(nonce)));
        fs::create_dir(&home).unwrap();
        fs::create_dir(home.join("project")).unwrap();
        fs::create_dir(home.join("human-home")).unwrap();
        let child = Command::new(
            vis_testkit::current_workspace()
                .unwrap()
                .join("tools/test-env"),
        )
        .arg("provider")
        .arg(&home)
        .env("HOME", home.join("human-home"))
        .env("VIS_HOME", &home)
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
        let mut script = Self {
            child,
            home,
            base: String::new(),
        };
        BufReader::new(script.child.stdout.take().unwrap())
            .read_line(&mut script.base)
            .unwrap();
        script.base = script.base.trim_end().to_owned();
        assert!(script.base.starts_with("http://127.0.0.1:"));
        script
    }
    fn hub(&self, style: &str, failure: Option<&str>) -> vis_llm::native::NativeProviders {
        let cfg = |id: &str, base_url: String| ConfiguredProvider {
            id: id.into(),
            base_url: Some(base_url),
            api_style: Some(style.into()),
            api_key: Some("example-key".into()),
            models: vec![ConfiguredModel {
                name: "script-chat".into(),
                options: ModelOptions {
                    is_tools_supported: Some(true),
                    ..ModelOptions::default()
                },
                ..ConfiguredModel::default()
            }],
            options: ProviderOptions {
                cloud_project: Some("scripted-project".into()),
                ..ProviderOptions::default()
            },
            ..ConfiguredProvider::default()
        };
        let root = self.base.strip_suffix("/v1").unwrap();
        let base = if style == "cloud-code" {
            root
        } else {
            &self.base
        };
        let mut providers = vec![cfg("scripted", base.into())];
        let defaults = if let Some(mode) = failure {
            providers.insert(0, cfg("unavailable", format!("{root}/{mode}/v1")));
            DefaultModels {
                default_provider: Some("unavailable".into()),
                default_model: Some("script-chat".into()),
                fallback_provider: Some("scripted".into()),
                fallback_model: Some("script-chat".into()),
            }
        } else {
            DefaultModels::default()
        };
        let mut options = NativeOptions::new(self.home.clone());
        options.retry.delays_ms = vec![10];
        native_providers(
            ProviderConfig {
                accounts: Default::default(),
                providers,
                default_models: defaults,
                suppressed: PRESETS.iter().map(|p| p.id.into()).collect(),
            },
            options,
        )
    }
}

#[derive(Default)]
struct Turn {
    records: Lock<Vec<Record>>,
    events: Lock<Vec<Payload>>,
    calls: Lock<Vec<Invocation>>,
}
impl Turn {
    fn retries(&self) -> Vec<Value> {
        self.events
            .lock()
            .iter()
            .map(|event| json!(event))
            .filter(|event| event["progress"] == "provider-retry")
            .collect()
    }
}
impl Clock for Turn {
    fn wall_ms(&self) -> u64 {
        42
    }
}
impl Events for Turn {
    fn emit<'a>(&'a self, _: &'a Run, event: Payload) -> BoxFuture<'a, Result<(), RunError>> {
        self.events.lock().push(event);
        Box::pin(async { Ok(()) })
    }
}
impl Journal for Turn {
    fn write<'a>(&'a self, _: &'a Arc<Run>, record: Record) -> BoxFuture<'a, Result<(), RunError>> {
        self.records.lock().push(record);
        Box::pin(async { Ok(()) })
    }
}
impl Tools for Turn {
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult> {
        self.calls.lock().push(call);
        Box::pin(async {
            ToolResult {
                stdout: Some("42\n".into()),
                ..ToolResult::default()
            }
        })
    }
}
fn plan(prompt: &str) -> TurnPlan {
    let mut queue = SessionQueue::new("session".into());
    let mut admission = Admission {
        turn_id: "turn".into(),
        now: 42,
        input: Default::default(),
        previews: Default::default(),
    };
    admission.input.request = prompt.into();
    let turn = queue.submit(admission).unwrap().turn;
    TurnPlan {
        turn,
        run_id: "run".into(),
        base: CanonicalRequest {
            model: "script-chat".into(),
            messages: vec![text_message(Role::User, prompt)],
            tools: vec![ToolDefinition {
                name: "py3".into(),
                description: None,
                schema: json!({"type":"object","properties":{"code":{"type":"string"}},"required":["code"]}),
            }].into(),
            ..CanonicalRequest::default()
        }.into(),
        selected_route: None,
        source_key: "code".into(),
        cache_ttl: None,
        no_output_text: None,
        display_language: Some("python".into()),
        attachment_descriptors: Vec::new(),
        resumed: false,
        was_queued: false,
        steps: Vec::new(),
        prior_steps: Vec::new(),
        standing_context: None,
        root: None,
        leader_id: None,
    }
}

async fn run(
    ports: &Turn,
    hub: &vis_llm::native::NativeProviders,
    text: &str,
    cancel: &Cancel,
) -> RunResult {
    tokio::time::timeout(
        Duration::from_secs(8),
        run_turn(
            Ports {
                provider: &hub.driver,
                tools: ports,
                journal: ports,
                events: ports,
                clock: ports,
                policy: &Ordinary,
            },
            plan(text),
            cancel,
        ),
    )
    .await
    .expect("turn deadline")
    .expect("engine result")
}

#[tokio::test]
async fn text_and_tool_turns_over_all_five_styles() {
    let script = Script::start();
    for style in [
        "openai-compatible-chat",
        "openai-compatible-responses",
        "anthropic",
        "gemini",
        "cloud-code",
    ] {
        let hub = script.hub(style, None);
        for (prompt, expected, tools) in [
            ("Script text turn.", "Hello from the scripted provider.", 0),
            ("Script tool turn.", "The result is 42.", 1),
        ] {
            let trace = Turn::default();
            let result = run(&trace, &hub, prompt, &Cancel::default()).await;
            let RunResult::Terminal(out) = result else {
                panic!("{style} {result:?}")
            };
            assert_eq!(out.status, Status::Completed, "{style}: {:?}", out.error);
            assert!(
                json!(out.content).to_string().contains(expected),
                "{style}: {:?}",
                out.content
            );
            assert_eq!(trace.calls.lock().len(), tools, "{style}");
            if tools == 1 {
                let calls = trace.calls.lock();
                assert_eq!(calls[0].call.name, "py3");
                assert_eq!(calls[0].source, "print(6 * 7)");
                assert_eq!(calls[0].call.input, json!({"code":"print(6 * 7)"}));
            }
        }
    }
}

#[tokio::test]
async fn anthropic_thread_miss_replays_full_history_after_a_tool() {
    let script = Script::start();
    let root = script.base.strip_suffix("/v1").unwrap();
    let hub = native_providers(
        ProviderConfig {
            accounts: Default::default(),
            providers: vec![ConfiguredProvider {
                id: "anthropic".into(),
                base_url: Some(format!("{root}/threads/v1")),
                api_key: Some("fixture-key".into()),
                models: vec![ConfiguredModel {
                    name: "script-chat".into(),
                    options: ModelOptions {
                        is_tools_supported: Some(true),
                        ..ModelOptions::default()
                    },
                    ..ConfiguredModel::default()
                }],
                ..ConfiguredProvider::default()
            }],
            default_models: DefaultModels {
                default_provider: Some("anthropic".into()),
                default_model: Some("script-chat".into()),
                ..DefaultModels::default()
            },
            suppressed: PRESETS
                .iter()
                .filter(|p| p.id != "anthropic")
                .map(|p| p.id.into())
                .collect(),
        },
        NativeOptions::new(script.home.clone()),
    );
    let trace = Turn::default();
    let result = run(&trace, &hub, "Script tool turn.", &Cancel::default()).await;
    let RunResult::Terminal(out) = result else {
        panic!("{result:?}")
    };
    assert_eq!(out.status, Status::Completed, "{:?}", out.error);
    assert!(json!(out.content).to_string().contains("The result is 42."));
    assert_eq!(trace.calls.lock().len(), 1);
}

async fn request_thread(
    hub: &vis_llm::native::NativeProviders,
    session: &str,
    messages: Vec<Message>,
) -> FinalResponse {
    let mut frames = hub
        .driver
        .request(CallRequest {
            run: Run {
                session_id: session.into(),
                turn_id: "thread-fixture".into(),
                run_id: "fixture".into(),
            },
            route: None,
            iteration: 1,
            attempt: 0,
            request: CanonicalRequest {
                model: "script-chat".into(),
                messages,
                stream: true,
                ..Default::default()
            }
            .into(),
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
        })
        .await
        .unwrap();
    let read = async {
        while let Some(frame) = poll_fn(|cx| frames.as_mut().poll_frame(cx)).await {
            match frame {
                ProviderFrame::Reply(reply) => return *reply,
                ProviderFrame::Failure(error) => panic!("{error:?}"),
                ProviderFrame::Classified(error) => panic!("{error:?}"),
                _ => {}
            }
        }
        panic!("no thread reply")
    };
    tokio::time::timeout(Duration::from_secs(8), read)
        .await
        .unwrap()
}

#[tokio::test]
async fn restores_the_thread_suffix_in_a_new_native_host() {
    let script = Script::start();
    let root = script.base.strip_suffix("/v1").unwrap();
    let hub = || {
        native_providers(
            ProviderConfig {
                accounts: Default::default(),
                providers: vec![ConfiguredProvider {
                    id: "anthropic".into(),
                    base_url: Some(format!("{root}/thread-restart/v1")),
                    api_key: Some("fixture-secret-not-for-storage".into()),
                    models: vec![ConfiguredModel {
                        name: "script-chat".into(),
                        ..Default::default()
                    }],
                    ..Default::default()
                }],
                default_models: DefaultModels {
                    default_provider: Some("anthropic".into()),
                    default_model: Some("script-chat".into()),
                    ..Default::default()
                },
                suppressed: PRESETS
                    .iter()
                    .filter(|p| p.id != "anthropic")
                    .map(|p| p.id.into())
                    .collect(),
            },
            NativeOptions::new(script.home.clone()),
        )
    };
    let session = "a32ccd18-7168-4c36-b110-32b8b2f439b2";
    let user = text_message(Role::User, "First thread request.");
    let first = hub();
    let reply = request_thread(&first, session, vec![user.clone()]).await;
    assert_eq!(
        reply.continuation.response_id.as_deref(),
        Some("msg_script")
    );
    drop(first);
    // A cursor belongs to one account; the primary's id names it too.
    let key = format!(
        "{session}@{}",
        vis_llm::native::accounts::first_id("anthropic")
    );
    let row = fs::read_to_string(script.home.join("provider-threads").join(key)).unwrap();
    assert!(row.contains("msg_script"));
    for private in [
        "fixture-secret-not-for-storage",
        "First thread request.",
        "scripted provider",
    ] {
        assert!(!row.contains(private));
    }
    let assistant = Message {
        role: Role::Assistant,
        parts: reply.parts,
        origin: reply.route.map(Into::into),
        finish: reply.finish,
    };
    let next = hub();
    let reply = request_thread(
        &next,
        session,
        vec![
            user,
            assistant,
            text_message(Role::User, "Next thread request."),
        ],
    )
    .await;
    assert_eq!(
        reply.continuation.response_id.as_deref(),
        Some("msg_script")
    );
}

/// A step does not wait for the disk to keep what it learned.
#[tokio::test]
async fn learned_token_factors_work_at_once_and_reach_the_disk_when_the_host_stops() {
    let script = Script::start();
    let text = format!("Script text turn.{}", " More words.".repeat(200));
    let estimate = async |hub: &vis_llm::native::NativeProviders| {
        let ask = vec![text_message(Role::User, &text)];
        let reply = request_thread(hub, "session", ask).await;
        reply.continuation.estimated_input_tokens.unwrap()
    };
    let hub = script.hub("openai-compatible-chat", None);
    let before = estimate(&hub).await;
    let learned = estimate(&hub).await;
    assert!(learned * 3 < before, "{learned} {before}");
    let file = script.home.join("token-calibration.json");
    assert!(!file.exists());
    hub.driver.save_calibration();
    assert!(file.exists());
    let next = script.hub("openai-compatible-chat", None);
    assert_eq!(estimate(&next).await, learned);
}

#[tokio::test]
async fn session_preview_skips_rejected_credentials_until_reconnected() {
    let script = Script::start();
    let hub = script.hub("openai-compatible-chat", Some("limited"));
    let status = |id: &str, state| {
        let status = AuthStatus::new(state, state != AuthState::Rejected);
        hub.driver
            .record_probe(id.into(), ProbeKey::default(), status);
    };
    status("unavailable", AuthState::Rejected);
    status("scripted", AuthState::Degraded);
    assert_eq!(
        hub.routing.preview_fallback(None).unwrap().provider,
        "scripted"
    );
    let trace = Turn::default();
    let result = run(&trace, &hub, "Script text turn.", &Cancel::default()).await;
    assert!(matches!(result, RunResult::Terminal(out) if out.status == Status::Completed));
    assert!(trace.retries().is_empty());
    status("scripted", AuthState::Rejected);
    assert!(hub.routing.preview_fallback(None).is_none());
    status("scripted", AuthState::Verified);
    status("unavailable", AuthState::Verified);
    assert!(hub.routing.preview_fallback(None).is_none());
}

#[tokio::test]
async fn transient_failures_retry_before_using_the_second_provider() {
    let script = Script::start();
    for (mode, category) in [
        ("limited", Category::RateLimited),
        ("overload", Category::GatewayUnavailable),
    ] {
        let trace = Turn::default();
        let hub = script.hub("openai-compatible-chat", Some(mode));
        let configured = hub.routing.default_model().await.unwrap();
        let result = run(&trace, &hub, "Script text turn.", &Cancel::default()).await;
        let RunResult::Terminal(out) = result else {
            panic!("{mode} {result:?}")
        };
        assert_eq!(out.status, Status::Completed, "{mode}: {:?}", out.error);
        assert!(
            json!(out.content)
                .to_string()
                .contains("Hello from the scripted provider.")
        );
        {
            let retries = trace.retries();
            let [retry] = &retries[..] else {
                panic!("{mode}: {retries:?}")
            };
            assert_eq!(retry["reason"], json!(category));
            assert_eq!(retry["delay_ms"], 10);
            assert_eq!(
                (&retry["attempt"], &retry["max_retries"]),
                (&json!(1), &json!(1))
            );
            assert!(retry["error"]["message"].is_string());
            let records = trace.records.lock();
            let step = records
                .iter()
                .find_map(|record| match record {
                    Record::Step(step) => Some(step),
                    _ => None,
                })
                .unwrap();
            assert!(step.is_llm_fallback());
            assert_eq!(
                step.selected_route.as_ref().unwrap().provider,
                "unavailable"
            );
            assert_eq!(step.assistant.origin.as_ref().unwrap().provider, "scripted");
            let events = json!(step.routing_trace);
            assert_eq!(events.as_array().map(Vec::len), Some(1));
            let event = &events[0];
            assert_eq!(event["event/type"], "llm.routing/provider-fallback");
            assert_eq!(event["from-provider"], "unavailable");
            assert_eq!(event["to-provider"], "scripted");
            assert_eq!(
                event["reason"],
                if mode == "limited" {
                    "rate-limit-budget-exhausted"
                } else {
                    "transient-error"
                }
            );
            assert_eq!(
                hub.routing.route_available("unavailable"),
                mode != "limited"
            );
            assert!(hub.routing.route_available("scripted"));
        }
        if mode == "limited" {
            // The cooled route sends nothing; the trace still names the fallback.
            let again = Turn::default();
            let result = run(&again, &hub, "Script text turn.", &Cancel::default()).await;
            assert!(matches!(result, RunResult::Terminal(_)), "{result:?}");
            let records = again.records.lock();
            let step = records
                .iter()
                .find_map(|record| match record {
                    Record::Step(step) => Some(step),
                    _ => None,
                })
                .unwrap();
            assert!(step.is_llm_fallback());
            let events = json!(step.routing_trace);
            assert_eq!(events.as_array().map(Vec::len), Some(1), "{events}");
            assert_eq!(events[0]["reason"], "provider-unavailable");
            assert_eq!(events[0]["from-provider"], "unavailable");
            assert_eq!(events[0]["to-provider"], "scripted");
        }
        assert_eq!(configured.provider, "unavailable");
        for preferred in [None, Some(&configured)] {
            let preview = hub.routing.preview_fallback(preferred);
            assert_eq!(
                preview.as_ref().map(|p| p.provider.as_str()),
                (mode == "limited").then_some("scripted")
            );
        }
    }
}

/// The turn fails with the network error of its own route. The second provider gets no request.
#[tokio::test]
async fn a_dropped_connection_fails_the_turn_without_a_second_provider() {
    let script = Script::start();
    let trace = Turn::default();
    let hub = script.hub("openai-compatible-chat", Some("drop"));
    let result = run(&trace, &hub, "Script text turn.", &Cancel::default()).await;
    let RunResult::Terminal(out) = result else {
        panic!("{result:?}")
    };
    assert_eq!(out.status, Status::Failed);
    assert_eq!(trace.retries().len(), 1);
    let content = json!(out.content);
    assert_eq!(content[0]["code"], "provider_transport");
    assert_eq!(content[0]["provider"], "unavailable");
    assert!(hub.routing.route_available("unavailable"));
}

#[tokio::test]
async fn rejected_refresh_fails_the_step_with_the_recorded_error() {
    use vis_llm::native::native_providers_with_http;
    use vis_llm_providers::ports::{HttpPort, HttpRequest, HttpResponse, PortError};

    struct Offline;
    impl HttpPort for Offline {
        fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            panic!("a recorded rejection must stop before a model request")
        }
    }
    let home = tempfile::tempdir().unwrap();
    fs::write(
        auth_path(home.path(), "anthropic-coding-plan"),
        br#"{"reauth_required":true}"#,
    )
    .unwrap();
    let id = "anthropic-coding-plan";
    let model = "claude-sonnet-5-5";
    let hub = native_providers_with_http(
        ProviderConfig {
            accounts: Default::default(),
            providers: vec![ConfiguredProvider {
                id: id.into(),
                models: vec![ConfiguredModel {
                    name: model.into(),
                    options: ModelOptions {
                        is_tools_supported: Some(true),
                        ..ModelOptions::default()
                    },
                    ..ConfiguredModel::default()
                }],
                ..ConfiguredProvider::default()
            }],
            default_models: DefaultModels {
                default_provider: Some(id.into()),
                default_model: Some(model.into()),
                ..DefaultModels::default()
            },
            suppressed: PRESETS
                .iter()
                .filter(|p| p.id != id)
                .map(|p| p.id.into())
                .collect(),
        },
        NativeOptions::new(home.path().to_owned()),
        Arc::new(Offline),
    );
    let trace = Turn::default();
    let RunResult::Terminal(out) = run(&trace, &hub, "Script text turn.", &Cancel::default()).await
    else {
        panic!("expected a terminal turn")
    };
    assert_eq!(out.status, Status::Failed);
    assert_eq!(json!(out.content)[0]["title"], "Sign-in required");
    let events = trace.events.lock();
    let updated = |event: &&Payload| event.kind() == Kind::StepUpdated;
    let payload = json!(events.iter().rfind(updated).unwrap());
    assert_schema("gateway", "step_updated_payload", &payload);
    let step = &payload["step"];
    assert_eq!(step["status"], "failed");
    let recorded: Value = serde_json::from_str(include_str!(
        "../../../../tests/providers/reauthentication.json"
    ))
    .unwrap();
    for key in ["type", "message"] {
        assert_eq!(step["error"][key], recorded["failure"][key], "{key}");
    }
    assert_eq!(step["error"]["data"]["retryable"], false);
}

/// What a client reads from a provider route.
async fn answer(
    routes: &dyn ProviderRoutes,
    op: ProviderOp,
    target: ProviderTarget,
) -> Result<Value, ApiError> {
    Ok(json!(routes.provider(op, target).await?))
}

#[derive(Default)]
struct Changes(Lock<Vec<ConfigChange>>);
impl HostHooks for Changes {
    fn change(&self, change: ConfigChange) -> ApiFuture<'_, ()> {
        self.0.lock().push(change);
        Box::pin(async { Ok(()) })
    }
}

#[tokio::test]
async fn native_routes_validate_with_the_same_fleet_and_credential_state() {
    let script = Script::start();
    let changes = Arc::new(Changes::default());
    let mut options = NativeOptions::new(script.home.clone());
    options.hooks = changes.clone();
    let hub = native_providers(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: "route-test".into(),
                base_url: Some(script.base.clone()),
                ..ConfiguredProvider::default()
            }],
            suppressed: PRESETS.iter().map(|p| p.id.into()).collect(),
            ..ProviderConfig::default()
        },
        options,
    );
    let id = "route-test";
    let request = |op, schema| {
        let routes = &hub.routes;
        async move {
            let response = json!(
                routes
                    .provider(op, ProviderTarget::primary(id))
                    .await
                    .unwrap()
            );
            assert_schema("gateway", schema, &response);
            response
        }
    };
    request(ProviderOp::Presets, "provider_presets").await;
    request(
        ProviderOp::Add(ProviderAdd {
            base_url: Some(script.base.clone()),
            ..ProviderAdd::new("lmstudio".into())
        }),
        "router_fleet",
    )
    .await;
    let start = request(ProviderOp::AuthStart(None), "provider_auth").await;
    request(complete(&start, "example-key"), "provider_auth").await;
    let status = request(ProviderOp::Status, "provider_status").await;
    assert_eq!(status["status"]["auth_state"], "verified");
    let catalog = request(ProviderOp::Catalog, "models_catalog").await;
    let listed = catalog["models"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["provider"] == id && row["name"] == "script-chat")
        .unwrap();
    let limits = request(ProviderOp::Limits, "provider_limits").await;
    assert_eq!(limits["report"]["status"], "unknown-provider");
    assert_eq!(
        limits["report"]["dynamic"]["note"],
        "Provider is not registered."
    );
    assert_eq!(listed["limits"]["dynamic"], limits["report"]["dynamic"]);
    request(
        ProviderOp::Select(RouterEdit {
            role: RouterRole::Thinking,
            provider: id.into(),
            setting: ThinkingSetting::ReasoningLevel,
            value: Some("high".to_owned()).into(),
        }),
        "router_fleet",
    )
    .await;
    let fleet = json!(hub.routing.snapshot(Probe::None).await.unwrap());
    assert_schema("gateway", "router_fleet", &fleet);
    assert!(fleet.to_string().contains("script-chat"));
    let configured = fleet["providers"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == id)
        .unwrap();
    assert_eq!(configured["limits"]["dynamic"], limits["report"]["dynamic"]);
    assert_eq!(
        configured["model_details"][0]["is_reasoning_effort_configurable"],
        false
    );
    assert!(!fleet.to_string().contains("example-key"));
    request(ProviderOp::Logout(None), "provider_auth").await;
    let status = request(ProviderOp::Status, "provider_status").await;
    assert_eq!(status["status"]["is_authenticated"], false);
    request(ProviderOp::Remove, "router_fleet").await;
    assert_eq!(
        hub.driver
            .fleet()
            .iter()
            .map(|p| p.id.as_str())
            .collect::<Vec<_>>(),
        ["lmstudio"]
    );
    assert!(matches!(
        changes.0.lock().as_slice(),
        [
            ConfigChange::Add(_),
            ConfigChange::Key(_, Some(_)),
            ConfigChange::Thinking(_),
            ConfigChange::Key(_, None),
            ConfigChange::Remove(_)
        ]
    ));
}

/// A fake HTTP port: `answer` gives each reply, and the requests are kept.
mod fake {
    use serde_json::Value;
    use std::{
        pin::Pin,
        task::{Context, Poll},
    };
    use vis_codec::lock::Lock;
    use vis_llm_providers::ports::{
        Abort, BoxFuture, ByteStream, Header, Headers, HttpPort, HttpRequest, HttpResponse,
        PortError,
    };

    struct Bytes(Option<Vec<u8>>);
    impl ByteStream for Bytes {
        fn poll_chunk(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
            Poll::Ready(self.0.take().map(Ok))
        }
    }
    struct Close;
    impl Abort for Close {
        fn abort(&self) {}
    }
    pub struct Http<F> {
        pub seen: Lock<Vec<HttpRequest>>,
        answer: F,
    }
    impl<F: Fn(&HttpRequest) -> (u16, Value)> Http<F> {
        pub fn new(answer: F) -> Self {
            Self {
                seen: Lock::default(),
                answer,
            }
        }
    }
    impl<F: Fn(&HttpRequest) -> (u16, Value) + Send + Sync> HttpPort for Http<F> {
        fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            let (status, reply) = (self.answer)(&request);
            self.seen.lock().push(request);
            Box::pin(async move {
                Ok(HttpResponse {
                    status,
                    headers: Headers::from([(Header::ContentType, "application/json".into())]),
                    chunks: Box::pin(Bytes(Some(reply.to_string().into_bytes()))),
                    abort: Box::new(Close),
                })
            })
        }
    }
}

fn alibaba_fixture() -> Value {
    serde_json::from_str(include_str!(
        "../../../../contract/fixtures/alibaba-console.json"
    ))
    .unwrap()
}

#[tokio::test]
async fn alibaba_retries_a_transient_quota_read_once() {
    let home = tempfile::tempdir().unwrap();
    let id = "alibaba-token-plan";
    let calls = std::sync::atomic::AtomicUsize::new(0);
    let http = Arc::new(fake::Http::new(move |request| {
        if request.url.contains("/generateAccessToken") {
            return (200, json!({"cliAccessToken":"opaque-token"}));
        }
        calls.fetch_add(1, Ordering::SeqCst);
        match calls.load(Ordering::SeqCst) {
            1 => (503, json!({})),
            2 => (200, json!({"per5HourPercentage":0.25})),
            _ => panic!("unexpected retry"),
        }
    }));
    let hub = vis_llm::native::native_providers_with_http(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: id.into(),
                options: ProviderOptions {
                    access_key_id: Some("test".into()),
                    access_key_secret: Some("secret".into()),
                    ..ProviderOptions::default()
                },
                ..ConfiguredProvider::default()
            }],
            ..ProviderConfig::default()
        },
        NativeOptions::new(home.path().to_owned()),
        http.clone(),
    );
    let limits = json!(
        hub.routes
            .provider(ProviderOp::Limits, ProviderTarget::primary(id))
            .await
            .unwrap()
    );
    assert_eq!(limits["report"]["status"], "ok", "{limits}");
    assert_eq!(http.seen.lock().len(), 3);
}

#[tokio::test]
async fn alibaba_config_access_key_reads_the_plan_quota_and_the_prompt_asks_only_the_key() {
    use vis_llm::native::native_providers_with_http;
    let fixture = alibaba_fixture();
    let usage = fixture["usage"][0]["reply"].clone();
    let console = move |request: &vis_llm_providers::ports::HttpRequest| {
        if request.url.contains("/generateAccessToken") {
            (200, json!({"cliAccessToken":"opaque-token"}))
        } else if request.url.contains("/cli/api.json") {
            (200, usage.clone())
        } else {
            (404, json!({}))
        }
    };

    let home = tempfile::tempdir().unwrap();
    let id = "alibaba-coding-plan";
    let changes = Arc::new(Changes::default());
    let http = Arc::new(fake::Http::new(console));
    let mut options = NativeOptions::new(home.path().to_owned());
    options.hooks = changes.clone();
    let pair = [
        ("access_key_id", "LTAI-test"),
        ("access_key_secret", "secret-value"),
    ];
    let hub = native_providers_with_http(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: id.into(),
                options: ProviderOptions {
                    access_key_id: Some(pair[0].1.into()),
                    access_key_secret: Some(pair[1].1.into()),
                    ..ProviderOptions::default()
                },
                ..ConfiguredProvider::default()
            }],
            suppressed: PRESETS
                .iter()
                .filter(|p| p.id != id)
                .map(|p| p.id.into())
                .collect(),
            ..ProviderConfig::default()
        },
        options,
        http.clone(),
    );
    let routes = &hub.routes;
    let start = json!(
        routes
            .provider(ProviderOp::AuthStart(None), ProviderTarget::primary(id))
            .await
            .unwrap()
    );
    assert_schema("gateway", "provider_auth", &start);
    assert_eq!(start["kind"], "api-key");
    // The plan quota comes from Connect cloud or the config entry, so the
    // API key prompt asks for the key alone.
    assert!(start.get("fields").is_none(), "{start}");
    routes
        .provider(complete(&start, "sk-test"), ProviderTarget::primary(id))
        .await
        .unwrap();
    let limits = json!(
        routes
            .provider(ProviderOp::Limits, ProviderTarget::primary(id))
            .await
            .unwrap()
    );
    assert_schema("gateway", "provider_limits", &limits);
    assert_eq!(limits["report"]["status"], "ok");
    // The shared presentation ranks the rows; their set is the console's.
    let mut ids: Vec<_> = limits["report"]["dynamic"]["limits"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["id"].as_str().unwrap().to_owned())
        .collect();
    ids.sort();
    assert_eq!(
        ids,
        [
            "alibaba-coding-plan-5h",
            "alibaba-coding-plan-7d",
            "alibaba-coding-plan-month"
        ]
    );
    {
        let seen = http.seen.lock();
        let token = seen
            .iter()
            .position(|r| r.url.contains("/generateAccessToken"))
            .unwrap();
        let console = seen
            .iter()
            .position(|r| r.url.contains("/cli/api.json"))
            .unwrap();
        assert!(token < console);
        assert!(
            seen[token]
                .url
                .starts_with("https://modelstudio.ap-southeast-1.aliyuncs.com/")
        );
        assert!(
            seen[token]
                .headers
                .get(Header::Authorization)
                .unwrap()
                .starts_with("ACS3-HMAC-SHA256 Credential=LTAI-test,")
        );
        assert!(
            seen[console]
                .url
                .starts_with("https://bailian-singapore-cs.alibabacloud.com/")
        );
        assert_eq!(
            seen[console].headers.get(Header::Authorization).unwrap(),
            "Bearer opaque-token"
        );
    }
    let fleet = json!(hub.routing.snapshot(Probe::None).await.unwrap());
    assert!(!fleet.to_string().contains("secret-value"));
    routes
        .provider(ProviderOp::Logout(None), ProviderTarget::primary(id))
        .await
        .unwrap();
    let saved: Vec<_> = changes
        .0
        .lock()
        .iter()
        .filter_map(|change| match change {
            ConfigChange::Key(_, key) => Some((None, key.is_some())),
            ConfigChange::Secret(_, field, value) => Some((Some(*field), value.is_some())),
            _ => None,
        })
        .collect();
    assert_eq!(
        saved,
        [
            (None, true),
            (None, false),
            (Some(SecretField::AccessKeyId), false),
            (Some(SecretField::AccessKeySecret), false),
        ]
    );
}

/// One Alibaba plan, alone in a fleet, over the fake HTTP port `http`.
fn alibaba_hub<H: vis_llm_providers::ports::HttpPort + 'static>(
    home: &std::path::Path,
    id: &str,
    http: Arc<H>,
) -> vis_llm::native::NativeProviders {
    let mut options = NativeOptions::new(home.to_owned());
    // No loopback listener: the person pastes the final browser URL.
    options.bind_callback = Arc::new(|_| Box::pin(async { None }));
    vis_llm::native::native_providers_with_http(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: id.into(),
                ..ConfiguredProvider::default()
            }],
            suppressed: PRESETS
                .iter()
                .filter(|p| p.id != id)
                .map(|p| p.id.into())
                .collect(),
            ..ProviderConfig::default()
        },
        options,
        http,
    )
}

/// The next step of the sign-in that `start` answered.
fn step(start: &Value, step: SignInStep) -> ProviderOp {
    ProviderOp::AuthStep {
        flow_id: start["flow_id"].as_str().unwrap().into(),
        step,
    }
}

fn complete(start: &Value, input: &str) -> ProviderOp {
    let input = Some(input.into());
    step(
        start,
        SignInStep::Complete {
            input,
            confirm: None,
        },
    )
}

/// The international console sign-in file, shared by both Alibaba plans.
fn console_intl(home: &std::path::Path) -> std::path::PathBuf {
    let path = vis_llm::native::accounts::dir(home, "alibaba-cloud").join("intl.json");
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    path
}

#[tokio::test]
async fn alibaba_cloud_sign_in_reads_the_plan_quota_without_an_access_key() {
    let fixture = alibaba_fixture();
    let grant = fixture["oauth"]["tokens"][0]["reply"].clone();
    let mut sts = fixture["oauth"]["exchanges"][0]["reply"].clone();
    sts["Expiration"] = json!("2099-01-01T00:00:00Z");
    let usage = fixture["usage"][0]["reply"].clone();
    let http = Arc::new(fake::Http::new(move |request| {
        let url = request.url.as_str();
        if url == "https://oauth.alibabacloud.com/v1/token" {
            (200, grant.clone())
        } else if url == "https://oauth.alibabacloud.com/v1/exchange" {
            (200, sts.clone())
        } else if url == "https://oauth.alibabacloud.com/v1/revoke" {
            (200, json!({}))
        } else if url.contains("/generateAccessToken") {
            (200, json!({"cliAccessToken":"opaque-token"}))
        } else if url.contains("/cli/api.json") {
            (200, usage.clone())
        } else {
            (404, json!({}))
        }
    }));
    let home = tempfile::tempdir().unwrap();
    let id = "alibaba-coding-plan";
    let hub = alibaba_hub(home.path(), id, http.clone());
    let routes = &hub.routes;
    let call = |op| answer(routes.as_ref(), op, ProviderTarget::primary(id));
    let console = Some(SignInPurpose::Console);

    let status = call(ProviderOp::Status).await.unwrap();
    assert_eq!(status["status"]["console"], "available");
    let start = call(ProviderOp::AuthStart(console)).await.unwrap();
    assert_schema("gateway", "provider_auth", &start);
    assert_eq!(start["kind"], "pkce");
    assert_eq!(start["purpose"], "console");
    assert_eq!(start["callback_mode"], "manual");
    assert_eq!(
        start["redirect_uri"],
        "http://127.0.0.1:12345/oauth/callback"
    );
    let url = start["url"].as_str().unwrap();
    assert!(url.starts_with("https://signin.alibabacloud.com/oauth2/v1/auth?"));
    let state = url
        .split(['?', '&'])
        .find_map(|pair| pair.strip_prefix("state="))
        .unwrap();
    let wrong = format!("http://127.0.0.1:12345/oauth/callback?code=c-1&state={state}x");
    assert!(call(complete(&start, &wrong)).await.is_err());
    let back = format!("http://127.0.0.1:12345/oauth/callback?code=c-1&state={state}");
    call(complete(&start, &back)).await.unwrap();
    assert!(console_intl(home.path()).exists());
    let status = call(ProviderOp::Status).await.unwrap();
    assert_eq!(status["status"]["console"], "linked");

    let limits = call(ProviderOp::Limits).await.unwrap();
    assert_schema("gateway", "provider_limits", &limits);
    assert_eq!(limits["report"]["status"], "ok");
    assert_eq!(
        limits["report"]["dynamic"]["limits"]
            .as_array()
            .unwrap()
            .len(),
        3
    );
    {
        let seen = http.seen.lock();
        let code = &seen[0];
        assert_eq!(code.url, "https://oauth.alibabacloud.com/v1/token");
        let body = String::from_utf8_lossy(&code.body);
        assert!(body.contains("grant_type=authorization_code") && body.contains("code=c-1"));
        let exchange = seen
            .iter()
            .find(|r| r.url.ends_with("/v1/exchange"))
            .unwrap();
        assert_eq!(
            exchange.headers.get(Header::Authorization).unwrap(),
            "Bearer at-1"
        );
        let token = seen
            .iter()
            .find(|r| r.url.contains("/generateAccessToken"))
            .unwrap();
        assert!(
            token
                .headers
                .get(Header::Authorization)
                .unwrap()
                .starts_with("ACS3-HMAC-SHA256 Credential=STS.test-id,")
        );
        assert_eq!(
            token.headers.get(Header::AcsToken).unwrap(),
            "sts-token-0001"
        );
    }

    let out = call(ProviderOp::Logout(console)).await.unwrap();
    assert_eq!(out["status"], "logged-out");
    assert!(!console_intl(home.path()).exists());
    let revoke = http.seen.lock().iter().any(|r| {
        r.url.ends_with("/v1/revoke") && String::from_utf8_lossy(&r.body).contains("token=rt-1")
    });
    assert!(revoke);
    let status = call(ProviderOp::Status).await.unwrap();
    assert_eq!(status["status"]["console"], "available");
}

#[tokio::test]
async fn a_revoked_alibaba_cloud_sign_in_asks_to_connect_again() {
    let refused = alibaba_fixture()["oauth"]["tokens"][3]["reply"].clone();
    let http = Arc::new(fake::Http::new(move |request| {
        if request.url.ends_with("/v1/token") {
            (400, refused.clone())
        } else {
            (404, json!({}))
        }
    }));
    let home = tempfile::tempdir().unwrap();
    let file = console_intl(home.path());
    // An access token that ended long ago: the read must refresh it first.
    fs::write(
        &file,
        json!({"access_token":"at-old","refresh_token":"rt-1","expires_at_ms":1}).to_string(),
    )
    .unwrap();
    let id = "alibaba-token-plan";
    let hub = alibaba_hub(home.path(), id, http.clone());
    let limits = json!(
        hub.routes
            .provider(ProviderOp::Limits, ProviderTarget::primary(id))
            .await
            .unwrap()
    );
    assert_eq!(limits["report"]["status"], "unauthenticated");
    assert!(
        limits["report"]["dynamic"]["note"]
            .as_str()
            .unwrap()
            .starts_with("Connect the Alibaba Cloud account again")
    );
    assert!(!file.exists());
    assert!(
        !http
            .seen
            .lock()
            .iter()
            .any(|r| r.url.ends_with("/v1/exchange"))
    );
}

/// Both Alibaba plans, alone in a fleet, over the fake HTTP port `http`.
fn alibaba_plans_hub<H: vis_llm_providers::ports::HttpPort + 'static>(
    home: &std::path::Path,
    http: Arc<H>,
) -> vis_llm::native::NativeProviders {
    let plans = ["alibaba-coding-plan", "alibaba-token-plan"];
    vis_llm::native::native_providers_with_http(
        ProviderConfig {
            providers: plans
                .iter()
                .map(|id| ConfiguredProvider {
                    id: (*id).into(),
                    ..ConfiguredProvider::default()
                })
                .collect(),
            suppressed: PRESETS
                .iter()
                .filter(|p| !plans.contains(&p.id))
                .map(|p| p.id.into())
                .collect(),
            ..ProviderConfig::default()
        },
        NativeOptions::new(home.to_owned()),
        http,
    )
}

#[tokio::test]
async fn a_console_refresh_on_one_plan_keeps_the_other_plan_signed_in() {
    let fixture = alibaba_fixture();
    let mut rotated = fixture["oauth"]["tokens"][0]["reply"].clone();
    rotated["access_token"] = json!("at-2");
    rotated["refresh_token"] = json!("rt-2");
    let refused = fixture["oauth"]["tokens"][3]["reply"].clone();
    let mut sts = fixture["oauth"]["exchanges"][0]["reply"].clone();
    sts["Expiration"] = json!("2099-01-01T00:00:00Z");
    let usage = fixture["usage"][0]["reply"].clone();
    // The refresh token turns once: after the first refresh only rt-2 works.
    let live = Arc::new(vis_codec::lock::Lock::new("rt-1".to_owned()));
    let http = Arc::new(fake::Http::new(move |request| {
        let url = request.url.as_str();
        let body = String::from_utf8_lossy(&request.body).into_owned();
        if url.ends_with("/v1/token") {
            let token = live.lock().clone();
            if body.contains(&format!("refresh_token={token}")) {
                *live.lock() = "rt-2".into();
                (200, rotated.clone())
            } else {
                (400, refused.clone())
            }
        } else if url.ends_with("/v1/exchange") {
            (200, sts.clone())
        } else if url.contains("/generateAccessToken") {
            (200, json!({"cliAccessToken":"opaque-token"}))
        } else if url.contains("/cli/api.json") {
            (200, usage.clone())
        } else {
            (404, json!({}))
        }
    }));
    let home = tempfile::tempdir().unwrap();
    // One sign-in, with an access token that ended long ago.
    let site = home.path().join("auth/alibaba-cloud");
    fs::create_dir_all(&site).unwrap();
    fs::write(
        site.join("intl.json"),
        json!({"access_token":"at-old","refresh_token":"rt-1","expires_at_ms":1}).to_string(),
    )
    .unwrap();
    let hub = alibaba_plans_hub(home.path(), http.clone());
    for id in ["alibaba-coding-plan", "alibaba-token-plan"] {
        let limits = json!(
            hub.routes
                .provider(ProviderOp::Limits, ProviderTarget::primary(id))
                .await
                .unwrap()
        );
        assert_eq!(limits["report"]["status"], "ok", "{id}: {limits}");
        let status = json!(
            hub.routes
                .provider(ProviderOp::Status, ProviderTarget::primary(id))
                .await
                .unwrap()
        );
        assert_eq!(status["status"]["console"], "linked", "{id}");
    }
}

#[tokio::test]
async fn the_catalog_and_the_picker_list_the_providers_in_one_order() {
    let home = tempfile::tempdir().unwrap();
    let hub = native_providers(
        ProviderConfig {
            suppressed: PRESETS.iter().map(|p| p.id.into()).collect(),
            ..ProviderConfig::default()
        },
        NativeOptions::new(home.path().to_path_buf()),
    );
    let get = |op, target| answer(hub.routes.as_ref(), op, target);
    let fleet = ProviderTarget::default;
    let catalog = get(ProviderOp::Catalog, fleet()).await.unwrap();
    assert_schema("gateway", "models_catalog", &catalog);
    let providers = catalog["providers"].as_array().unwrap();
    let rows = PRESETS
        .iter()
        .map(|preset| json!({"id":preset.id,"doc":null}));
    assert_eq!(*providers, rows.collect::<Vec<_>>());
    assert_eq!(catalog["models"], json!([]));

    let presets = get(ProviderOp::Presets, fleet()).await.unwrap();
    assert_schema("gateway", "provider_presets", &presets);
    let presets = presets["presets"].as_array().unwrap();
    assert_eq!(presets[0]["id"], "openai");
    let coding = presets
        .iter()
        .find(|row| row["id"] == "alibaba-coding-plan")
        .unwrap();
    assert_eq!(
        coding["models"],
        json!([
            "qwen3.7-max",
            "qwen3.7-plus",
            "qwen3.6-plus",
            "qwen3.6-flash",
            "glm-5"
        ])
    );

    let reset = ProviderOp::ResetCredits(CreditReset {
        account_id: "acct".into(),
        idempotency_key: "once".into(),
    });
    let missing = get(reset, ProviderTarget::primary("unregistered"))
        .await
        .unwrap_err();
    assert_eq!(missing.status, 404);
    assert_eq!(
        missing.envelope()["error"],
        json!({
            "type":"unknown-provider", "message":"Provider is not registered."
        })
    );
    let missing = hub
        .routing
        .validate_pin(vis_gateway_core::store::ModelPin {
            provider: "unregistered".into(),
            model: "example".into(),
        })
        .await
        .unwrap_err();
    assert_eq!(missing.status, 400);
    assert_eq!(missing.envelope()["error"]["is_public"], true);

    let limits = get(ProviderOp::Limits, ProviderTarget::primary("unregistered"))
        .await
        .unwrap();
    assert_schema("gateway", "provider_limits", &limits);
    assert_eq!(limits["report"]["status"], "unknown-provider");
    assert_eq!(
        limits["report"]["dynamic"],
        json!({"limits":[],"note":"Provider is not registered."})
    );

    let local = get(ProviderOp::Limits, ProviderTarget::primary("ollama"))
        .await
        .unwrap();
    assert_schema("gateway", "provider_limits", &local);
    assert_eq!(local["report"]["status"], "unsupported");
    assert_eq!(
        local["report"]["dynamic"],
        json!({"limits":[],"note":"Provider does not expose limit metadata."})
    );
}

// Codex lists far more than it chats: crossed-out names such as codex-auto-review
// and gpt-reserve reached the picker and the router before this filter.
#[tokio::test]
async fn codex_catalog_and_picker_hide_crossed_out_models() {
    let home = tempfile::tempdir().unwrap();
    let names = [
        "gpt-6.3-astra",
        "codex-auto-review",
        "gpt-reserve",
        "gpt-6-luna",
    ];
    let hub = native_providers(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: "openai-codex".into(),
                models: names
                    .map(|name| ConfiguredModel {
                        name: name.into(),
                        ..ConfiguredModel::default()
                    })
                    .to_vec(),
                ..ConfiguredProvider::default()
            }],
            ..ProviderConfig::default()
        },
        NativeOptions::new(home.path().to_path_buf()),
    );
    let catalog = json!(
        hub.routes
            .provider(ProviderOp::Catalog, ProviderTarget::default())
            .await
            .unwrap()
    );
    assert_schema("gateway", "models_catalog", &catalog);
    let listed: Vec<_> = catalog["models"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|row| row["provider"] == "openai-codex")
        .map(|row| row["name"].clone())
        .collect();
    assert_eq!(listed, vec![json!("gpt-6.3-astra"), json!("gpt-6-luna")]);

    let picker = json!(hub.routing.snapshot(Probe::None).await.unwrap());
    let rows = picker["providers"].as_array().unwrap();
    let codex = rows.iter().find(|row| row["id"] == "openai-codex").unwrap();
    assert_eq!(codex["models"], json!(["gpt-6.3-astra", "gpt-6-luna"]));
}

/// The choice of a model is the place to refuse it: later a turn has only an error to give.
#[tokio::test]
async fn a_chosen_model_must_exist() {
    let home = tempfile::tempdir().unwrap();
    let served = Arc::new(Lock::new(vec!["listed"]));
    let http = {
        let served = served.clone();
        Arc::new(fake::Http::new(
            move |request: &vis_llm_providers::ports::HttpRequest| {
                if request.url.contains("z.ai") {
                    return (500, Value::Null);
                }
                let rows: Vec<_> = served.lock().iter().map(|id| json!({"id":id})).collect();
                (200, json!({"data":rows}))
            },
        ))
    };
    let provider = |id: &str, base_url: Option<&str>| ConfiguredProvider {
        id: id.into(),
        api_key: Some("one".into()),
        base_url: base_url.map(Into::into),
        ..ConfiguredProvider::default()
    };
    let hub = vis_llm::native::native_providers_with_http(
        ProviderConfig {
            providers: vec![
                provider("opencode-go", None),
                provider("anthropic-coding-plan", None),
                provider("zai", None),
                provider("own-server", Some("http://own.test/v1")),
            ],
            ..ProviderConfig::default()
        },
        NativeOptions::new(home.path().to_owned()),
        http.clone(),
    );
    let choose = async |provider: &str, model: &str| {
        hub.routing
            .validate_pin(vis_gateway_core::store::ModelPin {
                provider: provider.into(),
                model: model.into(),
            })
            .await
    };
    for (provider, model) in [
        ("opencode-go", "listed"),
        ("anthropic-coding-plan", "claude-opus-5-6"),
        // The provider did not give its list, so only a turn can tell.
        ("zai", "glm-new"),
        // An own server can serve names that it does not list.
        ("own-server", "my-model"),
        // A client can name the provider alone.
        ("opencode-go", ""),
    ] {
        assert!(choose(provider, model).await.is_ok(), "{provider}/{model}");
    }
    for provider in ["opencode-go", "anthropic-coding-plan"] {
        let error = choose(provider, "no-such-model").await.unwrap_err();
        assert_eq!(error.status, 400);
        assert_eq!(
            error.envelope()["error"],
            json!({
                "type":"unknown-model", "is_public":true, "provider_id":provider,
                "model":"no-such-model",
                "message":format!("{provider} does not offer the model no-such-model.")
            })
        );
    }

    // The provider added a model after Vis read its list.
    served.lock().push("new-model");
    assert!(choose("opencode-go", "new-model").await.is_ok());
    let reads = http.seen.lock().len();
    assert!(choose("opencode-go", "new-model").await.is_ok());
    assert_eq!(
        http.seen.lock().len(),
        reads,
        "a listed model costs no request"
    );
}

#[tokio::test]
async fn account_routes_add_sign_in_read_and_sign_out_one_account() {
    let home = tempfile::tempdir().unwrap();
    let id = "opencode-go";
    let http = Arc::new(fake::Http::new(
        |_: &vis_llm_providers::ports::HttpRequest| (200, json!({"data":[]})),
    ));
    let changes = Arc::new(Changes::default());
    let mut options = NativeOptions::new(home.path().to_owned());
    options.hooks = changes.clone();
    let hub = vis_llm::native::native_providers_with_http(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: id.into(),
                api_key: Some("one".into()),
                ..ConfiguredProvider::default()
            }],
            ..ProviderConfig::default()
        },
        options,
        http.clone(),
    );
    let call = |op| answer(hub.routes.as_ref(), op, ProviderTarget::primary(id));
    let add = |label: &str| ProviderOp::AddAccount {
        label: label.into(),
    };
    let added = call(add("private")).await.unwrap();
    assert_schema("gateway", "provider_account", &added);
    assert_eq!(added["is_primary"], false);
    assert_eq!(added["status"]["auth_state"], "signed_out");
    let account = added["account"].as_str().unwrap().to_owned();
    assert!(matches!(
        changes.0.lock().last(),
        Some(ConfigChange::Accounts(kind, rows)) if kind == id && rows.len() == 2 && rows[1].account == account
    ));
    let twice = call(add("private")).await.unwrap_err();
    assert_eq!(twice.status, 400);
    let err = hub
        .routes
        .provider(add("x"), ProviderTarget::primary("nope"))
        .await
        .unwrap_err();
    assert_eq!(err.status, 404);
    let named = |account: &str| ProviderTarget {
        account: Some(account.into()),
        ..ProviderTarget::primary(id)
    };
    let on = |op| answer(hub.routes.as_ref(), op, named(&account));
    let status = on(ProviderOp::Status).await.unwrap();
    assert_schema("gateway", "provider_status", &status);
    assert_eq!(status["status"]["auth_state"], "signed_out");
    let unknown = named("00000000-0000-4000-8000-000000000000");
    let unknown = hub.routes.provider(ProviderOp::Status, unknown);
    let unknown = unknown.await.unwrap_err();
    assert_eq!(unknown.status, 404);

    // A flow of the primary is unknown on the account path.
    let primary = call(ProviderOp::AuthStart(None)).await.unwrap();
    let err = on(step(&primary, SignInStep::Poll)).await.unwrap_err();
    assert_eq!(err.status, 404);

    let start = on(ProviderOp::AuthStart(None)).await.unwrap();
    assert_schema("gateway", "provider_auth", &start);
    assert_eq!(start["kind"], "api-key");
    let done = on(complete(&start, "two")).await.unwrap();
    assert_eq!(done["status"], "ok");
    // A models setting can name each of the two accounts, but not one that is gone.
    let primary = hub.routing.primary_account(id).unwrap();
    assert_ne!(primary, account);
    let gone = "00000000-0000-4000-8000-000000000000";
    let named = [primary.as_str(), account.as_str(), gone];
    let free = named.map(|account| hub.routing.account_available(id, account));
    assert_eq!(free, [true, true, false]);
    let file = vis_llm::native::accounts::file(home.path(), id, &account);
    assert!(fs::read_to_string(&file).unwrap().contains("two"));
    assert!(
        !auth_path(home.path(), id).exists(),
        "the primary key stays in settings"
    );

    let fleet = json!(hub.routing.snapshot(Probe::All).await.unwrap());
    let row = fleet["providers"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == id)
        .unwrap();
    let accounts = row["accounts"].as_array().unwrap();
    assert_eq!(accounts.len(), 2);
    for row in accounts {
        assert_schema("gateway", "provider_account", row);
    }
    assert_eq!(accounts[0]["is_primary"], true);
    assert_eq!(accounts[1]["account"], account.as_str());
    assert_eq!(accounts[1]["label"], "private");
    assert_eq!(accounts[1]["status"]["is_authenticated"], true, "{row}");

    let limits = on(ProviderOp::Limits).await.unwrap();
    assert_schema("gateway", "provider_limits", &limits);
    let out = on(ProviderOp::Logout(None)).await.unwrap();
    assert_eq!(out["status"], "logged-out");
    assert!(!file.exists());
    let status = on(ProviderOp::Status).await.unwrap();
    assert_eq!(status["status"]["auth_state"], "signed_out");
    let primary = call(ProviderOp::Status).await.unwrap();
    assert_eq!(primary["status"]["is_authenticated"], true, "{primary}");
}
