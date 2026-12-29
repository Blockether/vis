use super::*;
use std::sync::atomic::Ordering;
use vis_llm_providers::ports::Header;
use vis_llm_providers::{canonical::ToolDefinition, ports::Method};

struct Key(&'static str);

impl Credentials for Key {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some(self.0.into()),
                ..Resolved::default()
            })
        })
    }
}

#[derive(Default)]
struct CountTimeout(AtomicU64);

impl TimerPort for CountTimeout {
    fn sleep_ms(&self, ms: u64) -> BoxFuture<'_, ()> {
        if ms == 10_000 {
            Box::pin(async move { self.0.store(ms, Ordering::SeqCst) })
        } else {
            Box::pin(pending())
        }
    }
}

const MODEL: &str = "claude-sonnet-5-5";
const COUNT_URL: &str = "https://api.anthropic.com/v1/messages/count_tokens";
const MESSAGE_URL: &str = "https://api.anthropic.com/v1/messages";

fn fixture(
    provider: &str,
    limit: u64,
    chars: usize,
    count: Option<(u16, &'static [u8])>,
    generation: bool,
    held_count: Option<Arc<AtomicUsize>>,
) -> (
    ModelDriver,
    CallRequest,
    Arc<ScriptedHttp>,
    Arc<CountTimeout>,
) {
    let (driver, input, transport, timer) =
        unbuilt(provider, limit, chars, count, generation, held_count);
    (driver.build(), input, transport, timer)
}

fn unbuilt(
    provider: &str,
    limit: u64,
    chars: usize,
    count: Option<(u16, &'static [u8])>,
    generation: bool,
    held_count: Option<Arc<AtomicUsize>>,
) -> (
    ModelDriverBuilder,
    CallRequest,
    Arc<ScriptedHttp>,
    Arc<CountTimeout>,
) {
    let mut replies = VecDeque::new();
    if let Some((status, bytes)) = count {
        replies.push_back((status, Headers::new(), bytes.to_vec()));
    }
    if generation {
        replies.push_back((200, Headers::from([(Header::ContentType, "text/event-stream".into())]), concat!(
            "event: message_start\ndata: {\"message\":{\"model\":\"claude-sonnet-5-5\",\"usage\":{\"input_tokens\":81}}}\n\n",
            "event: content_block_start\ndata: {\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"answer\"}}\n\n",
            "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"input_tokens\":81,\"output_tokens\":3}}\n\n",
            "event: message_stop\ndata: {}\n\n",
        ).as_bytes().to_vec()));
    }
    let transport = Arc::new(ScriptedHttp {
        replies: Lock::new(replies),
        held_count,
        ..ScriptedHttp::default()
    });
    let timer = Arc::new(CountTimeout::default());
    let model = Model {
        input_limit: Some(limit),
        context: Some(limit * 2),
        ..Model::from_name(MODEL)
    };
    let driver = ModelDriver::builder(
        Configured {
            providers: vec![Definition {
                id: provider.into(),
                base_url: Some(
                    if provider == "compatible" {
                        "https://example.invalid/v1"
                    } else {
                        "https://api.anthropic.com/v1/"
                    }
                    .into(),
                ),
                style: Some(ApiStyle::Messages),
                extra_headers: [("x-test", "same")].into_iter().collect(),
                models: vec![model],
                ..Definition::default()
            }],
            ..Configured::default()
        },
        transport.clone(),
        Arc::new(Time::default()),
        timer.clone(),
        Arc::new(Key(if provider == "anthropic-coding-plan" {
            "sk-ant-oat-test"
        } else {
            "sk-ant-key-test"
        })),
    );
    let mut input = call(vec![
        text_message(Role::System, "System prompt"),
        text_message(Role::User, "a".repeat(chars)),
    ]);
    input.run.session_id.clear();
    input.route = Some(Route {
        provider: provider.into(),
        model: MODEL.into(),
    });
    input.request_mut().model = MODEL.into();
    (driver, input, transport, timer)
}

#[test]
fn sends_count_for_prepared_oauth_request_and_uses_it() {
    let (driver, mut input, transport, _) = fixture(
        "anthropic-coding-plan",
        100,
        440,
        Some((200, br#"{"input_tokens":80}"#)),
        true,
        None,
    );
    input.request_mut().tools = vec![ToolDefinition {
        name: "py3".into(),
        description: None,
        schema: serde_json::json!({"type":"object"}),
    }]
    .into();
    let reply = scripted_reply(&driver, input);
    assert_eq!(
        reply.continuation.exact_input_count,
        Some(ExactInputCount {
            model: MODEL.into(),
            tokens: 80
        })
    );
    assert_eq!(reply.usage.unwrap().input, 81);
    let sent = transport.calls.lock();
    let [count, message] = sent.as_slice() else {
        panic!("expected one count and one generation request")
    };
    assert_eq!(count.method, Method::Post);
    assert_eq!(count.url, COUNT_URL);
    assert_eq!(message.url, MESSAGE_URL);
    assert_eq!(
        count.headers.get(Header::Authorization).unwrap(),
        "Bearer sk-ant-oat-test"
    );
    assert_eq!(
        count.headers.get(Header::AnthropicVersion).unwrap(),
        "2023-06-01"
    );
    assert!(
        count
            .headers
            .get(Header::AnthropicBeta)
            .unwrap()
            .contains("oauth-2025-04-20")
    );
    assert_eq!(count.headers.get(Header::App).unwrap(), "cli");
    assert_eq!(count.headers.get_named("x-test").unwrap(), "same");
    for key in [
        "authorization",
        "anthropic-version",
        "anthropic-beta",
        "user-agent",
        "x-app",
        "x-test",
    ] {
        assert!(count.headers.get_named(key).is_some(), "{key}");
        assert_eq!(count.headers.get_named(key), message.headers.get_named(key));
    }
    assert_ne!(
        count.headers.get(Header::Accept),
        message.headers.get(Header::Accept)
    );
    let counted: Value = serde_json::from_slice(&count.body).unwrap();
    let sent: Value = serde_json::from_slice(&message.body).unwrap();
    for key in [
        "model",
        "system",
        "messages",
        "tools",
        "thinking",
        "output_config",
    ] {
        assert_eq!(counted.get(key), sent.get(key), "{key}");
    }
    assert!(
        counted["system"][0]["text"]
            .as_str()
            .unwrap()
            .starts_with("You are Claude Code")
    );
    assert!(counted["system"][1]["cache_control"].is_object());
    assert_eq!(counted["tools"][0]["name"], "py3");
    for key in ["stream", "max_tokens", "stream_options", "fallbacks"] {
        assert!(counted.get(key).is_none(), "{key}");
    }
}

#[test]
fn overflow_stops_before_generation_and_reports_fold_inputs() {
    let (driver, input, transport, _) = fixture(
        "anthropic",
        100,
        300,
        Some((200, br#"{"input_tokens":101}"#)),
        false,
        None,
    );
    let mut stream = ready(driver.request(input)).unwrap();
    let Some(ProviderFrame::Classified(failure)) =
        ready(poll_fn(|cx| stream.as_mut().poll_frame(cx)))
    else {
        panic!("expected a classified pre-flight failure")
    };
    assert_eq!(
        failure.classification.category,
        Category::ContextLengthExceeded
    );
    assert!(!failure.classification.retryable);
    assert!(!failure.stream.reached_output);
    assert_eq!(failure.recovery.reported_input, Some(101));
    assert_eq!(failure.recovery.reported_limit, Some(100));
    let sent = transport.calls.lock();
    let [count] = sent.as_slice() else {
        panic!("expected only a count request")
    };
    assert_eq!(count.url, COUNT_URL);
    assert_eq!(
        count.headers.get(Header::ApiKey).unwrap(),
        "sk-ant-key-test"
    );
}

#[test]
fn small_or_compatible_requests_do_not_call_the_counter() {
    // 184 bytes and the framing are 58 byte units; before usage, 2.5 bytes
    // per token makes them 93 tokens, inside the 85% band of the limit.
    for (provider, chars, url) in [
        ("anthropic", 32, MESSAGE_URL),
        ("compatible", 184, "https://example.invalid/v1/messages"),
    ] {
        let (driver, input, transport, _) = fixture(provider, 100, chars, None, true, None);
        assert!(
            scripted_reply(&driver, input)
                .continuation
                .exact_input_count
                .is_none()
        );
        let sent = transport.calls.lock();
        assert_eq!(sent.len(), 1);
        assert_eq!(sent[0].url, url);
    }
}

#[test]
fn failed_count_falls_back_to_the_estimate() {
    for count in [
        (429, &br#"{"input_tokens":101}"#[..]),
        (200, &b"not JSON"[..]),
    ] {
        let (driver, input, transport, _) = fixture("anthropic", 100, 184, Some(count), true, None);
        assert!(
            scripted_reply(&driver, input)
                .continuation
                .exact_input_count
                .is_none()
        );
        let urls: Vec<_> = transport
            .calls
            .lock()
            .iter()
            .map(|r| r.url.clone())
            .collect();
        assert_eq!(urls, [COUNT_URL, MESSAGE_URL]);
    }
}

#[test]
fn ten_second_cap_includes_body_and_aborts_the_count() {
    let aborted = Arc::new(AtomicUsize::new(0));
    let (driver, input, transport, timer) =
        fixture("anthropic", 100, 184, None, true, Some(aborted.clone()));
    assert!(
        scripted_reply(&driver, input)
            .continuation
            .exact_input_count
            .is_none()
    );
    assert_eq!(timer.0.load(Ordering::SeqCst), 10_000);
    assert_eq!(aborted.load(Ordering::SeqCst), 1);
    let urls: Vec<_> = transport
        .calls
        .lock()
        .iter()
        .map(|r| r.url.clone())
        .collect();
    assert_eq!(urls, [COUNT_URL, MESSAGE_URL]);
}
