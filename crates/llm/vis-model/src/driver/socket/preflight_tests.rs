use super::*;
use vis_providers::{canonical::ToolDefinition, ports::Method};

struct Key(&'static str);

impl Credentials for Key {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some(self.0.into()),
                ..Resolved::default()
            })
        })
    }
}

#[derive(Default)]
struct CountTimeout(Cell<u64>);

impl TimerPort for CountTimeout {
    fn sleep_ms(&self, ms: u64) -> LocalFuture<'_, ()> {
        if ms == 10_000 {
            Box::pin(async move { self.0.set(ms) })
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
    held_count: Option<Rc<Cell<usize>>>,
) -> (ModelDriver, CallRequest, Rc<ScriptedHttp>, Rc<CountTimeout>) {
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
    held_count: Option<Rc<Cell<usize>>>,
) -> (
    ModelDriverBuilder,
    CallRequest,
    Rc<ScriptedHttp>,
    Rc<CountTimeout>,
) {
    let mut replies = VecDeque::new();
    if let Some((status, bytes)) = count {
        replies.push_back((status, Headers::new(), bytes.to_vec()));
    }
    if generation {
        replies.push_back((200, Headers::from([("content-type".into(), "text/event-stream".into())]), concat!(
            "event: message_start\ndata: {\"message\":{\"model\":\"claude-sonnet-5-5\",\"usage\":{\"input_tokens\":81}}}\n\n",
            "event: content_block_start\ndata: {\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"answer\"}}\n\n",
            "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"input_tokens\":81,\"output_tokens\":3}}\n\n",
            "event: message_stop\ndata: {}\n\n",
        ).as_bytes().to_vec()));
    }
    let transport = Rc::new(ScriptedHttp {
        replies: RefCell::new(replies),
        held_count,
        ..ScriptedHttp::default()
    });
    let timer = Rc::new(CountTimeout::default());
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
                extra_headers: Headers::from([("x-test".into(), "same".into())]),
                models: vec![model],
                ..Definition::default()
            }],
            ..Configured::default()
        },
        transport.clone(),
        Rc::new(Time::default()),
        timer.clone(),
        Rc::new(Key(if provider == "anthropic-coding-plan" {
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
    input.request_mut().tools.push(ToolDefinition::py3());
    let reply = scripted_reply(&driver, input);
    assert_eq!(
        reply.continuation.exact_input_count,
        Some(ExactInputCount {
            model: MODEL.into(),
            tokens: 80
        })
    );
    assert_eq!(reply.usage.unwrap().input, 81);
    let sent = transport.calls.borrow();
    let [count, message] = sent.as_slice() else {
        panic!("expected one count and one generation request")
    };
    assert_eq!(count.method, Method::Post);
    assert_eq!(count.url, COUNT_URL);
    assert_eq!(message.url, MESSAGE_URL);
    assert_eq!(count.headers["authorization"], "Bearer sk-ant-oat-test");
    assert_eq!(count.headers["anthropic-version"], "2023-06-01");
    assert!(count.headers["anthropic-beta"].contains("oauth-2025-04-20"));
    assert_eq!(count.headers["x-app"], "cli");
    assert_eq!(count.headers["x-test"], "same");
    for key in [
        "authorization",
        "anthropic-version",
        "anthropic-beta",
        "user-agent",
        "x-app",
        "x-test",
    ] {
        assert_eq!(count.headers[key], message.headers[key]);
    }
    assert_ne!(count.headers.get("accept"), message.headers.get("accept"));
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
    let sent = transport.calls.borrow();
    let [count] = sent.as_slice() else {
        panic!("expected only a count request")
    };
    assert_eq!(count.url, COUNT_URL);
    assert_eq!(count.headers["x-api-key"], "sk-ant-key-test");
}

#[test]
fn small_or_compatible_requests_do_not_call_the_counter() {
    for (provider, chars, url) in [
        ("anthropic", 32, MESSAGE_URL),
        ("compatible", 320, "https://example.invalid/v1/messages"),
    ] {
        let (driver, input, transport, _) = fixture(provider, 100, chars, None, true, None);
        assert!(
            scripted_reply(&driver, input)
                .continuation
                .exact_input_count
                .is_none()
        );
        let sent = transport.calls.borrow();
        assert_eq!(sent.len(), 1);
        assert_eq!(sent[0].url, url);
    }
}

struct WordTokenizer;

impl TokenizerPort for WordTokenizer {
    fn count(&self, encoding: &str, text: &str) -> Option<u64> {
        assert_eq!(encoding, "o200k_base");
        Some(text.split_whitespace().count() as u64)
    }
}

fn word_tokenizer() -> TokenizerLoader {
    Rc::new(|| {
        Box::pin(async { Some(Arc::new(WordTokenizer) as Arc<dyn TokenizerPort + Send + Sync>) })
    })
}

#[test]
fn tokenizer_can_clear_or_confirm_overflow_on_a_compatible_route() {
    for (words, fits) in [(70, true), (100, false)] {
        let (driver, mut input, transport, _) = unbuilt("compatible", 100, 0, None, fits, None);
        input.request_mut().messages[1] = text_message(Role::User, "電車 ".repeat(words));
        assert!(vis_engine::request_health::estimate_input(&input.request) > 100);
        let driver = driver.with_tokenizer(Some(word_tokenizer())).build();
        if fits {
            assert!(
                scripted_reply(&driver, input)
                    .continuation
                    .exact_input_count
                    .is_none()
            );
            assert_eq!(transport.calls.borrow().len(), 1);
        } else {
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
            assert_eq!(failure.recovery.reported_input, Some(110));
            assert_eq!(failure.recovery.reported_limit, Some(100));
            assert!(transport.calls.borrow().is_empty());
        }
    }
}

#[test]
fn failed_anthropic_count_uses_the_local_tokenizer_before_bytes() {
    let (driver, mut input, transport, _) =
        unbuilt("anthropic", 100, 0, Some((429, b"{}")), true, None);
    input.request_mut().messages[1] = text_message(Role::User, "電車 ".repeat(70));
    let driver = driver.with_tokenizer(Some(word_tokenizer())).build();
    assert!(
        scripted_reply(&driver, input)
            .continuation
            .exact_input_count
            .is_none()
    );
    let sent = transport.calls.borrow();
    assert_eq!(
        sent.iter()
            .map(|request| request.url.as_str())
            .collect::<Vec<_>>(),
        [COUNT_URL, MESSAGE_URL]
    );
}

#[test]
fn failed_count_falls_back_to_the_estimate() {
    for count in [
        (429, &br#"{"input_tokens":101}"#[..]),
        (200, &b"not JSON"[..]),
    ] {
        let (driver, input, transport, _) = fixture("anthropic", 100, 320, Some(count), true, None);
        assert!(
            scripted_reply(&driver, input)
                .continuation
                .exact_input_count
                .is_none()
        );
        let urls: Vec<_> = transport
            .calls
            .borrow()
            .iter()
            .map(|r| r.url.clone())
            .collect();
        assert_eq!(urls, [COUNT_URL, MESSAGE_URL]);
    }
}

#[test]
fn ten_second_cap_includes_body_and_aborts_the_count() {
    let aborted = Rc::new(Cell::new(0));
    let (driver, input, transport, timer) =
        fixture("anthropic", 100, 320, None, true, Some(aborted.clone()));
    assert!(
        scripted_reply(&driver, input)
            .continuation
            .exact_input_count
            .is_none()
    );
    assert_eq!(timer.0.get(), 10_000);
    assert_eq!(aborted.get(), 1);
    let urls: Vec<_> = transport
        .calls
        .borrow()
        .iter()
        .map(|r| r.url.clone())
        .collect();
    assert_eq!(urls, [COUNT_URL, MESSAGE_URL]);
}
