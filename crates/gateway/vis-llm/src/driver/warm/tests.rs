use super::*;
use crate::cache_warmer::tests::{ManualTime, poll, rates};
use serde_json::json;
use std::{collections::VecDeque, task::Waker};
use vis_codec::lock::Lock;
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::{Role, Usage},
    ports::{Abort, ByteStream, Header, HttpResponse, PortError},
};

thread_local! {
    // The tasks are not Send. Each test runs its own.
    static TASKS: std::cell::RefCell<Vec<BoxFuture<'static, ()>>> = std::cell::RefCell::default();
}

fn spawn(task: BoxFuture<'static, ()>) {
    TASKS.with_borrow_mut(|tasks| tasks.push(task));
}

fn clear() {
    TASKS.with_borrow_mut(Vec::clear);
}

fn tick() {
    TASKS.with_borrow_mut(|tasks| tasks.retain_mut(|task| poll(Pin::new(task)).is_pending()));
}

struct Key {
    token: Lock<&'static str>,
    account: Lock<&'static str>,
    project: Option<&'static str>,
    /// The ids of the accounts, primary first. Each other one has its id as its token.
    accounts: Lock<Vec<&'static str>>,
}

impl Credentials for Key {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async move {
            Ok(Resolved {
                credential: Some(self.token.get().into()),
                account: Some(self.account.get().into()),
                cloud_project: self.project.map(str::to_owned),
                ..Resolved::default()
            })
        })
    }

    fn accounts(&self, provider: &str) -> Vec<Account> {
        let ids = self.accounts.lock();
        let account = |(at, id): (usize, &&str)| Account {
            id: (*id).into(),
            provider: provider.into(),
            label: (*id).into(),
            provider_account: None,
            is_primary: at == 0,
        };
        ids.iter().enumerate().map(account).collect()
    }

    fn resolve_account<'a>(
        &'a self,
        provider: &'a str,
        account: Option<&'a str>,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        let primary = self.accounts.lock().first().copied();
        let Some(other) = account.filter(|id| Some(*id) != primary) else {
            return self.resolve(provider, rejected);
        };
        Box::pin(async move {
            Ok(Resolved {
                credential: Some(other.into()),
                account: Some(other.into()),
                ..Resolved::default()
            })
        })
    }
}

#[derive(Default)]
struct Http {
    seen: Lock<Vec<HttpRequest>>,
    replies: Lock<VecDeque<(u16, Value)>>,
    /// The clock, and how long the next answer takes.
    slow: Lock<Option<(Arc<ManualTime>, i64)>>,
}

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

impl HttpPort for Http {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            self.seen.lock().push(request);
            if let Some((clock, ms)) = self.slow.take() {
                clock.set(clock.wall_ms() + ms);
            }
            let (status, reply) = self
                .replies
                .lock()
                .pop_front()
                .expect("scripted HTTP reply");
            Ok(HttpResponse {
                status,
                headers: Headers::from([(Header::ContentType, "application/json".into())]),
                chunks: Box::pin(Bytes(Some(reply.to_string().into_bytes()))),
                abort: Box::new(Close),
            })
        })
    }
}

fn message(usage: Value, finish: &str) -> Value {
    json!({"type":"message","model":"cache-model","content":[{"type":"text","text":"ok"}],
        "usage":usage,"stop_reason":finish})
}

struct Harness {
    provider: &'static str,
    model: &'static str,
    driver: ModelDriver,
    clock: Arc<ManualTime>,
    http: Arc<Http>,
    credentials: Arc<Key>,
    warmer: CacheWarmer,
}

impl Harness {
    fn new() -> Self {
        Self::for_provider("pinned", ApiStyle::Messages)
    }

    fn for_provider(provider: &'static str, style: ApiStyle) -> Self {
        clear();
        let http = Arc::new(Http::default());
        let clock = Arc::new(ManualTime::default());
        let credentials = Arc::new(Key {
            token: Lock::new("first"),
            account: Lock::new("account"),
            project: (style == ApiStyle::CloudCode).then_some("test-project"),
            accounts: Lock::default(),
        });
        let warmer = CacheWarmer::default();
        // The plan offers only its own models.
        let name = if provider == "anthropic-coding-plan" {
            "claude-opus-5-6"
        } else {
            "cache-model"
        };
        let model = Model {
            pricing: Some(rates()),
            ..Model::from_name(name)
        };
        let config = Configured {
            providers: [provider, "standby"]
                .into_iter()
                .map(|id| Definition {
                    id: id.into(),
                    style: Some(style),
                    models: vec![model.clone()],
                    base_url: Some(format!("https://{id}.example/v1")),
                    ..Definition::default()
                })
                .collect(),
            ..Configured::default()
        };
        let driver = ModelDriver::builder(
            config,
            http.clone(),
            clock.clone(),
            clock.clone(),
            credentials.clone(),
        )
        .build()
        .warming(warmer.clone(), spawn);
        Self {
            provider,
            model: name,
            driver,
            clock,
            http,
            credentials,
            warmer,
        }
    }

    fn real(&self, ttl: CacheTtl, thinking: Option<Value>) {
        let reply = message(
            json!({"cache_creation_input_tokens":100_000,"input_tokens":1,"output_tokens":2}),
            "end_turn",
        );
        let extra =
            thinking.map(|thinking| serde_json::Map::from_iter([("thinking".into(), thinking)]));
        self.send_real(ttl, reply, extra);
    }

    fn send_real(
        &self,
        ttl: CacheTtl,
        reply: Value,
        extra_body: Option<serde_json::Map<String, Value>>,
    ) {
        self.http.replies.lock().push_back((200, reply));
        let route = Route {
            provider: self.provider.into(),
            model: self.model.into(),
        };
        let mut system = text_message(Role::System, "Keep the exact cache prefix.");
        system.parts[0].cache = Some(ttl);
        let call = CallRequest {
            run: Run {
                session_id: "test-session".into(),
                turn_id: "test-turn".into(),
                run_id: "test-run".into(),
            },
            iteration: 1,
            route: Some(route),
            attempt: 0,
            request: CanonicalRequest {
                messages: vec![system, text_message(Role::User, "Say ok.")],
                stream: true,
                max_tokens: Some(4096),
                ..Default::default()
            }
            .into(),
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body,
            turn_features: None,
            cache: None,
            history: None,
        };
        let mut future = self.driver.request(call);
        let Poll::Ready(Ok(mut stream)) = poll(Pin::new(&mut future)) else {
            panic!("expected stream")
        };
        let mut cx = Context::from_waker(Waker::noop());
        for _ in 0..24 {
            match stream.as_mut().poll_frame(&mut cx) {
                Poll::Ready(Some(ProviderFrame::Reply(reply))) => {
                    assert_eq!(reply.route.unwrap().provider, self.provider);
                    return;
                }
                Poll::Ready(Some(ProviderFrame::Event(_))) => {}
                frame => panic!("unexpected frame: {frame:?}"),
            }
        }
        panic!("missing real reply");
    }
}

impl Drop for Harness {
    fn drop(&mut self) {
        clear();
    }
}

#[test]
fn replay_keeps_the_wire_prefix_and_refreshes_only_the_same_account() {
    let h = Harness::new();
    h.real(CacheTtl::OneHour, None);
    tick();
    h.clock.set(3_239_999);
    tick();
    assert_eq!(h.http.seen.lock().len(), 1);
    h.credentials.token.set("renewed");
    h.http.replies.lock().push_back((
        200,
        message(
            json!({"cache_read_input_tokens":100_000,"input_tokens":1,"output_tokens":1}),
            "max_tokens",
        ),
    ));
    h.clock.set(3_240_000);
    tick();
    let seen = h.http.seen.lock();
    assert_eq!(seen.len(), 2);
    let (real, warm) = (&seen[0], &seen[1]);
    assert_eq!(real.url, warm.url);
    assert_eq!(warm.url, "https://pinned.example/v1/messages");
    assert_eq!(
        warm.headers.get(Header::AnthropicBeta),
        real.headers.get(Header::AnthropicBeta)
    );
    assert!(!warm.headers.has(Header::Accept));
    assert!(
        warm.headers
            .iter()
            .any(|(_, value)| value.contains("renewed"))
    );
    let parse = |wire: &HttpRequest| serde_json::from_slice::<Value>(&wire.body).unwrap();
    let (mut real, warm) = (parse(real), parse(warm));
    let fields = real.as_object_mut().unwrap();
    fields.remove("stream");
    fields.insert("max_tokens".into(), json!(1));
    assert_eq!(warm, real);
    let costs = h.warmer.take_costs();
    assert_eq!(costs.len(), 1);
    let cost = &costs[0];
    assert_eq!(cost.started_at, 3_240_000);
    assert_eq!(cost.route.provider, "pinned");
    assert_eq!(
        cost.usage,
        Usage {
            input: 100_001,
            output: 1,
            cache_read: 100_000,
            ..Usage::default()
        }
    );
    assert!((cost.cost.unwrap().total() - 0.030018).abs() < 1e-8);
}

#[test]
fn failed_warm_has_no_retry_or_fallback() {
    let h = Harness::new();
    h.real(CacheTtl::FiveMinutes, None);
    tick();
    h.http
        .replies
        .lock()
        .push_back((503, json!({"error":{"message":"Unavailable"}})));
    h.clock.set(270_000);
    tick();
    h.clock.set(540_000);
    tick();
    assert_eq!(h.http.seen.lock().len(), 2);
    assert!(h.warmer.take_costs().is_empty());
    assert!(TASKS.with_borrow(Vec::is_empty));
}

#[test]
fn replay_skips_changed_accounts_and_budget_thinking() {
    let h = Harness::new();
    h.real(CacheTtl::FiveMinutes, None);
    tick();
    h.credentials.account.set("different");
    h.clock.set(270_000);
    tick();
    assert_eq!(h.http.seen.lock().len(), 1);
    assert!(TASKS.with_borrow(Vec::is_empty));
    h.real(
        CacheTtl::FiveMinutes,
        Some(json!({"type":"enabled","budget_tokens":1024})),
    );
    assert!(TASKS.with_borrow(Vec::is_empty));
}

#[test]
fn a_server_thread_request_does_not_arm_a_standalone_warm() {
    let h = Harness::for_provider("anthropic", ApiStyle::Messages);
    h.real(CacheTtl::FiveMinutes, None);
    let real: Value = serde_json::from_slice(&h.http.seen.lock()[0].body).unwrap();
    assert_eq!(real["thread"]["type"], "create");
    assert!(TASKS.with_borrow(Vec::is_empty));
}

/// Send a request that takes one minute. Then let two hours of the turn go by, one second at
/// a time. Return when each refresh went out.
fn refreshes(provider: &'static str, ttl: CacheTtl) -> Vec<i64> {
    let h = Harness::for_provider(provider, ApiStyle::Messages);
    h.http.slow.set(Some((h.clock.clone(), 60_000)));
    let answer = |usage, finish| {
        let mut reply = message(usage, finish);
        reply["model"] = json!(h.model);
        reply
    };
    let written = json!({"cache_creation_input_tokens":100_000,"input_tokens":1,"output_tokens":2});
    // A request with a fallback has no server thread.
    let full = serde_json::Map::from_iter([("fallbacks".into(), json!("default"))]);
    h.send_real(ttl, answer(written, "end_turn"), Some(full));
    let mut times = Vec::new();
    for now in (60_000..=7_200_000).step_by(1000) {
        h.clock.set(now);
        let read = json!({"cache_read_input_tokens":100_000,"input_tokens":1,"output_tokens":1});
        *h.http.replies.lock() = [(200, answer(read, "max_tokens"))].into();
        let count = h.http.seen.lock().len();
        tick();
        if h.http.seen.lock().len() > count {
            times.push(now);
        }
    }
    times
}

/// The lifetime of the marks counts from the start of the request, also when the answer took
/// one minute.
#[test]
fn an_api_key_gets_its_refreshes_before_the_marks_end() {
    let times: Vec<_> = (1..=13).map(|n| n * 270_000).collect();
    assert_eq!(refreshes("anthropic", CacheTtl::FiveMinutes), times);
}

#[test]
fn all_others_get_their_refreshes_after_the_answer() {
    let times: Vec<_> = (1..=13).map(|n| 60_000 + n * 270_000).collect();
    for provider in ["anthropic-coding-plan", "pinned"] {
        assert_eq!(refreshes(provider, CacheTtl::OneHour), [60_000 + 3_240_000]);
        assert_eq!(refreshes(provider, CacheTtl::FiveMinutes), times);
    }
}

/// After a limit one request tries the account. The next turn would wait for a refresh.
#[test]
fn a_refresh_does_not_try_a_limited_account() {
    let h = Harness::for_provider("anthropic", ApiStyle::Messages);
    let full = serde_json::Map::from_iter([("fallbacks".into(), json!("default"))]);
    let written = json!({"cache_creation_input_tokens":100_000,"input_tokens":1,"output_tokens":2});
    h.send_real(
        CacheTtl::FiveMinutes,
        message(written, "end_turn"),
        Some(full),
    );
    tick();
    let key = &h.driver.health_key("anthropic", None);
    let health = h.driver.health(key);
    health.lock().quota_exhausted(key, 100_000);
    h.clock.set(270_000);
    tick();
    assert_eq!(h.http.seen.lock().len(), 1);
    assert!(TASKS.with_borrow(Vec::is_empty));
    assert_eq!(
        health.lock().admission(key, 270_000, true),
        Admission::Trial
    );
}

/// The prefix is in the cache of the account that served the turn. With long marks only the
/// primary account gets a refresh, as before.
#[test]
fn a_refresh_goes_to_the_account_of_the_turn() {
    for (provider, count) in [("anthropic", 2), ("pinned", 1)] {
        let h = Harness::for_provider(provider, ApiStyle::Messages);
        h.credentials.accounts.set(vec!["primary", "second"]);
        let key = &h.driver.health_key(provider, None);
        h.driver.health(key).lock().quota_exhausted(key, 10_000_000);
        let full = serde_json::Map::from_iter([("fallbacks".into(), json!("default"))]);
        let usage = |field: &str| json!({field:100_000,"input_tokens":1,"output_tokens":1});
        let written = message(usage("cache_creation_input_tokens"), "end_turn");
        h.send_real(CacheTtl::FiveMinutes, written, Some(full));
        tick();
        let read = message(usage("cache_read_input_tokens"), "max_tokens");
        h.http.replies.lock().push_back((200, read));
        h.clock.set(270_000);
        tick();
        let seen = h.http.seen.lock();
        assert_eq!(seen.len(), count, "{provider}");
        for request in seen.iter() {
            assert!(
                request
                    .headers
                    .iter()
                    .any(|(_, value)| value.contains("second")),
                "{provider}"
            );
        }
    }
}

/// An error of a refresh leaves no trace for the next turn.
#[test]
fn a_failed_refresh_does_not_hold_the_account() {
    for status in [401, 429, 503, 529] {
        let h = Harness::for_provider("anthropic", ApiStyle::Messages);
        let full = serde_json::Map::from_iter([("fallbacks".into(), json!("default"))]);
        let written =
            json!({"cache_creation_input_tokens":100_000,"input_tokens":1,"output_tokens":2});
        h.send_real(
            CacheTtl::FiveMinutes,
            message(written, "end_turn"),
            Some(full),
        );
        tick();
        let error = json!({"type":"error","error":{"type":"api_error","message":"No."}});
        h.http.replies.lock().push_back((status, error));
        h.clock.set(270_000);
        tick();
        assert_eq!(h.http.seen.lock().len(), 2);
        assert!(
            TASKS.with_borrow(Vec::is_empty),
            "{status}: one error ends the chain"
        );
        let key = &h.driver.health_key("anthropic", None);
        let health = h.driver.health(key);
        let admission = health.lock().admission(key, 270_000, true);
        assert_eq!(admission, Admission::Ready, "{status}");
        assert!(h.warmer.take_costs().is_empty());
    }
}

fn chat_reply(cached: u64) -> Value {
    json!({"model":"cache-model","choices":[{"message":{"content":"ok"},"finish_reason":"stop"}],
            "usage":{"prompt_tokens":100_001,"completion_tokens":1,
                     "prompt_tokens_details":{"cached_tokens":cached}}})
}

#[test]
fn chat_replays_the_same_body_with_one_output_token() {
    let h = Harness::for_provider("alibaba-token-plan", ApiStyle::Chat);
    let extra = json!({"cache_control":{"type":"ephemeral"},"max_completion_tokens":4096,"thinking":{"type":"enabled"}});
    h.send_real(
        CacheTtl::FiveMinutes,
        chat_reply(100_000),
        extra.as_object().cloned(),
    );
    tick();
    h.clock.set(269_999);
    tick();
    assert_eq!(h.http.seen.lock().len(), 1);
    h.http.replies.lock().push_back((200, chat_reply(100_000)));
    h.clock.set(270_000);
    tick();
    let seen = h.http.seen.lock();
    assert_eq!(seen.len(), 2);
    assert_eq!(
        seen[1].url,
        "https://alibaba-token-plan.example/v1/chat/completions"
    );
    assert!(!seen[1].headers.has(Header::Accept));
    let parse = |wire: &HttpRequest| serde_json::from_slice::<Value>(&wire.body).unwrap();
    let mut real = parse(&seen[0]);
    let warm = parse(&seen[1]);
    let fields = real.as_object_mut().unwrap();
    for key in ["stream", "stream_options", "max_tokens"] {
        fields.remove(key);
    }
    fields.insert("max_completion_tokens".into(), json!(1));
    assert_eq!(warm, real);
    assert_eq!(warm["cache_control"], extra["cache_control"]);
    assert_eq!(h.warmer.take_costs()[0].usage.cache_read, 100_000);
}

#[test]
fn chat_default_five_minute_policy_requires_measured_cache_use() {
    let h = Harness::for_provider("alibaba-token-plan", ApiStyle::Chat);
    h.send_real(CacheTtl::FiveMinutes, chat_reply(0), None);
    assert!(TASKS.with_borrow(Vec::is_empty));
    h.send_real(CacheTtl::FiveMinutes, chat_reply(100_000), None);
    assert!(!TASKS.with_borrow(Vec::is_empty));
}

#[test]
fn gemini_and_cloud_code_keep_the_prefix_and_use_the_native_output_limit() {
    for (provider, style, suffix) in [
        (
            "gemini",
            ApiStyle::Gemini,
            "/models/cache-model:generateContent",
        ),
        ("cloud", ApiStyle::CloudCode, "/v1internal:generateContent"),
    ] {
        let h = Harness::for_provider(provider, style);
        let result = json!({"modelVersion":"cache-model","candidates":[{"content":{"parts":[{"text":"ok"}]},"finishReason":"STOP"}],
            "usageMetadata":{"promptTokenCount":100_001,"cachedContentTokenCount":100_000,"candidatesTokenCount":1}});
        let extra = json!({"cachedContent":"cache/test","max_output_tokens":4096});
        h.send_real(
            CacheTtl::FiveMinutes,
            result.clone(),
            extra.as_object().cloned(),
        );
        h.http.replies.lock().push_back((200, result));
        tick();
        h.clock.set(270_000);
        tick();
        let seen = h.http.seen.lock();
        assert_eq!(seen.len(), 2, "{provider}");
        assert!(seen[1].url.ends_with(suffix), "{provider}: {}", seen[1].url);
        assert!(!seen[1].headers.has(Header::Accept));
        let parse = |wire: &HttpRequest| serde_json::from_slice::<Value>(&wire.body).unwrap();
        let mut real = parse(&seen[0]);
        let warm = parse(&seen[1]);
        let mut payload = &mut real;
        if style == ApiStyle::CloudCode {
            assert_eq!(warm["project"], "test-project");
            payload = &mut payload["request"];
        }
        payload["generationConfig"]["maxOutputTokens"] = json!(1);
        assert_eq!(warm, real);
        assert_eq!(h.warmer.take_costs()[0].usage.cache_read, 100_000);
    }
}
