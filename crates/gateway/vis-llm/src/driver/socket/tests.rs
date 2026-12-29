use super::*;
use crate::Resolved;
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    future::pending,
    sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering},
    task::Waker,
};
use vis_codec::lock::Lock;
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::Part,
    ports::{
        Abort, ByteStream, Header, HttpRequest, HttpResponse, PortError, SocketSender,
        WebSocketPort,
    },
};

#[derive(Default)]
struct Time(AtomicU64, AtomicBool);
impl ClockPort for Time {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
}
impl TimerPort for Time {
    fn sleep_ms(&self, ms: u64) -> BoxFuture<'_, ()> {
        if self.1.load(Ordering::SeqCst) && ms == 1000 {
            self.0.fetch_add(ms, Ordering::SeqCst);
            Box::pin(async {})
        } else {
            Box::pin(pending())
        }
    }
}

/// A clock whose backoff sleeps end at once and are recorded; deadlines never end.
#[derive(Default)]
struct Sleeps(AtomicU64, Lock<Vec<u64>>);
impl ClockPort for Sleeps {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
}
impl TimerPort for Sleeps {
    fn sleep_ms(&self, ms: u64) -> BoxFuture<'_, ()> {
        if ms >= 10_000 {
            return Box::pin(pending());
        }
        self.0.fetch_add(ms, Ordering::SeqCst);
        self.1.lock().push(ms);
        Box::pin(async {})
    }
}

/// Socket frames that first yield the scripted read errors.
struct SocketFrames(Arc<Lock<VecDeque<Vec<u8>>>>, Arc<Lock<VecDeque<PortError>>>);
impl ByteStream for SocketFrames {
    fn poll_chunk(
        self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        if let Some(error) = self.1.lock().pop_front() {
            return Poll::Ready(Some(Err(error)));
        }
        Poll::Ready(self.0.lock().pop_front().map(Ok))
    }
}

struct Chunks(Arc<Lock<VecDeque<Vec<u8>>>>);
impl ByteStream for Chunks {
    fn poll_chunk(
        self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.lock().pop_front().map(Ok))
    }
}
struct Holding;
impl ByteStream for Holding {
    fn poll_chunk(
        self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Pending
    }
}
struct Pings(Arc<Time>, bool);
impl ByteStream for Pings {
    fn poll_chunk(
        self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        let at = self.0.monotonic_ms() + if self.1 { 7 } else { 1 };
        self.0.0.store(at, Ordering::SeqCst);
        let data = if !self.1 && at < 10 {
            b": ping\n\n".to_vec()
        } else {
            format!("data: {}\n\n", terminal("too late")).into_bytes()
        };
        Poll::Ready(Some(Ok(data)))
    }
}
struct AbortCount(Arc<AtomicUsize>);
impl Abort for AbortCount {
    fn abort(&self) {
        self.0.fetch_add(1, Ordering::SeqCst);
    }
}

#[derive(Default)]
struct Mock {
    handshakes: AtomicUsize,
    reject: AtomicBool,
    reject_cursor: AtomicBool,
    reject_encoding: AtomicBool,
    sent_bodies: Lock<Vec<Vec<u8>>>,
    connect_errors: Lock<VecDeque<PortError>>,
    send_errors: Arc<Lock<VecDeque<PortError>>>,
    read_errors: Arc<Lock<VecDeque<PortError>>>,
    hold_body: AtomicBool,
    untyped_body: AtomicBool,
    ping_clock: Lock<Option<Arc<Time>>>,
    late_first_byte: bool,
    late_headers: Option<Arc<Time>>,
    http: AtomicUsize,
    opencode_style: Option<ApiStyle>,
    sent: Arc<Lock<Vec<Value>>>,
    aborted: Arc<AtomicUsize>,
    response: Arc<Lock<VecDeque<Vec<u8>>>>,
}
struct ReplyTo {
    reject_cursor: bool,
    send_errors: Arc<Lock<VecDeque<PortError>>>,
    sent: Arc<Lock<Vec<Value>>>,
    response: Arc<Lock<VecDeque<Vec<u8>>>>,
}
fn terminal(text: &str) -> Value {
    json!({"type":"response.completed","response":{"id":"resp_first","status":"completed","output":[{"type":"message","content":[{"type":"output_text","text":text}]}]}})
}
impl SocketSender for ReplyTo {
    fn send(&mut self, frame: Vec<u8>) -> BoxFuture<'_, Result<(), PortError>> {
        if let Some(error) = self.send_errors.lock().pop_front() {
            return Box::pin(async { Err(error) });
        }
        let sent: Value = serde_json::from_slice(&frame).unwrap();
        let continuation = sent["previous_response_id"].is_string();
        self.sent.lock().push(sent);
        let response = if self.sent.lock().len() == 1 {
            terminal("first")
        } else if self.reject_cursor && continuation {
            json!({"type":"error","error":{"code":"previous_response_not_found","message":"Previous response not found."}})
        } else {
            terminal("second")
        };
        self.response
            .lock()
            .push_back(serde_json::to_vec(&response).unwrap());
        Box::pin(async { Ok(()) })
    }
}
impl WebSocketPort for Mock {
    fn connect(
        &self,
        _: String,
        headers: Headers,
    ) -> BoxFuture<'_, Result<SocketLease, PortError>> {
        self.handshakes.fetch_add(1, Ordering::SeqCst);
        assert_eq!(headers.get(Header::ChatgptAccountId).unwrap(), "account");
        Box::pin(async {
            if self.reject.load(Ordering::SeqCst) {
                return Err(PortError::Rejected {
                    status: 426,
                    headers: Headers::new(),
                });
            }
            if let Some(error) = self.connect_errors.lock().pop_front() {
                return Err(error);
            }
            Ok(SocketLease {
                sender: Box::new(ReplyTo {
                    reject_cursor: self.reject_cursor.load(Ordering::SeqCst),
                    send_errors: self.send_errors.clone(),
                    sent: self.sent.clone(),
                    response: self.response.clone(),
                }),
                frames: Box::pin(SocketFrames(
                    self.response.clone(),
                    self.read_errors.clone(),
                )),
                abort: Box::new(AbortCount(self.aborted.clone())),
            })
        })
    }
}
impl HttpPort for Mock {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        self.http.fetch_add(1, Ordering::SeqCst);
        let mut status = 200;
        if self.reject_encoding.load(Ordering::SeqCst) {
            if self.http.load(Ordering::SeqCst) == 1 {
                assert_eq!(
                    request.headers.get(Header::ContentEncoding).unwrap(),
                    "zstd"
                );
                self.sent_bodies
                    .lock()
                    .push(vis_codec::compression::decompress(&request.body, 200_000).unwrap());
                status = 415;
            } else {
                assert!(!request.headers.has(Header::ContentEncoding));
                self.sent_bodies.lock().push(request.body.clone());
            }
        }
        if self.http.load(Ordering::SeqCst) == 1
            && let Some(time) = &self.late_headers
        {
            time.0.fetch_add(6, Ordering::SeqCst);
        }
        let bytes = match self.opencode_style {
            Some(style) => {
                assert_eq!(
                    request.headers.get(Header::OpencodeSession).unwrap(),
                    "session"
                );
                if style == ApiStyle::Messages {
                    assert!(request.url.ends_with("/messages"));
                    concat!(
                        "event: content_block_start\ndata: {\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"first\"}}\n\n",
                        "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"}}\n\n",
                        "event: message_stop\ndata: {}\n\n",
                    ).as_bytes().to_vec()
                } else {
                    assert!(request.url.ends_with("/chat/completions"));
                    b"data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"first\"},\"finish_reason\":\"stop\"}]}\n\ndata: [DONE]\n\n".to_vec()
                }
            }
            None => {
                assert!(request.url.ends_with("/codex/responses"));
                assert!(!request.headers.has(Header::OpencodeSession));
                format!("data: {}\n\n", terminal("first")).into_bytes()
            }
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers: if self.untyped_body.load(Ordering::SeqCst) {
                    Headers::new()
                } else {
                    Headers::from([(Header::ContentType, "text/event-stream".into())])
                },
                chunks: if self.hold_body.load(Ordering::SeqCst) {
                    Box::pin(Holding) as Pin<Box<dyn ByteStream>>
                } else if let Some(time) = self.ping_clock.lock().clone() {
                    Box::pin(Pings(time, self.late_first_byte))
                } else {
                    Box::pin(Chunks(Arc::new(Lock::new(VecDeque::from([bytes])))))
                },
                abort: Box::new(AbortCount(self.aborted.clone())),
            })
        })
    }
}
impl Credentials for Mock {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("example".into()),
                account: Some("account".into()),
                cloud_project: Some("fixture-project".into()),
                ..Resolved::default()
            })
        })
    }
}
fn ready<T>(work: impl std::future::Future<Output = T>) -> T {
    let mut work = std::pin::pin!(work);
    match work.as_mut().poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(result) => result,
        Poll::Pending => panic!("expected a scripted result"),
    }
}
fn driver(mock: Arc<Mock>) -> ModelDriver {
    with_time(mock, Arc::new(Time::default())).build()
}
fn with_time<T: ClockPort + TimerPort + 'static>(
    mock: Arc<Mock>,
    time: Arc<T>,
) -> ModelDriverBuilder {
    let config = Configured {
        providers: vec![Definition {
            id: "openai-codex".into(),
            models: vec![Model::from_name("gpt-6.2-sol")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    ModelDriver::builder(config, mock.clone(), time.clone(), time, mock.clone())
        .with_websocket(mock)
}
fn call(messages: Vec<Message>) -> CallRequest {
    CallRequest {
        run: Run {
            run_id: "run".into(),
            session_id: "session".into(),
            turn_id: "turn".into(),
        },
        iteration: 0,
        route: None,
        attempt: 0,
        request: CanonicalRequest {
            model: "gpt-6.2-sol".into(),
            messages,
            cache_key: Some("local-test".into()),
            stream: true,
            ..CanonicalRequest::default()
        }
        .into(),
        extra_body: None,
        reasoning_default: Value::Null,
        standing_context: None,
        turn_features: None,
        cache: None,
        history: None,
    }
}
fn no_retry() -> Option<TurnFeatures> {
    Some(TurnFeatures {
        retry: Some(false),
        ..TurnFeatures::default()
    })
}
fn run(driver: &ModelDriver, messages: Vec<Message>) -> Vec<Part> {
    run_retried(driver, messages, &mut Vec::new())
}
fn run_retried(
    driver: &ModelDriver,
    messages: Vec<Message>,
    retries: &mut Vec<Retry>,
) -> Vec<Part> {
    let mut frames = ready(driver.request(call(messages))).unwrap();
    loop {
        match ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).expect("frame") {
            ProviderFrame::Reply(reply) => return reply.parts.to_vec(),
            ProviderFrame::Failure(error) => panic!("{error:?}"),
            ProviderFrame::Classified(error) => panic!("{error:?}"),
            ProviderFrame::Retry(retry) => retries.push(*retry),
            ProviderFrame::Event(_) => {}
            ProviderFrame::Cache(_) => panic!("unexpected cache checkpoint"),
        }
    }
}

#[test]
fn opencode_uses_the_run_session_in_both_request_styles() {
    for style in [ApiStyle::Chat, ApiStyle::Messages] {
        let mock = Arc::new(Mock {
            opencode_style: Some(style),
            ..Mock::default()
        });
        let config = Configured {
            providers: vec![Definition {
                id: "opencode-go".into(),
                style: Some(style),
                models: vec![Model::from_name("gpt-6.2-sol")],
                ..Definition::default()
            }],
            ..Configured::default()
        };
        let time = Arc::new(Time::default());
        let driver =
            ModelDriver::builder(config, mock.clone(), time.clone(), time, mock.clone()).build();
        for _ in 0..2 {
            run(&driver, vec![text_message(Role::User, "turn")]);
        }
        assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    }
}

#[test]
fn measured_context_follows_the_run_not_the_shared_route() {
    let mock = Arc::new(Mock::default());
    let driver = driver(mock.clone());
    let measured = |input, tokens| {
        let mut response = terminal("measured");
        response["response"]["usage"] = json!({"input_tokens":tokens,"output_tokens":1});
        mock.response.lock().clear();
        mock.response
            .lock()
            .push_back(serde_json::to_vec(&response).unwrap());
        let reply = scripted_reply(&driver, input);
        assert_eq!(reply.usage.unwrap().input, tokens);
        reply.continuation.estimated_input_tokens
    };
    let mut image = text_message(Role::User, "attachment");
    image.parts.push(
        Content::Image {
            url: "data:image/png;base64,AAAA".into(),
            detail: None,
        }
        .into(),
    );
    let mut input = call(vec![text_message(Role::User, "x".repeat(8000)), image]);
    input.iteration = 1;
    let cold = measured(input.clone(), 1500);
    let mut other = input.clone();
    other.run.session_id = "other".into();
    assert_eq!(measured(other, 3000), cold);
    input
        .request_mut()
        .messages
        .insert(1, text_message(Role::User, "more"));
    input.iteration = 2;
    // Only the five new estimate units use the cold route factor (1.6).
    assert_eq!(measured(input.clone(), 1510), Some(1508));
    input.iteration = 3;
    input.request_mut().messages[0] = text_message(Role::User, "y".repeat(8000));
    assert_ne!(measured(input.clone(), 1600), Some(1510));
    input.iteration = 4;
    input.request_mut().messages.pop();
    assert_ne!(measured(input, 1400), Some(1600));
}

#[test]
fn codex_context_estimate_does_not_reject_an_accepted_request() {
    let mock = Arc::new(Mock::default());
    let driver = driver(mock.clone());
    Arc::make_mut(&mut driver.0.config.lock()).providers[0].models[0].input_limit = Some(272_000);
    let input = call(vec![text_message(Role::User, "a".repeat(700_000))]);
    assert!(scripted_frames(&driver, input).is_ok());
    assert_eq!(mock.sent.lock().len(), 1);
}

#[test]
fn codex_context_error_without_http_status_reaches_overflow_recovery() {
    let mock = Arc::new(Mock::default());
    let failure = json!({
        "type": "response.failed",
        "response": {"status": "failed", "error": {
            "code": "context_length_exceeded",
            "message": "Input exceeds the context window."
        }}
    });
    mock.response
        .lock()
        .push_back(serde_json::to_vec(&failure).unwrap());
    let driver = driver(mock);
    let mut frames = ready(driver.request(call(vec![text_message(Role::User, "hello")]))).unwrap();
    loop {
        match ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).expect("frame") {
            ProviderFrame::Classified(failure) => {
                assert_eq!(
                    failure.classification.category,
                    Category::ContextLengthExceeded
                );
                assert!(!failure.stream.reached_output);
                break;
            }
            ProviderFrame::Event(_) => {}
            _ => panic!("expected a classified context error"),
        }
    }
}

#[test]
fn sends_only_the_proven_suffix_on_the_same_socket() {
    let mock = Arc::new(Mock::default());
    let driver = driver(mock.clone());
    let mut history = vec![text_message(Role::User, "one")];
    let result = run(&driver, history.clone());
    history.push(Message::new(Role::Assistant, result));
    history.push(text_message(Role::User, "two"));
    run(&driver, history);
    let sent = mock.sent.lock();
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 1);
    assert_eq!(mock.http.load(Ordering::SeqCst), 0);
    assert_eq!(sent[1]["previous_response_id"], "resp_first");
    assert_eq!(sent[1]["input"].as_array().unwrap().len(), 1);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 0);
    drop(driver);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
}

#[test]
fn failed_upgrade_uses_sse_and_remembers_the_transport_limit() {
    let mock = Arc::new(Mock::default());
    mock.reject.store(true, Ordering::SeqCst);
    let driver = driver(mock.clone());
    for _ in 0..2 {
        run(&driver, vec![text_message(Role::User, "one")]);
    }
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 1);
    assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 2);
}

#[test]
fn requested_stream_without_a_content_type_is_read_as_sse() {
    let mock = Arc::new(Mock::default());
    mock.reject.store(true, Ordering::SeqCst);
    mock.untyped_body.store(true, Ordering::SeqCst);
    let driver = driver(mock.clone());
    let result = run(&driver, vec![text_message(Role::User, "one")]);
    assert!(
        result
            .iter()
            .any(|p| matches!(&p.content, Content::Text { text } if text == "first")),
        "{result:?}"
    );
    assert_eq!(mock.http.load(Ordering::SeqCst), 1);
}

#[test]
fn rejected_cursor_reconnects_and_replays_the_complete_input() {
    let mock = Arc::new(Mock::default());
    mock.reject_cursor.store(true, Ordering::SeqCst);
    let driver = driver(mock.clone());
    let mut history = vec![text_message(Role::User, "one")];
    let result = run(&driver, history.clone());
    history.push(Message::new(Role::Assistant, result));
    history.push(text_message(Role::User, "two"));
    run(&driver, history);
    let sent = mock.sent.lock();
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 2);
    assert_eq!(mock.http.load(Ordering::SeqCst), 0);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
    assert_eq!(sent.len(), 3);
    assert_eq!(sent[1]["previous_response_id"], "resp_first");
    assert!(sent[2].get("previous_response_id").is_none());
    assert_eq!(sent[2]["input"].as_array().unwrap().len(), 3);
}

#[test]
fn dropping_the_provider_stream_aborts_the_open_body() {
    let mock = Arc::new(Mock::default());
    mock.reject.store(true, Ordering::SeqCst);
    mock.hold_body.store(true, Ordering::SeqCst);
    let driver = driver(mock.clone());
    let request = call(vec![text_message(Role::User, "hold")]);
    let mut frames = ready(driver.request(request)).unwrap();
    assert!(
        frames
            .as_mut()
            .poll_frame(&mut Context::from_waker(Waker::noop()))
            .is_pending()
    );
    assert_eq!(mock.http.load(Ordering::SeqCst), 1);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 0);
    drop(frames);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
}

#[derive(Default)]
struct ScriptedHttp {
    calls: Lock<Vec<HttpRequest>>,
    replies: Lock<VecDeque<(u16, Headers, Vec<u8>)>>,
    held_count: Option<Arc<AtomicUsize>>,
}

impl HttpPort for ScriptedHttp {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        let held = self
            .held_count
            .as_ref()
            .filter(|_| request.url.ends_with("/count_tokens"));
        self.calls.lock().push(request);
        if let Some(aborts) = held {
            return Box::pin(async {
                Ok(HttpResponse {
                    status: 200,
                    headers: Headers::new(),
                    chunks: Box::pin(Holding),
                    abort: Box::new(AbortCount(aborts.clone())),
                })
            });
        }
        let (status, headers, bytes) = self.replies.lock().pop_front().expect("scripted reply");
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers,
                chunks: Box::pin(Chunks(Arc::new(Lock::new(VecDeque::from([bytes]))))),
                abort: Box::new(AbortCount(Arc::default())),
            })
        })
    }
}

fn scripted_reply(driver: &ModelDriver, input: CallRequest) -> FinalResponse {
    let mut stream = ready(driver.request(input)).unwrap();
    let observed = Arc::new(vis_codec::lock::Lock::new(None));
    let sink = observed.clone();
    stream.as_mut().observe_input(Arc::new(move |count| {
        sink.set(Some(count));
        Box::pin(async {})
    }));
    let mut cx = Context::from_waker(Waker::noop());
    loop {
        match stream.as_mut().poll_frame(&mut cx) {
            Poll::Ready(Some(ProviderFrame::Reply(reply))) => {
                let expected = reply
                    .continuation
                    .exact_input_count
                    .as_ref()
                    .map(|n| n.tokens)
                    .or(reply.continuation.estimated_input_tokens);
                assert_eq!(observed.get(), expected);
                return *reply;
            }
            Poll::Ready(Some(ProviderFrame::Event(_) | ProviderFrame::Cache(_))) => {}
            other => panic!("expected a scripted reply: {other:?}"),
        }
    }
}

fn vision_driver(replies: &[&str]) -> (ModelDriver, Arc<ScriptedHttp>) {
    let transport = Arc::new(ScriptedHttp {
        replies: Lock::new(replies.iter().map(|text| (200, Headers::from([(Header::ContentType, "application/json".into())]), json!({"choices":[{"index":0,"message":{"role":"assistant","content":text},"finish_reason":"stop"}]}).to_string().into_bytes())).collect()),
        ..ScriptedHttp::default()
    });
    let mut eyes = Model::from_name("eyes");
    eyes.vision = Some(true);
    let config = Configured {
        providers: vec![Definition {
            id: "local".into(),
            base_url: Some("http://local".into()),
            style: Some(ApiStyle::Chat),
            models: vec![Model::from_name("glm-5.3"), eyes],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let time = Arc::new(Time::default());
    let driver = ModelDriver::builder(
        config,
        transport.clone(),
        time.clone(),
        time,
        Arc::new(Mock::default()),
    )
    .build();
    (driver, transport)
}

fn image_call() -> CallRequest {
    let image = Content::Image {
        url: "data:image/png;base64,AAAA".into(),
        detail: None,
    };
    let mut input = call(vec![
        text_message(Role::User, "private history"),
        Message::new(Role::User, vec![image.into()]),
    ]);
    input.route = Some(Route {
        provider: "local".into(),
        model: "glm-5.3".into(),
    });
    input
}

#[test]
fn replayed_image_keeps_the_text_model_and_reuses_the_description() {
    let (driver, transport) = vision_driver(&["blue square", "answer", "again"]);
    for _ in 0..2 {
        let reply = scripted_reply(&driver, image_call());
        assert_eq!(reply.route.unwrap().model, "glm-5.3");
        assert!(reply.continuation.routing_trace.is_empty());
    }
    let calls = transport.calls.lock();
    let bodies: Vec<_> = calls
        .iter()
        .map(|r| String::from_utf8_lossy(&r.body))
        .collect();
    assert_eq!(bodies.len(), 3);
    assert!(!bodies[0].contains("private history"));
    assert!(bodies[0].contains("data:image"));
    for body in &bodies[1..] {
        assert!(!body.contains("data:image"));
        assert!(body.contains("blue square"));
        assert!(body.contains("private history"));
    }
}

#[test]
fn failed_description_does_not_move_the_turn_or_retry_on_replay() {
    let (driver, transport) = vision_driver(&["", "answer", "again"]);
    for _ in 0..2 {
        let reply = scripted_reply(&driver, image_call());
        assert_eq!(reply.route.unwrap().model, "glm-5.3");
    }
    let calls = transport.calls.lock();
    assert_eq!(calls.len(), 3);
    assert!(String::from_utf8_lossy(&calls[1].body).contains("Image unavailable"));
}

#[test]
fn evicted_pixels_only_reach_the_helper_once() {
    let (driver, transport) = vision_driver(&["disabled", "blue square", "answer", "again"]);
    for enabled in [false, true, true] {
        let mut input = image_call();
        input.route.as_mut().unwrap().model = "eyes".into();
        input.turn_features = Some(TurnFeatures {
            vision_fallback_describe: Some(enabled),
            ..TurnFeatures::default()
        });
        input.request_mut().evicted_image = Some(
            vis_llm_providers::canonical::EvictedImage {
                message: 0,
                offset: 15,
                url: "data:image/png;base64,BBBB".into(),
            }
            .into(),
        );
        assert!(
            !serde_json::to_string(&input.request)
                .unwrap()
                .contains("BBBB")
        );
        scripted_reply(&driver, input);
    }
    let calls = transport.calls.lock();
    assert_eq!(calls.len(), 4);
    assert!(!String::from_utf8_lossy(&calls[0].body).contains("BBBB"));
    let helper = String::from_utf8_lossy(&calls[1].body);
    assert!(helper.contains("BBBB") && !helper.contains("private history"));
    for call in &calls[2..] {
        let body = String::from_utf8_lossy(&call.body);
        assert!(body.contains("blue square") && !body.contains("BBBB"));
    }
}

#[test]
fn vision_target_or_disabled_descriptions_use_the_normal_image_route() {
    for enabled in [false, true] {
        let (driver, transport) = vision_driver(&["answer"]);
        let mut input = image_call();
        if enabled {
            input.route.as_mut().unwrap().model = "eyes".into();
        } else {
            input.turn_features = Some(TurnFeatures {
                vision_fallback_describe: Some(false),
                ..TurnFeatures::default()
            });
        }
        assert_eq!(scripted_reply(&driver, input).route.unwrap().model, "eyes");
        let calls = transport.calls.lock();
        assert_eq!(calls.len(), 1);
        let body = String::from_utf8_lossy(&calls[0].body);
        assert!(body.contains("data:image") && body.contains("private history"));
    }
}

#[path = "preflight_tests.rs"]
mod preflight;

#[test]
fn quota_blocks_the_provider_across_turns_until_reset() {
    let ok = || {
        (200, Headers::from([(Header::ContentType, "application/json".into())]), br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}]}"#.to_vec())
    };
    let transport = Arc::new(ScriptedHttp {
        replies: Lock::new(VecDeque::from([
            (
                429,
                Headers::new(),
                br#"{"error":{"type":"usage_limit_reached","resets_in_seconds":120}}"#.to_vec(),
            ),
            ok(),
            ok(),
            ok(),
        ])),
        ..ScriptedHttp::default()
    });
    let define = |id: &str, model: &str| Definition {
        id: id.into(),
        base_url: Some(format!("http://{id}")),
        style: Some(ApiStyle::Chat),
        models: vec![Model::from_name(model)],
        ..Definition::default()
    };
    let config = Configured {
        providers: vec![define("p1", "m1"), define("p2", "m2")],
        ..Configured::default()
    };
    let time = Arc::new(Time::default());
    let driver = ModelDriver::builder(
        config,
        transport.clone(),
        time.clone(),
        time.clone(),
        Arc::new(Mock::default()),
    )
    .build();
    let turn = || {
        scripted_reply(&driver, call(vec![text_message(Role::User, "hi")]))
            .route
            .unwrap()
            .model
    };
    assert_eq!(turn(), "m2");
    time.0.store(119_999, Ordering::SeqCst);
    assert!(!driver.route_available("p1"));
    let scoped = |id| {
        driver.scoped(
            "project",
            vec![define(id, "custom")],
            Arc::new(Mock::default()),
        )
    };
    assert!(!scoped("project").route_available("p1"));
    assert!(scoped("p1").route_available("p1"));
    assert_eq!(turn(), "m2");
    time.0.store(120_000, Ordering::SeqCst);
    assert_eq!(turn(), "m1");
    assert_eq!(transport.calls.lock().len(), 4);
}

#[test]
fn fallback_trace_matches_the_recorded_routing() {
    let rows: Vec<Value> = serde_json::from_str(include_str!(
        "../../../../../../tests/providers/routing.json"
    ))
    .unwrap();
    assert_eq!(rows.len(), 4);
    for row in rows {
        let status = u16::try_from(row["status"].as_u64().unwrap()).unwrap();
        let given: BTreeMap<String, String> =
            serde_json::from_value(row["headers"].clone()).unwrap_or_default();
        let headers = given.iter().map(|(k, v)| (k.as_str(), v.clone())).collect();
        let model_error = status == 400;
        let transport = Arc::new(ScriptedHttp {
            replies: Lock::new(VecDeque::from([
                (status, headers, row["body"].as_str().unwrap().as_bytes().to_vec()),
                (200, Headers::from([(Header::ContentType, "application/json".into())]), br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}]}"#.to_vec()),
            ])),
            ..ScriptedHttp::default()
        });
        let define = |id: &str, models: &[&str]| Definition {
            id: id.into(),
            base_url: Some(format!("http://{id}")),
            style: Some(ApiStyle::Chat),
            models: models.iter().copied().map(Model::from_name).collect(),
            ..Definition::default()
        };
        let config = Configured {
            providers: if model_error {
                vec![define("p1", &["m1", "m2"])]
            } else {
                vec![define("p1", &["m1"]), define("p2", &["m2"])]
            },
            ..Configured::default()
        };
        let time = Arc::new(Time::default());
        let driver = ModelDriver::builder(
            config,
            transport.clone(),
            time.clone(),
            time,
            Arc::new(Mock::default()),
        )
        .with_retry_policy(RetryPolicy {
            delays_ms: vec![],
            budget_ms: 0,
            ..Default::default()
        })
        .build();
        let reply = scripted_reply(&driver, call(vec![text_message(Role::User, "hi")]));
        assert_eq!(reply.route.unwrap().model, "m2");
        let calls: Vec<_> = transport
            .calls
            .lock()
            .iter()
            .map(|call| {
                let id = call
                    .url
                    .strip_prefix("http://")
                    .unwrap()
                    .split('/')
                    .next()
                    .unwrap();
                let body: Value = serde_json::from_slice(&call.body).unwrap();
                json!([id, body["model"]])
            })
            .collect();
        assert_eq!(json!(calls), row["calls"]);
        assert_eq!(
            serde_json::to_value(reply.continuation).unwrap()["routing_trace"],
            row["trace"]
        );
    }
}

#[test]
fn response_header_timeout_reports_same_route_retry_evidence() {
    let time = Arc::new(Time::default());
    time.1.store(true, Ordering::SeqCst);
    let mock = Arc::new(Mock {
        late_headers: Some(time.clone()),
        ..Mock::default()
    });
    mock.reject.store(true, Ordering::SeqCst);
    let driver = with_time(mock.clone(), time)
        .with_policy(
            Arc::new(()),
            Timeouts {
                headers: 5,
                ..Timeouts::default()
            },
        )
        .build();
    let mut retries = Vec::new();
    run_retried(
        &driver,
        vec![text_message(Role::User, "Headers")],
        &mut retries,
    );
    assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    assert_eq!(
        retries,
        [Retry {
            reason: "no-response".into(),
            message: "Stream TTFT timeout (5ms with no response headers).".into(),
            model: "gpt-6.2-sol".into(),
            attempt: 1,
            max_retries: 3,
            delay_ms: 1000,
        }]
    );
}

#[test]
fn ready_comment_pings_do_not_extend_the_semantic_deadline() {
    let time = Arc::new(Time::default());
    let mock = Arc::new(Mock::default());
    mock.reject.store(true, Ordering::SeqCst);
    mock.ping_clock.replace(Some(time.clone()));
    let driver = with_time(mock.clone(), time)
        .with_policy(
            Arc::new(()),
            Timeouts {
                semantic: 5,
                ..Timeouts::default()
            },
        )
        .build();
    let mut request = call(vec![text_message(Role::User, "ping")]);
    request.turn_features = no_retry();
    let mut frames = ready(driver.request(request)).unwrap();
    let result = ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).unwrap();
    let ProviderFrame::Classified(failure) = result else {
        panic!("expected a stream timeout before any output");
    };
    assert_eq!(
        failure.stream.known(),
        Some(FailureCode::StreamSemanticTimeout)
    );
    assert_eq!(
        failure.stream.message,
        "Stream semantic timeout (5ms without model/progress event)."
    );
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
}

#[test]
fn first_byte_deadline_owns_the_phase_before_body_progress() {
    let time = Arc::new(Time::default());
    let mock = Arc::new(Mock {
        late_first_byte: true,
        ..Mock::default()
    });
    mock.reject.store(true, Ordering::SeqCst);
    mock.ping_clock.replace(Some(time.clone()));
    let driver = with_time(mock.clone(), time)
        .with_policy(
            Arc::new(()),
            Timeouts {
                semantic: 5,
                first_byte: 8,
                ..Timeouts::default()
            },
        )
        .build();
    run(&driver, vec![text_message(Role::User, "first byte")]);
    assert_eq!(mock.http.load(Ordering::SeqCst), 1);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
}

#[test]
fn provider_network_limits_override_the_driver_defaults() {
    let time = Arc::new(Time::default());
    let mock = Arc::new(Mock {
        late_first_byte: true,
        ..Mock::default()
    });
    mock.reject.store(true, Ordering::SeqCst);
    mock.ping_clock.replace(Some(time.clone()));
    let driver = with_time(mock.clone(), time)
        .with_policy(
            Arc::new(()),
            Timeouts {
                first_byte: 8,
                ..Timeouts::default()
            },
        )
        .build();
    let mut config = Arc::unwrap_or_clone(driver.config());
    config.providers[0].network = NetworkTimeouts {
        first_byte_timeout_ms: Some(4),
        semantic_timeout_ms: Some(0),
        ..NetworkTimeouts::default()
    };
    driver.configure(config);
    let mut request = call(vec![text_message(Role::User, "first byte")]);
    request.turn_features = no_retry();
    let mut frames = ready(driver.request(request)).unwrap();
    let result = ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).unwrap();
    let ProviderFrame::Classified(failure) = result else {
        panic!("expected a provider timeout")
    };
    assert_eq!(failure.classification.category, Category::StreamInterrupted);
    assert_eq!(
        failure.stream.known(),
        Some(FailureCode::StreamFirstByteTimeout)
    );
    assert_eq!(
        failure.stream.message,
        "Stream first-byte timeout (4ms with no stream bytes)."
    );
    assert!(failure.classification.retryable);
    assert!(!failure.stream.reached_output);
    assert_eq!(mock.http.load(Ordering::SeqCst), 1);
    assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
}

#[test]
fn idle_and_total_deadlines_are_not_first_byte_timeouts() {
    for (limits, expected, message, category) in [
        (
            Timeouts {
                first_byte: 0,
                idle: 1,
                semantic: 0,
                ..Timeouts::default()
            },
            FailureCode::StreamIdleTimeout,
            "Stream idle timeout (1ms with no bytes).",
            Category::StreamInterrupted,
        ),
        (
            Timeouts {
                wall: 2,
                ..Timeouts::default()
            },
            FailureCode::RequestTimeout,
            "Provider request timed out (2ms).",
            Category::UpstreamTimeout,
        ),
    ] {
        let time = Arc::new(Time::default());
        let mock = Arc::new(Mock::default());
        mock.reject.store(true, Ordering::SeqCst);
        mock.ping_clock.replace(Some(time.clone()));
        let driver = with_time(mock.clone(), time)
            .with_policy(Arc::new(()), limits)
            .build();
        let mut request = call(vec![text_message(Role::User, "idle")]);
        request.turn_features = no_retry();
        let mut frames = ready(driver.request(request)).unwrap();
        let result = ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).unwrap();
        let ProviderFrame::Classified(failure) = result else {
            panic!("expected a provider timeout")
        };
        assert_eq!(failure.stream.known(), Some(expected));
        assert_eq!(failure.stream.message, message);
        assert_eq!(failure.classification.category, category);
        assert_eq!(mock.aborted.load(Ordering::SeqCst), 1);
    }
}

fn scripted_frames(driver: &ModelDriver, input: CallRequest) -> Result<FinalResponse, String> {
    let mut stream = ready(driver.request(input)).unwrap();
    let mut cx = Context::from_waker(Waker::noop());
    loop {
        match stream.as_mut().poll_frame(&mut cx) {
            Poll::Ready(Some(ProviderFrame::Reply(reply))) => return Ok(*reply),
            Poll::Ready(Some(ProviderFrame::Classified(failure))) => {
                return Err(format!("{failure:?}"));
            }
            Poll::Ready(Some(ProviderFrame::Failure(failure))) => return Err(failure.message),
            Poll::Ready(Some(_)) => {}
            other => panic!("expected a scripted result: {other:?}"),
        }
    }
}

fn routed(
    replies: Vec<(u16, &'static [u8])>,
    policy: RetryPolicy,
) -> (ModelDriver, Arc<ScriptedHttp>) {
    routed_to(&["p1", "p2"], replies, policy)
}

fn routed_to(
    ids: &[&str],
    replies: Vec<(u16, &'static [u8])>,
    policy: RetryPolicy,
) -> (ModelDriver, Arc<ScriptedHttp>) {
    let json = || Headers::from([(Header::ContentType, "application/json".into())]);
    let transport = Arc::new(ScriptedHttp {
        replies: Lock::new(
            replies
                .into_iter()
                .map(|(status, body)| (status, json(), body.to_vec()))
                .collect(),
        ),
        ..ScriptedHttp::default()
    });
    let define = |id: &str, model: &str| Definition {
        id: id.into(),
        base_url: Some(format!("http://{id}")),
        style: Some(ApiStyle::Chat),
        models: vec![Model::from_name(model)],
        ..Definition::default()
    };
    let config = Configured {
        providers: ids
            .iter()
            .enumerate()
            .map(|(i, id)| define(id, &format!("m{}", i + 1)))
            .collect(),
        ..Configured::default()
    };
    let time = Arc::new(Time::default());
    let driver = ModelDriver::builder(
        config,
        transport.clone(),
        time.clone(),
        time,
        Arc::new(Mock::default()),
    )
    .with_retry_policy(policy)
    .build();
    (driver, transport)
}

const ROUTED_OK: &[u8] = br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}],"usage":{"prompt_tokens":15,"completion_tokens":5,"total_tokens":20}}"#;

#[test]
fn router_budget_refuses_calls_after_the_spend_limit() {
    let policy = RetryPolicy::default().overlay(foreign::view(json!({"budget":{"max_tokens":20}})));
    let (driver, transport) = routed(vec![(200, ROUTED_OK), (200, ROUTED_OK)], policy);
    assert!(scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).is_ok());
    let refused = scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).unwrap_err();
    assert!(refused.contains("Token budget exhausted"), "{refused}");
    assert_eq!(transport.calls.lock().len(), 1);
    // `tokens.pricing` prices the model for the cost limit: 15 + 5 tokens at 1 USD per token.
    let policy = RetryPolicy::default().overlay(foreign::view(json!({
        "budget":{"max_cost":20.0},
        "tokens":{"pricing":{"m1":{"input":1_000_000,"output":1_000_000}}}
    })));
    let (driver, _) = routed(vec![(200, ROUTED_OK), (200, ROUTED_OK)], policy);
    assert!(scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).is_ok());
    let refused = scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).unwrap_err();
    assert!(refused.contains("Cost budget exhausted"), "{refused}");
}

#[test]
fn router_transient_status_codes_decide_the_fallback() {
    let routed_ids = |transport: &ScriptedHttp| -> Vec<String> {
        transport
            .calls
            .lock()
            .iter()
            .map(|c| {
                c.url
                    .trim_start_matches("http://")
                    .split('/')
                    .next()
                    .unwrap()
                    .to_owned()
            })
            .collect()
    };
    let error: &[u8] = br#"{"error":{"message":"busy"}}"#;
    let base = RetryPolicy {
        delays_ms: vec![],
        budget_ms: 0,
        ..RetryPolicy::default()
    };
    // 418 is not transient by default, but the option makes it so.
    let policy = base
        .clone()
        .overlay(foreign::view(json!({"transient_status_codes":[418]})));
    let (driver, transport) = routed(vec![(418, error), (200, ROUTED_OK)], policy);
    let reply = scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).unwrap();
    assert_eq!(reply.route.unwrap().model, "m2");
    assert_eq!(routed_ids(&transport), ["p1", "p2"]);
    // 503 is transient by default, but a list without it stops at the first provider.
    let policy = base.overlay(foreign::view(json!({"transient_status_codes":[418]})));
    let (driver, transport) = routed(vec![(503, error), (200, ROUTED_OK)], policy);
    assert!(scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).is_err());
    assert_eq!(routed_ids(&transport), ["p1"]);
}

#[test]
fn one_failing_call_does_not_cool_the_provider_for_later_calls() {
    let busy: &[u8] = br#"{"error":{"message":"upstream closed"}}"#;
    let policy = RetryPolicy {
        delays_ms: vec![0, 0, 0, 0],
        budget_ms: u64::MAX,
        ..RetryPolicy::default()
    };
    let mut replies = vec![(503, busy); 5];
    replies.push((200, ROUTED_OK));
    let (driver, transport) = routed_to(&["p1"], replies, policy);
    let one = |text: &str| {
        let mut request = call(vec![text_message(Role::User, text)]);
        request.route = Some(vis_llm_providers::canonical::Route {
            provider: "p1".into(),
            model: "m1".into(),
        });
        request
    };
    // The first call retries and then fails with the provider's own status.
    let failed = scripted_frames(&driver, one("first")).unwrap_err();
    assert!(!failed.contains("cooldown"), "{failed}");
    assert_eq!(transport.calls.lock().len(), 5);
    // A later call still reaches the provider.
    assert!(scripted_frames(&driver, one("second")).is_ok());
    assert_eq!(transport.calls.lock().len(), 6);
}

/// Each attempt takes 190 s and then drops the connection, before any byte.
struct SlowDrop(Arc<Time>, AtomicUsize);
impl HttpPort for SlowDrop {
    fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        self.1.fetch_add(1, Ordering::SeqCst);
        self.0.0.fetch_add(190_000, Ordering::SeqCst);
        Box::pin(async { Err(PortError::Transport) })
    }
}

#[test]
fn slow_dropped_attempts_still_use_the_whole_retry_ladder() {
    // Session be229bca: one 190 s attempt spent the 180 s budget, so a
    // dropped connection was never retried. As in Codex, only the waits
    // between attempts count.
    let time = Arc::new(Time(AtomicU64::new(0), AtomicBool::new(true)));
    let transport = Arc::new(SlowDrop(time.clone(), AtomicUsize::new(0)));
    let config = Configured {
        providers: vec![Definition {
            id: "p1".into(),
            base_url: Some("http://p1".into()),
            style: Some(ApiStyle::Chat),
            models: vec![Model::from_name("m1")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        transport.clone(),
        time.clone(),
        time,
        Arc::new(Mock::default()),
    )
    .with_retry_policy(RetryPolicy {
        delays_ms: vec![1000, 1000, 1000],
        ..RetryPolicy::default()
    })
    .build();
    let failed = scripted_frames(&driver, call(vec![text_message(Role::User, "hi")])).unwrap_err();
    assert_eq!(transport.1.load(Ordering::SeqCst), 4, "{failed}");
    assert!(
        failed.contains("Provider connection dropped. Gave up after 4 attempts in 763 s."),
        "{failed}"
    );
}

/// One call on a driver whose sleeps end at once; answers the parts and the sleeps.
fn run_sleeping(mock: &Arc<Mock>, calls: usize) -> (Vec<Part>, Vec<u64>) {
    let time = Arc::new(Sleeps::default());
    let driver = with_time(mock.clone(), time.clone()).build();
    let mut parts = Vec::new();
    for _ in 0..calls {
        parts = run(&driver, vec![text_message(Role::User, "one")]);
    }
    let sleeps = time.1.lock().clone();
    (parts, sleeps)
}
fn texts(parts: &[Part]) -> String {
    format!("{parts:?}")
}

#[test]
fn failed_websocket_connects_retry_then_the_same_call_ends_over_http() {
    let mock = Arc::new(Mock::default());
    mock.connect_errors
        .lock()
        .extend((0..6).map(|_| PortError::Transport));
    let (parts, sleeps) = run_sleeping(&mock, 2);
    assert!(texts(&parts).contains("first"));
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 6);
    assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    assert_eq!(sleeps, [250, 500, 1000, 2000, 4000]);
}

#[test]
fn dropped_websocket_streams_retry_then_the_same_call_ends_over_http() {
    let mock = Arc::new(Mock::default());
    mock.read_errors
        .lock()
        .extend((0..6).map(|_| PortError::Transport));
    let (parts, sleeps) = run_sleeping(&mock, 2);
    assert!(texts(&parts).contains("first"));
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 6);
    assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    assert_eq!(sleeps, [250, 500, 1000, 2000, 4000]);
}

/// The caller already got thinking, so the route retries and says that the thinking is void.
#[test]
fn a_socket_lost_after_thinking_is_a_visible_retry() {
    let mock = Arc::new(Mock::default());
    let thinking = json!({"type":"response.reasoning_summary_text.delta","item_id":"rs_1",
        "output_index":0,"summary_index":0,"delta":"old"});
    mock.response
        .lock()
        .extend([thinking.to_string().into_bytes(), b"lost".to_vec()]);
    let driver = with_time(mock, Arc::new(Sleeps::default())).build();
    let mut retries = Vec::new();
    run_retried(
        &driver,
        vec![text_message(Role::User, "Think")],
        &mut retries,
    );
    assert_eq!(retries.len(), 1, "{retries:?}");
}

#[test]
fn busy_websocket_upgrade_keeps_its_retry_after_across_the_switch_to_http() {
    let mock = Arc::new(Mock::default());
    mock.connect_errors
        .lock()
        .extend((0..6).map(|_| PortError::Rejected {
            status: 429,
            headers: Headers::from([(Header::RetryAfter, "3".into())]),
        }));
    let (parts, sleeps) = run_sleeping(&mock, 1);
    assert!(texts(&parts).contains("first"));
    assert_eq!(mock.handshakes.load(Ordering::SeqCst), 6);
    assert_eq!(mock.http.load(Ordering::SeqCst), 1);
    assert_eq!(sleeps, [3000; 6]);
}

#[test]
fn request_too_large_for_the_websocket_goes_to_http_at_once() {
    for read in [false, true] {
        let mock = Arc::new(Mock::default());
        let errors = if read {
            &mock.read_errors
        } else {
            &mock.send_errors
        };
        errors.lock().push_back(PortError::LimitExceeded);
        let (parts, sleeps) = run_sleeping(&mock, 2);
        assert!(texts(&parts).contains("first"));
        assert_eq!(mock.handshakes.load(Ordering::SeqCst), 1);
        assert_eq!(mock.http.load(Ordering::SeqCst), 2);
        assert!(sleeps.is_empty(), "{sleeps:?}");
    }
}

#[test]
fn paired_result_continues_the_stamped_assistant_reply() {
    let mock = Arc::new(Mock::default());
    let driver = driver(mock.clone());
    let mut history = vec![text_message(Role::User, "one")];
    let mut reply = terminal("first");
    reply["response"]["output"] = json!([{"type":"function_call","name":"py3","id":"fc_1","call_id":"call_1","arguments":"{}"}]);
    mock.response
        .lock()
        .push_back(serde_json::to_vec(&reply).unwrap());
    let parts = run(&driver, history.clone());
    mock.response.lock().clear();
    let Content::ToolCall(call) = &parts[0].content else {
        panic!("expected a tool call")
    };
    let id = call.id.clone();
    let mut answer = Message::new(Role::Assistant, parts)
        .with_kind(vis_llm_providers::canonical::MessageKind::ToolCall);
    answer.origin = Some(
        Route {
            provider: "openai-codex".into(),
            model: "gpt-6.2-sol".into(),
        }
        .into(),
    );
    answer.finish = Some(FinishReason::ToolCalls);
    history.push(answer);
    history.push(Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id,
                text: "42".into(),
                is_error: false,
            }
            .into(),
        ],
    ));
    run(&driver, history);
    let sent = mock.sent.lock();
    assert_eq!(sent[1]["previous_response_id"], "resp_first");
    assert_eq!(
        sent[1]["input"],
        json!([{"type":"function_call_output","call_id":"call_1","output":"42"}])
    );
}

#[test]
fn http_unsupported_encoding_retries_identical_plain_body_once() {
    let mock = Arc::new(Mock::default());
    mock.reject.store(true, Ordering::SeqCst);
    mock.reject_encoding.store(true, Ordering::SeqCst);
    let driver = driver(mock.clone());
    run(&driver, vec![text_message(Role::User, "abc".repeat(4096))]);
    assert_eq!(mock.http.load(Ordering::SeqCst), 2);
    let bodies = mock.sent_bodies.lock();
    assert_eq!(bodies[0], bodies[1]);
}

#[test]
fn changed_history_replays_the_whole_transcript() {
    let mock = Arc::new(Mock::default());
    let driver = driver(mock.clone());
    let answer = run(&driver, vec![text_message(Role::User, "one")]);
    run(
        &driver,
        vec![
            text_message(Role::User, "folded"),
            Message::new(Role::Assistant, answer),
            text_message(Role::User, "next"),
        ],
    );
    let sent = mock.sent.lock();
    assert!(sent[1].get("previous_response_id").is_none());
    assert_eq!(sent[1]["input"].as_array().unwrap().len(), 3);
}

#[test]
fn partial_or_duplicate_tool_results_never_advance_the_cursor() {
    use vis_llm_providers::canonical::ToolCall;
    let facts = ProviderFacts {
        codex: true,
        provider: "openai-codex".into(),
        base_url: "https://chatgpt.com/backend-api".into(),
        headers: Headers::from([(Header::ChatgptAccountId, "account".into())]),
        ..ProviderFacts::default()
    };
    let mut request = CanonicalRequest {
        model: "gpt-5.5".into(),
        cache_key: Some("session".into()),
        messages: vec![
            text_message(Role::System, "stay"),
            text_message(Role::User, "hi"),
        ],
        ..CanonicalRequest::default()
    };
    let first = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    let mut reply = FinalResponse::default();
    reply.continuation.terminal_kind = Some(TerminalKind::Finished);
    reply.continuation.response_id = Some("resp_1".into());
    let cursor = first.cursor(&reply).unwrap();
    let tool = |id: &str| {
        Part::from(Content::ToolCall(ToolCall {
            id: id.into(),
            name: "py3".into(),
            input: json!({}),
        }))
    };
    let output = |id: &str| {
        Part::from(Content::ToolResult {
            id: id.into(),
            text: "OK".into(),
            is_error: false,
        })
    };
    request
        .messages
        .push(Message::new(Role::Assistant, vec![tool("a"), tool("b")]));
    for parts in [
        vec![output("a")],
        vec![output("a"), output("a")],
        vec![output("a"), output("other")],
    ] {
        request.messages.push(Message::new(Role::User, parts));
        assert!(CodexSocketRequest::resume(&request, &facts, &cursor, 2).is_none());
        request.messages.pop();
    }
    request
        .messages
        .push(Message::new(Role::User, vec![output("b"), output("a")]));
    let next = CodexSocketRequest::resume(&request, &facts, &cursor, 2).unwrap();
    let frame: Value =
        serde_json::from_slice(&next.frame(Some((&cursor, 0)), None, false)).unwrap();
    assert_eq!(frame["instructions"], "stay");
    assert_eq!(frame["input"].as_array().unwrap().len(), 2);
    request.messages[0] = text_message(Role::System, "changed");
    assert!(CodexSocketRequest::resume(&request, &facts, &cursor, 2).is_none());
}

#[test]
fn settled_upload_turn_mark_keeps_the_cursor_only_for_identical_pixels() {
    use vis_llm_providers::canonical::MessageKind;
    for (changed, reject) in [(false, false), (true, false), (false, true)] {
        let mock = Arc::new(Mock::default());
        mock.reject_cursor.store(reject, Ordering::SeqCst);
        let driver = driver(mock.clone());
        let mut user = text_message(Role::User, "one").with_kind(MessageKind::UserRequest);
        user.parts.push(
            Content::Image {
                url: "data:image/png;base64,AAAA".into(),
                detail: None,
            }
            .into(),
        );
        let answer = run(&driver, vec![user.clone()]);
        user.parts.mark_upload_turn(1);
        if changed {
            user.parts[1].content = Content::Image {
                url: "data:image/png;base64,AAAB".into(),
                detail: None,
            };
        }
        let mut next = call(vec![
            user,
            Message::new(Role::Assistant, answer).with_kind(MessageKind::AssistantResponse),
            text_message(Role::User, "two"),
        ]);
        next.run.turn_id = "followup".into();
        let mut frames = ready(driver.request(next)).unwrap();
        while let Some(frame) = ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))) {
            if matches!(frame, ProviderFrame::Reply(_)) {
                break;
            }
        }
        let sent = mock.sent.lock();
        assert_eq!(sent[1]["previous_response_id"].is_string(), !changed);
        assert_eq!(
            sent[1]["input"].as_array().unwrap().len(),
            if changed { 3 } else { 1 }
        );
        if reject {
            assert!(sent[2].get("previous_response_id").is_none());
            assert_eq!(sent[2]["input"].as_array().unwrap().len(), 3);
            assert_eq!(
                sent[2]["input"][0]["content"][1]["image_url"],
                "data:image/png;base64,AAAA"
            );
        }
    }
}

#[test]
fn settled_pairs_require_the_original_result_and_exact_replay_id() {
    use vis_llm_providers::canonical::ToolCall;
    let pair = |id: &str, text: &str| {
        let call = Message::new(
            Role::Assistant,
            vec![
                Content::ToolCall(ToolCall {
                    id: id.into(),
                    name: "py3".into(),
                    input: json!({"code":"print(42)"}),
                })
                .into(),
            ],
        );
        let mut result = Message::new(
            Role::User,
            vec![
                Content::ToolResult {
                    id: id.into(),
                    text: text.into(),
                    is_error: false,
                }
                .into(),
            ],
        );
        result.parts.mark_result_scope(3, 2);
        [call, result]
    };
    let original = pair("call_1|item_1", "42");
    let replay = pair("vis_t3_i2_0", "42");
    assert!(is_same_history(&original, &replay));
    assert!(!is_same_history(&original, &pair("vis_t3_i2_0", "43")));
    assert!(!is_same_history(&original[..1], &replay[..1]));
    assert!(!is_same_history(
        &original,
        &[replay[0].clone(), original[1].clone()]
    ));
}
