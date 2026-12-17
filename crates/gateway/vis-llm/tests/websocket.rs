#![cfg(feature = "native-websocket")]
use futures_util::{SinkExt, StreamExt};
use serde_json::{Value, json};
use std::{future::poll_fn, time::Duration};
use tokio::{net::TcpListener, time::timeout};
use tokio_tungstenite::{
    accept_hdr_async,
    tungstenite::{
        Message,
        handshake::server::{ErrorResponse, Request, Response},
        http::HeaderValue,
        protocol::{CloseFrame, frame::coding::CloseCode},
    },
};
use vis_llm::native::NativeWebSocket;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, Message as Transcript, Role, TerminalKind},
    codec::{
        StreamCodec,
        responses::{CodexSocketRequest, Stream, socket_event},
    },
    ports::{PortError, SocketLease, WebSocketPort},
    presets::{ApiStyle, preset},
};

/// The primary account file of a provider kind; creates its directory.
fn auth_path(home: &std::path::Path, kind: &str) -> std::path::PathBuf {
    let path =
        vis_llm::native::accounts::file(home, kind, &vis_llm::native::accounts::legacy_id(kind));
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    path
}

async fn event(lease: &mut SocketLease) -> Option<Result<Vec<u8>, PortError>> {
    timeout(
        Duration::from_secs(3),
        poll_fn(|cx| lease.frames.as_mut().poll_chunk(cx)),
    )
    .await
    .unwrap()
}

#[tokio::test]
async fn handshake_headers_frames_and_abort() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let base = format!("http://{}", listener.local_addr().unwrap());
    let task = tokio::spawn(async move {
        let (tcp, _) = listener.accept().await.unwrap();
        let mut ws = accept_hdr_async(tcp, |req: &Request, response: Response| {
            assert_eq!(req.uri().path(), "/codex/responses");
            assert_eq!(req.headers()["authorization"], "Bearer offline");
            assert_eq!(req.headers()["chatgpt-account-id"], "fixture-account");
            assert_eq!(req.headers()["session-id"], "fixture-session");
            assert_eq!(
                req.headers()["openai-beta"],
                "responses_websockets=2026-02-06"
            );
            Ok(response)
        })
        .await
        .unwrap();
        for (resp_id, previous) in [("first", None), ("next", Some("first"))] {
            let wire = ws.next().await.unwrap().unwrap().into_text().unwrap();
            let frame: Value = serde_json::from_str(&wire).unwrap();
            assert_eq!(frame["type"], "response.create");
            assert_eq!(frame["input"].as_array().unwrap().len(), 1);
            assert_eq!(frame["previous_response_id"].as_str(), previous);
            if previous.is_some() {
                assert_eq!(frame["client_metadata"]["x-codex-turn-state"], "sticky");
            }
            for frame in [
                json!({"type":"codex.rate_limits","headers":{"X-Codex-Turn-State":["sticky"]}}),
                json!({"type":"response.output_text.delta","output_index":0,"content_index":0,"delta":"hi"}),
                json!({"type":"response.completed","response":{"id":resp_id,"status":"completed","output":[]}}),
            ] {
                ws.send(Message::Text(frame.to_string().into()))
                    .await
                    .unwrap();
            }
        }
        assert!(
            timeout(Duration::from_secs(3), ws.next())
                .await
                .unwrap()
                .is_none_or(|v| v.is_err())
        );
    });
    let facts = preset("openai-codex").unwrap().facts(
        Some(&base),
        ApiStyle::Responses,
        Some("offline"),
        Some("fixture-account"),
    );
    let msg =
        |text: &str| Transcript::new(Role::User, vec![Content::Text { text: text.into() }.into()]);
    let mut request = CanonicalRequest {
        model: "gpt-6.2-sol".into(),
        messages: vec![msg("initial")],
        cache_key: Some("fixture-session".into()),
        ..CanonicalRequest::default()
    };
    let transport = NativeWebSocket::default();
    let first = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    let mut lease = transport
        .connect(first.url().into(), first.headers().clone())
        .await
        .unwrap();
    lease
        .sender
        .send(first.frame(None, None, false))
        .await
        .unwrap();
    let mut stream = Stream::new(&request, &facts);
    for _ in 0..3 {
        stream.feed(socket_event(&event(&mut lease).await.unwrap().unwrap()).unwrap());
    }
    let result = stream.response();
    assert_eq!(
        result.continuation.terminal_kind,
        Some(TerminalKind::Finished)
    );
    assert!(result.continuation.rate_limits.is_some());
    assert!(matches!(&result.parts[0].content, Content::Text { text } if text == "hi"));
    let cursor = first.cursor(&result).unwrap();
    request.messages.push(msg("next"));
    let next = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    lease
        .sender
        .send(next.frame(
            Some((&cursor, 1)),
            result.continuation.turn_state.as_deref(),
            false,
        ))
        .await
        .unwrap();
    let mut stream = Stream::new(&request, &facts);
    for _ in 0..3 {
        stream.feed(socket_event(&event(&mut lease).await.unwrap().unwrap()).unwrap());
    }
    assert_eq!(
        stream.response().continuation.response_id.as_deref(),
        Some("next")
    );
    let replay = CodexSocketRequest::new(&request, &facts, 2).unwrap();
    let full: Value =
        serde_json::from_slice(&replay.frame(Some((&cursor, 1)), None, false)).unwrap();
    assert_eq!(full["input"].as_array().unwrap().len(), 2);
    assert!(full.get("previous_response_id").is_none());
    assert!(full.get("client_metadata").is_none());
    lease.abort.abort();
    assert_eq!(event(&mut lease).await, Some(Err(PortError::Cancelled)));
    assert_eq!(event(&mut lease).await, None);
    task.await.unwrap();
}

/// Serves one WebSocket upgrade with `answer`, then runs `talk` on the socket.
async fn serve<F, T, R>(answer: F, talk: T) -> (String, tokio::task::JoinHandle<()>)
where
    F: FnOnce(Response) -> Result<Response, ErrorResponse> + Send + Unpin + 'static,
    T: FnOnce(tokio_tungstenite::WebSocketStream<tokio::net::TcpStream>) -> R + Send + 'static,
    R: Future<Output = ()> + Send,
{
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let base = format!("ws://{}/codex/responses", listener.local_addr().unwrap());
    let task = tokio::spawn(async move {
        let (tcp, _) = listener.accept().await.unwrap();
        if let Ok(ws) = accept_hdr_async(tcp, |_: &Request, response| answer(response)).await {
            talk(ws).await;
        }
    });
    (base, task)
}

#[tokio::test]
async fn refused_upgrade_reports_its_status_and_headers() {
    let (url, task) = serve(
        |_| {
            let mut refused = ErrorResponse::new(None);
            *refused.status_mut() = 429.try_into().unwrap();
            refused
                .headers_mut()
                .insert("retry-after", HeaderValue::from_static("3"));
            Err(refused)
        },
        |_| async {},
    )
    .await;
    let error = NativeWebSocket::default()
        .connect(url, Default::default())
        .await
        .err()
        .unwrap();
    match error {
        PortError::Rejected { status, headers } => {
            assert_eq!(status, 429);
            assert_eq!(headers["retry-after"], "3");
        }
        other => panic!("{other:?}"),
    }
    task.await.unwrap();
}

#[tokio::test]
async fn message_larger_than_the_announced_limit_is_not_sent() {
    let (url, task) = serve(
        |mut response| {
            response.headers_mut().insert(
                "x-codex-websocket-max-message-bytes",
                HeaderValue::from_static("64"),
            );
            Ok(response)
        },
        |mut ws| async move {
            let frame = ws.next().await.unwrap().unwrap().into_text().unwrap();
            assert_eq!(frame.as_str(), "small");
        },
    )
    .await;
    let mut lease = NativeWebSocket::default()
        .connect(url, Default::default())
        .await
        .unwrap();
    assert_eq!(
        lease.sender.send(vec![b'x'; 65]).await,
        Err(PortError::LimitExceeded)
    );
    lease.sender.send(b"small".to_vec()).await.unwrap();
    task.await.unwrap();
}

#[tokio::test]
async fn close_for_message_size_reports_the_limit() {
    let (url, task) = serve(Ok, |mut ws| async move {
        ws.close(Some(CloseFrame {
            code: CloseCode::Size,
            reason: "too big".into(),
        }))
        .await
        .unwrap();
    })
    .await;
    let mut lease = NativeWebSocket::default()
        .connect(url, Default::default())
        .await
        .unwrap();
    assert_eq!(event(&mut lease).await, Some(Err(PortError::LimitExceeded)));
    task.await.unwrap();
}

/// Live check against the real Codex service. Run with
/// `VIS_LIVE_CODEX_AUTH=~/.vis/openai-codex-auth.json cargo test -p vis-llm
/// --features native-websocket --test websocket live -- --ignored --nocapture`.
#[tokio::test]
#[ignore = "needs a signed-in Codex account and the network"]
async fn live_codex_round_trip_over_the_websocket() {
    let Ok(path) = std::env::var("VIS_LIVE_CODEX_AUTH") else {
        return;
    };
    let auth: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let model = std::env::var("VIS_LIVE_CODEX_MODEL").unwrap_or_else(|_| "gpt-6.2-sol".into());
    let facts = preset("openai-codex").unwrap().facts(
        None,
        ApiStyle::Responses,
        auth["access_token"].as_str(),
        auth["account_id"].as_str(),
    );
    let request = CanonicalRequest {
        model,
        messages: vec![Transcript::new(
            Role::User,
            vec![
                Content::Text {
                    text: "Reply with exactly: pong".into(),
                }
                .into(),
            ],
        )],
        cache_key: Some(format!("vis-live-{}", std::process::id())),
        stream: true,
        ..CanonicalRequest::default()
    };
    let form = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    eprintln!("url: {}", form.url());
    let mut lease = NativeWebSocket::default()
        .connect(form.url().into(), form.headers().clone())
        .await
        .unwrap();
    lease
        .sender
        .send(form.frame(None, None, false))
        .await
        .unwrap();
    let mut stream = Stream::new(&request, &facts);
    let mut events = 0;
    while !stream.ended() {
        let data = timeout(
            Duration::from_secs(120),
            poll_fn(|cx| lease.frames.as_mut().poll_chunk(cx)),
        )
        .await
        .unwrap()
        .expect("open socket")
        .unwrap();
        events += 1;
        stream.feed(socket_event(&data).unwrap());
    }
    let reply = stream.response();
    eprintln!(
        "events: {events}, terminal: {:?}",
        reply.continuation.terminal_kind
    );
    eprintln!("parts: {:?}", reply.parts);
    assert_eq!(
        reply.continuation.terminal_kind,
        Some(TerminalKind::Finished)
    );
    // The server announces its message limit on the upgrade, as Codex reads it.
    let mut probe =
        tokio_tungstenite::tungstenite::client::IntoClientRequest::into_client_request(form.url())
            .unwrap();
    for (name, value) in form.headers() {
        probe.headers_mut().insert(
            tokio_tungstenite::tungstenite::http::HeaderName::from_bytes(name.as_bytes()).unwrap(),
            HeaderValue::from_str(value).unwrap(),
        );
    }
    let (_, response) = tokio_tungstenite::connect_async(probe).await.unwrap();
    let announced = response
        .headers()
        .get("x-codex-websocket-max-message-bytes")
        .map(|v| v.to_str().unwrap().parse::<usize>().unwrap());
    eprintln!("announced limit: {announced:?}");
    let limit = announced.unwrap_or(4 << 20);
    assert_eq!(
        lease.sender.send(vec![b'x'; limit + 1]).await,
        Err(PortError::LimitExceeded)
    );
    lease.abort.abort();
}

/// HTTP that counts Codex calls and sends them to the real service.
struct CountingHttp {
    http: vis_llm::native::NativeHttp,
    calls: std::cell::Cell<usize>,
}
impl vis_llm_providers::ports::HttpPort for CountingHttp {
    fn send(
        &self,
        request: vis_llm_providers::ports::HttpRequest,
    ) -> vis_llm_providers::ports::LocalFuture<
        '_,
        Result<vis_llm_providers::ports::HttpResponse, PortError>,
    > {
        if request.url.contains("/codex/responses") {
            self.calls.set(self.calls.get() + 1);
        }
        self.http.send(request)
    }
}

/// A WebSocket port that never connects and counts the tries.
#[derive(Default)]
struct NoSocket(std::cell::Cell<usize>);
impl WebSocketPort for NoSocket {
    fn connect(
        &self,
        _: String,
        _: vis_llm_providers::ports::Headers,
    ) -> vis_llm_providers::ports::LocalFuture<'_, Result<SocketLease, PortError>> {
        self.0.set(self.0.get() + 1);
        Box::pin(async { Err(PortError::Transport) })
    }
}

/// Real time for a driver built in a test.
struct LiveTime(std::time::Instant);
impl vis_llm_providers::ports::ClockPort for LiveTime {
    fn wall_ms(&self) -> i64 {
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_millis()
            .try_into()
            .unwrap()
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.elapsed().as_millis().try_into().unwrap()
    }
}
impl vis_llm_providers::ports::TimerPort for LiveTime {
    fn sleep_ms(&self, ms: u64) -> vis_llm_providers::ports::LocalFuture<'_, ()> {
        Box::pin(tokio::time::sleep(Duration::from_millis(ms)))
    }
}

/// The signed-in Codex account file, the model and a counting HTTP port.
fn live_setup() -> Option<(Value, String, std::rc::Rc<CountingHttp>)> {
    let auth = std::env::var("VIS_LIVE_CODEX_AUTH").ok()?;
    let auth: Value = serde_json::from_str(&std::fs::read_to_string(auth).unwrap()).unwrap();
    let model = std::env::var("VIS_LIVE_CODEX_MODEL").unwrap_or_else(|_| "gpt-6.2-sol".into());
    let http = std::rc::Rc::new(CountingHttp {
        http: vis_llm::native::NativeHttp::default(),
        calls: Default::default(),
    });
    Some((auth, model, http))
}

/// One live call, keyed like an engine turn; answers the reply text and the seconds.
async fn live_call(driver: &vis_llm::ModelDriver, model: String, tag: &str) -> (String, u64) {
    use vis_engine::driver::{CallRequest, Provider, ProviderFrame, Run};
    let session = format!("vis-live-{tag}-{}", std::process::id());
    let started = std::time::Instant::now();
    let mut frames = driver
        .request(CallRequest {
            run: Run {
                session_id: session.clone(),
                turn_id: "live".into(),
                run_id: "live".into(),
            },
            route: None,
            iteration: 1,
            attempt: 0,
            request: CanonicalRequest {
                model,
                messages: vec![Transcript::new(
                    Role::User,
                    vec![
                        Content::Text {
                            text: "Reply with exactly: pong".into(),
                        }
                        .into(),
                    ],
                )],
                cache_key: Some(session),
                stream: true,
                ..CanonicalRequest::default()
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
    let reply = loop {
        match timeout(
            Duration::from_secs(180),
            poll_fn(|cx| frames.as_mut().poll_frame(cx)),
        )
        .await
        .unwrap()
        .expect("frame")
        {
            ProviderFrame::Reply(reply) => break reply,
            ProviderFrame::Failure(error) => panic!("{error:?}"),
            ProviderFrame::Classified(error) => panic!("{error:?}"),
            _ => {}
        }
    };
    (format!("{:?}", reply.parts), started.elapsed().as_secs())
}

/// The production host answers over the WebSocket and sends no Codex HTTP request.
#[tokio::test]
#[ignore = "needs a signed-in Codex account and the network"]
async fn live_host_answers_over_the_websocket() {
    use vis_llm::native::{
        ConfiguredModel, ConfiguredProvider, NativeOptions, ProviderConfig,
        native_providers_with_http,
    };
    let Some((_, model, http)) = live_setup() else {
        return;
    };
    let home = tempfile::tempdir().unwrap();
    std::fs::copy(
        std::env::var("VIS_LIVE_CODEX_AUTH").unwrap(),
        auth_path(home.path(), "openai-codex"),
    )
    .unwrap();
    let host = native_providers_with_http(
        ProviderConfig {
            providers: vec![ConfiguredProvider {
                id: "openai-codex".into(),
                models: vec![ConfiguredModel {
                    name: model.clone(),
                    ..Default::default()
                }],
                ..Default::default()
            }],
            ..Default::default()
        },
        NativeOptions::new(home.path().into()),
        http.clone(),
    );
    let (text, seconds) = live_call(&host.driver, model, "ws").await;
    eprintln!(
        "websocket: {} HTTP calls, {seconds} s, {text}",
        http.calls.get()
    );
    assert!(text.contains("pong"), "{text}");
    assert_eq!(http.calls.get(), 0);
}

/// A WebSocket that never connects costs five backoffs, then the same call ends over HTTP.
#[tokio::test]
#[ignore = "needs a signed-in Codex account and the network"]
async fn live_driver_falls_back_to_http_when_the_websocket_fails() {
    use vis_llm::{Configured, CredentialError, Credentials, Definition, ModelDriver, Resolved};
    struct Account(Value);
    impl Credentials for Account {
        fn resolve<'a>(
            &'a self,
            _: &'a str,
            _: Option<&'a str>,
        ) -> vis_llm_providers::ports::LocalFuture<'a, Result<Resolved, CredentialError>> {
            Box::pin(async {
                Ok(Resolved {
                    credential: self.0["access_token"].as_str().map(Into::into),
                    account: self.0["account_id"].as_str().map(Into::into),
                    ..Resolved::default()
                })
            })
        }
    }
    let Some((auth, model, http)) = live_setup() else {
        return;
    };
    let socket = std::rc::Rc::new(NoSocket::default());
    let time = std::rc::Rc::new(LiveTime(std::time::Instant::now()));
    let config = Configured {
        providers: vec![Definition {
            id: "openai-codex".into(),
            models: vec![vis_llm_providers::catalog::Model::from_name(model.clone())],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        http.clone(),
        time.clone(),
        time,
        std::rc::Rc::new(Account(auth)),
    )
    .with_websocket(socket.clone())
    .build();
    let (text, seconds) = live_call(&driver, model.clone(), "fallback").await;
    eprintln!(
        "fallback: {} WebSocket tries, {} HTTP calls, {seconds} s, {text}",
        socket.0.get(),
        http.calls.get()
    );
    assert!(text.contains("pong"), "{text}");
    assert_eq!((socket.0.get(), http.calls.get()), (6, 1));
    assert!(seconds >= 7, "backoff 0.25+0.5+1+2+4 s, got {seconds} s");
    // The session stays on HTTP, as in Codex.
    let (text, seconds) = live_call(&driver, model, "fallback").await;
    assert!(text.contains("pong"), "{text}");
    assert_eq!((socket.0.get(), http.calls.get()), (6, 2));
    assert!(seconds < 7, "{seconds} s");
}
