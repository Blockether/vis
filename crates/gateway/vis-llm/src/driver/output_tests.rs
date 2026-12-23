//! The output limit of a request, and a reply that the limit cut.
use super::*;
use crate::Resolved;
use serde_json::json;
use std::collections::VecDeque;
use std::sync::atomic::Ordering;
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::Role,
    ports::{Abort, ByteStream, HttpResponse, PortError},
};

struct Time;
impl ClockPort for Time {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        0
    }
}
impl TimerPort for Time {
    fn sleep_ms(&self, _: u64) -> LocalFuture<'_, ()> {
        Box::pin(async {})
    }
}
struct Chunks(VecDeque<Vec<u8>>, Arc<AtomicBool>);
impl ByteStream for Chunks {
    fn finish(self: Pin<&mut Self>) {
        self.1.store(true, Ordering::SeqCst);
    }

    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.pop_front().map(Ok))
    }
}
struct NoAbort;
impl Abort for NoAbort {
    fn abort(&self) {}
}

/// Keeps each request body and gives the cut reply of its protocol.
#[derive(Default)]
struct Host {
    sent: Lock<Vec<Value>>,
    /// Events to stream instead of the cut reply.
    events: Option<&'static str>,
    /// The driver told the connection that the reply is complete.
    finished: Arc<AtomicBool>,
}
impl HttpPort for Host {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        self.sent
            .lock()
            .push(serde_json::from_slice(&request.body).unwrap());
        let finished = self.finished.clone();
        if let Some(events) = self.events {
            return Box::pin(async move {
                Ok(HttpResponse {
                    status: 200,
                    headers: Headers::from([("content-type".into(), "text/event-stream".into())]),
                    chunks: Box::pin(Chunks(VecDeque::from([events.into()]), finished)),
                    abort: Box::new(NoAbort),
                })
            });
        }
        let body = if request.url.ends_with("/messages") {
            json!({"type":"message","stop_reason":"max_tokens","usage":{"output_tokens":7},
                "content":[{"type":"tool_use","id":"c","name":"py3","input":{"code":"cut"}}]})
        } else if request.url.ends_with("/responses") {
            json!({"status":"incomplete","incomplete_details":{"reason":"max_output_tokens"},
                "output":[{"type":"function_call","id":"fc_1","call_id":"c","name":"py3","arguments":"{\"code\":\"cut"}]})
        } else if request.url.contains(":generateContent") {
            json!({"candidates":[{"finishReason":"MAX_TOKENS",
                "content":{"parts":[{"functionCall":{"name":"py3","args":{"code":"cut"}}}]}}]})
        } else {
            json!({"choices":[{"index":0,"finish_reason":"length","message":{"role":"assistant",
                "tool_calls":[{"id":"c","function":{"name":"py3","arguments":"{\"code\":\"cut"}}]}}]})
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status: 200,
                headers: Headers::from([("content-type".into(), "application/json".into())]),
                chunks: Box::pin(Chunks(
                    VecDeque::from([body.to_string().into_bytes()]),
                    finished,
                )),
                abort: Box::new(NoAbort),
            })
        })
    }
}
impl Credentials for Host {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("k".into()),
                ..Resolved::default()
            })
        })
    }
}

/// Send one request of `chars` characters. Gives the sent body and the reply.
fn send(
    provider: &str,
    style: ApiStyle,
    model: Model,
    chars: usize,
    extra: Option<Value>,
) -> (Value, FinalResponse) {
    let host = Arc::new(Host::default());
    let Ok(reply) = run(&host, provider, style, model, chars, extra) else {
        panic!("a cut reply is a reply: {provider} {style:?}")
    };
    let body = host.sent.lock().last().unwrap().clone();
    (body, reply)
}

fn run(
    host: &Arc<Host>,
    provider: &str,
    style: ApiStyle,
    model: Model,
    chars: usize,
    extra: Option<Value>,
) -> Result<FinalResponse, Failed> {
    let config = Configured {
        providers: vec![Definition {
            id: provider.into(),
            base_url: Some("http://p.test/v1".into()),
            style: Some(style),
            models: vec![model],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        host.clone(),
        Arc::new(Time),
        Arc::new(Time),
        host.clone(),
    )
    .build();
    let call = CallRequest {
        run: Run {
            run_id: "run".into(),
            session_id: String::new(),
            turn_id: "turn".into(),
        },
        iteration: 0,
        route: None,
        attempt: 0,
        request: CanonicalRequest {
            model: "m".into(),
            messages: vec![text_message(Role::User, "a".repeat(chars))],
            ..CanonicalRequest::default()
        }
        .into(),
        extra_body: extra.and_then(|v| v.as_object().cloned()),
        reasoning_default: Value::Null,
        standing_context: None,
        turn_features: None,
        cache: None,
        history: None,
    };
    let slot = Slot::silent();
    let mut work = std::pin::pin!(driver.run(&call, &slot));
    let Poll::Ready(reply) = work
        .as_mut()
        .poll(&mut Context::from_waker(std::task::Waker::noop()))
    else {
        panic!("expected a scripted reply")
    };
    reply
}

#[test]
fn a_complete_stream_gives_its_connection_back_and_a_cut_one_does_not() {
    const TEXT: &str = "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"hi\"},\"finish_reason\":\"stop\"}]}\n\n";
    const DONE: &str = "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"hi\"},\"finish_reason\":\"stop\"}]}\n\ndata: [DONE]\n\n";
    for (events, complete) in [(DONE, true), (TEXT, false)] {
        let host = Arc::new(Host {
            events: Some(events),
            ..Host::default()
        });
        let _ = run(&host, "p", ApiStyle::Chat, model(None, None), 1, None);
        assert_eq!(host.finished.load(Ordering::SeqCst), complete, "{events}");
    }
}

fn model(context: Option<u64>, output_limit: Option<u64>) -> Model {
    Model {
        context,
        output_limit,
        ..Model::from_name("m")
    }
}

fn limit(style: ApiStyle, model: Model, chars: usize, extra: Option<Value>) -> Value {
    let (body, _) = send("p", style, model, chars, extra);
    match style {
        ApiStyle::Responses => body["max_output_tokens"].clone(),
        ApiStyle::Gemini => body["generationConfig"]["maxOutputTokens"].clone(),
        _ => body["max_tokens"].clone(),
    }
}

const STYLES: [ApiStyle; 4] = [
    ApiStyle::Chat,
    ApiStyle::Messages,
    ApiStyle::Responses,
    ApiStyle::Gemini,
];

#[test]
fn a_request_sends_the_whole_output_limit_of_the_model() {
    for style in STYLES {
        let known = model(Some(200_000), Some(64_000));
        assert_eq!(limit(style, known.clone(), 10, None), 64_000, "{style:?}");
        // A long input leaves less room in a small window, never less than what is free.
        let local = limit(style, model(Some(32_768), Some(32_768)), 40_000, None);
        let local = local.as_u64().unwrap();
        assert!(
            (8_192..32_768 - 4_096).contains(&local),
            "{style:?} {local}"
        );
        // The body that the user configured wins.
        let extra = Some(json!({"max_tokens":1234}));
        assert_eq!(limit(style, known, 10, extra), 1234, "{style:?}");
        let unknown = limit(style, model(Some(200_000), None), 10, None);
        if style == ApiStyle::Messages {
            assert_eq!(unknown, 32_000);
        } else {
            assert_eq!(unknown, Value::Null, "{style:?}");
        }
    }
}

#[test]
fn a_cut_reply_reaches_the_engine_with_its_calls_on_every_route() {
    for (provider, style) in STYLES
        .map(|style| ("p", style))
        .into_iter()
        .chain([("anthropic", ApiStyle::Messages)])
    {
        let (_, reply) = send(provider, style, model(None, None), 10, None);
        assert_eq!(
            reply.finish,
            Some(FinishReason::MaxTokens),
            "{provider} {style:?}"
        );
        assert!(
            matches!(&reply.parts[..], [part] if matches!(&part.content,
                Content::ToolCall(call) if call.input == json!({"code":"cut"}))),
            "{provider} {style:?} {:?}",
            reply.parts
        );
    }
}
