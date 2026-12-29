//! One layer retries a model call: which failures, how often, and what the caller sees.
use super::*;
use crate::Resolved;
use serde_json::json;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, Ordering};
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::Role,
    ports::{Abort, ByteStream, HttpResponse, PortError},
};

/// One scripted HTTP reply: status, headers, and its SSE frames.
#[derive(Clone)]
struct Answer(u16, Vec<(&'static str, &'static str)>, Vec<Value>);

struct Host {
    answers: Lock<VecDeque<Answer>>,
    last: Answer,
    sent: Lock<Vec<String>>,
    now: Arc<AtomicU64>,
    /// Time between two frames.
    pace: u64,
    sleeps: Lock<Vec<u64>>,
}
impl ClockPort for Host {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.now.load(Ordering::SeqCst)
    }
}
impl TimerPort for Host {
    fn sleep_ms(&self, ms: u64) -> BoxFuture<'_, ()> {
        // The port also times the reads. Those limits are longer than every retry wait.
        if ms > 100_000 {
            return Box::pin(std::future::pending());
        }
        self.sleeps.lock().push(ms);
        self.now.fetch_add(ms, Ordering::SeqCst);
        Box::pin(async {})
    }
}
struct Chunks(VecDeque<Vec<u8>>, Arc<AtomicU64>, u64);
impl ByteStream for Chunks {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        self.1.fetch_add(self.2, Ordering::SeqCst);
        Poll::Ready(self.0.pop_front().map(Ok))
    }
}
struct NoAbort;
impl Abort for NoAbort {
    fn abort(&self) {}
}
impl HttpPort for Host {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        self.sent.lock().push(request.url);
        let answer = self.answers.lock().pop_front();
        let Answer(status, headers, frames) = answer.unwrap_or_else(|| self.last.clone());
        let chunks = frames
            .iter()
            .map(|frame| format!("data: {frame}\n\n").into_bytes())
            .collect();
        let headers = [("content-type", "text/event-stream")]
            .into_iter()
            .chain(headers)
            .map(|(name, value)| (name.into(), value.into()))
            .collect();
        let chunks = Chunks(chunks, self.now.clone(), self.pace);
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers,
                chunks: Box::pin(chunks),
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
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("k".into()),
                ..Resolved::default()
            })
        })
    }
}

fn sse(frames: &[Value]) -> Answer {
    Answer(200, Vec::new(), frames.to_vec())
}
fn text(text: &str) -> Value {
    json!({"choices":[{"index":0,"delta":{"content":text}}]})
}
fn stop(reason: &str) -> Value {
    json!({"choices":[{"index":0,"delta":{},"finish_reason":reason}]})
}
fn error(kind: &str, message: &str) -> Value {
    json!({"error":{"type":kind,"message":message}})
}

struct Outcome {
    host: Arc<Host>,
    retries: Vec<Retry>,
    /// What the caller shows at the end.
    shown: String,
    result: Result<Box<FinalResponse>, Box<Failure>>,
}

fn host(answers: Vec<Answer>) -> Host {
    Host {
        last: answers.last().unwrap().clone(),
        answers: Lock::new(answers.into()),
        sent: Lock::default(),
        now: Arc::default(),
        pace: 0,
        sleeps: Lock::default(),
    }
}

/// Ask providers with these models in order, until the stream ends.
fn ask(host: Host, models: &[(&str, Model)], change: impl FnOnce(&mut CallRequest)) -> Outcome {
    let host = Arc::new(host);
    let config = Configured {
        providers: models
            .iter()
            .map(|(id, model)| Definition {
                id: (*id).into(),
                base_url: Some(format!("http://{id}.test/v1")),
                style: Some(ApiStyle::Chat),
                models: vec![model.clone()],
                ..Definition::default()
            })
            .collect(),
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        host.clone(),
        host.clone(),
        host.clone(),
        host.clone(),
    )
    .build();
    let mut call = CallRequest {
        run: Run {
            run_id: "run".into(),
            session_id: "session".into(),
            turn_id: "turn".into(),
        },
        iteration: 1,
        route: Some(Route {
            provider: models[0].0.into(),
            model: "m".into(),
        }),
        attempt: 0,
        request: CanonicalRequest {
            model: "m".into(),
            messages: vec![text_message(Role::User, "hi")],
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
    };
    change(&mut call);
    let ready = |work: &mut dyn FnMut(&mut Context<'_>) -> Poll<ProviderFrame>| {
        let mut cx = Context::from_waker(std::task::Waker::noop());
        for _ in 0..100 {
            if let Poll::Ready(frame) = work(&mut cx) {
                return frame;
            }
        }
        panic!("the script is stuck");
    };
    let mut request = driver.request(call);
    let Poll::Ready(Ok(mut frames)) = request
        .as_mut()
        .poll(&mut Context::from_waker(std::task::Waker::noop()))
    else {
        panic!("a stream")
    };
    let (mut shown, mut retries) = (String::new(), Vec::new());
    let result = loop {
        match ready(&mut |cx| {
            frames
                .as_mut()
                .poll_frame(cx)
                .map(|frame| frame.expect("a frame"))
        }) {
            ProviderFrame::Event(
                StreamEvent::TextDelta { text, .. } | StreamEvent::ThinkingDelta { text, .. },
            ) => shown.push_str(&text),
            ProviderFrame::Event(_) | ProviderFrame::Cache(_) => {}
            ProviderFrame::Retry(retry) => {
                shown.clear();
                retries.push(*retry);
            }
            ProviderFrame::Reply(reply) => break Ok(reply),
            ProviderFrame::Classified(failure) => break Err(failure),
            ProviderFrame::Failure(failure) => panic!("{failure:?}"),
        }
    };
    Outcome {
        host,
        retries,
        shown,
        result,
    }
}

fn model() -> Model {
    Model::from_name("m")
}

#[test]
fn transient_failures_after_output_share_one_budget() {
    let overload = error("overloaded_error", "Overloaded");
    for (end, waits) in [
        (Some(overload), &[1000, 2000, 4000, 8000, 15000, 15000][..]),
        (
            Some(error("rate_limit_error", "Slow down")),
            &[1000, 2000, 4000, 8000, 15000, 15000],
        ),
        (
            Some(error("server_error", "Internal")),
            &[1000, 2000, 4000, 8000, 15000, 15000],
        ),
        // The stream just ends.
        (None, &[1000, 2000, 4000]),
        (Some(stop("error")), &[1000, 2000, 4000]),
        (Some(stop("network_error")), &[1000, 2000, 4000]),
    ] {
        let frames: Vec<_> = [text("half")].into_iter().chain(end.clone()).collect();
        let out = ask(host(vec![sse(&frames)]), &[("p", model())], |_| {});
        assert_eq!(&*out.host.sleeps.lock(), waits, "{end:?}");
        assert_eq!(out.host.sent.lock().len(), waits.len() + 1, "{end:?}");
        assert_eq!(out.retries.len(), waits.len(), "{end:?}");
        for (at, retry) in out.retries.iter().enumerate() {
            assert_eq!((retry.attempt, retry.max_retries), (at + 1, waits.len()));
            assert_eq!(retry.delay_ms, waits[at]);
            assert!(!retry.message.is_empty() && !retry.reason.is_empty());
        }
        let failure = out.result.unwrap_err();
        assert!(failure.stream.message.contains("Gave up"), "{failure:?}");
    }
}

#[test]
fn a_later_engine_attempt_retries_too_and_shows_only_the_last_text() {
    let thinking = json!({"choices":[{"index":0,"delta":{"reasoning_content":"old thought"}}]});
    let out = ask(
        host(vec![
            sse(&[thinking]),
            sse(&[text("half")]),
            sse(&[text("whole"), stop("stop")]),
        ]),
        &[("p", model())],
        |call| call.attempt = 1,
    );
    assert_eq!(out.shown, "whole");
    assert_eq!(out.retries.len(), 2);
    assert!(out.result.is_ok());
}

#[test]
fn the_delay_of_the_provider_replaces_the_ladder() {
    let out = ask(
        host(vec![
            Answer(429, vec![("retry-after-ms", "250")], Vec::new()),
            Answer(503, vec![("retry-after", "7.5")], Vec::new()),
            sse(&[text("ok"), stop("stop")]),
        ]),
        &[("p", model())],
        |_| {},
    );
    assert!(out.result.is_ok());
    assert_eq!(&*out.host.sleeps.lock(), &[250, 7500]);
}

#[test]
fn final_errors_and_calls_without_retry_are_sent_once() {
    for frame in [
        error("insufficient_quota", "You exceeded your current quota"),
        error("authentication_error", "Invalid key"),
        stop("content_filter"),
        stop("some_new_reason"),
    ] {
        let out = ask(
            host(vec![sse(&[text("half"), frame.clone()])]),
            &[("p", model())],
            |_| {},
        );
        assert_eq!(out.host.sent.lock().len(), 1, "{frame}");
        assert!(out.result.is_err(), "{frame}");
        assert_eq!(out.shown, "half");
    }
    let out = ask(
        host(vec![sse(&[error("overloaded_error", "Overloaded")])]),
        &[("p", model())],
        |call| call.turn_features = serde_json::from_value(json!({"retry":false})).unwrap(),
    );
    assert_eq!(out.host.sent.lock().len(), 1);
    assert!(out.result.is_err());
}

#[test]
fn an_error_finish_reason_keeps_its_name_and_its_usage() {
    let out = ask(
        host(vec![sse(&[
            json!({"choices":[],"usage":{"prompt_tokens":5,"completion_tokens":2}}),
            stop("some_new_reason"),
        ])]),
        &[("p", model())],
        |_| {},
    );
    let failure = out.result.unwrap_err();
    assert!(
        failure.stream.message.contains("some_new_reason"),
        "{failure:?}"
    );
    assert_eq!(failure.recovery.usage.unwrap().output, 2);
}

#[test]
fn a_spent_budget_after_output_uses_the_next_provider_with_a_clean_step() {
    let mut answers = vec![sse(&[text("half")]); 4];
    answers.push(sse(&[text("whole"), stop("stop")]));
    let out = ask(host(answers), &[("a", model()), ("b", model())], |_| {});
    assert_eq!(out.shown, "whole");
    assert_eq!(
        out.result.unwrap().route.unwrap().provider,
        "b",
        "{:?}",
        out.host.sent.lock()
    );
    assert_eq!(out.host.sent.lock().len(), 5);
}

#[test]
fn an_unknown_window_sends_a_long_input() {
    let long = "word ".repeat(400_000);
    let long = |call: &mut CallRequest| {
        call.request_mut().messages = vec![text_message(Role::User, long.as_str())];
    };
    let answers = || host(vec![sse(&[text("ok"), stop("stop")])]);
    let out = ask(answers(), &[("p", model())], long);
    assert!(out.result.is_ok(), "{:?}", out.result);
    // A known window still refuses before a request goes out.
    let known = Model {
        context: Some(128_000),
        ..model()
    };
    let out = ask(answers(), &[("p", known)], long);
    assert_eq!(
        out.result.unwrap_err().classification.category,
        Category::ContextLengthExceeded
    );
    assert!(out.host.sent.lock().is_empty());
}

#[test]
fn a_reply_that_makes_progress_has_no_total_limit() {
    let frames: Vec<_> = (0..30).map(|_| text("a")).chain([stop("stop")]).collect();
    // 31 frames, one a minute.
    let slow = |id: &str| {
        let mut host = host(vec![sse(&frames)]);
        host.pace = 60_000;
        ask(host, &[(id, model())], |_| {})
    };
    for id in ["p", "anthropic", "github-copilot"] {
        let out = slow(id);
        assert!(out.result.is_ok(), "{id}: {:?}", out.result);
        assert_eq!(out.shown.len(), 30, "{id}");
    }
}
