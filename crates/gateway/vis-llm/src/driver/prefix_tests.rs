//! A new turn sends the bytes of the last turn again and marks what it adds.
use super::*;
use crate::Resolved;
use serde_json::json;
use vis_engine::{
    cache::{Checkpoint, Pending, Standing},
    transcript::text_message,
};
use vis_llm_providers::{
    canonical::{Message, MessageKind, Role, ToolCall},
    ports::{Abort, ByteStream, HttpResponse, PortError},
};

/// The model answers each request with a signed thought and one text.
#[derive(Default)]
struct Host(Lock<Vec<Value>>);
struct Bytes(Option<Vec<u8>>);
struct Close;

impl ClockPort for Host {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        0
    }
}
impl TimerPort for Host {
    fn sleep_ms(&self, _: u64) -> BoxFuture<'_, ()> {
        Box::pin(std::future::pending())
    }
}
impl ByteStream for Bytes {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.take().map(Ok))
    }
}
impl Abort for Close {
    fn abort(&self) {}
}
impl Credentials for Host {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("key".into()),
                ..Resolved::default()
            })
        })
    }
}
impl HttpPort for Host {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        self.0
            .lock()
            .push(serde_json::from_slice(&request.body).unwrap());
        let reply = json!({"type":"message","model":MODEL,"stop_reason":"end_turn",
            "content":[{"type":"thinking","thinking":"","signature":"signed"},
                       {"type":"text","text":"answer"}],
            "usage":{"input_tokens":9,"output_tokens":2}});
        Box::pin(async move {
            Ok(HttpResponse {
                status: 200,
                headers: Headers::from([("content-type".into(), "application/json".into())]),
                chunks: Box::pin(Bytes(Some(reply.to_string().into_bytes()))),
                abort: Box::new(Close),
            })
        })
    }
}

const MODEL: &str = "claude-opus-5-6";

struct Session {
    driver: ModelDriver,
    host: Arc<Host>,
    prior: Option<Arc<Checkpoint>>,
}

impl Session {
    fn new() -> Self {
        let host = Arc::new(Host::default());
        let config = Configured {
            providers: vec![Definition {
                id: "anthropic".into(),
                style: Some(ApiStyle::Messages),
                models: vec![Model::from_name(MODEL)],
                ..Definition::default()
            }],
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
        Self {
            driver,
            host,
            prior: None,
        }
    }

    /// Send the last step of `turn`. The turn starts after `history_end` messages.
    /// Return the messages on the wire.
    fn send(&mut self, turn: u64, messages: &[Message], history_end: usize) -> Vec<Value> {
        let request = CanonicalRequest {
            messages: messages.to_vec(),
            max_tokens: Some(4096),
            stream: true,
            ..Default::default()
        };
        let base = CanonicalRequest {
            messages: messages[..history_end].to_vec(),
            ..Default::default()
        };
        let pending = Pending {
            prior: self.prior.take(),
            turn_position: turn,
            stable_count: 1,
            history_end,
            summaries: Vec::new(),
            base: base.into(),
            standing: Standing {
                block: String::new(),
                baseline: Default::default(),
            },
        };
        let call = CallRequest {
            run: Run {
                session_id: "session".into(),
                turn_id: format!("turn-{turn}"),
                run_id: "run".into(),
            },
            iteration: 1,
            route: Some(Route {
                provider: "anthropic".into(),
                model: MODEL.into(),
            }),
            attempt: 0,
            request: request.into(),
            reasoning_default: Value::Null,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: Some(Box::new(pending)),
            history: None,
        };
        let mut cx = Context::from_waker(std::task::Waker::noop());
        let mut future = self.driver.request(call);
        let Poll::Ready(Ok(mut stream)) = Pin::new(&mut future).poll(&mut cx) else {
            panic!("expected a stream")
        };
        loop {
            match stream.as_mut().poll_frame(&mut cx) {
                // The store keeps a checkpoint only if it can write all of its parts.
                Poll::Ready(Some(ProviderFrame::Cache(checkpoint))) => {
                    let row = checkpoint.to_stored();
                    self.prior = row
                        .and_then(|row| Checkpoint::from_stored(&row))
                        .map(Arc::new);
                }
                Poll::Ready(Some(ProviderFrame::Reply(_))) => break,
                Poll::Ready(Some(ProviderFrame::Event(_))) => {}
                frame => panic!("unexpected frame: {frame:?}"),
            }
        }
        let sent = self.host.0.lock().pop().unwrap();
        sent["messages"].as_array().unwrap().clone()
    }
}

fn user(text: &str) -> Message {
    text_message(Role::User, text).with_kind(MessageKind::UserRequest)
}

/// One step of a turn: a call and its result.
fn step(turn: u64, index: u64) -> [Message; 2] {
    let id = format!("vis_t{turn}_i{index}_0");
    let call = ToolCall {
        id: id.clone(),
        name: "python".into(),
        input: json!({"code":"1"}),
    };
    let mut result = Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id,
                text: format!("result {index}"),
                is_error: false,
            }
            .into(),
        ],
    )
    .with_kind(MessageKind::ToolResult);
    result.parts.mark_result_scope(turn, index);
    [
        Message::new(Role::Assistant, vec![Content::ToolCall(call).into()]),
        result,
    ]
}

/// The places of the marked messages on the wire.
fn marked(messages: &[Value]) -> Vec<usize> {
    let is_marked = |message: &Value| {
        let mut parts = message["content"].as_array().into_iter().flatten();
        parts.any(|part| part.get("cache_control").is_some())
    };
    (0..messages.len())
        .filter(|&at| is_marked(&messages[at]))
        .collect()
}

#[test]
fn each_step_of_a_continued_turn_has_a_mark_at_its_end() {
    let mut session = Session::new();
    let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
    messages.extend(step(1, 1));
    messages.extend(step(1, 2));
    let first = session.send(1, &messages, 1);
    // The wire has the rules in a separate field.
    assert_eq!(marked(&first), [2, 3, 4]);

    messages.push(text_message(Role::Assistant, "answer"));
    let history_end = messages.len();
    messages.push(user("two"));
    let mut wire = first;
    for index in 1..=3 {
        let prior = session.prior.clone();
        let next = session.send(2, &messages, history_end);
        // The provider reads the marked end of the request before this one.
        let end = wire.len() - 1;
        assert_eq!(marked(&next).last(), Some(&(next.len() - 1)));
        assert!(marked(&next).contains(&end), "{:?}", marked(&next));
        assert!(marked(&next).len() <= 3);
        // The answer of the old turn keeps its signed thought.
        assert_eq!(next[5]["content"][0]["signature"], "signed");
        session.prior = prior;
        wire = next;
        messages.extend(step(2, index));
    }
}

#[test]
fn a_turn_after_an_image_sends_the_same_history_again() {
    let mut session = Session::new();
    let mut picture = user("one");
    picture.parts.push(
        Content::Image {
            url: "data:image/png;base64,iVBORw0KGgo=".into(),
            detail: None,
        }
        .into(),
    );
    let mut messages = vec![text_message(Role::System, "Rules."), picture];
    session.send(1, &messages, 1);
    assert!(session.prior.is_none(), "the store keeps no image");
    messages.push(text_message(Role::Assistant, "answer"));
    messages.push(user("two"));
    let next = session.send(2, &messages, 3);
    assert_eq!(next[1]["content"][0]["signature"], "signed");
}
