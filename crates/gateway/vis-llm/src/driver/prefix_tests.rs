//! A new turn sends the bytes of the last turn again and marks what it adds.
use super::*;
use crate::Resolved;
use serde_json::json;
use vis_engine::{cache::Prefix, transcript::text_message};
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
    cache: Prefix,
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
            cache: Prefix::default(),
        }
    }

    /// Send one step of `turn`. Return the messages on the wire.
    fn send(&mut self, turn: u64, messages: &[Message]) -> Vec<Value> {
        let request = CanonicalRequest {
            messages: messages.to_vec(),
            max_tokens: Some(4096),
            stream: true,
            ..Default::default()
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
            cache: Some(self.cache.clone()),
            history: None,
        };
        let mut cx = Context::from_waker(std::task::Waker::noop());
        let mut future = self.driver.request(call);
        let Poll::Ready(Ok(mut stream)) = Pin::new(&mut future).poll(&mut cx) else {
            panic!("expected a stream")
        };
        loop {
            match stream.as_mut().poll_frame(&mut cx) {
                Poll::Ready(Some(ProviderFrame::Cache(sent))) => {
                    self.cache.last = Some(Arc::new(*sent));
                }
                Poll::Ready(Some(ProviderFrame::Reply(_))) => break,
                Poll::Ready(Some(ProviderFrame::Event(_))) => {}
                frame => panic!("unexpected frame: {frame:?}"),
            }
        }
        let sent = self.host.0.lock().pop().unwrap();
        sent["messages"].as_array().unwrap().clone()
    }

    /// Save the last request in the store and read it again.
    fn end_turn(&mut self) {
        let row = json!(self.cache.last.take().unwrap().as_ref());
        self.cache.prior = Some(Arc::new(serde_json::from_value(row).unwrap()));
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
        name: "shell".into(),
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
    let mut wire = session.send(1, &messages);
    // The wire has the rules in a separate field.
    assert_eq!(marked(&wire), [2, 3, 4]);
    session.end_turn();

    messages.push(text_message(Role::Assistant, "answer"));
    messages.push(user("two"));
    for index in 1..=3 {
        let next = session.send(2, &messages);
        // The provider looks 20 blocks back from a mark. So it finds the marked end of the
        // request before this one from the mark there or after the saved answer.
        let end = wire.len() - 1;
        let is_near = |at: &usize| (end..=end + 1).contains(at);
        assert_eq!(marked(&next).last(), Some(&(next.len() - 1)));
        assert!(marked(&next).iter().any(is_near), "{:?}", marked(&next));
        assert!(marked(&next).len() <= 3);
        // The answer of the old turn keeps its signed thought.
        assert_eq!(next[5]["content"][0]["signature"], "signed");
        wire = next;
        messages.extend(step(2, index));
    }
}

#[test]
fn a_fold_far_from_the_end_has_a_mark_where_the_old_messages_end() {
    let mut session = Session::new();
    let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
    for index in 1..=30 {
        messages.extend(step(1, index));
    }
    session.send(1, &messages);
    session.end_turn();
    messages.push(text_message(Role::Assistant, "answer"));
    messages.push(user("two"));
    // Fold the third step.
    let gist = text_message(Role::User, "gist").with_kind(MessageKind::FoldSummary);
    messages.splice(6..8, [gist]);
    let next = session.send(2, &messages);
    assert_eq!(next[5]["content"], "gist");
    let marks = marked(&next);
    assert_eq!(marks[0], 4);
    assert_eq!(marks.last(), Some(&(next.len() - 1)));
    assert!(marks.len() <= 3, "{marks:?}");
}

#[test]
fn a_turn_after_an_image_sends_the_same_history_again() {
    let mut session = Session::new();
    let mut picture = user("one");
    let url = "data:image/png;base64,iVBORw0KGgo=";
    let image = Content::Image {
        url: url.into(),
        detail: None,
    };
    picture.parts.push(image.into());
    let mut messages = vec![text_message(Role::System, "Rules."), picture];
    let first = session.send(1, &messages);
    session.end_turn();
    let saved = json!(session.cache.prior.as_deref()).to_string();
    assert!(!saved.contains("iVBORw0KGgo="), "the store keeps no image");
    messages.push(text_message(Role::Assistant, "answer"));
    messages.push(user("two"));
    let next = session.send(2, &messages);
    let image = |wire: &[Value]| wire[0]["content"][1]["source"].clone();
    assert!(image(&first)["data"].is_string());
    assert_eq!(image(&next), image(&first));
    assert_eq!(next[1]["content"][0]["signature"], "signed");
}
