//! A new turn sends the bytes of the last turn again and marks what it adds.
use super::*;
use crate::Resolved;
use serde_json::json;
use std::sync::atomic::AtomicBool;
use vis_engine::{
    cache::Prefix,
    title::{ThreadSample, Titler},
    transcript::text_message,
};
use vis_llm_providers::{
    canonical::{Message, MessageKind, Role, ToolCall, ToolDefinition},
    ports::{Abort, ByteStream, Header, HttpResponse, PortError},
};

/// The model answers each request with a signed thought and one text. It answers the question
/// for the next message with a suggestion, and can add a call to it.
#[derive(Default)]
struct Host {
    bodies: Lock<Vec<Value>>,
    headers: Lock<Vec<Headers>>,
    calls: AtomicBool,
}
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
        let body: Value = serde_json::from_slice(&request.body).unwrap();
        let model = body["model"].clone();
        self.bodies.lock().push(body);
        self.headers.lock().push(request.headers);
        let is_guess = String::from_utf8_lossy(&request.body).contains(QUESTION);
        let text = if is_guess {
            r#"{"suggestion":"Go on"}"#
        } else {
            "answer"
        };
        let calls = is_guess && self.calls.load(Ordering::SeqCst);
        let reply = if request.url.ends_with("/responses") {
            let mut output = vec![
                json!({"type":"reasoning","id":"rs_1","summary":[],"encrypted_content":"signed"}),
                json!({"type":"message","id":"msg_1","role":"assistant",
                    "content":[{"type":"output_text","text":text}]}),
            ];
            if calls {
                output.push(
                    json!({"type":"function_call","id":"fc_1","call_id":"call_1",
                    "name":"shell","arguments":"{}"}),
                );
            }
            json!({"id":"resp_1","status":"completed","output":output,
                "usage":{"input_tokens":9,"output_tokens":2}})
        } else {
            let mut content = vec![
                json!({"type":"thinking","thinking":"","signature":"signed"}),
                json!({"type":"text","text":text}),
            ];
            if calls {
                content.push(json!({"type":"tool_use","id":"toolu_1","name":"shell","input":{}}));
            }
            let stop = if calls { "tool_use" } else { "end_turn" };
            json!({"type":"message","model":model,"stop_reason":stop,"content":content,
                "usage":{"input_tokens":9,"output_tokens":2}})
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status: 200,
                headers: Headers::from([(Header::ContentType, "application/json".into())]),
                chunks: Box::pin(Bytes(Some(reply.to_string().into_bytes()))),
                abort: Box::new(Close),
            })
        })
    }
}

const MODEL: &str = "claude-opus-5-6";
const QUESTION: &str = "Predict the single message";

struct Session {
    driver: ModelDriver,
    host: Arc<Host>,
    cache: Prefix,
    route: Route,
}

impl Session {
    fn new() -> Self {
        Self::on("anthropic", ApiStyle::Messages, MODEL)
    }

    fn on(provider: &str, style: ApiStyle, model: &str) -> Self {
        let host = Arc::new(Host::default());
        let config = Configured {
            providers: vec![Definition {
                id: provider.into(),
                style: Some(style),
                models: vec![Model::from_name(model)],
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
            route: Route {
                provider: provider.into(),
                model: model.into(),
            },
        }
    }

    /// One step of `turn`.
    fn call(&self, turn: u64, messages: &[Message]) -> CallRequest {
        let request = CanonicalRequest {
            messages: messages.to_vec(),
            max_tokens: Some(4096),
            stream: true,
            ..Default::default()
        };
        CallRequest {
            run: Run {
                session_id: "session".into(),
                turn_id: format!("turn-{turn}"),
                run_id: "run".into(),
            },
            iteration: 1,
            route: Some(self.route.clone()),
            attempt: 0,
            request: request.into(),
            reasoning_default: None,
            standing_context: None,
            extra_body: None,
            turn_features: None,
            cache: Some(self.cache.clone()),
            history: None,
        }
    }

    /// Send one step of `turn`. Return the messages on the wire.
    fn send(&mut self, turn: u64, messages: &[Message]) -> Vec<Value> {
        let call = self.call(turn, messages);
        self.post(call);
        let sent = self.host.bodies.lock().pop().unwrap();
        sent["messages"].as_array().unwrap().clone()
    }

    fn post(&mut self, call: CallRequest) -> FinalResponse {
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
                Poll::Ready(Some(ProviderFrame::Reply(reply))) => return *reply,
                Poll::Ready(Some(ProviderFrame::Event(_))) => {}
                frame => panic!("unexpected frame: {frame:?}"),
            }
        }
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

/// The cache of Anthropic. A mark saves the start of the request up to it. The next request
/// finds only a saved start that ends at most 20 blocks before one of its marks.
#[derive(Default)]
struct Anthropic(Vec<Vec<String>>);

impl Anthropic {
    /// The number of blocks that come from the cache.
    fn read(&mut self, wire: &[Value]) -> usize {
        let blocks = wire.iter().flat_map(|message| match &message["content"] {
            Value::Array(blocks) => blocks.clone(),
            text => vec![json!({"type":"text","text":text})],
        });
        let (mut units, mut marks) = (Vec::new(), Vec::new());
        for mut block in blocks {
            let fields = block.as_object_mut().unwrap();
            let is_marked = fields.remove("cache_control").is_some();
            units.push(block.to_string());
            marks.extend(is_marked.then_some(units.len()));
        }
        // The rules have one of the four marks.
        assert!(marks.len() <= 3, "{marks:?}");
        let near = marks.iter().flat_map(|&at| at.saturating_sub(19)..=at);
        let found = near.filter(|&end| self.0.iter().any(|old| old == &units[..end]));
        let read = found.max().unwrap_or(0);
        self.0
            .extend(marks.iter().map(|&end| units[..end].to_vec()));
        read
    }
}

/// After a pause the provider saves the whole conversation again. The folds after it must not
/// pay for all of it one more time.
#[test]
fn a_fold_after_a_full_write_reads_most_of_the_old_messages() {
    let gist = || text_message(Role::User, "gist").with_kind(MessageKind::FoldSummary);
    for at in [20, 45, 60, 77] {
        let (mut session, mut provider) = (Session::new(), Anthropic::default());
        let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
        messages.extend((1..=40).flat_map(|index| step(1, index)));
        assert_eq!(provider.read(&session.send(1, &messages)), 0);
        session.end_turn();
        messages.push(text_message(Role::Assistant, "answer"));
        messages.push(user("two"));
        for index in 1..=4 {
            messages.extend(step(2, index));
            provider.read(&session.send(2, &messages));
        }
        messages.splice(at..at + 2, [gist()]);
        for (index, start) in [(5, at), (6, messages.len() - 2), (7, messages.len())] {
            messages.extend(step(2, index));
            if index > 5 {
                messages.splice(start..start + 2, [gist()]);
            }
            let read = provider.read(&session.send(2, &messages));
            // The rules are not in these blocks.
            let (kept, all) = (start - 1, messages.len() - 1);
            assert!(
                (kept - read) * 3 <= all,
                "fold {at}, step {index}: {read} of {kept} old blocks came from the cache"
            );
        }
    }
}

/// The status line before a step goes away with the step. So the start that the provider
/// saves must end before that line.
#[test]
fn a_fold_of_a_step_reads_everything_before_the_step() {
    let (mut session, mut provider) = (Session::new(), Anthropic::default());
    let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
    for index in 1..=8 {
        let mut line = text_message(Role::User, "ctx 9k/250k tok");
        line.parts.mark_context(index);
        messages.push(line);
        provider.read(&session.send(1, &messages));
        messages.extend(step(1, index));
    }
    // The line, the call and the result of the last step.
    let start = messages.len() - 3;
    messages.truncate(start);
    messages.push(text_message(Role::User, "gist").with_kind(MessageKind::FoldSummary));
    // The rules are not in these blocks.
    assert_eq!(provider.read(&session.send(1, &messages)), start - 1);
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

/// Guess the next message of the user after this call.
fn suggest(session: &Session, call: &CallRequest, reply: &FinalResponse) -> Option<String> {
    let titler = Titler {
        provider: Arc::new(session.driver.clone()),
        fleet: Vec::new(),
    };
    let sample = ThreadSample::from_reply(call, reply).unwrap();
    let mut cx = Context::from_waker(std::task::Waker::noop());
    match std::pin::pin!(sample.next_prompt(&titler, "turn")).poll(&mut cx) {
        Poll::Ready(text) => text,
        Poll::Pending => panic!("expected an answer"),
    }
}

/// The places on the wire where the request asks for a cache entry.
fn marks(items: &[Value]) -> Vec<usize> {
    let is_marked = |item: &Value| {
        let text = item.to_string();
        text.contains("cache_control") || text.contains("prompt_cache_breakpoint")
    };
    (0..items.len())
        .filter(|&at| is_marked(&items[at]))
        .collect()
}

/// The provider has the last request in its cache. A suggestion that changes one byte before
/// its end pays for the whole conversation again.
#[test]
fn a_suggestion_is_the_last_request_with_the_answer_and_a_question() {
    let places = [
        ("anthropic", ApiStyle::Messages, MODEL),
        ("openai", ApiStyle::Responses, "gpt-6.3-astra"),
        ("openai-codex", ApiStyle::Responses, "gpt-6.3-astra"),
    ];
    for (provider, style, model) in places {
        let mut session = Session::on(provider, style, model);
        let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
        for turn in 1..=3 {
            // The last turn has no tool step.
            let steps = if turn == 3 { 0 } else { 2 };
            messages.extend((1..=steps).flat_map(|index| step(turn, index)));
            let mut call = session.call(turn, &messages);
            call.reasoning_default = Some("high".into());
            call.standing_context = Some("The project is in /work.".into());
            let request = call.request_mut();
            request.cache_key = Some("vis-ws-root".into());
            request.tools = vec![ToolDefinition {
                name: "shell".into(),
                description: Some("Run code.".into()),
                schema: json!({"type":"object","properties":{"code":{"type":"string"}},
                    "required":["code"],"additionalProperties":false}),
            }]
            .into();
            let reply = session.post(call.clone());
            assert_eq!(suggest(&session, &call, &reply).as_deref(), Some("Go on"));

            let mut bodies = std::mem::take(&mut *session.host.bodies.lock());
            let headers = std::mem::take(&mut *session.host.headers.lock());
            let field = if style == ApiStyle::Messages {
                "messages"
            } else {
                "input"
            };
            let [last, guess] = [0, 1].map(|at| bodies[at][field].take());
            let place = format!("{provider} turn {turn}");
            assert_eq!(bodies[1], bodies[0], "{place}: tools, rules or effort");
            assert_eq!(
                headers[1].get(Header::SessionId),
                headers[0].get(Header::SessionId)
            );
            // Codex finds its cache by this header.
            let has_id = headers[0].has(Header::SessionId);
            assert_eq!(has_id, provider == "openai-codex");
            let (last, guess) = (last.as_array().unwrap(), guess.as_array().unwrap());
            // Codex takes no marks.
            assert_eq!(marks(last).is_empty(), provider == "openai-codex");
            assert_eq!(guess[..last.len()], last[..], "{place}");
            let added = &guess[last.len()..];
            assert!(marks(added).is_empty(), "{place}: nobody reads the end");
            let text = json!(added).to_string();
            assert!(text.contains("signed"), "{place}: the thought is gone");
            assert!(text.contains("answer") && text.contains(QUESTION));

            // The next turn does not know about the suggestion.
            session.end_turn();
            messages.push(text_message(Role::Assistant, "answer"));
            messages.push(user("next"));
        }
    }
}

/// The lifetime of each mark on the wire, in the order of the request.
fn lifetimes(body: &Value) -> Vec<String> {
    let rows = |key: &str| body[key].as_array().cloned().unwrap_or_default();
    let messages = rows("messages").into_iter();
    let blocks = messages.flat_map(|m| m["content"].as_array().cloned().unwrap_or_default());
    let all = rows("tools")
        .into_iter()
        .chain(rows("system"))
        .chain(blocks);
    all.filter_map(|block| {
        let mark = block.get("cache_control")?;
        Some(mark["ttl"].as_str().unwrap_or("5m").to_owned())
    })
    .collect()
}

/// A prefix with short marks needs a refresh. Two lifetimes in one session would write the
/// whole prefix again and again.
#[test]
fn a_turn_and_its_suggestion_have_the_lifetime_that_a_refresh_can_keep() {
    let budget = json!({"type":"enabled","budget_tokens":2048});
    let places = [
        ("anthropic", MODEL, None, None, "5m"),
        // These run on a server thread, or cannot answer with one token.
        ("anthropic", MODEL, Some(false), None, "1h"),
        ("anthropic", "claude-haiku-5-5", None, None, "1h"),
        ("anthropic", MODEL, None, Some(budget), "1h"),
        ("anthropic-coding-plan", MODEL, None, None, "1h"),
    ];
    for (provider, model, fallback, thinking, ttl) in places {
        let mut session = Session::on(provider, ApiStyle::Messages, model);
        let mut messages = vec![text_message(Role::System, "Rules."), user("one")];
        for turn in 1..=3 {
            messages.extend(step(turn, 1));
            let mut call = session.call(turn, &messages);
            call.request_mut().cache_key = Some("vis-ws-root".into());
            let features = call.turn_features.get_or_insert_default();
            features.refusal_fallback = fallback;
            let thinking = thinking.clone().map(|value| ("thinking".into(), value));
            call.extra_body = thinking.map(|field| serde_json::Map::from_iter([field]));
            let reply = session.post(call.clone());
            suggest(&session, &call, &reply);
            for body in std::mem::take(&mut *session.host.bodies.lock()) {
                let marks = lifetimes(&body);
                let place = format!("{provider} {model} turn {turn}: {marks:?}");
                assert!(!marks.is_empty(), "{place}");
                assert!(marks.iter().all(|mark| mark == ttl), "{place}");
            }
            session.end_turn();
            messages.push(text_message(Role::Assistant, "answer"));
            messages.push(user("next"));
        }
    }
}

#[test]
fn a_compatible_server_gets_no_mark_of_the_conversation() {
    let mut session = Session::on("zai", ApiStyle::Messages, "glm-5");
    let mut call = session.call(1, &[text_message(Role::System, "Rules."), user("one")]);
    call.request_mut().cache_key = Some("vis-ws-root".into());
    session.post(call);
    assert!(lifetimes(&session.host.bodies.lock()[0]).is_empty());
}

#[test]
fn the_thinking_level_of_a_turn_goes_to_the_provider() {
    use vis_contract::turns::ReasoningEffort::{High, Minimal};
    let mut session = Session::new();
    for (level, effort, sent) in [
        (None, None, None),
        (Some("deep"), None, Some("max")),
        (Some("deep"), Some(High), Some("high")),
        (None, Some(Minimal), Some("low")),
    ] {
        let mut call = session.call(1, &[user("one")]);
        call.reasoning_default = level.map(str::to_owned);
        call.turn_features.get_or_insert_default().reasoning_effort = effort;
        session.post(call);
        let body = session.host.bodies.lock().pop().unwrap();
        let config = body.get("output_config").map(|config| &config["effort"]);
        assert_eq!(
            config,
            sent.map(Value::from).as_ref(),
            "{level:?} {effort:?}"
        );
    }
}

/// The request has the tools of the turn, so the model can answer with a call. Vis never runs it.
#[test]
fn a_suggestion_that_calls_a_tool_is_dropped() {
    let mut session = Session::new();
    let call = session.call(1, &[user("one")]);
    let reply = session.post(call.clone());
    session.host.calls.store(true, Ordering::SeqCst);
    assert_eq!(suggest(&session, &call, &reply), None);
}
