//! Each request starts with the bytes of the request before it, so the provider reads them
//! from its cache. The gateway, the store and the model driver are real. The provider is a
//! model of the prompt cache of Anthropic (marks) and of OpenAI (the longest equal start).
use super::*;
use std::sync::atomic::{AtomicI64, AtomicU64, Ordering};
use vis_contract::steps::{FaultDetail, SourceSpan};
use vis_llm::{Configured, CredentialError, Credentials, Definition, ModelDriver, Resolved};
use vis_llm_providers::ports::{
    Abort, ByteStream, ClockPort, Header, Headers, HttpPort, HttpRequest, HttpResponse, PortError,
    TimerPort,
};

/// What the model does next.
enum Next {
    Call(String),
    Text(&'static str),
    TooLong,
    Broken,
    Never,
}

/// One request as the cache sees it.
#[derive(Clone, Debug)]
struct Seen {
    units: Vec<String>,
    marks: Vec<usize>,
    /// The units that came from the cache.
    read: usize,
    is_summary: bool,
    is_refused: bool,
    /// The folds, summaries and new rules of the session until now.
    edits: Vec<String>,
    /// The goal that is open now.
    aim: Option<String>,
}

#[derive(Default)]
struct Vendor {
    next: Lock<VecDeque<Next>>,
    seen: Lock<Vec<Seen>>,
    /// The starts that the cache holds.
    kept: Lock<Vec<Vec<String>>>,
    edits: Lock<Vec<String>>,
    aim: Lock<Option<String>>,
    /// The text of AGENTS.md.
    guide: Lock<String>,
    now: AtomicU64,
    calls: AtomicU64,
    /// How far the wall clock of the driver is behind the real one.
    behind_ms: AtomicI64,
}

/// The body, and if the provider goes silent after it.
struct Chunks(Option<Vec<u8>>, bool);
impl ByteStream for Chunks {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        match self.0.take() {
            None if self.1 => Poll::Pending,
            bytes => Poll::Ready(bytes.map(Ok)),
        }
    }
}
struct NoAbort;
impl Abort for NoAbort {
    fn abort(&self) {}
}

/// Anthropic: tools, system, then each content block. A mark ends a cached start.
fn messages_units(body: &Value) -> (Vec<String>, Vec<usize>) {
    let mut units = vec![json!([body["model"], body["tools"], body["tool_choice"]]).to_string()];
    let mut marks = Vec::new();
    let mut add = |role: &str, block: &Value, units: &mut Vec<String>| {
        let mut block = block.clone();
        let is_marked = block
            .as_object_mut()
            .is_some_and(|b| b.remove("cache_control").is_some());
        units.push(format!("{role} {block}"));
        if is_marked {
            marks.push(units.len());
        }
    };
    let text = |v: &Value| match v {
        Value::String(text) => vec![json!({"type":"text","text":text})],
        Value::Array(blocks) => blocks.clone(),
        _ => Vec::new(),
    };
    for block in text(&body["system"]) {
        add("system", &block, &mut units);
    }
    // Another thinking mode drops the cached messages, not the cached rules.
    units.push(json!(["thinking", body["thinking"], body["output_config"]]).to_string());
    for message in body["messages"].as_array().into_iter().flatten() {
        for block in text(&message["content"]) {
            add(message["role"].as_str().unwrap(), &block, &mut units);
        }
    }
    (units, marks)
}

fn items_units(body: &Value) -> Vec<String> {
    let mut units = vec![
        json!([body["model"], body["tools"], body["prompt_cache_key"]]).to_string(),
        body["instructions"].to_string(),
    ];
    let items = body["input"].as_array().or(body["messages"].as_array());
    units.extend(items.into_iter().flatten().map(|item| {
        let mut text = item.to_string();
        text = text.replace(r#","prompt_cache_breakpoint":{"mode":"explicit"}"#, "");
        text
    }));
    units
}

fn tokens(units: &[String]) -> u64 {
    units.iter().map(|u| u.len() as u64 / 4 + 1).sum()
}

impl Vendor {
    fn see(&self, url: &str, body: &Value) -> Seen {
        let mut kept = self.kept.lock();
        let is_messages = url.ends_with("/messages");
        let (units, marks) = if is_messages {
            messages_units(body)
        } else {
            (items_units(body), Vec::new())
        };
        let read = if is_messages {
            assert!(marks.len() <= 4, "Anthropic refuses more than four marks");
            // A mark finds a start that ends at most 20 blocks before it.
            marks
                .iter()
                .flat_map(|&mark| mark.saturating_sub(20)..=mark)
                .filter(|&end| kept.iter().any(|old| old == &units[..end]))
                .max()
                .unwrap_or(0)
        } else {
            let equal =
                |old: &Vec<String>| old.iter().zip(&units).take_while(|(a, b)| a == b).count();
            kept.iter().map(equal).max().unwrap_or(0)
        };
        let is_summary = body["tools"].as_array().is_none_or(Vec::is_empty);
        let next = self.next.lock();
        let is_refused = !is_summary && matches!(next.front(), Some(Next::TooLong | Next::Broken));
        if is_refused {
            // The provider read nothing.
        } else if is_messages {
            kept.extend(marks.iter().map(|&end| units[..end].to_vec()));
        } else {
            kept.push(units.clone());
        }
        let mut edits = self.edits.lock();
        if is_summary {
            edits.push(SUMMARY.into());
        }
        Seen {
            units,
            marks,
            read,
            is_summary,
            is_refused,
            edits: edits.clone(),
            aim: self.aim.lock().clone(),
        }
    }

    fn answer(&self, url: &str, seen: &Seen) -> (u16, &'static str, String) {
        let next = if seen.is_summary {
            Some(Next::Text("Summary of the old work."))
        } else {
            let mut next = self.next.lock();
            // An open goal asks again after an answer. The model then waits for the user.
            let is_asked = |unit: &String| unit.contains("<goal_continuation>");
            if next.is_empty() && seen.units.iter().rev().take(3).any(is_asked) {
                next.extend([Next::Call("blocked".into()), Next::Text("I need help.")]);
            }
            next.pop_front()
        };
        let n = self.calls.fetch_add(1, Ordering::SeqCst);
        let (all, read) = (tokens(&seen.units), tokens(&seen.units[..seen.read]));
        let is_messages = url.ends_with("/messages");
        let block = match next {
            Some(Next::TooLong) => {
                let error = if is_messages {
                    json!({"type":"error","error":{"type":"invalid_request_error","message":"prompt is too long: 210000 tokens > 200000 maximum"}})
                } else {
                    json!({"error":{"code":"context_length_exceeded","message":"Your input exceeds the context window of this model."}})
                };
                return (400, "application/json", error.to_string());
            }
            None | Some(Next::Broken) => {
                return (
                    400,
                    "application/json",
                    json!({"error":{"type":"invalid_request_error","message":"bad request"}})
                        .to_string(),
                );
            }
            Some(Next::Never) => {
                let text = self.reply(is_messages, n, None, "", all, read);
                let first = text.split_inclusive("\n\n").next().unwrap();
                return (200, "text/event-stream", first.into());
            }
            Some(Next::Call(code)) => Some(code),
            Some(Next::Text(text)) => {
                return (
                    200,
                    "text/event-stream",
                    self.reply(is_messages, n, None, text, all, read),
                );
            }
        };
        (
            200,
            "text/event-stream",
            self.reply(is_messages, n, block.as_deref(), "", all, read),
        )
    }

    fn reply(
        &self,
        is_messages: bool,
        n: u64,
        call: Option<&str>,
        text: &str,
        all: u64,
        read: u64,
    ) -> String {
        let frame = |event: &Value| {
            format!(
                "event: {}\ndata: {event}\n\n",
                event["type"].as_str().unwrap()
            )
        };
        let mut out = String::new();
        if is_messages {
            let mut push = |event: Value| out.push_str(&frame(&event));
            push(
                json!({"type":"message_start","message":{"id":format!("msg_{n}"),"model":CLAUDE,"usage":{"input_tokens":all - read,"cache_read_input_tokens":read,"cache_creation_input_tokens":0,"output_tokens":1}}}),
            );
            push(
                json!({"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"","signature":""}}),
            );
            push(
                json!({"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":format!("signed{n}")}}),
            );
            push(json!({"type":"content_block_stop","index":0}));
            if let Some(code) = call {
                push(
                    json!({"type":"content_block_start","index":1,"content_block":{"type":"tool_use","id":format!("toolu_{n}"),"name":TOOL,"input":{}}}),
                );
                push(
                    json!({"type":"content_block_delta","index":1,"delta":{"type":"input_json_delta","partial_json":json!({"code":code}).to_string()}}),
                );
            } else {
                push(
                    json!({"type":"content_block_start","index":1,"content_block":{"type":"text","text":""}}),
                );
                push(
                    json!({"type":"content_block_delta","index":1,"delta":{"type":"text_delta","text":text}}),
                );
            }
            push(json!({"type":"content_block_stop","index":1}));
            push(
                json!({"type":"message_delta","delta":{"stop_reason":if call.is_some() {"tool_use"} else {"end_turn"}},"usage":{"output_tokens":9}}),
            );
            push(json!({"type":"message_stop"}));
            return out;
        }
        let thought = json!({"type":"reasoning","id":format!("rs_{n}"),"summary":[],"encrypted_content":format!("secret{n}")});
        let item = match call {
            Some(code) => {
                json!({"type":"function_call","id":format!("fc_{n}"),"call_id":format!("call_{n}"),"name":TOOL,"arguments":json!({"code":code}).to_string()})
            }
            None => {
                json!({"type":"message","id":format!("msg_{n}"),"role":"assistant","content":[{"type":"output_text","text":text}]})
            }
        };
        for (at, item) in [&thought, &item].into_iter().enumerate() {
            out.push_str(&frame(
                &json!({"type":"response.output_item.added","output_index":at,"item":item}),
            ));
            out.push_str(&frame(
                &json!({"type":"response.output_item.done","output_index":at,"item":item}),
            ));
        }
        out.push_str(&frame(&json!({"type":"response.completed","response":{"id":format!("resp_{n}"),"status":"completed","output":[thought,item],
            "usage":{"input_tokens":all,"input_tokens_details":{"cached_tokens":read},"output_tokens":9}}})));
        out
    }
}

impl HttpPort for Vendor {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        if request.body.is_empty() {
            return Box::pin(async { Err(PortError::Transport) });
        }
        let packed = request.headers.has(Header::ContentEncoding);
        let bytes = if packed {
            vis_codec::compression::decompress(&request.body, 1 << 24).unwrap()
        } else {
            request.body
        };
        let body: Value = serde_json::from_slice(&bytes).unwrap();
        let seen = self.see(&request.url, &body);
        let is_silent = matches!(self.next.lock().front(), Some(Next::Never)) && !seen.is_summary;
        let (status, kind, body) = self.answer(&request.url, &seen);
        self.seen.lock().push(seen);
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers: Headers::from([(Header::ContentType, kind.into())]),
                chunks: Box::pin(Chunks(Some(body.into_bytes()), is_silent)),
                abort: Box::new(NoAbort),
            })
        })
    }
}
impl ClockPort for Vendor {
    fn wall_ms(&self) -> i64 {
        // The store compares the age of a checkpoint with the real clock.
        let now = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH);
        i64::try_from(now.unwrap().as_millis()).unwrap() - self.behind_ms.load(Ordering::SeqCst)
    }
    fn monotonic_ms(&self) -> u64 {
        self.now.fetch_add(1, Ordering::SeqCst)
    }
}
impl TimerPort for Vendor {
    fn sleep_ms(&self, _: u64) -> BoxFuture<'_, ()> {
        Box::pin(std::future::pending())
    }
}
impl Credentials for Vendor {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("key".into()),
                account: Some("account".into()),
                ..Resolved::default()
            })
        })
    }
}

/// The speech engine: it knows the words of each recording.
struct Words;
impl Inference for Words {
    fn speech_catalog(&self, _: SpeechDirection) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async {
            Ok(SpeechCatalog {
                selected: Some("local".into()),
                ..Default::default()
            })
        })
    }
    fn submit(&self, _: SpeechBatch) -> ApiFuture<'_, SpeechJob> {
        let job = json!({"id":"job","is_done":true,"text":"recorded words"});
        Box::pin(async { Ok(serde_json::from_value(job).unwrap()) })
    }
}

/// With this limit the third turn gets full after its first request.
const FULL_IN_NEXT_TURN: u64 = 2_720;
const SUMMARY: &str = "summary";
const WARNINGS: [&str; 3] = ["FOLD SOON: ", "FOLD NOW: ", "ACTION REQUIRED: "];
const RULES: &str = "rules";
const CHANGES: &str = "<instruction-changes>";
/// The voice rules are the longest change of the rules in these sessions.
const LONG_TALK: u64 = 1_000;
const AIM: &str = "Keep the wire stable";

/// A tool that waits until the test sent a message.
#[derive(Default)]
struct Gate {
    is_open: Notify,
    started: AtomicBool,
}

/// The tool of the session. `fold:` folds as the runtime does, `image` makes a picture,
/// `wait` waits for the gate, `goal` completes the goal and `blocked` leaves it open.
struct Work {
    turns: NativeTurns,
    folds: Arc<vis_engine::fold::Ledger>,
    vendor: Arc<Vendor>,
    gate: Arc<Gate>,
}

impl Work {
    async fn fold(&self, call: Invocation, scope: &str) -> String {
        let (store, key) = (self.turns.0.store.clone(), json!(scope));
        let run = Arc::unwrap_or_clone(call.run);
        let saved = crate::store::folds::publication(&self.folds)
            .await
            .publish(None, async move {
                store
                    .fold_session(run, call.iteration, key, Some(json!("Gist.")))
                    .await
                    .unwrap()
            })
            .await
            .unwrap();
        match saved {
            Ok(text) => {
                let end = if scope.contains('/') { "\\n" } else { "/" };
                self.vendor.edits.lock().push(format!("# {scope}{end}"));
                text
            }
            Err(error) => error.message,
        }
    }

    /// Attach a picture as the runtime does.
    fn plot(store: &Arc<NativeStore>, call: &Invocation) {
        use crate::store::guest_files::{Active, GuestFiles};
        use vis_tools::{AttachmentData, AttachmentDraft, Attachments as _, Caller};
        let active = Active::default();
        let _running = active.begin(call);
        let files = GuestFiles {
            store: NativeStore::clone(store),
            active: active.clone(),
        };
        let caller = Caller {
            session: call.run.session_id.clone(),
            namespace: vis_contract::worker::Namespace("plot".into()),
            call: Some(vis_tools::CallId("plot".into())),
        };
        let draft = AttachmentDraft {
            filename: "plot.png".into(),
            kind: "image".into(),
            media_type: "image/png".into(),
            label: None,
            audience: vis_contract::turns::AttachmentAudience::Both,
            data: AttachmentData::Bytes(vis_contract::base64::base64_decode(PNG).unwrap()),
        };
        files.record(&caller, draft).unwrap();
    }
}

impl Tools for Work {
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async move {
            let source = call.source.clone();
            let mut text = format!("output of {source} {}", "word ".repeat(120));
            let fault = source.find("fault").map(|at| FaultDetail {
                span: Some(SourceSpan {
                    start: at as u64,
                    end: source.len() as u64,
                }),
                outside: None,
            });
            match source.as_str() {
                "image" => {
                    let store = self.turns.0.store.clone();
                    tokio::task::spawn_blocking(move || Self::plot(&store, &call))
                        .await
                        .unwrap();
                }
                "wait" => {
                    self.gate.started.store(true, Ordering::SeqCst);
                    self.gate.is_open.notified().await;
                }
                "goal" => {
                    let (sid, turn) = (call.run.session_id.clone(), call.run.turn_id.clone());
                    goals::update(&self.turns, sid, turn, GoalEnd::Complete)
                        .await
                        .unwrap();
                    self.vendor.aim.take();
                }
                "blocked" => {
                    let (sid, turn) = (call.run.session_id.clone(), call.run.turn_id.clone());
                    goals::update(&self.turns, sid, turn, GoalEnd::Blocked)
                        .await
                        .unwrap();
                }
                _ => {
                    if let Some(scope) = source.strip_prefix("fold:") {
                        text = self.fold(call, scope).await;
                    }
                }
            }
            ToolResult {
                stdout: Some(text),
                error: fault.as_ref().map(|_| "Error: bad".into()),
                result_detail: fault,
                ..ToolResult::default()
            }
        })
    }
}

const PNG: &str =
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAusB9Y9kiZsAAAAASUVORK5CYII=";
const CLAUDE: &str = "claude-opus-5-6";

/// The turns of the running gateway, for its tools. They hold the store open.
type Turns = Arc<Lock<Option<NativeTurns>>>;

struct Real {
    driver: Arc<ModelDriver>,
    route: Arc<Lock<Route>>,
    limit: Arc<AtomicU64>,
    turns: Turns,
    vendor: Arc<Vendor>,
    gate: Arc<Gate>,
}
impl Factories for Real {
    fn attach(&self, _: &Arc<Gateway>) {}
    fn input_limit(&self, _: &Route, _: &CallRequest) -> Option<i64> {
        i64::try_from(self.limit.load(Ordering::SeqCst)).ok()
    }
    fn build<'a>(
        &'a self,
        _: &'a SessionFacts,
        _: &'a Turn,
        _: CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        Box::pin(async move {
            let folds: Arc<vis_engine::fold::Ledger> = Arc::default();
            let turns = self.turns.lock().clone().unwrap();
            let route = self.route.lock().clone();
            let selected = (self.driver.clone(), route.clone());
            Ok(Execution {
                extension_command: None,
                accepts_audio: Box::new(move |mime| selected.0.accepts_audio(&selected.1, mime)),
                provider: self.driver.clone(),
                tools: Arc::new(Work {
                    turns,
                    folds: folds.clone(),
                    vendor: self.vendor.clone(),
                    gate: self.gate.clone(),
                }),
                request: CanonicalRequest {
                    stream: true,
                    tools: vec![canonical::ToolDefinition {
                        name: TOOL.into(),
                        description: Some("Run code.".into()),
                        schema: json!({"type":"object","properties":{"code":{"type":"string"}},
                            "required":["code"],"additionalProperties":false}),
                    }]
                    .into(),
                    ..Default::default()
                },
                route: Some(route),
                source_key: "code".into(),
                language: None,
                runtime_prompt: Some(RuntimePrompt {
                    runtime: Runtime {
                        tool_name: TOOL.into(),
                        presentation: prompt::Presentation {
                            fold_call: Some("session.fold({scope})".into()),
                            ..Default::default()
                        },
                        ..Default::default()
                    },
                    input: prompt::PromptInput {
                        agent_name: "Vis".into(),
                        standing_context: Some("The project is in /work.".into()),
                        guidance: vec![prompt::Guidance {
                            scope: prompt::GuidanceScope::Project,
                            name: "AGENTS.md".into(),
                            path: "/work/AGENTS.md".into(),
                            body: format!("Use short words.{}", *self.vendor.guide.lock()),
                        }],
                        ..Default::default()
                    },
                    live: Arc::default(),
                    audit: Arc::default(),
                    folds,
                }),
            })
        })
    }
}

/// One thing that happens in a session.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Act {
    Text,
    Steps,
    /// The user sends a picture.
    Picture,
    /// A tool makes a picture.
    Plot,
    /// A call prints, then fails at one line of its code.
    Fault,
    /// The speech engine writes the words of a recording for a model that does not hear.
    Recording,
    Files,
    /// The user sends a message into the running turn.
    Steer,
    SteerFiles,
    FoldNew,
    FoldFirst,
    FoldMiddle,
    /// The context is nearly full, so Vis writes a summary.
    Full,
    /// The provider refuses the request as too long, so Vis writes a summary.
    TooLong,
    Stop,
    StopFirst,
    Fail,
    Command,
    Restart,
    Voice,
    /// A message from Council starts a turn of a subagent.
    Ping,
    Goal,
    /// The request starts with a path. It is not a command.
    Path,
    /// More pictures than one request keeps, after a few of these.
    Album,
    /// One turn with the other model.
    Switch,
    /// A goal that stays open after the turn.
    Aim,
    /// The user drops the goal.
    Drop,
    /// Fold all of the oldest turn that no fold hides.
    FoldTurn,
    /// The user edits AGENTS.md before the turn.
    Rules,
}
const ACTS: [Act; 29] = [
    Act::Text,
    Act::Steps,
    Act::Picture,
    Act::Plot,
    Act::Fault,
    Act::Recording,
    Act::Files,
    Act::Steer,
    Act::SteerFiles,
    Act::FoldNew,
    Act::FoldFirst,
    Act::FoldMiddle,
    Act::Full,
    Act::TooLong,
    Act::Stop,
    Act::StopFirst,
    Act::Fail,
    Act::Command,
    Act::Restart,
    Act::Voice,
    Act::Ping,
    Act::Goal,
    Act::Path,
    Act::Album,
    Act::Switch,
    Act::Aim,
    Act::Drop,
    Act::FoldTurn,
    Act::Rules,
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    Web,
    Api,
    Subagent,
}

/// What a scenario runs on.
#[derive(Clone, Copy, Debug)]
struct Place {
    provider: &'static str,
    model: &'static str,
    kind: Kind,
}

impl Place {
    fn route(&self) -> Route {
        Route {
            provider: self.provider.into(),
            model: self.model.into(),
        }
    }

    fn other_model(self) -> Self {
        let (provider, model) = if self.model == CLAUDE {
            (OPENAI, CODEX)
        } else {
            (ANTHROPIC, CLAUDE)
        };
        Self {
            provider,
            model,
            ..self
        }
    }
}
const CODEX: &str = "gpt-6.3-astra";
const ANTHROPIC: &str = "anthropic-coding-plan";
const OPENAI: &str = "openai-codex";
/// The API key of Anthropic. Its marks live only 5 minutes.
const API_KEY: &str = "anthropic";

struct World {
    home: Home,
    place: Place,
    route: Arc<Lock<Route>>,
    /// Forget the last request after each turn. Then each turn sends the saved history.
    is_forgetful: bool,
    vendor: Arc<Vendor>,
    limit: Arc<AtomicU64>,
    gate: Arc<Gate>,
    h: Option<Harness>,
    tools: Turns,
    sid: String,
    leader: Option<(String, String)>,
    turns: u64,
    is_voice: bool,
    /// Only its leader can start a subagent that was stopped.
    is_stopped: bool,
    /// The steps that no fold hides.
    steps: Vec<String>,
}

impl World {
    async fn new(place: Place, is_forgetful: bool) -> Self {
        let mut world = Self {
            home: Home::new(),
            route: Arc::new(Lock::new(place.route())),
            place,
            is_forgetful,
            vendor: Arc::default(),
            limit: Arc::new(AtomicU64::new(1_000_000)),
            gate: Arc::default(),
            h: None,
            tools: Arc::default(),
            sid: String::new(),
            leader: None,
            turns: 0,
            is_voice: false,
            is_stopped: false,
            steps: Vec::new(),
        };
        world.start().await;
        world.open().await;
        world
    }

    async fn start(&mut self) {
        use vis_llm_providers::presets::ApiStyle;
        let definition = |id: &str, style, model| Definition {
            id: id.into(),
            style: Some(style),
            models: vec![vis_llm_providers::catalog::Model::from_name(model)],
            ..Definition::default()
        };
        let config = Configured {
            providers: vec![
                definition(ANTHROPIC, ApiStyle::Messages, CLAUDE),
                definition(API_KEY, ApiStyle::Messages, CLAUDE),
                definition(OPENAI, ApiStyle::Responses, CODEX),
            ],
            ..Configured::default()
        };
        let v = &self.vendor;
        let driver =
            ModelDriver::builder(config, v.clone(), v.clone(), v.clone(), v.clone()).build();
        let real = Arc::new(Real {
            driver: Arc::new(driver),
            route: self.route.clone(),
            limit: self.limit.clone(),
            turns: self.tools.clone(),
            vendor: v.clone(),
            gate: self.gate.clone(),
        });
        let inference: Arc<dyn Inference> = Arc::new(Words);
        let h = Harness::boot(&self.home, real.clone(), Some(inference), "{}", |_| {
            (Arc::new(TestRouting), Services::default().providers)
        })
        .await;
        *self.tools.lock() = Some(h.turns.clone());
        self.h = Some(h);
    }

    /// Start the session. The leader of a subagent stays in a running turn.
    async fn open(&mut self) {
        let channel = if self.place.kind == Kind::Web {
            "web"
        } else {
            "api"
        };
        let h = self.h();
        let body = json!({"root":h.root,"title":"Cache","channel":channel});
        let (code, session) = h.call("POST", "/v1/sessions", body).await;
        assert_eq!(code, 201, "{session}");
        self.sid = session["id"].as_str().unwrap().into();
        if self.place.kind == Kind::Subagent {
            let leader = self.sid.clone();
            let parent =
                vis_codec::json::to_string(&DelegationCheckpoint::from_messages(&[])).unwrap();
            self.sid = child_of(self.h(), &leader, parent).await;
            self.lead(leader).await;
        }
    }

    async fn lead(&mut self, leader: String) {
        self.plan([Next::Never]);
        let turn = self.h().submit(&leader, json!({"request":"Lead."})).await;
        self.until_sent().await;
        self.vendor.seen.lock().clear();
        self.leader = Some((leader, turn["turn_id"].as_str().unwrap().into()));
    }

    fn h(&self) -> &Harness {
        self.h.as_ref().unwrap()
    }

    /// The leader stops first. Its hanging request would hold the gateway.
    async fn close(&mut self) {
        if let Some((leader, turn)) = self.leader.take() {
            self.cancel(&leader, &turn).await;
            self.settle(&leader, &turn, "cancelled").await;
        }
        self.tools.take();
        self.h.take().unwrap().stop().await;
    }

    fn plan(&self, next: impl IntoIterator<Item = Next>) {
        self.vendor.next.lock().extend(next);
    }

    async fn until_sent(&self) {
        let next = &self.vendor.next;
        self.h().until(async || next.lock().is_empty()).await;
        tokio::time::sleep(Duration::from_millis(3)).await;
    }

    /// Pause or clear the goal, as Companion does.
    async fn control(&self, action: &str) -> (u16, Value) {
        let path = format!("/v1/sessions/{}/goal", self.sid);
        self.h().call("POST", &path, json!({"action":action})).await
    }

    /// A wrong body changes no goal and names the two actions.
    async fn refuses_other_controls(&self) {
        let path = format!("/v1/sessions/{}/goal", self.sid);
        for (body, reason) in [
            (
                json!({"action":"resume"}),
                "action must be `pause` or `clear`.",
            ),
            (
                json!({"action":"pause","reason":"x"}),
                "reason is not a known field.",
            ),
            (json!(["pause"]), "The body must be a JSON object."),
            (json!({}), "action is missing."),
        ] {
            let (code, refusal) = self.h().call("POST", &path, body.clone()).await;
            assert_eq!(code, 400, "{body}");
            let message = &refusal["error"]["message"];
            assert_eq!(message, reason, "{body}");
        }
    }

    async fn goals(&self) -> Vec<Value> {
        let path = format!("/v1/sessions/{}/goals", self.sid);
        let (code, body) = self.h().call("GET", &path, Value::Null).await;
        assert_eq!(code, 200, "{body}");
        body["goals"].as_array().unwrap().clone()
    }

    async fn cancel(&self, sid: &str, turn: &str) {
        let path = format!("/v1/sessions/{sid}/turns/{turn}/cancel");
        self.h().call("POST", &path, json!({})).await;
    }

    async fn settle(&self, sid: &str, turn: &str, end: &str) {
        let mut last = String::new();
        let slot = self.h().turns.session(sid);
        self.h()
            .until(async || {
                // The read of a turn costs much more than this look at the running one.
                if slot.lock().await.live.is_some() {
                    return false;
                }
                last = status(self.h(), sid, turn).await;
                ["completed", "failed", "cancelled", "interrupted"].contains(&last.as_str())
            })
            .await;
        if last != end {
            let path = format!("/v1/sessions/{sid}/turns/{turn}");
            let (_, row) = self.h().call("GET", &path, Value::Null).await;
            panic!("turn {} is {last}: {row}", self.turns);
        }
    }

    async fn idle(&self, sid: &str) {
        let slot = self.h().turns.session(sid);
        self.h()
            .until(async || slot.lock().await.live.is_none())
            .await;
    }

    async fn submit(&self, body: Value) -> String {
        let receipt = self.h().submit(&self.sid, body).await;
        receipt["turn_id"].as_str().unwrap().to_owned()
    }

    async fn finish(&self, turn: &str, end: &str) {
        if end == "cancelled" {
            self.until_sent().await;
            self.cancel(&self.sid, turn).await;
        }
        self.settle(&self.sid, turn, end).await;
        assert!(self.vendor.next.lock().is_empty());
        if self.is_forgetful {
            let store = &self.h().store;
            let (state, _) = store
                .prompt_cache(self.sid.clone(), turn.into())
                .await
                .unwrap();
            store
                .save_prompt_cache(state.unwrap(), "null".into(), 0)
                .await
                .unwrap();
        }
    }

    async fn turn(&self, body: Value, end: &str) {
        let turn = self.submit(body).await;
        self.finish(&turn, end).await;
    }

    async fn aim(&self, aim: String, end: &str) {
        let body = json!({"request":format!("/goal {aim}")});
        self.vendor.aim.set(Some(aim));
        self.turn(body, end).await;
    }

    async fn steer(&self, request: Value, body: Value) {
        let turn = self.submit(request).await;
        let gate = &self.gate;
        self.h()
            .until(async || gate.started.swap(false, Ordering::SeqCst))
            .await;
        let sent = self.submit(body).await;
        let path = format!("/v1/sessions/{}/turns/{sent}", self.sid);
        let now = json!({"deliver":"next_iteration"});
        let (code, answer) = self.h().call("PATCH", &path, now).await;
        assert_eq!(code, 200, "{answer}");
        gate.is_open.notify_one();
        self.finish(&turn, "completed").await;
    }

    /// Take a step to fold, or none when each one is hidden.
    fn foldable(&mut self, at: impl Fn(usize) -> usize) -> Option<String> {
        let count = self.steps.len();
        (count > 0).then(|| self.steps.remove(at(count)))
    }

    async fn ping(&mut self) {
        let Some((leader, lead)) = self.leader.clone() else {
            return;
        };
        self.plan([Next::Call("work ping".into()), Next::Text("Done.")]);
        let key = format!("ping-{}", self.turns);
        let args = json!({"content":format!("Check {}.", self.turns),"ping":[self.sid],"idempotency_key":key});
        vis_gateway_core::testing::host_call(
            &self.h().gateway,
            &leader,
            &lead,
            "council.publish",
            args,
        )
        .await
        .unwrap();
        self.until_sent().await;
        self.idle(&self.sid).await;
    }

    async fn run(&mut self, act: Act) {
        let is_voice = act == Act::Voice;
        let has_turn = act != Act::Restart && (act != Act::Ping || self.leader.is_some());
        if !has_turn && act == Act::Ping {
            return;
        }
        if std::mem::take(&mut self.is_stopped) && act != Act::Ping && self.leader.is_some() {
            Box::pin(self.run(Act::Ping)).await;
        }
        self.is_stopped = matches!(act, Act::Stop | Act::StopFirst);
        if has_turn {
            self.turns += 1;
            if act != Act::Command && std::mem::replace(&mut self.is_voice, is_voice) != is_voice {
                self.vendor.edits.lock().push(RULES.into());
            }
        }
        let turn = self.turns;
        let mut steps: Vec<u64> = vec![1];
        let call = |n: u64| Next::Call(format!("work {turn}.{n}"));
        let text = Next::Text("Done.");
        let request = json!({"request":format!("Request {turn} {act:?}")});
        let files = |mut body: Value, files: &[(&str, &str, &str)]| {
            let rows = files.iter().map(
                |(name, media, data)| json!({"filename":name,"media_type":media,"base64":data}),
            );
            body["attachments"] = rows.collect();
            body
        };
        let picture = ("a.png", "image/png", PNG);
        let recording = ("a.wav", "audio/wav", "AQ==");
        match act {
            Act::Text | Act::Rules => {
                if act == Act::Rules {
                    *self.vendor.guide.lock() = format!("\nThis is rule {turn}.");
                    self.vendor.edits.lock().push(RULES.into());
                }
                steps.clear();
                self.plan([text]);
                self.turn(request, "completed").await;
            }
            Act::Steps => {
                steps = vec![1, 2, 3];
                self.plan([call(1), call(2), call(3), text]);
                self.turn(request, "completed").await;
            }
            Act::Picture => {
                self.plan([call(1), text]);
                self.turn(files(request, &[picture]), "completed").await;
            }
            Act::Plot => {
                self.plan([Next::Call("image".into()), call(2), text]);
                self.turn(request, "completed").await;
            }
            Act::Fault => {
                self.plan([Next::Call("before\nfault here".into()), call(2), text]);
                self.turn(request, "completed").await;
            }
            Act::Recording => {
                self.plan([call(1), text]);
                self.turn(files(request, &[recording]), "completed").await;
            }
            Act::Files => {
                self.plan([call(1), text]);
                let sound = ("b.mp3", "audio/mpeg", "BQ==");
                // No model hears this one, so each model gets its words.
                let words = ("c.webm", "audio/webm", "Bg==");
                let body = files(request, &[picture, recording, sound, words]);
                self.turn(body, "completed").await;
            }
            Act::Steer | Act::SteerFiles => {
                self.plan([Next::Call("wait".into()), call(2), text]);
                let mut body = json!({"request":format!("Also {turn}")});
                if act == Act::SteerFiles {
                    body = files(body, &[picture, recording]);
                }
                self.steer(request, body).await;
            }
            Act::FoldNew => {
                steps = vec![2, 4];
                let fold = Next::Call(format!("fold:t{turn}/i1"));
                self.plan([call(1), call(2), fold, call(4), text]);
                self.turn(request, "completed").await;
            }
            Act::FoldFirst | Act::FoldMiddle => {
                let half = |count| if act == Act::FoldFirst { 0 } else { count / 2 };
                let fold = self
                    .foldable(half)
                    .map(|step| Next::Call(format!("fold:{step}")));
                self.plan(
                    [Some(call(1)), fold, Some(call(3)), Some(text)]
                        .into_iter()
                        .flatten(),
                );
                self.turn(request, "completed").await;
            }
            Act::Full => {
                steps.clear();
                self.steps.clear();
                self.limit.store(1_500, Ordering::SeqCst);
                self.plan([text]);
                self.turn(request, "completed").await;
                self.limit.store(1_000_000, Ordering::SeqCst);
            }
            Act::TooLong => {
                steps.clear();
                // Without old work there is nothing to summarize, and the turn fails.
                if self.steps.is_empty() {
                    self.plan([text]);
                } else {
                    self.steps.clear();
                    self.plan([Next::TooLong, text]);
                }
                self.turn(request, "completed").await;
            }
            Act::Stop => {
                self.plan([call(1), Next::Never]);
                self.turn(request, "cancelled").await;
            }
            Act::StopFirst => {
                steps.clear();
                self.plan([Next::Never]);
                self.turn(request, "cancelled").await;
            }
            Act::Fail => {
                self.plan([call(1), Next::Broken]);
                self.turn(request, "failed").await;
            }
            Act::Command => {
                steps.clear();
                self.turn(json!({"request":"/usage"}), "completed").await;
            }
            Act::Restart => {
                steps.clear();
                let leader = self.leader.as_ref().map(|(leader, _)| leader.clone());
                self.close().await;
                self.start().await;
                if let Some(leader) = leader {
                    let seen = self.vendor.seen.lock().clone();
                    self.lead(leader).await;
                    *self.vendor.seen.lock() = seen;
                }
            }
            Act::Voice => {
                steps.clear();
                // A voice turn does not save the words before its last reply.
                let has_goal = self.vendor.aim.lock().is_some();
                let call = has_goal.then(|| Next::Call("blocked".into()));
                self.plan(call.into_iter().chain([text]));
                let mut body = request;
                body["turn_features"] = json!({"voice_projection":true,"voice_segments":true});
                self.turn(body, "completed").await;
            }
            Act::Ping => {
                self.ping().await;
            }
            Act::Goal => {
                self.plan([call(1), Next::Call("goal".into()), text]);
                self.aim(format!("Do {turn}"), "completed").await;
            }
            Act::Aim => {
                self.plan([call(1), text]);
                self.aim(
                    format!("{AIM} {turn}.\nand test all of it {turn}."),
                    "completed",
                )
                .await;
            }
            Act::Drop => {
                steps.clear();
                self.vendor.aim.take();
                let (code, goal) = self.control("clear").await;
                assert!(code == 409 || goal["status"] == "cleared", "{goal}");
            }
            Act::FoldTurn => {
                let old = self.steps.first().and_then(|step| step.split_once('/'));
                let old = old.map(|(turn, _)| turn.to_owned());
                let fold = old.as_ref().map(|old| Next::Call(format!("fold:{old}")));
                if let Some(old) = old {
                    let place = format!("{old}/");
                    self.steps.retain(|step| !step.starts_with(&place));
                }
                self.plan([Some(call(1)), fold, Some(text)].into_iter().flatten());
                self.turn(request, "completed").await;
            }
            Act::Album => {
                self.plan([call(1), text]);
                self.turn(files(request, &[picture; 8]), "completed").await;
            }
            Act::Switch => {
                self.plan([call(1), text]);
                *self.route.lock() = self.place.other_model().route();
                self.turn(request, "completed").await;
                *self.route.lock() = self.place.route();
            }
            Act::Path => {
                self.plan([call(1), text]);
                let body = json!({"request":format!("/tmp/{turn}.txt is wrong")});
                self.turn(body, "completed").await;
            }
        }
        self.steps
            .extend(steps.iter().map(|step| format!("t{turn}/i{step}")));
    }
}

/// The messages after the rules.
fn talk(seen: &Seen) -> &[String] {
    let is_talk = |unit: &String| unit.starts_with("user ") || unit.contains(r#""role":"user""#);
    let start = seen.units.iter().position(is_talk);
    &seen.units[start.unwrap_or(seen.units.len())..]
}

/// The start of `sent` can have old rules. Then its last list of changes names each new line.
fn knows_rules(sent: &Seen, saved: &Seen) -> bool {
    let rules = |s: &Seen| {
        // The first unit has the cache key of the session.
        let units = &s.units[1..s.units.len() - talk(s).len()];
        let texts = units.iter().map(|unit| unit.replace("\\\\", "\\"));
        let lines = texts.flat_map(|t| t.split("\\n").map(str::to_owned).collect::<Vec<_>>());
        lines
            .filter(|line| !line.trim().is_empty())
            .collect::<Vec<_>>()
    };
    let (old, new) = (rules(sent), rules(saved));
    let is_news = |unit: &&String| unit.contains(CHANGES) || unit.contains("apply again as they");
    let last = talk(sent).iter().rfind(is_news);
    if old == new {
        return last.is_none_or(|unit| !unit.contains(CHANGES));
    }
    last.is_some_and(|unit| {
        let told: HashSet<_> = unit.split("\\n").collect();
        let is_known = |line: &&String| old.contains(line) || told.contains(&*format!("+{line}"));
        new.iter().all(|line| is_known(&line))
    })
}

/// The goal rules follow the words of a goal. A session without a goal never has them.
const GOAL_RULES: &str = "<goal_rules>";

/// Compare each request with the one before it. Only a fold, a summary and new rules may
/// change what was sent, a fold only from its own step on. All before that comes from the
/// cache.
fn check(seen: &[Seen], said: &mut Said) -> Result<(), String> {
    let mut last: Option<&Seen> = None;
    // The goal, or after its end the news that it ended.
    let is_told = |s: &Seen| match &s.aim {
        Some(aim) if s.is_summary => {
            let goal = format!("<goal>\\n{}\\n</goal>", aim.replace('\n', "\\n"));
            s.units.iter().any(|unit| unit.contains(&goal))
        }
        // An open goal is there exactly once, in the words of the user.
        Some(aim) => {
            let goal = format!("/goal {}", aim.replace('\n', "\\n"));
            let first = aim.lines().next().unwrap_or_default();
            let count = |text: &str| {
                talk(s)
                    .iter()
                    .map(|u| u.matches(text).count())
                    .sum::<usize>()
            };
            let units = talk(s);
            let at = units.iter().position(|unit| unit.contains(&goal));
            let has_rules = |at: usize| units[at..].iter().take(2).any(|u| u.contains(GOAL_RULES));
            count(&goal) == 1 && count(first) == 1 && at.is_some_and(has_rules)
        }
        None => {
            let is_old = |unit: &String| unit.contains(AIM);
            // The goal rules name the news too.
            let is_end = |unit: &String| {
                let is_news = unit.contains("Goal cleared") && !unit.contains(GOAL_RULES);
                is_news || unit.contains("/goal Do")
            };
            let old = s.units.iter().rposition(is_old);
            let has = |text| s.units.iter().any(|unit| unit.contains(text));
            let is_quiet = || has("/goal Do") || !has(GOAL_RULES);
            s.is_summary || old.map_or_else(is_quiet, |at| s.units[at..].iter().any(is_end))
        }
    };
    if let Some(at) = seen.iter().position(|s| !is_told(s)) {
        let (aim, is_summary) = (&seen[at].aim, seen[at].is_summary);
        return Err(format!(
            "request {at} (summary: {is_summary}) is wrong about the goal {aim:?}"
        ));
    }
    for (at, new) in seen.iter().enumerate().filter(|(_, s)| !s.is_summary) {
        // The first unit names the model. Each model has its own cache.
        if let Some(old) = last.filter(|old| old.units[0] == new.units[0]) {
            let equal = old.units.iter().zip(&new.units).take_while(|(a, b)| a == b);
            let shared = equal.count();
            let show = |s: &Seen| {
                let unit = s.units.get(shared).map_or("end", String::as_str);
                unit.chars().take(400).collect::<String>()
            };
            let edits = &new.edits[old.edits.len()..];
            let report = |what: &str| {
                format!(
                    "request {at}: {what}. {shared} of {} units are equal, {} came from the cache, marks {:?}, edits {edits:?}\n  old {}\n  new {}",
                    old.units.len(),
                    new.read,
                    new.marks,
                    show(old),
                    show(new)
                )
            };
            // The warning about a full context stays only as long as the model needs it.
            let is_warning = |unit: &String| WARNINGS.iter().any(|text| unit.contains(text));
            let is_whole = old.units[shared..].iter().all(is_warning);
            let pictures =
                |units: &[String]| units.iter().map(|u| u.matches(PNG).count()).sum::<usize>();
            let is_displaced = pictures(&new.units) < pictures(&old.units);
            if !is_whole && edits.is_empty() && !is_displaced {
                return Err(report("the old messages changed"));
            }
            if !edits.is_empty()
                && edits.iter().all(|edit| edit == RULES)
                && !is_displaced
                && !meaning(said, talk(new)).starts_with(&meaning(said, talk(old)))
            {
                return Err(report("the rules changed more than the rules"));
            }
            // Only a short talk starts again with the new rules. A voice turn saves its answer
            // as plain words, so the status before that answer can go.
            let is_status = |unit: &String| is_meter(unit) || unit.contains(r#""text":"Goal"#);
            if !old.units[shared..].iter().all(is_status)
                && !is_whole
                && !is_displaced
                && edits.iter().all(|edit| edit == RULES)
                && tokens(talk(old)) > LONG_TALK
            {
                return Err(report("new rules moved a long talk"));
            }
            let folded = |scope: &String| {
                old.units[shared..]
                    .iter()
                    .take(7)
                    .any(|unit| unit.contains(scope.as_str()))
            };
            if !is_whole
                && !is_displaced
                && edits.iter().all(|e| e.starts_with('#'))
                && !edits.iter().any(folded)
            {
                return Err(report("a fold changed more than its step"));
            }
            // OpenAI finds each equal start. Anthropic finds only a start that had a mark.
            // Another model starts again: the history has no thinking.
            let is_other = |s: &Seen| !s.is_summary && s.units[0] != new.units[0];
            let start = seen[..at].iter().rposition(is_other).map_or(0, |i| i + 1);
            let sent = seen[start..at].iter().filter(|s| !s.is_refused);
            let saved = sent.filter_map(|s| {
                let equal = s.units.iter().zip(&new.units).take_while(|(a, b)| a == b);
                let equal = equal.count();
                s.marks.iter().copied().filter(|end| *end <= equal).max()
            });
            let expected = if new.marks.is_empty() {
                shared
            } else {
                saved.max().unwrap_or(0)
            };
            if new.read < expected {
                return Err(report("the cache was not read"));
            }
        }
        if !new.is_refused {
            last = Some(new);
        }
    }
    Ok(())
}

/// The line before a step: `ctx 84k/250k tok · $0.41 · 6m05s`.
fn is_meter(unit: &str) -> bool {
    let text = unit.split_once(r#""text":""#).map_or("", |(_, text)| text);
    let line = text.split_once('"').map_or("", |(line, _)| line);
    let time = line.rsplit(" · ").next().and_then(|t| t.strip_suffix('s'));
    time.and_then(|time| time.split_once('m'))
        .is_some_and(|(_, seconds)| seconds.len() == 2 && seconds.parse::<u64>().is_ok())
}

/// The names of calls and sessions are different in each run.
fn without_ids(text: &str) -> String {
    let is_end = |c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '-');
    // The history does not have the id of the reply item.
    let (text, tail) = text.split_once(r#","id":"fc_"#).unwrap_or((text, ""));
    let tail = tail.trim_start_matches(|c: char| c != '}');
    let words = text.split_inclusive(is_end).map(|word| {
        let name = word.trim_end_matches(is_end);
        let is_session = name.len() == 36 && name.matches('-').count() == 4;
        let is_call = ["toolu_", "call_", "vis_t"]
            .iter()
            .any(|id| name.starts_with(id));
        if is_session || is_call {
            format!("ID{}", &word[name.len()..])
        } else {
            word.into()
        }
    });
    words.chain([tail.into()]).collect()
}

/// The words of each unit. All later requests repeat the units of a request.
type Said = std::collections::HashMap<String, Option<Arc<str>>>;

/// What the request says to the model, without thinking, hints and ids.
fn meaning(said: &mut Said, units: &[String]) -> Vec<Arc<str>> {
    let mut lines = Vec::new();
    for unit in units {
        if let Some(known) = said.get(unit) {
            lines.extend(known.clone());
            continue;
        }
        let is_hint = [
            "\"type\":\"thinking\"",
            "\"type\":\"reasoning\"",
            "Council ping —",
            "<goal_continuation>",
            r#""text":"Goal "#,
            r#""text":"Goal: "#,
            CHANGES,
            "apply again as they",
        ];
        let is_hint = is_meter(unit)
            || is_hint
                .iter()
                .chain(&WARNINGS)
                .any(|mark| unit.contains(mark));
        let line: Option<Arc<str>> = (!is_hint).then(|| without_ids(unit).into());
        lines.extend(line.clone());
        said.insert(unit.clone(), line);
    }
    lines
}

async fn play(place: Place, acts: &[Act], is_forgetful: bool) -> (Vec<Seen>, Option<String>) {
    let mut world = World::new(place, is_forgetful).await;
    for act in acts {
        world.run(*act).await;
    }
    let leader = world.leader.as_ref().map(|(id, _)| {
        let vis_contract::turns::MessageAuthor::Agent { label } =
            vis_store::MessageAuthors::agent(&world.sid, id)
        else {
            panic!("missing leader")
        };
        label
    });
    world.close().await;
    (world.vendor.seen.lock().clone(), leader)
}

/// Run a session twice: with the last request, and from the saved history alone. The model
/// must read the same words.
fn try_acts(place: Place, acts: &[Act]) -> Result<(), String> {
    let done = std::panic::catch_unwind(|| compare(place, acts));
    done.unwrap_or_else(|panic| {
        let text = panic.downcast_ref::<String>().cloned();
        Err(text.unwrap_or_else(|| "The session stopped.".into()))
    })
}

fn compare(place: Place, acts: &[Act]) -> Result<(), String> {
    let mut answer = Ok(());
    run(async {
        let (seen, leader) = play(place, acts, false).await;
        let mut said = Said::new();
        answer = check(&seen, &mut said);
        let (mut plain, other) = play(place, acts, true).await;
        // Independent sessions have distinct aliases. Match just the expected
        // leader across runs, after checking the exact cache bytes within one.
        if let (Some(leader), Some(other)) = (leader, other) {
            for unit in plain.iter_mut().flat_map(|call| &mut call.units) {
                if unit.contains(&other) {
                    *unit = unit.replace(&other, &leader);
                }
            }
        }
        // The saved history is a bit smaller, without thinking. A summary can then keep one step
        // more or less, and the two sessions differ from there on.
        for (at, (sent, saved)) in seen.iter().zip(&plain).enumerate() {
            let (a, b) = (
                meaning(&mut said, talk(sent)),
                meaning(&mut said, talk(saved)),
            );
            if sent.is_summary != saved.is_summary || sent.is_summary && a != b {
                break;
            }
            if answer.is_ok() && !knows_rules(sent, saved) {
                answer = Err(format!("request {at} does not know the rules"));
            }
            if answer.is_ok() && a != b {
                let at_unit = a.iter().zip(&b).take_while(|(a, b)| a == b).count();
                let (a, b) = (a.get(at_unit), b.get(at_unit));
                let (a, b) = (a.map_or("end", |s| s), b.map_or("end", |s| s));
                let equal = a.chars().zip(b.chars()).take_while(|(a, b)| a == b).count();
                let show = |s: &str| {
                    s.chars()
                        .skip(equal.saturating_sub(60))
                        .take(300)
                        .collect::<String>()
                };
                answer = Err(format!(
                    "request {at} says something else in unit {at_unit}\n  sent    {}\n  history {}",
                    show(a),
                    show(b)
                ));
            }
        }
    });
    answer
}

/// Drop each act that the failure does not need.
fn shortest(place: Place, acts: &[Act]) -> (Vec<Act>, String) {
    let mut acts = acts.to_vec();
    let mut at = 0;
    while at < acts.len() {
        let mut fewer = acts.clone();
        fewer.remove(at);
        if try_acts(place, &fewer).is_err() {
            acts = fewer;
        } else {
            at += 1;
        }
    }
    let reason = try_acts(place, &acts).err().unwrap_or_default();
    (acts, reason)
}

fn places() -> Vec<Place> {
    let models = [(ANTHROPIC, CLAUDE), (OPENAI, CODEX)];
    let kinds = [Kind::Web, Kind::Api, Kind::Subagent];
    let place = |(provider, model), kind| Place {
        provider,
        model,
        kind,
    };
    models
        .into_iter()
        .flat_map(|m| kinds.map(|kind| place(m, kind)))
        .collect()
}

/// One place for each vendor, with a kind of session that changes from act to act. The long
/// sessions run each act in all places.
fn places_of(at: usize) -> impl Iterator<Item = Place> {
    let is_picked = move |(i, _): &(usize, Place)| i % 3 == (at + i / 3) % 3;
    let places = places().into_iter().enumerate().filter(is_picked);
    places.map(|(_, place)| place)
}

/// Run all sessions on a few threads and tell the shortest one that fails.
fn run_all(jobs: Vec<(Place, Vec<Act>)>) {
    let jobs = Lock::new(jobs);
    let bad = Lock::new(Vec::new());
    std::thread::scope(|scope| {
        for _ in 0..8 {
            scope.spawn(|| {
                while bad.lock().len() < 3 {
                    let job = jobs.lock().pop();
                    let Some((place, acts)) = job else {
                        break;
                    };
                    if let Err(reason) = try_acts(place, &acts) {
                        bad.lock().push((place, acts, reason));
                    }
                }
            });
        }
    });
    let bad = bad.lock();
    if let Some((place, acts, reason)) = bad.iter().min_by_key(|(_, acts, _)| acts.len()) {
        eprintln!("{place:?} {acts:?}\n{reason}");
        let (acts, reason) = shortest(*place, acts);
        panic!("{place:?} {acts:?}\n{reason}");
    }
}

/// A pause below one hour changes no message, also no thinking, and moves no fold.
#[test]
fn a_pause_below_an_hour_moves_no_message_and_no_fold() {
    let requests = |place: Place, minutes: i64| {
        let mut requests = Vec::new();
        run(async {
            let mut world = World::new(place, false).await;
            let vendor = world.vendor.clone();
            // The store reads the real clock, so the first turns are in the past.
            vendor.behind_ms.store(minutes * 60_000, Ordering::SeqCst);
            world.run(Act::Steps).await;
            world.run(Act::FoldNew).await;
            vendor.behind_ms.store(0, Ordering::SeqCst);
            // The context gets full inside the turn after the pause.
            world.limit.store(FULL_IN_NEXT_TURN, Ordering::SeqCst);
            world.run(Act::Steps).await;
            world.limit.store(1_000_000, Ordering::SeqCst);
            world.run(Act::Steps).await;
            world.close().await;
            for seen in vendor.seen.lock().iter() {
                // The first unit has the cache key of the session.
                let units = seen.units[1..].iter().map(|unit| without_ids(unit));
                requests.push((seen.is_summary, units.collect::<Vec<_>>()));
            }
        });
        requests
    };
    // Three calls and an answer, then the same with a fold.
    let before_pause = 9;
    let api_key = Place {
        provider: API_KEY,
        model: CLAUDE,
        kind: Kind::Web,
    };
    for place in places().into_iter().chain([api_key]) {
        let at_once = requests(place, 0);
        let fold = at_once.iter().position(|(is_summary, _)| *is_summary);
        assert!(
            fold.is_some_and(|at| at > before_pause),
            "{place:?}: {fold:?}"
        );
        // This pause is longer than each limit below one hour, also the 5 minutes of the marks.
        let later = requests(place, 59);
        let same = at_once.iter().zip(&later).take_while(|(a, b)| a == b);
        assert_eq!(same.count(), at_once.len(), "{place:?}");
        assert_eq!(later.len(), at_once.len(), "{place:?}");
    }
}

#[test]
fn each_act_keeps_the_cache_of_the_next_turn() {
    let jobs = ACTS.into_iter().enumerate().flat_map(|(at, act)| {
        places_of(at).map(move |place| (place, vec![Act::Steps, act, Act::Steps]))
    });
    run_all(jobs.collect());
}

/// Sessions with `count` random events.
fn walks(place: Place, seeds: std::ops::Range<u64>, count: usize) -> Vec<(Place, Vec<Act>)> {
    let walk = |seed: u64| {
        let mut state = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
        let next = |_| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            ACTS[(state % ACTS.len() as u64) as usize]
        };
        (place, (0..count).map(next).collect())
    };
    seeds.map(walk).collect()
}

/// The older half of the pictures leaves once. The turns before and after it keep the cache.
#[test]
fn a_session_with_too_many_pictures_keeps_the_cache() {
    let acts = [
        [Act::Album; 13].as_slice(),
        &[Act::Steps, Act::Plot, Act::Steps],
    ]
    .concat();
    run_all(places().into_iter().map(|p| (p, acts.clone())).collect());
}

/// An edit of AGENTS.md and a voice turn come after the old messages.
#[test]
fn new_rules_keep_a_long_talk_in_the_cache() {
    run(async {
        for place in places() {
            let acts = [Act::Steps, Act::Steps, Act::Rules, Act::Voice, Act::Restart];
            let (seen, _) = play(
                place,
                &[&acts[..], &[Act::Rules, Act::Text]].concat(),
                false,
            )
            .await;
            let last = seen.last().unwrap();
            assert!(last.units.starts_with(&seen[0].units), "{place:?}");
            assert!(tokens(&last.units[..last.read]) * 10 > tokens(&last.units) * 8);
            let count = |text| talk(last).iter().filter(|u| u.contains(text)).count();
            // A subagent does not read AGENTS.md. It gets only the voice rules.
            let changes = if place.kind == Kind::Subagent { 1 } else { 3 };
            assert_eq!(count(CHANGES), changes, "{place:?}");
        }
    });
}

#[test]
fn long_sessions_keep_the_cache() {
    let jobs = places()
        .into_iter()
        .flat_map(|place| walks(place, 0..4, 25));
    run_all(jobs.collect());
}

/// No fold, summary, failure or restart takes an open goal away from the model.
#[test]
fn an_open_goal_stays_in_front_of_the_model() {
    let after = |act| vec![Act::Aim, act, Act::Steps];
    let twice = |act| vec![Act::Steps, Act::Aim, Act::Steps, act, act, Act::Text];
    let sessions = ACTS
        .into_iter()
        .map(after)
        .chain([Act::FoldTurn, Act::Full, Act::TooLong].map(twice))
        .chain([
            vec![Act::Aim, Act::Drop, Act::Steps, Act::FoldTurn],
            vec![Act::Aim, Act::Full, Act::Drop, Act::Text, Act::Full],
            // The history of the store has no news of the end, so Vis tells it again.
            vec![Act::Aim, Act::Drop, Act::Switch, Act::Steps, Act::Text],
            vec![
                Act::Aim,
                Act::Drop,
                Act::Steps,
                Act::Restart,
                Act::Steps,
                Act::Text,
            ],
            vec![Act::Aim, Act::Drop, Act::Switch, Act::FoldTurn, Act::Text],
        ]);
    let jobs = sessions
        .enumerate()
        .flat_map(|(at, acts)| places_of(at).map(move |place| (place, acts.clone())));
    run_all(jobs.collect());
}

/// A fold can hide the whole turn of an open goal. The context gives its words again, once
/// in each turn. A new status does not repeat them.
#[tokio::test]
async fn a_goal_that_an_old_fold_hides_is_in_the_context() {
    for place in places() {
        let mut world = World::new(place, false).await;
        world.run(Act::Aim).await;
        let store = world.h().store.clone();
        let mut goal = store.load_goal(world.sid.clone()).await.unwrap().unwrap();
        world.run(Act::Drop).await;
        world.run(Act::FoldTurn).await;
        let ended = store.load_goal(world.sid.clone()).await.unwrap().unwrap();
        goal.revision = ended.revision + 1;
        let saved = store.save_goal(world.sid.clone(), goal, None);
        assert!(saved.await.unwrap());
        drop(store);
        let turns = [Act::Steps, Act::Text, Act::Steps];
        for act in turns {
            world.run(act).await;
        }
        world.close().await;
        let seen = world.vendor.seen.lock().clone();
        let words = talk(seen.last().unwrap()).join("\n");
        let count = |text: &str| words.matches(text).count();
        assert_eq!(count(&format!("/goal {AIM}")), 0);
        assert_eq!(count(AIM), turns.len(), "{words}");
        assert!(count("Goal: ") > turns.len());
    }
}

/// Pause and clear need no turn and stop the running one. Each next goal keeps the one before
/// it in the history of the session.
#[tokio::test]
async fn goal_commands_work_at_once_and_the_old_goals_stay() {
    let mut world = World::new(places()[0], false).await;
    let (code, error) = world.control("pause").await;
    assert_eq!((code, &error["error"]["type"]), (409, &json!("goal-state")));
    assert!(world.goals().await.is_empty());
    let refused = json!({"request":"/goal clear"});
    let turns = format!("/v1/sessions/{}/turns", world.sid);
    let (code, error) = world.h().call("POST", &turns, refused).await;
    assert_eq!(
        (code, &error["error"]["type"]),
        (400, &json!("goal-control"))
    );

    // The user pauses while a tool runs. The turn ends before its next model call.
    world.plan([Next::Call("wait".into())]);
    let turn = world.submit(json!({"request":"/goal First"})).await;
    let gate = &world.gate;
    world
        .h()
        .until(async || gate.started.swap(false, Ordering::SeqCst))
        .await;
    world.refuses_other_controls().await;
    let (code, goal) = world.control("pause").await;
    assert_eq!((code, &goal["status"]), (200, &json!("paused")));
    gate.is_open.notify_one();
    world.settle(&world.sid, &turn, "cancelled").await;
    let goal = world.goals().await.remove(0);
    assert_eq!(goal["status"], "paused");
    assert_eq!(goal["history"][1].get("turn_id"), None);
    assert_eq!(world.control("pause").await, (200, goal));

    world.plan([Next::Text("On it."), Next::Call("goal".into())]);
    world.plan([Next::Text("Done.")]);
    world
        .turn(json!({"request":"/goal resume"}), "completed")
        .await;
    let vendor = world.vendor.clone();
    let is_said = |text: &str| {
        let seen = vendor.seen.lock();
        let mut units = seen.iter().flat_map(talk);
        units.any(|unit| unit.contains(text) && !unit.contains(GOAL_RULES))
    };
    assert!(is_said("Goal: complete") && !is_said("Goal cleared"));
    world.plan([Next::Call("blocked".into()), Next::Text("Stuck.")]);
    world
        .turn(json!({"request":"/goal Second"}), "completed")
        .await;
    world.plan([Next::Call("goal".into()), Next::Text("Done.")]);
    world
        .turn(json!({"request":"/goal Third"}), "completed")
        .await;
    let (_, cleared) = world.control("clear").await;
    assert!(!is_said("Goal cleared"));
    world.run(Act::Text).await;
    assert!(is_said("Goal cleared"));
    assert_eq!(cleared["history"][2]["reason"], "clear_command");
    let goals = world.goals().await;
    let ends: Vec<_> = goals
        .iter()
        .map(|goal| {
            let last = goal["history"].as_array().unwrap().last().unwrap();
            json!([goal["objective"], goal["status"], last["reason"]])
        })
        .collect();
    assert_eq!(
        ends,
        [
            json!(["First", "complete", "model_complete"]),
            json!(["Second", "cleared", "goal_replaced"]),
            json!(["Third", "cleared", "clear_command"]),
        ]
    );
    world.close().await;
}
