use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::VecDeque,
    future::{Future, pending},
    pin::{Pin, pin},
    task::{Context, Poll, Waker},
};
use vis_engine::{
    driver::{
        CallRequest, Cancel, Claim, ClaimRefusal, Clock, Events, Invocation, Journal, Ordinary,
        Policy, Ports, Provider, ProviderFrame, ProviderStream, Record, Run, RunError, RunResult,
        Tools, TurnPlan, run_turn,
    },
    queue::{Admission, Event, Previews, RoutePick, SessionQueue, Status, validate_submission},
    reducer::AnswerGate,
    transcript::{ToolResult, Unfinished, text_message},
};
use vis_llm_providers::{
    canonical::{
        CanonicalRequest, Content, FinalResponse, FinishReason, MessageKind, Part, Role, Route,
        StreamEvent, StreamFailure, ToolCall, ToolDefinition, Usage,
    },
    ports::LocalFuture,
};
use vis_testkit::assert_schema;

/// Every whole block that the run sent, in order.
fn sent_blocks(events: &[Event]) -> Vec<Value> {
    events
        .iter()
        .filter(|event| event.kind == "block.updated")
        .map(|event| event.payload["block"].clone())
        .collect()
}

/// The last `step.updated` of each step.
fn closed_steps(events: &[Event]) -> Vec<Value> {
    events
        .iter()
        .filter(|event| event.kind == "step.updated")
        .map(|event| event.payload["step"].clone())
        .filter(|step| step["status"] != "running")
        .collect()
}

fn assert_event(event: &Event, seq: usize) {
    // The pinned SSE recording includes this diagnostic outside the typed events.
    if event.kind == "chunk.response-parse" {
        let detail: Value =
            serde_json::from_str(event.payload["detail"].as_str().unwrap()).unwrap();
        assert_eq!(detail["status"], "done");
        assert!(detail["iteration"].as_u64().unwrap() > 0);
        assert!(detail["duration_ms"].is_u64());
        assert!(detail["code_length"].is_u64());
        assert!(detail["forms"].is_u64());
        assert_eq!(detail["code_observation"]["form_count"], 0);
        assert!(event.payload["turn_id"].is_string());
        return;
    }
    let mut envelope = event.payload.clone();
    envelope["schema"] = json!(1);
    envelope["ts"] = json!(42);
    envelope["seq"] = json!(seq);
    envelope["session_id"] = json!("s");
    envelope["type"] = json!(event.kind);
    assert_schema("gateway", "session_event", &envelope);
    let def = match event.kind {
        "turn.completed" | "turn.failed" | "turn.cancelled" | "turn.interrupted" => {
            "turn_terminal_payload".into()
        }
        kind => format!("{}_payload", kind.replace('.', "_")),
    };
    assert_schema("gateway", &def, &event.payload);
}

#[derive(Debug)]
enum Script {
    Frames(Vec<ProviderFrame>),
    /// Give the frames, then stay open.
    Wait(Vec<ProviderFrame>),
}

#[derive(Debug)]
struct Stream {
    frames: VecDeque<ProviderFrame>,
    wait: bool,
}
impl ProviderStream for Stream {
    fn poll_frame(mut self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        if self.wait && self.frames.is_empty() {
            Poll::Pending
        } else {
            Poll::Ready(self.frames.pop_front())
        }
    }
}

#[derive(Debug, Default)]
struct Scripted {
    replies: RefCell<VecDeque<Script>>,
    requests: RefCell<Vec<CallRequest>>,
    invocations: RefCell<Vec<Invocation>>,
    results: RefCell<VecDeque<ToolResult>>,
    records: RefCell<Vec<Record>>,
    events: RefCell<Vec<Event>>,
    order: RefCell<Vec<&'static str>>,
    now: Cell<u64>,
    wait_tool: bool,
    cancelled_projection: Option<Value>,
    display: Option<String>,
}

impl Scripted {
    fn new(replies: Vec<Script>) -> Self {
        Self {
            replies: RefCell::new(replies.into()),
            ..Self::default()
        }
    }
    fn ports<'a, P>(&'a self, policy: &'a P) -> Ports<'a, P> {
        Ports {
            provider: self,
            tools: self,
            events: self,
            clock: self,
            policy,
            journal: self,
        }
    }
}

impl Provider for Scripted {
    fn request(
        &self,
        request: CallRequest,
    ) -> LocalFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        self.order.borrow_mut().push("provider");
        self.requests.borrow_mut().push(request);
        let reply = self
            .replies
            .borrow_mut()
            .pop_front()
            .expect("scripted reply");
        Box::pin(async move {
            let (frames, wait) = match reply {
                Script::Frames(frames) => (frames.into(), false),
                Script::Wait(frames) => (frames.into(), true),
            };
            Ok(Box::pin(Stream { frames, wait }) as Pin<Box<dyn ProviderStream>>)
        })
    }
}

impl Tools for Scripted {
    fn cancelled_activity(&self, run: &Run, iteration: u64, index: usize) -> Option<Value> {
        let calls = self.invocations.borrow();
        let call = calls.last().unwrap();
        assert_eq!(
            (run, iteration, index),
            (&call.run, call.iteration, call.index)
        );
        self.cancelled_projection.clone()
    }

    fn display_source(&self, _: &Invocation) -> LocalFuture<'_, Option<String>> {
        Box::pin(async { self.display.clone() })
    }

    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult> {
        self.order.borrow_mut().push("tool");
        self.invocations.borrow_mut().push(call);
        Box::pin(async {
            if self.wait_tool {
                return pending().await;
            }
            self.now.set(self.now.get() + 4);
            self.results
                .borrow_mut()
                .pop_front()
                .expect("scripted result")
        })
    }
}

impl Events for Scripted {
    fn emit<'a>(&'a self, _: &'a Run, event: Event) -> LocalFuture<'a, Result<(), RunError>> {
        Box::pin(async move {
            self.order.borrow_mut().push(event.kind);
            let mut events = self.events.borrow_mut();
            assert_event(&event, events.len() + 1);
            events.push(event);
            Ok(())
        })
    }
}

impl Journal for Scripted {
    fn write<'a>(&'a self, _: &'a Run, record: Record) -> LocalFuture<'a, Result<(), RunError>> {
        Box::pin(async move {
            let at = match &record {
                Record::Start(turn) => {
                    assert_schema("gateway", "turn", &json!(turn));
                    "store.start"
                }
                Record::Step(step) => {
                    assert_schema(
                        "gateway",
                        "step",
                        &vis_engine::step_view::from_step("t", step),
                    );
                    "store.step"
                }
                Record::End { outcome, .. } => {
                    assert_schema("content", "content", &json!(outcome.content));
                    "store.end"
                }
                Record::View(step) => {
                    // Only the store keeps the calls that wait.
                    let mut step = (**step).clone();
                    step.as_object_mut().unwrap().shift_remove("waiting");
                    assert_schema("gateway", "step", &step);
                    "store.view"
                }
                Record::Park { .. } => "store.park",
            };
            self.order.borrow_mut().push(at);
            self.records.borrow_mut().push(record);
            Ok(())
        })
    }
}

impl Clock for Scripted {
    fn wall_ms(&self) -> u64 {
        self.now.get()
    }
}

fn plan() -> TurnPlan {
    plan_for(json!({"request":"Hello"}))
}
fn plan_for(body: Value) -> TurnPlan {
    let mut queue = SessionQueue::new("s".into());
    let mut turn = queue
        .submit(Admission {
            turn_id: "t".into(),
            now: 42,
            pick: RoutePick::default(),
            input: validate_submission(body, None).unwrap(),
            previews: Previews::default(),
        })
        .unwrap()
        .turn;
    turn.position = Some(1);
    TurnPlan {
        turn,
        run_id: "run1".into(),
        base: CanonicalRequest {
            model: "model".into(),
            messages: vec![text_message(Role::User, "Hello")],
            tools: vec![ToolDefinition {
                name: "do".into(),
                description: None,
                schema: json!({"type":"object"}),
            }],
            ..CanonicalRequest::default()
        }
        .into(),
        selected_route: Some(route("p")),
        source_key: "src".into(),
        display_language: Some("example".into()),
        attachment_descriptors: Vec::new(),
        limits: vis_engine::limits::TurnLimits::default(),
        resumed: false,
        was_queued: false,
        steps: Vec::new(),
        prior_steps: Vec::new(),
        cache_ttl: None,
        standing_context: None,
        root: None,
        leader_id: None,
        no_output_text: None,
    }
}
fn route(provider: &str) -> Route {
    Route {
        provider: provider.into(),
        model: "model".into(),
    }
}
fn run_ready<T>(future: impl Future<Output = T>) -> T {
    let mut future = pin!(future);
    match future
        .as_mut()
        .poll(&mut Context::from_waker(Waker::noop()))
    {
        Poll::Ready(value) => value,
        Poll::Pending => panic!("expected a settled script"),
    }
}

fn parts(text: &str) -> Vec<Part> {
    vec![Content::Text { text: text.into() }.into()]
}
fn reply(text: &str) -> Script {
    Script::Frames(vec![finish(parts(text), FinishReason::Stop)])
}
fn finish(parts: Vec<Part>, finish: FinishReason) -> ProviderFrame {
    ProviderFrame::Reply(Box::new(FinalResponse {
        parts,
        finish: Some(finish),
        route: Some(route("p")),
        usage: Some(Usage {
            input: 100,
            output: 5,
            ..Usage::default()
        }),
        ..FinalResponse::default()
    }))
}
fn delta(text: &str) -> ProviderFrame {
    ProviderFrame::Event(StreamEvent::TextDelta {
        index: 0,
        text: text.into(),
    })
}
fn call(id: &str, name: &str, input: Value) -> Part {
    Content::ToolCall(ToolCall {
        id: id.into(),
        name: name.into(),
        input,
    })
    .into()
}
/// The provider layer drops the attempt and asks again in the same stream.
fn retry(attempt: usize) -> ProviderFrame {
    ProviderFrame::Retry(Box::new(vis_engine::driver::Retry {
        reason: "stream-truncated".into(),
        message: "The stream ended.".into(),
        model: "model".into(),
        attempt,
        max_retries: 3,
        delay_ms: 1000,
    }))
}
fn terminal(result: RunResult) -> vis_engine::reducer::Outcome {
    let RunResult::Terminal(outcome) = result else {
        panic!("expected terminal")
    };
    outcome
}

#[derive(Debug)]
struct Snapshot;
impl Policy for Snapshot {
    fn utilization(&self) -> Option<Value> {
        Some(
            json!({"auto_compress_above":200000,"model_input_limit":200000,"latest_measured_input_tokens":100}),
        )
    }
}

#[test]
fn streamed_turn_persists_before_terminal_and_uses_utf16() {
    let host = Scripted::new(vec![Script::Frames(vec![
        delta(" "),
        delta("a😀"),
        delta("b"),
        finish(parts(" a😀b"), FinishReason::Stop),
    ])]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Snapshot), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.content[0]["markdown"], "a😀b");
    let events = host.events.borrow();
    assert_eq!(
        events.iter().map(|e| e.kind).collect::<Vec<_>>(),
        [
            "turn.started",
            "turn.progress",
            "step.updated",
            "step.text",
            "step.text",
            "turn.progress",
            "chunk.response-parse",
            "step.updated",
            "turn.completed",
            "context.updated"
        ]
    );
    // A blank first chunk starts no text. Offsets count UTF-16 units.
    assert_eq!(events[3].payload["text"], " a😀");
    assert_eq!(events[3].payload["offset"], 0);
    assert_eq!(events[4].payload["offset"], 4);
    assert_eq!(events[4].payload["text"], "b");
    assert_eq!(events[7].payload["step"]["status"], "done");
    assert!(events[7].payload["step"].get("assistant_prose").is_none());
    assert_eq!(events[8].payload["status"], "completed");
    assert_eq!(events[8].payload["steps"][0]["status"], "done");
    let order = host.order.borrow();
    assert!(
        order.iter().position(|v| *v == "store.end")
            < order.iter().position(|v| *v == "turn.completed")
    );
}

#[test]
fn turn_started_shows_the_folded_paste() {
    // User report: a pasted block showed in full in the Companion while its turn ran.
    let shown = "Look:\n````vis-paste\n[Pasted #1: 2 lines, 7B]\nab\ncd\n````";
    let host = Scripted::new(vec![reply("ok")]);
    let plan = plan_for(json!({"request":"Look:\nab\ncd","display_request":shown}));
    run_ready(run_turn(host.ports(&Snapshot), plan, &Cancel::default())).unwrap();
    let events = host.events.borrow();
    assert_eq!(events[0].kind, "turn.started");
    assert_eq!(events[0].payload["request"], shown);
    assert_eq!(events[0].payload["display_request"], shown);
}

#[derive(Debug)]
struct TypedPresentation;
impl Policy for TypedPresentation {
    fn expose_reply_prose(&self) -> bool {
        false
    }

    async fn presentation(&self, _: &FinalResponse) -> Option<Vec<Value>> {
        Some(vec![
            json!({"id":"speech","type":"conversation","phase":"answer","text":"Ready."}),
            json!({"id":"screen","type":"visual","markdown":"**Details**"}),
        ])
    }
}

#[test]
fn typed_reply_publishes_only_the_complete_presentation() {
    let partial = r#"{"type":"conversation"#;
    let speech = r#"{"type":"conversation","phase":"answer","text":"Ready."}"#;
    let screen = r#"{"type":"visual","markdown":"**Details**"}"#;
    let mut tool_reply = parts(partial);
    tool_reply.push(call("a", "do", json!({"src":"once"})));
    let host = Scripted::new(vec![
        Script::Frames(vec![
            delta(partial),
            retry(1),
            delta(partial),
            finish(tool_reply, FinishReason::ToolCalls),
        ]),
        Script::Frames(vec![
            delta(speech),
            delta("\n"),
            delta(screen),
            finish(parts(&format!("{speech}\n{screen}")), FinishReason::Stop),
        ]),
    ]);
    host.results.borrow_mut().push_back(ToolResult::default());
    let outcome = terminal(
        run_ready(run_turn(
            host.ports(&TypedPresentation),
            plan(),
            &Cancel::default(),
        ))
        .unwrap(),
    );
    assert_eq!(outcome.content[0]["text"], "Ready.");
    assert_eq!(outcome.content[1]["markdown"], "**Details**");
    let events = host.events.borrow();
    assert!(!events.iter().any(|e| e.kind == "step.text"));
    let steps = closed_steps(&events);
    assert!(steps[0].get("assistant_prose").is_none());
    assert!(steps[0].get("presentation_content").is_none());
    assert_eq!(steps[1]["presentation_content"], json!(outcome.content));
}

// A stream replay after output.
#[test]
fn retries_partial_output_only_and_never_admits_partial_tool_input() {
    let host = Scripted::new(vec![Script::Frames(vec![
        delta("discard"),
        retry(1),
        ProviderFrame::Event(StreamEvent::ToolCallDelta {
            index: 0,
            arguments: "{\"x\":".into(),
        }),
        retry(2),
        ProviderFrame::Event(StreamEvent::ThinkingDelta {
            index: 0,
            text: "discard again".into(),
        }),
        retry(3),
        finish(parts("done"), FinishReason::Stop),
    ])]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(host.requests.borrow().len(), 1);
    assert!(host.invocations.borrow().is_empty());
    assert_eq!(result.content[0]["markdown"], "done");
    assert_eq!(result.iteration_count, 1);
    assert_retry_clears_the_step(&host.events.borrow(), 3);
}

/// Before each provider retry the step has no partial text, and its next text starts at 0.
fn assert_retry_clears_the_step(events: &[Event], count: usize) {
    let retries: Vec<_> = events
        .iter()
        .enumerate()
        .filter(|(_, event)| event.payload["progress"] == "provider-retry")
        .collect();
    assert_eq!(retries.len(), count);
    let mut held = json!({});
    let mut attempts = retries.iter();
    for (at, event) in events.iter().enumerate() {
        match event.kind {
            "step.updated" => held = event.payload["step"].clone(),
            "step.text" => {
                assert_eq!(event.payload["base_revision"], held["revision"]);
                held["revision"] = event.payload["revision"].clone();
                let field = event.payload["field"].as_str().unwrap();
                let text = held[field].as_str().unwrap_or_default().to_owned();
                assert_eq!(event.payload["offset"], text.encode_utf16().count());
                held[field] = json!(text + event.payload["text"].as_str().unwrap());
            }
            "turn.progress" if event.payload["progress"] == "provider-retry" => {
                assert_eq!(attempts.next().unwrap().0, at);
                assert_eq!(held["status"], "running");
                for key in ["thinking", "assistant_prose"] {
                    assert!(matches!(held[key].as_str(), None | Some("")), "{held}");
                }
                assert_eq!(held["blocks"], json!([]));
                for key in ["attempt", "max_retries", "delay_ms"] {
                    assert!(event.payload[key].is_u64(), "{key}");
                }
                assert!(event.payload["error"]["message"].is_string());
            }
            _ => (),
        }
    }
    assert_eq!(held["status"], "done");
}

#[test]
fn a_provider_retry_clears_the_step_before_it_says_why() {
    let host = Scripted::new(vec![Script::Frames(vec![
        delta("partial"),
        retry(1),
        delta("done"),
        finish(parts("done"), FinishReason::Stop),
    ])]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.content[0]["markdown"], "done");
    let events = host.events.borrow();
    assert_retry_clears_the_step(&events, 1);
    let cleared = events
        .iter()
        .position(|event| event.payload["step"]["assistant_prose"] == "")
        .unwrap();
    let notice = &events[cleared + 1].payload;
    let expected = json!({"progress":"provider-retry","reason":"stream-truncated",
        "model":"model","attempt":1,"max_retries":3,"delay_ms":1000,
        "error":{"type":"llm.routing/provider-retry","message":"The stream ended."}});
    for (key, value) in expected.as_object().unwrap() {
        assert_eq!(&notice[key], value, "{key}");
    }
}

#[test]
fn reasoning_only_and_content_filter_do_not_retry() {
    for (frames, _label) in [
        (
            vec![ProviderFrame::Event(StreamEvent::ThinkingDelta {
                index: 0,
                text: "thinking".into(),
            })],
            "reasoning",
        ),
        (
            vec![
                delta("visible"),
                ProviderFrame::Failure(StreamFailure {
                    code: Some("content_filter".into()),
                    message: "content filter".into(),
                    status: None,
                    reached_output: true,
                }),
            ],
            "filter",
        ),
    ] {
        let host = Scripted::new(vec![Script::Frames(frames)]);
        let result = terminal(
            run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap(),
        );
        assert_eq!(result.status, Status::Failed);
        assert_eq!(host.requests.borrow().len(), 1);
        assert!(
            result.content[0]["code"]
                .as_str()
                .unwrap()
                .starts_with("provider_")
        );
    }
}

#[test]
fn stop_during_retry_drops_visible_text_and_late_tool_result_is_not_published() {
    let stop = Cancel::default();
    let host = Scripted::new(vec![Script::Wait(vec![delta("discard this"), retry(1)])]);
    let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &stop));
    let mut cx = Context::from_waker(Waker::noop());
    assert_eq!(turn.as_mut().poll(&mut cx), Poll::Pending);
    stop.stop();
    let Poll::Ready(Ok(result)) = turn.as_mut().poll(&mut cx) else {
        panic!("stop wakes wait")
    };
    let outcome = terminal(result);
    assert_eq!(outcome.status, Status::Cancelled);
    assert!(outcome.content.is_empty());
    assert_eq!(host.requests.borrow().len(), 1);

    let stop = Cancel::default();
    let host = Scripted {
        wait_tool: true,
        ..Scripted::new(vec![Script::Frames(vec![finish(
            vec![call("a", "do", json!({"src":"once"}))],
            FinishReason::ToolCalls,
        )])])
    };
    let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &stop));
    assert_eq!(turn.as_mut().poll(&mut cx), Poll::Pending);
    stop.stop();
    let Poll::Ready(Ok(result)) = turn.as_mut().poll(&mut cx) else {
        panic!("stop wakes tool")
    };
    assert_eq!(terminal(result).status, Status::Cancelled);
    assert_eq!(host.invocations.borrow().len(), 1);
    let blocks = sent_blocks(&host.events.borrow());
    assert!(blocks.iter().all(|block| block["status"] == "running"));
    let events = host.events.borrow();
    let [step] = &*closed_steps(&events) else {
        panic!("one closed step")
    };
    assert_eq!(step["status"], "cancelled");
    assert_eq!(step["blocks"][0]["status"], "cancelled");
    let end = events.last().unwrap();
    assert_eq!(end.kind, "turn.cancelled");
    assert_eq!(
        end.payload["steps"],
        json!([vis_engine::step_view::revision_of(step)])
    );
    // The journal has the closed step before the end of the turn.
    let records = host.records.borrow();
    let kept = records.iter().rev().find_map(|record| match record {
        Record::View(view) => Some(view),
        _ => None,
    });
    assert_eq!(kept.map(|view| &**view), Some(step));
}

fn two_calls() -> Script {
    Script::Frames(vec![finish(
        vec![
            call("a", "do", json!({"src":"first"})),
            call("b", "do", json!({"src":"second"})),
        ],
        FinishReason::ToolCalls,
    )])
}

/// The block of a call that never ran: no times, only what the reply had.
fn assert_never_ran(step: &Value, status: &str) {
    assert_eq!(step["blocks"].as_array().unwrap().len(), 2, "{step}");
    let block = &step["blocks"][1];
    let id = format!("{}:1", step["id"].as_str().unwrap());
    let expected = json!({"id":id,"index":1,"status":status,"code":"second",
        "tool_call_id":"b","display_language":"example"});
    for (key, value) in expected.as_object().unwrap() {
        assert_eq!(&block[key], value, "{key}");
    }
    for key in ["started_at", "duration_ms", "error", "stdout"] {
        assert_eq!(block.get(key), None, "{key}");
    }
}

#[test]
fn a_stopped_batch_keeps_the_calls_that_never_ran() {
    for (parks, status) in [(false, "cancelled"), (true, "interrupted")] {
        let stop = Cancel::default();
        let host = Scripted {
            wait_tool: true,
            ..Scripted::new(vec![two_calls()])
        };
        let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &stop));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(turn.as_mut().poll(&mut cx).is_pending());
        // An open step shows only the calls that started.
        assert!(
            sent_blocks(&host.events.borrow())
                .iter()
                .all(|block| block["index"] == 0)
        );
        if parks {
            stop.force_park();
        } else {
            stop.stop();
        }
        assert!(turn.as_mut().poll(&mut cx).is_ready());
        assert_eq!(host.invocations.borrow().len(), 1);
        let events = host.events.borrow();
        let [step] = &*closed_steps(&events) else {
            panic!("one closed step")
        };
        assert_eq!(step["status"], status);
        assert_eq!(step["blocks"][0]["status"], status);
        assert_never_ran(step, status);
        assert_eq!(
            saved_results(&host),
            [
                (Some(Unfinished::Interrupted), false),
                (Some(Unfinished::NotRun), false)
            ]
        );
    }
}

#[test]
fn a_fatal_result_keeps_the_calls_that_never_ran() {
    let host = Scripted::new(vec![two_calls()]);
    host.results.borrow_mut().push_back(ToolResult {
        error: Some("The runtime stopped.".into()),
        fatal: true,
        ..ToolResult::default()
    });
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    assert_eq!(host.invocations.borrow().len(), 1);
    let step = closed_steps(&host.events.borrow()).remove(0);
    assert_eq!(step["blocks"][0]["status"], "failed");
    assert_never_ran(&step, "cancelled");
    // The model gets both calls: the one that failed and the one that never ran.
    assert_eq!(
        saved_results(&host),
        [(None, true), (Some(Unfinished::NotRun), false)]
    );
}

/// The provider bills a complete reply, so its step stays.
#[test]
fn a_stop_after_the_reply_keeps_its_calls_and_usage() {
    struct Late;
    impl Policy for Late {
        async fn accepted_reply(&self, _: &CallRequest, _: &FinalResponse) {
            pending().await
        }
    }
    for (parks, script, calls, text) in [
        (false, two_calls(), 2, ""),
        (true, two_calls(), 2, ""),
        (false, reply("The answer."), 0, "The answer."),
        // The resumed turn asks again: a request must not end with a cut answer.
        (true, reply("The answer."), 0, ""),
    ] {
        let stop = Cancel::default();
        let host = Scripted::new(vec![script]);
        let mut turn = pin!(run_turn(host.ports(&Late), plan(), &stop));
        let mut cx = Context::from_waker(Waker::noop());
        assert!(turn.as_mut().poll(&mut cx).is_pending());
        if parks {
            stop.force_park();
        } else {
            stop.stop();
        }
        assert!(turn.as_mut().poll(&mut cx).is_ready());
        assert!(host.invocations.borrow().is_empty());
        assert_eq!(
            saved_results(&host),
            vec![(Some(Unfinished::NotRun), false); calls]
        );
        let records = host.records.borrow();
        let step = records
            .iter()
            .find_map(|record| match record {
                Record::Step(step) => Some(step),
                _ => None,
            })
            .unwrap();
        assert_eq!(step.usage.as_ref().unwrap().input, 100);
        assert_eq!(step.assistant_prose.as_deref().unwrap_or_default(), text);
        assert_eq!(step.replay(None, None).is_empty(), parks && calls == 0);
    }
}

/// How each call of the only saved step ended, and if it has an error of its own.
fn saved_results(host: &Scripted) -> Vec<(Option<Unfinished>, bool)> {
    let records = host.records.borrow();
    let steps: Vec<_> = records
        .iter()
        .filter_map(|record| match record {
            Record::Step(step) => Some(step),
            _ => None,
        })
        .collect();
    let [step] = steps[..] else {
        panic!("one saved step")
    };
    step.forms
        .iter()
        .map(|form| (form.result.unfinished, form.result.error.is_some()))
        .collect()
}

#[test]
fn plain_prose_has_separate_live_and_saved_ids() {
    struct Ids(Cell<u32>);
    impl Policy for Ids {
        fn answer_block_id(&self) -> Option<String> {
            let id = self.0.get() + 1;
            self.0.set(id);
            Some(format!("answer-{id}"))
        }
    }
    let host = Scripted::new(vec![reply("The reply.")]);
    let result = terminal(
        run_ready(run_turn(
            host.ports(&Ids(Cell::new(0))),
            plan(),
            &Cancel::default(),
        ))
        .unwrap(),
    );
    assert_eq!(result.content[0]["id"], "answer-2");
    let events = host.events.borrow();
    let end = events.iter().find(|e| e.kind == "turn.completed").unwrap();
    assert_eq!(end.payload["content"], json!(result.content));
    let records = host.records.borrow();
    let saved = records
        .iter()
        .find_map(|record| match record {
            Record::End { outcome, .. } => Some(&outcome.content[0]),
            _ => None,
        })
        .unwrap();
    assert_eq!(saved["id"], "answer-1");
    assert_eq!(saved["markdown"], result.content[0]["markdown"]);
}

#[test]
fn saved_progress_prose_is_separate_from_the_final_answer() {
    let mut commentary = parts("I will check.");
    commentary.push(call("first", "py3", json!({"code":"print(1)"})));
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(commentary, FinishReason::ToolCalls)]),
        reply("The reply."),
    ]);
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    let records = host.records.borrow();
    let prose = records.iter().filter_map(|record| match record {
        Record::Step(step) => Some(step.assistant_prose.as_deref()),
        _ => None,
    });
    assert_eq!(prose.collect::<Vec<_>>(), [Some("I will check."), None]);
}

#[test]
fn stop_during_compaction_skips_dispatch() {
    struct Waiting;
    impl Policy for Waiting {
        async fn compact_before_send(
            &self,
            _: &dyn Provider,
            _: &mut CallRequest,
        ) -> Result<(), RunError> {
            pending().await
        }
    }
    let cancel = Cancel::default();
    let host = Scripted::new(vec![Script::Wait(Vec::new())]);
    let mut turn = pin!(run_turn(host.ports(&Waiting), plan(), &cancel));
    let mut cx = Context::from_waker(Waker::noop());
    assert_eq!(turn.as_mut().poll(&mut cx), Poll::Pending);
    cancel.stop();
    let Poll::Ready(Ok(result)) = turn.as_mut().poll(&mut cx) else {
        panic!("stop wakes compaction")
    };
    assert_eq!(terminal(result).status, Status::Cancelled);
    assert!(host.requests.borrow().is_empty());
}

#[test]
fn stop_while_provider_waits_does_not_run_tools() {
    let cancel = Cancel::default();
    let host = Scripted::new(vec![Script::Wait(Vec::new())]);
    let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &cancel));
    let mut cx = Context::from_waker(Waker::noop());
    assert_eq!(turn.as_mut().poll(&mut cx), Poll::Pending);
    cancel.stop();
    let Poll::Ready(Ok(result)) = turn.as_mut().poll(&mut cx) else {
        panic!("stop wakes stream")
    };
    let outcome = terminal(result);
    assert_eq!(outcome.status, Status::Cancelled);
    assert_eq!(outcome.iteration_count, 0);
    assert!(host.invocations.borrow().is_empty());
}

#[test]
fn cancelled_form_reports_activity_before_the_turn_terminal() {
    let receipt: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/activity-cancelled.json"
    ))
    .unwrap();
    let activity = receipt[1]["projection"].clone();
    let host = Scripted {
        wait_tool: true,
        cancelled_projection: Some(activity.clone()),
        ..Scripted::new(vec![Script::Frames(vec![finish(
            vec![call("a", "do", json!({"src":"waiting"}))],
            FinishReason::ToolCalls,
        )])])
    };
    let cancel = Cancel::default();
    let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &cancel));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(turn.as_mut().poll(&mut cx).is_pending());
    cancel.stop();
    let Poll::Ready(Ok(result)) = turn.as_mut().poll(&mut cx) else {
        panic!("stop wakes the form")
    };
    assert_eq!(terminal(result).status, Status::Cancelled);
    let events = host.events.borrow();
    let at = events
        .iter()
        .position(|event| {
            event.kind == "block.updated" && event.payload["block"]["activity"] == activity
        })
        .unwrap();
    let closed = events
        .iter()
        .position(|event| {
            event.kind == "step.updated" && event.payload["step"]["status"] == "cancelled"
        })
        .unwrap();
    let end = events
        .iter()
        .position(|event| event.kind == "turn.cancelled")
        .unwrap();
    let step = &events[closed].payload["step"];
    assert_eq!(step["blocks"][0]["status"], "cancelled");
    assert_eq!(step["blocks"][0]["activity"], activity);
    assert!(at < closed && closed < end);
    let order = host.order.borrow();
    assert!(
        order.iter().rposition(|v| *v == "store.view")
            < order.iter().position(|v| *v == "store.end")
    );
}

#[test]
fn drain_interrupts_provider_wait_without_landing_a_terminal() {
    let cancel = Cancel::default();
    let host = Scripted::new(vec![Script::Wait(Vec::new())]);
    let mut turn = pin!(run_turn(host.ports(&Ordinary), plan(), &cancel));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(turn.as_mut().poll(&mut cx).is_pending());
    cancel.force_park();
    assert_eq!(
        turn.as_mut().poll(&mut cx),
        Poll::Ready(Ok(RunResult::Parked {
            iterations: 0,
            clean: false
        }))
    );
    assert!(
        host.events
            .borrow()
            .iter()
            .all(|e| !matches!(e.kind, "turn.completed" | "turn.failed" | "turn.cancelled"))
    );
}

// Retain tool pairs when switching route, drop only foreign thinking.
#[test]
fn complete_calls_run_in_order_even_with_duplicates_and_end_finish() {
    let mut mixed = parts("Doing two tasks.");
    mixed.push(
        Content::Thinking {
            text: "private".into(),
            signature: Some("sig".into()),
            redacted: false,
        }
        .into(),
    );
    mixed.push(call(
        "a",
        "do",
        json!({":src":"first","items":[{":from":"ok","leaked":"</antmlparameter>"}]}),
    ));
    mixed.push(call("a", "do", json!({"src":"second"})));
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(mixed, FinishReason::Stop)]),
        reply("done"),
    ]);
    host.results.borrow_mut().extend([
        ToolResult {
            stdout: Some("first output".into()),
            ..ToolResult::default()
        },
        ToolResult {
            stdout: Some("second output".into()),
            ..ToolResult::default()
        },
    ]);
    let mut plan = plan();
    plan.selected_route = Some(route("different"));
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan, &Cancel::default())).unwrap());
    assert_eq!(result.iteration_count, 2);
    let calls = host.invocations.borrow();
    assert_eq!(
        calls.iter().map(|c| c.source.as_str()).collect::<Vec<_>>(),
        ["first", "second"]
    );
    assert_eq!(calls[0].call.input["items"], json!([{"from":"ok"}]));
    let requests = host.requests.borrow();
    let messages = &requests[1].request.messages;
    assert!(
        !messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| matches!(p.content, Content::Thinking { .. }))
    );
    let results = &messages.last().unwrap().parts;
    assert_eq!(results.len(), 2);
    assert!(
        matches!(&results[0].content,Content::ToolResult{id,text,is_error:false} if id=="a"&&text=="# t1/i1\nfirst output")
    );
    assert!(
        matches!(&results[1].content,Content::ToolResult{id,text,is_error:false} if id=="a"&&text=="# t1/i1\nsecond output")
    );
}

#[test]
fn guarded_turn_inspects_masked_results_and_invalidates_encoded_history() {
    use vis_gateway_core::{
        services::ApiFuture,
        turns::{Inspection, Turns},
    };
    struct Inspector;
    impl Turns for Inspector {
        fn inspect_tool<'a>(&'a self, sid: &'a str, text: &'a str) -> ApiFuture<'a, Inspection> {
            assert_eq!((sid, text), ("s", "masked"));
            Box::pin(async { Ok(Inspection::Withhold) })
        }
    }
    let host = Scripted::new(vec![reply("done")]);
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    let mut call = host.requests.borrow_mut().pop().unwrap();
    call.request_mut().messages = vec![vis_llm_providers::canonical::Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id: "c".into(),
                text: "raw".into(),
                is_error: false,
            }
            .into(),
        ],
    )];
    call.history = Some(vis_engine::driver::SettledHistory {
        estimate: vis_engine::request_health::HistoryEstimate::default().at(0),
        chat: None,
        fingerprints: None,
    });
    let retry = call.clone();
    run_ready(call.guard(&Inspector, "s", false, |call| {
        if let Content::ToolResult { text, .. } =
            &mut call.request_mut().messages[0].parts[0].content
        {
            *text = "masked".into();
        }
    }))
    .unwrap();
    assert!(call.history.is_none());
    assert!(retry.history.is_some());
    assert!(
        matches!(&call.request.messages[0].parts[0].content, Content::ToolResult {is_error:true,text,..} if text != "masked")
    );
    assert!(
        matches!(&retry.request.messages[0].parts[0].content, Content::ToolResult {is_error:false,text,..} if text == "raw")
    );
}

#[test]
fn wrong_tool_never_runs_and_the_error_is_available_on_the_next_request() {
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(
            vec![call("a", "unavailable", json!({"src":"bad"}))],
            FinishReason::ToolCalls,
        )]),
        reply("done"),
    ]);
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    assert!(host.invocations.borrow().is_empty());
    let blocks = sent_blocks(&host.events.borrow());
    assert!(blocks.iter().all(|block| block["status"] != "running"));
    assert!(
        blocks
            .iter()
            .any(|block| block["error"] == "Use the session tool do.")
    );
    let req = host.requests.borrow();
    // The failed call stays a native pair, so the model sees its own call.
    let [.., called, result] = &req[1].request.messages[..] else {
        panic!("a call and its result")
    };
    assert!(matches!(&called.parts[0].content,Content::ToolCall(call) if call.id == "a"));
    assert!(
        matches!(&result.parts[0].content,Content::ToolResult {id,text,is_error:true} if id == "a" && text.contains("Use the session tool do."))
    );
}

#[derive(Debug, Default)]
struct Gate(Cell<u64>);
impl Policy for Gate {
    async fn answer_gate(&self, _: &[Value]) -> AnswerGate {
        let count = self.0.get();
        self.0.set(count + 1);
        if count == 0 {
            AnswerGate::Continue {
                input: vec![text_message(Role::User, "Correct the answer.")],
                is_progress: false,
            }
        } else {
            AnswerGate::Suspend
        }
    }
}

#[test]
fn rejected_answer_has_corrective_input_and_suspension_is_a_completed_event() {
    let host = Scripted::new(vec![reply("first"), reply("ask the person")]);
    let result = terminal(
        run_ready(run_turn(
            host.ports(&Gate::default()),
            plan(),
            &Cancel::default(),
        ))
        .unwrap(),
    );
    assert_eq!(result.status, Status::Suspended);
    assert!(host.invocations.borrow().is_empty());
    assert_eq!(
        host.requests.borrow()[1].request.messages.last(),
        Some(&text_message(Role::User, "Correct the answer."))
    );
    let events = host.events.borrow();
    assert_eq!(events.last().unwrap().kind, "turn.completed");
    assert_eq!(events.last().unwrap().payload["status"], "suspended");
}

#[test]
fn empty_replies_stop_the_turn() {
    let host = Scripted::new(vec![reply(""), reply("  "), reply("")]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Failed);
    assert_eq!(result.iteration_count, 3);
    assert_eq!(
        result.content[0]["markdown"],
        "The model returned empty replies repeatedly, so the turn was stopped."
    );
}

fn failure(kind: vis_llm_providers::error::FailureKind) -> vis_engine::provider_failure::Failure {
    use vis_llm_providers::error::{Evidence, classify};
    let stream = StreamFailure {
        code: None,
        message: "A provider failure".into(),
        status: None,
        reached_output: false,
    };
    let classification = classify(
        &Evidence {
            kind: Some(kind),
            ..Evidence::from(&stream)
        },
        42,
    );
    vis_engine::provider_failure::Failure {
        stream,
        classification,
        recovery: Default::default(),
    }
}

fn cut(parts: Vec<Part>) -> Script {
    Script::Frames(vec![finish(parts, FinishReason::MaxTokens)])
}

fn cut_calls(code: &str) -> Script {
    cut(vec![
        call("a", "do", json!({"src":"first"})),
        call("b", "do", json!({"src":code})),
    ])
}

#[test]
fn a_call_with_bad_arguments_gets_an_error_result_and_the_turn_goes_on() {
    let ProviderFrame::Reply(mut bad) = finish(
        vec![
            call("a", "do", json!({})),
            call("b", "do", json!({"src":"good"})),
        ],
        FinishReason::ToolCalls,
    ) else {
        unreachable!()
    };
    bad.continuation
        .broken_calls
        .insert("a".into(), "Not JSON. You sent:\n{\"src\":".into());
    let host = Scripted::new(vec![
        Script::Frames(vec![ProviderFrame::Reply(bad)]),
        reply("done"),
    ]);
    host.results.borrow_mut().push_back(ToolResult::default());
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Completed);
    let ran: Vec<_> = host
        .invocations
        .borrow()
        .iter()
        .map(|call| call.source.clone())
        .collect();
    assert_eq!(ran, ["good"]);
    let text = last_tool_text(&host.requests.borrow()[1]);
    assert!(text.contains("You sent:\n{\"src\":"), "{text}");
}

#[test]
fn a_cut_reply_never_runs_its_calls_and_the_turn_goes_on() {
    let host = Scripted::new(vec![cut_calls("second"), reply("done")]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Completed);
    assert!(host.invocations.borrow().is_empty());
    let step = closed_steps(&host.events.borrow()).remove(0);
    assert_eq!(step["status"], "failed");
    assert_never_ran(&step, "cancelled");
    assert_eq!(step["blocks"][0]["status"], "cancelled");
    assert_eq!(step["blocks"][0].get("started_at"), None);
    // The model gets one result for each call, in order.
    let text = last_tool_text(&host.requests.borrow()[1]);
    assert_eq!(text.matches("was not run").count(), 2, "{text}");
    let requests = host.requests.borrow();
    let messages = &requests[1].request.messages;
    let results = &messages.last().unwrap().parts;
    assert!(
        results
            .iter()
            .all(|part| matches!(part.content, Content::ToolResult { is_error: true, .. }))
    );
    let sent = serde_json::to_string(messages).unwrap();
    assert!(sent.contains("first") && sent.contains("second"), "{sent}");
}

#[test]
fn a_cut_answer_is_asked_again_once_and_is_never_the_answer() {
    let host = Scripted::new(vec![cut(parts("Half an")), reply("Whole.")]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Completed);
    assert_eq!(result.content[0]["markdown"], "Whole.");
    let step = closed_steps(&host.events.borrow()).remove(0);
    assert_eq!(step["status"], "failed");
    assert_eq!(step["assistant_prose"], "Half an");
    assert!(
        step["error"]["message"]
            .as_str()
            .unwrap()
            .contains("output token limit")
    );
    let requests = host.requests.borrow();
    let [.., partial, notice] = &requests[1].request.messages[..] else {
        panic!("the partial reply and the notice")
    };
    assert_eq!(partial.role, Role::Assistant);
    assert_eq!(notice.role, Role::User);
    assert_eq!(requests[1].request.max_tokens, None);

    // The second cut in a row ends the turn, also without any text.
    let host = Scripted::new(vec![cut(parts("Half an")), cut(Vec::new())]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!((result.status, result.iteration_count), (Status::Failed, 2));
    assert_eq!(result.content[0]["code"], "output_budget_exhausted");
}

#[test]
fn cut_replies_in_a_row_end_the_turn() {
    let host = Scripted::new(vec![cut_calls("1"), cut_calls("2"), cut_calls("3")]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!((result.status, result.iteration_count), (Status::Failed, 3));
    assert_eq!(result.content[0]["code"], "output_budget_exhausted");
    assert!(host.invocations.borrow().is_empty());
}

#[test]
fn accepted_reply_reads_the_prepared_request_and_never_pollutes_the_projection() {
    fn prepared(request: &CallRequest) -> usize {
        request
            .request
            .messages
            .iter()
            .flat_map(|message| &message.parts)
            .filter(|part| matches!(&part.content, Content::Text { text } if text == "prepared"))
            .count()
    }
    /// Preparation appends parts that belong to this send only: replay images and pressure.
    struct Prepared(RefCell<Vec<usize>>);
    impl Policy for Prepared {
        async fn provider_request(
            &self,
            mut request: CallRequest,
        ) -> Result<CallRequest, RunError> {
            request
                .request_mut()
                .messages
                .push(text_message(Role::User, "prepared"));
            Ok(request)
        }
        async fn accepted_reply(&self, request: &CallRequest, _: &FinalResponse) {
            self.0.borrow_mut().push(prepared(request));
        }
    }
    let policy = Prepared(RefCell::default());
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(
            vec![call("a", "do", json!({"src":"ready"}))],
            FinishReason::ToolCalls,
        )]),
        reply("done"),
    ]);
    host.results.borrow_mut().push_back(ToolResult {
        stdout: Some("ok".into()),
        ..ToolResult::default()
    });
    let result =
        terminal(run_ready(run_turn(host.ports(&policy), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.iteration_count, 2);
    // The accepted reply sees what the provider saw, once per send.
    assert_eq!(&*policy.0.borrow(), &[1, 1]);
    // The next send replays the logical projection, so the part is never accumulated.
    let requests = host.requests.borrow();
    assert_eq!(requests.len(), 2);
    assert!(requests.iter().all(|request| prepared(request) == 1));
    assert!(requests[0].request.messages.len() < requests[1].request.messages.len());
}

#[test]
fn ordinary_overflow_folds_only_settled_tool_pairs() {
    let tool = |id| {
        Script::Frames(vec![finish(
            vec![call(id, "do", json!({"src":"ready"}))],
            FinishReason::ToolCalls,
        )])
    };
    let mut error = failure(vis_llm_providers::error::FailureKind::ContextOverflow);
    error.recovery.reported_input = Some(272105);
    error.recovery.reported_limit = Some(272000);
    let host = Scripted::new(vec![
        tool("old"),
        tool("new"),
        Script::Frames(vec![ProviderFrame::Classified(Box::new(error))]),
        reply("done"),
    ]);
    for stdout in ["x".repeat(8000), "recent".into()] {
        host.results.borrow_mut().push_back(ToolResult {
            stdout: Some(stdout),
            ..ToolResult::default()
        });
    }
    let mut plan = plan();
    let mut fact = text_message(Role::User, "App · review: open");
    fact.parts.mark_context(1);
    let gist = text_message(Role::User, "# ⋯ folded t1/i2 · keep this gist");
    let base = std::sync::Arc::make_mut(&mut plan.base);
    base.messages.insert(0, gist.clone());
    base.messages.push(fact.clone());
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan, &Cancel::default())).unwrap());
    assert_eq!(host.requests.borrow().len(), 4);
    assert_eq!(result.iteration_count, 3);
    let requests = host.requests.borrow();
    let refused = &requests[2].request.messages;
    let retry = &requests[3].request.messages;
    assert_eq!(retry[..3], [gist, text_message(Role::User, "Hello"), fact]);
    assert_eq!(
        retry[3],
        text_message(
            Role::User,
            vis_engine::fold::transport_gist(vis_engine::fold::TransportReason::Overflow, 0, 1, 1)
        )
        .with_kind(MessageKind::EmergencyExcerpt)
    );
    assert_eq!(refused[4].parts.result_scope(), Some((1, 1)));
    assert_eq!(retry[5].parts.result_scope(), Some((1, 2)));
    assert_eq!(retry[4..], refused[5..]);
    assert_eq!(host.invocations.borrow().len(), 2);
}

#[test]
fn unmeasured_overflow_retries_even_when_user_input_exceeds_half_the_request() {
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(
            vec![call("old", "do", json!({"src":"ready"}))],
            FinishReason::ToolCalls,
        )]),
        Script::Frames(vec![ProviderFrame::Failure(
            vis_llm_providers::canonical::StreamFailure {
                code: Some("context_length_exceeded".into()),
                message: "Input exceeds the context window.".into(),
                status: None,
                reached_output: false,
            },
        )]),
        reply("done"),
    ]);
    host.results.borrow_mut().push_back(ToolResult {
        stdout: Some("x".repeat(2000)),
        ..ToolResult::default()
    });
    let mut plan = plan();
    let user = text_message(Role::User, "keep".repeat(2000));
    std::sync::Arc::make_mut(&mut plan.base).messages = vec![user.clone()];
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan, &Cancel::default())).unwrap());
    let requests = host.requests.borrow();
    assert_eq!(requests.len(), 3);
    assert_eq!(requests[2].request.messages[0], user);
    assert_eq!(result.iteration_count, 2);
    assert_eq!(host.invocations.borrow().len(), 1);
}

struct Overflow;
impl Policy for Overflow {
    async fn compact_before_send(
        &self,
        _: &dyn Provider,
        request: &mut CallRequest,
    ) -> Result<(), RunError> {
        assert_eq!(request.attempt, 0);
        request.request_mut().messages = vec![text_message(Role::User, "Compacted")];
        Ok(())
    }
    fn before_send(&self, request: &CallRequest) {
        if request.attempt == 0 {
            assert_eq!(
                request.request.messages,
                [text_message(Role::User, "Compacted")]
            );
        }
    }
    fn overflow_size(&self, _: &CallRequest) -> Option<(u64, usize)> {
        Some((100, 4))
    }
    fn overflow_projection(
        &self,
        _: &CallRequest,
        n: usize,
    ) -> Option<(u64, Vec<vis_llm_providers::canonical::Message>)> {
        Some((
            100 - (n as u64) * 20,
            vec![text_message(Role::User, format!("Folded {n}"))],
        ))
    }
}

#[test]
fn context_overflow_uses_smallest_fitting_fold_without_charging_an_iteration() {
    for (input, limit, expected) in [(None, None, "Folded 3"), (Some(155), Some(150), "Folded 1")] {
        let mut error = failure(vis_llm_providers::error::FailureKind::ContextOverflow);
        error.recovery.reported_input = input;
        error.recovery.reported_limit = limit;
        let host = Scripted::new(vec![
            Script::Frames(vec![ProviderFrame::Classified(Box::new(error))]),
            reply("done"),
        ]);
        let result = terminal(
            run_ready(run_turn(host.ports(&Overflow), plan(), &Cancel::default())).unwrap(),
        );
        assert_eq!(result.iteration_count, 1, "{expected}");
        assert_eq!(host.requests.borrow()[1].attempt, 1);
        assert_eq!(
            host.requests.borrow()[1].request.messages,
            [text_message(Role::User, expected)],
            "{input:?} / {limit:?}"
        );
    }
}

#[test]
fn measured_overflow_without_a_fitting_projection_is_terminal() {
    let mut error = failure(vis_llm_providers::error::FailureKind::ContextOverflow);
    error.recovery.reported_input = Some(150);
    error.recovery.reported_limit = Some(10);
    let host = Scripted::new(vec![
        Script::Frames(vec![ProviderFrame::Classified(Box::new(error))]),
        reply("unexpected"),
    ]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Overflow), plan(), &Cancel::default())).unwrap());
    assert_eq!(host.requests.borrow().len(), 1);
    assert_eq!(result.status, Status::Failed);
    assert_eq!(result.content[0]["code"], "provider_context_overflow");
}

#[test]
fn only_a_saved_overflow_projection_can_compact_again() {
    struct RetryPolicy(bool);
    impl Policy for RetryPolicy {
        fn overflow_size(&self, request: &CallRequest) -> Option<(u64, usize)> {
            Overflow.overflow_size(request)
        }
        fn overflow_projection(
            &self,
            request: &CallRequest,
            n: usize,
        ) -> Option<(u64, Vec<vis_llm_providers::canonical::Message>)> {
            Overflow.overflow_projection(request, n)
        }
        async fn compact_overflow(
            &self,
            _: &dyn Provider,
            _: &CallRequest,
            retry: &mut vis_engine::driver::Overflow,
        ) -> Result<(), RunError> {
            retry.committed = self.0;
            Ok(())
        }
    }
    let refused = || {
        Script::Frames(vec![ProviderFrame::Classified(Box::new(failure(
            vis_llm_providers::error::FailureKind::ContextOverflow,
        )))])
    };
    // The policy can produce several smaller projections. A second failure of
    // uncommitted input must still go terminal rather than dropping more work.
    for committed in [false, true] {
        let host = Scripted::new(vec![refused(), refused(), reply("done")]);
        let result = terminal(
            run_ready(run_turn(
                host.ports(&RetryPolicy(committed)),
                plan(),
                &Cancel::default(),
            ))
            .unwrap(),
        );
        assert_eq!(host.requests.borrow().len(), if committed { 3 } else { 2 });
        assert_eq!(result.iteration_count, 1);
        if !committed {
            assert_eq!(result.status, Status::Failed);
            assert_eq!(result.content[0]["code"], "provider_context_overflow");
        } else {
            assert_eq!(result.status, Status::Completed);
        }
        assert!(host.invocations.borrow().is_empty());
    }
}

#[test]
fn replay_guard_compares_the_original_requests_after_tool_steps() {
    struct Frozen;
    impl Policy for Frozen {
        fn project(&self, request: &mut CallRequest) {
            request.request_mut().messages.truncate(1);
            if request.iteration.is_multiple_of(2) {
                request.request_mut().messages[0].parts[0].cache =
                    Some(vis_llm_providers::canonical::CacheTtl::FiveMinutes);
            }
        }
        fn overflow_size(&self, request: &CallRequest) -> Option<(u64, usize)> {
            Overflow.overflow_size(request)
        }
        fn overflow_projection(
            &self,
            request: &CallRequest,
            n: usize,
        ) -> Option<(u64, Vec<vis_llm_providers::canonical::Message>)> {
            Overflow.overflow_projection(request, n)
        }
    }
    let tool = || {
        Script::Frames(vec![finish(
            vec![call("a", "do", json!({"src":"ready"}))],
            FinishReason::ToolCalls,
        )])
    };
    let error = failure(vis_llm_providers::error::FailureKind::ContextOverflow);
    let host = Scripted::new(vec![
        Script::Frames(vec![ProviderFrame::Classified(Box::new(error))]),
        tool(),
        tool(),
    ]);
    host.results
        .borrow_mut()
        .extend([ToolResult::default(), ToolResult::default()]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Frozen), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Failed);
    assert_eq!(host.invocations.borrow().len(), 2);
    assert_eq!(host.requests.borrow().len(), 3);
}

#[test]
fn blank_source_is_rejected_and_valid_sibling_keeps_its_activity() {
    let first = Script::Frames(vec![finish(
        vec![
            call("a", "do", json!({"src":"   "})),
            call("b", "do", json!({"src":"valid"})),
        ],
        FinishReason::ToolCalls,
    )]);
    let host = Scripted::new(vec![first, reply("done")]);
    let activity = json!({"state":"succeeded","counts":{"running":0,"succeeded":0,"failed":0,"cancelled":0},"rows":[]});
    host.results.borrow_mut().push_back(ToolResult {
        activity: Some(activity.clone()),
        ..ToolResult::default()
    });
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    assert_eq!(
        host.invocations
            .borrow()
            .iter()
            .map(|v| v.source.as_str())
            .collect::<Vec<_>>(),
        ["valid"]
    );
    let events = host.events.borrow();
    let blocks = sent_blocks(&events);
    assert!(
        blocks
            .iter()
            .any(|block| block["error"] == "do requires non-blank code.")
    );
    assert!(blocks.iter().any(|block| block["activity"] == activity));
    assert!(host.records.borrow().iter().any(|record|matches!(record,Record::Step(step) if step.forms.get(1).is_some_and(|form|form.result.activity==Some(activity.clone())))));
}

#[test]
fn large_tool_stdout_is_stored_whole_and_replayed_as_an_excerpt() {
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(
            vec![call("block", "do", json!({"src":"set"}))],
            FinishReason::ToolCalls,
        )]),
        reply("done"),
    ]);
    let raw = format!("head {} tail\n", "0123456789abcdef".repeat(65_536));
    host.results.borrow_mut().push_back(ToolResult {
        stdout: Some(raw.clone()),
        ..ToolResult::default()
    });
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    let records = host.records.borrow();
    let step = records
        .iter()
        .find_map(|r| match r {
            Record::Step(step) if !step.forms.is_empty() => Some(step.as_ref()),
            _ => None,
        })
        .expect("saved form");
    assert_eq!(
        step.stored_forms()[0]["stdout"].as_str(),
        Some(raw.as_str())
    );
    assert_eq!(
        vis_engine::step_view::from_step("turn", step)["blocks"][0]["stdout"].as_str(),
        step.forms[0].result.display_stdout().as_deref()
    );

    let requests = host.requests.borrow();
    let model = requests[1]
        .request
        .messages
        .iter()
        .flat_map(|m| &m.parts)
        .find_map(|p| {
            if let Content::ToolResult { text, .. } = &p.content {
                Some(text.as_str())
            } else {
                None
            }
        })
        .expect("model tool result");
    assert!(model.contains("stdout clipped: kept"));
    assert!(model.contains("8192 estimated-token ceiling"));
    assert!(model.contains("head ") && model.ends_with(" tail"));
    assert!(model.len().div_ceil(4) <= 8192 + "# t1/i1\n".len());
    assert!(
        model.len() > 8192,
        "the token estimate prices the excerpt, not bytes"
    );
    let events = host.events.borrow();
    let output = sent_blocks(&events).pop().unwrap();
    assert!(
        output["stdout"]
            .as_str()
            .unwrap()
            .contains("stdout clipped")
    );
}

#[test]
fn runtime_label_reaches_running_events_and_the_saved_form() {
    let fixture = vis_testkit::load_fixture("runtime-block");
    let expected = &fixture["steps"][0]["blocks"][0];
    let raw = format!("{} \r\n", expected["stdout"].as_str().unwrap().trim_end());
    let first = || {
        Script::Frames(vec![finish(
            vec![call("block", "do", json!({"src":"set"}))],
            FinishReason::ToolCalls,
        )])
    };
    for language in [expected["display_language"].as_str(), None] {
        let mut host = Scripted::new(vec![first(), reply("done")]);
        host.display = Some("set\n".into());
        host.results.borrow_mut().push_back(ToolResult {
            stdout: Some(raw.clone()),
            is_repaired: true,
            ..ToolResult::default()
        });
        let mut plan = plan();
        plan.display_language = language.map(str::to_owned);
        run_ready(run_turn(host.ports(&Ordinary), plan, &Cancel::default())).unwrap();
        let check_language = |payload: &Value| {
            assert_eq!(
                payload.get("display_language").and_then(Value::as_str),
                language
            );
            assert_eq!(
                payload.get("display_language").is_some(),
                language.is_some()
            );
        };
        let events = host.events.borrow();
        for payload in sent_blocks(&events) {
            assert_eq!(payload["block_kind"], expected["block_kind"]);
            assert_eq!(payload["scope"], "t1/i1/f1");
            assert!(payload.get("tool_call_id").is_some());
            assert_eq!(
                payload["render_segments"],
                json!([{"kind":"code","source":"set"}])
            );
            check_language(&payload);
            assert_eq!(payload["display_code"], "set\n");
            if payload["status"] != "running" {
                assert_eq!(payload["llm_model"], "model");
                assert_eq!(payload["stdout"], raw.trim_end());
            }
        }
        let progress = &events
            .iter()
            .find(|e| e.kind == "turn.progress" && e.payload["progress"] == "running-block")
            .unwrap()
            .payload;
        check_language(progress);
        let records = host.records.borrow();
        let form = records
            .iter()
            .find_map(|r| match r {
                Record::Step(step) => step.stored_forms().into_iter().next(),
                _ => None,
            })
            .unwrap();
        assert_eq!(form["src"], expected["code"]);
        assert_eq!(form["stdout"], raw);
        assert_eq!(form["block_kind"], expected["block_kind"]);
        assert_eq!(form["scope"], "t1/i1");
        assert_eq!(form["tag"], "observation");
        assert_eq!(form["tool_call_id"], "block");
        assert_eq!(form["llm_model"], "model");
        assert!(form.get("render_segments").is_none());
        check_language(&form);
        assert_eq!(form["display_code"], "set\n");
        assert!(form.get("is_repaired").is_none());
        assert!(form.get("is_timeout").is_none());
    }
}

#[test]
fn a_running_worker_formats_the_display_copy_before_the_block_starts() {
    let first = || {
        Script::Frames(vec![finish(
            vec![call("block", "do", json!({"src":"x=1"}))],
            FinishReason::ToolCalls,
        )])
    };
    for (display, expected) in [
        (Some("x = 1"), Some("x = 1")),
        (Some("x=1"), None),
        (Some("  "), None),
        (None, None),
    ] {
        let mut host = Scripted::new(vec![first(), reply("done")]);
        host.display = display.map(str::to_owned);
        host.results.borrow_mut().push_back(ToolResult {
            stdout: Some("1\n".into()),
            ..ToolResult::default()
        });
        run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
        let events = host.events.borrow();
        let blocks = sent_blocks(&events);
        assert_eq!(blocks.len(), 2);
        for block in blocks {
            assert_eq!(
                block.get("display_code").and_then(Value::as_str),
                expected,
                "{}",
                block["status"]
            );
        }
        let records = host.records.borrow();
        let form = records
            .iter()
            .find_map(|r| match r {
                Record::Step(step) => step.stored_forms().into_iter().next(),
                _ => None,
            })
            .unwrap();
        assert_eq!(form.get("display_code").and_then(Value::as_str), expected);
    }
}

#[test]
fn a_fold_hides_same_route_thinking_and_the_entire_tool_pair_without_touching_storage() {
    use vis_engine::transcript::project_history;
    let host = Scripted::new(vec![
        Script::Frames(vec![finish(
            vec![
                Content::Thinking {
                    text: "private".into(),
                    signature: Some("sig".into()),
                    redacted: false,
                }
                .into(),
                call("read", "do", json!({"src":"read()"})),
            ],
            FinishReason::ToolCalls,
        )]),
        reply("done"),
    ]);
    host.results.borrow_mut().push_back(ToolResult {
        stdout: Some("payload".repeat(500)),
        ..Default::default()
    });
    run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
    let records = host.records.borrow();
    let step = records
        .iter()
        .find_map(|r| match r {
            Record::Step(step) => Some(step.as_ref()),
            _ => None,
        })
        .unwrap();
    let render = |ledger: &[vis_engine::fold::Intent]| {
        project_history(
            &[],
            std::slice::from_ref(step),
            1,
            Some(&route("p")),
            ledger,
        )
    };
    let before = render(&[]);
    assert!(matches!(
        before[0].parts[0].content,
        Content::Thinking { .. }
    ));
    assert!(matches!(before[0].parts[1].content, Content::ToolCall(_)));
    assert!(matches!(
        before[1].parts[0].content,
        Content::ToolResult { .. }
    ));
    let ledger: Vec<vis_engine::fold::Intent> = serde_json::from_value(
        json!([{"issued_turn":1,"issued_iteration":2,"scopes":["t1/i1"],"gist":"read completed"}]),
    )
    .unwrap();
    let after = render(&ledger);
    assert_eq!(after.len(), 1);
    assert!(
        matches!(&after[0].parts[0].content,Content::Text{text} if text.contains("read completed"))
    );
    assert_eq!(render(&[]), before);
}

#[test]
fn folds_from_a_block_reach_the_saved_form() {
    for (folds, expected) in [(2, Some(2)), (0, None)] {
        let host = Scripted::new(vec![
            Script::Frames(vec![finish(
                vec![call("block", "do", json!({"src":"fold_session('t1')"}))],
                FinishReason::ToolCalls,
            )]),
            reply("done"),
        ]);
        host.results.borrow_mut().push_back(ToolResult {
            stdout: Some("folded\n".into()),
            fold_count: folds,
            ..ToolResult::default()
        });
        run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap();
        let records = host.records.borrow();
        let form = records
            .iter()
            .find_map(|r| match r {
                Record::Step(step) => step.stored_forms().into_iter().next(),
                _ => None,
            })
            .unwrap();
        assert_eq!(form.get("vis/fold-count").and_then(Value::as_u64), expected);
    }
}

struct MediaFixture;
impl Policy for MediaFixture {
    async fn media(&self, _: &Run, _: Option<&Route>, files: &[Value]) -> vis_engine::media::Media {
        use vis_engine::media::{Image, Media, Recording, Skipped};
        assert_eq!(files.len(), 2);
        Media {
            images: vec![Image {
                label: "map.png".into(),
                media_type: "image/png".into(),
                size_label: "2 KiB".into(),
                url: "data:image/png;base64,AA==".into(),
            }],
            skipped: vec![Skipped {
                label: "memo.wav".into(),
                reason: "recording".into(),
                recording: Some(Recording::Words("Save the whole recording.".into())),
                description: None,
            }],
            directions: None,
        }
    }
}

#[test]
fn initial_media_shows_only_image_parts_and_recording_words() {
    let host = Scripted::new(vec![reply("done")]);
    let mut plan = plan();
    plan.attachment_descriptors = vec![
        json!({"filename":"map.png"}),
        json!({"filename":"memo.wav"}),
    ];
    plan.root = Some("/projects/shared".into());
    run_ready(run_turn(
        host.ports(&MediaFixture),
        plan,
        &Cancel::default(),
    ))
    .unwrap();
    let requests = host.requests.borrow();
    let req = &requests[0].request;
    assert_eq!(
        req.cache_key,
        vis_engine::cache::root_key(Some("/projects/shared"), None)
    );
    let parts = &req.messages.last().unwrap().parts;
    assert!(
        matches!(&parts[0].content,Content::Text{text} if text.contains("transcript of the recording: \"Save the whole recording.\"") && text.contains("image 1: map.png"))
    );
    assert!(
        matches!(&parts[1].content,Content::Image{url,..} if url.starts_with("data:image/png"))
    );
    assert_eq!(parts.len(), 2);
}

/// Answers with `granted` steps, then with `end`.
struct Child {
    granted: Cell<u64>,
    end: fn() -> Result<Claim, RunError>,
}
impl Policy for Child {
    async fn claim_iteration(&self) -> Result<Claim, RunError> {
        let left = self.granted.get();
        self.granted.set(left.saturating_sub(1));
        if left == 0 {
            (self.end)()
        } else {
            Ok(Claim::Granted)
        }
    }
    async fn answer_gate(&self, _: &[Value]) -> AnswerGate {
        AnswerGate::Continue {
            input: vec![],
            is_progress: true,
        }
    }
}

#[test]
fn child_claim_refusal_ends_the_turn_with_its_reason() {
    let cancelled = "The leader cancelled this subagent. It can continue it with a ping.";
    let missing = "This subagent no longer exists.";
    let report = "Last report:\nFound the cause.";
    for (refusal, granted, status, reason) in [
        (ClaimRefusal::Cancelled, 0, Status::Cancelled, cancelled),
        (ClaimRefusal::Cancelled, 1, Status::Cancelled, cancelled),
        (ClaimRefusal::Missing, 1, Status::Failed, missing),
    ] {
        let host = Scripted::new(vec![reply("Found the cause.")]);
        let policy = Child {
            granted: Cell::new(granted),
            end: match refusal {
                ClaimRefusal::Cancelled => || Ok(Claim::Refused(ClaimRefusal::Cancelled)),
                ClaimRefusal::Missing => || Ok(Claim::Refused(ClaimRefusal::Missing)),
            },
        };
        let result =
            terminal(run_ready(run_turn(host.ports(&policy), plan(), &Cancel::default())).unwrap());
        assert_eq!(result.status, status);
        let text = result.content[0]["markdown"].as_str().unwrap();
        assert!(text.starts_with(reason), "{text}");
        assert_eq!(text.ends_with(report), granted == 1, "{text}");
        assert_eq!(
            result.error.as_deref(),
            (status == Status::Failed).then_some(reason)
        );
        assert_eq!(host.requests.borrow().len() as u64, granted);
    }
}

#[test]
fn a_store_error_at_the_child_claim_stops_the_run() {
    let host = Scripted::new(vec![reply("Found the cause.")]);
    let policy = Child {
        granted: Cell::new(1),
        end: || Err(RunError::Store("Disk full.".into())),
    };
    let result = run_ready(run_turn(host.ports(&policy), plan(), &Cancel::default()));
    assert!(matches!(result, Err(RunError::Store(_))));
    assert_eq!(host.requests.borrow().len(), 1);
}

struct Budget;
impl Policy for Budget {
    fn project(&self, request: &mut CallRequest) {
        request.cache = Some(Box::new(vis_engine::cache::Pending {
            prior: None,
            turn_position: 1,
            stable_count: 0,
            history_end: 1,
            summaries: Vec::new(),
            base: request.request.clone(),
            standing: vis_engine::cache::Standing {
                block: String::new(),
                baseline: Default::default(),
            },
        }));
    }
    fn operating_budget(&self, _: &CallRequest) -> Option<u64> {
        Some(100)
    }
    fn budget_size(&self, _: &CallRequest) -> Option<(u64, usize)> {
        Some((100, 4))
    }
    fn budget_projection(
        &self,
        request: &CallRequest,
        n: usize,
    ) -> Option<(u64, Vec<vis_llm_providers::canonical::Message>)> {
        Overflow.overflow_projection(request, n)
    }
}

#[test]
fn operating_budget_triggers_a_fitting_projection_at_equality_before_send() {
    let host = Scripted::new(vec![reply("done")]);
    run_ready(run_turn(host.ports(&Budget), plan(), &Cancel::default())).unwrap();
    let requests = host.requests.borrow();
    assert_eq!(
        requests[0].request.messages,
        [text_message(Role::User, "Folded 1")]
    );
    assert!(requests[0].cache.is_none());
    assert_eq!(requests[0].attempt, 0);
}

#[derive(Debug)]
struct GoalFixture {
    started: vis_engine::goal::Goal,
    current: RefCell<vis_engine::goal::Goal>,
    declare: Option<&'static str>,
}
impl GoalFixture {
    fn new(budget: Option<u64>, declare: Option<&'static str>) -> Self {
        let goal = vis_engine::goal::Goal::replace(None, "g".into(), "Finish the task", budget, 1)
            .unwrap();
        Self {
            started: goal.clone(),
            current: RefCell::new(goal),
            declare,
        }
    }
}
impl Policy for GoalFixture {
    async fn goal_halt(&self) -> Option<vis_engine::driver::Halt> {
        let next = self.current.borrow().check_budget(&self.started, 5);
        if let Some(next) = next {
            self.current.replace(next);
        }
        vis_engine::goal::halt(&self.started, Some(&self.current.borrow())).map(|halt| {
            vis_engine::driver::Halt {
                status: halt.status,
                content: vec![json!({"id":"t:goal","type":"prose","markdown":halt.answer})],
                error: None,
            }
        })
    }
    async fn accepted_reply(&self, _: &CallRequest, reply: &FinalResponse) {
        let next = self
            .current
            .borrow()
            .account_reply(&self.started, reply.usage.as_ref(), 3);
        if let Some(next) = next {
            self.current.replace(next);
        }
    }
    fn active_goal(&self) -> bool {
        self.current.borrow().status == vis_engine::goal::Status::Active
    }
    async fn input(&self, _: &Run, index: u64) -> Vec<vis_llm_providers::canonical::Message> {
        if index == 2
            && let Some(status) = self.declare
        {
            let next = self.current.borrow().update_goal(status, 4).unwrap();
            self.current.replace(next);
        }
        Vec::new()
    }
    async fn finished_goal(&self, _: &Run, status: Status) {
        let next = self
            .current
            .borrow()
            .pause_on_failure(&self.started, status, 6);
        if let Some(next) = next {
            self.current.replace(next);
        }
    }
}

#[test]
fn goal_progress_adds_continuation_and_completion_and_blocking_get_a_final_reply() {
    for (name, status) in [
        ("complete", vis_engine::goal::Status::Complete),
        ("blocked", vis_engine::goal::Status::Blocked),
    ] {
        let goals = GoalFixture::new(None, Some(name));
        let host = Scripted::new(vec![reply("One progress report"), reply("Final evidence")]);
        let result =
            terminal(run_ready(run_turn(host.ports(&goals), plan(), &Cancel::default())).unwrap());
        assert_eq!(result.content[0]["markdown"], "Final evidence");
        assert_eq!(goals.current.borrow().status, status);
        assert_eq!(goals.current.borrow().iterations_used, 1);
        assert_eq!(
            host.requests.borrow()[1].request.messages.last(),
            Some(
                &text_message(Role::User, vis_engine::goal::CONTINUATION)
                    .with_kind(MessageKind::RuntimeNotice)
            )
        );
    }
}

#[test]
fn goal_budget_wins_over_the_empty_limit_and_unlimited_empty_goal_pauses() {
    for budget in [Some(3), None] {
        let goals = GoalFixture::new(budget, None);
        let host = Scripted::new(vec![reply(""), reply(""), reply("")]);
        let result =
            terminal(run_ready(run_turn(host.ports(&goals), plan(), &Cancel::default())).unwrap());
        assert_eq!(result.iteration_count, 3);
        if budget.is_some() {
            assert_eq!(result.status, Status::Completed);
            assert_eq!(
                goals.current.borrow().status,
                vis_engine::goal::Status::BudgetLimited
            );
        } else {
            assert_eq!(result.status, Status::Failed);
            assert_eq!(
                goals.current.borrow().status,
                vis_engine::goal::Status::Paused
            );
        }
    }
}

/// A model can fill the window while it writes. The next request folds, and shows none of
/// the dropped text.
#[test]
fn an_overflow_after_output_folds_and_asks_again() {
    let mut error = failure(vis_llm_providers::error::FailureKind::ContextOverflow);
    error.stream.reached_output = true;
    let host = Scripted::new(vec![
        Script::Frames(vec![
            ProviderFrame::Event(StreamEvent::ThinkingDelta {
                index: 0,
                text: "reasoning".into(),
            }),
            delta("half"),
            ProviderFrame::Classified(Box::new(error)),
        ]),
        reply("done"),
    ]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Overflow), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.content[0]["markdown"], "done");
    let requests = host.requests.borrow();
    assert_eq!(
        requests[1].request.messages,
        [text_message(Role::User, "Folded 3")]
    );
    let steps = closed_steps(&host.events.borrow());
    assert!(steps[0].get("thinking").is_none(), "{}", steps[0]);
}

fn tool_reply(id: &str, src: &str) -> Script {
    Script::Frames(vec![finish(
        vec![call(id, "do", json!({"src":src}))],
        FinishReason::ToolCalls,
    )])
}

fn failing(error: &str) -> ToolResult {
    ToolResult {
        stdout: Some("Traceback (most recent call last): ...".into()),
        error: Some(error.into()),
        ..ToolResult::default()
    }
}

fn last_tool_text(request: &CallRequest) -> String {
    let last = request.request.messages.last().expect("a message");
    last.parts
        .iter()
        .filter_map(|p| match &p.content {
            Content::ToolResult { text, .. } | Content::Text { text } => Some(text.as_str()),
            _ => None,
        })
        .collect::<Vec<_>>()
        .join("\n")
}

const UID_MAP: &str = "PermissionError: [Errno 13] Permission denied: '/proc/self/uid_map'";

#[test]
fn a_call_that_fails_again_with_the_same_error_gets_a_guard_and_then_ends_the_turn() {
    let src = "open('/proc/self/uid_map').read()";
    let host = Scripted::new(vec![
        tool_reply("a", src),
        tool_reply("b", src),
        tool_reply("c", src),
        reply("never asked"),
    ]);
    host.results
        .borrow_mut()
        .extend([failing(UID_MAP), failing(UID_MAP), failing(UID_MAP)]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(host.invocations.borrow().len(), 3);
    let requests = host.requests.borrow();
    assert_eq!(requests.len(), 3);
    // The first failure reaches the model as it is.
    let first = last_tool_text(&requests[1]);
    assert!(first.contains(UID_MAP) && first.contains("Traceback"));
    // The second identical failure is a short guard result.
    let second = last_tool_text(&requests[2]);
    assert!(second.contains("This exact do call already failed in this turn"));
    assert!(second.contains("Change your approach, or stop"));
    assert!(!second.contains("Traceback"));
    // The third identical failure ends the turn with a reason that clients show.
    assert_eq!(result.status, Status::Failed);
    assert_eq!(result.content[0]["type"], "error");
    assert_eq!(result.content[0]["code"], "turn_failed");
    let message = result.content[0]["message"].as_str().unwrap();
    assert!(message.contains("same do call 3 times"));
    assert!(message.contains(UID_MAP));
    let events = host.events.borrow();
    let last = events.last().unwrap();
    assert_eq!(last.kind, "turn.failed");
    assert!(
        last.payload["error"]
            .as_str()
            .unwrap()
            .contains("same do call 3 times")
    );
}

#[test]
fn changed_arguments_or_a_success_keep_the_turn_going() {
    let host = Scripted::new(vec![
        tool_reply("a", "open('/proc/self/uid_map')"),
        tool_reply("b", "open('/proc/self/gid_map')"),
        tool_reply("c", "open('/proc/self/uid_map')"),
        tool_reply("d", "print(1)"),
        tool_reply("e", "print(1)"),
        tool_reply("f", "print(1)"),
        reply("done"),
    ]);
    let ok = || ToolResult {
        stdout: Some("1".into()),
        ..ToolResult::default()
    };
    host.results.borrow_mut().extend([
        failing(UID_MAP),
        failing("PermissionError: gid_map"),
        failing("FileNotFoundError: uid_map"),
        ok(),
        ok(),
        ok(),
    ]);
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Completed);
    assert_eq!(result.content[0]["markdown"], "done");
    let requests = host.requests.borrow();
    assert_eq!(requests.len(), 7);
    for request in &requests[1..] {
        assert!(!last_tool_text(request).contains("already failed"));
    }
}

/// Stands in for the gateway, which masks through the store of the session.
struct Masking;

fn github_token() -> String {
    format!("ghp_{}", "aB3dE5fG7hJ9kL1mN3pQ5rS7tU9vW1xY3z5A")
}

impl Policy for Masking {
    fn mask<'a>(&'a self, session: &'a str, text: &'a str) -> LocalFuture<'a, String> {
        assert_eq!(session, "s");
        let token = github_token();
        Box::pin(async move { text.replace(&token, "[secret:GITHUB_TOKEN]") })
    }
}

#[test]
fn a_tool_result_reaches_the_transcript_and_the_model_as_a_marker() {
    let token = github_token();
    let host = Scripted::new(vec![tool_reply("a", "printenv"), reply("done")]);
    host.results.borrow_mut().push_back(ToolResult {
        stdout: Some(format!("GITHUB_TOKEN={token}")),
        ..ToolResult::default()
    });
    let result =
        terminal(run_ready(run_turn(host.ports(&Masking), plan(), &Cancel::default())).unwrap());
    assert_eq!(result.status, Status::Completed);
    // The model sees the marker, never the value.
    let requests = host.requests.borrow();
    assert_eq!(requests.len(), 2);
    let sent = last_tool_text(&requests[1]);
    assert!(
        sent.ends_with("\nGITHUB_TOKEN=[secret:GITHUB_TOKEN]"),
        "{sent}"
    );
    assert!(!sent.contains(&token), "{sent}");
    drop(requests);
    // So does the saved transcript and the block output of the live wire.
    let records = host.records.borrow();
    let step = records
        .iter()
        .find_map(|record| match record {
            Record::Step(step) => Some(step.as_ref()),
            _ => None,
        })
        .expect("a saved step");
    let saved = step.forms.first().expect("a saved form");
    assert_eq!(
        saved.result.stdout.as_deref(),
        Some("GITHUB_TOKEN=[secret:GITHUB_TOKEN]")
    );
    assert!(!format!("{records:?}").contains(&token));
    let events = host.events.borrow();
    assert!(!sent_blocks(&events).is_empty());
    assert!(
        events
            .iter()
            .all(|event| !format!("{:?}", event.payload).contains(&token))
    );
}

#[test]
fn a_turn_has_no_limit_of_model_calls() {
    let calls = 250;
    let mut script: Vec<Script> = (0..calls)
        .map(|n| tool_reply(&format!("c{n}"), &format!("print({n})")))
        .collect();
    script.push(reply("done"));
    let host = Scripted::new(script);
    host.results
        .borrow_mut()
        .extend((0..calls).map(|_| ToolResult::default()));
    let result =
        terminal(run_ready(run_turn(host.ports(&Ordinary), plan(), &Cancel::default())).unwrap());
    assert_eq!(host.requests.borrow().len(), calls + 1);
    assert_eq!(result.status, Status::Completed);
}

#[test]
fn a_terminal_iteration_stages_input_for_the_next_turn() {
    use vis_llm_providers::canonical::Message;
    struct Boundary(Cell<bool>);
    impl Policy for Boundary {
        async fn iteration_settled(&self, _: &Run) {
            self.0.set(true);
        }
        async fn input(&self, _: &Run, _: u64) -> Vec<Message> {
            self.0
                .replace(false)
                .then(|| text_message(Role::User, "A shell just crossed 30 seconds."))
                .into_iter()
                .collect()
        }
    }
    let policy = Boundary(Cell::new(false));
    let first = Scripted::new(vec![reply("First answer")]);
    run_ready(run_turn(first.ports(&policy), plan(), &Cancel::default())).unwrap();
    let next = Scripted::new(vec![reply("Second answer")]);
    run_ready(run_turn(next.ports(&policy), plan(), &Cancel::default())).unwrap();
    let expected = text_message(Role::User, "A shell just crossed 30 seconds.");
    assert!(
        !first.requests.borrow()[0]
            .request
            .messages
            .contains(&expected)
    );
    assert!(
        next.requests.borrow()[0]
            .request
            .messages
            .contains(&expected)
    );
}

#[test]
fn a_prompt_that_fails_preparation_does_not_acknowledge_boundary_input() {
    struct Staged(Cell<bool>);
    impl Policy for Staged {
        async fn provider_request(&self, _: CallRequest) -> Result<CallRequest, RunError> {
            Err(RunError::Store("cannot hydrate this prompt".into()))
        }
        fn confirmed(&self, _: u64, _: usize, _: &vis_llm_providers::canonical::CanonicalRequest) {
            self.0.set(true);
        }
    }
    let host = Scripted::new(vec![]);
    let policy = Staged(Cell::new(false));
    let result = run_ready(run_turn(host.ports(&policy), plan(), &Cancel::default()));
    assert!(matches!(result, Err(RunError::Store(_))));
    assert!(!policy.0.get());
    assert!(host.requests.borrow().is_empty());
}
