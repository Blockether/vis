//! A Chromium fixture. Do not export these ports in the gateway package.
#![cfg(target_arch = "wasm32")]

use js_sys::{Date, Function};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::VecDeque,
    future::{pending, poll_fn},
    pin::Pin,
    task::{Context, Poll},
};
use vis_engine::{
    driver::{self, CallRequest, Invocation, ProviderFrame, ProviderStream, Record, Run, RunError},
    queue::{Admission, Event, Previews, RoutePick, SessionQueue, Status, validate_submission},
    transcript::{ToolResult, text_message},
};
use vis_providers::{
    canonical::{
        CanonicalRequest, Content, Role, Route, StreamEvent, StreamFailure, ToolDefinition,
    },
    codec::{ProviderFacts, StreamCodec, chat, cloud_code, gemini, messages, responses},
    ports::{HttpPort, HttpResponse, LocalFuture},
    sse,
};
use vis_wasm::FetchHttp;
use wasm_bindgen::prelude::*;

fn request(text: &str) -> CanonicalRequest {
    CanonicalRequest {
        model: "golden-chat".into(),
        messages: vec![text_message(Role::User, text)],
        tools: vec![ToolDefinition::py3()],
        stream: true,
        ..CanonicalRequest::default()
    }
}

fn failure(message: impl std::fmt::Debug) -> StreamFailure {
    StreamFailure {
        code: None,
        message: format!("Browser provider: {message:?}"),
        status: None,
        reached_output: false,
    }
}

struct WireStream {
    codec: Box<dyn StreamCodec>,
    http: HttpResponse,
    reader: sse::Reader,
    ready: VecDeque<ProviderFrame>,
    done: bool,
}

impl WireStream {
    fn new(codec: Box<dyn StreamCodec>, http: HttpResponse) -> Self {
        let mut this = Self {
            codec,
            http,
            reader: sse::Reader::default(),
            ready: VecDeque::new(),
            done: false,
        };
        this.codec
            .set_http_facts(this.http.status, &this.http.headers);
        this
    }

    fn push(&mut self, events: Vec<StreamEvent>) {
        for event in events {
            match event {
                StreamEvent::Error { failure } => {
                    self.ready.push_back(ProviderFrame::Failure(failure));
                    self.done = true;
                    break;
                }
                event => self.ready.push_back(ProviderFrame::Event(event)),
            }
        }
    }
}

impl ProviderStream for WireStream {
    fn poll_frame(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        loop {
            if let Some(frame) = self.ready.pop_front() {
                return Poll::Ready(Some(frame));
            }
            if self.done {
                return Poll::Ready(None);
            }
            match self.http.chunks.as_mut().poll_chunk(cx) {
                Poll::Pending => return Poll::Pending,
                Poll::Ready(Some(Ok(bytes))) => {
                    let mut events = Vec::new();
                    let result = self.reader.feed(&bytes, |event| events.push(event));
                    for event in events {
                        let decoded = self.codec.feed(event);
                        self.push(decoded);
                    }
                    if let Err(error) = result {
                        self.ready.push_back(ProviderFrame::Failure(failure(error)));
                        self.done = true;
                    }
                }
                Poll::Ready(Some(Err(error))) => {
                    self.done = true;
                    return Poll::Ready(Some(ProviderFrame::Failure(failure(error))));
                }
                Poll::Ready(None) => {
                    let end = self.codec.eof();
                    self.push(end);
                    if !self.done {
                        let reply = self.codec.response();
                        self.ready.push_back(ProviderFrame::Reply(Box::new(reply)));
                    }
                    self.done = true;
                }
            }
        }
    }
}

struct Provider {
    http: FetchHttp,
    facts: ProviderFacts,
}

impl Provider {
    async fn stream(
        &self,
        style: &str,
        request: &CanonicalRequest,
    ) -> Result<WireStream, StreamFailure> {
        let facts = &self.facts;
        let (http, codec): (_, Box<dyn StreamCodec>) = match style {
            "chat" => (
                chat::build_request(request, facts),
                Box::new(chat::Stream::new(request, facts)),
            ),
            "responses" => (
                responses::build_request(request, facts),
                Box::new(responses::Stream::new(request, facts)),
            ),
            "messages" => (
                messages::build_request(request, facts),
                Box::new(messages::Stream::new(request, facts)),
            ),
            "gemini" => (
                gemini::build_request(request, facts),
                Box::new(gemini::Stream::new(request, facts)),
            ),
            _ => return Err(failure("Unknown test stream style")),
        };
        let reply = self.http.send(http).await.map_err(failure)?;
        if reply.status != 200
            || reply
                .headers
                .get("content-type")
                .is_none_or(|v| !v.starts_with("text/event-stream"))
        {
            return Err(failure(reply.status));
        }
        Ok(WireStream::new(codec, reply))
    }

    async fn cloud_code(&self, input: &CanonicalRequest) -> Result<String, StreamFailure> {
        let http = cloud_code::build_request(input, &self.facts, "browser-fixture", "fixture");
        let mut response = self.http.send(http).await.map_err(failure)?;
        if response.status != 200 {
            return Err(failure(response.status));
        }
        let mut body = Vec::new();
        while let Some(item) = poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)).await {
            body.extend(item.map_err(failure)?);
        }
        let data = serde_json::from_slice(&body).map_err(failure)?;
        let mut codec = gemini::Stream::new(input, &self.facts);
        codec.set_http_facts(response.status, &response.headers);
        codec.feed(sse::Event::Json { name: None, data });
        codec.eof();
        Ok(text(&codec.response()))
    }
}

impl driver::Provider for Provider {
    fn request(
        &self,
        call: CallRequest,
    ) -> LocalFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        Box::pin(async move { Ok(Box::pin(self.stream("chat", &call.request).await?) as _) })
    }
}

fn text(response: &vis_providers::canonical::FinalResponse) -> String {
    response
        .parts
        .iter()
        .filter_map(|part| match &part.content {
            Content::Text { text } => Some(text.as_str()),
            _ => None,
        })
        .collect()
}

fn provider(fetch: Function, base_url: String) -> Provider {
    Provider {
        http: FetchHttp::new(fetch),
        facts: ProviderFacts {
            provider: "golden".into(),
            base_url,
            headers: [("authorization".into(), "Bearer browser-fixture".into())].into(),
            ..ProviderFacts::default()
        },
    }
}

#[wasm_bindgen]
pub async fn verify_style(
    fetch: Function,
    base_url: String,
    style: String,
) -> Result<String, JsError> {
    async fn test(p: Provider, style: &str) -> Result<String, StreamFailure> {
        let input = request("Golden text turn.");
        if style == "cloud-code" {
            return p.cloud_code(&input).await;
        }
        let mut stream = p.stream(style, &input).await?;
        while let Some(frame) = poll_fn(|cx| Pin::new(&mut stream).poll_frame(cx)).await {
            match frame {
                ProviderFrame::Reply(value) => return Ok(text(&value)),
                ProviderFrame::Failure(error) => return Err(error),
                _ => {}
            }
        }
        Err(failure("Missing provider terminal"))
    }
    test(provider(fetch, base_url), &style)
        .await
        .map_err(|e| JsError::new(&e.message))
}

#[derive(Default)]
struct StandIn {
    calls: Cell<usize>,
    records: RefCell<Vec<Record>>,
    events: RefCell<Vec<Event>>,
}

impl driver::Tools for StandIn {
    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult> {
        Box::pin(async move {
            self.calls.set(self.calls.get() + 1);
            if call.call.name == "py3" && call.source == "print(6 * 7)" {
                ToolResult {
                    stdout: Some("42".into()),
                    ..ToolResult::default()
                }
            } else {
                ToolResult {
                    error: Some("Unknown fixture call".into()),
                    fatal: true,
                    ..ToolResult::default()
                }
            }
        })
    }
}

impl driver::Clock for StandIn {
    fn wall_ms(&self) -> u64 {
        Date::now() as u64
    }
    fn sleep(&self, _: u64) -> LocalFuture<'_, ()> {
        Box::pin(pending())
    }
}

impl driver::Store for StandIn {
    fn write<'a>(&'a self, _: &'a Run, record: Record) -> LocalFuture<'a, Result<(), RunError>> {
        Box::pin(async move {
            self.records.borrow_mut().push(record);
            Ok(())
        })
    }
}

impl driver::Events for StandIn {
    fn emit<'a>(&'a self, _: &'a Run, event: Event) -> LocalFuture<'a, Result<(), RunError>> {
        Box::pin(async move {
            self.events.borrow_mut().push(event);
            Ok(())
        })
    }
}

#[wasm_bindgen]
pub async fn verify_turn(fetch: Function, base_url: String) -> Result<String, JsError> {
    let provider = provider(fetch, base_url);
    let host = StandIn::default();
    let prompt = "Golden tool turn.";
    let mut turn = SessionQueue::new("browser-session".into())
        .submit(Admission {
            turn_id: "browser-turn".into(),
            now: Date::now() as u64,
            pick: RoutePick::default(),
            input: validate_submission(json!({"request":prompt}), None).expect("fixed input"),
            previews: Previews::default(),
        })
        .map_err(|error| JsError::new(error.message))?
        .turn;
    turn.position = Some(1);
    let result = driver::run_turn(
        driver::Ports {
            provider: &provider,
            tools: &host,
            store: &host,
            events: &host,
            clock: &host,
            policy: &driver::Ordinary,
        },
        driver::TurnPlan {
            turn,
            run_id: "fixture-run".into(),
            base: request(prompt).into(),
            selected_route: Some(Route {
                provider: "golden".into(),
                model: "golden-chat".into(),
            }),
            source_key: "code".into(),
            cache_ttl: None,
            standing_context: None,
            workspace_root: None,
            leader_id: None,
            no_output_text: None,
            display_language: None,
            attachment_descriptors: Vec::new(),
            max_iterations: Some(4),
            resumed: false,
            was_queued: false,
            steps: Vec::new(),
        },
        &driver::Cancel::default(),
    )
    .await
    .map_err(|e| JsError::new(&format!("{e:?}")))?;
    let driver::RunResult::Terminal(outcome) = result else {
        return Err(JsError::new("Expected a settled turn."));
    };
    if outcome.status != Status::Completed
        || host.calls.get() != 1
        || !matches!(host.records.borrow().last(), Some(Record::End { .. }))
        || !host
            .events
            .borrow()
            .iter()
            .any(|e| e.kind == "turn.completed")
    {
        return Err(JsError::new(&format!(
            "Unexpected turn result: {outcome:?}"
        )));
    }
    Ok(Value::Array(outcome.content).to_string())
}
