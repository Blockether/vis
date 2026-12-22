//! Anthropic Messages and the exact input count request.
use super::*;

pub const COUNT_TIMEOUT_MS: u64 = 10_000;
const TTL_BETA: &str = "extended-cache-ttl-2025-04-11";
const FALLBACK_BETA: &str = "server-side-fallback-2026-07-01";

/// Only these Anthropic models accept the server-side fallback option.
pub fn supports_server_fallback(provider: &str, model: &str) -> bool {
    matches!(provider, "anthropic" | "anthropic-coding-plan")
        && [
            "claude-fable-5",
            "claude-mythos-5",
            "claude-opus-5",
            "claude-sonnet-5-5",
            "claude-sonnet-5-6",
        ]
        .iter()
        .any(|prefix| {
            model
                .get(..prefix.len())
                .is_some_and(|s| s.eq_ignore_ascii_case(prefix))
        })
}

fn text_block(text: &str) -> Value {
    json!({"type":"text","text":text})
}

/// Encode the blocks with the same fields in Messages requests and stored cache rows.
#[inline(never)]
#[must_use]
pub fn plain_block(content: &Content) -> Option<Value> {
    Some(match content {
        Content::Text { text } => text_block(text),
        Content::ToolCall(call) => {
            json!({"type":"tool_use","id":call.id,"name":call.name,"input":call.input})
        }
        Content::ToolResult { id, text, is_error } => {
            let mut value = json!({"type":"tool_result","tool_use_id":id,"content":text});
            if *is_error {
                value["is_error"] = Value::Bool(true);
            }
            value
        }
        _ => return None,
    })
}

fn blocks(role: Role, parts: &[Part], preserve: bool) -> Vec<Value> {
    let mut leading = true;
    parts
        .iter()
        .filter_map(|p| {
            let mut wire = match &p.content {
                Content::Thinking {
                    text,
                    signature,
                    redacted,
                } => {
                    let sign = signature.as_deref().filter(|s| !s.trim().is_empty());
                    match (leading || preserve, redacted, sign) {
                        (true, true, Some(data)) => json!({"type":"redacted_thinking","data":data}),
                        (true, false, Some(signature)) => {
                            json!({"type":"thinking","thinking":text,"signature":signature})
                        }
                        _ => text_block(text),
                    }
                }
                Content::Image { url, .. } => {
                    leading = false;
                    let source = if let Some((media, data)) = url
                        .strip_prefix("data:")
                        .and_then(|s| s.split_once(";base64,"))
                    {
                        json!({"type":"base64","media_type":media,"data":data})
                    } else {
                        json!({"type":"url","url":url})
                    };
                    json!({"type":"image","source":source})
                }
                Content::Document {
                    name,
                    media_type,
                    data,
                } if accepts_input(crate::presets::ApiStyle::Messages, role, &p.content) => {
                    leading = false;
                    json!({"type":"document","title":name,"source":{
                        "type":"base64","media_type":media_type,"data":data
                    }})
                }
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => {
                    return None;
                }
                content @ (Content::Text { .. }
                | Content::ToolCall(..)
                | Content::ToolResult { .. }) => {
                    leading = false;
                    plain_block(content)?
                }
            };
            if wire["type"] == "text" && str_at(&wire, "text").trim().is_empty() {
                return None;
            }
            if !matches!(p.content, Content::Thinking { .. })
                && let Some(ttl) = p.cache
            {
                wire["cache_control"] = if ttl == CacheTtl::OneHour {
                    json!({"type":"ephemeral","ttl":"1h"})
                } else {
                    json!({"type":"ephemeral"})
                };
            }
            Some(wire)
        })
        .collect()
}

/// Routes that bind signed blocks to the preceding conversation.
#[must_use]
pub fn preserves_thinking(provider: &str, model: &str) -> bool {
    matches!(provider, "anthropic" | "anthropic-coding-plan")
        && matches!(model, "claude-opus-5-6" | "claude-sonnet-5-6")
}

/// Encode accepted assistant parts for the thread history check.
#[must_use]
pub fn assistant_wire(parts: &[Part], model: &str) -> Option<Value> {
    message_wire(
        Role::Assistant,
        parts,
        preserves_thinking("anthropic", model),
    )
}

fn message_wire(role: Role, parts: &[Part], preserve: bool) -> Option<Value> {
    let wire = blocks(role, parts, preserve);
    let content = match wire.as_slice() {
        [] => return None,
        [item]
            if item["type"] == "text"
                && item.get("cache_control").is_none()
                && !parts
                    .iter()
                    .any(|p| matches!(p.content, Content::Thinking { .. })) =>
        {
            item["text"].clone()
        }
        _ => Value::Array(wire),
    };
    Some(json!({"role":role.as_str(),"content":content}))
}

fn shape(request: &CanonicalRequest, facts: &ProviderFacts) -> Value {
    let preserve = preserves_thinking(&facts.provider, &request.model);
    let mut messages = replay(request, facts, Style::Messages);
    let signed_history = preserve && messages.iter().any(|m| m.role == Role::Assistant && m.parts.iter().any(|p| matches!(&p.content, Content::Thinking { signature: Some(s), .. } if !s.trim().is_empty())));
    // A session owns its rolling markers. Direct calls mark the last system block by default.
    if (facts.anthropic_auto_cache || request.cache_key.is_none())
        && !messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| p.cache.is_some())
        && let Some(last) = messages
            .iter_mut()
            .rfind(|m| m.role == Role::System)
            .and_then(|m| m.parts.last_mut())
    {
        last.cache = Some(CacheTtl::FiveMinutes);
    }
    let mut system = Vec::new();
    let mut content = Vec::new();
    if let Some(identity) = &facts.anthropic_identity {
        let mut part = Part::from(Content::Text {
            text: identity.clone(),
        });
        if !messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| p.cache.is_some())
        {
            part.cache = Some(CacheTtl::FiveMinutes);
        }
        system.push(part);
    }
    for message in messages {
        if matches!(message.role, Role::System | Role::Developer) {
            system.extend(message.parts);
            continue;
        }
        if let Some(wire) = message_wire(
            message.role,
            &message.parts,
            preserve && message.role == Role::Assistant,
        ) {
            content.push(wire);
        }
    }
    let mut body = json!({"model":request.model});
    body["messages"] = Value::Array(content);
    body["max_tokens"] = json!(request.max_tokens.unwrap_or(4096));
    if stream_requested(request, facts) {
        body["stream"] = json!(true);
    }
    if let Some(thinking) = &facts.anthropic_thinking {
        body["thinking"] = match thinking {
            AnthropicThinking::Adaptive => json!({"type":"adaptive"}),
            AnthropicThinking::Budget(budget) => {
                json!({"type":"enabled","budget_tokens":budget})
            }
            AnthropicThinking::Disabled => json!({"type":"disabled"}),
        };
    }
    merge_extra(
        &mut body,
        facts,
        &[
            "system",
            "tools",
            "tool_choice",
            "stream_options",
            "prompt_cache_key",
            "text",
            "reasoning_effort",
        ],
    );
    if matches!(
        facts.provider.as_str(),
        "zai" | "zai-coding-plan" | "zai-coding"
    ) {
        optional(
            &mut body,
            "reasoning_effort",
            facts.extra_body.get("reasoning_effort").cloned(),
        );
    }
    if matches!(
        body["service_tier"].as_str(),
        Some("priority" | "ultrafast")
    ) {
        obj(&mut body).remove("service_tier");
    }
    // Vis can fold earlier tool results. Keep matching signatures across folds.
    // Keep the thread identity stable from the first adaptive request.
    if signed_history || (preserve && body["thinking"]["type"] == "adaptive") {
        if body["thinking"].is_null() {
            body["thinking"] = json!({"type":"adaptive"});
        }
        if body["thinking"]["type"] == "adaptive" && body["thinking"].get("block_binding").is_none()
        {
            body["thinking"]["block_binding"] = json!({"prefix_mismatch_behavior":"drop_block"});
        }
    }
    if body["thinking"]["type"] == "enabled"
        && let Some(budget) = body["thinking"]["budget_tokens"]
            .as_u64()
            .filter(|n| *n > 0)
    {
        body["max_tokens"] = json!(
            body["max_tokens"]
                .as_u64()
                .unwrap_or(4096)
                .max(budget.saturating_add(1024))
        );
    }
    if body["thinking"]["type"] == "adaptive"
        && let Some(effort) = &request.reasoning_effort
    {
        if !body["output_config"].is_object() {
            body["output_config"] = json!({});
        }
        body["output_config"]["effort"] = json!(effort);
    }
    tools(
        request,
        &mut body,
        Style::Messages,
        facts.strip_additional_properties,
    );
    if !system.is_empty() {
        body["system"] = if system.iter().any(|p| p.cache.is_some()) {
            json!(blocks(Role::System, &system, false))
        } else {
            json!(
                system
                    .iter()
                    .filter_map(|p| match &p.content {
                        Content::Text { text } => Some(text.as_str()),
                        _ => None,
                    })
                    .collect::<Vec<_>>()
                    .join("\n")
            )
        };
    }
    body
}

fn has_long_cache(v: &Value) -> bool {
    match v {
        Value::Array(values) => values.iter().any(has_long_cache),
        Value::Object(fields) => {
            v.pointer("/cache_control/ttl").is_some_and(|x| x == "1h")
                || fields.values().any(has_long_cache)
        }
        _ => false,
    }
}

fn build(request: &CanonicalRequest, facts: &ProviderFacts, count: bool) -> (HttpRequest, Value) {
    let mut body = shape(request, facts);
    if count
        && matches!(
            body["thinking"]["display"].as_str(),
            Some("titles" | "updates")
        )
    {
        obj(&mut body["thinking"]).remove("display");
    }
    let extended = has_long_cache(&body);
    let fallback = body.get("fallbacks").is_some();
    let mut headers = Headers::from([("anthropic-version".into(), "2023-06-01".into())]);
    let mut beta = String::new();
    for (enabled, value) in [
        (
            facts.anthropic_identity.is_some(),
            "claude-code-20250219,oauth-2025-04-20",
        ),
        (
            !count && body["thinking"]["display"] == "updates",
            "thinking-display-updates-2026-08-18",
        ),
        (
            !count && body["thinking"]["display"] == "titles",
            "thinking-display-titles-2026-12-01",
        ),
        (
            body["thinking"].get("block_binding").is_some(),
            "thinking-binding-controls-2026-08-01",
        ),
        (fallback, FALLBACK_BETA),
        (extended, TTL_BETA),
    ] {
        if enabled {
            if !beta.is_empty() {
                beta.push(',');
            }
            beta.push_str(value);
        }
    }
    if !beta.is_empty() {
        headers.insert("anthropic-beta".into(), beta);
    }
    if count {
        // Keep the prepared input. The count endpoint does not take generation options.
        obj(&mut body).retain(|key, _| {
            matches!(
                key.as_str(),
                "model"
                    | "messages"
                    | "system"
                    | "tools"
                    | "tool_choice"
                    | "thinking"
                    | "output_config"
                    | "context_management"
            )
        });
    }
    let wire = inference_post_bytes(
        request,
        facts,
        if count {
            "/messages/count_tokens"
        } else {
            "/messages"
        },
        Vec::new(),
        !count && stream_requested(request, facts),
        headers,
    );
    (wire, body)
}

/// Thread selection must run before serialization so a delta never encodes the history.
pub fn prepare_request(request: &CanonicalRequest, facts: &ProviderFacts) -> (HttpRequest, Value) {
    build(request, facts, false)
}

pub fn encode_body(body: &Value, cache: &mut FieldCache) -> Vec<u8> {
    body.as_object()
        .and_then(|fields| cache.encode(fields).ok())
        .unwrap_or_else(|| body.to_string().into_bytes())
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, false);
    wire.body = body.to_string().into_bytes();
    wire
}
pub fn build_count_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, true);
    wire.body = body.to_string().into_bytes();
    wire
}
pub fn parse_count_response(status: u16, body: &[u8]) -> Option<u64> {
    if status != 200 {
        return None;
    }
    serde_json::from_slice::<Value>(body).ok()?["input_tokens"].as_u64()
}

// Stream deltas carry cumulative counters but may omit unchanged input fields.
fn counts(data: &Value, previous: Option<&Usage>) -> Usage {
    let empty = Usage::default();
    let old = previous.unwrap_or(&empty);
    let read = data["cache_read_input_tokens"]
        .as_u64()
        .unwrap_or(old.cache_read);
    let write = data["cache_creation_input_tokens"]
        .as_u64()
        .unwrap_or(old.cache_write);
    Usage {
        input: data["input_tokens"]
            .as_u64()
            .unwrap_or_else(|| old.regular_input())
            .saturating_add(read)
            .saturating_add(write),
        output: data["output_tokens"].as_u64().unwrap_or(old.output),
        cache_read: read,
        cache_write: write,
        cache_write_5m: data["cache_creation"]["ephemeral_5m_input_tokens"]
            .as_u64()
            .unwrap_or(old.cache_write_5m),
        cache_write_1h: data["cache_creation"]["ephemeral_1h_input_tokens"]
            .as_u64()
            .unwrap_or(old.cache_write_1h),
        reasoning: data["output_tokens_details"]["thinking_tokens"]
            .as_u64()
            .unwrap_or(old.reasoning),
        ..Usage::default()
    }
}

fn free_refusal(usage: &Usage, category: Option<&str>) -> bool {
    usage.output == 0
        && !matches!(
            category,
            Some("bio" | "frontier_llm" | "reasoning_extraction")
        )
}

#[derive(Debug, Default)]
pub struct Stream {
    declined: Vec<(String, Usage)>,
    triggers: Vec<Option<String>>,
    anthropic: bool,
    output: Output,
    reported_reasoning: bool,
    empty_tool_input: BTreeMap<u64, String>,
    stopped: HashSet<u64>,
    fallback_index: Option<u64>,
    requested: String,
    stop_reason: Option<String>,
    thinking_open: bool,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        let mut output = Output::new(&request.model, facts);
        output.data.continuation.thinking_titles = request.stream
            && matches!(
                facts.provider.as_str(),
                "anthropic" | "anthropic-coding-plan"
            )
            && facts
                .extra_body
                .get("thinking")
                .is_some_and(|t| t["display"] == "titles");
        output.data.continuation.public_updates = facts
            .extra_body
            .get("thinking")
            .is_some_and(|t| t["display"] == "updates" && t["type"] == "adaptive")
            && matches!(
                facts.provider.as_str(),
                "anthropic" | "anthropic-coding-plan"
            );
        Self {
            output,
            anthropic: matches!(
                facts.provider.as_str(),
                "anthropic" | "anthropic-coding-plan"
            ),
            requested: request.model.clone(),
            ..Self::default()
        }
    }

    fn usage(&mut self, data: &Value, events: &mut Vec<StreamEvent>) {
        if !data.is_object() {
            return;
        }
        if self.fallback_index.is_none()
            && let Some(iteration) = data["iterations"]
                .as_array()
                .and_then(|rows| rows.iter().rfind(|row| row["type"] == "fallback_message"))
        {
            self.fallback("", iteration, None);
        }
        let iterations = array(data, "iterations")
            .filter(|row| matches!(str_at(row, "type"), "message" | "fallback_message"))
            .map(|row| (str_at(row, "model").to_owned(), counts(row, None)))
            .collect::<Vec<_>>();
        let mut current = self.output.data.usage.as_ref().filter(|_| self.anthropic);
        if let Some((last, prior)) = iterations.split_last()
            && self.output.data.continuation.model_fallback.is_some()
        {
            self.declined = prior.to_vec();
            current = Some(&last.1);
        }
        let usage = counts(data, current);
        self.reported_reasoning |= data["output_tokens_details"]["thinking_tokens"].is_u64();
        self.output.usage(usage, events);
    }

    fn fallback(&mut self, from: &str, served: &Value, category: Option<&str>) {
        self.output.served_model(served);
        let Some(route) = &self.output.data.route else {
            return;
        };
        let from = if from.is_empty() {
            &self.requested
        } else {
            from
        };
        self.output.data.continuation.model_fallback = Some(ModelFallback {
            declined: Vec::new(),
            from: from.into(),
            to: route.model.clone(),
            category: category.map(str::to_owned),
        });
    }

    fn start(&mut self, n: u64, block: &Value, events: &mut Vec<StreamEvent>) {
        match str_at(block, "type") {
            "text" => self.output.text(n, str_at(block, "text"), false, events),
            "thinking" => {
                self.output.text(n, str_at(block, "thinking"), true, events);
                self.output
                    .signature(n, str_at(block, "signature"), false, false);
            }
            "redacted_thinking" => self.output.signature(n, str_at(block, "data"), true, false),
            "fallback" => {
                let from = self
                    .fallback_index
                    .and(self.output.data.continuation.model_fallback.as_ref())
                    .map_or_else(
                        || str_at(&block["from"], "model").into(),
                        |f| f.from.clone(),
                    );
                self.fallback(&from, &block["to"], block["trigger"]["category"].as_str());
                self.triggers
                    .push(block["trigger"]["category"].as_str().map(str::to_owned));
                self.fallback_index = Some(n);
                // The first model's text survives. Its thinking and tool calls do not.
                self.output.slots.retain(|index, slot| {
                    *index > n
                        || slot
                            .part
                            .as_ref()
                            .is_some_and(|part| matches!(part.content, Content::Text { .. }))
                });
                self.empty_tool_input.retain(|index, _| *index > n);
            }
            "tool_use" => {
                self.output
                    .tool(n, str_at(block, "id"), str_at(block, "name"), "", events);
                if block["input"].is_object() {
                    self.empty_tool_input.insert(n, block["input"].to_string());
                }
            }
            _ => {}
        }
    }

    fn stop_block(&mut self, n: u64, events: &mut Vec<StreamEvent>) {
        self.stopped.insert(n);
        let args = self.empty_tool_input.remove(&n);
        self.output.complete_tool(n, args.as_deref(), events);
    }

    fn message(&mut self, data: &Value, events: &mut Vec<StreamEvent>) {
        self.output.data.continuation.response_id = data["id"].as_str().map(str::to_owned);
        self.transformations(data);
        self.output.served_model(data);
        self.usage(&data["usage"], events);
    }

    fn transformations(&mut self, data: &Value) {
        let Some(changes) = data["input_transformations"].as_array() else {
            return;
        };
        let counts = &mut self.output.data.continuation.dropped_thinking_blocks;
        counts.clear();
        for change in changes
            .iter()
            .filter(|change| change["type"] == "thinking_dropped")
        {
            let reason = match str_at(change, "reason") {
                "prefix_binding_mismatch" => "prefix",
                "model_binding_mismatch" => "model",
                "organization_binding_mismatch" => "organization",
                _ => "other",
            };
            let (count, first) = counts.entry(reason).or_default();
            *count += 1;
            if first.is_none()
                && let Some((message, part)) = str_at(change, "path")
                    .strip_prefix("messages.")
                    .and_then(|path| path.split_once(".content."))
                && let (Ok(message), Ok(part)) = (message.parse::<usize>(), part.parse::<usize>())
            {
                *first = Some(format!("messages.{message}.content.{part}"));
            }
        }
    }

    fn stop_message(&mut self, events: &mut Vec<StreamEvent>) {
        let facts = &mut self.output.data.continuation;
        if let Some(fallback) = &mut facts.model_fallback {
            for ((_, usage), category) in self.declined.iter_mut().zip(&self.triggers) {
                usage.unbilled = free_refusal(usage, category.as_deref());
            }
            fallback.declined = std::mem::take(&mut self.declined);
        }
        if self.anthropic
            && self.stop_reason.as_deref() == Some("refusal")
            && let Some(mut usage) = self.output.data.usage.clone()
        {
            usage.unbilled = free_refusal(
                &usage,
                facts
                    .stop_details
                    .as_ref()
                    .and_then(|v| v["category"].as_str()),
            );
            self.output.usage(usage, events);
        }
        self.output
            .finish(self.stop_reason.as_deref().unwrap_or("stop"), events);
        self.output.terminal(TerminalKind::Finished, "message_stop");
    }
}

impl StreamCodec for Stream {
    fn feed(&mut self, event: Event) -> Vec<StreamEvent> {
        let mut events = Vec::new();
        if self.output.ended() {
            return events;
        }
        let Event::Json { data, .. } = event else {
            return events;
        };
        let kind = self.output.event(&data);
        let n = data["index"].as_u64().unwrap_or(0);
        let open = !self.stopped.contains(&n) && self.fallback_index.is_none_or(|i| n >= i);
        match kind.as_str() {
            "message_start" => {
                self.message(&data["message"], &mut events);
                events.push(StreamEvent::Progress);
            }
            "ping" if self.thinking_open => events.push(StreamEvent::Progress),
            "content_block_start" if open => {
                let block = &data["content_block"];
                self.thinking_open = block["type"] == "thinking";
                self.start(n, block, &mut events)
            }
            "content_block_delta" if open => {
                let delta = &data["delta"];
                match str_at(delta, "type") {
                    "text_delta" => self
                        .output
                        .text(n, str_at(delta, "text"), false, &mut events),
                    "thinking_delta"
                        if self.thinking_open
                            && str_at(delta, "thinking").is_empty()
                            && delta["estimated_tokens"].as_u64().is_some_and(|n| n > 0) =>
                    {
                        events.push(StreamEvent::Progress)
                    }
                    "thinking_delta" => {
                        self.output
                            .text(n, str_at(delta, "thinking"), true, &mut events)
                    }
                    "signature_delta" => {
                        self.output
                            .signature(n, str_at(delta, "signature"), false, true)
                    }
                    "input_json_delta" => {
                        self.empty_tool_input.remove(&n);
                        self.output
                            .tool(n, "", "", str_at(delta, "partial_json"), &mut events);
                    }
                    _ => {}
                }
            }
            "content_block_stop" if open => {
                self.thinking_open = false;
                self.stop_block(n, &mut events);
            }
            "message_delta" => {
                self.transformations(&data);
                self.transformations(&data["delta"]);
                self.usage(&data["usage"], &mut events);
                if let Some(reason) = data["delta"]["stop_reason"].as_str() {
                    self.stop_reason = Some(reason.into());
                }
                self.output.data.continuation.stop_details =
                    data["delta"].get("stop_details").cloned();
            }
            "message_stop" => self.stop_message(&mut events),
            "error" => {
                let error = &data["error"];
                self.output.failure(error, &kind, &mut events);
                if let Some(
                    code @ ("thread_not_found"
                    | "thread_already_continued"
                    | "thread_continue_in_flight"
                    | "thread_unsupported_request"),
                ) = error.pointer("/details/error_code").and_then(Value::as_str)
                    && let Some(StreamEvent::Error { failure }) = events.last_mut()
                {
                    failure.code = Some(code.into());
                }
            }
            "message" => {
                self.message(&data, &mut events);
                for (i, block) in array(&data, "content").enumerate() {
                    self.start(i as u64, block, &mut events);
                    self.stop_block(i as u64, &mut events);
                }
                self.stop_reason = data["stop_reason"].as_str().map(str::to_owned);
                self.output.data.continuation.stop_details = data.get("stop_details").cloned();
                self.stop_message(&mut events);
            }
            _ => {}
        }
        events
    }
    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        self.output.eof()
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }

    fn needs_reasoning_estimate(&self, reply: &FinalResponse) -> bool {
        !self.reported_reasoning
            && reply.usage.as_ref().is_some_and(|usage| usage.output > 0)
            && reply
                .parts
                .iter()
                .any(|part| matches!(part.content, Content::Thinking { .. }))
    }
}

/// Count visible output only, in estimated tokens of four bytes. The thinking
/// block can contain a summary or no text.
pub fn estimate_reasoning(reply: &mut FinalResponse) {
    let Some(usage) = &mut reply.usage else {
        return;
    };
    let count = |text: &str| u64::try_from(text.len().div_ceil(4)).unwrap_or(u64::MAX);
    let mut visible = 0u64;
    for part in &reply.parts {
        let tokens = match &part.content {
            Content::Text { text } => count(text),
            Content::ToolCall(call) => {
                let mut text = call.name.clone();
                if let Some(raw) = call.input.as_str() {
                    text.push_str(raw);
                } else {
                    text.push_str(&call.input.to_string());
                }
                count(&text)
            }
            _ => continue,
        };
        visible = visible.saturating_add(tokens);
    }
    usage.reasoning = usage.output.saturating_sub(visible);
}
