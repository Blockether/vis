//! OpenAI-compatible Chat Completions.
use super::*;

mod history;

pub use history::{History, HistorySpan};

fn render(messages: &[Message], disable_reasoning_echo: bool, provider: &str) -> Vec<Value> {
    let mut parts = Vec::new();
    for message in messages {
        let (mut content, mut thinking, mut calls, mut results) =
            (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        for part in &message.parts {
            match &part.content {
                Content::Text { text } => content.push(json!({"type":"text","text":text})),
                Content::Image { url, detail } => {
                    let mut image = json!({"url":url});
                    optional(&mut image, "detail", detail.as_deref());
                    content.push(json!({"type":"image_url","image_url":image}));
                }
                Content::Audio { media_type, data } if accepts_input(crate::presets::ApiStyle::Chat, message.role, &part.content) => {
                    content.push(json!({"type":"input_audio","input_audio":{
                        "format":chat_audio_format(media_type),"data":data
                    }}));
                }
                Content::Video { media_type, data } if accepts_provider_input(crate::presets::ApiStyle::Chat, provider, message.role, &part.content) => {
                    content.push(json!({"type":"video_url","video_url":{"url":format!("data:{media_type};base64,{data}")}}));
                }
                Content::Document { name, media_type, data } if accepts_input(crate::presets::ApiStyle::Chat, message.role, &part.content) => {
                    content.push(json!({"type":"file","file":{
                        "filename":name,"file_data":format!("data:{media_type};base64,{data}")
                    }}));
                }
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => {}
                Content::Thinking { text, redacted: false, .. } if !disable_reasoning_echo && !text.trim().is_empty() => thinking.push(text.as_str()),
                Content::Thinking { .. } => {}
                Content::ToolCall(call) => calls.push(json!({"id":call.id,"type":"function","function":{"name":call.name,"arguments":call.input.to_string()}})),
                Content::ToolResult { id, text, .. } => results.push(json!({"role":"tool","tool_call_id":id,"content":text})),
            }
        }
        if !content.is_empty() || !thinking.is_empty() || !calls.is_empty() {
            let content = match content.as_slice() {
                [] => json!(""),
                [single] if single["type"] == "text" => single["text"].clone(),
                _ => json!(content),
            };
            let mut item = json!({"role":message.role.as_str(),"content":content});
            if !thinking.is_empty() {
                item["reasoning_content"] = json!(thinking.join("\n"));
            }
            if !calls.is_empty() {
                item["tool_calls"] = json!(calls);
            }
            parts.push(item);
        }
        parts.extend(results);
    }
    parts
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    build_request_with_history(request, facts, None)
}

pub fn build_request_with_history(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    history: Option<&HistorySpan>,
) -> HttpRequest {
    let history = history.and_then(|history| history.split(request, facts));
    let render_messages = || {
        json!(render(
            &replay(request, facts, Style::Chat),
            facts.disable_reasoning_echo,
            &facts.provider
        ))
    };
    let messages = history
        .as_ref()
        .map_or_else(render_messages, |_| Value::Null);
    let mut body = json!({"model":request.model,"messages":messages});
    optional(
        &mut body,
        "reasoning_effort",
        request.reasoning_effort.clone(),
    );
    optional(
        &mut body,
        if facts.completion_token_limit {
            "max_completion_tokens"
        } else {
            "max_tokens"
        },
        request.max_tokens,
    );
    optional(&mut body, "prompt_cache_key", cache_key::cache_key(request));
    if stream_requested(request, facts) {
        body["stream"] = json!(true);
        if !facts.disable_stream_usage {
            body["stream_options"] = json!({"include_usage":true});
        }
    }
    merge_extra(&mut body, facts, &["tools", "tool_choice"]);
    if facts.disable_stream_usage {
        obj(&mut body).remove("stream_options");
    }
    tools(
        request,
        &mut body,
        Style::Chat,
        facts.strip_additional_properties,
    );
    let body = if let Some(history) = history {
        if let Some(bytes) = body
            .as_object()
            .and_then(|body| history.encode(body, facts).ok())
        {
            bytes
        } else {
            obj(&mut body).insert("messages".into(), render_messages());
            body.to_string().into_bytes()
        }
    } else {
        body.to_string().into_bytes()
    };
    inference_post_bytes(
        request,
        facts,
        "/chat/completions",
        body,
        stream_requested(request, facts),
        Headers::new(),
    )
}

fn content_text(value: &Value, out: &mut String) {
    match value {
        Value::String(s) => out.push_str(s),
        Value::Array(values) => values.iter().for_each(|v| content_text(v, out)),
        Value::Object(_) => match value["type"].as_str() {
            Some("message") => content_text(&value["content"], out),
            Some("text" | "input_text" | "output_text" | "text_delta") | None => {
                content_text(
                    value
                        .get("text")
                        .or_else(|| value.get("delta"))
                        .unwrap_or(&Value::Null),
                    out,
                );
            }
            _ => {}
        },
        _ => {}
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(&request.model, facts),
        }
    }
}

impl StreamCodec for Stream {
    fn feed(&mut self, event: Event) -> Vec<StreamEvent> {
        let mut events = Vec::new();
        let out = &mut self.output;
        if out.ended() {
            return events;
        }
        match event {
            Event::Done => {
                if !out.finish_emitted {
                    out.finish("stop", &mut events);
                }
                out.terminal(TerminalKind::Done, "[DONE]");
            }
            Event::Json { data, .. } => {
                out.event(&data);
                out.served_model(&data);
                if data["error"].is_object() {
                    out.failure(&data["error"], "error", &mut events);
                    return events;
                }
                if let Some(id) = data["id"].as_str() {
                    out.data.continuation.response_id = Some(id.into());
                }
                if let Some(choice) = array(&data, "choices")
                    .find(|choice| choice["index"].as_u64().unwrap_or(0) == 0)
                {
                    let delta = if choice["delta"].is_object() {
                        &choice["delta"]
                    } else {
                        &choice["message"]
                    };
                    for key in ["reasoning_content", "reasoning", "thinking"] {
                        let mut reasoning = String::new();
                        content_text(&delta[key], &mut reasoning);
                        if !reasoning.is_empty() {
                            out.text(0, &reasoning, true, &mut events);
                            break;
                        }
                    }
                    let mut content = String::new();
                    content_text(&delta["content"], &mut content);
                    if let Some(text) = delta["refusal"].as_str().filter(|s| !s.is_empty()) {
                        let previous = out
                            .data
                            .continuation
                            .stop_details
                            .as_ref()
                            .and_then(|v| v["reason"].as_str())
                            .unwrap_or_default();
                        out.data.continuation.stop_details =
                            Some(json!({"reason":format!("{previous}{text}")}));
                    }
                    out.text(1, &content, false, &mut events);
                    for image in array(delta, "images") {
                        if let Some((media, data)) = str_at(&image["image_url"], "url")
                            .strip_prefix("data:")
                            .and_then(|url| url.split_once(";base64,"))
                            .filter(|(media, _)| media.starts_with("image/"))
                        {
                            out.image(media, data, &mut events);
                        }
                    }
                    for (n, tool) in array(delta, "tool_calls").enumerate() {
                        let idx = tool["index"].as_u64().unwrap_or(n as u64).saturating_add(2);
                        out.tool(
                            idx,
                            str_at(tool, "id"),
                            str_at(&tool["function"], "name"),
                            str_at(&tool["function"], "arguments"),
                            &mut events,
                        );
                    }
                    if let Some(raw) = choice["finish_reason"]
                        .as_str()
                        .filter(|raw| !raw.is_empty())
                    {
                        let pending: Vec<_> =
                            out.slots.keys().copied().filter(|i| *i >= 2).collect();
                        if matches!(raw, "tool_calls" | "function_call" | "stop" | "end") {
                            for i in pending {
                                out.complete_tool(i, None, &mut events);
                            }
                        }
                        if raw == "stop" && out.data.continuation.stop_details.is_some() {
                            out.finish("refusal", &mut events);
                            out.data.continuation.raw_finish_reason = Some(raw.into());
                        } else {
                            out.finish(raw, &mut events);
                        }
                    }
                }
                if data["usage"].is_object() {
                    out.usage(openai_usage(&data["usage"]), &mut events);
                }
            }
        }
        events
    }

    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        let out = &mut self.output;
        if !out.ended() && out.finish_emitted {
            out.terminal(TerminalKind::Finished, "finish_reason");
        }
        out.eof()
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }
}
