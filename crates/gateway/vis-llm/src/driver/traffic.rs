//! Count provider payloads, excluding headers, framing and TLS. No content leaves this module.
use super::*;
use vis_llm_providers::{canonical::Usage, ports::Header};
mod prefix;
pub(super) use prefix::Prefixes;
use serde::{Deserialize, Serialize};
use std::{borrow::Cow, num::Saturating};
use vis_contract::{
    foreign::{self, filled, given, object, text},
    nullable::Nullable,
};

#[derive(Default)]
pub(super) struct Traffic {
    http: Saturating<usize>,
    websocket: Saturating<usize>,
    input_bytes: Saturating<usize>,
    compressed: Saturating<usize>,
    continuation: Saturating<usize>,
    sent: Saturating<usize>,
    received: Saturating<usize>,
    first: Option<u64>,
    started: Option<u64>,
    encoding: Saturating<u64>,
    detail: bool,
    prefix: Option<prefix::Prefix>,
    system: Saturating<usize>,
    tools: Saturating<usize>,
    history: Saturating<usize>,
}

/// What one model call sent and received, as the log line shows it.
#[derive(Debug, Serialize)]
pub(super) struct Report {
    http_requests: Saturating<usize>,
    websocket_requests: Saturating<usize>,
    request_bytes: Saturating<usize>,
    uncompressed_bytes: Saturating<usize>,
    response_bytes: Saturating<usize>,
    encode_ms: Saturating<u64>,
    ttft_ms: Option<u64>,
    zstd_requests: Saturating<usize>,
    ok: bool,
    /// This field and the four after it are only in a detailed report.
    #[serde(skip_serializing_if = "Nullable::is_absent")]
    pub(super) images: Nullable<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    continuations: Option<Saturating<usize>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    system_bytes: Option<Saturating<usize>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tools_bytes: Option<Saturating<usize>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    history_bytes: Option<Saturating<usize>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) caption_candidate: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cache_read_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cache_write_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prefix: Option<prefix::Change>,
}

/// The log of a description that failed.
#[derive(Debug, Serialize)]
pub(super) struct FailedCaption {
    pub(super) caption_failure: String,
}

/// The log of a description: the model that wrote it and its cost.
#[derive(Debug, Serialize)]
pub(super) struct Caption<'a> {
    pub(super) caption_usage: Option<&'a Usage>,
    pub(super) caption_model: &'a str,
    pub(super) caption_provider: &'a str,
    pub(super) caption_cost_usd: Option<f64>,
}

#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(super) enum Measured<'a> {
    Call(&'a Report),
    Caption(Caption<'a>),
    FailedCaption(FailedCaption),
}

/// What the driver measured, for the log of the host.
#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct Measurement<'a>(Measured<'a>);

impl<'a> From<Measured<'a>> for Measurement<'a> {
    fn from(data: Measured<'a>) -> Self {
        Self(data)
    }
}

/// The parts of a request that the report measures. Each API has its own names for them.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Payload {
    #[serde(deserialize_with = "given")]
    previous_response_id: Option<Value>,
    #[serde(deserialize_with = "object")]
    thread: Thread,
    #[serde(deserialize_with = "given")]
    model: Option<Value>,
    #[serde(deserialize_with = "given")]
    tools: Option<Value>,
    #[serde(deserialize_with = "given")]
    tool_choice: Option<Value>,
    #[serde(deserialize_with = "given")]
    instructions: Option<Value>,
    #[serde(deserialize_with = "given")]
    system: Option<Value>,
    #[serde(rename = "systemInstruction", deserialize_with = "given")]
    system_instruction: Option<Value>,
    #[serde(deserialize_with = "given")]
    messages: Option<Value>,
    #[serde(deserialize_with = "given")]
    input: Option<Value>,
    #[serde(deserialize_with = "given")]
    contents: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Thread {
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
}

/// A row of the history: a message, or an item of the Responses API.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Turn<'a> {
    #[serde(borrow, deserialize_with = "text")]
    role: Cow<'a, str>,
}

/// The sender that a role names.
fn sender(role: &str) -> Option<prefix::Kind> {
    match role {
        "user" => Some(prefix::Kind::User),
        "assistant" => Some(prefix::Kind::Assistant),
        "system" | "developer" => Some(prefix::Kind::System),
        _ => None,
    }
}

impl Traffic {
    pub(super) fn new(detail: bool) -> Self {
        Self {
            detail,
            ..Self::default()
        }
    }

    pub(super) fn request(&mut self, socket: bool, bytes: &[u8], sent: usize, now: u64) {
        self.started.get_or_insert(now);
        self.http += usize::from(!socket);
        self.websocket += usize::from(socket);
        self.input_bytes += bytes.len();
        self.sent += sent;
        self.compressed += usize::from(sent < bytes.len());
        if self.detail
            && let Ok(text) = str::from_utf8(bytes)
            && let Ok(body) = foreign::read::<Payload>(text)
        {
            let delta = body.previous_response_id.is_some()
                || body.thread.kind.as_deref() == Some("continue");
            self.continuation += usize::from(delta);
            let size = |field: &Option<Value>| {
                Saturating(field.as_ref().map_or(0, |v| v.to_string().len()))
            };
            self.system +=
                size(&body.instructions) + size(&body.system) + size(&body.system_instruction);
            self.tools += size(&body.tools);
            let turns = body.input.as_ref().or(body.messages.as_ref());
            let turns = turns.and_then(Value::as_array).into_iter().flatten();
            let embedded = turns
                .filter(|turn| {
                    sender(&foreign::view::<Turn<'_>>(*turn).role) == Some(prefix::Kind::System)
                })
                .map(|turn| Saturating(turn.to_string().len()))
                .sum::<Saturating<usize>>();
            self.system += embedded;
            self.history += size(&body.messages) + size(&body.input) + size(&body.contents);
            self.history -= embedded;
            self.prefix = Some(prefix::Prefix::of(body, delta));
        }
    }

    pub(super) fn report(&self, ok: bool) -> Report {
        let detail = |count| self.detail.then_some(count);
        let ttft = self.first.zip(self.started);
        Report {
            http_requests: self.http,
            websocket_requests: self.websocket,
            request_bytes: self.sent,
            uncompressed_bytes: self.input_bytes,
            response_bytes: self.received,
            encode_ms: self.encoding,
            ttft_ms: ttft.map(|(at, start)| at.saturating_sub(start)),
            zstd_requests: self.compressed,
            ok,
            images: if self.detail {
                self.prefix.as_ref().map(prefix::Prefix::images).into()
            } else {
                Nullable::Absent
            },
            continuations: detail(self.continuation),
            system_bytes: detail(self.system),
            tools_bytes: detail(self.tools),
            history_bytes: detail(self.history),
            caption_candidate: None,
            input_tokens: None,
            cache_read_tokens: None,
            cache_write_tokens: None,
            prefix: None,
        }
    }
}

impl Slot {
    pub(super) fn encoded(&self, elapsed: u64) {
        if let Some(stats) = &self.traffic {
            stats.lock().encoding += elapsed;
        }
    }

    pub(super) fn received(&self, bytes: usize) {
        if let Some(stats) = &self.traffic {
            stats.lock().received += bytes;
        }
    }

    pub(super) fn output(&self, event: &StreamEvent, now: u64) {
        if let Some(stats) = &self.traffic
            && match event {
                StreamEvent::TextDelta { text, .. } | StreamEvent::ThinkingDelta { text, .. } => {
                    !text.is_empty()
                }
                StreamEvent::ToolCallStart { .. }
                | StreamEvent::ToolCallDelta { .. }
                | StreamEvent::ToolCallEnd { .. } => true,
                StreamEvent::Progress
                | StreamEvent::Usage { .. }
                | StreamEvent::Finish { .. }
                | StreamEvent::Error { .. } => false,
            }
        {
            stats.lock().first.get_or_insert(now);
        }
    }
}

/// Only the first-party Codex Responses HTTP endpoint accepts this encoding.
/// Keep the original bytes until the endpoint accepts the request.
pub(super) fn compressed(request: &HttpRequest, provider: &str) -> Option<Vec<u8>> {
    if provider != "openai-codex"
        || request.url != "https://chatgpt.com/backend-api/codex/responses"
        || request.body.len() < 4096
        || request.headers.has(Header::ContentEncoding)
        || request.headers.has(Header::ContentLength)
    {
        return None;
    }
    let bytes = vis_codec::compression::compress(&request.body).ok()?;
    (bytes.len() < request.body.len()).then_some(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_llm_providers::ports::Method;

    #[test]
    fn only_compress_large_first_party_codex_requests() {
        let mut req = HttpRequest {
            url: "https://chatgpt.com/backend-api/codex/responses".into(),
            method: Method::Post,
            headers: Headers::new(),
            body: vec![b'a'; 32768],
        };
        let packed = compressed(&req, "openai-codex").unwrap();
        assert_eq!(
            vis_codec::compression::decompress(&packed, req.body.len()).unwrap(),
            req.body
        );
        assert!(compressed(&req, "openai").is_none());
        req.headers.insert(Header::ContentEncoding, "other");
        assert!(compressed(&req, "openai-codex").is_none());
        req.headers.remove(Header::ContentEncoding);
        req.url.push_str("/other");
        assert!(compressed(&req, "openai-codex").is_none());
    }

    #[test]
    fn detailed_reports_count_images_without_logging_pixels() {
        let mut stats = Traffic::new(true);
        let payload=br#"{"messages":[{"role":"user","content":[{"type":"image","source":{"data":"private"}}]}]}"#;
        stats.request(false, payload, payload.len(), 1);
        let report = json!(stats.report(true));
        assert_eq!(report["images"], 1);
        assert!(!report.to_string().contains("private"));
    }

    #[test]
    fn totals_count_retries_but_never_log_the_payload() {
        let mut stats = Traffic::new(true);
        let payload = br#"{"messages":["private"],"system":"test","tools":[]}"#;
        stats.request(false, payload, 20, 1);
        stats.request(true, payload, payload.len(), 2);
        let summary = json!(stats.report(false));
        assert_eq!(summary["uncompressed_bytes"], payload.len() * 2);
        assert_eq!(summary["request_bytes"], payload.len() + 20);
        assert_eq!(summary["system_bytes"], 12);
        assert!(!summary.to_string().contains("private"));
    }
}
