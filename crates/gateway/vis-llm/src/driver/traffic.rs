//! Count provider payloads, excluding headers, framing and TLS. No content leaves this module.
use super::*;
mod prefix;
pub(super) use prefix::Prefixes;
use serde_json::json;

#[derive(Default)]
pub(super) struct Traffic {
    http: usize,
    websocket: usize,
    input_bytes: usize,
    compressed: usize,
    continuation: usize,
    sent: usize,
    received: usize,
    first: Option<u64>,
    started: Option<u64>,
    encoding: u64,
    detail: bool,
    prefix: Option<prefix::Prefix>,
    system: usize,
    tools: usize,
    history: usize,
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
            && let Ok(body) = serde_json::from_slice::<Value>(bytes)
        {
            let delta =
                body.get("previous_response_id").is_some() || body["thread"]["type"] == "continue";
            self.continuation += usize::from(delta);
            let size = |key: &str| body.get(key).map_or(0, |v| v.to_string().len());
            self.system += size("instructions") + size("system") + size("systemInstruction");
            self.tools += size("tools");
            let embedded = body
                .get("input")
                .or_else(|| body.get("messages"))
                .and_then(Value::as_array)
                .into_iter()
                .flatten()
                .filter(|m| matches!(m["role"].as_str(), Some("developer" | "system")))
                .map(|m| m.to_string().len())
                .sum::<usize>();
            self.system += embedded;
            self.history +=
                (size("messages") + size("input") + size("contents")).saturating_sub(embedded);
            self.prefix = Some(prefix::Prefix::from_body(body, delta));
        }
    }

    pub(super) fn report(&self, ok: bool) -> Value {
        let mut data = json!({
            "http_requests":self.http, "websocket_requests":self.websocket,
            "request_bytes":self.sent,"uncompressed_bytes":self.input_bytes,
            "response_bytes":self.received,"encode_ms":self.encoding,
            "ttft_ms":self.first.zip(self.started).map(|(at,start)|at.saturating_sub(start)),
            "zstd_requests":self.compressed,"ok":ok
        });
        if self.detail {
            data["images"] = json!(self.prefix.as_ref().map(prefix::Prefix::images));
            data["continuations"] = json!(self.continuation);
            data["system_bytes"] = json!(self.system);
            data["tools_bytes"] = json!(self.tools);
            data["history_bytes"] = json!(self.history);
        }
        data
    }
}

impl Slot {
    pub(super) fn encoded(&self, elapsed: u64) {
        if let Some(stats) = &self.traffic {
            stats.borrow_mut().encoding += elapsed;
        }
    }

    pub(super) fn received(&self, bytes: usize) {
        if let Some(stats) = &self.traffic {
            stats.borrow_mut().received += bytes;
        }
    }

    pub(super) fn output(&self, event: &StreamEvent, now: u64) {
        if let Some(stats) = &self.traffic
            && match event {
                StreamEvent::TextDelta { text, .. }
                | StreamEvent::ThinkingTitle { text }
                | StreamEvent::ThinkingDelta { text, .. } => !text.is_empty(),
                StreamEvent::ToolCallStart { .. }
                | StreamEvent::ToolCallDelta { .. }
                | StreamEvent::ToolCallEnd { .. } => true,
                _ => false,
            }
        {
            stats.borrow_mut().first.get_or_insert(now);
        }
    }
}

/// Only the first-party Codex Responses HTTP endpoint accepts this encoding.
/// Keep the original bytes until the endpoint accepts the request.
pub(super) fn compressed(request: &HttpRequest, provider: &str) -> Option<Vec<u8>> {
    if provider != "openai-codex"
        || request.url != "https://chatgpt.com/backend-api/codex/responses"
        || request.body.len() < 4096
        || request.headers.keys().any(|k| {
            k.eq_ignore_ascii_case("content-encoding") || k.eq_ignore_ascii_case("content-length")
        })
    {
        return None;
    }
    let bytes = vis_codec::compression::compress(&request.body).ok()?;
    (bytes.len() < request.body.len()).then_some(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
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
        req.headers
            .insert("Content-Encoding".into(), "other".into());
        assert!(compressed(&req, "openai-codex").is_none());
        req.headers.clear();
        req.url.push_str("/other");
        assert!(compressed(&req, "openai-codex").is_none());
    }

    #[test]
    fn detailed_reports_count_images_without_logging_pixels() {
        let mut stats = Traffic::new(true);
        let payload=br#"{"messages":[{"role":"user","content":[{"type":"image","source":{"data":"private"}}]}]}"#;
        stats.request(false, payload, payload.len(), 1);
        let report = stats.report(true);
        assert_eq!(report["images"], 1);
        assert!(!report.to_string().contains("private"));
    }

    #[test]
    fn totals_count_retries_but_never_log_the_payload() {
        let mut stats = Traffic::new(true);
        let payload = br#"{"messages":["private"],"system":"test","tools":[]}"#;
        stats.request(false, payload, 20, 1);
        stats.request(true, payload, payload.len(), 2);
        let summary = stats.report(false);
        assert_eq!(summary["uncompressed_bytes"], payload.len() * 2);
        assert_eq!(summary["request_bytes"], payload.len() + 20);
        assert_eq!(summary["system_bytes"], 12);
        assert!(!summary.to_string().contains("private"));
    }
}
