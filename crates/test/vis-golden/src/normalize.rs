use serde_json::Value;
use std::collections::BTreeMap;
use std::path::Path;

#[derive(Debug)]
pub(crate) struct Normalizer {
    values: BTreeMap<String, Vec<String>>,
    home: String,
    port: u16,
    token: String,
}

impl Normalizer {
    pub(crate) fn new(home: &Path, port: u16, token: &str) -> Self {
        Self {
            values: BTreeMap::new(),
            home: home.to_string_lossy().into(),
            port,
            token: token.into(),
        }
    }

    fn placeholder(&mut self, kind: &str, value: &str) -> String {
        let values = self.values.entry(kind.into()).or_default();
        let index = values.iter().position(|v| v == value).unwrap_or_else(|| {
            values.push(value.into());
            values.len() - 1
        });
        format!("<{kind}-{}>", index + 1)
    }

    pub(crate) fn credential(&mut self, kind: &str, value: &str) {
        self.placeholder(kind, value);
    }

    pub(crate) fn retains_credential(&self, fixture: &[u8]) -> bool {
        ["web-launch-code", "voice-media-ticket", "attach-stream"]
            .into_iter()
            .any(|kind| {
                self.values.get(kind).is_some_and(|codes| {
                    codes.iter().any(|code| {
                        fixture
                            .windows(code.len())
                            .any(|window| window == code.as_bytes())
                    })
                })
            })
    }

    fn text(&mut self, s: &str) -> String {
        let mut s = s.to_owned();
        if !self.token.is_empty() {
            s = s.replace(&self.token, "<token>");
        }
        for kind in ["web-launch-code", "voice-media-ticket", "attach-stream"] {
            if let Some(codes) = self.values.get(kind) {
                for (index, code) in codes.iter().enumerate() {
                    s = s.replace(code, &format!("<{kind}-{}>", index + 1));
                }
            }
        }
        if !self.home.is_empty() {
            s = s.replace(&self.home, "<shadow-home>");
        }
        let mut out = String::new();
        let mut i = 0;
        while i < s.len() {
            if let Some(uuid) = s.get(i..i + 36).filter(|v| is_uuid(v)) {
                let kind = if s[..i].ends_with("block_") {
                    "block-uuid"
                } else {
                    "uuid"
                };
                out.push_str(&self.placeholder(kind, &uuid.to_ascii_lowercase()));
                i += 36;
            } else if let Some(id) = s.get(i..i + 35).filter(|v| {
                v.strip_prefix("vj_")
                    .is_some_and(|hex| hex.bytes().all(|b| b.is_ascii_hexdigit()))
                    && !s.as_bytes().get(i + 35).is_some_and(u8::is_ascii_hexdigit)
            }) {
                out.push_str("vj_");
                out.push_str(&self.placeholder("media-job", id));
                i += 35;
            } else {
                let c = s[i..].chars().next().unwrap();
                out.push(c);
                i += c.len_utf8();
            }
        }
        out
    }

    pub(crate) fn reply(&mut self, reply: &mut Value) {
        // OpenAPI contains fixed example ids and times; they are part of the document.
        if reply.pointer("/body/json/openapi").is_some()
            && let Some(headers) = reply.get_mut("headers")
        {
            self.normalize(headers, "", false, false);
        } else {
            if let Some(prompt) = reply.pointer_mut("/body/json") {
                self.prompt_stats(prompt);
                if (prompt["expires_at_ms"].is_u64() && prompt["code"].is_string()
                    || prompt["require_token"].is_boolean() && prompt["token"].is_string())
                    && let Some(id) = prompt["gateway_id"].as_str()
                    && id.len() == 16
                    && id.bytes().all(|b| b.is_ascii_hexdigit())
                {
                    prompt["gateway_id"] = Value::String(self.placeholder("gateway-id", id));
                }
                if let Some(first) = prompt.get_mut("machine_ids").and_then(|ids| ids.get_mut(0))
                    && let Some(id) = first.as_str()
                    && id.len() == 16
                    && id.bytes().all(|b| b.is_ascii_hexdigit())
                {
                    *first = Value::String(self.placeholder("gateway-id", id));
                }
            }
            self.normalize(reply, "", false, false);
        }
    }

    fn prompt_stats(&mut self, prompt: &mut Value) {
        if !prompt["runtime"].is_object() || !prompt["audience"].is_string() {
            return;
        }
        if let Some(messages) = prompt.get_mut("messages").and_then(Value::as_array_mut) {
            let mut has_session = false;
            for message in messages
                .iter_mut()
                .filter(|m| m["tag"] == "session-context")
            {
                has_session = true;
                self.session_prompt_stats(message);
                if let Some(parts) = message.get_mut("parts").and_then(Value::as_array_mut) {
                    for part in parts {
                        self.session_prompt_stats(part);
                    }
                }
            }
            if has_session {
                self.session_prompt_stats(prompt);
            }
        }
    }

    fn session_prompt_stats(&mut self, value: &mut Value) {
        if let Some(text) = value["digest"].as_str()
            && text.len() == 16
            && text.bytes().all(|b| b.is_ascii_hexdigit())
        {
            value["digest"] = Value::String(self.placeholder("prompt-digest", text));
        }
        if value["tokens"].is_u64() {
            value["tokens"] = Value::String("<estimated-tokens>".into());
        }
    }

    fn normalize(&mut self, value: &mut Value, key: &str, status: bool, handshake: bool) {
        match value {
            Value::Object(object) => {
                let status = object.contains_key("pid")
                    && object.contains_key("db")
                    && object.contains_key("protocol");
                let handshake =
                    object.contains_key("min_client") && object.contains_key("min_gateway");
                let cache_sample =
                    object.get("kind").and_then(Value::as_str) == Some("provider-prompt-cache");
                let mut old = std::mem::take(object);
                if key == "access_review"
                    && let Some(id) = old.get("id").and_then(Value::as_str)
                    && id.len() == 64
                    && id.bytes().all(|b| b.is_ascii_hexdigit())
                {
                    old.insert("id".into(), self.placeholder("loose-review", id).into());
                }
                if old.get("stage").is_some_and(Value::is_string)
                    && old.get("pid").is_some_and(Value::is_u64)
                    && old.get("command").is_some_and(Value::is_string)
                    && old.contains_key("log_path")
                {
                    shell_samples(&mut old, &self.home);
                }
                if old.get("token_count_source").and_then(Value::as_str) == Some("svar-estimate")
                    && let Some(entries) = old.get_mut("breakdown").and_then(Value::as_array_mut)
                {
                    for entry in entries {
                        if let Some(tokens) = entry.get_mut("tokens").filter(|v| v.is_u64()) {
                            *tokens = Value::String("<estimated-tokens>".into());
                        }
                    }
                }
                // Workspace builds can enable insertion-ordered JSON maps.
                let ordered: BTreeMap<_, _> = old.into_iter().collect();
                for (key, mut v) in ordered {
                    if cache_sample
                        && v.is_u64()
                        && matches!(key.as_str(), "sample_count" | "input_tokens")
                    {
                        v = Value::String("<rolling-cache-sample>".into());
                    }
                    self.normalize(&mut v, &key, status, handshake);
                    object.insert(self.text(&key), v);
                }
            }
            Value::Array(values) => {
                for v in values {
                    self.normalize(v, key, status, handshake);
                }
            }
            Value::String(s) => {
                let normalized = match key {
                    "etag" | "if-none-match" if !s.is_empty() => {
                        let (weak, tag) = s
                            .strip_prefix("W/")
                            .map_or(("", s.as_str()), |tag| ("W/", tag));
                        if let Some(tag) =
                            tag.strip_prefix('"').and_then(|tag| tag.strip_suffix('"'))
                        {
                            format!("{weak}\"{}\"", self.placeholder("etag", tag))
                        } else {
                            self.placeholder("unquoted-etag", s)
                        }
                    }
                    "id" if status && s.len() == 16 && s.bytes().all(|b| b.is_ascii_hexdigit()) => {
                        self.placeholder("gateway-id", s)
                    }
                    "build" if handshake && !s.is_empty() => "<engine-build>".into(),
                    "version" if handshake && !s.is_empty() => "<engine-version>".into(),
                    "gateway_version" if !s.is_empty() => "<engine-version>".into(),
                    "db" if status && s.starts_with('/') => "<database-path>".into(),
                    "application_server_key"
                        if s.len() == 87
                            && s.starts_with('B')
                            && s.bytes()
                                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_')) =>
                    {
                        self.placeholder("web-push-public-key", s)
                    }
                    "base_url" if s.starts_with("http://127.0.0.1:") => self.address(s),
                    "clock" | "timestamp" | "last_activity_at" | "started_at" if iso_time(s) => {
                        "<timestamp-iso>".into()
                    }
                    "detail" => self.text(&diagnostic_duration(s)),
                    "meta_summary" if s.starts_with("golden/golden-chat ") => display_metrics(s),
                    "text" if s.starts_with("# Golden session\n") => {
                        self.text(&markdown_metrics(s))
                    }
                    "generation" if s.starts_with("sha256:") && s.len() == 71 => {
                        self.placeholder("access-generation", s)
                    }
                    "payload_sha256"
                        if s.len() == 64 && s.bytes().all(|b| b.is_ascii_hexdigit()) =>
                    {
                        "<snapshot-digest>".into()
                    }
                    "vis_version" if !s.is_empty() => "<engine-version>".into(),
                    "addresses" => self.address(s),
                    "x-vis-client-pid" if s.parse::<u32>().is_ok() => self.placeholder("pid", s),
                    "query" => self.query(s),
                    _ => self.text(s),
                };
                *s = normalized;
            }
            Value::Number(n) => {
                let kind = match key {
                    "pid" if n.as_u64().is_some_and(|n| n > 0) => Some("pid"),
                    "port"
                        if status && n.as_u64().is_some_and(|n| n > 0 && n <= u16::MAX as u64) =>
                    {
                        Some("port")
                    }
                    key if timestamp_key(key)
                        && n.as_u64().is_some_and(|n| n >= 1_000_000_000_000) =>
                    {
                        *value = Value::String("<timestamp-ms>".into());
                        return;
                    }
                    "duration_ms"
                    | "elapsed_ms"
                    | "duration_ms_total"
                    | "active_ms"
                    | "wall_ms"
                    | "active_duration_ms"
                    | "wall_duration_ms"
                    | "llm_full_duration_ms"
                    | "latest_age_ms"
                    | "gc_time_ms_total"
                        if n.as_f64().is_some_and(|n| n >= 0.0) =>
                    {
                        *value = Value::String("<duration-ms>".into());
                        return;
                    }
                    "gc_count_total"
                    | "heap_committed_bytes"
                    | "heap_used_bytes"
                    | "heap_max_bytes"
                    | "process_rss_bytes"
                    | "thread_count"
                        if n.as_u64().is_some() =>
                    {
                        *value = Value::String("<process-metric>".into());
                        return;
                    }
                    "tokens_per_second" if n.as_f64().is_some_and(|n| n >= 0.0) => {
                        *value = Value::String("<token-rate>".into());
                        return;
                    }
                    "estimated_input_tokens"
                    | "estimate_difference_tokens"
                    | "reminder_tokens"
                    | "headroom_tokens"
                        if n.is_i64() || n.is_u64() =>
                    {
                        *value = Value::String("<estimated-tokens>".into());
                        return;
                    }
                    "estimate_difference_percent" => {
                        *value = Value::String("<estimate-percent>".into());
                        return;
                    }
                    "payload_bytes" if n.as_u64().is_some_and(|n| n > 0) => {
                        *value = Value::String("<snapshot-payload-bytes>".into());
                        return;
                    }
                    _ => None,
                };
                if let Some(kind) = kind {
                    *value = Value::String(self.placeholder(kind, &n.to_string()));
                }
            }
            _ => {}
        }
    }

    fn query(&mut self, value: &str) -> String {
        value
            .split('&')
            .map(|pair| {
                if let Some(prefix) = pair.strip_prefix("id_prefix=")
                    && prefix.len() == 8
                    && let Some(index) = self
                        .values
                        .get("uuid")
                        .and_then(|ids| ids.iter().position(|id| id.starts_with(prefix)))
                {
                    return format!("id_prefix=<uuid-{}-prefix>", index + 1);
                }
                self.text(pair)
            })
            .collect::<Vec<_>>()
            .join("&")
    }

    fn address(&mut self, s: &str) -> String {
        let Some((scheme, host_port)) = s.split_once("://") else {
            return self.text(s);
        };
        let Some((host, port)) = host_port.rsplit_once(':') else {
            return self.text(s);
        };
        let host = if host
            .parse::<std::net::Ipv4Addr>()
            .is_ok_and(|ip| !ip.is_loopback())
        {
            self.placeholder("interface-address", host)
        } else {
            self.text(host)
        };
        let (port, path) = port
            .split_once('/')
            .map_or((port, String::new()), |(port, path)| {
                (port, format!("/{path}"))
            });
        let port = if port.parse() == Ok(self.port) {
            self.placeholder("port", port)
        } else if scheme == "http"
            && host == "127.0.0.1"
            && path == "/v1"
            && port.parse::<u16>().is_ok()
        {
            self.placeholder("provider-port", port)
        } else {
            self.text(port)
        };
        format!("{scheme}://{host}:{port}{path}")
    }
}

fn shell_samples(row: &mut serde_json::Map<String, Value>, home: &str) {
    for key in ["cpu_ms", "rss_bytes", "cpu_percent", "uptime_ms"] {
        if let Some(value) = row
            .get_mut(key)
            .filter(|v| v.is_u64() || key == "cpu_percent" && v.as_f64().is_some_and(|n| n >= 0.0))
        {
            *value = Value::String(
                if key == "uptime_ms" {
                    "<duration-ms>"
                } else {
                    "<process-metric>"
                }
                .into(),
            );
        }
    }
    let Some(Value::String(path)) = row.get_mut("log_path") else {
        return;
    };
    if let Some((date, rest)) = path
        .strip_prefix(home)
        // The recorder and replay can stage the data root separately from HOME.
        .map(|path| {
            path.strip_prefix("/.vis")
                .filter(|p| p.starts_with('/'))
                .unwrap_or(path)
        })
        .and_then(|path| path.strip_prefix("/logs/"))
        .and_then(|path| path.split_once("/shell/"))
        && date.len() == 10
        && date.bytes().enumerate().all(|(i, b)| {
            if matches!(i, 4 | 7) {
                b == b'-'
            } else {
                b.is_ascii_digit()
            }
        })
        && date[5..7]
            .parse::<u8>()
            .is_ok_and(|n| (1..=12).contains(&n))
        && date[8..].parse::<u8>().is_ok_and(|n| (1..=31).contains(&n))
    {
        *path = format!("{home}/logs/<shell-log-date>/shell/{rest}");
    }
}

fn timestamp_key(key: &str) -> bool {
    key.ends_with("_at")
        || key.ends_with("_at_ms")
        || matches!(
            key,
            "timestamp"
                | "timestamp_ms"
                | "ts"
                | "at"
                | "at_ms"
                | "last_activity_ms"
                | "last_seen"
                | "server_time_ms"
        )
}

fn iso_time(s: &str) -> bool {
    let b = s.as_bytes();
    b.len() >= 20
        && b[0..4].iter().all(u8::is_ascii_digit)
        && b[4] == b'-'
        && b[7] == b'-'
        && b[10] == b'T'
        && b[13] == b':'
        && b[16] == b':'
}

fn diagnostic_duration(s: &str) -> String {
    for (field, marker) in [
        ("\"duration_ms\":", "\"<duration-ms>\""),
        (":duration-ms ", "<duration-ms>"),
    ] {
        if let Some((prefix, tail)) = s.split_once(field) {
            let value = tail.trim_start();
            let end = value.find([',', '}', ' ']).unwrap_or(value.len());
            if value[..end]
                .parse::<f64>()
                .is_ok_and(|n| n.is_finite() && n >= 0.0)
            {
                let space = &tail[..tail.len() - value.len()];
                return format!("{prefix}{field}{space}{marker}{}", &value[end..]);
            }
        }
    }
    s.into()
}

fn display_metrics(text: &str) -> String {
    text.split("  ·  ")
        .map(|part| {
            if part
                .strip_suffix(" tok/s")
                .is_some_and(|s| s.parse::<f64>().is_ok())
            {
                "<token-rate> tok/s"
            } else if part
                .strip_suffix("ms")
                .or_else(|| part.strip_suffix('s'))
                .is_some_and(|s| s.parse::<f64>().is_ok())
            {
                "<duration>"
            } else {
                part
            }
        })
        .collect::<Vec<_>>()
        .join("  ·  ")
}

fn markdown_metrics(text: &str) -> String {
    text.split_inclusive('\n')
        .map(|line| {
            if line.starts_with("| Active | ") {
                return "| Active | <duration> |\n".into();
            }
            if line.starts_with("<summary>▸ RAW EXECUTION · ") {
                return "<summary>▸ RAW EXECUTION · <duration></summary>\n".into();
            }
            if !line.starts_with("_golden/golden-chat ") {
                return line.to_owned();
            }
            line.split(" · ")
                .map(|part| {
                    let value = part.trim().trim_end_matches('_');
                    if let Some(rate) = value.strip_suffix(" tok/s")
                        && rate.parse::<f64>().is_ok()
                    {
                        " <token-rate> tok/s ".into()
                    } else if value.ends_with("ms") || value.ends_with('s') {
                        format!(
                            " <duration>{}",
                            if part.ends_with("_\n") { "_\n" } else { "" }
                        )
                    } else {
                        part.to_owned()
                    }
                })
                .collect::<Vec<_>>()
                .join(" · ")
        })
        .collect()
}

fn is_uuid(s: &str) -> bool {
    s.bytes().enumerate().all(|(i, b)| match i {
        8 | 13 | 18 | 23 => b == b'-',
        _ => b.is_ascii_hexdigit(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn keeps_identity_and_literal_counters() {
        let id = "af4555ce-a2d9-4fe3-b2e1-2fcac41659d4";
        let mut n = Normalizer::new(Path::new("/tmp/test"), 9876, "secret");
        let mut v = json!({"id":id,"ref":format!("á:/tmp/test/{id}?secret"),"created_at":1795651728425_u64,"total":17,"timestamp_ms":0});
        n.reply(&mut v);
        assert_eq!(
            v,
            json!({"id":"<uuid-1>","ref":"á:<shadow-home>/<uuid-1>?<token>","created_at":"<timestamp-ms>","total":17,"timestamp_ms":0})
        );
        let mut next = json!({"id":"195acf45-ac5d-4408-bae4-e78f55674f59","ref":id});
        n.reply(&mut next);
        assert_eq!(next, json!({"id":"<uuid-2>","ref":"<uuid-1>"}));
        let mut blocks = json!({"id": format!("block_{id}"), "ref": format!("logs/block_{id}")});
        n.reply(&mut blocks);
        assert_eq!(
            blocks,
            json!({"id": "block_<block-uuid-1>", "ref": "logs/block_<block-uuid-1>"})
        );
    }
    #[test]
    fn keeps_media_job_identity_and_prefix() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let id = "vj_0123456789abcdef0123456789abcdef";
        assert_eq!(
            n.text(&format!("/v1/speech/jobs/{id}")),
            "/v1/speech/jobs/vj_<media-job-1>"
        );
        assert_eq!(n.text(id), "vj_<media-job-1>");
        assert_eq!(n.text("vj_a123"), "vj_a123");
    }

    #[test]
    fn replaces_only_the_captured_launch_code() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        n.credential("web-launch-code", "disposable-launch-code");
        n.credential("voice-media-ticket", "disposable-media-ticket");
        assert!(n.retains_credential(b"disposable-media-ticket"));
        assert!(!n.retains_credential(b"<voice-media-ticket-1>"));
        assert_eq!(n.text("disposable-media-ticket"), "<voice-media-ticket-1>");
        let mut v = json!({"body":{"json":{
            "code":"disposable-launch-code", "expires_at_ms":1750000000000_u64,
            "gateway_id":"025df962bd1d35a6"
        }}});
        n.reply(&mut v);
        assert_eq!(
            v["body"]["json"],
            json!({
                "code":"<web-launch-code-1>", "expires_at_ms":"<timestamp-ms>",
                "gateway_id":"<gateway-id-1>"
            })
        );
        let mut v = json!({"body":{"code":"fixed-error-code"}});
        n.reply(&mut v);
        assert_eq!(v["body"]["code"], "fixed-error-code");
    }

    #[test]
    fn normalizes_machine_lead_and_device_seen_without_hiding_order() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({"body":{"json":{"machine_ids":["025df962bd1d35a6","1234567890abcdef","a-machine"],"device":{"last_seen":1750000000000_u64}}}});
        n.reply(&mut v);
        assert_eq!(
            v["body"]["json"],
            json!({"machine_ids":["<gateway-id-1>","1234567890abcdef","a-machine"],"device":{"last_seen":"<timestamp-ms>"}})
        );
        let mut other = json!({"body":{"json":{"reason":"unchanged"}}});
        n.reply(&mut other);
        assert_eq!(other["body"]["json"], json!({"reason":"unchanged"}));
    }

    #[test]
    fn keeps_provider_usage_but_not_rolling_samples_or_estimate_breakdowns() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({
            "input_tokens": 60,
            "meta_summary": "golden/golden-chat  ·  30→6  ·  139.5 tok/s  ·  ~$0.0002  ·  79ms",
            "cache": {"kind": "provider-prompt-cache", "sample_count": 3, "input_tokens": 90},
            "estimate": {"token_count_source": "svar-estimate", "breakdown": [{"label": "Tools", "tokens": 5}]}
        });
        n.reply(&mut v);
        assert_eq!(
            v,
            json!({
                "input_tokens": 60,
                "meta_summary": "golden/golden-chat  ·  30→6  ·  <token-rate> tok/s  ·  ~$0.0002  ·  <duration>",
                "cache": {"kind": "provider-prompt-cache", "sample_count": "<rolling-cache-sample>", "input_tokens": "<rolling-cache-sample>"},
                "estimate": {"token_count_source": "svar-estimate", "breakdown": [{"label": "Tools", "tokens": "<estimated-tokens>"}]}
            })
        );
    }

    #[test]
    fn normalizes_process_sampling_and_keeps_configured_windows() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({
            "fresh_for_ms": 60000, "latest_age_ms": 9, "llm_full_duration_ms": 41,
            "gc_count_total": 5, "gc_time_ms_total": 26,
            "heap_used_bytes": 191, "heap_committed_bytes": 288,
            "heap_max_bytes": 512, "thread_count": 19
        });
        n.reply(&mut v);
        assert_eq!(
            v,
            json!({
                "fresh_for_ms": 60000, "latest_age_ms": "<duration-ms>",
                "llm_full_duration_ms": "<duration-ms>", "gc_count_total": "<process-metric>",
                "gc_time_ms_total": "<duration-ms>", "heap_used_bytes": "<process-metric>",
                "heap_committed_bytes": "<process-metric>", "heap_max_bytes": "<process-metric>",
                "thread_count": "<process-metric>"
            })
        );
    }

    #[test]
    fn shell_samples_keep_status_absence_and_real_log_layout() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({
            "stage":"run", "pid":123, "command":"printf ok", "status":"running",
            "cpu_ms":0, "cpu_percent":0.3, "rss_bytes":2048, "uptime_ms":17,
            "log_path":"/tmp/app/.vis/logs/2026-12-05/shell/s1/printf.log", "attach":null,
            "user_data":{"cpu_ms":29,"uptime_ms":25},
        });
        n.reply(&mut v);
        assert_eq!(v["cpu_ms"], "<process-metric>");
        assert_eq!(v["cpu_percent"], "<process-metric>");
        assert_eq!(v["rss_bytes"], "<process-metric>");
        assert_eq!(v["uptime_ms"], "<duration-ms>");
        assert_eq!(
            v["log_path"],
            "<shadow-home>/logs/<shell-log-date>/shell/s1/printf.log"
        );
        assert!(v["attach"].is_null());
        assert_eq!(v["status"], "running");
        assert_eq!(v["user_data"], json!({"cpu_ms":29,"uptime_ms":25}));
        let mut v = json!({"stage":"run","pid":124,"command":"printf ok",
                          "cpu_ms":null,"log_path":"/tmp/app/tmp/bash.log"});
        n.reply(&mut v);
        assert!(v["cpu_ms"].is_null());
        assert!(v.get("cpu_percent").is_none());
        assert_eq!(v["log_path"], "<shadow-home>/tmp/bash.log");
    }

    #[test]
    fn only_removes_prompt_stats_that_use_session_ids() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let fixed = json!({"tag":"system-prompt","digest":"145af25ccf525928","tokens":33});
        let part = json!({"content":"ctx: af4555ce-a2d9-4fe3-b2e1-2fcac41659d4","digest":"b5ff95579ef11606","chars":41,"tokens":9});
        let mut v = json!({"body":{"json":{"runtime":{"id":"python"},"audience":"leader",
            "digest":"5b33ee978a4efe35","tokens":42,"messages":[fixed,{"tag":"session-context","digest":"b5ff95579ef11606","tokens":9,"parts":[part]}]}}});
        n.reply(&mut v);
        let prompt = &v["body"]["json"];
        assert_eq!(prompt["messages"][0], fixed);
        assert_eq!(prompt["digest"], "<prompt-digest-2>");
        assert_eq!(prompt["tokens"], "<estimated-tokens>");
        let message = &prompt["messages"][1];
        assert_eq!(message["digest"], "<prompt-digest-1>");
        assert_eq!(
            message["parts"][0],
            json!({"content":"ctx: <uuid-1>","digest":"<prompt-digest-1>","chars":41,"tokens":"<estimated-tokens>"})
        );
    }

    #[test]
    fn keeps_other_fields_in_json_diagnostics() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v =
            json!({"detail": r#"{"status":"done","iteration":1,"duration_ms":7E-4,"forms":2}"#});
        n.reply(&mut v);
        assert_eq!(
            v["detail"],
            r#"{"status":"done","iteration":1,"duration_ms":"<duration-ms>","forms":2}"#
        );
    }

    #[test]
    fn normalizes_measured_use_and_keeps_provider_billing() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({"completed_at":1795651728426_u64,"clock":"2026-12-04T13:41:38.784144+01:00","detail":"{:duration-ms 7E-4, :forms 1}","started_at":0,"duration_ms_total":18,"tokens_per_second":12.5,"estimated_input_tokens":109,"input_tokens":30,"output_tokens":6});
        n.reply(&mut v);
        assert_eq!(
            v,
            json!({"completed_at":"<timestamp-ms>","clock":"<timestamp-iso>", "detail":"{:duration-ms <duration-ms>, :forms 1}","started_at":0,"duration_ms_total":"<duration-ms>","tokens_per_second":"<token-rate>","estimated_input_tokens":"<estimated-tokens>","input_tokens":30,"output_tokens":6})
        );
    }

    #[test]
    fn normalizes_loopback_provider_port_separately() {
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut v = json!({"addresses":["http://127.0.0.1:5300"],"base_url":"http://127.0.0.1:5600/v1","other_url":"https://example.test:5600/v1"});
        n.reply(&mut v);
        assert_eq!(
            v,
            json!({"addresses":["http://127.0.0.1:<port-1>"], "base_url":"http://127.0.0.1:<provider-port-1>/v1", "other_url":"https://example.test:5600/v1"})
        );
    }

    #[test]
    fn normalizes_only_display_metrics_in_golden_markdown() {
        let text = "# Golden session\n| Active | 2s |\n<summary>▸ RAW EXECUTION · 2ms</summary>\nThe answer is 42 ms.\n_golden/golden-chat  ·  30→6  ·  88.0 tok/s  ·  ~$0.0002  ·  71ms · 71ms_\n";
        let mut n = Normalizer::new(Path::new("/tmp/app"), 5300, "");
        let mut value = json!({"text":text});
        n.reply(&mut value);
        let out = value["text"].as_str().unwrap();
        assert!(out.contains("| Active | <duration> |"));
        assert!(out.contains("RAW EXECUTION · <duration>"));
        assert!(out.contains("The answer is 42 ms."));
        assert!(
            out.contains("30→6  ·  <token-rate> tok/s  ·  ~$0.0002  ·  <duration> ·  <duration>_")
        );
    }
}
