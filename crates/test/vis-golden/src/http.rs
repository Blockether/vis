use serde_json::{Value, json};
use std::cell::RefCell;
use std::collections::BTreeMap;
use std::fs::File;
use std::io::{self, BufRead, BufReader, Read, Write};
use std::net::{TcpStream, ToSocketAddrs};
use std::time::{Duration, Instant};

use crate::{Reply, Request};

const LIMIT: usize = 32 * 1024 * 1024;
const LINE_LIMIT: u64 = 128 * 1024;
const TIMEOUT: Duration = Duration::from_secs(30);

#[derive(Debug)]
pub(crate) struct Target {
    authority: String,
    prefix: String,
    pub(crate) port: u16,
    attach: RefCell<Option<TcpStream>>,
}

fn invalid(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, reason)
}

impl Target {
    pub(crate) fn parse(url: &str, with_token: bool) -> io::Result<Self> {
        let address = url
            .strip_prefix("http://")
            .ok_or_else(|| invalid("use an http:// URL"))?;
        let (authority, prefix) = address.split_once('/').unwrap_or((address, ""));
        let prefix = prefix.trim_end_matches('/');
        if [authority, prefix].iter().any(|s| {
            s.bytes()
                .any(|b| b <= b' ' || b == 127 || b"@?#".contains(&b))
        }) || authority.is_empty()
        {
            return Err(invalid("invalid base URL"));
        }
        let (host, port) = match authority.rsplit_once(':') {
            Some((host, port))
                if !host.is_empty() && !host.ends_with(':') && !port.ends_with(']') =>
            {
                (host, port.parse().map_err(|_| invalid("invalid port"))?)
            }
            _ => (authority, 80),
        };
        if port == 7890 {
            return Err(invalid("port 7890 is reserved for the live gateway"));
        }
        if with_token && !matches!(host, "127.0.0.1" | "[::1]") {
            return Err(invalid("send tokens only to a literal loopback address"));
        }
        Ok(Self {
            authority: format!("{host}:{port}"),
            prefix: if prefix.is_empty() {
                String::new()
            } else {
                format!("/{prefix}")
            },
            port,
            attach: RefCell::default(),
        })
    }

    pub(crate) fn send(&self, req: &Request) -> io::Result<Reply> {
        if req.body.is_some() && req.body_base64.is_some() {
            return Err(invalid("request has both JSON and raw bytes"));
        }
        let mut asset = match req.body_asset.as_deref() {
            None => None,
            Some("decision-archive")
                if req.method == "POST"
                    && req.path == "/v1/decisions/models"
                    && self.prefix.is_empty()
                    && req.query.is_none()
                    && matches!(
                        self.authority.rsplit_once(':').map(|(h, _)| h),
                        Some("127.0.0.1" | "[::1]")
                    ) =>
            {
                if req.body.is_some() || req.body_base64.is_some() {
                    return Err(invalid("request has both an asset and an inline body"));
                }
                let file = std::env::var_os("VIS_TEST_DECISION_ARCHIVE")
                    .filter(|value| !value.is_empty())
                    .ok_or_else(|| invalid("the decision archive is not staged"))?;
                Some(File::open(file)?)
            }
            Some(_) => return Err(invalid("unknown request asset or invalid target")),
        };
        let encoded = req.body.as_ref().map(serde_json::to_vec).transpose()?;
        let raw = req
            .body_base64
            .as_ref()
            .map(|code| base64::Engine::decode(&base64::engine::general_purpose::STANDARD, code))
            .transpose()
            .map_err(|_| invalid("invalid base64 request body"))?;
        let bytes = raw.as_deref().or(encoded.as_deref());
        let addr = self
            .authority
            .to_socket_addrs()?
            .next()
            .ok_or_else(|| invalid("no address"))?;
        let mut stream = TcpStream::connect_timeout(&addr, TIMEOUT)?;
        stream.set_read_timeout(Some(TIMEOUT))?;
        stream.set_write_timeout(Some(TIMEOUT))?;
        let query = req
            .query
            .as_ref()
            .map_or_else(String::new, |q| format!("?{q}"));
        let target = format!("{}{}{query}", self.prefix, req.path);
        if !req.method.bytes().all(|b| b.is_ascii_uppercase())
            || !target.starts_with('/')
            || target.bytes().any(|b| b <= b' ' || b == 127 || b == b'#')
        {
            return Err(invalid("invalid request target"));
        }
        write!(
            stream,
            "{} {target} HTTP/1.1\r\nHost: {}\r\nConnection: close\r\n",
            req.method, self.authority
        )?;
        for (name, value) in &req.headers {
            if !name
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
                || value.bytes().any(|b| b < b' ' || b == 127)
            {
                return Err(invalid("invalid request header"));
            }
            write!(stream, "{name}: {value}\r\n")?;
        }
        if let Some(bytes) = bytes {
            write!(stream, "Content-Length: {}\r\n\r\n", bytes.len())?;
            stream.write_all(bytes)?;
        } else if let Some(file) = &mut asset {
            write!(stream, "Content-Length: {}\r\n\r\n", file.metadata()?.len())?;
            if let Err(error) = io::copy(file, &mut stream) {
                // A gateway can refuse a large body without reading it.
                return receive(BufReader::new(stream), req).or(Err(error));
            }
        } else {
            stream.write_all(b"\r\n")?;
        }
        let retained = if req.sse_keep_open {
            if req.method != "GET" || req.path != "/v1/attach" || req.sse_until != ["stream.ready"]
            {
                return Err(invalid(
                    "only an attach ready read can keep its stream open",
                ));
            }
            Some(stream.try_clone()?)
        } else {
            None
        };
        let reply = receive(BufReader::new(stream), req)?;
        if reply.body.get("stopped").and_then(Value::as_bool) == Some(true) && retained.is_some() {
            self.attach.replace(retained);
        }
        Ok(reply)
    }
}

fn line(reader: &mut impl BufRead) -> io::Result<String> {
    let mut line = String::new();
    reader.take(LINE_LIMIT).read_line(&mut line)?;
    if line.len() as u64 == LINE_LIMIT && !line.ends_with('\n') {
        return Err(invalid("line too large"));
    }
    Ok(line)
}

fn trimmed(line: &str) -> &str {
    line.strip_suffix('\n')
        .map_or(line, |s| s.strip_suffix('\r').unwrap_or(s))
}

fn receive(mut reader: impl BufRead, request: &Request) -> io::Result<Reply> {
    let status_line = line(&mut reader)?;
    let mut words = status_line.split_ascii_whitespace();
    if !matches!(words.next(), Some("HTTP/1.1" | "HTTP/1.0")) {
        return Err(invalid("invalid HTTP reply"));
    }
    let status = words
        .next()
        .and_then(|s| s.parse().ok())
        .ok_or_else(|| invalid("missing status"))?;
    let mut headers: BTreeMap<String, Vec<String>> = BTreeMap::new();
    let mut total = 0;
    loop {
        let raw = line(&mut reader)?;
        total += raw.len();
        if raw.is_empty() || total > LIMIT {
            return Err(invalid("invalid reply headers"));
        }
        let raw = trimmed(&raw);
        if raw.is_empty() {
            break;
        }
        let (key, value) = raw
            .split_once(':')
            .ok_or_else(|| invalid("invalid reply header"))?;
        headers
            .entry(key.to_ascii_lowercase())
            .or_default()
            .push(value.trim_matches([' ', '\t']).into());
    }
    let get = |key| {
        headers
            .get(key)
            .and_then(|v| v.first())
            .map(String::as_str)
            .unwrap_or("")
    };
    let content_type = get("content-type").split(';').next().unwrap_or("");
    let encoding = get("content-encoding");
    let body = if request.method == "HEAD" || matches!(status, 100..=199 | 204 | 304) {
        json!({"empty": true})
    } else {
        let chunked = get("transfer-encoding").eq_ignore_ascii_case("chunked");
        let length = if chunked || get("content-length").is_empty() {
            None
        } else {
            Some(
                get("content-length")
                    .parse::<u64>()
                    .map_err(|_| invalid("invalid content length"))?,
            )
        };
        let mut input: Box<dyn Read> = if chunked {
            Box::new(Chunks {
                reader,
                remaining: 0,
                end: false,
            })
        } else if let Some(length) = length {
            Box::new(reader.take(length))
        } else {
            Box::new(reader)
        };
        if !request.sse_until.is_empty()
            && content_type == "text/event-stream"
            && matches!(encoding, "" | "identity")
        {
            sse(BufReader::new(input.take(LIMIT as u64)), request)?
        } else {
            let mut bytes = Vec::new();
            input
                .by_ref()
                .take((LIMIT + 1) as u64)
                .read_to_end(&mut bytes)?;
            if bytes.len() > LIMIT {
                return Err(invalid("reply body too large"));
            }
            if length.is_some_and(|length| length != bytes.len() as u64) {
                return Err(io::ErrorKind::UnexpectedEof.into());
            }
            if bytes.is_empty() {
                json!({"empty": true})
            } else if !matches!(encoding, "" | "identity") {
                json!({"base64": base64(&bytes)})
            } else if req_is_snapshot(request) && status == 200 {
                snapshot(&bytes)?
            } else if (content_type == "application/json" || content_type.ends_with("+json"))
                && let Ok(body) = serde_json::from_slice::<Value>(&bytes)
            {
                json!({"json": body})
            } else if let Ok(text) = std::str::from_utf8(&bytes) {
                json!({"text": text})
            } else {
                json!({"base64": base64(&bytes)})
            }
        }
    };
    headers.retain(|key, _| {
        matches!(
            key.as_str(),
            "content-type" | "etag" | "cache-control" | "vary" | "location" | "allow"
        ) || key.starts_with("access-control-")
            || key.starts_with("x-vis-")
    });
    Ok(Reply {
        status,
        headers,
        body,
    })
}

fn req_is_snapshot(req: &Request) -> bool {
    req.method == "GET" && req.path.ends_with("/snapshot")
}

// Snapshot payloads can contain private paths. Keep only the public manifest.
fn snapshot(bytes: &[u8]) -> io::Result<Value> {
    if !bytes.starts_with(b"VISSNAP\0") || bytes.len() < 16 {
        return Err(invalid("invalid Vis snapshot header"));
    }
    let version = u32::from_be_bytes(bytes[8..12].try_into().unwrap());
    let size = u32::from_be_bytes(bytes[12..16].try_into().unwrap()) as usize;
    let manifest = bytes
        .get(16..16 + size)
        .ok_or_else(|| invalid("truncated Vis snapshot manifest"))?;
    let manifest: Value = serde_json::from_slice(manifest)?;
    Ok(json!({"snapshot": {"version": version, "manifest": manifest}}))
}

struct Chunks<R> {
    reader: R,
    remaining: u64,
    end: bool,
}

impl<R: BufRead> Read for Chunks<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if self.end || buf.is_empty() {
            return Ok(0);
        }
        if self.remaining == 0 {
            let header = line(&mut self.reader)?;
            let size = trimmed(&header).split(';').next().unwrap_or("");
            self.remaining =
                u64::from_str_radix(size, 16).map_err(|_| invalid("invalid chunk size"))?;
            if self.remaining == 0 {
                self.end = true;
                return Ok(0);
            }
        }
        let limit = self.remaining.min(buf.len() as u64) as usize;
        let n = self.reader.read(&mut buf[..limit])?;
        if n == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        self.remaining -= n as u64;
        if self.remaining == 0 {
            let mut end = [0; 2];
            self.reader.read_exact(&mut end)?;
            if end != *b"\r\n" {
                return Err(invalid("missing chunk terminator"));
            }
        }
        Ok(n)
    }
}

fn sse(mut reader: impl BufRead, request: &Request) -> io::Result<Value> {
    let mut frames = vec![];
    let mut fields = vec![];
    let mut data = vec![];
    let mut event = String::new();
    let deadline = Instant::now() + TIMEOUT;
    while Instant::now() < deadline {
        let raw = line(&mut reader)?;
        if raw.is_empty() {
            return Ok(json!({"sse": frames, "stopped": false}));
        }
        let raw = trimmed(&raw);
        if raw.is_empty() {
            let payload = serde_json::from_str::<Value>(&data.join("\n")).ok();
            let kind = payload
                .as_ref()
                .and_then(|v| v.get("type"))
                .and_then(Value::as_str);
            if kind == Some("subscription.ready")
                && let Some(path) = &request.subscription_gate
            {
                match std::fs::OpenOptions::new()
                    .write(true)
                    .create_new(true)
                    .open(path)
                {
                    Ok(_) => (),
                    Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
                    Err(error) => return Err(error),
                }
            }
            let ready = request
                .sse_until
                .iter()
                .find(|stop| event == **stop || kind == Some(stop));
            let stop = ready.filter(|_| {
                request.sse_match.iter().all(|(key, value)| {
                    payload
                        .as_ref()
                        .and_then(|json| json.get(key))
                        .and_then(Value::as_str)
                        == Some(value)
                })
            });
            if !fields.is_empty() || !data.is_empty() {
                frames.push(json!({"fields": fields, "data": payload.map_or_else(|| json!({"text": data}), |v| json!({"json": v}))}));
            }
            if let Some(stop) = stop {
                let mut reply = json!({"sse": frames, "stopped": true});
                // Preserve the wave 1 representation when no condition is used.
                if !request.sse_match.is_empty() {
                    reply["stop_event"] = json!(stop);
                }
                return Ok(reply);
            }
            fields.clear();
            data.clear();
            event.clear();
        } else if let Some(value) = raw.strip_prefix("data:") {
            data.push(value.strip_prefix(' ').unwrap_or(value).to_owned());
        } else {
            if let Some(value) = raw.strip_prefix("event:") {
                event = value.strip_prefix(' ').unwrap_or(value).to_owned();
            }
            fields.push(raw.to_owned());
        }
    }
    Err(io::Error::new(
        io::ErrorKind::TimedOut,
        "SSE stop event did not arrive",
    ))
}

fn base64(bytes: &[u8]) -> String {
    const ALPHABET: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for c in bytes.chunks(3) {
        let b = c.get(1).copied().unwrap_or(0);
        let d = c.get(2).copied().unwrap_or(0);
        out.push(ALPHABET[(c[0] >> 2) as usize] as char);
        out.push(ALPHABET[((c[0] & 3) << 4 | b >> 4) as usize] as char);
        out.push(if c.len() > 1 {
            ALPHABET[((b & 15) << 2 | d >> 6) as usize] as char
        } else {
            '='
        });
        out.push(if c.len() > 2 {
            ALPHABET[(d & 63) as usize] as char
        } else {
            '='
        });
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chunked_sse_stops_at_ready_without_reading_next_chunk() {
        let body = "id: 5\r\ndata: {\"type\":\"subscription.ready\"}\r\n\r\n";
        let wire = format!(
            "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Type: text/event-stream\r\nX-Vis-Ping: pong\r\n\r\n{:X}\r\n{body}\r\ninvalid chunk follows",
            body.len()
        );
        let req = Request {
            sse_until: vec!["subscription.ready".into()],
            ..Request::default()
        };
        let reply = receive(BufReader::new(wire.as_bytes()), &req).unwrap();
        assert_eq!(reply.status, 200);
        assert_eq!(reply.headers["x-vis-ping"], ["pong"]);
        assert_eq!(reply.body["stopped"], true);
        assert_eq!(reply.body["sse"][0]["fields"], json!(["id: 5"]));
    }

    #[test]
    fn reject_live_port_nonlocal_tokens_and_truncated_bodies() {
        assert!(Target::parse("http://localhost:7890", false).is_err());
        assert!(Target::parse("http://127.0.0.1:17890", true).is_ok());
        assert!(Target::parse("http://example.test:17890", true).is_err());
        assert!(
            receive(
                &b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nx"[..],
                &Request::default()
            )
            .is_err()
        );
    }

    #[test]
    fn replay_gate_opens_only_after_subscription_ready() {
        let marker = std::env::temp_dir().join(crate::fresh_id().unwrap());
        let request = Request {
            subscription_gate: Some(marker.clone()),
            ..Request::default()
        };
        let payload = b"id: 5\ndata: {\"type\":\"turn.started\"}\n\n";
        let _ = sse(&payload[..], &request).unwrap();
        assert!(!marker.exists());
        let payload = b"data: {\"type\":\"subscription.ready\"}\n\n";
        let reply = sse(&payload[..], &request).unwrap();
        assert_eq!(std::fs::read(&marker).unwrap(), b"");
        std::fs::remove_file(marker).unwrap();
        assert_eq!(
            reply["sse"][0]["data"]["json"]["type"],
            "subscription.ready"
        );
    }

    #[test]
    fn rejects_a_request_with_two_bodies() {
        let target = Target::parse("http://127.0.0.1:17890", false).unwrap();
        let request = Request {
            body: Some(json!({})),
            body_base64: Some("/w==".into()),
            ..Request::default()
        };
        assert_eq!(
            target.send(&request).err().unwrap().to_string(),
            "request has both JSON and raw bytes"
        );
    }

    #[test]
    fn request_assets_cannot_target_remote_hosts_or_other_routes() {
        let mut request = Request {
            body_asset: Some("decision-archive".into()),
            method: "POST".into(),
            path: "/v1/decisions/models".into(),
            ..Request::default()
        };
        let remote = Target::parse("http://example.test:17890", false).unwrap();
        assert_eq!(
            remote.send(&request).err().unwrap().to_string(),
            "unknown request asset or invalid target"
        );
        let local = Target::parse("http://127.0.0.1:17890", true).unwrap();
        request.path = "/v1/other".into();
        assert_eq!(
            local.send(&request).err().unwrap().to_string(),
            "unknown request asset or invalid target"
        );
        request.path = "/v1/decisions/models".into();
        let prefixed = Target::parse("http://127.0.0.1:17890/other", true).unwrap();
        assert_eq!(
            prefixed.send(&request).err().unwrap().to_string(),
            "unknown request asset or invalid target"
        );
        request.query = Some("other=1".into());
        assert_eq!(
            local.send(&request).err().unwrap().to_string(),
            "unknown request asset or invalid target"
        );
        request.query = None;
        request.body = Some(json!({}));
        assert_eq!(
            local.send(&request).err().unwrap().to_string(),
            "request has both an asset and an inline body"
        );
    }

    #[test]
    fn binary_and_bodyless_replies() {
        let req = Request::default();
        let not_modified = receive(
            &b"HTTP/1.1 304 Not Modified\r\nETag: \"x\"\r\nContent-Length: 42\r\n\r\n"[..],
            &req,
        )
        .unwrap();
        assert_eq!(not_modified.body, json!({"empty": true}));
        assert_eq!(not_modified.headers["etag"], ["\"x\""]);
        let reply = receive(
            &b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n\xff\xfe"[..],
            &req,
        )
        .unwrap();
        assert_eq!(reply.body, json!({"base64": "//4="}));
    }
    #[test]
    fn session_sse_stop_requires_the_bound_turn_and_keeps_event_ids() {
        let payload = b"id: 5\nevent: turn.completed\ndata: {\"turn_id\": \"other\"}\n\nid: 6\nevent: turn.completed\ndata: {\"turn_id\": \"mine\"}\n\n";
        let reply = sse(
            &payload[..],
            &Request {
                sse_until: vec!["turn.completed".into()],
                sse_match: BTreeMap::from([("turn_id".into(), "mine".into())]),
                ..Request::default()
            },
        )
        .unwrap();
        assert_eq!(reply["stop_event"], "turn.completed");
        assert_eq!(reply["sse"][0]["fields"][0], "id: 5");
        assert_eq!(reply["sse"][1]["fields"][0], "id: 6");
    }

    #[test]
    fn snapshot_keeps_public_manifest_without_payload() {
        let manifest = br#"{"format_version":1}"#;
        let mut bytes = b"VISSNAP\0\x00\x00\x00\x01".to_vec();
        bytes.extend((manifest.len() as u32).to_be_bytes());
        bytes.extend(manifest);
        assert_eq!(
            snapshot(&bytes).unwrap(),
            json!({"snapshot":{"version":1,"manifest":{"format_version":1}}})
        );
        bytes.extend(b"private payload");
        assert_eq!(
            snapshot(&bytes).unwrap(),
            json!({"snapshot":{"version":1,"manifest":{"format_version":1}}})
        );
        assert!(snapshot(&bytes[..20]).is_err());
    }
}
