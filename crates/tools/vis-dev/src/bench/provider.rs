//! A loopback OpenAI-compatible Chat provider that answers at once.
//!
//! - A request whose last message is a tool result gets the final answer.
//! - A user request with `[bench:tool]` gets one `py3` call that prints 42.
//! - A user request with `[bench:hold]` waits until `release` is called.
//! - Every other request gets a short text answer.

use std::io::{self, BufReader, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::{Arc, Condvar, Mutex};
use std::thread;
use std::time::Duration;

use serde_json::{Value, json};

use super::http::{at, read_body, read_head};

pub(crate) const MODEL: &str = "bench-local";
pub(crate) const ANSWER: &str = "Benchmark complete.";
pub(crate) const TOOL_ANSWER: &str = "The result is 42.";
/// The tool of the default runtime.
pub(crate) const TOOL_NAME: &str = "py3";
pub(crate) const TOOL: &str = "[bench:tool]";
pub(crate) const HOLD: &str = "[bench:hold]";

#[derive(Debug, Default)]
struct Gate {
    released: Mutex<u64>,
    changed: Condvar,
}

#[derive(Debug)]
pub(crate) struct Provider {
    pub(crate) addr: SocketAddr,
    gate: Arc<Gate>,
}

impl Provider {
    pub(crate) fn start() -> io::Result<Self> {
        let listener = TcpListener::bind("127.0.0.1:0")?;
        let addr = listener.local_addr()?;
        let gate = Arc::new(Gate::default());
        let shared = gate.clone();
        thread::spawn(move || accept(&listener, &shared));
        Ok(Self { addr, gate })
    }

    /// Let every held request answer.
    pub(crate) fn release(&self) {
        if let Ok(mut generation) = self.gate.released.lock() {
            *generation = generation.wrapping_add(1);
            self.gate.changed.notify_all();
        }
    }
}

fn accept(listener: &TcpListener, gate: &Arc<Gate>) {
    for stream in listener.incoming().flatten() {
        let gate = Arc::clone(gate);
        thread::spawn(move || serve(stream, &gate));
    }
}

fn serve(stream: TcpStream, gate: &Gate) -> io::Result<()> {
    stream.set_nodelay(true)?;
    let mut writer = stream.try_clone()?;
    let mut reader = BufReader::new(stream);
    loop {
        let (_, mut headers) = read_head(&mut reader)?;
        headers.push(("x-bench-request".into(), String::new()));
        let body = read_body(&mut reader, &headers)?;
        let (status, kind, data) = answer(&body, gate);
        let head = format!(
            "HTTP/1.1 {status}\r\nContent-Type: {kind}\r\nContent-Length: {}\r\n\r\n",
            data.len()
        );
        writer.write_all(head.as_bytes())?;
        writer.write_all(&data)?;
        writer.flush()?;
    }
}

fn answer(body: &[u8], gate: &Gate) -> (&'static str, &'static str, Vec<u8>) {
    let Ok(request) = serde_json::from_slice::<Value>(body) else {
        let models = json!({"object":"list","data":[{"id":MODEL,"object":"model"}]});
        return (
            "200 OK",
            "application/json",
            models.to_string().into_bytes(),
        );
    };
    let messages = at(&request, "messages")
        .as_array()
        .map_or(&[][..], Vec::as_slice);
    // The gateway can add context after the prompt, so read the whole current turn.
    let start = messages
        .iter()
        .rposition(|row| at(row, "role") == "assistant" && at(row, "tool_calls").is_null())
        .map_or(0, |index| index.saturating_add(1));
    let current = messages.get(start..).unwrap_or_default();
    let has_result = current.iter().any(|row| at(row, "role") == "tool");
    let says = |marker: &str| {
        let mut prompts = current.iter().filter(|row| at(row, "role") == "user");
        prompts.any(|row| at(row, "content").to_string().contains(marker))
    };
    let call = if has_result {
        None
    } else if says(TOOL) {
        Some(("call_bench", TOOL_NAME, r#"{"code":"print(6 * 7)"}"#))
    } else {
        if says(HOLD) {
            hold(gate);
        }
        None
    };
    let reply = if has_result { TOOL_ANSWER } else { ANSWER };
    ("200 OK", "text/event-stream", chat(call, reply))
}

fn hold(gate: &Gate) {
    let Ok(start) = gate.released.lock() else {
        return;
    };
    let first = *start;
    let _ = gate
        .changed
        .wait_timeout_while(start, Duration::from_secs(120), |now| *now == first);
}

fn chat(call: Option<(&str, &str, &str)>, text: &str) -> Vec<u8> {
    let header =
        json!({"id":"chatcmpl_bench","model":MODEL,"created":0,"object":"chat.completion.chunk"});
    let delta = match call {
        Some((id, name, args)) => json!({"tool_calls":[{"index":0,"id":id,"type":"function",
            "function":{"name":name,"arguments":args}}]}),
        None => json!({"content": text}),
    };
    let finish = if call.is_some() { "tool_calls" } else { "stop" };
    let rows = [
        json!({"choices":[{"index":0,"delta":{"role":"assistant"},"finish_reason":null}]}),
        json!({"choices":[{"index":0,"delta":delta,"finish_reason":null}]}),
        json!({"choices":[{"index":0,"delta":{},"finish_reason":finish}]}),
        json!({"choices":[],"usage":{"prompt_tokens":30,"completion_tokens":6,"total_tokens":36}}),
    ];
    let mut out = String::new();
    for mut row in rows {
        if let (Some(row), Some(header)) = (row.as_object_mut(), header.as_object()) {
            for (key, value) in header {
                row.insert(key.clone(), value.clone());
            }
        }
        out.push_str(&format!("data: {row}\n\n"));
    }
    out.push_str("data: [DONE]\n\n");
    out.into_bytes()
}
