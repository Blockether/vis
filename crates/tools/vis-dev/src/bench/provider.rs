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

use super::chat::{self, Delta, Finish, Request, Role, Usage};
use super::http::Opening;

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
        let body = Opening::read(&mut reader)?.body(&mut reader)?;
        let (kind, data) = answer(&body, gate)?;
        write!(
            writer,
            "HTTP/1.1 200 OK\r\nContent-Type: {kind}\r\nContent-Length: {}\r\n\r\n{data}",
            data.len()
        )?;
        writer.flush()?;
    }
}

/// The content type and the text of the answer.
fn answer(body: &[u8], gate: &Gate) -> io::Result<(&'static str, String)> {
    let Ok(Request { messages, .. }) = serde_json::from_slice(body) else {
        return Ok(("application/json", chat::MODELS.into()));
    };
    // The gateway can add context after the prompt, so read the whole current turn.
    let start = messages
        .iter()
        .rposition(|row| row.role == Role::Assistant && row.tool_calls.is_none())
        .map_or(0, |index| index.saturating_add(1));
    let current = messages.get(start..).unwrap_or_default();
    let has_result = current.iter().any(|row| row.role == Role::Tool);
    let says = |marker: &str| {
        let mut prompts = current.iter().filter(|row| row.role == Role::User);
        prompts.any(|row| row.text().contains(marker))
    };
    let (delta, finish) = if has_result {
        (Delta::text(TOOL_ANSWER), Finish::Stop)
    } else if says(TOOL) {
        let call = Delta::call("call_bench", TOOL_NAME, r#"{"code":"print(6 * 7)"}"#);
        (call, Finish::ToolCalls)
    } else {
        if says(HOLD) {
            hold(gate);
        }
        (Delta::text(ANSWER), Finish::Stop)
    };
    let text = [
        chat::part(Delta::assistant())?,
        chat::part(delta)?,
        chat::finish(finish)?,
        chat::usage(Usage {
            prompt_tokens: 30,
            completion_tokens: 6,
            total_tokens: 36,
        })?,
        chat::DONE.into(),
    ];
    Ok(("text/event-stream", text.concat()))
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
