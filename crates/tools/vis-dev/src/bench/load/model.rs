//! A loopback Chat model that streams at the pace of a real one.
//!
//! The prompt of a turn carries its plan, so the offered load does not depend on the speed
//! of the gateway. Each piece of text carries the time when the model wrote it.

use std::collections::BTreeMap;
use std::io::{self, BufReader, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::thread;
use std::time::{Duration, Instant};

use serde_json::{Value, json};

use crate::bench::http::{at, read_body, read_head};
use crate::bench::provider::{MODEL, TOOL_NAME};

/// What the model does in one turn.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Plan {
    /// Model requests of the turn. Each one but the last calls a tool.
    pub(super) steps: u64,
    pub(super) pieces: u64,
    pub(super) gap_us: u64,
    pub(super) first_us: u64,
    /// Characters that each tool call prints.
    pub(super) output: u64,
}

const OPEN: &str = "[load:";

impl Plan {
    /// The name of the turns with this plan in the results.
    pub(super) fn name(self) -> &'static str {
        match self.steps {
            1 => "stream",
            _ if self.gap_us >= 10_000 => "tools",
            _ => "heavy",
        }
    }

    pub(super) fn prompt(self, turn: u64) -> String {
        let Self {
            steps,
            pieces,
            gap_us,
            first_us,
            output,
        } = self;
        format!("{OPEN}{turn}:{steps}:{pieces}:{gap_us}:{first_us}:{output}] Do the work.")
    }

    fn parse(text: &str) -> Option<(u64, Self)> {
        let (_, rest) = text.rsplit_once(OPEN)?;
        let mut fields = rest.split_once(']')?.0.split(':').map(str::parse);
        let mut next = || fields.next()?.ok();
        let turn = next()?;
        let plan = Self {
            steps: next()?,
            pieces: next()?,
            gap_us: next()?,
            first_us: next()?,
            output: next()?,
        };
        Some((turn, plan))
    }
}

/// The requests of one turn: when each came in and when its reply was complete.
pub(super) type Requests = Vec<(Instant, Instant)>;

/// What the model got until now. A gateway that keeps its connections opens few.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct Counts {
    pub(super) connections: u32,
    pub(super) requests: u32,
}

impl Counts {
    pub(super) fn since(self, first: Self) -> Self {
        Self {
            connections: self.connections.saturating_sub(first.connections),
            requests: self.requests.saturating_sub(first.requests),
        }
    }
}

#[derive(Debug, Default)]
struct Shared {
    turns: Mutex<BTreeMap<u64, Requests>>,
    connections: AtomicU32,
    requests: AtomicU32,
    turn: AtomicU64,
}

#[derive(Debug)]
pub(super) struct Model {
    pub(super) addr: SocketAddr,
    pub(super) epoch: Instant,
    shared: Arc<Shared>,
}

impl Model {
    pub(super) fn start() -> io::Result<Self> {
        let listener = TcpListener::bind("127.0.0.1:0")?;
        let addr = listener.local_addr()?;
        let epoch = Instant::now();
        let shared = Arc::<Shared>::default();
        let state = Arc::clone(&shared);
        thread::spawn(move || {
            for stream in listener.incoming().flatten() {
                state.connections.fetch_add(1, Ordering::Relaxed);
                let state = Arc::clone(&state);
                thread::spawn(move || serve(stream, epoch, &state));
            }
        });
        Ok(Self {
            addr,
            epoch,
            shared,
        })
    }

    pub(super) fn counts(&self) -> Counts {
        Counts {
            connections: self.shared.connections.load(Ordering::Relaxed),
            requests: self.shared.requests.load(Ordering::Relaxed),
        }
    }

    /// The number of a new turn. One model serves all gateways, so no two of them share a number.
    pub(super) fn next_turn(&self) -> u64 {
        self.shared.turn.fetch_add(1, Ordering::Relaxed)
    }

    /// Take the requests of `turn`.
    pub(super) fn requests(&self, turn: u64) -> Requests {
        let turns = &self.shared.turns;
        let mut turns = turns.lock().unwrap_or_else(PoisonError::into_inner);
        turns.remove(&turn).unwrap_or_default()
    }
}

pub(super) fn micros(epoch: Instant) -> u64 {
    u64::try_from(epoch.elapsed().as_micros()).unwrap_or(u64::MAX)
}

/// The times in a streamed text.
pub(super) fn stamps(text: &str) -> impl Iterator<Item = u64> + '_ {
    text.split(" t")
        .filter_map(|part| part.split_once(';')?.0.parse().ok())
}

fn serve(stream: TcpStream, epoch: Instant, shared: &Shared) -> io::Result<()> {
    stream.set_nodelay(true)?;
    let mut writer = stream.try_clone()?;
    let mut reader = BufReader::with_capacity(1 << 16, stream);
    loop {
        let (_, mut headers) = read_head(&mut reader)?;
        let begin = Instant::now();
        headers.push(("x-bench-request".into(), String::new()));
        let body = read_body(&mut reader, &headers)?;
        shared.requests.fetch_add(1, Ordering::Relaxed);
        let Ok(request) = serde_json::from_slice::<Value>(&body) else {
            let models = json!({"object":"list","data":[{"id":MODEL,"object":"model"}]});
            let text = models.to_string();
            write!(
                writer,
                "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\n\r\n{text}",
                text.len()
            )?;
            continue;
        };
        writer.write_all(
            b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n",
        )?;
        let found = plan(&request);
        reply(
            &mut writer,
            epoch,
            begin,
            found.map(|(_, plan, step)| (plan, step)),
            || {
                if let Some((turn, ..)) = found {
                    let turns = &shared.turns;
                    let mut turns = turns.lock().unwrap_or_else(PoisonError::into_inner);
                    turns.entry(turn).or_default().push((begin, Instant::now()));
                }
            },
        )?;
        writer.write_all(b"0\r\n\r\n")?;
    }
}

/// The turn, its plan and the number of tool results that it already has. A background
/// request, such as a title, has no tools and gets a short answer.
fn plan(request: &Value) -> Option<(u64, Plan, u64)> {
    at(request, "tools").as_array().filter(|t| !t.is_empty())?;
    let mut results = 0_u64;
    for row in at(request, "messages").as_array()?.iter().rev() {
        match at(row, "role").as_str() {
            Some("tool") => results = results.saturating_add(1),
            Some("user") => {
                if let Some((turn, plan)) = Plan::parse(&at(row, "content").to_string()) {
                    return Some((turn, plan, results));
                }
            }
            _ => {}
        }
    }
    None
}

fn event(out: &mut impl Write, choice: &Value) -> io::Result<()> {
    let row = json!({"id":"chatcmpl_load","model":MODEL,"created":0,
        "object":"chat.completion.chunk","choices":[choice]});
    let text = format!("data: {row}\n\n");
    write!(out, "{:x}\r\n{text}\r\n", text.len())?;
    out.flush()
}

/// Stream one reply. `keep` runs before the client can see the end of the reply.
fn reply(
    out: &mut impl Write,
    epoch: Instant,
    begin: Instant,
    plan: Option<(Plan, u64)>,
    keep: impl FnOnce(),
) -> io::Result<()> {
    let delta = |delta: Value| json!({"index":0,"delta":delta,"finish_reason":null});
    event(out, &delta(json!({"role":"assistant"})))?;
    let Some((plan, results)) = plan else {
        event(out, &delta(json!({"content":"Load."})))?;
        event(out, &json!({"index":0,"delta":{},"finish_reason":"stop"}))?;
        return done(out);
    };
    for piece in 0..plan.pieces {
        // Fixed times, so a slow write does not slow the model.
        let after = piece
            .saturating_mul(plan.gap_us)
            .saturating_add(plan.first_us);
        thread::sleep(Duration::from_micros(after).saturating_sub(begin.elapsed()));
        let text = format!(" word t{};", micros(epoch));
        event(out, &delta(json!({"content": text})))?;
    }
    let last = results.saturating_add(1) >= plan.steps;
    if !last {
        let code = json!({"code": format!("print('0123456 ' * {})", plan.output / 8)});
        event(
            out,
            &delta(
                json!({"tool_calls":[{"index":0,"id":format!("call_{}", micros(epoch)),
                "type":"function","function":{"name":TOOL_NAME,"arguments":code.to_string()}}]}),
            ),
        )?;
    }
    let finish = if last { "stop" } else { "tool_calls" };
    keep();
    event(out, &json!({"index":0,"delta":{},"finish_reason":finish}))?;
    done(out)
}

fn done(out: &mut impl Write) -> io::Result<()> {
    let text = "data: [DONE]\n\n";
    write!(out, "{:x}\r\n{text}\r\n", text.len())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;

    const PLAN: Plan = Plan {
        steps: 3,
        pieces: 2,
        gap_us: 0,
        first_us: 0,
        output: 80,
    };

    #[test]
    fn a_request_gives_the_plan_and_the_step_of_its_last_turn() {
        let old = Plan { steps: 9, ..PLAN }.prompt(1);
        let mut request = json!({"tools":[{}],"messages":[
            {"role":"user","content":old}, {"role":"tool","content":"x"},
            {"role":"user","content":[{"type":"text","text":PLAN.prompt(2)}]},
            {"role":"assistant","content":""}, {"role":"tool","content":"x"},
            {"role":"user","content":"A note of the gateway."}]});
        assert_eq!(plan(&request), Some((2, PLAN, 1)));
        request["tools"] = json!([]);
        assert_eq!(plan(&request), None);
    }

    #[test]
    fn a_reply_streams_stamped_text_and_calls_a_tool_until_the_last_step() {
        let epoch = Instant::now();
        let text = |results| {
            let mut out = Vec::new();
            reply(&mut out, epoch, epoch, Some((PLAN, results)), || ()).unwrap();
            String::from_utf8(out).unwrap()
        };
        assert_eq!(stamps(&text(0)).count(), 2);
        assert!(text(1).contains("tool_calls"));
        assert!(!text(2).contains("tool_calls"));
    }

    /// The gateway can end the turn at the finish reason, and the client then takes the requests.
    #[test]
    fn a_request_is_kept_before_the_client_can_see_the_end_of_its_reply() {
        struct Client<'a>(&'a Cell<bool>);
        impl Write for Client<'_> {
            fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
                let text = String::from_utf8_lossy(bytes);
                let is_end = text.contains("\"stop\"") || text.contains("[DONE]");
                assert!(!is_end || self.0.get());
                Ok(bytes.len())
            }
            fn flush(&mut self) -> io::Result<()> {
                Ok(())
            }
        }
        let kept = Cell::new(false);
        let epoch = Instant::now();
        reply(&mut Client(&kept), epoch, epoch, Some((PLAN, 2)), || {
            kept.set(true)
        })
        .unwrap();
        assert!(kept.get());
    }
}
