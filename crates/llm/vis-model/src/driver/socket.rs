use super::*;
use vis_providers::{
    canonical::{Message, Role},
    codec::responses::{CodexCursor, CodexSocketRequest, cursor_rejected, socket_event},
    ports::SocketLease,
};

const MAX_SOCKETS: usize = 16;
const MAX_DISABLED: usize = 256;
const SOCKET_AGE: u64 = 3_300_000;

struct OpenSocket(SocketLease);
impl Drop for OpenSocket {
    fn drop(&mut self) {
        self.0.abort.abort();
    }
}
struct Saved {
    url: String,
    headers: Headers,
    socket: OpenSocket,
    generation: u64,
    opened: u64,
    saved: u64,
    turn: String,
    turn_state: Option<String>,
    cursor: Option<CodexCursor>,
    history: Vec<Message>,
}
#[derive(Default)]
pub(super) struct Pool {
    sockets: BTreeMap<String, Saved>,
    disabled: BTreeSet<String>,
    generation: u64,
}
impl Pool {
    pub(super) fn clear(&mut self) {
        self.sockets.clear();
        self.disabled.clear();
    }
    fn disable(&mut self, session: &str) {
        if self.disabled.len() >= MAX_DISABLED
            && let Some(old) = self.disabled.first().cloned()
        {
            self.disabled.remove(&old);
        }
        self.disabled.insert(session.into());
    }
    fn retain(&mut self, session: String, socket: Saved, now: u64) {
        self.sockets
            .retain(|_, entry| now.saturating_sub(entry.opened) < SOCKET_AGE);
        if self.sockets.len() >= MAX_SOCKETS
            && let Some(old) = self
                .sockets
                .iter()
                .min_by_key(|(_, entry)| entry.saved)
                .map(|(k, _)| k.clone())
        {
            self.sockets.remove(&old);
        }
        self.sockets.insert(session, socket);
    }
}

enum Wire {
    New,
    Reuse,
}

impl ModelDriver {
    pub(super) async fn try_socket(
        &self,
        call: &CallRequest,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        slot: &Slot,
        timeout: Timeouts,
    ) -> Option<Result<FinalResponse, Failed>> {
        let port = self.0.socket.as_ref()?.as_ref();
        let session = call.run.session_id.as_str();
        if !port.can_set_headers() || self.0.sockets.borrow().disabled.contains(session) {
            return None;
        }
        let mut replayed = false;
        let mut existing = self.0.sockets.borrow_mut().sockets.remove(session);
        let mut retries = 0;
        loop {
            let now = self.now();
            let (generation, wire) = match existing.as_ref() {
                Some(entry) if now.saturating_sub(entry.opened) < SOCKET_AGE => {
                    (entry.generation, Wire::Reuse)
                }
                _ => {
                    existing = None;
                    let mut pool = self.0.sockets.borrow_mut();
                    pool.generation = pool.generation.wrapping_add(1);
                    (pool.generation, Wire::New)
                }
            };
            let form = CodexSocketRequest::new(request, facts, generation)?;
            if matches!(wire, Wire::Reuse)
                && existing.as_ref().is_some_and(|entry| {
                    entry.url != form.url() || entry.headers != *form.headers()
                })
            {
                existing = None;
                continue;
            }
            if existing.is_none() {
                // An unsupported upgrade switches immediately to SSE. A lost established
                // stream gets the bounded reconnect loop below.
                let socket = match before(
                    &*self.0.timer,
                    match timeout.headers {
                        0 => 10_000,
                        n => n.min(10_000),
                    },
                    port.connect(form.url().into(), form.headers().clone()),
                )
                .await
                {
                    Ok(Ok(socket)) => OpenSocket(socket),
                    _ => {
                        self.0.sockets.borrow_mut().disable(session);
                        return None;
                    }
                };
                existing = Some(Saved {
                    url: form.url().into(),
                    headers: form.headers().clone(),
                    socket,
                    generation,
                    opened: now,
                    saved: now,
                    turn: call.run.turn_id.clone(),
                    turn_state: None,
                    cursor: None,
                    history: Vec::new(),
                });
            }
            let mut socket = existing.take().expect("connected socket");
            if socket.turn != call.run.turn_id {
                socket.turn.clone_from(&call.run.turn_id);
                socket.turn_state = None;
            }
            let mut continuation = None;
            if let Some(cursor) = &socket.cursor
                && request.messages.starts_with(&socket.history)
                && request.messages.len() > socket.history.len()
            {
                let mut prefix = request.clone();
                prefix.messages.clone_from(&socket.history);
                // Compare exact encoded input, not a byte count guessed from messages.
                if let Some(prefix) = CodexSocketRequest::new(&prefix, facts, generation)
                    && let Some(end) = form.prefix_len(&prefix)
                {
                    continuation = Some((cursor, end));
                }
            }
            let frame = form.frame(continuation, socket.turn_state.as_deref(), false);
            let result = self
                .socket_reply(&mut socket.socket, request, facts, slot, frame, timeout)
                .await;
            match result {
                Ok(reply) => {
                    socket.saved = self.now();
                    socket.turn_state = reply.continuation.turn_state.clone().or(socket.turn_state);
                    socket.cursor = form.cursor(&reply);
                    socket.history = request.messages.clone();
                    socket
                        .history
                        .push(Message::new(Role::Assistant, reply.parts.clone()));
                    self.0
                        .sockets
                        .borrow_mut()
                        .retain(session.into(), socket, self.now());
                    return Some(Ok(reply));
                }
                Err(error)
                    if !error.failure.reached_output
                        && !replayed
                        && cursor_rejected(&error.failure) =>
                {
                    replayed = true;
                    // The entire canonical input is always retained for replay.
                }
                Err(error)
                    if !error.failure.reached_output
                        && matches!(
                            error.class.category,
                            Category::TransportDrop
                                | Category::ConnectTimeout
                                | Category::StreamInterrupted
                                | Category::UpstreamTimeout
                                | Category::GatewayUnavailable
                        ) =>
                {
                    if retries == 5 {
                        self.0.sockets.borrow_mut().disable(session);
                        return None;
                    }
                    retries += 1;
                    self.0.timer.sleep_ms(250 << (retries - 1)).await;
                }
                Err(error) => return Some(Err(error)),
            }
        }
    }

    async fn socket_reply(
        &self,
        socket: &mut OpenSocket,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        slot: &Slot,
        frame: Vec<u8>,
        timeout: Timeouts,
    ) -> Result<FinalResponse, Failed> {
        let wall = deadline(self.now(), timeout.wall);
        let no_wire = |reached| {
            self.failed(
                Evidence {
                    kind: Some(FailureKind::Truncated),
                    message: "Provider WebSocket ended without a terminal answer.",
                    reached_output: reached,
                    ..Evidence::default()
                },
                "stream_truncated",
            )
        };
        let headers = deadline(self.now(), timeout.headers);
        self.read_before(wall.min(headers), socket.0.sender.send(frame))
            .await
            .map_err(|()| {
                let phase = if wall <= headers {
                    Expired::Total
                } else {
                    Expired::Headers
                };
                self.timeout(phase, timeout, false)
            })?
            .map_err(|_| no_wire(false))?;
        let mut decoder = responses::Stream::new(request, facts);
        let mut reached = false;
        let mut watchdog = StreamDeadline::new(self.now(), wall, timeout);
        let headers = Headers::new();
        loop {
            let (at, phase) = watchdog.next();
            let data = self
                .read_before(at, poll_fn(|cx| socket.0.frames.as_mut().poll_chunk(cx)))
                .await
                .map_err(|()| self.timeout(phase, timeout, reached))?
                .ok_or_else(|| no_wire(reached))?
                .map_err(|_| no_wire(reached))?;
            watchdog.received(self.now());
            for event in decoder.feed(socket_event(&data).map_err(|_| no_wire(reached))?) {
                watchdog.event(self.now(), &event);
                self.emit_event(slot, event, &headers, &mut reached).await?;
            }
            if decoder.ended() {
                return self.finish(
                    decoder.response(),
                    Route {
                        provider: facts.provider.clone(),
                        model: request.model.clone(),
                    },
                    &headers,
                    reached,
                );
            }
        }
    }
}

#[cfg(test)]
mod tests;
