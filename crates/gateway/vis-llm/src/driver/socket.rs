use super::*;
use std::sync::atomic::Ordering;
use vis_engine::cache::replay::is_same_history;
use vis_llm_providers::{
    canonical::{Message, Role},
    codec::responses::{CodexCursor, CodexSocketRequest, cursor_rejected, socket_event},
    ports::{PortError, SocketLease, WebSocketPort},
};

const MAX_SOCKETS: usize = 16;
const MAX_DISABLED: usize = 256;
const SOCKET_AGE: u64 = 3_300_000;
/// WebSocket retries before the session switches to HTTP, as Codex `stream_max_retries`.
const SOCKET_RETRIES: u32 = 5;

struct OpenSocket(SocketLease);
impl Drop for OpenSocket {
    fn drop(&mut self) {
        self.0.abort.abort();
    }
}
impl Saved {
    fn open(form: &CodexSocketRequest<'_>, socket: OpenSocket, generation: u64, now: u64) -> Self {
        Self {
            url: form.url().into(),
            headers: form.headers().clone(),
            socket,
            generation,
            opened: now,
            saved: now,
            turn: String::new(),
            turn_state: None,
            cursor: None,
            history: Vec::new(),
        }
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

/// What one WebSocket upgrade leads to.
enum Connect {
    Open(OpenSocket),
    Again,
    Http,
    Failed(Failed),
}

/// Failures before output that a new WebSocket may fix.
fn retried(error: &Failed) -> bool {
    matches!(
        error.class.category,
        Category::TransportDrop
            | Category::ConnectTimeout
            | Category::StreamInterrupted
            | Category::UpstreamTimeout
            | Category::GatewayUnavailable
    )
}

/// The engine stamps a reply with its route, finish reason and local
/// provenance after the driver saves it. Only accept that exact reply.
fn continuation<'a>(
    socket: &Saved,
    turn: &str,
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> Option<CodexSocketRequest<'a>> {
    let cursor = socket.cursor.as_ref()?;
    let (saved, prefix) = socket.history.split_last()?;
    if socket.turn != turn {
        if saved.finish != Some(FinishReason::Stop)
            || !is_same_history(
                &socket.history,
                request.messages.get(..socket.history.len())?,
            )
        {
            return None;
        }
        return CodexSocketRequest::resume(request, facts, cursor, prefix.len());
    }
    let next = request.messages.strip_prefix(prefix)?.first()?;
    if next.role != Role::Assistant
        || next.parts[..] != saved.parts[..]
        || (next.origin.is_some() && next.origin != saved.origin)
        || (next.finish.is_some() && next.finish != saved.finish)
    {
        return None;
    }
    CodexSocketRequest::resume(request, facts, cursor, prefix.len())
}

impl ModelDriver {
    pub(super) async fn try_socket(
        &self,
        call: &CallRequest,
        session: &str,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        slot: &Slot,
        timeout: Timeouts,
    ) -> Option<Result<FinalResponse, Failed>> {
        let port = self.0.socket.as_ref()?.as_ref();
        let mut existing = {
            let mut pool = self.0.sockets.lock();
            if pool.disabled.contains(session) {
                return None;
            }
            pool.sockets.remove(session)
        };
        let mut replayed = false;
        let mut retries = 0;
        loop {
            let now = self.now();
            let (generation, form, resumed) =
                self.socket_form(&mut existing, &call.run.turn_id, request, facts, now)?;
            slot.encoded(self.now().saturating_sub(now));
            let mut socket = match existing.take() {
                Some(socket) => socket,
                None => match self
                    .connect(port, &form, timeout, &mut retries, session)
                    .await
                {
                    Connect::Open(socket) => Saved::open(&form, socket, generation, now),
                    Connect::Again => continue,
                    Connect::Http => return None,
                    Connect::Failed(failed) => return Some(Err(failed)),
                },
            };
            if socket.turn != call.run.turn_id {
                socket.turn.clone_from(&call.run.turn_id);
                socket.turn_state = None;
            }
            let started = self.now();
            let frame = form.frame(
                socket.cursor.as_ref().filter(|_| resumed).map(|c| (c, 0)),
                socket.turn_state.as_deref(),
                false,
            );
            slot.encoded(self.now().saturating_sub(started));
            if let Some(stats) = &slot.traffic {
                stats.lock().request(true, &frame, frame.len(), self.now());
            }
            let result = self
                .socket_reply(&mut socket.socket, request, facts, slot, frame, timeout)
                .await;
            let error = match result {
                Ok(reply) => {
                    self.keep(session, socket, &form, request, &reply);
                    return Some(Ok(reply));
                }
                Err(error) => error,
            };
            if let Some(end) = self
                .after_error(error, slot, &mut replayed, &mut retries, session)
                .await
            {
                return end;
            }
        }
    }

    /// The request form for a live socket that still fits, else for a new generation.
    fn socket_form<'a>(
        &self,
        existing: &mut Option<Saved>,
        turn: &str,
        request: &'a CanonicalRequest,
        facts: &'a ProviderFacts,
        now: u64,
    ) -> Option<(u64, CodexSocketRequest<'a>, bool)> {
        if let Some(entry) = existing.as_ref()
            && now.saturating_sub(entry.opened) < SOCKET_AGE
        {
            let delta = continuation(entry, turn, request, facts);
            let resumed = delta.is_some();
            let form =
                delta.or_else(|| CodexSocketRequest::new(request, facts, entry.generation))?;
            if entry.url == form.url() && entry.headers == *form.headers() {
                return Some((entry.generation, form, resumed));
            }
        }
        *existing = None;
        let generation = {
            let mut pool = self.0.sockets.lock();
            pool.generation = pool.generation.wrapping_add(1);
            pool.generation
        };
        Some((
            generation,
            CodexSocketRequest::new(request, facts, generation)?,
            false,
        ))
    }

    /// The socket ended before a terminal answer.
    fn no_wire(&self, reached: bool) -> Failed {
        self.failed(
            Evidence {
                kind: Some(FailureKind::Truncated),
                message: "Provider WebSocket ended without a terminal answer.",
                reached_output: reached,
                ..Evidence::default()
            },
            FailureCode::StreamTruncated,
        )
    }

    /// Keep the socket with the cursor and the history that this reply proves.
    fn keep(
        &self,
        session: &str,
        mut socket: Saved,
        form: &CodexSocketRequest<'_>,
        request: &CanonicalRequest,
        reply: &FinalResponse,
    ) {
        socket.saved = self.now();
        socket.turn_state = reply.continuation.turn_state.clone().or(socket.turn_state);
        socket.cursor = form.cursor(reply);
        socket.history = Vec::with_capacity(request.messages.len().saturating_add(1));
        socket.history.extend_from_slice(&request.messages);
        socket.history.push(Message {
            role: Role::Assistant,
            parts: reply.parts.clone(),
            origin: reply.route.clone().map(Arc::new),
            finish: reply.finish.clone(),
        });
        self.0
            .sockets
            .lock()
            .retain(session.into(), socket, self.now());
    }

    /// `None` tries the socket again; `Some` ends the WebSocket try with HTTP or the error.
    async fn after_error(
        &self,
        error: Failed,
        slot: &Slot,
        replayed: &mut bool,
        retries: &mut u32,
        session: &str,
    ) -> Option<Option<Result<FinalResponse, Failed>>> {
        // As in Codex: a request too large for the WebSocket goes to HTTP at once.
        if error.failure.known() == Some(FailureCode::WebsocketMessageTooLarge) {
            self.0.sockets.lock().disable(session);
            return Some(None);
        }
        // The caller must drop what it got first, also thinking. The retry of the route does it.
        if error.failure.reached_output || slot.shown.load(Ordering::SeqCst) {
            return Some(Some(Err(error)));
        }
        if !*replayed && cursor_rejected(&error.failure) {
            // The entire canonical input is always retained for replay.
            *replayed = true;
            return None;
        }
        if !retried(&error) {
            return Some(Some(Err(error)));
        }
        if self.socket_backoff(retries, None, session).await {
            None
        } else {
            Some(None)
        }
    }

    /// Open a socket. As in Codex: an upgrade the server does not serve switches to SSE at
    /// once; a busy server or a lost network gets the bounded retries first.
    async fn connect(
        &self,
        port: &dyn WebSocketPort,
        form: &CodexSocketRequest<'_>,
        timeout: Timeouts,
        retries: &mut u32,
        session: &str,
    ) -> Connect {
        let limit = match timeout.headers {
            0 => 10_000,
            n => n.min(10_000),
        };
        let opened = before(
            &*self.0.timer,
            limit,
            port.connect(form.url().into(), form.headers().clone()),
        )
        .await;
        let after = match opened {
            Ok(Ok(socket)) => return Connect::Open(OpenSocket(socket)),
            Ok(Err(PortError::Rejected { status, headers })) if status == 429 || status >= 500 => {
                let failed = self.failed(
                    Evidence {
                        status: Some(status),
                        headers: Some(&headers),
                        message: "Provider refused the WebSocket upgrade.",
                        ..Evidence::default()
                    },
                    FailureCode::WebsocketUpgrade,
                );
                // A wait longer than the retry budget is the router's decision.
                if failed
                    .class
                    .retry_after_ms
                    .is_some_and(|ms| ms > self.0.retry.budget_ms)
                {
                    return Connect::Failed(failed);
                }
                failed.class.retry_after_ms
            }
            Ok(Err(PortError::Transport)) | Err(()) => None,
            Ok(Err(_)) => {
                self.0.sockets.lock().disable(session);
                return Connect::Http;
            }
        };
        if self.socket_backoff(retries, after, session).await {
            Connect::Again
        } else {
            Connect::Http
        }
    }

    /// Wait before the next WebSocket try; `false` switches the session to HTTP.
    async fn socket_backoff(
        &self,
        retries: &mut u32,
        retry_after: Option<u64>,
        session: &str,
    ) -> bool {
        if *retries >= SOCKET_RETRIES {
            self.0.sockets.lock().disable(session);
            // As in Codex: changing transport must not bypass the server's retry deadline.
            if let Some(after) = retry_after {
                self.0.timer.sleep_ms(after).await;
            }
            return false;
        }
        *retries = retries.saturating_add(1);
        let backoff = 250_u64 << retries.saturating_sub(1);
        self.0.timer.sleep_ms(retry_after.unwrap_or(backoff)).await;
        true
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
        // As in Codex: a message over the size limit before any answer goes to HTTP.
        let lost = |error: PortError, first: bool, reached: bool| {
            if first && error == PortError::LimitExceeded {
                self.too_large()
            } else {
                self.no_wire(reached)
            }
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
            .map_err(|error| lost(error, true, false))?;
        let mut decoder = responses::Stream::new(request, facts);
        let mut reached = false;
        let mut received = false;
        let mut watchdog = StreamDeadline::new(self.now(), wall, timeout);
        let headers = Headers::new();
        loop {
            let (at, phase) = watchdog.next();
            let data = self
                .read_before(at, poll_fn(|cx| socket.0.frames.as_mut().poll_chunk(cx)))
                .await
                .map_err(|()| self.timeout(phase, timeout, reached))?
                .ok_or_else(|| self.no_wire(reached))?
                .map_err(|error| lost(error, !received, reached))?;
            slot.received(data.len());
            received = true;
            watchdog.received(self.now());
            let events = socket_event(&data).ok();
            let events = events.and_then(|event| decoder.feed(event).ok());
            for event in events.ok_or_else(|| self.no_wire(reached))? {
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

impl ModelDriver {
    /// The request does not fit one WebSocket message, so HTTP must carry it.
    fn too_large(&self) -> Failed {
        self.failed(
            Evidence {
                message: "The request is too large for the provider WebSocket.",
                ..Evidence::default()
            },
            FailureCode::WebsocketMessageTooLarge,
        )
    }
}

#[cfg(test)]
mod tests;
