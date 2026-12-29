//! MCP newline frames over an admitted, confined child pipe.

use super::{
    Cause, Features, Info, McpMethod, Rpc, WIRE_LIMIT, connect_initialized, connected, deadline,
    initialize_parameters, invalid, limit, read_catalog, stateless, unsolicited,
};
use serde_json::Value;
use std::{
    future::poll_fn,
    sync::{Arc, atomic::AtomicU64},
    task::{Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::foreign;
use vis_gateway_core::{
    ApiError,
    mcp::{
        CallInput, Connection, Definition, fault,
        rpc::{self, Message},
    },
    ports::{Clock, Spawner},
    services::ApiFuture,
};

/// The host supplies only MCP protocol output here. It owns stderr and the
/// confined process tree. Dropping this pipe must stop that tree.
pub trait ChildPipe: Send {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()>;
    /// Dropping an incomplete read must leave unread bytes on the pipe.
    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>>;
}

/// Resolve the executable and environment through explicit policy and spawn the
/// process with pipes. Never run shell source or fall back to an ambient child.
pub trait Jail: Send + Sync {
    fn open(&self, definition: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>>;
}

#[derive(Clone)]
pub struct StdioMcp {
    jail: Arc<dyn Jail>,
    clock: Arc<dyn Clock>,
    spawner: Option<Arc<dyn Spawner>>,
}

impl std::fmt::Debug for StdioMcp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("StdioMcp { .. }")
    }
}

impl StdioMcp {
    pub fn new(jail: Arc<dyn Jail>, clock: Arc<dyn Clock>) -> Self {
        Self {
            jail,
            clock,
            spawner: None,
        }
    }

    pub fn with_spawner(mut self, spawner: Arc<dyn Spawner>) -> Self {
        self.spawner = Some(spawner);
        self
    }

    pub async fn connect(&self, definition: Definition) -> Result<Arc<dyn Connection>, ApiError> {
        if definition.spec.stdio().is_none() {
            return Err(fault(
                400,
                "mcp/invalid-server",
                "Expected the MCP stdio transport",
            ));
        }
        let timeout = definition.spec.timeout_ms.unwrap_or(30_000).max(1);
        let features = Features::new(&definition.spec, self.clock.clone());
        let child = deadline(&*self.clock, timeout, self.jail.open(definition)).await?;
        let mut wire = Wire {
            child,
            buffered: Vec::new(),
            features: features.clone(),
        };
        let (modern, info) = wire.negotiate(&*self.clock, timeout).await?;
        let client = Arc::new(StdioRpc {
            client: stateless::Client::new(self.clock.clone(), self.spawner.clone()),
            clock: self.clock.clone(),
            timeout,
            modern,
            features,
            id: AtomicU64::new(2),
            slot: Arc::new(Slot(Lock::new(State {
                pipe: Pipe::Free(wire),
                is_calling: false,
                listener: None,
                caller: None,
            }))),
        });
        let connection = if modern {
            let catalog = read_catalog(&*client, &info).await;
            connected(client.clone(), catalog)
        } else {
            connect_initialized(client.clone(), Ok(info)).await
        }?;
        if !modern && let Some(spawner) = &self.spawner {
            let (slot, clock) = (client.slot.clone(), self.clock.clone());
            spawner.spawn(Box::pin(listen(slot, clock, timeout)));
        }
        Ok(connection)
    }
}

struct StdioRpc {
    client: stateless::Client,
    clock: Arc<dyn Clock>,
    timeout: u64,
    modern: bool,
    features: Arc<Features>,
    id: AtomicU64,
    slot: Arc<Slot>,
}

impl Drop for StdioRpc {
    fn drop(&mut self) {
        self.slot.close();
    }
}

/// The pipe has one owner at a time: the idle listener or one call.
struct Slot(Lock<State>);

struct State {
    pipe: Pipe,
    /// A call owns the pipe or waits until the listener gives it back.
    is_calling: bool,
    listener: Option<Waker>,
    caller: Option<Waker>,
}

enum Pipe {
    Free(Wire),
    Taken,
    Closed,
}

impl State {
    fn is_closed(&self) -> bool {
        matches!(self.pipe, Pipe::Closed)
    }

    fn take(&mut self) -> Option<Wire> {
        match std::mem::replace(&mut self.pipe, Pipe::Taken) {
            Pipe::Free(wire) => Some(wire),
            other @ (Pipe::Taken | Pipe::Closed) => {
                self.pipe = other;
                None
            }
        }
    }

    /// Give the pipe back, or `None` to close it. A closed pipe stays closed.
    /// Drop the returned values after the lock is open: a wire can stop a process.
    #[must_use]
    fn give(&mut self, wire: Option<Wire>) -> (Pipe, Option<Wire>) {
        if self.is_closed() {
            return (Pipe::Closed, wire);
        }
        let next = wire.map_or(Pipe::Closed, Pipe::Free);
        (std::mem::replace(&mut self.pipe, next), None)
    }
}

impl Slot {
    /// Reserve the pipe for one call. The listener wakes and gives it back.
    fn start_call(&self) -> bool {
        let mut state = self.0.lock();
        if state.is_calling || state.is_closed() {
            return false;
        }
        state.is_calling = true;
        let listener = state.listener.take();
        drop(state);
        if let Some(listener) = listener {
            listener.wake();
        }
        true
    }

    fn close(&self) {
        let mut state = self.0.lock();
        let old = state.give(None);
        let wakers = [state.listener.take(), state.caller.take()];
        drop(state);
        drop(old);
        wakers.into_iter().flatten().for_each(Waker::wake);
    }
}

// Only one owner reads or writes the pipe. A call interrupts the idle read
// before it writes, so that the idle reader cannot take its reply.
async fn listen(slot: Arc<Slot>, clock: Arc<dyn Clock>, timeout: u64) {
    while let Some(mut wire) = poll_fn(|cx| {
        let mut state = slot.0.lock();
        if state.is_closed() {
            return Poll::Ready(None);
        }
        if !state.is_calling
            && let Some(wire) = state.take()
        {
            return Poll::Ready(Some(wire));
        }
        state.listener = Some(cx.waker().clone());
        Poll::Pending
    })
    .await
    {
        let message = {
            let mut input = std::pin::pin!(wire.message());
            poll_fn(|cx| {
                let mut state = slot.0.lock();
                if state.is_calling || state.is_closed() {
                    return Poll::Ready(None);
                }
                state.listener = Some(cx.waker().clone());
                drop(state);
                input.as_mut().poll(cx).map(Some)
            })
            .await
        };
        let is_ok = match message {
            Some(Ok(message)) => match unsolicited(&message, &wire.features) {
                Some(reply) => deadline(&*clock, timeout, Box::pin(wire.write(&reply)))
                    .await
                    .is_ok(),
                None => true,
            },
            Some(Err(_)) => false,
            None => true,
        };
        if is_ok {
            let mut state = slot.0.lock();
            let old = state.give(Some(wire));
            let caller = state.caller.take();
            drop(state);
            drop(old);
            if let Some(caller) = caller {
                caller.wake();
            }
        } else {
            slot.close();
        }
    }
}

struct Wire {
    child: Box<dyn ChildPipe>,
    buffered: Vec<u8>,
    features: Arc<Features>,
}

impl Wire {
    async fn negotiate(&mut self, clock: &dyn Clock, ms: u64) -> Result<(bool, Info), ApiError> {
        let discover = rpc::request(
            1,
            McpMethod::Discover.wire(),
            stateless::annotate(Value::Null, &self.features)?,
        );
        deadline(clock, ms, Box::pin(self.write(&discover))).await?;
        let first = deadline(clock, ms.min(1000), Box::pin(self.response())).await;
        let pending = match first {
            Ok((1, reply)) => {
                if let Some(info) = discovery(reply)? {
                    return Ok((true, info));
                }
                false
            }
            Err(e) if Cause::of(&e).kind.as_deref() == Some("timeout") => true,
            Err(e) => return Err(e),
            Ok(_) => return Err(invalid()),
        };
        let init = rpc::request(
            2,
            McpMethod::Initialize.wire(),
            initialize_parameters(&self.features),
        );
        deadline(clock, ms, Box::pin(self.write(&init))).await?;
        deadline(clock, ms, Box::pin(self.select_era(clock, pending))).await
    }

    async fn select_era(
        &mut self,
        clock: &dyn Clock,
        mut pending: bool,
    ) -> Result<(bool, Info), ApiError> {
        loop {
            match self.response().await? {
                (1, reply) if pending => {
                    if let Some(info) = discovery(reply)? {
                        return Ok((true, info));
                    }
                    pending = false;
                }
                (2, reply) => {
                    if pending
                        && let Ok((1, late)) = deadline(clock, 100, Box::pin(self.response())).await
                        && let Some(info) = discovery(late)?
                    {
                        return Ok((true, info));
                    }
                    return reply.map(|info| (false, foreign::view(info)));
                }
                _ => {}
            }
        }
    }

    async fn response(&mut self) -> Result<(u64, Result<Value, ApiError>), ApiError> {
        loop {
            let message = self.message().await?;
            if let Some(id @ (1 | 2)) = message.answers() {
                return Ok((id, message.result(id)));
            }
            if let Some(reply) = unsolicited(&message, &self.features) {
                self.write(&reply).await?;
            }
        }
    }

    async fn message(&mut self) -> Result<Message, ApiError> {
        loop {
            if let Some(end) = self.buffered.iter().position(|b| *b == b'\n') {
                let mut line: Vec<_> = self.buffered.drain(..=end).collect();
                line.pop();
                let line = std::str::from_utf8(&line).map_err(|_| invalid())?;
                return Message::parse(line).ok_or_else(invalid);
            }
            let chunk = self.child.read().await?.ok_or_else(|| {
                fault(
                    400,
                    "mcp/stdio-closed",
                    "MCP stdio server closed its output",
                )
            })?;
            if chunk.len() > WIRE_LIMIT - self.buffered.len() {
                return Err(limit());
            }
            self.buffered.extend(chunk);
        }
    }

    async fn write(&mut self, frame: &Value) -> Result<(), ApiError> {
        let mut bytes = vis_codec::wire::ordered_json_str(frame).into_bytes();
        if bytes.len() >= WIRE_LIMIT {
            return Err(limit());
        }
        bytes.push(b'\n');
        self.child.write(bytes).await
    }

    /// Read the reply `id`. The calling turn answers a person input that comes
    /// before it.
    async fn reply(
        &mut self,
        id: Option<u64>,
        modern: bool,
        input: Option<&dyn CallInput>,
    ) -> Result<Value, ApiError> {
        let Some(id) = id else {
            return Ok(Value::Null);
        };
        loop {
            let message = self.message().await?;
            if message.answers() == Some(id) {
                return message.result(id);
            }
            if modern {
                continue;
            }
            let reply = match input {
                Some(input) if self.features.person_input(&message) => {
                    Some(crate::features::answer(input, message).await)
                }
                _ => unsolicited(&message, &self.features),
            };
            if let Some(reply) = reply {
                self.write(&reply).await?;
            }
        }
    }
}

fn discovery(reply: Result<Value, ApiError>) -> Result<Option<Info>, ApiError> {
    match reply.map(foreign::view) {
        Ok(info) => Ok(stateless::supported(&info).then_some(info)),
        Err(error) if stateless::probe_fallback(&error) => Ok(None),
        Err(error) => Err(error),
    }
}

impl Rpc for StdioRpc {
    fn features(&self) -> &Features {
        &self.features
    }
    fn is_closed(&self) -> bool {
        self.slot.0.lock().is_closed()
    }
    fn close(&self) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            self.slot.close();
            Ok(())
        })
    }
    fn stateless(&self) -> Option<&stateless::Client> {
        self.modern.then_some(&self.client)
    }
    fn send(&self, method: McpMethod, params: Value, answer: bool) -> ApiFuture<'_, Value> {
        self.request(method, params, answer, None)
    }
    fn send_with_input<'a>(
        &'a self,
        method: McpMethod,
        params: Value,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        self.request(method, params, true, input)
    }
}

impl StdioRpc {
    fn request<'a>(
        &'a self,
        method: McpMethod,
        params: Value,
        answer: bool,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let (id, frame) = crate::frame(
                &self.id,
                self.modern.then_some(&*self.features),
                method,
                params,
                answer,
            )?;
            let unavailable = || {
                fault(
                    503,
                    "mcp/unavailable",
                    "MCP stdio transport is busy or closed",
                )
            };
            if !self.slot.start_call() {
                return Err(unavailable());
            }
            let mut lease = Lease {
                rpc: self,
                wire: None,
                reusable: true,
            };
            let result = deadline(
                &*self.clock,
                self.timeout,
                Box::pin(async {
                    lease.wire = Some(
                        poll_fn(|cx| {
                            let mut state = self.slot.0.lock();
                            if state.is_closed() {
                                return Poll::Ready(Err(unavailable()));
                            }
                            if let Some(wire) = state.take() {
                                return Poll::Ready(Ok(wire));
                            }
                            state.caller = Some(cx.waker().clone());
                            Poll::Pending
                        })
                        .await?,
                    );
                    let Some(wire) = lease.wire.as_mut() else {
                        return Err(unavailable());
                    };
                    lease.reusable = false;
                    wire.write(&frame).await?;
                    // On drop, a fully written task poll or update can leave its
                    // reply behind. A later request reads only its own reply ID.
                    lease.reusable =
                        self.modern && matches!(method, McpMethod::GetTask | McpMethod::UpdateTask);
                    wire.reply(id, self.modern, input).await
                }),
            )
            .await;
            lease.reusable = lease.wire.is_none()
                || result.is_ok()
                || result
                    .as_ref()
                    .is_err_and(|e| Cause::of(e).rpc_code.is_some());
            result
        })
    }
}

struct Lease<'a> {
    rpc: &'a StdioRpc,
    wire: Option<Wire>,
    reusable: bool,
}

impl Drop for Lease<'_> {
    fn drop(&mut self) {
        let mut state = self.rpc.slot.0.lock();
        state.is_calling = false;
        state.caller = None;
        // Without a wire the listener still has it and gives it back itself.
        let old = self
            .wire
            .take()
            .map(|wire| state.give(self.reusable.then_some(wire)));
        let listener = state.listener.take();
        drop(state);
        drop(old);
        if let Some(listener) = listener {
            listener.wake();
        }
    }
}
