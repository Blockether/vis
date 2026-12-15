//! MCP newline frames over an admitted, confined child pipe.

use super::{
    Features, Rpc, WIRE_LIMIT, connect_initialized, connected, deadline, initialize_parameters,
    invalid, limit, read_catalog, stateless, unsolicited,
};
use serde_json::Value;
use std::{
    cell::{Cell, RefCell},
    future::poll_fn,
    rc::Rc,
    task::{Poll, Waker},
};
use vis_gateway_core::{
    ApiError,
    mcp::{CallInput, Connection, Definition, fault, rpc},
    ports::{Clock, Spawner},
    services::ApiFuture,
};

/// The host supplies only MCP protocol output here. It owns stderr and the
/// confined process tree. Dropping this pipe must stop that tree.
pub trait ChildPipe {
    fn write(&mut self, frame: Vec<u8>) -> ApiFuture<'_, ()>;
    /// Dropping an incomplete read must leave unread bytes on the pipe.
    fn read(&mut self) -> ApiFuture<'_, Option<Vec<u8>>>;
}

/// Resolve the executable and environment through explicit policy and spawn the
/// process with pipes. Never run shell source or fall back to an ambient child.
pub trait Jail {
    fn open(&self, definition: Definition) -> ApiFuture<'_, Box<dyn ChildPipe>>;
}

#[derive(Clone)]
pub struct StdioMcp {
    jail: Rc<dyn Jail>,
    clock: Rc<dyn Clock>,
    spawner: Option<Rc<dyn Spawner>>,
}

impl std::fmt::Debug for StdioMcp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("StdioMcp { .. }")
    }
}

impl StdioMcp {
    pub fn new(jail: Rc<dyn Jail>, clock: Rc<dyn Clock>) -> Self {
        Self {
            jail,
            clock,
            spawner: None,
        }
    }

    pub fn with_spawner(mut self, spawner: Rc<dyn Spawner>) -> Self {
        self.spawner = Some(spawner);
        self
    }

    pub async fn connect(&self, definition: Definition) -> Result<Rc<dyn Connection>, ApiError> {
        if definition.spec["transport"] != "stdio" {
            return Err(fault(
                400,
                "mcp/invalid-server",
                "Expected the MCP stdio transport",
            ));
        }
        let timeout = definition.spec["timeout_ms"]
            .as_u64()
            .unwrap_or(30_000)
            .max(1);
        let features = Features::new(&definition.spec, self.clock.clone());
        let child = deadline(&*self.clock, timeout, self.jail.open(definition)).await?;
        let mut wire = Wire {
            child,
            buffered: Vec::new(),
            features: features.clone(),
        };
        let (modern, info) = wire.negotiate(&*self.clock, timeout).await?;
        let client = Rc::new(StdioRpc {
            client: stateless::Client::new(self.clock.clone(), self.spawner.clone()),
            clock: self.clock.clone(),
            timeout,
            modern,
            features,
            id: Cell::new(2),
            slot: Rc::new(Slot::new(wire)),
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
    clock: Rc<dyn Clock>,
    timeout: u64,
    modern: bool,
    features: Rc<Features>,
    id: Cell<u64>,
    slot: Rc<Slot>,
}

impl Drop for StdioRpc {
    fn drop(&mut self) {
        self.slot.close();
    }
}

struct Slot {
    wire: RefCell<Option<Wire>>,
    calling: Cell<bool>,
    listening: Cell<bool>,
    closed: Cell<bool>,
    listener: RefCell<Option<Waker>>,
    caller: RefCell<Option<Waker>>,
}

impl Slot {
    fn new(wire: Wire) -> Self {
        Self {
            wire: RefCell::new(Some(wire)),
            calling: Cell::new(false),
            listening: Cell::new(false),
            closed: Cell::new(false),
            listener: RefCell::new(None),
            caller: RefCell::new(None),
        }
    }

    fn close(&self) {
        self.closed.set(true);
        self.wire.borrow_mut().take();
        wake(&self.listener);
        wake(&self.caller);
    }
}

fn wake(waker: &RefCell<Option<Waker>>) {
    let waker = waker.borrow_mut().take();
    if let Some(waker) = waker {
        waker.wake();
    }
}

// Only one owner reads or writes the pipe. A call interrupts the idle read
// before it writes, so that the idle reader cannot take its reply.
async fn listen(slot: Rc<Slot>, clock: Rc<dyn Clock>, timeout: u64) {
    while let Some(mut wire) = poll_fn(|cx| {
        if slot.closed.get() {
            return Poll::Ready(None);
        }
        if !slot.calling.get()
            && let Some(wire) = slot.wire.borrow_mut().take()
        {
            slot.listening.set(true);
            return Poll::Ready(Some(wire));
        }
        *slot.listener.borrow_mut() = Some(cx.waker().clone());
        Poll::Pending
    })
    .await
    {
        let frame = {
            let mut input = std::pin::pin!(wire.frame());
            poll_fn(|cx| {
                if slot.calling.get() || slot.closed.get() {
                    return Poll::Ready(None);
                }
                *slot.listener.borrow_mut() = Some(cx.waker().clone());
                input.as_mut().poll(cx).map(Some)
            })
            .await
        };
        let ok = match frame {
            Some(Ok(frame)) => match unsolicited(&frame, &wire.features) {
                Some(reply) => deadline(&*clock, timeout, Box::pin(wire.write(&reply)))
                    .await
                    .is_ok(),
                None => true,
            },
            Some(Err(_)) => false,
            None => true,
        };
        slot.listening.set(false);
        if ok && !slot.closed.get() {
            *slot.wire.borrow_mut() = Some(wire);
            wake(&slot.caller);
        } else {
            slot.close();
            break;
        }
    }
}

struct Wire {
    child: Box<dyn ChildPipe>,
    buffered: Vec<u8>,
    features: Rc<Features>,
}

impl Wire {
    async fn negotiate(&mut self, clock: &dyn Clock, ms: u64) -> Result<(bool, Value), ApiError> {
        let discover = rpc::request(
            1,
            stateless::DISCOVER,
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
            Err(e) if e.envelope()["error"]["type"] == "timeout" => true,
            Err(e) => return Err(e),
            Ok(_) => return Err(invalid()),
        };
        let init = rpc::request(2, "initialize", initialize_parameters(&self.features));
        deadline(clock, ms, Box::pin(self.write(&init))).await?;
        deadline(clock, ms, Box::pin(self.select_era(clock, pending))).await
    }

    async fn select_era(
        &mut self,
        clock: &dyn Clock,
        mut pending: bool,
    ) -> Result<(bool, Value), ApiError> {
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
                    return reply.map(|info| (false, info));
                }
                _ => {}
            }
        }
    }

    async fn response(&mut self) -> Result<(u64, Result<Value, ApiError>), ApiError> {
        loop {
            let frame = self.frame().await?;
            if frame.get("method").is_none()
                && let Some(id) = frame["id"].as_u64()
                && matches!(id, 1 | 2)
            {
                return Ok((id, rpc::response(&frame, id)));
            }
            if let Some(reply) = unsolicited(&frame, &self.features) {
                self.write(&reply).await?;
            }
        }
    }

    async fn frame(&mut self) -> Result<Value, ApiError> {
        loop {
            if let Some(end) = self.buffered.iter().position(|b| *b == b'\n') {
                let mut line: Vec<_> = self.buffered.drain(..=end).collect();
                line.pop();
                let line = std::str::from_utf8(&line).map_err(|_| invalid())?;
                return vis_codec::wire::parse_json(line).ok_or_else(invalid);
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
            let frame = self.frame().await?;
            if frame["id"].as_u64() == Some(id) && frame.get("method").is_none() {
                return rpc::response(&frame, id);
            }
            if modern {
                continue;
            }
            let reply = match input {
                Some(input) if self.features.person_input(&frame) => {
                    Some(crate::features::answer(input, frame).await)
                }
                _ => unsolicited(&frame, &self.features),
            };
            if let Some(reply) = reply {
                self.write(&reply).await?;
            }
        }
    }
}

fn discovery(reply: Result<Value, ApiError>) -> Result<Option<Value>, ApiError> {
    match reply {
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
        self.slot.closed.get()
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
    fn send<'a>(&'a self, method: &'a str, params: Value, answer: bool) -> ApiFuture<'a, Value> {
        self.request(method, params, answer, None)
    }
    fn send_with_input<'a>(
        &'a self,
        method: &'a str,
        params: Value,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        self.request(method, params, true, input)
    }
}

impl StdioRpc {
    fn request<'a>(
        &'a self,
        method: &'a str,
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
            if self.slot.calling.get() || self.slot.closed.get() {
                return Err(unavailable());
            }
            let mut lease = Lease {
                rpc: self,
                wire: None,
                reusable: true,
            };
            self.slot.calling.set(true);
            wake(&self.slot.listener);
            let result = deadline(
                &*self.clock,
                self.timeout,
                Box::pin(async {
                    lease.wire = Some(
                        poll_fn(|cx| {
                            if self.slot.closed.get() {
                                return Poll::Ready(Err(unavailable()));
                            }
                            if self.slot.listening.get() {
                                *self.slot.caller.borrow_mut() = Some(cx.waker().clone());
                                return Poll::Pending;
                            }
                            Poll::Ready(self.slot.wire.borrow_mut().take().ok_or_else(unavailable))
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
                    lease.reusable = self.modern && matches!(method, "tasks/get" | "tasks/update");
                    wire.reply(id, self.modern, input).await
                }),
            )
            .await;
            lease.reusable = lease.wire.is_none()
                || result.is_ok()
                || result
                    .as_ref()
                    .is_err_and(|e| e.envelope()["error"]["rpc_code"].is_number());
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
        let slot = &self.rpc.slot;
        slot.calling.set(false);
        slot.caller.borrow_mut().take();
        if !self.reusable {
            slot.close();
        } else if !slot.closed.get()
            && let Some(wire) = self.wire.take()
        {
            *slot.wire.borrow_mut() = Some(wire);
        }
        wake(&slot.listener);
    }
}
