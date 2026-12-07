//! MCP I/O over supplied host transports. This crate does not select TLS or a jail.

mod http;
mod params;
mod stateless;
pub use http::HttpMcp;
pub mod stdio;

use serde_json::{Value, json};
use std::{cell::Cell, future::poll_fn, rc::Rc, task::Poll};
use vis_core::mcp::rpc::invalid_response as invalid;
use vis_core::{
    ApiError,
    mcp::{CallInput, Catalog, Connection, fault},
    ports::Clock,
    services::ApiFuture,
};

const PROTOCOL: &str = "2025-11-25";
const WIRE_LIMIT: usize = 4 * 1024 * 1024;

trait Rpc {
    fn send<'a>(&'a self, method: &'a str, params: Value, answer: bool) -> ApiFuture<'a, Value>;
    fn send_with_input<'a>(
        &'a self,
        method: &'a str,
        params: Value,
        _input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        self.send(method, params, true)
    }
    fn stateless(&self) -> Option<&stateless::Client> {
        None
    }
    fn set_version(&self, _version: &str) {}
    fn resource_metadata(&self) -> Option<String> {
        None
    }
    fn is_closed(&self) -> bool;
    fn stop_listener(&self) {}
    fn close(&self) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
}

/// The next frame of a connection: a new ID when an answer is due, and the
/// stateless annotation for a modern server.
fn frame(
    next: &Cell<u64>,
    modern: bool,
    method: &str,
    params: Value,
    answer: bool,
) -> Result<(Option<u64>, Value), ApiError> {
    let params = if modern {
        stateless::annotate(params)?
    } else {
        params
    };
    let id = next.get().saturating_add(1);
    next.set(id);
    let frame = if answer {
        vis_core::mcp::rpc::request(id, method, params)
    } else {
        vis_core::mcp::rpc::notification(method, params)
    };
    Ok((answer.then_some(id), frame))
}

struct Connected {
    rpc: Rc<dyn Rpc>,
    catalog: Catalog,
}

impl Drop for Connected {
    fn drop(&mut self) {
        self.rpc.stop_listener();
    }
}

impl Connection for Connected {
    fn catalog(&self) -> &Catalog {
        &self.catalog
    }
    fn resource_metadata(&self) -> Option<String> {
        self.rpc.resource_metadata()
    }
    fn is_closed(&self) -> bool {
        self.rpc.is_closed()
    }
    fn close(&self) -> ApiFuture<'_, ()> {
        self.rpc.close()
    }
    fn call<'a>(&'a self, method: &'a str, params: Value) -> ApiFuture<'a, Value> {
        self.call_with_input(method, params, None)
    }
    fn call_with_input<'a>(
        &'a self,
        method: &'a str,
        params: Value,
        input: Option<&'a dyn CallInput>,
    ) -> ApiFuture<'a, Value> {
        match self.rpc.stateless() {
            Some(client) => Box::pin(client.call(&self.rpc, method, params, input)),
            None => self.rpc.send_with_input(method, params, input),
        }
    }
}

async fn initialize(rpc: Rc<dyn Rpc>) -> Result<Rc<dyn Connection>, ApiError> {
    let info = initial_request(&*rpc).await;
    connect_initialized(rpc, info).await
}

fn initialize_parameters() -> Value {
    json!({"protocolVersion":PROTOCOL,"capabilities":{"elicitation":{"form":{}}},"clientInfo":{"name":"vis","version":"0.1.0"}})
}

/// An unsolicited request has no person who can answer it.
fn unsolicited(frame: &Value) -> Option<Value> {
    let method = frame["method"].as_str()?;
    let id = &frame["id"];
    if !(id.is_string() || id.is_number()) || frame["jsonrpc"] != "2.0" {
        return None;
    }
    let mut reply = json!({"jsonrpc":"2.0","id":id});
    match method {
        "elicitation/create" => reply["result"] = json!({"action":"cancel"}),
        "ping" => reply["result"] = json!({}),
        _ => {
            reply["error"] = json!({"code":-32601,"message":format!("Method not found: {method}")})
        }
    }
    Some(reply)
}

async fn initial_request(rpc: &dyn Rpc) -> Result<Value, ApiError> {
    rpc.send("initialize", initialize_parameters(), true).await
}

async fn connect_initialized(
    rpc: Rc<dyn Rpc>,
    info: Result<Value, ApiError>,
) -> Result<Rc<dyn Connection>, ApiError> {
    let catalog = handshake(&*rpc, info).await;
    connected(rpc, catalog)
}

fn connected(
    rpc: Rc<dyn Rpc>,
    catalog: Result<Catalog, ApiError>,
) -> Result<Rc<dyn Connection>, ApiError> {
    let catalog = match catalog {
        Ok(catalog) => catalog,
        Err(e) if e.status == 401 => Catalog {
            needs_auth: true,
            ..Catalog::default()
        },
        Err(e) => return Err(e),
    };
    Ok(Rc::new(Connected { rpc, catalog }))
}

async fn handshake(rpc: &dyn Rpc, info: Result<Value, ApiError>) -> Result<Catalog, ApiError> {
    let info = info?;
    let version = info["protocolVersion"].as_str().unwrap_or(PROTOCOL);
    if !matches!(
        version,
        "2025-11-25" | "2025-06-18" | "2025-03-26" | "2024-11-05"
    ) {
        return Err(fault(
            400,
            "mcp/unsupported-protocol",
            "MCP server chose an unsupported protocol version",
        ));
    }
    rpc.set_version(version);
    rpc.send("notifications/initialized", Value::Null, false)
        .await?;
    read_catalog(rpc, &info).await
}

async fn read_catalog(rpc: &dyn Rpc, info: &Value) -> Result<Catalog, ApiError> {
    let mut catalog = Catalog::default();
    for (capability, target) in [
        ("tools", &mut catalog.tools),
        ("resources", &mut catalog.resources),
        ("prompts", &mut catalog.prompts),
    ] {
        if info["capabilities"].get(capability).is_some() {
            let method = format!("{capability}/list");
            let mut cursor = None;
            for _ in 0..64 {
                let params = cursor
                    .as_ref()
                    .map_or_else(|| json!({}), |cursor| json!({"cursor":cursor}));
                let page = rpc.send(&method, params, true).await?;
                let rows = page
                    .get(capability)
                    .and_then(Value::as_array)
                    .ok_or_else(invalid)?;
                if target.len() + rows.len() > 4096 {
                    return Err(limit());
                }
                target.extend(rows.iter().cloned());
                match page["nextCursor"].as_str().filter(|s| !s.is_empty()) {
                    None => {
                        cursor = None;
                        break;
                    }
                    Some(next) if cursor.as_deref() != Some(next) => cursor = Some(next.to_owned()),
                    _ => return Err(invalid()),
                }
            }
            if cursor.is_some() {
                return Err(limit());
            }
        }
    }
    Ok(catalog)
}

struct Busy<'a>(&'a Cell<bool>);
impl<'a> Busy<'a> {
    fn mark(flag: &'a Cell<bool>) -> Self {
        flag.set(true);
        Self(flag)
    }
}
impl Drop for Busy<'_> {
    fn drop(&mut self) {
        self.0.set(false);
    }
}

fn limit() -> ApiError {
    fault(
        400,
        "mcp/response-limit",
        "MCP server response exceeds its limit",
    )
}

async fn deadline<T>(
    clock: &dyn Clock,
    ms: u64,
    mut work: ApiFuture<'_, T>,
) -> Result<T, ApiError> {
    let mut timer = clock.sleep(ms);
    poll_fn(|cx| {
        if timer.as_mut().poll(cx).is_ready() {
            return Poll::Ready(Err(fault(
                400,
                "mcp/timeout",
                "MCP server did not respond before its deadline",
            )));
        }
        work.as_mut().poll(cx)
    })
    .await
}
