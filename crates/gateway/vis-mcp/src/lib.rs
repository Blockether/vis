//! MCP I/O over supplied host transports. This crate does not select TLS or a jail.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod features;
mod http;
mod params;
mod stateless;
pub use http::{HttpMcp, Prover};
pub mod stdio;

use features::Features;
use serde_json::{Value, json};
use std::{
    future::poll_fn,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    task::Poll,
};
use vis_gateway_core::mcp::rpc::invalid_response as invalid;
use vis_gateway_core::{
    ApiError,
    mcp::{CallInput, Catalog, Connection, fault},
    ports::Clock,
    services::ApiFuture,
};

/// The value of the parameter `key` of a `WWW-Authenticate` header, quoted or not
/// (RFC 6750 section 3). The key must start the header or follow a blank or a comma.
pub fn challenge_param(header: &str, key: &str) -> Option<String> {
    let lower = header.to_ascii_lowercase();
    let key = key.to_ascii_lowercase();
    let mut from = 0;
    while let Some(found) = lower.get(from..)?.find(&key) {
        let start = from.checked_add(found)?;
        from = start.checked_add(1)?;
        let before = header.get(..start)?.chars().next_back();
        if before.is_some_and(|c| !c.is_whitespace() && c != ',') {
            continue;
        }
        let rest = header.get(start.checked_add(key.len())?..)?.trim_start();
        let Some(rest) = rest.strip_prefix('=') else {
            continue;
        };
        let rest = rest.trim_start();
        let value = match rest.strip_prefix('"') {
            Some(quoted) => quoted.split('"').next()?,
            None => rest.split([' ', '\t', ',']).next()?,
        };
        if !value.is_empty() {
            return Some(value.into());
        }
    }
    None
}

const PROTOCOL: &str = "2025-11-25";
const WIRE_LIMIT: usize = 4 * 1024 * 1024;

trait Rpc: Send + Sync {
    fn features(&self) -> &Features;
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
    next: &AtomicU64,
    modern: Option<&Features>,
    method: &str,
    params: Value,
    answer: bool,
) -> Result<(Option<u64>, Value), ApiError> {
    let params = if let Some(features) = modern {
        stateless::annotate(params, features)?
    } else {
        params
    };
    let id = next.fetch_add(1, Ordering::SeqCst).saturating_add(1);
    let frame = if answer {
        vis_gateway_core::mcp::rpc::request(id, method, params)
    } else {
        vis_gateway_core::mcp::rpc::notification(method, params)
    };
    Ok((answer.then_some(id), frame))
}

struct Connected {
    rpc: Arc<dyn Rpc>,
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
        Box::pin(async move {
            if let Some(roots) = input.and_then(CallInput::roots) {
                self.use_roots(roots).await;
            }
            match self.rpc.stateless() {
                Some(client) => client.call(&self.rpc, method, params, input).await,
                None => self.rpc.send_with_input(method, params, input).await,
            }
        })
    }
}

impl Connected {
    /// Make `roots` the roots of the connection for the call that follows. A
    /// server of an older revision reads them with `roots/list` when it wants,
    /// so it hears that the list changed. A stateless server asks in the call.
    async fn use_roots(&self, roots: Vec<Value>) {
        let features = self.rpc.features();
        let Some(asked) = features.set_roots(roots) else {
            return;
        };
        if self.rpc.stateless().is_none() {
            // A failed notification does not stop the call: the call reports
            // a broken transport itself.
            let changed = self
                .rpc
                .send("notifications/roots/list_changed", Value::Null, false)
                .await;
            if asked && changed.is_ok() {
                features.await_read().await;
            }
        }
    }
}

async fn initialize(rpc: Arc<dyn Rpc>) -> Result<Arc<dyn Connection>, ApiError> {
    let info = initial_request(&*rpc).await;
    connect_initialized(rpc, info).await
}

fn initialize_parameters(features: &Features) -> Value {
    json!({"protocolVersion":PROTOCOL,"capabilities":features.capabilities(),"clientInfo":{"name":"vis","version":"0.1.0"}})
}

/// An unsolicited request has no person who can answer it. The roots of the
/// connection answer `roots/list` when the client declared roots.
fn unsolicited(frame: &Value, features: &Features) -> Option<Value> {
    let method = frame.get("method")?.as_str()?;
    let id = frame.get("id")?;
    if !(id.is_string() || id.is_number())
        || frame.get("jsonrpc").and_then(Value::as_str) != Some("2.0")
    {
        return None;
    }
    let result = match method {
        features::ELICITATION => Some(json!({"action":"cancel"})),
        features::SAMPLING if features.declares(method) => {
            return Some(features::refused_sampling(id));
        }
        features::ROOTS => features.read_roots(),
        "ping" => Some(json!({})),
        _ => None,
    };
    Some(result.map_or_else(
        || json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":format!("Method not found: {method}")}}),
        |result| json!({"jsonrpc":"2.0","id":id,"result":result}),
    ))
}

async fn initial_request(rpc: &dyn Rpc) -> Result<Value, ApiError> {
    rpc.send("initialize", initialize_parameters(rpc.features()), true)
        .await
}

async fn connect_initialized(
    rpc: Arc<dyn Rpc>,
    info: Result<Value, ApiError>,
) -> Result<Arc<dyn Connection>, ApiError> {
    let catalog = handshake(&*rpc, info).await;
    connected(rpc, catalog)
}

fn connected(
    rpc: Arc<dyn Rpc>,
    catalog: Result<Catalog, ApiError>,
) -> Result<Arc<dyn Connection>, ApiError> {
    let catalog = match catalog {
        Ok(catalog) => catalog,
        Err(e) if e.status == 401 => Catalog {
            needs_auth: true,
            ..Catalog::default()
        },
        Err(e) => return Err(e),
    };
    Ok(Arc::new(Connected { rpc, catalog }))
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

struct Busy<'a>(&'a AtomicBool);
impl<'a> Busy<'a> {
    fn mark(flag: &'a AtomicBool) -> Self {
        flag.store(true, Ordering::SeqCst);
        Self(flag)
    }
}
impl Drop for Busy<'_> {
    fn drop(&mut self) {
        self.0.store(false, Ordering::SeqCst);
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
