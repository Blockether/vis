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
mod method;
mod params;
mod stateless;
pub use http::{HttpMcp, Prover};
pub use method::McpMethod;
pub mod stdio;

use features::{Capabilities, ClientInfo, Features, Given};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Value, json};
use std::{
    future::poll_fn,
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
    task::Poll,
};
use vis_contract::foreign::{self, count, filled, given, integer, object, words};
use vis_gateway_core::mcp::rpc::{
    Answer, Empty, Fault, Message, Page, invalid_response as invalid,
};
use vis_gateway_core::{
    ApiError,
    mcp::{CallInput, Catalog, Connection, FormAnswer, Root, fault},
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
    fn send(&self, method: McpMethod, params: Value, answer: bool) -> ApiFuture<'_, Value>;
    fn send_with_input<'a>(
        &'a self,
        method: McpMethod,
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
    method: McpMethod,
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
        vis_gateway_core::mcp::rpc::request(id, method.wire(), params)
    } else {
        vis_gateway_core::mcp::rpc::notification(method.wire(), params)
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
            let method = McpMethod::from_wire(method).ok_or_else(|| {
                fault(
                    403,
                    "mcp/forbidden",
                    "This MCP request is not available through Vis.",
                )
            })?;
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
    async fn use_roots(&self, roots: Vec<Root>) {
        let features = self.rpc.features();
        let Some(reads) = features.set_roots(roots) else {
            return;
        };
        if self.rpc.stateless().is_none() {
            // A failed notification does not stop the call: the call reports
            // a broken transport itself.
            let changed = self
                .rpc
                .send(McpMethod::RootsChanged, Value::Null, false)
                .await;
            if reads > 0 && changed.is_ok() {
                features.await_read(reads).await;
            }
        }
    }
}

async fn initialize(rpc: Arc<dyn Rpc>) -> Result<Arc<dyn Connection>, ApiError> {
    let info = initial_request(&*rpc).await;
    connect_initialized(rpc, info).await
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Initialize {
    protocol_version: &'static str,
    capabilities: Capabilities,
    client_info: ClientInfo,
}

fn initialize_parameters(features: &Features) -> Value {
    json!(Initialize {
        protocol_version: PROTOCOL,
        capabilities: features.capabilities(),
        client_info: features::CLIENT,
    })
}

/// What a server says about itself, in the answer to `initialize` or `server/discover`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Info {
    #[serde(deserialize_with = "filled")]
    protocol_version: Option<String>,
    #[serde(deserialize_with = "words")]
    supported_versions: Vec<String>,
    #[serde(deserialize_with = "object")]
    capabilities: Offered,
}

/// The lists that a server has. It gives an object, often an empty one, for each.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Offered {
    #[serde(deserialize_with = "given")]
    tools: Option<IgnoredAny>,
    #[serde(deserialize_with = "given")]
    resources: Option<IgnoredAny>,
    #[serde(deserialize_with = "given")]
    prompts: Option<IgnoredAny>,
}

/// Why a request to a server failed.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Cause {
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
    /// The HTTP status of the server.
    #[serde(deserialize_with = "count")]
    upstream_status: Option<u64>,
    /// The JSON-RPC error of the server.
    #[serde(deserialize_with = "integer")]
    rpc_code: Option<i64>,
}

impl Cause {
    fn of(error: &ApiError) -> Self {
        foreign::view(error.fields())
    }
}

/// An unsolicited request has no person who can answer it. The roots of the
/// connection answer `roots/list` when the client declared roots.
fn unsolicited(message: &Message, features: &Features) -> Option<Value> {
    let (word, id) = message.request()?;
    let result = match McpMethod::from_wire(word) {
        Some(McpMethod::Elicit) => Ok(Given::Form(FormAnswer::Cancel)),
        Some(method @ McpMethod::CreateMessage) if features.declares(method) => {
            Err(features::refused_sampling())
        }
        Some(McpMethod::ListRoots) => features
            .read_roots()
            .ok_or_else(|| Fault::unknown_method(word)),
        Some(McpMethod::Ping) => Ok(Given::Pong(Empty {})),
        _ => Err(Fault::unknown_method(word)),
    };
    Some(json!(Answer::new(id.clone(), result)))
}

async fn initial_request(rpc: &dyn Rpc) -> Result<Info, ApiError> {
    let params = initialize_parameters(rpc.features());
    rpc.send(McpMethod::Initialize, params, true)
        .await
        .map(foreign::view)
}

async fn connect_initialized(
    rpc: Arc<dyn Rpc>,
    info: Result<Info, ApiError>,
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

async fn handshake(rpc: &dyn Rpc, info: Result<Info, ApiError>) -> Result<Catalog, ApiError> {
    let info = info?;
    let version = info.protocol_version.as_deref().unwrap_or(PROTOCOL);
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
    rpc.send(McpMethod::Initialized, Value::Null, false).await?;
    read_catalog(rpc, &info).await
}

async fn read_catalog(rpc: &dyn Rpc, info: &Info) -> Result<Catalog, ApiError> {
    let mut catalog = Catalog::default();
    let offered = &info.capabilities;
    if offered.tools.is_some() {
        catalog.tools = read_pages(rpc, McpMethod::ListTools, |page| page.tools).await?;
    }
    if offered.resources.is_some() {
        catalog.resources =
            read_pages(rpc, McpMethod::ListResources, |page| page.resources).await?;
    }
    if offered.prompts.is_some() {
        catalog.prompts = read_pages(rpc, McpMethod::ListPrompts, |page| page.prompts).await?;
    }
    Ok(catalog)
}

/// One page of a list. It has only the rows of the method that asked.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Listed {
    tools: Option<Vec<Value>>,
    resources: Option<Vec<Value>>,
    prompts: Option<Vec<Value>>,
    #[serde(rename = "nextCursor", deserialize_with = "filled")]
    next: Option<String>,
}

/// All rows of one list of the server.
async fn read_pages(
    rpc: &dyn Rpc,
    method: McpMethod,
    of: fn(Listed) -> Option<Vec<Value>>,
) -> Result<Vec<Value>, ApiError> {
    let mut rows = Vec::new();
    let mut cursor: Option<String> = None;
    for _ in 0..64 {
        let ask = Page {
            cursor: cursor.as_deref(),
        };
        let mut page: Listed = foreign::view(rpc.send(method, json!(ask), true).await?);
        let next = page.next.take();
        let more = of(page).ok_or_else(invalid)?;
        if rows.len() + more.len() > 4096 {
            return Err(limit());
        }
        rows.extend(more);
        if next.is_none() {
            return Ok(rows);
        }
        if next == cursor {
            return Err(invalid());
        }
        cursor = next;
    }
    Err(limit())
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
