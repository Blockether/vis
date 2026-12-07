//! A fixed same-origin endpoint supplies remote capabilities, not local authority.
use crate::{SqliteStore, sqlite::statement};
use js_sys::{Function, Promise};
use serde_json::{Value, json};
use std::{cell::Cell, rc::Rc};
use vis_core::{
    ApiError,
    mcp::{Catalog, Connection, Definition, Host, fault, rpc},
    services::ApiFuture,
    store::SettingOwner,
};
use wasm_bindgen::JsValue;
use wasm_bindgen_futures::JsFuture;

#[derive(Clone)]
pub(crate) struct Broker(pub Function);

impl Broker {
    pub async fn call(
        &self,
        area: &str,
        data: Value,
        unavailable: fn() -> ApiError,
    ) -> Result<Value, ApiError> {
        let pending = self
            .0
            .call2(&JsValue::UNDEFINED, &area.into(), &data.to_string().into())
            .map_err(|_| unavailable())?;
        let value = JsFuture::from(Promise::resolve(&pending))
            .await
            .map_err(|_| unavailable())?;
        serde_json::from_str(&value.as_string().ok_or_else(unavailable)?).map_err(|_| unavailable())
    }
}

pub(super) struct Mcp {
    broker: Option<Broker>,
    store: SqliteStore,
}

impl Mcp {
    pub fn new(broker: Option<Broker>, store: SqliteStore) -> Self {
        Self { broker, store }
    }
}

fn owner_name(owner: &SettingOwner) -> String {
    match owner {
        SettingOwner::Global => "global".into(),
        SettingOwner::Project(id) => format!("project/{id}"),
        SettingOwner::Group(id) => format!("group/{id}"),
        SettingOwner::Session(id) => format!("session/{id}"),
    }
}

fn table() -> Value {
    statement(
        "CREATE TABLE IF NOT EXISTS browser_mcp (scope TEXT NOT NULL,name TEXT NOT NULL,spec TEXT NOT NULL,PRIMARY KEY(scope,name))",
        json!([]),
    )
}

fn offline() -> ApiError {
    fault(
        503,
        "mcp/unavailable",
        "The browser MCP relay is not available",
    )
}

fn streamable(spec: &Value) -> Result<(), ApiError> {
    if spec["transport"] == "stdio" {
        return Err(fault(
            503,
            "mcp/stdio-unavailable",
            "The browser does not start local MCP processes",
        ));
    }
    if spec["transport"] != "streamable_http" {
        return Err(fault(
            503,
            "mcp/unavailable",
            "Use a Streamable HTTP MCP relay",
        ));
    }
    if spec.get("headers").is_some() || spec.get("auth").is_some() {
        return Err(fault(
            400,
            "mcp/invalid-request",
            "The browser MCP relay owns credentials and HTTP headers",
        ));
    }
    // The URL is a display label. Do not retain URL credentials, query tokens or fragments.
    let Some(url) = spec["url"]
        .as_str()
        .and_then(|url| url.strip_prefix("https://"))
    else {
        return Err(fault(
            400,
            "mcp/invalid-request",
            "Use an HTTPS MCP service label",
        ));
    };
    if url.is_empty()
        || url
            .bytes()
            .any(|b| b.is_ascii_whitespace() || b.is_ascii_control() || b"@?#\\".contains(&b))
    {
        return Err(fault(
            400,
            "mcp/invalid-request",
            "Use an HTTPS MCP service label without credentials",
        ));
    }
    Ok(())
}

impl Host for Mcp {
    fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
        Box::pin(async move {
            let rows = self
                .store
                .sidecar(&[
                    table(),
                    statement(
                        "SELECT name,spec FROM browser_mcp WHERE scope=?1 ORDER BY name",
                        json!([owner_name(&owner)]),
                    ),
                ])
                .await?;
            rows[1]
                .as_array()
                .ok_or_else(offline)?
                .iter()
                .map(|row| {
                    Ok(Definition {
                        name: row["name"].as_str().ok_or_else(offline)?.into(),
                        spec: serde_json::from_str(row["spec"].as_str().ok_or_else(offline)?)
                            .map_err(|_| offline())?,
                        managed: true,
                    })
                })
                .collect()
        })
    }

    fn write(&self, owner: SettingOwner, name: String, server: Option<Value>) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let owner = owner_name(&owner);
            let edit = if let Some(spec) = server {
                streamable(&spec)?;
                if self.broker.is_none() {
                    return Err(offline());
                }
                statement(
                    "INSERT INTO browser_mcp VALUES(?1,?2,?3) ON CONFLICT(scope,name) DO UPDATE SET spec=excluded.spec",
                    json!([owner, name, spec.to_string()]),
                )
            } else {
                statement(
                    "DELETE FROM browser_mcp WHERE scope=?1 AND name=?2",
                    json!([owner, name]),
                )
            };
            self.store.sidecar(&[table(), edit]).await?;
            Ok(())
        })
    }

    fn connect_for(
        &self,
        owner: SettingOwner,
        server: Definition,
    ) -> ApiFuture<'_, Rc<dyn Connection>> {
        Box::pin(async move {
            streamable(&server.spec)?;
            let broker = self.broker.clone().ok_or_else(offline)?;
            let owner = owner_name(&owner);
            // Send only the canonical server name. The relay selects the approved upstream.
            let mut rows = broker
                .call(
                    "mcp",
                    json!({"op":"connect","scope":owner,"server":server.name}),
                    offline,
                )
                .await?;
            let connection = rows["connection"]
                .as_str()
                .filter(|s| !s.is_empty() && s.len() <= 256)
                .ok_or_else(offline)?
                .into();
            let mut catalog = Catalog {
                needs_auth: rows["needs_auth"] == true,
                ..Default::default()
            };
            for (key, list) in [
                ("tools", &mut catalog.tools),
                ("resources", &mut catalog.resources),
                ("prompts", &mut catalog.prompts),
            ] {
                if let Some(values) = rows[key].as_array_mut() {
                    *list = std::mem::take(values);
                }
            }
            Ok(Rc::new(Link {
                broker,
                owner,
                connection,
                server: server.name,
                next: Cell::new(0),
                catalog,
            }) as Rc<dyn Connection>)
        })
    }
}

struct Link {
    broker: Broker,
    owner: String,
    connection: String,
    server: String,
    next: Cell<u64>,
    catalog: Catalog,
}

impl Connection for Link {
    fn catalog(&self) -> &Catalog {
        &self.catalog
    }

    fn call<'a>(&'a self, method: &'a str, params: Value) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let id = self.next.get().checked_add(1).ok_or_else(offline)?;
            self.next.set(id);
            let value = self
                .broker
                .call(
                    "mcp",
                    json!({"op":"call","scope":self.owner,"server":self.server,
                "connection":self.connection,"request":rpc::request(id,method,params)}),
                    offline,
                )
                .await?;
            rpc::response(&value, id)
        })
    }
}

/// The relay owns installed extension authorization. No code loads on the page.
pub(super) struct Extensions(pub Broker);

fn extension_offline() -> ApiError {
    ApiError::new(
        503,
        "extensions-unavailable",
        "The browser extension relay is not available.",
    )
}

impl Extensions {
    async fn operation(
        &self,
        op: &str,
        session: &vis_core::store::SessionFacts,
        input: Value,
    ) -> Result<Value, ApiError> {
        self.0
            .call(
                "extensions",
                json!({"op":op,"session_id":session.session.id,"input":input}),
                extension_offline,
            )
            .await
    }
}

impl vis_core::extensions::Host for Extensions {
    fn commands<'a>(
        &'a self,
        session: &'a vis_core::store::SessionFacts,
        channel: vis_core::extensions::Channel,
    ) -> ApiFuture<'a, Vec<Value>> {
        Box::pin(async move {
            let channel = match channel {
                vis_core::extensions::Channel::Tui => "tui",
                vis_core::extensions::Channel::Web => "web",
            };
            let mut answer = self
                .operation("commands", session, json!({"channel":channel}))
                .await?;
            answer["commands"]
                .as_array_mut()
                .map(std::mem::take)
                .ok_or_else(extension_offline)
        })
    }

    fn keybindings<'a>(
        &'a self,
        session: &'a vis_core::store::SessionFacts,
    ) -> ApiFuture<'a, Vec<Value>> {
        Box::pin(async move {
            let mut answer = self.operation("keybindings", session, Value::Null).await?;
            answer["keybindings"]
                .as_array_mut()
                .map(std::mem::take)
                .ok_or_else(extension_offline)
        })
    }

    fn keybinding<'a>(
        &'a self,
        session: &'a vis_core::store::SessionFacts,
        binding: &'a vis_core::extensions::Keybinding,
    ) -> ApiFuture<'a, Option<Value>> {
        Box::pin(async move {
            let mut answer = self
                .operation(
                    "keybinding",
                    session,
                    json!({"extension":binding.extension,"group":binding.group,"key":binding.key}),
                )
                .await?;
            let result = answer
                .get_mut("result")
                .ok_or_else(extension_offline)?
                .take();
            Ok((!result.is_null()).then_some(result))
        })
    }

    fn reload(&self, workspace: Option<String>) -> ApiFuture<'_, vis_core::extensions::Reload> {
        Box::pin(async move {
            let mut result = self
                .0
                .call(
                    "extensions",
                    json!({"op":"reload","workspace":workspace}),
                    extension_offline,
                )
                .await?;
            Ok(vis_core::extensions::Reload {
                loaded: result["loaded"].as_u64().ok_or_else(extension_offline)?,
                failed: result["failed"].as_u64().ok_or_else(extension_offline)?,
                scopes: result["scopes"]
                    .as_array_mut()
                    .map(std::mem::take)
                    .ok_or_else(extension_offline)?,
            })
        })
    }
}
