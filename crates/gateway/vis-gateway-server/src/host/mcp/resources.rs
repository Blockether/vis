//! MCP resources as outside attachments: `list_attachments()` lists them with
//! source `mcp`, and `get_attachment` and `read_attachment` take their id,
//! `mcp:<server>:<uri>`.

use crate::json_text;
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::time::Duration;
use vis_codec::future::BoxFuture;
use vis_contract::foreign::{self, count, filled, rows as list, string};
use vis_gateway_core::{
    ApiError,
    mcp::{Registry, rpc::Page as Ask},
    store::SettingOwner,
};
use vis_mcp::McpMethod;

/// The source of an MCP resource row.
const SOURCE: &str = "mcp";
/// A server gets this long to list its resources.
const LISTING: Duration = Duration::from_secs(3);
/// Pages of one `resources/list`.
const PAGES: usize = 64;

/// The server and URI of an MCP resource id.
pub(in crate::host) fn target(id: &str) -> Option<(&str, &str)> {
    let rest = id.strip_prefix("mcp:")?;
    let (server, uri) = rest.split_once(':')?;
    (!server.is_empty() && !uri.is_empty()).then_some((server, uri))
}

/// One resource of `resources/list`.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Listed {
    #[serde(deserialize_with = "filled")]
    uri: Option<String>,
    #[serde(deserialize_with = "filled")]
    name: Option<String>,
    #[serde(deserialize_with = "filled")]
    mime_type: Option<String>,
    #[serde(deserialize_with = "count")]
    size: Option<u64>,
    #[serde(deserialize_with = "filled")]
    description: Option<String>,
}

/// One page of `resources/list`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Page {
    #[serde(deserialize_with = "list")]
    resources: Vec<Listed>,
    #[serde(deserialize_with = "filled")]
    next_cursor: Option<String>,
}

/// The answer of `resources/read`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Contents {
    #[serde(deserialize_with = "list")]
    contents: Vec<Content>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Content {
    #[serde(deserialize_with = "filled")]
    blob: Option<String>,
    #[serde(deserialize_with = "string")]
    text: Option<String>,
}

/// The attachment row of an MCP resource.
#[derive(Serialize)]
pub(in crate::host) struct Resource {
    id: String,
    source: &'static str,
    server: String,
    uri: String,
    pub filename: String,
    version: u64,
    is_pending: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    media_type: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    size: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<String>,
}

impl Resource {
    /// `None` without a URI.
    fn of(server: &str, listed: Listed) -> Option<Self> {
        let uri = listed.uri?;
        Some(Self {
            id: format!("{SOURCE}:{server}:{uri}"),
            source: SOURCE,
            server: server.into(),
            filename: listed.name.unwrap_or_else(|| uri.clone()),
            uri,
            version: 1,
            is_pending: false,
            media_type: listed.mime_type,
            size: listed.size,
            description: listed.description,
        })
    }
}

/// The parameters of `resources/read`.
#[derive(Serialize)]
struct Read<'a> {
    uri: &'a str,
}

/// Every page of `resources/list`, or `None` when the server refuses it.
async fn listed(registry: &Registry, owners: &[SettingOwner], server: &str) -> Option<Vec<Listed>> {
    let mut rows = Vec::new();
    let mut cursor: Option<String> = None;
    for _ in 0..PAGES {
        let params = json!(Ask {
            cursor: cursor.as_deref(),
        });
        let page = registry
            .call(
                owners,
                server,
                McpMethod::ListResources.wire(),
                params,
                false,
            )
            .await
            .ok()?;
        let page: Page = foreign::view(page);
        rows.extend(page.resources);
        if page.next_cursor.is_none() || page.next_cursor == cursor {
            break;
        }
        cursor = page.next_cursor;
    }
    Some(rows)
}

/// The connected servers that give resources, with their cached lists, in name order.
async fn servers(registry: &Registry, owners: &[SettingOwner]) -> Vec<(String, Vec<Listed>)> {
    registry
        .effective(owners)
        .await
        .unwrap_or_default()
        .into_iter()
        .filter_map(|(name, (source, def))| {
            let conn = registry.cached_catalog(owners, &source, &def)?;
            let cached = conn.catalog().resources.iter();
            Some((name, cached.map(foreign::view).collect()))
        })
        .collect()
}

/// The resources of the connected servers as attachment rows. A server that
/// cannot list them now gives the resources it listed when it connected.
pub(in crate::host) async fn rows(registry: &Registry, owners: &[SettingOwner]) -> Vec<Resource> {
    let servers = servers(registry, owners).await;
    let lists = super::bindings::join_all(
        servers
            .iter()
            .map(|(server, cached)| {
                Box::pin(async move {
                    let live = tokio::time::timeout(LISTING, listed(registry, owners, server))
                        .await
                        .ok()
                        .flatten();
                    live.unwrap_or_else(|| cached.clone())
                }) as BoxFuture<'_, Vec<Listed>>
            })
            .collect(),
    )
    .await;
    servers
        .iter()
        .zip(lists)
        .flat_map(|((server, _), resources)| {
            let rows = resources.into_iter();
            rows.filter_map(|listed| Resource::of(server, listed))
        })
        .collect()
}

fn unknown(id: &str) -> ApiError {
    ApiError::new(
        400,
        "tool-failed",
        format!(
            "unknown id or filename {}; use list_attachments().",
            json_text(id)
        ),
    )
}

/// The row of the MCP resource `id`. A URI the list does not have, such as
/// one from a resource template, still reads from its server.
pub(in crate::host) async fn locate(
    registry: &Registry,
    owners: &[SettingOwner],
    id: &str,
) -> Result<Resource, ApiError> {
    let (server, uri) = target(id).ok_or_else(|| unknown(id))?;
    let servers = servers(registry, owners).await;
    let (_, cached) = servers
        .iter()
        .find(|(name, _)| name == server)
        .ok_or_else(|| unknown(id))?;
    let known = cached
        .iter()
        .find(|listed| listed.uri.as_deref() == Some(uri));
    let listed = known.cloned().unwrap_or_else(|| Listed {
        uri: Some(uri.into()),
        ..Listed::default()
    });
    Resource::of(server, listed).ok_or_else(|| unknown(id))
}

/// The bytes of the resource row as base64: the first content of
/// `resources/read`, a blob as it is or text as UTF-8.
pub(in crate::host) async fn read(
    registry: &Registry,
    owners: &[SettingOwner],
    row: &Resource,
) -> Result<String, ApiError> {
    let params = json!(Read { uri: &row.uri });
    let reply = registry
        .call(
            owners,
            &row.server,
            McpMethod::ReadResource.wire(),
            params,
            false,
        )
        .await?;
    let reply: Contents = foreign::view(reply);
    let Some(content) = reply.contents.into_iter().next() else {
        return Err(ApiError::new(
            400,
            "tool-failed",
            format!("MCP resource {} has no content.", json_text(&row.uri)),
        ));
    };
    if let Some(blob) = content.blob {
        // Servers may wrap base64 in lines; the runtime wants it plain.
        return Ok(blob.split_ascii_whitespace().collect());
    }
    let text = content.text.unwrap_or_default();
    Ok(vis_contract::base64::base64_encode(text.as_bytes()))
}

#[cfg(test)]
mod tests {
    use super::super::{FormContext, tool_call};
    use super::*;
    use serde_json::Value;
    use std::sync::{Arc, Weak};
    use vis_contract::config::McpServer;
    use vis_gateway_core::{
        mcp::{Catalog, Connection, Definition, Host, MemoryHost},
        services::ApiFuture,
    };
    use vis_tools::worker::host::CallbackCancel;

    #[test]
    fn resources_become_rows_with_mcp_ids() {
        let row = |listed: Value| {
            let row = Resource::of("docs", serde_json::from_value(listed).unwrap());
            row.map(|row| json!(row))
        };
        let resource = json!({"uri":"file:///a:b.txt","name":"a.txt","mimeType":"text/plain","size":3,"description":"A"});
        let first = row(resource).unwrap();
        assert_eq!(first["id"], "mcp:docs:file:///a:b.txt");
        assert_eq!(first["source"], "mcp");
        assert_eq!(first["filename"], "a.txt");
        assert_eq!(first["media_type"], "text/plain");
        assert_eq!(
            target("mcp:docs:file:///a:b.txt"),
            Some(("docs", "file:///a:b.txt"))
        );
        assert_eq!(target("mcp::x"), None);
        assert_eq!(target("att-1"), None);
        assert_eq!(row(json!({"uri":"u://x"})).unwrap()["filename"], "u://x");
        assert!(row(json!({"name":"x"})).is_none());
    }

    struct Docs(Catalog);

    impl Connection for Docs {
        fn catalog(&self) -> &Catalog {
            &self.0
        }
        fn call<'a>(&'a self, method: &'a str, params: Value) -> ApiFuture<'a, Value> {
            Box::pin(async move {
                Ok(match method {
                    "resources/list" => json!({"resources": self.0.resources}),
                    "prompts/list" => json!({"prompts": self.0.prompts}),
                    "tools/list" => json!({"tools": self.0.tools}),
                    "resources/read" if params["uri"] == "u://blob" => {
                        json!({"contents":[{"uri":"u://blob","blob":"eA==\n"}]})
                    }
                    "resources/read" => {
                        json!({"contents":[{"uri":params["uri"],"text":"żółw"}]})
                    }
                    "tools/call" => json!({"content": []}),
                    "prompts/get" => json!({
                        "description": "Review.",
                        "messages": [{"role":"user","content":{"type":"text","text":format!("check {}", params["arguments"]["code"].as_str().unwrap_or_default())}}]
                    }),
                    _ => return Err(ApiError::new(404, "mcp/unknown", "no")),
                })
            })
        }
    }

    #[derive(Default)]
    struct Fixture(MemoryHost);

    impl Host for Fixture {
        fn definitions(&self, owner: SettingOwner) -> ApiFuture<'_, Vec<Definition>> {
            self.0.definitions(owner)
        }
        fn connect(&self, _: Definition) -> ApiFuture<'_, Arc<dyn Connection>> {
            Box::pin(async {
                Ok(Arc::new(Docs(Catalog {
                    tools: vec![
                        json!({"name":"prompts","inputSchema":{"type":"object"}}),
                        json!({"name":"search","inputSchema":{"type":"object"}}),
                        json!({"name":"hidden","_meta":{"ui":{"visibility":["app"]}}}),
                    ],
                    resources: vec![
                        json!({"uri":"u://text","name":"notes.md","mimeType":"text/markdown"}),
                        json!({"uri":"u://blob"}),
                    ],
                    prompts: vec![
                        json!({"name":"review","arguments":[{"name":"code","required":true}]}),
                    ],
                    needs_auth: false,
                })) as Arc<dyn Connection>)
            })
        }
    }

    #[tokio::test]
    async fn resources_and_prompts_reach_the_model_as_in_the_old_client() {
        let host = Arc::new(Fixture::default());
        let spec = json!({"transport":"stdio","command":"fixture"});
        let spec = McpServer::read(&spec).unwrap();
        host.0
            .write(SettingOwner::Global, "docs".into(), Some(spec.clone()))
            .await
            .unwrap();
        let registry = Registry::new(host);
        let def = Definition {
            name: "docs".into(),
            spec,
            managed: true,
        };
        registry.start(SettingOwner::Global, def).await;
        let owners = [SettingOwner::Global];

        let listed = rows(&registry, &owners).await;
        let ids: Vec<_> = listed.iter().map(|row| row.id.as_str()).collect();
        assert_eq!(ids, ["mcp:docs:u://text", "mcp:docs:u://blob"]);
        assert_eq!(listed[0].filename, "notes.md");
        assert_eq!(listed[1].filename, "u://blob");
        assert_eq!(read(&registry, &owners, &listed[1]).await.unwrap(), "eA==");
        // A URI the list does not have, as from a template, still reads.
        let templated = locate(&registry, &owners, "mcp:docs:u://t/7")
            .await
            .unwrap();
        assert_eq!(templated.uri, "u://t/7");
        let text = read(&registry, &owners, &templated).await.unwrap();
        assert_eq!(text, vis_contract::base64::base64_encode("żółw".as_bytes()));
        assert!(locate(&registry, &owners, "mcp:other:u://x").await.is_err());

        let bound = super::super::bindings::tool_bindings(
            &registry,
            &owners,
            Default::default(),
            None,
            usize::MAX,
        );
        let bound = bound.await.tools;
        let ids: Vec<_> = bound.iter().map(|tool| tool.id.as_str()).collect();
        assert_eq!(ids, ["docs.search", "docs.prompts.review"]);
        let prompt = &bound[1];
        let answer = super::super::prompt_call(&registry, &owners, prompt, json!({"code": 7}))
            .await
            .unwrap();
        assert_eq!(answer["text"], "user: check 7");
        assert_eq!(answer["description"], "Review.");

        // The one function for all prompts of a large server takes the name from the call.
        let mut any = prompt.clone();
        any.tool.clear();
        let call = json!({"name": "review", "arguments": {"code": 7}});
        let same = super::super::prompt_call(&registry, &owners, &any, call)
            .await
            .unwrap();
        assert_eq!(same, answer);
        let call = json!({"code": 7});
        let error = super::super::prompt_call(&registry, &owners, &any, call).await;
        let text = error.unwrap_err().envelope().to_string();
        assert!(
            text.contains("takes the name of a tool or prompt"),
            "{text}"
        );

        // The model chooses the name here, so a tool that is only for apps stays closed.
        let mut any = bound[0].clone();
        any.tool.clear();
        let cancel = CallbackCancel::default();
        let call = async |name: &str| {
            let context = FormContext {
                gateway: Weak::new(),
                sid: "session",
                activation: "turn",
                cancel: &cancel,
                roots: &[],
                model: None,
            };
            tool_call(&registry, &owners, &any, json!({"name": name}), context).await
        };
        assert_eq!(call("search").await.unwrap()["tool"], "search");
        let error = call("hidden").await.unwrap_err();
        assert_eq!(error.status, 403);
        let text = error.envelope().to_string();
        assert!(text.contains("not visible to the model"), "{text}");
    }
}
