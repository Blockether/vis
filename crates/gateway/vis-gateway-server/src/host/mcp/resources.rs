//! MCP resources as outside attachments: `list_attachments()` lists them with
//! source `mcp`, and `get_attachment` and `read_attachment` take their id,
//! `mcp:<server>:<uri>`.

use serde_json::{Value, json};
use std::{future::Future, pin::Pin, time::Duration};
use vis_gateway_core::{ApiError, mcp::Registry, store::SettingOwner};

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

/// The attachment row of `resource` of `server`, or `None` without a URI.
fn row(server: &str, resource: &Value) -> Option<Value> {
    let uri = resource["uri"].as_str().filter(|uri| !uri.is_empty())?;
    let filename = resource["name"]
        .as_str()
        .filter(|name| !name.is_empty())
        .unwrap_or(uri);
    let mut row = json!({
        "id": format!("{SOURCE}:{server}:{uri}"),
        "source": SOURCE,
        "server": server,
        "uri": uri,
        "filename": filename,
        "version": 1,
        "is_pending": false,
    });
    if let Some(media) = resource["mimeType"].as_str() {
        row["media_type"] = json!(media);
    }
    if let Some(size) = resource["size"].as_u64() {
        row["size"] = json!(size);
    }
    if let Some(text) = resource["description"].as_str().filter(|t| !t.is_empty()) {
        row["description"] = json!(text);
    }
    Some(row)
}

/// Every page of `resources/list`, or `None` when the server refuses it.
async fn listed(registry: &Registry, owners: &[SettingOwner], server: &str) -> Option<Vec<Value>> {
    let mut rows = Vec::new();
    let mut cursor: Option<String> = None;
    for _ in 0..PAGES {
        let params = cursor
            .as_ref()
            .map_or_else(|| json!({}), |cursor| json!({"cursor": cursor}));
        let mut page = registry
            .call(owners, server, "resources/list", params, false)
            .await
            .ok()?;
        if let Value::Array(more) = page["resources"].take() {
            rows.extend(more);
        }
        match page["nextCursor"].as_str().filter(|next| !next.is_empty()) {
            Some(next) if cursor.as_deref() != Some(next) => cursor = Some(next.to_owned()),
            _ => break,
        }
    }
    Some(rows)
}

/// The connected servers that give resources, with their cached lists, in name order.
async fn servers(registry: &Registry, owners: &[SettingOwner]) -> Vec<(String, Vec<Value>)> {
    registry
        .effective(owners)
        .await
        .unwrap_or_default()
        .into_iter()
        .filter_map(|(name, (source, def))| {
            let conn = registry.cached_catalog(owners, &source, &def)?;
            let cached = conn.catalog().resources.clone();
            Some((name, cached))
        })
        .collect()
}

/// The resources of the connected servers as attachment rows. A server that
/// cannot list them now gives the resources it listed when it connected.
pub(in crate::host) async fn rows(registry: &Registry, owners: &[SettingOwner]) -> Vec<Value> {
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
                }) as Pin<Box<dyn Future<Output = Vec<Value>> + '_>>
            })
            .collect(),
    )
    .await;
    servers
        .iter()
        .zip(lists)
        .flat_map(|((server, _), resources)| {
            resources
                .iter()
                .filter_map(|resource| row(server, resource))
                .collect::<Vec<_>>()
        })
        .collect()
}

fn unknown(id: &str) -> ApiError {
    ApiError::new(
        400,
        "tool-failed",
        format!(
            "unknown id or filename {}; use list_attachments().",
            json!(id)
        ),
    )
}

/// The row of the MCP resource `id`. A URI the list does not have, such as
/// one from a resource template, still reads from its server.
pub(in crate::host) async fn locate(
    registry: &Registry,
    owners: &[SettingOwner],
    id: &str,
) -> Result<Value, ApiError> {
    let (server, uri) = target(id).ok_or_else(|| unknown(id))?;
    let servers = servers(registry, owners).await;
    let (_, cached) = servers
        .iter()
        .find(|(name, _)| name == server)
        .ok_or_else(|| unknown(id))?;
    let known = cached.iter().find(|resource| resource["uri"] == uri);
    row(server, known.unwrap_or(&json!({"uri": uri}))).ok_or_else(|| unknown(id))
}

/// The bytes of the resource row as base64: the first content of
/// `resources/read`, a blob as it is or text as UTF-8.
pub(in crate::host) async fn read(
    registry: &Registry,
    owners: &[SettingOwner],
    row: &Value,
) -> Result<String, ApiError> {
    let id = row["id"].as_str().unwrap_or_default();
    let (Some(server), Some(uri)) = (row["server"].as_str(), row["uri"].as_str()) else {
        return Err(unknown(id));
    };
    let reply = registry
        .call(owners, server, "resources/read", json!({"uri": uri}), false)
        .await?;
    let Some(content) = reply["contents"].get(0) else {
        return Err(ApiError::new(
            400,
            "tool-failed",
            format!("MCP resource {} has no content.", json!(uri)),
        ));
    };
    if let Some(blob) = content["blob"].as_str().filter(|blob| !blob.is_empty()) {
        // Servers may wrap base64 in lines; the runtime wants it plain.
        return Ok(blob.split_ascii_whitespace().collect());
    }
    let text = content["text"].as_str().unwrap_or_default();
    Ok(vis_codec::base64::base64_encode(text.as_bytes()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;
    use vis_gateway_core::{
        mcp::{Catalog, Connection, Definition, Host, MemoryHost},
        services::ApiFuture,
    };

    #[test]
    fn resources_become_rows_with_mcp_ids() {
        let resource = json!({"uri":"file:///a:b.txt","name":"a.txt","mimeType":"text/plain","size":3,"description":"A"});
        let first = row("docs", &resource).unwrap();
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
        assert_eq!(
            row("docs", &json!({"uri":"u://x"})).unwrap()["filename"],
            "u://x"
        );
        assert!(row("docs", &json!({"name":"x"})).is_none());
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
        let ids: Vec<_> = listed
            .iter()
            .map(|row| row["id"].as_str().unwrap())
            .collect();
        assert_eq!(ids, ["mcp:docs:u://text", "mcp:docs:u://blob"]);
        assert_eq!(listed[0]["filename"], "notes.md");
        assert_eq!(listed[1]["filename"], "u://blob");
        assert_eq!(read(&registry, &owners, &listed[1]).await.unwrap(), "eA==");
        // A URI the list does not have, as from a template, still reads.
        let templated = locate(&registry, &owners, "mcp:docs:u://t/7")
            .await
            .unwrap();
        assert_eq!(templated["uri"], "u://t/7");
        let text = read(&registry, &owners, &templated).await.unwrap();
        assert_eq!(text, vis_codec::base64::base64_encode("żółw".as_bytes()));
        assert!(locate(&registry, &owners, "mcp:other:u://x").await.is_err());

        let bound =
            super::super::bindings::tool_bindings(&registry, &owners, Default::default(), None)
                .await;
        let ids: Vec<_> = bound.iter().map(|tool| tool.id.as_str()).collect();
        assert_eq!(ids, ["docs.search", "docs.prompts.review"]);
        let prompt = &bound[1];
        let answer = super::super::prompt_call(&registry, &owners, prompt, json!({"code": 7}))
            .await
            .unwrap();
        assert_eq!(answer["text"], "user: check 7");
        assert_eq!(answer["description"], "Review.");
    }
}
