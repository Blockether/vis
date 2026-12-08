//! Prepare only the MCP names and signatures that a guest block can see.

use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use vis_core::{mcp::Registry, store::SettingOwner};

const KEYWORDS: &str = "False None True and as assert async await break class continue def del elif else except finally for from global if import in is lambda nonlocal not or pass raise return try while with yield";
const ENGINE: &str = "apropos council defs doc edit fold_session gather grep ls network_filter network_probe package_paths print println project_root_path session show vis vis_introspection vis_results vis_runtime wait";
const BUILTINS: &str = "abs all any ascii bin bool breakpoint bytearray bytes callable chr classmethod compile complex delattr dict dir divmod enumerate eval exec filter float format frozenset getattr globals hasattr hash help hex id input int isinstance issubclass iter len list locals map max memoryview min next object oct open ord pow property range repr reversed round set setattr slice sorted staticmethod str sum super tuple type vars zip";

fn contains(words: &str, name: &str) -> bool {
    words.split_ascii_whitespace().any(|word| word == name)
}

fn attribute(name: &str) -> bool {
    name.as_bytes().first().is_some_and(u8::is_ascii_alphabetic) && !contains(KEYWORDS, name)
}

fn identifier(name: &str) -> String {
    name.chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
        .collect()
}

fn server_alias(name: &str) -> String {
    let alias = identifier(name);
    let mut inner = alias.as_str();
    loop {
        if !attribute(inner) || contains(ENGINE, inner) || contains(BUILTINS, inner) {
            return format!("mcp_{alias}");
        }
        let Some(next) = inner.strip_prefix("mcp_").filter(|s| !s.is_empty()) else {
            return alias;
        };
        inner = next;
    }
}

fn schema(row: &Value, prompt: bool) -> Value {
    if prompt {
        let parameters: Vec<_> = row["arguments"].as_array().into_iter().flatten().map(|arg| {
            json!({"name":arg["name"],"required":arg["required"] == true,"schema":{"type":"string"}})
        }).collect();
        return json!({"parameters":parameters,"defs":{}});
    }
    let schema = &row["inputSchema"];
    let required = schema["required"].as_array().map_or(&[][..], Vec::as_slice);
    let parameters: Vec<_> = schema["properties"].as_object().into_iter().flatten().map(|(name, property)| {
        json!({"name":name,"required":required.iter().any(|v| v == name),"schema":property.as_object().cloned().unwrap_or_default()})
    }).collect();
    let defs: Map<_, _> = ["definitions", "$defs"]
        .iter()
        .flat_map(|key| schema[key].as_object().into_iter().flatten())
        .map(|(name, value)| (name.clone(), value.clone()))
        .collect();
    json!({"parameters":parameters,"defs":defs})
}

fn descriptor(rows: &[Value], prompt: bool) -> Value {
    let signatures: Map<_, _> = rows
        .iter()
        .filter(|row| prompt || vis_core::mcp::visible_to(row, "model"))
        .filter_map(|row| Some((row["name"].as_str()?.to_owned(), schema(row, prompt))))
        .collect();
    let mut candidates = BTreeMap::<_, Vec<_>>::new();
    for name in signatures.keys() {
        let alias = identifier(name);
        if attribute(&alias) && (prompt || alias != "prompts") {
            candidates.entry(alias).or_default().push(name);
        }
    }
    let attributes: Map<_, _> = candidates
        .into_iter()
        .filter_map(|(alias, names)| {
            let name = if signatures.contains_key(&alias) {
                alias.clone()
            } else if let [name] = names.as_slice() {
                (*name).clone()
            } else {
                return None;
            };
            Some((alias, name.into()))
        })
        .collect();
    json!({"attributes":attributes,"signatures":signatures})
}

pub(in super::super) async fn read(registry: &Registry, owners: &[SettingOwner]) -> Value {
    let mut rows = Map::new();
    for (name, (source, def)) in registry.effective(owners).await.unwrap_or_default() {
        if !registry.enabled(owners, &def) {
            continue;
        }
        let alias = server_alias(&name);
        let catalog = match registry.cached_catalog(owners, &source, &def) {
            Some(conn) => json!({
                "tool":descriptor(&conn.catalog().tools, false),
                "prompt":descriptor(&conn.catalog().prompts, true),
            }),
            None => {
                let error =
                    format!("MCP discovery required for server '{name}'. Call {alias}() first.");
                json!({"tool":{"error":error},"prompt":{"error":error}})
            }
        };
        rows.insert(name, json!({"python_name":alias,"catalog":catalog}));
    }
    rows.into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn catalog_keeps_exact_names_and_refuses_ambiguous_attributes() {
        let rows = ["alias-one", "alias+one", "exact-name", "exact_name", "prompts", "Class", "class"]
            .map(|name| json!({"name":name,"inputSchema":{"properties":{"id":{"type":"string"}},"required":["id"]}}));
        let data = descriptor(&rows, false);
        assert_eq!(
            data["attributes"],
            json!({"exact_name":"exact_name","Class":"Class"})
        );
        assert_eq!(
            data["signatures"]["alias-one"]["parameters"],
            json!([{"name":"id","required":true,"schema":{"type":"string"}}])
        );
        for (server, expected) in [
            ("list", "mcp_list"),
            ("mcp-list", "mcp_mcp_list"),
            ("ordinary-server", "ordinary_server"),
        ] {
            assert_eq!(server_alias(server), expected, "{server}");
        }
    }
}
