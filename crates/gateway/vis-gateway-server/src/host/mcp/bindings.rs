//! Bind each MCP tool the model may see as a native call: `server.tool(...)`,
//! and each prompt as `server.prompts.name(...)`.

use super::fit::{Bound, Server, fit, rest_note};
use crate::host::callbacks::{McpKind, McpTool};
use serde::{Deserialize, Deserializer};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    task::Poll,
    time::Duration,
};
use vis_codec::future::BoxFuture;
use vis_contract::{
    foreign::{self, flag, maybe, object, rows, text, values, word, words},
    runtime::{ToolParameter, ToolParameterKind},
    services::SHELL,
};
use vis_gateway_core::{
    mcp::{self, Registry, rpc::Page},
    store::SettingOwner,
};
use vis_mcp::McpMethod;

/// A server without a cached catalog gets this long to list its tools.
const DISCOVERY: Duration = Duration::from_secs(3);
const SUMMARY_CHARS: usize = 160;
const FIELD_CHARS: usize = 240;

type Names = BTreeSet<String>;

/// A tool of `tools/list` or a prompt of `prompts/list`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Listed<'a> {
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    title: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    description: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "object")]
    input_schema: Input<'a>,
    /// The arguments of a prompt.
    #[serde(borrow, deserialize_with = "rows")]
    arguments: Vec<Argument<'a>>,
}

/// The input schema of a tool.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Input<'a> {
    #[serde(borrow, deserialize_with = "properties")]
    properties: Vec<(Cow<'a, str>, Property<'a>)>,
    #[serde(borrow, deserialize_with = "foreign::texts")]
    required: Vec<Cow<'a, str>>,
    /// False, or a schema for the other arguments.
    #[serde(deserialize_with = "flag")]
    additional_properties: Option<bool>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Property<'a> {
    #[serde(rename = "type", deserialize_with = "types")]
    kinds: Vec<String>,
    #[serde(rename = "enum", deserialize_with = "values")]
    values: Vec<Value>,
    #[serde(borrow, deserialize_with = "maybe")]
    items: Option<Box<Property<'a>>>,
    #[serde(borrow, deserialize_with = "text")]
    description: Cow<'a, str>,
}

/// One type or a list of types.
fn types<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<String>, D::Error> {
    match Value::deserialize(from)? {
        Value::String(kind) => Ok(vec![kind]),
        kinds => words(kinds).map_err(serde::de::Error::custom),
    }
}

/// One argument of a prompt.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Argument<'a> {
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    description: Cow<'a, str>,
    #[serde(deserialize_with = "flag")]
    required: Option<bool>,
}

/// The properties of a schema in the order of the server.
fn properties<'de, D: Deserializer<'de>>(
    from: D,
) -> Result<Vec<(Cow<'de, str>, Property<'de>)>, D::Error> {
    let properties = foreign::fields(from)?.into_iter().flatten();
    Ok(properties
        .map(|(name, spec)| (name.into(), foreign::view(spec)))
        .collect())
}

fn keywords(session: Option<&vis_contract::package::Session>, taken: &mut Names) -> Names {
    taken.extend(["mcp", SHELL].map(str::to_owned));
    if let Some(session) = session {
        taken.extend(session.reserved_names.iter().flatten().cloned());
        let words: Names = session.keywords.iter().flatten().cloned().collect();
        taken.extend(words.iter().cloned());
        words
    } else {
        Names::new()
    }
}

fn member_keywords(session: Option<&vis_contract::package::Session>, words: &Names) -> Names {
    session
        .and_then(|s| s.member_keywords.as_ref())
        .map_or_else(|| words.clone(), |names| names.iter().cloned().collect())
}

fn identifier(name: &str) -> String {
    name.chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
        .collect()
}

/// A name every runtime can bind as is: a letter first, then letters, digits or `_`.
fn attribute(name: &str) -> bool {
    name.len() <= 64
        && name.as_bytes().first().is_some_and(u8::is_ascii_alphabetic)
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

/// An MCP argument name that can be a parameter as is.
fn parameter(name: &str, words: &Names) -> bool {
    name.len() <= 64
        && name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        && !name.starts_with("__")
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
        && !words.contains(name)
}

/// The namespace of a server: its name, or `mcp_<name>` when that name is taken.
fn server_alias(name: &str, taken: &Names) -> Option<String> {
    let alias = identifier(name);
    let free = |alias: &str| attribute(alias) && !taken.contains(alias);
    if free(&alias) {
        return Some(alias);
    }
    let alias = format!("mcp_{alias}");
    free(&alias).then_some(alias)
}

/// Map each binding name to one MCP tool. An exact name wins; an alias that two
/// tools share binds neither.
fn tool_names<'a, 'b>(rows: &'a [Listed<'b>], words: &Names) -> BTreeMap<String, &'a Listed<'b>> {
    let exact: BTreeMap<&str, &Listed<'_>> = rows.iter().map(|row| (&*row.name, row)).collect();
    let mut candidates = BTreeMap::<String, Vec<&Listed<'_>>>::new();
    for (name, row) in &exact {
        let alias = identifier(name);
        if attribute(&alias) && !words.contains(&alias) {
            candidates.entry(alias).or_default().push(row);
        }
    }
    candidates
        .into_iter()
        .filter_map(|(alias, rows)| {
            let row = match (exact.get(alias.as_str()), rows.as_slice()) {
                (Some(row), _) | (None, [row]) => *row,
                _ => return None,
            };
            Some((alias, row))
        })
        .collect()
}

fn clip(text: &str, chars: usize) -> String {
    let text = text.split_whitespace().collect::<Vec<_>>().join(" ");
    if text.chars().count() <= chars {
        return text;
    }
    let mut out: String = text.chars().take(chars.saturating_sub(3)).collect();
    out.push_str("...");
    out
}

fn type_text(property: &Property<'_>) -> String {
    if !property.values.is_empty() {
        let values: Vec<_> = property
            .values
            .iter()
            .take(8)
            .map(Value::to_string)
            .collect();
        return format!("one of {}", values.join(", "));
    }
    match property.kinds.as_slice() {
        [] => "any".into(),
        [kind] if kind == "array" => {
            let item = property.items.as_ref().map(|items| type_text(items));
            let item = item.filter(|item| item != "any");
            item.map_or_else(|| "array".into(), |item| format!("array of {item}"))
        }
        kinds => kinds.join(" | "),
    }
}

/// The input schema of an MCP prompt: each argument is a string.
fn prompt_input(mut arguments: Vec<Argument<'_>>) -> Input<'_> {
    arguments.retain(|argument| !argument.name.is_empty());
    let required = arguments.iter();
    let required = required.filter(|argument| argument.required == Some(true));
    Input {
        required: required.map(|argument| argument.name.clone()).collect(),
        properties: arguments
            .into_iter()
            .map(|argument| {
                let property = Property {
                    kinds: vec!["string".into()],
                    description: argument.description,
                    ..Property::default()
                };
                (argument.name, property)
            })
            .collect(),
        additional_properties: Some(false),
    }
}

/// The rows of `tools/list` that the model may see.
fn visible(rows: &[Value]) -> Vec<Listed<'_>> {
    rows.iter()
        .filter(|row| mcp::visible_to(row, "model"))
        .map(foreign::view)
        .collect()
}

/// The rows of `prompts/list`, with their arguments as the input schema.
fn prompts(rows: &[Value]) -> Vec<Listed<'_>> {
    rows.iter()
        .map(|row| {
            let mut row: Listed<'_> = foreign::view(row);
            row.input_schema = prompt_input(std::mem::take(&mut row.arguments));
            row
        })
        .collect()
}

/// Build one binding from an MCP tool or prompt row.
fn binding(alias: &str, row: &Listed<'_>, kind: McpKind, words: &Names) -> McpTool {
    let name = &row.name;
    let schema = &row.input_schema;
    let mut first = Vec::new();
    let mut later = Vec::new();
    let mut fields = Vec::new();
    let mut open = schema.additional_properties != Some(false);
    for (field, property) in &schema.properties {
        let need = schema.required.contains(field);
        let note = clip(&property.description, FIELD_CHARS);
        let kind = type_text(property);
        let flag = if need { ", required" } else { "" };
        let line = if note.is_empty() {
            format!("- {field} ({kind}{flag})")
        } else {
            format!("- {field} ({kind}{flag}): {note}")
        };
        fields.push(line);
        if !parameter(field, words) {
            open = true;
        } else if need {
            first.push(ToolParameter::new(&**field, true));
        } else {
            later.push(ToolParameter {
                kind: ToolParameterKind::KeywordOnly,
                ..ToolParameter::new(&**field, false)
            });
        }
    }
    let rest = if open {
        ["extra", "extra_args", "more_args"]
            .into_iter()
            .map(str::to_owned)
            .chain(std::iter::once("vis_extra".to_owned()))
            .chain((1..).map(|i| format!("vis_extra_{i}")))
            .find(|name| {
                let is_free = schema.properties.iter().all(|(field, _)| field != name);
                is_free && !words.contains(name)
            })
    } else {
        None
    };
    let mut params = first;
    params.extend(later);
    if let Some(rest) = &rest {
        params.push(ToolParameter {
            kind: ToolParameterKind::VarKeyword,
            ..ToolParameter::new(rest, false)
        });
    }
    let description = row.description.as_ref().or(row.title.as_ref());
    let description = description.map_or("", |text| text.trim());
    let title = description.lines().next().unwrap_or_default();
    let what = match kind {
        McpKind::Tool => "tool",
        McpKind::Prompt => "prompt",
    };
    let summary = if title.is_empty() {
        format!("MCP {what} {name}.")
    } else {
        clip(title, SUMMARY_CHARS)
    };
    let mut detail = String::new();
    if description.len() > title.len() || summary.ends_with("...") {
        detail.push_str(description);
        detail.push_str("\n\n");
    }
    if !fields.is_empty() {
        detail.push_str("Parameters:\n");
        detail.push_str(&fields.join("\n"));
        detail.push_str("\n\n");
    }
    if let Some(rest) = &rest {
        detail.push_str(&rest_note(rest));
    }
    detail.push_str(&match kind {
        McpKind::Tool => format!(
            "MCP tool {name} of server {alias}. Returns a map: content, is_error and structured_content."
        ),
        McpKind::Prompt => format!(
            "MCP prompt {name} of server {alias}. Returns a map: description, messages and text, the messages with their roles."
        ),
    });
    McpTool {
        id: String::new(),
        server: String::new(),
        tool: name.clone().into_owned(),
        kind,
        params,
        summary,
        detail,
        rest,
    }
}

/// One page of a list. It has only the rows of the method that asked.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Rows {
    #[serde(deserialize_with = "values")]
    tools: Vec<Value>,
    #[serde(deserialize_with = "values")]
    prompts: Vec<Value>,
}

/// Read one MCP list without a cached catalog: empty on refusal.
async fn listed(
    registry: &Registry,
    owners: &[SettingOwner],
    name: &str,
    method: McpMethod,
) -> Rows {
    let page = registry.call(owners, name, method.wire(), json!(Page::default()), false);
    page.await.map(foreign::view).unwrap_or_default()
}

/// Bind every MCP tool the model may see, as `server.tool`, and every prompt,
/// as `server.prompts.name`. Names in `taken` stay with their owners: the
/// server then binds as `mcp_<server>`. The bindings take at most `room` bytes.
pub(in crate::host) async fn tool_bindings(
    registry: &Registry,
    owners: &[SettingOwner],
    mut taken: Names,
    session: Option<&vis_contract::package::Session>,
    room: usize,
) -> Bound {
    let servers: Vec<_> = registry
        .effective(owners)
        .await
        .unwrap_or_default()
        .into_iter()
        .filter(|(_, (_, def))| registry.enabled(owners, def))
        .collect();
    let catalogs = join_all(
        servers
            .iter()
            .map(|(name, (source, def))| {
                Box::pin(async move {
                    if let Some(conn) = registry.cached_catalog(owners, source, def) {
                        let catalog = conn.catalog();
                        return (catalog.tools.clone(), catalog.prompts.clone());
                    }
                    let lists = async {
                        let tools = listed(registry, owners, name, McpMethod::ListTools).await;
                        let prompts = listed(registry, owners, name, McpMethod::ListPrompts).await;
                        (tools.tools, prompts.prompts)
                    };
                    tokio::time::timeout(DISCOVERY, lists)
                        .await
                        .unwrap_or_default()
                }) as BoxFuture<'_, (Vec<Value>, Vec<Value>)>
            })
            .collect(),
    )
    .await;
    let words = keywords(session, &mut taken);
    let members = member_keywords(session, &words);
    let mut bound = Vec::new();
    for ((server, _), (tools, prompts)) in servers.iter().zip(catalogs) {
        let Some(alias) = server_alias(server, &taken) else {
            continue;
        };
        taken.insert(alias.clone());
        let (tools, prompts) = (visible(&tools), self::prompts(&prompts));
        let prompts = tool_names(&prompts, &members);
        let mut out = Vec::new();
        let mut bind = |name: &str, row: &Listed<'_>, kind: McpKind| {
            let mut bound = binding(&alias, row, kind, &words);
            bound.id = format!("{alias}.{name}");
            if bound.id.len() <= 128 {
                bound.server.clone_from(server);
                out.push(bound);
            }
        };
        for (name, row) in tool_names(&tools, &members) {
            // `server.prompts` is the namespace of the prompts.
            if name != "prompts" || prompts.is_empty() {
                bind(&name, row, McpKind::Tool);
            }
        }
        for (name, row) in prompts {
            bind(&format!("prompts.{name}"), row, McpKind::Prompt);
        }
        bound.push(Server {
            name: server.clone(),
            alias,
            tools: out,
        });
    }
    fit(bound, room)
}

pub(super) async fn join_all<'a, T>(mut work: Vec<BoxFuture<'a, T>>) -> Vec<T> {
    let mut done: Vec<Option<T>> = work.iter().map(|_| None).collect();
    std::future::poll_fn(|cx| {
        let mut pending = false;
        for (future, slot) in work.iter_mut().zip(done.iter_mut()) {
            if slot.is_none() {
                match future.as_mut().poll(cx) {
                    Poll::Ready(value) => *slot = Some(value),
                    Poll::Pending => pending = true,
                }
            }
        }
        if pending {
            Poll::Pending
        } else {
            Poll::Ready(())
        }
    })
    .await;
    done.into_iter().flatten().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tools_bind_under_their_server_with_exact_names_first() {
        let mut taken = BTreeSet::from(["council".to_owned()]);
        let words = keywords(
            crate::host::runtime::interpreter::LANGUAGE.session.as_ref(),
            &mut taken,
        );
        let rows = ["alias-one", "alias+one", "exact-name", "exact_name", "Class", "class"]
            .map(|name| json!({"name":name,"inputSchema":{"properties":{"id":{"type":"string"}},"required":["id"]}}));
        let rows = visible(&rows);
        let names: Vec<_> = tool_names(&rows, &words).into_keys().collect();
        assert_eq!(names, ["Class", "exact_name"]);
        for (server, expected) in [
            ("list", Some("mcp_list")),
            ("council", Some("mcp_council")),
            ("imcp", Some("imcp")),
            ("ordinary-server", Some("ordinary_server")),
            ("1password", Some("mcp_1password")),
        ] {
            assert_eq!(
                server_alias(server, &taken).as_deref(),
                expected,
                "{server}"
            );
        }
    }

    #[test]
    fn only_the_selected_language_reserves_names() {
        let mut taken = Names::new();
        let mut session = crate::host::runtime::interpreter::LANGUAGE
            .session
            .clone()
            .unwrap();
        let words = keywords(Some(&session), &mut taken);
        for name in [
            "print",
            "list",
            "aiter",
            "anext",
            "TimeoutError",
            "ctx",
            "gather",
            "mcp",
            SHELL,
        ] {
            assert_eq!(server_alias(name, &taken), Some(format!("mcp_{name}")));
        }
        assert!(parameter("list", &words));
        assert!(!parameter("class", &words));

        session.reserved_names = Some(vec!["toy".into()]);
        session.keywords = Some(vec!["stop".into()]);
        let mut taken = Names::new();
        let words = keywords(Some(&session), &mut taken);
        assert_eq!(server_alias("list", &taken).as_deref(), Some("list"));
        assert_eq!(server_alias("toy", &taken).as_deref(), Some("mcp_toy"));
        assert!(!parameter("stop", &words));
        let rows = [json!({"name":"stop"})];
        let rows = visible(&rows);
        assert!(tool_names(&rows, &words).is_empty());
        let mut descriptor = serde_json::to_value(&session).unwrap();
        descriptor["member_keywords"] = json!([]);
        let session = serde_json::from_value(descriptor).unwrap();
        let members = member_keywords(Some(&session), &words);
        assert!(tool_names(&rows, &members).contains_key("stop"));
        assert!(!parameter("stop", &words));
    }

    #[test]
    fn schemas_allow_extra_arguments_unless_closed() {
        let mut row = json!({"name":"find","inputSchema":{"type":"object"}});
        let bind = |row: &Value| {
            let row = foreign::view(row);
            binding("toy", &row, McpKind::Tool, &Names::new())
        };
        assert_eq!(bind(&row).rest.as_deref(), Some("extra"));
        row["inputSchema"]["additionalProperties"] = json!(false);
        assert!(bind(&row).rest.is_none());
    }

    #[test]
    fn schema_fields_become_parameters_and_odd_names_stay_open() {
        let row = json!({
            "name": "messages_fetch",
            "description": "Fetch messages.\nMore text.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "chat": {"type": "string", "description": "Chat id"},
                    "limit": {"type": "integer"},
                    "from": {"type": "string"},
                    "page.size": {"type": "integer"}
                },
                "required": ["chat"]
            }
        });
        let tool = binding(
            "imcp",
            &visible(&[row])[0],
            McpKind::Tool,
            &Names::from(["from".into()]),
        );
        assert_eq!(tool.summary, "Fetch messages.");
        assert_eq!(
            json!(tool.params),
            json!([
                {"name":"chat","kind":"positional_or_keyword","required":true},
                {"name":"limit","kind":"keyword_only","required":false},
                {"name":"extra","kind":"var_keyword","required":false},
            ])
        );
        assert_eq!(tool.rest.as_deref(), Some("extra"));
        assert_eq!(tool.kind, McpKind::Tool);
        assert!(tool.detail.contains("- chat (string, required): Chat id"));
        assert!(tool.detail.contains("More text."));
    }

    #[test]
    fn prompt_arguments_become_string_parameters() {
        let row = json!({
            "name": "review",
            "description": "Review code.",
            "arguments": [
                {"name": "code", "description": "The code", "required": true},
                {"name": "style"}
            ]
        });
        let rows = [row];
        let prompt = binding("linear", &prompts(&rows)[0], McpKind::Prompt, &Names::new());
        assert_eq!(
            json!(prompt.params),
            json!([
                {"name":"code","kind":"positional_or_keyword","required":true},
                {"name":"style","kind":"keyword_only","required":false},
            ])
        );
        assert!(
            prompt
                .detail
                .contains("- code (string, required): The code")
        );
        assert!(
            prompt
                .detail
                .contains("MCP prompt review of server linear.")
        );
    }
}
