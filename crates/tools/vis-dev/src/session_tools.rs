//! Project session service signatures into the runtime catalog and the gateway SDK.
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write as _,
    io,
    path::{Path, PathBuf},
};

#[derive(Deserialize)]
struct Catalog {
    #[serde(rename = "x-vis-client")]
    client: Client,
    #[serde(rename = "x-vis-session-tools")]
    tools: Vec<Tool>,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Tool {
    name: String,
    service: Option<String>,
    #[serde(default)]
    params: Vec<Param>,
    arguments: Option<String>,
    doc: Option<String>,
    tag: Option<Tag>,
    result: Option<Output>,
    #[serde(default)]
    options: BTreeMap<String, Kind>,
}
#[derive(Deserialize, Clone, Copy)]
#[serde(rename_all = "lowercase")]
enum Tag {
    Mutation,
    Observation,
    External,
}
#[derive(Deserialize, Clone, Copy)]
#[serde(rename_all = "lowercase")]
enum Output {
    Tab,
    Tabs,
    Profiles,
    Posts,
    Empty,
}
#[derive(Deserialize, Clone, Copy)]
#[serde(rename_all = "lowercase")]
enum Kind {
    Terms,
    Pages,
    Boolean,
    Number,
    String,
    Engine,
}
impl Kind {
    fn ts(self) -> &'static str {
        match self {
            Self::Terms => "string | string[]",
            Self::Boolean => "boolean",
            Self::Pages => "number | null",
            Self::Number => "number",
            Self::String => "string",
            Self::Engine => "BrowserEngine",
        }
    }
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Param {
    name: String,
    kind: Mode,
    #[serde(rename = "type")]
    ty: Option<Kind>,
}
#[derive(Deserialize, PartialEq)]
#[serde(rename_all = "lowercase")]
enum Mode {
    Needs,
    May,
    Named,
    Others,
}

fn word(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic())
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
}
fn function(row: &Tool) -> String {
    if let Some(schema) = &row.arguments {
        return format!(
            "(kwargs: SessionServices{}) => call('{}', [], kwargs)",
            class_name(schema),
            row.name
        );
    }
    let mut fields = Vec::new();
    for p in &row.params {
        if p.kind == Mode::Others {
            continue;
        }
        fields.push(format!(
            "{}{}: {}",
            p.name,
            if p.kind == Mode::Needs { "" } else { "?" },
            p.ty.map_or("JsonValue", Kind::ts)
        ));
    }
    for (name, kind) in &row.options {
        fields.push(format!("{name}?: {}", kind.ts()));
    }
    let default = if row.params.iter().any(|p| p.kind == Mode::Needs) {
        ""
    } else {
        " = {}"
    };
    let signature = if fields.is_empty() {
        String::new()
    } else {
        format!("kwargs: {{ {} }}{default}", fields.join("; "))
    };
    let kwargs = if fields.is_empty() { "{}" } else { "kwargs" };
    let decode = match row.result {
        None => "",
        Some(Output::Tab) => ".then(read.tab)",
        Some(Output::Tabs) => ".then(read.tabs)",
        Some(Output::Profiles) => ".then(read.profiles)",
        Some(Output::Posts) => ".then(read.posts)",
        Some(Output::Empty) => ".then(read.empty)",
    };
    format!(
        "({signature}) => call('{}', [], {kwargs}){decode}",
        row.name
    )
}

#[derive(Default)]
struct Tree {
    branches: BTreeMap<String, Tree>,
    leaves: BTreeMap<String, String>,
}
impl Tree {
    fn add(&mut self, path: &str, body: String) {
        if let Some((head, tail)) = path.split_once('.') {
            assert!(word(head) && !self.leaves.contains_key(head));
            self.branches
                .entry(head.into())
                .or_default()
                .add(tail, body);
        } else {
            assert!(
                word(path)
                    && !self.branches.contains_key(path)
                    && self.leaves.insert(path.into(), body).is_none(),
                "Duplicate or invalid session tool {path}"
            );
        }
    }
    fn emit(&self, out: &mut String, pad: &str) {
        for (name, body) in &self.leaves {
            writeln!(out, "{pad}{name}: {body},").unwrap();
        }
        for (name, sub) in &self.branches {
            writeln!(out, "{pad}{name}: {{").unwrap();
            sub.emit(out, &format!("{pad}  "));
            writeln!(out, "{pad}}},").unwrap();
        }
    }
}

/// Keep the positional order of the runtime while reading required keys from the payload.
fn signature(source: &serde_json::Value, schema: &str) -> io::Result<Vec<Param>> {
    #[derive(Deserialize)]
    struct Payload {
        required: BTreeSet<String>,
        properties: BTreeMap<String, serde::de::IgnoredAny>,
    }
    let order = match schema {
        "shell_wait_request" => ["handles", "timeout", "steerable"],
        _ => {
            return Err(io::Error::other(format!(
                "Unknown SDK argument schema {schema}"
            )));
        }
    };
    let shape: Payload = serde_json::from_value(
        source
            .pointer(&format!("/$defs/{schema}"))
            .ok_or_else(|| io::Error::other("Missing argument schema"))?
            .clone(),
    )?;
    if shape.properties.len() != order.len()
        || !order.iter().all(|key| shape.properties.contains_key(*key))
    {
        return Err(io::Error::other(
            "Update the positional argument order for shell_wait_request",
        ));
    }
    Ok(order
        .into_iter()
        .map(|name| Param {
            name: name.into(),
            ty: None,
            kind: if shape.required.contains(name) {
                Mode::Needs
            } else {
                Mode::May
            },
        })
        .collect())
}

pub(super) fn generate(root: &Path) -> io::Result<Vec<(PathBuf, Vec<u8>)>> {
    let catalog = read_catalog(root)?;
    let schema = vis_dev::openapi::read_schema(root, "gateway");
    let expected: BTreeSet<String> = serde_json::from_value(
        schema
            .pointer("/$defs/browser_method/enum")
            .ok_or_else(|| io::Error::other("Missing browser method enum"))?
            .clone(),
    )?;
    let (rust, ts) = render(&catalog, &expected);
    let version = |key| {
        schema
            .pointer(key)
            .and_then(serde_json::Value::as_u64)
            .ok_or_else(|| io::Error::other("Missing gateway protocol"))
    };
    let protocol = version("/$defs/handshake/properties/protocol/const")?;
    let minimum = version("/$defs/handshake/properties/min_gateway/const")?;
    let constructors = format!(
        "# Generated by vis-gen.\nfrom __future__ import annotations\n\nfrom blockether.vis._client import AsyncClient, Client\n{}{}",
        catalog.client.factory(false),
        catalog.client.factory(true)
    );
    Ok(vec![
        (
            root.join(super::shapes::SDK_DIR).join("_client_factory.py"),
            constructors.into_bytes(),
        ),
        (
            root.join("plugins/sdk/client.generated.ts"),
            catalog.client.typescript().into_bytes(),
        ),
        (
            root.join("plugins/sdk/vis/client.clj"),
            catalog
                .client
                .namespace_client(protocol, minimum)
                .into_bytes(),
        ),
        (
            root.join("plugins/sdk/vis/tools.clj"),
            namespace_tools(&catalog).into_bytes(),
        ),
        (
            root.join(super::shapes::SDK_DIR).join("_session_tools.py"),
            typed_tools(&catalog).into_bytes(),
        ),
        (
            root.join("crates/wire/vis-contract/src/session_tools_gen.rs"),
            rust.into_bytes(),
        ),
        (
            root.join("apps/vis-companion/src/lib/session-tools.generated.ts"),
            ts.into_bytes(),
        ),
    ])
}

fn render(catalog: &Catalog, expected: &BTreeSet<String>) -> (String, String) {
    let mut tree = Tree::default();
    let mut rust = String::from(
        "// Generated by vis-gen.\n#[rustfmt::skip]\nconst DECLARATIONS: &[Declaration] = &[\n",
    );
    let mut native = BTreeSet::new();
    let mut browser = String::from(
        "/// Background session tools and their ordered parameters.\n#[rustfmt::skip]\npub const BROWSER_TOOLS: &[(&str, &[&str], crate::extensions::ToolTag)] = &[\n",
    );
    let mut methods = BTreeSet::new();
    for row in &catalog.tools {
        let mut keys = BTreeSet::new();
        for field in row.params.iter().map(|p| &p.name).chain(row.options.keys()) {
            assert!(
                word(field) && keys.insert(field),
                "Invalid argument {field} of {}",
                row.name
            );
        }
        let name = &row.name;
        tree.add(name, function(row));
        if let Some(service) = &row.service {
            assert!(word(service) && native.insert(service) && row.tag.is_none());
            let params = runtime_arguments(row, service);
            let title = match service.as_str() {
                "Shell" => "SHELL".into(),
                "ShellOperation" => "SHELL_OPERATION".into(),
                "ShellWait" => "SHELL_WAIT".into(),
                _ => format!("{name:?}"),
            };
            let doc = match service.as_str() {
                "Visualize" => "include_str!(\"visualize.md\")".into(),
                "Grep" => "GREP_DOC".into(),
                _ => format!("{:?}", row.doc.as_ref().expect("tool doc")),
            };
            writeln!(rust,"    Declaration {{ sdk_name: {name:?}, service: Service::{service}, name: {title}, parameters: &[{params}], summary: {doc} }},").unwrap();
        } else {
            let method = name.strip_prefix("browser.").expect("unknown tool family");
            methods.insert(method.to_owned());
            let tag = match row.tag.expect("browser tag") {
                Tag::Mutation => "Mutation",
                Tag::External => "External",
                Tag::Observation => "Observation",
            };
            if !matches!(method, "start" | "stop") {
                assert!(row.params.iter().all(|p| p.kind == Mode::Needs));
                let params = row.params.iter().map(|p| &p.name).collect::<Vec<_>>();
                writeln!(
                    browser,
                    "    ({name:?}, &{params:?}, crate::extensions::ToolTag::{tag}),"
                )
                .unwrap();
            }
        }
    }
    assert_eq!(expected, &methods, "Browser and SDK tool names differ");
    rust.push_str("];\n");
    rust.push_str(&browser);
    rust.push_str("];\n");
    writeln!(
        rust,
        "pub const FOREGROUND_MS: u64 = {};\npub const SHELL_WAIT_SECONDS: u64 = {};",
        catalog.client.foreground_ms, catalog.client.wait_seconds
    )
    .unwrap();
    let mut ts = String::from(
        "// Generated by vis-gen.\nimport type { BrowserEngine, JsonValue, SessionServicesShellWaitRequest, SessionToolRequest } from './wire.generated.ts';\nimport { read } from './tool-results.ts';\n\nfunction sessionTools(send: (body: SessionToolRequest) => Promise<JsonValue>) {\n  const call = (name: string, args: JsonValue[] = [], kwargs: SessionToolRequest['kwargs'] = {}) => send({name, args, kwargs});\n  return {\n    call,\n",
    );
    tree.emit(&mut ts, "    ");
    ts.push_str("  };\n}\n");
    writeln!(
        ts,
        r#"
export function sessionScope(send: (sid: string, body: SessionToolRequest) => Promise<JsonValue>) {{
  return (sid: string) => {{
    if (typeof sid !== 'string' || !/^{}$/.test(sid)) throw new TypeError('Invalid session');
    return {{ tools: sessionTools(body => send(sid, body)) }};
  }};
}}"#,
        catalog.client.session_pattern
    )
    .unwrap();
    (rust, ts)
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Client {
    required: Vec<String>,
    optional: Vec<String>,
    session_pattern: String,
    foreground_ms: u64,
    #[serde(skip)]
    wait_seconds: u64,
}

impl Client {
    fn names(&self) -> impl Iterator<Item = &String> {
        self.required.iter().chain(&self.optional)
    }
    fn typescript(&self) -> String {
        let fields = self
            .names()
            .map(|name| {
                format!(
                    "  {name}{}: string;",
                    if self.required.contains(name) {
                        ""
                    } else {
                        "?"
                    }
                )
            })
            .collect::<Vec<_>>()
            .join("\n");
        format!(
            "// Generated by vis-gen.\nimport {{ connect }} from './transport.ts';\n\nexport type ClientOptions = {{\n{fields}\n  fetch?: typeof globalThis.fetch;\n}};\n\nexport function createVisClient(options: ClientOptions) {{\n  return connect(options);\n}}\n"
        )
    }
    fn factory(&self, asynchronous: bool) -> String {
        let prefix = if asynchronous { "Async" } else { "" };
        let method = if asynchronous {
            "create_async_client"
        } else {
            "create_client"
        };
        let fields = self
            .names()
            .map(|name| {
                format!(
                    "    {name}: str{},",
                    if self.required.contains(name) {
                        ""
                    } else {
                        " | None = None"
                    }
                )
            })
            .collect::<Vec<_>>()
            .join("\n");
        let args = self
            .names()
            .map(|name| format!("{name}={name}"))
            .collect::<Vec<_>>()
            .join(", ");
        format!(
            "\n\ndef {method}(\n    *,\n{fields}\n) -> {prefix}Client:\n    return {prefix}Client.gateway({args})\n"
        )
    }
    fn namespace_client(&self, protocol: u64, minimum: u64) -> String {
        let keys = self.names().cloned().collect::<Vec<_>>().join(" ");
        format!(
            r#"; Generated by vis-gen.
(ns vis.client
  (:require [vis :as vis]))

(defn create-client [{{:keys [{keys}] :as options}}]
  (when (contains? options :session)
    (throw (ex-info "Select a session after creating the client" {{}})))
  {{:gateway (vis/gateway url {{:headers (cond-> {{"x-vis-protocol" "{protocol}"
                                                "x-vis-min-gateway-protocol" "{minimum}"}}
                                       token (assoc "authorization" (str "Bearer " token)))}})}})

(defn session [client sid]
  (when-not (and (string? sid) (re-matches #"{}" sid))
    (throw (ex-info "Invalid session" {{}})))
  (assoc client :session sid))
"#,
            self.session_pattern
        )
    }
}

fn namespace_tools(catalog: &Catalog) -> String {
    let mut out = String::from(
        r#"; Generated by vis-gen.
(ns vis.tools
  (:require [vis :as vis]))

(defn call [{:keys [gateway session]} name args kwargs]
  (when-not session (throw (ex-info "Missing session" {})))
  (let [path (str "/v1/sessions/" session "/tools")
        reply (vis/gateway-request! gateway :post path
                                    {:body {:name name :args args :kwargs kwargs}})
        data (vis/response-data reply)]
    (let [{:strs [type message is_public]} (get data "error")
          status (:status reply)]
      (cond
        (and (= 200 status) (= "success" (get data "status"))) (get data "result")
        (= 200 status) (throw (ex-info message {:tool name}))
        :else (throw (ex-info (if (and (true? is_public) (string? message)) message "Tool call failed")
                              {:status status :code (or type "http_error") :tool name}))))))
"#,
    );
    let mut names = BTreeSet::new();
    for tool in &catalog.tools {
        let name = tool.name.replace(['.', '_'], "-");
        assert!(names.insert(name.clone()), "Duplicate tool {name}");
        writeln!(out, "\n(defn {name}").unwrap();
        if !tool.params.iter().any(|p| p.kind == Mode::Needs) {
            writeln!(out, "  ([client] ({name} client {{}}))").unwrap();
        }
        writeln!(
            out,
            "  ([client options] (call client {:?} [] options)))",
            tool.name
        )
        .unwrap();
    }
    out
}

fn py_type(kind: Option<Kind>) -> &'static str {
    match kind {
        None => "JSONValue",
        Some(Kind::Boolean) => "bool",
        Some(Kind::Number) => "int",
        Some(Kind::Pages) => "int | None",
        Some(Kind::String) => "str",
        Some(Kind::Terms) => "str | list[str]",
        Some(Kind::Engine) => "BrowserEngine",
    }
}

fn class_name(name: &str) -> String {
    name.split(['.', '_'])
        .map(|word| {
            let mut chars = word.chars();
            chars
                .next()
                .map(|c| c.to_ascii_uppercase().to_string())
                .unwrap_or_default()
                + chars.as_str()
        })
        .collect()
}

fn typed_tools(catalog: &Catalog) -> String {
    let mut out = String::from(
        r#"# Generated by vis-gen.
from __future__ import annotations

import builtins
import re
from dataclasses import dataclass
from typing import NotRequired, TypedDict, Unpack

from blockether.vis import _tool_transport as read
from blockether.vis._tool_transport import AsyncTransport, Transport
from blockether.vis._types_generated import (
    BrowserEngine,
    BrowserPost,
    BrowserTab,
    SessionServicesShellWaitRequest,
)
from blockether.vis._wire import JSONValue
"#,
    );
    writeln!(
        out,
        r#"

def check_session(sid: str) -> None:
    if not isinstance(sid, str) or not re.fullmatch(r"{}", sid):
        raise ValueError("Invalid session")"#,
        catalog.client.session_pattern
    )
    .unwrap();
    let shell = catalog
        .tools
        .iter()
        .find(|row| row.service.as_deref() == Some("ShellWait"))
        .expect("ShellWait")
        .name
        .as_str();
    writeln!(out,"\n\ndef tool_timeout(name: str) -> float:\n    wait = {} if name == {shell:?} else 0\n    return {} / 1000 + wait + 10",catalog.client.wait_seconds,catalog.client.foreground_ms).unwrap();
    let mut groups = BTreeMap::<String, Vec<&Tool>>::new();
    for tool in &catalog.tools {
        let path = tool.name.rsplit_once('.').map_or("", |(parent, _)| parent);
        groups.entry(path.into()).or_default().push(tool);
        argument_type(&mut out, tool);
    }
    for (prefix, mode, wait) in [("", "", ""), ("Async", "async ", "await ")] {
        for (group, tools) in &groups {
            group_type(&mut out, group, tools, &groups, prefix, mode, wait);
        }
        writeln!(
            out,
            "\n\n@dataclass(frozen=True)\nclass {prefix}SessionScope:\n    tools: {prefix}Tools"
        )
        .unwrap();
    }
    out
}

fn argument_type(out: &mut String, tool: &Tool) {
    if tool.arguments.is_some() || tool.params.is_empty() && tool.options.is_empty() {
        return;
    }
    writeln!(out, "\n\nclass {}Args(TypedDict):", class_name(&tool.name)).unwrap();
    for p in &tool.params {
        if p.kind == Mode::Others {
            continue;
        }
        let ty = py_type(p.ty);
        if p.kind == Mode::Needs {
            writeln!(out, "    {}: {ty}", p.name).unwrap();
        } else {
            writeln!(out, "    {}: NotRequired[{ty}]", p.name).unwrap();
        }
    }
    for (name, kind) in &tool.options {
        writeln!(out, "    {name}: NotRequired[{}]", py_type(Some(*kind))).unwrap();
    }
}

fn group_type(
    out: &mut String,
    group: &str,
    tools: &[&Tool],
    groups: &BTreeMap<String, Vec<&Tool>>,
    prefix: &str,
    mode: &str,
    wait: &str,
) {
    writeln!(
        out,
        "\n\nclass {prefix}{}Tools({prefix}Transport):",
        class_name(group)
    )
    .unwrap();
    for child in groups
        .keys()
        .filter(|k| !k.is_empty() && k.rsplit_once('.').map_or("", |(p, _)| p) == group)
    {
        let field = child.rsplit('.').next().unwrap();
        let ty = format!("{prefix}{}Tools", class_name(child));
        writeln!(out,"    @property\n    def {field}(self) -> {ty}:\n        return {ty}(self.routes, self.session)\n").unwrap();
    }
    for (i, tool) in tools.iter().enumerate() {
        if i > 0 {
            out.push('\n');
        }
        tool_method(out, tool, mode, wait);
    }
}

fn tool_method(out: &mut String, tool: &Tool, mode: &str, wait: &str) {
    let name = tool.name.rsplit('.').next().unwrap();
    let (params, args) = if tool.params.is_empty() && tool.options.is_empty() {
        (String::new(), "{}")
    } else {
        (
            format!(
                ", **kwargs: Unpack[{}]",
                tool.arguments.as_ref().map_or_else(
                    || format!("{}Args", class_name(&tool.name)),
                    |schema| format!("SessionServices{}", class_name(schema))
                )
            ),
            "kwargs",
        )
    };
    let (result, decoder) = match tool.result {
        None => ("JSONValue", ""),
        Some(Output::Tabs) => ("builtins.list[BrowserTab]", "tabs"),
        Some(Output::Tab) => ("BrowserTab", "tab"),
        Some(Output::Profiles) => ("builtins.list[str]", "profiles"),
        Some(Output::Empty) => ("None", "empty"),
        Some(Output::Posts) => ("builtins.list[BrowserPost]", "posts"),
    };
    let signature = format!("    {mode}def {name}(self{params}) -> {result}:");
    if signature.len() > 88 {
        writeln!(
            out,
            "    {mode}def {name}(\n        self{params}\n    ) -> {result}:"
        )
        .unwrap();
    } else {
        writeln!(out, "{signature}").unwrap();
    }
    let call = format!("{wait}self.call(\"{}\", [], {args})", tool.name);
    if decoder.is_empty() {
        writeln!(out, "        return {call}").unwrap();
    } else {
        writeln!(out, "        return read.{decoder}({call})").unwrap();
    }
}

fn read_catalog(root: &Path) -> io::Result<Catalog> {
    let source = vis_dev::openapi::read_schema(root, "session-services");
    let mut catalog: Catalog = serde_json::from_value(source.clone())?;
    catalog.client.wait_seconds = source
        .pointer("/$defs/shell_wait_request/properties/timeout/maximum")
        .and_then(serde_json::Value::as_u64)
        .ok_or_else(|| io::Error::other("Missing shell wait upper bound"))?;
    for tool in &mut catalog.tools {
        if let Some(schema) = &tool.arguments {
            tool.params = signature(&source, schema)?;
        }
    }
    Ok(catalog)
}

fn runtime_arguments(row: &Tool, service: &str) -> String {
    let params = row
        .params
        .iter()
        .map(|p| {
            let constructor = match p.kind {
                Mode::Needs => "needs",
                Mode::May => "may",
                Mode::Named => "named",
                Mode::Others => "others",
            };
            format!("{constructor}({:?})", p.name)
        })
        .collect::<Vec<_>>()
        .join(", ");
    match service {
        "Doc" => format!("needs(\"facts\"), {params}, may(\"live\")"),
        "Apropos" => format!("needs(\"facts\"), {params}"),
        _ => params,
    }
}
