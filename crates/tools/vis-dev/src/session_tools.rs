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
    params: Vec<Param>,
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

pub(super) fn generate(root: &Path) -> io::Result<Vec<(PathBuf, Vec<u8>)>> {
    let catalog: Catalog =
        serde_json::from_value(vis_dev::openapi::read_schema(root, "session-services"))?;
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
            writeln!(rust,"    Declaration {{ service: Service::{service}, name: {title}, parameters: &[{params}], summary: {doc} }},").unwrap();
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
    let mut ts = String::from(
        "// Generated by vis-gen.\nimport type { BrowserEngine, JsonValue, SessionToolRequest } from './wire.generated.ts';\nimport { read } from './tool-results.ts';\n\nexport function sessionTools(send: (body: SessionToolRequest) => Promise<JsonValue>) {\n  const call = (name: string, args: JsonValue[] = [], kwargs: SessionToolRequest['kwargs'] = {}) => send({name, args, kwargs});\n  return {\n    call,\n",
    );
    tree.emit(&mut ts, "    ");
    ts.push_str("  };\n}\n");
    (rust, ts)
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Client {
    required: Vec<String>,
    optional: Vec<String>,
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

(defn create-client [{{:keys [{keys}]}}]
  (when (and (some? session) (not (and (string? session) (re-matches #"[A-Za-z0-9_-]+" session))))
    (throw (ex-info "Invalid session" {{}})))
  {{:session session
   :gateway (vis/gateway url {{:headers (cond-> {{"x-vis-protocol" "{protocol}"
                                                "x-vis-min-gateway-protocol" "{minimum}"}}
                                       token (assoc "authorization" (str "Bearer " token)))}})}})
"#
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
    (if (and (= 200 (:status reply)) (= "success" (get data "status")))
      (get data "result")
      (throw (ex-info (or (get-in data ["error" "message"]) "Tool call failed")
                      {:status (:status reply) :tool name})))))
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
        Some(Kind::Number) => "int | float",
        Some(Kind::String) => "str",
        Some(Kind::Terms) => "str | list[str]",
        Some(Kind::Engine) => "Literal[\"webkit\", \"chrome\", \"firefox\"]",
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

from typing import Literal, NotRequired, TypedDict, Unpack

from blockether.vis._tool_transport import AsyncTransport, Transport
from blockether.vis._wire import JSONValue
"#,
    );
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
    }
    out
}

fn argument_type(out: &mut String, tool: &Tool) {
    if tool.params.is_empty() && tool.options.is_empty() {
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
            format!(", **kwargs: Unpack[{}Args]", class_name(&tool.name)),
            "kwargs",
        )
    };
    let signature = format!("    {mode}def {name}(self{params}) -> JSONValue:");
    if signature.len() > 88 {
        writeln!(
            out,
            "    {mode}def {name}(\n        self{params}\n    ) -> JSONValue:"
        )
        .unwrap();
    } else {
        writeln!(out, "{signature}").unwrap();
    }
    writeln!(
        out,
        "        return {wait}self.call(\"{}\", [], {args})",
        tool.name
    )
    .unwrap();
}
