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
    Ok(vec![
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
        "// Generated by vis-gen.\nimport type { BrowserEngine, JsonValue, SessionToolRequest } from './wire.generated.ts';\nimport { read } from './tool-results.ts';\n\nexport function sessionTools(send: (body: SessionToolRequest) => Promise<JsonValue>) {\n  const call = (name: string, args: JsonValue[] = [], kwargs: SessionToolRequest['kwargs'] = {}) => send({name, args, kwargs});\n  return {\n    call,\n    get: (name: string) => (args: JsonValue[] = [], kwargs: SessionToolRequest['kwargs'] = {}) => call(name, args, kwargs),\n",
    );
    tree.emit(&mut ts, "    ");
    ts.push_str("  };\n}\n");
    (rust, ts)
}
