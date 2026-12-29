//! `vis-agent mcp serve`: Vis as an MCP server on stdio, like `claude mcp serve`.
//!
//! Each input line is one JSON-RPC 2.0 message and each answer is one output line.
//! The one tool runs code in a Vis session for the current folder. The first call
//! creates the session and later calls use it again. The gateway runs each block
//! (`POST /v1/sessions/:sid/run`), and no model is called. Logs go to stderr.
//! One resource tells the client to read again: Council pings.

use super::super::{Endpoint, NewSession, Refusal, Reply, attached, read, set, wire};
use crate::argument;
use hyper::Method;
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    io::{self, BufRead, Write},
    time::Duration,
};
use vis_cli::{Arguments, Globals, Name, Output};
use vis_contract::{
    council::{CouncilEntry, CouncilEntryPage},
    foreign,
    nullable::Nullable,
    runtime::RuntimeList,
    sessions::{SessionBlock, SessionCreated},
};
use vis_gateway_core::mcp::rpc::{self, Answer, Empty, Fault};
use vis_mcp::McpMethod;

/// The MCP revisions that this server speaks, newest first.
const VERSIONS: [&str; 4] = ["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"];
/// The longest block time (35 minutes) and one minute for the gateway.
const BLOCK: Duration = Duration::from_secs(36 * 60);
/// The first session of a project loads its extensions.
const COLD: Duration = Duration::from_secs(120);

/// The tool of the selected runtime: its name and the text for the client.
struct Tool {
    runtime: String,
    name: String,
    description: String,
}

struct Server<'a> {
    globals: &'a Globals,
    args: &'a Arguments,
    endpoint: Option<std::sync::Arc<Endpoint>>,
    subscriptions: std::collections::BTreeMap<&'static str, Subscription>,
    tool: Option<Tool>,
    root: String,
    sid: Option<String>,
    /// The Council entry cursor of the last `vis://council/changes` read.
    council_after: Option<u64>,
}

const COUNCIL: &str = "vis://council/changes";

/// Council entries after the cursor that ping `sid`, and the cursor after the last entry.
fn pings(endpoint: &Endpoint, sid: &str, mut after: u64) -> io::Result<(Vec<CouncilEntry>, u64)> {
    let mut found = Vec::new();
    loop {
        let path = format!("/v1/sessions/{sid}/council/entries?after={after}&limit=50");
        let CouncilEntryPage {
            entries,
            after: next,
            has_more,
        } = endpoint.get(&path)?;
        found.extend(entries.into_iter().filter(|entry| has_ping(entry, sid)));
        if !has_more || next <= after {
            return Ok((found, next));
        }
        after = next;
    }
}

fn has_ping(entry: &CouncilEntry, sid: &str) -> bool {
    entry.ping.iter().any(|id| id == sid)
}

/// A message of the MCP client. A field of another type counts as absent.
#[derive(Deserialize)]
struct Message<'a> {
    #[serde(borrow, default, deserialize_with = "foreign::text")]
    jsonrpc: Cow<'a, str>,
    /// Absent for a notification.
    #[serde(default)]
    id: Nullable<Value>,
    #[serde(borrow, default, deserialize_with = "foreign::word")]
    method: Option<Cow<'a, str>>,
    #[serde(borrow, default, deserialize_with = "foreign::object")]
    params: Params<'a>,
    /// Only a response of the client has it.
    #[serde(default)]
    result: Nullable<IgnoredAny>,
}

/// The parameters that this server reads.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Params<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    protocol_version: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    uri: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    arguments: Code<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Code<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    code: Option<Cow<'a, str>>,
}

struct Subscription {
    stop: std::sync::mpsc::Sender<()>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl Subscription {
    /// Polls once a second. `changed` answers whether `uri` has news for the client.
    fn start(
        uri: &'static str,
        mut changed: impl FnMut() -> bool + Send + 'static,
    ) -> io::Result<Self> {
        let (stop, receiver) = std::sync::mpsc::channel();
        let thread = std::thread::Builder::new()
            .name("mcp-resource".into())
            .spawn(move || Self::watch(uri, &mut changed, &receiver))?;
        Ok(Self {
            stop,
            thread: Some(thread),
        })
    }

    fn watch(
        uri: &str,
        changed: &mut dyn FnMut() -> bool,
        receiver: &std::sync::mpsc::Receiver<()>,
    ) {
        let params = json!(Updated { uri });
        let notice = rpc::notification(McpMethod::ResourceUpdated.wire(), params);
        while let Err(std::sync::mpsc::RecvTimeoutError::Timeout) =
            receiver.recv_timeout(Duration::from_secs(1))
        {
            if !changed() {
                continue;
            }
            let mut out = io::stdout().lock();
            if writeln!(out, "{notice}")
                .and_then(|()| out.flush())
                .is_err()
            {
                break;
            }
        }
    }
}

impl Drop for Subscription {
    fn drop(&mut self) {
        let _ = self.stop.send(());
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

#[derive(Serialize)]
struct Updated<'a> {
    uri: &'a str,
}

/// Vis could not do the work.
fn internal(error: &io::Error) -> Fault {
    Fault::new(-32603, error.to_string())
}

/// The result of one method.
#[derive(Serialize)]
#[serde(untagged)]
enum Outcome {
    Done(Empty),
    Initialized(Initialized),
    Resources(Resources),
    Templates(Templates),
    Contents(Contents),
    Tools(Tools),
    Called(Called),
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Initialized {
    protocol_version: &'static str,
    capabilities: Capabilities,
    server_info: ServerInfo,
}

#[derive(Serialize)]
struct Capabilities {
    tools: Empty,
    resources: ResourceEvents,
}

/// The client can ask for a notice when a resource changes.
#[derive(Serialize)]
struct ResourceEvents {
    subscribe: bool,
}

#[derive(Serialize)]
struct ServerInfo {
    name: &'static str,
    version: &'static str,
}

#[derive(Serialize)]
struct Resources {
    resources: [Resource; 1],
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Resource {
    uri: &'static str,
    name: &'static str,
    description: &'static str,
    mime_type: &'static str,
}

/// This server has no templates.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Templates {
    resource_templates: Vec<Empty>,
}

#[derive(Serialize)]
struct Contents {
    contents: [Content; 1],
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Content {
    uri: &'static str,
    mime_type: &'static str,
    text: String,
}

/// The text of the Council resource.
#[derive(Serialize)]
struct Pings {
    session_id: String,
    after: u64,
    pings: Vec<CouncilEntry>,
}

#[derive(Serialize)]
struct Tools {
    tools: [ToolRow; 1],
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolRow {
    name: String,
    description: String,
    input_schema: CodeSchema,
}

/// The JSON Schema of an object with the text `code`.
#[derive(Serialize)]
struct CodeSchema {
    r#type: &'static str,
    properties: CodeProperties,
    required: [&'static str; 1],
}

#[derive(Serialize)]
struct CodeProperties {
    code: TextSchema,
}

#[derive(Serialize)]
struct TextSchema {
    r#type: &'static str,
}

const CODE: CodeSchema = CodeSchema {
    r#type: "object",
    properties: CodeProperties {
        code: TextSchema { r#type: "string" },
    },
    required: ["code"],
};

/// The end of a tool call.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Called {
    content: [Text; 1],
    is_error: bool,
}

#[derive(Serialize)]
struct Text {
    r#type: &'static str,
    text: String,
}

impl Called {
    fn new(text: String, is_error: bool) -> Self {
        Self {
            content: [Text {
                r#type: "text",
                text,
            }],
            is_error,
        }
    }
}

/// The body of a run of a block.
#[derive(Serialize)]
struct Block<'a> {
    code: &'a str,
}

fn failure(reply: &Reply) -> String {
    serde_json::from_slice(&reply.body).map_or_else(
        |_| format!("the gateway answered HTTP {}", reply.status.as_u16()),
        |Refusal { error }| error.message,
    )
}

impl Drop for Server<'_> {
    fn drop(&mut self) {
        self.subscriptions.clear();
        if let Some(endpoint) = &self.endpoint
            && let Some(id) = &endpoint.lease
        {
            endpoint.release(id);
        }
    }
}

impl Server<'_> {
    fn endpoint(&mut self) -> io::Result<&Endpoint> {
        if self.endpoint.is_none() {
            let mut endpoint = attached(self.globals, self.args)?;
            // A managed gateway must stay up between tool calls. Only a local
            // gateway can check our PID while stdin is idle.
            if endpoint.local_pid.is_some() {
                endpoint.lease = Some(endpoint.register()?);
            }
            self.endpoint = Some(std::sync::Arc::new(endpoint));
        }
        self.endpoint
            .as_deref()
            .ok_or_else(|| io::Error::other("no gateway"))
    }

    fn post(&mut self, path: &str, body: &impl Serialize, timeout: Duration) -> io::Result<Reply> {
        self.endpoint()?.exchange(
            Method::POST,
            path,
            Some(("application/json", wire(body))),
            timeout,
            8_000_000,
            "application/json",
        )
    }

    fn tool(&mut self) -> io::Result<&Tool> {
        if self.tool.is_none() {
            let (id, _) = set::selected(self.globals, self.args)?;
            let RuntimeList { runtimes } = self.endpoint()?.get("/v1/runtimes")?;
            let runtime = runtimes
                .into_iter()
                .find(|runtime| runtime.id == id)
                .ok_or_else(|| argument(&format!("Unknown session runtime: \"{id}\"")))?;
            let display = runtime.display_name;
            self.tool = Some(Tool {
                description: format!(
                    "Run code in the {display} session of this folder. The session keeps its variables for the next call."
                ),
                runtime: id,
                name: runtime.tool_name,
            });
        }
        self.tool
            .as_ref()
            .ok_or_else(|| io::Error::other("no tool"))
    }

    fn session(&mut self) -> io::Result<String> {
        if let Some(sid) = &self.sid {
            return Ok(sid.clone());
        }
        let runtime = self.tool()?.runtime.clone();
        let root = self.root.clone();
        let body = NewSession {
            title: Some("MCP client"),
            root: &root,
            runtime_id: Some(&runtime),
            ..NewSession::default()
        };
        let reply = self.post("/v1/sessions", &body, COLD)?;
        if !reply.status.is_success() {
            return Err(io::Error::other(format!(
                "Vis could not create a session: {}",
                failure(&reply)
            )));
        }
        let SessionCreated { id: sid, .. } = read(&reply.body)?;
        self.sid = Some(sid.clone());
        Ok(sid)
    }

    /// Run `code`. A session that the gateway does not know any more is made again.
    fn execute(&mut self, code: &str) -> io::Result<Called> {
        let body = Block { code };
        let path = format!("/v1/sessions/{}/run", self.session()?);
        let mut reply = self.post(&path, &body, BLOCK)?;
        if reply.status == hyper::StatusCode::NOT_FOUND {
            self.sid = None;
            let path = format!("/v1/sessions/{}/run", self.session()?);
            reply = self.post(&path, &body, BLOCK)?;
        }
        if reply.status != hyper::StatusCode::OK {
            return Ok(Called::new(failure(&reply), true));
        }
        let SessionBlock { result, is_error } = read(&reply.body)?;
        Ok(Called::new(result, is_error))
    }

    fn call(&mut self, params: &Params<'_>) -> Result<Called, Fault> {
        let wanted = params.name.as_ref();
        let name = self.tool().map_err(|error| internal(&error))?.name.clone();
        if wanted != name {
            return Err(Fault::new(-32602, format!("Unknown tool: {wanted}")));
        }
        let Some(code) = &params.arguments.code else {
            return Err(Fault::new(-32602, "The argument code must be a string"));
        };
        Ok(self
            .execute(code)
            .unwrap_or_else(|error| Called::new(error.to_string(), true)))
    }

    fn shared_endpoint(&mut self) -> io::Result<std::sync::Arc<Endpoint>> {
        self.endpoint()?;
        self.endpoint
            .clone()
            .ok_or_else(|| io::Error::other("no gateway"))
    }

    fn resource(&mut self, uri: &'static str, method: McpMethod) -> io::Result<Outcome> {
        if method == McpMethod::Unsubscribe {
            self.subscriptions.remove(uri);
            return Ok(Outcome::Done(Empty {}));
        }
        let is_read = method == McpMethod::ReadResource;
        let (news, changed) = self.council(is_read)?;
        if is_read {
            return Ok(Outcome::Contents(Contents {
                contents: [Content {
                    uri,
                    mime_type: "application/json",
                    text: vis_codec::json::to_string(&news)?,
                }],
            }));
        }
        if !self.subscriptions.contains_key(uri) {
            self.subscriptions
                .insert(uri, Subscription::start(uri, changed)?);
        }
        Ok(Outcome::Done(Empty {}))
    }

    /// The pings to this session since the last read, and a poll that sees a new ping.
    /// The first contact starts at the newest entry, so old pings stay out.
    fn council(&mut self, read: bool) -> io::Result<(Pings, Box<dyn FnMut() -> bool + Send>)> {
        let sid = self.session()?;
        let endpoint = self.shared_endpoint()?;
        let start = match self.council_after {
            Some(after) => after,
            None => pings(&endpoint, &sid, 0)?.1,
        };
        let (found, after) = if read {
            pings(&endpoint, &sid, start)?
        } else {
            (Vec::new(), start)
        };
        self.council_after = Some(after);
        let news = Pings {
            session_id: sid.clone(),
            after,
            pings: found,
        };
        let mut cursor = after;
        let changed = move || match pings(&endpoint, &sid, cursor) {
            Ok((found, next)) => {
                cursor = next;
                !found.is_empty()
            }
            Err(_) => false,
        };
        Ok((news, Box::new(changed)))
    }

    fn handle(&mut self, method: &str, params: &Params<'_>) -> Result<Outcome, Fault> {
        match McpMethod::from_wire(method) {
            Some(McpMethod::Initialize) => {
                let version = VERSIONS
                    .into_iter()
                    .find(|v| *v == params.protocol_version)
                    .unwrap_or(VERSIONS[0]);
                Ok(Outcome::Initialized(Initialized {
                    protocol_version: version,
                    capabilities: Capabilities {
                        tools: Empty {},
                        resources: ResourceEvents { subscribe: true },
                    },
                    server_info: ServerInfo {
                        name: "vis",
                        version: crate::release_version(),
                    },
                }))
            }
            Some(McpMethod::Ping) => Ok(Outcome::Done(Empty {})),
            Some(McpMethod::ListResources) => Ok(Outcome::Resources(Resources {
                resources: [Resource {
                    uri: COUNCIL,
                    name: "Council pings",
                    description: "Council entries that ping this session since the last read. Answer with council.publish(reply_to=entry_id) in the tool.",
                    mime_type: "application/json",
                }],
            })),
            Some(McpMethod::ListTemplates) => Ok(Outcome::Templates(Templates {
                resource_templates: Vec::new(),
            })),
            Some(
                method @ (McpMethod::ReadResource | McpMethod::Subscribe | McpMethod::Unsubscribe),
            ) => {
                if params.uri == COUNCIL {
                    self.resource(COUNCIL, method)
                        .map_err(|error| internal(&error))
                } else {
                    Err(Fault::new(-32002, "Unknown resource"))
                }
            }
            Some(McpMethod::ListTools) => self
                .tool()
                .map(|tool| {
                    let row = ToolRow {
                        name: tool.name.clone(),
                        description: tool.description.clone(),
                        input_schema: CODE,
                    };
                    Outcome::Tools(Tools { tools: [row] })
                })
                .map_err(|error| internal(&error)),
            Some(McpMethod::CallTool) => self.call(params).map(Outcome::Called),
            _ => Err(Fault::unknown_method(method)),
        }
    }

    /// The answer to one input line, or `None` when no answer is due.
    fn answer(&mut self, line: &str) -> Option<Answer<Outcome>> {
        let refused = |id, code, text| Some(Answer::new(id, Err(Fault::new(code, text))));
        let invalid = |id| refused(id, -32600, "Invalid Request");
        let message: Message<'_> = match serde_json::from_str(line) {
            Ok(message) => message,
            Err(error) if error.is_data() => return invalid(Value::Null),
            Err(_) => return refused(Value::Null, -32700, "Parse error"),
        };
        let id = message.id.given().map(Option::unwrap_or_default);
        let Some(method) = message.method.filter(|_| message.jsonrpc == "2.0") else {
            // A response from the client needs no answer.
            return message
                .result
                .is_absent()
                .then(|| invalid(id.unwrap_or_default()))
                .flatten();
        };
        let result = self.handle(&method, &message.params);
        Some(Answer::new(id?, result))
    }
}

/// The words after `mcp serve`: `-d`, `--debug`, `--verbose` and `--db PATH`.
fn options(words: &[String]) -> io::Result<(bool, Arguments)> {
    let mut debug = false;
    let mut resolved = Arguments::default();
    let mut extra = Vec::new();
    let mut words = words.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "-d" | "--debug" | "--verbose" => debug = true,
            "--db" => {
                let db = words
                    .next()
                    .ok_or_else(|| argument("Option '--db' needs a value."))?;
                resolved.give(Name::Db, Some(db.clone()));
            }
            other => extra.push(other),
        }
    }
    if !extra.is_empty() {
        return Err(argument(&format!(
            "Unexpected arguments: {}",
            extra.join(" ")
        )));
    }
    Ok((debug, resolved))
}

pub(in crate::client) fn run(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let (debug, resolved) = options(&args.raw)?;
    let root = std::env::current_dir()?
        .canonicalize()?
        .to_str()
        .ok_or_else(|| argument("Use a UTF-8 path."))?
        .to_owned();
    let mut server = Server {
        globals,
        args: &resolved,
        endpoint: None,
        subscriptions: std::collections::BTreeMap::new(),
        tool: None,
        root,
        sid: None,
        council_after: None,
    };
    let log = |text: &str| {
        if debug {
            let _ = writeln!(io::stderr(), "[vis mcp serve] {text}");
        }
    };
    for line in io::stdin().lock().lines() {
        let line = line?;
        if line.trim().is_empty() {
            continue;
        }
        log(&format!("<- {line}"));
        if let Some(reply) = server.answer(&line) {
            let text = vis_codec::json::to_string(&reply)?;
            log(&format!("-> {text}"));
            let mut out = io::stdout().lock();
            writeln!(out, "{text}")?;
            out.flush()?;
        }
    }
    Ok(Output::default())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn server<'a>(globals: &'a Globals, args: &'a Arguments) -> Server<'a> {
        Server {
            globals,
            args,
            endpoint: None,
            subscriptions: std::collections::BTreeMap::new(),
            tool: None,
            root: "/".into(),
            sid: None,
            council_after: None,
        }
    }

    #[test]
    fn protocol_messages_follow_vis() {
        let (globals, args) = (Globals::default(), Arguments::default());
        let mut server = server(&globals, &args);
        let mut answer = |line: &str| server.answer(line).map(|answer| json!(answer));
        assert_eq!(
            answer("{"),
            Some(
                json!({"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"Parse error"}})
            )
        );
        assert_eq!(
            answer(r#"{"id":4}"#),
            Some(
                json!({"jsonrpc":"2.0","id":4,"error":{"code":-32600,"message":"Invalid Request"}})
            )
        );
        assert_eq!(answer(r#"{"jsonrpc":"2.0","id":5,"result":{}}"#), None);
        let init = answer(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26"}}"#)
            .unwrap();
        assert_eq!(init["result"]["protocolVersion"], "2025-03-26");
        assert_eq!(
            init["result"]["capabilities"],
            json!({"tools":{},"resources":{"subscribe":true}})
        );
        assert_eq!(init["result"]["serverInfo"]["name"], "vis");
        let newest = answer(
            r#"{"jsonrpc":"2.0","id":2,"method":"initialize","params":{"protocolVersion":"1999"}}"#,
        )
        .unwrap();
        assert_eq!(newest["result"]["protocolVersion"], "2025-11-25");
        assert_eq!(
            answer(r#"{"jsonrpc":"2.0","id":3,"method":"ping"}"#),
            Some(json!({"jsonrpc":"2.0","id":3,"result":{}}))
        );
        let list = answer(r#"{"jsonrpc":"2.0","id":6,"method":"resources/list"}"#).unwrap();
        let resources = list["result"]["resources"].as_array().unwrap();
        assert_eq!(resources.len(), 1);
        assert_eq!(resources[0]["uri"], "vis://council/changes");
        assert_eq!(
            answer(r#"{"jsonrpc":"2.0","id":7,"method":"resources/subscribe","params":{"uri":"vis://another"}}"#).unwrap()["error"]["code"],
            -32002
        );
        assert_eq!(
            answer(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#),
            None
        );
    }

    #[test]
    fn council_resource_keeps_only_pings_to_this_session() {
        let entry = |ping: &[&str]| -> CouncilEntry {
            serde_json::from_value(json!({
                "entry_id":1,"thread_id":1,"space_id":"s","content":"","author_session_id":"x",
                "created_at":1,"source":"sdk","ping":ping,
            }))
            .unwrap()
        };
        assert!(has_ping(&entry(&["b", "a"]), "a"));
        assert!(!has_ping(&entry(&[]), "a"));
    }

    #[test]
    fn serve_takes_only_its_flags() {
        assert!(options(&["-d".into()]).unwrap().0);
        assert_eq!(
            options(&["x".into()]).err().map(|e| e.to_string()),
            Some("Unexpected arguments: x".into())
        );
    }
}
