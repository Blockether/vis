//! `vis-agent mcp serve`: Vis as an MCP server on stdio, like `claude mcp serve`.
//!
//! Each input line is one JSON-RPC 2.0 message and each answer is one output line.
//! The one tool runs code in a Vis session for the current folder. The first call
//! creates the session and later calls use it again. The gateway runs each block
//! (`POST /v1/sessions/:sid/run`), and no model is called. Logs go to stderr.
//! Two resources tell the client to read again: workspace changes and Council pings.

use super::super::{Endpoint, Refusal, Reply, attached, read, set};
use crate::argument;
use hyper::{Method, body::Bytes};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Value, json};
use std::{
    io::{self, BufRead, Write},
    time::Duration,
};
use vis_cli::{Arguments, Globals, Output};
use vis_contract::{
    council::{CouncilEntry, CouncilEntryPage},
    nullable::Nullable,
    open::or_default,
};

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

const CHANGES: &str = "vis://workspace/changes";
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

/// A refresh hint, not a revision. Ask the language journal for the scoped delta.
#[derive(Clone, Copy, PartialEq, Deserialize, Serialize)]
struct Hint {
    computed_at: Option<u64>,
}

/// A message of the MCP client. A field of another type counts as absent.
#[derive(Deserialize)]
struct Message {
    #[serde(default, deserialize_with = "or_default")]
    jsonrpc: String,
    /// Absent for a notification.
    #[serde(default)]
    id: Nullable<Value>,
    #[serde(default, deserialize_with = "or_default")]
    method: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    params: Params,
    /// Only a response of the client has it.
    #[serde(default)]
    result: Nullable<IgnoredAny>,
}

/// The parameters that this server reads.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Params {
    #[serde(deserialize_with = "or_default")]
    protocol_version: String,
    #[serde(deserialize_with = "or_default")]
    name: String,
    #[serde(deserialize_with = "or_default")]
    uri: String,
    #[serde(deserialize_with = "or_default")]
    arguments: Code,
}

#[derive(Default, Deserialize)]
struct Code {
    code: Option<String>,
}

/// The runtimes of the gateway.
#[derive(Deserialize)]
struct Runtimes {
    runtimes: Vec<Runtime>,
}

#[derive(Deserialize)]
struct Runtime {
    id: String,
    display_name: String,
    tool_name: String,
}

#[derive(Deserialize)]
struct Session {
    id: String,
}

/// The end of a block.
#[derive(Deserialize)]
struct Ran {
    #[serde(default)]
    result: Value,
    #[serde(default)]
    is_error: bool,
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
        let notice = json!({"jsonrpc":"2.0","method":"notifications/resources/updated","params":{"uri":uri}});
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

fn rpc_error(id: &Value, code: i64, message: &str) -> Value {
    json!({"jsonrpc":"2.0","id":id,"error":{"code":code,"message":message}})
}

fn tool_result(text: &str, is_error: bool) -> Value {
    json!({"content":[{"type":"text","text":text}],"isError":is_error})
}

fn failure(reply: &Reply) -> String {
    serde_json::from_slice(&reply.body).map_or_else(
        |_| format!("the gateway answered HTTP {}", reply.status.as_u16()),
        |Refusal { error }| error.message().to_owned(),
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

    fn post(&mut self, path: &str, body: &Value, timeout: Duration) -> io::Result<Reply> {
        let bytes = Bytes::from(body.to_string());
        self.endpoint()?.exchange(
            Method::POST,
            path,
            Some(("application/json", bytes)),
            timeout,
            8_000_000,
            "application/json",
        )
    }

    fn tool(&mut self) -> io::Result<&Tool> {
        if self.tool.is_none() {
            let (id, _) = set::selected(self.globals, self.args)?;
            let Runtimes { runtimes } = self.endpoint()?.get("/v1/runtimes")?;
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
        let body = json!({"root":self.root,"title":"MCP client","runtime_id":runtime});
        let reply = self.post("/v1/sessions", &body, COLD)?;
        if !reply.status.is_success() {
            return Err(io::Error::other(format!(
                "Vis could not create a session: {}",
                failure(&reply)
            )));
        }
        let Session { id: sid } = read(&reply.body)?;
        self.sid = Some(sid.clone());
        Ok(sid)
    }

    /// Run `code`. A session that the gateway does not know any more is made again.
    fn execute(&mut self, code: &str) -> io::Result<Value> {
        let body = json!({ "code": code });
        let path = format!("/v1/sessions/{}/run", self.session()?);
        let mut reply = self.post(&path, &body, BLOCK)?;
        if reply.status == hyper::StatusCode::NOT_FOUND {
            self.sid = None;
            let path = format!("/v1/sessions/{}/run", self.session()?);
            reply = self.post(&path, &body, BLOCK)?;
        }
        if reply.status != hyper::StatusCode::OK {
            return Ok(tool_result(&failure(&reply), true));
        }
        let Ran { result, is_error } = read(&reply.body)?;
        let text = match result {
            Value::Null => String::new(),
            Value::String(text) => text,
            result => result.to_string(),
        };
        Ok(tool_result(&text, is_error))
    }

    fn call(&mut self, params: &Params) -> Result<Value, (i64, String)> {
        let wanted = params.name.as_str();
        let name = self
            .tool()
            .map_err(|e| (-32603, e.to_string()))?
            .name
            .clone();
        if wanted != name {
            return Err((-32602, format!("Unknown tool: {wanted}")));
        }
        let Some(code) = &params.arguments.code else {
            return Err((-32602, "The argument code must be a string".into()));
        };
        Ok(self
            .execute(code)
            .unwrap_or_else(|e| tool_result(&e.to_string(), true)))
    }

    fn shared_endpoint(&mut self) -> io::Result<std::sync::Arc<Endpoint>> {
        self.endpoint()?;
        self.endpoint
            .clone()
            .ok_or_else(|| io::Error::other("no gateway"))
    }

    fn resource(&mut self, uri: &'static str, method: &str) -> io::Result<Value> {
        if method == "resources/unsubscribe" {
            self.subscriptions.remove(uri);
            return Ok(json!({}));
        }
        let (text, changed) = if uri == COUNCIL {
            self.council(method == "resources/read")?
        } else {
            self.workspace()?
        };
        if method == "resources/read" {
            return Ok(
                json!({"contents":[{"uri":uri,"mimeType":"application/json","text":text.to_string()}]}),
            );
        }
        if !self.subscriptions.contains_key(uri) {
            self.subscriptions
                .insert(uri, Subscription::start(uri, changed)?);
        }
        Ok(json!({}))
    }

    /// The workspace hint and a poll that sees a new one.
    fn workspace(&mut self) -> io::Result<(Value, Box<dyn FnMut() -> bool + Send>)> {
        let path = format!("/v1/sessions/{}/vc", self.session()?);
        let endpoint = self.shared_endpoint()?;
        let hint: Hint = endpoint.get(&path)?;
        let mut previous = hint;
        let changed = move || match endpoint.get(&path) {
            Ok(current) if current != previous => {
                previous = current;
                true
            }
            _ => false,
        };
        Ok((json!(hint), Box::new(changed)))
    }

    /// The pings to this session since the last read, and a poll that sees a new ping.
    /// The first contact starts at the newest entry, so old pings stay out.
    fn council(&mut self, read: bool) -> io::Result<(Value, Box<dyn FnMut() -> bool + Send>)> {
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
        let text = json!({"session_id":sid,"after":after,"pings":found});
        let mut cursor = after;
        let changed = move || match pings(&endpoint, &sid, cursor) {
            Ok((found, next)) => {
                cursor = next;
                !found.is_empty()
            }
            Err(_) => false,
        };
        Ok((text, Box::new(changed)))
    }

    fn handle(&mut self, method: &str, params: &Params) -> Result<Value, (i64, String)> {
        match method {
            "initialize" => {
                let version = VERSIONS
                    .into_iter()
                    .find(|v| *v == params.protocol_version)
                    .unwrap_or(VERSIONS[0]);
                Ok(json!({"protocolVersion":version,"capabilities":{"tools":{},"resources":{"subscribe":true}},
                    "serverInfo":{"name":"vis","version":crate::release_version()}}))
            }
            "ping" => Ok(json!({})),
            "resources/list" => Ok(json!({"resources":[
                {"uri":CHANGES,"name":"Workspace changes","description":"Refresh hint only. Check affected paths before using loaded code.","mimeType":"application/json"},
                {"uri":COUNCIL,"name":"Council pings","description":"Council entries that ping this session since the last read. Answer with council.publish(reply_to=entry_id) in the tool.","mimeType":"application/json"}]})),
            "resources/templates/list" => Ok(json!({"resourceTemplates":[]})),
            method @ ("resources/read" | "resources/subscribe" | "resources/unsubscribe") => {
                [CHANGES, COUNCIL].into_iter().find(|uri| params.uri == *uri).map_or_else(
                    || Err((-32002,"Unknown resource".into())),
                    |uri| self.resource(uri, method).map_err(|e|(-32603,e.to_string())),
                )
            }
            "tools/list" => self
                .tool()
                .map(|tool| {
                    json!({"tools":[{"name":tool.name,"description":tool.description,
                        "inputSchema":{"type":"object","properties":{"code":{"type":"string"}},"required":["code"]}}]})
                })
                .map_err(|e| (-32603, e.to_string())),
            "tools/call" => self.call(params),
            method => Err((-32601, format!("Method not found: {method}"))),
        }
    }

    /// The answer to one input line, or `None` when no answer is due.
    fn answer(&mut self, line: &str) -> Option<Value> {
        let invalid = |id: &Value| Some(rpc_error(id, -32600, "Invalid Request"));
        let message: Message = match serde_json::from_str(line) {
            Ok(message) => message,
            Err(error) if error.is_data() => return invalid(&Value::Null),
            Err(_) => return Some(rpc_error(&Value::Null, -32700, "Parse error")),
        };
        let id = message.id.given().map(Option::unwrap_or_default);
        let Some(method) = message.method.filter(|_| message.jsonrpc == "2.0") else {
            // A response from the client needs no answer.
            return message
                .result
                .is_absent()
                .then(|| invalid(&id.unwrap_or_default()))
                .flatten();
        };
        let result = self.handle(&method, &message.params);
        let id = id?;
        Some(match result {
            Ok(result) => json!({"jsonrpc":"2.0","id":id,"result":result}),
            Err((code, text)) => rpc_error(&id, code, &text),
        })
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
                resolved.values.insert("db", Some(db.clone()));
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
            let text = reply.to_string();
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
        let mut s = server(&globals, &args);
        assert_eq!(
            s.answer("{"),
            Some(
                json!({"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"Parse error"}})
            )
        );
        assert_eq!(
            s.answer(r#"{"id":4}"#),
            Some(
                json!({"jsonrpc":"2.0","id":4,"error":{"code":-32600,"message":"Invalid Request"}})
            )
        );
        assert_eq!(s.answer(r#"{"jsonrpc":"2.0","id":5,"result":{}}"#), None);
        let init = s
            .answer(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26"}}"#)
            .unwrap();
        assert_eq!(init["result"]["protocolVersion"], "2025-03-26");
        assert_eq!(
            init["result"]["capabilities"],
            json!({"tools":{},"resources":{"subscribe":true}})
        );
        assert_eq!(init["result"]["serverInfo"]["name"], "vis");
        let newest = s
            .answer(r#"{"jsonrpc":"2.0","id":2,"method":"initialize","params":{"protocolVersion":"1999"}}"#)
            .unwrap();
        assert_eq!(newest["result"]["protocolVersion"], "2025-11-25");
        assert_eq!(
            s.answer(r#"{"jsonrpc":"2.0","id":3,"method":"ping"}"#),
            Some(json!({"jsonrpc":"2.0","id":3,"result":{}}))
        );
        let list = s
            .answer(r#"{"jsonrpc":"2.0","id":6,"method":"resources/list"}"#)
            .unwrap();
        assert_eq!(
            list["result"]["resources"][0]["uri"],
            "vis://workspace/changes"
        );
        assert_eq!(
            list["result"]["resources"][1]["uri"],
            "vis://council/changes"
        );
        assert_eq!(
            s.answer(r#"{"jsonrpc":"2.0","id":7,"method":"resources/subscribe","params":{"uri":"vis://another"}}"#).unwrap()["error"]["code"],
            -32002
        );
        assert_eq!(
            s.answer(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#),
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
