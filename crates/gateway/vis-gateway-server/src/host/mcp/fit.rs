//! Fit the MCP tools of a session into one configure frame.
//!
//! When their declarations are too large, the gateway keeps the help of the tools and
//! adds it to `doc` and `apropos`. A server that is still too large gets one function
//! for all its tools, which takes the name and the arguments of MCP `tools/call`.

use crate::host::callbacks::{McpKind, McpTool, secrets::MARKER};
use serde_json::{Map, Value, json};
use std::{cmp::Reverse, sync::Arc};
use vis_codec::lock::Lock;
use vis_guest::{
    HostResult,
    native::{CallbackCancel, HostCalls, HostFailure, HostRequest},
};

/// The tools and prompts of one server, each with a function of its own.
pub(super) struct Server {
    pub name: String,
    pub alias: String,
    pub tools: Vec<McpTool>,
}

/// What a session binds of its MCP servers.
#[derive(Default)]
pub(in crate::host) struct Bound {
    pub tools: Vec<McpTool>,
    /// The help that the worker does not hold. Empty when everything fits.
    pub pages: Vec<Page>,
}

/// The help of one MCP tool.
pub(in crate::host) struct Page {
    /// `server.tool`, also for a tool without a function of its own.
    id: String,
    text: String,
    /// How to call a tool without a function of its own.
    call: Option<String>,
}

/// One server with the functions that it gets.
struct Row {
    server: Server,
    bound: Vec<McpTool>,
    size: usize,
    is_open: bool,
}

/// Bind each tool with its help when that fits into `room` bytes. Otherwise the gateway
/// keeps the help. Then the largest servers get one function for all their tools.
pub(super) fn fit(servers: Vec<Server>, room: usize) -> Bound {
    let whole: usize = servers.iter().map(|server| size(&server.tools)).sum();
    if whole <= room {
        return Bound {
            tools: servers
                .into_iter()
                .flat_map(|server| server.tools)
                .collect(),
            pages: Vec::new(),
        };
    }
    let mut rows: Vec<Row> = servers
        .into_iter()
        .map(|server| {
            let bound: Vec<_> = server.tools.iter().map(short).collect();
            Row {
                size: size(&bound),
                bound,
                server,
                is_open: false,
            }
        })
        .collect();
    rows.sort_by_key(|row| Reverse(row.size));
    let mut used: usize = rows.iter().map(|row| row.size).sum();
    for row in &mut rows {
        if used <= room {
            break;
        }
        let bound = open(&row.server);
        let less = row.size.saturating_sub(size(&bound));
        if less == 0 {
            break;
        }
        used = used.saturating_sub(less);
        row.size = row.size.saturating_sub(less);
        row.bound = bound;
        row.is_open = true;
    }
    let mut fitted = Bound::default();
    let mut left = room;
    for row in rows {
        // One server that does not fit must not take the tools of the others away.
        let Some(rest) = left.checked_sub(row.size) else {
            fitted.pages.push(left_out(&row.server));
            continue;
        };
        left = rest;
        let pages = row.server.tools.iter();
        fitted
            .pages
            .extend(pages.map(|tool| page(tool, row.is_open)));
        fitted.tools.extend(row.bound);
    }
    fitted
}

/// The bytes of these tools in a configure frame.
fn size(tools: &[McpTool]) -> usize {
    let bytes = |tool: &McpTool| {
        let path: Vec<_> = tool.id.split('.').collect();
        let doc = format!("{}\n\n{}", tool.summary, tool.detail);
        let row = json!({"id":tool.id,"path":path,"params":tool.params,"doc":doc});
        row.to_string().len().saturating_add(1)
    };
    tools.iter().map(bytes).sum()
}

/// The tool with only the first line of its help.
fn short(tool: &McpTool) -> McpTool {
    McpTool {
        detail: "`doc` shows the parameters.".into(),
        ..tool.clone()
    }
}

/// One function for all tools of a server, and one for all its prompts.
fn open(server: &Server) -> Vec<McpTool> {
    let alias = &server.alias;
    [(McpKind::Tool, "tool"), (McpKind::Prompt, "prompt")]
        .into_iter()
        .filter_map(|(kind, what)| {
            let count = server.tools.iter().filter(|tool| tool.kind == kind).count();
            let id = format!("{alias}.{}", any(kind));
            (count > 0).then(|| McpTool {
                summary: format!("Call one of the {count} MCP {what}s of server {alias} by its name."),
                detail: format!(
                    "The MCP tools of this session are too many for a function each. Find a {what} with \
                     `apropos` and read it with `doc`. Then call {id}(\"name\", {{\"argument\": value}})."
                ),
                id,
                server: server.name.clone(),
                tool: String::new(),
                kind,
                params: vec![
                    json!({"name":"name","kind":"positional_or_keyword","required":true}),
                    json!({"name":"arguments","kind":"positional_or_keyword","required":false}),
                ],
                rest: None,
            })
        })
        .collect()
}

/// The function that calls any tool of a server, named as in the MCP SDKs.
fn any(kind: McpKind) -> &'static str {
    match kind {
        McpKind::Tool => "call_tool",
        McpKind::Prompt => "get_prompt",
    }
}

fn page(tool: &McpTool, is_open: bool) -> Page {
    let mut text = format!("{}\n\n{}", tool.summary, tool.detail);
    if let Some(rest) = tool.rest.as_ref().filter(|_| is_open) {
        text = text.replace(&rest_note(rest), "");
    }
    Page {
        id: tool.id.clone(),
        // The worker hides secret markers in its own help too.
        text: text.replace(MARKER, "[secret "),
        call: is_open.then(|| call(tool)),
    }
}

/// `server.call_tool("name", {...})` with the arguments that the tool needs.
fn call(tool: &McpTool) -> String {
    let alias = tool.id.split('.').next().unwrap_or_default();
    let head = format!("{alias}.{}({}", any(tool.kind), json!(tool.tool));
    let needed: Vec<String> = tool
        .params
        .iter()
        .filter(|param| {
            param
                .get("required")
                .is_some_and(|required| *required == true)
        })
        .filter_map(|param| Some(format!("{}: ...", param.get("name")?)))
        .collect();
    if needed.is_empty() {
        format!("{head})")
    } else {
        format!("{head}, {{{}}})", needed.join(", "))
    }
}

fn left_out(server: &Server) -> Page {
    let Server { name, alias, tools } = server;
    Page {
        id: alias.clone(),
        text: format!(
            "MCP server {name} is left out. Its {} tools do not fit into this session with the \
             other servers. Ask the user to switch off MCP servers that this session does not need.",
            tools.len()
        ),
        call: None,
    }
}

/// How a function takes the arguments that have no parameter of their own.
pub(super) fn rest_note(rest: &str) -> String {
    format!("Additional named MCP arguments are collected in {rest}.\n\n")
}

/// The pages of the newest binding. A kept worker gets new ones with each binding.
#[derive(Default)]
pub(in crate::host) struct Help(Lock<Arc<Vec<Page>>>);

impl Help {
    pub(in crate::host) fn set(&self, pages: Vec<Page>) {
        self.0.set(Arc::new(pages));
    }

    /// Add the pages to the facts that the worker sends with `doc` and `apropos`.
    fn add(&self, request: &mut HostRequest) {
        let [facts, query, ..] = request.arguments.args.as_mut_slice() else {
            return;
        };
        let (Some(facts), Some(query)) = (facts.as_object_mut(), query.as_str()) else {
            return;
        };
        let pages = Arc::clone(&self.0.lock());
        match request.tool.as_str() {
            "apropos" => {
                for page in pages.iter() {
                    // The first line is all that `apropos` shows, so it names the call.
                    let call = page.call.as_ref();
                    let text = call.map(|call| format!("{call}: {}", page.text));
                    let text = text.unwrap_or_else(|| page.text.clone());
                    put(facts, "docs", &page.id, text);
                }
            }
            "doc" => {
                let target = query.trim();
                let same = pages.iter().find(|page| page.id == target);
                let alike = |page: &&Page| page.id.eq_ignore_ascii_case(target);
                if let Some(page) = same.or_else(|| pages.iter().find(alike)) {
                    put(facts, "docs", &page.id, page.text.clone());
                    if let Some(call) = &page.call {
                        put(facts, "calls", &page.id, call.clone());
                    }
                }
            }
            _ => {}
        }
    }
}

/// Set the text of one name in a table of the facts.
fn put(facts: &mut Map<String, Value>, table: &str, name: &str, text: String) {
    let table = facts.entry(table).or_insert_with(|| json!({}));
    if let Some(table) = table.as_object_mut() {
        table.insert(name.to_owned(), text.into());
    }
}

/// The host calls of a session worker, with the help that the gateway keeps for it.
/// The session peer uses only `call`. The other hooks belong to extension workers.
pub(in crate::host) struct Helped {
    pub calls: Arc<dyn HostCalls>,
    pub help: Arc<Help>,
}

impl HostCalls for Helped {
    fn call(
        &self,
        mut request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        self.help.add(&mut request);
        self.calls.call(request, cancel)
    }
}

#[cfg(test)]
mod tests;
