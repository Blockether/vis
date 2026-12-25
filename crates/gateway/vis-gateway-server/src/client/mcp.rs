//! Commands that manage an MCP server through the selected gateway.
use super::{Endpoint, SLOW, attached, escaped};
use crate::argument;
use hyper::Method;
use serde::{
    Deserialize, Serialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Map, Value, json};
use std::io;
use vis_cli::{Arguments, Globals, Output};
use vis_contract::gateway::{McpAuthFlow, McpAuthStatus};

mod desktop;
mod files;
mod serve;
mod words;
use words::Words;

const SERVERS: &str = "/v1/mcp/servers";

#[derive(Clone, Copy, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
enum Transport {
    Stdio,
    Sse,
    StreamableHttp,
}

impl Transport {
    const fn label(self) -> &'static str {
        match self {
            Self::Stdio => "stdio",
            Self::Sse => "SSE",
            Self::StreamableHttp => "HTTP",
        }
    }
}

/// The part of a server definition that the commands read. It can hold secrets, so it has no
/// `Debug`.
#[derive(Deserialize)]
struct Server {
    transport: Transport,
    #[serde(default)]
    command: String,
    #[serde(default)]
    args: Vec<String>,
    #[serde(default)]
    env: Map<String, Value>,
    #[serde(default)]
    url: String,
    #[serde(default)]
    headers: Map<String, Value>,
    #[serde(default)]
    auth: Auth,
}

#[derive(Default, Deserialize)]
struct Auth {
    client_id: Option<String>,
    callback_port: Option<u16>,
}

impl Server {
    fn read(spec: &Value) -> io::Result<Self> {
        Self::deserialize(spec)
            .map_err(|error| argument(&format!("Invalid MCP server configuration: {error}")))
    }
}

/// The servers that the gateway knows.
#[derive(Deserialize)]
struct Inventory {
    servers: Vec<Row>,
}

/// The part of an inventory row that the commands show.
#[expect(clippy::struct_excessive_bools, reason = "The contract has them")]
#[derive(Deserialize)]
struct Row {
    name: String,
    transport: Transport,
    enabled: bool,
    is_connected: bool,
    #[serde(default)]
    needs_auth: bool,
    /// The scope that defines the server.
    #[serde(default)]
    source: String,
    #[serde(default)]
    command: String,
    #[serde(default)]
    args: Vec<String>,
    #[serde(default)]
    url: String,
}

/// The part of a connection test that the command shows.
#[derive(Deserialize)]
struct Tested {
    is_connected: bool,
    tools: Vec<IgnoredAny>,
}

pub(super) fn execute(globals: &Globals, op: &str, args: &Arguments) -> io::Result<Output> {
    if op == "serve" {
        return serve::run(globals, args);
    }
    if op == "add-from-claude-desktop" {
        return desktop::run(globals, args);
    }
    if matches!(op, "add" | "add-json" | "list" | "get" | "remove" | "test") {
        return manage(globals, op, args);
    }
    let (path, body) = action(op, args)?;
    let endpoint = attached(globals, args)?;
    let name = text_arg(args, "name")?;
    let text = match op {
        "auth-start" => sign_in_steps(name, &post(&endpoint, &path, body)?),
        "auth-complete" | "auth-poll" => sign_in_state(&post(&endpoint, &path, body)?),
        _ => {
            post::<IgnoredAny>(&endpoint, &path, body)?;
            receipt(op, name)
        }
    };
    Ok(Output::stdout(text))
}

fn manage(globals: &Globals, op: &str, args: &Arguments) -> io::Result<Output> {
    let options = match op {
        "add" => &[
            "scope",
            "target-id",
            "transport",
            "env",
            "header",
            "client-id",
            "client-secret",
            "callback-port",
            "db",
        ][..],
        "add-json" => &["scope", "target-id", "client-secret", "db"],
        "test" => &["transport", "env", "header", "client-id", "db"],
        "get" => &["db"],
        _ => &["scope", "target-id", "db"],
    };
    let parsed = Words::parse(&args.raw, options)?;
    let mut resolved = Arguments::default();
    if let Some(db) = parsed.get("db") {
        resolved.values.insert("db", Some(db.into()));
    }
    let (scope, target) = target(&parsed, op)?;
    let gateway_scope = if scope == "user" { "global" } else { scope };
    let query = target.map_or_else(String::new, |id| {
        format!("?scope={gateway_scope}&target_id={}", escaped(id))
    });
    let list_path = format!("{SERVERS}{query}");
    let name = if op == "list" {
        parsed.no_more(0)?;
        ""
    } else {
        parsed.name()?
    };
    if matches!(op, "get" | "remove") {
        parsed.no_more(1)?;
    }
    let spec = match op {
        "add" | "test" => Some(parsed.spec()?),
        "add-json" => Some(json_spec(&parsed)?),
        _ => None,
    };
    if matches!(op, "add" | "add-json" | "remove") {
        let explicit = parsed.get("scope").is_some();
        if let Some(output) =
            file_scope(globals, &resolved, op, scope, explicit, name, spec.as_ref())?
        {
            return Ok(output);
        }
    } else if matches!(scope, "local" | "project") {
        return Err(argument(
            "List and get show the servers of the gateway. Select --scope user or session.",
        ));
    }
    let endpoint = attached(globals, &resolved)?;
    if op == "test" {
        let Tested {
            is_connected,
            tools,
        } = post(
            &endpoint,
            &format!("{SERVERS}/actions/test"),
            json!({"name":name,"server":spec}),
        )?;
        return Ok(Output::stdout(format!(
            "connected={is_connected}  tools={}\n",
            tools.len()
        )));
    }
    let Inventory { servers: rows } = endpoint.get(&list_path)?;
    let canonical = vis_gateway_core::mcp::canonical_name(name);
    let found = rows
        .iter()
        .find(|row| Some(row.name.as_str()) == canonical.as_deref());
    let own = found.filter(|row| target.is_none() || row.source == scope);
    let text = match op {
        "list" => inventory_text(&rows, target.is_some()),
        "get" => describe(
            name,
            found.ok_or_else(|| argument(&format!("No MCP server found with name: {name}")))?,
        ),
        "remove" => {
            if own.is_none() {
                return Err(argument(&if parsed.get("scope").is_some() {
                    format!("No MCP server found with name: \"{name}\" in {scope} config")
                } else {
                    format!("No MCP server found with name: \"{name}\"")
                }));
            }
            let path = format!("{SERVERS}/{}{query}", escaped(name));
            endpoint.request::<IgnoredAny>(Method::DELETE, &path, None)?;
            format!("Removed MCP server {name} from {scope} config\n")
        }
        _ => {
            if own.is_some() {
                return Err(argument(&format!(
                    "MCP server {name} already exists in {scope} config"
                )));
            }
            let spec = spec.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
            let server = Server::read(&spec)?;
            let body = json!({"name":name,"server":spec,"scope":gateway_scope,"target_id":target});
            post::<IgnoredAny>(&endpoint, SERVERS, body)?;
            added(op, name, scope, &server)
        }
    };
    Ok(Output::stdout(text))
}

fn added(op: &str, name: &str, scope: &str, server: &Server) -> String {
    let transport = server.transport.label();
    if op == "add-json" {
        format!(
            "Added {} MCP server {name} to {scope} config\n",
            transport.to_lowercase()
        )
    } else if server.transport == Transport::Stdio {
        format!(
            "Added stdio MCP server {name} with command: {} to {scope} config\n",
            command_text(&server.command, &server.args)
        )
    } else {
        let mut out = format!(
            "Added {transport} MCP server {name} with URL: {} to {scope} config\n",
            server.url
        );
        // Header values can contain credentials. Do not copy them into command output.
        if !server.headers.is_empty() {
            let names: Vec<_> = server.headers.keys().map(String::as_str).collect();
            out.push_str(&format!("Header names: {}\n", names.join(", ")));
        }
        out
    }
}

/// The scope names of `claude mcp`.
fn scope_label(scope: &str) -> &'static str {
    match scope {
        "local" => "Local config (private to you in this project)",
        "project" => "Project config (shared via .mcp.json)",
        _ => "User config (available in all your projects)",
    }
}

/// The file scope of an unscoped remove. `None` means the gateway removes a user server.
fn unscoped(files: &files::Files, name: &str) -> io::Result<Option<&'static str>> {
    // As in Vis: look in the local, project and user files together.
    let mut found: Vec<&str> = Vec::new();
    for scope in ["local", "project", "user"] {
        let defined =
            files.defines(scope, name)? || (scope == "project" && files.in_project_yaml(name)?);
        if defined {
            found.push(scope);
        }
    }
    match found.as_slice() {
        [] => Err(argument(&format!(
            "No MCP server found with name: \"{name}\""
        ))),
        // The gateway owns the user scope and prints the result.
        ["user"] => Ok(None),
        ["project"] if !files.defines("project", name)? => Err(argument(&format!(
            "MCP server {name} is declared in vis.yml; edit it there."
        ))),
        [scope] => Ok(Some(*scope)),
        _ => {
            let labels: String = found
                .iter()
                .map(|scope| format!("  - {}\n", scope_label(scope)))
                .collect();
            let commands: Vec<String> = found
                .iter()
                .map(|scope| format!("  vis-agent mcp remove \"{name}\" -s {scope}"))
                .collect();
            Err(argument(&format!(
                "MCP server \"{name}\" exists in multiple scopes:\n{labels}\nTo remove from a specific scope, use:\n{}",
                commands.join("\n")
            )))
        }
    }
}

/// Add or remove a server in `.vis/config.yml` (`local`) or `.mcp.json` (`project`).
/// An unscoped remove looks in the local, project and user files, as Vis does.
/// `None` means that the gateway owns the change.
fn file_scope(
    globals: &Globals,
    args: &Arguments,
    op: &str,
    scope: &str,
    explicit: bool,
    name: &str,
    spec: Option<&Value>,
) -> io::Result<Option<Output>> {
    let file_scopes = ["local", "project"];
    if !file_scopes.contains(&scope) && (op != "remove" || explicit) {
        return Ok(None);
    }
    let files = files::Files::new(crate::Options::new(globals, args)?.home)?;
    let modified = |text: String, file: std::path::PathBuf| {
        Some(Output::stdout(format!(
            "{text}File modified: {}\n",
            file.display()
        )))
    };
    if op != "remove" {
        if files.defines(scope, name)? {
            return Err(argument(&format!(
                "MCP server {name} already exists in {scope} config"
            )));
        }
        let spec = spec.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
        let file = files.write(scope, name, Some(spec))?;
        let text = added(op, name, scope, &Server::read(spec)?);
        return Ok(modified(text, file));
    }
    let scope = if explicit {
        if scope == "project" && !files.defines(scope, name)? && files.in_project_yaml(name)? {
            return Err(argument(&format!(
                "MCP server {name} is declared in vis.yml; edit it there."
            )));
        }
        if !files.defines(scope, name)? {
            return Err(argument(&format!(
                "No MCP server found with name: \"{name}\" in {scope} config"
            )));
        }
        scope
    } else {
        match unscoped(&files, name)? {
            Some(scope) => scope,
            None => return Ok(None),
        }
    };
    let file = files.write(scope, name, None)?;
    Ok(modified(
        format!("Removed MCP server {name} from {scope} config\n"),
        file,
    ))
}

fn target<'a>(parsed: &Words<'a>, op: &str) -> io::Result<(&'a str, Option<&'a str>)> {
    let scope = parsed
        .get("scope")
        .unwrap_or(if matches!(op, "add" | "add-json") {
            "local"
        } else {
            "user"
        });
    let target = parsed.get("target-id");
    match scope {
        "session" if target.is_none_or(|id| id.trim().is_empty()) => Err(argument(&format!(
            "Scope {scope} needs --target-id with the {scope} id."
        ))),
        "session" => Ok((scope, target)),
        "user" | "local" | "project" if target.is_some() => {
            Err(argument("--target-id applies only to --scope session."))
        }
        "user" | "local" | "project" => Ok((scope, None)),
        _ => Err(argument(&format!(
            "Invalid scope: {scope}. Must be one of: local, user, project, session"
        ))),
    }
}

fn json_spec(parsed: &Words<'_>) -> io::Result<Value> {
    let input = parsed
        .positional
        .get(1)
        .filter(|s| !s.trim().is_empty())
        .ok_or_else(|| argument("Missing required argument 'json'."))?;
    parsed.no_more(2)?;
    let mut spec: Value =
        serde_json::from_str(input).map_err(|error| argument(&format!("Invalid JSON: {error}")))?;
    let invalid = || argument("Invalid MCP server configuration: give type stdio, http or sse.");
    let object = spec.as_object_mut().ok_or_else(invalid)?;
    let transport = object.shift_remove("type");
    let transport = match transport.as_ref().and_then(Value::as_str) {
        None if object.contains_key("command") => "stdio",
        Some("stdio") => "stdio",
        Some("http" | "streamable_http") => "streamable_http",
        Some("sse") => "sse",
        _ => return Err(invalid()),
    };
    object.insert("transport".into(), json!(transport));
    Ok(spec)
}

fn command_text(command: &str, args: &[String]) -> String {
    let words: Vec<_> = std::iter::once(command)
        .chain(args.iter().map(String::as_str))
        .collect();
    words.join(" ")
}

const fn connected(row: &Row, scoped: bool) -> &'static str {
    if row.is_connected {
        "✓ Connected"
    } else if scoped {
        "✗ Not connected"
    } else if !row.enabled {
        "✗ Disabled"
    } else if row.needs_auth {
        "! Needs authentication"
    } else {
        "✗ Failed to connect"
    }
}

fn inventory_text(rows: &[Row], scoped: bool) -> String {
    if rows.is_empty() && !scoped {
        return "No MCP servers configured. Use `vis-agent mcp add` to add a server.\n".into();
    }
    let mut out = if scoped {
        String::new()
    } else {
        "Checking MCP server health...\n\n".into()
    };
    for row in rows {
        let target = if row.transport == Transport::Stdio {
            command_text(&row.command, &row.args)
        } else {
            format!("{} ({})", row.url, row.transport.label())
        };
        let line = format!("{}: {target} - {}", row.name, connected(row, scoped));
        out.push_str(&line);
        if scoped {
            out.push_str(&format!(" ({})", row.source));
        }
        out.push('\n');
    }
    out
}

fn describe(name: &str, row: &Row) -> String {
    use std::fmt::Write as _;
    let transport = row.transport.label().to_lowercase();
    let mut out = format!(
        "{name}:\n  Scope: User config (available in all your projects)\n  Status: {}\n  Type: {transport}\n",
        connected(row, false)
    );
    if row.transport == Transport::Stdio {
        let args = row.args.join(" ");
        let _ = writeln!(out, "  Command: {}\n  Args: {args}", row.command);
    } else {
        let _ = writeln!(out, "  URL: {}", row.url);
    }
    if row.needs_auth {
        let _ = writeln!(out, "\nTo sign in, run: vis-agent mcp auth-start {name}");
    }
    let _ = writeln!(
        out,
        "\nTo remove this server, run: vis-agent mcp remove \"{name}\" -s user"
    );
    out
}

fn text_arg<'a>(args: &'a Arguments, key: &str) -> io::Result<&'a str> {
    args.value(key)
        .filter(|value| !value.trim().is_empty())
        .ok_or_else(|| argument(&format!("A {} is required.", key.to_ascii_uppercase())))
}

/// Turn a server on or off, at one place or where it is defined.
#[derive(Serialize)]
struct Enable<'a> {
    enabled: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    target_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<&'a str>,
}

/// A step of a sign-in that runs.
#[derive(Serialize)]
struct SignIn<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    flow_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input: Option<&'a str>,
}

fn action(op: &str, args: &Arguments) -> io::Result<(String, Value)> {
    let name = escaped(text_arg(args, "name")?);
    let root = format!("{SERVERS}/{name}");
    if matches!(op, "enable" | "disable") {
        let body = Enable {
            enabled: op == "enable",
            target_id: args.value("target-id"),
            scope: args.value("scope"),
        };
        if body.target_id.is_some() && body.scope.is_none() {
            return Err(argument("--target-id requires --scope"));
        }
        return Ok((format!("{root}/actions/enable"), json!(body)));
    }
    if matches!(op, "start" | "kill") {
        return Ok((format!("{root}/actions/{op}"), json!({})));
    }
    let operation = op
        .strip_prefix("auth-")
        .ok_or_else(|| argument("Unknown MCP command"))?;
    let body = SignIn {
        flow_id: if matches!(operation, "complete" | "poll" | "cancel") {
            Some(text_arg(args, "flow-id")?)
        } else {
            None
        },
        input: if operation == "complete" {
            Some(text_arg(args, "input")?)
        } else {
            None
        },
    };
    Ok((format!("{root}/auth/{operation}"), json!(body)))
}

fn post<T: DeserializeOwned>(endpoint: &Endpoint, path: &str, body: Value) -> io::Result<T> {
    endpoint.request_for(SLOW, Method::POST, path, Some(body))
}

/// What the person does to sign in.
fn sign_in_steps(name: &str, flow: &McpAuthFlow) -> String {
    let McpAuthFlow {
        url,
        redirect_uri: callback,
        flow_id: flow,
        ..
    } = flow;
    format!(
        "Step 1. Open this URL in a browser and approve access for \"{name}\":\n  {url}\n\n\
         Step 2. The provider redirects to a loopback URL ({callback}?code=...).\n\
         \x20       Copy that FULL redirect URL (it works even if the page shows an error --\n\
         \x20       the code is in the URL bar) and run:\n\
         \x20 vis-agent mcp auth-complete {name} --flow-id {flow} --input \"<PASTED_URL>\"\n\n\
         flow_id={flow}\n"
    )
}

fn sign_in_state(flow: &McpAuthFlow) -> String {
    let status = format!("auth status: {}\n", flow.status.wire());
    if flow.status != McpAuthStatus::Error {
        return status;
    }
    let error = flow.error.as_deref().unwrap_or("Authorization failed.");
    format!("{status}  {error}\n")
}

fn receipt(op: &str, name: &str) -> String {
    match op {
        "enable" => format!("Enabled MCP server \"{name}\".\n"),
        "disable" => format!("Disabled MCP server \"{name}\".\n"),
        "start" => format!("Started MCP server \"{name}\".\n"),
        "kill" => format!("Killed MCP server \"{name}\" (held down until started again).\n"),
        "auth-cancel" => format!("Cancelled auth flow for \"{name}\".\n"),
        _ => format!("Signed out of MCP server \"{name}\" (tokens forgotten).\n"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn auth_and_scoped_toggles_keep_the_gateway_request_shape() {
        let args = Arguments {
            values: [
                ("name", Some("a/b".into())),
                ("scope", Some("session".into())),
                ("target-id", Some("s1".into())),
                ("flow-id", Some("flow".into())),
                ("input", Some("local-code".into())),
            ]
            .into(),
            ..Arguments::default()
        };
        assert_eq!(
            action("disable", &args).unwrap(),
            (
                "/v1/mcp/servers/a%2Fb/actions/enable".into(),
                json!({"enabled":false,"scope":"session","target_id":"s1"}),
            )
        );
        assert_eq!(
            action("auth-complete", &args).unwrap(),
            (
                "/v1/mcp/servers/a%2Fb/auth/complete".into(),
                json!({"flow_id":"flow","input":"local-code"}),
            )
        );
        let flow = json!({"flow_id":"f","server":"demo","kind":"pkce","url":"https://a.test",
            "redirect_uri":"http://127.0.0.1/cb","callback_mode":"loopback","expires_at":1,
            "status":"error","error":"The server refused the code."});
        assert_eq!(
            sign_in_state(&serde_json::from_value(flow).unwrap()),
            "auth status: error\n  The server refused the code.\n"
        );
    }
}
