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
use vis_contract::mcp::{McpAuthFlow, McpAuthStatus, McpTransportKind};
use vis_gateway_core::mcp::rpc::Empty;

mod desktop;
mod files;
mod serve;
mod words;
use words::Words;

const SERVERS: &str = "/v1/mcp/servers";

const fn label(transport: McpTransportKind) -> &'static str {
    match transport {
        McpTransportKind::Stdio => "stdio",
        McpTransportKind::Sse => "SSE",
        McpTransportKind::StreamableHttp => "HTTP",
    }
}

/// The part of a server definition that the commands read. It can hold secrets, so it has no
/// `Debug`.
#[derive(Deserialize)]
struct Server {
    transport: McpTransportKind,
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

/// The part of an inventory row that the commands show. A newer gateway can have new words in
/// the other fields, and the list must still print.
#[expect(clippy::struct_excessive_bools, reason = "The contract has them")]
#[derive(Deserialize)]
struct Row {
    name: String,
    transport: McpTransportKind,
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

/// The `mcp` subcommands.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Command {
    Serve,
    AddFromClaudeDesktop,
    Manage(Manage),
    Act(Action),
}

/// The subcommands that list and change server definitions.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Manage {
    Add,
    AddJson,
    List,
    Get,
    Remove,
    Test,
}

/// The subcommands that act on one defined server.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Action {
    Enable,
    Disable,
    Start,
    Kill,
    AuthStart,
    AuthComplete,
    AuthPoll,
    AuthCancel,
    AuthLogout,
}

impl Command {
    fn parse(word: &str) -> io::Result<Self> {
        Ok(match word {
            "serve" => Self::Serve,
            "add-from-claude-desktop" => Self::AddFromClaudeDesktop,
            "add" => Self::Manage(Manage::Add),
            "add-json" => Self::Manage(Manage::AddJson),
            "list" => Self::Manage(Manage::List),
            "get" => Self::Manage(Manage::Get),
            "remove" => Self::Manage(Manage::Remove),
            "test" => Self::Manage(Manage::Test),
            "enable" => Self::Act(Action::Enable),
            "disable" => Self::Act(Action::Disable),
            "start" => Self::Act(Action::Start),
            "kill" => Self::Act(Action::Kill),
            "auth-start" => Self::Act(Action::AuthStart),
            "auth-complete" => Self::Act(Action::AuthComplete),
            "auth-poll" => Self::Act(Action::AuthPoll),
            "auth-cancel" => Self::Act(Action::AuthCancel),
            "auth-logout" => Self::Act(Action::AuthLogout),
            _ => return Err(argument("Unknown MCP command")),
        })
    }
}

/// The place of a server definition, as `--scope` names it.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Scope {
    User,
    Local,
    Project,
    Session,
}

impl Scope {
    fn parse(word: &str) -> io::Result<Self> {
        Ok(match word {
            "user" => Self::User,
            "local" => Self::Local,
            "project" => Self::Project,
            "session" => Self::Session,
            _ => {
                return Err(argument(&format!(
                    "Invalid scope: {word}. Must be one of: local, user, project, session"
                )));
            }
        })
    }

    const fn name(self) -> &'static str {
        match self {
            Self::User => "user",
            Self::Local => "local",
            Self::Project => "project",
            Self::Session => "session",
        }
    }

    /// The gateway calls the user scope `global`.
    const fn gateway_name(self) -> &'static str {
        match self {
            Self::User => "global",
            Self::Local | Self::Project | Self::Session => self.name(),
        }
    }
}

impl std::fmt::Display for Scope {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str(self.name())
    }
}

pub(super) fn execute(globals: &Globals, op: &str, args: &Arguments) -> io::Result<Output> {
    let action_name = match Command::parse(op)? {
        Command::Serve => return serve::run(globals, args),
        Command::AddFromClaudeDesktop => return desktop::run(globals, args),
        Command::Manage(op) => return manage(globals, op, args),
        Command::Act(action_name) => action_name,
    };
    let (path, body) = action(action_name, args)?;
    let endpoint = attached(globals, args)?;
    let name = text_arg(args, "name")?;
    let receipt = match action_name {
        Action::AuthStart => {
            let flow = post(&endpoint, &path, body)?;
            return Ok(Output::stdout(sign_in_steps(name, &flow)));
        }
        Action::AuthComplete | Action::AuthPoll => {
            let flow = post(&endpoint, &path, body)?;
            return Ok(Output::stdout(sign_in_state(&flow)));
        }
        Action::Enable => format!("Enabled MCP server \"{name}\".\n"),
        Action::Disable => format!("Disabled MCP server \"{name}\".\n"),
        Action::Start => format!("Started MCP server \"{name}\".\n"),
        Action::Kill => format!("Killed MCP server \"{name}\" (held down until started again).\n"),
        Action::AuthCancel => format!("Cancelled auth flow for \"{name}\".\n"),
        Action::AuthLogout => format!("Signed out of MCP server \"{name}\" (tokens forgotten).\n"),
    };
    post::<IgnoredAny>(&endpoint, &path, body)?;
    Ok(Output::stdout(receipt))
}

fn manage(globals: &Globals, op: Manage, args: &Arguments) -> io::Result<Output> {
    let options = match op {
        Manage::Add => &[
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
        Manage::AddJson => &["scope", "target-id", "client-secret", "db"],
        Manage::Test => &["transport", "env", "header", "client-id", "db"],
        Manage::Get => &["db"],
        Manage::List | Manage::Remove => &["scope", "target-id", "db"],
    };
    let parsed = Words::parse(&args.raw, options)?;
    let mut resolved = Arguments::default();
    if let Some(db) = parsed.get("db") {
        resolved.values.insert("db", Some(db.into()));
    }
    let (scope, target) = target(&parsed, op)?;
    let gateway_scope = scope.gateway_name();
    let query = target.map_or_else(String::new, |id| {
        format!("?scope={gateway_scope}&target_id={}", escaped(id))
    });
    let list_path = format!("{SERVERS}{query}");
    let name = if op == Manage::List {
        parsed.no_more(0)?;
        ""
    } else {
        parsed.name()?
    };
    if matches!(op, Manage::Get | Manage::Remove) {
        parsed.no_more(1)?;
    }
    let spec = match op {
        Manage::Add | Manage::Test => Some(parsed.spec()?),
        Manage::AddJson => Some(json_spec(&parsed)?),
        Manage::List | Manage::Get | Manage::Remove => None,
    };
    if matches!(op, Manage::Add | Manage::AddJson | Manage::Remove) {
        let explicit = parsed.get("scope").is_some();
        if let Some(output) =
            file_scope(globals, &resolved, op, scope, explicit, name, spec.as_ref())?
        {
            return Ok(output);
        }
    } else if matches!(scope, Scope::Local | Scope::Project) {
        return Err(argument(
            "List and get show the servers of the gateway. Select --scope user or session.",
        ));
    }
    let endpoint = attached(globals, &resolved)?;
    let inventory = || -> io::Result<Vec<Row>> {
        let Inventory { servers } = endpoint.get(&list_path)?;
        Ok(servers)
    };
    let canonical = vis_gateway_core::mcp::canonical_name(name);
    let is_named = |row: &&Row| Some(row.name.as_str()) == canonical.as_deref();
    let is_own = |row: &&Row| target.is_none() || row.source == scope.name();
    let text = match op {
        Manage::Test => {
            let Tested {
                is_connected,
                tools,
            } = post(
                &endpoint,
                &format!("{SERVERS}/actions/test"),
                json!(ServerWrite {
                    name,
                    server: spec.as_ref(),
                    scope: None,
                    target_id: None,
                }),
            )?;
            format!("connected={is_connected}  tools={}\n", tools.len())
        }
        Manage::List => inventory_text(&inventory()?, target.is_some()),
        Manage::Get => {
            let rows = inventory()?;
            let found = rows.iter().find(is_named);
            describe(
                name,
                found.ok_or_else(|| argument(&format!("No MCP server found with name: {name}")))?,
            )
        }
        Manage::Remove => {
            if inventory()?.iter().find(is_named).filter(is_own).is_none() {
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
        Manage::Add | Manage::AddJson => {
            if inventory()?.iter().find(is_named).filter(is_own).is_some() {
                return Err(argument(&format!(
                    "MCP server {name} already exists in {scope} config"
                )));
            }
            let spec = spec.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
            let server = Server::read(&spec)?;
            let body = json!(ServerWrite {
                name,
                server: Some(&spec),
                scope: Some(gateway_scope),
                target_id: target,
            });
            post::<IgnoredAny>(&endpoint, SERVERS, body)?;
            added(op, name, scope, &server)
        }
    };
    Ok(Output::stdout(text))
}

fn added(op: Manage, name: &str, scope: Scope, server: &Server) -> String {
    let transport = label(server.transport);
    if op == Manage::AddJson {
        format!(
            "Added {} MCP server {name} to {scope} config\n",
            transport.to_lowercase()
        )
    } else if server.transport == McpTransportKind::Stdio {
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
const fn scope_label(scope: Scope) -> &'static str {
    match scope {
        Scope::Local => "Local config (private to you in this project)",
        Scope::Project => "Project config (shared via .mcp.json)",
        Scope::User | Scope::Session => "User config (available in all your projects)",
    }
}

/// The file scope of an unscoped remove. `None` means the gateway removes a user server.
fn unscoped(files: &files::Files, name: &str) -> io::Result<Option<Scope>> {
    // As in Vis: look in the local, project and user files together.
    let mut found = Vec::new();
    for scope in [Scope::Local, Scope::Project, Scope::User] {
        let defined = files.defines(scope, name)?
            || (scope == Scope::Project && files.in_project_yaml(name)?);
        if defined {
            found.push(scope);
        }
    }
    match found.as_slice() {
        [] => Err(argument(&format!(
            "No MCP server found with name: \"{name}\""
        ))),
        // The gateway owns the user scope and prints the result.
        [Scope::User] => Ok(None),
        [Scope::Project] if !files.defines(Scope::Project, name)? => Err(argument(&format!(
            "MCP server {name} is declared in vis.yml; edit it there."
        ))),
        [scope] => Ok(Some(*scope)),
        _ => {
            let labels: String = found
                .iter()
                .map(|&scope| format!("  - {}\n", scope_label(scope)))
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
    op: Manage,
    scope: Scope,
    explicit: bool,
    name: &str,
    spec: Option<&Value>,
) -> io::Result<Option<Output>> {
    if !matches!(scope, Scope::Local | Scope::Project) && (op != Manage::Remove || explicit) {
        return Ok(None);
    }
    let files = files::Files::new(crate::Options::new(globals, args)?.home)?;
    let modified = |text: String, file: std::path::PathBuf| {
        Some(Output::stdout(format!(
            "{text}File modified: {}\n",
            file.display()
        )))
    };
    if op != Manage::Remove {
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
        if scope == Scope::Project && !files.defines(scope, name)? && files.in_project_yaml(name)? {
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

fn target<'a>(parsed: &Words<'a>, op: Manage) -> io::Result<(Scope, Option<&'a str>)> {
    let scope = match parsed.get("scope") {
        Some(word) => Scope::parse(word)?,
        None if matches!(op, Manage::Add | Manage::AddJson) => Scope::Local,
        None => Scope::User,
    };
    let target = parsed.get("target-id");
    match scope {
        Scope::Session if target.is_none_or(|id| id.trim().is_empty()) => Err(argument(&format!(
            "Scope {scope} needs --target-id with the {scope} id."
        ))),
        Scope::Session => Ok((scope, target)),
        Scope::User | Scope::Local | Scope::Project if target.is_some() => {
            Err(argument("--target-id applies only to --scope session."))
        }
        Scope::User | Scope::Local | Scope::Project => Ok((scope, None)),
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
        None if object.contains_key("command") => McpTransportKind::Stdio,
        Some("stdio") => McpTransportKind::Stdio,
        Some("http" | "streamable_http") => McpTransportKind::StreamableHttp,
        Some("sse") => McpTransportKind::Sse,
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
        let target = if row.transport == McpTransportKind::Stdio {
            command_text(&row.command, &row.args)
        } else {
            format!("{} ({})", row.url, label(row.transport))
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
    let transport = label(row.transport).to_lowercase();
    let mut out = format!(
        "{name}:\n  Scope: User config (available in all your projects)\n  Status: {}\n  Type: {transport}\n",
        connected(row, false)
    );
    if row.transport == McpTransportKind::Stdio {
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

/// A server to save in a scope, or to test when it has no scope.
#[derive(Serialize)]
struct ServerWrite<'a> {
    name: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    server: Option<&'a Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    target_id: Option<&'a str>,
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

fn action(op: Action, args: &Arguments) -> io::Result<(String, Value)> {
    let name = escaped(text_arg(args, "name")?);
    let root = format!("{SERVERS}/{name}");
    let (step, has_flow, has_input) = match op {
        Action::Enable | Action::Disable => {
            let body = Enable {
                enabled: op == Action::Enable,
                target_id: args.value("target-id"),
                scope: args.value("scope"),
            };
            if body.target_id.is_some() && body.scope.is_none() {
                return Err(argument("--target-id requires --scope"));
            }
            return Ok((format!("{root}/actions/enable"), json!(body)));
        }
        Action::Start => return Ok((format!("{root}/actions/start"), json!(Empty {}))),
        Action::Kill => return Ok((format!("{root}/actions/kill"), json!(Empty {}))),
        Action::AuthStart => ("start", false, false),
        Action::AuthComplete => ("complete", true, true),
        Action::AuthPoll => ("poll", true, false),
        Action::AuthCancel => ("cancel", true, false),
        Action::AuthLogout => ("logout", false, false),
    };
    let body = SignIn {
        flow_id: has_flow.then(|| text_arg(args, "flow-id")).transpose()?,
        input: has_input.then(|| text_arg(args, "input")).transpose()?,
    };
    Ok((format!("{root}/auth/{step}"), json!(body)))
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_list_shows_the_rows_of_the_gateway() {
        let rows = json!([
            {"name":"files", "transport":"stdio", "enabled":true, "is_connected":true,
             "status":"connected", "is_managed":true, "command":"npx", "args":["-y","files"],
             "source":"session"},
            {"name":"docs", "transport":"streamable_http", "enabled":true, "is_connected":false,
             "status":"a word of a newer gateway", "is_managed":true, "url":"http://127.0.0.1/mcp",
             "needs_auth":true, "source":"global"}
        ]);
        let rows = Vec::<Row>::deserialize(rows).unwrap();
        assert_eq!(
            inventory_text(&rows, false),
            "Checking MCP server health...\n\nfiles: npx -y files - ✓ Connected\n\
             docs: http://127.0.0.1/mcp (HTTP) - ! Needs authentication\n"
        );
        assert_eq!(
            inventory_text(&rows, true),
            "files: npx -y files - ✓ Connected (session)\n\
             docs: http://127.0.0.1/mcp (HTTP) - ✗ Not connected (global)\n"
        );
    }

    #[test]
    fn command_and_scope_words_keep_their_text() {
        for (word, command) in [
            ("serve", Command::Serve),
            ("add-from-claude-desktop", Command::AddFromClaudeDesktop),
            ("add", Command::Manage(Manage::Add)),
            ("add-json", Command::Manage(Manage::AddJson)),
            ("list", Command::Manage(Manage::List)),
            ("get", Command::Manage(Manage::Get)),
            ("remove", Command::Manage(Manage::Remove)),
            ("test", Command::Manage(Manage::Test)),
            ("enable", Command::Act(Action::Enable)),
            ("disable", Command::Act(Action::Disable)),
            ("start", Command::Act(Action::Start)),
            ("kill", Command::Act(Action::Kill)),
            ("auth-start", Command::Act(Action::AuthStart)),
            ("auth-complete", Command::Act(Action::AuthComplete)),
            ("auth-poll", Command::Act(Action::AuthPoll)),
            ("auth-cancel", Command::Act(Action::AuthCancel)),
            ("auth-logout", Command::Act(Action::AuthLogout)),
        ] {
            assert_eq!(Command::parse(word).unwrap(), command);
        }
        assert_eq!(
            Command::parse("auth-other").unwrap_err().to_string(),
            "Unknown MCP command"
        );
        for word in ["user", "local", "project", "session"] {
            assert_eq!(Scope::parse(word).unwrap().name(), word);
        }
        assert_eq!(Scope::User.gateway_name(), "global");
        assert_eq!(
            Scope::parse("global").unwrap_err().to_string(),
            "Invalid scope: global. Must be one of: local, user, project, session"
        );
    }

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
            action(Action::Disable, &args).unwrap(),
            (
                "/v1/mcp/servers/a%2Fb/actions/enable".into(),
                json!({"enabled":false,"scope":"session","target_id":"s1"}),
            )
        );
        assert_eq!(
            action(Action::AuthComplete, &args).unwrap(),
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
