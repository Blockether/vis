//! Commands that manage an MCP server through the selected gateway.
use super::{Endpoint, SLOW, attached, escaped, wire};
use crate::argument;
use hyper::{Method, body::Bytes};
use serde::{
    Deserialize, Serialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Map, Value, json};
use std::io;
use vis_cli::{Arguments, Globals, Mcp, McpAction, McpServers, Name, Output};
use vis_contract::{
    config::{McpServer, McpTransport},
    mcp::{McpAuthFlow, McpAuthStatus, McpServerRow, McpTest, McpTransportKind},
    open::Object,
    settings::SettingScope,
};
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
    servers: Vec<McpServerRow>,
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

    /// The scope that the gateway keeps the server in.
    const fn owner(self) -> SettingScope {
        match self {
            Self::User => SettingScope::Global,
            Self::Local | Self::Project => SettingScope::Project,
            Self::Session => SettingScope::Session,
        }
    }
}

impl std::fmt::Display for Scope {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str(self.name())
    }
}

pub(super) fn execute(globals: &Globals, command: Mcp, args: &Arguments) -> io::Result<Output> {
    let action_name = match command {
        Mcp::Serve => return serve::run(globals, args),
        Mcp::AddFromClaudeDesktop => return desktop::run(globals, args),
        Mcp::Manage(op) => return manage(globals, op, args),
        Mcp::Act(action_name) => action_name,
    };
    let (path, body) = action(action_name, args)?;
    let endpoint = attached(globals, args)?;
    let name = text_arg(args, Name::Name)?;
    let receipt = match action_name {
        McpAction::AuthStart => {
            let flow = post(&endpoint, &path, body)?;
            return Ok(Output::stdout(sign_in_steps(name, &flow)));
        }
        McpAction::AuthComplete | McpAction::AuthPoll => {
            let flow = post(&endpoint, &path, body)?;
            return Ok(Output::stdout(sign_in_state(&flow)));
        }
        McpAction::Enable => format!("Enabled MCP server \"{name}\".\n"),
        McpAction::Disable => format!("Disabled MCP server \"{name}\".\n"),
        McpAction::Start => format!("Started MCP server \"{name}\".\n"),
        McpAction::Kill => {
            format!("Killed MCP server \"{name}\" (held down until started again).\n")
        }
        McpAction::AuthCancel => format!("Cancelled auth flow for \"{name}\".\n"),
        McpAction::AuthLogout => {
            format!("Signed out of MCP server \"{name}\" (tokens forgotten).\n")
        }
    };
    post::<IgnoredAny>(&endpoint, &path, body)?;
    Ok(Output::stdout(receipt))
}

fn manage(globals: &Globals, op: McpServers, args: &Arguments) -> io::Result<Output> {
    let options = match op {
        McpServers::Add => &[
            Name::Scope,
            Name::TargetId,
            Name::Transport,
            Name::Env,
            Name::Header,
            Name::ClientId,
            Name::ClientSecret,
            Name::CallbackPort,
            Name::Db,
        ][..],
        McpServers::AddJson => &[Name::Scope, Name::TargetId, Name::ClientSecret, Name::Db],
        McpServers::Test => &[
            Name::Transport,
            Name::Env,
            Name::Header,
            Name::ClientId,
            Name::Db,
        ],
        McpServers::Get => &[Name::Db],
        McpServers::List | McpServers::Remove => &[Name::Scope, Name::TargetId, Name::Db],
    };
    let parsed = Words::parse(&args.raw, options)?;
    let mut resolved = Arguments::default();
    if let Some(db) = parsed.get(Name::Db) {
        resolved.give(Name::Db, Some(db.into()));
    }
    let (scope, target) = target(&parsed, op)?;
    let query = target.map_or_else(String::new, |id| {
        format!("?scope={}&target_id={}", scope.owner().wire(), escaped(id))
    });
    let list_path = format!("{SERVERS}{query}");
    let name = if op == McpServers::List {
        parsed.no_more(0)?;
        ""
    } else {
        parsed.name()?
    };
    if matches!(op, McpServers::Get | McpServers::Remove) {
        parsed.no_more(1)?;
    }
    let server = match op {
        McpServers::Add | McpServers::Test => Some(parsed.server()?),
        McpServers::AddJson => Some(json_server(&parsed)?),
        McpServers::List | McpServers::Get | McpServers::Remove => None,
    };
    if matches!(
        op,
        McpServers::Add | McpServers::AddJson | McpServers::Remove
    ) {
        let explicit = parsed.get(Name::Scope).is_some();
        if let Some(output) = file_scope(
            globals,
            &resolved,
            op,
            scope,
            explicit,
            name,
            server.as_ref(),
        )? {
            return Ok(output);
        }
    } else if matches!(scope, Scope::Local | Scope::Project) {
        return Err(argument(
            "List and get show the servers of the gateway. Select --scope user or session.",
        ));
    }
    let endpoint = attached(globals, &resolved)?;
    let inventory = || -> io::Result<Vec<McpServerRow>> {
        let Inventory { servers } = endpoint.get(&list_path)?;
        Ok(servers)
    };
    let canonical = vis_gateway_core::mcp::canonical_name(name);
    let is_named = |row: &&McpServerRow| Some(row.name.as_str()) == canonical.as_deref();
    let is_own = |row: &&McpServerRow| target.is_none() || row.source == Some(scope.owner());
    let text = match op {
        McpServers::Test => {
            let McpTest {
                is_connected,
                tools,
                ..
            } = post(
                &endpoint,
                &format!("{SERVERS}/actions/test"),
                wire(&ServerWrite {
                    name,
                    server: server.as_ref(),
                    scope: None,
                    target_id: None,
                }),
            )?;
            format!("connected={is_connected}  tools={}\n", tools.len())
        }
        McpServers::List => inventory_text(&inventory()?, target.is_some()),
        McpServers::Get => {
            let rows = inventory()?;
            let found = rows.iter().find(is_named);
            describe(
                name,
                found.ok_or_else(|| argument(&format!("No MCP server found with name: {name}")))?,
            )
        }
        McpServers::Remove => {
            if inventory()?.iter().find(is_named).filter(is_own).is_none() {
                return Err(argument(&if parsed.get(Name::Scope).is_some() {
                    format!("No MCP server found with name: \"{name}\" in {scope} config")
                } else {
                    format!("No MCP server found with name: \"{name}\"")
                }));
            }
            let path = format!("{SERVERS}/{}{query}", escaped(name));
            endpoint.request::<IgnoredAny>(Method::DELETE, &path, None)?;
            format!("Removed MCP server {name} from {scope} config\n")
        }
        McpServers::Add | McpServers::AddJson => {
            if inventory()?.iter().find(is_named).filter(is_own).is_some() {
                return Err(argument(&format!(
                    "MCP server {name} already exists in {scope} config"
                )));
            }
            let server =
                server.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
            let body = wire(&ServerWrite {
                name,
                server: Some(&server),
                scope: Some(scope.owner()),
                target_id: target,
            });
            post::<IgnoredAny>(&endpoint, SERVERS, body)?;
            added(op, name, scope, &server)
        }
    };
    Ok(Output::stdout(text))
}

fn added(op: McpServers, name: &str, scope: Scope, server: &McpServer) -> String {
    let transport = label(server.kind());
    if op == McpServers::AddJson {
        return format!(
            "Added {} MCP server {name} to {scope} config\n",
            transport.to_lowercase()
        );
    }
    let remote = match &server.transport {
        McpTransport::Stdio(stdio) => {
            return format!(
                "Added stdio MCP server {name} with command: {} to {scope} config\n",
                command_text(&stdio.command, stdio.args.as_deref().unwrap_or_default())
            );
        }
        McpTransport::StreamableHttp(remote) | McpTransport::Sse(remote) => remote,
    };
    let mut out = format!(
        "Added {transport} MCP server {name} with URL: {} to {scope} config\n",
        remote.url
    );
    // Header values can contain credentials. Do not copy them into command output.
    if let Some(headers) = &remote.headers {
        let names: Vec<_> = headers.keys().map(String::as_str).collect();
        out.push_str(&format!("Header names: {}\n", names.join(", ")));
    }
    out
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
    op: McpServers,
    scope: Scope,
    explicit: bool,
    name: &str,
    server: Option<&McpServer>,
) -> io::Result<Option<Output>> {
    if !matches!(scope, Scope::Local | Scope::Project) && (op != McpServers::Remove || explicit) {
        return Ok(None);
    }
    let files = files::Files::new(crate::Options::new(globals, args)?.home)?;
    let modified = |text: String, file: std::path::PathBuf| {
        Some(Output::stdout(format!(
            "{text}File modified: {}\n",
            file.display()
        )))
    };
    if op != McpServers::Remove {
        if files.defines(scope, name)? {
            return Err(argument(&format!(
                "MCP server {name} already exists in {scope} config"
            )));
        }
        let server = server.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
        let file = files.write(scope, name, Some(&json!(server)))?;
        let text = added(op, name, scope, server);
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

fn target<'a>(parsed: &Words<'a>, op: McpServers) -> io::Result<(Scope, Option<&'a str>)> {
    let scope = match parsed.get(Name::Scope) {
        Some(word) => Scope::parse(word)?,
        None if matches!(op, McpServers::Add | McpServers::AddJson) => Scope::Local,
        None => Scope::User,
    };
    let target = parsed.get(Name::TargetId);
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

/// What `add-json` takes: a server of Vis with `type` for its transport.
#[derive(Deserialize)]
struct Pasted {
    #[serde(rename = "type")]
    kind: Option<PastedKind>,
    #[serde(flatten)]
    server: Object,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
enum PastedKind {
    Stdio,
    #[serde(alias = "streamable_http")]
    Http,
    Sse,
}

/// The same server with the name that Vis uses for the transport.
#[derive(Serialize)]
struct Defined<'a> {
    transport: McpTransportKind,
    #[serde(flatten)]
    server: &'a Object,
}

fn json_server(parsed: &Words<'_>) -> io::Result<McpServer> {
    let input = parsed
        .positional
        .get(1)
        .filter(|s| !s.trim().is_empty())
        .ok_or_else(|| argument("Missing required argument 'json'."))?;
    parsed.no_more(2)?;
    let Pasted { kind, server } = serde_json::from_str(input).map_err(|error| {
        if error.is_data() {
            argument("Invalid MCP server configuration: give type stdio, http or sse.")
        } else {
            argument(&format!("Invalid JSON: {error}"))
        }
    })?;
    let transport = match kind {
        // Without a type, the server is a command.
        None | Some(PastedKind::Stdio) => McpTransportKind::Stdio,
        Some(PastedKind::Http) => McpTransportKind::StreamableHttp,
        Some(PastedKind::Sse) => McpTransportKind::Sse,
    };
    let server = &server;
    McpServer::read_exact(&json!(Defined { transport, server })).map_err(|error| {
        let hint = if kind.is_none() {
            " Give type stdio, http or sse."
        } else {
            ""
        };
        argument(&format!("Invalid MCP server configuration: {error}.{hint}"))
    })
}

fn command_text(command: &str, args: &[String]) -> String {
    let words: Vec<_> = std::iter::once(command)
        .chain(args.iter().map(String::as_str))
        .collect();
    words.join(" ")
}

fn connected(row: &McpServerRow, scoped: bool) -> &'static str {
    if row.is_connected {
        "✓ Connected"
    } else if scoped {
        "✗ Not connected"
    } else if !row.enabled {
        "✗ Disabled"
    } else if row.needs_auth == Some(true) {
        "! Needs authentication"
    } else {
        "✗ Failed to connect"
    }
}

fn inventory_text(rows: &[McpServerRow], scoped: bool) -> String {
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
            let args = row.args.as_deref().unwrap_or_default();
            command_text(row.command.as_deref().unwrap_or_default(), args)
        } else {
            let url = row.url.as_deref().unwrap_or_default();
            format!("{url} ({})", label(row.transport))
        };
        let line = format!("{}: {target} - {}", row.name, connected(row, scoped));
        out.push_str(&line);
        if let Some(source) = row.source.filter(|_| scoped) {
            out.push_str(&format!(" ({})", source.wire()));
        }
        out.push('\n');
    }
    out
}

fn describe(name: &str, row: &McpServerRow) -> String {
    use std::fmt::Write as _;
    let transport = label(row.transport).to_lowercase();
    let mut out = format!(
        "{name}:\n  Scope: User config (available in all your projects)\n  Status: {}\n  Type: {transport}\n",
        connected(row, false)
    );
    if row.transport == McpTransportKind::Stdio {
        let args = row.args.as_deref().unwrap_or_default().join(" ");
        let command = row.command.as_deref().unwrap_or_default();
        let _ = writeln!(out, "  Command: {command}\n  Args: {args}");
    } else {
        let _ = writeln!(out, "  URL: {}", row.url.as_deref().unwrap_or_default());
    }
    if row.needs_auth == Some(true) {
        let _ = writeln!(out, "\nTo sign in, run: vis-agent mcp auth-start {name}");
    }
    let _ = writeln!(
        out,
        "\nTo remove this server, run: vis-agent mcp remove \"{name}\" -s user"
    );
    out
}

fn text_arg(args: &Arguments, name: Name) -> io::Result<&str> {
    args.value(name)
        .filter(|value| !value.trim().is_empty())
        .ok_or_else(|| {
            argument(&format!(
                "A {} is required.",
                name.text().to_ascii_uppercase()
            ))
        })
}

/// A server to save in a scope, or to test when it has no scope.
#[derive(Serialize)]
struct ServerWrite<'a> {
    name: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    server: Option<&'a McpServer>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<SettingScope>,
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
    scope: Option<SettingScope>,
}

/// A step of a sign-in that runs.
#[derive(Serialize)]
struct SignIn<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    flow_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input: Option<&'a str>,
}

fn action(op: McpAction, args: &Arguments) -> io::Result<(String, Bytes)> {
    let name = escaped(text_arg(args, Name::Name)?);
    let root = format!("{SERVERS}/{name}");
    let (step, has_flow, has_input) = match op {
        McpAction::Enable | McpAction::Disable => {
            let scope = args.value(Name::Scope).map(|word| {
                SettingScope::from_wire(word)
                    .ok_or_else(|| argument(&format!("Invalid scope: {word}")))
            });
            let body = Enable {
                enabled: op == McpAction::Enable,
                target_id: args.value(Name::TargetId),
                scope: scope.transpose()?,
            };
            if body.target_id.is_some() && body.scope.is_none() {
                return Err(argument("--target-id requires --scope"));
            }
            return Ok((format!("{root}/actions/enable"), wire(&body)));
        }
        McpAction::Start => return Ok((format!("{root}/actions/start"), wire(&Empty {}))),
        McpAction::Kill => return Ok((format!("{root}/actions/kill"), wire(&Empty {}))),
        McpAction::AuthStart => ("start", false, false),
        McpAction::AuthComplete => ("complete", true, true),
        McpAction::AuthPoll => ("poll", true, false),
        McpAction::AuthCancel => ("cancel", true, false),
        McpAction::AuthLogout => ("logout", false, false),
    };
    let body = SignIn {
        flow_id: has_flow.then(|| text_arg(args, Name::FlowId)).transpose()?,
        input: has_input.then(|| text_arg(args, Name::Input)).transpose()?,
    };
    Ok((format!("{root}/auth/{step}"), wire(&body)))
}

fn post<T: DeserializeOwned>(endpoint: &Endpoint, path: &str, body: Bytes) -> io::Result<T> {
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
             "status":"connected", "is_managed":true, "tools":2, "command":"npx", "args":["-y","files"],
             "source":"session"},
            {"name":"docs", "transport":"streamable_http", "enabled":true, "is_connected":false,
             "status":"disconnected", "is_managed":true, "tools":0, "url":"http://127.0.0.1/mcp",
             "needs_auth":true, "source":"global"}
        ]);
        let rows = Vec::<McpServerRow>::deserialize(rows).unwrap();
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
    fn a_scope_is_one_of_four_words() {
        for word in ["user", "local", "project", "session"] {
            assert_eq!(Scope::parse(word).unwrap().name(), word);
        }
        assert_eq!(
            Scope::parse("global").unwrap_err().to_string(),
            "Invalid scope: global. Must be one of: local, user, project, session"
        );
    }

    #[test]
    fn auth_and_scoped_toggles_keep_the_gateway_request_shape() {
        let mut args = Arguments::default();
        for (name, value) in [
            (Name::Name, "a/b"),
            (Name::Scope, "session"),
            (Name::TargetId, "s1"),
            (Name::FlowId, "flow"),
            (Name::Input, "local-code"),
        ] {
            args.give(name, Some(value.into()));
        }
        let action = |op| {
            let (path, body) = action(op, &args).unwrap();
            (path, serde_json::from_slice::<Value>(&body).unwrap())
        };
        assert_eq!(
            action(McpAction::Disable),
            (
                "/v1/mcp/servers/a%2Fb/actions/enable".into(),
                json!({"enabled":false,"scope":"session","target_id":"s1"}),
            )
        );
        assert_eq!(
            action(McpAction::AuthComplete),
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
