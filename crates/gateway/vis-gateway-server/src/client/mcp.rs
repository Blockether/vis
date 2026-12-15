//! Commands that manage an MCP server through the selected gateway.
use super::{Endpoint, attached, history::escaped};
use crate::argument;
use hyper::{Method, body::Bytes};
use serde_json::{Value, json};
use std::{io, time::Duration};
use vis_cli::{Arguments, Globals, Output};

mod desktop;
mod files;
mod serve;
mod words;
use words::Words;

const SERVERS: &str = "/v1/mcp/servers";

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
    let result = post(&endpoint, &path, body)?;
    Ok(Output::stdout(receipt(
        op,
        text_arg(args, "name")?,
        &result,
    )))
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
            "List and get show the servers of the gateway. Select --scope user, group or session.",
        ));
    }
    let endpoint = attached(globals, &resolved)?;
    if op == "test" {
        let result = post(
            &endpoint,
            &format!("{SERVERS}/actions/test"),
            json!({"name":name,"server":spec}),
        )?;
        let connected = result["is_connected"] == true;
        let tools = result["tools"].as_array().map_or(0, Vec::len);
        return Ok(Output::stdout(format!(
            "connected={connected}  tools={tools}\n"
        )));
    }
    let inventory = endpoint.request(Method::GET, &list_path, None)?;
    let rows = inventory["servers"]
        .as_array()
        .ok_or_else(|| argument("The gateway did not return an MCP server list."))?;
    let canonical = vis_gateway_core::mcp::canonical_name(name);
    let found = rows
        .iter()
        .find(|row| row["name"].as_str() == canonical.as_deref());
    let own = found.filter(|row| target.is_none() || row["source"] == scope);
    let text = match op {
        "list" => inventory_text(rows, target.is_some()),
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
            endpoint.request(
                Method::DELETE,
                &format!("{SERVERS}/{}{query}", escaped(name)),
                None,
            )?;
            format!("Removed MCP server {name} from {scope} config\n")
        }
        _ => {
            if own.is_some() {
                return Err(argument(&format!(
                    "MCP server {name} already exists in {scope} config"
                )));
            }
            let spec = spec.ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
            post(
                &endpoint,
                SERVERS,
                json!({"name":name,"server":spec,"scope":gateway_scope,"target_id":target}),
            )?;
            added(op, name, scope, &spec)
        }
    };
    Ok(Output::stdout(text))
}

fn added(op: &str, name: &str, scope: &str, spec: &Value) -> String {
    let transport = transport_label(spec);
    if op == "add-json" {
        format!(
            "Added {} MCP server {name} to {scope} config\n",
            transport.to_lowercase()
        )
    } else if transport == "stdio" {
        format!(
            "Added stdio MCP server {name} with command: {} to {scope} config\n",
            command_text(spec)
        )
    } else {
        let mut out = format!(
            "Added {transport} MCP server {name} with URL: {} to {scope} config\n",
            field(spec, "url")
        );
        // Header values can contain credentials. Do not copy them into command output.
        if let Some(headers) = spec["headers"].as_object() {
            out.push_str(&format!(
                "Header names: {}\n",
                headers.keys().cloned().collect::<Vec<_>>().join(", ")
            ));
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
        return Ok(modified(added(op, name, scope, spec), file));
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
        "group" | "session" if target.is_none_or(|id| id.trim().is_empty()) => Err(argument(
            &format!("Scope {scope} needs --target-id with the {scope} id."),
        )),
        "group" | "session" => Ok((scope, target)),
        "user" | "local" | "project" if target.is_some() => Err(argument(
            "--target-id applies only to --scope group or session.",
        )),
        "user" | "local" | "project" => Ok((scope, None)),
        _ => Err(argument(&format!(
            "Invalid scope: {scope}. Must be one of: local, user, project, group, session"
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

fn transport_label(spec: &Value) -> &'static str {
    match spec["transport"].as_str() {
        Some("stdio") => "stdio",
        Some("sse") => "SSE",
        _ => "HTTP",
    }
}

fn field<'a>(row: &'a Value, key: &str) -> &'a str {
    row[key].as_str().unwrap_or_default()
}

fn command_text(row: &Value) -> String {
    std::iter::once(field(row, "command"))
        .chain(
            row["args"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(Value::as_str),
        )
        .collect::<Vec<_>>()
        .join(" ")
}

fn connected(row: &Value, scoped: bool) -> &'static str {
    if row["is_connected"] == true {
        "✓ Connected"
    } else if scoped {
        "✗ Not connected"
    } else if row["enabled"] == false {
        "✗ Disabled"
    } else if row["needs_auth"] == true {
        "! Needs authentication"
    } else {
        "✗ Failed to connect"
    }
}

fn inventory_text(rows: &[Value], scoped: bool) -> String {
    use std::fmt::Write as _;
    if rows.is_empty() && !scoped {
        return "No MCP servers configured. Use `vis-agent mcp add` to add a server.\n".into();
    }
    let mut out = if scoped {
        String::new()
    } else {
        "Checking MCP server health...\n\n".into()
    };
    for row in rows {
        let transport = transport_label(row);
        let target = if transport == "stdio" {
            command_text(row)
        } else {
            format!("{} ({transport})", field(row, "url"))
        };
        let _ = write!(
            out,
            "{}: {target} - {}",
            field(row, "name"),
            connected(row, scoped)
        );
        if scoped {
            let _ = write!(out, " ({})", field(row, "source"));
        }
        out.push('\n');
    }
    out
}

fn describe(name: &str, row: &Value) -> String {
    use std::fmt::Write as _;
    let transport = transport_label(row).to_lowercase();
    let mut out = format!(
        "{name}:\n  Scope: User config (available in all your projects)\n  Status: {}\n  Type: {transport}\n",
        connected(row, false)
    );
    if transport == "stdio" {
        let args = row["args"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .collect::<Vec<_>>()
            .join(" ");
        let _ = writeln!(out, "  Command: {}\n  Args: {args}", field(row, "command"));
    } else {
        let _ = writeln!(out, "  URL: {}", field(row, "url"));
    }
    if row["needs_auth"] == true {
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

fn action(op: &str, args: &Arguments) -> io::Result<(String, Value)> {
    let name = escaped(text_arg(args, "name")?);
    let root = format!("{SERVERS}/{name}");
    if matches!(op, "enable" | "disable") {
        let mut body = json!({"enabled":op == "enable"});
        let scope = args.value("scope");
        if let Some(id) = args.value("target-id") {
            if scope.is_none() {
                return Err(argument("--target-id requires --scope"));
            }
            body["target_id"] = json!(id);
        }
        if let Some(scope) = scope {
            body["scope"] = json!(scope);
        }
        return Ok((format!("{root}/actions/enable"), body));
    }
    if matches!(op, "start" | "kill") {
        return Ok((format!("{root}/actions/{op}"), json!({})));
    }
    let operation = op
        .strip_prefix("auth-")
        .ok_or_else(|| argument("Unknown MCP command"))?;
    let mut body = json!({});
    if matches!(operation, "complete" | "poll" | "cancel") {
        body["flow_id"] = json!(text_arg(args, "flow-id")?);
    }
    if operation == "complete" {
        body["input"] = json!(text_arg(args, "input")?);
    }
    Ok((format!("{root}/auth/{operation}"), body))
}

fn post(endpoint: &Endpoint, path: &str, body: Value) -> io::Result<Value> {
    let reply = endpoint.raw_request(
        Method::POST,
        path,
        Some(("application/json", Bytes::from(body.to_string()))),
        Duration::from_secs(30),
        2_000_000,
    )?;
    serde_json::from_slice(&reply).map_err(|_| io::Error::other("The gateway did not return JSON."))
}

fn receipt(op: &str, name: &str, reply: &Value) -> String {
    match op {
        "enable" => format!("Enabled MCP server \"{name}\".\n"),
        "disable" => format!("Disabled MCP server \"{name}\".\n"),
        "start" => format!("Started MCP server \"{name}\".\n"),
        "kill" => format!("Killed MCP server \"{name}\" (held down until started again).\n"),
        "auth-cancel" => format!("Cancelled auth flow for \"{name}\".\n"),
        "auth-logout" => format!("Signed out of MCP server \"{name}\" (tokens forgotten).\n"),
        "auth-start" => {
            let get = |key| reply[key].as_str().unwrap_or_default();
            let [url, callback, flow] = [get("url"), get("redirect_uri"), get("flow_id")];
            format!(
                "Step 1. Open this URL in a browser and approve access for \"{name}\":\n  {url}\n\n\
                 Step 2. The provider redirects to a loopback URL ({callback}?code=...).\n\
                 \x20       Copy that FULL redirect URL (it works even if the page shows an error --\n\
                 \x20       the code is in the URL bar) and run:\n\
                 \x20 vis-agent mcp auth-complete {name} --flow-id {flow} --input \"<PASTED_URL>\"\n\n\
                 flow_id={flow}\n"
            )
        }
        _ => {
            let status = reply["status"].as_str().unwrap_or("unknown");
            if status == "error" {
                let message = reply["message"].as_str().unwrap_or("Authorization failed.");
                format!("auth status: {status}\n  {message}\n")
            } else {
                format!("auth status: {status}\n")
            }
        }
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
        assert_eq!(
            receipt("auth-poll", "demo", &json!({"status":"error"})),
            "auth status: error\n  Authorization failed.\n"
        );
    }
}
