//! `mcp add-from-claude-desktop`: import the MCP servers of Claude Desktop.

use super::{SERVERS, Words, files::Files, post};
use crate::argument;
use serde::{Deserialize, de::IgnoredAny};
use serde_json::{Map, Value, json};
use std::{
    collections::HashSet,
    env, fs,
    io::{self, BufRead, IsTerminal, Write},
    path::PathBuf,
};
use vis_cli::{Arguments, Globals, Output};
use vis_contract::open::or_default;

/// The configuration file of Claude Desktop on this operating system.
fn desktop_file() -> PathBuf {
    let home = PathBuf::from(
        env::var_os("HOME")
            .or_else(|| env::var_os("USERPROFILE"))
            .unwrap_or_default(),
    );
    let name = "claude_desktop_config.json";
    if cfg!(target_os = "macos") {
        home.join("Library/Application Support/Claude").join(name)
    } else if cfg!(windows) {
        env::var_os("APPDATA")
            .map_or_else(|| home.join("AppData").join("Roaming"), PathBuf::from)
            .join("Claude")
            .join(name)
    } else {
        home.join(".config/Claude").join(name)
    }
}

/// The part of the Claude Desktop configuration that Vis reads.
#[derive(Default, Deserialize)]
struct Desktop {
    /// Each definition, as Claude Desktop writes it.
    #[serde(default, rename = "mcpServers", deserialize_with = "or_default")]
    servers: Map<String, Value>,
}

/// The configuration in the file, or an empty one when the file does not exist.
fn read(path: &std::path::Path) -> io::Result<Desktop> {
    if !path.is_file() {
        return Ok(Desktop::default());
    }
    let config: Map<String, Value> =
        serde_json::from_str(&fs::read_to_string(path)?).map_err(|error| {
            let problem = if error.is_data() {
                "does not hold a JSON object".into()
            } else {
                format!("is not valid JSON: {error}")
            };
            argument(&format!("{} {problem}", path.display()))
        })?;
    Desktop::deserialize(config).map_err(io::Error::other)
}

/// The numbers of a selection answer. Separators are commas and white space; a
/// leading separator gives one empty number, as the split in Vis does.
fn selection(answer: &str, names: &[String]) -> io::Result<Vec<String>> {
    let separator = |c: char| c == ',' || c.is_whitespace();
    let mut words: Vec<&str> = answer.split(separator).filter(|w| !w.is_empty()).collect();
    if answer.starts_with(separator) {
        words.insert(0, "");
    }
    let mut chosen: Vec<String> = Vec::new();
    for word in words {
        let name = word
            .parse::<usize>()
            .ok()
            .and_then(|n| n.checked_sub(1))
            .and_then(|i| names.get(i))
            .ok_or_else(|| argument(&format!("No server has the number {word}.")))?;
        if !chosen.contains(name) {
            chosen.push(name.clone());
        }
    }
    Ok(chosen)
}

/// The names that the person selects in a terminal; every name without a terminal.
fn choose(names: Vec<String>) -> io::Result<Vec<String>> {
    if !(io::stdin().is_terminal() && io::stdout().is_terminal()) {
        return Ok(names);
    }
    let mut out = io::stdout().lock();
    writeln!(out, "Found {} MCP servers in Claude Desktop:", names.len())?;
    for (i, name) in (1..).zip(&names) {
        writeln!(out, "  {i}. {name}")?;
    }
    write!(
        out,
        "Servers to import (numbers such as 1,3; Enter imports all): "
    )?;
    out.flush()?;
    let mut answer = String::new();
    io::stdin().lock().read_line(&mut answer)?;
    let answer = answer.trim();
    if answer.is_empty() {
        Ok(names)
    } else {
        selection(answer, &names)
    }
}

/// `name`, or `name_1`, `name_2` as in Claude Code when `taken` says it is used.
fn free_name(name: &str, mut taken: impl FnMut(&str) -> io::Result<bool>) -> io::Result<String> {
    if !taken(name)? {
        return Ok(name.to_owned());
    }
    for n in 1_u64.. {
        let candidate = format!("{name}_{n}");
        if !taken(&candidate)? {
            return Ok(candidate);
        }
    }
    Err(argument(&format!("No free name for MCP server {name}.")))
}

/// The canonical names that a session scope itself defines.
fn remote_names(
    endpoint: &super::Endpoint,
    scope: &str,
    gateway_scope: &str,
    id: &str,
) -> io::Result<HashSet<Option<String>>> {
    let path = format!(
        "{SERVERS}?scope={gateway_scope}&target_id={}",
        super::escaped(id)
    );
    let super::Inventory { servers } = endpoint.get(&path)?;
    let own = servers.iter().filter(|row| row.source == scope);
    Ok(own
        .map(|row| vis_gateway_core::mcp::canonical_name(&row.name))
        .collect())
}

/// Save a server in a scope of the gateway after the checks of Vis.
fn save(
    endpoint: &super::Endpoint,
    name: &str,
    spec: &Value,
    scope: &str,
    target: Option<&str>,
) -> io::Result<()> {
    if vis_config::validate(&json!({"mcp": {"servers": {name: spec}}})).is_err() {
        return Err(argument(&format!(
            "Invalid MCP server configuration for {name}."
        )));
    }
    let body = json!({"name":name,"server":spec,"scope":scope,"target_id":target});
    post::<IgnoredAny>(endpoint, SERVERS, body).map(drop)
}

pub(super) fn run(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let parsed = Words::parse(&args.raw, &["scope", "target-id", "db"])?;
    let mut resolved = Arguments::default();
    if let Some(db) = parsed.get("db") {
        resolved.values.insert("db", Some(db.into()));
    }
    parsed.no_more(0)?;
    let (scope, target) = super::target(&parsed, "add")?;
    let Desktop { servers: entries } = read(&desktop_file())?;
    if entries.is_empty() {
        return Ok(Output::stdout(
            "No MCP servers found in Claude Desktop configuration or configuration file does not exist.\n",
        ));
    }
    let mut names: Vec<String> = entries.keys().cloned().collect();
    names.sort();
    let chosen = choose(names)?;
    let files = Files::new(crate::Options::new(globals, &resolved)?.home)?;
    let in_files = matches!(scope, "local" | "project" | "user");
    let endpoint = if matches!(scope, "local" | "project") {
        None
    } else {
        Some(super::attached(globals, &resolved)?)
    };
    let gateway_scope = if scope == "user" { "global" } else { scope };
    let canonical = vis_gateway_core::mcp::canonical_name;
    let mut taken = match (&endpoint, target) {
        (Some(endpoint), Some(id)) => remote_names(endpoint, scope, gateway_scope, id)?,
        _ => HashSet::new(),
    };
    let host = crate::config::NativeConfigFiles::default();
    let mut output = Output::default();
    let mut imported = 0_usize;
    for original in chosen {
        let spec = entries
            .get(&original)
            .and_then(|entry| vis_config::mcp_json_spec(entry, &host));
        let Some(spec) = spec else {
            output.stderr.push_str(&format!(
                "Skipped {original}: Vis cannot use its configuration.\n"
            ));
            continue;
        };
        let name = free_name(&original, |name| {
            Ok(taken.contains(&canonical(name)) || (in_files && files.defines(scope, name)?))
        })?;
        match &endpoint {
            None => drop(files.write(scope, &name, Some(&spec))?),
            Some(endpoint) => save(endpoint, &name, &spec, gateway_scope, target)?,
        }
        taken.insert(canonical(&name));
        imported = imported.saturating_add(1);
    }
    output.stdout = format!("Successfully imported {imported} MCP server(s) to {scope} config.\n");
    Ok(output)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn selection_reads_numbers_like_vis() {
        let names: Vec<String> = ["a", "b", "c"].map(str::to_owned).to_vec();
        assert_eq!(selection("3, 1 3", &names).unwrap(), ["c", "a"]);
        assert_eq!(
            selection("4", &names).unwrap_err().to_string(),
            "No server has the number 4."
        );
        assert_eq!(
            selection(",1", &names).unwrap_err().to_string(),
            "No server has the number ."
        );
        assert_eq!(selection("2,", &names).unwrap(), ["b"]);
    }

    #[test]
    fn free_name_adds_the_claude_code_suffix() {
        let used = ["demo", "demo_1"];
        assert_eq!(
            free_name("demo", |n| Ok(used.contains(&n))).unwrap(),
            "demo_2"
        );
        assert_eq!(free_name("new", |_| Ok(false)).unwrap(), "new");
    }
}
