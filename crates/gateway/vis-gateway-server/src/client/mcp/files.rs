//! The `local` and `project` scopes of `mcp add`, `add-json` and `remove`, as in `claude mcp`.
//! `local` is `.vis/config.yml` of the current directory and `project` is its `.mcp.json`.

use crate::argument;
use crate::config::NativeConfigFiles;
use serde_json::{Map, Value, json};
use std::{
    fs, io,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_config::{Config, ConfigPaths, ConfigSources, Tier};

pub(super) struct Files {
    root: PathBuf,
    home: PathBuf,
}

fn canonical(name: &str) -> Option<String> {
    vis_gateway_core::mcp::canonical_name(name)
}

fn has(servers: &Value, name: &str) -> bool {
    let wanted = canonical(name);
    servers
        .as_object()
        .is_some_and(|map| map.keys().any(|key| canonical(key) == wanted))
}

/// Remove `name` from a server map; keys match by their canonical name.
fn without(servers: &mut Map<String, Value>, name: &str) {
    let wanted = canonical(name);
    servers.retain(|key, _| canonical(key) != wanted);
}

/// The object at `key`, made empty when it is absent or not an object.
fn object<'a>(map: &'a mut Map<String, Value>, key: &str) -> Option<&'a mut Map<String, Value>> {
    let entry = map.entry(key).or_insert_with(|| json!({}));
    if !entry.is_object() {
        *entry = json!({});
    }
    entry.as_object_mut()
}

/// The Claude Code entry of a Vis server spec, in the shape that `claude mcp add` writes.
fn entry(spec: &Value) -> Value {
    if at(spec, "transport") == "stdio" {
        return json!({
            "type": "stdio",
            "command": at(spec, "command"),
            "args": at(spec, "args").as_array().cloned().unwrap_or_default(),
            "env": at(spec, "env").as_object().cloned().unwrap_or_default(),
        });
    }
    let kind = if at(spec, "transport") == "sse" {
        "sse"
    } else {
        "http"
    };
    let mut out = json!({"type": kind, "url": at(spec, "url")});
    if at(spec, "headers")
        .as_object()
        .is_some_and(|h| !h.is_empty())
    {
        put(&mut out, "headers", at(spec, "headers").clone());
    }
    let mut oauth = Map::new();
    if let Some(id) = at(spec, "auth").get("client_id").filter(|v| !v.is_null()) {
        oauth.insert("clientId".into(), id.clone());
    }
    if let Some(port) = at(spec, "auth")
        .get("callback_port")
        .filter(|v| !v.is_null())
    {
        oauth.insert("callbackPort".into(), port.clone());
    }
    if !oauth.is_empty() {
        put(&mut out, "oauth", Value::Object(oauth));
    }
    out
}

/// Put `spec` under `mcp.servers.<name>` of a config, or remove `name` with no `spec`.
/// An empty server map and an empty `mcp` map are removed.
fn save_server(raw: &mut Value, name: &str, spec: Option<&Value>) -> Option<()> {
    let top = raw.as_object_mut()?;
    let servers = object(object(top, "mcp")?, "servers")?;
    without(servers, name);
    if let Some(spec) = spec {
        servers.insert(name.to_owned(), spec.clone());
    }
    if !servers.is_empty() {
        return Some(());
    }
    let mcp = object(top, "mcp")?;
    mcp.remove("servers");
    if mcp.is_empty() {
        top.remove("mcp");
    }
    Some(())
}

static NULL: Value = Value::Null;

/// The field `key` of an object, or null.
fn at<'a>(value: &'a Value, key: &str) -> &'a Value {
    value.get(key).unwrap_or(&NULL)
}

/// Set the field `key` of an object. Other values do not change.
fn put(value: &mut Value, key: &str, item: impl Into<Value>) {
    if let Some(map) = value.as_object_mut() {
        map.insert(key.to_owned(), item.into());
    }
}

fn config_error(error: &vis_config::ConfigError) -> io::Error {
    io::Error::other(error.to_string())
}

impl Files {
    pub(super) fn new(home: PathBuf) -> io::Result<Self> {
        Ok(Self {
            root: std::env::current_dir()?.canonicalize()?,
            home,
        })
    }

    fn text(path: &Path) -> io::Result<String> {
        path.to_str()
            .map(str::to_owned)
            .ok_or_else(|| argument("Use a UTF-8 path."))
    }

    fn block_on<T>(future: impl Future<Output = T>) -> io::Result<T> {
        Ok(tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?
            .block_on(future))
    }

    fn config(&self) -> io::Result<Config> {
        let paths = ConfigPaths {
            home: Self::text(&self.home)?,
            root: Some(Self::text(&self.root)?),
        };
        let files = Arc::new(NativeConfigFiles::default());
        Self::block_on(Config::read(files, paths, ConfigSources::default()))?
            .map_err(|error| config_error(&error))
    }

    fn overlay_path(&self) -> PathBuf {
        let dir = self.root.join(".vis");
        ["config.yml", "config.yaml"]
            .into_iter()
            .map(|name| dir.join(name))
            .find(|path| path.exists())
            .unwrap_or_else(|| dir.join("config.yml"))
    }

    fn mcp_json_path(&self) -> PathBuf {
        self.root.join(".mcp.json")
    }

    fn mcp_json(&self) -> io::Result<Value> {
        let path = self.mcp_json_path();
        if !path.is_file() {
            return Ok(json!({}));
        }
        let value: Value = serde_json::from_str(&fs::read_to_string(&path)?)
            .map_err(|error| argument(&format!("{} is not valid JSON: {error}", path.display())))?;
        if !value.is_object() {
            return Err(argument(&format!(
                "{} is not a JSON object",
                path.display()
            )));
        }
        Ok(value)
    }

    fn write_mcp_json(&self, value: &Value) -> io::Result<PathBuf> {
        let path = self.mcp_json_path();
        let text = serde_json::to_string_pretty(value).map_err(io::Error::other)?;
        let temp = PathBuf::from(format!("{}.tmp", path.display()));
        fs::write(&temp, format!("{text}\n"))?;
        fs::rename(&temp, &path)?;
        Ok(path)
    }

    /// Does `scope` itself define `name`? For `project`, only `.mcp.json` counts.
    /// `user` is `~/.vis/config.yml` and the `state.yml` of the gateway.
    pub(super) fn defines(&self, scope: &str, name: &str) -> io::Result<bool> {
        let servers =
            |config: &Config, tier| has(at(at(config.layer(tier), "mcp"), "servers"), name);
        Ok(match scope {
            "local" => servers(&self.config()?, Tier::Overlay),
            "user" => {
                let config = self.config()?;
                servers(&config, Tier::GlobalYaml) || servers(&config, Tier::State)
            }
            _ => has(at(&self.mcp_json()?, "mcpServers"), name),
        })
    }

    /// Is `name` declared for the project in `vis.yml`, not in `.mcp.json`?
    pub(super) fn in_project_yaml(&self, name: &str) -> io::Result<bool> {
        Ok(has(
            at(
                at(self.config()?.layer(Tier::ProjectYaml), "mcp"),
                "servers",
            ),
            name,
        ))
    }

    /// Save or, with no `spec`, delete `name` in `scope`. Returns the changed file.
    pub(super) fn write(
        &self,
        scope: &str,
        name: &str,
        spec: Option<&Value>,
    ) -> io::Result<PathBuf> {
        if let Some(spec) = spec
            && vis_config::validate(&json!({"mcp": {"servers": {name: spec}}})).is_err()
        {
            return Err(argument(&format!(
                "Invalid MCP server configuration for {name}."
            )));
        }
        if scope == "local" {
            let config = self.config()?;
            Self::block_on(config.update(Tier::Overlay, |raw| {
                if !raw.is_object() {
                    *raw = json!({});
                }
                let _ = save_server(raw, name, spec);
            }))?
            .map_err(|error| config_error(&error))?;
            return Ok(self.overlay_path());
        }
        let mut raw = self.mcp_json()?;
        if let Some(servers) = raw
            .as_object_mut()
            .and_then(|top| object(top, "mcpServers"))
        {
            without(servers, name);
            if let Some(spec) = spec {
                servers.insert(name.to_owned(), entry(spec));
            }
        }
        self.write_mcp_json(&raw)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn claude_entries_keep_the_claude_mcp_shape() {
        assert_eq!(
            entry(&json!({"transport":"stdio","command":"npx","args":["-y","x"]})),
            json!({"type":"stdio","command":"npx","args":["-y","x"],"env":{}})
        );
        assert_eq!(
            entry(&json!({"transport":"streamable_http","url":"https://h/mcp",
                "headers":{"A":"b"},"auth":{"client_id":"c","callback_port":8080}})),
            json!({"type":"http","url":"https://h/mcp","headers":{"A":"b"},
                "oauth":{"clientId":"c","callbackPort":8080}})
        );
        assert_eq!(
            entry(&json!({"transport":"sse","url":"https://h/sse"})),
            json!({"type":"sse","url":"https://h/sse"})
        );
    }
}
