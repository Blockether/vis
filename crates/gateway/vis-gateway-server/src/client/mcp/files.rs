//! The `local` and `project` scopes of `mcp add`, `add-json` and `remove`, as in `claude mcp`.
//! `local` is `.vis/config.yml` of the current directory and `project` is its `.mcp.json`.

use super::{Auth, Scope, Server};
use crate::argument;
use crate::config::NativeConfigFiles;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::{
    fs, io,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_config::{Config, ConfigPaths, ConfigSources, Tier};
use vis_contract::{gateway::McpTransportKind, open::or_default};

pub(super) struct Files {
    root: PathBuf,
    home: PathBuf,
}

fn canonical(name: &str) -> Option<String> {
    vis_gateway_core::mcp::canonical_name(name)
}

fn has(servers: &Map<String, Value>, name: &str) -> bool {
    let wanted = canonical(name);
    servers.keys().any(|key| canonical(key) == wanted)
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

/// The Claude Code entry of a Vis server, in the shape that `claude mcp add` writes.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
enum Entry<'a> {
    Stdio {
        command: &'a str,
        args: &'a [String],
        env: &'a Map<String, Value>,
    },
    Http(Remote<'a>),
    Sse(Remote<'a>),
}

#[derive(Serialize)]
struct Remote<'a> {
    url: &'a str,
    #[serde(skip_serializing_if = "Map::is_empty")]
    headers: &'a Map<String, Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    oauth: Option<Oauth<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Oauth<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    client_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    callback_port: Option<u16>,
}

impl<'a> From<&'a Server> for Entry<'a> {
    fn from(server: &'a Server) -> Self {
        let Auth {
            client_id,
            callback_port,
        } = &server.auth;
        let remote = || Remote {
            url: &server.url,
            headers: &server.headers,
            oauth: (client_id.is_some() || callback_port.is_some()).then_some(Oauth {
                client_id: client_id.as_deref(),
                callback_port: *callback_port,
            }),
        };
        match server.transport {
            McpTransportKind::Stdio => Self::Stdio {
                command: &server.command,
                args: &server.args,
                env: &server.env,
            },
            McpTransportKind::Sse => Self::Sse(remote()),
            McpTransportKind::StreamableHttp => Self::Http(remote()),
        }
    }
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

/// The parts of a config layer that name servers. Another shape names none.
#[derive(Default, Deserialize)]
struct Layer {
    #[serde(default, deserialize_with = "or_default")]
    mcp: Declared,
}

#[derive(Default, Deserialize)]
struct Declared {
    #[serde(default, deserialize_with = "or_default")]
    servers: Map<String, Value>,
}

/// Does this config layer define `name`?
fn declares(layer: &Value, name: &str) -> bool {
    Layer::deserialize(layer).is_ok_and(|layer| has(&layer.mcp.servers, name))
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

    fn mcp_json(&self) -> io::Result<Map<String, Value>> {
        let path = self.mcp_json_path();
        if !path.is_file() {
            return Ok(Map::new());
        }
        serde_json::from_str(&fs::read_to_string(&path)?).map_err(|error| {
            let problem = if error.is_data() {
                "is not a JSON object".into()
            } else {
                format!("is not valid JSON: {error}")
            };
            argument(&format!("{} {problem}", path.display()))
        })
    }

    fn write_mcp_json(&self, value: &Map<String, Value>) -> io::Result<PathBuf> {
        let path = self.mcp_json_path();
        let text = serde_json::to_string_pretty(value).map_err(io::Error::other)?;
        let temp = PathBuf::from(format!("{}.tmp", path.display()));
        fs::write(&temp, format!("{text}\n"))?;
        fs::rename(&temp, &path)?;
        Ok(path)
    }

    /// Does `scope` itself define `name`? For `project`, only `.mcp.json` counts.
    /// `user` is `~/.vis/config.yml` and the `state.yml` of the gateway.
    pub(super) fn defines(&self, scope: Scope, name: &str) -> io::Result<bool> {
        Ok(match scope {
            Scope::Local => declares(self.config()?.layer(Tier::Overlay), name),
            Scope::User => {
                let config = self.config()?;
                declares(config.layer(Tier::GlobalYaml), name)
                    || declares(config.layer(Tier::State), name)
            }
            Scope::Project | Scope::Session => {
                let servers = self.mcp_json()?.remove("mcpServers");
                servers.is_some_and(|servers| servers.as_object().is_some_and(|m| has(m, name)))
            }
        })
    }

    /// Is `name` declared for the project in `vis.yml`, not in `.mcp.json`?
    pub(super) fn in_project_yaml(&self, name: &str) -> io::Result<bool> {
        Ok(declares(self.config()?.layer(Tier::ProjectYaml), name))
    }

    /// Save or, with no `spec`, delete `name` in `scope`. Returns the changed file.
    pub(super) fn write(
        &self,
        scope: Scope,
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
        if scope == Scope::Local {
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
        if let Some(servers) = object(&mut raw, "mcpServers") {
            without(servers, name);
            if let Some(spec) = spec {
                let entry = json!(Entry::from(&Server::read(spec)?));
                servers.insert(name.to_owned(), entry);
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
        let entry = |spec: &Value| json!(Entry::from(&Server::read(spec).unwrap()));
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
