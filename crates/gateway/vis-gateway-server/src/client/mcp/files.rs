//! The `local` and `project` scopes of `mcp add`, `add-json` and `remove`, as in `claude mcp`.
//! `local` is `.vis/config.yml` of the current directory and `project` is its `.mcp.json`.

use super::Scope;
use crate::argument;
use crate::config::NativeConfigFiles;
use serde::Serialize;
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_config::{
    Config, ConfigPaths, ConfigSources, Tier,
    document::{self, Key, Step},
};
use vis_contract::config::{McpRemote, McpServer, McpTransport};

/// The servers of a Vis config.
const SERVERS: [Step<'static>; 2] = [Step::Key(Key::Mcp), Step::Key(Key::Servers)];
/// The servers of `.mcp.json`.
const CLAUDE_SERVERS: [Step<'static>; 1] = [Step::Key(Key::ClaudeServers)];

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

/// The Claude Code entry of a Vis server, in the shape that `claude mcp add` writes.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
enum Entry<'a> {
    Stdio {
        command: &'a str,
        args: &'a [String],
        env: Cow<'a, BTreeMap<String, String>>,
    },
    Http(Remote<'a>),
    Sse(Remote<'a>),
}

#[derive(Serialize)]
struct Remote<'a> {
    url: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    headers: Option<&'a BTreeMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    oauth: Option<Oauth<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Oauth<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    client_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    callback_port: Option<u64>,
}

impl<'a> From<&'a McpServer> for Entry<'a> {
    fn from(server: &'a McpServer) -> Self {
        match &server.transport {
            McpTransport::Stdio(stdio) => Self::Stdio {
                command: &stdio.command,
                args: stdio.args.as_deref().unwrap_or_default(),
                env: stdio.env.as_ref().map_or_else(Cow::default, Cow::Borrowed),
            },
            McpTransport::Sse(remote) => Self::Sse(remote.into()),
            McpTransport::StreamableHttp(remote) => Self::Http(remote.into()),
        }
    }
}

impl<'a> From<&'a McpRemote> for Remote<'a> {
    fn from(remote: &'a McpRemote) -> Self {
        let oauth = remote.auth.as_ref().map(|auth| Oauth {
            client_id: auth.client_id.as_deref(),
            callback_port: auth.callback_port,
        });
        Self {
            url: &remote.url,
            headers: remote.headers.as_ref().filter(|rows| !rows.is_empty()),
            oauth: oauth.filter(|auth| auth.client_id.is_some() || auth.callback_port.is_some()),
        }
    }
}

/// Put `spec` under `mcp.servers.<name>` of a config, or remove `name` with no `spec`.
/// An empty server map and an empty `mcp` map are removed. `raw` is the file of the person.
fn save_server(raw: &mut Value, name: &str, spec: Option<&McpServer>) {
    let servers = document::fields_mut(raw, &SERVERS);
    without(servers, name);
    if let Some(spec) = spec {
        servers.insert(name.to_owned(), json!(spec));
    }
    if servers.is_empty() {
        document::remove(raw, &SERVERS);
    }
}

/// Does this config layer of the person define `name`? Another shape names no server.
fn declares(layer: &Value, name: &str) -> bool {
    document::fields(layer, &SERVERS).is_some_and(|servers| has(servers, name))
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

    /// `.mcp.json` of the person. Other programs also write it, so each unknown key stays.
    fn mcp_json(&self) -> io::Result<Value> {
        let path = self.mcp_json_path();
        if !path.is_file() {
            return Ok(Map::new().into());
        }
        let document = serde_json::from_str::<Map<_, _>>(&fs::read_to_string(&path)?);
        document.map(Value::Object).map_err(|error| {
            let problem = if error.is_data() {
                "is not a JSON object".into()
            } else {
                format!("is not valid JSON: {error}")
            };
            argument(&format!("{} {problem}", path.display()))
        })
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
    pub(super) fn defines(&self, scope: Scope, name: &str) -> io::Result<bool> {
        Ok(match scope {
            Scope::Local => declares(self.config()?.layer(Tier::Overlay), name),
            Scope::User => {
                let config = self.config()?;
                declares(config.layer(Tier::GlobalYaml), name)
                    || declares(config.layer(Tier::State), name)
            }
            Scope::Project | Scope::Session => {
                let document = self.mcp_json()?;
                let servers = document::fields(&document, &CLAUDE_SERVERS);
                servers.is_some_and(|servers| has(servers, name))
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
        spec: Option<&McpServer>,
    ) -> io::Result<PathBuf> {
        if let Some(spec) = spec
            && vis_config::validate_at(&[Key::Mcp.wire(), Key::Servers.wire(), name], json!(spec))
                .is_err()
        {
            return Err(argument(&format!(
                "Invalid MCP server configuration for {name}."
            )));
        }
        if scope == Scope::Local {
            let config = self.config()?;
            Self::block_on(config.update(Tier::Overlay, |raw| save_server(raw, name, spec)))?
                .map_err(|error| config_error(&error))?;
            return Ok(self.overlay_path());
        }
        let mut raw = self.mcp_json()?;
        without(document::fields_mut(&mut raw, &CLAUDE_SERVERS), name);
        if let Some(spec) = spec {
            let place = [Key::ClaudeServers.into(), name.into()];
            document::set(&mut raw, &place, Entry::from(spec));
        }
        self.write_mcp_json(&raw)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn claude_entries_keep_the_claude_mcp_shape() {
        let entry = |spec: &Value| json!(Entry::from(&McpServer::read(spec).unwrap()));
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
