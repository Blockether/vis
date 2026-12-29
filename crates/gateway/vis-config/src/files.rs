use crate::{Problem, ProviderConfig, schema::removed_runtime_setting, validate, validate_at};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::BTreeMap,
    fmt,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_codec::{future::BoxFuture, lock::Lock};
use vis_contract::foreign;

pub(crate) const ROUTER_KEYS: [&str; 4] = [
    "default_provider",
    "default_model",
    "fallback_provider",
    "fallback_model",
];
pub(crate) const GLOBAL_FILES: [&str; 4] = ["config.yml", "config.yaml", "vis.yml", "vis.yaml"];
pub(crate) const PROJECT_FILES: [&str; 2] = ["vis.yml", "vis.yaml"];
pub(crate) const OVERLAY_FILES: [&str; 2] = ["config.yml", "config.yaml"];
pub(crate) const STATE_FILE: [&str; 1] = ["state.yml"];
const MCP_FILE: [&str; 1] = [".mcp.json"];

pub type ConfigFuture<'a, T> = BoxFuture<'a, Result<T, ConfigError>>;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ConfigError {
    Io,
    Conflict,
    Alias,
    NoRoot,
    Disabled,
    Invalid {
        path: String,
        problems: Vec<Problem>,
    },
}

impl fmt::Display for ConfigError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io => out.write_str("Cannot read or write the configuration"),
            Self::Conflict => out.write_str(
                "Settings changed in another client. Review the latest values before applying.",
            ),
            Self::Alias => out.write_str("Project settings cannot alias the global configuration"),
            Self::NoRoot => out.write_str("Project has no root"),
            Self::Disabled => out.write_str("This session does not use this configuration source"),
            Self::Invalid { path, problems } => {
                write!(out, "Invalid Vis configuration in {path}")?;
                if !problems.is_empty() {
                    out.write_str(":")?;
                }
                for problem in problems {
                    write!(out, "\n  - {}: {}", problem.path, problem.message)?;
                }
                Ok(())
            }
        }
    }
}
impl std::error::Error for ConfigError {}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tier {
    #[default]
    GlobalYaml,
    State,
    ProjectYaml,
    Overlay,
}

/// The two switches that change which config files a session reads.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ConfigSources {
    pub global: bool,
    pub project: bool,
}
pub const SESSION_SOURCES: &str = "launch:config_sources";

impl ConfigSources {
    pub fn from_saved(value: Option<&Value>) -> Self {
        let Some(items) = value.and_then(Value::as_array) else {
            return Self::default();
        };
        Self {
            global: items.iter().any(|item| item == "global"),
            project: items.iter().any(|item| item == "project"),
        }
    }
}

impl Default for ConfigSources {
    fn default() -> Self {
        Self {
            global: true,
            project: true,
        }
    }
}

/// A folder with configuration files: `base`, or the folder `below` in it.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Folder<'a> {
    base: &'a str,
    below: Option<&'static str>,
}

impl<'a> Folder<'a> {
    pub(crate) fn new(base: &'a str) -> Self {
        Self { base, below: None }
    }

    /// The folder of the overlay in the project folder `root`.
    pub(crate) fn overlay(root: &'a str) -> Self {
        Self {
            base: root,
            below: Some(".vis"),
        }
    }

    /// The path of the folder, with room for the name of a file.
    fn path(self) -> PathBuf {
        let mut path = PathBuf::with_capacity(self.base.len().saturating_add(24));
        path.extend([Some(self.base), self.below].into_iter().flatten());
        path
    }

    pub(crate) fn join(self, name: &str) -> String {
        self.path().join(name).to_string_lossy().into_owned()
    }

    /// Whether `path` is the file `name` in this folder.
    fn holds(self, path: &str, name: &str) -> bool {
        Path::new(path)
            .strip_prefix(self.base)
            .is_ok_and(|rest| rest.iter().eq(self.below.into_iter().chain([name])))
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConfigPaths {
    pub home: String,
    pub root: Option<String>,
}
impl ConfigPaths {
    /// Each folder and the names that can hold configuration in it.
    fn folders(&self) -> impl Iterator<Item = (Folder<'_>, &'static [&'static str])> {
        let home = Folder::new(&self.home);
        let project = self.root.as_deref().map(|root| {
            [
                (Folder::new(root), PROJECT_FILES.as_slice()),
                (Folder::new(root), &MCP_FILE),
                (Folder::overlay(root), &OVERLAY_FILES),
            ]
        });
        [(home, GLOBAL_FILES.as_slice()), (home, &STATE_FILE)]
            .into_iter()
            .chain(project.into_iter().flatten())
    }

    /// Calls `visit` with the path of each file that can hold configuration. The paths share
    /// one buffer, because each read of the settings asks for the stamp of all files.
    pub fn each(&self, mut visit: impl FnMut(&Path)) {
        for (folder, names) in self.folders() {
            let mut path = folder.path();
            for name in names {
                path.push(name);
                visit(&path);
                path.pop();
            }
        }
    }

    fn state_file(&self) -> String {
        Folder::new(&self.home).join(STATE_FILE[0])
    }

    pub fn overlay_dir(&self) -> Option<PathBuf> {
        let root = self.root.as_deref()?;
        Some(Folder::overlay(root).path())
    }
}

/// Host input. Writes compare the original UTF-8 text, not the decoded values.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct FileSet {
    pub text: BTreeMap<String, String>,
    pub overlay_alias: bool,
}

impl FileSet {
    /// The path and the text of the file `name` in `folder`.
    pub(crate) fn file(&self, folder: Folder<'_>, name: &str) -> Option<(&str, &str)> {
        self.text
            .iter()
            .find(|(path, _)| folder.holds(path, name))
            .map(|(path, text)| (path.as_str(), text.as_str()))
    }
}

impl fmt::Debug for FileSet {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("FileSet")
            .field("paths", &self.text.keys())
            .field("overlay_alias", &self.overlay_alias)
            .finish()
    }
}

/// An atomic replacement or removal, conditional on the read set.
#[derive(Clone, PartialEq, Eq)]
pub struct FileEdit {
    pub path: String,
    pub text: Option<String>,
}
impl fmt::Debug for FileEdit {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("FileEdit")
            .field("path", &self.path)
            .field("remove", &self.text.is_none())
            .finish()
    }
}

/// Hosts read a snapshot and compare it under a lock before writing.
pub trait ConfigFiles: Send + Sync {
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, Arc<FileSet>>;
    fn write(
        &self,
        paths: ConfigPaths,
        expected: Arc<FileSet>,
        edit: FileEdit,
    ) -> ConfigFuture<'_, ()>;
    /// Decode configuration text as YAML.
    fn parse(&self, text: &str) -> Option<Value> {
        crate::yaml::read(text)
    }
    /// Encode a state file as YAML.
    fn format(&self, value: &Value) -> String {
        crate::yaml::write(value)
    }
    fn env(&self, _name: &str) -> Option<String> {
        None
    }
}

/// In-memory files for an offline host or a test.
#[derive(Debug, Default)]
pub struct MemoryConfigFiles {
    pub values: Lock<FileSet>,
    pub environment: Lock<BTreeMap<String, String>>,
}
impl ConfigFiles for MemoryConfigFiles {
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, Arc<FileSet>> {
        Box::pin(async move {
            let files = self.values.lock();
            let is_read = |path: &str| {
                paths
                    .folders()
                    .any(|(folder, names)| names.iter().any(|name| folder.holds(path, name)))
            };
            let text = files.text.iter().filter(|(path, _)| is_read(path));
            Ok(Arc::new(FileSet {
                text: text.map(|(p, text)| (p.clone(), text.clone())).collect(),
                overlay_alias: files.overlay_alias
                    || paths
                        .overlay_dir()
                        .is_some_and(|dir| dir == Path::new(&paths.home)),
            }))
        })
    }
    fn write(
        &self,
        paths: ConfigPaths,
        expected: Arc<FileSet>,
        edit: FileEdit,
    ) -> ConfigFuture<'_, ()> {
        Box::pin(async move {
            if self.read(paths).await? != expected {
                return Err(ConfigError::Conflict);
            }
            let mut files = self.values.lock();
            if let Some(text) = edit.text {
                files.text.insert(edit.path, text);
            } else {
                files.text.remove(&edit.path);
            }
            Ok(())
        })
    }
    fn env(&self, name: &str) -> Option<String> {
        self.environment.lock().get(name).cloned()
    }
}

/// One unexpanded view of the files. References and comments in authored files stay there.
#[derive(Clone)]
pub struct Config {
    pub(crate) paths: ConfigPaths,
    pub(crate) files: Arc<FileSet>,
    pub(crate) host: Arc<dyn ConfigFiles>,
    pub(crate) sources: ConfigSources,
    layers: [Value; 4],
}
impl fmt::Debug for Config {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Config")
            .field("paths", &self.paths)
            .field("sources", &self.sources)
            .finish_non_exhaustive()
    }
}

fn object() -> Value {
    Value::Object(Map::new())
}
/// The map of one file, with the legacy keys at their new places.
pub(crate) fn read_map(host: &dyn ConfigFiles, text: &str) -> Option<Value> {
    let mut value = host.parse(text)?;
    crate::legacy::migrate(&mut value);
    Some(value)
}
fn first_map(
    host: &dyn ConfigFiles,
    files: &FileSet,
    folder: Folder<'_>,
    names: &[&str],
    active: bool,
) -> Result<Value, ConfigError> {
    for name in names {
        if let Some((path, text)) = files.file(folder, name)
            && let Some(mut map) = read_map(host, text)
        {
            drop_dead_keys(&mut map);
            if active
                && let Some(problem) =
                    removed_runtime_setting(&map, |value| expand_text(value, host, false))
            {
                return Err(ConfigError::Invalid {
                    path: path.to_owned(),
                    problems: vec![problem],
                });
            }
            return Ok(map);
        }
    }
    Ok(object())
}

pub(crate) fn drop_retired(raw: &mut Value) {
    if let Some(entries) = raw
        .pointer_mut("/filesystem/roots")
        .and_then(|v| v.as_array_mut())
    {
        for entry in entries.iter_mut().filter_map(Value::as_object_mut) {
            entry.shift_remove("draft");
        }
    }
    drop_dead_keys(raw);
}

/// The keys that no file can have any more.
pub(crate) const DEAD_KEYS: [&str; 2] = ["turn_limits", "tools"];

pub(crate) fn drop_dead_keys(raw: &mut Value) {
    if let Some(keys) = raw.as_object_mut() {
        for key in DEAD_KEYS {
            keys.shift_remove(key);
        }
    }
}
pub(crate) fn prune_machine(raw: &mut Value) {
    drop_retired(raw);
    let Some(state) = raw.as_object_mut() else {
        return;
    };
    state.shift_remove("environment");
    if state
        .get("vision_memory")
        .is_some_and(|v| validate_at(&["vision_memory"], v.clone()).is_err())
    {
        state.shift_remove("vision_memory");
    }
}

pub(crate) fn deep_merge(left: &mut Value, right: &Value, depth: usize) {
    if right.is_null() {
        return;
    }
    if let (Some(a), Some(b)) = (left.as_object_mut(), right.as_object()) {
        for (k, v) in b {
            if let Some(before) = a.get_mut(k).filter(|_| depth != 1) {
                deep_merge(
                    before,
                    v,
                    if depth == 0 && k == "extensions" {
                        1
                    } else {
                        2
                    },
                );
            } else {
                a.insert(k.clone(), v.clone());
            }
        }
    } else {
        *left = right.clone();
    }
}

impl Config {
    pub async fn read(
        host: Arc<dyn ConfigFiles>,
        paths: ConfigPaths,
        sources: ConfigSources,
    ) -> Result<Self, ConfigError> {
        let files = host.read(paths.clone()).await?;
        let home = Folder::new(&paths.home);
        let mut global = first_map(host.as_ref(), &files, home, &GLOBAL_FILES, sources.global)?;
        let mut state = first_map(host.as_ref(), &files, home, &STATE_FILE, sources.global)?;
        prune_machine(&mut state);
        if !sources.global {
            for v in [&mut global, &mut state]
                .into_iter()
                .filter_map(Value::as_object_mut)
            {
                v.retain(|k, _| {
                    ROUTER_KEYS.contains(&k.as_str()) || k == "providers" || k == "vision_memory"
                });
            }
        }
        let mut project = object();
        let mut overlay = object();
        if sources.project
            && let Some(root) = &paths.root
        {
            let folder = Folder::new(root);
            project = first_map(host.as_ref(), &files, folder, &PROJECT_FILES, true)?;
            if let Some(project) = project.as_object_mut() {
                for key in ROUTER_KEYS {
                    project.shift_remove(key);
                }
            }
            if let Some((_, text)) = files.file(folder, MCP_FILE[0]) {
                merge_mcp(&mut project, text, host.as_ref());
            }
            if !files.overlay_alias {
                let folder = Folder::overlay(root);
                overlay = first_map(host.as_ref(), &files, folder, &OVERLAY_FILES, true)?;
                drop_retired(&mut overlay);
            }
        }
        Ok(Self {
            paths,
            files,
            host,
            sources,
            layers: [global, state, project, overlay],
        })
    }

    pub fn layer(&self, tier: Tier) -> &Value {
        let [global, state, project, overlay] = &self.layers;
        match tier {
            Tier::GlobalYaml => global,
            Tier::State => state,
            Tier::ProjectYaml => project,
            Tier::Overlay => overlay,
        }
    }
    pub fn raw(&self) -> Value {
        let mut raw = object();
        for layer in &self.layers {
            deep_merge(&mut raw, layer, 0);
        }
        raw
    }
    pub fn global_raw(&self) -> Value {
        let mut raw = self.layer(Tier::GlobalYaml).clone();
        deep_merge(&mut raw, self.layer(Tier::State), 0);
        raw
    }
    pub fn project_raw(&self) -> Value {
        let mut raw = self.layer(Tier::ProjectYaml).clone();
        deep_merge(&mut raw, self.layer(Tier::Overlay), 0);
        raw
    }
    pub fn provenance(&self, keys: &[&str]) -> Option<Tier> {
        // A non-map ancestor replaces the entire previous subtree.
        for tier in [
            Tier::Overlay,
            Tier::ProjectYaml,
            Tier::State,
            Tier::GlobalYaml,
        ] {
            let mut current = self.layer(tier);
            for (i, key) in keys.iter().enumerate() {
                if let Some(v) = current.get(key).filter(|v| !v.is_null()) {
                    current = v;
                    if i + 1 == keys.len() {
                        return Some(tier);
                    }
                    if !v.is_object() || (keys.first() == Some(&"extensions") && i == 1) {
                        let rest = keys.get(i + 1..).unwrap_or_default();
                        if rest.iter().try_fold(v, |v, k| v.get(k)).is_some() {
                            return Some(tier);
                        }
                        return None;
                    }
                } else {
                    break;
                }
            }
        }
        None
    }
    /// Interpolation is a read operation only. Writes use the unexpanded layer.
    pub fn expanded(&self) -> Value {
        let mut raw = self.raw();
        expand(&mut raw, self.host.as_ref(), false);
        raw
    }
    /// Select the configured runtime ID or the distribution default.
    pub fn runtime(&self) -> Result<String, Vec<Problem>> {
        let raw = self.raw();
        match raw.get("runtime") {
            None => Ok(crate::distribution_runtime().into()),
            Some(id) => {
                validate_at(&["runtime"], id.clone())?;
                #[expect(clippy::expect_used, reason = "the schema accepts only a string ID")]
                Ok(id.as_str().expect("Validated runtime ID").into())
            }
        }
    }

    pub fn providers(&self) -> ProviderConfig {
        ProviderConfig::read(&self.expanded())
    }

    /// The two provider-level choices that can replace the default setting rows.
    pub fn reasoning_defaults(&self, provider: Option<&str>) -> [Option<String>; 2] {
        self.providers().reasoning_defaults(provider)
    }
    pub fn env(&self, name: &str) -> Option<String> {
        self.host.env(name)
    }

    /// Modify the machine store or project overlay with a read-set check.
    pub async fn update(
        &self,
        tier: Tier,
        edit: impl FnOnce(&mut Value) + Send,
    ) -> Result<(), ConfigError> {
        let mut edit = Some(edit);
        self.update_boxed(tier, &mut |value| {
            if let Some(edit) = edit.take() {
                edit(value);
            }
        })
        .await
    }

    /// The file that an edit of `tier` writes.
    fn written_file(&self, tier: Tier) -> Result<String, ConfigError> {
        match tier {
            Tier::State if self.sources.global => Ok(self.paths.state_file()),
            Tier::Overlay if self.sources.project => {
                if self.files.overlay_alias {
                    return Err(ConfigError::Alias);
                }
                let root = self.paths.root.as_deref().ok_or(ConfigError::NoRoot)?;
                let folder = Folder::overlay(root);
                let mut names = OVERLAY_FILES.iter();
                let known = names.find_map(|name| self.files.file(folder, name));
                Ok(known.map_or_else(
                    || folder.join(OVERLAY_FILES[0]),
                    |(path, _)| path.to_owned(),
                ))
            }
            _ => Err(ConfigError::Disabled),
        }
    }

    pub fn update_boxed<'a>(
        &'a self,
        tier: Tier,
        edit: &'a mut (dyn FnMut(&mut Value) + Send),
    ) -> ConfigFuture<'a, ()> {
        Box::pin(async move {
            let path = self.written_file(tier)?;
            let text = self.files.text.get(&path);
            let mut before = text
                .and_then(|text| read_map(self.host.as_ref(), text))
                .unwrap_or_else(object);
            if tier == Tier::State {
                prune_machine(&mut before);
            } else {
                drop_retired(&mut before);
                validate(&before).map_err(|problems| ConfigError::Invalid {
                    path: path.clone(),
                    problems,
                })?;
            }
            let mut after = before.clone();
            edit(&mut after);
            if tier == Tier::Overlay
                && toggles(&after).is_some_and(Map::is_empty)
                && let Some(after) = after.as_object_mut()
            {
                after.shift_remove("toggles");
            }
            if tier == Tier::State
                && let Some(after) = after.as_object_mut()
            {
                after.shift_remove("environment");
            }
            validate(&after).map_err(|problems| ConfigError::Invalid {
                path: path.clone(),
                problems,
            })?;
            let empty = after.as_object().is_some_and(Map::is_empty);
            if before == after {
                return Ok(());
            }
            let text = (!(tier == Tier::Overlay && empty)).then(|| self.host.format(&after));
            self.host
                .write(
                    self.paths.clone(),
                    self.files.clone(),
                    FileEdit { path, text },
                )
                .await
        })
    }

    /// Rename the older keys in `state.yml`. Vis writes that file, so it moves
    /// them itself. Other keys stay as written. Returns whether it wrote.
    pub async fn migrate_state(&self) -> Result<bool, ConfigError> {
        let path = self.paths.state_file();
        let text = self.files.text.get(&path);
        let Some(written) = text.and_then(|text| self.host.parse(text)) else {
            return Ok(false);
        };
        let mut moved = written.clone();
        crate::legacy::migrate(&mut moved);
        if moved == written {
            return Ok(false);
        }
        let text = Some(self.host.format(&moved));
        self.host
            .write(
                self.paths.clone(),
                self.files.clone(),
                FileEdit { path, text },
            )
            .await?;
        Ok(true)
    }
}

/// The values of the built-in settings in one config file.
pub(crate) fn toggles(raw: &Value) -> Option<&Map<String, Value>> {
    raw.get("toggles")?.as_object()
}

fn expand(value: &mut Value, host: &dyn ConfigFiles, defaults: bool) {
    match value {
        Value::String(text) if text.contains("${") => {
            *text = expand_text(text, host, defaults);
        }
        Value::Object(map) => {
            for item in map.values_mut() {
                expand(item, host, defaults);
            }
        }
        Value::Array(items) => {
            for item in items {
                expand(item, host, defaults);
            }
        }
        _ => (),
    }
}

fn expand_text(mut text: &str, host: &dyn ConfigFiles, defaults: bool) -> String {
    let mut out = String::new();
    while let Some((before, tail)) = text.split_once("${") {
        out.push_str(before);
        let len = super::patterns::identifier_prefix(tail);
        let (name, rest) = tail.split_at(len);
        let found = if name.is_empty() {
            None
        } else if defaults {
            rest.strip_prefix(":-").and_then(|s| s.split_once('}'))
        } else {
            rest.strip_prefix('}').map(|after| ("", after))
        };
        if let Some((fallback, after)) = found {
            match host.env(name) {
                Some(value) if !defaults || !value.trim().is_empty() => out.push_str(&value),
                _ if defaults => out.push_str(fallback),
                _ => {
                    out.push_str("${");
                    out.push_str(name);
                    out.push('}');
                }
            }
            text = after;
        } else {
            out.push_str("${");
            text = tail;
        }
    }
    out.push_str(text);
    out
}

fn scalar(v: &Value) -> String {
    v.as_str().map_or_else(|| v.to_string(), str::to_owned)
}

/// An object whose values become text. `None` when it is empty.
fn strings<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Map<String, Value>>, D::Error> {
    let mut map = foreign::fields(from)?.filter(|map| !map.is_empty());
    for value in map.iter_mut().flat_map(Map::values_mut) {
        *value = Value::String(scalar(value));
    }
    Ok(map)
}

fn arguments<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<String>, D::Error> {
    Ok(foreign::values(from)?.iter().map(scalar).collect())
}

/// One server entry of Claude Code (`.mcp.json`) or Claude Desktop.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ClaudeServer<'a> {
    #[serde(borrow, rename = "type", deserialize_with = "foreign::word")]
    kind: Option<Cow<'a, str>>,
    command: Value,
    #[serde(deserialize_with = "arguments")]
    args: Vec<String>,
    #[serde(deserialize_with = "strings")]
    env: Option<Map<String, Value>>,
    url: Value,
    #[serde(deserialize_with = "strings")]
    headers: Option<Map<String, Value>>,
    #[serde(deserialize_with = "foreign::object")]
    oauth: ClaudeOauth,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct ClaudeOauth {
    #[serde(deserialize_with = "foreign::given")]
    client_id: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    callback_port: Option<Value>,
}

/// The same server as Vis defines it. Nothing has checked the values.
#[derive(Serialize)]
#[serde(tag = "transport", rename_all = "snake_case")]
enum Spec {
    Stdio {
        command: Value,
        #[serde(skip_serializing_if = "Vec::is_empty")]
        args: Vec<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        env: Option<Map<String, Value>>,
    },
    StreamableHttp(RemoteSpec),
    Sse(RemoteSpec),
}

#[derive(Serialize)]
struct RemoteSpec {
    url: Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    headers: Option<Map<String, Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    auth: Option<AuthSpec>,
}

#[derive(Serialize)]
struct AuthSpec {
    #[serde(skip_serializing_if = "Option::is_none")]
    client_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    callback_port: Option<Value>,
}

impl ClaudeServer<'_> {
    fn stdio(self) -> Spec {
        Spec::Stdio {
            command: self.command,
            args: self.args,
            env: self.env,
        }
    }

    fn remote(self) -> RemoteSpec {
        let ClaudeOauth {
            client_id,
            callback_port,
        } = self.oauth;
        let has_auth = client_id.is_some() || callback_port.is_some();
        RemoteSpec {
            url: self.url,
            headers: self.headers,
            auth: has_auth.then(|| AuthSpec {
                client_id: client_id.as_ref().map(scalar),
                callback_port,
            }),
        }
    }
}

/// The Vis server spec of one Claude Code server entry (`.mcp.json` or Claude
/// Desktop), or none when the entry names no transport of Vis. `type` defaults
/// to stdio for a `command` and to Streamable HTTP for a `url`. The spec is not
/// validated.
fn claude_spec(entry: &Value) -> Option<Value> {
    let server: ClaudeServer = foreign::view(entry);
    let spec = match server.kind.as_deref() {
        Some("stdio") => server.stdio(),
        Some("http") => Spec::StreamableHttp(server.remote()),
        Some("sse") => Spec::Sse(server.remote()),
        None if !server.command.is_null() => server.stdio(),
        None if !server.url.is_null() => Spec::StreamableHttp(server.remote()),
        _ => return None,
    };
    Some(json!(spec))
}

/// [`claude_spec`] after the `${NAME:-default}` values of `entry` are expanded
/// from the environment of `host`.
pub fn mcp_json_spec(entry: &Value, host: &dyn ConfigFiles) -> Option<Value> {
    if !entry.is_object() {
        return None;
    }
    let mut entry = entry.clone();
    expand(&mut entry, host, true);
    claude_spec(&entry)
}

/// The servers of `.mcp.json`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ClaudeFile {
    #[serde(rename = "mcpServers", deserialize_with = "foreign::fields")]
    servers: Option<Map<String, Value>>,
}

fn merge_mcp(project: &mut Value, text: &str, host: &dyn ConfigFiles) {
    let Ok::<Value, _>(mut document) = serde_json::from_str(text) else {
        return;
    };
    expand(&mut document, host, true);
    let file: ClaudeFile = foreign::view(&document);
    let mut shared = Map::new();
    for (name, entry) in file.servers.into_iter().flatten() {
        let Some(spec) = claude_spec(&entry) else {
            continue;
        };
        if validate_at(&["mcp", "servers", &name], spec.clone()).is_ok() {
            shared.insert(name, spec);
        }
    }
    let Some(project) = project.as_object_mut().filter(|_| !shared.is_empty()) else {
        return;
    };
    let mcp = project.entry("mcp").or_insert(Value::Null);
    if mcp.is_null() {
        *mcp = object();
    }
    if let Some(mcp) = mcp.as_object_mut() {
        if let Some(configured) = mcp.get("servers").and_then(Value::as_object) {
            shared.extend(configured.clone());
        }
        mcp.insert("servers".into(), Value::Object(shared));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[global_allocator]
    static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;

    #[test]
    fn each_path_of_a_configuration_is_found_in_its_folder() {
        let paths = ConfigPaths {
            home: "/home/.vis/".into(),
            root: Some("/work/ż".into()),
        };
        let mut files = FileSet::default();
        paths.each(|path| {
            let path = path.to_string_lossy().into_owned();
            files.text.insert(path.clone(), path);
        });
        for (folder, names) in paths.folders() {
            for name in names {
                let path = folder.join(name);
                assert_eq!(files.file(folder, name), Some((&*path, &*path)));
                assert!(files.file(folder, "other.yml").is_none());
            }
        }
        let ((), used) = vis_testkit::heap::used(|| paths.each(|_| ()));
        // Each model call reads the settings many times: one buffer for each folder, not one for
        // each path.
        assert_eq!(used.requests, 5);
    }

    #[test]
    fn interpolation_keeps_invalid_and_missing_tokens_and_does_not_recurse() {
        let files = MemoryConfigFiles::default();
        files.environment.lock().extend([
            ("NAME".into(), "${SECOND}".into()),
            ("SECOND".into(), "value".into()),
            ("BLANK".into(), " \u{2003}".into()),
        ]);
        assert_eq!(
            expand_text(
                "${bad-name}/${NAME}/${missing}/${SECOND}/${1}",
                &files,
                false
            ),
            "${bad-name}/${SECOND}/${missing}/value/${1}"
        );
        assert_eq!(
            expand_text(
                "${BLANK:-fallback}/${NAME:-never}/${NONE:-}/${NONE:-${SECOND}}",
                &files,
                true
            ),
            "fallback/${SECOND}//${SECOND}"
        );
    }
}
