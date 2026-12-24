use crate::{Problem, ProviderConfig, schema::removed_runtime_setting, validate};
use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, fmt, path::Path, sync::Arc};
use vis_codec::{future::BoxFuture, lock::Lock};

pub(crate) const ROUTER_KEYS: [&str; 4] = [
    "default_provider",
    "default_model",
    "fallback_provider",
    "fallback_model",
];
pub(crate) const GLOBAL_FILES: [&str; 4] = ["config.yml", "config.yaml", "vis.yml", "vis.yaml"];
pub(crate) const PROJECT_FILES: [&str; 2] = ["vis.yml", "vis.yaml"];
pub(crate) const OVERLAY_FILES: [&str; 2] = ["config.yml", "config.yaml"];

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

pub(crate) fn join(dir: &str, leaf: &str) -> String {
    Path::new(dir).join(leaf).to_string_lossy().into_owned()
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConfigPaths {
    pub home: String,
    pub root: Option<String>,
}
impl ConfigPaths {
    pub fn all(&self) -> Vec<String> {
        let mut paths: Vec<_> = GLOBAL_FILES.map(|f| join(&self.home, f)).into();
        paths.push(join(&self.home, "state.yml"));
        if let Some(root) = &self.root {
            paths.extend(PROJECT_FILES.map(|f| join(root, f)));
            paths.push(join(root, ".mcp.json"));
            paths.extend(OVERLAY_FILES.map(|f| join(&join(root, ".vis"), f)));
        }
        paths
    }
    pub fn overlay_dir(&self) -> Option<String> {
        self.root.as_deref().map(|root| join(root, ".vis"))
    }
}

/// Host input. Writes compare the original UTF-8 text, not the decoded values.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct FileSet {
    pub text: BTreeMap<String, String>,
    pub overlay_alias: bool,
    /// A host can decode YAML outside the gateway. Keys are file paths.
    pub decoded: BTreeMap<String, Value>,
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
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, FileSet>;
    fn write(&self, paths: ConfigPaths, expected: FileSet, edit: FileEdit) -> ConfigFuture<'_, ()>;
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
    fn read(&self, paths: ConfigPaths) -> ConfigFuture<'_, FileSet> {
        Box::pin(async move {
            let mut r = self.values.lock().clone();
            let all = paths.all();
            r.text.retain(|p, _| all.contains(p));
            r.overlay_alias |= paths.overlay_dir().is_some_and(|p| p == paths.home);
            Ok(r)
        })
    }
    fn write(&self, paths: ConfigPaths, expected: FileSet, edit: FileEdit) -> ConfigFuture<'_, ()> {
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
    pub(crate) files: FileSet,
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
pub(crate) fn read_map(host: &dyn ConfigFiles, files: &FileSet, path: &str) -> Option<Value> {
    let mut value = read_as_written(host, files, path)?;
    crate::legacy::migrate(&mut value);
    Some(value)
}
/// The map of one file before the legacy keys move.
pub(crate) fn read_as_written(
    host: &dyn ConfigFiles,
    files: &FileSet,
    path: &str,
) -> Option<Value> {
    let text = files.text.get(path)?;
    files
        .decoded
        .get(path)
        .cloned()
        .or_else(|| host.parse(text))
}
fn first_map(
    host: &dyn ConfigFiles,
    files: &FileSet,
    dir: &str,
    names: &[&str],
    active: bool,
) -> Result<Value, ConfigError> {
    for name in names {
        let path = join(dir, name);
        if let Some(mut map) = read_map(host, files, &path) {
            drop_dead_keys(&mut map);
            if active
                && let Some(problem) =
                    removed_runtime_setting(&map, |value| expand_text(value, host, false))
            {
                return Err(ConfigError::Invalid {
                    path,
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

/// Remove the keys that no file can have any more. Return those that this one had.
pub(crate) fn drop_dead_keys(raw: &mut Value) -> Vec<&'static str> {
    let mut found = Vec::new();
    if raw
        .get_mut("turn_limits")
        .and_then(Value::as_object_mut)
        .is_some_and(|limits| limits.shift_remove("max_tokens").is_some())
    {
        found.push("turn_limits.max_tokens");
    }
    if raw
        .as_object_mut()
        .is_some_and(|keys| keys.shift_remove("tools").is_some())
    {
        found.push("tools");
    }
    found
}
pub(crate) fn prune_machine(raw: &mut Value) {
    drop_retired(raw);
    let Some(state) = raw.as_object_mut() else {
        return;
    };
    state.shift_remove("environment");
    if state
        .get("vision_memory")
        .is_some_and(|v| validate(&json!({"vision_memory":v})).is_err())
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
        let mut global = first_map(
            host.as_ref(),
            &files,
            &paths.home,
            &GLOBAL_FILES,
            sources.global,
        )?;
        let mut state = first_map(
            host.as_ref(),
            &files,
            &paths.home,
            &["state.yml"],
            sources.global,
        )?;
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
            project = first_map(host.as_ref(), &files, root, &PROJECT_FILES, true)?;
            if let Some(project) = project.as_object_mut() {
                for key in ROUTER_KEYS {
                    project.shift_remove(key);
                }
            }
            if let Some(text) = files.text.get(&join(root, ".mcp.json")) {
                merge_mcp(&mut project, text, host.as_ref());
            }
            if !files.overlay_alias {
                overlay = first_map(
                    host.as_ref(),
                    &files,
                    &join(root, ".vis"),
                    &OVERLAY_FILES,
                    true,
                )?;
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
                validate(&json!({"runtime": id}))?;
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

    pub fn update_boxed<'a>(
        &'a self,
        tier: Tier,
        edit: &'a mut (dyn FnMut(&mut Value) + Send),
    ) -> ConfigFuture<'a, ()> {
        Box::pin(async move {
            let path = match tier {
                Tier::State if self.sources.global => join(&self.paths.home, "state.yml"),
                Tier::Overlay if self.sources.project => {
                    if self.files.overlay_alias {
                        return Err(ConfigError::Alias);
                    }
                    let dir = self.paths.overlay_dir().ok_or(ConfigError::NoRoot)?;
                    OVERLAY_FILES
                        .iter()
                        .map(|name| join(&dir, name))
                        .find(|path| self.files.text.contains_key(path))
                        .unwrap_or_else(|| join(&dir, OVERLAY_FILES[0]))
                }
                _ => return Err(ConfigError::Disabled),
            };
            let mut before =
                read_map(self.host.as_ref(), &self.files, &path).unwrap_or_else(object);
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
                && after["toggles"].as_object().is_some_and(Map::is_empty)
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
        let path = join(&self.paths.home, "state.yml");
        let Some(written) = read_as_written(self.host.as_ref(), &self.files, &path) else {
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
fn strings(value: &Value) -> Option<Value> {
    let map = value.as_object()?;
    (!map.is_empty()).then(|| {
        Value::Object(
            map.iter()
                .map(|(k, v)| (k.clone(), Value::String(scalar(v))))
                .collect(),
        )
    })
}
/// The Vis server spec of one Claude Code server entry (`.mcp.json` or Claude
/// Desktop), or none when the entry names no transport of Vis. `type` defaults
/// to stdio for a `command` and to Streamable HTTP for a `url`. The spec is not
/// validated.
fn claude_spec(entry: &Value) -> Option<Value> {
    let transport = match entry["type"].as_str() {
        Some("stdio") => "stdio",
        Some("http") => "streamable_http",
        Some("sse") => "sse",
        None if !entry["command"].is_null() => "stdio",
        None if !entry["url"].is_null() => "streamable_http",
        _ => return None,
    };
    let mut spec = json!({"transport":transport});
    if transport == "stdio" {
        spec["command"] = entry["command"].clone();
        if let Some(args) = entry["args"].as_array().filter(|a| !a.is_empty()) {
            spec["args"] = json!(args.iter().map(scalar).collect::<Vec<_>>());
        }
        if let Some(env) = strings(&entry["env"]) {
            spec["env"] = env;
        }
    } else {
        spec["url"] = entry["url"].clone();
        if let Some(headers) = strings(&entry["headers"]) {
            spec["headers"] = headers;
        }
        if let Some(client) = entry["oauth"].get("clientId") {
            spec["auth"]["client_id"] = json!(scalar(client));
        }
        if let Some(port) = entry["oauth"].get("callbackPort") {
            spec["auth"]["callback_port"] = port.clone();
        }
    }
    Some(spec)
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

fn merge_mcp(project: &mut Value, text: &str, host: &dyn ConfigFiles) {
    let Ok::<Value, _>(mut document) = serde_json::from_str(text) else {
        return;
    };
    expand(&mut document, host, true);
    let Some(entries) = document["mcpServers"].as_object() else {
        return;
    };
    let mut shared = Map::new();
    for (name, entry) in entries {
        let Some(spec) = claude_spec(entry) else {
            continue;
        };
        if validate(&json!({"mcp":{"servers":{name:spec}}})).is_ok() {
            shared.insert(name.clone(), spec);
        }
    }
    if !shared.is_empty() {
        if let Some(configured) = project["mcp"]["servers"].as_object() {
            shared.extend(configured.clone());
        }
        if project["mcp"].is_null() || project["mcp"].is_object() {
            project["mcp"]["servers"] = Value::Object(shared);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
