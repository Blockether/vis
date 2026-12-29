//! Report each configuration value that Vis rejects or ignores. Reads keep
//! invalid maps, so the hosts show these notices instead of a silent ignore.

use crate::{
    Config, Tier,
    document::{self, Key},
    files::{Folder, GLOBAL_FILES, OVERLAY_FILES, PROJECT_FILES, ROUTER_KEYS, STATE_FILE},
    validate,
};
use serde::Deserialize;
use serde_json::{Map, Value};
use std::{borrow::Cow, collections::BTreeSet, fmt};
use vis_contract::foreign;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Severity {
    /// Vis does not apply the value, or a confined process cannot start.
    Error,
    /// Vis ignores the value. Other settings still apply.
    Warning,
}

/// One problem in one configuration file. It names the key, never its value.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Notice {
    pub severity: Severity,
    pub file: String,
    pub key: String,
    pub message: String,
}

impl fmt::Display for Notice {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.key.is_empty() {
            write!(out, "{}: {}", self.file, self.message)
        } else {
            write!(out, "{}: {}: {}", self.file, self.key, self.message)
        }
    }
}

/// The documented report: one block for each file, one line for each key.
pub fn report(notices: &[Notice]) -> String {
    let mut out = String::new();
    let mut files: Vec<&str> = Vec::new();
    for notice in notices {
        if !files.contains(&notice.file.as_str()) {
            files.push(&notice.file);
        }
    }
    for file in files {
        let rows: Vec<_> = notices.iter().filter(|n| n.file == file).collect();
        let title = if rows.iter().any(|n| n.severity == Severity::Error) {
            "Invalid Vis configuration in"
        } else {
            "Ignored Vis configuration in"
        };
        out.push_str(&format!("{title} {file}:\n\n"));
        for row in rows {
            if row.key.is_empty() {
                out.push_str(&format!("  - {}\n", row.message));
            } else {
                out.push_str(&format!("  - {}: {}\n", row.key, row.message));
            }
        }
        out.push('\n');
    }
    out
}

/// A root binding name: lowercase words that end in `_path`.
pub fn root_alias_valid(alias: &str) -> bool {
    alias != "project_root_path"
        && alias.strip_suffix("_path").is_some_and(|stem| {
            stem.bytes().next().is_some_and(|b| b.is_ascii_lowercase())
                && stem
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
        })
}

struct Group<'a> {
    tier: Tier,
    folder: Folder<'a>,
    names: &'static [&'static str],
}

impl Config {
    fn groups(&self) -> Vec<Group<'_>> {
        let mut groups = Vec::new();
        if self.sources.global {
            groups.push(Group {
                tier: Tier::GlobalYaml,
                folder: Folder::new(&self.paths.home),
                names: &GLOBAL_FILES,
            });
            groups.push(Group {
                tier: Tier::State,
                folder: Folder::new(&self.paths.home),
                names: &STATE_FILE,
            });
        }
        if self.sources.project
            && let Some(root) = &self.paths.root
        {
            groups.push(Group {
                tier: Tier::ProjectYaml,
                folder: Folder::new(root),
                names: &PROJECT_FILES,
            });
            if !self.files.overlay_alias {
                groups.push(Group {
                    tier: Tier::Overlay,
                    folder: Folder::overlay(root),
                    names: &OVERLAY_FILES,
                });
            }
        }
        groups
    }

    /// The file that supplied a tier, if one exists and parses.
    pub fn source_file(&self, tier: Tier) -> Option<String> {
        let group = self.groups().into_iter().find(|g| g.tier == tier)?;
        group
            .names
            .iter()
            .filter_map(|name| self.files.file(group.folder, name))
            .find(|(_, text)| self.host.parse(text).is_some())
            .map(|(path, _)| path.to_owned())
    }

    /// Each rejected or ignored value in the files that this view reads.
    pub fn notices(&self) -> Vec<Notice> {
        let mut out = Vec::new();
        for group in self.groups() {
            self.group_notices(&group, &mut out);
        }
        self.root_notices(&mut out);
        self.allow_notices(&mut out);
        out
    }

    fn group_notices(&self, group: &Group<'_>, out: &mut Vec<Notice>) {
        let mut used: Option<&str> = None;
        let present = group
            .names
            .iter()
            .filter_map(|name| self.files.file(group.folder, name));
        for (path, text) in present {
            let Some(value) = self.host.parse(text) else {
                out.push(notice(
                    Severity::Error,
                    path,
                    "",
                    "The file is not valid YAML, or its top level is not a map. Vis ignores this file.",
                ));
                continue;
            };
            if let Some(first) = used {
                let message =
                    format!("Vis reads {first} and ignores this file. Keep one of the two.");
                out.push(notice(Severity::Warning, path, "", &message));
                continue;
            }
            file_notices(group.tier, path, value, out);
            used = Some(path);
        }
    }

    fn file_of(&self, keys: &[Key]) -> String {
        self.provenance(keys)
            .and_then(|tier| self.source_file(tier))
            .unwrap_or_default()
    }

    fn root_notices(&self, out: &mut Vec<Notice>) {
        let raw = self.raw();
        let access: Access<'_> = foreign::view(&raw);
        let file = self.file_of(&[Key::Filesystem, Key::Roots]);
        let mut ids = BTreeSet::new();
        let mut aliases = BTreeSet::new();
        for (i, root) in access.filesystem.roots.iter().enumerate() {
            if let Some(id) = &root.id
                && !ids.insert(id.trim())
            {
                let message = format!("The ID {id} is declared more than once.");
                out.push(notice(
                    Severity::Error,
                    &file,
                    &format!("filesystem.roots[{i}].id"),
                    &message,
                ));
            }
            for (runtime, settings) in root.runtime_settings.iter().flatten() {
                let RootSettings { root_alias } = foreign::view(settings);
                let Some(message) =
                    root_alias.and_then(|alias| alias_problem(&alias, runtime, &mut aliases))
                else {
                    continue;
                };
                let key = format!("filesystem.roots[{i}].runtime_settings.{runtime}.root_alias");
                out.push(notice(Severity::Error, &file, &key, &message));
            }
        }
    }

    fn allow_notices(&self, out: &mut Vec<Notice>) {
        let raw = self.raw();
        let access: Access<'_> = foreign::view(&raw);
        let roots = access.filesystem.roots.iter();
        let ids = roots.filter_map(|root| root.id.as_deref());
        let ids: BTreeSet<&str> = ids.map(str::trim).collect();
        let file = self.file_of(&[Key::Jail, Key::Filesystem, Key::Allow]);
        for (i, id) in access.jail.filesystem.allow.iter().enumerate() {
            if let Some(id) = id.as_str().filter(|id| !ids.contains(id.trim())) {
                let message = format!(
                    "No filesystem.roots entry has the ID {id}. A jailed process cannot start until you declare it or remove it."
                );
                out.push(notice(
                    Severity::Error,
                    &file,
                    &format!("jail.filesystem.allow[{i}]"),
                    &message,
                ));
            }
        }
    }
}

/// The access keys that the notices compare. A value of another type counts as absent here: the
/// schema reports it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Access<'a> {
    #[serde(borrow, deserialize_with = "foreign::object")]
    filesystem: Roots<'a>,
    #[serde(deserialize_with = "foreign::object")]
    jail: Jail,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Roots<'a> {
    #[serde(borrow, deserialize_with = "foreign::rows")]
    roots: Vec<Root<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Root<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::fields")]
    runtime_settings: Option<Map<String, Value>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RootSettings {
    #[serde(deserialize_with = "foreign::given")]
    root_alias: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Jail {
    #[serde(deserialize_with = "foreign::object")]
    filesystem: JailFilesystem,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct JailFilesystem {
    /// Each item keeps its place, because a notice names it.
    #[serde(deserialize_with = "foreign::values")]
    allow: Vec<Value>,
}

/// Why a `root_alias` value cannot name a root, if it cannot.
fn alias_problem(
    alias: &Value,
    runtime: &str,
    seen: &mut BTreeSet<(String, String)>,
) -> Option<String> {
    let Some(text) = alias.as_str() else {
        return Some("Expected a string.".into());
    };
    if !root_alias_valid(text) {
        return Some("Use lowercase letters, digits and underscores, end the name in _path, and do not use project_root_path.".into());
    }
    (!seen.insert((runtime.to_owned(), text.to_owned())))
        .then(|| format!("Another root already uses the name {text}."))
}

fn notice(severity: Severity, file: &str, key: &str, message: &str) -> Notice {
    Notice {
        severity,
        file: file.into(),
        key: key.into(),
        message: message.into(),
    }
}

/// The notices of the file that supplies one tier.
fn file_notices(tier: Tier, path: &str, mut value: Value, out: &mut Vec<Notice>) {
    let has = |key: Key| document::get(&value, &[key.into()]).is_some();
    if tier == Tier::State && has(Key::Environment) {
        out.push(notice(
            Severity::Warning,
            path,
            Key::Environment.wire(),
            "Vis ignores this key in state.yml. Put it in config.yml or a project file.",
        ));
    }
    if tier == Tier::ProjectYaml {
        for key in ROUTER_KEYS.into_iter().filter(|key| has(*key)) {
            out.push(notice(
                Severity::Warning,
                path,
                key.wire(),
                "Vis ignores this key in a committed project file. Put it in .vis/config.yml or the global config.yml.",
            ));
        }
    }
    if tier == Tier::State {
        crate::files::prune_machine(&mut value);
    }
    for problem in validate(&value).err().into_iter().flatten() {
        out.push(notice(
            Severity::Error,
            path,
            &problem.path,
            &problem.message,
        ));
    }
}
