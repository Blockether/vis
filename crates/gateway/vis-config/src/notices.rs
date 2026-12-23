//! Report each configuration value that Vis rejects or ignores. Reads keep
//! invalid maps, so the hosts show these notices instead of a silent ignore.

use crate::{
    Config, Tier,
    files::{GLOBAL_FILES, OVERLAY_FILES, PROJECT_FILES, ROUTER_KEYS, join},
    validate,
};
use serde_json::Value;
use std::{collections::BTreeSet, fmt};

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

struct Group {
    tier: Tier,
    dir: String,
    names: &'static [&'static str],
}

impl Config {
    fn groups(&self) -> Vec<Group> {
        let mut groups = Vec::new();
        if self.sources.global {
            groups.push(Group {
                tier: Tier::GlobalYaml,
                dir: self.paths.home.clone(),
                names: &GLOBAL_FILES,
            });
            groups.push(Group {
                tier: Tier::State,
                dir: self.paths.home.clone(),
                names: &["state.yml"],
            });
        }
        if self.sources.project
            && let Some(root) = &self.paths.root
        {
            groups.push(Group {
                tier: Tier::ProjectYaml,
                dir: root.clone(),
                names: &PROJECT_FILES,
            });
            if !self.files.overlay_alias {
                groups.push(Group {
                    tier: Tier::Overlay,
                    dir: join(root, ".vis"),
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
            .map(|name| join(&group.dir, name))
            .find(|path| crate::files::read_map(self.host.as_ref(), &self.files, path).is_some())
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

    fn group_notices(&self, group: &Group, out: &mut Vec<Notice>) {
        let mut used: Option<String> = None;
        let present = group
            .names
            .iter()
            .map(|name| join(&group.dir, name))
            .filter(|path| self.files.text.contains_key(path));
        for path in present {
            let Some(value) = crate::files::read_map(self.host.as_ref(), &self.files, &path) else {
                out.push(notice(
                    Severity::Error,
                    &path,
                    "",
                    "The file is not valid YAML, or its top level is not a map. Vis ignores this file.",
                ));
                continue;
            };
            if let Some(first) = &used {
                let message =
                    format!("Vis reads {first} and ignores this file. Keep one of the two.");
                out.push(notice(Severity::Warning, &path, "", &message));
                continue;
            }
            if let Some(written) =
                crate::files::read_as_written(self.host.as_ref(), &self.files, &path)
            {
                renamed_notices(&written, &path, out);
            }
            file_notices(group.tier, &path, value, out);
            used = Some(path);
        }
    }

    fn file_of(&self, keys: &[&str]) -> String {
        self.provenance(keys)
            .and_then(|tier| self.source_file(tier))
            .unwrap_or_default()
    }

    fn root_notices(&self, out: &mut Vec<Notice>) {
        let raw = self.raw();
        let file = self.file_of(&["filesystem", "roots"]);
        let mut ids = BTreeSet::new();
        let mut aliases = BTreeSet::new();
        for (i, entry) in list(&raw, "/filesystem/roots").enumerate() {
            if let Some(id) = entry.get("id").and_then(Value::as_str)
                && !ids.insert(id.trim().to_owned())
            {
                let message = format!("The ID {id} is declared more than once.");
                out.push(notice(
                    Severity::Error,
                    &file,
                    &format!("filesystem.roots[{i}].id"),
                    &message,
                ));
            }
            let aliases_of = entry
                .get("runtime_settings")
                .and_then(Value::as_object)
                .into_iter()
                .flatten()
                .filter_map(|(runtime, settings)| Some((runtime, settings.get("root_alias")?)))
                .filter_map(|(runtime, alias)| {
                    Some((runtime, alias_problem(alias, runtime, &mut aliases)?))
                });
            for (runtime, message) in aliases_of {
                let key = format!("filesystem.roots[{i}].runtime_settings.{runtime}.root_alias");
                out.push(notice(Severity::Error, &file, &key, &message));
            }
        }
    }

    fn allow_notices(&self, out: &mut Vec<Notice>) {
        let raw = self.raw();
        let ids: BTreeSet<&str> = list(&raw, "/filesystem/roots")
            .filter_map(|entry| entry.get("id").and_then(Value::as_str))
            .map(str::trim)
            .collect();
        let file = self.file_of(&["jail", "filesystem", "allow"]);
        for (i, id) in list(&raw, "/jail/filesystem/allow").enumerate() {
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

/// A key that moved. Vis still reads it from the old place.
fn renamed_notices(written: &Value, path: &str, out: &mut Vec<Notice>) {
    for renamed in crate::legacy::migrate_models(&mut written.clone()) {
        let message = renamed.message();
        out.push(notice(Severity::Warning, path, &renamed.path, &message));
    }
    if written.pointer(crate::legacy::OLD_ROOTS).is_none() {
        return;
    }
    let message = if written.pointer("/filesystem/roots").is_some() {
        "Renamed key. Vis ignores it because filesystem.roots is set. Remove it."
    } else {
        "Renamed key. Vis reads it as filesystem.roots. Rename it to filesystem.roots."
    };
    out.push(notice(
        Severity::Warning,
        path,
        "workspace.filesystem",
        message,
    ));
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

fn list<'a>(value: &'a Value, pointer: &str) -> impl Iterator<Item = &'a Value> {
    value
        .pointer(pointer)
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
}

const RETIRED: &str = "Retired key. Vis ignores it.";

/// The notices of the file that supplies one tier.
fn file_notices(tier: Tier, path: &str, mut value: Value, out: &mut Vec<Notice>) {
    if tier == Tier::State && value.get("environment").is_some() {
        out.push(notice(
            Severity::Warning,
            path,
            "environment",
            "Vis ignores this key in state.yml. Put it in config.yml or a project file.",
        ));
    }
    if tier == Tier::ProjectYaml {
        for key in ROUTER_KEYS.iter().filter(|key| value.get(**key).is_some()) {
            out.push(notice(
                Severity::Warning,
                path,
                key,
                "Vis ignores this key in a committed project file. Put it in .vis/config.yml or the global config.yml.",
            ));
        }
    }
    if crate::files::drop_turn_tokens(&mut value) {
        out.push(notice(
            Severity::Warning,
            path,
            "turn_limits.max_tokens",
            RETIRED,
        ));
    }
    if matches!(tier, Tier::State | Tier::Overlay) {
        for (i, _) in list(&value, "/filesystem/roots")
            .enumerate()
            .filter(|(_, entry)| entry.get("draft").is_some())
        {
            let key = format!("filesystem.roots[{i}].draft");
            out.push(notice(Severity::Warning, path, &key, RETIRED));
        }
        crate::files::drop_retired(&mut value);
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
