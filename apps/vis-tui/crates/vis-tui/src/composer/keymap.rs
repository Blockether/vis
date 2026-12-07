use serde_json::Value;
use std::{collections::BTreeSet, sync::LazyLock};

static SCHEMA: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../../../contract/schema/keymap.json"
    ))
    .expect("Key map contract")
});

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Group {
    BuiltIn(String),
    Extension(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Action {
    Verb(String),
    Command(String),
    Run(Value),
}

#[derive(Clone, Debug)]
pub struct Binding {
    pub group: Option<Group>,
    pub key: Option<char>,
    pub action: Action,
    pub label: String,
    pub description: String,
    pub show_when: Option<String>,
}

#[derive(Clone, Debug, Default)]
pub struct Keymap {
    pub bindings: Vec<Binding>,
    pub subgroups: Vec<(char, Group, String)>,
    pub refused: Vec<(Value, &'static str)>,
}

pub(crate) struct PrefixHint {
    pub key: char,
    pub label: String,
    pub description: Option<String>,
}

pub(crate) struct PrefixHints {
    pub title: String,
    pub heading: Option<String>,
    pub items: Vec<PrefixHint>,
}

fn prop<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or_default()
}
fn entries(group: &str) -> impl Iterator<Item = &'static Value> {
    SCHEMA["$defs"][group]["oneOf"]
        .as_array()
        .expect("Schema entries")
        .iter()
}
fn char_prop(v: &Value, key: &str) -> Option<char> {
    prop(v, key).chars().next()
}
fn built_in(name: &str) -> Group {
    Group::BuiltIn(name.to_owned())
}
fn reserved(c: char) -> bool {
    c == 'g' || c.is_ascii_digit()
}

pub fn prefix() -> char {
    prop(&SCHEMA, "x-vis-prefix")
        .chars()
        .last()
        .expect("Prefix key")
}
pub fn palette_key() -> char {
    char_prop(&SCHEMA, "x-vis-palette-key").expect("Palette key")
}

impl Keymap {
    pub fn from_wire(rows: &[Value]) -> Self {
        let mut map = Self {
            bindings: entries("verb")
                .map(|v| Binding {
                    group: v["x-vis-group"].as_str().map(built_in),
                    action: Action::Verb(prop(v, "const").to_owned()),
                    key: char_prop(v, "x-vis-key"),
                    label: prop(v, "title").to_owned(),
                    description: prop(v, "description").to_owned(),
                    show_when: v["x-vis-show-when"].as_str().map(str::to_owned),
                })
                .collect(),
            ..Self::default()
        };
        let mut moved = BTreeSet::new();
        let mut claimed = BTreeSet::new();
        let mut labels = Vec::new();
        for row in rows.iter().filter(|r| r["action"].is_string()) {
            let name = prop(row, "action");
            if let Err(why) = map.move_verb(row, name, &mut moved, &mut claimed) {
                map.refused.push((row.clone(), why));
            } else {
                remember_group(row, &mut labels);
            }
        }
        for row in rows.iter().filter(|r| !r["action"].is_string()) {
            if let Err(why) = map.add_command(row) {
                map.refused.push((row.clone(), why));
            } else {
                remember_group(row, &mut labels);
            }
        }
        let mut taken: BTreeSet<_> = map
            .bindings
            .iter()
            .filter(|b| b.group == Some(built_in("extensions")))
            .filter_map(|b| b.key)
            .collect();
        let ordered: Vec<_> = map
            .bindings
            .iter()
            .filter_map(|b| b.group.as_ref())
            .filter(|g| matches!(g, Group::Extension(_)))
            .cloned()
            .collect();
        let mut seen = BTreeSet::new();
        for group in ordered.into_iter().filter(|g| seen.insert(g.clone())) {
            let title = labels
                .iter()
                .find(|(g, _)| *g == group)
                .map(|(_, t)| t.as_str())
                .unwrap_or_default();
            if let Some(key) = title
                .to_lowercase()
                .chars()
                .filter(|c| c.is_alphabetic())
                .chain('a'..='z')
                .chain('A'..='Z')
                .find(|c| !reserved(*c) && taken.insert(*c))
            {
                map.subgroups.push((key, group, title.to_owned()));
            } else {
                for b in map
                    .bindings
                    .iter_mut()
                    .filter(|b| b.group.as_ref() == Some(&group))
                {
                    b.key = None;
                }
            }
        }
        map
    }

    fn move_verb(
        &mut self,
        row: &Value,
        name: &str,
        moved: &mut BTreeSet<String>,
        claimed: &mut BTreeSet<(Option<Group>, char)>,
    ) -> Result<(), &'static str> {
        let key = binding_key(row)?;
        let idx = self
            .bindings
            .iter()
            .position(|b| matches!(&b.action, Action::Verb(v) if v == name))
            .ok_or("the TUI has no such verb")?;
        if moved.contains(name) {
            return Err("the verb moved already");
        }
        let group = group_from_wire(row, self.bindings[idx].group.clone());
        if !claimed.insert((group.clone(), key)) {
            return Err("another binding has the key");
        }
        moved.insert(name.to_owned());
        for b in &mut self.bindings {
            if b.key == Some(key) && b.group == group {
                b.key = None;
            }
        }
        let b = &mut self.bindings[idx];
        b.key = Some(key);
        b.group = group;
        if let Some(label) = row["label"].as_str() {
            b.label = label.to_owned();
        }
        Ok(())
    }

    fn add_command(&mut self, row: &Value) -> Result<(), &'static str> {
        let key = binding_key(row)?;
        let group = group_from_wire(row, None);
        let cmd = prop(row, "command").trim();
        let action = if row["run"] == true {
            Action::Run(row.clone())
        } else {
            if !cmd.starts_with('/') {
                return Err("the command does not start with /");
            }
            Action::Command(cmd.to_owned())
        };
        if self
            .bindings
            .iter()
            .any(|b| b.key == Some(key) && b.group == group)
        {
            return Err("the key is taken");
        }
        let label = row["label"]
            .as_str()
            .filter(|s| !s.is_empty())
            .unwrap_or(cmd)
            .to_owned();
        self.bindings.push(Binding {
            key: Some(key),
            group,
            action,
            label,
            description: String::new(),
            show_when: None,
        });
        Ok(())
    }

    pub fn lookup(&self, group: Option<&Group>, key: char) -> Option<&Binding> {
        let lookup = |k| {
            self.bindings
                .iter()
                .find(|b| b.key == Some(k) && b.group.as_ref() == group)
        };
        lookup(key).or_else(|| lookup(key.to_ascii_lowercase()))
    }

    pub fn group(&self, key: char) -> Option<Group> {
        entries("group")
            .find(|g| char_prop(g, "x-vis-key") == Some(key.to_ascii_lowercase()))
            .map(|v| built_in(prop(v, "const")))
    }

    pub fn subgroup(&self, key: char) -> Option<Group> {
        let lookup = |k| {
            self.subgroups
                .iter()
                .find(|(c, _, _)| *c == k)
                .map(|(_, g, _)| g.clone())
        };
        lookup(key).or_else(|| lookup(key.to_ascii_lowercase()))
    }

    /// Display the keys that the same live map resolves.
    pub(crate) fn prefix_hints(
        &self,
        group: Option<&Group>,
        enabled: impl Fn(&str) -> bool,
    ) -> PrefixHints {
        fn row(key: char, label: String, description: &str) -> PrefixHint {
            PrefixHint {
                key,
                label,
                description: (!description.trim().is_empty()).then(|| description.to_owned()),
            }
        }
        let prefix = prop(&SCHEMA, "x-vis-prefix");
        let available =
            |b: &&Binding| b.key.is_some() && b.show_when.as_deref().is_none_or(&enabled);
        let bindings = |g: Option<&Group>| {
            self.bindings
                .iter()
                .filter(|b| b.group.as_ref() == g)
                .filter(available)
                .filter_map(|b| {
                    let description = match &b.action {
                        Action::Command(cmd) => cmd.as_str(),
                        _ => &b.description,
                    };
                    Some(row(b.key?, b.label.clone(), description))
                })
                .collect::<Vec<_>>()
        };
        let visible = |g: &Group| {
            self.bindings
                .iter()
                .filter(available)
                .any(|b| b.group.as_ref() == Some(g))
        };
        let extensions = built_in("extensions");
        let subgroups = || self.subgroups.iter().filter(|(_, group, _)| visible(group));
        let mut items = Vec::new();
        let (title, heading) = match group {
            None => {
                for g in entries("group") {
                    let group = built_in(prop(g, "const"));
                    if (visible(&group) || group == extensions && subgroups().next().is_some())
                        && let Some(key) = char_prop(g, "x-vis-key")
                    {
                        items.push(row(
                            key,
                            format!("{}…", prop(g, "title").to_lowercase()),
                            prop(g, "description"),
                        ));
                    }
                }
                items.push(row(
                    palette_key(),
                    "command palette…".into(),
                    "Search and run any command",
                ));
                items.extend(bindings(None));
                (format!("{prefix} — vis commands"), None)
            }
            Some(group) => {
                items = bindings(Some(group));
                let (keys, title) = match group {
                    Group::BuiltIn(name) => {
                        let info = entries("group")
                            .find(|g| prop(g, "const") == name)
                            .expect("Built-in group");
                        match name.as_str() {
                            "extensions" => items.extend(
                                subgroups()
                                    .map(|(key, _, title)| row(*key, format!("{title}…"), "")),
                            ),
                            "queue" => items.push(row('1', "send row 1-9".into(), "")),
                            "agents" if enabled("has-agents") => items.push(row(
                                '1',
                                "open agent 1-9".into(),
                                "Open the subagent with that number in the dock",
                            )),
                            _ => {}
                        }
                        (
                            prop(info, "x-vis-key").to_owned(),
                            prop(info, "title").to_owned(),
                        )
                    }
                    Group::Extension(_) => {
                        let leader = entries("group")
                            .find(|g| prop(g, "const") == "extensions")
                            .expect("Extensions group");
                        let (key, _, title) = self
                            .subgroups
                            .iter()
                            .find(|(_, g, _)| g == group)
                            .expect("Extension group");
                        (
                            format!("{} {key}", prop(leader, "x-vis-key")),
                            title.clone(),
                        )
                    }
                };
                (format!("{prefix} {keys} — {title}"), Some(title))
            }
        };
        PrefixHints {
            title,
            heading,
            items,
        }
    }

    pub fn chord(&self, action: &str) -> Option<String> {
        let b = self
            .bindings
            .iter()
            .find(|b| matches!(&b.action, Action::Verb(v) if v == action))?;
        let mut keys = vec![prop(&SCHEMA, "x-vis-prefix").to_owned()];
        if let Some(group) = &b.group {
            let group_key = |name| {
                entries("group")
                    .find(|g| prop(g, "const") == name)
                    .and_then(|g| char_prop(g, "x-vis-key"))
            };
            match group {
                Group::BuiltIn(name) => keys.push(group_key(name.as_str())?.to_string()),
                Group::Extension(_) => {
                    keys.push(group_key("extensions")?.to_string());
                    keys.push(
                        self.subgroups
                            .iter()
                            .find(|(_, g, _)| g == group)?
                            .0
                            .to_string(),
                    );
                }
            }
        }
        keys.push(b.key?.to_string());
        Some(keys.join(" "))
    }

    /// The keys that open a C-x group band, for example "C-x m".
    pub fn group_chord(&self, group: &str) -> Option<String> {
        let g = entries("group").find(|g| prop(g, "const") == group)?;
        Some(format!(
            "{} {}",
            prop(&SCHEMA, "x-vis-prefix"),
            char_prop(g, "x-vis-key")?
        ))
    }

    pub fn row_chord(&self, group: &str, number: usize) -> Option<String> {
        if !(1..=9).contains(&number) {
            return None;
        }
        let g = entries("group").find(|g| prop(g, "const") == group)?;
        Some(format!(
            "{} {} {number}",
            prop(&SCHEMA, "x-vis-prefix"),
            prop(g, "x-vis-key")
        ))
    }

    pub fn refusal_notice(&self) -> Option<String> {
        let (_, reason) = self.refused.first()?;
        let keys = self
            .refused
            .iter()
            .map(|(row, _)| prop(row, "key"))
            .collect::<Vec<_>>()
            .join(", ");
        let mut notice = format!("Key bindings {keys}: {reason}");
        if self.refused.len() > 1 {
            notice.push_str(&format!(" (+{} more)", self.refused.len() - 1));
        }
        let letters = self.free_letters(&built_in("extensions"));
        if !letters.is_empty()
            && let Some(key) = entries("group")
                .find(|entry| prop(entry, "const") == "extensions")
                .and_then(|entry| char_prop(entry, "x-vis-key"))
        {
            notice.push_str(&format!(
                ". Free keys in {} {key}: {letters}",
                prop(&SCHEMA, "x-vis-prefix")
            ));
        }
        Some(notice)
    }

    pub fn free_letters(&self, group: &Group) -> String {
        ('a'..='z')
            .chain('A'..='Z')
            .filter(|&key| {
                !reserved(key)
                    && !(group == &built_in("extensions")
                        && self.subgroups.iter().any(|(slot, _, _)| *slot == key))
                    && !self
                        .bindings
                        .iter()
                        .any(|b| b.key == Some(key) && b.group.as_ref() == Some(group))
            })
            .collect()
    }
}

pub static BUILTIN: LazyLock<Keymap> = LazyLock::new(|| Keymap::from_wire(&[]));

fn binding_key(row: &Value) -> Result<char, &'static str> {
    let mut keys = prop(row, "key").chars();
    let key = keys.next().filter(|c| c.is_ascii_graphic());
    let Some(c) = key.filter(|_| keys.next().is_none()) else {
        return Err("the key is not one printable character");
    };
    if reserved(c) {
        Err("the key is reserved")
    } else {
        Ok(c)
    }
}

fn group_from_wire(row: &Value, fallback: Option<Group>) -> Option<Group> {
    let name = prop(row, "group").trim();
    if name.is_empty() {
        return fallback.or_else(|| Some(built_in("extensions")));
    }
    Some(
        entries("group")
            .find(|g| prop(g, "title").eq_ignore_ascii_case(name))
            .map_or_else(
                || Group::Extension(name.to_lowercase()),
                |g| built_in(prop(g, "const")),
            ),
    )
}

fn remember_group(row: &Value, labels: &mut Vec<(Group, String)>) {
    if let Some(group @ Group::Extension(_)) = group_from_wire(row, None)
        && !labels.iter().any(|(g, _)| *g == group)
    {
        labels.push((group, prop(row, "group").trim().to_owned()));
    }
}
