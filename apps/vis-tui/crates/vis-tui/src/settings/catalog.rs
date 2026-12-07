//! Project gateway setting rows without keeping a second catalog.

use super::{config::Preferences, presets};
use serde_json::Value;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Kind {
    Section,
    Subsection,
    Info,
    Extension,
    Gateway,
    Local,
    Provider,
    Mcp,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Row {
    pub kind: Kind,
    pub id: String,
    pub label: String,
    pub description: String,
    pub depth: usize,
    pub tag: String,
    pub button: Option<Button>,
    pub extension: Option<String>,
    pub head: bool,
    pub bad: bool,
    pub locked: Option<String>,
    pub inherited: bool,
    pub overridden: bool,
    pub data: Value,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Button {
    pub id: String,
    pub label: String,
    pub description: String,
}

pub(crate) fn text<'a>(value: &'a Value, key: &str) -> &'a str {
    value[key].as_str().unwrap_or_default()
}

pub(crate) fn value_text(v: &Value) -> String {
    match v {
        Value::Null => String::new(),
        Value::String(s) => s.clone(),
        x => x.to_string(),
    }
}

impl Row {
    pub fn new(kind: Kind, id: &str, label: &str) -> Self {
        Self {
            kind,
            id: id.into(),
            label: label.into(),
            description: String::new(),
            depth: 0,
            tag: String::new(),
            button: None,
            extension: None,
            head: false,
            bad: false,
            locked: None,
            inherited: false,
            overridden: false,
            data: Value::Null,
        }
    }

    fn gateway(data: &Value, scoped: bool, depth: usize) -> Self {
        let mut row = Self::new(Kind::Gateway, text(data, "id"), text(data, "label"));
        row.description = text(data, "description").into();
        row.depth = depth;
        row.overridden = scoped && data["is_override"] == true;
        row.inherited = scoped && !row.overridden;
        let locked = text(data, "lock_reason");
        row.locked = (!locked.is_empty()).then(|| locked.to_owned());
        row.data = sanitize(data.clone());
        row
    }

    pub fn selectable(&self) -> bool {
        matches!(
            self.kind,
            Kind::Gateway | Kind::Local | Kind::Provider | Kind::Mcp
        ) || self.button.is_some()
    }

    pub fn displayed_label(&self) -> String {
        let mut label = self.label.clone();
        if matches!(self.kind, Kind::Gateway) {
            if self.overridden {
                label.push_str("  [Override]");
            }
            if self.data["is_experimental"] == true {
                label.push_str("  [Experimental]");
            }
            if self.locked.is_some() {
                label.push_str(" (locked)");
            } else if self.inherited {
                label.push_str(" (inherited)");
            }
        }
        label
    }

    pub fn displayed_value(&self, prefs: &Preferences) -> Option<String> {
        let yes_no = |yes| if yes { "On" } else { "Off" }.to_owned();
        let out = match self.kind {
            Kind::Gateway => match (text(&self.data, "editor"), text(&self.data, "type")) {
                ("secret", _) => (if self.data["is_set"] == true {
                    "Saved"
                } else {
                    "Not set"
                })
                .to_owned(),
                ("presets", _) => {
                    let options = &self.data["editor_options"];
                    presets::label(
                        options,
                        presets::active(options, &self.data["value"]).unwrap_or(""),
                    )
                    .to_owned()
                }
                ("models", _) => {
                    let all = presets::list(&self.data, "value");
                    if all.is_empty() {
                        "Not set".to_owned()
                    } else {
                        all.iter()
                            .map(|row| format!("{}/{}", text(row, "provider"), text(row, "model")))
                            .collect::<Vec<_>>()
                            .join(", ")
                    }
                }
                (_, "boolean") => yes_no(self.data["enabled"] == true),
                (_, "enum") => match text(&self.data, "value") {
                    "auto" => "Auto",
                    "on" => "On",
                    "off" => "Off",
                    other => other,
                }
                .to_owned(),
                (_, "array" | "object") => {
                    let v = &self.data["value"];
                    let n = v
                        .as_array()
                        .map(Vec::len)
                        .or_else(|| v.as_object().map(serde_json::Map::len))
                        .unwrap_or(0);
                    if n == 0 {
                        return None;
                    }
                    let noun = match (text(&self.data, "type"), n) {
                        ("array", 1) => "entry",
                        ("array", _) => "entries",
                        (_, 1) => "field",
                        _ => "fields",
                    };
                    format!("{n} {noun}")
                }
                _ => value_text(&self.data["value"]),
            },
            Kind::Local => match self.id.as_str() {
                "theme_name" => prefs
                    .get(&self.id)
                    .and_then(Value::as_str)
                    .unwrap_or("auto")
                    .to_owned(),
                "zen_left_image" | "zen_right_image" => prefs
                    .get(&self.id)
                    .and_then(Value::as_str)
                    .and_then(|path| std::path::Path::new(path).file_name())
                    .and_then(|path| path.to_str())
                    .unwrap_or("None")
                    .to_owned(),
                _ => yes_no(
                    prefs
                        .get(&self.id)
                        .and_then(Value::as_bool)
                        .unwrap_or(false),
                ),
            },
            Kind::Provider | Kind::Mcp => self.description.clone(),
            _ => return None,
        };
        Some(out)
    }

    pub fn search(&self, q: &str) -> bool {
        if !self.selectable() && !self.head {
            return false;
        }
        let button = self.button.as_ref();
        [
            self.label.as_str(),
            self.description.as_str(),
            text(&self.data, "source"),
            text(&self.data, "label"),
            button.map_or("", |b| &b.label),
            button.map_or("", |b| &b.description),
        ]
        .join(" ")
        .to_lowercase()
        .contains(q)
    }
}

fn sanitize(mut data: Value) -> Value {
    let secret = data["editor"] == "secret";
    if let Some(object) = data.as_object_mut() {
        if secret {
            for k in ["value", "own_value", "inherited_value"] {
                object.remove(k);
            }
        }
        if let Some(children) = object.get_mut("children").and_then(Value::as_array_mut) {
            for child in children {
                *child = sanitize(child.take());
            }
        }
    }
    data
}

pub fn sanitize_catalog(mut value: Value) -> Value {
    if let Some(groups) = value.as_array_mut() {
        for group in groups {
            if let Some(rows) = group.get_mut("toggles").and_then(Value::as_array_mut) {
                for row in rows {
                    *row = sanitize(row.take());
                }
            }
        }
    }
    value
}

fn is_engine(row: &Value) -> bool {
    text(row, "id").starts_with("engines_")
}
fn is_skill(row: &Value) -> bool {
    text(row, "id").starts_with("skills_")
}

fn shown_children(row: &Value) -> &[Value] {
    if row["type"] == "boolean" && row["enabled"] == false {
        &[]
    } else {
        presets::list(row, "children")
    }
}

fn append_rows(
    out: &mut Vec<Row>,
    rows: &[Value],
    scoped: bool,
    depth: usize,
    extension: Option<&str>,
) {
    for data in rows {
        let mut row = Row::gateway(data, scoped, depth);
        if let Some(name) = extension {
            row.extension = Some(name.to_owned());
            if let Some(label) = row
                .label
                .strip_prefix(name)
                .and_then(|s| s.strip_prefix('/'))
                .filter(|s| !s.is_empty())
            {
                row.label = label.to_owned();
            }
        }
        out.push(row);
        append_rows(out, shown_children(data), scoped, depth + 1, extension);
    }
}

fn extension_rows(out: &mut Vec<Row>, group: &Value, source: &[Value], scoped: bool) {
    let extension = &group["extension"];
    let status = text(extension, "status");
    let review = extension.get("access_review").is_some_and(|v| !v.is_null());
    if source.is_empty() && !matches!(status, "failed" | "stale") && !review {
        return;
    }
    let name = text(group, "title");
    let engine = source.iter().find(|row| is_engine(row));
    let mut head = engine.map_or_else(
        || Row::new(Kind::Extension, text(group, "id"), name),
        |data| Row::gateway(data, scoped, 0),
    );
    head.extension = Some(name.to_owned());
    head.head = true;
    head.tag = text(extension, "scope").to_owned();
    head.bad = matches!(status, "failed" | "stale");
    out.push(head);
    if matches!(status, "failed" | "stale") {
        let mut r = Row::new(
            Kind::Info,
            "",
            if status == "stale" {
                "Reload failed — using last loaded version"
            } else {
                "Extension failed to load"
            },
        );
        r.bad = true;
        r.extension = Some(name.to_owned());
        r.description = text(extension, "error").to_owned();
        out.push(r);
    }
    if review {
        let mut r = Row::new(Kind::Info, "", "Access requests need approval");
        r.description = "Run vis extension requests on this machine to review them.".into();
        r.extension = Some(name.to_owned());
        out.push(r);
    }
    if let Some(engine) = engine {
        append_rows(out, shown_children(engine), scoped, 1, Some(name));
    }
    for row in source.iter().filter(|r| !is_engine(r) && !is_skill(r)) {
        append_rows(out, std::slice::from_ref(row), scoped, 1, Some(name));
    }
    if source.iter().any(is_skill) {
        let mut skills = Row::new(Kind::Subsection, "", "Skills");
        skills.depth = 1;
        skills.extension = Some(name.to_owned());
        out.push(skills);
        for row in source.iter().filter(|r| !is_engine(r) && is_skill(r)) {
            append_rows(out, std::slice::from_ref(row), scoped, 1, Some(name));
        }
    }
}

pub fn project(groups: &Value, scoped: bool) -> Vec<Row> {
    let mut out = Vec::new();
    for group in groups.as_array().into_iter().flatten() {
        let rows: Vec<_> = presets::list(group, "toggles")
            .iter()
            .filter(|row| !matches!(text(row, "id"), "agent_name" | "codex_fast_mode"))
            .cloned()
            .collect();
        if group["extension"].is_object() {
            extension_rows(&mut out, group, &rows, scoped);
        } else if !rows.is_empty() {
            out.push(Row::new(
                Kind::Section,
                text(group, "id"),
                text(group, "title"),
            ));
            append_rows(&mut out, &rows, scoped, 0, None);
        }
    }
    out
}

fn section(rows: &[Row], id: &str) -> Option<(usize, usize)> {
    let start = rows
        .iter()
        .position(|r| r.kind == Kind::Section && r.id == id)?;
    let end = rows
        .iter()
        .enumerate()
        .skip(start + 1)
        .find_map(|(i, r)| (r.kind == Kind::Section).then_some(i))
        .unwrap_or(rows.len());
    Some((start, end))
}

fn prefs() -> Vec<Row> {
    let mut rows = vec![Row::new(Kind::Subsection, "", "View")];
    for (id, label, description) in [
        (
            "theme_name",
            "Theme",
            "Auto follows the color scheme of the terminal or the system.",
        ),
        (
            "show_code",
            "Code mode",
            "Show code and raw results before Activity. Turn off to show only Activity.",
        ),
        (
            "summarize_steps",
            "Compact mode",
            "Fold the steps between progress notes into one row with their state, live views and time. Open the row to see their thinking, code and Activity. Turn off to show Activity for each step.",
        ),
        (
            "zen_mode",
            "Zen mode",
            "Hide the header and the footer, so the screen shows only the transcript and the prompt.",
        ),
        (
            "zen_left_image",
            "Zen left picture",
            "A picture or a text file of ASCII art in the left margin of Zen mode. Enter an empty path to remove it.",
        ),
        (
            "zen_right_image",
            "Zen right picture",
            "A picture or a text file of ASCII art in the right margin of Zen mode. Enter an empty path to remove it.",
        ),
    ] {
        let mut row = Row::new(Kind::Local, id, label);
        row.description = description.into();
        rows.push(row);
    }
    rows
}

pub fn assemble(
    catalog: &Value,
    target: &super::Target,
    mcp: Result<&Value, &String>,
    router: Option<Result<&Value, &String>>,
    agent: Option<&Value>,
) -> Vec<Row> {
    let scope = target.scope();
    let scoped = scope != "global";
    let (extensions, ordinary): (Vec<_>, Vec<_>) = presets::list(catalog, "groups")
        .iter()
        .cloned()
        .partition(|group| group["extension"].is_object());
    let mut out = project(&Value::Array(ordinary), scoped);
    if !scoped {
        let (start, end) = section(&out, "general").unwrap_or_else(|| {
            out.insert(0, Row::new(Kind::Section, "general", "General"));
            (0, 1)
        });
        let thinking = &catalog["simplified_thinking_modes"];
        let mut view = prefs();
        if thinking["type"] == "boolean" {
            view.push(Row::gateway(thinking, false, 0));
        }
        out.splice(end..end, view);
        let mut agent_row = Row::new(Kind::Gateway, "agent_name", "Agent name");
        agent_row.description = "Shared by all gateway clients. Overrides project names.".into();
        if let Some(agent) = agent {
            agent_row.data = agent.clone();
            agent_row.locked = agent["lock_reason"].as_str().map(str::to_owned);
        } else {
            agent_row.data = serde_json::json!({"value":"Unavailable"});
            agent_row.locked = Some("The gateway did not return the agent name.".into());
        }
        out.insert(start + 1, agent_row);
        let status = router.as_ref().and_then(|r| r.as_ref().ok()).copied();
        let error = router
            .as_ref()
            .and_then(|r| r.as_ref().err())
            .map(|e| e.as_str());
        let mut provider = super::provider::section(status, error);
        provider.insert(1, Row::new(Kind::Subsection, "", "Configured providers"));
        if let Some((start, end)) = section(&out, "providers") {
            provider[0].label = out[start].label.clone();
            if end > start + 1 {
                provider.push(Row::new(Kind::Subsection, "", "Configuration"));
                provider.extend(out[start + 1..end].iter().cloned());
            }
            out.splice(start..end, provider);
        } else {
            out.extend(provider);
        }
    }
    let reload = Button {
        id: "extensions-reload".into(),
        label: "Reload".into(),
        description: format!(
            "Run trusted {where_} extension code again. Then read the settings again. Stored settings stay unchanged.",
            where_ = if scoped {
                "machine and project"
            } else {
                "machine"
            }
        ),
    };
    let (start, end) = section(&out, "tools").unwrap_or_else(|| {
        out.push(Row::new(Kind::Section, "tools", "Tools"));
        (out.len() - 1, out.len())
    });
    out[start].button = Some(reload);
    let mut append = vec![Row::new(Kind::Subsection, "", "Extensions")];
    if extensions.is_empty() {
        let owner = if scoped { scope } else { "machine" };
        append.push(Row::new(
            Kind::Info,
            "",
            &format!("No extension settings for this {owner}."),
        ));
    }
    append.extend(project(&Value::Array(extensions), scoped));
    append.extend(super::mcp::section(
        mcp.ok(),
        mcp.err().map(String::as_str),
        scoped,
    ));
    out.splice(end..end, append);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[test]
    fn hides_disabled_children_and_sanitizes_even_nested_secrets() {
        let groups = json!([{"id":"general","title":"General","toggles":[{"id":"parent","type":"boolean","enabled":false,"children":[{"id":"secret","label":"Token","type":"string","editor":"secret","is_set":true,"value":"test-value","own_value":"test-own","inherited_value":"test-inherited"}]}]}]);
        let groups = sanitize_catalog(groups);
        assert!(!groups.to_string().contains("test-"));
        let rows = project(&groups, true);
        assert_eq!(rows.len(), 2);
        assert_eq!(rows[1].displayed_label(), " (inherited)");
        assert_eq!(
            rows[1].displayed_value(&Preferences::new()).as_deref(),
            Some("Off")
        );
    }
}
