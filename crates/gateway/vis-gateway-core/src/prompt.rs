//! Parts and exact text of the common system prompt. Hosts supply runtime text.

use serde::Serialize;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Audience {
    #[default]
    Leader,
    Subagent,
}

impl Audience {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Leader => "leader",
            Self::Subagent => "subagent",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Overrides {
    pub project_replace: Option<String>,
    pub global_replace: Option<String>,
    pub config: Option<String>,
    pub config_replaces: bool,
    pub caller: Option<String>,
    pub global_append: Option<String>,
    pub project_append: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PromptPart {
    pub owner: String,
    pub label: String,
    pub path: Option<String>,
    pub audience: Option<Audience>,
    pub content: String,
}

impl PromptPart {
    pub fn new(owner: impl Into<String>, label: impl Into<String>, content: String) -> Self {
        Self {
            owner: owner.into(),
            label: label.into(),
            content,
            path: None,
            audience: None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Section {
    pub tag: &'static str,
    pub content: String,
    pub parts: Vec<PromptPart>,
}

pub fn system_section(o: &Overrides, name: &str, common: &str, runtime: (&str, &str)) -> Section {
    let (runtime_id, rules) = runtime;
    let config = normalized(o.config.as_deref());
    let replace = normalized(o.project_replace.as_deref())
        .or_else(|| normalized(o.global_replace.as_deref()))
        .or_else(|| o.config_replaces.then(|| config.clone()).flatten());
    let mut parts = if let Some(text) = replace {
        vec![PromptPart::new("custom", "Custom system prompt", text)]
    } else {
        let name = if name.is_empty() { "Vis" } else { name };
        let (communication, block) = common
            .split_once("\n\n")
            .filter(|(first, _)| first.starts_with("## Communication\n"))
            .unwrap_or(("", common));
        let mut intro = format!("You are {name}.");
        let mut defaults = Vec::new();
        let mut communication = (!communication.is_empty())
            .then(|| PromptPart::new("vis", "Communication", communication.into()));
        let mut body = rules;
        if runtime_id == "python"
            && let Some(at) = rules.find("\n\n## Built-in tools\n")
        {
            let (instructions, tools) = rules.split_at(at);
            body = instructions;
            intro.push_str(
                " Your current runtime is Python 3. Use Python and the built-in tools below.",
            );
            defaults.push(PromptPart::new(
                "vis",
                "Built-in tools",
                tools.trim_start().into(),
            ));
            defaults.extend(communication.take());
        }
        defaults.insert(0, PromptPart::new("vis", "Agent name", intro));
        defaults.push(PromptPart::new("vis", "Common rules", block.into()));
        if !blank(body) {
            defaults.push(PromptPart::new(
                format!("runtime:{runtime_id}"),
                "Runtime rules",
                body.into(),
            ));
        }
        defaults.extend(communication);
        defaults
    };
    parts.extend(o.caller.as_deref().and_then(turn_rules));
    for (owner, label, text) in [
        (
            "config",
            "Config system_prompt",
            if o.config_replaces { None } else { config },
        ),
        (
            "file",
            "APPEND_SYSTEM.md",
            normalized(o.global_append.as_deref()),
        ),
        (
            "file",
            "APPEND_SYSTEM.md",
            normalized(o.project_append.as_deref()),
        ),
    ] {
        if let Some(text) = text {
            parts.push(PromptPart::new(owner, label, text));
        }
    }
    Section {
        tag: "system-prompt",
        content: wrap("system-prompt", &join_parts(&parts)),
        parts,
    }
}

pub fn turn_rules(text: &str) -> Option<PromptPart> {
    normalized(Some(text)).map(|body| PromptPart::new("turn", "Turn rules (goal, voice)", body))
}

/// The current turn can add rules after the base but before config and files.
pub fn add_turn_rules(section: &Section, part: PromptPart) -> Section {
    let mut section = section.clone();
    let index = section
        .parts
        .partition_point(|part| part.owner != "config" && part.owner != "file");
    if let Some(previous) = index
        .checked_sub(1)
        .and_then(|i| section.parts.get_mut(i))
        .filter(|p| p.owner == "turn")
    {
        let part_text = &mut previous.content;
        part_text.push_str("\n\n");
        part_text.push_str(&part.content);
    } else {
        section.parts.insert(index, part);
    }
    section.content = wrap(section.tag, &join_parts(&section.parts));
    section
}

pub fn join_parts(parts: &[PromptPart]) -> String {
    parts
        .iter()
        .map(|p| p.content.as_str())
        .collect::<Vec<_>>()
        .join("\n\n")
}
pub fn wrap(tag: &str, body: &str) -> String {
    format!(
        ";; -- {} --\n{body}{}",
        tag.replace('_', "-").to_ascii_uppercase(),
        if body.ends_with('\n') { "" } else { "\n" }
    )
}

pub fn normalize(text: &str) -> String {
    let text = text.replace("\r\n", "\n").replace('\r', "\n");
    let lines: Vec<_> = text
        .split('\n')
        .map(|s| s.trim_end_matches([' ', '\t']))
        .collect();
    let Some(first) = lines.iter().position(|s| !blank(s)) else {
        return String::new();
    };
    let Some(end) = lines.iter().rposition(|s| !blank(s)) else {
        return String::new();
    };
    let lines = lines.get(first..=end).unwrap_or_default();
    let indent = lines
        .iter()
        .filter(|s| !blank(s))
        .map(|s| s.len() - s.trim_start_matches([' ', '\t']).len())
        .min()
        .unwrap_or_default();
    let mut out = Vec::new();
    for line in lines {
        if blank(line) {
            if out.last() != Some(&"") {
                out.push("");
            }
        } else {
            out.push(line.get(indent..).unwrap_or(line));
        }
    }
    out.join("\n")
}

pub fn normalized(s: Option<&str>) -> Option<String> {
    s.map(normalize).filter(|s| !s.is_empty())
}
pub fn blank(s: &str) -> bool {
    s.chars().all(whitespace)
}

pub fn whitespace(c: char) -> bool {
    matches!(c, '\t'..='\r' | '\u{001c}'..=' ' | '\u{1680}' | '\u{2000}'..='\u{2006}' | '\u{2008}'..='\u{200a}' | '\u{2028}' | '\u{2029}' | '\u{205f}' | '\u{3000}')
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn python_lists_tools_before_communication_and_block_rules() {
        let runtime = ("python", "Python rules.\n\n## Built-in tools\n- show");
        for common in ["## Communication\nSpeak.\n\n## Block", "## Block"] {
            let section = system_section(&Overrides::default(), "", common, runtime);
            assert_eq!(
                section.content,
                format!(
                    ";; -- SYSTEM-PROMPT --\nYou are Vis. Your current runtime is Python 3. Use Python and the built-in tools below.\n\n## Built-in tools\n- show\n\n{common}\n\nPython rules.\n"
                )
            );
        }
    }

    #[test]
    fn system_parts_are_named_and_in_send_order() {
        let mut overrides = Overrides {
            caller: Some("  Turn rules  ".into()),
            config: Some("Config text".into()),
            global_append: Some("Global text".into()),
            project_append: Some("Project text".into()),
            ..Default::default()
        };
        let render =
            |o: &Overrides| system_section(o, "Fixture", "Shared rules", ("other", "Runtime text"));
        let section = render(&overrides);
        assert_eq!(
            section.content,
            ";; -- SYSTEM-PROMPT --\nYou are Fixture.\n\nShared rules\n\nRuntime text\n\nTurn rules\n\nConfig text\n\nGlobal text\n\nProject text\n"
        );
        let labels: Vec<_> = section.parts.iter().map(|p| p.label.as_str()).collect();
        assert_eq!(
            labels,
            [
                "Agent name",
                "Common rules",
                "Runtime rules",
                "Turn rules (goal, voice)",
                "Config system_prompt",
                "APPEND_SYSTEM.md",
                "APPEND_SYSTEM.md"
            ]
        );
        assert_eq!(section.parts[2].owner, "runtime:other");

        overrides.config_replaces = true;
        overrides.global_replace = Some("Global replacement".into());
        overrides.project_replace = Some("Project replacement".into());
        let section = render(&overrides);
        assert_eq!(section.parts[0].label, "Custom system prompt");
        assert_eq!(
            section.content,
            ";; -- SYSTEM-PROMPT --\nProject replacement\n\nTurn rules\n\nGlobal text\n\nProject text\n"
        );
    }
}
