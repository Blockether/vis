//! Skills: the `SKILL.md` folders that the host finds for a session.
//!
//! The host finds the skills (`extensions::Host::skills`). This module applies
//! the scoped switch of each skill, and makes the prompt listing, the slash rows
//! and the text of a `/skill:<name>` request. A skill is a document. The slash
//! names the skill and lets the model read it with `doc`, so no state is kept
//! between two requests.

use crate::{ApiError, Gateway, store::SessionFacts};
use serde::{Deserialize, Deserializer};
use serde_json::{Value, json};
use std::borrow::Cow;
use vis_contract::{
    foreign,
    settings::{SettingInheritance, SettingType},
};

/// The prefix of the setting ID of a skill switch.
pub const SETTING_PREFIX: &str = "skills_";
/// The slash prefix of a skill request.
pub const SLASH: &str = "/skill:";
/// The key of a turn request that holds the root of the turn. Only the
/// gateway sets it.
pub const TURN_ROOT: &str = "turn_root";
/// The setting group of the skill switches.
pub const GROUP: &str = "skills";

/// Where the host found a skill.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Source {
    /// A project folder of the session, an ancestor or a nested project.
    #[default]
    Project,
    /// A folder of the user or of an installed Claude Code plugin.
    Global,
    /// A folder that an installed extension package declares.
    Package,
}

/// A skill folder that an installed extension package declares.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PackageDir {
    pub package: String,
    pub dir: String,
    /// False when the declaration sets `settings: false`. Then the skill has
    /// no switch and follows its extension.
    pub own_setting: bool,
}

/// One skill that the host found.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Skill {
    /// The unique name. A package skill has the name `package/skill`.
    pub name: String,
    pub description: String,
    /// The folder of `SKILL.md`.
    pub dir: String,
    /// The other files of the folder, relative to it.
    pub resources: Vec<String>,
    /// The project that owns a project skill.
    pub project: Option<String>,
    pub source: Source,
    pub package: Option<String>,
    pub own_setting: bool,
}

impl Skill {
    /// The ID of the scoped switch of this skill.
    pub fn setting_id(&self) -> String {
        setting_id(&self.name)
    }
}

/// The ID of the scoped switch of the skill `name`.
pub fn setting_id(name: &str) -> String {
    format!(
        "{SETTING_PREFIX}{}",
        vis_codec::etag::sha256_hex(name.as_bytes())
    )
}

/// The setting row of a skill switch, or `None` for a skill without a switch.
pub fn setting_spec(skill: &Skill) -> Option<vis_config::SettingSpec> {
    skill.own_setting.then(|| vis_config::SettingSpec {
        id: skill.setting_id(),
        label: skill.name.clone(),
        description: (!skill.description.is_empty()).then(|| clip(&skill.description, 140)),
        kind: SettingType::Boolean,
        default: Value::Bool(true),
        scopes: vis_config::settings::SCOPES.into(),
        owner: skill.package.clone().unwrap_or_else(|| "vis".into()),
        inheritance: SettingInheritance::Override,
        group: Some(GROUP.into()),
        parent: None,
        choices: None,
        channels: None,
        editor: None,
        editor_options: None,
        is_experimental: false,
        is_secret: false,
        is_external: false,
        is_settings: true,
    })
}

/// Keep only the skills whose switch is not off. A skill without a switch stays.
pub fn enabled(
    skills: Vec<Skill>,
    values: &std::collections::BTreeMap<String, Value>,
) -> Vec<Skill> {
    skills
        .into_iter()
        .filter(|skill| {
            !skill.own_setting || values.get(&skill.setting_id()) != Some(&Value::Bool(false))
        })
        .collect()
}

/// All skills of the session, before the switches.
pub async fn found(g: &Gateway, facts: &SessionFacts) -> Result<Vec<Skill>, ApiError> {
    g.services().extensions.skills(facts).await
}

/// The skills that the session can use.
pub async fn available(g: &Gateway, facts: &SessionFacts) -> Result<Vec<Skill>, ApiError> {
    switched(g, facts, found(g, facts).await?).await
}

/// Keep the skills of `skills` that the switches of the session do not turn off.
pub async fn switched(
    g: &Gateway,
    facts: &SessionFacts,
    skills: Vec<Skill>,
) -> Result<Vec<Skill>, ApiError> {
    if !skills.iter().any(|skill| skill.own_setting) {
        return Ok(skills);
    }
    let specs = skills.iter().filter_map(setting_spec).collect();
    let values = crate::routes::settings::session_spec_values(g, &facts.session.id, specs).await?;
    Ok(enabled(skills, &values))
}

/// The slash rows of the skills, `/skill:<name>`.
pub fn slash_rows(skills: &[Skill]) -> Vec<Value> {
    skills
        .iter()
        .map(|skill| json!({"name":format!("{SLASH}{}", skill.name),"doc":clip(&skill.description, 140)}))
        .collect()
}

/// The skill name and the task of a `/skill:<name> [task]` request.
pub fn parse(request: &str) -> Option<(&str, &str)> {
    let rest = request.trim_start().strip_prefix(SLASH)?;
    let end = rest.find(char::is_whitespace).unwrap_or(rest.len());
    let (name, task) = rest.split_at_checked(end)?;
    (!name.is_empty()).then(|| (name, task.trim()))
}

/// The texts of a turn request that a skill replaces.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Asked {
    #[serde(deserialize_with = "owned")]
    request: Option<String>,
    #[serde(deserialize_with = "owned")]
    display_request: Option<String>,
}

/// A text with characters. A command name never starts in an empty one.
fn owned<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    let text = foreign::word(from)?.filter(|text| !text.is_empty());
    Ok(text.map(Cow::into_owned))
}

/// Replace a `/skill:<name> [task]` request with the text for the model. The
/// person continues to see the request that they wrote.
pub async fn expand(g: &Gateway, facts: &SessionFacts, body: &mut Value) -> Result<(), ApiError> {
    // Only a skill of a nested project sets the root of a turn.
    let Some(input) = body.as_object_mut() else {
        return Ok(());
    };
    input.remove(TURN_ROOT);
    let Asked {
        request: Some(request),
        display_request,
    } = foreign::view(&*input)
    else {
        return Ok(());
    };
    let Some((name, task)) = parse(&request) else {
        return Ok(());
    };
    let found = found(g, facts).await?;
    let Some(skill) = found.iter().find(|skill| skill.name == name) else {
        return Err(ApiError::new(
            400,
            "skill-unavailable",
            format!("No skill has the name {name}."),
        ));
    };
    if skill.own_setting {
        let values =
            crate::routes::settings::session_values(g, &facts.session.id, SETTING_PREFIX).await?;
        if values.get(&skill.setting_id()) == Some(&Value::Bool(false)) {
            return Err(ApiError::new(
                400,
                "skill-unavailable",
                format!("The skill {name} is off in this scope."),
            ));
        }
    }
    let text = request_text(skill, task, facts.root.as_deref());
    if display_request.is_none() {
        input.insert("display_request".into(), Value::String(request));
    }
    input.insert("request".into(), Value::String(text));
    if let Some(project) = nested(skill, facts.root.as_deref()) {
        input.insert(TURN_ROOT.into(), Value::String(project.to_owned()));
    }
    Ok(())
}

/// The project folder of a skill when it is below the session root. A
/// `/skill:` turn of such a skill runs in that folder, as the session root.
/// The folder of a skill above the session root is never a turn root: it
/// would give the turn more files than the session has.
pub fn nested<'a>(skill: &'a Skill, root: Option<&str>) -> Option<&'a str> {
    let root = std::path::Path::new(root?);
    owner(skill, Some(&root.to_string_lossy()))
        .filter(|owner| std::path::Path::new(owner).starts_with(root))
}

/// The text for the model of a `/skill:<name> [task]` request. It names the
/// skill and does not copy it: the model reads it with `doc` when it is not
/// already in the conversation.
pub fn request_text(skill: &Skill, task: &str, root: Option<&str>) -> String {
    let name = &skill.name;
    let mut text = format!(
        "Use the skill \"{name}\" for this task: call the bound `doc` function with \"{name}\" unless its SKILL.md is already in this conversation, then follow it as written."
    );
    if let Some(owner) = owner(skill, root) {
        text.push_str(&format!(
            "\n\nThis skill belongs to the project at {owner}. Work under that directory: its paths, guidance and tools are relative to it."
        ));
    }
    if !skill.resources.is_empty() {
        text.push_str("\n\nBundled resources (read them with the file tools as necessary):");
        for file in &skill.resources {
            text.push_str(&format!("\n- {}/{file}", skill.dir));
        }
    }
    if !task.is_empty() {
        text.push_str(&format!("\n\nTask: {task}"));
    }
    text
}

/// List names and project paths. `apropos` searches the descriptions.
pub fn listing(skills: &[Skill], root: Option<&str>) -> Option<String> {
    if skills.is_empty() {
        return None;
    }
    let mut text = String::from(
        "Skills: use `apropos` for descriptions. Read SKILL.md with `doc` by name (read-only). For `[project]` skills, work in the named directory.",
    );
    for skill in skills {
        text.push_str("\n  ");
        text.push_str(&skill.name);
        if let Some(owner) = owner(skill, root) {
            let label = root
                .and_then(|root| owner.strip_prefix(root.trim_end_matches('/')))
                .and_then(|rest| rest.strip_prefix('/'))
                .unwrap_or(owner);
            text.push_str(&format!(" [{label}]"));
        }
    }
    Some(text)
}

/// The project that owns a skill, when it is not the session root.
fn owner<'a>(skill: &'a Skill, root: Option<&str>) -> Option<&'a str> {
    skill.project.as_deref().filter(|owner| {
        root.is_none_or(|root| owner.trim_end_matches('/') != root.trim_end_matches('/'))
    })
}

fn clip(text: &str, max: usize) -> String {
    if text.chars().count() <= max {
        return text.to_owned();
    }
    let mut out: String = text.chars().take(max.saturating_sub(1)).collect();
    out.push('…');
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;

    fn skill(name: &str, project: Option<&str>) -> Skill {
        Skill {
            name: name.into(),
            description: "Do the work.".into(),
            dir: format!("/repo/.agents/skills/{name}"),
            project: project.map(str::to_owned),
            own_setting: true,
            ..Skill::default()
        }
    }

    #[test]
    fn only_a_skill_below_the_session_root_sets_the_turn_root() {
        let root = Some("/repo");
        assert_eq!(
            nested(&skill("web", Some("/repo/apps/web")), root),
            Some("/repo/apps/web")
        );
        assert_eq!(nested(&skill("own", Some("/repo")), root), None);
        assert_eq!(nested(&skill("up", Some("/")), root), None);
        assert_eq!(nested(&skill("near", Some("/repo2/x")), root), None);
        assert_eq!(nested(&skill("user", None), root), None);
        assert_eq!(nested(&skill("web", Some("/repo/apps/web")), None), None);
    }

    #[test]
    fn a_slash_request_names_the_skill_its_owner_resources_and_task() {
        assert_eq!(
            parse(" /skill:review  the 2.1 branch "),
            Some(("review", "the 2.1 branch"))
        );
        assert_eq!(parse("/skill:"), None);
        assert_eq!(parse("/skills"), None);
        let mut nested = skill("web", Some("/repo/apps/web"));
        nested.resources = vec!["scripts/check.sh".into()];
        assert_eq!(
            request_text(&nested, "fix it", Some("/repo")),
            "Use the skill \"web\" for this task: call the bound `doc` function with \"web\" unless its SKILL.md is already in this conversation, then follow it as written.\n\nThis skill belongs to the project at /repo/apps/web. Work under that directory: its paths, guidance and tools are relative to it.\n\nBundled resources (read them with the file tools as necessary):\n- /repo/.agents/skills/web/scripts/check.sh\n\nTask: fix it"
        );
        assert!(!request_text(&skill("own", Some("/repo")), "", Some("/repo")).contains("belongs"));
    }

    #[test]
    fn the_listing_tags_a_nested_project_and_a_switch_removes_a_skill() {
        let skills = vec![
            skill("own", Some("/repo")),
            skill("web", Some("/repo/apps/web")),
        ];
        assert_eq!(
            listing(&skills, Some("/repo"))
                .unwrap()
                .lines()
                .skip(1)
                .collect::<Vec<_>>(),
            ["  own", "  web [apps/web]"]
        );
        let off = BTreeMap::from([(setting_id("own"), Value::Bool(false))]);
        let left = enabled(skills, &off);
        assert_eq!(
            left.iter().map(|s| s.name.as_str()).collect::<Vec<_>>(),
            ["web"]
        );
        assert!(listing(&[], None).is_none());
        assert_eq!(setting_id("local-tool").len(), SETTING_PREFIX.len() + 64);
    }
}
