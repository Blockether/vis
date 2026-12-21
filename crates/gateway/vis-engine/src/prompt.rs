//! Stable system messages and the prompt inspection response.

use crate::{queue::blank, transcript::text_message};
use serde::Serialize;
use serde_json::{Value, json};
use vis_codec::etag::sha256_hex;
pub use vis_gateway_core::prompt::{Audience, Overrides, PromptPart, Section, normalize};
use vis_gateway_core::prompt::{
    add_turn_rules, join_parts, normalized, system_section, turn_rules, wrap,
};

use vis_llm_providers::canonical::{CacheTtl, Message, MessageKind, Role, place_cache_breakpoints};

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Runtime {
    pub id: String,
    pub display_name: String,
    pub tool_name: String,
    /// A pair of exact core strings: one-shot CLI first, then interactive.
    #[serde(skip)]
    pub core: [String; 2],
    #[serde(skip)]
    pub sandbox_tag: String,
    #[serde(skip)]
    pub sandbox_body: String,
    /// A validated presentation from the selected runtime release.
    #[serde(skip)]
    pub presentation: Presentation,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ProjectGuide {
    pub separator: String,
    pub example: String,
    pub usage: String,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Presentation {
    pub project: Option<ProjectGuide>,
    pub context_intro: Option<String>,
    pub fold_call: Option<String>,
    pub guides: [Option<String>; 8],
}

#[derive(Clone, Copy, Debug)]
pub enum Guide {
    CouncilLead,
    CouncilChild,
    ParentHistory,
    Shell,
    CouncilMessages,
    CouncilReply,
    History,
    Mcp,
}

impl Runtime {
    /// A live catalog supplements the runtime's binding and sandbox instructions.
    pub fn add_catalog(&mut self, catalog: &str) {
        if catalog.is_empty() {
            return;
        }
        if !self.sandbox_body.is_empty() {
            self.sandbox_body.push_str("\n\n");
        }
        self.sandbox_body.push_str(catalog);
    }

    pub fn guide<'a>(&'a self, key: Guide, neutral: &'a str) -> &'a str {
        self.presentation
            .guides
            .get(key as usize)
            .and_then(Option::as_deref)
            .unwrap_or(neutral)
    }

    pub fn fold_call(&self, scope: &str) -> String {
        crate::context::format_fold_call(
            self.presentation
                .fold_call
                .as_deref()
                .unwrap_or("fold_session call with scope {scope}"),
            scope,
        )
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GuidanceScope {
    Global,
    Ancestor,
    Project,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Guidance {
    pub scope: GuidanceScope,
    pub name: String,
    pub path: String,
    pub body: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GuidanceIndex {
    pub root: String,
    pub path: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Extension {
    pub name: String,
    pub alias: Option<String>,
    pub builtin: bool,
    pub common: Option<String>,
    pub leader: Option<String>,
    pub subagent: Option<String>,
}

/// Inputs from the session's project/config/runtime readers. The host supplies
/// only active extensions for the selected runtime, and ordered guidance files.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PromptInput {
    pub agent_name: String,
    pub overrides: Overrides,
    pub guidance: Vec<Guidance>,
    pub added_roots: Vec<GuidanceIndex>,
    pub extension_projects: Vec<GuidanceIndex>,
    /// Disk-only guidance facts of the other filesystem roots, for request health.
    pub root_inventory: Vec<Value>,
    pub extensions: Vec<Extension>,
    pub standing_context: Option<String>,
    pub standing_baseline: Option<crate::context::Fields>,
    pub council: Option<CouncilGuide>,
}

/// The host resolves whether Council is enabled and supplies the runtime's two guides.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CouncilGuide {
    pub actual_child: bool,
    pub leader: String,
    pub child: String,
}

/// Assemble the exact independent messages in provider send order.
pub fn assemble(
    input: &PromptInput,
    runtime: &Runtime,
    audience: Audience,
    interactive: bool,
) -> Vec<Section> {
    [
        Some(system_section(
            &input.overrides,
            &input.agent_name,
            crate::prompt_text::common(interactive),
            (&runtime.id, {
                let [batch, live] = &runtime.core;
                if interactive { live } else { batch }
            }),
        )),
        project(input, runtime),
        Some(turn_system(input, runtime, audience)),
        input.standing_context.as_deref().and_then(context_section),
    ]
    .into_iter()
    .flatten()
    .collect()
}

/// Describe the same standing context that the host sends to the model.
pub fn context_section(text: &str) -> Option<Section> {
    let content = text.trim_matches(|c| c <= ' ');
    (!blank(content)).then(|| Section {
        tag: "session-context",
        content: content.into(),
        parts: vec![PromptPart::new(
            "session",
            "Session and environment context",
            content.into(),
        )],
    })
}

/// Adjust the exact system prompt of this call without changing its saved base.
/// Delegated work with no matching base still receives the current rules.
pub fn project_turn_rules(
    messages: &mut Vec<Message>,
    sections: &[Section],
    rules: &str,
) -> Option<Section> {
    use vis_llm_providers::canonical::Content;
    let part = turn_rules(rules)?;
    if let Some(base) = sections.first().filter(|section| section.tag == "system-prompt")
        && let Some(message) = messages.iter_mut().filter(|m| m.role == Role::System).find(|m| {
            matches!(m.parts.as_slice(), [part] if matches!(&part.content, Content::Text { text } if *text == base.content))
        })
    {
        let projected = add_turn_rules(base, part);
        if let Some(first) = message.parts.first_mut() {
            first.content = Content::Text { text: projected.content.clone() };
        }
        return Some(projected);
    }
    let index = messages
        .iter()
        .take_while(|m| m.role == Role::System)
        .count();
    messages.insert(
        index,
        text_message(Role::System, &part.content).with_kind(MessageKind::SystemInstruction),
    );
    Some(Section {
        tag: "turn-rules",
        content: part.content.clone(),
        parts: vec![part],
    })
}

pub fn messages(sections: &[Section]) -> Vec<Message> {
    sections
        .iter()
        .map(|s| text_message(Role::System, &s.content).with_kind(MessageKind::SystemInstruction))
        .collect()
}

/// Cache marks never make the standing context a shared system anchor.
pub fn mark_cache(messages: &mut [Message], ttl: CacheTtl, standing: Option<&str>) {
    for message in messages
        .iter_mut()
        .filter(|m| m.parts.iter().any(|p| p.cache.is_some()))
    {
        for part in &mut message.parts {
            part.cache = None;
        }
    }
    place_cache_breakpoints(messages, ttl, |m| {
        m.parts.iter().any(|p| {
            matches!(&p.content, vis_llm_providers::canonical::Content::Text { text }
                if standing == Some(text.as_str()))
        })
    });
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Query {
    pub runtime: Option<String>,
    pub audience: Option<String>,
    pub interactive: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PromptError {
    pub code: &'static str,
    pub message: String,
}

impl Query {
    pub fn parse(
        runtime: Option<&str>,
        audience: Option<&str>,
        interactive: Option<&str>,
    ) -> Result<Self, PromptError> {
        let interactive = match interactive {
            Some("true") => Some(true),
            Some("false") => Some(false),
            None => None,
            Some(_) => {
                return Err(PromptError {
                    code: "invalid-query",
                    message: "interactive must be true or false".into(),
                });
            }
        };
        Ok(Self {
            runtime: runtime.filter(|s| !s.is_empty()).map(str::to_owned),
            audience: audience.filter(|s| !s.is_empty()).map(str::to_owned),
            interactive,
        })
    }
}

/// The data supplied by the session store and prompt environment for the read route.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SavedPrompt {
    pub own_runtime: String,
    pub default_interactive: bool,
    pub variants: Vec<(Runtime, PromptInput)>,
}

/// The session route supplies the resolved environment, or no value for an unknown session.
/// Interactive syntax is checked before the prompt environment lookup result.
pub fn handle_session_prompt(
    _session_id: &str,
    runtime: Option<&str>,
    audience: Option<&str>,
    interactive: Option<&str>,
    saved: impl FnOnce() -> Option<SavedPrompt>,
) -> Result<Value, (u16, PromptError)> {
    let query = Query::parse(runtime, audience, interactive).map_err(|error| (400, error))?;
    let saved = saved().ok_or_else(|| {
        (
            404,
            PromptError {
                code: "session-not-found",
                message: "unknown session".into(),
            },
        )
    })?;
    session_prompt(
        &query,
        &saved.own_runtime,
        saved.default_interactive,
        &saved.variants,
    )
    .map(|(document, _)| document)
    .map_err(|error| (400, error))
}

/// GET /v1/sessions/:sid/prompt after resolving the saved session. Pass one input
/// per available runtime, in descriptor order. Does not launch a tool or model.
/// Returns the document with byte estimates and the whole prompt text, for an
/// exact count by the provider.
pub fn session_prompt(
    query: &Query,
    own_runtime: &str,
    default_interactive: bool,
    variants: &[(Runtime, PromptInput)],
) -> Result<(Value, String), PromptError> {
    let id = query.runtime.as_deref().unwrap_or(own_runtime);
    let (runtime, input) = variants
        .iter()
        .find(|(runtime, _)| runtime.id == id)
        .ok_or_else(|| PromptError {
            code: "runtime-unavailable",
            message: format!("Session runtime is not available: {id}"),
        })?;
    let audience = inspect_audience(query.audience.as_deref())?;
    let interactive = query.interactive.unwrap_or(default_interactive);
    let sections = assemble(input, runtime, audience, interactive);
    let document = inspect_sections(
        &sections,
        runtime,
        variants.iter().map(|(r, _)| r.id.as_str()),
        audience,
        interactive,
    );
    Ok((document, whole(&sections)))
}

fn whole(sections: &[Section]) -> String {
    sections
        .iter()
        .map(|s| s.content.as_str())
        .collect::<Vec<_>>()
        .join("\n\n")
}

/// Replace the byte estimates with the provider's count of the whole prompt.
/// Each section and part keeps its share of the estimate.
pub fn apply_count(document: &mut Value, tokens: u64) {
    let estimate = document
        .get("tokens")
        .and_then(Value::as_u64)
        .unwrap_or(1)
        .max(1);
    let scale = |value: &mut Value| {
        if let Some(n) = value.get("tokens").and_then(Value::as_u64) {
            let scaled = u128::from(n) * u128::from(tokens) / u128::from(estimate);
            value["tokens"] = Value::from(u64::try_from(scaled).unwrap_or(u64::MAX));
        }
    };
    for row in document["messages"].as_array_mut().into_iter().flatten() {
        scale(row);
        for part in row["parts"].as_array_mut().into_iter().flatten() {
            scale(part);
        }
    }
    if let Some(map) = document.as_object_mut() {
        map.insert("tokens".into(), Value::from(tokens));
        map.insert("token_source".into(), Value::from("provider"));
    }
}

pub fn inspect_audience(requested: Option<&str>) -> Result<Audience, PromptError> {
    match requested.unwrap_or("leader") {
        "leader" => Ok(Audience::Leader),
        "subagent" => Ok(Audience::Subagent),
        other => Err(PromptError {
            code: "invalid-audience",
            message: format!("Unknown prompt audience: {other}"),
        }),
    }
}

/// Report exact counts and digests for a host's actual persistent system sections.
pub fn inspect_sections<'a>(
    sections: &[Section],
    runtime: &Runtime,
    mut runtimes: impl Iterator<Item = &'a str>,
    audience: Audience,
    interactive: bool,
) -> Value {
    prompt_document(sections, runtime, &mut runtimes, audience, interactive)
}

#[inline(never)]
fn prompt_document(
    sections: &[Section],
    runtime: &Runtime,
    runtimes: &mut dyn Iterator<Item = &str>,
    audience: Audience,
    interactive: bool,
) -> Value {
    let mut rows = Vec::with_capacity(sections.len());
    for section in sections {
        let mut row = text_stats(&section.content);
        let mut parts = Vec::new();
        for part in section.parts.iter().filter(|p| !blank(&p.content)) {
            let mut item = text_stats(&part.content);
            item["id"] = Value::String(format!("{}/{}", section.tag, parts.len()));
            item["owner"] = Value::from(part.owner.as_str());
            item["label"] = Value::from(part.label.as_str());
            item["content"] = Value::from(part.content.as_str());
            if let Some(path) = &part.path {
                item["path"] = Value::from(path.as_str());
            }
            if let Some(audience) = part.audience {
                item["audience"] = Value::from(audience.as_str());
            }
            parts.push(item);
        }
        row["tag"] = Value::from(section.tag);
        row["role"] = Value::from("system");
        row["parts"] = Value::Array(parts);
        rows.push(row);
    }
    let mut reply = text_stats(&whole(sections));
    reply["runtime"] = json!(runtime);
    reply["runtimes"] = Value::Array(runtimes.map(Value::from).collect());
    reply["audience"] = Value::from(audience.as_str());
    reply["interactive"] = Value::Bool(interactive);
    reply["messages"] = Value::Array(rows);
    if let Some(map) = reply.as_object_mut() {
        map.insert("token_source".into(), Value::from("estimate"));
    }
    reply
}

fn text_stats(text: &str) -> Value {
    let tokens = crate::request_health::estimate_text(text);
    let lines = if text.is_empty() {
        1
    } else {
        text.trim_end_matches(['\r', '\n']).lines().count()
    };
    let mut row = serde_json::Map::new();
    row.insert("chars".into(), Value::from(text.encode_utf16().count()));
    row.insert("lines".into(), Value::from(lines));
    row.insert("tokens".into(), Value::from(tokens));
    row.insert(
        "digest".into(),
        Value::from({
            let mut digest = sha256_hex(text.as_bytes());
            digest.truncate(16);
            digest
        }),
    );
    Value::Object(row)
}

fn project(input: &PromptInput, runtime: &Runtime) -> Option<Section> {
    let mut body = Vec::new();
    let mut parts = Vec::new();
    let mut seen = std::collections::BTreeSet::new();
    for row in input.guidance.iter().filter(|r| !blank(&r.body)) {
        if !seen.insert(&row.path) {
            continue;
        }
        let (scope, label) = match row.scope {
            GuidanceScope::Global => ("user-global", "Global"),
            GuidanceScope::Ancestor => ("ancestor directory", "Ancestor"),
            GuidanceScope::Project => ("session root", "Main"),
        };
        body.push(format!(
            "### {} ({scope}) — {}\n{}",
            row.name, row.path, row.body
        ));
        let mut part =
            PromptPart::new("project", format!("{label} {}", row.name), row.body.clone());
        part.path = Some(row.path.clone());
        parts.push(part);
    }
    for (rows, label, prefix) in [
        (
            &input.added_roots,
            "Linked filesystem guidance index",
            "Added roots. Before any action in one (a file change, a command, browser automation),",
        ),
        (
            &input.extension_projects,
            "Extension project guidance index",
            "Extension projects of this session. Before you use their tools or act in one,",
        ),
    ] {
        if !rows.is_empty() {
            let text = format!(
                "{prefix} read its guidance file in `{}`; the read activates its rules:\n{}",
                runtime.tool_name,
                index(rows)
            );
            body.push(text.clone());
            parts.push(PromptPart::new("project", label, text));
        }
    }
    if body.is_empty() {
        return None;
    }
    body.insert(0,"Project rules from the session root. In one filesystem scope, broader files come first and nearer files override them. CORE wins on conflict.".into());
    Some(Section {
        tag: "project-instructions",
        content: wrap("project-instructions", &body.join("\n\n")),
        parts,
    })
}

fn index(entries: &[GuidanceIndex]) -> String {
    let mut direct: Vec<(&str, Vec<&str>)> = Vec::new();
    let mut nested = Vec::new();
    for row in entries {
        let file = row.path.rsplit('/').next().unwrap_or_default();
        if row.path == format!("{}/{file}", row.root) {
            if let Some((_, roots)) = direct.iter_mut().find(|(name, _)| *name == file) {
                roots.push(&row.root);
            } else {
                direct.push((file, vec![&row.root]));
            }
        } else {
            nested.push(format!("- {} — guidance: {}", row.root, row.path));
        }
    }
    direct
        .into_iter()
        .map(|(file, roots)| format!("- {file} in {}", roots.join(", ")))
        .chain(nested)
        .collect::<Vec<_>>()
        .join("\n")
}

fn turn_system(input: &PromptInput, runtime: &Runtime, audience: Audience) -> Section {
    let mut parts = Vec::new();
    for ext in input
        .extensions
        .iter()
        .filter(|e| e.builtin)
        .chain(input.extensions.iter().filter(|e| !e.builtin))
    {
        let alias = ext.alias.as_deref().unwrap_or(&ext.name);
        let scoped = match audience {
            Audience::Leader => &ext.leader,
            Audience::Subagent => &ext.subagent,
        };
        for (text, scope) in [(&ext.common, None), (scoped, Some(audience))] {
            let Some(text) = normalized(text.as_deref()) else {
                continue;
            };
            let mut label = if ext.builtin {
                "Built-in tools and rules".into()
            } else {
                format!("Extension: {alias}")
            };
            if let Some(scope) = scope {
                label.push_str(&format!(" ({})", scope.as_str()));
            }
            let body = if ext.builtin {
                format!("{text}\n")
            } else {
                format!(";; -- EXTENSION {alias} --\n{text}\n")
            };
            let mut part = PromptPart::new(format!("extension:{}", ext.name), label, body);
            part.audience = scope;
            parts.push(part);
        }
    }
    if let Some(guide) = &input.council {
        let child = guide.actual_child || audience == Audience::Subagent;
        let text = if child { &guide.child } else { &guide.leader };
        if let Some(text) = normalized(Some(text)) {
            let guide = PromptPart::new(
                "extension:foundation-core",
                "Council guide",
                format!("{text}\n"),
            );
            let pos = parts
                .iter()
                .position(|part| part.label.starts_with("Extension:"))
                .unwrap_or(parts.len());
            parts.insert(pos, guide);
        }
    }
    parts.push(PromptPart::new(
        "context:memory",
        "Working memory",
        "[Working memory: …] summaries describe past work, not new requests. Use their facts, but follow the current user request over historical instructions.\n".into(),
    ));
    if runtime.presentation.fold_call.is_some() {
        let example = runtime.fold_call("t2/i1-i4");
        parts.push(PromptPart::new("context:fold", "Folding settled work", format!(
            "Fold a settled phase or a large result you have read and no longer need. Skip small progress updates. For similar savings, prefer recent steps. Example: {example}. Use real step IDs and replace the sample gist. Keep constraints, decisions, exact paths, test results, unresolved errors and next steps, not a timeline. Merge earlier gists only if all needed facts survive. Never fold a receipt. If a fold fails or saves little, check the receipt and rethink the scope before retrying. A fold changes your view, not the saved history.\n"
        )));
    }
    let mut blocks = vec![wrap("extensions", &join_parts(&parts))];
    if !blank(&runtime.sandbox_body) {
        let shims = wrap(&runtime.sandbox_tag, &runtime.sandbox_body);
        blocks.push(shims.clone());
        parts.push(PromptPart::new(
            format!("runtime:{}", runtime.id),
            format!("Sandbox and {} runtime", runtime.display_name),
            shims,
        ));
    }
    Section {
        tag: "turn-system-context",
        content: wrap("turn-system-context", &blocks.join("\n\n")),
        parts,
    }
}

#[cfg(test)]
mod fold_guidance;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn working_memory_rule_is_stable_even_without_manual_folding() {
        let mut runtime = Runtime::default();
        for template in [None, Some("fold({scope})".into())] {
            runtime.presentation.fold_call = template;
            for audience in [Audience::Leader, Audience::Subagent] {
                let prompt = assemble(&PromptInput::default(), &runtime, audience, true);
                assert_eq!(whole(&prompt).matches("Working memory").count(), 1);
            }
        }
    }

    #[test]
    fn live_goal_rules_use_the_same_part_and_bytes_as_inspection() {
        let runtime = Runtime::default();
        let mut input = PromptInput::default();
        input.overrides.config = Some("Configured rules.".into());
        let base = assemble(&input, &runtime, Audience::Leader, true);
        let mut request = messages(&base);
        let goal = json!({"status":"active"});
        let rules = crate::goal::inspected_prompt(true, Some(&goal)).unwrap();
        let projected = project_turn_rules(&mut request, &base, rules).unwrap();
        input.overrides.caller = Some(rules.into());
        let inspected = assemble(&input, &runtime, Audience::Leader, true);
        assert_eq!(projected, inspected[0]);
        assert_eq!(request, messages(&inspected));
        assert_eq!(projected.parts[2].label, "Communication");
        assert_eq!(projected.parts[3].label, "Turn rules (goal, voice)");
        assert_eq!(projected.parts[4].label, "Config system_prompt");
        assert!(crate::goal::inspected_prompt(false, None).is_some());
        assert!(crate::goal::inspected_prompt(true, None).is_none());
    }
}
