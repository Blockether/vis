//! Show only tools from the session's admitted catalog.

use super::catalog::Catalog;
use vis_guest::runtime::PromptSections;

pub(super) fn sections(catalog: &Catalog) -> PromptSections {
    let mut capabilities = String::new();
    for (id, doc) in catalog.documented() {
        // The runtime documents its bindings for private gateway services.
        if id.starts_with("session.") {
            continue;
        }
        let first = doc.lines().next().unwrap_or_default();
        let bytes = capabilities
            .len()
            .saturating_add(id.len())
            .saturating_add(first.len());
        if bytes <= 32_762 {
            capabilities.push_str("- ");
            capabilities.push_str(id);
            if !first.is_empty() {
                capabilities.push_str(": ");
                capabilities.push_str(first);
            }
            capabilities.push('\n');
        }
    }
    PromptSections {
        core: "Call only the bound session tools. Tool arguments and authority are checked by the gateway.".into(),
        capabilities,
    }
}

#[cfg(test)]
#[test]
fn live_catalog_keeps_domain_tools_and_hides_internal_service_ids() {
    use vis_guest::runtime::services::binding;
    let catalog = Catalog::new([
        binding("session.show", &["path"], &[], "Read a file."),
        binding("council.run", &["tasks"], &[], "Start tasks."),
    ])
    .unwrap();
    let body = sections(&catalog).capabilities;
    assert!(body.contains("council.run"));
    assert!(!body.contains("session."));
}

#[cfg(test)]
#[test]
fn the_first_message_names_the_tools_of_the_session_and_leaves_the_rest_to_doc() {
    use vis_engine::prompt::{Audience, PromptInput, assemble};
    let desc = serde_json::from_value(serde_json::json!({
        "descriptor_version":1,"id":"fixture","display_name":"Fixture","language":"Fixture",
        "roles":["session"],"version":"1.0.0","session":{
            "tool":{"name":"run","source_parameter":"code","description":"Run code."},
            "state":{"ephemeral":"test"},
            "prompts":{
                "core":"Use the runtime.{{#languages}} {{languages}}: check.{{/languages}}{{#shell_on}} {{shell}}.{{/shell_on}}",
                "capabilities":"Sandbox."
            }
        }
    }))
    .unwrap();
    let first = |shell, languages, audience| {
        let (_, _, _, runtime) = super::package_tool(&desc, shell, None, languages).unwrap();
        let mut sections = assemble(&PromptInput::default(), &runtime, audience);
        sections.remove(0).content
    };
    let shell = crate::host::extensions::SHELL_VERB;
    for audience in [Audience::Leader, Audience::Subagent] {
        let body = first(true, "js, rs", audience);
        let start = format!("You are Vis.\n\nUse the runtime. js, rs: check. {shell}.\n\n");
        assert!(body.contains(&start), "{body}");
        assert!(body.contains("Before the first call say in one sentence"));
        let bare = first(false, "", audience);
        assert!(bare.contains("Use the runtime.\n\n"), "{bare}");
    }
}

#[cfg(test)]
#[test]
fn the_built_in_runtime_has_a_short_first_message() {
    use vis_engine::prompt::{Audience, PromptInput, assemble};
    let desc = &super::interpreter::LANGUAGE;
    let first = |shell| {
        let (_, _, _, runtime) = super::package_tool(desc, shell, Some("/repo"), "js, rs").unwrap();
        let mut sections = assemble(&PromptInput::default(), &runtime, Audience::Leader);
        sections.remove(0).content
    };
    let body = first(true);
    for text in [
        "show(",
        "grep(",
        "- js, rs: check",
        "fold_session(",
        "apropos(",
        "doc(",
    ] {
        assert!(body.contains(text), "{text}: {body}");
    }
    // Each session pays for this text in each step. Put help on a tool in its `doc` page.
    assert!(body.len() < 2_200, "{}", body.len());
    assert!(!body.contains("{{"), "{body}");
    let shell = crate::host::extensions::SHELL_VERB;
    assert!(body.contains(&format!("- {shell}: git")) && !first(false).contains(shell));
}
