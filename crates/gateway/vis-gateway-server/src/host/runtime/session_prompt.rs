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
fn first_system_message_teaches_bound_verbs_before_worker_start() {
    use vis_contract::sessions::SessionRole;
    use vis_engine::prompt::{PromptInput, assemble};
    let desc = serde_json::from_value(serde_json::json!({
        "descriptor_version":1,"id":"fixture","display_name":"Fixture","language":"Fixture",
        "roles":["session"],"version":"1.0.0","session":{
            "tool":{"name":"run","source_parameter":"code","description":"Run code."},
            "state":{"ephemeral":"test"},
            "prompts":{"core":"Use the runtime.","capabilities":"Sandbox."}
        }
    }))
    .unwrap();
    let (_, _, _, runtime) = super::package_tool(&desc, false, None).unwrap();
    for audience in [SessionRole::Leader, SessionRole::Subagent] {
        let sections = assemble(&PromptInput::default(), &runtime, audience);
        let body = &sections.first().unwrap().content;
        assert!(body.contains("Use the runtime."));
        for binding in super::bindings::with_session_services(Vec::new(), false) {
            let verb = binding.tool.strip_prefix("session.").unwrap();
            let prefix = format!("- `{verb}`: ");
            assert_eq!(body.matches(&prefix).count(), 1, "{verb}: {body}");
        }
        assert!(body.contains("Prefer the project language tools over the shell"));
        assert!(body.contains("One `check` call covers types and lint together"));
        // A project rule that names a command must not send the model to the shell.
        assert!(!body.contains("project rules ask for it"));
        assert!(body.contains("`show`: Read numbered lines"));
        assert!(body.contains("`edit`: Edit an existing file"));
        assert!(body.contains("Do not reuse tool names"));
        assert!(body.contains("1-based") && body.contains("exactly once"));
        assert!(!body.contains("`session.") && !body.contains("__vis_"));
    }
}
