//! Show only tools from the session's admitted catalog.

use super::catalog::Catalog;

/// The prompt list of the tools of a session.
pub(super) fn tool_list(catalog: &Catalog) -> String {
    let mut list = String::new();
    for (id, doc) in catalog.documented() {
        let first = doc.lines().next().unwrap_or_default();
        let bytes = list
            .len()
            .saturating_add(id.len())
            .saturating_add(first.len());
        if bytes <= 32_762 {
            list.push_str("- ");
            list.push_str(id);
            if !first.is_empty() {
                list.push_str(": ");
                list.push_str(first);
            }
            list.push('\n');
        }
    }
    list
}

#[cfg(test)]
#[test]
fn the_live_catalog_leaves_out_the_built_in_tools() {
    use vis_contract::{runtime::ToolBinding, services::binding};
    let catalog = Catalog::new([
        binding("show", &["path"], &[], "Read a file."),
        ToolBinding {
            is_built_in: false,
            ..binding("council.run", &["tasks"], &[], "Start tasks.")
        },
    ])
    .unwrap();
    let body = tool_list(&catalog);
    assert!(body.contains("council.run"));
    assert!(!body.contains("show"));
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
            let verb = binding.tool;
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
