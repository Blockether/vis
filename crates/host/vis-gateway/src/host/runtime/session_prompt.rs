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
