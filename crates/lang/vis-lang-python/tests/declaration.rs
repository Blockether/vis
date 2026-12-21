//! The package declaration the host installs.

use serde_json::Value;

#[test]
fn the_declaration_matches_the_last_published_manifest() {
    let mut published: Value =
        serde_json::from_str(include_str!("fixtures/declaration.json")).expect("valid JSON");
    let declaration = vis_lang_python::declaration();
    assert_eq!(declaration["prompt"], vis_lang::PROMPT);
    assert!(declaration.get("implementations").is_none());
    assert_eq!(declaration["version"], env!("CARGO_PKG_VERSION"));
    let map = published.as_object_mut().expect("an object");
    map.remove("implementations");
    map.insert("version".into(), env!("CARGO_PKG_VERSION").into());
    assert_eq!(declaration, published);
}

#[test]
fn python_tools_do_not_observe_session_blocks() {
    let declaration = vis_lang_python::declaration();
    assert!(declaration.get("hooks").is_none());
    assert!(declaration.get("context").is_none());
}

#[test]
fn every_declared_tool_is_served() {
    let declaration = vis_lang_python::declaration();
    let tools = declaration["tools"].as_array().map_or(0, Vec::len)
        + declaration["groups"]
            .as_array()
            .into_iter()
            .flatten()
            .map(|group| group["methods"].as_array().map_or(0, Vec::len))
            .sum::<usize>();
    assert_eq!(tools, 9);
}
