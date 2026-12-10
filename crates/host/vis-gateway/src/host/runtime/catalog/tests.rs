use super::*;
use serde_json::json;
use vis_guest::runtime::services::binding;

#[test]
fn configure_uses_the_same_declarations_as_legacy() {
    let rows = crate::host::runtime::bindings::with_session_services(vec![], true);
    let catalog = Catalog::new(rows.clone()).unwrap();
    let frame = json!({"id":7,"op":"configure","revision":3,"context":{},"tools":catalog.tools()});
    vis_testkit::validate_schema("runtime-session", "configure", &frame).unwrap();
    assert_eq!(frame["tools"].as_array().unwrap().len(), rows.len());
    let ask = frame["tools"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == "session.ask_form")
        .unwrap();
    assert_eq!(ask["path"], json!(["session", "ask_form"]));
    assert_eq!(
        ask["params"],
        json!([{"name":"request","kind":"positional_or_keyword","required":true}])
    );
    assert!(
        catalog
            .admit(
                "session.ask_form",
                json!({"request":{}}).as_object().unwrap()
            )
            .is_ok()
    );
    assert!(catalog.admit("session.ask_form", &Object::new()).is_err());
    assert!(
        catalog
            .admit(
                "session.ask_form",
                json!({"request":{},"session_id":"smuggled"})
                    .as_object()
                    .unwrap()
            )
            .is_err()
    );
    assert!(
        catalog
            .admit("session.grep", json!({"query":"foo"}).as_object().unwrap())
            .is_ok()
    );
    assert!(catalog.admit("unknown", &Object::new()).is_err());
}

#[test]
fn catalog_refuses_ambiguous_paths_atomically() {
    let tool = |name| binding(name, &[], &[], "");
    for (a, b) in [("a.tool-name", "a/tool_name"), ("a", "a.name"), ("a", "a")] {
        assert!(Catalog::new([tool(a), tool(b)]).is_err());
    }
    assert!(Catalog::new([tool("gather")]).is_err());
}
