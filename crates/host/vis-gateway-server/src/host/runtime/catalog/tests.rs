use super::*;
use serde_json::json;
use vis_guest::runtime::services::binding;

#[test]
fn configure_uses_the_same_declarations_as_legacy() {
    let rows = crate::host::runtime::bindings::with_session_services(vec![], true);
    let catalog = Catalog::new(rows.clone()).unwrap();
    let frame = json!({"id":7,"op":"configure","revision":3,"context":vis_testkit::load_fixture("session-context"),"tools":catalog.tools()});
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
fn a_refused_admit_names_the_argument_and_the_ones_it_takes() {
    let catalog = Catalog::new(crate::host::runtime::bindings::session_services(true)).unwrap();
    let message = |args: Value| {
        let error = catalog
            .admit("session.task_operation", args.as_object().unwrap())
            .unwrap_err();
        let envelope = error.envelope();
        envelope["error"]["message"]
            .as_str()
            .unwrap_or_default()
            .to_owned()
    };
    let missing = message(json!({"handle":{"id":"a18","token":"t"}}));
    assert!(
        missing.contains("missing required \"operation\""),
        "{missing}"
    );
    assert!(missing.contains("It takes handle, operation."), "{missing}");
    let unknown =
        message(json!({"handle":{"id":"a18","token":"t"},"operation":"snapshot","op":"cancel"}));
    assert!(unknown.contains("unknown \"op\""), "{unknown}");
    assert!(
        catalog
            .admit(
                "session.task_operation",
                json!({"handle":{"id":"a18","token":"t"},"operation":"snapshot"})
                    .as_object()
                    .unwrap()
            )
            .is_ok()
    );
}

#[test]
fn catalog_refuses_ambiguous_paths_atomically() {
    let tool = |name| binding(name, &[], &[], "");
    for (a, b) in [("a.tool-name", "a/tool_name"), ("a", "a.name"), ("a", "a")] {
        assert!(Catalog::new([tool(a), tool(b)]).is_err());
    }
    assert!(Catalog::new([tool("gather")]).is_err());
    assert!(Catalog::new([tool("ctx.name")]).is_err());
}
