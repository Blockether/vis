use super::*;
use serde_json::{Value, json};
use vis_contract::{runtime::ToolParameter, services::binding};

fn named(args: Value) -> Arguments {
    let Value::Object(args) = args else {
        panic!("arguments have names");
    };
    args.into()
}

#[test]
fn a_built_in_tool_has_the_name_that_a_model_writes() {
    let rows = crate::host::runtime::bindings::with_session_services(vec![], true);
    let catalog = Catalog::new(rows.clone()).unwrap();
    let frame = json!({"id":7,"op":"configure","revision":3,"context":vis_testkit::load_fixture("session-context"),"tools":catalog.tools()});
    vis_testkit::validate_schema("runtime-session", "configure", &frame).unwrap();
    assert_eq!(frame["tools"].as_array().unwrap().len(), rows.len());
    let ask = frame["tools"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == "ask_form")
        .unwrap();
    assert_eq!(ask["path"], json!(["ask_form"]));
    assert_eq!(ask["is_built_in"], json!(true));
    assert_eq!(
        ask["params"],
        json!([{"name":"request","kind":"positional_or_keyword","required":true}])
    );
    assert!(
        catalog
            .admit("ask_form", named(json!({"request":{}})))
            .is_ok()
    );
    assert!(catalog.admit("ask_form", Arguments::default()).is_err());
    assert!(
        catalog
            .admit(
                "ask_form",
                named(json!({"request":{},"session_id":"smuggled"}))
            )
            .is_err()
    );
    assert!(catalog.admit("grep", named(json!({"query":"foo"}))).is_ok());
    assert!(catalog.admit("unknown", Arguments::default()).is_err());
}

/// The worker sends the smallest request that the schema of the shell service allows.
#[test]
fn a_shell_task_stops_without_options() {
    let catalog = Catalog::new(vis_contract::services::bindings(true).collect::<Vec<_>>()).unwrap();
    for operation in ["cancel", "snapshot"] {
        let request = json!({"handle":{"id":"p1","token":"t"},"operation":operation});
        let admitted = catalog.admit(vis_contract::services::SHELL_OPERATION, named(request));
        assert!(admitted.is_ok(), "{operation}");
    }
}

#[test]
fn a_refused_admit_names_the_argument_and_the_ones_it_takes() {
    let catalog = Catalog::new(crate::host::runtime::bindings::session_services(true)).unwrap();
    let message = |args: Value| {
        let error = catalog.admit("task.operation", named(args)).unwrap_err();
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
                "task.operation",
                named(json!({"handle":{"id":"a18","token":"t"},"operation":"snapshot"}))
            )
            .is_ok()
    );
}

#[test]
fn a_call_has_the_same_arguments_by_place_by_name_and_mixed() {
    let catalog = Catalog::new(crate::host::runtime::bindings::session_services(true)).unwrap();
    let handle = json!({"id":"a18","token":"t"});
    let whole = json!({"handle":handle,"operation":"snapshot"});
    let mixed = Arguments {
        positional: vec![handle.clone()],
        ..named(json!({"operation":"snapshot"}))
    };
    for args in [
        named(whole.clone()),
        vec![handle, json!("snapshot")].into(),
        mixed,
    ] {
        let bound = catalog.admit("task.operation", args).unwrap();
        assert_eq!(json!(bound), whole);
    }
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

#[test]
fn language_calls_bind_once_and_validate_only_the_selected_runner() {
    let rows = [
        binding(
            "rs.run_tests",
            &[],
            &["package", "keyword"],
            "Test with Cargo.",
        ),
        binding(
            "py.run_tests",
            &[],
            &["coverage", "keyword"],
            "Test with pytest.",
        ),
        binding("rs.workspace", &[], &[], "List packages."),
        binding("py.repl_eval", &["code"], &[], "Evaluate code."),
        binding("other.run_tests", &[], &[], "Unrelated extension."),
    ];
    let catalog = Catalog::new(rows).unwrap();
    let tools = catalog.tools();
    assert_eq!(tools.len(), 5);
    let eval = tools.iter().find(|row| row.id == "py.repl_eval").unwrap();
    assert_eq!(eval.path, ["py", "repl_eval"]);
    assert_eq!(eval.params, [ToolParameter::new("code", true)]);
    let route = |id, args: Value| catalog.admit(id, named(args));
    for (id, args) in [
        ("rs.run_tests", json!({"package":"sample"})),
        ("py.run_tests", json!({"coverage":true})),
        ("other.run_tests", json!({})),
    ] {
        assert_eq!(json!(route(id, args.clone()).unwrap()), args, "{id}");
    }
    assert!(route("rs.run_tests", json!({"coverage":true})).is_err());
    assert!(route("py.run_tests", json!({"language":"python"})).is_err());
    assert!(route("py.repl_eval", json!({})).is_err());
    assert!(route("lang.run_tests", json!({"language":"rust"})).is_err());
    let frame = json!({"id":7,"op":"configure","revision":3,"context":vis_testkit::load_fixture("session-context"),"tools":tools});
    vis_testkit::validate_schema("runtime-session", "configure", &frame).unwrap();
}

#[test]
fn declarations_follow_the_scope_and_the_enabled_services() {
    let mut bindings = Bindings::default();
    bindings.installed = Some(Arc::default());
    let saved = Declarations::capture(&bindings, None);
    let next = |b: &Bindings| Declarations::capture(b, Some(&saved));
    assert!(Arc::ptr_eq(&saved, &next(&bindings)));
    bindings.history = true;
    assert!(!saved.same_rows(&next(&bindings)));
    bindings.history = false;
    bindings.installed = Some(Arc::default());
    let changed = next(&bindings);
    assert!(!Arc::ptr_eq(&saved, &changed));
    assert!(saved.same_rows(&changed));
    bindings.installed = None;
    let dynamic = next(&bindings);
    assert!(!Arc::ptr_eq(
        &dynamic,
        &Declarations::capture(&bindings, Some(&dynamic))
    ));
}

#[test]
fn reuse_requires_the_same_tool_surface() {
    let mut cache = CatalogCache::default();
    let mut resolve = |bindings: &Bindings, shell| {
        cache
            .resolve(bindings, Declarations::capture(bindings, None), shell)
            .unwrap()
    };
    let mut bindings = Bindings::default();
    let a = resolve(&bindings, true);
    assert!(Arc::ptr_eq(&a, &resolve(&bindings, true)));
    let b = resolve(&bindings, false);
    assert_ne!(a.tools(), b.tools());
    bindings.subagents = true;
    let c = resolve(&bindings, false);
    assert_ne!(b.tools(), c.tools());
    bindings.goal = true;
    let d = resolve(&bindings, false);
    assert_ne!(c.tools(), d.tools());
    assert!(Arc::ptr_eq(&d, &resolve(&bindings, false)));
}
