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
    let catalog = Catalog::compile(rows, |id| match id.split_once('.')?.0 {
        "rs" => Some("rust"),
        "py" => Some("python"),
        _ => None,
    })
    .unwrap();
    let tools = catalog.tools();
    let list = tools.as_array().unwrap();
    assert_eq!(list.len(), 4);
    let eval = list
        .iter()
        .find(|row| row["id"] == "lang.repl_eval")
        .unwrap();
    assert!(
        eval["doc"]
            .as_str()
            .unwrap()
            .contains(r#"lang.repl_eval(language="python", code=...)"#)
    );
    let tests = list
        .iter()
        .find(|row| row["id"] == "lang.run_tests")
        .unwrap();
    assert_eq!(tests["path"], json!(["lang", "run_tests"]));
    assert_eq!(tests["params"][0]["name"], "language");
    assert_eq!(tests["params"][0]["required"], true);
    assert_eq!(
        tests["params"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|p| p["name"] == "keyword")
            .count(),
        1
    );
    let route = |id, args: Value| catalog.admit(id, args.as_object().unwrap());
    assert_eq!(
        route(
            "lang.run_tests",
            json!({"language":"rust","package":"sample"})
        )
        .unwrap(),
        "rs.run_tests"
    );
    assert_eq!(
        route(
            "lang.run_tests",
            json!({"language":"python","coverage":true})
        )
        .unwrap(),
        "py.run_tests"
    );
    assert_eq!(
        route("other.run_tests", json!({})).unwrap(),
        "other.run_tests"
    );
    for invalid in [
        json!({}),
        json!({"language":"go"}),
        json!({"language":"rust","coverage":true}),
        json!({"language":"rust","affected":true}),
    ] {
        assert!(route("lang.run_tests", invalid).is_err());
    }
    assert!(route("rs.run_tests", json!({})).is_err());
    assert!(route("lang.repl_eval", json!({"language":"python"})).is_err());
    assert!(route("lang.workspace", json!({"language":"python"})).is_err());
    let frame = json!({"id":7,"op":"configure","revision":3,"context":vis_testkit::load_fixture("session-context"),"tools":tools});
    vis_testkit::validate_schema("runtime-session", "configure", &frame).unwrap();
}

#[test]
fn declarations_follow_the_scope_and_the_enabled_services() {
    let mut bindings = Bindings::default();
    bindings.installed = Some(Rc::default());
    let saved = Declarations::capture(&bindings, None);
    let next = |b: &Bindings| Declarations::capture(b, Some(&saved));
    assert!(Rc::ptr_eq(&saved, &next(&bindings)));
    bindings.history = true;
    assert!(!saved.same_rows(&next(&bindings)));
    bindings.history = false;
    bindings.installed = Some(Rc::default());
    let changed = next(&bindings);
    assert!(!Rc::ptr_eq(&saved, &changed));
    assert!(saved.same_rows(&changed));
    bindings.installed = None;
    let dynamic = next(&bindings);
    assert!(!Rc::ptr_eq(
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
    assert!(Rc::ptr_eq(&a, &resolve(&bindings, true)));
    let b = resolve(&bindings, false);
    assert_ne!(a.tools(), b.tools());
    bindings.subagents = true;
    let c = resolve(&bindings, false);
    assert_ne!(b.tools(), c.tools());
    bindings.goal = true;
    let d = resolve(&bindings, false);
    assert_ne!(c.tools(), d.tools());
    assert!(Rc::ptr_eq(&d, &resolve(&bindings, false)));
}
