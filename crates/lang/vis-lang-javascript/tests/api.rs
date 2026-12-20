use vis_lang_javascript::{declaration, extension};

#[test]
fn declaration_names_the_js_tools_without_implementations() {
    let value = declaration();
    assert_eq!(value["name"], "vis-lang-javascript");
    assert_eq!(value["alias"], "js");
    assert_eq!(value["version"], env!("CARGO_PKG_VERSION"));
    assert!(value.get("implementations").is_none());
    assert!(
        value["prompt"]
            .as_str()
            .is_some_and(|text| !text.is_empty())
    );
    let ids: Vec<&str> = value["groups"][0]["methods"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|method| method["id"].as_str())
        .collect();
    assert_eq!(
        ids,
        [
            "check",
            "format",
            "affected",
            "run_tests",
            "repl_start",
            "repl_status",
            "repl_stop",
            "repl_eval"
        ]
    );
}

#[test]
fn extension_builds() {
    let worker = format!("{:?}", extension());
    for id in ["check", "format", "run_tests", "repl_eval"] {
        assert!(worker.contains(&format!("js.{id}")), "{worker}");
    }
}
