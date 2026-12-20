use vis_lang_javascript::{declaration, extension};

#[test]
fn declaration_names_the_js_tools_without_implementations() {
    let value = declaration();
    assert_eq!(value["name"], "vis-lang-javascript");
    assert_eq!(value["alias"], "js");
    assert_eq!(value["version"], env!("CARGO_PKG_VERSION"));
    assert!(value.get("implementations").is_none());
    assert_eq!(value["prompt"], vis_lang::PROMPT);
    let methods = value["groups"][0]["methods"].as_array().unwrap();
    let tests = methods.iter().find(|row| row["id"] == "run_tests").unwrap();
    let names: Vec<_> = tests["parameters"]
        .as_array()
        .unwrap()
        .iter()
        .map(|field| field["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        [
            "paths",
            "cwd",
            "keyword",
            "max_failures",
            "timeout",
            "runtime"
        ]
    );
    let ids: Vec<&str> = methods
        .iter()
        .filter_map(|method| method["id"].as_str())
        .collect();
    assert_eq!(
        ids,
        [
            "check",
            "format",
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
