use super::*;

fn fixture() -> Value {
    serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/expr-cases.json"
    ))
    .expect("expr fixture")
}

fn scope(case: &Value) -> Scope {
    Scope {
        has_item: case.get("item").is_some() || case["has_item"] == true,
    }
}

#[test]
fn every_case_gives_its_value() {
    let fx = fixture();
    for case in fx["cases"].as_array().expect("cases") {
        let name = case["name"].as_str().unwrap_or("?");
        let expr =
            compile(&case["expr"], scope(case), "").unwrap_or_else(|e| panic!("{name}: {e}"));
        let item = case.get("item").cloned().unwrap_or(Value::Null);
        let got = expr.eval(&Env {
            state: &case["state"],
            item: &item,
            index: 3,
        });
        let want = &case["expect"];
        let same = match (got.as_f64(), want.as_f64()) {
            (Some(a), Some(b)) => a == b,
            _ => &got == want,
        };
        assert!(same, "{name}: got {got}, want {want}");
    }
}

#[test]
fn every_error_names_its_rule_and_path() {
    let fx = fixture();
    for case in fx["errors"].as_array().expect("errors") {
        let name = case["name"].as_str().unwrap_or("?");
        let err = compile(&case["expr"], scope(case), "").expect_err(name);
        assert_eq!(err.rule, case["error"]["rule"], "{name}");
        if let Some(path) = case["error"]["path"].as_str() {
            assert_eq!(err.path, path, "{name}");
        }
    }
}

#[test]
fn actions_change_the_state_in_order() {
    let fx = fixture();
    for case in fx["actions"].as_array().expect("actions") {
        let name = case["name"].as_str().unwrap_or("?");
        let actions =
            compile_actions(&case["on"], scope(case), "").unwrap_or_else(|e| panic!("{name}: {e}"));
        let item = case.get("item").cloned().unwrap_or(Value::Null);
        let next = run(&actions, &case["state"], &item, 0);
        assert_eq!(next.is_none(), case["is_refused"] == true, "{name}");
        assert_eq!(
            next.as_ref().unwrap_or(&case["state"]),
            &case["expect"],
            "{name}"
        );
    }
    for case in fx["action_errors"].as_array().expect("action_errors") {
        let name = case["name"].as_str().unwrap_or("?");
        let err = compile_actions(&case["on"], scope(case), "").expect_err(name);
        assert_eq!(err.rule, case["error"]["rule"], "{name}");
        assert_eq!(err.path, case["error"]["path"], "{name}");
    }
}
