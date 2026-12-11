use super::*;
use serde_json::json;

fn fixture() -> Value {
    serde_json::from_str(include_str!(
        "../../../../contract/fixtures/expr-cases.json"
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

#[test]
fn text_order_compares_utf16_code_units() {
    assert!(utf16_cmp("😀", "～").is_lt());
    assert!(utf16_cmp("Z", "a").is_lt());
}

#[test]
fn numbers_print_like_javascript() {
    for (x, s) in [
        (1.0, "1"),
        (-0.0, "0"),
        (100.0, "100"),
        (1e20, "100000000000000000000"),
        (1e21, "1e+21"),
        (0.5, "0.5"),
        (123.456, "123.456"),
        (1e-6, "0.000001"),
        (1.5e-7, "1.5e-7"),
        (2.0f64.powi(53), "9007199254740992"),
    ] {
        assert_eq!(js_number(x), s);
    }
}

#[test]
fn declared_paths_must_exist_in_the_state() {
    let state = json!({"tab": "a", "rows": [{"x": 1}]});
    let ok = Path::parse(Root::State, "/rows/0/x", "").expect("path");
    assert!(declared(&state, &ok, "").is_ok());
    let missing = Path::parse(Root::State, "/tabs", "").expect("path");
    assert_eq!(
        declared(&state, &missing, "/when")
            .expect_err("missing")
            .rule,
        "expr_state"
    );
}

#[test]
fn reads_list_every_path_for_dependency_tracking() {
    let e = compile(
        &json!({"$if": [{"$state": "/a"}, {"$state": "/b/c"}, "x"]}),
        Scope { has_item: false },
        "",
    )
    .expect("expr");
    let mut paths = Vec::new();
    e.reads(&mut paths);
    let names: Vec<String> = paths.iter().map(Path::pointer).collect();
    assert_eq!(names, ["/a", "/b/c"]);
    let changed = Path::parse(Root::State, "/b", "").expect("path");
    assert!(paths[1].overlaps(&changed));
    assert!(!paths[0].overlaps(&changed));
}

#[test]
fn a_large_expression_evaluates_fast() {
    // 241 operators (each leaf counts three), evaluated 10 000 times, stays far below one frame per evaluation.
    let leaf = json!({"$contains": [{"$state": "/t"}, "a"]});
    let wide = json!({"$or": vec![leaf; 5]});
    let expr = compile(
        &json!({"$and": vec![wide; 15]}),
        Scope { has_item: false },
        "",
    )
    .expect("expr");
    let state = json!({"t": "xyz"});
    let start = std::time::Instant::now();
    for _ in 0..10_000 {
        std::hint::black_box(expr.eval(&Env {
            state: &state,
            item: &Value::Null,
            index: 0,
        }));
    }
    let per = start.elapsed() / 10_000;
    assert!(
        per < std::time::Duration::from_micros(200),
        "{per:?} per evaluation"
    );
}
