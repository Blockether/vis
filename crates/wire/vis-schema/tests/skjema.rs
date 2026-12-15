use serde_json::Value;
use vis_schema::{Problem, check_schema, validate};

fn projection(p: Problem) -> [String; 4] {
    [p.instance_path, p.schema_path, p.keyword, p.message]
}

fn problems(result: Result<(), Vec<Problem>>) -> Vec<[String; 4]> {
    result.err().into_iter().flatten().map(projection).collect()
}

#[test]
fn exact_skjema_error_data() {
    let fixtures: Value = serde_json::from_str(include_str!("skjema-projection.json")).unwrap();
    for case in fixtures["validate"].as_array().unwrap() {
        let observed = problems(validate(&case[1], &case[2]));
        assert_eq!(serde_json::json!(observed), case[3], "{}", case[0]);
    }
    for case in fixtures["meta"].as_array().unwrap() {
        let observed = problems(check_schema(&case[1]));
        if let Some(message) = case[2].as_str() {
            assert_eq!(observed.len(), 1, "{}", case[0]);
            assert_eq!(observed[0][3], message, "{}", case[0]);
        } else {
            assert_eq!(serde_json::json!(observed), case[2], "{}", case[0]);
        }
    }
}

#[test]
fn error_order_and_number_wording() {
    // Use JSON input order, not the order of the reference's hash trie.
    let schema = serde_json::json!({"patternProperties": {
        "a*": {"type": "integer"}, "aaa*": {"maximum": 20}
    }});
    let instance: Value = serde_json::from_str(r#"{"aaa":"bad","aaaa":31}"#).unwrap();
    let found = problems(validate(&schema, &instance));
    assert_eq!(
        found[0],
        [
            "/aaaa",
            "/patternProperties/aaa*/maximum",
            "maximum",
            "31 is greater than the maximum 20"
        ]
    );
    assert_eq!(
        found[1],
        [
            "/aaa",
            "/patternProperties/a*/type",
            "type",
            "expected integer, got string"
        ]
    );

    let schema = serde_json::json!({"multipleOf": 0.0001});
    let instance = serde_json::json!(0.00751);
    assert_eq!(
        problems(validate(&schema, &instance))[0][3],
        "0.00751 is not a multiple of 1.0E-4"
    );
}

#[test]
fn recursive_resources_and_untrusted_inputs() {
    let recursive = serde_json::json!({"$ref": "#"});
    assert!(check_schema(&recursive).is_ok());
    assert_eq!(
        validate(&recursive, &Value::Null).unwrap_err()[0].message,
        "schema recursion did not terminate"
    );
    let schema = serde_json::json!({"$ref": "https://example.invalid/never-fetch"});
    assert!(check_schema(&schema).is_err());
    assert!(validate(&schema, &Value::Null).is_err());
    let numeric: Value = serde_json::from_str("900719925474099300001.000001").unwrap();
    let scale: Value = serde_json::from_str(r#"{"multipleOf":0.000001}"#).unwrap();
    assert!(validate(&scale, &numeric).is_ok());
    let schema = serde_json::json!({"const": 9007199254740993_u64});
    let same: Value = serde_json::from_str("9007199254740993.0").unwrap();
    assert!(validate(&schema, &same).is_ok());
    let diff: Value = serde_json::from_str("9007199254740992.0").unwrap();
    assert!(validate(&schema, &diff).is_err());
}

#[test]
fn a_lookahead_pattern_validates_and_errors_carry_their_parameters() {
    let schema = serde_json::json!({
        "type": "object",
        "required": ["path"],
        "properties": {"path": {"type": "string", "pattern": "^(?!\\.\\.)[a-z./]+$", "maxLength": 8}},
        "additionalProperties": false
    });
    assert!(validate(&schema, &serde_json::json!({"path": "a/b"})).is_ok());
    let errors = validate(
        &schema,
        &serde_json::json!({"path": "../etc/x", "extra": 1}),
    )
    .unwrap_err();
    let params: Vec<(String, Value)> = errors.into_iter().map(|p| (p.keyword, *p.params)).collect();
    assert!(
        params.contains(&(
            "additionalProperties".into(),
            serde_json::json!({"additionalProperty": "extra"})
        )),
        "{params:?}"
    );
    assert!(
        params.contains(&(
            "pattern".into(),
            serde_json::json!({"pattern": "^(?!\\.\\.)[a-z./]+$"})
        )),
        "{params:?}"
    );
    let errors = validate(&schema, &serde_json::json!({})).unwrap_err();
    assert_eq!(
        *errors[0].params,
        serde_json::json!({"missingProperty": "path"})
    );
}
