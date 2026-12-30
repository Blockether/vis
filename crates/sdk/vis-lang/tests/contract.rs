#![cfg(feature = "manifest")]
//! The results with findings stand by hand. Their declared schema has the fields of the contract.
use std::collections::BTreeMap;

use serde_json::{Value, json};
use vis_extension::schemars::{JsonSchema, generate::SchemaSettings};
use vis_lang::{BuildResult, LintResult, SyntaxResult, TestResult};

/// The fields, the types and the words of a schema, without its notes and bounds.
fn outline(schema: &Value, file: &Value) -> Value {
    if let Some(place) = schema["$ref"].as_str() {
        let target = file.pointer(place.trim_start_matches('#'));
        return outline(target.expect("a reference inside the file"), file);
    }
    if let Some(forms) = schema["anyOf"].as_array() {
        let some = forms.iter().find(|form| form["type"] != "null");
        return outline(some.expect("a form that is not null"), file);
    }
    if let Some(words) = schema["enum"].as_array() {
        return json!(words);
    }
    let kinds = schema["type"].as_array();
    let kind = kinds.and_then(|kinds| kinds.iter().find(|kind| *kind != "null"));
    let kind = kind.unwrap_or(&schema["type"]);
    if kind == "array" {
        return json!([outline(&schema["items"], file)]);
    }
    let Some(fields) = schema["properties"].as_object() else {
        return kind.clone();
    };
    let is_required = |name: &String| {
        let required = schema["required"].as_array();
        required.is_some_and(|names| names.iter().any(|one| one == name))
    };
    let fields = fields.iter().map(|(name, field)| {
        let mark = if is_required(name) { "" } else { "?" };
        (format!("{name}{mark}"), outline(field, file))
    });
    json!(fields.collect::<BTreeMap<_, _>>())
}

fn assert_fields<T: JsonSchema>(name: &str) {
    let contract = include_str!("../../../../contract/schema/language-result.json");
    let contract: Value = serde_json::from_str(contract).unwrap();
    let declared = SchemaSettings::draft2020_12()
        .for_deserialize()
        .into_generator()
        .into_root_schema_for::<T>()
        .to_value();
    let expected = outline(&contract["$defs"][name], &contract);
    assert!(expected.is_object(), "{name}");
    assert_eq!(outline(&declared, &declared), expected, "{name}");
}

#[test]
fn the_results_with_findings_have_the_fields_of_the_contract() {
    assert_fields::<LintResult>("lint_result");
    assert_fields::<SyntaxResult>("syntax_result");
    assert_fields::<TestResult>("test_result");
    assert_fields::<BuildResult>("build_result");
}
