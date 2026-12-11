//! The marker cases of `contract/fixtures/secrets.json`.

use serde_json::Value;
use std::path::PathBuf;
use vis_secrets_masking::{ESCAPED_PREFIX, MARKER_PREFIX, Vault, is_name, marker_names};

/// The fixture, found from the current directory up to the workspace `Cargo.toml`.
fn fixture() -> Value {
    let mut dir: PathBuf = std::env::current_dir().expect("current dir");
    loop {
        let path = dir.join("contract/fixtures/secrets.json");
        if path.is_file() {
            let text = std::fs::read_to_string(path).expect("read fixture");
            return serde_json::from_str(&text).expect("fixture JSON");
        }
        assert!(dir.pop(), "contract/fixtures/secrets.json not found");
    }
}

fn str_of<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or_else(|| panic!("{key} in {v}"))
}

fn vault(case: &Value) -> Vault {
    let mut vault = Vault::new();
    for (name, value) in case["known"].as_object().expect("known") {
        vault
            .insert(name, value.as_str().expect("value"))
            .expect("valid");
    }
    vault
}

#[test]
fn marker_grammar() {
    let f = fixture();
    assert_eq!(str_of(&f["marker"], "prefix"), MARKER_PREFIX);
    assert_eq!(str_of(&f["marker"], "escaped_prefix"), ESCAPED_PREFIX);
    for name in f["names"]["valid"].as_array().expect("valid") {
        assert!(is_name(name.as_str().expect("name")), "{name}");
    }
    for name in f["names"]["invalid"].as_array().expect("invalid") {
        assert!(!is_name(name.as_str().expect("name")), "{name}");
    }
}

#[test]
fn mask_cases() {
    for case in fixture()["mask"].as_array().expect("mask") {
        let out = vault(case).mask(str_of(case, "input"));
        assert_eq!(out, str_of(case, "masked"), "{}", str_of(case, "name"));
    }
}

#[test]
fn restore_cases() {
    for case in fixture()["restore"].as_array().expect("restore") {
        let input = str_of(case, "input");
        assert_eq!(
            vault(case).restore(input),
            str_of(case, "restored"),
            "{}",
            str_of(case, "name")
        );
        let names: Vec<&str> = case["names"]
            .as_array()
            .expect("names")
            .iter()
            .filter_map(Value::as_str)
            .collect();
        assert_eq!(marker_names(input), names, "{}", str_of(case, "name"));
    }
}

#[test]
fn guard_keeps_markers() {
    let mut vault = Vault::new();
    vault
        .insert("API_KEY", "sk-live-9f8e7d6c5b4a")
        .expect("valid");
    let masked = vault.mask("key sk-live-9f8e7d6c5b4a");
    assert_eq!(vault.guard(&masked), masked);
    assert_eq!(
        vault.guard("again sk-live-9f8e7d6c5b4a"),
        "again [secret:API_KEY]"
    );
}
