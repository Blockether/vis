//! The definition of an MCP server, as `contract/schema/config.json` describes it.
use serde_json::{Value, json};
use std::collections::BTreeSet;
use vis_contract::config::{McpAuth, McpServer};

fn remote(auth: &Value) -> Value {
    json!({"transport":"sse","url":"https://mcp.example.test","auth":auth})
}

#[test]
fn a_definition_keeps_each_key() {
    for spec in [
        json!({"transport":"stdio","command":"npx","args":[],"cwd":"/tmp","env":{"A":"1"},
            "enabled":false,"timeout_ms":1400,"roots":false,"sampling":true}),
        json!({"transport":"streamable_http","url":"https://mcp.example.test",
            "headers":{"X-Key":"1"},"listen":false,"auth":{}}),
        remote(&json!({"client_metadata_url":false,"grant":"jwt_bearer","callback_port":8080})),
    ] {
        let server = McpServer::read_exact(&spec);
        assert!(server.is_ok_and(|server| json!(server) == spec), "{spec}");
    }
}

#[test]
fn a_definition_with_a_wrong_key_is_refused() {
    let stdio = json!({"transport":"stdio","command":"npx"});
    for (key, value) in [
        ("transport", json!("pipe")),
        ("command", json!(" ")),
        ("args", json!("-y")),
        ("args", json!([1])),
        ("cwd", json!("")),
        ("env", json!({"A":1})),
        ("env", Value::Null),
        ("url", json!("https://mcp.example.test")),
        ("auth", json!({})),
        ("timeout_ms", json!(0)),
        ("enabled", json!("no")),
        ("other", json!(1)),
    ] {
        let mut spec = stdio.clone();
        spec[key] = value;
        assert!(McpServer::read(&spec).is_err(), "{spec}");
    }
    assert!(McpServer::read(&json!(["stdio", "npx"])).is_err());
    assert!(McpServer::read(&remote(&json!(["name"]))).is_err());
    // The issuer limits who gets the client secret, so a wrong one never reads as absent.
    assert!(McpServer::read(&remote(&json!({"issuer":1}))).is_err());
}

#[test]
fn only_a_write_refuses_a_wrong_sign_in_value() {
    for auth in [json!({"callback_port":"8080"}), json!({"clientId":"a"})] {
        let spec = remote(&auth);
        let server = McpServer::read(&spec).ok();
        let auth = server
            .as_ref()
            .and_then(|server| server.remote()?.auth.as_ref());
        assert!(auth.is_some_and(|auth| *auth == McpAuth::default()));
        assert!(McpServer::read_exact(&spec).is_err());
    }
}

#[test]
fn the_types_have_the_keys_of_the_schema() {
    let root = vis_testkit::current_workspace().unwrap();
    let schema = std::fs::read(root.join("contract/schema/config.json")).unwrap();
    let schema: Value = serde_json::from_slice(&schema).unwrap();
    let keys = |name: &str| -> BTreeSet<String> {
        let properties = schema["$defs"][name]["properties"].as_object().unwrap();
        properties.keys().cloned().collect()
    };
    // Each key gets a value that only one type takes: serde names the known keys in the error.
    let error = McpServer::read(&json!({"?":1})).err().unwrap();
    for key in keys("mcpServer") {
        assert!(error.contains(&format!("`{key}`")), "{key}: {error}");
    }
    let mut auth = json!({"client_metadata_url":true,"callback_port":1,"dpop":true,
        "authorization_timeout_ms":1,"grant":"client_credentials"});
    for key in keys("mcpAuth") {
        if auth[&key].is_null() {
            auth[&key] = "https://a.example.test".into();
        }
    }
    assert!(McpServer::read_exact(&remote(&auth)).is_ok(), "{auth}");
}
