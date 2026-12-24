//! What a sandbox does with a config that a person wrote by hand.

use serde_json::{Value, json};
use std::{
    collections::BTreeSet,
    future::Future,
    sync::Arc,
    task::{Context, Poll, Waker},
};
use vis_config::{Config, ConfigError, ConfigPaths, ConfigSources, MemoryConfigFiles};
use vis_contract::config::{NetworkAccess, NetworkRule, RootAccess, Sandbox};

fn read(entries: &[(&str, &str)]) -> Config {
    let host = Arc::new(MemoryConfigFiles::default());
    let text = entries.iter().map(|(p, t)| (p.to_string(), t.to_string()));
    host.values.lock().text.extend(text);
    let paths = ConfigPaths {
        home: "/home/.vis".into(),
        root: Some("/repo".into()),
    };
    let read = Config::read(host, paths, ConfigSources::default());
    match std::pin::pin!(read).poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(config) => config.unwrap(),
        Poll::Pending => panic!("Memory configuration must not wait"),
    }
}

fn schema() -> Value {
    let root = vis_testkit::current_workspace().unwrap();
    let text = std::fs::read(root.join("contract/schema/config.json")).unwrap();
    serde_json::from_slice(&text).unwrap()
}

/// `value` at the dotted `key`, inside one list item where the key passes a list.
fn at(key: &str, value: Value) -> Value {
    key.rsplit('.').fold(value, |inner, name| {
        name.strip_suffix("[]")
            .map_or_else(|| json!({name: inner}), |name| json!({name: [inner]}))
    })
}

const RULE: &str = "jail.network.rules[]";
const ROOT: &str = "filesystem.roots[]";

/// The maps. The read refuses a list, also an empty one.
const MAPS: [&str; 8] = [
    "jail",
    "jail.filesystem",
    "jail.network",
    "jail.network.rules[]",
    "jail.network.rules[].allow[]",
    "filesystem",
    "filesystem.roots[]",
    "filesystem.roots[].when",
];

/// The keys where a value of another shape would widen a sandbox. The read refuses it.
const REFUSED: [&str; 18] = [
    "jail.enabled",
    "jail.deny_exec",
    "jail.mcp_stdio",
    "jail.filesystem.deny_read",
    "jail.filesystem.deny_write",
    "jail.filesystem.tool_caches",
    "jail.network.allowed_domains",
    "jail.network.denied_domains",
    "jail.network.rules",
    "jail.network.rules[].host",
    "jail.network.rules[].access",
    "jail.network.rules[].methods",
    "jail.network.rules[].ports",
    "jail.network.rules[].allow",
    "jail.network.rules[].allow[].method",
    "jail.network.rules[].allow[].path",
    "filesystem.roots",
    "filesystem.roots[].access",
];

/// The keys where the default is the stricter choice. A value of another shape reads as absent.
const ABSENT: [&str; 11] = [
    "jail.keychain",
    "jail.filesystem.allow",
    "jail.network.allow_private",
    "jail.network.exclude_domains",
    "jail.network.inbound_ports",
    "filesystem.roots[].id",
    "filesystem.roots[].path",
    "filesystem.roots[].search",
    "filesystem.roots[].optional",
    "filesystem.roots[].description",
    "filesystem.roots[].runtime_settings",
];

/// The keys that no sandbox reads.
const OTHERS: [&str; 4] = [
    "jail.injection_guard",
    "jail.injection_model_sha256",
    "jail.secrets_redact",
    "jail.secrets_retention_days",
];

#[test]
fn a_value_of_another_shape_never_widens_a_sandbox() {
    let refused = MAPS.map(|key| at(key, json!([])));
    let refused = refused
        .into_iter()
        .chain(REFUSED.map(|key| at(key, json!({"odd": 1}))));
    // One item of a list, a word, a time and a number of another shape.
    let items = refused.chain([
        at("jail.enabled", json!("true")),
        at("jail.filesystem.deny_read", json!([".env", 7])),
        at("jail.network.denied_domains", json!([null])),
        at(RULE, json!({"host":"a.example","access":"read-onyl"})),
        at(RULE, json!({"host":"a.example","ports":["443"]})),
        at(RULE, json!({"access":"none"})),
        at(ROOT, json!({"access":"read"})),
        at(ROOT, json!({"when":{"exists":7}})),
    ]);
    for config in items {
        assert!(Sandbox::read(&config).is_err(), "{config}");
    }
    for key in ABSENT {
        let odd = Sandbox::read(&at(key, json!({"odd": 1})));
        let absent = key.rsplit_once('.').unwrap().0;
        assert_eq!(odd, Sandbox::read(&at(absent, json!({}))), "{key}");
    }
}

#[test]
fn the_tests_know_each_key_of_the_schema() {
    fn keys(schema: &Value, name: &str, at: &str, out: &mut BTreeSet<String>) {
        for (key, field) in schema["$defs"][name]["properties"].as_object().unwrap() {
            let at = format!("{at}.{key}");
            let nested =
                |field: &Value| Some(field["$ref"].as_str()?.rsplit_once('/')?.1.to_owned());
            let is_open = |name: &str| schema["$defs"][name]["properties"].is_null();
            if let Some(name) = nested(field).filter(|name| !is_open(name)) {
                keys(schema, &name, &at, out);
            }
            if let Some(name) = nested(&field["items"]).filter(|name| !is_open(name)) {
                keys(schema, &name, &format!("{at}[]"), out);
            }
            out.insert(at);
        }
    }
    let schema = schema();
    let mut found = BTreeSet::new();
    keys(&schema, "jail", "jail", &mut found);
    keys(&schema, "filesystem", "filesystem", &mut found);
    let when = [
        "filesystem.roots[].when.os",
        "filesystem.roots[].when.exists",
    ];
    let known = MAPS
        .iter()
        .chain(&REFUSED)
        .chain(&ABSENT)
        .chain(&OTHERS)
        .chain(&when);
    let known: BTreeSet<_> = known.map(|key| (*key).to_owned()).collect();
    let missing: Vec<_> = found.difference(&known).collect();
    assert!(missing.is_empty(), "{missing:?}");
}

#[test]
fn null_is_an_absent_key() {
    for key in REFUSED.iter().chain(&ABSENT) {
        let parent = key.rsplit_once('.').unwrap().0;
        let (null, absent) = (at(key, Value::Null), at(parent, json!({})));
        assert_eq!(
            Sandbox::read(&null).ok(),
            Sandbox::read(&absent).ok(),
            "{key}"
        );
    }
    // No system has a root whose `when.os` is there without a name.
    for os in [json!(null), json!([]), json!(7)] {
        let root = Sandbox::read(&at("filesystem.roots[].when.os", os)).unwrap();
        assert_eq!(root.filesystem.roots[0].when.os, Some(vec![]));
    }
}

#[test]
fn each_access_word_of_the_schema_has_one_meaning() {
    let schema = schema();
    let words = |name: &str| {
        let access = schema["$defs"][name]["properties"]["access"].clone();
        let words = access["enum"].as_array().unwrap().clone();
        let words = words.into_iter().map(move |word| {
            let alias = &access["x-vis-enum-aliases"][word.as_str().unwrap()];
            let meaning = if alias.is_null() {
                word.clone()
            } else {
                alias.clone()
            };
            (word, meaning)
        });
        words.collect::<Vec<_>>()
    };
    let rule = |word: Value| -> NetworkRule {
        let config = at(RULE, json!({"host":"a.example","access":word}));
        Sandbox::read(&config).unwrap().jail.network.rules.remove(0)
    };
    for (word, meaning) in words("networkRule") {
        assert_eq!(rule(word), rule(meaning));
    }
    assert_eq!(
        rule(json!("read-write")).access,
        Some(NetworkAccess::ReadWrite)
    );
    assert_eq!(rule(json!("ro")).access, Some(NetworkAccess::ReadOnly));
    assert_eq!(rule(json!("closed")).access, Some(NetworkAccess::None));
    let root = |word: Value| {
        let config = at(ROOT, json!({"access":word}));
        Sandbox::read(&config).unwrap().filesystem.roots[0].access
    };
    for (word, meaning) in words("filesystemRoot") {
        assert_eq!(root(word), root(meaning));
    }
    assert_eq!(root(json!("Read-Only")), RootAccess::ReadOnly);
    assert_eq!(root(Value::Null), RootAccess::ReadWrite);
}

#[test]
fn an_error_names_the_file_and_the_key() {
    let config = read(&[
        ("/home/.vis/config.yml", "jail: {enabled: true}"),
        (
            "/repo/vis.yml",
            "jail: {network: {rules: [{host: a.example, access: read-onyl}]}}",
        ),
    ]);
    let ConfigError::Invalid { path, problems } = config.sandboxes().unwrap_err() else {
        panic!("Expected an invalid configuration");
    };
    assert_eq!(path, "/repo/vis.yml");
    assert_eq!(problems[0].path, "jail.network.rules[0].access");
    assert!(config.host_sandbox().unwrap().jail.enabled);
}

#[test]
fn the_layers_merge_as_the_whole_config_does() {
    let config = read(&[
        (
            "/home/.vis/config.yml",
            "jail: {enabled: true, network: {denied_domains: [a.example]}}",
        ),
        (
            "/home/.vis/state.yml",
            "jail: {keychain: true}\nfilesystem: {roots: [{id: a, path: /a}]}",
        ),
        (
            "/repo/vis.yml",
            "jail: {network: {allow_private: true, denied_domains: null}}",
        ),
        (
            "/repo/.vis/config.yml",
            "jail: null\nfilesystem: {roots: [{id: b, path: /b}]}",
        ),
    ]);
    let both = config.sandboxes().unwrap();
    assert_eq!(both.host, Sandbox::read(&config.global_raw()).unwrap());
    assert_eq!(both.session, Sandbox::read(&config.raw()).unwrap());
    assert!(both.session.jail.keychain && both.session.jail.network.allow_private);
    assert_eq!(both.session.filesystem.roots[0].id.as_deref(), Some("b"));
}
