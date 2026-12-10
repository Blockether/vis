use serde_json::{Value, json};
use vis_guest::runtime::{Role, package::parse_descriptor};
use vis_testkit::{load_fixture, validate_root_schema, validate_schema};

#[test]
fn package_contract_table() {
    // VIS_WS1_FIXTURES can name another copy of the fixture table. The normal
    // check uses the contract fixture.
    let source = std::env::var_os("VIS_WS1_FIXTURES");
    let fixtures = if let Some(path) = &source {
        serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
    } else {
        load_fixture("runtime-package")
    };
    if source.is_some() {
        assert_eq!(fixtures["valid"].as_object().unwrap().len(), 8);
        assert_eq!(fixtures["invalid"].as_object().unwrap().len(), 59);
    }
    let valid = &fixtures["valid"];
    let mut failures = Vec::new();
    for (group, accepted) in [("valid", true), ("invalid", false)] {
        for (name, fixture) in fixtures[group].as_object().unwrap() {
            let value = &fixture["value"];
            let def = fixture["definition"].as_str();
            if source.is_none() {
                let result = if let Some(def) = def {
                    validate_schema("runtime-package", def, value)
                } else {
                    validate_root_schema("runtime-package", value)
                };
                assert_eq!(result.is_ok(), accepted, "schema: {name}: {result:?}");
            }
            let embed = |base: &str, key: &str| {
                let mut root = valid[base]["value"].clone();
                assert!(root.is_object(), "base fixture: {base}");
                root[key] = value.clone();
                root
            };
            let browser = "A browser-only runtime has no native argv";
            let extension = "Extension role only, with manual pages";
            let both = "Both roles with platform overrides and unavailable operations";
            let root = match def {
                None => value.clone(),
                Some("discovery") => embed(extension, "discovery"),
                Some("docs") => embed(extension, "docs"),
                Some("doc_page") => {
                    let mut root = valid[extension]["value"].clone();
                    root["docs"] = json!({"pages":[value]});
                    root
                }
                Some("platform") => {
                    let mut root = valid[both]["value"].clone();
                    root["platforms"] = json!({"linux-x64":value});
                    root
                }
                Some("cli_grants") => {
                    let mut root = valid[both]["value"].clone();
                    root["cli"] =
                        json!({"operation":"fixture","help":"Run the fixture.","grants":value});
                    root
                }
                Some("sandbox") => embed(both, "sandbox"),
                Some("browser") => embed(browser, "browser"),
                Some("browser_launch" | "browser_entry") => {
                    let mut root = valid[browser]["value"].clone();
                    if def == Some("browser_entry") {
                        root["browser"]["launch"]["session"] = value.clone();
                    } else {
                        root["browser"]["launch"] = value.clone();
                    }
                    root
                }
                Some(def) => panic!("No fixture wrapper for {def}"),
            };
            let result = parse_descriptor(&serde_json::to_vec(&root).unwrap());
            if result.is_ok() != accepted {
                failures.push(format!("{name}: expected {group}, got {result:?}"));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn a_platform_key_that_this_build_does_not_know_is_accepted() {
    let both = "Both roles with platform overrides and unavailable operations";
    let mut value = load_fixture("runtime-package")["valid"][both]["value"].clone();
    // A package from before a platform was dropped, and one for a newer platform.
    for key in ["darwin-x64", "freebsd-x64"] {
        value["platforms"][key] = json!({"unavailable": ["session", "extension"]});
        assert!(
            validate_root_schema("runtime-package", &value).is_ok(),
            "{key}"
        );
        assert!(
            parse_descriptor(value.to_string().as_bytes()).is_ok(),
            "{key}"
        );
    }
    for key in ["Linux-x64", "linux", "linux-x64-gnu", "-x64", "linux_x64"] {
        let mut bad = value.clone();
        bad["platforms"][key] = json!({"unavailable": ["session"]});
        assert!(
            validate_root_schema("runtime-package", &bad).is_err(),
            "{key}"
        );
        assert!(
            parse_descriptor(bad.to_string().as_bytes()).is_err(),
            "{key}"
        );
    }
}

fn descriptor() -> Value {
    json!({
        "descriptor_version": 2, "id": "fixture", "version": "1.0", "protocol_version": 1,
        "display_name": "Fixture", "language": "fixture", "roles": ["session"],
        "session": {"tool":{"name":"fixture","source_parameter":"code","description":"Run a fixture."},
                    "state":{"ephemeral":"No saved state."}, "prompts":{"core":"Use the fixture.","capabilities":"Run code."}},
        "browser": {"launch":{"session":{"entry":"worker.mjs","transport":"message-port"}},
                    "requires":["module-worker","sandbox"],"assets":{"worker.mjs":"0".repeat(64)}}
    })
}

#[test]
fn checks_raw_limits_and_browser_key_identity() {
    let mut value = descriptor();
    let original = value.to_string();
    assert!(parse_descriptor(original.as_bytes()).is_ok());
    for key in ["worker.mjs", "Worker.mjs"] {
        let duplicate = original.replacen(
            "\"assets\":{",
            &format!("\"assets\":{{\"{key}\":\"{}\",", "1".repeat(64)),
            1,
        );
        assert!(parse_descriptor(duplicate.as_bytes()).is_err(), "{key}");
    }
    value["browser"]["launch"]["session"]["entry"] = "Worker.mjs".into();
    assert!(parse_descriptor(value.to_string().as_bytes()).is_err());
    let padded = |text: &str, limit| {
        let mut bytes = text.as_bytes().to_vec();
        bytes.resize(limit, b' ');
        bytes
    };
    let mut native = descriptor();
    native.as_object_mut().unwrap().remove("browser");
    native["descriptor_version"] = 1.into();
    native["commands"] = json!({"session":["bin/fixture"]});
    let native = native.to_string();
    for (text, limit) in [(&original, 262_144), (&native, 65_536)] {
        assert!(parse_descriptor(&padded(text, limit)).is_ok(), "{limit}");
        assert!(
            parse_descriptor(&padded(text, limit + 1)).is_err(),
            "{limit}"
        );
    }
}

#[test]
fn native_descriptor_v3_splits_session_and_extension_protocols() {
    let fixtures = load_fixture("runtime-package");
    let mut v3 = fixtures["valid"]["Both roles with platform overrides and unavailable operations"]
        ["value"]
        .clone();
    v3.as_object_mut().unwrap().remove("protocol_version");
    v3["descriptor_version"] = json!(3);
    v3["protocols"] = json!({"session": 2, "extension": 1});
    v3["session"]["required_features"] = json!(["stacks"]);
    let check = |value: &Value, good| {
        let parsed = parse_descriptor(&serde_json::to_vec(value).unwrap());
        let schema = validate_root_schema("runtime-package", value);
        assert_eq!(parsed.is_ok(), good, "parser: {value}: {parsed:?}");
        assert_eq!(schema.is_ok(), good, "schema: {value}: {schema:?}");
        if let Ok(descriptor) = parsed {
            assert_eq!(serde_json::to_value(descriptor).unwrap(), *value);
        }
    };
    check(&v3, true);
    let parsed = parse_descriptor(&serde_json::to_vec(&v3).unwrap()).unwrap();
    assert_eq!(parsed.protocol_for(Role::Session), Some(2));
    assert_eq!(parsed.protocol_for(Role::Extension), Some(1));
    let mut duplicates = v3.clone();
    duplicates["session"]["required_features"] = json!(["stacks", "stacks"]);
    check(&duplicates, false);
    for (key, value) in [
        ("descriptor_version", json!(1)),
        ("protocol_version", json!(1)),
        ("protocols", json!(null)),
        ("protocols", json!({"session": 1, "extension": 1})),
        ("protocols", json!({"session": 2})),
        ("protocols", json!({"session": 2, "extension": 2})),
        (
            "browser",
            fixtures["valid"]["A browser-only runtime has no native argv"]["value"]["browser"]
                .clone(),
        ),
        ("session", json!({"state": {"ephemeral": "none"}})),
    ] {
        let mut bad = v3.clone();
        bad[key] = value;
        check(&bad, false);
    }
    let mut session_only = fixtures["valid"]["Session role only"]["value"].clone();
    check(&session_only, true);
    session_only
        .as_object_mut()
        .unwrap()
        .remove("protocol_version");
    session_only["descriptor_version"] = json!(3);
    session_only["protocols"] = json!({"session": 2});
    check(&session_only, false); // The v2 hello needs a codec from reviewed state.
    session_only["session"]["state"] = v3["session"]["state"].clone();
    check(&session_only, true);
    session_only["protocols"]["extension"] = json!(1);
    check(&session_only, false);
}
