use serde_json::json;
use std::{
    future::Future,
    rc::Rc,
    task::{Context, Poll, Waker},
};
use vis_config::{
    Config, ConfigError, ConfigPaths, ConfigSources, MemoryConfigFiles, Tier, validate,
};

fn now<T>(future: impl Future<Output = T>) -> T {
    match std::pin::pin!(future).poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(value) => value,
        Poll::Pending => panic!("Memory configuration must not wait"),
    }
}

fn setup(entries: &[(&str, &str)]) -> (Rc<MemoryConfigFiles>, ConfigPaths) {
    let host = Rc::new(MemoryConfigFiles::default());
    host.values
        .borrow_mut()
        .text
        .extend(entries.iter().map(|(p, t)| (p.to_string(), t.to_string())));
    (
        host,
        ConfigPaths {
            home: "/home/.vis".into(),
            root: Some("/repo".into()),
        },
    )
}

#[test]
fn merges_four_tiers_and_ignores_routing_in_the_committed_project() {
    let (host, paths) = setup(&[
        (
            "/home/.vis/config.yml",
            "default_provider: mine\ntoggles: {aimode: true, sounds: true}\nextensions: {demo: {repo: test, ref: old}}\n",
        ),
        ("/home/.vis/vis.yaml", "default_provider: ignored\n"),
        ("/home/.vis/state.yml", "toggles: {aimode: false}\n"),
        (
            "/repo/vis.yml",
            "default_provider: team\ndefault_model: team-model\ntoggles: {bash: true, sounds: false}\n",
        ),
        (
            "/repo/.vis/config.yaml",
            "default_model: other\ntoggles: {bash: false}\nextensions: {demo: {ref: new}}\n",
        ),
    ]);
    let config = now(Config::read(
        host.clone(),
        paths.clone(),
        ConfigSources::default(),
    ))
    .unwrap();
    assert_eq!(config.raw()["default_provider"], "mine");
    assert_eq!(config.raw()["default_model"], "other");
    assert_eq!(
        config.raw()["toggles"],
        json!({"aimode":false,"sounds":false,"bash":false})
    );
    assert_eq!(config.raw()["extensions"]["demo"], json!({"ref":"new"}));
    assert_eq!(config.provenance(&["toggles", "aimode"]), Some(Tier::State));
    assert_eq!(config.provenance(&["extensions", "demo", "repo"]), None);
    let config = now(Config::read(
        host,
        paths,
        ConfigSources {
            global: false,
            project: false,
        },
    ))
    .unwrap();
    assert_eq!(config.raw(), json!({"default_provider":"mine"}));
}

#[test]
fn keeps_authored_text_and_environment_references_during_writes() {
    let authored = "# Authored note\nagent_name: Example\n";
    let (host, paths) = setup(&[
        ("/home/.vis/config.yml", authored),
        (
            "/home/.vis/state.yml",
            "providers:\n  - id: script\n    api_key: ${TEST_KEY}\n    base_url: http://127.0.0.1:1234/v1\n    api_style: openai-compatible-chat\n    models: [gold-model, {name: other, context: 24000}]\n",
        ),
    ]);
    host.environment
        .borrow_mut()
        .insert("TEST_KEY".into(), "a test value".into());
    let config = now(Config::read(
        host.clone(),
        paths.clone(),
        ConfigSources::default(),
    ))
    .unwrap();
    vis_testkit::validate_root_schema("config", &config.raw()).unwrap();
    assert_eq!(
        config.providers().providers[0].api_key.as_deref(),
        Some("a test value")
    );
    assert_eq!(
        config.providers().providers[0].models[1].context,
        Some(24000)
    );
    assert!(!format!("{:?}", config.providers()).contains("a test value"));
    now(config.update(Tier::State, |state| {
        state["toggles"]["sounds"] = false.into()
    }))
    .unwrap();
    let files = host.values.borrow();
    assert_eq!(files.text["/home/.vis/config.yml"], authored);
    assert!(files.text["/home/.vis/state.yml"].contains("${TEST_KEY}"));
    assert!(!files.text["/home/.vis/state.yml"].contains("a test value"));
    drop(files);
    assert_eq!(
        now(config.update(Tier::State, |v| v["agent_name"] = "New".into())),
        Err(ConfigError::Conflict)
    );
    let next = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(next.raw()["toggles"]["sounds"], false);
}

#[test]
fn project_edits_remove_an_empty_overlay_and_do_not_create_an_alias() {
    let authored = "# Keep this note.\ntoggles: {bash: false}\n";
    let (host, paths) = setup(&[
        ("/repo/vis.yml", authored),
        ("/repo/.vis/config.yaml", "toggles: {bash: true}\n"),
    ]);
    let config = now(Config::read(host.clone(), paths, ConfigSources::default())).unwrap();
    now(config.update(Tier::Overlay, |v| {
        v["toggles"].as_object_mut().unwrap().shift_remove("bash");
    }))
    .unwrap();
    let files = host.values.borrow();
    assert_eq!(files.text["/repo/vis.yml"], authored);
    assert!(!files.text.contains_key("/repo/.vis/config.yaml"));
    drop(files);
    let config = now(Config::read(
        host,
        ConfigPaths {
            home: "/home/.vis".into(),
            root: Some("/home".into()),
        },
        ConfigSources::default(),
    ))
    .unwrap();
    assert_eq!(
        now(config.update(Tier::Overlay, |v| v["toggles"]["bash"] = true.into())),
        Err(ConfigError::Alias)
    );
}

#[test]
fn closed_schema_reports_paths_without_revealing_credentials() {
    let bad = json!({"providers":[{"id":"local","api_key":"test-redacted","base_urll":"http://localhost"}],"sandbox":{}});
    let problems = validate(&bad).unwrap_err();
    assert!(vis_testkit::validate_root_schema("config", &bad).is_err());
    assert!(
        problems
            .iter()
            .any(|e| e.path == "providers[0].base_urll" && e.message.contains("base_url"))
    );
    assert!(problems.iter().any(|e| e.path == "sandbox"));
    assert!(!format!("{problems:?}").contains("test-redacted"));
}

#[test]
fn shares_valid_mcp_servers_with_claude_without_overwriting_vis_servers() {
    let (host, paths) = setup(&[
        (
            "/repo/.mcp.json",
            r#"{"mcpServers":{"other":{"command":"worker","args":["${FLAG:-default}"]},"demo":{"url":"https://shared.example/"},"bad":{"type":"unsupported"}}}"#,
        ),
        (
            "/repo/vis.yml",
            "mcp:\n  servers:\n    demo: {transport: streamable_http, url: 'https://vis.example/'}\n",
        ),
    ]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    let raw = config.raw();
    assert_eq!(raw["mcp"]["servers"]["demo"]["url"], "https://vis.example/");
    assert_eq!(raw["mcp"]["servers"]["other"]["args"][0], "default");
    assert!(raw["mcp"]["servers"].get("bad").is_none());
    vis_testkit::validate_root_schema("config", &raw).unwrap();
}

#[test]
fn validates_runtime_ids_from_the_runtime_package_contract() {
    assert!(vis_config::validate(&json!({"runtime":"custom-2"})).is_ok());
    for id in ["Uppercase", "ends-with-line\n", "123"] {
        let errors = vis_config::validate(&json!({"runtime":id})).unwrap_err();
        assert!(errors.iter().any(|error| error.path == "runtime"));
    }
}

#[test]
fn migrates_legacy_runtime_settings_before_merging_and_writing() {
    let (host, paths) = setup(&[(
        "/repo/.vis/config.yml",
        r#"
python: {tls_strict: false, environment: shared}
runtime: local-runtime
runtime_settings:
  python: {environment: project}
  local-runtime: {cache: false}
workspace:
  filesystem:
    - id: notes
      path: /example/notes
      python_name: legacy_path
      runtime_settings: {python: {root_alias: notes_path}, local-runtime: {root_alias: notes}}
    - id: library
      path: /example/library
      python_name: library_path
"#,
    )]);
    let config = now(Config::read(host.clone(), paths, ConfigSources::default())).unwrap();
    let raw = config.raw();
    assert_eq!(config.runtime().unwrap(), "local-runtime");
    assert!(raw.get("python").is_none());
    assert_eq!(
        raw["runtime_settings"]["python"],
        json!({"tls_strict": false, "environment":"project"})
    );
    assert_eq!(
        raw.pointer("/filesystem/roots/0/runtime_settings/local-runtime/root_alias"),
        Some(&json!("notes"))
    );
    assert_eq!(
        raw.pointer("/filesystem/roots/0/runtime_settings/python/root_alias"),
        Some(&json!("notes_path"))
    );
    assert_eq!(
        raw.pointer("/filesystem/roots/1/runtime_settings/python/root_alias"),
        Some(&json!("library_path"))
    );
    now(config.update(Tier::Overlay, |v| {
        v["runtime_settings"]["local-runtime"]["cache"] = json!(true)
    }))
    .unwrap();
    let written = &host.values.borrow().text["/repo/.vis/config.yml"];
    assert!(!written.contains("python_name"));
    assert!(written.contains("runtime_settings"));
    assert!(!written.contains("workspace"), "{written}");
    assert!(written.contains("roots"), "{written}");
}

#[test]
fn reads_the_old_root_key_and_asks_for_the_new_name() {
    let (host, paths) = setup(&[
        (
            "/home/.vis/config.yml",
            "workspace:\n  filesystem:\n    - {id: notes, path: /example/notes}\n",
        ),
        (
            "/repo/.vis/config.yml",
            concat!(
                "workspace:\n  filesystem:\n    - {id: old, path: /example/old}\n",
                "filesystem:\n  roots:\n    - {id: new, path: /example/new}\n",
            ),
        ),
    ]);
    let config = now(Config::read(
        host.clone(),
        paths.clone(),
        ConfigSources::default(),
    ))
    .unwrap();
    assert_eq!(
        config.raw()["filesystem"]["roots"],
        json!([{"id":"new","path":"/example/new"}])
    );
    assert!(config.raw().get("workspace").is_none());
    let notices = config.notices();
    let rename = |file: &str, part: &str| {
        notices.iter().any(|n| {
            n.severity == vis_config::Severity::Warning
                && n.file == file
                && n.key == "workspace.filesystem"
                && n.message.contains(part)
        })
    };
    assert!(
        rename("/home/.vis/config.yml", "Rename it to filesystem.roots"),
        "{notices:#?}"
    );
    assert!(
        rename("/repo/.vis/config.yml", "filesystem.roots is set"),
        "{notices:#?}"
    );
    let global = now(Config::read(
        host,
        paths,
        ConfigSources {
            project: false,
            ..ConfigSources::default()
        },
    ))
    .unwrap();
    assert_eq!(
        global.raw()["filesystem"]["roots"],
        json!([{"id":"notes","path":"/example/notes"}])
    );
}

#[test]
fn validates_open_runtime_settings_and_uses_the_distribution_default() {
    let fixture = vis_testkit::load_fixture("runtime-config");
    vis_testkit::validate_root_schema("config", &fixture).unwrap();
    validate(&fixture).unwrap();
    assert!(validate(&json!({"runtime_settings":{"Bad":{}}})).is_err());
    assert!(validate(&json!({"runtime_settings":{"local-runtime":false}})).is_err());
    let (host, paths) = setup(&[]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    let source: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../contract/engine/resources/META-INF/vis/distribution.json"
    ))
    .unwrap();
    assert_eq!(config.runtime().unwrap(), source["runtime"]);
    for id in ["apps_inline", "apps_session", "apps_global"] {
        assert!(
            !vis_config::settings::builtins()
                .iter()
                .any(|spec| spec.id == id)
        );
    }
}

#[test]
fn notices_name_the_file_and_key_of_each_rejected_or_ignored_value() {
    let (host, paths) = setup(&[
        ("/home/.vis/config.yml", "jail: [broken\n"),
        ("/home/.vis/config.yaml", "agent_name: Second\n"),
        ("/home/.vis/vis.yml", "agent_name: Third\n"),
        (
            "/repo/vis.yml",
            concat!(
                "default_provider: team\n",
                "bogus_top: 1\n",
                "filesystem:\n  roots:\n",
                "    - {id: npm, path: ~/.npm, optionl: true}\n",
                "    - {id: npm, path: /npm2}\n",
                "    - {id: ref, path: /ref, runtime_settings: {demo: {root_alias: Reference}}}\n",
                "jail:\n  filesytem: {allow: [npm]}\n  filesystem: {allow: [npm, missing]}\n",
                "  network: {allowed_domain: [x.com], inbound_ports: [0]}\n",
            ),
        ),
        (
            "/repo/.vis/config.yml",
            "grep:\n  include-gitignored-paths: true\n",
        ),
    ]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    let notices = config.notices();
    let has = |severity, file: &str, key: &str, part: &str| {
        notices.iter().any(|n| {
            n.severity == severity && n.file == file && n.key == key && n.message.contains(part)
        })
    };
    use vis_config::Severity::{Error, Warning};
    assert!(
        has(Error, "/home/.vis/config.yml", "", "not valid YAML"),
        "{notices:#?}"
    );
    assert!(has(
        Warning,
        "/home/.vis/vis.yml",
        "",
        "/home/.vis/config.yaml"
    ));
    assert!(has(Warning, "/repo/vis.yml", "default_provider", "ignores"));
    assert!(has(Error, "/repo/vis.yml", "bogus_top", "Unknown field"));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "filesystem.roots[0].optionl",
        "optional"
    ));
    assert!(has(Error, "/repo/vis.yml", "jail.filesytem", "filesystem"));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "jail.network.allowed_domain",
        "allowed_domains"
    ));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "jail.network.inbound_ports[0]",
        "Minimum"
    ));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "filesystem.roots[1].id",
        "more than once"
    ));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "filesystem.roots[2].runtime_settings.demo.root_alias",
        "_path"
    ));
    assert!(has(
        Error,
        "/repo/vis.yml",
        "jail.filesystem.allow[1]",
        "missing"
    ));
    assert!(has(
        Error,
        "/repo/.vis/config.yml",
        "grep.include-gitignored-paths",
        "include_gitignored_paths"
    ));
    let text = vis_config::report(&notices);
    assert!(text.starts_with("Invalid Vis configuration in /home/.vis/config.yml:\n\n  - "));
    assert!(text.contains("Ignored Vis configuration in /home/.vis/vis.yml:"));
    let (host, paths) = setup(&[(
        "/repo/.vis/config.yml",
        "filesystem:\n  roots:\n    - {id: d, path: /d, draft: true}\n",
    )]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(
        config.notices(),
        [vis_config::Notice {
            severity: Warning,
            file: "/repo/.vis/config.yml".into(),
            key: "filesystem.roots[0].draft".into(),
            message: "Retired key. Vis ignores it.".into(),
        }]
    );
}

#[test]
fn the_jail_keys_that_the_gateway_reads_are_in_the_schema() {
    validate(&json!({"jail":{"mcp_stdio":true,"keychain":false,
        "filesystem":{"tool_caches":false,"allow":[],"deny_read":[],"deny_write":[]}}}))
    .unwrap();
    assert!(validate(&json!({"jail":{"filesystem":{"tool_caches":"no"}}})).is_err());
}

#[test]
fn the_repository_configuration_has_no_notices() {
    let text =
        std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/../../../vis.yml")).unwrap();
    let (host, paths) = setup(&[("/repo/vis.yml", &text)]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(config.notices(), []);
}

#[test]
fn older_model_keys_that_the_provider_reader_takes_have_no_notices() {
    let text = concat!(
        "providers:\n  - id: script\n    models:\n      - name: chat\n",
        "        tool_call: true\n        is_tool_call: true\n        reasoning: true\n",
        "        parallel_tools: true\n        vision: false\n        is_image_input: false\n",
        "        label: Chat\n        pricing: {input: 1.0, output: 2.0}\n",
    );
    let (host, paths) = setup(&[("/home/.vis/config.yml", text)]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(config.notices(), []);
}
