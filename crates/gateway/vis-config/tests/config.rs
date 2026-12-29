use serde_json::json;
use std::{
    future::Future,
    sync::Arc,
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

fn setup(entries: &[(&str, &str)]) -> (Arc<MemoryConfigFiles>, ConfigPaths) {
    let host = Arc::new(MemoryConfigFiles::default());
    host.values
        .lock()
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
fn model_idle_reads_the_saved_toggle_before_the_global_default() {
    use vis_config::{BuiltIn, settings::global_value};
    let (host, paths) = setup(&[
        (
            "/home/.vis/config.yml",
            "toggles: {engine_idle_d3_edge: never}",
        ),
        (
            "/home/.vis/state.yml",
            "toggles: {engine_idle_d3_edge: 1 minute}",
        ),
    ]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(global_value(&config, BuiltIn::EngineIdleD3Edge), "1 minute");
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
        .lock()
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
    let files = host.values.lock();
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
    let files = host.values.lock();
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
    let project = "/repo/vis.yml";
    for (severity, file, key, part) in [
        (Error, "/home/.vis/config.yml", "", "not valid YAML"),
        (Warning, "/home/.vis/vis.yml", "", "/home/.vis/config.yaml"),
        (Warning, project, "default_provider", "ignores"),
        (Error, project, "bogus_top", "Unknown field"),
        (Error, project, "filesystem.roots[0].optionl", "optional"),
        (Error, project, "jail.filesytem", "filesystem"),
        (
            Error,
            project,
            "jail.network.allowed_domain",
            "allowed_domains",
        ),
        (Error, project, "jail.network.inbound_ports[0]", "Minimum"),
        (Error, project, "filesystem.roots[1].id", "more than once"),
        (
            Error,
            project,
            "filesystem.roots[2].runtime_settings.demo.root_alias",
            "_path",
        ),
        (Error, project, "jail.filesystem.allow[1]", "missing"),
        (
            Error,
            "/repo/.vis/config.yml",
            "grep.include-gitignored-paths",
            "include_gitignored_paths",
        ),
    ] {
        assert!(
            has(severity, file, key, part),
            "{file} {key} {part}: {notices:#?}"
        );
    }
    let text = vis_config::report(&notices);
    assert!(text.starts_with("Invalid Vis configuration in /home/.vis/config.yml:\n\n  - "));
    assert!(text.contains("Ignored Vis configuration in /home/.vis/vis.yml:"));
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
        std::fs::read_to_string(vis_testkit::current_workspace().unwrap().join("vis.yml")).unwrap();
    let (host, paths) = setup(&[("/repo/vis.yml", &text)]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    assert_eq!(config.notices(), []);
}

fn model_notices(text: &str) -> (serde_json::Value, Vec<vis_config::Notice>) {
    let (host, paths) = setup(&[("/home/.vis/config.yml", text)]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    (config.raw(), config.notices())
}

#[test]
fn an_unknown_provider_or_model_key_is_an_error_that_names_the_file() {
    let (raw, notices) = model_notices(concat!(
        "providers:
  - id: p
    is_image_input: false
    models:
",
        "      - {name: m, tool_call: true}
",
    ));
    assert_eq!(
        raw["providers"][0]["models"][0],
        json!({"name":"m","tool_call":true})
    );
    let found: Vec<_> = notices
        .iter()
        .map(|n| (n.severity, n.file.as_str(), n.key.as_str()))
        .collect();
    let error = |key| (vis_config::Severity::Error, "/home/.vis/config.yml", key);
    assert_eq!(
        found,
        [
            error("providers[0].is_image_input"),
            error("providers[0].models[0].tool_call"),
        ]
    );
}

#[test]
fn a_price_that_no_cost_can_use_has_a_notice() {
    for (pricing, key) in [
        ("{input: 1, output: 2, cached: 1}", "pricing.cached"),
        ("{input: \"free\", output: 2}", "pricing.input"),
    ] {
        let text = format!(
            "providers:\n  - id: p\n    models:\n      - {{name: m, pricing: {pricing}}}\n"
        );
        let (_, notices) = model_notices(&text);
        let found: Vec<_> = notices.iter().map(|notice| notice.key.as_str()).collect();
        assert_eq!(found, [format!("providers[0].models[0].{key}")], "{text}");
    }
}

#[test]
fn supported_provider_and_model_keys_have_no_notices() {
    for text in [
        concat!(
            "providers:\n  - id: p\n    is_vision_supported: true\n    models:\n      - name: m\n",
            "        is_tools_supported: true\n        is_reasoning_supported: true\n",
            "        is_vision_supported: false\n        is_parallel_tool_calls_supported: false\n",
            "        label: Chat\n        pricing: {input: 1.0, output: 2.0}\n",
        ),
        concat!(
            "providers:\n  - id: p\n    models:\n      - name: m\n",
            "        pricing: {input: 1, output: 2, cache_read: 0.1, cache_write_1h: 2, ",
            "tiers: [{above_tokens: 200000, input: 2}]}\n",
        ),
        concat!(
            "providers:\n  - id: code\n    base_url: https://cloudcode.example\n",
            "    cloud_project: my-project\n    models: []\n",
        ),
    ] {
        let (_, notices) = model_notices(text);
        assert_eq!(notices, [], "{text}");
    }
}

#[test]
fn a_timeout_of_a_removed_model_blocks_no_edit() {
    let file = "/home/.vis/config.yml";
    let text = "toggles: {engine_idle_zonos3_mini: 1 hour, engine_idle_pokka_q8: never}";
    let (host, paths) = setup(&[(file, text)]);
    let config = now(Config::read(host, paths, ConfigSources::default())).unwrap();
    validate(&config.raw()).unwrap();
    assert_eq!(
        vis_config::settings::global_value(&config, vis_config::BuiltIn::EngineIdlePokkaQ8),
        "never"
    );
    now(config.update(Tier::State, |value| value["grep"] = json!({}))).unwrap();
}
