use serde_json::Value;
use std::sync::Arc;
use vis_contract::settings::{SettingsItem, SettingsItems};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

#[test]
fn default_settings_nest_their_toggles_and_answer_in_batches() {
    let gateway = Gateway::new(
        Config {
            version: Some("dev".into()),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Default::default(),
    );
    let get = |path: &str| {
        let mut req = Request::new("GET", path);
        req.headers.insert(Header::Protocol, "26");
        req.headers.insert(Header::MinGateway, "26");
        req.headers.insert(Header::ClientName, "vis-tui");
        let answer = ready(gateway.handle(req));
        assert_eq!(answer.status, 200);
        let Body::Bytes(bytes) = answer.body else {
            panic!("expected a settings answer")
        };
        serde_json::from_slice::<Value>(&bytes).unwrap()
    };
    let batch = get("/v1/settings?ids=subagent_models,unknown,Invalid&global_ids=agent_name");
    assert_eq!(batch["items"]["agent_name"]["setting"]["value"], "Vis");
    vis_testkit::assert_schema("gateway", "settings_read", &batch);
    assert_eq!(batch["items"]["unknown"]["status"], 404);
    assert_eq!(batch["items"]["Invalid"]["status"], 400);
    let decoded: SettingsItems = serde_json::from_value(batch.clone()).unwrap();
    let SettingsItem::SettingRefused(refused) = &decoded.items["unknown"] else {
        panic!("expected a refusal for the unknown setting")
    };
    assert_eq!(refused.status, 404);
    assert_eq!(refused.error.r#type, "unknown-setting");
    assert_eq!(refused.error.message, "No setting in this scope");
    assert_eq!(refused.error.error_details.id.as_deref(), Some("unknown"));
    let settings = get("/v1/settings");
    for (state, expected) in [
        (vis_contract::gateway::KeepAwake::Inactive, "inactive"),
        (vis_contract::gateway::KeepAwake::Active, "active"),
        (vis_contract::gateway::KeepAwake::Unavailable, "unavailable"),
    ] {
        gateway.set_awake_status(state);
        let status = get("/v1/admin/status");
        assert_eq!(status["keep_awake"], expected);
        vis_testkit::assert_schema("gateway", "gateway_status", &status);
    }
    let power = get("/v1/settings?scope=global&ids=keep_awake");
    let row = &power["items"]["keep_awake"]["setting"];
    assert_eq!(row["value"], "agent");
    assert_eq!(row["choices"], serde_json::json!(["on", "agent", "off"]));
    let revision = settings["revision"].as_str().unwrap();
    assert_eq!(revision.len(), 64);
    assert!(
        revision
            .bytes()
            .all(|c| c.is_ascii_digit() || (b'a'..=b'f').contains(&c))
    );
    let mut toggles = Vec::new();
    let mut pending: Vec<&Value> = settings["groups"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|group| group["toggles"].as_array().unwrap())
        .collect();
    while let Some(toggle) = pending.pop() {
        pending.extend(toggle["children"].as_array().into_iter().flatten());
        toggles.push(toggle);
    }
    let toggle = |id: &str| *toggles.iter().find(|t| t["id"] == id).unwrap();
    assert!(toggles.iter().all(|row| row["id"] != "agent_name"));
    assert!(toggles.iter().all(|row| row["id"] != "keep_awake"));
    assert!(
        toggles
            .iter()
            .all(|row| row["id"] != "speech_model_idle_unload")
    );
    let engines = settings["groups"]
        .as_array()
        .unwrap()
        .iter()
        .find(|group| group["id"] == "engines")
        .unwrap();
    let idle_ids = [
        "engine_idle_gigaam_multilingual_v2_q8",
        "engine_idle_fireredvad_stream_q8",
        "engine_idle_pokka_q8",
        "engine_idle_d3_edge",
    ];
    let batch_idle = get(&format!("/v1/settings?global_ids={}", idle_ids.join(",")));
    for id in idle_ids {
        let idle = toggle(id);
        assert!(engines["toggles"].as_array().unwrap().contains(idle));
        assert_eq!(idle["type"], "enum", "{idle}");
        assert_eq!(idle["value"], "1 hour", "{idle}");
        assert_eq!(
            idle["choices"],
            serde_json::json!(["1 minute", "5 minutes", "15 minutes", "1 hour", "never"]),
        );
        assert_eq!(&batch_idle["items"][id]["setting"], idle);
    }
    let subagents = toggle("subagent_models");
    assert_eq!(
        subagents["value"],
        serde_json::json!({"mode":"recommended","preset":"balanced","custom":null})
    );
    assert_eq!(toggle("model_routing")["value"], subagents["value"]);
    assert!(subagents["parent"].is_null());
    assert!(
        toggles
            .iter()
            .all(|row| row["id"] != "council" && row["id"] != "subagents")
    );
    assert!(settings["groups"].as_array().unwrap().iter().any(|group| {
        group["id"] == "providers" && group["toggles"].as_array().unwrap().contains(subagents)
    }));
    assert_eq!(&batch["items"]["subagent_models"]["setting"], subagents);
}
