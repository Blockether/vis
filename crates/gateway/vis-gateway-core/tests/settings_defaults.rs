use serde_json::Value;
use std::rc::Rc;
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request,
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

#[test]
fn default_settings_nest_their_toggles_and_answer_in_batches() {
    let gateway = Gateway::new(
        Config::default(),
        Ports {
            clock: Rc::new(ManualClock::default()),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Default::default(),
    );
    let get = |path| {
        let mut req = Request::new("GET", path);
        req.headers.insert("x-vis-protocol", "25");
        req.headers.insert("x-vis-min-gateway-protocol", "25");
        req.headers.insert("x-vis-client", "vis-tui");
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
    let settings = get("/v1/settings");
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
    // An idle voice model stays loaded for 1 hour by default.
    let idle = toggle("speech_model_idle_unload");
    assert_eq!(idle["value"], "1 hour", "{idle}");
    assert!(
        idle["choices"]
            .as_array()
            .unwrap()
            .contains(&serde_json::json!("1 hour"))
    );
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
