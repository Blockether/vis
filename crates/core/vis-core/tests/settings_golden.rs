use serde_json::Value;
use std::rc::Rc;
use vis_core::{
    Body, Config, Gateway, Ports, Request,
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

#[test]
fn pinned_recorded_settings_match() {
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
        req.headers.insert("x-vis-protocol", "24");
        req.headers.insert("x-vis-min-gateway-protocol", "24");
        req.headers.insert("x-vis-client", "vis-tui");
        let answer = ready(gateway.handle(req));
        assert_eq!(answer.status, 200);
        let Body::Bytes(bytes) = answer.body else {
            panic!("expected a settings answer")
        };
        serde_json::from_slice::<Value>(&bytes).unwrap()
    };
    for recording in [
        include_str!("../../../../tests/golden/settings.json"),
        include_str!("../../../../tests/golden/read-fresh-sessions.json"),
        include_str!("../../../../tests/golden/read-populated-sessions.json"),
    ] {
        let recording: Value = serde_json::from_str(recording).unwrap();
        let exchanges = recording["exchanges"].as_array().unwrap();
        let response = |path| {
            exchanges
                .iter()
                .find(|exchange| exchange["request"]["path"] == path)
                .expect("settings exchange in recording")["response"]["body"]["json"]
                .clone()
        };
        let mut expected = response("/v1/settings");
        speech_idle_default(&mut expected);
        let mut actual = get("/v1/settings");
        // Revisions are opaque and include process-local inputs. Compare their public form.
        for document in [&mut expected, &mut actual] {
            let revision = document
                .as_object_mut()
                .unwrap()
                .shift_remove("revision")
                .unwrap();
            let hex = revision.as_str().unwrap();
            assert_eq!(hex.len(), 64);
            assert!(
                hex.bytes()
                    .all(|c| c.is_ascii_digit() || (b'a'..=b'f').contains(&c))
            );
        }
        assert_eq!(actual, expected);
        assert_eq!(
            get("/v1/settings/subagent_models"),
            response("/v1/settings/subagent_models")
        );
    }
}

/// The recorded gateway unloads an idle voice model after 5 minutes by default.
/// This gateway keeps it for 1 hour and offers that choice (docs/DIVERGENCE.md).
fn speech_idle_default(value: &mut Value) {
    match value {
        Value::Object(row) if row.get("id") == Some(&Value::from("speech_model_idle_unload")) => {
            if let Some(Value::Array(choices)) = row.get_mut("choices") {
                let at = choices
                    .iter()
                    .position(|c| c == "never")
                    .unwrap_or(choices.len());
                choices.insert(at, Value::from("1 hour"));
            }
            for (field, source) in [("value", "source"), ("inherited_value", "inherited_source")] {
                if row.get(field) == Some(&Value::from("5 minutes"))
                    && row.get(source) == Some(&Value::from("default"))
                {
                    row.insert(field.into(), Value::from("1 hour"));
                }
            }
        }
        Value::Object(map) => map.values_mut().for_each(speech_idle_default),
        Value::Array(items) => items.iter_mut().for_each(speech_idle_default),
        _ => {}
    }
}
