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
        req.headers.insert("x-vis-protocol", "23");
        req.headers.insert("x-vis-min-gateway-protocol", "22");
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
