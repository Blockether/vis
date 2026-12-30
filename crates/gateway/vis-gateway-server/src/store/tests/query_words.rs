//! A query parameter with a closed list takes no other word, and never the default for one.
use super::*;

/// A gateway with one session, and what ends its store.
async fn gateway() -> (Gateway, String, impl FnOnce()) {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let session = store.session_create(NewSession::default()).await.unwrap();
    let sid = session.facts.session.id;
    let services = Services {
        store: store.clone(),
        events: Arc::new(CreationEvents::default()),
        ..Default::default()
    };
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_750_000_000_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        services,
    );
    let end = move || {
        drop(home);
        worker.join().unwrap();
    };
    (g, sid, end)
}

#[tokio::test]
async fn a_wrong_word_in_a_query_is_refused_with_the_words_that_fit() {
    let (g, sid, end) = gateway().await;
    let own = |rest: &str| format!("/v1/sessions/{sid}{rest}");
    let archived = "archived must be one of `exclude`, `include`, `only`.";
    let scope = "scope must be one of `global`, `project`, `session`.";
    let flag = |name: &str| format!("{name} must be one of `true`, `false`.");
    for (path, message) in [
        (
            own("/turns?status=qeued"),
            "status must be one of `queued`.",
        ),
        (
            own("/transcript?attachments=none"),
            "attachments must be one of `descriptors`.",
        ),
        (
            own("/alert?reason=quest"),
            "reason must be one of `question`, `answer`.",
        ),
        (
            own("?include=queued,transcripts"),
            "include must be one of `queued`, `resume`, `transcript`, `live_views`, \
             `input_views`, `model`, `slashes`, `keybindings`.",
        ),
        (own("?include=live_views&summary=1"), &flag("summary")),
        (
            "/v1/sessions?spaces=besides".into(),
            "spaces must be one of `aside`.",
        ),
        ("/v1/sessions?archived=yes".into(), archived),
        (
            "/v1/sessions?include_empty=yes".into(),
            &flag("include_empty"),
        ),
        ("/v1/projects?archived=yes".into(), archived),
        (
            "/v1/projects?include=space".into(),
            "include must be one of `spaces`.",
        ),
        (
            "/v1/router?probe=each".into(),
            "probe must be one of `changed`, `all`.",
        ),
        ("/v1/settings?scope=globl".into(), scope),
        ("/v1/mcp/servers?scope=globl".into(), scope),
        (
            "/v1/automations/runs?status=done".into(),
            "status must be one of `queued`, `running`, `completed`, `failed`, `cancelled`, \
             `skipped`, `unknown`.",
        ),
    ] {
        let answer = call(&g, "GET", &path, Value::Null, 400, Some("error_response")).await;
        assert_eq!(answer["error"]["message"], message, "{path}");
        assert_eq!(answer["error"]["type"], "invalid-query", "{path}");
    }
    drop(g);
    end();
}

/// What `schema` of `file` names, and the file of that.
fn resolved(file: &str, schema: &Value) -> Value {
    let Some(target) = schema["$ref"].as_str() else {
        return schema.clone();
    };
    let (other, pointer) = target.split_once('#').unwrap();
    let file = if other.is_empty() { file } else { other };
    let folder = concat!(env!("CARGO_MANIFEST_DIR"), "/../../../contract/schema");
    let text = std::fs::read_to_string(format!("{folder}/{file}")).unwrap();
    let document: Value = serde_json::from_str(&text).unwrap();
    resolved(file, document.pointer(pointer).unwrap())
}

/// The words of a closed parameter, or nothing for another one.
fn words(schema: &Value) -> Vec<String> {
    let schema = resolved("gateway.json", schema);
    if schema["type"] == "array" {
        return words(&schema["items"]);
    }
    if schema["type"] == "boolean" {
        return vec!["true".into(), "false".into()];
    }
    let one = [schema["const"].clone()];
    let listed = schema["enum"].as_array();
    let described = schema["oneOf"].as_array().into_iter().flatten();
    let described: Vec<_> = described.map(|row| row["const"].clone()).collect();
    let all = listed.map_or(one.as_slice(), Vec::as_slice);
    let texts = all.iter().chain(&described).filter_map(Value::as_str);
    texts.map(str::to_owned).collect()
}

/// A body that fits the operation, so that the route comes to the query. A scope in it does not
/// hide a wrong word in the query.
fn body(schema: &Value) -> Value {
    let server = json!({"scope": "global", "name": "local", "server": {"command": "true"}});
    let change = json!({"id": "goals", "action": "inherit"});
    match schema.as_str() {
        Some("mcp_server_write") => server,
        Some("mcp_server_enabled") => json!({"scope": "global", "enabled": true}),
        Some("mcp_auth_flow_request") => json!({"scope": "global", "flow_id": "flow"}),
        Some("mcp_auth_complete") => {
            json!({"scope": "global", "flow_id": "flow", "code": "code"})
        }
        Some("setting_write") => json!({"scope": "global", "id": "goals", "action": "inherit"}),
        Some("settings_batch") => json!({"scope": "global", "revision": "1", "changes": [change]}),
        _ => json!({}),
    }
}

/// The status and the error word of an answer. A stream and a file have no word.
async fn refusal(g: &Gateway, method: &str, target: &str, body: Value) -> (u16, String) {
    let answer = g.handle(request(method, target, body)).await;
    let Body::Bytes(bytes) = answer.body else {
        return (answer.status, String::new());
    };
    let body: Value = serde_json::from_slice(&bytes).unwrap_or_default();
    let kind = body["error"]["type"].as_str().unwrap_or_default();
    (answer.status, kind.to_owned())
}

/// The path of a route with a real session and an id that names nothing.
fn filled(path: &str, sid: &str) -> String {
    let parts = path.split('/').map(|part| match part {
        ":sid" => sid,
        part if part.starts_with(':') => "00000000-0000-4000-8000-000000000001",
        part => part,
    });
    parts.collect::<Vec<_>>().join("/")
}

#[tokio::test]
async fn a_number_parameter_takes_no_other_text() {
    let (g, sid, end) = gateway().await;
    let file = json!({"$ref": "gateway.json#/x-vis-routes"});
    let (mut checked, mut wrong) = (0, Vec::new());
    for route in resolved("", &file).as_array().unwrap() {
        let path = route["path"].as_str().unwrap();
        let operation = &route["operations"]["get"];
        let rows = operation["parameters"].as_array().into_iter().flatten();
        for row in rows.filter(|row| row["in"] == "query") {
            if resolved("gateway.json", &row["schema"])["type"] != "integer" {
                continue;
            }
            checked += 1;
            let name = row["name"].as_str().unwrap();
            for value in ["abc", "", "1.5", "99999999999999999999"] {
                // The transcript part of a session reads its window only when a client asks for it.
                let target = format!("{}?include=transcript&{name}={value}", filled(path, &sid));
                let (status, kind) = refusal(&g, "GET", &target, Value::Null).await;
                if status < 400 {
                    wrong.push(format!("{path}?{name}={value}: {status} {kind}"));
                }
            }
        }
    }
    drop(g);
    end();
    assert!(checked > 30, "{checked} parameters");
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

#[tokio::test]
async fn a_closed_parameter_takes_its_words_once_and_exactly() {
    let (g, sid, end) = gateway().await;
    let file = json!({"$ref": "gateway.json#/x-vis-routes"});
    let (mut checked, mut wrong) = (0, Vec::new());
    for route in resolved("", &file).as_array().unwrap() {
        let path = route["path"].as_str().unwrap();
        let filled = filled(path, &sid);
        for (method, operation) in route["operations"].as_object().unwrap() {
            let method = method.to_uppercase();
            let body = body(&operation["request_schema"]);
            let rows = operation["parameters"].as_array().into_iter().flatten();
            for row in rows.filter(|row| row["in"] == "query") {
                let words = words(&row["schema"]);
                let Some(word) = words.first() else {
                    continue;
                };
                checked += 1;
                let name = row["name"].as_str().unwrap();
                for value in [
                    format!("{word}&{name}={word}"),
                    format!("other&{name}={word}"),
                    String::new(),
                    format!("{word}%20"),
                    format!("{}X", word.to_uppercase()),
                    format!("{word}%zz"),
                    format!("{word},other"),
                ] {
                    let target = format!("{filled}?{name}={value}");
                    let (status, kind) = refusal(&g, &method, &target, body.clone()).await;
                    if (status, kind.as_str()) != (400, "invalid-query") {
                        wrong.push(format!("{method} {path}?{name}={value}: {status} {kind}"));
                    }
                }
                for word in &words {
                    let encoded = format!("%{:02x}{}", word.as_bytes()[0], &word[1..]);
                    for value in [word, &encoded] {
                        let target = format!("{filled}?{name}={value}");
                        let (status, kind) = refusal(&g, &method, &target, body.clone()).await;
                        if kind == "invalid-query" {
                            wrong.push(format!("{method} {path}?{name}={value}: {status}"));
                        }
                    }
                }
            }
        }
    }
    drop(g);
    end();
    assert!(checked > 40, "{checked} parameters");
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}
