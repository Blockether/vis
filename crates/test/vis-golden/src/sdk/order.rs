//! Ordered replay keeps setup separate from source captures.

use super::{
    Exchange, Normalizer, Options, Reply, Request, Result, Suite, Target, first_diff,
    project_reply, request,
};
use serde::Deserialize;
use serde_json::Value;
use std::{collections::BTreeMap, io::Write};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Plan {
    #[serde(default)]
    headers: BTreeMap<String, String>,
    // The recordings predate the current protocol. This replaces only the
    // protocol values that a request already sends.
    #[serde(default)]
    protocol: Option<String>,
    steps: Vec<Step>,
}

#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
enum Step {
    Setup {
        request: Box<Request>,
        status: u16,
        #[serde(default)]
        authenticate: bool,
        settled: Option<Settled>,
        #[serde(default)]
        bind: BTreeMap<String, Binding>,
    },
    Exchange {
        route: String,
        index: usize,
        client: Option<String>,
        #[serde(default)]
        bind: BTreeMap<String, Binding>,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Settled {
    pointer: String,
    value: Value,
}

#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum Binding {
    Pointer(String),
    Prefixed { pointer: String, prefix: String },
}

impl Binding {
    fn parts(&self) -> (&str, &str) {
        match self {
            Self::Pointer(pointer) => (pointer, ""),
            Self::Prefixed { pointer, prefix } => (pointer, prefix),
        }
    }
}

fn find<'a>(suite: &'a Suite, route: &str, index: usize) -> Result<(&'a Exchange, String)> {
    let method = route.split_once(' ').ok_or("invalid SDK route")?.0;
    let case = index
        .checked_sub(1)
        .and_then(|i| suite.exchanges.get(route)?.get(i))
        .ok_or_else(|| format!("unknown SDK exchange: {route} #{index}"))?;
    Ok((case, method.into()))
}

// The plan identifies a recorded value and a JSON pointer to its live value.
// This also works for opaque handles and weak ETags, not only UUIDs.
fn bind(
    values: &mut BTreeMap<String, String>,
    bindings: &BTreeMap<String, Binding>,
    reply: &Value,
) -> Result<()> {
    let mut pending = BTreeMap::new();
    for (recorded, binding) in bindings {
        let (pointer, prefix) = binding.parts();
        let live = reply
            .pointer(pointer)
            .and_then(Value::as_str)
            .filter(|value| !value.is_empty())
            .ok_or_else(|| format!("missing binding at {pointer}"))?;
        let live = format!("{prefix}{live}");
        if values.get(recorded).is_some_and(|prior| prior != &live) {
            return Err(format!("conflicting binding at {pointer}").into());
        }
        let already_bound = values
            .iter()
            .chain(&pending)
            .any(|(old, value)| old != recorded && value == &live);
        if already_bound {
            return Err(format!("duplicate live binding at {pointer}").into());
        }
        pending.insert(recorded.clone(), live);
    }
    values.extend(pending);
    Ok(())
}

fn replace_text(text: &str, values: &BTreeMap<String, String>) -> String {
    let mut result = String::new();
    let mut input = text;
    while !input.is_empty() {
        if let Some((before, after)) = values
            .iter()
            .filter(|(before, _)| input.starts_with(before.as_str()))
            .max_by_key(|(before, _)| before.len())
        {
            result.push_str(after);
            input = &input[before.len()..];
        } else {
            let first = input.chars().next().expect("non-empty text");
            result.push(first);
            input = &input[first.len_utf8()..];
        }
    }
    result
}

// Built-in placeholders fill requests only. A reply can name `${workspace}`
// as text, for example in the manual.
fn recorded(values: &BTreeMap<String, String>) -> BTreeMap<String, String> {
    values
        .iter()
        .filter(|(name, _)| !name.starts_with("${"))
        .map(|(name, value)| (name.clone(), value.clone()))
        .collect()
}

fn remap_json(value: &mut Value, values: &BTreeMap<String, String>) {
    match value {
        Value::String(text) => *text = replace_text(text, values),
        Value::Array(items) => items.iter_mut().for_each(|item| remap_json(item, values)),
        Value::Object(object) => {
            for (name, mut item) in std::mem::take(object) {
                remap_json(&mut item, values);
                object.insert(replace_text(&name, values), item);
            }
        }
        _ => {}
    }
}

fn render(
    req: &mut Request,
    values: &BTreeMap<String, String>,
    headers: &BTreeMap<String, String>,
    protocol: Option<&str>,
) {
    for (name, value) in headers {
        req.headers
            .entry(name.clone())
            .or_insert_with(|| value.clone());
    }
    if let Some(protocol) = protocol {
        for name in ["x-vis-protocol", "x-vis-min-gateway-protocol"] {
            if let Some(value) = req.headers.get_mut(name) {
                protocol.clone_into(value);
            }
        }
    }
    req.path = replace_text(&req.path, values);
    if let Some(query) = req.query.as_mut() {
        *query = replace_text(query, values);
    }
    for value in req.headers.values_mut().chain(req.sse_match.values_mut()) {
        *value = replace_text(value, values);
    }
    if let Some(body) = &mut req.body {
        remap_json(body, values);
    }
    req.headers
        .insert("accept-encoding".into(), "identity".into());
}

fn wait_for_setup(
    request: &Request,
    status: u16,
    check: &Settled,
    send: &mut impl FnMut(&Request) -> std::io::Result<Reply>,
) -> Result<Option<Reply>> {
    let pointer = check
        .pointer
        .strip_prefix("/body")
        .ok_or("invalid body pointer")?;
    for _ in 0..60 {
        let reply = send(request)?;
        if reply.status != status || reply.body.pointer(pointer) == Some(&check.value) {
            return Ok(Some(reply));
        }
        std::thread::sleep(std::time::Duration::from_millis(100));
    }
    Ok(None)
}

pub(super) fn run(
    suite: &Suite,
    plan: &[u8],
    options: &Options<'_>,
    target: &Target,
    token: &str,
    out: impl Write,
) -> Result<()> {
    execute(
        suite,
        plan,
        options,
        target.port,
        token,
        |req| target.send(req),
        out,
    )
}

fn execute(
    suite: &Suite,
    plan: &[u8],
    options: &Options<'_>,
    port: u16,
    token: &str,
    mut send: impl FnMut(&Request) -> std::io::Result<Reply>,
    mut out: impl Write,
) -> Result<()> {
    let plan: Plan = serde_json::from_slice(plan)?;
    let mut cases = 0;
    for step in &plan.steps {
        if let Step::Setup {
            request,
            settled: Some(check),
            ..
        } = step
            && (request.method != "GET" || !check.pointer.starts_with("/body/"))
        {
            return Err("A settled check requires a GET and a body pointer.".into());
        }
        let bindings = match step {
            Step::Setup { bind, .. } => bind,
            Step::Exchange {
                route, index, bind, ..
            } => {
                find(suite, route, *index)?;
                cases += 1;
                bind
            }
        };
        if bindings
            .iter()
            .any(|(old, binding)| old.is_empty() || !binding.parts().0.starts_with('/'))
        {
            return Err("invalid SDK binding".into());
        }
    }
    if cases == 0 {
        return Err("SDK order plan has no recorded exchanges".into());
    }
    let mut values = BTreeMap::from([
        (
            "${workspace}".into(),
            options.workspace.to_string_lossy().into_owned(),
        ),
        ("${pid}".into(), std::process::id().to_string()),
    ]);
    let (mut matched, mut diff) = (0, 0);
    for step in plan.steps {
        match step {
            Step::Setup {
                mut request,
                status,
                authenticate,
                settled,
                bind: bindings,
            } => {
                render(
                    &mut request,
                    &values,
                    &plan.headers,
                    plan.protocol.as_deref(),
                );
                if authenticate {
                    request
                        .headers
                        .insert("x-vis-gateway-secret".into(), token.into());
                }
                let method = &request.method;
                let reply = if let Some(check) = settled.as_ref() {
                    wait_for_setup(&request, status, check, &mut send)?
                } else {
                    Some(send(&request)?)
                };
                let Some(reply) = reply else {
                    writeln!(out, "blocked setup {method}: the reply did not settle")?;
                    break;
                };
                if reply.status != status {
                    writeln!(
                        out,
                        "blocked setup {method}: expected HTTP {status}, got {}",
                        reply.status
                    )?;
                    break;
                }
                if let Err(error) = bind(&mut values, &bindings, &serde_json::to_value(reply)?) {
                    writeln!(out, "blocked setup {method}: {error}")?;
                    break;
                }
            }
            Step::Exchange {
                route,
                index,
                client,
                bind: bindings,
            } => {
                let (case, method) = find(suite, &route, index)?;
                let mut req = request(&method, case, options.workspace)?;
                render(&mut req, &values, &plan.headers, plan.protocol.as_deref());
                if let Some(client) = client {
                    let Some(id) = values.get(&client) else {
                        writeln!(out, "blocked client {route} #{index}: no live lease")?;
                        break;
                    };
                    req.headers.insert("x-vis-client-id".into(), id.clone());
                }
                let reply = send(&req)?;
                let status = reply.status;
                let mut actual = project_reply(reply, &case.response);
                let mut expected = case.response.clone();
                // A failed exchange must not populate bindings for dependent steps.
                let bound = if status == expected["status"] {
                    bind(&mut values, &bindings, &actual)
                } else if bindings.is_empty() {
                    Ok(())
                } else {
                    Err("exchange did not return the recorded status".into())
                };
                remap_json(&mut expected, &recorded(&values));
                // Keep known handles distinct from unrelated IDs that the normalizer
                // would otherwise replace with the same generic UUID placeholder.
                let mut handles = BTreeMap::new();
                for (recorded, live) in &values {
                    if !recorded.starts_with("${") {
                        let tag = format!("<sdk-handle-{}>", handles.len() + 1);
                        handles.entry(live.clone()).or_insert(tag);
                    }
                }
                for reply in [&mut expected, &mut actual] {
                    remap_json(reply, &handles);
                    Normalizer::new(options.shadow_home, port, token).reply(reply);
                }
                if let Some(change) = first_diff(String::new(), Some(&expected), Some(&actual)) {
                    diff += 1;
                    writeln!(
                        out,
                        "diff {route} #{index}: HTTP {} -> {status} at {}",
                        expected["status"], change.path
                    )?;
                } else {
                    matched += 1;
                    writeln!(out, "match {route} #{index}: HTTP {status}")?;
                }
                if let Err(error) = bound {
                    writeln!(out, "blocked binding {route} #{index}: {error}")?;
                    break;
                }
            }
        }
    }
    let blocked = cases - matched - diff;
    writeln!(
        out,
        "SDK ordered recordings: {matched} match, {diff} diff, {blocked} blocked"
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::path::Path;

    const OLD: &str = "captured-session";
    const LIVE: &str = "live-session";

    fn demo(setup_status: u16, owner: &str) -> String {
        let suite: Suite = serde_json::from_value(json!({
            "version": 1,
            "exchanges": {
                "GET /v1/sessions/:sid": [{
                    "request": {"path": format!("/v1/sessions/{OLD}"), "headers": {"x-vis-protocol":"22"},
                                "query": format!("owner={OLD}")},
                    "response": {"status": 200, "headers": {}, "body": {"json": {"sid": OLD, "owner": "sdk-lease/recorded"}}}
                }],
                "PATCH /v1/sessions/:sid": [{
                    "request": {"path": format!("/v1/sessions/{OLD}"), "headers": {"if-match":"opaque-etag"},
                                "body":{"json":{"source":OLD}}},
                    "response": {"status": 204, "headers": {}}
                }]
            }
        })).unwrap();
        let plan = json!({"headers":{"x-vis-protocol":"23"}, "steps":[
            {"kind":"setup", "status":201, "authenticate":true,
             "request":{"method":"POST", "path":"/v1/sessions",
             "body":{"root":"${workspace}"}},
             "bind":{(OLD):"/body/json/id", "${client}":"/body/json/client_id",
              "sdk-lease/recorded":{"pointer":"/body/json/client_id", "prefix":"sdk-lease/"}}},
            {"kind":"exchange", "route":"GET /v1/sessions/:sid", "index":1,
             "client":"${client}", "bind":{"opaque-etag":"/headers/etag"}},
            {"kind":"exchange", "route":"PATCH /v1/sessions/:sid", "index":1}
        ]});
        let plan = serde_json::to_vec(&plan).unwrap();
        let mut suite = suite;
        suite.exchanges.get_mut("GET /v1/sessions/:sid").unwrap()[0].response["headers"] =
            json!({"etag":"opaque-etag"});
        let mut log = Vec::new();
        let mut sent = 0;
        let options = Options {
            base_url: "http://127.0.0.1:7010",
            shadow_home: Path::new("/shadow"),
            workspace: Path::new("/shadow/workspace"),
            token_file: None,
        };
        execute(
            &suite,
            &plan,
            &options,
            7010,
            "test-local-token",
            |req| {
                sent += 1;
                let mut headers = BTreeMap::new();
                let (status, body) = match sent {
                    1 => {
                        assert_eq!(req.method, "POST");
                        assert_eq!(req.headers["x-vis-gateway-secret"], "test-local-token");
                        assert_eq!(req.headers["x-vis-protocol"], "23");
                        assert_eq!(req.body, Some(json!({"root":"/shadow/workspace"})));
                        (
                            setup_status,
                            json!({"json":{"id": LIVE, "client_id":"lease"}}),
                        )
                    }
                    2 => {
                        assert_eq!(req.method, "GET");
                        assert_eq!(req.path, format!("/v1/sessions/{LIVE}"));
                        assert_eq!(req.query.as_deref(), Some("owner=live-session"));
                        assert_eq!(req.headers["x-vis-client-id"], "lease");
                        assert_eq!(req.headers["x-vis-protocol"], "22");
                        headers.insert("etag".into(), vec!["live-etag".into()]);
                        (200, json!({"json":{"sid": LIVE, "owner":owner}}))
                    }
                    3 => {
                        assert_eq!(req.method, "PATCH");
                        assert_eq!(req.headers["if-match"], "live-etag");
                        assert_eq!(req.body, Some(json!({"source": LIVE})));
                        (204, json!({"empty":true}))
                    }
                    _ => panic!("extra request"),
                };
                Ok(Reply {
                    status,
                    body,
                    headers,
                })
            },
            &mut log,
        )
        .unwrap();
        assert_eq!(sent, if setup_status == 201 { 3 } else { 1 });
        String::from_utf8(log).unwrap()
    }

    #[test]
    fn replays_setup_then_exchanges_with_live_handles_and_validators() {
        assert!(demo(201, "sdk-lease/lease").ends_with("2 match, 0 diff, 0 blocked\n"));
        let wrong_owner = demo(201, "sdk-lease/another");
        assert!(wrong_owner.contains("at /body/json/owner"));
        assert!(wrong_owner.ends_with("1 match, 1 diff, 0 blocked\n"));
    }

    #[test]
    fn replies_keep_built_in_placeholder_text() {
        let values = BTreeMap::from([
            ("${workspace}".to_owned(), "/shadow/workspace".to_owned()),
            ("captured".to_owned(), "live".to_owned()),
        ]);
        let mut reply = json!({"text":"Use ${workspace} in captured"});
        remap_json(&mut reply, &recorded(&values));
        assert_eq!(reply["text"], "Use ${workspace} in live");
    }

    #[test]
    fn plan_protocol_replaces_only_sent_protocol_headers() {
        let mut req: Request = serde_json::from_value(json!({"method":"GET","path":"/v1/x",
            "headers":{"x-vis-protocol":"23","x-vis-min-gateway-protocol":"22","x-vis-client":"sdk"}}))
        .unwrap();
        render(&mut req, &BTreeMap::new(), &BTreeMap::new(), Some("24"));
        assert_eq!(req.headers["x-vis-protocol"], "24");
        assert_eq!(req.headers["x-vis-min-gateway-protocol"], "24");
        assert_eq!(req.headers["x-vis-client"], "sdk");
        let mut bare: Request =
            serde_json::from_value(json!({"method":"GET","path":"/v1/x"})).unwrap();
        render(&mut bare, &BTreeMap::new(), &BTreeMap::new(), Some("24"));
        assert!(!bare.headers.contains_key("x-vis-protocol"));
    }

    #[test]
    fn setup_read_waits_for_the_recorded_state() {
        let suite: Suite = serde_json::from_value(json!({
            "version": 1,
            "exchanges": {"GET /turn": [{
                "request": {"path":"/turn", "headers":{}},
                "response": {"status":200, "headers":{}, "body":{"json":{"status":"completed"}}}
            }]}
        }))
        .unwrap();
        let plan = serde_json::to_vec(&json!({"steps":[
            {"kind":"setup", "status":200, "request":{"method":"GET", "path":"/turn"},
             "settled":{"pointer":"/body/json/status", "value":"completed"}},
            {"kind":"exchange", "route":"GET /turn", "index":1}
        ]}))
        .unwrap();
        let options = Options {
            base_url: "http://127.0.0.1:7010",
            shadow_home: Path::new("/shadow"),
            workspace: Path::new("/shadow/workspace"),
            token_file: None,
        };
        let mut states = ["queued", "completed", "completed"].into_iter();
        let mut log = Vec::new();
        execute(
            &suite,
            &plan,
            &options,
            7010,
            "test-local-token",
            |request| {
                assert_eq!(request.method, "GET");
                Ok(Reply {
                    status: 200,
                    headers: BTreeMap::new(),
                    body: json!({"json":{"status":states.next().unwrap()}}),
                })
            },
            &mut log,
        )
        .unwrap();
        assert_eq!(states.next(), None);
        assert!(
            String::from_utf8(log)
                .unwrap()
                .ends_with("1 match, 0 diff, 0 blocked\n")
        );
    }

    #[test]
    fn failed_setup_blocks_dependent_exchanges_without_counting_a_match() {
        assert!(demo(403, "unused").ends_with("0 match, 0 diff, 2 blocked\n"));
    }

    #[test]
    fn a_binding_cannot_collapse_two_recorded_handles() {
        let bindings = BTreeMap::from([
            ("captured-a".into(), Binding::Pointer("/first".into())),
            ("captured-b".into(), Binding::Pointer("/second".into())),
        ]);
        let mut values = BTreeMap::new();
        let reply = json!({"first":"live-a", "second":"live-a"});
        assert!(bind(&mut values, &bindings, &reply).is_err());
        assert!(values.is_empty());
        values.insert("another".into(), "live-a".into());
        let reply = json!({"first":"live-a", "second":"live-b"});
        assert!(bind(&mut values, &bindings, &reply).is_err());
        assert_eq!(values.len(), 1);
    }

    #[test]
    fn substitutions_are_not_recursive_and_prefer_the_longest_id() {
        let values = BTreeMap::from([
            ("captured-a".into(), "captured-b".into()),
            ("captured-ab".into(), "other".into()),
            ("captured-b".into(), "live".into()),
        ]);
        assert_eq!(
            replace_text("/captured-a/captured-ab/captured-b", &values),
            "/captured-b/other/live"
        );
    }
}
