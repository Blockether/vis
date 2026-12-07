//! Native HTTP recording and replay for the Vis gateway.
mod edition;
mod http;

pub use edition::Micro;
mod normalize;

pub mod sdk;

use http::Target;
use normalize::Normalizer;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::collections::BTreeMap;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};

pub type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
struct Request {
    method: String,
    path: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    query: Option<String>,
    #[serde(default)]
    headers: BTreeMap<String, String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    body: Option<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    body_base64: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    body_asset: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    sse_until: Vec<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    sse_keep_open: bool,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    sse_match: BTreeMap<String, String>,
    #[serde(skip)]
    subscription_gate: Option<PathBuf>,
}

#[derive(Serialize)]
struct Reply {
    status: u16,
    headers: BTreeMap<String, Vec<String>>,
    body: Value,
}

#[derive(Debug, Deserialize, Serialize)]
struct Step {
    request: Request,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    capture: BTreeMap<String, String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    capture_fallback: Option<u16>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    expect: BTreeMap<String, Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    contract: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    settings_group: Option<String>,
}

impl Step {
    fn select_response(&self, reply: &mut Value) -> Result<()> {
        let Some(id) = &self.settings_group else {
            return Ok(());
        };
        let groups = reply
            .pointer_mut("/body/json/groups")
            .and_then(Value::as_array_mut)
            .ok_or("missing Settings groups")?;
        let mut matches = groups.iter().filter(|group| group["id"] == id.as_str());
        let group = matches
            .next()
            .ok_or_else(|| format!("missing Settings group: {id}"))?;
        if matches.next().is_some() {
            return Err(format!("duplicate Settings group: {id}").into());
        }
        *groups = vec![group.clone()];
        Ok(())
    }
}

#[derive(Debug, Deserialize)]
struct Plan {
    require_token: bool,
    steps: Vec<Step>,
    headers: BTreeMap<String, String>,
    #[serde(default)]
    provider: bool,
    #[serde(default)]
    runtime_packages: bool,
    #[serde(default)]
    model_assets: Option<String>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Fixture {
    format: u32,
    engine: Value,
    require_token: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    provider: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    runtime_packages: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    model_assets: Option<String>,
    exchanges: Vec<Exchange>,
}

#[derive(Debug, Deserialize, Serialize)]
struct Exchange {
    #[serde(flatten)]
    step: Step,
    #[serde(skip_serializing_if = "Option::is_none")]
    sent: Option<Value>,
    response: Value,
}

/// Inputs applied to a recording or a replay. Do not copy the token file into a fixture.
#[derive(Debug)]
pub struct Options<'a> {
    pub base_url: &'a str,
    pub shadow_home: &'a Path,
    pub workspace: &'a Path,
    pub token_file: Option<&'a Path>,
}

struct Run {
    target: Target,
    normalize: Normalizer,
    vars: BTreeMap<String, String>,
}

impl Run {
    fn new(options: &Options<'_>) -> Result<Self> {
        let token = options
            .token_file
            .map(fs::read_to_string)
            .transpose()?
            .unwrap_or_default();
        let token = token.trim();
        if options.token_file.is_some()
            && (token.is_empty() || token.bytes().any(|b| b <= b' ' || b == 127))
        {
            return Err("invalid token file".into());
        }
        let target = Target::parse(options.base_url, !token.is_empty())?;
        let normalize = Normalizer::new(options.shadow_home, target.port, token);
        let mut vars = BTreeMap::from([
            ("token".into(), token.into()),
            (
                "workspace".into(),
                options.workspace.to_string_lossy().into(),
            ),
            ("idempotency".into(), fresh_id()?),
            ("client_pid".into(), std::process::id().to_string()),
            (
                "session".into(),
                "00000000-0000-4000-8000-000000000001".into(),
            ),
            ("session_prefix".into(), "00000000".into()),
            ("cursor".into(), "0".into()),
        ]);
        if let Some(port) = std::env::var("VIS_TEST_PROVIDER_PORT")
            .ok()
            .and_then(|port| port.parse::<u16>().ok())
            .filter(|port| !matches!(port, 0 | 7890))
        {
            vars.insert(
                "loopback_provider_url".into(),
                format!("http://127.0.0.1:{port}/v1"),
            );
        }
        Ok(Self {
            target,
            normalize,
            vars,
        })
    }

    fn render(&self, request: &Request) -> Result<Request> {
        if request.body.as_ref().and_then(|b| b["base_url"].as_str())
            == Some("${loopback_provider_url}")
            && !self.vars.contains_key("loopback_provider_url")
        {
            return Err("start the loopback provider before this request".into());
        }
        let mut req = request.clone();
        if req.path == "/v1/events" {
            let gate = match req.sse_match.get("turn_id").map(String::as_str) {
                Some("${text}") => Some("VIS_GOLDEN_TEXT_READY"),
                Some("${tool}") => Some("VIS_GOLDEN_TOOL_READY"),
                _ => None,
            };
            req.subscription_gate = gate.and_then(std::env::var_os).map(PathBuf::from);
        }
        req.path = self.interpolate(&req.path);
        req.query = req.query.map(|s| self.interpolate(&s));
        req.headers
            .retain(|_, v| !v.contains("${token}") || !self.vars["token"].is_empty());
        for value in req.headers.values_mut() {
            *value = self.interpolate(value);
        }
        for value in req.sse_match.values_mut() {
            *value = self.interpolate(value);
        }
        if let Some(body) = &mut req.body {
            self.render_body(body);
        }
        Ok(req)
    }

    fn render_body(&self, v: &mut Value) {
        match v {
            Value::String(s) if s == "${client_pid}" => *v = json!(std::process::id()),
            Value::String(s) => *s = self.interpolate(s),
            Value::Object(o) => o.values_mut().for_each(|v| self.render_body(v)),
            Value::Array(a) => a.iter_mut().for_each(|v| self.render_body(v)),
            _ => {}
        }
    }

    fn interpolate(&self, mut template: &str) -> String {
        let mut result = String::new();
        while let Some((before, after)) = template.split_once("${") {
            result.push_str(before);
            let Some((name, remainder)) = after.split_once('}') else {
                result.push_str("${");
                result.push_str(after);
                return result;
            };
            // A missing binding must not prevent reporting later 501 replies.
            result.push_str(self.vars.get(name).map_or("0", String::as_str));
            template = remainder;
        }
        result.push_str(template);
        result
    }

    fn send(&mut self, req: &Request) -> Result<Value> {
        Ok(serde_json::to_value(self.target.send(req)?)?)
    }

    fn capture(&mut self, step: &Step, response: &Value) -> Result<()> {
        if step
            .capture_fallback
            .is_some_and(|status| response["status"] == status)
        {
            return Ok(());
        }
        let mut missing = vec![];
        for (name, pointer) in &step.capture {
            let value = response.pointer(pointer).and_then(|v| match v {
                Value::String(s) if !s.is_empty() => Some(s.clone()),
                Value::Number(n) => Some(n.to_string()),
                _ => None,
            });
            if let Some(value) = value {
                if name == "session"
                    && let Some(prefix) = value.get(..8)
                {
                    self.vars.insert("session_prefix".into(), prefix.into());
                }
                let secret = match name.as_str() {
                    "web_launch_code" => Some("web-launch-code"),
                    "voice_media_ticket" => Some("voice-media-ticket"),
                    "attach_stream" => Some("attach-stream"),
                    _ => None,
                };
                if let Some(kind) = secret {
                    self.normalize.credential(kind, &value);
                }
                self.vars.insert(name.clone(), value);
            } else {
                self.vars.remove(name);
                missing.push(name.as_str());
            }
        }
        if missing.is_empty() {
            Ok(())
        } else {
            Err(format!("missing reply bindings: {}", missing.join(", ")).into())
        }
    }

    fn sample(&mut self, request: &Request) -> Result<Value> {
        let mut request = serde_json::to_value(request)?;
        self.normalize.reply(&mut request);
        Ok(request)
    }
}

// A fresh key prevents an old recording from matching an existing idempotent create.
fn fresh_id() -> io::Result<String> {
    use std::io::Read;
    let mut bytes = [0; 16];
    fs::File::open("/dev/urandom")?.read_exact(&mut bytes)?;
    bytes[6] = (bytes[6] & 15) | 0x40;
    bytes[8] = (bytes[8] & 63) | 0x80;
    let mut id = String::new();
    use std::fmt::Write;
    for (i, b) in bytes.iter().enumerate() {
        if matches!(i, 4 | 6 | 8 | 10) {
            id.push('-');
        }
        write!(id, "{b:02x}").unwrap();
    }
    Ok(id)
}

/// Record a plan against a running shadow gateway and write a normalized fixture.
/// `bin/golden record` owns the native process; this function only sends HTTP.
pub fn record(plan: &Path, output: &Path, engine: Value, options: &Options<'_>) -> Result<()> {
    let plan: Plan = serde_json::from_slice(&fs::read(plan)?)?;
    let mut run = Run::new(options)?;
    let mut exchanges = Vec::new();
    for mut step in plan.steps {
        for (key, value) in &plan.headers {
            step.request
                .headers
                .entry(key.clone())
                .or_insert_with(|| value.clone());
        }
        let req = run.render(&step.request)?;
        let mut response = run
            .send(&req)
            .map_err(|err| format!("{} {}: {err}", req.method, step.request.path))?;
        for (pointer, expected) in &step.expect {
            if response.pointer(pointer) != Some(expected) {
                return Err(format!(
                    "{} {}: expected {expected} at {pointer} (HTTP {})",
                    req.method, step.request.path, response["status"]
                )
                .into());
            }
        }
        run.capture(&step, &response).map_err(|error| {
            format!(
                "{} {} (HTTP {}): {error}",
                step.request.method, step.request.path, response["status"]
            )
        })?;
        if response.pointer("/body/stopped") == Some(&Value::Bool(false)) {
            return Err(format!("SSE closed before its stop event: {}", step.request.path).into());
        }
        let sent = run.sample(&req)?;
        step.select_response(&mut response)?;
        run.normalize.reply(&mut response);
        let unchanged = sent == serde_json::to_value(&step.request)?;
        exchanges.push(Exchange {
            step,
            sent: (!unchanged).then_some(sent),
            response,
        });
    }
    let fixture = Fixture {
        format: 1,
        engine,
        require_token: plan.require_token,
        provider: plan.provider,
        runtime_packages: plan.runtime_packages,
        model_assets: plan.model_assets,
        exchanges,
    };
    let mut data = serde_json::to_vec_pretty(&fixture)?;
    if data.len() > 900_000 {
        data = serde_json::to_vec(&fixture)?;
    }
    data.push(b'\n');
    if data.len() > 1_000_000 {
        return Err("fixture exceeds 1 MB; split the plan".into());
    }
    // Do not store a capture if a server sent the literal credential in a form not covered above.
    let token = run.vars["token"].as_bytes();
    if (!token.is_empty() && data.windows(token.len()).any(|window| window == token))
        || run.normalize.retains_credential(&data)
    {
        return Err("fixture contains an unredacted credential".into());
    }
    fs::write(output, data)?;
    Ok(())
}

/// Counts printed by the replay runner. Required fixtures need all exchanges to match.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Summary {
    pub matched: usize,
    pub diff: usize,
    pub unimplemented: usize,
    /// Micro replies that match the documented absent-backend answer.
    pub absent_backend: usize,
}

impl Summary {
    pub fn all_match(&self) -> bool {
        self.diff == 0 && self.unimplemented == 0
    }
}

impl std::ops::AddAssign for Summary {
    fn add_assign(&mut self, other: Self) {
        self.matched += other.matched;
        self.diff += other.diff;
        self.unimplemented += other.unimplemented;
        self.absent_backend += other.absent_backend;
    }
}

#[derive(Serialize)]
struct Diff<'a> {
    path: String,
    expected: Option<&'a Value>,
    actual: Option<&'a Value>,
}

fn decimal(s: &str) -> Option<(bool, String, i64)> {
    let (negative, s) = s.strip_prefix('-').map_or((false, s), |s| (true, s));
    let (mantissa, exponent) = match s.split_once(['e', 'E']) {
        Some((m, e)) => (m, e.parse::<i64>().ok()?),
        None => (s, 0),
    };
    let (whole, fraction) = mantissa.split_once('.').unwrap_or((mantissa, ""));
    let digits = format!("{whole}{fraction}");
    let digits = digits.trim_start_matches('0');
    if digits.is_empty() {
        return Some((false, String::new(), 0));
    }
    let significant = digits.trim_end_matches('0');
    let exponent = exponent
        .checked_sub(fraction.len() as i64)?
        .checked_add((digits.len() - significant.len()) as i64)?;
    Some((negative, significant.into(), exponent))
}

fn first_diff<'a>(
    path: String,
    expected: Option<&'a Value>,
    actual: Option<&'a Value>,
) -> Option<Diff<'a>> {
    match (expected, actual) {
        (a, b) if a == b => None,
        (Some(Value::Number(a)), Some(Value::Number(b)))
            if decimal(&a.to_string()).is_some_and(|n| Some(n) == decimal(&b.to_string())) =>
        {
            None
        }
        (Some(Value::Object(a)), Some(Value::Object(b))) => {
            a.keys().chain(b.keys()).find_map(|key| {
                let key_path = key.replace('~', "~0").replace('/', "~1");
                first_diff(format!("{path}/{key_path}"), a.get(key), b.get(key))
            })
        }
        (Some(Value::Array(a)), Some(Value::Array(b))) => (0..a.len().max(b.len()))
            .find_map(|i| first_diff(format!("{path}/{i}"), a.get(i), b.get(i))),
        _ => Some(Diff {
            path,
            expected,
            actual,
        }),
    }
}

fn compact(v: Option<&Value>) -> Value {
    v.map_or_else(|| json!({"absent": true}), |v| {
        let encoded = v.to_string();
        if encoded.len() > 200 {
            json!({"preview": encoded.chars().take(180).collect::<String>(), "bytes": encoded.len()})
        } else {
            v.clone()
        }
    })
}

fn align_settings_revision(
    method: &str,
    path: &str,
    expected: &Value,
    actual: &mut Value,
    seen: &mut BTreeMap<String, String>,
) {
    if !matches!(method, "GET" | "PATCH") || path != "/v1/settings" || actual["status"] != 200 {
        return;
    }
    let pointer = "/body/json/revision";
    let digest = |text: &str| {
        text.len() == 64
            && text
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
    };
    let Some(want) = expected
        .pointer(pointer)
        .and_then(Value::as_str)
        .filter(|s| digest(s))
    else {
        return;
    };
    let Some(got) = actual.pointer_mut(pointer) else {
        return;
    };
    let Some(id) = got.as_str().filter(|s| digest(s)) else {
        return;
    };
    // Recorded hashes cover process-local objects. Compare the identity within one replay,
    // not the bytes of a revision made by another daemon.
    let compatible = if let Some(prior) = seen.get(id) {
        prior == want
    } else if seen.values().any(|prior| prior == want) {
        false
    } else {
        seen.insert(id.into(), want.into());
        true
    };
    if compatible {
        *got = Value::from(want);
    }
}

/// The recorded gateway unloads an idle voice model after 5 minutes by default.
/// This gateway keeps it for 1 hour and offers that choice. Give back the
/// recorded setting row, and the recorded `idle_unload_seconds` of the loaded
/// model report, when the reply differs only in that default.
fn align_speech_idle_default(expected: &Value, actual: &mut Value) {
    match (expected, actual) {
        (Value::Object(want), Value::Object(got))
            if want.get("id") == Some(&json!("speech_model_idle_unload")) =>
        {
            let now = speech_idle_now(want);
            if *got == now {
                got.clone_from(want);
            }
        }
        (Value::Object(want), Value::Object(got)) => {
            for (key, value) in got.iter_mut() {
                let Some(recorded) = want.get(key) else {
                    continue;
                };
                if key == "idle_unload_seconds" && *recorded == json!(300) && *value == json!(3600)
                {
                    value.clone_from(recorded);
                }
                align_speech_idle_default(recorded, value);
            }
        }
        (Value::Array(want), Value::Array(got)) => {
            for (recorded, value) in want.iter().zip(got.iter_mut()) {
                align_speech_idle_default(recorded, value);
            }
        }
        (
            Value::Null
            | Value::Bool(_)
            | Value::Number(_)
            | Value::String(_)
            | Value::Array(_)
            | Value::Object(_),
            _,
        ) => {}
    }
}

/// The recorded `speech_model_idle_unload` row with this gateway's default.
fn speech_idle_now(recorded: &serde_json::Map<String, Value>) -> serde_json::Map<String, Value> {
    let mut row = recorded.clone();
    if let Some(Value::Array(choices)) = row.get_mut("choices")
        && !choices.contains(&json!("1 hour"))
    {
        let at = choices
            .iter()
            .position(|choice| choice == "never")
            .unwrap_or(choices.len());
        choices.insert(at, json!("1 hour"));
    }
    for (field, source) in [("value", "source"), ("inherited_value", "inherited_source")] {
        if recorded.get(field) == Some(&json!("5 minutes"))
            && recorded.get(source) == Some(&json!("default"))
        {
            row.insert(field.into(), json!("1 hour"));
        }
    }
    row
}

#[test]
fn speech_idle_default_aligns_only_the_new_default() {
    let recorded = json!({"body":{"json":{"groups":[{"toggles":[{"id":"speech_model_idle_unload",
        "choices":["1 minute","5 minutes","15 minutes","never"],"value":"5 minutes","source":"default",
        "inherited_value":"5 minutes","inherited_source":"default"}]}]}}});
    let mut now = recorded.clone();
    now["body"]["json"]["groups"][0]["toggles"][0] = json!({"id":"speech_model_idle_unload",
        "choices":["1 minute","5 minutes","15 minutes","1 hour","never"],"value":"1 hour","source":"default",
        "inherited_value":"1 hour","inherited_source":"default"});
    let mut changed = now.clone();
    align_speech_idle_default(&recorded, &mut now);
    assert_eq!(now, recorded);
    changed["body"]["json"]["groups"][0]["toggles"][0]["value"] = json!("never");
    align_speech_idle_default(&recorded, &mut changed);
    assert_ne!(changed, recorded, "another difference stays a difference");

    let recorded = json!({"speech_models":{"idle_unload_seconds":300,"models":[]}});
    let mut now = json!({"speech_models":{"idle_unload_seconds":3600,"models":[]}});
    align_speech_idle_default(&recorded, &mut now);
    assert_eq!(now, recorded);
    let mut never = json!({"speech_models":{"idle_unload_seconds":null,"models":[]}});
    align_speech_idle_default(&recorded, &mut never);
    assert_ne!(never, recorded, "another value stays a difference");
}

fn mixed_snapshot(reply: &Value) -> Option<&serde_json::Map<String, Value>> {
    let frames = reply.pointer("/body/sse")?.as_array()?;
    let ready = frames.first()?.pointer("/data/json")?.as_object()?;
    if ready.get("type")?.as_str()? != "subscription.ready"
        || !ready.get("is_live")?.as_bool()?
        || !ready.get("tasks")?.as_array()?.is_empty()
    {
        return None;
    }
    let id = ready.get("current_turn_id")?.as_str()?;
    let cursor = ready.get("cursor")?.as_u64()?;
    let task_seq = ready.get("tasks_seq")?.as_u64()?;
    let events = frames
        .iter()
        .skip(1)
        .filter_map(|f| f.pointer("/data/json"));
    let (head, latest) = events
        .filter_map(|e| e["seq"].as_u64().map(|seq| (seq, e)))
        .fold((cursor, 0), |(head, latest), (seq, event)| {
            let observed = if seq <= task_seq && event["turn_id"] == id {
                event["iteration"].as_u64().unwrap_or(0)
            } else {
                0
            };
            (head.max(seq), latest.max(observed))
        });
    if task_seq < cursor || task_seq > head {
        return None;
    }
    if let Some(iteration) = ready.get("latest_iteration")
        && !(1..=latest).contains(&iteration.as_u64()?)
    {
        return None;
    }
    Some(ready)
}

fn align_live_snapshot(req: &Request, expected: &Value, actual: &mut Value) {
    if req.method != "GET" || req.path != "/v1/events" || !req.sse_match.contains_key("turn_id") {
        return;
    }
    let Some(want) = mixed_snapshot(expected) else {
        return;
    };
    let Some(got) = mixed_snapshot(actual) else {
        return;
    };
    if want["current_turn_id"] != got["current_turn_id"] || want["cursor"] != got["cursor"] {
        return;
    }
    // The recording samples the replay and the task cursor at separate times.
    // Only compare like snapshots of the same turn; never change a journal frame.
    let Some(got) = actual
        .pointer_mut("/body/sse/0/data/json")
        .and_then(Value::as_object_mut)
    else {
        return;
    };
    got.insert("tasks_seq".into(), want["tasks_seq"].clone());
    if let Some(iteration) = want.get("latest_iteration") {
        got.insert("latest_iteration".into(), iteration.clone());
    } else {
        got.remove("latest_iteration");
    }
}

#[cfg(test)]
#[test]
fn live_snapshot_comparison_keeps_journal_order_and_task_payload() {
    let (req, expected, mut actual) = mixed_live_snapshots();
    align_live_snapshot(&req, &expected, &mut actual);
    assert_eq!(expected, actual);

    let (_, _, mut invalid) = mixed_live_snapshots();
    invalid["body"]["sse"][0]["data"]["json"]["tasks_seq"] = json!(99);
    align_live_snapshot(&req, &expected, &mut invalid);
    assert_ne!(expected, invalid);

    let (_, _, mut tasks_changed) = mixed_live_snapshots();
    tasks_changed["body"]["sse"][0]["data"]["json"]["tasks"] = json!([{"id":"unexpected"}]);
    align_live_snapshot(&req, &expected, &mut tasks_changed);
    assert_ne!(expected, tasks_changed);
}

#[cfg(test)]
fn mixed_live_snapshots() -> (Request, Value, Value) {
    let req = Request {
        method: "GET".into(),
        path: "/v1/events".into(),
        sse_match: BTreeMap::from([("turn_id".into(), "raw-id".into())]),
        ..Request::default()
    };
    let expected = json!({"status":200,"body":{"sse":[
        {"data":{"json":{"type":"subscription.ready","cursor":0,"current_turn_id":"<uuid-1>",
            "is_live":true,"tasks_seq":1,"tasks":[]}}},
        {"data":{"json":{"type":"turn.started","turn_id":"<uuid-1>","seq":1}}},
        {"data":{"json":{"type":"turn.progress","turn_id":"<uuid-1>","seq":2,"iteration":1}}}
    ]}});
    let mut actual = expected.clone();
    let ready = &mut actual["body"]["sse"][0]["data"]["json"];
    ready["tasks_seq"] = json!(2);
    ready["latest_iteration"] = json!(1);
    (req, expected, actual)
}

fn align_interface_topology(req: &Request, expected: &Value, actual: &mut Value) {
    if req.method != "GET" || req.path != "/v1/capabilities" {
        return;
    }
    let pointer = "/body/json/addresses";
    let (Some(want), Some(got)) = (expected.pointer(pointer), actual.pointer_mut(pointer)) else {
        return;
    };
    // Only the list made entirely from local interfaces can vary with this host.
    let Some(port) = want
        .as_array()
        .and_then(|list| interface_address_port(list))
    else {
        return;
    };
    if got.as_array().and_then(|list| interface_address_port(list)) == Some(port) {
        *got = want.clone();
    }
}

fn interface_address_port(addresses: &[Value]) -> Option<&str> {
    let port = addresses
        .first()?
        .as_str()?
        .strip_prefix("http://<interface-address-1>:")?;
    if port
        .strip_prefix("<port-")?
        .strip_suffix('>')?
        .parse::<usize>()
        .ok()?
        == 0
    {
        return None;
    }
    addresses
        .iter()
        .enumerate()
        .all(|(index, address)| {
            address.as_str() == Some(&format!("http://<interface-address-{}>:{port}", index + 1))
        })
        .then_some(port)
}

/// The legacy flag, terminal sequence and single provider progress row of a
/// cancelled replay that a reconnect can see on either side of cancellation.
fn cancel_snapshot_parts(
    req: &Request,
    expected: &Value,
    actual: &Value,
) -> Option<(bool, u64, usize)> {
    if req.method != "GET"
        || req.path != "/v1/events"
        || req.sse_until.first().map(String::as_str) != Some("turn.cancelled")
        || !req.sse_match.contains_key("turn_id")
        || actual.pointer("/body/sse/0/data/json/is_live") != Some(&Value::Bool(false))
    {
        return None;
    }
    let ready = expected.pointer("/body/sse/0/data/json")?;
    let legacy = ready.get("tasks_seq").is_some();
    if ready["type"] != "subscription.ready"
        || ready["is_live"] != true
        || !ready["current_turn_id"].is_string()
        || (legacy && mixed_snapshot(expected).is_none())
    {
        return None;
    }
    let turn = &ready["current_turn_id"];
    let frames = expected["body"]["sse"].as_array()?;
    let terminal = frames
        .last()
        .and_then(|frame| frame.pointer("/data/json"))?;
    if terminal["type"] != "turn.cancelled" || &terminal["turn_id"] != turn {
        return None;
    }
    let seq = terminal["seq"].as_u64()?;
    let mut progress = frames.iter().enumerate().skip(1).filter(|(_, frame)| {
        frame.pointer("/data/json").is_some_and(|event| {
            event["type"] == "turn.progress"
                && event["progress"] == "provider-call"
                && &event["turn_id"] == turn
        })
    });
    let (index, _) = progress.next()?;
    if progress.next().is_some() {
        return None;
    }
    Some((legacy, seq, index))
}

fn align_cancel_snapshot(req: &Request, expected: &Value, actual: &mut Value) {
    let Some((legacy, seq, index)) = cancel_snapshot_parts(req, expected, actual) else {
        return;
    };
    // A reconnect can start on either side of cancellation. Keep every raw row.
    // The historical subscription instead pruned the final provider progress.
    let mut settled = expected.clone();
    let frames = settled["body"]["sse"]
        .as_array_mut()
        .expect("validated replay");
    if legacy {
        frames.remove(index);
    }
    let ready = frames[0]["data"]["json"]
        .as_object_mut()
        .expect("validated ready");
    ready.insert("current_turn_id".into(), Value::Null);
    ready.insert("is_live".into(), Value::Bool(false));
    if legacy {
        ready.insert("tasks_seq".into(), seq.into());
        ready.remove("latest_iteration");
    }
    if &settled == actual {
        *actual = expected.clone();
    }
}

#[cfg(test)]
#[test]
fn cancelled_snapshot_preserves_queue_and_terminal_rows() {
    let proof: Value = serde_json::from_str(include_str!(
        "../../../../tests/golden/proofs/snapshot-time.json"
    ))
    .unwrap();
    let early: Exchange = serde_json::from_value(proof["a"]["20"].clone()).unwrap();
    let late: Exchange = serde_json::from_value(proof["late"]["20"].clone()).unwrap();
    let expected = early.response;
    let req = early.step.request;
    let mut actual = late.response;
    let settled = actual.clone();
    align_cancel_snapshot(&req, &expected, &mut actual);
    assert_eq!(expected, actual);

    let mut missing_deletion = settled.clone();
    assert_eq!(
        missing_deletion["body"]["sse"]
            .as_array_mut()
            .unwrap()
            .remove(3)["data"]["json"]["type"],
        "turn.queued.deleted"
    );
    align_cancel_snapshot(&req, &expected, &mut missing_deletion);
    assert_ne!(expected, missing_deletion);

    let mut wrong_terminal = settled;
    wrong_terminal["body"]["sse"][4]["data"]["json"]["turn_id"] = json!("<uuid-12>");
    align_cancel_snapshot(&req, &expected, &mut wrong_terminal);
    assert_ne!(expected, wrong_terminal);
}

#[cfg(test)]
#[test]
fn raw_cancel_reconnect_preserves_all_rows_and_the_cursor() {
    let fixture: Fixture =
        serde_json::from_str(include_str!("../../../../tests/golden/turns.json")).unwrap();
    let exchange = fixture
        .exchanges
        .iter()
        .find(|exchange| {
            exchange
                .step
                .request
                .sse_until
                .first()
                .is_some_and(|kind| kind == "turn.cancelled")
        })
        .unwrap();
    let (req, expected) = (&exchange.step.request, &exchange.response);
    let mut live = expected.clone();
    let turn =
        live["body"]["sse"].as_array().unwrap().last().unwrap()["data"]["json"]["turn_id"].clone();
    let ready = &mut live["body"]["sse"][0]["data"]["json"];
    ready["is_live"] = json!(true);
    ready["current_turn_id"] = turn;
    let mut settled = live.clone();
    settled["body"]["sse"][0]["data"]["json"]["is_live"] = json!(false);
    settled["body"]["sse"][0]["data"]["json"]["current_turn_id"] = Value::Null;
    let mut changed_cursor = settled.clone();
    changed_cursor["body"]["sse"][0]["data"]["json"]["cursor"] = json!(0);
    align_cancel_snapshot(req, &live, &mut changed_cursor);
    assert_ne!(live, changed_cursor);
    let mut missing_progress = settled.clone();
    missing_progress["body"]["sse"]
        .as_array_mut()
        .unwrap()
        .remove(2);
    align_cancel_snapshot(req, &live, &mut missing_progress);
    assert_ne!(live, missing_progress);
    align_cancel_snapshot(req, &live, &mut settled);
    assert_eq!(live, settled);
}

fn align_runtime_samples(
    req: &Request,
    expected: &Value,
    actual: &mut Value,
    completed_turn: bool,
) {
    if req.method != "GET" || req.path != "/metrics" {
        return;
    }
    let (Some(want), Some(got)) = (
        expected.pointer("/body/json"),
        actual.pointer_mut("/body/json"),
    ) else {
        return;
    };
    let single_session = |row: &Value| matches!(row["env_cache_size"].as_u64(), Some(0 | 1));
    if completed_turn && single_session(want) && single_session(got) {
        got["env_cache_size"] = want["env_cache_size"].clone();
    }
    if want["env_memory_pressure"].is_boolean() && got["env_memory_pressure"].is_boolean() {
        got["env_memory_pressure"] = want["env_memory_pressure"].clone();
    }
}

#[cfg(test)]
#[test]
fn idle_runtime_comparison_aligns_pressure_but_not_the_cache_count() {
    let golden: Fixture = serde_json::from_str(include_str!(
        "../../../../tests/golden/read-fresh-gateway.json"
    ))
    .unwrap();
    let exchange = golden
        .exchanges
        .iter()
        .find(|exchange| exchange.step.request.path == "/metrics")
        .unwrap();
    let (req, expected) = (&exchange.step.request, &exchange.response);
    let mut actual = expected.clone();
    actual["body"]["json"]["env_memory_pressure"] = json!(
        !expected["body"]["json"]["env_memory_pressure"]
            .as_bool()
            .unwrap()
    );
    align_runtime_samples(req, expected, &mut actual, false);
    assert_eq!(*expected, actual);

    actual["body"]["json"]["env_cache_size"] = json!(1);
    align_runtime_samples(req, expected, &mut actual, false);
    assert_ne!(*expected, actual);
}

#[cfg(test)]
#[test]
fn runtime_sample_comparison_leaves_heap_limit_and_large_counts_exact() {
    let proof: Value = serde_json::from_str(include_str!(
        "../../../../tests/golden/proofs/runtime-samples.json"
    ))
    .unwrap();
    let early: Exchange = serde_json::from_value(proof["cache-early"].clone()).unwrap();
    let late: Exchange = serde_json::from_value(proof["cache-late"].clone()).unwrap();
    let (req, expected) = (early.step.request, early.response);
    let mut actual = expected.clone();
    let metrics = &mut actual["body"]["json"];
    metrics["env_cache_size"] = late.response["body"]["json"]["env_cache_size"].clone();
    metrics["env_memory_pressure"] =
        proof["a"]["response"]["body"]["json"]["env_memory_pressure"].clone();
    assert_ne!(expected, actual);
    align_runtime_samples(&req, &expected, &mut actual, true);
    assert_eq!(expected, actual);

    actual["body"]["json"]["env_cache_size"] = json!(2);
    align_runtime_samples(&req, &expected, &mut actual, true);
    assert_ne!(expected, actual);
    actual = expected.clone();
    actual["body"]["json"]["heap_max_bytes"] = json!(0);
    align_runtime_samples(&req, &expected, &mut actual, true);
    assert_ne!(expected, actual);
}

fn align_retired_streams(method: &str, path: &str, expected: &Value, actual: &mut Value) {
    let pointer = match (method, path) {
        ("POST", "/v1/clients") => "/body/json/status",
        ("GET", "/healthz" | "/readyz" | "/v1/admin/status" | "/metrics") => "/body/json",
        _ => return,
    };
    let (Some(want), Some(got)) = (expected.pointer(pointer), actual.pointer_mut(pointer)) else {
        return;
    };
    let metric = path == "/metrics";
    let (sse, lease) = if metric {
        ("gateway_sse_clients", "gateway_client_leases")
    } else {
        ("sse_clients", "client_leases")
    };
    let count = |reply: &Value| {
        let leases = reply[lease].as_u64()?;
        let streams = reply[sse].as_u64()?;
        if streams > 1 || (!metric && reply["clients"].as_u64()? != leases.checked_add(streams)?) {
            return None;
        }
        Some(leases)
    };
    if let Some(leases) = count(want)
        && count(got) == Some(leases)
    {
        got[sse] = want[sse].clone();
        if !metric {
            got["clients"] = want["clients"].clone();
        }
    }
}

#[cfg(test)]
#[test]
fn retired_stream_comparison_keeps_lease_and_total_checks() {
    let expected = json!({"body":{"json":{"status":{
        "client_leases":1,"clients":2,"sse_clients":1,"running_turns":0
    }}}});
    let mut actual = json!({"body":{"json":{"status":{
        "client_leases":1,"clients":1,"sse_clients":0,"running_turns":0
    }}}});
    let reply_without_stream = actual.clone();
    align_retired_streams("POST", "/v1/clients", &expected, &mut actual);
    assert_eq!(expected, actual);

    let mut bad_total = reply_without_stream.clone();
    bad_total["body"]["json"]["status"]["clients"] = json!(2);
    align_retired_streams("POST", "/v1/clients", &expected, &mut bad_total);
    assert_ne!(expected, bad_total);

    let mut lost_lease = reply_without_stream.clone();
    lost_lease["body"]["json"]["status"]["client_leases"] = json!(0);
    lost_lease["body"]["json"]["status"]["clients"] = json!(0);
    align_retired_streams("POST", "/v1/clients", &expected, &mut lost_lease);
    assert_ne!(expected, lost_lease);

    let mut extra_stream = reply_without_stream;
    extra_stream["body"]["json"]["status"]["sse_clients"] = json!(2);
    extra_stream["body"]["json"]["status"]["clients"] = json!(3);
    align_retired_streams("POST", "/v1/clients", &expected, &mut extra_stream);
    assert_ne!(expected, extra_stream);
}

/// Replay one fixture. `w` gets one line per exchange; transport failures are diffs.
pub fn replay(file: &Path, options: &Options<'_>, w: impl io::Write) -> Result<Summary> {
    replay_using(file, options, w, None)
}

/// Replay an edition-specific set. Other replies use the pinned recording.
pub fn replay_micro(
    file: &Path,
    options: &Options<'_>,
    w: impl io::Write,
    micro: &Micro,
) -> Result<Summary> {
    replay_using(file, options, w, Some(micro))
}

fn replay_using(
    file: &Path,
    options: &Options<'_>,
    mut w: impl io::Write,
    micro: Option<&Micro>,
) -> Result<Summary> {
    let mut fixture = load(file)?;
    let absent = match micro {
        Some(micro) => micro.apply(file, &mut fixture)?,
        None => Default::default(),
    };
    let mut summary = Summary::default();
    // Optional record of the normalized replies, for edition expectations.
    let mut observed = match std::env::var_os("VIS_GOLDEN_ACTUAL") {
        Some(path) => Some(
            fs::OpenOptions::new()
                .create(true)
                .append(true)
                .open(path)?,
        ),
        None => None,
    };
    let name = file
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or_default()
        .to_owned();
    let mut run = Run::new(options)?;
    let mut revisions = BTreeMap::new();
    let mut closed_stream = false;
    let mut completed_turn = false;
    for (position, exchange) in fixture.exchanges.into_iter().enumerate() {
        let req = run.render(&exchange.step.request)?;
        let method = &req.method;
        let path = &exchange.step.request.path;
        // Observe the request before the response, in the same order as during record.
        let _ = run.sample(&req)?;
        match run.send(&req) {
            Ok(mut actual) => {
                let binding = run.capture(&exchange.step, &actual);
                let selected = exchange.step.select_response(&mut actual);
                run.normalize.reply(&mut actual);
                align_settings_revision(
                    method,
                    &req.path,
                    &exchange.response,
                    &mut actual,
                    &mut revisions,
                );
                align_speech_idle_default(&exchange.response, &mut actual);
                align_interface_topology(&req, &exchange.response, &mut actual);
                align_live_snapshot(&req, &exchange.response, &mut actual);
                align_cancel_snapshot(&req, &exchange.response, &mut actual);
                if closed_stream {
                    align_retired_streams(method, &req.path, &exchange.response, &mut actual);
                }
                align_runtime_samples(&req, &exchange.response, &mut actual, completed_turn);
                if let Some(out) = observed.as_mut() {
                    let row = json!({"set": name, "position": position + 1, "method": method,
                        "path": path, "response": actual});
                    io::Write::write_all(out, format!("{row}\n").as_bytes())?;
                }
                if req.path == "/v1/events" && req.sse_match.contains_key("turn_id") {
                    completed_turn |= [&exchange.response, &actual]
                        .iter()
                        .all(|reply| reply["body"]["stop_event"] == "turn.completed");
                }
                // The replay reads to the stop frame and does not keep the connection open.
                if req.path == "/v1/events" && !req.sse_until.is_empty() {
                    let ready = "/body/sse/0/data/json/type";
                    closed_stream |= [&exchange.response, &actual].iter().all(|reply| {
                        reply.pointer(ready).and_then(Value::as_str) == Some("subscription.ready")
                    });
                }
                if actual["status"] == 501 {
                    summary.unimplemented += 1;
                    writeln!(w, "unimplemented {method} {path}")?;
                } else if let Err(error) = selected {
                    summary.diff += 1;
                    let diff = json!({"path":"/body/json/groups", "expected":exchange.step.settings_group, "actual":error.to_string()});
                    writeln!(w, "diff {method} {path} {diff}")?;
                } else if let Some(diff) =
                    first_diff(String::new(), Some(&exchange.response), Some(&actual))
                {
                    summary.diff += 1;
                    let diff = json!({"path":diff.path,"expected":compact(diff.expected),"actual":compact(diff.actual)});
                    writeln!(w, "diff {method} {path} {diff}")?;
                } else if let Err(error) = binding.as_ref().map_err(|e| e.to_string())
                    // A micro refusal has no ID to capture; later requests keep the placeholder.
                    && !absent.contains(&position)
                {
                    summary.diff += 1;
                    let diff =
                        json!({"path":"/capture", "expected":"response binding", "actual":error});
                    writeln!(w, "diff {method} {path} {diff}")?;
                } else if absent.contains(&position) {
                    summary.absent_backend += 1;
                    writeln!(w, "absent-backend {method} {path}")?;
                } else {
                    summary.matched += 1;
                    writeln!(w, "match {method} {path}")?;
                }
            }
            Err(error) => {
                summary.diff += 1;
                let diff = json!({"path":"/transport", "expected":exchange.response["status"], "actual":error.to_string()});
                writeln!(w, "diff {method} {path} {diff}")?;
            }
        }
    }
    Ok(summary)
}

fn load(file: &Path) -> Result<Fixture> {
    let fixture: Fixture = serde_json::from_slice(&fs::read(file)?)?;
    if fixture.format != 1 || fixture.exchanges.is_empty() {
        return Err("unsupported or empty golden fixture".into());
    }
    Ok(fixture)
}

fn is_false(value: &bool) -> bool {
    !*value
}

/// Return whether the fixture expects a token-gated daemon.
pub fn requires_token(file: &Path) -> Result<bool> {
    Ok(load(file)?.require_token)
}

pub fn fixture_path(dir: &Path, name: &str) -> Result<PathBuf> {
    if name.is_empty()
        || !name
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
    {
        return Err("invalid golden fixture name".into());
    }
    let path = dir.join(format!("{name}.json"));
    if !path.is_file() {
        return Err(format!("golden fixture not found: {name}").into());
    }
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn observation_keeps_the_exact_named_settings_group() {
        let step: Step = serde_json::from_value(json!({
            "request": {"method": "GET", "path": "/v1/settings"},
            "settings_group": "extension:test"
        }))
        .unwrap();
        let group = json!({"id":"extension:test", "extension":{"access_review":{"count":2}}});
        let mut reply = json!({"status":200,"body":{"json":{
            "groups":[{"id":"general"}, group.clone()],"revision":"r"
        }}});
        step.select_response(&mut reply).unwrap();
        assert_eq!(
            reply,
            json!({"status":200,"body":{"json":{"groups":[group.clone()],"revision":"r"}}})
        );
        *reply.pointer_mut("/body/json/groups").unwrap() = json!([group.clone(), group]);
        assert!(step.select_response(&mut reply).is_err());
        *reply.pointer_mut("/body/json/groups").unwrap() = json!([{"id":"general"}]);
        assert!(step.select_response(&mut reply).is_err());
    }

    #[test]
    fn capabilities_allow_host_topology_but_keep_the_address_contract() {
        let req = Request {
            method: "GET".into(),
            path: "/v1/capabilities".into(),
            ..Request::default()
        };
        let reply = |addresses: &[&str]| json!({"body":{"json":{"addresses":addresses}}});
        let first = "http://<interface-address-1>:<port-1>";
        let second = "http://<interface-address-2>:<port-1>";
        let third = "http://<interface-address-3>:<port-1>";
        let expected = reply(&[first, second]);
        for (addresses, matches) in [
            (&[first, second, third][..], true),
            (&[first][..], true),
            (&[][..], false),
            (&[first, first][..], false),
            (&[second, first, third][..], false),
            (&[first, "http://127.0.0.1:<port-1>"][..], false),
            (&[first, "http://phone.example:<port-1>"][..], false),
            (
                &[first, "https://<interface-address-2>:<port-1>"][..],
                false,
            ),
            (&[first, "http://<interface-address-2>:<port-2>"][..], false),
            (&[first, "http://<interface-address-2>:7890"][..], false),
            (
                &[first, "http://<interface-address-2>:<port-1>/v1"][..],
                false,
            ),
        ] {
            let mut actual = reply(addresses);
            align_interface_topology(&req, &expected, &mut actual);
            assert_eq!(expected == actual, matches, "{addresses:?}");
        }
        let mut other = req;
        other.path = "/v1/settings".into();
        let mut actual = reply(&[first, second, third]);
        align_interface_topology(&other, &expected, &mut actual);
        assert_ne!(expected, actual);
    }

    #[test]
    fn settings_revision_is_opaque_but_does_not_hide_changes() {
        let reply = |ch: &str| json!({"status":200,"body":{"json":{"revision":ch.repeat(64)}}});
        let mut seen = BTreeMap::new();
        let a = reply("a");
        let b = reply("b");
        for (method, path, expected, actual, known) in [
            ("GET", "/v1/settings", &a, reply("c"), true),
            ("GET", "/v1/settings", &a, reply("c"), true),
            ("GET", "/v1/settings", &a, reply("d"), false),
            ("PATCH", "/v1/settings", &b, reply("c"), false),
            ("PATCH", "/v1/settings", &b, reply("d"), true),
            ("GET", "/v1/settings", &b, reply("d"), true),
            ("POST", "/v1/settings", &b, reply("d"), false),
            ("GET", "/v1/sessions", &a, reply("c"), false),
            ("GET", "/v1/settings", &a, reply("X"), false),
        ] {
            let mut actual = actual;
            align_settings_revision(method, path, expected, &mut actual, &mut seen);
            assert_eq!(expected == &actual, known);
        }
    }

    #[test]
    fn replay_keeps_fractional_costs_after_fixture_serialization() {
        let wire: Value = serde_json::from_str("{\"cost\":1.5000000000000001e-4}").unwrap();
        let saved: Value = serde_json::from_slice(&serde_json::to_vec(&wire).unwrap()).unwrap();
        assert!(first_diff(String::new(), Some(&saved), Some(&wire)).is_none());
        let expanded: Value = serde_json::from_str("{\"cost\":0.00015000000000000001}").unwrap();
        assert!(first_diff(String::new(), Some(&expanded), Some(&wire)).is_none());
        assert!(first_diff(String::new(), Some(&json!({"cost": 0.00015})), Some(&wire)).is_some());
        assert_ne!(decimal("9007199254740992"), decimal("9007199254740993"));
    }

    #[test]
    fn diff_reports_first_pointer_and_distinguishes_null_from_absent() {
        let expected = json!({"a/b": [1, null], "z": true});
        let actual = json!({"a/b": [1], "z": false});
        let diff = first_diff(String::new(), Some(&expected), Some(&actual)).unwrap();
        assert_eq!(diff.path, "/a~1b/1");
        assert_eq!(diff.expected, Some(&Value::Null));
        assert_eq!(diff.actual, None);
    }
}
