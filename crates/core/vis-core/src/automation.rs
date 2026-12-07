//! Automation records and scheduling shared by native and browser hosts.
mod activation;
mod delivery;
mod driver;
pub use activation::{AutomationActivation, AutomationRunner};
pub(crate) use delivery::changed;
pub use delivery::{AutomationIo, Delivery, deliver_due, terminal as deliver_terminal};
pub mod schedule;
pub mod webhook;
pub use driver::{Scheduler, SchedulerPass};

use crate::ApiError;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

#[derive(Clone, Default, PartialEq, Deserialize, Serialize)]
pub struct Automation {
    pub id: String,
    pub name: String,
    pub enabled: bool,
    pub definition: Value,
    pub webhook_secret: Option<String>,
    pub callback_secret: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
    pub owner: Option<Owner>,
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub struct Owner {
    pub extension: String,
    pub key: String,
    pub root: String,
}

#[derive(Clone, Default, PartialEq, Deserialize, Serialize)]
pub struct Run {
    pub id: String,
    pub automation_id: String,
    pub automation_name: Option<String>,
    pub trigger_kind: String,
    pub trigger_key: String,
    pub status: String,
    pub reason: Option<String>,
    pub request: Option<String>,
    pub scheduled_at: Option<i64>,
    pub created_at: i64,
    pub started_at: Option<i64>,
    pub finished_at: Option<i64>,
    pub session_id: Option<String>,
    pub turn_id: Option<String>,
    pub answer: Option<String>,
    pub error: Option<String>,
    pub is_silent: bool,
}

#[derive(Clone, Debug, Default)]
pub struct RunFilter {
    pub automation_id: Option<String>,
    pub status: Option<String>,
    pub session_id: Option<String>,
    pub limit: Option<i64>,
}

impl Automation {
    pub fn triggers(&self) -> &[Value] {
        self.definition["triggers"]
            .as_array()
            .map(Vec::as_slice)
            .unwrap_or_default()
    }
    pub fn webhook(&self) -> Option<&Value> {
        self.triggers().iter().find(|t| t["kind"] == "webhook")
    }
    pub fn prompt(&self) -> Option<String> {
        self.definition["prompt"].as_str().map(str::to_owned)
    }
    pub fn wire(&self, now: i64, run: Option<&Run>) -> Value {
        let mut wire = self.definition.clone();
        wire["id"] = json!(self.id);
        wire["owner"] = json!(self.owner);
        wire["created_at"] = json!(self.created_at);
        wire["updated_at"] = json!(self.updated_at);
        wire["next_run_at"] = json!(
            self.enabled
                .then(|| self
                    .triggers()
                    .iter()
                    .filter_map(|t| schedule::next_fire(t, self.created_at, now).ok().flatten())
                    .min())
                .flatten()
        );
        wire["webhook"] = json!(
            self.webhook()
                .map(|_| json!({"path":format!("/v1/hooks/{}",self.id)}))
        );
        wire["secrets"] = json!({"webhook":self.webhook_secret.is_some(),"callback":self.callback_secret.is_some()});
        wire["last_run"] = json!(run.map(Run::wire));
        wire
    }
}

impl Run {
    pub fn wire(&self) -> Value {
        json!({ "id":self.id,"automation_id":self.automation_id,"automation_name":self.automation_name.as_deref().unwrap_or("Automation"),
            "trigger": self.trigger_kind, "status":self.status,"reason":self.reason,"scheduled_at":self.scheduled_at,
            "created_at":self.created_at,"started_at":self.started_at,"finished_at":self.finished_at,
            "session_id":self.session_id,"turn_id":self.turn_id,"answer":self.answer,"error":self.error,"is_silent":self.is_silent })
    }
}

pub(crate) fn invalid(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-automation", message)
}

pub(crate) fn not_found(what: &str) -> ApiError {
    ApiError::new(404, "not-found", format!("{what} not found"))
}

fn at(path: &str, message: impl std::fmt::Display) -> ApiError {
    let where_ = if path.is_empty() {
        String::new()
    } else {
        format!(" at {path}")
    };
    invalid(format!("Automation is not valid{where_}: {message}"))
}

fn shape(v: &Value, path: &str, required: &[&str], extra: &[&str]) -> Result<(), ApiError> {
    let m = v.as_object().ok_or_else(|| at(path, "object expected"))?;
    for key in required {
        if !m.contains_key(*key) {
            return Err(at(path, format!("required property '{key}' not found")));
        }
    }
    for key in m.keys() {
        if !required.contains(&key.as_str()) && !extra.contains(&key.as_str()) {
            return Err(at(&format!("{path}/{key}"), "property is not allowed"));
        }
    }
    Ok(())
}

fn text(v: &Value, path: &str, max: usize) -> Result<(), ApiError> {
    if v.as_str()
        .is_some_and(|s| (1..=max).contains(&s.chars().count()))
    {
        Ok(())
    } else {
        Err(at(
            path,
            format!("expected a string of 1 to {max} characters"),
        ))
    }
}

fn array(v: &Value, path: &str, min: usize, max: usize) -> Result<(), ApiError> {
    if v.as_array().is_some_and(|a| (min..=max).contains(&a.len())) {
        Ok(())
    } else {
        Err(at(
            path,
            format!("expected an array of {min} to {max} items"),
        ))
    }
}

const REQUIRED: &[&str] = &["name", "prompt", "triggers", "target"];
const OPTIONAL: &[&str] = &["enabled", "delivery", "model", "deliver_only"];

pub(crate) fn patch_shape(v: &Value) -> Result<(), ApiError> {
    shape(v, "", &[], &[REQUIRED, OPTIONAL].concat())
}

/// Build an owned definition from a reviewed extension declaration.
pub fn owned_definition(declaration: &Value, root: &str, now: i64) -> Result<Value, ApiError> {
    let mode = if declaration["session"] == "persistent" {
        "persistent"
    } else {
        "temporary"
    };
    let mut target = json!({"mode":mode});
    if !root.is_empty() {
        target["root"] = json!(root);
    }
    definition(
        json!({
            "name":declaration["name"],
            "enabled":declaration["enabled"].as_bool().unwrap_or(true),
            "triggers":declaration["triggers"],
            "prompt":declaration["doc"].as_str().unwrap_or_default(),
            "target":target,
            "delivery":{"push":declaration["push"].as_bool().unwrap_or(true),"callback":null},
            "model":null,
            "deliver_only":false
        }),
        now,
    )
}

pub(crate) fn definition(mut v: Value, now: i64) -> Result<Value, ApiError> {
    shape(&v, "", REQUIRED, OPTIONAL)?;
    text(&v["name"], "/name", 512)?;
    let name = v["name"].as_str().unwrap_or_default().trim().to_owned();
    if name.is_empty() {
        return Err(at("/name", "name must not be blank"));
    }
    text(&v["prompt"], "/prompt", 16384)?;
    if v["prompt"].as_str().unwrap_or_default().len() > 16384 {
        return Err(invalid("Prompt is larger than 16384 bytes"));
    }
    for key in ["enabled", "deliver_only"] {
        if v.get(key).is_some_and(|x| !x.is_boolean()) {
            return Err(at(&format!("/{key}"), "boolean expected"));
        }
    }
    let mut webhook = false;
    array(&v["triggers"], "/triggers", 1, 8)?;
    for (i, t) in v["triggers"].as_array().into_iter().flatten().enumerate() {
        let path = format!("/triggers/{i}");
        let sub = |k| format!("{path}/{k}");
        match t["kind"].as_str() {
            Some("cron") => {
                shape(t, &path, &["kind", "expression"], &["timezone"])?;
                text(&t["expression"], &sub("expression"), 128)?;
                if let Some(zone) = t.get("timezone") {
                    text(zone, &sub("timezone"), 64)?;
                }
                if schedule::next_fire(t, now, now).map_err(invalid)?.is_none() {
                    return Err(invalid(format!(
                        "Cron expression never fires: {}",
                        t["expression"].as_str().unwrap_or_default()
                    )));
                }
            }
            Some("every") => {
                shape(t, &path, &["kind", "seconds"], &[])?;
                if !t["seconds"]
                    .as_i64()
                    .is_some_and(|n| (60..=31_536_000).contains(&n))
                {
                    return Err(at(
                        &sub("seconds"),
                        "expected an integer from 60 to 31536000",
                    ));
                }
            }
            Some("once") => {
                shape(t, &path, &["kind", "at"], &[])?;
                if t["at"].as_i64().is_none_or(|x| x < 0) {
                    return Err(at(
                        &sub("at"),
                        "expected an epoch timestamp in milliseconds",
                    ));
                }
            }
            Some("webhook") => {
                shape(t, &path, &["kind", "signature"], &["events", "filters"])?;
                if !matches!(
                    t["signature"].as_str(),
                    Some("github" | "standard" | "generic" | "token")
                ) {
                    return Err(at(
                        &sub("signature"),
                        "use one of github, standard, generic, token",
                    ));
                }
                if let Some(events) = t.get("events") {
                    array(events, &sub("events"), 0, 32)?;
                    for (n, item) in events.as_array().into_iter().flatten().enumerate() {
                        text(item, &format!("{path}/events/{n}"), 128)?;
                    }
                }
                if let Some(filters) = t.get("filters") {
                    array(filters, &sub("filters"), 0, 16)?;
                    for (n, f) in filters.as_array().into_iter().flatten().enumerate() {
                        let path = format!("{path}/filters/{n}");
                        shape(f, &path, &["field"], &["equals", "contains", "in"])?;
                        text(&f["field"], &format!("{path}/field"), 256)?;
                        if f.as_object().is_none_or(|o| o.len() != 2) {
                            return Err(at(&path, "give exactly one of equals, contains or in"));
                        }
                    }
                }
                if webhook {
                    return Err(invalid("An automation can have only one webhook trigger"));
                }
                webhook = true;
            }
            _ => return Err(at(&sub("kind"), "use one of cron, every, once, webhook")),
        }
    }
    let t = &v["target"];
    match t["mode"].as_str() {
        Some("session") => {
            shape(t, "/target", &["mode", "session_id"], &[])?;
            text(&t["session_id"], "/target/session_id", 128)?;
        }
        Some("new") => shape(t, "/target", &["mode"], &["root", "group_id"])?,
        Some("persistent" | "temporary") => shape(t, "/target", &["mode"], &["root"])?,
        _ => {
            return Err(at(
                "/target/mode",
                "use one of session, new, temporary, persistent",
            ));
        }
    }
    for key in ["root", "group_id"] {
        if let Some(x) = t.get(key) {
            text(x, &format!("/target/{key}"), 4096)?;
        }
    }
    if let Some(model) = v.get("model").filter(|x| !x.is_null()) {
        shape(model, "/model", &["model"], &["provider"])?;
        text(&model["model"], "/model/model", 256)?;
        if let Some(provider) = model.get("provider") {
            text(provider, "/model/provider", 128)?;
        }
    }
    let d = &v["delivery"];
    if v.get("delivery").is_some() {
        shape(d, "/delivery", &[], &["push", "callback"])?;
        if d.get("push").is_some_and(|x| !x.is_boolean()) {
            return Err(at("/delivery/push", "boolean expected"));
        }
        if let Some(cb) = d.get("callback").filter(|x| !x.is_null()) {
            shape(cb, "/delivery/callback", &["url"], &["events"])?;
            text(&cb["url"], "/delivery/callback/url", 2048)?;
            let url = cb["url"].as_str().unwrap_or_default();
            let authority = url
                .strip_prefix("https://")
                .or_else(|| url.strip_prefix("http://"))
                .and_then(|s| s.split(['/', '?', '#']).next());
            if url.chars().any(|c| c.is_whitespace() || c.is_control()) {
                return Err(invalid("Callback URL is not valid"));
            }
            if authority.is_none_or(str::is_empty) {
                return Err(invalid("Callback URL needs a host"));
            }
        }
    }
    v["delivery"] = json!({"push":d["push"].as_bool().unwrap_or(true),"callback":d["callback"]});
    v["enabled"] = json!(v["enabled"].as_bool().unwrap_or(true));
    v["deliver_only"] = json!(v["deliver_only"].as_bool().unwrap_or(false));
    v["name"] = json!(name);
    if v.get("model").is_none() {
        v["model"] = Value::Null;
    }
    Ok(v)
}

pub(crate) fn now(g: &crate::Gateway) -> i64 {
    g.ports().clock.wall_ms().min(i64::MAX as u64) as i64
}

pub(crate) fn id(g: &crate::Gateway) -> Result<String, ApiError> {
    g.ports()
        .random
        .uuid()
        .ok_or_else(|| ApiError::new(500, "automation-error", "Cannot allocate an automation ID"))
}

#[derive(Debug, Default)]
pub(crate) struct Rate(std::collections::BTreeMap<String, std::collections::VecDeque<i64>>);
impl Rate {
    pub(crate) fn allow(&mut self, id: &str, now: i64) -> bool {
        let cutoff = now.saturating_sub(60_000);
        self.0.retain(|_, times| {
            times.retain(|at| *at > cutoff);
            !times.is_empty()
        });
        let hits = self.0.entry(id.into()).or_default();
        if hits.len() >= 30 {
            false
        } else {
            hits.push_back(now);
            true
        }
    }
}

pub(crate) async fn claim(
    g: &crate::Gateway,
    row: &Automation,
    kind: &str,
    key: String,
    request: Option<String>,
    at: Option<i64>,
    overlap: bool,
) -> Result<Option<Run>, ApiError> {
    let now = now(g);
    let run = Run {
        id: id(g)?,
        automation_id: row.id.clone(),
        automation_name: Some(row.name.clone()),
        trigger_kind: kind.into(),
        trigger_key: key,
        status: if overlap { "skipped" } else { "queued" }.into(),
        reason: overlap.then(|| "overlap".into()),
        request,
        scheduled_at: at,
        created_at: now,
        finished_at: overlap.then_some(now),
        ..Run::default()
    };
    let run = g.services().store.automation_claim(run).await?;
    if let Some(r) = &run {
        delivery::status(g, r);
        if r.reason.as_deref() == Some("queue_full") {
            delivery::terminal(g, row, r).await?;
        }
    }
    Ok(run)
}

macro_rules! redacted_debug {
    ($kind:ident) => {
        impl std::fmt::Debug for $kind {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                f.debug_struct(stringify!($kind))
                    .field("id", &self.id)
                    .finish_non_exhaustive()
            }
        }
    };
}
redacted_debug!(Automation);
redacted_debug!(Run);
