//! Lease-owned and extension-owned signals. A full queue drops the next signal, not the oldest signal.
mod extension;
pub use extension::ExtensionSignalOwner;

use super::{ByteStream, no_caller, raw_query};
use crate::{ApiError, Gateway, Params, Request, Response, services::ApiFuture};
use futures_core::Stream;
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    pin::Pin,
    rc::{Rc, Weak},
    sync::{
        Weak as SharedWeak,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll, Waker},
};

const IDLE_MS: u64 = 120_000;
const BACKLOG: usize = 1000;
const MAX_TOPIC: usize = 200;
const MAX_DATA: usize = 65_536;

type Waiter = RefCell<Option<Waker>>;

#[derive(Debug)]
enum Owner {
    Lease(String),
    Extension {
        name: String,
        peer: String,
        call: Option<String>,
        closed: Option<SharedWeak<AtomicBool>>,
    },
}

impl Owner {
    fn lease(&self, id: &str) -> bool {
        matches!(self, Self::Lease(lease) if lease == id)
    }

    fn closed(&self) -> bool {
        match self {
            Self::Extension { closed, .. } => stopped(closed.as_ref()),
            _ => false,
        }
    }
}

fn stopped(flag: Option<&SharedWeak<AtomicBool>>) -> bool {
    flag.is_some_and(|flag| {
        flag.upgrade()
            .is_none_or(|flag| flag.load(Ordering::Acquire))
    })
}

#[derive(Debug)]
struct Row {
    owner: Owner,
    topic: String,
    scope: Option<String>,
    session: Option<String>,
    seen: Option<u64>,
    queue: VecDeque<Rc<Value>>,
    dropped: usize,
    waiters: Vec<Weak<Waiter>>,
}

impl Drop for Row {
    fn drop(&mut self) {
        self.wake();
    }
}
impl Row {
    fn wake(&self) {
        for waiter in self.waiters.iter().filter_map(Weak::upgrade) {
            if let Some(task) = waiter.borrow_mut().take() {
                task.wake();
            }
        }
    }
    fn deliver(&mut self, signal: Rc<Value>) {
        if self.queue.len() < BACKLOG {
            self.queue.push_back(signal);
        } else {
            self.dropped = self.dropped.saturating_add(1);
        }
        self.wake();
    }
    fn read(&mut self, one: bool) -> Value {
        if one {
            return json!({"signal": self.queue.pop_front().map(Rc::unwrap_or_clone)});
        }
        let events: Vec<_> = self.queue.drain(..).map(Rc::unwrap_or_clone).collect();
        json!({"events": events, "dropped": std::mem::take(&mut self.dropped)})
    }
}

#[derive(Debug, Default)]
pub(crate) struct Subscriptions(Rc<RefCell<BTreeMap<String, Row>>>);
impl Subscriptions {
    pub(crate) fn release(&self, ids: &[String]) {
        self.0
            .borrow_mut()
            .retain(|_, row| !matches!(&row.owner, Owner::Lease(lease) if ids.contains(lease)));
    }
    fn sweep(&self, now: u64) {
        self.0.borrow_mut().retain(|_, row| {
            !row.owner.closed()
                && row
                    .seen
                    .is_none_or(|seen| now.saturating_sub(seen) < IDLE_MS)
        });
    }
    async fn read(
        &self,
        g: &Gateway,
        id: &str,
        owned: &dyn Fn(&Row) -> bool,
        ms: u64,
        one: bool,
    ) -> Result<Value, ApiError> {
        let clock = &g.ports().clock;
        let mut sleep = clock.sleep(ms);
        let waiter = Rc::new(Waiter::default());
        let mut first = true;
        poll_fn(|cx| {
            let mut rows = self.0.borrow_mut();
            let Some(row) = rows.get_mut(id).filter(|r| owned(r)) else {
                return Poll::Ready(Err(missing()));
            };
            if row.seen.is_some() {
                row.seen = Some(clock.monotonic_ms());
            }
            if !row.queue.is_empty() || ms == 0 || sleep.as_mut().poll(cx).is_ready() {
                return Poll::Ready(Ok(row.read(one)));
            }
            *waiter.borrow_mut() = Some(cx.waker().clone());
            if std::mem::take(&mut first) {
                row.waiters.retain(|w| w.strong_count() > 0);
                row.waiters.push(Rc::downgrade(&waiter));
            }
            Poll::Pending
        })
        .await
    }
}

impl Gateway {
    /// Publish an automation signal from the host, not from an SDK caller.
    pub fn publish_automation_signal(&self, topic: &str, data: Value) {
        if !topic.starts_with("vis.automation.") || !valid_topic(topic, false) {
            return;
        }
        self.subscriptions.sweep(self.ports().clock.monotonic_ms());
        let signal = Rc::new(json!({
            "topic": topic, "data": data, "scope": "global",
            "published_at_ms": self.ports().clock.wall_ms(),
        }));
        for row in self.subscriptions.0.borrow_mut().values_mut() {
            if row.scope.as_deref() != Some("session") && matches(&row.topic, topic) {
                row.deliver(signal.clone());
            }
        }
    }
}

fn public(status: u16, kind: &'static str, text: &str) -> ApiError {
    ApiError::new(status, kind, text).public(text)
}
fn missing() -> ApiError {
    public(
        404,
        "subscription-not-found",
        "No such subscription for this caller.",
    )
}
fn invalid() -> ApiError {
    public(400, "invalid-request", "Check the SDK request arguments.")
}
fn refused() -> ApiError {
    ApiError::new(400, "invalid-request", "SDK request refused")
}
fn lease<'a>(g: &Gateway, r: &'a Request) -> Result<&'a str, ApiError> {
    r.headers
        .get("x-vis-client-id")
        .filter(|_| g.has_named_lease(r))
        .ok_or_else(no_caller)
}
fn object<'a>(v: &'a Value, keys: &[&str]) -> Result<&'a serde_json::Map<String, Value>, ApiError> {
    v.as_object()
        .filter(|row| row.keys().all(|k| keys.contains(&k.as_str())))
        .ok_or_else(invalid)
}
fn length(s: &str, max: usize) -> bool {
    !s.is_empty() && s.chars().count() <= max
}
fn optional<'a>(
    obj: &'a serde_json::Map<String, Value>,
    key: &str,
    max: usize,
) -> Result<Option<&'a str>, ApiError> {
    obj.get(key)
        .map(|v| v.as_str().filter(|s| length(s, max)).ok_or_else(invalid))
        .transpose()
}

fn word(s: &str) -> bool {
    let mut b = s.bytes();
    b.next()
        .is_some_and(|c| c.is_ascii_lowercase() || c.is_ascii_digit())
        && b.all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || matches!(c, b'_' | b'-'))
}
fn valid_topic(s: &str, pattern: bool) -> bool {
    if s.len() > MAX_TOPIC {
        return false;
    }
    let mut words = s.split('.').peekable();
    while let Some(w) = words.next() {
        if !(word(w) || (pattern && (w == "*" || (w == "#" && words.peek().is_none())))) {
            return false;
        }
    }
    true
}
fn matches(pattern: &str, topic: &str) -> bool {
    let mut pattern = pattern.split('.').peekable();
    let mut topic = topic.split('.').peekable();
    if (pattern.peek() == Some(&"vis")) != (topic.peek() == Some(&"vis")) {
        return false;
    }
    loop {
        match (pattern.next(), topic.next()) {
            (Some("#"), _) | (None, None) => return true,
            (Some(p), Some(t)) if p == "*" || p == t => (),
            _ => return false,
        }
    }
}

async fn session(g: &Gateway, raw: Option<&str>) -> Result<Option<String>, ApiError> {
    let Some(raw) = raw else {
        return Ok(None);
    };
    let s = crate::routes::sessions::lookup(g, raw)
        .await?
        .ok_or_else(|| public(404, "session-not-found", "No such session."))?;
    Ok(Some(s.session.id))
}

pub(super) async fn stream(
    g: &Gateway,
    request: &Request,
    topic: String,
) -> Result<ByteStream, ApiError> {
    let owner = lease(g, request)?;
    if !valid_topic(&topic, true) {
        return Err(invalid());
    }
    let scope = raw_query(request, "scope");
    if scope
        .as_deref()
        .is_some_and(|s| !matches!(s, "global" | "session"))
    {
        return Err(invalid());
    }
    let session = session(g, raw_query(request, "session").as_deref()).await?;
    if session.is_none() && scope.as_deref() == Some("session") {
        return Err(invalid());
    }
    lease(g, request)?;
    let id = g.ports().random.uuid().ok_or_else(|| {
        ApiError::new(500, "internal-error", "Cannot allocate a subscription id.")
    })?;
    let rows = g.subscriptions.0.clone();
    let waiter = Rc::new(Waiter::default());
    rows.borrow_mut().insert(
        id.clone(),
        Row {
            owner: Owner::Lease(owner.into()),
            topic,
            scope,
            session,
            seen: None,
            queue: VecDeque::new(),
            dropped: 0,
            waiters: vec![Rc::downgrade(&waiter)],
        },
    );
    Ok(Box::pin(TopicStream { rows, id, waiter }))
}

struct TopicStream {
    rows: Rc<RefCell<BTreeMap<String, Row>>>,
    id: String,
    waiter: Rc<Waiter>,
}

impl Drop for TopicStream {
    fn drop(&mut self) {
        self.rows.borrow_mut().remove(&self.id);
    }
}

impl Stream for TopicStream {
    type Item = Vec<u8>;

    fn poll_next(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        let mut rows = self.rows.borrow_mut();
        let Some(row) = rows.get_mut(&self.id) else {
            return Poll::Ready(None);
        };
        if row.dropped != 0 {
            rows.remove(&self.id);
            return Poll::Ready(None);
        }
        if let Some(signal) = row.queue.pop_front() {
            let frame = vis_codec::sse::encode_signal_frame(&signal.to_string()).ok();
            return Poll::Ready(frame);
        }
        *self.waiter.borrow_mut() = Some(cx.waker().clone());
        Poll::Pending
    }
}

pub(super) async fn call(
    g: &Gateway,
    request: &Request,
    params: Params<'_>,
) -> Result<Response, ApiError> {
    let lease = lease(g, request)?;
    let now = g.ports().clock.monotonic_ms();
    g.subscriptions.sweep(now);
    if let Some(id) = params.get("subscription-id") {
        if request.method == "DELETE" {
            let mut rows = g.subscriptions.0.borrow_mut();
            if !rows.get(id).is_some_and(|row| row.owner.lease(lease)) {
                return Err(missing());
            }
            rows.remove(id);
            return Ok(Response::json(200, &json!({})));
        }
        if !g
            .subscriptions
            .0
            .borrow()
            .get(id)
            .is_some_and(|row| row.owner.lease(lease))
        {
            return Err(missing());
        }
        let ms = request
            .query_raw("wait_ms")
            .map(|raw| {
                raw.parse::<i64>()
                    .ok()
                    .filter(|&n| n >= 0)
                    .ok_or_else(invalid)
            })
            .transpose()?
            .unwrap_or(0)
            .min(30_000);
        let page = g
            .subscriptions
            .read(g, id, &|row| row.owner.lease(lease), ms as u64, false)
            .await?;
        return Ok(Response::json(200, &page));
    }
    let subscribe = request.path == "/v1/events/subscriptions";
    let body = request.body_json().await?;
    let keys: &[&str] = if subscribe {
        &["topic", "scope", "session_id"]
    } else {
        &["topic", "scope", "session", "data"]
    };
    let obj = object(&body, keys)?;
    if subscribe && !obj.contains_key("topic") {
        return Err(public(
            400,
            "invalid-request",
            "/ - missing required property \"topic\" (required)",
        ));
    }
    let topic = obj
        .get("topic")
        .and_then(Value::as_str)
        .filter(|s| valid_topic(s, subscribe))
        .ok_or_else(invalid)?;
    let scope = obj
        .get("scope")
        .map(|v| {
            v.as_str()
                .filter(|s| matches!(*s, "session" | "global"))
                .ok_or_else(invalid)
        })
        .transpose()?;
    if !subscribe && scope.is_none() {
        return Err(invalid());
    }
    if !subscribe && topic.split('.').next() == Some("vis") {
        return Err(public(
            403,
            "permission-denied",
            "The SDK caller does not have permission for this operation.",
        ));
    }
    let raw = optional(
        obj,
        if subscribe { "session_id" } else { "session" },
        usize::MAX,
    )?;
    let session = session(g, raw).await?;
    if session.is_none() && scope == Some("session") {
        return Err(refused());
    }
    if !g.has_named_lease(request) {
        return Err(no_caller());
    }
    if subscribe {
        let id = g.ports().random.uuid().ok_or_else(|| {
            ApiError::new(500, "internal-error", "Cannot allocate a subscription id.")
        })?;
        g.subscriptions.0.borrow_mut().insert(
            id.clone(),
            Row {
                owner: Owner::Lease(lease.into()),
                topic: topic.into(),
                scope: scope.map(Into::into),
                session,
                seen: Some(now),
                queue: VecDeque::new(),
                dropped: 0,
                waiters: Vec::new(),
            },
        );
        return Ok(Response::json(201, &json!({"subscription_id":id})));
    }
    let data = &body["data"];
    if vis_codec::wire::canonical_json_str(data).len() > MAX_DATA {
        return Err(refused());
    }
    let signal = Rc::new(
        json!({"topic":topic,"data":data,"scope":scope,"published_at_ms":g.ports().clock.wall_ms()}),
    );
    let mut delivered = 0;
    for row in g.subscriptions.0.borrow_mut().values_mut() {
        if row.owner.lease(lease)
            && row.scope.as_deref().is_none_or(|s| Some(s) == scope)
            && (scope != Some("session") || row.session == session)
            && matches(&row.topic, topic)
        {
            row.deliver(signal.clone());
            delivered += 1;
        }
    }
    Ok(Response::json(200, &json!({"delivered":delivered})))
}

pub(super) fn notify<'a>(g: &'a Gateway, r: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = lease(g, r)?;
        let body = r.body_json().await?;
        let obj = object(
            &body,
            &[
                "text",
                "level",
                "scope",
                "session",
                "notice_id",
                "title",
                "duration_ms",
            ],
        )?;
        let text = optional(obj, "text", usize::MAX)?.ok_or_else(invalid)?;
        let level = body["level"]
            .as_str()
            .filter(|s| matches!(*s, "info" | "success" | "warn" | "error"))
            .ok_or_else(invalid)?;
        let scope = optional(obj, "scope", usize::MAX)?
            .map(|s| match s {
                "global" | "session" => Ok(s),
                _ => Err(invalid()),
            })
            .transpose()?;
        let raw = optional(obj, "session", usize::MAX)?;
        let session = session(g, raw).await?;
        let owner = g
            .leases
            .borrow()
            .owner(id, g.ports().clock.monotonic_ms())
            .unwrap_or_default();
        publish_notice(g, &owner, session.as_deref(), scope, level, text, obj).await?;
        Ok(Response::json(200, &json!({})))
    })
}

impl Gateway {
    /// Publish a notice for an installed extension with the host's session binding.
    pub async fn extension_notice(
        &self,
        owner: &str,
        session: Option<&str>,
        body: Value,
    ) -> Result<Value, ApiError> {
        let obj = body.as_object().ok_or_else(invalid)?;
        let text = body["text"].as_str().ok_or_else(invalid)?;
        let level = body["level"]
            .as_str()
            .filter(|level| matches!(*level, "success" | "warn" | "error"))
            .unwrap_or("info");
        let scope = body["scope"].as_str().filter(|s| !s.is_empty());
        if !matches!(scope, None | Some("global" | "session")) {
            return Err(invalid());
        }
        publish_notice(self, owner, session, scope, level, text, obj).await?;
        Ok(Value::Null)
    }
}

async fn publish_notice(
    g: &Gateway,
    owner: &str,
    session: Option<&str>,
    scope: Option<&str>,
    level: &str,
    text: &str,
    obj: &serde_json::Map<String, Value>,
) -> Result<(), ApiError> {
    let scope = scope.unwrap_or(if session.is_some() {
        "session"
    } else {
        "global"
    });
    if scope == "session" && session.is_none() {
        return Err(refused());
    }
    let title = optional(obj, "title", 120)?
        .map(str::trim)
        .filter(|s| !s.is_empty());
    let notice = optional(obj, "notice_id", 128)?;
    let duration = obj
        .get("duration_ms")
        .map(|v| {
            v.as_u64()
                .filter(|n| (1000..=60_000).contains(n))
                .ok_or_else(invalid)
        })
        .transpose()?;
    if !text.trim().is_empty() {
        let notice = notice
            .map(str::to_owned)
            .or_else(|| g.ports().random.uuid())
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot allocate a notice id."))?;
        let mut fields = vis_events::Fields::from_iter([
            ("text".into(), json!(text)),
            ("level".into(), json!(level)),
            ("scope".into(), json!(scope)),
            ("notice_id".into(), json!(notice)),
            ("extension".into(), json!(owner)),
        ]);
        if let Some(title) = title {
            fields.insert("title".into(), json!(title));
        }
        if let Some(duration) = duration {
            fields.insert("duration_ms".into(), json!(duration));
        }
        let stamp = g.ports().clock.wall_ms();
        let events = &g.services().events;
        if scope == "session" {
            let session = session.ok_or_else(refused)?;
            if let Some(fields) = g.events().hold_notice(session, fields) {
                events
                    .publish_view(
                        Some(session),
                        vis_events::Kind::Notification,
                        stamp,
                        fields,
                        false,
                    )
                    .await?;
            }
        } else {
            for sid in g.events().tracked_sessions() {
                events
                    .publish_view(
                        Some(&sid),
                        vis_events::Kind::Notification,
                        stamp,
                        fields.clone(),
                        false,
                    )
                    .await?;
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn contract_patterns() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/bus-patterns.json"
        ))
        .unwrap();
        for case in fixture["cases"].as_array().unwrap() {
            let pat = case["pattern"].as_str().unwrap();
            let topic = case["topic"].as_str().unwrap();
            assert!(valid_topic(pat, true), "{pat}");
            assert!(valid_topic(topic, false), "{topic}");
            assert_eq!(
                matches(pat, topic),
                case["matches"].as_bool().unwrap(),
                "{pat} {topic}"
            );
        }
    }
}
