//! Lease-owned and extension-owned signals. A full queue drops the next signal, not the oldest signal.
mod extension;
pub use extension::ExtensionSignalOwner;

use super::{
    super::common::{Empty, answer},
    ByteStream, no_caller, raw_query,
};
use crate::{
    ApiError, Gateway, Params, Request, Response,
    automation::AutomationSignal,
    services::ApiFuture,
    views::{Sent, strict},
};
use futures_core::Stream;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    pin::Pin,
    sync::{Arc, Weak},
    task::{Context, Poll, Waker},
};
use vis_codec::{lock::Lock, signal::WeakSignal};
use vis_contract::{
    event::{NoticeLevel, Notification, Payload},
    extensions::{BusSignal, EventReceipt},
    sessions::Reach,
};

const BACKLOG: usize = 1000;
const MAX_TOPIC: usize = 200;
const MAX_DATA: usize = 65_536;

type Waiter = Lock<Option<Waker>>;

#[derive(Debug)]
enum Owner {
    Lease(String),
    Extension {
        name: String,
        peer: String,
        call: Option<String>,
        closed: Option<WeakSignal>,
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

fn stopped(closed: Option<&WeakSignal>) -> bool {
    closed.is_some_and(WeakSignal::is_set)
}

#[derive(Debug)]
struct Row {
    owner: Owner,
    topic: String,
    scope: Option<Reach>,
    session: Option<String>,
    queue: VecDeque<Arc<BusSignal>>,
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
            if let Some(task) = waiter.lock().take() {
                task.wake();
            }
        }
    }
    fn deliver(&mut self, signal: Arc<BusSignal>) {
        if self.queue.len() < BACKLOG {
            self.queue.push_back(signal);
        } else {
            self.dropped = self.dropped.saturating_add(1);
        }
        self.wake();
    }
}

#[derive(Debug, Default)]
pub(crate) struct Subscriptions(Arc<Lock<BTreeMap<String, Row>>>);
/// The next signal of a subscription, or null after the wait.
#[derive(Debug, Default, Serialize)]
pub struct Received {
    signal: Option<Arc<BusSignal>>,
}

impl Subscriptions {
    pub(crate) fn release(&self, ids: &[String]) {
        self.0
            .lock()
            .retain(|_, row| !matches!(&row.owner, Owner::Lease(lease) if ids.contains(lease)));
    }
    fn sweep(&self) {
        self.0.lock().retain(|_, row| !row.owner.closed());
    }
    async fn read(
        &self,
        g: &Gateway,
        id: &str,
        owned: &(dyn Fn(&Row) -> bool + Sync),
        ms: u64,
    ) -> Result<Received, ApiError> {
        let clock = &g.ports().clock;
        let mut sleep = clock.sleep(ms);
        let waiter = Arc::new(Waiter::default());
        let mut first = true;
        poll_fn(|cx| {
            let mut rows = self.0.lock();
            let Some(row) = rows.get_mut(id).filter(|r| owned(r)) else {
                return Poll::Ready(Err(missing()));
            };
            if !row.queue.is_empty() || ms == 0 || sleep.as_mut().poll(cx).is_ready() {
                return Poll::Ready(Ok(Received {
                    signal: row.queue.pop_front(),
                }));
            }
            *waiter.lock() = Some(cx.waker().clone());
            if std::mem::take(&mut first) {
                row.waiters.retain(|w| w.strong_count() > 0);
                row.waiters.push(Arc::downgrade(&waiter));
            }
            Poll::Pending
        })
        .await
    }
}

impl Gateway {
    /// The signal that each subscriber gets.
    fn signal(&self, topic: &str, data: Value, scope: Reach) -> Arc<BusSignal> {
        Arc::new(BusSignal {
            topic: topic.into(),
            data: Some(data),
            scope,
            published_at: self.ports().clock.wall_ms(),
        })
    }

    /// Publish an automation signal from the host, not from an SDK caller.
    pub fn publish_automation_signal(&self, signal: &AutomationSignal) {
        self.subscriptions.sweep();
        let topic = &signal.topic();
        let signal = self.signal(topic, json!(signal), Reach::Global);
        for row in self.subscriptions.0.lock().values_mut() {
            if row.scope != Some(Reach::Session) && matches(&row.topic, topic) {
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
    let scope = raw_query(request, "scope")
        .as_deref()
        .map(reach)
        .transpose()?;
    let session = session(g, raw_query(request, "session").as_deref()).await?;
    if session.is_none() && scope == Some(Reach::Session) {
        return Err(invalid());
    }
    lease(g, request)?;
    let id = g.ports().random.uuid().ok_or_else(|| {
        ApiError::new(500, "internal-error", "Cannot allocate a subscription id.")
    })?;
    let rows = g.subscriptions.0.clone();
    let waiter = Arc::new(Waiter::default());
    rows.lock().insert(
        id.clone(),
        Row {
            owner: Owner::Lease(owner.into()),
            topic,
            scope,
            session,
            queue: VecDeque::new(),
            dropped: 0,
            waiters: vec![Arc::downgrade(&waiter)],
        },
    );
    Ok(Box::pin(TopicStream { rows, id, waiter }))
}

struct TopicStream {
    rows: Arc<Lock<BTreeMap<String, Row>>>,
    id: String,
    waiter: Arc<Waiter>,
}

impl Drop for TopicStream {
    fn drop(&mut self) {
        self.rows.lock().remove(&self.id);
    }
}

impl Stream for TopicStream {
    type Item = Vec<u8>;

    fn poll_next(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        let mut rows = self.rows.lock();
        let Some(row) = rows.get_mut(&self.id) else {
            return Poll::Ready(None);
        };
        if row.dropped != 0 {
            rows.remove(&self.id);
            return Poll::Ready(None);
        }
        if let Some(signal) = row.queue.pop_front() {
            let frame = vis_codec::sse::encode_json("signal", None, &signal).ok();
            return Poll::Ready(frame);
        }
        *self.waiter.lock() = Some(cx.waker().clone());
        Poll::Pending
    }
}

/// A signal of an SDK program.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SignalBody {
    topic: String,
    scope: String,
    #[serde(default)]
    session: Sent<String>,
    #[serde(default)]
    data: Value,
}

pub(super) async fn call(g: &Gateway, request: &Request) -> Result<Response, ApiError> {
    let lease = lease(g, request)?;
    g.subscriptions.sweep();
    let SignalBody {
        topic,
        scope,
        session: named,
        data,
    } = strict(request.body_json().await?).map_err(|_| invalid())?;
    let topic = topic.as_str();
    if !valid_topic(topic, false) {
        return Err(invalid());
    }
    let scope = reach(&scope)?;
    if topic.split('.').next() == Some("vis") {
        return Err(public(
            403,
            "permission-denied",
            "The SDK caller does not have permission for this operation.",
        ));
    }
    if !named.is_absent_or_long() {
        return Err(invalid());
    }
    let session = session(g, named.value().map(String::as_str)).await?;
    if session.is_none() && scope == Reach::Session {
        return Err(refused());
    }
    if !g.has_named_lease(request) {
        return Err(no_caller());
    }
    if vis_codec::wire::canonical_json_str(&data).len() > MAX_DATA {
        return Err(refused());
    }
    let signal = g.signal(topic, data, scope);
    let mut delivered = 0;
    for row in g.subscriptions.0.lock().values_mut() {
        if row.owner.lease(lease)
            && row.scope.is_none_or(|s| s == scope)
            && (scope != Reach::Session || row.session == session)
            && matches(&row.topic, topic)
        {
            row.deliver(signal.clone());
            delivered += 1;
        }
    }
    answer(200, EventReceipt { delivered })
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
        let level = optional(obj, "level", usize::MAX)?;
        let level = level.and_then(NoticeLevel::from_wire).ok_or_else(invalid)?;
        let scope = optional(obj, "scope", usize::MAX)?;
        let notice = Notice::read(obj, text, level, scope)?;
        let raw = optional(obj, "session", usize::MAX)?;
        let session = session(g, raw).await?;
        let owner = g
            .leases
            .lock()
            .owner(id, g.ports().clock.monotonic_ms())
            .unwrap_or_default();
        publish_notice(g, &owner, session.as_deref(), notice).await?;
        answer(200, Empty {})
    })
}

impl Gateway {
    /// Publish a notice for an installed extension with the host's session binding.
    pub async fn extension_notice(
        &self,
        owner: &str,
        session: Option<&str>,
        notice: Notice,
    ) -> Result<(), ApiError> {
        publish_notice(self, owner, session, notice).await
    }
}

/// A notice before Vis knows its sessions.
#[derive(Clone, Debug)]
pub struct Notice {
    pub text: String,
    pub level: NoticeLevel,
    pub scope: Option<Reach>,
    pub title: Option<String>,
    /// A later notice with the same id takes the place of this one.
    pub notice_id: Option<String>,
    pub duration_ms: Option<u64>,
}

impl Notice {
    pub const fn new(text: String, level: NoticeLevel) -> Self {
        Self {
            text,
            level,
            scope: None,
            title: None,
            notice_id: None,
            duration_ms: None,
        }
    }

    /// The notice of an extension. An unknown level is `info`.
    pub fn of_extension(body: &Value) -> Result<Self, ApiError> {
        let obj = body.as_object().ok_or_else(invalid)?;
        let word = |key| obj.get(key).and_then(Value::as_str);
        let text = word("text").ok_or_else(invalid)?;
        let level = word("level").and_then(NoticeLevel::from_wire);
        let scope = word("scope").filter(|scope| !scope.is_empty());
        Self::read(obj, text, level.unwrap_or(NoticeLevel::Info), scope)
    }

    fn read(
        obj: &serde_json::Map<String, Value>,
        text: &str,
        level: NoticeLevel,
        scope: Option<&str>,
    ) -> Result<Self, ApiError> {
        let title = optional(obj, "title", 120)?.map(str::trim);
        let title = title.filter(|title| !title.is_empty());
        let duration = |value: &Value| {
            let value = value.as_u64();
            value
                .filter(|ms| (1000..=60_000).contains(ms))
                .ok_or_else(invalid)
        };
        Ok(Self {
            scope: scope.map(reach).transpose()?,
            title: title.map(str::to_owned),
            notice_id: optional(obj, "notice_id", 128)?.map(str::to_owned),
            duration_ms: obj.get("duration_ms").map(duration).transpose()?,
            ..Self::new(text.to_owned(), level)
        })
    }
}

fn reach(word: &str) -> Result<Reach, ApiError> {
    Reach::from_wire(word).ok_or_else(invalid)
}

async fn publish_notice(
    g: &Gateway,
    owner: &str,
    session: Option<&str>,
    notice: Notice,
) -> Result<(), ApiError> {
    let scope = notice.scope.unwrap_or(if session.is_some() {
        Reach::Session
    } else {
        Reach::Global
    });
    if scope == Reach::Session && session.is_none() {
        return Err(refused());
    }
    if !notice.text.trim().is_empty() {
        let id = notice
            .notice_id
            .or_else(|| g.ports().random.uuid())
            .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot allocate a notice id."))?;
        let notice = Notification {
            notice_id: Some(id),
            extension: Some(owner.to_owned()),
            title: notice.title,
            duration_ms: notice.duration_ms,
            ..Notification::new(notice.text, notice.level, scope)
        };
        let stamp = g.ports().clock.wall_ms();
        let events = &g.services().events;
        if scope == Reach::Session {
            let session = session.ok_or_else(refused)?;
            if let Some(notice) = g.events().hold_notice(session, notice) {
                let notice = Payload::Notification(notice);
                events
                    .publish_view(Some(session), stamp, notice, false)
                    .await?;
            }
        } else {
            for sid in g.events().tracked_sessions() {
                let notice = Payload::Notification(notice.clone());
                events
                    .publish_view(Some(&sid), stamp, notice, false)
                    .await?;
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_signal_reach_keeps_its_text() {
        assert_eq!(
            json!([Reach::Global, Reach::Session]),
            json!(["global", "session"])
        );
    }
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
