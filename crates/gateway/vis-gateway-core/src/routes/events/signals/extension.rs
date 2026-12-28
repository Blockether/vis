//! The package host supplies the owner, peer, session and active call.

use super::*;
use serde::Serialize;
use vis_contract::{extensions::EventReceipt, foreign};

const MAX_STREAMS: usize = 64;

/// A stream operation of a package worker.
#[derive(Deserialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
enum SignalOp {
    Open {
        pattern: String,
        #[serde(default)]
        scope: Sent<String>,
    },
    Poll {
        id: String,
        #[serde(default)]
        wait_ms: u64,
    },
    Close {
        id: String,
    },
}

/// A signal of a package worker. `data_json` has the data as text.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Publication {
    topic: String,
    #[serde(default)]
    scope: Sent<String>,
    #[serde(default, deserialize_with = "foreign::given")]
    data: Option<Value>,
    #[serde(default)]
    data_json: Sent<String>,
}

/// Authority for a signal request. The host fills all fields from trusted state.
#[derive(Debug)]
pub struct ExtensionSignalOwner<'a> {
    pub name: &'a str,
    pub peer: &'a str,
    pub session: Option<&'a str>,
    /// Legacy peers omit this field and close streams when the connection ends.
    pub call: Option<&'a str>,
    /// When present, a set or dropped signal makes the stream immediately inactive.
    pub closed: Option<WeakSignal>,
}

/// The answer to a signal operation of an extension.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum SignalReply {
    Opened { id: String },
    Received(Received),
    Closed { is_closed: bool },
    Delivered(EventReceipt),
}

impl Gateway {
    /// Serve a package worker's signal operation. The host, not the payload,
    /// supplies the scope and the worker's active call. A legacy peer uses None
    /// for the call and keeps its subscriptions until the connection ends.
    pub async fn extension_signal(
        &self,
        caller: ExtensionSignalOwner<'_>,
        publish: bool,
        body: Value,
    ) -> Result<SignalReply, ApiError> {
        let ExtensionSignalOwner {
            name,
            peer,
            session,
            call,
            closed,
        } = caller;
        if stopped(closed.as_ref()) {
            return Err(not_owned());
        }
        self.subscriptions.sweep();
        if publish {
            return self.extension_publish(name, session, body);
        }
        let owned = |row: &Row| {
            !row.owner.closed()
                && row.session.as_deref() == session
                && matches!(&row.owner, Owner::Extension { name: owner, peer: connection, call: token, .. }
                    if owner == name && connection == peer && token.as_deref() == call)
        };
        match strict(body).map_err(|_| invalid())? {
            SignalOp::Open { pattern, scope } => {
                if !valid_topic(&pattern, true) {
                    return Err(invalid());
                }
                let scope = (!scope.is_absent())
                    .then(|| parse_scope(&scope, session))
                    .transpose()?;
                let mut rows = self.subscriptions.0.lock();
                if rows
                    .values()
                    .filter(|row| extension_peer(row, peer, None))
                    .count()
                    >= MAX_STREAMS
                {
                    return Err(public(
                        400,
                        "too-many-subscriptions",
                        "Close a subscription before opening another.",
                    ));
                }
                let id = self.ports().random.uuid().ok_or_else(|| {
                    ApiError::new(500, "internal-error", "Cannot allocate a subscription id.")
                })?;
                rows.insert(
                    id.clone(),
                    Row {
                        owner: Owner::Extension {
                            name: name.into(),
                            peer: peer.into(),
                            call: call.map(Into::into),
                            closed,
                        },
                        topic: pattern,
                        scope,
                        session: session.map(Into::into),
                        queue: VecDeque::new(),
                        dropped: 0,
                        waiters: Vec::new(),
                    },
                );
                Ok(SignalReply::Opened { id })
            }
            SignalOp::Poll { id, wait_ms } => {
                if id.is_empty() || wait_ms > 60_000 {
                    return Err(invalid());
                }
                if !self.subscriptions.0.lock().get(&id).is_some_and(owned) {
                    return Err(not_owned());
                }
                // A poll that started before close returns no signal.
                let read = self.subscriptions.read(self, &id, &owned, wait_ms).await;
                Ok(SignalReply::Received(read.unwrap_or_default()))
            }
            SignalOp::Close { id } => {
                if id.is_empty() {
                    return Err(invalid());
                }
                let mut rows = self.subscriptions.0.lock();
                if !rows.get(&id).is_some_and(owned) {
                    return Err(not_owned());
                }
                rows.remove(&id);
                Ok(SignalReply::Closed { is_closed: true })
            }
        }
    }

    /// Close streams of a call, or of the whole worker when `call` is None.
    pub fn close_extension_signals(&self, peer: &str, call: Option<&str>) {
        self.subscriptions
            .0
            .lock()
            .retain(|_, row| !extension_peer(row, peer, call));
    }

    fn extension_publish(
        &self,
        name: &str,
        session: Option<&str>,
        body: Value,
    ) -> Result<SignalReply, ApiError> {
        let body: Publication = strict(body).map_err(|_| invalid())?;
        let topic = body.topic.as_str();
        if !valid_topic(topic, false) {
            return Err(invalid());
        }
        let scope = parse_scope(&body.scope, session)?;
        if topic.split('.').next() == Some("vis") {
            return Err(public(
                403,
                "permission-denied",
                &format!("vis.bus: only Vis publishes a topic that starts with 'vis.': {topic:?}"),
            ));
        }
        let data = match body.data_json {
            Sent::Value(raw) if raw.len() <= MAX_DATA => {
                serde_json::from_str(&raw).map_err(|_| invalid())?
            }
            Sent::Value(_) | Sent::Null | Sent::Wrong => return Err(invalid()),
            Sent::Absent => {
                let data = body.data.ok_or_else(invalid)?;
                if vis_codec::wire::canonical_json_str(&data).len() > MAX_DATA {
                    return Err(invalid());
                }
                data
            }
        };
        let signal = self.signal(topic, data, scope);
        let mut delivered = 0;
        for row in self.subscriptions.0.lock().values_mut() {
            if !row.owner.closed()
                && matches!(&row.owner, Owner::Extension { name: owner, .. } if owner == name)
                && row.scope.is_none_or(|s| s == scope)
                && (scope != Reach::Session || row.session.as_deref() == session)
                && matches(&row.topic, topic)
            {
                row.deliver(signal.clone());
                delivered += 1;
            }
        }
        Ok(SignalReply::Delivered(EventReceipt { delivered }))
    }
}

fn extension_peer(row: &Row, peer: &str, call: Option<&str>) -> bool {
    matches!(&row.owner, Owner::Extension { peer: connection, call: token, .. }
        if connection == peer && call.is_none_or(|id| token.as_deref() == Some(id)))
}

/// A worker outside a session reaches only all sessions.
fn parse_scope(scope: &Sent<String>, session: Option<&str>) -> Result<Reach, ApiError> {
    let scope = scope.value().map(String::as_str).map(reach).transpose()?;
    scope
        .filter(|scope| *scope == Reach::Global || session.is_some())
        .ok_or_else(invalid)
}

fn not_owned() -> ApiError {
    public(
        404,
        "subscription-not-found",
        "This worker and call do not own that subscription in this session.",
    )
}
