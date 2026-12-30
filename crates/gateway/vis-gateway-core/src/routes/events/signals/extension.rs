//! The package host supplies the owner, peer, session and active call.

use super::*;
use serde::Serialize;
use vis_contract::{
    extension_host::{BusCall, BusCallClose, BusCallOpen, BusCallPoll, BusPublication},
    extensions::EventReceipt,
};

const MAX_STREAMS: usize = 64;

/// Authority for a signal request. The host fills all fields from trusted state.
#[derive(Debug)]
pub struct ExtensionSignalOwner<'a> {
    pub name: &'a str,
    pub peer: &'a str,
    pub session: Option<&'a str>,
    /// Without a call, the streams stay open until the connection ends.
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
    /// supplies the scope and the worker's active call. Without a call, a
    /// subscription stays until the connection ends.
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
            BusCall::Open(BusCallOpen { pattern, scope }) => {
                if !valid_topic(&pattern, true) {
                    return Err(invalid());
                }
                if scope.is_some_and(|scope| !can_reach(scope, session)) {
                    return Err(invalid());
                }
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
            BusCall::Poll(BusCallPoll { id, wait_ms }) => {
                let wait_ms = wait_ms.unwrap_or_default();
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
            BusCall::Close(BusCallClose { id }) => {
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
        let BusPublication { topic, data, scope } = strict(body).map_err(|_| invalid())?;
        let topic = topic.as_str();
        if !valid_topic(topic, false) || !can_reach(scope, session) {
            return Err(invalid());
        }
        if topic.split('.').next() == Some("vis") {
            return Err(public(
                403,
                "permission-denied",
                &format!("vis.bus: only Vis publishes a topic that starts with 'vis.': {topic:?}"),
            ));
        }
        let data = data.unwrap_or_default();
        if vis_codec::wire::canonical_json_len(&data) > MAX_DATA {
            return Err(invalid());
        }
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
fn can_reach(scope: Reach, session: Option<&str>) -> bool {
    scope == Reach::Global || session.is_some()
}

fn not_owned() -> ApiError {
    public(
        404,
        "subscription-not-found",
        "This worker and call do not own that subscription in this session.",
    )
}
