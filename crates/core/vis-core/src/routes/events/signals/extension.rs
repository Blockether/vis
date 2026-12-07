//! The package host supplies the owner, peer, session and active call.

use super::*;

const MAX_STREAMS: usize = 64;

/// Authority for a signal request. The host fills all fields from trusted state.
#[derive(Debug)]
pub struct ExtensionSignalOwner<'a> {
    pub name: &'a str,
    pub peer: &'a str,
    pub session: Option<&'a str>,
    /// Legacy peers omit this field and close streams when the connection ends.
    pub call: Option<&'a str>,
    /// When present, a set or dropped flag makes the stream immediately inactive.
    pub closed: Option<SharedWeak<AtomicBool>>,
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
    ) -> Result<Value, ApiError> {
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
        self.subscriptions.sweep(self.ports().clock.monotonic_ms());
        if publish {
            return self.extension_publish(name, session, &body);
        }
        let owned = |row: &Row| {
            !row.owner.closed()
                && row.session.as_deref() == session
                && matches!(&row.owner, Owner::Extension { name: owner, peer: connection, call: token, .. }
                    if owner == name && connection == peer && token.as_deref() == call)
        };
        match body["op"].as_str() {
            Some("open") => {
                let obj = object(&body, &["op", "pattern", "scope"])?;
                let topic = obj
                    .get("pattern")
                    .and_then(Value::as_str)
                    .filter(|s| valid_topic(s, true))
                    .ok_or_else(invalid)?;
                let scope = obj
                    .get("scope")
                    .map(|v| parse_scope(v, session))
                    .transpose()?;
                let mut rows = self.subscriptions.0.borrow_mut();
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
                        topic: topic.into(),
                        scope: scope.map(Into::into),
                        session: session.map(Into::into),
                        seen: None,
                        queue: VecDeque::new(),
                        dropped: 0,
                        waiters: Vec::new(),
                    },
                );
                Ok(json!({"id": id}))
            }
            Some("poll") => {
                let obj = object(&body, &["op", "id", "wait_ms"])?;
                let id = optional(obj, "id", usize::MAX)?.ok_or_else(invalid)?;
                let wait = obj
                    .get("wait_ms")
                    .map(|value| value.as_u64().filter(|n| *n <= 60_000).ok_or_else(invalid))
                    .transpose()?
                    .unwrap_or_default();
                if !self.subscriptions.0.borrow().get(id).is_some_and(&owned) {
                    return Err(not_owned());
                }
                // A poll that started before close returns no signal.
                match self.subscriptions.read(self, id, &owned, wait, true).await {
                    Ok(reply) => Ok(reply),
                    Err(_) => Ok(json!({"signal": null})),
                }
            }
            Some("close") => {
                let obj = object(&body, &["op", "id"])?;
                let id = optional(obj, "id", usize::MAX)?.ok_or_else(invalid)?;
                let mut rows = self.subscriptions.0.borrow_mut();
                if !rows.get(id).is_some_and(owned) {
                    return Err(not_owned());
                }
                rows.remove(id);
                Ok(json!({"is_closed": true}))
            }
            _ => Err(invalid()),
        }
    }

    /// Close streams of a call, or of the whole worker when `call` is None.
    pub fn close_extension_signals(&self, peer: &str, call: Option<&str>) {
        self.subscriptions
            .0
            .borrow_mut()
            .retain(|_, row| !extension_peer(row, peer, call));
    }

    fn extension_publish(
        &self,
        name: &str,
        session: Option<&str>,
        body: &Value,
    ) -> Result<Value, ApiError> {
        let obj = object(body, &["topic", "data", "data_json", "scope"])?;
        let topic = obj
            .get("topic")
            .and_then(Value::as_str)
            .filter(|s| valid_topic(s, false))
            .ok_or_else(invalid)?;
        let scope = parse_scope(&body["scope"], session)?;
        if topic.split('.').next() == Some("vis") {
            return Err(public(
                403,
                "permission-denied",
                &format!("vis.bus: only Vis publishes a topic that starts with 'vis.': {topic:?}"),
            ));
        }
        let data = if let Some(raw) = obj.get("data_json") {
            let raw = raw
                .as_str()
                .filter(|s| s.len() <= MAX_DATA)
                .ok_or_else(invalid)?;
            serde_json::from_str(raw).map_err(|_| invalid())?
        } else {
            let data = obj.get("data").ok_or_else(invalid)?;
            if vis_codec::wire::canonical_json_str(data).len() > MAX_DATA {
                return Err(invalid());
            }
            data.clone()
        };
        let signal = Rc::new(json!({"topic": topic, "data": data, "scope": scope,
            "published_at_ms": self.ports().clock.wall_ms()}));
        let mut delivered = 0;
        for row in self.subscriptions.0.borrow_mut().values_mut() {
            if !row.owner.closed()
                && matches!(&row.owner, Owner::Extension { name: owner, .. } if owner == name)
                && row.scope.as_deref().is_none_or(|s| s == scope)
                && (scope != "session" || row.session.as_deref() == session)
                && matches(&row.topic, topic)
            {
                row.deliver(signal.clone());
                delivered += 1;
            }
        }
        Ok(json!({"delivered": delivered}))
    }
}

fn extension_peer(row: &Row, peer: &str, call: Option<&str>) -> bool {
    matches!(&row.owner, Owner::Extension { peer: connection, call: token, .. }
        if connection == peer && call.is_none_or(|id| token.as_deref() == Some(id)))
}

fn parse_scope<'a>(value: &'a Value, session: Option<&str>) -> Result<&'a str, ApiError> {
    match value.as_str() {
        Some("global") => Ok("global"),
        Some("session") if session.is_some() => Ok("session"),
        _ => Err(invalid()),
    }
}

fn not_owned() -> ApiError {
    public(
        404,
        "subscription-not-found",
        "This worker and call do not own that subscription in this session.",
    )
}
