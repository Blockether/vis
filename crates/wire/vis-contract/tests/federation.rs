//! Executable payload specification. No network, signature verification or public API.
//! See docs/subsystems/federation.md for the authenticated boundary.
use serde::{Deserialize, Serialize};

#[path = "federation/a2a.rs"]
mod a2a;

const SAMPLE: &str = include_str!("../../../../contract/fixtures/federation.json");
const MAX_FRAME: usize = 65_536;
const MAX_TEXT: usize = 32_768;

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Envelope {
    actor: String,
    audience: String,
    body: Operation,
    conversation_id: String,
    expires_at: u64,
    host: String,
    issued_at: u64,
    message_id: String,
    operation_id: String,
    sender: String,
    space: String,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
enum Operation {
    Chat {
        parts: Vec<Part>,
    },
    Request {
        agent: String,
        parts: Vec<Part>,
        task: String,
    },
    Status {
        state: State,
        task: String,
    },
    Cancel {
        task: String,
    },
    Result {
        parts: Vec<Part>,
        task: String,
    },
    Receipt {
        received: String,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
enum State {
    Accepted,
    Running,
    Completed,
    Failed,
    Canceled,
    Rejected,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
enum Part {
    Text(String),
}

#[derive(Debug, PartialEq)]
enum Fault {
    Invalid,
    Limit,
    Denied,
    Stale,
}
#[derive(Debug, PartialEq)]
enum Route {
    Durable,
    Live,
    Receipt,
}

#[derive(Clone, Copy)]
struct Pending<'a> {
    peer: &'a str,
    space: &'a str,
    operation: &'a str,
}

// Supplied by trusted verification and policy, never derived from an inbound payload.
#[derive(Clone, Copy)]
struct Admission<'a> {
    peer: &'a str,
    local: &'a str,
    principal: &'a str,
    host: &'a str,
    space: &'a str,
    now: u64,
    conversation: &'a str,
    task: &'a str,
    target: &'a str,
    asker: &'a str,
    executor: &'a str,
    responder: &'a str,
    pending: Pending<'a>,
    origin_peer: &'a str,
    origin: Option<&'a Envelope>,
}

fn hex(value: &str, len: usize) -> bool {
    value.len() == len && value.bytes().all(|b| matches!(b,b'0'..=b'9'|b'a'..=b'f'))
}
fn id(value: &str) -> bool {
    hex(value, 32)
}

fn content(parts: &[Part]) -> Result<(), Fault> {
    if parts.is_empty() || parts.iter().any(|Part::Text(t)| t.is_empty()) {
        return Err(Fault::Invalid);
    }
    if parts.len() > 16 || parts.iter().map(|Part::Text(t)| t.len()).sum::<usize>() > MAX_TEXT {
        return Err(Fault::Limit);
    }
    Ok(())
}

impl Operation {
    fn route(&self) -> Result<Route, Fault> {
        match self {
            Self::Chat { parts } => {
                content(parts)?;
                Ok(Route::Durable)
            }
            Self::Request { task, agent, parts } if id(task) && id(agent) => {
                content(parts)?;
                Ok(Route::Live)
            }
            Self::Status { task, .. } | Self::Cancel { task } if id(task) => Ok(Route::Live),
            Self::Result { task, parts } if id(task) => {
                content(parts)?;
                Ok(Route::Durable)
            }
            Self::Receipt { received } if id(received) => Ok(Route::Receipt),
            _ => Err(Fault::Invalid),
        }
    }
}

impl Admission<'_> {
    fn authorized(&self, e: &Envelope) -> bool {
        if e.conversation_id != self.conversation {
            return false;
        }
        if self.origin.map_or(self.peer, |p| p.sender.as_str()) != self.origin_peer {
            return false;
        }
        if let Some(origin) = self.origin {
            if self.peer != self.host
                || origin.audience != self.host
                || origin.host != self.host
                || origin.sender == self.host
                || origin.actor != e.actor
                || origin.space != e.space
                || origin.operation_id != e.operation_id
                || origin.message_id != e.message_id
                || origin.conversation_id != e.conversation_id
                || origin.body != e.body
                || matches!(e.body, Operation::Receipt { .. })
            {
                return false;
            }
        }
        match &e.body {
            Operation::Chat { .. } => true,
            Operation::Request { task, agent, .. } => {
                task == self.task
                    && agent == self.target
                    && e.actor == self.asker
                    && (self.local == self.host || self.local == self.executor)
            }
            Operation::Cancel { task } => {
                task == self.task
                    && e.actor == self.asker
                    && (self.local == self.host || self.local == self.executor)
            }
            Operation::Result { task, .. } | Operation::Status { task, .. } => {
                task == self.task
                    && self.local == self.host
                    && self.peer == self.executor
                    && e.actor == self.responder
            }
            Operation::Receipt { received } => {
                received == self.pending.operation
                    && self.pending.peer == self.peer
                    && self.pending.space == e.space
            }
        }
    }

    fn check(&self, e: &Envelope) -> Result<Route, Fault> {
        if e.sender != self.peer
            || e.audience != self.local
            || e.sender == e.audience
            || e.actor != self.principal
            || e.space != self.space
            || e.host != self.host
            || (e.sender != e.host && e.audience != e.host)
        {
            return Err(Fault::Denied);
        }
        if ![&e.sender, &e.audience, &e.actor, &e.host]
            .iter()
            .all(|s| hex(s, 64))
            || !e.space.strip_prefix("space:").is_some_and(id)
            || ![&e.operation_id, &e.message_id, &e.conversation_id]
                .iter()
                .all(|s| id(s))
        {
            return Err(Fault::Invalid);
        }
        if e.expires_at > 9_007_199_254_740_991
            || e.issued_at > self.now
            || e.expires_at <= self.now
            || e.expires_at.saturating_sub(e.issued_at) > 60_000
        {
            return Err(Fault::Stale);
        }
        let route = e.body.route()?;
        if !self.authorized(e) {
            return Err(Fault::Denied);
        }
        Ok(route)
    }
}

// This port models admission only. Domain callers never supply transport bytes.
trait AdmissionPort {
    fn admit(&self, authority: &Admission<'_>) -> Result<Route, Fault>;
}
struct Memory(Envelope);
struct Json(Vec<u8>);
impl AdmissionPort for Memory {
    fn admit(&self, a: &Admission<'_>) -> Result<Route, Fault> {
        if serde_json::to_vec(&self.0).unwrap().len() > MAX_FRAME {
            return Err(Fault::Limit);
        }
        a.check(&self.0)
    }
}
impl AdmissionPort for Json {
    fn admit(&self, a: &Admission<'_>) -> Result<Route, Fault> {
        if self.0.len() > MAX_FRAME {
            return Err(Fault::Limit);
        }
        let e: Envelope = serde_json::from_slice(&self.0).map_err(|_| Fault::Invalid)?;
        if serde_json::to_vec(&e).unwrap() != self.0 {
            return Err(Fault::Invalid);
        }
        a.check(&e)
    }
}

fn sample() -> Envelope {
    serde_json::from_str(SAMPLE).unwrap()
}
fn authority(good: &Envelope) -> Admission<'_> {
    Admission {
        peer: &good.sender,
        origin_peer: &good.sender,
        local: &good.audience,
        principal: &good.actor,
        host: &good.host,
        space: &good.space,
        now: 1000,
        conversation: &good.conversation_id,
        task: "55555555555555555555555555555555",
        target: "66666666666666666666666666666666",
        asker: &good.actor,
        executor: &good.audience,
        responder: "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
        pending: Pending {
            peer: &good.sender,
            space: &good.space,
            operation: "77777777777777777777777777777777",
        },
        origin: None,
    }
}
fn check_both(e: Envelope, expected: Result<Route, Fault>) {
    check_with(e, authority(&sample()), expected);
}
fn check_with(e: Envelope, authority: Admission<'_>, expected: Result<Route, Fault>) {
    let json = Json(serde_json::to_vec(&e).unwrap());
    let memory = Memory(e);
    for port in [&json as &dyn AdmissionPort, &memory] {
        assert_eq!(port.admit(&authority), expected);
    }
}

#[test]
fn only_people_and_results_can_wait_offline() {
    let task = "5".repeat(32);
    let agent = "6".repeat(32);
    let parts = vec![Part::Text("Question".into())];
    check_both(sample(), Ok(Route::Durable));
    for (body, route) in [
        (
            Operation::Request {
                agent,
                task: task.clone(),
                parts: parts.clone(),
            },
            Route::Live,
        ),
        (
            Operation::Status {
                task: task.clone(),
                state: State::Accepted,
            },
            Route::Live,
        ),
        (Operation::Cancel { task: task.clone() }, Route::Live),
        (Operation::Result { task, parts }, Route::Durable),
        (
            Operation::Receipt {
                received: "7".repeat(32),
            },
            Route::Receipt,
        ),
    ] {
        let mut e = Envelope { body, ..sample() };
        if matches!(e.body, Operation::Status { .. } | Operation::Result { .. }) {
            let good = sample();
            let a = authority(&good);
            e.actor = a.responder.into();
            check_with(
                e.clone(),
                Admission {
                    principal: a.responder,
                    ..a
                },
                Err(Fault::Denied),
            );
            std::mem::swap(&mut e.sender, &mut e.audience);
            let inbound = Admission {
                peer: a.local,
                origin_peer: a.local,
                local: a.peer,
                principal: a.responder,
                ..a
            };
            check_with(
                e.clone(),
                Admission {
                    executor: a.peer,
                    ..inbound
                },
                Err(Fault::Denied),
            );
            check_with(e, inbound, Ok(route));
        } else {
            check_both(e, Ok(route));
        }
    }
}

#[test]
fn reject_unrelated_tasks_receipts_and_requesters() {
    let good = sample();
    let a = authority(&good);
    for body in [
        Operation::Cancel {
            task: "9".repeat(32),
        },
        Operation::Receipt {
            received: "8".repeat(32),
        },
    ] {
        check_both(Envelope { body, ..sample() }, Err(Fault::Denied));
    }
    let mut cancel = Envelope {
        body: Operation::Cancel {
            task: a.task.into(),
        },
        ..sample()
    };
    cancel.actor = "f".repeat(64);
    let other = cancel.actor.clone();
    check_with(
        cancel,
        Admission {
            principal: &other,
            ..a
        },
        Err(Fault::Denied),
    );
}

#[test]
fn receipt_must_match_the_pending_peer_and_space() {
    let good = sample();
    let a = authority(&good);
    let receipt = Envelope {
        body: Operation::Receipt {
            received: a.pending.operation.into(),
        },
        ..sample()
    };
    let other = "9".repeat(64);
    let space = format!("space:{}", "9".repeat(32));
    for pending in [
        Pending {
            peer: &other,
            ..a.pending
        },
        Pending {
            space: &space,
            ..a.pending
        },
    ] {
        check_with(
            receipt.clone(),
            Admission { pending, ..a },
            Err(Fault::Denied),
        );
    }
}

#[test]
fn verify_forwarded_origin() {
    let good = sample();
    let a = authority(&good);
    let source = "9".repeat(64);
    let a = Admission {
        origin_peer: &source,
        ..a
    };
    check_with(good.clone(), a, Err(Fault::Denied));
    let mut original = Envelope {
        sender: "9".repeat(64),
        audience: good.host.clone(),
        ..sample()
    };
    check_with(
        good.clone(),
        Admission {
            origin: Some(&original),
            ..a
        },
        Ok(Route::Durable),
    );
    original.actor = "e".repeat(64);
    check_with(
        good.clone(),
        Admission {
            origin: Some(&original),
            ..a
        },
        Err(Fault::Denied),
    );
    original.actor = good.actor.clone();
    original.body = Operation::Chat {
        parts: vec![Part::Text("Other".into())],
    };
    check_with(
        good.clone(),
        Admission {
            origin: Some(&original),
            ..a
        },
        Err(Fault::Denied),
    );
}

#[test]
fn admission_binds_each_identity_and_the_host() {
    let other = "d".repeat(64);
    for e in [
        Envelope {
            sender: other.clone(),
            ..sample()
        },
        Envelope {
            audience: other.clone(),
            ..sample()
        },
        Envelope {
            actor: other.clone(),
            ..sample()
        },
        Envelope {
            host: other,
            ..sample()
        },
        Envelope {
            space: format!("space:{}", "9".repeat(32)),
            ..sample()
        },
    ] {
        check_both(e, Err(Fault::Denied));
    }
}

#[test]
fn reject_local_ids_and_expired_or_future_authority() {
    for e in [
        Envelope {
            message_id: "42".into(),
            ..sample()
        },
        Envelope {
            conversation_id: "42".into(),
            ..sample()
        },
        Envelope {
            operation_id: "42".into(),
            ..sample()
        },
        Envelope {
            body: Operation::Cancel { task: "42".into() },
            ..sample()
        },
    ] {
        check_both(e, Err(Fault::Invalid));
    }
    for e in [
        Envelope {
            expires_at: 1000,
            ..sample()
        },
        Envelope {
            issued_at: 1001,
            ..sample()
        },
        Envelope {
            expires_at: 61_001,
            ..sample()
        },
    ] {
        check_both(e, Err(Fault::Stale));
    }
}

#[test]
fn bound_parts_text_and_encoded_size() {
    let chat = |text: &str, n| Envelope {
        body: Operation::Chat {
            parts: vec![Part::Text(text.into()); n],
        },
        ..sample()
    };
    check_both(chat(&"x".repeat(MAX_TEXT / 16), 16), Ok(Route::Durable));
    check_both(chat("", 1), Err(Fault::Invalid));
    check_both(chat("x", 0), Err(Fault::Invalid));
    check_both(chat("x", 17), Err(Fault::Limit));
    check_both(chat(&"é".repeat(MAX_TEXT / 4 + 1), 2), Err(Fault::Limit));
    check_both(chat(&"\0".repeat(MAX_TEXT), 1), Err(Fault::Limit));
}

#[test]
fn closed_vocabulary_even_inside_a_part() {
    let good = sample();
    let a = authority(&good);
    let wire = SAMPLE.trim();
    assert_eq!(serde_json::to_string(&good).unwrap(), wire);
    for (key, value) in [
        (r#""chat""#, r#""execute""#),
        (r#""text""#, r#""file""#),
        (r#""body":"#, r#""feature":true,"body":"#),
        (r#""parts":"#, r#""activate":true,"parts":"#),
        (r#""actor":"#, r#""actor":"other","actor":"#),
    ] {
        let bad = wire.replace(key, value);
        assert_ne!(bad, wire);
        assert_eq!(Json(bad.into_bytes()).admit(&a), Err(Fault::Invalid));
    }
}
