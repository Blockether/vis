use serde_json::{Value, json};
use vis_contract::event::Payload;

/// An event as a client gets it, without its envelope.
#[derive(Debug)]
pub struct Sent {
    pub kind: &'static str,
    pub payload: Value,
}

impl From<&Payload> for Sent {
    fn from(event: &Payload) -> Self {
        Self {
            kind: event.kind().wire(),
            payload: json!(event),
        }
    }
}
