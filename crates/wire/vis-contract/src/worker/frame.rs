//! The frames that a worker sends: the answer to a request, or a call to a service of the host.

use super::{CallId, Fault, FrameId, HostService, MAX_ID, Reply};
use crate::package::non_blank;
use serde::{
    Deserialize, Deserializer,
    de::{Error, IntoDeserializer, value::StrDeserializer},
};
use serde_json::{Map, Value};

/// A frame of a worker. Its `payload` or `value` moves out of the frame.
#[derive(Clone, Debug, PartialEq)]
pub enum WorkerFrame {
    Reply(Reply),
    HostCall(HostCall),
}

/// A call to a service of the host from a call of the worker.
#[derive(Clone, Debug, PartialEq)]
pub struct HostCall {
    pub id: FrameId,
    /// Only a worker with several packages names one.
    pub package: Option<String>,
    pub call: CallId,
    /// `None` for a name that the contract does not have. The host refuses only that call.
    pub service: Option<HostService>,
    /// The arguments. Their shape belongs to the service.
    pub payload: Value,
}

/// Where a shared worker sends a frame. The package reads the other fields.
#[derive(Clone, Debug, PartialEq, Deserialize)]
pub struct Route {
    #[serde(deserialize_with = "frame_id")]
    pub id: FrameId,
    pub op: Option<HostOp>,
    pub package: Option<String>,
}

/// The only request of a worker. An identifier takes only a text, not a map with one key.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize)]
#[serde(variant_identifier, rename_all = "snake_case")]
pub enum HostOp {
    HostCall,
}

#[derive(Deserialize)]
#[serde(field_identifier, rename_all = "snake_case")]
enum Key {
    Id,
    Op,
    Package,
    Call,
    Service,
    Payload,
    Value,
    Error,
}

/// Each field that a frame can have. The kind of the frame says which ones it needs.
#[derive(Default)]
struct Fields {
    id: Option<FrameId>,
    op: Option<HostOp>,
    package: Option<String>,
    call: Option<CallId>,
    service: Option<String>,
    payload: Option<Value>,
    value: Option<Value>,
    error: Option<Fault>,
}

impl Route {
    /// `None` for a frame of another shape.
    #[must_use]
    pub fn read(frame: &Value) -> Option<Self> {
        // Serde takes a list as a struct too.
        Self::deserialize(frame.as_object()?).ok()
    }
}

impl WorkerFrame {
    /// `None` for a frame of another shape.
    #[must_use]
    pub fn read(frame: Value) -> Option<Self> {
        let Value::Object(row) = frame else {
            return None;
        };
        Fields::read(row).ok()?.frame()
    }
}

impl Fields {
    /// A derived reader builds each map and list of `payload` and `value` again. Move them.
    fn read(row: Map<String, Value>) -> serde_json::Result<Self> {
        let mut fields = Self::default();
        for (key, value) in row {
            let key: StrDeserializer<'_, serde_json::Error> = key.as_str().into_deserializer();
            match Key::deserialize(key)? {
                Key::Id => fields.id = Some(frame_id(value)?),
                Key::Op => fields.op = Some(HostOp::deserialize(value)?),
                Key::Package => fields.package = Some(String::deserialize(value)?),
                Key::Call => fields.call = Some(CallId::deserialize(value)?),
                Key::Service => fields.service = Some(String::deserialize(value)?),
                Key::Payload => fields.payload = Some(value),
                Key::Value => fields.value = Some(value),
                Key::Error => fields.error = Some(Fault::deserialize(value)?),
            }
        }
        Ok(fields)
    }

    fn frame(self) -> Option<WorkerFrame> {
        match self {
            Self {
                id: Some(id),
                op: Some(HostOp::HostCall),
                package,
                call: Some(call),
                service: Some(service),
                payload: Some(payload),
                value: None,
                error: None,
            } if non_blank(&call.0, 256) && non_blank(&service, 256) => {
                Some(WorkerFrame::HostCall(HostCall {
                    id,
                    package,
                    call,
                    service: HostService::from_wire(&service),
                    payload,
                }))
            }
            Self {
                id: Some(id),
                op: None,
                package: None,
                call: None,
                service: None,
                payload: None,
                value,
                error,
            } => match (value, error) {
                (Some(value), None) => Some(WorkerFrame::Reply(Reply::Value { id, value })),
                (None, Some(error))
                    if non_blank(&error.code, 256) && non_blank(&error.message, 4096) =>
                {
                    Some(WorkerFrame::Reply(Reply::Error { id, error }))
                }
                _ => None,
            },
            _ => None,
        }
    }
}

fn frame_id<'de, D: Deserializer<'de>>(input: D) -> Result<FrameId, D::Error> {
    let id = FrameId::deserialize(input)?;
    (id.get() <= MAX_ID)
        .then_some(id)
        .ok_or_else(|| D::Error::custom("the frame id is too large"))
}
