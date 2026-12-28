//! Turns: the request, its files, the queue and the cost. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("turns_gen.rs");

use crate::{event::TurnFile, open::fitting};
use serde_json::Value;

/// A file of a turn request, with its bytes. The queue keeps it until the turn starts.
#[derive(Clone, Debug, Default, Eq, PartialEq, serde::Serialize)]
pub struct RequestFile {
    #[serde(flatten)]
    pub file: TurnFile,
    /// The bytes in base64.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub base64: Option<String>,
    /// A client does not list a queued file that is for the model alone.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub audience: Option<AttachmentAudience>,
}

/// A client writes the row. A field that does not fit counts as absent, and another key is dropped.
impl<'de> serde::Deserialize<'de> for RequestFile {
    fn deserialize<D: serde::Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let mut fields = crate::open::Object::deserialize(from)?;
        let base64 = match fields.remove("base64") {
            Some(Value::String(text)) => Some(text),
            _ => None,
        };
        let audience = fields.remove("audience");
        Ok(Self {
            file: fitting(fields, &[]).unwrap_or_default(),
            base64,
            audience: audience.and_then(|word| serde_json::from_value(word).ok()),
        })
    }
}

/// A person starts a turn, unless the caller names an entry of the Council.
impl Default for RequestKind {
    fn default() -> Self {
        Self::User
    }
}

/// A queued message waits for its own turn, unless its sender asks for the next step.
impl Default for TurnDelivery {
    fn default() -> Self {
        Self::TurnEnd
    }
}

impl ModelRoute {
    /// `provider/model`, or the model alone.
    #[must_use]
    pub fn label(&self) -> Option<String> {
        let given = |text: &Option<String>| text.clone().filter(|text| !text.is_empty());
        let model = given(&self.model)?;
        Some(match given(&self.provider) {
            Some(provider) => format!("{provider}/{model}"),
            None => model,
        })
    }
}
