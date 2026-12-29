//! Validate an inline attachment supplied by a runtime.

use crate::views::{Sent, strict};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_contract::turns::AttachmentAudience;

pub const INLINE_LIMIT: usize = 128 * 1024;

pub struct Inline {
    pub media_type: String,
    pub filename: Option<String>,
    pub bytes: Vec<u8>,
}

/// An attachment as a runtime sent it.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Row {
    media_type: String,
    #[serde(default)]
    filename: Sent<String>,
    base64: String,
}

/// Media that a client shows without running anything in it.
const PASSIVE: [&str; 9] = [
    "text/plain",
    "application/octet-stream",
    "image/png",
    "image/jpeg",
    "image/gif",
    "image/webp",
    "audio/wav",
    "audio/mpeg",
    "audio/ogg",
];

/// A name that is no path.
fn is_plain(name: &str) -> bool {
    let is_part = |c: char| c.is_control() || matches!(c, '/' | '\\' | ':');
    (1..=128).contains(&name.len()) && !matches!(name, "." | "..") && !name.contains(is_part)
}

impl std::fmt::Debug for Inline {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Inline")
            .field("media_type", &self.media_type)
            .field("size", &self.bytes.len())
            .finish_non_exhaustive()
    }
}

impl Inline {
    /// Accept only passive media with bounded bytes and an optional plain name.
    /// The caller sets the audience, identity and storage location.
    pub fn parse(payload: Value) -> Option<Self> {
        let row: Row = strict(payload).ok()?;
        if !PASSIVE.contains(&row.media_type.as_str()) {
            return None;
        }
        let filename = row.filename.fitting().ok()?;
        if filename.as_deref().is_some_and(|name| !is_plain(name)) {
            return None;
        }
        if row.base64.len() > INLINE_LIMIT.div_ceil(3) * 4 {
            return None;
        }
        let bytes = vis_contract::base64::base64_decode(&row.base64)?;
        if bytes.is_empty() || bytes.len() > INLINE_LIMIT {
            return None;
        }
        Some(Self {
            media_type: row.media_type,
            filename,
            bytes,
        })
    }

    pub fn kind(&self) -> &'static str {
        match self.media_type.split_once('/').map(|(kind, _)| kind) {
            Some("image") => "image",
            Some("audio") => "audio",
            _ => "file",
        }
    }

    pub fn descriptor(&self, id: &str, call: &str) -> Value {
        json!(Descriptor {
            attachment_id: id,
            tool_call_id: call,
            media_type: &self.media_type,
            kind: self.kind(),
            size: self.bytes.len(),
            audience: AttachmentAudience::User,
            filename: self.filename.as_deref(),
        })
    }
}

/// An attachment of a tool call, without its bytes.
#[derive(Serialize)]
struct Descriptor<'a> {
    attachment_id: &'a str,
    tool_call_id: &'a str,
    media_type: &'a str,
    kind: &'static str,
    size: usize,
    audience: AttachmentAudience,
    #[serde(skip_serializing_if = "Option::is_none")]
    filename: Option<&'a str>,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn validates_passive_inline_bytes_without_accepting_authority() {
        let good = json!({"media_type":"text/plain","filename":"result.txt","base64":"b2s="});
        let file = Inline::parse(good.clone()).unwrap();
        assert_eq!(file.bytes, b"ok");
        let descriptor = file.descriptor("attachment", "call");
        assert_eq!(descriptor["size"], 2);
        assert!(descriptor.get("base64").is_none());
        for (key, value) in [
            ("filename", json!("../outside")),
            ("filename", json!("a\\b")),
            ("media_type", json!("text/html")),
            ("media_type", json!("image/svg+xml")),
            ("reference", json!("vis-ref://elsewhere")),
            ("audience", json!("model")),
            ("turn_id", json!("elsewhere")),
            ("base64", json!("!!!!")),
            (
                "base64",
                json!("A".repeat(INLINE_LIMIT.div_ceil(3) * 4 + 1)),
            ),
        ] {
            let mut input = good.clone();
            input[key] = value;
            assert!(Inline::parse(input).is_none(), "Accepted {key}");
        }
    }
}
