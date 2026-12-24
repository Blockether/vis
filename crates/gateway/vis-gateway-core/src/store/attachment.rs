//! Validate an inline attachment supplied by a runtime.

use serde::Serialize;
use serde_json::{Value, json};

pub const INLINE_LIMIT: usize = 128 * 1024;

pub struct Inline {
    pub media_type: String,
    pub filename: Option<String>,
    pub bytes: Vec<u8>,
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
        let fields = payload.as_object()?;
        if fields
            .keys()
            .any(|key| !matches!(key.as_str(), "media_type" | "filename" | "base64"))
        {
            return None;
        }
        let media_type = fields.get("media_type")?.as_str()?;
        if !matches!(
            media_type,
            "text/plain"
                | "application/octet-stream"
                | "image/png"
                | "image/jpeg"
                | "image/gif"
                | "image/webp"
                | "audio/wav"
                | "audio/mpeg"
                | "audio/ogg"
        ) {
            return None;
        }
        let filename = if let Some(value) = fields.get("filename") {
            let name = value.as_str()?;
            if name.is_empty()
                || name.len() > 128
                || matches!(name, "." | "..")
                || name
                    .chars()
                    .any(|c| c.is_control() || matches!(c, '/' | '\\' | ':'))
            {
                return None;
            }
            Some(name.to_owned())
        } else {
            None
        };
        let encoded = fields.get("base64")?.as_str()?;
        if encoded.len() > INLINE_LIMIT.div_ceil(3) * 4 {
            return None;
        }
        let bytes = vis_codec::base64::base64_decode(encoded)?;
        if bytes.is_empty() || bytes.len() > INLINE_LIMIT {
            return None;
        }
        Some(Self {
            media_type: media_type.into(),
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
            audience: "user",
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
    audience: &'static str,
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
