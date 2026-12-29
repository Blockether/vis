use crate::prelude::*;
use vis_contract::nullable::Nullable;
pub use vis_contract::{
    turns::{AttachmentAudience, AttachmentOrigin, TranscriptionStatus, TurnAttachmentSource},
    view::LiveOwner,
    voice::SpeechSegment,
};

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewAttachment {
    pub id: Option<String>,
    pub version: Option<i64>,
    pub media_type: String,
    pub kind: Option<String>,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub audience: Option<AttachmentAudience>,
    pub base64: Option<String>,
    pub storage_uri: Option<String>,
    pub size: Option<i64>,
    pub tool_call_id: Option<String>,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Vec<SpeechSegment>>,
    pub transcription_status: Option<TranscriptionStatus>,
    pub view_id: Option<String>,
    pub owner: Option<LiveOwner>,
    pub origin: Option<AttachmentOrigin>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AttachmentInfo {
    pub id: String,
    pub source: TurnAttachmentSource,
    pub tool_call_id: Option<String>,
    pub position: i64,
    pub kind: String,
    pub media_type: String,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub version: i64,
    pub audience: AttachmentAudience,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Vec<SpeechSegment>>,
    pub storage_uri: Option<String>,
    pub size: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub queued_turn_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub view_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner: Option<LiveOwner>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub peaks: Option<Vec<f64>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub transcription_status: Option<TranscriptionStatus>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub origin: Option<AttachmentOrigin>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Attachment {
    #[serde(flatten)]
    pub info: AttachmentInfo,
    /// Absent when a byte-limited read omits the payload; null for an external payload.
    #[serde(default, skip_serializing_if = "Nullable::is_absent")]
    pub base64: Nullable<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AttachmentMeta {
    #[serde(flatten)]
    pub info: AttachmentInfo,
    pub has_bytes: bool,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionAttachment<T> {
    pub turn_soul_id: String,
    pub iteration_id: Option<String>,
    #[serde(flatten)]
    pub attachment: T,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentReadOptions {
    pub inline_limit: Option<i64>,
    pub attachment_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct StoredAttachment {
    pub id: String,
    pub turn_id: String,
    pub version: i64,
    pub position: i64,
}

/// The step that showed a stored image again.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Reinspection {
    pub turn_id: String,
    pub iteration: u64,
}

impl Reinspection {
    pub fn new(turn_id: impl Into<String>, iteration: u64) -> Self {
        Self {
            turn_id: turn_id.into(),
            iteration,
        }
    }
}

/// Image in the session chain. A missing scope permits explicit reinspection only.
#[derive(Debug)]
pub struct ReplayImage {
    pub turn_id: String,
    pub attachment: AttachmentMeta,
    /// One-based turn and iteration. Uploads use iteration zero.
    pub scope: Option<(u64, u64)>,
}
