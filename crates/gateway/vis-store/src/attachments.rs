use crate::prelude::*;

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AttachmentSource {
    User,
    Tool,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewAttachment {
    pub id: Option<String>,
    pub version: Option<i64>,
    pub media_type: String,
    pub kind: Option<String>,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub audience: Option<String>,
    pub base64: Option<String>,
    pub storage_uri: Option<String>,
    pub size: Option<i64>,
    pub tool_call_id: Option<String>,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Value>,
    pub transcription_status: Option<String>,
    pub view_id: Option<String>,
    pub owner: Option<AttachmentOwner>,
    pub origin: Option<AttachmentOrigin>,
}

/// Where a copied Council file came from. The sending client supplies it, so
/// it is a label for the reader and never proof of authorship.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentOrigin {
    pub author: String,
    pub delivery: String,
    pub version: u64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentOwner {
    pub invocation_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AttachmentInfo {
    pub id: String,
    pub source: AttachmentSource,
    pub tool_call_id: Option<String>,
    pub position: i64,
    pub kind: String,
    pub media_type: String,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub version: i64,
    pub audience: String,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Value>,
    pub storage_uri: Option<String>,
    pub size: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub queued_turn_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub view_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner: Option<AttachmentOwner>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub peaks: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub transcription_status: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub origin: Option<AttachmentOrigin>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Attachment {
    #[serde(flatten)]
    pub info: AttachmentInfo,
    /// Absent when a byte-limited read omits the payload; null for an external payload.
    #[serde(
        default,
        deserialize_with = "inline_payload",
        skip_serializing_if = "Option::is_none"
    )]
    pub base64: Option<Option<String>>,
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

/// Image in the session chain. A missing scope permits explicit reinspection only.
#[derive(Debug)]
pub struct ReplayImage {
    pub turn_id: String,
    pub attachment: AttachmentMeta,
    /// One-based turn and iteration. Uploads use iteration zero.
    pub scope: Option<(u64, u64)>,
}
