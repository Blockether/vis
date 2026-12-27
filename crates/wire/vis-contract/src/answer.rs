//! Internal input references. Not a wire payload, permission or a model citation.
use crate::gateway::AttachmentOrigin;

/// Council receipts identify a turn, not an individual retry. Do not assign
/// these extra notifications to a particular model call.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct AnswerSources {
    pub messages: Vec<MessageSource>,
    pub turn_council_pings: Vec<u64>,
}

/// One delivered input message of a particular answer, in transcript order.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MessageSource {
    pub message_id: String,
    pub council_entry_id: Option<u64>,
    pub attachments: Vec<AttachmentSource>,
}

/// The stored copy is authoritative. A sender's label is not.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct AttachmentSource {
    pub attachment_id: String,
    pub version: i64,
    pub reported_origin: Option<AttachmentOrigin>,
}
