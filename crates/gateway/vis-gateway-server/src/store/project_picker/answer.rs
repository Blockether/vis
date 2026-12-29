//! What the picker answers one tab.
use super::TextFormat;
use serde::Serialize;
use vis_contract::base64::base64_encode;

/// One key names the answer.
#[derive(Debug, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum Answer {
    /// Always true. It gives no reason.
    Denied(bool),
    /// The shared project of the tab, or null without one.
    Shared(Option<Shared>),
    Attachment(Attached),
    /// Redeem it once for the bytes of a file.
    Ticket(String),
    Base64(String),
    /// The name of a saved note.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    Saved(String),
}

impl Answer {
    pub(super) const DENIED: Self = Self::Denied(true);
}

#[derive(Debug, PartialEq, Serialize)]
pub(crate) struct Shared {
    pub(super) project: String,
    pub(super) name: String,
    pub(super) owner: String,
    /// The first names.
    pub(super) paths: Vec<String>,
    /// More files match.
    pub(super) more: bool,
    pub(super) selection: String,
}

/// A text file for the message of a person.
#[derive(Debug, PartialEq, Serialize)]
pub(crate) struct Attached {
    filename: String,
    media_type: &'static str,
    size: usize,
    version: u8,
    base64: String,
}

impl Attached {
    pub(super) fn text(filename: String, format: TextFormat, text: &str) -> Self {
        Self {
            filename,
            media_type: format.media_type(),
            size: text.len(),
            version: 1,
            base64: base64_encode(text.as_bytes()),
        }
    }
}
