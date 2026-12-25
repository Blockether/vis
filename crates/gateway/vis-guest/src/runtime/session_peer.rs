//! Byte limits for decoded native session peer frames.

use serde::Deserialize;
use serde_json::Value;

#[path = "session_peer_limits_gen.rs"]
mod limits;

#[derive(Deserialize)]
struct TextFrame<'a> {
    event: &'a str,
    text: &'a str,
}

/// Check the output text byte limit that JSON Schema's character count cannot check.
/// Run after the frame shape has been validated.
pub fn validate_frame_limits(frame: &Value) -> Result<(), &'static str> {
    if TextFrame::deserialize(frame).is_ok_and(|frame| {
        frame.event == "output" && frame.text.len() > limits::MAX_OUTPUT_EVENT_BYTES
    }) {
        return Err("Session peer output exceeds the UTF-8 byte limit.");
    }
    Ok(())
}
