//! Byte limits for decoded native session v2 frames.

use serde_json::Value;

#[path = "session_v2_limits_gen.rs"]
mod limits;

/// Check the output text byte limit that JSON Schema's character count cannot check.
/// Run after the frame shape has been validated.
pub fn validate_frame_limits(frame: &Value) -> Result<(), &'static str> {
    if frame["event"] == "output"
        && frame["text"]
            .as_str()
            .is_some_and(|text| text.len() > limits::MAX_OUTPUT_EVENT_BYTES)
    {
        return Err("Session v2 output exceeds the UTF-8 byte limit.");
    }
    Ok(())
}
