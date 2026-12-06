//! Attach stream and SSE frame decoding.

mod activity;
mod attach;

pub use attach::{Ack, ResumeStatus, Signal, Stamp, Watch, run};

use crate::model::SSE_FRAME_MAX_BYTES;
use serde_json::Value;

/// Keep partial UTF-8 bytes between chunks. Drop invalid/oversize events and
/// require a blank line before dispatch, just as the reference reader does.
#[derive(Default)]
pub(crate) struct Frames {
    line: Vec<u8>,
    data: Vec<u8>,
    skip: bool,
    after_cr: bool,
}

impl Frames {
    pub(crate) fn push(&mut self, byte: u8) -> Option<Value> {
        let after_cr = std::mem::replace(&mut self.after_cr, byte == b'\r');
        if after_cr && byte == b'\n' {
            return None;
        }
        if !matches!(byte, b'\n' | b'\r') {
            if self.line.len() <= SSE_FRAME_MAX_BYTES {
                self.line.push(byte);
            }
            return None;
        }
        let mut event = None;
        if self.line.iter().all(u8::is_ascii_whitespace) {
            if !self.skip && !self.data.is_empty() {
                event = serde_json::from_slice::<Value>(&self.data)
                    .ok()
                    .filter(Value::is_object);
            }
            self.data.clear();
            self.skip = false;
        } else if let Some(data) = self.line.strip_prefix(b"data:") {
            let data = data.strip_prefix(b" ").unwrap_or(data);
            if self.data.len() + usize::from(!self.data.is_empty()) + data.len()
                > SSE_FRAME_MAX_BYTES
            {
                self.skip = true;
            }
            if !self.skip {
                if !self.data.is_empty() {
                    self.data.push(b'\n');
                }
                self.data.extend_from_slice(data);
            }
        }
        self.line.clear();
        event
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_comments_mixed_newlines_and_multiline_json() {
        let mut parser = Frames::default();
        let bytes = ": ping\r\nid: 7\rdata:{\"word\":\r\ndata: \"café\"}\n \r\n\ndata: {\"discard\": true}\n";
        let messages: Vec<_> = bytes.bytes().filter_map(|b| parser.push(b)).collect();
        assert_eq!(messages, [serde_json::json!({"word":"café"})]);
    }
}
