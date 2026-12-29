//! A voice reply is a sequence of typed screen and speech records.

use serde::{Deserialize, Serialize};
use vis_contract::{
    content::{Block, BlockConversationPhase, BlockError, BlockSilenceReason},
    foreign::given,
};
use vis_llm_providers::canonical::{Content, FinalResponse};

pub(super) const PROMPT: &str = "This is a hands-free conversation with a screen. Output JSON lines, not ordinary prose. \
Keep spoken replies to one or two short sentences. Use the screen for detail only when needed. \
Speech transcripts can be wrong or cut off. Do not guess missing words or treat a fragment as agreement. \
Use one complete object per line, with no ID or code fence. End each record with a newline. \
For conversation use {\"type\":\"conversation\",\"text\":\"Your words\",\"phase\":\"answer\"}. \
The same text is displayed and spoken. It must be plain text, at most 400 characters. Do not include code, links, Markdown, secrets or reasoning. \
Use phase progress for verified progress. Every final reply must have an answer, even after progress. \
For the screen only use {\"type\":\"visual\",\"markdown\":\"Screen content\"}. \
If the user requests silence, use {\"type\":\"silence\",\"reason\":\"user_requested\"} instead of conversation. Never combine silence and conversation. \
Use at most 65536 characters and 256 records. Do not repeat earlier speech. Keep all tool permissions and approvals unchanged.";

pub(super) fn records(reply: &FinalResponse) -> Vec<Block> {
    let mut raw = String::new();
    let mut length = 0;
    for part in &reply.parts {
        if let Content::Text { text } = &part.content {
            length += text.encode_utf16().count();
            if length > 65536 {
                return unavailable();
            }
            raw.push_str(text);
        }
    }
    parse(&raw).unwrap_or_else(unavailable)
}

#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
enum Kind {
    Conversation,
    Silence,
    Visual,
}

/// A line of a reply. Its ID is a hash of this JSON, so the keys stay in this order.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Record {
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    markdown: Option<String>,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    phase: Option<BlockConversationPhase>,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    reason: Option<BlockSilenceReason>,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    text: Option<String>,
    #[serde(rename = "type")]
    kind: Kind,
}

impl Record {
    /// The block with the fields of its kind and no other field.
    fn block(self, id: String) -> Option<Block> {
        let Self {
            markdown,
            phase,
            reason,
            text,
            kind,
        } = self;
        match (kind, markdown, phase, reason, text) {
            (Kind::Conversation, None, Some(phase), None, Some(text)) => {
                Some(Block::Conversation { id, phase, text })
            }
            (Kind::Visual, Some(markdown), None, None, None) => {
                Some(Block::Visual { id, markdown })
            }
            (Kind::Silence, None, None, Some(reason), None) => Some(Block::Silence { id, reason }),
            _ => None,
        }
    }
}

fn unavailable() -> Vec<Block> {
    let code = "presentation_unavailable";
    let message = "The spoken reply is unavailable.";
    vec![BlockError::new(code.into(), code.into(), message.into()).into()]
}

fn parse(raw: &str) -> Option<Vec<Block>> {
    let mut blocks = Vec::new();
    let (mut answer, mut conversation, mut silence) = (false, false, false);
    for (index, line) in raw
        .lines()
        .filter(|line| !line.trim().is_empty())
        .enumerate()
    {
        if index >= 256 {
            return None;
        }
        let record: Record = serde_json::from_str(line).ok()?;
        let id = block_id(index, &record)?;
        let block = record.block(id)?;
        match &block {
            Block::Conversation { phase, text, .. } if crate::server::voice::speech_text(text) => {
                answer |= *phase == BlockConversationPhase::Answer;
                conversation = true;
            }
            Block::Visual { markdown, .. } if !markdown.trim().is_empty() => {}
            Block::Silence { .. } => silence = true,
            _ => return None,
        }
        blocks.push(block);
    }
    (answer && !silence || silence && !conversation).then_some(blocks)
}

/// The same record at the same place always has the same ID.
fn block_id(index: usize, record: &Record) -> Option<String> {
    let canonical = format!("{index}:{}", vis_codec::json::to_string(record).ok()?);
    let mut bytes = md5::compute(canonical).0;
    bytes[6] = (bytes[6] & 15) | 48;
    bytes[8] = (bytes[8] & 63) | 128;
    let uuid = u128::from_be_bytes(bytes);
    Some(format!(
        "presentation_{index}_{:08x}-{:04x}-{:04x}-{:04x}-{:012x}",
        uuid >> 96,
        (uuid >> 80) as u16,
        (uuid >> 64) as u16,
        (uuid >> 48) as u16,
        uuid & 0x0000_ffff_ffff_ffff
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn final_reply_must_have_safe_speech_or_explicit_silence() {
        let answer = r#"{"type":"conversation","phase":"answer","text":"The check passed."}"#;
        let first = parse(answer).unwrap();
        let shown = serde_json::json!(first[0]);
        assert_eq!(
            shown["id"],
            "presentation_0_fcf4c07c-f296-35ff-8aba-ca0eb9c88a3d"
        );
        assert_eq!(parse(answer).unwrap(), first);
        vis_testkit::validate_schema("content.json", "block", &shown).unwrap();
        assert!(parse(&answer.replace("answer", "progress")).is_none());
        assert!(parse(&answer.replace("The check passed.", "The result is `true`. ")).is_none());
        let silence = r#"{"type":"silence","reason":"user_requested"}"#;
        assert!(parse(silence).is_some());
        assert!(parse(&format!("{answer}\n{silence}")).is_none());
    }
}
