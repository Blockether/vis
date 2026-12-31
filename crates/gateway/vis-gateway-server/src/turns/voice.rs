//! A voice reply is a sequence of typed screen and speech records.

use serde::{Deserialize, Serialize};
use vis_contract::{
    content::{Block, BlockConversationPhase, BlockError, BlockSilenceReason},
    event::SpeechCommitted,
    foreign::given,
};
use vis_llm_providers::canonical::{Content, FinalResponse, Message, Role};

pub(super) const PROMPT: &str = "This is a hands-free conversation with a screen. Output JSON lines, not ordinary prose. \
Keep spoken replies to one or two short sentences. Use the screen for detail only when needed. \
Speech transcripts can be wrong or cut off. Do not guess missing words or treat a fragment as agreement. \
Use one complete object per line, with no ID or code fence. End each record with a newline. \
For conversation use {\"type\":\"conversation\",\"phase\":\"answer\",\"text\":\"Your words\"}. \
Put phase before text. Write one sentence per record. Each answer sentence plays immediately. The same text is displayed and spoken. It must be plain text, at most 400 characters. Do not include code, links, Markdown, secrets or reasoning. \
Use phase progress for verified progress. Every final reply must have an answer, even after progress. \
For the screen only use {\"type\":\"visual\",\"markdown\":\"Screen content\"}. \
If the user requests silence, use {\"type\":\"silence\",\"reason\":\"user_requested\"} instead of conversation. Never combine silence and conversation. \
Use at most 65536 characters and 256 records. Do not repeat earlier speech. Keep all tool permissions and approvals unchanged.";

fn boundaries(text: &str) -> impl Iterator<Item = usize> + '_ {
    text.match_indices(char::is_whitespace)
        .filter_map(|(end, _)| {
            let prefix = text.get(..end)?.trim_end_matches(['"', '”', '»', ')']);
            if !prefix.ends_with(['.', '!', '?', '…']) {
                return None;
            }
            let word = prefix.split_whitespace().next_back()?;
            if word.ends_with('.')
                && (word.chars().count() == 2
                    || matches!(
                        word.to_lowercase().as_str(),
                        "np."
                            | "itp."
                            | "dr."
                            | "prof."
                            | "ul."
                            | "m.in."
                            | "ok."
                            | "tj."
                            | "tzn."
                            | "e.g."
                            | "i.e."
                            | "mr."
                            | "mrs."
                    ))
            {
                return None;
            }
            Some(end)
        })
}

// A retry or the final presentation can extend a prefix already in the playback queue.
fn source(index: usize, prefix: &str) -> String {
    format!("sentence:{index}:{:x}", md5::compute(prefix))
}

pub(crate) fn remaining<'a>(
    index: usize,
    text: &'a str,
    sources: &std::collections::BTreeSet<String>,
) -> &'a str {
    if sources.is_empty() || !crate::server::voice::speech_text(text) {
        return text;
    }
    let end = boundaries(text)
        .chain([text.trim_end().len()])
        .filter(|&end| {
            text.get(..end)
                .is_some_and(|prefix| sources.contains(&source(index, prefix)))
        })
        .last()
        .unwrap_or_default();
    text.get(end..).unwrap_or_default().trim_start()
}

// Leave room for progress and the final tail in the eight-segment playback queue.
const EARLY_SENTENCES: u64 = 6;

struct Speaker {
    turn: String,
    iteration: u64,
    index: usize,
    offset: usize,
    segment: u64,
}

impl Speaker {
    fn append(&mut self, text: &str, closed: bool, ready: &mut Vec<SpeechCommitted>) {
        let ends = boundaries(text).chain(closed.then_some(text.trim_end().len()));
        for end in ends {
            if end <= self.offset || self.segment >= EARLY_SENTENCES {
                continue;
            }
            let Some(words) = text.get(self.offset..end) else {
                break;
            };
            let Some(prefix) = text.get(..end) else { break };
            let words = words.trim_start();
            let source_end = u64::try_from(prefix.encode_utf16().count()).unwrap_or_default();
            let size = u64::try_from(words.encode_utf16().count()).unwrap_or_default();
            ready.push(SpeechCommitted {
                turn_id: self.turn.clone().into(),
                position: None,
                created_at: None,
                iteration: self.iteration,
                segment_index: self.segment,
                source: source(self.index, prefix),
                block_id: format!("conversation_{}", self.index),
                phase: vis_contract::nullable::Nullable::Value(
                    BlockConversationPhase::Answer.wire().into(),
                ),
                text: words.into(),
                source_start: source_end.saturating_sub(size),
                source_end,
            });
            self.offset = end;
            self.segment = self.segment.saturating_add(1);
        }
    }

    fn read(&mut self, raw: &str, newline: bool, ready: &mut Vec<SpeechCommitted>) -> bool {
        // Only a trailing JSON string can be incomplete. Never guess its type or phase.
        let closed = raw.trim_end().ends_with('}');
        let record = if closed || newline {
            serde_json::from_str::<Record>(raw).ok()
        } else if raw.len() <= 4096 && raw.contains(['.', '!', '?', '…']) {
            serde_json::from_str::<Record>(&format!(r#"{raw}"}}"#)).ok()
        } else {
            return true;
        };
        let Some(record) = record else {
            return !newline;
        };
        let record_kind = record.kind;
        if let Some(Block::Conversation {
            phase: BlockConversationPhase::Answer,
            text,
            ..
        }) = record.block(String::new())
            && crate::server::voice::speech_text(&text)
        {
            self.append(&text, closed, ready);
            return true;
        }
        !closed || matches!(record_kind, Kind::Visual)
    }
}

pub(crate) fn stream(turn: String, iteration: u64) -> vis_engine::driver::SpeechStream {
    let mut line = String::new();
    let mut speaker = Speaker {
        turn,
        iteration,
        index: 0,
        offset: 0,
        segment: 0,
    };
    let mut length = 0_usize;
    Box::new(move |delta| {
        let mut ready = Vec::new();
        length = length.saturating_add(delta.encode_utf16().count());
        for chunk in delta.split_inclusive('\n') {
            if speaker.index >= 256 || length > 65536 || speaker.segment >= EARLY_SENTENCES {
                break;
            }
            line.push_str(chunk);
            let newline = chunk.ends_with('\n');
            let raw = line.trim_start();
            if raw.is_empty() {
                line.clear();
                continue;
            }
            if !speaker.read(raw, newline, &mut ready) {
                speaker.index = 256;
                break;
            }
            if newline {
                speaker.index = speaker.index.saturating_add(1);
                line.clear();
                speaker.offset = 0;
            }
        }
        ready
    })
}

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
    parse(&raw)
        .or_else(|| plain(&raw, BlockConversationPhase::Answer))
        .unwrap_or_else(unavailable)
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

/// Only plain words can stand in for a missing conversation record.
fn plain(raw: &str, phase: BlockConversationPhase) -> Option<Vec<Block>> {
    let text = raw.trim();
    if !crate::server::voice::speech_text(text) {
        return None;
    }
    let record = Record {
        kind: Kind::Conversation,
        phase: Some(phase),
        text: Some(text.into()),
        markdown: None,
        reason: None,
    };
    let id = block_id(0, &record)?;
    Some(vec![record.block(id)?])
}

/// A tool step can have progress without an answer. Keep visual records off the speaker.
pub(super) fn progress(raw: &str, history: &[Message]) -> Option<Vec<Block>> {
    let mut blocks =
        plain(raw, BlockConversationPhase::Progress).or_else(|| parse_records(raw, false))?;
    // A provider can prefix a new update with earlier answers relabelled as progress.
    // Only trim that prefix. An explicit repeat in a final answer must still play.
    if blocks.len() > 1 {
        let answers = history
            .iter()
            .filter(|message| message.role == Role::Assistant)
            .flat_map(|message| message.parts.iter())
            .filter_map(|part| {
                let Content::Text { text } = &part.content else {
                    return None;
                };
                Some(text.lines())
            })
            .flatten()
            .filter_map(|line| serde_json::from_str::<Record>(line).ok())
            .filter(|record| matches!(record.phase, Some(BlockConversationPhase::Answer)))
            .filter_map(|record| record.text)
            .collect::<std::collections::BTreeSet<_>>();
        let count = blocks
            .iter()
            .take_while(
                |block| matches!(block, Block::Conversation { text, .. } if answers.contains(text)),
            )
            .count();
        blocks.drain(..count);
    }
    (!blocks.is_empty()).then_some(blocks)
}

fn unavailable() -> Vec<Block> {
    let code = "presentation_unavailable";
    let message = "The spoken reply is unavailable.";
    vec![BlockError::new(code.into(), code.into(), message.into()).into()]
}

fn parse(raw: &str) -> Option<Vec<Block>> {
    parse_records(raw, true)
}

fn parse_records(raw: &str, final_reply: bool) -> Option<Vec<Block>> {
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
    if !final_reply {
        return (conversation && !answer && !silence).then_some(blocks);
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
    fn speech_survives_token_boundaries_and_skips_screen_text() {
        let raw = r#"{"type":"visual","markdown":"Screen only."}
{"type":"conversation","phase":"answer","text":"Sprawdź np. 3.14. Powiedz \"tak\"!"}
{"type":"conversation","text":"Zaż\u00f3łć.","phase":"answer"}"#;
        for split in raw.char_indices().map(|(i, _)| i) {
            let (left, right) = raw.split_at(split);
            let mut read = stream("turn".into(), 1);
            let heard: Vec<_> = read(left)
                .into_iter()
                .chain(read(right))
                .map(|part| part.text)
                .collect();
            assert_eq!(
                heard,
                ["Sprawdź np. 3.14.", "Powiedz \"tak\"!", "Zażółć."],
                "{split}"
            );
        }
    }

    #[test]
    fn speech_needs_an_explicit_safe_answer() {
        for raw in [
            r#"{"type":"conversation","text":"Maybe. Wait"#,
            r#"{"type":"conversation","phase":"progress","text":"Working."}"#,
            r#"{"type":"silence","reason":"user_requested"}"#,
            r#"{"type":"conversation","phase":"answer","text":"Read https://example.com. Next"#,
            r#"{"type":"conversation","phase":"answer","text":"Use *this*. Next"#,
        ] {
            assert!(stream("turn".into(), 1)(raw).is_empty());
        }
    }

    #[test]
    fn plain_voice_prose_has_a_spoken_answer() {
        let reply = FinalResponse {
            parts: vec![
                Content::Text {
                    text: "The test passed.".into(),
                }
                .into(),
            ]
            .into(),
            ..FinalResponse::default()
        };
        assert!(matches!(records(&reply).as_slice(), [Block::Conversation {
            phase: BlockConversationPhase::Answer, text, ..
        }] if text == "The test passed."));
    }

    #[test]
    fn tool_progress_accepts_words_and_records_but_never_reads_raw_json() {
        let line = r#"{"type":"conversation","phase":"progress","text":"Checking."}"#;
        assert_eq!(progress(line, &[]), progress("Checking.", &[]));
        assert!(progress(line, &[]).is_some());
        assert!(progress(&line.replace("progress", "answer"), &[]).is_none());
        assert!(progress(&line[..20], &[]).is_none());
        assert!(progress("See https://example.com", &[]).is_none());
        assert!(progress("Run `ls`.", &[]).is_none());
    }

    #[test]
    fn progress_omits_a_replayed_answer_before_new_words() {
        let old = r#"{"type":"conversation","phase":"answer","text":"Earlier answer."}"#;
        let new = r#"{"type":"conversation","phase":"progress","text":"Looking now."}"#;
        let repeated = format!("{}\n{new}", old.replacen("answer", "progress", 1));
        let previous = vis_engine::transcript::text_message(Role::Assistant, old);
        let blocks = progress(&repeated, &[previous]).unwrap();
        assert!(
            matches!(blocks.as_slice(), [Block::Conversation { text, .. }] if text == "Looking now.")
        );
    }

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
