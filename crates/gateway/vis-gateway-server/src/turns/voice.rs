//! A voice reply is a sequence of typed screen and speech records.

use serde_json::{Value, json};
use vis_engine::queue::{Deliver, QueueEdit};
use vis_llm_providers::canonical::{Content, FinalResponse};

impl super::NativeTurns {
    /// Mark only this voice input, and only while its owned turn still runs.
    pub(crate) async fn steer_voice(&self, sid: &str, active: &str, queued: &str, key: &str) {
        let state = self.session(sid);
        let mut slot = state.lock().await;
        let mut queue = slot.queue.clone();
        if queue.running() != Some(active)
            || !queue
                .get(queued)
                .is_some_and(|turn| turn.input.idempotency_key.as_deref() == Some(key))
        {
            return;
        }
        let edit = QueueEdit {
            deliver: Some(Deliver::NextIteration),
            ..Default::default()
        };
        let Ok(events) = queue.edit(queued, edit, self.wall_ms()) else {
            return;
        };
        if self
            .commit_queue(sid, &queue, None, Vec::new())
            .await
            .is_ok()
        {
            slot.queue = queue;
            let _ = self.effects(sid, events).await;
        }
    }
}

pub(super) const PROMPT: &str = "This is a hands-free conversation with a screen. Output JSON lines, not ordinary prose. \
Keep spoken replies to one or two short sentences. Use the screen for detail only when needed. \
Speech transcripts can be wrong or cut off. Do not guess missing words or treat a fragment as agreement. \
If the transcript sounds like a decision or a change of direction, briefly repeat what you heard and wait for explicit confirmation before acting on it. \
If you cannot tell what the user meant, ask one focused question instead. \
When asking for confirmation or clarification, give only that question: do not call tools for the proposed action or draft a plan. \
Use one complete object per line, with no ID or code fence. End each record with a newline. \
For conversation use {\"type\":\"conversation\",\"text\":\"Your words\",\"phase\":\"answer\"}. \
The same text is displayed and spoken. It must be plain text, at most 400 characters. Do not include code, links, Markdown, secrets or reasoning. \
Use phase progress for verified progress. Every final reply must have an answer, even after progress. \
For the screen only use {\"type\":\"visual\",\"markdown\":\"Screen content\"}. \
If the user requests silence, use {\"type\":\"silence\",\"reason\":\"user_requested\"} instead of conversation. Never combine silence and conversation. \
Use at most 65536 characters and 256 records. Do not repeat earlier speech. Keep all tool permissions and approvals unchanged.";

pub(super) fn records(reply: &FinalResponse) -> Vec<Value> {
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

fn unavailable() -> Vec<Value> {
    vec![
        json!({"type": "error", "id": "presentation_unavailable", "code": "presentation_unavailable", "message": "The spoken reply is unavailable."}),
    ]
}

fn parse(raw: &str) -> Option<Vec<Value>> {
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
        let mut block: Value = serde_json::from_str(line).ok()?;
        let object = block.as_object()?;
        match (block["type"].as_str()?, object.len()) {
            ("conversation", 3) => {
                let text = block["text"].as_str()?;
                if !crate::server::voice::speech_text(text) {
                    return None;
                }
                match block["phase"].as_str()? {
                    "answer" => answer = true,
                    "progress" => (),
                    _ => return None,
                }
                conversation = true;
            }
            ("visual", 2)
                if block["markdown"]
                    .as_str()
                    .is_some_and(|s| !s.trim().is_empty()) => {}
            ("silence", 2) if block["reason"] == "user_requested" => silence = true,
            _ => return None,
        }
        let sorted: std::collections::BTreeMap<_, _> = object.iter().collect();
        let canonical = format!("{index}:{}", serde_json::to_string(&sorted).ok()?);
        let mut bytes = md5::compute(canonical).0;
        bytes[6] = (bytes[6] & 15) | 48;
        bytes[8] = (bytes[8] & 63) | 128;
        let uuid = u128::from_be_bytes(bytes);
        block["id"] = json!(format!(
            "presentation_{index}_{:08x}-{:04x}-{:04x}-{:04x}-{:012x}",
            uuid >> 96,
            (uuid >> 80) as u16,
            (uuid >> 64) as u16,
            (uuid >> 48) as u16,
            uuid & 0x0000_ffff_ffff_ffff
        ));
        blocks.push(block);
    }
    (answer && !silence || silence && !conversation).then_some(blocks)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn final_reply_must_have_safe_speech_or_explicit_silence() {
        let answer = r#"{"type":"conversation","phase":"answer","text":"The check passed."}"#;
        let first = parse(answer).unwrap();
        assert_eq!(
            first[0]["id"],
            "presentation_0_fcf4c07c-f296-35ff-8aba-ca0eb9c88a3d"
        );
        assert_eq!(parse(answer).unwrap(), first);
        vis_testkit::validate_schema("content.json", "block", &first[0]).unwrap();
        assert!(parse(&answer.replace("answer", "progress")).is_none());
        assert!(parse(&answer.replace("The check passed.", "The result is `true`. ")).is_none());
        let silence = r#"{"type":"silence","reason":"user_requested"}"#;
        assert!(parse(silence).is_some());
        assert!(parse(&format!("{answer}\n{silence}")).is_none());
    }
}
