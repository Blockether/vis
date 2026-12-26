//! Save the messages of a checkpoint. A media part is saved as its digest: the bytes are in
//! the store already, and the history of the next request brings them.

use super::replay::digest;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use vis_llm_providers::canonical::{Message, ReplayMarks};

#[derive(Serialize, Deserialize)]
struct Saved {
    message: Message,
    #[serde(default)]
    marks: ReplayMarks,
}

pub(super) fn serialize<S: Serializer>(messages: &[Message], out: S) -> Result<S::Ok, S::Error> {
    out.collect_seq(messages.iter().map(|message| {
        let mut message = message.clone();
        if message.parts.iter().any(|p| digest(&p.content).is_some()) {
            for part in &mut message.parts {
                if let Some(content) = digest(&part.content) {
                    part.content = content;
                }
            }
        }
        Saved {
            marks: message.parts.replay_marks(),
            message,
        }
    }))
}

pub(super) fn deserialize<'de, D: Deserializer<'de>>(row: D) -> Result<Vec<Message>, D::Error> {
    let rows = Vec::<Saved>::deserialize(row)?;
    Ok(rows
        .into_iter()
        .map(|Saved { mut message, marks }| {
            message.parts.restore_marks(marks);
            message
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::super::{Checkpoint, Namespace, replay};
    use crate::transcript::text_message;
    use vis_llm_providers::canonical::{Content, Message, MessageKind, Role, Route};

    #[test]
    fn a_saved_request_keeps_its_marks_and_the_digest_of_its_media() {
        let mut picture = text_message(Role::User, "look").with_kind(MessageKind::UserRequest);
        let url = "data:image/png;base64,iVBORw0KGgo=".to_owned();
        picture
            .parts
            .push(Content::Image { url, detail: None }.into());
        picture.parts.mark_upload_turn(3);
        let mut result = Message::new(
            Role::User,
            vec![
                Content::ToolResult {
                    id: "c".into(),
                    text: "output".into(),
                    is_error: false,
                }
                .into(),
            ],
        );
        result.parts.mark_result_scope(3, 7);
        let mut update = text_message(Role::User, "update");
        update.parts.mark_context(5);
        let messages = vec![text_message(Role::System, "rules"), picture, result, update];
        let sent = Checkpoint {
            route: Route {
                provider: "anthropic".into(),
                model: "model".into(),
            },
            context: Namespace::from_material("route", "tools"),
            at_ms: 5,
            messages,
            ends: vec![2, 4],
        };
        let row = serde_json::to_value(&sent).unwrap();
        assert!(!row.to_string().contains("iVBORw0KGgo"));
        let saved: Checkpoint = serde_json::from_value(row).unwrap();
        for (old, new) in saved.messages.iter().zip(&sent.messages) {
            assert_eq!(old.parts.replay_marks(), new.parts.replay_marks());
        }
        assert_eq!(saved.shared(&sent.messages), sent.messages.len());
        assert!(replay::is_same_history(
            &sent.messages[1..2],
            &sent.messages[1..2]
        ));
    }
}
