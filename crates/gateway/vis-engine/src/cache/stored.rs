//! Save the messages of a checkpoint. A media part is saved as its digest: the bytes are in
//! the store already, and the history of the next request brings them.

use super::replay::{digest, media};
use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{SeqAccess, Visitor},
};
use std::{borrow::Cow, fmt};
use vis_llm_providers::canonical::{Message, ReplayMarks};

#[derive(Serialize, Deserialize)]
struct Saved<'a> {
    message: Cow<'a, Message>,
    #[serde(default)]
    marks: ReplayMarks,
}

impl<'a> From<&'a Message> for Saved<'a> {
    fn from(message: &'a Message) -> Self {
        let marks = message.parts.replay_marks();
        let mut message = Cow::Borrowed(message);
        if message.parts.iter().any(|p| media(&p.content).is_some()) {
            let parts = message.to_mut().parts.iter_mut();
            parts.for_each(|part| digest(&mut part.content));
        }
        Self { message, marks }
    }
}

pub(super) fn serialize<S: Serializer>(messages: &[Message], out: S) -> Result<S::Ok, S::Error> {
    out.collect_seq(messages.iter().map(Saved::from))
}

pub(super) fn deserialize<'de, D: Deserializer<'de>>(row: D) -> Result<Vec<Message>, D::Error> {
    row.deserialize_seq(Messages)
}

struct Messages;

impl<'de> Visitor<'de> for Messages {
    type Value = Vec<Message>;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("the messages of a checkpoint")
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut rows: A) -> Result<Self::Value, A::Error> {
        let mut messages = Vec::new();
        while let Some(Saved { message, marks }) = rows.next_element()? {
            let mut message = message.into_owned();
            message.parts.restore_marks(marks);
            messages.push(message);
        }
        Ok(messages)
    }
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
