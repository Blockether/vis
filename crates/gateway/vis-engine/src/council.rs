//! The first messages of a child turn.

use crate::{queue::blank, transcript::text_message};
use vis_llm_providers::canonical::{Content, Message, MessageKind, Role};

/// Start from the saved handoff only when the parent and child runtimes match.
/// The host supplies a checkpoint with old prompt parts and tail already normalized.
pub fn stable_prefix(
    parent_runtime: &str,
    child_runtime: &str,
    checkpoint: &[Message],
    own_extension: Option<Message>,
    standing: Option<&str>,
    guide: Option<(&str, &str)>,
) -> Option<Vec<Message>> {
    if parent_runtime != child_runtime || checkpoint.is_empty() {
        return None;
    }
    let n = checkpoint
        .iter()
        .take_while(|m| m.role == Role::System)
        .count();
    let (head, tail) = checkpoint.split_at_checked(n)?;
    let mut system = head.to_vec();
    if let Some((leader, child)) = guide.filter(|(leader, _)| !blank(leader)) {
        for part in system.iter_mut().flat_map(|m| &mut m.parts) {
            if let Content::Text { text } = &mut part.content {
                *text = text.replace(leader, child);
            }
        }
    }
    system.extend(own_extension);
    system.extend_from_slice(tail);
    if let Some(text) = standing.filter(|s| !blank(s)) {
        system.push(
            text_message(
                Role::User,
                format!(";; -- CURRENT-SUBAGENT-CONTEXT --\n{text}"),
            )
            .with_kind(MessageKind::ContextUpdate),
        );
    }
    Some(system)
}
