//! Changed rules. The old ones stay at the start of the request, so the provider still has
//! the conversation in its cache. A message after the old conversation names the changes.

use super::{same, same_messages};
use crate::{request_health::estimate_message, transcript::text_message};
use std::borrow::Cow;
use vis_llm_providers::canonical::{Content, Message, MessageKind, Role};

const CHANGED: &str = "The instructions at the start of this conversation changed. Follow the new ones: a line with `-` is gone, a line with `+` is new, all other lines stay. This list replaces each earlier list of changes.";
const RESTORED: &str = "The instructions at the start of this conversation apply again as they are there. Ignore each earlier list of changes.";

/// The rules changed, and it costs less to send the whole request again.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct TooLong;

/// The message that the model needs after `kept`, the old messages that are sent again.
/// Each one names the whole difference to `sent`, so a fold can take an earlier one away.
pub(super) fn news(
    sent: &[Message],
    rules: &[Message],
    kept: &[Cow<'_, Message>],
) -> Result<Option<Message>, TooLong> {
    let is_same = same_messages(sent, rules);
    let mut told = kept
        .iter()
        .rev()
        .filter(|m| m.parts.kind() == Some(MessageKind::RulesUpdate));
    let last = told.next();
    if is_same && last.is_none() {
        return Ok(None);
    }
    let text = if is_same {
        RESTORED.to_owned()
    } else {
        let (old, new) = (text(sent), text(rules));
        let changes = similar::TextDiff::from_lines(&old, &new)
            .unified_diff()
            .context_radius(1)
            .missing_newline_hint(false)
            .to_string();
        format!(
            "{CHANGED}\n<instruction-changes>\n{}\n</instruction-changes>",
            changes.trim_end()
        )
    };
    let news = text_message(Role::User, text).with_kind(MessageKind::RulesUpdate);
    if last.is_some_and(|last| same(last, &news)) {
        return Ok(None);
    }
    let size: u64 = kept.iter().map(|message| estimate_message(message)).sum();
    if estimate_message(&news) >= size {
        return Err(TooLong);
    }
    Ok(Some(news))
}

/// The old rules with the cache marks of the new ones.
pub(super) fn marked(sent: &[Message], rules: &[Message]) -> Vec<Message> {
    let mut out = sent.to_vec();
    for (at, message) in rules.iter().enumerate() {
        let Some(ttl) = message.parts.iter().find_map(|part| part.cache) else {
            continue;
        };
        let at = at.min(out.len().saturating_sub(1));
        let last = out.get_mut(at).and_then(|m| m.parts.cache_marks().last());
        if let Some((_, mark)) = last {
            *mark = Some(ttl);
        }
    }
    out
}

fn text(rules: &[Message]) -> String {
    let mut out = String::new();
    for part in rules.iter().flat_map(|message| &message.parts) {
        if let Content::Text { text } = &part.content {
            out.push_str(text);
            out.push('\n');
        }
    }
    out
}
