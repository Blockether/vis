//! Child turn decisions over facts from the Council store.

use crate::{queue::blank, transcript::text_message};
use vis_llm_providers::canonical::{Content, Message, MessageKind, Role};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ChildBudget {
    claimed_in_turn: bool,
    gave_handoff: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Claim {
    Ordinary,
    Charged,
    Handoff,
    Refused { mark_budget_limited: bool },
}

/// The host supplies the result of its guarded durable claim and refreshed status.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ClaimFacts {
    pub is_child: bool,
    pub enabled: bool,
    pub durable_claim: bool,
    pub exhausted: bool,
    pub cancelled: bool,
    pub budget_limited: bool,
}

impl ChildBudget {
    pub fn decide(&mut self, facts: ClaimFacts) -> Claim {
        if !facts.is_child {
            return Claim::Ordinary;
        }
        if facts.enabled && facts.durable_claim {
            self.claimed_in_turn = true;
            self.gave_handoff = false;
            return Claim::Charged;
        }
        if facts.enabled
            && facts.exhausted
            && !facts.cancelled
            && !facts.budget_limited
            && self.claimed_in_turn
            && !self.gave_handoff
        {
            self.gave_handoff = true;
            return Claim::Handoff;
        }
        Claim::Refused {
            mark_budget_limited: facts.enabled && facts.exhausted && !facts.cancelled,
        }
    }
}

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
