//! The node types of the contract, and what an operation can change in them.

use crate::rules::{Fields, Rule, Shape};
use vis_contract::view::LiveOpWord;

/// The form of the nodes of the type `kind`.
pub(super) fn component(kind: &str) -> Option<&'static Rule> {
    Shape::Component.form()?.one_of.of_type(kind)
}

/// The fields of such a node.
pub(super) fn component_fields(kind: &str) -> Option<&'static Fields> {
    Some(component(kind)?.form()?.fields())
}

/// The keys of a node of the type `kind` that the contract lets an operation change.
pub(super) fn patch_targets(op: LiveOpWord, kind: &str) -> Option<&'static [String]> {
    let targets = Shape::LiveOp.form()?.targets.as_ref()?;
    let kinds = match op {
        LiveOpWord::Set => &targets.set,
        LiveOpWord::SetValue => &targets.set_value,
        LiveOpWord::Append => &targets.append,
        LiveOpWord::Remove => &targets.remove,
        LiveOpWord::Clear => &targets.clear,
        LiveOpWord::Replace => &targets.replace,
        LiveOpWord::AddNode
        | LiveOpWord::RemoveNode
        | LiveOpWord::Thread
        | LiveOpWord::Submission
        | LiveOpWord::Shortcuts
        | LiveOpWord::AgentNote
        | LiveOpWord::Log => return None,
    };
    kinds.get(kind).map(Vec::as_slice)
}
