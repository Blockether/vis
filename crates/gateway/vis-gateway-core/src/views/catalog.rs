//! The node types of the contract, and what an operation can change in them.

use super::ops::Verb;
use crate::rules::{Fields, Rule, Shape};

/// The form of the nodes of the type `kind`.
pub(super) fn component(kind: &str) -> Option<&'static Rule> {
    Shape::Component.form()?.one_of.of_type(kind)
}

/// The fields of such a node.
pub(super) fn component_fields(kind: &str) -> Option<&'static Fields> {
    Some(component(kind)?.form()?.fields())
}

/// The keys of a node of the type `kind` that the contract lets an operation change.
pub(super) fn patch_targets(op: Verb, kind: &str) -> Option<&'static [String]> {
    let targets = Shape::LiveOp.form()?.targets.as_ref()?;
    let kinds = match op {
        Verb::Set => &targets.set,
        Verb::SetValue => &targets.set_value,
        Verb::Append => &targets.append,
        Verb::Remove => &targets.remove,
        Verb::Clear => &targets.clear,
        Verb::Replace => &targets.replace,
    };
    kinds.get(kind).map(Vec::as_slice)
}
