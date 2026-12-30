//! The operations of a patch. Each one is read once and applied. A client gets it whole.

use super::{
    doors::{are_ids, are_objects},
    invalid_patch, nonblank,
    sent::Sent,
};
use crate::{ApiError, rules::Shape};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use vis_contract::{
    foreign,
    nullable::Nullable,
    view::{
        ClientOp, InputValue, LiveOp, LiveOpRemove, LiveOpRemoveNode, LiveOpSet, LiveOpSetValue,
        LiveOpSubmission, LiveOpWord, LiveView, Submission, Thread,
    },
};

#[derive(Debug)]
pub(crate) enum Op {
    /// A new node as its owner sent it. It gets its defaults before its check.
    NewNode {
        node: Value,
        after: Nullable<String>,
    },
    /// The new state of a whole thread, from this gateway.
    Thread {
        node_id: String,
        thread: Thread,
    },
    Live(LiveOp),
}

impl Op {
    /// The new state of a whole thread.
    pub(super) fn thread(node_id: &str, thread: Thread) -> Self {
        let node_id = node_id.to_owned();
        Self::Thread { node_id, thread }
    }

    /// A new value of an input. `null` gives its default back.
    pub(super) fn value(node_id: &str, value: Option<InputValue>) -> Self {
        let node_id = node_id.to_owned();
        Self::Live(LiveOp::SetValue(LiveOpSetValue { node_id, value }.into()))
    }

    pub(super) fn set(op: LiveOpSet) -> Self {
        Self::Live(LiveOp::Set(op.into()))
    }

    /// Remove the item `id` of a node.
    pub(super) fn remove(node_id: &str, id: String) -> Self {
        let node_id = node_id.to_owned();
        let item_ids = vec![id];
        Self::Live(LiveOp::Remove(LiveOpRemove { node_id, item_ids }.into()))
    }

    pub(crate) fn read(row: Value) -> Result<Self, ApiError> {
        #[derive(Deserialize)]
        #[serde(deny_unknown_fields)]
        struct NewNode {
            #[serde(rename = "op")]
            _op: String,
            node_spec: Map<String, Value>,
            #[serde(default)]
            after: Nullable<String>,
        }
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Named {
            #[serde(deserialize_with = "foreign::string")]
            op: Option<String>,
        }
        let Some(name) = foreign::view::<Named>(&row).op else {
            return Err(invalid_patch("op must name a patch operation"));
        };
        let op = if LiveOpWord::from_wire(&name) == Some(LiveOpWord::AddNode) {
            let new = serde_json::from_value(row).ok();
            let is_named =
                |new: &NewNode| new.after.value().is_none_or(|id| nonblank(id).is_some());
            new.filter(is_named).map(|new| Self::NewNode {
                node: Value::Object(new.node_spec),
                after: new.after,
            })
        } else if Shape::LiveOp.fits(&row) {
            serde_json::from_value(row).ok().map(Self::Live)
        } else {
            None
        };
        op.ok_or_else(|| invalid_patch(format!("invalid {name} operation")))
    }

    /// A receipt that a client can show.
    pub(super) fn submission(row: Submission) -> Result<Self, ApiError> {
        if Shape::Submission.fits(&json!(row)) {
            let submission = LiveOpSubmission { submission: row };
            Ok(Self::Live(LiveOp::Submission(submission.into())))
        } else {
            Err(invalid_patch("invalid submission operation"))
        }
    }
}

/// The node that an operation wrote.
pub(super) fn written(op: &ClientOp) -> Option<&str> {
    let op = match op {
        ClientOp::LiveTable(op) => return Some(&op.node_id),
        ClientOp::LiveOp(op) => &**op,
    };
    Some(match op {
        LiveOp::Set(op) => &op.node_id,
        LiveOp::SetValue(op) => &op.node_id,
        LiveOp::Append(op) => &op.node_id,
        LiveOp::Remove(op) => &op.node_id,
        LiveOp::Clear(op) => &op.node_id,
        LiveOp::Replace(op) => &op.node_id,
        LiveOp::Thread(op) => &op.node_id,
        LiveOp::AddNode(op) => op.node_spec.id(),
        LiveOp::RemoveNode(_)
        | LiveOp::Submission(_)
        | LiveOp::Shortcuts(_)
        | LiveOp::AgentNote(_)
        | LiveOp::Log(_) => return None,
    })
}

/// What an owner sends to change its view.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct PatchBody {
    pub(crate) nodes: Sent<Vec<Value>>,
    pub(crate) ops: Sent<Vec<Value>>,
    pub(crate) validators: Sent<Vec<String>>,
    /// The keys that a patch does not have.
    #[serde(flatten)]
    others: BTreeMap<String, IgnoredAny>,
}

impl PatchBody {
    pub(super) fn nodes(nodes: Sent<Vec<Value>>) -> Self {
        Self {
            nodes,
            ..Self::default()
        }
    }

    pub(super) fn ops(ops: Sent<Vec<Value>>) -> Self {
        Self {
            ops,
            ..Self::default()
        }
    }

    /// The bounds of an SDK request: nodes or operations, and not both.
    pub(crate) fn is_strict(&self) -> bool {
        let has_ops = self.ops.value().is_some_and(|ops| !ops.is_empty());
        self.others.is_empty()
            && are_ids(&self.validators)
            && (self.ops.is_absent() && are_objects(&self.nodes)
                || self.nodes.is_absent() && has_ops)
    }
}

#[derive(Debug)]
pub(crate) struct Patch {
    change: Change,
    pub(super) validators: Option<Vec<String>>,
}

#[derive(Debug)]
enum Change {
    /// The whole new node list.
    Nodes(Vec<Value>),
    Ops(Vec<Op>),
}

impl Patch {
    pub(crate) fn read(body: PatchBody) -> Result<Self, ApiError> {
        let validators = validators(body.validators)?;
        let change = match (body.nodes.into_value(), body.ops.into_value()) {
            (Some(nodes), _) => Change::Nodes(nodes),
            (None, Some(rows)) => {
                let ops: Result<Vec<_>, _> = rows.into_iter().map(Op::read).collect();
                Change::Ops(ops?)
            }
            (None, None) => return Err(invalid_patch("a patch needs ops")),
        };
        Ok(Self { change, validators })
    }

    pub(super) fn into_ops(self, view: &LiveView) -> Vec<Op> {
        let nodes = match self.change {
            Change::Ops(ops) => return ops,
            Change::Nodes(nodes) => nodes,
        };
        let old = view.nodes.iter().map(|node| {
            let node_id = node.id().to_owned();
            Op::Live(LiveOp::RemoveNode(LiveOpRemoveNode { node_id }.into()))
        });
        let new = nodes.into_iter().map(|node| Op::NewNode {
            node,
            after: Nullable::Absent,
        });
        old.chain(new).collect()
    }
}

/// The ids of the inputs that the owner checks before a submission.
pub(super) fn validators(sent: Sent<Vec<String>>) -> Result<Option<Vec<String>>, ApiError> {
    if sent.is_empty() {
        return Ok(None);
    }
    let ids = sent.into_value().filter(|ids| ids.len() <= 64);
    let ids = ids.and_then(|ids| {
        let ids = ids.iter().map(|id| nonblank(id).map(str::to_owned));
        ids.collect::<Option<Vec<_>>>()
    });
    match ids {
        Some(ids) => Ok(Some(ids)),
        None => Err(invalid_patch(
            "validators must name at most 64 validator ids",
        )),
    }
}
