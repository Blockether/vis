//! The operations of a patch. Each one is read once, applied and written back for the clients.

use super::{
    comments::{ThreadChange, ThreadOp},
    doors::{are_ids, are_objects},
    invalid_patch,
    materialize::matches,
    node::Node,
    nonblank,
    sent::Sent,
};
use crate::ApiError;
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value, json};
use vis_contract::{
    nullable::Nullable,
    view::{LiveView, LogLevel, LogSource, Shortcut, Submission, Thread},
};

#[derive(Debug)]
pub(crate) enum Op {
    Node(NodeOp),
    Thread(ThreadOp),
    AddNode {
        node: Value,
        after: Nullable<String>,
    },
    RemoveNode(String),
    Submission(Submission),
    Shortcuts(Vec<Shortcut>),
    AgentNote(String),
    Log(LogOp),
}

/// A change of one node. Which keys it takes depends on the type of the node.
#[derive(Debug)]
pub(crate) struct NodeOp {
    pub(super) verb: Verb,
    pub(super) node_id: String,
    pub(super) fields: Map<String, Value>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Verb {
    Set,
    SetValue,
    Append,
    Remove,
    Clear,
    Replace,
}

impl Verb {
    pub(super) const fn wire(self) -> &'static str {
        match self {
            Self::Set => "set",
            Self::SetValue => "set-value",
            Self::Append => "append",
            Self::Remove => "remove",
            Self::Clear => "clear",
            Self::Replace => "replace",
        }
    }
}

impl NodeOp {
    /// The new lines of a log.
    pub(super) fn lines(&self) -> Option<&[Value]> {
        self.fields.get("lines")?.as_array().map(Vec::as_slice)
    }

    /// The tone of all new lines.
    pub(super) fn tone(&self) -> Option<&Value> {
        self.fields.get("tone")
    }

    /// The items to remove.
    pub(super) fn item_ids(&self) -> &[Value] {
        let ids = self.fields.get("item_ids").and_then(Value::as_array);
        ids.map_or(&[], Vec::as_slice)
    }
}

/// A line that an owner writes into the debug log of its app.
#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct LogOp {
    pub(super) level: LogLevel,
    pub(super) message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) detail: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    source: Option<LogSource>,
}

impl Op {
    pub(super) fn node(
        verb: Verb,
        node_id: &str,
        fields: impl IntoIterator<Item = (&'static str, Value)>,
    ) -> Self {
        let fields = fields.into_iter().map(|(key, value)| (key.into(), value));
        Self::Node(NodeOp {
            verb,
            node_id: node_id.to_owned(),
            fields: fields.collect(),
        })
    }

    /// The new state of a whole thread.
    pub(super) fn thread(node_id: &str, thread: Thread) -> Self {
        Self::Thread(ThreadOp {
            node_id: node_id.to_owned(),
            change: ThreadChange::Whole(thread),
        })
    }

    /// The node that the operation writes.
    pub(super) fn written(&self) -> Option<&str> {
        match self {
            Self::Node(op) => Some(&op.node_id),
            Self::Thread(op) => Some(&op.node_id),
            Self::AddNode { node, .. } => Node::new(node).id(),
            Self::RemoveNode(_)
            | Self::Submission(_)
            | Self::Shortcuts(_)
            | Self::AgentNote(_)
            | Self::Log(_) => None,
        }
    }

    pub(crate) fn read(row: Value) -> Result<Self, ApiError> {
        let Some(name) = row.get("op").and_then(Value::as_str).map(str::to_owned) else {
            return Err(invalid_patch("op must name a patch operation"));
        };
        // A new node gets its defaults before its check.
        let is_valid = name == "add-node" || matches("live_op", &row);
        let op = if is_valid { Self::of(&name, row) } else { None };
        op.ok_or_else(|| invalid_patch(format!("invalid {name} operation")))
    }

    fn of(name: &str, row: Value) -> Option<Self> {
        let verb = match name {
            "set" => Verb::Set,
            "set-value" => Verb::SetValue,
            "append" => Verb::Append,
            "remove" => Verb::Remove,
            "clear" => Verb::Clear,
            "replace" => Verb::Replace,
            "thread" => return ThreadOp::read(row).map(Self::Thread),
            _ => return Self::of_view(name, row),
        };
        let Value::Object(mut fields) = row else {
            return None;
        };
        fields.shift_remove("op");
        let Some(Value::String(node_id)) = fields.shift_remove("node_id") else {
            return None;
        };
        Some(Self::Node(NodeOp {
            verb,
            node_id,
            fields,
        }))
    }

    /// An operation on the view itself.
    fn of_view(name: &str, row: Value) -> Option<Self> {
        #[derive(Deserialize)]
        #[serde(deny_unknown_fields)]
        struct AddNode {
            #[serde(rename = "op")]
            _op: String,
            node_spec: Map<String, Value>,
            #[serde(default)]
            after: Nullable<String>,
        }
        #[derive(Deserialize)]
        struct RemoveNode {
            node_id: String,
        }
        #[derive(Deserialize)]
        struct AddSubmission {
            submission: Submission,
        }
        #[derive(Deserialize)]
        struct SetShortcuts {
            shortcuts: Vec<Shortcut>,
        }
        #[derive(Deserialize)]
        struct SetNote {
            text: String,
        }
        Some(match name {
            "add-node" => {
                let AddNode {
                    node_spec, after, ..
                } = read(row)?;
                if after.value().is_some_and(|id| id.trim().is_empty()) {
                    return None;
                }
                let node = Value::Object(node_spec);
                Self::AddNode { node, after }
            }
            "remove-node" => Self::RemoveNode(read::<RemoveNode>(row)?.node_id),
            "submission" => Self::Submission(read::<AddSubmission>(row)?.submission),
            "shortcuts" => Self::Shortcuts(read::<SetShortcuts>(row)?.shortcuts),
            "agent-note" => Self::AgentNote(read::<SetNote>(row)?.text),
            "log" => Self::Log(read(row)?),
            _ => return None,
        })
    }

    /// A receipt that a client can show.
    pub(super) fn submission(row: Submission) -> Result<Self, ApiError> {
        if matches("submission", &json!(row)) {
            Ok(Self::Submission(row))
        } else {
            Err(invalid_patch("invalid submission operation"))
        }
    }

    pub(super) fn into_wire(self) -> Value {
        match self {
            Self::Node(NodeOp {
                verb,
                node_id,
                fields,
            }) => {
                let mut op = Map::new();
                op.insert("op".into(), verb.wire().into());
                op.insert("node_id".into(), node_id.into());
                op.extend(fields);
                Value::Object(op)
            }
            Self::Thread(ThreadOp { node_id, change }) => {
                let thread = change;
                json!(ViewOp::Thread { node_id, thread })
            }
            Self::AddNode { node, after } => json!(ViewOp::AddNode {
                node_spec: node,
                after,
            }),
            Self::RemoveNode(node_id) => json!(ViewOp::RemoveNode { node_id }),
            Self::Submission(submission) => json!(ViewOp::Submission { submission }),
            Self::Shortcuts(shortcuts) => json!(ViewOp::Shortcuts { shortcuts }),
            Self::AgentNote(text) => json!(ViewOp::AgentNote { text }),
            Self::Log(line) => json!(ViewOp::Log(line)),
        }
    }
}

/// An operation on a thread or on the view itself, as clients read it.
#[derive(Serialize)]
#[serde(tag = "op", rename_all = "kebab-case")]
enum ViewOp {
    Thread {
        node_id: String,
        thread: ThreadChange,
    },
    AddNode {
        node_spec: Value,
        #[serde(skip_serializing_if = "Nullable::is_absent")]
        after: Nullable<String>,
    },
    RemoveNode {
        node_id: String,
    },
    Submission {
        submission: Submission,
    },
    Shortcuts {
        shortcuts: Vec<Shortcut>,
    },
    AgentNote {
        text: String,
    },
    Log(LogOp),
}

fn read<T: DeserializeOwned>(row: Value) -> Option<T> {
    serde_json::from_value(row).ok()
}

/// What an owner sends to change its view.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct PatchBody {
    pub(crate) nodes: Sent<Vec<Value>>,
    pub(crate) ops: Sent<Vec<Value>>,
    pub(crate) validators: Sent<Vec<String>>,
}

impl PatchBody {
    pub(super) fn nodes(nodes: Sent<Vec<Value>>) -> Self {
        Self {
            nodes,
            ..Self::default()
        }
    }

    /// The bounds of an SDK request: nodes or operations, and not both.
    pub(crate) fn is_strict(&self) -> bool {
        let has_ops = self.ops.value().is_some_and(|ops| !ops.is_empty());
        are_ids(&self.validators)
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
        let old = view.nodes.iter().filter_map(|node| Node::new(node).id());
        let old = old.map(|id| Op::RemoveNode(id.to_owned()));
        let new = nodes.into_iter().map(|node| Op::AddNode {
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
