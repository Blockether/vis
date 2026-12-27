//! A2A v1.0.0: POST /message:send, POST /tasks/{id}:cancel, and SSE data objects.
//! This fixture assumes local Vis metadata and an existing remote task binding.
//! It does not negotiate extensions or handle foreign metadata or chunked artifacts.
//! See https://github.com/a2aproject/A2A/blob/v1.0.0/specification/a2a.proto

use super::{Operation, Part, State};
use serde::{Deserialize, Serialize};
use serde_json::Value;

const CONVERSATION: &str = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";
const TASK: &str = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb";
const AGENT: &str = "cccccccccccccccccccccccccccccccc";
// The adapter binds server-assigned IDs after SendMessage. They are not Vis IDs.
const REMOTE_TASK: &str = "remote-task-7";
const REMOTE_CONTEXT: &str = "remote-context-3";
const ARTIFACT: &str = "remote-artifact-5";

const STATES: [(State, &str); 6] = [
    (State::Accepted, "TASK_STATE_SUBMITTED"),
    (State::Running, "TASK_STATE_WORKING"),
    (State::Completed, "TASK_STATE_COMPLETED"),
    (State::Failed, "TASK_STATE_FAILED"),
    (State::Canceled, "TASK_STATE_CANCELED"),
    (State::Rejected, "TASK_STATE_REJECTED"),
];

#[derive(Debug, PartialEq)]
struct Mention {
    message: String,
    conversation: String,
    operation: Operation,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct VisIds {
    message_id: String,
    conversation_id: String,
    task_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    agent_id: Option<String>,
}

#[derive(Deserialize, Serialize)]
struct Metadata {
    vis: VisIds,
}

#[derive(Deserialize, Serialize)]
struct Text {
    text: String,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct Message {
    message_id: String,
    role: String,
    parts: Vec<Text>,
    metadata: Metadata,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct Update<T> {
    task_id: String,
    context_id: String,
    metadata: Metadata,
    #[serde(flatten)]
    event: T,
}

#[derive(Deserialize, Serialize)]
struct Status {
    state: String,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct Artifact {
    artifact_id: String,
    parts: Vec<Text>,
}

#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum Wire {
    Send {
        message: Message,
    },
    // Fixture wrapper: HTTP path and body are separate on the wire.
    Cancel {
        path: String,
        body: CancelBody,
    },
    Status {
        #[serde(rename = "statusUpdate")]
        update: Update<StatusEvent>,
    },
    Result {
        #[serde(rename = "artifactUpdate")]
        update: Update<ArtifactEvent>,
    },
}

#[derive(Deserialize, Serialize)]
struct CancelBody {
    metadata: Metadata,
}

#[derive(Deserialize, Serialize)]
struct StatusEvent {
    status: Status,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
struct ArtifactEvent {
    artifact: Artifact,
    last_chunk: bool,
}

impl<T> Update<T> {
    fn new(metadata: Metadata, event: T) -> Self {
        Self {
            task_id: REMOTE_TASK.into(),
            context_id: REMOTE_CONTEXT.into(),
            metadata,
            event,
        }
    }

    fn into_vis(self) -> (VisIds, T) {
        assert_eq!(self.task_id, REMOTE_TASK);
        assert_eq!(self.context_id, REMOTE_CONTEXT);
        (self.metadata.vis, self.event)
    }
}

fn text_parts(parts: &[Part]) -> Vec<Text> {
    parts
        .iter()
        .map(|Part::Text(text)| Text { text: text.clone() })
        .collect()
}

fn vis_parts(parts: Vec<Text>) -> Vec<Part> {
    parts
        .into_iter()
        .map(|part| Part::Text(part.text))
        .collect()
}

fn cancel_path() -> String {
    format!("/tasks/{REMOTE_TASK}:cancel")
}

fn to_a2a(mention: &Mention) -> Wire {
    let metadata = |task: &str, agent_id| Metadata {
        vis: VisIds {
            message_id: mention.message.clone(),
            conversation_id: mention.conversation.clone(),
            task_id: task.into(),
            agent_id,
        },
    };
    match &mention.operation {
        Operation::Request { task, agent, parts } => Wire::Send {
            message: Message {
                message_id: mention.message.clone(),
                role: "ROLE_USER".into(),
                parts: text_parts(parts),
                metadata: metadata(task, Some(agent.clone())),
            },
        },
        Operation::Status { task, state } => Wire::Status {
            update: Update::new(
                metadata(task, None),
                StatusEvent {
                    status: Status {
                        state: STATES
                            .iter()
                            .find(|pair| pair.0 == *state)
                            .unwrap()
                            .1
                            .into(),
                    },
                },
            ),
        },
        Operation::Cancel { task } => Wire::Cancel {
            path: cancel_path(),
            body: CancelBody {
                metadata: metadata(task, None),
            },
        },
        Operation::Result { task, parts } => Wire::Result {
            update: Update::new(
                metadata(task, None),
                ArtifactEvent {
                    artifact: Artifact {
                        artifact_id: ARTIFACT.into(),
                        parts: text_parts(parts),
                    },
                    last_chunk: true,
                },
            ),
        },
        Operation::Chat { .. } | Operation::Receipt { .. } => unreachable!("not a mention"),
    }
}

fn from_a2a(wire: Wire) -> Mention {
    let (ids, operation) = match wire {
        Wire::Send { message } => {
            let mut ids = message.metadata.vis;
            assert_eq!(message.role, "ROLE_USER");
            assert_eq!(message.message_id, ids.message_id);
            let operation = Operation::Request {
                task: ids.task_id.clone(),
                agent: ids.agent_id.take().unwrap(),
                parts: vis_parts(message.parts),
            };
            (ids, operation)
        }
        Wire::Cancel { path, body } => {
            assert_eq!(path, cancel_path());
            let ids = body.metadata.vis;
            let operation = Operation::Cancel {
                task: ids.task_id.clone(),
            };
            (ids, operation)
        }
        Wire::Status { update } => {
            let (ids, event) = update.into_vis();
            let state = STATES
                .iter()
                .find(|pair| pair.1 == event.status.state)
                .unwrap()
                .0;
            let operation = Operation::Status {
                task: ids.task_id.clone(),
                state,
            };
            (ids, operation)
        }
        Wire::Result { update } => {
            let (ids, event) = update.into_vis();
            assert!(event.last_chunk);
            assert_eq!(event.artifact.artifact_id, ARTIFACT);
            let operation = Operation::Result {
                task: ids.task_id.clone(),
                parts: vis_parts(event.artifact.parts),
            };
            (ids, operation)
        }
    };
    assert!(ids.agent_id.is_none());
    Mention {
        message: ids.message_id,
        conversation: ids.conversation_id,
        operation,
    }
}

#[test]
fn a2a_mentions_roundtrip() {
    // Independent golden bodies. Status examples are alternatives, not one task timeline.
    let examples: [Value; 9] = serde_json::from_str(include_str!(
        "../../../../../contract/fixtures/federation-a2a.json"
    ))
    .unwrap();
    let task = || TASK.to_owned();
    let operations = [
        Operation::Request {
            task: task(),
            agent: AGENT.into(),
            parts: vec![
                Part::Text("Check the sample.".into()),
                Part::Text("Line 2: λ".into()),
            ],
        },
        Operation::Status {
            task: task(),
            state: State::Accepted,
        },
        Operation::Status {
            task: task(),
            state: State::Running,
        },
        Operation::Status {
            task: task(),
            state: State::Completed,
        },
        Operation::Status {
            task: task(),
            state: State::Failed,
        },
        Operation::Status {
            task: task(),
            state: State::Canceled,
        },
        Operation::Status {
            task: task(),
            state: State::Rejected,
        },
        Operation::Cancel { task: task() },
        Operation::Result {
            task: task(),
            parts: vec![
                Part::Text("Sample passed.\n".into()),
                Part::Text("Count: 2".into()),
            ],
        },
    ];
    for (index, (operation, example)) in operations.into_iter().zip(examples).enumerate() {
        let mention = Mention {
            message: format!("{:032x}", index + 1),
            conversation: CONVERSATION.into(),
            operation,
        };
        assert_eq!(serde_json::to_value(to_a2a(&mention)).unwrap(), example);
        assert_eq!(from_a2a(serde_json::from_value(example).unwrap()), mention);
    }
}
