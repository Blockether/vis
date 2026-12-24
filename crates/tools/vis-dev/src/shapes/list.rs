//! The shapes that code uses. Each shape that these lead to comes with them.
use super::Shape;

/// A shape with the name and the module of its definition.
const fn shape(file: &'static str, pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        name,
        module: file,
        file,
        pointer,
        derives: &[],
        ids: &[],
    }
}

pub(super) const SHAPES: &[Shape] = &[
    shape("agents", "/$defs/agent/properties/runs/items", "AgentRun"),
    shape("agents", "/$defs/agent/properties/status", "AgentStatus"),
    shape("agents", "/$defs/role", "AgentRole"),
    shape("agents", "/$defs/result/properties/outcome", "AgentOutcome"),
    shape("agents", "/$defs/team_clock", "TeamClock"),
    Shape {
        derives: &["Copy", "Default"],
        module: "agents",
        ..shape("gateway", "/$defs/session_team", "TeamCounts")
    },
    shape("task", "", "Task"),
    shape("task", "/$defs/kind", "TaskKind"),
    shape("task", "/$defs/origin", "TaskOrigin"),
    shape("task", "/$defs/state", "TaskState"),
    Shape {
        ids: &[("id", "StepId")],
        ..shape("gateway", "/$defs/step", "Step")
    },
    Shape {
        ids: &[("id", "BlockId")],
        ..shape("gateway", "/$defs/step_block", "StepBlock")
    },
    Shape {
        ids: &[("id", "StepId")],
        ..shape("gateway", "/$defs/step_revision", "StepRevision")
    },
    shape("gateway", "/$defs/step_updated_payload", "StepUpdated"),
    shape("gateway", "/$defs/step_text_payload", "StepText"),
    shape("gateway", "/$defs/block_updated_payload", "BlockUpdated"),
    shape("gateway", "/$defs/session_goal", "SessionGoal"),
    shape("voice", "/$defs/state", "VoiceState"),
];

/// The copies of a recursive shape, one for each depth: the file, the copy and the shape.
pub(super) const SAME: &[(&str, &str, &str)] = &[
    ("activity", "/$defs/row1", "/$defs/row"),
    ("activity", "/$defs/row2", "/$defs/row"),
];
