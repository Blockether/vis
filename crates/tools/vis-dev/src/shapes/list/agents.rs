use crate::shapes::Shape;

pub(in crate::shapes) const AGENTS: &[Shape] = &[
    Shape {
        name: "AgentRun",
        module: "agents",
        file: "agents",
        pointer: "/$defs/agent/properties/runs/items",
        derives: &["Eq"],
        ids: &[],
        is_open: false,
    },
    Shape {
        name: "TeamClock",
        module: "agents",
        file: "agents",
        pointer: "/$defs/team_clock",
        derives: &[],
        ids: &[("turn_id", "TurnId")],
        is_open: false,
    },
    Shape {
        name: "TeamCounts",
        module: "agents",
        file: "gateway",
        pointer: "/$defs/session_team",
        derives: &["Copy", "Default", "Eq"],
        ids: &[],
        is_open: false,
    },
    Shape {
        name: "Task",
        module: "task",
        file: "task",
        pointer: "",
        derives: &[],
        ids: &[("session_id", "SessionId")],
        is_open: false,
    },
    Shape {
        name: "TaskOrigin",
        module: "task",
        file: "task",
        pointer: "/$defs/origin",
        derives: &["Default"],
        ids: &[],
        is_open: false,
    },
];
