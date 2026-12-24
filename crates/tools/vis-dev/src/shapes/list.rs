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
    Shape {
        ids: &[
            ("id", "AgentRef"),
            ("parent_id", "SessionId"),
            ("leader_id", "SessionId"),
            ("team_id", "TurnId"),
            ("after", "AgentRef"),
        ],
        ..shape("agents", "/$defs/agent", "Agent")
    },
    shape("agents", "/$defs/agent/properties/runs/items", "AgentRun"),
    shape("agents", "/$defs/agent/properties/status", "AgentStatus"),
    shape("agents", "/$defs/role", "AgentRole"),
    shape("agents", "/$defs/result/properties/outcome", "AgentOutcome"),
    shape("agents", "/$defs/team_clock", "TeamClock"),
    Shape {
        ids: &[("id", "AgentRef"), ("after", "AgentRef")],
        ..shape("agents", "/$defs/record", "AgentRecord")
    },
    Shape {
        ids: &[("id", "AgentRef")],
        ..shape("agents", "/$defs/subagent_task", "SubagentTask")
    },
    Shape {
        ids: &[("cancelled", "SessionId")],
        ..shape("agents", "/$defs/cancelled", "AgentCancelled")
    },
    shape("agents", "/$defs/timeline", "AgentTimeline"),
    shape(
        "agents",
        "/$defs/timeline/properties/items/items",
        "AgentMoment",
    ),
    Shape {
        module: "agents",
        ids: &[("child_id", "SessionId"), ("removed", "SessionId")],
        ..shape("gateway", "/$defs/team_update", "TeamUpdate")
    },
    Shape {
        module: "agents",
        ..shape("gateway", "/$defs/team_change", "TeamChange")
    },
    Shape {
        derives: &["Copy", "Default"],
        module: "agents",
        ..shape("gateway", "/$defs/session_team", "TeamCounts")
    },
    shape("council", "/$defs/entry", "CouncilEntry"),
    Shape {
        ids: &[("id", "AgentRef")],
        ..shape("council", "/$defs/entry_task", "CouncilTask")
    },
    shape("council", "/$defs/source", "CouncilSource"),
    shape("council", "/$defs/reply_state", "CouncilReply"),
    shape(
        "council",
        "/$defs/reply_state/properties/state",
        "CouncilReplyState",
    ),
    shape("council", "/$defs/thread", "CouncilThread"),
    shape("council", "/$defs/source_ref", "CouncilOrigin"),
    shape(
        "council",
        "/$defs/source_ref/properties/scope",
        "CouncilScope",
    ),
    shape("council", "/$defs/publication_ref", "CouncilPublication"),
    shape("council", "/$defs/member", "CouncilMember"),
    shape(
        "council",
        "/$defs/member/properties/state",
        "CouncilMemberState",
    ),
    shape("council", "/$defs/binding", "CouncilBinding"),
    shape("council", "/$defs/entry_page", "CouncilEntryPage"),
    shape("council", "/$defs/thread_page", "CouncilThreadPage"),
    Shape {
        module: "council",
        ..shape("gateway", "/$defs/council_watch_task", "CouncilWatchTask")
    },
    Shape {
        module: "council",
        ..shape("gateway", "/$defs/council_readiness", "CouncilReadiness")
    },
    Shape {
        module: "council",
        ..shape(
            "gateway",
            "/$defs/council_readiness/properties/pings/items",
            "CouncilPing",
        )
    },
    Shape {
        module: "council",
        ..shape(
            "gateway",
            "/$defs/council_readiness/properties/requests/items",
            "CouncilRequest",
        )
    },
    shape("task", "", "Task"),
    shape("task", "/$defs/kind", "TaskKind"),
    shape("task", "/$defs/origin", "TaskOrigin"),
    shape("task", "/$defs/state", "TaskState"),
    Shape {
        module: "task",
        ..shape("gateway", "/$defs/task_status", "TaskStatus")
    },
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
    shape("gateway", "/$defs/session_origin/anyOf/1", "SessionOrigin"),
    shape(
        "gateway",
        "/$defs/session/properties/model_pref/anyOf/1",
        "ModelPref",
    ),
    shape(
        "gateway",
        "/$defs/session/properties/status",
        "SessionStatus",
    ),
    Shape {
        ids: &[
            ("session_id", "SessionId"),
            ("leader_id", "SessionId"),
            ("parent_id", "SessionId"),
            ("team_id", "TurnId"),
        ],
        ..shape("gateway", "/$defs/session_agent", "SessionAgent")
    },
    shape(
        "gateway",
        "/$defs/session_agent/properties/role",
        "SessionRole",
    ),
    shape(
        "gateway",
        "/$defs/session_created_minimal",
        "SessionCreated",
    ),
    shape("gateway", "/$defs/session_attach_cursor", "AttachCursor"),
    shape("gateway", "/$defs/session_shelf_rest", "ShelfRest"),
    shape("gateway", "/$defs/session_read", "SessionRead"),
    shape("gateway", "/$defs/session_archive", "SessionArchive"),
    shape("gateway", "/$defs/session_block", "SessionBlock"),
    shape(
        "gateway",
        "/$defs/session_list/properties/order",
        "SessionOrder",
    ),
    shape("gateway", "/$defs/project_overview", "ProjectOverview"),
    shape(
        "gateway",
        "/$defs/project_overview/properties/projects/items",
        "ProjectSummary",
    ),
    shape("gateway", "/$defs/turn_council", "TurnCouncil"),
    shape("gateway", "/$defs/turn_council_entry", "TurnCouncilEntry"),
    shape("gateway", "/$defs/request_kind", "RequestKind"),
    shape("gateway", "/$defs/attachment_origin", "AttachmentOrigin"),
    shape("gateway", "/$defs/agent_note_write", "AgentNoteWrite"),
    shape("gateway", "/$defs/agent_note", "AgentNote"),
    shape("gateway", "/$defs/mcp_auth_flow", "McpAuthFlow"),
    shape(
        "gateway",
        "/$defs/mcp_auth_flow/properties/kind",
        "McpAuthKind",
    ),
    shape(
        "gateway",
        "/$defs/mcp_auth_flow/properties/callback_mode",
        "McpCallbackMode",
    ),
    shape(
        "gateway",
        "/$defs/mcp_auth_flow/properties/status",
        "McpAuthStatus",
    ),
    shape("gateway", "/$defs/mcp_token_status", "McpTokenStatus"),
    shape(
        "gateway",
        "/$defs/transcript_turn/properties/status",
        "TranscriptTurnStatus",
    ),
    shape(
        "gateway",
        "/$defs/session_fork_turns/properties/turns/items",
        "ForkPoint",
    ),
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_result", "ShellResult")
    },
    Shape {
        module: "shell",
        ..shape(
            "shell-result",
            "/$defs/shell_result/properties/shell",
            "Interpreter",
        )
    },
    Shape {
        module: "shell",
        ..shape(
            "shell-result",
            "/$defs/shell_result/properties/stage",
            "ShellStage",
        )
    },
    Shape {
        module: "shell",
        ..shape(
            "shell-result",
            "/$defs/shell_result/properties/status",
            "ShellStatus",
        )
    },
    shape("voice", "/$defs/state", "VoiceState"),
    shape("automations", "/$defs/automation", "Automation"),
    shape("automations", "/$defs/automation_list", "AutomationList"),
    shape(
        "automations",
        "/$defs/automation_deleted",
        "AutomationDeleted",
    ),
    shape("automations", "/$defs/delivery", "Delivery"),
    shape("automations", "/$defs/run_event", "RunEvent"),
    shape("automations", "/$defs/run_list", "RunList"),
    shape("automations", "/$defs/secret_kind", "SecretKind"),
    shape("automations", "/$defs/webhook_result", "WebhookResult"),
    shape(
        "automations",
        "/$defs/webhook_result/properties/status",
        "WebhookStatus",
    ),
    shape(
        "automations",
        "/$defs/webhook_result/properties/reason/anyOf/0",
        "WebhookReason",
    ),
];

/// The copies of a recursive shape, one for each depth: the file, the copy and the shape.
pub(super) const SAME: &[(&str, &str, &str)] = &[
    ("activity", "/$defs/row1", "/$defs/row"),
    ("activity", "/$defs/row2", "/$defs/row"),
];
