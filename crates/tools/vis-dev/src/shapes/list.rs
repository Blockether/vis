//! The shapes that code uses. Each shape that these lead to comes with them.
use super::{Shape, types::Kind};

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

/// The payload of a session event, or a shape inside one.
const fn event(file: &'static str, pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "event",
        ..shape(file, pointer, name)
    }
}

pub(super) const SHAPES: &[Shape] = &[
    event("gateway", "/$defs/session_event_type", "Kind"),
    event("gateway", "/$defs/step_updated_payload", "StepUpdated"),
    event("gateway", "/$defs/step_text_payload", "StepText"),
    event("gateway", "/$defs/block_updated_payload", "BlockUpdated"),
    event(
        "gateway",
        "/$defs/context_updated_payload",
        "ContextUpdated",
    ),
    event("gateway", "/$defs/event_elided_payload", "EventElided"),
    event(
        "gateway",
        "/$defs/extensions_reloaded_payload",
        "ExtensionsReloaded",
    ),
    event("gateway", "/$defs/notification_payload", "Notification"),
    event(
        "gateway",
        "/$defs/provider_limits_changed_payload",
        "ProviderLimitsChanged",
    ),
    event("gateway", "/$defs/queue_paused_payload", "QueuePaused"),
    event("gateway", "/$defs/queue_resumed_payload", "QueueResumed"),
    event("gateway", "/$defs/secrets_stored_payload", "SecretsStored"),
    event(
        "gateway",
        "/$defs/session_agent_name_updated_payload",
        "AgentNameUpdated",
    ),
    event(
        "gateway",
        "/$defs/session_created_payload",
        "SessionCreated",
    ),
    event(
        "gateway",
        "/$defs/session_deleted_payload",
        "SessionDeleted",
    ),
    event(
        "gateway",
        "/$defs/session_goal_updated_payload",
        "GoalUpdated",
    ),
    event(
        "gateway",
        "/$defs/session_model_updated_payload",
        "ModelUpdated",
    ),
    event("gateway", "/$defs/session_status_payload", "SessionStatus"),
    event(
        "gateway",
        "/$defs/session_prompt_suggested_payload",
        "PromptSuggested",
    ),
    event(
        "gateway",
        "/$defs/session_title_updated_payload",
        "TitleUpdated",
    ),
    event(
        "gateway",
        "/$defs/settings_changed_payload",
        "SettingsChanged",
    ),
    event(
        "gateway",
        "/$defs/speech_committed_payload",
        "SpeechCommitted",
    ),
    event(
        "gateway",
        "/$defs/speech_invalidated_payload",
        "SpeechInvalidated",
    ),
    event(
        "gateway",
        "/$defs/subscription_ready_payload",
        "SubscriptionReady",
    ),
    event("gateway", "/$defs/task_event_payload", "TaskChanged"),
    event(
        "gateway",
        "/$defs/turn_attachment_updated_payload",
        "AttachmentUpdated",
    ),
    event("gateway", "/$defs/turn_terminal_payload", "TurnEnded"),
    event("gateway", "/$defs/turn_progress_payload", "TurnProgress"),
    event("gateway", "/$defs/turn_queued_payload", "TurnQueued"),
    event(
        "gateway",
        "/$defs/turn_queued_deleted_payload",
        "TurnDeleted",
    ),
    event(
        "gateway",
        "/$defs/turn_queued_drained_payload",
        "TurnDrained",
    ),
    event("gateway", "/$defs/turn_queued_moved_payload", "TurnMoved"),
    event("gateway", "/$defs/turn_queued_sent_payload", "TurnSent"),
    event(
        "gateway",
        "/$defs/turn_queued_updated_payload",
        "TurnEdited",
    ),
    event("gateway", "/$defs/turn_started_payload", "TurnStarted"),
    event(
        "gateway",
        "/$defs/turn_started_payload/properties/attachments/items",
        "TurnFile",
    ),
    event(
        "gateway",
        "/$defs/voice_admission_payload",
        "VoiceAdmission",
    ),
    event(
        "gateway",
        "/$defs/voice_input_overflow_payload",
        "VoiceOverflow",
    ),
    event("gateway", "/$defs/voice_playback_payload", "VoicePlayback"),
    event("gateway", "/$defs/voice_speech_payload", "VoiceSpeech"),
    event(
        "gateway",
        "/$defs/voice_utterance_payload",
        "VoiceUtterance",
    ),
    event(
        "gateway",
        "/$defs/session_attached_payload",
        "SessionAttached",
    ),
    event("gateway", "/$defs/session_detail_payload", "SessionDetail"),
    event("gateway", "/$defs/stream_ready_payload", "StreamReady"),
    event("view", "/$defs/open_event", "ViewOpened"),
    event("view", "/$defs/close_event", "ViewClosed"),
    event("view", "/$defs/patch_event", "ViewPatched"),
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
    Shape {
        derives: &["Copy", "Default"],
        ..shape("activity", "/$defs/counts", "Counts")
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
    shape("gateway", "/$defs/project", "Project"),
    shape("gateway", "/$defs/space", "Space"),
    shape("gateway", "/$defs/space_color", "SpaceColor"),
    Shape {
        derives: &["Default"],
        ..shape(
            "gateway",
            "/$defs/session_usage/properties/usage/properties/subagents",
            "SubagentUsage",
        )
    },
    Shape {
        derives: &["Default"],
        ..shape(
            "gateway",
            "/$defs/session_usage/properties/usage/properties/extensions",
            "ExtensionUsage",
        )
    },
    shape("gateway", "/$defs/emergency_summary", "EmergencySummary"),
    shape(
        "gateway",
        "/$defs/emergency_summary/properties/tokens",
        "SummaryTokens",
    ),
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
    shape("gateway", "/$defs/session_role", "SessionRole"),
    shape("gateway", "/$defs/session_prompt", "SessionPrompt"),
    shape(
        "gateway",
        "/$defs/session_prompt/properties/runtime",
        "PromptRuntime",
    ),
    shape(
        "gateway",
        "/$defs/session_prompt/properties/messages/items",
        "PromptMessage",
    ),
    shape("gateway", "/$defs/session_prompt_part", "PromptPart"),
    shape("gateway", "/$defs/prompt_token_source", "PromptTokenSource"),
    shape("gateway", "/$defs/prompt_audit", "PromptAudit"),
    shape(
        "gateway",
        "/$defs/prompt_audit_verdict",
        "PromptAuditVerdict",
    ),
    shape(
        "gateway",
        "/$defs/prompt_audit_variant",
        "PromptAuditVariant",
    ),
    shape("gateway", "/$defs/prompt_audit_owner", "PromptAuditOwner"),
    shape("gateway", "/$defs/prompt_audit_part", "PromptAuditPart"),
    shape(
        "gateway",
        "/$defs/prompt_audit_part/properties/status",
        "PromptAuditStatus",
    ),
    shape(
        "gateway",
        "/$defs/prompt_audit_decision",
        "PromptAuditDecision",
    ),
    shape(
        "gateway",
        "/$defs/prompt_audit_decision/properties/by",
        "PromptAuditAuthor",
    ),
    shape(
        "gateway",
        "/$defs/prompt_audit_auditor",
        "PromptAuditAuditor",
    ),
    shape(
        "gateway",
        "/$defs/prompt_audit_accept",
        "PromptAuditAccepted",
    ),
    shape("gateway", "/$defs/prompt_audit_send", "PromptAuditSent"),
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
    shape("gateway", "/$defs/project_delete_result", "ProjectDeleted"),
    shape(
        "gateway",
        "/$defs/project_sessions_moved",
        "ProjectSessionsMoved",
    ),
    shape("gateway", "/$defs/project_overview", "ProjectOverview"),
    shape(
        "gateway",
        "/$defs/project_overview/properties/projects/items",
        "ProjectSummary",
    ),
    shape("gateway", "/$defs/turn", "Turn"),
    shape("gateway", "/$defs/turn_status", "TurnStatus"),
    shape("gateway", "/$defs/turn_list", "TurnList"),
    shape("gateway", "/$defs/turn_delivery", "TurnDelivery"),
    shape("gateway", "/$defs/turn_tokens", "TurnTokens"),
    shape("gateway", "/$defs/turn_cost", "TurnCost"),
    shape("gateway", "/$defs/turn_utilization", "TurnUtilization"),
    shape("gateway", "/$defs/queued_turn_edit_hold", "TurnEditHold"),
    shape("gateway", "/$defs/queue_paused_marker", "QueuePaused"),
    shape("gateway", "/$defs/queue_pause_reason", "QueuePauseReason"),
    Shape {
        derives: &["Eq"],
        ..shape("gateway", "/$defs/message_author", "MessageAuthor")
    },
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
    shape("gateway", "/$defs/mcp_server", "McpServerRow"),
    shape(
        "gateway",
        "/$defs/mcp_server/properties/status",
        "McpServerStatus",
    ),
    shape(
        "gateway",
        "/$defs/mcp_server/properties/transport",
        "McpTransportKind",
    ),
    shape("gateway", "/$defs/decision_models", "DecisionModels"),
    Shape {
        module: "settings",
        ..shape("toggle", "/$defs/scope", "SettingScope")
    },
    Shape {
        module: "settings",
        ..shape(
            "toggle",
            "/$defs/contribution/properties/inheritance",
            "SettingInheritance",
        )
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/setting", "Setting")
    },
    Shape {
        module: "settings",
        ..shape(
            "gateway",
            "/$defs/setting/properties/overridden_by",
            "SettingOverride",
        )
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/setting_source", "SettingSource")
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/setting_level", "SettingLevel")
    },
    Shape {
        module: "settings",
        ..shape(
            "gateway",
            "/$defs/setting_write/properties/action",
            "SettingAction",
        )
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/settings", "Settings")
    },
    Shape {
        module: "settings",
        ..shape(
            "gateway",
            "/$defs/settings/properties/groups/items",
            "SettingsGroup",
        )
    },
    Shape {
        module: "settings",
        ..shape(
            "gateway",
            "/$defs/settings/properties/project_extensions",
            "ProjectExtensions",
        )
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/settings_extension", "SettingsExtension")
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/setting_preview", "SettingPreview")
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/presets_options", "PresetsOptions")
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/presets_entry", "PresetsEntry")
    },
    Shape {
        module: "settings",
        ..shape("gateway", "/$defs/presets_value", "SoundPresets")
    },
    Shape {
        module: "settings",
        ..shape(
            "gateway",
            "/$defs/presets_value/properties/custom/items",
            "SoundPreset",
        )
    },
    shape("gateway", "/$defs/web_launch", "WebLaunch"),
    shape("gateway", "/$defs/web_launch_grant", "WebLaunchGrant"),
    shape("gateway", "/$defs/dictation_start", "DictationStart"),
    shape("gateway", "/$defs/bus_signal", "BusSignal"),
    shape("gateway", "/$defs/extension_reload", "ExtensionReload"),
    shape(
        "gateway",
        "/$defs/extension_reload/properties/scopes/items",
        "ReloadedScope",
    ),
    shape(
        "gateway",
        "/$defs/extension_reload/properties/scopes/items/properties/scope",
        "ExtensionLayer",
    ),
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/forgotten", "Forgotten")
    },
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
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_stream", "ShellStream")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_range", "ShellRange")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_text", "ShellText")
    },
    shape("provider", "/$defs/report", "LimitsReport"),
    shape(
        "provider",
        "/$defs/report/properties/status",
        "ReportStatus",
    ),
    shape("provider", "/$defs/report/properties/static", "RateLimits"),
    shape("provider", "/$defs/report/properties/dynamic", "Quota"),
    shape("provider", "/$defs/report/properties/error", "ReportError"),
    shape(
        "provider",
        "/$defs/report/properties/error/properties/data",
        "ReportErrorData",
    ),
    shape("provider", "/$defs/limit_row", "LimitRow"),
    shape(
        "provider",
        "/$defs/limit_row/properties/scope",
        "LimitScope",
    ),
    shape("provider", "/$defs/limit_row/properties/kind", "LimitKind"),
    shape(
        "provider",
        "/$defs/limit_row/properties/precision",
        "LimitPrecision",
    ),
    shape(
        "provider",
        "/$defs/limit_row/properties/source",
        "LimitSource",
    ),
    shape("provider", "/$defs/window", "LimitWindow"),
    shape("provider", "/$defs/window/properties/kind", "WindowKind"),
    shape("provider", "/$defs/window/properties/unit", "WindowUnit"),
    shape(
        "provider",
        "/$defs/reset_credits/properties/status",
        "ResetCreditsStatus",
    ),
    shape("provider", "/$defs/model", "CatalogModel"),
    Shape {
        module: "provider",
        ..shape(
            "gateway",
            "/$defs/provider_status/properties/status",
            "AuthStatus",
        )
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_status/properties/status/properties/auth_state",
            "AuthState",
        )
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_status/properties/status/properties/console",
            "ConsoleLink",
        )
    },
    Shape {
        module: "provider",
        ..shape("gateway", "/$defs/provider_account", "ProviderAccount")
    },
    Shape {
        module: "provider",
        ..shape("gateway", "/$defs/provider_auth/oneOf/0", "SignInFlow")
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_auth/oneOf/0/properties/kind",
            "SignInKind",
        )
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_auth/oneOf/0/properties/purpose",
            "SignInPurpose",
        )
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_auth/oneOf/0/properties/callback_mode",
            "CallbackMode",
        )
    },
    Shape {
        module: "provider",
        ..shape("gateway", "/$defs/provider_auth/oneOf/1", "SignInAnswer")
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_auth/oneOf/1/properties/status",
            "SignInStatus",
        )
    },
    Shape {
        module: "provider",
        ..shape("gateway", "/$defs/provider_reset_outcome", "ResetResult")
    },
    Shape {
        module: "provider",
        derives: &["Copy"],
        ..shape(
            "gateway",
            "/$defs/provider_reset_outcome/properties/outcome",
            "ResetOutcome",
        )
    },
    shape("provider", "/$defs/model/properties/billing", "Billing"),
    shape(
        "provider",
        "/$defs/model/properties/pricing_source/oneOf/1",
        "PricingSource",
    ),
    shape(
        "provider",
        "/$defs/model/properties/modalities",
        "Modalities",
    ),
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/capability_push", "PushStatus")
    },
    Shape {
        module: "push",
        ..shape(
            "gateway",
            "/$defs/capability_push/properties/apns",
            "ApnsStatus",
        )
    },
    Shape {
        module: "push",
        ..shape(
            "gateway",
            "/$defs/capability_push/properties/fcm",
            "FcmStatus",
        )
    },
    Shape {
        module: "push",
        ..shape(
            "gateway",
            "/$defs/capability_push/properties/web_push",
            "WebPushStatus",
        )
    },
    Shape {
        module: "push",
        ..shape(
            "gateway",
            "/$defs/capability_push/properties/relay",
            "RelayStatus",
        )
    },
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/device", "DeviceView")
    },
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/devices", "DeviceList")
    },
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/device_registered", "DeviceRegistered")
    },
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/device_test", "DeviceTest")
    },
    Shape {
        module: "push",
        ..shape(
            "gateway",
            "/$defs/device_test/properties/results/items",
            "DeviceDelivery",
        )
    },
    Shape {
        module: "push",
        ..shape("gateway", "/$defs/machine_order", "MachineOrder")
    },
    shape("voice", "/$defs/state", "VoiceState"),
    shape("voice", "/$defs/server_event", "VoiceEvent"),
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_live_receipt", "VoiceReceipt")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_live_snapshot", "VoiceSnapshot")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_live_start", "VoiceLiveStart")
    },
    Shape {
        module: "voice",
        derives: &["Copy"],
        ..shape("gateway", "/$defs/voice_live_limits", "VoiceLimits")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/speech_request", "SpeechText")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/speech_voice_edit", "VoiceEdit")
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/capability_speech_model",
            "SpeechModelState",
        )
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/capability_speech_model/properties/status",
            "SpeechModelStatus",
        )
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/capability_speech_model/properties/licenses/items",
            "ModelTerms",
        )
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_model", "VoiceModel")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_job", "SpeechJob")
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/voice_job/properties/direction",
            "SpeechDirection",
        )
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/voice_job/properties/phase",
            "SpeechPhase",
        )
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/voice_job/properties/audio", "JobAudio")
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/voice_job/properties/fallback",
            "JobFallback",
        )
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/transcription_segment", "SpeechSegment")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/capability_voice_engine", "VoiceEngine")
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/capability_speech_engine",
            "SynthesisEngine",
        )
    },
    Shape {
        module: "voice",
        ..shape(
            "gateway",
            "/$defs/capability_speech_voice/properties/gender",
            "VoiceGender",
        )
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/capability_speech_voice", "SpeechVoice")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/speech_voices", "SpeechVoices")
    },
    Shape {
        module: "voice",
        ..shape("gateway", "/$defs/speech_voice", "ImportedVoice")
    },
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
    shape("view", "/$defs/live_view", "LiveView"),
    shape(
        "view",
        "/$defs/app_surfaces/properties/session",
        "SessionSurface",
    ),
    shape("view", "/$defs/input_view", "InputView"),
    shape("view", "/$defs/operator_action", "OperatorAction"),
    shape(
        "view",
        "/$defs/submission/properties/values/items",
        "SubmissionValue",
    ),
    shape("view", "/$defs/log_entry/properties/source", "LogSource"),
    shape("view", "/$defs/live_patch", "LivePatch"),
    shape("view", "/$defs/view", "ViewPicture"),
    shape("view", "/$defs/answer", "InputAnswer"),
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/view_ending", "ViewEnding")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/view_outcome", "ViewOutcome")
    },
    Shape {
        module: "view",
        ..shape(
            "gateway",
            "/$defs/view_outcome/properties/reason",
            "ViewRefusal",
        )
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/view_log", "ViewLog")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_event", "ViewEvent")
    },
    Shape {
        module: "view",
        ..shape(
            "gateway",
            "/$defs/sdk_view_event/properties/type",
            "ViewEventKind",
        )
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_events", "ViewEvents")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_close", "ViewClose")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_reply", "ViewReply")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_submission", "SubmissionStep")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_validation", "ViewValidation")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_watch", "ViewWatch")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_watch_reply", "ViewWatchReply")
    },
    Shape {
        module: "view",
        ..shape(
            "gateway",
            "/$defs/sdk_view_watch_reply/properties/readiness",
            "ViewReadiness",
        )
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_state", "ViewState")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_status", "ViewStatus")
    },
    Shape {
        module: "view",
        ..shape("gateway", "/$defs/sdk_view_result", "ViewOpened")
    },
];

/// The places that have the type of a shape: the file, the place and the shape. A place is a copy
/// of a recursive shape, one for each depth, or a union of which Rust makes only this form.
pub(super) const SAME: &[(&str, &str, &str)] = &[
    (
        "view",
        "/$defs/open_event/oneOf/1/properties/view",
        "/$defs/live_view",
    ),
    ("activity", "/$defs/row1", "/$defs/row"),
    ("activity", "/$defs/row2", "/$defs/row"),
];

/// The places that Rust keeps as they came, so that no key, no digit and no order gets lost: the
/// nodes of a view and what patches and people put into them. A shortcut key is a character or a
/// word.
pub(super) const PLAIN: &[(&str, &str, Kind)] = &[
    ("view", "/$defs/component", Kind::Any),
    ("view", "/$defs/public_component", Kind::Any),
    ("view", "/$defs/form_component", Kind::Any),
    ("view", "/$defs/live_op", Kind::Any),
    ("view", "/$defs/input_value", Kind::Any),
    ("view", "/$defs/answer/properties/values", Kind::Object),
    ("view", "/$defs/shortcut_key", Kind::Text),
    (
        "gateway",
        "/$defs/sdk_view_event/properties/values",
        Kind::Object,
    ),
    // One function writes them for clients, and no Rust code reads them.
    ("gateway", "/$defs/voice_live_capabilities", Kind::Any),
    // An event as it went out, with its payload beside the envelope.
    (
        "gateway",
        "/$defs/session_attached_payload/properties/missed/items",
        Kind::Any,
    ),
];
