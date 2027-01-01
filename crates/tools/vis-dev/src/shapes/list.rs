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

/// A shape of `gateway.json`. That file holds many domains, so each shape names its own.
const fn gateway(module: &'static str, pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module,
        ..shape("gateway", pointer, name)
    }
}

/// What an extension worker sends to a host service, or what it gets.
const fn host_service(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "extension_host",
        ..shape("extension-host", pointer, name)
    }
}

/// The payload of a session event, or a shape inside one.
const fn event(file: &'static str, pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "event",
        ..shape(file, pointer, name)
    }
}

/// A shape of the frames between the gateway and a session runtime.
const fn runtime_session(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "runtime",
        ..shape("runtime-session", pointer, name)
    }
}

/// What a session worker sends to a service of its session, or what it gets.
const fn session_service(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "services",
        ..shape("session-services", pointer, name)
    }
}

/// The result of a language tool, or a shape inside one.
const fn language(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "language",
        ..shape("language-result", pointer, name)
    }
}

/// A shape of the frames between the gateway and an extension worker.
const fn worker(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "worker",
        ..shape("runtime-protocol", pointer, name)
    }
}

/// A command of a package tool, or its answer.
const fn package_tool(pointer: &'static str, name: &'static str) -> Shape {
    Shape {
        module: "package_tool",
        ..shape("runtime-protocol", pointer, name)
    }
}

/// The files whose readers refuse an unknown key: both ends of a frame come from one contract.
pub(super) const STRICT: &[&str] = &["runtime-protocol"];

/// The files whose types are the results of tools. A tool declares the schema of its type, so the
/// notes of the contract are a part of the declaration, and the place in the contract is not. The
/// writer sends a field with a `default` always, and a reader may miss it.
pub(super) const DECLARED: &[&str] = &["language-result"];

/// The shapes whose readers refuse an unknown key in a file that takes others. A wrong permission
/// must not count as none, and a wrong key of a provider does nothing.
pub(super) const STRICT_SHAPES: &[(&str, &str)] = &[
    ("extension", "/$defs/grant"),
    ("extension", "/$defs/executable"),
    ("extension", "/$defs/permissions"),
    ("extension", "/$defs/provider_preset"),
    (
        "extension-host",
        "/$defs/access-request_service/properties/payload",
    ),
    ("extension-host", "/$defs/ask_service/properties/payload"),
    ("extension-host", "/$defs/attachment_upload"),
    (
        "extension-host",
        "/$defs/bus-publish_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/bus-subscribe_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/gateway-request_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/host-exec_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/input-cancel_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/model-list_service/properties/payload",
    ),
    ("extension-host", "/$defs/process_options"),
    (
        "extension-host",
        "/$defs/setting_service/properties/payload/anyOf/1",
    ),
    ("extension-host", "/$defs/shell_options"),
    (
        "extension-host",
        "/$defs/speech-events_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/speech-model_service/properties/payload",
    ),
    (
        "extension-host",
        "/$defs/state-set_service/properties/payload",
    ),
    ("extension-host", "/$defs/state_key"),
    (
        "extension-host",
        "/$defs/voice-sample_service/properties/payload",
    ),
    ("extension-release", "/$defs/protocol_range"),
    ("gateway", "/$defs/decision_question"),
    ("gateway", "/$defs/settings_item/oneOf/0"),
    ("gateway", "/$defs/settings_item/oneOf/1"),
    ("session-services", "/$defs/app_operation_request"),
    ("session-services", "/$defs/shell_input"),
    ("session-services", "/$defs/shell_launch"),
    ("session-services", "/$defs/shell_list_options"),
    ("session-services", "/$defs/shell_name"),
    ("session-services", "/$defs/shell_operation_request"),
    ("session-services", "/$defs/shell_start_request"),
    ("session-services", "/$defs/shell_wait_request"),
    ("session-services", "/$defs/task_operation_request"),
    ("session-services", "/$defs/task_wait_request"),
    ("symbol", "/$defs/callable"),
    ("symbol", "/$defs/parameter"),
    ("gateway", "/$defs/identity_login_result"),
];

/// The ids that a module of its own frames has, not `ids`.
pub(super) const ID_MODULES: &[(&str, &str)] = &[
    ("CallId", "worker"),
    ("LoginBytes", "identity"),
    ("LoginTicket", "identity"),
];

/// The keys that each form of a union has and that its envelope reads: the types of the forms leave
/// them out.
pub(super) const ENVELOPES: &[(&str, &str, &[&str])] =
    &[("runtime-protocol", "/$defs/request", &["id"])];

/// The forms of a union with a name of their own: code hands their fields on without the union.
pub(super) const FORMS: &[(&str, &str, &str)] = &[
    ("runtime-protocol", "/$defs/bind_request", "Bind"),
    ("runtime-protocol", "/$defs/call_request", "Call"),
    ("runtime-protocol", "/$defs/cancel_request", "Cancel"),
    ("runtime-protocol", "/$defs/discover_request", "Discover"),
    ("runtime-protocol", "/$defs/hello_request", "Hello"),
    (
        "runtime-protocol",
        "/$defs/host_call_request",
        "HostCallRequest",
    ),
    ("transcription", "/$defs/failure", "Failure"),
];

pub(super) const SHAPES: &[Shape] = &[
    // What vis-transcribe and the mobile speech library send.
    shape("transcription", "/$defs/event", "Event"),
    shape("transcription", "/$defs/language", "Language"),
    shape("transcription", "/$defs/mode", "Mode"),
    // The results of language tools that travel as they stand in memory.
    Shape {
        derives: &["Default", "Ord", "PartialOrd"],
        ..language("/$defs/level", "Level")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/gap_kind", "GapKind")
    },
    language("/$defs/repl_state", "ReplState"),
    Shape {
        derives: &["Default"],
        ..language("/$defs/format_result", "FormatResult")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/coverage_result", "CoverageResult")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/coverage_gap", "CoverageGap")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/file_coverage", "FileCoverage")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/build_artifact", "BuildArtifact")
    },
    Shape {
        derives: &["Default"],
        ..language("/$defs/repl_result", "ReplResult")
    },
    language("/$defs/repl_session", "ReplSession"),
    // What an extension declares about itself in its `vis-extension.json`.
    shape("extension", "", "Manifest"),
    shape(
        "extension",
        "/$defs/app/properties/placement",
        "AppPlacement",
    ),
    shape(
        "extension",
        "/$defs/automation/properties/session",
        "AutomationSession",
    ),
    shape("extension", "/$defs/grant/properties/mode", "GrantMode"),
    shape("extension", "/$defs/hook/properties/phase", "HookPhase"),
    shape("extension", "/$defs/host_home_mode", "HomeMode"),
    shape(
        "extension",
        "/$defs/parameter/properties/type",
        "ParameterTypes",
    ),
    Shape {
        module: "extension",
        ..shape(
            "extension-release",
            "/$defs/protocol_range",
            "ProtocolRange",
        )
    },
    shape("extension", "/$defs/provider_slot", "ProviderSlot"),
    shape("extension", "/$defs/setting_callbacks", "SettingCallbacks"),
    shape(
        "extension",
        "/$defs/automation/properties/triggers/items",
        "AutomationTrigger",
    ),
    event("gateway", "/$defs/session_event_type", "Kind"),
    event("gateway", "/$defs/step_updated_payload", "StepUpdated"),
    event("gateway", "/$defs/step_text_payload", "StepText"),
    event("gateway", "/$defs/block_updated_payload", "BlockUpdated"),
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
    shape("agents", "/$defs/answer", "AgentAnswer"),
    shape("agents", "/$defs/ask", "AgentQuestion"),
    shape("agents", "/$defs/cancel", "AgentCancel"),
    shape("agents", "/$defs/record_request", "AgentRecordRequest"),
    shape("agents", "/$defs/record_status", "AgentRecordStatus"),
    shape("agents", "/$defs/result", "AgentReport"),
    shape("agents", "/$defs/run", "AgentTasks"),
    shape("agents", "/$defs/run/properties/tasks/items", "AgentTask"),
    shape("agents", "/$defs/spawn", "AgentSpawn"),
    shape("agents", "/$defs/status", "AgentStatus"),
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
        ids: &[("child_id", "SessionId"), ("removed", "SessionId")],
        ..gateway("agents", "/$defs/team_update", "TeamUpdate")
    },
    gateway("agents", "/$defs/team_change", "TeamChange"),
    Shape {
        derives: &["Copy", "Default"],
        ..gateway("agents", "/$defs/session_team", "TeamCounts")
    },
    Shape {
        derives: &["Copy", "Default"],
        ..shape("activity", "/$defs/counts", "Counts")
    },
    shape("activity", "/$defs/block", "Content"),
    shape("activity", "/$defs/declaration", "Declaration"),
    shape("council", "/$defs/entry", "CouncilEntry"),
    shape("council", "/$defs/get_request", "CouncilGetRequest"),
    shape("council", "/$defs/page_request", "CouncilPageRequest"),
    shape("council", "/$defs/publish", "CouncilPublish"),
    shape("config", "/$defs/titling/properties/mode", "TitleMode"),
    shape("council", "/$defs/publish/properties/ping", "PingTarget"),
    shape(
        "council",
        "/$defs/publish/properties/ping/oneOf/0",
        "PingEach",
    ),
    shape("council", "/$defs/space_request", "CouncilSpaceRequest"),
    shape("council", "/$defs/threads_request", "CouncilThreadsRequest"),
    shape("council", "/$defs/wake", "CouncilWake"),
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
    gateway("council", "/$defs/council_watch_task", "CouncilWatchTask"),
    gateway("council", "/$defs/council_readiness", "CouncilReadiness"),
    gateway(
        "council",
        "/$defs/council_readiness/properties/pings/items",
        "CouncilPing",
    ),
    gateway(
        "council",
        "/$defs/council_readiness/properties/requests/items",
        "CouncilRequest",
    ),
    shape("task", "", "Task"),
    shape("task", "/$defs/kind", "TaskKind"),
    shape("task", "/$defs/origin", "TaskOrigin"),
    shape("task", "/$defs/state", "TaskState"),
    gateway("task", "/$defs/task_status", "TaskStatus"),
    gateway("task", "/$defs/task_list", "TaskList"),
    shape("task", "/$defs/log", "TaskLog"),
    shape("task", "/$defs/cancel", "TaskCancel"),
    shape(
        "task",
        "/$defs/cancel/properties/reason",
        "TaskCancelRefusal",
    ),
    gateway("task", "/$defs/task_acknowledgement", "TaskAcknowledgement"),
    gateway("task", "/$defs/session_resource", "SessionResource"),
    gateway("task", "/$defs/session_resources", "SessionResources"),
    gateway(
        "task",
        "/$defs/session_resource_stop",
        "SessionResourceStop",
    ),
    gateway(
        "task",
        "/$defs/session_resource_stop/properties/result",
        "SessionResourceEnd",
    ),
    Shape {
        ids: &[("id", "StepId")],
        ..gateway("steps", "/$defs/step", "Step")
    },
    Shape {
        ids: &[("id", "BlockId")],
        ..gateway("steps", "/$defs/step_block", "StepBlock")
    },
    Shape {
        ids: &[("id", "StepId")],
        ..gateway("steps", "/$defs/step_revision", "StepRevision")
    },
    gateway("decisions", "/$defs/decision_model", "DecisionModel"),
    gateway("decisions", "/$defs/decision_question", "DecisionQuestion"),
    gateway("decisions", "/$defs/decision_precision", "Precision"),
    gateway("decisions", "/$defs/decision_answer", "DecisionAnswer"),
    gateway("decisions", "/$defs/decision_routing", "DecisionRouting"),
    gateway("decisions", "/$defs/decision_result", "DecisionResult"),
    gateway("decisions", "/$defs/decision_usage", "DecisionUsage"),
    gateway("generation", "/$defs/generation_answer", "Generation"),
    gateway("generation", "/$defs/generation_models", "GenerationModels"),
    gateway("generation", "/$defs/generation_model", "GenerationModel"),
    gateway(
        "generation",
        "/$defs/generation_backend",
        "GenerationBackend",
    ),
    gateway(
        "generation",
        "/$defs/generation_backend_id",
        "GenerationBackendId",
    ),
    gateway("event", "/$defs/notice_level", "NoticeLevel"),
    gateway("secrets", "/$defs/secret_info", "SecretInfo"),
    gateway("secrets", "/$defs/secret_source", "SecretSource"),
    gateway("sessions", "/$defs/attach_transcript", "AttachTranscript"),
    gateway("sessions", "/$defs/goal_status", "GoalStatus"),
    gateway("sessions", "/$defs/goal_transition", "GoalTransition"),
    gateway("sessions", "/$defs/reach", "Reach"),
    gateway("settings", "/$defs/settings_target", "SettingsTarget"),
    gateway("steps", "/$defs/fault_detail", "FaultDetail"),
    gateway(
        "steps",
        "/$defs/iteration_attachment",
        "IterationAttachment",
    ),
    gateway("steps", "/$defs/source_span", "SourceSpan"),
    gateway("steps", "/$defs/step_error", "StepError"),
    gateway("failure", "/$defs/provider_failure_category", "Category"),
    gateway("failure", "/$defs/provider_failure", "ProviderFailure"),
    gateway("steps", "/$defs/step_status", "StepStatus"),
    gateway("steps", "/$defs/trace_run", "TraceRun"),
    gateway("turns", "/$defs/attachment_audience", "AttachmentAudience"),
    gateway("turns", "/$defs/attachment_preview", "AttachmentPreview"),
    gateway("turns", "/$defs/model_route", "ModelRoute"),
    gateway(
        "turns",
        "/$defs/transcription_status",
        "TranscriptionStatus",
    ),
    gateway("turns", "/$defs/turn_attachment", "TurnAttachment"),
    gateway("space_sharing", "/$defs/space_room", "SpaceRoom"),
    gateway("space_sharing", "/$defs/space_sessions", "SpaceSessions"),
    gateway("space_sharing", "/$defs/space_sharing", "SpaceSharing"),
    gateway(
        "space_sharing",
        "/$defs/space_permission",
        "SpacePermission",
    ),
    gateway(
        "space_sharing",
        "/$defs/space_permission_state",
        "SpacePermissionState",
    ),
    gateway("space_sharing", "/$defs/space_share", "SpaceShare"),
    gateway(
        "space_sharing",
        "/$defs/space_share_action",
        "SpaceShareAction",
    ),
    gateway("space_sharing", "/$defs/space_shared", "SpaceShared"),
    gateway("space_sharing", "/$defs/space_upload", "SpaceUpload"),
    gateway("space_sharing", "/$defs/space_write", "SpaceWrite"),
    gateway("space_sharing", "/$defs/space_posted", "SpacePosted"),
    gateway("space_sharing", "/$defs/space_file", "SpaceFile"),
    gateway("space_sharing", "/$defs/space_message", "SpaceMessage"),
    gateway("space_sharing", "/$defs/space_open", "SpaceOpen"),
    gateway("space_sharing", "/$defs/space_right", "SpaceRight"),
    gateway(
        "space_sharing",
        "/$defs/space_session_ref",
        "SpaceSessionRef",
    ),
    gateway(
        "space_sharing",
        "/$defs/space_session_turn",
        "SpaceSessionTurn",
    ),
    gateway(
        "space_sharing",
        "/$defs/space_session_interrupt",
        "SpaceSessionInterrupt",
    ),
    gateway("space_sharing", "/$defs/space_turn", "SpaceTurn"),
    gateway(
        "space_sharing",
        "/$defs/space_session_history",
        "SpaceSessionHistory",
    ),
    gateway("space_sharing", "/$defs/space_turn_view", "SpaceTurnView"),
    gateway("search", "/$defs/search_side", "SearchSide"),
    gateway("search", "/$defs/session/properties/match", "SessionMatch"),
    gateway(
        "search",
        "/$defs/session/properties/match/properties/hits/items",
        "SessionMatchHit",
    ),
    Shape {
        derives: &["Default"],
        ..gateway("search", "/$defs/transcript_search", "TranscriptSearch")
    },
    gateway(
        "search",
        "/$defs/transcript_search/properties/hits/items",
        "TranscriptSearchHit",
    ),
    gateway(
        "search",
        "/$defs/transcript_search/properties/hits/items/properties/offsets/items",
        "SearchOffset",
    ),
    gateway("turns", "/$defs/turn_settled_status", "TurnSettledStatus"),
    gateway("projects", "/$defs/project", "Project"),
    gateway("projects", "/$defs/space", "Space"),
    gateway("projects", "/$defs/space_color", "SpaceColor"),
    gateway("usage", "/$defs/session_usage", "SessionUsage"),
    Shape {
        derives: &["Default"],
        ..gateway("usage", "/$defs/session_usage_totals", "UsageTotals")
    },
    Shape {
        derives: &["Default"],
        ..gateway(
            "usage",
            "/$defs/session_usage_totals/properties/subagents",
            "SubagentUsage",
        )
    },
    Shape {
        derives: &["Default"],
        ..gateway(
            "usage",
            "/$defs/session_usage_totals/properties/extensions",
            "ExtensionUsage",
        )
    },
    gateway("usage", "/$defs/request_health", "RequestHealth"),
    gateway(
        "usage",
        "/$defs/request_health/properties/budget_state",
        "BudgetState",
    ),
    gateway(
        "usage",
        "/$defs/request_health/properties/counted_projection",
        "CountedProjection",
    ),
    gateway(
        "usage",
        "/$defs/request_health/properties/token_count_source",
        "TokenCountSource",
    ),
    gateway("usage", "/$defs/health_part", "HealthPart"),
    gateway("usage", "/$defs/health_root", "HealthRoot"),
    gateway(
        "usage",
        "/$defs/health_root/properties/guidance",
        "RootGuidance",
    ),
    gateway("usage", "/$defs/side_call", "SideCall"),
    gateway(
        "usage",
        "/$defs/side_call/properties/tokens",
        "SideCallTokens",
    ),
    gateway("usage", "/$defs/fold_event", "FoldEvent"),
    gateway(
        "usage",
        "/$defs/fold_event/properties/fold_kind",
        "FoldKind",
    ),
    gateway(
        "usage",
        "/$defs/fold_event/properties/outcome",
        "FoldOutcome",
    ),
    gateway("usage", "/$defs/context_pressure", "ContextPressure"),
    gateway("usage", "/$defs/prompt_cache_reading", "PromptCacheReading"),
    gateway("sessions", "/$defs/session_goal", "SessionGoal"),
    gateway("sessions", "/$defs/goal_control", "GoalControl"),
    gateway(
        "sessions",
        "/$defs/goal_control/properties/action",
        "GoalAction",
    ),
    gateway("sessions", "/$defs/review_thread", "ReviewThread"),
    gateway("sessions", "/$defs/review_snapshot", "ReviewSnapshot"),
    gateway(
        "sessions",
        "/$defs/review_snapshot/properties/files/items",
        "ReviewFile",
    ),
    gateway(
        "sessions",
        "/$defs/review_snapshot/properties/checkpoints/items",
        "ReviewCheckpoint",
    ),
    gateway(
        "sessions",
        "/$defs/review_snapshot/properties/git",
        "ReviewGit",
    ),
    gateway("sessions", "/$defs/session_origin/anyOf/1", "SessionOrigin"),
    gateway("sessions", "/$defs/model_pref", "ModelPref"),
    gateway(
        "sessions",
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
        ..gateway("sessions", "/$defs/session_agent", "SessionAgent")
    },
    gateway("sessions", "/$defs/session_role", "SessionRole"),
    gateway("prompt", "/$defs/session_prompt", "SessionPrompt"),
    gateway(
        "prompt",
        "/$defs/session_prompt/properties/runtime",
        "PromptRuntime",
    ),
    gateway(
        "prompt",
        "/$defs/session_prompt/properties/messages/items",
        "PromptMessage",
    ),
    gateway("prompt", "/$defs/session_prompt_part", "PromptPart"),
    gateway("prompt", "/$defs/prompt_token_source", "PromptTokenSource"),
    gateway("prompt", "/$defs/prompt_audit", "PromptAudit"),
    gateway(
        "prompt",
        "/$defs/prompt_audit_verdict",
        "PromptAuditVerdict",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_variant",
        "PromptAuditVariant",
    ),
    gateway("prompt", "/$defs/prompt_audit_owner", "PromptAuditOwner"),
    gateway("prompt", "/$defs/prompt_audit_part", "PromptAuditPart"),
    gateway(
        "prompt",
        "/$defs/prompt_audit_part/properties/status",
        "PromptAuditStatus",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_decision",
        "PromptAuditDecision",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_decision/properties/by",
        "PromptAuditAuthor",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_auditor",
        "PromptAuditAuditor",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_accept",
        "PromptAuditAccepted",
    ),
    gateway("prompt", "/$defs/prompt_audit_send", "PromptAuditSent"),
    gateway(
        "sessions",
        "/$defs/session_created_minimal",
        "SessionCreated",
    ),
    gateway("sessions", "/$defs/session_attach_cursor", "AttachCursor"),
    gateway("sessions", "/$defs/session_shelf_rest", "ShelfRest"),
    gateway("sessions", "/$defs/session_read", "SessionRead"),
    gateway("sessions", "/$defs/session_archive", "SessionArchive"),
    gateway("sessions", "/$defs/session_block", "SessionBlock"),
    gateway(
        "sessions",
        "/$defs/session_list/properties/order",
        "SessionOrder",
    ),
    gateway("projects", "/$defs/project_delete_result", "ProjectDeleted"),
    gateway(
        "projects",
        "/$defs/project_sessions_moved",
        "ProjectSessionsMoved",
    ),
    gateway("projects", "/$defs/project_overview", "ProjectOverview"),
    gateway(
        "projects",
        "/$defs/project_overview/properties/projects/items",
        "ProjectSummary",
    ),
    gateway("turns", "/$defs/turn", "Turn"),
    gateway("turns", "/$defs/turn_status", "TurnStatus"),
    gateway("turns", "/$defs/turn_list", "TurnList"),
    gateway("turns", "/$defs/turn_cancel_success", "TurnCancelled"),
    gateway(
        "turns",
        "/$defs/turn_cancel_success/properties/status",
        "TurnCancelStatus",
    ),
    gateway("turns", "/$defs/turn_cancel_refusal", "TurnCancelRefused"),
    gateway(
        "turns",
        "/$defs/turn_cancel_refusal/properties/reason",
        "TurnCancelRefusal",
    ),
    gateway("files", "/$defs/fs_entry", "FolderEntry"),
    gateway("files", "/$defs/fs_listing", "FolderListing"),
    gateway("files", "/$defs/file_preview", "FilePreview"),
    gateway("files", "/$defs/file_opener", "FileOpener"),
    gateway("files", "/$defs/file_openers", "FileOpeners"),
    gateway("files", "/$defs/session_fs_open", "FileOpened"),
    gateway("files", "/$defs/file_suggestion", "FileSuggestion"),
    gateway(
        "files",
        "/$defs/file_suggestion/properties/status",
        "FileStatus",
    ),
    gateway(
        "files",
        "/$defs/sdk_fs_metadata/properties/value/anyOf/0",
        "FileStat",
    ),
    gateway(
        "files",
        "/$defs/sdk_fs_metadata/properties/value/anyOf/0/properties/kind",
        "FileKind",
    ),
    gateway("turns", "/$defs/turn_queue_step", "TurnQueueStep"),
    gateway("turns", "/$defs/transcript_turn", "TranscriptTurn"),
    gateway("turns", "/$defs/queue_send_now", "QueueSendNow"),
    gateway(
        "turns",
        "/$defs/queue_send_now/properties/skipped/items",
        "TurnSkipped",
    ),
    gateway(
        "turns",
        "/$defs/queue_send_now/properties/skipped/items/properties/reason",
        "TurnSkipReason",
    ),
    gateway("turns", "/$defs/turn_delivery", "TurnDelivery"),
    gateway("turns", "/$defs/turn_tokens", "TurnTokens"),
    gateway("turns", "/$defs/turn_cost", "TurnCost"),
    gateway("turns", "/$defs/turn_utilization", "TurnUtilization"),
    gateway("turns", "/$defs/queued_turn_edit_hold", "TurnEditHold"),
    gateway("turns", "/$defs/turn_features", "TurnFeatures"),
    gateway(
        "turns",
        "/$defs/turn_features/properties/codex_fast_mode",
        "CodexFastMode",
    ),
    gateway(
        "turns",
        "/$defs/turn_features/properties/codex_fast_mode/anyOf/1",
        "CodexSpeed",
    ),
    gateway(
        "turns",
        "/$defs/turn_features/properties/reasoning_effort",
        "ReasoningEffort",
    ),
    gateway(
        "turns",
        "/$defs/turn_features/properties/thinking_display",
        "ThinkingDisplay",
    ),
    gateway("turns", "/$defs/turn_comment", "TurnComment"),
    gateway(
        "turns",
        "/$defs/turn_queue_edit/properties/edit_action",
        "TurnEditAction",
    ),
    gateway("turns", "/$defs/queue_paused_marker", "QueuePaused"),
    gateway("turns", "/$defs/queue_pause_reason", "QueuePauseReason"),
    Shape {
        derives: &["Eq"],
        ..gateway("turns", "/$defs/message_author", "MessageAuthor")
    },
    gateway("turns", "/$defs/turn_council", "TurnCouncil"),
    gateway("turns", "/$defs/turn_council_entry", "TurnCouncilEntry"),
    gateway("turns", "/$defs/request_kind", "RequestKind"),
    gateway("turns", "/$defs/attachment_origin", "AttachmentOrigin"),
    gateway("agents", "/$defs/agent_note_write", "AgentNoteWrite"),
    gateway("agents", "/$defs/agent_note", "AgentNote"),
    gateway("mcp", "/$defs/mcp_auth_flow", "McpAuthFlow"),
    gateway("mcp", "/$defs/mcp_auth_flow/properties/kind", "McpAuthKind"),
    gateway(
        "mcp",
        "/$defs/mcp_auth_flow/properties/callback_mode",
        "McpCallbackMode",
    ),
    gateway(
        "mcp",
        "/$defs/mcp_auth_flow/properties/status",
        "McpAuthStatus",
    ),
    gateway("mcp", "/$defs/mcp_token_status", "McpTokenStatus"),
    gateway("mcp", "/$defs/mcp_server", "McpServerRow"),
    gateway(
        "mcp",
        "/$defs/mcp_server/properties/status",
        "McpServerStatus",
    ),
    gateway(
        "mcp",
        "/$defs/mcp_server/properties/transport",
        "McpTransportKind",
    ),
    gateway("decisions", "/$defs/decision_models", "DecisionModels"),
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
    gateway("settings", "/$defs/setting", "Setting"),
    gateway(
        "settings",
        "/$defs/setting/properties/overridden_by",
        "SettingOverride",
    ),
    gateway("settings", "/$defs/setting_source", "SettingSource"),
    gateway("settings", "/$defs/setting_level", "SettingLevel"),
    gateway(
        "settings",
        "/$defs/setting_write/properties/action",
        "SettingAction",
    ),
    gateway("settings", "/$defs/settings", "Settings"),
    gateway("settings", "/$defs/settings_item", "SettingsItem"),
    gateway("settings", "/$defs/settings_item/oneOf/0", "SettingFound"),
    gateway("settings", "/$defs/settings_item/oneOf/1", "SettingRefused"),
    gateway("settings", "/$defs/settings_items", "SettingsItems"),
    gateway(
        "settings",
        "/$defs/settings/properties/groups/items",
        "SettingsGroup",
    ),
    gateway(
        "settings",
        "/$defs/settings/properties/project_extensions",
        "ProjectExtensions",
    ),
    gateway("settings", "/$defs/settings_extension", "SettingsExtension"),
    gateway("settings", "/$defs/setting_preview", "SettingPreview"),
    gateway("settings", "/$defs/presets_options", "PresetsOptions"),
    gateway("settings", "/$defs/presets_entry", "PresetsEntry"),
    gateway("settings", "/$defs/presets_value", "SoundPresets"),
    gateway(
        "settings",
        "/$defs/presets_value/properties/custom/items",
        "SoundPreset",
    ),
    gateway("web", "/$defs/web_launch", "WebLaunch"),
    gateway("web", "/$defs/web_launch_grant", "WebLaunchGrant"),
    gateway("web", "/$defs/web_brand", "WebBrand"),
    gateway("web", "/$defs/web_brand_link", "WebBrandLink"),
    gateway("web", "/$defs/web_brand_theme", "WebBrandTheme"),
    gateway("voice", "/$defs/dictation_cut", "DictationCut"),
    gateway("voice", "/$defs/dictation_start", "DictationStart"),
    gateway("voice", "/$defs/dictation_text", "DictationText"),
    gateway("extensions", "/$defs/bus_signal", "BusSignal"),
    gateway("extensions", "/$defs/extension_reload", "ExtensionReload"),
    gateway(
        "extensions",
        "/$defs/extension_reload/properties/scopes/items",
        "ReloadedScope",
    ),
    gateway(
        "extensions",
        "/$defs/extension_reload/properties/scopes/items/properties/scope",
        "ExtensionLayer",
    ),
    gateway("voice", "/$defs/forgotten", "Forgotten"),
    gateway(
        "turns",
        "/$defs/transcript_turn/properties/status",
        "TranscriptTurnStatus",
    ),
    gateway(
        "turns",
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
    gateway("shell", "/$defs/shell_limit", "Rlimit"),
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_range", "ShellRange")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_text", "ShellText")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/lost_shell", "LostShell")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/shell_state", "ShellState")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/settled_shells", "SettledShells")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/listed_shell", "ListedShell")
    },
    Shape {
        module: "shell",
        ..shape(
            "shell-result",
            "/$defs/listed_shell/properties/status",
            "ListedStatus",
        )
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/shell_launch", "LaunchOptions")
    },
    Shape {
        module: "shell",
        ..shape(
            "session-services",
            "/$defs/shell_start_request",
            "ShellStartRequest",
        )
    },
    Shape {
        module: "shell",
        ..shape(
            "session-services",
            "/$defs/shell_operation_request",
            "ShellOperation",
        )
    },
    Shape {
        module: "shell",
        ..shape(
            "session-services",
            "/$defs/shell_wait_request",
            "ShellWaitRequest",
        )
    },
    Shape {
        module: "shell",
        ..shape(
            "session-services",
            "/$defs/shell_list_options",
            "ShellListOptions",
        )
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/shell_name", "ShellName")
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/shell_byte_range", "ByteRange")
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/shell_byte_stream", "ByteStream")
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/shell_input", "ShellSend")
    },
    Shape {
        module: "shell",
        ..shape("session-services", "/$defs/handle", "TaskHandle")
    },
    Shape {
        module: "shell",
        ..shape("shell-result", "/$defs/stream_bytes", "StreamBytes")
    },
    session_service("/$defs/task_outcome", "TaskOutcome"),
    session_service("/$defs/task_outcome/properties/state", "OutcomeState"),
    session_service("/$defs/task_value", "TaskValue"),
    session_service("/$defs/task_operation_request", "TaskOperationRequest"),
    session_service(
        "/$defs/task_operation_request/properties/operation",
        "TaskOperation",
    ),
    session_service("/$defs/task_wait_request", "TaskWaitRequest"),
    session_service("/$defs/task_wait_request/properties/mode", "TaskWaitMode"),
    session_service("/$defs/task_wait_reply", "TaskWaitReply"),
    session_service("/$defs/app_operation_request", "AppOperation"),
    // The files of a Vis home that several programs read.
    shape("state", "/$defs/gateway_registry", "GatewayRegistry"),
    shape("state", "/$defs/gateway_boot", "GatewayBoot"),
    session_service(
        "/$defs/view_media_request/properties/operation",
        "MediaRule",
    ),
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
    gateway(
        "provider",
        "/$defs/provider_status/properties/status",
        "AuthStatus",
    ),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_status/properties/status/properties/auth_state",
            "AuthState",
        )
    },
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_status/properties/status/properties/console",
            "ConsoleLink",
        )
    },
    gateway("provider", "/$defs/provider_account", "ProviderAccount"),
    gateway("provider", "/$defs/provider_presets", "ProviderPresets"),
    gateway("provider", "/$defs/provider_preset", "ProviderPreset"),
    Shape {
        derives: &["Copy"],
        ..gateway("provider", "/$defs/provider_auth_kind", "ProviderAuthKind")
    },
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_preset/properties/api_style",
            "PresetApiStyle",
        )
    },
    gateway("provider", "/$defs/provider_limits", "ProviderLimits"),
    gateway("provider", "/$defs/provider_status", "ProviderStatus"),
    gateway("provider", "/$defs/models_catalog", "ModelsCatalog"),
    gateway(
        "provider",
        "/$defs/models_catalog/properties/providers/items",
        "RegisteredProvider",
    ),
    gateway("provider", "/$defs/router_fleet", "RouterFleet"),
    gateway("provider", "/$defs/router_provider", "RouterProvider"),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/router_provider/properties/auth_kind",
            "RouterAuthKind",
        )
    },
    gateway("provider", "/$defs/router_model", "RouterModel"),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/router_model/properties/recording_inputs/items",
            "RecordingInput",
        )
    },
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/router_model/properties/verbosity_style",
            "VerbosityStyle",
        )
    },
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/router_model/properties/thinking_display_style",
            "ThinkingDisplayStyle",
        )
    },
    gateway("provider", "/$defs/provider_auth/oneOf/0", "SignInFlow"),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_auth/oneOf/0/properties/kind",
            "SignInKind",
        )
    },
    Shape {
        derives: &["Copy"],
        ..gateway("provider", "/$defs/sign_in_purpose", "SignInPurpose")
    },
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_auth/oneOf/0/properties/callback_mode",
            "CallbackMode",
        )
    },
    gateway("provider", "/$defs/provider_auth/oneOf/1", "SignInAnswer"),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_auth/oneOf/1/properties/status",
            "SignInStatus",
        )
    },
    gateway("provider", "/$defs/provider_reset_outcome", "ResetResult"),
    Shape {
        derives: &["Copy"],
        ..gateway(
            "provider",
            "/$defs/provider_reset_outcome/properties/outcome",
            "ResetOutcome",
        )
    },
    shape("provider", "/$defs/billing", "Billing"),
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
    gateway("push", "/$defs/apns_environment", "ApnsEnvironment"),
    gateway("push", "/$defs/push_provider", "PushProvider"),
    gateway("push", "/$defs/push_source", "PushSource"),
    gateway("push", "/$defs/push_setting", "PushSetting"),
    gateway("push", "/$defs/capability_push", "PushStatus"),
    gateway(
        "push",
        "/$defs/capability_push/properties/apns",
        "ApnsStatus",
    ),
    gateway("push", "/$defs/capability_push/properties/fcm", "FcmStatus"),
    gateway(
        "push",
        "/$defs/capability_push/properties/web_push",
        "WebPushStatus",
    ),
    gateway(
        "push",
        "/$defs/capability_push/properties/relay",
        "RelayStatus",
    ),
    gateway("push", "/$defs/device", "DeviceView"),
    gateway("push", "/$defs/devices", "DeviceList"),
    gateway("push", "/$defs/device_registered", "DeviceRegistered"),
    gateway("push", "/$defs/device_test", "DeviceTest"),
    gateway(
        "push",
        "/$defs/device_test/properties/results/items",
        "DeviceDelivery",
    ),
    gateway("push", "/$defs/machine_order", "MachineOrder"),
    shape("voice", "/$defs/state", "VoiceState"),
    shape("voice", "/$defs/server_event", "VoiceEvent"),
    gateway("voice", "/$defs/voice_live_receipt", "VoiceReceipt"),
    gateway("voice", "/$defs/voice_live_snapshot", "VoiceSnapshot"),
    gateway("voice", "/$defs/voice_live_start", "VoiceLiveStart"),
    gateway(
        "voice",
        "/$defs/voice_live_capabilities",
        "VoiceLiveCapabilities",
    ),
    gateway("voice", "/$defs/voice_live_engines", "VoiceLiveEngines"),
    gateway(
        "voice",
        "/$defs/voice_live_recognizer",
        "VoiceLiveRecognizer",
    ),
    gateway("voice", "/$defs/voice_live_speech", "VoiceLiveSpeech"),
    gateway("voice", "/$defs/voice_live_profile", "VoiceLiveProfile"),
    Shape {
        derives: &["Copy"],
        ..gateway("voice", "/$defs/voice_live_limits", "VoiceLimits")
    },
    gateway("voice", "/$defs/speech_request", "SpeechText"),
    gateway("voice", "/$defs/speech_voice_edit", "VoiceEdit"),
    gateway(
        "voice",
        "/$defs/capability_speech_model",
        "SpeechModelState",
    ),
    gateway(
        "voice",
        "/$defs/capability_speech_model/properties/status",
        "SpeechModelStatus",
    ),
    gateway(
        "voice",
        "/$defs/capability_speech_model/properties/licenses/items",
        "ModelTerms",
    ),
    gateway("voice", "/$defs/voice_model", "VoiceModel"),
    gateway("voice", "/$defs/voice_job", "SpeechJob"),
    gateway(
        "voice",
        "/$defs/voice_job/properties/direction",
        "SpeechDirection",
    ),
    gateway("voice", "/$defs/voice_job/properties/phase", "SpeechPhase"),
    gateway("voice", "/$defs/voice_job/properties/audio", "JobAudio"),
    gateway(
        "voice",
        "/$defs/voice_job/properties/fallback",
        "JobFallback",
    ),
    gateway("voice", "/$defs/transcription_segment", "SpeechSegment"),
    gateway("voice", "/$defs/capability_voice_engine", "VoiceEngine"),
    gateway(
        "voice",
        "/$defs/capability_speech_engine",
        "SynthesisEngine",
    ),
    gateway(
        "voice",
        "/$defs/capability_speech_voice/properties/gender",
        "VoiceGender",
    ),
    gateway("voice", "/$defs/capability_speech_voice", "SpeechVoice"),
    gateway("voice", "/$defs/speech_voices", "SpeechVoices"),
    gateway("voice", "/$defs/speech_voice", "ImportedVoice"),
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
    gateway("view", "/$defs/view_requests", "ViewRequests"),
    shape("view", "/$defs/operator_action", "OperatorAction"),
    shape(
        "view",
        "/$defs/submission/properties/values/items",
        "SubmissionValue",
    ),
    shape("view", "/$defs/log_entry/properties/source", "LogSource"),
    shape("view", "/$defs/live_patch", "LivePatch"),
    shape("view", "/$defs/live_op", "LiveOp"),
    shape("view", "/$defs/component", "Component"),
    shape("view", "/$defs/thread", "Thread"),
    shape("view", "/$defs/message", "ThreadMessage"),
    shape("view", "/$defs/author", "ThreadAuthor"),
    shape("view", "/$defs/author/properties/kind", "ThreadAuthorKind"),
    shape("view", "/$defs/draft_entry", "DraftEntry"),
    shape("view", "/$defs/view", "ViewPicture"),
    shape("view", "/$defs/answer", "InputAnswer"),
    gateway("view", "/$defs/view_ending", "ViewEnding"),
    gateway("view", "/$defs/view_outcome", "ViewOutcome"),
    gateway(
        "view",
        "/$defs/view_outcome/properties/reason",
        "ViewRefusal",
    ),
    gateway("view", "/$defs/view_log", "ViewLog"),
    gateway("view", "/$defs/sdk_view_event", "ViewEvent"),
    gateway(
        "view",
        "/$defs/sdk_view_event/properties/type",
        "ViewEventKind",
    ),
    gateway("view", "/$defs/sdk_view_events", "ViewEvents"),
    gateway("view", "/$defs/sdk_view_close", "ViewClose"),
    gateway("view", "/$defs/sdk_view_reply", "ViewReply"),
    gateway("view", "/$defs/sdk_view_submission", "SubmissionStep"),
    gateway("view", "/$defs/sdk_view_validation", "ViewValidation"),
    gateway("view", "/$defs/sdk_view_watch", "ViewWatch"),
    gateway("view", "/$defs/sdk_view_watch_reply", "ViewWatchReply"),
    gateway(
        "view",
        "/$defs/sdk_view_watch_reply/properties/readiness",
        "ViewReadiness",
    ),
    gateway("view", "/$defs/sdk_view_state", "ViewState"),
    gateway("view", "/$defs/sdk_view_archived", "ViewArchived"),
    gateway("view", "/$defs/sdk_view_validated", "ViewValidated"),
    gateway("view", "/$defs/sdk_view_moved", "ViewMoved"),
    gateway("view", "/$defs/sdk_view_replied", "ViewReplied"),
    gateway("view", "/$defs/sdk_view_status", "ViewStatus"),
    gateway("view", "/$defs/sdk_view_result", "ViewOpened"),
    // What the host knows about a session.
    gateway("context", "/$defs/session_context", "SessionContext"),
    gateway("context", "/$defs/context_position", "Position"),
    gateway("context", "/$defs/context_vc", "VersionControl"),
    gateway("context", "/$defs/context_utilization", "Utilization"),
    gateway("context", "/$defs/context_app", "AppNote"),
    gateway("context", "/$defs/context_omitted_images", "OmittedImages"),
    gateway("context", "/$defs/context_omitted_image", "OmittedImage"),
    gateway("context", "/$defs/context_env", "Environment"),
    gateway("context", "/$defs/context_host", "Host"),
    gateway("context", "/$defs/context_project", "Project"),
    gateway("context", "/$defs/context_extensions", "Extensions"),
    gateway("context", "/$defs/context_access", "Access"),
    gateway("context", "/$defs/context_council", "Spaces"),
    gateway("context", "/$defs/context_shell", "Shell"),
    gateway("context", "/$defs/context_more_shells", "MoreShells"),
    gateway("gateway", "/$defs/protocol_info", "ProtocolInfo"),
    gateway(
        "gateway",
        "/$defs/protocol_compatibility",
        "ProtocolCompatibility",
    ),
    gateway(
        "gateway",
        "/$defs/incompatible_protocol",
        "IncompatibleProtocol",
    ),
    gateway(
        "gateway",
        "/$defs/incompatible_protocol/properties/error",
        "ProtocolMismatch",
    ),
    gateway("gateway", "/$defs/keep_awake", "KeepAwake"),
    gateway("gateway", "/$defs/gateway_status", "GatewayStatus"),
    gateway("gateway", "/$defs/public_health", "PublicHealth"),
    gateway("gateway", "/$defs/error_body", "ErrorBody"),
    gateway("gateway", "/$defs/error_details", "ErrorDetails"),
    gateway("gateway", "/$defs/manifest_field", "ManifestField"),
    gateway("gateway", "/$defs/gateway_stop", "GatewayStop"),
    gateway("gateway", "/$defs/client_lease", "ClientLease"),
    gateway("gateway", "/$defs/client_release", "ClientRelease"),
    gateway("gateway", "/$defs/speech_models", "LoadedModels"),
    gateway(
        "gateway",
        "/$defs/attachment_capabilities",
        "AttachmentCapabilities",
    ),
    gateway("gateway", "/$defs/proxy", "ProxyStatus"),
    gateway("sessions", "/$defs/attach_response", "AttachAnswer"),
    gateway("sessions", "/$defs/session_alert", "SessionAlert"),
    gateway("sessions", "/$defs/session_app_launchers", "AppLaunchers"),
    gateway(
        "sessions",
        "/$defs/session_app_launchers/properties/apps/items",
        "AppLauncher",
    ),
    gateway("sessions", "/$defs/session_app_launched", "AppLaunched"),
    gateway("sessions", "/$defs/session_goals", "SessionGoals"),
    gateway("sessions", "/$defs/session_model", "SessionModel"),
    gateway(
        "sessions",
        "/$defs/session/properties/response_controls",
        "ResponseControls",
    ),
    gateway("sessions", "/$defs/session_slashes", "SlashCatalog"),
    gateway(
        "sessions",
        "/$defs/session_slashes/properties/commands/items",
        "SlashCommand",
    ),
    gateway(
        "sessions",
        "/$defs/session/properties/resume",
        "SessionResume",
    ),
    gateway("extensions", "/$defs/sdk_event_receipt", "EventReceipt"),
    gateway("extensions", "/$defs/sdk_state_entry", "StateEntry"),
    gateway("extensions", "/$defs/sdk_value", "StateValue"),
    gateway(
        "extensions",
        "/$defs/plugin_action_spec",
        "PluginActionSpec",
    ),
    gateway(
        "extensions",
        "/$defs/plugin_network_rule",
        "PluginNetworkRule",
    ),
    gateway(
        "extensions",
        "/$defs/plugin_network_response",
        "PluginNetworkResponse",
    ),
    gateway("extensions", "/$defs/plugin_manifest", "PluginManifest"),
    gateway("extensions", "/$defs/plugin_package", "PluginPackage"),
    gateway("extensions", "/$defs/plugin_catalog", "PluginCatalog"),
    gateway("extensions", "/$defs/plugin_command", "PluginCommand"),
    gateway("extensions", "/$defs/plugin_snapshot", "PluginSnapshot"),
    gateway("extensions", "/$defs/plugin_invocation", "PluginInvocation"),
    gateway(
        "extensions",
        "/$defs/plugin_worker_reply",
        "PluginWorkerReply",
    ),
    gateway("secrets", "/$defs/secret_list", "SecretList"),
    gateway("settings", "/$defs/setting_preview_result", "PreviewPlayed"),
    gateway("turns", "/$defs/upload", "Upload"),
    gateway("turns", "/$defs/turn_attachment_link", "AttachmentLink"),
    gateway("turns", "/$defs/turn_steps", "TurnSteps"),
    gateway("mcp", "/$defs/mcp_deleted", "McpDeleted"),
    gateway("mcp", "/$defs/mcp_auth_cancelled", "McpAuthCancelled"),
    gateway("mcp", "/$defs/mcp_test", "McpTest"),
    gateway(
        "mcp",
        "/$defs/mcp_test/properties/tools/items",
        "McpTestTool",
    ),
    gateway("voice", "/$defs/voice_live_closed", "VoiceLiveClosed"),
    gateway("view", "/$defs/sdk_input_created", "InputCreated"),
    gateway("sessions", "/$defs/attach_selector", "AttachSelector"),
    gateway("gateway", "/$defs/protocol_side", "ProtocolSide"),
    gateway("sessions", "/$defs/session_fork_turns", "ForkPoints"),
    gateway(
        "sessions",
        "/$defs/review_request/properties/action",
        "ReviewAction",
    ),
    gateway(
        "sessions",
        "/$defs/review_request/properties/scope",
        "ReviewScope",
    ),
    Shape {
        ids: &[("id", "SessionId")],
        ..gateway("history", "/$defs/history_session", "HistorySession")
    },
    Shape {
        ids: &[("author", "SessionId")],
        ..gateway("history", "/$defs/history_turn", "HistoryTurn")
    },
    Shape {
        ids: &[("session_id", "SessionId")],
        ..gateway("history", "/$defs/history_matches", "HistoryMatches")
    },
    gateway("history", "/$defs/history_index", "HistoryIndex"),
    gateway("history", "/$defs/history_usage", "HistoryUsage"),
    gateway("history", "/$defs/history_iteration", "HistoryIteration"),
    gateway("history", "/$defs/history_block", "HistoryBlock"),
    gateway("history", "/$defs/history_shell", "HistoryShell"),
    gateway("history", "/$defs/history_routing", "HistoryRouting"),
    gateway("routing", "/$defs/routing_kind", "RoutingKind"),
    gateway("routing", "/$defs/routing_reason", "RoutingReason"),
    gateway("routing", "/$defs/routing_event", "RoutingEvent"),
    gateway("history", "/$defs/history_match", "HistoryMatch"),
    gateway("history", "/$defs/history_text", "HistoryText"),
    gateway("history", "/$defs/history_text_handle", "TextHandle"),
    gateway(
        "history",
        "/$defs/history_text_handle/properties/$text",
        "TextAddress",
    ),
    gateway(
        "history",
        "/$defs/history_shell/properties/state",
        "HistoryShellState",
    ),
    gateway("extensions", "/$defs/browser_command", "BrowserCommand"),
    gateway(
        "extensions",
        "/$defs/browser_command/properties/method",
        "BrowserMethod",
    ),
    gateway(
        "extensions",
        "/$defs/browser_command/properties/engine",
        "BrowserEngine",
    ),
    gateway("extensions", "/$defs/client_calls", "ClientCalls"),
    gateway(
        "extensions",
        "/$defs/client_calls/properties/calls/items",
        "ClientCall",
    ),
    Shape {
        derives: &["Default"],
        ..gateway("runtime", "/$defs/running_processes", "RunningProcesses")
    },
    gateway(
        "runtime",
        "/$defs/running_processes/properties/processes/items",
        "RunningProcess",
    ),
    Shape {
        derives: &["Default"],
        ..gateway(
            "runtime",
            "/$defs/running_processes/properties/gateway",
            "GatewayUsage",
        )
    },
    Shape {
        derives: &["Default"],
        ..gateway(
            "runtime",
            "/$defs/running_processes/properties/other",
            "OtherUsage",
        )
    },
    gateway(
        "automations",
        "/$defs/bus_automation_changed",
        "AutomationChanged",
    ),
    gateway(
        "automations",
        "/$defs/bus_automation_run",
        "AutomationRunChanged",
    ),
    gateway("extensions", "/$defs/keybinding", "KeybindingRow"),
    gateway("extensions", "/$defs/keybinding_list", "KeybindingList"),
    gateway(
        "extensions",
        "/$defs/keybinding_run_result",
        "KeybindingResult",
    ),
    gateway("runtime", "/$defs/runtime_list", "RuntimeList"),
    shape("runtime", "/$defs/runtime_descriptor", "RuntimeDescriptor"),
    shape("runtime", "/$defs/file_error", "FileError"),
    shape(
        "runtime",
        "/$defs/file_error/properties/kind",
        "FileErrorKind",
    ),
    shape("runtime", "/$defs/file_error_envelope", "FileErrorEnvelope"),
    runtime_session("/$defs/param", "ToolParameter"),
    Shape {
        module: "runtime",
        ..shape("common", "/$defs/parameter_kind", "ParameterKind")
    },
    runtime_session("/$defs/configure/properties/tools/items", "SessionTool"),
    gateway(
        "gateway",
        "/$defs/gateway_status/properties/status",
        "GatewayState",
    ),
    gateway(
        "gateway",
        "/$defs/protocol_compatibility/properties/reason",
        "ProtocolVerdict",
    ),
    Shape {
        derives: &["Default"],
        ..gateway("gateway", "/$defs/session_metrics", "SessionMetrics")
    },
    gateway("sessions", "/$defs/removed", "Removed"),
    Shape {
        derives: &["Default"],
        ..gateway("gateway", "/$defs/gateway_metrics", "GatewayMetrics")
    },
    gateway("turns", "/$defs/visualization_state", "VisualizationState"),
    gateway(
        "turns",
        "/$defs/visualization_state/properties/edits/items",
        "VisualizationEdit",
    ),
    gateway("extensions", "/$defs/client_extensions", "ClientExtensions"),
    gateway(
        "extensions",
        "/$defs/client_extensions/properties/extensions/items",
        "ClientExtension",
    ),
    gateway(
        "extensions",
        "/$defs/client_extensions/properties/extensions/items/properties/prompt_audience",
        "PromptAudience",
    ),
    gateway(
        "extensions",
        "/$defs/client_extensions/properties/extensions/items/properties/symbols/items",
        "ClientTool",
    ),
    Shape {
        module: "extensions",
        ..shape("symbol", "/$defs/callable/properties/tag", "ToolTag")
    },
    gateway(
        "extensions",
        "/$defs/client_extensions/properties/extensions/items/properties/gates/items",
        "ClientGate",
    ),
    Shape {
        module: "extensions",
        ..shape(
            "extension-host",
            "/$defs/caller_service/properties/result",
            "Caller",
        )
    },
    Shape {
        module: "worker",
        ..shape("extension-host", "/$defs/host_service", "HostService")
    },
    // What an extension worker asks its host for, and the answers.
    host_service(
        "/$defs/access-request_service/properties/payload",
        "AccessRequest",
    ),
    host_service(
        "/$defs/access-request_service/properties/payload/properties/kind",
        "AccessKind",
    ),
    host_service(
        "/$defs/access-request_service/properties/result",
        "AccessAnswer",
    ),
    host_service("/$defs/ask_service/properties/payload", "Question"),
    host_service("/$defs/ask_service/properties/result", "QuestionAnswer"),
    host_service(
        "/$defs/ask_service/properties/result/properties/status",
        "QuestionStatus",
    ),
    host_service(
        "/$defs/ask_service/properties/result/properties/value",
        "QuestionValue",
    ),
    host_service("/$defs/attachment_upload", "AttachmentUpload"),
    host_service(
        "/$defs/bus-publish_service/properties/payload",
        "BusPublication",
    ),
    host_service("/$defs/bus-subscribe_service/properties/payload", "BusCall"),
    host_service(
        "/$defs/gateway-request_service/properties/payload",
        "GatewayRequest",
    ),
    host_service(
        "/$defs/gateway-request_service/properties/result",
        "GatewayReply",
    ),
    host_service("/$defs/host-exec_service/properties/payload", "HostExec"),
    host_service(
        "/$defs/host-exec_service/properties/result",
        "HostExecOutput",
    ),
    host_service(
        "/$defs/input-cancel_service/properties/payload",
        "InputCall",
    ),
    host_service("/$defs/media_fields", "MediaFields"),
    host_service(
        "/$defs/model-list_service/properties/payload",
        "ModelFilter",
    ),
    host_service("/$defs/process_options", "ProcessOptions"),
    host_service("/$defs/setting_service/properties/payload", "SettingQuery"),
    host_service(
        "/$defs/setting_service/properties/payload/anyOf/1",
        "SettingDefault",
    ),
    host_service("/$defs/shell_options", "ShellOptions"),
    Shape {
        module: "shell",
        ..host_service("/$defs/shell_options/properties/stdin", "Stdin")
    },
    Shape {
        module: "shell",
        ..host_service("/$defs/shell_options/properties/stdin/anyOf/1", "Base64")
    },
    host_service(
        "/$defs/speech-events_service/properties/payload",
        "SpeechJobRef",
    ),
    host_service(
        "/$defs/speech-model_service/properties/payload",
        "SpeechModelRef",
    ),
    host_service("/$defs/speech_audio", "SpeechAudio"),
    host_service("/$defs/speech_options", "SpeechOptions"),
    host_service(
        "/$defs/speech_service/properties/payload/prefixItems/0",
        "SpeechOperation",
    ),
    host_service("/$defs/speech_transcript", "SpeechTranscript"),
    host_service("/$defs/state-set_service/properties/payload", "StateEntry"),
    host_service("/$defs/state_key", "StateKey"),
    host_service(
        "/$defs/ui-media_service/properties/result/anyOf/3",
        "MediaType",
    ),
    host_service(
        "/$defs/voice-sample_service/properties/payload",
        "VoiceSampleRef",
    ),
    Shape {
        module: "extensions",
        ..shape("symbol", "/$defs/callable", "Callable")
    },
    Shape {
        module: "extensions",
        ..shape("symbol", "/$defs/parameter", "CallableParameter")
    },
    gateway(
        "extensions",
        "/$defs/client_call_result",
        "ClientCallResult",
    ),
    gateway(
        "extensions",
        "/$defs/client_call_result/oneOf/1/properties/error",
        "ClientCallError",
    ),
    gateway("settings", "/$defs/setting_change", "SettingChange"),
    gateway("files", "/$defs/attach_entry", "AttachEntry"),
    gateway("files", "/$defs/sdk_fs_path", "SdkPath"),
    gateway("files", "/$defs/sdk_fs_text_path", "SdkTextPath"),
    gateway("files", "/$defs/sdk_fs_write", "SdkFileWrite"),
    gateway(
        "files",
        "/$defs/sdk_fs_write/properties/encoding",
        "DataEncoding",
    ),
    gateway("files", "/$defs/sdk_fs_pair", "SdkFilePair"),
    gateway("extensions", "/$defs/sdk_state_update", "StateUpdate"),
    gateway("extensions", "/$defs/sdk_state_pop", "StatePop"),
    gateway("gateway", "/$defs/empty_object", "Empty"),
    gateway("identity", "/$defs/identity_login_begin", "LoginBegin"),
    gateway(
        "identity",
        "/$defs/identity_login_challenge",
        "LoginChallenge",
    ),
    gateway("identity", "/$defs/identity_login_finish", "LoginFinish"),
    gateway("identity", "/$defs/identity_login_result", "LoginResult"),
    gateway("files", "/$defs/mkdir_request", "FolderCreate"),
    gateway("files", "/$defs/file_open", "FileOpen"),
    gateway("push", "/$defs/device_registration", "DeviceRegistration"),
    gateway("web", "/$defs/machine_order_request", "MachineOrderRequest"),
    gateway("web", "/$defs/web_launch_redeem", "LaunchRedeem"),
    gateway("gateway", "/$defs/drain_request", "DrainRequest"),
    gateway(
        "gateway",
        "/$defs/client_lease_request",
        "ClientLeaseRequest",
    ),
    gateway("mcp", "/$defs/mcp_server_write", "McpServerWrite"),
    gateway("mcp", "/$defs/mcp_server_enabled", "McpServerEnabled"),
    gateway("mcp", "/$defs/mcp_auth_flow_request", "McpAuthFlowRequest"),
    gateway("mcp", "/$defs/mcp_auth_complete", "McpAuthComplete"),
    gateway("mcp", "/$defs/mcp_scope", "McpScope"),
    gateway("mcp", "/$defs/mcp_auth_start", "McpAuthStart"),
    gateway("mcp", "/$defs/mcp_app_rpc", "McpAppRpc"),
    gateway("projects", "/$defs/project_create", "ProjectCreate"),
    gateway("projects", "/$defs/project_edit", "ProjectEdit"),
    gateway("projects", "/$defs/project_order", "ProjectOrder"),
    gateway("projects", "/$defs/project_ensure", "ProjectEnsure"),
    gateway("projects", "/$defs/space_create", "SpaceCreate"),
    gateway("projects", "/$defs/space_edit", "SpaceEdit"),
    gateway("sessions", "/$defs/session_mark_read", "SessionMarkRead"),
    gateway("sessions", "/$defs/session_create_request", "SessionCreate"),
    gateway("sessions", "/$defs/session_edit", "SessionEdit"),
    gateway("sessions", "/$defs/session_block_request", "BlockRequest"),
    gateway("sessions", "/$defs/session_fork", "SessionFork"),
    gateway(
        "sessions",
        "/$defs/session_model_write",
        "SessionModelWrite",
    ),
    gateway(
        "sessions",
        "/$defs/session_archive_request",
        "SessionArchiveRequest",
    ),
    gateway("provider", "/$defs/provider_add", "ProviderAdd"),
    gateway("provider", "/$defs/provider_account_add", "AccountAdd"),
    gateway("provider", "/$defs/provider_flow", "SignInRequest"),
    gateway(
        "provider",
        "/$defs/provider_flow_complete",
        "SignInComplete",
    ),
    gateway(
        "provider",
        "/$defs/provider_auth_purpose",
        "SignInPurposeRequest",
    ),
    gateway("provider", "/$defs/provider_reset", "CreditReset"),
    gateway(
        "provider",
        "/$defs/provider_flow_complete/properties/confirm",
        "SignInConfirm",
    ),
    gateway(
        "provider",
        "/$defs/provider_add/properties/api_style",
        "ProviderApiStyle",
    ),
    gateway("settings", "/$defs/router_edit", "RouterEdit"),
    gateway(
        "settings",
        "/$defs/router_edit/properties/setting",
        "ThinkingSetting",
    ),
    gateway(
        "settings",
        "/$defs/router_edit/properties/role",
        "RouterRole",
    ),
    gateway("settings", "/$defs/setting_write", "SettingWrite"),
    gateway("settings", "/$defs/settings_batch", "SettingsBatch"),
    gateway("turns", "/$defs/turn_cancel_current", "CancelCurrent"),
    gateway("turns", "/$defs/turn_request", "TurnRequest"),
    gateway("turns", "/$defs/turn_request_file", "RequestFile"),
    gateway("turns", "/$defs/turn_queue_edit", "TurnQueueEdit"),
    gateway(
        "prompt",
        "/$defs/prompt_audit_decision_request",
        "PromptDecisionRequest",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_resolve_request",
        "PromptResolveRequest",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_accept_request",
        "PromptAcceptRequest",
    ),
    gateway(
        "prompt",
        "/$defs/prompt_audit_send_request",
        "PromptSendRequest",
    ),
    gateway("extensions", "/$defs/keybinding_run", "KeybindingRun"),
    gateway("extensions", "/$defs/session_app_launch", "AppLaunch"),
    gateway("secrets", "/$defs/secret_set_request", "SecretWrite"),
    gateway("event", "/$defs/attach_request", "AttachRequest"),
    gateway("event", "/$defs/sdk_event_request", "EventPublish"),
    gateway(
        "event",
        "/$defs/sdk_notification_request",
        "NotificationRequest",
    ),
    gateway("council", "/$defs/council_watch_request", "CouncilWatch"),
    shape("voice", "/$defs/start", "VoiceStart"),
    shape("voice", "/$defs/start/properties/privacy", "SpeechPrivacy"),
    shape("automations", "/$defs/automation_input", "AutomationInput"),
    shape("automations", "/$defs/automation_patch", "AutomationPatch"),
    shape("automations", "/$defs/delivery_input", "DeliveryInput"),
    shape("automations", "/$defs/secret_request", "SecretRequest"),
    gateway("decisions", "/$defs/decision_load", "DecisionLoad"),
    package_tool("/$defs/files_reply", "FilesResult"),
    package_tool("/$defs/files_request", "Files"),
    package_tool("/$defs/inspect_request", "Inspect"),
    package_tool("/$defs/prepare_reply", "PrepareResult"),
    package_tool("/$defs/prepare_request", "Prepare"),
    Shape {
        derives: &["Default"],
        ..package_tool("/$defs/prepared_artifact", "PreparedArtifact")
    },
    worker("/$defs/request", "Operation"),
    worker("/$defs/bind_request/properties/origin", "BindOrigin"),
    worker("/$defs/bind_result", "Bound"),
    worker("/$defs/call_request/properties/kind", "CallKind"),
    worker("/$defs/hello_limits", "HelloLimits"),
    worker("/$defs/hello_request/properties/role", "HelloRole"),
    worker("/$defs/hello_result", "Capabilities"),
    worker("/$defs/gateway_headers", "GatewayHeaders"),
    worker("/$defs/gateway_stream_open_payload", "StreamOpening"),
    worker("/$defs/gateway_stream_open_result", "StreamOpened"),
    worker("/$defs/gateway_stream_handle", "StreamRef"),
    worker("/$defs/gateway_stream_read_result", "StreamRead"),
    worker("/$defs/call_context", "CallContext"),
    worker("/$defs/call_session", "CallSession"),
    // The words of the query parameters.
    gateway("projects", "/$defs/archive_filter", "ArchiveFilter"),
    gateway("projects", "/$defs/project_list_extra", "ProjectListExtra"),
    gateway(
        "projects",
        "/$defs/space_sessions_action",
        "SpaceSessionsAction",
    ),
    gateway("event", "/$defs/app_patches_form", "AppPatchesForm"),
    gateway("event", "/$defs/app_opens_form", "AppOpensForm"),
    gateway("event", "/$defs/replay_range", "ReplayRange"),
    gateway("routing", "/$defs/router_probe", "RouterProbe"),
    gateway("sessions", "/$defs/alert_reason", "AlertReason"),
    gateway(
        "sessions",
        "/$defs/session_list_spaces",
        "SessionListSpaces",
    ),
    gateway("sessions", "/$defs/session_section", "SessionSection"),
    gateway("files", "/$defs/suggest_kind", "SuggestKind"),
    gateway("turns", "/$defs/turn_list_filter", "TurnListFilter"),
    gateway("turns", "/$defs/attachments_form", "AttachmentsForm"),
    gateway("extensions", "/$defs/slash_channel", "SlashChannel"),
    gateway("settings", "/$defs/target_scope", "TargetScope"),
];

/// The places that have the type of a shape: the file, the place and the shape. A place is a copy
/// of a recursive shape, one for each depth, or a union of which Rust makes only this form.
pub(super) const SAME: &[(&str, &str, &str)] = &[
    (
        "gateway",
        "/$defs/error_response/properties/error",
        "/$defs/error_body",
    ),
    (
        "view",
        "/$defs/open_event/oneOf/1/properties/view",
        "/$defs/live_view",
    ),
    ("view", "/$defs/public_component", "/$defs/component"),
    ("view", "/$defs/form_component", "/$defs/component"),
    // A menu and a diff take some types of nodes.
    (
        "view",
        "/$defs/component/oneOf/16/properties/children/items",
        "/$defs/component",
    ),
    (
        "view",
        "/$defs/component/oneOf/26/properties/children/items",
        "/$defs/component",
    ),
    (
        "view",
        "/$defs/diff_preview/properties/node",
        "/$defs/component",
    ),
    (
        "view",
        "/$defs/component/oneOf/30/properties/threads/items",
        "/$defs/thread",
    ),
    (
        "view",
        "/$defs/component/oneOf/7/properties/line_tones/items",
        "/$defs/tone",
    ),
    (
        "view",
        "/$defs/live_op/oneOf/1/properties/tone",
        "/$defs/tone",
    ),
    (
        "view",
        "/$defs/component/oneOf/42/properties/size",
        "/$defs/canvas_size",
    ),
    ("activity", "/$defs/child_row", "/$defs/row"),
    ("activity", "/$defs/leaf_row", "/$defs/row"),
];

/// The places that Rust keeps as they came, so that no key, no digit and no order gets lost.
pub(super) const PLAIN: &[(&str, &str, Kind)] = &[
    // `vis-expr` compiles the actions of a node, as it compiles each expression.
    ("view", "/$defs/actions", Kind::Any),
    ("view", "/$defs/shortcut_key", Kind::Text),
    // JSON Schemas of an author.
    ("extension", "/properties/$defs", Kind::Object),
    ("extension", "/$defs/tool/properties/result", Kind::Any),
    // Vis leaves out a setting that it does not know, and keeps the extension.
    ("extension", "/$defs/setting", Kind::Object),
    // The form code names what is wrong in a form or in a verdict, and the speech route in a text
    // or a seed.
    (
        "extension-host",
        "/$defs/input-cancel_service/properties/payload/oneOf/0/properties/validators",
        Kind::Object,
    ),
    (
        "extension-host",
        "/$defs/input-cancel_service/properties/payload/oneOf/3/properties/verdict",
        Kind::Any,
    ),
    (
        "extension-host",
        "/$defs/input-cancel_service/properties/payload/oneOf/0/properties/request",
        Kind::Object,
    ),
    (
        "extension-host",
        "/$defs/speech_options/properties/text",
        Kind::Any,
    ),
    (
        "extension-host",
        "/$defs/speech_options/properties/seed",
        Kind::Any,
    ),
    // The identity portal uses fixed-length byte arrays for both identifiers.
    (
        "gateway",
        "/$defs/identity_login_bytes",
        Kind::Id("LoginBytes"),
    ),
    // A login ticket accepts only canonical lowercase hexadecimal and never prints its value.
    (
        "gateway",
        "/$defs/identity_login_ticket",
        Kind::Id("LoginTicket"),
    ),
    // The host names each call itself, with a text.
    ("runtime-protocol", "/$defs/call_id", Kind::Id("CallId")),
    ("runtime-protocol", "/$defs/json_object", Kind::Object),
    // The shell service names the variable and the launch step that is wrong.
    (
        "session-services",
        "/$defs/shell_launch/properties/env/anyOf/0",
        Kind::Object,
    ),
    (
        "session-services",
        "/$defs/shell_launch/properties/launch_ops",
        Kind::Any,
    ),
    // The type of a parameter in its language goes to the runtime as it came.
    ("symbol", "/$defs/type", Kind::Object),
    // The config code reads a server and names each wrong key.
    (
        "gateway",
        "/$defs/session_create_request/properties/client_extensions",
        Kind::Any,
    ),
    (
        "gateway",
        "/$defs/mcp_server_write/properties/server",
        Kind::Object,
    ),
    // The caller chooses the JSON instructions. The decision route rejects null.
    (
        "gateway",
        "/$defs/decision_question/oneOf/0/properties/instructions",
        Kind::Any,
    ),
    (
        "gateway",
        "/$defs/decision_question/oneOf/1/properties/instructions",
        Kind::Any,
    ),
    (
        "gateway",
        "/$defs/decision_question/oneOf/2/properties/instructions",
        Kind::Any,
    ),
    // An event as it went out, with its payload beside the envelope.
    (
        "gateway",
        "/$defs/session_attached_payload/properties/missed/items",
        Kind::Any,
    ),
];
