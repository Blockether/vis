"""Typed values that the Vis SDK reads and returns."""

from __future__ import annotations

import io
from dataclasses import dataclass
from types import MappingProxyType
from typing import (
    TYPE_CHECKING,
    Annotated,
    Literal,
    Protocol,
    Self,
)

from blockether.vis._backend._proxy import GatewayProxy
from blockether.vis._declare import Extension, Items, ToolTag
from blockether.vis._entities._council_records import (
    CouncilEntry,
    CouncilMember,
    CouncilPage,
    CouncilReply,
    CouncilSource,
    CouncilTask,
    CouncilThread,
)
from blockether.vis._structured import final_answer
from blockether.vis._wire import JSONInput


class AttachmentImage(Protocol):
    """An image that `Attachment.publish` accepts, such as a Pillow image."""

    @property
    def mode(self) -> str: ...
    @property
    def size(self) -> tuple[int, int]: ...
    def convert(self, mode: str, /) -> Self: ...
    def save(self, fp: io.BytesIO, /, *, format: str) -> None: ...


class AttachmentFigure(Protocol):
    """A figure that `Attachment.publish` accepts, such as a Matplotlib figure."""

    def savefig(self, fname: io.BytesIO, /, *, format: str) -> None: ...


@dataclass(frozen=True, slots=True)
class TypeSpec:
    """An inert Python type description. References bound recursive records."""

    kind: Literal[
        "any",
        "null",
        "scalar",
        "opaque",
        "unresolved",
        "union",
        "literal",
        "generic",
        "record",
        "reference",
    ]
    name: str
    description: str = ""
    arguments: tuple[TypeSpec, ...] = ()
    fields: tuple[FieldSpec, ...] = ()
    values: tuple[str | int | bool | None, ...] = ()
    variadic: bool = False
    sequence_field: str | None = None


@dataclass(frozen=True, slots=True)
class FieldSpec:
    """A dataclass field. Default values and factories are never exported or run."""

    name: str
    type: TypeSpec
    required: bool
    has_default: bool
    default_is_none: bool


@dataclass(frozen=True, slots=True)
class ParameterSpec(FieldSpec):
    """A callable parameter. default_source is inert source, or None when unavailable."""

    kind: Literal[
        "positional_only",
        "positional_or_keyword",
        "var_positional",
        "keyword_only",
        "var_keyword",
    ]
    default_source: str | None


@dataclass(frozen=True, slots=True)
class ToolSpec:
    """Typed view of one public callable's authoritative Symbol contract."""

    version: int
    name: str
    tag: ToolTag
    description: str
    signature: str
    parameters: tuple[ParameterSpec, ...]
    returns: TypeSpec


@dataclass(frozen=True, slots=True)
class NamespaceSpec:
    """A public namespace and its callable descendants, with full dotted names."""

    name: str
    members: tuple[ToolSpec, ...]


@dataclass(frozen=True, slots=True)
class HelpDocument:
    """Generated reference text, not captured CLI output or an operation result."""

    tool: str
    text: str


def _catalog_type(contract: _types.SymbolType) -> TypeSpec:
    return TypeSpec(
        kind=contract["kind"],
        name=contract["name"],
        description=contract.get("description", ""),
        arguments=tuple(_catalog_type(item) for item in contract.get("arguments", ())),
        fields=tuple(
            FieldSpec(
                name=item["name"],
                type=_catalog_type(item["type"]),
                required=item["required"],
                has_default=item["has_default"],
                default_is_none=item["default_is_none"],
            )
            for item in contract.get("fields", ())
        ),
        values=tuple(contract.get("values", ())),
        variadic=contract.get("variadic", False),
        sequence_field=contract.get("sequence_field"),
    )


class Catalog:
    """Read-only snapshot of an extension's public tools. Rebuild after a change."""

    def __init__(self, ext: Extension) -> None:
        if not isinstance(ext, Extension):
            raise TypeError("Catalog requires an Extension")
        tools: dict[str, ToolSpec] = {}
        documents: dict[str, str] = {}
        declared: set[str] = set()
        for spec in ext._tool_specs():
            if spec["name"] in declared:
                raise ValueError(f"Duplicate catalog name: {spec['name']}")
            declared.add(spec["name"])
            for member in spec["methods"] if spec["marker"] == "namespace" else (spec,):
                if member["hidden"]:
                    continue
                contract = member["contract"]
                name = contract["name"]
                tools[name] = ToolSpec(
                    version=contract["version"],
                    name=name,
                    tag=contract["tag"],
                    description=contract["description"],
                    signature=contract["signature"],
                    parameters=tuple(
                        ParameterSpec(
                            name=item["name"],
                            kind=item["kind"],
                            type=_catalog_type(item["type"]),
                            required=item["required"],
                            has_default=item["has_default"],
                            default_is_none=item["default_is_none"],
                            default_source=item["default_source"],
                        )
                        for item in contract["parameters"]
                    ),
                    returns=_catalog_type(contract["returns"]),
                )
                documents[name] = f"{name}{contract['signature']}\n\n{member['doc']}"
        entries: dict[str, ToolSpec | NamespaceSpec] = dict(tools)
        for name in tools:
            parts = name.split(".")
            for length in range(1, len(parts)):
                prefix = ".".join(parts[:length])
                entries[prefix] = NamespaceSpec(
                    prefix,
                    tuple(
                        tools[key]
                        for key in sorted(tools)
                        if key.startswith(prefix + ".")
                    ),
                )
        self._entries = MappingProxyType(entries)
        self._documents = MappingProxyType(documents)
        self._roots = tuple(
            entries[name] for name in sorted(entries) if "." not in name
        )

    def spec(
        self,
        name: Annotated[
            str | None, "Full public name; None lists top-level tools and namespaces."
        ] = None,
    ) -> ToolSpec | NamespaceSpec | tuple[ToolSpec | NamespaceSpec, ...]:
        """Inspect declared tools without invoking them. Unknown or hidden names raise ValueError."""
        if name is None:
            return self._roots
        if not isinstance(name, str):
            raise TypeError("Catalog name must be a string or None")
        if name not in self._entries:
            raise ValueError(f"Unknown catalog name: {name!r}")
        return self._entries[name]

    def help(
        self, name: Annotated[str, "Full public tool or namespace name."]
    ) -> HelpDocument:
        """Render the same metadata as doc(). No configuration, authentication or operation runs.

        Raises TypeError for a non-string name, and ValueError for unknown or hidden
        names.
        """
        if not isinstance(name, str):
            raise TypeError("Catalog name must be a string")
        spec = self.spec(name)
        if isinstance(spec, NamespaceSpec):
            text = f"{name}\n\n" + "\n\n".join(
                self._documents[tool.name] for tool in spec.members
            )
        else:
            text = self._documents[name]
        return HelpDocument(name, text)


def _catalog_presentation(
    *,
    phase: str,
    result: object = None,
    error: BaseException | None = None,
    **_: object,
) -> object:
    from blockether.vis.activity import (
        ActivityMarkdown,
        ActivityPresentation,
        ActivityText,
    )

    if phase == "failure":
        return ActivityPresentation("Tool reference", str(error))
    if phase == "start":
        return ActivityPresentation("Tool reference", "Reading declared tool metadata")
    if isinstance(result, HelpDocument):
        text = result.text.encode("utf-8")
        excerpt = text[:16000].decode("utf-8", errors="ignore")
        if len(text) > 16000:
            excerpt += (
                "\nReference excerpt; the complete document is returned to the caller."
            )
        return ActivityPresentation(
            "Tool reference", result.tool, (ActivityMarkdown(excerpt),)
        )
    specs = result if isinstance(result, tuple) else (result,)
    tools = tuple(
        tool
        for spec in specs
        for tool in (spec.members if isinstance(spec, NamespaceSpec) else (spec,))
        if isinstance(tool, ToolSpec)
    )
    return ActivityPresentation(
        "Tool catalog",
        f"{len(tools)} tools",
        (ActivityText("\n".join(tool.name for tool in tools)),) if tools else (),
    )


def _end_only_activity(label: str) -> object:
    """Build the end-only Activity of a quick catalog read without a schema read."""
    from blockether.vis.activity import Activity

    activity = object.__new__(Activity)
    for name, value in (
        ("presenter", "generic"),
        ("label", label),
        ("render", _catalog_presentation),
        ("show_start", False),
    ):
        object.__setattr__(activity, name, value)
    return activity


Catalog.spec.__vis_symbol_activity__ = _end_only_activity("Inspect tool catalog")  # type: ignore[attr-defined]
Catalog.help.__vis_symbol_activity__ = _end_only_activity("Read tool reference")  # type: ignore[attr-defined]


if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._agent import AsyncTurn, Turn
    from blockether.vis._backend._route_methods import Query
    from blockether.vis._backend._transport import (
        JobEvent,
        Response,
        SessionOptions,
        SessionStreamOptions,
        StreamOptions,
    )
    from blockether.vis._backend._transport_types import (
        InputResult,
        InputViewRecord,
        LivePatch,
        LiveResult,
        LiveViewRecord,
        SoundPreset,
        SoundSettings,
        ViewJournalEvent,
        ViewSnapshot,
    )
    from blockether.vis._entities._council_tasks import (
        CouncilWatch,
        Subagent,
        SubagentRecord,
        SubagentTask,
    )
    from blockether.vis._entities._events import read_event
    from blockether.vis._entities.shell import ShellStatus
    from blockether.vis._models import SessionModel
    from blockether.vis._shell_result import ShellResult
    from blockether.vis._structured import OutputAttempt, OutputProblem
    from blockether.vis._types_generated import (
        ActivityBlock,
        ActivityBlockAudio,
        ActivityBlockBadge,
        ActivityBlockCode,
        ActivityBlockCompare,
        ActivityBlockDiff,
        ActivityBlockFile,
        ActivityBlockHeading,
        ActivityBlockImage,
        ActivityBlockMarkdown,
        ActivityBlockProgress,
        ActivityBlockShell,
        ActivityBlockShellOutputItem,
        ActivityBlockSteps,
        ActivityBlockTable,
        ActivityBlockTally,
        ActivityBlockText,
        ActivityBlockVideo,
        ActivityChildRow,
        ActivityContent,
        ActivityCounts,
        ActivityDiffLine,
        ActivityEvidence,
        ActivityEvidenceDiff,
        ActivityEvidenceText,
        ActivityFallback,
        ActivityHandleId,
        ActivityLeafRow,
        ActivityPresenter,
        ActivityProjection,
        ActivityResource,
        ActivityRow,
        ActivitySection,
        ActivitySignal,
        ActivityState,
        ActivityTextFormat,
        ActivityVerdict,
        AgentNote,
        AgentRecords,
        AgentsAgent,
        AgentsAgentRunsItem,
        AgentSpawned,
        AgentsRecord,
        AgentsRecordError,
        AgentsRecordMessagesItem,
        AgentsRecords,
        AgentsRecordStatus,
        AgentsRole,
        AgentsStatus,
        AgentsSubagentTask,
        AgentsSubagentTasks,
        AgentsTeamClock,
        AgentsTimeline,
        AgentsTimelineItemsItem,
        AgentTimeline,
        AppDoorAnswer,
        AppList,
        AppView,
        AppViewPatches,
        AppViewView,
        AttachmentLink,
        AttachResponse,
        AttachTranscript,
        AutomationsAutomation,
        AutomationsAutomationDeleted,
        AutomationsAutomationId,
        AutomationsAutomationList,
        AutomationsAutomationOwner,
        AutomationsCallback,
        AutomationsCronTrigger,
        AutomationsDeleted,
        AutomationsDelivery,
        AutomationsEveryTrigger,
        AutomationsExtensionAutomationKey,
        AutomationsList,
        AutomationsModelPin,
        AutomationsName,
        AutomationsNewTarget,
        AutomationsOnceTrigger,
        AutomationsPersistentTarget,
        AutomationsPrompt,
        AutomationsRun,
        AutomationsRunEventType,
        AutomationsRunList,
        AutomationsRunStatus,
        AutomationsRunTriggerKind,
        AutomationsSecretCreated,
        AutomationsSecretsState,
        AutomationsSessionTarget,
        AutomationsTarget,
        AutomationsTemporaryTarget,
        AutomationsTimestamp,
        AutomationsTrigger,
        AutomationsWebhookEndpoint,
        AutomationsWebhookResult,
        AutomationsWebhookTrigger,
        BlockUpdatedData,
        Capabilities,
        CapabilitySpeechVoice,
        ClientCalls,
        ClientCallsCallsItem,
        ClientLease,
        ClientRelease,
        CommonNonBlankString,
        CommonSnakeCaseId,
        ConfigMachineName,
        ContentBlock,
        ContentBlockAttachment,
        ContentBlockCode,
        ContentBlockConversation,
        ContentBlockError,
        ContentBlockNotice,
        ContentBlockProse,
        ContentBlockReasoning,
        ContentBlockSilence,
        ContentBlockSpeech,
        ContentBlockTool,
        ContentBlockVisual,
        ContentContent,
        ContextPressure,
        CouncilBinding,
        CouncilCursor,
        CouncilEntryId,
        CouncilEntryPage,
        CouncilEntryRecord,
        CouncilMemberRecord,
        CouncilMembers,
        CouncilReadiness,
        CouncilReadinessPingsItem,
        CouncilReadinessRequestsItem,
        CouncilReplyState,
        CouncilSourceRef,
        CouncilSourceRefScope,
        CouncilThreadPage,
        CouncilThreadRecord,
        CouncilWatchTask,
        CursorPage,
        DecisionAnswer,
        DecisionModel,
        DecisionModels,
        DecisionRequest,
        DecisionResult,
        DecisionRouting,
        DecisionUsage,
        DeviceRegistered,
        Devices,
        DeviceTest,
        EmptyObject,
        EventElidedData,
        ExtensionReload,
        ExtensionReloadScopesItem,
        ExtensionsReloadedData,
        FilePreview,
        FilePreviewBinary,
        FilePreviewImage,
        FilePreviewMedia,
        FilePreviewText,
        FileSuggestion,
        FoldEvent,
        Forgotten,
        FsEntry,
        FsListing,
        GatewayDrain,
        GatewayMetrics,
        GatewayStatus,
        GatewayStop,
        GoalTransition,
        Health,
        HealthPart,
        HealthRoot,
        HistoryText,
        HitlAskOptions,
        HookBlock,
        HookEnv,
        HookRepair,
        JobElidedPayload,
        JobEventPayload,
        JSONValue,
        KeepAwake,
        Keybinding,
        KeybindingList,
        KeybindingRunResult,
        MachineOrder,
        McpAppRpcAnswer,
        McpAuthCancelled,
        McpAuthFlow,
        McpDeleted,
        McpServer,
        McpServers,
        McpTest,
        McpTestToolsItem,
        McpTokenStatus,
        MessageAuthor,
        ModelPref,
        ModelsCatalog,
        ModelsCatalogProvidersItem,
        NotificationData,
        OpenapiDocument,
        PreviewImageBytes,
        Project,
        ProjectList,
        ProjectOverview,
        ProjectOverviewProjectsItem,
        ProjectSessionsMoved,
        PromptCacheReading,
        ProtocolCompatibility,
        ProtocolInfo,
        ProtocolSide,
        ProviderAuth,
        ProviderAuthFlow,
        ProviderAuthStatus,
        ProviderBilling,
        ProviderLimitFooterCell,
        ProviderLimitPresentation,
        ProviderLimitRow,
        ProviderLimits,
        ProviderLimitsChangedData,
        ProviderModelModalities,
        ProviderPresets,
        ProviderPricing,
        ProviderPricingTier,
        ProviderReport,
        ProviderReportDynamic,
        ProviderReportError,
        ProviderReportStatic,
        ProviderResetCredits,
        ProviderResetOutcome,
        ProviderStatus,
        ProviderStatusStatus,
        ProviderWindow,
        Proxy,
        QueuePausedData,
        QueuePausedMarker,
        QueueResumedData,
        QueueSendNow,
        QueueSendNowSkippedItem,
        Removed,
        RequestHealth,
        RouterFleet,
        RuntimeList,
        SessionAgent,
        SessionAlert,
        SessionArchive,
        SessionArtifacts,
        SessionAtif,
        SessionAtifAgent,
        SessionAtifFinalMetrics,
        SessionAtifStepsItem,
        SessionBlock,
        SessionContext,
        SessionCreated,
        SessionCreatedData,
        SessionDeletedData,
        SessionEvent,
        SessionEvents,
        SessionEventType,
        SessionForkTurns,
        SessionForkTurnsTurnsItem,
        SessionFsOpen,
        SessionGoal,
        SessionGoalOptions,
        SessionGoalUpdatedData,
        SessionHistory,
        SessionList,
        SessionMatch,
        SessionMatchHitsItem,
        SessionMetrics,
        SessionModelRecord,
        SessionModelUpdatedData,
        SessionOrigin,
        SessionOriginExtension,
        SessionPrompt,
        SessionPromptPart,
        SessionRead,
        SessionResources,
        SessionResourceStop,
        SessionRunOptions,
        SessionSearch,
        SessionSendOptions,
        SessionSlashes,
        SessionSlashesCommandsItem,
        SessionStatusData,
        SessionSuggestions,
        SessionTeam,
        SessionTeamUpdatedData,
        SessionTitleUpdatedData,
        SessionUpdateFields,
        SessionUsage,
        SessionUsageTotals,
        SessionUsageTotalsExtensions,
        SessionUsageTotalsSubagents,
        SessionWrapped,
        Setting,
        SettingLevel,
        SettingOverriddenBy,
        SettingPreviewResult,
        Settings,
        SettingsChangedData,
        SettingsExtension,
        SettingsGroupsItem,
        SettingsProjectExtensions,
        SettingsTarget,
        SettingValue,
        SideCall,
        SideCallTokens,
        SpaceDeleted,
        SpacePage,
        SpaceRecord,
        SpeechCommittedData,
        SpeechInvalidatedData,
        SpeechModels,
        SpeechVoice,
        SpeechVoices,
        Step,
        StepBlock,
        StepRevision,
        StepStatus,
        StepTextData,
        StepUpdatedData,
        StepUserInputItem,
        SubagentTasks,
        SubscriptionReady,
        SubscriptionReadyData,
        Task,
        TaskAcknowledgement,
        TaskCancel,
        TaskEndedData,
        TaskKind,
        TaskList,
        TaskOrigin,
        TaskStartedData,
        TaskState,
        TaskStatus,
        TaskUpdatedData,
        TeamChange,
        ToggleScope,
        TranscriptRecord,
        TranscriptTurn,
        TurnAttachments,
        TurnCancel,
        TurnCancelledData,
        TurnCancelRefusal,
        TurnCancelSuccess,
        TurnComment,
        TurnCompletedData,
        TurnCost,
        TurnCouncil,
        TurnCouncilEntry,
        TurnDelivery,
        TurnExecutionTerminalStatus,
        TurnFailedData,
        TurnFeatures,
        TurnInterruptedData,
        TurnList,
        TurnOpenStatus,
        TurnProgressData,
        TurnProgressDataError,
        TurnProgressDataExtensionWait,
        TurnProgressDataTranscription,
        TurnProgressPayload,
        TurnProgressPayloadError,
        TurnProgressPayloadExtensionWait,
        TurnProgressPayloadTranscription,
        TurnQueuedData,
        TurnQueuedDeletedData,
        TurnQueuedDrainedData,
        TurnQueuedSentData,
        TurnQueuedUpdatedData,
        TurnQueueStep,
        TurnRecord,
        TurnRequestFile,
        TurnSettledStatus,
        TurnStartedData,
        TurnStartedPayload,
        TurnStatus,
        TurnSteps,
        TurnTokens,
        Upload,
        ViewAnchor,
        ViewAppIcon,
        ViewBadgeItem,
        ViewCanvasCard,
        ViewCanvasEdge,
        ViewCanvasMedia,
        ViewCanvasPicture,
        ViewChartSeries,
        ViewCloseData,
        ViewCompareRow,
        ViewDiffPreview,
        ViewLane,
        ViewLink,
        ViewListItem,
        ViewLog,
        ViewMessage,
        ViewOpenData,
        ViewOutcome,
        ViewPatchData,
        ViewPicture,
        ViewRequests,
        ViewRow,
        ViewSceneMesh,
        ViewSceneObject,
        ViewShortcut,
        ViewStep,
        ViewSubmission,
        ViewTableColumn,
        ViewTallySegment,
        ViewThread,
        ViewViewDelta,
        VoiceAdmissionData,
        VoiceJob,
        VoiceLiveCapabilities,
        VoiceLiveClosed,
        VoiceLiveEngines,
        VoiceLiveLimits,
        VoiceLiveProfile,
        VoiceLiveReceipt,
        VoiceLiveRecognizer,
        VoiceLiveSnapshot,
        VoiceLiveSpeech,
        VoiceLiveStart,
        VoiceModel,
        VoicePlaybackData,
        VoiceSpeechData,
        VoiceSpeechText,
        VoiceState,
        VoiceUtteranceData,
        WebBrand,
        WebBrandHref,
        WebBrandLink,
        WebBrandTheme,
        WebLaunch,
        WebLaunchGrant,
    )
    from blockether.vis._types_generated import (
        RuntimeRuntimeDescriptor as RuntimeDescriptor,
    )
    from blockether.vis._types_generated import StreamEvent as Event
    from blockether.vis.activity import ActivityReceipt
    from blockether.vis.events import Signal, Subscription
    from blockether.vis.hitl import Answer
    from blockether.vis.python import PythonRuntime
    from blockether.vis.slash import SlashResult
    from blockether.vis.speech import SpeechAudio, Transcript


# Load these names on demand to avoid import cycles. The generated types take longer to load
# than the rest of the SDK, and most programs need none of them at run time.
def __getattr__(name: str) -> object:
    if name in {"AsyncTurn", "Turn"}:
        from blockether.vis import _agent

        return getattr(_agent, name)
    if name in {"Event", "Response"}:
        from blockether.vis._backend import _transport

        return getattr(_transport, name)
    modules = {
        "ShellResult": "_shell_result",
        "ShellStatus": "_entities.shell",
        "read_event": "_entities._events",
        "ViewJournalEvent": "_backend._transport_types",
        "CouncilWatch": "_entities._council_tasks",
        "InputResult": "_backend._transport_types",
        "InputViewRecord": "_backend._transport_types",
        "JobEvent": "_backend._transport",
        "LivePatch": "_backend._transport_types",
        "LiveResult": "_backend._transport_types",
        "LiveViewRecord": "_backend._transport_types",
        "OutputAttempt": "_structured",
        "OutputProblem": "_structured",
        "Query": "_backend._route_methods",
        "SessionModel": "_models",
        "SessionOptions": "_backend._transport",
        "SessionStreamOptions": "_backend._transport",
        "SoundPreset": "_backend._transport_types",
        "SoundSettings": "_backend._transport_types",
        "StreamOptions": "_backend._transport",
        "Subagent": "_entities._council_tasks",
        "SubagentRecord": "_entities._council_tasks",
        "SubagentTask": "_entities._council_tasks",
        "ViewSnapshot": "_backend._transport_types",
        "ActivityReceipt": "activity",
        "Answer": "hitl",
        "PythonRuntime": "python",
        "Signal": "events",
        "Subscription": "events",
        "SlashResult": "slash",
        "SpeechAudio": "speech",
        "Transcript": "speech",
    }
    if name in modules:
        from importlib import import_module

        return getattr(import_module(f"blockether.vis.{modules[name]}"), name)
    if name in __all__:
        from blockether.vis import _types_generated

        wire = "RuntimeRuntimeDescriptor" if name == "RuntimeDescriptor" else name
        return getattr(_types_generated, wire)
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")


__all__ = [
    "CouncilWatch",
    "InputResult",
    "InputViewRecord",
    "JobEvent",
    "LivePatch",
    "LiveResult",
    "LiveViewRecord",
    "OutputAttempt",
    "OutputProblem",
    "Query",
    "SessionModel",
    "SessionOptions",
    "SessionStreamOptions",
    "SoundPreset",
    "SoundSettings",
    "StreamOptions",
    "Subagent",
    "SubagentRecord",
    "SubagentTask",
    "ViewJournalEvent",
    "ViewSnapshot",
    "AsyncTurn",
    "Event",
    "GatewayProxy",
    "Response",
    "Turn",
    "AttachmentFigure",
    "AttachmentImage",
    "Catalog",
    "FieldSpec",
    "HelpDocument",
    "JSONInput",
    "NamespaceSpec",
    "ParameterSpec",
    "ToolSpec",
    "ToolTag",
    "TypeSpec",
    "AgentNote",
    "AgentRecords",
    "AgentSpawned",
    "AgentTimeline",
    "AgentsAgent",
    "AgentsAgentRunsItem",
    "AgentsRecord",
    "AgentsRecordError",
    "AgentsRecordMessagesItem",
    "AgentsRecords",
    "AgentsRecordStatus",
    "AgentsStatus",
    "AgentsRole",
    "AgentsSubagentTask",
    "AgentsSubagentTasks",
    "AgentsTeamClock",
    "AgentsTimeline",
    "AgentsTimelineItemsItem",
    "Answer",
    "ActivityReceipt",
    "PythonRuntime",
    "Signal",
    "SlashResult",
    "SpeechAudio",
    "Transcript",
    "AppDoorAnswer",
    "AppList",
    "AppView",
    "AppViewView",
    "AppViewPatches",
    "AttachResponse",
    "AttachmentLink",
    "AutomationsAutomation",
    "AutomationsAutomationDeleted",
    "AutomationsAutomationId",
    "AutomationsAutomationList",
    "AutomationsAutomationOwner",
    "AutomationsCallback",
    "AutomationsCronTrigger",
    "AutomationsDeleted",
    "AutomationsDelivery",
    "AutomationsEveryTrigger",
    "AutomationsExtensionAutomationKey",
    "AutomationsList",
    "AutomationsModelPin",
    "AutomationsName",
    "AutomationsNewTarget",
    "AutomationsOnceTrigger",
    "AutomationsPersistentTarget",
    "AutomationsPrompt",
    "AutomationsRun",
    "AutomationsRunEventType",
    "AutomationsRunList",
    "AutomationsRunStatus",
    "AutomationsRunTriggerKind",
    "AutomationsSecretCreated",
    "AutomationsSecretsState",
    "AutomationsSessionTarget",
    "AutomationsTarget",
    "AutomationsTemporaryTarget",
    "AutomationsTimestamp",
    "AutomationsTrigger",
    "AutomationsWebhookEndpoint",
    "AutomationsWebhookResult",
    "AutomationsWebhookTrigger",
    "Capabilities",
    "ClientCalls",
    "ClientCallsCallsItem",
    "ClientLease",
    "ClientRelease",
    "CommonNonBlankString",
    "CommonSnakeCaseId",
    "ConfigMachineName",
    "ContentBlock",
    "ContentBlockConversation",
    "CapabilitySpeechVoice",
    "ContentBlockAttachment",
    "ContentBlockNotice",
    "ContentBlockVisual",
    "ContentBlockSilence",
    "ContentBlockProse",
    "ContentBlockSpeech",
    "ContentBlockCode",
    "ContentBlockTool",
    "ContentBlockReasoning",
    "ContentBlockError",
    "ContentContent",
    "ContextPressure",
    "CouncilBinding",
    "CouncilEntry",
    "CouncilMember",
    "CouncilPage",
    "CouncilReply",
    "CouncilSource",
    "CouncilTask",
    "CouncilThread",
    "CouncilCursor",
    "CouncilEntryId",
    "CouncilEntryPage",
    "CouncilEntryRecord",
    "CouncilMemberRecord",
    "CouncilMembers",
    "CouncilReadiness",
    "CouncilReadinessPingsItem",
    "CouncilReadinessRequestsItem",
    "CouncilReplyState",
    "CouncilSourceRef",
    "CouncilSourceRefScope",
    "CouncilThreadPage",
    "CouncilThreadRecord",
    "CouncilWatchTask",
    "CursorPage",
    "DecisionAnswer",
    "DecisionModel",
    "DecisionModels",
    "DecisionRequest",
    "DecisionResult",
    "DecisionRouting",
    "DecisionUsage",
    "DeviceRegistered",
    "DeviceTest",
    "Devices",
    "EmptyObject",
    "EventElidedData",
    "ExtensionReload",
    "ExtensionReloadScopesItem",
    "ExtensionsReloadedData",
    "FilePreview",
    "FilePreviewText",
    "FilePreviewImage",
    "FilePreviewBinary",
    "FilePreviewMedia",
    "FileSuggestion",
    "FoldEvent",
    "Forgotten",
    "FsEntry",
    "FsListing",
    "GatewayDrain",
    "GatewayMetrics",
    "GatewayStatus",
    "GatewayStop",
    "GoalTransition",
    "Health",
    "HealthPart",
    "HealthRoot",
    "Items",
    "JSONValue",
    "JobElidedPayload",
    "JobEventPayload",
    "KeepAwake",
    "Keybinding",
    "KeybindingList",
    "KeybindingRunResult",
    "MachineOrder",
    "McpAppRpcAnswer",
    "McpAuthCancelled",
    "McpAuthFlow",
    "McpDeleted",
    "McpServer",
    "McpServers",
    "McpTest",
    "McpTestToolsItem",
    "McpTokenStatus",
    "MessageAuthor",
    "ModelPref",
    "ModelsCatalog",
    "ModelsCatalogProvidersItem",
    "NotificationData",
    "OpenapiDocument",
    "PreviewImageBytes",
    "Project",
    "ProjectList",
    "ProjectOverview",
    "ProjectOverviewProjectsItem",
    "ProjectSessionsMoved",
    "PromptCacheReading",
    "ProtocolCompatibility",
    "ProtocolInfo",
    "ProtocolSide",
    "ProviderAuth",
    "ProviderAuthFlow",
    "ProviderAuthStatus",
    "ProviderLimitFooterCell",
    "ProviderLimitPresentation",
    "ProviderLimitRow",
    "ProviderLimits",
    "ProviderLimitsChangedData",
    "ProviderPresets",
    "ProviderReport",
    "ProviderReportDynamic",
    "ProviderReportError",
    "ProviderReportStatic",
    "ProviderResetCredits",
    "ProviderResetOutcome",
    "ProviderStatus",
    "ProviderStatusStatus",
    "ProviderWindow",
    "Proxy",
    "QueuePausedData",
    "QueuePausedMarker",
    "QueueResumedData",
    "QueueSendNow",
    "QueueSendNowSkippedItem",
    "Removed",
    "RequestHealth",
    "RouterFleet",
    "SessionAgent",
    "SessionAlert",
    "SessionArchive",
    "SessionArtifacts",
    "SessionAtif",
    "SessionAtifAgent",
    "SessionAtifFinalMetrics",
    "SessionAtifStepsItem",
    "SessionBlock",
    "SessionContext",
    "SessionPrompt",
    "SessionPromptPart",
    "RuntimeDescriptor",
    "RuntimeList",
    "SessionCreated",
    "SessionCreatedData",
    "SessionDeletedData",
    "SessionEvent",
    "SessionEventType",
    "SessionEvents",
    "SessionForkTurns",
    "SessionForkTurnsTurnsItem",
    "SessionFsOpen",
    "SessionGoal",
    "SessionGoalUpdatedData",
    "SessionUsageTotals",
    "SessionUsageTotalsExtensions",
    "SessionUsageTotalsSubagents",
    "SideCall",
    "SideCallTokens",
    "SpaceDeleted",
    "SpacePage",
    "SpaceRecord",
    "HistoryText",
    "HookBlock",
    "HookEnv",
    "HookRepair",
    "SessionHistory",
    "SessionList",
    "SessionMatch",
    "SessionMatchHitsItem",
    "SessionMetrics",
    "SessionModelRecord",
    "SessionModelUpdatedData",
    "SessionOrigin",
    "SessionOriginExtension",
    "SessionRead",
    "SessionResourceStop",
    "SessionResources",
    "SessionSearch",
    "SessionSlashes",
    "SessionSlashesCommandsItem",
    "SessionStatusData",
    "SessionSuggestions",
    "SessionTeam",
    "SessionTeamUpdatedData",
    "SessionTitleUpdatedData",
    "SessionUsage",
    "SessionWrapped",
    "Setting",
    "SettingLevel",
    "SettingOverriddenBy",
    "SettingPreviewResult",
    "SettingValue",
    "Settings",
    "SettingsChangedData",
    "SettingsExtension",
    "SettingsGroupsItem",
    "SettingsProjectExtensions",
    "SettingsTarget",
    "ShellResult",
    "ShellStatus",
    "SpeechCommittedData",
    "SpeechInvalidatedData",
    "SpeechModels",
    "SpeechVoice",
    "SpeechVoices",
    "SubagentTasks",
    "Subscription",
    "SubscriptionReady",
    "SubscriptionReadyData",
    "Task",
    "TaskAcknowledgement",
    "TaskCancel",
    "TaskEndedData",
    "TaskKind",
    "TaskList",
    "TaskOrigin",
    "TaskStartedData",
    "TaskState",
    "TaskStatus",
    "TaskUpdatedData",
    "TeamChange",
    "ToggleScope",
    "TranscriptRecord",
    "TranscriptTurn",
    "TurnAttachments",
    "TurnCancel",
    "TurnCancelRefusal",
    "TurnCancelSuccess",
    "TurnCancelledData",
    "TurnCompletedData",
    "TurnCost",
    "TurnCouncil",
    "TurnCouncilEntry",
    "TurnDelivery",
    "TurnExecutionTerminalStatus",
    "TurnFailedData",
    "TurnInterruptedData",
    "TurnList",
    "TurnOpenStatus",
    "TurnProgressData",
    "TurnProgressDataExtensionWait",
    "TurnProgressDataTranscription",
    "TurnQueueStep",
    "TurnQueuedData",
    "TurnQueuedDeletedData",
    "TurnQueuedDrainedData",
    "TurnQueuedSentData",
    "TurnQueuedUpdatedData",
    "TurnRecord",
    "HitlAskOptions",
    "SessionGoalOptions",
    "SessionRunOptions",
    "SessionSendOptions",
    "SessionUpdateFields",
    "TurnComment",
    "TurnFeatures",
    "TurnRequestFile",
    "TurnSettledStatus",
    "TurnStartedData",
    "TurnStatus",
    "TurnTokens",
    "Upload",
    "ViewAppIcon",
    "ViewCloseData",
    "ViewLog",
    "ViewOpenData",
    "ViewOutcome",
    "ViewPatchData",
    "ViewRequests",
    "ViewViewDelta",
    "VoiceAdmissionData",
    "VoiceJob",
    "VoiceLiveCapabilities",
    "VoiceLiveClosed",
    "VoiceLiveEngines",
    "VoiceLiveLimits",
    "VoiceLiveProfile",
    "VoiceLiveReceipt",
    "VoiceLiveRecognizer",
    "VoiceLiveSnapshot",
    "VoiceLiveSpeech",
    "VoiceLiveStart",
    "VoiceModel",
    "VoicePlaybackData",
    "VoiceSpeechData",
    "VoiceSpeechText",
    "VoiceState",
    "VoiceUtteranceData",
    "WebBrand",
    "WebBrandHref",
    "WebBrandLink",
    "WebBrandTheme",
    "WebLaunch",
    "WebLaunchGrant",
    "final_answer",
    "read_event",
    "ActivityResource",
    "ActivityBlockAudio",
    "ActivityFallback",
    "ActivityVerdict",
    "StepUpdatedData",
    "ActivityEvidenceText",
    "ActivitySection",
    "StepRevision",
    "ActivityDiffLine",
    "BlockUpdatedData",
    "ActivityBlockProgress",
    "ActivityBlockMarkdown",
    "Step",
    "ActivityBlockImage",
    "ActivityBlockVideo",
    "TurnProgressPayloadExtensionWait",
    "ActivitySignal",
    "StepUserInputItem",
    "ActivityChildRow",
    "AttachTranscript",
    "ActivityBlockHeading",
    "TurnProgressPayload",
    "ActivityPresenter",
    "ActivityBlockShellOutputItem",
    "ActivityBlock",
    "ActivityContent",
    "TurnProgressPayloadTranscription",
    "ActivityEvidenceDiff",
    "StepTextData",
    "TurnSteps",
    "ActivityLeafRow",
    "ActivityRow",
    "ActivityBlockTally",
    "ActivityState",
    "StepStatus",
    "ActivityBlockCompare",
    "TurnProgressPayloadError",
    "TurnProgressDataError",
    "ActivityBlockFile",
    "ActivityBlockTable",
    "ActivityBlockCode",
    "ActivityEvidence",
    "ActivityBlockText",
    "ActivityTextFormat",
    "StepBlock",
    "ActivityBlockDiff",
    "TurnStartedPayload",
    "ActivityBlockSteps",
    "ActivityBlockShell",
    "ActivityProjection",
    "ActivityCounts",
    "ActivityHandleId",
    "ActivityBlockBadge",
    "ViewAnchor",
    "ProviderPricingTier",
    "ProviderPricing",
    "ProviderBilling",
    "ProviderModelModalities",
    "ViewBadgeItem",
    "ViewCanvasCard",
    "ViewCanvasEdge",
    "ViewCanvasMedia",
    "ViewCanvasPicture",
    "ViewChartSeries",
    "ViewCompareRow",
    "ViewDiffPreview",
    "ViewLane",
    "ViewLink",
    "ViewListItem",
    "ViewMessage",
    "ViewPicture",
    "ViewRow",
    "ViewSceneMesh",
    "ViewSceneObject",
    "ViewShortcut",
    "ViewStep",
    "ViewSubmission",
    "ViewTableColumn",
    "ViewTallySegment",
    "ViewThread",
]
