# HTTP API basics

Call the Vis gateway with HTTP requests from any language. This page shows how to get the OpenAPI
document, authenticate requests, and read gateway errors. Each feature page shows the requests for
its tasks.

## When to use

- **Your program is not written in Python.** [Authenticate requests](#authenticate-requests).
  Then open the API page of your feature, for example [Sessions API](sessions-api.md), and select
  **HTTP** at the top of that page.
- **You need the exact request and answer formats.**
  [Get the OpenAPI document](#get-the-openapi-document).
- **A request fails with an error status.** [Handle gateway errors](#handle-gateway-errors).

For typed calls from Python, read [Python SDK](python-sdk.md). To install and run the gateway, read
[Running a gateway](gateway-service.md).

## Before you start

[Start a gateway](gateway-service.md#start-a-local-gateway). For a gateway on another computer,
follow [Connect from another machine](gateway-service.md#connect-from-another-machine). Get its
token from the operator through a secure channel.

## Get the OpenAPI document

The gateway serves its OpenAPI 3.1 document without a token:

```bash
curl -sS http://127.0.0.1:7890/openapi.json -o vis-gateway.json
```

The document has the routes, the request formats, and the answers. Each JSON answer refers to its
schema in `components/schemas`.

## Authenticate requests

Each request needs these headers:

- `x-vis-protocol` with the protocol number of the gateway. `GET /v1/capabilities` returns the
  number as `protocol.protocol`. An incompatible client receives `HTTP 426`.
- `Authorization: Bearer <token>` when the gateway requires a token.
  [Tokens and HTTP 401](gateway-service.md#tokens-and-http-401) tells when it does.

Do not print or commit the token. This setup reads the token and the protocol number one time, and
the `vis_api` function sends both headers. The examples on the feature pages use this function.

```bash
export VIS_GATEWAY_URL=http://127.0.0.1:7890
export VIS_GATEWAY_TOKEN="$(cat "$HOME/.vis/gateway.token")"
export VIS_PROTOCOL="$(curl -sS -H "Authorization: Bearer $VIS_GATEWAY_TOKEN" \
  "$VIS_GATEWAY_URL/v1/capabilities" |
  python3 -c 'import json, sys; print(json.load(sys.stdin)["protocol"]["protocol"])')"

vis_api() {
  curl -sS -H "x-vis-protocol: $VIS_PROTOCOL" -H "Authorization: Bearer $VIS_GATEWAY_TOKEN" "$@"
}
```

## Handle gateway errors

An error answer has a JSON body with `error.type` and `error.message`:

```json
{"error": {"type": "unauthorized", "message": "missing or invalid bearer token"}}
```

| Status | When |
|---|---|
| `401` | The token is missing or not correct. |
| `426` | The type is `incompatible_protocol`. The client and the gateway have no common protocol. Update the client or the gateway to compatible versions. |
| Other `4xx` and `5xx` | The feature page of the route explains the `type`. |

## Repair an event stream gap

An event stream frame has a limit of 1 MiB, including its headers and delimiters. If the gateway
cannot send an event, it sends `event.elided`. The `event_type` field names the omitted event,
and `seq` gives its sequence number. The `reason` is `frame_size` or `replay_unavailable`.
A marker with `event_type: replay` reports a gap in stored events, not one omitted event.

If the frame has a `cursor`, use it to reset the stream position.
The `turn_id` and `view_id` fields identify the affected record if they fit. If the frame does not
identify a record, read the session snapshot.

Save the sequence number before you read the affected state again. Do not reconnect to request the
omitted body. Read the affected turn, view, or session from its HTTP resource. For current
subscription state, read the following resource. Do not use its cursor to skip later stream events.

```text
GET /v1/sessions/<session-id>/events-since?snapshot=true
```

A poll of stored events returns one page and its `cursor`. Use that cursor for the next poll, even
when the page has no events. If a gateway does not return a cursor, read the state again before
assuming that no events are missing.

A fleet frame has `scope: fleet` and no SSE `id` field. If you receive a fleet marker, read the
list again without changing any session cursor. For a voice or speech job frame with
`is_elided: true`, read the job at the resource URL for the stream. Use the job ID from the stream
URL if the marker does not have an `id`.

## Stop work and acknowledge results

A turn cancellation can return HTTP `200` with `accepted: false` and a reason of `no_running_turn`
or `not_running`. The gateway does not cancel queued work in this case.

A Task cancellation can return `requested: false` with a reason of `already_ended` or
`already_requested`. After you read the result of a Council watch Task, send `POST` to
`/v1/sessions/<session-id>/tasks/<task-id>/acknowledge`. The gateway removes the Task from the list
and keeps its result for a limited number of recent Tasks.

## Python response types

Import response types from `blockether.vis.types`. Use these names in annotations for data that your program reads.
The [OpenAPI document](#get-the-openapi-document) gives the fields of each gateway response.
A type name does not send a request. For typed operations, use the feature API pages.

### SDK handles and records

- `types.CouncilWatch`, `types.Subagent`, `types.SubagentRecord`, and `types.SubagentTask` describe managed work.
- `types.JobEvent`, `types.StreamOptions`, and `types.SessionStreamOptions` describe streams and their options.
- `types.Query` describes route query values. `types.SessionOptions` describes session creation options.
- `types.SessionModel` describes the model of the next turn.
- `types.SoundPreset` and `types.SoundSettings` describe machine sound settings.
- `types.OutputAttempt` and `types.OutputProblem` describe structured answer errors.
- `types.ViewJournalEvent` describes an open, patch, or close event in the session stream.
- `types.InputViewRecord`, `types.LiveViewRecord`, `types.InputResult`, `types.LiveResult`, `types.LivePatch`, and
  `types.ViewSnapshot` describe fields in a journal event. `ui.ViewEvent` describes a human action.

### Agents and Council

`types.AgentNote`, `types.AgentRecords`, `types.AgentSpawned`, `types.AgentTimeline`,
`types.AgentsAgent`, `types.AgentsAgentBudgetRequest`, `types.AgentsAgentFilesRequest`,
`types.AgentsAgentRunsItem`, `types.AgentsFileRules`, `types.AgentsFiles`,
`types.AgentsModelPair`, `types.AgentsRecord`, `types.AgentsRecordBudgetRequest`,
`types.AgentsRecordError`, `types.AgentsRecordFilesRequest`, `types.AgentsRecordMessagesItem`,
`types.AgentsRecords`, `types.AgentsRole`.

`types.AgentsRoute`, `types.AgentsSubagentTask`, `types.AgentsSubagentTasks`,
`types.AgentsTeamClock`, `types.AgentsTimeline`, `types.AgentsTimelineItemsItem`,
`types.CouncilBinding`, `types.CouncilCursor`, `types.CouncilEntryId`, `types.CouncilEntryPage`,
`types.CouncilEntryRecord`, `types.CouncilMemberRecord`, `types.CouncilMembers`,
`types.CouncilReadiness`, `types.CouncilReadinessRequestsItem`, `types.CouncilReplyState`,
`types.CouncilSourceRef`, `types.CouncilSourceRefScope`.

`types.CouncilThreadPage`, `types.CouncilThreadRecord`, `types.CouncilWatchTask`,
`types.SubagentTasks`, `types.TeamChange`.

### Automations

`types.AutomationsAutomation`, `types.AutomationsAutomationDeleted`,
`types.AutomationsAutomationId`, `types.AutomationsAutomationList`,
`types.AutomationsAutomationOwner`, `types.AutomationsCallback`, `types.AutomationsCronTrigger`,
`types.AutomationsDeleted`, `types.AutomationsDelivery`, `types.AutomationsEveryTrigger`,
`types.AutomationsExtensionAutomationKey`, `types.AutomationsList`, `types.AutomationsModelPin`,
`types.AutomationsName`, `types.AutomationsNewTarget`, `types.AutomationsOnceTrigger`,
`types.AutomationsPersistentTarget`, `types.AutomationsPrompt`.

`types.AutomationsRun`, `types.AutomationsRunEventType`, `types.AutomationsRunList`,
`types.AutomationsRunStatus`, `types.AutomationsRunTriggerKind`,
`types.AutomationsSecretCreated`, `types.AutomationsSecretsState`,
`types.AutomationsSessionTarget`, `types.AutomationsTarget`, `types.AutomationsTemporaryTarget`,
`types.AutomationsTimestamp`, `types.AutomationsTrigger`, `types.AutomationsWebhookEndpoint`,
`types.AutomationsWebhookResult`, `types.AutomationsWebhookTrigger`.

### Configuration and providers

`types.ConfigMachineName`, `types.ExtensionReload`, `types.ExtensionReloadScopesItem`,
`types.ExtensionsReloadedData`, `types.MachineOrder`, `types.ModelsCatalog`,
`types.ModelsCatalogProvidersItem`, `types.Project`, `types.ProjectList`,
`types.ProjectOverview`, `types.ProjectOverviewProjectsItem`, `types.ProjectSessionsMoved`,
`types.ProviderAuth`, `types.ProviderAuthVariant1`, `types.ProviderAuthVariant2`,
`types.ProviderLimitRow`, `types.ProviderLimits`, `types.ProviderLimitsChangedData`.

`types.ProviderModels`, `types.ProviderPresets`, `types.ProviderReport`,
`types.ProviderReportDynamic`, `types.ProviderReportError`, `types.ProviderReportStatic`,
`types.ProviderResetCredits`, `types.ProviderResetOutcome`, `types.ProviderRetryData`,
`types.ProviderStatus`, `types.ProviderStatusStatus`, `types.ProviderWindow`,
`types.RouterFleet`, `types.RouterPatch`, `types.RouterSelection`, `types.Setting`,
`types.SettingDecidedIn`, `types.SettingOverriddenBy`.

`types.SettingPreviewResult`, `types.SettingValue`, `types.Settings`,
`types.SettingsChangedData`, `types.SettingsExtension`, `types.SettingsGroupsItem`,
`types.SettingsProjectExtensions`, `types.SettingsTarget`, `types.ToggleScope`.

### Connection and status

`types.Capabilities`, `types.ClientCalls`, `types.ClientCallsCallsItem`, `types.ClientLease`,
`types.ClientLeaseExtensions`, `types.ClientRelease`, `types.GatewayDrain`,
`types.GatewayStatus`, `types.GatewayStop`, `types.Handshake`, `types.Health`,
`types.OpenapiDocument`, `types.ProtocolCompatibility`, `types.ProtocolInfo`.

`Client.gateway(url, name=...)` and `AsyncClient.gateway(url, name=...)` set the SDK owner name.
Operations such as `state.set` use this name when no extension owns the call.

`Client.proxy()` and `await AsyncClient.proxy()` return `types.GatewayProxy` when the gateway has a forward proxy.
They return `None` when it is disabled. Use `proxy.proxy_for(link)` to select the proxy for each request.
Do not log the value. The URL contains the gateway token.

### Evaluation and decisions

`types.DecisionAlias`, `types.DecisionAnswer`, `types.DecisionAnswerRouting`,
`types.DecisionJob`, `types.DecisionModel`, `types.DecisionModels`,
`types.DecisionModelsModelsItem`, `types.EvalsAgreement`, `types.EvalsBenchReport`,
`types.EvalsCaseChange`, `types.EvalsCaseComparison`, `types.EvalsDiagnosis`,
`types.EvalsFinding`, `types.EvalsLeaderboard`, `types.EvalsLeaderboardRow`,
`types.EvalsOutcomeCount`, `types.EvalsRouteTest`, `types.EvalsTaskNote`.

`types.EvalsVisStanding`.

### Files and output

`types.ActivityPage`, `types.ActivityReceipt`, `types.AttachmentLink`,
`types.BlockActivityData`, `types.BlockOutputData`, `types.BlockPreviewData`,
`types.BlockStartedData`, `types.ContentBlock`, `types.ContentBlockCompletedData`,
`types.ContentBlockDeltaData`, `types.ContentBlockStartedData`, `types.ContentBlockVariant1`,
`types.ContentBlockVariant10`, `types.ContentBlockVariant11`, `types.ContentBlockVariant2`,
`types.ContentBlockVariant3`, `types.ContentBlockVariant4`, `types.ContentBlockVariant5`.

`types.ContentBlockVariant6`, `types.ContentBlockVariant7`, `types.ContentBlockVariant8`,
`types.ContentBlockVariant9`, `types.ContentContent`, `types.FilePreview`,
`types.FilePreviewVariant1`, `types.FilePreviewVariant2`, `types.FilePreviewVariant3`,
`types.FilePreviewVariant4`, `types.FsEntry`, `types.FsListing`, `types.PreviewImageBytes`,
`types.Upload`.

### Networks and branding

`types.McpAuthCancelled`, `types.McpAuthFlow`, `types.McpDeleted`, `types.McpServer`,
`types.McpServers`, `types.McpTest`, `types.McpTestToolsItem`, `types.McpTokenStatus`,
`types.Proxy`, `types.WebBrand`, `types.WebBrandHref`, `types.WebBrandLink`,
`types.WebBrandTheme`, `types.WebLaunch`, `types.WebLaunchGrant`.

### Sessions, turns, and tasks

`types.IterationCompletedData`, `types.IterationErrorData`, `types.QueuePausedData`,
`types.QueuePausedMarker`, `types.QueueResumedData`, `types.QueueSendNow`,
`types.QueueSendNowSkippedItem`, `types.SessionAgent`, `types.SessionAgentNameUpdatedData`,
`types.SessionAlert`, `types.SessionArchive`, `types.SessionArtifacts`, `types.SessionAtif`,
`types.SessionAtifAgent`, `types.SessionAtifFinalMetrics`, `types.SessionAtifStepsItem`,
`types.SessionBlock`, `types.SessionContext`.

`types.SessionCreated`, `types.SessionCreatedData`, `types.SessionDeletedData`,
`types.SessionEvent`, `types.SessionEventType`, `types.SessionEvents`, `types.SessionForkTurns`,
`types.SessionForkTurnsTurnsItem`, `types.SessionFsOpen`, `types.SessionGoal`,
`types.SessionGoalUpdatedData`, `types.SessionGroupDeleted`, `types.SessionGroupPage`,
`types.SessionGroupRecord`, `types.SessionInspect`, `types.SessionInspectChildrenItem`,
`types.SessionInspectCouncil`, `types.SessionInspectCoverage`.

`types.SessionInspectCurrentTurn1`, `types.SessionInspectCurrentTurn1Cost`,
`types.SessionInspectCurrentTurn1Iteration`, `types.SessionInspectMatchesItem`,
`types.SessionInspectSearch`, `types.SessionInspectSession`,
`types.SessionInspectSessionForkedFrom`, `types.SessionInspectTranscript`,
`types.SessionInspectTurn`, `types.SessionInspectTurnIterationsItem`,
`types.SessionInspectTurnsItem`, `types.SessionList`, `types.SessionMatch`,
`types.SessionMatchHitsItem`, `types.SessionModelPair`, `types.SessionModelRecord`,
`types.SessionModelUpdatedData`, `types.SessionOrigin`.

`types.SessionOriginVariant2`, `types.SessionRead`, `types.SessionRecord`,
`types.SessionResourceLogs`, `types.SessionResourceStop`, `types.SessionResources`,
`types.SessionSearch`, `types.SessionSeq`, `types.SessionSlashes`,
`types.SessionSlashesCommandsItem`, `types.SessionStatusData`, `types.SessionSuggestions`,
`types.SessionTeam`, `types.SessionTeamUpdatedData`, `types.SessionTitleUpdatedData`,
`types.SessionUsage`, `types.SessionUsageUsage`, `types.SessionUsageUsageExtensions`.

`types.SessionUsageUsageSubagents`, `types.SessionWorkspace`, `types.SessionWorkspaceBranches`,
`types.SessionWrapped`, `types.Task`, `types.TaskAcknowledgement`, `types.TaskCancel`,
`types.TaskEndedData`, `types.TaskKind`, `types.TaskList`, `types.TaskOrigin`,
`types.TaskStartedData`, `types.TaskState`, `types.TaskStatus`, `types.TaskUpdatedData`,
`types.Transcript`, `types.TranscriptRecord`, `types.TranscriptTurnsItem`.

`types.TurnAttachments`, `types.TurnCancel`, `types.TurnCancelRefusal`,
`types.TurnCancelSuccess`, `types.TurnCancelledData`, `types.TurnCompletedData`,
`types.TurnCost`, `types.TurnCouncil`, `types.TurnCouncilEntry`,
`types.TurnExecutionTerminalStatus`, `types.TurnFailedData`, `types.TurnInputData`,
`types.TurnInputDataMessagesItem`, `types.TurnList`, `types.TurnOpenStatus`,
`types.TurnProgressData`, `types.TurnProgressDataExtensionWait`,
`types.TurnProgressDataTranscription`.

`types.TurnQueueStep`, `types.TurnQueuedData`, `types.TurnQueuedDeletedData`,
`types.TurnQueuedDrainedData`, `types.TurnQueuedSentData`, `types.TurnQueuedUpdatedData`,
`types.TurnRecord`, `types.TurnSettledStatus`, `types.TurnStartedData`, `types.TurnTokens`,
`types.TurnTrace`.

### Shared values

`types.Answer`, `types.CommonNonBlankString`, `types.CommonSnakeCaseId`, `types.CursorPage`,
`types.EmptyObject`, `types.Forgotten`, `types.Items`, `types.JSONValue`, `types.PythonRuntime`,
`types.Removed`, `types.ShellResult`, `types.SlashResult`.

### Signals and errors

`types.ContextUpdatedData`, `types.EventElidedData`, `types.JobElidedPayload`,
`types.JobEventPayload`, `types.NotificationData`, `types.Signal`, `types.SubscriptionReady`,
`types.SubscriptionReadyData`.

### Speech and devices

`types.DeviceRegistered`, `types.DeviceTest`, `types.Devices`, `types.SpeechAudio`,
`types.SpeechCommittedData`, `types.SpeechInvalidatedData`, `types.SpeechVoice`,
`types.SpeechVoiceLabel`, `types.SpeechVoices`, `types.VoiceAdmissionData`,
`types.VoiceInputOverflowData`, `types.VoiceJob`, `types.VoiceLiveCapabilities`,
`types.VoiceLiveCapabilitiesEngines`, `types.VoiceLiveCapabilitiesEnginesAsr`,
`types.VoiceLiveCapabilitiesEnginesTts`, `types.VoiceLiveCapabilitiesProfile`,
`types.VoiceLiveClosed`.

`types.VoiceLiveLimits`, `types.VoiceLiveReceipt`, `types.VoiceLiveSnapshot`,
`types.VoiceLiveStart`, `types.VoiceModel`, `types.VoicePlaybackData`, `types.VoiceSpeechData`,
`types.VoiceSpeechText`, `types.VoiceState`, `types.VoiceUtteranceData`.

### Views and input

`types.AppDoorAnswer`, `types.AppList`, `types.AppView`, `types.AppViewVariant1`,
`types.AppViewVariant2`, `types.Keybinding`, `types.KeybindingList`,
`types.KeybindingRunResult`, `types.McpAppRpcAnswer`, `types.ViewAppIcon`,
`types.ViewCloseData`, `types.ViewLog`, `types.ViewOpenData`, `types.ViewOutcome`,
`types.ViewPatchData`, `types.ViewPatchSplice`, `types.ViewRequests`, `types.ViewStringEdit`.

`types.ViewViewDelta`, `types.ViewViewDeltaPatch`, `types.ViewViewDeltaPatchOpsItem`,
`types.ViewWatchAwaitBatchReply`, `types.ViewWatchAwaitBatchReplyVariantItem1`,
`types.ViewWatchAwaitBatchReplyVariantItem2`, `types.ViewWatchAwaitBatchReplyVariantItem2Value`,
`types.ViewWatchAwaitBatchReplyVariantItem3`.

## See also

- For the same gateway with typed Python calls, read [Python SDK](python-sdk.md).
- To send messages, follow progress, and manage sessions, read [Sessions API](sessions-api.md).
- To install, secure, and troubleshoot the gateway, read [Running a gateway](gateway-service.md).
