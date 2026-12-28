//! The storage traits. Each trait holds the operations of one domain.

use crate::prelude::*;
use vis_contract::{
    activity::HistoryRecord,
    agents::AgentMoment,
    automations::{
        AutomationOwner, AutomationRecord, CallbackRecord, Definition, DueCallback, Run, RunRecord,
        RunStatus,
    },
    content::Block,
    context::Utilization,
    council::{CouncilEntry, CouncilOrigin, CouncilThread},
    sessions::SessionGoal,
    usage::StoredHealth,
    voice::SpeechSegment,
};

/// Revision and last event ID on the active chain, or zero without events.
pub type FoldHead = (u64, u64);

/// A step that runs before a fork commits, with the new session ID and its
/// source/destination checkpoint pairs. An error rolls the fork back.
pub type BeforeCommit<'a> =
    dyn FnMut(&str, &[(RuntimeCheckpoint, RuntimeCheckpoint)]) -> Result<()> + 'a;

/// Sessions, their states, roots, forks and snapshots.
pub trait SessionStore {
    /// Copy the transcript to a new session with its own root, in one
    /// transaction. The hook stages host state before commit and can run
    /// again with new IDs on retry.
    fn session_fork_with_state(
        &self,
        sid: &str,
        through: &str,
        root: &str,
        before_commit: &mut BeforeCommit<'_>,
    ) -> Result<Option<String>>;
    /// The root directory of one session state.
    fn state_root(&self, state: &SessionStateId) -> Result<Option<String>>;
    /// Update the latest state and its project in the same transaction.
    fn session_change_root(&self, session: &str, root: &str) -> Result<()>;
    fn session_search(
        &self,
        channel: Option<&str>,
        query: &str,
        session_ids: Option<&[String]>,
    ) -> Result<Vec<SearchSession>>;
    fn transcript_search(
        &self,
        id: &str,
        query: &str,
        mode: FindMode,
        offset: usize,
        limit: usize,
    ) -> Result<TranscriptSearchPage>;
    fn session_create(&self, input: &NewSession) -> Result<String>;
    fn session_get(&self, id: &str) -> Result<Option<SessionRecord>>;
    /// Whether `owner` has the session. It reads nothing else of the session.
    fn session_is_owned(&self, id: &str, owner: &str) -> Result<bool>;
    /// The number of all sessions of `owner`, also the archived ones. An agent does not count.
    fn session_count(&self, owner: &str) -> Result<u64>;
    /// Recent sessions, taking one from each root before taking another from the same root.
    fn recent_root_sessions(&self, limit: u32) -> Result<Vec<String>>;
    /// The sessions of `ids` that the store has.
    fn sessions_known(&self, ids: &[String]) -> Result<BTreeSet<String>>;
    fn session_page(&self, id: &str) -> Result<Option<SessionPageFacts>>;
    fn session_scope(&self, id: &str) -> Result<Option<SessionScope>>;
    /// The pages of a list, in the order of the list.
    fn session_pages(&self, filter: &SessionListFilter) -> Result<Vec<SessionPageFacts>>;
    fn session_resolve_id(&self, selector: &str) -> Result<Option<String>>;
    /// The sessions of the gateway owner.
    fn session_list(&self, channel: Option<&str>) -> Result<Vec<SessionListRow>>;
    fn session_update_title(&self, id: &str, title: Option<&str>) -> Result<bool>;
    fn session_delete_scope(&self, roots: &[String]) -> Result<Vec<String>>;
    fn session_delete_tree(&self, id: &str) -> Result<DeletedSessionTree>;
    fn session_fork(&self, id: &str, input: &ForkSession) -> Result<Option<SessionStateId>>;
    fn session_states(&self, id: &str) -> Result<Vec<SessionState>>;
    fn session_goal(&self, id: &str) -> Result<Option<SessionGoal>>;
    /// Save the next revision of the goal. `ended` is the goal that this one replaces: it
    /// moves to the history of the session.
    fn session_compare_goal(
        &self,
        id: &str,
        revision: i64,
        goal: &SessionGoal,
        ended: Option<&SessionGoal>,
    ) -> Result<bool>;
    /// The latest goals of the session, oldest first. The last one is the present goal.
    fn session_goals(&self, id: &str) -> Result<Vec<SessionGoal>>;
    /// Replace the previous writer after taking exclusive session ownership.
    fn session_claim_checkpoint(
        &self,
        identity: &CheckpointIdentity,
        generation: &str,
    ) -> Result<Option<CheckpointHead>>;
    /// Publish from the claimed generation and expected artifact, returning pruned artifacts.
    /// None means publication lost ownership.
    fn session_commit_checkpoint(
        &self,
        expected_artifact: Option<&str>,
        row: &RuntimeCheckpoint,
    ) -> Result<Option<Vec<String>>>;
    /// Under the session checkpoint lock, fence stale writers and return retained artifacts.
    fn session_reap_checkpoints(&self, session: &str) -> Result<Vec<String>>;
    fn session_set_model_pref(
        &self,
        id: &str,
        provider: Option<&str>,
        model: Option<&str>,
        account: Option<&str>,
    ) -> Result<()>;
    fn session_set_favorite(&self, id: &str, enabled: bool) -> Result<Option<i64>>;
    fn session_set_archived(&self, id: &str, enabled: bool) -> Result<Option<i64>>;
    /// The JSON text of the last request.
    fn session_prompt_cache(&self, state: &SessionStateId) -> Result<Option<String>>;
    /// Keep the last request of the session until `expires_at`. The store does not read it.
    fn session_set_prompt_cache(
        &self,
        state: &SessionStateId,
        sent: &str,
        expires_at: i64,
    ) -> Result<()>;
    fn snapshot_tree(&self, sid: &str, limit: usize) -> Result<Option<Value>>;
    fn restore_snapshot(&self, tree: &Value, input: &RestoreSnapshot) -> Result<(String, bool)>;
    fn next_task_number(&self, sid: &str) -> Result<i64>;
}

/// Projects, Spaces and read marks.
pub trait NavigationStore {
    fn project_get(&self, id: &str) -> Result<Option<ProjectRecord>>;
    fn project_list(
        &self,
        owner: Option<&str>,
        archive: ArchiveFilter,
    ) -> Result<Vec<ProjectRecord>>;
    fn project_get_by_root(&self, owner: Option<&str>, root: &str)
    -> Result<Option<ProjectRecord>>;
    fn project_create(&self, input: &NewProject) -> Result<ProjectRecord>;
    fn project_update(&self, id: &str, input: &ProjectPatch) -> Result<Option<ProjectRecord>>;
    fn project_delete(&self, id: &str) -> Result<bool>;
    fn session_set_project(&self, sid: &str, pid: Option<&str>) -> Result<String>;
    fn project_reorder_sessions(&self, pid: &str, ids: &[String], adopt: bool) -> Result<usize>;
    fn space_get(&self, id: &str) -> Result<Option<Space>>;
    fn space_list(&self, owner: Option<&str>, archive: ArchiveFilter) -> Result<Vec<Space>>;
    /// No owner means the local owner.
    fn space_create(
        &self,
        owner: Option<&str>,
        name: &str,
        color: Option<SpaceColor>,
    ) -> Result<Space>;
    fn space_update(&self, id: &str, input: &SpacePatch) -> Result<Option<Space>>;
    fn space_delete(&self, id: &str) -> Result<bool>;
    /// Add a session to a Space of the same owner. False means it was already there.
    fn space_add_session(&self, id: &str, sid: &str) -> Result<bool>;
    fn space_remove_session(&self, id: &str, sid: &str) -> Result<bool>;
    fn space_session_ids(&self, id: &str) -> Result<Vec<String>>;
    /// Local sessions whose current directory moves with this project root.
    fn sessions_at_root(&self, root: &str) -> Result<Vec<String>>;
    fn project_session_ids(&self, id: &str) -> Result<Vec<String>>;
    fn session_read_marks(&self, reader: &str) -> Result<BTreeMap<String, i64>>;
    fn session_seed_read_marks(
        &self,
        reader: &str,
        marks: &BTreeMap<String, i64>,
    ) -> Result<Vec<String>>;
    fn session_mark_read(&self, reader: &str, id: &str, seen: i64) -> Result<Option<i64>>;
}

/// Turns, their run state and the saved model context.
pub trait TurnStore {
    /// Persisted senders scoped to turns on this session's active branch.
    fn message_authors(
        &self,
        session: &str,
        turns: &[String],
    ) -> Result<BTreeMap<String, MessageAuthors>>;
    /// A tip is reusable only for the same root branch and SQLite snapshot.
    /// Local writes invalidate a touched prefix through TEMP triggers. A write
    /// through another connection changes the writer's main data version.
    fn model_history_slice(
        &self,
        sid: &str,
        current: &str,
        old: Option<&HistoryCursor>,
    ) -> Result<HistorySlice>;
    fn turn_run_is_active(&self, turn: &str, state: &TurnStateId) -> Result<bool>;
    /// Only the running attempt of the newest turn on the current branch owns the session tip.
    fn turn_run_is_session_tip(&self, sid: &str, turn: &str, state: &TurnStateId) -> Result<bool>;
    fn turn_create(&self, input: &NewTurn) -> Result<String>;
    fn turn_finish(&self, id: &str, finish: &FinishTurn) -> Result<bool>;
    fn turn_finish_run(&self, id: &str, state: &TurnStateId, finish: &FinishTurn) -> Result<bool>;
    /// Finish a turn run and, in the same transaction, remove its pending row
    /// and its saved model steps. A failed removal does not undo the finish; it
    /// is returned as the second value.
    fn turn_finish_run_and_forget(
        &self,
        id: &str,
        sid: &str,
        state: &TurnStateId,
        finish: &FinishTurn,
    ) -> Result<(bool, Option<Error>)>;
    fn turn_states(&self, id: &str) -> Result<Vec<TurnState>>;
    fn session_turns(&self, id: &str) -> Result<Vec<Turn>>;
    fn session_turns_meta(&self, id: &str) -> Result<Vec<TurnMeta>>;
    /// `session_turns_meta` of many sessions, in one read.
    fn sessions_turns_meta(&self, ids: &[String]) -> Result<BTreeMap<String, Vec<TurnMeta>>>;
    /// The facts that a session list shows of `sessions_turns_meta`, for each of `ids`.
    fn sessions_turn_summary(&self, ids: &[String]) -> Result<BTreeMap<String, TurnSummary>>;
    fn session_turn(&self, id: &str, turn: &str) -> Result<Option<Turn>>;
    fn session_read_turns(&self, id: &str, turns: &[String]) -> Result<BTreeMap<String, Turn>>;
    fn session_turn_window(&self, id: &str, limit: i64, offset: Option<i64>) -> Result<TurnWindow>;
    fn turn_history(&self, id: &str) -> Result<Vec<TurnHistory>>;
    fn session_context_tail(&self, sid: &str) -> Result<Option<ContextTail>>;
    /// The route of the newest turn that started after the last model choice. No account is the
    /// primary one of the provider.
    fn session_route(&self, sid: &str) -> Result<Option<TurnRoute>>;
    /// The person chose the session's model. A spawn's own model is not a choice.
    fn session_pinned(&self, _sid: &str) -> Result<bool> {
        Ok(false)
    }
    /// Session token and external change counter for the lifetime of this store.
    fn context_revision(&self, _sid: &str) -> Result<Option<(u64, u64)>> {
        Ok(None)
    }
    fn session_folds(&self, sid: &str) -> Result<FoldFacts> {
        self.fold_snapshot(sid).map(|(_, facts)| facts)
    }
    /// Read the head and its materialized intents in one transaction.
    fn fold_snapshot(&self, sid: &str) -> Result<(FoldHead, FoldFacts)>;
    fn fold_head(&self, sid: &str) -> Result<FoldHead>;
    /// Remove increasing indices and append one intent. Return the committed
    /// head, or None if the active owner or expected head changed.
    fn append_fold(
        &self,
        turn: &str,
        state: &TurnStateId,
        expected: FoldHead,
        removed: &[usize],
        intent: &Value,
    ) -> Result<Option<FoldHead>>;
    /// Advance the branch revision and mark the last measurement stale atomically.
    fn save_folds(
        &self,
        turn: &str,
        state: &TurnStateId,
        prior_revision: u64,
        intents: &Value,
    ) -> Result<bool>;
    fn session_pressure(&self, sid: &str) -> Result<PressureFacts>;
    fn save_pressure(
        &self,
        turn: &str,
        state: &TurnStateId,
        measurement: &Utilization,
    ) -> Result<bool>;
    /// The steps by the id of their image.
    fn session_reinspections(&self, sid: &str) -> Result<BTreeMap<String, Reinspection>>;
    fn save_reinspection(
        &self,
        turn: &str,
        state: &TurnStateId,
        attachment: &str,
        iteration: u64,
    ) -> Result<bool>;
}

/// Iterations of a turn and their trace.
pub trait IterationStore {
    fn iteration_append(&self, input: &NewIteration) -> Result<String>;
    fn iteration_append_run(
        &self,
        input: &NewIteration,
        state: &TurnStateId,
    ) -> Result<Option<String>>;
    /// Commit the model replay data with the client-visible iteration.
    fn iteration_append_checkpoint(
        &self,
        input: &NewIteration,
        forms: &PackedForms,
        state: &TurnStateId,
        replay: &ReplayStep,
    ) -> Result<Option<String>>;
    fn turn_iterations(&self, id: &str, options: IterationReadOptions) -> Result<Vec<Iteration>>;
    /// With `newest`, read only that many of the last model calls of each turn, and the
    /// calls before them back to one with a text or a message of the user.
    fn turns_iterations(
        &self,
        ids: &[String],
        options: IterationReadOptions,
        newest: Option<usize>,
    ) -> Result<BTreeMap<String, Vec<Iteration>>>;
    /// Latest-attempt counters, routing, and the tool forms used to compute usage.
    /// Does not read the code, answer, or request health.
    fn turns_iteration_usage(
        &self,
        ids: &[String],
    ) -> Result<BTreeMap<String, Vec<IterationUsage>>>;
    /// Reads no code, text or output.
    fn turn_measures(&self, id: &str) -> Result<TurnMeasures>;
    fn iterations_meta(&self, ids: &[String]) -> Result<BTreeMap<String, Vec<IterationMeta>>>;
    /// Latest-attempt block counts per turn. Reads no code or output.
    fn turns_block_counts(&self, ids: &[String]) -> Result<BTreeMap<String, BlockCounts>>;
}

/// The stored transcript steps of a turn.
pub trait StepStore {
    /// Upsert the step of the latest attempt by its position. A lower or equal
    /// revision changes nothing. With `state`, write only while that run is active.
    fn step_put(
        &self,
        turn_id: &str,
        state: Option<&TurnStateId>,
        step: &PackedStep,
    ) -> Result<bool>;
    /// The steps of each turn. With `newest`, only that many of the last steps are read in
    /// full. An earlier one has only its id, position, revision and status.
    fn turns_steps(
        &self,
        ids: &[String],
        newest: Option<usize>,
    ) -> Result<BTreeMap<String, Vec<StoredStep>>>;
    /// The steps of each turn that the turn left before their model call was saved.
    fn unfinished_steps(&self, ids: &[String]) -> Result<BTreeMap<String, Vec<ReplayIteration>>>;
    /// The steps of each turn that received messages of the user, with nothing else.
    fn delivered_input(&self, ids: &[String]) -> Result<BTreeMap<String, Vec<ReplayIteration>>>;
    /// Close as interrupted each open step and block that a stopped gateway left.
    /// `keep` names the turn states that a live gateway still runs.
    fn interrupt_open_steps(&self, keep: &[TurnStateId]) -> Result<usize>;
}

/// Attachments of turns and iterations.
pub trait AttachmentStore {
    fn replay_image_meta(&self, session: &str, current: &str) -> Result<Vec<ReplayImage>>;
    /// Resolve (attachment ID, turn ID, iteration) requests against committed steps.
    fn replay_reinspections(
        &self,
        session: &str,
        current: &str,
        requests: &[(&str, &str, u64)],
    ) -> Result<Vec<ReplayImage>>;
    /// Only explicitly selected facts may enter transcript or model attachment reads.
    fn attachment_meta(&self, sid: &str, id: &str, key: &str) -> Result<Option<Value>>;
    fn save_attachment_meta(&self, sid: &str, id: &str, key: &str, value: &Value) -> Result<()>;
    fn attachment_bytes(&self, id: &str) -> Result<Option<Vec<u8>>>;
    /// A blank transcript means silence. None means recognition failed.
    fn save_transcription(
        &self,
        run: &TurnStateId,
        id: &str,
        text: Option<&str>,
        segments: Option<&[SpeechSegment]>,
    ) -> Result<()>;
    fn turns_attachments(
        &self,
        ids: &[String],
        opt: &AttachmentReadOptions,
    ) -> Result<BTreeMap<String, Vec<Attachment>>>;
    /// Attachments delivered into a turn visible to this session.
    fn sent_attachments(
        &self,
        sid: &str,
        queued: &str,
        opt: &AttachmentReadOptions,
    ) -> Result<Vec<Attachment>>;
    fn iteration_attachments_meta(&self, id: &str) -> Result<Vec<AttachmentMeta>>;
    fn iterations_attachments_meta(
        &self,
        ids: &[String],
    ) -> Result<BTreeMap<String, Vec<AttachmentMeta>>>;
    fn session_attachments_meta(&self, id: &str) -> Result<Vec<SessionAttachment<AttachmentMeta>>>;
}

/// Token, cost and request statistics.
pub trait UsageStore {
    fn session_turn_stats(&self, sid: &str) -> Result<Option<TurnStats>>;
    fn all_session_turn_stats(&self, listed_only: bool) -> Result<BTreeMap<String, TurnStats>>;
    /// Input tokens and request health of the latest measured call on the current branch.
    fn session_last_measurement(&self, sid: &str) -> Result<Option<(i64, StoredHealth)>>;
    fn session_usage(&self, sid: &str, include_empty: bool) -> Result<Option<UsageTotals>>;
    fn session_subagent_usage(&self, sid: &str) -> Result<Option<SubagentUsage>>;
    fn session_extension_usage(&self, sid: &str) -> Result<Option<ExtensionUsage>>;
}

/// Agent sessions of a team.
pub trait AgentStore {
    fn agent_info(&self, sid: &str) -> Result<Option<AgentRow>>;
    /// The agents of `sessions`, by session ID.
    fn agents_of(&self, sessions: &[String]) -> Result<Vec<AgentRow>>;
    fn agent_list(&self, leader: Option<&str>) -> Result<Vec<AgentRow>>;
    fn agent_latest_notes(&self, children: &[String]) -> Result<BTreeMap<String, String>>;
    fn team_clocks(
        &self,
        leader: &str,
    ) -> Result<BTreeMap<String, vis_contract::agents::TeamClock>>;
    /// The JSON text of what a child knows of its parent.
    fn agent_checkpoint(&self, sid: &str) -> Result<Option<String>>;
    /// Project one bounded batch of legacy agent checkpoints. Start `cursor` at zero.
    /// A busy writer defers the batch without advancing the cursor. Returns true while work remains.
    fn maintain_agent_checkpoints(
        &self,
        _cursor: &mut i64,
        _project: fn(&str) -> Option<String>,
    ) -> Result<bool> {
        Ok(false)
    }
    fn agent_update(&self, sid: &str, patch: &AgentPatch) -> Result<Option<AgentRow>>;
    /// Count one more step and mark the child as running, unless its leader cancelled it.
    fn agent_claim_iteration(&self, sid: &str) -> Result<AgentClaim>;
    fn agent_resume(&self, sid: &str, turns: u64, now: u64) -> Result<Option<AgentRow>>;
    /// The child that `parent` started with this key.
    fn agent_spawned(&self, parent: &str, key: &str) -> Result<Option<AgentRow>>;
    fn agent_create(&self, input: &AgentCreate) -> Result<AgentRow>;
    fn agent_timeline(&self, sid: &str, since: u64) -> Result<Vec<AgentMoment>>;
    /// The reply of the last turn after the first `after` turns of the child.
    fn agent_answer(&self, sid: &str, after: u64) -> Result<Option<Vec<Block>>>;
}

/// Council entries, replies and wakes.
pub trait CouncilStore {
    fn council_get(&self, id: u64) -> Result<Option<CouncilEntry>>;
    fn council_replay(&self, sid: &str, key: &str) -> Result<Option<CouncilReplay>>;
    /// `infer` must not perform external effects; the writer can retry the operation.
    fn council_insert(
        &self,
        e: &NewCouncilEntry,
        recipients: &[String],
        infer_reply: bool,
    ) -> Result<CouncilReplay>;
    /// Mark a pending ping that no turn can take.
    fn council_unavailable(&self, id: u64, sid: &str) -> Result<usize>;
    /// The entries of a log after the entry `after`, oldest first.
    fn council_page(
        &self,
        gid: &str,
        thread: Option<u64>,
        after: u64,
        limit: u64,
    ) -> Result<Vec<CouncilEntry>>;
    /// The roots of the threads of a log after the root `after`, oldest first.
    fn council_threads(&self, gid: &str, after: u64, limit: u64) -> Result<Vec<CouncilThread>>;
    /// Pending pings belong to the recipient, not to one of its turns.
    fn council_pending(&self, sid: &str, gid: &str, limit: i64) -> Result<Vec<CouncilPending>>;
    /// Read only the obligations already delivered to this active session.
    fn council_guest_replies(&self, sid: &str, turn: &str, space: &str)
    -> Result<Vec<OpenRequest>>;
    fn council_unanswered(&self, sid: &str, ids: &[i64]) -> Result<Vec<i64>>;
    /// `turn` is the recipient turn that showed the pings, if any.
    fn council_delivered(
        &self,
        sid: &str,
        turn: Option<&str>,
        ids: &[i64],
        at: i64,
    ) -> Result<usize>;
    /// Interrupt the obligations that `turn` saw, and its own task `entry`, and
    /// notify each author at `at`.
    fn council_interrupt(
        &self,
        sid: &str,
        turn: &str,
        entry: Option<i64>,
        at: i64,
    ) -> Result<usize>;
    /// Add the current turn of the session to the source of a new entry.
    fn council_source(&self, origin: CouncilOrigin) -> Result<CouncilOrigin>;
}

/// Durable Activity histories.
pub trait ActivityStore {
    /// `reduce` receives the prior durable row. It supplies the complete next row
    /// without external effects. Identity and lifecycle state come from the store.
    fn activity_apply(
        &self,
        sid: &str,
        aid: &str,
        event: &ActivityEdge<'_>,
        reduce: &mut dyn FnMut(Option<&Value>) -> Result<Value>,
    ) -> Result<HistoryRecord>;
    /// The presenter owns search text. The predicate receives a complete row.
    fn activity_records(
        &self,
        sid: &str,
        aid: &str,
        after: i64,
        limit: usize,
        keep: &mut dyn FnMut(&Value) -> bool,
    ) -> Result<Option<ActivityPage>>;
}

/// Secrets that the gateway masks as `[secret:NAME]`.
pub trait SecretStore {
    /// The secrets of `session` and the global ones that have not expired at `now`,
    /// sorted by name. Each value comes back opened.
    fn secret_rows(&self, session: &str, now: i64) -> Result<Vec<SecretRow>>;
    /// Store `row`, replacing the value that its session and name held.
    fn secret_put(&self, row: &SecretRow) -> Result<()>;
    /// Forget `name` in `session`, or the global one when `session` is none.
    fn secret_delete(&self, session: Option<&str>, name: &str) -> Result<bool>;
    /// Delete the rows expired at `now` and those that no key opens, and seal all
    /// rows with a new key when the newest is two days old. Returns how many rows went.
    fn secret_maintain(&self, now: i64) -> Result<usize>;
}

/// Automations, their runs and callback requests.
pub trait AutomationStore {
    fn automation_list(&self) -> Result<Vec<AutomationRecord>>;
    fn automation_get(&self, id: &str) -> Result<Option<AutomationRecord>>;
    fn automation_put(&self, row: &AutomationRecord) -> Result<()>;
    fn automation_delete(&self, id: &str) -> Result<bool>;
    /// Register the automation of an extension. A known one keeps its ID and its paused state.
    fn automation_upsert_owned(
        &self,
        id: &str,
        definition: &Definition,
        owner: &AutomationOwner,
        now: u64,
    ) -> Result<Option<AutomationRecord>>;
    fn automation_delete_owned(&self, extension: &str, root: &str, keep: &[&str]) -> Result<usize>;
    fn automation_delete_other_owners(&self, root: &str, keep: &[&str]) -> Result<usize>;
    fn automation_run(&self, id: &str) -> Result<Option<RunRecord>>;
    /// Link a callback turn before it can have an effect. Only the writer that
    /// creates the turn can invoke the callback, even after a gateway restart.
    fn automation_callback_turn(
        &self,
        id: &str,
        owner: &AutomationOwner,
        owner_pid: i64,
        input: &NewTurn,
    ) -> Result<Option<CallbackTurn>>;
    /// Store a new run, or skip it when the queue is full. `None` for a key that has a run.
    fn automation_claim_run(&self, row: &RunRecord) -> Result<Option<RunRecord>>;
    /// The newest runs first.
    fn automation_runs(&self, filter: AutomationRunFilter<'_>) -> Result<Vec<RunRecord>>;
    fn automation_prune_runs(&self, id: &str, limit: i64) -> Result<usize>;
    fn automation_enqueue_callback(&self, row: &CallbackRecord) -> Result<bool>;
    fn automation_due_callbacks(&self, now: u64, limit: i64) -> Result<Vec<DueCallback>>;
    fn automation_update_callback(&self, row: &CallbackRecord) -> Result<bool>;
    /// A status transition used by both gateway hosts. Starting a queued run
    /// cannot race another gateway into a second run for the same automation.
    fn automation_transition(&self, run: &Run, expected: RunStatus) -> Result<bool>;
}

/// Extension aggregates.
pub trait AggregateStore {
    fn extension_aggregate_put(&self, input: &NewAggregate<'_>) -> Result<()>;
    fn extension_aggregate_get(&self, f: &AggregateFilter<'_>) -> Result<Option<Aggregate>>;
    fn extension_aggregate_list(&self, f: &AggregateFilter<'_>) -> Result<Vec<Aggregate>>;
    fn extension_aggregate_delete(&self, f: &AggregateFilter<'_>) -> Result<usize>;
}

/// Scoped settings of a session.
pub trait SettingStore {
    fn session_settings(&self, id: &str) -> Result<Settings>;
    fn set_session_setting(
        &self,
        id: &str,
        key: &str,
        value: Option<&Value>,
    ) -> Result<Option<Value>>;
    /// The edit can run again if SQLite reports a busy write. Do not send events from it.
    fn edit_session_settings(
        &self,
        id: &str,
        edit: &mut dyn FnMut(&Settings) -> Result<Settings>,
    ) -> Result<Settings>;
}

/// Queued, parked and pending turns.
pub trait QueueStore {
    /// Replace queued rows, the queue hold, and sent receipts in one write.
    fn replace_session_queue(&self, sid: &str, queue: &QueueUpdate) -> Result<()>;
    /// Commit the new turn, its queue changes, and its initial checkpoint together.
    fn claim_recoverable_turn(
        &self,
        turn: &NewTurn,
        queue: &QueueUpdate,
        launch_receipt: Option<&NewAggregate<'_>>,
        checkpoint: Option<&PendingTurnInput>,
    ) -> Result<TurnRun>;
    /// Replace a checkpoint only if the previous owner and active attempt still match.
    fn swap_parked_run(
        &self,
        row: &PendingTurn,
        state: &TurnStateId,
        owner: PendingOwner,
        payload: &str,
    ) -> Result<bool>;
    /// Drop the checkpoint and replay, interrupt the run and hold its queue atomically.
    /// Return false if the checkpoint or newest attempt changed.
    fn abandon_parked_run(&self, row: &PendingTurn, state: Option<&TurnStateId>) -> Result<bool>;
    /// Interrupt the latest run left by a dead gateway and hold its queue.
    fn interrupt_abandoned_run(&self, sid: &str, tid: &str, state: &TurnStateId) -> Result<bool>;
    /// Interrupt each abandoned run in one write transaction. Return the ones that changed.
    ///
    /// A store keeps a launch receipt for each turn, so startup can check
    /// thousands of runs. Check only the runs whose state is still running.
    fn interrupt_abandoned_runs(&self, runs: &[AbandonedRun]) -> Result<Vec<AbandonedRun>>;
    fn delete_pending_turn(&self, id: &str) -> Result<bool>;
    fn parked_run(&self, id: &str) -> Result<Option<PendingTurn>>;
    fn queued_turn(&self, sid: &str, id: &str) -> Result<Option<PendingTurn>>;
    fn list_pending_turns(&self) -> Result<PendingTurns>;
}

/// Reads beside the store thread, on a connection of its own. It refuses writes.
pub trait Reader: std::fmt::Debug + Send {
    /// Run `f` on one snapshot: each read in it sees the same commit.
    fn snapshot(&self, f: &mut dyn FnMut(&dyn Store)) -> Result<()>;
}

/// One storage backend. The gateway owns one value and calls it on its store thread.
pub trait Store:
    SessionStore
    + NavigationStore
    + TurnStore
    + IterationStore
    + StepStore
    + AttachmentStore
    + UsageStore
    + AgentStore
    + CouncilStore
    + ActivityStore
    + AutomationStore
    + SecretStore
    + AggregateStore
    + SettingStore
    + QueueStore
    + std::fmt::Debug
    + Send
{
    /// Open a reader, or `None` when only this value can read the store.
    fn reader(&self) -> Result<Option<Box<dyn Reader>>> {
        Ok(None)
    }

    /// Run a bounded idle batch. True keeps the faster idle cadence.
    fn maintain_storage(&self, _checkpoint: bool) -> Result<bool> {
        Ok(false)
    }

    /// On idle, sweep one batch of request health and expired prompt-cache data.
    /// Return true if more batches may be ready.
    fn maintain_request_data(&self) -> Result<bool> {
        Ok(false)
    }

    /// Release the backend. A later call returns [`Error::Closed`].
    fn close(&mut self);
    /// Compact one bounded batch of legacy model steps and tool forms.
    /// True asks the idle worker to check again.
    fn maintain_json_payloads(&self) -> Result<bool> {
        Ok(false)
    }
}
