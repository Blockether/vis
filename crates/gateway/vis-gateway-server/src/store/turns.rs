use super::{restart, *};
#[path = "authors.rs"]
pub(crate) mod authors;
use crate::discovery::{has_live_owner, this_owner};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
#[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
use vis_contract::space_sharing::SpaceTurn;
use vis_contract::{
    calls::StoredCall,
    content::Block,
    extensions::{Caller, StateEntry},
    ids::{BlockId, StepId},
    routing::RoutingEvent,
    sessions::SessionGoal,
    steps::{
        IterationAttachment, Step as ShownStep, StepBlock, StepError, StepStatus, StepUserInput,
    },
    turns::{
        AttachmentAudience, QueueHold, RequestFile, RequestKind, TurnSettledStatus as Settled,
        TurnUtilization,
    },
};
use vis_engine::{
    driver::{Record, Run},
    goal::Goal,
    queue::{SessionQueue, Turn},
    transcript::{Step, ToolResult},
};
use vis_gateway_core::turns::{DirectHistoryScope, StateAnswer};

struct ReplayHistory {
    cursor: db::HistoryCursor,
    history: std::sync::Arc<folds::History>,
    runtime_tool: Option<String>,
    source_key: String,
    tokens: u64,
    last_read: Instant,
}

/// The only step of a slash command.
fn command_step(turn: &str, call: &StoredCall) -> ShownStep {
    let id = StepId::at(turn, 1);
    let block = StepBlock {
        code: call.src.clone().into(),
        scope: call.scope.clone(),
        tag: call.tag.clone(),
        ..StepBlock::new(BlockId::at(&id, 0), 0, StepStatus::Done)
    };
    let mut step = [ShownStep::new(id, 1, 1, StepStatus::Done, vec![block])];
    vis_gateway_core::trace_run::assign(&mut step);
    let [step] = step;
    step
}

// Settled replay contains text and tool pairs, not uploaded media. Bound
// retention by the estimated payload and the number of message allocations.
const MAX_REPLAY_TOKENS: u64 = 2_000_000;
const MAX_REPLAY_MESSAGES: usize = 32_768;
/// Bounds for all sessions together. Many sessions with a short history fit, and a few with
/// a long one.
const MAX_CACHED_TOKENS: u64 = 8_000_000;
const MAX_CACHED_SESSIONS: usize = 128;

/// The settled history of the sessions that asked a model last. The next turn of a session
/// then reads only what is new. A cursor says whether an entry still fits the store.
#[derive(Clone, Default)]
pub(super) struct ReplayCache(std::sync::Arc<std::sync::Mutex<BTreeMap<String, ReplayHistory>>>);

impl ReplayCache {
    fn lock(&self) -> std::sync::MutexGuard<'_, BTreeMap<String, ReplayHistory>> {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn take(&self, sid: &str) -> Option<ReplayHistory> {
        self.lock().remove(sid)
    }

    fn keep(&self, sid: String, entry: ReplayHistory) {
        let mut entries = self.lock();
        entries.insert(sid, entry);
        while entries.len() > MAX_CACHED_SESSIONS
            || entries.values().map(|entry| entry.tokens).sum::<u64>() > MAX_CACHED_TOKENS
        {
            let oldest = entries.iter().min_by_key(|(_, entry)| entry.last_read);
            let Some(key) = oldest.map(|(key, _)| key.clone()) else {
                return;
            };
            entries.remove(&key);
        }
    }
}

/// The payload of a queued turn. A turn alone does not store its input.
#[derive(Serialize)]
struct QueuedTurn<'a> {
    turn: &'a Turn,
    input: &'a vis_gateway_core::turns::Submission,
}

#[derive(Deserialize)]
struct StoredTurn {
    turn: Turn,
    input: vis_gateway_core::turns::Submission,
}

/// Name this process as the owner of the turn in a receipt.
fn own(row: &mut db::NewAggregate<'_>) {
    let index = row.index.get_or_insert_default();
    let this = this_owner();
    index.owner_pid = this.owner_pid;
    index.owner_started_at = this.owner_started_at;
}

/// The owner and the run of a launched-turn receipt.
fn launched(row: db::Aggregate) -> Option<(db::PendingOwner, db::AbandonedRun)> {
    let index = row.index?;
    let owner = db::PendingOwner {
        owner_pid: Some(index.owner_pid?),
        owner_started_at: index.owner_started_at,
    };
    let run = db::AbandonedRun {
        turn_id: row.key.text()?.to_owned(),
        session_id: row.session?,
        state_id: row.turn_state?,
    };
    Some((owner, run))
}

/// What a check of the running turns found.
#[derive(Debug, Default)]
pub(crate) struct Abandoned {
    /// The runs that the store closed now, because their gateway is gone.
    pub(crate) closed: Vec<db::AbandonedRun>,
    /// The other gateway processes that still run a turn.
    pub(crate) owners: Vec<db::PendingOwner>,
}

/// The turn and its input of a stored queued payload.
pub(super) fn queued_turn(payload: &str) -> Option<Turn> {
    let StoredTurn { mut turn, input } = serde_json::from_str(payload).ok()?;
    turn.input = input;
    Some(turn)
}

/// Whether the run is still the running, newest state of its turn.
fn running(db: &dyn db::Store, run: &db::AbandonedRun) -> db::Result<bool> {
    Ok(db.turn_states(&run.turn_id)?.last().is_some_and(|last| {
        last.state_id == run.state_id && last.status == db::TurnStatus::Running
    }))
}

#[cfg(test)]
#[path = "tests/direct_receipt.rs"]
mod direct_receipt_tests;

/// Private metadata alongside the ordinary receipt fields, not part of the turn response.
#[derive(Deserialize, Serialize)]
struct SharedReceipt {
    #[serde(flatten)]
    turn: vis_contract::turns::Turn,
    #[serde(skip_serializing_if = "Option::is_none")]
    mention_message: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    request_fingerprint: Option<[u8; 32]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    direct_history: Option<DirectHistoryScope>,
}

#[derive(Clone, Copy)]
enum ReceiptSource {
    #[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
    Mention,
    Direct([u8; 32]),
}

impl ReceiptSource {
    fn matches(self, message: Option<i64>, fingerprint: Option<[u8; 32]>) -> bool {
        match self {
            #[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
            Self::Mention => message.is_some(),
            Self::Direct(expected) => message.is_none() && fingerprint == Some(expected),
        }
    }
}

impl NativeStore {
    /// Replay an ordinary receipt only if this direct submission has the same original text.
    pub(crate) fn direct_turn_receipt(
        &self,
        sid: String,
        key: String,
        fingerprint: [u8; 32],
    ) -> StoreFuture<'_, Option<vis_contract::turns::Turn>> {
        self.read(move |r| read_receipt_matching(r.db, &sid, &key, true, Some(fingerprint)))
    }
}

fn receipt(turn: &Turn, kind: db::AggregateKind<'static>) -> db::Result<db::NewAggregate<'static>> {
    let key = turn.presentation.idempotency_key.clone();
    let wire = turn.wire();
    let content = match turn.input.sharing.as_ref() {
        Some(sharing) => vis_codec::json::to_string(&SharedReceipt {
            turn: wire,
            mention_message: sharing.message,
            request_fingerprint: sharing.request_fingerprint(),
            direct_history: sharing.direct_history_scope(),
        })?,
        None => vis_codec::json::to_string(&wire)?,
    };
    Ok(db::NewAggregate {
        kind,
        key: db::AggregateKey::Text(turn.turn_id.clone()),
        index: key.map(|key| db::AggregateIndex {
            idempotency_key: Some(key),
            ..Default::default()
        }),
        content: Some(content),
        session: Some(turn.session_id.clone()),
        turn_state: None,
    })
}

/// Read a queue receipt in the target session.
fn read_receipt(
    db: &dyn db::Store,
    sid: &str,
    key: &str,
    by_key: bool,
) -> db::Result<Option<vis_contract::turns::Turn>> {
    read_receipt_matching(db, sid, key, by_key, None)
}

fn read_receipt_matching(
    db: &dyn db::Store,
    sid: &str,
    key: &str,
    by_key: bool,
    fingerprint: Option<[u8; 32]>,
) -> db::Result<Option<vis_contract::turns::Turn>> {
    lookup_receipt(
        db,
        db::AggregateScope::Session(sid),
        key,
        by_key,
        fingerprint.map(ReceiptSource::Direct),
    )
}

fn lookup_receipt(
    db: &dyn db::Store,
    scope: db::AggregateScope<'_>,
    key: &str,
    by_key: bool,
    source: Option<ReceiptSource>,
) -> db::Result<Option<vis_contract::turns::Turn>> {
    let filter = |kind| db::AggregateFilter {
        key: (!by_key).then_some(key),
        scope,
        index: by_key.then_some(db::IndexedBy::IdempotencyKey(key)),
        ..db::AggregateFilter::of(kind)
    };
    for kind in [
        db::AggregateKind::SentTurn,
        db::AggregateKind::LaunchedTurn,
        db::AggregateKind::RemovedSharedTurn,
    ] {
        let Some(row) = db.extension_aggregate_get(&filter(kind))? else {
            continue;
        };
        let receipt = if let Some(source) = source {
            row.content
                .and_then(|content| serde_json::from_str::<SharedReceipt>(&content).ok())
                .filter(|receipt| {
                    source.matches(receipt.mention_message, receipt.request_fingerprint)
                })
                .ok_or(db::Error::Invalid(
                    "The shared request does not match its saved receipt.",
                ))?
                .turn
        } else {
            let Some(turn) = row.content.and_then(|content| {
                serde_json::from_str::<vis_contract::turns::Turn>(&content).ok()
            }) else {
                continue;
            };
            turn
        };
        if kind != db::AggregateKind::LaunchedTurn {
            return Ok(Some(receipt));
        }
        if let Some(sid) = row.session.as_deref()
            && let Some(stored) = db.session_turn(sid, receipt.turn_id.as_str())?
        {
            let stored = turn_wire(sid, stored);
            return Ok(Some(crate::turns::with_queue_facts(stored, receipt)));
        }
        if source.is_some() {
            return Err(db::Error::Invalid(
                "The shared request receipt has no turn.",
            ));
        }
    }
    Ok(None)
}

/// Project the ordinary session after the caller validates current Read consent.
#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(crate) fn shared_history(
    db: &vis_store_sqlite::SqliteStore,
    sid: &str,
    scope: DirectHistoryScope,
) -> Option<vis_contract::space_sharing::SpaceSessionHistory> {
    use vis_gateway_core::turns::Sharing;
    use vis_store_sqlite::ownership::session::{SharedHistorySource, shared_history};

    let turns = shared_history(db, sid, |id, source| match source {
        SharedHistorySource::LaunchReceipt(content) => {
            serde_json::from_str::<SharedReceipt>(content).is_ok_and(|receipt| {
                receipt.turn.session_id.as_str() == sid
                    && receipt.turn.turn_id.as_str() == id
                    && receipt.mention_message.is_none()
                    && receipt.request_fingerprint.is_some()
                    && receipt.direct_history == Some(scope)
            })
        }
        SharedHistorySource::QueuedSharing(content) => serde_json::from_str::<Sharing>(content)
            .is_ok_and(|sharing| {
                sharing.message.is_none()
                    && sharing.request_fingerprint().is_some()
                    && sharing.direct_history_scope() == Some(scope)
            }),
    })
    .ok()?;
    Some(vis_contract::space_sharing::SpaceSessionHistory { turns })
}

/// Look up a mention by its gateway-derived key, independent of the current target token.
#[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
pub(crate) fn shared_mention_status(
    db: &vis_store_sqlite::SqliteStore,
    key: &str,
) -> Option<vis_contract::turns::TurnStatus> {
    shared_submission_status(db, None, key, ReceiptSource::Mention).map(|turn| turn.status)
}

/// Look up a direct request without submitting or advancing a turn.
#[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
pub(crate) fn shared_direct_status(
    db: &vis_store_sqlite::SqliteStore,
    sid: &str,
    key: &str,
    text: &str,
) -> Option<SpaceTurn> {
    let fingerprint = vis_codec::etag::sha256(text.as_bytes());
    shared_submission_status(db, Some(sid), key, ReceiptSource::Direct(fingerprint))
}

#[cfg(any(test, all(unix, feature = "identity-bootstrap")))]
fn shared_submission_status(
    db: &dyn db::Store,
    sid: Option<&str>,
    key: &str,
    source: ReceiptSource,
) -> Option<SpaceTurn> {
    let scope = sid.map_or(db::AggregateScope::Any, db::AggregateScope::Session);
    let receipt = || {
        lookup_receipt(db, scope, key, true, Some(source)).map(|row| {
            row.map(|turn| SpaceTurn {
                id: turn.turn_id.as_str().to_owned(),
                status: turn.status,
            })
        })
    };
    if let Some(turn) = receipt().ok()? {
        return Some(turn);
    }
    for row in db.list_pending_turns().ok()?.turns {
        if row.kind != db::PendingKind::Queued || sid.is_some_and(|sid| row.session_id != sid) {
            continue;
        }
        let Some(turn) = queued_turn(&row.payload) else {
            continue;
        };
        if turn.turn_id == row.turn_id
            && turn.session_id == row.session_id
            && turn.presentation.idempotency_key.as_deref() == Some(key)
            && turn.input.sharing.is_some_and(|sharing| {
                source.matches(sharing.message, sharing.request_fingerprint())
            })
        {
            return Some(SpaceTurn {
                id: row.turn_id,
                status: Status::Queued,
            });
        }
    }
    // Launch atomically replaces the queued row with a receipt.
    receipt().ok().flatten()
}

/// The result as the model read it. Name each field: a field that is lost here changes the
/// old messages, and the next turn pays for all of them again.
fn replay_result(call: StoredCall) -> ToolResult {
    ToolResult {
        stdout: call.stdout,
        model_text: call.model_text,
        error: call.error,
        result_detail: call.result_detail,
        fold_count: call.fold_count,
        fold_span: call.fold_span,
        is_timeout: call.is_timeout,
        unfinished: call.unfinished,
        // The model does not read these.
        fatal: false,
        is_repaired: call.is_repaired,
        display_code: None,
        attachments: Vec::new(),
        activity: None,
    }
}

/// Rebuild a step from its stored calls, not from its live IDs or thinking. `input` has the
/// messages that the user sent into the turn and this step received.
pub(crate) fn stored_step(
    step: db::ReplayIteration,
    turn: u64,
    runtime_tool: Option<&str>,
    source_key: &str,
    input: Vec<vis_llm_providers::canonical::Message>,
) -> Step {
    use vis_engine::transcript::Form;
    use vis_llm_providers::canonical::{Content, Message, Role, ToolCall};
    let mut parts = Vec::new();
    if let Some(text) = step.assistant_prose {
        parts.push(Content::Text { text }.into());
    }
    let mut forms = Vec::with_capacity(step.forms.len());
    for (index, mut row) in step.forms.into_iter().enumerate() {
        let source = row.src.take().unwrap_or_default();
        let mut id = row.tool_call_id.take().unwrap_or_default();
        let mut name = row.tool_name.take().unwrap_or_default();
        if step.is_unfinished {
            // The view of a step has no tool name. A session has one runtime tool.
            name = runtime_tool.unwrap_or_default().to_owned();
            if id.is_empty() {
                id = format!("call_{index}");
            }
        }
        let call = ToolCall {
            input: json!({ (source_key): source }),
            name,
            id,
        };
        if runtime_tool == Some(call.name.as_str()) && !call.id.is_empty() {
            parts.push(Content::ToolCall(call.clone()).into());
        }
        forms.push(Form {
            call,
            code: source,
            display_language: None,
            started_at: None,
            finished_at: 0,
            result: replay_result(row),
        });
    }
    Step {
        position: step.position.max(0) as u64,
        turn_position: Some(turn),
        result_delta: None,
        duration_ms: None,
        model_duration_ms: None,
        no_output_text: None,
        assistant: Message::new(Role::Assistant, parts),
        generated_images: vec![],
        assistant_prose: None,
        forms,
        usage: None,
        selected_route: None,
        model_fallback: None,
        routing_trace: Vec::new(),
        account: None,
        input,
        follow_up: vec![],
        answer: None,
        presentation: None,
        error: None,
    }
}

fn integer(n: u64) -> i64 {
    i64::try_from(n).unwrap_or(i64::MAX)
}
fn model_route(route: &vis_llm_providers::canonical::Route) -> db::ModelRoute {
    db::ModelRoute {
        provider: Some(route.provider.clone()),
        model: Some(route.model.clone()),
    }
}

fn routing(step: &Step) -> Option<db::Routing> {
    let selected = step.selected_route.as_ref();
    let actual = step.assistant.origin.as_deref();
    Some(db::Routing {
        selected: selected.map(model_route),
        actual: actual.or(selected).map(model_route),
        fallback: step.is_llm_fallback(),
    })
    .filter(|route| route.actual.is_some())
}

/// Append the routing trace of a saved step to the log files. A trace is a log, not store
/// data: a failed write loses the trace and keeps the step.
fn log_routing(home: &Path, run: &Run, iteration: &str, events: Vec<RoutingEvent>) {
    if events.is_empty() {
        return;
    }
    let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
    let lines: Vec<_> = (0..)
        .zip(events)
        .map(|(position, mut event)| {
            // An event of the gateway gets an ID in the log.
            event.id = event
                .at_ms
                .and_then(|_| vis_gateway_core::ports::Random::uuid(&crate::server::NativeRandom));
            db::logs::RoutingLine {
                at_ms: now,
                session_id: run.session_id.clone(),
                turn_id: run.turn_id.clone(),
                iteration_id: iteration.to_owned(),
                position,
                event,
            }
        })
        .collect();
    if let Err(error) = db::logs::append_routing(&crate::runtime_dir::logs(home), &lines) {
        glog!("vis: cannot write the routing log: {error}");
    }
}

/// Prepare and queue a write beside the store thread, which serves every session, and beside
/// the worker threads. The turn then waits once, not once for each part, and a caller that
/// goes away does not stop the write between two parts.
async fn beside<T: Send + 'static>(
    work: impl FnOnce() -> StoreResult<T> + Send + 'static,
) -> StoreResult<T> {
    crate::host::spawn_blocking(work)
        .await
        .map_err(|_| StoreError::Failed)?
}

/// A saved step, ready to write.
struct StepWrite {
    position: u64,
    input: db::NewIteration,
    forms: db::PackedForms,
    replay: db::ReplayStep,
    routing: Vec<RoutingEvent>,
}

impl StepWrite {
    fn new(
        home: &Path,
        run: &Run,
        mut step: Step,
        cost_usd: Option<f64>,
        request_health: Option<crate::turns::usage::StepHealth>,
        user_input: Option<Vec<StepUserInput>>,
    ) -> db::Result<Self> {
        tool_output::save(home, &run.session_id, &run.turn_id, &mut step);
        let replay = restart::replay_step(run, &mut step)?;
        let input = db::NewIteration {
            turn_id: run.turn_id.clone(),
            code: step
                .forms
                .iter()
                .map(|f| f.code.as_str())
                .collect::<Vec<_>>()
                .join("\n\n"),
            forms: step.stored_calls(),
            thinking: step.thinking(),
            tokens: tokens(&step),
            llm_routing: routing(&step),
            attachments: core::mem::take(&mut step.generated_images)
                .into_iter()
                .map(|image| db::NewAttachment {
                    kind: Some("image".into()),
                    media_type: image.media_type,
                    audience: Some(AttachmentAudience::User),
                    base64: Some(image.data),
                    ..Default::default()
                })
                .collect(),
            answer: step.answer.clone(),
            error: step.error.as_ref().map(StepError::new),
            cost_usd,
            prompt_cache_reusable_tokens: request_health
                .as_ref()
                .and_then(|health| health.cache.map(|(tokens, _)| tokens)),
            prompt_cache_continuity: request_health
                .as_ref()
                .and_then(|health| health.cache.map(|(_, tag)| tag.into())),
            request_health: request_health.map(|health| health.saved),
            duration_ms: step.duration_ms.map(integer),
            llm_full_duration_ms: step.model_duration_ms.map(integer),
            returned_empty_code: step.forms.is_empty() && step.error.is_none(),
            llm_account: step.account.clone(),
            user_input,
            step_position: Some(integer(step.position)),
            assistant_prose: step.assistant_prose.take(),
            ..Default::default()
        };
        Ok(Self {
            position: step.position,
            forms: db::PackedForms::new(&input)?,
            input,
            replay,
            routing: step.take_routing_events(),
        })
    }
}

fn accounting(steps: &[db::IterationUsage]) -> (Option<db::Tokens>, Option<db::TurnCost>) {
    if steps.is_empty() {
        return (None, None);
    }
    let sum = |get: fn(&db::IterationUsage) -> i64| {
        Some(steps.iter().map(get).fold(0_i64, i64::saturating_add))
    };
    let tokens = db::Tokens {
        input: sum(|s| s.input_tokens),
        output: sum(|s| s.output_tokens),
        cached: sum(|s| s.input_cache_read_tokens),
        cache_created: sum(|s| s.input_cache_write_tokens),
        reasoning: sum(|s| s.output_reasoning_tokens),
        input_regular: sum(|s| {
            s.input_tokens
                .saturating_sub(s.input_cache_write_tokens)
                .saturating_sub(s.input_cache_read_tokens)
                .max(0)
        }),
    };
    let root = steps
        .iter()
        .find_map(|s| s.llm_routing.as_ref()?.actual.as_ref());
    let cost = db::TurnCost {
        total_cost: Some(
            steps
                .iter()
                .map(|s| s.cost_usd + s.cache_warm_cost_usd)
                .sum(),
        ),
        model: root.and_then(|r| r.model.clone()),
        provider: root.and_then(|r| r.provider.clone()),
        account: None,
    };
    (Some(tokens), Some(cost))
}

fn tokens(step: &Step) -> Option<db::Tokens> {
    let u = step.usage.as_ref()?;
    Some(db::Tokens {
        input: Some(integer(u.input)),
        input_regular: Some(integer(u.regular_input())),
        output: Some(integer(u.output)),
        reasoning: Some(integer(u.reasoning)),
        cached: Some(integer(u.cache_read)),
        cache_created: Some(integer(u.cache_write)),
    })
}

fn user_attachment(file: RequestFile) -> Option<db::NewAttachment> {
    // A user row can supply inline bytes but cannot point at a host file or backend key.
    Some(db::NewAttachment {
        media_type: file.media_type?,
        kind: file.kind,
        filename: file.filename,
        reference: file.reference,
        base64: Some(file.base64?),
        origin: file.origin,
        ..db::NewAttachment::default()
    })
}

/// The request as the model got it.
fn sent_request(row: &db::TurnHistory, duty: Option<&crate::turns::Duty>) -> String {
    let request = row.user_request.as_deref().unwrap_or_default();
    row.council.as_ref().map_or_else(
        || request.to_owned(),
        |(entry, author)| crate::turns::council_request(duty, *entry, author, request),
    )
}

/// The prose of the reply that the turn saved.
fn reply_text(row: &db::TurnHistory) -> String {
    let blocks = row.content.iter().flatten();
    let prose: Vec<_> = blocks.filter_map(Block::prose).collect();
    prose.join("\n\n")
}

impl NativeStore {
    /// End the obligations this turn saw, and its own task entry.
    pub(crate) fn interrupt_council(
        &self,
        sid: String,
        turn: String,
        entry: Option<i64>,
        at: i64,
    ) -> StoreFuture<'_, usize> {
        self.call(move |w| w.db.council_interrupt(&sid, &turn, entry, at))
    }

    pub(crate) fn council_input(
        &self,
        sid: String,
        logs: Vec<String>,
    ) -> StoreFuture<'_, Vec<db::CouncilPending>> {
        self.read_now(move |r| {
            let mut rows = Vec::new();
            for log in &logs {
                rows.extend(r.db.council_pending(&sid, log, 20)?);
            }
            rows.sort_unstable_by_key(|row| row.entry_id);
            rows.truncate(20);
            Ok(rows)
        })
    }

    pub(crate) fn acknowledge_council(
        &self,
        sid: String,
        turn: String,
        ids: Vec<i64>,
        at: i64,
    ) -> StoreFuture<'_, usize> {
        self.call(move |w| w.db.council_delivered(&sid, Some(&turn), &ids, at))
    }

    /// Requests this turn saw and has yet to answer.
    pub(crate) fn guest_council_replies(
        &self,
        sid: String,
        turn: String,
        logs: Vec<String>,
    ) -> StoreFuture<'_, Vec<db::OpenRequest>> {
        self.read_now(move |r| {
            let mut rows = Vec::new();
            for log in &logs {
                rows.extend(r.db.council_guest_replies(&sid, &turn, log)?);
            }
            rows.sort_by_key(|row| row.entry_id);
            Ok(rows)
        })
    }

    pub(crate) fn unanswered_council(
        &self,
        sid: String,
        ids: Vec<i64>,
    ) -> StoreFuture<'_, Vec<i64>> {
        self.read_now(move |r| r.db.council_unanswered(&sid, &ids))
    }

    pub(crate) fn prompt_cache(
        &self,
        sid: String,
        turn: String,
    ) -> StoreFuture<
        '_,
        (
            Option<db::SessionStateId>,
            Option<vis_engine::cache::Checkpoint>,
        ),
    > {
        self.read_now(move |r| {
            let Some(turn) = r.db.session_turn(&sid, &turn)? else {
                return Ok((None, None));
            };
            let state = turn.session_state_id;
            let row = r.db.session_prompt_cache(&state).ok().flatten();
            let sent = row.and_then(|row| serde_json::from_str(&row).ok());
            Ok((Some(state), sent))
        })
    }

    pub(crate) fn save_prompt_cache(
        &self,
        state: db::SessionStateId,
        row: String,
        expires_at: i64,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| w.db.session_set_prompt_cache(&state, &row, expires_at))
    }

    pub(crate) fn model_history(
        &self,
        sid: String,
        current: String,
        runtime_tool: Option<String>,
        source_key: String,
        duty: Option<crate::turns::Duty>,
    ) -> StoreFuture<'_, std::sync::Arc<folds::History>> {
        #[cfg(test)]
        if self
            .fail_history_read
            .swap(false, std::sync::atomic::Ordering::Relaxed)
        {
            return self.call(|_| Err(db::Error::Closed));
        }
        let cache = self.replay_history.clone();
        self.read(move |r| {
            use vis_engine::transcript::text_message;
            use vis_llm_providers::canonical::{MessageKind, Role};
            let saved = cache.take(&sid).filter(|cached| {
                cached.runtime_tool == runtime_tool && cached.source_key == source_key
            });
            let mut slice = r.db.model_history_slice(
                &sid,
                &current,
                saved.as_ref().map(|saved| &saved.cursor),
            )?;
            // Space text is not part of the owner’s conversation, even if it looks like /goal.
            slice.rows.retain(|row| !row.from_space);
            let mut history = saved
                .filter(|_| slice.appended)
                .map(|saved| saved.history)
                .unwrap_or_default();
            let mut steps = slice.iterations;
            let ids: Vec<_> = slice
                .rows
                .iter()
                .filter(|row| !row.is_local_command)
                .map(|row| row.session_turn_id.clone())
                .collect();
            let mut labels = r.db.message_authors(&sid, &ids)?;
            delivered::complete(r.db, &sid, &ids, &mut steps)?;
            let mut files = r.db.turns_attachments(&ids, &delivered::NO_BYTES)?;
            for row in slice.rows {
                // The previous turn can still hold this snapshot.
                let history = std::sync::Arc::make_mut(&mut history);
                let start = history.messages.len();
                let authors = labels.remove(&row.session_turn_id).unwrap_or_default();
                let request = sent_request(&row, duty.as_ref());
                let turn = row.turn_pos as u64 + 1;
                let reply = reply_text(&row);
                history.record_author(turn, &authors.initial);
                let from_council =
                    |text| text_message(Role::User, text).with_kind(MessageKind::CouncilMessage);
                let mut input = match row.request_kind {
                    RequestKind::User => authors::initial(&authors.initial, &request),
                    RequestKind::Council => from_council(request),
                };
                if input.parts.kind() == Some(MessageKind::UserRequest) {
                    input.parts.mark_upload_turn(turn);
                }
                if let Some(files) = files.remove(&row.session_turn_id) {
                    delivered::attach_recordings(files, &mut input);
                }
                history.messages.push(input);
                let mut steps = steps
                    .remove(&row.session_turn_id)
                    .unwrap_or_default()
                    .into_iter()
                    .peekable();
                while let Some(mut step) = steps.next() {
                    let iteration = step.position.max(0) as u64;
                    // The reply of the turn follows its steps. A resumed turn asked again for
                    // the text that a stop cut.
                    if step.forms.is_empty()
                        && step.assistant_prose.as_ref().is_some_and(|text| {
                            text.trim() == reply.trim()
                                || (step.is_unfinished && steps.peek().is_some())
                        })
                    {
                        step.assistant_prose = None;
                    }
                    for row in &step.user_input {
                        if let Some(author) = authors.queued.get(row.queued_turn_id.as_str()) {
                            history.record_author(turn, author);
                        }
                    }
                    let input = delivered::messages(r.db, &sid, turn, &step, &authors)?;
                    // A fold of the step replaces its calls, not the words of the user.
                    let start = history.messages.len() + input.len();
                    history.messages.extend(
                        stored_step(step, turn, runtime_tool.as_deref(), &source_key, input)
                            .replay(None, Some(turn)),
                    );
                    let end = history.messages.len();
                    // A silent fold still anchors any later summary covering this step.
                    history
                        .steps
                        .insert(vis_engine::fold::Scope { turn, iteration }, start..end);
                }
                if !reply.trim().is_empty() {
                    history.messages.push(
                        text_message(Role::Assistant, reply)
                            .with_kind(MessageKind::AssistantResponse),
                    );
                }
                let notice = match row.status {
                    db::TurnStatus::Interrupted => Some("The previous turn was interrupted."),
                    db::TurnStatus::Error => Some("The previous turn failed."),
                    db::TurnStatus::Done | db::TurnStatus::Running => None,
                };
                if let Some(text) = notice {
                    history
                        .messages
                        .push(text_message(Role::User, text).with_kind(MessageKind::RuntimeNotice));
                }
                if history.messages.len() <= vis_engine::cache::MESSAGE_LIMIT {
                    std::sync::Arc::make_mut(&mut history.fingerprints).extend(
                        history
                            .messages
                            .iter()
                            .skip(start)
                            .map(vis_engine::cache::fingerprint),
                    );
                } else {
                    history.fingerprints = Default::default();
                }
                let suffix = history.messages.get(start..).unwrap_or_default();
                history.estimate.extend(suffix);
                history.chat.append_turn(turn, suffix);
                history.turns.push((turn, start..history.messages.len()));
            }
            let tokens = history
                .estimate
                .estimated_tokens()
                .filter(|tokens| *tokens <= MAX_REPLAY_TOKENS);
            if let Some((cursor, tokens)) = slice.cursor.zip(tokens)
                && history.messages.len() <= MAX_REPLAY_MESSAGES
            {
                cache.keep(
                    sid,
                    ReplayHistory {
                        cursor,
                        history: history.clone(),
                        runtime_tool,
                        source_key,
                        tokens,
                        last_read: Instant::now(),
                    },
                );
            }
            Ok(history)
        })
    }

    pub(crate) fn saved_turn(&self, sid: String, id: String) -> StoreFuture<'_, Option<db::Turn>> {
        self.read(move |r| r.db.session_turn(&sid, &id))
    }

    /// Which model the last call of the turn chose and which one ran it.
    pub(crate) fn turn_route(&self, sid: String, turn: String) -> StoreFuture<'_, CallRoute> {
        self.read(move |r| {
            let last = r.db.turn_last_call(&turn)?;
            let last = last
                .as_ref()
                .map(|(id, route)| (id.as_str(), route.as_ref()));
            let logs = crate::runtime_dir::logs(r.home);
            Ok(steps::last_route(&logs, &sid, last))
        })
    }

    /// The output tokens per second of the model, and the context use of the last model call.
    pub(crate) fn turn_measures(
        &self,
        turn: String,
    ) -> StoreFuture<'_, (Option<f64>, Option<TurnUtilization>)> {
        self.read(move |r| {
            let measures = r.db.turn_measures(&turn)?;
            let (ms, output) = (measures.model_ms, measures.model_output_tokens);
            let rate = (ms > 0 && output > 0).then_some(output as f64 * 1000.0 / ms as f64);
            let utilization = measures.last.and_then(|(input, health)| {
                crate::turns::usage::utilization(&health, input, measures.input_tokens)
            });
            Ok((rate, utilization))
        })
    }

    pub(crate) fn save_queue(
        &self,
        sid: String,
        queue: &SessionQueue,
        launch: Option<restart::Checkpoint>,
        sent: Vec<Turn>,
        owner: db::PendingOwner,
        settled: Option<&str>,
    ) -> StoreFuture<'_, Option<db::TurnRun>> {
        let settled_shared = settled.map(str::to_owned);
        let turns: Vec<_> = queue.queued().cloned().collect();
        let removed_shared_receipts = queue
            .removed_shared()
            .map(|turn| receipt(turn, db::AggregateKind::RemovedSharedTurn))
            .collect::<db::Result<_>>();
        let paused = queue.hold();
        self.call(move |w| {
            let turns = turns
                .into_iter()
                .map(|t| {
                    Ok(db::PendingTurnInput {
                        turn_id: t.turn_id.clone(),
                        payload: vis_codec::json::to_string(&QueuedTurn {
                            turn: &t,
                            input: &t.input,
                        })?,
                    })
                })
                .collect::<db::Result<_>>()?;
            let sent_messages = sent
                .iter()
                .map(|turn| {
                    Ok(db::SentMessage {
                        into_turn_id: turn
                            .into_turn_id
                            .clone()
                            .ok_or(db::Error::Invalid("Missing delivery turn."))?,
                        author_person_id: turn.input.author_person_id.clone(),
                        queued_turn_id: turn.turn_id.clone(),
                    })
                })
                .collect::<db::Result<_>>()?;
            let sent_receipts = sent
                .iter()
                .map(|turn| receipt(turn, db::AggregateKind::SentTurn))
                .collect::<db::Result<Vec<_>>>()?;
            let sent_attachments = sent
                .into_iter()
                .filter(|turn| !turn.input.attachments.is_empty())
                .map(|turn| {
                    Ok(db::SentAttachments {
                        queued_turn_id: turn.turn_id,
                        into_turn_id: turn
                            .into_turn_id
                            .ok_or(db::Error::Invalid("Missing delivery turn."))?,
                        attachments: turn
                            .input
                            .attachments
                            .into_iter()
                            .filter_map(user_attachment)
                            .collect(),
                    })
                })
                .collect::<db::Result<_>>()?;
            let update = db::QueueUpdate {
                turns,
                sent_messages,
                sent_receipts,
                settled_shared,
                removed_shared_receipts: removed_shared_receipts?,
                sent_attachments,
                owner,
                hold: paused,
                ..Default::default()
            };
            if let Some(checkpoint) = launch {
                let pending = checkpoint.pending()?;
                let turn = checkpoint.turn;
                let mut row = receipt(&turn, db::AggregateKind::LaunchedTurn)?;
                own(&mut row);
                w.db.claim_recoverable_turn(
                    &db::NewTurn {
                        id: Some(turn.turn_id),
                        session_id: sid,
                        author_person_id: turn.input.author_person_id,
                        user_request: Some(turn.presentation.request),
                        display_request: turn.presentation.display_request,
                        from_space: turn.input.sharing.is_some(),
                        request_kind: if turn.council_entry_id.is_some() {
                            RequestKind::Council
                        } else {
                            RequestKind::User
                        },
                        council_entry_id: turn.council_entry_id,
                        attachments: turn
                            .input
                            .attachments
                            .into_iter()
                            .filter_map(user_attachment)
                            .collect(),
                        status: Some(db::TurnStatus::Running),
                        ..Default::default()
                    },
                    &update,
                    Some(&row),
                    Some(&pending),
                )
                .map(Some)
            } else {
                w.db.replace_session_queue(&sid, &update)?;
                Ok(None)
            }
        })
    }
    pub(crate) fn turn_receipt(
        &self,
        sid: String,
        key: String,
        by_key: bool,
    ) -> StoreFuture<'_, Option<vis_contract::turns::Turn>> {
        self.read(move |r| read_receipt(r.db, &sid, &key, by_key))
    }

    /// Interrupt the running turns whose owner process is gone.
    pub(crate) fn recover_turns(&self, include_this_process: bool) -> StoreFuture<'_, Abandoned> {
        self.call(move |w| {
            let active = w.db.extension_aggregate_list(&db::AggregateFilter {
                without_content: true,
                ..db::AggregateFilter::of(db::AggregateKind::LaunchedTurn)
            })?;
            let mut abandoned = Vec::new();
            let mut owners = Vec::new();
            let mut kept = Vec::new();
            // A gateway leaves many receipts. Ask the system once for each.
            let mut known = HashMap::new();
            for (owner, run) in active.into_iter().filter_map(launched) {
                let live = *known.entry(owner).or_insert_with(|| has_live_owner(owner));
                // Most receipts are of finished turns, and nobody waits for their owner.
                if live && !owners.contains(&owner) && running(&*w.db, &run)? {
                    owners.push(owner);
                }
                if live || (owner == this_owner() && !include_this_process) {
                    kept.push(run.state_id);
                    continue;
                }
                abandoned.push(run);
            }
            let closed = w.db.interrupt_abandoned_runs(&abandoned)?;
            // Before a client can attach: no dead run leaves an open step.
            w.db.interrupt_open_steps(&kept)?;
            Ok(Abandoned { closed, owners })
        })
    }

    /// The running state of a turn that no live process owns: its launch receipt
    /// names this process or a gone one. The caller checks that no run task here
    /// holds the turn.
    pub(crate) fn lost_run(&self, tid: String) -> StoreFuture<'_, Option<db::TurnStateId>> {
        self.read(move |r| {
            let Some(state) =
                r.db.turn_states(&tid)?
                    .pop()
                    .filter(|last| last.status == db::TurnStatus::Running)
            else {
                return Ok(None);
            };
            let receipts = r.db.extension_aggregate_list(&db::AggregateFilter {
                key: Some(&tid),
                without_content: true,
                ..db::AggregateFilter::of(db::AggregateKind::LaunchedTurn)
            })?;
            let owned_elsewhere = receipts
                .into_iter()
                .filter_map(launched)
                .any(|(owner, run)| {
                    run.turn_id == tid && run.state_id == state.state_id && has_live_owner(owner)
                });
            Ok((!owned_elsewhere).then_some(state.state_id))
        })
    }

    /// A running turn of `sid` whose launch receipt names `owner`, as a run left it.
    #[cfg(test)]
    pub(crate) fn running_turn(
        &self,
        sid: String,
        owner: db::PendingOwner,
    ) -> StoreFuture<'_, String> {
        self.call(move |w| {
            let tid = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                status: Some(db::TurnStatus::Running),
                ..Default::default()
            })?;
            let state = w.db.turn_states(&tid)?.remove(0).state_id;
            w.db.extension_aggregate_put(&db::NewAggregate {
                kind: db::AggregateKind::LaunchedTurn,
                key: db::AggregateKey::Text(tid.clone()),
                index: Some(db::AggregateIndex {
                    owner_pid: owner.owner_pid,
                    owner_started_at: owner.owner_started_at,
                    ..Default::default()
                }),
                content: None,
                session: Some(sid),
                turn_state: Some(state),
            })?;
            Ok(tid)
        })
    }

    /// The open step of a turn, as a run left it, or the saved end of that turn.
    #[cfg(test)]
    pub(crate) fn dead_step(&self, tid: String, is_ended: bool) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            let id = vis_contract::ids::StepId::at(&tid, 1);
            let step = ShownStep::new(id, 1, 1, StepStatus::Running, Vec::new());
            w.db.step_put(&tid, None, &db::PackedStep::new(&step.into())?)?;
            if is_ended {
                w.db.turn_finish(&tid, &db::FinishTurn::default())?;
            }
            Ok(())
        })
    }

    pub(crate) fn load_queue(
        &self,
        sid: String,
    ) -> StoreFuture<'_, (Vec<Turn>, Option<QueueHold>)> {
        self.read(move |r| {
            let rows = r.db.list_pending_turns()?;
            let paused = rows.holds.get(&sid).copied();
            let mut turns = Vec::new();
            for row in rows
                .turns
                .into_iter()
                .filter(|row| row.session_id == sid && row.kind == db::PendingKind::Queued)
            {
                let tid = row.turn_id.clone();
                let Some(turn) = queued_turn(&row.payload) else {
                    // A queued request Vis cannot read must not vanish without a trace.
                    glog!(session = sid; "Cannot read the queued turn: {tid}");
                    continue;
                };
                turns.push(turn);
            }
            Ok((turns, paused))
        })
    }
    pub(crate) fn load_goal(&self, sid: String) -> StoreFuture<'_, Option<Goal>> {
        self.read_now(move |r| Ok(r.db.session_goal(&sid)?.map(Goal)))
    }

    /// The goals of the session, oldest first. The last one is the present goal.
    pub(crate) fn session_goals(&self, sid: String) -> StoreFuture<'_, Vec<SessionGoal>> {
        self.read_now(move |r| r.db.session_goals(&sid))
    }

    /// Save the next revision of the goal, and the goal that it replaces in the history.
    pub(crate) fn save_goal(
        &self,
        sid: String,
        goal: Goal,
        ended: Option<Goal>,
    ) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let before = i64::try_from(goal.revision)
                .ok()
                .and_then(|revision| revision.checked_sub(1))
                .ok_or(db::Error::Invalid("Invalid goal revision."))?;
            let ended = ended.as_ref().map(|goal| &goal.0);
            w.db.session_compare_goal(&sid, before, &goal.0, ended)
        })
    }

    pub(crate) fn record_host_command(
        &self,
        run: Run,
        request: String,
        position: u64,
        content: Vec<Block>,
    ) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            let state = run_state(&run);
            let call = StoredCall {
                src: Some(request.clone()),
                tag: Some("user-slash".into()),
                scope: Some(format!("t{position}/i1/f1")),
                ..StoredCall::default()
            };
            let step = db::PackedStep::new(&command_step(&run.turn_id, &call).into())?;
            w.db.step_put(&run.turn_id, Some(&state), &step)?;
            let saved = w.db.iteration_append_run(
                &db::NewIteration {
                    turn_id: run.turn_id,
                    step_position: Some(1),
                    code: request,
                    forms: vec![call],
                    answer: Some(content),
                    duration_ms: Some(0),
                    llm_full_duration_ms: Some(0),
                    ..Default::default()
                },
                &state,
            )?;
            if saved.is_none() {
                return Err(db::Error::Invalid("The host command is not active."));
            }
            Ok(())
        })
    }

    pub(crate) fn turn_record(
        &self,
        run: std::sync::Arc<Run>,
        record: Record,
        cost_usd: Option<f64>,
        request_health: Option<crate::turns::usage::StepHealth>,
        selected: Option<vis_llm_providers::canonical::Route>,
        user_input: Option<Vec<StepUserInput>>,
    ) -> StoreFuture<'_, (bool, Option<db::FinishTurn>, Vec<IterationAttachment>)> {
        match record {
            Record::View(step) => {
                let put = move |w: &mut Worker, step: &db::PackedStep| {
                    let saved = w.db.step_put(&run.turn_id, Some(&run_state(&run)), step)?;
                    Ok((saved, None, vec![]))
                };
                // The first text of a reply waits for this write. An open step is not packed.
                if step.step.status == StepStatus::Running {
                    return self.call(move |w| put(w, &db::PackedStep::new(&step)?));
                }
                let store = self.clone();
                Box::pin(beside(move || {
                    let step = db::PackedStep::new(&step).map_err(store_error)?;
                    store.call_blocking(move |w| put(w, &step))
                }))
            }
            Record::Step(step) => {
                let store = self.clone();
                Box::pin(beside(move || {
                    let step = StepWrite::new(
                        &store.home,
                        &run,
                        *step,
                        cost_usd,
                        request_health,
                        user_input,
                    )
                    .map_err(store_error)?;
                    store.save_step(run, step)
                }))
            }
            record @ (Record::Start(_) | Record::End { .. } | Record::Park { .. }) => {
                self.settle(run, record, cost_usd, selected)
            }
        }
    }

    /// Commit a step that is ready to write, with the files and the publications that the
    /// store thread holds for it.
    fn save_step(
        &self,
        run: std::sync::Arc<Run>,
        step: StepWrite,
    ) -> StoreResult<(bool, Option<db::FinishTurn>, Vec<IterationAttachment>)> {
        let StepWrite {
            position,
            mut input,
            forms,
            replay,
            routing,
        } = step;
        let owner = run.clone();
        let (saved, visible) = self.call_blocking(move |w| {
            input.council_publications = w
                .council_publications
                .remove(&(run.run_id.clone(), position))
                .unwrap_or_default();
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            {
                let mut attachments = w.take_attachments(&run, position);
                attachments.append(&mut input.attachments);
                input.attachments = attachments;
            }
            let saved =
                w.db.iteration_append_checkpoint(&input, &forms, &run_state(&run), &replay)?;
            let visible = match saved.as_deref() {
                Some(id) if !input.attachments.is_empty() => {
                    transcript::descriptors(id, w.db.iteration_attachments_meta(id)?)
                }
                _ => vec![],
            };
            Ok((saved, visible))
        })?;
        let is_saved = saved.is_some();
        if let Some(iteration) = saved {
            log_routing(&self.home, &owner, &iteration, routing);
        }
        Ok((is_saved, None, visible))
    }

    /// Check, end or park a run.
    fn settle(
        &self,
        run: std::sync::Arc<Run>,
        record: Record,
        cost_usd: Option<f64>,
        selected: Option<vis_llm_providers::canonical::Route>,
    ) -> StoreFuture<'_, (bool, Option<db::FinishTurn>, Vec<IterationAttachment>)> {
        self.call(move |w| match record {
            Record::View(_) | Record::Step(_) => {
                Err(db::Error::Invalid("A step is not the end of a run."))
            }
            Record::Start(_) => Ok((
                w.db.turn_run_is_active(&run.turn_id, &run_state(&run))?,
                None,
                vec![],
            )),
            Record::End {
                outcome,
                completed_at,
            } => {
                #[cfg(any(
                    all(
                        any(target_os = "macos", target_os = "linux"),
                        any(target_arch = "aarch64", target_arch = "x86_64")
                    ),
                    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
                ))]
                w.discard_attachments(&run);
                w.council_publications
                    .retain(|(state, _), _| *state != run.run_id);
                let (status, prior) = match outcome.status {
                    Settled::Cancelled => (db::TurnStatus::Interrupted, Some(db::PriorOutcome::Cancelled)),
                    Settled::Interrupted => (db::TurnStatus::Interrupted, None),
                    Settled::Failed => (db::TurnStatus::Error, None),
                    Settled::Suspended => (db::TurnStatus::Done, Some(db::PriorOutcome::Complete)),
                    Settled::Completed | Settled::Sent => (db::TurnStatus::Done, None),
                };
                let steps =
                    w.db.turns_iteration_usage(std::slice::from_ref(&run.turn_id))?;
                let saved = steps
                    .get(&run.turn_id)
                    .map(Vec::as_slice)
                    .unwrap_or_default();
                // A run that stopped on an error does not know its saved step count.
                let iteration_count = integer(outcome.iteration_count)
                    .max(i64::try_from(saved.len()).unwrap_or(i64::MAX));
                // The first routed step already wrote the root route and its account.
                // Steps keep the live sums. Finish recounts them, so a turn that ran
                // across an upgrade ends with the full total.
                let (tokens, mut cost) = accounting(saved);
                // Calls made beside the request are priced here when the turn saved no step to
                // carry them. A saved step already holds their price.
                if let Some(side) = cost_usd {
                    let total = &mut cost.get_or_insert_with(Default::default).total_cost;
                    *total = Some(total.unwrap_or_default() + side);
                }
                // A cancelled first call can have a route but no iteration or usage.
                if let Some(route) = selected {
                    let cost = cost.get_or_insert_with(Default::default);
                    if cost.model.is_none() {
                        cost.model = Some(route.model);
                        cost.provider = Some(route.provider);
                    }
                }
                let duration_ms = w.db.session_turn(&run.session_id, &run.turn_id)?.map(|t| {
                    integer(completed_at)
                        .saturating_sub(t.meta.created_at)
                        .max(0)
                });
                let finish = db::FinishTurn {
                    status: Some(status),
                    duration_ms,
                    tokens,
                    cost,
                    prior_outcome: prior,
                    iteration_count: Some(iteration_count),
                    content: Some(outcome.content),
                    error: outcome.error.map(StepError::new),
                };
                let (written, forgot) = w.db.turn_finish_run_and_forget(
                    &run.turn_id,
                    &run.session_id,
                    &run_state(&run),
                    &finish,
                )?;
                if let Some(error) = forgot {
                    glog!(session = run.session_id; "Cannot clear the finished turn checkpoint: {error}");
                }
                Ok((written, written.then_some(finish), vec![]))
            }
            Record::Park { clean, .. } => {
                #[cfg(any(
                    all(
                        any(target_os = "macos", target_os = "linux"),
                        any(target_arch = "aarch64", target_arch = "x86_64")
                    ),
                    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
                ))]
                w.discard_attachments(&run);
                w.council_publications
                    .retain(|(state, _), _| *state != run.run_id);
                Ok((restart::park(&*w.db, &run, clean)?, None, vec![]))
            }
        })
    }
}

impl NativeStore {
    pub(crate) fn plugin_state(
        &self,
        id: String,
        op: vis_gateway_core::turns::State,
    ) -> StoreFuture<'_, StateAnswer> {
        self.call(move |worker| state(worker, format!("plugin:{id}"), op, false))
    }

    pub(crate) fn sdk_state(
        &self,
        owner: String,
        op: vis_gateway_core::turns::State,
    ) -> StoreFuture<'_, StateAnswer> {
        self.call(move |worker| state(worker, format!("sdk:{owner}"), op, true))
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub(crate) fn extension_caller(&self, sid: String, run: Option<String>) -> StoreResult<Caller> {
        self.call_blocking(move |w| {
            let turn = match run {
                Some(turn) => {
                    w.db.session_turn(&sid, &turn)?
                        .map_or(1, |row| row.meta.position)
                }
                None => 1,
            };
            let is_child = w.db.agent_info(&sid)?.is_some();
            Ok(Caller {
                session_id: sid.into(),
                turn,
                is_child,
            })
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub(crate) fn extension_state(
        &self,
        owner: String,
        op: vis_gateway_core::turns::State,
    ) -> StoreResult<Value> {
        self.call_blocking(move |worker| Ok(state(worker, owner, op, false)?.into_value()))
    }
}

fn state(
    worker: &Worker,
    owner: String,
    op: vis_gateway_core::turns::State,
    sdk: bool,
) -> db::Result<StateAnswer> {
    use vis_gateway_core::turns::State;
    let root = db::AggregateFilter {
        scope: if sdk {
            db::AggregateScope::Any
        } else {
            db::AggregateScope::Global
        },
        ..db::AggregateFilter::of(db::AggregateKind::State(&owner))
    };
    let decode = |row: db::Aggregate| -> db::Result<Value> {
        let content = row.content.as_deref();
        Ok(content.map_or(Ok(Value::Null), serde_json::from_str)?)
    };
    let save = |key: String, value: &Value| {
        let row = db::NewAggregate::state(&owner, key, value)?;
        worker.db.extension_aggregate_put(&row)
    };
    let value = match op {
        State::List => {
            let mut values = serde_json::Map::new();
            for row in worker.db.extension_aggregate_list(&root)? {
                if let Some(key) = row.key.text().map(str::to_owned) {
                    let value = decode(row)?;
                    if sdk || !value.is_null() {
                        values.insert(key, value);
                    }
                }
            }
            Value::Object(values)
        }
        State::Get(key) => {
            let row = worker.db.extension_aggregate_get(&db::AggregateFilter {
                key: Some(&key),
                ..root
            })?;
            return Ok(StateAnswer::Entry(StateEntry {
                found: row.is_some(),
                value: row.map(decode).transpose()?,
            }));
        }
        State::Set(key, value) => {
            save(key, &value)?;
            Value::Null
        }
        State::Delete(key) => {
            worker.db.extension_aggregate_delete(&db::AggregateFilter {
                key: Some(&key),
                ..root
            })?;
            Value::Null
        }
        State::Clear => {
            worker.db.extension_aggregate_delete(&root)?;
            Value::Null
        }
        State::Update(values) => {
            for (k, v) in values {
                save(k, &v)?;
            }
            Value::Null
        }
        State::Pop(key, fallback) => {
            let filter = db::AggregateFilter {
                key: Some(&key),
                ..root
            };
            let row = worker.db.extension_aggregate_get(&filter)?;
            worker.db.extension_aggregate_delete(&filter)?;
            row.map(decode).transpose()?.unwrap_or(fallback)
        }
    };
    Ok(value.into())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn status<'a>(store: &'a NativeStore, tid: &str) -> StoreFuture<'a, db::TurnStatus> {
        let tid = tid.to_owned();
        store.call(move |w| Ok(w.db.turn_states(&tid)?.pop().unwrap().status))
    }

    #[test]
    fn a_receipt_index_keeps_its_stored_form() {
        let pid = std::process::id();
        let index = |old: Option<db::AggregateIndex>| {
            let mut row = db::NewAggregate {
                kind: db::AggregateKind::LaunchedTurn,
                key: db::AggregateKey::Text("turn".into()),
                index: old,
                content: None,
                session: None,
                turn_state: None,
            };
            own(&mut row);
            serde_json::to_string(&row.index).unwrap()
        };
        let sent = db::AggregateIndex {
            idempotency_key: Some("key".into()),
            ..Default::default()
        };
        let at = this_owner().owner_started_at.unwrap();
        let owner = format!(r#""owner_pid":{pid},"owner_started_at":{at}}}"#);
        assert_eq!(index(None), format!("{{{owner}"));
        assert_eq!(
            index(Some(sent)),
            format!(r#"{{"idempotency_key":"key",{owner}"#)
        );
    }

    #[cfg(all(unix, feature = "identity-bootstrap"))]
    #[test]
    fn shared_history_follows_the_persisted_turn() {
        use db::{QueueStore as _, SessionStore as _, TurnStore as _};
        use vis_engine::queue::{Admission, SessionQueue};
        use vis_gateway_core::turns::Submission;

        let store = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&db::NewSession {
                root: "/tmp".into(),
                ..Default::default()
            })
            .unwrap();
        let mut queue = SessionQueue::new(sid.clone());
        for id in ["run", "queued"] {
            queue
                .submit(Admission {
                    turn_id: id.into(),
                    now: 1,
                    previews: Default::default(),
                    input: Submission {
                        request: id.into(),
                        display_request: Some(format!("display {id}")),
                        idempotency_key: Some(format!("key-{id}")),
                        ..Default::default()
                    },
                })
                .unwrap();
        }
        let turn = queue.get("queued").unwrap();
        let pending = db::QueueUpdate {
            turns: vec![db::PendingTurnInput {
                turn_id: turn.turn_id.clone(),
                payload: vis_codec::json::to_string(&QueuedTurn {
                    turn,
                    input: &turn.input,
                })
                .unwrap(),
            }],
            ..Default::default()
        };
        store.replace_session_queue(&sid, &pending).unwrap();
        let assert_history = |status| {
            assert_eq!(
                shared_history(&store, &sid, DirectHistoryScope([0; 32]))
                    .unwrap()
                    .turns,
                [vis_contract::space_sharing::SpaceTurnView::new(
                    turn.turn_id.clone(),
                    status,
                    "display queued".into(),
                )]
            );
        };
        assert_history(Status::Queued);

        let receipt = receipt(turn, db::AggregateKind::LaunchedTurn).unwrap();
        let run = store
            .claim_recoverable_turn(
                &db::NewTurn {
                    id: Some(turn.turn_id.clone()),
                    session_id: sid.clone(),
                    status: Some(db::TurnStatus::Running),
                    user_request: Some(turn.presentation.request.clone()),
                    display_request: turn.presentation.display_request.clone(),
                    ..Default::default()
                },
                &db::QueueUpdate::default(),
                Some(&receipt),
                None,
            )
            .unwrap();
        assert_history(Status::Streaming);
        assert!(
            store
                .turn_finish_run_and_forget(
                    &turn.turn_id,
                    &sid,
                    &run.state_id,
                    &db::FinishTurn {
                        status: Some(db::TurnStatus::Done),
                        ..Default::default()
                    },
                )
                .unwrap()
                .0
        );
        assert_history(Status::Completed);
    }

    #[test]
    fn queued_author_survives_private_storage_only() {
        use vis_engine::queue::{Admission, SessionQueue};
        use vis_gateway_core::turns::Submission;
        let mut queue = SessionQueue::new("session".into());
        for id in ["run", "queued"] {
            queue
                .submit(Admission {
                    turn_id: id.into(),
                    now: 1,
                    previews: Default::default(),
                    input: Submission {
                        author_person_id: Some("verified-member".into()),
                        request: id.into(),
                        ..Default::default()
                    },
                })
                .unwrap();
        }
        let turn = queue.get("queued").unwrap();
        let restored = queued_turn(&json!({"turn":turn,"input":turn.input}).to_string()).unwrap();
        assert_eq!(
            restored.input.author_person_id.as_deref(),
            Some("verified-member")
        );
        assert!(
            !serde_json::to_string(&restored.wire())
                .unwrap()
                .contains("verified-member")
        );
    }

    #[tokio::test]
    async fn a_turn_of_an_old_gateway_settles_once_it_exits_after_startup() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        assert_eq!(opened.await.unwrap(), Ok(()));
        // The old gateway still runs when the new one starts.
        let mut old = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .unwrap();
        let owner = db::PendingOwner {
            owner_pid: Some(i64::from(old.id())),
            owner_started_at: None,
        };
        let sid = new_session(&store).await;
        let tid = store.running_turn(sid, owner).await.unwrap();
        let held = store.recover_turns(false).await.unwrap();
        assert_eq!((held.closed, held.owners), (Vec::new(), vec![owner]));
        assert_eq!(status(&store, &tid).await.unwrap(), db::TurnStatus::Running);
        old.kill().unwrap();
        old.wait().unwrap();
        let left = store.recover_turns(false).await.unwrap();
        assert!(left.owners.is_empty());
        assert_eq!(left.closed[0].turn_id, tid);
        assert_eq!(
            status(&store, &tid).await.unwrap(),
            db::TurnStatus::Interrupted
        );
        drop(store);
        worker.join().unwrap();
    }

    async fn new_session(store: &NativeStore) -> String {
        let row = db::NewSession {
            root: "/tmp".into(),
            ..Default::default()
        };
        store
            .call(move |w| w.db.session_create(&row))
            .await
            .unwrap()
    }

    #[tokio::test]
    async fn a_reused_process_id_does_not_keep_a_dead_turn_running() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        // Another program got the ID after a boot. In a container each gateway has the same ID.
        let mut other = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .unwrap();
        let before = |pid| db::PendingOwner {
            owner_pid: Some(i64::from(pid)),
            owner_started_at: Some(1),
        };
        let mut turns = Vec::new();
        for owner in [before(other.id()), before(std::process::id()), this_owner()] {
            let sid = new_session(&store).await;
            turns.push(store.running_turn(sid, owner).await.unwrap());
        }
        let found = store.recover_turns(false).await.unwrap();
        let mut left = Vec::new();
        for turn in &turns {
            left.push(status(&store, turn).await.unwrap() == db::TurnStatus::Running);
        }
        other.kill().unwrap();
        other.wait().unwrap();
        assert_eq!((left, found.owners), (vec![false, false, true], vec![]));
        assert_eq!(found.closed.len(), 2);
        drop(store);
        worker.join().unwrap();
    }

    /// A client shows the stored steps, so a command needs one too.
    #[tokio::test]
    async fn a_slash_command_has_its_step() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = store
            .call(|w| {
                let session_id = w.db.session_create(&db::NewSession {
                    root: "/tmp".into(),
                    ..Default::default()
                })?;
                let turn_id = w.db.turn_create(&db::NewTurn {
                    session_id: session_id.clone(),
                    status: Some(db::TurnStatus::Running),
                    ..Default::default()
                })?;
                let run_id = w.db.turn_states(&turn_id)?.remove(0).state_id.into_string();
                Ok(Run {
                    session_id,
                    turn_id,
                    run_id,
                })
            })
            .await
            .unwrap();
        let (sid, tid) = (run.session_id.clone(), run.turn_id.clone());
        let command = store.record_host_command(run, "/check now".into(), 1, vec![]);
        command.await.unwrap();
        let found = store.turn_steps(sid, tid.clone(), StepRead::All).await;
        let found = found.unwrap().unwrap();
        assert_eq!(
            json!(found.steps),
            json!([{"id":format!("{tid}:1"),"position":1,"revision":1,"status":"done",
                "run":{"head":1,"kind":"steps"},
                "blocks":[{"id":format!("{tid}:1:0"),"index":0,"status":"done",
                    "code":"/check now","scope":"t1/i1/f1","tag":"user-slash"}]}])
        );
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn a_space_request_is_not_an_owner_command_in_saved_history() {
        use vis_engine::transcript::text_message;
        use vis_llm_providers::canonical::{MessageKind, Role};

        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let (sid, current) = store
            .call(|w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/replay-fixture".into(),
                    ..Default::default()
                })?;
                let request = "/goal Check the build.";
                for from_space in [false, true] {
                    let id = w.db.turn_create(&db::NewTurn {
                        session_id: sid.clone(),
                        user_request: Some(request.into()),
                        from_space,
                        ..Default::default()
                    })?;
                    w.db.iteration_append(&db::NewIteration {
                        turn_id: id.clone(),
                        code: request.into(),
                        ..Default::default()
                    })?;
                    w.db.turn_finish(
                        &id,
                        &db::FinishTurn {
                            status: Some(db::TurnStatus::Done),
                            content: Some(vec![Block::Prose {
                                id: "answer".into(),
                                markdown: if from_space {
                                    "Space answer"
                                } else {
                                    "Owner answer"
                                }
                                .into(),
                            }]),
                            ..Default::default()
                        },
                    )?;
                }
                let goal =
                    Goal::replace(None, "fixture".into(), "Check the build.", None, 1).unwrap();
                w.db.session_compare_goal(&sid, 0, &goal.0, None)?;
                let current = w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    ..Default::default()
                })?;
                Ok((sid, current))
            })
            .await
            .unwrap();
        assert_eq!(store.goal_turn(sid.clone()).await.unwrap(), Some(1));
        let history = store
            .model_history(sid, current, None, "fixture".into(), None)
            .await
            .unwrap();
        assert_eq!(history.messages.len(), 2);
        assert_eq!(
            history.messages[1],
            text_message(Role::Assistant, "Owner answer").with_kind(MessageKind::AssistantResponse)
        );
        drop(store);
        worker.join().unwrap();
    }

    /// The packing and the write of a step are one job. A turn that goes away between them
    /// must not lose the step.
    #[test]
    fn a_step_is_saved_when_its_caller_goes_away() {
        let home = super::super::tests::Shadow::new();
        let runtime = || {
            let mut runtime = tokio::runtime::Builder::new_current_thread();
            runtime.enable_all().build().unwrap()
        };
        let tokio = runtime();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        assert_eq!(tokio.block_on(opened).unwrap(), Ok(()));
        let created = store.call(|w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/tmp".into(),
                ..Default::default()
            })?;
            let tid = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                status: Some(db::TurnStatus::Running),
                ..Default::default()
            })?;
            let state = w.db.turn_states(&tid)?.remove(0).state_id;
            Ok(Run {
                session_id: sid,
                turn_id: tid,
                run_id: state.into_string(),
            })
        });
        let run = tokio.block_on(created).unwrap();
        let id = vis_contract::ids::StepId::at(&run.turn_id, 1);
        let mut view = ShownStep::new(id, 1, 1, StepStatus::Done, Vec::new());
        view.thinking = Some("word ".repeat(4096));
        let mut write = store.turn_record(
            run.clone().into(),
            Record::View(Box::new(view.into())),
            None,
            None,
            None,
            None,
        );
        // The first poll starts the job. Then the caller goes away.
        tokio.block_on(std::future::poll_fn(|cx| {
            let _ = write.as_mut().poll(cx);
            std::task::Poll::Ready(())
        }));
        drop(write);
        // A runtime ends after its blocking jobs.
        drop(tokio);
        let read = StepRead::All;
        let steps = store.turn_steps(run.session_id.clone(), run.turn_id.clone(), read);
        let saved = runtime().block_on(steps).unwrap();
        assert_eq!(saved.map_or(0, |found| found.steps.len()), 1);
        drop(store);
        worker.join().unwrap();
    }

    /// With room for eight sessions, more running sessions than that read their whole history
    /// for every turn.
    #[test]
    fn many_short_histories_stay_and_the_oldest_leaves_first() {
        let start = Instant::now();
        let entry = |age: u64, tokens: u64| ReplayHistory {
            cursor: db::HistoryCursor {
                ticket: 0,
                state: db::SessionStateId::new(""),
                before: 0,
                ordinal: 0,
                version: 0,
            },
            history: Default::default(),
            runtime_tool: None,
            source_key: String::new(),
            tokens,
            last_read: start + std::time::Duration::from_millis(age),
        };
        let cache = ReplayCache::default();
        for index in 0..40 {
            cache.keep(format!("s{index}"), entry(index, 1_000));
        }
        assert_eq!(cache.lock().len(), 40);
        for index in 0..4 {
            cache.keep(
                format!("long{index}"),
                entry(100 + index, MAX_REPLAY_TOKENS),
            );
        }
        // Four long histories fill the bound, so each short one had to go.
        assert_eq!(cache.lock().len(), 4);
        cache.keep("next".into(), entry(200, MAX_REPLAY_TOKENS));
        assert!(cache.take("long0").is_none());
        assert!(cache.take("long1").is_some());
        assert!(cache.take("next").is_some());
    }

    #[tokio::test]
    async fn a_turn_of_a_live_gateway_is_not_lost() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        assert_eq!(opened.await.unwrap(), Ok(()));
        let mut other = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .unwrap();
        let sid = new_session(&store).await;
        let owner = db::PendingOwner {
            owner_pid: Some(i64::from(other.id())),
            owner_started_at: None,
        };
        let held = store.running_turn(sid.clone(), owner).await.unwrap();
        let mine = store.running_turn(sid, this_owner()).await.unwrap();
        let held_run = store.lost_run(held).await.unwrap();
        let mine_run = store.lost_run(mine).await.unwrap();
        other.kill().unwrap();
        other.wait().unwrap();
        assert_eq!(held_run, None);
        assert!(mine_run.is_some());
        drop(store);
        worker.join().unwrap();
    }
}
