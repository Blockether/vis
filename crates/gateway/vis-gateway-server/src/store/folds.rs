//! Save fold intents on the active branch. Project only model input.

use super::*;
use std::{
    ops::Range,
    sync::{Arc, Weak},
};
use tokio::sync::{Mutex, OwnedMutexGuard};
use vis_codec::lock::Lock;
use vis_contract::turns::MessageAuthor;
use vis_engine::{
    fold::{self, FoldError, FoldSnapshot, Intent, Scope, Visibility},
    goal::Goal,
    request_health::HistoryEstimate,
    transcript::{fold_message, project_mixed_folds},
};
use vis_llm_providers::{canonical::Message, codec::chat::History as ChatHistory};

#[derive(Clone, Default)]
pub(crate) struct History {
    pub messages: Vec<Message>,
    authors: BTreeMap<u64, Vec<MessageAuthor>>,
    pub estimate: HistoryEstimate,
    pub chat: ChatHistory,
    pub turns: Vec<(u64, Range<usize>)>,
    pub steps: BTreeMap<Scope, Range<usize>>,
    pub fingerprints: Arc<Vec<vis_engine::cache::Fingerprint>>,
}

#[derive(Clone)]
pub(crate) struct Prior {
    pub start: usize,
    pub count: usize,
    pub history: Arc<History>,
}

/// One visible message and its place in the session.
#[derive(Clone, Debug)]
pub(crate) struct Entry {
    pub message: Message,
    /// The turn and the step. Step zero is the request, the reply and other words of a turn.
    pub place: Scope,
    /// The recent part of the history can start here: at the request of a turn or at the
    /// first message of a step. A tool result is never a start.
    pub is_start: bool,
}

/// The model reads this text after a summary.
#[derive(serde::Serialize)]
struct SummarizedAuthors<'a> {
    summarized_authors: &'a [&'a MessageAuthor],
    grants_authority: bool,
}

fn with_authors(mut message: Message, labels: Option<&Vec<&MessageAuthor>>) -> Message {
    if let Some(labels) = labels {
        let authors = SummarizedAuthors {
            summarized_authors: labels,
            grants_authority: false,
        };
        let text = crate::json_text(&authors);
        message
            .parts
            .push(vis_llm_providers::canonical::Content::Text { text }.into());
    }
    message
}

impl History {
    pub(super) fn record_author(&mut self, turn: u64, author: &MessageAuthor) {
        if matches!(author, MessageAuthor::Unknown) {
            return;
        }
        let labels = self.authors.entry(turn).or_default();
        if !labels.contains(author) {
            labels.push(author.clone());
        }
    }
}

impl Prior {
    /// A summary can omit names. Keep a separate, host-derived attribution part
    /// for the whole turns it replaces, without changing the saved gist.
    fn folded_authors(&self, visible: &Visibility<'_>) -> BTreeMap<usize, Vec<&MessageAuthor>> {
        let mut groups = BTreeMap::<usize, Vec<&MessageAuthor>>::new();
        for (turn, authors) in &self.history.authors {
            let Some(index) = visible.owner_index(*turn, None) else {
                continue;
            };
            let labels = groups.entry(index).or_default();
            // `record_author` keeps each author of one turn once.
            let new: Vec<_> = authors
                .iter()
                .filter(|author| !labels.contains(author))
                .collect();
            labels.extend(new);
        }
        groups
    }

    /// The settled turns as the model sees them. `shown` marks each summary that is out.
    pub(crate) fn entries(&self, visible: &Visibility<'_>, shown: &mut [bool]) -> Vec<Entry> {
        let history = &self.history;
        let mut places = vec![(Scope::default(), false); history.messages.len()];
        let turns = history.turns.iter().map(|(turn, span)| {
            let place = Scope {
                turn: *turn,
                iteration: 0,
            };
            (place, span)
        });
        for (place, span) in turns.chain(history.steps.iter().map(|(at, span)| (*at, span))) {
            let slots = places.get_mut(span.clone()).unwrap_or_default();
            slots.fill((place, false));
            if let Some((_, is_start)) = slots.first_mut() {
                *is_start = true;
            }
        }
        let labels = self.folded_authors(visible);
        let mut entries = Vec::new();
        self.walk(visible, |span, owner| {
            if let Some(index) = owner {
                let is_sent = shown
                    .get_mut(index)
                    .is_none_or(|sent| std::mem::replace(sent, true));
                let intent = visible.intents().get(index).filter(|_| !is_sent);
                entries.extend(intent.and_then(fold_message).map(|message| Entry {
                    message: with_authors(message, labels.get(&index)),
                    place: places.get(span.start).copied().unwrap_or_default().0,
                    is_start: false,
                }));
                return;
            }
            let messages = history.messages.get(span.clone()).unwrap_or_default();
            let places = places.get(span).unwrap_or_default();
            entries.extend(messages.iter().zip(places).map(|(message, at)| Entry {
                message: message.clone(),
                place: at.0,
                is_start: at.1,
            }));
        });
        entries
    }

    /// One lookup per span, never a ledger scan per span.
    fn walk(&self, visible: &Visibility<'_>, mut part: impl FnMut(Range<usize>, Option<usize>)) {
        for (position, span) in &self.history.turns {
            let whole = visible.owner_index(*position, None);
            let mut cursor = span.start;
            if let Some(owner) = whole {
                part(cursor..cursor, Some(owner));
            }
            // Scope folds can replace replayed pairs, not just append a gist.
            for scope in visible.steps(*position) {
                let Some(owner) = visible.owner_index(*position, Some(scope)) else {
                    continue;
                };
                if let Some(step) = self.history.steps.get(&scope) {
                    if whole.is_none() {
                        part(cursor..step.start, None);
                    }
                    part(step.clone(), Some(owner));
                    cursor = step.end;
                } else {
                    // A stored turn without an iteration body can still show its gist.
                    let at = cursor.max(span.start.saturating_add(1).min(span.end));
                    if whole.is_none() {
                        part(cursor..at, None);
                    }
                    part(at..at, Some(owner));
                    cursor = at;
                }
            }
            if whole.is_none() {
                part(cursor..span.end, None);
            }
        }
    }

    pub fn project(&self, messages: &mut Vec<Message>, visible: &Visibility<'_>) {
        let ledger = visible.intents();
        if ledger.is_empty() {
            return;
        }
        let Some(end) = self.start.checked_add(self.count) else {
            return;
        };
        let Some(history) = messages.get(self.start..end) else {
            return;
        };
        let mut output = Vec::new();
        let labels = self.folded_authors(visible);
        let mut shown = vec![false; ledger.len()];
        self.walk(visible, |span, owner| {
            if let Some(index) = owner {
                if let Some(sent) = shown.get_mut(index)
                    && !std::mem::replace(sent, true)
                    && let Some(message) = ledger.get(index).and_then(fold_message)
                {
                    output.push(with_authors(message, labels.get(&index)));
                }
            } else {
                output.extend_from_slice(history.get(span).unwrap_or_default());
            }
        });
        project_mixed_folds(&mut output, visible, &shown);
        messages.splice(self.start..end, output);
    }

    pub fn shown(&self, visible: &Visibility<'_>) -> Vec<bool> {
        let mut shown = vec![false; visible.intents().len()];
        if !shown.is_empty() {
            self.walk(visible, |_, owner| {
                if let Some(sent) = owner.and_then(|index| shown.get_mut(index)) {
                    *sent = true;
                }
            });
        }
        shown
    }
}

fn refusal(code: &'static str, message: &str) -> FoldError {
    FoldError {
        code,
        message: message.into(),
        suggested_key: None,
    }
}

fn validate_intent(intent: &Intent) -> Result<(), FoldError> {
    let issued = intent.issued_turn;
    if issued == 0
        || i64::try_from(issued).is_err()
        || intent
            .issued_iteration
            .is_some_and(|i| i == 0 || i64::try_from(i).is_err())
        || (intent.turns.is_empty() && intent.scopes.is_empty())
        || intent.turns.iter().any(|&t| t == 0 || t >= issued)
        || !intent.scopes.iter().all(|key| {
            Scope::parse(key).is_some_and(|s| {
                s.turn > 0
                    && s.iteration > 0
                    && s.to_string() == *key
                    && (s.turn < issued
                        || (s.turn == issued
                            && intent.issued_iteration.is_none_or(|i| s.iteration < i)))
            })
        })
    {
        return Err(refusal(
            "vis/fold-invalid-scope",
            "The fold selection contains an invalid turn or step.",
        ));
    }
    Ok(())
}

fn ledger(saved: Vec<Option<Intent>>) -> Result<Vec<Intent>, FoldError> {
    let intents: Option<Vec<Intent>> = saved.into_iter().collect();
    let intents = intents.ok_or_else(|| {
        refusal(
            "vis/fold-legacy-ledger",
            "The saved fold selections use a format this gateway cannot project.",
        )
    })?;
    intents.iter().try_for_each(validate_intent)?;
    Ok(intents)
}

// A runtime can replace its callback bindings while the same ledger is live.
// Keep one gate per local ledger, only while a publisher holds or awaits it.
// The key is the address of the ledger: a live gate keeps its ledger alive.
static GATES: Lock<BTreeMap<usize, Weak<Mutex<()>>>> = Lock::new(BTreeMap::new());

pub(crate) struct Publication {
    ledger: Arc<fold::Ledger>,
    _guard: OwnedMutexGuard<()>,
}

/// One evaluation can issue several calls. Only one commit can own a span.
#[derive(Default)]
pub(crate) struct BlockFolds(pub(crate) Lock<(u64, Option<Range<usize>>)>);

impl BlockFolds {
    pub(crate) fn take(&self) -> (u64, Option<Range<usize>>) {
        self.0.take()
    }

    fn committed(&self, span: Option<Range<usize>>) {
        let mut folds = self.0.lock();
        let count = folds.0.saturating_add(1);
        *folds = (count, if count == 1 { span } else { None });
    }

    pub(crate) fn issued(self: &Arc<Self>, span: Option<Range<usize>>) -> IssuedFold {
        IssuedFold {
            block: self.clone(),
            span,
        }
    }
}

pub(crate) struct IssuedFold {
    block: Arc<BlockFolds>,
    span: Option<Range<usize>>,
}

pub(crate) async fn publication(ledger: &Arc<fold::Ledger>) -> Publication {
    let gate = {
        let mut gates = GATES.lock();
        gates.retain(|_, gate| gate.strong_count() != 0);
        let entry = gates.entry(Arc::as_ptr(ledger).addr()).or_default();
        entry.upgrade().unwrap_or_else(|| {
            let gate = Arc::new(Mutex::new(()));
            *entry = Arc::downgrade(&gate);
            gate
        })
    };
    Publication {
        ledger: ledger.clone(),
        _guard: gate.lock_owned().await,
    }
}

impl Publication {
    fn apply(&self, snapshot: FoldSnapshot, issued: Option<IssuedFold>) {
        // Every committed fold appends an intent. An empty update is a no-op.
        if snapshot.is_empty() {
            return;
        }
        self.ledger.install(snapshot);
        if let Some(IssuedFold { block, span }) = issued {
            block.committed(span);
        }
    }

    // Cancellation drops only the reply. Block settlement and both writers
    // wait for the ledger and the issuing block's count to advance together.
    pub(crate) fn publish<E: Send + 'static>(
        self,
        issued: Option<IssuedFold>,
        save: impl Future<Output = Result<(String, FoldSnapshot), E>> + Send + 'static,
    ) -> oneshot::Receiver<Result<String, E>> {
        let (send, receive) = oneshot::channel();
        crate::server::spawn(Box::pin(async move {
            let result = save.await.map(|(reply, snapshot)| {
                self.apply(snapshot, issued);
                reply
            });
            drop(self);
            drop(send.send(result));
        }));
        receive
    }
}

type FoldViews = context::cache::Cache<db::FoldHead, FoldSnapshot>;

fn warm(views: &mut FoldViews, sid: &str, head: db::FoldHead, snapshot: &FoldSnapshot) {
    views.put_sized(
        sid,
        head,
        snapshot.clone(),
        snapshot.encoded_len(),
        Instant::now(),
    );
}

fn saved_folds(
    db: &dyn db::Store,
    views: &mut FoldViews,
    sid: &str,
) -> db::Result<Result<(db::FoldHead, FoldSnapshot), FoldError>> {
    let head = db.fold_head(sid)?;
    if let Some(snapshot) = views.get(sid, head, Instant::now()) {
        return Ok(Ok((head, snapshot)));
    }
    let (head, saved) = db.fold_snapshot(sid)?;
    let snapshot = match ledger(saved.intents) {
        Ok(intents) => FoldSnapshot::committed(head, intents),
        Err(error) => return Ok(Err(error)),
    };
    warm(views, sid, head, &snapshot);
    Ok(Ok((head, snapshot)))
}

impl NativeStore {
    pub(crate) fn saved_folds(
        &self,
        sid: String,
    ) -> StoreFuture<'_, Result<FoldSnapshot, FoldError>> {
        self.call(move |w| {
            Ok(saved_folds(&*w.db, &mut w.fold_views, &sid)?.map(|(_, snapshot)| snapshot))
        })
    }

    /// The turn whose request set the newest goal, also after the end of the goal.
    pub(crate) fn goal_turn(&self, sid: String) -> StoreFuture<'_, Option<u64>> {
        self.read(move |r| goal_turn(r.db, &sid, &r.db.turn_history(&sid)?, |_| true))
    }

    pub(crate) fn fold_session(
        &self,
        run: vis_engine::driver::Run,
        iteration: u64,
        key: Value,
        gist: Option<Value>,
    ) -> StoreFuture<'_, Result<(String, FoldSnapshot), FoldError>> {
        self.save_fold(run, move |db, views, run| {
            fold_session(db, views, run, iteration, &key, gist.as_ref())
        })
    }

    /// Fold everything before `cut` into one summary. The ledger must still be the one that
    /// the summary was made from.
    pub(crate) fn compact_session(
        &self,
        run: vis_engine::driver::Run,
        iteration: u64,
        cut: Scope,
        gist: String,
        expected: (db::FoldHead, fold::TransportReason),
    ) -> StoreFuture<'_, Result<(String, FoldSnapshot), FoldError>> {
        self.save_fold(run, move |db, views, run| {
            compact_session(db, views, run, iteration, cut, gist, expected)
        })
    }

    fn save_fold(
        &self,
        run: vis_engine::driver::Run,
        save: impl FnOnce(&dyn db::Store, &mut FoldViews, &vis_engine::driver::Run) -> Folded
        + Send
        + 'static,
    ) -> StoreFuture<'_, Result<(String, FoldSnapshot), FoldError>> {
        self.call(move |w| {
            let result = save(&*w.db, &mut w.fold_views, &run)?;
            if let Ok((_, snapshot)) = &result
                && snapshot.committed_head().is_some()
            {
                w.prune_omitted_images(&run.session_id, snapshot);
            }
            Ok(result)
        })
    }
}

type Folded = db::Result<Result<(String, FoldSnapshot), FoldError>>;

fn stale() -> FoldError {
    refusal(
        "vis/fold-checkpoint-rejected",
        "fold_session could not save its checkpoint; the turn changed or ended.",
    )
}

/// The turn whose request set the newest goal, if that goal is wanted.
fn goal_turn(
    db: &dyn db::Store,
    sid: &str,
    rows: &[db::TurnHistory],
    is_wanted: impl Fn(&Goal) -> bool,
) -> db::Result<Option<u64>> {
    let Some(goal) = db.session_goal(sid)? else {
        return Ok(None);
    };
    let goal = Goal(goal);
    let is_set_by = |row: &&db::TurnHistory| {
        row.council.is_none()
            && row
                .user_request
                .as_deref()
                .is_some_and(|request| goal.is_set_by(request))
    };
    let turn = rows.iter().rev().find(is_set_by);
    Ok(turn
        .filter(|_| is_wanted(&goal))
        .and_then(|row| u64::try_from(row.turn_pos).ok()?.checked_add(1)))
}

/// What a fold can hide.
struct Settled {
    /// The turn that folds.
    position: u64,
    universe: fold::Universe,
    /// The turn that set the open goal.
    goal: Option<u64>,
}

impl Settled {
    /// Leave the request that set the open goal. Its turn folds step by step, and a step fold
    /// never hides the words of the user. A goal that an older fold hides stays there.
    fn keep_goal(&self, intent: &mut Intent, saved: &FoldSnapshot) {
        if let Some(turn) = self.goal
            && !saved.visibility().hidden(turn, None)
            && intent.turns.remove(&turn)
        {
            let steps = self.universe.steps.iter().filter(|step| step.turn == turn);
            intent.scopes.extend(steps.map(Scope::to_string));
        }
    }
}

/// The steps that a fold issued at `iteration` of this run can hide.
fn settled(
    db: &dyn db::Store,
    run: &vis_engine::driver::Run,
    iteration: u64,
) -> db::Result<Option<Settled>> {
    if !db.turn_run_is_active(&run.turn_id, &run_state(run))? {
        return Ok(None);
    }
    let rows = db.turn_history(&run.session_id)?;
    let Some((index, row)) = rows
        .iter()
        .enumerate()
        .find(|(_, row)| row.session_turn_id == run.turn_id)
    else {
        return Ok(None);
    };
    let position = row.turn_pos as u64 + 1;
    let goal = goal_turn(db, &run.session_id, &rows, |goal| goal.status.is_open())?;
    let mut universe = fold::Universe {
        current_turn: Some(position),
        ..Default::default()
    };
    let scope_turns: Vec<_> = rows
        .get(..=index)
        .unwrap_or_default()
        .iter()
        .filter(|row| {
            row.session_turn_id == run.turn_id
                || (row.status != db::TurnStatus::Running && !row.is_hidden_from_model())
        })
        .collect();
    let ids: Vec<_> = scope_turns
        .iter()
        .map(|row| row.session_turn_id.clone())
        .collect();
    let mut steps = db.iterations_meta(&ids)?;
    for row in scope_turns {
        let turn = row.turn_pos as u64 + 1;
        if turn < position {
            universe.prior_turns.insert(turn);
        }
        if row.is_local_command {
            continue;
        }
        for step in steps.remove(&row.session_turn_id).unwrap_or_default() {
            if let Ok(index) = u64::try_from(step.position)
                && step.status != db::TurnStatus::Running
                && (turn < position || index < iteration)
            {
                universe.steps.insert(Scope {
                    turn,
                    iteration: index,
                });
            }
        }
    }
    Ok(Some(Settled {
        position,
        universe,
        goal,
    }))
}

fn fold_session(
    db: &dyn db::Store,
    views: &mut FoldViews,
    run: &vis_engine::driver::Run,
    iteration: u64,
    key: &Value,
    gist: Option<&Value>,
) -> Folded {
    let Some(settled) = settled(db, run, iteration)? else {
        return Ok(Err(stale()));
    };
    let (expected, saved) = match saved_folds(db, views, &run.session_id)? {
        Ok(snapshot) => snapshot,
        Err(error) => return Ok(Err(error)),
    };
    let mut selection = match fold::select(&settled.universe, key, gist) {
        Ok(Some(selection)) => selection,
        Ok(None) => {
            return Ok(Ok((
                "fold_session: nothing to fold".into(),
                FoldSnapshot::default(),
            )));
        }
        Err(error) => return Ok(Err(error)),
    };
    selection.intent.issued_iteration = Some(iteration);
    settled.keep_goal(&mut selection.intent, &saved);
    if selection.intent.turns.is_empty() && selection.intent.scopes.is_empty() {
        return Ok(Ok((
            "fold_session: nothing to fold. The open goal stays.".into(),
            FoldSnapshot::default(),
        )));
    }
    if let Err(error) = validate_intent(&selection.intent) {
        return Ok(Err(error));
    }
    // A repeat may arrive in a later iteration. Compare effective ownership,
    // not the receipt coordinates; a newer overlapping gist must still win.
    let visible = saved.visibility();
    if let Some((index, prior)) = saved.intents().iter().enumerate().rev().find(|(_, prior)| {
        prior.turns == selection.intent.turns && prior.scopes == selection.intent.scopes
    }) && prior.gist == selection.intent.gist
        && prior
            .turns
            .iter()
            .all(|&turn| visible.owner_index(turn, None) == Some(index))
        && prior.scopes.iter().all(|key| {
            Scope::parse(key)
                .is_some_and(|scope| visible.owner_index(scope.turn, Some(scope)) == Some(index))
        })
    {
        return Ok(Ok((
            "No change: already folded with this gist. Choose a broader settled range.".into(),
            FoldSnapshot::default(),
        )));
    }
    commit(
        db,
        views,
        run,
        &saved,
        expected,
        selection.intent,
        &selection.label,
    )
}

fn compact_session(
    db: &dyn db::Store,
    views: &mut FoldViews,
    run: &vis_engine::driver::Run,
    iteration: u64,
    cut: Scope,
    gist: String,
    (expected, reason): (db::FoldHead, fold::TransportReason),
) -> Folded {
    let Some(settled) = settled(db, run, iteration)? else {
        return Ok(Err(stale()));
    };
    let (head, saved) = match saved_folds(db, views, &run.session_id)? {
        Ok(snapshot) => snapshot,
        Err(error) => return Ok(Err(error)),
    };
    // Use the ledger that the model saw. append_fold checks it again under lock.
    if expected != head {
        return Ok(Err(stale()));
    }
    let universe = &settled.universe;
    let mut intent = Intent {
        compaction: Some(reason),
        issued_turn: settled.position,
        issued_iteration: Some(iteration),
        gist: Some(gist),
        scopes: universe.steps.range(..cut).map(Scope::to_string).collect(),
        turns: universe.prior_turns.range(..cut.turn).copied().collect(),
    };
    settled.keep_goal(&mut intent, &saved);
    if let Err(error) = validate_intent(&intent) {
        return Ok(Err(error));
    }
    let label = format!("everything before {cut}");
    commit(db, views, run, &saved, expected, intent, &label)
}

/// Save the intent and drop each older one that it covers.
fn commit(
    db: &dyn db::Store,
    views: &mut FoldViews,
    run: &vis_engine::driver::Run,
    saved: &FoldSnapshot,
    expected: db::FoldHead,
    intent: Intent,
    label: &str,
) -> Folded {
    let mut removed = Vec::new();
    let mut intents = Vec::new();
    for (index, prior) in saved.intents().iter().enumerate() {
        if prior.scopes.is_subset(&intent.scopes) && prior.turns.is_subset(&intent.turns) {
            removed.push(index);
        } else {
            intents.push(prior.clone());
        }
    }
    let Some(head) = db.append_fold(&run.turn_id, &run_state(run), expected, &removed, &intent)?
    else {
        return Ok(Err(stale()));
    };
    intents.push(intent);
    let snapshot = FoldSnapshot::committed(head, intents);
    warm(views, &run.session_id, head, &snapshot);
    Ok(Ok((format!("folded {label}"), snapshot)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;
    use vis_contract::context::Utilization;
    use vis_engine::{driver::Run, transcript::text_message};
    use vis_llm_providers::canonical::Role;
    use vis_store::{IterationStore, SessionStore, TurnStore};

    fn fold_session(
        db: &dyn db::Store,
        run: &Run,
        iteration: u64,
        key: Value,
        gist: Option<Value>,
    ) -> db::Result<Result<(String, FoldSnapshot), FoldError>> {
        super::fold_session(
            db,
            &mut FoldViews::default(),
            run,
            iteration,
            &key,
            gist.as_ref(),
        )
    }

    #[test]
    fn saved_fold_scope_must_name_a_canonical_completed_step() {
        assert!(ledger(Vec::new()).unwrap().is_empty());
        let old_form = ledger(vec![Some(Intent::default()), None]).unwrap_err();
        assert_eq!(old_form.code, "vis/fold-legacy-ledger");
        for scope in ["oops", "t0/i1", "t1/i0", "t01/i1", "t2/i3", "t3/i1"] {
            let intent = Intent {
                issued_turn: 2,
                issued_iteration: Some(3),
                scopes: [scope.into()].into(),
                ..Intent::default()
            };
            assert!(ledger(vec![Some(intent)]).is_err(), "{scope}");
        }
    }

    #[test]
    fn compaction_requires_the_head_seen_before_the_model_call() {
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid.clone(),
            run_id: db.turn_states(&turn).unwrap()[0].state_id.to_string(),
            turn_id: turn.clone(),
        };
        db.iteration_append(&db::NewIteration {
            turn_id: turn,
            code: "settled work".into(),
            ..Default::default()
        })
        .unwrap();
        let mut views = FoldViews::default();
        let (before, empty) = saved_folds(&db, &mut views, &sid).unwrap().unwrap();
        assert_eq!(empty.committed_head(), Some(before));
        let (_, manual) = fold_session(&db, &run, 2, json!("t1/i1"), Some(json!("manual")))
            .unwrap()
            .unwrap();
        let head = db.fold_head(&sid).unwrap();
        assert_eq!(manual.committed_head(), Some(head));
        let mut compact = |expected| {
            super::compact_session(
                &db,
                &mut views,
                &run,
                2,
                Scope {
                    turn: 1,
                    iteration: 2,
                },
                "model".into(),
                (expected, fold::TransportReason::OperatingBudget),
            )
            .unwrap()
        };
        for stale in [before, (head.0, before.1), (before.0, head.1)] {
            assert_eq!(
                compact(stale).unwrap_err().code,
                "vis/fold-checkpoint-rejected"
            );
            assert_eq!(db.fold_head(&sid).unwrap(), head);
            let saved = ledger(db.session_folds(&sid).unwrap().intents).unwrap();
            assert_eq!(saved[0].gist.as_deref(), Some("manual"));
        }
        let (_, updated) = compact(head).unwrap();
        let next = db.fold_head(&sid).unwrap();
        assert_ne!(next, head);
        assert_eq!(updated.committed_head(), Some(next));
        for _ in 0..2 {
            let (_, loaded) = saved_folds(&db, &mut views, &sid).unwrap().unwrap();
            assert_eq!(loaded.committed_head(), Some(next));
            assert_eq!(loaded.intents(), updated.intents());
            views.remove(&sid);
        }
        db.turn_finish_run(
            &run.turn_id,
            &run_state(&run),
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let fork = db
            .session_fork_with_state(&sid, &run.turn_id, "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap();
        let (_, inherited) = saved_folds(&db, &mut views, &fork).unwrap().unwrap();
        assert_eq!(inherited.intents(), updated.intents());
        assert_eq!(
            vis_engine::transcript::fold_message(&inherited.intents()[0])
                .unwrap()
                .parts
                .kind(),
            Some(vis_llm_providers::canonical::MessageKind::ProactiveSummary)
        );
    }

    #[test]
    fn manual_fold_after_rescue_replaces_gists_and_rejects_stale_work() {
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid.clone(),
            run_id: db.turn_states(&turn).unwrap()[0].state_id.to_string(),
            turn_id: turn.clone(),
        };
        let mut views = FoldViews::default();
        for i in 1..=2 {
            db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                code: "settled".into(),
                ..Default::default()
            })
            .unwrap();
            super::compact_session(
                &db,
                &mut views,
                &run,
                i + 1,
                Scope {
                    turn: 1,
                    iteration: i + 1,
                },
                format!("rescue {i}"),
                (db.fold_head(&sid).unwrap(), fold::TransportReason::Overflow),
            )
            .unwrap()
            .unwrap();
        }
        let stale = db.fold_head(&sid).unwrap();
        let (_, merged) = fold_session(&db, &run, 3, json!("t1/i1-i2"), Some(json!("combined")))
            .unwrap()
            .unwrap();
        assert_eq!(merged.intents().len(), 1);
        let intent = &merged.intents()[0];
        assert_eq!(intent.compaction, None);
        assert_eq!(intent.gist.as_deref(), Some("combined"));
        assert_eq!(intent.scopes.len(), 2);
        let rejected = super::compact_session(
            &db,
            &mut views,
            &run,
            3,
            Scope {
                turn: 1,
                iteration: 2,
            },
            "late".into(),
            (stale, fold::TransportReason::Overflow),
        )
        .unwrap()
        .unwrap_err();
        assert_eq!(rejected.code, "vis/fold-checkpoint-rejected");
        assert_eq!(
            db.fold_head(&sid).unwrap(),
            merged.committed_head().unwrap()
        );
    }

    #[test]
    fn identical_folds_do_not_revise_pressure_or_replace_the_receipt() {
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid.clone(),
            run_id: db.turn_states(&turn).unwrap()[0].state_id.to_string(),
            turn_id: turn.clone(),
        };
        for _ in 1..=10 {
            db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                code: "settled work".into(),
                ..Default::default()
            })
            .unwrap();
        }
        let save = |i, gist: &str| {
            fold_session(&db, &run, i, json!("t1/i7-i10"), Some(json!(gist)))
                .unwrap()
                .unwrap()
        };
        let (_, first) = save(11, "checkpoint");
        assert_eq!(first.revision(), 1);
        for iteration in 12..=17 {
            let (reply, update) = save(iteration, "checkpoint");
            assert!(update.is_empty(), "{reply}");
            assert!(reply.contains("No change"));
            assert_eq!(db.session_folds(&sid).unwrap().revision, 1);
        }
        let (_, corrected) = save(18, "corrected");
        assert_eq!(corrected.revision(), 2);
        assert_eq!(corrected.intents().len(), 1);
    }

    #[test]
    fn iteration_fold_survives_turn_end_and_accepts_another_fold() {
        // Session d3e4c99f: a whole-turn fold worked, then t12/i1 made
        // every later fold fail because its saved intent omitted `turns`.
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let first = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                user_request: Some("First question".into()),
                ..Default::default()
            })
            .unwrap();
        db.turn_finish(
            &first,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let second = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                user_request: Some("Next question".into()),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid.clone(),
            turn_id: second.clone(),
            run_id: db.turn_states(&second).unwrap()[0].state_id.to_string(),
        };
        fold_session(&db, &run, 1, json!("t1"), Some(json!("First gist")))
            .unwrap()
            .unwrap();
        db.iteration_append(&db::NewIteration {
            turn_id: second.clone(),
            code: "settled work".into(),
            ..Default::default()
        })
        .unwrap();
        let (_, selected) = fold_session(&db, &run, 2, json!("t2/i1"), Some(json!("Step gist")))
            .unwrap()
            .unwrap();
        assert!(selected.intents()[1].turns.is_empty());
        db.turn_finish_run(
            &second,
            &run_state(&run),
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
        let saved = db.session_folds(&sid).unwrap();
        assert_eq!(saved.revision, 2);
        let saved = ledger(saved.intents).unwrap();
        assert!(json!(saved[1]).get("turns").is_none());
        assert_eq!(saved, selected.intents());
        let third = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid,
            run_id: db.turn_states(&third).unwrap()[0].state_id.to_string(),
            turn_id: third,
        };
        let (_, selected) = fold_session(&db, &run, 1, json!("-t2"), Some(json!("Combined gist")))
            .unwrap()
            .unwrap();
        assert_eq!(selected.intents().len(), 1);
        assert_eq!(selected.intents()[0].turns, BTreeSet::from([1, 2]));
        let replayed = db.session_folds(&run.session_id).unwrap();
        assert_eq!(replayed.revision, selected.revision());
        assert_eq!(ledger(replayed.intents).unwrap(), selected.intents());
    }

    /// A turn that sets a goal, with one step. Then a turn that runs, and the goal.
    fn goal_session() -> (vis_store_sqlite::SqliteStore, Run, Goal) {
        let db = vis_store_sqlite::SqliteStore::memory().unwrap();
        let session_id = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let mut last = String::new();
        for request in ["/goal --budget 9 Ship it.", "Go on"] {
            if !last.is_empty() {
                let done = db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    ..Default::default()
                };
                db.turn_finish(&last, &done).unwrap();
            }
            last = db
                .turn_create(&db::NewTurn {
                    session_id: session_id.clone(),
                    user_request: Some(request.into()),
                    ..Default::default()
                })
                .unwrap();
            db.iteration_append(&db::NewIteration {
                turn_id: last.clone(),
                code: "work".into(),
                ..Default::default()
            })
            .unwrap();
        }
        let goal = Goal::replace(None, "goal".into(), "Ship it.", Some(9), 1).unwrap();
        assert!(
            db.session_compare_goal(&session_id, 0, &goal.0, None)
                .unwrap()
        );
        let run = Run {
            session_id,
            run_id: db.turn_states(&last).unwrap()[0].state_id.to_string(),
            turn_id: last,
        };
        (db, run, goal)
    }

    #[test]
    fn a_fold_and_a_summary_leave_the_request_of_an_open_goal() {
        for is_open in [true, false] {
            for is_summary in [true, false] {
                let (db, run, goal) = goal_session();
                if !is_open {
                    let done = goal.update_goal("complete", 2).unwrap();
                    let saved = db.session_compare_goal(&run.session_id, 1, &done.0, None);
                    assert!(saved.unwrap());
                }
                let folded = if is_summary {
                    let head = db.fold_head(&run.session_id).unwrap();
                    super::compact_session(
                        &db,
                        &mut FoldViews::default(),
                        &run,
                        2,
                        Scope {
                            turn: 2,
                            iteration: 1,
                        },
                        "Gist".into(),
                        (head, fold::TransportReason::OperatingBudget),
                    )
                } else {
                    fold_session(&db, &run, 2, json!("t1"), Some(json!("Gist")))
                };
                let (_, snapshot) = folded.unwrap().unwrap();
                let visible = snapshot.visibility();
                let step = Scope {
                    turn: 1,
                    iteration: 1,
                };
                assert_eq!(visible.hidden(1, None), !is_open, "{is_summary}");
                assert!(visible.hidden(1, Some(step)), "{is_summary}");
            }
        }
    }

    #[test]
    fn folds_are_owned_by_the_running_version_and_keep_saved_history() {
        let db: Box<dyn db::Store> = Box::new(vis_store_sqlite::SqliteStore::memory().unwrap());
        let sid = db
            .session_create(&db::NewSession {
                root: "/fold-fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let first = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                user_request: Some("Original question".into()),
                ..Default::default()
            })
            .unwrap();
        let original = crate::store::prose("Original answer");
        db.turn_finish(
            &first,
            &db::FinishTurn {
                status: Some(db::TurnStatus::Done),
                content: Some(original.clone()),
                ..Default::default()
            },
        )
        .unwrap();
        let second = db
            .turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let run = Run {
            session_id: sid.clone(),
            turn_id: second.clone(),
            run_id: db.turn_states(&second).unwrap()[0].state_id.to_string(),
        };
        let active = fold_session(&*db, &run, 1, json!("t2/i1"), Some(json!("Not done")))
            .unwrap()
            .unwrap_err();
        assert_eq!(active.code, "vis/fold-session-active-turn");
        assert_eq!(db.session_folds(&sid).unwrap(), db::FoldFacts::default());
        let measurement = Utilization {
            latest_measured_input_tokens: Some(195_000),
            ..Utilization::default()
        };
        assert!(
            db.save_pressure(&second, &run_state(&run), &measurement)
                .unwrap()
        );
        let (reply, selected) =
            fold_session(&*db, &run, 1, json!("t1"), Some(json!("Settled summary")))
                .unwrap()
                .unwrap();
        assert_eq!(reply, "folded t1");
        let saved = db.session_folds(&sid).unwrap();
        let intent = saved.intents[0].as_ref().unwrap();
        assert_eq!(intent.gist.as_deref(), Some("Settled summary"));
        assert_eq!(intent.issued_iteration, Some(1));
        let pressure = db.session_pressure(&sid).unwrap();
        assert_eq!(pressure.measurement.as_ref(), Some(&measurement));
        assert!(pressure.stale);
        assert_eq!(saved.revision, 1);
        // A no-op or a lost revision race must leave fresh pressure usable.
        assert!(
            db.save_pressure(&second, &run_state(&run), &measurement)
                .unwrap()
        );
        let fresh = db.session_pressure(&sid).unwrap();
        assert!(!fresh.stale);
        assert_eq!(fresh.measurement, Some(measurement));
        let (reply, updates) = fold_session(&*db, &run, 1, json!([]), None)
            .unwrap()
            .unwrap();
        assert_eq!(reply, "fold_session: nothing to fold");
        assert!(updates.is_empty());
        assert_eq!(db.session_pressure(&sid).unwrap(), fresh);
        assert_eq!(db.session_folds(&sid).unwrap(), saved);
        let late = db.append_fold(&second, &run_state(&run), (0, 0), &[], &Intent::default());
        assert_eq!(late.unwrap(), None);
        assert_eq!(db.session_pressure(&sid).unwrap(), fresh);
        assert_eq!(db.session_folds(&sid).unwrap(), saved);
        assert_eq!(selected.intents()[0].turns, BTreeSet::from([1]));
        assert_eq!(
            db.session_turn(&sid, &first).unwrap().unwrap().content,
            original
        );
        assert!(
            db.turn_finish_run(&second, &run_state(&run), &db::FinishTurn::default())
                .unwrap()
        );
        assert_eq!(db.session_folds(&sid).unwrap(), saved);
        assert_eq!(ledger(saved.intents.clone()).unwrap(), selected.intents());
        assert_eq!(
            fold_session(&*db, &run, 1, json!("t1"), None)
                .unwrap()
                .unwrap_err()
                .code,
            "vis/fold-checkpoint-rejected"
        );
        assert_eq!(db.session_pressure(&sid).unwrap(), fresh);
        assert_eq!(db.session_folds(&sid).unwrap(), saved);
    }

    #[test]
    fn a_historical_scope_fold_replaces_only_the_selected_tool_pair() {
        let prior = Prior {
            start: 0,
            count: 6,
            history: Arc::new(History {
                turns: vec![(1, 0..6)],
                steps: BTreeMap::from([
                    (
                        Scope {
                            turn: 1,
                            iteration: 1,
                        },
                        1..3,
                    ),
                    (
                        Scope {
                            turn: 1,
                            iteration: 2,
                        },
                        3..5,
                    ),
                ]),
                ..History::default()
            }),
        };
        let ledger = [Intent {
            compaction: None,
            issued_turn: 2,
            issued_iteration: None,
            gist: Some("Second result".into()),
            turns: BTreeSet::new(),
            scopes: BTreeSet::from(["t1/i2".into()]),
        }];
        let mut messages = vec![
            text_message(Role::User, "Prior question"),
            text_message(Role::Assistant, "First tool call"),
            text_message(Role::User, "First tool result"),
            text_message(Role::Assistant, "Second tool call"),
            text_message(Role::User, "Second tool result"),
            text_message(Role::Assistant, "Prior answer"),
            text_message(Role::User, "Current question"),
        ];
        let mut expected = messages.clone();
        expected.splice(3..5, [fold_message(&ledger[0]).unwrap()]);
        let visible = Visibility::new(&ledger);
        prior.project(&mut messages, &visible);
        assert_eq!(messages, expected);
        assert_eq!(prior.shown(&visible), [true]);
    }

    #[test]
    fn projected_fold_replaces_a_prior_boundary_and_anchors_one_gist() {
        let prior = Prior {
            start: 1,
            count: 4,
            history: Arc::new(History {
                turns: vec![(1, 0..2), (2, 2..4)],
                ..History::default()
            }),
        };
        let ledger = [Intent {
            compaction: None,
            issued_turn: 3,
            issued_iteration: None,
            gist: Some("Settled summary".into()),
            turns: BTreeSet::from([1]),
            scopes: BTreeSet::from(["t1/i1".into(), "t3/i1".into()]),
        }];
        let mut messages = vec![
            text_message(Role::System, "Rules"),
            text_message(Role::User, "First question"),
            text_message(Role::Assistant, "First answer"),
            text_message(Role::User, "Second question"),
            text_message(Role::Assistant, "Second answer"),
            text_message(Role::User, "Current question"),
        ];
        let mut expected = messages.clone();
        expected.splice(
            1..3,
            [
                text_message(Role::User, "[Working memory: t1/*,t3/i1]\nSettled summary")
                    .with_kind(vis_llm_providers::canonical::MessageKind::FoldSummary),
            ],
        );
        let visible = Visibility::new(&ledger);
        prior.project(&mut messages, &visible);
        assert_eq!(messages, expected);
        assert_eq!(prior.shown(&visible), [true]);
        assert_eq!(
            visible.intents()[0].gist.as_deref(),
            Some("Settled summary")
        );
    }

    #[test]
    fn whole_turn_summary_keeps_unique_authors_outside_the_gist_and_prefix() {
        let mut history = History::default();
        let first = db::MessageAuthors::member("here", "private-one");
        let second = db::MessageAuthors::member("here", "private-two");
        for author in [&first, &second, &first] {
            history.record_author(1, author);
            history
                .messages
                .push(crate::store::turns::authors::initial(author, "input"));
        }
        history.turns.push((1, 0..3));
        let prefix = text_message(Role::System, "stable");
        let mut messages = vec![prefix.clone()];
        messages.extend(history.messages.clone());
        let prior = Prior {
            start: 1,
            count: 3,
            history: Arc::new(history),
        };
        let ledger = [Intent {
            compaction: None,
            issued_turn: 2,
            issued_iteration: None,
            gist: Some("done".into()),
            turns: BTreeSet::from([1]),
            scopes: BTreeSet::new(),
        }];
        let visible = Visibility::new(&ledger);
        prior.project(&mut messages, &visible);
        assert_eq!(messages.len(), 2);
        assert_eq!(messages[0], prefix);
        assert_eq!(
            messages[1],
            prior.entries(&visible, &mut [false])[0].message
        );
        let vis_llm_providers::canonical::Content::Text { text } = &messages[1].parts[1].content
        else {
            panic!("missing labels")
        };
        assert_eq!(
            text,
            &serde_json::json!({"summarized_authors":[first,second],"grants_authority":false})
                .to_string()
        );
        assert_eq!(ledger[0].gist.as_deref(), Some("done"));
    }

    /// Ten thousand steps cost one ledger pass, not one pass per step.
    #[test]
    fn projection_cost_follows_steps_not_folds() {
        use std::time::{Duration, Instant};
        const TURNS: u64 = 1100;
        const STEPS: u64 = 10_000;
        const HIDDEN: usize = 1000;
        let mut rows = Vec::new();
        let mut spans = BTreeMap::new();
        let mut count = 0;
        for turn in 1..=TURNS {
            let start = count;
            while count - start < STEPS / TURNS {
                count += 1;
                spans.insert(
                    Scope {
                        turn,
                        iteration: count - start,
                    },
                    count as usize - 1..count as usize,
                );
            }
            rows.push((turn, start as usize..count as usize));
        }
        let order: Vec<Scope> = spans.keys().copied().collect();
        let messages: Vec<Message> = (0..count)
            .map(|step| text_message(Role::User, format!("step {step}")))
            .collect();
        let prior = Prior {
            start: 0,
            count: messages.len(),
            history: Arc::new(History {
                turns: rows,
                steps: spans,
                ..History::default()
            }),
        };
        let ledgers = [1usize, 100, 1000].map(|folds| {
            (0..folds)
                .map(|index| Intent {
                    compaction: None,
                    issued_turn: TURNS + 1,
                    issued_iteration: None,
                    gist: Some("summary".into()),
                    turns: BTreeSet::new(),
                    scopes: order
                        .iter()
                        .enumerate()
                        .filter(|(step, _)| step % folds == index)
                        .take(HIDDEN / folds)
                        .map(|(_, scope)| scope.to_string())
                        .collect(),
                })
                .collect::<Vec<_>>()
        });
        let visible = ledgers.each_ref().map(|ledger| Visibility::new(ledger));
        let mut measured = ledgers
            .each_ref()
            .map(|ledger| (ledger.len(), Duration::MAX));
        // Give each case two runs in each position. Keep the least interrupted run.
        for round in 0..6 {
            for offset in 0..ledgers.len() {
                let i = (round + offset) % ledgers.len();
                let (folds, best) = measured[i];
                let mut projected = messages.clone();
                let start = Instant::now();
                prior.project(&mut projected, &visible[i]);
                let elapsed = start.elapsed();
                measured[i].1 = best.min(elapsed);
                assert_eq!(projected.len(), messages.len() - HIDDEN + folds);
                assert_eq!(&projected[folds..], &messages[HIDDEN..]);
            }
        }
        println!("{count} steps over {TURNS} turns: {measured:?}");
        let rewound = measured[0].1.max(Duration::from_millis(2));
        assert!(
            measured[2].1 < rewound * 4,
            "1000 folds cost {:?} against {rewound:?} for one",
            measured[2].1
        );
    }
}
