//! Own the persisted goal and its tool binding for one native turn.

use super::*;
use std::convert::Infallible;
use vis_engine::{
    context,
    goal::{self, Command, Control, Goal, GoalError},
    reducer::Outcome,
};
use vis_llm_providers::canonical::Content;

#[derive(Default)]
pub(super) struct Active {
    owner: Option<Goal>,
    current: Option<Goal>,
    /// The turn whose request set the goal.
    set_in: Option<u64>,
}

type State = Arc<Lock<Active>>;

fn command(turn: &Turn) -> Option<Result<Command<'_>, GoalError>> {
    (turn.council_entry_id.is_none())
        .then(|| goal::parse(&turn.presentation.request))
        .flatten()
}

/// The command answers with a refusal, so the turn needs no model.
pub(super) fn local_only(turn: &Turn) -> bool {
    matches!(command(turn), Some(Err(_)))
}

/// Pause and clear work at once and are never a message.
pub(super) fn refuse_control(request: &str) -> Result<(), ApiError> {
    if !matches!(goal::parse(request), Some(Ok(Command::Control(_)))) {
        return Ok(());
    }
    Err(ApiError::new(
        400,
        "goal-control",
        "Pause and clear of a goal work at once and are not messages. Use control_goal() or POST /v1/sessions/{session_id}/goal.",
    ))
}

fn store_error(error: vis_gateway_core::store::StoreError) -> RunError {
    RunError::Store(format!("{error:?}"))
}

async fn load(host: &NativeTurns, sid: &str) -> Result<Option<Goal>, RunError> {
    host.0
        .store
        .load_goal(sid.into())
        .await
        .map_err(store_error)
}

/// One change of the goal. The other side can change the same goal at the same time: the
/// user pauses it while a reply is counted. The second one then reads the goal again.
async fn change<E>(
    host: &NativeTurns,
    sid: &str,
    turn_id: Option<&str>,
    next: impl Fn(Option<&Goal>, u64) -> Result<Option<Goal>, E>,
) -> Result<Result<Option<Goal>, E>, RunError> {
    for _ in 0..8 {
        let old = load(host, sid).await?;
        let now = host.wall_ms();
        let mut goal = match next(old.as_ref(), now) {
            Ok(Some(goal)) => goal,
            Ok(None) => return Ok(Ok(old)),
            Err(error) => return Ok(Err(error)),
        };
        // Counting a reply adds no status change, so the last one keeps its own turn.
        let last = old.as_ref().and_then(|old| old.history.last());
        if let Some(turn_id) = turn_id
            && let Some(change) = goal.history.last_mut()
            && last != Some(&*change)
        {
            change.turn_id.get_or_insert_with(|| turn_id.into());
        }
        let ended = old.filter(|old| old.id != goal.id);
        let ended = ended.map(|old| old.retire(now));
        let store = &host.0.store;
        let saved = store.save_goal(sid.into(), goal.clone(), ended).await;
        if !saved.map_err(store_error)? {
            continue;
        }
        let updated = GoalUpdated {
            goal: Some(goal.clone().into()),
        };
        host.publish(sid, Payload::SessionGoalUpdated(updated))
            .await?;
        return Ok(Ok(Some(goal)));
    }
    Err(RunError::StaleRun)
}

fn next(
    command: Result<Command<'_>, GoalError>,
    old: Option<&Goal>,
    now: u64,
) -> Result<Option<Goal>, GoalError> {
    match command? {
        Command::Set { objective, budget } => {
            let id = NativeRandom
                .uuid()
                .ok_or_else(|| GoalError("Cannot make a goal ID.".into()))?;
            Goal::replace(old, id, objective, budget, now).map(Some)
        }
        Command::Resume => old.ok_or_else(GoalError::none)?.resume(now),
        Command::Control(control) => old.ok_or_else(GoalError::none)?.control(control, now),
    }
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct GoalControl {
    action: Control,
}

/// Pause or clear the goal at once. A running turn stops before its next model call.
pub(super) async fn control(
    host: &NativeTurns,
    sid: String,
    body: Value,
) -> Result<Value, ApiError> {
    let invalid = |_| ApiError::new(400, "invalid-request", "action must be pause or clear");
    let GoalControl { action: control } = serde_json::from_value(body).map_err(invalid)?;
    let changed = change(host, &sid, None, |old, now| {
        next(Ok(Command::Control(control)), old, now)
    });
    let goal = changed.await.map_err(run_error)?;
    goal.map(|goal| json!(goal))
        .map_err(|GoalError(message)| ApiError::new(409, "goal-state", message))
}

pub(super) async fn start(
    policy: &TurnPolicy,
    run: &Run,
    turn: &Turn,
) -> Result<Option<Outcome>, RunError> {
    let host = &policy.host;
    let sid = &policy.sid;
    let turn_id = Some(policy.turn_id.as_str());
    let current = if !policy.resumed
        && let Some(command) = command(turn)
    {
        host_commands::progress(host, run, turn, "/goal").await?;
        let change = |old: Option<&Goal>, now| next(command.clone(), old, now);
        match self::change(host, sid, turn_id, change).await? {
            Ok(goal) => goal,
            Err(GoalError(message)) => {
                let answer = format!("**{message}**");
                return host_commands::audit(host, run, turn, answer)
                    .await
                    .map(Some);
            }
        }
    } else {
        let is_message = !policy.resumed && turn.council_entry_id.is_none();
        let change = |old: Option<&Goal>, now| {
            let resumed = |goal: &Goal| is_message.then(|| goal.resume_user(goal, now)).flatten();
            Ok(old.and_then(|goal| resumed(goal).or_else(|| goal.told_in(&policy.turn_id, now))))
        };
        self::change::<Infallible>(host, sid, turn_id, change)
            .await?
            .unwrap_or_else(|never| match never {})
    };
    let set_in = match &current {
        Some(goal) if goal.is_set_by(&turn.presentation.request) => Some(policy.turn_position),
        Some(goal) if goal.status.is_open() || goal.status == goal::Status::Cleared => {
            let found = host.0.store.goal_turn(sid.clone()).await;
            found.map_err(store_error)?
        }
        _ => None,
    };
    let mut live = policy.goal.lock();
    live.set_in = set_in;
    live.owner = current
        .as_ref()
        .filter(|g| g.status == goal::Status::Active)
        .cloned();
    live.current = current;
    Ok(None)
}

pub(super) fn is_active(state: &State) -> bool {
    let state = state.lock();
    state.owner.is_some()
        && state
            .current
            .as_ref()
            .is_some_and(|g| g.status == goal::Status::Active)
}

pub(super) async fn halt(policy: &TurnPolicy) -> Result<Option<driver::Halt>, RunError> {
    let owned = policy.goal.lock().owner.clone();
    let Some(owner) = owned else { return Ok(None) };
    let current = own_change(policy, |goal, now| goal.check_budget(&owner, now)).await?;
    let halt = goal::halt(&owner, current.as_ref());
    policy.goal.lock().current = current;
    Ok(halt.map(|halt| driver::Halt {
        status: halt.status,
        content: vec![Block::Prose {
            id: vis_store::goal_note_id(&policy.turn_id),
            markdown: halt.answer.into(),
        }],
        error: None,
    }))
}

pub(super) async fn account(
    policy: &TurnPolicy,
    update: impl Fn(&Goal, &Goal, u64) -> Option<Goal>,
) -> Result<(), RunError> {
    let owned = policy.goal.lock().owner.clone();
    if let Some(owner) = owned {
        let current = own_change(policy, |goal, now| update(goal, &owner, now)).await?;
        policy.goal.lock().current = current;
    }
    Ok(())
}

/// A change that the running turn makes by itself.
async fn own_change(
    policy: &TurnPolicy,
    next: impl Fn(&Goal, u64) -> Option<Goal>,
) -> Result<Option<Goal>, RunError> {
    let turn_id = Some(policy.turn_id.as_str());
    let next = |old: Option<&Goal>, now| Ok(old.and_then(|goal| next(goal, now)));
    let goal = change::<Infallible>(&policy.host, &policy.sid, turn_id, next).await?;
    Ok(goal.unwrap_or_else(|never| match never {}))
}

/// Add the goal rules, and the voice rules of a voice turn, to the system prompt.
pub(super) fn project(policy: &TurnPolicy, request: &mut driver::CallRequest) {
    let combined;
    let mut rules = goal::rules();
    if policy.voice {
        combined = format!("{}\n\n{rules}", voice::PROMPT);
        rules = &combined;
    }
    let messages = &mut request.request_mut().messages;
    let section = prompt::project_turn_rules(messages, &policy.sections, rules);
    policy.turn_prompt.replace(section);
}

/// The words of the goal until it is complete or cleared.
pub(super) fn open_objective(policy: &TurnPolicy) -> Option<String> {
    let live = policy.goal.lock();
    let goal = live.current.as_ref().filter(|goal| goal.status.is_open())?;
    Some(goal.objective.clone())
}

/// The turn whose request has the words of the open goal, while the model still sees it.
pub(super) fn shown_in(policy: &TurnPolicy) -> Option<u64> {
    let live = policy.goal.lock();
    live.current.as_ref().filter(|goal| goal.status.is_open())?;
    let turn = live.set_in?;
    (turn == policy.turn_position || old_words(policy, turn).is_some()).then_some(turn)
}

/// The messages from the request of an old turn on, while no fold hides that turn.
fn old_words(policy: &TurnPolicy, turn: u64) -> Option<&[Message]> {
    let history = &policy.prior.as_ref()?.history;
    let (_, span) = history.turns.iter().find(|(at, _)| *at == turn)?;
    let is_folded =
        |folds: &Arc<vis_engine::fold::Ledger>| folds.snapshot().visibility().hidden(turn, None);
    (!policy.folds.as_ref().is_some_and(is_folded))
        .then(|| history.messages.get(span.start..))
        .flatten()
}

/// The model sees the request of a cleared goal, but not the news that the user cleared it.
/// The store does not keep that news, so a restart or another model loses it.
fn is_news_lost(policy: &TurnPolicy, turn: u64) -> bool {
    let is_news = |message: &Message| {
        message.parts.context_iteration().is_some()
            && message.parts.iter().any(|part| {
                matches!(&part.content, Content::Text { text }
                    if text.lines().any(|line| line == context::GOAL_CLEARED))
            })
    };
    old_words(policy, turn).is_some_and(|words| !words.iter().any(is_news))
}

/// The status of an open goal, of a goal that ended in this turn, or of a cleared goal that
/// still looks open to the model. Its words are in the request that set it.
pub(super) fn note(policy: &TurnPolicy) -> Option<context::GoalNote> {
    let is_shown = shown_in(policy).is_some();
    let live = policy.goal.lock();
    let goal = live.current.as_ref()?;
    let is_open = goal.status.is_open();
    let looks_open = goal.status == goal::Status::Cleared
        && live.set_in.is_some_and(|turn| is_news_lost(policy, turn));
    (is_open || goal.is_ended_in(&policy.turn_id) || looks_open).then(|| context::GoalNote {
        status: goal.status,
        objective: (is_open && !is_shown).then(|| goal.objective.clone()),
    })
}

pub(super) async fn update(
    host: &NativeTurns,
    sid: String,
    activation: String,
    status: String,
) -> Result<Value, ApiError> {
    let state = host.session(&sid);
    let slot = state.lock().await;
    let inactive = || {
        ApiError::new(
            409,
            "inactive-session",
            "This callback requires the active session.",
        )
    };
    if !slot
        .live
        .as_ref()
        .is_some_and(|(turn, cancel)| turn == &activation && !cancel.stopped())
    {
        return Err(inactive());
    }
    let live = slot.goal.as_ref().ok_or_else(inactive)?;
    let no_goal = || {
        ApiError::new(
            409,
            "inactive-goal",
            "No goal is active. Check goal_status in the session context; do not update stale work.",
        )
    };
    let owner = live.lock().owner.clone().ok_or_else(no_goal)?;
    let changed = change(host, &sid, Some(&activation), |old, now| {
        let is_owned = |goal: &&Goal| goal.id == owner.id && goal.version == owner.version;
        let goal = old.filter(is_owned).ok_or_else(no_goal)?;
        let next = goal.update_goal(&status, now);
        next.map(Some)
            .map_err(|GoalError(message)| ApiError::new(400, "invalid-request", message))
    });
    let next = changed.await.map_err(run_error)??;
    let result = json!({"goal_status":next.as_ref().map(|goal| goal.status)});
    live.lock().current = next;
    Ok(result)
}
