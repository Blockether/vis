//! Own the persisted goal and its tool binding for one native turn.

use super::*;
use vis_engine::{
    context,
    goal::{self, Command, Control, Goal, GoalError},
    reducer::Outcome,
};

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

pub(super) fn local_only(turn: &Turn) -> bool {
    matches!(
        command(turn),
        Some(
            Err(_)
                | Ok(Command::Control(
                    Control::Pause | Control::Cancel | Control::Clear
                ))
        )
    )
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

async fn save(
    host: &NativeTurns,
    sid: &str,
    goal: &mut Goal,
    turn_id: &str,
) -> Result<(), RunError> {
    if let Some(change) = goal.history.last_mut() {
        change.turn_id.get_or_insert_with(|| turn_id.to_owned());
    }
    let value = json!(goal);
    if !host
        .0
        .store
        .save_goal(sid.into(), value.clone())
        .await
        .map_err(store_error)?
    {
        return Err(RunError::StaleRun);
    }
    host.publish(
        sid,
        Event::new("session.goal_updated", json!({"goal": value})),
    )
    .await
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
        Command::Control(control) => {
            let old = old.ok_or_else(|| {
                GoalError("This session has no goal. Use /goal <objective>.".into())
            })?;
            old.control(control, now)
        }
    }
}

pub(super) async fn start(
    policy: &TurnPolicy,
    run: &Run,
    turn: &Turn,
) -> Result<Option<Outcome>, RunError> {
    let host = &policy.host;
    let sid = &policy.sid;
    let mut current = load(host, sid).await?;
    if !policy.resumed {
        if let Some(command) = command(turn) {
            host_commands::progress(host, run, turn, "/goal").await?;
            match next(command, current.as_ref(), host.wall_ms()) {
                Ok(change) => {
                    if let Some(mut updated) = change {
                        save(host, sid, &mut updated, &policy.turn_id).await?;
                        current = Some(updated);
                    }
                    if let Some(goal) = &current
                        && goal.status != goal::Status::Active
                    {
                        let status = &json!(goal.status);
                        let title = format!("**Goal: {}**", status.as_str().unwrap_or_default());
                        return host_commands::audit(host, run, turn, title).await.map(Some);
                    }
                }
                Err(GoalError(message)) => {
                    return host_commands::audit(host, run, turn, format!("**{message}**"))
                        .await
                        .map(Some);
                }
            }
        } else if turn.council_entry_id.is_none()
            && let Some(mut updated) = current
                .as_ref()
                .and_then(|goal| goal.resume_user(goal, host.wall_ms()))
        {
            save(host, sid, &mut updated, &policy.turn_id).await?;
            current = Some(updated);
        }
    }
    let set_in = match &current {
        Some(goal) if goal.is_set_by(&turn.presentation.request) => Some(policy.turn_position),
        Some(goal) if goal.status.visible() => {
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
    let mut current = load(&policy.host, &policy.sid).await?;
    if let Some(mut updated) = current
        .as_ref()
        .and_then(|g| g.check_budget(&owner, policy.host.wall_ms()))
    {
        save(&policy.host, &policy.sid, &mut updated, &policy.turn_id).await?;
        current = Some(updated);
    }
    let halt = goal::halt(&owner, current.as_ref());
    policy.goal.lock().current = current;
    Ok(halt.map(|halt| driver::Halt {
        status: halt.status,
        content: vec![json!({"type":"prose","markdown":halt.answer})],
        error: None,
    }))
}

pub(super) async fn account(
    policy: &TurnPolicy,
    update: impl FnOnce(&Goal, &Goal, u64) -> Option<Goal>,
) -> Result<(), RunError> {
    let owned = policy.goal.lock().owner.clone();
    if let Some(owner) = owned
        && let Some(current) = load(&policy.host, &policy.sid).await?
        && let Some(mut next) = update(&current, &owner, policy.host.wall_ms())
    {
        save(&policy.host, &policy.sid, &mut next, &policy.turn_id).await?;
        policy.goal.lock().current = Some(next);
    }
    Ok(())
}

/// Add the goal rules, and the voice rules of a voice turn, to the system prompt.
pub(super) fn project(policy: &TurnPolicy, request: &mut driver::CallRequest) {
    let combined;
    let mut rules = goal::rules();
    if policy.voice {
        combined = format!("{}\n\n{rules}", super::voice::PROMPT);
        rules = &combined;
    }
    let messages = &mut request.request_mut().messages;
    let section = prompt::project_turn_rules(messages, &policy.sections, rules);
    policy.turn_prompt.replace(section);
}

/// The words of the goal until it is complete, cancelled or cleared.
pub(super) fn open_objective(policy: &TurnPolicy) -> Option<String> {
    let live = policy.goal.lock();
    let goal = live.current.as_ref().filter(|goal| goal.status.visible())?;
    Some(goal.objective.clone())
}

/// The turn whose request has the words of the open goal, while the model still sees it.
pub(super) fn shown_in(policy: &TurnPolicy) -> Option<u64> {
    let live = policy.goal.lock();
    live.current.as_ref().filter(|goal| goal.status.visible())?;
    let turn = live.set_in?;
    let is_old =
        |prior: &crate::store::folds::Prior| prior.history.turns.iter().any(|(at, _)| *at == turn);
    let is_folded =
        |folds: &Arc<vis_engine::fold::Ledger>| folds.snapshot().visibility().hidden(turn, None);
    (turn == policy.turn_position
        || (policy.prior.as_ref().is_some_and(is_old)
            && !policy.folds.as_ref().is_some_and(is_folded)))
    .then_some(turn)
}

/// The status of an open goal. Its words are in the request that set it.
pub(super) fn note(policy: &TurnPolicy) -> Option<context::GoalNote> {
    let is_shown = shown_in(policy).is_some();
    let live = policy.goal.lock();
    let goal = live.current.as_ref().filter(|g| g.status.visible())?;
    Some(context::GoalNote {
        status: goal.status,
        objective: (!is_shown).then(|| goal.objective.clone()),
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
    let current = load(host, &sid)
        .await
        .map_err(run_error)?
        .ok_or_else(no_goal)?;
    if current.id != owner.id || current.version != owner.version {
        return Err(no_goal());
    }
    let mut next = current
        .update_goal(&status, host.wall_ms())
        .map_err(|GoalError(message)| ApiError::new(400, "invalid-request", message))?;
    save(host, &sid, &mut next, &activation)
        .await
        .map_err(run_error)?;
    let result = json!({"goal_status":next.status});
    live.lock().current = Some(next);
    Ok(result)
}
