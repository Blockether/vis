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
}

type State = Rc<RefCell<Active>>;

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

fn store_error(error: vis_core::store::StoreError) -> RunError {
    RunError::Store(format!("{error:?}"))
}

async fn load(host: &NativeTurns, sid: &str) -> Result<Option<Goal>, RunError> {
    host.0
        .store
        .load_goal(sid.into())
        .await
        .map_err(store_error)
}

async fn save(host: &NativeTurns, sid: &str, goal: &Goal) -> Result<(), RunError> {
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
            workspace_commands::progress(host, run, turn, "/goal").await?;
            match next(command, current.as_ref(), host.wall_ms()) {
                Ok(change) => {
                    if let Some(updated) = change {
                        save(host, sid, &updated).await?;
                        current = Some(updated);
                    }
                    if let Some(goal) = &current
                        && goal.status != goal::Status::Active
                    {
                        let status = &json!(goal.status);
                        let title = format!("**Goal: {}**", status.as_str().unwrap_or_default());
                        return workspace_commands::audit(host, run, turn, title)
                            .await
                            .map(Some);
                    }
                }
                Err(GoalError(message)) => {
                    return workspace_commands::audit(host, run, turn, format!("**{message}**"))
                        .await
                        .map(Some);
                }
            }
        } else if turn.council_entry_id.is_none()
            && let Some(updated) = current
                .as_ref()
                .and_then(|goal| goal.resume_user(goal, host.wall_ms()))
        {
            save(host, sid, &updated).await?;
            current = Some(updated);
        }
    }
    let mut live = policy.goal.borrow_mut();
    live.owner = current
        .as_ref()
        .filter(|g| g.status == goal::Status::Active)
        .cloned();
    live.current = current;
    Ok(None)
}

pub(super) fn is_active(state: &State) -> bool {
    let state = state.borrow();
    state.owner.is_some()
        && state
            .current
            .as_ref()
            .is_some_and(|g| g.status == goal::Status::Active)
}

pub(super) async fn halt(policy: &TurnPolicy) -> Result<Option<driver::Halt>, RunError> {
    let owned = policy.goal.borrow().owner.clone();
    let Some(owner) = owned else { return Ok(None) };
    let mut current = load(&policy.host, &policy.sid).await?;
    if let Some(updated) = current
        .as_ref()
        .and_then(|g| g.check_budget(&owner, policy.host.wall_ms()))
    {
        save(&policy.host, &policy.sid, &updated).await?;
        current = Some(updated);
    }
    let halt = goal::halt(&owner, current.as_ref());
    policy.goal.borrow_mut().current = current;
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
    let owned = policy.goal.borrow().owner.clone();
    if let Some(owner) = owned
        && let Some(current) = load(&policy.host, &policy.sid).await?
        && let Some(next) = update(&current, &owner, policy.host.wall_ms())
    {
        save(&policy.host, &policy.sid, &next).await?;
        policy.goal.borrow_mut().current = Some(next);
    }
    Ok(())
}

pub(super) fn project(policy: &TurnPolicy, request: &mut driver::CallRequest) {
    let live = policy.goal.borrow();
    let goal_rules = goal::prompt(policy.interactive, live.current.as_ref().map(|g| g.status));
    #[cfg(feature = "inference")]
    let voice_rules = policy.voice.then_some(super::voice::PROMPT);
    #[cfg(not(feature = "inference"))]
    let voice_rules: Option<&str> = None;
    let combined;
    let rules = match (voice_rules, goal_rules) {
        (Some(voice), Some(goal)) => {
            combined = format!("{voice}\n\n{goal}");
            Some(combined.as_str())
        }
        (voice, goal) => voice.or(goal),
    };
    policy.turn_prompt.replace(rules.and_then(|rules| {
        prompt::project_turn_rules(&mut request.request_mut().messages, &policy.sections, rules)
    }));
    if let Some(current) = &live.current {
        let mut fields = context::Fields::new();
        context_fields(&mut fields, &json!(current));
        let format = policy
            .runtime
            .as_ref()
            .map_or(context::SnapshotFormat::Json, |runtime| {
                runtime.snapshot_format()
            });
        if let Some(snapshot) = context::format_snapshot(&fields, format) {
            request
                .request_mut()
                .messages
                .push(text_message(Role::User, snapshot));
        }
    }
}

pub(crate) fn context_fields(fields: &mut context::Fields, goal: &Value) {
    if matches!(
        goal["status"].as_str(),
        Some("active" | "blocked" | "paused" | "budget_limited")
    ) {
        fields.insert("goal_status".into(), goal["status"].clone());
        fields.insert("goal_objective".into(), goal["objective"].clone());
    }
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
            "No goal is active. Read session['goal_status']; do not update stale work.",
        )
    };
    let owner = live.borrow().owner.clone().ok_or_else(no_goal)?;
    let current = load(host, &sid)
        .await
        .map_err(run_error)?
        .ok_or_else(no_goal)?;
    if current.id != owner.id || current.version != owner.version {
        return Err(no_goal());
    }
    let next = current
        .update_goal(&status, host.wall_ms())
        .map_err(|GoalError(message)| ApiError::new(400, "invalid-request", message))?;
    save(host, &sid, &next).await.map_err(run_error)?;
    let result = json!({"goal_status":next.status});
    live.borrow_mut().current = Some(next);
    Ok(result)
}
