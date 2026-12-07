//! Persistent goal state owned by the current browser turn.
use super::{BrowserTurns, workspace_commands::audit};
use crate::{
    ports::{BrowserClock, BrowserRandom},
    sqlite::statement,
};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
};
use vis_core::{
    ports::{Clock, Random},
    store::Store,
};
use vis_engine::{
    context,
    driver::{CallRequest, Cancel, Halt, Run, RunError},
    goal::{self, Command, Goal, GoalError},
    prompt,
    queue::{Event, Status, Turn},
    reducer::Outcome,
    transcript::text_message,
};
use vis_guest::runtime::Fault;
use vis_providers::canonical::{FinalResponse, Role};

pub(super) struct GoalTurn {
    host: BrowserTurns,
    sid: String,
    signal: Rc<Cancel>,
    owner: RefCell<Option<Goal>>,
    current: RefCell<Option<Goal>>,
    failed: Cell<bool>,
}

fn save_error() -> RunError {
    RunError::Store("Cannot save the browser goal.".into())
}

impl GoalTurn {
    pub fn new(host: BrowserTurns, sid: String, signal: Rc<Cancel>) -> Self {
        Self {
            host,
            sid,
            signal,
            owner: RefCell::default(),
            current: RefCell::default(),
            failed: Cell::new(false),
        }
    }

    async fn load(&self) -> Result<Option<Goal>, RunError> {
        self.host
            .0
            .store
            .session_get(self.sid.clone())
            .await
            .map_err(|_| save_error())?
            .and_then(|row| row.session.goal)
            .map(serde_json::from_value)
            .transpose()
            .map_err(|_| save_error())
    }

    async fn save(&self, goal: &Goal) -> Result<(), RunError> {
        let wire = json!(goal);
        let rows = self.host.0.store.queries(&[statement(
            "UPDATE session_soul SET goal=?3 WHERE id=?1 AND coalesce(json_extract(goal,'$.revision'),0)=?2 RETURNING id",
            json!([self.sid, goal.revision.saturating_sub(1), wire.to_string()]),
        )]).await.map_err(|_| save_error())?;
        if !rows[0][0]["id"].is_string() {
            return Err(RunError::StaleRun);
        }
        self.current.replace(Some(goal.clone()));
        self.host
            .publish(
                &self.sid,
                Event::new("session.goal_updated", json!({"goal":wire})),
            )
            .await
            .map_err(|_| RunError::Events("Cannot publish the browser goal.".into()))
    }

    pub async fn start(&self, run: &Run, turn: &Turn) -> Result<Option<Outcome>, RunError> {
        let mut current = self.load().await?;
        if turn.council_entry_id.is_none() {
            let now = BrowserClock.wall_ms();
            if let Some(command) = goal::parse(&turn.presentation.request) {
                let update = command.and_then(|cmd| match cmd {
                    Command::Set { objective, budget } => {
                        let id = BrowserRandom
                            .uuid()
                            .ok_or_else(|| GoalError("Cannot make a goal ID.".into()))?;
                        Goal::replace(current.as_ref(), id, objective, budget, now).map(Some)
                    }
                    Command::Control(control) => current
                        .as_ref()
                        .ok_or_else(|| {
                            GoalError("This session has no goal. Use /goal <objective>.".into())
                        })?
                        .control(control, now),
                });
                match update {
                    Ok(change) => {
                        if let Some(next) = change {
                            self.save(&next).await?;
                            current = Some(next);
                        }
                        if let Some(goal) = &current
                            && goal.status != goal::Status::Active
                        {
                            let label = json!(goal.status);
                            return audit(
                                &self.host,
                                run,
                                turn,
                                format!("**Goal: {}**", label.as_str().unwrap_or_default()),
                            )
                            .await
                            .map(Some);
                        }
                    }
                    Err(GoalError(message)) => {
                        return audit(&self.host, run, turn, format!("**{message}**"))
                            .await
                            .map(Some);
                    }
                }
            } else if let Some(next) = current.as_ref().and_then(|g| g.resume_user(g, now)) {
                self.save(&next).await?;
                current = Some(next);
            }
        }
        self.owner.replace(
            current
                .as_ref()
                .filter(|g| g.status == goal::Status::Active)
                .cloned(),
        );
        self.current.replace(current);
        Ok(None)
    }

    pub fn active(&self) -> bool {
        self.owner.borrow().is_some()
            && self
                .current
                .borrow()
                .as_ref()
                .is_some_and(|g| g.status == goal::Status::Active)
    }

    pub fn project(
        &self,
        request: &mut CallRequest,
        sections: &[prompt::Section],
        interactive: bool,
    ) -> Option<prompt::Section> {
        let status = self.current.borrow().as_ref().map(|g| g.status);
        let messages = &mut request.request_mut().messages;
        let projected = goal::prompt(interactive, status)
            .and_then(|rules| prompt::project_turn_rules(messages, sections, rules));
        let mut fields = context::Fields::new();
        self.patch_fields(&mut fields);
        if let Some(snapshot) = context::format_snapshot(&fields, context::SnapshotFormat::Json) {
            messages.push(text_message(Role::User, snapshot));
        }
        projected
    }

    pub fn patch_fields(&self, fields: &mut context::Fields) {
        fields.remove("goal_status");
        fields.remove("goal_objective");
        if let Some(goal) = self
            .current
            .borrow()
            .as_ref()
            .filter(|g| g.status.visible())
        {
            fields.insert("goal_status".into(), json!(goal.status));
            fields.insert("goal_objective".into(), json!(goal.objective));
        }
    }

    async fn change(
        &self,
        transition: impl FnOnce(&Goal, &Goal, u64) -> Option<Goal>,
    ) -> Result<(), RunError> {
        let owner = self.owner.borrow().clone();
        if let Some(owner) = owner
            && let Some(current) = self.load().await?
            && let Some(next) = transition(&current, &owner, BrowserClock.wall_ms())
        {
            self.save(&next).await?;
        }
        Ok(())
    }

    pub async fn accepted(&self, reply: &FinalResponse) {
        if self
            .change(|current, owner, now| current.account_reply(owner, reply.usage.as_ref(), now))
            .await
            .is_err()
        {
            self.failed.set(true);
        }
    }

    pub async fn finish(&self, status: Status) {
        let _ = self
            .change(|current, owner, now| current.pause_on_failure(owner, status, now))
            .await;
    }

    pub async fn halt(&self) -> Option<Halt> {
        if self.failed.get() || self.change(Goal::check_budget).await.is_err() {
            return Some(Halt {
                status: Status::Failed,
                content: vec![],
                error: Some("Cannot check the session goal.".into()),
            });
        }
        let owner = self.owner.borrow();
        let current = self.current.borrow();
        let status = goal::halt(owner.as_ref()?, current.as_ref())?;
        Some(Halt {
            status: status.status,
            content: vec![json!({"type":"prose","markdown":status.answer})],
            error: None,
        })
    }

    pub async fn update(&self, args: Value) -> Result<Value, Fault> {
        let fault = |code: &str, message: &str| Fault {
            code: code.into(),
            message: message.into(),
            data: None,
        };
        let unavailable = || fault("inactive-goal", "This turn has no active goal.");
        let status = args
            .get("status")
            .and_then(Value::as_str)
            .filter(|_| args.as_object().is_some_and(|obj| obj.len() == 1))
            .ok_or_else(|| fault("invalid-request", "Supply only a goal status."))?;
        let owner = self.owner.borrow().clone().ok_or_else(unavailable)?;
        let current = self
            .load()
            .await
            .map_err(|_| unavailable())?
            .filter(|g| g.id == owner.id && g.version == owner.version)
            .ok_or_else(unavailable)?;
        if self.signal.stopped() {
            return Err(unavailable());
        }
        let next = current
            .update_goal(status, BrowserClock.wall_ms())
            .map_err(|GoalError(message)| fault("invalid-goal-status", &message))?;
        self.save(&next).await.map_err(|_| unavailable())?;
        Ok(json!({"goal_status":next.status}))
    }
}
