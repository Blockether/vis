//! Goal transitions. Commit the returned row with a revision check before announcing it.

use crate::{
    queue::{Status as TurnStatus, blank},
    transcript::trim_nonblank,
};
use serde::{Deserialize, Serialize};
use vis_llm_providers::canonical::Usage;

pub const RULES: &str = include_str!("../../../../contract/engine/prompts/goal-rules.txt");
pub const CONTINUATION: &str =
    include_str!("../../../../contract/engine/prompts/goal-continuation.txt");
const MAX_ITERATIONS: u64 = 9_007_199_254_740_991;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Status {
    Active,
    Paused,
    Blocked,
    BudgetLimited,
    Complete,
    Cleared,
}
impl Status {
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Active => "active",
            Self::Paused => "paused",
            Self::Blocked => "blocked",
            Self::BudgetLimited => "budget_limited",
            Self::Complete => "complete",
            Self::Cleared => "cleared",
        }
    }
    pub fn visible(self) -> bool {
        matches!(
            self,
            Self::Active | Self::Paused | Self::Blocked | Self::BudgetLimited
        )
    }
}

/// The goal rules are in each system prompt, also without a goal. A prompt that changes at the
/// start and the end of a goal would drop the prompt cache of the whole session.
pub fn rules() -> &'static str {
    crate::prompt_text::goal_rules()
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Actor {
    User,
    Model,
    Gateway,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Reason {
    GoalSet,
    PauseCommand,
    ResumeCommand,
    ClearCommand,
    /// The user set the next goal while this one was open.
    GoalReplaced,
    NewMessage,
    ModelBlocked,
    ModelComplete,
    IterationLimit,
    TurnFailed,
    TurnCancelled,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Transition {
    pub status: Status,
    pub changed_at: u64,
    pub actor: Actor,
    pub reason: Reason,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub turn_id: Option<String>,
}

impl Transition {
    fn new(status: Status, changed_at: u64, reason: Reason) -> Self {
        let actor = match reason {
            Reason::ModelBlocked | Reason::ModelComplete => Actor::Model,
            Reason::IterationLimit | Reason::TurnFailed | Reason::TurnCancelled => Actor::Gateway,
            Reason::GoalSet
            | Reason::PauseCommand
            | Reason::ResumeCommand
            | Reason::ClearCommand
            | Reason::GoalReplaced
            | Reason::NewMessage => Actor::User,
        };
        Self {
            status,
            changed_at,
            actor,
            reason,
            turn_id: None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Goal {
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub history: Vec<Transition>,
    pub id: String,
    pub objective: String,
    pub status: Status,
    pub iteration_budget: Option<u64>,
    pub iterations_used: u64,
    pub tokens_used: u64,
    pub time_used_ms: u64,
    pub revision: u64,
    pub version: u64,
    pub created_at: u64,
    pub updated_at: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GoalError(pub String);
impl GoalError {
    pub fn none() -> Self {
        Self("This session has no goal. Use /goal <objective>.".into())
    }
}

/// A change that needs no turn.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Control {
    Pause,
    Clear,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Command<'a> {
    Set {
        objective: &'a str,
        budget: Option<u64>,
    },
    Resume,
    Control(Control),
}

const USAGE: &str = "Use /goal <objective>, with --budget N before or after it, or /goal pause, /goal resume or /goal clear.";

/// Parse only this slash. Do not tokenize or rewrite the objective text.
pub fn parse(request: &str) -> Option<Result<Command<'_>, GoalError>> {
    let (name, args) = word(request.trim());
    (name == "/goal").then(|| parse_args(args))
}

fn word(text: &str) -> (&str, &str) {
    text.split_at(text.find(char::is_whitespace).unwrap_or(text.len()))
}

fn flag(text: &str) -> &str {
    text.strip_prefix("--")
        .or_else(|| text.strip_prefix(['—', '–']))
        .unwrap_or("")
}

fn parse_args(args: &str) -> Result<Command<'_>, GoalError> {
    let mut objective = args.trim();
    let (head, rest) = word(objective);
    if rest.is_empty() {
        // A phone writes the first letter large, and two hyphens as one dash.
        match head.to_ascii_lowercase().as_str() {
            "pause" => return Ok(Command::Control(Control::Pause)),
            "clear" => return Ok(Command::Control(Control::Clear)),
            "resume" => return Ok(Command::Resume),
            _ if !matches!(flag(head), "" | "budget") => return Err(GoalError(USAGE.into())),
            _ => (),
        }
    }
    let number = |value: &str| {
        value
            .parse::<u64>()
            .ok()
            .filter(|n| *n <= MAX_ITERATIONS && *n > 0 && value.bytes().all(|c| c.is_ascii_digit()))
            .ok_or_else(|| GoalError("Goal iteration budget must be a positive integer.".into()))
    };
    let mut budget = None;
    if flag(head) == "budget" {
        let (value, rest) = word(rest.trim_start());
        budget = Some(number(value)?);
        objective = rest.trim_start();
    }
    let (head, tail) = word(objective);
    if head == "--" {
        objective = tail.trim_start();
    } else {
        let mut words = objective.rsplitn(2, char::is_whitespace);
        let last = words.next().unwrap_or_default();
        let prefix = words.next().unwrap_or_default().trim_end();
        let (start, candidate) = prefix
            .rsplit_once(char::is_whitespace)
            .unwrap_or(("", prefix));
        if flag(last) == "budget" {
            number("")?;
        } else if flag(candidate) == "budget" {
            if budget.is_some() {
                return Err(GoalError(
                    "Specify --budget only once, before or after the objective.".into(),
                ));
            }
            budget = Some(number(last)?);
            objective = start.trim_end();
        }
        if objective.starts_with("--") {
            return Err(GoalError(USAGE.into()));
        }
    }
    Ok(Command::Set { objective, budget })
}

impl Goal {
    /// The user set this goal with `request`.
    pub fn is_set_by(&self, request: &str) -> bool {
        matches!(parse(request), Some(Ok(Command::Set { objective, .. }))
            if trim_nonblank(objective) == Some(self.objective.as_str()))
    }

    pub fn replace(
        old: Option<&Self>,
        id: String,
        objective: &str,
        budget: Option<u64>,
        now: u64,
    ) -> Result<Self, GoalError> {
        let objective = trim_nonblank(objective)
            .filter(|s| s.encode_utf16().count() <= 44_000)
            .ok_or_else(|| GoalError("Goal objective must contain 1–44000 characters.".into()))?;
        if id.is_empty() || old.is_some_and(|g| g.id == id) {
            return Err(GoalError("A new goal needs a new id.".into()));
        }
        if budget.is_some_and(|b| !(1..=MAX_ITERATIONS).contains(&b)) {
            return Err(GoalError(
                "Goal iteration budget must be an integer from 1 to 9007199254740991.".into(),
            ));
        }
        Ok(Self {
            id,
            history: vec![Transition::new(Status::Active, now, Reason::GoalSet)],
            objective: objective.into(),
            status: Status::Active,
            iteration_budget: budget,
            iterations_used: 0,
            tokens_used: 0,
            time_used_ms: 0,
            revision: old.map_or(1, |g| g.revision + 1),
            version: 1,
            created_at: now,
            updated_at: now,
        })
    }

    pub fn reached(&self) -> bool {
        self.iteration_budget
            .is_some_and(|n| self.iterations_used >= n)
    }

    fn version_matches(&self, started: &Self) -> bool {
        self.id == started.id && self.version == started.version
    }

    fn change(&self, now: u64, update: impl FnOnce(&mut Self)) -> Option<Self> {
        let mut next = self.clone();
        update(&mut next);
        if next == *self {
            return None;
        }
        next.revision += 1;
        next.updated_at = now;
        next.time_used_ms = self.active_elapsed(now);
        Some(next)
    }

    pub fn active_elapsed(&self, now: u64) -> u64 {
        self.time_used_ms
            .saturating_add(if self.status == Status::Active {
                now.saturating_sub(self.updated_at)
            } else {
                0
            })
    }

    fn known(&self) -> Result<&Self, GoalError> {
        if self.status == Status::Cleared {
            return Err(GoalError::none());
        }
        Ok(self)
    }

    /// Pause or clear the goal. A repeated command changes nothing.
    pub fn control(&self, action: Control, now: u64) -> Result<Option<Self>, GoalError> {
        match (action, self.status) {
            (Control::Clear, _) => Ok(self.set_status(Status::Cleared, now, Reason::ClearCommand)),
            (Control::Pause, Status::Active | Status::Paused) => {
                Ok(self.set_status(Status::Paused, now, Reason::PauseCommand))
            }
            (Control::Pause, status) => {
                self.known()?;
                Err(GoalError(format!("Cannot pause a {} goal.", status.name())))
            }
        }
    }

    pub fn resume(&self, now: u64) -> Result<Option<Self>, GoalError> {
        self.known()?;
        if !matches!(self.status, Status::Paused | Status::Blocked) {
            let status = self.status.name();
            return Err(GoalError(format!("Cannot resume a {status} goal.")));
        }
        if self.reached() {
            return Err(GoalError(
                "Goal iteration budget is exhausted. Set a new explicit goal and budget.".into(),
            ));
        }
        Ok(self.set_status(Status::Active, now, Reason::ResumeCommand))
    }

    /// This goal as the history keeps it when the user sets the next one.
    pub fn retire(&self, now: u64) -> Self {
        let next = self
            .status
            .visible()
            .then(|| self.set_status(Status::Cleared, now, Reason::GoalReplaced));
        next.flatten().unwrap_or_else(|| self.clone())
    }

    /// The first turn after a clear tells the model. Name this turn in the change.
    pub fn told_in(&self, turn: &str, now: u64) -> Option<Self> {
        let last = self.history.last()?;
        (self.status == Status::Cleared && last.turn_id.is_none())
            .then(|| {
                self.change(now, |goal| {
                    if let Some(last) = goal.history.last_mut() {
                        last.turn_id = Some(turn.to_owned());
                    }
                })
            })
            .flatten()
    }

    /// The goal ended in `turn`, so the model hears its last status there.
    pub fn is_ended_in(&self, turn: &str) -> bool {
        matches!(self.status, Status::Complete | Status::Cleared)
            && self.history.last().and_then(|last| last.turn_id.as_deref()) == Some(turn)
    }

    /// The caller excludes command-only, cancelled, resumed and Council turns.
    pub fn resume_user(&self, observed: &Self, now: u64) -> Option<Self> {
        (self.version_matches(observed)
            && matches!(self.status, Status::Paused | Status::Blocked)
            && !self.reached())
        .then(|| self.set_status(Status::Active, now, Reason::NewMessage))
        .flatten()
    }

    pub fn update_goal(&self, status: &str, now: u64) -> Result<Self, GoalError> {
        let status = match status {
            "complete" => Status::Complete,
            "blocked" => Status::Blocked,
            _ => {
                return Err(GoalError(
                    "Only complete or blocked may be declared by the model.".into(),
                ));
            }
        };
        let inactive = || {
            GoalError(
                "No goal is active. Check goal_status in the session context; do not update stale work."
                    .into(),
            )
        };
        if self.status != Status::Active {
            return Err(inactive());
        }
        // The new status is never Active, so it always changes.
        let reason = if status == Status::Blocked {
            Reason::ModelBlocked
        } else {
            Reason::ModelComplete
        };
        self.set_status(status, now, reason).ok_or_else(inactive)
    }

    /// Account once for a complete response, before any of its tools change the goal.
    pub fn account_reply(&self, started: &Self, usage: Option<&Usage>, now: u64) -> Option<Self> {
        if started.status != Status::Active || !self.version_matches(started) {
            return None;
        }
        self.change(now, |g| {
            g.iterations_used = g.iterations_used.saturating_add(1);
            if let Some(usage) = usage {
                g.tokens_used = g
                    .tokens_used
                    .saturating_add(usage.input)
                    .saturating_add(usage.output);
            }
        })
    }

    /// Mark the budget exhausted at the next request boundary, after the tools settle.
    pub fn check_budget(&self, started: &Self, now: u64) -> Option<Self> {
        (started.status == Status::Active
            && self.status == Status::Active
            && self.version_matches(started)
            && self.reached())
        .then(|| self.set_status(Status::BudgetLimited, now, Reason::IterationLimit))
        .flatten()
    }

    pub fn pause_on_failure(&self, started: &Self, status: TurnStatus, now: u64) -> Option<Self> {
        (self.version_matches(started)
            && started.status == Status::Active
            && self.status == Status::Active
            && matches!(status, TurnStatus::Failed | TurnStatus::Cancelled))
        .then(|| {
            self.set_status(
                Status::Paused,
                now,
                if status == TurnStatus::Failed {
                    Reason::TurnFailed
                } else {
                    Reason::TurnCancelled
                },
            )
        })
        .flatten()
    }

    fn set_status(&self, status: Status, now: u64, reason: Reason) -> Option<Self> {
        if status == self.status {
            return None;
        }
        self.change(now, |g| {
            g.status = status;
            g.version += u64::from(reason != Reason::IterationLimit);
            // Bound the session snapshot carried by list and stream responses.
            g.history.push(Transition::new(status, now, reason));
            g.history.drain(..g.history.len().saturating_sub(128));
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Halt {
    pub status: TurnStatus,
    pub answer: &'static str,
}

pub fn halt(started: &Goal, current: Option<&Goal>) -> Option<Halt> {
    if started.status != Status::Active {
        return None;
    }
    let Some(goal) = current.filter(|g| g.id == started.id) else {
        return Some(Halt {
            status: TurnStatus::Cancelled,
            answer: "Goal replaced; previous goal work stopped.",
        });
    };
    if goal.status == Status::BudgetLimited {
        return Some(Halt {
            status: TurnStatus::Completed,
            answer: "Goal iteration budget reached. Work stopped before the next model request; the goal is not complete. See the transcript for progress. Set a new explicit goal and iteration budget to continue.",
        });
    }
    if matches!(goal.status, Status::Paused | Status::Cleared)
        || (goal.status == Status::Active && goal.version != started.version)
    {
        return Some(Halt {
            status: TurnStatus::Cancelled,
            answer: "Goal stopped by the user.",
        });
    }
    None
}

/// The ordinary progress reply does not need another sentence from the driver.
pub fn continuation(active: bool) -> Option<&'static str> {
    (active && !blank(CONTINUATION)).then_some(CONTINUATION)
}

#[cfg(test)]
mod command_tests {
    use super::*;

    #[test]
    fn parse_controls_and_keep_the_users_objective() {
        assert_eq!(parse("/goals pause"), None);
        for (input, command) in [
            (" /goal pause ", Command::Control(Control::Pause)),
            ("/goal Clear", Command::Control(Control::Clear)),
            ("/goal resume", Command::Resume),
        ] {
            assert_eq!(parse(input), Some(Ok(command)));
        }
        // More words than the command are an objective.
        assert!(matches!(
            parse("/goal clear the build cache"),
            Some(Ok(Command::Set { .. }))
        ));
        for input in [
            "/goal --budget 7 first \"quoted\"\nsecond",
            "/goal first \"quoted\"\nsecond —budget   7",
        ] {
            assert_eq!(
                parse(input),
                Some(Ok(Command::Set {
                    objective: "first \"quoted\"\nsecond",
                    budget: Some(7)
                }))
            );
        }
        assert_eq!(
            parse("/goal -- pause"),
            Some(Ok(Command::Set {
                objective: "pause",
                budget: None
            }))
        );
        for input in [
            "/goal --budget 0 x",
            "/goal x --budget",
            "/goal --budget 1 x --budget 2",
            "/goal --clear",
            "/goal —pause",
        ] {
            assert!(parse(input).unwrap().is_err());
        }
    }
}
