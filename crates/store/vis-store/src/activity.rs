use crate::prelude::*;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum ActivityState {
    #[default]
    Idle,
    Running,
    Succeeded,
    Failed,
    Cancelled,
}

impl ActivityState {
    pub fn name(self) -> &'static str {
        match self {
            Self::Idle => "idle",
            Self::Running => "running",
            Self::Succeeded => "succeeded",
            Self::Failed => "failed",
            Self::Cancelled => "cancelled",
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ActivityCounts {
    pub running: i64,
    pub succeeded: i64,
    pub failed: i64,
    pub cancelled: i64,
}

impl ActivityCounts {
    pub fn amount(&mut self, state: ActivityState, change: i64) {
        let n = match state {
            ActivityState::Idle => return,
            ActivityState::Running => &mut self.running,
            ActivityState::Succeeded => &mut self.succeeded,
            ActivityState::Failed => &mut self.failed,
            ActivityState::Cancelled => &mut self.cancelled,
        };
        *n = n.saturating_add(change);
    }
    pub fn state(self) -> ActivityState {
        if self.running > 0 {
            ActivityState::Running
        } else if self.failed > 0 {
            ActivityState::Failed
        } else if self.cancelled > 0 {
            ActivityState::Cancelled
        } else if self.succeeded > 0 {
            ActivityState::Succeeded
        } else {
            ActivityState::Idle
        }
    }
    pub fn total(self) -> i64 {
        self.running
            .saturating_add(self.succeeded)
            .saturating_add(self.failed)
            .saturating_add(self.cancelled)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ActivityOwner {
    pub pid: Option<i64>,
    pub started_at: Option<i64>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ActivityMetadata {
    pub state: ActivityState,
    pub counts: ActivityCounts,
    pub revision: i64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ActivityRecord {
    pub id: String,
    pub sequence: i64,
    pub state: ActivityState,
    pub visible: bool,
    pub row: StoredValue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ActivityPage {
    pub history_id: String,
    pub metadata: ActivityMetadata,
    pub after: i64,
    pub next_after: Option<i64>,
    pub records: Vec<ActivityRecord>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ActivitySelection {
    pub only: Option<BTreeSet<String>>,
    pub except: BTreeSet<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ActivityPhase {
    Start,
    Content,
    Terminal(ActivityState),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ActivityEdge<'a> {
    pub id: &'a str,
    pub sequence: i64,
    pub phase: ActivityPhase,
    pub owner: ActivityOwner,
}
