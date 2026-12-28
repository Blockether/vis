use crate::prelude::*;
use vis_contract::activity::{HistoryRecord, RowRecord, State};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ActivityOwner {
    pub pid: Option<i64>,
    pub started_at: Option<i64>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ActivityPage {
    pub history_id: String,
    pub history: HistoryRecord,
    pub after: i64,
    pub next_after: Option<i64>,
    pub records: Vec<RowRecord>,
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
    Terminal(State),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ActivityEdge<'a> {
    pub id: &'a str,
    pub sequence: i64,
    pub phase: ActivityPhase,
    pub owner: ActivityOwner,
}
