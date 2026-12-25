use crate::prelude::*;

/// Where the last model history read stopped. Only the backend that made it reads it.
#[derive(Debug)]
pub struct HistoryCursor {
    pub ticket: i64,
    pub state: SessionStateId,
    pub before: i64,
    pub ordinal: usize,
    pub version: i64,
}

#[derive(Debug)]
pub struct HistorySlice {
    pub rows: Vec<TurnHistory>,
    pub iterations: BTreeMap<String, Vec<ReplayIteration>>,
    pub cursor: Option<HistoryCursor>,
    pub appended: bool,
}
