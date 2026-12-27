//! Activity: what a tool did, as the clients show it. `vis-gen` writes the types from
//! `contract/schema/activity.json`.

include!("activity_gen.rs");

use serde_json::Value;

impl Counts {
    /// Add `change` rows of `state`. An idle row has no count.
    pub const fn amount(&mut self, state: State, change: i64) {
        let rows = match state {
            State::Idle => return,
            State::Running => &mut self.running,
            State::Succeeded => &mut self.succeeded,
            State::Failed => &mut self.failed,
            State::Cancelled => &mut self.cancelled,
        };
        *rows = rows.saturating_add_signed(change);
    }

    /// The state of the rows together: the one that needs a reader first.
    #[must_use]
    pub const fn state(self) -> State {
        if self.running > 0 {
            State::Running
        } else if self.failed > 0 {
            State::Failed
        } else if self.cancelled > 0 {
            State::Cancelled
        } else if self.succeeded > 0 {
            State::Succeeded
        } else {
            State::Idle
        }
    }
}

/// A stored history of rows, without the rows.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct History {
    pub state: State,
    pub counts: Counts,
    pub revision: i64,
}

/// A stored row with the identity and the state of its database columns.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Record {
    pub id: String,
    pub sequence: i64,
    pub state: State,
    pub value: Value,
}

impl Projection {
    /// The view of `rows`: how many there are of each state, and the state of them together.
    /// `None` without rows.
    #[must_use]
    pub fn of(rows: Vec<Row>) -> Option<Self> {
        let mut counts = Counts::default();
        for row in &rows {
            counts.amount(row.state, 1);
        }
        // Rows that never ran show as done.
        let state = if counts == Counts::default() {
            State::Succeeded
        } else {
            counts.state()
        };
        (!rows.is_empty()).then(|| Self::new(state, counts, rows))
    }
}

impl Row {
    /// A finished call that shows only its summary.
    #[must_use]
    pub const fn quiet(operation: String, signal: Signal, summary: String) -> Self {
        Self {
            id: String::new(),
            sequence: 0,
            operation,
            presenter: Presenter::Generic,
            signal,
            state: State::Succeeded,
            summary,
            resources: Vec::new(),
            evidence: Vec::new(),
            argument_key: None,
            read_key: None,
            group_token: None,
            duration_ms: None,
            result_summary: None,
            error_summary: None,
            summary_format: None,
            result_format: None,
            is_truncated: None,
            children: None,
            fallback: None,
            presentation: None,
            handle_id: None,
        }
    }
}
