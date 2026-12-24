//! Activity: what a tool did, as the clients show it. `vis-gen` writes the types from
//! `contract/schema/activity.json`.

include!("activity_gen.rs");

impl Counts {
    fn slot(&mut self, state: State) -> Option<&mut u64> {
        match state {
            State::Idle => None,
            State::Running => Some(&mut self.running),
            State::Succeeded => Some(&mut self.succeeded),
            State::Failed => Some(&mut self.failed),
            State::Cancelled => Some(&mut self.cancelled),
        }
    }
}

impl Projection {
    /// The view of `rows`: how many there are of each state, and the state of them together.
    /// `None` without rows.
    #[must_use]
    pub fn of(rows: Vec<Row>) -> Option<Self> {
        let mut counts = Counts {
            running: 0,
            succeeded: 0,
            failed: 0,
            cancelled: 0,
        };
        for row in &rows {
            if let Some(count) = counts.slot(row.state) {
                *count = count.saturating_add(1);
            }
        }
        // The state that needs a reader first names the whole block.
        let state = [State::Running, State::Failed, State::Cancelled]
            .into_iter()
            .find(|state| rows.iter().any(|row| row.state == *state))
            .unwrap_or(State::Succeeded);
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
