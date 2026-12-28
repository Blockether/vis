//! Activity: what a tool did, as the clients show it. `vis-gen` writes the types from
//! `contract/schema/activity.json`.

include!("activity_gen.rs");

use crate::open::{Any, Object};

/// Give each shell block of a stored Activity the present shape. A gateway before protocol 26
/// named it `terminal` and kept an object for each line.
pub fn read_older(activity: &mut Any) {
    match activity {
        Any::Array(rows) => rows.iter_mut().for_each(read_older),
        Any::Object(fields) => {
            if fields.get("type").and_then(Any::as_str) == Some("terminal") {
                read_older_shell(fields);
            } else {
                fields.values_mut().for_each(read_older);
            }
        }
        Any::Null | Any::Bool(_) | Any::Number(_) | Any::String(_) => {}
    }
}

/// One line of an old shell block.
#[derive(serde::Deserialize)]
struct OlderLine {
    text: String,
    #[serde(default, deserialize_with = "crate::open::or_default")]
    stream: Option<ContentShellOutputStream>,
}

fn read_older_shell(fields: &mut Object) {
    let Some(lines) = fields.remove("lines") else {
        return;
    };
    let lines: Vec<OlderLine> = crate::open::fitting_rows(lines).unwrap_or_default();
    let mut parts: Vec<ContentShellOutput> = Vec::new();
    for line in lines {
        let stream = line.stream.unwrap_or(ContentShellOutputStream::Stdout);
        match parts.last_mut() {
            Some(part) if part.stream == stream => {
                part.text.push('\n');
                part.text.push_str(&line.text);
            }
            _ => parts.push(ContentShellOutput {
                stream,
                text: line.text,
            }),
        }
    }
    fields.insert("type".into(), "shell".into());
    let output = serde_json::to_value(parts).unwrap_or_default();
    fields.insert("output".into(), output);
}

impl Declaration {
    /// The rows of a tool with this name.
    pub fn named(label: impl Into<String>, presenter: Presenter) -> Self {
        Self {
            label: Some(label.into()),
            ..Self::new(presenter)
        }
    }

    /// The row appears when the call ends, not when it starts.
    #[must_use]
    pub const fn quiet(mut self) -> Self {
        self.show_start = Some(false);
        self
    }
}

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
pub struct HistoryRecord {
    pub state: State,
    pub counts: Counts,
    pub revision: i64,
}

/// A stored row with the identity and the state of its database columns.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RowRecord {
    pub id: String,
    pub sequence: i64,
    pub state: State,
    pub value: Any,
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{calls::StoredCall, steps::Step};
    use serde_json::{Value, json};

    /// Transcripts of version 1.10 have these blocks. Without the older shape a command would lose
    /// its whole Activity.
    #[test]
    fn a_stored_terminal_reads_as_a_shell_block() {
        let row = |block: Value| {
            json!({"state":"succeeded","counts":{"running":0,"succeeded":1,"failed":0,"cancelled":0},
                "rows":[{"id":"call-1","sequence":1,"operation":"bash","presenter":"shell",
                "signal":"external","state":"succeeded","summary":"make","resources":[],"evidence":[],
                "presentation":{"headline":"make","summary":"","content":[block]}}]})
        };
        let old = row(
            json!({"type":"terminal","command":["make"],"exit":2,"lines":[
            {"text":"a","stream":"stdout"},{"text":"","stream":"stdout"},
            {"text":"bad","stream":"stderr"},{"text":"b","stream":"stdout"}]}),
        );
        let new = row(json!({"type":"shell","command":["make"],"exit":2,"output":[
            {"stream":"stdout","text":"a\n"},{"stream":"stderr","text":"bad"},
            {"stream":"stdout","text":"b"}]}));

        let calls = json!([{"src":"make","activity":old}]).to_string();
        let calls = StoredCall::read_all(calls.as_bytes()).unwrap();
        assert_eq!(json!(calls[0].activity), new);

        let step = json!({"id":"t:1","position":1,"revision":1,"status":"done","blocks":[
            {"id":"t:1:0","index":0,"status":"done","activity":old}]});
        let step = Step::from_json(step.to_string().as_bytes())
            .unwrap()
            .unwrap();
        assert_eq!(json!(step.blocks[0].activity), new);
    }

    #[test]
    fn a_stored_terminal_without_output_has_no_parts() {
        let mut block = json!({"type":"terminal","command":["make"],"lines":[]});
        read_older(&mut block);
        assert_eq!(
            block,
            json!({"type":"shell","command":["make"],"output":[]})
        );
    }
}
