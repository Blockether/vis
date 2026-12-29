//! Activity: what a tool did, as the clients show it. `vis-gen` writes the types from
//! `contract/schema/activity.json`.

include!("activity_gen.rs");

use crate::open::Any;
use serde::{
    Deserialize, Deserializer,
    de::{SeqAccess, Visitor},
};
use std::{borrow::Cow, fmt};

/// The output of a shell block, one row for each line, as a gateway before protocol 26 stored it.
struct ShellLines(Vec<ContentShellOutput>);

impl From<ShellLines> for Vec<ContentShellOutput> {
    fn from(lines: ShellLines) -> Self {
        lines.0
    }
}

impl<'de> Deserialize<'de> for ShellLines {
    fn deserialize<D: Deserializer<'de>>(lines: D) -> Result<Self, D::Error> {
        lines.deserialize_seq(ShellParts)
    }
}

/// Joins the lines of one stream that follow each other, with a line feed between them.
struct ShellParts;

impl<'de> Visitor<'de> for ShellParts {
    type Value = ShellLines;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("the lines of a command")
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut lines: A) -> Result<ShellLines, A::Error> {
        #[derive(Deserialize)]
        struct Line<'a> {
            stream: ContentShellOutputStream,
            #[serde(borrow)]
            text: Cow<'a, str>,
        }
        let mut parts: Vec<ContentShellOutput> = Vec::new();
        while let Some(Line { stream, text }) = lines.next_element()? {
            match parts.last_mut() {
                Some(part) if part.stream == stream => {
                    part.text.push('\n');
                    part.text.push_str(&text);
                }
                _ => parts.push(ContentShellOutput {
                    stream,
                    text: text.into_owned(),
                }),
            }
        }
        Ok(ShellLines(parts))
    }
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
        let block = json!({"type":"terminal","command":["make"],"lines":[]});
        let block = Content::deserialize(&block).unwrap();
        assert_eq!(
            json!(block),
            json!({"type":"shell","command":["make"],"output":[]})
        );
    }
}
