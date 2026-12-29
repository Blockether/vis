//! Activity: what a tool did, as the clients show it. `vis-gen` writes the types from
//! `contract/schema/activity.json`.

include!("activity_gen.rs");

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
        (!rows.is_empty()).then_some(Self {
            state,
            counts,
            rows,
        })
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
