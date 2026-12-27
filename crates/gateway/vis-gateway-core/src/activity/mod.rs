//! Project stored Activity rows without exposing private fields.
use crate::store::{ActivityPage, StoreError, StoreResult};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{
    activity::{
        Counts, Evidence, Fallback, Presentation, Presenter, Projection, ProjectionHistory,
        Resource, Row, Signal, State, TextFormat,
    },
    open::or_default,
};

mod groups;

const BYTE_TARGET: usize = 1024 * 1024;
/// `maxItems` of the resources of a row in `contract/schema/activity.json`.
const RESOURCES: usize = 8;

/// Metadata from the stored Activity history, separate from a filtered page.
#[derive(Clone, Copy, Debug)]
pub struct History {
    pub state: State,
    pub counts: Counts,
    pub revision: i64,
}

/// One row with the identity and state from its database columns.
#[derive(Debug)]
pub struct Record {
    pub id: String,
    pub sequence: i64,
    pub state: State,
    pub value: Value,
}

/// A row as an older gateway stored it. A field of another shape reads as absent. The database
/// has the id, the sequence and the state in columns too.
#[derive(Deserialize)]
struct StoredRow {
    #[serde(default, deserialize_with = "or_default")]
    state: Option<State>,
    operation: String,
    #[serde(default, deserialize_with = "or_default")]
    presenter: Option<Presenter>,
    #[serde(default, alias = "signal", deserialize_with = "or_default")]
    classification: Option<Signal>,
    #[serde(default, deserialize_with = "or_default")]
    summary: String,
    #[serde(default, deserialize_with = "or_default")]
    resources: Vec<Resource>,
    #[serde(default, deserialize_with = "or_default")]
    evidence: Vec<Evidence>,
    #[serde(default, deserialize_with = "or_default")]
    presentation: Option<Presentation>,
    #[serde(default, deserialize_with = "or_default")]
    summary_format: Option<TextFormat>,
    #[serde(default, deserialize_with = "or_default")]
    result_format: Option<TextFormat>,
    #[serde(default, deserialize_with = "or_default")]
    is_truncated: bool,
    #[serde(default, deserialize_with = "or_default")]
    duration_ms: Option<u64>,
    argument_key: Option<String>,
    read_key: Option<String>,
    group_token: Option<String>,
    result_summary: Option<String>,
    error_summary: Option<String>,
    handle_id: Option<String>,
    // Only the groups read these.
    extension: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    group_head: groups::Head,
}

impl StoredRow {
    /// The row that the clients get.
    fn row(self, id: String, sequence: u64, state: State) -> Row {
        let mut row = Row {
            id,
            sequence,
            operation: self.operation,
            presenter: self.presenter.unwrap_or(Presenter::Generic),
            signal: self.classification.unwrap_or(Signal::Generic),
            state,
            summary: self.summary,
            resources: self.resources,
            evidence: self.evidence,
            argument_key: self.argument_key,
            read_key: self.read_key,
            group_token: self.group_token,
            duration_ms: self.duration_ms,
            result_summary: self.result_summary,
            error_summary: self.error_summary,
            summary_format: self.summary_format,
            result_format: self.result_format,
            is_truncated: self.is_truncated.then_some(true),
            children: None,
            fallback: None,
            presentation: self.presentation,
            handle_id: self.handle_id,
        };
        row.resources.truncate(RESOURCES);
        if row.presentation.is_none() {
            row.fallback = Some(fallback(&row));
        }
        row
    }
}

fn read(record: Record) -> StoreResult<groups::Record> {
    let mut stored = StoredRow::deserialize(record.value).map_err(|_| StoreError::Failed)?;
    let sequence = natural(record.sequence);
    Ok(groups::Record {
        extension: stored.extension.take(),
        head: std::mem::take(&mut stored.group_head),
        row: stored.row(record.id, sequence, record.state),
    })
}

fn natural(value: i64) -> u64 {
    value.try_into().unwrap_or_default()
}

/// Match visible text in an Activity record. The search term is lowercase.
pub fn contains(value: &Value, needle: &str) -> bool {
    StoredRow::deserialize(value).is_ok_and(|stored| {
        let state = stored.state.unwrap_or(State::Idle);
        matches_text(&json!(stored.row(String::new(), 0, state)), needle)
    })
}

/// Project one page with the same shape and size limit on each host.
pub fn page(
    aid: &str,
    history: History,
    after: i64,
    next: Option<i64>,
    records: Vec<Record>,
) -> StoreResult<ActivityPage> {
    let sequences: Vec<_> = records.iter().map(|record| record.sequence).collect();
    let rows = records
        .into_iter()
        .map(read)
        .collect::<StoreResult<Vec<_>>>()?;
    let total = rows.len();
    let History {
        state,
        counts,
        revision,
    } = history;
    let all = [
        counts.running,
        counts.succeeded,
        counts.failed,
        counts.cancelled,
    ];
    let create = |n: usize| {
        let next_after = if n < total {
            n.checked_sub(1)
                .and_then(|last| sequences.get(last))
                .copied()
        } else {
            next
        };
        let rows = groups::rows(rows.iter().take(n));
        let projection = Projection {
            history: Some(ProjectionHistory {
                id: aid.into(),
                revision: natural(revision),
                total: all.into_iter().fold(0, u64::saturating_add),
                after: natural(after),
                next_after: next_after.map(natural),
            }),
            ..Projection::new(state, counts, rows)
        };
        ActivityPage {
            after,
            next_after,
            revision,
            projection: json!(projection),
        }
    };
    let fits = |p: &ActivityPage| vis_codec::wire::canonical_json_len(&p.projection) <= BYTE_TARGET;
    let full = create(total);
    if total <= 1 || fits(&full) {
        return Ok(full);
    }
    let (mut lo, mut hi) = (1, total);
    while hi - lo > 1 {
        let mid = lo + (hi - lo) / 2;
        if fits(&create(mid)) {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    Ok(create(lo))
}

fn fallback(row: &Row) -> Fallback {
    let lower = row.operation.to_lowercase();
    let verbs = match lower.as_str() {
        "grep" => ["Searching", "Searched", "Search failed"],
        "ls" => ["Listing", "Listed", "List failed"],
        "cat" => ["Reading", "Read", "Read failed"],
        "patch" => ["Patching", "Patched", "Patch refused"],
        "shell" | "bash" | "powershell" => ["Running", "Ran", "Command failed"],
        "change" => ["Changing", "Changed", "Change failed"],
        "mkdir" => ["Creating", "Created", "Create failed"],
        "write" => ["Writing", "Wrote", "Write failed"],
        "copy" => ["Copying", "Copied", "Copy failed"],
        "move" => ["Moving", "Moved", "Move failed"],
        "link" => ["Linking", "Linked", "Link failed"],
        "delete" => ["Deleting", "Deleted", "Delete failed"],
        _ => [row.operation.as_str(); 3],
    };
    let headline = match row.state {
        State::Cancelled => "Cancelled",
        State::Failed => verbs[2],
        State::Succeeded => verbs[1],
        State::Running | State::Idle => verbs[0],
    };
    let summary = row.summary.trim();
    let object = if matches!(lower.as_str(), "shell" | "bash" | "powershell")
        || row.presenter == Presenter::Shell
    {
        summary.strip_prefix("running: ").unwrap_or(summary)
    } else {
        summary
    };
    let is_named = !object.trim().is_empty() && object.to_lowercase() != lower;
    Fallback {
        headline: headline.into(),
        object: is_named.then(|| object.into()),
    }
}

/// Look in every text of a row but its keys, which no client shows.
fn matches_text(value: &Value, needle: &str) -> bool {
    match value {
        Value::String(s) => s.to_lowercase().contains(needle),
        Value::Array(v) => v.iter().any(|v| matches_text(v, needle)),
        Value::Object(fields) => fields.iter().any(|(k, v)| {
            !matches!(
                k.as_str(),
                "id" | "argument_key" | "read_key" | "handle_id" | "group_token"
            ) && matches_text(v, needle)
        }),
        _ => false,
    }
}
