use super::*;
use vis_gateway_core::activity::{self as projection, History, Record};

pub(super) fn page(
    db: &dyn db::Store,
    sid: &str,
    aid: &str,
    query: ActivityQuery,
) -> db::Result<Option<ActivityPage>> {
    let needle = query
        .search
        .filter(|s| !s.trim().is_empty())
        .map(|s| s.to_lowercase());
    let Some(page) = db.activity_records(sid, aid, query.after, query.limit, &mut |row| {
        needle
            .as_ref()
            .is_none_or(|needle| projection::contains(row, needle))
    })?
    else {
        return Ok(None);
    };
    let counts = page.metadata.counts;
    let history = History {
        state: state(page.metadata.state).into(),
        counts: [
            counts.running,
            counts.succeeded,
            counts.failed,
            counts.cancelled,
        ],
        revision: page.metadata.revision,
    };
    projection::page(
        aid,
        history,
        page.after,
        page.next_after,
        page.records
            .into_iter()
            .map(|record| Record {
                id: record.id,
                sequence: record.sequence,
                state: state(record.state).into(),
                value: record.row,
            })
            .collect(),
    )
    .map(Some)
    .map_err(|_| db::Error::Invalid("Invalid Activity projection."))
}

fn state(state: db::ActivityState) -> &'static str {
    use db::ActivityState::*;
    match state {
        Idle => "idle",
        Running => "running",
        Succeeded => "succeeded",
        Failed => "failed",
        Cancelled => "cancelled",
    }
}
