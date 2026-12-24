use super::*;
use vis_contract::activity::{Counts, State};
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
    let count = |rows: i64| rows.try_into().unwrap_or_default();
    let history = History {
        state: state(page.metadata.state),
        counts: Counts {
            running: count(counts.running),
            succeeded: count(counts.succeeded),
            failed: count(counts.failed),
            cancelled: count(counts.cancelled),
        },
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
                state: state(record.state),
                value: record.row,
            })
            .collect(),
    )
    .map(Some)
    .map_err(|_| db::Error::Invalid("Invalid Activity projection."))
}

const fn state(state: db::ActivityState) -> State {
    match state {
        db::ActivityState::Idle => State::Idle,
        db::ActivityState::Running => State::Running,
        db::ActivityState::Succeeded => State::Succeeded,
        db::ActivityState::Failed => State::Failed,
        db::ActivityState::Cancelled => State::Cancelled,
    }
}
