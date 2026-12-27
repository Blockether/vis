use super::*;
use vis_gateway_core::activity as projection;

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
    projection::page(aid, page.history, page.after, page.next_after, page.records)
        .map(Some)
        .map_err(|_| db::Error::Invalid("Invalid Activity projection."))
}
