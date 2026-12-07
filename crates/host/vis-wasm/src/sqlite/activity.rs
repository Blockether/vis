use super::{SqliteStore, integer, text};
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::storage::{StoredValue, parse_document};
use vis_core::{
    activity::{self, History, Record},
    store::{ActivityPage, ActivityQuery, StoreError::Failed, StoreResult},
};

pub(super) async fn page(
    store: &SqliteStore,
    sid: String,
    aid: String,
    query: ActivityQuery,
) -> StoreResult<Option<ActivityPage>> {
    let rows = store.query("SELECT revision,vis_doc(metadata) AS doc FROM activity_history WHERE session_soul_id=?1 AND id=?2", json!([sid,aid])).await?;
    let Some(head) = rows.first() else {
        return Ok(None);
    };
    let revision = integer(head, "revision")?;
    let document = parse_document(text(head, "doc")?.as_bytes()).map_err(|_| Failed)?;
    fn field<'a>(value: &'a StoredValue, key: &str) -> Option<&'a StoredValue> {
        let StoredValue::Map(fields) = value else {
            return None;
        };
        fields.iter().find_map(|(name, value)| {
            matches!(name, StoredValue::Keyword(_, s) | StoredValue::String(s) if s == key)
                .then_some(value)
        })
    }
    let mut counts = [0; 4];
    for (count, key) in counts
        .iter_mut()
        .zip(["running", "succeeded", "failed", "cancelled"])
    {
        if let Some(StoredValue::Integer(n)) =
            field(&document, "counts").and_then(|v| field(v, key))
        {
            *count = *n;
        }
    }
    let state: String = match counts {
        [n, ..] if n > 0 => "running",
        [_, _, n, _] if n > 0 => "failed",
        [_, _, _, n] if n > 0 => "cancelled",
        [_, n, ..] if n > 0 => "succeeded",
        _ => "idle",
    }
    .into();
    let mut records: Vec<Record> = Vec::new();
    let needle = query
        .search
        .filter(|s| !s.trim().is_empty())
        .map(|s| s.to_lowercase());
    let mut cursor = query.after;
    let mut next = None;
    'scan: loop {
        // Bound each reply. A large record must not force a full history into JS.
        let rows = store
            .query(
                "SELECT i.id,i.sequence,i.state,vis_doc(i.payload) AS doc
            FROM activity_invocation i JOIN activity_history h ON i.history_id=h.id
            WHERE i.history_id=?1 AND i.sequence>?2 AND i.visible=1 AND h.session_soul_id=?3
            ORDER BY i.sequence LIMIT 8",
                json!([aid, cursor, sid]),
            )
            .await?;
        let done = rows.len() < 8;
        for row in rows {
            cursor = integer(&row, "sequence")?;
            let value = parse_document(text(&row, "doc")?.as_bytes()).map_err(|_| Failed)?;
            if needle
                .as_ref()
                .is_some_and(|s| !activity::contains(&value, s))
            {
                continue;
            }
            if records.len() >= query.limit {
                next = records.last().map(|r| r.sequence);
                break 'scan;
            }
            records.push(Record {
                id: text(&row, "id")?,
                sequence: cursor,
                state: text(&row, "state")?,
                value,
            });
        }
        if done {
            break;
        }
    }
    // Separate worker calls can observe a write to the history between batches.
    let rows = store
        .query(
            "SELECT revision FROM activity_history WHERE session_soul_id=?1 AND id=?2",
            json!([sid, aid]),
        )
        .await?;
    if rows.first().and_then(|row| row["revision"].as_i64()) != Some(revision) {
        return Err(vis_core::store::StoreError::Conflict);
    }
    activity::page(
        &aid,
        History {
            state,
            counts,
            revision,
        },
        query.after,
        next,
        records,
    )
    .map(Some)
}

/// Resolve references against this session only. Never return another owner's rows.
pub(super) async fn hydrate(
    store: &SqliteStore,
    sid: &str,
    steps: &mut [Value],
) -> StoreResult<()> {
    let ids = steps
        .iter()
        .flat_map(|step| step["forms"].as_array().into_iter().flatten())
        .filter_map(activity::history_id)
        .collect::<BTreeSet<_>>();
    let mut pages = BTreeMap::new();
    for id in ids {
        if let Some(page) = page(
            store,
            sid.into(),
            id.into(),
            ActivityQuery {
                after: 0,
                limit: 32,
                search: None,
            },
        )
        .await?
        {
            pages.insert(id.to_owned(), page.projection);
        }
    }
    for form in steps
        .iter_mut()
        .filter_map(|step| step.get_mut("forms").and_then(Value::as_array_mut))
        .flatten()
    {
        if let Some(id) = activity::history_id(form) {
            if let Some(page) = pages.get(id) {
                form["activity"] = page.clone();
            } else if let Some(fields) = form.as_object_mut() {
                fields.remove("activity");
            }
        }
    }
    Ok(())
}
