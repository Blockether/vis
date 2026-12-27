use super::NativeStore;
use vis_contract::council::{
    CouncilEntry, CouncilOrigin, CouncilPing, CouncilPublication, CouncilReplay, CouncilSource,
    CouncilThread, NewCouncilEntry,
};
use vis_gateway_core::store::StoreFuture;

pub(super) fn get(store: &NativeStore, id: u64) -> StoreFuture<'_, Option<CouncilEntry>> {
    store.call(move |w| w.db.council_get(id))
}

pub(super) fn page(
    store: &NativeStore,
    space: String,
    thread: Option<u64>,
    after: u64,
    limit: u64,
) -> StoreFuture<'_, Vec<CouncilEntry>> {
    store.call(move |w| w.db.council_page(&space, thread, after, limit))
}

pub(super) fn threads(
    store: &NativeStore,
    space: String,
    after: u64,
    limit: u64,
) -> StoreFuture<'_, Vec<CouncilThread>> {
    store.call(move |w| w.db.council_threads(&space, after, limit))
}

pub(super) fn take_pings(
    store: &NativeStore,
    sid: String,
    space: String,
    turn: Option<String>,
    at: u64,
) -> StoreFuture<'_, Vec<CouncilPing>> {
    store.call(move |w| {
        let rows = w.db.council_pending(&sid, &space, 64)?;
        let ids: Vec<_> = rows.iter().map(|row| row.entry_id.cast_signed()).collect();
        w.db.council_delivered(&sid, turn.as_deref(), &ids, at.cast_signed())?;
        let pings = rows.into_iter().map(|row| CouncilPing {
            entry_id: row.entry_id,
            author_session_id: row.author_session_id.into(),
            created_at: row.created_at,
        });
        Ok(pings.collect())
    })
}

pub(super) fn replay(
    store: &NativeStore,
    session: String,
    key: String,
) -> StoreFuture<'_, Option<CouncilReplay>> {
    store.call(move |w| w.db.council_replay(&session, &key))
}

/// The step of the author that published `entry` from a session block.
fn publishing_step(entry: &CouncilEntry) -> Option<((String, u64), CouncilPublication)> {
    let origin = entry.source_ref.as_ref()?;
    if entry.source != CouncilSource::Host || origin.operation_id.is_none() {
        return None;
    }
    let step = (
        origin.session_turn_state_id.clone()?,
        origin.scope.as_ref()?.iter,
    );
    let mut publication =
        CouncilPublication::new(entry.thread_id, entry.space_id.clone()?, entry.entry_id);
    publication.source_ref = Some(origin.clone());
    Some((step, publication))
}

pub(super) fn insert(
    store: &NativeStore,
    mut entry: NewCouncilEntry,
    recipients: Vec<String>,
    infer_reply: bool,
) -> StoreFuture<'_, CouncilReplay> {
    store.call(move |w| {
        let author = entry.author_session_id.as_str();
        // The author names itself, whatever the source says.
        let origin = CouncilOrigin {
            session_id: author.into(),
            ..entry
                .source_ref
                .unwrap_or_else(|| CouncilOrigin::new(author.into(), None))
        };
        entry.source_ref = Some(w.db.council_source(origin)?);
        let record = w.db.council_insert(&entry, &recipients, infer_reply)?;
        if record.inserted
            && let Some((step, publication)) = publishing_step(&record.entry)
        {
            w.council_publications
                .entry(step)
                .or_default()
                .push(publication);
        }
        Ok(record)
    })
}
