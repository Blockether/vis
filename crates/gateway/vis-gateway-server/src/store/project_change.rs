//! Stop the old users of a folder before the writer changes its meaning.
use super::*;
use crate::host::project_work::{self, Fence};

fn affected(w: &Worker, id: &str, from: Option<&str>) -> db::Result<Vec<String>> {
    let mut sessions = w.db.project_session_ids(id)?;
    if let Some(from) = from {
        sessions.extend(w.db.sessions_at_root(from)?);
        sessions.sort_unstable();
        sessions.dedup();
    }
    let mut ids = w.db.session_delete_scope(&sessions)?;
    ids.extend(sessions);
    ids.sort_unstable();
    ids.dedup();
    Ok(ids)
}

fn moved_from<'a>(row: &'a db::ProjectRecord, patch: Option<&ProjectPatch>) -> Option<&'a str> {
    let next = patch?.root.as_deref()?;
    row.root.as_deref().filter(|old| *old != next)
}

// A cold session can have a checkpoint but no in-memory driver to settle it.
fn discard_pending(w: &Worker, ids: &[String]) -> db::Result<()> {
    if ids.is_empty() {
        return Ok(());
    }
    for row in w.db.list_pending_turns()?.turns {
        if ids.binary_search(&row.session_id).is_err() {
            continue;
        }
        if row.kind == db::PendingKind::Queued {
            return Err(conflict());
        }
        let last =
            w.db.turn_states(&row.turn_id)?
                .pop()
                .map(|state| state.state_id);
        if !w.db.abandon_parked_run(&row, last.as_ref())? {
            return Err(conflict());
        }
    }
    Ok(())
}

fn conflict() -> db::Error {
    db::Error::Conflict(db::Conflict::Constraint)
}

/// Whether an edit stops the work in the sessions of the project: it moves the folder, or it
/// changes the archive. A member project cannot move.
fn stops_work(w: &Worker, row: &db::ProjectRecord, edit: &ProjectPatch) -> db::Result<bool> {
    if edit.root.is_none() || edit.root == row.root {
        let is_archived = row.archived_at.is_some();
        return Ok(edit.archived.is_some_and(|value| value != is_archived));
    }
    if row.owner_id != MAIN_OWNER {
        return Err(db::Error::Invalid("The folder of a member project stays."));
    }
    w.keep_apart(&row.owner_id, edit.root.as_deref())?;
    Ok(true)
}

/// The project before the change, and the fence around the sessions that the change stops.
/// Without an edit, the project goes.
fn close_project(
    w: &Worker,
    id: &str,
    edit: Option<&ProjectPatch>,
) -> db::Result<(Option<db::ProjectRecord>, Option<Fence>)> {
    let before = w.db.project_get(id)?;
    let Some(row) = &before else {
        return Ok((None, None));
    };
    if let Some(edit) = edit
        && !stops_work(w, row, edit)?
    {
        return Ok((before, None));
    }
    let ids = affected(w, id, moved_from(row, edit))?;
    let fence = Fence::close_project(ids, Some(row.id.clone())).ok_or_else(conflict)?;
    Ok((before, Some(fence)))
}

/// Write the change, unless the project or its sessions changed since the fence closed.
fn write_project(
    w: &Worker,
    id: &str,
    before: Option<&db::ProjectRecord>,
    edit: Option<&ProjectPatch>,
    fence: Option<&Fence>,
) -> db::Result<Option<Project>> {
    let live = w.db.project_get(id)?;
    if live.as_ref() != before {
        return Err(conflict());
    }
    if let Some(held) = fence {
        let from = live.as_ref().and_then(|row| moved_from(row, edit));
        if affected(w, id, from)? != held.0 {
            return Err(conflict());
        }
        discard_pending(w, &held.0)?;
    }
    let Some(edit) = edit else {
        w.db.project_delete(id)?;
        return Ok(None);
    };
    Ok(w.db.project_update(id, edit)?.map(project))
}

impl NativeStore {
    pub(super) fn change_project(
        &self,
        id: String,
        patch: Option<ProjectPatch>,
    ) -> StoreFuture<'_, Option<Project>> {
        changed(Box::pin(async move {
            let key = id.clone();
            let edit = patch.clone();
            let (before, fence) = self
                .call(move |w| close_project(w, &key, edit.as_ref()))
                .await?;
            if let Some(held) = &fence {
                self.stop_work(held).await?;
            }
            // A dropped request cannot reopen the fence ahead of the queued write.
            self.call(move |w| {
                let result = write_project(w, &id, before.as_ref(), patch.as_ref(), fence.as_ref());
                drop(fence);
                result
            })
            .await
        }))
    }

    /// Wait until no work runs behind the fence.
    async fn stop_work(&self, held: &Fence) -> Result<(), StoreError> {
        held.drain_direct_blocks()
            .await
            .map_err(|_| StoreError::Failed)?;
        let turns = self.turns.lock().upgrade();
        let Some(turns) = turns else {
            return Ok(());
        };
        turns
            .stop_project(&held.0)
            .await
            .map_err(|_| StoreError::Failed)
    }

    /// Pin the generation before the database read, never after a stale read.
    pub(super) fn work_facts(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        let epoch = project_work::generation(&id);
        let read = self.session(id, |store, page: db::SessionPageFacts| {
            let row = open_session(page, |page| facts(store, page, true))?;
            let project = match &row.session.project_id {
                Some(id) => store.project_get(id)?,
                None => None,
            };
            let is_archived = project.as_ref().is_some_and(|p| p.archived_at.is_some());
            let is_own = project.is_some_and(|p| {
                Some(&p.owner_id) == row.session.owner_id.as_ref() && p.root == row.root
            });
            Ok((row, db::SessionProject::new(is_archived, is_own)))
        });
        Box::pin(async move {
            Ok(read.await?.map(|(mut row, project)| {
                row.project_epoch = epoch_of(project, row.is_member(), epoch);
                row
            }))
        })
    }

    /// The same checks as in `work_facts`, from one small row.
    pub(super) fn work_scope(&self, id: String) -> StoreFuture<'_, Option<SessionScope>> {
        let epoch = project_work::generation(&id);
        let read = self.session(id.clone(), |_, row: db::SessionScope| {
            check_apart(row.owner_id.as_deref(), row.root.as_deref())?;
            Ok(row)
        });
        Box::pin(async move {
            Ok(read.await?.map(|row| {
                let mut scope = SessionScope {
                    project_epoch: epoch,
                    id,
                    root: row.root,
                    owner_id: row.owner_id,
                    project_id: row.project_id,
                    runtime_id: row.runtime_id,
                    title: row.title,
                    provider: row.provider,
                    is_archived: row.is_archived,
                };
                scope.project_epoch = epoch_of(row.project, scope.is_member(), epoch);
                scope
            }))
        })
    }
}

/// The generation of a session, or one that never opens when its project closes it.
fn epoch_of(project: db::SessionProject, is_member: bool, epoch: u64) -> u64 {
    if project.is_closed(is_member) {
        return u64::MAX;
    }
    epoch
}
