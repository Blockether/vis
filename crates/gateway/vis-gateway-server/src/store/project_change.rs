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
                .call(move |w| {
                    let before = w.db.project_get(&key)?;
                    let Some(row) = &before else {
                        return Ok((None, None));
                    };
                    if let Some(edit) = &edit {
                        let moving = edit.root.is_some() && edit.root != row.root;
                        if moving {
                            if row.owner_id != MAIN_OWNER {
                                return Err(db::Error::Invalid(
                                    "The folder of a member project stays.",
                                ));
                            }
                            w.keep_apart(&row.owner_id, edit.root.as_deref())?;
                        }
                        if !moving
                            && edit
                                .archived
                                .is_none_or(|value| value == row.archived_at.is_some())
                        {
                            return Ok((before, None));
                        }
                    }
                    let fence = Fence::close(affected(w, &key, moved_from(row, edit.as_ref()))?)
                        .ok_or_else(conflict)?;
                    Ok((before, Some(fence)))
                })
                .await?;
            if let Some(held) = &fence {
                held.drain_direct_blocks()
                    .await
                    .map_err(|_| StoreError::Failed)?;
                let turns = self.turns.lock().upgrade();
                if let Some(turns) = turns {
                    turns
                        .stop_project(&held.0)
                        .await
                        .map_err(|_| StoreError::Failed)?;
                }
            }
            // A dropped request cannot reopen the fence ahead of the queued write.
            self.call(move |w| {
                let live = w.db.project_get(&id)?;
                if live != before {
                    return Err(conflict());
                }
                if let Some(held) = &fence {
                    let from = live
                        .as_ref()
                        .and_then(|row| moved_from(row, patch.as_ref()));
                    if affected(w, &id, from)? != held.0 {
                        return Err(conflict());
                    }
                    discard_pending(w, &held.0)?;
                }
                let result = if let Some(edit) = patch {
                    w.db.project_update(&id, &edit)?.map(project)
                } else {
                    w.db.project_delete(&id)?;
                    None
                };
                drop(fence);
                Ok(result)
            })
            .await
        }))
    }

    /// Pin the generation before the database read, never after a stale read.
    pub(super) fn work_facts(
        &self,
        id: String,
        full: bool,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        let epoch = project_work::generation(&id);
        let read = self.session(id, if full { full_session } else { session_scope });
        Box::pin(async move {
            let mut answer = read.await?;
            if let Some(row) = &mut answer
                && row.project_epoch != u64::MAX
            {
                row.project_epoch = epoch;
            }
            Ok(answer)
        })
    }
}

fn full_session(store: &dyn db::Store, page: db::SessionPageFacts) -> db::Result<SessionFacts> {
    let facts = open_session(page, |page| facts(store, page, true))?;
    check(store, facts)
}
fn session_scope(store: &dyn db::Store, page: db::SessionPageFacts) -> db::Result<SessionFacts> {
    check(store, open_session(page, |page| Ok(scope(page, true)))?)
}
fn check(store: &dyn db::Store, mut facts: SessionFacts) -> db::Result<SessionFacts> {
    let project = match &facts.session.project_id {
        Some(id) => store.project_get(id)?,
        None => None,
    };
    if project.as_ref().is_some_and(|p| p.archived_at.is_some())
        || (facts.is_member()
            && !project.is_some_and(|p| {
                Some(&p.owner_id) == facts.session.owner_id.as_ref() && p.root == facts.root
            }))
    {
        facts.project_epoch = u64::MAX;
    }
    Ok(facts)
}
