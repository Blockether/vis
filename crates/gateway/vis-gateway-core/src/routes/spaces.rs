use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::ApiFuture,
    store::{ArchiveFilter, Space, SpacePatch},
};
use serde::Serialize;
use vis_contract::projects::{SpaceCreate, SpaceEdit, SpaceSessionsAction};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/spaces", list),
    (Method::Post, "/v1/spaces", create),
    (Method::Patch, "/v1/spaces/:gid", patch),
    (Method::Delete, "/v1/spaces/:gid", delete),
    (Method::Put, "/v1/sessions/:sid/spaces/:gid", join),
    (Method::Delete, "/v1/sessions/:sid/spaces/:gid", leave),
];

/// One window of the Spaces.
#[derive(Clone, Serialize)]
pub(super) struct Page {
    pub spaces: Vec<Space>,
    total: usize,
    session_total: i64,
    limit: Option<i64>,
    offset: usize,
    has_more: bool,
}

/// A query can narrow the viewer's Spaces, not select another owner's Spaces.
pub(super) async fn visible(
    g: &Gateway,
    viewer: Option<&str>,
    owner: Option<&str>,
    archive: ArchiveFilter,
) -> Result<Vec<Space>, ApiError> {
    let viewer = viewer.unwrap_or("local");
    if owner.is_some_and(|owner| owner != viewer) {
        return Ok(Vec::new());
    }
    Ok(g.services()
        .store
        .space_list(Some(viewer.into()), archive)
        .await?)
}

pub(super) async fn page(
    g: &Gateway,
    viewer: Option<&str>,
    owner: Option<&str>,
    archive: ArchiveFilter,
    limit: Option<i64>,
    offset: Option<i64>,
) -> Result<Page, ApiError> {
    let rows = visible(g, viewer, owner, archive).await?;
    let total = rows.len();
    let session_total: i64 = rows.iter().map(|row| row.session_count).sum();
    let offset = offset.unwrap_or(0).max(0) as usize;
    let limit = limit.map(|n| n.max(0));
    let spaces: Vec<_> = rows
        .into_iter()
        .skip(offset)
        .take(limit.map_or(usize::MAX, |n| n as usize))
        .collect();
    Ok(Page {
        has_more: offset.saturating_add(spaces.len()) < total,
        spaces,
        total,
        session_total,
        limit,
        offset,
    })
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let payload = page(
            g,
            req.member(),
            req.query_str(QueryKey::Owner).as_deref(),
            archived(req)?,
            req.query_str(QueryKey::Limit).and_then(|s| s.parse().ok()),
            req.query_str(QueryKey::Offset).and_then(|s| s.parse().ok()),
        )
        .await?;
        validated(req, &payload)
    })
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: SpaceCreate = req.body().await?;
        let filled = |text: String| Some(text).filter(|text| !text.trim().is_empty());
        let name = filled(body.name).ok_or_else(|| invalid("name must be a non-blank string"))?;
        let owner = req.member().unwrap_or("local");
        if body.owner_id.and_then(filled).is_some_and(|id| id != owner) {
            return Err(invalid("owner_id must match the request owner"));
        }
        let space = g
            .services()
            .store
            .space_create(Some(owner.into()), name, body.color)
            .await?;
        answer(201, space)
    })
}

/// A member's private Space looks missing to a gateway-owner route.
pub(super) async fn existing(g: &Gateway, id: &str) -> Result<String, ApiError> {
    owned(g, "local", id).await
}

async fn owned(g: &Gateway, owner: &str, id: &str) -> Result<String, ApiError> {
    let normalized = id.to_ascii_lowercase();
    if valid_uuid(id)
        && g.services()
            .store
            .space_get(normalized.clone())
            .await?
            .is_some_and(|space| space.owner_id == owner)
    {
        Ok(normalized)
    } else {
        Err(not_found("space", id))
    }
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Gid);
        let SpaceEdit {
            name,
            color,
            archived,
        } = req.body().await?;
        let owner = req.member().unwrap_or("local");
        let id = owned(g, owner, &raw).await?;
        if name.as_ref().is_some_and(|name| name.trim().is_empty()) {
            return Err(invalid("name must be a non-blank string"));
        }
        if name.is_none() && color.is_none() && archived.is_none() {
            return Err(invalid("no Space fields to update"));
        }
        let members = if archived == Some(true) {
            idle_members(g, req.member(), &id).await?
        } else {
            Vec::new()
        };
        let space = g
            .services()
            .store
            .space_patch(
                owner.into(),
                id,
                SpacePatch {
                    name,
                    color,
                    archived,
                },
            )
            .await?
            .ok_or_else(|| not_found("space", &raw))?;
        for sid in members {
            sessions::release_held(g, sid).await;
        }
        answer(200, space)
    })
}

/// The members that leave with a Space. A session in another open Space stays.
/// A working member refuses the archive.
async fn idle_members(
    g: &Gateway,
    member: Option<&str>,
    id: &str,
) -> Result<Vec<String>, ApiError> {
    let store = &g.services().store;
    let mut closed = sessions::archive_spaces(g, member).await?;
    closed.insert(id.to_owned());
    let mut members = Vec::new();
    for sid in store
        .space_members(member.unwrap_or("local").into(), id.into())
        .await?
    {
        if let Some(facts) = store.session_record(sid.clone()).await?
            && facts.session.owner_id.as_deref().unwrap_or("local") == member.unwrap_or("local")
            && facts
                .session
                .space_ids
                .iter()
                .all(|gid| closed.contains(gid))
        {
            members.push(sid);
        }
    }
    if let Some(member) = members.iter().find(|sid| g.services().events.working(sid)) {
        return Err(busy(member));
    }
    Ok(members)
}

fn delete<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let owner = req.member().unwrap_or("local");
        let raw = path_id(p, Param::Gid);
        let action = req.query_word(QueryKey::Sessions)?;
        let id = owned(g, owner, &raw).await?;
        let delete = match action {
            None | Some(SpaceSessionsAction::Detach) => false,
            Some(SpaceSessionsAction::Delete) if req.member().is_none() => true,
            Some(SpaceSessionsAction::Delete) => {
                return Err(invalid("a member can only detach sessions"));
            }
        };
        let store = &g.services().store;
        let (_fence, departing) = if delete {
            let mut roots = Vec::new();
            for sid in store.space_members(owner.into(), id.clone()).await? {
                if let Some(facts) = store.session_record(sid.clone()).await?
                    && !facts.is_member()
                    && facts.session.space_ids.len() == 1
                {
                    roots.push(sid);
                }
            }
            let tree = store.session_delete_scope(roots).await?;
            let departing = crate::agents::departing(g, &tree).await?;
            g.services().events.deleting(&tree).await;
            (Some(g.events().attach_delete_fence(&tree)), departing)
        } else {
            (None, Vec::new())
        };
        let removed = store
            .space_delete(owner.into(), id, delete)
            .await?
            .ok_or_else(|| not_found("space", &raw))?;
        g.services()
            .events
            .deleted(&removed.deleted_session_ids)
            .await;
        for id in &removed.deleted_session_ids {
            sessions::release_deleted(g, id.clone()).await;
        }
        crate::agents::departed(g, departing).await?;
        answer(200, removed)
    })
}

fn join<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(membership(g, req, p, true))
}

fn leave<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(membership(g, req, p, false))
}

/// Add a session to a Space or take it out. Both are safe to repeat.
async fn membership(
    g: &Gateway,
    req: &Request,
    p: Params<'_>,
    joins: bool,
) -> Result<Response, ApiError> {
    let member = req.member();
    let owner = member.unwrap_or("local");
    let raw = path_id(p, Param::Gid);
    let space = owned(g, owner, &raw).await?;
    let id = path_id(p, Param::Sid);
    let sid = if member.is_some() {
        // The member route guard already checked the UUID and owner.
        id.to_ascii_lowercase()
    } else {
        sessions::local_record(g, &id).await?.session.id
    };
    let store = &g.services().store;
    if store
        .space_membership(owner.into(), space, sid.clone(), joins)
        .await?
        .is_none()
    {
        owned(g, owner, &raw).await?;
        return Err(not_found("session", &id));
    }
    let updated = store
        .session_record(sid)
        .await?
        .filter(|s| s.session.owner_id.as_deref().unwrap_or("local") == owner)
        .ok_or_else(|| not_found("session", &id))?;
    answer(200, sessions::for_reader(g, &updated, member))
}
