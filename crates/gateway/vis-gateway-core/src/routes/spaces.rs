use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::ApiFuture,
    store::{ArchiveFilter, Space, SpaceColor, SpacePatch},
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_contract::foreign;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/spaces", list),
    (Method::Post, "/v1/spaces", create),
    (Method::Patch, "/v1/spaces/:gid", patch),
    (Method::Delete, "/v1/spaces/:gid", delete),
    (Method::Put, "/v1/sessions/:sid/spaces/:gid", join),
    (Method::Delete, "/v1/sessions/:sid/spaces/:gid", leave),
];

fn color(value: &Value) -> Result<SpaceColor, ApiError> {
    value
        .as_str()
        .and_then(SpaceColor::from_wire)
        .ok_or_else(|| {
            invalid("color must be one of the closed Space palette tokens")
                .extra("colors", SpaceColor::ALL)
        })
}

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

pub(super) async fn page(
    g: &Gateway,
    owner: Option<String>,
    archive: ArchiveFilter,
    limit: Option<i64>,
    offset: Option<i64>,
) -> Result<Page, ApiError> {
    let rows = g.services().store.space_list(owner, archive).await?;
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
            req.query_owned(QueryKey::Owner),
            archived(req)?,
            req.query_str(QueryKey::Limit).and_then(|s| s.parse().ok()),
            req.query_str(QueryKey::Offset).and_then(|s| s.parse().ok()),
        )
        .await?;
        validated(req, &payload)
    })
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct NewSpace {
    name: Sent<String>,
    color: Value,
    owner_id: Sent<String>,
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: NewSpace = fields(req.body_json().await?);
        let filled = |text: Sent<String>| text.into_value().filter(|text| !text.trim().is_empty());
        let name = filled(body.name).ok_or_else(|| invalid("name must be a non-blank string"))?;
        let color = (!body.color.is_null())
            .then(|| color(&body.color))
            .transpose()?;
        let space = g
            .services()
            .store
            .space_create(filled(body.owner_id), name, color)
            .await?;
        answer(201, space)
    })
}

pub(super) async fn existing(g: &Gateway, id: &str) -> Result<String, ApiError> {
    let normalized = id.to_ascii_lowercase();
    if valid_uuid(id)
        && g.services()
            .store
            .space_get(normalized.clone())
            .await?
            .is_some()
    {
        Ok(normalized)
    } else {
        Err(not_found("space", id))
    }
}

/// The fields of a Space to change. A key that is there counts, also when it is null.
#[derive(Default, Deserialize)]
#[serde(default)]
struct SpaceEdit {
    name: Sent<String>,
    #[serde(deserialize_with = "foreign::given")]
    color: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    archived: Option<Value>,
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Gid);
        let edit: SpaceEdit = fields(req.body_json().await?);
        let id = existing(g, &raw).await?;
        let name = match edit.name {
            Sent::Absent => None,
            Sent::Value(name) if !name.trim().is_empty() => Some(name),
            Sent::Value(_) | Sent::Null | Sent::Wrong => {
                return Err(invalid("name must be a non-blank string"));
            }
        };
        let color = edit.color.as_ref().map(color).transpose()?;
        let archived = edit.archived.as_ref().map(truthy);
        if name.is_none() && color.is_none() && archived.is_none() {
            return Err(invalid("no Space fields to update"));
        }
        let members = if archived == Some(true) {
            idle_members(g, &id).await?
        } else {
            Vec::new()
        };
        let space = g
            .services()
            .store
            .space_patch(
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
async fn idle_members(g: &Gateway, id: &str) -> Result<Vec<String>, ApiError> {
    let store = &g.services().store;
    let mut closed = sessions::archive_spaces(g, None).await?;
    closed.insert(id.to_owned());
    let mut members = Vec::new();
    for sid in store.space_members(id.to_owned()).await? {
        if let Some(facts) = store.session_record(sid.clone()).await?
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
        let id = existing(g, &path_id(p, Param::Gid)).await?;
        let delete = match req.query_str(QueryKey::Sessions).as_deref() {
            None | Some("detach") => false,
            Some("delete") => true,
            _ => return Err(invalid("sessions must be detach or delete")),
        };
        let store = &g.services().store;
        let (_fence, departing) = if delete {
            let mut roots = Vec::new();
            for sid in store.space_members(id.clone()).await? {
                if let Some(facts) = store.session_record(sid.clone()).await?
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
        let removed = store.space_delete(id, delete).await?;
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

fn join<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(member(g, p, true))
}

fn leave<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(member(g, p, false))
}

/// Add a session to a Space or take it out. Both are safe to repeat.
async fn member(g: &Gateway, p: Params<'_>, joins: bool) -> Result<Response, ApiError> {
    let gid = p.get(Param::Gid).unwrap_or_default().to_owned();
    let id = path_id(p, Param::Sid);
    let s = sessions::record(g, &id)
        .await?
        .ok_or_else(|| not_found("session", &id))?;
    let space = existing(g, &gid).await?;
    let store = &g.services().store;
    if joins {
        store.space_add_session(space, s.session.id).await?;
    } else {
        store.space_remove_session(space, s.session.id).await?;
    }
    let updated = sessions::record(g, &id)
        .await?
        .ok_or_else(|| not_found("session", &id))?;
    answer(200, sessions::soul(g, &updated))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_null_in_a_space_edit_is_not_a_missing_key() {
        let edit: SpaceEdit = fields(json!({"name": null, "color": null, "archived": null}));
        assert!(matches!(edit.name, Sent::Null));
        assert_eq!(edit.color, Some(Value::Null));
        assert_eq!(edit.archived, Some(Value::Null));
        for other in [json!({"title": "x"}), json!([]), Value::Null] {
            let edit: SpaceEdit = fields(other);
            assert!(edit.name.is_absent() && edit.color.is_none() && edit.archived.is_none());
        }
    }
}
