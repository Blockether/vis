use super::{common::*, projects, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    store::{Archive, GroupPatch, SessionPatch, StoreError},
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/session-groups", list),
    (Method::Post, "/v1/session-groups", create),
    (Method::Patch, "/v1/session-groups/:gid", patch),
    (Method::Delete, "/v1/session-groups/:gid", delete),
    (Method::Put, "/v1/sessions/:sid/group", assign),
];

const COLORS: &[&str] = &[
    "slate", "blue", "green", "amber", "red", "violet", "cyan", "pink",
];

fn color(value: &Value) -> Result<String, ApiError> {
    value
        .as_str()
        .filter(|s| COLORS.contains(s))
        .map(str::to_owned)
        .ok_or_else(|| {
            invalid("color must be one of the closed group palette tokens")
                .extra("colors", json!(COLORS))
        })
}

pub(super) async fn page(
    g: &Gateway,
    project: Option<String>,
    archive: Archive,
    limit: Option<i64>,
    offset: Option<i64>,
) -> Result<Value, ApiError> {
    let rows = if project.is_some() {
        g.services()
            .store
            .group_list(project.clone(), archive)
            .await?
    } else {
        Vec::new()
    };
    let total = rows.len();
    let session_total: i64 = rows.iter().map(|row| row.session_count).sum();
    let offset = offset.unwrap_or(0).max(0) as usize;
    let limit = if project.is_some() {
        limit.map(|n| n.max(0))
    } else {
        limit
    };
    let rows: Vec<_> = rows
        .into_iter()
        .skip(offset)
        .take(limit.map_or(usize::MAX, |n| n.max(0) as usize))
        .collect();
    Ok(
        json!({"project_id":project,"groups":rows,"total":total,"session_total":session_total,"limit":limit,"offset":offset,"has_more":offset.saturating_add(rows.len()) < total}),
    )
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let archive = archived(req)?;
        let asked = req.query_str("project");
        let root = req.query_str("root");
        if asked.is_none() && root.is_none() {
            return Err(invalid("project or root is required"));
        }
        let pid = if let Some(id) = asked.filter(|s| valid_uuid(s)) {
            Some(id.to_ascii_lowercase())
        } else if let Some(root) = root {
            let root = g.services().sessions.canonical_root(root).await?;
            g.services()
                .store
                .project_by_root(req.query_str("owner"), root)
                .await?
                .map(|p| p.id)
        } else {
            None
        };
        let payload = page(
            g,
            pid,
            archive,
            req.query_str("limit").and_then(|s| s.parse().ok()),
            req.query_str("offset").and_then(|s| s.parse().ok()),
        )
        .await?;
        let parts = json!([
            payload["project_id"],
            payload["groups"],
            payload["total"],
            payload["session_total"],
            payload["limit"],
            payload["offset"],
            payload["has_more"]
        ]);
        Ok(validated(req, &payload, &parts))
    })
}

fn conflict() -> ApiError {
    ApiError::new(
        409,
        "group-exists",
        "a group with that name already exists in this project",
    )
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let b = req.body_json().await?;
        let project = if let Some(id) = text(&b["project_id"]) {
            if valid_uuid(&id) {
                g.services()
                    .store
                    .project_get(id.to_ascii_lowercase())
                    .await?
            } else {
                None
            }
        } else if let Some(root) = text(&b["root"]) {
            Some(projects::ensure_for(g, root, None, text(&b["owner_id"])).await?)
        } else {
            None
        };
        let name = text(&b["name"]).ok_or_else(|| invalid("name must be a non-blank string"))?;
        let color = (!b["color"].is_null())
            .then(|| color(&b["color"]))
            .transpose()?;
        let pid = project
            .ok_or_else(|| invalid("project_id or root must name a project"))?
            .id;
        let group = g
            .services()
            .store
            .group_create(pid, name.clone(), color)
            .await
            .map_err(|e| match e {
                StoreError::Conflict => conflict().extra("name", name),
                _ => e.into(),
            })?;
        answer(201, group)
    })
}

async fn existing(g: &Gateway, id: &str) -> Result<String, ApiError> {
    let normalized = id.to_ascii_lowercase();
    if valid_uuid(id)
        && g.services()
            .store
            .group_get(normalized.clone())
            .await?
            .is_some()
    {
        Ok(normalized)
    } else {
        Err(not_found("group", id))
    }
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "gid");
        let b = req.body_json().await?;
        let id = existing(g, &raw).await?;
        let name = b
            .get("name")
            .map(|v| text(v).ok_or_else(|| invalid("name must be a non-blank string")))
            .transpose()?;
        let color = b.get("color").map(color).transpose()?;
        let archived = b.get("archived").map(truthy);
        if name.is_none() && color.is_none() && archived.is_none() {
            return Err(invalid("no group fields to update"));
        }
        let members = if archived == Some(true) {
            idle_members(g, &id).await?
        } else {
            Vec::new()
        };
        let group = g
            .services()
            .store
            .group_patch(
                id,
                GroupPatch {
                    name,
                    color,
                    archived,
                },
            )
            .await
            .map_err(|e| match e {
                StoreError::Conflict => conflict(),
                _ => e.into(),
            })?
            .ok_or_else(|| not_found("group", &raw))?;
        for sid in members {
            sessions::release_held(g, sid).await;
        }
        answer(200, group)
    })
}

/// The members of a group to archive. A working member refuses the archive.
async fn idle_members(g: &Gateway, id: &str) -> Result<Vec<String>, ApiError> {
    let members = g.services().store.group_members(id.to_owned()).await?;
    if let Some(member) = members.iter().find(|sid| g.services().events.working(sid)) {
        return Err(busy(member));
    }
    Ok(members)
}

fn delete<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = existing(g, &path_id(p, "gid")).await?;
        let delete = match req.query_str("sessions").as_deref() {
            None | Some("detach") => false,
            Some("delete") => true,
            _ => return Err(invalid("sessions must be detach or delete")),
        };
        let store = &g.services().store;
        let (_fence, departing) = if delete {
            let roots = store.group_members(id.clone()).await?;
            let tree = store.session_delete_scope(roots).await?;
            let departing = crate::agents::departing(g, &tree).await?;
            (Some(g.events().attach_delete_fence(&tree)), departing)
        } else {
            (None, Vec::new())
        };
        let removed = store.group_delete(id, delete).await?;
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

fn assign<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let b = req.body_json().await?;
        let s = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        let raw = &b["group_id"];
        let msg = "group_id must be a session group id or null";
        if !(raw.is_null() || raw.is_string()) {
            return Err(invalid(msg));
        }
        let group = if let Some(id) = text(raw) {
            if !valid_uuid(&id) {
                return Err(invalid(msg));
            }
            Some(existing(g, &id).await?)
        } else {
            None
        };
        let updated = g
            .services()
            .store
            .session_patch(s.session.id, SessionPatch::Group(group))
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        Ok(Response::json(200, &sessions::soul(g, &updated)))
    })
}
