use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    store::{Archive, NewProject, Project, ProjectPatch, SessionFacts, StoreError},
};
use serde_json::{Value, json};
use std::collections::BTreeSet;

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/projects/actions/ensure", ensure),
    (Method::Get, "/v1/projects", list),
    (Method::Post, "/v1/projects", create),
    (Method::Patch, "/v1/projects/:pid", patch),
    (Method::Delete, "/v1/projects/:pid", delete),
    (Method::Patch, "/v1/projects/:pid/sessions", reorder),
    (Method::Get, "/v1/projects/:pid", get),
    (Method::Get, "/v1/projects/overview", overview_handler),
];

pub(super) async fn ensure_for(
    g: &Gateway,
    root: String,
    name: Option<String>,
    owner: Option<String>,
) -> Result<Project, ApiError> {
    let root = project_root(g, root).await?;
    let name = name.unwrap_or_else(|| {
        root.rsplit('/')
            .find(|s| !s.is_empty())
            .unwrap_or("/")
            .into()
    });
    Ok(g.services().store.project_ensure(owner, root, name).await?)
}

fn ensure<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        let root = text(&body["root"]).ok_or_else(|| invalid("root must be a non-blank string"))?;
        answer(
            200,
            ensure_for(g, root, text(&body["name"]), text(&body["owner_id"])).await?,
        )
    })
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let projects = g
            .services()
            .store
            .project_list(req.query_str("owner"), archived(req)?)
            .await?;
        let mut payload = json!({"projects": projects});
        if req.query_raw("include").as_deref() == Some("groups") {
            let ids = projects
                .iter()
                .map(|p| p.id.as_str())
                .collect::<BTreeSet<_>>();
            let groups = g
                .services()
                .store
                .group_list(None, Archive::Include)
                .await?;
            payload["session_groups"] = json!(
                groups
                    .into_iter()
                    .filter(|group| ids.contains(group.project_id.as_str()))
                    .collect::<Vec<_>>()
            );
        }
        Ok(Response::json(200, &payload))
    })
}

fn get<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "pid");
        if valid_uuid(&id)
            && let Some(project) = g
                .services()
                .store
                .project_get(id.to_ascii_lowercase())
                .await?
        {
            return answer(200, project);
        }
        Err(not_found("project", &id))
    })
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let b = req.body_json().await?;
        let name = text(&b["name"]).ok_or_else(|| invalid("name must be a non-blank string"))?;
        let workspace_root = match text(&b["root"]) {
            Some(root) => Some(project_root(g, root).await?),
            None => None,
        };
        let project = g
            .services()
            .store
            .project_create(NewProject {
                name,
                owner_id: text(&b["owner_id"]),
                color: b["color"].as_str().map(str::to_owned),
                workspace_root,
            })
            .await?;
        answer(201, project)
    })
}

async fn project_root(g: &Gateway, root: String) -> Result<String, ApiError> {
    let message = format!("Not a directory: {root}");
    g.services()
        .sessions
        .session_root(root)
        .await
        .map_err(|_| ApiError::new(400, "not-a-directory", message))
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "pid");
        if !valid_uuid(&raw) {
            return Err(not_found("project", &raw));
        }
        let id = raw.to_ascii_lowercase();
        let b = req.body_json().await?;
        let name = b
            .get("name")
            .map(|v| text(v).ok_or_else(|| invalid("name must be a non-blank string")))
            .transpose()?;
        let workspace_root = if let Some(value) = b.get("workspace_root") {
            let root =
                text(value).ok_or_else(|| invalid("workspace_root must be a non-blank string"))?;
            Some(project_root(g, root).await?)
        } else {
            None
        };
        let patch = ProjectPatch {
            name,
            color: b.get("color").map(|v| v.as_str().map(str::to_owned)),
            position: b["position"].as_i64(),
            archived: b.get("archived").map(truthy),
            workspace_root: workspace_root.clone(),
        };
        if patch == ProjectPatch::default() {
            return Err(invalid("no project fields to update"));
        }
        match g.services().store.project_patch(id, patch).await {
            Ok(Some(p)) => answer(200, p),
            Ok(None) => Err(not_found("project", &raw)),
            Err(StoreError::Conflict) if workspace_root.is_some() => Err(ApiError::new(
                409,
                "project-root-taken",
                format!(
                    "Another project already uses {}",
                    workspace_root.unwrap_or_default()
                ),
            )),
            Err(error) => Err(error.into()),
        }
    })
}

fn delete<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "pid");
        let recursive = req.query_raw("is_recursive").as_deref() == Some("true");
        if !valid_uuid(&id) {
            return if recursive {
                Err(not_found("project", &id))
            } else {
                Ok(Response::empty(204))
            };
        }
        let id = id.to_ascii_lowercase();
        let mut members = Vec::new();
        if recursive {
            let store = &g.services().store;
            members = store.project_members(id.clone()).await?;
            let tree = store.session_delete_scope(members.clone()).await?;
            let _fence = g.events().attach_delete_fence(&tree);
            for sid in &members {
                sessions::delete_tree(g, sid.clone()).await?;
            }
        }
        g.services().store.project_delete(id.clone()).await?;
        if recursive {
            let count = members.len();
            answer(
                200,
                json!({"project_id":id,"deleted_session_ids":members,"session_count":count}),
            )
        } else {
            Ok(Response::empty(204))
        }
    })
}

fn reorder<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "pid");
        if !valid_uuid(&id) {
            return Err(not_found("project", &id));
        }
        let id = id.to_ascii_lowercase();
        let b = req.body_json().await?;
        let order: Vec<_> = b["order"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .filter(|s| valid_uuid(s))
            .map(str::to_ascii_lowercase)
            .collect();
        if order.is_empty() {
            return Err(invalid("order must be a non-empty array of session ids"));
        }
        let count = g
            .services()
            .store
            .project_reorder(id.clone(), order)
            .await?;
        answer(200, json!({"project_id":id,"count":count}))
    })
}

pub(super) async fn overview(
    g: &Gateway,
    facts: &[SessionFacts],
    dirty: &BTreeSet<String>,
) -> Result<Value, ApiError> {
    let mut projects = g
        .services()
        .store
        .project_list(None, Archive::Exclude)
        .await?;
    let archived_groups: BTreeSet<_> = g
        .services()
        .store
        .group_list(None, Archive::Only)
        .await?
        .into_iter()
        .map(|group| group.id)
        .collect();
    let marks = g
        .services()
        .store
        .session_read_marks("local".into())
        .await?;
    let mut rows = Vec::new();
    let mut totals = [0_i64; 5];
    let mut unfiled = Vec::new();
    for s in facts.iter().filter(|s| {
        sessions::listed(g, s, dirty)
            && s.session.archived_at.is_none()
            && !s
                .session
                .group_id
                .as_ref()
                .is_some_and(|id| archived_groups.contains(id))
    }) {
        if s.session.project_id.is_none() {
            unfiled.push(s);
        }
    }
    // The local owner has one overview row for each project, and a row for loose work only if any exists.
    let project_count = projects.len();
    for p in projects
        .drain(..)
        .map(Some)
        .chain((!unfiled.is_empty()).then_some(None))
    {
        let mut counts = [0_i64; 5];
        let mut activity = 0;
        for s in facts.iter().filter(|s| {
            sessions::listed(g, s, dirty)
                && s.session.archived_at.is_none()
                && !s
                    .session
                    .group_id
                    .as_ref()
                    .is_some_and(|id| archived_groups.contains(id))
                && s.session.project_id.as_deref() == p.as_ref().map(|p| p.id.as_str())
        }) {
            counts[0] += 1;
            counts[1] += i64::from(g.services().events.working(&s.session.id));
            counts[2] += i64::from(g.services().events.awaiting(&s.session.id));
            counts[3] += i64::from(
                marks
                    .get(&s.session.id)
                    .is_some_and(|mark| *mark < s.answer_count),
            );
            counts[4] += i64::from(s.was_interrupted || s.was_failed);
            activity = activity.max(s.last_activity_ms);
        }
        for (sum, n) in totals.iter_mut().zip(counts) {
            *sum += n;
        }
        rows.push(json!({"project_id":p.as_ref().map(|p| &p.id),"name":p.as_ref().map_or("No project",|p| p.name.as_str()),
            "root":p.as_ref().and_then(|p| p.workspace_root.as_deref()).unwrap_or_default(), "session_count": counts[0],
            "live_count": counts[1], "awaiting_count": counts[2], "unread_count":counts[3], "stopped_count":counts[4], "last_activity_ms":activity}));
    }
    Ok(
        json!({"project_count": project_count, "session_count":totals[0], "live_count":totals[1],
        "awaiting_count":totals[2], "unread_count":totals[3], "stopped_count":totals[4],
        "server_time_ms":g.ports().clock.wall_ms(), "projects":rows}),
    )
}

fn overview_handler<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = g.services().store.session_list(Default::default()).await?;
        let payload = overview(g, &facts, &sessions::ids(req, "dirty")).await?;
        Ok(validated(
            req,
            &payload,
            &json!([
                payload["project_count"],
                payload["session_count"],
                payload["live_count"],
                payload["awaiting_count"],
                payload["unread_count"],
                payload["stopped_count"],
                payload["projects"]
            ]),
        ))
    })
}
