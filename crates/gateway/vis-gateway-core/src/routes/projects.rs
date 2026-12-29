use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::ApiFuture,
    store::{ArchiveFilter, NewProject, Project, ProjectPatch, SessionFacts, Space, StoreError},
    views::{Sent, fields},
};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;
use vis_contract::projects::{
    ProjectDeleted, ProjectOverview, ProjectSessionsMoved, ProjectSummary,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/projects/actions/ensure", ensure),
    (Method::Get, "/v1/projects", list),
    (Method::Post, "/v1/projects", create),
    (Method::Patch, "/v1/projects/:pid", patch),
    (Method::Delete, "/v1/projects/:pid", delete),
    (Method::Patch, "/v1/projects/:pid/sessions", reorder),
    (Method::Get, "/v1/projects/overview", overview_handler),
];

/// A project as a client sent it: to find, to create or to change.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ProjectBody {
    name: Sent<String>,
    root: Sent<String>,
    owner_id: Sent<String>,
    color: Sent<String>,
    position: Sent<i64>,
    archived: Sent<bool>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OrderBody {
    order: Sent<Vec<Sent<String>>>,
}

#[derive(Serialize)]
struct ProjectList {
    projects: Vec<Project>,
    #[serde(skip_serializing_if = "Option::is_none")]
    spaces: Option<Vec<Space>>,
}

fn filled(text: Sent<String>) -> Option<String> {
    text.into_value().filter(|text| !text.trim().is_empty())
}

/// A field that a change can leave out, but not send blank.
fn changed(text: Sent<String>, message: &'static str) -> Result<Option<String>, ApiError> {
    if text.is_absent() {
        return Ok(None);
    }
    filled(text).ok_or_else(|| invalid(message)).map(Some)
}

async fn ensure_for(
    g: &Gateway,
    req: &Request,
    root: String,
    name: Option<String>,
    owner: Option<String>,
) -> Result<Project, ApiError> {
    let root = project_root(g, req, root).await?;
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
        let body: ProjectBody = fields(req.body_json().await?);
        let root = filled(body.root).ok_or_else(|| invalid("root must be a non-blank string"))?;
        answer(
            200,
            ensure_for(g, req, root, filled(body.name), filled(body.owner_id)).await?,
        )
    })
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        // A member never names another owner.
        let member = req.member();
        let owner = member
            .map(str::to_owned)
            .or_else(|| req.query_owned(QueryKey::Owner));
        let mut projects = g
            .services()
            .store
            .project_list(owner.clone(), archived(req)?)
            .await?;
        // The owner filter selects rows, not permission to see their folders.
        let viewer = member.unwrap_or("local");
        for project in &mut projects {
            if project.owner_id != viewer {
                project.root = None;
            }
        }
        let spaces = if req.query_raw(QueryKey::Include).as_deref() == Some("spaces") {
            let store = &g.services().store;
            Some(store.space_list(owner, ArchiveFilter::Include).await?)
        } else {
            None
        };
        answer(200, ProjectList { projects, spaces })
    })
}

fn create<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body: ProjectBody = fields(req.body_json().await?);
        let name = filled(body.name).ok_or_else(|| invalid("name must be a non-blank string"))?;
        let root = match filled(body.root) {
            Some(root) => Some(project_root(g, req, root).await?),
            None => None,
        };
        let project = g
            .services()
            .store
            .project_create(NewProject {
                name,
                owner_id: filled(body.owner_id),
                color: body.color.into_value(),
                root,
            })
            .await?;
        answer(201, project)
    })
}

async fn project_root(g: &Gateway, req: &Request, root: String) -> Result<String, ApiError> {
    // The host trims the path before opening it. Check that same path.
    req.check_host_folder(Some(root.trim())).await?;
    let message = format!("Not a directory: {root}");
    g.services()
        .sessions
        .session_root(root)
        .await
        .map_err(|_| ApiError::new(400, "not-a-directory", message))
}

fn patch<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Pid);
        if !valid_uuid(&raw) {
            return Err(not_found("project", &raw));
        }
        let id = raw.to_ascii_lowercase();
        let body: ProjectBody = fields(req.body_json().await?);
        let name = changed(body.name, "name must be a non-blank string")?;
        let root = match changed(body.root, "root must be a non-blank string")? {
            Some(root) => Some(project_root(g, req, root).await?),
            None => None,
        };
        let patch = ProjectPatch {
            name,
            color: (!body.color.is_absent()).then(|| body.color.into_value()),
            position: body.position.into_value(),
            archived: match body.archived {
                Sent::Absent => None,
                Sent::Null => Some(false),
                Sent::Value(archived) => Some(archived),
                Sent::Wrong => Some(true),
            },
            root: root.clone(),
        };
        if patch == ProjectPatch::default() {
            return Err(invalid("no project fields to update"));
        }
        match g.services().store.project_patch(id, patch).await {
            Ok(Some(p)) => answer(200, p),
            Ok(None) => Err(not_found("project", &raw)),
            Err(StoreError::Conflict) if root.is_some() => Err(ApiError::new(
                409,
                "project-root-taken",
                format!("Another project already uses {}", root.unwrap_or_default()),
            )),
            Err(error) => Err(error.into()),
        }
    })
}

fn delete<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Pid);
        let recursive = req.query_raw(QueryKey::IsRecursive).as_deref() == Some("true");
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
            let departing = crate::agents::departing(g, &tree).await?;
            let _fence = g.events().attach_delete_fence(&tree);
            for sid in &members {
                sessions::remove_tree(g, sid.clone()).await?;
            }
            crate::agents::departed(g, departing).await?;
        }
        g.services().store.project_delete(id.clone()).await?;
        if recursive {
            let deleted = ProjectDeleted {
                project_id: id,
                session_count: members.len() as u64,
                deleted_session_ids: members.into_iter().map(Into::into).collect(),
            };
            answer(200, deleted)
        } else {
            Ok(Response::empty(204))
        }
    })
}

fn reorder<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Pid);
        if !valid_uuid(&id) {
            return Err(not_found("project", &id));
        }
        let id = id.to_ascii_lowercase();
        let body: OrderBody = fields(req.body_json().await?);
        let ids = body.order.into_value().unwrap_or_default().into_iter();
        let order: Vec<_> = ids
            .filter_map(Sent::into_value)
            .filter(|id| valid_uuid(id))
            .map(|id| id.to_ascii_lowercase())
            .collect();
        if order.is_empty() {
            return Err(invalid("order must be a non-empty array of session ids"));
        }
        let count = g
            .services()
            .store
            .project_reorder(id.clone(), order)
            .await?;
        let moved = ProjectSessionsMoved {
            project_id: id,
            count: count as u64,
        };
        answer(200, moved)
    })
}

pub(super) async fn overview(
    g: &Gateway,
    owner: Option<&str>,
    facts: &[SessionFacts],
    dirty: &BTreeSet<String>,
) -> Result<ProjectOverview, ApiError> {
    let mut projects = g
        .services()
        .store
        .project_list(owner.map(str::to_owned), ArchiveFilter::Exclude)
        .await?;
    let archived_spaces = sessions::archive_spaces(g, owner).await?;
    let marks = g
        .services()
        .store
        .session_read_marks(owner.unwrap_or("local").into())
        .await?;
    let mut rows = Vec::new();
    let mut totals = [0_i64; 5];
    let mut unfiled = Vec::new();
    for s in facts
        .iter()
        .filter(|s| sessions::listed(g, s, dirty) && !sessions::is_archived(s, &archived_spaces))
    {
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
                && !sessions::is_archived(s, &archived_spaces)
                && s.session.project_id.as_deref() == p.as_ref().map(|p| p.id.as_str())
        }) {
            counts[0] += 1;
            let live = g.services().events.working(&s.session.id);
            counts[1] += i64::from(live);
            counts[2] += i64::from(g.services().events.awaiting(&s.session.id));
            // STOPPED is part of NEW: a stopped session that was read since counts in neither.
            let unread = sessions::unread_answers(s, &marks, live) > 0;
            counts[3] += i64::from(unread);
            counts[4] += i64::from(unread && (s.was_interrupted || s.was_failed));
            activity = activity.max(s.last_activity_ms);
        }
        for (sum, n) in totals.iter_mut().zip(counts) {
            *sum += n;
        }
        let (project_id, name, root) = match p {
            Some(p) => (Some(p.id), p.name, p.root.unwrap_or_default()),
            None => (None, "No project".into(), String::new()),
        };
        let [
            session_count,
            live_count,
            awaiting_count,
            unread_count,
            stopped_count,
        ] = counts;
        rows.push(ProjectSummary {
            project_id,
            name,
            root,
            session_count,
            live_count,
            awaiting_count,
            unread_count,
            stopped_count,
            last_activity_ms: activity,
        });
    }
    let [
        session_count,
        live_count,
        awaiting_count,
        unread_count,
        stopped_count,
    ] = totals;
    Ok(ProjectOverview {
        project_count: i64::try_from(project_count).unwrap_or(i64::MAX),
        session_count,
        live_count,
        awaiting_count,
        unread_count,
        stopped_count,
        server_time_ms: i64::try_from(g.ports().clock.wall_ms()).unwrap_or(i64::MAX),
        projects: rows,
    })
}

fn overview_handler<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let facts = g.services().store.session_list(Default::default()).await?;
        let mut payload = overview(g, None, &facts, &sessions::ids(req, QueryKey::Dirty)).await?;
        // The clock alone gives no new answer.
        let now = std::mem::take(&mut payload.server_time_ms);
        let tag = tag_of(&payload)?;
        payload.server_time_ms = now;
        Ok(tagged(req, tag, || Response::json(200, &payload)))
    })
}
