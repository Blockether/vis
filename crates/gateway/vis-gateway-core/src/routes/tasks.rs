use super::{
    common::{answer, not_found, path_id},
    sessions,
};
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, WorkCall},
};
use vis_contract::task::TaskList;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions/:sid/tasks", list),
    (Method::Get, "/v1/sessions/:sid/tasks/:task-id", read),
    (Method::Get, "/v1/sessions/:sid/tasks/:task-id/log", logs),
    (
        Method::Post,
        "/v1/sessions/:sid/tasks/:task-id/cancel",
        cancel,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/tasks/:task-id/acknowledge",
        acknowledge,
    ),
];

fn work<'a>(g: &'a Gateway, p: Params<'a>, call: WorkCall) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = session(g, p).await?;
        if let WorkCall::Task { id, include_record } = &call
            && let Some(task) = crate::agents::task_status(g, &session, id, *include_record).await?
        {
            return answer(200, task);
        }
        answer(200, g.services().shell.work(session, call).await?)
    })
}

/// The full ID of the session that the path names.
async fn session(g: &Gateway, p: Params<'_>) -> Result<String, ApiError> {
    let id = path_id(p, Param::Sid);
    let facts = sessions::lookup(g, &id).await?;
    Ok(facts.ok_or_else(|| not_found("session", &id))?.session.id)
}

fn list<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let session = session(g, p).await?;
        let tasks = g.services().shell.tasks(&session);
        answer(200, TaskList { tasks })
    })
}
fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let include_record = match req.query_flag(QueryKey::IncludeRecord) {
        Ok(flag) => flag == Some(true),
        Err(error) => return Box::pin(async { Err(error) }),
    };
    let id = path_id(p, Param::TaskId);
    work(g, p, WorkCall::Task { id, include_record })
}
fn logs<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p, Param::TaskId);
    work(g, p, WorkCall::TaskLog(id))
}
fn cancel<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p, Param::TaskId);
    work(g, p, WorkCall::TaskCancel(id))
}
fn acknowledge<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p, Param::TaskId);
    work(g, p, WorkCall::TaskAcknowledge(id))
}
