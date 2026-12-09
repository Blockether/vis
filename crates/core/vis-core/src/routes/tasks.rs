use super::{
    common::{answer, invalid, not_found, path_id},
    sessions,
};
use crate::{
    Gateway, Method, Params, Request, Response,
    services::{ApiFuture, WorkCall},
};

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
        let id = path_id(p, "sid");
        let session = sessions::lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        if let WorkCall::Task { id, include_record } = &call
            && let Some(task) =
                crate::agents::task_status(g, &session.session.id, id, *include_record).await?
        {
            return answer(200, task);
        }
        let mut reply = g.services().shell.work(session.session.id, call).await?;
        if let Some(task) = reply.get_mut("task") {
            canonicalize_task(task);
        }
        if let Some(tasks) = reply
            .get_mut("tasks")
            .and_then(serde_json::Value::as_array_mut)
        {
            tasks.iter_mut().for_each(canonicalize_task);
        }
        answer(200, reply)
    })
}

fn canonicalize_task(task: &mut serde_json::Value) {
    if task["kind"] == "bash" {
        task["kind"] = serde_json::json!("shell");
    }
}

fn list<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    work(g, p, WorkCall::Tasks)
}
fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let include_record = match req.query_str("include_record").as_deref() {
        None | Some("false") => false,
        Some("true") => true,
        _ => return Box::pin(async { Err(invalid("include_record must be true or false")) }),
    };
    let id = path_id(p.clone(), "task-id");
    work(g, p, WorkCall::Task { id, include_record })
}
fn logs<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p.clone(), "task-id");
    work(g, p, WorkCall::TaskLog(id))
}
fn cancel<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p.clone(), "task-id");
    work(g, p, WorkCall::TaskCancel(id))
}
fn acknowledge<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let id = path_id(p.clone(), "task-id");
    work(g, p, WorkCall::TaskAcknowledge(id))
}
