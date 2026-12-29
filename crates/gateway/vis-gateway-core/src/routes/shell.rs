use super::common::{answer, invalid, path_id};
use crate::{
    Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, ShellCall},
};

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/sessions/:sid/shell", start),
    (Method::Get, "/v1/sessions/:sid/shell", list),
    (Method::Get, "/v1/sessions/:sid/shell/:shell-id", read),
    (
        Method::Get,
        "/v1/sessions/:sid/shell/:shell-id/output",
        output,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/shell/:shell-id/input",
        input,
    ),
    (Method::Post, "/v1/sessions/:sid/shell/:shell-id/stop", stop),
];

async fn call(
    g: &Gateway,
    req: &Request,
    p: Params<'_>,
    call: ShellCall,
) -> Result<Response, crate::ApiError> {
    let id = path_id(p, Param::Sid);
    if !g.has_named_lease(req) {
        let message = "A live named SDK client lease is required";
        return Err(crate::ApiError::new(403, "permission-denied", message).public(message));
    }
    if super::sessions::lookup(g, &id).await?.is_none() {
        return Err(
            crate::ApiError::new(404, "session-not-found", "No such session.")
                .public("No such session."),
        );
    }
    answer(200, g.services().shell.shell(req, id, call).await?)
}
fn id(p: Params<'_>) -> String {
    path_id(p, Param::ShellId)
}

fn start<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let start = ShellCall::start(req.body_json().await?)?;
        call(g, req, p, start).await
    })
}
fn list<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(call(g, req, p, ShellCall::List))
}
fn read<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    let read = ShellCall::read(id(p), req.query_raw(QueryKey::WaitMs).as_deref());
    Box::pin(call(g, req, p, read))
}
fn output<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let output = ShellCall::output(id(p), |name| req.query_raw(name))?;
        call(g, req, p, output).await
    })
}
fn input<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let input = ShellCall::input(id(p), &req.body_json().await?)
            .ok_or_else(|| invalid("Check the SDK request arguments."))?;
        call(g, req, p, input).await
    })
}
fn stop<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let stop = ShellCall::stop(id(p), &req.body_json().await?)?;
        call(g, req, p, stop).await
    })
}
