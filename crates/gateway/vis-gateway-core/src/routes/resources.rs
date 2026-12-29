use super::common::{answer, not_found, path_id, valid_uuid};
use crate::{
    Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, WorkCall},
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/resources", processes),
    (Method::Get, "/v1/sessions/:sid/resources", list),
    (Method::Post, "/v1/sessions/:sid/resources/stop", stop),
];

fn processes<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move { Ok(g.services().shell.processes().await?.response(req)) })
}

fn work<'a>(g: &'a Gateway, p: Params<'a>, call: WorkCall) -> ApiFuture<'a, Response> {
    let id = path_id(p, Param::Sid);
    Box::pin(async move {
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        answer(
            200,
            g.services()
                .shell
                .work(id.to_ascii_lowercase(), call)
                .await?,
        )
    })
}
fn list<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    work(g, p, WorkCall::Resources)
}
fn stop<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    work(
        g,
        p,
        WorkCall::ResourceStop(
            req.query_raw(QueryKey::Rid)
                .unwrap_or_default()
                .into_owned(),
        ),
    )
}
