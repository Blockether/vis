use crate::{
    Gateway, Method, Params, QueryKey, Request, Response,
    services::{ApiFuture, Probe},
};
use vis_contract::routing::RouterProbe;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/router", router),
    (Method::Patch, "/v1/router", super::providers::select),
];

fn router<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let probe = match req.query_word(QueryKey::Probe)? {
            Some(RouterProbe::Changed) => Probe::Changed,
            Some(RouterProbe::All) => Probe::All,
            None => Probe::Recent,
        };
        let routing = &g.services().routing;
        let fleet = match req
            .query_str(QueryKey::ContextSessionId)
            .filter(|id| !id.is_empty())
        {
            Some(session) => routing.snapshot_scoped(probe, &session).await?,
            None => routing.snapshot(probe).await?,
        };
        Ok(Response::json(200, &fleet))
    })
}
