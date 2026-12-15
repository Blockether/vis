//! Global App routes share the View registry and the producer contract.

use super::{events, views as v};
use crate::{Handler, Method};

pub(super) const ROUTES: &[(Method, &str, Handler)] = &[
    (Method::Get, "/v1/apps", v::list),
    (Method::Post, "/v1/apps", v::app_door),
    (Method::Delete, "/v1/apps/:view-id", v::close),
    (Method::Get, "/v1/apps/:view-id", v::read),
    (Method::Patch, "/v1/apps/:view-id", v::patch),
    (Method::Post, "/v1/apps/:view-id/actions", v::action),
    (Method::Post, "/v1/apps/:view-id/archive", v::archive),
    (Method::Post, "/v1/apps/:view-id/close", v::end),
    (Method::Get, "/v1/apps/:view-id/events", events::view),
    (Method::Post, "/v1/apps/:view-id/reply", v::reply),
    (Method::Get, "/v1/apps/:view-id/state", v::state),
    (Method::Post, "/v1/apps/:view-id/submission", v::submission),
    (Method::Post, "/v1/apps/:view-id/validated", v::validated),
    (Method::Post, "/v1/apps/:view-id/watch", v::watch),
    (
        Method::Delete,
        "/v1/apps/:view-id/watch/:watch-id",
        v::unwatch,
    ),
    (
        Method::Get,
        "/v1/apps/:view-id/watch/:watch-id",
        v::watch_result,
    ),
    (Method::Post, "/v1/sessions/:sid/apps", v::app_door),
];
