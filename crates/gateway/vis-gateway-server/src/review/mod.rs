//! Review and path ownership are unavailable until they have a new data source.

use serde_json::Value;
use vis_gateway_core::{
    ApiError, Gateway,
    services::{ApiFuture, ReviewHost},
    store::SessionFacts,
};

mod git;
pub(crate) use git::file_badges;

pub(crate) struct Review;

fn unavailable() -> ApiFuture<'static, Value> {
    Box::pin(async {
        let message = "do poprawki";
        Err(ApiError::new(503, "review-unavailable", message).public(message))
    })
}

impl ReviewHost for Review {
    fn review<'a>(&'a self, _: &'a Gateway, _: SessionFacts, _: Value) -> ApiFuture<'a, Value> {
        unavailable()
    }

    fn owners<'a>(
        &'a self,
        _: String,
        _: Vec<(String, String)>,
        _: Option<Vec<String>>,
        _: Option<String>,
    ) -> ApiFuture<'a, Value> {
        unavailable()
    }
}
