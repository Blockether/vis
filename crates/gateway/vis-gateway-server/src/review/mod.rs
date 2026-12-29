//! Session Review is temporarily unavailable.

use serde_json::Value;
use vis_contract::sessions::ReviewSnapshot;
use vis_gateway_core::{
    ApiError, Gateway,
    services::{ApiFuture, ReviewHost},
    store::SessionFacts,
};

mod git;
pub(crate) use git::file_badges;

pub(crate) struct Review;

impl ReviewHost for Review {
    fn review<'a>(
        &'a self,
        _: &'a Gateway,
        _: SessionFacts,
        _: Value,
    ) -> ApiFuture<'a, ReviewSnapshot> {
        Box::pin(async {
            let message = "do poprawki";
            Err(ApiError::new(503, "review-unavailable", message).public(message))
        })
    }
}
