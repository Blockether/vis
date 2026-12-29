//! Interactive, read-only Git comparisons. Nothing runs on the tool or turn path.

use serde::Deserialize;
use serde_json::Value;
use std::path::Path;
use vis_contract::sessions::{ReviewAction, ReviewScope, ReviewSnapshot};
use vis_gateway_core::{
    ApiError, Gateway,
    services::{ApiFuture, ReviewHost},
    store::SessionFacts,
};

mod git;
pub(crate) use git::file_badges;

pub(crate) struct Review;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    #[serde(rename = "action")]
    _action: ReviewAction,
    scope: Option<ReviewScope>,
    #[serde(default)]
    full: bool,
}

fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message).public(message)
}

impl ReviewHost for Review {
    fn review<'a>(
        &'a self,
        _: &'a Gateway,
        session: SessionFacts,
        input: Value,
    ) -> ApiFuture<'a, ReviewSnapshot> {
        Box::pin(async move {
            let request: Request =
                serde_json::from_value(input).map_err(|_| invalid("Invalid Git comparison."))?;
            let root = session
                .root
                .filter(|root| Path::new(root).is_absolute())
                .ok_or_else(|| invalid("Select a project folder to review changes."))?;
            tokio::task::spawn_blocking(move || {
                let root = Path::new(&root)
                    .canonicalize()
                    .map_err(|_| invalid("Cannot open the project folder."))?;
                #[cfg(feature = "identity-bootstrap")]
                if crate::host::runtime::member::owns(&root) {
                    return Err(invalid("Review is unavailable in this project."));
                }
                git::snapshot(
                    &root,
                    request.scope.unwrap_or(ReviewScope::Head),
                    request.full,
                )
                .map_err(comparison_error)
            })
            .await
            .map_err(|error| ApiError::new(500, "review-failed", error.to_string()))?
        })
    }
}

fn comparison_error(reason: String) -> ApiError {
    let message = match reason.as_str() {
        git::TOO_LARGE | "Git output exceeds 8 MiB" => git::TOO_LARGE,
        git::CONFLICT => git::CONFLICT,
        "Unsupported Git configuration." => "Unsupported Git configuration.",
        _ => "Could not read Git changes. Try refreshing Review.",
    };
    ApiError::new(422, "review-failed", reason).public(message)
}
