//! Only an explicit global opt-in lets project tools install dependencies.
//! The tools themselves (ruff, pytest, coverage) install without it; see `provision`.
use vis_extension::{CallContext, Error};

pub async fn can_sync(cx: &CallContext) -> Result<bool, Error> {
    cx.setting_or("sync_dependencies", false).await
}
