//! Turn logic of the gateway.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod cache;
pub mod context;
pub mod council;
pub mod dispatch;
pub mod driver;
pub mod fold;
pub mod goal;
pub mod image_tokens;
pub mod limits;
pub mod media;
pub mod prompt;
mod prompt_text;
pub mod provider_failure;
pub mod queue;
pub mod reducer;
pub mod request_health;
mod stdout;
pub mod step_view;
pub mod title;
pub mod transcript;
