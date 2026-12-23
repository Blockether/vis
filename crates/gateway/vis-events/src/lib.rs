//! Session and fleet event streams. The host supplies time and journal I/O.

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

mod attach;
mod attach_limits;
mod attach_read;
mod event;
mod fleet;
mod hub;
pub mod journal;
#[cfg(feature = "native")]
pub mod native;
mod outbound;
mod replay;
mod request;
mod stream;

pub use attach::*;
pub use attach_read::{AttachRead, AttachReadFuture, AttachReadPermit, AttachReader};
pub use event::*;
pub use fleet::*;
pub use hub::*;
pub use replay::{Limits, Page};
pub use request::*;
pub use stream::*;
