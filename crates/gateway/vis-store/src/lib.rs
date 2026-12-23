//! The storage port of the gateway.
//!
//! The gateway reaches durable state only through [`Store`]. A backend, such as
//! `vis-store-sqlite`, implements each focused trait.
//! The host calls a store on one store thread, so a method is synchronous.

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

/// Session count limit for context views and their revision tokens.
pub const CONTEXT_CACHE_SESSIONS: usize = 1_000;

mod error;
mod port;

mod activity;
mod agents;
mod aggregates;
mod attachments;
mod automation;
mod council;
mod history;
mod iterations;
mod navigation;
mod packed;
mod queue;
mod search;
mod secrets;
mod sessions;
mod settings;
mod snapshot;
mod tasks;
mod turns;
mod usage;

pub mod codec;
#[cfg(feature = "conformance")]
pub mod conformance;
pub mod logs;

pub use activity::*;
pub use agents::*;
pub use aggregates::*;
pub use attachments::*;
pub use automation::*;
pub use council::*;
pub use error::{Conflict, Error, Result};
pub use history::*;
pub use iterations::*;
pub use navigation::*;
pub use packed::*;
pub use port::*;
pub use queue::*;
pub use search::*;
pub use secrets::*;
pub use sessions::*;
pub use settings::*;
pub use snapshot::*;
pub use tasks::*;
pub use turns::*;
pub use usage::*;

/// The schema generation and a counter that changes after each committed write.
#[derive(Clone, Copy, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct StoreVersion {
    pub generation: u64,
    pub data_version: i64,
}

mod prelude {
    pub(crate) use crate::serde_fields::*;
    pub(crate) use crate::*;
    pub(crate) use serde::{Deserialize, Serialize};
    pub(crate) use serde_json::Value;
    pub(crate) use std::collections::{BTreeMap, BTreeSet};
}

/// Serde helpers of the row types.
mod serde_fields {
    use serde::{Deserialize, Deserializer};

    /// Skip an absent patch field when the patch is written.
    pub(crate) fn none<T>(value: &Option<T>) -> bool {
        value.is_none()
    }

    /// Keep an explicit null apart from an absent field.
    #[expect(clippy::option_option, reason = "a patch field keeps, clears or sets")]
    pub(crate) fn nullable<'de, D: Deserializer<'de>, T: Deserialize<'de>>(
        d: D,
    ) -> Result<Option<Option<T>>, D::Error> {
        Option::<T>::deserialize(d).map(Some)
    }

    #[expect(clippy::trivially_copy_pass_by_ref, reason = "Serde gives a reference")]
    pub(crate) fn is_false(value: &bool) -> bool {
        !value
    }

    #[expect(clippy::option_option, reason = "a patch field keeps, clears or sets")]
    pub(crate) fn inline_payload<'de, D: Deserializer<'de>>(
        d: D,
    ) -> Result<Option<Option<String>>, D::Error> {
        Option::<String>::deserialize(d).map(Some)
    }
}
