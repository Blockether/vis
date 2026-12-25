//! What every Vis language extension shares: result shapes, toolchain runs,
//! project discovery and line counts.
//!
//! A language worker calls its toolchain with [`run`], finds files with
//! [`project_root`] and [`source_files`], and answers with the types in
//! [`results`]. All workers return the same keys, so a model reads a lint or a
//! test run the same way in every language.

// A panic here would end a tool call, or a thread of the gateway. Return an error.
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

#[cfg(feature = "assets")]
mod assets;
mod changes;
pub mod fs;
mod join;
#[cfg(feature = "assets")]
#[doc(hidden)]
pub use assets::unpack;
#[cfg(feature = "junit")]
pub mod junit;
mod present;
mod project;
pub mod results;
mod run;

pub use changes::line_changes;
pub use join::{join, join_all};
pub use present::{elapsed_label, present, time_reply};
pub use project::{IGNORED_DIRECTORIES, OneOrMany, project_root, real_path, source_files};
pub use results::*;
pub use run::{DEFAULT_TIMEOUT, Run, RunError, ToolRun, run, said};

/// Shared guidance for the built-in project tools.
pub const PROMPT: &str = "Project tools.";
