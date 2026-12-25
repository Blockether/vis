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
pub mod json;
#[cfg(feature = "assets")]
#[doc(hidden)]
pub use assets::unpack;
#[cfg(feature = "junit")]
pub mod junit;
#[cfg(feature = "manifest")]
mod manifest;
mod present;
mod project;
mod repl;
pub mod results;
mod run;

pub use changes::line_changes;
pub use join::{join, join_all};
#[cfg(feature = "manifest")]
pub use manifest::tool_row;
pub use present::{elapsed_label, present, time_reply};
pub use project::{IGNORED_DIRECTORIES, OneOrMany, project_root, real_path, source_files};
pub use repl::{abbreviate_home, tail_lines};
pub use results::*;
pub use run::{DEFAULT_TIMEOUT, Run, RunError, ToolRun, run, said};

/// Shared guidance for the built-in project tools.
pub const PROMPT: &str = "Project tools.";
