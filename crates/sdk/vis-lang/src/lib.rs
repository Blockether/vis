//! What every Vis language extension shares: result shapes, toolchain runs,
//! project discovery and line counts.
//!
//! A language worker calls its toolchain with [`run`], finds files with
//! [`project_root`] and [`source_files`], and answers with the types in
//! [`results`]. All workers return the same keys, so a model reads a lint or a
//! test run the same way in every language.

#[cfg(feature = "assets")]
mod assets;
mod changes;
pub mod fs;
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
pub use present::present;
pub use project::{IGNORED_DIRECTORIES, OneOrMany, project_root, real_path, source_files};
pub use results::*;
pub use run::{DEFAULT_TIMEOUT, Run, RunError, ToolRun, run};

/// Shared guidance for the built-in project tools.
pub const PROMPT: &str = "REPL bindings persist per project and language until stop or restart. Select tests with paths and keyword. For Rust use package and test_paths from workspace. Results: check returns is_clean and diagnostics, run_tests returns is_passed and failures, format returns changed or source, repl_eval returns value and output, repl_status returns state.";
