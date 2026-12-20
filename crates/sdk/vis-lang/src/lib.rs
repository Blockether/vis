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
pub const PROMPT: &str = "Use lang for project tools. Pass language=\"rust\", \"python\", \"javascript\" or \"clojure\" to each method. Use await doc(\"lang.run_tests\") for arguments by language. Use lang.check, lang.run_tests and lang.format for verification. Select tests with paths and keyword. For Rust use package and target roots from lang.workspace(language=\"rust\"). Use lang.repl_eval for project code. Bindings persist until lang.repl_stop or restart.";
