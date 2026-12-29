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
pub mod coverage;
mod edits;
pub mod env;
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
pub mod prepare;
mod present;
mod project;
mod repl;
pub mod results;
mod run;

pub use changes::line_changes;
pub use edits::{FileEdit, apply_edits, count_lines};
pub use env::Var;
pub use join::{join, join_all};
#[cfg(feature = "manifest")]
pub use manifest::{package, tool_row};
pub use prepare::{Prepared, Recipe, prepare};
pub use present::{NO_COVERAGE, Present, Presented, elapsed_label, present, time_reply};
pub use project::{IGNORED_DIRECTORIES, OneOrMany, project_root, real_path, source_files};
pub use repl::{abbreviate_home, tail_lines};
pub use results::*;
pub use run::{DEFAULT_TIMEOUT, Run, RunError, ToolRun, run, said};
#[cfg(feature = "manifest")]
pub use vis_contract::activity::{Declaration, Presenter, Signal};

/// Shared guidance for the built-in project tools.
pub const PROMPT: &str = "Project tools.";

/// The calls that each language has, with the arguments that each language takes. All of them
/// take `cwd` too. The prompt shows this table once, for all languages. The other arguments are
/// only in the `doc` of a tool.
pub const CALLS: [(&str, &[&str]); 7] = [
    ("check", &[]),
    ("run_tests", &["paths", "keyword", "timeout"]),
    ("format", &["paths", "dry"]),
    ("repl_start", &[]),
    ("repl_eval", &["code", "timeout"]),
    ("repl_status", &[]),
    ("repl_stop", &[]),
];

/// What [`CALLS`] do. A model looks here for the command that a project rule names.
pub const GUIDE: &str = "\
- check: types and lint of the project. Does cargo check, cargo clippy, npm run typecheck, npm run lint, tsc, eslint, ruff check, pyright, mypy, clj-kondo. Returns is_clean, diagnostics.
- run_tests(paths, keyword, timeout): cargo test, npm test, vitest, jest, pytest, Kaocha. Returns is_passed, failures.
- format(paths, dry): cargo fmt, prettier, biome format, ruff format, zprint. dry alone checks the whole project, as cargo fmt --check does. Returns changed.
- repl_start, repl_eval(code, timeout), repl_status, repl_stop: one REPL for each language and folder until a stop. Eval returns value, output.
Each call takes cwd. timeout is in seconds. The doc of a tool has its other arguments.";
