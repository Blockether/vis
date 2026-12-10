//! Terminal client views and foreground state.

pub mod agent_team;
pub mod cli;
pub mod clock;
pub mod composer;
pub mod diagnostic;
pub mod dialogs;
pub mod live_views;
pub mod media;
pub mod navigator;
pub mod network;
pub mod settings;
pub mod shell;
pub mod state;
pub mod terminal;
pub mod transcript;
pub mod view;
pub mod voice;

#[cfg(test)]
#[path = "../tests/support/render.rs"]
mod render_check;
#[cfg(test)]
#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;
