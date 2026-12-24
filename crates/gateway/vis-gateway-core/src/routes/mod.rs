mod administration;
mod agents;
mod apps;
mod automations;
pub(crate) mod common;
mod decisions;
mod decisions_catalog;
mod devices;
mod docs;
pub mod events;
mod extensions;
mod files;
mod gateway;
mod generation;
mod health;
mod inference_media;
mod manual;
mod mcp;
mod models;
mod projects;
pub(crate) mod prompt_audit;
mod providers;
mod resources;
mod review;
mod routing;
mod secrets;
pub(crate) mod sessions;
mod spaces;
pub use sessions::VerifiedBlock;

pub(crate) use sessions::session_usage;
pub(crate) mod settings;
pub(super) mod shell;
mod speech;
mod state;
mod tasks;
pub(crate) mod tickets;
pub(crate) mod transcripts;
mod turns;
mod views;
pub(crate) mod voice;
pub(crate) mod web;

use crate::{Handler, Method};
use serde_json::{Value, json};

type Area = &'static [(Method, &'static str, Handler)];

pub(super) const AREAS: &[Area] = &[
    administration::ROUTES,
    agents::ROUTES,
    apps::ROUTES,
    automations::ROUTES,
    decisions::ROUTES,
    generation::ROUTES,
    devices::ROUTES,
    docs::ROUTES,
    events::ROUTES,
    extensions::ROUTES,
    files::ROUTES,
    gateway::ROUTES,
    health::ROUTES,
    manual::ROUTES,
    mcp::ROUTES,
    spaces::ROUTES,
    projects::ROUTES,
    prompt_audit::ROUTES,
    review::ROUTES,
    providers::ROUTES,
    models::ROUTES,
    secrets::ROUTES,
    resources::ROUTES,
    routing::ROUTES,
    sessions::ROUTES,
    settings::ROUTES,
    shell::ROUTES,
    speech::ROUTES,
    tasks::ROUTES,
    state::ROUTES,
    transcripts::ROUTES,
    turns::ROUTES,
    views::ROUTES,
    voice::ROUTES,
    web::ROUTES,
];

// stand-in: extension startup facts from the guest host.
fn extensions() -> Value {
    json!({"stage": "ready", "packages": [], "loaded": 0, "failed": 0, "failures": []})
}
