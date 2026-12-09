//! Gateway access for the terminal client. No engine code runs here.

mod client;
pub mod composer;
pub mod events;
mod launch;
pub mod navigator;
mod session_state;
pub mod settings;
pub mod target;
mod voice;

pub use voice::{VoiceDirection, VoiceOptions};

pub mod model {
    //! Projections of the startup route schemas. Unused response fields are ignored.
    include!(concat!(env!("OUT_DIR"), "/startup.rs"));
}

pub use client::{Attachment, Client, Error};
pub use session_state::{ActivityExport, VIEW_LOG_SEARCH_PAGE_SIZE};
pub use target::Target;
