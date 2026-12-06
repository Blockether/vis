//! Gateway access for the terminal client. No engine code runs here.

mod client;
pub mod events;
pub mod navigator;
pub mod target;

pub mod model {
    //! Projections of the startup route schemas. Unused response fields are ignored.
    include!(concat!(env!("OUT_DIR"), "/startup.rs"));
}

pub use client::{Client, Error};
pub use target::Target;
