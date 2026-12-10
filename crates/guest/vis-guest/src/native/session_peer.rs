//! Host half of the direct native session transport.
//! The private control connection authenticates the launched peer by PID.

pub mod bulk;
pub mod clock;
pub mod supervise;
pub mod wire;

#[cfg(test)]
mod tests;
