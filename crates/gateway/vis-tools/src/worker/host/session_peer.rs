//! Host half of the direct native session transport.
//! Control and bounded bulk frames share the launched peer’s stdio pipes.

pub mod bulk;
pub mod clock;
mod rules;
pub mod supervise;
pub mod wire;

#[cfg(test)]
mod tests;
