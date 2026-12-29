//! Host half of the direct native session transport.
//! Control and bounded bulk frames share the launched peer’s stdio pipes.

mod bulk;
pub mod clock;
mod frame;
pub mod supervise;
mod wire;

#[cfg(test)]
mod tests;
