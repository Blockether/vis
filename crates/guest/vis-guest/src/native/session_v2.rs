//! Host half of the direct native session transport.
//!
//! Windows stays on v1 pending qualification of direct interpreter copy-in
//! and AF_UNIX. If it cannot be qualified, use ACL-restricted/inherited local
//! pipes with cancellable I/O. Preserve the network-off asyncio wakeup pipe.

pub mod bulk;
pub mod clock;
pub mod supervise;
pub mod wire;

#[cfg(test)]
mod tests;
