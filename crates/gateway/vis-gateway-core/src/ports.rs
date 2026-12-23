//! Facts and I/O supplied by a host.

pub mod identity;
mod inference;
pub use inference::*;

use std::{fmt::Write as _, future::Future, pin::Pin};

pub type LocalBoxFuture<'a, T> = Pin<Box<dyn Future<Output = T> + 'a>>;

pub trait Clock: Send + Sync {
    fn wall_ms(&self) -> u64;
    fn monotonic_ms(&self) -> u64;
    fn sleep(&self, ms: u64) -> LocalBoxFuture<'_, ()>;
}

/// The host fills random bytes or reports that it cannot do so.
pub trait Random: Send + Sync {
    fn fill(&self, bytes: &mut [u8]) -> bool;

    fn uuid(&self) -> Option<String> {
        let mut b = [0; 16];
        if !self.fill(&mut b) {
            return None;
        }
        b[6] = (b[6] & 15) | 64;
        b[8] = (b[8] & 63) | 128;
        let mut id = String::with_capacity(36);
        for (i, byte) in b.iter().enumerate() {
            if matches!(i, 4 | 6 | 8 | 10) {
                id.push('-');
            }
            let _ = write!(id, "{byte:02x}");
        }
        Some(id)
    }
}

pub trait Spawner: Send + Sync {
    fn spawn(&self, work: LocalBoxFuture<'static, ()>);
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Readiness {
    Starting,
    #[default]
    Ready,
}
