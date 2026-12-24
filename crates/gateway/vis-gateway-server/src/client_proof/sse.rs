//! Private host transport, not an HTTP route. Bytes accepted by the kernel
//! before revocation cannot be recalled. Never queue authorized bytes for a
//! later write or hold the authority lock while waiting for the peer.
pub mod session;
use super::{
    Invalid,
    authority::Authority,
    credentials::Approved,
    enrollment::{Parties, Target},
};
use std::{future::poll_fn, io::ErrorKind, task::Poll, time::Duration};
use tokio::net::UnixStream;
use vis_gateway_core::events::ByteStream;

/// One immutable subscription scope per connection. The trusted host binds
/// the source and cursor to that scope. Check current resource rights under
/// the authority lock, independently of client authentication. Only supply
/// frames wholly covered by that check. Neither operation may block.
pub trait Feed {
    fn authorize(&self, target: Target) -> Result<(), Invalid>;
    fn subscribe(&self, target: Target) -> Result<ByteStream, Invalid>;
}

impl<R: Approved> Authority<R> {
    /// A reconnect always supplies its own ticket. Resumption alone permits
    /// refresh, not access. Check access before consulting even a hot cache.
    pub async fn serve_sse(
        &self,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8; 64],
        feed: &impl Feed,
        peer: UnixStream,
    ) -> Result<(), Invalid> {
        self.serve_set(target, parties, ticket, std::slice::from_ref(feed), peer)
            .await
    }

    // Treat a change to any watch as a new connection. Never splice a stale
    // reader or partially written frame into a different authorization scope.
    async fn serve_set(
        &self,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8; 64],
        feeds: &[impl Feed],
        peer: UnixStream,
    ) -> Result<(), Invalid> {
        if feeds.is_empty() || feeds.len() > vis_events::ATTACH_MAX_SESSIONS {
            return Err(Invalid);
        }
        let credential = self.resume(target, parties, ticket)?;
        let mut membership = self.watch_member(target.human)?;
        let serve = async {
            let prepare = || feeds.iter().try_for_each(|feed| feed.authorize(target));
            let mut sources = self.dispatch(&credential, target, parties, || {
                prepare()?;
                Ok(|| {
                    feeds
                        .iter()
                        .map(|feed| feed.subscribe(target))
                        .collect::<Result<Vec<_>, _>>()
                })
            })?;
            let mut next = 0;
            while let Some(frame) = poll_fn(|cx| {
                for _ in 0..sources.len() {
                    let index = next;
                    next = (next + 1) % sources.len();
                    if let Poll::Ready(frame) = sources[index].as_mut().poll_next(cx) {
                        return Poll::Ready(frame);
                    }
                }
                Poll::Pending
            })
            .await
            {
                let mut remaining = frame.as_slice();
                while !remaining.is_empty() {
                    tokio::time::timeout(Duration::from_secs(30), peer.writable())
                        .await
                        .map_err(|_| Invalid)?
                        .map_err(|_| Invalid)?;
                    // Recheck even a partially sent frame after backpressure.
                    let written = self.dispatch(&credential, target, parties, || {
                        prepare()?;
                        Ok(|| match peer.try_write(remaining) {
                            Ok(0) => Err(Invalid),
                            Ok(n) => Ok(n),
                            Err(e) if e.kind() == ErrorKind::WouldBlock => Ok(0),
                            Err(_) => Err(Invalid),
                        })
                    })?;
                    remaining = remaining.get(written..).ok_or(Invalid)?;
                }
                // A hot replay must not starve revocation, which this same task checks.
                tokio::task::yield_now().await;
            }
            Ok(())
        };
        tokio::select! {
            biased;
            _ = membership.changed() => Err(Invalid),
            result = serve => result,
        }
    }
}
