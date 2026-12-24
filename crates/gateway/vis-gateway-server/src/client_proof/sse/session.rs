//! Host-only session metadata updates. One replay buffer per authenticated attachment;
//! never share the global journal or let a peer choose the publication SID.
use super::{Approved, Feed, Invalid, Parties, Target};
use crate::client_proof::{credentials::Credential, session::Sessions};
use std::sync::{Arc, atomic::Ordering};
use tokio::net::UnixStream;
use vis_contract::event::{GoalUpdated, Payload, TitleUpdated};
use vis_events::{Hub, Kind, Sse, StreamClock};
use vis_gateway_core::events::ByteStream;

mod live;
pub use live::Live;

pub struct Attachment<'a, R> {
    sessions: &'a Sessions<'a, R>,
    credential: &'a Credential,
    target: Target,
    sid: String,
    detached: std::sync::atomic::AtomicBool,
    generation: Arc<()>,
    access: &'a Live,
    hub: Hub,
    clock: Arc<dyn StreamClock>,
}
impl<R> std::fmt::Debug for Attachment<'_, R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Attachment(..)")
    }
}

impl<R: Approved> Sessions<'_, R> {
    pub fn attach<'a>(
        &'a self,
        credential: &'a Credential,
        target: Target,
        parties: &Parties<'_>,
        sid: &str,
        access: &'a Live,
        clock: Arc<dyn StreamClock>,
    ) -> Result<Attachment<'a, R>, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            self.binding(target)?
                .resume(self.store, sid)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)?;
            if !std::ptr::addr_eq(self.members, access) {
                return Err(Invalid);
            }
            let generation = access.epoch(target)?;
            Ok(move || {
                let hub = Hub::default();
                hub.ensure_session(sid, 0);
                Ok(Attachment {
                    sessions: self,
                    credential,
                    target,
                    sid: sid.into(),
                    detached: std::sync::atomic::AtomicBool::new(false),
                    generation,
                    access,
                    hub,
                    clock,
                })
            })
        })
    }
}

impl<R: Approved> Attachment<'_, R> {
    /// Permanently retire this watch, including already queued replay frames.
    pub fn detach(&self) {
        self.detached.store(true, Ordering::SeqCst);
    }

    fn check(&self, target: Target) -> Result<(), Invalid> {
        if self.detached.load(Ordering::SeqCst)
            || self.target != target
            || !Arc::ptr_eq(&self.access.epoch(target)?, &self.generation)
        {
            return Err(Invalid);
        }
        Ok(())
    }

    /// Read the bound row, never caller-provided event fields.
    pub fn publish(&self, parties: &Parties<'_>, kind: Kind) -> Result<(), Invalid> {
        self.sessions
            .authority
            .dispatch(self.credential, self.target, parties, || {
                let session = self
                    .sessions
                    .binding(self.target)?
                    .resume(self.sessions.store, &self.sid)
                    .map_err(|_| Invalid)?
                    .ok_or(Invalid)?;
                let payload = match kind {
                    Kind::SessionTitleUpdated => Payload::SessionTitleUpdated(TitleUpdated::new(
                        session.title.ok_or(Invalid)?,
                    )),
                    Kind::SessionGoalUpdated => {
                        Payload::SessionGoalUpdated(GoalUpdated { goal: session.goal })
                    }
                    _ => return Err(Invalid),
                };
                let at = self.clock.wall_ms();
                self.check(self.target)?;
                Ok(move || {
                    self.hub
                        .publish(&self.sid, at, &payload, true)
                        .map_err(|_| Invalid)?;
                    Ok(())
                })
            })
    }

    pub async fn serve(
        &self,
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8; 64],
        after: u64,
        peer: UnixStream,
    ) -> Result<(), Invalid> {
        Self::serve_many(&[(self, after)], target, parties, ticket, peer).await
    }

    /// One cursor per immutable watch. Reject the entire request before opening
    /// a buffer if any scope, credential or membership has changed.
    pub async fn serve_many(
        watches: &[(&Self, u64)],
        target: Target,
        parties: &Parties<'_>,
        ticket: &[u8; 64],
        peer: UnixStream,
    ) -> Result<(), Invalid> {
        let (first, _) = *watches.first().ok_or(Invalid)?;
        if watches.len() > vis_events::ATTACH_MAX_SESSIONS {
            return Err(Invalid);
        }
        let authority = first.sessions.authority;
        authority.resume(target, parties, ticket)?;
        let mut cursors = Vec::with_capacity(watches.len());
        let mut seen = std::collections::BTreeSet::new();
        for &(watch, after) in watches {
            if !std::ptr::eq(watch.sessions, first.sessions)
                || !seen.insert(&watch.sid)
                || after > vis_events::ATTACH_MAX_WIRE_INTEGER
            {
                return Err(Invalid);
            }
            watch.check(target)?;
            watch
                .sessions
                .resume(watch.credential, target, parties, &watch.sid)?;
            cursors.push(Cursor(watch, after.try_into().map_err(|_| Invalid)?));
        }
        authority
            .serve_set(target, parties, ticket, &cursors, peer)
            .await
    }
}

// Do not expose Feed::subscribe: only the checked writer may drain the hub.
struct Cursor<'a, R>(&'a Attachment<'a, R>, i64);
impl<R: Approved> Feed for Cursor<'_, R> {
    fn authorize(&self, target: Target) -> Result<(), Invalid> {
        self.0.check(target)
    }
    fn subscribe(&self, target: Target) -> Result<ByteStream, Invalid> {
        self.0.check(target)?;
        let a = self.0;
        let sub = a
            .hub
            .subscribe_raw((a.sid.clone(), self.1), a.clock.wall_ms(), None);
        Ok(Box::pin(Sse::raw(sub, a.clock.clone())))
    }
}
