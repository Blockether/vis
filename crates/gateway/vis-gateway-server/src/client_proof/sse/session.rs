//! Host-only title updates. One replay buffer per authenticated attachment;
//! never share the global journal or let a peer choose the publication SID.
use super::{Approved, Feed, Invalid, Parties, Target};
use crate::client_proof::{credentials::Credential, session::Sessions};
use std::{num::NonZeroU64, rc::Rc};
use tokio::net::UnixStream;
use vis_events::{Hub, Kind, Sse, StreamClock};
use vis_gateway_core::events::ByteStream;

/// The host serializes changes with dispatch. Return None unless the target
/// currently owns the session and is an active member. Never reuse a generation
/// after loss of access, deletion, or replacement. This check must not block.
pub trait Access {
    fn current(&self, target: Target, sid: &str) -> Option<NonZeroU64>;
}

pub struct Attachment<'a, R> {
    sessions: &'a Sessions<'a, R>,
    credential: &'a Credential,
    target: Target,
    sid: String,
    generation: NonZeroU64,
    access: &'a dyn Access,
    hub: Hub,
    clock: Rc<dyn StreamClock>,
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
        access: &'a dyn Access,
        clock: Rc<dyn StreamClock>,
    ) -> Result<Attachment<'a, R>, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            self.binding(target)?
                .resume(self.store, sid)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)?;
            let generation = access.current(target, sid).ok_or(Invalid)?;
            Ok(move || {
                let hub = Hub::default();
                hub.ensure_session(sid, 0);
                Ok(Attachment {
                    sessions: self,
                    credential,
                    target,
                    sid: sid.into(),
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
    fn check(&self, target: Target) -> Result<(), Invalid> {
        if self.target != target || self.access.current(target, &self.sid) != Some(self.generation)
        {
            return Err(Invalid);
        }
        Ok(())
    }

    /// Read the title from the bound row, not from caller-provided event fields.
    pub fn publish_title(&self, parties: &Parties<'_>) -> Result<(), Invalid> {
        self.sessions
            .authority
            .dispatch(self.credential, self.target, parties, || {
                let session = self
                    .sessions
                    .binding(self.target)?
                    .resume(self.sessions.store, &self.sid)
                    .map_err(|_| Invalid)?
                    .ok_or(Invalid)?;
                let fields = [("title".into(), session.title.ok_or(Invalid)?.into())]
                    .into_iter()
                    .collect();
                let at = self.clock.wall_ms();
                self.check(self.target)?;
                Ok(move || {
                    self.hub
                        .publish(Kind::SessionTitleUpdated, &self.sid, at, fields, true)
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
        // A fresh login cannot resurrect an attachment from an old ticket.
        self.sessions.authority.resume(target, parties, ticket)?;
        self.check(target)?;
        self.sessions
            .resume(self.credential, target, parties, &self.sid)?;
        let feed = Cursor(self, after.try_into().map_err(|_| Invalid)?);
        self.sessions
            .authority
            .serve_sse(target, parties, ticket, &feed, peer)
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
