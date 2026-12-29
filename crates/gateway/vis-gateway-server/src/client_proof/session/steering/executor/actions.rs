//! Only an authenticated sender can consume a live offer. No HTTP handler.
use super::super::{Admission, Origin, Right, Sha256, SharedSpaceId, mention::Mention};
use super::{Admissions, Client, Desk, Invalid};
use crate::store::project_admin::note_share::desk::{Desk as Chat, chat_steering::Selection};
pub(crate) mod channel;
type Stamp = [u8; 32];

pub(in crate::client_proof::session::steering) fn agent(
    space: &SharedSpaceId,
    scope: Stamp,
) -> Stamp {
    Sha256::new()
        .chain_update(b"vis:chat-agent\0")
        .chain_update(space.as_str().as_bytes())
        .chain_update(scope)
        .finalize()
}
fn token() -> Result<Stamp, Invalid> {
    let mut bytes = [0; 32];
    getrandom::fill(&mut bytes).map_err(|_| Invalid)?;
    Ok(bytes)
}

#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Target {
    pub scope: Stamp,
    pub agent: Stamp,
    pub space: SharedSpaceId,
    pub message: Option<i64>,
}
pub(crate) struct Offer {
    target: Target,
    selection: Selection,
    revision: u64,
    operation: Stamp,
    executor: std::num::NonZeroU64,
}
impl Offer {
    pub(crate) fn target(&self) -> &Target {
        &self.target
    }
    pub(crate) fn audience(&self) -> &[Stamp] {
        self.selection.access().audience()
    }
    pub(crate) fn ask<R: Admissions>(
        self,
        desk: &mut Desk<'_, R>,
        chat: &Chat,
        sender: &Client<'_, R>,
        target: &Target,
        question: &str,
    ) -> Result<Mention, Invalid> {
        if target != &self.target
            || target.agent != agent(&target.space, desk.ledger.scope())
            || self.executor != desk.executor
            || !chat.owns_selection(self.selection.access())
            || question.chars().count() > 4096
        {
            return Err(Invalid);
        }
        let session = desk.access.id.clone();
        let mention =
            desk.address_chat(sender, self.selection, &session, self.operation, question)?;
        if mention.revision != self.revision
            || desk.accept(sender, mention.request())? != Admission::New
        {
            return Err(Invalid);
        }
        Ok(mention)
    }
}
impl<R: Admissions> Desk<'_, R> {
    pub(crate) fn offer(
        &mut self,
        chat: &mut Chat,
        sender: &Client<'_, R>,
        space: &SharedSpaceId,
        message: Option<i64>,
    ) -> Result<Offer, Invalid> {
        let selection = chat.select_for_session(sender, space, message)?;
        let origin = Origin::Space(space.clone());
        let revision = self.live(sender, |live, state, person| {
            let _guard = live.pin_chat(selection.access(), Some(sender.credential))?;
            super::super::attachment::current(state, selection.access())?;
            if !selection.access().people().contains(&live.owner.human)
                || person == live.owner.human
            {
                return Err(Invalid);
            }
            Ok(live
                .require(state, person, &live.id, &origin, Right::Send)?
                .0)
        })?;
        let mut nonce = [0; 16];
        getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
        Ok(Offer {
            target: Target {
                space: space.clone(),
                message,
                agent: agent(space, self.ledger.scope()),
                scope: token()?,
            },
            executor: self.executor,
            revision,
            selection,
            operation: self.operation(sender, &origin, nonce)?,
        })
    }
}
