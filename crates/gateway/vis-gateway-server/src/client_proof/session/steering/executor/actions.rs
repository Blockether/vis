//! In-process actions only. The host retains the selection and review. No HTTP
//! handler, client-supplied session, recipient stamps, file bytes or reply text.
use super::super::{
    Admission, Origin, Publication, Right, Sha256, SharedSpaceId, mention::Mention,
};
use super::{Admissions, Client, Completed, Desk, Destination, Invalid, Phase};
use crate::{
    client_proof::credentials::Login,
    store::project_admin::note_share::desk::{Desk as Chat, chat_steering::Selection},
};
pub(crate) mod channel;
type Stamp = [u8; 32];

pub(super) fn agent(space: &SharedSpaceId, scope: Stamp) -> Stamp {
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

pub(crate) enum Decision {
    Approve,
    Reject,
}
pub(crate) struct Preview<'a> {
    pub ticket: Stamp,
    pub space: &'a SharedSpaceId,
    pub agent: Stamp,
    pub audience: &'a [Stamp],
    pub body: &'a str,
    pub files: &'a [vis_store_sqlite::spaces::chat::File],
}
pub(crate) struct Review {
    login: Login,
    sender: super::super::IdentityId,
    ticket: Stamp,
    expected: Publication,
}
impl Completed<'_> {
    /// The trusted host supplies already authorized owner-selected copies,
    /// never a session path, attachment handle or input file by default.
    pub(crate) fn select_files<R: Admissions>(
        &mut self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        owner: &Client<'_, R>,
        files: Vec<vis_store_sqlite::spaces::chat::File>,
    ) -> Result<(), Invalid> {
        vis_store_sqlite::spaces::chat::agent::validate_files(&files).map_err(|_| Invalid)?;
        self.preview(desk, sender, owner, |_| {})?;
        self.files = files;
        Ok(())
    }
    /// Display only inside the authority, chat, route and vault guards. Never
    /// retain a second copy of the proposed reply in the review handle.
    /// Synchronous local handoff under authority, vault, route and chat pins.
    /// Never wait or reenter these services from the callback.
    pub(crate) fn preview<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        sender: &Client<'_, R>,
        owner: &Client<'_, R>,
        show: impl FnOnce(Preview<'_>),
    ) -> Result<Review, Invalid> {
        let _host = self.permit.pin(desk, sender)?;
        let request = self.permit.request;
        let (Destination::History, Origin::Space(space), Some(mention)) =
            (self.permit.destination, request.origin, request.mention)
        else {
            return Err(Invalid);
        };
        let access = mention.chat.as_ref().ok_or(Invalid)?;
        let _window = request.pin()?;
        let ticket = token()?;
        desk.pinned_with(
            owner,
            Some(sender),
            || None,
            |live, state, actor, _| {
                if actor != live.owner.human {
                    return Err(Invalid);
                }
                let (saved, current) =
                    live.receipt(state, sender.target.human, request, Phase::Started)?;
                let expected = live.publication(
                    request,
                    *saved,
                    current.epoch,
                    super::super::result_digest(&self.text, &self.files),
                )?;
                let vault = self.vault.pin(request.session)?;
                let chat = live.pin_chat(access, Some(sender.credential))?;
                Ok((expected, vault, chat))
            },
            |(expected, _vault, _chat), _, current| {
                if self.decided.get().is_some() || !current() {
                    return Err(Invalid);
                }
                show(Preview {
                    ticket,
                    space,
                    agent: agent(space, self.run.scope),
                    audience: &mention.audience,
                    body: &self.text,
                    files: &self.files,
                });
                Ok(Review {
                    sender: sender.target.human,
                    login: owner.credential.login(),
                    ticket,
                    expected,
                })
            },
        )
    }
}
impl Review {
    /// A decision never accepts edited text. Approval still requires the
    /// sender's live authorization at the separate irreversible publication.
    pub(crate) fn decide<R: Admissions>(
        self,
        desk: &mut Desk<'_, R>,
        owner: &Client<'_, R>,
        sender: &Client<'_, R>,
        completed: &Completed<'_>,
        ticket: Stamp,
        decision: Decision,
    ) -> Result<Option<Publication>, Invalid> {
        if self.ticket != ticket
            || !self.login.matches(owner.credential)
            || self.expected.session_scope != desk.ledger.scope()
            || completed.run.executor != desk.executor
        {
            return Err(Invalid);
        }
        let _host = completed.permit.pin(desk, sender)?;
        let request = completed.permit.request;
        let _window = request.pin()?;
        desk.pinned_with(
            owner,
            Some(sender),
            || None,
            |live, state, actor, _| {
                if actor != live.owner.human {
                    return Err(Invalid);
                }
                let person = self.sender;
                let (saved, current) = live.receipt(state, person, request, Phase::Started)?;
                let publication = live.publication(
                    request,
                    *saved,
                    current.epoch,
                    super::super::result_digest(&completed.text, &completed.files),
                )?;
                if completed.decided.get().is_some() || publication != self.expected {
                    return Err(Invalid);
                }
                let vault = completed.vault.pin(request.session)?;
                let chat = request.chat(live, Some(sender))?.ok_or(Invalid)?;
                let outcome = match decision {
                    Decision::Approve => Some(publication),
                    Decision::Reject => {
                        state
                            .settle(request.operation, Phase::PublicationDenied)
                            .ok_or(Invalid)?;
                        None
                    }
                };
                Ok((outcome, vault, chat))
            },
            |(result, _vault, _chat), _, current| {
                // Still under the same authority lock as the check above.
                if !current() {
                    return Err(Invalid);
                }
                completed.decided.set(()).map_err(|_| Invalid)?;
                Ok(result)
            },
        )
    }
}
