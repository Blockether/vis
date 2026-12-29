//! A Space binding is distinct from both a private shortcut and a Send grant.
use super::executor::actions::{Offer, agent};
use super::{Admissions, Client, Desk, Invalid, Origin, Right, Sha256, SharedSpaceId, State};
use crate::store::project_admin::note_share::desk::{Desk as Chat, chat_steering::Access};
use vis_store_sqlite::steering::SpaceBinding;

pub(crate) struct Attachment {
    scope: [u8; 32],
    binding: SpaceBinding,
    space: SharedSpaceId,
}

fn audience(stamps: &[[u8; 32]]) -> [u8; 32] {
    let mut hash = Sha256::new().chain_update(b"vis:attached-audience\0");
    for stamp in stamps {
        hash.update(stamp);
    }
    hash.finalize()
}

pub(super) fn current(state: &State, access: &Access) -> Result<SpaceBinding, Invalid> {
    state
        .attachments
        .get(access.space().as_str())
        .copied()
        .filter(|binding| binding.audience == audience(access.audience()))
        .ok_or(Invalid)
}

pub(super) fn insert<R: Admissions>(
    live: &super::Live<'_, '_, R>,
    state: &mut State,
    actor: super::IdentityId,
    access: &Access,
) -> Result<SpaceBinding, Invalid> {
    let space = access.space();
    if actor != live.owner.human || !has_sender(live, state, space, access.people()) {
        return Err(Invalid);
    }
    if state.attachments.contains_key(space.as_str()) {
        return current(state, access);
    }
    if state.attachments.len() >= super::GRANT_LIMIT {
        return Err(Invalid);
    }
    state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
    let binding = SpaceBinding {
        generation: state.revision,
        audience: audience(access.audience()),
    };
    state.attachments.insert(space.as_str().to_owned(), binding);
    Ok(binding)
}
pub(super) fn remove(state: &mut State, space: &str) -> Result<(), Invalid> {
    state.attachments.remove(space);
    state.revision = state.revision.checked_add(1).ok_or(Invalid)?;
    state
        .invitations
        .retain(|i| i.proposed.space.as_deref() != Some(space));
    let mut removed = std::collections::BTreeSet::new();
    state.grants.retain(|g| {
        if g.space.as_deref() != Some(space) {
            return true;
        }
        removed.insert((g.person, g.revision));
        false
    });
    state.withdraw_revoked(&removed);
    Ok(())
}

fn has_sender<R: Admissions>(
    live: &super::Live<'_, '_, R>,
    state: &State,
    space: &SharedSpaceId,
    people: &[super::IdentityId],
) -> bool {
    let origin = Origin::Space(space.clone());
    people.iter().any(|&person| {
        person != live.owner.human
            && live
                .require(state, person, &live.id, &origin, Right::Send)
                .is_ok()
    })
}

/// Supplied only by the host that owns the current worker, never by HTTP.
#[derive(Clone, Copy)]
pub(crate) struct WorkerScope<'a> {
    pub session: &'a str,
    pub owner_row: &'a str,
    pub runtime: &'a str,
    pub root: &'a str,
    pub epoch: u64,
    pub assignment: u64,
    pub current: &'a dyn Fn() -> bool,
    pub hand_over: &'a dyn Fn(&mut dyn FnMut()),
}

impl<R: Admissions> Desk<'_, R> {
    /// A snapshot for ctx, not authorization for a later operation. The callback
    /// must be synchronous and must not reenter the host.
    pub(crate) fn project_origins<T>(
        &mut self,
        chat: &mut Chat,
        worker: WorkerScope<'_>,
        deliver: impl FnOnce(&[SharedSpaceId]) -> T,
    ) -> Result<T, Invalid> {
        use super::{Live, project_work};
        use vis_store::SessionStore;
        let access = &self.access;
        if worker.session != access.id || worker.epoch != self.project_epoch || !(worker.current)()
        {
            return Err(Invalid);
        }
        let boot = Self::boot()?;
        access.sessions.authority.registry(|registry| {
            project_work::hand_over(|| {
                if !project_work::accepts(worker.session, worker.epoch) {
                    return Err(Invalid);
                }
                let live = Live::new(access, registry, access.owner)?;
                let row = access
                    .sessions
                    .store
                    .session_scope(worker.session)
                    .map_err(|_| Invalid)?
                    .ok_or(Invalid)?;
                if live.assignment != worker.assignment
                    || live.owner_binding().row != worker.owner_row
                    || row.runtime_id != worker.runtime
                    || row.root.as_deref() != Some(worker.root)
                    || row.is_archived
                {
                    return Err(Invalid);
                }
                self.ledger
                    .update_guarded(
                        || access.root_current(),
                        || None,
                        |state, current| {
                            state.enter_project(
                                self.executor,
                                boot,
                                worker.epoch,
                                live.assignment,
                            )?;
                            chat.worker_origins(
                                registry,
                                access.owner.gateway,
                                access.owner.human,
                                |space, people, stamps| {
                                    state
                                        .attachments
                                        .get(space.as_str())
                                        .is_some_and(|binding| binding.audience == audience(stamps))
                                        && has_sender(&live, state, space, people)
                                },
                                |ids| {
                                    if !(worker.current)() {
                                        return Err(Invalid);
                                    }
                                    let mut output = None;
                                    let mut send = Some(deliver);
                                    (worker.hand_over)(&mut || {
                                        if current()
                                            && let Some(send) = send.take()
                                        {
                                            output = Some(send(ids));
                                        }
                                    });
                                    output.ok_or(Invalid)
                                },
                            )
                            .ok()
                        },
                    )
                    .map_err(|_| Invalid)
            })
        })
    }

    pub(crate) fn attach(
        &mut self,
        owner: &Client<'_, R>,
        chat: &mut Chat,
        space: &SharedSpaceId,
    ) -> Result<Attachment, Invalid> {
        if owner.target.human != self.access.owner.human {
            return Err(Invalid);
        }
        let (access, _) = chat.select_for_session(owner, space, None)?.into_parts();
        let binding = self.live(owner, |live, state, actor| {
            let _guard = live.pin_chat(&access, Some(owner.credential))?;
            insert(live, state, actor, &access)
        })?;
        Ok(Attachment {
            scope: self.ledger.scope(),
            binding,
            space: space.clone(),
        })
    }

    /// Private removal handles survive a closed room. Never use as authorization.
    pub(crate) fn attachments(
        &mut self,
        owner: &Client<'_, R>,
    ) -> Result<Vec<Attachment>, Invalid> {
        let scope = self.ledger.scope();
        self.live(owner, |live, state, actor| {
            if actor != live.owner.human {
                return Err(Invalid);
            }
            state
                .attachments
                .iter()
                .map(|(id, &binding)| {
                    Ok(Attachment {
                        scope,
                        binding,
                        space: SharedSpaceId::parse(id).ok_or(Invalid)?,
                    })
                })
                .collect()
        })
    }

    pub(crate) fn origins(
        &mut self,
        owner: &Client<'_, R>,
        chat: &mut Chat,
    ) -> Result<Vec<SharedSpaceId>, Invalid> {
        Ok(self
            .attachments(owner)?
            .iter()
            .filter_map(|a| a.origin(self, owner, chat).ok().cloned())
            .collect())
    }

    /// Use the original generation, not the current Send revisions. Allow removal
    /// even if the room closed or a sender renewed their grant in the meantime.
    pub(crate) fn detach(
        &mut self,
        owner: &Client<'_, R>,
        binding: &Attachment,
    ) -> Result<(), Invalid> {
        if binding.scope != self.ledger.scope() {
            return Err(Invalid);
        }
        let space = binding.space.as_str();
        self.live(owner, |live, state, actor| {
            if actor != live.owner.human || state.attachments.get(space) != Some(&binding.binding) {
                return Err(Invalid);
            }
            remove(state, space)
        })
    }
}

impl Attachment {
    pub(crate) fn agent(&self) -> [u8; 32] {
        agent(&self.space, self.scope)
    }

    pub(crate) fn origin<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        owner: &Client<'_, R>,
        chat: &mut Chat,
    ) -> Result<&SharedSpaceId, Invalid> {
        if self.scope != desk.ledger.scope() || owner.target.human != desk.access.owner.human {
            return Err(Invalid);
        }
        let (access, _) = chat
            .select_for_session(owner, &self.space, None)?
            .into_parts();
        desk.live(owner, |live, state, actor| {
            if actor != live.owner.human || current(state, &access)? != self.binding {
                return Err(Invalid);
            }
            let _guard = live.pin_chat(&access, Some(owner.credential))?;
            if !has_sender(live, state, &self.space, access.people()) {
                return Err(Invalid);
            }
            Ok(&self.space)
        })
    }

    pub(crate) fn offer<R: Admissions>(
        &self,
        desk: &mut Desk<'_, R>,
        chat: &mut Chat,
        sender: &Client<'_, R>,
        message: Option<i64>,
    ) -> Result<Offer, Invalid> {
        if self.scope != desk.ledger.scope() {
            return Err(Invalid);
        }
        let offer = desk.offer(chat, sender, &self.space, message)?;
        if offer.target().agent != self.agent() {
            return Err(Invalid);
        }
        desk.live(sender, |_, state, _| {
            if state.attachments.get(self.space.as_str()) != Some(&self.binding) {
                return Err(Invalid);
            }
            Ok(offer)
        })
    }
}
