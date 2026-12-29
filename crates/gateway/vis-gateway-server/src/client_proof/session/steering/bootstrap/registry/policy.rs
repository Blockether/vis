//! Operator eligibility is an upper bound. Only explicit consent creates Send.
use super::super::super::{Current, IdentityId, Origin, Scope};
use super::{Access, Assignment, Chat, Invalid, SharedSpaceId, Weak};
use std::{
    cell::RefCell,
    collections::BTreeMap,
    num::NonZeroU64,
    sync::atomic::{AtomicU64, Ordering},
};

struct Window {
    lifetime: Weak<()>,
    epoch: NonZeroU64,
    // Keep the chat fence alive across idle periods, not a credential or message.
    access: Access,
}

pub(crate) struct Policy<'a> {
    pub(super) assignment: &'a Assignment,
    owner: IdentityId,
    windows: RefCell<BTreeMap<SharedSpaceId, Window>>,
}
impl<'a> Policy<'a> {
    pub(crate) fn new(assignment: &'a Assignment, owner: IdentityId) -> Self {
        Self {
            assignment,
            owner,
            windows: RefCell::default(),
        }
    }
    pub(super) fn observe(&self, chat: &Chat, access: Access) -> Result<(), Invalid> {
        let space = access.space().clone();
        let lifetime = chat.continuity(&access)?;
        let mut windows = self.windows.try_borrow_mut().map_err(|_| Invalid)?;
        if windows.get(&space).is_some_and(|p| {
            !p.access.retired()
                && p.lifetime.ptr_eq(&lifetime)
                && p.access.audience() == access.audience()
        }) {
            return Ok(());
        }
        // A process boot change already clears every grant in State::enter_project.
        static NEXT: AtomicU64 = AtomicU64::new(1);
        let n = NEXT
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |n| n.checked_add(1))
            .map_err(|_| Invalid)?;
        windows.insert(
            space,
            Window {
                lifetime,
                access,
                epoch: NonZeroU64::new(n).ok_or(Invalid)?,
            },
        );
        Ok(())
    }
    pub(crate) fn current(&self, scope: Scope<'_>) -> Option<Current> {
        let Origin::Space(space) = scope.origin else {
            return None;
        };
        if self.owner != scope.owner
            || self.owner == scope.sender
            || scope.session != self.assignment.session
            || !self
                .assignment
                .send
                .iter()
                .any(|s| &s.space == space && &s.human == scope.sender.as_bytes())
        {
            return None;
        }
        let windows = self.windows.try_borrow().ok()?;
        let window = windows.get(space)?;
        window.lifetime.upgrade()?;
        if window.access.retired()
            || !window.access.people().contains(&scope.owner)
            || !window.access.people().contains(&scope.sender)
        {
            return None;
        }
        Some(Current {
            epoch: window.epoch,
        })
    }
}
