//! Private, process-local eligibility only. No path, handle or file authority
//! leaves this gate. A resolver must still enforce scope and protected roots.
use super::{Approved, Authority, Client, Credentials, Invalid, Target, client};
use crate::client_proof::enrollment::ClientPurpose;
use std::{path::PathBuf, sync::Arc};
#[path = "picker_paths.rs"]
mod paths;
pub(crate) use paths::Directory;
use vis_crypto::IdentityId;
use vis_gateway_core::membership::Role;

/// The host holds the live membership lock through the callback. Change the
/// epoch on every role change and rejoin; never reuse an old epoch.
pub(crate) trait Membership {
    /// These exclusions are mandatory even when the host adds other roots.
    fn installation(&self) -> &[Directory];

    fn current<T>(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        use_role: impl FnOnce(Role, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid>;
}

pub(crate) enum Scope {
    Scoped(PathBuf),
    Full,
}

struct Grant {
    target: Target,
    epoch: u64,
    scope: Option<paths::Directory>,
    revision: Arc<()>,
}

/// Startup owns this handle exclusively. Restart always starts empty.
pub(crate) struct Operator<R, M> {
    authority: Authority<R>,
    membership: M,
    grants: Vec<Grant>,
    protected: Option<Vec<paths::Directory>>,
}

/// Request handlers borrow only this view, never the operator.
pub(crate) struct Picker<'a, R, M>(&'a Operator<R, M>);

/// Not a permit. A new approval never validates work from an old one.
pub(crate) struct Pending {
    revision: Arc<()>,
    generation: u64,
}

/// Trusted single-owner startup only. Never use as a fallback for a roster.
pub(crate) fn single_owner<R: Approved>(
    db: Credentials,
    registry: R,
    home: &std::path::Path,
) -> Result<Operator<R, impl Membership>, Invalid> {
    let source = crate::identity_files::protection::host::solo::open(home).map_err(|_| Invalid)?;
    Ok(Operator::new(db, registry, source))
}

impl<R: Approved, M: Membership> Operator<R, M> {
    pub(crate) fn new(db: Credentials, registry: R, membership: M) -> Self {
        Self {
            authority: Authority::new(db, registry),
            membership,
            grants: Vec::new(),
            protected: None,
        }
    }

    pub(crate) fn authority(&self) -> &Authority<R> {
        &self.authority
    }

    pub(crate) fn picker(&self) -> Picker<'_, R, M> {
        Picker(self)
    }

    /// Only a trusted host decision supplies this target and scope. No transport
    /// or enrollment type implies approval, including a native local client.
    pub(crate) fn approve(&mut self, target: Target, scope: Scope) -> Result<(), Invalid> {
        let scope = match scope {
            Scope::Scoped(path) => Some(paths::Directory::pin(&path)?),
            Scope::Full => None,
        };
        let state = self.authority.lock()?;
        if target.client_purpose != ClientPurpose::Interactive
            || state.registry.gateway() != target.gateway
            || state.registry.approved(target.client)? != target
            || self.grants.iter().any(|g| g.target.client == target.client)
        {
            return Err(Invalid);
        }
        state
            .db
            .generation(client(target)?, None)
            .map_err(|_| Invalid)?;
        self.membership
            .current(target.gateway, target.human, |role, epoch| {
                if role != Role::Owner {
                    return Err(Invalid);
                }
                self.grants.push(Grant {
                    target,
                    epoch,
                    scope,
                    revision: Arc::new(()),
                });
                Ok(())
            })
    }

    /// Withdrawal must also work after a device is lost or membership ends.
    pub(crate) fn withdraw(&mut self, target: Target) -> Result<(), Invalid> {
        let index = self
            .grants
            .iter()
            .position(|g| g.target == target)
            .ok_or(Invalid)?;
        self.grants.swap_remove(index);
        Ok(())
    }
}

impl<R: Approved, M: Membership> Picker<'_, R, M> {
    pub(crate) fn begin(&self, request: Client<'_, R>) -> Result<Pending, Invalid> {
        self.check(&request, |grant, generation| {
            Ok(Pending {
                revision: grant.revision.clone(),
                generation,
            })
        })
    }

    pub(crate) fn confirm(&self, request: Client<'_, R>, pending: &Pending) -> Result<(), Invalid> {
        self.check(&request, |grant, generation| {
            (generation == pending.generation && Arc::ptr_eq(&pending.revision, &grant.revision))
                .then_some(())
                .ok_or(Invalid)
        })
    }

    fn check<T>(
        &self,
        request: &Client<'_, R>,
        use_grant: impl FnOnce(&Grant, u64) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let operator = self.0;
        if !std::ptr::eq(request.authority, &operator.authority) {
            return Err(Invalid);
        }
        let target = request.target;
        let grant = operator
            .grants
            .iter()
            .find(|g| g.target == target)
            .ok_or(Invalid)?;
        let state = operator.authority.lock()?;
        request
            .credential
            .validate(&state.db, target, request.parties, &state.registry)?;
        // Read under the same lock as validation. This is a freshness check,
        // never a substitute for validating the credential above.
        let generation = state
            .db
            .generation(client(target)?, None)
            .map_err(|_| Invalid)?;
        let proof = super::Interactive {
            target,
            credential: request.credential,
        };
        operator
            .membership
            .current(target.gateway, target.human, |role, epoch| {
                if role != Role::Owner || epoch != grant.epoch || !proof.current() {
                    return Err(Invalid);
                }
                let result = use_grant(grant, generation)?;
                proof.current().then_some(result).ok_or(Invalid)
            })
    }
}
