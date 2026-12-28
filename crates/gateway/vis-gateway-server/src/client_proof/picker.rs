//! Private, process-local eligibility only. No path, handle or file authority
//! leaves this gate. A resolver must still enforce scope and protected roots.
use super::{Approved, Authority, Client, Credentials, Invalid, Target, client};
use crate::client_proof::enrollment::ClientPurpose;
use std::{path::PathBuf, sync::Arc};
#[path = "picker_paths.rs"]
mod paths;
pub(crate) use paths::{
    BoundFolder, Directory,
    host::{Access, Approval},
};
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
    lease: Arc<Lease>,
    revision: Arc<()>,
}

struct Lease {
    gate: std::sync::Mutex<()>,
    active: std::sync::atomic::AtomicBool,
}

impl Drop for Grant {
    fn drop(&mut self) {
        // Serialize withdrawal and shutdown with in-flight project commits.
        let _guard = self
            .lease
            .gate
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        self.lease
            .active
            .store(false, std::sync::atomic::Ordering::Release);
    }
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
                    lease: Arc::new(Lease {
                        gate: std::sync::Mutex::new(()),
                        active: std::sync::atomic::AtomicBool::new(true),
                    }),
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

/// Only host-supplied names, pinned to one login and approval. A choice
/// confirms eligibility only. It never grants access to the directory.
pub(crate) struct Folders {
    login: crate::client_proof::credentials::Login,
    choices: Vec<(String, paths::Selection)>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum FolderRequest {
    HostFolders(bool),
    ChooseFolder(String),
}

impl Folders {
    pub(crate) fn new<R: Approved>(
        picker: &Picker<'_, R, impl Membership>,
        request: Client<'_, R>,
        names: &[&str],
    ) -> Result<Self, Invalid> {
        if names.is_empty() || names.len() > 64 {
            return Err(Invalid);
        }
        let mut choices = Vec::with_capacity(names.len());
        for (index, &name) in names.iter().enumerate() {
            // Directory::walk rejects control characters, colon, backslash
            // and dot segments. Also reject ambiguous display names.
            if name.is_empty()
                || name.len() > 255
                || name.trim() != name
                || name.starts_with('\u{feff}')
                || name.ends_with('\u{feff}')
                || name.chars().any(|c| matches!(c, '/' | '\u{061c}' | '\u{200e}' | '\u{200f}' | '\u{2028}'..='\u{202e}' | '\u{2066}'..='\u{2069}'))
                || names[..index].contains(&name) {
                return Err(Invalid);
            }
            let selection =
                picker.select_directory(&request, name, vis_gateway_core::PathAction::Attach)?;
            choices.push((name.to_owned(), selection));
        }
        Ok(Self {
            login: request.credential.login(),
            choices,
        })
    }

    /// Enqueue synchronously. Never wait for the peer under the host locks.
    pub(crate) fn dispatch<R: Approved>(
        &self,
        picker: &Picker<'_, R, impl Membership>,
        request: Client<'_, R>,
        body: &[u8],
        send: impl FnOnce(serde_json::Value),
    ) -> Result<(), Invalid> {
        if !self.login.matches(request.credential) {
            return Err(Invalid);
        }
        let reply = match serde_json::from_slice(body).map_err(|_| Invalid)? {
            FolderRequest::HostFolders(true) => serde_json::json!({
                "folders": self.choices.iter().map(|(name,_)| name).collect::<Vec<_>>()
            }),
            _ => return Err(Invalid),
        };
        picker.publish_folders(request, &self.choices, |_, _| {
            send(reply);
            Ok(())
        })
    }

    /// The host must independently authorize project access. The callback
    /// runs under both locks and must not re-enter the authority.
    pub(crate) fn bind<R: Approved>(
        &self,
        picker: &Picker<'_, R, impl Membership + Clone + Send + Sync + 'static>,
        request: Client<'_, R>,
        body: &[u8],
        bind: impl FnOnce(BoundFolder) -> Result<(), Invalid>,
    ) -> Result<(), Invalid> {
        if !self.login.matches(request.credential) {
            return Err(Invalid);
        }
        let FolderRequest::ChooseFolder(name) =
            serde_json::from_slice(body).map_err(|_| Invalid)?
        else {
            return Err(Invalid);
        };
        let (_, selected) = self
            .choices
            .iter()
            .find(|(allowed, _)| allowed == &name)
            .ok_or(Invalid)?;
        let login = request.credential.login();
        picker.publish_folders(request, &self.choices, |grant, protected| {
            bind(BoundFolder::pin(
                grant,
                protected,
                selected,
                login,
                picker.0.membership.clone(),
            )?)
        })
    }
}
