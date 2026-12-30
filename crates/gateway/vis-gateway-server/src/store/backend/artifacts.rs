//! Private, single-owner store worker. Serialize authority changes with these
//! calls, including synchronous delivery. No URL, digest or path is a grant.
use std::{
    num::NonZeroU64,
    path::Path,
    sync::{Arc, Mutex, MutexGuard},
};
use vis_gateway_core::{
    council::artifact::{Descriptor, MAX_BYTES, Snapshot},
    membership::Actor,
};
use vis_store::{Error, Result};
use vis_store_sqlite::artifacts::{Artifacts, Revision};

const _: () = assert!(MAX_BYTES == vis_store_sqlite::artifacts::MAX_BYTES);

fn revision<'a>(scope: &'a str, descriptor: &'a Descriptor) -> Revision<'a> {
    let (gateway, publisher) = descriptor.publisher();
    Revision {
        gateway,
        publisher,
        scope,
        name: descriptor.name(),
        revision: descriptor.revision(),
        media_type: descriptor.media_type(),
        digest: descriptor.digest(),
        size: descriptor.size(),
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::store) enum Action {
    Publish,
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "the desk dispatches by session")
    )]
    List,
    Fetch,
}

/// One trusted, attenuated resource row. For publication the source is the
/// selected snapshot. For list/fetch it is the published immutable revision,
/// never its author's original file. Never merge partial grants across rows.
#[derive(Clone)]
pub(in crate::store) struct Grant {
    pub subject: String,
    pub scope: String,
    pub membership: NonZeroU64,
    pub descriptor: Descriptor,
    pub source_read: bool,
    pub action: Action,
    pub expires_at: u64,
}

/// Verified credential and active membership in this exact scope. The host
/// supplies the allowed operation, not a verb copied from the request.
pub(in crate::store) struct Access<'a> {
    pub actor: Actor<'a>,
    pub scope: &'a str,
    pub membership: Option<NonZeroU64>,
    pub allowed: Action,
    pub expires_at: u64,
}

/// Single use. Bind pending work to this archive and authority generation.
pub(in crate::store) struct Request {
    generation: Arc<()>,
    subject: String,
    scope: String,
    membership: NonZeroU64,
    allowed: Action,
    expires_at: u64,
}

pub(in crate::store) struct Archive {
    #[cfg(all(unix, feature = "identity-bootstrap"))]
    projects: super::project::Projects,
    db: Artifacts,
    gateway: String,
    generation: Arc<()>,
    grants: Vec<Grant>,
    bindings: Vec<message::Binding>,
    handles: Arc<Mutex<bool>>,
}

fn denied() -> Error {
    Error::Invalid("Artifact access denied")
}

fn live(expires_at: u64) -> bool {
    let now = crate::server::wall_ms();
    now != 0 && now < expires_at
}

impl Archive {
    pub(in crate::store) fn open(private_dir: &Path, gateway: &str) -> Result<Self> {
        Ok(Self {
            #[cfg(all(unix, feature = "identity-bootstrap"))]
            projects: super::project::Projects::new(gateway),
            db: Artifacts::open(private_dir)?,
            gateway: gateway.into(),
            generation: Arc::new(()),
            grants: Vec::new(),
            bindings: Vec::new(),
            handles: Arc::new(Mutex::new(true)),
        })
    }

    /// Replace from trusted rows on every access change, including removal,
    /// rejoin and credential revocation. An unavailable snapshot means no grants.
    pub(in crate::store) fn replace(&mut self, grants: Vec<Grant>) {
        self.invalidate_handles();
        self.handles = Arc::new(Mutex::new(true));
        self.generation = Arc::new(());
        self.grants = grants;
        self.bindings.clear();
    }

    pub(in crate::store) fn admit(&self, access: Access<'_>) -> Result<Request> {
        let Actor::User { audience, subject } = access.actor else {
            return Err(denied());
        };
        if audience != self.gateway
            || !live(access.expires_at)
            || [subject, audience, access.scope].iter().any(|id| {
                id.is_empty()
                    || id.len() > 256
                    || id.trim() != *id
                    || id.chars().any(char::is_control)
            })
        {
            return Err(denied());
        }
        Ok(Request {
            generation: self.generation.clone(),
            subject: subject.into(),
            scope: access.scope.into(),
            membership: access.membership.ok_or_else(denied)?,
            allowed: access.allowed,
            expires_at: access.expires_at,
        })
    }

    fn matching<'a>(
        &'a self,
        request: &'a Request,
        action: Action,
    ) -> Result<impl Iterator<Item = &'a Grant>> {
        if !Arc::ptr_eq(&self.generation, &request.generation)
            || request.allowed != action
            || !live(request.expires_at)
        {
            return Err(denied());
        }
        Ok(self.grants.iter().filter(move |g| {
            let (gateway, publisher) = g.descriptor.publisher();
            gateway == self.gateway
                && (action != Action::Publish || publisher == request.subject)
                && g.subject == request.subject
                && g.scope == request.scope
                && g.membership == request.membership
                && g.source_read
                && g.action == action
                && live(g.expires_at)
        }))
    }

    fn deadline(&self, request: &Request, action: Action, descriptor: &Descriptor) -> Result<u64> {
        self.matching(request, action)?
            .find(|g| &g.descriptor == descriptor)
            .map(|g| g.expires_at.min(request.expires_at))
            .ok_or_else(denied)
    }

    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "the desk dispatches by session")
    )]
    pub(in crate::store) fn publish(
        &mut self,
        request: Request,
        snapshot: &Snapshot,
    ) -> Result<()> {
        let deadline = self.deadline(&request, Action::Publish, snapshot.descriptor())?;
        Ok(self.db.insert(
            revision(&request.scope, snapshot.descriptor()),
            snapshot.bytes(),
            || live(deadline),
        )?)
    }

    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "the desk dispatches by session")
    )]
    pub(in crate::store) fn list(
        &self,
        request: Request,
        deliver: impl FnOnce(Vec<Descriptor>),
    ) -> Result<()> {
        let mut visible = Vec::new();
        let mut deadline = request.expires_at;
        for grant in self.matching(&request, Action::List)? {
            if !visible.contains(&grant.descriptor)
                && self
                    .db
                    .contains(revision(&request.scope, &grant.descriptor))?
            {
                visible.push(grant.descriptor.clone());
                deadline = deadline.min(grant.expires_at);
            }
        }
        if !live(deadline) {
            return Err(denied());
        }
        deliver(visible);
        Ok(())
    }

    #[cfg(test)]
    pub(in crate::store) fn fetch(
        &self,
        request: Request,
        descriptor: &Descriptor,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let deadline = self.deadline(&request, Action::Fetch, descriptor)?;
        let bytes = self
            .db
            .read(revision(&request.scope, descriptor))?
            .ok_or_else(denied)?;
        if !live(deadline) {
            return Err(denied());
        }
        deliver(bytes);
        Ok(())
    }
}

/// An opaque local reference, never a path or a bearer grant. Its random
/// identity binds a single immutable descriptor and both current fetch rights.
#[derive(Clone)]
pub(crate) struct Handle(Arc<Reference>);

struct Reference {
    token: String,
    descriptor: Descriptor,
    caller: String,
    provider: String,
    scope: String,
    expires_at: u64,
    active: Arc<Mutex<bool>>,
}

impl PartialEq for Handle {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}
impl Eq for Handle {}

impl Handle {
    pub(crate) fn token(&self) -> &str {
        &self.0.token
    }
    pub(crate) fn matches(&self, gateway: &str, caller: &str, provider: &str, scope: &str) -> bool {
        let r = &self.0;
        r.descriptor.publisher().0 == gateway
            && r.caller == caller
            && r.provider == provider
            && r.scope == scope
    }
    /// Keep the fence through spawn, each nonblocking write and result delivery.
    pub(crate) fn guard(&self) -> Option<MutexGuard<'_, bool>> {
        let active = self.0.active.try_lock().ok()?;
        (*active && live(self.0.expires_at)).then_some(active)
    }
}

impl Archive {
    fn invalidate_handles(&self) {
        *self
            .handles
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = false;
    }

    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "the desk dispatches by session")
    )]
    pub(in crate::store) fn handle(
        &self,
        caller: Request,
        provider: Request,
        descriptor: &Descriptor,
    ) -> Result<Handle> {
        use vis_gateway_core::ports::Random;
        let expires_at = self
            .deadline(&caller, Action::Fetch, descriptor)?
            .min(self.deadline(&provider, Action::Fetch, descriptor)?);
        if caller.scope != provider.scope
            || self.db.read(revision(&caller.scope, descriptor))?.is_none()
            || !live(expires_at)
        {
            return Err(denied());
        }
        Ok(Handle(Arc::new(Reference {
            token: crate::server::NativeRandom.uuid().ok_or_else(denied)?,
            descriptor: descriptor.clone(),
            caller: caller.subject,
            provider: provider.subject,
            scope: caller.scope,
            expires_at,
            active: self.handles.clone(),
        })))
    }
}

impl Drop for Archive {
    fn drop(&mut self) {
        self.invalidate_handles();
    }
}

#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(in crate::store) mod host;
pub(in crate::store) mod message;

#[cfg(test)]
mod tests;
