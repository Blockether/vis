//! Private, local session grants. The host supplies consent, live reviews and
//! frozen snapshots. No request can select a package, operation or executor.
use super::approval::{Cache, Current, Resource, Review};
use super::{Snapshot, denied, dispatch};
use crate::server::NativeRandom;
use std::{
    collections::BTreeMap,
    io,
    path::PathBuf,
    sync::{Arc, Mutex},
};
use vis_gateway_core::{membership::Actor, ports::Random};

const MAX_APPROVALS: usize = 64;

/// The only data discovery can return. Not a bearer credential.
#[derive(Clone)]
pub(super) struct Offer {
    pub id: String,
    pub provider: String,
    pub export: String,
    pub expires_at: u64,
}

/// Trusted host only. Each call needs fresh scratch and a pinned package tree.
type Freeze = Box<dyn Fn() -> io::Result<Snapshot> + Send + Sync>;

struct Registration {
    offer: Offer,
    gateway: String,
    subject: String,
    resource: Resource,
}

impl Registration {
    fn recipient(&self) -> Actor<'_> {
        Actor::User {
            audience: &self.gateway,
            subject: &self.subject,
        }
    }

    fn provider(&self) -> Actor<'_> {
        Actor::User {
            audience: &self.gateway,
            subject: &self.offer.provider,
        }
    }

    fn same_scope(&self, other: &Self) -> bool {
        self.recipient() == other.recipient()
            && self.resource == other.resource
            && self.provider() == other.provider()
            && self.offer.export == other.offer.export
    }
}

struct Active {
    cache: Mutex<Cache>,
    review: Review,
    freeze: Freeze,
}

struct Slot {
    registration: Arc<Registration>,
    active: Option<Arc<Active>>,
}

pub(super) struct Allowlist {
    entries: Mutex<BTreeMap<String, Slot>>,
    resources: PathBuf,
}

/// A pending consent is reserved before showing it and never reused.
pub(super) struct Consent<'a> {
    displayed: Current,
    generation: Generation<'a>,
}

struct Generation<'a> {
    list: &'a Allowlist,
    registration: Arc<Registration>,
}

impl Generation<'_> {
    fn pending(&self, slot: &Slot) -> bool {
        Arc::ptr_eq(&self.registration, &slot.registration) && slot.active.is_none()
    }
}

impl Drop for Generation<'_> {
    fn drop(&mut self) {
        let id = &self.registration.offer.id;
        if let Ok(mut entries) = self.list.entries.lock()
            && entries.get(id).is_some_and(|slot| self.pending(slot))
        {
            entries.remove(id);
        }
    }
}

impl Consent<'_> {
    pub(super) fn offer(&self) -> &Offer {
        &self.generation.registration.offer
    }

    /// The host must have obtained explicit consent to this displayed binding.
    /// A concurrent withdrawal removes this generation before it can activate.
    pub(super) fn approve(self, review: Review, freeze: Freeze) -> io::Result<Offer> {
        let Self {
            displayed,
            generation,
        } = self;
        let offer = &generation.registration.offer;
        let mut cache = Cache::default();
        cache.approve(displayed, offer.expires_at, &review)?;
        let mut entries = generation.list.entries.lock().map_err(|_| denied())?;
        let slot = entries
            .get_mut(&offer.id)
            .filter(|slot| generation.pending(slot))
            .ok_or_else(denied)?;
        slot.active = Some(Arc::new(Active {
            cache: Mutex::new(cache),
            review,
            freeze,
        }));
        Ok(offer.clone())
    }
}

impl Allowlist {
    pub(super) fn new(resources: PathBuf) -> Self {
        Self {
            entries: Mutex::default(),
            resources,
        }
    }

    pub(super) fn stage(&self, displayed: Current, expires_at: u64) -> io::Result<Consent<'_>> {
        let binding = displayed.local_session()?;
        let registration = Arc::new(Registration {
            offer: Offer {
                id: NativeRandom.uuid().ok_or_else(denied)?,
                provider: binding.permit.provider.1.clone(),
                export: binding.permit.export.clone(),
                expires_at: expires_at.min(binding.expires_at),
            },
            gateway: binding.permit.provider.0.clone(),
            subject: binding.subject.to_owned(),
            resource: binding.resource.clone(),
        });
        let mut entries = self.entries.lock().map_err(|_| denied())?;
        if entries.len() >= MAX_APPROVALS
            || entries.contains_key(&registration.offer.id)
            || entries
                .values()
                .any(|slot| slot.registration.same_scope(&registration))
        {
            return Err(denied());
        }
        entries.insert(
            registration.offer.id.clone(),
            Slot {
                registration: registration.clone(),
                active: None,
            },
        );
        Ok(Consent {
            displayed,
            generation: Generation {
                list: self,
                registration,
            },
        })
    }

    pub(super) fn discover(&self, actor: Actor<'_>, resource: &Resource) -> io::Result<Vec<Offer>> {
        let candidates: Vec<_> = self
            .entries
            .lock()
            .map_err(|_| denied())?
            .values()
            .filter(|slot| {
                slot.registration.recipient() == actor && slot.registration.resource == *resource
            })
            .filter_map(|slot| Some((slot.registration.clone(), slot.active.clone()?)))
            .collect();
        // Live review may consult the store. Never hold the registry lock across it.
        Ok(candidates
            .into_iter()
            .filter(|(_, active)| {
                active
                    .cache
                    .lock()
                    .is_ok_and(|cache| cache.live(&active.review))
            })
            .map(|(registration, _)| registration.offer.clone())
            .collect())
    }

    pub(super) async fn call(
        &self,
        actor: Actor<'_>,
        resource: &Resource,
        id: &str,
        raw: &[u8],
    ) -> io::Result<serde_json::Value> {
        let (registration, active) = {
            let entries = self.entries.lock().map_err(|_| denied())?;
            let slot = entries
                .get(id)
                .filter(|slot| {
                    slot.registration.recipient() == actor
                        && slot.registration.resource == *resource
                })
                .ok_or_else(denied)?;
            (
                slot.registration.clone(),
                slot.active.clone().ok_or_else(denied)?,
            )
        };
        let target = dispatch::Target {
            caller: actor,
            gateway: &registration.gateway,
            owner: &registration.offer.provider,
            export: &registration.offer.export,
        };
        let ready = {
            let cache = active.cache.lock().map_err(|_| denied())?;
            dispatch::admit(target, &cache, active.review.clone(), raw)?
        };
        let snapshot = (active.freeze)().map_err(|_| denied())?;
        ready
            .attach(&snapshot, &self.resources)?
            .dispatch()
            .await?
            .finish()
    }

    /// Only the authenticated provider may withdraw this exact generation. It
    /// can still be pending, or have a queued call or undelivered result.
    pub(super) fn revoke(&self, actor: Actor<'_>, resource: &Resource, id: &str) -> io::Result<()> {
        let mut entries = self.entries.lock().map_err(|_| denied())?;
        let slot = entries
            .get(id)
            .filter(|slot| {
                slot.registration.provider() == actor && slot.registration.resource == *resource
            })
            .ok_or_else(denied)?;
        if let Some(active) = &slot.active {
            active.cache.lock().map_err(|_| denied())?.revoke();
        }
        entries.remove(id);
        Ok(())
    }
}
