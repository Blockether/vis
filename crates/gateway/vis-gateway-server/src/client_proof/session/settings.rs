//! Private host only. Preferences can veto features, never authorize use.
//! No federation, shared Space, provider, tool or isolation controls here.
use super::{Approved, Credential, Invalid, Parties, Sessions, Target};
use vis_store::Settings;
pub use vis_store_sqlite::ownership::session::settings::Resource;
use vis_store_sqlite::ownership::session::settings::{Delta, Layers};

/// The host and the exact resource grant must each allow a feature. Execution
/// still requires live authorization and OS isolation at the point of use.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Features {
    pub bash: bool,
    pub audio_transcribe_attachments: bool,
}

pub struct Bounds {
    pub host: Features,
    pub grant: Features,
    pub isolated: bool,
    /// Global and authored project preferences. Exclude the local overlay.
    pub inherited: Features,
}

/// Trusted host only. Serialize policy, grants and the pinned project overlay
/// with dispatch. Reject stale or missing pins and check read vs edit rights.
/// Never resolve an overlay path from peer input or an untrusted project root.
pub trait Policy {
    fn bounds(
        &self,
        actor: Target,
        resource: Resource<'_>,
        project: Option<&str>,
        space: Option<&str>,
        editing: bool,
    ) -> Result<Bounds, Invalid>;
    /// Pin the existing overlay exclusively to this gateway, owner and project.
    /// Reject shared backing files, aliases, stale pins and unresolved identity.
    fn pin(&self, actor: Target, project: &str) -> Result<Box<dyn Overlay + '_>, Invalid>;
}

/// Hold the same verified file identity and revision until drop. Never reopen
/// by path. Fail closed if exclusivity or identity changes before commit.
pub trait Overlay {
    fn toggles(&self) -> Result<Settings, Invalid>;
    /// Atomically apply the entire delta to the named toggles only.
    /// Preserve all other values. On error leave the overlay unchanged.
    fn update(&mut self, changes: &Delta) -> Result<(), Invalid>;
}

pub enum Request<'a> {
    /// API overrides apply to this result only. No reset of stored restrictions.
    Effective(&'a Settings),
    /// Single or batch. None means inherit. Unknown keys fail even on reset.
    Edit(&'a Delta),
}

impl std::fmt::Debug for Bounds {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Bounds(..)")
    }
}

impl std::fmt::Debug for Request<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Request(..)")
    }
}

fn preference(layer: &Settings, key: &str) -> Result<Option<bool>, Invalid> {
    layer
        .get(key)
        .map(|v| v.as_bool().ok_or(Invalid))
        .transpose()
}

fn resolve(
    bounds: &Bounds,
    overlay: &Settings,
    resource: Resource<'_>,
    layers: &Layers,
    request: &Request<'_>,
) -> Result<Features, Invalid> {
    const BASH: &str = "bash";
    const AUDIO: &str = "audio_transcribe_attachments";
    let known = |key: &str| matches!(key, BASH | AUDIO);
    let mut own = if matches!(resource, Resource::Project(_)) {
        overlay.clone()
    } else {
        layers.own.clone()
    };
    match request {
        Request::Edit(changes) => {
            if changes.is_empty() || changes.len() > 2 {
                return Err(Invalid);
            }
            for (index, (key, value)) in changes.iter().enumerate() {
                if !known(key) || changes[..index].iter().any(|(other, _)| other == key) {
                    return Err(Invalid);
                }
                if let Some(value) = value {
                    own.insert(key.clone(), value.clone());
                } else {
                    own.remove(key);
                }
            }
        }
        Request::Effective(api) if api.keys().any(|key| !known(key)) => return Err(Invalid),
        Request::Effective(_) => {}
    }
    let feature = |key: &str, allowed: bool, mut inherited: bool| -> Result<bool, Invalid> {
        if !matches!(resource, Resource::Project(_)) {
            inherited &= preference(overlay, key)?.unwrap_or(true);
        }
        inherited &= preference(&layers.inherited, key)?.unwrap_or(true);
        let requested = preference(&own, key)?.unwrap_or(true);
        let ceiling = bounds.isolated && allowed && inherited;
        let effective = ceiling && requested;
        match request {
            Request::Edit(changes) => {
                if changes.iter().any(|(k, _)| k == key) && requested && !ceiling {
                    return Err(Invalid);
                }
                Ok(effective)
            }
            Request::Effective(api) => match preference(api, key)? {
                Some(true) if !effective => Err(Invalid),
                Some(value) => Ok(value),
                None => Ok(effective),
            },
        }
    };
    Ok(Features {
        bash: feature(
            BASH,
            bounds.host.bash && bounds.grant.bash,
            bounds.inherited.bash,
        )?,
        audio_transcribe_attachments: feature(
            AUDIO,
            bounds.host.audio_transcribe_attachments && bounds.grant.audio_transcribe_attachments,
            bounds.inherited.audio_transcribe_attachments,
        )?,
    })
}

impl<R: Approved> Sessions<'_, R> {
    pub fn settings(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        policy: &dyn Policy,
        resource: Resource<'_>,
        request: Request<'_>,
    ) -> Result<Features, Invalid> {
        self.authority
            .interactive(credential, target, parties, |proof| {
                let actor = proof.target();
                self.binding(actor)?
                    .private_settings(self.store, resource, |layers| {
                        let denied = vis_store::Error::Invalid("private settings denied");
                        let bounds = policy
                            .bounds(
                                actor,
                                resource,
                                layers.project.as_deref(),
                                layers.space.as_deref(),
                                matches!(request, Request::Edit(_)),
                            )
                            .map_err(|_| vis_store::Error::Invalid("no settings grant"))?;
                        let mut pin = layers
                            .project
                            .as_deref()
                            .map(|id| policy.pin(actor, id))
                            .transpose()
                            .map_err(|_| vis_store::Error::Invalid("overlay not exclusive"))?;
                        let overlay = pin
                            .as_ref()
                            .map(|guard| guard.toggles())
                            .transpose()
                            .map_err(|_| vis_store::Error::Invalid("overlay unavailable"))?
                            .unwrap_or_default();
                        let effective = resolve(&bounds, &overlay, resource, layers, &request)
                            .map_err(|_| vis_store::Error::Invalid("invalid preference"))?;
                        if !proof.current() {
                            return Err(denied);
                        }
                        let delta = match request {
                            Request::Effective(_) => vec![],
                            Request::Edit(changes) => match resource {
                                Resource::Project(_) => {
                                    pin.as_mut()
                                        .ok_or(vis_store::Error::Invalid("missing pin"))?
                                        .update(changes)
                                        .map_err(|_| denied)?;
                                    vec![]
                                }
                                _ => changes.clone(),
                            },
                        };
                        Ok((effective, delta))
                    })
                    .map_err(|_| Invalid)
            })?
    }
}
