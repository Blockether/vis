//! A Council artifact describes bytes, never a path, session link or read grant.
//! Keep the snapshot independently of the source turn. A digest identifies only
//! the bytes; scope, publisher and revision belong to the publication, not the blob.

use crate::membership::Actor;
use std::num::NonZeroU64;
use vis_codec::etag::sha256;

/// Bound ingress before buffering. Larger attachments have no live-file fallback.
pub const MAX_BYTES: usize = 32 * 1024 * 1024;
const MAX_NAME: usize = 128;
const MAX_ID: usize = 256;
const MAX_MEDIA: usize = 127;

/// Trusted publication metadata, not a wire format. The media type and name
/// are display hints, not permission to render active content or open a file.
#[derive(Clone, PartialEq, Eq)]
pub struct Descriptor {
    digest: [u8; 32],
    size: usize,
    media_type: String,
    name: String,
    gateway: String,
    subject: String,
    revision: NonZeroU64,
}

impl std::fmt::Debug for Descriptor {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Descriptor").finish_non_exhaustive()
    }
}

impl Descriptor {
    /// SHA-256 of exactly the unencoded snapshot bytes.
    pub fn digest(&self) -> &[u8; 32] {
        &self.digest
    }
    pub fn size(&self) -> usize {
        self.size
    }
    pub fn media_type(&self) -> &str {
        &self.media_type
    }
    pub fn name(&self) -> &str {
        &self.name
    }
    pub fn publisher(&self) -> (&str, &str) {
        (&self.gateway, &self.subject)
    }
    pub fn revision(&self) -> NonZeroU64 {
        self.revision
    }

    /// Check both length and digest before accepting a blob for this revision.
    pub fn verifies(&self, bytes: &[u8]) -> bool {
        bytes.len() == self.size && sha256(bytes) == self.digest
    }
}

pub struct Snapshot {
    descriptor: Descriptor,
    bytes: Box<[u8]>,
}

impl std::fmt::Debug for Snapshot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Snapshot").finish_non_exhaustive()
    }
}

impl Snapshot {
    /// Start a named series. Supply the verified local user and target gateway,
    /// not publisher claims from an upload. Publication still needs a grant.
    pub fn first(
        gateway: &str,
        actor: Actor<'_>,
        name: &str,
        media_type: &str,
        bytes: &[u8],
    ) -> Option<Self> {
        let Actor::User { audience, subject } = actor else {
            return None;
        };
        if audience != gateway
            || !identity(gateway)
            || !identity(subject)
            || !safe_name(name)
            || !media(media_type)
            || bytes.len() > MAX_BYTES
        {
            return None;
        }
        Some(Self {
            descriptor: Descriptor {
                digest: sha256(bytes),
                size: bytes.len(),
                media_type: media_type.into(),
                name: name.into(),
                gateway: gateway.into(),
                subject: subject.into(),
                revision: NonZeroU64::MIN,
            },
            bytes: bytes.into(),
        })
    }

    /// Propose the successor without changing this revision. The store must
    /// compare the current head in the same scope before committing it.
    pub fn next(&self, actor: Actor<'_>, media_type: &str, bytes: &[u8]) -> Option<Self> {
        let previous = self.descriptor();
        if !matches!(actor, Actor::User { subject, .. } if subject == previous.subject) {
            return None;
        }
        let revision = previous.revision.checked_add(1)?;
        let mut next = Self::first(&previous.gateway, actor, &previous.name, media_type, bytes)?;
        next.descriptor.revision = revision;
        Some(next)
    }

    pub fn descriptor(&self) -> &Descriptor {
        &self.descriptor
    }
    pub fn bytes(&self) -> &[u8] {
        &self.bytes
    }
}

fn identity(id: &str) -> bool {
    (1..=MAX_ID).contains(&id.len()) && id.trim() == id && !id.chars().any(char::is_control)
}

// A portable display basename. Reject hidden names, path syntax, controls,
// trailing aliases and Windows devices even when followed by an extension.
fn safe_name(name: &str) -> bool {
    if !(1..=MAX_NAME).contains(&name.len())
        || name.starts_with([' ', '.'])
        || name.ends_with([' ', '.'])
        || !name
            .chars()
            .all(|c| c.is_alphabetic() || c.is_ascii_digit() || matches!(c, ' ' | '-' | '_' | '.'))
    {
        return false;
    }
    let stem = name
        .split('.')
        .next()
        .unwrap_or_default()
        .trim_end()
        .to_ascii_uppercase();
    !matches!(stem.as_str(), "CON" | "PRN" | "AUX" | "NUL")
        && !matches!(
            stem.as_bytes(),
            [b'C', b'O', b'M', b'0'..=b'9'] | [b'L', b'P', b'T', b'0'..=b'9']
        )
}

// Lowercase restricted type/subtype, without parameters or wildcards.
fn media(value: &str) -> bool {
    if value.len() > MAX_MEDIA {
        return false;
    }
    let Some((kind, subtype)) = value.split_once('/') else {
        return false;
    };
    [kind, subtype].into_iter().all(|part| {
        let alnum = |c: u8| c.is_ascii_lowercase() || c.is_ascii_digit();
        part.bytes().next().is_some_and(alnum)
            && part.bytes().all(|c| alnum(c) || b"!#$&^_.+-".contains(&c))
    })
}

#[cfg(test)]
mod tests;
