//! Private, same-gateway handoff only. Not a chat listener or a file reader.
//! The trusted Space host supplies current opaque admission stamps, not names
//! or client claims. It must revoke this window before changing the audience,
//! withdrawing a file, or losing read, publish or model disclosure permission.
use super::{
    Admissions, Client, Desk, IdentityId, Invalid, Origin, Right, Send, Sha256, SharedSpaceId,
};
use std::{
    collections::BTreeSet,
    num::NonZeroU64,
    sync::{RwLock, RwLockReadGuard},
};

use crate::store::project_admin::note_share::desk::chat_steering as chat;
type Stamp = [u8; 32];
pub(super) fn attachment(
    media: &str,
    bytes: &[u8],
) -> Result<vis_llm_providers::canonical::Content, Invalid> {
    use vis_llm_providers::canonical::Content;
    if media.len() > 127
        || !media
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"/.-+_".contains(&b))
        || bytes.is_empty()
        || bytes.len() > 1024 * 1024
    {
        return Err(Invalid);
    }
    let (kind, sub) = media.split_once('/').ok_or(Invalid)?;
    if sub.is_empty() || sub.contains('/') {
        return Err(Invalid);
    }
    if kind == "text" || matches!(media, "application/json" | "application/xml") {
        if bytes.len() > 64 * 1024 || bytes.contains(&0) {
            return Err(Invalid);
        }
        return Ok(Content::Text {
            text: std::str::from_utf8(bytes).map_err(|_| Invalid)?.to_owned(),
        });
    }
    let data = vis_contract::base64::base64_encode(bytes);
    Ok(match kind {
        "image" if crate::turns::image_bytes(media, &data) => Content::Image {
            url: format!("data:{media};base64,{data}").into(),
            detail: None,
        },
        "audio" => Content::Audio {
            media_type: media.into(),
            data: data.into(),
        },
        "video" => Content::Video {
            media_type: media.into(),
            data: data.into(),
        },
        "application" if media == "application/pdf" && bytes.starts_with(b"%PDF-") => {
            Content::Document {
                name: "attachment.pdf".into(),
                media_type: media.into(),
                data: data.into(),
            }
        }
        _ => return Err(Invalid),
    })
}
#[cfg(test)]
#[test]
fn selected_media_are_inline_never_host_references() {
    use vis_llm_providers::canonical::Content;
    for (mime, data) in [
        ("application/pdf", b"%PDF-1.7".as_slice()),
        ("image/png", b"\x89PNG\r\n\x1a\n"),
        ("audio/wav", b"RIFF"),
        ("video/mp4", b"video"),
    ] {
        let part = attachment(mime, data).unwrap();
        let encoded = vis_contract::base64::base64_encode(data);
        match part {
            Content::Image { url, .. } => {
                assert_eq!(url.as_ref(), format!("data:{mime};base64,{encoded}"))
            }
            Content::Audio { data, .. }
            | Content::Video { data, .. }
            | Content::Document { data, .. } => assert_eq!(data.as_ref(), encoded),
            _ => panic!("expected inline media"),
        }
    }
    assert!(attachment("application/pdf", b"/private").is_err());
    assert!(attachment("text/plain", b"a\0b").is_err());
    assert!(attachment("audio/invalid;param", b"x").is_err());
}

pub(crate) struct Member {
    pub human: IdentityId,
    pub stamp: Stamp,
}

/// One explicitly selected, already authorized Space copy. Never a source
/// attachment ID, filesystem path or a search through conversation history.
pub(crate) struct Selected<'a> {
    pub space: &'a SharedSpaceId,
    pub message: i64,
    pub original: &'a [Stamp],
    pub media_type: &'a str,
    pub bytes: &'a [u8],
}

pub(crate) enum Address<'a> {
    People,
    Session {
        session: &'a str,
        operation: [u8; 32],
        question: &'a str,
        selected: Option<Selected<'a>>,
    },
}

#[derive(Clone)]
pub(crate) struct Lease {
    gate: std::sync::Arc<RwLock<bool>>,
    id: Stamp,
}
impl Lease {
    pub(crate) fn new() -> Result<Self, Invalid> {
        let mut id = [0; 32];
        getrandom::fill(&mut id).map_err(|_| Invalid)?;
        Ok(Self {
            gate: std::sync::Arc::new(RwLock::new(true)),
            id,
        })
    }
    pub(crate) fn revoke(&self) -> Result<(), Invalid> {
        *self.gate.write().map_err(|_| Invalid)? = false;
        Ok(())
    }
}

// Only the live host can keep an explicit mention queued. Never retain the
// question or file here. A fresh lease cannot resurrect an old operation.
#[derive(Clone)]
struct Tracked {
    gate: std::sync::Weak<RwLock<bool>>,
    chat: Option<std::sync::Weak<chat::Access>>,
}
type Gates = std::collections::BTreeMap<(Stamp, Stamp), Tracked>;
#[derive(Default)]
pub(super) struct Pending(std::sync::Mutex<Gates>);
impl Pending {
    pub(super) fn track(&self, mention: &Mention) -> Result<(), Invalid> {
        let mut pending = self.0.lock().map_err(|_| Invalid)?;
        pending.retain(|_, gate| gate.gate.strong_count() != 0);
        pending.insert(
            (mention.scope, mention.digest),
            Tracked {
                gate: std::sync::Arc::downgrade(&mention.lease.gate),
                chat: mention.chat.as_ref().map(std::sync::Arc::downgrade),
            },
        );
        Ok(())
    }
    // Retire handles only after the ledger commit succeeds. A failed CAS must
    // not lose the window of a still-pending operation.
    pub(super) fn remaining(state: &super::State) -> BTreeSet<Stamp> {
        state
            .receipts
            .values()
            .filter(|r| r.phase == super::Phase::Pending)
            .map(|r| r.digest)
            .collect()
    }
    pub(super) fn retain(&self, scope: Stamp, remaining: &BTreeSet<Stamp>) -> Result<(), Invalid> {
        self.0
            .lock()
            .map_err(|_| Invalid)?
            .retain(|(key, digest), gate| {
                gate.gate.strong_count() != 0 && (*key != scope || remaining.contains(digest))
            });
        Ok(())
    }
    #[cfg(test)]
    pub(crate) fn count(&self) -> usize {
        self.0.lock().unwrap().len()
    }
    pub(super) fn prune(&self, scope: Stamp, state: &mut super::State) -> Result<(), Invalid> {
        let pending = self.0.lock().map_err(|_| Invalid)?.clone();
        let spaces: BTreeSet<_> = state
            .grants
            .iter()
            .filter(|grant| grant.space.is_some())
            .map(|g| g.revision)
            .collect();
        let mut removed = Vec::new();
        for (operation, receipt) in &state.receipts {
            if receipt.phase != super::Phase::Pending || !spaces.contains(&receipt.revision) {
                continue;
            }
            // Never wait behind a writer while already holding another read pin.
            let live = pending
                .get(&(scope, receipt.digest))
                .filter(|t| {
                    t.chat
                        .as_ref()
                        .is_none_or(|a| a.upgrade().is_some_and(|c| c.alive()))
                })
                .and_then(|t| t.gate.upgrade())
                .is_some_and(|gate| match gate.try_read() {
                    Ok(active) => *active,
                    Err(std::sync::TryLockError::WouldBlock) => true,
                    Err(std::sync::TryLockError::Poisoned(_)) => false,
                });
            if !live {
                removed.push(*operation)
            }
        }
        drop(pending);
        for operation in removed {
            state.withdraw(operation).ok_or(Invalid)?;
        }
        Ok(())
    }
}

pub(crate) struct Window<'a> {
    pub lease: Lease,
    pub gateway: IdentityId,
    pub space: &'a SharedSpaceId,
    pub epoch: NonZeroU64,
    pub sender: Member,
    pub owner: Member,
    pub audience: &'a [Stamp],
}

pub(crate) struct Mention {
    pub(super) chat: Option<std::sync::Arc<chat::Access>>,
    lease: Lease,
    scope: [u8; 32],
    sender: IdentityId,
    pub(super) revision: u64,
    origin: Origin,
    session: String,
    operation: [u8; 32],
    question: String,
    pub(super) audience: Vec<Stamp>,
    pub(super) file: Option<(String, vis_llm_providers::canonical::Content)>,
    digest: [u8; 32],
}

fn audience(stamps: &[Stamp]) -> Result<BTreeSet<Stamp>, Invalid> {
    let set: BTreeSet<_> = stamps.iter().copied().collect();
    if set.len() != stamps.len() || set.contains(&[0; 32]) {
        return Err(Invalid);
    }
    Ok(set)
}

impl<R: Admissions> Desk<'_, R> {
    /// Only a live selection by the authenticated author, never supplied bytes.
    pub(crate) fn address_chat(
        &mut self,
        client: &Client<'_, R>,
        selection: chat::Selection,
        session: &str,
        operation: Stamp,
        question: &str,
    ) -> Result<Mention, Invalid> {
        let (access, file) = selection.into_parts();
        let audience = access.audience();
        let people = access.people();
        let index = people
            .iter()
            .position(|id| *id == client.target.human)
            .ok_or(Invalid)?;
        let owner = people
            .iter()
            .position(|id| *id == self.access.owner.human)
            .ok_or(Invalid)?;
        let origin = Origin::Space(access.space().clone());
        let epoch = self.live(client, |live, state, person| {
            let _guard = live.pin_chat(&access, Some(client.credential))?;
            super::attachment::current(state, &access)?;
            Ok(live.current(person, &origin)?.epoch)
        })?;
        let window = Window {
            lease: Lease::new()?,
            gateway: client.target.gateway,
            space: access.space(),
            epoch,
            sender: Member {
                human: people[index],
                stamp: audience[index],
            },
            owner: Member {
                human: people[owner],
                stamp: audience[owner],
            },
            audience,
        };
        let selected = file.as_ref().map(|(message, file)| Selected {
            space: access.space(),
            message: *message,
            original: audience,
            media_type: &file.media_type,
            bytes: &file.bytes,
        });
        let mut mention = self
            .prepare(
                client,
                window,
                Address::Session {
                    session,
                    operation,
                    question,
                    selected,
                },
            )?
            .ok_or(Invalid)?;
        mention.chat = Some(std::sync::Arc::new(access));
        Ok(mention)
    }
    #[cfg(test)]
    pub(crate) fn address(
        &mut self,
        client: &Client<'_, R>,
        window: Window<'_>,
        address: Address<'_>,
    ) -> Result<Option<Mention>, Invalid> {
        self.prepare(client, window, address)
    }
    /// A structured action only. Never infer an address from text or a file.
    fn prepare(
        &mut self,
        client: &Client<'_, R>,
        window: Window<'_>,
        address: Address<'_>,
    ) -> Result<Option<Mention>, Invalid> {
        let Address::Session {
            session,
            operation,
            question,
            selected,
        } = address
        else {
            return Ok(None);
        };
        if !*window.lease.gate.read().map_err(|_| Invalid)? {
            return Err(Invalid);
        }
        let origin = Origin::Space(window.space.clone());
        if window.gateway != self.access.owner.gateway
            || window.owner.human != self.access.owner.human
            || window.sender.human != client.target.human
            || window.sender.stamp == window.owner.stamp
            || operation == [0; 32]
            || question.trim().is_empty()
        {
            return Err(Invalid);
        }
        let revision = self.live(client, |access, state, person| {
            let (revision, current) =
                access.require(state, person, session, &origin, Right::Send)?;
            (current.epoch == window.epoch)
                .then_some(revision)
                .ok_or(Invalid)
        })?;
        let recipients = audience(window.audience)?;
        if !recipients.contains(&window.sender.stamp) || !recipients.contains(&window.owner.stamp) {
            return Err(Invalid);
        }
        let mut hash = Sha256::new()
            .chain_update(b"vis:local-mention\0")
            .chain_update(window.lease.id)
            .chain_update(operation)
            .chain_update(window.sender.stamp)
            .chain_update(window.owner.stamp)
            .chain_update(Sha256::digest(question.as_bytes()));
        hash.update((recipients.len() as u64).to_be_bytes());
        for stamp in &recipients {
            hash.update(stamp)
        }
        let file = if let Some(file) = selected {
            if file.space != window.space
                || file.message <= 0
                || !recipients.is_subset(&audience(file.original)?)
            {
                return Err(Invalid);
            }
            let part = attachment(file.media_type, file.bytes)?;
            hash.update(file.message.to_be_bytes());
            hash.update(Sha256::digest(file.media_type.as_bytes()));
            hash.update(Sha256::digest(file.bytes));
            Some((file.media_type.to_owned(), part))
        } else {
            None
        };
        Ok(Some(Mention {
            chat: None,
            lease: window.lease,
            scope: self.ledger.scope(),
            sender: client.target.human,
            revision,
            origin,
            session: session.into(),
            operation,
            question: question.into(),
            audience: recipients.into_iter().collect(),
            file,
            digest: hash.finalize(),
        }))
    }
}
impl Mention {
    pub(crate) fn request(&self) -> Send<'_> {
        Send {
            session: &self.session,
            origin: &self.origin,
            operation: self.operation,
            text: &self.question,
            mention: Some(self),
        }
    }
}
impl<'s> Send<'s> {
    pub(super) fn chat<R: Admissions>(
        &self,
        live: &super::Live<'_, '_, R>,
        sender: Option<&Client<'_, R>>,
    ) -> Result<Option<chat::Pin<'s>>, Invalid> {
        self.mention
            .and_then(|m| m.chat.as_deref())
            .map(|c| live.pin_chat(c, sender.map(|s| s.credential)))
            .transpose()
    }
    pub(super) fn pin(&self) -> Result<Option<RwLockReadGuard<'_, bool>>, Invalid> {
        let Some(m) = self.mention else {
            return if matches!(self.origin, Origin::Direct) {
                Ok(None)
            } else {
                Err(Invalid)
            };
        };
        let guard = m.lease.gate.read().map_err(|_| Invalid)?;
        if !*guard {
            return Err(Invalid);
        }
        Ok(Some(guard))
    }
    pub(super) fn digest(
        &self,
        scope: [u8; 32],
        sender: IdentityId,
        revision: u64,
    ) -> Result<[u8; 32], Invalid> {
        let Some(m) = self.mention else {
            return matches!(self.origin, Origin::Direct)
                .then(|| Sha256::digest(self.text.as_bytes()))
                .ok_or(Invalid);
        };
        if m.scope != scope
            || m.sender != sender
            || m.revision != revision
            || m.session != self.session
            || m.origin != *self.origin
            || m.operation != self.operation
            || m.question != self.text
        {
            return Err(Invalid);
        }
        Ok(m.digest)
    }
}
