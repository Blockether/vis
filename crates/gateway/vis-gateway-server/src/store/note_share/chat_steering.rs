//! Private Space selection only. No chat listener or HTTP entry point.
use super::{
    Desk,
    chat::{self, Room},
};
use crate::client_proof::{
    authority::Client,
    credentials::{Credential, Login},
    session::steering::Admissions,
};
use std::sync::{Arc, Weak};
use vis_codec::{
    id::SharedSpaceId,
    lock::{Guard, Lock},
};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_store_sqlite::{SqliteStore, spaces::chat::File};

type Stamp = [u8; 32];
pub(crate) fn audience_id(stamps: &[Stamp]) -> Stamp {
    chat::digest(&[&stamps.concat()])
}
pub(crate) struct Selection {
    access: Access,
    file: Option<(i64, File)>,
}
impl Selection {
    pub(crate) fn access(&self) -> &Access {
        &self.access
    }
    pub(crate) fn into_parts(self) -> (Access, Option<(i64, File)>) {
        (self.access, self.file)
    }
}

// Only the store desk mutates these fences. Keep no bytes or login ticket.
// A synchronous handoff holds the same guard as withdrawal and shutdown.
#[derive(Default)]
pub(super) struct Fences(std::collections::BTreeMap<(String, Option<i64>), Gate>);
#[derive(PartialEq, Eq)]
enum Source {
    Direct(String),
    Linked(String),
}
struct Gate {
    source: Source,
    people: Vec<IdentityId>,
    live: Weak<Lock<bool>>,
    lifetime: Arc<()>,
}
impl Fences {
    fn register(
        &mut self,
        room: &chat::Channel,
        id: Option<i64>,
    ) -> Result<Arc<Lock<bool>>, Invalid> {
        let source = match (&room.local, &room.link) {
            (Some(local), None) => Source::Direct(local.clone()),
            (None, Some(link)) => Source::Linked(link.session.clone()),
            _ => return Err(Invalid),
        };
        self.0.retain(|_, g| g.live.strong_count() > 0);
        let key = (room.space.as_str().to_owned(), id);
        if let Some(gate) = self.0.get(&key) {
            if gate.source != source || gate.people != room.people {
                return Err(Invalid);
            }
            if let Some(live) = gate.live.upgrade() {
                return Ok(live);
            }
        }
        let live = Arc::new(Lock::new(true));
        self.0.insert(
            key,
            Gate {
                source,
                people: room.people.clone(),
                lifetime: Arc::new(()),
                live: Arc::downgrade(&live),
            },
        );
        Ok(live)
    }
    pub(super) fn retire(&mut self, session: &str) {
        self.drain(|g| matches!(&g.source,Source::Linked(id) if id==session));
    }
    pub(super) fn forget(&mut self, person: IdentityId) {
        self.drain(|g| g.people.contains(&person));
    }
    fn drain(&mut self, retire: impl Fn(&Gate) -> bool) {
        self.0.retain(|_, g| {
            if !retire(g) {
                return true;
            }
            if let Some(live) = g.live.upgrade() {
                *live.lock() = false;
            }
            false
        });
    }
    fn withdraw<T, E>(
        &mut self,
        space: &SharedSpaceId,
        id: i64,
        remove: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        let key = (space.as_str().to_owned(), Some(id));
        let live = self.0.get(&key).and_then(|g| g.live.upgrade());
        let guard = live.as_ref().map(|g| g.lock());
        let result = remove()?;
        if let Some(mut active) = guard {
            *active = false;
        }
        self.0.remove(&key);
        Ok(result)
    }
}
impl Drop for Fences {
    fn drop(&mut self) {
        for gate in self.0.values() {
            if let Some(live) = gate.live.upgrade() {
                *live.lock() = false;
            }
        }
    }
}

pub(crate) struct Pin<'a> {
    _message: Guard<'a, bool>,
    _local: Option<vis_store_sqlite::steering::SpacePin<'a>>,
}
pub(crate) struct Access {
    local: Option<vis_store_sqlite::steering::SpaceLease>,
    main: SqliteStore,
    room: chat::Channel,
    login: Login,
    admissions: Vec<Stamp>,
    epoch: u64,
    gate: Arc<Lock<bool>>,
    message: Option<i64>,
}
impl Access {
    pub(crate) fn audience(&self) -> &[Stamp] {
        &self.room.audience
    }
    pub(crate) fn people(&self) -> &[IdentityId] {
        &self.room.people
    }
    pub(crate) fn space(&self) -> &SharedSpaceId {
        &self.room.space
    }
    pub(crate) fn retired(&self) -> bool {
        self.local
            .as_ref()
            .is_none_or(vis_store_sqlite::steering::SpaceLease::retired)
    }
    pub(crate) fn alive(&self) -> bool {
        self.hold().is_ok()
    }
    fn live(&self) -> bool {
        self.room
            .link
            .as_ref()
            .is_none_or(|link| crate::host::project_work::accepts(&link.session, self.epoch))
            && self.room.live(&self.main)
    }
    // Called with authority and project fences held. Never take them recursively.
    pub(crate) fn pin(
        &self,
        admissions: &[Stamp],
        sender: Option<&Credential>,
    ) -> Result<Pin<'_>, Invalid> {
        if self.admissions != admissions || sender.is_some_and(|c| !self.login.matches(c)) {
            return Err(Invalid);
        }
        self.hold()
    }
    fn hold(&self) -> Result<Pin<'_>, Invalid> {
        let guard = self.gate.lock();
        let local = self
            .local
            .as_ref()
            .map(|l| l.pin())
            .transpose()
            .map_err(|_| Invalid)?;
        if !*guard || !self.live() {
            return Err(Invalid);
        }
        Ok(Pin {
            _message: guard,
            _local: local,
        })
    }
}
fn stamps(room: &Room, admissions: [Stamp; 2]) -> [Stamp; 2] {
    std::array::from_fn(|i| {
        chat::digest(&[
            room.people[i].as_bytes(),
            &admissions[i],
            &room.generations[i].to_le_bytes(),
        ])
    })
}
impl Desk {
    /// The caller holds the authority and project fences. Direct sharing changes
    /// require the same desk; pin local navigation through the final handoff.
    pub(crate) fn worker_origins<T>(
        &mut self,
        registry: &impl Admissions,
        gateway: IdentityId,
        owner: IdentityId,
        include: impl Fn(&SharedSpaceId, &[IdentityId], &[Stamp]) -> bool,
        deliver: impl FnOnce(&[SharedSpaceId]) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        if self.host.id() != gateway {
            return Err(Invalid);
        }
        let mut selected = std::collections::BTreeMap::new();
        for room in self.direct(registry, owner, None)? {
            if !include(&room.space, &room.people, &room.audience) {
                continue;
            }
            let local = room.local.clone().ok_or(Invalid)?;
            let lease = vis_store_sqlite::steering::SpaceLease::capture(&self.main, &local)
                .map_err(|_| Invalid)?;
            if selected.insert(local, (room, lease)).is_some() {
                return Err(Invalid);
            }
        }
        let _pins = selected
            .values()
            .map(|(_, lease)| lease.pin().map_err(|_| Invalid))
            .collect::<Result<Vec<_>, _>>()?;
        let mut origins = Vec::new();
        for (room, _) in selected.values() {
            if !room.live(&self.main) {
                return Err(Invalid);
            }
            origins.push(room.space.clone());
        }
        origins.sort();
        deliver(&origins)
    }

    // Serialize the audience change with all synchronous handoffs for this
    // local Space. Regranting access must not revive an old selection.
    pub(super) fn change_direct(
        &mut self,
        local: &str,
        owner: &Stamp,
        person: IdentityId,
        admission: &Stamp,
        allow: bool,
    ) -> vis_store_sqlite::Result<()> {
        self.steering
            .drain(|g| matches!(&g.source,Source::Direct(id) if id==local));
        if allow {
            self.spaces
                .direct_grant(local, owner, person.as_bytes(), admission)
        } else {
            self.spaces
                .direct_revoke(local, owner, person.as_bytes(), admission)
        }
    }
    #[cfg(test)]
    pub(crate) fn share_fixture(
        &mut self,
        local: &str,
        person: IdentityId,
        admission: Stamp,
    ) -> SharedSpaceId {
        self.change_direct(local, &[0; 32], person, &admission, true)
            .unwrap();
        self.spaces
            .direct_rooms()
            .unwrap()
            .into_iter()
            .find(|room| room.local == local)
            .unwrap()
            .space
    }
    #[cfg(test)]
    pub(crate) fn unshare_fixture(&mut self, local: &str, person: IdentityId, admission: Stamp) {
        self.change_direct(local, &[0; 32], person, &admission, false)
            .unwrap();
    }
    #[cfg(test)]
    pub(crate) fn post_fixture(
        &mut self,
        space: &SharedSpaceId,
        audience: Vec<Stamp>,
        author: Stamp,
        key: u8,
        contents: &str,
    ) -> i64 {
        self.spaces
            .chat_post(
                space,
                &vis_store_sqlite::spaces::chat::Post {
                    key: [key; 32],
                    author,
                    sender: "Participant".into(),
                    audience,
                    sent_at: 1,
                    file: File {
                        name: "notes.txt".into(),
                        media_type: "text/plain".into(),
                        bytes: contents.as_bytes().to_vec(),
                    },
                },
            )
            .unwrap()
    }
    pub(super) fn withdraw_file(
        &mut self,
        space: &SharedSpaceId,
        author: &Stamp,
        id: i64,
    ) -> vis_store_sqlite::Result<()> {
        self.steering
            .withdraw(space, id, || self.spaces.chat_withdraw(space, author, id))
    }
    #[cfg(test)]
    pub(crate) fn withdraw_fixture(&mut self, space: &SharedSpaceId, author: Stamp, id: i64) {
        self.chat.invalidate();
        self.withdraw_file(space, &author, id).unwrap();
    }
    /// Direct Space sharing is the default. A denied selection never tries a link.
    pub(crate) fn select_for_session<R: Admissions>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        message: Option<i64>,
    ) -> Result<Selection, Invalid> {
        self.select(client, space, message, None)
    }
    pub(crate) fn select_linked<R: Admissions>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        message: Option<i64>,
    ) -> Result<Selection, Invalid> {
        if client.target.gateway != self.host.id() {
            return Err(Invalid);
        }
        let mut ids = self.links().filter(|(sid, person)| {
            (client.target.human == self.owner.id() || client.target.human == person.id())
                && self.space(sid).is_ok_and(|s| s == space.as_str())
        });
        let link = ids.next().ok_or(Invalid)?.0.to_owned();
        if ids.next().is_some() {
            return Err(Invalid);
        }
        drop(ids);
        let room = self.room(client, &link).map_err(|_| Invalid)?;
        if room.space != *space {
            return Err(Invalid);
        }
        self.select(client, space, message, Some(room))
    }
    /// Expires even if the same audience rejoins before the next request.
    /// A policy check may already hold the message lock; never reacquire it.
    pub(crate) fn continuity(&self, access: &Access) -> Result<Weak<()>, Invalid> {
        if access.message.is_some() || !self.owns_selection(access) {
            return Err(Invalid);
        }
        let gate = self
            .steering
            .0
            .get(&(access.space().as_str().to_owned(), None))
            .ok_or(Invalid)?;
        Ok(Arc::downgrade(&gate.lifetime))
    }
    pub(crate) fn owns_selection(&self, access: &Access) -> bool {
        self.steering
            .0
            .get(&(access.space().as_str().to_owned(), access.message))
            .and_then(|gate| gate.live.upgrade())
            .is_some_and(|gate| Arc::ptr_eq(&gate, &access.gate))
    }
    /// The caller holds the access pin. Do not reacquire its locks here.
    pub(crate) fn record(
        &mut self,
        publication: crate::client_proof::session::steering::executor::Publication<'_>,
        current: &dyn Fn() -> bool,
    ) -> Result<(), Invalid> {
        let (access, post) = publication.into_parts();
        if !self.owns_selection(access) {
            return Err(Invalid);
        }
        self.spaces
            .append_approved(access.space(), post, current)
            .map_err(|_| Invalid)?;
        Ok(())
    }
    /// A private projection. Do not resolve a viewer from a supplied name or stamp.
    pub(crate) fn steering_history<R: Admissions>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        after: i64,
    ) -> Result<Vec<vis_store_sqlite::spaces::chat::agent::Entry>, Invalid> {
        if after < 0 {
            return Err(Invalid);
        }
        self.with_reader(
            client,
            space,
            |db, stamp| db.private_history(space, stamp, after),
            std::convert::identity,
        )
    }
    /// Only the Space copy, under the same current audience checks as history.
    pub(crate) fn result_file<R: Admissions, T>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        agent: &Stamp,
        message: i64,
        index: usize,
        handoff: impl FnOnce(File) -> T,
    ) -> Result<T, Invalid> {
        self.with_reader(
            client,
            space,
            |db, stamp| db.approved_file(space, stamp, agent, message, index),
            handoff,
        )
    }
    fn with_reader<R: Admissions, T, U>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        read: impl FnOnce(&mut vis_store_sqlite::spaces::Spaces, &Stamp) -> vis_store_sqlite::Result<T>,
        handoff: impl FnOnce(T) -> U,
    ) -> Result<U, Invalid> {
        let (access, _) = self.select_for_session(client, space, None)?.into_parts();
        client.authority.interactive_registry(
            client.credential,
            client.target,
            client.parties,
            |proof, registry| {
                let admissions = access
                    .people()
                    .iter()
                    .map(|id| {
                        registry
                            .admission(self.host.id(), *id)
                            .map(|(person, _)| person.admission)
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let index = access
                    .people()
                    .iter()
                    .position(|p| *p == client.target.human)
                    .ok_or(Invalid)?;
                crate::host::hand_over(|| {
                    let _pin = access.pin(&admissions, Some(client.credential))?;
                    let entries =
                        read(&mut self.spaces, &access.audience()[index]).map_err(|_| Invalid)?;
                    proof.current().then(|| handoff(entries)).ok_or(Invalid)
                })
            },
        )
    }
    fn select<R: Admissions>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        message: Option<i64>,
        link: Option<Room>,
    ) -> Result<Selection, Invalid> {
        let gateway = self.host.id();
        if client.target.gateway != gateway || message.is_some_and(|id| id <= 0) {
            return Err(Invalid);
        }
        client.authority.interactive_registry(
            client.credential,
            client.target,
            client.parties,
            |proof, registry| {
                let admission = |id| {
                    let (person, _) = registry.admission(gateway, id)?;
                    if person.role == vis_gateway_core::membership::Role::Guest {
                        return Err(Invalid);
                    }
                    Ok(person.admission)
                };
                let room = if let Some(link) = link {
                    let audience = stamps(
                        &link,
                        [admission(link.people[0])?, admission(link.people[1])?],
                    );
                    chat::Channel {
                        local: None,
                        name: String::new(),
                        people: link.people.to_vec(),
                        audience: audience.to_vec(),
                        space: link.space.clone(),
                        link: Some(link),
                    }
                } else {
                    let mut channels = self.direct(
                        registry,
                        client.target.human,
                        Some(&space.as_str().to_owned()),
                    )?;
                    if channels.len() != 1 {
                        return Err(Invalid);
                    }
                    channels.pop().ok_or(Invalid)?
                };
                let local = room
                    .local
                    .as_deref()
                    .map(|id| vis_store_sqlite::steering::SpaceLease::capture(&self.main, id))
                    .transpose()
                    .map_err(|_| Invalid)?;
                let admissions = room
                    .people
                    .iter()
                    .copied()
                    .map(admission)
                    .collect::<Result<Vec<_>, _>>()?;
                let index = room
                    .people
                    .iter()
                    .position(|p| *p == client.target.human)
                    .ok_or(Invalid)?;
                let audience = &room.audience;
                let file = if let Some(id) = message {
                    let author = &audience[index];
                    let rows = self
                        .spaces
                        .chat_history(space, author, id - 1)
                        .map_err(|_| Invalid)?;
                    let row = rows
                        .first()
                        .filter(|m| m.id == id && m.mine)
                        .ok_or(Invalid)?;
                    if row.file.as_ref().is_none_or(|f| f.size > 1024 * 1024) {
                        return Err(Invalid);
                    }
                    let selected = self
                        .spaces
                        .chat_open(space, author, id)
                        .map_err(|_| Invalid)?;
                    for viewer in audience.iter().filter(|v| *v != author) {
                        if self
                            .spaces
                            .chat_open(space, viewer, id)
                            .map_err(|_| Invalid)?
                            != selected
                        {
                            return Err(Invalid);
                        }
                    }
                    Some((id, selected))
                } else {
                    None
                };
                let gate = self.steering.register(&room, message)?;
                let access = Access {
                    local,
                    main: self.main.share(),
                    epoch: room
                        .link
                        .as_ref()
                        .map_or(0, |l| crate::host::project_work::generation(&l.session)),
                    room,
                    login: client.credential.login(),
                    admissions,
                    gate,
                    message,
                };
                crate::host::hand_over(|| {
                    if !access.alive() || !proof.current() {
                        return Err(Invalid);
                    }
                    Ok(Selection { access, file })
                })
            },
        )
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    fn register(fences: &mut Fences, space: &SharedSpaceId, session: &str) -> Arc<Lock<bool>> {
        let live = Arc::new(Lock::new(true));
        fences.0.insert(
            (space.as_str().into(), Some(7)),
            Gate {
                source: Source::Linked(session.into()),
                people: Vec::new(),
                lifetime: Arc::new(()),
                live: Arc::downgrade(&live),
            },
        );
        live
    }
    #[test]
    fn withdrawal_is_local_and_shutdown_drains_handoffs() {
        let first = SharedSpaceId::parse("space:0123456789abcdef0123456789abcdef").unwrap();
        let second = SharedSpaceId::parse("space:1123456789abcdef0123456789abcdef").unwrap();
        let mut fences = Fences::default();
        let a = register(&mut fences, &first, "first");
        let b = register(&mut fences, &second, "second");
        assert!(fences.withdraw(&first, 7, || Err::<(), _>(())).is_err());
        assert!(*a.lock());
        fences.withdraw(&first, 7, || Ok::<_, ()>(())).unwrap();
        assert!(!*a.lock());
        fences.retire("first");
        let handoff = b.lock();
        assert!(*handoff);
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::scope(|s| {
            s.spawn(move || {
                tx.send(()).unwrap();
                drop(fences);
                tx.send(()).unwrap();
            });
            rx.recv().unwrap();
            assert!(rx.try_recv().is_err());
            drop(handoff);
            rx.recv().unwrap();
        });
        assert!(!*b.lock());
    }
}
