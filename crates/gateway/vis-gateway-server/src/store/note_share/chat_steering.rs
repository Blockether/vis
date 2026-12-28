//! Private linked-room selection only. No chat listener or HTTP entry point.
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
pub(crate) struct Selection {
    access: Access,
    file: Option<(i64, File)>,
}
impl Selection {
    pub(crate) fn into_parts(self) -> (Access, Option<(i64, File)>) {
        (self.access, self.file)
    }
}

// Only the store desk mutates these fences. Keep no bytes or login ticket.
// A synchronous handoff holds the same guard as withdrawal and shutdown.
#[derive(Default)]
pub(super) struct Fences(std::collections::BTreeMap<(String, Option<i64>), Gate>);
struct Gate {
    session: String,
    live: Weak<Lock<bool>>,
}
impl Fences {
    fn register(&mut self, room: &Room, id: Option<i64>) -> Result<Arc<Lock<bool>>, Invalid> {
        self.0.retain(|_, g| g.live.strong_count() > 0);
        let key = (room.space.as_str().to_owned(), id);
        if let Some(gate) = self.0.get(&key) {
            if gate.session != room.session {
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
                session: room.session.clone(),
                live: Arc::downgrade(&live),
            },
        );
        Ok(live)
    }
    pub(super) fn retire(&mut self, session: &str) {
        self.0.retain(|_, g| {
            if g.session != session {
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

pub(crate) struct Access {
    main: SqliteStore,
    room: Room,
    login: Login,
    admissions: [Stamp; 2],
    audience: [Stamp; 2],
    epoch: u64,
    gate: Arc<Lock<bool>>,
}
impl Access {
    pub(crate) fn audience(&self) -> &[Stamp; 2] {
        &self.audience
    }
    pub(crate) fn people(&self) -> [IdentityId; 2] {
        self.room.people
    }
    pub(crate) fn space(&self) -> &SharedSpaceId {
        &self.room.space
    }
    pub(crate) fn alive(&self) -> bool {
        *self.gate.lock() && self.live()
    }
    fn live(&self) -> bool {
        crate::host::project_work::accepts(&self.room.session, self.epoch)
            && self.room.live(&self.main)
    }
    // Called with authority and project fences held. Never take them recursively.
    pub(crate) fn pin(
        &self,
        admissions: [Stamp; 2],
        sender: Option<&Credential>,
    ) -> Result<Guard<'_, bool>, Invalid> {
        if self.admissions != admissions || sender.is_some_and(|c| !self.login.matches(c)) {
            return Err(Invalid);
        }
        let guard = self.gate.lock();
        if !*guard || !self.live() {
            return Err(Invalid);
        }
        Ok(guard)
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
    #[cfg(test)]
    pub(crate) fn post_fixture(
        &mut self,
        space: &SharedSpaceId,
        audience: Vec<Stamp>,
        author: Stamp,
        key: u8,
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
                        bytes: b"Four items".to_vec(),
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
    /// A message number is meaningful only in this exact joined room. Never
    /// accept a personal attachment reference, supplied audience or file bytes.
    pub(crate) fn select_for_session<R: Admissions>(
        &mut self,
        client: &Client<'_, R>,
        space: &SharedSpaceId,
        message: Option<i64>,
    ) -> Result<Selection, Invalid> {
        let gateway = self.host.id();
        if client.target.gateway != gateway || message.is_some_and(|id| id <= 0) {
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
        let index = room
            .people
            .iter()
            .position(|p| *p == client.target.human)
            .ok_or(Invalid)?;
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
                let admissions = [admission(room.people[0])?, admission(room.people[1])?];
                let audience = stamps(&room, admissions);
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
                    if row.file.as_ref().is_none_or(|f| f.size > 64 * 1024) {
                        return Err(Invalid);
                    }
                    let selected = self
                        .spaces
                        .chat_open(space, author, id)
                        .map_err(|_| Invalid)?;
                    if self
                        .spaces
                        .chat_open(space, &audience[1 - index], id)
                        .map_err(|_| Invalid)?
                        != selected
                    {
                        return Err(Invalid);
                    }
                    Some((id, selected))
                } else {
                    None
                };
                let gate = self.steering.register(&room, message)?;
                let access = Access {
                    main: self.main.share(),
                    epoch: crate::host::project_work::generation(&room.session),
                    room,
                    login: client.credential.login(),
                    admissions,
                    audience,
                    gate,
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
                session: session.into(),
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
