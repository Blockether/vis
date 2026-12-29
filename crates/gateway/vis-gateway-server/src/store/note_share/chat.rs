//! Person-to-person files on joined Spaces. A review keeps no copy of private bytes.
use super::{
    Desk,
    chat_answer::{self as answer, Answer},
};
use crate::client_proof::{
    authority::{Client, busy_refusals},
    credentials::Login,
    roster::Roster,
};
use crate::host::project_work;
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    sync::Arc,
    time::{Duration, Instant},
};
use vis_codec::{id::SharedSpaceId, lock::Lock};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;
use vis_store::{AttachmentStore, Error, NavigationStore, Result, SessionStore};
use vis_store_sqlite::spaces::chat::{File, Post};

type Stamp = [u8; 32];
#[derive(Deserialize, Clone)]
#[serde(deny_unknown_fields)]
pub(crate) struct Source {
    space: String,
    session: String,
    turn: String,
    attachment: String,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Pins {
    space: String,
    session: Option<String>,
    attached: Option<bool>,
}
pub(crate) enum Action {
    Pins(Pins),
    List,
    Access(Local),
    Grant(Grant, bool),
    Write(Write),
    Review(Source),
    Send(Stamp),
    History(String, i64),
    Open(String, i64),
    Withdraw(String, i64),
}
struct Review {
    person: IdentityId,
    at: Instant,
    login: Login,
    source: Source,
    audience: Vec<Stamp>,
    author: Stamp,
    hash: Stamp,
    epoch: u64,
}
#[derive(Default)]
pub(super) struct Chat {
    reviews: BTreeMap<Stamp, Review>,
    access_epoch: Option<Stamp>,
    pub(super) version: Arc<Lock<u64>>,
}
impl Chat {
    pub(super) fn invalidate(&self) {
        let mut v = self.version.lock();
        *v = v.wrapping_add(1);
    }
}
pub(crate) struct Permit {
    main: vis_store_sqlite::SqliteStore,
    rooms: Vec<Channel>,
    version: Arc<Lock<u64>>,
    at: u64,
    people: Vec<(IdentityId, Stamp)>,
}
impl Permit {
    pub(crate) fn deliver<T>(&self, roster: &Roster, value: T) -> std::result::Result<T, Invalid> {
        for (person, admission) in &self.people {
            if roster.person(*person)?.admission != *admission {
                return Err(Invalid);
            }
        }
        crate::host::hand_over(|| {
            (self.rooms.iter().all(|room| room.live(&self.main)) && *self.version.lock() == self.at)
                .then_some(value)
                .ok_or(Invalid)
        })
    }
}
pub(super) fn digest(fields: &[&[u8]]) -> Stamp {
    let mut hash = ring::digest::Context::new(&ring::digest::SHA256);
    for field in fields {
        hash.update(&field.len().to_le_bytes());
        hash.update(field);
    }
    let mut stamp = [0; 32];
    stamp.copy_from_slice(hash.finish().as_ref());
    stamp
}
fn hex(bytes: &[u8]) -> String {
    crate::client_proof::portal::hex(bytes)
}
pub(super) struct Room {
    pub(super) personal: vis_store_sqlite::SqliteStore,
    pub(super) member: vis_store_sqlite::ownership::session::Binding,
    pub(super) project: String,
    pub(super) root: String,
    pub(super) session: String,
    pub(super) linked: Vec<(String, u64, super::Approval)>,
    pub(super) space: SharedSpaceId,
    pub(super) people: [IdentityId; 2],
    pub(super) generations: [u64; 2],
}
impl Room {
    pub(super) fn live(&self, main: &vis_store_sqlite::SqliteStore) -> bool {
        use vis_store_sqlite::ownership::session::{CouncilProject, PersonalPin};
        let pin = CouncilProject::Personal(PersonalPin {
            project: &self.project,
            root: &self.root,
        });
        if !self
            .member
            .is_council_choice(&self.personal, pin, &self.session)
            .unwrap_or(false)
        {
            return false;
        }
        let owner = vis_store_sqlite::ownership::session::Binding {
            row: super::MAIN_OWNER.into(),
            subject: String::new(),
        };
        self.linked.iter().any(|(id, epoch, approval)| {
            project_work::accepts(id, *epoch)
                && owner
                    .is_council_choice(main, approval.pin(), id)
                    .unwrap_or(false)
        })
    }
    fn stamps(&self, roster: &Roster) -> std::result::Result<[Stamp; 2], Invalid> {
        let stamp = |i: usize| {
            let id = self.people[i];
            let p = roster.person(id)?;
            Ok(digest(&[
                id.as_bytes(),
                &p.admission,
                &self.generations[i].to_le_bytes(),
            ]))
        };
        Ok([stamp(0)?, stamp(1)?])
    }
}
impl Desk {
    pub(super) fn room(
        &mut self,
        client: &Client<'_, impl super::Approved>,
        session: &str,
    ) -> Result<Room> {
        self.joined(client, session)?;
        let link = self.links.get(session).ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        let (space, g) = connection.joined()?;
        let seat = &link.seat;
        Ok(Room {
            personal: seat.store.share(),
            member: vis_store_sqlite::ownership::session::Binding {
                row: seat.owner.clone(),
                subject: crate::client_proof::session::label(
                    client.target.gateway,
                    seat.person.id(),
                ),
            },
            project: seat.project.clone(),
            root: seat.root.clone(),
            session: seat.session.clone(),
            linked: connection
                .selected_projects()
                .map(|(id, p)| (id.to_owned(), project_work::generation(id), p.clone()))
                .collect(),
            space: space.clone(),
            people: [self.owner.id(), link.seat.person.id()],
            generations: [g[2], g[0]],
        })
    }
    fn check_session(&self, row: &str, sid: &str) -> Result<Option<String>> {
        if !self.main.session_is_owned(sid, row)? {
            return Err(Error::Closed);
        }
        let record = self
            .main
            .session_get(sid)?
            .filter(|s| s.archived_at.is_none())
            .ok_or(Error::Closed)?;
        if let Some(pid) = record.project_id {
            self.main
                .project_get(&pid)?
                .filter(|p| p.owner_id == row && p.archived_at.is_none())
                .ok_or(Error::Closed)?;
        } else if row != "local" {
            return Err(Error::Closed);
        }
        Ok(record.title)
    }
    fn selected_file(&self, row: &str, source: &Source) -> Result<File> {
        let sid = &source.session;
        self.check_session(row, sid)?;
        let items = crate::store::transcript::turn_attachments(
            &self.main,
            sid,
            &source.turn,
            Some(source.attachment.clone()),
            true,
        )?
        .ok_or(Error::Closed)?;
        let [item] = items.as_slice() else {
            return Err(Error::Closed);
        };
        let info = &item.info;
        if info.id != source.attachment
            || info.source != vis_contract::turns::TurnAttachmentSource::User
            || info.tool_call_id.is_some()
        {
            return Err(Error::Closed);
        }
        let name = info.filename.clone().unwrap_or_else(|| "attachment".into());
        if name.is_empty() || name.contains(['/', '\\']) || name.chars().any(char::is_control) {
            return Err(Error::Closed);
        }
        let bytes = self.main.attachment_bytes(&info.id)?.ok_or(Error::Closed)?;
        if usize::try_from(info.size).ok() != Some(bytes.len()) {
            return Err(Error::Closed);
        }
        Ok(File {
            name,
            media_type: info.media_type.clone(),
            bytes,
        })
    }
    pub(crate) fn chat(
        &mut self,
        client: &Client<'_, Roster>,
        row: &str,
        names: &BTreeMap<Stamp, String>,
        action: Action,
    ) -> Result<(Answer, Permit)> {
        self.chat
            .reviews
            .retain(|_, r| r.at.elapsed() < Duration::from_secs(300));
        let me = client.target.human;
        let label = |id: &IdentityId| {
            format!(
                "{} · {}",
                names.get(id.as_bytes()).map_or("Person", String::as_str),
                hex(&id.as_bytes()[..5])
            )
        };
        let participants = |room: &Channel| {
            room.people
                .iter()
                .map(|id| answer::Participant {
                    id: hex(id.as_bytes()),
                    name: label(id),
                    mine: *id == me,
                })
                .collect()
        };
        let mut links = Vec::new();
        let wanted = match &action {
            Action::List | Action::Access(_) | Action::Grant(_, _) => None,
            Action::Pins(input) => Some(&input.space),
            Action::Write(input) => Some(&input.space),
            Action::Review(source) => Some(&source.space),
            Action::Send(key) => self.chat.reviews.get(key).map(|r| &r.source.space),
            Action::History(id, _) | Action::Withdraw(id, _) | Action::Open(id, _) => Some(id),
        };
        let wanted = wanted.cloned();
        let reads = matches!(
            action,
            Action::List | Action::Access(_) | Action::History(..)
        );
        let keys: Vec<_> = self
            .links()
            .filter(|(_, person)| me == self.owner.id() || me == person.id())
            .filter(|(sid, _)| {
                wanted
                    .as_ref()
                    .is_none_or(|id| self.space(sid).as_ref().ok() == Some(id))
            })
            .map(|(sid, _)| sid.to_owned())
            .collect();
        for key in keys {
            let seen = busy_refusals();
            match self.room(client, &key) {
                Ok(room) => links.push(room),
                // A busy login lock says nothing about the room. An answer
                // without the room would look like a chat that ended.
                Err(_) if reads && busy_refusals() != seen => return Err(Error::Closed),
                Err(_) => {}
            }
        }
        let work = |roster: &Roster| {
            let role = roster.person(me)?.role;
            let publish = role != Role::Guest;
            let mut people = Vec::new();
            let mut rooms = self.direct(roster, me, wanted.as_ref())?;
            for link in links {
                let name = format!(
                    "{} · {}",
                    label(&link.people[usize::from(me == link.people[0])]),
                    link.space.as_str().chars().take(8).collect::<String>()
                );
                rooms.push(Channel {
                    space: link.space.clone(),
                    name,
                    local: None,
                    people: link.people.to_vec(),
                    audience: link.stamps(roster)?.to_vec(),
                    link: Some(link),
                });
            }
            if let Action::Access(_) | Action::Grant(_, _) = &action {
                if me != self.owner.id() || role != Role::Owner {
                    return Err(Invalid);
                }
                let owner = roster.person(me)?.admission;
                // A confirmation applies only to this desk and this grant revision.
                let mut next = [0; 32];
                getrandom::fill(&mut next).map_err(|_| Invalid)?;
                let current = *self.chat.access_epoch.get_or_insert(next);
                let approval = |local: &str, id: IdentityId, admission: &Stamp| {
                    hex(&digest(&[
                        &current,
                        local.as_bytes(),
                        id.as_bytes(),
                        admission,
                    ]))
                };
                let value = match &action {
                    Action::Access(Local { local }) => {
                        let local_space = self
                            .main
                            .space_get(local)
                            .map_err(|_| Invalid)?
                            .filter(|s| s.owner_id == super::MAIN_OWNER)
                            .ok_or(Invalid)?;
                        let name = local_space.name;
                        let shared = self
                            .spaces
                            .direct_rooms()
                            .map_err(|_| Invalid)?
                            .into_iter()
                            .find(|r| r.local == *local && r.owner == owner);
                        let mut rows = Vec::new();
                        for (id, _) in roster.people() {
                            if id == me {
                                continue;
                            }
                            let admission = roster.person(id)?.admission;
                            people.push((id, admission));
                            let is_shared = shared.as_ref().is_some_and(|room| {
                                let mut grants = room.grants.iter();
                                grants.any(|grant| {
                                    grant.person == *id.as_bytes() && grant.admission == admission
                                })
                            });
                            rows.push(answer::Candidate {
                                id: hex(id.as_bytes()),
                                name: label(&id),
                                admission: approval(local, id, &admission),
                                shared: is_shared,
                            });
                        }
                        Answer::Access(answer::Access {
                            name,
                            people: rows,
                            archived: local_space.archived_at.is_some(),
                        })
                    }
                    Action::Grant(grant, allow) => {
                        let (id, _) = roster
                            .people()
                            .into_iter()
                            .find(|(id, _)| *id != me && hex(id.as_bytes()) == grant.person)
                            .ok_or(Invalid)?;
                        let admission = roster.person(id)?.admission;
                        if approval(&grant.local, id, &admission) != grant.admission
                            || !self
                                .main
                                .space_get(&grant.local)
                                .map_err(|_| Invalid)?
                                .is_some_and(|s| {
                                    s.owner_id == super::MAIN_OWNER
                                        && (!*allow || s.archived_at.is_none())
                                })
                        {
                            return Err(Invalid);
                        }
                        self.chat.access_epoch = Some(next);
                        self.chat.invalidate();
                        self.change_direct(&grant.local, &owner, id, &admission, *allow)
                            .map_err(|_| Invalid)?;
                        Answer::Granted { ok: true }
                    }
                    _ => return Err(Invalid),
                };
                return Ok((
                    value,
                    Permit {
                        main: self.main.share(),
                        rooms: Vec::new(),
                        version: self.chat.version.clone(),
                        at: *self.chat.version.lock(),
                        people,
                    },
                ));
            }
            let mut receipt = None;
            if let Action::Send(key) = &action {
                for room in &rooms {
                    let author = room.author(me)?;
                    if let Some(id) = self
                        .spaces
                        .chat_receipt(&room.space, &author, key)
                        .map_err(|_| Invalid)?
                    {
                        receipt = Some((room.space.clone(), id));
                        break;
                    }
                }
                if let Some((space, _)) = &receipt {
                    rooms.retain(|r| r.space == *space);
                }
            }
            for room in &rooms {
                for &id in &room.people {
                    people.push((id, roster.person(id)?.admission));
                }
            }
            let value = if let Some((_, id)) = receipt {
                Answer::Posted { id }
            } else if matches!(action, Action::List) {
                let owner = self.owner.id();
                let owns_local = me == owner && role == Role::Owner;
                let spaces: Vec<_> = rooms
                    .iter()
                    .map(|room| {
                        let author = room.author(me)?;
                        let pins = self
                            .spaces
                            .private_pins(&room.space, &author, None)
                            .map_err(|_| Invalid)?
                            .into_iter()
                            .filter_map(|id| {
                                let title = self.check_session(row, &id).ok()?;
                                Some(answer::Pin { id, title })
                            })
                            .collect();
                        Ok(answer::Space {
                            pins,
                            id: room.space.as_str().to_owned(),
                            name: room.name.clone(),
                            publish,
                            people: participants(room),
                            owner: room.local.as_ref().map(|_| label(&owner)),
                            local: if owns_local { room.local.clone() } else { None },
                        })
                    })
                    .collect::<std::result::Result<_, Invalid>>()?;
                Answer::Spaces { spaces }
            } else {
                let [room] = rooms.as_slice() else {
                    return Err(Invalid);
                };
                let audience = room.audience.clone();
                let audience_id = hex(&digest(&[&audience.concat()]));
                let author = room.author(me)?;
                let space = &room.space;
                let closed = |_| Invalid;
                match action {
                    Action::List | Action::Access(_) | Action::Grant(_, _) => return Err(Invalid),
                    Action::Pins(input) => {
                        let change = match (input.session.as_deref(), input.attached) {
                            (None, None) => None,
                            (Some(id), Some(on)) => {
                                self.check_session(row, id).map_err(|_| Invalid)?;
                                Some((id, on))
                            }
                            _ => return Err(Invalid),
                        };
                        let mut sessions = self
                            .spaces
                            .private_pins(space, &author, change)
                            .map_err(|_| Invalid)?;
                        sessions.retain(|sid| self.check_session(row, sid).is_ok());
                        Answer::Pins { sessions }
                    }
                    Action::Write(input) => {
                        if !publish
                            || input.audience != audience_id
                            || input.text.trim().is_empty()
                            || input.text.chars().count() > 4096
                            || input.mentions.len() > 32
                            || input.request.len() != 36
                            || !input
                                .request
                                .bytes()
                                .all(|b| b.is_ascii_hexdigit() || b == b'-')
                        {
                            return Err(Invalid);
                        }
                        let mut mentions = Vec::new();
                        for id in input.mentions {
                            let person = room
                                .people
                                .iter()
                                .find(|p| **p != me && hex(p.as_bytes()) == id)
                                .ok_or(Invalid)?;
                            let name = label(person);
                            if mentions.contains(&name) {
                                return Err(Invalid);
                            }
                            mentions.push(name);
                        }
                        let post = vis_store_sqlite::spaces::chat::TextPost {
                            key: digest(&[b"chat-text", &author, input.request.as_bytes()]),
                            author,
                            sender: label(&me),
                            audience,
                            sent_at: i64::try_from(crate::server::wall_ms())
                                .map_err(|_| Invalid)?,
                            text: input.text,
                            mentions,
                        };
                        let id = crate::host::hand_over(|| {
                            if !room.live(&self.main) {
                                return Err(Invalid);
                            }
                            self.spaces.chat_write(space, &post).map_err(closed)
                        })?;
                        Answer::Posted { id }
                    }
                    Action::History(_, after) => {
                        let rows = self
                            .spaces
                            .chat_history(space, &author, after)
                            .map_err(closed)?;
                        let more = rows.len() > 50;
                        Answer::History(answer::History {
                            messages: rows.into_iter().take(50).map(Into::into).collect(),
                            more,
                            people: participants(room),
                            audience: audience_id,
                        })
                    }
                    Action::Open(_, id) => {
                        let file = self.spaces.chat_open(space, &author, id).map_err(closed)?;
                        Answer::Opened {
                            data: vis_contract::base64::base64_encode(&file.bytes),
                        }
                    }
                    Action::Withdraw(_, id) => {
                        self.chat.invalidate();
                        self.withdraw_file(space, &author, id).map_err(closed)?;
                        Answer::Withdrawn { withdrawn: true }
                    }
                    Action::Review(source) => {
                        let epoch = project_work::generation(&source.session);
                        let file = self.selected_file(row, &source).map_err(|_| Invalid)?;
                        if !publish
                            || self
                                .chat
                                .reviews
                                .values()
                                .filter(|r| r.person == me)
                                .count()
                                >= 32
                            || !project_work::accepts(&source.session, epoch)
                        {
                            return Err(Invalid);
                        }
                        let mut key = [0; 32];
                        getrandom::fill(&mut key).map_err(|_| Invalid)?;
                        self.chat.reviews.insert(
                            key,
                            Review {
                                person: me,
                                at: Instant::now(),
                                login: client.credential.login(),
                                source,
                                epoch,
                                audience,
                                author,
                                hash: file_hash(&file),
                            },
                        );
                        Answer::Review(answer::Review {
                            ticket: hex(&key),
                            space: space.as_str().to_owned(),
                            size: file.bytes.len(),
                            name: file.name,
                            media_type: file.media_type,
                            audience: room.people.iter().map(label).collect(),
                        })
                    }
                    Action::Send(key) => {
                        let review = self.chat.reviews.get(&key).ok_or(Invalid)?;
                        if !publish
                            || !review.login.matches(client.credential)
                            || review.author != author
                            || review.audience != audience
                        {
                            return Err(Invalid);
                        }
                        let file = self
                            .selected_file(row, &review.source)
                            .map_err(|_| Invalid)?;
                        if review.hash != file_hash(&file) {
                            return Err(Invalid);
                        }
                        let post = Post {
                            key,
                            author,
                            sender: label(&me),
                            audience,
                            sent_at: i64::try_from(crate::server::wall_ms())
                                .map_err(|_| Invalid)?,
                            file,
                        };
                        let id = crate::host::hand_over(|| {
                            if !room.live(&self.main)
                                || !project_work::accepts(&review.source.session, review.epoch)
                            {
                                return Err(Invalid);
                            }
                            self.spaces.chat_post(space, &post).map_err(closed)
                        })?;
                        self.chat.reviews.remove(&key);
                        Answer::Posted { id }
                    }
                }
            };
            Ok((
                value,
                Permit {
                    main: self.main.share(),
                    rooms,
                    version: self.chat.version.clone(),
                    at: *self.chat.version.lock(),
                    people,
                },
            ))
        };
        client
            .authority
            .interactive_registry(
                client.credential,
                client.target,
                client.parties,
                |_, roster| work(roster),
            )
            .map_err(|_| Error::Closed)
    }
}
fn file_hash(file: &File) -> Stamp {
    digest(&[
        file.name.as_bytes(),
        file.media_type.as_bytes(),
        &file.bytes,
    ])
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Local {
    local: String,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Grant {
    local: String,
    person: String,
    admission: String,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Write {
    space: String,
    text: String,
    mentions: Vec<String>,
    audience: String,
    request: String,
}

/// The private Space names a chat, never a set of readable sessions.
pub(super) struct Channel {
    pub(super) link: Option<Room>,
    pub(super) local: Option<String>,
    pub(super) name: String,
    pub(super) people: Vec<IdentityId>,
    pub(super) audience: Vec<Stamp>,
    pub(super) space: SharedSpaceId,
}
fn local_name(main: &vis_store_sqlite::SqliteStore, id: &str) -> Option<String> {
    main.space_get(id)
        .ok()
        .flatten()
        .filter(|s| s.owner_id == super::MAIN_OWNER && s.archived_at.is_none())
        .map(|s| s.name)
}
impl Channel {
    pub(super) fn live(&self, main: &vis_store_sqlite::SqliteStore) -> bool {
        match (&self.link, &self.local) {
            (Some(link), None) => link.live(main),
            (None, Some(local)) => local_name(main, local).as_ref() == Some(&self.name),
            _ => false,
        }
    }
    fn author(&self, me: IdentityId) -> std::result::Result<Stamp, Invalid> {
        self.people
            .iter()
            .position(|id| *id == me)
            .and_then(|i| self.audience.get(i).copied())
            .ok_or(Invalid)
    }
}
impl Desk {
    /// Only reveal the public room ID, and only to a current participant.
    pub(crate) fn shared_rooms(
        &self,
        roster: &Roster,
        me: IdentityId,
    ) -> std::result::Result<std::collections::HashMap<String, String>, Invalid> {
        Ok(self
            .direct(roster, me, None)?
            .into_iter()
            .filter_map(|room| Some((room.local?, room.space.as_str().to_owned())))
            .collect())
    }

    pub(super) fn direct(
        &self,
        roster: &impl crate::client_proof::session::steering::Admissions,
        me: IdentityId,
        wanted: Option<&String>,
    ) -> std::result::Result<Vec<Channel>, Invalid> {
        let owner = self.owner.id();
        let mut channels = Vec::new();
        let members = roster.active_people()?;
        for room in self.spaces.direct_rooms().map_err(|_| Invalid)? {
            if wanted.is_some_and(|id| id != room.space.as_str())
                || room.owner != roster.admission(self.host.id(), owner)?.0.admission
            {
                continue;
            }
            let mut people = vec![owner];
            let mut audience = vec![digest(&[
                b"owner",
                owner.as_bytes(),
                &room.owner,
                room.space.as_str().as_bytes(),
            ])];
            for grant in room.grants {
                let Some(&(person, _)) = members
                    .iter()
                    .find(|(id, _)| *id.as_bytes() == grant.person)
                else {
                    continue;
                };
                if person != owner
                    && roster.admission(self.host.id(), person)?.0.admission == grant.admission
                {
                    people.push(person);
                    audience.push(digest(&[
                        b"person",
                        person.as_bytes(),
                        &grant.admission,
                        &grant.nonce,
                    ]));
                }
            }
            if people.len() < 2 || !people.contains(&me) {
                continue;
            }
            let Some(name) = local_name(&self.main, &room.local) else {
                continue;
            };
            channels.push(Channel {
                link: None,
                local: Some(room.local),
                name,
                people,
                audience,
                space: room.space,
            });
        }
        Ok(channels)
    }
}
