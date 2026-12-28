//! Person-to-person files on joined Spaces. A review keeps no copy of private bytes.
use super::Desk;
use crate::client_proof::{authority::Client, credentials::Login, roster::Roster};
use crate::host::project_work;
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    sync::Arc,
    time::{Duration, Instant},
};
use vis_codec::{id::SharedSpaceId, lock::Lock};
use vis_crypto::{IdentityId, jws::Invalid};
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
pub(crate) enum Action {
    List,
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
    audience: [Stamp; 2],
    author: Stamp,
    hash: Stamp,
    epoch: u64,
}
#[derive(Default)]
pub(super) struct Chat {
    reviews: BTreeMap<Stamp, Review>,
    version: Arc<Lock<u64>>,
}
impl Chat {
    pub(super) fn invalidate(&self) {
        let mut v = self.version.lock();
        *v = v.wrapping_add(1);
    }
}
pub(crate) struct Permit {
    main: vis_store_sqlite::SqliteStore,
    rooms: Vec<Room>,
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
fn digest(fields: &[&[u8]]) -> Stamp {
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
struct Room {
    personal: vis_store_sqlite::SqliteStore,
    member: vis_store_sqlite::ownership::session::Binding,
    project: String,
    root: String,
    session: String,
    linked: Vec<(String, u64, super::Approval)>,
    space: SharedSpaceId,
    people: [IdentityId; 2],
    generations: [u64; 2],
}
impl Room {
    fn live(&self, main: &vis_store_sqlite::SqliteStore) -> bool {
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
    fn author(&self, me: IdentityId, roster: &Roster) -> std::result::Result<Stamp, Invalid> {
        Ok(self.stamps(roster)?[self.people.iter().position(|id| *id == me).ok_or(Invalid)?])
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
    fn room(&mut self, client: &Client<'_, Roster>, session: &str) -> Result<Room> {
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
    fn selected_file(&self, row: &str, source: &Source) -> Result<File> {
        let sid = &source.session;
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
    ) -> Result<(Value, Permit)> {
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
        let mut rooms = Vec::new();
        let wanted = match &action {
            Action::List => None,
            Action::Review(source) => Some(&source.space),
            Action::Send(key) => self.chat.reviews.get(key).map(|r| &r.source.space),
            Action::History(id, _) | Action::Withdraw(id, _) | Action::Open(id, _) => Some(id),
        };
        let keys: Vec<_> = self
            .links()
            .filter(|(_, person)| me == self.owner.id() || me == person.id())
            .filter(|(sid, _)| wanted.is_none_or(|id| self.space(sid).as_ref().ok() == Some(id)))
            .map(|(sid, _)| sid.to_owned())
            .collect();
        for key in keys {
            if let Ok(room) = self.room(client, &key) {
                rooms.push(room);
            }
        }
        let work = |roster: &Roster| {
            let publish = roster.person(me)?.role != vis_gateway_core::membership::Role::Guest;
            let mut receipt = None;
            if let Action::Send(key) = &action {
                for room in &rooms {
                    let author = room.author(me, roster)?;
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
            let mut people = Vec::new();
            for room in &rooms {
                for id in room.people {
                    people.push((id, roster.person(id)?.admission));
                }
            }
            let value = if let Some((_, id)) = receipt {
                json!({"id":id})
            } else if matches!(action, Action::List) {
                let spaces:Vec<_>=rooms.iter().map(|r|json!({"id":r.space.as_str(),"name":format!("{} · {}",label(&r.people[usize::from(me==r.people[0])]),r.space.as_str().chars().take(8).collect::<String>()),"publish":publish})).collect();
                json!({"spaces":spaces})
            } else {
                let [room] = rooms.as_slice() else {
                    return Err(Invalid);
                };
                let audience = room.stamps(roster)?;
                let author = room.author(me, roster)?;
                let space = &room.space;
                let closed = |_| Invalid;
                match action {
                    Action::List => return Err(Invalid),
                    Action::History(_, after) => {
                        let rows = self
                            .spaces
                            .chat_history(space, &author, after)
                            .map_err(closed)?;
                        let messages:Vec<_>=rows.iter().take(50).map(|m|{
                            let mut value=json!({"id":m.id,"sender":m.sender,"sent_at":m.sent_at,"mine":m.mine});
                            if let Some(f)=&m.file {value["file"]=json!({"name":f.name,"size":f.size,"media_type":f.media_type});} value
                        }).collect();
                        json!({"messages":messages,"more":rows.len()>50})
                    }
                    Action::Open(_, id) => {
                        let file = self.spaces.chat_open(space, &author, id).map_err(closed)?;
                        json!({"data":vis_codec::base64::base64_encode(&file.bytes)})
                    }
                    Action::Withdraw(_, id) => {
                        self.chat.invalidate();
                        self.spaces
                            .chat_withdraw(space, &author, id)
                            .map_err(closed)?;
                        json!({"withdrawn":true})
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
                        json!({"ticket":hex(&key),"space":space.as_str(),"name":file.name,"size":file.bytes.len(),"media_type":file.media_type,"audience":room.people.each_ref().map(label)})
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
                            audience: audience.to_vec(),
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
                        json!({"id":id})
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
