//! A host-selected pair of private sessions. The browser only sees a short-lived
//! decision ticket. Neither a person ID nor a session ID grants access.
use super::*;
use crate::client_proof::{credentials::Login, session::label};
use vis_crypto::genesis::Participant;
use vis_store_sqlite::{
    ownership::session::{Binding, SessionPin, SessionStorePins, with_pinned},
    spaces::membership::{Address, Change, Invitation, Role, history::Backlog},
};

pub(in crate::store) struct Participants<'a> {
    pub host: &'a Genesis,
    pub author: (&'a str, Assigned<'a>),
    pub reader: (&'a str, Assigned<'a>),
}

struct Offer {
    key: Invitation,
    ticket: String,
    shown: Option<Login>,
    issued: Instant,
    expires_at: i64,
}

pub(in crate::store) struct Connection {
    space: SpaceId,
    author: (HumanId, String),
    reader: (HumanId, String),
    offer: Option<Offer>,
    joined: bool,
    generations: [u64; 4],
}

pub(crate) enum Action<'a> {
    Invite,
    Status,
    Check,
    Decide(&'a str, bool),
}

pub(crate) enum Reply {
    Pending,
    Declined,
    Joined,
    Ticket(String),
}

fn now() -> Option<i64> {
    i64::try_from(crate::server::wall_ms())
        .ok()
        .filter(|v| *v > 0)
}

impl Connection {
    pub fn joined(&self) -> Result<(&SpaceId, [u64; 4])> {
        self.joined
            .then_some((&self.space, self.generations))
            .ok_or(Error::Closed)
    }
}

impl Participants<'_> {
    pub fn request(
        &self,
        spaces: &mut Spaces,
        state: &mut Option<Connection>,
        client: &Client<'_, impl Approved>,
        action: Action<'_>,
    ) -> Result<Reply> {
        let (from, a) = &self.author;
        let (to, b) = &self.reader;
        let host = self.host;
        let actor = match action {
            Action::Invite | Action::Status => a.owner,
            _ => b.owner,
        };
        if a.owner == b.owner
            || from == to
            || client.target.human != actor.id()
            || client.target.gateway != host.id()
        {
            return Err(Error::Closed);
        }
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let pin = |(_, row): &(&str, Assigned<'_>)| {
                    let owner = row
                        .members
                        .owner(host.id(), row.owner.id())
                        .map_err(|_| Error::Closed)?;
                    Ok::<_, Error>(Binding {
                        row: owner,
                        subject: label(host.id(), row.owner.id()),
                    })
                };
                let pins = [&self.author, &self.reader].map(|participant| {
                    let (id, row) = participant;
                    Ok::<_, Error>(SessionStorePins {
                        store: row.store,
                        sessions: vec![SessionPin {
                            owner: pin(participant)?,
                            id,
                            personal: Some(row.personal.ok_or(Error::Closed)?),
                        }],
                    })
                });
                let [first, second] = pins;
                with_pinned(&[first?, second?], || {
                    let current = || {
                        now().filter(|t| {
                            proof.current() && t.cast_unsigned() < a.expires_at.min(b.expires_at)
                        })
                    };
                    let at = current().ok_or(Error::Closed)?;
                    let author = Address::person(a.owner);
                    let reader = Address::person(b.owner);
                    let session = |id| {
                        Address::verified(
                            Participant::Session(host.session(id).map_err(|_| Error::Closed)?),
                            host,
                        )
                    };
                    if state.is_none() && matches!(action, Action::Invite) {
                        let space = spaces.create_owned(a.owner)?;
                        let admin = spaces.membership(&space, &author)?.ok_or(Error::Closed)?;
                        spaces.change(&admin, Change::Join(&session(from)?, Role::Member))?;
                        let generation = spaces
                            .membership(&space, &session(from)?)?
                            .ok_or(Error::Closed)?
                            .generation()
                            .cast_unsigned();
                        *state = Some(Connection {
                            generations: [admin.generation().cast_unsigned(), generation, 0, 0],
                            space,
                            author: (a.owner, from.to_string()),
                            reader: (b.owner, to.to_string()),
                            offer: None,
                            joined: false,
                        });
                    }
                    let link = state.as_mut().ok_or(Error::Closed)?;
                    if link.author.0 != a.owner
                        || link.author.1 != *from
                        || link.reader.0 != b.owner
                        || link.reader.1 != *to
                    {
                        return Err(Error::Closed);
                    }
                    let space = &link.space;
                    let admin = spaces.membership(space, &author)?.ok_or(Error::Closed)?;
                    let generation = |spaces: &Spaces, who: &Address| {
                        spaces
                            .membership(space, who)?
                            .map(|m| m.generation().cast_unsigned())
                            .ok_or(Error::Closed)
                    };
                    if admin.generation().cast_unsigned() != link.generations[0]
                        || generation(spaces, &session(from)?)? != link.generations[1]
                    {
                        return Err(Error::Closed);
                    }
                    if link.joined {
                        return if matches!(action, Action::Status)
                            && generation(spaces, &reader)? == link.generations[2]
                            && generation(spaces, &session(to)?)? == link.generations[3]
                        {
                            Ok(Reply::Joined)
                        } else {
                            Err(Error::Closed)
                        };
                    }
                    if link.offer.as_ref().is_some_and(|o| {
                        o.issued.elapsed() >= Duration::from_secs(60) || at >= o.expires_at
                    }) {
                        link.offer = None;
                    }
                    match action {
                        Action::Invite if link.offer.is_none() => {
                            let expires_at = at.checked_add(60000).ok_or(Error::Closed)?;
                            let ticket = nonce()?;
                            let key = spaces.invite(
                                &admin,
                                &reader,
                                Role::Member,
                                Backlog::FromJoin,
                                expires_at,
                                current,
                            )?;
                            link.offer = Some(Offer {
                                key,
                                ticket,
                                shown: None,
                                issued: Instant::now(),
                                expires_at,
                            });
                            Ok(Reply::Pending)
                        }
                        Action::Status => Ok(if link.offer.is_some() {
                            Reply::Pending
                        } else {
                            Reply::Declined
                        }),
                        Action::Check => {
                            let offer = link.offer.as_mut().ok_or(Error::Closed)?;
                            offer.shown = Some(client.credential.login());
                            Ok(Reply::Ticket(offer.ticket.clone()))
                        }
                        Action::Decide(ticket, accept) => {
                            let offer = link
                                .offer
                                .as_ref()
                                .filter(|o| {
                                    o.ticket == ticket
                                        && o.shown
                                            .as_ref()
                                            .is_some_and(|login| login.matches(client.credential))
                                })
                                .ok_or(Error::Closed)?;
                            if accept {
                                let joined = spaces.accept_invitation_with_session(
                                    space,
                                    &reader,
                                    &session(to)?,
                                    offer.key,
                                    current,
                                )?;
                                link.generations[2..].copy_from_slice(&joined);
                            } else {
                                spaces.revoke_invitation(&admin, offer.key, current)?;
                            }
                            link.offer = None;
                            link.joined = accept;
                            Ok(if accept {
                                Reply::Joined
                            } else {
                                Reply::Declined
                            })
                        }
                        _ => Err(Error::Closed),
                    }
                })
            })
            .map_err(|_| Error::Closed)?
    }
}
