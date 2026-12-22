//! Test host. The recipient has her own credential, membership and session store.
use super::*;
use crate::client_proof::{
    session::{self, Members},
    tests::{enrollment::credentials::council, pair, verified_genesis},
};
use std::path::Path;
use vis_crypto::{
    IdentityId,
    genesis::{Kind, Participant},
    jws::Invalid,
};
use vis_store_sqlite::{
    ownership::session::PersonalPin,
    spaces::membership::{Address, Change, Role},
};

pub(crate) const PUBLICATION: &str = "77777777-2222-4333-8444-555555555555";

struct Member {
    person: HumanId,
    gateway: IdentityId,
    store: SqliteStore,
    owner: String,
    project: String,
    root: String,
    session: String,
}

impl Members for Member {
    fn owner(
        &self,
        gateway: IdentityId,
        human: IdentityId,
    ) -> std::result::Result<String, Invalid> {
        (gateway == self.gateway && human == self.person.id())
            .then(|| self.owner.clone())
            .ok_or(Invalid)
    }
}

impl Member {
    fn assigned(&self) -> Assigned<'_> {
        Assigned {
            owner: self.person,
            members: self,
            store: &self.store,
            personal: Some(PersonalPin {
                project: &self.project,
                root: &self.root,
            }),
            expires_at: u64::MAX,
        }
    }
}

pub(crate) struct Reader {
    pub person: HumanId,
    pub owner: String,
    pub project: String,
    pub session: String,
}

pub(crate) struct Pair {
    host: Genesis,
    author: Member,
    reader: Member,
    spaces: Spaces,
    messages: SqliteStore,
    space: SpaceId,
    publication: Pin,
    pending: Option<Pending>,
    delivery: Option<Delivery>,
}

impl Pair {
    pub(crate) fn new(
        home: &Path,
        person: HumanId,
        owner: String,
        project: String,
        session: String,
        publication: Pin,
        reader: Reader,
    ) -> Self {
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let gateway = host.id();
        let open = |person: HumanId, owner, project, session| {
            let base = home
                .join("projects")
                .join(session::label(gateway, person.id()));
            Member {
                person,
                gateway,
                store: SqliteStore::open(base.join("sessions")).unwrap(),
                owner,
                project,
                root: base.join("files").to_str().unwrap().into(),
                session,
            }
        };
        let author = open(person, owner, project, session);
        let reader = open(reader.person, reader.owner, reader.project, reader.session);
        let dir = home.join("shared/council");
        let mut spaces = Spaces::open(&dir, &identity(gateway)).unwrap();
        let space = spaces.create_owned(person).unwrap();
        let admin = |spaces: &Spaces| {
            spaces
                .membership(&space, &Address::person(person))
                .unwrap()
                .unwrap()
        };
        spaces
            .change(
                &admin(&spaces),
                Change::Join(&Address::person(reader.person), Role::Member),
            )
            .unwrap();
        for member in [&author, &reader] {
            let address = Address::verified(
                Participant::Session(host.session(&member.session).unwrap()),
                &host,
            )
            .unwrap();
            spaces
                .change(&admin(&spaces), Change::Join(&address, Role::Member))
                .unwrap();
        }
        Self {
            host,
            author,
            reader,
            space,
            spaces,
            messages: SqliteStore::memory().unwrap(),
            publication,
            pending: None,
            delivery: None,
        }
    }

    pub(crate) fn review(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        path: &str,
        show: impl FnOnce(&str, &str),
    ) -> Result<()> {
        self.pending = None;
        if project != self.author.project {
            return Err(Error::Closed);
        }
        let generation = |address| {
            self.spaces
                .membership(&self.space, &address)
                .unwrap()
                .unwrap()
                .generation()
                .cast_unsigned()
        };
        let session = |member: &Member| {
            generation(
                Address::verified(
                    Participant::Session(self.host.session(&member.session).unwrap()),
                    &self.host,
                )
                .unwrap(),
            )
        };
        let generations = [
            generation(Address::person(self.author.person)),
            session(&self.author),
            generation(Address::person(self.reader.person)),
            session(&self.reader),
        ];
        let route = Conversation {
            space: self.space.clone(),
            author: self.author.session.clone(),
            recipient: self.reader.session.clone(),
            reader: self.reader.person,
            publication: PUBLICATION.into(),
            pin: self.publication.clone(),
            expires_at: crate::server::wall_ms() + 60000,
            generations,
        };
        self.pending = Some(requests.review_note(client, project, path, route, show)?);
        Ok(())
    }

    pub(crate) fn cancel(&mut self, ticket: &str) -> Result<()> {
        self.pending.take().ok_or(Error::Closed)?.cancel(ticket)
    }

    pub(crate) fn expire_source(&mut self) {
        self.pending.as_mut().unwrap().read_until = 1;
    }

    pub(crate) fn send(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        ticket: &str,
    ) -> Result<()> {
        let pending = self.pending.take().ok_or(Error::Closed)?;
        let (route, delivery) = self.route();
        *delivery = Some(pending.send(requests, client, project, ticket, route)?);
        council::with_clients(|clients| {
            assert!(
                self.read(requests, clients.client(0), |_| panic!("outsider"))
                    .is_err()
            );
        });
        Ok(())
    }

    pub(crate) fn remove_reader(&mut self) {
        let admin = self
            .spaces
            .membership(&self.space, &Address::person(self.author.person))
            .unwrap()
            .unwrap();
        self.spaces
            .change(&admin, Change::Remove(&Address::person(self.reader.person)))
            .unwrap();
    }

    pub(crate) fn read(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let (route, delivery) = self.route();
        delivery
            .as_ref()
            .ok_or(Error::Closed)?
            .read(requests, client, route, deliver)
    }

    fn route<'a>(
        &'a mut self,
    ) -> (
        Council<'a, impl Fn(&str) -> Option<Assigned<'a>>>,
        &'a mut Option<Delivery>,
    ) {
        let members = [&self.author, &self.reader];
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: move |id: &str| {
                members
                    .into_iter()
                    .find(|m| m.session == id)
                    .map(Member::assigned)
            },
        };
        (council, &mut self.delivery)
    }
}
