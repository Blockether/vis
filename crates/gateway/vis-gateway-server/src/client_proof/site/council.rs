//! Council between a member and the gateway owner. The store thread checks the
//! login and both people again for every operation. Links end at a gateway stop.
use super::{
    Genesis, IdentityId, Installation, Invalid, Kind, Site, projects::Caller, projects::Projects,
};
use crate::{
    client_proof::authority::Client,
    client_proof::roster::Roster,
    identity_files::bootstrap::personal::Files,
    store::project_admin::{
        Pin, Requests, Right,
        note_share::desk::{self, Desk, Seat},
        picker::TextFormat,
    },
};
use std::{
    cell::{Cell, RefCell},
    collections::HashMap,
    path::{Path, PathBuf},
    rc::Rc,
    sync::{Arc, Mutex},
};
use vis_crypto::genesis::HumanId;
use vis_store::Error;
use vis_store_sqlite::SqliteStore;

/// Directories of the main store and of the separate Council database.
#[derive(Clone)]
pub(crate) struct Places {
    pub main: PathBuf,
    pub council: PathBuf,
}

/// Rights of one member on the own Personal files and on the own outbox.
#[derive(Clone)]
struct Outbox {
    project: String,
    own: Pin,
    publication: String,
    publish: Pin,
}

/// What the portal read about a member during the entry to Personal.
pub(crate) struct Entered {
    pub person: HumanId,
    pub files: Files,
    /// The private directory of this person.
    pub place: PathBuf,
    /// The directory that holds every Personal.
    pub base: PathBuf,
}

/// One member with the rights that the host gave.
pub(crate) struct Member {
    person: HumanId,
    owner: String,
    place: PathBuf,
    outbox: Outbox,
}

#[derive(Default)]
struct Members {
    protected: bool,
    /// A Personal project stays bound until the gateway stops.
    bound: HashMap<IdentityId, String>,
    open: HashMap<IdentityId, Outbox>,
}

#[derive(Clone)]
pub(crate) struct Council {
    projects: Projects,
    places: Places,
    owner: Rc<Cell<Option<HumanId>>>,
    desk: Rc<RefCell<Option<Arc<Mutex<Desk>>>>>,
    members: Rc<RefCell<Members>>,
}

impl Council {
    pub(crate) fn new(projects: Projects, places: Places) -> Self {
        Self {
            projects,
            places,
            owner: Rc::default(),
            desk: Rc::default(),
            members: Rc::default(),
        }
    }

    /// The desk needs the claimed owner, so the first use opens it.
    pub(crate) fn open(
        &self,
        installed: impl FnOnce() -> Result<(Genesis, HumanId), Invalid>,
    ) -> Result<(), Invalid> {
        let mut desk = self.desk.borrow_mut();
        if desk.is_none() {
            let (host, owner) = installed()?;
            let open = |path: &Path| SqliteStore::open(path).map_err(|_| Invalid);
            let spaces = desk::spaces(&self.places.council, &host).map_err(|_| Invalid)?;
            let stores = (open(&self.places.main)?, open(&self.places.council)?);
            self.owner.set(Some(owner));
            *desk = Some(Arc::new(Mutex::new(Desk::new(host, owner, stores, spaces))));
        }
        Ok(())
    }

    /// Give a member the rights on the own files, once for each gateway run.
    pub(crate) async fn enter(&self, entered: Entered) -> Result<Member, Invalid> {
        let Entered {
            person,
            files,
            place,
            base,
        } = entered;
        let owner = files.owner_pin();
        let mut admin = self.projects.admin.lock().await;
        let held = self.members.borrow().open.get(&person.id()).cloned();
        if let Some(outbox) = held {
            return Ok(Member {
                person,
                owner,
                place,
                outbox,
            });
        }
        if !self.members.borrow().protected {
            let base = std::fs::File::open(base).map_err(|_| Invalid)?;
            admin.protect_personal(base).await.map_err(|_| Invalid)?;
            self.members.borrow_mut().protected = true;
        }
        let bound = self.members.borrow().bound.get(&person.id()).cloned();
        let project = match bound {
            Some(project) => project,
            None => {
                let project = admin.bind_personal(files).await.map_err(|_| Invalid)?;
                let mut members = self.members.borrow_mut();
                members.bound.insert(person.id(), project.clone());
                project
            }
        };
        let forever = |rights: [Right; 2]| rights.map(|right| (right, u64::MAX)).to_vec();
        let own = admin
            .grant(person, &project, forever([Right::Read, Right::Write]))
            .await
            .map_err(|_| Invalid)?;
        let publication =
            vis_gateway_core::ports::Random::uuid(&crate::server::NativeRandom).ok_or(Invalid)?;
        let publish = admin
            .grant(person, &publication, forever([Right::Read, Right::Share]))
            .await
            .map_err(|_| Invalid)?;
        let outbox = Outbox {
            project,
            own,
            publication,
            publish,
        };
        let mut members = self.members.borrow_mut();
        members.open.insert(person.id(), outbox.clone());
        Ok(Member {
            person,
            owner,
            place,
            outbox,
        })
    }

    /// Run on the store thread. `other` is the second person of the link, who
    /// must be active too.
    pub(crate) async fn run<T: Send + 'static>(
        &self,
        caller: Caller,
        other: Option<IdentityId>,
        work: impl FnOnce(&mut Desk, &mut Requests<'_>, &Client<'_, Roster>) -> vis_store::Result<T>
        + Send
        + 'static,
    ) -> Result<T, Invalid> {
        let desk = self.desk.borrow().clone().ok_or(Invalid)?;
        self.projects
            .store
            .call(move |mut requests| {
                let closed = |_| Error::Closed;
                let me = caller.target.human;
                caller
                    .authority
                    .registry(|roster| {
                        roster.person(me)?;
                        other.map_or(Ok(()), |id| roster.person(id).map(|_| ()))
                    })
                    .map_err(closed)?;
                let parties = caller.people.parties(caller.target).map_err(closed)?;
                let client = Client {
                    authority: &caller.authority,
                    credential: &caller.credential,
                    target: caller.target,
                    parties: &parties,
                };
                let mut desk = desk.lock().map_err(|_| Error::Closed)?;
                work(&mut desk, &mut requests, &client)
            })
            .await
            .map_err(|_| Invalid)
    }

    pub(crate) fn owner(&self) -> Result<HumanId, Invalid> {
        self.owner.get().ok_or(Invalid)
    }

    /// Every open invitation or link. The caller filters it for a member.
    pub(crate) fn links(&self) -> Result<Vec<(String, HumanId)>, Invalid> {
        let desk = self.desk.borrow().clone().ok_or(Invalid)?;
        let desk = desk.lock().map_err(|_| Invalid)?;
        Ok(desk
            .links()
            .map(|(id, person)| (id.to_owned(), person))
            .collect())
    }

    /// Who is behind one open invitation or link.
    pub(crate) fn person(&self, session: &str) -> Result<IdentityId, Invalid> {
        let desk = self.desk.borrow().clone().ok_or(Invalid)?;
        let desk = desk.lock().map_err(|_| Invalid)?;
        let found = desk.links().find(|(id, _)| *id == session);
        found.map(|(_, person)| person.id()).ok_or(Invalid)
    }

    /// End every link and right of a removed person.
    pub(crate) async fn forget(&self, person: HumanId) -> Result<(), Invalid> {
        let mut admin = self.projects.admin.lock().await;
        let outbox = self.members.borrow_mut().open.remove(&person.id());
        let desk = self.desk.borrow().clone();
        if let Some(desk) = desk {
            desk.lock().map_err(|_| Invalid)?.forget(person.id());
        }
        if let Some(outbox) = outbox {
            for project in [&outbox.publication, &outbox.project] {
                admin.withdraw(person, project).await.map_err(|_| Invalid)?;
            }
        }
        Ok(())
    }
}

impl<I: Installation> Site<I> {
    /// Council with an open desk. Refused until the store is attached and the
    /// gateway has an owner.
    pub(crate) fn council(&self) -> Result<Council, Invalid> {
        let council = self.council.clone().ok_or(Invalid)?;
        council.open(|| {
            let state = self.state.as_ref().ok_or(Invalid)?;
            let id = self.installation.owner()?.ok_or(Invalid)?;
            let owner = state.evidence.load(Kind::Human, &id).map_err(|_| Invalid)?;
            Ok((self.installation.gateway()?, owner.human_id()?))
        })?;
        Ok(council)
    }
}

impl Member {
    pub(crate) fn seat(&self, session: String) -> vis_store::Result<Seat> {
        let root = self.place.join("files");
        Ok(Seat {
            person: self.person,
            store: SqliteStore::open(self.place.join("sessions"))?,
            owner: self.owner.clone(),
            project: self.outbox.project.clone(),
            root: root.to_str().ok_or(Error::Closed)?.to_owned(),
            session,
        })
    }

    /// Save one Markdown file in the own Personal. Returns its name.
    pub(crate) fn save(
        &self,
        requests: &mut Requests<'_>,
        client: &Client<'_, Roster>,
        text: &str,
    ) -> vis_store::Result<String> {
        let client = Client {
            authority: client.authority,
            credential: client.credential,
            target: client.target,
            parties: client.parties,
        };
        let Outbox { project, own, .. } = &self.outbox;
        requests.save_attachment(TextFormat::Markdown, client, project, own, text)
    }

    pub(crate) fn route(&self) -> (&str, &Pin) {
        (&self.outbox.publication, &self.outbox.publish)
    }
}
