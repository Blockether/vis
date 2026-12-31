//! Council between a member and the gateway owner. The store thread checks the
//! login and both people again for every operation. Joined links are durable.
use super::{
    Genesis, IdentityId, Installation, Invalid, Kind, Site,
    projects::{Caller, Known, Projects},
};
use crate::{
    client_proof::authority::{Client, RegistryAccess},
    client_proof::roster::Roster,
    identity_files::bootstrap::personal::Files,
    store::project_admin::{
        Pin, Requests, Right,
        note_share::desk::{self, Desk, Seat},
        picker::TextFormat,
    },
};
use std::{
    borrow::Borrow,
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
};
use vis_codec::lock::Lock;
use vis_crypto::genesis::HumanId;
use vis_store::Error;
use vis_store_sqlite::{SqliteStore, spaces::Spaces};

/// Every secondary opener must retain the activation pin for a LOCAL store.
#[derive(Clone)]
pub(crate) enum MainStore {
    Remote(PathBuf),
    Local(Arc<crate::server::identity::local::Verified>),
}
impl MainStore {
    pub(super) fn path(&self) -> &Path {
        match self {
            Self::Remote(path) => path,
            Self::Local(pin) => &pin.database,
        }
    }
    pub(super) fn open(&self) -> vis_store::Result<SqliteStore> {
        match self {
            Self::Remote(path) => SqliteStore::open(path).map_err(Into::into),
            Self::Local(pin) => pin.connection(),
        }
    }
}

/// Directories of the main store and of the separate Council database.
#[derive(Clone)]
pub(crate) struct Places {
    pub main: MainStore,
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
    /// A Personal project stays bound until the gateway stops.
    bound: HashMap<IdentityId, String>,
    open: HashMap<IdentityId, Outbox>,
}

#[derive(Clone)]
pub(crate) struct Council {
    projects: Projects,
    places: Places,
    owner: Arc<Lock<Option<HumanId>>>,
    desk: Arc<Lock<Option<Arc<Mutex<Desk>>>>>,
    members: Arc<Lock<Members>>,
}

#[cfg(test)]
pub(crate) static FAIL_WITHDRAW: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

impl Council {
    pub(crate) fn new(projects: Projects, places: Places) -> Self {
        Self {
            projects,
            places,
            owner: Arc::default(),
            desk: Arc::default(),
            members: Arc::default(),
        }
    }

    /// The database that also keeps the project shares.
    fn spaces(&self, host: &Genesis) -> Result<Spaces, Invalid> {
        desk::spaces(&self.places.council, host).map_err(|_| Invalid)
    }

    /// The desk needs the claimed owner, so the first use opens it.
    pub(crate) fn open(
        &self,
        installed: impl FnOnce() -> Result<(Genesis, HumanId), Invalid>,
        person: impl Fn(&[u8; 32]) -> Result<Option<HumanId>, Invalid>,
    ) -> Result<(), Invalid> {
        let mut desk = self.desk.lock();
        if desk.is_none() {
            let (host, owner) = installed()?;
            let open = |path: &Path| SqliteStore::open(path).map_err(|_| Invalid);
            let spaces = self.spaces(&host)?;
            let stores = (
                self.places.main.open().map_err(|_| Invalid)?,
                open(&self.places.council)?,
            );
            let opened = Desk::new(host, owner, stores, spaces, person).map_err(|_| Invalid)?;
            self.owner.set(Some(owner));
            *desk = Some(Arc::new(Mutex::new(opened)));
        }
        Ok(())
    }

    /// Give a member the rights on the own files, once for each gateway run.
    pub(crate) async fn enter(&self, entered: Entered, caller: &Caller) -> Result<Member, Invalid> {
        let Entered {
            person,
            files,
            place,
            base,
        } = entered;
        let owner = files.owner_pin();
        let mut admin = self.projects.admin.lock().await;
        // A delayed request must not recreate an outbox after forget released this lock.
        caller
            .authority
            .registry(|roster| roster.person(person.id()))?;
        let held = self.members.lock().open.get(&person.id()).cloned();
        if let Some(outbox) = held {
            return Ok(Member {
                person,
                owner,
                place,
                outbox,
            });
        }
        self.projects.protect(&mut admin, &base).await?;
        let bound = self.members.lock().bound.get(&person.id()).cloned();
        let project = match bound {
            Some(project) => project,
            None => {
                let project = admin.bind_personal(files).await.map_err(|_| Invalid)?;
                let mut members = self.members.lock();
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
        let mut members = self.members.lock();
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
        self.run_admission(caller, other, (), move |desk, requests, client, ()| {
            work(desk, requests, client).map(Ok)
        })
        .await?
        .map_err(|()| Invalid)
    }

    /// Return the unconsumed input on Busy. Work may return it only when its
    /// own admission gate did not open; failures after admission are final.
    pub(crate) async fn run_admission<S: Send + 'static, T: Send + 'static>(
        &self,
        caller: impl Borrow<Caller> + Send + 'static,
        other: Option<IdentityId>,
        input: S,
        work: impl FnOnce(
            &mut Desk,
            &mut Requests<'_>,
            &Client<'_, Roster>,
            S,
        ) -> vis_store::Result<Result<T, S>>
        + Send
        + 'static,
    ) -> Result<Result<T, S>, Invalid> {
        let desk = self.desk.lock().clone().ok_or(Invalid)?;
        self.projects
            .store
            .call(move |mut requests| {
                let caller: &Caller = caller.borrow();
                let me = caller.target.human;
                match caller.authority.try_registry(|roster| {
                    roster.person(me)?;
                    other.map_or(Ok(()), |id| roster.person(id).map(|_| ()))
                }) {
                    Ok(()) => {}
                    Err(RegistryAccess::Busy) => return Ok(Err(input)),
                    Err(RegistryAccess::Refused) => return Err(Error::Closed),
                }
                let parties = caller
                    .people
                    .parties(caller.target)
                    .map_err(|_| Error::Closed)?;
                let client = Client {
                    authority: &caller.authority,
                    credential: &caller.credential,
                    target: caller.target,
                    parties: &parties,
                };
                let mut desk = desk.lock().map_err(|_| Error::Closed)?;
                work(&mut desk, &mut requests, &client, input)
            })
            .await
            .map_err(|_| Invalid)
    }

    pub(crate) fn delivery_desk(&self) -> Result<std::sync::Weak<Mutex<Desk>>, Invalid> {
        Ok(Arc::downgrade(self.desk.lock().as_ref().ok_or(Invalid)?))
    }

    pub(crate) async fn submit(
        &self,
        question: desk::chat::sharing::Question,
        caller: Arc<Caller>,
        permit: Arc<Mutex<desk::chat::Permit>>,
    ) -> Result<
        (
            Arc<desk::chat::sharing::Sender>,
            Option<vis_contract::space_sharing::SpaceTurn>,
        ),
        desk::chat::sharing::SubmitError,
    > {
        let desk = self.delivery_desk()?;
        question
            .submit(desk, self.projects.gateway.clone(), caller, permit)
            .await
    }

    pub(crate) fn history_pin(&self, session: String) -> vis_store::Result<desk::chat::HistoryPin> {
        let desk = self.desk.lock().clone().ok_or(Error::Closed)?;
        desk.lock().map_err(|_| Error::Closed)?.history_pin(session)
    }

    pub(crate) fn shared_rooms(
        &self,
        authority: &crate::client_proof::authority::Authority<Roster>,
        me: IdentityId,
    ) -> vis_store::Result<desk::chat::ProjectRooms> {
        let desk = self.desk.lock().clone().ok_or(Error::Closed)?;
        let desk = desk.lock().map_err(|_| Error::Closed)?;
        authority
            .registry(|roster| desk.shared_rooms(roster, me))
            .map_err(|_| Error::Closed)
    }

    pub(crate) fn owner(&self) -> Result<HumanId, Invalid> {
        self.owner.get().ok_or(Invalid)
    }

    /// Every open invitation or link. The caller filters it for a member.
    pub(crate) fn links(&self) -> Result<Vec<(String, HumanId)>, Invalid> {
        let desk = self.desk.lock().clone().ok_or(Invalid)?;
        let desk = desk.lock().map_err(|_| Invalid)?;
        Ok(desk
            .links()
            .map(|(id, person)| (id.to_owned(), person))
            .collect())
    }

    /// Who is behind one open invitation or link.
    pub(crate) fn person(&self, session: &str) -> Result<IdentityId, Invalid> {
        let desk = self.desk.lock().clone().ok_or(Invalid)?;
        let desk = desk.lock().map_err(|_| Invalid)?;
        let found = desk.links().find(|(id, _)| *id == session);
        found.map(|(_, person)| person.id()).ok_or(Invalid)
    }

    pub(super) fn cleared(&self, human: IdentityId) -> Result<(), Invalid> {
        let members = self.members.lock();
        if members.open.contains_key(&human) || members.bound.contains_key(&human) {
            return Err(Invalid);
        }
        Ok(())
    }

    /// End every link and right of a removed person.
    pub(crate) async fn forget(&self, person: HumanId) -> Result<(), Invalid> {
        let mut admin = self.projects.admin.lock().await;
        // A partial entry can already hold the personal grant.
        let (publication, project) = {
            let members = self.members.lock();
            (
                members
                    .open
                    .get(&person.id())
                    .map(|outbox| outbox.publication.clone()),
                members.bound.get(&person.id()).cloned(),
            )
        };
        let ended = {
            let mut desk = self.desk.lock();
            let ended = desk.as_ref().is_none_or(|desk| {
                desk.lock()
                    .is_ok_and(|mut desk| desk.forget(person.id()).is_ok())
            });
            // The next use opens a new desk. It deletes the records that stayed.
            if !ended {
                *desk = None;
            }
            ended
        };
        // Try each one. One failure must not keep the other rights.
        let mut withdrawn = true;
        for project in publication.iter().chain(project.iter()) {
            #[cfg(test)]
            if FAIL_WITHDRAW.swap(false, std::sync::atomic::Ordering::SeqCst) {
                withdrawn = false;
                continue;
            }
            withdrawn &= admin.withdraw(person, project).await.is_ok();
        }
        // Keep the fence until every in-memory grant is gone.
        if withdrawn {
            let mut members = self.members.lock();
            members.open.remove(&person.id());
            members.bound.remove(&person.id());
        }
        (ended && withdrawn).then_some(()).ok_or(Invalid)
    }
}

impl<I: Installation> Site<I> {
    /// Council with an open desk. Refused until the store is attached and the
    /// gateway has an owner.
    pub(crate) fn council(&self) -> Result<Council, Invalid> {
        let council = self.council.clone().ok_or(Invalid)?;
        council.open(
            || {
                let state = self.state.as_ref().ok_or(Invalid)?;
                let id = self.installation.owner()?.ok_or(Invalid)?;
                let owner = state.evidence.load(Kind::Human, &id).map_err(|_| Invalid)?;
                Ok((self.installation.gateway()?, owner.human_id()?))
            },
            |id| {
                // Only a person who is still a member gets a saved link back.
                // A failed read is an error, because None ends the link.
                let state = self.state.as_ref().ok_or(Invalid)?;
                let people = state.authority.registry(|roster| Ok(roster.people()))?;
                if !people.iter().any(|(person, _)| person.as_bytes() == id) {
                    return Ok(None);
                }
                let person = state.evidence.load(Kind::Human, id).map_err(|_| Invalid)?;
                person.human_id().map(Some)
            },
        )?;
        Ok(council)
    }

    /// Call once at the gateway start, before anyone can make an archived project active.
    pub(crate) fn prune_shares(&self) -> Result<(), Invalid> {
        let projects = self.projects.as_ref().ok_or(Invalid)?;
        let council = self.council.as_ref().ok_or(Invalid)?;
        projects.prune(council.spaces(&self.installation.gateway()?)?)
    }

    /// Projects with their saved shares. Only a current member keeps a share.
    pub(crate) fn open_shares(&self) -> Result<(), Invalid> {
        let projects = self.projects.as_ref().ok_or(Invalid)?;
        let council = self.council.as_ref().ok_or(Invalid)?;
        let state = self.state.as_ref().ok_or(Invalid)?;
        let people = state.authority.registry(|roster| Ok(roster.people()))?;
        let places = &council.places;
        let mut closed = vec![
            self.root.clone(),
            places.main.path().to_owned(),
            places.council.clone(),
        ];
        closed.extend(places.council.parent().map(std::path::Path::to_path_buf));
        projects.place(&state.personal, closed);
        projects.open(
            || council.spaces(&self.installation.gateway()?),
            |id| {
                let Some((held, _)) = people.iter().find(|(person, _)| person.as_bytes() == id)
                else {
                    return Known::Gone;
                };
                let person = state.evidence.load(Kind::Human, id).map_err(|_| Invalid);
                person
                    .and_then(|person| person.human_id())
                    .map_or(Known::Unreadable(*held), Known::Member)
            },
        )
    }
}

impl Member {
    pub(crate) fn seat(&self, session: String) -> vis_store::Result<Seat> {
        let root = self.place.join("files");
        Ok(Seat {
            person: self.person,
            place: self.place.to_str().ok_or(Error::Closed)?.to_owned(),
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
