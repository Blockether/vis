//! Read-only shares of projects in the main store. The portal checks the owner
//! first. A saved share is a record, never a right: after a start the host grants it
//! again, only to a current member with a readable identity and for a project that is
//! active at the start. A list, read, share, withdrawal or removal does this for each
//! project that is active then. Only `withdraw_unreadable` does not. Each read checks the
//! project again.
//!
//! Archiving ends file approval and pauses the session share: reads are closed, and they work again when
//! the project is active again. A gateway start while the project is archived ends the
//! share. The owner ends it with a withdrawal or removes the person. When the owner shares
//! a project again, the old share closes just before the new grant. It stays closed if the
//! grant or the member check after it fails. An earlier error leaves the old share as it was.
//!
//! While the record of an ended share cannot be deleted, the owner gets an error for the
//! list and for every change. Other people keep their reads.
use super::{
    Authority, Credential, Histories, IdentityId, Invalid, Roster, Target,
    folders::{Folders, check},
};
use crate::client_proof::authority::Client;
use crate::host::project_work::file_epoch;
use crate::store::project_admin::{Action, Pin, ProjectAdmin, ProjectStore, Requests, Right};
use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};
use tokio::sync::Mutex;
use vis_codec::lock::Lock;
use vis_crypto::genesis::HumanId;
use vis_store_sqlite::spaces::Spaces;

/// One login, owned by the request. The store thread checks it again.
pub(crate) struct Caller {
    pub authority: Arc<Authority<Roster>>,
    pub people: Histories,
    pub target: Target,
    pub credential: Credential,
}

/// One file request of a recipient. Paths are relative to the project folder.
pub(crate) enum FileQuery {
    Search(String),
    Suggest(String),
    Preview(String),
    Download(String),
}

pub(crate) enum FileReply {
    /// The first names, and whether more files match.
    Names(Vec<String>, bool),
    Text(String),
    Bytes(Vec<u8>),
}

#[derive(Clone)]
struct Share {
    opening: Arc<()>,
    pin: Pin,
    files: Option<Arc<u64>>,
}

type Shares = Arc<Lock<HashMap<(IdentityId, String), Share>>>;

/// A fresh approval cannot release bytes prepared under a previous one.
pub(crate) struct FilePermit {
    caller: Caller,
    shares: Shares,
    key: (IdentityId, String),
    approval: Arc<u64>,
}

impl FilePermit {
    pub(crate) fn deliver<T>(&self, value: T) -> Option<T> {
        // The response can wait in HTTP after the last store check. A new login
        // must not release a response prepared for an expired or revoked login.
        let caller = &self.caller;
        let parties = caller.people.parties(caller.target).ok()?;
        caller
            .authority
            .interactive(&caller.credential, caller.target, &parties, |_| {
                self.if_shared(value)
            })
            .ok()?
    }

    fn if_shared<T>(&self, value: T) -> Option<T> {
        crate::host::hand_over(|| {
            let shares = self.shares.lock();
            let active = shares.get(&self.key)?.files.as_ref()?;
            (Arc::ptr_eq(active, &self.approval) && file_epoch(&self.key.1)? == **active)
                .then_some(value)
        })
    }
}

/// A delayed page belongs to this login and this opening of the project.
pub(crate) struct ProjectPermit {
    caller: Caller,
    shares: Shares,
    entries: Vec<Opening>,
}
struct Opening {
    key: (IdentityId, String),
    opening: Arc<()>,
    epoch: u64,
}

impl ProjectPermit {
    pub(crate) fn deliver<T>(
        &self,
        release: impl FnOnce(&Roster, Option<&str>, &dyn Fn() -> bool) -> Option<T>,
    ) -> Option<T> {
        let caller = &self.caller;
        let parties = caller.people.parties(caller.target).ok()?;
        caller
            .authority
            .interactive_registry(
                &caller.credential,
                caller.target,
                &parties,
                |proof, roster| {
                    crate::host::hand_over(|| {
                        let held = self.shares.lock();
                        for entry in &self.entries {
                            let share = held.get(&entry.key).ok_or(Invalid)?;
                            if !Arc::ptr_eq(&share.opening, &entry.opening)
                                || file_epoch(&entry.key.1) != Some(entry.epoch)
                            {
                                return Err(Invalid);
                            }
                        }
                        let project = match self.entries.as_slice() {
                            [entry] => Some(entry.key.1.as_str()),
                            _ => None,
                        };
                        release(roster, project, &|| proof.current()).ok_or(Invalid)
                    })
                },
            )
            .ok()
    }
}

/// Handles for deferred requests.
#[derive(Clone)]
pub(crate) struct Projects {
    pub(crate) gateway: std::sync::Weak<vis_gateway_core::Gateway>,
    pub(super) store: ProjectStore,
    /// Every change holds this lock until its pin is recorded.
    pub(super) admin: Arc<Mutex<ProjectAdmin>>,
    shares: Shares,
    /// Rights that the store may hold without a pin here: a grant or a withdrawal that
    /// runs, or one that failed. Nobody can read with them. The owner sees them in the
    /// list and can withdraw them again.
    stuck: Arc<Lock<HashSet<(IdentityId, String)>>>,
    saved: Arc<Lock<Option<Saved>>>,
    pub(super) folders: Arc<Lock<Folders>>,
    /// One file read of a person at a time, so nobody fills the queue of the store.
    readers: Arc<Lock<HashMap<IdentityId, Arc<Mutex<()>>>>>,
    /// Projects that were active when this gateway run started.
    at_start: Arc<HashSet<String>>,
}

/// The records of the shares, and those that this gateway run did not grant yet.
struct Saved {
    spaces: Spaces,
    /// Not granted yet. A share of an archived project waits here until the project is
    /// active again.
    pending: Vec<(HumanId, String)>,
    /// Shares of people whose identity cannot be read. Closed in this gateway run. The
    /// owner sees them and can end them.
    unreadable: Vec<(IdentityId, String)>,
    /// Ended shares whose record is still there. Each later use of the shares, by any
    /// person, deletes them again.
    failed: Vec<([u8; 32], String)>,
    /// Removed people whose records are still there. The next use tries again.
    gone: Vec<[u8; 32]>,
}

/// What the host knows about the person of a saved share.
pub(crate) enum Known {
    Member(HumanId),
    /// No longer a member: the record goes away.
    Gone,
    /// The identity cannot be read: no access in this gateway run. The record stays.
    Unreadable(IdentityId),
}

impl Projects {
    /// Call at the gateway start, then `prune`. A project that is archived now does not get
    /// its saved shares back, also when it is active again before the first use.
    pub(crate) async fn start(store: ProjectStore, admin: ProjectAdmin) -> Result<Self, Invalid> {
        let active = store.call(|requests| requests.projects()).await;
        let active = active.map_err(|_| Invalid)?;
        Ok(Self {
            gateway: std::sync::Weak::new(),
            at_start: Arc::new(active.into_iter().map(|(id, _)| id).collect()),
            store,
            admin: Arc::new(Mutex::new(admin)),
            shares: Arc::default(),
            stuck: Arc::default(),
            saved: Arc::default(),
            folders: Arc::default(),
            readers: Arc::default(),
        })
    }

    /// Delete the records of projects that are not active at the gateway start. Without
    /// this, a second restart before the first use could open an old share. So an error
    /// must stop the start.
    pub(super) fn prune(&self, mut spaces: Spaces) -> Result<(), Invalid> {
        let mut pruned = Ok(());
        for (id, project) in spaces.saved_shares().map_err(|_| Invalid)? {
            if !self.at_start.contains(&project) && spaces.delete_share(&id, &project).is_err() {
                pruned = Err(Invalid);
            }
        }
        pruned
    }

    /// Read the records once for each gateway run. A failed read refuses every share.
    pub(crate) fn open(
        &self,
        spaces: impl FnOnce() -> Result<Spaces, Invalid>,
        person: impl Fn(&[u8; 32]) -> Known,
    ) -> Result<(), Invalid> {
        let mut saved = self.saved.lock();
        if saved.is_none() {
            let mut state = Saved {
                spaces: spaces()?,
                pending: Vec::new(),
                unreadable: Vec::new(),
                failed: Vec::new(),
                gone: Vec::new(),
            };
            for (id, project) in state.spaces.saved_shares().map_err(|_| Invalid)? {
                match person(&id) {
                    // `prune` deletes these at the start. Never open one that is still here.
                    Known::Member(_) | Known::Unreadable(_)
                        if !self.at_start.contains(&project) =>
                    {
                        state.failed.push((id, project));
                    }
                    Known::Member(human) => state.pending.push((human, project)),
                    // Nobody gets this share. A failure stays in the list of `gone`.
                    Known::Gone => {
                        let _ = state.delete_person(&id);
                    }
                    Known::Unreadable(person) => {
                        state.unreadable.push((person, project));
                        glog!("Cannot read the person of a saved project share. It stays closed.");
                    }
                }
            }
            *saved = Some(state);
        }
        Ok(())
    }

    fn record<T>(
        &self,
        change: impl FnOnce(&mut Saved) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        change(self.saved.lock().as_mut().ok_or(Invalid)?)
    }

    /// Grant the saved shares again. A share of an archived project waits. A person who
    /// left after the records were read loses the record.
    async fn restore(
        &self,
        admin: &mut ProjectAdmin,
        authority: &Authority<Roster>,
    ) -> Result<(), Invalid> {
        let (pending, is_ready) = self.record(|saved| {
            saved.retry();
            Ok((saved.pending.clone(), saved.is_ready()))
        })?;
        if is_ready {
            return Ok(());
        }
        let active = self.all().await?;
        for (human, project) in pending {
            // One failed check must not keep the other shares from their turn.
            let is_current = match is_member(authority, human) {
                Ok(is_member) => is_member,
                Err(_) => {
                    glog!(
                        "Cannot check the person of a saved project share. The next use tries again."
                    );
                    continue;
                }
            };
            if is_current {
                if !active.iter().any(|(id, _)| *id == project) {
                    continue;
                }
                // The disk can be away. The sessions stay shared, the files need a restart.
                if self.bind_folder(admin, &project).await.is_err() {
                    glog!(
                        "Cannot open the folder of a saved project share. Its files stay closed."
                    );
                }
                self.closing(human, &project);
                let granted = admin
                    .grant(human, &project, vec![(Right::Read, u64::MAX)])
                    .await;
                // This share stays closed and the next use tries again. The others open.
                let Ok(pin) = granted else {
                    glog!("Cannot open a saved project share. The next use tries again.");
                    let _ = self.undo(admin, human, project).await;
                    continue;
                };
                // The person can leave during the grant.
                match is_member(authority, human) {
                    Ok(true) => {
                        self.settled(human, &project)?;
                        self.opened(human, project, pin);
                    }
                    Ok(false) => {
                        let _ = self.record(|saved| saved.end(human, &project));
                        let _ = self.undo(admin, human, project).await;
                    }
                    // The record stays in the queue, so the next use tries again.
                    Err(_) => {
                        let _ = self.undo(admin, human, project).await;
                    }
                }
            } else {
                // A failed delete goes to the log, not to the person who happens to call now.
                let _ = self.record(|saved| saved.end(human, &project));
            }
        }
        Ok(())
    }

    fn opened(&self, human: HumanId, project: String, pin: Pin) {
        let key = (human.id(), project);
        self.shares.lock().insert(
            key.clone(),
            Share {
                opening: Arc::new(()),
                pin,
                files: None,
            },
        );
        self.stuck.lock().remove(&key);
    }

    /// Close the reads and keep the right in the list of the owner. Call it before a
    /// wait that changes the right, so that a stop there does not hide the right.
    fn closing(&self, human: HumanId, project: &str) {
        let key = (human.id(), project.to_owned());
        self.stuck.lock().insert(key.clone());
        self.shares.lock().remove(&key);
    }

    /// Close the reads, then take back the right. If that fails, the share stays in the
    /// list of the owner without a pin, and `forget` finds it.
    async fn undo(
        &self,
        admin: &mut ProjectAdmin,
        human: HumanId,
        project: String,
    ) -> Result<(), Invalid> {
        self.closing(human, &project);
        if admin.withdraw(human, &project).await.is_err() {
            glog!("Cannot withdraw a project right. The share stays in the list of the owner.");
            return Err(Invalid);
        }
        self.stuck.lock().remove(&(human.id(), project));
        Ok(())
    }

    /// This share needs no more work from `restore`.
    fn settled(&self, human: HumanId, project: &str) -> Result<(), Invalid> {
        self.record(|saved| {
            saved.settle(human.id().as_bytes(), project);
            Ok(())
        })
    }

    /// Call before a read or a list, so that it sees the saved shares.
    pub(crate) async fn ready(&self, authority: &Authority<Roster>) -> Result<(), Invalid> {
        let is_ready = self.record(|saved| {
            saved.retry();
            Ok(saved.is_ready())
        })?;
        if is_ready {
            return Ok(());
        }
        let mut admin = self.admin.lock().await;
        self.restore(&mut admin, authority).await
    }

    /// A returning person must not inherit a record that failed to delete.
    pub(super) fn clean_for_return(&self) -> Result<(), Invalid> {
        self.record(|saved| {
            saved.retry();
            Ok(())
        })?;
        self.check_records()
    }

    /// For the owner only, after the last wait. A record that cannot be deleted could open
    /// its share after a restart, so the owner gets an error until the delete works. This
    /// list is in memory: if the gateway stops first, the share can come back.
    pub(crate) fn check_records(&self) -> Result<(), Invalid> {
        self.record(|saved| {
            let is_clean = saved.failed.is_empty() && saved.gone.is_empty();
            is_clean.then_some(()).ok_or(Invalid)
        })
    }

    /// Only after the portal checked the live owner. The record is written under the lock
    /// of the roster, so a removed person cannot get a late one. `forget` waits for `admin`.
    pub(crate) async fn share(
        &self,
        human: HumanId,
        project: String,
        authority: &Authority<Roster>,
    ) -> Result<(), Invalid> {
        let mut admin = self.admin.lock().await;
        self.restore(&mut admin, authority).await?;
        // The owner must not get a success while an ended share can still come back.
        self.check_records()?;
        self.bind_folder(&mut admin, &project).await?;
        authority.registry(|roster| {
            let people = roster.people();
            if !people.iter().any(|(id, _)| *id == human.id()) {
                return Err(Invalid);
            }
            self.record(|saved| {
                // A late delete for this person would also remove the new record.
                if saved.gone.contains(human.id().as_bytes()) {
                    return Err(Invalid);
                }
                let row = saved.spaces.save_share(human.id().as_bytes(), &project);
                row.map_err(|_| Invalid)?;
                saved.clear_failed(human.id().as_bytes(), &project);
                // This grant replaces a share that waits.
                saved.settle(human.id().as_bytes(), &project);
                Ok(())
            })
        })?;
        self.closing(human, &project);
        let granted = admin
            .grant(human, &project, vec![(Right::Read, u64::MAX)])
            .await;
        let Ok(pin) = granted else {
            let _ = self.record(|saved| saved.end(human, &project));
            let _ = self.undo(&mut admin, human, project).await;
            return Err(Invalid);
        };
        // The person can leave during the grant. The owner must not see a success then.
        // A failed check counts as a person who left.
        if !is_member(authority, human).unwrap_or(false) {
            // Both failures stay visible: in `check_records` and in the list of shares.
            let _ = self.record(|saved| saved.end(human, &project));
            let _ = self.undo(&mut admin, human, project).await;
            return Err(Invalid);
        }
        self.opened(human, project, pin);
        Ok(())
    }

    /// File access is specific to one live share. Never save it with session access.
    pub(crate) async fn set_files(
        &self,
        human: HumanId,
        project: String,
        authority: &Authority<Roster>,
        allow: bool,
    ) -> Result<(), Invalid> {
        let _admin = self.admin.lock().await;
        let key = (human.id(), project);
        let epoch = file_epoch(&key.1);
        if allow {
            if !self.shares.lock().contains_key(&key) {
                return Err(Invalid);
            }
            let id = key.1.clone();
            let folders = self.folders.clone();
            self.store
                .call(move |requests| {
                    let root = requests.shareable(&id)?;
                    check(&folders, &id, root.as_deref())
                })
                .await
                .map_err(|_| Invalid)?;
            if !is_member(authority, human)? {
                return Err(Invalid);
            }
        }
        crate::host::hand_over(|| {
            let mut shares = self.shares.lock();
            let share = shares.get_mut(&key).ok_or(Invalid)?;
            share.files = if allow {
                let granted = epoch
                    .filter(|_| epoch == file_epoch(&key.1))
                    .ok_or(Invalid)?;
                Some(Arc::new(granted))
            } else {
                None
            };
            Ok(())
        })
    }

    pub(crate) fn has_files(&self, id: IdentityId, project: &str) -> bool {
        self.shares
            .lock()
            .get(&(id, project.to_owned()))
            .and_then(|share| share.files.as_deref())
            .is_some_and(|epoch| Some(*epoch) == file_epoch(project))
    }

    /// Every active project, for the owner only.
    pub(crate) async fn all(&self) -> Result<Vec<(String, String)>, Invalid> {
        self.store
            .call(|requests| requests.projects())
            .await
            .map_err(|_| Invalid)
    }

    /// Person and project of each share that is open or waits, and of each right that is
    /// still to withdraw. The owner can end each of them.
    pub(crate) fn shares(&self) -> Vec<(IdentityId, String)> {
        let mut all: HashSet<_> = self.shares.lock().keys().cloned().collect();
        all.extend(self.stuck.lock().iter().cloned());
        if let Some(saved) = self.saved.lock().as_ref() {
            let waiting = saved.pending.iter();
            all.extend(waiting.map(|(human, project)| (human.id(), project.clone())));
            all.extend(saved.unreadable.iter().cloned());
        }
        all.into_iter().collect()
    }

    /// Projects that this person can read now.
    pub(crate) async fn shared(
        &self,
        caller: Caller,
    ) -> Result<(Vec<(String, String)>, ProjectPermit), Invalid> {
        self.ready(&caller.authority).await?;
        let human = caller.target.human;
        let pins: Vec<_> = self
            .shares
            .lock()
            .iter()
            .filter(|((id, _), _)| *id == human)
            .filter_map(|((_, project), share)| {
                Some((project.clone(), share.clone(), file_epoch(project)?))
            })
            .collect();
        let shares = self.shares.clone();
        self.store
            .call(move |mut requests| {
                let names: HashMap<_, _> = requests.projects()?.into_iter().collect();
                let mut open = Vec::new();
                let mut entries = Vec::new();
                for (project, share, epoch) in pins {
                    let Some(name) = names.get(&project) else {
                        continue;
                    };
                    if caller.check(&mut requests, &project, &share.pin).is_ok() {
                        entries.push(Opening {
                            key: (human, project.clone()),
                            epoch,
                            opening: share.opening,
                        });
                        open.push((project, name.clone()));
                    }
                }
                Ok((
                    open,
                    ProjectPermit {
                        caller,
                        shares,
                        entries,
                    },
                ))
            })
            .await
            .map_err(|_| Invalid)
    }

    /// Read for a recipient. Access is checked before the read and again
    /// before the result leaves the store thread.
    pub(crate) async fn read<T: Send + 'static>(
        &self,
        caller: Caller,
        project: String,
        read: impl FnOnce(&Requests<'_>, &str) -> vis_store::Result<T> + Send + 'static,
    ) -> Result<(T, ProjectPermit), Invalid> {
        self.ready(&caller.authority).await?;
        let key = (caller.target.human, project);
        let epoch = file_epoch(&key.1).ok_or(Invalid)?;
        let share = self.shares.lock().get(&key).cloned().ok_or(Invalid)?;
        let shares = self.shares.clone();
        self.store
            .call(move |mut requests| {
                let project = &key.1;
                caller.check(&mut requests, project, &share.pin)?;
                let value = read(&requests, project)?;
                caller.check(&mut requests, project, &share.pin)?;
                if !shares
                    .lock()
                    .get(&key)
                    .is_some_and(|s| Arc::ptr_eq(&s.opening, &share.opening))
                {
                    return Err(vis_store::Error::Closed);
                }
                Ok((
                    value,
                    ProjectPermit {
                        caller,
                        shares,
                        entries: vec![Opening {
                            key,
                            opening: share.opening,
                            epoch,
                        }],
                    },
                ))
            })
            .await
            .map_err(|_| Invalid)
    }

    /// Files of a shared project, by relative path. One call holds no state: it checks
    /// the share, reads, and checks again before the result leaves the store thread.
    /// A project without a folder refuses, as an unknown project does.
    pub(crate) async fn files(
        &self,
        caller: Caller,
        project: String,
        query: FileQuery,
    ) -> Result<(FileReply, FilePermit), Invalid> {
        self.ready(&caller.authority).await?;
        let key = (caller.target.human, project);
        let (pin, approval) = self
            .shares
            .lock()
            .get(&key)
            .and_then(|share| Some((share.pin.clone(), share.files.clone()?)))
            .ok_or(Invalid)?;
        let turn = self.readers.lock().entry(key.0).or_default().clone();
        let turn = turn.lock_owned().await;
        let shares = self.shares.clone();
        let folders = self.folders.clone();
        self.store
            .call(move |mut requests| {
                // Also when the request has ended, the next read waits for this one.
                let _turn = turn;
                let permit = FilePermit {
                    caller,
                    shares,
                    key,
                    approval,
                };
                permit.if_shared(()).ok_or(vis_store::Error::Closed)?;
                let caller = &permit.caller;
                let project = &permit.key.1;
                // An archived project is closed, as it is for sessions.
                let root = requests.shareable(project)?;
                check(&folders, project, root.as_deref())?;
                caller.check(&mut requests, project, &pin)?;
                let reply = caller.files(&mut requests, project, &pin, &query)?;
                let root = requests.shareable(project)?;
                check(&folders, project, root.as_deref())?;
                caller.check(&mut requests, project, &pin)?;
                permit.if_shared(()).ok_or(vis_store::Error::Closed)?;
                Ok((reply, permit))
            })
            .await
            .map_err(|_| Invalid)
    }

    /// End every share of a removed person.
    pub(crate) async fn forget(
        &self,
        human: HumanId,
        authority: &Authority<Roster>,
    ) -> Result<(), Invalid> {
        // Records first: a request that stops here must not bring access back later.
        let mut held = Vec::new();
        let mut ended = self.record(|saved| {
            saved.retry();
            // A restore that runs now can still grant these.
            let own = saved.pending.iter().filter(|(id, _)| id.id() == human.id());
            held.extend(own.map(|(_, project)| project.clone()));
            saved.pending.retain(|(id, _)| id.id() != human.id());
            saved.delete_person(human.id().as_bytes())
        });
        // Wait for a share or a restore that already runs. Its right is then in the list,
        // and its record goes away here. A later share refuses this person.
        let mut admin = self.admin.lock().await;
        let late = self.record(|saved| saved.delete_person(human.id().as_bytes()));
        // The first use after a start also settles the shares of the other people.
        let restored = self.restore(&mut admin, authority).await;
        drop(admin);
        ended = late.and(restored).and(ended);
        for (id, project) in self.shares() {
            if id == human.id() && !held.contains(&project) {
                held.push(project);
            }
        }
        // Try each one. One failure must not keep the other shares.
        for project in held {
            ended = self.withdraw(human, project, authority).await.and(ended);
        }
        ended.and(self.check_records())
    }

    /// Works for a project or a person that no longer exists.
    pub(crate) async fn withdraw(
        &self,
        human: HumanId,
        project: String,
        authority: &Authority<Roster>,
    ) -> Result<(), Invalid> {
        // The store takes any spelling of an ID here. The records keep one.
        let project = project.to_ascii_lowercase();
        let mut admin = self.admin.lock().await;
        // Close the reads first. Then try to delete the record and, also when that fails, to
        // take back the right in the store. Reads stay closed if either one fails. A read
        // that passed its last check before this can still arrive.
        self.closing(human, &project);
        let record = self.record(|saved| {
            saved.retry();
            saved.end(human, &project)
        });
        // This share has left the queue, so only the other saved shares open here.
        let restored = self.restore(&mut admin, authority).await;
        self.undo(&mut admin, human, project).await?;
        // Also an error when the record of another ended share is still there.
        record.and(restored).and(self.check_records())
    }

    /// End the share of a person whose identity cannot be read. If the identity became
    /// unreadable after this run opened the share, reads work until this call. This closes
    /// the reads and tries to delete the record. It does not open other saved shares. The
    /// store cannot end an open right without the identity, so then the owner gets an error
    /// and still sees the share in the list.
    pub(crate) async fn withdraw_unreadable(
        &self,
        id: [u8; 32],
        project: String,
    ) -> Result<(), Invalid> {
        let project = project.to_ascii_lowercase();
        let _admin = self.admin.lock().await;
        let is_this =
            |(person, held): &&(IdentityId, String)| *person.as_bytes() == id && *held == project;
        let live = self.shares.lock().keys().find(is_this).cloned();
        if let Some(live) = live {
            self.stuck.lock().insert(live.clone());
            self.shares.lock().remove(&live);
        }
        self.record(|saved| {
            saved.retry();
            saved.settle(&id, &project);
            saved.delete(&id, &project)
        })?;
        let is_stuck = self.stuck.lock().iter().any(|held| is_this(&held));
        if is_stuck {
            return Err(Invalid);
        }
        self.check_records()
    }
}

fn is_member(authority: &Authority<Roster>, human: HumanId) -> Result<bool, Invalid> {
    let people = authority.registry(|roster| Ok(roster.people()))?;
    Ok(people.iter().any(|(id, _)| *id == human.id()))
}

impl Saved {
    fn settle(&mut self, id: &[u8; 32], project: &str) {
        self.pending
            .retain(|(human, held)| human.id().as_bytes() != id || held != project);
        self.unreadable
            .retain(|(person, held)| person.as_bytes() != id || held != project);
    }

    fn is_ready(&self) -> bool {
        self.pending.is_empty()
    }

    /// Leave the queue and delete the record in one step, under one lock. So a failed
    /// delete cannot open the share later, and `check_records` never misses it.
    fn end(&mut self, human: HumanId, project: &str) -> Result<(), Invalid> {
        self.settle(human.id().as_bytes(), project);
        self.delete(human.id().as_bytes(), project)
    }

    fn delete(&mut self, id: &[u8; 32], project: &str) -> Result<(), Invalid> {
        self.clear_failed(id, project);
        let row = self.spaces.delete_share(id, project);
        row.map_err(|_| {
            glog!("Cannot delete the record of an ended project share. The next use tries again.");
            self.failed.push((*id, project.to_owned()));
            Invalid
        })
    }

    /// Delete every record of a removed person. A failure stays in `gone`.
    fn delete_person(&mut self, id: &[u8; 32]) -> Result<(), Invalid> {
        self.failed.retain(|(other, _)| other != id);
        self.gone.retain(|other| other != id);
        self.unreadable
            .retain(|(person, _)| person.as_bytes() != id);
        let rows = self.spaces.delete_shares_of(id);
        rows.map_err(|_| {
            glog!(
                "Cannot delete the project shares of a removed person. The next use tries again."
            );
            self.gone.push(*id);
            Invalid
        })
    }

    fn clear_failed(&mut self, id: &[u8; 32], project: &str) {
        self.failed
            .retain(|(other, held)| other != id || held != project);
    }

    fn retry(&mut self) {
        for (id, project) in std::mem::take(&mut self.failed) {
            // A new failure puts it back in the list.
            let _ = self.delete(&id, &project);
        }
        for id in std::mem::take(&mut self.gone) {
            let _ = self.delete_person(&id);
        }
    }
}

impl Caller {
    fn files(
        &self,
        requests: &mut Requests<'_>,
        project: &str,
        pin: &Pin,
        query: &FileQuery,
    ) -> vis_store::Result<FileReply> {
        let closed = || vis_store::Error::Closed;
        let parties = self.people.parties(self.target).map_err(|_| closed())?;
        let client = || Client {
            authority: &*self.authority,
            credential: &self.credential,
            target: self.target,
            parties: &parties,
        };
        let mut reply = None;
        match query {
            FileQuery::Search(text) => requests.file_names(client(), project, pin, text)?.publish(
                requests,
                client(),
                |v, more| reply = Some(FileReply::Names(v, more)),
            )?,
            FileQuery::Suggest(text) => requests
                .file_suggestions(client(), project, pin, text)?
                .publish(requests, client(), |v, more| {
                    reply = Some(FileReply::Names(v, more))
                })?,
            FileQuery::Preview(path) => requests
                .file_size(client(), project, pin, path)?
                .preview(requests, client())?
                .publish(requests, client(), |v| reply = Some(FileReply::Text(v)))?,
            FileQuery::Download(path) => requests
                .file_size(client(), project, pin, path)?
                .download(requests, client())?
                .publish(requests, client(), |v| reply = Some(FileReply::Bytes(v)))?,
        }
        reply.ok_or_else(closed)
    }

    fn check(
        &self,
        requests: &mut Requests<'_>,
        project: &str,
        pin: &Pin,
    ) -> vis_store::Result<()> {
        let parties = self
            .people
            .parties(self.target)
            .map_err(|_| vis_store::Error::Closed)?;
        let client = Client {
            authority: &self.authority,
            credential: &self.credential,
            target: self.target,
            parties: &parties,
        };
        requests.perform(&client, project, pin, Action::Read, || Ok(()))
    }
}
