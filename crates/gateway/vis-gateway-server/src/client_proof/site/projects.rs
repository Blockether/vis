//! Read-only shares of projects in the main store. The portal checks the owner
//! first. Shares live in memory: they end at withdrawal or at a gateway stop.
use super::{Authority, Credential, Histories, IdentityId, Invalid, Roster, Target};
use crate::client_proof::authority::Client;
use crate::store::project_admin::{Action, Pin, ProjectAdmin, ProjectStore, Requests, Right};
use std::{collections::HashMap, sync::Arc};
use tokio::sync::Mutex;
use vis_codec::lock::Lock;
use vis_crypto::genesis::HumanId;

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
    Names(Vec<String>),
    Text(String),
    Bytes(Vec<u8>),
}

/// Handles for deferred requests.
#[derive(Clone)]
pub(crate) struct Projects {
    pub(super) store: ProjectStore,
    /// Every change holds this lock until its pin is recorded.
    pub(super) admin: Arc<Mutex<ProjectAdmin>>,
    shares: Arc<Lock<HashMap<(IdentityId, String), Pin>>>,
}

impl Projects {
    pub(crate) fn new(store: ProjectStore, admin: ProjectAdmin) -> Self {
        Self {
            store,
            admin: Arc::new(Mutex::new(admin)),
            shares: Arc::default(),
        }
    }

    /// Only after the portal checked the live owner.
    pub(crate) async fn share(&self, human: HumanId, project: String) -> Result<(), Invalid> {
        let mut admin = self.admin.lock().await;
        let id = project.clone();
        self.store
            .call(move |requests| requests.shareable(&id))
            .await
            .map_err(|_| Invalid)?;
        let pin = admin
            .grant(human, &project, vec![(Right::Read, u64::MAX)])
            .await
            .map_err(|_| Invalid)?;
        self.shares.lock().insert((human.id(), project), pin);
        Ok(())
    }

    /// Every active project, for the owner only.
    pub(crate) async fn all(&self) -> Result<Vec<(String, String)>, Invalid> {
        self.store
            .call(|requests| requests.projects())
            .await
            .map_err(|_| Invalid)
    }

    /// Who can read what: person and project.
    pub(crate) fn shares(&self) -> Vec<(IdentityId, String)> {
        self.shares.lock().keys().cloned().collect()
    }

    /// Projects that this person can read now.
    pub(crate) async fn shared(&self, caller: Caller) -> Result<Vec<(String, String)>, Invalid> {
        let human = caller.target.human;
        let pins: Vec<_> = self
            .shares
            .lock()
            .iter()
            .filter(|((id, _), _)| *id == human)
            .map(|((_, project), pin)| (project.clone(), pin.clone()))
            .collect();
        self.store
            .call(move |mut requests| {
                let names: HashMap<_, _> = requests.projects()?.into_iter().collect();
                let mut open = Vec::new();
                for (project, pin) in pins {
                    let Some(name) = names.get(&project) else {
                        continue;
                    };
                    if caller.check(&mut requests, &project, &pin).is_ok() {
                        open.push((project, name.clone()));
                    }
                }
                Ok(open)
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
    ) -> Result<T, Invalid> {
        let key = (caller.target.human, project);
        let pin = self.shares.lock().get(&key).cloned().ok_or(Invalid)?;
        let (_, project) = key;
        self.store
            .call(move |mut requests| {
                caller.check(&mut requests, &project, &pin)?;
                let value = read(&requests, &project)?;
                caller.check(&mut requests, &project, &pin)?;
                Ok(value)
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
    ) -> Result<FileReply, Invalid> {
        let key = (caller.target.human, project);
        let pin = self.shares.lock().get(&key).cloned().ok_or(Invalid)?;
        let (_, project) = key;
        self.store
            .call(move |mut requests| {
                // An archived project is closed, as it is for sessions.
                requests.shareable(&project)?;
                caller.check(&mut requests, &project, &pin)?;
                let reply = caller.files(&mut requests, &project, &pin, &query)?;
                requests.shareable(&project)?;
                caller.check(&mut requests, &project, &pin)?;
                Ok(reply)
            })
            .await
            .map_err(|_| Invalid)
    }

    /// End every share of a removed person.
    pub(crate) async fn forget(&self, human: HumanId) -> Result<(), Invalid> {
        let held: Vec<_> = self
            .shares()
            .into_iter()
            .filter(|(id, _)| *id == human.id())
            .collect();
        for (_, project) in held {
            self.withdraw(human, project).await?;
        }
        Ok(())
    }

    /// Works for a project or a person that no longer exists.
    pub(crate) async fn withdraw(&self, human: HumanId, project: String) -> Result<(), Invalid> {
        let mut admin = self.admin.lock().await;
        admin.withdraw(human, &project).await.map_err(|_| Invalid)?;
        self.shares.lock().remove(&(human.id(), project));
        Ok(())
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
                |v| reply = Some(FileReply::Names(v)),
            )?,
            FileQuery::Suggest(text) => requests
                .file_suggestions(client(), project, pin, text)?
                .publish(requests, client(), |v| reply = Some(FileReply::Names(v)))?,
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
