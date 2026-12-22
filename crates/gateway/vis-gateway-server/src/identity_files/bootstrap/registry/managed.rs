//! Private host operation. The host protects this dedicated base against
//! rollback and same-UID mutation and serializes policy changes with publish.
//! Only a published pin counts. Never adopt interrupted project directories.
use super::{
    personal::{self, Membership, directory},
    read_record,
};
use crate::{
    client_proof::{authority::Client, credentials::Approved, session},
    identity_files::LocalFiles,
    server::NativeRandom,
};
use std::{ffi::CString, path::Path};
use vis_codec::id::is_uuid;
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::{membership::Role, ports::Random};
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::{SqliteStore, ownership::session::Binding};

#[cfg(test)]
mod tests;

/// Check the live grant for this exact admission. Personal-only by default.
pub(crate) trait Policy: personal::Policy {
    fn granted(&self, _: IdentityId, _: IdentityId, _: Membership) -> bool {
        false
    }
}

/// Display metadata only. No path, session, execution or sharing capability.
#[derive(Debug, Eq, PartialEq)]
pub(crate) struct Managed {
    pub id: String,
    pub name: String,
}

struct Actor {
    gateway: IdentityId,
    human: IdentityId,
}

enum Request<'a> {
    Create(&'a str),
    Open(&'a str),
}

fn lock(base: &Path) -> Result<LocalFiles, Invalid> {
    let pins = directory(base)?;
    pins.dir.lock().map_err(|_| Invalid)?;
    Ok(pins)
}

fn display(name: &str) -> Result<(), Invalid> {
    if matches!(name, "" | "." | "..")
        || name.trim() != name
        || name.len() > 255
        || name.contains(['/', '\\', ':'])
        || name.contains(char::is_control)
    {
        return Err(Invalid);
    }
    Ok(())
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields, rename_all = "camelCase")]
struct CreateRequest {
    create_managed: ProjectName,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct ProjectName {
    name: String,
}

fn requested_name(body: &[u8]) -> Result<String, Invalid> {
    // Serde also accepts positional arrays for structs. Check both objects,
    // then decode the original bytes so duplicate keys are rejected.
    let fields: serde_json::Value = serde_json::from_slice(body).map_err(|_| Invalid)?;
    if !fields
        .get("createManaged")
        .is_some_and(serde_json::Value::is_object)
    {
        return Err(Invalid);
    }
    let input: CreateRequest = serde_json::from_slice(body).map_err(|_| Invalid)?;
    Ok(input.create_managed.name)
}

impl Managed {
    pub(crate) fn create_requested(
        client: Client<'_, impl Approved>,
        base: &Path,
        policy: &impl Policy,
        body: &[u8],
    ) -> Result<Self, Invalid> {
        Self::create(client, base, policy, &requested_name(body)?)
    }

    pub(crate) fn create<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        name: &str,
    ) -> Result<Self, Invalid> {
        Self::dispatch(client, base, policy, Request::Create(name))
    }

    pub(crate) fn open<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        id: &str,
    ) -> Result<Self, Invalid> {
        Self::dispatch(client, base, policy, Request::Open(id))
    }

    fn dispatch<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        request: Request<'_>,
    ) -> Result<Self, Invalid> {
        // Acquire the directory lock before entering the authority mutex.
        let pins = lock(base)?;
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let target = proof.target();
                Actor {
                    gateway: target.gateway,
                    human: target.human,
                }
                .resolve(&pins, base, policy, request, || proof.current())
            })?
    }
}

impl Actor {
    fn allowed(&self, policy: &impl Policy) -> Result<Membership, Invalid> {
        let member = policy.active(self.gateway, self.human)?;
        match member.role {
            Role::Owner => Ok(member),
            Role::Admin | Role::Member if policy.granted(self.gateway, self.human, member) => {
                Ok(member)
            }
            _ => Err(Invalid),
        }
    }

    fn resolve(
        &self,
        pins: &LocalFiles,
        base: &Path,
        policy: &impl Policy,
        request: Request<'_>,
        current: impl FnOnce() -> bool,
    ) -> Result<Managed, Invalid> {
        let member = self.allowed(policy)?;
        let subject = session::label(self.gateway, self.human);
        let pin = |id: &str| CString::new(format!("{subject}.{id}.managed")).map_err(|_| Invalid);
        let (slot, row, id, expected) = match request {
            Request::Create(name) => {
                display(name)?;
                policy.reserve(self.gateway, self.human, member.admission)?;
                let slot = NativeRandom.uuid().ok_or(Invalid)?;
                let root = base.join(&slot);
                personal::create(&root)?;
                for area in personal::AREAS {
                    personal::create(&root.join(area))?;
                }
                let sessions = root.join("sessions");
                let store = SqliteStore::open(&sessions).map_err(|_| Invalid)?;
                let row = session::provision(&store, self.gateway, self.human)?;
                let project = store
                    .project_create(&NewProject {
                        owner_id: Some(row.clone()),
                        name: name.into(),
                        root: Some(root.join("files").to_str().ok_or(Invalid)?.into()),
                        ..Default::default()
                    })
                    .map_err(|_| Invalid)?;
                drop(store);
                for dir in [&sessions, &root] {
                    directory(dir)?.dir.sync_all().map_err(|_| Invalid)?;
                }
                (slot, row, project.id, None)
            }
            Request::Open(id) => {
                if !is_uuid(id) {
                    return Err(Invalid);
                }
                let record = read_record(&pins.dir, &pin(id)?)
                    .map_err(|_| Invalid)?
                    .filter(|record| record.len() == 104)
                    .ok_or(Invalid)?;
                let slot = personal::text(&record[..36])?.to_owned();
                let row = personal::text(&record[36..72])?.to_owned();
                (slot, row, id.to_owned(), Some(record))
            }
        };
        let root = base.join(&slot);
        // Validate the host pin before SQLite can recreate a lost store or key.
        let (seal, _files) = personal::fingerprint(&root, &member.admission, &row, &id)?;
        if let Some(record) = &expected {
            if record[72..] != seal {
                return Err(Invalid);
            }
            policy.reserve(self.gateway, self.human, member.admission)?;
        }
        let store = SqliteStore::open(root.join("sessions")).map_err(|_| Invalid)?;
        Binding {
            row: row.clone(),
            subject: subject.clone(),
        }
        .verify(&store)
        .map_err(|_| Invalid)?;
        let project = store
            .project_get(&id)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        display(&project.name)?;
        if project.owner_id != row
            || project.archived_at.is_some()
            || project.root.as_deref() != Some(root.join("files").to_str().ok_or(Invalid)?)
            || matches!(request, Request::Create(name) if name != project.name)
        {
            return Err(Invalid);
        }
        policy.isolated(self.gateway, self.human, &root)?;
        if self.allowed(policy)? != member || !current() {
            return Err(Invalid);
        }
        if expected.is_none() {
            pins.install(&pin(&id)?, &[slot.as_bytes(), row.as_bytes(), &seal])
                .map_err(|_| Invalid)?;
        } else {
            pins.dir.sync_all().map_err(|_| Invalid)?;
        }
        Ok(Managed {
            id,
            name: project.name,
        })
    }
}
