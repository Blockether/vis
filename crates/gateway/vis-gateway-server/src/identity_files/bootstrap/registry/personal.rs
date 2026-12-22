//! Host-only first entry. The host protects this dedicated root against
//! rollback and same-UID mutation. It serializes membership and quota changes
//! with entry. No runtime, path, database handle or bearer leaves this module.
use super::{Custodian, read_record};
use crate::{
    client_proof::{
        authority::Authority,
        credentials::{Approved, Credential},
        enrollment::{ClientPurpose, Parties, Target},
        session,
    },
    identity_files::LocalFiles,
};
use std::{
    ffi::CString,
    fs,
    os::unix::fs::{DirBuilderExt, MetadataExt},
    path::Path,
};
use vis_codec::etag::sha256;
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::{SqliteStore, ownership::session::Binding};
use zeroize::Zeroizing;

const AREAS: [&str; 5] = ["files", "sessions", "artifacts", "checkpoints", "runtime"];

/// The host supplies a stable admission ID, distinct on rejoin. No implicit
/// restoration. A role change or a second device does not change this ID.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Membership {
    pub role: Role,
    pub admission: [u8; 32],
}

/// Live host policy. Missing or uncertain state denies. Reserve the entire
/// namespace idempotently before creation, including aggregate quotas. Never
/// reset counters on retry. Confirm confinement and limits before publication.
pub trait Policy {
    fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid>;
    fn reserve(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        admission: [u8; 32],
    ) -> Result<(), Invalid>;
    fn isolated(&self, gateway: IdentityId, human: IdentityId, root: &Path) -> Result<(), Invalid>;
}

/// Only an opaque project ID. The name is always Personal. Never treat this
/// result as authorization to read a session or start a process.
#[derive(Debug, Eq, PartialEq)]
pub struct Personal {
    pub id: String,
}

fn directory(path: &Path) -> Result<LocalFiles, Invalid> {
    LocalFiles::open(path, Custodian::Gateway).map_err(|_| Invalid)
}

fn create(path: &Path) -> Result<(), Invalid> {
    fs::DirBuilder::new()
        .mode(0o700)
        .create(path)
        .map_err(|_| Invalid)?;
    directory(path)?;
    Ok(())
}

fn pin(bytes: &mut Vec<u8>, meta: &fs::Metadata) {
    bytes.extend_from_slice(&meta.dev().to_be_bytes());
    bytes.extend_from_slice(&meta.ino().to_be_bytes());
}

// Validate before opening SQLite, which otherwise creates missing stores
// and replaces a lost keyring. Host-only state is never mounted in a guest.
fn fingerprint(
    root: &Path,
    admission: &[u8; 32],
    row: &str,
    project: &str,
) -> Result<([u8; 32], fs::File), Invalid> {
    let mut bytes = b"vis:personal\0".to_vec();
    bytes.extend_from_slice(root.as_os_str().as_encoded_bytes());
    bytes.extend_from_slice(admission);
    bytes.extend_from_slice(row.as_bytes());
    bytes.extend_from_slice(project.as_bytes());
    let mut files = None;
    for path in std::iter::once(root.to_owned()).chain(AREAS.map(|name| root.join(name))) {
        let handle = directory(&path)?.dir;
        pin(&mut bytes, &handle.metadata().map_err(|_| Invalid)?);
        if path == root.join("files") {
            files = Some(handle);
        }
    }
    let store = root.join("sessions");
    for entry in fs::read_dir(&store).map_err(|_| Invalid)? {
        let entry = entry.map_err(|_| Invalid)?;
        let meta = entry.path().symlink_metadata().map_err(|_| Invalid)?;
        if !meta.is_file() || meta.nlink() != 1 {
            return Err(Invalid);
        }
    }
    let db = store
        .join("store.db")
        .symlink_metadata()
        .map_err(|_| Invalid)?;
    if !db.is_file() || db.len() == 0 || db.nlink() != 1 {
        return Err(Invalid);
    }
    pin(&mut bytes, &db);
    // A new store has exactly one key record. Rotation needs a new host pin.
    let key = Zeroizing::new(
        read_record(&directory(&store)?.dir, c"secret.key")
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?,
    );
    if key.len() != 44 {
        return Err(Invalid);
    }
    bytes.extend_from_slice(&sha256(&key));
    Ok((sha256(&bytes), files.ok_or(Invalid)?))
}

fn text(bytes: &[u8]) -> Result<&str, Invalid> {
    std::str::from_utf8(bytes)
        .ok()
        .filter(|s| vis_codec::id::is_uuid(s))
        .ok_or(Invalid)
}

/// Only the trusted project administrator may consume this pin. It does
/// not confer any rights on the human or on the device entering Personal.
pub(crate) struct Files {
    project: Personal,
    gateway: IdentityId,
    human: IdentityId,
    directory: fs::File,
    base: (u64, u64),
}

impl Files {
    pub(crate) fn into_parts(self) -> (String, IdentityId, IdentityId, fs::File, (u64, u64)) {
        (
            self.project.id,
            self.gateway,
            self.human,
            self.directory,
            self.base,
        )
    }
}

impl Personal {
    /// Call on every authenticated interactive entry, never at solo startup.
    pub fn enter<R: Approved>(
        authority: &Authority<R>,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        base: &Path,
        policy: &impl Policy,
    ) -> Result<Self, Invalid> {
        Self::enter_files(authority, credential, target, parties, base, policy)
            .map(|files| files.project)
    }

    pub(crate) fn enter_files<R: Approved>(
        authority: &Authority<R>,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        base: &Path,
        policy: &impl Policy,
    ) -> Result<Files, Invalid> {
        // Wait outside the authority mutex. Validate after taking the lock,
        // never spend the credential lifetime waiting inside the commit.
        let pins = directory(base)?;
        pins.dir.lock().map_err(|_| Invalid)?;
        authority.dispatch(credential, target, parties, || {
            if target.client_purpose != ClientPurpose::Interactive {
                return Err(Invalid);
            }
            Ok(|| Self::ensure(&pins, base, target.gateway, target.human, policy))
        })
    }

    fn ensure(
        pins: &LocalFiles,
        base: &Path,
        gateway: IdentityId,
        human: IdentityId,
        policy: &impl Policy,
    ) -> Result<Files, Invalid> {
        let membership = policy.active(gateway, human)?;
        if !matches!(membership.role, Role::Owner | Role::Admin | Role::Member) {
            return Err(Invalid);
        }
        let label = session::label(gateway, human);
        let root = base.join(&label);
        let name = CString::new(format!("{label}.pin")).map_err(|_| Invalid)?;
        let intent = CString::new(format!("{label}.intent")).map_err(|_| Invalid)?;
        let read = |key| read_record(&pins.dir, key).map_err(|_| Invalid);
        let existing = read(&name)?;
        let fresh = existing.is_none();
        let reserved = read(&intent)?;
        let files = root.join("files");
        let path = files.to_str().ok_or(Invalid)?;
        let sessions = root.join("sessions");
        let (row, id, seal, directory) = match (reserved, existing) {
            (None, None) => {
                policy.reserve(gateway, human, membership.admission)?;
                pins.install(&intent, &[&membership.admission])
                    .map_err(|_| Invalid)?;
                create(&root)?;
                for area in AREAS {
                    create(&root.join(area))?;
                }
                let store = SqliteStore::open(&sessions).map_err(|_| Invalid)?;
                let row = session::provision(&store, gateway, human)?;
                let project = store
                    .project_create(&NewProject {
                        owner_id: Some(row.clone()),
                        name: "Personal".into(),
                        root: Some(path.into()),
                        ..Default::default()
                    })
                    .map_err(|_| Invalid)?;
                drop(store);
                for dir in [&sessions, &root] {
                    directory(dir)?.dir.sync_all().map_err(|_| Invalid)?;
                }
                let (seal, directory) =
                    fingerprint(&root, &membership.admission, &row, &project.id)?;
                (row, project.id, seal, directory)
            }
            (Some(held), Some(record)) if held == membership.admission && record.len() == 104 => {
                let row = text(&record[..36])?.to_owned();
                let id = text(&record[36..72])?.to_owned();
                let (seal, directory) = fingerprint(&root, &membership.admission, &row, &id)?;
                if seal != record[72..] {
                    return Err(Invalid);
                }
                policy.reserve(gateway, human, membership.admission)?;
                (row, id, seal, directory)
            }
            _ => return Err(Invalid),
        };
        let store = SqliteStore::open(&sessions).map_err(|_| Invalid)?;
        Binding {
            row: row.clone(),
            subject: label,
        }
        .verify(&store)
        .map_err(|_| Invalid)?;
        let project = store
            .project_get(&id)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        if project.owner_id != row
            || project.root.as_deref() != Some(path)
            || project.name != "Personal"
            || project.archived_at.is_some()
        {
            return Err(Invalid);
        }
        policy.isolated(gateway, human, &root)?;
        if policy.active(gateway, human)? != membership {
            return Err(Invalid);
        }
        if fresh {
            pins.install(&name, &[row.as_bytes(), id.as_bytes(), &seal])
                .map_err(|_| Invalid)?;
        } else {
            // A previous rename may have succeeded but failed its directory sync.
            pins.dir.sync_all().map_err(|_| Invalid)?;
        }
        // Never duplicate the descriptor holding the first-entry lock.
        let base = pins.dir.metadata().map_err(|_| Invalid)?;
        Ok(Files {
            base: (base.dev(), base.ino()),
            project: Self { id },
            gateway,
            human,
            directory,
        })
    }
}
