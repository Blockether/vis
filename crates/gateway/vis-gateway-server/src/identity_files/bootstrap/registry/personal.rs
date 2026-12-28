//! Host-only first entry. The host protects this dedicated root against
//! rollback and same-UID mutation. It serializes membership and quota changes
//! with entry. No runtime, path, database handle or bearer leaves this module.
use super::{Custodian, read_record};
use crate::{
    client_proof::{
        authority::{Authority, Client},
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
    path::{Path, PathBuf},
};
use vis_codec::etag::sha256;
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::{
        Binding, HistoryMessage,
        browse::{Page, Query, View},
    },
};
use zeroize::Zeroizing;

pub(super) const AREAS: [&str; 5] = ["files", "sessions", "artifacts", "checkpoints", "runtime"];

/// The host supplies a stable admission ID, distinct on rejoin. No implicit
/// restoration. A role change or a second device does not change this ID.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Membership {
    pub role: Role,
    pub admission: [u8; 32],
    /// A fresh admission of a previously removed identity.
    pub returning: bool,
}

impl Membership {
    pub(crate) fn label(self, gateway: IdentityId, human: IdentityId) -> String {
        session::personal_label(gateway, human, self.returning.then_some(self.admission))
    }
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

pub(super) fn directory(path: &Path) -> Result<LocalFiles, Invalid> {
    LocalFiles::open(path, Custodian::Gateway).map_err(|_| Invalid)
}

pub(super) fn create(path: &Path) -> Result<(), Invalid> {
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
pub(super) fn fingerprint(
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
            files = Some(handle.try_clone().map_err(|_| Invalid)?);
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

pub(super) fn text(bytes: &[u8]) -> Result<&str, Invalid> {
    std::str::from_utf8(bytes)
        .ok()
        .filter(|s| vis_codec::id::is_uuid(s))
        .ok_or(Invalid)
}

/// Only the trusted project administrator may consume this pin. It does
/// not confer any rights on the human or on the device entering Personal.
pub(crate) struct Files {
    project: Personal,
    owner: String,
    membership: Membership,
    label: String,
    gateway: IdentityId,
    human: IdentityId,
    directory: fs::File,
    base: (u64, u64),
}

/// The place of one admitted person in the main store.
pub(crate) struct MainPin {
    base: PathBuf,
    label: String,
    admission: [u8; 32],
}

impl MainPin {
    /// Recover only an existing assignment. Unlike first login this must not
    /// create a member, a directory, a project or a replacement pin.
    pub(crate) fn existing(
        base: &Path,
        gateway: IdentityId,
        human: IdentityId,
        membership: Membership,
        store: &SqliteStore,
    ) -> Result<(PathBuf, String), Invalid> {
        if !matches!(membership.role, Role::Admin | Role::Member) || membership.admission == [0; 32]
        {
            return Err(Invalid);
        }
        let pins = directory(base)?;
        pins.dir.try_lock().map_err(|_| Invalid)?;
        let label = membership.label(gateway, human);
        let read = |suffix: &str| {
            let name = CString::new(format!("{label}.{suffix}")).map_err(|_| Invalid)?;
            read_record(&pins.dir, &name)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)
        };
        let admission = membership.admission;
        let main = read("main")?;
        if main.len() != 68 || main[..32] != admission || read("intent")? != admission {
            return Err(Invalid);
        }
        let row = text(&main[32..])?.to_owned();
        let record = read("pin")?;
        if record.len() != 104 {
            return Err(Invalid);
        }
        let (seal, _files) = fingerprint(
            &base.join(&label),
            &admission,
            text(&record[..36])?,
            text(&record[36..72])?,
        )?;
        if record[72..] != seal {
            return Err(Invalid);
        }
        let pin = Self {
            base: base.to_owned(),
            label,
            admission,
        };
        let files = pin.files()?;
        Binding {
            row: row.clone(),
            subject: pin.label,
        }
        .verify(store)
        .map_err(|_| Invalid)?;
        let root = files.to_str().ok_or(Invalid)?;
        let project = store
            .project_get_by_root(Some(&row), root)
            .map_err(|_| Invalid)?
            .ok_or(Invalid)?;
        if project.archived_at.is_some()
            || project.owner_id != row
            || project.root.as_deref() != Some(root)
        {
            return Err(Invalid);
        }
        Ok((files, row))
    }

    pub(crate) fn admission(&self) -> [u8; 32] {
        self.admission
    }

    /// The real path of the project files.
    pub(crate) fn files(&self) -> Result<PathBuf, Invalid> {
        let base = fs::canonicalize(&self.base).map_err(|_| Invalid)?;
        Ok(base.join(&self.label).join("files"))
    }

    /// The first call makes the row and pins it. A stop between both leaves a row
    /// that nobody owns. A pin without its row is an error, never a new start.
    /// Call it only on the store thread, which runs one call at a time.
    pub(crate) fn row(&self, store: &SqliteStore) -> Result<String, Invalid> {
        let pins = directory(&self.base)?;
        let name = CString::new(format!("{}.main", self.label)).map_err(|_| Invalid)?;
        let row = match read_record(&pins.dir, &name).map_err(|_| Invalid)? {
            Some(record) if record.len() == 68 && record[..32] == self.admission => {
                text(&record[32..])?.to_owned()
            }
            Some(_) => return Err(Invalid),
            None => {
                let row = vis_store_sqlite::ownership::session::provision(store, &self.label)
                    .map_err(|_| Invalid)?;
                pins.install(&name, &[&self.admission, row.as_bytes()])
                    .map_err(|_| Invalid)?;
                row
            }
        };
        let binding = Binding {
            row: row.clone(),
            subject: self.label.clone(),
        };
        binding.verify(store).map_err(|_| Invalid)?;
        Ok(row)
    }
}

impl Files {
    pub(crate) fn main_pin(&self, base: &Path) -> MainPin {
        MainPin {
            base: base.to_owned(),
            label: self.label.clone(),
            admission: self.membership.admission,
        }
    }

    /// The row of this person in the own store.
    pub(crate) fn owner_pin(&self) -> String {
        self.owner.clone()
    }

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
            Ok(|| Self::ensure(&pins, base, target.gateway, target.human, policy, None))
        })
    }

    fn ensure(
        pins: &LocalFiles,
        base: &Path,
        gateway: IdentityId,
        human: IdentityId,
        policy: &impl Policy,
        selected: Option<&str>,
    ) -> Result<Files, Invalid> {
        let membership = policy.active(gateway, human)?;
        if !matches!(membership.role, Role::Owner | Role::Admin | Role::Member) {
            return Err(Invalid);
        }
        let label = membership.label(gateway, human);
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
            (None, None) if selected.is_none() => {
                policy.reserve(gateway, human, membership.admission)?;
                pins.install(&intent, &[&membership.admission])
                    .map_err(|_| Invalid)?;
                create(&root)?;
                for area in AREAS {
                    create(&root.join(area))?;
                }
                let store = SqliteStore::open(&sessions).map_err(|_| Invalid)?;
                let row = vis_store_sqlite::ownership::session::provision(&store, &label)
                    .map_err(|_| Invalid)?;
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
                if selected.is_some_and(|expected| expected != id) {
                    return Err(Invalid);
                }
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
            subject: label.clone(),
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
            owner: row,
            membership,
            label,
            gateway,
            human,
            directory,
        })
    }
}

impl Personal {
    pub(crate) fn create_session<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        project: &str,
    ) -> Result<String, Invalid> {
        Self::with_project(
            client,
            base,
            policy,
            project,
            |binding, store, path, live| {
                binding
                    .create_personal(store, project, path, live)
                    .map_err(|_| Invalid)
            },
        )
    }

    /// One page of the sessions of this project, newest first.
    pub(crate) fn sessions<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        project: &str,
        offset: u32,
    ) -> Result<Page, Invalid> {
        Self::with_project(client, base, policy, project, |binding, store, _, live| {
            let query = Query {
                view: View::Sessions,
                project: Some(project),
                group: None,
                session: None,
                text: "",
                limit: 100,
                offset,
            };
            let page = binding.browse(store, query).map_err(|_| Invalid)?;
            live().then_some(page).ok_or(Invalid)
        })
    }

    #[cfg(test)]
    pub(crate) fn session_title<R: Approved>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        project: &str,
        id: &str,
    ) -> Result<Option<String>, Invalid> {
        Self::with_project(
            client,
            base,
            policy,
            project,
            |binding, store, path, live| {
                let title = binding
                    .personal_title(store, project, path, id)
                    .map_err(|_| Invalid)?;
                live().then_some(title).ok_or(Invalid)
            },
        )
    }

    // Prepare the reply before the last lease check. The synchronous handoff
    // stays under the authority lock so removal cannot race publication.
    pub(crate) fn history<R: Approved, Publish: FnOnce()>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        project: &str,
        id: &str,
        prepare: impl FnOnce(Option<String>, Vec<HistoryMessage>) -> Publish,
    ) -> Result<(), Invalid> {
        Self::with_project(
            client,
            base,
            policy,
            project,
            |binding, store, path, live| {
                let (title, messages) = binding
                    .personal_history(store, project, path, id)
                    .map_err(|_| Invalid)?;
                let publish = prepare(title, messages);
                live().then(publish).ok_or(Invalid)
            },
        )
    }

    /// The caller supplies only IDs. Resolve the owner, store and project
    /// root from the current admission, including on reconnect.
    fn with_project<R: Approved, T>(
        client: Client<'_, R>,
        base: &Path,
        policy: &impl Policy,
        project: &str,
        operation: impl FnOnce(&Binding, &SqliteStore, &str, &dyn Fn() -> bool) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        let Client {
            authority,
            credential,
            target,
            parties,
        } = client;
        // Serialize the entire operation with admission, including store reopen.
        let pins = directory(base)?;
        pins.dir.lock().map_err(|_| Invalid)?;
        let files = authority.interactive(credential, target, parties, |_| {
            Self::ensure(
                &pins,
                base,
                target.gateway,
                target.human,
                policy,
                Some(project),
            )
        })??;
        let subject = files.label;
        let root = base.join(&subject);
        let store = SqliteStore::open(root.join("sessions")).map_err(|_| Invalid)?;
        let path = root.join("files");
        let path = path.to_str().ok_or(Invalid)?;
        let binding = Binding {
            row: files.owner,
            subject,
        };
        authority.interactive(credential, target, parties, |proof| {
            operation(&binding, &store, path, &|| {
                policy
                    .active(target.gateway, target.human)
                    .is_ok_and(|member| member == files.membership)
                    && proof.current()
            })
        })?
    }
}
