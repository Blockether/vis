//! Explicit activation only. The host freezes the legacy store and directory
//! bindings through publication. This snapshot is never a runtime grant.
use super::{
    Activation, Conflict, Corrupt, Custodian, Installation, READ, StoreError, Unreadable, open_at,
    private,
};
use crate::identity_files::LocalFiles;
use std::{
    collections::BTreeMap,
    ffi::CString,
    fs::File,
    io::{self, Read},
    os::{fd::AsRawFd, unix::fs::MetadataExt},
    path::Path,
};
use vis_codec::etag::sha256;
use vis_store_sqlite::ownership::{Snapshot, inventory};

mod probe;

// Fail closed on separate mounts, including bind mounts that preserve device
// and inode. The launcher must freeze its mount namespace during activation.
#[cfg(any(target_os = "linux", test))]
fn check_mounts(table: &str, roots: &[&Path]) -> Result<(), StoreError> {
    let mut system = false;
    for line in table.lines() {
        let point = line.split(' ').nth(4).ok_or(Conflict)?;
        if point == "/" {
            system = true;
            continue;
        }
        // Do not guess at kernel octal escapes in a security boundary.
        let path = Path::new(point);
        if !path.is_absolute()
            || point.contains('\\')
            || roots
                .iter()
                .any(|root| root.starts_with(path) || path.starts_with(root))
        {
            return Err(Conflict);
        }
    }
    system.then_some(()).ok_or(Conflict)
}

type Binding = (u64, u64);
fn binding(path: &Path) -> Result<Binding, StoreError> {
    let meta = path.metadata().map_err(|_| Unreadable)?;
    if !meta.is_dir()
        || path.canonicalize().map_err(|_| Unreadable)?.as_os_str() != path.as_os_str()
    {
        return Err(Conflict);
    }
    Ok((meta.dev(), meta.ino()))
}

#[derive(Clone, Copy, Debug)]
struct LocalSlots<'a> {
    root: &'a Path,
    gateway: Binding,
    owner: Binding,
}

/// The host supplies approved roots independently of legacy rows. Keep the
/// handles open across staging. Protect the state and human key directories
/// even when an approved ancestor contains them.
#[derive(Clone, Debug)]
pub struct Migration<'a> {
    pub home: &'a Path,
    pub owner_slot: &'a Path,
    pub approved: &'a [(&'a Path, &'a File)],
    source: std::path::PathBuf,
    pinned: Binding,
    slots: Option<LocalSlots<'a>>,
}

fn source_binding(source: &Path) -> Result<Binding, StoreError> {
    let meta = source.symlink_metadata().map_err(|_| Unreadable)?;
    if !meta.is_file()
        || meta.nlink() != 1
        || source.canonicalize().map_err(|_| Unreadable)?.as_os_str() != source.as_os_str()
    {
        return Err(Conflict);
    }
    Ok((meta.dev(), meta.ino()))
}

fn disjoint(left: &Path, right: &Path) -> Result<(), StoreError> {
    for (path, other) in [(left, right), (right, left)] {
        let key = binding(other)?;
        for ancestor in path.ancestors() {
            if binding(ancestor)? == key {
                return Err(Conflict);
            }
        }
    }
    Ok(())
}

impl<'a> Migration<'a> {
    /// Pin the effective database before setup. Never open or create a missing store.
    pub fn new(
        home: &'a Path,
        owner_slot: &'a Path,
        approved: &'a [(&'a Path, &'a File)],
        database: &str,
    ) -> Result<Self, StoreError> {
        let source = crate::store::backend::Backend::parse(database.to_owned())
            .store_file()
            .ok_or(Conflict)?;
        let source = std::path::absolute(source).map_err(|_| Unreadable)?;
        let directory = source.parent().ok_or(Conflict)?;
        if directory.starts_with(owner_slot)
            || owner_slot.starts_with(directory)
            || home.starts_with(directory) && home != directory
        {
            return Err(Conflict);
        }
        let pinned = source_binding(&source)?;
        Ok(Self {
            home,
            owner_slot,
            approved,
            source,
            pinned,
            slots: None,
        })
    }
    pub(crate) fn file(&self) -> &Path {
        &self.source
    }

    pub(crate) fn bind_local<'b>(
        &'b self,
        gateway: &'b Path,
        startup: &super::Startup<'_>,
    ) -> Result<Migration<'b>, StoreError> {
        let owner = startup.local.as_ref().ok_or(Conflict)?;
        let opened = |dir: &File| -> Result<Binding, StoreError> {
            let meta = dir.metadata().map_err(|_| Unreadable)?;
            Ok((meta.dev(), meta.ino()))
        };
        let mut bound = self.clone();
        bound.slots = Some(LocalSlots {
            root: gateway,
            gateway: opened(&startup.gateway.files.dir)?,
            owner: opened(&owner.files.dir)?,
        });
        if self.home != startup.home || source_binding(&self.source)? != self.pinned {
            return Err(Conflict);
        }
        bound.check_slots()?;
        let directory = self.source.parent().ok_or(Conflict)?;
        disjoint(directory, gateway)?;
        disjoint(directory, self.owner_slot)?;
        for (root, _) in self.approved {
            bound.root(root)?;
        }
        #[cfg(target_os = "linux")]
        bound.check_store_mounts(
            &std::fs::read_to_string("/proc/self/mountinfo").map_err(|_| Unreadable)?,
        )?;
        Ok(bound)
    }

    fn check_slots(&self) -> Result<(), StoreError> {
        if let Some(LocalSlots {
            root,
            gateway,
            owner,
        }) = self.slots
            && (binding(root)? != gateway || binding(self.owner_slot)? != owner)
        {
            return Err(Conflict);
        }
        Ok(())
    }

    fn root(&self, path: &Path) -> Result<Binding, StoreError> {
        let (_, file) = self
            .approved
            .iter()
            .find(|(root, _)| root.as_os_str() == path.as_os_str())
            .ok_or(Conflict)?;
        let meta = file.metadata().map_err(|_| Unreadable)?;
        let id = binding(path)?;
        if id != (meta.dev(), meta.ino()) {
            return Err(Conflict);
        }
        for protected in [
            self.home,
            self.owner_slot,
            self.source.parent().ok_or(Conflict)?,
        ] {
            disjoint(path, protected)?;
        }
        if let Some(slots) = self.slots {
            disjoint(path, slots.root)?;
        }
        Ok(id)
    }
    #[cfg(any(target_os = "linux", test))]
    pub(crate) fn check_store_mounts(&self, table: &str) -> Result<(), StoreError> {
        // SQLite also reads sibling files such as store.db-wal.
        let mut paths = vec![
            self.home,
            self.owner_slot,
            self.source.parent().ok_or(Conflict)?,
        ];
        paths.extend(self.slots.map(|slots| slots.root));
        paths.extend(self.approved.iter().map(|(path, _)| *path));
        check_mounts(table, &paths)
    }

    fn snapshot(
        &self,
        pair: Installation,
        session: Option<&str>,
    ) -> Result<(Vec<u8>, Snapshot), StoreError> {
        self.check_slots()?;
        let owner = pair.owner.ok_or(Conflict)?;
        #[cfg(target_os = "linux")]
        self.check_store_mounts(
            &std::fs::read_to_string("/proc/self/mountinfo").map_err(|_| Unreadable)?,
        )?;
        if source_binding(&self.source)? != self.pinned {
            return Err(Conflict);
        }
        let snapshot = inventory(&self.source, *owner.as_bytes(), session).map_err(|_| Corrupt)?;
        if source_binding(&self.source)? != self.pinned {
            return Err(Conflict);
        }
        let data = &snapshot.inventory;
        let mut roots = BTreeMap::new();
        for path in data
            .projects
            .iter()
            .filter_map(|p| p.root.as_deref())
            .chain(data.states.iter().map(|s| s.root.as_str()))
        {
            if !roots.contains_key(path) {
                roots.insert(path, self.root(Path::new(path))?);
            }
        }
        self.check_slots()?;
        let manifest = (
            "vis:local-ownership",
            pair.gateway.as_bytes(),
            owner.as_bytes(),
            binding(self.home)?,
            binding(self.owner_slot)?,
            self.pinned.0,
            self.pinned.1,
            roots,
            data,
        );
        // The original launcher keeps gateway keys in home, already bound above.
        let bytes = match self.slots {
            Some(slots) => vis_codec::json::to_vec(&(manifest, slots.gateway)),
            None => vis_codec::json::to_vec(&manifest),
        }
        .map_err(|_| Corrupt)?;
        Ok((bytes, snapshot))
    }
    fn load(
        &self,
        pair: Installation,
        expected: Option<[u8; 32]>,
        session: Option<&str>,
    ) -> Result<([u8; 32], Snapshot), StoreError> {
        let files = LocalFiles::open(self.home, Custodian::Gateway)?;
        let (bytes, data) = self.snapshot(pair, session)?;
        let digest = sha256(&bytes);
        if expected.is_some_and(|pin| pin != digest) {
            return Err(Conflict);
        }
        let name = CString::new(format!("ownership-{}", vis_codec::etag::sha256_hex(&bytes)))
            .map_err(|_| Corrupt)?;
        let read = || open_at(files.dir.as_raw_fd(), &name, READ);
        let file = match read() {
            Ok(file) => file,
            Err(e) if expected.is_none() && e.kind() == io::ErrorKind::NotFound => {
                files.install(&name, &[&bytes])?;
                read().map_err(|_| Unreadable)?
            }
            Err(_) => return Err(Unreadable),
        };
        private(&file, false)?;
        let mut saved = Vec::new();
        file.take(bytes.len() as u64 + 1)
            .read_to_end(&mut saved)
            .map_err(|_| Unreadable)?;
        if bytes != saved {
            return Err(Corrupt);
        }
        if expected.is_none() {
            files.dir.sync_all().map_err(|_| Unreadable)?;
        }
        Ok((digest, data))
    }
    /// Call from ActivationHost::stage after consent and key verification.
    pub fn stage(&self, pair: Installation) -> Result<[u8; 32], StoreError> {
        self.load(pair, None, None).map(|(digest, _)| digest)
    }
    pub(crate) fn verified_snapshot(
        &self,
        activation: &Activation,
    ) -> Result<Snapshot, StoreError> {
        self.load(activation.installation, Some(activation.migration), None)
            .map(|(_, snapshot)| snapshot)
    }
    /// Call from ActivationHost::verify. Missing snapshots are never recreated.
    pub fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.verified_snapshot(activation).map(|_| ())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, os::unix::fs::symlink};

    #[test]
    fn deny_bind_mounts_even_on_the_same_device() {
        let base = "1 0 8:1 / / rw - ext4 /dev/root rw\n";
        let check = |row: &str| {
            check_mounts(
                &format!("{base}{row}"),
                &[Path::new("/work/repo"), Path::new("/keys")],
            )
        };
        assert!(check("2 1 8:1 /keys/private /work rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /keys/private /work/repo/sub rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /tmp /keys rw - ext4 /dev/root rw").is_err());
        assert!(check("2 1 8:1 /tmp /work/other rw - ext4 /dev/root rw").is_ok());
        assert!(check_mounts("", &[]).is_err());
    }

    #[test]
    fn protect_external_store_and_sidecars() {
        let (_, root) = crate::host::runtime::scratch::create("vis-external-").unwrap();
        let root = root.canonicalize().unwrap();
        let home = root.join("state");
        let owner = root.join("owner");
        let store = root.join("external");
        for path in [&home, &owner, &store] {
            fs::create_dir(path).unwrap();
        }
        let pin = || Migration::new(&home, &owner, &[], store.to_str().unwrap());
        let file = store.join("store.db");
        assert!(pin().is_err());
        assert!(!file.exists());
        assert!(Migration::new(&home, &owner, &[], ":memory:").is_err());
        File::create_new(&file).unwrap();
        let migration = pin().unwrap();
        let base = "1 0 8:1 / / rw - ext4 /dev/root rw\n";
        assert!(migration.check_store_mounts(base).is_ok());
        for name in ["store.db", "store.db-wal", "store.db-shm"] {
            let mount = store.join(name);
            let table = format!(
                "{base}2 1 8:1 /other {} rw - ext4 /dev/root rw",
                mount.display()
            );
            assert!(migration.check_store_mounts(&table).is_err());
        }
        let alias = root.join("linked");
        symlink(&store, &alias).unwrap();
        assert!(Migration::new(&home, &owner, &[], alias.to_str().unwrap()).is_err());
        fs::hard_link(&file, root.join("second")).unwrap();
        assert!(pin().is_err());
        fs::remove_dir_all(root).unwrap();
    }

    #[test]
    fn protected_roots_reject_parents_children_and_aliases() {
        let (_, root) = crate::host::runtime::scratch::create("vis-migration-").unwrap();
        let home = root.join("state");
        let owner = root.join("keys");
        let project = root.join("work");
        let alias = root.join("alias");
        for path in [&home, &owner, &project] {
            fs::create_dir(path).unwrap();
        }
        symlink(&project, &alias).unwrap();
        let db = home.join("vis.mdb");
        fs::create_dir(&db).unwrap();
        File::create_new(db.join("store.db")).unwrap();
        let check = |path: &Path| {
            let handle = File::open(path).unwrap();
            Migration::new(&home, &owner, &[(path, &handle)], db.to_str().unwrap())
                .unwrap()
                .root(path)
        };
        assert!(check(&project).is_ok());
        assert!(check(&root).is_err());
        assert!(check(&alias).is_err());
        for protected in [&home, &owner] {
            let child = protected.join("nested");
            fs::create_dir(&child).unwrap();
            assert!(check(protected).is_err());
            assert!(check(&child).is_err());
        }
        fs::remove_dir_all(root).unwrap();
    }
}
