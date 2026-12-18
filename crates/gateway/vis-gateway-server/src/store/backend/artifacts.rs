//! Private storage only. Call on the store worker after checking access to the
//! source and destination. Never resolve a path or a URL from a publication.
use std::path::Path;
use vis_gateway_core::council::artifact::{Descriptor, MAX_BYTES, Snapshot};
use vis_store_sqlite::artifacts::{Artifacts, Revision};

const _: () = assert!(MAX_BYTES == vis_store_sqlite::artifacts::MAX_BYTES);

pub(in crate::store) struct Archive(Artifacts);

fn revision<'a>(scope: &'a str, descriptor: &'a Descriptor) -> Revision<'a> {
    let (gateway, publisher) = descriptor.publisher();
    Revision {
        gateway,
        publisher,
        scope,
        name: descriptor.name(),
        revision: descriptor.revision(),
        media_type: descriptor.media_type(),
        digest: descriptor.digest(),
        size: descriptor.size(),
    }
}

impl Archive {
    pub(in crate::store) fn open(private_dir: &Path) -> vis_store::Result<Self> {
        Ok(Self(Artifacts::open(private_dir)?))
    }
    pub(in crate::store) fn insert(
        &mut self,
        scope: &str,
        snapshot: &Snapshot,
    ) -> vis_store::Result<()> {
        Ok(self
            .0
            .insert(revision(scope, snapshot.descriptor()), snapshot.bytes())?)
    }
    pub(in crate::store) fn read(
        &self,
        scope: &str,
        descriptor: &Descriptor,
    ) -> vis_store::Result<Option<Vec<u8>>> {
        Ok(self.0.read(revision(scope, descriptor))?)
    }
}

#[cfg(test)]
#[test]
fn exact_revisions_outlive_the_source_and_the_worker() {
    use vis_gateway_core::membership::Actor;
    let (_, dir) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    let (old, new) = {
        let actor = Actor::User {
            audience: "gateway",
            subject: "owner",
        };
        let mut archive = Archive::open(&dir).unwrap();
        let first = Snapshot::first(
            "gateway",
            actor,
            "data.bin",
            "application/octet-stream",
            b"\0old",
        )
        .unwrap();
        let next = first.next(actor, "text/plain", b"new").unwrap();
        archive.insert("space:a", &first).unwrap();
        archive.insert("space:a", &next).unwrap();
        (first.descriptor().clone(), next.descriptor().clone())
    };
    let archive = Archive::open(&dir).unwrap();
    assert_eq!(archive.read("space:a", &old).unwrap().unwrap(), b"\0old");
    assert_eq!(archive.read("space:a", &new).unwrap().unwrap(), b"new");
    assert!(archive.read("space:b", &old).unwrap().is_none());
    drop(archive);
    std::fs::remove_dir_all(dir).unwrap();
}
