use super::*;
use std::{
    fs,
    path::PathBuf,
    sync::atomic::{AtomicU64, Ordering},
};

struct Directory(PathBuf);
impl Directory {
    fn new() -> Self {
        static ID: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().canonicalize().unwrap().join(format!(
            "vis-artifacts-{}-{}",
            std::process::id(),
            ID.fetch_add(1, Ordering::Relaxed)
        ));
        let mut builder = fs::DirBuilder::new();
        #[cfg(unix)]
        std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
        builder.create(&path).unwrap();
        Self(path)
    }
    fn open(&self) -> Artifacts {
        Artifacts::open(&self.0).unwrap()
    }
}
impl Drop for Directory {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

fn key(digest: &[u8; 32]) -> Revision<'_> {
    Revision {
        gateway: "gateway",
        publisher: "alice",
        scope: "space:one",
        name: "report.txt",
        revision: NonZeroU64::MIN,
        media_type: "text/plain",
        digest,
        size: 3,
    }
}

fn counts(db: &Artifacts) -> (u64, u64) {
    db.0.query_row(
        "SELECT (SELECT count(*) FROM content), (SELECT count(*) FROM revision)",
        [],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )
    .unwrap()
}

#[test]
fn reject_wrong_size_digest_and_revision_before_publish() {
    let dir = Directory::new();
    let mut db = dir.open();
    let digest = sha256(b"abc");
    let r = key(&digest);
    for wrong in [
        Revision { size: 2, ..r },
        Revision {
            size: MAX_BYTES + 1,
            ..r
        },
        Revision {
            digest: &[0; 32],
            ..r
        },
        Revision {
            revision: NonZeroU64::new(2).unwrap(),
            ..r
        },
        Revision { scope: "", ..r },
    ] {
        assert!(db.insert(wrong, b"abc", || true).is_err());
    }
    assert_eq!(counts(&db), (0, 0));
    let mut stale = dir.open();
    db.insert(r, b"abc", || true).unwrap();
    assert!(
        stale
            .insert(
                Revision {
                    digest: &sha256(b"def"),
                    ..r
                },
                b"def",
                || true
            )
            .is_err()
    );
    assert_eq!(counts(&db), (1, 1));
    assert_eq!(stale.read(r).unwrap().unwrap(), b"abc");
}

#[test]
fn interrupted_publication_rolls_back_the_new_blob() {
    let dir = Directory::new();
    let digest = sha256(b"abc");
    let r = key(&digest);
    let mut db = dir.open();
    db.0.execute_batch("CREATE TEMP TRIGGER interrupt BEFORE INSERT ON revision BEGIN SELECT RAISE(ABORT,'interrupted'); END;").unwrap();
    assert!(db.insert(r, b"abc", || true).is_err());
    drop(db);
    let mut reopened = dir.open();
    assert_eq!(counts(&reopened), (0, 0));
    assert!(reopened.read(r).unwrap().is_none());
    assert!(reopened.insert(r, b"abc", || false).is_err());
    assert!(!reopened.contains(r).unwrap());
    assert_eq!(counts(&reopened), (0, 0));
    reopened.insert(r, b"abc", || true).unwrap();
}

#[test]
fn dedup_never_shares_metadata_or_crosses_a_partition() {
    let dir = Directory::new();
    let mut db = dir.open();
    let digest = sha256(b"abc");
    let r = key(&digest);
    db.insert(r, b"abc", || true).unwrap();
    let alias = Revision {
        name: "alias.bin",
        media_type: "application/octet-stream",
        ..r
    };
    assert!(db.read(alias).unwrap().is_none());
    db.insert(alias, b"abc", || true).unwrap();
    assert_eq!(counts(&db), (1, 2));
    assert!(
        db.read(Revision {
            media_type: alias.media_type,
            ..r
        })
        .unwrap()
        .is_none()
    );
    for other in [
        Revision {
            scope: "session:one",
            ..r
        },
        Revision {
            gateway: "other",
            ..r
        },
        Revision {
            publisher: "bob",
            ..r
        },
    ] {
        assert!(db.read(other).unwrap().is_none());
        db.insert(other, b"abc", || true).unwrap();
        assert!(
            db.read(Revision {
                name: alias.name,
                media_type: alias.media_type,
                ..other
            })
            .unwrap()
            .is_none()
        );
    }
    assert_eq!(counts(&db), (4, 5));
}

#[test]
fn corrupted_content_is_neither_returned_nor_reused() {
    let dir = Directory::new();
    let mut db = dir.open();
    let digest = sha256(b"abc");
    let r = key(&digest);
    db.insert(r, b"abc", || true).unwrap();
    for corrupt in [b"xyz".as_slice(), b"ab"] {
        db.0.execute("UPDATE content SET bytes=?", [corrupt])
            .unwrap();
        assert!(!matches!(db.read(r), Ok(Some(_))));
        assert!(
            db.insert(Revision { name: "alias", ..r }, b"abc", || true)
                .is_err()
        );
        assert_eq!(counts(&db), (1, 1));
    }
}

#[cfg(unix)]
#[test]
fn no_database_through_a_link() {
    let dir = Directory::new();
    let target = dir.0.join("target");
    fs::write(&target, b"").unwrap();
    std::os::unix::fs::symlink(&target, dir.0.join("council-artifacts.sqlite")).unwrap();
    assert!(Artifacts::open(&dir.0).is_err());
    assert_eq!(fs::metadata(target).unwrap().len(), 0);
}
