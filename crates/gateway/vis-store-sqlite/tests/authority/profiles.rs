use super::party;
use std::fs;
use vis_crypto::{
    IdentityId,
    genesis::{
        Kind,
        history::{Head, History, Journal, Record},
        profile::View,
    },
};
use vis_store_sqlite::profiles::{Profiles, Scope, Update};

struct Seal(Head);
impl Journal for Seal {
    fn current(&self, _: IdentityId, seal: Head) -> bool {
        self.0 == seal
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        unreachable!()
    }
}

fn fixture(
    label: &str,
    run: impl FnOnce(&std::path::Path, &History, &Seal, Scope, &dyn Fn(u64, Option<&str>) -> Update),
) {
    let dir = std::env::temp_dir().join(format!("vis-profiles-{label}-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let (a, keys) = party(1, Kind::Human);
    let (b, _) = party(5, Kind::Device);
    let scope = Scope {
        subject: a.id(),
        recipient: b.id(),
        view: [1; 32],
    };
    let j = Seal(*a.id().as_bytes());
    let h = History::restore(a, [], &j).unwrap();
    run(&dir, &h, &j, scope, &|revision, name| Update {
        revision,
        name: name.map(str::to_owned),
        proof: View {
            id: scope.view,
            revision,
            name,
        }
        .sign(&h, &j, &keys)
        .unwrap(),
    });
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn reconnect_after_enrollment_keeps_local_alias_and_clear_floor() {
    fixture("sync", |dir, h, j, s, sign| {
        let source = Profiles::open(&dir.join("source"), s.subject).unwrap();
        let local = Scope {
            recipient: s.subject,
            ..s
        };
        let allowed = |scope| scope == s;
        let path = dir.join("peer");
        let peer = Profiles::open(&path, s.recipient).unwrap();
        assert!(source.pull(s, h, j, 0, allowed).unwrap().is_none());
        peer.set_alias(s.subject, Some("private")).unwrap();
        let first = sign(1, Some("A"));
        assert!(source.accept(local, h, j, &first, |q| q == local).unwrap());
        let row = source.pull(s, h, j, 0, allowed).unwrap().unwrap();
        assert!(peer.accept(s, h, j, &row, allowed).unwrap());
        drop(peer);
        for rev in [2, 3] {
            assert!(
                source
                    .accept(local, h, j, &sign(rev, Some("B")), |q| q == local)
                    .unwrap()
            );
        }
        let peer = Profiles::open(&path, s.recipient).unwrap();
        let after = peer.cached(s, h, j, allowed).unwrap().unwrap().revision;
        assert_eq!(after, 1);
        let latest = source.pull(s, h, j, after, allowed).unwrap().unwrap();
        assert_eq!(latest.revision, 3);
        assert!(peer.accept(s, h, j, &latest, allowed).unwrap());
        assert!(source.pull(s, h, j, 3, allowed).unwrap().is_none());
        assert!(
            !peer
                .accept(s, h, j, &sign(3, Some("conflict")), allowed)
                .unwrap()
        );
        assert_eq!(
            peer.cached(s, h, j, allowed)
                .unwrap()
                .unwrap()
                .name
                .as_deref(),
            Some("B")
        );
        assert!(peer.accept(s, h, j, &sign(4, None), allowed).unwrap());
        drop(peer);
        let peer = Profiles::open(&path, s.recipient).unwrap();
        assert!(!peer.accept(s, h, j, &first, allowed).unwrap());
        assert!(
            peer.cached(s, h, j, allowed)
                .unwrap()
                .unwrap()
                .name
                .is_none()
        );
        assert_eq!(peer.alias(s.subject).unwrap().as_deref(), Some("private"));
        assert_eq!(
            Profiles::open(&path, s.subject)
                .unwrap()
                .alias(s.subject)
                .unwrap(),
            None
        );
        assert_eq!(source.alias(s.subject).unwrap(), None);
        peer.set_alias(s.subject, None).unwrap();
        assert_eq!(peer.alias(s.subject).unwrap(), None);
    });
}

fn removed() -> impl FnMut(Scope) -> bool {
    let mut active = true;
    move |_| std::mem::take(&mut active)
}

#[test]
fn recheck_at_send_receive_and_display() {
    fixture("remove", |dir, h, j, s, sign| {
        let source = Profiles::open(&dir.join("source"), s.subject).unwrap();
        let peer = Profiles::open(&dir.join("peer"), s.recipient).unwrap();
        let local = Scope {
            recipient: s.subject,
            ..s
        };
        let allowed = |scope| scope == s;
        let row = sign(1, Some("A"));
        assert!(source.accept(local, h, j, &row, |q| q == local).unwrap());
        assert!(source.pull(s, h, j, 0, removed()).unwrap().is_none());
        assert!(source.pull(s, h, j, 0, |_| false).unwrap().is_none());
        assert!(!peer.accept(s, h, j, &row, removed()).unwrap());
        assert!(!peer.accept(local, h, j, &row, |_| true).unwrap());
        assert!(
            !peer
                .accept(Scope { view: [2; 32], ..s }, h, j, &row, |_| true)
                .unwrap()
        );
        assert!(
            !peer
                .accept(
                    Scope {
                        subject: s.recipient,
                        ..s
                    },
                    h,
                    j,
                    &row,
                    |_| true
                )
                .unwrap()
        );
        assert!(peer.accept(s, h, j, &row, allowed).unwrap());
        assert!(peer.pull(s, h, j, 0, allowed).unwrap().is_none());
        assert!(peer.cached(s, h, j, removed()).unwrap().is_none());
        assert!(
            peer.cached(s, h, &Seal([0; 32]), allowed)
                .unwrap()
                .is_none()
        );
        let mut bad = sign(2, Some("B"));
        assert!(!peer.accept(s, h, j, &bad, |_| false).unwrap());
        bad.name = None;
        assert!(!peer.accept(s, h, j, &bad, allowed).unwrap());
        assert_eq!(peer.cached(s, h, j, allowed).unwrap().unwrap().revision, 1);
    });
}
