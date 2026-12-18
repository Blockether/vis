use super::{Genesis, IdentityId, Kind, body, pair, proofs};
use vis_crypto::genesis::history::{Head, History, Journal, Record};

#[cfg(feature = "recovery")]
#[path = "history/recovery.rs"]
mod recovery;

pub(super) struct Store {
    id: IdentityId,
    seal: Option<Head>,
    writes: usize,
    fail: bool,
}
impl Journal for Store {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        id == self.id && self.seal == Some(seal)
    }
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, _: &Record) -> bool {
        if !self.current(id, prior) {
            return false;
        }
        if self.fail {
            self.seal = None;
            return false;
        }
        self.seal = Some(next);
        self.writes += 1;
        true
    }
}
fn genesis() -> Genesis {
    genesis_for(Kind::Human)
}
fn genesis_for(kind: Kind) -> Genesis {
    let root = pair(1, 2);
    let kit = pair(3, 4);
    let doc = body(
        kind,
        &root.public_keys().unwrap(),
        &kit.public_keys().unwrap(),
    )
    .unwrap();
    let (a, b) = proofs(&doc, &root, &kit);
    Genesis::verify(kind, IdentityId::from_genesis(&doc).unwrap(), &doc, &a, &b).unwrap()
}
fn start() -> (History, Store) {
    start_for(Kind::Human)
}
pub(super) fn start_for(kind: Kind) -> (History, Store) {
    let g = genesis_for(kind);
    let id = g.id();
    let store = Store {
        id,
        seal: Some(*id.as_bytes()),
        writes: 0,
        fail: false,
    };
    (History::restore(g, [], &store).unwrap(), store)
}
#[test]
fn replay_cannot_replace_the_latest_key_or_restore_a_stale_snapshot() {
    let (mut h, mut s) = start();
    let stale = History::restore(genesis(), [], &s).unwrap();
    let root = pair(1, 2);
    let next = pair(5, 6);
    let kit = pair(3, 4);
    for wrong in [&kit, &pair(1, 9), &pair(8, 2)] {
        assert!(h.sign(&s, wrong, &next, None).is_err());
    }
    let first = h.sign(&s, &root, &next, None).unwrap();
    h.apply(&mut s, &first).unwrap();
    assert!(stale.active(&s).is_none());
    let second = h.sign(&s, &next, &pair(7, 8), None).unwrap();
    h.apply(&mut s, &second).unwrap();
    h.apply(&mut s, &first).unwrap();
    assert_eq!(s.writes, 2);
    assert_eq!(h.active(&s).unwrap().0, 2);
    assert!(h.sign(&s, &root, &pair(9, 10), None).is_err());
    for old in [pair(1, 10), pair(9, 6), pair(3, 10)] {
        assert!(h.sign(&s, &pair(7, 8), &old, None).is_err());
    }
    assert!(History::restore(genesis(), [], &s).is_err());
    let restored = History::restore(genesis(), [first, second], &s).unwrap();
    assert_eq!(restored.id(), s.id);
    assert_eq!(restored.heads(), h.heads());
}
#[test]
fn forks_freeze_until_common_recovery_covers_every_head() {
    let (mut h, mut s) = start();
    let root = pair(1, 2);
    let kit = pair(3, 4);
    let left = h.sign(&s, &root, &pair(5, 6), None).unwrap();
    let right = h.sign(&s, &root, &pair(7, 8), None).unwrap();
    h.apply(&mut s, &left).unwrap();
    let newer = h.sign(&s, &pair(5, 6), &pair(9, 10), None).unwrap();
    h.apply(&mut s, &newer).unwrap();
    let partial = h
        .sign(&s, &kit, &pair(11, 12), Some(&pair(13, 14)))
        .unwrap();
    h.apply(&mut s, &right).unwrap();
    assert!(h.active(&s).is_none());
    assert!(h.sign(&s, &pair(9, 10), &pair(11, 12), None).is_err());
    let (mut other, mut os) = start();
    for step in [&right, &left, &newer] {
        other.apply(&mut os, step).unwrap();
    }
    assert_eq!(h.heads(), other.heads());
    assert!(other.active(&os).is_none());
    other.apply(&mut os, &partial).unwrap();
    assert!(other.active(&os).is_none());
    let replacement = pair(15, 16);
    let fresh = pair(17, 18);
    assert!(other.sign(&os, &kit, &replacement, Some(&fresh)).is_err());
    let merge = h.sign(&s, &kit, &replacement, Some(&fresh)).unwrap();
    assert_eq!(merge.change.parents, h.heads());
    h.apply(&mut s, &merge).unwrap();
    assert_eq!(h.active(&s).unwrap().0, 3);
    assert_eq!(h.id(), s.id);
    assert!(
        h.sign(&s, &kit, &pair(19, 20), Some(&pair(21, 22)))
            .is_err()
    );
    assert!(
        h.sign(&s, &fresh, &pair(19, 20), Some(&pair(21, 22)))
            .is_ok()
    );
    assert!(h.sign(&s, &replacement, &pair(19, 20), None).is_ok());
    let restored = History::restore(genesis(), [left, newer, right, merge], &s).unwrap();
    assert_eq!(restored.active(&s).unwrap().0, 3);
}
#[test]
fn reject_wrong_domains_missing_components_and_forged_terms() {
    let (mut h, mut s) = start();
    for i in 0..10 {
        let mut r = h
            .sign(&s, &pair(3, 4), &pair(5, 6), Some(&pair(7, 8)))
            .unwrap();
        match i {
            0 => r.change.epoch = 2,
            1 => r.change.parents = vec![[99; 32]],
            2 => r.recovery_possession = None,
            3 => std::mem::swap(&mut r.approval, &mut r.possession),
            _ => {
                let wire = match i {
                    4 | 5 => &mut r.approval,
                    6 | 7 => &mut r.possession,
                    _ => r.recovery_possession.as_mut().unwrap(),
                };
                let mut v: serde_json::Value = serde_json::from_slice(wire).unwrap();
                v["signatures"].as_array_mut().unwrap().remove(i % 2);
                *wire = serde_json::to_vec(&v).unwrap();
            }
        }
        assert!(h.apply(&mut s, &r).is_err());
    }
    assert_eq!(s.writes, 0);
    assert_eq!(h.active(&s).unwrap().0, 0);
}
#[test]
fn failed_append_blocks_old_authority_even_after_restart() {
    let (mut h, mut s) = start();
    let r = h.sign(&s, &pair(1, 2), &pair(5, 6), None).unwrap();
    s.fail = true;
    assert!(h.apply(&mut s, &r).is_err());
    assert!(h.active(&s).is_none());
    assert!(History::restore(genesis(), [], &s).is_err());
}
