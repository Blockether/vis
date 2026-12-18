use super::{
    Head, History, IdentityId, Journal, Kind, Record, Store, genesis, pair, start, start_for,
};
use vis_crypto::genesis::history::recovery::{Passphrase, RecoveryStore};

struct Host {
    log: Store,
    staged: Vec<Vec<u8>>,
    denied: Vec<Head>,
    synced: bool,
    writable: bool,
}
impl Host {
    fn new(log: Store) -> Self {
        Self {
            log,
            staged: vec![],
            denied: vec![[42; 32]],
            synced: true,
            writable: true,
        }
    }
}
impl Journal for Host {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        self.synced && self.log.current(id, seal)
    }
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, record: &Record) -> bool {
        assert!(!self.staged.is_empty());
        self.synced && self.log.append(id, prior, next, record)
    }
}
impl RecoveryStore for Host {
    fn stage(&mut self, id: IdentityId, next: &[u8]) -> bool {
        if id != self.log.id || !self.writable {
            return false;
        }
        self.staged.push(next.to_vec());
        true
    }
}
fn pass(n: u8) -> Passphrase {
    Passphrase::new(vec![n; 32]).unwrap()
}

#[test]
fn fresh_host_replays_history_and_replaces_the_kit_before_commit() {
    let (mut original, mut log) = start();
    let id = original.id();
    let kit = original.export_kit(&log, &pair(3, 4), pass(1)).unwrap();
    let rotation = original.sign(&log, &pair(1, 2), &pair(5, 6), None).unwrap();
    original.apply(&mut log, &rotation).unwrap();
    drop(original);
    let mut host = Host::new(log);
    assert!(History::restore(genesis(), [], &host).is_err());
    let mut clean = History::restore(genesis(), [rotation], &host).unwrap();
    let result = clean
        .recover(&mut host, &kit, pass(1), &pair(7, 8), &pair(9, 10), pass(2))
        .unwrap();
    assert_eq!(clean.id(), id);
    assert_eq!(result.change.epoch, 2);
    assert_eq!(clean.active(&host).unwrap().0, 2);
    assert_eq!(host.staged.len(), 1);
    assert!(clean.export_kit(&host, &pair(3, 4), pass(3)).is_err());
    assert!(
        clean
            .recover(
                &mut host,
                &kit,
                pass(1),
                &pair(11, 12),
                &pair(13, 14),
                pass(3)
            )
            .is_err()
    );
    let second = host.staged.first().unwrap().clone();
    clean
        .recover(
            &mut host,
            &second,
            pass(2),
            &pair(11, 12),
            &pair(13, 14),
            pass(3),
        )
        .unwrap();
    assert_eq!(host.denied, [[42; 32]]);
    assert_eq!(host.staged.len(), 2);
    assert_eq!(clean.active(&host).unwrap().0, 3);
}

#[test]
fn only_the_matching_recovery_pair_and_intact_authenticated_bytes_work() {
    let (mut h, log) = start();
    let mut host = Host::new(log);
    assert!(Passphrase::new(vec![0; 15]).is_err());
    assert!(Passphrase::new(vec![0; 1025]).is_err());
    assert_eq!(format!("{:?}", pass(42)), "Passphrase(..)");
    for wrong in [pair(1, 2), pair(1, 4), pair(3, 2)] {
        assert!(h.export_kit(&host, &wrong, pass(1)).is_err());
    }
    let kit = h.export_kit(&host, &pair(3, 4), pass(1)).unwrap();
    assert_eq!(kit.len(), 124);
    assert_ne!(kit, h.export_kit(&host, &pair(3, 4), pass(1)).unwrap());
    let mut reject = |data: &[u8], password| {
        assert!(
            h.recover(&mut host, data, password, &pair(5, 6), &pair(7, 8), pass(2))
                .is_err()
        )
    };
    reject(&kit, pass(2));
    reject(&kit[..123], pass(1));
    reject(&[kit.as_slice(), &[0]].concat(), pass(1));
    for offset in [0, 32, 44, 76, 123] {
        let mut bad = kit.clone();
        bad[offset] ^= 1;
        reject(&bad, pass(1));
    }
    assert_eq!(host.log.writes, 0);
    assert!(host.staged.is_empty());
    let (mut other, other_log) = start_for(Kind::Gateway);
    assert!(
        other
            .recover(
                &mut Host::new(other_log),
                &kit,
                pass(1),
                &pair(5, 6),
                &pair(7, 8),
                pass(2)
            )
            .is_err()
    );
}

#[test]
fn unsynced_denials_failed_staging_and_failed_commit_do_not_activate_keys() {
    let (mut h, log) = start();
    let mut host = Host::new(log);
    let kit = h.export_kit(&host, &pair(3, 4), pass(1)).unwrap();
    let attempt = |h: &mut History, host: &mut Host| {
        h.recover(host, &kit, pass(1), &pair(5, 6), &pair(7, 8), pass(2))
    };
    host.synced = false;
    assert!(attempt(&mut h, &mut host).is_err());
    assert!(host.staged.is_empty());
    host.synced = true;
    host.writable = false;
    assert!(attempt(&mut h, &mut host).is_err());
    assert_eq!(h.active(&host).unwrap().0, 0);
    host.writable = true;
    host.log.fail = true;
    assert!(attempt(&mut h, &mut host).is_err());
    assert_eq!(host.staged.len(), 1);
    assert!(h.active(&host).is_none());
    assert_eq!(host.log.writes, 0);
    assert_eq!(host.denied, [[42; 32]]);
}
