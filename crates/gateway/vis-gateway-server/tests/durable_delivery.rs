//! Two peers, one pending operation and two copies of its ACK.
//! Exhaustive prefixes: two sends, two ACK attempts, one split and repair,
//! one crash with immediate restart, one delayed grant, optionally a revocation
//! followed by its notice. A crash loses volatile ACKs, not committed rows or
//! the sender's pending operation. No rollback, forks or forged messages.
//! Fair suffix: after repair, authority sync, retries and ACKs eventually run.
//! No progress guarantee during a partition or after loss of authority.
use std::{env, fs, path::PathBuf};
use vis_store::{CouncilPage, CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Event {
    Grant,
    Revoke,
    Notice,
    Cut,
    Repair,
    Crash,
    Send,
    Ack,
}
use Event::{Ack, Crash, Cut, Grant, Notice, Repair, Revoke, Send};

#[derive(Clone, Copy, Debug, Default)]
struct Peer {
    split: bool,
    revoked: bool,
    epoch: u8,
    committed: bool,
    receipts: u8,
    acknowledged: bool,
    effects: u8,
}

#[derive(Clone, Copy)]
enum Policy {
    Live,
    Cached,
    LastArrival,
    NoDedup,
}

impl Peer {
    fn apply(&mut self, event: Event, policy: Policy) {
        match event {
            Cut => {
                self.split = true;
                self.receipts = 0;
            }
            Repair => self.split = false,
            Crash => self.receipts = 0,
            Revoke => self.revoked = true,
            Grant if !self.split => {
                self.epoch = if matches!(policy, Policy::LastArrival) {
                    1
                } else {
                    self.epoch.max(1)
                };
            }
            Notice if !self.split => self.epoch = 2,
            Send if !self.split && !self.acknowledged => {
                // A receipt for an already durable write carries no new data.
                let live = !self.revoked || matches!(policy, Policy::Cached);
                if self.epoch == 1 && live && (!self.committed || matches!(policy, Policy::NoDedup))
                {
                    self.committed = true;
                    self.effects += 1;
                }
                if self.committed {
                    self.receipts = 2;
                }
            }
            Ack if self.receipts > 0 && !self.split => {
                self.receipts -= 1;
                self.acknowledged = true;
            }
            _ => {}
        }
    }
}

fn check(trace: &[Event], policy: Policy) -> Result<(), usize> {
    let mut peer = Peer::default();
    let mut highest = 0;
    for (i, event) in trace.iter().enumerate() {
        let before = peer;
        peer.apply(*event, policy);
        highest = highest.max(peer.epoch);
        if peer.epoch < highest
            || peer.effects > 1
            || (peer.acknowledged && !peer.committed)
            || (peer.effects != before.effects
                && (before.split || before.revoked || before.epoch != 1))
        {
            return Err(i + 1);
        }
    }
    assert!(!peer.split);
    let sync = if peer.revoked { Notice } else { Grant };
    let expected = peer.committed || !peer.revoked;
    for event in [sync, Send, Ack, Ack, Send] {
        peer.apply(event, policy);
    }
    assert_eq!(peer.effects, u8::from(expected), "{trace:?}");
    assert_eq!(peer.acknowledged, expected, "{trace:?}");
    Ok(())
}

fn explore(trace: &mut Vec<Event>, rest: &mut Vec<Event>) -> usize {
    if rest.is_empty() {
        assert_eq!(check(trace, Policy::Live), Ok(()), "{trace:?}");
        return 1;
    }
    let mut total = 0;
    for i in 0..rest.len() {
        let step = rest[i];
        if rest[..i].contains(&step)
            || (step == Notice && !trace.contains(&Revoke))
            || (step == Repair && !trace.contains(&Cut))
        {
            continue;
        }
        trace.push(rest.remove(i));
        total += explore(trace, rest);
        rest.insert(i, trace.pop().unwrap());
    }
    total
}

#[test]
fn split_reconnect_and_reordered_authority() {
    let mut events = vec![Grant, Cut, Repair, Crash, Send, Send, Ack, Ack];
    assert_eq!(explore(&mut vec![], &mut events), 5040);
    events.extend([Revoke, Notice]);
    assert_eq!(explore(&mut vec![], &mut events), 226800);
}

const LOST_ACK: &[Event] = &[Grant, Send, Cut, Crash, Repair, Send, Ack, Ack];

#[test]
fn replay_broken_policies() {
    for (trace, policy, step) in [
        (LOST_ACK, Policy::NoDedup, 6),
        (&[Grant, Revoke, Send, Notice], Policy::Cached, 3),
        (&[Revoke, Notice, Grant, Send], Policy::LastArrival, 3),
    ] {
        assert_eq!(check(trace, Policy::Live), Ok(()));
        assert_eq!(check(trace, policy), Err(step));
    }
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

// Replay the two writes in LOST_ACK against the Council idempotency index.
// This is a store reopen, not a network or power-loss test.
fn delivered_rows(change_key: bool) -> usize {
    let mut nonce = [0; 16];
    getrandom::fill(&mut nonce).unwrap();
    let path = env::temp_dir().join(format!("vis-delivery-{:032x}", u128::from_ne_bytes(nonce)));
    fs::create_dir(&path).unwrap();
    let dir = Scratch(path);
    let mut entry = NewCouncilEntry {
        group_id: Some("group".into()),
        author_session_id: "sender".into(),
        activation_id: "active".into(),
        source: "host".into(),
        content: "payload".into(),
        title: Some("test".into()),
        idempotency_key: "operation".into(),
        fingerprint: "payload".into(),
        ..Default::default()
    };
    let mut db = SqliteStore::open(&dir.0).unwrap();
    let mut original = None;
    for event in LOST_ACK {
        match event {
            Crash => {
                drop(db);
                db = SqliteStore::open(&dir.0).unwrap();
            }
            Send => {
                if change_key && original.is_some() {
                    entry.idempotency_key = "retry".into();
                }
                let receipt = db.council_insert(&entry, &[], false).unwrap();
                assert_eq!(receipt.inserted, original.is_none() || change_key);
                original.get_or_insert(receipt.entry.entry_id);
            }
            Ack => {
                let replay = db.council_replay("sender", "operation").unwrap().unwrap();
                assert_eq!(Some(replay.entry.entry_id), original);
            }
            _ => {}
        }
    }
    let CouncilPage::Entries(rows) = db.council_page("group", None, false, 0, 10).unwrap() else {
        panic!("expected history")
    };
    rows.len()
}

#[test]
fn lost_ack_preserves_one_durable_effect_only_with_a_stable_key() {
    assert_eq!(delivered_rows(false), 1);
    assert_eq!(delivered_rows(true), 2);
}
