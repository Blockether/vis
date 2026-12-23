//! One member, one removal and rejoin, one immutable artifact transfer and
//! one parent grant restriction. All 7! / (3! * 3!) orders, twice: each join
//! either explicitly grants all backlog or starts after the current head.
//! Only Council storage is real. No transport, revocation of delivered bytes,
//! or production membership policy is assumed.
use vis_store::{CouncilPage, CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

const HISTORY: u8 = 1;
const FETCH: u8 = 2;
const ALL: u8 = HISTORY | FETCH;

fn effective(parent: u8, member: u8, request: u8) -> u8 {
    parent & member & request
}

#[test]
fn no_delegation_can_add_a_right() {
    for parent in 0..=ALL {
        for member in 0..=ALL {
            for request in 0..=ALL {
                let rights = effective(parent, member, request);
                for bit in [HISTORY, FETCH] {
                    assert_eq!(
                        rights & bit != 0,
                        [parent, member, request].iter().all(|n| n & bit != 0)
                    );
                }
            }
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Step {
    Join,
    Remove,
    Rejoin,
    Queue,
    Dispatch,
    Deliver,
    Narrow,
}
use Step::{Deliver, Dispatch, Join, Narrow, Queue, Rejoin, Remove};

#[derive(Default)]
struct Access {
    epoch: Option<usize>,
    after: i64,
    parent: u8,
    queued: Option<usize>,
    dispatched: Option<usize>,
}

impl Access {
    fn rights(&self) -> u8 {
        effective(self.parent, if self.epoch.is_some() { ALL } else { 0 }, ALL)
    }

    fn current(&self, ticket: Option<usize>) -> bool {
        ticket.is_some() && self.epoch == ticket && self.rights() & FETCH != 0
    }

    fn apply(&mut self, step: Step, position: usize, head: i64, backlog: bool) -> bool {
        match step {
            Join | Rejoin => {
                self.epoch = Some(position);
                self.after = if backlog { 0 } else { head };
            }
            Remove => self.epoch = None,
            Narrow => self.parent = HISTORY,
            Queue => {
                if self.rights() & FETCH != 0 {
                    self.queued = self.epoch;
                }
                return self.queued.is_some();
            }
            Dispatch => {
                if self.current(self.queued) {
                    self.dispatched = self.queued;
                }
                return self.dispatched.is_some();
            }
            Deliver => return self.current(self.dispatched),
        }
        false
    }

    fn history(&self, db: &SqliteStore) -> Vec<i64> {
        if self.rights() & HISTORY == 0 {
            return vec![];
        }
        let CouncilPage::Entries(rows) = db.council_page("g", None, false, self.after, 10).unwrap()
        else {
            panic!("expected entries")
        };
        rows.into_iter().map(|row| row.entry_id).collect()
    }
}

fn publish(db: &SqliteStore, n: usize) -> i64 {
    let entry = NewCouncilEntry {
        space_id: Some("g".into()),
        author_session_id: "publisher".into(),
        activation_id: "active".into(),
        source: "host".into(),
        content: format!("entry-{n}"),
        title: Some("test".into()),
        idempotency_key: n.to_string(),
        fingerprint: n.to_string(),
        ..Default::default()
    };
    db.council_insert(&entry, &[], false)
        .unwrap()
        .entry
        .entry_id
}

// The caller supplies the group and join cursor. Check storage pagination,
// not how a membership policy chooses either value.
#[test]
fn thread_pages_respect_group_and_history_floor() {
    let db = SqliteStore::memory().unwrap();
    let before_join = publish(&db, 0);
    let question = NewCouncilEntry {
        space_id: Some("g".into()),
        author_session_id: "publisher".into(),
        activation_id: "active".into(),
        source: "host".into(),
        content: "question".into(),
        title: Some("topic".into()),
        reply_required: true,
        idempotency_key: "question".into(),
        fingerprint: "question".into(),
        ..Default::default()
    };
    let root = db
        .council_insert(&question, &["reader".into()], false)
        .unwrap()
        .entry
        .entry_id;
    let other = publish(&db, 1);
    let separate = NewCouncilEntry {
        space_id: Some("other".into()),
        idempotency_key: "separate".into(),
        fingerprint: "separate".into(),
        ..question.clone()
    };
    let separate_id = db
        .council_insert(&separate, &["reader".into()], false)
        .unwrap()
        .entry
        .entry_id;
    let reply = NewCouncilEntry {
        author_session_id: "reader".into(),
        content: "answer".into(),
        title: None,
        thread_id: Some(root),
        reply_to: Some(root),
        reply_required: false,
        idempotency_key: "answer".into(),
        fingerprint: "answer".into(),
        ..question
    };
    let answer = db.council_insert(&reply, &[], false).unwrap().entry;
    assert_eq!(answer.reply_to, Some(root));
    let page = |group: &str, thread, after, limit| {
        let CouncilPage::Entries(rows) =
            db.council_page(group, thread, false, after, limit).unwrap()
        else {
            panic!("expected entries")
        };
        rows.into_iter().map(|row| row.entry_id).collect::<Vec<_>>()
    };
    assert_eq!(
        page("g", None, 0, 5),
        [before_join, root, other, answer.entry_id]
    );
    assert_eq!(
        page("g", None, before_join, 5),
        [root, other, answer.entry_id]
    );
    assert!(page("g", Some(before_join), before_join, 1).is_empty());
    assert_eq!(page("g", Some(root), before_join, 1), [root]);
    assert_eq!(page("g", Some(root), root, 1), [answer.entry_id]);
    assert!(page("g", Some(root), answer.entry_id, 1).is_empty());
    assert_eq!(page("other", None, 0, 5), [separate_id]);
    assert!(page("other", Some(root), 0, 5).is_empty());
    assert!(page("g", Some(separate_id), 0, 5).is_empty());
}

// Independent prefix oracle: a transfer needs uninterrupted authority since
// enqueue. A new membership must not revive an old ticket.
fn allowed(prefix: &[Step]) -> bool {
    let Some(start) = prefix.iter().position(|s| *s == Queue) else {
        return false;
    };
    let joins = prefix[..start]
        .iter()
        .filter(|s| matches!(s, Join | Rejoin))
        .count();
    let removals = prefix.iter().filter(|s| **s == Remove).count();
    joins > removals && !prefix.contains(&Narrow)
}

fn replay(trace: &[Step], backlog: bool, cache_dispatch: bool) -> Result<(), usize> {
    let db = SqliteStore::memory().unwrap();
    let mut ids = vec![publish(&db, 0)];
    let mut access = Access {
        parent: ALL,
        ..Default::default()
    };
    assert!(access.history(&db).is_empty());
    for (i, &step) in trace.iter().enumerate() {
        let prefix = &trace[..=i];
        let mut granted = access.apply(step, i, *ids.last().unwrap(), backlog);
        if cache_dispatch && step == Deliver {
            granted = access.dispatched.is_some();
        }
        if matches!(step, Queue | Dispatch | Deliver) && granted != allowed(prefix) {
            return Err(i + 1);
        }
        ids.push(publish(&db, i + 1));
        let expected = match prefix
            .iter()
            .rposition(|s| matches!(s, Join | Rejoin | Remove))
        {
            Some(j) if prefix[j] != Remove => {
                if backlog {
                    &ids[..]
                } else {
                    &ids[j + 1..]
                }
            }
            _ => &[],
        };
        assert_eq!(
            access.history(&db),
            expected,
            "{prefix:?}, backlog={backlog}"
        );
    }
    Ok(())
}

fn explore(trace: &mut Vec<Step>, membership: &[Step], transfer: &[Step], narrow: bool) -> usize {
    if trace.len() == 7 {
        for backlog in [false, true] {
            assert_eq!(replay(trace, backlog, false), Ok(()), "{trace:?}");
        }
        return 1;
    }
    let mut count = 0;
    if let Some((&step, rest)) = membership.split_first() {
        trace.push(step);
        count += explore(trace, rest, transfer, narrow);
        trace.pop();
    }
    if let Some((&step, rest)) = transfer.split_first() {
        trace.push(step);
        count += explore(trace, membership, rest, narrow);
        trace.pop();
    }
    if narrow {
        trace.push(Narrow);
        count += explore(trace, membership, transfer, false);
        trace.pop();
    }
    count
}

#[test]
fn history_and_transfer_follow_live_access() {
    assert_eq!(
        explore(
            &mut vec![],
            &[Join, Remove, Rejoin],
            &[Queue, Dispatch, Deliver],
            true
        ),
        140
    );
}

#[test]
fn trusting_dispatch_leaks_after_revocation() {
    for trace in [
        &[Join, Queue, Dispatch, Narrow, Deliver][..],
        &[Join, Queue, Dispatch, Remove, Deliver],
        &[Join, Queue, Dispatch, Remove, Rejoin, Deliver],
    ] {
        assert_eq!(replay(trace, false, false), Ok(()));
        assert_eq!(replay(trace, false, true), Err(trace.len()));
    }
}
