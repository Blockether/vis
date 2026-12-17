//! One reply-required ping, one recipient, two dispatch attempts, one change
//! of dispatcher, one bind, one delivery and one cancellation. Explore all
//! 6! / 2! orders. Attempts without a target are no-ops. No queue eviction,
//! crash, or network. Handoff settles the old dispatcher’s active turn but
//! preserves the queue receipt. Before each landing the turn attempts to bind
//! the ping. Check both success and a lost first bind write (720 runs total).
//! Only a concrete bound turn can interrupt its obligation. No pause or terminal agent.
use vis_engine::queue::{Admission, CouncilTarget, Landing, SessionQueue, Submission};
use vis_store::{CouncilRecipient, CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Step {
    Dispatch,
    Handoff,
    Bind,
    Deliver,
    Cancel,
}
use Step::{Bind, Cancel, Deliver, Dispatch, Handoff};

// A retry after handoff but before binding still sees the pending wake.
const WITNESS: [Step; 6] = [Dispatch, Handoff, Dispatch, Bind, Deliver, Cancel];

fn replay(
    db: &SqliteStore,
    sid: &str,
    trace: &[Step],
    mut lose_bind: bool,
    key_per_owner: bool,
) -> Vec<String> {
    let ping = NewCouncilEntry {
        group_id: Some("group".into()),
        author_session_id: "lead".into(),
        activation_id: "lead-run".into(),
        source: "host".into(),
        content: "ping".into(),
        title: Some("task".into()),
        reply_required: true,
        idempotency_key: sid.into(),
        fingerprint: sid.into(),
        ..Default::default()
    };
    let recipient = CouncilRecipient {
        session_id: sid.into(),
        activation_id: "council-dispatch".into(),
    };
    let id = db
        .council_insert(&ping, &[recipient], None)
        .unwrap()
        .entry
        .entry_id;
    let mut queue = SessionQueue::new(sid.into());
    let mut launches = Vec::new();
    let mut owner = "first";
    let mut admitted: Option<String> = None;
    let mut bound: Option<String> = None;
    let mut state = "pending";
    // Drain any last active turn after all six scheduled events.
    for (index, step) in trace.iter().chain([&Handoff]).enumerate() {
        let pending = db.council_wake_pending(id, sid).unwrap();
        assert_eq!(pending, bound.is_none() && state == "pending", "{trace:?}");
        match step {
            Handoff | Cancel => {
                let landing = if *step == Handoff {
                    owner = "second";
                    Landing::Completed
                } else {
                    Landing::UserCancelled
                };
                if let Some(turn) = queue.running().map(str::to_owned) {
                    // A failed startup bind leaves the sentinel in SQLite.
                    if bound.is_none() && !std::mem::take(&mut lose_bind) {
                        assert_eq!(db.council_bind_wake(id, sid, &turn).unwrap(), 1);
                        bound = Some(turn.clone());
                    }
                    let owns = bound.as_ref() == Some(&turn);
                    assert_eq!(db.council_interrupt(sid, &turn).unwrap(), usize::from(owns));
                    if owns {
                        state = "interrupted";
                    }
                    assert!(queue.settle(&turn, landing, 2, 1, vec![]).launch.is_none());
                }
            }
            Dispatch if pending => {
                let mut key = match queue.council_target(id) {
                    CouncilTarget::Bind(active) => {
                        assert_eq!(Some(active), admitted.as_deref());
                        assert_eq!(db.council_bind_wake(id, sid, active).unwrap(), 1);
                        bound = Some(active.to_owned());
                        continue;
                    }
                    CouncilTarget::Wait => panic!("unpaused queue: {trace:?}"),
                    CouncilTarget::Submit(key) => key,
                };
                if key_per_owner {
                    key.push_str(owner);
                }
                let turn_id = format!("turn-{index}");
                let accepted = queue
                    .submit_council(
                        Admission {
                            turn_id: turn_id.clone(),
                            now: 1,
                            pick: Default::default(),
                            previews: Default::default(),
                            input: Submission {
                                request: ping.content.clone(),
                                idempotency_key: Some(key),
                                ..Default::default()
                            },
                        },
                        id,
                    )
                    .unwrap();
                let first = admitted.get_or_insert(turn_id.clone());
                if !accepted.is_replay {
                    assert_eq!(accepted.effects.launch.as_ref(), Some(&turn_id));
                }
                if !key_per_owner {
                    assert_eq!(accepted.is_replay, *first != turn_id, "{trace:?}");
                    assert_eq!(accepted.turn.turn_id, *first, "{trace:?}");
                }
                launches.extend(accepted.effects.launch);
            }
            Bind if bound.is_none() => {
                if let Some(turn) = queue.running() {
                    assert_eq!(db.council_bind_wake(id, sid, turn).unwrap(), 1);
                    bound = Some(turn.to_owned());
                }
            }
            Deliver if bound.is_some() => {
                let allowed = state == "pending";
                assert_eq!(
                    db.council_delivered(sid, &[id]).unwrap(),
                    usize::from(allowed)
                );
                if allowed {
                    state = "delivered";
                }
            }
            Bind | Dispatch | Deliver => {}
        }
        let rows = db.council_obligation_states(sid, &[id]).unwrap();
        assert_eq!(rows[&id].state.as_deref(), Some(state), "{trace:?}");
    }
    assert!(queue.running().is_none(), "{trace:?}");
    launches
}

fn explore(db: &SqliteStore, order: &mut [Step], depth: usize, count: &mut usize) {
    if depth == order.len() {
        for lose_bind in [false, true] {
            let launches = replay(
                db,
                &format!("child-{count}-{lose_bind}"),
                order,
                lose_bind,
                false,
            );
            assert_eq!(launches.len(), 1, "{order:?}: {launches:?}");
        }
        *count += 1;
        return;
    }
    for index in depth..order.len() {
        if order[depth..index].contains(&order[index]) {
            continue;
        }
        order.swap(depth, index);
        explore(db, order, depth + 1, count);
        order.swap(depth, index);
    }
}

#[test]
fn a_pending_ping_admits_at_most_one_activation() {
    let db = SqliteStore::memory().unwrap();
    let mut count = 0;
    let mut order = WITNESS;
    explore(&db, &mut order, 0, &mut count);
    assert_eq!(count, 360);
}

#[test]
fn owner_scoped_retry_key_launches_a_duplicate_after_settlement() {
    let db = SqliteStore::memory().unwrap();
    assert_eq!(replay(&db, "control", &WITNESS, true, false), ["turn-0"]);
    assert_eq!(
        replay(&db, "mutant", &WITNESS, true, true),
        ["turn-0", "turn-2"]
    );
}
