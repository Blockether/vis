//! One ping, one recipient, two dispatch attempts, one change of dispatcher,
//! one delivery and one cancellation. Explore all 5! / 2! orders, for a plain
//! ping and a reply-required one. A ping belongs to its recipient: any running
//! turn may show it once. No queue eviction, crash, network or pause.
//! Handoff settles the old dispatcher's active turn but keeps the queue receipt.
use vis_engine::queue::{Admission, CouncilTarget, Landing, SessionQueue, Submission};
use vis_store::{CouncilStore, NewCouncilEntry};
use vis_store_sqlite::SqliteStore;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Step {
    Dispatch,
    Handoff,
    Deliver,
    Cancel,
}
use Step::{Cancel, Deliver, Dispatch, Handoff};

const WITNESS: [Step; 5] = [Dispatch, Handoff, Dispatch, Deliver, Cancel];

fn replay(db: &SqliteStore, sid: &str, trace: &[Step], required: bool) -> Vec<String> {
    let ping = NewCouncilEntry {
        space_id: Some("group".into()),
        author_session_id: "lead".into(),
        activation_id: "lead-run".into(),
        content: "ping".into(),
        title: Some("task".into()),
        reply_required: required,
        idempotency_key: sid.into(),
        fingerprint: sid.into(),
        ..Default::default()
    };
    let id = db
        .council_insert(&ping, &[sid.to_owned()], false)
        .unwrap()
        .entry
        .entry_id
        .cast_signed();
    let mut queue = SessionQueue::new(sid.into());
    let mut launches = Vec::new();
    let mut admitted: Option<String> = None;
    let mut seen_by: Option<String> = None;
    let mut state = "pending";
    // Drain any last active turn after all scheduled events.
    for (index, step) in trace.iter().chain([&Handoff]).enumerate() {
        let shown = db.council_pending(sid, "group", 10).unwrap();
        assert_eq!(shown.is_empty(), state != "pending", "{trace:?}");
        match step {
            Handoff | Cancel => {
                let landing = if *step == Handoff {
                    Landing::Completed
                } else {
                    Landing::UserCancelled
                };
                if let Some(turn) = queue.running().map(str::to_owned) {
                    let task = (admitted.as_ref() == Some(&turn)).then_some(id);
                    let owns = required
                        && ((state == "delivered" && seen_by.as_ref() == Some(&turn))
                            || (state == "pending" && task.is_some()));
                    assert_eq!(
                        db.council_interrupt(sid, &turn, task, 2).unwrap(),
                        usize::from(owns),
                        "{trace:?}"
                    );
                    if owns {
                        state = "interrupted";
                    }
                    assert!(queue.settle(&turn, landing, 2, 1, vec![]).launch.is_none());
                }
            }
            Dispatch if state == "pending" => {
                match queue.council_target() {
                    CouncilTarget::Bind(_) | CouncilTarget::Cancelling(_) => continue,
                    CouncilTarget::Wait => panic!("unpaused queue: {trace:?}"),
                    CouncilTarget::Submit => {}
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
                                ..Default::default()
                            },
                        },
                        id,
                    )
                    .unwrap();
                let first = admitted.get_or_insert(turn_id.clone());
                assert_eq!(accepted.is_replay, *first != turn_id, "{trace:?}");
                launches.extend(accepted.effects.launch);
            }
            Deliver => {
                if let Some(turn) = queue.running() {
                    let fresh = state == "pending";
                    assert_eq!(
                        db.council_delivered(sid, Some(turn), &[id], 1).unwrap(),
                        usize::from(fresh)
                    );
                    if fresh {
                        state = "delivered";
                        seen_by = Some(turn.to_owned());
                    }
                }
            }
            Dispatch => {}
        }
        let rows = db.council_obligation_states(sid, &[id]).unwrap();
        assert_eq!(
            rows[&id].state.map(|state| state.wire()),
            Some(state),
            "{trace:?}"
        );
    }
    assert!(queue.running().is_none(), "{trace:?}");
    launches
}

fn explore(db: &SqliteStore, order: &mut [Step], depth: usize, count: &mut usize) {
    if depth == order.len() {
        for required in [false, true] {
            let launches = replay(db, &format!("child-{count}-{required}"), order, required);
            assert!(launches.len() <= 1, "{order:?}: {launches:?}");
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
fn a_ping_admits_at_most_one_activation_and_shows_once() {
    let db = SqliteStore::memory().unwrap();
    let mut count = 0;
    let mut order = WITNESS;
    explore(&db, &mut order, 0, &mut count);
    assert_eq!(count, 60);
}

#[test]
fn a_plain_ping_outlives_a_turn_that_never_called_the_model() {
    let db = SqliteStore::memory().unwrap();
    // The admitted turn ends before a model call; the ping waits for the next turn.
    assert_eq!(
        replay(&db, "plain", &[Dispatch, Handoff], false),
        ["turn-0"]
    );
    assert_eq!(db.council_pending("plain", "group", 10).unwrap().len(), 1);
}
