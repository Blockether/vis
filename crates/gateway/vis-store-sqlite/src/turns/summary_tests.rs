//! The fast read of the session list must give the same facts as a read of each turn.
use super::*;
use vis_store::{
    ForkSession, NewCouncilEntry, NewSession, PendingTurnInput, QueueUpdate, RestoreSnapshot,
};

/// A fixed sequence, so that a failure repeats.
struct Dice(u64);
impl Dice {
    fn below(&mut self, limit: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        usize::try_from(self.0 >> 11).unwrap() % limit
    }
    fn pick<'a, T>(&mut self, from: &'a [T]) -> Option<&'a T> {
        (!from.is_empty()).then(|| &from[self.below(from.len())])
    }
}

fn add_session(store: &SqliteStore) -> String {
    store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap()
}

fn change(store: &SqliteStore, sql: &str, args: &[&dyn rusqlite::ToSql]) {
    store
        .write(|db| {
            db.execute(sql, args)?;
            Ok(())
        })
        .unwrap();
}

/// One change that a gateway makes, or that an older store or a clock change can leave.
fn step(store: &SqliteStore, dice: &mut Dice, sessions: &mut Vec<String>, entry: i64) {
    let Some(session) = dice.pick(sessions).cloned() else {
        return sessions.push(add_session(store));
    };
    let turns = store.session_turns_meta(&session).unwrap();
    let turn = dice.pick(&turns).map(|turn| turn.id.clone());
    match (dice.below(20), turn) {
        (0 | 1, _) => sessions.push(add_session(store)),
        (2..=8, _) => {
            let is_council = dice.below(3) == 0;
            store
                .turn_create(&NewTurn {
                    session_id: session,
                    request_kind: if is_council {
                        RequestKind::Council
                    } else {
                        RequestKind::User
                    },
                    council_entry_id: is_council.then_some(entry),
                    ..Default::default()
                })
                .unwrap();
        }
        (9..=11, Some(turn)) => {
            let ends = [TurnStatus::Done, TurnStatus::Error, TurnStatus::Interrupted];
            store
                .turn_finish(
                    &turn,
                    &FinishTurn {
                        status: dice.pick(&ends).copied(),
                        ..Default::default()
                    },
                )
                .unwrap();
        }
        (12, Some(turn)) => {
            store.turn_retry(&turn, None, None, None).unwrap();
        }
        // A new branch of the same session.
        (13, _) => {
            let fork = ForkSession {
                root: "/work".into(),
                title: None,
                provider: None,
                model: None,
            };
            store.session_fork(&session, &fork).unwrap();
        }
        // A new session with a copy of the turns.
        (14, Some(turn)) => {
            let copy = store
                .session_fork_with_state(&session, &turn, "/fork", &mut |_, _| Ok(()))
                .unwrap();
            sessions.push(copy.unwrap());
        }
        (15, Some(turn)) => change(store, "DELETE FROM session_turn_soul WHERE id=?1", &[&turn]),
        // The clock went back.
        (16, Some(turn)) => change(
            store,
            "UPDATE session_turn_soul SET created_at=?2 WHERE id=?1",
            &[&turn, &i64::try_from(dice.below(1000)).unwrap()],
        ),
        (17, _) => store
            .replace_session_queue(
                &session,
                &QueueUpdate {
                    turns: vec![PendingTurnInput {
                        turn_id: format!("queued-{session}"),
                        payload: Value::Bool(true),
                    }],
                    ..Default::default()
                },
            )
            .unwrap(),
        (18, _) => {
            // A turn of an imported file can be without a state.
            if let Ok(Some(mut tree)) = store.snapshot_tree(&session, 1 << 20) {
                for turn in tree["sessions"][0]["turns"].as_array_mut().unwrap() {
                    if dice.below(3) == 0 {
                        turn["state"] = Value::Null;
                        turn["steps"] = Value::Null;
                    }
                }
                let input = RestoreSnapshot {
                    root: "/restored".into(),
                    space_id: None,
                    key: None,
                    sha256: "fixture".into(),
                    is_atif: false,
                };
                sessions.push(store.restore_snapshot(&tree, &input).unwrap().0);
            }
        }
        (19, _) if dice.below(4) == 0 => {
            let gone = store.session_delete_tree(&session).unwrap();
            sessions.retain(|id| !gone.deleted_session_ids.contains(id));
        }
        _ => {}
    }
}

/// The facts as the list counted them before it had the statistics.
fn counted(turns: &[TurnMeta]) -> TurnSummary {
    let user = turns
        .iter()
        .filter(|turn| turn.request_kind == RequestKind::User);
    TurnSummary {
        turn_count: i64::try_from(turns.len()).unwrap(),
        answer_count: i64::try_from(
            user.clone()
                .filter(|turn| turn.status != TurnStatus::Running)
                .count(),
        )
        .unwrap(),
        last_status: user.clone().next_back().map(|turn| turn.status),
        newest_turn_at: turns.iter().map(|turn| turn.created_at).max(),
    }
}

#[test]
fn a_summary_equals_the_count_of_the_turns() {
    // Sessions that the statistics answered, other sessions, and sessions without turns.
    let mut seen = [0; 3];
    for seed in 1..=12_u64 {
        let store = SqliteStore::memory().unwrap();
        let mut dice = Dice(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15));
        let mut sessions = Vec::new();
        let author = add_session(&store);
        let entry = NewCouncilEntry {
            space_id: Some("g".into()),
            author_session_id: author,
            activation_id: "active".into(),
            title: Some("Title".into()),
            content: "Question".into(),
            idempotency_key: "key".into(),
            fingerprint: "print".into(),
            ..Default::default()
        };
        let entry = store.council_insert(&entry, &[], false).unwrap().entry;
        for round in 0..150 {
            step(
                &store,
                &mut dice,
                &mut sessions,
                entry.entry_id.cast_signed(),
            );
            if round % 10 != 9 {
                continue;
            }
            let mut asked = sessions.clone();
            asked.push("missing".into());
            let found = store.sessions_turn_summary(&asked).unwrap();
            assert_eq!(found.len(), asked.len());
            for id in &asked {
                let turns = store.session_turns_meta(id).unwrap();
                assert_eq!(found[id], counted(&turns), "seed {seed} round {round} {id}");
                assert_eq!(
                    store
                        .sessions_turn_summary(std::slice::from_ref(id))
                        .unwrap()[id],
                    found[id]
                );
            }
        }
        let wanted = serde_json::to_string(&sessions).unwrap();
        let fast = store
            .read(|db| {
                rows(db, sql::TURN_SUMMARIES, [&wanted], |r| {
                    r.get::<_, String>("sid")
                })
            })
            .unwrap();
        seen[0] += fast.len();
        seen[1] += sessions.len() - fast.len();
        seen[2] += sessions
            .iter()
            .filter(|id| store.session_turns_meta(id).unwrap().is_empty())
            .count();
    }
    assert!(seen.iter().all(|count| *count >= 12), "{seen:?}");
}
