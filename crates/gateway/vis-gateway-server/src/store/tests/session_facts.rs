//! The session list and one session show the facts that a read of each turn gives.

use super::*;
use db::TurnStatus::{Done, Error, Interrupted, Running};
use vis_contract::gateway::RequestKind;

/// The facts as the store counted them from each turn, before it had `sessions_turn_summary`.
fn counted(
    page: db::SessionPageFacts,
    is_claimed: bool,
    turns: &[db::TurnMeta],
) -> db::Result<SessionFacts> {
    let mut scoped = scope(page, is_claimed)?;
    scoped.last_activity_ms = turns
        .iter()
        .map(|turn| turn.created_at)
        .max()
        .unwrap_or(scoped.session.created_at);
    scoped.turn_count = turns.len() as i64;
    let user_turns = turns.iter().filter(|t| t.request_kind == RequestKind::User);
    let latest = user_turns.clone().next_back().map(|t| t.status);
    scoped.was_failed = latest == Some(db::TurnStatus::Error);
    scoped.was_interrupted = latest == Some(db::TurnStatus::Interrupted);
    scoped.answer_count = user_turns
        .filter(|t| t.status != db::TurnStatus::Running)
        .count() as i64;
    Ok(scoped)
}

fn add_session(store: &dyn db::Store, title: &str) -> db::Result<String> {
    store.session_create(&db::NewSession {
        root: "/work".into(),
        title: Some(title.into()),
        claimed: Some(title != "unclaimed"),
        ..Default::default()
    })
}

/// Add a turn of a person. A running turn stays open, and an interrupted one was cancelled.
fn add_turn(store: &dyn db::Store, session: &str, end: db::TurnStatus) -> db::Result<String> {
    let turn = store.turn_create(&db::NewTurn {
        session_id: session.into(),
        user_request: Some("Work".into()),
        ..Default::default()
    })?;
    if end != Running {
        let finish = db::FinishTurn {
            status: Some(end),
            prior_outcome: (end == Interrupted).then_some(db::PriorOutcome::Cancelled),
            ..Default::default()
        };
        assert!(store.turn_finish(&turn, &finish)?);
    }
    Ok(turn)
}

/// Fill the store. Return the title of each session.
fn fill(store: &dyn db::Store) -> db::Result<Vec<&'static str>> {
    add_session(store, "no turns")?;
    for (title, turns) in [
        ("running", &[Running][..]),
        ("finished", &[Error, Done]),
        ("failed", &[Done, Error]),
        ("cancelled", &[Done, Interrupted]),
        ("runs again", &[Error, Running]),
        ("unclaimed", &[Done]),
    ] {
        let session = add_session(store, title)?;
        for end in turns {
            add_turn(store, &session, *end)?;
        }
    }
    // The newest turn answers the Council, so the failed one is the last turn of a person.
    let council = add_session(store, "council")?;
    add_turn(store, &council, Error)?;
    let entry = db::NewCouncilEntry {
        space_id: Some("space".into()),
        author_session_id: council.clone(),
        activation_id: "active".into(),
        title: Some("Title".into()),
        content: "Question".into(),
        idempotency_key: "key".into(),
        fingerprint: "print".into(),
        ..Default::default()
    };
    let entry = store.council_insert(&entry, &[], false)?.entry;
    store.turn_create(&db::NewTurn {
        session_id: council,
        request_kind: RequestKind::Council,
        council_entry_id: Some(entry.entry_id.cast_signed()),
        ..Default::default()
    })?;
    // A branch in the session shows the turns of the branch before it.
    let branch = add_session(store, "branch")?;
    add_turn(store, &branch, Done)?;
    let fork = db::ForkSession {
        root: "/work".into(),
        title: Some("branch".into()),
        provider: None,
        model: None,
    };
    assert!(store.session_fork(&branch, &fork)?.is_some());
    add_turn(store, &branch, Interrupted)?;
    // A copy has its own turns, up to the chosen one.
    let source = add_session(store, "source")?;
    let first = add_turn(store, &source, Error)?;
    add_turn(store, &source, Done)?;
    let copy = store.session_fork_with_state(&source, &first, "/work", &mut |_, _| Ok(()))?;
    assert!(copy.is_some());
    Ok(vec![
        "no turns",
        "running",
        "finished",
        "failed",
        "cancelled",
        "runs again",
        "council",
        "branch",
        "source",
        "source (fork)",
    ])
}

#[tokio::test]
async fn listed_facts_equal_the_facts_counted_from_each_turn() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut titles = store.call(|w| fill(&*w.db)).await.unwrap();
    let mut listed = store.session_list(Default::default()).await.unwrap();
    let expected = store
        .read(|r| {
            let rows = r.db.session_list(None)?;
            let ids: Vec<_> = rows.iter().map(|row| row.id.clone()).collect();
            let mut pages = r.db.session_page_facts(&ids)?;
            rows.iter()
                .map(|row| {
                    let page = pages.remove(&row.id).unwrap();
                    let turns = r.db.session_turns_meta(&row.id)?;
                    counted(page, row.claimed_at != 0, &turns)
                })
                .collect::<db::Result<Vec<_>>>()
        })
        .await
        .unwrap();
    assert_eq!(format!("{listed:#?}"), format!("{expected:#?}"));
    for facts in &expected {
        let one = store.session_get(facts.session.id.clone()).await.unwrap();
        assert_eq!(format!("{:#?}", one.unwrap()), format!("{facts:#?}"));
    }

    let title = |facts: &SessionFacts| facts.session.title.clone().unwrap();
    listed.sort_by_key(title);
    titles.sort_unstable();
    assert_eq!(listed.iter().map(title).collect::<Vec<_>>(), titles);
    let shown: Vec<_> = listed
        .iter()
        .map(|s| {
            let ends = (s.was_failed, s.was_interrupted);
            (title(s), s.turn_count, s.answer_count, ends)
        })
        .collect();
    let row = |title: &str, turns, answers, ends| (title.to_owned(), turns, answers, ends);
    assert_eq!(
        shown,
        [
            row("branch", 2, 2, (false, true)),
            row("cancelled", 2, 2, (false, true)),
            row("council", 2, 1, (true, false)),
            row("failed", 2, 2, (true, false)),
            row("finished", 2, 2, (false, false)),
            row("no turns", 0, 0, (false, false)),
            row("running", 1, 0, (false, false)),
            row("runs again", 2, 1, (false, false)),
            row("source", 2, 2, (false, false)),
            row("source (fork)", 1, 1, (true, false)),
        ]
    );
    drop(store);
    worker.join().unwrap();
}
