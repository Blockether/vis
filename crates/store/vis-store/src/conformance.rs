//! Cases that each store backend must pass. A backend runs each case on a new,
//! empty store; see `vis-store-sqlite/tests/conformance.rs`.

use crate::*;
use serde_json::Value;

/// One case: its name and the check. An `Err` names the broken promise.
pub type Case = (&'static str, fn(&mut dyn Store) -> Result<()>);

/// Each case of the contract.
pub const CASES: [Case; 5] = [
    (
        "a session reads back and a tree delete removes it",
        sessions,
    ),
    ("turns keep their order and their finish", turns),
    ("a second claim conflicts while a turn runs", running),
    ("a settings edit writes once and reads back", settings),
    ("a closed store refuses each call", closed),
];

fn ensure(condition: bool, promise: &'static str) -> Result<()> {
    if condition {
        Ok(())
    } else {
        Err(Error::Invalid(promise))
    }
}

fn session(store: &dyn Store) -> Result<String> {
    store.session_create(&NewSession {
        root: "/work".into(),
        ..NewSession::default()
    })
}

fn sessions(store: &mut dyn Store) -> Result<()> {
    let id = session(store)?;
    let read = store.session_get(&id)?;
    ensure(
        read.is_some_and(|s| s.id == id),
        "session_get reads a new session",
    )?;
    let listed = store.session_list(None)?;
    ensure(
        listed.iter().any(|row| row.id == id),
        "session_list shows it",
    )?;
    let deleted = store.session_delete_tree(&id)?;
    ensure(
        deleted.deleted_session_ids == [id.clone()],
        "the tree delete names it",
    )?;
    ensure(
        store.session_get(&id)?.is_none(),
        "a deleted session is gone",
    )
}

fn turns(store: &mut dyn Store) -> Result<()> {
    let sid = session(store)?;
    let turn = |request: &str| NewTurn {
        session_id: sid.clone(),
        user_request: Some(request.into()),
        ..NewTurn::default()
    };
    let first = store.turn_create(&turn("one"))?;
    let second = store.turn_create(&turn("two"))?;
    let finish = FinishTurn {
        status: Some(TurnStatus::Error),
        ..FinishTurn::default()
    };
    ensure(store.turn_finish(&first, &finish)?, "turn_finish writes")?;
    let rows = store.session_turns(&sid)?;
    let order: Vec<_> = rows
        .iter()
        .map(|t| (t.meta.id.as_str(), t.meta.position))
        .collect();
    ensure(
        order == [(first.as_str(), 1), (second.as_str(), 2)],
        "turns keep their order",
    )?;
    ensure(
        rows.first()
            .is_some_and(|t| t.meta.status == TurnStatus::Error),
        "the finish status reads back",
    )
}

fn running(store: &mut dyn Store) -> Result<()> {
    let sid = session(store)?;
    let claim = |id: &str| NewTurn {
        id: Some(id.into()),
        session_id: sid.clone(),
        status: Some(TurnStatus::Running),
        ..NewTurn::default()
    };
    let queue = QueueUpdate::default();
    store.claim_recoverable_turn(&claim("first"), &queue, None, None)?;
    let second = store.claim_recoverable_turn(&claim("second"), &queue, None, None);
    ensure(
        matches!(second, Err(Error::Conflict(Conflict::TurnRunning))),
        "a second claim is a TurnRunning conflict",
    )?;
    ensure(
        store.session_turn(&sid, "second")?.is_none(),
        "the refused claim writes nothing",
    )
}

fn settings(store: &mut dyn Store) -> Result<()> {
    let sid = session(store)?;
    let mut runs = 0;
    let edited = store.edit_scoped_settings(SettingScope::Session, &sid, &mut |old| {
        runs += 1;
        let mut new = old.clone();
        new.insert("theme".into(), Value::from("dark"));
        Ok(new)
    })?;
    ensure(runs == 1, "an edit without contention runs once")?;
    let read = store.scoped_settings(SettingScope::Session, &sid)?;
    ensure(read == edited, "the edit reads back")?;
    store.set_scoped_setting(SettingScope::Session, &sid, "theme", None)?;
    let read = store.scoped_settings(SettingScope::Session, &sid)?;
    ensure(!read.contains_key("theme"), "a set to none removes the key")
}

fn closed(store: &mut dyn Store) -> Result<()> {
    store.close();
    ensure(
        matches!(store.session_list(None), Err(Error::Closed)),
        "a closed store is closed",
    )
}
