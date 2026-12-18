use super::*;

fn target() -> Target<'static> {
    Target {
        caller: Actor::User {
            audience: "gateway",
            subject: "secret-subject",
        },
        gateway: "gateway",
        owner: "secret-owner",
        export: "secret-export",
    }
}

#[test]
fn denied_and_cancelled_attempts_are_distinct_and_redacted() {
    let first = Attempt::begin(&target()).unwrap();
    let second = Attempt::begin(&target()).unwrap();
    let ids = [first.id().to_owned(), second.id().to_owned()];
    assert_ne!(ids[0], ids[1]);
    drop(first);
    second.admit(Instant::now() + std::time::Duration::from_secs(60));
    drop(second);
    let rows = records().unwrap();
    for (id, decision, outcome) in [
        (&ids[0], "Denied", "Rejected"),
        (&ids[1], "Admitted", "Cancelled"),
    ] {
        let row = rows.iter().find(|row| &row.invocation_id == id).unwrap();
        assert_eq!(
            serde_json::to_value(row).unwrap(),
            serde_json::json!({
                "caller":identity(&["user","gateway","secret-subject"]),
                "export":identity(&["export","gateway","secret-owner","secret-export"]),
                "invocation_id":id,"decision":decision,"outcome":outcome
            })
        );
        assert!(!serde_json::to_string(row).unwrap().contains("secret"));
    }
}

#[test]
fn a_full_journal_keeps_live_calls_but_recovers_expired_slots() {
    let live = Attempt::begin(&target()).unwrap();
    live.admit(Instant::now() + std::time::Duration::from_secs(60));
    let mut rows = VecDeque::from(vec![live.0.clone(); CAPACITY]);
    assert!(make_room(&mut rows).is_err());
    let stale = Attempt::begin(&target()).unwrap();
    stale.admit(Instant::now());
    rows[CAPACITY - 1] = stale.0.clone();
    make_room(&mut rows).unwrap();
    assert_eq!(rows.len(), CAPACITY - 1);
    assert_eq!(live.0.current(), None);
    assert_eq!(stale.end(Outcome::Delivered), Outcome::TimedOut);
    assert_eq!(live.end(Outcome::Delivered), Outcome::Delivered);
}

#[test]
fn audit_keys_do_not_alias_across_components() {
    assert_ne!(identity(&["ab", "c"]), identity(&["a", "bc"]));
    assert_ne!(
        identity(&["user", "gateway", "caller"]),
        identity(&["user", "other", "caller"])
    );
    assert_eq!(identity(&[&"x".repeat(1025)]), "invalid");
}
