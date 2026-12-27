use super::*;

fn request() -> Request {
    Request {
        operation: [1; 16],
        space: [4; 16],
        host: LOCAL,
        actor: [5; 32],
        message: [6; 16],
        conversation: [7; 16],
        task: [8; 16],
        agent: [9; 16],
        parts: vec!["Review".into()],
    }
}

#[test]
fn one_admission_across_connections_and_restarts() {
    let dir = Directory::new();
    let mut first = open(&dir);
    let mut second = open(&dir);
    let mut charges = 0;
    let mut activations = 0;
    let mut admit = |_: &Request| {
        charges += 1;
        assert_eq!(
            second.admit_once(PEER, &request(), |_| panic!("concurrent activation"))?,
            Outcome::Unknown
        );
        activations += 1;
        Ok(Decision::Applied)
    };
    for _ in 0..2 {
        assert_eq!(
            first.admit_once(PEER, &request(), &mut admit).unwrap(),
            Outcome::Recorded(Decision::Applied)
        );
    }
    assert_eq!((charges, activations), (1, 1));
    drop(first);
    drop(second);
    let mut store = open(&dir);
    assert_eq!(
        store.admit_once(PEER, &request(), |_| panic!()).unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
    assert!(store.next_pending(IN).unwrap().is_none());
    assert!(store.next_pending(OUT).unwrap().is_none());
    assert_eq!(
        store
            .admit_once(OTHER, &request(), |_| Ok(Decision::Refused))
            .unwrap(),
        Outcome::Recorded(Decision::Refused)
    );
    assert_eq!(
        store.admit_once(OTHER, &request(), |_| panic!()).unwrap(),
        Outcome::Recorded(Decision::Refused)
    );
    let mut local = Spool::open(&dir.0, OTHER).unwrap();
    let mut input = request();
    input.host = OTHER;
    assert_eq!(
        local
            .admit_once(PEER, &input, |_| Ok(Decision::Applied))
            .unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
}

#[test]
fn reject_changed_intent_across_operation_kinds() {
    let dir = Directory::new();
    let mut store = open(&dir);
    assert_eq!(
        store
            .admit_once(PEER, &request(), |_| Ok(Decision::Applied))
            .unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
    for changed in [
        Request {
            agent: [0; 16],
            ..request()
        },
        Request {
            actor: OTHER,
            ..request()
        },
        Request {
            task: [0; 16],
            ..request()
        },
        Request {
            host: PEER,
            ..request()
        },
        Request {
            message: [0; 16],
            ..request()
        },
        Request {
            conversation: [0; 16],
            ..request()
        },
        Request {
            space: [0; 16],
            ..request()
        },
        Request {
            parts: vec!["Other".into()],
            ..request()
        },
    ] {
        assert!(store.admit_once(PEER, &changed, |_| panic!()).is_err());
    }
    assert!(store.receive(PEER, &record(1)).is_err());
    stored(store.enqueue(PEER, &record(1)).unwrap());
    stored(store.receive(PEER, &record(2)).unwrap());
    let live = Request {
        operation: [2; 16],
        ..request()
    };
    assert!(store.admit_once(PEER, &live, |_| panic!()).is_err());
    let mut changed = record(2);
    changed.intent.actor = OTHER;
    assert!(store.apply_once(PEER, &changed, |_| panic!()).is_err());
    apply(&mut store, PEER, &record(2));
    assert!(store.admit_once(PEER, &live, |_| panic!()).is_err());
}

#[test]
fn failed_reservation_never_enters_callback() {
    let dir = Directory::new();
    let mut store = open(&dir);
    store.db.execute_batch("CREATE TEMP TRIGGER fault AFTER INSERT ON incoming_effect BEGIN SELECT RAISE(FAIL,'reserve'); END;").unwrap();
    assert!(store.admit_once(PEER, &request(), |_| panic!()).is_err());
    drop(store);
    assert_eq!(
        open(&dir)
            .admit_once(PEER, &request(), |_| Ok(Decision::Applied))
            .unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
}

#[test]
fn uncertain_application_cannot_be_repeated_or_marked_done() {
    for callback_failed in [true, false] {
        let dir = Directory::new();
        let mut store = open(&dir);
        let item = record(1);
        let receipt = stored(store.receive(PEER, &item).unwrap());
        if !callback_failed {
            store.db.execute_batch("CREATE TEMP TRIGGER fault AFTER UPDATE ON delivery BEGIN SELECT RAISE(FAIL,'finish'); END;").unwrap();
        }
        let mut calls = 0;
        assert!(
            store
                .apply_once(PEER, &item, |_| {
                    calls += 1;
                    if callback_failed {
                        Err(invalid())
                    } else {
                        Ok(Decision::Applied)
                    }
                })
                .is_err()
        );
        assert_eq!(calls, 1);
        drop(store);
        let mut retry = open(&dir);
        assert_eq!(stored(retry.receive(PEER, &item).unwrap()), receipt);
        let row = retry.next_pending(IN).unwrap().unwrap();
        assert_eq!(
            retry.apply_once(PEER, &row, |_| panic!()).unwrap(),
            Outcome::Unknown
        );
    }
}

#[test]
fn process_loss_after_effect_never_reactivates() {
    const CUT: &str = "VIS_TEST_ONCE_AFTER_EFFECT";
    if env::var_os(CUT).is_some() {
        let mut store = Spool::open(&env::current_dir().unwrap(), LOCAL).unwrap();
        let _ = store.admit_once(PEER, &request(), |_| {
            io::stdout().write_all(b"CHARGED\n").unwrap();
            io::stdout().flush().unwrap();
            process::exit(74)
        });
        panic!("callback did not run");
    }
    let dir = Directory::new();
    let child = Command::new(env::current_exe().unwrap())
        .args([
            "--exact",
            "federation::tests::effects::process_loss_after_effect_never_reactivates",
            "--nocapture",
        ])
        .current_dir(&dir.0)
        .env(CUT, "1")
        .output()
        .unwrap();
    assert_eq!(child.status.code(), Some(74), "{child:?}");
    assert_eq!(
        String::from_utf8(child.stdout)
            .unwrap()
            .matches("CHARGED")
            .count(),
        1
    );
    let mut store = open(&dir);
    assert_eq!(
        store.admit_once(PEER, &request(), |_| panic!()).unwrap(),
        Outcome::Unknown
    );
    assert!(store.next_pending(IN).unwrap().is_none());
}
