use vis_testkit::counterexample::{Case, Vocabulary};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Action {
    Grant,
    Revoke,
    Unknown,
}
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Decision {
    Allow,
    Deny,
}

const RULES: Vocabulary<Action, Decision> = Vocabulary {
    invariant: "example",
    tool: "model",
    version: "1",
    actions: &[("Grant", Action::Grant), ("Revoke", Action::Revoke)],
    decisions: &[("Allow", Decision::Allow), ("Deny", Decision::Deny)],
};

#[test]
fn replay_keeps_order_and_reports_the_first_wrong_step() {
    let case = Case {
        seed: u64::MAX,
        trace: vec![
            (Action::Grant, Decision::Allow),
            (Action::Revoke, Decision::Deny),
        ],
    };
    let saved = RULES.encode(&case).unwrap();
    let restored = RULES.decode(&saved).unwrap();
    assert_eq!(case, restored);
    let ambiguous = Vocabulary {
        actions: &[("Grant", Action::Grant), ("Grant", Action::Revoke)],
        ..RULES
    };
    assert!(ambiguous.encode(&case).is_err());
    let missing = Vocabulary {
        version: "",
        ..RULES
    };
    assert!(missing.encode(&case).is_err());
    assert_eq!(RULES.encode(&restored).unwrap(), saved);
    assert_eq!(restored.check(|_| Decision::Allow), Err(2));
    assert_eq!(restored.check(|_| Decision::Deny), Err(1));
}

#[test]
fn refuse_incomplete_or_unreviewed_data_without_echoing_input() {
    let mut case = Case {
        seed: 3,
        trace: vec![],
    };
    assert!(RULES.encode(&case).is_err());
    assert_eq!(case.check(|_| unreachable!()), Err(0));
    case.trace.push((Action::Unknown, Decision::Allow));
    assert!(RULES.encode(&case).is_err());
    case.trace[0].0 = Action::Grant;
    let saved = RULES.encode(&case).unwrap();
    for (before, after) in [
        ("Grant", "private-input"),
        ("Allow", "private-input"),
        ("model", "unreviewed"),
        ("model", "mo del"),
        ("example", "other"),
        ("\"1\"", "\"2\""),
        ("3", "-1"),
        ("3", "null"),
        ("{", "{\"token\":\"private-input\","),
        ("\"seed\":3", "\"seed\":1,\"seed\":3"),
    ] {
        let invalid = saved.replacen(before, after, 1);
        assert_ne!(saved, invalid);
        assert!(
            !RULES
                .decode(&invalid)
                .unwrap_err()
                .contains("private-input")
        );
    }
}
