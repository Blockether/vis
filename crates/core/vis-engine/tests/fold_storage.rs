use std::collections::BTreeSet;

use serde_json::json;
use vis_engine::fold::{Intent, Scope, Universe, fold_owner, select};

#[test]
fn saved_iteration_fold_keeps_its_scope_without_folding_the_turn() {
    // The shape saved by session d3e4c99f after folding t1-t11, then t12/i1.
    let saved = json!([
        {"issued_turn":12,"scopes":["t1/i1"],"turns":[1],"gist":"Earlier work"},
        {"issued_turn":12,"scopes":["t12/i1"],"gist":"Settled step"}
    ]);
    let ledger: Vec<Intent> = serde_json::from_value(saved.clone()).unwrap();
    assert_eq!(serde_json::to_value(&ledger).unwrap(), saved);
    assert!(fold_owner(&ledger, 1, None).is_some());
    assert!(fold_owner(&ledger, 12, None).is_none());
    assert_eq!(
        fold_owner(
            &ledger,
            12,
            Some(Scope {
                turn: 12,
                iteration: 1
            })
        )
        .unwrap()
        .gist
        .as_deref(),
        Some("Settled step")
    );
    assert!(
        fold_owner(
            &ledger,
            12,
            Some(Scope {
                turn: 12,
                iteration: 2
            })
        )
        .is_none()
    );
}

#[test]
fn every_selected_fold_round_trips_with_and_without_a_gist() {
    let universe = Universe {
        current_turn: Some(3),
        prior_turns: BTreeSet::from([1, 2]),
        steps: BTreeSet::from([
            Scope {
                turn: 1,
                iteration: 1,
            },
            Scope {
                turn: 3,
                iteration: 1,
            },
            Scope {
                turn: 3,
                iteration: 2,
            },
        ]),
    };
    for key in ["t1", "t2", "t3/i1", "t3/i1-i2", "-t2", "t1,t3/i1"] {
        for gist in [None, Some(json!("Saved work"))] {
            let intent = select(&universe, &json!(key), gist.as_ref())
                .unwrap()
                .unwrap()
                .intent;
            let saved = serde_json::to_value(&intent).unwrap();
            assert_eq!(serde_json::from_value::<Intent>(saved).unwrap(), intent);
        }
    }
}

#[test]
fn malformed_fold_fields_are_still_rejected() {
    for saved in [
        json!({"issued_turn":12,"scopes":["t12/i1"],"turns":null}),
        json!({"issued_turn":12,"scopes":["t12/i1"],"turns":"wrong"}),
        json!({"scopes":["t12/i1"]}),
    ] {
        assert!(serde_json::from_value::<Intent>(saved).is_err());
    }
}
