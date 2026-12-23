use serde_json::json;
use vis_engine::fold::{Intent, Scope, fold_owner};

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
fn malformed_fold_fields_are_still_rejected() {
    for saved in [
        json!({"issued_turn":12,"scopes":["t12/i1"],"turns":null}),
        json!({"issued_turn":12,"scopes":["t12/i1"],"turns":"wrong"}),
        json!({"scopes":["t12/i1"]}),
    ] {
        assert!(serde_json::from_value::<Intent>(saved).is_err());
    }
}
