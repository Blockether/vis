use serde_json::json;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

#[test]
fn claimed_callback_cannot_use_a_removed_or_replaced_registration() {
    let db = SqliteStore::memory().unwrap();
    let owner = AutomationOwner {
        extension: "clock".into(),
        key: "work".into(),
        root: "/work".into(),
    };
    let register = |id: &str, registration: &AutomationOwner| {
        db.automation_upsert_owned(
            &Automation {
                id: id.into(),
                name: "Work".into(),
                enabled: true,
                definition: json!({"enabled":true}),
                ..Default::default()
            },
            registration,
        )
        .unwrap()
        .unwrap()
    };
    let claim = |id: &str, registration: &str| {
        db.automation_claim_run(&AutomationRun {
            id: id.into(),
            automation_id: registration.into(),
            trigger_kind: "manual".into(),
            trigger_key: id.into(),
            status: "running".into(),
            owner_pid: Some(42),
            ..Default::default()
        })
        .unwrap()
        .unwrap();
    };
    let input = NewTurn {
        session_id: db
            .session_create(&NewSession {
                root: owner.root.clone(),
                ..Default::default()
            })
            .unwrap(),
        user_request: Some("fixture".into()),
        ..Default::default()
    };
    let begin = |id| db.automation_callback_turn(id, &owner, 42, &input).unwrap();
    let first = register("original", &owner);
    claim("stale", &first.id);
    let other = AutomationOwner {
        extension: "other".into(),
        ..owner.clone()
    };
    let alternate = register("alternate", &other);
    assert_ne!(alternate.id, first.id);
    assert!(
        db.automation_callback_turn("stale", &other, 42, &input)
            .unwrap()
            .is_none()
    );
    let running = db.automation_run("stale").unwrap().unwrap();
    assert_eq!(running.status, "running");
    assert_eq!(running.automation_id, first.id);
    assert_eq!(
        db.automation_delete_owned(&owner.extension, &owner.root, &[])
            .unwrap(),
        1
    );
    assert!(begin("stale").is_none());
    let replacement = register("replacement", &owner);
    assert_ne!(replacement.id, first.id);
    assert!(begin("stale").is_none());
    claim("current", &replacement.id);
    assert!(begin("current").unwrap().attempt_id.is_some());
}

#[test]
fn owner_reload_keeps_pause_and_timestamp_when_unchanged() {
    let db = SqliteStore::memory().unwrap();
    let owner = AutomationOwner {
        extension: "clock".into(),
        key: "work".into(),
        root: "/work".into(),
    };
    let original = Automation {
        id: "old".into(),
        name: "Old".into(),
        definition: json!({"enabled":false}),
        updated_at: 10,
        ..Default::default()
    };
    db.automation_upsert_owned(&original, &owner).unwrap();
    let updated = Automation {
        id: "new".into(),
        name: "New".into(),
        enabled: true,
        definition: json!({"enabled":true}),
        ..original
    };
    let row = db
        .automation_upsert_owned(&updated, &owner)
        .unwrap()
        .unwrap();
    assert_eq!(row.id, "old");
    assert!(!row.enabled);
    assert_eq!(row.definition["enabled"], false);
    assert_eq!(row.updated_at, 11);
    assert_eq!(
        db.automation_upsert_owned(&updated, &owner).unwrap(),
        Some(row)
    );
    assert_eq!(
        db.automation_delete_owned("clock", "/work", &["work"])
            .unwrap(),
        0
    );
    assert_eq!(
        db.automation_delete_other_owners("/work", &["different"])
            .unwrap(),
        1
    );
}

#[test]
fn run_claim_and_delivery_are_idempotent_and_pruning_keeps_active_rows() {
    let db = SqliteStore::memory().unwrap();
    db.automation_put(&Automation {
        id: "a".into(),
        name: "Run".into(),
        definition: json!({"delivery":{"callback":{"url":"https://example.invalid/"}}}),
        callback_secret: Some("fixture".into()),
        ..Default::default()
    })
    .unwrap();
    let run = |id: &str, key: &str| AutomationRun {
        id: id.into(),
        automation_id: "a".into(),
        trigger_kind: "manual".into(),
        trigger_key: key.into(),
        status: "queued".into(),
        ..Default::default()
    };
    assert!(
        db.automation_claim_run(&run("id1", "key1"))
            .unwrap()
            .is_some()
    );
    assert!(
        db.automation_claim_run(&run("id2", "key1"))
            .unwrap()
            .is_none()
    );
    assert!(
        db.automation_claim_run(&run("id2", "key2"))
            .unwrap()
            .is_some()
    );
    assert_eq!(db.automation_last_runs().unwrap()["a"].id, "id2");
    let patch = AutomationRunPatch {
        status: Some("completed".into()),
        ..Default::default()
    };
    assert!(
        db.automation_update_run("id2", &["running"], &patch)
            .unwrap()
            .is_none()
    );
    assert_eq!(
        db.automation_update_run("id2", &["queued"], &patch)
            .unwrap()
            .unwrap()
            .status,
        "completed"
    );
    let delivery = AutomationDelivery {
        id: "d".into(),
        run_id: "id2".into(),
        event: "completed".into(),
        status: "pending".into(),
        next_attempt_at: 100,
        ..Default::default()
    };
    assert!(db.automation_enqueue_delivery(&delivery).unwrap());
    assert!(!db.automation_enqueue_delivery(&delivery).unwrap());
    assert!(db.automation_due_deliveries(99, 2).unwrap().is_empty());
    let due = db.automation_due_deliveries(100, 2).unwrap();
    assert_eq!(
        due[0].callback_url.as_deref(),
        Some("https://example.invalid/")
    );
    assert_eq!(due[0].callback_secret.as_deref(), Some("fixture"));
    assert_eq!(db.automation_prune_runs("a", 0).unwrap(), 1);
    assert!(db.automation_due_deliveries(100, 2).unwrap().is_empty());
    assert_eq!(
        db.automation_runs(AutomationRunFilter {
            statuses: &["queued"],
            ..Default::default()
        })
        .unwrap()[0]
            .id,
        "id1"
    );
}

#[test]
fn run_admission_bounds_the_queue_and_allows_only_one_active_run() {
    let db = SqliteStore::memory().unwrap();
    db.automation_put(&Automation {
        id: "fixture".into(),
        name: "Fixture".into(),
        definition: json!({}),
        ..Default::default()
    })
    .unwrap();
    let claim = |n: u8| {
        db.automation_claim_run(&AutomationRun {
            id: n.to_string(),
            automation_id: "fixture".into(),
            trigger_kind: "manual".into(),
            trigger_key: format!("manual:{n}"),
            status: "queued".into(),
            created_at: i64::from(n),
            ..Default::default()
        })
        .unwrap()
        .unwrap()
    };
    let active = AutomationRunPatch {
        status: Some("running".into()),
        ..Default::default()
    };
    assert_eq!(claim(1).status, "queued");
    assert!(db.automation_transition("1", "queued", &active).unwrap());
    for i in 2..10 {
        assert_eq!(claim(i).status, "queued");
    }
    assert!(!db.automation_transition("2", "queued", &active).unwrap());
    let full = claim(10);
    assert_eq!(full.status, "skipped");
    assert_eq!(full.reason.as_deref(), Some("queue_full"));
    assert_eq!(full.finished_at, Some(10));
}
