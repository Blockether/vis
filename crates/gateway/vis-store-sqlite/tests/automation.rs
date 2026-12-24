use serde_json::json;
use vis_contract::automations::*;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn definition(name: &str) -> Definition {
    Definition::new(name.into(), Vec::new(), String::new(), Target::default())
}

fn owner(extension: &str) -> AutomationOwner {
    AutomationOwner {
        extension: extension.into(),
        key: "work".into(),
        root: "/work".into(),
    }
}

fn run(automation: &str, id: &str, key: &str, created_at: u64) -> RunRecord {
    RunRecord {
        run: Run::queued(
            id.into(),
            automation.into(),
            "Fixture".into(),
            RunTriggerKind::Manual,
            created_at,
        ),
        key: key.into(),
        request: None,
        owner: None,
    }
}

#[test]
fn claimed_callback_cannot_use_a_removed_or_replaced_registration() {
    let db = SqliteStore::memory().unwrap();
    let owner = owner("clock");
    let register = |id: &str, registration: &AutomationOwner| {
        db.automation_upsert_owned(id, &definition("Work"), registration, 0)
            .unwrap()
            .unwrap()
    };
    let claim = |id: &str, registration: &str| {
        let mut row = run(registration, id, id, 0);
        row.run.status = RunStatus::Running;
        row.owner = Some(RunOwner {
            pid: 42,
            started_at: None,
        });
        db.automation_claim_run(&row).unwrap().unwrap();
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
    let running = db.automation_run("stale").unwrap().unwrap().run;
    assert_eq!(running.status, RunStatus::Running);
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
    let owner = owner("clock");
    let mut old = definition("Old");
    old.enabled = false;
    db.automation_upsert_owned("old", &old, &owner, 10).unwrap();
    let new = definition("New");
    let register = || {
        db.automation_upsert_owned("new", &new, &owner, 10)
            .unwrap()
            .unwrap()
    };
    let row = register();
    assert_eq!(row.id, "old");
    assert_eq!(row.definition.name, "New");
    assert!(!row.definition.enabled);
    assert_eq!((row.created_at, row.updated_at), (10, 11));
    assert_eq!(register(), row);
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
fn a_row_of_an_older_gateway_loads_without_the_fields_that_it_lacks() {
    let home = std::env::temp_dir().join(format!("vis-automation-{}", std::process::id()));
    let db = SqliteStore::open(&home).unwrap();
    let path = db.path().unwrap().to_owned();
    drop(db);
    let stored = json!({
        "name": "Other", "triggers": [{"kind": "sunrise"}, {"kind": "once", "at": 5}],
        "prompt": "Go", "target": {"mode": "persistent"},
        "delivery": {"callback": {"url": "https://example.invalid/"}},
    });
    let sql = rusqlite::Connection::open(path).unwrap();
    sql.execute(
        "INSERT INTO automation(id,name,enabled,definition,created_at,updated_at) VALUES('a','Old',0,?1,1,2)",
        [stored.to_string()],
    )
    .unwrap();
    drop(sql);

    let db = SqliteStore::open(&home).unwrap();
    let row = db.automation_get("a").unwrap().unwrap();
    let mut wanted = definition("Old");
    wanted.enabled = false;
    wanted.triggers = vec![Trigger::Once { at: 5 }];
    wanted.prompt = "Go".into();
    wanted.target = TargetPersistent { root: None }.into();
    wanted.delivery.callback = Some(Callback::new("https://example.invalid/".into()));
    assert!(row.definition == wanted, "{:?}", row.definition);
    assert_eq!((row.created_at, row.updated_at), (1, 2));
    drop(db);
    std::fs::remove_dir_all(home).unwrap();
}

#[test]
fn run_claim_and_callback_are_idempotent_and_pruning_keeps_active_rows() {
    let db = SqliteStore::memory().unwrap();
    let mut row = AutomationRecord::new("a".into(), definition("Run"), 0);
    row.definition.delivery.callback = Some(Callback::new("https://example.invalid/".into()));
    row.callback_secret = Some("fixture".into());
    db.automation_put(&row).unwrap();
    let claim = |id: &str, key: &str| db.automation_claim_run(&run("a", id, key, 0)).unwrap();
    assert!(claim("id1", "key1").is_some());
    assert!(claim("id2", "key1").is_none());
    let mut second = claim("id2", "key2").unwrap().run;
    let newest = db
        .automation_runs(AutomationRunFilter {
            automation_id: Some("a"),
            limit: Some(1),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(newest[0].run.id, "id2");
    second.status = RunStatus::Completed;
    assert!(
        !db.automation_transition(&second, RunStatus::Running)
            .unwrap()
    );
    assert!(
        db.automation_transition(&second, RunStatus::Queued)
            .unwrap()
    );
    assert_eq!(
        db.automation_run("id2").unwrap().unwrap().run.status,
        RunStatus::Completed
    );
    let mut callback = CallbackRecord {
        id: "d".into(),
        run_id: "id2".into(),
        event: RunEventType::RunCompleted,
        payload: String::new(),
        status: CallbackStatus::Pending,
        attempts: 0,
        next_attempt_at: 100,
        last_error: None,
        created_at: 0,
        updated_at: 0,
    };
    assert!(db.automation_enqueue_callback(&callback).unwrap());
    assert!(!db.automation_enqueue_callback(&callback).unwrap());
    assert!(db.automation_due_callbacks(99, 2).unwrap().is_empty());
    let due = db.automation_due_callbacks(100, 2).unwrap();
    assert_eq!(due[0].url.as_deref(), Some("https://example.invalid/"));
    assert_eq!(due[0].secret.as_deref(), Some("fixture"));
    assert_eq!(due[0].request, callback);
    callback.attempts = 1;
    callback.next_attempt_at = 200;
    callback.last_error = Some("HTTP 503".into());
    assert!(db.automation_update_callback(&callback).unwrap());
    assert!(db.automation_due_callbacks(199, 2).unwrap().is_empty());
    assert_eq!(
        db.automation_due_callbacks(200, 2).unwrap()[0].request,
        callback
    );
    assert_eq!(db.automation_prune_runs("a", 0).unwrap(), 1);
    assert!(db.automation_due_callbacks(200, 2).unwrap().is_empty());
    assert_eq!(
        db.automation_runs(AutomationRunFilter {
            statuses: &[RunStatus::Queued],
            ..Default::default()
        })
        .unwrap()[0]
            .run
            .id,
        "id1"
    );
}

#[test]
fn run_admission_bounds_the_queue_and_allows_only_one_active_run() {
    let db = SqliteStore::memory().unwrap();
    db.automation_put(&AutomationRecord::new(
        "fixture".into(),
        definition("Fixture"),
        0,
    ))
    .unwrap();
    let claim = |n: u64| {
        db.automation_claim_run(&run("fixture", &n.to_string(), &format!("manual:{n}"), n))
            .unwrap()
            .unwrap()
            .run
    };
    let start = |mut run: Run| {
        run.status = RunStatus::Running;
        db.automation_transition(&run, RunStatus::Queued).unwrap()
    };
    let first = claim(1);
    assert_eq!(first.status, RunStatus::Queued);
    assert!(start(first));
    let mut waiting = Vec::new();
    for i in 2..10 {
        waiting.push(claim(i));
    }
    assert!(waiting.iter().all(|run| run.status == RunStatus::Queued));
    assert!(!start(waiting.remove(0)));
    let full = claim(10);
    assert_eq!(full.status, RunStatus::Skipped);
    assert_eq!(full.reason.as_deref(), Some("queue_full"));
    assert_eq!(full.finished_at, Some(10));
}
