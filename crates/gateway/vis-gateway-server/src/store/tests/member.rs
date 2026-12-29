//! A session of one owner stays closed to the sessions of another owner.

use super::*;
use vis_gateway_core::{
    history::{Query, read, read_text},
    services::Snapshots as _,
};
use vis_store::{NavigationStore, SessionStore};
use vis_store_sqlite::{SqliteStore, ownership::session::provision};

#[tokio::test]
async fn a_session_reads_only_the_history_of_its_own_owner() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let root = home.0.to_string_lossy().into_owned();
    let [alice, other, bobs, bobs_other] = store
        .call(move |w| {
            let add = |owner_id: Option<String>| {
                let id = w.db.session_create(&db::NewSession {
                    root: root.clone(),
                    owner_id,
                    claimed: Some(true),
                    ..Default::default()
                })?;
                w.db.turn_create(&db::NewTurn {
                    session_id: id.clone(),
                    user_request: Some("Account activations: 35".into()),
                    ..Default::default()
                })?;
                Ok::<_, db::Error>(id)
            };
            // A missing owner and "local" are both the owner of the gateway.
            Ok([
                add(None)?,
                add(Some("local".into()))?,
                add(Some(bob.clone()))?,
                add(Some(bob))?,
            ])
        })
        .await
        .unwrap();
    let missing = "00000000-0000-4000-8000-000000000000";
    for (actor, target, is_open) in [
        (&alice, &alice, true),
        (&alice, &other, true),
        (&other, &alice, true),
        (&bobs, &bobs, true),
        (&bobs, &bobs_other, true),
        (&bobs, &alice, false),
        (&bobs, &other, false),
        (&alice, &bobs, false),
    ] {
        for name in [target.clone(), format!("vis_session_id#{target}")] {
            let index = read(&g, actor, Some(&name), &Query::default()).await;
            let text = read_text(&g, actor, &name, "t:1:request", 0).await;
            if is_open {
                assert!(index.is_ok() && text.is_ok(), "{index:?} {text:?}");
                continue;
            }
            // The answer is the same as for a session that does not exist.
            let absent = read(&g, actor, Some(missing), &Query::default())
                .await
                .unwrap_err();
            for error in [index.unwrap_err(), text.unwrap_err()] {
                assert_eq!(error.status, 404);
                assert_eq!(
                    error.message().replace(target.as_str(), missing),
                    absent.message()
                );
            }
        }
    }
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn a_member_session_gets_no_host_secrets_and_no_mcp_servers() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let project = home.0.join("project");
    std::fs::create_dir(&project).unwrap();
    std::fs::write(
        project.join("vis.yml"),
        "environment:\n  API_TOKEN:\n    env: PATH\n",
    )
    .unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let root = project.to_string_lossy().into_owned();
    let [alice, bobs] = store
        .call(move |w| {
            let add = |owner_id: Option<String>| {
                w.db.session_create(&db::NewSession {
                    root: root.clone(),
                    owner_id,
                    claimed: Some(true),
                    ..Default::default()
                })
            };
            Ok([add(None)?, add(Some(bob))?])
        })
        .await
        .unwrap();
    // Only the gateway itself, without a session, uses the global file alone.
    // An unknown session is not the gateway.
    std::fs::write(
        home.0.join("vis.yml"),
        "environment:\n  API_TOKEN:\n    env: PATH\n",
    )
    .unwrap();
    let missing = "00000000-0000-4000-8000-000000000000";
    let count = async |sid: &str| store.config_rows(sid.into()).await.unwrap().len();
    assert_eq!((count("").await, count(missing).await), (1, 0));
    // The owner of the gateway keeps both. This proves that the setup works.
    for (sid, is_open) in [(alice, true), (bobs, false)] {
        let rows = store.config_rows(sid.clone()).await.unwrap();
        let facts = store.session_get(sid).await.unwrap().unwrap();
        let owners = crate::turns::mcp_owners(&facts);
        assert_eq!((!rows.is_empty(), !owners.is_empty()), (is_open, is_open));
    }
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_member_session_never_gets_a_global_secret() {
    use vis_gateway_core::secrets::{SecretRow, Source};
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let root = home.0.to_string_lossy().into_owned();
    let [alice, bobs] = store
        .call(move |w| {
            let add = |owner_id: Option<String>| {
                w.db.session_create(&db::NewSession {
                    root: root.clone(),
                    owner_id,
                    claimed: Some(true),
                    ..Default::default()
                })
            };
            Ok([add(None)?, add(Some(bob))?])
        })
        .await
        .unwrap();
    let secret = |session: Option<&String>, name: &str| SecretRow {
        session: session.cloned(),
        name: name.into(),
        kind: "test".into(),
        source: Source::Detected,
        value: format!("value-of-{name}"),
        hosts: None,
        created_at: 1,
    };
    store.secret_put(secret(None, "BEFORE_KEY")).await.unwrap();
    store
        .secret_put(secret(Some(&bobs), "OWN_KEY"))
        .await
        .unwrap();
    let names = async |sid: &String| -> Vec<String> {
        let list = g.with_secrets(sid, |secrets| {
            ["AFTER_KEY", "BEFORE_KEY", "OWN_KEY"]
                .into_iter()
                .filter(|name| secrets.value(sid, name).is_some())
                .map(str::to_owned)
                .collect()
        });
        list.await.unwrap()
    };
    // The member is loaded first. The owner still gets every global secret.
    assert_eq!(names(&bobs).await, ["OWN_KEY"]);
    assert_eq!(names(&alice).await, ["BEFORE_KEY"]);
    g.secrets().lock().put(secret(None, "AFTER_KEY")).unwrap();
    assert_eq!(names(&bobs).await, ["OWN_KEY"]);
    assert_eq!(names(&alice).await, ["AFTER_KEY", "BEFORE_KEY"]);
    // Deleting an own secret does not uncover the global one of that name.
    let own = secret(Some(&bobs), "BEFORE_KEY");
    g.secrets().lock().put(own).unwrap();
    assert_eq!(names(&bobs).await, ["BEFORE_KEY", "OWN_KEY"]);
    let gone = g.secrets().lock().delete(Some(&bobs), "BEFORE_KEY");
    assert!(gone.unwrap());
    assert_eq!(names(&bobs).await, ["OWN_KEY"]);
    // The routes of a member session change only its own secrets.
    let path = |sid: &String, name: &str| format!("/v1/sessions/{sid}/secrets/{name}");
    let global = json!({"value": "from-bob", "scope": "global"});
    let put = g.handle(request("PUT", &path(&bobs, "BOB_KEY"), global.clone()));
    let refused = put.await.status;
    let gone = call(
        &g,
        "DELETE",
        &path(&bobs, "BEFORE_KEY"),
        json!({}),
        200,
        None,
    )
    .await;
    let kept = store.secret_rows(alice.clone()).await.unwrap();
    let kept: Vec<_> = kept.iter().map(|row| row.name.as_str()).collect();
    assert_eq!(
        (refused, gone, kept),
        (403, json!({"value":false}), vec!["BEFORE_KEY"])
    );
    let own = json!({"value": "from-bob"});
    call(&g, "PUT", &path(&bobs, "BOB_KEY"), own, 200, None).await;
    call(&g, "DELETE", &path(&bobs, "BOB_KEY"), json!({}), 200, None).await;
    // The owner still writes and deletes a global secret.
    call(&g, "PUT", &path(&alice, "ALICE_KEY"), global, 200, None).await;
    let gone = call(
        &g,
        "DELETE",
        &path(&alice, "ALICE_KEY"),
        json!({}),
        200,
        None,
    )
    .await;
    assert_eq!(gone, json!({"value":true}));
    // The jail of a member does not depend on a configuration.
    assert!(store.secret_jail(bobs.clone()).await.unwrap());
    assert!(!store.secret_jail(alice.clone()).await.unwrap());
    drop((g, store));
    worker.join().unwrap();
}

/// The gateway acts for its owner here: it reads project files outside the
/// jail and starts turns that no person asked for.
#[tokio::test]
async fn settings_and_automations_of_the_owner_leave_a_member_alone() {
    use vis_gateway_core::automation::Scheduler;
    use vis_gateway_core::secrets::{SecretRow, Source};
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_750_000_000_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            configuration: vis_gateway_core::services::Configuration {
                files: Arc::new(crate::config::NativeConfigFiles::default()),
                paths: vis_config::ConfigPaths {
                    home: home.0.to_string_lossy().into_owned(),
                    root: None,
                },
                ..Default::default()
            },
            ..Default::default()
        },
    );
    let folder = home.0.join("project");
    std::fs::create_dir(&folder).unwrap();
    std::fs::write(
        folder.join("vis.yml"),
        "toggles: {bash: false}\njail: {secrets_retention_days: 1}\n",
    )
    .unwrap();
    let root = folder.to_string_lossy().into_owned();
    let (alice, bobs, project) = store
        .call(move |w| {
            let project = w.db.project_create(&db::NewProject {
                owner_id: Some(bob.clone()),
                name: "Personal".into(),
                root: Some(root.clone()),
                ..Default::default()
            })?;
            let add = |owner_id: Option<String>| {
                w.db.session_create(&db::NewSession {
                    root: root.clone(),
                    owner_id,
                    claimed: Some(true),
                    ..Default::default()
                })
            };
            Ok((add(None)?, add(Some(bob))?, project.id))
        })
        .await
        .unwrap();

    // The file in the project changes the owner's session, never the member's.
    let bash = async |sid: &String| {
        let path = format!("/v1/settings?ids=bash&scope=session&target_id={sid}");
        let rows = call(&g, "GET", &path, Value::Null, 200, None).await;
        rows["items"]["bash"]["setting"]["enabled"].clone()
    };
    let seen = (bash(&alice).await, bash(&bobs).await);
    let status = async |scope: &str, id: &String| {
        let path = format!("/v1/settings?scope={scope}&target_id={id}");
        g.handle(request("GET", &path, Value::Null)).await.status
    };
    let personal = status("project", &project).await;

    let mut runs = Vec::new();
    for sid in [&alice, &bobs] {
        let input = json!({
            "name": "Report", "prompt": "hello", "deliver_only": true,
            "triggers": [{"kind": "every", "seconds": 3600}],
            "target": {"mode": "session", "session_id": sid},
        });
        let row = call(&g, "POST", "/v1/automations", input, 200, None).await;
        let id = row["id"].as_str().unwrap();
        let path = format!("/v1/automations/{id}/run");
        let run = call(&g, "POST", &path, json!({}), 200, None).await;
        Scheduler::default().pass(&g).await.unwrap();
        let id = run["id"].as_str().unwrap();
        let path = format!("/v1/automations/runs/{id}");
        let run = call(&g, "GET", &path, Value::Null, 200, None).await;
        runs.push(run["status"].clone());
    }
    assert_eq!(
        (seen, personal, runs),
        (
            (json!(false), json!(true)),
            404,
            vec![json!("completed"), json!("failed")]
        )
    );
    assert_eq!(status("session", &bobs).await, 200);

    // Reading the settings of a member keeps the loaded secrets of the others.
    let live = |sid: &String| SecretRow {
        session: Some(sid.clone()),
        name: "LIVE_KEY".into(),
        kind: "test".into(),
        source: Source::Detected,
        value: "value-of-live".into(),
        hosts: None,
        created_at: 1,
    };
    let mut kept = Vec::new();
    for reader in [&bobs, &alice] {
        g.with_secrets(&alice, |_| ()).await.unwrap();
        g.secrets().lock().put(live(&alice)).unwrap();
        assert_eq!(status("session", reader).await, 200);
        kept.push(g.secrets().lock().value(&alice, "LIVE_KEY").is_some());
    }
    // The project file shortens the life of an owner's secret only.
    let later = i64::try_from(crate::server::wall_ms()).unwrap() + 2 * 86_400_000;
    let mut alive = Vec::new();
    for sid in [&bobs, &alice] {
        store.secret_put(live(sid)).await.unwrap();
        let sid = sid.clone();
        let rows = store.call(move |w| w.db.secret_rows(&sid, later));
        alive.push(rows.await.unwrap().len());
    }
    // MCP servers run with the rights of the gateway owner.
    let mut servers = Vec::new();
    for sid in [&bobs, &alice] {
        let place = json!({"scope": "session", "target_id": sid});
        let list = format!("/v1/mcp/servers?scope=session&target_id={sid}");
        let list = g.handle(request("GET", &list, Value::Null)).await.status;
        let logout = "/v1/mcp/servers/notes/auth/logout";
        let logout = g.handle(request("POST", logout, place)).await.status;
        let app = format!("/v1/sessions/{sid}/mcp-apps/rpc");
        let ask = json!({"server": "notes", "method": "tools/call", "params": {"name": "read"}});
        let app = call(&g, "POST", &app, ask, 200, None).await;
        let refused = |text: &str| text.contains("not available in this session");
        servers.push((list, logout, refused(&app["error"]["message"].to_string())));
    }
    assert_eq!(
        (kept, alive, servers),
        (
            vec![true, false],
            vec![1, 0],
            vec![(403, 403, true), (200, 404, false)]
        )
    );
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn a_local_session_cannot_start_in_the_space_of_a_member() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let space = store
        .space_create(Some(bob), "Personal".into(), None)
        .await
        .unwrap();
    let result = store
        .session_create(NewSession {
            root: Some(home.0.to_string_lossy().into_owned()),
            space_ids: vec![space.id],
            ..Default::default()
        })
        .await;
    assert!(
        store
            .session_list(Default::default())
            .await
            .unwrap()
            .is_empty()
    );
    assert!(result.is_err());
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_project_without_a_root_does_not_inherit_the_gateway_directory() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let project = store
        .project_create(db::NewProject {
            name: "Project without a folder".into(),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(project.root.is_none());

    let missing_root = store
        .session_create(NewSession {
            project_id: Some(project.id.clone()),
            ..Default::default()
        })
        .await;
    assert!(
        missing_root.is_err(),
        "project inherited the gateway directory"
    );
    assert!(
        store
            .session_list(Default::default())
            .await
            .unwrap()
            .is_empty()
    );

    let explicit = home.0.to_string_lossy().into_owned();
    let filed = store
        .session_create(NewSession {
            project_id: Some(project.id.clone()),
            root: Some(explicit.clone()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(filed.facts.root, Some(explicit));
    assert_eq!(filed.facts.session.project_id, Some(project.id));

    let unfiled = store.session_create(NewSession::default()).await.unwrap();
    assert_eq!(unfiled.facts.root, Some(current_dir()));
    assert!(unfiled.facts.session.project_id.is_none());
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_member_session_starts_only_in_an_own_project() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = |name: &str| {
        let folder = home.0.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let (hers, his) = (folder("alice"), folder("bob"));
    let (alices, bobs) = store
        .call({
            let (hers, his, bob) = (hers.clone(), his.clone(), bob.clone());
            move |w| {
                let add = |owner: &str, root: String| {
                    w.db.project_create(&db::NewProject {
                        owner_id: Some(owner.into()),
                        name: "Project".into(),
                        root: Some(root),
                        ..Default::default()
                    })
                    .map(|project| project.id)
                };
                Ok((add("local", hers)?, add(&bob, his)?))
            }
        })
        .await
        .unwrap();
    let new =
        |owner: Option<&String>, project: Option<&String>, root: Option<&String>| NewSession {
            owner: owner.cloned(),
            project_id: project.cloned(),
            root: root.cloned(),
            ..Default::default()
        };
    // Each refused request has a title, so a session left behind is visible.
    for (label, input) in [
        ("no project", new(Some(&bob), None, None)),
        ("only a root", new(Some(&bob), None, Some(&his))),
        ("foreign project", new(Some(&bob), Some(&alices), None)),
        ("foreign root", new(Some(&bob), Some(&bobs), Some(&hers))),
        ("member project of the owner", new(None, Some(&bobs), None)),
    ] {
        assert!(store.session_create(input).await.is_err(), "{label}");
    }
    let keyed = |mut input: NewSession| {
        input.idempotency_key = Some("same".into());
        input
    };
    let first = store
        .session_create(keyed(new(None, Some(&alices), None)))
        .await
        .unwrap();
    assert!(!first.facts.is_member());
    let made = store
        .session_create(keyed(new(Some(&bob), Some(&bobs), None)))
        .await
        .unwrap();
    assert!(made.is_new);
    assert_eq!(made.facts.session.owner_id.as_ref(), Some(&bob));
    assert_eq!(made.facts.root.as_deref(), Some(his.as_str()));
    let again = store
        .session_create(keyed(new(Some(&bob), Some(&bobs), None)))
        .await
        .unwrap();
    assert!(!again.is_new);
    assert_eq!(again.facts.session.id, made.facts.session.id);
    // The session never leaves the folders of its owner.
    let id = made.facts.session.id;
    for root in [hers, folder("elsewhere")] {
        assert!(store.session_change_root(id.clone(), root).await.is_err());
    }
    let same = store.session_change_root(id.clone(), his.clone()).await;
    assert_eq!(same.unwrap().unwrap().root, Some(his.clone()));
    // A new folder of an owner project moves only the sessions of that owner.
    let (moved, was_refused) = store
        .call({
            let (his, to, bobs) = (his.clone(), folder("moved"), bobs.clone());
            move |w| {
                let project = w.db.project_create(&db::NewProject {
                    name: "Same folder".into(),
                    root: Some(his.clone()),
                    ..Default::default()
                })?;
                let own = w.db.session_create(&db::NewSession {
                    root: his,
                    claimed: Some(true),
                    ..Default::default()
                })?;
                let patch = db::ProjectPatch {
                    root: Some(to.clone()),
                    ..Default::default()
                };
                w.db.project_update(&project.id, &patch)?;
                let was_refused = w.db.project_update(&bobs, &patch).is_err();
                Ok(((own, to), was_refused))
            }
        })
        .await
        .unwrap();
    // The session stays in an open project with the same folder.
    let moves = store
        .call({
            let (id, bob, bobs) = (id.clone(), bob.clone(), bobs.clone());
            let (his, other) = (his.clone(), folder("bob-two"));
            move |w| {
                let second = w.db.project_create(&db::NewProject {
                    owner_id: Some(bob),
                    name: "Second".into(),
                    root: Some(other),
                    ..Default::default()
                })?;
                let mut moves = vec![
                    w.db.session_set_project(&id, Some(&bobs)).is_ok(),
                    w.db.session_set_project(&id, None).is_ok(),
                    w.db.session_set_project(&id, Some(&second.id)).is_ok(),
                ];
                let archive = |archived| db::ProjectPatch {
                    archived: Some(archived),
                    ..Default::default()
                };
                w.db.project_update(&bobs, &archive(true))?;
                moves.push(w.db.session_set_project(&id, Some(&bobs)).is_ok());
                moves.push(w.db.session_change_root(&id, &his).is_ok());
                w.db.project_update(&bobs, &archive(false))?;
                Ok(moves)
            }
        })
        .await
        .unwrap();
    // A change to the folder that it has already is no change.
    assert_eq!(moves, [true, false, false, false, true]);
    let own = store.session_scope(moved.0).await.unwrap().unwrap();
    assert_eq!(own.root, Some(moved.1));
    let facts = store.session_scope(id).await.unwrap().unwrap();
    assert_eq!(facts.root, Some(his));
    assert!(was_refused, "the folder of a member project changed");
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn the_host_reads_no_file_in_the_folder_of_a_member() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = home.0.join("project");
    fs::create_dir_all(folder.join(".git")).unwrap();
    fs::write(folder.join(".env"), "API_TOKEN=words-from-the-file\n").unwrap();
    let root = folder.to_string_lossy().into_owned();
    let sessions = store
        .call(move |w| {
            [None, Some(bob)]
                .map(|owner_id| {
                    let id = w.db.session_create(&db::NewSession {
                        root: root.clone(),
                        owner_id,
                        claimed: Some(true),
                        ..Default::default()
                    })?;
                    w.db.turn_create(&db::NewTurn {
                        session_id: id.clone(),
                        user_request: Some("words-from-the-file".into()),
                        ..Default::default()
                    })?;
                    Ok::<_, db::Error>(id)
                })
                .into_iter()
                .collect::<Result<Vec<_>, _>>()
        })
        .await
        .unwrap();
    let mut seen = Vec::new();
    for id in sessions {
        let context = store.session_context(id.clone()).await.unwrap().unwrap();
        let export = store
            .trajectory(id, 1 << 20, "test".into(), String::new())
            .await
            .unwrap()
            .unwrap();
        // The export hides the values that the host finds in `.env`.
        let is_hidden = !export.to_string().contains("words-from-the-file");
        let vc = context.session_vc.map(|vc| vc.kind);
        seen.push((
            vc == Some(vis_contract::context::VersionControlKind::Git),
            is_hidden,
        ));
    }
    drop(store);
    worker.join().unwrap();
    // The session of the gateway owner is the control.
    assert_eq!(seen, [(true, true), (false, false)]);
}

/// A folder of a member holds files that the member writes. A session of the gateway
/// owner there would read them with the rights of the owner.
#[tokio::test]
async fn the_owner_gets_no_project_or_session_in_the_folder_of_a_member() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = |name: &str| {
        let folder = home.0.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let (own, his) = (folder("alice"), folder("people/bob/files"));
    crate::host::runtime::member::reserve(&home.0.join("people")).unwrap();
    let project = |root: &String| vis_gateway_core::store::NewProject {
        name: "Project".into(),
        owner_id: Some("local".into()),
        root: Some(root.clone()),
        color: None,
    };
    let session = |root: &String| NewSession {
        root: Some(root.clone()),
        ..Default::default()
    };
    let mine = store.project_create(project(&own)).await.unwrap();
    let made = store.session_create(session(&own)).await.unwrap();
    let id = made.facts.session.id;
    let patch = vis_gateway_core::store::ProjectPatch {
        root: Some(his.clone()),
        ..Default::default()
    };
    let opened = [
        store.project_create(project(&his)).await.is_ok(),
        store.project_patch(mine.id, patch).await.is_ok(),
        store.session_create(session(&his)).await.is_ok(),
        store.session_change_root(id, his.clone()).await.is_ok(),
    ];
    assert_eq!(opened, [false; 4]);
    // The other ways to get a project or a session refuse the folder too.
    let folder = his.clone();
    let (old, turn) = store
        .call(move |w| {
            let id = w.db.session_create(&db::NewSession {
                root: folder,
                claimed: Some(true),
                ..Default::default()
            })?;
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: id.clone(),
                user_request: Some("Check the receipt".into()),
                ..Default::default()
            })?;
            Ok((id, turn))
        })
        .await
        .unwrap();
    // A stored session of the owner stays in the list without its folder. Nothing opens it:
    // a session that only lost its folder would work in a default one.
    let listed = store.session_list(Default::default()).await.unwrap();
    assert!(listed.iter().any(|facts| facts.session.id == old));
    assert!(listed.iter().all(|facts| facts.root.as_ref() != Some(&his)));
    let import = |root: &String| {
        let steps = json!([{"source": "user", "message": "Check the receipt"}]);
        let agent = json!({"name": "fixture", "model_name": "fixture-model"});
        let file = json!({"schema_version": "ATIF-v1.8", "agent": agent, "steps": steps});
        let options = vis_gateway_core::services::SnapshotImport {
            root: Some(root.clone()),
            ..Default::default()
        };
        store.import(vis_codec::json::to_vec(&file).unwrap(), 1 << 20, options)
    };
    assert!(import(&own).await.is_ok());
    let child = vis_contract::agents::AgentCreate {
        id: "99999999-2222-4333-8444-555555555555".into(),
        state_id: "99999999-2222-4333-8444-555555555556".into(),
        parent: old.clone(),
        turn,
        task: "Check".into(),
        title: "Child".into(),
        role: vis_contract::agents::AgentRole::Research,
        status: vis_contract::agents::AgentStatus::Running,
        model: "m".into(),
        provider: "p".into(),
        inherited_turns: 0,
        key: "k".into(),
        fingerprint: "f".into(),
        checkpoint: "{}".into(),
        created_at: 1,
        after: Vec::new(),
    };
    let opened = [
        store.agent_create(child).await.is_ok(),
        store
            .project_ensure(None, his.clone(), "Project".into())
            .await
            .is_ok(),
        import(&his).await.is_ok(),
        store.session_fork(old.clone(), None).await.is_ok(),
    ];
    assert_eq!(opened, [false; 4]);
    // The same holds for an old project of the owner there.
    let folder = his.clone();
    let project = store
        .call(move |w| {
            w.db.project_create(&db::NewProject {
                name: "Old".into(),
                root: Some(folder),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let projects = store
        .project_list(None, ArchiveFilter::Include)
        .await
        .unwrap();
    assert!(projects.iter().any(|listed| listed.id == project.id));
    assert!(
        projects
            .iter()
            .all(|listed| listed.root.as_ref() != Some(&his))
    );
    let opened = [
        store.project_get(project.id.clone()).await.is_ok(),
        store.project_by_root(None, his.clone()).await.is_ok(),
        store.session_scope(old.clone()).await.is_ok(),
        store.session_get(old.clone()).await.is_ok(),
        store.session_context(old.clone()).await.is_ok(),
        store.block_inputs(old.clone()).await.is_ok(),
    ];
    let listed_id = old;
    assert_eq!(opened, [false; 6]);
    /// Resolves a folder like the host does, but without the disk.
    struct Folders;
    impl vis_gateway_core::services::SessionHost for Folders {
        fn resolve_root(&self, from: Option<String>, path: String) -> ApiFuture<'_, String> {
            Box::pin(async move {
                if path.starts_with('/') || from.is_some() {
                    return Ok(path);
                }
                Err(vis_gateway_core::ApiError::new(
                    409,
                    "root-unavailable",
                    "No folder.",
                ))
            })
        }
    }
    // The owner can still put such a session and its Space away.
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            sessions: Arc::new(Folders),
            ..Default::default()
        },
    );
    let space = store.space_create(None, "Old".into(), None).await.unwrap();
    assert!(
        store
            .space_membership("local".into(), space.id.clone(), listed_id.clone(), true)
            .await
            .unwrap()
            .is_some()
    );
    let session = format!("/v1/sessions/{listed_id}");
    let space = format!("/v1/spaces/{}", space.id);
    // It can change its Space, and a folder still names the sessions of its project.
    let place = format!("{session}{}", space.trim_start_matches("/v1"));
    call(&g, "DELETE", &place, Value::Null, 200, None).await;
    call(&g, "PUT", &place, Value::Null, 200, None).await;
    let (sid, pid) = (listed_id.clone(), project.id);
    let filed = move |w: &mut Worker, pid: Option<&str>| w.db.session_set_project(&sid, pid);
    let file = filed.clone();
    store.call(move |w| file(w, Some(&pid))).await.unwrap();
    let page = format!("/v1/sessions?root={his}");
    let page = call(&g, "GET", &page, Value::Null, 200, None).await;
    assert!(page.to_string().contains(&listed_id));
    let whole = json!({"root": his});
    call(&g, "POST", "/v1/sessions/actions/archive", whole, 200, None).await;
    let row = store.session_record(listed_id.clone()).await.unwrap();
    assert!(row.unwrap().session.archived_at.is_some());
    store.call(move |w| filed(w, None)).await.unwrap();
    let archive = json!({"archived": true});
    let row = call(&g, "PATCH", &session, archive.clone(), 200, None).await;
    assert!(!row.to_string().contains("people/bob"));
    call(&g, "PATCH", &space, archive, 200, None).await;
    // It can move to a free folder. Its old folder gives no start for a relative path.
    let to = |root: &str| json!({"root": root});
    call(&g, "PATCH", &session, to("files"), 409, None).await;
    assert!(
        store
            .session_change_root(listed_id.clone(), his)
            .await
            .is_err()
    );
    let row = call(&g, "PATCH", &session, to(&own), 200, None).await;
    assert!(row.to_string().contains(&own));
    let gone = format!("{space}?sessions=delete");
    call(&g, "DELETE", &gone, Value::Null, 200, None).await;
    let left = store.session_list(Default::default()).await.unwrap();
    assert!(left.iter().all(|facts| facts.session.id != listed_id));
    drop(g);
    drop(store);
    worker.join().unwrap();
}

/// A folder can be reserved after a session was made there. A repeated request must not
/// open that session, and it must not make a second one.
#[tokio::test(flavor = "current_thread")]
async fn a_repeated_request_opens_no_folder_that_became_a_members() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = |name: &str| {
        let folder = home.0.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let (first, moved, free) = (folder("first"), folder("moved"), folder("free"));
    let left = folder("left");
    let session = |root: &String, key: &str| NewSession {
        root: Some(root.clone()),
        idempotency_key: Some(key.into()),
        ..Default::default()
    };
    store
        .session_create(session(&first, "stays"))
        .await
        .unwrap();
    let made = store.session_create(session(&free, "moves")).await.unwrap();
    let id = made.facts.session.id;
    store.session_change_root(id, moved.clone()).await.unwrap();
    let made = store
        .session_create(session(&left, "leaves"))
        .await
        .unwrap();
    let old_project = made.facts.session.project_id.unwrap();
    let id = made.facts.session.id;
    let left_id = id.clone();
    store.session_change_root(id, free.clone()).await.unwrap();
    for root in [&first, &moved, &left] {
        crate::host::runtime::member::reserve(std::path::Path::new(root)).unwrap();
    }
    for key in ["stays", "moves"] {
        let again = store.session_create(session(&free, key)).await;
        assert!(again.is_err(), "{key}");
        let known = store.session_create_replay(None, key.into()).await;
        assert!(known.is_err(), "{key}");
    }
    // A session that left such a folder answers with the place that it has now.
    let project = store
        .project_ensure(None, free.clone(), "Free".into())
        .await
        .unwrap();
    let (sid, pid) = (left_id, project.id.clone());
    store
        .call(move |w| w.db.session_set_project(&sid, Some(&pid)))
        .await
        .unwrap();
    let again = store
        .session_create(session(&free, "leaves"))
        .await
        .unwrap();
    assert_eq!(again.facts.root.as_ref(), Some(&free));
    assert_eq!(again.facts.session.project_id, Some(project.id));
    // The same through the API, where the request still names the old project.
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let body = json!({"project_id": old_project, "idempotency_key": "leaves"});
    let reply = g.handle(request("POST", "/v1/sessions", body)).await;
    assert!((200..300).contains(&reply.status), "{}", reply.status);
    let listed = store.session_list(Default::default()).await.unwrap();
    assert_eq!(listed.len(), 3);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

/// Private navigation does not grant rights to the other owner's data or agents.
#[tokio::test]
async fn member_private_spaces_are_owner_scoped_and_detach_only() {
    let home = Shadow::new();
    let path = home.0.join("main");
    let db = SqliteStore::open(&path).unwrap();
    let bob = provision(&db, "bob").unwrap();
    let alice_space = db.space_create(None, "Alice space", None).unwrap();
    let session = |owner_id| {
        db.session_create(&db::NewSession {
            root: home.0.to_string_lossy().into_owned(),
            owner_id,
            claimed: Some(true),
            ..Default::default()
        })
        .unwrap()
    };
    let alice = session(None);
    let own = session(Some(bob.clone()));
    drop(db);
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            ..Default::default()
        },
    );
    let ask = async |method, path: &str, body, is_member, expected| {
        let req = request(method, path, body);
        let req = if is_member {
            req.with_member(&bob)
        } else {
            req
        };
        let reply = g.handle(req).await;
        let Body::Bytes(bytes) = reply.body else {
            panic!("expected JSON")
        };
        let text = String::from_utf8(bytes).unwrap();
        assert_eq!(reply.status, expected, "{method} {path}: {text}");
        text
    };
    const SPACES: &str = "/v1/spaces";
    let made = ask("POST", SPACES, json!({"name": "Private"}), true, 201).await;
    let made: Space = serde_json::from_str(&made).unwrap();
    assert_eq!(made.owner_id, bob);
    let gid = &made.id;
    let foreign = &alice_space.id;
    let space = |id| format!("{SPACES}/{id}");
    let member = |sid, id| format!("/v1/sessions/{sid}/spaces/{id}");
    let page = ask("GET", SPACES, Value::Null, true, 200).await;
    assert!(page.contains(gid) && !page.contains(foreign));
    let page = ask("GET", "/v1/spaces?owner=local", Value::Null, true, 200).await;
    assert!(!page.contains(gid) && !page.contains(foreign));
    let page = ask("GET", SPACES, Value::Null, false, 200).await;
    assert!(page.contains(foreign) && !page.contains(gid));
    ask(
        "POST",
        SPACES,
        json!({"name": "Impersonation", "owner_id": "local"}),
        true,
        400,
    )
    .await;
    for (other, is_member) in [(foreign, true), (gid, false)] {
        ask(
            "PATCH",
            &space(other),
            json!({"name": "Guessed"}),
            is_member,
            404,
        )
        .await;
        ask("DELETE", &space(other), Value::Null, is_member, 404).await;
    }
    let missing = &"00000000-0000-4000-8000-000000000000".to_owned();
    for (actor, id, sid) in [
        (&bob, foreign, &own),
        (&bob, gid, &alice),
        (&bob, missing, &own),
    ] {
        assert_eq!(
            store
                .space_membership(actor.clone(), id.clone(), sid.clone(), true)
                .await
                .unwrap(),
            None
        );
        assert_eq!(
            store
                .space_membership(actor.clone(), id.clone(), sid.clone(), false)
                .await
                .unwrap(),
            None
        );
    }
    assert!(
        store
            .space_delete(bob.clone(), gid.clone(), true)
            .await
            .unwrap()
            .is_none()
    );
    #[derive(serde::Deserialize)]
    struct Membership {
        space_ids: Vec<String>,
    }
    for method in ["PUT", "DELETE"] {
        for (sid, id, is_member) in [
            (&own, foreign, true),
            (&alice, gid, true),
            (&own, missing, true),
            (missing, gid, true),
            (&alice, gid, false),
            (&own, foreign, false),
        ] {
            ask(method, &member(sid, id), Value::Null, is_member, 404).await;
        }
        for _ in 0..2 {
            let response = ask(method, &member(&own, gid), Value::Null, true, 200).await;
            let response: Membership = serde_json::from_str(&response).unwrap();
            assert_eq!(response.space_ids.contains(gid), method == "PUT");
        }
        let row = store.session_record(own.clone()).await.unwrap().unwrap();
        assert_eq!(row.session.space_ids.contains(gid), method == "PUT");
    }
    ask("PUT", &member(&own, gid), Value::Null, true, 200).await;
    ask(
        "PATCH",
        &space(gid),
        json!({"name": "Renamed", "archived": true}),
        true,
        200,
    )
    .await;
    let page = ask("GET", "/v1/spaces?archived=only", Value::Null, true, 200).await;
    assert!(page.contains("Renamed") && page.contains(gid));
    ask(
        "GET",
        &format!("/v1/sessions/{own}/council/entries?space_id={gid}"),
        Value::Null,
        true,
        403,
    )
    .await;
    ask(
        "DELETE",
        &format!("{}?sessions=delete", space(gid)),
        Value::Null,
        true,
        400,
    )
    .await;
    let row = store.session_record(own.clone()).await.unwrap().unwrap();
    assert_eq!(row.session.space_ids.as_slice(), std::slice::from_ref(gid));
    ask("DELETE", &space(gid), Value::Null, true, 200).await;
    for method in ["PUT", "DELETE"] {
        ask(method, &member(&own, gid), Value::Null, true, 404).await;
    }
    ask("DELETE", &space(gid), Value::Null, true, 404).await;
    ask("PATCH", &space(gid), json!({"name": "Gone"}), true, 404).await;
    let row = store.session_record(own).await.unwrap().unwrap();
    assert!(row.session.space_ids.is_empty());
    assert!(store.session_record(alice).await.unwrap().is_some());
    drop((g, store));
    worker.join().unwrap();
}

/// The first routes that are open for a member. No parameter reaches another owner.
#[tokio::test]
async fn a_member_reads_only_own_projects_and_sessions() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = |name: &str| {
        let folder = home.0.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let roots = [folder("hers"), folder("his")];
    let [hers, his] = roots.clone();
    let ([alices, alice], [bobs, bobs_session], space, private_space) = store
        .call({
            let bob = bob.clone();
            move |w| {
                let add = |owner: &str, name: &str, root: String| {
                    let project = w.db.project_create(&db::NewProject {
                        owner_id: Some(owner.into()),
                        name: format!("{name} project"),
                        root: Some(root.clone()),
                        ..Default::default()
                    })?;
                    let id = w.db.session_create(&db::NewSession {
                        root,
                        owner_id: Some(owner.into()),
                        title: Some(format!("{name} session")),
                        claimed: Some(true),
                        ..Default::default()
                    })?;
                    w.db.session_set_project(&id, Some(&project.id))?;
                    // The owner of the gateway can pin an own account anywhere.
                    w.db.session_set_model_pref(
                        &id,
                        Some("provider"),
                        Some("model"),
                        Some("a11ce000-0000-4000-8000-000000000001"),
                    )?;
                    Ok::<_, db::Error>([project.id, id])
                };
                let (alices, bobs) = (add("local", "Alice", hers)?, add(&bob, "Bob", his)?);
                let space = w.db.space_create(None, "Alice space", None)?;
                w.db.space_add_session(&space.id, &alices[1])?;
                let private = w.db.space_create(Some(&bob), "Bob space", None)?;
                Ok((alices, bobs, space.id, private.id))
            }
        })
        .await
        .unwrap();
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let ask = async |method: &str, path: &str, is_member: bool| {
        let mut request = request(method, path, Value::Null);
        if is_member {
            request = request.with_member(&bob);
        }
        let reply = g.handle(request).await;
        let vis_gateway_core::Body::Bytes(body) = reply.body else {
            return (reply.status, String::new());
        };
        (
            reply.status,
            String::from_utf8(body).unwrap().replace("\\/", "/"),
        )
    };
    for is_member in [true, false] {
        let (status, page) = ask("GET", "/v1/sessions?spaces=aside", is_member).await;
        assert_eq!(status, 200);
        assert_eq!(page.contains("Bob space"), is_member);
        assert_eq!(page.contains("Alice space"), !is_member);
    }
    let account = "a11ce000-0000-4000-8000-000000000001".to_owned();
    let hers = [&alices, &alice, &space, &roots[0], &account].map(String::as_str);
    let mut leaks = Vec::new();
    let mut check = |who: &str, path: &str, text: &str, foreign: &[&str]| {
        for secret in foreign {
            // An id that the caller sent can come back, for example in `root`.
            if text.contains(secret) && !path.contains(secret) {
                leaks.push(format!("{who} {path}: {secret}"));
            }
        }
    };
    let sessions = "/v1/sessions?include_empty=true&archived=include";
    let root = &roots[0];
    for path in [
        "/v1/projects".to_owned(),
        "/v1/projects?owner=local&archived=include&include=spaces".to_owned(),
        "/v1/sessions".to_owned(),
        sessions.to_owned(),
        format!("{sessions}&spaces=aside"),
        format!("{sessions}&spaces=aside&space_limit=5&shelf_limit=0"),
        format!("{sessions}&ids={alice}"),
        format!("{sessions}&id_prefix={}", &alice[..4]),
        format!("{sessions}&project_id={alices}"),
        format!("{sessions}&space_id={space}"),
        format!("{sessions}&root={root}"),
        format!("{sessions}&owner=local"),
        format!("{sessions}&dirty={alice}"),
    ] {
        let (status, text) = ask("GET", &path, true).await;
        assert_eq!(status, 200, "{path} {text}");
        check("member", &path, &text, &hers);
        check("member", "", &text, &["Alice"]);
        if !path.contains(&alice[..4]) && !path.contains(&alices) && !path.contains(&space) {
            let is_all = path.contains("projects") || !path.contains("root=");
            let own = if path.contains("projects") {
                &bobs
            } else {
                &bobs_session
            };
            assert!(!is_all || text.contains(own.as_str()), "{path} {text}");
        }
    }
    let pair = (private_space.clone(), bobs_session.clone());
    store
        .call(move |w| w.db.space_add_session(&pair.0, &pair.1))
        .await
        .unwrap();
    for is_member in [true, false] {
        let (_, detail) = ask("GET", &format!("/v1/sessions/{bobs_session}"), is_member).await;
        assert_eq!(detail.contains(&private_space), is_member);
    }
    // One session: the own one opens, another one looks like a missing one.
    let missing = "00000000-0000-4000-8000-000000000000";
    let open = |id: &str| format!("/v1/sessions/{id}");
    let (status, text) = ask("GET", &open(&bobs_session), true).await;
    assert_eq!(
        (status, text.contains("Bob session")),
        (200, true),
        "{text}"
    );
    assert!(!text.contains(&account), "{text}");
    let absent = ask("GET", &open(missing), true).await;
    let foreign = ask("GET", &open(&alice), true).await;
    assert_eq!(absent.0, 404);
    assert_eq!((foreign.0, foreign.1.replace(&alice, missing)), absent);
    let upper = ask("GET", &open(&alice.to_uppercase()), true).await;
    assert_eq!(upper.0, 404);
    // A member opens the history and the queue together with the place in the stream.
    let sections = "include=queued,transcript";
    let (status, text) = ask("GET", &format!("{}?{sections}", open(&bobs_session)), true).await;
    assert_eq!(status, 200, "{text}");
    for part in ["\"queued_turns\":", "\"transcript\":", "\"epoch\":"] {
        assert!(text.contains(part), "{part} {text}");
    }
    check("member", "", &text, &hers);
    assert_eq!(
        ask("GET", &format!("{}?{sections}", open(&alice)), true)
            .await
            .0,
        404
    );
    // The steps of a turn open only through the own session that holds the turn.
    let both = [bobs_session.clone(), alice.clone()];
    let turns = store
        .call(move |w| {
            both.into_iter()
                .map(|session_id| {
                    let turn = w.db.turn_create(&db::NewTurn {
                        session_id,
                        user_request: Some("Stored question".into()),
                        ..Default::default()
                    })?;
                    let step = packed(&shown(&turn, 1, &json!({})))?;
                    assert!(w.db.step_put(&turn, None, &step)?);
                    Ok::<_, db::Error>(turn)
                })
                .collect::<Result<Vec<_>, _>>()
        })
        .await
        .unwrap();
    let mut seen = Vec::new();
    for (session, turn) in [
        (&bobs_session, &turns[0]),
        (&bobs_session, &turns[1]),
        (&alice, &turns[1]),
        (&alice, &turns[0]),
    ] {
        let path = format!("{}/turns/{turn}/steps", open(session));
        let (status, text) = ask("GET", &path, true).await;
        seen.push((status, text.contains("\"position\":1")));
    }
    let closed = (404, false);
    assert_eq!(seen, [(200, true), closed, closed, closed]);
    let (_, text) = ask("GET", &format!("{}?{sections}", open(&bobs_session)), true).await;
    assert!(text.contains("Stored question"), "{text}");
    // Every other section stays closed.
    for section in [
        "resume",
        "model",
        "slashes",
        "keybindings",
        "live_views",
        "input_views",
        "queued,transcript,model",
    ] {
        let path = format!("{}?include={section}", open(&bobs_session));
        assert_eq!(ask("GET", &path, true).await.0, 403, "{section}");
    }
    for (method, path) in [
        ("POST", "/v1/projects".to_owned()),
        ("GET", "/v1/projects/overview".to_owned()),
        ("PATCH", open(&bobs_session)),
        ("DELETE", open(&bobs_session)),
    ] {
        assert_eq!(ask(method, &path, true).await.0, 403, "{method} {path}");
    }

    // The lists of the gateway owner hold no work of a member.
    let his = [&bobs, &bobs_session, &roots[1]].map(String::as_str);
    for path in [
        "/v1/projects",
        sessions,
        "/v1/projects/overview",
        "/v1/sessions/actions/search?q=session",
        "/v1/sessions/actions/search?q=",
    ] {
        let (status, text) = ask("GET", path, false).await;
        assert_eq!(status, 200, "{path} {text}");
        check("owner", path, &text, &his);
        check("owner", "", &text, &["Bob"]);
    }
    assert_eq!(leaks, Vec::<String>::new());

    for (path, member, id, root, visible) in [
        ("/v1/projects".to_owned(), false, &alices, &roots[0], true),
        (
            "/v1/projects?owner=local".to_owned(),
            false,
            &alices,
            &roots[0],
            true,
        ),
        ("/v1/projects".to_owned(), true, &bobs, &roots[1], true),
        (
            "/v1/projects?owner=local".to_owned(),
            true,
            &bobs,
            &roots[1],
            true,
        ),
        (
            format!("/v1/projects?owner={bob}"),
            false,
            &bobs,
            &roots[1],
            false,
        ),
    ] {
        let (status, text) = ask("GET", &path, member).await;
        assert_eq!(status, 200, "{path} {text}");
        assert!(text.contains(id), "{path} {text}");
        assert_eq!(text.contains(root), visible, "{path} {text}");
    }
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn a_member_creates_a_session_only_in_an_own_project() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let folder = |name: &str| {
        let folder = home.0.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let (hers, his, second) = (folder("hers"), folder("his"), folder("second"));
    let add = async |owner: &str, root: &str| {
        let new = db::NewProject {
            owner_id: Some(owner.into()),
            name: "Project".into(),
            root: Some(root.into()),
            ..Default::default()
        };
        let made = store.call(move |w| w.db.project_create(&new)).await;
        made.unwrap().id
    };
    let (alices, bobs) = (add("local", &hers).await, add(&bob, &his).await);
    /// A host whose configuration is wrong for the title "broken".
    struct Broken;
    impl vis_gateway_core::services::SessionHost for Broken {
        fn prepare(&self, input: NewSession) -> ApiFuture<'_, NewSession> {
            Box::pin(async move {
                if input.title.as_deref() != Some("broken") {
                    return Ok(input);
                }
                let secret = "/Users/alice/.vis/config.yml";
                Err(
                    vis_gateway_core::ApiError::new(400, "invalid-config", "Bad file")
                        .public(secret)
                        .detail(|error| error.path = Some(secret.into())),
                )
            })
        }
    }
    let shared: Arc<dyn vis_gateway_core::store::Store> = Arc::new(store.clone());
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: shared,
            routing: Arc::new(TestRouting),
            sessions: Arc::new(Broken),
            ..Default::default()
        },
    );
    let ask = async |path: &str, body: Value, is_member: bool| {
        let mut request = request("POST", path, body);
        if is_member {
            request = request.with_member(&bob);
        }
        let reply = g.handle(request).await;
        let vis_gateway_core::Body::Bytes(body) = reply.body else {
            panic!("no body");
        };
        let body: Value = serde_json::from_slice(&body).unwrap();
        (reply.status, body)
    };
    let sessions = "/v1/sessions";
    // The sessions of both people, also the empty ones.
    let count = async || {
        let mut rows = 0;
        for is_member in [false, true] {
            let mut request = request("GET", "/v1/sessions?include_empty=true", Value::Null);
            if is_member {
                request = request.with_member(&bob);
            }
            let vis_gateway_core::Body::Bytes(body) = g.handle(request).await.body else {
                panic!("no body");
            };
            let body: Value = serde_json::from_slice(&body).unwrap();
            rows += body["sessions"].as_array().unwrap().len();
        }
        rows
    };

    // Every choice that reaches the machine or an account of the owner is closed.
    let missing = "00000000-0000-4000-8000-000000000000";
    for (field, value) in [
        ("root", json!(hers)),
        ("root", json!(his)),
        ("sources", json!(["global"])),
        ("extensions", json!(["any"])),
        ("client_extensions", json!({})),
        ("runtime_id", json!("rt-test")),
        ("space_ids", json!([missing])),
        ("channel", json!("telegram")),
    ] {
        let body = json!({"project_id": bobs, field: value});
        let (status, body) = ask(sessions, body, true).await;
        assert_eq!(
            (status, &body["error"]["type"]),
            (403, &json!("member/closed")),
            "{field}"
        );
    }
    let pinned = json!({"provider": "offline", "model": "any", "account": "alices"});
    assert_eq!(ask(sessions, pinned, true).await.0, 403);
    assert_eq!(
        ask("/v1/sessions?include=model", json!({}), true).await.0,
        403
    );
    let long = json!({"title": "x".repeat(201)});
    assert_eq!(ask(sessions, long, true).await.0, 400);
    // The project of another person looks like a missing one.
    let foreign = ask(sessions, json!({"project_id": alices}), true).await;
    let absent = ask(sessions, json!({"project_id": missing}), true).await;
    assert_eq!(foreign.0, 404);
    assert_eq!(
        foreign.1.to_string().replace(&alices, missing),
        absent.1.to_string()
    );
    assert_eq!(count().await, 0);

    // An error in the settings of the owner tells only the owner about them.
    let broken = |project: &str| json!({"title": "broken", "project_id": project});
    let (status, text) = ask(sessions, broken(&bobs), true).await;
    assert_eq!(
        (status, text.to_string().contains("alice")),
        (503, false),
        "{text}"
    );
    let (status, text) = ask(sessions, broken(&alices), false).await;
    assert_eq!(
        (status, text.to_string().contains("alice")),
        (400, true),
        "{text}"
    );
    assert_eq!(count().await, 0);

    // The same key of the owner and of the member makes two sessions.
    let keyed = |project: Option<&String>| json!({"title": "Mine", "channel": "web", "idempotency_key": "same", "project_id": project});
    let (status, alice) = ask(sessions, keyed(Some(&alices)), false).await;
    assert_eq!(status, 201, "{alice}");
    let (status, made) = ask(sessions, keyed(None), true).await;
    assert_eq!((status, &made["project_id"]), (201, &json!(bobs)), "{made}");
    assert_ne!(made["id"], alice["id"]);
    let (_, again) = ask(sessions, keyed(None), true).await;
    assert_eq!(again["id"], made["id"]);
    let facts = store
        .session_scope(made["id"].as_str().unwrap().into())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(facts.owner_id.as_ref(), Some(&bob));
    assert_eq!(facts.root.as_ref(), Some(&his));

    // With two own projects the member names one.
    add(&bob, &second).await;
    assert_eq!(ask(sessions, json!({}), true).await.0, 400);
    assert_eq!(
        ask(sessions, json!({"project_id": bobs}), true).await.0,
        201
    );
    assert_eq!(count().await, 3);
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn a_member_reaches_a_limit_of_sessions_and_the_owner_does_not() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let root = home.0.join("bob");
    std::fs::create_dir(&root).unwrap();
    let root = root.to_string_lossy().into_owned();
    let fill = |w: &mut Worker, owner: &str, root: &str, count: usize| {
        for _ in 0..count {
            w.db.session_create(&db::NewSession {
                root: root.into(),
                owner_id: Some(owner.into()),
                claimed: Some(true),
                ..Default::default()
            })?;
        }
        Ok::<_, db::Error>(())
    };
    let work = {
        let (bob, root) = (bob.clone(), root.clone());
        let hers = home.0.to_string_lossy().into_owned();
        move |w: &mut Worker| {
            w.db.project_create(&db::NewProject {
                owner_id: Some(bob.clone()),
                name: "Personal".into(),
                root: Some(root.clone()),
                ..Default::default()
            })?;
            fill(w, "local", &hers, 1000)?;
            fill(w, &bob, &root, 999)
        }
    };
    store.call(work).await.unwrap();
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let ask = async |key: &str, is_member: bool| {
        let mut request = request("POST", "/v1/sessions", json!({"idempotency_key": key}));
        if is_member {
            request = request.with_member(&bob);
        }
        g.handle(request).await.status
    };
    // One place is left. Requests at the same moment take it once, and a repeated
    // request never hears of the limit that its own session reached.
    let made = tokio::join!(
        ask("last", true),
        ask("last", true),
        ask("other", true),
        ask("third", true)
    );
    let key = match made {
        (201, 201, 409, 409) => "last",
        (409, 409, 201, 409) => "other",
        (409, 409, 409, 201) => "third",
        other => panic!("{other:?}"),
    };
    assert_eq!(ask("over", true).await, 409);
    assert_eq!(ask(key, true).await, 201);
    assert_eq!(ask("over", false).await, 201);
    drop((g, store));
    worker.join().unwrap();
}

/// The host reads the owner of a session before the store deletes it.
#[tokio::test]
async fn a_host_hears_of_a_deletion_while_the_session_is_still_there() {
    struct Order {
        hub: vis_events::Hub,
        store: NativeStore,
        heard: Arc<vis_codec::lock::Lock<Vec<(&'static str, bool)>>>,
    }
    impl Order {
        async fn note(&self, what: &'static str, sessions: &[String]) {
            for sid in sessions {
                let is_there = self
                    .store
                    .session_record(sid.clone())
                    .await
                    .unwrap()
                    .is_some();
                self.heard.lock().push((what, is_there));
            }
        }
    }
    impl Events for Order {
        fn hub(&self) -> &vis_events::Hub {
            &self.hub
        }
        fn deleting<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
            Box::pin(self.note("deleting", sessions))
        }
        fn deleted<'a>(&'a self, sessions: &'a [String]) -> BoxFuture<'a, ()> {
            Box::pin(self.note("deleted", sessions))
        }
    }
    let home = Shadow::new();
    let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let heard = Arc::<vis_codec::lock::Lock<Vec<_>>>::default();
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            events: Arc::new(Order {
                hub: vis_events::Hub::default(),
                store: store.clone(),
                heard: heard.clone(),
            }),
            ..Default::default()
        },
    );
    let root = home.0.to_string_lossy().into_owned();
    let work = move |w: &mut Worker| {
        let new = db::NewSession {
            root,
            claimed: Some(true),
            ..Default::default()
        };
        let (alone, inside) = (w.db.session_create(&new)?, w.db.session_create(&new)?);
        let space = w.db.space_create(None, "Space", None)?;
        w.db.space_add_session(&space.id, &inside)?;
        Ok([
            format!("/v1/sessions/{alone}"),
            format!("/v1/spaces/{}?sessions=delete", space.id),
        ])
    };
    for path in store.call(work).await.unwrap() {
        let status = g.handle(request("DELETE", &path, Value::Null)).await.status;
        assert!(status < 300, "{status} {path}");
        let heard = std::mem::take(&mut *heard.lock());
        assert_eq!(heard, [("deleting", true), ("deleted", false)], "{path}");
    }
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn the_scope_of_a_member_is_open_only_in_an_open_own_project() {
    let home = Shadow::new();
    let area = home.0.join("people");
    let folder = |name: &str| {
        let folder = area.join(name);
        std::fs::create_dir_all(&folder).unwrap();
        folder.to_string_lossy().into_owned()
    };
    let (his, old) = (folder("bob"), folder("bob-old"));
    crate::host::runtime::member::reserve(&area).unwrap();
    let path = home.0.join("vis.mdb");
    let bob = provision(&SqliteStore::open(&path).unwrap(), "bob").unwrap();
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let [open, closed, loose, intruder] = store
        .call(move |w| {
            let session = |owner: Option<&String>, root: &str| {
                w.db.session_create(&db::NewSession {
                    root: root.into(),
                    owner_id: owner.cloned(),
                    claimed: Some(true),
                    ..Default::default()
                })
            };
            let filed = |root: &str| {
                let project = w.db.project_create(&db::NewProject {
                    owner_id: Some(bob.clone()),
                    name: "Personal".into(),
                    root: Some(root.into()),
                    ..Default::default()
                })?;
                let id = session(Some(&bob), root)?;
                w.db.session_set_project(&id, Some(&project.id))?;
                Ok::<_, db::Error>((id, project.id))
            };
            let (open, _) = filed(&his)?;
            let (closed, archived) = filed(&old)?;
            let archive = db::ProjectPatch {
                archived: Some(true),
                ..Default::default()
            };
            w.db.project_update(&archived, &archive)?;
            Ok([
                open,
                closed,
                session(Some(&bob), &his)?,
                session(None, &his)?,
            ])
        })
        .await
        .unwrap();
    for _ in 0..2 {
        for (id, is_open) in [(&open, true), (&closed, false), (&loose, false)] {
            let scope = super::session_scope::scope_of(&store, id).await.unwrap();
            assert!(scope.is_member());
            assert_eq!(scope.project_epoch != u64::MAX, is_open);
        }
        // The gateway owner has no session in the folder of a member.
        assert!(store.session_scope(intruder.clone()).await.is_err());
        assert!(store.session_get(intruder.clone()).await.is_err());
    }
    drop(store);
    worker.join().unwrap();
}
