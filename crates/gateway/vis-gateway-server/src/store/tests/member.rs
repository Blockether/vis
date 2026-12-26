//! A session of one owner stays closed to the sessions of another owner.

use super::*;
use vis_gateway_core::history::{Query, read, read_text};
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
        let facts = store.session_scope(sid).await.unwrap().unwrap();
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
    // The jail of a member does not depend on a configuration.
    assert!(store.secret_jail(bobs.clone()).await.unwrap());
    assert!(!store.secret_jail(alice.clone()).await.unwrap());
    drop((g, store));
    worker.join().unwrap();
}
