//! The scope of a session is one small row. It says the same as the facts of the session.

use super::*;
use vis_gateway_core::store::SessionScope;

/// The scope of a session, after a comparison with its facts.
pub(super) async fn scope_of(store: &NativeStore, id: &str) -> Option<SessionScope> {
    let scope = store.session_scope(id.into()).await.unwrap();
    let facts = store.session_get(id.into()).await.unwrap();
    assert_eq!(scope, facts.map(SessionScope::from));
    scope
}

fn add_session(store: &dyn db::Store, title: &str) -> db::Result<String> {
    store.session_create(&db::NewSession {
        root: "/work".into(),
        title: Some(title.into()),
        claimed: Some(title != "unclaimed"),
        ..Default::default()
    })
}

fn add_project(store: &dyn db::Store, name: &str, session: &str) -> db::Result<String> {
    let project = store.project_create(&db::NewProject {
        name: name.into(),
        root: Some(format!("/{name}")),
        ..Default::default()
    })?;
    store.session_set_project(session, Some(&project.id))?;
    Ok(project.id)
}

/// One session of the gateway owner of each kind. The last one is deleted.
fn fill(store: &dyn db::Store) -> db::Result<Vec<(&'static str, String)>> {
    let titles = [
        "loose",
        "unclaimed",
        "picked",
        "archived",
        "moved",
        "filed",
        "closed",
        "deleted",
    ];
    let mut made = Vec::new();
    for title in titles {
        let id = add_session(store, title)?;
        match title {
            "picked" => {
                store.session_set_model_pref(&id, Some("anthropic"), Some("claude"), None)?;
            }
            "archived" => drop(store.session_set_archived(&id, true)?),
            "moved" => store.session_change_root(&id, "/elsewhere")?,
            "filed" => drop(add_project(store, "open", &id)?),
            "closed" => {
                let archive = db::ProjectPatch {
                    archived: Some(true),
                    ..Default::default()
                };
                store.project_update(&add_project(store, "old", &id)?, &archive)?;
            }
            "deleted" => drop(store.session_delete_tree(&id)?),
            _ => {}
        }
        made.push((title, id));
    }
    Ok(made)
}

#[tokio::test]
async fn a_scope_says_where_a_session_works_and_whose_it_is() {
    let home = Shadow::new();
    let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let made = store.call(|w| fill(&*w.db)).await.unwrap();
    // The store thread reads a session that it does not know. The second read is direct.
    for _ in 0..2 {
        for (title, id) in &made {
            let Some(scope) = scope_of(&store, id).await else {
                assert_eq!(*title, "deleted");
                continue;
            };
            let root = match *title {
                "moved" => "/elsewhere",
                _ => "/work",
            };
            assert_eq!(
                (scope.title.as_deref(), scope.root.as_deref()),
                (Some(*title), Some(root))
            );
            assert_eq!(scope.provider.is_some(), *title == "picked", "{title}");
            assert_eq!(scope.is_archived, *title == "archived", "{title}");
            let is_filed = ["filed", "closed"].contains(title);
            assert_eq!(scope.project_id.is_some(), is_filed, "{title}");
            let is_closed = scope.project_epoch == u64::MAX;
            assert_eq!(is_closed, *title == "closed", "{title}");
            assert!(!scope.is_member());
        }
    }
    assert_eq!(scope_of(&store, "unknown").await, None);
    drop(store);
    worker.join().unwrap();
}

/// A change during the read must close the answer. The generation is therefore older than the row.
#[tokio::test]
async fn a_scope_has_the_generation_from_before_its_read() {
    use crate::host::project_work::{Fence, accepts};
    let home = Shadow::new();
    let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let id = store.call(|w| add_session(&*w.db, "loose")).await.unwrap();
    let scope = store.session_scope(id.clone());
    let facts = store.session_get(id.clone());
    drop(Fence::close(vec![id.clone()]).unwrap());
    let old = [
        scope.await.unwrap().unwrap().project_epoch,
        facts.await.unwrap().unwrap().project_epoch,
    ];
    assert!(!old.iter().any(|epoch| accepts(&id, *epoch)), "{old:?}");
    let new = scope_of(&store, &id).await.unwrap().project_epoch;
    assert!(accepts(&id, new));
    drop(store);
    worker.join().unwrap();
}

/// Each check before a tool, a secret or a setting reads the scope, so it must stay one small row.
/// The folder check of a gateway with members has a cost of its own.
#[cfg(not(feature = "identity-bootstrap"))]
#[test]
fn the_scope_of_a_known_session_needs_few_heap_requests() {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap();
    let home = Shadow::new();
    let path = home.0.join("vis.mdb").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    runtime.block_on(opened).unwrap().unwrap();
    let id = runtime
        .block_on(store.call(|w| {
            let id = add_session(&*w.db, "filed")?;
            add_project(&*w.db, "open", &id)?;
            Ok(id)
        }))
        .unwrap();
    let read = |id| runtime.block_on(store.session_scope(id));
    for _ in 0..8 {
        read(id.clone()).unwrap();
    }
    let (scope, used) = vis_testkit::heap::used(|| read(id));
    assert_eq!(scope.unwrap().unwrap().root.as_deref(), Some("/work"));
    assert!(used.requests <= 10, "{used:?}");
    drop(store);
    worker.join().unwrap();
}
