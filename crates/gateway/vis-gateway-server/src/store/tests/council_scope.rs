//! Council publish keeps secrets out of storage and keeps `ping="all"` to its audience.

use super::*;
use vis_gateway_core::agents::NewAgent;
use vis_gateway_core::council::{Host, Member};

#[derive(Default)]
struct Active(std::cell::RefCell<Vec<Member>>);
impl Host for Active {}
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.borrow().clone()
    }
}

fn child(id: &str, parent: &str, status: &str) -> NewAgent {
    NewAgent {
        id: id.into(),
        state_id: format!("{id}-state"),
        parent: parent.into(),
        turn: "turn".into(),
        task: "Read.".into(),
        session_title: "Child".into(),
        title: None,
        role: "research".into(),
        status: status.into(),
        model: "local-test".into(),
        provider: "offline".into(),
        budget: 2,
        inherited_turns: 0,
        files: None,
        key: id.into(),
        fingerprint: "fixture".into(),
        checkpoint: Value::Null,
        created_at: 1,
        after: None,
    }
}

fn gateway(store: &Rc<NativeStore>, host: &Rc<Active>) -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Rc::new(ManualClock::new(1_750_000_000_000)),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            council: host.clone(),
            turns: host.clone(),
            routing: Rc::new(TestRouting),
            ..Default::default()
        },
    )
}

fn join(host: &Active, id: &str) {
    host.0.borrow_mut().push(Member {
        session_id: id.into(),
        activation_id: format!("act-{id}"),
        state: "running",
    });
}

async fn publish(g: &Gateway, sid: &str, body: Value, status: u16) -> Value {
    let mut body = body;
    body["activation_id"] = format!("act-{sid}").into();
    let path = format!("/v1/sessions/{sid}/council/entries");
    let schema = (status == 200).then_some("council_entry");
    call(g, "POST", &path, body, status, schema).await
}

#[tokio::test]
async fn a_published_vault_secret_is_masked_before_it_is_stored() {
    const VALUE: &str = "zq9-council-value-4471";
    let home = Shadow::new();
    let root = home.0.join("project");
    std::fs::create_dir(&root).unwrap();
    std::fs::write(
        root.join("vis.yml"),
        "jail:\n  enabled: true\nenvironment:\n  API_TOKEN:\n    dotenv: API_TOKEN\n",
    )
    .unwrap();
    std::fs::write(root.join(".env"), format!("API_TOKEN={VALUE}\n")).unwrap();
    let project = root.to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut ids = Vec::new();
    for _ in 0..2 {
        let project = project.clone();
        let id = store
            .call(move |w| {
                w.db.session_create(&db::NewSession {
                    root: project,
                    ..Default::default()
                })
            })
            .await
            .unwrap();
        ids.push(id);
    }
    let host = Rc::new(Active::default());
    for id in &ids {
        join(&host, id);
    }
    let store = Rc::new(store);
    let g = gateway(&store, &host);
    // Reading the list loads the vis.yml secret into the author's vault.
    let listed = format!("/v1/sessions/{}/secrets", ids[0]);
    call(&g, "GET", &listed, Value::Null, 200, Some("secret_list")).await;
    let entry = publish(
        &g,
        &ids[0],
        json!({"title":format!("Key {VALUE}"),"content":format!("Use {VALUE} now"),"ping":[ids[1]]}),
        200,
    )
    .await;
    assert_eq!(entry["content"], "Use [secret:API_TOKEN] now", "{entry}");
    assert_eq!(entry["title"], "Key [secret:API_TOKEN]", "{entry}");
    let id = entry["entry_id"].as_i64().unwrap();
    let stored = store.council_get(id).await.unwrap().unwrap();
    assert!(!stored.to_string().contains(VALUE), "{stored}");
    let group = entry["group_id"].as_str().unwrap().to_owned();
    let shown = store.council_input(ids[1].clone(), group).await.unwrap();
    assert_eq!(shown.len(), 1);
    assert_eq!(shown[0].content, "Use [secret:API_TOKEN] now");
    assert!(!format!("{shown:?}").contains(VALUE));
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn ping_all_reaches_top_level_sessions_and_the_own_team() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
    let g = gateway(&store, &host);
    let mut leaders = Vec::new();
    for number in 0..2 {
        let session = call(&g,"POST","/v1/sessions",json!({"title":format!("Lead {number}"),"root":home.0,"channel":"tui","runtime_id":"guest"}),201,None).await;
        let id = session["id"].as_str().unwrap().to_string();
        join(&host, &id);
        leaders.push(id);
    }
    // Two children of the first leader in one team, one child of the second.
    for (child, parent) in [("mate-a", 0), ("mate-b", 0), ("other", 1)] {
        store
            .agent_create(NewAgent {
                id: child.into(),
                state_id: format!("{child}-state"),
                parent: leaders[parent].clone(),
                turn: format!("turn-{parent}"),
                task: "Read.".into(),
                session_title: "Child".into(),
                title: None,
                role: "research".into(),
                status: "running".into(),
                model: "local-test".into(),
                provider: "offline".into(),
                budget: 2,
                inherited_turns: 0,
                files: None,
                key: child.into(),
                fingerprint: "fixture".into(),
                checkpoint: Value::Null,
                created_at: 1,
                after: None,
            })
            .await
            .unwrap();
        join(&host, child);
    }
    let reached = |entry: &Value| {
        let mut ids: Vec<String> = entry["ping"]
            .as_array()
            .unwrap()
            .iter()
            .map(|id| id.as_str().unwrap().to_owned())
            .collect();
        ids.sort();
        ids
    };
    let lead = publish(
        &g,
        &leaders[0],
        json!({"content":"Lead news","ping":"all"}),
        200,
    )
    .await;
    assert_eq!(reached(&lead), vec![leaders[1].clone()], "{lead}");
    let mate = publish(
        &g,
        "mate-a",
        json!({"content":"Team news","ping":"all"}),
        200,
    )
    .await;
    let mut expected = vec![leaders[0].clone(), leaders[1].clone(), "mate-b".to_owned()];
    expected.sort();
    assert_eq!(reached(&mate), expected, "{mate}");
    let refused = publish(
        &g,
        &leaders[0],
        json!({"content":"Everyone answer","ping":"all","reply_required":true}),
        400,
    )
    .await;
    assert_eq!(refused["error"]["type"], "invalid-request", "{refused}");
    let message = refused["error"]["message"].as_str().unwrap();
    assert!(message.contains("ping=[session_id, ...]"), "{refused}");
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_session_counts_its_subagents() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let g = gateway(&store, &Rc::new(Active::default()));
    let mut roots = Vec::new();
    for title in ["Lead", "Alone"] {
        let body = json!({"title":title,"root":home.0,"channel":"tui","runtime_id":"guest"});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        roots.push(session["id"].as_str().unwrap().to_owned());
    }
    let statuses = [
        "running",
        "queued",
        "waiting",
        "completed",
        "failed",
        "cancelled",
    ];
    let mut children = Vec::new();
    for (index, status) in statuses.into_iter().enumerate() {
        let id = format!("00000000-0000-4000-8000-00000000000{index}");
        store
            .agent_create(child(&id, &roots[0], status))
            .await
            .unwrap();
        children.push(id);
    }
    let list = call(&g, "GET", "/v1/sessions", Value::Null, 200, None).await;
    for (id, team) in [
        (&roots[0], json!({"active":2,"total":6})),
        (&roots[1], json!({"active":0,"total":0})),
        (&children[0], json!({"active":0,"total":0})),
    ] {
        let path = format!("/v1/sessions/{id}");
        let one = call(&g, "GET", &path, Value::Null, 200, None).await;
        assert_eq!(one["team"], team, "{one}");
        let rows = list["sessions"].as_array().unwrap();
        // The list leaves subagents out.
        if let Some(row) = rows.iter().find(|row| row["id"] == **id) {
            assert_eq!(row["team"], team, "{row}");
        } else {
            assert!(children.contains(id), "{list}");
        }
    }
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn local_council_follows_current_scope_without_moving_history_on_restart() {
    let home = Shadow::new();
    let path = home.0.join("local.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let root = home.0.to_string_lossy().into_owned();
    let (sid, original, other, first, second) = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root,
                ..Default::default()
            })?;
            let project = |name: &str| {
                w.db.project_create(&db::NewProject {
                    name: name.into(),
                    ..Default::default()
                })
            };
            let original = project("Analytics")?.id;
            let other = project("Personal")?.id;
            let first = w.db.group_create(&original, "Notes", None)?.id;
            let second = w.db.group_create(&other, "Notes", None)?.id;
            w.db.session_set_group(&sid, Some(&first))?;
            Ok((sid, original, other, first, second))
        })
        .await
        .unwrap();
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
    join(&host, &sid);
    let g = gateway(&store, &host);
    for (group, enabled) in [(&first, false), (&second, true)] {
        store
            .settings_write(
                SettingOwner::Group(group.clone()),
                Settings::new(),
                SettingChanges::from([("sounds".into(), Some(json!(enabled)))]),
            )
            .await
            .unwrap();
    }
    let shared = "space:0123456789abcdef0123456789abcdef";
    assert!(vis_codec::id::SpaceId::parse(shared).is_some());
    let refused = publish(
        &g,
        &sid,
        json!({"group_id":shared,"content":"Must not reach the private log"}),
        404,
    )
    .await;
    assert_eq!(refused["error"]["type"], "group-not-found");
    let entry = publish(
        &g,
        &sid,
        json!({"title":"Original","content":"Private"}),
        200,
    )
    .await;
    assert_eq!(entry["group_id"], first);
    let endpoint = format!("/v1/sessions/{sid}/council/entries/{}", entry["entry_id"]);
    async fn move_to(store: &NativeStore, sid: &str, project: &str, group: Option<&str>) {
        let id = sid.to_owned();
        let project = project.to_owned();
        let group = group.map(str::to_owned);
        store
            .call(move |w| {
                w.db.session_set_project(&id, Some(&project))?;
                w.db.session_set_group(&id, group.as_deref())
            })
            .await
            .unwrap();
    }
    move_to(&store, &sid, &other, Some(&second)).await;
    drop(g);
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let g = gateway(&store, &Rc::new(Active::default()));
    for (scope, project, group, sounds) in [
        (&second, &other, None, Some(true)),
        (&other, &original, None, None),
        (&original, &original, Some(first.as_str()), None),
    ] {
        let inputs = store.block_inputs(sid.clone()).await.unwrap();
        assert_eq!(
            inputs.group.map(|s| s["sounds"].clone()),
            sounds.map(Value::Bool)
        );
        assert_eq!(
            vis_gateway_core::council::group(&g, &sid, None)
                .await
                .unwrap(),
            *scope
        );
        assert!(
            vis_gateway_core::council::group(&g, &sid, Some(&first))
                .await
                .is_err()
        );
        assert_eq!(
            call(&g, "GET", &endpoint, Value::Null, 404, None).await["error"]["type"],
            "entry-not-found"
        );
        move_to(&store, &sid, project, group).await;
    }
    let inputs = store.block_inputs(sid.clone()).await.unwrap();
    assert_eq!(inputs.group.unwrap()["sounds"], false);
    let restored = call(
        &g,
        "GET",
        &endpoint,
        Value::Null,
        200,
        Some("council_entry"),
    )
    .await;
    assert_eq!(restored, entry);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn unfiled_council_uses_the_project_at_its_root_without_rewriting_workspace_history() {
    let home = Shadow::new();
    let path = home.0.join("fallback.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let root = home.0.to_string_lossy().into_owned();
    let key = vis_codec::wire::canonical_json_str(&json!(["local", root]));
    let workspace = format!("workspace:{}", vis_codec::etag::sha256_hex(key.as_bytes()));
    let session = db::NewSession {
        root: root.clone(),
        ..Default::default()
    };
    let sid = store
        .call(move |w| w.db.session_create(&session))
        .await
        .unwrap();
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
    join(&host, &sid);
    let g = gateway(&store, &host);
    let original = publish(&g, &sid, json!({"content":"Before filing"}), 200).await;
    assert_eq!(original["group_id"], workspace);
    let project = store
        .call(move |w| {
            w.db.project_create(&db::NewProject {
                name: "Analytics".into(),
                root: Some(root),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let filed = publish(&g, &sid, json!({"content":"Project only"}), 200).await;
    assert_eq!(filed["group_id"], project.id);
    drop(g);
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let g = gateway(&store, &host);
    let read = async |entry: &Value, status| {
        let endpoint = format!("/v1/sessions/{sid}/council/entries/{}", entry["entry_id"]);
        let schema = (status == 200).then_some("council_entry");
        let result = call(&g, "GET", &endpoint, Value::Null, status, schema).await;
        if status == 200 {
            assert_eq!(&result, entry);
        } else {
            assert_eq!(result["error"]["type"], "entry-not-found");
        }
    };
    read(&filed, 200).await;
    read(&original, 404).await;
    store
        .call(move |w| {
            w.db.project_update(
                &project.id,
                &db::ProjectPatch {
                    root: Some(None),
                    ..Default::default()
                },
            )
        })
        .await
        .unwrap()
        .unwrap();
    read(&original, 200).await;
    read(&filed, 404).await;
    drop(g);
    drop(store);
    worker.join().unwrap();
}
