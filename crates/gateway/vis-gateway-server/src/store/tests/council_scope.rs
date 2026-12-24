//! Council publish keeps secrets out of storage and keeps `ping="all"` to its audience.

use super::*;
use vis_contract::{
    agents::{AgentCreate, AgentRole, AgentStatus},
    council::CouncilMemberState,
};
use vis_gateway_core::council::Member;

#[derive(Default)]
struct Active(vis_codec::lock::Lock<Vec<Member>>);
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.lock().clone()
    }
}

/// Keeps each team event with the session that gets it.
#[derive(Default)]
struct TeamEvents {
    hub: vis_events::Hub,
    seen: vis_codec::lock::Lock<Vec<(String, Value)>>,
}
impl vis_gateway_core::services::Events for TeamEvents {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn publish_view<'a>(
        &'a self,
        sid: Option<&'a str>,
        kind: vis_events::Kind,
        _: u64,
        fields: vis_events::Fields,
        _: bool,
    ) -> vis_gateway_core::services::ApiFuture<'a, ()> {
        if kind == vis_events::Kind::SessionTeamUpdated {
            let row = (sid.unwrap_or_default().to_owned(), Value::Object(fields));
            self.seen.lock().push(row);
        }
        Box::pin(async { Ok(()) })
    }
}

fn child(id: &str, parent: &str, status: AgentStatus) -> AgentCreate {
    AgentCreate {
        id: id.into(),
        state_id: format!("{id}-state"),
        parent: parent.into(),
        turn: "turn".into(),
        task: "Read.".into(),
        session_title: "Child".into(),
        title: None,
        role: AgentRole::Research,
        status,
        model: "local-test".into(),
        provider: "offline".into(),
        inherited_turns: 0,
        key: id.into(),
        fingerprint: "fixture".into(),
        checkpoint: Value::Null,
        created_at: 1,
        after: vec![],
    }
}

fn gateway(store: &Arc<NativeStore>, host: &Arc<Active>) -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_750_000_000_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            turns: host.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    )
}

fn join(host: &Active, id: &str) {
    host.0.lock().push(Member {
        session_id: id.into(),
        activation_id: format!("act-{id}"),
        state: CouncilMemberState::Running,
    });
}

async fn space(store: &NativeStore, name: &'static str, sessions: &[String]) -> String {
    let sessions = sessions.to_vec();
    store
        .call(move |w| {
            let id = w.db.space_create(None, name, None)?.id;
            for sid in &sessions {
                w.db.space_add_session(&id, sid)?;
            }
            Ok(id)
        })
        .await
        .unwrap()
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
    let host = Arc::new(Active::default());
    for id in &ids {
        join(&host, id);
    }
    space(&store, "Keys", &ids).await;
    let store = Arc::new(store);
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
    let id = entry["entry_id"].as_u64().unwrap();
    let stored = json!(store.council_get(id).await.unwrap().unwrap());
    assert!(!stored.to_string().contains(VALUE), "{stored}");
    let group = entry["space_id"].as_str().unwrap().to_owned();
    let shown = store
        .council_input(ids[1].clone(), vec![group])
        .await
        .unwrap();
    assert_eq!(shown.len(), 1);
    assert_eq!(shown[0].content, "Use [secret:API_TOKEN] now");
    assert!(!format!("{shown:?}").contains(VALUE));
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn ping_all_reaches_the_space_or_the_own_team() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Arc::new(store);
    let host = Arc::new(Active::default());
    let g = gateway(&store, &host);
    let mut leaders = Vec::new();
    for number in 0..2 {
        let session = call(&g,"POST","/v1/sessions",json!({"title":format!("Lead {number}"),"root":home.0,"channel":"tui","runtime_id":"guest"}),201,None).await;
        let id = session["id"].as_str().unwrap().to_string();
        join(&host, &id);
        leaders.push(id);
    }
    space(&store, "Leads", &leaders).await;
    // Two children of the first leader in one team, one child of the second.
    for (id, parent) in [("mate-a", 0), ("mate-b", 0), ("other", 1)] {
        store
            .agent_create(AgentCreate {
                turn: format!("turn-{parent}"),
                ..child(id, &leaders[parent], AgentStatus::Running)
            })
            .await
            .unwrap();
        join(&host, id);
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
    // The team log is private: the other leader does not get this one.
    let mut expected = vec![leaders[0].clone(), "mate-b".to_owned()];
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
    let store = Arc::new(store);
    let g = gateway(&store, &Arc::new(Active::default()));
    let mut roots = Vec::new();
    for title in ["Lead", "Alone"] {
        let body = json!({"title":title,"root":home.0,"channel":"tui","runtime_id":"guest"});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        roots.push(session["id"].as_str().unwrap().to_owned());
    }
    let statuses = [
        AgentStatus::Running,
        AgentStatus::Queued,
        AgentStatus::Waiting,
        AgentStatus::Completed,
        AgentStatus::Failed,
        AgentStatus::Cancelled,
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
async fn a_deleted_subagent_leaves_the_team_of_its_leader_once() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Arc::new(store);
    let events = Arc::new(TeamEvents::default());
    let host = Arc::new(Active::default());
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
            turns: host.clone(),
            events: events.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let mut leads = Vec::new();
    for title in ["Lead", "Other"] {
        let body = json!({"title":title,"root":home.0,"channel":"tui","runtime_id":"guest"});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        leads.push(session["id"].as_str().unwrap().to_owned());
    }
    let id = |n: usize| format!("00000000-0000-4000-8000-00000000000{n}");
    for (n, lead, status) in [
        (0, 0, AgentStatus::Running),
        (1, 0, AgentStatus::Completed),
        (2, 0, AgentStatus::Completed),
        (3, 0, AgentStatus::Queued),
        (4, 1, AgentStatus::Completed),
    ] {
        store
            .agent_create(child(&id(n), &leads[lead], status))
            .await
            .unwrap();
    }
    assert_eq!(
        store.agent_claim(id(0)).await.unwrap(),
        vis_store::AgentClaim::Granted
    );
    assert_eq!(store.team_clocks(leads[0].clone()).await.unwrap().len(), 1);
    let session = |id: &str| format!("/v1/sessions/{id}");
    let taken = || events.seen.take();

    // An archived subagent stays in the team.
    let archive = json!({"archived":true});
    call(&g, "PATCH", &session(&id(1)), archive, 200, None).await;
    let lead = call(&g, "GET", &session(&leads[0]), Value::Null, 200, None).await;
    assert_eq!(lead["team"], json!({"active":2,"total":4}));
    assert_eq!(taken(), []);

    // The running one goes: the count, the row and the clock of its turn follow.
    call(&g, "DELETE", &session(&id(0)), Value::Null, 204, None).await;
    let team = json!({"active":1,"total":3});
    assert_eq!(
        taken(),
        [(
            leads[0].clone(),
            json!({"team":team,"agents":[],"removed":[id(0)],
                "team_clocks":[{"turn_id":"turn","worked_ms":0}]})
        )]
    );
    let lead = call(&g, "GET", &session(&leads[0]), Value::Null, 200, None).await;
    assert_eq!(lead["team"], team);
    assert!(
        store
            .team_clocks(leads[0].clone())
            .await
            .unwrap()
            .is_empty()
    );

    // One event for all the subagents that a group takes along.
    let project = lead["project_id"].as_str().unwrap().to_owned();
    let group = call(&g, "POST", "/v1/spaces", json!({"name":"Reads"}), 201, None).await;
    let group = group["id"].as_str().unwrap().to_owned();
    for n in [1, 2] {
        let gid = group.clone();
        let sid = id(n);
        store
            .call(move |w| w.db.space_add_session(&gid, &sid))
            .await
            .unwrap();
    }
    let path = format!("/v1/spaces/{group}?sessions=delete");
    call(&g, "DELETE", &path, Value::Null, 200, None).await;
    let seen = taken();
    assert_eq!(seen.len(), 1, "{seen:?}");
    assert_eq!(seen[0].0, leads[0]);
    assert_eq!(seen[0].1["team"], json!({"active":1,"total":1}));
    let mut removed = seen[0].1["removed"].as_array().unwrap().clone();
    removed.sort_by_key(Value::to_string);
    assert_eq!(removed, [json!(id(1)), json!(id(2))]);

    // A leader that goes with its team hears nothing.
    call(&g, "DELETE", &session(&leads[1]), Value::Null, 204, None).await;
    assert_eq!(taken(), []);
    let path = format!("/v1/projects/{project}?is_recursive=true");
    call(&g, "DELETE", &path, Value::Null, 200, None).await;
    assert_eq!(taken(), []);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn council_follows_the_spaces_of_the_session_across_a_restart() {
    let home = Shadow::new();
    let path = home.0.join("local.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let root = home.0.to_string_lossy().into_owned();
    let sid = store
        .call(move |w| {
            w.db.session_create(&db::NewSession {
                root,
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let store = Arc::new(store);
    let host = Arc::new(Active::default());
    join(&host, &sid);
    let g = gateway(&store, &host);
    let news = json!({"title":"Original","content":"Private"});
    let refused = publish(&g, &sid, news.clone(), 409).await;
    assert_eq!(refused["error"]["type"], "no-space");
    let first = space(&store, "Notes", std::slice::from_ref(&sid)).await;
    let shared = "space:0123456789abcdef0123456789abcdef";
    assert!(vis_codec::id::SharedSpaceId::parse(shared).is_some());
    let refused = publish(
        &g,
        &sid,
        json!({"space_id":shared,"content":"Must not reach the private log"}),
        404,
    )
    .await;
    assert_eq!(refused["error"]["type"], "space-not-found");
    let entry = publish(&g, &sid, news.clone(), 200).await;
    assert_eq!(entry["space_id"], first);

    // Two Spaces: a new thread names one of them, a reply stays in its thread.
    let second = space(&store, "Plans", std::slice::from_ref(&sid)).await;
    let refused = publish(&g, &sid, news, 409).await;
    assert_eq!(refused["error"]["type"], "space-required");
    let message = refused["error"]["message"].as_str().unwrap();
    for text in ["Notes", "Plans", &first, &second] {
        assert!(message.contains(text), "{message}");
    }
    let named = json!({"space_id":second,"title":"Plan","content":"Second"});
    assert_eq!(publish(&g, &sid, named, 200).await["space_id"], second);
    let reply = json!({"thread_id":entry["entry_id"],"content":"More"});
    assert_eq!(publish(&g, &sid, reply, 200).await["space_id"], first);
    drop(g);
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Arc::new(store);
    let g = gateway(&store, &host);
    let endpoint = format!("/v1/sessions/{sid}/council/entries/{}", entry["entry_id"]);
    let read = async |status| {
        let schema = (status == 200).then_some("council_entry");
        call(&g, "GET", &endpoint, Value::Null, status, schema).await
    };
    let saved = read(200).await;
    assert_eq!(saved["content"], "Private");
    let member = format!("/v1/sessions/{sid}/spaces/{first}");
    let left = call(&g, "DELETE", &member, Value::Null, 200, None).await;
    assert_eq!(left["space_ids"], json!([second]));
    read(404).await;
    // Repeating a change is safe.
    for _ in 0..2 {
        let joined = call(&g, "PUT", &member, Value::Null, 200, None).await;
        assert_eq!(joined["space_ids"].as_array().unwrap().len(), 2, "{joined}");
    }
    assert_eq!(read(200).await, saved);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn old_project_and_root_logs_stay_readable_and_take_no_entries() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let root = home.0.to_string_lossy().into_owned();
    let key = vis_codec::wire::canonical_json_str(&json!(["local", root]));
    let workspace = format!("workspace:{}", vis_codec::etag::sha256_hex(key.as_bytes()));
    let (sid, old) = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: root.clone(),
                ..Default::default()
            })?;
            let project = w.db.project_create(&db::NewProject {
                name: "Analytics".into(),
                ..Default::default()
            })?;
            w.db.session_set_project(&sid, Some(&project.id))?;
            let mut old = Vec::new();
            for group in [project.id, workspace] {
                let entry = db::NewCouncilEntry {
                    space_id: Some(group.clone()),
                    author_session_id: sid.clone(),
                    activation_id: "old".into(),
                    title: Some("Before Spaces".into()),
                    content: "Before Spaces".into(),
                    created_at: 1,
                    idempotency_key: group.clone(),
                    fingerprint: group.clone(),
                    ..Default::default()
                };
                let id = w.db.council_insert(&entry, &[], false)?.entry.entry_id;
                old.push((group, id));
            }
            Ok((sid, old))
        })
        .await
        .unwrap();
    let store = Arc::new(store);
    let host = Arc::new(Active::default());
    join(&host, &sid);
    let g = gateway(&store, &host);
    for (group, id) in old {
        let endpoint = format!("/v1/sessions/{sid}/council/entries/{id}");
        let entry = call(
            &g,
            "GET",
            &endpoint,
            Value::Null,
            200,
            Some("council_entry"),
        )
        .await;
        assert_eq!(entry["space_id"], group);
        for body in [
            json!({"space_id":group,"content":"New"}),
            json!({"thread_id":id,"content":"Reply"}),
        ] {
            let refused = publish(&g, &sid, body, 404).await;
            assert_eq!(refused["error"]["type"], "space-not-found");
        }
    }
    drop(g);
    drop(store);
    worker.join().unwrap();
}

/// The access of a Space comes from its ID and members, never from its name or a project.
#[tokio::test]
async fn spaces_with_one_name_keep_their_logs_and_broadcasts_apart() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let root = home.0.to_string_lossy().into_owned();
    let (ids, projects) = store
        .call(move |w| {
            let mut projects = Vec::new();
            for name in ["Billing", "Search"] {
                let project = db::NewProject {
                    name: name.into(),
                    ..Default::default()
                };
                projects.push(w.db.project_create(&project)?.id);
            }
            let mut ids = Vec::new();
            for project in [0, 1, 1, 0] {
                let sid = w.db.session_create(&db::NewSession {
                    root: root.clone(),
                    ..Default::default()
                })?;
                w.db.session_set_project(&sid, Some(&projects[project]))?;
                ids.push(sid);
            }
            Ok((ids, projects))
        })
        .await
        .unwrap();
    let [author, peer, stranger, idle] = &ids[..] else {
        panic!("four sessions")
    };
    let store = Arc::new(store);
    let host = Arc::new(Active::default());
    for sid in [author, peer, stranger] {
        join(&host, sid);
    }
    let g = gateway(&store, &host);
    // The author and its peer are in different projects. The stranger shares the project
    // of the peer and the name of the Space, but not the Space.
    let first = space(
        &store,
        "Notes",
        &[author.clone(), peer.clone(), idle.clone()],
    )
    .await;
    let second = space(&store, "Notes", std::slice::from_ref(stranger)).await;
    assert_ne!(first, second);

    let news = json!({"title":"News","content":"Private","ping":"all"});
    let entry = publish(&g, author, news.clone(), 200).await;
    assert_eq!(entry["space_id"], first);
    assert_eq!(entry["ping"], json!([peer]), "{entry}");
    let path = |sid: &str| format!("/v1/sessions/{sid}/council/entries/{}", entry["entry_id"]);
    call(&g, "GET", &path(peer), Value::Null, 200, None).await;
    call(&g, "GET", &path(stranger), Value::Null, 404, None).await;
    let direct = json!({"content":"Hello","ping":[stranger]});
    let refused = publish(&g, author, direct, 409).await;
    assert_eq!(refused["error"]["type"], "invalid-recipient", "{refused}");

    // Another project changes neither the Spaces of the session nor its log.
    let (sid, project) = (author.clone(), projects[1].clone());
    store
        .call(move |w| w.db.session_set_project(&sid, Some(&project)))
        .await
        .unwrap();
    let saved = call(&g, "GET", &path(author), Value::Null, 200, None).await;
    assert_eq!(saved["content"], "Private");
    let entry = publish(&g, author, news.clone(), 200).await;
    assert_eq!(entry["space_id"], first);
    assert_eq!(entry["ping"], json!([peer]), "{entry}");

    // A session in both Spaces gets only the news of the Space that the author named.
    let member = format!("/v1/sessions/{author}/spaces/{second}");
    call(&g, "PUT", &member, Value::Null, 200, None).await;
    for (space, reached) in [(&first, peer), (&second, stranger)] {
        let mut body = news.clone();
        body["space_id"] = json!(space);
        let entry = publish(&g, author, body, 200).await;
        assert_eq!(entry["ping"], json!([reached]), "{entry}");
    }
    drop(g);
    drop(store);
    worker.join().unwrap();
}
