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

/// Keeps each team event with the session that gets it.
#[derive(Default)]
struct TeamEvents {
    hub: vis_events::Hub,
    seen: std::cell::RefCell<Vec<(String, Value)>>,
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
            self.seen.borrow_mut().push(row);
        }
        Box::pin(async { Ok(()) })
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
        inherited_turns: 0,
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

async fn space(store: &NativeStore, name: &'static str, sessions: &[String]) -> String {
    let sessions = sessions.to_vec();
    store
        .call(move |w| {
            let id = w.db.group_create(None, name, None)?.id;
            for sid in &sessions {
                w.db.group_add_session(&id, sid)?;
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
    let host = Rc::new(Active::default());
    for id in &ids {
        join(&host, id);
    }
    space(&store, "Keys", &ids).await;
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
    space(&store, "Leads", &leaders).await;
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
                inherited_turns: 0,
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
async fn a_deleted_subagent_leaves_the_team_of_its_leader_once() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let events = Rc::new(TeamEvents::default());
    let host = Rc::new(Active::default());
    let g = Gateway::with_services(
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
            events: events.clone(),
            routing: Rc::new(TestRouting),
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
        (0, 0, "running"),
        (1, 0, "completed"),
        (2, 0, "completed"),
        (3, 0, "queued"),
        (4, 1, "completed"),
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
    let group = call(
        &g,
        "POST",
        "/v1/session-groups",
        json!({"name":"Reads"}),
        201,
        None,
    )
    .await;
    let group = group["id"].as_str().unwrap().to_owned();
    for n in [1, 2] {
        let gid = group.clone();
        let sid = id(n);
        store
            .call(move |w| w.db.group_add_session(&gid, &sid))
            .await
            .unwrap();
    }
    let path = format!("/v1/session-groups/{group}?sessions=delete");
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
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
    join(&host, &sid);
    let g = gateway(&store, &host);
    let news = json!({"title":"Original","content":"Private"});
    let refused = publish(&g, &sid, news.clone(), 409).await;
    assert_eq!(refused["error"]["type"], "no-space");
    let first = space(&store, "Notes", std::slice::from_ref(&sid)).await;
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
    let entry = publish(&g, &sid, news.clone(), 200).await;
    assert_eq!(entry["group_id"], first);

    // Two Spaces: a new thread names one of them, a reply stays in its thread.
    let second = space(&store, "Plans", std::slice::from_ref(&sid)).await;
    let refused = publish(&g, &sid, news, 409).await;
    assert_eq!(refused["error"]["type"], "space-required");
    let message = refused["error"]["message"].as_str().unwrap();
    for text in ["Notes", "Plans", &first, &second] {
        assert!(message.contains(text), "{message}");
    }
    let named = json!({"group_id":second,"title":"Plan","content":"Second"});
    assert_eq!(publish(&g, &sid, named, 200).await["group_id"], second);
    let reply = json!({"thread_id":entry["entry_id"],"content":"More"});
    assert_eq!(publish(&g, &sid, reply, 200).await["group_id"], first);
    drop(g);
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let g = gateway(&store, &host);
    let endpoint = format!("/v1/sessions/{sid}/council/entries/{}", entry["entry_id"]);
    let read = async |status| {
        let schema = (status == 200).then_some("council_entry");
        call(&g, "GET", &endpoint, Value::Null, status, schema).await
    };
    let saved = read(200).await;
    assert_eq!(saved["content"], "Private");
    let member = format!("/v1/sessions/{sid}/groups/{first}");
    let left = call(&g, "DELETE", &member, Value::Null, 200, None).await;
    assert_eq!(left["group_ids"], json!([second]));
    read(404).await;
    // Repeating a change is safe.
    for _ in 0..2 {
        let joined = call(&g, "PUT", &member, Value::Null, 200, None).await;
        assert_eq!(joined["group_ids"].as_array().unwrap().len(), 2, "{joined}");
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
                    group_id: Some(group.clone()),
                    author_session_id: sid.clone(),
                    activation_id: "old".into(),
                    source: "host".into(),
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
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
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
        assert_eq!(entry["group_id"], group);
        for body in [
            json!({"group_id":group,"content":"New"}),
            json!({"thread_id":id,"content":"Reply"}),
        ] {
            let refused = publish(&g, &sid, body, 404).await;
            assert_eq!(refused["error"]["type"], "group-not-found");
        }
    }
    drop(g);
    drop(store);
    worker.join().unwrap();
}
