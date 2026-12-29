//! Reading Review does not create an ownership journal for Council.

use super::*;
use crate::review::Review;
use vis_codec::lock::Lock;
use vis_contract::council::CouncilMemberState;
use vis_gateway_core::council::Member;

#[derive(Default)]
struct Active(Lock<Vec<Member>>);
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.lock().clone()
    }
}

async fn publish(g: &Gateway, sid: &str, mut body: Value, status: u16) -> Value {
    body["activation_id"] = format!("act-{sid}").into();
    let path = format!("/v1/sessions/{sid}/council/entries");
    call(
        g,
        "POST",
        &path,
        body,
        status,
        (status == 200).then_some("council_entry"),
    )
    .await
}

#[tokio::test]
async fn review_reads_git_and_council_only_accepts_direct_pings_and_broadcasts() {
    let home = Shadow::new();
    let root = home.0.join("project");
    std::fs::create_dir(&root).unwrap();
    assert!(
        std::process::Command::new("git")
            .current_dir(&root)
            .args(["init", "--template=", "--initial-branch=main"])
            .status()
            .unwrap()
            .success()
    );
    std::fs::write(root.join("note.txt"), "hello\n").unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Arc::new(store);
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
            routing: Arc::new(TestRouting),
            review: Some(Arc::new(Review)),
            ..Default::default()
        },
    );
    let body = json!({"name":"Leads"});
    let space = call(&g, "POST", "/v1/spaces", body, 201, None).await;
    let mut ids = Vec::new();
    for number in 0..2 {
        let body = json!({"title":format!("Lead {number}"),"root":root,"channel":"tui","runtime_id":"guest","space_ids":[space["id"]]});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        let id = session["id"].as_str().unwrap().to_owned();
        host.0.lock().push(Member {
            session_id: id.clone(),
            activation_id: format!("act-{id}"),
            state: CouncilMemberState::Running,
        });
        ids.push(id);
    }

    let sid = &ids[0];
    let path = format!("/v1/sessions/{sid}/review");
    let agent = request("POST", &path, json!({"action":"read"})).with_agent_session(sid);
    assert_eq!(g.handle(agent).await.status, 403);
    let read = json!({"action":"read","scope":"head"});
    let reply = call(&g, "POST", &path, read, 200, Some("review_snapshot")).await;
    let snapshot: vis_contract::sessions::ReviewSnapshot = serde_json::from_value(reply).unwrap();
    assert_eq!(snapshot.files.len(), 1);
    assert_eq!(snapshot.files[0].path, "note.txt");
    assert!(snapshot.files[0].diff.contains("+hello"));
    assert_eq!(snapshot.git.unwrap().branch, "main");
    for action in [
        "undo_file",
        "undo_checkpoint",
        "restore",
        "commit",
        "commit_push",
        "push_branch",
        "send",
        "Send",
        "",
    ] {
        call(&g, "POST", &path, json!({"action":action}), 400, None).await;
    }

    for body in [
        json!({"action":"read", "scope":"latest"}),
        json!({"action":"read", "path":"../other"}),
        json!({"action":null}),
        json!({"action":{"send":null}}),
        json!(["send"]),
    ] {
        call(&g, "POST", &path, body, 400, None).await;
    }

    let path = format!("/v1/sessions/{sid}/council/owners");
    call(&g, "POST", &path, json!({"paths":["a.txt"]}), 404, None).await;
    publish(
        &g,
        sid,
        json!({"content":"Check a.txt","ping":{"paths":["a.txt"]}}),
        400,
    )
    .await;

    let entry = publish(
        &g,
        sid,
        json!({"content":"Check a.txt","ping":[ids[1]]}),
        200,
    )
    .await;
    assert_eq!(entry["ping"], json!([ids[1]]), "{entry}");
    let broadcast = publish(&g, sid, json!({"content":"Ready","ping":"all"}), 200).await;
    assert_eq!(broadcast["ping"], json!([ids[1]]), "{broadcast}");
    assert!(!home.0.join("review").exists());
    drop(g);
    drop(store);
    worker.join().unwrap();
}
