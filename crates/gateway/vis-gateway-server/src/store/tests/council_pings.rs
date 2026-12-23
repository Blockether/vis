//! Council accepts session IDs and broadcasts while Review stays offline.

use super::*;
use crate::review::Review;
use std::cell::RefCell;
use vis_gateway_core::council::{Host, Member};

#[derive(Default)]
struct Active(RefCell<Vec<Member>>);
impl Host for Active {}
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.borrow().clone()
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
async fn review_stays_offline_and_council_only_accepts_direct_pings_and_broadcasts() {
    let home = Shadow::new();
    let root = home.0.join("project");
    std::fs::create_dir(&root).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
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
            routing: Rc::new(TestRouting),
            review: Some(Rc::new(Review)),
            ..Default::default()
        },
    );
    let body = json!({"name":"Leads"});
    let space = call(&g, "POST", "/v1/session-groups", body, 201, None).await;
    let mut ids = Vec::new();
    for number in 0..2 {
        let body = json!({"title":format!("Lead {number}"),"root":root,"channel":"tui","runtime_id":"guest","group_ids":[space["id"]]});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        let id = session["id"].as_str().unwrap().to_owned();
        host.0.borrow_mut().push(Member {
            session_id: id.clone(),
            activation_id: format!("act-{id}"),
            state: "running",
        });
        ids.push(id);
    }

    let sid = &ids[0];
    let path = format!("/v1/sessions/{sid}/review");
    let agent = request("POST", &path, json!({"action":"read"})).with_agent_session(sid);
    assert_eq!(g.handle(agent).await.status, 403);
    for action in ["read", "undo_file", "restore", "commit", "send"] {
        let reply = call(&g, "POST", &path, json!({"action":action}), 503, None).await;
        assert_unavailable(&reply);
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

fn assert_unavailable(reply: &Value) {
    assert_eq!(reply["error"]["type"], "review-unavailable", "{reply}");
    assert_eq!(reply["error"]["message"], "do poprawki", "{reply}");
    assert_eq!(reply["error"]["is_public"], true, "{reply}");
}
