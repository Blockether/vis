//! `council.changed` also wakes on a ping for its session, and takes the ping.

use super::*;
use vis_contract::council::{CouncilMemberState, CouncilReplyState};
use vis_contract::services::OutcomeState;
use vis_gateway_core::council::Member;
use vis_gateway_core::{
    agents::{GuestTask, ParentContext, guest_task},
    testing::host_call,
};

#[derive(Default)]
struct Active(vis_codec::lock::Lock<Vec<Member>>);
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.lock().clone()
    }
    fn parent_context(&self, session: &str) -> Option<ParentContext> {
        Some(ParentContext {
            turn_id: format!("turn-{session}"),
            activation_id: format!("act-{session}"),
            route: None,
            checkpoint: None,
        })
    }
}

async fn publish(g: &Gateway, author: &str, mut body: Value) -> Value {
    body["activation_id"] = format!("act-{author}").into();
    let path = format!("/v1/sessions/{author}/council/entries");
    call(g, "POST", &path, body, 200, Some("council_entry")).await
}

#[tokio::test]
async fn a_ping_ends_the_watch_of_a_session_without_children() {
    let home = Shadow::new();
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
            ..Default::default()
        },
    );
    let mut ids = Vec::new();
    for number in 0..2 {
        let session = call(&g,"POST","/v1/sessions",json!({"title":format!("Peer {number}"),"root":home.0,"channel":"tui","runtime_id":"guest"}),201,None).await;
        let id = session["id"].as_str().unwrap().to_string();
        host.0.lock().push(Member {
            session_id: id.clone(),
            activation_id: format!("act-{id}"),
            state: CouncilMemberState::Running,
        });
        ids.push(id);
    }
    let members = ids.clone();
    store
        .call(move |w| {
            let space = w.db.space_create(None, "Peers", None)?.id;
            for sid in &members {
                w.db.space_add_session(&space, sid)?;
            }
            Ok(())
        })
        .await
        .unwrap();
    let (author, reader) = (&ids[0], &ids[1]);
    let activation = format!("act-{reader}");
    let watch = host_call(&g, reader, &activation, "council.changed", json!({}))
        .await
        .unwrap();
    assert!(watch.get("value").is_none(), "{watch}");
    let task = watch["id"].as_str().unwrap();
    let waiting = guest_task(&g, reader, &activation, task, GuestTask::Inspect)
        .await
        .unwrap();
    assert_eq!(waiting.state, OutcomeState::Running);
    let entry = publish(
        &g,
        author,
        json!({"content":"Look","ping":[reader],"reply_required":true}),
    )
    .await;
    let id = entry["entry_id"].as_u64().unwrap();
    let done = guest_task(&g, reader, &activation, task, GuestTask::Await)
        .await
        .unwrap();
    let done = json!(done);
    assert_eq!(done["state"], "done", "{done}");
    assert_eq!(
        done["value"]["pings"],
        json!([{"entry_id":id,"author_session_id":author,"created_at":1_750_000_000_000_i64}]),
        "{done}"
    );
    assert_eq!(done["value"]["requests"], json!([]), "{done}");
    // Taken by the watch: the next model call does not show it again.
    let group = entry["space_id"].as_str().unwrap().to_owned();
    assert!(
        store
            .council_input(reader.clone(), vec![group.clone()])
            .await
            .unwrap()
            .is_empty()
    );
    let stored = store.council_get(id).await.unwrap().unwrap();
    let replies = stored.replies.unwrap();
    assert_eq!(replies[0].state, CouncilReplyState::Delivered);
    let turn = replies[0].delivered_turn_id.as_ref().unwrap();
    assert_eq!(turn.as_str(), format!("turn-{reader}"));
    // A ping that waits already ends a new watch at once.
    let later = publish(&g, author, json!({"content":"More","ping":[reader]})).await;
    let path = format!("/v1/sessions/{reader}/council/changed");
    let reply = call(
        &g,
        "POST",
        &path,
        json!({}),
        200,
        Some("council_watch_task"),
    )
    .await;
    assert_eq!(
        reply["value"]["pings"][0]["entry_id"], later["entry_id"],
        "{reply}"
    );
    assert!(
        store
            .council_input(reader.clone(), vec![group])
            .await
            .unwrap()
            .is_empty()
    );
    drop(g);
    drop(store);
    worker.join().unwrap();
}
