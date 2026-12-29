//! The transcript steps of a turn: live, stored, cancelled and after a restart.

use super::*;
use std::path::Path;
use std::sync::atomic::{AtomicU32, Ordering};
use vis_testkit::assert_schema;

/// A tool that runs until the test releases it.
#[derive(Default)]
pub(super) struct Held {
    pub(super) started: AtomicU32,
    pub(super) release: Notify,
}
impl Tools for Held {
    fn run(&self, _: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async move {
            self.started.fetch_add(1, Ordering::SeqCst);
            self.release.notified().await;
            ToolResult {
                stdout: Some("read".into()),
                ..Default::default()
            }
        })
    }
}

/// A turn whose first step runs a held tool and whose second step answers.
pub(super) async fn held_turn(home: &Home) -> (Harness, Arc<Held>, String, String) {
    let tools = Arc::<Held>::default();
    let script = Arc::new(Script {
        tool_output: Some("read".into()),
        tools: Some(tools.clone()),
        ..Default::default()
    });
    script.reply("Start.");
    script.reply("Done.");
    let h = harness(home, script).await;
    let sid = h.session(Some("Steps")).await;
    let turn = h.submit(&sid, json!({"request":"work"})).await;
    let tid = turn["turn_id"].as_str().unwrap().to_owned();
    h.until(async || tools.started.load(Ordering::SeqCst) == 1)
        .await;
    (h, tools, sid, tid)
}

pub(super) async fn harness(home: &Home, script: Arc<Script>) -> Harness {
    let factories = Scripted {
        script,
        titles: false,
    };
    Harness::start(home, factories, "{}").await
}

async fn read(h: &Harness, sid: &str, tid: &str, query: &str) -> Value {
    let path = format!("/v1/sessions/{sid}/turns/{tid}/steps{query}");
    let (code, answer) = h.call("GET", &path, Value::Null).await;
    assert_eq!(code, 200, "{answer}");
    assert_schema("gateway", "turn_steps", &answer);
    answer
}

async fn stored(h: &Harness, sid: &str, tid: &str) -> Value {
    let read = StepRead::All;
    let steps = h.store.turn_steps(sid.into(), tid.into(), read).await;
    json!(steps.unwrap().unwrap().steps)
}

async fn transcript_turn(h: &Harness, sid: &str, query: &str) -> Value {
    let path = format!("/v1/sessions/{sid}/transcript{query}");
    let (code, page) = h.call("GET", &path, Value::Null).await;
    assert_eq!(code, 200, "{page}");
    assert_schema("gateway", "transcript", &page);
    page["turns"][0].clone()
}

/// Every read of a turn gives one status.
async fn assert_status(h: &Harness, sid: &str, tid: &str, expected: &str) {
    let get = async |path: String| {
        let (code, answer) = h.call("GET", &path, Value::Null).await;
        assert_eq!(code, 200, "{answer}");
        answer
    };
    let one = get(format!("/v1/sessions/{sid}/turns/{tid}")).await;
    assert_eq!(one["status"], expected, "{one}");
    let list = get(format!("/v1/sessions/{sid}/turns")).await;
    assert_eq!(list["turns"][0]["status"], expected, "{list}");
    let page = transcript_turn(h, sid, "").await;
    assert_eq!(page["status"], expected, "{page}");
    let history = get(format!("/v1/sessions/{sid}/history")).await;
    assert_eq!(history["turns"][0]["status"], expected, "{history}");
}

fn statuses(step: &Value) -> (&str, Vec<&str>) {
    (
        step["status"].as_str().unwrap(),
        step["blocks"]
            .as_array()
            .unwrap()
            .iter()
            .map(|block| block["status"].as_str().unwrap())
            .collect(),
    )
}

/// The payloads of `kind` in the event log of the session.
fn sent(h: &Harness, sid: &str, kind: &str) -> Vec<Value> {
    let hub = h.gateway.services().events.hub();
    collect(
        &mut hub.subscribe_raw((sid.to_owned(), 0), 1_000, None),
        kind,
    )
}

fn collect(sub: &mut vis_events::Subscription, kind: &str) -> Vec<Value> {
    let mut found = Vec::new();
    let mut cx = Context::from_waker(std::task::Waker::noop());
    while let Poll::Ready(Some(frame)) = sub.poll_event(&mut cx, 1_000) {
        if frame.kind().wire() == kind {
            found.push(json!(frame));
        }
    }
    found
}

#[test]
fn a_live_step_is_the_stored_step() {
    run(async {
        let home = Home::on_disk();
        let (h, tools, sid, tid) = held_turn(&home).await;
        let live = read(&h, &sid, &tid, "").await;
        assert_eq!(statuses(&live["steps"][0]), ("running", vec!["running"]));
        assert_eq!(live["steps"], stored(&h, &sid, &tid).await);
        assert_eq!(transcript_turn(&h, &sid, "").await["steps"], live["steps"]);
        tools.release.notify_one();
        h.until(async || !sent(&h, &sid, "turn.completed").is_empty())
            .await;

        let settled = read(&h, &sid, &tid, "").await;
        assert_eq!(settled["steps"], stored(&h, &sid, &tid).await);
        assert_eq!(statuses(&settled["steps"][0]), ("done", vec!["done"]));
        assert_eq!(statuses(&settled["steps"][1]), ("done", vec![]));
        // The last form that each client got is the stored one.
        let last: Vec<Value> = ["1", "2"]
            .iter()
            .map(|position| {
                sent(&h, &sid, "step.updated")
                    .into_iter()
                    .rfind(|event| event["step"]["id"] == format!("{tid}:{position}"))
                    .unwrap()["step"]
                    .clone()
            })
            .collect();
        assert_eq!(settled["steps"], json!(last));
        let end = &sent(&h, &sid, "turn.completed")[0];
        assert_eq!(end["steps"], settled["revisions"]);

        // A read of some steps, and a window, still name every step.
        let some = read(&h, &sid, &tid, "?positions=2").await;
        assert_eq!(some["revisions"], settled["revisions"]);
        assert_eq!(some["steps"], json!([settled["steps"][1]]));
        let window = transcript_turn(&h, &sid, "?limit=1&iteration_limit=1").await;
        assert_eq!(window["revisions"], settled["revisions"]);
        assert_eq!(window["steps"], some["steps"]);
        let (code, _) = h
            .call(
                "GET",
                &format!("/v1/sessions/{sid}/turns/{tid}/steps?positions=0"),
                Value::Null,
            )
            .await;
        assert_eq!(code, 400);

        let (_, row) = h
            .call(
                "GET",
                &format!("/v1/sessions/{sid}/turns/{tid}"),
                Value::Null,
            )
            .await;
        for turn in [&row, &window] {
            assert_eq!(turn["llm_selected"]["model"], "test-model", "{turn}");
            assert_eq!(turn["llm_actual"]["model"], "test-model", "{turn}");
            assert_eq!(turn["is_llm_fallback"], false);
            assert_eq!(turn.get("llm_routing_trace"), Some(&Value::Null));
        }
        h.stop().await;
    });
}

#[test]
fn a_cancel_closes_the_block_and_the_step_that_run() {
    run(async {
        let home = Home::on_disk();
        let (h, _tools, sid, tid) = held_turn(&home).await;
        let open = read(&h, &sid, &tid, "").await["steps"][0]["revision"].clone();
        let path = format!("/v1/sessions/{sid}/turns/{tid}/cancel");
        let (code, answer) = h.call("POST", &path, Value::Null).await;
        assert_eq!(code, 202, "{answer}");
        h.until(async || !sent(&h, &sid, "turn.cancelled").is_empty())
            .await;
        let end = read(&h, &sid, &tid, "").await;
        assert_eq!(end["steps"].as_array().unwrap().len(), 1);
        let step = &end["steps"][0];
        assert_eq!(statuses(step), ("cancelled", vec!["cancelled"]));
        assert!(step["revision"].as_u64() > open.as_u64());
        assert_eq!(end["steps"], stored(&h, &sid, &tid).await);
        assert_eq!(
            sent(&h, &sid, "turn.cancelled")[0]["steps"],
            end["revisions"]
        );
        h.until(async || status(&h, &sid, &tid).await == "cancelled")
            .await;
        assert_status(&h, &sid, &tid, "cancelled").await;
        h.stop().await;
    });
}

pub(super) fn copy_dir(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let target = to.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_dir(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), target).unwrap();
        }
    }
}

#[test]
fn a_crash_in_a_block_leaves_no_open_step_at_the_next_start() {
    run(async {
        let home = Home::on_disk();
        let (h, tools, sid, tid) = held_turn(&home).await;
        let open = read(&h, &sid, &tid, "").await["steps"][0]["revision"].clone();
        // The disk of a gateway that dies now.
        let dead = Home::on_disk();
        copy_dir(&home.0, &dead.0);
        tools.release.notify_one();
        h.until(async || !sent(&h, &sid, "turn.completed").is_empty())
            .await;
        h.stop().await;

        let h = harness(&dead, Arc::default()).await;
        // Start-up does this before the gateway is ready. The owner here is this process.
        assert!(h.store.recover_turns(true).await.unwrap().owners.is_empty());
        let end = read(&h, &sid, &tid, "").await;
        let step = &end["steps"][0];
        assert_eq!(statuses(step), ("interrupted", vec!["interrupted"]));
        assert_eq!(step["revision"].as_u64(), open.as_u64().map(|n| n + 1));
        assert_eq!(
            transcript_turn(&h, &sid, "").await["revisions"],
            end["revisions"]
        );
        h.stop().await;
    });
}

#[test]
fn a_resumed_turn_opens_a_new_step() {
    run(async {
        let home = Home::on_disk();
        let (h, _tools, sid, tid) = held_turn(&home).await;
        h.stop().await;

        let script = Arc::<Script>::default();
        script.reply("Done after the restart.");
        let h = harness(&home, script).await;
        // The old gateway was another process.
        h.store.disown_pending_turns().await.unwrap();
        let before = read(&h, &sid, &tid, "").await;
        for step in before["steps"].as_array().unwrap() {
            assert_ne!(step["status"], "running", "{step}");
        }
        // The new gateway cannot replay the events of the old one.
        let events = &h.gateway.services().events;
        assert!(events.load_attach(&sid).await.unwrap().is_some());
        let hub = events.hub();
        let mut sub = hub.subscribe_raw((sid.clone(), 0), 1_000, None);
        h.turns.restore().await.unwrap();
        let mut end = Vec::new();
        h.until(async || {
            end.extend(collect(&mut sub, "turn.completed"));
            !end.is_empty()
        })
        .await;
        let after = read(&h, &sid, &tid, "").await;
        let (old, new) = (
            before["steps"].as_array().unwrap(),
            after["steps"].as_array().unwrap(),
        );
        assert_eq!(new.len(), old.len() + 1, "{after}");
        assert_eq!(&new[..old.len()], old);
        assert_eq!(new[old.len()]["position"], old.len() + 1);
        assert_eq!(new[old.len()]["status"], "done");
        assert_eq!(end[0]["steps"], after["revisions"]);
        h.stop().await;
    });
}

#[test]
fn every_read_shows_a_turn_of_a_stopped_gateway_as_interrupted() {
    run(async {
        let home = Home::on_disk();
        let h = harness(&home, Arc::default()).await;
        let sid = h.session(Some("Stopped")).await;
        let gone = vis_store::PendingOwner {
            owner_pid: Some(i64::from(i32::MAX)),
            owner_started_at: None,
        };
        let tid = h.store.running_turn(sid.clone(), gone).await.unwrap();
        h.store.recover_turns(false).await.unwrap();
        assert_status(&h, &sid, &tid, "interrupted").await;
        h.stop().await;
    });
}
