//! What a later model request keeps from a running, stopped or restarted turn.

use super::steps::{Held, copy_dir, harness, held_turn};
use super::*;
use std::sync::atomic::Ordering;
use vis_gateway_core::Header;
use vis_llm_providers::canonical::Message;

/// The messages of a request, one line each: the role and what the model reads.
fn lines(messages: &[Message]) -> Vec<String> {
    messages
        .iter()
        .filter(|message| message.role != Role::System)
        .map(|message| {
            let parts: Vec<_> = message
                .parts
                .iter()
                .map(|part| match &part.content {
                    Content::Text { text } | Content::ToolResult { text, .. } => text.clone(),
                    Content::ToolCall(call) => format!("call {}", call.input),
                    other => format!("{other:?}"),
                })
                .collect();
            format!("{}: {}", message.role.as_str(), parts.join(" | "))
        })
        .collect()
}

fn request(script: &Script, index: usize) -> Vec<String> {
    lines(&script.calls.lock()[index].request.messages)
}

/// The place of the only line that has `text`.
fn only(lines: &[String], text: &str) -> usize {
    let found: Vec<_> = lines
        .iter()
        .enumerate()
        .filter(|(_, line)| line.contains(text))
        .map(|(at, _)| at)
        .collect();
    assert_eq!(found.len(), 1, "{text}: {lines:#?}");
    assert_eq!(lines[found[0]].matches(text).count(), 1, "{lines:#?}");
    found[0]
}

async fn send_now(h: &Harness, sid: &str, body: Value) -> String {
    let queued = h.submit(sid, body).await;
    let id = queued["turn_id"].as_str().unwrap().to_owned();
    let (code, answer) = h
        .call(
            "PATCH",
            &format!("/v1/sessions/{sid}/turns/{id}"),
            json!({"deliver":"next_iteration"}),
        )
        .await;
    assert_eq!(code, 200, "{answer}");
    id
}

async fn submit_and_finish(h: &Harness, sid: &str, request: &str) {
    let turn = h.submit(sid, json!({"request":request})).await;
    let tid = turn["turn_id"].as_str().unwrap().to_owned();
    h.until(async || status(h, sid, &tid).await == "completed")
        .await;
}

async fn cancel(h: &Harness, sid: &str, tid: &str) {
    let path = format!("/v1/sessions/{sid}/turns/{tid}/cancel");
    let (code, answer) = h.call("POST", &path, Value::Null).await;
    assert_eq!(code, 202, "{answer}");
    h.until(async || status(h, sid, tid).await == "cancelled")
        .await;
}

#[test]
fn verified_sender_matches_live_and_replayed_initial_and_steered_input() {
    run(async {
        #[derive(serde::Deserialize)]
        struct Submitted {
            turn_id: String,
        }
        async fn send(h: &Harness, sid: &str, request: &str) -> String {
            let mut req = Request::new("POST", &format!("/v1/sessions/{sid}/turns"))
                .with_owner_login()
                .with_body(vis_codec::json::to_vec(&json!({"request":request})).unwrap());
            req.headers
                .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
            let response = h.gateway.handle(req).await;
            assert!(matches!(response.status, 200 | 202));
            let Body::Bytes(bytes) = response.body else {
                panic!("expected a turn")
            };
            serde_json::from_slice::<Submitted>(&bytes).unwrap().turn_id
        }
        let home = Home::on_disk();
        let script = Arc::new(Script {
            tool_output: Some("read".into()),
            ..Default::default()
        });
        script.hold("First.");
        script.reply("Done.");
        script.reply("Next.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Authorship")).await;
        let first = send(&h, &sid, "initial words").await;
        h.until(async || script.calls.lock().len() == 1).await;
        let next = send(&h, &sid, "later words").await;
        let (code, _) = h
            .call(
                "PATCH",
                &format!("/v1/sessions/{sid}/turns/{next}"),
                json!({"deliver":"next_iteration"}),
            )
            .await;
        assert_eq!(code, 200);
        script.release.notify_one();
        h.until(async || status(&h, &sid, &first).await == "completed")
            .await;
        h.stop().await;
        let h = harness(&home, script.clone()).await;
        submit_and_finish(&h, &sid, "continue").await;
        let author = vis_store::MessageAuthors::member(&sid, "local");
        for (index, body) in [(0, "initial words"), (1, "later words")] {
            let expected = crate::store::turns::authors::framed(Some(&author), body);
            for call in [index, 2] {
                let lines = request(&script, call);
                assert!(lines[only(&lines, body)].contains(&expected));
            }
        }
        h.stop().await;
    });
}

// User decision: the messages above the line in the queue make one next turn.
#[test]
fn messages_for_the_next_turn_reach_the_model_in_one_request() {
    run(async {
        let home = Home::on_disk();
        let script = Arc::new(Script::default());
        script.hold("First.");
        script.reply("Second.");
        script.reply("Third.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Together")).await;
        h.submit(&sid, json!({"request":"work"})).await;
        h.until(async || script.calls.lock().len() == 1).await;
        let mut ids = Vec::new();
        for text in ["alpha", "beta", "gamma"] {
            let queued = h.submit(&sid, json!({"request":text})).await;
            ids.push(queued["turn_id"].as_str().unwrap().to_owned());
        }
        for id in &ids[..2] {
            let path = format!("/v1/sessions/{sid}/turns/{id}");
            let (code, answer) = h.call("PATCH", &path, json!({"deliver":"next_turn"})).await;
            assert_eq!(code, 200, "{answer}");
        }
        script.release.notify_one();
        h.until(async || status(&h, &sid, &ids[2]).await == "completed")
            .await;
        assert_eq!(script.calls.lock().len(), 3);
        let (first, together, last) = (
            request(&script, 0),
            request(&script, 1),
            request(&script, 2),
        );
        assert!(!first.iter().any(|line| line.contains("alpha")));
        assert!(only(&together, "alpha") < only(&together, "beta"));
        assert!(!together.iter().any(|line| line.contains("gamma")));
        only(&last, "gamma");
        h.stop().await;
    });
}

#[test]
fn a_message_sent_into_a_turn_stays_in_every_later_request() {
    run(async {
        let home = Home::on_disk();
        let script = Arc::new(Script {
            inference: Some(Arc::new(Speech)),
            tool_output: Some("read".into()),
            ..Default::default()
        });
        script.hold("First.");
        script.reply("Done.");
        script.reply("Second.");
        script.reply("Third.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Steer")).await;
        let first = h.submit(&sid, json!({"request":"work"})).await;
        let first = first["turn_id"].as_str().unwrap().to_owned();
        h.until(async || script.calls.lock().len() == 1).await;
        let png = vis_contract::base64::base64_encode(&crate::image_fit::tests::png(4, 4));
        send_now(
            &h,
            &sid,
            json!({"request":"use port 8080", "attachments":[
                {"filename":"shot.png","media_type":"image/png","base64":png},
                {"filename":"note.wav","media_type":"audio/wav","base64":"AQ=="}
            ]}),
        )
        .await;
        send_now(&h, &sid, json!({"request":"and host example"})).await;
        script.release.notify_one();
        h.until(async || status(&h, &sid, &first).await == "completed")
            .await;
        submit_and_finish(&h, &sid, "next").await;
        submit_and_finish(&h, &sid, "last").await;
        let live = request(&script, 1);
        let steer = only(&live, "use port 8080");
        for index in [2, 3] {
            let later = request(&script, index);
            let at = only(&later, "use port 8080");
            assert!(at > only(&later, "read()"), "{later:#?}");
            assert_eq!(later[at], live[steer]);
            assert_eq!(only(&later, "and host example"), at + 1);
            assert_eq!(only(&later, "Done."), at + 2);
            only(&later, &png);
            only(&later, "recorded words");
        }
        // The same history gives the same bytes. The store does not keep the line with the
        // size and the price that comes before each step.
        let (second, third) = (request(&script, 2), request(&script, 3));
        let (line, history) = second.split_last().unwrap();
        assert!(line.contains("0m0"), "{line}");
        assert_eq!(history, &third[..history.len()]);
        h.stop().await;
    });
}

#[test]
fn a_message_of_a_stopped_step_stays_in_the_next_turn() {
    run(async {
        let home = Home::on_disk();
        let script = Arc::new(Script {
            tool_output: Some("read".into()),
            ..Default::default()
        });
        script.hold("First.");
        script.hold("Never sent.");
        script.reply("Second.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Steer")).await;
        let first = h.submit(&sid, json!({"request":"work"})).await;
        let first = first["turn_id"].as_str().unwrap().to_owned();
        h.until(async || script.calls.lock().len() == 1).await;
        send_now(&h, &sid, json!({"request":"use port 8080"})).await;
        script.release.notify_one();
        h.until(async || script.calls.lock().len() == 2).await;
        cancel(&h, &sid, &first).await;
        submit_and_finish(&h, &sid, "next").await;
        let later = request(&script, 2);
        let at = only(&later, "use port 8080");
        assert!(at > only(&later, "read()"), "{later:#?}");
        assert_eq!(only(&later, "The previous turn was interrupted."), at + 1);
        h.stop().await;
    });
}

/// The disk of a gateway that dies in a held call, and the ids of its session and turn.
async fn dead_gateway(home: &Home) -> (Home, String, String) {
    let (h, tools, sid, tid) = held_turn(home).await;
    let dead = Home::on_disk();
    copy_dir(&home.0, &dead.0);
    tools.release.notify_one();
    h.until(async || status(&h, &sid, &tid).await == "completed")
        .await;
    h.stop().await;
    (dead, sid, tid)
}

#[test]
fn a_resumed_turn_and_the_next_one_name_the_call_that_a_restart_cut() {
    run(async {
        let home = Home::on_disk();
        let (dead, sid, tid) = dead_gateway(&home).await;
        let script = Arc::new(Script {
            measured: Lock::new(Some(100)),
            ..Default::default()
        });
        script.reply("Done after the restart.");
        script.reply("Second.");
        let h = harness(&dead, script.clone()).await;
        h.store.disown_pending_turns().await.unwrap();
        h.store.recover_turns(true).await.unwrap();
        h.turns.restore().await.unwrap();
        h.until(async || status(&h, &sid, &tid).await == "completed")
            .await;
        submit_and_finish(&h, &sid, "next").await;
        for index in [0, 1] {
            let lines = request(&script, index);
            let at = only(&lines, "It may have partly run");
            assert!(
                lines[at].contains("read()") || lines[at - 1].contains("read()"),
                "{lines:#?}"
            );
        }
        h.stop().await;
    });
}

#[test]
fn a_restart_keeps_the_message_of_the_step_that_did_not_finish() {
    run(async {
        let home = Home::on_disk();
        let script = Arc::new(Script {
            tool_output: Some("read".into()),
            ..Default::default()
        });
        script.hold("First.");
        script.hold("Never sent.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Steer")).await;
        let turn = h.submit(&sid, json!({"request":"work"})).await;
        let tid = turn["turn_id"].as_str().unwrap().to_owned();
        h.until(async || script.calls.lock().len() == 1).await;
        let png = vis_contract::base64::base64_encode(&crate::image_fit::tests::png(4, 4));
        send_now(
            &h,
            &sid,
            json!({"request":"use port 8080", "attachments":[
            {"filename":"shot.png","media_type":"image/png","base64":png}]}),
        )
        .await;
        script.release.notify_one();
        h.until(async || script.calls.lock().len() == 2).await;
        let dead = Home::on_disk();
        copy_dir(&home.0, &dead.0);
        let live = request(&script, 1);
        cancel(&h, &sid, &tid).await;
        h.stop().await;

        // Two restarts: the second one resumes a turn that was resumed before.
        let script = Arc::new(Script::default());
        script.hold("Never sent.");
        let h = harness(&dead, script.clone()).await;
        h.store.disown_pending_turns().await.unwrap();
        h.store.recover_turns(true).await.unwrap();
        h.turns.restore().await.unwrap();
        h.until(async || !script.calls.lock().is_empty()).await;
        let resumed = request(&script, 0);
        let at = only(&resumed, "use port 8080");
        assert_eq!(resumed[at], live[only(&live, "use port 8080")]);
        let again = Home::on_disk();
        copy_dir(&dead.0, &again.0);
        cancel(&h, &sid, &tid).await;
        h.stop().await;

        let script = Arc::new(Script::default());
        script.reply("Done.");
        script.reply("Second.");
        let h = harness(&again, script.clone()).await;
        h.store.disown_pending_turns().await.unwrap();
        h.store.recover_turns(true).await.unwrap();
        h.turns.restore().await.unwrap();
        h.until(async || status(&h, &sid, &tid).await == "completed")
            .await;
        submit_and_finish(&h, &sid, "next").await;
        assert_eq!(request(&script, 0)[at], resumed[at]);
        let later = request(&script, 1);
        assert!(only(&later, "use port 8080") < only(&later, "Done."));
        only(&later, &png);
        h.stop().await;
    });
}

#[test]
fn the_next_turn_names_the_call_that_a_cancel_cut() {
    run(async {
        let home = Home::on_disk();
        let tools = Arc::<Held>::default();
        let script = Arc::new(Script {
            tool_output: Some("read".into()),
            tools: Some(tools.clone()),
            measured: Lock::new(Some(100)),
            ..Default::default()
        });
        script.reply("Start.");
        script.reply("Second.");
        let h = harness(&home, script.clone()).await;
        let sid = h.session(Some("Cancel")).await;
        let turn = h.submit(&sid, json!({"request":"work"})).await;
        let tid = turn["turn_id"].as_str().unwrap().to_owned();
        h.until(async || tools.started.load(Ordering::SeqCst) == 1)
            .await;
        cancel(&h, &sid, &tid).await;
        let (_, row) = h
            .call(
                "GET",
                &format!("/v1/sessions/{sid}/turns/{tid}"),
                Value::Null,
            )
            .await;
        assert_eq!(row["tokens"]["input"], 100, "{row}");
        submit_and_finish(&h, &sid, "next").await;
        let later = request(&script, 1);
        let at = only(&later, "It may have partly run");
        assert!(
            later[at].contains("read()") || later[at - 1].contains("read()"),
            "{later:#?}"
        );
        assert_eq!(only(&later, "The previous turn was interrupted."), at + 1);
        h.stop().await;
    });
}
