use super::*;
use crate::server::NativeRandom;
use std::{
    path::PathBuf,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};
use vis_contract::{
    calls::{SavedActivity, SavedHistory, StoredCall},
    nullable::Nullable,
    provider::{RouterFleet, RouterProvider},
    steps::{StepLimit, StepRead, StepRecord},
    turns::AttachmentAudience,
};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, Events, Probe, Routing, Services},
    testing::{CountedIds, InlineSpawner, ManualClock, provider_row},
};
use vis_llm_providers::{
    canonical::{RoutingEvent, RoutingKind, RoutingReason},
    catalog::Model,
};
use vis_testkit::assert_schema;

mod context_reopen;
mod council_changed;
mod council_pings;
mod council_scope;
#[cfg(feature = "identity-bootstrap")]
mod member;
mod session_facts;
mod session_scope;

#[test]
fn full_disk_explains_how_to_retry() {
    let error = store_error(db::Error::Io(std::io::ErrorKind::StorageFull.into()));
    let response = vis_gateway_core::ApiError::from(error).envelope();
    assert_eq!(
        response["error"]["message"],
        "Storage is full. Free up space on the machine running Vis, then retry."
    );
}

#[derive(Default)]
struct CreationEvents {
    calls: AtomicUsize,
    hub: vis_events::Hub,
}

impl Events for CreationEvents {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }

    fn created(&self, _: &SessionFacts) {
        self.calls.fetch_add(1, Ordering::SeqCst);
    }
}

struct TestRouting;
impl Routing for TestRouting {
    fn snapshot(&self, probe: Probe) -> ApiFuture<'_, RouterFleet> {
        assert_eq!(probe, Probe::Changed);
        Box::pin(async { Ok(RouterFleet::new(Vec::new())) })
    }
    fn snapshot_scoped<'a>(
        &'a self,
        probe: Probe,
        _session: &'a str,
    ) -> ApiFuture<'a, RouterFleet> {
        assert_eq!(probe, Probe::None);
        Box::pin(async {
            let mut presets: BTreeMap<String, Vec<ModelPref>> = serde_json::from_str(include_str!(
                "../../../../../contract/engine/model-presets.json"
            ))
            .unwrap();
            let pick = presets.remove("balanced").unwrap().swap_remove(0);
            let preset = vis_llm_providers::presets::preset(&pick.provider);
            let model = Model::from_name(&pick.model);
            Ok(RouterFleet::new(vec![RouterProvider {
                model_details: vec![model.detail(preset.copied())],
                ..provider_row(&pick.provider, &[&pick.model])
            }]))
        })
    }
    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Ok(ModelPin {
                provider: "offline".into(),
                model: "local-test".into(),
            })
        })
    }
}

pub(super) struct Shadow(pub(super) PathBuf);
impl Shadow {
    pub(super) fn new() -> Self {
        use vis_gateway_core::ports::Random;
        let temp = std::env::temp_dir();
        // The store knows the folder of a member by its real path. On macOS this one is a link.
        #[cfg(unix)]
        let temp = temp.canonicalize().unwrap();
        let home = temp.join(format!("vis-spine-test-{}", NativeRandom.uuid().unwrap()));
        std::fs::create_dir(&home).unwrap();
        Self(home)
    }
}
impl Drop for Shadow {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn request(method: &str, path: &str, body: Value) -> Request {
    let mut req = Request::new(method, path).with_body(serde_json::to_vec(&body).unwrap());
    req.headers
        .insert("x-vis-protocol", crate::client::PROTOCOL.to_string());
    req
}

async fn call(
    g: &Gateway,
    method: &str,
    path: &str,
    body: Value,
    status: u16,
    schema: Option<&str>,
) -> Value {
    let Response {
        status: actual,
        body,
        ..
    } = g.handle(request(method, path, body)).await;
    let data: Value = match body {
        Body::Bytes(bytes) => serde_json::from_slice(&bytes).unwrap(),
        Body::Empty => Value::Null,
        _ => panic!("expected a finite response"),
    };
    assert_eq!(actual, status, "{method} {path}: {data}");
    if let Some(schema) = schema {
        assert_schema("gateway", schema, &data);
    }
    data
}

#[tokio::test]
async fn interrupted_turn_replays_request_and_saved_result_before_notice() {
    assert_replay_before_notice(
        db::TurnStatus::Interrupted,
        "The previous turn was interrupted.",
    )
    .await;
}

#[tokio::test]
async fn a_saved_turn_that_ended_with_a_question_needs_input() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    for (prior_outcome, is_needs_input) in
        [(Some(db::PriorOutcome::Complete), Some(true)), (None, None)]
    {
        let (sid, id) = store
            .call(move |w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/history-fixture".into(),
                    ..Default::default()
                })?;
                let id = w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    ..Default::default()
                })?;
                let end = db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    prior_outcome,
                    ..Default::default()
                };
                w.db.turn_finish(&id, &end)?;
                Ok((sid, id))
            })
            .await
            .unwrap();
        let turn = store.session_turn(sid, id).await.unwrap().unwrap();
        assert_eq!(turn.status, vis_contract::turns::TurnStatus::Completed);
        assert_eq!(turn.is_needs_input, is_needs_input);
    }
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn failed_turn_replays_request_and_saved_result_before_notice() {
    assert_replay_before_notice(db::TurnStatus::Error, "The previous turn failed.").await;
}

async fn assert_replay_before_notice(status: db::TurnStatus, notice: &str) {
    use vis_engine::transcript::text_message;
    use vis_llm_providers::canonical::{MessageKind, Role};
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (sid, current) = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/history-fixture".into(),
                ..Default::default()
            })?;
            let make = |request: &str| {
                w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    user_request: Some(request.into()),
                    ..Default::default()
                })
            };
            let old = make("First question")?;
            w.db.iteration_append(&db::NewIteration {
                turn_id: old.clone(),
                forms: vec![StoredCall {
                    src: Some("read()".into()),
                    stdout: Some("saved result".into()),
                    tool_name: Some("execute".into()),
                    tool_call_id: Some("live-id".into()),
                    ..StoredCall::default()
                }],
                ..Default::default()
            })?;
            w.db.turn_finish(
                &old,
                &db::FinishTurn {
                    status: Some(status),
                    iteration_count: Some(1),
                    ..Default::default()
                },
            )?;
            let current = make("Continue")?;
            Ok((sid, current))
        })
        .await
        .unwrap();
    let history = store
        .model_history(sid, current, Some("execute".into()), "source".into(), None)
        .await
        .unwrap();
    let messages = &history.messages;
    assert_eq!(messages.len(), 4);
    let mut first = text_message(Role::User, "First question").with_kind(MessageKind::UserRequest);
    first.parts.mark_upload_turn(1);
    assert_eq!(messages[0], first);
    assert_eq!(messages[1].role, Role::Assistant);
    assert!(messages[2].parts.iter().any(|p| matches!(&p.content, vis_llm_providers::canonical::Content::ToolResult {text,..} if text.contains("saved result"))));
    assert_eq!(
        messages[3],
        text_message(Role::User, notice).with_kind(MessageKind::RuntimeNotice)
    );
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn later_turns_replay_saved_calls_but_not_opaque_thinking() {
    use vis_engine::transcript::text_message;
    use vis_llm_providers::canonical::{Content, Message, Role, ToolCall};
    let home = Shadow::new();
    let stdout = "Seen once, in a long tool result. ".repeat(128);
    let saved_stdout = stdout.clone();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (sid, current) = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/history-fixture".into(),
                ..Default::default()
            })?;
            let make = |request: &str| {
                w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    user_request: Some(request.into()),
                    ..Default::default()
                })
            };
            let old = make("First question")?;
            w.db.iteration_append(&db::NewIteration {
                turn_id: old.clone(),
                forms: vec![StoredCall {
                    src: Some("read()".into()),
                    stdout: Some(saved_stdout),
                    tool_name: Some("execute".into()),
                    tool_call_id: Some("live-id".into()),
                    ..StoredCall::default()
                }],
                assistant_prose: Some("I will read it.".into()),
                thinking: Some("Do not replay".into()),
                ..Default::default()
            })?;
            w.db.turn_finish(
                &old,
                &db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    iteration_count: Some(1),
                    content: Some(prose("First answer")),
                    ..Default::default()
                },
            )?;
            let current = make("Second question")?;
            let wire = |id| -> db::Result<Value> {
                Ok(json!(turn_wire(
                    &sid,
                    w.db.session_turn(&sid, id)?.unwrap()
                )))
            };
            assert!(wire(&current)?["completed_at"].is_null());
            assert!(wire(&old)?["completed_at"].is_number());
            Ok((sid, current))
        })
        .await
        .unwrap();
    let history = store
        .model_history(
            sid.clone(),
            current.clone(),
            Some("execute".into()),
            "source".into(),
            None,
        )
        .await
        .unwrap();
    assert_eq!(
        history
            .messages
            .iter()
            .map(|message| message.role)
            .collect::<Vec<_>>(),
        [Role::User, Role::Assistant, Role::User, Role::Assistant]
    );
    assert!(
        matches!(&history.messages[1].parts[1].content, Content::ToolCall(call) if call.id == "vis_t1_i1_0" && call.input == json!({"source":"read()"}))
    );
    let expected = [
        text_message(Role::User, "First question"),
        Message::new(
            Role::Assistant,
            vec![
                Content::Text {
                    text: "I will read it.".into(),
                }
                .into(),
                Content::ToolCall(ToolCall {
                    id: "vis_t1_i1_0".into(),
                    name: "execute".into(),
                    input: json!({"source":"read()"}),
                })
                .into(),
            ],
        ),
        Message::new(
            Role::User,
            vec![
                Content::ToolResult {
                    id: "vis_t1_i1_0".into(),
                    text: format!("# t1/i1\n{}", stdout.trim_end()),
                    is_error: false,
                }
                .into(),
            ],
        ),
        text_message(Role::Assistant, "First answer"),
    ];
    assert_eq!(
        serde_json::to_vec(&history.messages).unwrap(),
        serde_json::to_vec(&expected).unwrap()
    );
    assert!(
        !serde_json::to_string(&history.messages)
            .unwrap()
            .contains("Do not replay")
    );
    assert_eq!(
        history.steps.get(&vis_engine::fold::Scope {
            turn: 1,
            iteration: 1
        }),
        Some(&(1..3))
    );
    let warm = store
        .model_history(sid, current, Some("execute".into()), "source".into(), None)
        .await
        .unwrap();
    let marks: Vec<_> = warm
        .messages
        .iter()
        .map(vis_engine::cache::fingerprint)
        .collect();
    assert_eq!(warm.fingerprints.as_ref(), &marks);
    assert!(std::sync::Arc::ptr_eq(&warm, &history));
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn keeps_a_long_text_history_warm_past_the_fingerprint_limit() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (sid, current) = store
        .call(|w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/long-history".into(),
                ..Default::default()
            })?;
            for _ in 0..=vis_engine::cache::MESSAGE_LIMIT / 2 {
                let id = w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    user_request: Some("Question".into()),
                    ..Default::default()
                })?;
                w.db.turn_finish(
                    &id,
                    &db::FinishTurn {
                        status: Some(db::TurnStatus::Done),
                        content: Some(prose("Answer")),
                        ..Default::default()
                    },
                )?;
            }
            let current = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })?;
            Ok((sid, current))
        })
        .await
        .unwrap();
    let load = || store.model_history(sid.clone(), current.clone(), None, "source".into(), None);
    let history = load().await.unwrap();
    assert!(history.messages.len() > vis_engine::cache::MESSAGE_LIMIT);
    assert!(std::sync::Arc::ptr_eq(&load().await.unwrap(), &history));
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn replayed_images_filter_audience_and_report_unreadable_payloads() {
    const PNG: &str = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAusB9Y9kiZsAAAAASUVORK5CYII=";
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let run = store
        .call(|w| {
            let session_id = w.db.session_create(&db::NewSession {
                root: "/images".into(),
                ..Default::default()
            })?;
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: session_id.clone(),
                ..Default::default()
            })?;
            let image = |audience: AttachmentAudience| db::NewAttachment {
                media_type: "image/png".into(),
                base64: Some(PNG.into()),
                audience: Some(audience),
                tool_call_id: Some("call".into()),
                ..Default::default()
            };
            w.db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                attachments: vec![
                    image(AttachmentAudience::Both),
                    image(AttachmentAudience::User),
                    db::NewAttachment {
                        media_type: "image/jpeg".into(),
                        ..image(AttachmentAudience::Both)
                    },
                    image(AttachmentAudience::Model),
                    db::NewAttachment {
                        storage_uri: Some("vis-ref:///never-open".into()),
                        ..image(AttachmentAudience::Both)
                    },
                ],
                ..Default::default()
            })?;
            Ok(vis_engine::driver::Run {
                session_id,
                run_id: w.db.turn_states(&turn)?[0].state_id.to_string(),
                turn_id: turn,
            })
        })
        .await
        .unwrap();
    let replay = store
        .replay_images(run.clone(), 2, Default::default())
        .await
        .unwrap();
    let images: Vec<_> = replay
        .parts()
        .filter(|p| {
            matches!(
                p.content,
                vis_llm_providers::canonical::Content::Image { .. }
            )
        })
        .cloned()
        .collect();
    assert_eq!(replay.omitted.len(), 2);
    let expected =
        vis_llm_providers::canonical::Part::from(vis_llm_providers::canonical::Content::Image {
            url: format!("data:image/png;base64,{PNG}").into(),
            detail: None,
        });
    assert_eq!(images, [expected.clone(), expected]);
    assert!(
        store
            .replay_images(run, 1, Default::default())
            .await
            .unwrap()
            .parts()
            .next()
            .is_none()
    );
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn large_tool_output_stays_in_an_expiring_log_not_the_transcript() {
    use std::future::poll_fn;
    use vis_codec::sse::{Decoder, Item, MAX_FRAME_BYTES};
    use vis_events::Kind;
    use vis_gateway_core::testing::ready;
    use vis_llm_providers::canonical::Content;
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let raw = format!("head {} tail\n", "0123456789abcdef".repeat(65_536));
    use vis_engine::{
        driver::{Record, Run},
        transcript::{Form, Step, ToolResult, text_message},
    };
    use vis_llm_providers::canonical::{Role, ToolCall};
    let (sid, old, run_id, current) = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/output-fixture".into(),
                ..Default::default()
            })?;
            let make = |request: &str| {
                w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    user_request: Some(request.into()),
                    ..Default::default()
                })
            };
            let old = make("First question")?;
            let run_id = w.db.turn_states(&old)?.pop().unwrap().state_id;
            let current = make("Second question")?;
            Ok((sid, old, run_id, current))
        })
        .await
        .unwrap();
    let form = Form {
        call: ToolCall {
            id: "live-id".into(),
            name: "execute".into(),
            input: json!({"source":"read()"}),
        },
        code: "read()".into(),
        display_language: None,
        started_at: None,
        finished_at: 0,
        result: ToolResult {
            stdout: Some(raw.clone()),
            ..ToolResult::default()
        },
    };
    let step = Step {
        position: 1,
        turn_position: Some(1),
        result_delta: None,
        duration_ms: None,
        model_duration_ms: None,
        no_output_text: None,
        assistant: text_message(Role::Assistant, ""),
        generated_images: vec![],
        assistant_prose: None,
        forms: vec![form],
        usage: None,
        selected_route: None,
        model_fallback: None,
        routing_trace: vec![],
        account: None,
        input: vec![],
        follow_up: vec![],
        answer: None,
        presentation: None,
        error: None,
    };
    let (saved, _, _) = store
        .turn_record(
            Run {
                session_id: sid.clone(),
                turn_id: old.clone(),
                run_id: run_id.into_string(),
            }
            .into(),
            Record::Step(Box::new(step)),
            None,
            None,
            None,
            None,
        )
        .await
        .unwrap();
    assert!(saved);
    let excerpt = vis_gateway_core::tool_output::inline(raw.trim_end())
        .0
        .into_owned();
    let stored_excerpt = excerpt.clone();
    let settled = old.clone();
    store
        .call(move |w| {
            let stored =
                w.db.turn_iterations(&settled, db::IterationReadOptions::default())?;
            assert_eq!(stored[0].forms[0].stdout, Some(stored_excerpt));
            w.db.turn_finish(
                &settled,
                &db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    iteration_count: Some(1),
                    ..Default::default()
                },
            )?;
            Ok(())
        })
        .await
        .unwrap();
    let store = Arc::new(store);
    let hub = Arc::new(vis_events::Hub::default());
    hub.ensure_session(&sid);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(0)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            events: hub.clone(),
            ..Default::default()
        },
    );
    let response = g.handle(request("GET", "/v1/attach", Value::Null)).await;
    assert_eq!(response.status, 200);
    let Body::Stream(mut stream) = response.body else {
        panic!("expected SSE")
    };
    let read = |bytes: Vec<u8>| {
        let mut frames = Decoder::default().push(&bytes).unwrap();
        let Some(Item::Event(frame)) = frames.pop() else {
            panic!("expected an SSE event")
        };
        assert!(frames.is_empty());
        let body: Value = serde_json::from_str(&frame.data).unwrap();
        assert_eq!(frame.event, body["type"]);
        (frame.id, body)
    };
    let (_, hello) = read(ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).unwrap());
    assert_eq!(hello["type"], "stream.ready");
    let control = format!("/v1/attach/{}", hello["stream_id"].as_str().unwrap());
    call(
        &g,
        "POST",
        &control,
        json!({"attach":[{"session_id":sid,"attach_id":1}]}),
        200,
        None,
    )
    .await;
    for kind in ["session.attached", "session.detail"] {
        let (_, frame) = read(ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).unwrap());
        assert_eq!(frame["type"], kind);
    }

    // N4 uses a recorded-size frame after projection. A normal large tool result
    // has a short preview, even when the stored stdout is over the SSE limit.
    assert!(raw.len() > MAX_FRAME_BYTES);
    let publish = |kind, body: Value| {
        let payload = vis_events::Payload::read(kind, &body).unwrap();
        hub.publish(&sid, 1, payload, true).unwrap().seq()
    };
    let seq = publish(
        Kind::BlockUpdated,
        json!({"turn_id":old,"step_id":format!("{old}:1"),"base_revision":1,"revision":2,
        "block":{"id":format!("{old}:1:0"),"index":0,"status":"done","code":"read()",
        "stdout":raw,"silent":false}}),
    );
    let terminal = publish(
        Kind::TurnCompleted,
        json!({"turn_id":old,"status":"completed"}),
    );
    let (id, stub) = read(ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).unwrap());
    assert_eq!(&*id, seq.to_string());
    assert_eq!(
        stub,
        json!({"schema":1,"type":"event.elided","reason":"frame_size",
        "event_type":"block.updated","ts":1,"seq":seq,"session_id":sid,"turn_id":old,
        "step_id":format!("{old}:1")})
    );
    let (_, next) = read(ready(poll_fn(|cx| stream.as_mut().poll_next(cx))).unwrap());
    assert_eq!(next["seq"], terminal);
    assert_eq!(next["type"], "turn.completed");

    let turn_path = format!("/v1/sessions/{sid}/turns/{old}");
    let turn = call(&g, "GET", &turn_path, Value::Null, 200, None).await;
    assert_eq!(turn["turn_id"], old);
    assert_eq!(turn["status"], "completed");
    let read_steps = call(
        &g,
        "GET",
        &format!("{turn_path}/steps"),
        Value::Null,
        200,
        None,
    )
    .await;
    let form = &read_steps["steps"][0]["blocks"][0];
    assert_eq!(form["stdout"].as_str(), Some(excerpt.as_str()));
    assert!(form.get("stdout_preview").is_none());
    assert!(read_steps["steps"][0].get("attachments").is_none());
    assert!(
        store
            .session_artifacts(sid.clone())
            .await
            .unwrap()
            .is_empty()
    );
    let diagnostics = home.0.join("logs");
    let kept = crate::session_logs::history(&diagnostics, &sid, std::slice::from_ref(&old));
    let log = kept[0].name.as_str();
    assert!(log.contains("/runtime/") && log.contains("step-1-form-1-"));
    let text = crate::session_logs::history_text(&diagnostics, &sid, log).unwrap();
    assert_eq!(text, raw);
    let root = home.0.join("tool-output");
    let now = crate::log_retention::now_ms();
    let policy = crate::log_retention::Policy {
        days: 14,
        max_bytes: 0,
    };
    let day = 86_400_000;
    assert!(
        crate::log_retention::sweep(&root, policy, now + 13 * day, false)
            .removed
            .is_empty()
    );
    assert_eq!(
        crate::log_retention::sweep(&root, policy, now + 15 * day, false)
            .removed
            .len(),
        1
    );
    assert_eq!(
        crate::session_logs::history_text(&diagnostics, &sid, log),
        None
    );
    let after_expiry = call(
        &g,
        "GET",
        &format!("{turn_path}/steps"),
        Value::Null,
        200,
        Some("turn_steps"),
    )
    .await;
    assert_eq!(after_expiry["steps"][0]["blocks"][0]["stdout"], excerpt);
    assert!(after_expiry["steps"][0].get("attachments").is_none());
    let history = store
        .model_history(sid, current, Some("execute".into()), "source".into(), None)
        .await
        .unwrap();
    assert!(history.messages.iter().flat_map(|m| &m.parts).any(|p| {
        matches!(&p.content, Content::ToolResult {text,..} if text.starts_with("# t1/i1\nhead ") && text.contains("# ⋯ output cut at character "))
    }));
    drop(stream);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn m1_schema_answers_and_store_writes() {
    let events = Arc::new(CreationEvents::default());
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_750_000_000_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Starting,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            events: events.clone(),
            ..Default::default()
        },
    );
    call(&g, "GET", "/v1/projects", Value::Null, 503, None).await;
    g.set_readiness(Readiness::Ready);
    call(
        &g,
        "GET",
        "/v1/router?probe=changed",
        Value::Null,
        200,
        None,
    )
    .await;
    let b = json!({"root":"/project","name":"Work"});
    let project = call(
        &g,
        "POST",
        "/v1/projects/actions/ensure",
        b.clone(),
        200,
        Some("project"),
    )
    .await;
    let replay = call(
        &g,
        "POST",
        "/v1/projects/actions/ensure",
        b,
        200,
        Some("project"),
    )
    .await;
    assert_eq!(project, replay);
    let pid = project["id"].as_str().unwrap();
    let group = call(
        &g,
        "POST",
        "/v1/spaces",
        json!({"project_id":pid,"name":"Shelf"}),
        201,
        Some("space"),
    )
    .await;
    let gid = group["id"].as_str().unwrap();
    let path = "/v1/sessions?include=resume,model";
    for id in [
        json!(true),
        json!(" "),
        json!("alt/guest"),
        json!("1guest"),
        json!("a".repeat(41)),
    ] {
        let error = call(
            &g,
            "POST",
            path,
            json!({"runtime_id": id}),
            400,
            Some("error_response"),
        )
        .await;
        assert_eq!(
            error["error"],
            json!({
                "type": "invalid-runtime",
                "is_public": true,
                "message": format!("Invalid runtime ID: {}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter.", id)
            })
        );
    }
    let secret = call(
        &g,
        "POST",
        path,
        json!({"runtime_id": {"access_token":"not-for-display"}}),
        400,
        Some("error_response"),
    )
    .await;
    assert_eq!(secret["error"]["type"], "invalid-runtime");
    assert!(!secret.to_string().contains("not-for-display"));
    let input = json!({"root":"/project","project_id":pid,"space_ids":[gid],"title":"First",
        "idempotency_key":"m1-test-key","runtime_id":"alt-guest7"});
    let created = call(
        &g,
        "POST",
        path,
        input.clone(),
        201,
        Some("session_created"),
    )
    .await;
    let again = call(&g, "POST", path, input, 201, Some("session_created")).await;
    assert_eq!(created, again);
    let detail = &created["response_controls"]["detail"];
    assert_eq!(detail["verbosity_style"], "openai-text");
    assert_eq!(
        detail["name"],
        created["model_settings"]["default"]["model"]
    );
    let controls = &created["response_controls"]["settings"];
    for id in [
        "reasoning_level",
        "reasoning_effort",
        "codex_fast_mode",
        "simplified_thinking_modes",
    ] {
        assert_eq!(controls[id]["id"], id);
    }
    assert_eq!(created["runtime_id"], "alt-guest7");
    assert_eq!(events.calls.load(Ordering::SeqCst), 1);
    let sid = created["id"].as_str().unwrap();
    let path = format!("/v1/sessions/{sid}");
    let missing = call(
        &g,
        "POST",
        &format!("{path}/forks"),
        json!({}),
        409,
        Some("error_response"),
    )
    .await;
    assert_eq!(missing["error"]["type"], "no-turns");
    let resumed = call(
        &g,
        "GET",
        &format!("{path}?include=resume"),
        Value::Null,
        200,
        Some("session"),
    )
    .await;
    assert_eq!(resumed["resume"]["cursor"], 0);
    assert_eq!(resumed["space_ids"], json!([gid]));
    assert_eq!(resumed["runtime_id"], "alt-guest7");
    let projects = format!("/v1/sessions?project_id={pid}&spaces=aside");
    let scoped = format!("{projects}&shelf_limit=0");
    let seed_id = sid.to_owned();
    let seed = |status| {
        let session_id = seed_id.clone();
        move |w: &mut Worker| {
            w.db.turn_create(&db::NewTurn {
                session_id,
                status: Some(status),
                ..Default::default()
            })
        }
    };
    store.call(seed(db::TurnStatus::Done)).await.unwrap();
    let first = call(&g, "GET", &scoped, Value::Null, 200, Some("session_list")).await;
    assert_eq!(first["space_sessions"], json!([]));
    // Spaces belong to no project, so their list needs none.
    let spaces = "/v1/sessions?spaces=aside&limit=0";
    let spaces = call(&g, "GET", spaces, Value::Null, 200, Some("session_list")).await;
    assert_eq!(spaces["space_page"]["spaces"][0]["id"], gid);
    assert_eq!(spaces["space_sessions"][0]["id"], sid);
    assert_eq!(
        store
            .session_read_marks("local".into())
            .await
            .unwrap()
            .get(sid),
        Some(&1)
    );
    store.call(seed(db::TurnStatus::Error)).await.unwrap();
    let next = call(&g, "GET", &projects, Value::Null, 200, Some("session_list")).await;
    assert_eq!(next["space_sessions"][0]["was_failed"], true);
    assert_eq!(next["space_sessions"][0]["unread_answers"], 1);
    assert_eq!(next["space_sessions"][0]["is_unread"], true);
    let marked = call(
        &g,
        "PUT",
        &format!("{path}/read"),
        json!({"seen_answers":5}),
        200,
        Some("session_read"),
    )
    .await;
    let older = call(
        &g,
        "PUT",
        &format!("{path}/read"),
        json!({"seen_answers":1}),
        200,
        Some("session_read"),
    )
    .await;
    assert_eq!(marked, older);
    let favorite = call(
        &g,
        "PATCH",
        &path,
        json!({"is_favorite":true}),
        200,
        Some("session"),
    )
    .await;
    assert!(favorite["favorite_rank"].is_number());
    call(
        &g,
        "PATCH",
        &path,
        json!({"title":"Changed"}),
        200,
        Some("session"),
    )
    .await;
    let cached = call(
        &g,
        "POST",
        "/v1/sessions?include=resume,model",
        json!({
            "idempotency_key":"m1-test-key", "title":"Retry", "runtime_id":"bad/runtime"
        }),
        201,
        Some("session_created"),
    )
    .await;
    assert_eq!(cached, created);
    let t = call(
        &g,
        "GET",
        &format!("{path}/transcript?limit=0"),
        Value::Null,
        200,
        Some("transcript"),
    )
    .await;
    assert_eq!(t, json!({"turns":[],"total":2,"offset":2,"has_more":true}));
    let session_id = sid.to_owned();
    let newest = store
        .call(move |w| {
            w.db.turn_create(&db::NewTurn {
                session_id: session_id.clone(),
                user_request: Some("First request".into()),
                ..Default::default()
            })?;
            w.db.turn_create(&db::NewTurn {
                session_id,
                user_request: Some("Second request".into()),
                display_request: Some("Second [Pasted #1]".into()),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let newest_page = call(
        &g,
        "GET",
        &format!("{path}/transcript?limit=1&iteration_limit=2"),
        Value::Null,
        200,
        Some("transcript"),
    )
    .await;
    assert_eq!(newest_page["total"], 4);
    assert_eq!(newest_page["offset"], 3);
    assert_eq!(newest_page["has_more"], true);
    let row = &newest_page["turns"][0];
    assert_eq!(row["turn_id"], newest);
    assert_eq!(row["request"], "Second request");
    assert_eq!(row["display_request"], "Second [Pasted #1]");
    assert!(row.get("user_request").is_none());
    assert_eq!(row["revisions"], json!([]));
    assert_eq!(row["steps"], json!([]));
    // The route keys are always there, also before the first model call.
    for key in ["llm_selected", "llm_actual", "llm_routing_trace"] {
        assert_eq!(row.get(key), Some(&Value::Null), "{key}");
    }
    assert_eq!(row["is_llm_fallback"], false);
    let found = call(
        &g,
        "GET",
        "/v1/sessions/actions/search?q=Changed&limit=1",
        Value::Null,
        200,
        Some("session_search"),
    )
    .await;
    assert_eq!(found["total"], 1);
    assert_eq!(found["sessions"][0]["id"], sid);
    assert_eq!(found["sessions"][0]["match"]["is_in_title"], true);
    let empty = call(
        &g,
        "GET",
        "/v1/sessions/actions/search?q=NoSuchSession",
        Value::Null,
        200,
        Some("session_search"),
    )
    .await;
    assert_eq!(empty["sessions"], json!([]));
    assert_eq!(empty["total"], 0);
    let totals = call(
        &g,
        "GET",
        &format!("{path}/usage"),
        Value::Null,
        200,
        Some("session_usage"),
    )
    .await;
    assert_eq!(totals["usage"]["turn_count"], 4);
    assert_eq!(totals["usage"]["reusable_prefix_estimated"], false);
    assert!(totals["usage"].get("cache_read_share_percent").is_none());
    assert!(
        totals["usage"]
            .get("reusable_prefix_coverage_percent")
            .is_none()
    );
    assert_eq!(totals["usage"]["total_cost_usd"].as_f64(), Some(0.0));
    let turns = call(&g, "GET", &format!("{path}/turns"), Value::Null, 200, None).await;
    assert_eq!(turns["turns"].as_array().unwrap().len(), 4);
    assert_eq!(turns["turns"][0]["status"], "completed");
    let exact = call(
        &g,
        "GET",
        &format!("{path}/turns/{newest}"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(exact["request"], "Second request");
    let unknown = call(
        &g,
        "POST",
        &format!("{path}/forks"),
        json!({"through_turn_id":"00000000-0000-4000-8000-000000000033"}),
        409,
        Some("error_response"),
    )
    .await;
    assert_eq!(unknown["error"]["type"], "unknown-turn");
    let fork = call(
        &g,
        "POST",
        &format!("{path}/forks"),
        json!({"through_turn_id":turns["turns"][0]["turn_id"]}),
        200,
        None,
    )
    .await;
    let fork_id = fork["session"]["id"].as_str().unwrap();
    assert_eq!(fork["session"]["space_ids"], json!([gid]));
    let fork_turns = call(
        &g,
        "GET",
        &format!("/v1/sessions/{fork_id}/forks"),
        Value::Null,
        200,
        Some("session_fork_turns"),
    )
    .await;
    assert_eq!(fork_turns["turns"].as_array().unwrap().len(), 1);
    // A flat checkpoint from an older runtime must not block a transcript fork.
    let state_dir = home.0.join("runtime-state");
    std::fs::create_dir(&state_dir).unwrap();
    let checkpoint = state_dir.join(sid);
    std::fs::write(&checkpoint, b"saved runtime state").unwrap();
    let transcript_fork = call(
        &g,
        "POST",
        &format!("{path}/forks"),
        json!({"through_turn_id":turns["turns"][0]["turn_id"]}),
        200,
        None,
    )
    .await;
    assert_eq!(transcript_fork["session"]["turn_count"], 1);
    let transcript_fork_id = transcript_fork["session"]["id"].as_str().unwrap();
    call(
        &g,
        "DELETE",
        &format!("/v1/sessions/{transcript_fork_id}"),
        Value::Null,
        204,
        None,
    )
    .await;
    assert_eq!(std::fs::read(&checkpoint).unwrap(), b"saved runtime state");
    call(
        &g,
        "DELETE",
        &format!("/v1/sessions/{fork_id}"),
        Value::Null,
        204,
        None,
    )
    .await;
    let scope = call(
        &g,
        "POST",
        "/v1/sessions/actions/archive",
        json!({"ids":[sid],"dry_run":true}),
        200,
        Some("session_archive"),
    )
    .await;
    assert_eq!(scope["archived"], json!([sid]));
    let none = call(
        &g,
        "POST",
        "/v1/sessions/actions/archive",
        json!({"ids":[]}),
        200,
        Some("session_archive"),
    )
    .await;
    assert_eq!(none["archived"], json!([]));
    let older_page = call(
        &g,
        "GET",
        &format!("{path}/transcript?limit=1&offset=2"),
        Value::Null,
        200,
        Some("transcript"),
    )
    .await;
    assert_eq!(older_page["offset"], 2);
    assert_eq!(older_page["turns"][0]["request"], "First request");
    call(
        &g,
        "GET",
        &format!("{path}/transcript?limit=bad"),
        Value::Null,
        400,
        None,
    )
    .await;
    let listed = call(&g, "GET", &projects, Value::Null, 200, Some("session_list")).await;
    assert_eq!(listed["total"], 0);
    assert_eq!(listed["space_sessions"][0]["id"], sid);
    let response = g.handle(request("GET", &projects, Value::Null)).await;
    let mut revalidate = request("GET", &projects, Value::Null);
    let etag = response.headers.get("etag").unwrap().to_owned();
    revalidate.headers.insert("if-none-match", etag);
    assert_eq!(g.handle(revalidate).await.status, 304);
    let group_path = format!("/v1/spaces/{gid}");
    let absent = call(
        &g,
        "DELETE",
        &group_path,
        Value::Null,
        200,
        Some("space_deleted"),
    )
    .await;
    assert_eq!(absent["scattered_session_ids"], json!([sid]));
    let history = checkpoint.with_extension("history");
    std::fs::create_dir(&history).unwrap();
    std::fs::write(history.join("catalog.json"), b"saved state catalog").unwrap();
    call(
        &g,
        "POST",
        &format!("{path}/release"),
        Value::Null,
        204,
        None,
    )
    .await;
    assert!(checkpoint.exists());
    assert!(history.join("catalog.json").exists());
    call(&g, "DELETE", &path, Value::Null, 204, None).await;
    assert!(!history.exists(), "Delete kept session checkpoint history.");
    assert!(!checkpoint.exists());
    call(&g, "DELETE", &path, Value::Null, 204, None).await;
    let gone = call(&g, "GET", &path, Value::Null, 404, None).await;
    assert_eq!(gone["error"]["type"], "session-not-found");
    let replay = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({
            "idempotency_key":"m1-test-key"
        }),
        201,
        Some("session_created"),
    )
    .await;
    assert_eq!(replay["id"], sid);
    assert_eq!(replay["title"], "First");
    assert_eq!(events.calls.load(Ordering::SeqCst), 1);
    for _ in 0..2 {
        let blank = call(
            &g,
            "POST",
            "/v1/sessions",
            json!({"idempotency_key":"  "}),
            201,
            Some("session_created"),
        )
        .await;
        assert_ne!(blank["id"], sid);
        assert_eq!(
            call(
                &g,
                "DELETE",
                &format!("/v1/sessions/{}", blank["id"].as_str().unwrap()),
                Value::Null,
                204,
                None
            )
            .await,
            Value::Null
        );
    }
    let purge = call(
        &g,
        "POST",
        "/v1/spaces",
        json!({"project_id":pid,"name":"Delete this group"}),
        201,
        Some("space"),
    )
    .await;
    let purge_id = purge["id"].as_str().unwrap();
    let member = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":"/project","space_ids":[purge_id]}),
        201,
        Some("session_created"),
    )
    .await;
    let member_id = member["id"].as_str().unwrap();
    let member_history = state_dir.join(member_id).with_extension("history");
    std::fs::create_dir(&member_history).unwrap();
    let removed = call(
        &g,
        "DELETE",
        &format!("/v1/spaces/{purge_id}?sessions=delete"),
        Value::Null,
        200,
        Some("space_deleted"),
    )
    .await;
    assert_eq!(removed["deleted_session_ids"], json!([member_id]));
    assert!(!member_history.exists());
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn session_create_rejects_bad_manifests_before_writing_and_attaches_valid_ones() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let events = Arc::new(CreationEvents::default());
    let g = Gateway::with_services(
        Config {
            token: "manifest-test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            events: events.clone(),
            ..Default::default()
        },
    );
    let authorize = |method, route, body| {
        let mut req = request(method, route, body);
        req.headers
            .insert("authorization", "Bearer manifest-test-token");
        req
    };
    let response = g
        .handle(authorize(
            "POST",
            "/v1/clients",
            json!({"name":"manifest-test"}),
        ))
        .await;
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite reply");
    };
    let lease: Value = serde_json::from_slice(&bytes).unwrap();
    let client = lease["client_id"].as_str().unwrap();
    let send = |manifest| {
        let mut req = authorize(
            "POST",
            "/v1/sessions",
            json!({"client_extensions":manifest}),
        );
        req.headers.insert("x-vis-client-id", client.to_owned());
        g.handle(req)
    };
    let valid = json!({"extensions":[{"name":"fixture","description":"Fixture extension.","alias":"fixture",
        "symbols":[{"name":"fixture.echo","tag":"observation","hidden":false,"doc":"Echo text.",
        "params":[],"contract":{"version":1,"name":"fixture.echo","tag":"observation",
        "description":"Echo text.","signature":"()","parameters":[],"returns":{"kind":"any","name":"Any"}},"varargs":false}]}]});
    assert_schema("gateway", "client_extensions", &valid);
    let mut invalid = valid.clone();
    invalid["extensions"][0]["env"] = json!(["FIXTURE"]);
    let response = send(invalid).await;
    assert_eq!(response.status, 400);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite error");
    };
    let error: Value = serde_json::from_slice(&bytes).unwrap();
    assert_schema("gateway", "error_response", &error);
    assert_eq!(error["error"]["type"], "invalid_client_extension");
    assert_eq!(events.calls.load(Ordering::SeqCst), 0);
    let response = g
        .handle(authorize(
            "GET",
            "/v1/sessions?include_empty=true",
            Value::Null,
        ))
        .await;
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite list");
    };
    let list: Value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(list["sessions"], json!([]));
    let response = send(valid.clone()).await;
    assert_eq!(response.status, 201);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a finite reply");
    };
    let body: Value = serde_json::from_slice(&bytes).unwrap();
    let sid = body["id"].as_str().unwrap();
    let attached = g.services().client_extensions.declarations(sid);
    assert_eq!(attached[..], valid["extensions"].as_array().unwrap()[..]);
    assert_eq!(events.calls.load(Ordering::SeqCst), 1);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn session_creation_uses_the_prepared_scope_before_the_global_router() {
    struct Scoped;
    impl vis_gateway_core::services::SessionHost for Scoped {
        fn prepare(&self, mut input: NewSession) -> ApiFuture<'_, NewSession> {
            Box::pin(async move {
                if input.root.is_some() {
                    input.model = Some(ModelPin {
                        provider: "project-test".into(),
                        model: "local-test".into(),
                    });
                }
                Ok(input)
            })
        }
    }

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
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
            sessions: Arc::new(Scoped),
            ..Default::default()
        },
    );
    // Without a provider the session still opens. The first turn picks the model.
    let absent = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({}),
        201,
        Some("session_created"),
    )
    .await;
    let id = absent["id"].as_str().unwrap();
    let facts = store.session_get(id.into()).await.unwrap().unwrap();
    assert_eq!(facts.session.provider, None);
    assert_eq!(facts.session.model_pref, None);
    let created = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root": home.0}),
        201,
        Some("session_created"),
    )
    .await;
    let id = created["id"].as_str().unwrap();
    let facts = store.session_get(id.into()).await.unwrap().unwrap();
    assert_eq!(facts.session.model.as_deref(), Some("local-test"));
    assert_eq!(facts.session.provider.as_deref(), Some("project-test"));
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn archived_and_deleted_sessions_give_back_their_host_resources() {
    use vis_codec::lock::Lock;
    #[derive(Default)]
    struct Released(Lock<Vec<String>>);
    impl vis_gateway_core::services::SessionHost for Released {
        fn prepare(&self, mut input: NewSession) -> ApiFuture<'_, NewSession> {
            Box::pin(async move {
                input.model = Some(ModelPin {
                    provider: "project-test".into(),
                    model: "local-test".into(),
                });
                Ok(input)
            })
        }
        fn release_session(&self, id: String) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
            self.0.lock().push(id);
            Box::pin(async {})
        }
    }

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let released = Arc::new(Released::default());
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
            sessions: released.clone(),
            ..Default::default()
        },
    );
    let root = home.0.to_string_lossy().into_owned();
    let create = |group: Option<String>| {
        let g = &g;
        let root = root.clone();
        async move {
            let body = json!({"root": root, "space_ids": group.as_slice(), "title": "Work"});
            let created = call(g, "POST", "/v1/sessions", body, 201, None).await;
            created["id"].as_str().unwrap().to_owned()
        }
    };
    let taken = || std::mem::take(&mut *released.0.lock());

    // One archived session.
    let one = create(None).await;
    let path = format!("/v1/sessions/{one}");
    call(&g, "PATCH", &path, json!({"archived": true}), 200, None).await;
    assert_eq!(taken(), [one]);
    call(&g, "PATCH", &path, json!({"archived": false}), 200, None).await;
    assert!(taken().is_empty());

    // Archive by list, but not in a dry run.
    let two = create(None).await;
    let body = json!({"ids": [two], "dry_run": true});
    call(&g, "POST", "/v1/sessions/actions/archive", body, 200, None).await;
    assert!(taken().is_empty());
    let body = json!({"ids": [two]});
    let reply = call(&g, "POST", "/v1/sessions/actions/archive", body, 200, None).await;
    assert_eq!(reply["archived"], json!([two]), "{reply}");
    assert_eq!(taken(), [two]);

    // An archived group and a deleted group.
    let group = |name: &str| {
        let body = json!({"name": name});
        let g = &g;
        async move {
            call(g, "POST", "/v1/spaces", body, 201, None).await["id"]
                .as_str()
                .unwrap()
                .to_owned()
        }
    };
    let shelf = group("Shelf").await;
    let member = create(Some(shelf.clone())).await;
    let shelf = format!("/v1/spaces/{shelf}");
    call(&g, "PATCH", &shelf, json!({"archived": true}), 200, None).await;
    assert_eq!(taken(), [member]);
    let purge = group("Purge").await;
    let member = create(Some(purge.clone())).await;
    let purge = format!("/v1/spaces/{purge}?sessions=delete");
    call(&g, "DELETE", &purge, Value::Null, 200, None).await;
    assert_eq!(taken(), [member]);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn stopping_children_does_not_read_the_provider_router() {
    cancel_child_case(false).await;
}

#[tokio::test]
async fn leader_cancels_children_without_handles() {
    cancel_child_case(true).await;
}

async fn cancel_child_case(by_id: bool) {
    use vis_contract::agents::{AgentCreate, AgentRole, AgentStatus};
    use vis_gateway_core::{
        agents::{GuestState, GuestTask, ParentContext, guest_task, stop_children},
        testing::host_call,
        turns::{Call, Operation, Turns},
    };

    struct NoRouter;
    impl Routing for NoRouter {
        fn snapshot(&self, _: Probe) -> ApiFuture<'_, RouterFleet> {
            panic!("No provider router.");
        }
        fn default_model(&self) -> ApiFuture<'_, ModelPin> {
            panic!("No provider router.");
        }
        fn route_available(&self, _: &str) -> bool {
            panic!("No provider router.");
        }
    }

    #[derive(Default)]
    struct CancelChild(vis_codec::lock::Lock<Vec<String>>);
    impl Turns for CancelChild {
        fn parent_context(&self, _: &str) -> Option<ParentContext> {
            Some(ParentContext {
                turn_id: "leader-turn".into(),
                activation_id: "active".into(),
                route: None,
                checkpoint: None,
            })
        }
        fn call(&self, call: Call) -> ApiFuture<'_, Response> {
            assert!(matches!(call.op, Operation::CancelActiveChild));

            self.0.lock().push(call.session.session.id);
            Box::pin(async { Ok(Response::empty(204)) })
        }
    }

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let parent = store
        .session_create(NewSession::default())
        .await
        .unwrap()
        .facts
        .session
        .id;
    let first = vis_contract::ids::AgentRef::new(1).unwrap();
    for (child, status, after) in [
        ("child", AgentStatus::Running, vec![]),
        ("queued", AgentStatus::Queued, vec![]),
        ("waiting", AgentStatus::Waiting, vec![first]),
    ]
    .into_iter()
    .take(if by_id { 3 } else { 1 })
    {
        store
            .agent_create(AgentCreate {
                id: child.into(),
                state_id: format!("{child}-state"),
                parent: parent.clone(),
                turn: "leader-turn".into(),
                task: "Wait.".into(),
                title: "Child".into(),
                role: AgentRole::Research,
                status,
                model: "local-test".into(),
                provider: "offline".into(),
                inherited_turns: 0,
                key: child.into(),
                fingerprint: "fixture".into(),
                checkpoint: "null".into(),
                created_at: 1,
                after,
            })
            .await
            .unwrap();
    }
    let store = Arc::new(store);
    let turns = Arc::new(CancelChild::default());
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
            routing: Arc::new(NoRouter),
            turns: turns.clone(),
            ..Default::default()
        },
    );
    if by_id {
        let cancelled = |task| {
            let args = json!({"task": task});
            assert_schema("agents", "cancel", &args);
            host_call(&g, &parent, "active", "council.cancel", args)
        };
        let watch = host_call(&g, &parent, "active", "council.changed", json!({}))
            .await
            .unwrap();
        let watch_id = watch["id"].as_str().unwrap();
        for (reference, child) in [("a2", "queued"), ("waiting", "waiting"), ("child", "child")] {
            let response = cancelled(reference).await.unwrap();
            assert_schema("agents", "cancelled", &response);
            assert_eq!(response["session_id"], child);
            assert_eq!(response["status"], "cancelled");
            assert_eq!(
                store.agent_get(child.into()).await.unwrap().unwrap().status,
                AgentStatus::Cancelled
            );
            assert_eq!(cancelled(reference).await.unwrap()["cancelled"], json!([]));
        }
        let reply = guest_task(&g, &parent, "active", watch_id, GuestTask::Await)
            .await
            .unwrap();
        assert_eq!(reply.state, GuestState::Done);
        assert_eq!(json!(reply)["value"]["requests"], json!([]));
        assert_eq!(*turns.0.lock(), ["queued", "waiting", "child"]);
    } else {
        stop_children(&g, &parent).await.unwrap();
        stop_children(&g, &parent).await.unwrap();
        assert_eq!(*turns.0.lock(), ["child"]);
    }
    assert_eq!(
        store
            .agent_get("child".into())
            .await
            .unwrap()
            .unwrap()
            .status,
        AgentStatus::Cancelled
    );
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn transcript_hydrates_visible_artifacts_and_exports_markdown() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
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
            snapshots: Some(store.clone()),
            ..Default::default()
        },
    );
    let created = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"title":"Export test","root":home.0}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = created["id"].as_str().unwrap().to_owned();
    let path = format!("/v1/sessions/{sid}");
    let context = call(
        &g,
        "GET",
        &format!("{path}/context"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(context["session_id"], sid);
    assert_eq!(
        context["session_scope"],
        json!({"turn":1,"iter":1,"next_form":1})
    );
    assert!(context["session_root"].is_string());
    assert_eq!(context["session_vc"], json!({"kind":"none"}));
    let (turn, iid) = store
        .call(move |w| {
            let history = "00000000-0000-4000-8000-000000000033";
            w.db.activity_apply(
                &sid,
                history,
                &db::ActivityEdge {
                    id: "receipt",
                    sequence: 1,
                    phase: db::ActivityPhase::Start,
                    owner: db::ActivityOwner::default(),
                },
                &mut |_| {
                    Ok(json!({
                        "operation": "cat",
                        "presenter": "observation",
                        "classification": "observation",
                        "summary": "A visible receipt",
                    }))
                },
            )?;
            let image = |filename: &str, audience: AttachmentAudience| db::NewAttachment {
                media_type: "image/png".into(),
                base64: Some("AQID".into()),
                filename: Some(filename.into()),
                audience: Some(audience),
                ..Default::default()
            };
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                user_request: Some("Show the document".into()),
                attachments: vec![image("request.png", AttachmentAudience::Both)],
                ..Default::default()
            })?;
            w.db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                thinking: Some("First".into()),
                ..Default::default()
            })?;
            let iid = w.db.iteration_append(&db::NewIteration {
                turn_id: turn.clone(),
                forms: vec![StoredCall {
                    src: Some("read()".into()),
                    tool_name: Some("read".into()),
                    tool_call_id: Some("call-1".into()),
                    error: Some("Test refusal".into()),
                    saved_activity: Some(SavedActivity {
                        history: SavedHistory { id: history.into() },
                    }),
                    ..StoredCall::default()
                }],
                assistant_prose: Some("I will read it.".into()),
                llm_routing: Some(db::Routing {
                    selected: Some(db::ModelRoute {
                        provider: Some("p".into()),
                        model: Some("m".into()),
                    }),
                    fallback: true,
                    ..Default::default()
                }),
                attachments: vec![
                    image("model-only.png", AttachmentAudience::Model),
                    image("visible.png", AttachmentAudience::User),
                ],
                ..Default::default()
            })?;
            // The trace is a log file, not a store row.
            db::logs::append_routing(
                &w.home.join("logs"),
                &[db::logs::RoutingLine {
                    at_ms: 1_796_601_600_000,
                    session_id: sid.clone(),
                    turn_id: turn.clone(),
                    iteration_id: iid.clone(),
                    position: 0,
                    event: serde_json::Map::from_iter([
                        ("event/type".into(), json!("attempt")),
                        ("provider".into(), json!("p")),
                    ]),
                }],
            )?;
            w.db.turn_finish(
                &turn,
                &db::FinishTurn {
                    status: Some(db::TurnStatus::Done),
                    content: Some(prose("The answer.")),
                    ..Default::default()
                },
            )?;
            Ok((turn, iid))
        })
        .await
        .unwrap();
    let settled = call(
        &g,
        "GET",
        &format!("{path}/context"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(
        settled["session_scope"],
        json!({"turn":1,"iter":2,"next_form":1})
    );
    assert_eq!(settled["session_root"], context["session_root"]);
    let page = call(
        &g,
        "GET",
        &format!("{path}/transcript?limit=1&iteration_limit=1&attachments=descriptors"),
        Value::Null,
        200,
        Some("transcript"),
    )
    .await;
    let row = &page["turns"][0];
    // The window omits the first step, never its revision.
    let ids = [format!("{turn}:1"), format!("{turn}:2")];
    assert_eq!(
        row["revisions"],
        json!([
            {"id":ids[0],"position":1,"revision":1,"status":"done"},
            {"id":ids[1],"position":2,"revision":1,"status":"done"}
        ])
    );
    assert_eq!(row["steps"].as_array().unwrap().len(), 1);
    assert_eq!(row["steps"][0]["id"], ids[1]);
    assert_eq!(row["llm_selected"], json!({"provider":"p","model":"m"}));
    assert_eq!(row["is_llm_fallback"], true);
    assert_eq!(row["llm_routing_trace"][0]["provider"], "p");
    assert!(row["attachments"][0]["base64"].is_null());
    let desc = &row["steps"][0]["attachments"];
    assert_eq!(desc.as_array().unwrap().len(), 1);
    assert_eq!(desc[0]["filename"], "visible.png");
    assert_eq!(desc[0]["index"], 0);
    assert_eq!(desc[0]["iteration_id"], iid);
    let projection = &row["steps"][0]["blocks"][0]["activity"];
    assert_schema("activity", "projection", projection);
    assert_eq!(projection["rows"][0]["summary"], "A visible receipt");
    let read = call(
        &g,
        "GET",
        &format!("{path}/turns/{turn}/steps"),
        Value::Null,
        200,
        Some("turn_steps"),
    )
    .await;
    assert_eq!(read["revisions"], row["revisions"]);
    let step = &read["steps"][1];
    assert_eq!(step["assistant_prose"], "I will read it.");
    assert_eq!(step["blocks"][0]["error"], "Test refusal");
    assert_eq!(step, &row["steps"][0]);
    let some = call(
        &g,
        "GET",
        &format!("{path}/turns/{turn}/steps?positions=1"),
        Value::Null,
        200,
        Some("turn_steps"),
    )
    .await;
    assert_eq!(some["revisions"], row["revisions"]);
    assert_eq!(some["steps"], json!([read["steps"][0]]));
    let points = call(
        &g,
        "GET",
        &format!("{path}/forks"),
        Value::Null,
        200,
        Some("session_fork_turns"),
    )
    .await;
    assert_eq!(points["turns"][0]["answer"], "The answer.");
    let artifacts = call(
        &g,
        "GET",
        &format!("{path}/artifacts"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(artifacts["artifacts"][0]["turn_id"], turn);
    assert_eq!(artifacts["artifacts"][0]["index"], 0);
    let user_attachments = format!("{path}/turns/{turn}/attachments");
    let one = call(
        &g,
        "GET",
        &user_attachments,
        Value::Null,
        200,
        Some("turn_attachments"),
    )
    .await;
    assert_eq!(one["attachments"][0]["base64"], "AQID");
    let aid = one["attachments"][0]["id"].as_str().unwrap();
    let meta = call(
        &g,
        "GET",
        &format!("{user_attachments}?transcription_only=true&id={aid}"),
        Value::Null,
        200,
        Some("turn_attachments"),
    )
    .await;
    assert!(meta["attachments"][0].get("base64").is_none());
    let absent = call(
        &g,
        "GET",
        "/v1/sessions/00000000-0000-4000-8000-000000000033/turns/00000000-0000-4000-8000-000000000033/attachments",
        Value::Null,
        200,
        Some("turn_attachments"),
    )
    .await;
    assert_eq!(absent["attachments"], json!([]));
    let artifact = format!("{path}/iterations/{iid}/attachments/0");
    let wrong =
        format!("/v1/sessions/00000000-0000-4000-8000-000000000033/iterations/{iid}/attachments/0");
    call(&g, "GET", &wrong, Value::Null, 404, None).await;
    call(
        &g,
        "GET",
        &format!("{artifact}?ticket=bad"),
        Value::Null,
        401,
        None,
    )
    .await;
    for address in [artifact, format!("{user_attachments}/{aid}")] {
        let mut range = request("GET", &address, Value::Null);
        range.headers.insert("range", "bytes=1-2");
        let partial = g.handle(range).await;
        assert_eq!(partial.status, 206);
        assert_eq!(partial.headers.get("content-range"), Some("bytes 1-2/3"));
        assert_eq!(
            partial.headers.get("content-security-policy"),
            Some("sandbox")
        );
        assert_eq!(
            partial.headers.get("x-content-type-options"),
            Some("nosniff")
        );
        assert!(matches!(partial.body,Body::Bytes(bytes) if bytes==[2,3]));
        let mut range = request("GET", &address, Value::Null);
        range.headers.insert("range", "bytes=3-");
        let past = g.handle(range).await;
        assert_eq!(past.status, 416);
        assert_eq!(past.headers.get("content-range"), Some("bytes */3"));
    }
    let response = g
        .handle(request(
            "GET",
            &format!("{path}/transcript.md"),
            Value::Null,
        ))
        .await;
    assert_eq!(response.status, 200);
    assert_eq!(
        response.headers.get("content-type"),
        Some("text/markdown; charset=utf-8")
    );
    let Body::Bytes(bytes) = response.body else {
        panic!("expected text");
    };
    let text = std::str::from_utf8(&bytes).unwrap();
    for expected in [
        "# Export test",
        "## You\n\nShow the document",
        "The answer.",
        "Metrics",
        "Failed tools (1)",
        "visible.png",
    ] {
        assert!(text.contains(expected), "missing {expected}: {text}");
    }
    assert!(!text.contains("model-only.png"));
    let index = call(
        &g,
        "GET",
        &format!("{path}/history"),
        Value::Null,
        200,
        Some("session_history"),
    )
    .await;
    assert_eq!(index["turns"][0]["status"], "done");
    assert_eq!(
        index["turns"][0]["answer"]["$text"]["preview"],
        "The answer."
    );
    // A whole-session index counts blocks; turn=N lists them.
    assert!(index["turns"][0].get("iterations").is_none());
    assert_eq!(index["turns"][0]["block_count"], 1);
    assert_eq!(index["turns"][0]["failed_block_count"], 1);
    assert_eq!(index["turns"][0]["answer"]["$text"]["ref"], "t:1:answer");
    let sid = created["id"].as_str().unwrap();
    assert_eq!(
        vis_gateway_core::session_setting(&g, sid, "introspection")
            .await
            .unwrap_err()
            .status,
        404
    );
    let turn = call(
        &g,
        "GET",
        &format!("{path}/history?turn=1"),
        Value::Null,
        200,
        Some("session_history"),
    )
    .await;
    // The route and read_session share one reader.
    let marked = format!("vis_session_id#{sid}");
    let query = vis_gateway_core::history::Query {
        turn: Some(1),
        ..Default::default()
    };
    assert_eq!(
        json!(
            vis_gateway_core::history::read(&g, sid, Some(&marked), &query)
                .await
                .unwrap()
        ),
        turn
    );
    let error = &turn["turns"][0]["iterations"][1]["blocks"][0]["error"]["$text"];
    assert_eq!(error["preview"], "Test refusal");
    let reference = error["ref"].as_str().unwrap();
    assert_eq!(reference, "b:1:2:1:error");
    let text = |reference: &str| {
        let mut encoded = String::new();
        for byte in reference.bytes() {
            if byte.is_ascii_alphanumeric() {
                encoded.push(char::from(byte));
            } else {
                encoded.push_str(&format!("%{byte:02X}"));
            }
        }
        format!("{path}/history/text?ref={encoded}")
    };
    let whole = call(
        &g,
        "GET",
        &text(reference),
        Value::Null,
        200,
        Some("history_text"),
    )
    .await;
    assert_eq!(whole, json!({"text": "Test refusal", "next": null}));
    // A handle names a place in the session of the path.
    let missing =
        format!("/v1/sessions/00000000-0000-4000-8000-000000000000/history/text?ref={reference}");
    call(&g, "GET", &missing, Value::Null, 404, None).await;
    call(&g, "GET", &text("b:9:1:1:code"), Value::Null, 400, None).await;
    for bad in [
        "view=blocks",
        "offset=4",
        "limit=6",
        "turn=1&from_turn=1&to_turn=1",
    ] {
        call(
            &g,
            "GET",
            &format!("{path}/history?{bad}"),
            Value::Null,
            400,
            None,
        )
        .await;
    }
    let matches = call(
        &g,
        "GET",
        &format!("{path}/history?search=Test+refusal"),
        Value::Null,
        200,
        Some("session_history"),
    )
    .await;
    assert_eq!(matches["matched_words"], 2);
    let found = &matches["matches"][0];
    assert_eq!(
        (
            &found["turn"],
            &found["iteration"],
            &found["block"],
            &found["part"],
            &found["text"]
        ),
        (
            &json!(1),
            &json!(2),
            &json!(1),
            &json!("error"),
            &json!("Test refusal")
        )
    );
    let trajectory = call(
        &g,
        "GET",
        &format!("{path}/trajectory.json"),
        Value::Null,
        200,
        Some("session_atif"),
    )
    .await;
    assert_eq!(trajectory["steps"][0]["message"], "Show the document");
    assert_eq!(trajectory["steps"][2]["message"], "The answer.");
    assert_eq!(
        trajectory["steps"][2]["observation"]["results"][0]["content"],
        "Test refusal"
    );
    let tool = &trajectory["steps"][2]["tool_calls"][0];
    assert_eq!(
        tool["extra"],
        json!({"ref":"t1/i2/f1","is_repaired":false,"is_timeout":false,"error":"Test refusal"})
    );
    let serialized = trajectory.to_string();
    assert!(serialized.contains("visible.png"));
    assert!(!serialized.contains("model-only.png"));
    assert!(!serialized.contains("AQID"));
    let html = call(
        &g,
        "GET",
        &format!("{path}/transcript.html"),
        Value::Null,
        503,
        None,
    )
    .await;
    assert_eq!(html["error"]["type"], "web_app_missing");
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn project_routes_move_adopt_and_delete_stored_sessions() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let one = call(
        &g,
        "POST",
        "/v1/projects",
        json!({"name":"One", "root":"/old"}),
        201,
        Some("project"),
    )
    .await;
    let id = one["id"].as_str().unwrap();
    let path = format!("/v1/projects/{id}");
    let two = call(
        &g,
        "POST",
        "/v1/projects",
        json!({"name":"Two", "root":"/occupied"}),
        201,
        Some("project"),
    )
    .await;
    let conflict = call(&g, "PATCH", &path, json!({"root":"/occupied"}), 409, None).await;
    assert_eq!(conflict["error"]["type"], "project-root-taken");
    let moved = call(
        &g,
        "PATCH",
        &path,
        json!({"root":"/new","color":"blue","archived":true}),
        200,
        Some("project"),
    )
    .await;
    assert_eq!(moved["root"], "/new");
    assert!(moved["archived_at"].is_number());
    let loose = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"title":"Loose"}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = loose["id"].as_str().unwrap();
    let order = call(
        &g,
        "PATCH",
        &format!("{path}/sessions"),
        json!({"order":[sid]}),
        200,
        None,
    )
    .await;
    assert_eq!(order, json!({"project_id":id,"count":1}));
    let session = format!("/v1/sessions/{sid}");
    let member = call(&g, "GET", &session, Value::Null, 200, Some("session")).await;
    assert_eq!(member["project_id"], id);
    call(
        &g,
        "DELETE",
        &format!("/v1/projects/{}", two["id"].as_str().unwrap()),
        Value::Null,
        204,
        None,
    )
    .await;
    let removed = call(
        &g,
        "DELETE",
        &format!("{path}?is_recursive=true"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(
        removed,
        json!({"project_id":id,"deleted_session_ids":[sid],"session_count":1})
    );
    call(&g, "GET", &session, Value::Null, 404, None).await;
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn settings_write_and_inherit_with_stale_batch_refusal() {
    let home = Shadow::new();
    let authored = "# Authored note
agent_name: Example
toggles: {provider_fallback: true}
";
    std::fs::write(home.0.join("config.yml"), authored).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            configuration: vis_gateway_core::services::Configuration {
                files: Arc::new(crate::config::NativeConfigFiles::default()),
                paths: vis_config::ConfigPaths {
                    home: home.0.to_string_lossy().into_owned(),
                    root: None,
                },
                ..Default::default()
            },
            ..Default::default()
        },
    );
    let path = "/v1/settings";
    let before = call(&g, "GET", path, Value::Null, 200, Some("settings")).await;
    let edit = json!({"scope":"global","revision":before["revision"],"changes":[{"id":"provider_fallback","action":"value","value":false}]});
    let after = call(&g, "PATCH", path, edit.clone(), 200, Some("settings")).await;
    assert_ne!(before["revision"], after["revision"]);
    call(&g, "PATCH", path, edit, 409, None).await;
    let row = call(
        &g,
        "GET",
        "/v1/settings?ids=provider_fallback",
        Value::Null,
        200,
        Some("settings_read"),
    )
    .await;
    assert_eq!(
        row["items"]["provider_fallback"]["setting"]["own_value"],
        false
    );
    let back = call(
        &g,
        "POST",
        path,
        json!({"id":"provider_fallback","action":"inherit"}),
        200,
        Some("setting"),
    )
    .await;
    assert_eq!(back["is_override"], false);
    assert_eq!(back["own_value"], Value::Null);
    assert_eq!(back["source"], "global");
    assert_eq!(back["inherited_source"], "global");
    assert_eq!(
        std::fs::read_to_string(home.0.join("config.yml")).unwrap(),
        authored
    );
    assert!(!home.0.join("rust-settings.json").exists());
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn activity_pages_are_scoped_and_export_never_mixes_revisions() {
    use std::future::poll_fn;

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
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
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let session = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = session["id"].as_str().unwrap().to_owned();
    let aid = "00000000-0000-4000-8000-000000000033";
    let path = format!("/v1/sessions/{sid}/activity/{aid}");
    let put = |sequence, text: &'static str| {
        let sid = sid.clone();
        store.call(move |w| {
            w.db.activity_apply(
                &sid,
                aid,
                &db::ActivityEdge {
                    id: &format!("opaque-{sequence}"),
                    sequence,
                    phase: db::ActivityPhase::Start,
                    owner: db::ActivityOwner::default(),
                },
                &mut |_| {
                    Ok(json!({
                        "operation": "cat",
                        "presenter": "observation",
                        "classification": "observation",
                        "summary": text,
                        "private": "hidden-adapter-field",
                    }))
                },
            )
        })
    };
    for i in 1..=33 {
        put(
            i,
            if i == 33 {
                "Final receipt"
            } else {
                "Earlier receipt"
            },
        )
        .await
        .unwrap();
    }
    let first = call(
        &g,
        "GET",
        &format!("{path}?limit=2"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_schema("activity", "projection", &first);
    assert_eq!(first["history"]["next_after"], 2);
    assert_eq!(first["history"]["total"], 33);
    assert_eq!(first["rows"][0]["fallback"]["headline"], "Reading");
    assert!(first["rows"][0].get("private").is_none());
    let found = call(
        &g,
        "GET",
        &format!("{path}?q=FiNaL"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(found["rows"][0]["sequence"], 33);
    let missing = call(
        &g,
        "GET",
        &format!("{path}?q=opaque"),
        Value::Null,
        200,
        None,
    )
    .await;
    assert_eq!(missing["rows"], json!([]));
    let wrong = format!("/v1/sessions/{aid}/activity/{aid}");
    call(&g, "GET", &wrong, Value::Null, 404, None).await;
    call(
        &g,
        "GET",
        &format!("{path}?limit=33"),
        Value::Null,
        400,
        None,
    )
    .await;
    call(
        &g,
        "GET",
        &format!("{path}?revision=32"),
        Value::Null,
        409,
        None,
    )
    .await;

    let export = format!("{path}/export");
    let stable = g.handle(request("GET", &export, Value::Null)).await;
    assert_eq!(stable.status, 200);
    assert_eq!(stable.headers.get("x-vis-activity-revision"), Some("33"));
    let Body::Stream(mut chunks) = stable.body else {
        panic!("expected a stream");
    };
    let head = poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.unwrap();
    assert!(head.starts_with(b"ACTIVITY\n\ncat [running]\n  Earlier receipt"));
    let tail = poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.unwrap();
    assert_eq!(tail, b"\n\ncat [running]\n  Final receipt");
    assert!(poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.is_none());

    drop(chunks);
    let changed = g.handle(request("GET", &export, Value::Null)).await;
    let Body::Stream(mut chunks) = changed.body else {
        panic!("expected a stream");
    };
    assert!(poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.is_some());
    put(34, "New receipt").await.unwrap();
    let tail = poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.unwrap();
    assert!(
        String::from_utf8(tail)
            .unwrap()
            .contains("INCOMPLETE EXPORT")
    );
    assert!(poll_fn(|cx| chunks.as_mut().poll_next(cx)).await.is_none());
    drop(chunks);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

// The SDK input route. Use the native Store for scope checks.
#[tokio::test]
async fn input_receipt_stays_private_and_never_reaches_durable_rows() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    // A timer is not Send. The test runs them on its own thread.
    thread_local! {
        static TIMERS: std::cell::RefCell<Vec<BoxFuture<'static, ()>>> =
            const { std::cell::RefCell::new(Vec::new()) };
    }
    struct Timers;
    impl vis_gateway_core::ports::Spawner for Timers {
        fn spawn(&self, work: BoxFuture<'static, ()>) {
            TIMERS.with_borrow_mut(|timers| timers.push(work));
        }
    }
    impl Timers {
        fn tick(&self) {
            let mut cx = std::task::Context::from_waker(std::task::Waker::noop());
            TIMERS.with_borrow_mut(|timers| {
                timers.retain_mut(|work| work.as_mut().poll(&mut cx).is_pending());
            });
        }
    }
    impl Drop for Timers {
        fn drop(&mut self) {
            TIMERS.take();
        }
    }
    struct FormClock {
        elapsed: ManualClock,
        wall_offset: std::sync::atomic::AtomicU64,
    }
    impl vis_gateway_core::ports::Clock for FormClock {
        fn wall_ms(&self) -> u64 {
            self.elapsed.wall_ms() + self.wall_offset.load(Ordering::SeqCst)
        }
        fn monotonic_ms(&self) -> u64 {
            self.elapsed.monotonic_ms()
        }
        fn sleep(&self, ms: u64) -> BoxFuture<'_, ()> {
            self.elapsed.sleep(ms)
        }
    }
    let clock = Arc::new(FormClock {
        elapsed: ManualClock::new(10_000),
        wall_offset: Default::default(),
    });
    let timers = Arc::new(Timers);
    let g = Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: timers.clone(),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let session = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":"/project","title":"Form"}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = session["id"].as_str().unwrap();
    let body_json = |r: Response| {
        assert_eq!(r.status, 200);
        let Body::Bytes(bytes) = r.body else {
            panic!("expected a finite reply")
        };
        serde_json::from_slice::<Value>(&bytes).unwrap()
    };
    let named = |name| {
        let mut req = request("POST", "/v1/clients", json!({"name":name}));
        req.headers.insert("authorization", "Bearer test-token");
        g.handle(req)
    };
    let a = body_json(named("views-test-a").await);
    let b = body_json(named("views-test-b").await);
    let a = a["client_id"].as_str().unwrap();
    let b = b["client_id"].as_str().unwrap();
    let owned = |method: &str, path: &str, lease: &str, body| {
        let mut req = request(method, path, body);
        req.headers.insert("x-vis-client-id", lease.to_owned());
        g.handle(req)
    };
    let root = format!("/v1/sessions/{sid}/views/input");
    let input_views = format!("/v1/sessions/{sid}?include=input_views");
    let fixture = vis_testkit::load_fixture("view");
    let open = || {
        owned(
            "POST",
            &root,
            a,
            json!({"title":"Name", "timeout_ms":5000,"nodes":fixture["input"]["nodes"]}),
        )
    };
    let answer = |r: Response, status, schema: Option<&str>| {
        let Body::Bytes(bytes) = r.body else {
            panic!("expected a finite reply")
        };
        let v = serde_json::from_slice(&bytes).unwrap();
        assert_eq!(r.status, status, "{v}");
        if let Some(schema) = schema {
            assert_schema("gateway", schema, &v);
        }
        v
    };
    let opened = answer(open().await, 201, Some("sdk_input_created"));
    let id = opened["request_id"].as_str().unwrap();
    let path = format!("{root}/{id}");
    let requests = call(&g, "GET", &input_views, Value::Null, 200, Some("session")).await;
    assert_eq!(requests["input_views"]["requests"][0]["id"], id);
    // Reading a receipt after a wall clock change must not close an open form.
    clock.wall_offset.store(6_000, Ordering::SeqCst);
    assert_eq!(
        answer(
            owned("GET", &path, a, Value::Null).await,
            200,
            Some("sdk_input_wait")
        ),
        json!({"answer":null})
    );
    let wrong_owner = answer(
        owned("GET", &path, b, Value::Null).await,
        404,
        Some("error_response"),
    );
    assert_eq!(
        wrong_owner["error"],
        json!({"type":"view-not-found", "message":"No such view for this caller.", "is_public":true})
    );
    let missing_path = format!("{root}/00000000-0000-4000-8000-000000000033");
    assert_eq!(
        answer(
            owned("GET", &missing_path, a, Value::Null).await,
            404,
            Some("error_response"),
        ),
        wrong_owner
    );
    call(
        &g,
        "POST",
        &format!("/v1/sessions/{sid}/views/{id}/actions"),
        json!({"action":"submit","values":{"name":"Robin"}}),
        200,
        Some("view_outcome"),
    )
    .await;
    let result = answer(
        owned("GET", &format!("{path}?wait_ms=50"), a, Value::Null).await,
        200,
        Some("sdk_input_wait"),
    );
    assert_eq!(result["answer"]["values"]["name"], "Robin");
    clock.wall_offset.store(0, Ordering::SeqCst);
    let next = answer(open().await, 201, Some("sdk_input_created"));
    let next = format!("{root}/{}", next["request_id"].as_str().unwrap());
    answer(
        owned("DELETE", &next, b, Value::Null).await,
        404,
        Some("error_response"),
    );
    assert_eq!(
        answer(owned("DELETE", &next, a, Value::Null).await, 200, None),
        json!({})
    );
    assert_eq!(
        answer(
            owned("GET", &next, a, Value::Null).await,
            200,
            Some("sdk_input_wait")
        )["answer"]["reason"],
        "interrupted"
    );
    let timed = answer(open().await, 201, Some("sdk_input_created"));
    timers.tick();
    clock.elapsed.advance(5_000);
    timers.tick();
    let pending = call(&g, "GET", &input_views, Value::Null, 200, Some("session")).await;
    assert_eq!(pending["input_views"]["requests"], json!([]));
    let timed = format!("{root}/{}", timed["request_id"].as_str().unwrap());
    assert_eq!(
        answer(
            owned("GET", &timed, a, Value::Null).await,
            200,
            Some("sdk_input_wait")
        )["answer"]["reason"],
        "timeout"
    );
    drop(timers);
    assert!(
        store
            .view_list(Some(sid.to_owned()))
            .await
            .unwrap()
            .is_empty()
    );
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn view_records_remain_in_their_scope_after_native_store_restart() {
    use vis_gateway_core::ports::Random;
    use vis_gateway_core::views::{Owner, ViewRecord};

    let home = Shadow::new();
    let id = NativeRandom.uuid().unwrap();
    let sid = NativeRandom.uuid().unwrap();
    let mut view = vis_testkit::load_fixture("view")["live"].clone();
    view["id"] = json!(id);
    view["session_id"] = json!(sid);
    assert_schema("view", "live_view", &view);
    let row = ViewRecord {
        owner: Owner::Extension("build".into()),
        view: vis_contract::view::LiveView::read(view).unwrap(),
        result: None,
        reload: None,
        logs: BTreeMap::new(),
    };
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    store.view_put(row.clone()).await.unwrap();
    drop(store);
    worker.join().unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    assert!(store.view_get(None, id.clone()).await.unwrap().is_none());
    assert!(
        store
            .view_get(Some("../machine".into()), id.clone())
            .await
            .unwrap()
            .is_none()
    );
    assert_eq!(
        store
            .view_get(Some(sid.clone()), id)
            .await
            .unwrap()
            .unwrap()
            .view,
        row.view
    );
    let rows = store.view_list(Some(sid)).await.unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].owner, row.owner);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn settings_preserve_scope_lineage_and_session_sources() {
    use vis_gateway_core::services::{HostSettings, SettingHost, SettingTarget};

    #[derive(Default)]
    struct CatalogReads(AtomicUsize);
    impl SettingHost for CatalogReads {
        fn catalog<'a>(&'a self, _: SettingTarget<'a>) -> ApiFuture<'a, HostSettings> {
            self.0.fetch_add(1, Ordering::SeqCst);
            Box::pin(async { Ok(HostSettings::default()) })
        }
    }

    let reads = Arc::new(CatalogReads::default());
    let home = Shadow::new();
    let root = home.0.join("project");
    std::fs::create_dir(&root).unwrap();
    let authored = "toggles: {provider_fallback: false, bash: false}\n";
    std::fs::write(root.join("vis.yml"), authored).unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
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
            configuration: vis_gateway_core::services::Configuration {
                settings: reads.clone(),
                files: Arc::new(crate::config::NativeConfigFiles::default()),
                paths: vis_config::ConfigPaths {
                    home: home.0.to_string_lossy().into_owned(),
                    root: None,
                },
            },
            ..Services::default()
        },
    );
    let project = call(
        &g,
        "POST",
        "/v1/projects/actions/ensure",
        json!({"root":root,"name":"Project"}),
        200,
        Some("project"),
    )
    .await;
    let pid = project["id"].as_str().unwrap();
    let group = call(
        &g,
        "POST",
        "/v1/spaces",
        json!({"name":"Space"}),
        201,
        Some("space"),
    )
    .await;
    let gid = group["id"].as_str().unwrap();
    let normal = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":root,"project_id":pid,"space_ids":[gid]}),
        201,
        Some("session_created"),
    )
    .await;
    let isolated = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":root,"project_id":pid,"space_ids":[gid],"sources":[]}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = normal["id"].as_str().unwrap();
    let isolated_id = isolated["id"].as_str().unwrap();
    let cached = vis_codec::lock::Lock::new(vis_config::settings::ShellSwitch::default());
    let check_shell = async |id: &str, expected: bool| {
        let inputs = store.block_inputs(id.into()).await.unwrap();
        let service = &g.services().configuration;
        let mut paths = service.paths.clone();
        paths.root.clone_from(&inputs.root);
        let sources =
            vis_config::ConfigSources::from_saved(inputs.session.get(vis_config::SESSION_SOURCES));
        let config = vis_config::Config::read(service.files.clone(), paths, sources)
            .await
            .unwrap();
        let value = cached.lock().resolve(&config, &inputs.session);
        assert_eq!(value, Some(expected));
        assert_eq!(
            vis_gateway_core::session_setting(&g, id, "bash")
                .await
                .unwrap(),
            expected
        );
    };
    let before = reads.0.load(Ordering::SeqCst);
    for (id, expected) in [(sid, false), (sid, false), (isolated_id, true)] {
        check_shell(id, expected).await;
    }
    assert_eq!(
        reads.0.load(Ordering::SeqCst),
        before,
        "a scalar read loaded the host catalog"
    );
    let bad = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":root,"sources":["bogus"]}),
        400,
        Some("error_response"),
    )
    .await;
    assert_eq!(bad["error"]["type"], "config/unknown-source");
    assert_eq!(
        store
            .settings_read(SettingOwner::Session(isolated_id.into()))
            .await
            .unwrap()[vis_config::SESSION_SOURCES],
        json!([])
    );
    let path =
        |scope, id| format!("/v1/settings?ids=provider_fallback&scope={scope}&target_id={id}");
    let project_row = path("project", pid);
    let normal_row = path("session", sid);
    let isolated_row = path("session", isolated_id);
    let initial = call(
        &g,
        "GET",
        &normal_row,
        Value::Null,
        200,
        Some("settings_read"),
    )
    .await["items"]["provider_fallback"]["setting"]
        .clone();
    assert_eq!(initial["enabled"], false);
    assert_eq!(initial["source"], "project");
    let vanilla = call(
        &g,
        "GET",
        &isolated_row,
        Value::Null,
        200,
        Some("settings_read"),
    )
    .await["items"]["provider_fallback"]["setting"]
        .clone();
    assert_eq!(vanilla["source"], "default");
    assert_eq!(vanilla["enabled"], true);
    let edited = call(&g, "POST", "/v1/settings", json!({"scope":"project","target_id":pid,"id":"provider_fallback","action":"value","value":true}), 200, Some("setting")).await;
    assert_eq!(edited["own_value"], true);
    assert_eq!(edited["inherited_value"], false);
    // A Space has no settings of its own.
    let refused = call(&g, "POST", "/v1/settings", json!({"scope":"group","target_id":gid,"id":"provider_fallback","action":"value","value":false}), 400, Some("error_response")).await;
    assert_eq!(refused["error"]["type"], "invalid-scope");
    call(&g, "POST", "/v1/settings", json!({"scope":"project","target_id":pid,"id":"provider_fallback","action":"value","value":false}), 200, Some("setting")).await;
    let session = call(&g, "POST", "/v1/settings", json!({"scope":"session","target_id":sid,"id":"provider_fallback","action":"value","value":true}), 200, Some("setting")).await;
    assert_eq!(session["own_value"], true);
    assert_eq!(session["inherited_value"], false);
    assert_eq!(session["inherited_source"], "project");
    let sibling = call(
        &g,
        "GET",
        &isolated_row,
        Value::Null,
        200,
        Some("settings_read"),
    )
    .await["items"]["provider_fallback"]["setting"]
        .clone();
    assert_eq!(sibling, vanilla);
    let project = call(
        &g,
        "GET",
        &project_row,
        Value::Null,
        200,
        Some("settings_read"),
    )
    .await["items"]["provider_fallback"]["setting"]
        .clone();
    assert_eq!(project["enabled"], false);
    for (id, expected) in [(sid, true), (isolated_id, true)] {
        assert_eq!(
            vis_gateway_core::session_setting(&g, id, "provider_fallback")
                .await
                .unwrap(),
            expected
        );
    }
    call(
        &g,
        "POST",
        "/v1/settings",
        json!({"scope":"session","target_id":sid,"id":"bash","action":"value","value":true}),
        200,
        Some("setting"),
    )
    .await;
    check_shell(sid, true).await;
    check_shell(isolated_id, true).await;
    assert_eq!(
        std::fs::read_to_string(root.join("vis.yml")).unwrap(),
        authored
    );
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[path = "automation_tests.rs"]
mod automation;

#[tokio::test]
async fn council_ignores_saved_off_switches() {
    let home = Shadow::new();
    let config_file = home.0.join("config.yml");
    std::fs::write(
        &config_file,
        "toggles: {council: false, subagents: false}\n",
    )
    .unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            routing: Arc::new(TestRouting),
            configuration: vis_gateway_core::services::Configuration {
                files: Arc::new(crate::config::NativeConfigFiles::default()),
                paths: vis_config::ConfigPaths {
                    home: home.0.to_string_lossy().into_owned(),
                    root: None,
                },
                ..Default::default()
            },
            ..Default::default()
        },
    );
    let body = json!({"name":"Council"});
    let group = call(&g, "POST", "/v1/spaces", body, 201, None).await;
    let session = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":home.0,"space_ids":[group["id"]]}),
        201,
        None,
    )
    .await;
    let sid = session["id"].as_str().unwrap();
    let members = format!("/v1/sessions/{sid}/council/members");
    let facts = g
        .services()
        .store
        .session_get(sid.into())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(
        call(&g, "GET", &members, Value::Null, 200, None).await,
        json!([])
    );
    assert!(!crate::turns::council_logs(&g, &facts).await.is_empty());
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn sdk_input_secret_is_returned_only_by_its_handle() {
    async fn as_client(
        g: &Gateway,
        client: &str,
        method: &str,
        path: &str,
        value: Value,
        status: u16,
    ) -> Value {
        let mut req = request(method, path, value);
        req.headers.insert("authorization", "Bearer input-test");
        if !client.is_empty() {
            req.headers.insert("x-vis-client-id", client.to_owned());
        }
        let answer = g.handle(req).await;
        let Body::Bytes(bytes) = answer.body else {
            panic!("expected a finite reply")
        };
        assert_eq!(
            answer.status,
            status,
            "{method} {path}: {}",
            String::from_utf8_lossy(&bytes)
        );
        serde_json::from_slice(&bytes).unwrap()
    }
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config {
            token: "input-test".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::new(10_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let session = as_client(&g, "", "POST", "/v1/sessions", json!({"root":home.0}), 201).await;
    let sid = session["id"].as_str().unwrap();
    let client = as_client(
        &g,
        "",
        "POST",
        "/v1/clients",
        json!({"name":"sdk-input"}),
        200,
    )
    .await;
    let client = client["client_id"].as_str().unwrap();
    let root = format!("/v1/sessions/{sid}/views");
    let path = format!("{root}/input");
    let opened = as_client(
        &g,
        client,
        "POST",
        &path,
        json!({"title":"Secret", "nodes":[
        {"id":"private","type":"password","label":"Password"}
    ], "timeout_ms":0}),
        201,
    )
    .await;
    let id = opened["request_id"].as_str().unwrap();
    let secret = "private test value";
    let submit = as_client(
        &g,
        "",
        "POST",
        &format!("{root}/{id}/actions"),
        json!({"action":"submit","values":{"private":secret}}),
        200,
    )
    .await;
    assert_eq!(submit["is_accepted"], true);
    assert!(!submit.to_string().contains(secret));
    let read = as_client(&g, client, "GET", &format!("{path}/{id}"), Value::Null, 200).await;
    let handle = read["answer"]["values"]["private"].as_str().unwrap();
    assert!(handle.starts_with("vis-secret:") && !handle.contains(secret));
    let reveal = format!("/v1/secrets/{handle}/reveal");
    assert_eq!(
        as_client(&g, client, "POST", &reveal, json!({}), 200).await,
        json!({"value":secret})
    );
    assert_eq!(
        as_client(
            &g,
            client,
            "DELETE",
            &format!("/v1/secrets/{handle}/cache"),
            Value::Null,
            200
        )
        .await,
        json!({"value":true})
    );
    assert_eq!(
        as_client(&g, client, "POST", &reveal, json!({}), 200).await,
        json!({"value":null})
    );
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn council_scopes_ping_reply_and_replay_to_its_group() {
    use vis_contract::council::{CouncilMemberState, CouncilOrigin, CouncilScope};
    use vis_gateway_core::council::Member;
    #[derive(Default)]
    struct Active(vis_codec::lock::Lock<Vec<Member>>);
    impl vis_gateway_core::turns::Turns for Active {
        fn council_members(&self) -> Vec<Member> {
            self.0.lock().clone()
        }
        fn council_source(&self, session: &str, activation: &str) -> Option<CouncilOrigin> {
            let scope = CouncilScope {
                turn: 1,
                iter: 2,
                next_form: 1,
            };
            self.0
                .lock()
                .iter()
                .any(|row| row.session_id == session && row.activation_id == activation)
                .then(|| CouncilOrigin::new(session.into(), Some(scope)))
        }
    }
    let home = Shadow::new();
    let host = Arc::new(Active::default());
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_750_000_000_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            turns: host.clone(),
            routing: Arc::new(TestRouting),
            ..Default::default()
        },
    );
    let elsewhere = home.0.join("elsewhere");
    std::fs::create_dir(&elsewhere).unwrap();
    let mut ids = Vec::new();
    for (number, dir) in [&home.0, &home.0, &elsewhere].into_iter().enumerate() {
        let session = call(&g,"POST","/v1/sessions",json!({"title":format!("Council {number}"),"root":dir,"channel":"tui","runtime_id":"python"}),201,None).await;
        let id = session["id"].as_str().unwrap().to_string();
        host.0.lock().push(Member {
            session_id: id.clone(),
            activation_id: format!("act-{number}"),
            state: CouncilMemberState::Running,
        });
        ids.push(id);
    }
    let body = json!({"name":"Shared"});
    let space = call(&g, "POST", "/v1/spaces", body, 201, None).await;
    for id in &ids[..2] {
        let path = format!("/v1/sessions/{id}/spaces/{}", space["id"].as_str().unwrap());
        call(&g, "PUT", &path, Value::Null, 200, Some("session")).await;
    }
    let council = |index: usize| format!("/v1/sessions/{}/council", ids[index]);
    let path = format!("{}/entries", council(0));
    let forbidden = json!({"content":"Wrong group","activation_id":"act-0","ping":[ids[2]]});
    assert_eq!(
        call(&g, "POST", &path, forbidden, 409, None).await["error"]["type"],
        "invalid-recipient"
    );
    let request = json!({"content":"Use the first part?","activation_id":"act-0","ping":[ids[1]],"reply_required":true,"idempotency_key":"ask"});
    let entry = call(
        &g,
        "POST",
        &path,
        request.clone(),
        200,
        Some("council_entry"),
    )
    .await;
    assert_eq!(entry["replies"][0]["state"], "pending");
    assert_eq!(
        entry["source_ref"]["scope"],
        json!({"turn":1,"iter":2,"next_form":1})
    );
    assert_eq!(
        call(&g, "POST", &path, request, 200, Some("council_entry")).await,
        entry
    );
    let target = format!("{}/entries", council(1));
    let reply = call(
        &g,
        "POST",
        &target,
        json!({"content":"Yes.","activation_id":"act-1","reply_to":entry["entry_id"]}),
        200,
        Some("council_entry"),
    )
    .await;
    assert_eq!(reply["thread_id"], entry["entry_id"]);
    let same = format!("{path}/{}", entry["entry_id"]);
    let answered = call(&g, "GET", &same, Value::Null, 200, Some("council_entry")).await;
    assert_eq!(answered["replies"][0]["reply_entry_id"], reply["entry_id"]);
    let other = format!("{}/entries/{}", council(2), entry["entry_id"]);
    assert_eq!(
        call(&g, "GET", &other, Value::Null, 409, None).await["error"]["type"],
        "no-space"
    );
    call(
        &g,
        "GET",
        &format!("{}/threads", council(0)),
        Value::Null,
        200,
        Some("council_thread_page"),
    )
    .await;
    call(
        &g,
        "POST",
        &format!("{}/changed", council(0)),
        json!({}),
        200,
        Some("council_watch_task"),
    )
    .await;
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn cache_warm_cost_is_durable_without_an_executable_iteration() {
    use crate::{
        events::NativeEvents,
        turns::{Execution, Factories, NativeTurns},
    };
    use vis_contract::provider::Pricing;
    use vis_engine::{
        driver::{Journal as _, Record, Run},
        queue::Turn,
        reducer::Outcome,
        transcript::{Step, text_message},
    };
    use vis_llm::{
        cache_warmer::{CacheWarmer, WarmCost},
        pricing,
    };
    use vis_llm_providers::canonical::{Role, Route, Usage};

    struct Rates;
    impl Factories for Rates {
        fn pricing(&self, _: &Route) -> Option<Pricing> {
            Some(Pricing {
                cache_read: Some(15625.0),
                cache_write: Some(31250.0),
                ..Pricing::new(62500.0, 15625.0)
            })
        }
        fn build<'a>(
            &'a self,
            _: &'a SessionFacts,
            _: &'a Turn,
            _: CacheWarmer,
        ) -> ApiFuture<'a, Execution> {
            unreachable!("This test supplies the run records.");
        }
    }

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let store = Arc::new(store);
    let clock = Arc::new(ManualClock::default());
    let events = Arc::new(NativeEvents::new(store.clone(), clock.clone()));
    let turns = NativeTurns::with_factories(store.clone(), events, clock.clone(), Arc::new(Rates));
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock,
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            routing: Arc::new(TestRouting),
            snapshots: Some(store.clone()),
            ..Default::default()
        },
    );
    let created = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":home.0}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = created["id"].as_str().unwrap().to_owned();
    let owner = sid.clone();
    let (turn_id, run_id) = store
        .call(move |w| {
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: owner,
                user_request: Some("Check the seed".into()),
                ..Default::default()
            })?;
            let state = w.db.turn_states(&turn)?.pop().unwrap().state_id;
            Ok((turn, state.into_string()))
        })
        .await
        .unwrap();
    let run = Arc::new(Run {
        session_id: sid.clone(),
        turn_id: turn_id.clone(),
        run_id,
    });
    let route = Route {
        provider: "test".into(),
        model: "test-model".into(),
    };
    let usage = Usage {
        input: 2,
        output: 1,
        cache_read: 1,
        cache_write: 1,
        ..Usage::default()
    };
    let warmer = turns.warmer(&sid);
    warmer.restore_costs(vec![WarmCost {
        started_at: 2,
        route: route.clone(),
        cost: pricing::price(&Rates.pricing(&route).unwrap(), &usage),
        usage,
    }]);
    let mut assistant = text_message(Role::Assistant, "Done.");
    assistant.origin = Some(route.clone().into());
    turns
        .write(
            &run,
            Record::Step(Box::new(Step {
                position: 1,
                turn_position: Some(1),
                result_delta: None,
                duration_ms: None,
                model_duration_ms: None,
                no_output_text: None,
                assistant,
                generated_images: vec![],
                assistant_prose: None,
                forms: vec![],
                usage: Some(Usage {
                    input: 2,
                    ..Usage::default()
                }),
                selected_route: Some(route),
                model_fallback: None,
                routing_trace: vec![],
                account: Some("acct-b".into()),
                input: vec![],
                follow_up: vec![],
                answer: None,
                presentation: None,
                error: None,
            })),
        )
        .await
        .unwrap();
    assert!(warmer.take_costs().is_empty());
    // A running turn already shows the step and the warm it carries.
    let live = store
        .saved_turn(sid.clone(), turn_id.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(
        (live.iteration_count, live.input_tokens, live.total_cost),
        (1, 2, 0.1875)
    );
    let content = vec![vis_contract::content::Block::Prose {
        id: "answer".into(),
        markdown: "Done.".into(),
    }];
    turns
        .write(
            &run,
            Record::End {
                outcome: Outcome {
                    status: vis_contract::turns::TurnSettledStatus::Completed,
                    content,
                    error: None,
                    iteration_count: 1,
                },
                completed_at: 1,
            },
        )
        .await
        .unwrap();
    let saved = store
        .saved_turn(sid.clone(), turn_id.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(saved.iteration_count, 1);
    assert_eq!(saved.total_cost, 0.1875);
    assert_eq!(saved.output_tokens, 0);
    // The turn row keeps the account it ran on, so the next turn stays on it.
    let last = store
        .session_last_route(sid.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(
        (last.model.as_str(), last.account.as_deref()),
        ("test-model", Some("acct-b"))
    );
    let path = format!("/v1/sessions/{sid}");
    let usage = call(
        &g,
        "GET",
        &format!("{path}/usage"),
        Value::Null,
        200,
        Some("session_usage"),
    )
    .await;
    assert_eq!(usage["usage"]["cost_usd"], 0.125);
    assert_eq!(
        usage["usage"]["health"]["cache_warms"],
        json!([{"created_at":2,"provider":"test","model":"test-model","cost_usd":0.0625,
        "tokens":{"input":2,"output":1,"cached":1,"cache_created":1}}])
    );
    let atif = call(
        &g,
        "GET",
        &format!("{path}/trajectory.json"),
        Value::Null,
        200,
        Some("session_atif"),
    )
    .await;
    let fixture: Value = serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../contract/fixtures/gateway-answers.json"
    )))
    .unwrap();
    assert_eq!(
        atif["steps"][1],
        fixture["answers"]["GET /v1/sessions/:sid/trajectory.json"]["steps"][1]
    );
    assert_eq!(atif["final_metrics"]["total_completion_tokens"], 0);
    assert_eq!(atif["final_metrics"]["total_cost_usd"], 0.1875);
    drop(g);
    drop(turns);
    drop(store);
    drop(worker);
}

#[tokio::test]
async fn a_routing_trace_goes_to_the_log_files_and_the_trace_reads_it_back() {
    use vis_engine::{
        driver::{Record, Run},
        transcript::{Step, text_message},
    };
    use vis_llm_providers::canonical::{Role, Route};

    let home = Shadow::new();
    let db = home.0.join("vis.mdb");
    let (store, opened, worker) =
        NativeStore::start(db.to_string_lossy().into_owned(), home.0.clone()).unwrap();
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
            sessions: Arc::new(crate::server::NativeSessionHost {
                logs: Some(home.0.join("logs")),
                ..Default::default()
            }),
            ..Default::default()
        },
    );
    let created = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":home.0}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = created["id"].as_str().unwrap().to_owned();
    let owner = sid.clone();
    let (turn_id, run_id) = store
        .call(move |w| {
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: owner,
                user_request: Some("Check the route".into()),
                ..Default::default()
            })?;
            let state = w.db.turn_states(&turn)?.pop().unwrap().state_id;
            Ok((turn, state))
        })
        .await
        .unwrap();
    let route = |model: &str| Route {
        provider: "test".into(),
        model: model.into(),
    };
    let mut assistant = text_message(Role::Assistant, "Done.");
    assistant.origin = Some(route("second").into());
    let switch = RoutingEvent {
        kind: RoutingKind::ProviderFallback,
        reason: RoutingReason::RateLimitBudgetExhausted,
        status: Nullable::Value(429),
        from_provider: Some("test".into()),
        from_model: "first".into(),
        to_provider: Some("test".into()),
        to_model: "second".into(),
        at_ms: Some(5),
        error: Some("Too many requests".into()),
        elapsed_ms: None,
        category: None,
    };
    let run = Run {
        session_id: sid.clone(),
        turn_id: turn_id.clone(),
        run_id: run_id.into_string(),
    };
    let step = Step {
        position: 1,
        turn_position: Some(1),
        result_delta: None,
        duration_ms: None,
        model_duration_ms: None,
        no_output_text: None,
        assistant,
        generated_images: vec![],
        assistant_prose: None,
        forms: vec![],
        usage: None,
        selected_route: Some(route("first")),
        model_fallback: None,
        routing_trace: vec![switch],
        account: None,
        input: vec![],
        follow_up: vec![],
        answer: None,
        presentation: None,
        error: None,
    };
    let (saved, _, _) = store
        .turn_record(
            run.into(),
            Record::Step(Box::new(step)),
            None,
            None,
            None,
            None,
        )
        .await
        .unwrap();
    assert!(saved);
    let files = db::logs::routing_files(&home.0.join("logs"), &sid);
    assert_eq!(files.len(), 1);
    let line: Value =
        serde_json::from_str(std::fs::read_to_string(&files[0]).unwrap().trim()).unwrap();
    assert_eq!(line["turn_id"], turn_id);
    let id = line["event"]["event/id"].as_str().unwrap();
    let event = json!({"event/type":"llm.routing/provider-fallback",
        "reason":"rate-limit-budget-exhausted","status":429,"from-provider":"test",
        "from-model":"first","to-provider":"test","to-model":"second","at-ms":5,
        "error":"Too many requests","event/id":id});
    assert_eq!(line["event"].to_string(), event.to_string());
    // No byte of the trace is in the database or its write-ahead log.
    for name in ["store.db", "store.db-wal"] {
        let bytes = std::fs::read(db.join(name)).unwrap_or_default();
        assert!(
            !bytes.windows(17).any(|w| w == b"Too many requests"),
            "{name}"
        );
    }
    let transcript = format!("/v1/sessions/{sid}/transcript");
    let page = call(&g, "GET", &transcript, Value::Null, 200, Some("transcript")).await;
    let row = &page["turns"][0];
    assert_eq!(row["is_llm_fallback"], true);
    assert_eq!(row["llm_routing_trace"][0]["error"], "Too many requests");
    let shell = home.0.join(format!("logs/2026-12-07/shell/{sid}/1.log"));
    // read_session puts the routing failure on its iteration, read from the log files.
    let history = call(
        &g,
        "GET",
        &format!("/v1/sessions/{sid}/history?turn=1"),
        Value::Null,
        200,
        Some("session_history"),
    )
    .await;
    let routing = &history["turns"][0]["iterations"][0]["routing"];
    assert_eq!(routing[0]["error"], "Too many requests", "{history}");
    // Log maintenance can delete the file: the turn keeps its routing summary.
    std::fs::remove_dir_all(home.0.join("logs")).unwrap();
    let page = call(&g, "GET", &transcript, Value::Null, 200, Some("transcript")).await;
    let row = &page["turns"][0];
    assert_eq!(row["llm_routing_trace"], Value::Null);
    assert_eq!(row["llm_selected"]["model"], "first");
    assert_eq!(row["llm_actual"]["model"], "second");
    // Deleting the session deletes its logs at once.
    std::fs::create_dir_all(shell.parent().unwrap()).unwrap();
    std::fs::write(&shell, "line\n").unwrap();
    let other = home.0.join("logs/2026-12-07/shell/other-session/1.log");
    std::fs::create_dir_all(other.parent().unwrap()).unwrap();
    std::fs::write(&other, "line\n").unwrap();
    call(
        &g,
        "DELETE",
        &format!("/v1/sessions/{sid}"),
        Value::Null,
        204,
        None,
    )
    .await;
    assert!(!shell.exists());
    assert!(db::logs::routing_files(&home.0.join("logs"), &sid).is_empty());
    assert!(other.exists());
    drop(g);
    drop(store);
    worker.join().unwrap();
}

/// An earlier Vis saved only the model calls of a turn.
#[tokio::test]
async fn old_rows_read_as_steps_with_revision_1_and_their_stored_state() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (sid, turn) = store
        .call(|w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/work".into(),
                ..Default::default()
            })?;
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })?;
            for call in [
                db::NewIteration {
                    thinking: Some("Look.".into()),
                    assistant_prose: Some("I will read it.".into()),
                    forms: vec![
                        StoredCall {
                            src: Some("read()".into()),
                            tool_name: Some("py".into()),
                            tool_call_id: Some("a".into()),
                            scope: Some("t1/i1/f1".into()),
                            stdout: Some("text".into()),
                            model_text: Some("for the model".into()),
                            duration_ms: Some(7),
                            ..StoredCall::default()
                        },
                        StoredCall {
                            src: Some("fail()".into()),
                            tool_name: Some("py".into()),
                            tool_call_id: Some("b".into()),
                            error: Some("No file.".into()),
                            ..StoredCall::default()
                        },
                    ],
                    ..Default::default()
                },
                db::NewIteration {
                    error: Some(vis_contract::steps::StepError::new("Provider stopped.")),
                    ..Default::default()
                },
            ] {
                w.db.iteration_append(&db::NewIteration {
                    turn_id: turn.clone(),
                    ..call
                })?;
            }
            Ok((sid, turn))
        })
        .await
        .unwrap();
    let read = StepRead::All;
    let found = store.turn_steps(sid, turn.clone(), read).await;
    let found = found.unwrap().unwrap();
    let (revisions, steps) = (found.revisions, json!(found.steps));
    assert_schema(
        "gateway",
        "turn_steps",
        &json!({"turn_id":turn,"revisions":revisions,"steps":steps}),
    );
    assert_eq!(
        json!(revisions),
        json!([
            {"id":format!("{turn}:1"),"position":1,"revision":1,"status":"done"},
            {"id":format!("{turn}:2"),"position":2,"revision":1,"status":"failed"}
        ])
    );
    assert_eq!(steps[0]["thinking"], "Look.");
    assert_eq!(steps[0]["assistant_prose"], "I will read it.");
    assert_eq!(
        steps[0]["blocks"],
        json!([
            {"id":format!("{turn}:1:0"),"index":0,"status":"done","scope":"t1/i1/f1",
                "tool_call_id":"a","duration_ms":7,"code":"read()","stdout":"text"},
            {"id":format!("{turn}:1:1"),"index":1,"status":"failed","tool_call_id":"b",
                "code":"fail()","error":"No file."}
        ])
    );
    drop(store);
    worker.join().unwrap();
}

// The gateway owns the run of each step. The trace and the transcript carry it, so a
// client never groups steps by a rule of its own.
#[tokio::test]
async fn the_trace_and_the_transcript_carry_the_run_of_each_step() {
    use vis_engine::{
        driver::{Record, Run},
        transcript::{Step, text_message},
    };
    use vis_llm_providers::canonical::Role;

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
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
    let created = call(
        &g,
        "POST",
        "/v1/sessions",
        json!({"root":home.0}),
        201,
        Some("session_created"),
    )
    .await;
    let sid = created["id"].as_str().unwrap().to_owned();
    let owner = sid.clone();
    let (turn_id, run_id) = store
        .call(move |w| {
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: owner,
                user_request: Some("Retry until it works".into()),
                ..Default::default()
            })?;
            let state = w.db.turn_states(&turn)?.pop().unwrap().state_id;
            Ok((turn, state))
        })
        .await
        .unwrap();
    let step = |position: u64, error: Option<&str>, prose: Option<&str>| Step {
        position,
        turn_position: Some(1),
        result_delta: None,
        duration_ms: None,
        model_duration_ms: None,
        no_output_text: None,
        assistant: text_message(Role::Assistant, ""),
        generated_images: vec![],
        assistant_prose: prose.map(Into::into),
        forms: vec![],
        usage: None,
        selected_route: None,
        model_fallback: None,
        routing_trace: vec![],
        account: None,
        input: vec![],
        follow_up: vec![],
        answer: None,
        presentation: None,
        error: error.map(Into::into),
    };
    for record in [
        step(1, Some("Provider timeout."), None),
        step(2, Some("Provider timeout."), None),
        step(3, None, None),
        step(4, None, Some("It works now.")),
        step(5, None, None),
    ] {
        let run = Run {
            session_id: sid.clone(),
            turn_id: turn_id.clone(),
            run_id: run_id.to_string(),
        };
        let (saved, _, _) = store
            .turn_record(
                run.into(),
                Record::Step(Box::new(record)),
                None,
                None,
                None,
                None,
            )
            .await
            .unwrap();
        assert!(saved);
    }
    let expected = json!([
        {"head": 1, "kind": "error", "error": {"message": "The step failed."}},
        {"head": 1, "kind": "error", "error": {"message": "The step failed."}},
        {"head": 3, "kind": "steps"},
        {"head": 4, "kind": "steps"},
        {"head": 4, "kind": "steps"}
    ]);
    let runs = |steps: &Value| {
        Value::Array(
            steps
                .as_array()
                .unwrap()
                .iter()
                .map(|step| step["run"].clone())
                .collect(),
        )
    };
    let trace = call(
        &g,
        "GET",
        &format!("/v1/sessions/{sid}/turns/{turn_id}/steps"),
        Value::Null,
        200,
        Some("turn_steps"),
    )
    .await;
    assert_eq!(runs(&trace["steps"]), expected, "{trace}");
    let transcript = call(
        &g,
        "GET",
        &format!("/v1/sessions/{sid}/transcript"),
        Value::Null,
        200,
        Some("transcript"),
    )
    .await;
    assert_eq!(runs(&transcript["turns"][0]["steps"]), expected);
    drop(g);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn show_attachment_reinspection_survives_store_restart() {
    use vis_engine::driver::{Invocation, Run};
    use vis_llm_providers::canonical::{Content, ToolCall};
    use vis_tools::Attachments;
    let home = Shadow::new();
    let path = home.0.join("images.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (run, id) = store.call(|w| {
        let session_id = w.db.session_create(&db::NewSession { root: "/images".into(), ..Default::default() })?;
        let turn_id = w.db.turn_create(&db::NewTurn { session_id: session_id.clone(), ..Default::default() })?;
        let run_id = w.db.turn_states(&turn_id)?[0].state_id.clone();
        w.db.iteration_append(&db::NewIteration { turn_id: turn_id.clone(), attachments: vec![db::NewAttachment {
            filename: Some("hidden.png".into()), media_type: "image/png".into(), audience: Some(AttachmentAudience::User),
            base64: Some("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAusB9Y9kiZsAAAAASUVORK5CYII=".into()),
            tool_call_id: Some("image".into()), ..Default::default()
        }], ..Default::default() })?;
        let id = w.db.session_attachments_meta(&session_id)?[0].attachment.info.id.clone();
        Ok((Run { session_id, turn_id, run_id: run_id.into_string() }, id))
    }).await.unwrap();
    let active = guest_files::Active::default();
    let files = guest_files::GuestFiles {
        store: store.clone(),
        active: active.clone(),
    };
    let call = Invocation {
        run: run.clone().into(),
        iteration: 2,
        index: 0,
        call: ToolCall {
            id: "show".into(),
            name: "python_execution".into(),
            input: Value::Null,
        },
        source: String::new(),
        provider: None,
    };
    let caller = vis_tools::Caller {
        session: run.session_id.clone(),
        namespace: vis_guest::Namespace("session".into()),
        call: Some(vis_contract::worker::CallId("show".into())),
    };
    assert!(
        store
            .replay_images(run.clone(), 2, Default::default())
            .await
            .unwrap()
            .parts()
            .next()
            .is_none()
    );
    tokio::task::spawn_blocking(move || {
        let _activation = active.begin(&call);
        let rows = files.rows(&caller, false).unwrap();
        assert!(rows.iter().any(|row| row.file().id == id));
        assert!(files.reinspect(&caller, &id).unwrap());
        assert!(files.reinspect(&caller, &id).unwrap());
    })
    .await
    .unwrap();
    let turn = run.turn_id.clone();
    store
        .call(move |w| {
            w.db.iteration_append(&db::NewIteration {
                turn_id: turn,
                ..Default::default()
            })
        })
        .await
        .unwrap();
    drop(store);
    worker.join().unwrap();
    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let replay = store
        .replay_images(run.clone(), 3, Default::default())
        .await
        .unwrap();
    assert_eq!(
        replay
            .parts()
            .filter(|p| matches!(p.content, Content::Image { .. }))
            .count(),
        1
    );
    let ctx = store
        .session_context(run.session_id)
        .await
        .unwrap()
        .unwrap();
    assert!(ctx.session_omitted_images.unwrap().items.is_empty());
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn utilization_uses_latest_measured_input_and_preserves_cache_details() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let cache = json!({"provider_id":"p", "model":"m", "is_fresh":true, "latest_age_ms":1,
        "fresh_for_ms":300000, "window_size":8, "sample_count":1, "cache_read_tokens":12});
    let expected_cache = cache.clone();
    let turn = store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/work".into(),
                ..Default::default()
            })?;
            let turn = w.db.turn_create(&db::NewTurn {
                session_id: sid,
                ..Default::default()
            })?;
            for (input, health) in [
                (10, json!({"model_input_limit":40})),
                (
                    25,
                    json!({"model_input_limit":100,"budget_tokens":90,"prompt_cache":cache}),
                ),
                (0, json!({"cache-warms":[{"cost-usd":0.01}]})),
            ] {
                w.db.iteration_append(&db::NewIteration {
                    turn_id: turn.clone(),
                    tokens: Some(db::Tokens {
                        input: Some(input),
                        ..Default::default()
                    }),
                    request_health: Some(serde_json::from_value(health)?),
                    ..Default::default()
                })?;
            }
            Ok(turn)
        })
        .await
        .unwrap();
    assert_eq!(
        json!(store.turn_measures(turn).await.unwrap().1),
        json!({
            "last_request_tokens":25,"turn_total_tokens":35,"auto_compress_above":90,
            "model_input_limit":100,"saturation":25,"headroom_tokens":75,"prompt_cache":expected_cache,
        })
    );
    drop(store);
    worker.join().unwrap();
}

/// The usage answer had the keys `created-at` and `cost-usd` of the stored row.
#[tokio::test]
async fn usage_answers_an_emergency_summary_with_the_keys_of_the_wire() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Arc::new(store);
    let sid = store
        .call(|w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/work".into(),
                ..Default::default()
            })?;
            let turn_id = w.db.turn_create(&db::NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })?;
            // The text that databases have.
            let health = r#"{"model_input_limit":100,"emergency_summaries":[{"cost-usd":0.0015,"created-at":7,"model":"m","provider":"p","tokens":{"input":400,"output":20}}]}"#;
            w.db.iteration_append(&db::NewIteration {
                turn_id,
                tokens: Some(db::Tokens {
                    input: Some(25),
                    ..Default::default()
                }),
                request_health: Some(serde_json::from_str(health)?),
                ..Default::default()
            })?;
            Ok(sid)
        })
        .await
        .unwrap();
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
            ..Default::default()
        },
    );
    let path = format!("/v1/sessions/{sid}/usage");
    let usage = call(&g, "GET", &path, Value::Null, 200, Some("session_usage")).await;
    assert_eq!(
        usage["usage"]["health"]["emergency_summaries"],
        json!([{"created_at":7,"provider":"p","model":"m","cost_usd":0.0015,
            "tokens":{"input":400,"output":20}}])
    );
    drop((g, store));
    worker.join().unwrap();
}

#[tokio::test]
async fn turn_reads_publish_scoped_authors_without_identity_details() {
    use vis_contract::turns::MessageAuthor;

    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let principal = "private-member-principal";
    let (first, second) = store
        .call(move |w| {
            let mut ids = Vec::new();
            for _ in 0..2 {
                let session_id = w.db.session_create(&db::NewSession {
                    root: "/author-fixture".into(),
                    ..Default::default()
                })?;
                let known = w.db.turn_create(&db::NewTurn {
                    session_id: session_id.clone(),
                    user_request: Some("Review the build.".into()),
                    author_person_id: Some(principal.into()),
                    ..Default::default()
                })?;
                w.db.turn_create(&db::NewTurn {
                    session_id: session_id.clone(),
                    user_request: Some("Check the logs.".into()),
                    ..Default::default()
                })?;
                ids.push((session_id, known));
            }
            Ok((ids.remove(0), ids.remove(0)))
        })
        .await
        .unwrap();
    let mut scoped = Vec::new();
    for (sid, turn) in [first, second] {
        let reads = store.session_turns(sid.clone()).await.unwrap();
        let direct = store
            .session_turn(sid.clone(), turn)
            .await
            .unwrap()
            .unwrap();
        let page = store
            .transcript(sid, TranscriptQuery::default())
            .await
            .unwrap();
        let author = direct.author.unwrap();
        assert_eq!(reads[0].author.as_ref(), Some(&author));
        assert_eq!(page.rows[0].turn.author.as_ref(), Some(&author));
        assert_eq!(page.rows[1].turn.author, Some(MessageAuthor::Unknown));
        let MessageAuthor::Member { label } = &author else {
            panic!("expected a known member");
        };
        assert_eq!(label.len(), 24);
        assert!(
            label
                .bytes()
                .all(|byte| matches!(byte, b'0'..=b'9' | b'a'..=b'f'))
        );
        assert!(!json!(page.rows[0].turn).to_string().contains(principal));
        scoped.push(author);
    }
    assert_ne!(scoped[0], scoped[1]);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn transcript_search_wire_is_scoped_and_paginated() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let sid = store
        .call(|w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/find-fixture".into(),
                ..Default::default()
            })?;
            let other = w.db.session_create(&db::NewSession {
                root: "/other-fixture".into(),
                ..Default::default()
            })?;
            for (root, id, request) in [
                (
                    &sid,
                    Some("aaaabbbb-cccc-4ddd-8eee-ffff00001111".into()),
                    "🌱 NEEDLE",
                ),
                (&sid, None, "needle in second turn"),
                (&other, None, "needle in another session"),
            ] {
                w.db.turn_create(&db::NewTurn {
                    id,
                    session_id: root.clone(),
                    user_request: Some(request.into()),
                    ..Default::default()
                })?;
            }
            Ok(sid)
        })
        .await
        .unwrap();
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(1_000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            ..Default::default()
        },
    );
    let path = format!("/v1/sessions/{sid}/transcript/search");
    let page = call(
        &g,
        "GET",
        &format!("{path}?q=needle&limit=1"),
        Value::Null,
        200,
        Some("transcript_search"),
    )
    .await;
    let fixtures: Value = serde_json::from_str(include_str!(
        "../../../../../contract/fixtures/gateway-answers.json"
    ))
    .unwrap();
    assert_eq!(
        page,
        fixtures["answers"]["GET /v1/sessions/:sid/transcript/search"]
    );
    let page = call(
        &g,
        "GET",
        &format!("{path}?q=needle&offset=1"),
        Value::Null,
        200,
        Some("transcript_search"),
    )
    .await;
    assert_eq!(page["hits"][0]["turn_position"], 1);
    assert!(page["next_offset"].is_null());
    let page = call(
        &g,
        "GET",
        &format!("{path}?q=NEEDLE&case=true"),
        Value::Null,
        200,
        Some("transcript_search"),
    )
    .await;
    assert_eq!(page["total"], 1);
    let page = call(
        &g,
        "GET",
        &format!("{path}?q=ne%2Bdle%7Csecond&regex=true"),
        Value::Null,
        200,
        Some("transcript_search"),
    )
    .await;
    assert_eq!(page["total"], 3);
    // Like VS Code, a pattern still being typed finds nothing; it is not an error.
    let page = call(
        &g,
        "GET",
        &format!("{path}?q=(&regex=true"),
        Value::Null,
        200,
        Some("transcript_search"),
    )
    .await;
    assert_eq!(page["total"], 0);
    call(
        &g,
        "GET",
        &format!("{path}?q=needle&case=yes"),
        Value::Null,
        400,
        Some("error_response"),
    )
    .await;
    call(
        &g,
        "GET",
        &format!("{path}?q=needle&offset=-1"),
        Value::Null,
        400,
        Some("error_response"),
    )
    .await;
    drop(g);
    drop(store);
    drop(worker);
}

/// A value that `vis.yml` reads from a reference is a secret of the session: the
/// model sees a marker, and the routes leave the name alone.
#[tokio::test]
async fn a_vis_yml_reference_is_a_config_secret_that_http_cannot_change() {
    use vis_gateway_core::secrets::Origin;
    let home = Shadow::new();
    let root = home.0.join("project");
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(
        root.join("vis.yml"),
        "jail:\n  enabled: true\nenvironment:\n  API_TOKEN:\n    dotenv: API_TOKEN\n",
    )
    .unwrap();
    std::fs::write(root.join(".env"), "API_TOKEN=s3cr3t-value-123\n").unwrap();
    let project = root.to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let sid = store
        .call(move |w| {
            w.db.session_create(&db::NewSession {
                root: project,
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::new(0)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store),
            ..Default::default()
        },
    );
    let path = format!("/v1/sessions/{sid}/secrets");
    let listed = call(&g, "GET", &path, Value::Null, 200, Some("secret_list")).await;
    let secrets = listed["secrets"].as_array().unwrap();
    assert_eq!(secrets.len(), 1);
    let info = &secrets[0];
    assert_eq!(
        (
            info["name"].clone(),
            info["kind"].clone(),
            info["source"].clone(),
            info["scope"].clone(),
            info["hosts"].clone(),
        ),
        (
            json!("API_TOKEN"),
            json!("config"),
            json!("config"),
            json!("session"),
            Value::Null
        )
    );
    assert!(info["created_at"].is_number(), "{listed}");
    assert!(!listed.to_string().contains("s3cr3t"), "{listed}");
    let refused = call(
        &g,
        "PUT",
        &format!("{path}/API_TOKEN"),
        json!({"value":"another-value-12345"}),
        409,
        None,
    )
    .await;
    assert_eq!(refused["error"]["type"], "secret-in-config", "{refused}");
    assert!(!refused.to_string().contains("s3cr3t"), "{refused}");
    let kept = call(
        &g,
        "DELETE",
        &format!("{path}/API_TOKEN"),
        Value::Null,
        409,
        None,
    )
    .await;
    assert_eq!(kept["error"]["type"], "secret-in-config", "{kept}");
    let masked = g
        .secrets_mask(&sid, "use s3cr3t-value-123 now", Origin::Request)
        .await
        .unwrap();
    assert_eq!(masked, "use [secret:API_TOKEN] now");
    assert_eq!(
        g.secrets().lock().value(&sid, "API_TOKEN"),
        Some("s3cr3t-value-123")
    );
    drop(g);
    worker.join().unwrap();
}

#[tokio::test]
async fn spoken_languages_survive_reopen_and_settings_edits() {
    use vis_inference::{LanguageCount, SpokenLanguageStore, SpokenLanguages};
    let spoken = |session: Option<&str>, counts: &[(&str, u64)]| SpokenLanguages {
        session: session.map(str::to_owned),
        counts: counts
            .iter()
            .map(|(code, count)| LanguageCount {
                code: (*code).into(),
                count: *count,
            })
            .collect(),
    };
    let home = Shadow::new();
    let path = home.0.join("language.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let id = store
        .call(|w| {
            w.db.session_create(&db::NewSession {
                root: "/greenhouse".into(),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let owner = SettingOwner::Session(id.clone());
    let before = store.settings_read(owner.clone()).await.unwrap();
    let writer = store.clone();
    let session = id.clone();
    tokio::task::spawn_blocking(move || {
        assert_eq!(writer.load_languages(&session), spoken(None, &[]));
        writer.save_language(&session, "pl");
        writer.save_language(&session, "pl");
        writer.save_language(&session, "en");
    })
    .await
    .unwrap();
    assert_eq!(store.settings_read(owner.clone()).await.unwrap(), before);
    let changes =
        SettingChanges::from([(vis_config::SESSION_SOURCES.into(), Some(json!(["global"])))]);
    let updated = store
        .settings_write(owner.clone(), before, changes)
        .await
        .unwrap();
    assert!(!updated.contains_key(DICTATION_LANGUAGE));
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    assert_eq!(store.settings_read(owner).await.unwrap(), updated);
    tokio::task::spawn_blocking(move || {
        let known = store.load_languages(&id);
        assert_eq!(known, spoken(Some("en"), &[("pl", 2), ("en", 1)]));
        store.save_language(&id, "en");
        assert_eq!(store.load_languages("other").usual(), None);
        store.save_language(&id, "en");
        let known = store.load_languages("other");
        assert_eq!(known, spoken(None, &[("en", 3), ("pl", 2)]));
        assert_eq!(known.usual(), Some("en"));
    })
    .await
    .unwrap();
    worker.join().unwrap();
}

/// A page has at most 256 KB of turns, so the store stops before it reads the turns that do not
/// fit. A client that goes back page by page must still see each turn once.
#[tokio::test]
async fn pages_of_long_turns_join_without_a_gap() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    assert_eq!(opened.await.unwrap(), Ok(()));
    let sid = store
        .session_create(NewSession::default())
        .await
        .unwrap()
        .facts
        .session
        .id;
    let session = sid.clone();
    // The sizes are in KB: some turns fit beside others, some pass the page or a step limit alone.
    let sizes: [&[usize]; 12] = [
        &[1],
        &[300],
        &[90, 90],
        &[2, 200, 3],
        &[],
        &[60],
        &[60],
        &[60, 1],
        &[1, 1, 1],
        &[130],
        &[40, 40, 40],
        &[5],
    ];
    let ids = store
        .call(move |w| {
            let mut ids = Vec::new();
            for steps in sizes {
                let turn = w.db.turn_create(&db::NewTurn {
                    session_id: session.clone(),
                    user_request: Some("Go on".into()),
                    ..Default::default()
                })?;
                for (position, size) in (1_u64..).zip(steps) {
                    let step = json!({"id": format!("{turn}:{position}"), "position": position,
                        "revision": 1, "status": "done", "blocks": [],
                        "thinking": "12345678".repeat(size * 128)});
                    let step = db::PackedStep::new(&StepRecord::read(step).unwrap())?;
                    assert!(w.db.step_put(&turn, None, &step)?);
                }
                ids.push(turn);
            }
            Ok(ids)
        })
        .await
        .unwrap();
    let query = |offset, limit, page_bytes| TranscriptQuery {
        offset,
        limit,
        step_limit: Some(StepLimit {
            steps: 16,
            bytes: 128 * 1024,
        }),
        page_bytes,
        attachments: TranscriptAttachments::Descriptors,
    };
    let whole = store
        .transcript(sid.clone(), query(None, None, None))
        .await
        .unwrap();
    assert_eq!(whole.rows.len(), ids.len());
    let mut seen = Vec::new();
    let mut end = 12_i64;
    let mut pages = 0;
    while end > 0 {
        let start = (end - 24).max(0);
        let query = query(Some(start), Some(end - start), Some(256 * 1024));
        let page = store.transcript(sid.clone(), query).await.unwrap();
        assert_eq!(page.total, 12);
        assert_eq!(page.offset + page.rows.len() as i64, end);
        assert!(page.offset < end, "each page has a turn");
        seen.splice(0..0, page.rows);
        end = page.offset;
        pages += 1;
    }
    assert!(pages > 1, "one page took everything");
    let turns = |rows: &[StoredTurn]| rows.iter().map(|row| json!(row.turn)).collect::<Vec<_>>();
    assert_eq!(turns(&seen), turns(&whole.rows));
    let steps: Vec<_> = seen.iter().map(|row| row.turn.steps.len()).collect();
    assert_eq!(steps, [1, 0, 1, 1, 0, 1, 1, 2, 3, 0, 3, 1]);
    drop(store);
    worker.join().unwrap();
}
