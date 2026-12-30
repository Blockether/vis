use super::{behavior_tests::*, *};
use vis_gateway_core::turns::{CopyFile, Handoff, Query, Sharing};

async fn enqueue_share(h: &Harness, sid: &str, request: &str, consent: Arc<Consent>) -> String {
    enqueue_shared(h, sid, request, Sharing::direct("space".into(), consent)).await
}

async fn enqueue_shared(h: &Harness, sid: &str, request: &str, sharing: Sharing) -> String {
    let id = NativeRandom.uuid().unwrap();
    let facts = h.store.session_get(sid.into()).await.unwrap().unwrap();
    let state = h.turns.session(sid);
    let mut slot = Session::lock_settled(&state).await;
    // As the gateway does. Else the next read takes the queue of the store, and the turn is lost.
    h.turns.load(&mut slot, sid).await.unwrap();
    let mut queue = slot.queue.clone();
    let accepted = queue
        .submit(Admission {
            turn_id: id.clone(),
            now: h.turns.wall_ms(),
            input: Submission {
                request: request.into(),
                sharing: Some(sharing),
                ..Default::default()
            },
            previews: Default::default(),
        })
        .unwrap();
    h.turns
        .transition(&mut slot, queue, accepted.effects, &facts, state.clone())
        .await
        .unwrap();
    id
}

#[test]
fn shared_publication_closes_the_interrupt_window() {
    let mut slot = Session::new("session");
    let consent = Arc::new(Consent(AtomicBool::new(true)));
    slot.queue
        .submit(Admission {
            turn_id: "question".into(),
            now: 1,
            input: Submission {
                request: "Question".into(),
                sharing: Some(Sharing::new("room".into(), 1, consent)),
                ..Default::default()
            },
            previews: Default::default(),
        })
        .unwrap();
    let cancel = Arc::new(Cancel::default());
    slot.live = Some(("question".into(), cancel.clone()));
    assert_eq!(slot.interruptible("room"), Some("question"));
    assert_eq!(slot.interruptible("other"), None);
    assert!(!slot.shared_settling(Some("question")));
    // The driver closes cancellation before saving Record::End.
    slot.settling = Some(Arc::default());
    assert!(slot.shared_settling(Some("question")));
    assert!(!slot.shared_settling(Some("other")));
    assert_eq!(slot.interruptible("room"), None);
    slot.settling = None;
    cancel.stop();
    assert_eq!(slot.interruptible("room"), None);
}

struct Consent(AtomicBool);

impl Handoff for Consent {
    fn guarded(&self, work: &mut dyn FnMut()) {
        if self.0.load(Ordering::SeqCst) {
            work();
        }
    }

    fn publish(&self, _: String, _: Vec<CopyFile>) -> vis_codec::future::BoxFuture<'_, ()> {
        panic!("a rejected turn cannot publish");
    }
}

async fn rejected_share_drains_queue(revoked: bool) {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.hold("first reply");
    script.reply("next reply");
    // Scripted uses the default build_shared failure when consent is current.
    let h = Harness::start(
        &home,
        Scripted {
            script: script.clone(),
            titles: false,
        },
        "{}",
    )
    .await;
    let sid = h.session(Some("Original title")).await;
    h.submit(&sid, json!({"request": "first owner request"}))
        .await;
    h.until(async || !script.calls.lock().is_empty()).await;

    let consent = Arc::new(Consent(AtomicBool::new(true)));
    let shared_id = enqueue_share(&h, &sid, "/rename Not the owner", consent.clone()).await;
    let next = h
        .submit(&sid, json!({"request": "next owner request"}))
        .await;
    let next: vis_contract::turns::Turn = serde_json::from_value(next).unwrap();
    assert_eq!(next.status, Status::Queued);
    if revoked {
        consent.0.store(false, Ordering::SeqCst);
    }
    script.release.notify_one();

    tokio::time::timeout(
        std::time::Duration::from_secs(5),
        h.until(async || status(&h, &sid, next.turn_id.as_str()).await == "completed"),
    )
    .await
    .expect("the rejected share must not strand the next owner turn");
    let stored = h
        .store
        .session_turn(sid.clone(), shared_id)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(stored.status, Status::Failed);
    assert_eq!(stored.iteration_count, Some(0));
    assert_eq!(script.calls.lock().len(), 2);
    assert_eq!(title(&h, &sid).await, "Original title");
    h.stop().await;
}

#[tokio::test]
async fn a_full_queue_refuses_shared_requests_without_storing_secrets() {
    use vis_gateway_core::turns::Query;

    let home = Home::new();
    let script = Arc::<Script>::default();
    script.hold("first reply");
    let h = Harness::start(
        &home,
        Scripted {
            script: script.clone(),
            titles: false,
        },
        "jail:\n  enabled: true\n",
    )
    .await;
    let sid = h.session(Some("Original title")).await;
    h.submit(&sid, json!({"request": "first owner request"}))
        .await;
    h.until(async || !script.calls.lock().is_empty()).await;
    let consent = Arc::new(Consent(AtomicBool::new(true)));
    for _ in 0..MEMBER_QUEUE {
        enqueue_share(&h, &sid, "queued", consent.clone()).await;
    }
    let session = h.store.session_get(sid.clone()).await.unwrap().unwrap();
    for sharing in [
        Sharing::direct("space".into(), consent.clone()),
        Sharing::new("space".into(), 1, consent.clone()),
    ] {
        let error = h
            .turns
            .execute(Call {
                op: Operation::Submit(Box::new(Submission {
                    request: "DB_PASSWORD=Tr0ub4dor&3x".into(),
                    sharing: Some(sharing),
                    ..Default::default()
                })),
                session: session.clone(),
                turn_id: String::new(),
                query: Query {
                    author_person_id: Some("participant".into()),
                    ..Default::default()
                },
            })
            .await
            .expect_err("full queue");
        assert_eq!(error.status, 429);
        assert!(h.store.secret_rows(sid.clone()).await.unwrap().is_empty());
        assert!(h.gateway.secrets().lock().list(&sid).is_empty());
    }
    script.release.notify_one();
    h.stop().await;
}

#[tokio::test]
async fn shared_build_failure_does_not_strand_owner_queue() {
    rejected_share_drains_queue(false).await;
}

#[tokio::test]
async fn revoked_shared_turn_does_not_strand_owner_queue() {
    rejected_share_drains_queue(true).await;
}

struct SharedScript {
    scripted: Scripted,
    reject_owner: Arc<AtomicBool>,
}

impl Factories for SharedScript {
    fn pricing(&self, route: &canonical::Route) -> Option<Pricing> {
        self.scripted.pricing(route)
    }

    fn build<'a>(
        &'a self,
        facts: &'a SessionFacts,
        turn: &'a Turn,
        warmer: CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        if self.reject_owner.load(Ordering::SeqCst) {
            return Box::pin(async { Err(queue_unavailable()) });
        }
        self.scripted.build(facts, turn, warmer)
    }

    fn build_shared<'a>(
        &'a self,
        facts: &'a SessionFacts,
        turn: &'a mut Turn,
        warmer: CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        self.scripted.build(facts, turn, warmer)
    }
}

async fn start_shared(home: &Home, script: Arc<Script>) -> Harness {
    start_shared_with(home, script, Arc::default()).await
}

async fn start_shared_with(
    home: &Home,
    script: Arc<Script>,
    reject_owner: Arc<AtomicBool>,
) -> Harness {
    Harness::start_with(
        home,
        SharedScript {
            scripted: Scripted {
                script,
                titles: false,
            },
            reject_owner,
        },
        "{}",
        |_| {
            let services = vis_gateway_core::services::Services::default();
            (services.routing, services.providers)
        },
    )
    .await
}

#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(crate) async fn assert_queued_sharing_completes(
    sharing: Sharing,
    before_launch: impl FnOnce(),
) {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.hold("Owner reply");
    script.reply("Shared reply");
    let h = start_shared(&home, script.clone()).await;
    let sid = h.session(Some("Original title")).await;
    h.submit(&sid, json!({"request": "Owner request"})).await;
    let timeout = std::time::Duration::from_secs(5);
    tokio::time::timeout(timeout, h.until(async || !script.calls.lock().is_empty()))
        .await
        .unwrap();
    let session = h.store.session_get(sid.clone()).await.unwrap().unwrap();
    let mut sharing = sharing;
    let request = "Shared request";
    if sharing.message.is_none() {
        sharing.set_request_fingerprint(request);
    }
    let submit = async || {
        let response = h
            .turns
            .execute(Call {
                op: Operation::Submit(Box::new(Submission {
                    request: request.into(),
                    idempotency_key: Some("shared-queue-retry".into()),
                    sharing: Some(sharing.clone()),
                    ..Default::default()
                })),
                session: session.clone(),
                turn_id: String::new(),
                query: vis_gateway_core::turns::Query {
                    author_person_id: Some("participant".into()),
                    ..Default::default()
                },
            })
            .await
            .unwrap();
        let vis_gateway_core::Body::Bytes(body) = response.body else {
            panic!("expected a turn receipt");
        };
        serde_json::from_slice::<vis_contract::turns::Turn>(&body).unwrap()
    };
    let accepted = submit().await;
    assert_eq!(accepted.status, Status::Queued);
    before_launch();
    script.release.notify_one();
    let id = accepted.turn_id.to_string();
    tokio::time::timeout(
        timeout,
        h.until(async || {
            h.store
                .session_turn(sid.clone(), id.clone())
                .await
                .unwrap()
                .is_some_and(|turn| is_settled(turn.status))
        }),
    )
    .await
    .unwrap();
    let replayed = submit().await;
    assert_eq!(replayed.turn_id, accepted.turn_id);
    assert_eq!(replayed.status, Status::Completed);
    assert_eq!(script.calls.lock().len(), 2);
    h.stop().await;
}

#[derive(Default)]
pub(super) struct SharedCompletion {
    pub(super) stored: Notify,
    pub(super) resume: Notify,
}

#[derive(Default)]
struct Publication {
    live: Lock<bool>,
    messages: Lock<Vec<String>>,
}

impl Handoff for Publication {
    fn guarded(&self, work: &mut dyn FnMut()) {
        let live = self.live.lock();
        if *live {
            work();
        }
    }

    fn publish(&self, text: String, files: Vec<CopyFile>) -> vis_codec::future::BoxFuture<'_, ()> {
        self.guarded(&mut || {
            assert!(files.is_empty());
            self.messages.lock().push(text.clone());
        });
        Box::pin(std::future::ready(()))
    }
}

#[tokio::test]
async fn mention_uploads_reach_the_guarded_provider_as_user_parts() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.reply("Shared reply");
    let h = start_shared(&home, script.clone()).await;
    let sid = h.session(Some("Original title")).await;
    let session = h.store.session_get(sid.clone()).await.unwrap().unwrap();
    let file = |name: &str, media: &str, bytes: &[u8]| RequestFile {
        filename: Some(name.into()),
        media_type: Some(media.into()),
        base64: Some(vis_contract::base64::base64_encode(bytes)),
        ..Default::default()
    };
    let png = crate::image_fit::tests::png(10, 10);
    let pdf = b"%PDF-1.4";
    h.turns
        .execute(Call {
            op: Operation::Submit(Box::new(Submission {
                request: "See the attached files.".into(),
                sharing: Some(Sharing::new(
                    "space".into(),
                    1,
                    Arc::new(Publication {
                        live: Lock::new(true),
                        ..Default::default()
                    }),
                )),
                attachments: vec![
                    file("note.txt", "text/plain", b"public note"),
                    file("sample.pdf", "application/pdf", pdf),
                    file("sample.png", "image/png", &png),
                ],
                ..Default::default()
            })),
            session,
            turn_id: String::new(),
            query: Query {
                author_person_id: Some("participant".into()),
                ..Query::default()
            },
        })
        .await
        .unwrap();
    tokio::time::timeout(
        std::time::Duration::from_secs(5),
        h.until(async || !script.calls.lock().is_empty()),
    )
    .await
    .unwrap();
    {
        let calls = script.calls.lock();
        let request = &calls[0].request;
        let user = request.messages.last().unwrap();
        assert_eq!(user.role, Role::User);
        assert!(user.parts.iter().any(|part| matches!(&part.content,
            canonical::Content::Text { text } if text == "Space attachment: note.txt\n\npublic note"
        )));
        assert!(user.parts.iter().any(|part| matches!(&part.content,
            canonical::Content::Document { name, media_type, data }
                if name == "sample.pdf" && media_type == "application/pdf"
                    && data.as_ref() == vis_contract::base64::base64_encode(pdf)
        )));
        assert!(user.parts.iter().any(|part| matches!(&part.content,
            canonical::Content::Image { url, .. } if url.starts_with("data:image/png;base64,")
        )));
    }
    h.stop().await;
}

#[tokio::test]
async fn shared_interrupt_ack_does_not_depend_on_rewriting_the_queue() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.hold("Shared reply");
    let h = start_shared(&home, script.clone()).await;
    let sid = h.session(Some("Original title")).await;
    let consent = Arc::new(Consent(AtomicBool::new(true)));
    h.turns
        .load(&mut *h.turns.session(&sid).lock().await, &sid)
        .await
        .unwrap();
    let id = enqueue_share(&h, &sid, "Shared request", consent.clone()).await;
    tokio::time::timeout(
        std::time::Duration::from_secs(5),
        h.until(async || !script.calls.lock().is_empty()),
    )
    .await
    .unwrap();
    let session = h.store.session_get(sid.clone()).await.unwrap().unwrap();
    h.turns.0.refuse_queue_rewrite.store(true, Ordering::SeqCst);
    let result = h
        .turns
        .execute(Call {
            op: Operation::Interrupt(Sharing::direct("space".into(), consent)),
            session,
            turn_id: id,
            query: Default::default(),
        })
        .await;
    h.turns
        .0
        .refuse_queue_rewrite
        .store(false, Ordering::SeqCst);
    script.release.notify_one();
    assert_eq!(result.unwrap().status, 202);
    h.stop().await;
}

#[tokio::test]
async fn orderly_drain_allows_only_current_publication_after_completed() {
    use std::{
        future::Future,
        task::{Context, Waker},
        time::Duration,
    };

    for revoke in [false, true] {
        let home = Home::new();
        let script = Arc::<Script>::default();
        script.steps.lock().push_back(super::behavior_tests::Step {
            text: r#"{"text":"Selected answer"}"#.into(),
            space_reply: true,
            ..Default::default()
        });
        let h = start_shared(&home, script).await;
        let sid = h.session(Some("Original title")).await;
        let publication = Arc::new(Publication {
            live: Lock::new(true),
            ..Default::default()
        });
        let pause = Arc::<SharedCompletion>::default();
        h.turns.0.shared_completion.set(Some(pause.clone()));
        let sharing = Sharing::new("space".into(), 1, publication.clone());
        let id = enqueue_shared(&h, &sid, "Shared request", sharing).await;
        let timeout = Duration::from_secs(5);
        tokio::time::timeout(timeout, pause.stored.notified())
            .await
            .unwrap();
        let stored = h
            .store
            .session_turn(sid.clone(), id)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(stored.status, Status::Completed);
        assert!(
            h.store
                .pending_turns()
                .await
                .unwrap()
                .turns
                .iter()
                .any(|row| row.session_id == sid && row.owner == h.turns.0.owner),
            "successor could take the queue during publication"
        );
        assert!(
            h.turns
                .interruptible(&sid, "space")
                .await
                .unwrap()
                .is_none()
        );
        assert!(publication.messages.lock().is_empty());

        let mut drain = Box::pin(h.turns.drain_turns(0, 5_000));
        // Force phase runs on the first poll. The grace phase must still wait for the run.
        assert!(
            drain
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending()
        );
        if revoke {
            publication.live.set(false);
        }
        pause.resume.notify_one();
        let result = tokio::time::timeout(timeout, drain).await.unwrap().unwrap();
        assert_eq!((result.running, result.parked), (0, 0));
        let expected: &[&str] = if revoke { &[] } else { &["Selected answer"] };
        assert_eq!(publication.messages.lock().as_slice(), expected);
        assert_eq!(result.forced, 0);
        assert!(
            !h.store
                .pending_turns()
                .await
                .unwrap()
                .turns
                .iter()
                .any(|row| row.session_id == sid)
        );
        h.stop().await;
    }
}

#[tokio::test]
async fn shared_settlement_survives_owner_prepare_failure() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.hold("Shared reply");
    script.reply("Owner reply");
    let reject_owner = Arc::new(AtomicBool::new(true));
    let h = start_shared_with(&home, script.clone(), reject_owner.clone()).await;
    let sid = h.session(Some("Session")).await;
    let state = h.turns.session(&sid);
    h.turns.load(&mut *state.lock().await, &sid).await.unwrap();
    let consent = Arc::new(Consent(AtomicBool::new(true)));
    let shared_id = enqueue_share(&h, &sid, "Shared request", consent).await;
    h.until(async || script.calls.lock().len() == 1).await;
    let next = h.submit(&sid, json!({"request": "Owner request"})).await;
    let next: vis_contract::turns::Turn = serde_json::from_value(next).unwrap();
    assert_eq!(next.status, Status::Queued);
    script.release.notify_one();

    wait_for_shared_settlement(&h, &sid, &shared_id).await;
    let pending = h.store.pending_turns().await.unwrap();
    assert!(
        !pending.turns.iter().any(|row| row.turn_id == shared_id),
        "the shared checkpoint must be removed"
    );
    let mut rows = pending.turns.iter().filter(|row| row.session_id == sid);
    let queued = rows.next().expect("the owner request survives");
    assert_eq!(queued.kind, vis_store::PendingKind::Queued);
    assert_eq!(queued.turn_id, next.turn_id.as_str());
    assert!(rows.next().is_none());
    assert_eq!(script.calls.lock().len(), 1);

    reject_owner.store(false, Ordering::SeqCst);
    let facts = h.store.session_get(sid.clone()).await.unwrap().unwrap();
    h.turns
        .execute(Call {
            op: Operation::Drain,
            session: facts,
            turn_id: String::new(),
            query: Default::default(),
        })
        .await
        .unwrap();
    h.until(async || status(&h, &sid, next.turn_id.as_str()).await == "completed")
        .await;
    assert_eq!(script.calls.lock().len(), 2);
    h.stop().await;
}

async fn wait_for_shared_settlement(h: &Harness, sid: &str, id: &str) {
    h.until(async || status(h, sid, id).await == "completed")
        .await;
    let state = h.turns.session(sid);
    let _slot = Session::lock_settled(&state).await;
}

#[tokio::test]
async fn shared_work_preserves_the_pending_owner_prediction() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.reply("Shared reply");
    let h = start_shared(&home, script).await;
    let sid = h.session(Some("Original title")).await;
    let task = tokio::spawn(std::future::pending::<()>());
    let state = h.turns.session(&sid);
    state.lock().await.prediction = Some(task.abort_handle());
    let consent = Arc::new(Consent(AtomicBool::new(true)));
    let id = enqueue_share(&h, &sid, "Shared request", consent).await;
    wait_for_shared_settlement(&h, &sid, &id).await;
    assert!(state.lock().await.prediction.is_some());
    task.abort();
    h.stop().await;
}

#[tokio::test]
async fn shared_turn_does_not_create_an_owner_warmer() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.reply("Shared reply");
    let h = start_shared(&home, script).await;
    let sid = h.session(Some("Original title")).await;
    let consent = Arc::new(Consent(AtomicBool::new(true)));

    let shared = enqueue_share(&h, &sid, "Shared request", consent).await;
    wait_for_shared_settlement(&h, &sid, &shared).await;

    assert!(!h.host.sampled.load(Ordering::SeqCst));
    assert!(!h.turns.0.warmers.lock().contains_key(&sid));
    h.stop().await;
}

#[tokio::test]
async fn shared_usage_leaves_owner_warm_costs_for_the_next_owner_turn() {
    use vis_store::{IterationStore as _, TurnStore as _};

    let home = Home::new();
    let script = Arc::<Script>::default();
    let rates = Pricing::new(5.0, 15.0);
    script.rates.set(Some(rates.clone()));
    script.measured.set(Some(47));
    script.reply("Shared reply");
    script.reply("Owner reply");
    let h = start_shared(&home, script).await;
    let sid = h.session(Some("Original title")).await;
    let warm_usage = canonical::Usage {
        input: 100,
        ..Default::default()
    };
    h.turns.warmer(&sid).restore_costs(vec![WarmCost {
        started_at: 1,
        route: canonical::Route {
            provider: "test".into(),
            model: "test-model".into(),
        },
        cost: cost::price(&rates, &warm_usage),
        usage: warm_usage,
    }]);
    let consent = Arc::new(Consent(AtomicBool::new(true)));

    let shared = enqueue_share(&h, &sid, "Shared request", consent).await;
    wait_for_shared_settlement(&h, &sid, &shared).await;
    let owner: vis_contract::turns::Turn =
        serde_json::from_value(h.submit(&sid, json!({"request": "Owner request"})).await).unwrap();
    h.until(async || status(&h, &sid, owner.turn_id.as_str()).await == "completed")
        .await;

    let db = home.db();
    for (id, expected_input, warm_count) in
        [(shared.as_str(), 47., 0), (owner.turn_id.as_str(), 147., 1)]
    {
        let turn = db.session_turn(&sid, id).unwrap().unwrap();
        assert!((turn.total_cost - expected_input * 0.000005).abs() < 1e-9);
        let steps = db.turn_iterations(id, Default::default()).unwrap();
        let [step] = steps.as_slice() else {
            panic!("expected one recorded model call");
        };
        let warms = step
            .request_health
            .as_ref()
            .map_or(0, |health| health.cache_warms.len());
        assert_eq!(warms, warm_count);
    }
    h.stop().await;
}

#[tokio::test]
async fn shared_settlement_leaves_the_owner_council_wait_marker() {
    let home = Home::new();
    let script = Arc::<Script>::default();
    script.reply("Shared reply");
    let h = start_shared(&home, script).await;
    let sid = h.session(Some("Original title")).await;
    // The marker is what Council checks between polls for a human reply.
    let owner = NativeRandom.uuid().unwrap();
    h.turns
        .0
        .suspended
        .lock()
        .insert(sid.clone(), owner.clone());
    let consent = Arc::new(Consent(AtomicBool::new(true)));

    let shared = enqueue_share(&h, &sid, "Shared request", consent).await;
    wait_for_shared_settlement(&h, &sid, &shared).await;

    assert!(h.turns.waits_for_person(&sid));
    assert!(h.turns.is_suspended(&sid, &owner));
    h.stop().await;
}

#[tokio::test]
async fn shared_replies_do_not_change_owner_cache_affinity_or_pressure() {
    use vis_store::{IterationStore as _, TurnStore as _};

    let home = Home::new();
    let script = Arc::<Script>::default();
    script.rates.set(Some(Pricing::new(5.0, 15.0)));
    script.measured.set(Some(80));
    script.reply("Owner reply");
    let h = start_shared(&home, script.clone()).await;
    let sid = h.session(Some("Original title")).await;
    let owner: vis_contract::turns::Turn =
        serde_json::from_value(h.submit(&sid, json!({"request": "Owner request"})).await).unwrap();
    h.until(async || status(&h, &sid, owner.turn_id.as_str()).await == "completed")
        .await;
    let before = h.store.session_utilization(sid.clone()).await.unwrap();
    assert_eq!(
        before
            .as_ref()
            .and_then(|row| row.latest_measured_input_tokens),
        Some(80)
    );

    let consent = Arc::new(Consent(AtomicBool::new(true)));
    for (count, question) in [
        (47_u32, "First shared request"),
        (57, "Second shared request"),
    ] {
        script.measured.set(Some(u64::from(count)));
        script.reply("Shared reply");
        let id = enqueue_share(&h, &sid, question, consent.clone()).await;
        h.until(async || status(&h, &sid, &id).await == "completed")
            .await;
        let db = home.db();
        let turn = db.session_turn(&sid, &id).unwrap().unwrap();
        assert!((turn.total_cost - f64::from(count) * 0.000005).abs() < 1e-9);
        let steps = db.turn_iterations(&id, Default::default()).unwrap();
        let [step] = steps.as_slice() else {
            panic!("expected one recorded model call")
        };
        assert_eq!(step.input_tokens, i64::from(count));
        assert!(step.prompt_cache_reusable_tokens.is_none());
        assert!(step.prompt_cache_continuity.is_none());
        assert!(
            step.request_health
                .as_ref()
                .is_none_or(|health| health.prompt_cache.is_none())
        );
    }
    let after = h.store.session_utilization(sid.clone()).await.unwrap();
    h.stop().await;

    let calls = script.calls.lock();
    let [owner, first, second] = calls.as_slice() else {
        panic!("expected one owner call and two guarded shared calls");
    };
    assert!(owner.request.cache_key.is_some());
    assert!(first.request.cache_key.is_some());
    assert!(second.request.cache_key.is_some());
    assert_ne!(first.request.cache_key, owner.request.cache_key);
    assert_ne!(second.request.cache_key, first.request.cache_key);
    assert!(first.cache.is_none());
    assert!(second.cache.is_none());
    assert_eq!(after, before);
}
