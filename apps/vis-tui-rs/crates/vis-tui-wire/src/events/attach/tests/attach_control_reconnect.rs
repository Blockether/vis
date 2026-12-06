use super::*;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Outcome {
    Status(u16),
    Lost,
    NoSnapshot,
    Missing,
}

fn accepted(missing: &[&str]) -> Control {
    Control::Accepted(missing.iter().map(|sid| (*sid).to_owned()).collect())
}

fn snapshot(feed: &mut Feed, held: &mut Held, id: u64, seq: u64) -> Stamp {
    let Some(Signal::Session { stamp, .. }) = feed.frame(
        json!({"type":"session.attached", "session_id":SID,"attach_id":id,"epoch":"example","seq":seq,"reset":false,"missed":[],"turn":null}), held,
    ) else { panic!("expected a snapshot"); };
    feed.acknowledge(
        Ack {
            session: SID.into(),
            stamp,
            seq: Some(seq),
            resume: ResumeStatus::Ready,
        },
        held,
    );
    stamp
}

// The Clojure client matrix crosses the prior generation, the reply,
// and the number of failures. Use synthetic time; never sleep here.
fn failure_run(prior: bool, outcome: Outcome, failures: Option<usize>) {
    let start = Instant::now();
    let mut now = start;
    let mut feed = Feed::new(1, 2);
    let mut held = Held::new();
    let wanted = [tab(SID, 1)];
    feed.observe(&wanted, &mut held, now);
    if prior {
        let plan = feed.plan_at(&wanted, &held, now);
        snapshot(&mut feed, &mut held, plan.attach.unwrap()[0].attach_id, 10);
        feed.remote.get_mut(SID).unwrap().retry = Some(now);
    }
    let mut posts = Vec::new();
    let mut failed = 0;
    let mut opens = 1_u32;
    let mut not_live = false;
    loop {
        let plan = feed.plan_at(&wanted, &held, now);
        let entries = plan.attach.as_ref().unwrap();
        assert_eq!(entries.len(), 1);
        let id = entries[0].attach_id;
        assert!(!posts.contains(&(feed.generation, id)));
        if let Some((stream, prior_id)) = posts.last()
            && *stream == feed.generation
        {
            assert!(id > *prior_id);
        }
        posts.push((feed.generation, id));
        if Some(failed) == failures {
            let stamp = snapshot(&mut feed, &mut held, id, 99);
            assert_eq!(stamp.attach, id);
            assert_eq!(feed.due(false, false), None);
            assert!(feed.remote[SID].live);
            assert_eq!(feed.remote[SID].failures, 0);
            break;
        }
        failed += 1;
        let expected_stop = matches!(outcome, Outcome::Status(401 | 403 | 426) | Outcome::Missing);
        let clean = matches!(outcome, Outcome::Status(400 | 409 | 413));
        let mut signals = Vec::new();
        let reopen = match outcome {
            Outcome::NoSnapshot => {
                assert!(feed.finish(&plan, accepted(&[]), now).is_empty());
                now = feed.due(false, false).unwrap();
                feed.expire(now, &mut signals)
            }
            Outcome::Status(404) => {
                signals.push(Signal::Disconnected);
                true
            }
            Outcome::Status(status @ (401 | 403 | 426)) => {
                let message = blocked(StatusCode::from_u16(status).unwrap()).unwrap();
                assert!(message.contains(if status == 426 {
                    "Update"
                } else {
                    "authentication"
                }));
                assert_eq!(feed.due(false, true), None);
                false
            }
            _ => {
                let result = match outcome {
                    Outcome::Missing => accepted(&[SID]),
                    _ if clean => Control::Failed(Failure::Refused),
                    _ => Control::Failed(Failure::Unknown),
                };
                signals = feed.finish(&plan, result, now);
                false
            }
        };
        not_live |= signals
            .iter()
            .any(|s| matches!(s, Signal::NotLive(_) | Signal::Disconnected));
        if expected_stop {
            if outcome == Outcome::Missing {
                assert_eq!(signals, [Signal::Missing(tab(SID, 1))]);
                assert_eq!(feed.due(false, false), None);
            }
            assert_eq!((posts.len(), opens), (1, 1));
            return;
        }
        if prior && clean {
            let seq = 10 + failed as u64;
            assert!(feed.remote[SID].live);
            assert!(signals.is_empty());
            assert!(matches!(
                feed.frame(
                    json!({"type":"turn.started", "session_id":SID, "seq":seq}),
                    &mut held
                ),
                Some(Signal::Session { .. })
            ));
        }
        if reopen {
            now += backoff(opens.saturating_sub(1));
            opens += 1;
            feed = Feed::new(feed.generation + 1, 2);
            feed.observe(&wanted, &mut held, now);
        } else {
            assert!(feed.plan_at(&wanted, &held, now).attach.unwrap().is_empty());
            now = feed.due(false, false).expect("wanted watch has a due time");
        }
        if failures.is_none() && now - start >= Duration::from_secs(120) {
            assert!((1..=28).contains(&(opens - u32::from(reopen))));
            assert!((1..=84).contains(&posts.len()));
            assert!(not_live || (prior && clean));
            return;
        }
    }
    assert_eq!(posts.len(), failed + 1);
    assert_eq!(
        opens as usize,
        match outcome {
            Outcome::Status(404) => failed + 1,
            Outcome::NoSnapshot => 1 + failed / 3,
            _ => 1,
        }
    );
    assert_eq!(
        not_live,
        !(prior && matches!(outcome, Outcome::Status(400 | 409 | 413)))
    );
}

macro_rules! cases {
    ($prior:literal, $outcome:expr, $one:ident, $three:ident, $six:ident, $permanent:ident) => {
        #[test]
        fn $one() {
            failure_run($prior, $outcome, Some(1));
        }
        #[test]
        fn $three() {
            failure_run($prior, $outcome, Some(3));
        }
        #[test]
        fn $six() {
            failure_run($prior, $outcome, Some(6));
        }
        #[test]
        fn $permanent() {
            failure_run($prior, $outcome, None);
        }
    };
}
cases!(
    false,
    Outcome::Status(400),
    initial_http_400_1,
    initial_http_400_3,
    initial_http_400_6,
    initial_http_400_permanent
);
cases!(
    false,
    Outcome::Status(409),
    initial_http_409_1,
    initial_http_409_3,
    initial_http_409_6,
    initial_http_409_permanent
);
cases!(
    false,
    Outcome::Status(413),
    initial_http_413_1,
    initial_http_413_3,
    initial_http_413_6,
    initial_http_413_permanent
);
cases!(
    false,
    Outcome::Status(404),
    initial_http_404_1,
    initial_http_404_3,
    initial_http_404_6,
    initial_http_404_permanent
);
cases!(
    false,
    Outcome::Status(500),
    initial_http_500_1,
    initial_http_500_3,
    initial_http_500_6,
    initial_http_500_permanent
);
cases!(
    false,
    Outcome::Status(504),
    initial_http_504_1,
    initial_http_504_3,
    initial_http_504_6,
    initial_http_504_permanent
);
cases!(
    false,
    Outcome::Status(401),
    initial_http_401_1,
    initial_http_401_3,
    initial_http_401_6,
    initial_http_401_permanent
);
cases!(
    false,
    Outcome::Status(403),
    initial_http_403_1,
    initial_http_403_3,
    initial_http_403_6,
    initial_http_403_permanent
);
cases!(
    false,
    Outcome::Status(426),
    initial_http_426_1,
    initial_http_426_3,
    initial_http_426_6,
    initial_http_426_permanent
);
cases!(
    false,
    Outcome::Lost,
    initial_lost_1,
    initial_lost_3,
    initial_lost_6,
    initial_lost_permanent
);
cases!(
    false,
    Outcome::NoSnapshot,
    initial_no_snapshot_1,
    initial_no_snapshot_3,
    initial_no_snapshot_6,
    initial_no_snapshot_permanent
);
cases!(
    false,
    Outcome::Missing,
    initial_missing_1,
    initial_missing_3,
    initial_missing_6,
    initial_missing_permanent
);
cases!(
    true,
    Outcome::Status(400),
    prior_http_400_1,
    prior_http_400_3,
    prior_http_400_6,
    prior_http_400_permanent
);
cases!(
    true,
    Outcome::Status(409),
    prior_http_409_1,
    prior_http_409_3,
    prior_http_409_6,
    prior_http_409_permanent
);
cases!(
    true,
    Outcome::Status(413),
    prior_http_413_1,
    prior_http_413_3,
    prior_http_413_6,
    prior_http_413_permanent
);
cases!(
    true,
    Outcome::Status(404),
    prior_http_404_1,
    prior_http_404_3,
    prior_http_404_6,
    prior_http_404_permanent
);
cases!(
    true,
    Outcome::Status(500),
    prior_http_500_1,
    prior_http_500_3,
    prior_http_500_6,
    prior_http_500_permanent
);
cases!(
    true,
    Outcome::Status(504),
    prior_http_504_1,
    prior_http_504_3,
    prior_http_504_6,
    prior_http_504_permanent
);
cases!(
    true,
    Outcome::Status(401),
    prior_http_401_1,
    prior_http_401_3,
    prior_http_401_6,
    prior_http_401_permanent
);
cases!(
    true,
    Outcome::Status(403),
    prior_http_403_1,
    prior_http_403_3,
    prior_http_403_6,
    prior_http_403_permanent
);
cases!(
    true,
    Outcome::Status(426),
    prior_http_426_1,
    prior_http_426_3,
    prior_http_426_6,
    prior_http_426_permanent
);
cases!(
    true,
    Outcome::Lost,
    prior_lost_1,
    prior_lost_3,
    prior_lost_6,
    prior_lost_permanent
);
cases!(
    true,
    Outcome::NoSnapshot,
    prior_no_snapshot_1,
    prior_no_snapshot_3,
    prior_no_snapshot_6,
    prior_no_snapshot_permanent
);
cases!(
    true,
    Outcome::Missing,
    prior_missing_1,
    prior_missing_3,
    prior_missing_6,
    prior_missing_permanent
);

fn plan_ids(plan: &AttachRequest) -> Vec<&str> {
    plan.attach
        .iter()
        .flatten()
        .map(|e| e.session_id.as_str())
        .collect()
}

#[test]
fn attaches_a_new_sibling_despite_permanent_failure_of_the_first_batch_entry() {
    let mut feed = Feed::new(1, 2);
    let mut held = Held::new();
    let now = Instant::now();
    let wanted = [tab(SID, 1), tab(OTHER, 2)];
    feed.observe(&wanted, &mut held, now);
    let batch = feed.plan_at(&wanted, &held, now);
    assert_eq!(plan_ids(&batch), [SID, OTHER]);
    assert_eq!(
        feed.finish(&batch, Control::Failed(Failure::Unknown), now),
        [Signal::NotLive(tab(SID, 1)), Signal::NotLive(tab(OTHER, 2))]
    );
    let due = now + backoff(0);
    for _ in 0..2 {
        let plan = feed.plan_at(&wanted, &held, due);
        assert_eq!(plan_ids(&plan).len(), 1);
        if plan_ids(&plan) == [SID] {
            feed.finish(&plan, Control::Failed(Failure::Unknown), due);
        } else {
            let id = plan.attach.as_ref().unwrap()[0].attach_id;
            assert!(feed.frame(json!({"type":"session.attached", "session_id":OTHER,"attach_id":id,"epoch":"example","seq":20,"reset":true,"turn":null}), &mut held).is_some());
            // A response lost after the successful snapshot cannot undo it.
            assert!(
                feed.finish(&plan, Control::Failed(Failure::Unknown), due)
                    .is_empty()
            );
        }
    }
    assert!(feed.remote[OTHER].live);
    assert!(feed.remote[SID].retry.is_some());
    assert!(matches!(
        feed.frame(
            json!({"type":"turn.started", "session_id":OTHER,"seq":21}),
            &mut held
        ),
        Some(Signal::Session { .. })
    ));
}

#[test]
fn a_late_snapshot_is_a_generation_boundary_and_does_not_move_the_applied_cursor() {
    let mut feed = Feed::new(1, 1);
    let mut held = Held::new();
    let mut now = Instant::now();
    let wanted = [tab(SID, 1)];
    feed.observe(&wanted, &mut held, now);
    feed.plan_at(&wanted, &held, now);
    let stamp = snapshot(&mut feed, &mut held, 1, 10);
    feed.remote.get_mut(SID).unwrap().retry = Some(now);
    let replace = feed.plan_at(&wanted, &held, now);
    feed.finish(&replace, Control::Failed(Failure::Unknown), now);
    assert!(
        feed.frame(
            json!({"type":"turn.started", "session_id":SID,"seq":11}),
            &mut held
        )
        .is_some()
    );
    now = feed.due(false, false).unwrap();
    let next = feed.plan_at(&wanted, &held, now);
    assert_eq!(next.attach.unwrap()[0].after, Some(10)); // 11 was delivered, not applied.
    let late = json!({"type":"session.attached", "session_id":SID,"attach_id":2,"epoch":"example","seq":11,"reset":false,"missed":[],"turn":null});
    assert_eq!(
        feed.frame(late, &mut held),
        Some(Signal::NotLive(tab(SID, 1)))
    );
    assert!(
        feed.frame(
            json!({"type":"turn.started", "session_id":SID,"seq":12}),
            &mut held
        )
        .is_none()
    );
    feed.acknowledge(
        Ack {
            session: SID.into(),
            stamp,
            seq: Some(12),
            resume: ResumeStatus::Unchanged,
        },
        &mut held,
    );
    assert_eq!(held[&(SID.into(), 1)].seq, Some(10));
    let Some(Signal::Session { frame, .. }) = feed.frame(json!({"type":"session.attached", "session_id":SID,"attach_id":3,"epoch":"example","seq":12,"reset":false,"turn":null,"missed":[{"seq":10},{"seq":11},{"seq":12}]}), &mut held) else { panic!("the newest snapshot did not apply"); };
    assert_eq!(frame["missed"], json!([{"seq":11},{"seq":12}]));
}

#[test]
fn later_snapshot_cancels_the_timeout_retry_before_its_post() {
    let mut feed = Feed::new(1, 1);
    let mut held = Held::new();
    let started = Instant::now();
    let wanted = [tab(SID, 1)];
    feed.observe(&wanted, &mut held, started);
    let plan = feed.plan_at(&wanted, &held, started);
    assert_eq!(
        feed.due(true, false),
        Some(started + Duration::from_secs(70))
    );
    feed.finish(
        &plan,
        Control::Failed(Failure::Timeout),
        started + OPEN_WAIT,
    );
    let due = started + Duration::from_secs(120);
    assert_eq!(feed.due(false, false), Some(due));
    let earlier = started + Duration::from_secs(90);
    assert!(plan_ids(&feed.plan_at(&wanted, &held, earlier)).is_empty());
    snapshot(&mut feed, &mut held, 1, 10);
    assert!(plan_ids(&feed.plan_at(&wanted, &held, due)).is_empty());
    assert!(feed.due(false, false).is_none());
}

#[test]
fn services_a_recent_watch_or_retires_it_with_an_idempotent_detach() {
    for limit in [1, 2] {
        let mut feed = Feed::new(1, limit);
        let mut held = Held::new();
        let started = Instant::now();
        let mut wanted = [tab(SID, 1), tab(OTHER, 2)];
        feed.observe(&wanted, &mut held, started);
        let prior = feed.plan_at(&wanted, &held, started);
        feed.finish(&prior, Control::Failed(Failure::Unknown), started);
        wanted.reverse();
        feed.observe(&wanted, &mut held, started);
        if limit == 1 {
            let detach = feed.plan_at(&wanted, &held, started);
            assert_eq!(detach.detach.as_ref().unwrap().as_slice(), [SID]);
            assert!(feed.remote[SID].retry.is_none());
            feed.finish(&detach, Control::Failed(Failure::Unknown), started);
            let later = started + backoff(0);
            let detach = feed.plan_at(&wanted, &held, later);
            assert_eq!(detach.detach.as_ref().unwrap().as_slice(), [SID]);
            assert!(plan_ids(&detach).is_empty());
            feed.finish(&detach, accepted(&[]), later);
            let retry = feed.plan_at(&wanted, &held, later);
            assert_eq!(plan_ids(&retry), [OTHER]);
            feed.observe(&wanted, &mut held, later);
            assert!(!feed.remote.contains_key(SID));
        } else {
            let later = started + backoff(0);
            for _ in 0..2 {
                let plan = feed.plan_at(&wanted, &held, later);
                assert_eq!(plan_ids(&plan).len(), 1);
                assert!(plan.detach.unwrap().is_empty());
            }
            assert!(feed.remote[SID].attempt.is_some());
            assert!(feed.remote[OTHER].attempt.is_some());
        }
    }
}

#[test]
fn receiving_an_elision_blocks_resume_before_the_reducer_can_acknowledge_it() {
    let mut feed = Feed::new(1, 1);
    let mut held = Held::new();
    let wanted = [tab(SID, 1)];
    feed.plan(&wanted, &mut held);
    let stamp = snapshot(&mut feed, &mut held, 1, 10);
    feed.frame(
        json!({"type":"event.elided", "event_type":"turn.queued", "session_id":SID,"seq":11}),
        &mut held,
    );
    let proof = |seq| Ack {
        session: SID.into(),
        stamp,
        seq: Some(seq),
        resume: ResumeStatus::Ready,
    };
    feed.acknowledge(proof(10), &mut held);
    let cold = Feed::new(2, 1).plan(&wanted, &mut held);
    assert_eq!(cold.attach.unwrap()[0].after, None);
    feed.acknowledge(proof(11), &mut held);
    let warm = Feed::new(2, 1).plan(&wanted, &mut held);
    assert_eq!(warm.attach.unwrap()[0].after, Some(11));
}

#[test]
fn proof_cancels_a_cleanly_refused_repair_but_not_an_unknown_registration() {
    for failure in [Failure::Refused, Failure::Unknown] {
        let mut feed = Feed::new(1, 1);
        let mut held = Held::new();
        let wanted = [tab(SID, 1)];
        feed.plan(&wanted, &mut held);
        let stamp = snapshot(&mut feed, &mut held, 1, 10);
        feed.acknowledge(
            Ack {
                session: SID.into(),
                stamp,
                seq: Some(10),
                resume: ResumeStatus::Recover,
            },
            &mut held,
        );
        let due = feed.due(false, false).unwrap();
        let plan = feed.plan_at(&wanted, &held, due);
        assert_eq!(plan.attach.as_ref().unwrap()[0].after, None);
        feed.finish(&plan, Control::Failed(failure), due);
        feed.acknowledge(
            Ack {
                session: SID.into(),
                stamp,
                seq: Some(10),
                resume: ResumeStatus::Ready,
            },
            &mut held,
        );
        assert_eq!(feed.due(false, false).is_none(), failure.refused());
    }
}
