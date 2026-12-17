//! The bridge queues synchronously and checks scope at dispatch, not enqueue.
//! Probe the scope at enqueue too, but submit even a stale ticket to test refusal.
use super::*;
use vis_testkit::schedules::{Outcome, REVOCATION, Step, Trace};

struct Paused {
    started: mpsc::UnboundedSender<CallbackCancel>,
    release: SyncMutex<std::sync::mpsc::Receiver<()>>,
}

impl HostCalls for Paused {
    fn call(&self, _: HostRequest, cancel: CallbackCancel) -> Result<HostResult, HostFailure> {
        self.started.send(cancel).map_err(|_| HostFailure)?;
        self.release
            .lock()
            .unwrap()
            .recv_timeout(Duration::from_secs(3))
            .map_err(|_| HostFailure)?;
        Ok(HostResult::Value {
            value: json!("late"),
        })
    }
}

async fn replay(trace: Trace, cancel: bool) {
    let (gw, _, _) = gateway();
    let (started, mut running) = mpsc::unbounded_channel();
    let (release, held) = std::sync::mpsc::channel();
    let (bridge, scope, catalog) = setup(
        &gw,
        Arc::new(Paused {
            started,
            release: SyncMutex::new(held),
        }),
    );
    scope.set(Some(EvalScope {
        ticket: TICKET,
        block: CallId("block".into()),
        catalog: Rc::new(catalog),
        current: Rc::new(|| true),
    }));
    let (tx, mut rx) = mpsc::unbounded_channel();
    let mut flag = None;
    for (step, expected) in trace {
        match step {
            Step::Queue => {
                assert_eq!(scope.get(TICKET).is_ok(), expected == Outcome::Allow);
                send(&bridge, &tx, 1, "session.show", json!({"path":"slow"}));
            }
            Step::Dispatch if expected == Outcome::Allow => {
                flag = Some(running.recv().await.unwrap());
            }
            Step::Dispatch => {
                assert_eq!(finish(&mut rx).await.1.unwrap_err().status, 409);
                assert!(running.try_recv().is_err());
            }
            Step::Revoke => {
                scope.set(None);
                assert_eq!(flag.is_some(), expected == Outcome::Cancel);
                if let Some(token) = &flag {
                    // Scope loss and explicit transport cancellation are distinct.
                    if cancel {
                        bridge.cancel(TICKET, 1);
                    }
                    assert_eq!(token.is_cancelled(), cancel);
                }
            }
            Step::Finish => {
                if flag.take().is_some() {
                    release.send(()).unwrap();
                    if !cancel {
                        let (id, result) = finish(&mut rx).await;
                        assert_eq!(id, 1);
                        if expected == Outcome::Allow {
                            assert_eq!(result.unwrap(), json!("late"));
                        } else {
                            assert_eq!(result.unwrap_err().status, 409);
                        }
                    }
                } else {
                    assert_eq!(expected, Outcome::Withhold);
                }
            }
            _ => panic!("not a callback schedule"),
        }
    }
    drop(tx);
    // Wait for the reply handle to drop. An empty queue alone proves nothing.
    while let Some(event) = rx.recv().await {
        assert!(
            matches!(event, Event::Park(..)),
            "unexpected reply: {event:?}"
        );
    }
    assert!(bridge.pending.lock().unwrap().is_empty());
}

#[tokio::test]
async fn replay_callback_revocation() {
    tokio::task::LocalSet::new()
        .run_until(async {
            for trace in REVOCATION {
                for cancel in [false, true] {
                    if cancel && !trace.contains(&(Step::Revoke, Outcome::Cancel)) {
                        continue;
                    }
                    tokio::time::timeout(Duration::from_secs(5), replay(trace, cancel))
                        .await
                        .expect("callback barrier timed out");
                }
            }
        })
        .await;
}
