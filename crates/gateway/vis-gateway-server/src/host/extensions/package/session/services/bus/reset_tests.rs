use super::*;

#[tokio::test(flavor = "current_thread")]
async fn reset_fences_queued_call_owned_requests() {
    tokio::task::LocalSet::new()
        .run_until(async {
            use vis_gateway_core::{
                Config, Ports,
                ports::Readiness,
                testing::{CountedIds, InlineSpawner, ManualClock},
            };
            let gateway = Arc::new(Gateway::new(
                Config::default(),
                Ports {
                    clock: Arc::new(ManualClock::default()),
                    random: Arc::new(CountedIds::default()),
                    spawner: Arc::new(InlineSpawner),
                },
                Readiness::Ready,
            ));
            let bus = Bus::start(
                Arc::downgrade(&gateway),
                "test".into(),
                "peer".into(),
                Some("session".into()),
                false,
                ExtensionShell::default(),
            );
            let cancel = CallbackCancel::default();
            let enqueue = || {
                let (reply, result) = oneshot::channel();
                bus.send
                    .send(Event::Call(Request {
                        door: Door::ContextDetached,
                        call: Some(CallId("call".into())),
                        payload: Value::Null,
                        closed: cancel.weak_flag(),
                        generation: Arc::downgrade(&bus.peer_closed.lock().unwrap()),
                        cancel: cancel.clone(),
                        reply,
                    }))
                    .unwrap();
                result
            };
            let old = enqueue();
            bus.reset();
            assert!(old.await.is_err());
            assert!(matches!(
                enqueue().await.unwrap(),
                HostResult::Value {
                    value: Value::Bool(false)
                }
            ));
            crate::server::stop_detached().await;
        })
        .await;
}
