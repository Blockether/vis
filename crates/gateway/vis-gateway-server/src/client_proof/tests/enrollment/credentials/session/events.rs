use super::*;
use crate::client_proof::sse::session::{Attachment, Live};
use std::{future::poll_fn, sync::Arc, task::Poll, time::Duration};
use tokio::{io::AsyncReadExt, net::UnixStream};
use vis_events::Kind::{SessionGoalUpdated, SessionTitleUpdated};

struct Clock;
impl vis_events::StreamClock for Clock {
    fn wall_ms(&self) -> u64 {
        100
    }
    fn sleep(&self, _: u64) -> vis_events::Sleep {
        Box::pin(std::future::pending())
    }
}

async fn frame(
    mut send: std::pin::Pin<&mut impl Future<Output = Result<(), Invalid>>>,
    reader: &mut UnixStream,
    expected: &str,
) {
    assert!(
        poll_fn(|cx| Poll::Ready(send.as_mut().poll(cx)))
            .await
            .is_pending()
    );
    let mut buf = [0; 4096];
    let n = reader.read(&mut buf).await.unwrap();
    let text = std::str::from_utf8(&buf[..n]).unwrap();
    assert!(text.contains(expected), "{text}");
    assert!(!text.contains("foreign"));
    assert!(!text.contains("CANARY"));
}

#[tokio::test]
async fn session_stream_isolation() {
    tokio::time::timeout(Duration::from_secs(15), exercise())
        .await
        .unwrap();
}
async fn exercise() {
    let (_, db_dir) = crate::host::runtime::scratch::create("vis-owned-").unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let owner = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let member = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    fs::write(db_dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&db_dir).unwrap();
    let mut registry = host(&gateway);
    let a = enroll(&mut db, &mut registry, &owner, 5);
    let b = target(&member, Surface::Native);
    assert!(restore_approval(&db, b, &member, &registry).is_err());
    let e = Enrollment::issue(b, [9; 32], &member, &registry).unwrap();
    let human = sign(&e, b.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&e, b.client, 9, Purpose::ClientProof);
    e.finish(b, &member, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &owner, 5, 0, None);
    let second = restart::login(&auth, &member, 9, 0, None);
    let path = db_dir.join("sessions");
    let store = SqliteStore::open(&path).unwrap();
    let pin_dir = db_dir.join("pins");
    use std::os::unix::fs::DirBuilderExt;
    fs::DirBuilder::new().mode(0o700).create(&pin_dir).unwrap();
    let pins = Live::open(&pin_dir, a.gateway).unwrap();
    for t in [a, b] {
        pins.provision(&store, t.human).unwrap();
    }

    let input = NewSession {
        root: db_dir.to_str().unwrap().into(),
        title: Some("Private".into()),
        ..Default::default()
    };
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    let sid = sessions.create(&first, a, &owner, &input).unwrap();
    let sibling = sessions.create(&first, a, &owner, &input).unwrap();
    let other = sessions
        .create(
            &second,
            b,
            &member,
            &NewSession {
                title: Some("foreign".into()),
                ..input
            },
        )
        .unwrap();

    let clock = Arc::new(Clock);
    assert!(
        sessions
            .attach(&second, b, &member, &sid, &pins, clock.clone())
            .is_err()
    );
    let feed = sessions
        .attach(&first, a, &owner, &sid, &pins, clock.clone())
        .unwrap();
    let foreign = sessions
        .attach(&second, b, &member, &other, &pins, clock.clone())
        .unwrap();
    store
        .session_set_model_pref(
            &sid,
            Some("PROVIDER_CANARY"),
            Some("MODEL_CANARY"),
            Some("ACCOUNT_CANARY"),
        )
        .unwrap();
    use vis_events::Kind::{ProviderLimitsChanged, SessionModelUpdated, StepUpdated};
    for kind in [ProviderLimitsChanged, StepUpdated, SessionModelUpdated] {
        assert!(feed.publish(&owner, kind).is_err());
    }
    feed.publish(&owner, SessionTitleUpdated).unwrap();
    foreign.publish(&member, SessionTitleUpdated).unwrap();
    let publish = |title| {
        assert!(store.session_update_title(&sid, Some(title)).unwrap());
        feed.publish(&owner, SessionTitleUpdated).unwrap();
    };
    publish("second");
    let goals = sessions
        .attach(&first, a, &owner, &sibling, &pins, clock.clone())
        .unwrap();
    goals.publish(&owner, SessionGoalUpdated).unwrap();
    assert!(
        goals
            .publish(&owner, vis_events::Kind::SessionDeleted)
            .is_err()
    );
    for invalid in [
        [(&feed, 0), (&foreign, 0)],
        [(&feed, 0), (&feed, 1)],
        [(&feed, 0), (&goals, u64::MAX)],
    ] {
        let (writer, mut reader) = UnixStream::pair().unwrap();
        assert!(
            Attachment::serve_many(&invalid, a, &owner, first.ticket(), writer)
                .await
                .is_err()
        );
        assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    }
    let (writer, mut reader) = UnixStream::pair().unwrap();
    assert!(
        feed.serve(b, &member, second.ticket(), 0, writer)
            .await
            .is_err()
    );
    assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    let (writer, mut reader) = UnixStream::pair().unwrap();
    writer.writable().await.unwrap();
    let mut send = Box::pin(feed.serve(a, &owner, first.ticket(), 1, writer));
    frame(send.as_mut(), &mut reader, "subscription.ready").await;
    frame(send.as_mut(), &mut reader, "second").await;
    foreign.publish(&member, SessionTitleUpdated).unwrap();
    publish("live");
    frame(send.as_mut(), &mut reader, "live").await;
    // Detach one watch before its cached frames drain. A still valid sibling
    // must not keep the old connection alive.
    {
        let retiring = sessions
            .attach(&first, a, &owner, &sibling, &pins, clock.clone())
            .unwrap();
        retiring.publish(&owner, SessionGoalUpdated).unwrap();
        let (writer, mut rx) = UnixStream::pair().unwrap();
        writer.writable().await.unwrap();
        let watches = [(&retiring, 0), (&feed, 0)];
        let mut old = Box::pin(Attachment::serve_many(
            &watches,
            a,
            &owner,
            first.ticket(),
            writer,
        ));
        frame(old.as_mut(), &mut rx, "subscription.ready").await;
        retiring.detach();
        assert!(old.await.is_err());
        assert_eq!(rx.read(&mut [0]).await.unwrap(), 0);
        assert!(retiring.publish(&owner, SessionGoalUpdated).is_err());
        let (writer, mut rx) = UnixStream::pair().unwrap();
        assert!(
            retiring
                .serve(a, &owner, first.ticket(), 0, writer)
                .await
                .is_err()
        );
        assert_eq!(rx.read(&mut [0]).await.unwrap(), 0);
    }
    let (multi, mut rx) = UnixStream::pair().unwrap();
    multi.writable().await.unwrap();
    let watches = [(&feed, 2), (&goals, 0)];
    let mut batch = Box::pin(Attachment::serve_many(
        &watches,
        a,
        &owner,
        first.ticket(),
        multi,
    ));
    for expected in [
        "subscription.ready",
        "subscription.ready",
        "live",
        "session.goal_updated",
    ] {
        frame(batch.as_mut(), &mut rx, expected).await;
    }
    goals.publish(&owner, SessionGoalUpdated).unwrap();
    frame(batch.as_mut(), &mut rx, "session.goal_updated").await;
    publish("queued");
    pins.revoke(a.human);
    assert!(feed.publish(&owner, SessionTitleUpdated).is_err());
    assert!(batch.await.is_err());
    assert_eq!(rx.read(&mut [0]).await.unwrap(), 0);
    assert!(
        sessions
            .attach(&first, a, &owner, &sid, &pins, clock.clone())
            .is_err()
    );
    foreign.publish(&member, SessionTitleUpdated).unwrap();
    pins.admit(a.human);
    assert!(send.await.is_err());
    assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    let (writer, mut reader) = UnixStream::pair().unwrap();
    assert!(
        feed.serve(a, &owner, first.ticket(), 0, writer)
            .await
            .is_err()
    );
    assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    let fresh = sessions
        .attach(&first, a, &owner, &sid, &pins, clock)
        .unwrap();
    fresh.publish(&owner, SessionTitleUpdated).unwrap();
    let login = restart::login(&auth, &owner, 5, 0, Some(&first));
    let (writer, mut reader) = UnixStream::pair().unwrap();
    assert!(
        fresh
            .serve(a, &owner, login.ticket(), 0, writer)
            .await
            .is_err()
    );
    assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    drop((feed, foreign, fresh, goals));
    drop(store);
    drop(auth);
    fs::remove_dir_all(db_dir).unwrap();
}
