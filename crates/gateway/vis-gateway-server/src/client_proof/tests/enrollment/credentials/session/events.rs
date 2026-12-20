use super::*;
use crate::client_proof::sse::session::Access;
use std::{cell::Cell, future::poll_fn, num::NonZeroU64, rc::Rc, task::Poll, time::Duration};
use tokio::{io::AsyncReadExt, net::UnixStream};

struct Epoch(Cell<u64>);
impl Access for Epoch {
    fn current(&self, _: Target, _: &str) -> Option<NonZeroU64> {
        NonZeroU64::new(self.0.get())
    }
}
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
    let pins = Pins(
        a.gateway,
        [a, b]
            .map(|t| {
                (
                    t.human,
                    session::provision(&store, t.gateway, t.human).unwrap(),
                )
            })
            .into(),
    );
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
    let epoch = Epoch(Cell::new(1));
    let clock = Rc::new(Clock);
    assert!(
        sessions
            .attach(&second, b, &member, &sid, &epoch, clock.clone())
            .is_err()
    );
    let feed = sessions
        .attach(&first, a, &owner, &sid, &epoch, clock.clone())
        .unwrap();
    let foreign = sessions
        .attach(&second, b, &member, &other, &epoch, clock.clone())
        .unwrap();
    feed.publish_title(&owner).unwrap();
    foreign.publish_title(&member).unwrap();
    let publish = |title| {
        assert!(store.session_update_title(&sid, Some(title)).unwrap());
        feed.publish_title(&owner).unwrap();
    };
    publish("second");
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
    foreign.publish_title(&member).unwrap();
    publish("live");
    frame(send.as_mut(), &mut reader, "live").await;
    publish("queued");
    epoch.0.set(0);
    assert!(feed.publish_title(&owner).is_err());
    epoch.0.set(2);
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
        .attach(&first, a, &owner, &sid, &epoch, clock)
        .unwrap();
    fresh.publish_title(&owner).unwrap();
    let login = restart::login(&auth, &owner, 5, 0, Some(&first));
    let (writer, mut reader) = UnixStream::pair().unwrap();
    assert!(
        fresh
            .serve(a, &owner, login.ticket(), 0, writer)
            .await
            .is_err()
    );
    assert_eq!(reader.read(&mut [0]).await.unwrap(), 0);
    drop((feed, foreign, fresh));
    drop(store);
    drop(auth);
    fs::remove_dir_all(db_dir).unwrap();
}
