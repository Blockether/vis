use super::*;
use crate::client_proof::{authority::Authority, sse::Feed};
use std::{
    future::poll_fn,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
    task::Poll,
};
use tokio::{io::AsyncReadExt, net::UnixStream, time::timeout};
use vis_events::{Hub, Sse, StreamClock};
use vis_gateway_core::events::ByteStream;

const SID: &str = "00000000-0000-0000-0000-000000000001";
struct Clock;
impl StreamClock for Clock {
    fn wall_ms(&self) -> u64 {
        100
    }
    fn sleep(&self, _: u64) -> vis_events::Sleep {
        Box::pin(std::future::pending())
    }
}

#[derive(Default)]
struct Replay {
    hub: Hub,
    denied: AtomicBool,
    opens: AtomicUsize,
    initial: usize,
}
impl Replay {
    fn publish(&self, title: &str) {
        let fields = [("title".into(), title.into())].into_iter().collect();
        self.hub
            .publish(
                vis_events::Kind::SessionTitleUpdated,
                SID,
                100,
                fields,
                true,
            )
            .unwrap();
    }
}
impl Feed for Replay {
    fn authorize(&self, _: Target) -> Result<(), Invalid> {
        if self.denied.load(Ordering::SeqCst) {
            Err(Invalid)
        } else {
            Ok(())
        }
    }
    fn subscribe(&self, _: Target) -> Result<ByteStream, Invalid> {
        self.opens.fetch_add(1, Ordering::SeqCst);
        let subscription = self.hub.subscribe_raw((SID.into(), 0), 100, None);
        let stream = Sse::raw(subscription, Arc::new(Clock));
        Ok(Box::pin(if self.initial > 0 {
            stream.with_initial(vec![b'x'; self.initial])
        } else {
            stream
        }))
    }
}

pub(super) async fn remove_while_idle(
    auth: &Authority<Host>,
    (member, bob): (&Parties<'_>, &Credential),
    (owner, alice): (&Parties<'_>, &Credential),
    remove: impl FnOnce(),
) {
    let (writer, mut reader) = UnixStream::pair().unwrap();
    let (other, mut retained) = UnixStream::pair().unwrap();
    let feed = Replay::default();
    feed.publish("initial");
    let mut first = Box::pin(auth.serve_sse(
        target(member, Surface::Native),
        member,
        bob.ticket(),
        &feed,
        writer,
    ));
    let mut second = Box::pin(auth.serve_sse(
        target(owner, Surface::Native),
        owner,
        alice.ticket(),
        &feed,
        other,
    ));
    let mut buf = [0; 4096];
    for (stream, peer) in [(&mut first, &mut reader), (&mut second, &mut retained)] {
        let mut received = Vec::new();
        while !String::from_utf8_lossy(&received).contains("initial") {
            tokio::select! {
                _ = &mut *stream => panic!("early close"),
                result = peer.read(&mut buf) => received.extend_from_slice(&buf[..result.unwrap()]),
                _ = tokio::time::sleep(Duration::from_secs(2)) => panic!("missing replay"),
            }
        }
        assert!(
            poll_fn(|cx| Poll::Ready(stream.as_mut().poll(cx)))
                .await
                .is_pending()
        );
    }
    remove();
    assert!(
        timeout(Duration::from_secs(2), &mut first)
            .await
            .expect("idle stream still open")
            .is_err()
    );
    assert_eq!(reader.read(&mut buf).await.unwrap(), 0);
    feed.publish("retained-owner");
    tokio::select! {
        _ = &mut second => panic!("owner disconnected"),
        result = retained.read(&mut buf) => assert!(std::str::from_utf8(&buf[..result.unwrap()]).unwrap().contains("retained-owner")),
        _ = tokio::time::sleep(Duration::from_secs(2)) => panic!("owner stalled"),
    }
}

#[derive(Clone, Copy)]
enum Stop {
    Logout,
    Revoke,
    Refresh,
    Rotate,
    Policy,
    Backpressure,
}

async fn stop(reason: Stop) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-sse-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let first = history(Kind::Client, 5, 6);
    let mut live = history(Kind::Client, 5, 6);
    let mut registry = host(&gateway);
    let p = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let t = enroll(&mut db, &mut registry, &p, 5);
    let rotation = live.sign(&registry, &pair(5), &pair(9), None).unwrap();
    let auth = Authority::new(db, registry);
    let token = restart::login(&auth, &p, 5, 0, None);
    let blocked = matches!(reason, Stop::Backpressure);
    let feed = Replay {
        initial: if blocked { 4 * 1024 * 1024 } else { 0 },
        ..Replay::default()
    };
    feed.publish("cached-first");
    if !matches!(reason, Stop::Logout) {
        feed.publish("cached-second");
    }
    let changed = Target {
        client_purpose: ClientPurpose::Automation,
        ..t
    };
    let (wrong, _peer) = UnixStream::pair().unwrap();
    assert!(
        auth.serve_sse(changed, &p, token.ticket(), &feed, wrong)
            .await
            .is_err()
    );
    assert_eq!(feed.opens.load(Ordering::SeqCst), 0);
    let (writer, mut reader) = UnixStream::pair().unwrap();
    writer.writable().await.unwrap();
    let mut send = Box::pin(auth.serve_sse(t, &p, token.ticket(), &feed, writer));
    // The raw subscription emits ready before replay. Stop after the first
    // cached event, or at a full socket mid-frame for the blocked writer.
    if !blocked {
        assert!(
            poll_fn(|cx| Poll::Ready(send.as_mut().poll(cx)))
                .await
                .is_pending()
        );
        let mut ready = [0; 4096];
        let count = reader.read(&mut ready).await.unwrap();
        assert!(
            std::str::from_utf8(&ready[..count])
                .unwrap()
                .contains("subscription.ready")
        );
    }
    assert!(
        poll_fn(|cx| Poll::Ready(send.as_mut().poll(cx)))
            .await
            .is_pending()
    );
    let mut prefix = vec![0; feed.initial.max(4096)];
    let n = reader.read(&mut prefix).await.unwrap();
    if blocked {
        assert!(n > 0 && n < feed.initial);
        while matches!(reader.try_read(&mut prefix), Ok(1..)) {}
    } else {
        let text = std::str::from_utf8(&prefix[..n]).unwrap();
        assert!(text.contains("cached-first"), "{text}");
        assert!(!text.contains("cached-second"));
    }
    match reason {
        Stop::Logout | Stop::Backpressure => auth.logout(&token).unwrap(),
        Stop::Revoke => auth.revoke(t).unwrap(),
        Stop::Rotate => auth.rotate(t, &mut live, &rotation).unwrap(),
        Stop::Refresh => {
            let _fresh = restart::login(&auth, &p, 5, 0, Some(&token));
        }
        Stop::Policy => feed.denied.store(true, Ordering::SeqCst),
    }
    feed.publish("queued-live");
    assert!(send.await.is_err());
    assert_eq!(reader.read(&mut prefix).await.unwrap(), 0);
    assert_eq!(feed.hub.activity_counts().0, 0);
    let (writer, mut reader) = UnixStream::pair().unwrap();
    assert!(
        auth.serve_sse(t, &p, token.ticket(), &feed, writer)
            .await
            .is_err()
    );
    assert_eq!(reader.read(&mut prefix).await.unwrap(), 0);
    assert_eq!(feed.opens.load(Ordering::SeqCst), 1);
    drop(auth);
    std::fs::remove_dir_all(dir).unwrap();
}

#[tokio::test]
async fn cached_and_live_frames_stop_and_reconnect_never_opens_replay() {
    for reason in [
        Stop::Logout,
        Stop::Revoke,
        Stop::Rotate,
        Stop::Refresh,
        Stop::Policy,
        Stop::Backpressure,
    ] {
        timeout(Duration::from_secs(15), stop(reason))
            .await
            .unwrap();
    }
}

#[tokio::test]
async fn refresh_only_ticket_cannot_open_an_sse_subscription() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-sse-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let first = history(Kind::Client, 5, 6);
    let mut registry = host(&gateway);
    let p = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let t = enroll(&mut db, &mut registry, &p, 5);
    let exchange = Exchange::issue(&db, t, &p, &registry, None).unwrap();
    let mut token = finish(exchange, &mut db, &p, &registry, 5).unwrap();
    token.expire_access(&mut db);
    let auth = Authority::new(db, registry);
    assert!(auth.resume(t, &p, token.ticket()).is_ok());
    let feed = Replay::default();
    feed.publish("retained");
    let (writer, _reader) = UnixStream::pair().unwrap();
    assert!(
        timeout(
            Duration::from_secs(5),
            auth.serve_sse(t, &p, token.ticket(), &feed, writer)
        )
        .await
        .unwrap()
        .is_err()
    );
    assert_eq!(feed.opens.load(Ordering::SeqCst), 0);
    drop(auth);
    std::fs::remove_dir_all(dir).unwrap();
}
