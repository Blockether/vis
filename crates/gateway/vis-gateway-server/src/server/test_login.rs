//! Only the browser restart child installs these one-shot handlers. It runs on
//! the gateway LocalSet and accepts a proof only after store startup.
use super::{Body, HttpRequest, HttpResponse, Incoming, WireBody};
use http_body_util::{BodyExt, Limited};
use std::cell::RefCell;
use tokio::sync::oneshot;

pub(crate) struct Post {
    pub proof: Vec<u8>,
    pub accepted: oneshot::Sender<Vec<u8>>,
}
type Accept = dyn Fn(&HttpRequest<Incoming>, &str) -> bool;
struct Login {
    accepts: Box<Accept>,
    tickets: std::collections::VecDeque<String>,
    post: std::sync::mpsc::SyncSender<Post>,
}
thread_local! {
    static START: RefCell<Option<(oneshot::Sender<()>, Login)>> = const { RefCell::new(None) };
    static LIVE: RefCell<Option<Login>> = const { RefCell::new(None) };
}

pub(crate) fn install(
    accepts: impl Fn(&HttpRequest<Incoming>, &str) -> bool + 'static,
    tickets: Vec<String>,
) -> (oneshot::Receiver<()>, std::sync::mpsc::Receiver<Post>) {
    let (ready, wait) = oneshot::channel();
    let (post, receive) = std::sync::mpsc::sync_channel(1);
    assert!(
        START
            .replace(Some((
                ready,
                Login {
                    accepts: Box::new(accepts),
                    tickets: tickets.into(),
                    post
                }
            )))
            .is_none()
    );
    (wait, receive)
}

pub(super) fn ready() {
    if let Some((ready, login)) = START.take() {
        LIVE.set(Some(login));
        ready.send(()).unwrap();
    }
}

pub(super) fn accepts(request: &HttpRequest<Incoming>) -> bool {
    LIVE.with_borrow(|slot| {
        slot.as_ref().is_some_and(|login| {
            login
                .tickets
                .front()
                .is_some_and(|ticket| (login.accepts)(request, ticket))
        })
    })
}

pub(super) async fn answer(request: HttpRequest<Incoming>) -> HttpResponse<WireBody> {
    let mut login = LIVE.take().unwrap();
    let denied = || {
        HttpResponse::builder()
            .status(403)
            .body(WireBody(Body::Empty))
            .unwrap()
    };
    let Ok(body) = Limited::new(request.into_body(), 65536).collect().await else {
        return denied();
    };
    let (accepted, confirmed) = oneshot::channel();
    if login
        .post
        .send(Post {
            proof: body.to_bytes().to_vec(),
            accepted,
        })
        .is_err()
    {
        return denied();
    }
    let Ok(body) = confirmed.await else {
        return denied();
    };
    login.tickets.pop_front();
    if !login.tickets.is_empty() {
        LIVE.set(Some(login));
    }
    HttpResponse::builder()
        .header("cache-control", "no-store")
        .header("connection", "close")
        .header("content-type", "application/json")
        .body(WireBody(Body::Bytes(body)))
        .unwrap()
}
