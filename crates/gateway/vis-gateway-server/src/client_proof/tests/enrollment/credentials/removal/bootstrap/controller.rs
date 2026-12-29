//! Loopback only. No model dispatch. The caller must exercise the entire lifecycle.
use super::*;
use crate::client_proof::portal::{hex, steering::MAX_BODY_BYTES};
use crate::client_proof::session::steering::bootstrap::{Running, controller::Controller};
use crate::store::project_admin::note_share::desk::{Desk as Chat, chat_steering::audience_id};
use http_body_util::{BodyExt, Full, Limited};
use hyper::{Request, body::Bytes, service::service_fn};
use std::{cell::RefCell, convert::Infallible, time::Duration};
use tokio::net::TcpListener;
use vis_codec::id::SharedSpaceId;
fn emit(kind: &str, value: impl serde::Serialize) {
    use std::io::Write;
    let mut out = std::io::stdout().lock();
    writeln!(
        out,
        "\nMSG06 {kind} {}",
        vis_codec::json::to_string(&value).unwrap()
    )
    .unwrap();
    out.flush().unwrap();
}
pub(super) async fn serve(
    listener: TcpListener,
    active: &mut Running<'_, Host>,
    owner: &Client<'_, Host>,
    member: &Client<'_, Host>,
    chat: &mut Chat,
    room: &SharedSpaceId,
) {
    use super::steering::executor::authorization;
    let mut controller = Controller::new(room.clone(), "Planner".into()).unwrap();
    let access = chat
        .select_for_session(owner, room, None)
        .unwrap()
        .into_parts()
        .0;
    emit("port", listener.local_addr().unwrap().port());
    emit("login", authorization(member));
    emit("owner-login", authorization(owner));
    emit("space", room.as_str());
    emit("audience", hex(&audience_id(access.audience())));
    emit("human", hex(owner.target.human.as_bytes()));
    let mut pending = None;
    let mut detached = false;
    for _ in 0..32 {
        let mut done = false;
        let mut handle = |request: Request<Vec<u8>>| {
            let path = request.uri().path();
            let actor = if matches!(path, "/discover" | "/ask") {
                member
            } else {
                owner
            };
            let reply = controller.dispatch(active, actor, chat, &request).unwrap();
            if detached && path == "/discover" {
                assert_eq!(reply.response.status(), 403);
                done = true;
            } else {
                assert_eq!(reply.response.status(), 200, "{path}");
            }
            if path == "/ask" {
                let mention = reply.mention.unwrap();
                let send = mention.request();
                assert_eq!(send.text, "Plan it");
                assert_eq!(
                    active
                        .with_desk(|d| d.status(member, send.origin, send.operation))
                        .unwrap(),
                    vis_store_sqlite::steering::Phase::Pending
                );
                assert!(pending.replace(mention).is_none());
            }
            if path == "/detach" {
                assert!(pending.is_some());
                detached = true;
            }
            reply.response.map(|body| Full::new(Bytes::from(body)))
        };
        let handler = RefCell::new(&mut handle);
        let serve = async {
            let (socket, peer) = listener.accept().await.unwrap();
            assert!(peer.ip().is_loopback());
            let service = service_fn(|req: Request<hyper::body::Incoming>| async {
                let (parts, body) = req.into_parts();
                let data = Limited::new(body, MAX_BODY_BYTES)
                    .collect()
                    .await
                    .unwrap()
                    .to_bytes();
                Ok::<_, Infallible>(handler.borrow_mut()(Request::from_parts(
                    parts,
                    data.to_vec(),
                )))
            });
            hyper::server::conn::http1::Builder::new()
                .keep_alive(false)
                .serve_connection(hyper_util::rt::TokioIo::new(socket), service)
                .await
                .unwrap();
        };
        tokio::time::timeout(Duration::from_secs(15), serve)
            .await
            .unwrap();
        if done {
            return;
        }
    }
    panic!("controller scenario unfinished")
}
