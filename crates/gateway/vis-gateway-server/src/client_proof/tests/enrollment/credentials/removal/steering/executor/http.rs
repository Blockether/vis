//! One ephemeral HTTP/1 listener inside libtest. No production router or TLS.
//! As behind TLS termination, Host and the public HTTPS Origin survive the hop.
use super::{Client, Host, Post, companion, emit};
use crate::client_proof::portal::steering::MAX_BODY_BYTES;
use http_body_util::{BodyExt, Full, Limited};
use hyper::{Request, Response, body::Bytes, service::service_fn};
use std::{cell::Cell, convert::Infallible, time::Duration};
use tokio::net::TcpListener;

type Reply = Response<Full<Bytes>>;
pub(super) fn reply(mime: &str, data: Vec<u8>) -> Reply {
    Response::builder()
        .header("Content-Type", mime)
        .header("Cache-Control", "no-store")
        .body(Full::new(data.into()))
        .unwrap()
}
pub(super) fn json(value: &impl serde::Serialize) -> Reply {
    reply("application/json", vis_codec::json::to_vec(value).unwrap())
}
pub(super) fn denied() -> Reply {
    Response::builder()
        .status(403)
        .body(Full::new(Bytes::new()))
        .unwrap()
}
pub(super) struct Wire(Option<TcpListener>);
impl Wire {
    pub async fn new() -> Self {
        if !companion() {
            return Self(None);
        }
        let listener = TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0))
            .await
            .unwrap();
        emit("port", &listener.local_addr().unwrap().port());
        Self(Some(listener))
    }
    pub async fn view(&self, path: &str, client: &Client<'_, Host>, value: &impl serde::Serialize) {
        if companion() {
            self.once(path, |post| {
                if post.verify_view(client).is_err() {
                    return denied();
                }
                assert_eq!(post.request.body(), b"{}");
                json(value)
            })
            .await;
        }
    }
    pub async fn agent(
        &self,
        path: super::Path,
        handle: impl FnOnce(Post<'_>) -> Response<Vec<u8>>,
    ) {
        self.once(path.as_str(), |post| {
            handle(post).map(|body| Full::new(body.into()))
        })
        .await;
    }

    async fn once(&self, path: &str, handle: impl FnOnce(Post<'_>) -> Reply) {
        let listener = self.0.as_ref().unwrap();
        let origin = format!("https://{}", listener.local_addr().unwrap());
        let handler = Cell::new(Some(handle));
        let serve = async {
            let (socket, peer) = listener.accept().await.unwrap();
            assert!(peer.ip().is_loopback());
            let service = service_fn(|req: Request<hyper::body::Incoming>| async {
                let (parts, body) = req.into_parts();
                assert_eq!(parts.uri.path(), path);
                let data = Limited::new(body, MAX_BODY_BYTES)
                    .collect()
                    .await
                    .unwrap()
                    .to_bytes();
                let request = Request::from_parts(parts, data.to_vec());
                Ok::<_, Infallible>(handler.take().unwrap()(Post {
                    origin: &origin,
                    request: &request,
                }))
            });
            hyper::server::conn::http1::Builder::new()
                .keep_alive(false)
                .serve_connection(hyper_util::rt::TokioIo::new(socket), service)
                .await
                .unwrap();
            assert!(handler.take().is_none());
        };
        tokio::time::timeout(Duration::from_secs(10), serve)
            .await
            .unwrap();
    }
}
