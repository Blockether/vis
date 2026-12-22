//! Only the ignored rehearsal binds a socket. The harness provisions the
//! loopback origin and the first one-use ticket out of band, never from a QR.
use http_body_util::{BodyExt, Full, Limited};
use hyper::{
    Method, Request, Response, StatusCode, body::Bytes, server::conn::http1, service::service_fn,
};
use hyper_util::rt::TokioIo;
use std::{cell::RefCell, io, time::Duration};
use tokio::{net::TcpListener, runtime::Runtime};

pub(super) struct Transport {
    runtime: Runtime,
    listener: RefCell<Option<std::rc::Rc<TcpListener>>>,
    host: String,
}

pub(super) fn ticket() -> String {
    let mut random = [0; 32];
    getrandom::fill(&mut random).unwrap();
    vis_codec::etag::sha256_hex(&random)
}

pub(super) fn accepts<B>(request: &Request<B>, host: &str, ticket: &str) -> bool {
    let one = |key: &str, expected: &str| {
        let values = request.headers().get_all(key);
        let mut iter = values.iter();
        iter.next().is_some_and(|v| v == expected) && iter.next().is_none()
    };
    request.method() == Method::POST
        && request.uri().scheme().is_none()
        && request.uri().authority().is_none()
        && request
            .uri()
            .path_and_query()
            .is_some_and(|p| p.as_str() == "/exchange")
        && one("host", host)
        && one("origin", &format!("http://{host}"))
        && one("content-type", "application/json")
        && one("authorization", &format!("Bearer {ticket}"))
}

impl Transport {
    pub(super) fn bind() -> Self {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        let listener = runtime
            .block_on(TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0)))
            .unwrap();
        let host = listener.local_addr().unwrap().to_string();
        Self {
            runtime,
            listener: RefCell::new(Some(std::rc::Rc::new(listener))),
            host,
        }
    }

    pub(super) fn handoff(&self) -> u16 {
        let listener = self.listener.take().unwrap();
        listener.local_addr().unwrap().port()
    }

    pub(super) fn reclaim(&self) {
        let listener = self
            .runtime
            .block_on(TcpListener::bind(&self.host))
            .unwrap();
        assert!(
            self.listener
                .replace(Some(std::rc::Rc::new(listener)))
                .is_none()
        );
    }

    pub(super) fn origin(&self) -> String {
        format!("http://{}/", self.host)
    }

    // Exactly one authenticated POST per stage. Never retry a consumed step,
    // even if the client loses the reply. None deliberately drops the socket.
    pub(super) fn post<T>(
        &self,
        ticket: &str,
        handle: impl FnOnce(&[u8]) -> (T, Option<serde_json::Value>),
    ) -> T {
        self.post_async(ticket, async move |body| handle(&body))
    }

    pub(super) fn post_async<T>(
        &self,
        ticket: &str,
        handle: impl AsyncFnOnce(Vec<u8>) -> (T, Option<serde_json::Value>),
    ) -> T {
        let listener = self.listener.borrow().clone().unwrap();
        let pending = RefCell::new(Some(handle));
        let result = RefCell::new(None);
        self.runtime.block_on(async {
            tokio::time::timeout(Duration::from_secs(60), async {
                loop {
                    let (socket, _) = listener.accept().await.unwrap();
                    let service = service_fn(|request| async {
                        let deny = || {
                            Response::builder()
                                .status(StatusCode::FORBIDDEN)
                                .body(Full::new(Bytes::new()))
                                .unwrap()
                        };
                        if !accepts(&request, &self.host, ticket) {
                            return Ok(deny());
                        }
                        let Ok(body) = Limited::new(request.into_body(), 160 * 1024)
                            .collect()
                            .await
                        else {
                            return Ok(deny());
                        };
                        let Some(call) = pending.take() else {
                            return Ok(deny());
                        };
                        let (value, reply) = call(body.to_bytes().to_vec()).await;
                        result.replace(Some(value));
                        let Some(reply) = reply else {
                            return Err(io::Error::other("lost reply"));
                        };
                        Ok(Response::builder()
                            .header("content-type", "application/json")
                            .header("cache-control", "no-store")
                            .body(Full::new(Bytes::from(serde_json::to_vec(&reply).unwrap())))
                            .unwrap())
                    });
                    // WebKit can open a speculative idle connection first.
                    let connection = http1::Builder::new()
                        .keep_alive(false)
                        .serve_connection(TokioIo::new(socket), service);
                    let _ = tokio::time::timeout(Duration::from_secs(2), connection).await;
                    if let Some(value) = result.take() {
                        return value;
                    }
                }
            })
            .await
            .expect("browser exchange timed out")
        })
    }
}

#[test]
fn only_the_current_ticket_and_exact_origin_are_accepted() {
    let host = "127.0.0.1:1234";
    let request = |origin: &str, key: &str| {
        Request::post("/exchange")
            .header("host", host)
            .header("origin", origin)
            .header("content-type", "application/json")
            .header("authorization", key)
            .body(())
            .unwrap()
    };
    let origin = "http://127.0.0.1:1234";
    let mut valid = request(origin, "Bearer fresh");
    assert!(accepts(&valid, host, "fresh"));
    assert!(!accepts(&valid, host, "next"));
    assert!(!accepts(&request("null", "Bearer fresh"), host, "fresh"));
    valid
        .headers_mut()
        .append("origin", "null".parse().unwrap());
    assert!(!accepts(&valid, host, "fresh"));
}
