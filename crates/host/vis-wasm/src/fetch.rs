//! Browser Fetch port. Only allowed targets reach the callback.

use js_sys::{Array, Function, Promise, Uint8Array};
use std::{
    cell::Cell,
    future::Future,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll, ready},
};
use vis_providers::ports::{
    Abort, ByteStream, Headers, HttpPort, HttpRequest, HttpResponse, LocalFuture, Method, PortError,
};
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;

const MAX_REQUEST: usize = 64 * 1024 * 1024;
const MAX_CHUNK: u32 = 4 * 1024 * 1024;

/// The host callback creates one Fetch lease. It returns [abort, headers];
/// headers is a promise of [status, flat header pairs, read]. `read()` resolves
/// to bytes, or undefined at EOF. Drop or explicit abort stops the lease.
/// The trusted callback owns URL parsing and the direct origin or broker route
/// allow-list. Do not construct it from model or guest input.
#[derive(Clone, Debug)]
pub struct FetchHttp(Function);

impl FetchHttp {
    pub fn new(start: Function) -> Self {
        Self(start)
    }
}

struct Lease {
    abort: Function,
    ended: Cell<bool>,
}

impl Abort for Lease {
    fn abort(&self) {
        if !self.ended.replace(true) {
            let _ = self.abort.call0(&JsValue::UNDEFINED);
        }
    }
}

impl Drop for Lease {
    fn drop(&mut self) {
        self.abort();
    }
}

struct AbortFetch(Rc<Lease>);

impl Abort for AbortFetch {
    fn abort(&self) {
        self.0.abort();
    }
}

struct Body {
    next: Function,
    pending: Option<Pin<Box<JsFuture>>>,
    lease: Rc<Lease>,
}

impl Drop for Body {
    fn drop(&mut self) {
        self.lease.abort();
    }
}

impl ByteStream for Body {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        if self.lease.ended.get() {
            return Poll::Ready(None);
        }
        if self.pending.is_none() {
            let Ok(value) = self.next.call0(&JsValue::UNDEFINED) else {
                self.lease.abort();
                return Poll::Ready(Some(Err(PortError::Transport)));
            };
            self.pending = Some(Box::pin(JsFuture::from(Promise::resolve(&value))));
        }
        let chunk = ready!(
            self.pending
                .as_mut()
                .expect("pending read")
                .as_mut()
                .poll(cx)
        );
        self.pending = None;
        let result = match chunk {
            _ if self.lease.ended.get() => Err(PortError::Cancelled),
            Ok(value) if value.is_undefined() => {
                self.lease.ended.set(true);
                return Poll::Ready(None);
            }
            Ok(value) => value
                .dyn_into::<Uint8Array>()
                .map_err(|_| PortError::Transport)
                .and_then(|bytes| {
                    if bytes.length() > MAX_CHUNK {
                        Err(PortError::LimitExceeded)
                    } else {
                        Ok(bytes.to_vec())
                    }
                }),
            Err(_) => Err(PortError::Transport),
        };
        if result.is_err() {
            self.lease.abort();
        }
        Poll::Ready(Some(result))
    }
}

fn method(method: Method) -> &'static str {
    match method {
        Method::Get => "GET",
        Method::Post => "POST",
        Method::Delete => "DELETE",
        Method::Put => "PUT",
        Method::Patch => "PATCH",
    }
}

impl HttpPort for FetchHttp {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            if request.body.len() > MAX_REQUEST {
                return Err(PortError::LimitExceeded);
            }
            let pairs = Array::new();
            for (name, value) in request.headers {
                pairs.push(&name.into());
                pairs.push(&value.into());
            }
            let lease: Array = self
                .0
                .call4(
                    &JsValue::UNDEFINED,
                    &method(request.method).into(),
                    &request.url.into(),
                    &pairs,
                    &Uint8Array::from(request.body.as_slice()),
                )
                .map_err(|_| PortError::Unavailable)?
                .dyn_into()
                .map_err(|_| PortError::Transport)?;
            let abort = Rc::new(Lease {
                abort: lease.get(0).dyn_into().map_err(|_| PortError::Transport)?,
                ended: Cell::new(false),
            });
            let response = JsFuture::from(Promise::resolve(&lease.get(1)))
                .await
                .map_err(|_| PortError::Transport)?
                .dyn_into::<Array>()
                .map_err(|_| PortError::Transport)?;
            let status = response
                .get(0)
                .as_f64()
                .filter(|s| (200.0..=599.0).contains(s) && s.fract() == 0.0)
                .ok_or(PortError::Transport)? as u16;
            let pairs: Array = response
                .get(1)
                .dyn_into()
                .map_err(|_| PortError::Transport)?;
            if !pairs.length().is_multiple_of(2) {
                return Err(PortError::Transport);
            }
            let mut headers = Headers::new();
            for i in (0..pairs.length()).step_by(2) {
                let key = pairs.get(i).as_string().ok_or(PortError::Transport)?;
                let value = pairs.get(i + 1).as_string().ok_or(PortError::Transport)?;
                headers.insert(key.to_ascii_lowercase(), value);
            }
            Ok(HttpResponse {
                status,
                headers,
                chunks: Box::pin(Body {
                    next: response
                        .get(2)
                        .dyn_into()
                        .map_err(|_| PortError::Transport)?,
                    pending: None,
                    lease: abort.clone(),
                }),
                abort: Box::new(AbortFetch(abort)),
            })
        })
    }
}
