//! HTTP entry of an activated gateway. An ordinary installation never installs
//! a portal, so these paths stay unknown there.
use super::{Body, HttpRequest, HttpResponse, WireBody};
use crate::client_proof::portal::{Bearer, Portal};
use http_body_util::{BodyExt, Limited};
use std::cell::RefCell;

const PREFIX: &str = "/v1/identity/";
/// Two genesis records of at most 64 KiB and their JSON escapes.
const LIMIT: usize = 384 * 1024;

thread_local! {
    // The gateway runs on one thread. No borrow crosses an await.
    static PORTAL: RefCell<Option<Box<dyn Portal>>> = const { RefCell::new(None) };
}

pub(crate) fn install(portal: Box<dyn Portal>) {
    PORTAL.set(Some(portal));
}

pub(crate) fn accepts(path: &str) -> bool {
    path.starts_with(PREFIX) && PORTAL.with_borrow(Option::is_some)
}

fn denied() -> HttpResponse<WireBody> {
    let mut response = HttpResponse::new(WireBody(Body::Empty));
    *response.status_mut() = hyper::StatusCode::FORBIDDEN;
    response.headers_mut().insert(
        "cache-control",
        hyper::header::HeaderValue::from_static("no-store"),
    );
    response
}

/// Browsers send Origin with every POST. A foreign page never gets an answer.
fn same_origin(headers: &hyper::HeaderMap) -> bool {
    let one = |name: &str| {
        let mut values = headers.get_all(name).iter();
        let first = values.next().map(|value| value.to_str().ok());
        (first, values.next().is_none())
    };
    let (Some(Some(host)), true) = one("host") else {
        return false;
    };
    match one("origin") {
        (None, _) => true,
        (Some(Some(origin)), true) => ["https://", "http://"]
            .iter()
            .any(|scheme| origin.strip_prefix(scheme) == Some(host)),
        _ => false,
    }
}

pub(super) async fn answer<B: hyper::body::Body>(request: HttpRequest<B>) -> HttpResponse<WireBody>
where
    B::Error: Into<Box<dyn std::error::Error + Send + Sync>>,
{
    let (parts, body) = request.into_parts();
    let json = parts
        .headers
        .get("content-type")
        .is_some_and(|value| value == "application/json");
    if parts.method != hyper::Method::POST
        || parts.uri.query().is_some()
        || !json
        || !same_origin(&parts.headers)
    {
        return denied();
    }
    let bearer = match parts.headers.get("authorization") {
        None => None,
        Some(value) => match value.to_str().ok().and_then(Bearer::parse) {
            Some(bearer) => Some(bearer),
            None => return denied(),
        },
    };
    let Ok(body) = Limited::new(body, LIMIT).collect().await else {
        return denied();
    };
    let body = body.to_bytes();
    let operation = parts.uri.path().strip_prefix(PREFIX).unwrap_or_default();
    let result = PORTAL.with_borrow_mut(|slot| Some(slot.as_mut()?.call(operation, bearer, &body)));
    let Some(Ok(value)) = result else {
        return denied();
    };
    HttpResponse::builder()
        .header("cache-control", "no-store")
        .header("content-type", "application/json")
        .body(WireBody(Body::Bytes(value.to_string().into_bytes())))
        .unwrap_or_else(|_| denied())
}

/// Release the installation as a stopped gateway does.
#[cfg(test)]
pub(crate) fn close() {
    PORTAL.set(None);
}

/// Send one request through the real entry: status, headers and body.
#[cfg(test)]
pub(crate) async fn probe(
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    let (parts, body) = answer(request).await.into_parts();
    let Ok(body) = body.collect().await;
    (
        parts.status.as_u16(),
        parts.headers,
        body.to_bytes().to_vec(),
    )
}
